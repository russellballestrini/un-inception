#!/usr/bin/env python3
# This is free software for the public good of a permacomputer hosted at
# permacomputer.com, an always-on computer by the people, for the people.
# One which is durable, easy to repair, & distributed like tap water
# for machine learning intelligence.
#
# The permacomputer is community-owned infrastructure optimized around
# four values:
#
#   TRUTH      First principles, math & science, open source code freely distributed
#   FREEDOM    Voluntary partnerships, freedom from tyranny & corporate control
#   HARMONY    Minimal waste, self-renewing systems with diverse thriving connections
#   LOVE       Be yourself without hurting others, cooperation through natural law
#
# This software contributes to that vision by enabling code execution across 42+ programming languages through a unified interface, accessible to all.
# Code is seeds to sprout on any abandoned technology.

import hashlib
import hmac
import json
import os
import secrets
import stat
import time
from datetime import datetime, timedelta
from pathlib import Path
from typing import Optional, Dict, Any, List
from urllib.parse import quote, urlparse

try:
    import fcntl
except ImportError:
    fcntl = None  # type: ignore

try:
    import requests
    REQUESTS_AVAILABLE = True
except ImportError:
    REQUESTS_AVAILABLE = False
    requests = None  # type: ignore


API_BASE = (os.environ.get("UNSANDBOX_API_URL") or "https://api.unsandbox.com").rstrip("/")
POLL_DELAYS_MS = [300, 450, 700, 900, 650, 1600, 2000]
LANGUAGES_CACHE_TTL = 3600  # 1 hour
DEFAULT_JOB_TIMEOUT = 600.0


class CredentialsError(Exception):
    """Raised when credentials cannot be found or are invalid."""


class DependencyError(Exception):
    """Raised when a required dependency is not installed."""
    pass


# ---------------------------------------------------------------------------
# Typed HTTP errors (mirrors print_http_error / print_upgrade_hint in un.c)
# ---------------------------------------------------------------------------
_HTTPErrorBase = requests.exceptions.HTTPError if REQUESTS_AVAILABLE else Exception

# 403 bodies whose `error` means "buy credit", not "bad credentials"
_CREDIT_REQUIRED_ERRORS = ("credit_required", "out_of_credit", "payment_required", "insufficient_credit")

# Bounded retry of HTTP 429 while polling a job (wait_for_job)
WAIT_JOB_MAX_429_RETRIES = 10
WAIT_JOB_429_BACKOFF_CAP = 60.0


def _init_http_error_base(err, message: str, response) -> None:
    """Initialise our transport's HTTP error base class (requests.HTTPError)."""
    if REQUESTS_AVAILABLE:
        requests.exceptions.HTTPError.__init__(err, message, response=response)
    else:
        Exception.__init__(err, message)
        err.response = response


class UnsandboxAPIError(_HTTPErrorBase):
    """A non-2xx API response, with its body kept & parsed.

    Attributes: status_code, error, api_message, buy_credit_url, retry_after (seconds),
    balance, body (raw text), data (parsed JSON dict), response, job_id.
    Subclasses our transport's HTTP error class (HTTPError), so existing handlers still catch it.
    """

    def __init__(
        self,
        message: str,
        status_code: int = 0,
        error: Optional[str] = None,
        api_message: Optional[str] = None,
        buy_credit_url: Optional[str] = None,
        retry_after: Optional[float] = None,
        balance: Any = None,
        body: str = "",
        data: Optional[Dict[str, Any]] = None,
        response=None,
    ):
        _init_http_error_base(self, message, response)
        self.message = message
        self.status_code = status_code
        self.status = status_code
        self.error = error
        self.api_message = api_message
        self.buy_credit_url = buy_credit_url
        self.retry_after = retry_after
        self.balance = balance
        self.body = body
        self.data = data or {}
        self.job_id: Optional[str] = None

    def __str__(self) -> str:
        if self.job_id:
            return f"{self.message} (job {self.job_id} may still be running; poll it with get_job)"
        return self.message


class PaymentRequiredError(UnsandboxAPIError):
    """HTTP 402, or a 403 that says credit is required. See buy_credit_url & balance."""


class RateLimitedError(UnsandboxAPIError):
    """HTTP 429. See retry_after (seconds, from Retry-After or retry_after_s) & buy_credit_url."""


def _header_value(headers, name: str) -> Optional[str]:
    """Case-insensitive header lookup over any mapping."""
    if not headers:
        return None
    try:
        value = headers.get(name)
    except Exception:
        value = None
    if value is None:
        lname = name.lower()
        try:
            for k, v in headers.items():
                if str(k).lower() == lname:
                    return v
        except Exception:
            return None
    return value


def _parse_retry_after(value) -> Optional[float]:
    """Seconds to wait from a Retry-After value (delta-seconds or HTTP-date), else None."""
    if value is None or isinstance(value, bool):
        return None
    if isinstance(value, (int, float)):
        return float(value) if value >= 0 else None
    text = str(value).strip()
    if not text:
        return None
    try:
        seconds = float(text)
        return seconds if seconds >= 0 else None
    except ValueError:
        pass
    try:
        from email.utils import parsedate_to_datetime
        when = parsedate_to_datetime(text)
        if when is None:
            return None
        if when.tzinfo is None:
            from datetime import timezone
            when = when.replace(tzinfo=timezone.utc)
        return max(0.0, when.timestamp() - time.time())
    except (TypeError, ValueError, IndexError, OverflowError):
        return None


def _json_text(value) -> Optional[str]:
    return value if isinstance(value, str) and value else None


def _buy_credit_url_from(data: Dict[str, Any]) -> Optional[str]:
    """buy_credit_url, else fund.card_url, else topup_url."""
    url = _json_text(data.get("buy_credit_url"))
    if not url:
        fund = data.get("fund")
        if isinstance(fund, dict):
            url = _json_text(fund.get("card_url"))
    if not url:
        url = _json_text(data.get("topup_url"))
    return url


def _api_error_from_parts(status: int, headers, text: str, response=None) -> UnsandboxAPIError:
    """Build our typed error for a non-2xx response from its status, headers & body."""
    text = text or ""
    try:
        parsed = json.loads(text) if text.strip() else {}
    except ValueError:
        parsed = {}
    data = parsed if isinstance(parsed, dict) else {}
    error = _json_text(data.get("error"))
    api_message = _json_text(data.get("message"))
    buy_url = _buy_credit_url_from(data)
    balance = data.get("credit_balance_usd")
    if balance is None or balance == "":
        balance = data.get("balance")
    if isinstance(balance, bool) or balance == "":
        balance = None
    retry_after = _parse_retry_after(_header_value(headers, "Retry-After"))
    if retry_after is None:
        retry_after = _parse_retry_after(data.get("retry_after_s"))
    if retry_after is None:
        retry_after = _parse_retry_after(data.get("retry_after"))

    detail = api_message or error or ""
    if status == 402 or (status == 403 and (error in _CREDIT_REQUIRED_ERRORS or buy_url)):
        cls = PaymentRequiredError
        if status == 402 and error == "deep_freeze":
            label = "Account in deep freeze"
        elif error == "out_of_credit":
            label = "Out of credit"
        elif status == 403:
            label = "Credit required"
        else:
            label = "Payment required"
    elif status == 429:
        cls = RateLimitedError
        label = "Rate limit exceeded"
    elif status == 401:
        cls, label = UnsandboxAPIError, "Authentication failed"
    elif status == 409:
        cls, label = UnsandboxAPIError, "Conflict"
    elif status == 503:
        cls, label = UnsandboxAPIError, "Service unavailable"
    elif 300 <= status < 400:
        cls, label = UnsandboxAPIError, "Unexpected redirect"
        location = _header_value(headers, "Location")
        detail = (f"to {location}; " if location else "") + "redirects are not followed so signed credentials stay with our API host"
    else:
        cls, label = UnsandboxAPIError, "API error"
    message = f"{label} (HTTP {status})" + (f": {detail}" if detail else "")
    return cls(
        message,
        status_code=status,
        error=error,
        api_message=api_message,
        buy_credit_url=buy_url,
        retry_after=retry_after,
        balance=balance,
        body=text,
        data=data,
        response=response,
    )


def _api_error_from_response(response) -> UnsandboxAPIError:
    """Build our typed error from a finished response (status_code, headers, text)."""
    try:
        text = response.text
    except Exception:
        text = ""
    return _api_error_from_parts(response.status_code, getattr(response, "headers", None), text, response)


def _check_response(response) -> None:
    """Raise our typed error for 3xx (redirects are never followed) & 4xx/5xx."""
    if response.status_code >= 300:
        raise _api_error_from_response(response)


def _response_json(response):
    """Parsed JSON body; {} for 204 / empty bodies."""
    if response.status_code == 204:
        return {}
    text = response.text
    if not text or not text.strip():
        return {}
    return response.json()


def upgrade_hint(err) -> Optional[str]:
    """One-line hint naming where to buy credit (402/403/429 bodies with a buy URL), else None."""
    if not isinstance(err, UnsandboxAPIError) or err.status_code not in (402, 403, 429):
        return None
    data = err.data or {}
    url = _json_text(data.get("buy_credit_url"))
    if not url:
        fund = data.get("fund")
        if isinstance(fund, dict):
            url = _json_text(fund.get("card_url"))
    if not url:
        return None
    return f"Hint: add credit with 'un.py key --buy-credit' or open {url}"


def format_http_error(err) -> str:
    """Multi-line CLI text for an API error, matching un.c's print_http_error."""
    if not isinstance(err, UnsandboxAPIError):
        return f"Error: {err}"
    status = err.status_code
    error = err.error
    message = err.api_message
    out: List[str] = []
    if status == 402 or isinstance(err, PaymentRequiredError):
        if error == "deep_freeze":
            out.append(f"Error: Account in deep freeze (HTTP {status})")
        elif error == "out_of_credit":
            out.append(f"Error: Out of credit (HTTP {status})")
        elif status == 403:
            out.append("Error: Credit required (HTTP 403)")
        else:
            out.append(f"Error: Payment required (HTTP {status})")
        if message or error:
            out.append(f"  {message or error}")
        if err.balance is not None:
            bal = str(err.balance)
            out.append(f"  Balance: {'' if bal.startswith('$') else '$'}{bal}")
        if err.buy_credit_url:
            out.append(f"  Buy credit: {err.buy_credit_url}")
    elif status == 409:
        if message:
            out.append(f"Error ({error}): {message}" if error and error != message else f"Error: {message}")
        elif error:
            known = {
                "service_busy": "Service is busy with another operation. Try again shortly.",
                "invalid_transition": "Invalid state transition for this resource.",
                "locked": "Resource is locked. Unlock it first.",
                "name_taken": "Service name is already taken.",
                "domain_taken": "Custom domain is already in use.",
            }
            out.append(f"Error: {known.get(error, f'Conflict ({error})')}")
        else:
            out.append("Error: HTTP 409 Conflict")
            if err.body:
                out.append(err.body)
    elif status == 429:
        if message or error:
            out.append(f"Error: Rate limit exceeded (HTTP 429): {message or error}")
        else:
            out.append("Error: Too many requests (HTTP 429). Please wait and try again.")
        if err.retry_after:
            out.append(f"  Retry after {int(err.retry_after + 0.999)} seconds.")
    elif status == 503:
        if message or error:
            out.append(f"Error: Service unavailable (HTTP 503): {message or error}")
        else:
            out.append("Error: Service temporarily unavailable (HTTP 503). Please try again shortly.")
    elif 300 <= status < 400:
        out.append(f"Error: {err.message}")
    else:
        out.append(f"Error: HTTP {status}")
        if message or error or err.body:
            out.append(message or error or err.body)
    hint = upgrade_hint(err)
    if hint:
        out.append(hint)
    if err.job_id:
        out.append(f"  Job {err.job_id} may still be running.")
    return "\n".join(out)


def _check_requests():
    """Check if requests is available, raise helpful error if not."""
    if not REQUESTS_AVAILABLE:
        raise DependencyError(
            "requests is required for HTTP operations. "
            "Install with: pip install requests"
        )
    pass


def _get_unsandbox_dir() -> Path:
    """Get ~/.unsandbox directory path, creating if necessary."""
    home = Path.home()
    unsandbox_dir = home / ".unsandbox"
    unsandbox_dir.mkdir(exist_ok=True, mode=0o700)
    try:
        os.chmod(unsandbox_dir, 0o700)
    except OSError:
        pass
    return unsandbox_dir


def _parse_account_env() -> int:
    """Parse UNSANDBOX_ACCOUNT env var as a non-negative integer (default 0)."""
    raw = os.environ.get("UNSANDBOX_ACCOUNT")
    if raw is None:
        return 0
    try:
        idx = int(raw.strip())
    except ValueError:
        raise CredentialsError(
            f"Invalid UNSANDBOX_ACCOUNT value {raw!r}: must be a non-negative integer"
        )
    if idx < 0:
        raise CredentialsError(
            f"Invalid UNSANDBOX_ACCOUNT value {raw!r}: must be a non-negative integer"
        )
    return idx


def _read_nofollow(path: Path, max_bytes: int = 16 * 1024 * 1024) -> tuple[str, os.stat_result]:
    """Read a private file as text without following a symlink at ``path``.

    Opens with O_NOFOLLOW (a symlink raises OSError/ELOOP) and O_NONBLOCK (a
    planted FIFO cannot hang the open), then fstat()s the opened descriptor and
    requires a regular file no larger than ``max_bytes``. Returns the text and
    that fstat result, so callers check age/size on the file actually read
    (no stat-then-open race). Raises OSError on any refusal.
    """
    flags = os.O_RDONLY | getattr(os, "O_NOFOLLOW", 0) | getattr(os, "O_NONBLOCK", 0)
    flags |= getattr(os, "O_CLOEXEC", 0)
    fd = os.open(path, flags)
    try:
        st = os.fstat(fd)
        if not stat.S_ISREG(st.st_mode):
            raise OSError(f"refusing to read non-regular file: {path}")
        if st.st_size > max_bytes:
            raise OSError(f"refusing to read oversized file: {path}")
        chunks = []
        remaining = max_bytes + 1
        while remaining > 0:
            chunk = os.read(fd, min(65536, remaining))
            if not chunk:
                break
            chunks.append(chunk)
            remaining -= len(chunk)
        data = b"".join(chunks)
        if len(data) > max_bytes:
            raise OSError(f"refusing to read oversized file: {path}")
    finally:
        os.close(fd)
    return data.decode("utf-8"), st


def _read_text_nofollow(path: Path) -> str:
    """Read a private file as text, refusing symlinks and non-regular files."""
    return _read_nofollow(path)[0]


def _load_credentials_from_csv(csv_path: Path, account_index: int = 0) -> Optional[tuple[str, str]]:
    """Load credentials from CSV file (public_key,secret_key per line)."""
    if not os.path.lexists(csv_path):
        return None

    try:
        text = _read_text_nofollow(csv_path)  # refuse a symlinked accounts.csv
        data_index = 0
        for line in text.splitlines():
            line = line.strip()
            if not line or line.startswith("#"):
                continue
            if data_index == account_index:
                parts = line.split(",")
                if len(parts) >= 2:
                    return (parts[0].strip(), parts[1].strip())
            data_index += 1
        return None
    except Exception:
        return None


def _resolve_credentials(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    account_index: Optional[int] = None,
) -> tuple[str, str]:
    """
    Resolve credentials from 4-tier priority system.

    Priority:
        1. Function arguments (public_key, secret_key)
        2. Explicit account_index (>= 0) -> load from accounts.csv
        3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
        4. Default CSV lookup (account 0 or UNSANDBOX_ACCOUNT env)
    """
    # Tier 1: Function arguments
    if public_key and secret_key:
        return (public_key, secret_key)

    # Tier 2: Explicit account_index overrides env vars
    if account_index is not None and account_index >= 0:
        unsandbox_dir = _get_unsandbox_dir()
        creds = _load_credentials_from_csv(unsandbox_dir / "accounts.csv", account_index)
        if creds:
            return creds
        creds = _load_credentials_from_csv(Path("accounts.csv"), account_index)
        if creds:
            return creds
        raise CredentialsError(
            f"No credentials found for account index {account_index} in accounts.csv"
        )

    # Tier 3: Environment variables
    env_pk = os.environ.get("UNSANDBOX_PUBLIC_KEY")
    env_sk = os.environ.get("UNSANDBOX_SECRET_KEY")
    if env_pk and env_sk:
        return (env_pk, env_sk)

    # Tier 4: Default CSV lookup (UNSANDBOX_ACCOUNT env or index 0)
    default_index = _parse_account_env()
    unsandbox_dir = _get_unsandbox_dir()
    creds = _load_credentials_from_csv(unsandbox_dir / "accounts.csv", default_index)
    if creds:
        return creds

    creds = _load_credentials_from_csv(Path("accounts.csv"), default_index)
    if creds:
        return creds

    raise CredentialsError(
        "No credentials found. Please provide via:\n"
        "  1. Function arguments (public_key, secret_key)\n"
        "  2. --account N (select row from accounts.csv)\n"
        "  3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)\n"
        "  4. ~/.unsandbox/accounts.csv\n"
        "  5. ./accounts.csv"
    )


def _validate_path_segment(value: str, label: str = "resource ID") -> str:
    """Validate a single URL path segment and return its percent-encoded form."""
    if not isinstance(value, str) or not value or value in (".", ".."):
        raise ValueError(f"Invalid {label}: {value!r}")
    for ch in value:
        if ch in "/\\?#" or ch.isspace() or ord(ch) < 0x20 or ord(ch) == 0x7F:
            raise ValueError(f"Invalid {label}: {value!r}")
    return quote(value, safe="")


def _validate_base_url(url: str, name: str = "base URL") -> str:
    """Validate that a base URL uses http:// or https:// with a non-empty hostname."""
    if not isinstance(url, str) or not url.strip():
        raise ValueError(f"Invalid {name}: {url!r}")
    stripped = url.strip().rstrip("/")
    parsed = urlparse(stripped)
    if parsed.scheme not in ("http", "https") or not parsed.netloc or not parsed.hostname:
        raise ValueError(
            f"Invalid {name}: must use http:// or https:// with a non-empty hostname"
        )
    if parsed.username is not None or parsed.password is not None:
        raise ValueError(f"Invalid {name}: userinfo is not allowed in base URL")
    if parsed.query or parsed.fragment or any(
        ch.isspace() or ord(ch) < 0x20 or ord(ch) == 0x7F for ch in stripped
    ):
        raise ValueError(
            f"Invalid {name}: must not contain whitespace, control characters, query, or fragment"
        )
    return stripped


def _write_private_atomic(target: Path, content: str, mode: int = 0o600) -> None:
    """Atomically write content to target via an exclusive private random temp file."""
    if target.is_symlink():
        raise OSError(f"Refusing to write to symlink: {target}")
    tmp = target.with_name(f".{target.name}.{secrets.token_hex(8)}.tmp")
    flags = os.O_WRONLY | os.O_CREAT | os.O_EXCL | getattr(os, "O_NOFOLLOW", 0)
    fd = os.open(tmp, flags, mode)
    try:
        with os.fdopen(fd, "w") as f:
            f.write(content)
            f.flush()
            os.fsync(f.fileno())
        os.chmod(tmp, mode)
        if target.is_symlink():
            raise OSError(f"Refusing to write to symlink: {target}")
        os.replace(tmp, target)
    except Exception:
        try:
            tmp.unlink(missing_ok=True)
        except OSError:
            pass
        raise
    dir_fd = None
    try:
        dir_fd = os.open(target.parent, os.O_RDONLY | getattr(os, "O_DIRECTORY", 0))
        os.fsync(dir_fd)
    except OSError:
        pass
    finally:
        if dir_fd is not None:
            try:
                os.close(dir_fd)
            except OSError:
                pass


def _sign_request(
    secret_key: str,
    timestamp: int,
    method: str,
    path: str,
    body: Optional[str] = None,
) -> str:
    """
    Sign a request using HMAC-SHA256.

    Message format: "timestamp:METHOD:path:body"
    Returns: 64-character hex string
    """
    body_str = body or ""
    # The server verifies against the path without its query string
    # (conn.request_path), so sign only the part before '?'.
    path = path.split("?", 1)[0]
    message = f"{timestamp}:{method}:{path}:{body_str}"
    signature = hmac.new(
        secret_key.encode(),
        message.encode(),
        hashlib.sha256,
    ).hexdigest()
    return signature


def _make_request(
    method: str,
    path: str,
    public_key: str,
    secret_key: str,
    data: Optional[Dict[str, Any]] = None,
) -> Dict[str, Any]:
    """
    Make an authenticated HTTP request to the API.

    Raises requests.RequestException on network errors.
    Raises ValueError if response is not valid JSON.
    Raises DependencyError if requests is not installed.
    """
    _check_requests()
    base = _validate_base_url(API_BASE, "API_BASE")
    url = f"{base}{path}"
    timestamp = int(time.time())
    # Serialize once: the bytes we sign are the bytes we send ({} included)
    body = json.dumps(data) if data is not None else ""
    payload = body.encode("utf-8") if body and method != "GET" else None

    signature = _sign_request(secret_key, timestamp, method, path, body if payload else "")

    headers = {
        "Authorization": f"Bearer {public_key}",
        "X-Timestamp": str(timestamp),
        "X-Signature": signature,
        "Content-Type": "application/json",
    }

    if method == "GET":
        response = requests.get(url, headers=headers, timeout=120, allow_redirects=False)
    elif method == "POST":
        response = requests.post(url, headers=headers, data=payload, timeout=120, allow_redirects=False)
    elif method == "PUT":
        response = requests.put(url, headers=headers, data=payload, timeout=120, allow_redirects=False)
    elif method == "PATCH":
        response = requests.patch(url, headers=headers, data=payload, timeout=120, allow_redirects=False)
    elif method == "DELETE":
        response = requests.delete(url, headers=headers, data=payload, timeout=120, allow_redirects=False)
    else:
        raise ValueError(f"Unsupported HTTP method: {method}")

    _check_response(response)
    return _response_json(response)


def _make_request_with_sudo(
    method: str,
    path: str,
    public_key: str,
    secret_key: str,
    data: Optional[Dict[str, Any]] = None,
) -> Dict[str, Any]:
    """
    Make an authenticated HTTP request with sudo OTP challenge handling.

    If the server returns 428 (Precondition Required), prompts for OTP
    and retries the request with X-Sudo-OTP and X-Sudo-Challenge headers.

    Used for destructive operations: service destroy/unlock, snapshot delete/unlock,
    image delete/unlock.
    """
    import sys

    _check_requests()
    base = _validate_base_url(API_BASE, "API_BASE")
    url = f"{base}{path}"
    timestamp = int(time.time())
    # Serialize once: the bytes we sign are the bytes we send ({} included)
    body = json.dumps(data) if data is not None else ""
    payload = body.encode("utf-8") if body and method != "GET" else None

    signature = _sign_request(secret_key, timestamp, method, path, body if payload else "")

    headers = {
        "Authorization": f"Bearer {public_key}",
        "X-Timestamp": str(timestamp),
        "X-Signature": signature,
        "Content-Type": "application/json",
    }

    if method == "GET":
        response = requests.get(url, headers=headers, timeout=120, allow_redirects=False)
    elif method == "POST":
        response = requests.post(url, headers=headers, data=payload, timeout=120, allow_redirects=False)
    elif method == "PUT":
        response = requests.put(url, headers=headers, data=payload, timeout=120, allow_redirects=False)
    elif method == "PATCH":
        response = requests.patch(url, headers=headers, data=payload, timeout=120, allow_redirects=False)
    elif method == "DELETE":
        response = requests.delete(url, headers=headers, data=payload, timeout=120, allow_redirects=False)
    else:
        raise ValueError(f"Unsupported HTTP method: {method}")

    # Handle 428 sudo OTP challenge
    if response.status_code == 428:
        try:
            challenge_data = response.json()
            if isinstance(challenge_data, dict):
                raw_cid = challenge_data.get("challenge_id")
                challenge_id = str(raw_cid) if raw_cid is not None else ""
            else:
                challenge_id = ""
        except (ValueError, KeyError):
            challenge_id = ""

        if not sys.stdin or not getattr(sys.stdin, "isatty", lambda: False)():
            raise RuntimeError(
                "Sudo OTP confirmation required (HTTP 428), but stdin is not an interactive TTY"
            )

        print("\033[33mConfirmation required. Check your email for a one-time code.\033[0m", file=sys.stderr)
        try:
            otp = input("Enter OTP: ").strip()
        except (EOFError, KeyboardInterrupt):
            raise ValueError("Operation cancelled")

        if not otp:
            raise ValueError("Operation cancelled")

        # Retry with sudo headers
        retry_timestamp = int(time.time())
        retry_signature = _sign_request(secret_key, retry_timestamp, method, path, body if payload else "")

        retry_headers = {
            "Authorization": f"Bearer {public_key}",
            "X-Timestamp": str(retry_timestamp),
            "X-Signature": retry_signature,
            "Content-Type": "application/json",
            "X-Sudo-OTP": otp,
            "X-Sudo-Challenge": challenge_id,
        }

        if method == "GET":
            response = requests.get(url, headers=retry_headers, timeout=120, allow_redirects=False)
        elif method == "POST":
            response = requests.post(url, headers=retry_headers, data=payload, timeout=120, allow_redirects=False)
        elif method == "PUT":
            response = requests.put(url, headers=retry_headers, data=payload, timeout=120, allow_redirects=False)
        elif method == "PATCH":
            response = requests.patch(url, headers=retry_headers, data=payload, timeout=120, allow_redirects=False)
        elif method == "DELETE":
            response = requests.delete(url, headers=retry_headers, data=payload, timeout=120, allow_redirects=False)

    _check_response(response)
    return _response_json(response)


def _get_languages_cache_path() -> Path:
    """Get path to languages cache file."""
    return _get_unsandbox_dir() / "languages.json"


def _load_languages_cache() -> Optional[List[str]]:
    """Load languages from cache if valid (< 1 hour old)."""
    cache_path = _get_languages_cache_path()
    if not os.path.lexists(cache_path):
        return None

    try:
        # Symlink-refusing read; freshness comes from fstat of the opened fd.
        text, st = _read_nofollow(cache_path, max_bytes=1024 * 1024)
        data = json.loads(text)

        # Check if cache is fresh
        age_seconds = time.time() - st.st_mtime
        if age_seconds < LANGUAGES_CACHE_TTL:
            return data.get("languages")
    except Exception:
        pass

    return None


def _save_languages_cache(languages: List[str]) -> None:
    """Save languages to cache."""
    try:
        cache_path = _get_languages_cache_path()
        payload = json.dumps({"languages": languages, "timestamp": int(time.time())})
        _write_private_atomic(cache_path, payload)
    except Exception:
        pass  # Cache failures are non-fatal


OS_CHOICES = ("linux", "freebsd")


def _with_os(data: Dict[str, Any], target_os: Optional[str]) -> Dict[str, Any]:
    """Add "os" to a request body only when a target OS was given.

    Omitting the field keeps bodies byte-identical for API versions that predate it.
    """
    if target_os:
        value = target_os.lower()
        if value not in OS_CHOICES:
            raise ValueError(f"invalid os '{target_os}' (expected linux or freebsd)")
        data["os"] = value
    return data


def _with_execute_options(
    data: Dict[str, Any],
    env: Optional[Dict[str, str]] = None,
    input_files: Optional[List[Dict[str, str]]] = None,
    network_mode: Optional[str] = None,
    vcpu: Optional[int] = None,
) -> Dict[str, Any]:
    """Add optional execute fields (env, input_files, network_mode, vcpu) when set."""
    if env:
        data["env"] = dict(env)
    if input_files:
        data["input_files"] = list(input_files)
    if network_mode:
        data["network_mode"] = network_mode
    if vcpu:
        data["vcpu"] = int(vcpu)
    return data


def _build_cli_execute_options(args) -> Dict[str, Any]:
    """Build env/input_files/network_mode/vcpu from CLI -e/-f/-F/-n/-v flags."""
    import base64 as _b64

    env: Dict[str, str] = {}
    for item in getattr(args, "env", None) or []:
        if "=" not in item:
            print(f"Error: Invalid env format '{item}' (expected KEY=VAL)", file=sys.stderr)
            sys.exit(2)
        key, value = item.split("=", 1)
        env[key] = value

    input_files: List[Dict[str, str]] = []
    # -f: basename only (file lands in /tmp/); -F: relative path preserved
    for paths, keep_path in (
        (getattr(args, "file", None) or [], False),
        (getattr(args, "file_path", None) or [], True),
    ):
        for fpath in paths:
            try:
                with open(fpath, "rb") as ff:
                    encoded = _b64.b64encode(ff.read()).decode("ascii")
            except OSError as e:
                print(f"Error: Failed to read input file '{fpath}': {e}", file=sys.stderr)
                sys.exit(1)
            input_files.append({
                "filename": fpath if keep_path else os.path.basename(fpath),
                "content": encoded,
            })

    net_mode = getattr(args, "network", None)
    return {
        "env": env or None,
        "input_files": input_files or None,
        "network_mode": net_mode,
        "vcpu": getattr(args, "vcpu", None),
    }


def execute_code(
    language: str,
    code: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    target_os: Optional[str] = None,
    env: Optional[Dict[str, str]] = None,
    input_files: Optional[List[Dict[str, str]]] = None,
    network_mode: Optional[str] = None,
    vcpu: Optional[int] = None,
) -> Dict[str, Any]:
    """
    Execute code synchronously (blocks until completion).

    Args:
        language: Programming language (e.g., "python", "javascript", "go")
        code: Source code to execute
        public_key: Optional API key (uses credentials resolution if not provided)
        secret_key: Optional API secret (uses credentials resolution if not provided)
        target_os: Optional target OS, "linux" or "freebsd" (omitted = API default, linux)
        env: Optional dict of environment variables for the execution
        input_files: Optional list of dicts with "filename" and "content" (base64)
        network_mode: Optional network mode, "zerotrust" or "semitrusted"
        vcpu: Optional vCPU count (1-8)

    Returns:
        Response dict containing stdout, stderr, exit code, etc.

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    payload = _with_execute_options(
        _with_os({"language": language, "code": code}, target_os),
        env=env,
        input_files=input_files,
        network_mode=network_mode,
        vcpu=vcpu,
    )
    response = _make_request(
        "POST",
        "/execute",
        public_key,
        secret_key,
        payload,
    )

    # If we got a job_id, poll until completion
    job_id = response.get("job_id")
    status = response.get("status")

    terminal = ("completed", "failed", "timeout", "cancelled")
    if job_id and (
        ("stdout" not in response and status not in terminal)
        or status in ("pending", "running", "queued")
    ):
        return wait_for_job(job_id, public_key, secret_key)

    return response


def execute_async(
    language: str,
    code: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    target_os: Optional[str] = None,
) -> str:
    """
    Execute code asynchronously (returns immediately with job_id).

    Args:
        language: Programming language (e.g., "python", "javascript")
        code: Source code to execute
        public_key: Optional API key
        secret_key: Optional API secret
        target_os: Optional target OS, "linux" or "freebsd" (omitted = API default, linux)

    Returns:
        Job ID string

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    response = _make_request(
        "POST",
        "/execute/async",
        public_key,
        secret_key,
        _with_os({"language": language, "code": code}, target_os),
    )
    return response.get("job_id")


def get_job(
    job_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Get current status/result of a job (single poll, no waiting).

    Args:
        job_id: Job ID from execute_async()
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Job response dict

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("GET", f"/jobs/{_validate_path_segment(job_id, 'job_id')}", public_key, secret_key)


def wait_for_job(
    job_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    timeout: Optional[float] = DEFAULT_JOB_TIMEOUT,
) -> Dict[str, Any]:
    """
    Wait for job completion with exponential backoff polling.

    Polling delays (ms): [300, 450, 700, 900, 650, 1600, 2000, ...]
    Cumulative: 300, 750, 1450, 2350, 3000, 4600, 6600ms+

    Args:
        job_id: Job ID from execute_async()
        public_key: Optional API key
        secret_key: Optional API secret
        timeout: Maximum wait time in seconds (default: DEFAULT_JOB_TIMEOUT; None or <= 0 uses DEFAULT_JOB_TIMEOUT)

    Returns:
        Final job result when status is terminal (completed, failed, timeout, cancelled)

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
        TimeoutError: If timeout is exceeded before job completes
        RateLimitedError: HTTP 429 persisted past WAIT_JOB_MAX_429_RETRIES retries (.job_id set)
    """
    if timeout is None or timeout <= 0:
        timeout = DEFAULT_JOB_TIMEOUT
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    poll_count = 0
    rate_limited = 0  # consecutive HTTP 429 responses
    start_time = time.monotonic()

    while True:
        # Check timeout
        remaining = None
        if timeout is not None:
            elapsed = time.monotonic() - start_time
            remaining = timeout - elapsed
            if remaining <= 0:
                raise TimeoutError(f"Job {job_id} did not complete within {timeout} seconds")

        # Sleep before polling (capped to remaining timeout)
        delay_idx = min(poll_count, len(POLL_DELAYS_MS) - 1)
        delay = POLL_DELAYS_MS[delay_idx] / 1000.0
        if remaining is not None:
            delay = min(delay, remaining)
        time.sleep(delay)
        poll_count += 1

        try:
            response = get_job(job_id, public_key, secret_key)
        except RateLimitedError as e:
            # Transient 429: back off (Retry-After, else exponential) & poll again,
            # up to WAIT_JOB_MAX_429_RETRIES in a row; then surface it with our job ID.
            rate_limited += 1
            if rate_limited > WAIT_JOB_MAX_429_RETRIES:
                e.job_id = job_id
                raise
            backoff = e.retry_after if e.retry_after and e.retry_after > 0 else 2.0 ** rate_limited
            backoff = min(backoff, WAIT_JOB_429_BACKOFF_CAP)
            if timeout is not None:
                left = timeout - (time.monotonic() - start_time)
                if left <= 0:
                    e.job_id = job_id
                    raise
                backoff = min(backoff, left)
            time.sleep(backoff)
            continue
        rate_limited = 0
        status = response.get("status")

        if status in ("completed", "failed", "timeout", "cancelled"):
            # Some API versions nest stdout/stderr/exit_code/artifacts under
            # "result"; flatten them to top level, keeping status & job_id.
            nested = response.get("result")
            if "stdout" not in response and isinstance(nested, dict):
                response = {
                    **response,
                    **nested,
                    "status": response.get("status"),
                    "job_id": response.get("job_id", job_id),
                }
            return response

        # Still running, continue polling


def cancel_job(
    job_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Cancel a running job.

    Args:
        job_id: Job ID to cancel
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with cancellation confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("DELETE", f"/jobs/{_validate_path_segment(job_id, 'job_id')}", public_key, secret_key)


def list_jobs(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> List[Dict[str, Any]]:
    """
    List all jobs for the authenticated account.

    Args:
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        List of job dicts

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    response = _make_request("GET", "/jobs", public_key, secret_key)
    if isinstance(response, list):
        return response
    return response.get("jobs", [])


def get_languages(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> List[str]:
    """
    Get list of supported programming languages.

    Results are cached for 1 hour in ~/.unsandbox/languages.json

    Args:
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        List of language identifiers (e.g., ["python", "javascript", "go", ...])

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    # Try cache first
    cached = _load_languages_cache()
    if cached:
        return cached

    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    response = _make_request("GET", "/languages", public_key, secret_key)
    languages = response.get("languages", [])

    # Cache the result
    _save_languages_cache(languages)
    return languages


# Language detection mapping (file extension -> language)
_LANGUAGE_MAP = {
    # Matches detect_language_from_extension() in clients/c/src/un.c
    "py": "python",
    "js": "javascript", "mjs": "javascript", "cjs": "javascript",
    "ts": "typescript",
    "rb": "ruby",
    "php": "php",
    "pl": "perl", "pm": "perl",
    "raku": "raku", "rakumod": "raku", "p6": "raku", "pl6": "raku",
    "sh": "bash", "bash": "bash",
    "r": "r",
    "lua": "lua",
    "go": "go",
    "rs": "rust",
    "c": "c",
    "cpp": "cpp", "cc": "cpp", "cxx": "cpp",
    "java": "java",
    "kt": "kotlin", "kts": "kotlin",
    "m": "objc",
    "cs": "csharp",
    "fs": "fsharp", "fsx": "fsharp",
    "hs": "haskell",
    "ml": "ocaml",
    "clj": "clojure",
    "scm": "scheme", "ss": "scheme",
    "erl": "erlang",
    "ex": "elixir", "exs": "elixir",
    "jl": "julia",
    "d": "d",
    "nim": "nim",
    "zig": "zig",
    "v": "v",
    "cr": "crystal",
    "dart": "dart",
    "groovy": "groovy",
    "f": "fortran", "f90": "fortran", "f95": "fortran", "f03": "fortran", "f08": "fortran",
    "lisp": "commonlisp", "cl": "commonlisp",
    "lsp": "lumbda",
    "cob": "cobol", "cbl": "cobol",
    "tcl": "tcl",
    "awk": "awk",
    "pro": "prolog", "p": "prolog",
    "4th": "forth", "forth": "forth", "fth": "forth",
    "ps1": "powershell",
}


def detect_language(filename: str) -> Optional[str]:
    """
    Detect programming language from filename extension.

    Args:
        filename: Filename to detect language from (e.g., "script.py")

    Returns:
        Language identifier (e.g., "python") or None if unknown

    Examples:
        detect_language("hello.py")   # -> "python"
        detect_language("script.js")  # -> "javascript"
        detect_language("main.go")    # -> "go"
        detect_language("unknown")    # -> None
    """
    if not filename or "." not in filename:
        return None

    # Compound extensions first (case-insensitive): ".deno.ts" and
    # ".dotnet.cs" select a runtime that plain ".ts"/".cs" would not.
    lower = filename.lower()
    if lower.endswith(".deno.ts"):
        return "deno"
    if lower.endswith(".dotnet.cs"):
        return "dotnet"

    ext = filename.rsplit(".", 1)[-1].lower()
    if "/" in ext:  # a dot in a directory name ("pkg.d/run") is not an extension
        return None
    return _LANGUAGE_MAP.get(ext)


def session_snapshot(
    session_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    name: Optional[str] = None,
    hot: bool = False,
    ephemeral: Optional[bool] = None,
) -> str:
    """
    Create a snapshot of a session.

    Args:
        session_id: Session ID to snapshot
        public_key: Optional API key
        secret_key: Optional API secret
        name: Optional snapshot name
        hot: If True, snapshot the running session without stopping it
        ephemeral: Deprecated and ignored (the API never read it); use hot

    Returns:
        Snapshot ID

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    data: Dict[str, Any] = {"hot": bool(hot)}
    if name:
        data["name"] = name

    response = _make_request("POST", f"/sessions/{_validate_path_segment(session_id, 'session_id')}/snapshot", public_key, secret_key, data)
    return response.get("snapshot_id") or response.get("id")


def service_snapshot(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    name: Optional[str] = None,
    hot: bool = False,
) -> str:
    """
    Create a snapshot of a service.

    Args:
        service_id: Service ID to snapshot
        public_key: Optional API key
        secret_key: Optional API secret
        name: Optional snapshot name
        hot: If True, snapshot the running service without stopping it

    Returns:
        Snapshot ID

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    data: Dict[str, Any] = {"hot": bool(hot)}
    if name:
        data["name"] = name

    response = _make_request("POST", f"/services/{_validate_path_segment(service_id, 'service_id')}/snapshot", public_key, secret_key, data)
    return response.get("snapshot_id") or response.get("id")


def list_snapshots(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> List[Dict[str, Any]]:
    """
    List all snapshots.

    Args:
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        List of snapshot dicts

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    response = _make_request("GET", "/snapshots", public_key, secret_key)
    return response.get("snapshots", [])


def get_snapshot(
    snapshot_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Get details of a specific snapshot.

    Args:
        snapshot_id: Snapshot ID to get details for
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Snapshot details dict containing:
        - id: Snapshot ID
        - name: Snapshot name
        - type: "session" or "service"
        - source_id: Original resource ID
        - hot: Whether snapshot preserves running state
        - locked: Whether snapshot is locked
        - created_at: Creation timestamp
        - size_bytes: Size in bytes

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("GET", f"/snapshots/{_validate_path_segment(snapshot_id, 'snapshot_id')}", public_key, secret_key)


def restore_snapshot(
    snapshot_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Restore a snapshot (NEW).

    Args:
        snapshot_id: Snapshot ID to restore
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with restored resource info

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/snapshots/{_validate_path_segment(snapshot_id, 'snapshot_id')}/restore", public_key, secret_key, {})


def delete_snapshot(
    snapshot_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Delete a snapshot (NEW).

    Args:
        snapshot_id: Snapshot ID to delete
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with deletion confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request_with_sudo("DELETE", f"/snapshots/{_validate_path_segment(snapshot_id, 'snapshot_id')}", public_key, secret_key)


# =============================================================================
# Session Management Functions
# =============================================================================


def list_sessions(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> List[Dict[str, Any]]:
    """
    List all sessions for the authenticated account.

    Args:
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        List of session dicts containing id, container_name, status, etc.

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    response = _make_request("GET", "/sessions", public_key, secret_key)
    return response.get("sessions", [])


def get_session(
    session_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Get details of a specific session.

    Args:
        session_id: Session ID to get details for
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Session details dict

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("GET", f"/sessions/{_validate_path_segment(session_id, 'session_id')}", public_key, secret_key)


def _build_cli_input_files(args) -> Optional[List[Dict[str, str]]]:
    """Build base64-encoded input_files list from CLI -f/-F flags."""
    import base64 as _b64

    input_files: List[Dict[str, str]] = []
    basename_paths = list(getattr(args, "file", None) or []) + list(getattr(args, "files", None) or [])
    preserved_paths = list(getattr(args, "file_path", None) or []) + list(getattr(args, "files_path", None) or [])
    for paths, keep_path in ((basename_paths, False), (preserved_paths, True)):
        for fpath in paths:
            try:
                with open(fpath, "rb") as ff:
                    encoded = _b64.b64encode(ff.read()).decode("ascii")
            except OSError as e:
                print(f"Error: Failed to read input file '{fpath}': {e}", file=sys.stderr)
                sys.exit(1)
            input_files.append({
                "filename": fpath if keep_path else os.path.basename(fpath),
                "content": encoded,
            })
    return input_files or None


def create_session(
    language: Optional[str] = None,
    network_mode: str = "zerotrust",
    ttl: int = 3600,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    shell: Optional[str] = None,
    multiplexer: Optional[str] = None,
    vcpu: int = 1,
    target_os: Optional[str] = None,
    audit: bool = False,
    input_files: Optional[List[Dict[str, str]]] = None,
) -> Dict[str, Any]:
    """
    Create a new interactive session.

    Args:
        language: Optional programming language for the session
        network_mode: Network mode - "zerotrust" (default, no network) or "semitrusted" (with network)
        ttl: Time to live in seconds (default 3600)
        public_key: Optional API key
        secret_key: Optional API secret
        shell: Optional shell to use (e.g., "bash", "python3")
        multiplexer: Optional terminal multiplexer ("tmux" or "screen")
        vcpu: Number of vCPUs (1-8, default 1)
        target_os: Optional target OS, "linux" or "freebsd" (omitted = API default, linux)
        audit: Whether to record the session
        input_files: Optional list of dicts with "filename" and "content" (base64)

    Returns:
        Response dict containing session_id, container_name, etc.

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    data: Dict[str, Any] = {
        "network_mode": network_mode,
        "ttl": ttl,
    }
    if language:
        data["language"] = language
    if shell:
        data["shell"] = shell
    if multiplexer:
        data["multiplexer"] = multiplexer
    if vcpu > 1:
        data["vcpu"] = vcpu
    if audit:
        data["audit"] = True
    if input_files:
        data["input_files"] = list(input_files)
    _with_os(data, target_os)

    return _make_request("POST", "/sessions", public_key, secret_key, data)


def delete_session(
    session_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Delete/terminate a session.

    Args:
        session_id: Session ID to delete
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with deletion confirmation and optional artifacts

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("DELETE", f"/sessions/{_validate_path_segment(session_id, 'session_id')}", public_key, secret_key)


def freeze_session(
    session_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Freeze a session (pause execution, preserve state).

    Args:
        session_id: Session ID to freeze
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with freeze confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/sessions/{_validate_path_segment(session_id, 'session_id')}/freeze", public_key, secret_key, {})


def unfreeze_session(
    session_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Unfreeze a session (resume execution).

    Args:
        session_id: Session ID to unfreeze
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with unfreeze confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/sessions/{_validate_path_segment(session_id, 'session_id')}/unfreeze", public_key, secret_key, {})


def boost_session(
    session_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    vcpu: Optional[int] = None,
) -> Dict[str, Any]:
    """
    Boost a session (increase resources).

    Args:
        session_id: Session ID to boost
        public_key: Optional API key
        secret_key: Optional API secret
        vcpu: Optional target vCPU count (1-8)

    Returns:
        Response dict with boost confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid vcpu or response format
        CredentialsError: Missing credentials
    """
    payload: Dict[str, Any] = {}
    if vcpu is not None:
        if isinstance(vcpu, bool) or not isinstance(vcpu, int) or vcpu < 1 or vcpu > 8:
            raise ValueError("vcpu must be between 1 and 8")
        payload["vcpu"] = vcpu
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/sessions/{_validate_path_segment(session_id, 'session_id')}/boost", public_key, secret_key, payload)


def unboost_session(
    session_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Unboost a session (return to normal resources).

    Args:
        session_id: Session ID to unboost
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with unboost confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/sessions/{_validate_path_segment(session_id, 'session_id')}/unboost", public_key, secret_key, {})


def shell_session(
    session_id: str,
    command: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Execute a shell command in a session.

    Note: This is for one-off commands. For interactive shell access,
    use WebSocket connection to /sessions/{id}/shell.

    Args:
        session_id: Session ID to execute command in
        command: Shell command to execute
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with command output

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    response = _make_request(
        "POST",
        f"/sessions/{_validate_path_segment(session_id, 'session_id')}/execute",
        public_key,
        secret_key,
        # POST /sessions/:id/execute requires language + code; the legacy
        # {"command"} body is rejected with HTTP 400.
        {"language": "bash", "code": command},
    )
    if isinstance(response, dict):
        job_id = response.get("job_id")
        status = response.get("status")
        terminal = ("completed", "failed", "timeout", "cancelled")
        if job_id and (
            ("stdout" not in response and "output" not in response and status not in terminal)
            or status in ("pending", "running", "queued")
        ):
            _validate_path_segment(job_id, "job_id")
            response = wait_for_job(job_id, public_key, secret_key)
            if isinstance(response, dict):
                nested = response.get("result")
                if "stdout" not in response and "output" not in response and isinstance(nested, dict):
                    response = {
                        **response,
                        **nested,
                        "status": response.get("status"),
                        "job_id": response.get("job_id", job_id),
                    }
    return response


# =============================================================================
# Service Management Functions
# =============================================================================


def list_services(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> List[Dict[str, Any]]:
    """
    List all services for the authenticated account.

    Args:
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        List of service dicts containing id, name, status, ports, etc.

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    response = _make_request("GET", "/services", public_key, secret_key)
    return response.get("services", [])


def create_service(
    name: str,
    ports: Optional[List[int]] = None,
    bootstrap: Optional[str] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    network_mode: str = "semitrusted",
    custom_domains: Optional[List[str]] = None,
    vcpu: int = 1,
    service_type: Optional[str] = None,
    unfreeze_on_demand: bool = False,
    golden_image: Optional[str] = None,
    input_files: Optional[List[Dict[str, str]]] = None,
    target_os: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Create a new persistent service.

    Args:
        name: Service name (used for subdomain: name.on.unsandbox.com)
        ports: List of ports to expose (e.g., [80, 443])
        bootstrap: Bootstrap script content, URL, or inline command
        public_key: Optional API key
        secret_key: Optional API secret
        network_mode: Network mode (default "semitrusted" for services)
        custom_domains: Optional list of custom domain names
        vcpu: Number of vCPUs (1-8, default 1)
        service_type: Optional service type for SRV records (e.g., "minecraft")
        unfreeze_on_demand: If True, automatically unfreeze service on incoming requests
        golden_image: Optional LXD image alias (e.g., "golden-alpine-3.24")
        input_files: Optional list of dicts with "filename" and "content" (base64)
        target_os: Optional target OS, "linux" or "freebsd" (omitted = API default, linux)

    Returns:
        Response dict containing service_id, etc.

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    data: Dict[str, Any] = {
        "name": name,
        "network_mode": network_mode,
    }
    if ports:
        data["ports"] = ports
    if bootstrap:
        # Check if it looks like a URL
        if bootstrap.startswith("http://") or bootstrap.startswith("https://"):
            data["bootstrap"] = bootstrap
        else:
            data["bootstrap_content"] = bootstrap
    if custom_domains:
        data["custom_domains"] = custom_domains
    if vcpu > 1:
        data["vcpu"] = vcpu
    if service_type:
        data["service_type"] = service_type
    if unfreeze_on_demand:
        data["unfreeze_on_demand"] = unfreeze_on_demand
    if golden_image:
        data["golden_image"] = golden_image
    if input_files:
        data["input_files"] = input_files
    _with_os(data, target_os)

    return _make_request("POST", "/services", public_key, secret_key, data)


def get_service(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Get details of a specific service.

    Args:
        service_id: Service ID to get details for
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Service details dict

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("GET", f"/services/{_validate_path_segment(service_id, 'service_id')}", public_key, secret_key)


def update_service(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    vcpu: Optional[int] = None,
    **kwargs,
) -> Dict[str, Any]:
    """
    Update a service (e.g., resize vCPU/memory).

    Args:
        service_id: Service ID to update
        public_key: Optional API key
        secret_key: Optional API secret
        vcpu: Optional new vCPU count (1-8)
        **kwargs: Additional fields to update

    Returns:
        Response dict with update confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    data: Dict[str, Any] = {}
    if vcpu is not None:
        data["vcpu"] = vcpu
    data.update(kwargs)

    return _make_request("PATCH", f"/services/{_validate_path_segment(service_id, 'service_id')}", public_key, secret_key, data)


def delete_service(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Delete/destroy a service.

    Args:
        service_id: Service ID to delete
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with deletion confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request_with_sudo("DELETE", f"/services/{_validate_path_segment(service_id, 'service_id')}", public_key, secret_key)


def freeze_service(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Freeze a service (pause execution, preserve state).

    Args:
        service_id: Service ID to freeze
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with freeze confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/services/{_validate_path_segment(service_id, 'service_id')}/freeze", public_key, secret_key, {})


def unfreeze_service(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Unfreeze a service (resume execution).

    Args:
        service_id: Service ID to unfreeze
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with unfreeze confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/services/{_validate_path_segment(service_id, 'service_id')}/unfreeze", public_key, secret_key, {})


def lock_service(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Lock a service to prevent accidental deletion.

    Args:
        service_id: Service ID to lock
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with lock confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/services/{_validate_path_segment(service_id, 'service_id')}/lock", public_key, secret_key, {})


def unlock_service(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Unlock a service to allow deletion.

    Args:
        service_id: Service ID to unlock
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with unlock confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request_with_sudo("POST", f"/services/{_validate_path_segment(service_id, 'service_id')}/unlock", public_key, secret_key, {})


def update_service_domains(
    service_id: str,
    domains: list,
    action: str = "custom_domains",
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Update custom domains for a service.

    Args:
        service_id: Service ID
        domains: List of domain strings
        action: "custom_domains" (replace), "add" (merge), or "remove" (subtract)
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with updated domains
    """
    if action not in ("custom_domains", "add", "remove"):
        raise ValueError(f"Invalid action '{action}': must be 'custom_domains', 'add', or 'remove'")
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("PUT", f"/services/{_validate_path_segment(service_id, 'service_id')}/domains", public_key, secret_key, {action: domains})


def set_unfreeze_on_demand(
    service_id: str,
    enabled: bool,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Enable or disable automatic unfreezing on incoming requests.

    When enabled, a frozen service will automatically wake up when it
    receives an incoming HTTP request.

    Args:
        service_id: Service ID to configure
        enabled: True to enable auto-unfreeze, False to disable
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with update confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request(
        "PATCH",
        f"/services/{_validate_path_segment(service_id, 'service_id')}",
        public_key,
        secret_key,
        {"unfreeze_on_demand": enabled},
    )


def set_show_freeze_page(
    service_id: str,
    enabled: bool,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Enable or disable freeze page display for a service.

    When disabled, frozen services return a JSON error response instead of
    displaying the payment/unfreeze page to visitors.

    Args:
        service_id: Service ID to configure
        enabled: True to show freeze page, False to return JSON error
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with update confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request(
        "PATCH",
        f"/services/{_validate_path_segment(service_id, 'service_id')}",
        public_key,
        secret_key,
        {"show_freeze_page": enabled},
    )


def get_service_logs(
    service_id: str,
    all_logs: bool = False,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Get bootstrap/runtime logs for a service.

    Args:
        service_id: Service ID to get logs for
        all_logs: If True, get all logs; if False, get last ~9000 lines (tail)
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict containing "log" field with log content

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    path = f"/services/{_validate_path_segment(service_id, 'service_id')}/logs"
    if all_logs:
        path += "?all=true"
    return _make_request("GET", path, public_key, secret_key)


def get_service_env(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Get environment vault status for a service.

    Returns metadata about the vault (has_vault, count, updated_at)
    but NOT the actual secrets. Use export_service_env to retrieve secrets.

    Args:
        service_id: Service ID to get env status for
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with has_vault, count, updated_at fields

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("GET", f"/services/{_validate_path_segment(service_id, 'service_id')}/env", public_key, secret_key)


def set_service_env(
    service_id: str,
    env_dict: Dict[str, str],
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Set environment variables for a service.

    Replaces the entire environment vault with the provided variables.
    Variables are encrypted at rest and injected into the container.

    Args:
        service_id: Service ID to set env for
        env_dict: Dictionary of environment variables (KEY: VALUE)
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with count of variables set

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    # PUT /services/{id}/env takes JSON {"env": {KEY: value, ...}}
    return _make_request(
        "PUT",
        f"/services/{_validate_path_segment(service_id, 'service_id')}/env",
        public_key,
        secret_key,
        {"env": dict(env_dict)},
    )


def delete_service_env(
    service_id: str,
    keys: Optional[List[str]] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Delete environment vault for a service.

    Args:
        service_id: Service ID to delete env from
        keys: Individual key deletion is not supported by DELETE /services/:id/env;
            passing a non-None value raises NotImplementedError to prevent accidental
            full-vault deletion.
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with deletion confirmation

    Raises:
        NotImplementedError: When keys is not None
        ValueError: Invalid service_id or response format
        requests.RequestException: Network errors
        CredentialsError: Missing credentials
    """
    if keys is not None:
        raise NotImplementedError(
            "Deleting individual keys is not supported by DELETE /services/:id/env; "
            "export with export_service_env, edit locally, and call set_service_env"
        )
    sid = _validate_path_segment(service_id, "service_id")
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    path = f"/services/{sid}/env"
    return _make_request("DELETE", path, public_key, secret_key)


def export_service_env(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Export environment vault secrets for a service.

    Requires HMAC authentication to prove ownership.
    Returns the actual secret values in .env format.

    Args:
        service_id: Service ID to export env from
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict containing "env" field with KEY=VALUE content

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/services/{_validate_path_segment(service_id, 'service_id')}/env/export", public_key, secret_key, {})


def redeploy_service(
    service_id: str,
    bootstrap: Optional[str] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    input_files: Optional[List[Dict[str, str]]] = None,
) -> Dict[str, Any]:
    """
    Redeploy a service (re-run bootstrap script).

    Bootstrap scripts should be idempotent for proper upgrade behavior.

    Args:
        service_id: Service ID to redeploy
        bootstrap: Optional new bootstrap script/URL (uses existing if not provided)
        public_key: Optional API key
        secret_key: Optional API secret
        input_files: Optional list of dicts with "filename" and "content" (base64)

    Returns:
        Response dict with redeploy confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    data: Dict[str, Any] = {}
    if bootstrap:
        if bootstrap.startswith("http://") or bootstrap.startswith("https://"):
            data["bootstrap"] = bootstrap
        else:
            data["bootstrap_content"] = bootstrap
    if input_files:
        data["input_files"] = input_files

    return _make_request("POST", f"/services/{_validate_path_segment(service_id, 'service_id')}/redeploy", public_key, secret_key, data)


def execute_in_service(
    service_id: str,
    command: str,
    timeout: int = 30000,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Execute a command in a running service container.

    Uses async job polling for long-running commands.

    Args:
        service_id: Service ID to execute command in
        command: Shell command to execute
        timeout: Command timeout in milliseconds (default 30000)
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with job_id for async polling, or direct result

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    response = _make_request(
        "POST",
        f"/services/{_validate_path_segment(service_id, 'service_id')}/execute",
        public_key,
        secret_key,
        {"command": command, "timeout": timeout},
    )
    if isinstance(response, dict):
        job_id = response.get("job_id")
        status = response.get("status")
        terminal = ("completed", "failed", "timeout", "cancelled")
        if job_id and (
            ("stdout" not in response and "output" not in response and status not in terminal)
            or status in ("pending", "running", "queued")
        ):
            _validate_path_segment(job_id, "job_id")
            response = wait_for_job(job_id, public_key, secret_key)
            if isinstance(response, dict):
                nested = response.get("result")
                if "stdout" not in response and "output" not in response and isinstance(nested, dict):
                    response = {
                        **response,
                        **nested,
                        "status": response.get("status"),
                        "job_id": response.get("job_id", job_id),
                    }
    return response


def resize_service(
    service_id: str,
    vcpu: int,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Resize a service's vCPU allocation.

    Args:
        service_id: Service ID to resize
        vcpu: Number of vCPUs (1-8 typically)
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with updated service info

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request(
        "PATCH",
        f"/services/{_validate_path_segment(service_id, 'service_id')}",
        public_key,
        secret_key,
        {"vcpu": vcpu},
    )


# =============================================================================
# Service Fork & Cron, Key Self, Buy Credit & Invoices (parity with un.c / un.h)
# =============================================================================

# Coins POST {portal}/api/invoices accepts, with each one's minimum in USD.
INVOICE_COIN_MINIMUMS: Dict[str, int] = {"CARD": 20, "BTC": 20, "LTC": 10, "XMR": 10, "DOGE": 10}
_INVOICE_MAX_USD = 1000000


def _portal_base_url(portal_base: Optional[str] = None) -> str:
    """Portal base: explicit arg, else UNSANDBOX_PORTAL_URL, else https://unsandbox.com.
    Must be http(s)://, no whitespace/quotes/angle brackets; trailing slashes stripped."""
    base = portal_base or os.environ.get("UNSANDBOX_PORTAL_URL") or "https://unsandbox.com"
    if not isinstance(base, str) or not (base.startswith("https://") or base.startswith("http://")):
        raise ValueError(f"Invalid portal URL: {base!r} (must start with http:// or https://)")
    if any(ord(ch) <= 0x20 or ord(ch) == 0x7F or ch in "'\"<>" for ch in base):
        raise ValueError(f"Invalid portal URL: {base!r}")
    return base.rstrip("/")


def buy_credit_url(public_key: Optional[str] = None, portal_base: Optional[str] = None) -> str:
    """
    Build the portal buy-credit URL for a public key (pure helper, no network).

    Returns "{portal_base}/buy-credit?key={percent-encoded public_key}", or
    "{portal_base}/buy-credit" when public_key is empty. portal_base defaults to
    UNSANDBOX_PORTAL_URL, else https://unsandbox.com.
    """
    base = _portal_base_url(portal_base)
    if not public_key:
        return f"{base}/buy-credit"
    return f"{base}/buy-credit?key={quote(str(public_key), safe='')}"


def _fork_ports(ports) -> List[int]:
    """Ports as a list of ints from a list/tuple or a comma-separated string."""
    if isinstance(ports, str):
        items = [p.strip() for p in ports.split(",")]
    else:
        items = list(ports)
    if not items:
        raise ValueError(f"Invalid ports list: {ports!r}")
    out: List[int] = []
    for p in items:
        if isinstance(p, bool):
            raise ValueError(f"Invalid ports list: {ports!r}")
        if isinstance(p, str):
            s = p.strip()
            if not s or not s.isascii() or not s.isdigit():
                raise ValueError(f"Invalid ports list: {ports!r}")
            n = int(s)
        elif isinstance(p, int):
            n = p
        else:
            raise ValueError(f"Invalid ports list: {ports!r}")
        if n < 1 or n > 65535:
            raise ValueError(f"Invalid ports list: {ports!r}")
        out.append(n)
    return out


def _parse_cli_ports(raw: str) -> List[int]:
    """Parse and validate a comma-separated --ports CLI argument."""
    try:
        return _fork_ports(raw)
    except ValueError as e:
        print(f"Error: {e}", file=sys.stderr)
        sys.exit(2)


def _fork_body(name=None, ports=None, vcpu=None, network=None, start=None) -> Dict[str, Any]:
    """Body for POST /services/{id}/fork carrying only the fields given."""
    body: Dict[str, Any] = {}
    if name:
        body["name"] = name
    if ports is not None and ports != "" and not (isinstance(ports, (list, tuple)) and len(ports) == 0):
        body["ports"] = _fork_ports(ports)
    if vcpu is not None:
        if isinstance(vcpu, bool) or not isinstance(vcpu, int) or vcpu < 1 or vcpu > 8:
            raise ValueError(f"vcpu must be an integer 1-8 (got {vcpu!r})")
        body["vcpu"] = vcpu
    if network is not None and network != "":
        if network not in ("zerotrust", "semitrusted"):
            raise ValueError(f"network must be 'zerotrust' or 'semitrusted' (got {network!r})")
        body["network_mode"] = network
    if start is not None:
        body["start"] = bool(start)
    return body


def _validate_max_unattended(max_unattended) -> Optional[int]:
    """Validate optional max_unattended (strict int in 1..100, rejecting bool/float/out-of-range)."""
    if max_unattended is None:
        return None
    if isinstance(max_unattended, bool) or not isinstance(max_unattended, int):
        raise ValueError(
            f"max_unattended must be an integer between 1 and 100 (got {max_unattended!r})"
        )
    if max_unattended < 1 or max_unattended > 100:
        raise ValueError(
            f"max_unattended must be between 1 and 100 (got {max_unattended})"
        )
    return max_unattended


def _cron_set_body(schedule, command=None, max_unattended=None) -> Dict[str, Any]:
    """Body for PUT /services/{id}/cron. schedule may be a list of
    {"schedule", "command"} entries instead of a single schedule string."""
    if isinstance(schedule, (list, tuple)):
        entries = []
        for e in schedule:
            s, c = (e.get("schedule"), e.get("command")) if isinstance(e, dict) else (None, None)
            if not s or not c:
                raise ValueError("Schedule and command are required")
            entries.append({"schedule": s, "command": c})
        if not entries:
            raise ValueError("Schedule and command are required")
    else:
        if not schedule or not command:
            raise ValueError("Schedule and command are required")
        entries = [{"schedule": schedule, "command": command}]
    body: Dict[str, Any] = {"entries": entries}
    mu = _validate_max_unattended(max_unattended)
    if mu is not None:
        body["max_unattended"] = mu
    return body


def _cron_sync_body(max_unattended=None) -> Dict[str, Any]:
    """Body for PUT /services/{id}/cron that re-reads /etc/crontabs/root in the service."""
    body: Dict[str, Any] = {"sync_crontab": True}
    mu = _validate_max_unattended(max_unattended)
    if mu is not None:
        body["max_unattended"] = mu
    return body


def _invoice_public_key(public_key: Optional[str]) -> Optional[str]:
    """Explicit public key, else the resolved one when credentials exist, else None."""
    if public_key:
        return public_key
    try:
        return _resolve_credentials()[0]
    except Exception:
        return os.environ.get("UNSANDBOX_PUBLIC_KEY") or None


def _invoice_body(amount_usd, payment_method: str, public_key: Optional[str]) -> Dict[str, Any]:
    """Validate an invoice request (coin, whole-USD amount, minimum, CARD key) and build its body."""
    coin = str(payment_method or "CARD").strip().upper()
    min_usd = INVOICE_COIN_MINIMUMS.get(coin)
    if not min_usd:
        raise ValueError(
            f"payment_method must be one of CARD, LTC, XMR, DOGE, BTC (got {payment_method!r})"
        )
    if isinstance(amount_usd, bool):
        raise ValueError(f"amount_usd must be a positive whole USD amount (got {amount_usd!r})")
    if isinstance(amount_usd, float) and amount_usd.is_integer():
        amount_usd = int(amount_usd)
    elif isinstance(amount_usd, str) and amount_usd.strip().isdigit():
        amount_usd = int(amount_usd.strip())
    if not isinstance(amount_usd, int) or amount_usd <= 0 or amount_usd > _INVOICE_MAX_USD:
        raise ValueError(f"amount_usd must be a positive whole USD amount (got {amount_usd!r})")
    if amount_usd < min_usd:
        raise ValueError(f"minimum purchase with {coin} is ${min_usd} (got ${amount_usd})")
    if coin == "CARD" and not public_key:
        raise ValueError("payment_method CARD needs a public key to credit")
    body: Dict[str, Any] = {"amount_usd": amount_usd, "payment_method": coin}
    if public_key:
        body["public_key"] = public_key
    return body

def service_fork(
    service_id: str,
    name: Optional[str] = None,
    ports=None,
    vcpu: Optional[int] = None,
    network: Optional[str] = None,
    start: Optional[bool] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Fork a running service into a new service (POST /services/{id}/fork).

    Args:
        service_id: Service ID to fork
        name: Optional name for the fork
        ports: Optional ports (list of ints or comma-separated string)
        vcpu: Optional vCPU count (1-8)
        network: Optional network mode ("zerotrust" or "semitrusted")
        start: Optional; False creates the fork without starting it
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict describing the new service (id, forked_from, fork_ms, ...)
    """
    sid = _validate_path_segment(service_id, "service_id")
    body = _fork_body(name, ports, vcpu, network, start)
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request(
        "POST",
        f"/services/{sid}/fork",
        public_key,
        secret_key,
        body,
    )


def service_cron_get(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """Get a service's cron entries (GET /services/{id}/cron)."""
    sid = _validate_path_segment(service_id, "service_id")
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request(
        "GET",
        f"/services/{sid}/cron",
        public_key,
        secret_key,
    )


def service_cron_set(
    service_id: str,
    schedule,
    command: Optional[str] = None,
    max_unattended: Optional[int] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Set a service's cron entries (PUT /services/{id}/cron).

    Body: {"entries": [{"schedule": schedule, "command": command}]} plus
    "max_unattended" when given. schedule may instead be a list of
    {"schedule": ..., "command": ...} dicts (command is then ignored).
    """
    sid = _validate_path_segment(service_id, "service_id")
    body = _cron_set_body(schedule, command, max_unattended)
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request(
        "PUT",
        f"/services/{sid}/cron",
        public_key,
        secret_key,
        body,
    )


def service_cron_sync(
    service_id: str,
    max_unattended: Optional[int] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """Load cron entries from /etc/crontabs/root in the service
    (PUT /services/{id}/cron with {"sync_crontab": true})."""
    sid = _validate_path_segment(service_id, "service_id")
    body = _cron_sync_body(max_unattended)
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request(
        "PUT",
        f"/services/{sid}/cron",
        public_key,
        secret_key,
        body,
    )


def service_cron_clear(
    service_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """Remove all of a service's cron entries (DELETE /services/{id}/cron)."""
    sid = _validate_path_segment(service_id, "service_id")
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request(
        "DELETE",
        f"/services/{sid}/cron",
        public_key,
        secret_key,
    )


# =============================================================================
# Additional Snapshot Functions
# =============================================================================


def lock_snapshot(
    snapshot_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Lock a snapshot to prevent accidental deletion.

    Args:
        snapshot_id: Snapshot ID to lock
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with lock confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/snapshots/{_validate_path_segment(snapshot_id, 'snapshot_id')}/lock", public_key, secret_key, {})


def unlock_snapshot(
    snapshot_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Unlock a snapshot to allow deletion.

    Args:
        snapshot_id: Snapshot ID to unlock
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with unlock confirmation

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request_with_sudo("POST", f"/snapshots/{_validate_path_segment(snapshot_id, 'snapshot_id')}/unlock", public_key, secret_key, {})


def clone_snapshot(
    snapshot_id: str,
    clone_type: str = "session",
    name: Optional[str] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    shell: Optional[str] = None,
    ports: Optional[List[int]] = None,
) -> Dict[str, Any]:
    """
    Clone a snapshot to create a new session or service.

    Args:
        snapshot_id: Snapshot ID to clone from
        clone_type: Type of resource to create ("session" or "service")
        name: Optional name for the new resource
        public_key: Optional API key
        secret_key: Optional API secret
        shell: Optional shell for session clones
        ports: Optional ports list for service clones

    Returns:
        Response dict containing session_id or service_id

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    data: Dict[str, Any] = {"type": clone_type}
    if name:
        data["name"] = name
    if shell:
        data["shell"] = shell
    if ports:
        data["ports"] = ports

    return _make_request("POST", f"/snapshots/{_validate_path_segment(snapshot_id, 'snapshot_id')}/clone", public_key, secret_key, data)


# =============================================================================
# Images (LXD Container Images)
# =============================================================================


def image_publish(
    source_type: str,
    source_id: str,
    name: Optional[str] = None,
    description: Optional[str] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Publish a service or snapshot as a portable LXD image.

    Images are independent of containers and survive service deletion.
    They can be shared with other users or made public.

    Args:
        source_type: Type of source ("service" or "snapshot")
        source_id: ID of the service or snapshot to publish
        name: Optional friendly name for the image
        description: Optional description
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict containing:
        - id: Image ID (unsb-image-xxxx-xxxx-xxxx-xxxx)
        - name: Image name
        - fingerprint: LXD image fingerprint
        - size_bytes: Image size in bytes

    Example:
        >>> img = image_publish("service", "unsb-service-xxxx")
        >>> print(img["id"])
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    data: Dict[str, Any] = {"source_type": source_type, "source_id": source_id}
    if name:
        data["name"] = name
    if description:
        data["description"] = description
    return _make_request("POST", "/images", public_key, secret_key, data)


def list_images(
    filter_type: Optional[str] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    List images accessible to this API key.

    By default lists all accessible images (owned + shared + public).
    Use filter_type to narrow results.

    Args:
        filter_type: Optional filter - "owned", "shared", or "public"
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict containing:
        - images: List of image objects
        - count: Total number of images

    Example:
        >>> result = list_images()
        >>> for img in result["images"]:
        ...     print(f"{img['id']}: {img['name']} ({img['access']})")
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    endpoint = "/images"
    if filter_type:
        endpoint = f"/images/{_validate_path_segment(filter_type, 'filter_type')}"
    return _make_request("GET", endpoint, public_key, secret_key)


def list_owned_images(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    List images owned by this API key (GET /images/owned).

    Returns:
        Response dict containing an "images" list
    """
    return list_images("owned", public_key=public_key, secret_key=secret_key)


def list_shared_images(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    List images shared with this API key (GET /images/shared).

    Returns:
        Response dict containing an "images" list
    """
    return list_images("shared", public_key=public_key, secret_key=secret_key)


def list_public_images(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    List images marked public (GET /images/public).

    Returns:
        Response dict containing an "images" list
    """
    return list_images("public", public_key=public_key, secret_key=secret_key)


def get_image(
    image_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Get details of a specific image.

    Args:
        image_id: Image ID
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict containing image details:
        - id, name, description, fingerprint
        - source_type, source_id
        - size_bytes, locked, visibility
        - trusted_keys, created_at
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("GET", f"/images/{_validate_path_segment(image_id, 'image_id')}", public_key, secret_key)


def delete_image(
    image_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Delete an image.

    Cannot delete locked images - unlock first.

    Args:
        image_id: Image ID to delete
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with deletion confirmation
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request_with_sudo("DELETE", f"/images/{_validate_path_segment(image_id, 'image_id')}", public_key, secret_key)


def lock_image(
    image_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Lock an image to prevent accidental deletion.

    Args:
        image_id: Image ID to lock
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with lock status
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/images/{_validate_path_segment(image_id, 'image_id')}/lock", public_key, secret_key, {})


def unlock_image(
    image_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Unlock an image to allow deletion.

    Args:
        image_id: Image ID to unlock
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with unlock confirmation
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request_with_sudo("POST", f"/images/{_validate_path_segment(image_id, 'image_id')}/unlock", public_key, secret_key, {})


def set_image_visibility(
    image_id: str,
    visibility: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Set image visibility.

    Args:
        image_id: Image ID
        visibility: One of "private", "unlisted", or "public"
            - private: Only owner can see/use
            - unlisted: Hidden but can be shared via trusted_keys
            - public: Visible to all users (marketplace)
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with updated image info
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/images/{_validate_path_segment(image_id, 'image_id')}/visibility", public_key, secret_key, {"visibility": visibility})


def grant_image_access(
    image_id: str,
    trusted_api_key: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Grant access to an image for another API key.

    Works for private/unlisted images. Public images are already accessible.

    Args:
        image_id: Image ID
        trusted_api_key: Public key of the user to grant access
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with updated trusted_keys list
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/images/{_validate_path_segment(image_id, 'image_id')}/grant", public_key, secret_key, {"api_key": trusted_api_key})


def revoke_image_access(
    image_id: str,
    trusted_api_key: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Revoke access to an image from another API key.

    Args:
        image_id: Image ID
        trusted_api_key: Public key of the user to revoke access
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with updated trusted_keys list
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("POST", f"/images/{_validate_path_segment(image_id, 'image_id')}/revoke", public_key, secret_key, {"api_key": trusted_api_key})


def list_image_trusted(
    image_id: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    List all API keys that have access to an image.

    Args:
        image_id: Image ID
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict containing:
        - trusted_keys: List of API public keys with access
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("GET", f"/images/{_validate_path_segment(image_id, 'image_id')}/trusted", public_key, secret_key)


def transfer_image(
    image_id: str,
    to_api_key: str,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Transfer image ownership to another API key.

    This is a database-only operation - the LXD image stays on the same node.

    Args:
        image_id: Image ID to transfer
        to_api_key: Public key of the recipient
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with updated owner info
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request_with_sudo("POST", f"/images/{_validate_path_segment(image_id, 'image_id')}/transfer", public_key, secret_key, {"to_api_key": to_api_key})


def spawn_from_image(
    image_id: str,
    name: Optional[str] = None,
    ports: Optional[List[int]] = None,
    bootstrap: Optional[str] = None,
    network_mode: str = "zerotrust",
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Create a new service from an image.

    Spawns a new container using the image as the base.

    Args:
        image_id: Image ID to spawn from
        name: Optional service name
        ports: Optional list of ports to expose
        bootstrap: Optional bootstrap script (image may already have app)
        network_mode: "zerotrust" or "semitrusted"
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict containing service info with source_image field

    Example:
        >>> svc = spawn_from_image("unsb-image-xxxx", name="my-app", ports=[8080])
        >>> print(svc["service_id"])
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    data: Dict[str, Any] = {"network_mode": network_mode}
    if name:
        data["name"] = name
    if ports:
        data["ports"] = ports
    if bootstrap:
        data["bootstrap"] = bootstrap
    return _make_request("POST", f"/images/{_validate_path_segment(image_id, 'image_id')}/spawn", public_key, secret_key, data)


def clone_image(
    image_id: str,
    name: Optional[str] = None,
    description: Optional[str] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Clone an image to create a copy owned by you.

    The clone inherits the source image's content but:
    - Gets a new unique ID
    - Is owned by the requesting user
    - Starts as private visibility
    - Has empty trusted_keys

    Args:
        image_id: Image ID to clone
        name: Optional name for the clone
        description: Optional description
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict containing new image info
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    data: Dict[str, Any] = {}
    if name:
        data["name"] = name
    if description:
        data["description"] = description
    return _make_request("POST", f"/images/{_validate_path_segment(image_id, 'image_id')}/clone", public_key, secret_key, data)


# =============================================================================
# Key Validation
# =============================================================================



def validate_keys(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Validate API keys against the portal.

    Checks if the keys are valid, not expired, and not suspended.

    Args:
        public_key: Optional API key
        secret_key: Optional API secret

    Returns:
        Response dict with validation result:
        - valid: True if keys are valid
        - tier: Account tier level
        - expires_at: Expiration timestamp (if applicable)
        - reason: Reason for invalid status (if applicable)

    Raises:
        requests.RequestException: Network errors
        ValueError: Invalid response format
        CredentialsError: Missing credentials
    """
    _check_requests()
    public_key, secret_key = _resolve_credentials(public_key, secret_key)

    base = _validate_base_url(API_BASE, "API_BASE")
    url = f"{base}/keys/validate"
    timestamp = int(time.time())
    body = ""

    signature = _sign_request(secret_key, timestamp, "POST", "/keys/validate", body)

    headers = {
        "Authorization": f"Bearer {public_key}",
        "X-Timestamp": str(timestamp),
        "X-Signature": signature,
        "Content-Type": "application/json",
    }

    response = requests.post(url, headers=headers, data=body, timeout=30, allow_redirects=False)
    _check_response(response)
    return _response_json(response)


def keys_self(
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Get our key's account details (GET /keys/self, HMAC-signed).

    Returns the parsed JSON object: paid, billing, balance_usd,
    concurrency_max, features, free_allowance, buy_credit_url, fund, ...
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    return _make_request("GET", "/keys/self", public_key, secret_key)


def create_invoice(
    amount_usd: int,
    payment_method: str = "CARD",
    public_key: Optional[str] = None,
    portal_base: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Create a credit invoice: POST {portal_base}/api/invoices (portal host, no HMAC;
    the public key only names whose credit to fund, the secret key is never sent).

    Args:
        amount_usd: Whole USD amount (min $20 CARD/BTC, $10 LTC/XMR/DOGE)
        payment_method: CARD (default), BTC, LTC, XMR or DOGE (case-insensitive)
        public_key: Key to credit; defaults to the resolved public key when available
                    (required for CARD)
        portal_base: Portal URL; defaults to UNSANDBOX_PORTAL_URL, else https://unsandbox.com

    Returns:
        Parsed JSON (id/invoice_id, checkout_url or payment_address, status_url,
        handoff_message, ...)

    Raises:
        ValueError: Unsupported coin, invalid amount, below minimum, or CARD without key
    """
    base = _portal_base_url(portal_base)
    body = _invoice_body(amount_usd, payment_method, _invoice_public_key(public_key))
    _check_requests()
    response = requests.post(
        f"{base}/api/invoices",
        headers={"Content-Type": "application/json", "Accept": "application/json"},
        data=json.dumps(body).encode("utf-8"),
        timeout=60,
        allow_redirects=False,
    )
    _check_response(response)
    return _response_json(response)


# =============================================================================
# PaaS Logs Functions
# =============================================================================

_last_error: Optional[str] = None


PORTAL_BASE = (os.environ.get("UNSANDBOX_PORTAL_URL") or "https://unsandbox.com").rstrip("/")

# Platform logs live on the portal (RequireLogAccess, partner keys), not the API host:
# GET {PORTAL_BASE}/logs/{api|portal|pool/NODE|all}[/stream]. HMAC signs the path only.


def _logs_path(source: str, stream: bool = False) -> str:
    raw = "all" if (source is None or source == "") else source
    if not isinstance(raw, str):
        raise ValueError(f"Invalid log source: {source!r}")
    if raw in ("all", "api", "portal"):
        normalized = raw
    elif raw.startswith("pool/"):
        node = _validate_path_segment(raw[5:], "pool node")
        normalized = f"pool/{node}"
    else:
        raise ValueError(f"Invalid log source: {source!r}")
    return f"/logs/{normalized}" + ("/stream" if stream else "")


def _logs_query(**params) -> str:
    from urllib.parse import quote
    parts = [f"{k}={quote(str(v), safe='-_.~')}" for k, v in params.items() if v not in (None, "")]
    return ("?" + "&".join(parts)) if parts else ""


def _portal_logs_get(path: str, query: str, public_key: str, secret_key: str, stream: bool = False):
    """Signed GET to the portal; returns the requests.Response (caller checks status)."""
    _check_requests()
    base = _validate_base_url(PORTAL_BASE, "PORTAL_BASE")
    timestamp = int(time.time())
    headers = {
        "Authorization": f"Bearer {public_key}",
        "X-Timestamp": str(timestamp),
        "X-Signature": _sign_request(secret_key, timestamp, "GET", path, None),
    }
    if stream:
        headers["Accept"] = "text/event-stream"
        return requests.get(f"{base}{path}{query}", headers=headers, stream=True,
                            timeout=(30, 120), allow_redirects=False)
    return requests.get(f"{base}{path}{query}", headers=headers, timeout=120, allow_redirects=False)


def logs_fetch(
    source: str = "all",
    lines: int = 100,
    since: str = "5m",
    grep: Optional[str] = None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    level: Optional[str] = None,
) -> Dict[str, Any]:
    """
    Fetch batch logs from the portal (partner log access).

    Args:
        source: Log source - "all", "api", "portal", "pool/cammy", "pool/ai"
        lines: Number of lines to fetch (1-10000)
        since: Time window - "1m", "5m", "1h", "1d"
        grep: Optional filter pattern
        public_key: Optional API key
        secret_key: Optional API secret
        level: Optional minimum level (debug, info, notice, warning, err, crit)

    Returns:
        Dict: {"source","lines":[...]} or, for "all", {"sources","lines":[{"source","line"}]}

    Raises:
        requests.RequestException: Network errors / non-2xx (HTTPError)
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    lines = max(1, min(10000, int(lines)))
    response = _portal_logs_get(_logs_path(source),
                                _logs_query(lines=lines, since=since, grep=grep, level=level),
                                public_key, secret_key)
    _check_response(response)
    return _response_json(response)


def _sse_entries(response):
    """Yield (source, line) for each SSE data event; comments/keepalives yield nothing."""
    for raw in response.iter_lines():
        if not raw:
            continue
        decoded = raw.decode("utf-8", errors="replace")
        if not decoded.startswith("data: "):
            continue
        data = decoded[6:]
        if data == ":keepalive":
            continue
        try:
            entry = json.loads(data)
        except json.JSONDecodeError:
            yield (None, data)
            continue
        if isinstance(entry, dict):
            if "line" in entry:
                yield (entry.get("source"), entry["line"])
        else:
            yield (None, data)


def logs_stream(
    source: str = "all",
    grep: Optional[str] = None,
    callback=None,
    public_key: Optional[str] = None,
    secret_key: Optional[str] = None,
    level: Optional[str] = None,
) -> None:
    """
    Stream logs from the portal via Server-Sent Events (one connection).

    Blocks until interrupted or server closes connection.

    Args:
        source: Log source - "all", "api", "portal", "pool/cammy", "pool/ai"
        grep: Optional filter pattern
        callback: Function called for each log line (signature: callback(source, line))
        public_key: Optional API key
        secret_key: Optional API secret
        level: Optional minimum level

    Raises:
        requests.RequestException: Network errors / non-2xx (HTTPError)
        CredentialsError: Missing credentials
    """
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    with _portal_logs_get(_logs_path(source, stream=True), _logs_query(grep=grep, level=level),
                          public_key, secret_key, stream=True) as response:
        response.raise_for_status()
        for src, line in _sse_entries(response):
            src = src or source
            if callback:
                callback(src, line)
            else:
                print(f"{src:<12} {line}", flush=True)


def _log_cursor_path() -> Optional[Path]:
    """~/.unsandbox/paas_log_cursor, or None when HOME is unset/empty.

    Never fall back to a relative path: an empty HOME would otherwise put our
    cursor in the current working directory.
    """
    home = os.environ.get("HOME", "")
    if not home:
        return None
    return Path(home) / ".unsandbox" / "paas_log_cursor"


def _read_log_cursor(cursor_file: Optional[str] = None) -> Optional[str]:
    """Since-window from our cursor (--cursor-file PATH, else ~/.unsandbox/paas_log_cursor)."""
    p = Path(cursor_file) if cursor_file else _log_cursor_path()
    if p is None:
        return None
    try:
        ts = int(_read_text_nofollow(p).strip())  # refuse a symlinked cursor
    except (OSError, ValueError):
        return None
    if ts <= 0:
        return None
    return f"{max(5, int(time.time()) - ts)}s"


def _write_log_cursor(cursor_file: Optional[str] = None) -> None:
    """Record now as our cursor: unix seconds + newline, written atomically 0600.

    A symlink at our cursor path is refused, never followed. Only our default
    ~/.unsandbox directory is created & tightened to 0700; a --cursor-file
    PATH's directory is left as the caller made it.
    """
    p = Path(cursor_file) if cursor_file else _log_cursor_path()
    if p is None:
        return
    try:
        if not cursor_file:
            p.parent.mkdir(mode=0o700, exist_ok=True)
            try:
                os.chmod(p.parent, 0o700)
            except OSError:
                pass
        _write_private_atomic(p, f"{int(time.time())}\n")
    except OSError:
        pass


def _http_error_text(response) -> str:
    return format_http_error(_api_error_from_response(response))


_PAAS_LOGS_HELP = """Usage: un.py paas logs [options]

Fetch or stream PaaS production logs.

Sources:
  --all              All sources (default)
  --api              API server logs
  --portal           Portal server logs
  --pool NODE        Pool node logs (e.g., cammy, ai)
  --source SOURCE    Source string (api, portal, pool/cammy, all)

Options:
  --lines N, -n N    Number of lines (default: 100, max: 10000)
  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)
  --grep PATTERN     Filter log lines by pattern
  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit
  --follow, -f       Follow logs in real-time (Ctrl+C to stop)
  --json             Output raw JSON response
  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)
  -p KEY             Public key
  -k KEY             Secret key
  --account N        Use row N of accounts.csv
  -h                 Show this help

Requires a partner API key with log access enabled."""


def _paas_command(argv: List[str]) -> int:
    """`un paas logs ...` - mirrors the C client's flags, output and exit codes."""
    if not argv:
        print("Usage: un.py paas <command> [options]\n\nCommands:\n"
              "  logs    Fetch or stream production logs", file=sys.stderr)
        return 1
    if argv[0] != "logs":
        print(f"Error: Unknown paas command '{argv[0]}'", file=sys.stderr)
        return 1
    source, lines, since, grep, level = "all", 100, None, None, None
    follow = as_json = False
    pk = sk = None
    account = None
    cursor_file = None
    args = argv[1:]
    i = 0
    def nxt():
        nonlocal i
        i += 1
        return args[i] if i < len(args) else None
    def clamp(v):
        try:
            n = int(v)
        except (TypeError, ValueError):
            n = 0
        return max(1, min(10000, n))
    while i < len(args):
        a = args[i]
        has = i + 1 < len(args)
        if a == "-p" and has: pk = nxt()
        elif a == "-k" and has: sk = nxt()
        elif a == "--account" or a.startswith("--account="):
            if a == "--account":
                if not has:
                    print("Error: --account requires a non-negative integer", file=sys.stderr)
                    return 1
                raw_account = nxt()
            else:
                raw_account = a[len("--account="):]
            try:
                account = int(raw_account)
            except (TypeError, ValueError):
                account = -1
            if account < 0 or (isinstance(raw_account, str) and raw_account.strip().startswith("-")):
                print(f"Error: --account requires a non-negative integer, got: {raw_account!r}", file=sys.stderr)
                return 1
        elif a == "--source" and has: source = nxt()
        elif a == "--all": source = "all"
        elif a == "--api": source = "api"
        elif a == "--portal": source = "portal"
        elif a == "--pool" and has: source = f"pool/{nxt()}"
        elif a in ("--lines", "-n") and has: lines = clamp(nxt())
        elif a == "--since" and has: since = nxt()
        elif a == "--grep" and has: grep = nxt()
        elif a in ("--level", "-l") and has: level = nxt()
        elif a in ("--follow", "-f"): follow = True
        elif a == "--json": as_json = True
        elif a == "--cursor-file" and has: cursor_file = nxt() or None
        elif a.startswith("--cursor-file="): cursor_file = a[len("--cursor-file="):] or None
        elif a in ("-h", "--help"):
            print(_PAAS_LOGS_HELP, file=sys.stderr)
            return 0
        i += 1
    try:
        public_key, secret_key = _resolve_credentials(pk, sk, account)
    except CredentialsError as e:
        print(f"Error: {e}", file=sys.stderr)
        return 1
    if since is None:
        since = _read_log_cursor(cursor_file) or "5m"
    _check_requests()
    try:
        log_path = _logs_path(source, stream=follow)
    except ValueError as e:
        print(f"Error: {e}", file=sys.stderr)
        return 1
    if follow:
        return _paas_logs_follow(source, grep, level, public_key, secret_key, cursor_file)
    try:
        response = _portal_logs_get(log_path,
                                    _logs_query(lines=lines, since=since, grep=grep, level=level),
                                    public_key, secret_key)
    except requests.exceptions.RequestException as e:
        print(f"Error: Network error fetching logs: {e}", file=sys.stderr)
        return 1
    if response.status_code != 200:
        print(_http_error_text(response), file=sys.stderr)
        return 1
    _write_log_cursor(cursor_file)
    if as_json:
        print(response.text)
        return 0
    try:
        data = response.json()
        entries = data["lines"]
    except Exception:
        print("Error: Invalid response format", file=sys.stderr)
        return 1
    for e in entries:
        if isinstance(e, dict):
            if e.get("source") is not None:
                print(f"{e['source']:<12} {e.get('line', '')}")
            else:
                print(e.get("line", ""))
        else:
            print(e)
    return 0


def _paas_logs_follow(source, grep, level, public_key, secret_key, cursor_file=None) -> int:
    print(f"Streaming {source} logs... (Ctrl+C to stop)", file=sys.stderr)
    path = _logs_path(source, stream=True)
    delay, last_recv, reconnect = 2, 0.0, False
    try:
        while True:
            since = None
            if reconnect and last_recv > 0:
                since = f"{max(10, int(time.time() - last_recv) + 5)}s"
            connected = time.time()
            status = None
            try:
                # fresh signature each connection (timestamps expire)
                with _portal_logs_get(path, _logs_query(grep=grep, level=level, since=since),
                                      public_key, secret_key, stream=True) as response:
                    status = response.status_code
                    if status in (401, 403):
                        err = _api_error_from_response(response)
                        if isinstance(err, PaymentRequiredError):
                            print(format_http_error(err), file=sys.stderr)
                        else:
                            print(f"Error: HTTP {status} (auth failed)", file=sys.stderr)
                        return 1
                    if status == 200:
                        for src, line in _sse_entries(response):
                            if src is not None:
                                print(f"{src:<12} {line}", flush=True)
                            else:
                                print(line, flush=True)
                            last_recv = time.time()
                    elif status < 500:
                        print(_http_error_text(response), file=sys.stderr)
                        return 1
            except requests.exceptions.RequestException:
                pass  # dropped / timed out: reconnect silently
            if time.time() - connected > 30:
                delay = 2
            time.sleep(delay)
            delay = min(30, delay * 2)
            reconnect = True
    except KeyboardInterrupt:
        _write_log_cursor(cursor_file)
        return 0


# =============================================================================
# Utility Functions
# =============================================================================

SDK_VERSION = "4.4.0"


def version() -> str:
    """
    Get the SDK version string.

    Returns:
        Version string (e.g., "4.4.0")
    """
    return SDK_VERSION


def health_check() -> bool:
    """
    Check if the API is healthy and responding.

    Returns:
        True if API is healthy, False otherwise
    """
    global _last_error
    _check_requests()
    base = _validate_base_url(API_BASE, "API_BASE")
    try:
        response = requests.get(f"{base}/health", timeout=10, allow_redirects=False)
        if response.status_code == 200:
            return True
        _last_error = f"Health check failed: HTTP {response.status_code}"
        return False
    except Exception as e:
        _last_error = f"Health check failed: {str(e)}"
        return False


def last_error() -> Optional[str]:
    """
    Get the last error message.

    Returns:
        Last error message or None
    """
    return _last_error


def hmac_sign(secret_key: str, message: str) -> str:
    """
    Sign a message using HMAC-SHA256.

    This is the underlying signing function used for request authentication.
    Exposed for testing and debugging purposes.

    Args:
        secret_key: The secret key for signing
        message: The message to sign

    Returns:
        64-character lowercase hex string
    """
    return hmac.new(
        secret_key.encode(),
        message.encode(),
        hashlib.sha256,
    ).hexdigest()


# =============================================================================
# CLI Implementation
# =============================================================================

import sys
import argparse


def _parse_env_file(file_path: str) -> Dict[str, str]:
    """Parse a .env file into a dictionary."""
    env_dict = {}
    try:
        with open(file_path, "r") as f:
            for line in f:
                line = line.strip()
                if not line or line.startswith("#"):
                    continue
                if "=" in line:
                    key, _, value = line.partition("=")
                    # Handle quoted values
                    value = value.strip()
                    if (value.startswith('"') and value.endswith('"')) or \
                       (value.startswith("'") and value.endswith("'")):
                        value = value[1:-1]
                    env_dict[key.strip()] = value
    except Exception as e:
        print(f"Error: Failed to parse env file: {e}", file=sys.stderr)
        sys.exit(1)
    return env_dict


def _format_list_output(items: List[Dict[str, Any]], resource_type: str) -> str:
    """Format list output in table format."""
    if not items:
        return f"No {resource_type}s found."

    # Determine columns based on resource type
    if resource_type == "session":
        headers = ["ID", "STATUS", "SHELL", "CREATED"]
        rows = []
        for item in items:
            rows.append([
                item.get("id", item.get("session_id", ""))[:36],
                item.get("status", "unknown"),
                item.get("shell", "bash"),
                item.get("created_at", "")[:19] if item.get("created_at") else "",
            ])
    elif resource_type == "service":
        headers = ["ID", "NAME", "STATUS", "PORTS", "CREATED"]
        rows = []
        for item in items:
            ports = item.get("ports", [])
            ports_str = ",".join(str(p) for p in ports) if ports else ""
            rows.append([
                item.get("id", item.get("service_id", ""))[:36],
                item.get("name", "")[:20],
                item.get("status", "unknown"),
                ports_str[:15],
                item.get("created_at", "")[:19] if item.get("created_at") else "",
            ])
    elif resource_type == "snapshot":
        headers = ["ID", "NAME", "TYPE", "SIZE", "CREATED"]
        rows = []
        for item in items:
            rows.append([
                item.get("id", item.get("snapshot_id", ""))[:36],
                item.get("name", "")[:20],
                item.get("source_type", "unknown"),
                item.get("size", ""),
                item.get("created_at", "")[:19] if item.get("created_at") else "",
            ])
    elif resource_type == "image":
        headers = ["ID", "NAME", "VISIBILITY", "SOURCE", "CREATED"]
        rows = []
        for item in items:
            rows.append([
                item.get("id", item.get("image_id", ""))[:36],
                item.get("name", "")[:20],
                item.get("visibility", "private"),
                item.get("source_type", "")[:10],
                item.get("created_at", "")[:19] if item.get("created_at") else "",
            ])
    else:
        headers = ["ID", "STATUS"]
        rows = [[str(item.get("id", "")), str(item.get("status", ""))] for item in items]

    # Calculate column widths
    widths = [len(h) for h in headers]
    for row in rows:
        for i, cell in enumerate(row):
            widths[i] = max(widths[i], len(str(cell)))

    # Build output
    lines = []
    header_line = "  ".join(h.ljust(widths[i]) for i, h in enumerate(headers))
    lines.append(header_line)
    for row in rows:
        line = "  ".join(str(cell).ljust(widths[i]) for i, cell in enumerate(row))
        lines.append(line)

    return "\n".join(lines)


def _non_negative_int(value: str) -> int:
    """Argparse type accepting only non-negative integers (>= 0)."""
    try:
        n = int(value)
    except ValueError:
        raise argparse.ArgumentTypeError(f"must be a non-negative integer, got: {value!r}")
    if n < 0 or value.strip().startswith("-"):
        raise argparse.ArgumentTypeError(f"must be a non-negative integer, got: {value!r}")
    return n


class _TrackExplicitNetwork(argparse.Action):
    """Record when -n/--network was explicitly passed on the CLI."""

    def __call__(self, parser, namespace, values, option_string=None):
        setattr(namespace, self.dest, values)
        setattr(namespace, "_network_explicit", True)


def _print_fork_result(result: Dict[str, Any], source_id: str, as_json: bool = False) -> None:
    """Print service fork result (raw JSON with --json, or human-readable summary)."""
    if as_json:
        print(json.dumps(result))
        return
    svc = result.get("service") if isinstance(result, dict) and isinstance(result.get("service"), dict) else (result if isinstance(result, dict) else {})
    print("Service forked")
    sid = svc.get("id") or svc.get("service_id")
    if sid:
        print(f"Service ID: {sid}")
    name = svc.get("name")
    if name:
        print(f"Name: {name}")
    forked_from = svc.get("forked_from") or (result.get("forked_from") if isinstance(result, dict) else None) or source_id
    print(f"Forked from: {forked_from}")
    state = svc.get("state") or svc.get("status")
    if state:
        print(f"State: {state}")
    url = svc.get("url")
    if url:
        print(f"URL: {url}")
    fork_ms = svc.get("fork_ms")
    if fork_ms is None and isinstance(result, dict):
        fork_ms = result.get("fork_ms")
    if fork_ms is not None:
        print(f"Fork time: {fork_ms} ms")


def _print_cron_state(result: Dict[str, Any], service_id: str, as_json: bool = False, updated: bool = False) -> None:
    """Print service cron state (raw JSON with --json, or human-readable summary)."""
    if as_json:
        print(json.dumps(result if result is not None else {}))
        return
    if updated:
        print("Cron updated")
    c = result.get("cron") if isinstance(result, dict) and isinstance(result.get("cron"), dict) else (result if isinstance(result, dict) else {})
    if updated and "entries" not in c and "cron" not in (result if isinstance(result, dict) else {}):
        return
    print(f"Cron for {service_id}")
    if "paused" in c and c.get("paused") is not None:
        paused = bool(c.get("paused"))
        why = c.get("pause_reason") or c.get("paused_reason")
        if paused and why:
            print(f"  Paused: yes ({why})")
        else:
            print(f"  Paused: {'yes' if paused else 'no'}")
    runs = c.get("unattended_runs")
    max_u = c.get("max_unattended")
    if runs is not None or max_u is not None:
        print(f"  Unattended runs: {0 if runs is None else runs}/{'N/A' if max_u is None else max_u}")
    next_run = c.get("next_run_at") or c.get("next_run")
    print(f"  Next run: {next_run if next_run else 'N/A'}")
    entries = c.get("entries")
    if isinstance(entries, list) and entries:
        print("  Entries:")
        for e in entries:
            if not isinstance(e, dict):
                continue
            sched = e.get("schedule") or "?"
            cmd = e.get("command") or ""
            enext = e.get("next_run_at")
            line = f"    {sched:<16} {cmd}"
            if enext:
                line += f"   (next {enext})"
            print(line)
    else:
        print("  Entries: none")
    recent = c.get("recent_runs") if isinstance(c.get("recent_runs"), list) else c.get("runs")
    if isinstance(recent, list) and recent:
        print("  Recent runs:")
        for e in recent:
            if not isinstance(e, dict):
                continue
            at = e.get("started_at") or e.get("ran_at") or e.get("at") or "?"
            parts = [f"    {at}"]
            st = e.get("status")
            if st is not None:
                parts.append(str(st))
            ex = e.get("exit_code")
            if ex is not None:
                parts.append(f"exit {ex}")
            dur = e.get("duration_ms")
            if dur is None:
                dur = e.get("ms")
            if dur is not None:
                parts.append(f"{dur}ms")
            cmd = e.get("command")
            if cmd:
                parts.append(str(cmd))
            print("  ".join(parts))


def _print_cron_clear(result: Any, service_id: str, as_json: bool = False) -> None:
    """Print service cron clear result."""
    if as_json:
        print(json.dumps(result if result is not None else {}))
        return
    print(f"Cron cleared for {service_id}")


def _build_parser(subcommands: bool = True) -> argparse.ArgumentParser:
    """Build the argument parser for the CLI.

    With subcommands=False our parser carries only global options plus the
    execute positional (FILE or, with -s, inline code). argparse cannot mix an
    optional positional with subparsers: it hands the first positional to the
    subcommand slot, so cli_main picks one parser by our first positional.
    """
    parser = argparse.ArgumentParser(
        prog="un.py",
        description="Unsandbox CLI - Execute code in secure containers",
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""
Examples:
  python un.py script.py                    Execute Python script
  python un.py -s bash 'echo hello'         Inline bash command
  python un.py session --list               List active sessions
  python un.py service --list               List all services
  python un.py snapshot --list              List all snapshots
  python un.py image --owned                List images we own
  python un.py image --grant ID KEY         Grant an API key image access
  python un.py key                          Check API key
  python un.py paas logs --api -n 500       Platform logs (partner keys)
  python un.py languages                    List available languages
  python un.py languages --json             List languages as JSON
""",
    )

    # Global options
    parser.add_argument("-s", "--shell", metavar="LANG",
                        help="Language for inline code execution")
    parser.add_argument("-e", "--env", action="append", metavar="KEY=VAL",
                        help="Set environment variable (can be used multiple times)")
    parser.add_argument("-f", "--file", action="append", metavar="FILE",
                        help="Add input file to /tmp/ (can be used multiple times)")
    parser.add_argument("-F", "--file-path", action="append", metavar="FILE",
                        help="Add input file with path preserved")
    parser.add_argument("-a", "--artifacts", action="store_true",
                        help="Return compiled artifacts")
    parser.add_argument("-o", "--output", metavar="DIR",
                        help="Output directory for artifacts")
    parser.add_argument("-p", "--public-key", metavar="KEY",
                        help="API public key")
    parser.add_argument("-k", "--secret-key", metavar="KEY",
                        help="API secret key")
    parser.add_argument("-n", "--network", choices=["zerotrust", "semitrusted"],
                        default="zerotrust", action=_TrackExplicitNetwork,
                        help="Network mode (default: zerotrust)")
    parser.add_argument("-v", "--vcpu", type=int, default=None, choices=range(1, 9),
                        metavar="N", help="vCPU count (1-8, default: 1)")
    parser.add_argument("-y", "--yes", action="store_true",
                        help="Skip confirmation prompts")
    parser.add_argument("--account", type=_non_negative_int, metavar="N",
                        help="Select account row N from accounts.csv (overrides env vars)")
    parser.add_argument("--os", type=str.lower, choices=OS_CHOICES, metavar="OS",
                        help="Target OS: linux (default) or freebsd (execute, session, service)")

    if not subcommands:
        parser.add_argument("source", nargs="?",
                            help="Source file or inline code (with -s)")
        parser.set_defaults(command=None)
        return parser

    # Subcommands
    subparsers = parser.add_subparsers(dest="command", help="Commands")

    # Session subcommand
    session_parser = subparsers.add_parser("session", help="Manage interactive sessions")
    session_group = session_parser.add_mutually_exclusive_group()
    session_group.add_argument("-l", "--list", action="store_true",
                               help="List active sessions")
    session_group.add_argument("--attach", metavar="ID",
                               help="Reconnect to existing session")
    session_group.add_argument("--kill", metavar="ID",
                               help="Terminate a session")
    session_group.add_argument("--freeze", metavar="ID",
                               help="Pause session")
    session_group.add_argument("--unfreeze", metavar="ID",
                               help="Resume session")
    session_group.add_argument("--boost", metavar="ID",
                               help="Add resources to session")
    session_group.add_argument("--unboost", metavar="ID",
                               help="Remove boost from session")
    session_group.add_argument("--snapshot", metavar="ID",
                               help="Create snapshot of session")
    session_parser.add_argument("--shell", metavar="SHELL",
                                help="Shell/REPL to use (default: bash)")
    session_parser.add_argument("--tmux", action="store_true",
                                help="Enable persistence with tmux")
    session_parser.add_argument("--screen", action="store_true",
                                help="Enable persistence with screen")
    session_parser.add_argument("--snapshot-name", metavar="NAME",
                                help="Name for snapshot")
    session_parser.add_argument("--hot", action="store_true",
                                help="Live snapshot (no freeze)")
    session_parser.add_argument("--audit", action="store_true",
                                help="Record session")
    session_parser.add_argument("--os", type=str.lower, choices=OS_CHOICES, metavar="OS",
                                default=argparse.SUPPRESS,
                                help="Target OS: linux (default) or freebsd")
    session_parser.add_argument("-v", "--vcpu", type=int, choices=range(1, 9),
                                default=argparse.SUPPRESS, metavar="N",
                                help="vCPU count (1-8)")
    session_parser.add_argument("-n", "--network", choices=["zerotrust", "semitrusted"],
                                default=argparse.SUPPRESS,
                                help="Network mode (default: zerotrust)")
    session_parser.add_argument("-f", "--file", action="append", dest="files",
                                default=argparse.SUPPRESS, metavar="FILE",
                                help="Input file to upload (written to /tmp/ in container)")
    session_parser.add_argument("-F", "--file-path", action="append", dest="files_path",
                                default=argparse.SUPPRESS, metavar="FILE",
                                help="Input file to upload with relative path preserved")

    # Service subcommand
    service_parser = subparsers.add_parser("service", help="Manage persistent services")
    service_group = service_parser.add_mutually_exclusive_group()
    service_group.add_argument("-l", "--list", action="store_true",
                               help="List all services")
    service_group.add_argument("--info", metavar="ID",
                               help="Get service details")
    service_group.add_argument("--logs", metavar="ID",
                               help="Get all logs")
    service_group.add_argument("--tail", metavar="ID",
                               help="Get last 9000 lines of logs")
    service_group.add_argument("--freeze", metavar="ID",
                               help="Pause service")
    service_group.add_argument("--unfreeze", metavar="ID",
                               help="Resume service")
    service_group.add_argument("--set-unfreeze-on-demand", nargs=2, metavar=("ID", "BOOL"),
                               help="Set auto-unfreeze on HTTP request (true|false)")
    service_group.add_argument("--auto-unfreeze", metavar="ID",
                               help="Enable auto-unfreeze on HTTP request")
    service_group.add_argument("--no-auto-unfreeze", metavar="ID",
                               help="Disable auto-unfreeze on HTTP request")
    service_group.add_argument("--show-freeze-page", metavar="ID",
                               help="Show freeze page when service is frozen")
    service_group.add_argument("--no-show-freeze-page", metavar="ID",
                               help="Return JSON error instead of freeze page when frozen")
    service_group.add_argument("--destroy", metavar="ID",
                               help="Delete service")
    service_group.add_argument("--lock", metavar="ID",
                               help="Prevent deletion")
    service_group.add_argument("--unlock", metavar="ID",
                               help="Allow deletion")
    service_group.add_argument("--add-domain", metavar="ID",
                               help="Add domains (with --domains)")
    service_group.add_argument("--remove-domain", metavar="ID",
                               help="Remove domains (with --domains)")
    service_group.add_argument("--set-domains", metavar="ID",
                               help="Replace all domains (with --domains)")
    service_group.add_argument("--resize", metavar="ID",
                               help="Resize service (with --vcpu)")
    service_group.add_argument("--redeploy", metavar="ID",
                               help="Re-run bootstrap")
    service_group.add_argument("--execute", nargs=2, metavar=("ID", "CMD"),
                               help="Run command in service")
    service_group.add_argument("--dump-bootstrap", nargs="+", metavar="ID",
                               help="Dump bootstrap script from service (optional output file)")
    service_group.add_argument("--snapshot", metavar="ID",
                               help="Create snapshot of service")
    service_group.add_argument("--fork", metavar="ID", nargs="?", const="",
                               help="Fork a service into a new service")
    service_group.add_argument("--cron", metavar="ID", nargs="?", const="",
                               help="Show cron entries and run state for a service")
    service_group.add_argument("--cron-set", nargs=3, metavar=("ID", "SCHEDULE", "COMMAND"),
                               help="Set a service's cron entry (ID SCHEDULE COMMAND)")
    service_group.add_argument("--cron-sync", metavar="ID", nargs="?", const="",
                               help="Sync cron entries from /etc/crontabs/root in a service")
    service_group.add_argument("--cron-clear", metavar="ID", nargs="?", const="",
                               help="Remove all cron entries from a service")
    service_parser.add_argument("--max-unattended", metavar="N",
                                help="Max unattended cron runs before auto-pause (1-100, with --cron-set/--cron-sync)")
    service_parser.add_argument("--no-start", action="store_true",
                                help="Create forked service without starting it (with --fork)")
    service_parser.add_argument("--json", action="store_true",
                                help="Output raw JSON response (with --fork or --cron*)")
    service_parser.add_argument("--dump-file", metavar="FILE",
                                help="Output file for --dump-bootstrap")
    service_parser.add_argument("--name", metavar="NAME",
                                help="Service name (creates new)")
    service_parser.add_argument("--os", type=str.lower, choices=OS_CHOICES, metavar="OS",
                                default=argparse.SUPPRESS,
                                help="Target OS: linux (default) or freebsd")
    service_parser.add_argument("--ports", metavar="PORTS",
                                help="Comma-separated ports")
    service_parser.add_argument("--domains", metavar="DOMAINS",
                                help="Custom domains")
    service_parser.add_argument("--type", metavar="TYPE", dest="service_type",
                                help="Service type (minecraft, tcp, udp)")
    service_parser.add_argument("--bootstrap", metavar="CMD",
                                help="Bootstrap command")
    service_parser.add_argument("--bootstrap-file", metavar="FILE",
                                help="Bootstrap from file")
    service_parser.add_argument("--unfreeze-on-demand", action="store_true",
                                help="Enable auto-unfreeze on HTTP request")
    service_parser.add_argument("--env-file", metavar="FILE",
                                help="Load env from .env file")
    service_parser.add_argument("--snapshot-name", metavar="NAME",
                                help="Name for snapshot")
    service_parser.add_argument("--hot", action="store_true",
                                help="Live snapshot (no freeze)")
    service_parser.add_argument("--golden-image", metavar="IMAGE",
                                help="LXD image alias (e.g., golden-alpine-3.24)")
    service_parser.add_argument("-f", "--file", action="append", dest="files",
                                metavar="FILE",
                                help="Input file to upload (written to /tmp/ in container)")
    service_parser.add_argument("-F", "--file-path", action="append", dest="files_path",
                                default=argparse.SUPPRESS, metavar="FILE",
                                help="Input file to upload with relative path preserved")
    service_parser.add_argument("-e", "--env", action="append", dest="service_env",
                                default=argparse.SUPPRESS, metavar="KEY=VAL",
                                help="Set environment variable (can be used multiple times)")
    service_parser.add_argument("-n", "--network", choices=["zerotrust", "semitrusted"],
                                default=argparse.SUPPRESS, action=_TrackExplicitNetwork,
                                help="Network mode (default: zerotrust)")
    service_parser.add_argument("-v", "--vcpu", type=int, choices=range(1, 9),
                                default=argparse.SUPPRESS, metavar="N",
                                help="vCPU count (1-8)")

    # Service env subcommand
    service_env_parser = subparsers.add_parser("service-env",
                                                help="Manage service environment vault")
    service_env_parser.add_argument("action", choices=["status", "set", "export", "delete"],
                                    help="Environment action")
    service_env_parser.add_argument("service_id", metavar="ID",
                                    help="Service ID")
    service_env_parser.add_argument("--env-file", metavar="FILE",
                                    help="Load env from .env file (for set)")

    # Snapshot subcommand
    snapshot_parser = subparsers.add_parser("snapshot", help="Manage snapshots")
    snapshot_group = snapshot_parser.add_mutually_exclusive_group()
    snapshot_group.add_argument("-l", "--list", action="store_true",
                                help="List all snapshots")
    snapshot_group.add_argument("--info", metavar="ID",
                                help="Get snapshot details")
    snapshot_group.add_argument("--restore", metavar="ID",
                                help="Restore snapshot")
    snapshot_group.add_argument("--delete", metavar="ID",
                                help="Delete snapshot")
    snapshot_group.add_argument("--lock", metavar="ID",
                                help="Prevent deletion")
    snapshot_group.add_argument("--unlock", metavar="ID",
                                help="Allow deletion")
    snapshot_group.add_argument("--clone", metavar="ID",
                                help="Clone snapshot")
    snapshot_parser.add_argument("--type", choices=["session", "service"],
                                 dest="clone_type", help="Clone type")
    snapshot_parser.add_argument("--name", metavar="NAME",
                                 help="Name for cloned resource")
    snapshot_parser.add_argument("--shell", metavar="SHELL",
                                 help="Shell for cloned session")
    snapshot_parser.add_argument("--ports", metavar="PORTS",
                                 help="Ports for cloned service")

    # Image subcommand
    image_parser = subparsers.add_parser("image", help="Manage images")
    image_group = image_parser.add_mutually_exclusive_group()
    image_group.add_argument("-l", "--list", action="store_true",
                             help="List all images")
    image_group.add_argument("--info", metavar="ID",
                             help="Get image details")
    image_group.add_argument("--delete", metavar="ID",
                             help="Delete image")
    image_group.add_argument("--lock", metavar="ID",
                             help="Prevent deletion")
    image_group.add_argument("--unlock", metavar="ID",
                             help="Allow deletion")
    image_group.add_argument("--publish", metavar="ID",
                             help="Publish image from service/snapshot (requires --source-type)")
    image_group.add_argument("--visibility", nargs=2, metavar=("ID", "MODE"),
                             help="Set visibility (private, unlisted, public)")
    image_group.add_argument("--spawn", metavar="ID",
                             help="Spawn new service from image")
    image_group.add_argument("--clone", metavar="ID",
                             help="Clone an image")
    image_group.add_argument("--grant", nargs=2, metavar=("ID", "KEY"),
                             help="Grant an API key access to an image")
    image_group.add_argument("--revoke", nargs=2, metavar=("ID", "KEY"),
                             help="Revoke an API key's access to an image")
    image_group.add_argument("--trusted", metavar="ID",
                             help="List API keys with access to an image")
    image_group.add_argument("--transfer", nargs=2, metavar=("ID", "KEY"),
                             help="Transfer image ownership to another API key")
    image_filter = image_parser.add_mutually_exclusive_group()
    image_filter.add_argument("--owned", dest="image_filter", action="store_const", const="owned",
                              help="List images owned by this key")
    image_filter.add_argument("--shared", dest="image_filter", action="store_const", const="shared",
                              help="List images shared with this key")
    image_filter.add_argument("--public", dest="image_filter", action="store_const", const="public",
                              help="List public images")
    image_parser.add_argument("--source-type", metavar="TYPE",
                              choices=["service", "snapshot"],
                              help="Source type for publish (service or snapshot)")
    image_parser.add_argument("--name", metavar="NAME",
                              help="Name for spawned service or cloned image")
    image_parser.add_argument("--description", metavar="DESC",
                              help="Description for published or cloned image")
    image_parser.add_argument("--ports", metavar="PORTS",
                              help="Ports for spawned service (comma-separated)")

    # Key subcommand
    key_parser = subparsers.add_parser("key", help="Check API key validity, buy credit, or rotate its secret")
    key_parser.add_argument("--buy-credit", dest="buy_credit", action="store_true",
                            help="Open our portal to buy credit for this key")
    key_parser.add_argument("--rotate", action="store_true",
                            help="Rotate this key's secret (sudo OTP); updates accounts.csv in place")
    key_parser.add_argument("--otp", metavar="CODE",
                            help="Finish a rotation started without a terminal")

    # Languages subcommand
    languages_parser = subparsers.add_parser("languages", help="List available languages")
    languages_parser.add_argument("--json", action="store_true",
                                   help="Output as JSON array")

    # Positional argument for source file or inline code (listed in --help;
    # cli_main routes execute invocations to our subcommands=False parser)
    parser.add_argument("source", nargs="?",
                        help="Source file or inline code (with -s)")

    return parser


CLI_SUBCOMMANDS = ("session", "service", "service-env", "snapshot", "image", "key", "languages")


def _first_positional(parser: argparse.ArgumentParser, argv: List[str]) -> Optional[str]:
    """Return our first argv token that is not a global option or its value."""
    idx = _first_positional_index(parser, argv)
    return argv[idx] if idx is not None else None


def _first_positional_index(parser: argparse.ArgumentParser, argv: List[str]) -> Optional[int]:
    """Index of our first argv token that is not a global option or its value."""
    i = 0
    while i < len(argv):
        tok = argv[i]
        if tok == "--":
            return i + 1 if i + 1 < len(argv) else None
        if tok.startswith("-") and tok != "-":
            if tok.startswith("--"):
                name, has_inline = tok.split("=", 1)[0], "=" in tok
            else:
                name, has_inline = tok[:2], len(tok) > 2
            action = parser._option_string_actions.get(name)
            if action is not None and action.nargs != 0 and not has_inline:
                i += 1  # skip this option's value
            i += 1
            continue
        return i
    return None


def _paas_argv(global_argv: List[str], paas_argv: List[str]) -> List[str]:
    """Forward credential flags given before `paas` (e.g. `--account 1 paas logs`,
    `-p PK -k SK paas logs`) into our paas argv, after its subcommand."""
    forwarded: List[str] = []
    names = {"-p": "-p", "--public-key": "-p", "-k": "-k", "--secret-key": "-k", "--account": "--account"}
    i = 0
    while i < len(global_argv):
        tok = global_argv[i]
        if tok.startswith("--") and "=" in tok:
            name, value = tok.split("=", 1)
        elif tok[:2] in ("-p", "-k") and len(tok) > 2 and not tok.startswith("--"):
            name, value = tok[:2], tok[2:]
        else:
            name, value = tok, None
            if name in names and i + 1 < len(global_argv):
                i += 1
                value = global_argv[i]
        if name in names and value is not None:
            forwarded += [names[name], value]
        i += 1
    if not paas_argv:
        return paas_argv
    # Explicit flags after `paas <cmd>` still win: they are parsed last.
    return [paas_argv[0]] + forwarded + paas_argv[1:]


def cli_main():
    """Main entry point for CLI."""
    argv = sys.argv[1:]
    parser = _build_parser()
    paas_idx = _first_positional_index(parser, argv)
    if paas_idx is not None and argv[paas_idx] == "paas":
        sys.exit(_paas_command(_paas_argv(argv[:paas_idx], argv[paas_idx + 1:])))
    first = _first_positional(parser, argv)
    if first is not None and first not in CLI_SUBCOMMANDS:
        # Execute mode: un.py FILE  or  un.py -s LANG 'code'
        parser = _build_parser(subcommands=False)
    args = parser.parse_args(argv)

    # Show help before credential lookup when invoked with no command/source
    if not args.command and not args.source and not args.shell:
        parser.print_help()
        sys.exit(2)

    # Validate --fork / --cron* / --no-start / --max-unattended before credential lookup or network
    if args.command == "service":
        fork_val = getattr(args, "fork", None)
        cron_val = getattr(args, "cron", None)
        cron_set_val = getattr(args, "cron_set", None)
        cron_sync_val = getattr(args, "cron_sync", None)
        cron_clear_val = getattr(args, "cron_clear", None)
        if fork_val is not None and not fork_val:
            print("Error: --fork requires a service ID", file=sys.stderr)
            sys.exit(2)
        if cron_val is not None and not cron_val:
            print("Error: --cron requires a service ID", file=sys.stderr)
            sys.exit(2)
        if cron_sync_val is not None and not cron_sync_val:
            print("Error: --cron-sync requires a service ID", file=sys.stderr)
            sys.exit(2)
        if cron_clear_val is not None and not cron_clear_val:
            print("Error: --cron-clear requires a service ID", file=sys.stderr)
            sys.exit(2)
        if getattr(args, "no_start", False) and not fork_val:
            print("Error: --no-start applies to --fork", file=sys.stderr)
            sys.exit(2)
        raw_max_u = getattr(args, "max_unattended", None)
        if raw_max_u is not None:
            if not cron_set_val and not cron_sync_val:
                print("Error: --max-unattended applies to --cron-set or --cron-sync", file=sys.stderr)
                sys.exit(2)
            try:
                raw_s = raw_max_u.strip() if isinstance(raw_max_u, str) else ""
                digits = raw_s[1:] if raw_s[:1] in ("+", "-") else raw_s
                if not digits or not all("0" <= ch <= "9" for ch in digits):
                    raise ValueError(f"--max-unattended must be an integer between 1 and 100 (got {raw_max_u!r})")
                args.max_unattended = _validate_max_unattended(int(raw_s))
            except ValueError as e:
                print(f"Error: {e}", file=sys.stderr)
                sys.exit(2)
        if cron_set_val is not None:
            if len(cron_set_val) != 3 or not cron_set_val[0]:
                print('Error: usage: un service --cron-set ID "SCHEDULE" "COMMAND" [--max-unattended N]', file=sys.stderr)
                sys.exit(2)
            if not cron_set_val[1] or not cron_set_val[2]:
                print("Error: --cron-set needs a non-empty schedule and command", file=sys.stderr)
                sys.exit(2)
        target_sid = (
            fork_val or cron_val or cron_sync_val or cron_clear_val
            or (cron_set_val[0] if cron_set_val else None)
        )
        if target_sid is not None:
            try:
                _validate_path_segment(target_sid, "service_id")
            except ValueError as e:
                print(f"Error: {e}", file=sys.stderr)
                sys.exit(2)

    # Resolve credentials
    try:
        public_key, secret_key = _resolve_credentials(
            args.public_key, args.secret_key, args.account
        )
    except CredentialsError as e:
        print(f"Error: {e}", file=sys.stderr)
        sys.exit(3)

    try:
        # Handle subcommands
        if args.command == "session":
            _handle_session_command(args, public_key, secret_key)
        elif args.command == "service":
            _handle_service_command(args, public_key, secret_key)
        elif args.command == "service-env":
            _handle_service_env_command(args, public_key, secret_key)
        elif args.command == "snapshot":
            _handle_snapshot_command(args, public_key, secret_key)
        elif args.command == "image":
            _handle_image_command(args, public_key, secret_key)
        elif args.command == "key":
            if getattr(args, "rotate", False):
                _handle_key_rotate(args, public_key, secret_key)
            elif getattr(args, "buy_credit", False):
                _handle_key_buy_credit(public_key, secret_key)
            else:
                _handle_key_command(public_key, secret_key)
        elif args.command == "languages":
            _handle_languages_command(args, public_key, secret_key)
        elif args.source or args.shell:
            _handle_execute_command(args, public_key, secret_key)
        else:
            parser.print_help()
            sys.exit(2)
    except CredentialsError as e:
        print(f"Error: {e}", file=sys.stderr)
        sys.exit(3)
    except UnsandboxAPIError as e:
        print(format_http_error(e), file=sys.stderr)
        sys.exit(3 if e.status_code == 401 else 4)
    except requests.exceptions.HTTPError as e:
        if e.response is not None and e.response.status_code == 401:
            print("Error: Authentication failed", file=sys.stderr)
            sys.exit(3)
        print(f"Error: API error - {e}", file=sys.stderr)
        sys.exit(4)
    except requests.exceptions.RequestException as e:
        print(f"Error: Network error - {e}", file=sys.stderr)
        sys.exit(1)
    except Exception as e:
        print(f"Error: {e}", file=sys.stderr)
        sys.exit(1)


def _is_safe_artifact_filename(name: Any) -> bool:
    """Strict basename check for a server-supplied artifact filename.

    Non-empty, at most 255 UTF-8 bytes, not "." or "..", no leading "-", no
    "/" or "\\", and no NUL/control bytes (< 0x20) or DEL (0x7F).
    """
    if not isinstance(name, str) or not name:
        return False
    if name in (".", "..") or name.startswith("-"):
        return False
    try:
        raw = name.encode("utf-8")
    except UnicodeError:
        return False
    if len(raw) > 255:
        return False
    return not any(b in (0x2F, 0x5C, 0x7F) or b < 0x20 for b in raw)


def _save_artifacts(artifacts: Any, out_dir: Optional[str]) -> int:
    """Write execute-response artifacts into out_dir (created 0700 if missing).

    Unsafe filenames are skipped with a warning, a symlink at our target path
    is refused, and each file goes to an O_EXCL|O_NOFOLLOW temp file that is
    then renamed into place. Returns our count of artifacts not saved.
    """
    import base64 as _b64
    import binascii as _binascii

    if not isinstance(artifacts, list) or not artifacts:
        return 0
    directory = Path(out_dir) if out_dir else Path(".")
    if not directory.exists():
        try:
            directory.mkdir(mode=0o700, parents=True, exist_ok=True)
        except OSError as e:
            print(f"Error: cannot create artifact directory {directory}: {e}", file=sys.stderr)
            return len(artifacts)
    elif not directory.is_dir():
        print(f"Error: artifact output path is not a directory: {directory}", file=sys.stderr)
        return len(artifacts)

    failures = 0
    for artifact in artifacts:
        filename = artifact.get("filename") if isinstance(artifact, dict) else None
        if not _is_safe_artifact_filename(filename):
            print(f"Warning: skipping artifact with unsafe filename {filename!r}", file=sys.stderr)
            failures += 1
            continue
        encoded = artifact.get("content_base64")
        if not isinstance(encoded, str):
            encoded = artifact.get("content")
        if not isinstance(encoded, str):
            print(f"Warning: skipping artifact {filename!r} with no content", file=sys.stderr)
            failures += 1
            continue
        try:
            data = _b64.b64decode(encoded, validate=False)
        except (ValueError, _binascii.Error) as e:
            print(f"Warning: skipping artifact {filename!r}: invalid base64 ({e})", file=sys.stderr)
            failures += 1
            continue

        target = directory / filename
        tmp = directory / f".un-artifact.{secrets.token_hex(8)}.tmp"
        try:
            if target.is_symlink():
                raise OSError("refusing to write through symlink")
            flags = os.O_WRONLY | os.O_CREAT | os.O_EXCL | getattr(os, "O_NOFOLLOW", 0)
            fd = os.open(tmp, flags, 0o700)
            try:
                with os.fdopen(fd, "wb") as f:
                    f.write(data)
                    f.flush()
                    os.fsync(f.fileno())
                os.chmod(tmp, 0o700)
                os.replace(tmp, target)
            except BaseException:
                try:
                    tmp.unlink()
                except OSError:
                    pass
                raise
            print(f"Saved: {target}", file=sys.stderr)
        except OSError as e:
            print(f"Error: could not write artifact {target}: {e}", file=sys.stderr)
            failures += 1
    return failures


def _handle_execute_command(args, public_key: str, secret_key: str):
    """Handle code execution command."""
    # Determine language and code
    if args.shell:
        # Inline code mode
        if not args.source:
            print("Error: Code required with -s/--shell", file=sys.stderr)
            sys.exit(2)
        language = args.shell
        code = args.source
    else:
        # File mode
        if not args.source:
            print("Error: Source file required", file=sys.stderr)
            sys.exit(2)

        # Detect language from filename
        language = detect_language(args.source)
        if not language:
            print(f"Error: Cannot detect language from '{args.source}'", file=sys.stderr)
            sys.exit(2)

        # Read source file
        try:
            with open(args.source, "r") as f:
                code = f.read()
        except FileNotFoundError:
            print(f"Error: File not found: {args.source}", file=sys.stderr)
            sys.exit(1)
        except Exception as e:
            print(f"Error: Failed to read file: {e}", file=sys.stderr)
            sys.exit(1)

    # Forward -e/-f/-F/-n/-v into the /execute payload.
    exec_opts = _build_cli_execute_options(args)

    # Execute code. -a requests artifacts; -o DIR implies -a.
    want_artifacts = bool(getattr(args, "artifacts", False) or getattr(args, "output", None))
    if want_artifacts:
        public_key, secret_key = _resolve_credentials(public_key, secret_key)
        payload = _with_execute_options(
            _with_os(
                {"language": language, "code": code, "return_artifact": True},
                getattr(args, "os", None),
            ),
            **exec_opts,
        )
        result = _make_request("POST", "/execute", public_key, secret_key, payload)
    else:
        result = execute_code(
            language, code, public_key, secret_key,
            target_os=getattr(args, "os", None),
            **exec_opts,
        )

    # HTTP 202 / queued job: poll until terminal (bounded) before reporting.
    if result.get("job_id") and (
        "stdout" not in result or result.get("status") in ("pending", "running", "queued")
    ):
        result = wait_for_job(result["job_id"], public_key, secret_key, timeout=600)

    # Output result
    stdout = result.get("stdout", "")
    stderr = result.get("stderr", "")
    exit_code = result.get("exit_code", 0)
    execution_time = result.get("execution_time_ms", 0)

    if stdout:
        print(stdout, end="")
        if not stdout.endswith("\n"):
            print()

    if stderr:
        print(stderr, end="", file=sys.stderr)
        if not stderr.endswith("\n"):
            print(file=sys.stderr)

    artifact_failures = 0
    if want_artifacts:
        artifact_failures = _save_artifacts(result.get("artifacts"), getattr(args, "output", None))

    print("---")
    print(f"Exit code: {exit_code}")
    print(f"Execution time: {execution_time}ms")

    try:
        exit_code = int(exit_code or 0)
    except (TypeError, ValueError):
        exit_code = 1
    if exit_code == 0 and result.get("status") in ("failed", "timeout", "cancelled"):
        exit_code = 1
    if exit_code != 0:
        final_code = exit_code if 1 <= exit_code <= 255 else 1
        sys.exit(final_code)
    sys.exit(1 if artifact_failures else 0)


def _handle_session_command(args, public_key: str, secret_key: str):
    """Handle session subcommand."""
    if args.list:
        sessions = list_sessions(public_key, secret_key)
        print(_format_list_output(sessions, "session"))
    elif args.attach:
        # Get session info for attach
        session = get_session(args.attach, public_key, secret_key)
        print(f"Session ID: {session.get('id', session.get('session_id', ''))}")
        print(f"Status: {session.get('status', 'unknown')}")
        print(f"WebSocket URL: wss://api.unsandbox.com/sessions/{args.attach}/shell")
        print("\nUse a WebSocket client to connect interactively.")
    elif args.kill:
        result = delete_session(args.kill, public_key, secret_key)
        print(f"Session {args.kill} terminated")
    elif args.freeze:
        result = freeze_session(args.freeze, public_key, secret_key)
        print(f"Session {args.freeze} frozen")
    elif args.unfreeze:
        result = unfreeze_session(args.unfreeze, public_key, secret_key)
        print(f"Session {args.unfreeze} unfrozen")
    elif args.boost:
        result = boost_session(args.boost, public_key, secret_key, vcpu=getattr(args, "vcpu", None))
        print(f"Session {args.boost} boosted")
    elif args.unboost:
        result = unboost_session(args.unboost, public_key, secret_key)
        print(f"Session {args.unboost} unboosted")
    elif args.snapshot:
        snapshot_id = session_snapshot(
            args.snapshot, public_key, secret_key,
            name=args.snapshot_name,
            hot=args.hot
        )
        print(f"Snapshot created: {snapshot_id}")
    else:
        # Create new session
        multiplexer = None
        if args.tmux:
            multiplexer = "tmux"
        elif args.screen:
            multiplexer = "screen"

        session_input_files = _build_cli_input_files(args)

        result = create_session(
            shell=args.shell,
            network_mode="semitrusted" if hasattr(args, 'network') and args.network == "semitrusted" else "zerotrust",
            public_key=public_key,
            secret_key=secret_key,
            multiplexer=multiplexer,
            vcpu=getattr(args, "vcpu", 1) or 1,
            target_os=getattr(args, "os", None),
            audit=args.audit,
            input_files=session_input_files,
        )

        session_id = result.get("session_id", result.get("id", ""))
        print(f"Session created: {session_id}")
        print(f"WebSocket URL: wss://api.unsandbox.com/sessions/{session_id}/shell")


def _handle_service_command(args, public_key: str, secret_key: str):
    """Handle service subcommand."""
    if args.list:
        services = list_services(public_key, secret_key)
        print(_format_list_output(services, "service"))
    elif args.info:
        service = get_service(args.info, public_key, secret_key)
        print(json.dumps(service, indent=2))
    elif args.logs:
        result = get_service_logs(args.logs, all_logs=True, public_key=public_key, secret_key=secret_key)
        print(result.get("log", ""))
    elif args.tail:
        result = get_service_logs(args.tail, all_logs=False, public_key=public_key, secret_key=secret_key)
        print(result.get("log", ""))
    elif args.freeze:
        result = freeze_service(args.freeze, public_key, secret_key)
        print(f"Service {args.freeze} frozen")
    elif args.unfreeze:
        result = unfreeze_service(args.unfreeze, public_key, secret_key)
        print(f"Service {args.unfreeze} unfrozen")
    elif getattr(args, "set_unfreeze_on_demand", None):
        service_id, raw_enabled = args.set_unfreeze_on_demand
        lowered = raw_enabled.lower()
        if lowered in ("true", "1"):
            enabled = True
        elif lowered in ("false", "0"):
            enabled = False
        else:
            print(
                f"Error: --set-unfreeze-on-demand requires true or false, got '{raw_enabled}'",
                file=sys.stderr,
            )
            sys.exit(2)
        result = set_unfreeze_on_demand(service_id, enabled, public_key, secret_key)
        print(f"Service {service_id} unfreeze_on_demand set to {str(enabled).lower()}")
    elif getattr(args, "auto_unfreeze", None):
        set_unfreeze_on_demand(args.auto_unfreeze, True, public_key, secret_key)
        print(f"Service {args.auto_unfreeze} auto-unfreeze enabled")
    elif getattr(args, "no_auto_unfreeze", None):
        set_unfreeze_on_demand(args.no_auto_unfreeze, False, public_key, secret_key)
        print(f"Service {args.no_auto_unfreeze} auto-unfreeze disabled")
    elif getattr(args, "show_freeze_page", None):
        set_show_freeze_page(args.show_freeze_page, True, public_key, secret_key)
        print(f"Service {args.show_freeze_page} show_freeze_page enabled")
    elif getattr(args, "no_show_freeze_page", None):
        set_show_freeze_page(args.no_show_freeze_page, False, public_key, secret_key)
        print(f"Service {args.no_show_freeze_page} show_freeze_page disabled")
    elif args.destroy:
        result = delete_service(args.destroy, public_key, secret_key)
        print(f"Service {args.destroy} destroyed")
    elif args.lock:
        result = lock_service(args.lock, public_key, secret_key)
        print(f"Service {args.lock} locked")
    elif args.unlock:
        result = unlock_service(args.unlock, public_key, secret_key)
        print(f"Service {args.unlock} unlocked")
    elif getattr(args, 'add_domain', None):
        if args.domains is None:
            print("Error: --domains required with --add-domain", file=sys.stderr)
            sys.exit(2)
        domains = [d.strip() for d in args.domains.split(",") if d.strip()]
        if not domains:
            print("Error: --domains must specify at least one domain with --add-domain", file=sys.stderr)
            sys.exit(2)
        result = update_service_domains(args.add_domain, domains, "add", public_key, secret_key)
        print(f"Domains added to {args.add_domain}")
        print(f"Domains: {result.get('custom_domains', [])}")
    elif getattr(args, 'remove_domain', None):
        if args.domains is None:
            print("Error: --domains required with --remove-domain", file=sys.stderr)
            sys.exit(2)
        domains = [d.strip() for d in args.domains.split(",") if d.strip()]
        if not domains:
            print("Error: --domains must specify at least one domain with --remove-domain", file=sys.stderr)
            sys.exit(2)
        result = update_service_domains(args.remove_domain, domains, "remove", public_key, secret_key)
        print(f"Domains removed from {args.remove_domain}")
        print(f"Domains: {result.get('custom_domains', [])}")
    elif getattr(args, 'set_domains', None):
        if args.domains is None:
            print("Error: --domains required with --set-domains", file=sys.stderr)
            sys.exit(2)
        domains = [d.strip() for d in args.domains.split(",") if d.strip()]
        result = update_service_domains(args.set_domains, domains, "custom_domains", public_key, secret_key)
        print(f"Domains set for {args.set_domains}")
        print(f"Domains: {result.get('custom_domains', [])}")
    elif args.resize:
        vcpu = getattr(args, 'vcpu', 1) or 1
        result = update_service(args.resize, public_key, secret_key, vcpu=vcpu)
        print(f"Service {args.resize} resized to {vcpu} vCPU(s)")
    elif args.redeploy:
        bootstrap = None
        if args.bootstrap_file:
            with open(args.bootstrap_file, "r") as f:
                bootstrap = f.read()
        elif args.bootstrap:
            bootstrap = args.bootstrap

        # Build input_files from -f args
        service_input_files = None
        if getattr(args, 'files', None):
            import base64 as _b64
            service_input_files = []
            for fpath in args.files:
                with open(fpath, "rb") as ff:
                    encoded = _b64.b64encode(ff.read()).decode("ascii")
                service_input_files.append({
                    "filename": os.path.basename(fpath),
                    "content": encoded,
                })

        result = redeploy_service(args.redeploy, bootstrap=bootstrap, input_files=service_input_files, public_key=public_key, secret_key=secret_key)
        print(f"Service {args.redeploy} redeployed")
    elif args.execute:
        service_id, command = args.execute
        result = execute_in_service(service_id, command, public_key=public_key, secret_key=secret_key)
        # Handle async result if not already polled
        status = result.get("status") if isinstance(result, dict) else None
        if isinstance(result, dict) and result.get("job_id") and (
            ("stdout" not in result and "output" not in result and status not in ("completed", "failed", "timeout", "cancelled"))
            or status in ("pending", "running", "queued")
        ):
            exec_result = wait_for_job(result["job_id"], public_key, secret_key)
        else:
            exec_result = result
        stdout = exec_result.get("stdout", "")
        stderr = exec_result.get("stderr", "")
        if stdout:
            print(stdout, end="")
        if stderr:
            print(stderr, end="", file=sys.stderr)
        # Propagate the remote command's exit code
        try:
            rc = int(exec_result.get("exit_code", 0) or 0)
        except (TypeError, ValueError):
            rc = 1
        if rc == 0 and exec_result.get("status") in ("failed", "timeout", "cancelled"):
            rc = 1
        if rc != 0:
            sys.stdout.flush()
            sys.exit(rc if 0 < rc < 256 else 1)
    elif args.dump_bootstrap:
        if len(args.dump_bootstrap) > 2:
            print("Error: --dump-bootstrap takes ID and optional FILE", file=sys.stderr)
            sys.exit(2)
        service_id = args.dump_bootstrap[0]
        if not service_id:
            print("Error: --dump-bootstrap requires a service ID", file=sys.stderr)
            sys.exit(1)
        _validate_path_segment(service_id, "service_id")
        dump_file = args.dump_bootstrap[1] if len(args.dump_bootstrap) == 2 else None
        if args.dump_file is not None:
            if not args.dump_file:
                print("Error: --dump-file requires a file path", file=sys.stderr)
                sys.exit(1)
            dump_file = args.dump_file
        print(f"Fetching bootstrap script from {service_id}...", file=sys.stderr)
        exec_result = execute_in_service(
            service_id, "cat /tmp/bootstrap.sh", public_key=public_key, secret_key=secret_key
        )
        if exec_result.get("job_id") and (
            exec_result.get("stdout") is None
            or exec_result.get("status") in ("pending", "running", "queued")
        ) and exec_result.get("status") not in ("completed", "failed", "timeout", "cancelled"):
            exec_result = wait_for_job(exec_result["job_id"], public_key, secret_key)
        nested = exec_result.get("result") if isinstance(exec_result.get("result"), dict) else {}
        bootstrap = exec_result.get("stdout")
        if bootstrap is None:
            bootstrap = nested.get("stdout")
        status = exec_result.get("status") or nested.get("status")
        raw_rc = exec_result.get("exit_code")
        if raw_rc is None:
            raw_rc = nested.get("exit_code", 0)
        try:
            rc = int(raw_rc or 0)
        except (TypeError, ValueError):
            rc = 1
        failed = (status in ("failed", "timeout", "cancelled")) or (rc != 0)
        if isinstance(bootstrap, str) and bootstrap and not failed:
            if dump_file:
                try:
                    _write_private_atomic(Path(dump_file), bootstrap, mode=0o700)
                except OSError as exc:
                    print(f"Error: Could not write to {dump_file}: {exc}", file=sys.stderr)
                    sys.exit(1)
                print(f"Bootstrap saved to {dump_file}")
            else:
                print(bootstrap, end="")
        else:
            print("Error: Failed to fetch bootstrap (service not running or no bootstrap file)", file=sys.stderr)
            sys.exit(1)
    elif args.snapshot:
        snapshot_id = service_snapshot(
            args.snapshot, public_key, secret_key,
            name=getattr(args, 'snapshot_name', None),
            hot=getattr(args, 'hot', False)
        )
        print(f"Snapshot created: {snapshot_id}")
    elif getattr(args, "fork", None):
        ports = _parse_cli_ports(args.ports) if args.ports is not None else None
        network = args.network if getattr(args, "_network_explicit", False) else None
        vcpu = getattr(args, "vcpu", None)
        start = False if getattr(args, "no_start", False) else None
        result = service_fork(
            args.fork,
            name=args.name,
            ports=ports,
            vcpu=vcpu,
            network=network,
            start=start,
            public_key=public_key,
            secret_key=secret_key,
        )
        _print_fork_result(result, args.fork, as_json=bool(getattr(args, "json", False)))
    elif getattr(args, "cron", None):
        result = service_cron_get(args.cron, public_key=public_key, secret_key=secret_key)
        _print_cron_state(result, args.cron, as_json=bool(getattr(args, "json", False)))
    elif getattr(args, "cron_set", None):
        sid, sched, cmd = args.cron_set
        result = service_cron_set(
            sid,
            sched,
            cmd,
            max_unattended=getattr(args, "max_unattended", None),
            public_key=public_key,
            secret_key=secret_key,
        )
        _print_cron_state(result, sid, as_json=bool(getattr(args, "json", False)), updated=True)
    elif getattr(args, "cron_sync", None):
        result = service_cron_sync(
            args.cron_sync,
            max_unattended=getattr(args, "max_unattended", None),
            public_key=public_key,
            secret_key=secret_key,
        )
        _print_cron_state(result, args.cron_sync, as_json=bool(getattr(args, "json", False)), updated=True)
    elif getattr(args, "cron_clear", None):
        result = service_cron_clear(args.cron_clear, public_key=public_key, secret_key=secret_key)
        _print_cron_clear(result, args.cron_clear, as_json=bool(getattr(args, "json", False)))
    elif args.name:
        # Create new service
        if not args.ports:
            print("Error: --ports required when creating service", file=sys.stderr)
            sys.exit(2)

        ports = _parse_cli_ports(args.ports)

        bootstrap = None
        if args.bootstrap_file:
            with open(args.bootstrap_file, "r") as f:
                bootstrap = f.read()
        elif args.bootstrap:
            bootstrap = args.bootstrap

        custom_domains = None
        if args.domains:
            custom_domains = [d.strip() for d in args.domains.split(",") if d.strip()] or None

        # Build input_files from -f/-F args
        service_input_files = _build_cli_input_files(args)

        # Build env dict from --env-file and -e/--env before creating service
        env_dict: Dict[str, str] = {}
        if getattr(args, "env_file", None):
            env_dict.update(_parse_env_file(args.env_file))
        env_items = list(getattr(args, "env", None) or []) + list(getattr(args, "service_env", None) or [])
        for item in env_items:
            if "=" not in item:
                print(f"Error: Invalid env format '{item}' (expected KEY=VAL)", file=sys.stderr)
                sys.exit(2)
            key, value = item.split("=", 1)
            env_dict[key] = value

        result = create_service(
            name=args.name,
            ports=ports,
            bootstrap=bootstrap,
            public_key=public_key,
            secret_key=secret_key,
            network_mode=getattr(args, "network", None) or "zerotrust",
            custom_domains=custom_domains,
            vcpu=getattr(args, 'vcpu', 1) or 1,
            service_type=args.service_type,
            unfreeze_on_demand=bool(getattr(args, "unfreeze_on_demand", False)),
            golden_image=getattr(args, 'golden_image', None),
            input_files=service_input_files,
            target_os=getattr(args, "os", None),
        )

        service_id = result.get("service_id", result.get("id", ""))
        if env_dict and service_id:
            set_service_env(service_id, env_dict, public_key, secret_key)
        print(f"Service created: {service_id}")
        print(f"URL: https://{args.name}.on.unsandbox.com")
    else:
        print("Error: No action specified for service command", file=sys.stderr)
        sys.exit(2)


def _handle_service_env_command(args, public_key: str, secret_key: str):
    """Handle service env subcommand."""
    if args.action == "status":
        result = get_service_env(args.service_id, public_key, secret_key)
        print(f"Has vault: {result.get('has_vault', False)}")
        print(f"Variable count: {result.get('count', 0)}")
        if result.get('updated_at'):
            print(f"Updated at: {result.get('updated_at')}")
    elif args.action == "set":
        # Read env from file or stdin
        if args.env_file:
            env_dict = _parse_env_file(args.env_file)
        else:
            # Read from stdin
            print("Enter environment variables (KEY=VALUE), one per line. Ctrl+D to finish:", file=sys.stderr)
            env_dict = {}
            for line in sys.stdin:
                line = line.strip()
                if line and "=" in line:
                    key, _, value = line.partition("=")
                    env_dict[key.strip()] = value.strip()

        result = set_service_env(args.service_id, env_dict, public_key, secret_key)
        print(f"Environment set: {result.get('count', len(env_dict))} variables")
    elif args.action == "export":
        result = export_service_env(args.service_id, public_key, secret_key)
        env_content = result.get("env", "")
        print(env_content)
    elif args.action == "delete":
        result = delete_service_env(args.service_id, public_key=public_key, secret_key=secret_key)
        print(f"Environment vault deleted for service {args.service_id}")


def _handle_snapshot_command(args, public_key: str, secret_key: str):
    """Handle snapshot subcommand."""
    if args.list:
        snapshots = list_snapshots(public_key, secret_key)
        print(_format_list_output(snapshots, "snapshot"))
    elif args.info:
        # Get snapshot info via listing and filtering
        snapshots = list_snapshots(public_key, secret_key)
        snapshot = next((s for s in snapshots if s.get("id") == args.info or s.get("snapshot_id") == args.info), None)
        if snapshot:
            print(json.dumps(snapshot, indent=2))
        else:
            print(f"Error: Snapshot {args.info} not found", file=sys.stderr)
            sys.exit(1)
    elif args.restore:
        result = restore_snapshot(args.restore, public_key, secret_key)
        print(f"Snapshot {args.restore} restored")
        if result:
            print(json.dumps(result, indent=2))
    elif args.delete:
        result = delete_snapshot(args.delete, public_key, secret_key)
        print(f"Snapshot {args.delete} deleted")
    elif args.lock:
        result = lock_snapshot(args.lock, public_key, secret_key)
        print(f"Snapshot {args.lock} locked")
    elif args.unlock:
        result = unlock_snapshot(args.unlock, public_key, secret_key)
        print(f"Snapshot {args.unlock} unlocked")
    elif args.clone:
        clone_type = args.clone_type or "session"
        ports = None
        if args.ports is not None:
            ports = _parse_cli_ports(args.ports)

        result = clone_snapshot(
            args.clone,
            clone_type=clone_type,
            name=args.name,
            public_key=public_key,
            secret_key=secret_key,
            shell=args.shell,
            ports=ports,
        )

        if clone_type == "session":
            print(f"Session created: {result.get('session_id', result.get('id', ''))}")
        else:
            print(f"Service created: {result.get('service_id', result.get('id', ''))}")
    else:
        print("Error: No action specified for snapshot command", file=sys.stderr)
        sys.exit(2)


def _handle_image_command(args, public_key: str, secret_key: str):
    """Handle image subcommand."""
    image_filter = getattr(args, "image_filter", None)
    if args.list or (image_filter and not any((
            args.info, args.delete, args.lock, args.unlock, args.publish, args.visibility,
            args.spawn, args.clone, args.grant, args.revoke, args.trusted, args.transfer))):
        result = list_images(image_filter, public_key=public_key, secret_key=secret_key)
        images = result.get("images", []) if isinstance(result, dict) else (result or [])
        print(_format_list_output(images, "image"))
    elif args.info:
        image = get_image(args.info, public_key=public_key, secret_key=secret_key)
        print(json.dumps(image, indent=2))
    elif args.delete:
        result = delete_image(args.delete, public_key=public_key, secret_key=secret_key)
        print(f"Image {args.delete} deleted")
    elif args.lock:
        result = lock_image(args.lock, public_key=public_key, secret_key=secret_key)
        print(f"Image {args.lock} locked")
    elif args.unlock:
        result = unlock_image(args.unlock, public_key=public_key, secret_key=secret_key)
        print(f"Image {args.unlock} unlocked")
    elif args.publish:
        if not args.source_type:
            print("Error: --source-type required for --publish", file=sys.stderr)
            sys.exit(2)
        result = image_publish(
            source_type=args.source_type,
            source_id=args.publish,
            name=args.name,
            description=args.description,
            public_key=public_key,
            secret_key=secret_key,
        )
        image_id = result.get("job_id") or result.get("id") or result.get("image_id") or ""
        print(f"Image published: {image_id}")
    elif args.visibility:
        image_id, mode = args.visibility
        if mode not in ("private", "unlisted", "public"):
            print(f"Error: Invalid visibility mode '{mode}'. Must be private, unlisted, or public", file=sys.stderr)
            sys.exit(2)
        result = set_image_visibility(image_id, mode, public_key=public_key, secret_key=secret_key)
        print(f"Image {image_id} visibility set to {mode}")
    elif args.spawn:
        if not args.name:
            print("Error: --name required for --spawn", file=sys.stderr)
            sys.exit(2)
        ports = None
        if args.ports is not None:
            ports = _parse_cli_ports(args.ports)
        result = spawn_from_image(
            args.spawn,
            name=args.name,
            ports=ports,
            public_key=public_key,
            secret_key=secret_key,
        )
        service_id = result.get("service_id", result.get("id", ""))
        print(f"Service spawned: {service_id}")
    elif args.clone:
        result = clone_image(
            args.clone,
            name=args.name,
            description=args.description,
            public_key=public_key,
            secret_key=secret_key,
        )
        image_id = result.get("image_id", result.get("id", ""))
        print(f"Image cloned: {image_id}")
    elif args.grant:
        image_id, key = args.grant
        grant_image_access(image_id, key, public_key=public_key, secret_key=secret_key)
        print(f"Image {image_id} access granted to {key}")
    elif args.revoke:
        image_id, key = args.revoke
        revoke_image_access(image_id, key, public_key=public_key, secret_key=secret_key)
        print(f"Image {image_id} access revoked from {key}")
    elif args.trusted:
        result = list_image_trusted(args.trusted, public_key=public_key, secret_key=secret_key)
        keys = []
        if isinstance(result, dict):
            keys = result.get("trusted_keys") or result.get("trusted") or []
        elif isinstance(result, list):
            keys = result
        if not keys:
            print("No trusted API keys.")
        for k in keys:
            if isinstance(k, dict):
                print(k.get("api_key") or k.get("trusted_api_key") or json.dumps(k))
            else:
                print(k)
    elif args.transfer:
        image_id, key = args.transfer
        transfer_image(image_id, key, public_key=public_key, secret_key=secret_key)
        print(f"Image {image_id} transferred to {key}")
    else:
        print("Error: No action specified for image command", file=sys.stderr)
        sys.exit(2)


def _key_billing(result: dict) -> str:
    """Billing from a /keys/validate payload: "billing" when set, else derived from
    the deprecated "tier" (-1 free, 0 demo, other credit), else "N/A"."""
    billing = result.get("billing")
    if isinstance(billing, str) and billing:
        return billing
    tier = result.get("tier")
    if isinstance(tier, (int, float)) and not isinstance(tier, bool):
        return "free" if tier == -1 else "demo" if tier == 0 else "credit"
    return "N/A"


def _is_safe_browser_url(url: str) -> bool:
    """True only for an absolute http(s) URL with a host and no control or
    whitespace characters (safe to hand to a browser opener as one argv item)."""
    if not isinstance(url, str) or not url:
        return False
    if any(ch.isspace() or ord(ch) < 0x20 or 0x7F <= ord(ch) <= 0x9F for ch in url):
        return False
    try:
        parsed = urlparse(url)
        host = parsed.hostname
    except ValueError:
        return False
    return parsed.scheme.lower() in ("http", "https") and bool(host)


def _handle_key_buy_credit(public_key: str, secret_key: str):
    """un key --buy-credit: open our portal's buy credit page.

    Launches our opener with an argv list (never a shell, never
    os.startfile / ShellExecute / `cmd /c start`): rundll32 on Windows,
    open on macOS, xdg-open elsewhere."""
    public_key, _ = _resolve_credentials(public_key, secret_key)
    try:
        url = buy_credit_url(public_key, PORTAL_BASE)
    except ValueError as e:
        print(f"Error: {e}", file=sys.stderr)
        sys.exit(2)
    if not _is_safe_browser_url(url):
        print(f"Error: refusing to open unsafe buy credit URL: {url!r}", file=sys.stderr)
        sys.exit(2)
    print("Opening buy credit page in browser...")
    print(f"If browser doesn't open, visit: {url}")
    if sys.platform == "darwin":
        argv = ["open", url]
    elif sys.platform.startswith("win") or sys.platform == "cygwin":
        argv = ["rundll32", "url.dll,FileProtocolHandler", url]
    else:
        argv = ["xdg-open", url]
    try:
        import subprocess
        subprocess.Popen(
            argv,
            shell=False,
            stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
    except Exception:
        pass  # launch failure is not fatal; URL already printed


def _handle_key_command(public_key: str, secret_key: str):
    """Handle key validation command (CLI_SPEC.md: `un key` output)."""
    _check_requests()
    api_base = _validate_base_url(API_BASE, "API_BASE")
    public_key, secret_key = _resolve_credentials(public_key, secret_key)
    timestamp = int(time.time())
    headers = {
        "Authorization": f"Bearer {public_key}",
        "X-Timestamp": str(timestamp),
        "X-Signature": _sign_request(secret_key, timestamp, "POST", "/keys/validate", ""),
        "Content-Type": "application/json",
    }
    try:
        response = requests.post(
            f"{api_base}/keys/validate", headers=headers, data="", timeout=30, allow_redirects=False
        )
    except requests.RequestException as e:
        print(f"Error: {e}", file=sys.stderr)
        sys.exit(1)
    try:
        result = response.json()
    except ValueError:
        result = {}
    if not isinstance(result, dict):
        result = {}

    if response.status_code == 200:
        state = result.get("status") or ("active" if result.get("valid") else "invalid")
        reason = f"status {state}"
    elif response.status_code == 401:
        reason = str(result.get("error") or "unauthorized")
        state = {":expired": "expired", "expired": "expired",
                 ":suspended": "suspended", "suspended": "suspended"}.get(reason, "invalid")
    else:
        if isinstance(_api_error_from_response(response), (PaymentRequiredError, RateLimitedError)):
            print(_http_error_text(response), file=sys.stderr)
            sys.exit(4)
        msg = result.get("error") or result.get("message") or response.text
        print(f"Error: HTTP {response.status_code} {msg}", file=sys.stderr)
        sys.exit(4)

    if state != "active":
        if state == "expired":
            print("Expired")
            print(f"Public Key: {public_key}")
            print(f"To buy credit: Visit {buy_credit_url(public_key, PORTAL_BASE)}")
        elif state == "suspended":
            print("Suspended")
            print(f"Public Key: {public_key}")
        else:
            print("Invalid")
            print(f"Public Key: {public_key}")
            print(f"Reason: {reason}")
        sys.exit(3)

    expires = remaining = "N/A"
    vt = result.get("valid_through")
    if isinstance(vt, (int, float)):
        secs = int(vt // 1000)
        expires = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime(secs))
        left = secs - int(time.time())
        if left <= 0:
            remaining = "expired"
        else:
            remaining = f"{left // 86400}d {left % 86400 // 3600}h {left % 3600 // 60}m"
    billing = _key_billing(result)
    concurrency = result.get("concurrency")
    print("Valid")
    print(f"Public Key: {public_key}")
    print(f"Billing: {billing}")
    print(f"Concurrency: {concurrency if concurrency is not None else 'N/A'}")
    credit = result.get("credit_balance_usd")
    if billing == "credit" and credit is not None:
        print(f"Credit: ${credit}")
    print(f"Status: {result.get('status') or 'N/A'}")
    print(f"Expires: {expires}")
    print(f"Time Remaining: {remaining}")


def _credentials_csv_path(args) -> Optional[Path]:
    """The accounts.csv the CLI's credentials came from, or None (flags / env vars).
    Mirrors _resolve_credentials' tiers."""
    if args.public_key and args.secret_key:
        return None
    if args.account is None and os.environ.get("UNSANDBOX_PUBLIC_KEY") and os.environ.get("UNSANDBOX_SECRET_KEY"):
        return None
    index = args.account if args.account is not None else _parse_account_env()
    for path in (_get_unsandbox_dir() / "accounts.csv", Path("accounts.csv")):
        if _load_credentials_from_csv(path, index):
            return path
    return None


def _rewrite_accounts_csv(path: Path, public_key: str, new_secret: str) -> bool:
    """Replace the secret on the line whose first field is public_key. Every other
    line, field, comment and the order stay as they are. Temp file (0600) + rename."""
    path = Path(path)
    lock_fd = None
    if fcntl is not None:
        lock_path = path.with_name(f".{path.name}.lock")
        # O_NOFOLLOW: never follow a symlink planted at our lock path, and
        # fchmod our opened descriptor rather than chmod-by-path.
        lock_fd = os.open(lock_path, os.O_RDWR | os.O_CREAT | getattr(os, "O_NOFOLLOW", 0), 0o600)
        try:
            os.fchmod(lock_fd, 0o600)
        except (OSError, AttributeError):
            pass
    try:
        if lock_fd is not None:
            fcntl.flock(lock_fd, fcntl.LOCK_EX)
        lines = _read_text_nofollow(path).split("\n")  # refuse a symlinked accounts.csv
        changed = False
        for i, line in enumerate(lines):
            stripped = line.strip()
            if not stripped or stripped.startswith("#"):
                continue
            fields = line.split(",")
            if len(fields) >= 2 and fields[0].strip() == public_key:
                fields[1] = new_secret
                lines[i] = ",".join(fields)
                changed = True
                break
        if not changed:
            return False
        _write_private_atomic(path, "\n".join(lines))
        return True
    finally:
        if lock_fd is not None:
            try:
                fcntl.flock(lock_fd, fcntl.LOCK_UN)
            except OSError:
                pass
            try:
                os.close(lock_fd)
            except OSError:
                pass


def _handle_key_rotate(args, public_key: str, secret_key: str):
    """un key --rotate [--otp CODE]: rotate this key's secret (see CLI_SPEC.md)."""
    _check_requests()
    base = _validate_base_url(API_BASE, "API_BASE")
    path = "/keys/self/rotate-secret"
    body = "{}"
    unsandbox_dir = _get_unsandbox_dir()
    challenge_file = unsandbox_dir / (
        "rotate-" + hashlib.sha256(public_key.encode()).hexdigest()[:16] + ".challenge"
    )

    def post(otp=None, challenge=None):
        ts = int(time.time())
        headers = {
            "Authorization": f"Bearer {public_key}",
            "X-Timestamp": str(ts),
            "X-Signature": _sign_request(secret_key, ts, "POST", path, body),
            "Content-Type": "application/json",
        }
        if otp:
            headers["X-Sudo-OTP"] = otp
            headers["X-Sudo-Challenge"] = challenge or ""
        try:
            return requests.post(
                f"{base}{path}", headers=headers, data=body, timeout=120, allow_redirects=False
            )
        except requests.RequestException as e:
            print(f"Error: {e}", file=sys.stderr)
            sys.exit(1)

    def parse_json(resp):
        try:
            parsed = resp.json()
        except ValueError:
            return {}
        return parsed if isinstance(parsed, dict) else {}

    def fail(resp):
        data = parse_json(resp)
        if resp.status_code == 403 and data.get("error") == "email_required":
            print("Error: this key has no email; add one or use POST /keys/recover", file=sys.stderr)
            sys.exit(3)
        if resp.status_code == 401:
            print("Error: authentication failed", file=sys.stderr)
            sys.exit(3)
        if isinstance(_api_error_from_response(resp), (PaymentRequiredError, RateLimitedError)):
            print(_http_error_text(resp), file=sys.stderr)
            sys.exit(4)
        print(f"Error: {data.get('message') or data.get('error') or 'HTTP ' + str(resp.status_code)}", file=sys.stderr)
        sys.exit(4)

    if args.otp:
        # Never follow a symlink planted at our challenge path: refuse it
        # outright, and open with O_NOFOLLOW so a swap after the check fails.
        if challenge_file.is_symlink():
            print(f"Error: refusing to read {challenge_file}: it is a symlink", file=sys.stderr)
            sys.exit(2)
        try:
            fd = os.open(challenge_file, os.O_RDONLY | getattr(os, "O_NOFOLLOW", 0))
            with os.fdopen(fd, "r") as fh:
                challenge = fh.read().strip()
        except OSError:
            print("Error: no rotation in progress; run: un key --rotate", file=sys.stderr)
            sys.exit(2)
        resp = post(args.otp.strip(), challenge)
        if 200 <= resp.status_code < 300 or resp.status_code in (404, 410):
            challenge_file.unlink(missing_ok=True)
    else:
        resp = post()
        if resp.status_code == 428:
            challenge = str(parse_json(resp).get("challenge_id") or "")
            if sys.stdin and getattr(sys.stdin, "isatty", lambda: False)():
                print("One-time code emailed to the key owner.", file=sys.stderr)
                print("Code: ", end="", file=sys.stderr, flush=True)
                otp = sys.stdin.readline().strip()
                if not otp:
                    print("Error: cancelled", file=sys.stderr)
                    sys.exit(1)
                resp = post(otp, challenge)
            else:
                unsandbox_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
                try:
                    os.chmod(unsandbox_dir, 0o700)
                except OSError:
                    pass
                _write_private_atomic(challenge_file, challenge)
                print("One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE")
                return

    if resp.status_code != 200:
        fail(resp)
    new_secret = parse_json(resp).get("secret")
    if not new_secret:
        print("Error: API returned no secret", file=sys.stderr)
        sys.exit(4)

    updated_path = None
    try:
        csv_path = _credentials_csv_path(args)
        if csv_path and _rewrite_accounts_csv(csv_path, public_key, new_secret):
            updated_path = csv_path
    except Exception as exc:
        print(f"Warning: failed to update accounts.csv: {exc}", file=sys.stderr)

    if updated_path:
        print(f"Secret rotated. Updated {updated_path} (public key {public_key}).")
    else:
        print(f"New secret (shown once, store it now): {new_secret}")
        print("Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.")


def _handle_languages_command(args, public_key: str, secret_key: str):
    """Handle languages list command."""
    languages = get_languages(public_key, secret_key)

    if args.json:
        # Output as JSON array
        print(json.dumps(languages))
    else:
        # Output one language per line (pipe-friendly)
        for lang in languages:
            print(lang)


if __name__ == "__main__":
    cli_main()
