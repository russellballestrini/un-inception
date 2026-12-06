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

"""Offline tests: typed 402/403/429 errors, upgrade hints, bounded 429 retry in
wait_for_job, redirects never followed, 204 bodies, & un.c extension parity.

No network: un_async._http is replaced with a scripted fake.
"""

import json
import os
import sys

import pytest

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "src"))

import asyncio  # noqa: E402

import un_async as un  # noqa: E402

# Extension map from clients/c/src/un.c detect_language_from_extension()
UN_C_EXTENSIONS = {
    "4th": "forth",
    "awk": "awk",
    "bash": "bash",
    "cbl": "cobol",
    "c": "c",
    "cc": "cpp",
    "cjs": "javascript",
    "cl": "commonlisp",
    "clj": "clojure",
    "cob": "cobol",
    "cpp": "cpp",
    "cr": "crystal",
    "cs": "csharp",
    "cxx": "cpp",
    "dart": "dart",
    "d": "d",
    "erl": "erlang",
    "ex": "elixir",
    "exs": "elixir",
    "f03": "fortran",
    "f08": "fortran",
    "f90": "fortran",
    "f95": "fortran",
    "f": "fortran",
    "forth": "forth",
    "fs": "fsharp",
    "fsx": "fsharp",
    "fth": "forth",
    "go": "go",
    "groovy": "groovy",
    "hs": "haskell",
    "java": "java",
    "jl": "julia",
    "js": "javascript",
    "kt": "kotlin",
    "kts": "kotlin",
    "lisp": "commonlisp",
    "lsp": "lumbda",
    "lua": "lua",
    "mjs": "javascript",
    "ml": "ocaml",
    "m": "objc",
    "nim": "nim",
    "p6": "raku",
    "php": "php",
    "pl6": "raku",
    "pl": "perl",
    "pm": "perl",
    "p": "prolog",
    "pro": "prolog",
    "ps1": "powershell",
    "py": "python",
    "rakumod": "raku",
    "raku": "raku",
    "rb": "ruby",
    "r": "r",
    "rs": "rust",
    "scm": "scheme",
    "sh": "bash",
    "ss": "scheme",
    "tcl": "tcl",
    "ts": "typescript",
    "v": "v",
    "zig": "zig",
}


class FakeResponse:
    def __init__(self, status_code, body="", headers=None):
        self.status_code = status_code
        self.text = body if isinstance(body, str) else json.dumps(body)
        self.headers = headers or {}
        self.url = "https://api.unsandbox.com/x"

    def json(self):
        return json.loads(self.text)


@pytest.fixture
def fake_http(monkeypatch):
    """Script responses for un_async._http; record kwargs of each call."""
    state = {"queue": [], "calls": [], "sleeps": []}

    async def handler(method, url, **kwargs):
        state["calls"].append((url, kwargs))
        r = state["queue"].pop(0)
        return un._Response(r.status_code, r.text, r.url, r.headers)

    async def no_sleep(s):
        state["sleeps"].append(s)

    monkeypatch.setattr(un, "_http", handler)
    monkeypatch.setattr(un.asyncio, "sleep", no_sleep)
    return state


def run(coro):
    return asyncio.new_event_loop().run_until_complete(coro)


KEYS = ("unsb-pk-test-test-test-test", "unsb-sk-test0-test0-test0-test0")


class TestTypedErrors:
    def test_402_payment_required_fields(self):
        body = {"error": "out_of_credit", "message": "No credit left",
                "buy_credit_url": "https://unsandbox.com/buy", "balance": 0}
        err = un._api_error_from_parts(402, {}, json.dumps(body))
        assert isinstance(err, un.PaymentRequiredError)
        assert err.status_code == 402
        assert err.error == "out_of_credit"
        assert err.api_message == "No credit left"
        assert err.buy_credit_url == "https://unsandbox.com/buy"
        assert err.balance == 0
        assert err.body == json.dumps(body)

    def test_403_credit_required_is_payment_required(self):
        body = {"error": "credit_required", "fund": {"card_url": "https://unsandbox.com/card"}}
        err = un._api_error_from_parts(403, {}, json.dumps(body))
        assert isinstance(err, un.PaymentRequiredError)
        assert err.buy_credit_url == "https://unsandbox.com/card"

    def test_403_plain_is_not_payment_required(self):
        err = un._api_error_from_parts(403, {}, json.dumps({"error": "forbidden"}))
        assert type(err) is un.UnsandboxAPIError
        assert err.status_code == 403

    def test_topup_url_fallback(self):
        err = un._api_error_from_parts(402, {}, json.dumps({"topup_url": "https://t.example/u"}))
        assert err.buy_credit_url == "https://t.example/u"

    def test_429_retry_after_header_wins(self):
        err = un._api_error_from_parts(429, {"Retry-After": "7"}, json.dumps({"retry_after_s": 3}))
        assert isinstance(err, un.RateLimitedError)
        assert err.retry_after == 7

    def test_429_retry_after_s_from_json(self):
        err = un._api_error_from_parts(429, {}, json.dumps({"retry_after_s": 3}))
        assert err.retry_after == 3

    def test_non_json_body_kept(self):
        err = un._api_error_from_parts(500, {}, "upstream exploded")
        assert err.body == "upstream exploded"
        assert err.status_code == 500

    def test_format_http_error_has_buy_url(self):
        err = un._api_error_from_parts(
            402, {}, json.dumps({"message": "Out", "buy_credit_url": "https://unsandbox.com/buy"}))
        text = un.format_http_error(err)
        assert "https://unsandbox.com/buy" in text
        assert "auth failed" not in text

    def test_make_request_raises_typed_error_with_body(self, fake_http):
        fake_http["queue"].append(FakeResponse(402, {"error": "out_of_credit",
                                                     "buy_credit_url": "https://unsandbox.com/buy"}))
        with pytest.raises(un.PaymentRequiredError) as ei:
            run(un._make_request("GET", "/jobs", *KEYS))
        assert ei.value.buy_credit_url == "https://unsandbox.com/buy"
        assert "out_of_credit" in ei.value.body


class TestRedirectsAndEmptyBodies:
    def test_redirects_disabled_in_transport(self, monkeypatch):
        """_http must hand allow_redirects=False to aiohttp, whatever callers pass."""
        seen = {}

        class FakeResp:
            status = 200
            url = "https://api.unsandbox.com/jobs"
            headers = {}
            request_info = None
            history = ()

            async def text(self):
                return "{}"

            async def __aenter__(self):
                return self

            async def __aexit__(self, *a):
                return False

        class FakeSession:
            async def __aenter__(self):
                return self

            async def __aexit__(self, *a):
                return False

            def request(self, method, url, **kwargs):
                seen.update(kwargs)
                return FakeResp()

        monkeypatch.setattr(un.aiohttp, "ClientSession", FakeSession)
        run(un._http("GET", "https://api.unsandbox.com/jobs", allow_redirects=True))
        assert seen["allow_redirects"] is False

    def test_3xx_raises_instead_of_following(self, fake_http):
        fake_http["queue"].append(FakeResponse(302, "", {"Location": "https://evil.example/"}))
        with pytest.raises(un.UnsandboxAPIError) as ei:
            run(un._make_request("GET", "/jobs", *KEYS))
        assert ei.value.status_code == 302
        assert "evil.example" in str(ei.value)
        assert len(fake_http["calls"]) == 1

    def test_204_returns_empty_dict(self, fake_http):
        fake_http["queue"].append(FakeResponse(204, ""))
        assert run(un._make_request("DELETE", "/jobs/abc", *KEYS)) == {}


class TestWaitForJob429:
    def test_retries_429_then_completes(self, fake_http):
        fake_http["queue"].extend([
            FakeResponse(429, {"retry_after_s": 1}),
            FakeResponse(429, "", {"Retry-After": "2"}),
            FakeResponse(200, {"job_id": "j1", "status": "completed", "stdout": "ok"}),
        ])
        result = run(un.wait_for_job("j1", *KEYS))
        assert result["status"] == "completed"
        assert 1 in fake_http["sleeps"] and 2 in fake_http["sleeps"]

    def test_gives_up_after_bounded_retries_with_job_id(self, fake_http):
        fake_http["queue"].extend(
            FakeResponse(429, {"error": "rate_limited"}) for _ in range(un.WAIT_JOB_MAX_429_RETRIES + 1))
        with pytest.raises(un.RateLimitedError) as ei:
            run(un.wait_for_job("j2", *KEYS))
        assert ei.value.job_id == "j2"
        assert "j2" in str(ei.value)
        assert len(fake_http["calls"]) == un.WAIT_JOB_MAX_429_RETRIES + 1
        assert max(fake_http["sleeps"]) <= un.WAIT_JOB_429_BACKOFF_CAP

    def test_non_429_error_not_retried(self, fake_http):
        fake_http["queue"].append(FakeResponse(402, {"error": "out_of_credit"}))
        with pytest.raises(un.PaymentRequiredError):
            run(un.wait_for_job("j3", *KEYS))
        assert len(fake_http["calls"]) == 1


class TestLanguageParityWithC:
    @pytest.mark.parametrize("ext,lang", sorted(UN_C_EXTENSIONS.items()))
    def test_extension_matches_un_c(self, ext, lang):
        assert un.detect_language(f"file.{ext}") == lang

    def test_lsp_is_lumbda(self):
        assert un.detect_language("prog.lsp") == "lumbda"
