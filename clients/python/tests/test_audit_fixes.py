"""Audit regression tests for Python sync (un.py) and async (un_async.py) SDKs.

Covers verified defects:
- #61: Resource ID path segment validation & _logs_path allowlisting
- #63: Async SSE log streaming without awaiting asynccontextmanager / async_generator
- #64: _Response.raise_for_status() produces formattable aiohttp.ClientResponseError
- #66: Exclusive 0600 random temp/challenge writes & secret preservation on rotate failure
- #70: delete_service_env(service_id, keys=[...]) fails closed instead of wiping vault
"""

import argparse
import asyncio
import contextlib
import importlib.util
import os
import stat
from pathlib import Path
from unittest import mock

import pytest

REPO_ROOT = Path(__file__).resolve().parents[3]
SYNC_PATH = REPO_ROOT / "clients" / "python" / "sync" / "src" / "un.py"
ASYNC_PATH = REPO_ROOT / "clients" / "python" / "async" / "src" / "un_async.py"


def _load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec and spec.loader
    spec.loader.exec_module(module)
    return module


un_sync = _load_module("un_sync_audit", SYNC_PATH)
un_async = _load_module("un_async_audit", ASYNC_PATH)


INVALID_IDS = [
    "",
    ".",
    "..",
    "svc-id/env/export?x=",
    "svc-id/env?x=",
    "svc-id/logs?file=/root/secret&x=",
    "svc\\evil",
    "svc?query=1",
    "svc#frag",
    "svc with space",
    "svc\nnewline",
    "svc\x00nul",
    "svc\x7fdel",
]


@pytest.mark.parametrize("mod", [un_sync, un_async])
@pytest.mark.parametrize("bad_id", INVALID_IDS)
def test_validate_path_segment_rejects_malicious_ids(mod, bad_id):
    with pytest.raises(ValueError):
        mod._validate_path_segment(bad_id, "service_id")


@pytest.mark.parametrize("mod", [un_sync, un_async])
def test_validate_path_segment_encodes_valid_ids(mod):
    assert mod._validate_path_segment("svc-123_abc.def", "service_id") == "svc-123_abc.def"
    assert mod._validate_path_segment("svc+1", "service_id") == "svc%2B1"


@pytest.mark.parametrize("mod", [un_sync, un_async])
def test_logs_path_allowlist(mod):
    assert mod._logs_path("") == "/logs/all"
    assert mod._logs_path(None) == "/logs/all"
    assert mod._logs_path("all") == "/logs/all"
    assert mod._logs_path("api") == "/logs/api"
    assert mod._logs_path("portal", stream=True) == "/logs/portal/stream"
    assert mod._logs_path("pool/cammy") == "/logs/pool/cammy"
    assert mod._logs_path("pool/node-1", stream=True) == "/logs/pool/node-1/stream"

    for bad_source in [
        "pool/",
        "pool/..",
        "pool/cammy/../../admin",
        "pool/cammy?x=1",
        "api?x=1",
        "../services/svc-1/env/export?x=",
        "/api",
        "admin",
    ]:
        with pytest.raises(ValueError):
            mod._logs_path(bad_source)


def test_sync_resource_functions_reject_path_injection_before_request():
    with mock.patch.object(un_sync, "_make_request") as m_req, mock.patch.object(
        un_sync, "_make_request_with_sudo"
    ) as m_sudo:
        with pytest.raises(ValueError):
            un_sync.freeze_service("svc-id/env/export?x=", "pk", "sk")
        with pytest.raises(ValueError):
            un_sync.delete_service("svc-id/env?x=", "pk", "sk")
        with pytest.raises(ValueError):
            un_sync.get_service_logs("svc-id/logs?file=/root/x&y=", False, "pk", "sk")
        with pytest.raises(ValueError):
            un_sync.get_job("../jobs", "pk", "sk")
        with pytest.raises(ValueError):
            un_sync.list_images("owned?x=1", "pk", "sk")
        m_req.assert_not_called()
        m_sudo.assert_not_called()


def test_async_resource_functions_reject_path_injection_before_request():
    async def run():
        with mock.patch.object(un_async, "_make_request", new_callable=mock.AsyncMock) as m_req, mock.patch.object(
            un_async, "_make_request_with_sudo", new_callable=mock.AsyncMock
        ) as m_sudo:
            with pytest.raises(ValueError):
                await un_async.freeze_service("svc-id/env/export?x=", "pk", "sk")
            with pytest.raises(ValueError):
                await un_async.delete_service("svc-id/env?x=", "pk", "sk")
            with pytest.raises(ValueError):
                await un_async.get_service_logs("svc-id/logs?file=/root/x&y=", False, "pk", "sk")
            with pytest.raises(ValueError):
                await un_async.get_job("../jobs", "pk", "sk")
            with pytest.raises(ValueError):
                await un_async.list_images("owned?x=1", "pk", "sk")
            m_req.assert_not_called()
            m_sudo.assert_not_called()

    asyncio.run(run())


def test_async_logs_stream_no_typeerror_on_cm_and_generator():
    class FakeContent:
        def __init__(self, lines):
            self._lines = lines

        def __aiter__(self):
            async def gen():
                for line in self._lines:
                    yield line

            return gen()

    class FakeStreamResponse:
        status = 200

        def __init__(self):
            self.content = FakeContent(
                [
                    b'data: {"source":"api","line":"hello"}\n',
                    b"data: :keepalive\n",
                    b'data: {"source":"portal","line":"world"}\n',
                ]
            )

        def raise_for_status(self):
            return None

    @contextlib.asynccontextmanager
    async def fake_portal_stream(path, query, pk, sk):
        assert path == "/logs/api/stream"
        yield FakeStreamResponse()

    received = []

    async def run():
        with mock.patch.object(un_async, "_portal_logs_stream", side_effect=fake_portal_stream):
            await un_async.logs_stream(
                source="api",
                callback=lambda src, line: received.append((src, line)),
                public_key="pk",
                secret_key="sk",
            )

    asyncio.run(run())
    assert received == [("api", "hello"), ("portal", "world")]


def test_async_response_raise_for_status_formats_cleanly():
    pytest.importorskip("aiohttp")
    import aiohttp

    resp = un_async._Response(
        404,
        '{"error": "Job not found"}',
        url="https://api.unsandbox.com/jobs/job-123",
        headers={"Content-Type": "application/json"},
    )
    with pytest.raises(aiohttp.ClientResponseError) as exc_info:
        resp.raise_for_status()

    formatted = str(exc_info.value)
    assert "404" in formatted
    assert "https://api.unsandbox.com/jobs/job-123" in formatted
    assert exc_info.value.response is resp


def test_delete_service_env_rejects_keys_sync_and_async():
    with mock.patch.object(un_sync, "_make_request") as m_sync:
        with pytest.raises(NotImplementedError):
            un_sync.delete_service_env("svc-123", keys=["TEMP_KEY"], public_key="pk", secret_key="sk")
        with pytest.raises(NotImplementedError):
            un_sync.delete_service_env("svc-123", keys=[], public_key="pk", secret_key="sk")
        m_sync.assert_not_called()

        m_sync.return_value = {"success": True}
        res = un_sync.delete_service_env("svc-123", keys=None, public_key="pk", secret_key="sk")
        assert res == {"success": True}
        m_sync.assert_called_once_with("DELETE", "/services/svc-123/env", "pk", "sk")

    async def run_async():
        with mock.patch.object(un_async, "_make_request", new_callable=mock.AsyncMock) as m_async:
            with pytest.raises(NotImplementedError):
                await un_async.delete_service_env("svc-123", keys=["TEMP_KEY"], public_key="pk", secret_key="sk")
            with pytest.raises(NotImplementedError):
                await un_async.delete_service_env("svc-123", keys=[], public_key="pk", secret_key="sk")
            m_async.assert_not_called()

            m_async.return_value = {"success": True}
            res = await un_async.delete_service_env("svc-123", keys=None, public_key="pk", secret_key="sk")
            assert res == {"success": True}
            m_async.assert_called_once_with("DELETE", "/services/svc-123/env", "pk", "sk")

    asyncio.run(run_async())


@pytest.mark.parametrize("mod", [un_sync, un_async])
def test_rewrite_accounts_csv_uses_exclusive_random_temp_and_0600(mod, tmp_path):
    csv_file = tmp_path / "accounts.csv"
    csv_file.write_text("# comment\nunsb-pk-1,unsb-sk-old,label\nunsb-pk-2,unsb-sk-other\n")

    # Pre-create the old predictable PID-based temp path to ensure it is never touched
    decoy = tmp_path / f".accounts.csv.{os.getpid()}.tmp"
    decoy.write_text("decoy-untouched")
    os.chmod(decoy, 0o644)

    assert mod._rewrite_accounts_csv(csv_file, "unsb-pk-1", "unsb-sk-new") is True
    assert csv_file.read_text() == "# comment\nunsb-pk-1,unsb-sk-new,label\nunsb-pk-2,unsb-sk-other\n"
    assert stat.S_IMODE(csv_file.stat().st_mode) == 0o600
    assert decoy.read_text() == "decoy-untouched"


def test_sync_handle_key_rotate_prints_secret_if_csv_rewrite_fails(tmp_path, capsys):
    class FakeResp:
        status_code = 200

        def json(self):
            return {"secret": "unsb-sk-brand-new-secret"}

    args = argparse.Namespace(otp=None, public_key=None, secret_key=None, account=None)
    with mock.patch.object(un_sync, "_get_unsandbox_dir", return_value=tmp_path), mock.patch.object(
        un_sync, "requests"
    ) as m_req, mock.patch.object(
        un_sync, "_credentials_csv_path", return_value=tmp_path / "accounts.csv"
    ), mock.patch.object(
        un_sync, "_rewrite_accounts_csv", side_effect=PermissionError("read-only fs")
    ):
        m_req.post.return_value = FakeResp()
        un_sync._handle_key_rotate(args, "unsb-pk-test", "unsb-sk-old")

    captured = capsys.readouterr()
    assert "unsb-sk-brand-new-secret" in captured.out
    assert "Warning: failed to update accounts.csv" in captured.err
