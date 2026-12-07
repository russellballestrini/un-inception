"""Regression tests for un.py transport, filesystem, and CLI hardening."""

import io
import os
import stat
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import Mock, patch

import pytest
import un


class TestBaseUrlValidationAndRedirects:
    """Validate base URLs and ensure signed calls disable redirects."""

    @pytest.mark.parametrize(
        "url,expected",
        [
            ("https://api.unsandbox.com", "https://api.unsandbox.com"),
            ("https://api.unsandbox.com/", "https://api.unsandbox.com"),
            ("http://localhost:8080", "http://localhost:8080"),
            ("http://127.0.0.1:9000/v1/", "http://127.0.0.1:9000/v1"),
        ],
    )
    def test_validate_base_url_accepts_valid(self, url, expected):
        assert un._validate_base_url(url, "API_BASE") == expected

    @pytest.mark.parametrize(
        "bad_url",
        [
            "",
            "   ",
            "file:///etc/passwd",
            "ftp://example.com",
            "javascript:alert(1)",
            "https://",
            "http:///only-path",
            "https://user:pass@api.unsandbox.com",
            "https://api.unsandbox.com?x=1",
            "https://api.unsandbox.com#frag",
            "https://api.unsandbox.com\r\nX-Test: 1",
            None,
        ],
    )
    def test_validate_base_url_rejects_invalid(self, bad_url):
        with pytest.raises(ValueError):
            un._validate_base_url(bad_url, "API_BASE")

    def test_make_request_rejects_invalid_api_base(self, monkeypatch):
        monkeypatch.setattr(un, "API_BASE", "file:///etc/passwd")
        with pytest.raises(ValueError, match="API_BASE"):
            un._make_request("GET", "/test", "pk", "sk")

    @pytest.mark.parametrize("method", ["GET", "POST", "PUT", "PATCH", "DELETE"])
    def test_make_request_disables_redirects(self, monkeypatch, method):
        # Integer status_code like a real requests.Response: _check_response compares it.
        resp = Mock(status_code=200, text='{"ok": true}')
        resp.json.return_value = {"ok": True}
        transport = Mock(return_value=resp)
        monkeypatch.setattr(un.requests, method.lower(), transport)
        un._make_request(method, "/test", "pk", "sk", {"a": 1})
        assert transport.call_args.kwargs["allow_redirects"] is False

    def test_make_request_with_sudo_disables_redirects_both_attempts(self, monkeypatch):
        r428 = Mock(status_code=428)
        r428.json.return_value = {"challenge_id": "ch-1"}
        r200 = Mock(status_code=200)
        r200.json.return_value = {"deleted": True}
        delete_mock = Mock(side_effect=[r428, r200])
        monkeypatch.setattr(un.requests, "delete", delete_mock)

        fake_tty = Mock()
        fake_tty.isatty.return_value = True
        monkeypatch.setattr(un.sys, "stdin", fake_tty)
        monkeypatch.setattr("builtins.input", lambda _prompt: "123456")

        result = un._make_request_with_sudo("DELETE", "/services/s1", "pk", "sk")
        assert result == {"deleted": True}
        assert delete_mock.call_count == 2
        for call in delete_mock.call_args_list:
            assert call.kwargs["allow_redirects"] is False

    def test_validate_keys_and_portal_logs_disable_redirects(self, monkeypatch):
        post_resp = Mock(status_code=200, text='{"valid": true}')
        post_resp.json.return_value = {"valid": True}
        post_mock = Mock(return_value=post_resp)
        monkeypatch.setattr(un.requests, "post", post_mock)
        assert un.validate_keys("pk", "sk") == {"valid": True}
        assert post_mock.call_args.kwargs["allow_redirects"] is False

        get_mock = Mock(return_value=Mock())
        monkeypatch.setattr(un.requests, "get", get_mock)
        un._portal_logs_get("/logs/all", "?lines=10", "pk", "sk", stream=False)
        assert get_mock.call_args.kwargs["allow_redirects"] is False
        un._portal_logs_get("/logs/all/stream", "", "pk", "sk", stream=True)
        assert get_mock.call_args.kwargs["allow_redirects"] is False

    def test_handle_key_command_and_rotate_disable_redirects(self, monkeypatch):
        resp_key = Mock(status_code=200)
        resp_key.json.return_value = {"valid": True, "status": "active"}
        post_mock = Mock(return_value=resp_key)
        monkeypatch.setattr(un.requests, "post", post_mock)
        un._handle_key_command("pk", "sk")
        assert post_mock.call_args.kwargs["allow_redirects"] is False

        resp_rot = Mock(status_code=200)
        resp_rot.json.return_value = {"secret": "new-sec"}
        post_mock.reset_mock()
        post_mock.return_value = resp_rot
        args = SimpleNamespace(otp=None, public_key="pk", secret_key="sk", account=None)
        un._handle_key_rotate(args, "pk", "sk")
        assert post_mock.call_args.kwargs["allow_redirects"] is False


class TestAtomicWritesAndPermissions:
    """Verify durable atomic writes, file locking, and 0700/0600 permissions."""

    def test_write_private_atomic_fsyncs_and_sets_0600(self, tmp_path):
        target = tmp_path / "secret.txt"
        fsync_calls = []
        real_fsync = os.fsync

        def tracking_fsync(fd):
            fsync_calls.append(fd)
            return real_fsync(fd)

        with patch("un.os.fsync", side_effect=tracking_fsync):
            un._write_private_atomic(target, "top-secret\n")

        assert target.read_text() == "top-secret\n"
        assert stat.S_IMODE(target.stat().st_mode) == 0o600
        assert len(fsync_calls) >= 1

    def test_rewrite_accounts_csv_locks_and_preserves_other_rows(self, tmp_path):
        csv_path = tmp_path / "accounts.csv"
        csv_path.write_text("# header comment\npk1,old1,extra\npk2,sec2\n")

        flock_ops = []
        if un.fcntl is not None:
            real_flock = un.fcntl.flock

            def tracking_flock(fd, op):
                flock_ops.append(op)
                return real_flock(fd, op)

            with patch.object(un.fcntl, "flock", side_effect=tracking_flock):
                changed = un._rewrite_accounts_csv(csv_path, "pk1", "new1")
            assert un.fcntl.LOCK_EX in flock_ops
            assert un.fcntl.LOCK_UN in flock_ops
        else:
            changed = un._rewrite_accounts_csv(csv_path, "pk1", "new1")

        assert changed is True
        assert csv_path.read_text() == "# header comment\npk1,new1,extra\npk2,sec2\n"
        assert stat.S_IMODE(csv_path.stat().st_mode) == 0o600

    def test_get_unsandbox_dir_enforces_0700_on_existing_dir(self, tmp_path, monkeypatch):
        existing = tmp_path / ".unsandbox"
        existing.mkdir(mode=0o755)
        os.chmod(existing, 0o755)
        monkeypatch.setattr(un.Path, "home", staticmethod(lambda: tmp_path))
        result = un._get_unsandbox_dir()
        assert result == existing
        assert stat.S_IMODE(existing.stat().st_mode) == 0o700

    def test_languages_cache_and_log_cursor_use_atomic_private_writes(self, tmp_path, monkeypatch):
        cache_path = tmp_path / "languages.json"
        monkeypatch.setattr(un, "_get_languages_cache_path", lambda: cache_path)
        with patch("un._write_private_atomic", wraps=un._write_private_atomic) as spy:
            un._save_languages_cache(["python", "go"])
            assert spy.call_count == 1
        assert stat.S_IMODE(cache_path.stat().st_mode) == 0o600

        cursor_path = tmp_path / ".unsandbox" / "paas_log_cursor"
        monkeypatch.setattr(un, "_log_cursor_path", lambda: cursor_path)
        with patch("un._write_private_atomic", wraps=un._write_private_atomic) as spy:
            un._write_log_cursor()
            assert spy.call_count == 1
        assert stat.S_IMODE(cursor_path.stat().st_mode) == 0o600
        assert stat.S_IMODE(cursor_path.parent.stat().st_mode) == 0o700


class TestAccountEnvAndUrlEncoding:
    """Verify UNSANDBOX_ACCOUNT parsing and buy-credit URL encoding."""

    @pytest.mark.parametrize("bad_val", ["", "   ", "abc", "-1", "1.5"])
    def test_invalid_unsandbox_account_raises_credentials_error(self, monkeypatch, tmp_path, bad_val):
        monkeypatch.delenv("UNSANDBOX_PUBLIC_KEY", raising=False)
        monkeypatch.delenv("UNSANDBOX_SECRET_KEY", raising=False)
        monkeypatch.setenv("UNSANDBOX_ACCOUNT", bad_val)
        monkeypatch.setattr(un, "_get_unsandbox_dir", lambda: tmp_path)
        monkeypatch.chdir(tmp_path)
        with pytest.raises(un.CredentialsError, match="UNSANDBOX_ACCOUNT"):
            un._resolve_credentials()

    def test_buy_credit_url_encodes_public_key(self, monkeypatch, capsys):
        launched = []
        monkeypatch.setattr("subprocess.Popen", lambda argv, **kw: launched.append((argv, kw)))
        un._handle_key_buy_credit("pk+with&special=chars#1", "sk")
        expected = f"{un.PORTAL_BASE}/buy-credit?key=pk%2Bwith%26special%3Dchars%231"
        assert len(launched) == 1
        argv, kw = launched[0]
        # argv-only launch: URL is one argv element, never a shell
        assert argv[-1] == expected
        assert argv[0] in ("xdg-open", "open", "rundll32")
        assert kw.get("shell") is False
        assert expected in capsys.readouterr().out

    @pytest.mark.parametrize("url,ok", [
        ("https://unsandbox.com/buy-credit?key=unsb-pk-x", True),
        ("http://localhost:8080/buy-credit", True),
        ("javascript:alert(1)", False),
        ("file:///etc/passwd", False),
        ("https://", False),
        ("https://x.com/a b", False),
        ("https://x.com/a\nb", False),
        ("https://x.com/\x7f", False),
        ("", False),
    ])
    def test_is_safe_browser_url(self, url, ok):
        assert un._is_safe_browser_url(url) is ok

    def test_buy_credit_refuses_unsafe_url(self, monkeypatch):
        launched = []
        monkeypatch.setattr("subprocess.Popen", lambda argv, **kw: launched.append(argv))
        monkeypatch.setattr(un, "buy_credit_url", lambda *a, **k: "file:///etc/passwd")
        with pytest.raises(SystemExit) as exc:
            un._handle_key_buy_credit("pk", "sk")
        assert exc.value.code == 2
        assert launched == []

    def test_expired_key_command_encodes_public_key_in_url(self, monkeypatch, capsys):
        resp = Mock(status_code=401)
        resp.json.return_value = {"error": "expired"}
        monkeypatch.setattr(un.requests, "post", Mock(return_value=resp))
        with pytest.raises(SystemExit) as exc:
            un._handle_key_command("pk&evil=1", "sk")
        assert exc.value.code == 3
        out = capsys.readouterr().out
        assert f"{un.PORTAL_BASE}/buy-credit?key=pk%26evil%3D1" in out


class TestWaitForJobTiming:
    """Verify monotonic clock usage and remaining-timeout sleep capping."""

    def test_wait_for_job_caps_sleep_to_remaining_timeout(self, monkeypatch):
        now = [100.0]

        def fake_monotonic():
            return now[0]

        slept = []

        def fake_sleep(duration):
            slept.append(duration)
            now[0] += duration

        monkeypatch.setattr(un.time, "monotonic", fake_monotonic)
        monkeypatch.setattr(un.time, "sleep", fake_sleep)
        monkeypatch.setattr(un, "get_job", Mock(return_value={"status": "running"}))

        with pytest.raises(TimeoutError):
            un.wait_for_job("job-1", "pk", "sk", timeout=0.1)

        assert len(slept) == 1
        assert slept[0] == pytest.approx(0.1)


class TestDependencyAndErrorHandling:
    """Verify _check_requests(), sudo TTY/JSON checks, rotation retry, and paas errors."""

    def test_missing_requests_raises_dependency_error(self, monkeypatch):
        monkeypatch.setattr(un, "REQUESTS_AVAILABLE", False)
        with pytest.raises(un.DependencyError):
            un._make_request_with_sudo("DELETE", "/services/s1", "pk", "sk")
        with pytest.raises(un.DependencyError):
            un.health_check()
        with pytest.raises(un.DependencyError):
            un._handle_key_command("pk", "sk")
        with pytest.raises(un.DependencyError):
            un._handle_key_rotate(SimpleNamespace(otp=None), "pk", "sk")
        with pytest.raises(un.DependencyError):
            un.validate_keys("pk", "sk")

    def test_sudo_non_tty_and_non_dict_json_raises_runtime_error(self, monkeypatch):
        r428 = Mock(status_code=428)
        r428.json.return_value = ["unexpected-list"]
        monkeypatch.setattr(un.requests, "delete", Mock(return_value=r428))
        monkeypatch.setattr(un.sys, "stdin", io.StringIO(""))

        with pytest.raises(RuntimeError, match="TTY"):
            un._make_request_with_sudo("DELETE", "/services/s1", "pk", "sk")

    @pytest.mark.parametrize("status_code,should_unlink", [(400, False), (401, False), (403, False), (404, True), (410, True)])
    def test_key_rotate_otp_challenge_file_cleanup(self, tmp_path, monkeypatch, status_code, should_unlink):
        monkeypatch.setattr(un, "_get_unsandbox_dir", lambda: tmp_path)
        pk = "pk_test_rotate"
        import hashlib
        challenge_file = tmp_path / ("rotate-" + hashlib.sha256(pk.encode()).hexdigest()[:16] + ".challenge")
        challenge_file.write_text("challenge-abc")

        resp = Mock(status_code=status_code)
        resp.json.side_effect = ValueError("not json")
        monkeypatch.setattr(un.requests, "post", Mock(return_value=resp))

        args = SimpleNamespace(otp="000000", public_key=pk, secret_key="sk", account=None)
        with pytest.raises(SystemExit):
            un._handle_key_rotate(args, pk, "sk")

        assert challenge_file.exists() is (not should_unlink)

    def test_paas_command_catches_invalid_source_value_error(self, monkeypatch, capsys):
        monkeypatch.setattr(un, "_resolve_credentials", lambda *_a: ("pk", "sk"))
        rc = un._paas_command(["logs", "--source", "bad/source"])
        assert rc == 1
        assert "Invalid log source" in capsys.readouterr().err

        rc_follow = un._paas_command(["logs", "--follow", "--source", "pool/../etc"])
        assert rc_follow == 1
        assert "Invalid" in capsys.readouterr().err


class TestPrivateReadsRefuseSymlinks(unittest.TestCase):
    """Private ~/.unsandbox reads must not follow symlinks or block on FIFOs."""

    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.tmp = Path(self._tmp.name)
        self.secret = self.tmp / "secret.txt"
        self.secret.write_text("unsb-pk-aaaa,unsb-sk-SECRET\n")

    def tearDown(self):
        self._tmp.cleanup()

    def _symlink(self, name, target=None):
        link = self.tmp / name
        os.symlink(target or self.secret, link)
        return link

    def test_read_text_nofollow_reads_regular_file(self):
        self.assertEqual(un._read_text_nofollow(self.secret), "unsb-pk-aaaa,unsb-sk-SECRET\n")

    def test_read_text_nofollow_refuses_symlink(self):
        with self.assertRaises(OSError):
            un._read_text_nofollow(self._symlink("link.txt"))

    @unittest.skipUnless(hasattr(os, "mkfifo"), "needs mkfifo")
    def test_read_text_nofollow_refuses_fifo_without_hanging(self):
        fifo = self.tmp / "fifo"
        os.mkfifo(fifo)
        with self.assertRaises(OSError):
            un._read_text_nofollow(fifo)

    def test_load_credentials_from_csv_refuses_symlink(self):
        self.assertEqual(
            un._load_credentials_from_csv(self.secret, 0), ("unsb-pk-aaaa", "unsb-sk-SECRET")
        )
        self.assertIsNone(un._load_credentials_from_csv(self._symlink("accounts.csv"), 0))

    def test_load_languages_cache_refuses_symlink_and_uses_fd_mtime(self):
        cache = self.tmp / "real_languages.json"
        cache.write_text('{"languages": ["python", "c"]}')
        with patch.object(un, "_get_languages_cache_path", return_value=cache):
            self.assertEqual(un._load_languages_cache(), ["python", "c"])
            old = time.time() - un.LANGUAGES_CACHE_TTL - 60
            os.utime(cache, (old, old))
            self.assertIsNone(un._load_languages_cache())
        os.utime(cache, None)
        link = self._symlink("languages.json", cache)
        with patch.object(un, "_get_languages_cache_path", return_value=link):
            self.assertIsNone(un._load_languages_cache())

    def test_read_log_cursor_refuses_symlink(self):
        (self.tmp / ".unsandbox").mkdir()
        cursor = self.tmp / ".unsandbox" / "paas_log_cursor"
        cursor.write_text(f"{int(time.time()) - 100}\n")
        with patch.dict(os.environ, {"HOME": str(self.tmp)}):
            self.assertIsNotNone(un._read_log_cursor())
            target = self.tmp / "ts"
            target.write_text(f"{int(time.time()) - 100}\n")
            cursor.unlink()
            os.symlink(target, cursor)
            self.assertIsNone(un._read_log_cursor())

    def test_cursor_file_override_is_private_and_refuses_symlink(self):
        custom = self.tmp / "my_cursor"
        with patch.dict(os.environ, {"HOME": str(self.tmp)}):
            un._write_log_cursor(str(custom))
            self.assertFalse((self.tmp / ".unsandbox" / "paas_log_cursor").exists())
        self.assertEqual(stat.S_IMODE(custom.stat().st_mode), 0o600)
        self.assertRegex(custom.read_text(), r"^\d+\n$")
        self.assertIsNotNone(un._read_log_cursor(str(custom)))
        link = self._symlink("cursor_link", custom)
        self.assertIsNone(un._read_log_cursor(str(link)))
        un._write_log_cursor(str(link))  # refused (OSError swallowed), never followed
        self.assertTrue(link.is_symlink())

    def test_paas_logs_parses_cursor_file(self):
        custom = self.tmp / "parsed_cursor"
        seen = {}
        with patch.object(un, "_resolve_credentials", return_value=("pk", "sk")), \
             patch.object(un, "_read_log_cursor", side_effect=lambda cf=None: seen.setdefault("read", cf)), \
             patch.object(un, "_check_requests", side_effect=SystemExit(7)):
            with self.assertRaises(SystemExit):
                un._paas_command(["logs", "--cursor-file", str(custom)])
        self.assertEqual(seen["read"], str(custom))

    def test_rewrite_accounts_csv_refuses_symlink(self):
        link = self._symlink("accounts.csv")
        with self.assertRaises(OSError):
            un._rewrite_accounts_csv(link, "unsb-pk-aaaa", "unsb-sk-NEW")
        self.assertEqual(self.secret.read_text(), "unsb-pk-aaaa,unsb-sk-SECRET\n")
        self.assertTrue(os.path.islink(link))


class TestEmptyApiUrlEnv(unittest.TestCase):
    """UNSANDBOX_API_URL="" must fall back to the default, like PORTAL_BASE."""

    def test_empty_api_url_uses_default(self):
        src_dir = os.path.dirname(os.path.abspath(un.__file__))
        env = dict(os.environ, UNSANDBOX_API_URL="", PYTHONPATH=src_dir)
        out = subprocess.run(
            [sys.executable, "-c", "import un; print(un.API_BASE)"],
            env=env, capture_output=True, text=True, timeout=30,
        )
        self.assertEqual(out.returncode, 0, out.stderr)
        self.assertEqual(out.stdout.strip(), "https://api.unsandbox.com")
