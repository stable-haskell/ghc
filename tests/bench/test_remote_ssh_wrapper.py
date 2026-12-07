# SPDX-License-Identifier: Apache-2.0
"""Unit tests for scripts/remote_ssh.py & scripts/remote_ssh.sh anti-hang wrapper."""
from __future__ import annotations

import os
import signal
import stat
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPTS_DIR = REPO_ROOT / "scripts"
if str(SCRIPTS_DIR) not in sys.path:
    sys.path.insert(0, str(SCRIPTS_DIR))

import remote_ssh  # noqa: E402


class RemoteSshWrapperTests(unittest.TestCase):
    def _make_mock_bin(self, tmp_dir: Path, name: str, body: str) -> Path:
        path = tmp_dir / name
        path.write_text("#!/usr/bin/env python3\n" + body, encoding="utf-8")
        path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        return path

    def test_refuses_raw_ipv4_host_and_rsync_target(self) -> None:
        self.assertEqual(
            remote_ssh.main(["10.0.0.34", "uptime"]),
            2,
        )
        self.assertEqual(
            remote_ssh.main(["angerman@10.0.0.34", "uptime"]),
            2,
        )
        self.assertEqual(
            remote_ssh.main(["--rsync", "/tmp/a", "angerman@192.168.1.5:/tmp/b"]),
            2,
        )

    def test_refuses_excessive_foreground_timeout_and_missing_cmd(self) -> None:
        self.assertEqual(
            remote_ssh.main(["--timeout", "3600", "aarch64-darwin-3.lan", "uptime"]),
            2,
        )
        self.assertEqual(
            remote_ssh.main(["aarch64-darwin-3.lan"]),
            2,
        )

    def test_injects_keepalive_and_connect_timeout_options(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            rec = tmp_path / "argv.txt"
            self._make_mock_bin(
                tmp_path,
                "ssh",
                f"import sys, pathlib\n"
                f"pathlib.Path({str(rec)!r}).write_text('\\n'.join(sys.argv[1:]))\n",
            )
            env = dict(os.environ, PATH=f"{tmp_path}:{os.environ.get('PATH', '')}")
            proc = subprocess.run(
                [
                    str(SCRIPTS_DIR / "remote_ssh.sh"),
                    "aarch64-darwin-3.lan",
                    "uptime",
                ],
                env=env,
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            recorded = rec.read_text(encoding="utf-8").splitlines()
            self.assertIn("-n", recorded)
            self.assertIn("BatchMode=yes", recorded)
            self.assertIn("ConnectTimeout=10", recorded)
            self.assertIn("ServerAliveInterval=15", recorded)
            self.assertIn("ServerAliveCountMax=3", recorded)
            self.assertEqual(recorded[-2:], ["aarch64-darwin-3.lan", "uptime"])

    def test_bg_mode_wraps_in_detached_nohup_and_prints_pid(self) -> None:
        script = remote_ssh.build_remote_bg_script(
            ["python3", "scripts/run_nofib.py"], "/tmp/nofib.log"
        )
        self.assertIn("nohup bash -lc", script)
        self.assertIn(">/tmp/nofib.log 2>&1 </dev/null &", script)
        self.assertIn("REMOTE_PID=$!", script)

    def test_kills_hung_ssh_process_group_on_timeout(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            self._make_mock_bin(
                tmp_path,
                "ssh",
                "import time\ntime.sleep(60)\n",
            )
            env = dict(os.environ, PATH=f"{tmp_path}:{os.environ.get('PATH', '')}")
            t0 = time.monotonic()
            proc = subprocess.run(
                [
                    sys.executable,
                    str(SCRIPTS_DIR / "remote_ssh.py"),
                    "--timeout",
                    "1.0",
                    "aarch64-darwin-4.lan",
                    "sleep 60",
                ],
                env=env,
                capture_output=True,
                text=True,
                check=False,
            )
            elapsed = time.monotonic() - t0
            self.assertEqual(proc.returncode, 124)
            self.assertLess(elapsed, 8.0)
            self.assertIn("timed out", proc.stderr)

    def test_rsync_mode_injects_keepalive_ssh_transport(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            rec = tmp_path / "rsync_argv.txt"
            self._make_mock_bin(
                tmp_path,
                "rsync",
                f"import sys, pathlib\n"
                f"pathlib.Path({str(rec)!r}).write_text('\\n'.join(sys.argv[1:]))\n",
            )
            env = dict(os.environ, PATH=f"{tmp_path}:{os.environ.get('PATH', '')}")
            proc = subprocess.run(
                [
                    sys.executable,
                    str(SCRIPTS_DIR / "remote_ssh.py"),
                    "--rsync",
                    "-az",
                    "/tmp/src/",
                    "angerman@aarch64-darwin-3.lan:/tmp/dst/",
                ],
                env=env,
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            recorded = rec.read_text(encoding="utf-8").splitlines()
            self.assertEqual(recorded[0], "-e")
            self.assertIn("ServerAliveInterval=15", recorded[1])
            self.assertIn("ConnectTimeout=10", recorded[1])

    def test_bg_mode_creates_nested_log_dir_and_executes_when_run(self) -> None:
        script = remote_ssh.build_remote_bg_script(
            ["echo", "hi"], "/tmp/nested/sub/nofib.log"
        )
        self.assertTrue(script.startswith("mkdir -p /tmp/nested/sub && "))
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "a" / "b" / "out.log"
            real = remote_ssh.build_remote_bg_script(["echo", "ok-bg"], str(log))
            subprocess.run(["sh", "-c", real], check=True)
            for _ in range(30):
                if log.is_file() and "ok-bg" in log.read_text(encoding="utf-8"):
                    break
                time.sleep(0.1)
            self.assertTrue(log.is_file())
            self.assertIn("ok-bg", log.read_text(encoding="utf-8"))

    def test_remote_queue_supervise_and_timeout_wrapper(self) -> None:
        import sys as _sys
        _sys.path.insert(0, str(SCRIPTS_DIR))
        import remote_queue  # noqa: E402

        ns = remote_queue.build_parser().parse_args(
            ["_supervise", "--id", "job-0001", "--host", "aarch64-darwin-3.lan",
             "--remote-log", "/tmp/jvm-ghc-events/builders/job-0001.log",
             "--state-file", "/tmp/test-state.json"]
        )
        self.assertEqual(ns.state_file, "/tmp/test-state.json")
        wrapped = remote_queue._wrap_remote_cmd(
            {"id": "job-0001", "cmd": "echo rq_ok",
             "remote_log": "/tmp/nested/sub/rq.log", "timeout_s": 10},
            "/tmp/test-state.json",
        )
        self.assertIn("mkdir -p /tmp/nested/sub", wrapped)
        self.assertIn("REMOTE_QUEUE_DONE", wrapped)

    def test_bg_o_append_prevents_fd1_clobber_of_remote_queue_done_regression(self) -> None:
        """Regression (job-1594): late fd-1 writes (e.g. NixOS xterm title)
        must never seek-overwrite a REMOTE_QUEUE_DONE trailer appended via >>."""
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "job-1594.log"
            # Reproduce exact job-1594 sequence: write body to fd 1, append
            # REMOTE_QUEUE_DONE via >>log, then write 5-byte OSC title to fd 1.
            inner = (
                f"printf 'fatal: refusing to fetch\\n'; "
                f"printf '\\nREMOTE_QUEUE_DONE id=job-1594 rc=128\\n' >> {log}; "
                f"printf '\\033]0;\\007'"
            )
            script = remote_ssh.build_remote_bg_script([inner], str(log))
            self.assertIn(f": >{log} && {{ nohup bash -lc", script)
            self.assertIn(f">>{log} 2>&1 </dev/null &", script)
            subprocess.run(["sh", "-c", script], check=True)
            content = ""
            for _ in range(40):
                if log.is_file():
                    content = log.read_text(encoding="utf-8", errors="replace")
                    if "REMOTE_QUEUE_DONE id=job-1594 rc=128" in content and "\x1b]0;\x07" in content:
                        break
                time.sleep(0.05)
            self.assertIn("REMOTE_QUEUE_DONE id=job-1594 rc=128", content)
            self.assertNotIn("\x1b]0;\x07E_QUEUE_DONE", content)

    def test_bg_truncates_stale_log_and_appends_stdout_stderr_positive(self) -> None:
        """Positive (+): fresh --bg launch truncates stale prior log and keeps
        both stdout and stderr plus the REMOTE_QUEUE_DONE trailer intact."""
        with tempfile.TemporaryDirectory() as tmp:
            log = Path(tmp) / "reuse.log"
            log.write_text("STALE_PREVIOUS_RUN_MARKER\n", encoding="utf-8")
            inner = (
                f"echo stdout-line; echo stderr-line >&2; "
                f"printf '\\nREMOTE_QUEUE_DONE id=job-9999 rc=0\\n' >> {log}"
            )
            script = remote_ssh.build_remote_bg_script([inner], str(log))
            subprocess.run(["sh", "-c", script], check=True)
            content = ""
            for _ in range(40):
                if log.is_file():
                    content = log.read_text(encoding="utf-8", errors="replace")
                    if "REMOTE_QUEUE_DONE id=job-9999 rc=0" in content:
                        break
                time.sleep(0.05)
            self.assertNotIn("STALE_PREVIOUS_RUN_MARKER", content)
            self.assertIn("stdout-line", content)
            self.assertIn("stderr-line", content)
            self.assertIn("REMOTE_QUEUE_DONE id=job-9999 rc=0", content)

    def test_bg_never_emits_non_append_nohup_redirection_negative(self) -> None:
        """Negative (-): build_remote_bg_script must never emit a non-append
        `>log` on the nohup command itself."""
        script = remote_ssh.build_remote_bg_script(["echo", "x"], "/tmp/neg.log")
        nohup_part = script.split("nohup bash -lc", 1)[1]
        self.assertIn(">>/tmp/neg.log 2>&1 </dev/null &", nohup_part)
        self.assertNotIn(" >/tmp/neg.log ", nohup_part)

    def test_bg_detaches_immediately_without_holding_caller_pipes_regression(self) -> None:
        """Regression (job-1625/job-1626): `&&` binds tighter than `&`, so
        without `{ nohup ... & echo REMOTE_PID=$!; }` grouping, bash
        backgrounds the entire `&&` list in a subshell that holds caller
        stdout/stderr pipes open until the remote job finishes."""
        with tempfile.TemporaryDirectory() as td:
            log_path = os.path.join(td, "sub", "detach.log")
            script = remote_ssh.build_remote_bg_script(["sleep 5"], log_path)
            t0 = time.monotonic()
            proc = subprocess.run(
                ["bash", "-c", script],
                capture_output=True,
                text=True,
                timeout=3.0,
                check=False,
            )
            elapsed = time.monotonic() - t0
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            self.assertIn("REMOTE_PID=", proc.stdout)
            self.assertLess(
                elapsed,
                2.5,
                msg=f"caller pipes stayed open for {elapsed:.2f}s (subshell leak)",
            )
            for line in proc.stdout.splitlines():
                if line.startswith("REMOTE_PID="):
                    try:
                        os.kill(int(line.split("=", 1)[1].strip()), signal.SIGTERM)
                    except (ValueError, ProcessLookupError, PermissionError):
                        pass

    def test_bg_foreground_setup_groups_nohup_and_prints_pid_positive(self) -> None:
        """Positive (+): foreground `mkdir` + `: >log` precedes `{ nohup ... & echo REMOTE_PID=$!; }`."""
        with tempfile.TemporaryDirectory() as td:
            log_path = os.path.join(td, "nested", "ok.log")
            script = remote_ssh.build_remote_bg_script(
                ["echo DETACHED_OK"], log_path
            )
            self.assertIn("&& { nohup bash -lc", script)
            self.assertIn("echo REMOTE_PID=$!; }", script)
            proc = subprocess.run(
                ["bash", "-c", script],
                capture_output=True,
                text=True,
                timeout=3.0,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            self.assertIn("REMOTE_PID=", proc.stdout)
            deadline = time.monotonic() + 3.0
            content = ""
            while time.monotonic() < deadline:
                if os.path.exists(log_path):
                    with open(log_path, "r", encoding="utf-8", errors="replace") as fh:
                        content = fh.read()
                    if "DETACHED_OK" in content:
                        break
                time.sleep(0.05)
            self.assertIn("DETACHED_OK", content)

    def test_bg_fails_closed_when_log_truncation_fails_negative(self) -> None:
        """Negative (-): if `: >log` fails (e.g., log path is a directory),
        `&&` short-circuits with non-zero rc without spawning the payload."""
        with tempfile.TemporaryDirectory() as td:
            marker = os.path.join(td, "should_not_exist")
            script = remote_ssh.build_remote_bg_script(
                [f"touch {marker}"], td
            )
            proc = subprocess.run(
                ["bash", "-c", script],
                capture_output=True,
                text=True,
                timeout=3.0,
                check=False,
            )
            self.assertNotEqual(proc.returncode, 0)
            self.assertNotIn("REMOTE_PID=", proc.stdout)
            self.assertFalse(os.path.exists(marker))


if __name__ == "__main__":
    unittest.main()
