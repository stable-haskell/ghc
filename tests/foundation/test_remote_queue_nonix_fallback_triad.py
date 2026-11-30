#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 97 INV-QUAL-007 triad: non-Nix host fallback for remote-queue wrapper.

On ``aarch64-darwin-5.lan`` ``flake.nix`` and ``nix`` exist, but
``nix develop --offline .`` fails immediately with
``error: creating directory '/nix/store/tmp-*: Permission denied'`` (no
materialized devShell / daemon write access), so every job failed with
``rc=1`` before running the command. ``_wrap_remote_cmd`` now probes with
a bounded ``nix develop --offline . -c true`` before choosing
``_WRAP="nix develop --offline . -c bash -lc"``, falling back to
``_WRAP="bash -lc"`` when offline devShell entry fails.

Regression:
- A failing ``nix`` binary on ``PATH`` (permission-denied stub) falls back
  to ``bash -lc`` so the inner command still runs (``rc=0``); the wrapper
  text contains the ``-c true`` probe and no longer selects the Nix wrap on
  ``command -v nix`` alone.

Positive (+):
- A working ``nix`` binary (probe exits 0) selects the Nix devShell wrap:
  the inner command runs through ``nix develop --offline . -c bash -lc``
  and the stub log records the ``develop`` invocation.

Negative (-):
- A non-zero inner command exit code still propagates non-zero ``rc``
  (never masked to ``0``), including the ``REMOTE_QUEUE_DONE ... rc=<n>``
  trailer, when the fallback path is taken.
"""

from __future__ import annotations

import importlib.util
import os
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


remote_queue = _load("remote_queue")

FAILING_NIX = """#!/bin/sh
echo "error: creating directory '/nix/store/tmp-XYZ': Permission denied" >&2
exit 1
"""

# Probe (`-c true`) succeeds; real wraps exec the inner `bash -lc` command.
WORKING_NIX = """#!/bin/sh
printf '%s\\n' "$*" >> "$NIX_LOG"
case " $* " in
  *" -c true "*) exit 0 ;;
esac
while [ $# -gt 0 ]; do
  if [ "$1" = "-c" ]; then shift; break; fi
  shift
done
exec "$@"
"""

# `timeout <dur> <cmd...>` stub: drop the duration, exec the rest.
FAKE_TIMEOUT = """#!/bin/sh
shift
exec "$@"
"""


def _write_exe(path: Path, text: str) -> None:
    path.write_text(text, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)


class NonixFallbackTriadTest(unittest.TestCase):
    def _stage(self, nix_text: str):
        """Temp cwd with flake.nix + fake bin dir; returns (tmp, env)."""
        tmp = Path(tempfile.mkdtemp(prefix="rq-nonix-"))
        (tmp / "flake.nix").write_text("{}\n", encoding="utf-8")
        bindir = tmp / "fakebin"
        bindir.mkdir()
        _write_exe(bindir / "nix", nix_text)
        _write_exe(bindir / "timeout", FAKE_TIMEOUT)
        home = tmp / "home"
        home.mkdir()
        env = {
            "PATH": f"{bindir}:/usr/bin:/bin",
            "HOME": str(home),
        }
        return tmp, env

    def _snippet(self, inner: str, log: Path):
        job = {"id": "job-0009", "label": "t", "cmd": inner,
               "remote_log": str(log), "timeout_s": 60}
        wrapped = remote_queue._wrap_remote_cmd(job, "state")
        idx = wrapped.index("if [ -f flake.nix ]")
        return wrapped, wrapped[idx:]

    def _run(self, snippet: str, cwd: Path, env: dict) -> subprocess.CompletedProcess:
        return subprocess.run(
            ["bash", "-c", snippet], cwd=str(cwd), env=env,
            capture_output=True, text=True, timeout=120)

    def test_wrapper_probes_offline_devshell_before_choosing(self) -> None:
        """Regression (static): probe present, bare `command -v nix` gone."""
        wrapped, _ = self._snippet("echo hi", Path("/tmp/x.log"))
        self.assertIn("nix develop --offline . -c true", wrapped)
        self.assertIn('_WRAP="bash -lc"', wrapped)
        self.assertIn('_WRAP="nix develop --offline . -c bash -lc"', wrapped)
        self.assertNotIn(
            "command -v nix >/dev/null 2>&1; then "
            '_WRAP="nix develop --offline . -c bash -lc"',
            wrapped)

    def test_regression_failing_nix_falls_back_to_bash(self) -> None:
        """Regression: permission-denied `nix` still runs the job via bash."""
        tmp, env = self._stage(FAILING_NIX)
        try:
            log = tmp / "logs" / "job-0009.log"
            log.parent.mkdir(parents=True, exist_ok=True)
            _, snippet = self._snippet("echo fallback-ok", log)
            proc = self._run(snippet, tmp, env)
            self.assertEqual(proc.returncode, 0,
                             f"fallback must run the job: {proc.stderr[-500:]}")
            self.assertIn("fallback-ok", proc.stdout)
        finally:
            import shutil
            shutil.rmtree(tmp, ignore_errors=True)

    def test_positive_working_nix_uses_devshell_wrap(self) -> None:
        """Positive (+): healthy `nix` runs the job inside the devShell."""
        tmp, env = self._stage(WORKING_NIX)
        nix_log = tmp / "nix.log"
        nix_log.write_text("", encoding="utf-8")
        env = dict(env, NIX_LOG=str(nix_log))
        try:
            log = tmp / "logs" / "job-0009.log"
            log.parent.mkdir(parents=True, exist_ok=True)
            _, snippet = self._snippet("echo devshell-ok", log)
            proc = self._run(snippet, tmp, env)
            self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
            self.assertIn("devshell-ok", proc.stdout)
            invocations = nix_log.read_text(encoding="utf-8")
            self.assertIn("develop --offline . -c true", invocations)
            self.assertIn("develop --offline . -c bash -lc", invocations)
        finally:
            import shutil
            shutil.rmtree(tmp, ignore_errors=True)

    def test_negative_inner_failure_propagates_rc(self) -> None:
        """Negative (-): inner `exit 3` yields rc=3, never masked to 0."""
        tmp, env = self._stage(FAILING_NIX)
        try:
            log = tmp / "logs" / "job-0009.log"
            log.parent.mkdir(parents=True, exist_ok=True)
            _, snippet = self._snippet("exit 3", log)
            proc = self._run(snippet, tmp, env)
            self.assertNotEqual(proc.returncode, 0)
            self.assertEqual(proc.returncode, 3,
                             f"rc must propagate, got {proc.returncode}")
            trailer = log.read_text(encoding="utf-8")
            self.assertIn("REMOTE_QUEUE_DONE", trailer)
            self.assertIn("rc=3", trailer)
        finally:
            import shutil
            shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
