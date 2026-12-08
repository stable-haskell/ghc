#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave 220 INV-QUAL-007 triad: macOS path_helper Nix PATH inversion (d4).

Live failures:

* ``d4`` (``job-1638``, ``rc=2``): ``remote_queue._wrap_remote_cmd`` ran the
  inner command via ``nix develop --offline . -c bash -lc``. On macOS
  ``bash -lc`` is a login shell, so ``/etc/profile`` runs
  ``/usr/libexec/path_helper -s``, which reorders ``PATH`` with
  ``/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin`` in *front of* the
  devShell's ``/nix/store/*coreutils*/bin`` entries. ``make
  prepare-boot-archive`` then failed closed with ``sha256sum is not the
  pinned Nix coreutils: /sbin/sha256sum``.
* ``d5`` (``job-1639``, ``rc=2``): the checkout probe list lacked the
  ``d3``/``d4``/``d5`` clean checkouts, so ``[ -f flake.nix ]`` was false and
  the wrapper fell back to bare ``bash -lc`` without Nix (``JAVA_HOME``
  unset, Apple make 3.81).

Fix: the wrapper (1) probes the six clean checkouts
(``/private/tmp/jvm-ghc-{d3,d4,d5}-clean``,
``/tmp/jvm-ghc-{d3,d4,d5}-clean``) and (2) leads the guarded inner command
with a silent pure-shell prelude (``_NIX_STORE_PATH_GUARD``) that
stable-partitions any ``/nix/store/*/bin`` entries already on ``PATH`` back
to the front *after* ``path_helper`` runs. The prelude no-ops when no store
bins exist and never masks the inner exit status.

Note on test oracles: login shells source host profiles, and some hosts
(e.g. nix-darwin ``/etc/bashrc``) rebuild ``PATH`` wholesale, so live
``command -v`` precedence through a real ``bash -lc`` is host-dependent.
The deterministic oracle is therefore split: the guard text is executed
verbatim (as deployed in the wrapper) against explicit pre/post
``path_helper`` ``PATH`` strings under a non-login shell, while live
wrapper runs assert PATH-independent execution, ``rc`` propagation, and
trailers on every host.

Regression:
- The deployed guard restores a d4-mangled ``PATH`` (system dirs first,
  store bins last) to store-bins-first, stable and silent.
- The wrapper embeds that exact guard text in the inner command and the
  probe list contains all six clean checkouts without dropping legacy
  entries.

Positive (+):
- A healthy devShell run executes the inner command, records both
  ``develop`` invocations, and leaves an ``rc=0`` trailer.
- An already-healthy devShell ``PATH`` and an ordinary login ``PATH``
  pass through the guard byte-identical.

Negative (-):
- Adversarial ``PATH`` shapes (empty, empty components, duplicates, glob
  characters, spaces, unset ``PATH``) never crash the guard, never emit
  output, and never mask a non-zero inner ``rc`` (trailer intact).
- A missing ``sha256sum`` everywhere still runs the inner command; its
  failure ``rc`` propagates instead of being masked to ``0``.
- A NixOS-shaped ``PATH`` (``fakebin`` alone, no system ``bash``
  reachable, job-1652) still runs ``fakebin/nix`` end to end via the
  staged ``fakebin/bash`` symlink instead of failing with
  ``exec: bash: not found``.
"""

from __future__ import annotations

import importlib.util
import os
import shlex
import shutil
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

CLEAN_CHECKOUTS = [
    "/private/tmp/jvm-ghc-d3-clean",
    "/private/tmp/jvm-ghc-d4-clean",
    "/private/tmp/jvm-ghc-d5-clean",
    "/tmp/jvm-ghc-d3-clean",
    "/tmp/jvm-ghc-d4-clean",
    "/tmp/jvm-ghc-d5-clean",
]

LEGACY_CHECKOUTS = [
    "/build/jvm-ghc-linux9-clean",
    "/private/tmp/jvm-ghc-pixel",
]

# `timeout <dur> <cmd...>` stub: drop the duration, exec the rest.
FAKE_TIMEOUT = """#!/bin/sh
shift
exec "$@"
"""

# Healthy `nix`: probe (`-c true`) succeeds; wraps `bash -lc` after
# simulating (1) the devShell prepending a store bin and (2) macOS
# `path_helper` moving system dirs back in front — the d4 reorder.
DEVSHELL_WITH_PATH_HELPER_NIX = """#!/bin/sh
printf '%s\\n' "$*" >> "$NIX_LOG"
case " $* " in
  *" -c true "*) exit 0 ;;
esac
PATH="$FAKE_STORE_BIN:$PATH"
export PATH
PATH="/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:$PATH"
export PATH
while [ $# -gt 0 ]; do
  if [ "$1" = "-c" ]; then shift; break; fi
  shift
done
exec "$@"
"""

# Permission-denied `nix` (d5/darwin-5 shape): probe fails, bare fallback.
FAILING_NIX = """#!/bin/sh
echo "error: creating directory '/nix/store/tmp-XYZ': Permission denied" >&2
exit 1
"""

BASH = shutil.which("bash") or "/bin/bash"


def _write_exe(path: Path, text: str) -> None:
    path.write_text(text, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)


class NixPathTriadTest(unittest.TestCase):
    def _stage(self, nix_text: str):
        """Temp cwd with flake.nix + fake bin dir; returns (tmp, env).

        The environment passes the host environment through (ssh remotes
        always carry ``USER``/``HOME``/``LOGNAME``) and only overrides the
        lookup ``PATH``, ``HOME``, and stub markers.
        """
        tmp = Path(tempfile.mkdtemp(prefix="rq-nixpath-"))
        (tmp / "flake.nix").write_text("{}\n", encoding="utf-8")
        bindir = tmp / "fakebin"
        bindir.mkdir()
        _write_exe(bindir / "nix", nix_text)
        _write_exe(bindir / "timeout", FAKE_TIMEOUT)
        # job-1652 RCA (x86_64-linux-9): NixOS ships NO bash in /usr/bin
        # or /bin, so the fake ``nix`` stub's ``exec "$@"`` (``bash -lc``)
        # failed with ``exec: bash: not found``. Stage the host bash into
        # fakebin (symlink: no Nix store coreutils/python3 leaks onto the
        # isolated PATH) so the stub stays hermetic on macOS and NixOS.
        bash_src = shutil.which("bash")
        if bash_src is not None:
            staged = bindir / "bash"
            if not staged.exists() and not staged.is_symlink():
                os.symlink(bash_src, staged)
        home = tmp / "home"
        home.mkdir()
        nix_log = tmp / "nix.log"
        nix_log.write_text("", encoding="utf-8")
        env = dict(os.environ)
        env["PATH"] = f"{bindir}:/usr/bin:/bin"
        env["HOME"] = str(home)
        env["FAKE_STORE_BIN"] = str(tmp / "store-bin")
        env["NIX_LOG"] = str(nix_log)
        return tmp, env

    def _snippet(self, inner: str, log: Path):
        job = {"id": "job-1638", "label": "t", "cmd": inner,
               "remote_log": str(log), "timeout_s": 60}
        wrapped = remote_queue._wrap_remote_cmd(job, "state")
        idx = wrapped.index("if [ -f flake.nix ]")
        return wrapped, wrapped[idx:]

    def _run(self, snippet: str, cwd: Path, env: dict) -> subprocess.CompletedProcess:
        return subprocess.run(
            [BASH, "-c", snippet], cwd=str(cwd), env=env,
            capture_output=True, text=True, timeout=120)

    def _guard_eval(self, path_value: str | None, tail: str = "") -> subprocess.CompletedProcess:
        """Run the deployed guard verbatim against an explicit PATH.

        ``path_value=None`` leaves ``PATH`` unset to exercise ``${PATH-}``.
        """
        guard = getattr(remote_queue, "_NIX_STORE_PATH_GUARD", None)
        self.assertIsNotNone(
            guard, "wrapper must deploy _NIX_STORE_PATH_GUARD (d4 job-1638)")
        script = ('eval "$GUARD"; printf "%s" "$PATH"'
                  if tail == "" else f'eval "$GUARD"; {tail}')
        env = dict(os.environ)
        env["GUARD"] = guard
        if path_value is None:
            env.pop("PATH", None)
            pre = "unset PATH; "
        else:
            pre = ""
            env["PATH"] = path_value
        return subprocess.run(
            [BASH, "-c", pre + script], env=env,
            capture_output=True, text=True, timeout=60)

    # -- Regression (d4 job-1638 + d5 job-1639) ---------------------------

    def test_regression_guard_restores_store_bins_after_path_helper_reorder(
            self) -> None:
        """Regression (d4 reproducer): the deployed guard moves a
        path_helper-mangled PATH (system dirs first, store bins last) back
        to store-bins-first, stably and silently."""
        mangled = ("/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
                   ":/nix/store/abc-coreutils-1.0/bin"
                   ":/nix/store/xyz-python3-1.0/bin"
                   ":/tmp/fakebin")
        proc = self._guard_eval(mangled)
        self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
        self.assertEqual(proc.stderr, "", "guard must stay silent")
        self.assertEqual(
            proc.stdout,
            "/nix/store/abc-coreutils-1.0/bin"
            ":/nix/store/xyz-python3-1.0/bin"
            ":/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
            ":/tmp/fakebin")

    def test_regression_wrapper_embeds_guard_and_clean_checkouts(
            self) -> None:
        """Regression (static d4+d5): the wrapper embeds the guard verbatim
        in the inner command and probes every clean checkout."""
        wrapped, _ = self._snippet("echo hi", Path("/tmp/x.log"))
        guard = getattr(remote_queue, "_NIX_STORE_PATH_GUARD", None)
        self.assertIsNotNone(guard)
        self.assertIn(shlex.quote(f"{guard}; echo hi"), wrapped,
                      "inner command must lead with the PATH guard")
        for checkout in CLEAN_CHECKOUTS:
            self.assertIn(checkout, wrapped,
                          f"probe must list {checkout} (d5 job-1639)")
        for legacy in LEGACY_CHECKOUTS:
            self.assertIn(legacy, wrapped,
                          f"probe must keep legacy entry {legacy}")
        self.assertNotIn("/sbin/sha256sum", wrapped)

    # -- Positive (+) -----------------------------------------------------

    def test_positive_devshell_wrap_runs_inner_with_trailer(self) -> None:
        """Positive (+): healthy devShell runs the inner command, records
        both develop invocations, and leaves an rc=0 trailer."""
        tmp, env = self._stage(DEVSHELL_WITH_PATH_HELPER_NIX)
        try:
            log = tmp / "logs" / "job-1638.log"
            log.parent.mkdir(parents=True, exist_ok=True)
            _, snippet = self._snippet("echo devshell-ok", log)
            proc = self._run(snippet, tmp, env)
            self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
            self.assertIn("devshell-ok", proc.stdout)
            invocations = Path(env["NIX_LOG"]).read_text(encoding="utf-8")
            self.assertIn("develop --offline . -c true", invocations)
            self.assertIn("develop --offline . -c bash -lc", invocations)
            trailer = log.read_text(encoding="utf-8")
            self.assertIn("REMOTE_QUEUE_DONE", trailer)
            self.assertIn("rc=0", trailer)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_positive_guard_keeps_healthy_paths_byte_identical(self) -> None:
        """Positive (+, boundary): a healthy devShell PATH (store bins
        already first) and an ordinary login PATH pass through unchanged."""
        healthy = ("/nix/store/abc-coreutils-1.0/bin"
                   ":/nix/store/xyz-python3-1.0/bin"
                   ":/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin")
        proc = self._guard_eval(healthy)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, healthy)
        plain = "/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
        proc = self._guard_eval(plain)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, plain)

    # -- Negative (-) -----------------------------------------------------

    def test_negative_adversarial_paths_never_crash_or_emit(self) -> None:
        """Negative (-): hostile PATH shapes never crash the guard, never
        emit output, and preserve every component exactly once."""
        cases = {
            "": "",
            ":": ":",
            "/usr/bin::/bin": "/usr/bin::/bin",
            "/usr/bin:/usr/bin:/bin": "/usr/bin:/usr/bin:/bin",
            "/tmp/a*b:/usr/bin:/bin": "/tmp/a*b:/usr/bin:/bin",
            "/tmp/a b:/usr/bin:/bin": "/tmp/a b:/usr/bin:/bin",
        }
        for hostile, expected in cases.items():
            with self.subTest(path=hostile):
                proc = self._guard_eval(hostile)
                self.assertEqual(proc.returncode, 0,
                                 f"PATH {hostile!r}: {proc.stderr[-300:]}")
                self.assertEqual(proc.stderr, "")
                self.assertEqual(proc.stdout, expected)
        proc = self._guard_eval(None)
        self.assertEqual(proc.returncode, 0, proc.stderr[-300:])
        self.assertEqual(proc.stderr, "")
        self.assertEqual(proc.stdout, "")

    def test_negative_inner_failure_propagates_through_both_wraps(
            self) -> None:
        """Negative (-): a failing inner rc propagates (never masked),
        through the Nix wrap and the bare fallback, trailer intact."""
        for nix_text in (DEVSHELL_WITH_PATH_HELPER_NIX, FAILING_NIX):
            with self.subTest(nix="devshell" if "develop" in nix_text else "bare"):
                tmp, env = self._stage(nix_text)
                try:
                    log = tmp / "logs" / "job-1638.log"
                    log.parent.mkdir(parents=True, exist_ok=True)
                    _, snippet = self._snippet("exit 3", log)
                    proc = self._run(snippet, tmp, env)
                    self.assertEqual(
                        proc.returncode, 3,
                        f"rc must propagate, got {proc.returncode}: "
                        f"{proc.stderr[-500:]}")
                    trailer = log.read_text(encoding="utf-8")
                    self.assertIn("REMOTE_QUEUE_DONE", trailer)
                    self.assertIn("rc=3", trailer)
                finally:
                    shutil.rmtree(tmp, ignore_errors=True)

    def test_negative_nixos_shaped_path_without_bash_still_runs(
            self) -> None:
        """Negative (-, job-1652 RCA): a NixOS-shaped PATH with no system
        ``bash`` reachable must not trip ``fakebin/nix``: the staged
        ``fakebin/bash`` carries the ``exec "$@"`` lookup.

        The scrubbed PATH is ``fakebin`` alone, so no ``/usr/bin`` or
        ``/bin`` ``bash`` (present on macOS, absent on NixOS) can mask a
        missing staged symlink: without the ``_stage`` fix this fails
        with ``exec: bash: not found`` on every host."""
        tmp, env = self._stage(DEVSHELL_WITH_PATH_HELPER_NIX)
        try:
            scrubbed = dict(env)
            scrubbed["PATH"] = str(tmp / "fakebin")
            self.assertEqual(
                shutil.which("bash", path=scrubbed["PATH"]),
                str(tmp / "fakebin" / "bash"),
                "only the staged bash may resolve under a NixOS-shaped PATH")
            log = tmp / "logs" / "job-1652.log"
            log.parent.mkdir(parents=True, exist_ok=True)
            _, snippet = self._snippet("echo nixos-ok", log)
            proc = self._run(snippet, tmp, scrubbed)
            self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
            self.assertIn("nixos-ok", proc.stdout)
            trailer = log.read_text(encoding="utf-8")
            self.assertIn("REMOTE_QUEUE_DONE", trailer)
            self.assertIn("rc=0", trailer)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_negative_missing_sha256sum_still_propagates_inner_failure(
            self) -> None:
        """Negative (-): with no store bin around, the inner failure rc
        propagates instead of being masked to 0."""
        tmp, env = self._stage(DEVSHELL_WITH_PATH_HELPER_NIX)
        try:
            log = tmp / "logs" / "job-1638.log"
            log.parent.mkdir(parents=True, exist_ok=True)
            _, snippet = self._snippet(
                "command -v sha256sum >/dev/null 2>&1; exit 5", log)
            proc = self._run(snippet, tmp, env)
            self.assertEqual(proc.returncode, 5,
                             f"rc must propagate, got {proc.returncode}")
            trailer = log.read_text(encoding="utf-8")
            self.assertIn("REMOTE_QUEUE_DONE", trailer)
            self.assertIn("rc=5", trailer)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
