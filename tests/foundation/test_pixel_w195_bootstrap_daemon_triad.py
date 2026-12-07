#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w195-01 triad: pixel bootstrap wires BOTH daemon opt-in env keys.

Owned scope: ``scripts/pixel_remote_bootstrap.sh``,
``tests/foundation/test_pixel_w195_bootstrap_daemon_triad.py``.

Root cause (job-1610/job-1611): ``pixel_remote_bootstrap.sh`` exported
only ``GHC_JVM_USE_GHCD=1`` when ``DAEMON_MODE == "on"``, but
``scripts/run_upstream_runtests.py`` gates its per-run ``ManagedDaemon``
on ``ghc_daemon_lifecycle.daemon_enabled(env)``, which only honors
``GHC_USE_DAEMON``/``GHC_JVM_USE_DAEMON``. No managed daemon ever
started, while ``ghc_testsuite_compiler_adapter._ghcd_client_requested``
saw the pixel opt-in, probed a dead socket, and printed
``resident daemon unreachable; falling back to the cold compile`` to
stderr on every test (spurious stderr diffs + slow cold compiles).

* regression: the real bootstrap handoff (stub ``make``/``nix``/
  ``pixel.sh``) exports BOTH ``GHC_JVM_USE_DAEMON`` and
  ``GHC_JVM_USE_GHCD`` when ``DAEMON_MODE == "on"`` (failed pre-fix:
  only ``GHC_JVM_USE_GHCD`` was exported), and the exact pre-fix env
  shape is pinned as the daemon/client predicate mismatch.
* positive (+): daemon-on defaults to ``1``/``1``, explicit operator
  values pass through untouched, and the captured handoff env passes
  the real lifecycle smoke (``daemon_enabled`` true, socket validation
  clean) in agreement with the real adapter predicate.
* negative (-): ``--no-daemon`` exports neither key (both predicates
  false), and an explicit ``GHC_JVM_USE_DAEMON=0`` opt-out is honored.

Zero live SSH, zero live daemon: the bootstrap script runs for real
against stub ``ghc-pkg``/``make``/``nix``/``timeout`` shims on ``PATH``
plus a stub ``pixel.sh`` that reports the env it was exec'd with; the
lifecycle/adapter predicates are pure stdlib calls. Portable macOS +
Linux (tempfile repos, ``os.devnull`` git config, no platform
branches).
"""

from __future__ import annotations

import os
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
sys.path.insert(0, str(SCRIPTS))

import ghc_daemon_lifecycle as lifecycle
import ghc_testsuite_compiler_adapter as adapter

BOOTSTRAP_SH = SCRIPTS / "pixel_remote_bootstrap.sh"


def write_exe(path: Path, body: str) -> None:
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP)


def make_git_repo(root: Path) -> str:
    env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull,
               GIT_CONFIG_SYSTEM=os.devnull)
    subprocess.run(["git", "init", "-q", str(root)],
                   check=True, capture_output=True, env=env, timeout=60)
    subprocess.run(["git", "-C", str(root), "-c", "user.name=t",
                    "-c", "user.email=t@t", "commit", "-q", "--allow-empty",
                    "-m", "init"], check=True, capture_output=True,
                   env=env, timeout=60)
    proc = subprocess.run(["git", "-C", str(root), "rev-parse", "HEAD"],
                          check=True, capture_output=True, text=True,
                          env=env, timeout=60)
    return proc.stdout.strip()


class DaemonWiringBase(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="w195-daemon-"))
        self.addCleanup(lambda: self._rmtree(self.tmp))
        self.repo = self.tmp / "checkout"
        self.repo.mkdir()
        make_git_repo(self.repo)
        self.src = self.tmp / "ghc-src"
        self.src.mkdir()
        (self.src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        self.bindir = self.tmp / "fakebin"
        self.bindir.mkdir()
        write_exe(self.bindir / "ghc-pkg",
                  "#!/bin/sh\necho 'Glorious Glasgow Haskell Compilation "
                  "System, version 9.14.1'\n")
        self.prefix = self.tmp / "prefix"
        self.install_prefix = self.tmp / "install-prefix"

    @staticmethod
    def _rmtree(path: Path) -> None:
        for child in sorted(path.rglob("*"), reverse=True):
            try:
                if child.is_symlink() or child.is_file():
                    child.chmod(0o644)
                    child.unlink()
                elif child.is_dir():
                    child.rmdir()
            except OSError:
                pass
        try:
            path.rmdir()
        except OSError:
            pass

    def base_env(self) -> dict:
        env = dict(os.environ)
        env["PATH"] = str(self.bindir) + os.pathsep + env.get("PATH", "")
        env["GHC_SRC"] = str(self.src)
        env.pop("GHC_PKG", None)
        env["GIT_CONFIG_GLOBAL"] = os.devnull
        env["GIT_CONFIG_SYSTEM"] = os.devnull
        return env

    def _stub_handoff(self) -> dict:
        """Stub make/nix/timeout/pixel.sh; report the exec'd env."""
        stubbin = self.tmp / "stubbin"
        stubbin.mkdir(exist_ok=True)
        write_exe(stubbin / "make",
                  "#!/bin/sh\nexit 0\n")
        write_exe(stubbin / "nix",
                  "#!/bin/sh\n"
                  "while [ \"$1\" != \"--command\" ]; do shift; done\n"
                  "shift\nexec \"$@\"\n")
        # Portable `timeout` shim (macOS ships none): drop the seconds,
        # exec the remaining argv exactly like `timeout SECS cmd ...`.
        write_exe(stubbin / "timeout",
                  "#!/bin/sh\nshift\nexec \"$@\"\n")
        write_exe(self.tmp / "stub-pixel.sh",
                  "#!/bin/sh\n"
                  "echo \"SEEN_USE_DAEMON=${GHC_JVM_USE_DAEMON-unset}\"\n"
                  "echo \"SEEN_USE_GHCD=${GHC_JVM_USE_GHCD-unset}\"\n"
                  "exit 0\n")
        env = self.base_env()
        env["PATH"] = str(stubbin) + os.pathsep + env["PATH"]
        env["PIXEL_SH"] = str(self.tmp / "stub-pixel.sh")
        env["MAKE_BIN"] = str(stubbin / "make")
        return env

    def run_handoff(self, *argv: str, env: dict | None = None) -> str:
        if env is None:
            env = self._stub_handoff()
        proc = subprocess.run(
            ["bash", str(BOOTSTRAP_SH),
             "--variant", "temurin-jar", "--way", "normal",
             "--prefix", str(self.prefix),
             "--install-prefix", str(self.install_prefix),
             "--out-dir", "pixel-out/t", *argv],
            cwd=str(self.repo), env=env,
            capture_output=True, text=True, timeout=180)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return proc.stdout

    @staticmethod
    def seen_env(stdout: str) -> dict:
        seen: dict = {}
        for line in stdout.splitlines():
            if line.startswith("SEEN_USE_DAEMON="):
                seen["GHC_JVM_USE_DAEMON"] = line.split("=", 1)[1]
            elif line.startswith("SEEN_USE_GHCD="):
                seen["GHC_JVM_USE_GHCD"] = line.split("=", 1)[1]
        return seen


class DaemonWiringRegressionTest(DaemonWiringBase):
    """regression: job-1610/job-1611 daemon/client env mismatch."""

    def test_daemon_on_handoff_exports_both_keys(self) -> None:
        """Pre-fix this exported only GHC_JVM_USE_GHCD (ManagedDaemon
        never started); post-fix both keys travel to pixel.sh."""
        seen = self.seen_env(self.run_handoff())
        self.assertEqual(seen.get("GHC_JVM_USE_DAEMON"), "1")
        self.assertEqual(seen.get("GHC_JVM_USE_GHCD"), "1")

    def test_prefix_shape_is_the_1610_mismatch(self) -> None:
        """Pin the root cause shape: GHCD-only enables the adapter's
        embedded-client probe while the lifecycle gate stays cold, so
        every test paid the unreachable-daemon stderr + cold compile."""
        prefix_env = {"GHC_JVM_USE_GHCD": "1"}
        self.assertFalse(lifecycle.daemon_enabled(prefix_env),
                         "lifecycle gate must stay cold on the pre-fix shape")
        self.assertTrue(adapter._ghcd_client_requested(prefix_env),
                        "adapter probe must fire on the pre-fix shape")


class DaemonWiringPositiveTest(DaemonWiringBase):
    """+ daemon-on handoff agrees with the lifecycle + adapter contract."""

    def test_handoff_env_passes_lifecycle_smoke(self) -> None:
        """The exact predicates `run_upstream_runtests.py` uses agree:
        `daemon_enabled` (ManagedDaemon gate) and the adapter's
        `_ghcd_client_requested` are both true, and no pinned socket
        trips fail-closed validation."""
        seen = self.seen_env(self.run_handoff())
        env = {"GHC_JVM_USE_DAEMON": seen["GHC_JVM_USE_DAEMON"],
               "GHC_JVM_USE_GHCD": seen["GHC_JVM_USE_GHCD"]}
        self.assertTrue(lifecycle.daemon_enabled(env),
                        "ManagedDaemon gate must open on the fixed handoff")
        self.assertTrue(adapter._ghcd_client_requested(env))
        self.assertIsNone(lifecycle.validate_daemon_env(env))

    def test_explicit_operator_values_pass_through(self) -> None:
        env = self._stub_handoff()
        env["GHC_JVM_USE_DAEMON"] = "yes"
        env["GHC_JVM_USE_GHCD"] = "on"
        seen = self.seen_env(self.run_handoff(env=env))
        self.assertEqual(seen.get("GHC_JVM_USE_DAEMON"), "yes")
        self.assertEqual(seen.get("GHC_JVM_USE_GHCD"), "on")
        self.assertTrue(lifecycle.daemon_enabled(
            {"GHC_JVM_USE_DAEMON": "yes"}))


class DaemonWiringNegativeTest(DaemonWiringBase):
    """- daemon-off and explicit opt-outs stay cold deterministically."""

    def test_no_daemon_exports_neither_key(self) -> None:
        seen = self.seen_env(self.run_handoff("--no-daemon"))
        self.assertEqual(seen.get("GHC_JVM_USE_DAEMON"), "unset")
        self.assertEqual(seen.get("GHC_JVM_USE_GHCD"), "unset")
        cold = {"GHC_JVM_USE_DAEMON": "", "GHC_JVM_USE_GHCD": ""}
        self.assertFalse(lifecycle.daemon_enabled(cold))
        self.assertFalse(adapter._ghcd_client_requested(cold))

    def test_explicit_zero_opt_out_is_honored(self) -> None:
        env = self._stub_handoff()
        env["GHC_JVM_USE_DAEMON"] = "0"
        seen = self.seen_env(self.run_handoff(env=env))
        self.assertEqual(seen.get("GHC_JVM_USE_DAEMON"), "0")
        self.assertFalse(lifecycle.daemon_enabled(
            {"GHC_JVM_USE_DAEMON": "0", "GHC_JVM_USE_GHCD": "1"}))


if __name__ == "__main__":
    unittest.main()
