#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: ``--shard K/N`` + ``-Xmx4g`` in pixel_remote_bootstrap.sh.

Owned scope: ``scripts/pixel_remote_bootstrap.sh`` (w257-06).

``scripts/pixel_3mac_orchestrator.py`` dispatches ``--shard k/3`` through
``scripts/pixel.sh`` with ``JAVA_TOOL_OPTIONS=-Xmx4g`` heap-bounding the
``ResidentSourceWorker`` pool JVM; this slice wires both cleanly into the
remote bootstrap so one ``--shard K/N`` flag + the ``-Xmx4g`` default ride
the ``pixel.sh`` handoff without breaking ``--dry-run`` or existing flags.

* regression: before the slice ``--shard`` died with
  ``unknown flag '--shard'`` and dry-run reported no ``SHARD`` /
  ``JAVA_TOOL_OPTIONS`` lines; both now behave.
* positive (+): every valid ``K/3`` shard forwards verbatim as
  ``-- --shard K/3`` in the dry-run ``CMD``; unset ``JAVA_TOOL_OPTIONS``
  defaults to ``-Xmx4g``; an explicit caller value wins untouched; a
  shard-less dry-run stays ``SHARD=<none>`` with no ``--shard`` in
  ``CMD``; ``--shard`` combines with ``--no-daemon`` / ``--timeout-s`` /
  ``--out-dir``.
* negative (-): malformed shapes (``0/3``, ``4/3``, ``1/0``, ``k/n``,
  ``1/``, ``/3``, ``1-3``, empty) fail closed with a ``--shard``
  diagnostic; unknown flags still refuse.

Hermetic: ``--dry-run`` only (exits before ``stage_receipt`` / ``nix``),
stub ``ghc-pkg`` on ``PATH``, temp git checkout. No ``nix develop``
invocation, so no nested-nix guard is needed.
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


class ShardBase(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="w257-bootstrap-shard-"))
        self.addCleanup(lambda: self._rmtree(self.tmp))
        self.repo = self.tmp / "checkout"
        self.repo.mkdir()
        make_git_repo(self.repo)
        self.src = self.tmp / "ghc-src"
        self.src.mkdir()
        (self.src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        bindir = self.tmp / "fakebin"
        bindir.mkdir()
        write_exe(bindir / "ghc-pkg",
                  "#!/bin/sh\necho 'Glorious Glasgow Haskell Compilation "
                  "System, version 9.14.1'\n")
        self.bindir = bindir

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
        env.pop("IN_NIX_SHELL", None)
        env.pop("JAVA_TOOL_OPTIONS", None)
        env["GIT_CONFIG_GLOBAL"] = os.devnull
        env["GIT_CONFIG_SYSTEM"] = os.devnull
        return env

    def run_bootstrap(self, *argv: str,
                      env: dict | None = None) -> subprocess.CompletedProcess:
        if env is None:
            env = self.base_env()
        return subprocess.run(
            ["bash", str(BOOTSTRAP_SH), *argv],
            cwd=str(self.repo), env=env,
            capture_output=True, text=True, timeout=120)


class RegressionShardFlagTest(ShardBase):
    """Regression: the exact pre-slice failure modes stay fixed."""

    def test_shard_flag_no_longer_unknown(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--shard", "1/3", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn("unknown flag", proc.stderr)

    def test_dry_run_reports_shard_and_heap_default(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal",
                                  "--shard", "2/3", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("SHARD=2/3", proc.stdout)
        self.assertIn("JAVA_TOOL_OPTIONS=-Xmx4g", proc.stdout)


class PositiveShardForwardingTest(ShardBase):
    """+ valid shards forward; heap defaults; existing flags untouched."""

    def test_all_three_shards_forward_verbatim(self) -> None:
        for k in ("1/3", "2/3", "3/3"):
            with self.subTest(shard=k):
                proc = self.run_bootstrap(
                    "--variant", "temurin-jar", "--way", "normal",
                    "--shard", k, "--dry-run")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                cmd = [line for line in proc.stdout.splitlines()
                       if line.startswith("CMD:")]
                self.assertEqual(len(cmd), 1, proc.stdout)
                self.assertIn("-- --shard %s" % k, cmd[0])
                self.assertIn("SHARD=%s" % k, proc.stdout)

    def test_heap_defaults_to_xmx4g_when_unset(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("JAVA_TOOL_OPTIONS=-Xmx4g", proc.stdout)

    def test_explicit_heap_value_wins_untouched(self) -> None:
        env = self.base_env()
        env["JAVA_TOOL_OPTIONS"] = "-Xmx8g"
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run", env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("JAVA_TOOL_OPTIONS=-Xmx8g", proc.stdout)
        self.assertNotIn("-Xmx4g", proc.stdout)

    def test_no_shard_stays_backward_compatible(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("SHARD=<none>", proc.stdout)
        cmd = [line for line in proc.stdout.splitlines()
               if line.startswith("CMD:")][0]
        self.assertNotIn("--shard", cmd)

    def test_shard_combines_with_existing_flags(self) -> None:
        proc = self.run_bootstrap(
            "--variant", "temurin-jar", "--way", "normal",
            "--shard", "1/3", "--no-daemon", "--timeout-s", "3600",
            "--out-dir", "pixel-out/shard-1", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("DAEMON_MODE=off", proc.stdout)
        self.assertIn("TIMEOUT_S=3600", proc.stdout)
        self.assertIn("SHARD=1/3", proc.stdout)
        cmd = [line for line in proc.stdout.splitlines()
               if line.startswith("CMD:")][0]
        self.assertIn("-- --shard 1/3", cmd)
        self.assertIn("pixel-out/shard-1", cmd)


class NegativeShardRefusalTest(ShardBase):
    """- malformed / out-of-range shards and unknown flags refuse."""

    def assertShardFails(self, shard: str, match: str = "--shard") -> str:
        argv = ["--variant", "temurin-jar", "--way", "normal",
                "--dry-run"]
        if shard != "<missing>":
            argv += ["--shard", shard]
        else:
            argv += ["--shard"]
        proc = self.run_bootstrap(*argv)
        self.assertNotEqual(proc.returncode, 0,
                            "expected failure for shard %r" % (shard,))
        self.assertIn(match, proc.stderr)
        return proc.stderr

    def test_malformed_shapes_refused(self) -> None:
        for bad in ("k/n", "1/", "/3", "1-3", "abc", "1/2/3", "  "):
            with self.subTest(shard=bad):
                self.assertShardFails(bad)

    def test_out_of_range_refused(self) -> None:
        for bad in ("0/3", "4/3", "1/0", "0/0", "5/2"):
            with self.subTest(shard=bad):
                self.assertShardFails(bad, match="out of range")

    def test_missing_shard_value_refused(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--shard")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("--shard", proc.stderr)

    def test_unknown_flag_still_refused(self) -> None:
        proc = self.run_bootstrap("--variant", "temurin-jar",
                                  "--way", "normal", "--dry-run",
                                  "--bogus-flag")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("unknown flag", proc.stderr)


if __name__ == "__main__":
    unittest.main()
