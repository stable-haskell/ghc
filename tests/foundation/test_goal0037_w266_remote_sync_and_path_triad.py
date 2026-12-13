#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w266-06 triad: remote-sync exclusions + NixOS make PATH.

Regression: both sync drivers shipped bloated rsync argv (heavy untracked
dirs unexcluded, >1.2 GiB, 600s/900s timeouts) and the linux9 remote shell
ran bare ``make`` (absent on bare NixOS SSH PATH).
Positive (+): both scripts exclude the heavy dirs; the linux9 shell falls
back to ``nix develop --offline . --command bash -lc 'make ...'`` when
``command -v make`` fails; the w255 triads still pass.
Negative (-): raw IPv4, ``darwin-1``, empty remote dir, legacy-builder
tokens all fail closed.
"""

from __future__ import annotations

import importlib.util
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
HEAVY = ("agent-scratch/", "oracle/", ".worktrees/", ".muse/", ".cas/",
         "spikes/", "pixel-out/", "reports/")
MAKE_LINE = "make -f mk/goal0037-stage12.mk stage1 stage2"


def _load(name, rel):
    spec = importlib.util.spec_from_file_location(name, ROOT / rel)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


linux9 = _load("run_goal0037_linux9_stage12",
               "scripts/run_goal0037_linux9_stage12.py")
orch = _load("pixel_3mac_orchestrator", "scripts/pixel_3mac_orchestrator.py")


def _excludes(argv):
    return {argv[i + 1] for i, a in enumerate(argv)
            if a == "--exclude" and i + 1 < len(argv)}


def _linux9_sync_argv():
    seen = []

    def fake(argv, _timeout):
        seen.append(list(argv))
        return subprocess.CompletedProcess(argv, 0, "", "")

    with mock.patch.object(linux9, "run_cmd", side_effect=fake):
        linux9.sync_tree(linux9.CANONICAL_HOST, ROOT,
                         linux9.REMOTE_DIR_DEFAULT, 600)
    return seen[0]


class Regression(unittest.TestCase):
    """Failing-first: bloated argv + bare-PATH make on the old code."""

    def test_regression_linux9_sync_excludes_heavy_dirs(self):
        self.assertTrue(set(HEAVY) <= _excludes(_linux9_sync_argv()),
                        _linux9_sync_argv())

    def test_regression_pixel_sync_excludes_heavy_dirs(self):
        argv = orch.build_sync_argv("aarch64-darwin-3.lan", "~/x")
        self.assertTrue(set(HEAVY) <= _excludes(argv), argv)

    def test_regression_shell_has_make_fallback(self):
        shell = linux9.build_remote_shell(linux9.REMOTE_DIR_DEFAULT)
        self.assertIn("command -v make", shell)
        self.assertIn("nix develop --offline . --command bash -lc", shell)


class Positive(unittest.TestCase):
    """(+) Exclusions, behavioral nix fallback, w255 triads green."""

    def test_plus_exclude_constants_cover_heavy_dirs(self):
        self.assertTrue(set(HEAVY) <= set(linux9.RSYNC_EXCLUDES))
        self.assertTrue(set(HEAVY) <= set(orch.RSYNC_EXCLUDES))

    def test_plus_shell_keeps_pipefail_make_and_fallback_order(self):
        shell = linux9.build_remote_shell(linux9.REMOTE_DIR_DEFAULT)
        self.assertIn("set -euo pipefail", shell)
        self.assertIn(MAKE_LINE, shell)
        self.assertLess(shell.index("command -v make"),
                        shell.index("nix develop --offline"))

    def test_plus_nix_fallback_runs_when_make_missing(self):
        shell = linux9.build_remote_shell(linux9.REMOTE_DIR_DEFAULT)
        lines = shell.splitlines()
        start = next(i for i, l in enumerate(lines)
                     if l.startswith("if command -v make"))
        # The quoted devshell payload includes its own if/fi blocks.
        # Take the entire outer branch immediately before the smoke tests.
        end = next(i for i in range(start, len(lines))
                   if lines[i].startswith('echo "goal0037-stage12 smoke:')) - 1
        self.assertEqual(lines[end], "fi")
        block = "\n".join(lines[start:end + 1])
        bash = shutil.which("bash") or "/bin/bash"
        with tempfile.TemporaryDirectory() as td:
            stub = Path(td) / "nix"
            stub.write_text("#!/bin/sh\nprintf 'NIX:%s\\n' \"$*\"\n")
            stub.chmod(0o755)
            proc = subprocess.run([bash, "-c", block], capture_output=True,
                                  text=True, env={"PATH": td}, timeout=30)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("develop --offline . --command bash -lc", proc.stdout)
        self.assertIn(MAKE_LINE, proc.stdout)

    def test_plus_existing_w255_triads_pass(self):
        proc = subprocess.run(
            [sys.executable, "-m", "unittest",
             "tests.foundation.test_goal0037_w255_linux9_stage12_triad",
             "tests.foundation.test_pixel_w255_3mac_orchestrator_triad"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        self.assertEqual(proc.returncode, 0,
                         (proc.stdout + proc.stderr)[-3000:])


class Negative(unittest.TestCase):
    """(-) Raw IPv4 / darwin-1 / empty dir / legacy tokens refuse."""

    def test_minus_raw_ipv4_refused(self):
        for host in ("88.198.57.139", "angerman@10.0.0.34"):
            with self.assertRaises(linux9.OffloadError, msg=host):
                linux9.normalize_host(host)

    def test_minus_darwin1_refused(self):
        hosts = ["aarch64-darwin-3.lan", "aarch64-darwin-4.lan", "darwin-1"]
        with self.assertRaises(SystemExit) as ctx:
            orch.check_hosts(hosts)
        self.assertEqual(ctx.exception.code, 2)

    def test_minus_empty_remote_dir_refused(self):
        for cand in ("", "   ", "relative/dir"):
            with self.assertRaises(linux9.OffloadError, msg=repr(cand)):
                linux9.check_remote_dir(cand)

    def test_minus_legacy_builder_token_refused(self):
        dirty = "run legacybuilder stage1 stage2".replace(
            "legacybuilder", "hadrian")
        self.assertTrue(linux9.find_forbidden_spans(dirty))
        with self.assertRaises(linux9.OffloadError):
            linux9.assert_text_clean(dirty, "remote build shell")


if __name__ == "__main__":
    unittest.main()
