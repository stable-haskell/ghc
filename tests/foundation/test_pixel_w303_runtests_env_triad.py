#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W303 runtests env triad: helper PATH, locale, and stdin parity.

Regression: on nix-only lane PATHs the driver child env carried no
directory holding ``cat``/``head``/``sleep``, so process tests
(T1780/T4889/T8343), ``cmd_prefix('sleep 1 |')`` (hReady002) and
self-spawning stdin tests (hWaitForInput-accurate-stdin) died at
spawn/EOF; the driver itself inherited coordinator stdin instead of
deterministic EOF, and an unset locale left encoding ambient.
Positive (+): resolved helper bindirs (ambient PATH, then Nix tool
dirs, then system dirs) join the child PATH after pinned tool
bindirs, an unset locale pins C.UTF-8, and exec-route compile legs
feed empty stdin instead of inheriting it. Negative (-): explicit
locale is never overridden, missing helpers yield no bindirs, and
PATH assembly dedups/drops empties. No goldens are touched.
"""
from __future__ import annotations

import importlib.util
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"


def _load(name, fname):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / fname)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


runner = _load("w303_runner", "run_upstream_runtests.py")
exec_route = _load("w303_exec_route", "testsuite_exec_route.py")


def _fake_tools(base: Path) -> Path:
    base.mkdir(parents=True, exist_ok=True)
    for name in ("cat", "head", "sleep"):
        p = base / name
        p.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        p.chmod(0o755)
    return base


class HelperPathTriad(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="w303-"))
        self.addCleanup(shutil.rmtree, str(self.tmp), True)
        self.nix_bin = _fake_tools(self.tmp / "nixbin")

    def test_helpers_found_via_nix_dirs_when_path_empty(self):
        env = {"PATH": ""}
        with mock.patch.object(runner, "_NIX_TOOL_DIRS", (str(self.nix_bin),)):
            dirs = runner.helper_tool_bindirs(env)
        self.assertEqual(dirs, [str(self.nix_bin)])

    def test_path_assembly_regression_and_dedup(self):
        got = runner.child_path_string(
            ["/hc/bin", "/hc/bin", ""], [str(self.nix_bin)],
            "/nix/bin:/hc/bin", system_dirs=("/usr/bin", "/bin"))
        parts = got.split(os.pathsep)
        self.assertEqual(parts[0], "/hc/bin")
        self.assertIn(str(self.nix_bin), parts)
        self.assertEqual(parts[-2:], ["/usr/bin", "/bin"])
        self.assertEqual(len(parts), len(set(parts)))
        self.assertNotIn("", parts)

    def test_no_helpers_anywhere_is_empty(self):
        with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
            self.assertEqual(
                runner.helper_tool_bindirs({"PATH": "/nonexistent-w303"}), [])

    def test_locale_pinned_only_when_unset(self):
        env = {}
        self.assertTrue(runner.pin_utf8_locale(env))
        self.assertEqual(env, {"LANG": "C.UTF-8", "LC_ALL": "C.UTF-8"})
        explicit = {"LC_ALL": "C", "LANG": "C"}
        self.assertFalse(runner.pin_utf8_locale(explicit))
        self.assertEqual(explicit, {"LC_ALL": "C", "LANG": "C"})

    def test_exec_route_child_env_parity(self):
        env = {"PATH": "/nix/bin"}
        out = exec_route.child_env_parity(env)
        parts = out["PATH"].split(os.pathsep)
        self.assertEqual(parts[0], "/nix/bin")
        self.assertIn("/usr/bin", parts)
        self.assertIn("/bin", parts)
        self.assertEqual(out["LC_ALL"], "C.UTF-8")
        self.assertEqual(env, {"PATH": "/nix/bin"})  # input untouched

    def test_exec_route_compile_leg_feeds_empty_stdin(self):
        captured = {}

        def fake_run(argv, **kw):
            captured.update(kw)
            return SimpleNamespace(returncode=0, stdout=b"", stderr=b"")

        fake = SimpleNamespace(run=fake_run)
        case = exec_route.CASES[0]
        hs = self.tmp / "T.hs"
        hs.write_text("module Main where\nmain = pure ()\n", encoding="utf-8")
        with mock.patch.dict(sys.modules, {"procgroup": fake}):
            exec_route.compile_native(
                case, hs, self.tmp, Path("/fake/ghc-9.14.1"))
        self.assertEqual(captured.get("input"), b"")
        self.assertIn("/usr/bin", captured["env"]["PATH"].split(os.pathsep))


if __name__ == "__main__":
    unittest.main()
