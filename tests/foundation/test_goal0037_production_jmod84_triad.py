#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 jmod84: retire Java compiler/compiler-test from the fast builder.

Exact old callers that integration must delete or repoint to unified
exe:ghc (this file owns only the script): Makefile:15 (.PHONY),
712-713 compiler-build-fast, 5624-5625 compiler-test-build-fast, and the
52 refs to those targets (e.g. 497, 716-735, 796, 1277/1282, 1296-1306,
1644, 1668, 1776, 1808, 5702, 5736, 5791, 5818-5955, 6320, 6333);
nix/jvm-modules.nix:71-93 and flake.nix:79,81. Until then those targets
fail closed (argparse exit 2) instead of building the retired tree.

Regression: compiler/compiler-test were accepted and built jvm/compiler.
Positive: rts/validator/rts-test dispatch unchanged; --help works in a
tree with no jvm/ at all. Negative: retired/unknown/missing names and a
missing rts prerequisite refuse before any compile is attempted.
"""
from __future__ import annotations

import io, os, shutil, subprocess, sys, tempfile, types, unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if not (SCRIPTS / "build_root_guard.py").is_file():  # sparse-tree import stub
    _stub = types.ModuleType("build_root_guard")
    _stub.resolve_build_root = lambda repo: Path(os.environ.get("BUILD_ROOT", str(repo / ".build")))  # type: ignore[attr-defined]
    sys.modules.setdefault("build_root_guard", _stub)
sys.path.insert(0, str(SCRIPTS))
import jvm_module_build_fast as jbf  # noqa: E402


class DispatchTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory(prefix="jmod84-")
        self.addCleanup(self.tmp.cleanup)
        self.build = Path(self.tmp.name) / "build"
        self.bcprov = Path(self.tmp.name) / "deps" / "bcprov.jar"
        self.compile = mock.Mock()
        patcher = mock.patch.multiple(
            jbf, compile_module=self.compile,
            build_root=lambda: self.build,
            bcprov_jar=lambda root: self.bcprov)
        patcher.start(); self.addCleanup(patcher.stop)

    def run_main(self, argv):
        err = io.StringIO()
        with redirect_stdout(io.StringIO()), redirect_stderr(err):
            try:
                return jbf.main(argv), err.getvalue(), None
            except SystemExit as exc:
                return None, err.getvalue(), exc

    def kwargs(self):
        self.assertEqual(self.compile.call_count, 1)
        return self.compile.call_args.kwargs

    def test_regression_retired_names_refused(self) -> None:
        for name in ("compiler", "compiler-test"):
            with self.subTest(name=name):
                rc, err, exc = self.run_main([name])
                self.assertIsNone(rc); self.assertEqual(exc.code, 2)
                self.assertIn("invalid choice", err)
        self.compile.assert_not_called()

    def test_positive_rts_dispatch(self) -> None:
        rc, _, exc = self.run_main(["rts"])
        self.assertIsNone(exc); self.assertEqual(rc, 0)
        kw = self.kwargs()
        self.assertEqual(kw["name"], "rts")
        self.assertEqual(kw["src"], jbf.ROOT / "jvm" / "rts" / "src")
        self.assertEqual(kw["out_rel"], "jvm/rts")
        self.assertEqual(kw["classpath"], [self.bcprov])
        self.assertEqual(kw["jar_name"], "ghc-jvm-rts.jar")

    def test_positive_validator_dispatch(self) -> None:
        rc, _, exc = self.run_main(["validator"])
        self.assertIsNone(exc); self.assertEqual(rc, 0)
        kw = self.kwargs()
        self.assertEqual(kw["name"], "validator")
        self.assertEqual(kw["src"], jbf.ROOT / "jvm" / "validator" / "src")
        self.assertEqual(kw["out_rel"], "jvm/validator")
        self.assertNotIn("classpath", kw)
        self.assertEqual(kw["jar_name"], "ghc-jvm-validator.jar")

    def test_positive_rts_test_dispatch(self) -> None:
        rts = self.build / "jvm" / "rts"; rts.mkdir(parents=True)
        rc, _, exc = self.run_main(["rts-test"])
        self.assertIsNone(exc); self.assertEqual(rc, 0)
        kw = self.kwargs()
        self.assertEqual(kw["name"], "rts-test")
        self.assertEqual(kw["src"], jbf.ROOT / "jvm" / "rts" / "test")
        self.assertEqual(kw["out_rel"], "jvm/rts-test")
        self.assertEqual(kw["classpath"], [rts, self.bcprov])
        self.assertNotIn("jar_name", kw)

    def test_negative_unknown_missing_and_prerequisite(self) -> None:
        for argv in ([], ["bogus"], ["Compiler"], ["rts-test2"], ["rts", "extra"]):
            with self.subTest(argv=argv):
                rc, _, exc = self.run_main(argv)
                self.assertIsNone(rc); self.assertEqual(exc.code, 2)
        rc, err, exc = self.run_main(["rts-test"])  # no rts build dir yet
        self.assertIsNone(rc); self.assertEqual(str(exc), "rts-test-build-fast requires rts-build-fast first")
        self.compile.assert_not_called()
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 150)


class NoCompilerTreeProcessTest(unittest.TestCase):
    def test_help_and_refusal_without_jvm_tree(self) -> None:
        with tempfile.TemporaryDirectory(prefix="jmod84-help-") as td:
            repo = Path(td) / "repo"; scripts = repo / "scripts"; scripts.mkdir(parents=True)
            shutil.copy2(SCRIPTS / "jvm_module_build_fast.py", scripts)
            guard = SCRIPTS / "build_root_guard.py"
            if guard.is_file():
                shutil.copy2(guard, scripts)
            else:
                (scripts / "build_root_guard.py").write_text(
                    "import os\nfrom pathlib import Path\n"
                    "def resolve_build_root(repo):\n"
                    "    return Path(os.environ.get('BUILD_ROOT', str(repo / '.build')))\n",
                    encoding="utf-8")
            script = str(scripts / "jvm_module_build_fast.py")
            help_run = subprocess.run([sys.executable, script, "--help"],
                                      capture_output=True, text=True, cwd=str(repo), timeout=60)
            self.assertEqual(help_run.returncode, 0, help_run.stderr)
            self.assertIn("{rts,validator,rts-test}", help_run.stdout)
            self.assertNotIn("compiler", help_run.stdout.lower())
            self.assertFalse((repo / "jvm").exists())
            for name in ("compiler", "compiler-test"):
                with self.subTest(name=name):
                    run = subprocess.run([sys.executable, script, name],
                                         capture_output=True, text=True, cwd=str(repo), timeout=60)
                    self.assertEqual(run.returncode, 2)
                    self.assertIn("invalid choice", run.stderr)
            self.assertFalse((repo / "jvm").exists())


if __name__ == "__main__":
    unittest.main()
