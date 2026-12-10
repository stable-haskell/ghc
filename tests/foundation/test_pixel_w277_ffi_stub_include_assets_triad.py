#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w277-s4d): C-FFI ``-I`` asset staging.

Regression (pre-fix): a ``.c``/``.h`` helper operand living only under a
joined ``-I<dir>`` (the testsuite shape: local headers/helpers copied
beside the test beside its ``.hs``, named via ``-I``) failed driver
resolution -- ``-i`` roots were searched for Haskell sources but ``-I``
roots never were -- so the driver died exit 2 ``need one existing .hs
file`` for the helper, and a ``.h`` companion died ``only one source``.
Fix: {@code NativeAssets} classifies joined ``-I`` dirs and native
``.c``/``.h`` spellings; the driver resolves native companions through
``-I`` roots (never Haskell sources) and rides them rewritten
cwd-relative so downstream staging re-resolves them.
Positive (+): joined ``-I<dir>``/``-I=<dir>`` helpers and cwd-beside
``.h`` helpers ride typed-order (proven by a trailing distinct ``.hs``
taking the only-one-source exit 2, never the helper).
Negative (-): missing/dir helpers under ``-I`` stay exit 2; bare/empty
``-I`` discovers nothing; non-native ``.txt`` in an include dir is not
staged. Oracle checks untouched (INV-TEST-001/003).
"""
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler"
BUILT = [ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"]
HS = "module Foo where\nx = 1\n"
BAR = "module Bar where\ny = 2\n"


class FfiStubIncludeAssetsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        find_banned_git_log_s(__file__)
        if not shutil.which("javac") or not all(
                (b / "ghcjvm").is_dir() for b in BUILT):
            raise unittest.SkipTest("javac or built compiler classes unavailable")
        classes = cached_javac(
            [SRC / "SourceDriver.java", SRC / "UnitPaths.java",
             SRC / "NativeAssets.java"], classpath=BUILT)
        cls.cp = ":".join([str(classes), *[str(b) for b in BUILT]])

    def _run(self, argv, files):
        with tempfile.TemporaryDirectory() as tmp:
            for name, text in files.items():
                p = Path(tmp, name)
                p.parent.mkdir(parents=True, exist_ok=True)
                if text is not None:
                    p.write_text(text)
            return subprocess.run(
                ["java", "-cp", self.cp, "ghcjvm.compiler.SourceDriver", *argv],
                cwd=tmp, capture_output=True, text=True, timeout=60)

    def _assert_second_source(self, argv, files):
        # Helper rode typed-order: the distinct Bar.hs takes the
        # only-one-source exit 2 (file mode), never the helper.
        proc = self._run(argv, files)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("only one source file is supported, got: Bar.hs",
                      proc.stderr)

    def _assert_helper_refused(self, argv, files, spelling):
        proc = self._run(argv, files)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn(f"need one existing .hs file, got: {spelling}",
                      proc.stderr)

    def test_regression_c_helper_only_under_include_dir_rides(self):
        # Pre-fix: exit 2 naming helper.c (unresolved through -I).
        self._assert_second_source(
            ["-Iinc", "Foo.hs", "helper.c", "Bar.hs"],
            {"Foo.hs": HS, "Bar.hs": BAR, "inc/helper.c": "int h=1;\n"})

    def test_regression_h_helper_only_under_include_dir_rides(self):
        # Pre-fix: exit 2 "only one source file ... got: Foo.h".
        self._assert_second_source(
            ["-Iinc", "Foo.hs", "Foo.h", "Bar.hs"],
            {"Foo.hs": HS, "Bar.hs": BAR, "inc/Foo.h": "#pragma once\n"})

    def test_positive_eq_include_and_cwd_beside_header_ride(self):
        self._assert_second_source(
            ["-I=inc", "Foo.hs", "helper.c", "Bar.hs"],
            {"Foo.hs": HS, "Bar.hs": BAR, "inc/helper.c": "int h=1;\n"})
        self._assert_second_source(
            ["-I.", "Foo.hs", "Foo.h", "Bar.hs"],
            {"Foo.hs": HS, "Bar.hs": BAR, "Foo.h": "#pragma once\n"})
        self._assert_second_source(
            ["-Iinc", "-Iother", "Foo.hs", "helper.h", "Bar.hs"],
            {"Foo.hs": HS, "Bar.hs": BAR, "other/helper.h": "#pragma once\n"})

    def test_negative_missing_or_dir_helper_under_include_refused(self):
        self._assert_helper_refused(
            ["-Iinc", "Foo.hs", "helper.c"],
            {"Foo.hs": HS, "inc/other.c": "int o;\n"}, "helper.c")
        self._assert_helper_refused(
            ["-Iinc", "Foo.hs", "helper.h"],
            {"Foo.hs": HS, "inc/helper.h": None}, "helper.h")

    def test_negative_bare_and_empty_include_discover_nothing(self):
        files = {"Foo.hs": HS, "inc/helper.c": "int h=1;\n"}
        self._assert_helper_refused(["-I", "Foo.hs", "helper.c"], files,
                                    "helper.c")
        self._assert_helper_refused(["-I=", "Foo.hs", "helper.c"], files,
                                    "helper.c")

    def test_negative_non_native_asset_in_include_dir_not_staged(self):
        proc = self._run(["-Iinc", "Foo.hs", "note.txt"],
                         {"Foo.hs": HS, "inc/note.txt": "hi\n"})
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("need one existing .hs file, got: note.txt",
                      proc.stderr)


if __name__ == "__main__":
    unittest.main()
