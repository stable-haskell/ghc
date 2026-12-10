#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w276-s4c): -package-db stacking + C-FFI include dirs.

Regression (pre-fix): bare ``-I``/``-L`` and empty-eq ``-I=``/``-optc=``
rode as lone flags, so the no-source lane said ``no input files`` where
stock GHC 9.14 says ``missing argument for flag``; ``-optc=`` also never
consumed its value, leaking the next token as a bogus source operand.
Positive (+): stacked ``-package-db`` (separate/joined/``=``),
``-package-env -`` in all three spellings, joined/separate ``-I``/``-L``,
joined/``=``/separate ``-optc``/``-optP``, and empty-eq ``-optc=``
consumption. Negative (-): trailing bare ``-optc``/``-package-db``/
``-optP=`` stay missing-argument exit 1 and non-Prefix ``-unit<val>``
stays unrecognised. All lanes exit before the frontend pipeline.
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
TRAILER = "Usage: For basic information, try the `--help' option."


class PackageDbUnitPathsTriad(unittest.TestCase):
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

    def _run(self, argv, hs=()):
        with tempfile.TemporaryDirectory() as tmp:
            for name in hs:
                Path(tmp, name).write_text("module Foo where\nx = 1\n")
            return subprocess.run(
                ["java", "-cp", self.cp, "ghcjvm.compiler.SourceDriver", *argv],
                cwd=tmp, capture_output=True, text=True, timeout=60)

    def _assert_no_input(self, argv):
        proc = self._run(argv)
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertTrue(proc.stderr.startswith("ghc: no input files\n"),
                        proc.stderr)

    def _assert_missing_arg(self, argv, flag):
        proc = self._run(argv)
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn(f"missing argument for flag: {flag}\n", proc.stderr)
        self.assertIn(TRAILER, proc.stderr)

    def test_regression_bare_include_and_empty_eq_opt(self):
        # Pre-fix: bare -I/-L and -I=/-optc= answered "no input files".
        self._assert_missing_arg(["-I"], "-I")
        self._assert_missing_arg(["-I="], "-I=")
        self._assert_missing_arg(["-optc="], "-optc=")
        # Pre-fix: the value leaked as a source operand (exit 2).
        self._assert_no_input(["-optc=", "MARKER"])
        self._assert_no_input(["-optP=", "-DX"])

    def test_positive_stacked_package_db_and_env_dash(self):
        self._assert_no_input(
            ["-package-db", "a", "-package-dbb", "-package-db=c"])
        self._assert_no_input(["-package-env", "-"])
        self._assert_no_input(["-package-env-"])
        self._assert_no_input(["-package-env=-"])
        self._assert_no_input(
            ["-package-db", "a", "-package-env", "-", "-package-dbb"])

    def test_positive_include_and_opt_shapes_ride(self):
        shapes = (["-Iinc"], ["-I=inc"], ["-Llib"], ["-Iinc", "-Iother"],
                  ["-optP-DX"], ["-optc-O2"], ["-optc=-O2"], ["-optP", "-DX"],
                  ["-optc", "-O2"], ["-optc=", "-O2"], ["-Iinc", "-optP-DX"])
        for argv in shapes:
            with self.subTest(argv=argv):
                self._assert_no_input(argv)

    def test_positive_empty_eq_optc_consumes_in_file_mode(self):
        proc = self._run(["-c", "-Iinc", "-optc=", "-DX", "Foo.hs", "Bar.hs"],
                         hs=("Foo.hs", "Bar.hs"))
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("only one source file is supported, got: Bar.hs",
                      proc.stderr)

    def test_positive_helper_classifications(self):
        with tempfile.TemporaryDirectory() as tmp:
            harness = Path(tmp, "ClassifyCheck.java")
            harness.write_text(
                "import ghcjvm.compiler.UnitPaths;\n"
                "import ghcjvm.compiler.NativeAssets;\n"
                "public class ClassifyCheck {\n"
                "  public static void main(String[] a) {\n"
                "    System.out.println(UnitPaths.prefixFlag(\"-package-idfoo\"));\n"
                "    System.out.println(UnitPaths.prefixFlag(\"-package-dbfoo\"));\n"
                "    System.out.println(UnitPaths.prefixFlag(\"-unitfoo\"));\n"
                "    System.out.println(NativeAssets.emptyEqOptPrefix(\"-optc=\"));\n"
                "    System.out.println(NativeAssets.emptyEqOptPrefix(\"-optc=-O2\"));\n"
                "    System.out.println(NativeAssets.isBarePrefixInclude(\"-I\"));\n"
                "    System.out.println(NativeAssets.isBarePrefixInclude(\"-Iinc\"));\n"
                "  }\n}\n")
            classes = cached_javac([harness], classpath=[self.cp.split(":")[0]])
            proc = subprocess.run(
                ["java", "-cp", f"{classes}:{self.cp}", "ClassifyCheck"],
                capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.stdout,
                         "-package-id\n-package-db\nnull\n-optc\nnull\n"
                         "true\nfalse\n", proc.stderr)

    def test_negative_trailing_and_nonprefix_forms(self):
        self._assert_missing_arg(["-L"], "-L")
        self._assert_missing_arg(["-optc"], "-optc")
        self._assert_missing_arg(["-optP="], "-optP=")
        self._assert_missing_arg(["-package-db"], "-package-db")
        proc = self._run(["-unitzzzqq"])
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("unrecognised flag: -unitzzzqq\n", proc.stderr)
        self.assertIn(TRAILER, proc.stderr)


if __name__ == "__main__":
    unittest.main()
