#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w275-s4c): -package/-package-db + .lhs in SourceDriver.

Regression (pre-fix): explicit ``Foo.lhs`` (and bare ``Foo`` resolving
only to ``Foo.lhs``) died exit 2 ``need one existing .hs file`` even
though resolveSourceOperand probes .lhs, and joined ``-package<val>``
(stock-verified Prefix shape) died as unrecognised (the -p gate).
Positive (+): .lhs entry/bare/file-mode/make-mode reach stock lanes
(GHC-95379 / bad-odir / only-one-source), joined/separate/``=``
-package-id/-package-db ride, booleans -hide-all-packages/
-clear-package-db/-no-user-package-db/-cpp ride; stemJarName(.lhs).
Negative (-): missing .lhs keeps exit 2; non-Prefix joined -unit<val>
and -hide-all-packages=x stay unrecognised exit 1; trailing
-package-id stays missing-argument exit 1. All lanes exit before the
frontend pipeline, so no compile is implied.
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


class PackageUnitPathsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        find_banned_git_log_s(__file__)
        if not shutil.which("javac") or not all(
                (b / "ghcjvm").is_dir() for b in BUILT):
            raise unittest.SkipTest("javac or built compiler classes unavailable")
        classes = cached_javac([SRC / "SourceDriver.java"], classpath=BUILT)
        cls.cp = ":".join([str(classes), *[str(b) for b in BUILT]])

    def _run(self, argv, lhs=(), hs=(), extra_files=()):
        with tempfile.TemporaryDirectory() as tmp:
            for name in lhs:
                Path(tmp, name).write_text("> module Foo where\n> x = 1\n")
            for name in hs:
                Path(tmp, name).write_text(
                    "module Bar where\nx = 1\n" if name.startswith("Bar")
                    else "module Foo where\nx = 1\n")
            for name in extra_files:
                Path(tmp, name).write_text("blocker\n")
            return subprocess.run(
                ["java", "-cp", self.cp, "ghcjvm.compiler.SourceDriver", *argv],
                cwd=tmp, capture_output=True, text=True, timeout=60)

    def test_regression_lhs_entry_and_joined_package(self):
        # Pre-fix: exit 2 "need one existing .hs file, got: Foo.lhs" and
        # exit 1 "unrecognised flag: -packagezzzqq".
        proc = self._run(["-o", "out", "Foo.lhs"], lhs=("Foo.lhs",))
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("[GHC-95379]", proc.stderr)
        proc = self._run(["-packagezzzqq"])
        self.assertTrue(proc.stderr.startswith("ghc: no input files\n"),
                        proc.stderr)

    def test_positive_lhs_bare_file_and_make_modes(self):
        # Bare top resolving only to Foo.lhs reaches the same stock lane.
        proc = self._run(["-o", "out", "Foo"], lhs=("Foo.lhs",))
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("[GHC-95379]", proc.stderr)
        # Explicit .lhs entry + distinct .hs in file mode: only-one lane.
        proc = self._run(["-c", "-cpp", "Foo.lhs", "Bar.hs"],
                         lhs=("Foo.lhs",), hs=("Bar.hs",))
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("only one source file is supported, got: Bar.hs",
                      proc.stderr)
        # Make mode: distinct .lhs extra rides to the bad-odir lane.
        proc = self._run(["--make", "-odir", "blocker", "Foo", "Bar"],
                         lhs=("Bar.lhs",), hs=("Foo.hs",),
                         extra_files=("blocker",))
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("Not a directory", proc.stderr)
        self.assertNotIn("only one source", proc.stderr)

    def test_positive_package_flag_shapes_ride(self):
        # No-source shapes prove consumption without reaching a compile:
        # joined/separate/= value forms and the boolean package flags.
        shapes = (["-hide-all-packages"], ["-clear-package-db"],
                  ["-no-user-package-db"], ["-cpp"],
                  ["-package-id=zzzqq"], ["-package-idzzzqq"],
                  ["-package-dbzzzqq"], ["-hide-packagezzzqq"],
                  ["-package", "zzzqq"], ["-package-db", "zzzqq"])
        for argv in shapes:
            with self.subTest(argv=argv):
                proc = self._run(argv)
                self.assertEqual(proc.returncode, 1, proc.stderr)
                self.assertTrue(
                    proc.stderr.startswith("ghc: no input files\n"),
                    proc.stderr)

    def test_positive_stem_jar_name_lhs(self):
        with tempfile.TemporaryDirectory() as tmp:
            harness = Path(tmp, "StemCheck.java")
            harness.write_text(
                "import ghcjvm.compiler.SourceDriver;\n"
                "public class StemCheck {\n"
                "  public static void main(String[] a) {\n"
                "    System.out.println(SourceDriver.stemJarName(\"Foo.lhs\"));\n"
                "    System.out.println(SourceDriver.stemJarName(\"Foo.hs\"));\n"
                "  }\n}\n")
            classes = cached_javac([harness], classpath=[self.cp.split(":")[0]])
            proc = subprocess.run(
                ["java", "-cp", f"{classes}:{self.cp}", "StemCheck"],
                capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.stdout, "Foo.jar\nFoo.jar\n", proc.stderr)

    def test_negative_missing_lhs_and_nonprefix_forms(self):
        proc = self._run(["-c", "Foo.lhs"])
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("need one existing .hs file, got: Foo.lhs", proc.stderr)
        for argv, hint in ((["-unitzzzqq"], "unrecognised flag: -unitzzzqq"),
                           (["-hide-all-packages=x"],
                            "unrecognised flag: -hide-all-packages=x")):
            with self.subTest(argv=argv):
                proc = self._run(argv)
                self.assertEqual(proc.returncode, 1, proc.stderr)
                self.assertIn(hint + "\n", proc.stderr)
                self.assertIn(TRAILER, proc.stderr)
        proc = self._run(["-package-id"])
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("missing argument for flag: -package-id\n", proc.stderr)


if __name__ == "__main__":
    unittest.main()
