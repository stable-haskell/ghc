#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w277-s4c): nested @response, --print-libdir/--info,
-this-unit-id resolution in compiler Main + UnitPaths.

Regression (pre-fix): Main treated @file as a document operand (usage
exit 2), --print-libdir/--info as unrecognised flags (exit 1), and
-this-unit-id spellings had no resolver (joined form rode only as a
SourceDriver prefix split).
Positive (+): nested @files (quoted/CRLF tokens too) expand before
parsing; exact --print-libdir prints the libdir (sysprop override);
exact --info prints LibDir + Project Unit Id resolved last-wins from
separate/joined/``=`` -this-unit-id spellings.
Negative (-): missing/cyclic/bare @, unterminated quote fail closed
(exit 2, no hang); --print-libdir=foo/--info=foo stay unrecognised
(exit 1). Stock GHC 9.14 verified for the exact-match shapes.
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
LIBDIR = "/libdir-test-w277"


class ResponseUnitPathsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        find_banned_git_log_s(__file__)
        if not shutil.which("javac") or not all(
                (b / "ghcjvm").is_dir() for b in BUILT):
            raise unittest.SkipTest("javac or built compiler classes unavailable")
        classes = cached_javac([SRC / "Main.java", SRC / "UnitPaths.java"],
                               classpath=BUILT)
        cls.cp = ":".join([str(classes), *[str(b) for b in BUILT]])

    def _run(self, argv, files=None):
        with tempfile.TemporaryDirectory() as tmp:
            for name, text in (files or {}).items():
                Path(tmp, name).write_text(text)
            return subprocess.run(
                ["java", f"-Dghcjvm.libdir={LIBDIR}", "-cp", self.cp,
                 "ghcjvm.compiler.Main", *argv],
                cwd=tmp, capture_output=True, text=True, timeout=60)

    def test_regression_nested_response_print_libdir(self):
        # Pre-fix: @r0.txt was a bogus document operand (usage exit 2).
        proc = self._run(["@r0.txt"], {"r0.txt": "@r1.txt\n",
                                       "r1.txt": "--print-libdir\n"})
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.strip(), LIBDIR, proc.stderr)

    def test_positive_info_unit_id_spellings_last_wins(self):
        for argv, unit in (
                (["--info"], "ghc-9.14.1"),
                (["-this-unit-id", "sep-1", "--info"], "sep-1"),
                (["-this-unit-idjoined-2", "--info"], "joined-2"),
                (["-this-unit-id=eq-3", "--info"], "eq-3"),
                (["-this-unit-id", "old", "-this-unit-idnew", "--info"], "new"),
                (["@u.txt"], "resp-1")):
            with self.subTest(argv=argv):
                proc = self._run(argv, {"u.txt": "-this-unit-idresp-1 --info\n"})
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn(f'("LibDir","{LIBDIR}")', proc.stdout)
                self.assertIn(f'("Project Unit Id","{unit}")', proc.stdout)

    def test_positive_quoted_and_crlf_response_tokens(self):
        proc = self._run(["@q.txt"], {"q.txt": '"--print-libdir"\r\n'})
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.strip(), LIBDIR, proc.stderr)
        proc = self._run(["@s.txt"], {"s.txt": "'--info'\n"})
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(f'("LibDir","{LIBDIR}")', proc.stdout)

    def test_negative_response_failures_fail_closed(self):
        for argv, files, needle in (
                (["@missing.txt"], None, "missing.txt"),
                (["@"], None, "@"),
                (["@a.txt"], {"a.txt": "@b.txt\n", "b.txt": "@a.txt\n"}, "cycle"),
                (["@a.txt"], {"a.txt": "@a.txt\n"}, "cycle"),
                (["@a.txt"], {"a.txt": '"unterminated\n'}, "unterminated")):
            with self.subTest(argv=argv):
                proc = self._run(argv, files)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(needle, proc.stderr)
                self.assertEqual(proc.stdout, "")

    def test_negative_eq_forms_stay_unrecognised(self):
        for flag in ("--print-libdir=foo", "--info=foo"):
            with self.subTest(flag=flag):
                proc = self._run([flag])
                self.assertEqual(proc.returncode, 1, proc.stderr)
                self.assertIn(f"ghc: unrecognised flag: {flag}\n", proc.stderr)
                self.assertEqual(proc.stdout, "")


if __name__ == "__main__":
    unittest.main()
