#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w275-s4a): should_fail stderr/exit-code parity.

Regression (pre-fix): ``--show-iface`` took the unrecognised banner,
trailing ``-package`` the no-input banner, no-``Main`` ``-o`` exit 2 +
driver usage, bad ``-odir`` masked behind pipeline discovery, and
``Main`` trailing value flags bannered as unknown flags. Stock GHC
9.14.1 (probed) answers each with the exact exit-1 line asserted here.
Positive (+): show-iface garbage/empty/dir, no-Main ``-o``,
``-hidir``/``-stubdir`` bad paths, ``Main --help``, ``-Werror`` riding
verbatim. Negative (-): unknown flags, ``--timeout``, missing
operands, and ``-package``-first ordering keep their lanes."""
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler"
BUILT = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
TRAILER = "Usage: For basic information, try the `--help' option.\n"
BANNER = "usage: jvm-unknown-java25-ghc-java"
FILES = {"Foo.hs": "module Foo where\nx = 1\n", "Bar.hs": "module Bar where\ny = 2\n",
         "Main.hs": "module Main where\nmain = putStrLn \"hi\"\n",
         "Warn.hs": "module Warn where\nf :: Bool -> Int\nf True = 1\n",
         "afile": "", "four.hi": "abcd", "empty.hi": ""}
E95379 = ("<no location info>: error: [GHC-95379]\n"
          "    Output was redirected with -o, but no output will be generated.\n"
          "    There is no module named \u2018Main\u2019.\n\n")
NOTDIR = ": getModificationTime:getFileStatus: inappropriate type (Not a directory)\n"
MISS = "ghc: on the commandline: missing argument for flag: {}\n"


class BannerParityTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        find_banned_git_log_s(__file__)
        if not shutil.which("javac") or not all((b / "ghcjvm").is_dir() for b in BUILT):
            raise unittest.SkipTest("javac or built compiler classes unavailable")
        classes = cached_javac([SRC / "SourceDriver.java", SRC / "Main.java"], classpath=BUILT)
        cls.cp = ":".join([str(classes), *[str(b) for b in BUILT]])
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}

    def _run(self, main, argv):
        with tempfile.TemporaryDirectory() as tmp:
            for name, text in FILES.items():
                Path(tmp, name).write_text(text, encoding="utf-8")
            Path(tmp, "adir").mkdir()
            return subprocess.run(["java", "-cp", self.cp, f"ghcjvm.compiler.{main}", *argv],
                                  cwd=tmp, capture_output=True, text=True, timeout=120,
                                  env=self.env)

    def _exact(self, argv, rc, out, err, main="SourceDriver"):
        proc = self._run(main, argv)
        self.assertEqual((rc, out, err), (proc.returncode, proc.stdout, proc.stderr))

    def _banner(self, argv, first):
        # Exact stderr equality also proves the driver banner is absent.
        self._exact(argv, 1, "", first + TRAILER)

    def test_regression_pre_fix_answers(self):
        self._banner(["--show-iface"], MISS.format("--show-iface"))
        self._exact(["--show-iface", "missing.hi"], 1, "",
                    "missing.hi: withBinaryFile: does not exist (No such file or directory)\n")
        self._banner(["-package"], MISS.format("-package"))
        self._banner(["-odir="], MISS.format("-odir="))
        self._exact(["Foo.hs", "Bar.hs", "-o", "out"], 1, "", E95379)
        self._exact(["-c", "-odir", "afile/sub", "Foo.hs"], 1, "", "afile/sub/Foo.o" + NOTDIR)

    def test_positive_show_iface_and_no_main(self):
        self._exact(["--show-iface", "four.hi"], 1,
                    "Magic: Wanted 33214052,\n       got    1633837924\n",
                    "magic number mismatch: old/corrupt interface file?"
                    " (wanted 33214052, got 1633837924)\n")
        self._exact(["--show-iface=empty.hi"], 1, "", "Data.Binary.getPrim: end of file\n")
        self._exact(["--show-iface", "adir"], 1, "",
                    "adir: withBinaryFile: inappropriate type (is a directory)\n")
        self._exact(["Foo.hs", "-o", "out"], 1, "", E95379)

    def test_positive_bad_output_dirs(self):
        for argv, expected in (
                (["-c", "-hidir", "afile/sub", "Foo.hs"], "afile/sub/Foo.hi" + NOTDIR),
                (["-c", "-odir", "afile", "Foo.hs"], "afile/Foo.o" + NOTDIR),
                (["-c", "-stubdir", "afile/sub", "Foo.hs"],
                 "afile/sub: createDirectory: inappropriate type (Not a directory)\n"),
                (["-c", "-stubdir", "afile", "Foo.hs"],
                 "afile: createDirectory: already exists (File exists)\n")):
            with self.subTest(argv=argv):
                self._exact(argv, 1, "", expected)

    def test_positive_unblocked_lanes_reach_pipeline(self):
        # Creatable -odir, real Main with -o, and -Werror promotion keep
        # their lanes (pipeline refusal here; frontend decides installed).
        for argv in (["-c", "-odir", "newdir/sub", "Foo.hs"], ["Main.hs", "-o", "out"],
                     ["-c", "-Werror", "-Wall", "Warn.hs"],
                     ["-c", "-Werror=incomplete-patterns", "Warn.hs"]):
            with self.subTest(argv=argv):
                proc = self._run("SourceDriver", argv)
                self.assertEqual(proc.returncode, 1, proc.stderr)
                self.assertIn("resource discovery", proc.stderr)
                self.assertNotIn("unrecognised flag", proc.stderr)
                self.assertNotIn("GHC-95379", proc.stderr)
                self.assertNotIn("getModificationTime", proc.stderr)

    def test_positive_main_help_and_trailing_values(self):
        proc = self._run("Main", ["--help"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(proc.stdout.startswith("usage: ghcjvm.compiler.Main"), proc.stdout)
        self.assertEqual(proc.stderr, "")
        for argv, hint in ((["--jar"], "--jar needs a file"),
                           (["--jar", "out.jar", "Doc.jstg.json", "--ref-doc"],
                            "--ref-doc needs a file")):
            with self.subTest(argv=argv):
                proc = self._run("Main", argv)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("ghc-jvm-compiler: " + hint, proc.stderr)
                self.assertNotIn("unrecognised flag", proc.stderr)

    def test_negative_owned_lanes_unchanged(self):
        self._exact(["--frobnicate"], 1, "", "ghc: unrecognised flag: --frobnicate\n\n" + TRAILER)
        proc = self._run("SourceDriver", ["--timeout"])
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("missing value for --timeout", proc.stderr)
        self.assertIn(BANNER, proc.stderr)
        proc = self._run("SourceDriver", ["Nope.hs"])
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn("need one existing .hs file, got: Nope.hs", proc.stderr)
        # Empty =-joined value consumes the next token like GHC (no
        # input survives); -package keeps the frontend's ordering.
        self._exact(["-odir=", "Foo.hs"], 1, "", "ghc: no input files\n" + TRAILER)
        proc = self._run("SourceDriver",
                         ["-package", "missing", "-c", "-odir", "afile/sub", "Foo.hs"])
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertIn("resource discovery", proc.stderr)
        self.assertNotIn("getModificationTime", proc.stderr)
        self._exact(["-Werror"], 1, "", "ghc: unrecognised flag: -Werror\n\n" + TRAILER,
                    main="Main")


if __name__ == "__main__":
    unittest.main()
