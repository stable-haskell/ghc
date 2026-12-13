#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 lflags205 triad: -dppr-cols / -dunique-increment /
-dinitial-unique numeric operands ride the production door verbatim,
in argv order, to GhcdMain frontendFlag and the pinned session's
parseDynamicFlags (IntSuffix / Word64Suffix), last-wins as upstream.
Regression: simplCore T23083/T24229a/b (-dppr-cols=99999) and
T11361/T11362/determ004 (unique seeds, both orders) were refused by
production_argv although the adapter forwarded them. Positive (+):
=/joined dppr-cols, signed Int bounds, unsigned Word64 bound,
repeats, link/-fno-code/Backpack lanes, installed jars run.
Negative (-): bare/empty/space/joined-seed forms, signs on the
Word64 seed, overflow and very-long-digit payloads, non-decimal
forms, and protected -fppr-cols=1000 fail closed, never dropped.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
SEEDS_A = ["-dunique-increment=-1", "-dinitial-unique=16777215"]  # T11361/2
SEEDS_B = ["-dinitial-unique=8388608", "-dunique-increment=-1"]   # determ004
WIDTH = "-dppr-cols=99999"                                       # T23083
INT_MAX, INT_MIN_MAG = "9223372036854775807", "9223372036854775808"
WORD64_MAX = "18446744073709551615"
HELLO = 'module Main where\nmain :: IO ()\nmain = putStrLn "lflags205-ok"\n'

class Lflags205PureTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv-lflags205-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def test_regression_upstream_shapes(self):
        for args in (["-c", WIDTH, "Main.hs"],
                     ["-c", *SEEDS_A, "Main.hs"],
                     ["-c", *SEEDS_B, "Main.hs"]):
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], args)
    def test_positive_verbatim_bounds_repeats_and_lanes(self):
        good = [WIDTH, "-dppr-cols200", "-dppr-cols+200", "-dppr-cols-1",
                "-dppr-cols=00080", "-dppr-cols=" + "0" * 50 + "1",
                f"-dppr-cols={INT_MAX}", f"-dppr-cols=-{INT_MIN_MAG}",
                f"-dunique-increment={INT_MAX}",
                f"-dunique-increment=-{INT_MAX}",
                f"-dinitial-unique={WORD64_MAX}", "-dinitial-unique=0",
                "-dunique-increment=+7", "-dunique-increment=-0003"]
        flags = [*SEEDS_A, *good, *SEEDS_B, *good]
        self.assertEqual(self.translate(["-c", *flags, "Main.hs"])[5:],
                         ["-c", *flags, "Main.hs"])
        self.assertEqual(self.translate([*SEEDS_A, "Main.hs", "-o", "app.jar"])[5:],
                         ["--entry", "main", *SEEDS_A, "Main.hs", "-o", "app.jar"])
        self.assertEqual(self.translate(["-fno-code", WIDTH, *SEEDS_B, "Main.hs"])[5:],
                         ["-c", "-fno-code", WIDTH, *SEEDS_B, "Main.hs"])
        args = ["--backpack", "seeds.bkp", "-outputdir", "seeds.out",
                "-fno-code", WIDTH, *SEEDS_A]
        self.assertEqual(self.translate(args),
                         ["--backpack", "--target=jvm", "--rts-abi=production",
                          "--boot-jar", str(self.boot), "seeds.bkp", "-outputdir",
                          "seeds.out", "-fno-code", WIDTH, *SEEDS_A])
    def test_negative_forms_signs_and_protected_refuse(self):
        bad = ["-dppr-cols", "-dppr-cols=", "-dppr-cols=+", "-dppr-cols=0x10",
               "-dppr-cols=1_0", "-dppr-cols=1.0", "-dppr-cols==200",
               "-dppr-cols=--1", "-dppr-cols= 200", "-dppr-cols=200 ",
               "-dppr-cols=200\n", "-dppr-colsx", "-dppr-col=200",
               "-dunique-increment", "-dunique-increment=", "-dunique-increment1",
               "-dunique-increment-1", "-dunique-increment=x",
               "-dunique-increment=0", "-dunique-increment=-0",
               "-dunique-increment=72057594037927936",
               "-dunique-increment=2", f"-dunique-increment=-{INT_MIN_MAG}",
               "-dinitial-unique", "-dinitial-unique=", "-dinitial-unique5",
               "-dinitial-unique=-1", "-dinitial-unique=+1", "-dinitial-unique=-0",
               "-dinitial-unique=16777215x",
               # Protected negative (case194) and out-of-scope neighbours.
               "-fppr-cols=1000", "-fno-dppr-cols", "-dppr-user-length=100"]
        for tok in bad:
            with self.subTest(bad=tok), self.assertRaises(ValueError):
                self.translate(["-c", tok, "Main.hs"])
        with self.assertRaises(ValueError):  # no space form for IntSuffix
            self.translate(["-c", "-dppr-cols", "200", "Main.hs"])
    def test_negative_overflow_and_very_long_digits_refuse(self):
        bad = [f"-dppr-cols={INT_MIN_MAG}", f"-dppr-cols=+{INT_MIN_MAG}",
               f"-dppr-cols=-{INT_MIN_MAG}9", f"-dunique-increment={INT_MIN_MAG}",
               f"-dunique-increment=-9223372036854775809",
               f"-dinitial-unique={int(WORD64_MAX) + 1}",
               "-dppr-cols=" + "9" * 5000,
               "-dppr-cols=" + "0" * 5000 + INT_MIN_MAG,
               "-dinitial-unique=" + "9" * 5000]
        for tok in bad:
            with self.subTest(bad=tok[:40]), self.assertRaises(ValueError):
                self.translate(["-c", tok, "Main.hs"])
    def test_negative_no_source_refuses(self):
        for args in (["-dppr-cols=200"], ["-c", *SEEDS_A]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

class Lflags205InstalledTest(InstalledCompilerFixture):
    def build(self, name, flags, ok=True):
        land = self.workdir(name); (land / "Hello.hs").write_text(HELLO)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main", *flags,
                "Hello.hs", "-o", "app.jar"]
        res = self.compile(self.ghc, args, "app.jar", land, ok=ok)
        return land, res
    def test_regression_seeds_shape_runs(self):
        land, _res = self.build("seeds", SEEDS_A)
        res = self.run_jar(land / "app.jar")
        self.assertEqual((res.returncode, res.stdout), (0, b"lflags205-ok\n"), res.stderr[-1500:])
    def test_positive_width_and_reversed_seeds_run(self):
        for name, flags in (("width", [WIDTH]), ("widthjoined", ["-dppr-cols200"]),
                            ("seedsrev", SEEDS_B)):
            with self.subTest(name=name):
                land, _res = self.build(name, flags)
                res = self.run_jar(land / "app.jar")
                self.assertEqual((res.returncode, res.stdout), (0, b"lflags205-ok\n"), res.stderr[-1500:])
    def test_negative_overflow_and_protected_refused_no_jar(self):
        for name, tok in (("over", f"-dinitial-unique={int(WORD64_MAX) + 1}"),
                          ("pprneg", "-fppr-cols=1000"),
                          ("repeat", "-dunique-increment=0")):
            with self.subTest(name=name):
                _land, res = self.build(name, [tok], ok=False)
                self.assertIn(b"unknown make flag", res.stderr)
                self.assertIn(tok.encode(), res.stderr)

if __name__ == "__main__":
    unittest.main()
