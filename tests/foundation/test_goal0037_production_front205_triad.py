#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 front205 triad: pinned-frontend no-operand flags ride the
production door verbatim, in argv order, to GhcdMain ``frontendFlag``
and into the pinned GHC 9.14.1 ``parseDynamicFlags`` (Session.hs
``flagSpec``/``make_ord_flag`` spellings the adapter already forwards).

Regression: ``codeGen/should_run:CheckBoundsOK``
(``-fcheck-prim-bounds -funoptimized-core-for-interpreter -O``) and
13 ``-cpp`` IO/base + parser rows were refused by ``production_argv``
(``unsupported flag for the production --make door``), as were
``-dlint`` /
``-dlinear-core-lint`` / ``-dkeep-comments`` / ``-dsuppress-ticks`` /
``-dsuppress-idinfo`` / ``-funbox-strict-fields`` /
``-fspecialise-aggressively`` / ``-fno-full-laziness`` /
``-fexpose-all-unfoldings`` / ``-fno-worker-wrapper`` /
``-fpedantic-bottoms`` / ``-floopification`` rows in args205.
Positive (+): every exact spelling, repeated and order-preserved on
compile-only, link and ``-fno-code`` lanes; installed-compiler
CheckBoundsOK shape and genuine ``-cpp`` preprocessing (a ``#define``
only the frontend Cpp phase can consume) produce running jars.
``-ffull-laziness`` rides verbatim too: the Pixel
``T23491a(normal)`` refusal (``unsupported compiler flag
'-ffull-laziness'; not dropped or translated``) is now evidenced by
the pinned ``flagSpec "full-laziness"`` entry (Session.hs
``Opt_FullLaziness``), so this door
forwards it to the pinned frontend ``parseDynamicFlags`` exactly
like its already-riding reverse ``-fno-full-laziness``.
Negative (-): payloads, near misses and adapter-unevidenced
polarities refuse fail-closed with no jar.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
FLAGS = ("-cpp -funoptimized-core-for-interpreter "
         "-dlint -dlinear-core-lint -dkeep-comments -dsuppress-ticks "
         "-dsuppress-idinfo -funbox-strict-fields -fspecialise-aggressively "
         "-fno-full-laziness -fexpose-all-unfoldings -fno-worker-wrapper "
         "-fpedantic-bottoms -floopification").split()
BOUNDS = ["-fcheck-prim-bounds", "-funoptimized-core-for-interpreter", "-O"]
HELLO = 'module Main where\nmain :: IO ()\nmain = putStrLn "bounds-ok"\n'
CPP_SRC = ('#define ANSWER 42\nmodule Main where\n'
           'main :: IO ()\nmain = putStrLn ("cpp-" ++ show ANSWER)\n')

class Front205ArgvTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv-front205-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def single_shot_tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:4], PREFIX[1:] + [str(self.boot)])
        self.assertNotIn("--make", got)
        return got[4:]
    def tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        return got[5:]
    def test_regression_checkboundsok_and_cpp_shapes(self):
        # codeGen/should_run:CheckBoundsOK (pinned all.T:229), link lane.
        got = self.translate([*BOUNDS, "Main.hs", "-o", "app.jar"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["--entry", "main", *BOUNDS, "Main.hs", "-o", "app.jar"])
        # Parser/base -cpp rows: compile-only and link spellings.
        self.assertEqual(self.single_shot_tail(["-c", "-cpp", "Main.hs"]),
                         ["-c", "-cpp", "Main.hs"])
        self.assertEqual(self.tail(["-cpp", "Main.hs", "-o", "app.jar"]),
                         ["--entry", "main", "-cpp", "Main.hs", "-o", "app.jar"])
    def test_positive_all_front205_verbatim_repeated_ordered(self):
        got = self.translate(["-c", *FLAGS, *FLAGS, "Main.hs"])
        self.assertEqual(got[:4], PREFIX[1:] + [str(self.boot)])
        self.assertEqual(got[4:], ["-c", *FLAGS, *FLAGS, "Main.hs"])
        got = self.translate(["-fcheck-prim-bounds", "-fno-check-prim-bounds",
                              "-fcheck-prim-bounds", *FLAGS, "Main.hs", "-o", "app.jar"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["--entry", "main", "-fcheck-prim-bounds",
                         "-fno-check-prim-bounds", "-fcheck-prim-bounds",
                         *FLAGS, "Main.hs", "-o", "app.jar"])
        got = self.translate(["-fno-code", *FLAGS, "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", "-fno-code", *FLAGS, "Main.hs"])
        # Evidenced -ffull-laziness (Pixel T23491a): verbatim,
        # repeated and ordered beside its riding reverse polarity.
        got = self.translate(["-c", "-ffull-laziness", "-fno-full-laziness",
                              "-ffull-laziness", "Main.hs"])
        self.assertEqual(got[:4], PREFIX[1:] + [str(self.boot)])
        self.assertEqual(got[4:], ["-c", "-ffull-laziness",
                                   "-fno-full-laziness", "-ffull-laziness",
                                   "Main.hs"])
        got = self.translate(["-ffull-laziness", "Main.hs", "-o", "app.jar"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["--entry", "main", "-ffull-laziness",
                                   "Main.hs", "-o", "app.jar"])
    def test_negative_payloads_near_misses_unevidenced_polarities(self):
        bad = ["-cpp=1", "-cp", "-cppx", "-funoptimized-core-for-interpreter=1",
               "-fno-unoptimized-core-for-interpreter", "-fcheck-prim-bounds=1",
               "-fno-loopification", "-floopification=1", "-fworker-wrapper",
               "-ffull-laziness=1", "-ffull-lazines", "-ffull-lazinessx",
               "-fno-full-laziness=1", "-ffull-lazy",
               "-fno-print-explicit-kind", "-dlint=1",
               "-dlin", "-dkeep-comment", "-dsuppress-tick", "-dsuppress-idinf",
               "-funbox-strict-field", "-fspecialise-aggressive",
               "-fpedantic-bottom", "-fexpose-all-unfolding"]
        for tok in bad:
            with self.subTest(bad=tok), self.assertRaises(ValueError):
                self.translate(["-c", tok, "Main.hs"])
    def test_negative_no_source_refuses(self):
        for args in (["-cpp"], ["-c", *BOUNDS]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

class Front205InstalledTest(InstalledCompilerFixture):
    def build(self, name, src, flags, ok=True):
        land = self.workdir(name); (land / "Hello.hs").write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main", *flags,
                "Hello.hs", "-o", "app.jar"]
        res = self.compile(self.ghc, args, "app.jar", land, ok=ok)
        return land, res
    def test_regression_checkboundsok_shape_runs(self):
        land, _res = self.build("bounds", HELLO, BOUNDS)
        res = self.run_jar(land / "app.jar")
        self.assertEqual((res.returncode, res.stdout), (0, b"bounds-ok\n"), res.stderr[-1500:])
    def test_positive_cpp_genuine_preprocessing_runs(self):
        land, _res = self.build("cpp", CPP_SRC, ["-cpp"])
        res = self.run_jar(land / "app.jar")
        self.assertEqual((res.returncode, res.stdout), (0, b"cpp-42\n"), res.stderr[-1500:])
    def test_negative_unevidenced_polarity_refused_no_jar(self):
        _land, res = self.build("badflag", HELLO, ["-fno-loopification"], ok=False)
        self.assertIn(b"unknown make flag", res.stderr)

if __name__ == "__main__":
    unittest.main()
