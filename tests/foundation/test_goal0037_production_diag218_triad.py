#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 diag218 triad: frontend-only spellings refused by the
production door in args217 ride verbatim, in argv order, to
GhcdMain ``frontendFlag`` and the pinned GHC 9.14.1 parser.

Regression: ``deriving:T20371`` (-dppr-debug), ``hiefile:T24493``
(-ddump-hie), ``driver:T11763`` (-fno-version-macros), ``driver:T22048``
(-fomit-interface-pragmas) + ``simplCore:T22272``
(-fno-omit-interface-pragmas), ``simplCore:OpaqueNoStrictArgWW``
(-fworker-wrapper-cbv), ``simplCore:T20894`` (-ddebug-output),
``typecheck:ErrorIndexLinks`` (-fprint-error-index-links=always),
``warnings:CaretDiagnostics1`` (-ferror-spans), ``driver:inline-check``
+ ``simplCore:T22317`` (-dinline-check foo/m), ``driver:T9776``
(-drule-check) were refused by ``production_argv``.
Positive (+): exact spellings and SepArg pairs (pinned CmdLine
``SepArg``: bare token consumes the next argv token only) ride
verbatim on compile-only, link, -fno-code and Backpack lanes.
Negative (-): glued SepArg payloads, missing/dash-led/source-shaped
operands, unevidenced polarities refuse fail-closed, never dropped.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture  # noqa: E402
SIMPLE = ["-dppr-debug", "-ddump-hie", "-fno-version-macros",
          "-fomit-interface-pragmas", "-fno-omit-interface-pragmas",
          "-fworker-wrapper-cbv", "-ddebug-output",
          "-fprint-error-index-links=always", "-ferror-spans"]
INLINE = ["-dinline-check", "foo"]   # driver:inline-check shape
RULE = ["-drule-check", "CheckMe"]   # SepArg pair (T9776 is bare/end)
HELLO = 'module Main where\nmain :: IO ()\nmain = putStrLn "diag218-ok"\n'

class Diag218PureTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv-diag218-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:5], ["--make", "--target=jvm",
                         "--rts-abi=production", "--boot-jar", str(self.boot)])
        return got[5:]
    def single_shot_tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:4], ["--target=jvm", "--rts-abi=production",
                         "--boot-jar", str(self.boot)])
        self.assertNotIn("--make", got)
        return got[4:]
    def test_regression_args217_shapes(self):
        # Bare -c is one-shot: the tail starts after the 4-word prefix.
        for tok in SIMPLE:
            with self.subTest(tok=tok):
                self.assertEqual(self.single_shot_tail(["-c", tok, "Main.hs"]),
                                 ["-c", tok, "Main.hs"])
        self.assertEqual(self.single_shot_tail(["-c", "-O", *INLINE, "-ddebug-output", "Main.hs"]),
                         ["-c", "-O", *INLINE, "-ddebug-output", "Main.hs"])
        self.assertEqual(self.single_shot_tail(["-c", "-O", "-dinline-check", "m", "Main.hs"]),
                         ["-c", "-O", "-dinline-check", "m", "Main.hs"])
    def test_positive_verbatim_repeated_ordered_all_lanes(self):
        flags = [*SIMPLE, *INLINE, *RULE, "-dno-debug-output", "-ddebug-output"]
        self.assertEqual(self.single_shot_tail(["-c", *flags, *flags, "Main.hs"]),
                         ["-c", *flags, *flags, "Main.hs"])
        self.assertEqual(self.tail([*flags, "Main.hs", "-o", "app.jar"]),
                         ["--entry", "main", *flags, "Main.hs", "-o", "app.jar"])
        self.assertEqual(self.tail(["-fno-code", *flags, "Main.hs"]),
                         ["-c", "-fno-code", *flags, "Main.hs"])
        args = ["--backpack", "seeds.bkp", "-outputdir", "seeds.out",
                "-fno-code", *flags]
        self.assertEqual(self.translate(args),
                         ["--backpack", "--target=jvm", "--rts-abi=production",
                          "--boot-jar", str(self.boot), "seeds.bkp", "-outputdir",
                          "seeds.out", "-fno-code", *flags])
    def test_negative_glued_missing_and_unsafe_operands(self):
        bad = ["-dinline-check=foo", "-dinline-checkfoo", "-dinline-check=",
               "-drule-check=foo", "-drule-checkfoo", "-drule-check="]
        for tok in bad:
            with self.subTest(bad=tok), self.assertRaises(ValueError):
                self.translate(["-c", tok, "Main.hs"])
        for args in (["-c", "Main.hs", "-drule-check"],
                     ["-c", "-dinline-check"],
                     ["-c", "-dinline-check", "-O", "Main.hs"],
                     ["-c", "-dinline-check", "Main.hs"],
                     ["-c", "-drule-check", "9bad", "Main.hs"],
                     ["-c", "-drule-check", "a/b", "Main.hs"],
                     ["-c", "-drule-check", "", "Main.hs"],
                     ["-c", "-drule-check", "a b", "Main.hs"],
                     ["-c", "-drule-check", "-foo", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_unevidenced_polarities_and_payloads(self):
        bad = ["-fversion-macros", "-fno-error-spans", "-fno-worker-wrapper-cbv",
               "-fprint-error-index-links=auto", "-dppr-debug=1", "-ddump-hie=1",
               "-ferror-spans=1", "-ddebug-output=1", "-fno-version-macro",
               "-fomit-interface-pragma", "-fworker-wrapper-cb", "-ddump-hi-e"]
        for tok in bad:
            with self.subTest(bad=tok), self.assertRaises(ValueError):
                self.translate(["-c", tok, "Main.hs"])
    def test_negative_no_source_refuses(self):
        for args in (["-ferror-spans"], ["-dinline-check", "foo"],
                     ["-c", *RULE]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

class Diag218InstalledTest(InstalledCompilerFixture):
    def build(self, name, flags, ok=True):
        land = self.workdir(name); (land / "Hello.hs").write_text(HELLO)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main", *flags,
                "Hello.hs", "-o", "app.jar"]
        res = self.compile(self.ghc, args, "app.jar", land, ok=ok)
        return land, res
    def check_runs(self, name, flags):
        land, _res = self.build(name, flags)
        res = self.run_jar(land / "app.jar")
        self.assertEqual((res.returncode, res.stdout), (0, b"diag218-ok\n"), res.stderr[-1500:])
    def test_regression_simple_flags_run(self):
        for i, tok in enumerate(SIMPLE):
            with self.subTest(tok=tok):
                self.check_runs(f"s{i}", [tok])
    def test_positive_pairs_run(self):
        self.check_runs("inline", ["-O", *INLINE, "-ddebug-output"])
        self.check_runs("rule", RULE)
    def test_negative_glued_pair_and_unevidenced_polarity_no_jar(self):
        for name, tok in (("glued", "-dinline-check=foo"), ("pol", "-fversion-macros")):
            with self.subTest(name=name):
                _land, res = self.build(name, [tok], ok=False)
                self.assertIn(b"unknown make flag", res.stderr)
                self.assertIn(tok.encode(), res.stderr)

if __name__ == "__main__":
    unittest.main()
