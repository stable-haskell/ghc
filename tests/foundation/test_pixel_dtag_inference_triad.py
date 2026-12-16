#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: ``-dtag-inference-checks`` passthrough.

Regression: ``th/should_compile:T24870`` (probe914 smoke junit) died
rc=2 at the adapter seam with ``unsupported compiler flag
'-dtag-inference-checks'; not dropped or translated``.  The flag is
an ordinary ``make_ord_flag`` NoArg in pinned Session.hs (beside
``-dcmm-lint``), consumed only by the StgToCmm config
(``stgToCmmDoTagCheck``): the pinned frontend validates it loudly on
every lane, the qualified lane runs the check for real pre-Cmm, and
the production capture session (pre-Cmm by INV-COMP-001) accepts it
without changing the JSTG handoff.  No local negative assertion pins
its refusal.

Sibling smoke failures intentionally NOT fixed here: T24264's
``-ddump-cmm-from-stg`` is pinned refused at the production door
(no Cmm phase in the capture session; dumpmore113/flags128), and
fat011's ``-fprefer-byte-code`` switches Downsweep TH-dependency
mode upstream (``Opt_UseBytecodeRatherThanObjects``) beside a final
byte-code mode the JVM door honestly refuses -- neither is
demonstrably inert, so both refusals stand unchanged.

Positive (+): exact token rides verbatim, repeated and ordered, on
adapter, production -c/link/-fno-code lanes, JarMain forward list
and GhcdMain ``frontendFlag``.  Negative (-): payloads and near
misses refuse fail-closed at both Python doors.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
FLAG = "-dtag-inference-checks"
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]

class DtagInferenceTriad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="dtag-")
        self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    def test_regression_t24870_shape(self):
        # th/should_compile:T24870 multimod shape: module roots,
        # flag after the roots, -v0 sibling, --make lane.
        got = ad.compile_arguments(
            ["--make", "Def", "Use", FLAG, "-v0"])
        self.assertIn(FLAG, got)
        got = argv_mod.production_argv(["-c", "Main.hs", FLAG], self.boot)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", "Main.hs", FLAG])
    def test_positive_verbatim_repeated_ordered_all_lanes(self):
        self.assertEqual(
            argv_mod.production_argv(
                ["-c", FLAG, "Main.hs", FLAG], self.boot)[5:],
            ["-c", FLAG, "Main.hs", FLAG])
        self.assertEqual(
            argv_mod.production_argv(
                [FLAG, "Main.hs", "-o", "app.jar"], self.boot)[5:],
            ["--entry", "main", FLAG, "Main.hs", "-o", "app.jar"])
        self.assertEqual(
            argv_mod.production_argv(
                ["-fno-code", FLAG, "Main.hs"], self.boot)[5:],
            ["-c", "-fno-code", FLAG, "Main.hs"])
        got = ad.compile_arguments(["-c", "M.hs", FLAG, FLAG])
        self.assertEqual(got.count(FLAG), 2)
    def test_positive_all_doors_mirror_exact_token(self):
        self.assertIn(FLAG, ad._LINT_FLAGS)
        self.assertIn(FLAG, argv_mod._FRONTEND_F)
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        door = ghcd[ghcd.index("frontendFlag a ="):]
        self.assertIn(f'"{FLAG}"', door.split("#else")[0])
        jar = (ROOT / "native-hs/native-cli/JarMain.hs").read_text()
        fwd = jar[jar.index("testsuiteForwardFlags =\n"):]
        self.assertIn(f'"{FLAG}"', fwd.split("\n  ]")[0])
    def test_negative_payloads_near_misses_refuse_both_doors(self):
        for tok in (FLAG + "=1", FLAG + "=true", "-dtag-inference-check",
                    "-dtag-inference-checksx", "-dtag-inference",
                    "-dtag-inference-checks1"):
            with self.subTest(tok=tok):
                with self.assertRaises(ad.AdapterError):
                    ad.compile_arguments(["-c", "M.hs", tok])
                with self.assertRaises(ValueError):
                    argv_mod.production_argv(["-c", "Main.hs", tok], self.boot)

if __name__ == "__main__":
    unittest.main()
