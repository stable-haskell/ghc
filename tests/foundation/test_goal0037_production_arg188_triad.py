#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production argv triad (arg188): hole-fit, deferral and
type-printing toggles forwarded verbatim (in order) to GhcdMain's
frontendFlag whitelist, into the pinned parseDynamicFlags.
Regression: the exact upstream rows below (typecheck holes /
refinement / abstract-refinement / subsumption fits, T9497a/d,
T23176, t22391, T17270b, TypeSkolEscape, ExpandSynsFail1,
T15039c) were refused by production_argv although the adapter
already forwarded them. Positive (+): every exact spelling, the
=<decimal> -frefinement-level-hole-fits width, repeats, link and
Backpack forms ride verbatim. Negative (-): =-payloads on
booleans, unevidenced polarities, near misses, bare/glued/signed/
non-decimal widths, and protected refusals (ghci-only
-fprint-unicode-syntax) fail closed. ``-fno-print-explicit-kinds``
rides verbatim beside ``-fprint-explicit-kinds``; its ``=`` payload
and near-miss spellings refuse.
Via the public production_argv door (plus adapter tables) only.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
BOOLS = ("-funclutter-valid-hole-fits -fsort-by-subsumption-hole-fits "
         "-fno-max-refinement-hole-fits -fabstract-refinement-hole-fits "
         "-fdefer-typed-holes -fno-defer-typed-holes "
         "-fdefer-out-of-scope-variables -fdefer-diagnostics "
         "-fenable-th-splice-warnings -fprint-explicit-runtime-reps "
         "-fprint-expanded-synonyms -fprint-equality-relations "
         "-fno-print-explicit-kinds").split()
NUMERIC = "-frefinement-level-hole-fits=2"

class ProductionArg188Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv-arg188-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_upstream_row_shapes(self):
        shapes = [
            # typecheck holes / holes3 (pinned all.T:393-397,408)
            ["-c", "-fdefer-type-errors", "-fno-max-valid-hole-fits",
             "-funclutter-valid-hole-fits", "Main.hs"],
            # typecheck refinement_hole_fits (all.T:403)
            ["-c", "-fdefer-type-errors", "-fno-max-valid-hole-fits",
             "-fno-max-refinement-hole-fits", NUMERIC, "Main.hs"],
            # typecheck abstract_refinement_hole_fits (all.T:404)
            ["-c", "-fdefer-type-errors", "-fno-max-valid-hole-fits",
             "-fno-max-refinement-hole-fits", NUMERIC,
             "-fabstract-refinement-hole-fits",
             "-funclutter-valid-hole-fits", "Main.hs"],
            # typecheck subsumption_sort_hole_fits (all.T:401)
            ["-c", "-fdefer-type-errors", "-fno-max-valid-hole-fits",
             "-fsort-by-subsumption-hole-fits", "Main.hs"],
            ["-c", "-fdefer-typed-holes", "Main.hs"],          # T9497a
            ["-c", "-fdefer-type-errors", "-fno-defer-typed-holes", "Main.hs"],  # T9497d
            ["-c", "-XPartialTypeSignatures", "-fdefer-out-of-scope-variables", "Main.hs"],  # T23176
            ["-c", "-fdefer-diagnostics", "Main.hs"],          # driver t22391
            ["-c", "-fenable-th-splice-warnings", "Main.hs"],  # th T17270b
            ["-c", "-fprint-explicit-runtime-reps", "Main.hs"],  # TypeSkolEscape
            ["-c", "-fprint-expanded-synonyms", "Main.hs"],    # ExpandSynsFail1
            ["-c", "-fprint-equality-relations", "Main.hs"],   # T15039c
        ]
        for args in shapes:
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], args)
    def test_regression_adapter_mirrors_abstract_and_width(self):
        self.assertIn("-fabstract-refinement-hole-fits",
                      adapter._DIAGNOSTIC_TOGGLES)
        self.assertIsNotNone(adapter._REFINEMENT_LEVEL_RE.fullmatch(NUMERIC))
        self.assertIsNone(adapter._REFINEMENT_LEVEL_RE.fullmatch(
            "-frefinement-level-hole-fits2"))
    def test_positive_verbatim_repeated_ordered_link_and_fnocode(self):
        got = self.translate(["-c", *BOOLS, NUMERIC, *BOOLS, "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", *BOOLS, NUMERIC, *BOOLS, "Main.hs"])
        got = self.translate(["-fdefer-typed-holes", "Main.hs", "-o", "app.jar"])
        self.assertEqual(got[5:], ["--entry", "main", "-fdefer-typed-holes",
                                   "Main.hs", "-o", "app.jar"])
        got = self.translate(["-fno-code", "-fdefer-typed-holes", NUMERIC,
                              "Main.hs"])
        self.assertEqual(got[5:], ["-c", "-fno-code", "-fdefer-typed-holes",
                                   NUMERIC, "Main.hs"])
        for width in ("=0", "=10", "=123456789"):
            with self.subTest(width=width):
                tok = "-frefinement-level-hole-fits" + width
                self.assertEqual(self.translate(["-c", tok, "Main.hs"])[5:],
                                 ["-c", tok, "Main.hs"])
    def test_positive_backpack_form_mirrors_frontend_grammar(self):
        args = ["--backpack", "holes.bkp", "-outputdir", "holes.out",
                "-fno-code", "-fdefer-typed-holes", NUMERIC]
        self.assertEqual(self.translate(args),
                         ["--backpack", "--target=jvm",
                          "--rts-abi=production", "--boot-jar",
                          str(self.boot), "holes.bkp", "-outputdir",
                          "holes.out", "-fno-code", "-fdefer-typed-holes",
                          NUMERIC])
    def test_negative_boolean_illegal_forms_refuse(self):
        bad = ["-funclutter-valid-hole-fits=1", "-fdefer-typed-holes=x",
               "-fprint-expanded-synonyms=", "-fdefer-diagnostics=1",
               "-fno-max-refinement-hole-fits=0",
               "-funclutter-valid-hole-fit", "-fdefer-typed-hole",
               "-fdefer-out-of-scope-variable", "-fprint-explicit-runtime-rep",
               "-fprint-equality-relation", "-fenable-th-splice-warning",
               "-fno-funclutter-valid-hole-fits",
               "-fno-sort-by-subsumption-hole-fits",
               "-fno-abstract-refinement-hole-fits",
               "-fno-defer-out-of-scope-variables", "-fno-defer-diagnostics",
               "-fno-enable-th-splice-warnings",
               "-fno-print-explicit-runtime-reps",
               "-fno-print-expanded-synonyms", "-fno-print-equality-relations",
               # Malformed neighbors of the riding
               # ``-fno-print-explicit-kinds`` spelling.
               "-fno-print-explicit-kinds=1", "-fno-print-explicit-kind",
               "-fno-print-explicit-kindss",
               # Protected refusal stays refused (ghci-only).
               "-fprint-unicode-syntax",
               "-fno-print-unicode-syntax", "-fplugin=Arg188"]
        for tok in bad:
            with self.subTest(bad=tok), self.assertRaises(ValueError):
                self.translate(["-c", tok, "Main.hs"])
    def test_negative_refinement_width_illegal_forms_refuse(self):
        bad = [["-c", "-frefinement-level-hole-fits", "Main.hs"],
               ["-c", "-frefinement-level-hole-fits", "2", "Main.hs"],
               ["-c", "-frefinement-level-hole-fits2", "Main.hs"],
               ["-c", "-frefinement-level-hole-fits=", "Main.hs"],
               ["-c", "-frefinement-level-hole-fits=-1", "Main.hs"],
               ["-c", "-frefinement-level-hole-fits=x", "Main.hs"],
               ["-c", "-frefinement-level-hole-fits=2x", "Main.hs"],
               ["-c", "-frefinement-level-hole-fits==2", "Main.hs"],
               ["-c", "-frefinement-level-hole-fits=2.0", "Main.hs"],
               ["-c", "-frefinement-level-hole-fit=2", "Main.hs"],
               ["-c", "-fno-refinement-level-hole-fits", "Main.hs"],
               ["-c", "-fmax-refinement-hole-fits=2", "Main.hs"],
               ["-c", "-fmax-valid-hole-fits=2", "Main.hs"]]
        for args in bad:
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_no_source_refuses(self):
        for args in (["-fdefer-typed-holes"], ["-c", NUMERIC]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

if __name__ == "__main__":
    unittest.main()
