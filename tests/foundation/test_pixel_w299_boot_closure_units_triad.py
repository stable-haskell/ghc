#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Check the production testsuite closure against the pinned sources.

The three additions must use their exact unit and appear once outside
the boot set. Reject wrong units and detect a missing UTCDiff spec.
T19381 and T19481 require RTS stats. T12494 requires the unsupported
unsetenv wrapper. All three remain open in the upstream suite.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from collections import Counter
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402

BOOT = [l.strip() for l in (ROOT / "scripts/production_boot_modules.txt")
        .read_text(encoding="utf-8").splitlines() if l.strip()]
REQUIRED = [
    ("ghc-internal", "GHC.Internal.ResponseFile"),
    ("ghc-experimental-9.1400.0", "GHC.Stack.Annotation.Experimental"),
    ("time-1.15", "Data.Time.Clock.Internal.UTCDiff"),
]
REGRESSION_CASES = {
    "T13896": ("GHC.Internal.ResponseFile",),
    "T24265": ("GHC.Internal.ResponseFile",),
    "ann_frame001": ("GHC.Stack.Annotation.Experimental",),
    "ThreadDelay001": ("Data.Time.Clock.Internal.UTCDiff",),
}
# Closures deliberately not in this increment (see module docstring).
# wave30 supersedes the TH/parsec part: template-haskell and parsec now
# ship real closure specs (test_closure_wave30_th_parsec_leaves_triad),
# so those modules left DROPPED. The pinned GHCi data modules now use
# the real ghc-boot SizedSeq. The exact 22-module ghc-9.14
# compiler subset (incl. GHC.Data.FastString) is now spec'd as an
# in-tree batch; the remaining compiler internals stay excluded.
# GHC.Settings.Config supplies its own cProjectName binding.
# ZonedTime now supplies `$fShowUTCTime`
# (ThreadDelay001), so its chain now ships closure specs (see
# test_closure_zoned_time_triad).
DROPPED = [
    "GHC.Iface.Ext.Types", "GHC.Parser.Errors.Basic",
    "Data.Time.Format.Parse",
]
GHC_COMPILER_MODULES = {
    "GHC.SysTools.Ar", "GHC.Data.FastMutInt", "GHC.Data.FastString",
    "GHC.Data.StringBuffer", "GHC.Utils.Misc", "GHC.Utils.Panic.Plain",
    "GHC.Utils.BufHandle", "GHC.Utils.Ppr",
    "GHC.Data.Strict", "GHC.Types.SrcLoc",
    "GHC.Settings.Config",
    "GHC.Parser.CharClass",
    "GHC.Parser.Errors.Types",
    "GHC.Parser.String",
    "GHC.Cmm.Dataflow.Label",
    "GHC.Cmm.Dataflow.Graph",
    "GHC.Cmm.Dataflow.Block",
    "GHC.Cmm.Dataflow",
    "GHC.Data.Word64Map.Internal",
    "GHC.Data.Word64Map.Strict.Internal",
    "GHC.Data.Word64Set.Internal",
    "GHC.Utils.Containers.Internal.BitUtil",
}
# ghc-boot census: four baseline rows plus the planned pair.
GHC_BOOT_MODULES = {
    "GHC.Utils.Encoding", "GHC.Utils.Encoding.UTF8", "GHC.Serialized",
    "GHC.Data.SizedSeq", "GHC.Version", "PackageInfo_ghc_boot",
}
GHC_BOOT_ROWS = {
    ("ghc-boot-9.14_GHC.Utils.Encoding.jstg.json", "ghc-boot-9.14",
     "libraries/ghc-boot", "GHC.Utils.Encoding"),
    ("ghc-boot-9.14_GHC.Utils.Encoding.UTF8.jstg.json", "ghc-boot-9.14",
     "libraries/ghc-boot", "GHC.Utils.Encoding.UTF8"),
    ("ghc-boot-9.14_GHC.Serialized.jstg.json", "ghc-boot-9.14",
     "libraries/ghc-boot", "GHC.Serialized"),
    ("ghc-boot-9.14_GHC.Data.SizedSeq.jstg.json", "ghc-boot-9.14",
     "libraries/ghc-boot", "GHC.Data.SizedSeq"),
    ("ghc-boot-9.14_GHC.Version.jstg.json", "ghc-boot-9.14",
     "libraries/ghc-boot", "GHC.Version"),
    ("ghc-boot-9.14_PackageInfo_ghc_boot.jstg.json", "ghc-boot-9.14",
     "libraries/ghc-boot", "PackageInfo_ghc_boot"),
}


def spec_rows(unit, module):
    return [s for s in closure.CLOSURE_SPECS if s[1] == unit and s[3] == module]


class PixelW299BootClosureUnitsTriad(unittest.TestCase):
    def test_regression_named_pixel_cases_resolve(self):
        specced = Counter((s[1], s[3]) for s in closure.CLOSURE_SPECS)
        for case, modules in REGRESSION_CASES.items():
            for module in modules:
                hits = [u for (u, m) in specced if m == module]
                self.assertTrue(hits, f"{case}: {module} has no closure spec")
                self.assertEqual(len(hits), 1, f"{case}: {module} in {hits}")

    def test_positive_required_specs_unique_expected_and_sourced(self):
        self.assertEqual(len(BOOT), 207)
        self.assertEqual(BOOT, sorted(BOOT))
        expected = closure.expected_unified_docs(set(BOOT))
        self.assertIn("ghc-boot-9.14_GHC.Version.jstg.json", expected)
        self.assertIn("ghc-boot-9.14_PackageInfo_ghc_boot.jstg.json",
                      expected)
        with tempfile.TemporaryDirectory(prefix="w299-tarballs-") as td:
            roots = {}
            for unit, module in REQUIRED:
                rows = spec_rows(unit, module)
                self.assertEqual(len(rows), 1, f"{unit} {module}: {rows}")
                self.assertIn(rows[0][0], expected, f"{module} not expected")
                stem = module.replace(".", "/")
                if unit in closure.OOT_TARBALLS:
                    if unit not in roots:
                        roots[unit] = closure._oot_tarball_root(unit, Path(td))
                    self.assertIsNotNone(roots[unit], unit)
                    src = closure._oot_module_source(roots[unit], unit, module)
                else:
                    base = closure.PINNED_SOURCE / rows[0][2]
                    src = next((base / (stem + ext) for ext in (".hs", ".hsc")
                                if (base / (stem + ext)).is_file()), None)
                    if src is None and unit == "ghc-internal":
                        recipe = closure._ghc_internal_recipe()
                        gen = Path(recipe["gen_build"]) / (stem + ".hs") if recipe else None
                        src = gen if gen and gen.is_file() else None
                self.assertIsNotNone(src, f"{unit} {module}: no pinned source")

    def test_negative_dropped_closures_and_misshapen_specs_refuse(self):
        specced_mods = {s[3] for s in closure.CLOSURE_SPECS} | set(BOOT)
        for module in DROPPED:
            self.assertNotIn(module, specced_mods)
        self.assertIn("ghc-9.14", closure.IN_TREE_BATCH_UNITS)
        self.assertIn("ghci-9.14", closure.IN_TREE_BATCH_UNITS)
        # Exactly the 22 compiler rows (all compiler/ rooted) and
        # exactly the six ghc-boot rows.
        self.assertEqual(
            {(u, r, m) for _, u, r, m in closure.CLOSURE_SPECS
             if u == "ghc-9.14"},
            {("ghc-9.14", "compiler", m) for m in GHC_COMPILER_MODULES})
        self.assertEqual(
            {m for _, u, _, m in closure.CLOSURE_SPECS
             if u == "ghc-boot-9.14"}, GHC_BOOT_MODULES)
        self.assertEqual(
            {s for s in closure.CLOSURE_SPECS if s[1] == "ghc-boot-9.14"},
            GHC_BOOT_ROWS)
        # Refuse generated bindings outside the exact compiler slice.
        self.assertEqual(
            closure.SLICED_CLOSURE_SEEDS["GHC.Settings.Config"],
            frozenset({"cProjectName"}))
        misplaced = ("ghc-boot-9.14_GHC.Settings.Config.jstg.json",
                     "ghc-boot-9.14", "libraries/ghc-boot", "GHC.Settings.Config")
        self.assertEqual(closure.deferred_closure_offenders([misplaced]), [misplaced])
        self.assertCountEqual(
            [(unit, root, mod) for _, unit, root, mod in closure.CLOSURE_SPECS
             if unit.startswith("ghci-") or mod.startswith("GHCi.")
             or mod == "GHC.Data.SizedSeq"],
            [("ghci-9.14", "libraries/ghci", "GHCi." + leaf) for leaf in
             ("RemoteTypes", "BreakArray", "ResolvedBCO", "BinaryArray")]
            + [("ghc-boot-9.14", "libraries/ghc-boot", "GHC.Data.SizedSeq")])
        # A source under a different unit cannot satisfy the import.
        self.assertEqual(spec_rows("base-4.22.0.0", "GHC.Internal.ResponseFile"), [])
        # Duplicate rows are detectable (uniqueness gate above is real).
        dup = closure.CLOSURE_SPECS + [closure.CLOSURE_SPECS[0]]
        counts = Counter((s[1], s[3]) for s in dup)
        self.assertTrue(any(v > 1 for v in counts.values()))
        # Dropping UTCDiff drops it from the expected unified set.
        saved = closure.CLOSURE_SPECS
        try:
            closure.CLOSURE_SPECS = [s for s in saved
                                     if s[3] != "Data.Time.Clock.Internal.UTCDiff"]
            expected = closure.expected_unified_docs(set(BOOT))
            self.assertFalse(any("UTCDiff" in e for e in expected))
        finally:
            closure.CLOSURE_SPECS = saved


if __name__ == "__main__":
    unittest.main()
