#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""W303: ghc-9.14 HIE/API and InfoProv/Stats closure disposition.

Regression: pixel reports ``unknown import (ghc-9.14, ...)`` for
HieQueries/HieVdq/HieGadtConSigs/PatTypes/SI35/T11579/T19156/T6016/
determinism001/unboxedsums_unit_tests and ``(ghc-internal,
GHC.Internal.Stats)`` / ``(base, GHC.Stats)``. Positive (+): the
InfoProv facade/defining pair stays spec'd once, canary'd and
source-backed, with its Types dependency boot-covered. Negative (-):
no non-allowlisted ``ghc-9.14`` compiler-library spec (only the
exact 22 modules in the compiler subset are spec'd; the rest
need build-generated CPP includes such as Unique.h, absent
out-of-tree) and no Stats spec (``.hsc`` ccalls
getRTSStatsEnabled are refused by JVM lowering) may enter either
builder; the deferred gate refuses it fail-closed instead of
fabricating stubs. The RTS.Flags facade/defining pair is the sole
planned-lowering addition: exactly its two real rows are spec'd
(+1 base, +1 ghc-internal over the pre-pair census), neither stays
deferred, and Stats stays separately deferred. ``GHC.Settings.Config`` contributes only the
project-name slice from the pinned generated source.
"""
from __future__ import annotations

import sys
import unittest
from collections import Counter
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402
import build_testsuite_closure_jar as jar  # noqa: E402

BOOT = [l.strip() for l in (ROOT / "scripts/production_boot_modules.txt")
        .read_text(encoding="utf-8").splitlines() if l.strip()]
INFOPROV_PAIR = [("base-4.22.0.0", "GHC.InfoProv"),
                 ("ghc-internal", "GHC.Internal.InfoProv")]
STATS_PAIR = [("base-4.22.0.0", "GHC.Stats"),
              ("ghc-internal", "GHC.Internal.Stats")]
FLAGS_PAIR = [("base-4.22.0.0", "GHC.RTS.Flags"),
              ("ghc-internal", "GHC.Internal.RTS.Flags")]
# Exact real rows for the planned-lowering RTS.Flags pair (defining
# module first, facade second, as in CLOSURE_SPECS).
FLAGS_ROWS = {
    ("GHC.Internal.RTS.Flags.jstg.json", "ghc-internal",
     "libraries/ghc-internal/src", "GHC.Internal.RTS.Flags"),
    ("GHC.RTS.Flags.jstg.json", "base-4.22.0.0",
     "libraries/base/src", "GHC.RTS.Flags"),
}
FLAGS_DOCS = {"GHC.Internal.RTS.Flags.jstg.json",
              "GHC.RTS.Flags.jstg.json"}
GHCI_ROWS = [("ghci-9.14", "libraries/ghci", "GHCi." + leaf) for leaf in
             ("RemoteTypes", "BreakArray", "ResolvedBCO", "BinaryArray")]
# Exact ghc-9.14 compiler subset (compiler/, in-tree batch) and the
# exact ghc-boot census: the four baseline rows plus the planned
# GHC.Version / PackageInfo_ghc_boot pair. Literal tuples, not
# derived from the table under test.
GHC_ROWS = {
    ("ghc-9.14_GHC.Settings.Config.jstg.json", "ghc-9.14", "compiler",
     "GHC.Settings.Config"),
    ("ghc-9.14_GHC.Data.FastMutInt.jstg.json", "ghc-9.14", "compiler",
     "GHC.Data.FastMutInt"),
    ("ghc-9.14_GHC.Utils.Panic.Plain.jstg.json", "ghc-9.14", "compiler",
     "GHC.Utils.Panic.Plain"),
    ("ghc-9.14_GHC.Utils.Misc.jstg.json", "ghc-9.14", "compiler",
     "GHC.Utils.Misc"),
    ("ghc-9.14_GHC.Data.FastString.jstg.json", "ghc-9.14", "compiler",
     "GHC.Data.FastString"),
    ("ghc-9.14_GHC.Data.StringBuffer.jstg.json", "ghc-9.14", "compiler",
     "GHC.Data.StringBuffer"),
    ("ghc-9.14_GHC.Utils.BufHandle.jstg.json", "ghc-9.14", "compiler",
     "GHC.Utils.BufHandle"),
    ("ghc-9.14_GHC.Utils.Ppr.jstg.json", "ghc-9.14", "compiler",
     "GHC.Utils.Ppr"),
    ("ghc-9.14_GHC.SysTools.Ar.jstg.json", "ghc-9.14", "compiler",
     "GHC.SysTools.Ar"),
    ("ghc-9.14_GHC.Data.Strict.jstg.json", "ghc-9.14", "compiler",
     "GHC.Data.Strict"),
    ("ghc-9.14_GHC.Types.SrcLoc.jstg.json", "ghc-9.14", "compiler",
     "GHC.Types.SrcLoc"),
    ("ghc-9.14_GHC.Parser.CharClass.jstg.json", "ghc-9.14", "compiler",
     "GHC.Parser.CharClass"),
    ("ghc-9.14_GHC.Parser.Errors.Types.jstg.json", "ghc-9.14", "compiler",
     "GHC.Parser.Errors.Types"),
    ("ghc-9.14_GHC.Parser.String.jstg.json", "ghc-9.14", "compiler",
     "GHC.Parser.String"),
    ("ghc-9.14_GHC.Cmm.Dataflow.Label.jstg.json", "ghc-9.14", "compiler",
     "GHC.Cmm.Dataflow.Label"),
    ("ghc-9.14_GHC.Cmm.Dataflow.Graph.jstg.json", "ghc-9.14", "compiler",
     "GHC.Cmm.Dataflow.Graph"),
    ("ghc-9.14_GHC.Cmm.Dataflow.Block.jstg.json", "ghc-9.14", "compiler",
     "GHC.Cmm.Dataflow.Block"),
    ("ghc-9.14_GHC.Cmm.Dataflow.jstg.json", "ghc-9.14", "compiler",
     "GHC.Cmm.Dataflow"),
    ("ghc-9.14_GHC.Data.Word64Map.Internal.jstg.json", "ghc-9.14", "compiler",
     "GHC.Data.Word64Map.Internal"),
    ("ghc-9.14_GHC.Data.Word64Map.Strict.Internal.jstg.json", "ghc-9.14", "compiler",
     "GHC.Data.Word64Map.Strict.Internal"),
    ("ghc-9.14_GHC.Data.Word64Set.Internal.jstg.json", "ghc-9.14", "compiler",
     "GHC.Data.Word64Set.Internal"),
    ("ghc-9.14_GHC.Utils.Containers.Internal.BitUtil.jstg.json", "ghc-9.14", "compiler",
     "GHC.Utils.Containers.Internal.BitUtil"),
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


def rows_for(unit, module):
    return [s for s in closure.CLOSURE_SPECS if s[1] == unit and s[3] == module]


class PixelW303ClosureHieTriad(unittest.TestCase):
    def test_regression_infoprov_pair_present_once(self):
        for unit, module in INFOPROV_PAIR:
            self.assertEqual(len(rows_for(unit, module)), 1, (unit, module))
        # The wave30 canary trips a stale InfoProv document rebuild.
        self.assertIn(("GHC.Internal.InfoProv.jstg.json",
                       '"name":"whereFrom"'),
                      closure.OOT_REQUIRED_CONTENT["ghc-internal"])
        docs = closure.expected_unified_docs(set(BOOT))
        self.assertIn("GHC.Internal.InfoProv.jstg.json", docs)
        self.assertIn("GHC.InfoProv.jstg.json", docs)

    def test_positive_infoprov_sources_and_boot_types(self):
        self.assertEqual(len(BOOT), 207)
        self.assertIn("GHC.Internal.InfoProv.Types", BOOT)
        pinned = closure.PINNED_SOURCE
        if not pinned.is_dir():
            self.skipTest("pinned GHC source tree absent on this host")
        for rel in ("libraries/ghc-internal/src/GHC/Internal/InfoProv.hs",
                    "libraries/base/src/GHC/InfoProv.hs"):
            self.assertTrue((pinned / rel).is_file(), rel)
        # Named HIE/API tests import compiler/ modules, never ghc-boot
        # leaves: the genuine providers live outside any pure subset.
        for rel in ("compiler/GHC/Types/Name.hs",
                    "compiler/GHC/Data/FastString.hs",
                    "compiler/GHC/Iface/Ext/Types.hs"):
            self.assertTrue((pinned / rel).is_file(), rel)
            self.assertFalse(
                (pinned / "libraries/ghc-boot" / Path(rel).name).is_file(),
                rel)

    def test_positive_no_duplicate_unit_module_rows(self):
        counts = Counter((s[1], s[3]) for s in closure.CLOSURE_SPECS)
        self.assertEqual([k for k, v in counts.items() if v > 1], [])
        self.assertEqual(
            [(u, r, m) for _, u, r, m in closure.CLOSURE_SPECS
             if u == "ghci-9.14" or m.startswith("GHCi.")], GHCI_ROWS)
        self.assertIn(("ghc-boot-9.14", "libraries/ghc-boot",
                       "GHC.Data.SizedSeq"),
                      [(s[1], s[2], s[3]) for s in closure.CLOSURE_SPECS])

    def test_negative_deferred_units_and_modules_refuse(self):
        self.assertEqual(closure.DEFERRED_CLOSURE_UNITS, {"ghc-9.14"})
        self.assertEqual(closure.deferred_closure_offenders(), [])
        self.assertEqual(jar.deferred_closure_offenders(), [])
        # Real ghc-9.14 specs are exactly the 22-module subset,
        # built as one in-tree batch; ghc-boot specs are exactly the
        # four baseline rows plus GHC.Version/PackageInfo_ghc_boot.
        self.assertEqual(
            {s for s in closure.CLOSURE_SPECS if s[1] == "ghc-9.14"},
            GHC_ROWS)
        self.assertIn("ghc-9.14", closure.IN_TREE_BATCH_UNITS)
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
        have = {(s[1], s[3]) for s in closure.CLOSURE_SPECS}
        # Stats stays separately deferred: absent from the spec set
        # and refused by the deferred gate.
        for ident in STATS_PAIR:
            self.assertNotIn(ident, have)
            self.assertIn(ident, closure.DEFERRED_CLOSURE_MODULES)
        # RTS.Flags is no longer deferred: the exact planned pair is
        # spec'd once each and clears the gate.
        for ident in FLAGS_PAIR:
            self.assertIn(ident, have)
            self.assertNotIn(ident, closure.DEFERRED_CLOSURE_MODULES)
            self.assertEqual(len(rows_for(*ident)), 1, ident)
        self.assertEqual(
            {s for s in closure.CLOSURE_SPECS if s[3].endswith("RTS.Flags")},
            FLAGS_ROWS)
        self.assertEqual(closure.deferred_closure_offenders(sorted(FLAGS_ROWS)), [])
        self.assertEqual(jar.deferred_closure_offenders(sorted(FLAGS_ROWS)), [])

    def test_regression_rts_flags_exact_census_increase(self):
        # Regression (pre-fix): this census still asserted the
        # RTS.Flags pair absent/deferred alongside Stats, failing
        # against the real planned-lowering rows. Positive (+): the
        # increase over the pre-pair census is exactly +2 specs
        # (+1 base, +1 ghc-internal) and exactly +2 expected unified
        # docs (505 -> 507 under the 207 boot set); no other row
        # rides the increase, and Stats gains nothing.
        self.assertEqual(len(closure.CLOSURE_SPECS), 511)
        self.assertEqual(
            len([s for s in closure.CLOSURE_SPECS
                 if (s[1], s[3]) not in FLAGS_PAIR]), 509)
        per_unit = Counter(s[1] for s in closure.CLOSURE_SPECS)
        self.assertEqual(per_unit["base-4.22.0.0"], 52)
        self.assertEqual(per_unit["ghc-internal"], 32)
        docs = closure.expected_unified_docs(set(BOOT))
        self.assertEqual(len(docs), 507)
        self.assertEqual(len(docs - FLAGS_DOCS), 505)
        self.assertEqual({d for d in docs if "RTS.Flags" in d}, FLAGS_DOCS)
        self.assertTrue(FLAGS_DOCS <= docs)
        # Freshness marker for the defining document, as for InfoProv.
        self.assertIn(("GHC.Internal.RTS.Flags.jstg.json",
                       '"name":"getGCFlags"'),
                      closure.OOT_REQUIRED_CONTENT["ghc-internal"])
        have = {(s[1], s[3]) for s in closure.CLOSURE_SPECS}
        for ident in STATS_PAIR:
            self.assertNotIn(ident, have)

    def test_negative_synthetic_deferred_specs_flagged(self):
        # Non-allowlisted compiler modules still refuse; the
        # 22-module exemption is by exact name, not by unit.
        fake_ghc = [("ghc-9.14_GHC.Types.Name.jstg.json", "ghc-9.14",
                     "compiler", "GHC.Types.Name")]
        fake_stats = [("GHC.Stats.jstg.json", "base-4.22.0.0",
                       "libraries/base/src", "GHC.Stats"),
                      ("GHC.Internal.Stats.jstg.json", "ghc-internal",
                       "libraries/ghc-internal/src", "GHC.Internal.Stats")]
        for fake in (fake_ghc, fake_stats):
            self.assertEqual(closure.deferred_closure_offenders(fake), fake)
            self.assertEqual(jar.deferred_closure_offenders(fake), fake)
        # A lone Stats facade refuses too: pairing cannot launder it.
        self.assertEqual(
            closure.deferred_closure_offenders(fake_stats[:1]),
            fake_stats[:1])
        # Genuine InfoProv rows are never flagged.
        genuine = [s for s in closure.CLOSURE_SPECS
                   if (s[1], s[3]) in INFOPROV_PAIR]
        self.assertEqual(len(genuine), 2)
        self.assertEqual(closure.deferred_closure_offenders(genuine), [])
        # Genuine allowlisted subset rows are never flagged either.
        self.assertEqual(
            closure.deferred_closure_offenders(sorted(GHC_ROWS)), [])
        self.assertEqual(jar.deferred_closure_offenders(sorted(GHC_ROWS)), [])
        # Genuine RTS.Flags rows are never flagged, but the same
        # modules under the deferred compiler unit still offend.
        genuine_flags = [s for s in closure.CLOSURE_SPECS
                         if (s[1], s[3]) in FLAGS_PAIR]
        self.assertEqual(len(genuine_flags), 2)
        self.assertEqual(closure.deferred_closure_offenders(genuine_flags), [])
        self.assertEqual(jar.deferred_closure_offenders(genuine_flags), [])
        for module in ("GHC.RTS.Flags", "GHC.Internal.RTS.Flags"):
            misplaced = (f"ghc-9.14_{module}.jstg.json", "ghc-9.14",
                         "compiler", module)
            self.assertEqual(
                closure.deferred_closure_offenders([misplaced]), [misplaced])


if __name__ == "__main__":
    unittest.main()
