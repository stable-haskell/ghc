#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave30 closure extension: template-haskell, parsec, missing base leaves.

Regression: baseline pixel refusals named
``unknown import (template-haskell-2.24.0.0, Language.Haskell.TH.Lib/Syntax)``,
``(parsec-3.1.18.0, Text.Parsec.Combinator/Prim)``,
``(ghc-internal, GHC.Internal.InfoProv/System.Environment.Blank)`` and
``(ghc-platform-0.1.0.0, GHC.Platform.ArchOS)`` in the precompiled
archive, because no closure spec/tarball existed for those units.
Positive (+): exact cabal module sets resolve from the pinned sources
(TH in-tree batch incl. vendored filepath other-modules; parsec
tarball-backed src/ batch with cabal_macros CPP; internal leaves via
the generated-first ghc-internal recipe; ArchOS plain Prelude-only).
Negative (-): unknown units/modules resolve to nothing, the
compiler-package (ghc-9.14/ghci) leaves get no shim spec beyond the
exact 22-module ghc-9.14 subset (GHC.Settings.Config supplies
only the project-name slice), stale docs trip the canaries.
Public APIs only; no builds.

Scope note (wave57): ``GHC.Stats``/``GHC.RTS.Flags`` support is
conditional, not blanket-banned. Specs for them (with their
``GHC.Internal.*`` defining modules) may be added when support lands;
this test then requires the facade/defining pair to be present
together and takes no support credit from spec presence alone.
Counts 474 specs / 471 distinct modules / 470 expected unified docs
are current floors: additions are allowed, removals of the actual
new-contract rows below are not. Every other wave30/text addition
is preserved. ``System.Environment.Blank`` stays spec'd here; its
``unsetenv`` lowering is another writer's scope and no credit is
taken for it.

Check the installed producer with the matching GHC and Nix inputs using
python3 scripts/build_testsuite_closure.py --backend-driver exe-ghc.
"""
from __future__ import annotations
import sys
import tempfile
import unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402

TH_UNIT = "template-haskell-2.24.0.0"
TH_EXPOSED = [
    "Language.Haskell.TH", "Language.Haskell.TH.Lib",
    "Language.Haskell.TH.Ppr", "Language.Haskell.TH.PprLib",
    "Language.Haskell.TH.Quote", "Language.Haskell.TH.Syntax",
    "Language.Haskell.TH.LanguageExtensions", "Language.Haskell.TH.CodeDo",
]
TH_VENDORED = ["System.FilePath", "System.FilePath.Posix",
               "System.FilePath.Windows"]
PARSEC_UNIT = "parsec-3.1.18.0"
PARSEC_MODULES = [
    "Text.Parsec", "Text.Parsec.ByteString", "Text.Parsec.ByteString.Lazy",
    "Text.Parsec.Char", "Text.Parsec.Combinator", "Text.Parsec.Error",
    "Text.Parsec.Expr", "Text.Parsec.Language", "Text.Parsec.Perm",
    "Text.Parsec.Pos", "Text.Parsec.Prim", "Text.Parsec.String",
    "Text.Parsec.Text", "Text.Parsec.Text.Lazy", "Text.Parsec.Token",
    "Text.ParserCombinators.Parsec",
    "Text.ParserCombinators.Parsec.Char",
    "Text.ParserCombinators.Parsec.Combinator",
    "Text.ParserCombinators.Parsec.Error",
    "Text.ParserCombinators.Parsec.Expr",
    "Text.ParserCombinators.Parsec.Language",
    "Text.ParserCombinators.Parsec.Perm",
    "Text.ParserCombinators.Parsec.Pos",
    "Text.ParserCombinators.Parsec.Prim",
    "Text.ParserCombinators.Parsec.Token",
]
LEAF_SPECS = {
    ("ghc-internal", "GHC.Internal.InfoProv"),
    ("ghc-internal", "GHC.Internal.System.Environment.Blank"),
    ("base-4.22.0.0", "GHC.InfoProv"),
    ("base-4.22.0.0", "System.Environment.Blank"),
    ("ghc-platform-0.1.0.0", "GHC.Platform.ArchOS"),
}
# Facade/defining-internal pairs. A pair must appear together or not
# at all (Stats/RTS.Flags are absent today and may join as a pair).
LEAF_PAIRS = [
    (("base-4.22.0.0", "GHC.InfoProv"),
     ("ghc-internal", "GHC.Internal.InfoProv")),
    (("base-4.22.0.0", "System.Environment.Blank"),
     ("ghc-internal", "GHC.Internal.System.Environment.Blank")),
    (("base-4.22.0.0", "GHC.Stats"),
     ("ghc-internal", "GHC.Internal.Stats")),
    (("base-4.22.0.0", "GHC.RTS.Flags"),
     ("ghc-internal", "GHC.Internal.RTS.Flags")),
]
# Actual new-contract rows (full tuples) that a count floor must not
# mask by deletion-plus-addition.
NEW_CONTRACT_ROWS = {
    ("template-haskell-2.24.0.0_Language.Haskell.TH.Syntax.jstg.json",
     "template-haskell-2.24.0.0", "libraries/template-haskell",
     "Language.Haskell.TH.Syntax"),
    ("template-haskell-2.24.0.0_System.FilePath.jstg.json",
     "template-haskell-2.24.0.0", "libraries/template-haskell/vendored-filepath",
     "System.FilePath"),
    ("parsec-3.1.18.0_Text.Parsec.Combinator.jstg.json",
     "parsec-3.1.18.0", "libraries/parsec", "Text.Parsec.Combinator"),
    ("ghc-platform-0.1.0.0_GHC.Platform.ArchOS.jstg.json",
     "ghc-platform-0.1.0.0", "libraries/ghc-platform/src",
     "GHC.Platform.ArchOS"),
    ("GHC.Internal.InfoProv.jstg.json", "ghc-internal",
     "libraries/ghc-internal/src", "GHC.Internal.InfoProv"),
    ("text-2.1.3_Data.Text.IO.jstg.json", "text-2.1.3", "libraries/text",
     "Data.Text.IO"),
    ("text-2.1.3_Data.Text.Lazy.IO.jstg.json", "text-2.1.3",
     "libraries/text", "Data.Text.Lazy.IO"),
    ("text-2.1.3_Data.Text.Internal.IO.jstg.json", "text-2.1.3",
     "libraries/text", "Data.Text.Internal.IO"),
}


def pairing_problems(have):
    """Pairs present on exactly one side of facade/defining."""
    return [pair for pair in LEAF_PAIRS if (pair[0] in have) != (pair[1] in have)]


def specs(unit):
    return [s for s in btc.CLOSURE_SPECS if s[1] == unit]


class Wave30ClosureTest(unittest.TestCase):
    def test_regression_th_specs_present_in_tree_batch(self):
        self.assertIn(TH_UNIT, btc.IN_TREE_BATCH_UNITS)
        self.assertTrue(btc._is_batch_unit(TH_UNIT))
        got = {(s[0], s[3]) for s in specs(TH_UNIT)}
        want = {(f"{TH_UNIT}_{m}.jstg.json", m)
                for m in TH_EXPOSED + TH_VENDORED}
        self.assertEqual(got, want)

    def test_positive_th_sources_resolve_pinned(self):
        src_root = btc.PINNED_SOURCE / "libraries/template-haskell"
        for mod in TH_EXPOSED:
            src = btc._in_tree_module_source(TH_UNIT, src_root, mod)
            self.assertIsNotNone(src, mod)
            self.assertTrue(src.is_file(), mod)
        for mod in TH_VENDORED:
            src = btc._in_tree_module_source(TH_UNIT, src_root, mod)
            self.assertIsNotNone(src, mod)
            self.assertTrue(src.is_file(), mod)
            self.assertIn("vendored-filepath", str(src), mod)

    def test_regression_parsec_specs_and_tarball_wiring(self):
        got = {(s[0], s[3]) for s in specs(PARSEC_UNIT)}
        want = {(f"{PARSEC_UNIT}_{m}.jstg.json", m) for m in PARSEC_MODULES}
        self.assertEqual(got, want)
        self.assertEqual(btc.OOT_TARBALLS[PARSEC_UNIT],
                         "parsec-3.1.18.0.tar.gz")
        self.assertEqual(btc.OOT_SRC_SUBDIR.get(PARSEC_UNIT), "src")
        self.assertEqual(btc.OOT_EXTRA_FLAGS.get(PARSEC_UNIT), ["-cpp"])
        self.assertIn(PARSEC_UNIT, btc.OOT_CABAL_MACROS_UNITS)
        self.assertTrue(btc._is_batch_unit(PARSEC_UNIT))
        # Adapter-mirrored guarantee set stays the W269-03 five: parsec
        # rides the closure archive without joining PACKAGE_UNIT_IDS.
        self.assertNotIn("parsec", btc.PACKAGE_UNIT_IDS)

    def test_positive_parsec_tarball_sources(self):
        archive = btc.HACKAGE_TARBALL_DIR / "parsec-3.1.18.0.tar.gz"
        if not archive.is_file():
            self.skipTest("pinned parsec tarball absent on this host")
        with tempfile.TemporaryDirectory(prefix="wave30-parsec-") as td:
            root = btc._oot_tarball_root(PARSEC_UNIT, Path(td))
            self.assertIsNotNone(root)
            for mod in PARSEC_MODULES:
                src = btc._oot_module_source(root, PARSEC_UNIT, mod)
                self.assertIsNotNone(src, mod)
                self.assertTrue(src.is_file(), mod)
                self.assertEqual(src.suffix, ".hs", mod)
                self.assertTrue(
                    str(src).startswith(str(root / "src") + "/"), mod)

    def test_regression_base_leaves_present(self):
        have = {(s[1], s[3]) for s in btc.CLOSURE_SPECS}
        self.assertTrue(LEAF_SPECS <= have, LEAF_SPECS - have)
        rows = {(s[0], s[1], s[2], s[3]) for s in btc.CLOSURE_SPECS}
        self.assertIn(("ghc-platform-0.1.0.0_GHC.Platform.ArchOS.jstg.json",
                       "ghc-platform-0.1.0.0", "libraries/ghc-platform/src",
                       "GHC.Platform.ArchOS"), rows)
        self.assertIn(("GHC.Internal.InfoProv.jstg.json", "ghc-internal",
                       "libraries/ghc-internal/src",
                       "GHC.Internal.InfoProv"), rows)

    def test_positive_leaf_sources_exist(self):
        pinned = btc.PINNED_SOURCE
        plain = [
            "libraries/ghc-internal/src/GHC/Internal/InfoProv.hs",
            "libraries/base/src/GHC/InfoProv.hs",
            "libraries/base/src/System/Environment/Blank.hs",
            "libraries/ghc-platform/src/GHC/Platform/ArchOS.hs",
        ]
        for rel in plain:
            self.assertTrue((pinned / rel).is_file(), rel)
        # .hsc-origin internal leaves ride the generated-first internal
        # recipe (oracle stage2 build .hs), never the pinned .hsc.
        gen = btc._ghc_internal_recipe()
        if gen is None:
            self.skipTest("pinned oracle ghc-internal recipe absent")
        for mod in ("GHC.Internal.System.Environment.Blank",):
            gen_hs = Path(gen["gen_build"]) / (mod.replace(".", "/") + ".hs")
            self.assertTrue(gen_hs.is_file(), mod)

    def test_positive_leaf_pairing_and_conditional_stats_flags(self):
        # Real rows: InfoProv/Blank pairs present on both sides;
        # Stats/RTS.Flags symmetric (both sides together if/when
        # support lands, both absent today). No blanket ban.
        have = {(s[1], s[3]) for s in btc.CLOSURE_SPECS}
        self.assertEqual(pairing_problems(have), [])
        for facade, defining in LEAF_PAIRS[:2]:
            self.assertIn(facade, have)
            self.assertIn(defining, have)

    def test_negative_pairing_synthetic(self):
        # Synthetic only: both-absent and both-present pass for every
        # pair; a lone facade or lone defining spec refuses.
        self.assertEqual(pairing_problems(set()), [])
        for facade, defining in LEAF_PAIRS:
            self.assertEqual(
                pairing_problems({facade, defining}), [], (facade, defining))
            self.assertEqual(
                pairing_problems({facade}), [(facade, defining)])
            self.assertEqual(
                pairing_problems({defining}), [(facade, defining)])

    def test_positive_extension_counts_at_least_floors(self):
        # Floors, not exact counts: 474 specs, 471 distinct modules
        # (TH vendored System.FilePath.* duplicate the filepath unit),
        # 470 expected unified docs after boot/vendored exclusions.
        # Additions (e.g. a paired Stats/RTS.Flags landing) pass;
        # removals are caught by the floors plus the actual-row and
        # per-unit checks elsewhere in this file.
        self.assertGreaterEqual(len(btc.CLOSURE_SPECS), 474)
        self.assertGreaterEqual(len({s[3] for s in btc.CLOSURE_SPECS}), 471)
        docs = btc.expected_unified_docs(
            {"GHC.Internal.Types", "GHC.Internal.CString"})
        self.assertGreaterEqual(len(docs), 470)
        rows = {(s[0], s[1], s[2], s[3]) for s in btc.CLOSURE_SPECS}
        self.assertTrue(NEW_CONTRACT_ROWS <= rows,
                        NEW_CONTRACT_ROWS - rows)
        self.assertIn("GHC.Internal.InfoProv.jstg.json", docs)
        self.assertIn("System.Environment.Blank.jstg.json", docs)
        self.assertIn(
            "template-haskell-2.24.0.0_Language.Haskell.TH.Syntax.jstg.json",
            docs)
        self.assertIn("parsec-3.1.18.0_Text.Parsec.Combinator.jstg.json",
                      docs)
        self.assertIn("ghc-platform-0.1.0.0_GHC.Platform.ArchOS.jstg.json",
                      docs)
        self.assertIn("ghc-boot-9.14_GHC.Version.jstg.json", docs)
        self.assertIn("ghc-boot-9.14_PackageInfo_ghc_boot.jstg.json", docs)
        # Text.IO additions the parsec Text modules import stay spec'd.
        have = {(s[1], s[3]) for s in btc.CLOSURE_SPECS}
        for row in (("text-2.1.3", "Data.Text.IO"),
                    ("text-2.1.3", "Data.Text.Lazy.IO"),
                    ("text-2.1.3", "Data.Text.Internal.IO")):
            self.assertIn(row, have)

    def test_negative_no_ghc_ghci_shim_specs(self):
        units = {s[1] for s in btc.CLOSURE_SPECS}
        # ghc-9.14 carries exactly the 22-module compiler subset;
        # Settings.Config provides only the project-name slice.
        self.assertEqual(
            {s[3] for s in btc.CLOSURE_SPECS if s[1] == "ghc-9.14"},
            {"GHC.SysTools.Ar", "GHC.Data.FastMutInt",
             "GHC.Data.FastString", "GHC.Data.StringBuffer",
             "GHC.Utils.Misc", "GHC.Utils.Panic.Plain",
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
             "GHC.Utils.Containers.Internal.BitUtil"})
        # Refuse generated bindings outside the exact compiler slice.
        self.assertEqual(
            btc.SLICED_CLOSURE_SEEDS["GHC.Settings.Config"],
            frozenset({"cProjectName"}))
        misplaced = ("ghc-boot-9.14_GHC.Settings.Config.jstg.json",
                     "ghc-boot-9.14", "libraries/ghc-boot", "GHC.Settings.Config")
        self.assertEqual(btc.deferred_closure_offenders([misplaced]), [misplaced])
        # ghc-boot-9.14 carries exactly the four baseline rows plus
        # the GHC.Version/PackageInfo_ghc_boot pair that provides
        # Settings.Config's re-exported cProjectVersion (Panic.Plain).
        self.assertEqual(
            {s[3] for s in btc.CLOSURE_SPECS if s[1] == "ghc-boot-9.14"},
            {"GHC.Utils.Encoding", "GHC.Utils.Encoding.UTF8",
             "GHC.Serialized", "GHC.Data.SizedSeq",
             "GHC.Version", "PackageInfo_ghc_boot"})
        boot_rows = {(s[0], s[1], s[2], s[3]) for s in btc.CLOSURE_SPECS}
        for row in (("ghc-boot-9.14_GHC.Version.jstg.json", "ghc-boot-9.14",
                     "libraries/ghc-boot", "GHC.Version"),
                    ("ghc-boot-9.14_PackageInfo_ghc_boot.jstg.json",
                     "ghc-boot-9.14", "libraries/ghc-boot",
                     "PackageInfo_ghc_boot")):
            self.assertIn(row, boot_rows)
        # Only the pinned GHCi data modules are part of the test closure.
        self.assertCountEqual(
            [(root, mod) for _, unit, root, mod in btc.CLOSURE_SPECS
             if unit == "ghci-9.14" or mod.startswith("GHCi.")],
            [("libraries/ghci", "GHCi." + leaf) for leaf in
             ("RemoteTypes", "BreakArray", "ResolvedBCO", "BinaryArray")])
        self.assertIn("ghci-9.14", units)

    def test_negative_unknown_resolution(self):
        with tempfile.TemporaryDirectory(prefix="wave30-neg-") as td:
            root = Path(td)
            self.assertIsNone(
                btc._oot_module_source(root, PARSEC_UNIT, "Text.Parsec.Bogus"))
            self.assertIsNone(
                btc._oot_module_source(root, "bogus-9.9", "Text.Parsec.Prim"))
        src_root = btc.PINNED_SOURCE / "libraries/template-haskell"
        bogus = btc._in_tree_module_source(
            TH_UNIT, src_root, "Language.Haskell.TH.Bogus")
        self.assertFalse(bogus.is_file())

    def test_regression_and_negative_stale_canaries(self):
        with tempfile.TemporaryDirectory(prefix="wave30-canary-") as td:
            stale = btc._stale_batch_units(Path(td))
            self.assertIn(TH_UNIT, stale)
            self.assertIn(PARSEC_UNIT, stale)
            self.assertIn("ghc-platform-0.1.0.0", stale)
            d = Path(td)
            (d / f"{TH_UNIT}_Language.Haskell.TH.Syntax.jstg.json").write_text(
                '{"name":"liftData"}', encoding="utf-8")
            (d / f"{PARSEC_UNIT}_Text.Parsec.Combinator.jstg.json").write_text(
                '{"name":"choice"}', encoding="utf-8")
            (d / f"{PARSEC_UNIT}_Text.Parsec.Prim.jstg.json").write_text(
                '{"name":"$fStreamListmtok"}', encoding="utf-8")
            (d / "ghc-platform-0.1.0.0_GHC.Platform.ArchOS.jstg.json").write_text(
                '{"name":"stringEncodeArch"}', encoding="utf-8")
            stale = btc._stale_batch_units(d)
            self.assertNotIn(TH_UNIT, stale)
            self.assertNotIn(PARSEC_UNIT, stale)
            self.assertNotIn("ghc-platform-0.1.0.0", stale)

    def test_positive_no_duplicate_spec_rows(self):
        for unit in (TH_UNIT, PARSEC_UNIT):
            names = [s[0] for s in specs(unit)]
            self.assertEqual(len(names), len(set(names)), unit)
        pairs = [(s[1], s[3]) for s in btc.CLOSURE_SPECS]
        self.assertEqual(len(pairs), len(set(pairs)))


if __name__ == "__main__":
    unittest.main()
