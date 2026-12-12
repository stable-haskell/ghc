#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 heap51: ghc-heap 18-module closure batch.

Regression: cold48 refused GHC.Exts.Heap / GHC.Exts.Stack /
ProfInfo.PeekProfInfo (3 of 12) because the batch omitted the five
generated siblings (Utils, FFIClosures_*, PeekProfInfo_*) plus
FFIClosures.hs; Heap imports all three wrappers.
Positive (+): all 18 cabal modules spec'd; the five generated resolve
to the pinned oracle derived `.hs`, the rest to the pinned tree, with
both `-i` roots, `-cpp`, NoImplicitPrelude, and a stale canary.
Negative (-): a missing derived source fails closed (None / listed),
never resolves to the unreadable `.hsc`; other units unchanged.
Public APIs only; no builds.
"""
from __future__ import annotations
import sys
import tempfile
import unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402
UNIT = "ghc-heap-9.14"
SRC = btc.PINNED_SOURCE / "libraries/ghc-heap"
ORACLE = btc.PINNED_GHC.parent.parent
GEN = btc._ghc_heap_generated_build_dir()


class Heap51Test(unittest.TestCase):
    def specs(self):
        return [s for s in btc.CLOSURE_SPECS if s[1] == UNIT]

    def test_regression_all_18_specs_present(self):
        got = {(s[0], s[3]) for s in self.specs()}
        want = {(f"{UNIT}_{m}.jstg.json", m) for m in btc.GHC_HEAP_MODULES}
        self.assertEqual(got, want)
        self.assertEqual(len(btc.GHC_HEAP_MODULES), 18)
        self.assertTrue(all(s[2] == "libraries/ghc-heap" for s in self.specs()))
        for refused in ("GHC.Exts.Heap", "GHC.Exts.Stack",
                        "GHC.Exts.Heap.ProfInfo.PeekProfInfo",
                        "GHC.Exts.Heap.FFIClosures"):
            self.assertIn(refused, {s[3] for s in self.specs()})

    def test_positive_real_source_selection(self):
        if not ORACLE.is_dir():
            self.skipTest("pinned oracle absent on this host")
        self.assertEqual(btc._ghc_heap_missing_generated(
            btc.GHC_HEAP_MODULES), [])
        for mod in btc.GHC_HEAP_MODULES:
            src = btc._in_tree_module_source(UNIT, SRC, mod)
            self.assertIsNotNone(src, mod)
            self.assertTrue(src.is_file(), mod)
            self.assertEqual(src.suffix, ".hs", mod)
            if mod in btc.GHC_HEAP_GENERATED_MODULES:
                self.assertTrue(str(src).startswith(str(GEN) + "/"), mod)
                self.assertIn(f"module {mod}",
                              src.read_text(encoding="utf-8")[:4096])
            else:
                self.assertTrue(str(src).startswith(str(SRC) + "/"), mod)

    def test_positive_flags_and_include_paths(self):
        self.assertTrue(btc._is_batch_unit(UNIT))
        self.assertEqual(btc.OOT_EXTRA_FLAGS.get(UNIT), ["-cpp"])
        self.assertEqual(btc._plain_flags(UNIT),
                         ["-XHaskell2010", "-XNoImplicitPrelude"])
        incs = btc._oot_generated_includes(UNIT)
        if ORACLE.is_dir():
            self.assertIn(str(GEN), incs)
            self.assertTrue(any("rts-" in i and i.endswith("include")
                                for i in incs), incs)

    def test_stack_compiler_version_macro(self):
        from unittest.mock import patch
        self.assertEqual(btc._heap_cpp_flags("ghc-boot-9.14"), [])
        with patch.object(btc, "_unit_cabal_macros", return_value=None):
            with self.assertRaisesRegex(RuntimeError, "cabal_macros"):
                btc._heap_cpp_flags(UNIT)
        if ORACLE.is_dir():
            header = GEN / "autogen" / "cabal_macros.h"
            self.assertIn("#define MIN_TOOL_VERSION_ghc(", header.read_text())
            self.assertEqual(btc._heap_cpp_flags(UNIT),
                             ["-optP-include", f"-optP{header}"])

    def test_negative_missing_generated_fails_closed(self):
        with tempfile.TemporaryDirectory(prefix="heap51-") as td:
            fake = Path(td)
            self.assertEqual(
                btc._ghc_heap_missing_generated(btc.GHC_HEAP_MODULES, fake),
                sorted(btc.GHC_HEAP_GENERATED_MODULES))
            for mod in btc.GHC_HEAP_GENERATED_MODULES:
                self.assertIsNone(
                    btc._in_tree_module_source(UNIT, SRC, mod, fake), mod)
            # plain `.hs` modules still resolve under the pinned tree
            heap = btc._in_tree_module_source(UNIT, SRC, "GHC.Exts.Heap", fake)
            self.assertEqual(heap, SRC / "GHC/Exts/Heap.hs")
            ffi = btc._in_tree_module_source(
                UNIT, SRC, "GHC.Exts.Heap.FFIClosures", fake)
            self.assertEqual(ffi, SRC / "GHC/Exts/Heap/FFIClosures.hs")

    def test_negative_other_units_unchanged(self):
        self.assertEqual(btc._plain_flags("ghc-boot-th-9.14"),
                         ["-XHaskell2010"])
        self.assertEqual(btc._plain_flags("base-4.22.0.0"),
                         ["-XHaskell2010", "-XNoImplicitPrelude"])
        # a generated-family name under another unit never redirects
        src = btc._in_tree_module_source(
            "ghc-boot-th-9.14", SRC, "GHC.Exts.Heap.Utils")
        self.assertEqual(src, SRC / "GHC/Exts/Heap/Utils.hs")
        self.assertEqual(btc._ghc_heap_missing_generated(
            ["GHC.Exts.Bogus"], Path("/nonexistent-heap51")), [])

    def test_regression_stale_canary_trips_rebuild(self):
        markers = btc.OOT_REQUIRED_CONTENT[UNIT]
        with tempfile.TemporaryDirectory(prefix="heap51-") as td:
            self.assertIn(UNIT, btc._stale_batch_units(Path(td)))
            for name, needle in markers:
                (Path(td) / name).write_text(needle, encoding="utf-8")
            self.assertNotIn(UNIT, btc._stale_batch_units(Path(td)))


if __name__ == "__main__":
    unittest.main()
