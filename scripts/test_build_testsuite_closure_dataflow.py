#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Behavioral triad for the Dataflow.Label reachable-binding slice.

HooplPostorder refused ``unknown import ...
GHC.Cmm.Dataflow.Label mkHooplLabel`` because no Label/Graph (or
defining Word64Map/Word64Set Internal) document was spec'd.
Regression: the eight compiler rows, subset membership, canary
markers and seed sets below are exact, and no row offends the
deferred gate. Positive (+): slicing producer-shaped Label/Graph/
Word64Map documents with the real seed sets keeps exactly the
reachable binds (dropping e.g. $fOutputableLabel and its
Outputable.ppr external). Negative (-): missing seeds and malformed
documents refuse (None). GHC.Cmm stays outside the subset, as
does the Outputable instance needed by WasmControlFlow.
Pure synthetic fixtures; no compiler is invoked.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import build_testsuite_closure as closure

NEW_MODULES = (
    "GHC.Utils.Containers.Internal.BitUtil",
    "GHC.Data.Word64Set.Internal",
    "GHC.Data.Word64Map.Internal",
    "GHC.Data.Word64Map.Strict.Internal",
    "GHC.Cmm.Dataflow.Block",
    "GHC.Cmm.Dataflow.Label",
    "GHC.Cmm.Dataflow.Graph",
    "GHC.Cmm.Dataflow",
)
SLICED_MODULES = NEW_MODULES[:4] + NEW_MODULES[5:]


def _ident(name, module, entity="binding", unit="ghc-9.14", ns="v"):
    return {"entity": entity, "module": module, "name": name,
            "ns": ns, "unit": unit}


def _bind(name, module, refs):
    return {"binder": {"id": _ident(name, module), "reps": ["lifted"]},
            "rhs": {"kind": "closure", "refs": refs}}


def _doc(module, binds, externals=()):
    return {
        "version": "2.3-draft", "format": "jstg",
        "module": {"name": module, "unit": "ghc-9.14"},
        "interface": {"hash": "abc", "imports": []},
        "constructors": [],
        "tycons": [{"id": _ident("Label", module, entity="tycon", ns="t")}],
        "externals": [{"id": e} for e in externals],
        "bindings": [{"kind": "bind", "rec": False, "binds": binds}],
    }


def _binder_names(doc):
    names = set()
    for group in doc["bindings"]:
        if group["kind"] == "bind":
            for bind in group["binds"]:
                names.add(bind["binder"]["id"]["name"])
        else:
            names.add(group["binder"]["id"]["name"])
    return names


class DataflowClosureTests(unittest.TestCase):
    def test_derived_equality_client(self):
        # The upstream TestBlock derives Eq even when main only uses
        # Show. Its $dEq binding still contains a call to $fEqLabel.
        label = "GHC.Cmm.Dataflow.Label"
        seeds = closure.SLICED_CLOSURE_SEEDS[label]
        others = [_bind(n, label, []) for n in sorted(seeds - {"$fEqLabel"})]
        equality = _bind("$fEqLabel", label, [_ident("eqLabel", label)])
        full = _doc(label, others + [equality, _bind("eqLabel", label, [])])
        kept = closure._slice_reachable_bindings(full, seeds)
        self.assertIsNotNone(kept)
        self.assertIn("$fEqLabel", _binder_names(kept))
        self.assertIn("eqLabel", _binder_names(kept))
        self.assertIsNone(closure._slice_reachable_bindings(_doc(label, others), seeds))

    def test_external_empty_constructor_workers(self):
        # Graph uses Word64Set.Nil as a free value in the local exit
        # function of $wrevPostorderFrom. Strict map construction also
        # uses Word64Map.Nil independently of the empty wrapper.
        for mod in ("GHC.Data.Word64Set.Internal", "GHC.Data.Word64Map.Internal"):
            seeds = closure.SLICED_CLOSURE_SEEDS[mod]
            wrappers = [_bind(n, mod, []) for n in sorted(seeds - {"Nil"})]
            worker = _bind("Nil", mod, [])
            doc = _doc(mod, wrappers + [worker, _bind("unused", mod, [])])
            sliced = closure._slice_reachable_bindings(doc, seeds)
            self.assertIsNotNone(sliced)
            self.assertIn("Nil", _binder_names(sliced))
            self.assertNotIn("unused", _binder_names(sliced))
            self.assertIsNone(closure._slice_reachable_bindings(
                _doc(mod, wrappers), seeds))

    def test_regression_hooplpostorder_rows_and_seeds(self) -> None:
        by_mod = {s[3]: s for s in closure.CLOSURE_SPECS
                  if s[1] == "ghc-9.14"}
        for module in NEW_MODULES:
            with self.subTest(module=module):
                self.assertEqual(
                    by_mod[module],
                    (f"ghc-9.14_{module}.jstg.json", "ghc-9.14",
                     "compiler", module))
                self.assertIn(module, closure.GHC_COMPILER_CLOSURE_MODULES)
                self.assertEqual(
                    closure.deferred_closure_offenders([by_mod[module]]),
                    [])
        self.assertEqual(closure.deferred_closure_offenders(), [])
        markers = closure.OOT_REQUIRED_CONTENT["ghc-9.14"]
        self.assertIn(
            ("ghc-9.14_GHC.Cmm.Dataflow.Label.jstg.json",
             '"name":"mkHooplLabel"'), markers)
        self.assertIn(
            ("ghc-9.14_GHC.Cmm.Dataflow.Graph.jstg.json",
             '"name":"revPostorderFrom"'), markers)
        self.assertEqual(
            closure.SLICED_CLOSURE_SEEDS["GHC.Cmm.Dataflow.Label"],
            frozenset({"mkHooplLabel", "mapFromList", "mapLookup",
                       "setEmpty", "setMember", "setInsert",
                       "$fEqLabel", "$fShowLabel", "mapEmpty", "mapInsert",
                       "mapInsertWith", "mapFindWithDefault", "mapFoldlWithKey",
                       "lookupFact"}))
        self.assertEqual(
            closure.SLICED_CLOSURE_SEEDS["GHC.Cmm.Dataflow.Graph"],
            frozenset({"revPostorderFrom", "$fNonLocalBlock"}))
        self.assertEqual(
            closure.SLICED_CLOSURE_SEEDS[
                "GHC.Data.Word64Map.Strict.Internal"],
            frozenset({"fromList", "insert", "insertWith", "findWithDefault"}))
        self.assertNotIn("$fOutputableLabel", frozenset().union(*(
            closure.SLICED_CLOSURE_SEEDS[m] for m in SLICED_MODULES)))
        self.assertNotIn("GHC.Cmm.Dataflow.Block",
                         closure.SLICED_CLOSURE_SEEDS)

    def test_positive_label_slice_drops_outputable(self) -> None:
        own = "GHC.Cmm.Dataflow.Label"
        strict = "GHC.Data.Word64Map.Strict.Internal"
        wmap = "GHC.Data.Word64Map.Internal"
        setmod = "GHC.Data.Word64Set.Internal"
        outable = "GHC.Utils.Outputable"
        doc = _doc(own, [
            _bind("mkHooplLabel", own, [_ident("Label", own,
                                               entity="constructor")]),
            _bind("mapFromList", own, [_ident("fromList", strict),
                                       _ident("lblToUnique", own)]),
            _bind("mapLookup", own, [_ident("lookup", wmap)]),
            _bind("mapEmpty", own, [_ident("empty", wmap)]),
            _bind("mapInsert", own, [_ident("insert", strict)]),
            _bind("mapInsertWith", own, [_ident("insertWith", strict)]),
            _bind("mapFindWithDefault", own, [_ident("findWithDefault", strict)]),
            _bind("mapFoldlWithKey", own, [_ident("foldlWithKey", wmap)]),
            _bind("lookupFact", own, [_ident("mapLookup", own)]),
            _bind("setEmpty", own, [_ident("empty", setmod)]),
            _bind("setMember", own, [_ident("member", setmod)]),
            _bind("setInsert", own, [_ident("insert", setmod)]),
            _bind("$fEqLabel", own, []),
            _bind("$fShowLabel", own,
                  [_ident("showsPrec", "GHC.Internal.Show")]),
            _bind("$fOutputableLabel", own, [_ident("ppr", outable)]),
            _bind("mapUnion", own, [_ident("union", setmod)]),
            _bind("lblToUnique", own, []),
        ], externals=[
            _ident("fromList", strict), _ident("lookup", wmap),
            _ident("empty", wmap), _ident("insert", strict),
            _ident("insertWith", strict), _ident("findWithDefault", strict),
            _ident("foldlWithKey", wmap),
            _ident("empty", setmod), _ident("member", setmod),
            _ident("insert", setmod), _ident("ppr", outable),
            _ident("union", setmod),
            _ident("showsPrec", "GHC.Internal.Show"),
        ])
        seeds = closure.SLICED_CLOSURE_SEEDS[own]
        sliced = closure._slice_reachable_bindings(doc, seeds)
        self.assertIsNotNone(sliced)
        self.assertEqual(_binder_names(sliced), {
            "mkHooplLabel", "mapFromList", "mapLookup", "setEmpty",
            "setMember", "setInsert", "$fEqLabel", "$fShowLabel", "lblToUnique",
            "mapEmpty", "mapInsert", "mapInsertWith", "mapFindWithDefault",
            "mapFoldlWithKey", "lookupFact"})
        ext = {(e["id"]["module"], e["id"]["name"])
               for e in sliced["externals"]}
        self.assertNotIn((outable, "ppr"), ext)
        self.assertNotIn((setmod, "union"), ext)
        self.assertIn((strict, "fromList"), ext)
        self.assertIsNone(closure._unified_doc_header_error(
            sliced, own, "ghc-9.14"))

    def test_positive_graph_and_word64_slices(self) -> None:
        graph = "GHC.Cmm.Dataflow.Graph"
        label = "GHC.Cmm.Dataflow.Label"
        doc = _doc(graph, [
            _bind("revPostorderFrom", graph, [
                _ident("setEmpty", label), _ident("setMember", label),
                _ident("setInsert", label), _ident("mapLookup", label),
                _ident("$fShowLabel", label)]),
            _bind("$fNonLocalBlock", graph,
                  [_ident("BlockCC", "GHC.Cmm.Dataflow.Block",
                          entity="constructor")]),
            _bind("labelsDefined", graph, [_ident("mapFoldlWithKey",
                                                  label)]),
        ], externals=[
            _ident("setEmpty", label), _ident("mapFoldlWithKey", label),
        ])
        sliced = closure._slice_reachable_bindings(
            doc, closure.SLICED_CLOSURE_SEEDS[graph])
        self.assertIsNotNone(sliced)
        self.assertEqual(_binder_names(sliced),
                         {"revPostorderFrom", "$fNonLocalBlock"})
        wmap = "GHC.Data.Word64Map.Internal"
        doc2 = _doc(wmap, [
            _bind("Nil", wmap, []),
            _bind("lookup", wmap, [_ident("zero", wmap)]),
            _bind("empty", wmap, [_ident("Nil", wmap,
                                         entity="constructor")]),
            _bind("link", wmap, [_ident("branchMask", wmap)]),
            _bind("zero", wmap, [_ident("natFromInt", wmap)]),
            _bind("branchMask", wmap, [
                _ident("highestBitMask",
                       "GHC.Utils.Containers.Internal.BitUtil"),
                _ident("intFromNat", wmap), _ident("natFromInt", wmap)]),
            _bind("natFromInt", wmap, []),
            _bind("intFromNat", wmap, []),
            _bind("nomatch", wmap, [_ident("mask", wmap)]),
            _bind("mask", wmap, [_ident("natFromInt", wmap)]),
            _bind("foldlWithKey", wmap, []),
            _bind("splitRoot", wmap, [_ident("nomatch", wmap)]),
        ], externals=[
            _ident("highestBitMask",
                   "GHC.Utils.Containers.Internal.BitUtil"),
            _ident("bin", wmap),
        ])
        sliced2 = closure._slice_reachable_bindings(
            doc2, closure.SLICED_CLOSURE_SEEDS[wmap])
        self.assertIsNotNone(sliced2)
        self.assertEqual(_binder_names(sliced2), {
            "Nil", "lookup", "empty", "link", "zero", "branchMask",
            "natFromInt", "intFromNat", "nomatch", "mask", "foldlWithKey"})
        ext2 = {(e["id"]["module"], e["id"]["name"])
                for e in sliced2["externals"]}
        self.assertEqual(ext2, {(
            "GHC.Utils.Containers.Internal.BitUtil", "highestBitMask")})

    def test_negative_missing_seed_and_malformed_refuse(self) -> None:
        own = "GHC.Cmm.Dataflow.Label"
        seeds = closure.SLICED_CLOSURE_SEEDS[own]
        doc = _doc(own, [_bind("mkHooplLabel", own, [])])
        self.assertIsNone(closure._slice_reachable_bindings(doc, seeds))
        for bad in (None, {}, {"module": {"name": own},
                               "bindings": [{"kind": "mystery"}]}):
            with self.subTest(bad=repr(bad)[:40]):
                self.assertIsNone(
                    closure._slice_reachable_bindings(bad, seeds))
        self.assertIsNone(closure._slice_reachable_bindings(
            doc, frozenset()))
        row = ("ghc-9.14_GHC.Cmm.jstg.json", "ghc-9.14", "compiler", "GHC.Cmm")
        self.assertEqual(closure.deferred_closure_offenders([row]), [row])


if __name__ == "__main__":
    unittest.main()
