#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Behavioral triad for the GHC.Cmm.Dataflow analysis slice (T20725).

Pre-fix (bcfff3348, delta219): T20725 refused ``unknown import
(GHC.Cmm.Dataflow, mkFactBase)`` because no Dataflow document was
spec'd, and the Label/Word64Map slices lacked the map operations
the analysis reaches. Regression: the Dataflow spec row, subset
membership, canary markers and seed sets below are exact, and no
row offends the deferred gate. Positive (+): slicing
producer-shaped Dataflow/Label/Strict/Internal documents with the
real seed sets keeps exactly the analysis-reachable binds and
drops the rewrite/DSM and Outputable edges. Negative (-): a
missing seed bind or malformed document refuses (None), and a
non-slice compiler module still offends deferred fail-closed.
Pure synthetic fixtures; no compiler is invoked.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import build_testsuite_closure as closure

DATAFLOW = "GHC.Cmm.Dataflow"
LABEL = "GHC.Cmm.Dataflow.Label"
GRAPH = "GHC.Cmm.Dataflow.Graph"
STRICT = "GHC.Data.Word64Map.Strict.Internal"
WMAP = "GHC.Data.Word64Map.Internal"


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
        "tycons": [{"id": _ident("DataflowLattice", module,
                                 entity="tycon", ns="t")}],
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


def _externals(doc):
    return {(e["id"]["module"], e["id"]["name"])
            for e in doc["externals"]}


class DataflowAnalysisSliceTests(unittest.TestCase):
    def test_regression_t20725_row_seeds_and_markers(self) -> None:
        row = ("ghc-9.14_GHC.Cmm.Dataflow.jstg.json", "ghc-9.14",
               "compiler", DATAFLOW)
        by_mod = {s[3]: s for s in closure.CLOSURE_SPECS
                  if s[1] == "ghc-9.14"}
        self.assertEqual(by_mod[DATAFLOW], row)
        self.assertIn(DATAFLOW, closure.GHC_COMPILER_CLOSURE_MODULES)
        self.assertEqual(closure.deferred_closure_offenders([row]), [])
        self.assertEqual(closure.deferred_closure_offenders(), [])
        markers = closure.OOT_REQUIRED_CONTENT["ghc-9.14"]
        self.assertIn(("ghc-9.14_GHC.Cmm.Dataflow.jstg.json",
                       '"name":"mkFactBase"'), markers)
        self.assertIn(("ghc-9.14_GHC.Cmm.Dataflow.jstg.json",
                       '"name":"analyzeCmmFwd"'), markers)
        self.assertIn((f"ghc-9.14_{LABEL}.jstg.json",
                       '"name":"mapInsert"'), markers)
        self.assertEqual(closure.SLICED_CLOSURE_SEEDS[DATAFLOW],
                         frozenset({"analyzeCmmFwd", "mkFactBase"}))
        # Order: Dataflow is emitted after Graph (its dependency).
        files = [s[0] for s in closure.CLOSURE_SPECS]
        self.assertLess(files.index(
            "ghc-9.14_GHC.Cmm.Dataflow.Graph.jstg.json"),
            files.index(row[0]))

    def test_positive_analysis_slice_drops_rewrite_and_dsm(self) -> None:
        dsm = "GHC.Types.Unique.DSM"
        doc = _doc(DATAFLOW, [
            _bind("analyzeCmmFwd", DATAFLOW,
                  [_ident("analyzeCmm", DATAFLOW)]),
            _bind("analyzeCmm", DATAFLOW,
                  [_ident("fixpointAnalysis", DATAFLOW),
                   _ident("g_entry", "GHC.Cmm", entity="constructor")]),
            _bind("fixpointAnalysis", DATAFLOW, [
                _ident("sortBlocks", DATAFLOW),
                _ident("mkDepBlocks", DATAFLOW),
                _ident("updateFact", DATAFLOW),
                _ident("listArray", "Data.Array"),
                _ident("minView", "Data.IntSet")]),
            _bind("sortBlocks", DATAFLOW,
                  [_ident("revPostorderFrom", GRAPH)]),
            _bind("mkDepBlocks", DATAFLOW, [
                _ident("entryLabel", GRAPH),
                _ident("mapInsert", LABEL),
                _ident("mapInsertWith", LABEL),
                _ident("mapEmpty", LABEL)]),
            _bind("updateFact", DATAFLOW, [
                _ident("lookupFact", LABEL),
                _ident("mapFindWithDefault", LABEL),
                _ident("mapFoldlWithKey", LABEL)]),
            _bind("mkFactBase", DATAFLOW,
                  [_ident("getJoined", DATAFLOW),
                   _ident("mapLookup", LABEL)]),
            _bind("getJoined", DATAFLOW, []),
            _bind("rewriteCmmBwd", DATAFLOW,
                  [_ident("fixpointRewrite", DATAFLOW)]),
            _bind("fixpointRewrite", DATAFLOW,
                  [_ident("runDsm", dsm)]),
            _bind("foldRewriteNodesBwdOO", DATAFLOW,
                  [_ident("runDsm", dsm)]),
            _bind("joinFacts", DATAFLOW, []),
        ], externals=[
            _ident("revPostorderFrom", GRAPH),
            _ident("entryLabel", GRAPH),
            _ident("mapInsert", LABEL),
            _ident("mapInsertWith", LABEL),
            _ident("mapEmpty", LABEL),
            _ident("lookupFact", LABEL),
            _ident("mapFindWithDefault", LABEL),
            _ident("mapFoldlWithKey", LABEL),
            _ident("mapLookup", LABEL),
            _ident("listArray", "Data.Array"),
            _ident("minView", "Data.IntSet"),
            _ident("runDsm", dsm),
        ])
        sliced = closure._slice_reachable_bindings(
            doc, closure.SLICED_CLOSURE_SEEDS[DATAFLOW])
        self.assertIsNotNone(sliced)
        self.assertEqual(_binder_names(sliced), {
            "analyzeCmmFwd", "analyzeCmm", "fixpointAnalysis",
            "sortBlocks", "mkDepBlocks", "updateFact",
            "mkFactBase", "getJoined"})
        self.assertNotIn((dsm, "runDsm"), _externals(sliced))
        self.assertIn((GRAPH, "revPostorderFrom"), _externals(sliced))
        self.assertIn((LABEL, "mapFoldlWithKey"), _externals(sliced))

    def test_positive_label_and_word64_slices(self) -> None:
        outable = "GHC.Utils.Outputable"
        label_doc = _doc(LABEL, [
            _bind("mapEmpty", LABEL, [_ident("empty", WMAP)]),
            _bind("mapInsert", LABEL, [_ident("insert", STRICT)]),
            _bind("mapInsertWith", LABEL,
                  [_ident("insertWith", STRICT)]),
            _bind("mapFindWithDefault", LABEL,
                  [_ident("findWithDefault", STRICT)]),
            _bind("mapFoldlWithKey", LABEL,
                  [_ident("foldlWithKey", WMAP),
                   _ident("mkHooplLabel", LABEL)]),
            _bind("lookupFact", LABEL, [_ident("mapLookup", LABEL)]),
            _bind("$fOutputableLabel", LABEL, [_ident("ppr", outable)]),
        ], externals=[
            _ident("empty", WMAP), _ident("insert", STRICT),
            _ident("insertWith", STRICT),
            _ident("findWithDefault", STRICT),
            _ident("foldlWithKey", WMAP), _ident("ppr", outable)])
        # Fill the remaining seeds so the slice can succeed.
        seeds = closure.SLICED_CLOSURE_SEEDS[LABEL]
        have = {"mapEmpty", "mapInsert", "mapInsertWith",
                "mapFindWithDefault", "mapFoldlWithKey", "lookupFact"}
        label_doc["bindings"][0]["binds"] += [
            _bind(n, LABEL, []) for n in sorted(seeds - have)]
        sliced = closure._slice_reachable_bindings(label_doc, seeds)
        self.assertIsNotNone(sliced)
        self.assertTrue(have <= _binder_names(sliced))
        self.assertNotIn("$fOutputableLabel", _binder_names(sliced))
        self.assertNotIn((outable, "ppr"), _externals(sliced))
        self.assertIn((STRICT, "insert"), _externals(sliced))
        self.assertIn((WMAP, "foldlWithKey"), _externals(sliced))

        strict_doc = _doc(STRICT, [
            _bind("insert", STRICT, [_ident("link", WMAP)]),
            _bind("insertWith", STRICT,
                  [_ident("insertWithKey", STRICT)]),
            _bind("insertWithKey", STRICT,
                  [_ident("singleton", STRICT)]),
            _bind("singleton", STRICT, []),
            _bind("findWithDefault", STRICT,
                  [_ident("nomatch", WMAP), _ident("zero", WMAP)]),
            _bind("fromList", STRICT, []),
        ])
        ssliced = closure._slice_reachable_bindings(
            strict_doc, closure.SLICED_CLOSURE_SEEDS[STRICT])
        self.assertIsNotNone(ssliced)
        self.assertEqual(_binder_names(ssliced), {
            "insert", "insertWith", "insertWithKey", "singleton",
            "findWithDefault", "fromList"})

        wmap_doc = _doc(WMAP, [
            _bind("foldlWithKey", WMAP, [_ident("Bin", WMAP,
                                                entity="constructor")]),
        ] + [_bind(n, WMAP, []) for n in sorted(
            closure.SLICED_CLOSURE_SEEDS[WMAP] - {"foldlWithKey"})])
        wsliced = closure._slice_reachable_bindings(
            wmap_doc, closure.SLICED_CLOSURE_SEEDS[WMAP])
        self.assertIsNotNone(wsliced)
        self.assertIn("foldlWithKey", _binder_names(wsliced))

    def test_negative_missing_seed_malformed_and_deferred(self) -> None:
        seeds = closure.SLICED_CLOSURE_SEEDS[DATAFLOW]
        no_mk = _doc(DATAFLOW, [_bind("analyzeCmmFwd", DATAFLOW, [])])
        self.assertIsNone(closure._slice_reachable_bindings(no_mk, seeds))
        for bad in (None, {}, {"module": {"name": DATAFLOW},
                               "bindings": [{"kind": "mystery"}]}):
            with self.subTest(bad=repr(bad)[:40]):
                self.assertIsNone(
                    closure._slice_reachable_bindings(bad, seeds))
        self.assertIsNone(closure._slice_reachable_bindings(
            no_mk, frozenset()))
        # A neighbouring compiler module outside the slice subset
        # stays refused: admitting Dataflow must not admit its
        # rewrite/Dominators neighbours.
        row = ("ghc-9.14_GHC.Cmm.Dataflow.Dominators.jstg.json",
               "ghc-9.14", "compiler", "GHC.Cmm.Dataflow.Dominators")
        self.assertEqual(closure.deferred_closure_offenders([row]), [row])


if __name__ == "__main__":
    unittest.main()
