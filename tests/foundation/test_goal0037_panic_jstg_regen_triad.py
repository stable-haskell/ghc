#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 Panic JSTG regeneration triad (INV-QUAL-007).

Regression: the vendored GHC.Internal.Prim.Panic document was JSTG
2.0-draft, refused by the exe:ghc closure preflight
(``exe_doc_version_refusals``) and by the stage1 AST reader, which
admit only 2.2/2.3-draft. It was regenerated from the pinned
GHC 9.14 Panic.hs source with the provenance frontend (see the
document's PROVENANCE.md), not relabelled: its interface hash is
unchanged and its imports agree with the boot documents.
Positive (+): the regenerated document passes the gate with the
pinned primcall semantics intact.
Negative (-): old versions, wrong format, and malformed JSON still
fail closed; the gate is neither lowered nor bypassed.
"""
from __future__ import annotations
import copy, json, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
import build_testsuite_closure_jar as jar_mod
ROOT = Path(__file__).resolve().parents[2]
PANIC = ROOT / "tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json"
PINNED_IMPORTS = {
    "GHC.Internal.Magic": "45abce605d92ae034fbc7bd70202698e",
    "GHC.Internal.Prim": "00000000000000000000000000000000",
    "GHC.Internal.Types": "7d23df6381a0a43ffe5f6133a5611290",
}
def load(path=PANIC):
    return json.loads(Path(path).read_text(encoding="utf-8"))
def binder_names(doc):
    names = set()
    def walk(x):
        if isinstance(x, dict):
            i = x.get("id")
            if isinstance(i, dict) and i.get("entity") == "binding" and i.get("module") == "GHC.Internal.Prim.Panic":
                names.add(i.get("name"))
            for v in x.values(): walk(v)
        elif isinstance(x, list):
            for v in x: walk(v)
    walk(doc.get("bindings", []))
    return names
class PanicRegenTriad(unittest.TestCase):
    def test_regression_preflight_accepts_regenerated_panic(self):
        self.assertTrue(PANIC.is_file())
        self.assertEqual(jar_mod.exe_doc_version_refusals([PANIC]), [])
    def test_positive_semantics_and_pinned_dependencies(self):
        doc = load()
        self.assertEqual(doc["format"], "jstg")
        self.assertIn(doc["version"], jar_mod.EXE_ACCEPTED_JSTG_VERSIONS)
        self.assertEqual(doc["profile"]["jstg_abi"], f"jstg-{doc['version']}")
        self.assertEqual(doc["profile"]["source_profile"], "stable-ghc-9.14")
        self.assertEqual(doc["module"], {"name": "GHC.Internal.Prim.Panic", "unit": "ghc-internal"})
        self.assertEqual(len(doc["bindings"]), 11)
        self.assertTrue({"panicError", "absentSumFieldError", "absentError",
                         "absentConstraintError"} <= binder_names(doc))
        text = PANIC.read_text(encoding="utf-8")
        self.assertGreaterEqual(text.count("stg_paniczh"), 1)
        self.assertEqual(text.count("stg_paniczh"), 2)
        self.assertEqual(text.count("stg_absentErrorzh"), 1)
        self.assertEqual(doc["interface"]["hash"], "efcd4992a43274fd8ed9c31293b2a6e7")
        imports = {r["module"]: r["hash"] for r in doc["interface"]["imports"]}
        self.assertEqual(imports, PINNED_IMPORTS)
    def test_negative_old_malformed_and_wrong_format_refused(self):
        doc = load()
        cases = []
        old = copy.deepcopy(doc); old["version"] = "2.0-draft"; cases.append(("old.jstg.json", old, "2.0-draft"))
        badfmt = copy.deepcopy(doc); badfmt["format"] = "mstg"; cases.append(("fmt.jstg.json", badfmt, "2.3-draft"))
        nover = copy.deepcopy(doc); del nover["version"]; cases.append(("nover.jstg.json", nover, "None"))
        with tempfile.TemporaryDirectory() as td:
            for name, mutated, expect in cases:
                p = Path(td) / name; p.write_text(json.dumps(mutated), encoding="utf-8")
                refused = jar_mod.exe_doc_version_refusals([p])
                self.assertEqual(refused, [f"{name}:{expect}"], name)
            broken = Path(td) / "broken.jstg.json"; broken.write_text("{not json", encoding="utf-8")
            self.assertEqual(jar_mod.exe_doc_version_refusals([broken]), ["broken.jstg.json:unreadable"])
            missing = Path(td) / "missing.jstg.json"
            self.assertEqual(jar_mod.exe_doc_version_refusals([missing]), ["missing.jstg.json:unreadable"])
if __name__ == "__main__":
    unittest.main()
