#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Ref285 triad: optional unnumbered displayExceptionWithInfo prune root.
Hand-specified graph only. Regression: an unreachable unnumbered root whose
id.module equals its declaring module keeps worker+constructor closure.
Positive (+): no candidate prunes the entry-root closure exactly as before.
Negative (-): ord/module-mismatched lookalikes ignored, rooted missing
refs refuse, duplicate unnumbered candidates are ambiguous (flush first).
"""
from __future__ import annotations
import hashlib, json, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import prune_executable_metadata as prune  # noqa: E402
EXC, TOP, ENTRY = "GHC.Internal.Exception.Type", "GHC.Internal.TopHandler", "META-INF/ghcjvm/entry.json"
MAIN_MOD = ":Main"
MAIN = {"entity": "binding", "module": MAIN_MOD, "name": "main", "ns": "v", "unit": "main"}
def bid(m, n, u="ghc-internal", ns="v", **x):
    return {"entity": "binding", "module": m, "name": n, "ns": ns, "unit": u, **x}
DISPLAY, WORKER, DEAD = bid(EXC, "displayExceptionWithInfo"), bid(EXC, "displayWorker"), bid(EXC, "deadHelper")
CTOR = {"entity": "constructor", "module": EXC, "name": "ErrorCall", "ns": "t", "unit": "ghc-internal"}
def canon(d): return json.dumps(d, sort_keys=True, separators=(",", ":")).encode()
def manifest(module, bindings, constructors=()):
    return {"format": "ghc-jvm-link", "version": 3, "rts_abi": "test-rts", "unit": "main" if module == MAIN_MOD else "u",
            "module": module, "bindings": list(bindings), "constructors": list(constructors), "static_defs": []}
def row(i, refs=()): return {"id": i, "kind": "function", "refs": list(refs)}
class Ref285Triad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="ref285-"); self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
    def build(self, name, docs):
        entries = {ENTRY: canon({"declaring_module": MAIN_MOD, "entry": MAIN, "io": True, "schema": 1})}
        for d in docs: entries[d["module"] + ".link.json"] = canon(d)
        p = self.dir / name
        with zipfile.ZipFile(p, "w") as zf:
            for n, r in entries.items(): zf.writestr(n, r)
        return p
    def prune(self, src, dst):
        return prune.prune_program_jar(src, dst, validated_sha256=hashlib.sha256(src.read_bytes()).hexdigest())
    def docs_of(self, jar):
        with zipfile.ZipFile(jar) as zf:
            return {d["module"]: d for d in (json.loads(zf.read(n)) for n in zf.namelist() if n.endswith(".link.json"))}
    def base(self, exc_rows, ctors=({"id": CTOR},), extra=()):
        return [manifest(MAIN_MOD, [row(MAIN)]), manifest(EXC, exc_rows, ctors), *extra]
    def test_regression_rooted_display_keeps_worker_and_constructor(self):
        src = self.build("rooted.jar", self.base([row(DISPLAY, [WORKER, CTOR]), row(WORKER), row(DEAD)]))
        dst = self.dir / "rooted-pruned.jar"; result = self.prune(src, dst); docs = self.docs_of(dst)
        self.assertEqual([b["id"] for b in docs[EXC]["bindings"]], [DISPLAY, WORKER])
        self.assertEqual(docs[EXC]["constructors"], [{"id": CTOR}])
        self.assertEqual([b["id"] for b in docs[MAIN_MOD]["bindings"]], [MAIN])
        self.assertLess(result["kept_bindings"], result["original_bindings"])
    def test_regression_explicit_u_main_manifest_mismatch_refused(self):
        docs = self.base([row(WORKER), row(DEAD)]); docs[0]["unit"] = "u"
        src = self.build("explicit-u.jar", docs); dst = self.dir / "explicit-u-pruned.jar"
        with self.assertRaises(prune.PruneError): self.prune(src, dst)
        self.assertFalse(dst.exists())
    def test_positive_no_candidate_prunes_entry_closure_only(self):
        src = self.build("none.jar", self.base([row(WORKER), row(DEAD)]))
        dst = self.dir / "none-pruned.jar"; result = self.prune(src, dst); docs = self.docs_of(dst)
        self.assertEqual(docs[EXC]["bindings"], [])
        self.assertEqual([b["id"] for b in docs[MAIN_MOD]["bindings"]], [MAIN])
        self.assertEqual(result["kept_bindings"], 1)
    def test_negative_ord_and_mismatched_module_lookalikes_ignored(self):
        ord_id = bid(EXC, "displayExceptionWithInfo", u="other", ord=0)
        cases = {
            "ord-only": (self.base([row(ord_id, [WORKER]), row(WORKER)]), []),
            "ord-beside-valid": (self.base([row(DISPLAY, [WORKER]), row(ord_id, [DEAD]), row(WORKER), row(DEAD)]), [DISPLAY, WORKER]),
            "declaring-mismatch": (self.base([row(WORKER)], extra=[manifest("Other", [row(bid(EXC, "displayExceptionWithInfo", u="other"))])]), []),
            "id-module-mismatch": (self.base([row(bid("Other", "displayExceptionWithInfo"), [WORKER]), row(WORKER)]), []),
        }
        for label, (docs_in, expected) in cases.items():
            with self.subTest(label=label):
                src = self.build(label + ".jar", docs_in); dst = self.dir / (label + "-pruned.jar")
                self.prune(src, dst)
                self.assertEqual([b["id"] for b in self.docs_of(dst)[EXC]["bindings"]], expected)
    def test_negative_rooted_missing_ref_and_constructor_refuse(self):
        missing_ctor = {"entity": "constructor", "module": EXC, "name": "Nope", "ns": "t", "unit": "ghc-internal"}
        cases = {
            "missing-binding": self.base([row(DISPLAY, [bid(EXC, "missingWorker")])]),
            "missing-constructor": self.base([row(DISPLAY, [missing_ctor])], ctors=()),
        }
        for label, docs_in in cases.items():
            with self.subTest(label=label):
                src = self.build(label + ".jar", docs_in); dst = self.dir / (label + "-pruned.jar")
                with self.assertRaises(prune.PruneError): self.prune(src, dst)
                self.assertFalse(dst.exists())
    def test_negative_duplicate_candidates_ambiguous_flush_first(self):
        dup = bid(EXC, "displayExceptionWithInfo", ns="t")
        cases = {
            "duplicate-display": (self.base([row(DISPLAY), row(dup)]),
                                  "ambiguous GHC.Internal.Exception.Type.displayExceptionWithInfo root"),
            "flush-precedence": (self.base([row(DISPLAY), row(dup)], extra=[manifest(TOP, [
                row(bid(TOP, "flushStdHandles")), row(bid(TOP, "flushStdHandles", ns="t"))])]),
                "ambiguous GHC.Internal.TopHandler.flushStdHandles root"),
        }
        for label, (docs_in, message) in cases.items():
            with self.subTest(label=label):
                src = self.build(label + ".jar", docs_in); dst = self.dir / (label + "-pruned.jar")
                with self.assertRaises(prune.PruneError) as caught: self.prune(src, dst)
                self.assertEqual(str(caught.exception), message); self.assertFalse(dst.exists())
if __name__ == "__main__": unittest.main()
