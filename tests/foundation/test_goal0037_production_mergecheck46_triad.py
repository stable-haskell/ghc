#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 mergecheck46: merged-manifest validation in the combiner.
Regression: path-disjoint archives whose manifests share a module (or a
binding identity) merged cleanly and only refused later in the exe.
Positive (+): genuine disjoint manifests (shared constructor rows,
root-main exception) and legacy ``{}`` placeholders merge; the merged
jar passes ``production_boot_modules`` when it carries Panic.
Negative (-): duplicate module/identity across the union, owner or
header mismatches, unpinned ABI/schema, and malformed genuine
manifests refuse fail-closed before rename (output untouched, no
temp debris).  STORED/paired shape refusals are unchanged.
Public APIs only; no Java, no builds.
"""
from __future__ import annotations
import json, sys, tempfile, unittest, warnings, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as jar  # noqa: E402
import production_boot_closure as comp  # noqa: E402
PANIC, BASE, OTHER = "GHC.Internal.Prim.Panic", "GHC.Internal.Base", "Data.Fixed"
ABI, CLASS = "ghc-jvm-rts-0.4-draft", b"\xca\xfe\xba\xbe\x00\x00\x00\x45" + b"\x00" * 8
CTOR = {"id": {"entity": "constructor", "unit": "ghc-internal",
               "module": "GHC.Internal.Types", "name": "TrNameS", "ns": "d"},
        "tag": 0, "field_reps": ["addr"]}
def owner_of(unit, module): return "hs/" + unit + "/" + module.replace(".", "/")
def brow(unit, module, name, **kw):
    ident = {"entity": "binding", "unit": unit, "module": module,
             "name": name, "ns": "v"}
    ident.update(kw)
    return {"id": ident, "kind": "function", "refs": [], "label": 0,
            "arity": 0, "arg_reps": []}
def manifest(unit, module, bindings=(), ctors=(), **over):
    doc = {"format": "ghc-jvm-link", "version": 3, "rts_abi": ABI, "unit": unit,
           "module": module, "class": owner_of(unit, module),
           "bindings": list(bindings), "imports": [], "statics": [],
           "constructors": list(ctors), "static_defs": []}
    doc.update(over)
    return json.dumps(doc, sort_keys=True).encode()
def write_jar(path, entries):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        with zipfile.ZipFile(path, "w") as zf:
            for name, data, ctype in entries:
                zf.writestr(name, data, compress_type=ctype)
    return path
def pair(unit, module, link, ctype=zipfile.ZIP_STORED):
    stem = owner_of(unit, module)
    return [(stem + ".class", CLASS, ctype), (stem + ".link.json", link, ctype)]
def genuine(unit, module, bindings=()):
    return pair(unit, module, manifest(unit, module, bindings, [CTOR]))
class MergeCheck46Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="mergecheck46-")
        self.addCleanup(tmp.cleanup)
        self.dir, self.n, self.out = Path(tmp.name), 0, Path(tmp.name) / "one.jar"
    def jar_of(self, entries):
        self.n += 1
        return write_jar(self.dir / f"in{self.n}.jar", entries)
    def refuses_merge(self, boot_entries, closure_entries):
        boot, closure = self.jar_of(boot_entries), self.jar_of(closure_entries)
        self.out.write_bytes(b"keep-me")
        before = sorted(p.name for p in self.dir.iterdir())
        with self.assertRaises(ValueError):
            comp.combine_boot_closure(boot, closure, self.out)
        self.assertEqual(self.out.read_bytes(), b"keep-me")
        self.assertEqual(sorted(p.name for p in self.dir.iterdir()), before)
    def boot_panic(self):
        return genuine("ghc-internal", PANIC,
                       [brow("ghc-internal", PANIC, "panic")])
    def test_positive_genuine_merge_passes_production_door(self):
        boot = self.jar_of(self.boot_panic())
        closure = self.jar_of(genuine("ghc-internal", BASE,
                                      [brow("ghc-internal", BASE, "foo")]))
        comp.combine_boot_closure(boot, closure, self.out)
        self.assertEqual(jar.production_boot_modules(self.out), {PANIC, BASE})
        with zipfile.ZipFile(self.out) as zf:  # shared CTOR rows kept verbatim
            self.assertIn(CTOR["id"]["name"],
                          zf.read(owner_of("ghc-internal", BASE) + ".link.json").decode())
    def test_positive_legacy_placeholders_and_root_main(self):
        boot = self.jar_of(pair("ghc-internal", BASE, b"{}"))
        closure = self.jar_of(pair("ghc-internal", OTHER, b"{}"))
        comp.combine_boot_closure(boot, closure, self.out)
        self.assertTrue(self.out.is_file())
        main = genuine("main", "Main", [brow("main", ":Main", "main")])
        comp.combine_boot_closure(self.jar_of(self.boot_panic()),
                                  self.jar_of(main), self.dir / "two.jar")
        self.assertEqual(jar.production_boot_modules(self.dir / "two.jar"),
                         {PANIC, "Main"})
    def test_regression_cross_archive_duplicate_module(self):
        self.refuses_merge(self.boot_panic(),
                           genuine("other-unit", PANIC))  # distinct paths
        self.refuses_merge(pair("unit-a", BASE, b"{}"), pair("unit-b", BASE, b"{}"))
    def test_regression_duplicate_binding_identity_in_union(self):
        row = brow("ghc-internal", BASE, "foo")
        self.refuses_merge(self.boot_panic(),
                           genuine("ghc-internal", BASE, [row, row]))
    def test_negative_owner_and_header_mismatch(self):
        bad_class = pair("ghc-internal", BASE, manifest(
            "ghc-internal", BASE, **{"class": "hs/elsewhere/X"}))
        wrong_unit = pair("ghc-internal", BASE, manifest("zz-other", BASE,
                      **{"class": owner_of("ghc-internal", BASE)}))
        wrong_bind_unit = genuine("ghc-internal", BASE,
                                  [brow("other-unit", BASE, "foo")])
        wrong_bind_mod = genuine("ghc-internal", BASE,
                                 [brow("ghc-internal", OTHER, "foo")])
        for entries in (bad_class, wrong_unit, wrong_bind_unit, wrong_bind_mod):
            with self.subTest(entries=entries[0][0]):
                self.refuses_merge(self.boot_panic(), entries)
    def test_negative_unpinned_and_malformed_genuine_manifests(self):
        cases = {
            "rts_abi": manifest("ghc-internal", BASE, rts_abi="ghc-jvm-rts-0.3"),
            "version": manifest("ghc-internal", BASE, version=1),
            "format": manifest("ghc-internal", BASE, format="other"),
            "extra-key": manifest("ghc-internal", BASE, surprise=True),
            "missing-key": json.dumps({k: v for k, v in json.loads(
                manifest("ghc-internal", BASE)).items() if k != "statics"}).encode(),
            "bindings-not-array": json.dumps(dict(
                json.loads(manifest("ghc-internal", BASE)), bindings={})).encode(),
            "not-json": b"not json",
            "json-array": b"[1, 2]",
            "empty-link": b"",
        }
        for label, link in cases.items():
            with self.subTest(label=label):
                self.refuses_merge(self.boot_panic(),
                                   pair("ghc-internal", BASE, link))
    def test_negative_stored_shape_unchanged(self):
        deflated = genuine("ghc-internal", BASE)
        deflated = [(n, d, zipfile.ZIP_DEFLATED) for n, d, _ in deflated]
        self.refuses_merge(self.boot_panic(), deflated)
        self.refuses_merge(self.boot_panic(), genuine("ghc-internal", BASE)[:1])
if __name__ == "__main__":
    unittest.main()
