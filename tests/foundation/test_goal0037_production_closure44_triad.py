#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 closure44: exe-lane companion + duplicate hardening.
Regression: DEFLATED/unpaired companions passed the Python precheck;
bare vs unit-prefixed docs compiled one module twice; exe
``ghc: refusing:`` lines recorded a false zero-refusal audit.
Positive (+): genuine STORED paired companions pass (shared
constructor rows included), legacy placeholders pass, root-main
exception applies, legitimate Panic duplicate excluded.
Negative (-): compressed/unpaired/owner/header/duplicate-module/
duplicate-identity/no-Panic companions refuse. Public APIs only.
"""
from __future__ import annotations
import json, sys, tempfile, unittest, warnings, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as jar  # noqa: E402
PANIC, BASE = "GHC.Internal.Prim.Panic", "GHC.Internal.Base"
ABI = "ghc-jvm-rts-0.4-draft"
CLASS = b"\xca\xfe\xba\xbe\x00\x00\x00\x45" + b"\x00" * 8
CTOR = {"id": {"entity": "constructor", "unit": "ghc-internal",
               "module": "GHC.Internal.Types", "name": "TrNameS", "ns": "d"},
        "tag": 0, "field_reps": ["addr"]}
def owner_of(unit, module): return "hs/" + unit + "/" + module.replace(".", "/")
def ident(unit, module, name, ns="v", ordinal=None):
    row = {"entity": "binding", "unit": unit, "module": module, "name": name, "ns": ns}
    if ordinal is not None: row["ord"] = ordinal
    return row
def brow(unit, module, name, **kw):
    return {"id": ident(unit, module, name, **kw), "kind": "function",
            "refs": [], "label": 0, "arity": 0, "arg_reps": []}
def manifest(unit, module, bindings=(), ctors=(), klass=None):
    doc = {"format": "ghc-jvm-link", "version": 3, "rts_abi": ABI, "unit": unit,
           "module": module, "class": klass or owner_of(unit, module),
           "bindings": list(bindings), "imports": [], "statics": [],
           "constructors": list(ctors), "static_defs": []}
    return json.dumps(doc, sort_keys=True).encode()
def write_jar(path, entries):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        with zipfile.ZipFile(path, "w") as zf:
            for name, data, ctype in entries: zf.writestr(name, data, compress_type=ctype)
    return path
def pair(unit, module, link, ctype=zipfile.ZIP_STORED):
    stem = owner_of(unit, module)
    return [(stem + ".class", CLASS, ctype), (stem + ".link.json", link, ctype)]
def good():
    return (pair("ghc-internal", PANIC, manifest("ghc-internal", PANIC,
                [dict(brow("ghc-internal", PANIC, "lvl", ordinal=0), kind="addr", bytes="00")], [CTOR]))
            + pair("ghc-internal", BASE, manifest("ghc-internal", BASE,
                [brow("ghc-internal", BASE, "foo")], [CTOR])))
class Companion44Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="closure44-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name); self.n = 0
    def refuses(self, entries):
        self.n += 1
        with self.assertRaises(ValueError):
            jar.production_boot_modules(write_jar(self.dir / f"b{self.n}.jar", entries))
    def test_positive_genuine_stored_companion(self):
        path = write_jar(self.dir / "boot.jar", good())
        self.assertEqual(jar.production_boot_modules(path), {PANIC, BASE})
    def test_positive_legacy_placeholder_manifests(self):
        entries = pair("ghc-internal", PANIC, b"{}") + pair("other-unit", BASE, b"{}")
        self.assertEqual(jar.production_boot_modules(write_jar(self.dir / "l.jar", entries)),
                         {PANIC, BASE})
    def test_positive_root_main_exception(self):
        entries = good() + pair("main", "Main", manifest(
            "main", "Main", [brow("main", ":Main", "main")]))
        self.assertIn("Main", jar.production_boot_modules(write_jar(self.dir / "m.jar", entries)))
    def test_regression_deflated_companion_refused(self):
        self.refuses(pair("ghc-internal", PANIC, manifest("ghc-internal", PANIC),
                          zipfile.ZIP_DEFLATED))
    def test_negative_unpaired_and_foreign_entries(self):
        self.refuses(pair("ghc-internal", PANIC, manifest("ghc-internal", PANIC))[:1])
        self.refuses(good() + [("META-INF/MANIFEST.MF", b"x", zipfile.ZIP_STORED)])
    def test_negative_duplicate_module_and_identity(self):
        row = brow("ghc-internal", BASE, "foo")
        self.refuses(good() + pair("other-unit", BASE, manifest("other-unit", BASE)))
        self.refuses(pair("ghc-internal", PANIC, manifest("ghc-internal", PANIC))
                     + pair("ghc-internal", BASE, manifest("ghc-internal", BASE, [row, row])))
    def test_negative_owner_and_binding_header_mismatch(self):
        wrong = good(); wrong[1] = (wrong[1][0], manifest(
            "ghc-internal", PANIC, klass="hs/elsewhere/X"), zipfile.ZIP_STORED)
        self.refuses(wrong)
        self.refuses(pair("ghc-internal", PANIC, manifest("ghc-internal", PANIC))
                     + pair("ghc-internal", BASE, manifest("ghc-internal", BASE,
                            [brow("other-unit", BASE, "foo")])))
    def test_negative_no_panic_and_bad_manifest(self):
        self.refuses(pair("ghc-internal", BASE, manifest("ghc-internal", BASE)))
        self.refuses(pair("ghc-internal", PANIC, b"not json"))
class DuplicateAndAudit44Test(unittest.TestCase):
    DOCS = [Path("text-2.1_Data.Text.Encoding.jstg.json"), Path("Data.Fixed.jstg.json")]
    def test_regression_bare_vs_prefixed_same_module(self):
        docs = [Path("Data.Fixed.jstg.json"), Path("containers-0.8_Data.Fixed.jstg.json")]
        self.assertEqual(jar.duplicate_doc_modules(docs),
                         {"Data.Fixed": ["Data.Fixed.jstg.json",
                                          "containers-0.8_Data.Fixed.jstg.json"]})
    def test_positive_distinct_modules_and_panic_exclusion(self):
        panic_doc = Path("GHC.Internal.Prim.Panic.jstg.json")
        kept, dropped = jar.exclude_companion_docs(
            [panic_doc, Path("Data.Fixed.jstg.json")], {PANIC})
        self.assertEqual(dropped, [panic_doc])
        self.assertEqual(jar.duplicate_doc_modules(kept), {})
    def test_regression_exe_refusal_recorded_not_zero(self):
        audit = jar.audit_refusals(
            "ghc: refusing: duplicate boot input /x/Data.Fixed.jstg.json", self.DOCS)
        self.assertEqual(audit["total_refusals"], 1)
        self.assertEqual(audit["refusal_class"], "known-refusals")
        self.assertEqual(audit["modules"]["Data.Fixed"]["refusals"][0]["binding"], "refusing")
    def test_negative_unattributed_exe_refusal_recorded(self):
        audit = jar.audit_refusals("ghc: refusing: --boot-jar: empty boot index", self.DOCS)
        self.assertEqual(audit["total_refusals"], 1)
        self.assertEqual(audit["watched_refusals"]["text"], 0)
    def test_positive_clean_and_java_lines_unchanged(self):
        self.assertEqual(jar.audit_refusals("", self.DOCS)["total_refusals"], 0)
        audit = jar.audit_refusals(
            "ghc-jvm-compiler: Data.Text.Encoding: refused x: unsupported shape", self.DOCS)
        self.assertEqual(audit["watched_refusals"]["text"], 1)
if __name__ == "__main__":
    unittest.main()
