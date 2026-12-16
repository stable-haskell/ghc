#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave38 closure unit-identity triad: (registered unit, module) keying.

Regression: wave30 registered template-haskell's vendored
``System.FilePath{,.Posix,.Windows}`` beside filepath-1.5.4.0's own
modules (471 real captures). ``production_companion_refusals`` keyed
duplicates by module name alone and refused the whole production
route with ``duplicate-module:System.FilePath`` although the two
verified identities are distinct and ``Language.Haskell.TH.Syntax``
references the vendored ``template-haskell-2.24.0.0`` combine.
Positive (+): both verified registered identities pass the gate and
the emitted-jar/cache identity sets match exactly.
Negative (-): duplicate identity, legacy bare collisions, fake or
unregistered units, declared-unit mismatches and ambiguous 9.14.1
registrations refuse; no name-only skip is introduced.
"""
from __future__ import annotations
import json, hashlib, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as jar  # noqa: E402

FP_UNIT, TH_UNIT = "filepath-1.5.4.0", "template-haskell-2.24.0.0"
FP_MOD, ABI = "System.FilePath", "ghc-jvm-rts-0.4-draft"


def _u2(n):
    return n.to_bytes(2, "big")


def actual_class(owner):
    o = owner.encode()
    cp = [b"\x01" + _u2(len(o)) + o, b"\x07\x00\x01",
          b"\x01\x00\x10java/lang/Object", b"\x07\x00\x03",
          b"\x01\x00\x06<init>", b"\x01\x00\x03()V",
          b"\x0c\x00\x05\x00\x06", b"\x0a\x00\x04\x00\x07",
          b"\x01\x00\x04Code", b"\x01\x00\x0dGhcForwarders",
          b"\x01\x00\x04a\xc0\x80b"]
    code = b"\x00\x01\x00\x01\x00\x05\x2a\xb7\x00\x08\xb1\x00\x00\x00\x00"
    method = (b"\x00\x01" + _u2(5) + _u2(6) + b"\x00\x01" + _u2(9)
              + len(code).to_bytes(4, "big") + code)
    return (b"\xca\xfe\xba\xbe\x00\x00\x00\x41" + _u2(len(cp) + 1)
            + b"".join(cp) + b"\x00\x21" + _u2(2) + _u2(4)
            + b"\x00\x00\x00\x00\x00\x01" + method + _u2(0))


def canon(doc):
    return json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()


def owner(unit, module):
    # Mirror production_boot_closure._manifest_owner escaping.
    escaped = "".join("zz" if c == "z" else "zi" if c == "." else c
                      for c in unit)
    return f"hs/{escaped}/" + module.replace(".", "/")


def manifest(unit, module):
    return {"format": "ghc-jvm-link", "version": 3, "rts_abi": ABI,
            "unit": unit, "module": module, "class": owner(unit, module),
            "bindings": [], "imports": [], "statics": [],
            "constructors": [], "static_defs": []}


def shaped(path, unit, module=None):
    path.parent.mkdir(parents=True, exist_ok=True)
    stem = path.name[: -len(".jstg.json")]
    mod = module or stem.rsplit("_", 1)[-1] if "_" in stem else stem
    doc = {"module": {"name": mod, "unit": unit}, "bindings": [],
           "version": "2.3-draft"}
    path.write_text(json.dumps(doc), encoding="utf-8")
    return path


class UnitIdentityTriad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="wave38-ident-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)

    def doc(self, name, unit, sub=""):
        return shaped(self.dir / sub / name, unit)

    def real_pair(self):
        return [self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT),
                self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", TH_UNIT)]

    def test_regression_verified_distinct_units_pass(self):
        docs = []
        for module in (FP_MOD, FP_MOD + ".Posix", FP_MOD + ".Windows"):
            docs.append(self.doc(f"{FP_UNIT}_{module}.jstg.json", FP_UNIT))
            docs.append(self.doc(f"{TH_UNIT}_{module}.jstg.json", TH_UNIT))
        self.assertEqual(jar.doc_identity_problems(docs), [])
        self.assertEqual(jar.doc_identities(docs), {
            (FP_UNIT, FP_MOD), (TH_UNIT, FP_MOD),
            (FP_UNIT, FP_MOD + ".Posix"), (TH_UNIT, FP_MOD + ".Posix"),
            (FP_UNIT, FP_MOD + ".Windows"), (TH_UNIT, FP_MOD + ".Windows")})

    def test_positive_single_registered_doc(self):
        docs = [self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT, "one")]
        docs.append(self.doc("Data.Map.jstg.json", "containers-0.8", "one"))
        self.assertEqual(jar.doc_identity_problems(docs), [])

    def test_negative_duplicate_identity_refuses(self):
        docs = [self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT, "a"),
                self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT, "b")]
        problems = jar.doc_identity_problems(docs)
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith(f"duplicate-module:{FP_MOD}"))

    def test_negative_legacy_bare_collision_refuses(self):
        docs = [self.doc(f"{FP_MOD}.jstg.json", FP_UNIT),
                self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT)]
        problems = jar.doc_identity_problems(docs)
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith(f"duplicate-module:{FP_MOD}"))

    def test_negative_fake_unit_refuses(self):
        docs = [self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT),
                self.doc("fake-9.9_System.FilePath.jstg.json", "fake-9.9")]
        problems = jar.doc_identity_problems(docs)
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith(f"ambiguous-module:{FP_MOD}"))

    def test_negative_declared_unit_mismatch_refuses(self):
        docs = [self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT),
                self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", FP_UNIT)]
        problems = jar.doc_identity_problems(docs)
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith(f"ambiguous-module:{FP_MOD}"))

    def test_negative_9141_unmapped_registration_refuses(self):
        docs = self.real_pair()
        unit_map = {FP_UNIT: "filepath-hashed1", TH_UNIT: "th-hashed2"}
        problems = jar.doc_identity_problems(docs, unit_map)
        self.assertEqual(len(problems), 1)
        self.assertTrue(problems[0].startswith(f"ambiguous-module:{FP_MOD}"))
        mapped = [self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", "filepath-hashed1", "m"),
                  self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", "th-hashed2", "m")]
        self.assertEqual(jar.doc_identity_problems(mapped, unit_map), [])

    def write_two_unit_jar(self, name="both.jar"):
        path = self.dir / name
        with zipfile.ZipFile(path, "w") as zf:
            for unit in (FP_UNIT, TH_UNIT):
                stem = owner(unit, FP_MOD)
                zf.writestr(stem + ".class", actual_class(stem))
                zf.writestr(stem + ".link.json", canon(manifest(unit, FP_MOD)))
        return path

    def test_positive_emitted_identities_and_cache(self):
        jar_path = self.write_two_unit_jar()
        both = {(FP_UNIT, FP_MOD), (TH_UNIT, FP_MOD)}
        self.assertEqual(jar._production_emitted_identities(jar_path), both)
        self.assertTrue(jar.production_emitted_set_matches(jar_path, both))
        self.assertTrue(jar.production_emitted_set_matches(jar_path, {FP_MOD}))
        fp = "a" * 64
        digest = f"{fp} {jar._sha_file(jar_path)}\n"
        audit = self.dir / "absent-audit.json"
        self.assertTrue(jar.production_cache_hit(digest, fp, jar_path, both, audit))

    def test_negative_emitted_identity_mismatch_and_cache(self):
        jar_path = self.write_two_unit_jar()
        self.assertFalse(jar.production_emitted_set_matches(
            jar_path, {(FP_UNIT, FP_MOD)}))
        self.assertFalse(jar.production_emitted_set_matches(
            jar_path, {(FP_UNIT, FP_MOD), ("fake-9.9", FP_MOD)}))
        fp = "a" * 64
        digest = f"{fp} {jar._sha_file(jar_path)}\n"
        audit = self.dir / "absent-audit.json"
        self.assertFalse(jar.production_cache_hit(
            digest, fp, jar_path, {(FP_UNIT, FP_MOD)}, audit))


if __name__ == "__main__":
    unittest.main()
