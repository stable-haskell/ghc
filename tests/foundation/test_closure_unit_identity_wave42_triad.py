#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave42 retained-author triad for the wave40 arch MAJORs.

Regression (MAJOR legacy gate): ``combine_boot_closure`` and the
strict ``validate_installed_link_archive`` (run_nofib's combined-jar
revalidation) keyed manifests by module name alone, refusing a
genuine schema-3 union carrying one module under two distinct units
(filepath vs template-haskell's vendored tree).
Regression (MAJOR attribution): ``doc_identities`` discarded the
``registered`` flag, so a lone fake-prefixed or lone bare fake-unit
document yielded accepted identities, and ``_doc_content_problem``
accepted any bare unit.
Positive (+): distinct verified units combine and strictly validate
as exact (unit, module) identities; spec-registered bare docs pass.
Negative (-): duplicate (unit, module), legacy/unqualified module
collisions, and unregistered extra providers still refuse; no legacy
or unknown-unit rejection is weakened.
"""
from __future__ import annotations
import json, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as jar  # noqa: E402
import production_boot_closure as comp  # noqa: E402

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
    escaped = "".join("zz" if c == "z" else "zi" if c == "." else c
                      if c.isalnum() or c in "_-" else "zx" + format(ord(c), "x")
                      for c in unit)
    return f"hs/{escaped}/" + module.replace(".", "/")


def manifest(unit, module):
    return {"format": "ghc-jvm-link", "version": 3, "rts_abi": ABI,
            "unit": unit, "module": module, "class": owner(unit, module),
            "bindings": [], "imports": [], "statics": [],
            "constructors": [], "static_defs": []}


def write_pair_jar(path, unit, module=FP_MOD):
    stem = owner(unit, module)
    with zipfile.ZipFile(path, "w") as zf:
        zf.writestr(stem + ".class", actual_class(stem))
        zf.writestr(stem + ".link.json", canon(manifest(unit, module)))
    return path


def write_legacy_jar(path, unit, module=FP_MOD):
    stem = owner(unit, module)
    with zipfile.ZipFile(path, "w") as zf:
        zf.writestr(stem + ".class", b"boot-class")
        zf.writestr(stem + ".link.json", b"{}")
    return path


def shaped(path, unit, module=None):
    path.parent.mkdir(parents=True, exist_ok=True)
    stem = path.name[: -len(".jstg.json")]
    mod = module or (stem.rsplit("_", 1)[-1] if "_" in stem else stem)
    doc = {"module": {"name": mod, "unit": unit}, "bindings": [],
           "version": "2.3-draft"}
    path.write_text(json.dumps(doc), encoding="utf-8")
    return path


class Wave42IdentityTriad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="wave42-ident-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)

    def doc(self, name, unit, sub=""):
        return shaped(self.dir / sub / name, unit)

    # --- regression: merged two-unit archive -------------------------
    def test_regression_combine_two_unit_schema3_and_strict_validate(self):
        boot = write_pair_jar(self.dir / "boot.jar", FP_UNIT)
        closure = write_pair_jar(self.dir / "closure.jar", TH_UNIT)
        out = self.dir / "combined.jar"
        comp.combine_boot_closure(boot, closure, out)
        self.assertEqual(
            comp.validate_installed_link_archive(out), {FP_MOD})

    def test_regression_lone_fake_prefixed_doc_identity_refuses(self):
        docs = [self.doc("fake-9.9_System.FilePath.jstg.json", "fake-9.9")]
        self.assertIsNone(jar.doc_identities(docs))

    def test_regression_lone_bare_fake_unit_refuses(self):
        docs = [self.doc("System.FilePath.jstg.json", "fake-9.9")]
        self.assertIsNone(jar.doc_identities(docs))
        self.assertIsNotNone(jar._doc_content_problem(docs[0]))

    # --- positive -----------------------------------------------------
    def test_positive_registered_pair_and_bare_spec_doc(self):
        docs = [self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT),
                self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", TH_UNIT)]
        self.assertEqual(jar.doc_identities(docs),
                         {(FP_UNIT, FP_MOD), (TH_UNIT, FP_MOD)})
        bare_spec = next(s for s in jar.CLOSURE_SPECS
                         if "_" not in s[0][:-len(".jstg.json")])
        bare = self.doc(bare_spec[0], bare_spec[1], "bare")
        self.assertEqual(jar.doc_identities([bare]), {(bare_spec[1], bare_spec[3])})
        self.assertIsNone(jar._doc_content_problem(bare))

    def test_positive_9141_mapped_pair_and_bare(self):
        unit_map = {FP_UNIT: "filepath-hashed1", TH_UNIT: "th-hashed2"}
        docs = [self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", "filepath-hashed1"),
                self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", "th-hashed2")]
        self.assertEqual(jar.doc_identities(docs, unit_map),
                         {("filepath-hashed1", FP_MOD), ("th-hashed2", FP_MOD)})
        bare_spec = next(s for s in jar.CLOSURE_SPECS
                         if "_" not in s[0][:-len(".jstg.json")])
        spec_unit = bare_spec[1]
        mapped = dict(unit_map, **{spec_unit: "bare-hashed9"})
        bare = self.doc(bare_spec[0], "bare-hashed9", "mb")
        self.assertEqual(jar.doc_identities([bare], mapped),
                         {("bare-hashed9", bare_spec[3])})
        fake = self.doc(bare_spec[0], "unknown-hashed0", "fb")
        self.assertIsNone(jar.doc_identities([fake], mapped))

    def test_positive_legacy_combine_unchanged(self):
        boot = write_legacy_jar(self.dir / "lboot.jar", "ghc-internal",
                                "GHC.Internal.Panic")
        closure = write_legacy_jar(self.dir / "lclosure.jar", FP_UNIT)
        out = self.dir / "legacy.jar"
        comp.combine_boot_closure(boot, closure, out)
        self.assertTrue(out.is_file())

    # --- negative -----------------------------------------------------
    def test_negative_duplicate_identity_and_legacy_collision_refuse(self):
        boot = write_pair_jar(self.dir / "boot.jar", FP_UNIT)
        dupe = write_pair_jar(self.dir / "dupe.jar", FP_UNIT)
        out = self.dir / "combined.jar"
        out.write_bytes(b"keep-me")
        with self.assertRaises(ValueError):
            comp.combine_boot_closure(boot, dupe, out)
        self.assertEqual(out.read_bytes(), b"keep-me")
        # Unqualified legacy {} collides with a genuine provider of
        # the same module under another unit: still refused.
        legacy = write_legacy_jar(self.dir / "legacy.jar", TH_UNIT)
        with self.assertRaises(ValueError):
            comp.combine_boot_closure(boot, legacy, out)
        self.assertEqual(out.read_bytes(), b"keep-me")
        # Strict door still refuses legacy placeholders outright.
        with self.assertRaises(ValueError):
            comp.validate_installed_link_archive(legacy)

    def test_negative_unregistered_extra_provider_refuses(self):
        docs = [self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT),
                self.doc("fake-9.9_System.FilePath.jstg.json", "fake-9.9", "x")]
        self.assertIsNone(jar.doc_identities(docs))
        self.assertTrue(jar.doc_identity_problems(docs)[0].startswith(
            f"ambiguous-module:{FP_MOD}"))
        bare_extra = [self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT, "y"),
                      self.doc("System.FilePath.jstg.json", FP_UNIT, "y")]
        self.assertIsNone(jar.doc_identities(bare_extra))


if __name__ == "__main__":
    unittest.main()
