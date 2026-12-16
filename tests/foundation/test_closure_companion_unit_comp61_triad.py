#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Comp61 companion unit-filter triad: exact (unit, module) exclusion.

Regression: companion doors keyed by module name alone, so a jar
carrying both verified ``System.FilePath`` identities was refused
as a production companion and the template-haskell vendored copy
was dropped whenever a one-unit (filepath) companion provided the
module name.
Positive (+): distinct-unit companions pass; exact-identity docs
drop (including the bare vendored Panic); vendored copies under a
different unit survive a one-unit companion; legacy ``{}``
companions still pass the module-name/Panic door.
Negative (-): readable unverified docs colliding by module with
the companion refuse as ambiguous; name-only (shadow) keys never
drop a verified prefixed doc; legacy/genuine same-module mixes,
duplicate identities and Panic-less companions refuse.

Comp62 follow-up: hashed 9.14.1 dual-unit companions pass only
under the exact selected ``unit_map``; spec-named but wrongly
paired units (incl. a Panic not owned by ghc-internal) refuse;
an empty identity view (legacy ``{}`` companion) keeps the real
name view instead of overriding it; malformed tuple shapes refuse
with ``ValueError`` at both companion doors.
"""
from __future__ import annotations
import json, sys, tempfile, unittest, warnings, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure_jar as jar  # noqa: E402

FP_UNIT, TH_UNIT = "filepath-1.5.4.0", "template-haskell-2.24.0.0"
FP_HASHED, TH_HASHED = FP_UNIT + "-ab12cd", TH_UNIT + "-ef34ab"
UNIT_MAP_9141 = {FP_UNIT: FP_HASHED, TH_UNIT: TH_HASHED,
                 "ghc-internal": "ghc-internal"}
FP_MOD, PANIC, BASE = "System.FilePath", "GHC.Internal.Prim.Panic", "GHC.Internal.Base"
ABI = "ghc-jvm-rts-0.4-draft"
CLASS = b"\xca\xfe\xba\xbe\x00\x00\x00\x45" + b"\x00" * 8


def owner_of(unit, module):
    escaped = "".join("zz" if c == "z" else "zi" if c == "." else c
                      for c in unit)
    return "hs/" + escaped + "/" + module.replace(".", "/")


def manifest(unit, module):
    doc = {"format": "ghc-jvm-link", "version": 3, "rts_abi": ABI,
           "unit": unit, "module": module, "class": owner_of(unit, module),
           "bindings": [], "imports": [], "statics": [],
           "constructors": [], "static_defs": []}
    return json.dumps(doc, sort_keys=True).encode()


def pair(unit, module, link):
    stem = owner_of(unit, module)
    return [(stem + ".class", CLASS, zipfile.ZIP_STORED),
            (stem + ".link.json", link, zipfile.ZIP_STORED)]


def write_jar(path, entries):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        with zipfile.ZipFile(path, "w") as zf:
            for name, data, ctype in entries:
                zf.writestr(name, data, compress_type=ctype)
    return path


def shaped(path, unit, module=None):
    path.parent.mkdir(parents=True, exist_ok=True)
    stem = path.name[: -len(".jstg.json")]
    mod = module or (stem.rsplit("_", 1)[-1] if "_" in stem else stem)
    doc = {"module": {"name": mod, "unit": unit}, "bindings": [],
           "version": "2.3-draft"}
    path.write_text(json.dumps(doc), encoding="utf-8")
    return path


class CompanionUnit61Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="comp61-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)

    def doc(self, name, unit, sub=""):
        return shaped(self.dir / sub / name, unit)

    def companion(self, *pairs, name="boot.jar"):
        entries = []
        for unit, module in pairs:
            entries += pair(unit, module, manifest(unit, module))
        return write_jar(self.dir / name, entries)

    # Regression: two verified identities for one module in one jar.
    def test_regression_distinct_unit_companion_passes(self):
        path = self.companion(("ghc-internal", PANIC), (FP_UNIT, FP_MOD),
                              (TH_UNIT, FP_MOD))
        self.assertEqual(jar.production_boot_modules(path), {PANIC, FP_MOD})
        self.assertEqual(jar.production_boot_identities(path), {
            ("ghc-internal", PANIC), (FP_UNIT, FP_MOD), (TH_UNIT, FP_MOD)})

    # Regression: vendored TH copy survives a one-unit companion.
    def test_regression_vendored_survives_one_unit_companion(self):
        th = self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", TH_UNIT)
        fp = self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT)
        kept, dropped = jar.exclude_companion_docs(
            [th, fp], {FP_MOD}, boot_identities={(FP_UNIT, FP_MOD)})
        self.assertEqual(kept, [th])
        self.assertEqual(dropped, [fp])

    def test_positive_exact_identity_drops_and_other_survives(self):
        th = self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", TH_UNIT)
        fp = self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_UNIT)
        kept, dropped = jar.exclude_companion_docs(
            [th, fp], set(), boot_identities={(TH_UNIT, FP_MOD)})
        self.assertEqual(kept, [fp])
        self.assertEqual(dropped, [th])

    def test_positive_bare_panic_exact_drop(self):
        panic = self.doc("GHC.Internal.Prim.Panic.jstg.json", "ghc-internal")
        kept, dropped = jar.exclude_companion_docs(
            [panic], set(), boot_identities={("ghc-internal", PANIC)})
        self.assertEqual(kept, [])
        self.assertEqual(dropped, [panic])

    def test_positive_legacy_companion_and_bare_name_fallback(self):
        entries = (pair("ghc-internal", PANIC, b"{}")
                   + pair("ghc-internal", BASE, b"{}"))
        path = write_jar(self.dir / "legacy.jar", entries)
        self.assertEqual(jar.production_boot_modules(path), {PANIC, BASE})
        # Legacy placeholders carry no verified unit membership.
        self.assertEqual(jar.production_boot_identities(path), set())
        # Historical bare-name fixture behaviour is preserved.
        bare = Path("GHC.Internal.Prim.Panic.jstg.json")
        kept, dropped = jar.exclude_companion_docs([bare], {PANIC})
        self.assertEqual(dropped, [bare])

    def test_negative_shadow_name_only_never_drops_verified_prefixed(self):
        th = self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", TH_UNIT)
        kept, dropped = jar.exclude_companion_docs([th], {FP_MOD})
        self.assertEqual(kept, [th])
        self.assertEqual(dropped, [])

    def test_negative_ambiguous_readable_doc_refuses(self):
        fake = self.doc("fake-9.9_System.FilePath.jstg.json", "fake-9.9")
        with self.assertRaisesRegex(ValueError, "ambiguous"):
            jar.exclude_companion_docs(
                [fake], set(), boot_identities={(FP_UNIT, FP_MOD)})

    def test_negative_declared_unit_mismatch_refuses(self):
        bad = self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", FP_UNIT)
        with self.assertRaisesRegex(ValueError, "ambiguous"):
            jar.exclude_companion_docs(
                [bad], set(), boot_identities={(FP_UNIT, FP_MOD)})

    def test_negative_legacy_genuine_same_module_refuses(self):
        entries = (pair("ghc-internal", PANIC, manifest("ghc-internal", PANIC))
                   + pair(FP_UNIT, FP_MOD, manifest(FP_UNIT, FP_MOD))
                   + pair(TH_UNIT, FP_MOD, b"{}"))
        path = write_jar(self.dir / "mix.jar", entries)
        with self.assertRaises(ValueError):
            jar.production_boot_modules(path)

    def test_negative_unregistered_distinct_unit_refuses(self):
        path = self.companion(("ghc-internal", PANIC),
                              ("ghc-internal", BASE), ("other-unit", BASE),
                              name="dup.jar")
        with self.assertRaisesRegex(ValueError, "duplicate manifest module"):
            jar.production_boot_modules(path)

    # Comp62: hashed 9.14.1 registrations need the exact unit_map.
    def test_regression_9141_hashed_dual_unit_requires_unit_map(self):
        path = self.companion(("ghc-internal", PANIC),
                              (FP_HASHED, FP_MOD), (TH_HASHED, FP_MOD),
                              name="hashed.jar")
        with self.assertRaises(ValueError):
            jar.production_boot_modules(path)
        self.assertEqual(
            jar.production_boot_modules(path, UNIT_MAP_9141), {PANIC, FP_MOD})
        self.assertEqual(jar.production_boot_identities(
            path, UNIT_MAP_9141), {("ghc-internal", PANIC),
                                   (FP_HASHED, FP_MOD), (TH_HASHED, FP_MOD)})
        th = self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", TH_HASHED)
        fp = self.doc(f"{FP_UNIT}_{FP_MOD}.jstg.json", FP_HASHED)
        kept, dropped = jar.exclude_companion_docs(
            [th, fp], {PANIC, FP_MOD},
            boot_identities={(FP_HASHED, FP_MOD)}, unit_map=UNIT_MAP_9141)
        self.assertEqual((kept, dropped), ([th], [fp]))

    # Comp62: empty identities (legacy {}) never override names.
    def test_positive_legacy_empty_identities_keep_name_view(self):
        panic = self.doc("GHC.Internal.Prim.Panic.jstg.json", "ghc-internal")
        kept, dropped = jar.exclude_companion_docs(
            [panic], {PANIC}, boot_identities=set())
        self.assertEqual((kept, dropped), ([], [panic]))
        fake = self.doc("fake-9.9_System.FilePath.jstg.json", "fake-9.9")
        with self.assertRaisesRegex(ValueError, "ambiguous"):
            jar.exclude_companion_docs(
                [fake], {FP_MOD}, boot_identities=set())
        th = self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", TH_UNIT)
        kept, dropped = jar.exclude_companion_docs(
            [th], {FP_MOD}, boot_identities=set())
        self.assertEqual((kept, dropped), ([th], []))

    # Comp62: spec-named units are verified only in genuine pairing.
    def test_negative_wrong_pairing_and_panic_owner_refuse(self):
        dual_panic = self.companion(
            ("ghc-internal", PANIC), ("base-4.22.0.0", PANIC), name="dp.jar")
        with self.assertRaisesRegex(ValueError, "Panic"):
            jar.production_boot_modules(dual_panic)
        evil = self.companion(("evil-1", PANIC), (FP_UNIT, FP_MOD),
                              name="evil.jar")
        with self.assertRaisesRegex(ValueError, "Panic"):
            jar.production_boot_identities(evil)
        fp_wrong = self.companion(
            ("ghc-internal", PANIC), ("base-4.22.0.0", FP_MOD),
            ("containers-0.8", FP_MOD), name="fpw.jar")
        with self.assertRaises(ValueError):
            jar.production_boot_modules(fp_wrong)
        fp_base = self.companion(("ghc-internal", PANIC),
                                 ("base-4.22.0.0", FP_MOD), name="fpb.jar")
        with self.assertRaises(ValueError):
            jar.production_boot_modules(fp_base)

    def test_negative_evil_panic_bare_doc_not_verified_by_fallback(self):
        evil = self.doc("GHC.Internal.Prim.Panic.jstg.json", "evil-1")
        with self.assertRaisesRegex(ValueError, "ambiguous"):
            jar.exclude_companion_docs(
                [evil], set(), boot_identities={("evil-1", PANIC)})

    # Comp62: malformed tuple shapes refuse cleanly at both doors.
    def test_negative_malformed_tuples_refuse_at_exclude_door(self):
        th = self.doc(f"{TH_UNIT}_{FP_MOD}.jstg.json", TH_UNIT)
        for kwargs in ({"boot_identities": [[FP_UNIT, FP_MOD]]},
                       {"boot_identities": {("a", "b", "c")}},
                       {"boot_identities": {"ab"}}):
            with self.assertRaisesRegex(ValueError, "malformed|mixed"):
                jar.exclude_companion_docs([th], set(), **kwargs)
        for modules in ([[FP_UNIT, FP_MOD]], {PANIC, (FP_UNIT, FP_MOD)}):
            with self.assertRaisesRegex(ValueError, "malformed|mixed"):
                jar.exclude_companion_docs([th], modules)

    def refusals(self, **kw):
        base = dict(closure_dir=self.dir / "nope", exe_path=self.dir / "no-exe",
                    boot_docs=[], present_docs=[], vendored_docs=[])
        base.update(kw)
        return jar.production_companion_refusals(**base)

    def test_positive_gate_legacy_empty_identities(self):
        problems = self.refusals(companion_modules={PANIC},
                                 companion_identities=set())
        self.assertFalse([p for p in problems if p.startswith("missing-panic")])
        self.assertFalse([p for p in problems
                          if p.startswith(f"missing-vendored-doc:{PANIC}")])

    def test_negative_gate_panic_owner_and_malformed_tuples(self):
        problems = self.refusals(
            companion_modules=set(),
            companion_identities={("evil-1", PANIC)})
        self.assertTrue([p for p in problems if p.startswith("missing-panic")])
        problems = self.refusals(
            companion_modules=set(),
            companion_identities={("ghc-internal", PANIC)})
        self.assertFalse([p for p in problems if p.startswith("missing-panic")])
        for kw in ({"companion_identities": {("a", "b", "c")}},
                   {"companion_identities": [[FP_UNIT, FP_MOD]]},
                   {"companion_identities": {"ab"}},
                   {"companion_modules": {PANIC, (FP_UNIT, FP_MOD)}},
                   {"companion_modules": [[FP_UNIT, FP_MOD]]}):
            kw.setdefault("companion_modules", set())
            with self.assertRaisesRegex(ValueError, "malformed|mixed"):
                self.refusals(**kw)

    def test_negative_panic_less_companion_refuses(self):
        path = self.companion((FP_UNIT, FP_MOD), (TH_UNIT, FP_MOD))
        with self.assertRaisesRegex(ValueError, "Panic"):
            jar.production_boot_modules(path)
        with self.assertRaisesRegex(ValueError, "Panic"):
            jar.production_boot_identities(path)


if __name__ == "__main__":
    unittest.main()
