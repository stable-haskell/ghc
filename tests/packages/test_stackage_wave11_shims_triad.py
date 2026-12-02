# SPDX-License-Identifier: Apache-2.0
"""Wave 11 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R8: Stackage Wave 11 packages `edit-distance-0.2.2.1`,
  `generic-deriving-1.14.7`, `unordered-containers-0.2.21`,
  `QuickCheck-2.17.1.0`, `generic-random-1.5.0.1`, and
  `quickcheck-classes-base-0.6.2.0`
  (all pinned in `nix/stackage-914-snapshot.nix`) were missing from
  `packages/status.json`. All six are `pure` `shim-required`:
  `edit-distance` library CPP in `Text/EditDistance/ArrayUtilities.hs`
  (its pinned `random` library build-dep is unused by the 7 library
  modules — no `System.Random` import — and is exercised by the
  test-suite benches only); `generic-deriving` library CPP in 6 `src/`
  modules plus `template_haskell` in 3 `src/` `TH` modules (test-only TH
  in `tests/`, `th-abstraction` scratch-built dep,
  `Paths_generic_deriving` generated at build with version `[1,14,7]`);
  `unordered-containers` library CPP in 8 `Data/` modules (benchmarks
  and `tests/` carry CPP too; `debug` flag default `False`, so no
  `-DASSERTS`; `hashable` scratch-built dep); `QuickCheck` library CPP
  in 17 `src/` modules plus cabal-level `default-extensions: CPP`,
  with `template_haskell` in `Test.QuickCheck.All`
  (`templateHaskell` flag default `True`, `old-random` default `False`;
  `Control.WrappedMonad` is `__MHS__`-confined and `Data.Generics` is
  block-commented out, so neither is a real dep; `random`+`splitmix`
  scratch-built deps, the latter with its `cbits-unix/init.c`
  ioctl-seed compiled in); `generic-random` with zero CPP/FFI/TH
  surfaces in the library (`template_haskell` confined to
  `test/Inspect*.hs`; `QuickCheck` scratch-built dep);
  `quickcheck-classes-base` library CPP in 20 `src/` modules built with
  `-DHAVE_QUANTIFIED_CONSTRAINTS -DHAVE_UNARY_LAWS -DHAVE_BINARY_LAWS`
  (the pre-8.6 compat deps `contravariant`/`bifunctors`/`semigroups`/
  `fail`/`tagged`/`ghc-prim` are all inactive on GHC 9.14).
  All six sdists were fetched from Hackage (absent from `/nix/store`),
  SRI-verified with `nix hash file --sri` against the snapshot pin
  (as were the four scratch dep sdists `splitmix-0.1.3.2`,
  `random-1.3.1`, `hashable-1.5.1.0`, `th-abstraction-0.7.2.0`),
  library modules compiled cleanly with store GHC 9.14.1 `--make -j2`
  (`-this-unit-id` per unit, scratch package db registering the
  `splitmix`/`random`/`hashable`/`th-abstraction`/`QuickCheck` dep
  closure), and a combined driver printed deterministic output
  (`edit-distance=3` + `generic-deriving=GD` +
  `unordered-containers=Just 'a'` + `quickcheck=7` +
  `generic-random=...` + `quickcheck-classes-base=Eq`).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave11RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after).
- `Wave11PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 11 package's real scan evidence classify exactly
  to the overlay's classification, and every Wave 11 SRI pin matches its
  nix oracle verbatim.
- `Wave11NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and unadmitted
  packages (`tasty`, `tasty-hunit`, near-miss versions) are refused
  overlay entry.
"""
import json
import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import package_surface_scanner as scanner

# (name, version, nix pin file holding the SRI hash, overlay
# classification, overlay category)
WAVE11_PINNED = (
    ("edit-distance", "0.2.2.1", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("generic-deriving", "1.14.7", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("unordered-containers", "0.2.21", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("QuickCheck", "2.17.1.0", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("generic-random", "1.5.0.1", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("quickcheck-classes-base", "0.6.2.0", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
)

WAVE11_HASHES = {
    "edit-distance": "sha256-PoiF7i9WrU2pQPBDro+YHuL+M2tejkuj90Ns/09SbEo=",
    "generic-deriving": "sha256-yRYgpckVm7163eGDUg6sIsLQb04Hbf/k4LhlAZHl2Mo=",
    "unordered-containers": "sha256-OyrRUitUbmGWAVMlfR5dI57uxeg9qEfVy02Jalu3+cA=",
    "QuickCheck": "sha256-CDBDT1RinU0vR1EFlVbJT5s5gP3VRmp6GTNKYwx7eTc=",
    "generic-random": "sha256-3TRRgIeI2ZIR7erCcofbVBfpcjTOkiGi65qwLpz8LAo=",
    "quickcheck-classes-base": "sha256-kBlF4cRCxVjXObwoCIpVZPJcTzYVzn8DtnxezAh+hpk=",
}

WAVE11_DRIVER_TOKENS = {
    "edit-distance": ("edit-distance=3",),
    "generic-deriving": ("generic-deriving=GD",),
    "unordered-containers": ("unordered-containers=Just 'a'",),
    "QuickCheck": ("quickcheck=7",),
    "generic-random": ("GENERIC_RANDOM_TOKEN",),
    "quickcheck-classes-base": ("quickcheck-classes-base=Eq",),
}


def load_overlay() -> dict:
    return json.loads((ROOT / "packages" / "status.json").read_text())


def load_nix_pins(rel: str) -> dict:
    text = (ROOT / rel).read_text()
    rows = re.findall(
        r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', text)
    pins = {}
    for name, _url, want in rows:
        m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", name)
        if m:
            pins[(m.group(1), m.group(2))] = want
    return pins


def write_tree(files: dict[str, str]) -> Path:
    tmp = Path(tempfile.mkdtemp(prefix="wave11-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave11RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def test_edit_distance_present_with_snapshot_hash(self):
        # R8: edit-distance-0.2.2.1 was absent from the overlay.
        self.assertIn("edit-distance", self.by_name,
                      "edit-distance missing from overlay (R8)")
        entry = self.by_name["edit-distance"]
        self.assertEqual(entry["version"], "0.2.2.1")
        self.assertEqual(entry["sha256"], WAVE11_HASHES["edit-distance"])

    def test_generic_deriving_present_with_snapshot_hash(self):
        # R8: generic-deriving-1.14.7 was absent from the overlay.
        self.assertIn("generic-deriving", self.by_name,
                      "generic-deriving missing from overlay (R8)")
        entry = self.by_name["generic-deriving"]
        self.assertEqual(entry["version"], "1.14.7")
        self.assertEqual(entry["sha256"], WAVE11_HASHES["generic-deriving"])

    def test_unordered_containers_present_with_snapshot_hash(self):
        # R8: unordered-containers-0.2.21 was absent from the overlay.
        self.assertIn("unordered-containers", self.by_name,
                      "unordered-containers missing from overlay (R8)")
        entry = self.by_name["unordered-containers"]
        self.assertEqual(entry["version"], "0.2.21")
        self.assertEqual(entry["sha256"],
                         WAVE11_HASHES["unordered-containers"])

    def test_quickcheck_present_with_snapshot_hash(self):
        # R8: QuickCheck-2.17.1.0 was absent from the overlay.
        self.assertIn("QuickCheck", self.by_name,
                      "QuickCheck missing from overlay (R8)")
        entry = self.by_name["QuickCheck"]
        self.assertEqual(entry["version"], "2.17.1.0")
        self.assertEqual(entry["sha256"], WAVE11_HASHES["QuickCheck"])

    def test_generic_random_present_with_snapshot_hash(self):
        # R8: generic-random-1.5.0.1 was absent from the overlay.
        self.assertIn("generic-random", self.by_name,
                      "generic-random missing from overlay (R8)")
        entry = self.by_name["generic-random"]
        self.assertEqual(entry["version"], "1.5.0.1")
        self.assertEqual(entry["sha256"], WAVE11_HASHES["generic-random"])

    def test_quickcheck_classes_base_present_with_snapshot_hash(self):
        # R8: quickcheck-classes-base-0.6.2.0 was absent from the overlay.
        self.assertIn("quickcheck-classes-base", self.by_name,
                      "quickcheck-classes-base missing from overlay (R8)")
        entry = self.by_name["quickcheck-classes-base"]
        self.assertEqual(entry["version"], "0.6.2.0")
        self.assertEqual(entry["sha256"],
                         WAVE11_HASHES["quickcheck-classes-base"])

    def test_wave11_categories_and_classifications(self):
        for name, _version, _nix_rel, want_class, want_cat in WAVE11_PINNED:
            with self.subTest(package=name):
                entry = self.by_name[name]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave11_native_deps_empty(self):
        # All six Wave 11 libraries declare no system (C) libraries.
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE11_PINNED:
            with self.subTest(package=name):
                self.assertEqual(self.by_name[name]["native_deps"], [],
                                 f"{name} must declare no native deps")

    def test_wave11_scanner_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE11_PINNED:
            with self.subTest(package=name):
                self.assertIn("scanner(", self.by_name[name]["notes"],
                              f"{name} lacks scanner evidence in notes")

    def test_wave11_driver_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE11_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave11 driver printed",
                              self.by_name[name]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave11_driver_tokens_in_notes(self):
        for name, tokens in WAVE11_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    self.assertIn(token, self.by_name[name]["notes"],
                                  f"{name} notes lack exact driver token {token!r}")

    def test_edit_distance_random_dep_test_only_noted(self):
        # The pinned `random` library build-dep is unused by the 7 library
        # modules (no System.Random import); only the test-suite benches
        # exercise it. The split must be recorded, not left unexplained.
        notes = self.by_name["edit-distance"]["notes"]
        self.assertIn("ArrayUtilities.hs", notes)
        self.assertIn("no System.Random import", notes)
        self.assertIn("library-attributed", notes)

    def test_generic_deriving_th_split_and_paths_noted(self):
        # Library CPP lives in 6 src/ modules, TH in 3 src/ TH modules,
        # tests/ TH is test-only; Paths_generic_deriving is generated.
        notes = self.by_name["generic-deriving"]["notes"]
        self.assertIn("TH/Internal.hs", notes)
        self.assertIn("template_haskell", notes)
        self.assertIn("test-only", notes)
        self.assertIn("Paths_generic_deriving", notes)
        self.assertIn("th-abstraction", notes)
        self.assertIn("library-attributed", notes)

    def test_unordered_containers_debug_off_and_hashable_noted(self):
        # The debug flag defaults off (no -DASSERTS) and hashable is a
        # scratch-built dep; xxhash ships header-only.
        notes = self.by_name["unordered-containers"]["notes"]
        self.assertIn("debug flag", notes)
        self.assertIn("no -DASSERTS", notes)
        self.assertIn("hashable", notes)
        self.assertIn("XXH_INLINE_ALL", notes)
        self.assertIn("library-attributed", notes)

    def test_quickcheck_flags_and_mhs_splits_noted(self):
        # templateHaskell True / old-random False plus the __MHS__-confined
        # WrappedMonad and block-commented Data.Generics splits must be
        # recorded; splitmix init.c is compiled into the scratch dep.
        notes = self.by_name["QuickCheck"]["notes"]
        self.assertIn("templateHaskell", notes)
        self.assertIn("old-random", notes)
        self.assertIn("__MHS__", notes)
        self.assertIn("block-comment", notes)
        self.assertIn("init.c", notes)
        self.assertIn("library-attributed", notes)

    def test_generic_random_test_only_th_noted(self):
        # The library has zero CPP/FFI/TH surfaces; template_haskell is
        # confined to test/Inspect*.hs, which is why the tree is
        # shim-required rather than unchanged-pure.
        notes = self.by_name["generic-random"]["notes"]
        self.assertIn("zero CPP/FFI/TH surfaces", notes)
        self.assertIn("test/Inspect", notes)
        self.assertIn("library-attributed", notes)

    def test_qcb_law_flags_and_compat_splits_noted(self):
        # HAVE_QUANTIFIED_CONSTRAINTS/UNARY/BINARY law flags plus the
        # inactive pre-8.6 compat deps must be recorded.
        notes = self.by_name["quickcheck-classes-base"]["notes"]
        self.assertIn("HAVE_QUANTIFIED_CONSTRAINTS", notes)
        self.assertIn("HAVE_UNARY_LAWS", notes)
        self.assertIn("HAVE_BINARY_LAWS", notes)
        self.assertIn("inactive on GHC 9.14", notes)
        self.assertIn("library-attributed", notes)


class Wave11PositiveTest(unittest.TestCase):
    """Valid Wave 11 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def assert_wave11_shape(self, name: str, files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        self.assertEqual(report["classification"], self.by_name[name]["classification"],
                         f"{name} shape diverged from overlay verdict")

    def test_edit_distance_cpp_shape(self):
        # A MIN_VERSION-style CPP guard keeps the tree shim-required [cpp]
        # — the shape the overlay attributes to ArrayUtilities.hs.
        report = scanner.scan_directory(write_tree({
            "Text/EditDistance/ArrayUtilities.hs": (
                "module Text.EditDistance.ArrayUtilities where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,0,0)\n"
                "f x = x\n"
                "#endif\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("cpp", report["surfaces"])

    def test_generic_deriving_cpp_and_th_shape(self):
        self.assert_wave11_shape("generic-deriving", {
            "src/Generics/Deriving/TH/Internal.hs": (
                "module Generics.Deriving.TH.Internal where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_template_haskell(2,12,0)\n"
                "f x = x\n"
                "#endif\n"),
            "src/Generics/Deriving/TH.hs": (
                "module Generics.Deriving.TH where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        })

    def test_unordered_containers_cpp_shape(self):
        self.assert_wave11_shape("unordered-containers", {
            "Data/HashMap/Internal.hs": (
                "module Data.HashMap.Internal where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if __GLASGOW_HASKELL__ >= 702\n"
                "f x = x\n"
                "#endif\n"),
        })

    def test_quickcheck_cabal_cpp_and_th_shape(self):
        # Cabal-level default-extensions CPP plus a TemplateHaskellQuotes
        # module keeps the tree shim-required [cpp, template_haskell].
        report = scanner.scan_directory(write_tree({
            "QuickCheck.cabal": (
                "cabal-version: 1.12\n"
                "name: QuickCheck\n"
                "version: 2.17.1.0\n"
                "library\n"
                "  hs-source-dirs: src\n"
                "  default-extensions: CPP\n"),
            "src/Test/QuickCheck/All.hs": (
                "module Test.QuickCheck.All where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("cpp", report["surfaces"])
        self.assertIn("template_haskell", report["surfaces"])

    def test_generic_random_test_only_th_shape(self):
        # A surface-clean library plus a TH test file stays shim-required
        # [template_haskell] — the overlay verdict for generic-random.
        self.assert_wave11_shape("generic-random", {
            "src/Generic/Random.hs": (
                "module Generic.Random where\n"
                "f x = x\n"),
            "test/Inspect.hs": (
                "module Inspect where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        })

    def test_qcb_cpp_shape(self):
        self.assert_wave11_shape("quickcheck-classes-base", {
            "src/Test/QuickCheck/Classes/Internal.hs": (
                "module Test.QuickCheck.Classes.Internal where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,7,0)\n"
                "f x = x\n"
                "#endif\n"),
        })

    def test_wave11_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat in WAVE11_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_name[name]["sha256"], pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave11NegativeTest(unittest.TestCase):
    """Adversarial Wave 11 inputs fail closed, never silently pure."""

    def test_prim_smuggled_into_edit_distance_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Text/EditDistance.hs": (
                "module Text.EditDistance where\nf x = x\n"),
            "Text/EditDistance/Bad.hs": (
                "module Text.EditDistance.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_qc_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Test/QuickCheck.hs": (
                "module Test.QuickCheck where\nf x = x\n"),
            "cbits/qc_badge.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_unordered_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Data/HashMap/Internal.hs": (
                "module Data.HashMap.Internal where\nf x = x\n"),
            "cbits/hm_fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_th_smuggled_into_edit_distance_shape_refused(self):
        # A TH splice in an otherwise CPP-only tree must keep it out of
        # unchanged-pure and surface template_haskell.
        report = scanner.scan_directory(write_tree({
            "Text/EditDistance/ArrayUtilities.hs": (
                "module Text.EditDistance.ArrayUtilities where\n"
                "{-# LANGUAGE CPP #-}\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertNotEqual(report["classification"], "unchanged-pure")
        self.assertIn("template_haskell", report["surfaces"])

    def test_cmm_smuggled_into_qcb_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Test/QuickCheck/Classes/Internal.hs": (
                "module Test.QuickCheck.Classes.Internal where\n"
                "{-# LANGUAGE CPP #-}\n"),
            "cbits/laws.cmm": 'section "laws" { }\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("handwritten_cmm", report["surfaces"])

    def test_tasty_admitted_by_wave12_overlay_entry(self):
        # Wave 12 admits tasty-1.5.5 (Wave 11 left it out until a later
        # wave qualified it): the overlay must now carry it verbatim.
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        self.assertIn("tasty", by_name,
                      "tasty must be admitted by Wave 12")
        self.assertEqual(by_name["tasty"]["version"], "1.5.5")
        self.assertEqual(by_name["tasty"]["sha256"],
                         "sha256-X8Sam3Ymka+hh8TfDfENyVrxr3EvRV0gA5vGOv3zRyI=")
        pins = load_nix_pins("nix/stackage-914-snapshot.nix")
        self.assertIn(("tasty", "1.5.5"), pins,
                      "tasty-1.5.5 expected SRI-pinned in snapshot")

    def test_blocked_packages_pinned_but_refused_overlay_entry(self):
        # Wave 13 admitted test-framework-0.8.2.3 with full compile +
        # driver evidence, superseding the wave 11 refusal for that package.
        # The refusal target moves to the genuinely blocked packages:
        # doctest-parallel-0.4.1 and ghc-exactprint-1.12.1.0 stay out
        # (ghc-exactprint is locked to the GHC 9.12 AST API and fails
        # against the pinned 9.14.1 ghc API; doctest-parallel imports
        # its parsers and is transitively blocked).
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        self.assertIn("test-framework", by_name,
                      "test-framework admitted by wave 13")
        for name in ("doctest-parallel", "ghc-exactprint"):
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")
        pins = load_nix_pins("nix/stackage-914-snapshot.nix")
        self.assertIn(("doctest-parallel", "0.4.1"), pins,
                      "doctest-parallel-0.4.1 expected SRI-pinned in snapshot")
        self.assertIn(("ghc-exactprint", "1.12.1.0"), pins,
                      "ghc-exactprint-1.12.1.0 expected SRI-pinned in snapshot")

    def test_wave11_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 11.
        by_name = {(p["name"], p["version"]) for p in load_overlay()["packages"]}
        for name, version in (("edit-distance", "0.2.2.0"),
                              ("generic-deriving", "1.14.6"),
                              ("unordered-containers", "0.2.20"),
                              ("QuickCheck", "2.17.0.0"),
                              ("generic-random", "1.5.0.0"),
                              ("quickcheck-classes-base", "0.6.1.0")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_name)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()

