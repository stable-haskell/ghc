# SPDX-License-Identifier: Apache-2.0
"""Wave 16 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R13: the Stackage Wave 16 comonad closure
  (`StateVar-1.2.2`, `distributive-0.6.3`, `contravariant-1.5.6`,
  `indexed-traversable-0.1.5`, `comonad-5.0.10`, all pinned by
  upstream nightly-2026-11-22 in `nix/stackage-914-snapshot.nix`)
  was missing from `packages/status.json`, leaving the overlay at
  117 packages. All five are `pure` `shim-required`
  (library-attributed CPP): `StateVar` library CPP over
  base/stm/transformers; `distributive` library CPP (template_haskell
  is test-only); `contravariant` library CPP (the main
  `Data.Functor.Contravariant` module ships in base-4.22, so the
  package exposes Compose/Divisible/Generic; StateVar under the
  default flag); `indexed-traversable` library CPP (4 exposed
  WithIndex.* modules + CoerceCompat/GhcList/WithIndex internals);
  `comonad` library CPP (default flags containers/distributive/
  indexed-traversable on, tagged on). All five sdists were fetched
  from Hackage, SRI-verified with `nix hash file --sri` against the
  snapshot pins, library modules compiled cleanly with store GHC
  9.14.1 `--make -j2 -O0` (8 stm + 1 StateVar + 1 tagged +
  2 distributive + 3 contravariant + 7 indexed-traversable +
  15 comonad + Main in one combined --make, zero errors;
  pre-existing upstream warnings only), and a combined driver
  printed deterministic output (`wave16-distributive`,
  `wave16-contravariant`, `wave16-divisible`, `wave16-indexed`,
  `wave16-statevar`, `wave16-comonad`, exit 0, stable across reruns).
  `assoc-1.1.1` stays un-admitted: its `.cabal` bound
  (`base >=4.12 && <4.21`) rejects the pinned base-4.22, so
  `bifunctors`/`profunctors`/`semigroupoids` (all hard-require
  `assoc`) stay honestly blocked alongside `doctest-parallel` and
  `ghc-exactprint` (GHC 9.12 AST API).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave16RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after).
- `Wave16PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 16 package's real scan evidence classify
  exactly to the overlay's classification, and every Wave 16 SRI pin
  matches its nix oracle verbatim.
- `Wave16NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and pinned-but-wrong
  versions plus bound-blocked packages are refused overlay entry.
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
# classification, overlay category, overlay license)
WAVE16_PINNED = (
    ("StateVar", "1.2.2", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("distributive", "0.6.3", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("contravariant", "1.5.6", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("indexed-traversable", "0.1.5", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-2-Clause"),
    ("comonad", "5.0.10", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
)

WAVE16_HASHES = {
    "StateVar": "sha256-Xks52jlWVqWYJ7AoBQiq/ccDNXmLUOXW/VJZYCYlGCU=",
    "distributive": "sha256-rusCiiPbn5sHPiSmvXZrebnVjCtAewa/MylsJ+kmS6o=",
    "contravariant": "sha256-ZfMmA1TuX9Hyx//FTP+Z0it5TCVPBTc0l5rTeCDm7+M=",
    "indexed-traversable": "sha256-ZCNZfTUorGbFS+qrn1QIQpwKKbjLmMRaFkXyVa73/vA=",
    "comonad": "sha256-6XOd8r9ZRJWAYqTqc73jvzXAh5zuCUTt9/Bb6/mT+cE=",
}

WAVE16_DRIVER_TOKENS = {
    "StateVar": ("wave16-statevar=42",),
    "distributive": ("wave16-distributive=Identity [1,2,3]",),
    "contravariant": ("wave16-contravariant=True", "wave16-divisible=True"),
    "indexed-traversable": ("wave16-indexed=[10,21]",),
    "comonad": ("wave16-comonad=7",),
}

# Packages deliberately refused Wave 16 entry: assoc's .cabal bound
# (base >=4.12 && <4.21) rejects the pinned base-4.22, transitively
# blocking bifunctors/profunctors/semigroupoids; doctest-parallel and
# ghc-exactprint stay locked to the GHC 9.12 AST API (per Wave 13).
WAVE16_BLOCKED = ("assoc", "bifunctors", "profunctors", "semigroupoids",
                  "doctest-parallel", "ghc-exactprint")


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
    tmp = Path(tempfile.mkdtemp(prefix="wave16-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave16RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def test_wave16_packages_present_with_hash_and_license(self):
        # R13: the five comonad-closure packages were absent entirely.
        for name, version, _nix_rel, _want_class, _want_cat, want_lic in WAVE16_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                key = (name, version)
                self.assertIn(key, self.by_version, f"{name}-{version} missing (R13)")
                entry = self.by_version[key]
                self.assertEqual(entry["sha256"], WAVE16_HASHES[name])
                self.assertEqual(entry["license"], want_lic)

    def test_wave16_categories_and_classifications(self):
        for name, version, _nix_rel, want_class, want_cat, _want_lic in WAVE16_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave16_scanner_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat, _want_lic in WAVE16_PINNED:
            with self.subTest(package=name):
                notes = self.by_version[(name, version)]["notes"]
                self.assertIn("scanner(", notes,
                              f"{name} lacks scanner evidence in notes")
                self.assertIn("library-attributed", notes,
                              f"{name} lacks library-attributed verdict")

    def test_wave16_driver_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat, _want_lic in WAVE16_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave16 driver printed",
                              self.by_version[(name, version)]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave16_driver_tokens_in_notes(self):
        for name, tokens in WAVE16_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    version = next(v for n, v, _, _, _, _ in WAVE16_PINNED
                                   if n == name)
                    self.assertIn(token,
                                  self.by_version[(name, version)]["notes"],
                                  f"{name} notes lack exact token {token!r}")

    def test_statevar_closure_noted(self):
        notes = self.by_version[("StateVar", "1.2.2")]["notes"]
        self.assertIn("stm", notes)
        self.assertIn("transformers", notes)

    def test_distributive_tagged_flag_noted(self):
        notes = self.by_version[("distributive", "0.6.3")]["notes"]
        self.assertIn("tagged", notes)
        self.assertIn("template_haskell", notes)

    def test_contravariant_base_split_noted(self):
        # The 9.14-relevant split: base ships the class, the package
        # exposes the combinators; StateVar rides the default flag.
        notes = self.by_version[("contravariant", "1.5.6")]["notes"]
        self.assertIn("base-4.22", notes)
        self.assertIn("StateVar", notes)

    def test_indexed_traversable_modules_noted(self):
        notes = self.by_version[("indexed-traversable", "0.1.5")]["notes"]
        self.assertIn("WithIndex", notes)
        self.assertIn("CoerceCompat", notes)

    def test_comonad_default_flags_noted(self):
        notes = self.by_version[("comonad", "5.0.10")]["notes"]
        self.assertIn("distributive", notes)
        self.assertIn("indexed-traversable", notes)
        self.assertIn("containers", notes)


class Wave16PositiveTest(unittest.TestCase):
    """Valid Wave 16 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def assert_wave16_shape(self, name: str, version: str,
                            files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        want = self.by_version[(name, version)]["classification"]
        self.assertEqual(report["classification"], want,
                         f"{name}-{version} shape diverged from overlay verdict")

    def test_statevar_cpp_shape(self):
        # A CPP module over base/stm/transformers stays shim-required,
        # like src/Data/StateVar.hs.
        self.assert_wave16_shape("StateVar", "1.2.2", {
            "src/Data/StateVar.hs": (
                "module Data.StateVar where\n"
                "{-# LANGUAGE CPP #-}\n"
                "x = 1\n"),
        })

    def test_distributive_cpp_shape(self):
        # A CPP module stays shim-required, like
        # src/Data/Distributive.hs (TH elsewhere does not leak into
        # the library verdict).
        self.assert_wave16_shape("distributive", "0.6.3", {
            "src/Data/Distributive.hs": (
                "module Data.Distributive where\n"
                "{-# LANGUAGE CPP #-}\n"
                "x = 1\n"),
            "tests/GenericsSpec.hs": (
                "module GenericsSpec where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        })

    def test_contravariant_cpp_shape(self):
        # CPP combinators stay shim-required, like
        # src/Data/Functor/Contravariant/Divisible.hs.
        self.assert_wave16_shape("contravariant", "1.5.6", {
            "src/Data/Functor/Contravariant/Divisible.hs": (
                "module Data.Functor.Contravariant.Divisible where\n"
                "{-# LANGUAGE CPP #-}\n"
                "x = 1\n"),
        })

    def test_indexed_traversable_cpp_shape(self):
        # CPP WithIndex modules stay shim-required, like
        # src/Data/Functor/WithIndex.hs.
        self.assert_wave16_shape("indexed-traversable", "0.1.5", {
            "src/Data/Functor/WithIndex.hs": (
                "module Data.Functor.WithIndex where\n"
                "{-# LANGUAGE CPP #-}\n"
                "x = 1\n"),
        })

    def test_comonad_cpp_shape(self):
        # CPP comonad transformers stay shim-required, like
        # src/Control/Comonad/Trans/Env.hs.
        self.assert_wave16_shape("comonad", "5.0.10", {
            "src/Control/Comonad/Trans/Env.hs": (
                "module Control.Comonad.Trans.Env where\n"
                "{-# LANGUAGE CPP #-}\n"
                "x = 1\n"),
        })

    def test_wave16_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat, _want_lic in WAVE16_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_version[(name, version)]["sha256"],
                                 pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave16NegativeTest(unittest.TestCase):
    """Adversarial Wave 16 inputs fail closed, never silently pure/shim."""

    def test_prim_smuggled_into_comonad_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Control/Comonad.hs": (
                "module Control.Comonad where\n"
                "{-# LANGUAGE CPP #-}\n"),
            "src/Control/Comonad/Bad.hs": (
                "module Control.Comonad.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_distributive_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Distributive.hs": (
                "module Data.Distributive where\nf x = x\n"),
            "cbits/dist-bad.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_statevar_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/StateVar.hs": (
                "module Data.StateVar where\nf x = x\n"),
            "cbits/sv_fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_ghc_api_smuggled_into_indexed_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Functor/WithIndex.hs": (
                "module Data.Functor.WithIndex where\n"
                "import GHC.StgToCmm.Monad\n"),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_ghc_api", report["surfaces"])

    def test_th_only_package_never_pure(self):
        # Template Haskell staging alone forces shim-required, never
        # unchanged-pure.
        report = scanner.scan_directory(write_tree({
            "src/Data/THOnly.hs": (
                "module Data.THOnly where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("template_haskell", report["surfaces"])

    def test_bound_blocked_packages_refused_overlay_entry(self):
        # assoc-1.1.1's .cabal bound (base >=4.12 && <4.21) rejects the
        # pinned base-4.22, transitively blocking bifunctors,
        # profunctors, and semigroupoids; doctest-parallel and
        # ghc-exactprint stay locked to the GHC 9.12 AST API.
        by_name = {p["name"] for p in load_overlay()["packages"]}
        for name in WAVE16_BLOCKED:
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")

    def test_wave16_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 16.
        by_version = {(p["name"], p["version"])
                      for p in load_overlay()["packages"]}
        for name, version in (("StateVar", "1.2.1"),
                              ("distributive", "0.6.2"),
                              ("contravariant", "1.5.5"),
                              ("indexed-traversable", "0.1.4"),
                              ("comonad", "5.0.9")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
