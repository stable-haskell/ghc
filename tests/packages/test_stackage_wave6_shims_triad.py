# SPDX-License-Identifier: Apache-2.0
"""Wave 6 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R3: Stackage Wave 6 packages `call-stack-0.4.0`,
  `unbounded-delays-0.1.1.1`, `transformers-compat-0.7.2`,
  `HUnit-1.6.2.0`, `syb-0.7.4`, and `utf8-string-1.0.2`
  (all pinned in `nix/stackage-914-snapshot.nix`) were missing from
  `packages/status.json`. Every addition is `pure` /
  library-attributed `shim-required [cpp]` (CPP only, zero C/primop
  blockers); `transformers-compat` whole-tree `template_haskell` is
  test-only (`tests/GenericsTypes.hs`) and recorded separately in its
  notes. All six sdists were SRI-verified against the snapshot pin,
  library modules compiled cleanly with store GHC 9.14.1, and a combined
  driver printed deterministic output
  (`callsite=myCall`, `delayed`, `timeout=Just 42`, `state=42`,
  `hunit=1/0/0`, `syb=(False,1)`, `utf8=True`).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave6RegressionTest`: exact failing-first reproducers (fail before the
  fix, pass after).
- `Wave6PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 6 package's real scan evidence classify exactly
  to the overlay's classification, and every Wave 6 SRI pin matches its
  nix oracle verbatim.
- `Wave6NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and unpinned packages
  (`semigroups`, wrong Wave 6 versions) are refused overlay entry.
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

# (name, version, nix pin file holding the SRI hash, overlay classification)
WAVE6_PINNED = (
    ("call-stack", "0.4.0", "nix/stackage-914-snapshot.nix", "shim-required"),
    ("unbounded-delays", "0.1.1.1", "nix/stackage-914-snapshot.nix", "shim-required"),
    ("transformers-compat", "0.7.2", "nix/stackage-914-snapshot.nix", "shim-required"),
    ("HUnit", "1.6.2.0", "nix/stackage-914-snapshot.nix", "shim-required"),
    ("syb", "0.7.4", "nix/stackage-914-snapshot.nix", "shim-required"),
    ("utf8-string", "1.0.2", "nix/stackage-914-snapshot.nix", "shim-required"),
)

WAVE6_HASHES = {
    "call-stack": "sha256-QwvPijQE9+VTGVc8C4B7E1aUbwyPKJuz2a+yecY2uHs=",
    "unbounded-delays": "sha256-Wa1+U7/jL/vw5wOzFJDUHRTHDkdF7UnorfWS7WjdYYU=",
    "transformers-compat": "sha256-tixzBMnzy8lGPQc5qoXLlInyF+oJK51iXUF1FPvMnWo=",
    "HUnit": "sha256-sLdTiHH/wFhIb8AHQIhtLzFy+PpoaZNr/oOl4QvXRKs=",
    "syb": "sha256-3crKmD9noXDAz9vQN6Jod5iA4vm1f5MTXqzLauTF2j8=",
    "utf8-string": "sha256-7kjeradgA3ByjEFWywAkQd53DQEhrjOmgTmp7ZwZsJo=",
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
    tmp = Path(tempfile.mkdtemp(prefix="wave6-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave6RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def test_call_stack_present_with_snapshot_hash(self):
        # R3: call-stack-0.4.0 was absent from the overlay.
        self.assertIn("call-stack", self.by_name, "call-stack missing from overlay (R3)")
        entry = self.by_name["call-stack"]
        self.assertEqual(entry["version"], "0.4.0")
        self.assertEqual(entry["sha256"], WAVE6_HASHES["call-stack"])

    def test_unbounded_delays_present_with_snapshot_hash(self):
        # R3: unbounded-delays-0.1.1.1 was absent from the overlay.
        self.assertIn("unbounded-delays", self.by_name,
                      "unbounded-delays missing from overlay (R3)")
        entry = self.by_name["unbounded-delays"]
        self.assertEqual(entry["version"], "0.1.1.1")
        self.assertEqual(entry["sha256"], WAVE6_HASHES["unbounded-delays"])

    def test_transformers_compat_present_with_snapshot_hash(self):
        # R3: transformers-compat-0.7.2 was absent from the overlay.
        self.assertIn("transformers-compat", self.by_name,
                      "transformers-compat missing from overlay (R3)")
        entry = self.by_name["transformers-compat"]
        self.assertEqual(entry["version"], "0.7.2")
        self.assertEqual(entry["sha256"], WAVE6_HASHES["transformers-compat"])

    def test_hunit_present_with_snapshot_hash(self):
        # R3: HUnit-1.6.2.0 was absent from the overlay.
        self.assertIn("HUnit", self.by_name, "HUnit missing from overlay (R3)")
        entry = self.by_name["HUnit"]
        self.assertEqual(entry["version"], "1.6.2.0")
        self.assertEqual(entry["sha256"], WAVE6_HASHES["HUnit"])

    def test_syb_present_with_snapshot_hash(self):
        # R3: syb-0.7.4 was absent from the overlay.
        self.assertIn("syb", self.by_name, "syb missing from overlay (R3)")
        entry = self.by_name["syb"]
        self.assertEqual(entry["version"], "0.7.4")
        self.assertEqual(entry["sha256"], WAVE6_HASHES["syb"])

    def test_utf8_string_present_with_snapshot_hash(self):
        # R3: utf8-string-1.0.2 was absent from the overlay.
        self.assertIn("utf8-string", self.by_name,
                      "utf8-string missing from overlay (R3)")
        entry = self.by_name["utf8-string"]
        self.assertEqual(entry["version"], "1.0.2")
        self.assertEqual(entry["sha256"], WAVE6_HASHES["utf8-string"])

    def test_wave6_all_pure_shim_required_cpp_only(self):
        for name, _version, _nix_rel, want in WAVE6_PINNED:
            with self.subTest(package=name):
                entry = self.by_name[name]
                self.assertEqual(entry["category"], "pure",
                                 f"{name} must be pure")
                self.assertEqual(entry["classification"], want,
                                 f"{name} misclassified")
                self.assertEqual(entry["native_deps"], [],
                                 f"{name} must declare no native deps")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave6_scanner_evidence_notes(self):
        for name, _version, _nix_rel, _want in WAVE6_PINNED:
            with self.subTest(package=name):
                self.assertIn("scanner(", self.by_name[name]["notes"],
                              f"{name} lacks scanner evidence in notes")

    def test_wave6_driver_evidence_notes(self):
        for name, _version, _nix_rel, _want in WAVE6_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave6 driver printed", self.by_name[name]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_transformers_compat_test_only_th_documented(self):
        # The whole-tree template_haskell surface must be attributed to
        # tests, never to the [cpp]-only library.
        notes = self.by_name["transformers-compat"]["notes"]
        self.assertIn("template_haskell is test-only", notes)
        self.assertIn("library-attributed", notes)


class Wave6PositiveTest(unittest.TestCase):
    """Valid Wave 6 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def assert_wave6_shape(self, name: str, files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        self.assertEqual(report["classification"], self.by_name[name]["classification"],
                         f"{name} shape diverged from overlay verdict")

    def test_call_stack_cpp_shape(self):
        self.assert_wave6_shape("call-stack", {
            "src/Data/CallStack.hs": "module Data.CallStack where\n{-# LANGUAGE CPP #-}\n#define X 1\n",
            "call-stack.cabal": "cabal-version: 2.4\nname: call-stack\nversion: 0.4.0\nlibrary\n",
        })

    def test_unbounded_delays_cpp_shape(self):
        self.assert_wave6_shape("unbounded-delays", {
            "Control/Concurrent/Thread/Delay.hs": "module Control.Concurrent.Thread.Delay where\n{-# LANGUAGE CPP #-}\n",
            "Control/Concurrent/Timeout.hs": "module Control.Concurrent.Timeout where\n{-# LANGUAGE CPP #-}\n",
        })

    def test_transformers_compat_library_cpp_shape(self):
        self.assert_wave6_shape("transformers-compat", {
            "src/Control/Monad/Trans/Instances.hs": "module Control.Monad.Trans.Instances where\n{-# LANGUAGE CPP #-}\n",
        })

    def test_transformers_compat_test_th_shape(self):
        # Test-only TH keeps the whole tree shim-required (never pure),
        # matching the overlay's whole-tree/library-attributed split.
        report = scanner.scan_directory(write_tree({
            "src/Control/Monad/Trans/Instances.hs": "module Control.Monad.Trans.Instances where\n{-# LANGUAGE CPP #-}\n",
            "tests/GenericsTypes.hs": "module GenericsTypes where\n{-# LANGUAGE TemplateHaskell #-}\n$(return [])\n",
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("template_haskell", report["surfaces"])
        self.assertIn("cpp", report["surfaces"])

    def test_hunit_cpp_shape(self):
        self.assert_wave6_shape("HUnit", {
            "src/Test/HUnit/Base.hs": "module Test.HUnit.Base where\n{-# LANGUAGE CPP #-}\n",
            "src/Test/HUnit/Lang.hs": "module Test.HUnit.Lang where\n{-# LANGUAGE CPP #-}\n",
        })

    def test_syb_cpp_shape(self):
        self.assert_wave6_shape("syb", {
            "src/Data/Generics.hs": "module Data.Generics where\n{-# LANGUAGE CPP #-}\n",
            "src/Data/Generics/Aliases.hs": "module Data.Generics.Aliases where\n{-# LANGUAGE CPP #-}\n",
        })

    def test_utf8_string_cpp_shape(self):
        self.assert_wave6_shape("utf8-string", {
            "Codec/Binary/UTF8/String.hs": "module Codec.Binary.UTF8.String where\n{-# LANGUAGE CPP #-}\n",
            "Data/String/UTF8.hs": "module Data.String.UTF8 where\n{-# LANGUAGE CPP #-}\n",
        })

    def test_wave6_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want in WAVE6_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_name[name]["sha256"], pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave6NegativeTest(unittest.TestCase):
    """Adversarial Wave 6 inputs fail closed, never silently pure."""

    def test_prim_smuggled_into_call_stack_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/CallStack.hs": "module Data.CallStack where\n{-# LANGUAGE CPP #-}\nforeign import prim \"p\" p :: Int# -> Int#\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_hunit_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Test/HUnit/Base.hs": "module Test.HUnit.Base where\n{-# LANGUAGE CPP #-}\n",
            "cbits/hunit.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_cpp_plus_prim_precedence_holds(self):
        report = scanner.scan_directory(write_tree({
            "Control/Concurrent/Timeout.hs": "module Control.Concurrent.Timeout where\n{-# LANGUAGE CPP #-}\nforeign import prim \"p\" p :: Int# -> Int#\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")

    def test_asm_smuggled_into_syb_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Generics.hs": "module Data.Generics where\n{-# LANGUAGE CPP #-}\n",
            "cbits/generic.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_semigroups_pinned_only_at_wave18_version(self):
        # Wave 18 fulfilled this test's entry condition (a nix-lane SRI
        # prefetch pin): exactly semigroups-0.20.1 is pinned (snapshot
        # nix only) and admitted. Every other version stays refused in
        # both oracles and overlay.
        by_version = {(p["name"], p["version"])
                      for p in load_overlay()["packages"]}
        self.assertIn(("semigroups", "0.20.1"), by_version,
                      "wave18-admitted semigroups-0.20.1 missing")
        for nix_rel in ("nix/stackage-914-snapshot.nix",
                        "nix/cabal-bootstrap-hackage.nix"):
            pins = load_nix_pins(nix_rel)
            pinned = sorted(v for (n, v) in pins if n == "semigroups")
            if nix_rel == "nix/stackage-914-snapshot.nix":
                self.assertEqual(pinned, ["0.20.1"],
                                 "snapshot nix must pin exactly semigroups-0.20.1")
            else:
                self.assertEqual(pinned, [],
                                 "bootstrap nix must not pin semigroups")

    def test_wave6_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 6.
        by_name = {(p["name"], p["version"]) for p in load_overlay()["packages"]}
        for name, version in (("tagged", "0.8.9"), ("HUnit", "1.6.1.0"),
                              ("syb", "0.7.3"), ("prettyprinter", "1.7.1")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_name)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
