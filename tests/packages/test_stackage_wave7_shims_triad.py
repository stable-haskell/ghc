# SPDX-License-Identifier: Apache-2.0
"""Wave 7 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R4: Stackage Wave 7 packages `prettyprinter-1.7.2`,
  `tagged-0.8.10`, `xhtml-3000.2.2.1`, `exceptions-0.10.11`,
  `happy-lib-2.1.7`, and `happy-2.1.7`
  (all pinned in `nix/stackage-914-snapshot.nix`) were missing from
  `packages/status.json`. Four are `pure` (`xhtml` is `unchanged-pure`;
  `prettyprinter` is library-attributed `shim-required [cpp]`;
  `tagged`/`exceptions` are library-attributed
  `shim-required [cpp, template_haskell]` with the TH surface
  documented per-module) and two are `build-tool`
  (`happy-lib` library-attributed `shim-required [cpp]`, `happy`
  executable `shim-required [cpp]`). All six sdists were SRI-verified
  against the snapshot pin, library modules compiled cleanly with
  store GHC 9.14.1, and a combined driver printed deterministic output
  (`prettyprinter=1 2`, `tagged=42`, `xhtml=<h1>wave7</h1>`,
  `exceptions=Right 7`, `happylib=(Prio LeftAssoc 3,No)`,
  `happy=2.1.7`; the linked `happy` binary also prints `2.1.7`
  for `--numeric-version`).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave7RegressionTest`: exact failing-first reproducers (fail before the
  fix, pass after).
- `Wave7PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 7 package's real scan evidence classify exactly
  to the overlay's classification, and every Wave 7 SRI pin matches its
  nix oracle verbatim.
- `Wave7NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and unpinned packages
  (`semigroups`, wrong Wave 7 versions) are refused overlay entry.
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
WAVE7_PINNED = (
    ("prettyprinter", "1.7.2", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("tagged", "0.8.10", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("xhtml", "3000.2.2.1", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure"),
    ("exceptions", "0.10.11", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("happy-lib", "2.1.7", "nix/stackage-914-snapshot.nix",
     "shim-required", "build-tool"),
    ("happy", "2.1.7", "nix/stackage-914-snapshot.nix",
     "shim-required", "build-tool"),
)

WAVE7_HASHES = {
    "prettyprinter": "sha256-8E62/YZVEq2Gctoei/zqHDhFCfwvZixBt6w514mHBu4=",
    "tagged": "sha256-F+95HrTK8xSjtLFYgnoPH0tpXCokrwh18J49jBD1bF0=",
    "xhtml": "sha256-XMhpAT7MB/9os/hzwKt/A7lD/X+hbW+HJdRgGy+faSQ=",
    "exceptions": "sha256-UaUvFv313OZSdV33OvNQSgPf2tvxpC8NvERLP/z3b+w=",
    "happy-lib": "sha256-9iWyxKPytfr6PFYPqHV1AsyN6D2ahMJpL8lDOAkA8mk=",
    "happy": "sha256-njkPCrCC0R1GWY9iFbL26CUwWXIYYPgQgkCQkVMtfio=",
}

WAVE7_DRIVER_TOKENS = {
    "prettyprinter": "prettyprinter=1 2",
    "tagged": "tagged=42",
    "xhtml": "xhtml=<h1>wave7</h1>",
    "exceptions": "exceptions=Right 7",
    "happy-lib": "happylib=(Prio LeftAssoc 3,No)",
    "happy": "happy=2.1.7",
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
    tmp = Path(tempfile.mkdtemp(prefix="wave7-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave7RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def test_prettyprinter_present_with_snapshot_hash(self):
        # R4: prettyprinter-1.7.2 was absent from the overlay.
        self.assertIn("prettyprinter", self.by_name,
                      "prettyprinter missing from overlay (R4)")
        entry = self.by_name["prettyprinter"]
        self.assertEqual(entry["version"], "1.7.2")
        self.assertEqual(entry["sha256"], WAVE7_HASHES["prettyprinter"])

    def test_tagged_present_with_snapshot_hash(self):
        # R4: tagged-0.8.10 was absent from the overlay.
        self.assertIn("tagged", self.by_name, "tagged missing from overlay (R4)")
        entry = self.by_name["tagged"]
        self.assertEqual(entry["version"], "0.8.10")
        self.assertEqual(entry["sha256"], WAVE7_HASHES["tagged"])

    def test_xhtml_present_with_snapshot_hash(self):
        # R4: xhtml-3000.2.2.1 was absent from the overlay.
        self.assertIn("xhtml", self.by_name, "xhtml missing from overlay (R4)")
        entry = self.by_name["xhtml"]
        self.assertEqual(entry["version"], "3000.2.2.1")
        self.assertEqual(entry["sha256"], WAVE7_HASHES["xhtml"])

    def test_exceptions_present_with_snapshot_hash(self):
        # R4: exceptions-0.10.11 was absent from the overlay.
        self.assertIn("exceptions", self.by_name,
                      "exceptions missing from overlay (R4)")
        entry = self.by_name["exceptions"]
        self.assertEqual(entry["version"], "0.10.11")
        self.assertEqual(entry["sha256"], WAVE7_HASHES["exceptions"])

    def test_happy_lib_present_with_snapshot_hash(self):
        # R4: happy-lib-2.1.7 was absent from the overlay.
        self.assertIn("happy-lib", self.by_name,
                      "happy-lib missing from overlay (R4)")
        entry = self.by_name["happy-lib"]
        self.assertEqual(entry["version"], "2.1.7")
        self.assertEqual(entry["sha256"], WAVE7_HASHES["happy-lib"])

    def test_happy_present_with_snapshot_hash(self):
        # R4: happy-2.1.7 was absent from the overlay.
        self.assertIn("happy", self.by_name, "happy missing from overlay (R4)")
        entry = self.by_name["happy"]
        self.assertEqual(entry["version"], "2.1.7")
        self.assertEqual(entry["sha256"], WAVE7_HASHES["happy"])

    def test_wave7_categories_and_classifications(self):
        for name, _version, _nix_rel, want_class, want_cat in WAVE7_PINNED:
            with self.subTest(package=name):
                entry = self.by_name[name]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["native_deps"], [],
                                 f"{name} must declare no native deps")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave7_scanner_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE7_PINNED:
            with self.subTest(package=name):
                self.assertIn("scanner(", self.by_name[name]["notes"],
                              f"{name} lacks scanner evidence in notes")

    def test_wave7_driver_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE7_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave7 driver printed", self.by_name[name]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave7_driver_tokens_in_notes(self):
        for name, token in WAVE7_DRIVER_TOKENS.items():
            with self.subTest(package=name):
                self.assertIn(token, self.by_name[name]["notes"],
                              f"{name} notes lack exact driver token {token!r}")

    def test_tagged_library_th_documented(self):
        # The library TH surface must be attributed to
        # src/Data/Proxy/TH.hs (behind flag(template-haskell)), never
        # left as an unexplained whole-tree finding; the core
        # src/Data/Tagged.hs is CPP-only.
        notes = self.by_name["tagged"]["notes"]
        self.assertIn("Data/Proxy/TH.hs", notes)
        self.assertIn("flag(template-haskell)", notes)
        self.assertIn("library-attributed", notes)

    def test_exceptions_library_th_documented(self):
        # The library TH surface must be attributed to the TH import in
        # src/Control/Monad/Catch.hs with its matching cabal build-dep.
        notes = self.by_name["exceptions"]["notes"]
        self.assertIn("Language.Haskell.TH.Syntax", notes)
        self.assertIn("library-attributed", notes)

    def test_happy_lib_ndi_and_stubs_documented(self):
        # The ProduceCode bird-track layout requirement and the
        # Happy.Paths autogen stub must be recorded, not silently built.
        notes = self.by_name["happy-lib"]["notes"]
        self.assertIn("NondecreasingIndentation", notes)
        self.assertIn("Happy.Paths stub", notes)

    def test_happy_executable_documented(self):
        # The happy executable needs sandbox staging at build time (like
        # alex/hsc2hs) and its Main.lhs is literate Haskell.
        notes = self.by_name["happy"]["notes"]
        self.assertIn("sandbox staging", notes)
        self.assertIn("Main.lhs", notes)


class Wave7PositiveTest(unittest.TestCase):
    """Valid Wave 7 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def assert_wave7_shape(self, name: str, files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        self.assertEqual(report["classification"], self.by_name[name]["classification"],
                         f"{name} shape diverged from overlay verdict")

    def test_prettyprinter_library_cpp_shape(self):
        self.assert_wave7_shape("prettyprinter", {
            "src/Prettyprinter.hs": "module Prettyprinter where\n{-# LANGUAGE CPP #-}\n#define X 1\n",
            "src/Prettyprinter/Internal.hs": "module Prettyprinter.Internal where\n{-# LANGUAGE CPP #-}\n",
        })

    def test_prettyprinter_app_th_shape(self):
        # App-only TH keeps the whole tree shim-required (never pure),
        # matching the overlay's whole-tree/library-attributed split.
        report = scanner.scan_directory(write_tree({
            "src/Prettyprinter.hs": "module Prettyprinter where\n{-# LANGUAGE CPP #-}\n",
            "app/GenerateReadme.hs": "module GenerateReadme where\n{-# LANGUAGE TemplateHaskell #-}\n$(return [])\n",
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("template_haskell", report["surfaces"])
        self.assertIn("cpp", report["surfaces"])

    def test_tagged_core_cpp_shape(self):
        self.assert_wave7_shape("tagged", {
            "src/Data/Tagged.hs": "module Data.Tagged where\n{-# LANGUAGE CPP #-}\nnewtype Tagged s b = Tagged b\n",
        })

    def test_tagged_th_module_shape(self):
        # Data.Proxy.TH uses TH quotes: library-attributed TH keeps the
        # package shim-required, never pure.
        report = scanner.scan_directory(write_tree({
            "src/Data/Tagged.hs": "module Data.Tagged where\n{-# LANGUAGE CPP #-}\n",
            "src/Data/Proxy/TH.hs": "module Data.Proxy.TH where\n{-# LANGUAGE CPP, TemplateHaskellQuotes #-}\nimport Language.Haskell.TH\n",
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("template_haskell", report["surfaces"])

    def test_xhtml_pure_shape(self):
        self.assert_wave7_shape("xhtml", {
            "Text/XHtml.hs": "module Text.XHtml where\nf x = x\n",
            "Text/XHtml/Internals.hs": "module Text.XHtml.Internals where\ng x = x\n",
        })

    def test_exceptions_cpp_th_shape(self):
        self.assert_wave7_shape("exceptions", {
            "src/Control/Monad/Catch.hs": "module Control.Monad.Catch where\n{-# LANGUAGE CPP #-}\nimport Language.Haskell.TH.Syntax (Q)\n",
        })

    def test_happy_lib_frontend_cpp_shape(self):
        self.assert_wave7_shape("happy-lib", {
            "frontend/src/Happy/Frontend/ParseMonad.hs": "module Happy.Frontend.ParseMonad where\n{-# LANGUAGE CPP #-}\n",
            "grammar/src/Happy/Grammar/ExpressionWithHole.hs": "module Happy.Grammar.ExpressionWithHole where\ng x = x\n",
        })

    def test_happy_cabal_cpp_shape(self):
        # The happy executable registers CPP through its .cabal
        # default-extensions; the .lhs driver itself is unscanned.
        self.assert_wave7_shape("happy", {
            "happy.cabal": "cabal-version: 2.4\nname: happy\nversion: 2.1.7\nexecutable happy\n  default-extensions: CPP\n",
        })

    def test_wave7_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat in WAVE7_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_name[name]["sha256"], pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave7NegativeTest(unittest.TestCase):
    """Adversarial Wave 7 inputs fail closed, never silently pure."""

    def test_prim_smuggled_into_prettyprinter_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Prettyprinter.hs": "module Prettyprinter where\n{-# LANGUAGE CPP #-}\nforeign import prim \"p\" p :: Int# -> Int#\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_xhtml_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Text/XHtml.hs": "module Text.XHtml where\nf x = x\n",
            "cbits/xhtml.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_happy_lib_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "frontend/src/Happy/Frontend/ParseMonad.hs": "module Happy.Frontend.ParseMonad where\n{-# LANGUAGE CPP #-}\n",
            "cbits/gen.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_prim_smuggled_into_tagged_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Tagged.hs": "module Data.Tagged where\n{-# LANGUAGE CPP #-}\nforeign import prim \"p\" p :: Int# -> Int#\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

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

    def test_wave7_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 7.
        by_name = {(p["name"], p["version"]) for p in load_overlay()["packages"]}
        for name, version in (("tagged", "0.8.9"), ("prettyprinter", "1.7.1"),
                              ("xhtml", "3000.2.2.0"), ("exceptions", "0.10.10")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_name)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
