# SPDX-License-Identifier: Apache-2.0
"""Wave 8 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R5: Stackage Wave 8 packages `colour-2.3.7`,
  `ansi-terminal-types-1.1.3`, `ansi-terminal-1.1.5`,
  `base-orphans-0.9.4`, `base-compat-0.14.1`, and `if-0.1.0.0`
  (all pinned in `nix/stackage-914-snapshot.nix`) were missing from
  `packages/status.json`. Four are `pure` `shim-required`
  (`ansi-terminal-types` and `ansi-terminal` carry only the cabal-level
  `Default-Extensions: CPP` surface on their unix sources;
  `ansi-terminal`'s FFI/C sources are confined to `os(windows)`;
  `base-orphans`/`base-compat` use real CPP in their library sources)
  and two are `pure` `unchanged-pure` (`colour`, `if`). All six sdists
  were SRI-verified against the snapshot pin (4 from `/nix/store`,
  2 fetched from Hackage), library modules compiled cleanly with
  store GHC 9.14.1, and a combined driver printed deterministic output
  (`colour=RGB {channelRed = 255, channelGreen = 0, channelBlue = 0}`,
  `ansi-types="\ESC[91m"`, `ansi="\ESC[2J"`, `ansi-hide="\ESC[?25l"`,
  `base-orphans=ok`, `base-compat=ok`, `if=yes`).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave8RegressionTest`: exact failing-first reproducers (fail before the
  fix, pass after).
- `Wave8PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 8 package's real scan evidence classify exactly
  to the overlay's classification, and every Wave 8 SRI pin matches its
  nix oracle verbatim.
- `Wave8NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and unpinned packages
  (`vector`, `lens`) plus near-miss versions are refused overlay entry.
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
WAVE8_PINNED = (
    ("colour", "2.3.7", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure"),
    ("ansi-terminal-types", "1.1.3", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("ansi-terminal", "1.1.5", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("base-orphans", "0.9.4", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("base-compat", "0.14.1", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("if", "0.1.0.0", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure"),
)

WAVE8_HASHES = {
    "colour": "sha256-HzsQVWdavk4zYoAMyb96ubkt/fIaH2yCslJhEnC+loA=",
    "ansi-terminal-types": "sha256-n8nOIVfxiJvZmk0iyfHGRYlZC+D3l8Pv5xyPoXoRpok=",
    "ansi-terminal": "sha256-nPCDzvLiuoikJfEyyKgr+pMetLDDgjKyAX+PzqLiMHM=",
    "base-orphans": "sha256-CMwoOjE1D3vSiypdMa9pPuM38lk9PnIimZty3UlUxys=",
    "base-compat": "sha256-dOZVVB5kXo/Hqt4eahtpc1Yb4LypNpvBYjqjRQGaNek=",
    "if": "sha256-KPZz6Gfb4PUTJNl/y3iEZzo0kSWTdGUgpHARaxZ6FB0=",
}

WAVE8_DRIVER_TOKENS = {
    "colour": ("colour=RGB {channelRed = 255, channelGreen = 0, channelBlue = 0}",),
    "ansi-terminal-types": ('ansi-types="\\ESC[91m"',),
    "ansi-terminal": ('ansi="\\ESC[2J"', 'ansi-hide="\\ESC[?25l"'),
    "base-orphans": ("base-orphans=ok",),
    "base-compat": ("base-compat=ok",),
    "if": ("if=yes",),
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
    tmp = Path(tempfile.mkdtemp(prefix="wave8-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave8RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def test_colour_present_with_snapshot_hash(self):
        # R5: colour-2.3.7 was absent from the overlay.
        self.assertIn("colour", self.by_name,
                      "colour missing from overlay (R5)")
        entry = self.by_name["colour"]
        self.assertEqual(entry["version"], "2.3.7")
        self.assertEqual(entry["sha256"], WAVE8_HASHES["colour"])

    def test_ansi_terminal_types_present_with_snapshot_hash(self):
        # R5: ansi-terminal-types-1.1.3 was absent from the overlay.
        self.assertIn("ansi-terminal-types", self.by_name,
                      "ansi-terminal-types missing from overlay (R5)")
        entry = self.by_name["ansi-terminal-types"]
        self.assertEqual(entry["version"], "1.1.3")
        self.assertEqual(entry["sha256"], WAVE8_HASHES["ansi-terminal-types"])

    def test_ansi_terminal_present_with_snapshot_hash(self):
        # R5: ansi-terminal-1.1.5 was absent from the overlay.
        self.assertIn("ansi-terminal", self.by_name,
                      "ansi-terminal missing from overlay (R5)")
        entry = self.by_name["ansi-terminal"]
        self.assertEqual(entry["version"], "1.1.5")
        self.assertEqual(entry["sha256"], WAVE8_HASHES["ansi-terminal"])

    def test_base_orphans_present_with_snapshot_hash(self):
        # R5: base-orphans-0.9.4 was absent from the overlay.
        self.assertIn("base-orphans", self.by_name,
                      "base-orphans missing from overlay (R5)")
        entry = self.by_name["base-orphans"]
        self.assertEqual(entry["version"], "0.9.4")
        self.assertEqual(entry["sha256"], WAVE8_HASHES["base-orphans"])

    def test_base_compat_present_with_snapshot_hash(self):
        # R5: base-compat-0.14.1 was absent from the overlay.
        self.assertIn("base-compat", self.by_name,
                      "base-compat missing from overlay (R5)")
        entry = self.by_name["base-compat"]
        self.assertEqual(entry["version"], "0.14.1")
        self.assertEqual(entry["sha256"], WAVE8_HASHES["base-compat"])

    def test_if_present_with_snapshot_hash(self):
        # R5: if-0.1.0.0 was absent from the overlay.
        self.assertIn("if", self.by_name, "if missing from overlay (R5)")
        entry = self.by_name["if"]
        self.assertEqual(entry["version"], "0.1.0.0")
        self.assertEqual(entry["sha256"], WAVE8_HASHES["if"])

    def test_wave8_categories_and_classifications(self):
        for name, _version, _nix_rel, want_class, want_cat in WAVE8_PINNED:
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

    def test_wave8_scanner_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE8_PINNED:
            with self.subTest(package=name):
                self.assertIn("scanner(", self.by_name[name]["notes"],
                              f"{name} lacks scanner evidence in notes")

    def test_wave8_driver_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE8_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave8 driver printed", self.by_name[name]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave8_driver_tokens_in_notes(self):
        for name, tokens in WAVE8_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    self.assertIn(token, self.by_name[name]["notes"],
                                  f"{name} notes lack exact driver token {token!r}")

    def test_colour_zero_surface_documented(self):
        # colour is the only Wave 8 package (besides if) with no CPP/FFI/TH
        # surface at all; the overlay must record that explicitly.
        notes = self.by_name["colour"]["notes"]
        self.assertIn("zero CPP/FFI/TH surfaces", notes)

    def test_types_cabal_cpp_attributed(self):
        # The types CPP surface lives only in the .cabal
        # Default-Extensions; both library modules are Safe and
        # directive-free — never an unexplained whole-tree finding.
        notes = self.by_name["ansi-terminal-types"]["notes"]
        self.assertIn("Default-Extensions: CPP", notes)
        self.assertIn("Safe", notes)
        self.assertIn("zero CPP directives", notes)

    def test_ansi_windows_ffi_confined(self):
        # The whole-tree FFI surface is Windows-only (win/ + c-source);
        # the unix library attribution must be recorded, never left as
        # an unexplained whole-tree finding.
        notes = self.by_name["ansi-terminal"]["notes"]
        self.assertIn("os(windows)", notes)
        self.assertIn("library-attributed", notes)
        self.assertIn("unix sources contain no CPP directives", notes)

    def test_orphans_test_only_cpp_split(self):
        # Library CPP is confined to src/Data/Orphans*.hs; the remaining
        # CPP is test-only *OrphansSpec — the whole-tree/library split
        # must be documented.
        notes = self.by_name["base-orphans"]["notes"]
        self.assertIn("src/Data/Orphans.hs", notes)
        self.assertIn("test-only", notes)

    def test_compat_duplicate_exports_noted(self):
        # The one compat build warning is pre-existing and matches the
        # pinned .cabal's own suppression flag — recorded, not hidden.
        notes = self.by_name["base-compat"]["notes"]
        self.assertIn("-Wduplicate-exports", notes)
        self.assertIn("-Wno-duplicate-exports", notes)

    def test_if_single_module_documented(self):
        notes = self.by_name["if"]["notes"]
        self.assertIn("1 library module", notes)


class Wave8PositiveTest(unittest.TestCase):
    """Valid Wave 8 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def assert_wave8_shape(self, name: str, files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        self.assertEqual(report["classification"], self.by_name[name]["classification"],
                         f"{name} shape diverged from overlay verdict")

    def test_colour_pure_shape(self):
        self.assert_wave8_shape("colour", {
            "Data/Colour.hs": "module Data.Colour where\nf x = x\n",
            "Data/Colour/Names.hs": "module Data.Colour.Names where\ng = 1\n",
        })

    def test_if_pure_shape(self):
        self.assert_wave8_shape("if", {
            "If.hs": "module If where\n(?) True x _ = x\n(?) False _ y = y\n",
        })

    def test_types_cabal_cpp_shape(self):
        # The types CPP surface is cabal-level only: a .cabal with
        # Default-Extensions: CPP plus directive-free sources keeps the
        # package shim-required [cpp], never pure.
        report = scanner.scan_directory(write_tree({
            "ansi-terminal-types.cabal": "cabal-version: 2.4\nname: ansi-terminal-types\nversion: 1.1.3\nlibrary\n  default-extensions: CPP\n",
            "src/System/Console/ANSI/Types.hs": "module System.Console.ANSI.Types where\ndata Color = Black | Red\n",
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("cpp", report["surfaces"])

    def test_ansi_unix_cpp_shape(self):
        self.assert_wave8_shape("ansi-terminal", {
            "ansi-terminal.cabal": "cabal-version: 2.4\nname: ansi-terminal\nversion: 1.1.5\nlibrary\n  default-extensions: CPP\n",
            "src/System/Console/ANSI.hs": "module System.Console.ANSI where\nf x = x\n",
            "unix/System/Console/ANSI/Internal.hs": "module System.Console.ANSI.Internal where\ng x = x\n",
        })

    def test_ansi_windows_ffi_shape(self):
        # Windows-only FFI keeps the whole tree shim-required with an
        # ordinary_ffi surface — the shape the overlay attributes to
        # os(windows).
        report = scanner.scan_directory(write_tree({
            "ansi-terminal.cabal": "cabal-version: 2.4\nname: ansi-terminal\nversion: 1.1.5\nlibrary\n  default-extensions: CPP\n",
            "win/System/Console/ANSI/Windows/Foreign.hs": 'module Foreign where\nforeign import ccall unsafe "f" f :: Int -> IO Int\n',
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("ordinary_ffi", report["surfaces"])
        self.assertIn("cpp", report["surfaces"])

    def test_orphans_library_cpp_shape(self):
        self.assert_wave8_shape("base-orphans", {
            "src/Data/Orphans.hs": "module Data.Orphans where\n{-# LANGUAGE CPP #-}\n#define X 1\n",
            "src/Data/Orphans/Prelude.hs": "module Data.Orphans.Prelude () where\n",
        })

    def test_compat_cpp_shape(self):
        self.assert_wave8_shape("base-compat", {
            "src/Data/Monoid/Compat.hs": "module Data.Monoid.Compat where\n{-# LANGUAGE CPP #-}\nimport Data.Monoid as Base hiding ((<>))\n",
            "src/Data/List/Compat.hs": "module Data.List.Compat where\n{-# LANGUAGE CPP, NoImplicitPrelude #-}\nimport Data.List as Base\n",
        })

    def test_wave8_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat in WAVE8_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_name[name]["sha256"], pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave8NegativeTest(unittest.TestCase):
    """Adversarial Wave 8 inputs fail closed, never silently pure."""

    def test_prim_smuggled_into_colour_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Data/Colour.hs": "module Data.Colour where\nf x = x\n",
            "Data/Colour/Bad.hs": 'module Data.Colour.Bad where\nforeign import prim "p" p :: Int# -> Int#\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_if_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "If.hs": "module If where\n(?) True x _ = x\n(?) False _ y = y\n",
            "cbits/if_badge.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_compat_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Monoid/Compat.hs": "module Data.Monoid.Compat where\n{-# LANGUAGE CPP #-}\n",
            "cbits/fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_th_smuggled_into_if_shape_refused(self):
        # A TH splice in an otherwise pure package must not stay pure.
        report = scanner.scan_directory(write_tree({
            "If.hs": "module If where\n{-# LANGUAGE TemplateHaskell #-}\n$(return [])\n",
        }))
        self.assertNotEqual(report["classification"], "unchanged-pure")
        self.assertIn("template_haskell", report["surfaces"])

    def test_vector_unpinned_refused_overlay_entry(self):
        # vector has no SRI sdist pin in either nix oracle, so the
        # overlay must refuse it until a nix-lane SRI prefetch pin exists.
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        self.assertNotIn("vector", by_name,
                         "vector must stay out without an SRI pin")
        for nix_rel in ("nix/stackage-914-snapshot.nix",
                        "nix/cabal-bootstrap-hackage.nix"):
            pins = load_nix_pins(nix_rel)
            self.assertFalse(any(n == "vector" for (n, _v) in pins),
                             f"vector unexpectedly SRI-pinned in {nix_rel}")

    def test_lens_unpinned_refused_overlay_entry(self):
        # lens has no SRI sdist pin in either nix oracle either.
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        self.assertNotIn("lens", by_name,
                         "lens must stay out without an SRI pin")
        for nix_rel in ("nix/stackage-914-snapshot.nix",
                        "nix/cabal-bootstrap-hackage.nix"):
            pins = load_nix_pins(nix_rel)
            self.assertFalse(any(n == "lens" for (n, _v) in pins),
                             f"lens unexpectedly SRI-pinned in {nix_rel}")

    def test_wave8_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 8.
        by_name = {(p["name"], p["version"]) for p in load_overlay()["packages"]}
        for name, version in (("colour", "2.3.6"),
                              ("ansi-terminal-types", "1.1.2"),
                              ("ansi-terminal", "1.1.4"),
                              ("base-orphans", "0.9.3"),
                              ("base-compat", "0.13.1"),
                              ("if", "0.1.0.1")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_name)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
