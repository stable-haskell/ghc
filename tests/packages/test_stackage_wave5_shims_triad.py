# SPDX-License-Identifier: Apache-2.0
"""Wave 5 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the two overlay defects repaired in this slice:

- Regression R1: Stackage Wave 5 packages `Diff-1.0.2` and `dlist-1.0`
  (pinned in `nix/stackage-914-snapshot.nix`) were missing from
  `packages/status.json`.
- Regression R2: `zlib-0.7.1.0` was classified `ffi-allowlisted`, but its
  real hash-verified sources use CPP over FFI in library modules
  (`scanner(zlib-0.7.1.0.tar.gz): shim-required [cpp, ordinary_ffi]`),
  and declare the system `z` library.

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave5RegressionTest`: exact failing-first reproducers (fail before the
  fix, pass after).
- `Wave5PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 5 package's real scan evidence classify exactly to
  the overlay's classification, and every Wave 5 SRI pin matches its nix
  oracle verbatim.
- `Wave5NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure, and unpinned packages
  (`cborg`, pantry-tree only, no SRI sdist pin) are refused overlay entry.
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

WAVE5 = ("Diff", "dlist", "transformers", "mtl", "bytestring", "zlib", "cborg")

# (name, version, nix pin file holding the SRI hash, overlay classification)
WAVE5_PINNED = (
    ("Diff", "1.0.2", "nix/stackage-914-snapshot.nix", "unchanged-pure"),
    ("dlist", "1.0", "nix/stackage-914-snapshot.nix", "shim-required"),
    ("zlib", "0.7.1.0", "nix/cabal-bootstrap-hackage.nix", "shim-required"),
)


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
    tmp = Path(tempfile.mkdtemp(prefix="wave5-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave5RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defects."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def test_diff_present_with_snapshot_hash(self):
        # R1: Diff-1.0.2 was absent from the overlay.
        self.assertIn("Diff", self.by_name, "Diff missing from overlay (R1)")
        entry = self.by_name["Diff"]
        self.assertEqual(entry["version"], "1.0.2")
        self.assertEqual(entry["sha256"],
                         "sha256-zX4m09Xr9/LBp1Ja6+JR+8v/7ipjYttjS0viO541TYU=")

    def test_dlist_present_with_snapshot_hash(self):
        # R1: dlist-1.0 was absent from the overlay.
        self.assertIn("dlist", self.by_name, "dlist missing from overlay (R1)")
        entry = self.by_name["dlist"]
        self.assertEqual(entry["version"], "1.0")
        self.assertEqual(entry["sha256"],
                         "sha256-Fz1jcyi7Fz/MNl8w0p/0qUKSoeDlVYrrPfwR3oFRARU=")

    def test_zlib_is_shim_required(self):
        # R2: zlib was ffi-allowlisted despite CPP-over-FFI library sources.
        entry = self.by_name["zlib"]
        self.assertEqual(entry["classification"], "shim-required",
                         "zlib misclassified (R2): real sources use CPP over FFI")
        self.assertIn("z", entry["native_deps"],
                      "zlib must record its declared system z library (R2)")

    def test_wave5_scanner_evidence_notes(self):
        for name in ("Diff", "dlist", "zlib"):
            with self.subTest(package=name):
                self.assertIn("scanner(", self.by_name[name]["notes"],
                              f"{name} lacks scanner evidence in notes")


class Wave5PositiveTest(unittest.TestCase):
    """Valid Wave 5 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def assert_wave5_shape(self, name: str, files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        self.assertEqual(report["classification"], self.by_name[name]["classification"],
                         f"{name} shape diverged from overlay verdict")

    def test_diff_pure_shape(self):
        self.assert_wave5_shape("Diff", {
            "Data/Algorithm/Diff.hs": "module Data.Algorithm.Diff where\ngetDiff a b = []\n",
            "Diff.cabal": "cabal-version: 2.4\nname: Diff\nversion: 1.0.2\nlibrary\n",
        })

    def test_dlist_cpp_shape(self):
        self.assert_wave5_shape("dlist", {
            "Data/DList.hs": "module Data.DList where\n{-# LANGUAGE CPP #-}\n#define X 1\n",
            "dlist.cabal": "cabal-version: 2.4\nname: dlist\nversion: 1.0\nlibrary\n",
        })

    def test_transformers_cpp_shape(self):
        self.assert_wave5_shape("transformers", {
            "Control/Monad/Trans/Class.hs": "module Control.Monad.Trans.Class where\n{-# LANGUAGE CPP #-}\nclass MonadTrans t where\n",
        })

    def test_mtl_pure_shape(self):
        self.assert_wave5_shape("mtl", {
            "Control/Monad/State.hs": "module Control.Monad.State where\nf x = x\n",
        })

    def test_bytestring_prim_shape(self):
        self.assert_wave5_shape("bytestring", {
            "Data/ByteString/Internal.hs": "module Data.ByteString.Internal where\nforeign import prim \"p\" p :: Int# -> Int#\n",
        })

    def test_zlib_hsc_ffi_shape(self):
        self.assert_wave5_shape("zlib", {
            "Codec/Compression/Zlib/Stream.hsc": "module Codec.Compression.Zlib.Stream where\n{-# LANGUAGE CPP, ForeignFunctionInterface #-}\nforeign import ccall unsafe \"z\" c_z :: Int -> IO Int\n",
            "zlib.cabal": "cabal-version: 2.4\nname: zlib\nversion: 0.7.1.0\nlibrary\n  c-sources: cbits-extra/hs-zlib.c\n",
        })

    def test_wave5_sri_pins_match_nix_oracles(self):
        # Version-exact lookup: since Wave 14 the overlay may carry several
        # versions of one name (bootstrap + snapshot pins side by side).
        by_version = {(p["name"], p["version"]): p
                      for p in load_overlay()["packages"]}
        for name, version, nix_rel, _want in WAVE5_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertIn((name, version), by_version,
                              f"{name}-{version} missing from overlay")
                self.assertEqual(by_version[(name, version)]["sha256"],
                                 pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave5NegativeTest(unittest.TestCase):
    """Adversarial Wave 5 inputs fail closed, never silently pure."""

    def test_prim_smuggled_into_diff_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Data/Algorithm/Diff.hs": "module Data.Algorithm.Diff where\nforeign import prim \"p\" p :: Int# -> Int#\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_dlist_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Data/DList.hs": "module Data.DList where\n{-# LANGUAGE CPP #-}\n",
            "cbits/x.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_th_plus_prim_precedence_holds(self):
        report = scanner.scan_directory(write_tree({
            "T.hs": "module T where\n{-# LANGUAGE TemplateHaskell #-}\n$(return [])\nforeign import prim \"p\" p :: Int# -> Int#\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")

    def test_cborg_unpinned_refused_overlay_entry(self):
        # cborg-0.2.10.0 has only a pantry-tree snapshot entry (no SRI
        # sdist pin in either nix oracle), so the overlay must refuse it
        # until a nix-lane SRI prefetch pin exists. Guards against adding
        # an unverifiable package.
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        self.assertNotIn("cborg", by_name, "cborg must stay out without an SRI pin")
        for nix_rel in ("nix/stackage-914-snapshot.nix",
                        "nix/cabal-bootstrap-hackage.nix"):
            pins = load_nix_pins(nix_rel)
            self.assertNotIn(("cborg", "0.2.10.0"), pins,
                             f"cborg unexpectedly SRI-pinned in {nix_rel}")


if __name__ == "__main__":
    unittest.main()
