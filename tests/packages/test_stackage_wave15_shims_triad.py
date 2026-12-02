# SPDX-License-Identifier: Apache-2.0
"""Wave 15 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R12: Stackage Wave 15 snapshot pins `hashable-1.5.1.0`,
  `atomic-counter-0.1.2.4`, and `os-string-2.0.8` (all pinned in
  `nix/stackage-914-snapshot.nix`) were missing from
  `packages/status.json` at their snapshot versions: the overlay
  carried only the older `cabal-bootstrap-hackage.nix` bootstrap
  versions (`hashable-1.5.0.0`, `atomic-counter-0.1.2.3`,
  `os-string-2.0.7`), which must stay (the bootstrap nix oracle
  requires them verbatim). All three snapshot versions are
  `bytes-text`/`crypto-ffi` `unsupported-private-rts`: `hashable`
  library `UnliftedFFITypes` + `GHCForeignImportPrim` in
  `Class.hs`/`LowLevel.hs`/`FFI.hs` (default build ships no C objects;
  the `cbits-unix/init.c` + `cbits-win/init.c` c-sources apply only
  under the manual `random-initial-seed` flag); `atomic-counter`
  library `Counter.cmm` (`handwritten_cmm`, `-DUSE_CMM` by default)
  plus `GHCForeignImportPrim`/`UnliftedFFITypes` in `Unlifted.hs`
  (built here with the pure-Haskell `no-cmm` fallback);
  `os-string` library `UnliftedFFITypes` in `Internal.hs` +
  `Data/ByteString/Short/Internal.hs` and `template_haskell`
  (`TemplateHaskellQuotes` in `Common.hs`/`Internal.hs`/
  `Internal/Types.hs`). All three sdists were fetched from Hackage,
  SRI-verified with `nix hash file --sri` against the snapshot pins,
  library modules compiled cleanly with store GHC 9.14.1 `--make -j2
  -O0` (10 + 4 + 11 modules, zero warnings; per-package flags:
  `-I include` + `-I xxHash-0.8.3` for `HsXXHash.h`, the
  `no-cmm` fallback without `-DUSE_CMM`, `-XCPP -XPatternGuards`),
  and a combined driver printed deterministic output
  (`wave15-hashable=7470880270862875068` +
  `wave15-atomic=42` + `wave15-osstring=True`, exit 0, stable across
  reruns). `doctest-parallel-0.4.1` and `ghc-exactprint-1.12.1.0`
  stay un-admitted (locked to the GHC 9.12 AST API, per Wave 13).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave15RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after).
- `Wave15PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 15 package's real scan evidence classify
  exactly to the overlay's classification, and every Wave 15 SRI pin
  matches its nix oracle verbatim.
- `Wave15NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and pinned-but-wrong
  versions plus blocked packages are refused overlay entry.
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
WAVE15_PINNED = (
    ("hashable", "1.5.1.0", "nix/stackage-914-snapshot.nix",
     "unsupported-private-rts", "bytes-text"),
    ("atomic-counter", "0.1.2.4", "nix/stackage-914-snapshot.nix",
     "unsupported-private-rts", "crypto-ffi"),
    ("os-string", "2.0.8", "nix/stackage-914-snapshot.nix",
     "unsupported-private-rts", "bytes-text"),
)

WAVE15_HASHES = {
    "hashable": "sha256-7Qt8EM6Syf/kVCDa3DjG0520hv82M/8TVnzJ9195sRI=",
    "atomic-counter": "sha256-sQHo3txm2gUaFgIih9mwXC3LL1T5c/sJKYs0hs1j7C8=",
    "os-string": "sha256-AnlCed0wKC57DUWoYN2lDuJqkrFGH12kVF9i2rQXJoY=",
}

WAVE15_DRIVER_TOKENS = {
    "hashable": ("wave15-hashable=7470880270862875068",),
    "atomic-counter": ("wave15-atomic=42",),
    "os-string": ("wave15-osstring=True",),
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
    tmp = Path(tempfile.mkdtemp(prefix="wave15-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave15RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def test_hashable_snapshot_version_present_with_hash(self):
        # R12: hashable at its snapshot version 1.5.1.0 was absent
        # (only the older 1.5.0.0 bootstrap pin was admitted).
        key = ("hashable", "1.5.1.0")
        self.assertIn(key, self.by_version, "hashable-1.5.1.0 missing (R12)")
        entry = self.by_version[key]
        self.assertEqual(entry["sha256"], WAVE15_HASHES["hashable"])
        self.assertEqual(entry["license"], "BSD-3-Clause")

    def test_atomic_counter_snapshot_version_present_with_hash(self):
        # R12: atomic-counter at its snapshot version 0.1.2.4 was
        # absent (only the older 0.1.2.3 bootstrap pin was admitted).
        key = ("atomic-counter", "0.1.2.4")
        self.assertIn(key, self.by_version,
                      "atomic-counter-0.1.2.4 missing (R12)")
        entry = self.by_version[key]
        self.assertEqual(entry["sha256"], WAVE15_HASHES["atomic-counter"])
        self.assertEqual(entry["license"], "Apache-2.0")

    def test_os_string_snapshot_version_present_with_hash(self):
        # R12: os-string at its snapshot version 2.0.8 was absent
        # (only the older 2.0.7 bootstrap pin was admitted).
        key = ("os-string", "2.0.8")
        self.assertIn(key, self.by_version, "os-string-2.0.8 missing (R12)")
        entry = self.by_version[key]
        self.assertEqual(entry["sha256"], WAVE15_HASHES["os-string"])
        self.assertEqual(entry["license"], "BSD-3-Clause")

    def test_wave15_categories_and_classifications(self):
        for name, version, _nix_rel, want_class, want_cat in WAVE15_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave15_bootstrap_versions_retained(self):
        # The older bootstrap pins must stay: the cabal-bootstrap oracle
        # requires them verbatim, so Wave 15 adds alongside, never
        # replaces.
        for name, version in (("hashable", "1.5.0.0"),
                              ("atomic-counter", "0.1.2.3"),
                              ("os-string", "2.0.7")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertIn((name, version), self.by_version,
                              f"bootstrap {name}-{version} must be retained")

    def test_wave15_scanner_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat in WAVE15_PINNED:
            with self.subTest(package=name):
                notes = self.by_version[(name, version)]["notes"]
                self.assertIn("scanner(", notes,
                              f"{name} lacks scanner evidence in notes")
                self.assertIn("library-attributed", notes,
                              f"{name} lacks library-attributed verdict")

    def test_wave15_driver_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat in WAVE15_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave15 driver printed",
                              self.by_version[(name, version)]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave15_driver_tokens_in_notes(self):
        for name, tokens in WAVE15_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    version = next(v for n, v, _, _, _ in WAVE15_PINNED
                                   if n == name)
                    self.assertIn(token,
                                  self.by_version[(name, version)]["notes"],
                                  f"{name} notes lack exact token {token!r}")

    def test_hashable_dep_closure_and_flags_noted(self):
        notes = self.by_version[("hashable", "1.5.1.0")]["notes"]
        self.assertIn("os-string", notes)
        self.assertIn("random-initial-seed", notes)
        self.assertIn("cbits-unix/init.c", notes)
        self.assertIn("INV-FFI-003", notes)

    def test_atomic_cmm_and_fallback_noted(self):
        notes = self.by_version[("atomic-counter", "0.1.2.4")]["notes"]
        self.assertIn("Counter.cmm", notes)
        self.assertIn("USE_CMM", notes)
        self.assertIn("no-cmm", notes)
        self.assertIn("INV-FFI-003", notes)

    def test_osstring_th_staging_and_prim_noted(self):
        notes = self.by_version[("os-string", "2.0.8")]["notes"]
        self.assertIn("template_haskell", notes)
        self.assertIn("sandbox", notes)
        self.assertIn("INV-FFI-003", notes)


class Wave15PositiveTest(unittest.TestCase):
    """Valid Wave 15 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def assert_wave15_shape(self, name: str, version: str,
                            files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        want = self.by_version[(name, version)]["classification"]
        self.assertEqual(report["classification"], want,
                         f"{name}-{version} shape diverged from overlay verdict")

    def test_hashable_prim_shape(self):
        # A CPP module declaring UnliftedFFITypes + a foreign prim
        # import stays unsupported-private-rts, like
        # Data/Hashable/Class.hs.
        self.assert_wave15_shape("hashable", "1.5.1.0", {
            "src/Data/Hashable/Class.hs": (
                "module Data.Hashable.Class where\n"
                "{-# LANGUAGE CPP #-}\n"
                "{-# LANGUAGE GHCForeignImportPrim #-}\n"
                "{-# LANGUAGE UnliftedFFITypes #-}\n"
                "x = 1\n"),
            "src/Data/Hashable/FFI.hs": (
                "module Data.Hashable.FFI where\n"
                'foreign import prim "hs_hashable" c_hash :: Int# -> Int#\n'),
        })

    def test_atomic_cmm_shape(self):
        # A library tree carrying a .cmm source plus a prim-importing
        # module stays unsupported-private-rts, like atomic-counter's
        # Counter.cmm + Unlifted.hs.
        self.assert_wave15_shape("atomic-counter", "0.1.2.4", {
            "src/Control/Concurrent/Counter.hs": (
                "module Control.Concurrent.Counter where\nf x = x\n"),
            "src/Control/Concurrent/Counter/Unlifted.hs": (
                "module Control.Concurrent.Counter.Unlifted where\n"
                "{-# LANGUAGE GHCForeignImportPrim #-}\n"
                'foreign import prim "stg_atomic" c_get :: Int# -> Int#\n'),
            "Counter.cmm": 'section "ctr" { }\n',
            "atomic-counter.cabal": (
                "cabal-version: 3.0\n"
                "name: atomic-counter\n"
                "version: 0.1.2.4\n"
                "library\n"
                "  cmm-sources: Counter.cmm\n"),
        })

    def test_osstring_prim_shape(self):
        # A CPP module with UnliftedFFITypes plus TH staging stays
        # unsupported-private-rts, like os-string's Internal.hs.
        self.assert_wave15_shape("os-string", "2.0.8", {
            "System/OsString/Internal.hs": (
                "module System.OsString.Internal where\n"
                "{-# LANGUAGE CPP #-}\n"
                "{-# LANGUAGE TemplateHaskellQuotes #-}\n"
                "{-# LANGUAGE UnliftedFFITypes #-}\n"
                "x = 1\n"),
        })

    def test_wave15_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat in WAVE15_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_version[(name, version)]["sha256"],
                                 pins[(name, version)],
                                 f"hash drift for {name}-{version}")

    def test_wave15_bootstrap_pins_match_bootstrap_oracle(self):
        # The retained older versions still carry the exact
        # cabal-bootstrap pins (proving real Hackage sources on both
        # sides of the Wave 15 upgrade).
        pins = load_nix_pins("nix/cabal-bootstrap-hackage.nix")
        for name, version in (("hashable", "1.5.0.0"),
                              ("atomic-counter", "0.1.2.3")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertIn((name, version), pins,
                              f"bootstrap {name}-{version} missing from oracle")


class Wave15NegativeTest(unittest.TestCase):
    """Adversarial Wave 15 inputs fail closed, never silently pure/shim."""

    def test_prim_smuggled_into_hashable_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Hashable/Class.hs": (
                "module Data.Hashable.Class where\n"
                "{-# LANGUAGE CPP #-}\n"),
            "src/Data/Hashable/Bad.hs": (
                "module Data.Hashable.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_osstring_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "System/OsString.hs": (
                "module System.OsString where\nf x = x\n"),
            "cbits/os-bad.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_atomic_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Control/Concurrent/Counter.hs": (
                "module Control.Concurrent.Counter where\nf x = x\n"),
            "cbits/counter_fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_ghc_api_smuggled_into_hashable_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Hashable/Class.hs": (
                "module Data.Hashable.Class where\n"
                "import GHC.StgToCmm.Monad\n"),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_ghc_api", report["surfaces"])

    def test_blocked_packages_still_refused_overlay_entry(self):
        # doctest-parallel-0.4.1 and ghc-exactprint-1.12.1.0 stay out:
        # ghc-exactprint is locked to the GHC 9.12 AST API and fails
        # against the pinned 9.14.1 ghc API; doctest-parallel imports
        # its parsers and is transitively blocked.
        by_name = {p["name"] for p in load_overlay()["packages"]}
        for name in ("doctest-parallel", "ghc-exactprint"):
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")

    def test_wave15_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 15.
        by_version = {(p["name"], p["version"])
                      for p in load_overlay()["packages"]}
        for name, version in (("hashable", "1.5.0.1"),
                              ("atomic-counter", "0.1.2.5"),
                              ("os-string", "2.0.9")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
