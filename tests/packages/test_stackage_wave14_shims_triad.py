# SPDX-License-Identifier: Apache-2.0
"""Wave 14 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R11: Stackage Wave 14 snapshot pins `async-2.2.6`,
  `splitmix-0.1.3.2`, `directory-ospath-streaming-0.3`, `tar-0.7.2.0`,
  and `zlib-0.7.1.1` (all pinned in `nix/stackage-914-snapshot.nix`)
  were missing from `packages/status.json` at their snapshot versions:
  the overlay carried only the older `cabal-bootstrap-hackage.nix`
  bootstrap versions (`async-2.2.5`, `splitmix-0.1.3.1`,
  `directory-ospath-streaming-0.2.2`, `tar-0.6.4.0`, `zlib-0.7.1.0`),
  which must stay (the bootstrap nix oracle requires them verbatim).
  All five snapshot versions are `pure`/`compression`/
  `network-process-time` `shim-required`: `async` library CPP in
  `Control/Concurrent/Async/Internal.hs` + `Warden.hs`; `splitmix`
  library CPP + ordinary FFI (`SPLITMIX_INIT_C` selecting
  `cbits-apple/init.c` on darwin, `foreign import javascript` confined
  behind `__GHCJS__`); `directory-ospath-streaming` library CPP plus
  genuine `[osp|..|]`/`[pstr|..|]` quasiquotes staging against the
  global `filepath-1.5.4.0`; `tar` library CPP plus the genuine
  `[PS.pstr|././@LongLink|]` quasiquote in `Types.hs`; `zlib` library
  CPP + CApiFFI in `Stream.hsc` (plus `cbits-extra/hs-zlib.c` and the
  system `z` library). All five sdists were fetched from Hackage,
  SRI-verified with `nix hash file --sri` against the snapshot pins
  (as were the three scratch dep sdists `hashable-1.5.1.0`,
  `unordered-containers-0.2.21`, `atomic-counter-0.1.2.4`,
  the latter built with the pure-Haskell no-cmm fallback),
  library modules compiled cleanly with store GHC 9.14.1 `--make -j2`
  (per-package flags: exact `-DSPLITMIX_INIT_C=1` per the cabal
  `impl(ghc)` stanza, cabal-style `MIN_VERSION_base` /
  `MIN_VERSION_bytestring` emulation for `hsc2hs` against the
  4.22.0/0.12.2.0 global DB, SDK sysroot for the `zlib.h` capi stubs,
  clang for `cbits-apple/init.c` + `cbits-extra/hs-zlib.c`),
  and a combined driver printed deterministic output
  (`wave14-async=[2,4,6]` + `wave14-splitmix=1275548033995301424` +
  `wave14-stream=3` + `wave14-tar=1` + `wave14-zlib=True`, exit 0).
  `doctest-parallel-0.4.1` and `ghc-exactprint-1.12.1.0` stay
  un-admitted (locked to the GHC 9.12 AST API, per Wave 13).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave14RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after).
- `Wave14PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 14 package's real scan evidence classify exactly
  to the overlay's classification, and every Wave 14 SRI pin matches its
  nix oracle verbatim.
- `Wave14NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and pinned-but-unadmitted
  versions (scratch deps, blocked packages, near-miss versions) are
  refused overlay entry.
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
WAVE14_PINNED = (
    ("async", "2.2.6", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("splitmix", "0.1.3.2", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("directory-ospath-streaming", "0.3", "nix/stackage-914-snapshot.nix",
     "shim-required", "network-process-time"),
    ("tar", "0.7.2.0", "nix/stackage-914-snapshot.nix",
     "shim-required", "compression"),
    ("zlib", "0.7.1.1", "nix/stackage-914-snapshot.nix",
     "shim-required", "compression"),
)

WAVE14_HASHES = {
    "async": "sha256-FIVxvBiAAxASQdpsSRMdBzJOY6iO0oOoTe8ulpRZlhk=",
    "splitmix": "sha256-ph1OizD1oWUm19MRcbZ0rnkk0iB/N4Bg0TNjvYeU3ow=",
    "directory-ospath-streaming": "sha256-fobuT00XyY9JQ+o+IkRIVjhwEj4ZpdDSq0uHTvXxD0I=",
    "tar": "sha256-2E53sCgCTqz0Mk6AWqLv9EeKYknH2fJYjJcnP0G4jV4=",
    "zlib": "sha256-v5WrAe2SS+gArd6hlfulypfsafN4No9v9Ga9wpZmwcE=",
}

WAVE14_DRIVER_TOKENS = {
    "async": ("wave14-async=[2,4,6]",),
    "splitmix": ("wave14-splitmix=1275548033995301424",),
    "directory-ospath-streaming": ("wave14-stream=3",),
    "tar": ("wave14-tar=1",),
    "zlib": ("wave14-zlib=True",),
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
    tmp = Path(tempfile.mkdtemp(prefix="wave14-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave14RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def test_async_snapshot_version_present_with_hash(self):
        # R11: async at its snapshot version 2.2.6 was absent (only the
        # older 2.2.5 bootstrap pin was admitted).
        key = ("async", "2.2.6")
        self.assertIn(key, self.by_version, "async-2.2.6 missing (R11)")
        entry = self.by_version[key]
        self.assertEqual(entry["sha256"], WAVE14_HASHES["async"])
        self.assertEqual(entry["license"], "BSD-3-Clause")

    def test_splitmix_snapshot_version_present_with_hash(self):
        # R11: splitmix at its snapshot version 0.1.3.2 was absent.
        key = ("splitmix", "0.1.3.2")
        self.assertIn(key, self.by_version, "splitmix-0.1.3.2 missing (R11)")
        entry = self.by_version[key]
        self.assertEqual(entry["sha256"], WAVE14_HASHES["splitmix"])
        self.assertEqual(entry["license"], "BSD-3-Clause")

    def test_streaming_snapshot_version_present_with_hash(self):
        # R11: directory-ospath-streaming at its snapshot version 0.3
        # was absent.
        key = ("directory-ospath-streaming", "0.3")
        self.assertIn(key, self.by_version,
                      "directory-ospath-streaming-0.3 missing (R11)")
        entry = self.by_version[key]
        self.assertEqual(entry["sha256"],
                         WAVE14_HASHES["directory-ospath-streaming"])
        self.assertEqual(entry["license"], "Apache-2.0")

    def test_tar_snapshot_version_present_with_hash(self):
        # R11: tar at its snapshot version 0.7.2.0 was absent.
        key = ("tar", "0.7.2.0")
        self.assertIn(key, self.by_version, "tar-0.7.2.0 missing (R11)")
        entry = self.by_version[key]
        self.assertEqual(entry["sha256"], WAVE14_HASHES["tar"])
        self.assertEqual(entry["license"], "BSD-3-Clause")

    def test_zlib_snapshot_version_present_with_hash(self):
        # R11: zlib at its snapshot version 0.7.1.1 was absent.
        key = ("zlib", "0.7.1.1")
        self.assertIn(key, self.by_version, "zlib-0.7.1.1 missing (R11)")
        entry = self.by_version[key]
        self.assertEqual(entry["sha256"], WAVE14_HASHES["zlib"])
        self.assertEqual(entry["native_deps"], ["z"],
                         "zlib must declare the system z library")

    def test_wave14_categories_and_classifications(self):
        for name, version, _nix_rel, want_class, want_cat in WAVE14_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave14_bootstrap_versions_retained(self):
        # The older bootstrap pins must stay: the cabal-bootstrap oracle
        # requires them verbatim, so Wave 14 adds alongside, never replaces.
        for name, version in (("async", "2.2.5"),
                              ("splitmix", "0.1.3.1"),
                              ("directory-ospath-streaming", "0.2.2"),
                              ("tar", "0.6.4.0"),
                              ("zlib", "0.7.1.0")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertIn((name, version), self.by_version,
                              f"bootstrap {name}-{version} must be retained")

    def test_wave14_scanner_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat in WAVE14_PINNED:
            with self.subTest(package=name):
                notes = self.by_version[(name, version)]["notes"]
                self.assertIn("scanner(", notes,
                              f"{name} lacks scanner evidence in notes")
                self.assertIn("library-attributed", notes,
                              f"{name} lacks library-attributed verdict")

    def test_wave14_driver_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat in WAVE14_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave14 driver printed",
                              self.by_version[(name, version)]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave14_driver_tokens_in_notes(self):
        for name, tokens in WAVE14_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    version = next(v for n, v, _, _, _ in WAVE14_PINNED
                                   if n == name)
                    self.assertIn(token,
                                  self.by_version[(name, version)]["notes"],
                                  f"{name} notes lack exact token {token!r}")

    def test_async_dep_closure_noted(self):
        notes = self.by_version[("async", "2.2.6")]["notes"]
        self.assertIn("hashable", notes)
        self.assertIn("unordered-containers", notes)
        self.assertIn("Control/Concurrent/Async", notes)

    def test_splitmix_c_init_noted(self):
        notes = self.by_version[("splitmix", "0.1.3.2")]["notes"]
        self.assertIn("SPLITMIX_INIT_C", notes)
        self.assertIn("cbits-apple/init.c", notes)
        self.assertIn("__GHCJS__", notes)

    def test_streaming_qq_and_atomic_noted(self):
        notes = self.by_version[("directory-ospath-streaming", "0.3")]["notes"]
        self.assertIn("atomic-counter", notes)
        self.assertIn("no-cmm", notes)
        self.assertIn("filepath-1.5.4.0", notes)
        self.assertIn("sandbox", notes)

    def test_tar_closure_and_qq_noted(self):
        notes = self.by_version[("tar", "0.7.2.0")]["notes"]
        self.assertIn("directory-ospath-streaming", notes)
        self.assertIn("pstr", notes)
        self.assertIn("16 tar-internal", notes)
        self.assertIn("sandbox", notes)

    def test_zlib_hsc2hs_and_libz_noted(self):
        notes = self.by_version[("zlib", "0.7.1.1")]["notes"]
        self.assertIn("hsc2hs", notes)
        self.assertIn("MIN_VERSION_base", notes)
        self.assertIn("hs-zlib.c", notes)
        self.assertIn("libz", notes)


class Wave14PositiveTest(unittest.TestCase):
    """Valid Wave 14 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def assert_wave14_shape(self, name: str, version: str,
                            files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        want = self.by_version[(name, version)]["classification"]
        self.assertEqual(report["classification"], want,
                         f"{name}-{version} shape diverged from overlay verdict")

    def test_async_cpp_shape(self):
        # A CPP-placeholder module plus a cabal CPP stanza stays
        # shim-required [cpp], like Control/Concurrent/Async.
        report = scanner.scan_directory(write_tree({
            "Control/Concurrent/Async.hs": (
                "module Control.Concurrent.Async where\n"
                "{-# LANGUAGE CPP #-}\n"
                "x = 1\n"),
            "async.cabal": (
                "cabal-version: 2.4\n"
                "name: async\n"
                "version: 2.2.6\n"
                "library\n"
                "  other-extensions: CPP\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("cpp", report["surfaces"])

    def test_splitmix_ffi_shape(self):
        self.assert_wave14_shape("splitmix", "0.1.3.2", {
            "src/System/Random/SplitMix.hs": (
                "module System.Random.SplitMix where\n"
                "{-# LANGUAGE CPP #-}\n"
                "x = 1\n"),
            "src/System/Random/SplitMix/Init.hs": (
                "module System.Random.SplitMix.Init where\n"
                "foreign import ccall \"splitmix_init\" c_init :: IO Word64\n"),
            "splitmix.cabal": (
                "cabal-version: 2.4\n"
                "name: splitmix\n"
                "version: 0.1.3.2\n"
                "library\n"
                "  c-sources: cbits-apple/init.c\n"),
        })

    def test_streaming_qq_shape(self):
        # A genuine quasiquote in a library module keeps the tree
        # shim-required with template_haskell surfaced.
        report = scanner.scan_directory(write_tree({
            "src/System/Directory/OsPath/Streaming/Internal/Raw.hs": (
                "module System.Directory.OsPath.Streaming.Internal.Raw where\n"
                "{-# LANGUAGE QuasiQuotes #-}\n"
                "x = [osp|.|]\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("template_haskell", report["surfaces"])

    def test_tar_qq_shape(self):
        report = scanner.scan_directory(write_tree({
            "Codec/Archive/Tar/Types.hs": (
                "module Codec.Archive.Tar.Types where\n"
                "{-# LANGUAGE QuasiQuotes #-}\n"
                "x = [pstr|././@LongLink|]\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("template_haskell", report["surfaces"])

    def test_zlib_hsc_shape(self):
        self.assert_wave14_shape("zlib", "0.7.1.1", {
            "Codec/Compression/Zlib/Stream.hsc": (
                "module Codec.Compression.Zlib.Stream where\n"
                "{-# LANGUAGE CPP #-}\n"
                "{-# LANGUAGE CApiFFI #-}\n"
                "x = 1\n"),
        })

    def test_wave14_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat in WAVE14_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_version[(name, version)]["sha256"],
                                 pins[(name, version)],
                                 f"hash drift for {name}-{version}")

    def test_wave14_scratch_dep_sris_match_snapshot(self):
        # The three scratch dep sdists consumed by the wave14 build carry
        # the exact snapshot SRI pins (proving real Hackage sources).
        pins = load_nix_pins("nix/stackage-914-snapshot.nix")
        for name, version in (("hashable", "1.5.1.0"),
                              ("unordered-containers", "0.2.21"),
                              ("atomic-counter", "0.1.2.4")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertIn((name, version), pins,
                              f"scratch {name}-{version} missing from snapshot")


class Wave14NegativeTest(unittest.TestCase):
    """Adversarial Wave 14 inputs fail closed, never silently pure/shim."""

    def test_prim_smuggled_into_async_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Control/Concurrent/Async.hs": (
                "module Control.Concurrent.Async where\n"
                "{-# LANGUAGE CPP #-}\n"),
            "Control/Concurrent/Async/Bad.hs": (
                "module Control.Concurrent.Async.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_cmm_smuggled_into_streaming_shape_refused(self):
        # atomic-counter ships Counter.cmm; a Wave 14 streaming tree that
        # picked it up must not classify shim.
        report = scanner.scan_directory(write_tree({
            "System/Directory/OsPath/Streaming.hs": (
                "module System.Directory.OsPath.Streaming where\nf x = x\n"),
            "cbits/Counter.cmm": 'section "ctr" { }\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("handwritten_cmm", report["surfaces"])

    def test_rts_header_smuggled_into_zlib_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Codec/Compression/Zlib.hs": (
                "module Codec.Compression.Zlib where\nf x = x\n"),
            "cbits/hs-zlib-bad.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_tar_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Codec/Archive/Tar.hs": (
                "module Codec.Archive.Tar where\nf x = x\n"),
            "cbits/tar_fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_ghc_api_smuggled_into_splitmix_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/System/Random/SplitMix.hs": (
                "module System.Random.SplitMix where\n"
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

    def test_pinned_scratch_deps_refused_overlay_entry(self):
        # Wave 15 admitted hashable-1.5.1.0 and atomic-counter-0.1.2.4
        # with full compile + driver evidence, superseding the wave 14
        # refusal for those versions (like test-framework before its
        # Wave 13 admission). The graduation is asserted here; the full
        # + / - / regression triad lives in
        # test_stackage_wave15_shims_triad.py.
        by_version = {(p["name"], p["version"]): p
                      for p in load_overlay()["packages"]}
        for key in (("hashable", "1.5.1.0"),
                    ("atomic-counter", "0.1.2.4")):
            with self.subTest(package=f"{key[0]}-{key[1]}"):
                self.assertIn(key, by_version,
                              f"{key} admitted by wave 15")
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertIn(key, pins, f"{key} expected SRI-pinned in snapshot")
                self.assertEqual(by_version[key]["sha256"], pins[key],
                                 f"hash drift for {key}")
                self.assertEqual(by_version[key]["verification_status"],
                                 "scanner-verified-source",
                                 f"{key} must be scanner-verified")

    def test_wave14_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 14.
        by_version = {(p["name"], p["version"])
                      for p in load_overlay()["packages"]}
        for name, version in (("async", "2.2.4"),
                              ("splitmix", "0.1.3.0"),
                              ("directory-ospath-streaming", "0.2.1"),
                              ("tar", "0.6.5.0"),
                              ("zlib", "0.7.0.0")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
