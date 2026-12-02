# SPDX-License-Identifier: Apache-2.0
"""Wave 20 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R17: the upstream nightly-2026-11-22 random/serialization
  closure (`void-0.7.4`, `primitive-0.9.1.0`, `MonadRandom-0.6.2.1`,
  `tf-random-0.5`, `cereal-0.5.8.3`) was missing from
  `packages/status.json`, leaving the overlay at 139 packages.
  `primitive` is `unsupported-private-rts` (library declares
  `UnliftedFFITypes`/`GHCForeignImportPrim` and foreign-imports
  `hsprimitive_memset_*` from bundled `cbits/primitive-memops.c`,
  INV-FFI-003, like `random-1.3.1`); the other four are `pure`
  (`void`, `MonadRandom`, `tf-random`) or `bytes-text` (`cereal`)
  `shim-required` (library-attributed CPP: `__GLASGOW_HASKELL__`/`SAFE`
  gates, `MIN_VERSION_random` guards, a GHC<=6.06-only dead FFI
  import, and a bundled Threefish C source). All five sdists were
  fetched from Hackage, SRI-verified with `nix hash file --sri`
  (`primitive` additionally byte-identical to the offline
  `/nix/store` tarball via `cmp`; the fetched `random-1.3.1` and the
  offline `splitmix-0.1.3.2` support sdists hash exactly to their
  existing overlay pins), library modules compiled cleanly with store
  GHC 9.14.1 `--make -j2 -O0` (1 void + 5 primitive + 2 MonadRandom +
  3 tf-random + 4 cereal + 6 random + 3 splitmix + Main in one
  combined 25-unit build, exit 0; one benign pre-existing upstream
  Safe/GND wart only), and a combined driver printed deterministic
  output (`wave20-void=Nothing`, `wave20-primitive=(65,66,2)`,
  `wave20-monadrandom=1275548033995301424`,
  `wave20-tfrandom=7862492757634903638`,
  `wave20-cereal=Right 42`, exit 0, stable across reruns).
  `MIN_VERSION_random`/`MIN_VERSION_primitive` for the source-built
  support libraries plus `HAVE_KEEPALIVE` are supplied via a
  cabal-identical `-optP-include` macros header (installed-package
  macros come from GHC itself); `cbits/threefish_block.c` and
  `cbits/primitive-memops.c` are compiled by xcrun clang (`SDKROOT`,
  oracle RTS headers) and linked. Admitting `primitive` unblocks the
  wave19-blocked `MonadRandom` (`Control/Monad/Trans/Random/Lazy.hs`
  + `Strict.hs` import `Control.Monad.Primitive (PrimMonad)`).
  `assoc-1.1.1` stays un-admitted: its `.cabal` bound
  (`base >=4.12 && <4.21`) rejects the pinned base-4.22, so
  `bifunctors`/`profunctors`/`semigroupoids` stay honestly blocked
  alongside `doctest-parallel` and `ghc-exactprint` (GHC 9.12 AST
  API), `unliftio-core-0.2.1.0` (`base <4.17`) and
  `old-locale-1.0.0.7` (`base <4.9`); the Wave 18/19 probes
  `vector-stream`/`data-fix`/`fail`/`foldable1-classes-compat` and
  `indexed-traversable-instances` (needs unadmitted `vector`) stay
  out as well.

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave20RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after; the pre-change tree is resolved via the
  R17 marker commit, falling back to HEAD while uncommitted).
- `Wave20PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 20 package's real scan evidence classify
  exactly to the overlay's classification, and every Wave 20 SRI
  matches its lane-verified Hackage hash.
- `Wave20NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and pinned-but-wrong
  versions plus bound-blocked packages are refused overlay entry.
"""
import json
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import package_surface_scanner as scanner

# (name, version, overlay classification, overlay category, overlay
# license). None of the five are pinned in
# nix/stackage-914-snapshot.nix: that 101-entry file is exhausted
# (only the honestly-blocked doctest-parallel/ghc-exactprint are
# missing from the overlay), so the SRIs below are the lane-verified
# `nix hash file --sri` hashes of the Hackage sdists, whose versions
# are dictated by upstream nightly-2026-11-22.
WAVE20_PINNED = (
    ("void", "0.7.4", "shim-required", "pure", "BSD-3-Clause"),
    ("primitive", "0.9.1.0", "unsupported-private-rts", "pure", "BSD-3-Clause"),
    ("MonadRandom", "0.6.2.1", "shim-required", "pure", "BSD-3-Clause"),
    ("tf-random", "0.5", "shim-required", "pure", "BSD-3-Clause"),
    ("cereal", "0.5.8.3", "shim-required", "bytes-text", "BSD-3-Clause"),
)

WAVE20_HASHES = {
    "void": "sha256-Yf95CWHts0/WU+YvnzcCB5L0FvMpsS6HVJFp5/Yk/fk=",
    "primitive": "sha256-RLTeQYE8e8Xbilf4fDYSoGm2UIaUYmi6FlCXJS69PXY=",
    "MonadRandom": "sha256-sxA7R1+mz00U7xsbzgtLAAJtcLaOiEKs/oe4lOSxeLY=",
    "tf-random": "sha256-LjDOwCezE8nheU0yZjXY/F95tr9udYCrSwAYba3IhRA=",
    "cereal": "sha256-mZBSIGYbJuW9kRML2XclVJOGCKWx1xckCm6zMRIeD2o=",
}

WAVE20_DRIVER_TOKENS = {
    "void": ("wave20-void=Nothing",),
    "primitive": ("wave20-primitive=(65,66,2)",),
    "MonadRandom": ("wave20-monadrandom=1275548033995301424",),
    "tf-random": ("wave20-tfrandom=7862492757634903638",),
    "cereal": ("wave20-cereal=Right 42",),
}

# Packages deliberately refused Wave 20 entry: assoc-1.1.1's .cabal
# bound (base >=4.12 && <4.21) rejects the pinned base-4.22,
# transitively blocking bifunctors, profunctors, and semigroupoids;
# doctest-parallel and ghc-exactprint stay locked to the GHC 9.12 AST
# API; unliftio-core-0.2.1.0 (base >=4.9 && <4.17) and
# old-locale-1.0.0.7 (base >=4.2 && <4.9) bounds reject base-4.22;
# the Wave 18 probes vector-stream (base <4.20), data-fix (base
# <4.21), fail (base <4.9), and foldable1-classes-compat (base <4.22)
# stay bound-blocked at base-4.22, and
# indexed-traversable-instances needs the unadmitted vector package.
# MonadRandom is NOT blocked: it is admitted this wave once primitive
# lands (Control.Monad.Primitive (PrimMonad)).
WAVE20_BLOCKED = ("assoc", "bifunctors", "profunctors", "semigroupoids",
                  "doctest-parallel", "ghc-exactprint",
                  "unliftio-core", "old-locale", "vector-stream",
                  "data-fix", "fail", "foldable1-classes-compat",
                  "indexed-traversable-instances")

# R17 marker: unique to the Wave 20 overlay entries (quote-free so it
# matches the raw JSON bytes). The pre-change tree is the marker
# commit's first parent; while the fix is still uncommitted (no marker
# commit yet) the parent is HEAD itself.
R17_MARKER = "wave20-tfrandom=7862492757634903638"


def resolve_pre_change_commit() -> str:
    """Resolve the pre-R17 tree: marker commit's parent, else HEAD."""
    r = subprocess.run(
        ["git", "log", "-n", "1", "--format=%P",
         "-S", R17_MARKER, "--", "packages/status.json"],
        capture_output=True, text=True, cwd=ROOT)
    parents = (r.stdout or "").strip().split()
    if r.returncode == 0 and parents and parents[0] != "":
        return parents[0]
    r = subprocess.run(["git", "rev-parse", "HEAD"],
                       capture_output=True, text=True, cwd=ROOT)
    return r.stdout.strip()


def load_overlay_at(commit: str) -> dict:
    raw = subprocess.run(
        ["git", "show", f"{commit}:packages/status.json"],
        capture_output=True, text=True, cwd=ROOT,
        check=True).stdout
    return json.loads(raw)


def load_overlay() -> dict:
    return json.loads((ROOT / "packages" / "status.json").read_text())


def write_tree(files: dict[str, str]) -> Path:
    tmp = Path(tempfile.mkdtemp(prefix="wave20-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave20RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def test_wave20_packages_present_with_hash_and_license(self):
        # R17: the five random/serialization-closure packages were absent.
        for name, version, _want_class, _want_cat, want_lic in WAVE20_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                key = (name, version)
                self.assertIn(key, self.by_version, f"{name}-{version} missing (R17)")
                entry = self.by_version[key]
                self.assertEqual(entry["sha256"], WAVE20_HASHES[name])
                self.assertEqual(entry["license"], want_lic)

    def test_wave20_categories_and_classifications(self):
        for name, version, want_class, want_cat, _want_lic in WAVE20_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave20_scanner_evidence_notes(self):
        for name, version, _want_class, _want_cat, _want_lic in WAVE20_PINNED:
            with self.subTest(package=name):
                notes = self.by_version[(name, version)]["notes"]
                self.assertIn("scanner(", notes,
                              f"{name} lacks scanner evidence in notes")

    def test_wave20_driver_evidence_notes(self):
        for name, version, _want_class, _want_cat, _want_lic in WAVE20_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave20 driver printed",
                              self.by_version[(name, version)]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave20_driver_tokens_in_notes(self):
        for name, tokens in WAVE20_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    version = next(v for n, v, _, _, _ in WAVE20_PINNED
                                   if n == name)
                    self.assertIn(token,
                                  self.by_version[(name, version)]["notes"],
                                  f"{name} notes lack exact token {token!r}")

    def test_wave20_absent_pre_change(self):
        # Failing-first characterization: the R17 defect is exactly that
        # the pre-change tree lacks all five admissions (overlay at 139).
        pre = load_overlay_at(resolve_pre_change_commit())["packages"]
        by_version = {(p["name"], p["version"]) for p in pre}
        for name, version, _, _, _ in WAVE20_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version,
                                 f"{name}-{version} unexpectedly pre-admitted")
        self.assertEqual(len(pre), 139,
                         "pre-change overlay must be the 139-package Wave 19 tree")

    def test_void_unsafe_gate_noted(self):
        # The CPP gate selects Unsafe.Coerce only under GHC without
        # the safe flag; Data.Void itself comes from base.
        notes = self.by_version[("void", "0.7.4")]["notes"]
        self.assertIn("Unsafe.Coerce", notes)
        self.assertIn("base-4.22", notes)

    def test_primitive_rev1_and_memops_noted(self):
        # Hackage rev1 (not the sdist) widens base past 4.22; the C
        # shim is foreign-imported through its own header.
        notes = self.by_version[("primitive", "0.9.1.0")]["notes"]
        self.assertIn("rev1", notes)
        self.assertIn("primitive-memops", notes)
        self.assertIn("INV-FFI-003", notes)
        self.assertIn("HAVE_KEEPALIVE", notes)

    def test_monadrandom_primmonad_unblock_noted(self):
        # This admission unblocks the wave19-blocked MonadRandom: the
        # Lazy/Strict transformers consume Control.Monad.Primitive.
        notes = self.by_version[("MonadRandom", "0.6.2.1")]["notes"]
        self.assertIn("Control.Monad.Primitive", notes)
        self.assertIn("PrimMonad", notes)
        self.assertIn("MIN_VERSION_random", notes)

    def test_tfrandom_threefish_noted(self):
        # The bundled Threefish C source is compiled and linked; the
        # Haskell side reaches it through skein.h.
        notes = self.by_version[("tf-random", "0.5")]["notes"]
        self.assertIn("threefish_block.c", notes)
        self.assertIn("Threefish_256_Process_Block", notes)
        self.assertIn("xcrun clang", notes)

    def test_cereal_dead_ffi_noted(self):
        # The only FFI surface is compiled out on every supported GHC
        # (GHC 9.14 >> 6.06), and fail is likewise dead code.
        notes = self.by_version[("cereal", "0.5.8.3")]["notes"]
        self.assertIn("stg_uncheckedShiftL64", notes)
        self.assertIn("6.06", notes)
        self.assertIn("fail", notes)


class Wave20PositiveTest(unittest.TestCase):
    """Valid Wave 20 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def assert_wave20_shape(self, name: str, version: str,
                            files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        want = self.by_version[(name, version)]["classification"]
        self.assertEqual(report["classification"], want,
                         f"{name}-{version} shape diverged from overlay verdict")

    def test_void_cpp_shape(self):
        # __GLASGOW_HASKELL__-gated CPP stays shim-required, like
        # src/Data/Void/Unsafe.hs.
        self.assert_wave20_shape("void", "0.7.4", {
            "src/Data/Void/Unsafe.hs": (
                "module Data.Void.Unsafe where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if !defined(SAFE) && defined(__GLASGOW_HASKELL__)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_primitive_prim_shape(self):
        # foreign import prim stays unsupported-private-rts, like
        # Data/Primitive/Internal/Operations.hs.
        self.assert_wave20_shape("primitive", "0.9.1.0", {
            "Data/Primitive/Internal/Operations.hs": (
                "module Data.Primitive.Internal.Operations where\n"
                "{-# LANGUAGE MagicHash, UnboxedTuples #-}\n"
                "{-# LANGUAGE GHCForeignImportPrim, UnliftedFFITypes #-}\n"
                'foreign import prim "a" f :: Int# -> Int#\n'),
        })

    def test_monadrandom_cpp_shape(self):
        # MIN_VERSION_random CPP stays shim-required, like
        # Control/Monad/Trans/Random/Strict.hs.
        self.assert_wave20_shape("MonadRandom", "0.6.2.1", {
            "Control/Monad/Trans/Random/Strict.hs": (
                "module Control.Monad.Trans.Random.Strict where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_random(1,2,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_tfrandom_ffi_shape(self):
        # A bundled-C foreign import plus CPP stays shim-required,
        # like src/System/Random/TF/Gen.hs + Init.hs (ordinary_ffi
        # without prim/RTS surfaces never escalates past
        # shim-required).
        self.assert_wave20_shape("tf-random", "0.5", {
            "src/System/Random/TF/Gen.hs": (
                "module System.Random.TF.Gen where\n"
                'foreign import ccall unsafe "skein.h f" f'
                " :: Int -> IO Int\n"),
            "src/System/Random/TF/Init.hs": (
                "module System.Random.TF.Init where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,9,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_cereal_dead_ffi_shape(self):
        # Even a preprocessor-gated FFI import is syntactic surface and
        # stays shim-required, like src/Data/Serialize/Get.hs.
        self.assert_wave20_shape("cereal", "0.5.8.3", {
            "src/Data/Serialize/Get.hs": (
                "module Data.Serialize.Get where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if __GLASGOW_HASKELL__ <= 606\n"
                'foreign import ccall unsafe "g" g'
                " :: Int -> IO Int\n"
                "#endif\n"),
        })

    def test_wave20_sri_match_lane_verified_hashes(self):
        for name, version, _want_class, _want_cat, _want_lic in WAVE20_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["sha256"], WAVE20_HASHES[name],
                                 f"hash drift for {name}-{version}")

    def test_wave20_absent_from_exhausted_snapshot_nix(self):
        # The 101-entry snapshot oracle is exhausted: only the
        # honestly-blocked doctest-parallel/ghc-exactprint are missing
        # from the overlay, so the Wave 20 sdists come from Hackage
        # directly (SRI-verified in-lane) rather than snapshot pins.
        nix_text = (ROOT / "nix" / "stackage-914-snapshot.nix").read_text()
        rows = re.findall(
            r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', nix_text)
        snapshot = set()
        for key, _url, _want in rows:
            m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", key)
            self.assertIsNotNone(m, f"unparseable snapshot nix key {key}")
            snapshot.add((m.group(1), m.group(2)))
        for name, version, _, _, _ in WAVE20_PINNED:
            with self.subTest(package=name):
                self.assertNotIn((name, version), snapshot,
                                 f"{name}-{version} unexpectedly snapshot-pinned")


class Wave20NegativeTest(unittest.TestCase):
    """Adversarial Wave 20 inputs fail closed, never silently pure/shim."""

    def test_prim_smuggled_into_void_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Void/Unsafe.hs": (
                "module Data.Void.Unsafe where\nf x = x\n"),
            "src/Data/Void/Bad.hs": (
                "module Data.Void.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_monadrandom_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Control/Monad/Trans/Random/Strict.hs": (
                "module Control.Monad.Trans.Random.Strict where\nf x = x\n"),
            "cbits/mr-bad.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_tfrandom_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/System/Random/TF/Gen.hs": (
                "module System.Random.TF.Gen where\nf x = x\n"),
            "cbits/tf_fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_ghc_api_smuggled_into_cereal_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Serialize/Get.hs": (
                "module Data.Serialize.Get where\n"
                "import GHC.StgToCmm.Monad\n"),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_ghc_api", report["surfaces"])

    def test_th_only_package_never_pure(self):
        # Template Haskell staging alone forces shim-required, never
        # unchanged-pure.
        report = scanner.scan_directory(write_tree({
            "src/Data/TFOnly.hs": (
                "module Data.TFOnly where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("template_haskell", report["surfaces"])

    def test_bound_blocked_packages_refused_overlay_entry(self):
        # assoc-1.1.1's .cabal bound (base >=4.12 && <4.21) rejects the
        # pinned base-4.22, transitively blocking bifunctors,
        # profunctors, and semigroupoids; doctest-parallel and
        # ghc-exactprint stay locked to the GHC 9.12 AST API;
        # unliftio-core (base <4.17) and old-locale (base <4.9)
        # bounds reject base-4.22; the Wave 18 probes vector-stream
        # (base <4.20), data-fix (base <4.21), fail (base <4.9), and
        # foldable1-classes-compat (base <4.22) bounds reject
        # base-4.22, and indexed-traversable-instances needs the
        # unadmitted vector package. MonadRandom is deliberately NOT
        # blocked: this wave admits it once primitive lands.
        by_name = {p["name"] for p in load_overlay()["packages"]}
        for name in WAVE20_BLOCKED:
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")

    def test_wave20_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without lane verification must not alias
        # Wave 20.
        by_version = {(p["name"], p["version"])
                      for p in load_overlay()["packages"]}
        for name, version in (("void", "0.7.3"),
                              ("primitive", "0.9.0.0"),
                              ("MonadRandom", "0.6.2"),
                              ("tf-random", "0.4"),
                              ("cereal", "0.5.8.2")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version)


if __name__ == "__main__":
    unittest.main()
