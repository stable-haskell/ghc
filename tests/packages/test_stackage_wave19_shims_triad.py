# SPDX-License-Identifier: Apache-2.0
"""Wave 19 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R16: the upstream nightly-2026-11-22 default/monad-stack
  closure (`clock-0.8.4`, `data-default-0.8.0.2`,
  `data-default-class-0.2.0.0`, `extensible-exceptions-0.1.1.4`,
  `transformers-base-0.4.6.1`, `mmorph-1.2.2`, `monad-control-1.0.3.1`,
  all pinned in `nix/stackage-914-snapshot.nix`) was missing from
  `packages/status.json`, leaving the overlay at 132 packages.
  `data-default-class` is `unchanged-pure` (a clean `Data.Default`
  re-export); `clock` is `ffi-allowlisted` (ordinary FFI to
  `clock_gettime` from `System/Clock.hsc`, Windows-only C sources);
  the other five are `pure` `shim-required` (library-attributed CPP:
  `MIN_VERSION_base`/`MIN_VERSION_transformers` guards,
  `__GLASGOW_HASKELL__` ladders, the `-DUSE_NEW_EXCEPTIONS` and
  `-DHS_TRANSFORMERS_BASE__ORPHANS=1` cabal stagings). All seven
  sdists were fetched from Hackage, SRI-verified with
  `nix hash file --sri` against the snapshot pins, library modules
  compiled cleanly with store GHC 9.14.1 `--make -j2 -O0` (2 clock +
  2 data-default + 1 data-default-class + 1 extensible-exceptions +
  1 transformers-base + 2 mmorph + 1 monad-control + Main in one
  combined 11-module build, exit 0; pre-existing upstream warnings
  only), and a combined driver printed deterministic output
  (`wave19-clock=ok`, `wave19-seconds=ok`, `wave19-def=0`,
  `wave19-defclass=False`, `wave19-ext=Right 5`, `wave19-base=5`,
  `wave19-mmorph=Left "boom"`, `wave19-control=7`,
  `wave19-compose=Right (Just 4)`, exit 0, stable across reruns).
  `MIN_VERSION_base`/`MIN_VERSION_transformers` for oracle
  base-4.22.0.0/transformers-0.6.1.2 are supplied via a
  cabal-identical `-optP-include` macros header (cabal
  `cabal_macros.h` encoding); `System/Clock.hsc` is preprocessed by
  the pinned toolchain's own `hsc2hs-0.68.10` (oracle `e4-host-ghc`
  binary, `--cc` xcrun-clang wrapper with `SDKROOT`).
  `assoc-1.1.1` stays un-admitted: its `.cabal` bound
  (`base >=4.12 && <4.21`) rejects the pinned base-4.22, so
  `bifunctors`/`profunctors`/`semigroupoids` stay honestly blocked
  alongside `doctest-parallel` and `ghc-exactprint` (GHC 9.12 AST
  API). Newly probed `unliftio-core-0.2.1.0` (`base <4.17`) and
  `old-locale-1.0.0.7` (`base <4.9`) are bound-blocked at base-4.22,
  and `MonadRandom-0.6.2.1` needs the unadmitted `primitive` package
  (`Control.Monad.Primitive`), so all three stay out.

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave19RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after; the pre-change tree is resolved via the
  R16 marker commit, falling back to HEAD while uncommitted).
- `Wave19PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 19 package's real scan evidence classify
  exactly to the overlay's classification, and every Wave 19 SRI pin
  matches its nix oracle verbatim.
- `Wave19NegativeTest`: adversarial inputs fail closed — smuggled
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

# (name, version, nix pin file holding the SRI hash, overlay
# classification, overlay category, overlay license)
WAVE19_PINNED = (
    ("clock", "0.8.4", "nix/stackage-914-snapshot.nix",
     "ffi-allowlisted", "network-process-time", "BSD-3-Clause"),
    ("data-default", "0.8.0.2", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("data-default-class", "0.2.0.0", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure", "BSD-3-Clause"),
    ("extensible-exceptions", "0.1.1.4", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("transformers-base", "0.4.6.1", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("mmorph", "1.2.2", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("monad-control", "1.0.3.1", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
)

WAVE19_HASHES = {
    "clock": "sha256-aumJiv54il4zTNX61dGKPC6OWfoJqve5V9uzikdn3y4=",
    "data-default": "sha256-+n1d5wzO9zgafxfNZJSN4cJLYg3hPhzVXDbCaUmHB5k=",
    "data-default-class": "sha256-CuUwxPsL1sioujmUKczZx1+cdpYEkRcXj0zusr0I1bQ=",
    "extensible-exceptions": "sha256-bOXogBdgOFpAjatxtTVQ+HYp5mGyYL3CzUHGpDm244g=",
    "transformers-base": "sha256-tD3js7nWWNUE6KAwk1ZgLdxTyNrT/bvDNZq8tUObQdg=",
    "mmorph": "sha256-3W8tKztndlRPxv7+kUybpAFsqRF1U4PsY51u3kF7n68=",
    "monad-control": "sha256-rguuoE2ZN173iBQDZxeZlKcXjUAKjODZAmhGVGdycTw=",
}

WAVE19_DRIVER_TOKENS = {
    "clock": ("wave19-clock=ok", "wave19-seconds=ok"),
    "data-default": ("wave19-def=0",),
    "data-default-class": ("wave19-defclass=False",),
    "extensible-exceptions": ("wave19-ext=Right 5",),
    "transformers-base": ("wave19-base=5",),
    "mmorph": ('wave19-mmorph=Left "boom"', "wave19-compose=Right (Just 4)"),
    "monad-control": ("wave19-control=7",),
}

# Packages deliberately refused Wave 19 entry: assoc's .cabal bound
# (base >=4.12 && <4.21) rejects the pinned base-4.22, transitively
# blocking bifunctors, profunctors, and semigroupoids; doctest-parallel
# and ghc-exactprint stay locked to the GHC 9.12 AST API; the Wave 18
# probes vector-stream (base <4.20), data-fix (base <4.21), fail
# (base <4.9), and foldable1-classes-compat (base <4.22) stay
# bound-blocked at base-4.22, indexed-traversable-instances needs the
# unadmitted vector package, and the newly probed unliftio-core-0.2.1.0
# (base >=4.9 && <4.17) and old-locale-1.0.0.7 (base >=4.2 && <4.9)
# bounds reject base-4.22. MonadRandom-0.6.2.1 was refused at Wave 19
# for importing the then-unadmitted primitive package
# (Control.Monad.Primitive); Wave 20 admits primitive-0.9.1.0 with a
# compiling admission and graduates MonadRandom, so it is no longer
# in this refusal list (see test_stackage_wave20_shims_triad.py).
WAVE19_BLOCKED = ("assoc", "bifunctors", "profunctors", "semigroupoids",
                  "doctest-parallel", "ghc-exactprint", "vector-stream",
                  "data-fix", "fail", "foldable1-classes-compat",
                  "indexed-traversable-instances",
                  "unliftio-core", "old-locale")

# R16 marker: unique to the Wave 19 overlay entries (quote-free so it
# matches the raw JSON bytes). The pre-change tree is the marker
# commit's first parent; while the fix is still uncommitted (no marker
# commit yet) the parent is HEAD itself.
R16_MARKER = "wave19-compose=Right (Just 4)"


def resolve_pre_change_commit() -> str:
    """Resolve the pre-R16 tree: marker commit's parent, else HEAD."""
    r = subprocess.run(
        ["git", "log", "-n", "1", "--format=%P",
         "-S", R16_MARKER, "--", "packages/status.json"],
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
    tmp = Path(tempfile.mkdtemp(prefix="wave19-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave19RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def test_wave19_packages_present_with_hash_and_license(self):
        # R16: the seven default/monad-stack packages were absent.
        for name, version, _nix_rel, _want_class, _want_cat, want_lic in WAVE19_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                key = (name, version)
                self.assertIn(key, self.by_version, f"{name}-{version} missing (R16)")
                entry = self.by_version[key]
                self.assertEqual(entry["sha256"], WAVE19_HASHES[name])
                self.assertEqual(entry["license"], want_lic)

    def test_wave19_categories_and_classifications(self):
        for name, version, _nix_rel, want_class, want_cat, _want_lic in WAVE19_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave19_scanner_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat, _want_lic in WAVE19_PINNED:
            with self.subTest(package=name):
                notes = self.by_version[(name, version)]["notes"]
                self.assertIn("scanner(", notes,
                              f"{name} lacks scanner evidence in notes")
                self.assertIn("library-attributed", notes,
                              f"{name} lacks library-attributed verdict")

    def test_wave19_driver_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat, _want_lic in WAVE19_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave19 driver printed",
                              self.by_version[(name, version)]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave19_driver_tokens_in_notes(self):
        for name, tokens in WAVE19_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    version = next(v for n, v, _, _, _, _ in WAVE19_PINNED
                                   if n == name)
                    self.assertIn(token,
                                  self.by_version[(name, version)]["notes"],
                                  f"{name} notes lack exact token {token!r}")

    def test_wave19_absent_pre_change(self):
        # Failing-first characterization: the R16 defect is exactly that
        # the pre-change tree lacks all seven admissions (overlay at 132).
        pre = load_overlay_at(resolve_pre_change_commit())["packages"]
        by_version = {(p["name"], p["version"]) for p in pre}
        for name, version, _, _, _, _ in WAVE19_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version,
                                 f"{name}-{version} unexpectedly pre-admitted")
        self.assertEqual(len(pre), 132,
                         "pre-change overlay must be the 132-package Wave 18 tree")

    def test_clock_hsc_ffi_noted(self):
        # System/Clock.hsc is the FFI surface; Seconds.hs is clean; the
        # Windows-only c-sources entry does not change the verdict.
        notes = self.by_version[("clock", "0.8.4")]["notes"]
        self.assertIn("Clock.hsc", notes)
        self.assertIn("Seconds.hs", notes)
        self.assertIn("Windows-only", notes)
        self.assertIn("hsc2hs", notes)

    def test_data_default_macros_noted(self):
        # MIN_VERSION_base guards select the Foreign.C.ConstPtr import,
        # which base-4.22.0.0 provides.
        notes = self.by_version[("data-default", "0.8.0.2")]["notes"]
        self.assertIn("MIN_VERSION_base", notes)
        self.assertIn("ConstPtr", notes)

    def test_data_default_class_reexport_noted(self):
        notes = self.by_version[("data-default-class", "0.2.0.0")]["notes"]
        self.assertIn("re-export", notes)
        self.assertIn("Class.hs", notes)

    def test_extensible_exceptions_staging_noted(self):
        # CPP staging comes from the .cabal (extensions + cpp-options),
        # driving the #ifdef ladder in the library module.
        notes = self.by_version[("extensible-exceptions", "0.1.1.4")]["notes"]
        self.assertIn("USE_NEW_EXCEPTIONS", notes)
        self.assertIn("ExistentialQuantification", notes)

    def test_transformers_base_orphans_noted(self):
        # OrphanInstances flag staging compiles out at base>=4.4, so no
        # base-orphans sources are needed; Accum/Select/CPS come from
        # transformers-0.6.1.2 itself.
        notes = self.by_version[("transformers-base", "0.4.6.1")]["notes"]
        self.assertIn("HS_TRANSFORMERS_BASE__ORPHANS", notes)
        self.assertIn("Accum", notes)

    def test_mmorph_compose_noted(self):
        notes = self.by_version[("mmorph", "1.2.2")]["notes"]
        self.assertIn("Compose", notes)
        self.assertIn("transformers-0.6.1.2", notes)

    def test_monad_control_guards_noted(self):
        # MIN_VERSION_transformers guards select the pre-0.6 List/Error
        # imports out at transformers-0.6.1.2.
        notes = self.by_version[("monad-control", "1.0.3.1")]["notes"]
        self.assertIn("MIN_VERSION_transformers", notes)
        self.assertIn("StT", notes)


class Wave19PositiveTest(unittest.TestCase):
    """Valid Wave 19 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def assert_wave19_shape(self, name: str, version: str,
                            files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        want = self.by_version[(name, version)]["classification"]
        self.assertEqual(report["classification"], want,
                         f"{name}-{version} shape diverged from overlay verdict")

    def test_clock_ffi_shape(self):
        # CApiFFI/foreign import ccall stays ffi-allowlisted, like
        # System/Clock.hsc.
        self.assert_wave19_shape("clock", "0.8.4", {
            "System/Clock.hsc": (
                "module System.Clock where\n"
                "{-# LANGUAGE CApiFFI #-}\n"
                'foreign import ccall unsafe "clock_gettime" f :: Int -> IO Int\n'),
        })

    def test_data_default_cpp_shape(self):
        # MIN_VERSION_base CPP stays shim-required, like
        # Data/Default/Internal.hs.
        self.assert_wave19_shape("data-default", "0.8.0.2", {
            "Data/Default/Internal.hs": (
                "module Data.Default.Internal where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,18,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_data_default_class_pure_shape(self):
        # A clean re-export stays unchanged-pure, like
        # Data/Default/Class.hs.
        self.assert_wave19_shape("data-default-class", "0.2.0.0", {
            "Data/Default/Class.hs": (
                "module Data.Default.Class (Default(..)) where\n"
                "import Data.Default\n"),
        })

    def test_extensible_exceptions_cabal_cpp_shape(self):
        # Cabal-declared CPP staging stays shim-required, like
        # extensible-exceptions.cabal (extensions: CPP).
        self.assert_wave19_shape("extensible-exceptions", "0.1.1.4", {
            "extensible-exceptions.cabal": (
                "cabal-version: >=1.2.3\n"
                "name: extensible-exceptions\n"
                "version: 0.1.1.4\n"
                "build-type: Simple\n"
                "Library {\n"
                "    build-depends: base>=4&&<5\n"
                "    exposed-modules: Control.Exception.Extensible\n"
                "    extensions: CPP, ExistentialQuantification\n"
                "}\n"),
        })

    def test_transformers_base_cpp_shape(self):
        # MIN_VERSION_transformers CPP stays shim-required, like
        # src/Control/Monad/Base.hs.
        self.assert_wave19_shape("transformers-base", "0.4.6.1", {
            "src/Control/Monad/Base.hs": (
                "module Control.Monad.Base where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_transformers(0,4,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_mmorph_cpp_shape(self):
        # __GLASGOW_HASKELL__ CPP stays shim-required, like
        # src/Control/Monad/Morph.hs.
        self.assert_wave19_shape("mmorph", "1.2.2", {
            "src/Control/Monad/Morph.hs": (
                "module Control.Monad.Morph where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if __GLASGOW_HASKELL__ >= 706\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_monad_control_cpp_shape(self):
        # MIN_VERSION_transformers CPP stays shim-required, like
        # src/Control/Monad/Trans/Control.hs.
        self.assert_wave19_shape("monad-control", "1.0.3.1", {
            "src/Control/Monad/Trans/Control.hs": (
                "module Control.Monad.Trans.Control where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if !(MIN_VERSION_transformers(0,6,0))\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_wave19_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat, _want_lic in WAVE19_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_version[(name, version)]["sha256"],
                                 pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave19NegativeTest(unittest.TestCase):
    """Adversarial Wave 19 inputs fail closed, never silently pure/shim."""

    def test_prim_smuggled_into_default_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Data/Default/Internal.hs": (
                "module Data.Default.Internal where\nf x = x\n"),
            "Data/Default/Bad.hs": (
                "module Data.Default.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_clock_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "System/Clock.hsc": (
                "module System.Clock where\n"
                'foreign import ccall unsafe "f" f :: Int -> IO Int\n'),
            "cbits/clock-bad.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_mmorph_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Control/Monad/Morph.hs": (
                "module Control.Monad.Morph where\nf x = x\n"),
            "cbits/mmorph_fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_ghc_api_smuggled_into_control_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Control/Monad/Trans/Control.hs": (
                "module Control.Monad.Trans.Control where\n"
                "import GHC.StgToCmm.Monad\n"),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_ghc_api", report["surfaces"])

    def test_th_only_package_never_pure(self):
        # Template Haskell staging alone forces shim-required, never
        # unchanged-pure.
        report = scanner.scan_directory(write_tree({
            "src/Data/BaseOnly.hs": (
                "module Data.BaseOnly where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("template_haskell", report["surfaces"])

    def test_bound_blocked_packages_refused_overlay_entry(self):
        # assoc-1.1.1's .cabal bound (base >=4.12 && <4.21) rejects the
        # pinned base-4.22, transitively blocking bifunctors,
        # profunctors, and semigroupoids; doctest-parallel and
        # ghc-exactprint stay locked to the GHC 9.12 AST API; the Wave
        # 18 probes vector-stream (base <4.20), data-fix (base <4.21),
        # fail (base <4.9), and foldable1-classes-compat (base <4.22)
        # bounds reject base-4.22, indexed-traversable-instances needs
        # the unadmitted vector package, and the newly probed
        # unliftio-core (base <4.17) and old-locale (base <4.9) bounds
        # reject base-4.22. (MonadRandom graduated in Wave 20 once
        # primitive landed with a compiling admission.)
        by_name = {p["name"] for p in load_overlay()["packages"]}
        for name in WAVE19_BLOCKED:
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")

    def test_wave19_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 19.
        by_version = {(p["name"], p["version"])
                      for p in load_overlay()["packages"]}
        for name, version in (("clock", "0.8.3"),
                              ("data-default", "0.8.0.1"),
                              ("data-default-class", "0.1.0.0"),
                              ("extensible-exceptions", "0.1.1.3"),
                              ("transformers-base", "0.4.6"),
                              ("mmorph", "1.2.1"),
                              ("monad-control", "1.0.3.0")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()

