# SPDX-License-Identifier: Apache-2.0
"""Wave 21 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R18: the upstream nightly-2026-11-22 bifunctor closure
  (`assoc-1.1.1`, `bifunctors-5.6.3`, `profunctors-5.6.3`,
  `semigroupoids-6.0.2`, `either-5.0.3`, `these-1.2.1`) was missing from
  `packages/status.json`, leaving the overlay at 144 packages. The
  Hackage `x-revision: 2` of `assoc-1.1.1` widens its library base bound
  to `base >=4.12 && <4.23` (the sdist tarball still carries the rev0
  `base <4.21` bound), which cleanly resolves the wave19/wave20
  `assoc` block and transitively unblocks `bifunctors`, `profunctors`,
  and `semigroupoids`; `either` and `these` ride the same unblocked
  chain (`these` needs only `assoc`). All six sdists were fetched from
  Hackage and SRI-verified with `nix hash file --sri`, the eleven
  support sdists (`tagged`, `distributive`, `contravariant`, `comonad`,
  `StateVar`, `th-abstraction`, `base-orphans`, `transformers-compat`,
  `hashable`, `unordered-containers`, `indexed-traversable`, at their
  existing overlay pins) were re-fetched and verified byte-identical to
  their overlay pins, all 65 new library modules plus the support
  closure compiled cleanly with store GHC 9.14.1 `--make -j2 -O0`
  (exit 0; only pre-existing upstream warnings), `cbits-unix/init.c`
  was compiled by xcrun clang (`SDKROOT`,
  `-mmacosx-version-min=14.0`, hashable include dirs) and linked, and
  a combined driver printed deterministic output
  (`wave21-assoc=(('a',1),(1,(2,3)),((1,2),3))`,
  `wave21-bifunctors=(Left 2,Right 42)`, `wave21-profunctors=50`,
  `wave21-semigroupoids=83`, `wave21-either=(Right 42,42)`,
  `wave21-these=(Just 40,Just 2,These 2 40)`, exit 0, stable across
  reruns). `MIN_VERSION_` macros for the source-built support packages
  are supplied via a cabal-identical `-optP-include` macros header
  (installed-package macros come from GHC itself; redefining those
  collides with `-Werror` in the C phase). `doctest-parallel` and
  `ghc-exactprint` stay honestly blocked (GHC 9.12 AST API),
  `unliftio-core-0.2.1.0` (`base <4.17`) and `old-locale-1.0.0.7`
  (`base <4.9`) bounds reject base-4.22, and the Wave 18 probes
  `vector-stream`/`data-fix`/`fail`/`foldable1-classes-compat` and
  `indexed-traversable-instances` (needs unadmitted `vector`) stay out
  as well.

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave21RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after; the pre-change tree is resolved via the
  R18 marker commit, falling back to HEAD while uncommitted).
- `Wave21PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 21 package's real scan evidence classify
  exactly to the overlay's classification, and every Wave 21 SRI
  matches its lane-verified Hackage hash.
- `Wave21NegativeTest`: adversarial inputs fail closed — smuggled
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
# license). None of the six are pinned in
# nix/stackage-914-snapshot.nix: that 101-entry file is exhausted
# (only the honestly-blocked doctest-parallel/ghc-exactprint are
# missing from the overlay), so the SRIs below are the lane-verified
# `nix hash file --sri` hashes of the Hackage sdists, whose versions
# are dictated by upstream nightly-2026-11-22.
WAVE21_PINNED = (
    ("assoc", "1.1.1", "shim-required", "pure", "BSD-3-Clause"),
    ("bifunctors", "5.6.3", "shim-required", "pure", "BSD-3-Clause"),
    ("profunctors", "5.6.3", "shim-required", "pure", "BSD-3-Clause"),
    ("semigroupoids", "6.0.2", "shim-required", "pure", "BSD-2-Clause"),
    ("either", "5.0.3", "shim-required", "pure", "BSD-3-Clause"),
    ("these", "1.2.1", "unchanged-pure", "pure", "BSD-3-Clause"),
)

WAVE21_HASHES = {
    "assoc": "sha256-IxFJt/7wn13ZWvUSKGFeOyltvQ+q3soFPgZEpLE7D/Y=",
    "bifunctors": "sha256-rXo1fwIvTHgMUFBA1z8cBqT9aXtKC6thI7vXO1XYEVw=",
    "profunctors": "sha256-ucb0JzaNLoEeTEi1kAUhhnJFj9LwCgLL77i+nHUcDvM=",
    "semigroupoids": "sha256-5IJY5JVCJF72xY1/QZqD0dGrkbAT2Sw7XIx8BI2qoS4=",
    "either": "sha256-bWZpHoSVWpCi0Wn3HPUcg9dsFBY1y42ipg3f/KSASAE=",
    "these": "sha256-F9bZMzZe2r+AGHAELBQDvdN8xTAPqi/MqYDezasi5N4=",
}

WAVE21_DRIVER_TOKENS = {
    "assoc": ("wave21-assoc=(('a',1),(1,(2,3)),((1,2),3))",),
    "bifunctors": ("wave21-bifunctors=(Left 2,Right 42)",),
    "profunctors": ("wave21-profunctors=50",),
    "semigroupoids": ("wave21-semigroupoids=83",),
    "either": ("wave21-either=(Right 42,42)",),
    "these": ("wave21-these=(Just 40,Just 2,These 2 40)",),
}

# Packages deliberately refused Wave 21 entry: doctest-parallel and
# ghc-exactprint stay locked to the GHC 9.12 AST API;
# unliftio-core (base <4.17) and old-locale (base <4.9) bounds reject
# base-4.22; the Wave 18 probes vector-stream (base <4.20), data-fix
# (base <4.21), fail (base <4.9), and foldable1-classes-compat (base
# <4.22) bounds reject base-4.22, and
# indexed-traversable-instances needs the unadmitted vector package.
# assoc/bifunctors/profunctors/semigroupoids are NOT blocked: the
# assoc x-revision 2 widens base past 4.22 and this wave admits the
# whole chain.
WAVE21_BLOCKED = ("doctest-parallel", "ghc-exactprint",
                  "unliftio-core", "old-locale", "vector-stream",
                  "data-fix", "fail", "foldable1-classes-compat",
                  "indexed-traversable-instances")

# R18 marker: unique to the Wave 21 overlay entries (quote-free so it
# matches the raw JSON bytes). The pre-change tree is the marker
# commit's first parent; while the fix is still uncommitted (no marker
# commit yet) the parent is HEAD itself.
R18_MARKER = "wave21-these=(Just 40,Just 2,These 2 40)"


def resolve_pre_change_commit() -> str:
    """Resolve the pre-R18 tree: marker commit's parent, else HEAD."""
    r = subprocess.run(
        ["git", "log", "-n", "1", "--format=%P",
         "-S", R18_MARKER, "--", "packages/status.json"],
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
    tmp = Path(tempfile.mkdtemp(prefix="wave21-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave21RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def test_wave21_packages_present_with_hash_and_license(self):
        # R18: the six bifunctor-closure packages were absent.
        for name, version, _want_class, _want_cat, want_lic in WAVE21_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                key = (name, version)
                self.assertIn(key, self.by_version, f"{name}-{version} missing (R18)")
                entry = self.by_version[key]
                self.assertEqual(entry["sha256"], WAVE21_HASHES[name])
                self.assertEqual(entry["license"], want_lic)

    def test_wave21_categories_and_classifications(self):
        for name, version, want_class, want_cat, _want_lic in WAVE21_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave21_scanner_evidence_notes(self):
        for name, version, _want_class, _want_cat, _want_lic in WAVE21_PINNED:
            with self.subTest(package=name):
                notes = self.by_version[(name, version)]["notes"]
                self.assertIn("scanner(", notes,
                              f"{name} lacks scanner evidence in notes")

    def test_wave21_driver_evidence_notes(self):
        for name, version, _want_class, _want_cat, _want_lic in WAVE21_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave21 driver printed",
                              self.by_version[(name, version)]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave21_driver_tokens_in_notes(self):
        for name, tokens in WAVE21_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    version = next(v for n, v, _, _, _ in WAVE21_PINNED
                                   if n == name)
                    self.assertIn(token,
                                  self.by_version[(name, version)]["notes"],
                                  f"{name} notes lack exact token {token!r}")

    def test_wave21_absent_pre_change(self):
        # Failing-first characterization: the R18 defect is exactly that
        # the pre-change tree lacks all six admissions (overlay at 144).
        pre = load_overlay_at(resolve_pre_change_commit())["packages"]
        by_version = {(p["name"], p["version"]) for p in pre}
        for name, version, _, _, _ in WAVE21_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version,
                                 f"{name}-{version} unexpectedly pre-admitted")
        self.assertEqual(len(pre), 144,
                         "pre-change overlay must be the 144-package Wave 20 tree")

    def test_assoc_rev2_noted(self):
        # The sdist tarball carries the rev0 bound (base <4.21); the
        # Hackage x-revision 2 (not the sdist) widens base past 4.22.
        notes = self.by_version[("assoc", "1.1.1")]["notes"]
        self.assertIn("x-revision 2", notes)
        self.assertIn("4.23", notes)
        self.assertIn("4.21", notes)

    def test_bifunctors_chain_unblock_noted(self):
        # bifunctors consumes assoc; profunctors/semigroupoids consume
        # bifunctors; either consumes all three; these consumes assoc.
        notes = self.by_version[("bifunctors", "5.6.3")]["notes"]
        self.assertIn("assoc", notes)
        self.assertIn("Data.Bifunctor.Assoc", notes)
        either_notes = self.by_version[("either", "5.0.3")]["notes"]
        self.assertIn("profunctors", either_notes)
        self.assertIn("semigroupoids", either_notes)
        these_notes = self.by_version[("these", "1.2.1")]["notes"]
        self.assertIn("assoc", these_notes)

    def test_bifunctors_th_staging_noted(self):
        # The library stages TH splices at build time
        # (deriveBifoldable/makeBimap in Data.Bifunctor.TH).
        notes = self.by_version[("bifunctors", "5.6.3")]["notes"]
        self.assertIn("template_haskell", notes)
        self.assertIn("sandbox", notes)

    def test_hashable_cbits_link_noted(self):
        # semigroupoids Bind.Class and these Hashable instances reach
        # Data.HashMap/Hashable, whose C shim is compiled and linked.
        notes = self.by_version[("semigroupoids", "6.0.2")]["notes"]
        self.assertIn("init.c", notes)
        self.assertIn("xcrun clang", notes)
        self.assertIn("HashMap", notes)

    def test_version_macros_noted(self):
        # Source-built support MIN_VERSION_ macros come from a
        # cabal-identical header; installed-package macros come from GHC.
        notes = self.by_version[("bifunctors", "5.6.3")]["notes"]
        self.assertIn("MIN_VERSION_", notes)
        self.assertIn("-optP-include", notes)


class Wave21PositiveTest(unittest.TestCase):
    """Valid Wave 21 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def assert_wave21_shape(self, name: str, version: str,
                            files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        want = self.by_version[(name, version)]["classification"]
        self.assertEqual(report["classification"], want,
                         f"{name}-{version} shape diverged from overlay verdict")

    def test_assoc_cpp_shape(self):
        # MIN_VERSION_base-gated CPP stays shim-required, like
        # src/Data/Bifunctor/Swap.hs.
        self.assert_wave21_shape("assoc", "1.1.1", {
            "src/Data/Bifunctor/Swap.hs": (
                "module Data.Bifunctor.Swap where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,9,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_bifunctors_th_shape(self):
        # A CPP+TH library module stays shim-required, like
        # src/Data/Bifunctor/TH.hs.
        self.assert_wave21_shape("bifunctors", "5.6.3", {
            "src/Data/Bifunctor/TH.hs": (
                "module Data.Bifunctor.TH where\n"
                "{-# LANGUAGE CPP, TemplateHaskell #-}\n"
                "#if MIN_VERSION_tagged(0,8,6)\n"
                "x = 1\n"
                "#endif\n"
                "$(return [])\n"),
        })

    def test_profunctors_cpp_shape(self):
        # even an inferred-safe CPP module stays shim-required, like
        # src/Data/Profunctor/Types.hs.
        self.assert_wave21_shape("profunctors", "5.6.3", {
            "src/Data/Profunctor/Types.hs": (
                "module Data.Profunctor.Types where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,9,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_semigroupoids_cpp_shape(self):
        # CPP alone stays shim-required, like
        # src/Data/Semigroupoid.hs.
        self.assert_wave21_shape("semigroupoids", "6.0.2", {
            "src/Data/Semigroupoid.hs": (
                "module Data.Semigroupoid where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_containers(0,6,7)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_either_cpp_shape(self):
        # Cabal-file plus library CPP stays shim-required, like
        # src/Data/Either/Validation.hs.
        self.assert_wave21_shape("either", "5.0.3", {
            "src/Data/Either/Validation.hs": (
                "module Data.Either.Validation where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,9,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_these_pure_shape(self):
        # A surface-free tree stays unchanged-pure, like the real
        # these-1.2.1 library.
        self.assert_wave21_shape("these", "1.2.1", {
            "src/Data/These.hs": (
                "module Data.These where\n"
                "data These a b = This a | That b | These a b\n"),
        })

    def test_wave21_sri_match_lane_verified_hashes(self):
        for name, version, _want_class, _want_cat, _want_lic in WAVE21_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["sha256"], WAVE21_HASHES[name],
                                 f"hash drift for {name}-{version}")

    def test_wave21_absent_from_exhausted_snapshot_nix(self):
        # The 101-entry snapshot oracle is exhausted: only the
        # honestly-blocked doctest-parallel/ghc-exactprint are missing
        # from the overlay, so the Wave 21 sdists come from Hackage
        # directly (SRI-verified in-lane) rather than snapshot pins.
        nix_text = (ROOT / "nix" / "stackage-914-snapshot.nix").read_text()
        rows = re.findall(
            r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', nix_text)
        snapshot = set()
        for key, _url, _want in rows:
            m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", key)
            self.assertIsNotNone(m, f"unparseable snapshot nix key {key}")
            snapshot.add((m.group(1), m.group(2)))
        for name, version, _, _, _ in WAVE21_PINNED:
            with self.subTest(package=name):
                self.assertNotIn((name, version), snapshot,
                                 f"{name}-{version} unexpectedly snapshot-pinned")


class Wave21NegativeTest(unittest.TestCase):
    """Adversarial Wave 21 inputs fail closed, never silently pure/shim."""

    def test_prim_smuggled_into_assoc_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Bifunctor/Swap.hs": (
                "module Data.Bifunctor.Swap where\nf x = x\n"),
            "src/Data/Bifunctor/Bad.hs": (
                "module Data.Bifunctor.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_these_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/These.hs": (
                "module Data.These where\nf x = x\n"),
            "cbits/these-bad.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_either_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Either/Validation.hs": (
                "module Data.Either.Validation where\nf x = x\n"),
            "cbits/either-fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_ghc_api_smuggled_into_profunctors_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Profunctor/Types.hs": (
                "module Data.Profunctor.Types where\n"
                "import GHC.StgToCmm.Monad\n"),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_ghc_api", report["surfaces"])

    def test_th_only_package_never_pure(self):
        # Template Haskell staging alone forces shim-required, never
        # unchanged-pure.
        report = scanner.scan_directory(write_tree({
            "src/Data/SemiTH.hs": (
                "module Data.SemiTH where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("template_haskell", report["surfaces"])

    def test_bound_blocked_packages_refused_overlay_entry(self):
        # doctest-parallel and ghc-exactprint stay locked to the GHC
        # 9.12 AST API; unliftio-core (base <4.17) and old-locale
        # (base <4.9) bounds reject base-4.22; the Wave 18 probes
        # vector-stream (base <4.20), data-fix (base <4.21), fail
        # (base <4.9), and foldable1-classes-compat (base <4.22)
        # bounds reject base-4.22, and
        # indexed-traversable-instances needs the unadmitted vector
        # package. The assoc/bifunctors/profunctors/semigroupoids
        # chain is deliberately NOT blocked: this wave admits it via
        # the assoc x-revision 2 base widening.
        by_name = {p["name"] for p in load_overlay()["packages"]}
        for name in WAVE21_BLOCKED:
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")

    def test_wave21_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without lane verification must not alias
        # Wave 21.
        by_version = {(p["name"], p["version"])
                      for p in load_overlay()["packages"]}
        for name, version in (("assoc", "1.1.0"),
                              ("bifunctors", "5.6.2"),
                              ("profunctors", "5.6.2"),
                              ("semigroupoids", "6.0.1"),
                              ("either", "5.0.2"),
                              ("these", "1.2.0.1")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version)


if __name__ == "__main__":
    unittest.main()
