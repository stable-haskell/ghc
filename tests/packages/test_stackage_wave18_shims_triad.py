# SPDX-License-Identifier: Apache-2.0
"""Wave 18 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R15: the upstream nightly-2026-11-22 pure list/math/split
  closure (`split-0.2.5.1`, `integer-logarithms-1.0.5`,
  `semigroups-0.20.1`, `safe-0.3.21`, `stm-split-0.0.2.1`,
  `concurrent-split-0.0.1.1`, all pinned in
  `nix/stackage-914-snapshot.nix`) was missing from
  `packages/status.json`, leaving the overlay at 126 packages.
  `split`, `stm-split`, and `concurrent-split` are `unchanged-pure`
  (no CPP/TH/FFI anywhere in the sdist); `integer-logarithms`,
  `semigroups`, and `safe` are `pure` `shim-required`
  (library-attributed CPP: `__GLASGOW_HASKELL__`/`WORD_SIZE_IN_BITS`
  and `MIN_VERSION_ghc_bignum` ifdefs, `MIN_VERSION_base` branch
  selection, and the self-guarded `Safe.Partial` CallStack OPTION
  ladder). All six sdists were fetched from Hackage, SRI-verified
  with `nix hash file --sri` against the snapshot pins, library
  modules compiled cleanly with store GHC 9.14.1
  `--make -j2 -O0 -XCPP -XBangPatterns -XMagicHash` (2 split +
  4 integer-logarithms + 1 semigroups + 5 safe + 3 stm-split +
  3 concurrent-split + Main in one combined 19-module build, exit 0;
  pre-existing upstream warnings only), and a combined driver printed
  deterministic output (`wave18-split=["a","b","c"]`,
  `wave18-intlog=3`, `wave18-intpow=1024`, `wave18-natpow=9`,
  `wave18-semigroups=P [1,3] [2,4]`, `wave18-safe=Just 1`,
  `wave18-exact=Just [1,2]`, `wave18-fold=Just 6`,
  `wave18-stmsplit=7`, `wave18-stmchan=11`,
  `wave18-concsplit=5`, `wave18-concchan=13`, exit 0, stable across
  reruns). `MIN_VERSION_base` for oracle base-4.22.0.0 is supplied
  via a cabal-identical `-optP-include` macros header (cabal
  `cabal_macros.h` encoding); the upstream `DEPRECATED` pragmas on
  `integerPower`/`naturalPower` are silenced driver-locally with
  `-Wno-deprecations`.
  `assoc-1.1.1` stays un-admitted: its `.cabal` bound
  (`base >=4.12 && <4.21`) rejects the pinned base-4.22, so
  `bifunctors`/`profunctors`/`semigroupoids` stay honestly blocked
  alongside `doctest-parallel` and `ghc-exactprint` (GHC 9.12 AST
  API). Newly probed `vector-stream-0.1.0.1` (`base <4.20`),
  `data-fix-0.3.4` (`base <4.21`), `fail-4.9.0.0` (`base <4.9`),
  and `foldable1-classes-compat-0.1.3` (`base <4.22`) are likewise
  bound-blocked at base-4.22, and
  `indexed-traversable-instances-0.1.2.1` needs the unadmitted
  `vector`, so all five stay out.

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave18RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after; the pre-change tree is resolved via the
  R15 marker commit, falling back to HEAD while uncommitted).
- `Wave18PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 18 package's real scan evidence classify
  exactly to the overlay's classification, and every Wave 18 SRI pin
  matches its nix oracle verbatim.
- `Wave18NegativeTest`: adversarial inputs fail closed — smuggled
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
WAVE18_PINNED = (
    ("split", "0.2.5.1", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure", "BSD-3-Clause"),
    ("integer-logarithms", "1.0.5", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "MIT"),
    ("semigroups", "0.20.1", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("safe", "0.3.21", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("stm-split", "0.0.2.1", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure", "BSD-3-Clause"),
    ("concurrent-split", "0.0.1.1", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure", "BSD-3-Clause"),
)

WAVE18_HASHES = {
    "split": "sha256-GK22D38S0IYBw4LUfCusu9TeS5Iz8JaDiJ0VtktkINY=",
    "integer-logarithms": "sha256-Zt/28fd4/h7GiROf4SXNTmqVZDc0xlHIker6LFBmlFk=",
    "semigroups": "sha256-v0xxIkOXw3d+ankUX1ycMdWhPydUg0XlUThGHYc0j/4=",
    "safe": "sha256-LIH+pCu+eexIh3QEPB7FTzDvugWd+aTzaBzoPYUAfwE=",
    "stm-split": "sha256-6OaHJoyGprY15+4IQV8xkh1KRu7SZ/5XOleYHsANhBk=",
    "concurrent-split": "sha256-rgAoz68n2ixNDnB4Po9F6C0z9AKvHfxneMirgc9UL0U=",
}

WAVE18_DRIVER_TOKENS = {
    "split": ('wave18-split=["a","b","c"]',),
    "integer-logarithms": ("wave18-intlog=3", "wave18-intpow=1024",
                           "wave18-natpow=9"),
    "semigroups": ("wave18-semigroups=P [1,3] [2,4]",),
    "safe": ("wave18-safe=Just 1", "wave18-exact=Just [1,2]",
             "wave18-fold=Just 6"),
    "stm-split": ("wave18-stmsplit=7", "wave18-stmchan=11"),
    "concurrent-split": ("wave18-concsplit=5", "wave18-concchan=13"),
}

# Packages deliberately refused Wave 18 entry: assoc's .cabal bound
# (base >=4.12 && <4.21) rejects the pinned base-4.22, transitively
# blocking bifunctors, profunctors, and semigroupoids; doctest-parallel
# and ghc-exactprint stay locked to the GHC 9.12 AST API; the newly
# probed vector-stream-0.1.0.1 (base <4.20), data-fix-0.3.4
# (base <4.21), fail-4.9.0.0 (base <4.9), and
# foldable1-classes-compat-0.1.3 (base <4.22) are bound-blocked at
# base-4.22, and indexed-traversable-instances-0.1.2.1 needs the
# unadmitted vector package.
WAVE18_BLOCKED = ("assoc", "bifunctors", "profunctors", "semigroupoids",
                  "doctest-parallel", "ghc-exactprint", "vector-stream",
                  "data-fix", "fail", "foldable1-classes-compat",
                  "indexed-traversable-instances")

# R15 marker: unique to the Wave 18 overlay entries (quote-free so it
# matches the raw JSON bytes). The pre-change tree is the marker
# commit's first parent; while the fix is still uncommitted (no marker
# commit yet) the parent is HEAD itself.
R15_MARKER = "wave18-stmsplit=7"


def resolve_pre_change_commit() -> str:
    """Resolve the pre-R15 tree: marker commit's parent, else HEAD."""
    r = subprocess.run(
        ["git", "log", "-n", "1", "--format=%P",
         "-S", R15_MARKER, "--", "packages/status.json"],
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
    tmp = Path(tempfile.mkdtemp(prefix="wave18-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave18RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def test_wave18_packages_present_with_hash_and_license(self):
        # R15: the six list/math/split packages were absent.
        for name, version, _nix_rel, _want_class, _want_cat, want_lic in WAVE18_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                key = (name, version)
                self.assertIn(key, self.by_version, f"{name}-{version} missing (R15)")
                entry = self.by_version[key]
                self.assertEqual(entry["sha256"], WAVE18_HASHES[name])
                self.assertEqual(entry["license"], want_lic)

    def test_wave18_categories_and_classifications(self):
        for name, version, _nix_rel, want_class, want_cat, _want_lic in WAVE18_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave18_scanner_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat, _want_lic in WAVE18_PINNED:
            with self.subTest(package=name):
                notes = self.by_version[(name, version)]["notes"]
                self.assertIn("scanner(", notes,
                              f"{name} lacks scanner evidence in notes")
                self.assertIn("library-attributed", notes,
                              f"{name} lacks library-attributed verdict")

    def test_wave18_driver_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat, _want_lic in WAVE18_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave18 driver printed",
                              self.by_version[(name, version)]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave18_driver_tokens_in_notes(self):
        for name, tokens in WAVE18_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    version = next(v for n, v, _, _, _, _ in WAVE18_PINNED
                                   if n == name)
                    self.assertIn(token,
                                  self.by_version[(name, version)]["notes"],
                                  f"{name} notes lack exact token {token!r}")

    def test_wave18_absent_pre_change(self):
        # Failing-first characterization: the R15 defect is exactly that
        # the pre-change tree lacks all six admissions (overlay at 126).
        pre = load_overlay_at(resolve_pre_change_commit())["packages"]
        by_version = {(p["name"], p["version"]) for p in pre}
        for name, version, _, _, _, _ in WAVE18_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version,
                                 f"{name}-{version} unexpectedly pre-admitted")
        self.assertEqual(len(pre), 126,
                         "pre-change overlay must be the 126-package Wave 17 tree")

    def test_split_modules_noted(self):
        notes = self.by_version[("split", "0.2.5.1")]["notes"]
        self.assertIn("Data.List.Split", notes)
        self.assertIn("Internals", notes)

    def test_integer_logarithms_flags_noted(self):
        # Default integer-gmp flag on, check-bounds off; BangPatterns /
        # MagicHash come from the library other-extensions.
        notes = self.by_version[("integer-logarithms", "1.0.5")]["notes"]
        self.assertIn("integer-gmp", notes)
        self.assertIn("check-bounds", notes)
        self.assertIn("BangPatterns", notes)

    def test_semigroups_base_bound_noted(self):
        # semigroups-0.20.1 admits base <5, compatible with base-4.22.
        notes = self.by_version[("semigroups", "0.20.1")]["notes"]
        self.assertIn("Data.Semigroup.Generic", notes)
        self.assertIn("MIN_VERSION_base", notes)

    def test_safe_option_ladder_noted(self):
        # Safe.Partial selects the CallStack branch via OPTION and
        # carries an #ifndef MIN_VERSION_base fallback for ghci use.
        notes = self.by_version[("safe", "0.3.21")]["notes"]
        self.assertIn("OPTION", notes)
        self.assertIn("CallStack", notes)

    def test_stm_split_stm_dep_noted(self):
        notes = self.by_version[("stm-split", "0.0.2.1")]["notes"]
        self.assertIn("stm-2.5.3.1", notes)
        self.assertIn("STM.Split", notes)

    def test_concurrent_split_base_only_noted(self):
        notes = self.by_version[("concurrent-split", "0.0.1.1")]["notes"]
        self.assertIn("base only", notes)


class Wave18PositiveTest(unittest.TestCase):
    """Valid Wave 18 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def assert_wave18_shape(self, name: str, version: str,
                            files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        want = self.by_version[(name, version)]["classification"]
        self.assertEqual(report["classification"], want,
                         f"{name}-{version} shape diverged from overlay verdict")

    def test_split_pure_shape(self):
        # Plain list code with no pragmas stays unchanged-pure, like
        # src/Data/List/Split.hs.
        self.assert_wave18_shape("split", "0.2.5.1", {
            "src/Data/List/Split.hs": (
                "module Data.List.Split where\n"
                "splitOn :: Eq a => [a] -> [a] -> [[a]]\n"
                "splitOn _ [] = []\n"),
        })

    def test_integer_logarithms_cpp_shape(self):
        # __GLASGOW_HASKELL__ CPP stays shim-required, like
        # src/Math/NumberTheory/Logarithms.hs.
        self.assert_wave18_shape("integer-logarithms", "1.0.5", {
            "src/Math/NumberTheory/Logarithms.hs": (
                "module Math.NumberTheory.Logarithms where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if __GLASGOW_HASKELL__ >= 702\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_semigroups_min_version_shape(self):
        # MIN_VERSION_base CPP stays shim-required, like
        # src/Data/Semigroup/Generic.hs.
        self.assert_wave18_shape("semigroups", "0.20.1", {
            "src/Data/Semigroup/Generic.hs": (
                "module Data.Semigroup.Generic where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if !(MIN_VERSION_base(4,11,0))\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_safe_option_cpp_shape(self):
        # Self-guarded MIN_VERSION_base fallback CPP stays
        # shim-required, like Safe/Partial.hs.
        self.assert_wave18_shape("safe", "0.3.21", {
            "Safe/Partial.hs": (
                "module Safe.Partial where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#ifndef MIN_VERSION_base\n"
                "#define MIN_VERSION_base(x,y,z) 1\n"
                "#endif\n"),
        })

    def test_stm_split_pure_shape(self):
        # Plain STM endpoint code stays unchanged-pure, like
        # src/Control/Concurrent/STM/Split/Class.hs.
        self.assert_wave18_shape("stm-split", "0.0.2.1", {
            "src/Control/Concurrent/STM/Split/Class.hs": (
                "module Control.Concurrent.STM.Split.Class where\n"
                "data In = In\n"
                "data Out = Out\n"),
        })

    def test_concurrent_split_pure_shape(self):
        # Plain IO endpoint code stays unchanged-pure, like
        # src/Control/Concurrent/Split/Class.hs.
        self.assert_wave18_shape("concurrent-split", "0.0.1.1", {
            "src/Control/Concurrent/Split/Class.hs": (
                "module Control.Concurrent.Split.Class where\n"
                "data In = In\n"
                "data Out = Out\n"),
        })

    def test_wave18_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat, _want_lic in WAVE18_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_version[(name, version)]["sha256"],
                                 pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave18NegativeTest(unittest.TestCase):
    """Adversarial Wave 18 inputs fail closed, never silently pure/shim."""

    def test_prim_smuggled_into_split_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/List/Split.hs": (
                "module Data.List.Split where\nf x = x\n"),
            "src/Data/List/Split/Bad.hs": (
                "module Data.List.Split.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_safe_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Safe.hs": (
                "module Safe where\nf x = x\n"),
            "cbits/safe-bad.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_semigroups_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Semigroup/Generic.hs": (
                "module Data.Semigroup.Generic where\nf x = x\n"),
            "cbits/semigroups_fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_ghc_api_smuggled_into_intlog_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Math/NumberTheory/Logarithms.hs": (
                "module Math.NumberTheory.Logarithms where\n"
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
        # ghc-exactprint stay locked to the GHC 9.12 AST API; the
        # newly probed vector-stream (base <4.20), data-fix
        # (base <4.21), fail (base <4.9), and
        # foldable1-classes-compat (base <4.22) bounds reject
        # base-4.22, and indexed-traversable-instances needs the
        # unadmitted vector package.
        by_name = {p["name"] for p in load_overlay()["packages"]}
        for name in WAVE18_BLOCKED:
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")

    def test_wave18_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 18.
        by_version = {(p["name"], p["version"])
                      for p in load_overlay()["packages"]}
        for name, version in (("split", "0.2.5"),
                              ("integer-logarithms", "1.0.4"),
                              ("semigroups", "0.20"),
                              ("safe", "0.3.20"),
                              ("stm-split", "0.0.2.0"),
                              ("concurrent-split", "0.0.1.0")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
