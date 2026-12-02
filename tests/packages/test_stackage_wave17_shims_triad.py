# SPDX-License-Identifier: Apache-2.0
"""Wave 17 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R14: the upstream nightly-2026-11-22 tuple/TH-compat/reflection
  closure (`Only-0.1`, `OneTuple-0.4.3`, `th-compat-0.1.7`,
  `reflection-2.1.9`, all pinned in `nix/stackage-914-snapshot.nix`)
  was missing from `packages/status.json`, leaving the overlay at
  122 packages. `Only` is `unchanged-pure` (single Safe module with
  Derive* extensions only, no CPP/TH/FFI); the other three are `pure`
  `shim-required` (library-attributed CPP, plus TH staging:
  `OneTuple` re-exports `tupE` from TH on template-haskell>=2.17,
  `th-compat` selects the native TH>=2.17 Quote/Code path,
  `reflection` gates its `reifyNat` TH path behind the default-on
  template-haskell flag). All four sdists were fetched from Hackage,
  SRI-verified with `nix hash file --sri` against the snapshot pins,
  library modules compiled cleanly with store GHC 9.14.1
  `--make -j2 -O0 -XCPP` (1 Only + 3 OneTuple + 1 th-compat +
  1 reflection + Main in one combined build, exit 0; pre-existing
  upstream warnings only), and a combined driver printed
  deterministic output (`wave17-only=42`, `wave17-solo=True`,
  `wave17-onetuple=7`, `wave17-thcompat=LitE (StringL "hi")`,
  `wave17-reflection=12`, exit 0, stable across reruns).
  `assoc-1.1.1` stays un-admitted: its `.cabal` bound
  (`base >=4.12 && <4.21`) rejects the pinned base-4.22, so
  `bifunctors`/`profunctors`/`semigroupoids` (all hard-require
  `assoc`) stay honestly blocked alongside `doctest-parallel` and
  `ghc-exactprint` (GHC 9.12 AST API).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave17RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after; the pre-change tree is resolved via the
  R14 marker commit, falling back to HEAD while uncommitted).
- `Wave17PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 17 package's real scan evidence classify
  exactly to the overlay's classification, and every Wave 17 SRI pin
  matches its nix oracle verbatim.
- `Wave17NegativeTest`: adversarial inputs fail closed — smuggled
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
WAVE17_PINNED = (
    ("Only", "0.1", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure", "BSD-3-Clause"),
    ("OneTuple", "0.4.3", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("th-compat", "0.1.7", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
    ("reflection", "2.1.9", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure", "BSD-3-Clause"),
)

WAVE17_HASHES = {
    "Only": "sha256-q3qhk+jCV9O9prCzwcvPdM2qhasIyyDC3WK6JIwasmU=",
    "OneTuple": "sha256-ZD0fSOY0gKxtA6jwq1l21mUnybQrH8qB0b83PRAJnGs=",
    "th-compat": "sha256-nibxIjDTiuVtz5T4wTl5ncO3N280NNNc50hHoKJP1f8=",
    "reflection": "sha256-xqfV5BrQ7hoFxmCs9P00sh84Mw7sFl0ka3//s5jln7M=",
}

WAVE17_DRIVER_TOKENS = {
    "Only": ("wave17-only=42",),
    "OneTuple": ("wave17-solo=True", "wave17-onetuple=7"),
    "th-compat": ('wave17-thcompat=LitE (StringL "hi")',),
    "reflection": ("wave17-reflection=12",),
}

# Packages deliberately refused Wave 17 entry: assoc's .cabal bound
# (base >=4.12 && <4.21) rejects the pinned base-4.22, transitively
# blocking bifunctors/profunctors/semigroupoids; doctest-parallel and
# ghc-exactprint stay locked to the GHC 9.12 AST API (per Wave 13).
WAVE17_BLOCKED = ("assoc", "bifunctors", "profunctors", "semigroupoids",
                  "doctest-parallel", "ghc-exactprint")

# R14 marker: unique to the Wave 17 overlay entries. The pre-change
# tree is the marker commit's first parent; while the fix is still
# uncommitted (no marker commit yet) the parent is HEAD itself.
R14_MARKER = "wave17-only=42"


def resolve_pre_change_commit() -> str:
    """Resolve the pre-R14 tree: marker commit's parent, else HEAD."""
    r = subprocess.run(
        ["git", "log", "-n", "1", "--reverse", "--format=%P",
         "-S", R14_MARKER, "--", "packages/status.json"],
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
    tmp = Path(tempfile.mkdtemp(prefix="wave17-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave17RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def test_wave17_packages_present_with_hash_and_license(self):
        # R14: the four tuple/TH-compat/reflection packages were absent.
        for name, version, _nix_rel, _want_class, _want_cat, want_lic in WAVE17_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                key = (name, version)
                self.assertIn(key, self.by_version, f"{name}-{version} missing (R14)")
                entry = self.by_version[key]
                self.assertEqual(entry["sha256"], WAVE17_HASHES[name])
                self.assertEqual(entry["license"], want_lic)

    def test_wave17_categories_and_classifications(self):
        for name, version, _nix_rel, want_class, want_cat, _want_lic in WAVE17_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave17_scanner_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat, _want_lic in WAVE17_PINNED:
            with self.subTest(package=name):
                notes = self.by_version[(name, version)]["notes"]
                self.assertIn("scanner(", notes,
                              f"{name} lacks scanner evidence in notes")
                self.assertIn("library-attributed", notes,
                              f"{name} lacks library-attributed verdict")

    def test_wave17_driver_evidence_notes(self):
        for name, version, _nix_rel, _want_class, _want_cat, _want_lic in WAVE17_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave17 driver printed",
                              self.by_version[(name, version)]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave17_driver_tokens_in_notes(self):
        for name, tokens in WAVE17_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    version = next(v for n, v, _, _, _, _ in WAVE17_PINNED
                                   if n == name)
                    self.assertIn(token,
                                  self.by_version[(name, version)]["notes"],
                                  f"{name} notes lack exact token {token!r}")

    def test_wave17_absent_pre_change(self):
        # Failing-first characterization: the R14 defect is exactly that
        # the pre-change tree lacks all four admissions (overlay at 122).
        pre = load_overlay_at(resolve_pre_change_commit())["packages"]
        by_version = {(p["name"], p["version"]) for p in pre}
        for name, version, _, _, _, _ in WAVE17_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version,
                                 f"{name}-{version} unexpectedly pre-admitted")
        self.assertEqual(len(pre), 122,
                         "pre-change overlay must be the 122-package Wave 16 tree")

    def test_only_single_module_pure_noted(self):
        notes = self.by_version[("Only", "0.1")]["notes"]
        self.assertIn("Data.Tuple.Only", notes)
        self.assertIn("deepseq", notes)

    def test_onetuple_flags_noted(self):
        # Default-on base-ge-4-15/4-16 flags select ghc-prim (no
        # base-orphans); Solo comes from GHC.Tuple on base>=4.18.
        notes = self.by_version[("OneTuple", "0.4.3")]["notes"]
        self.assertIn("base-ge-4-15", notes)
        self.assertIn("ghc-prim", notes)
        self.assertIn("GHC.Tuple", notes)

    def test_th_compat_snapshot_path_noted(self):
        # Snapshot 0.1.7 takes the native TH>=2.17 path; the older
        # bootstrap 0.1.6 stays under its own oracle.
        notes = self.by_version[("th-compat", "0.1.7")]["notes"]
        self.assertIn("2.17", notes)
        self.assertIn("0.1.6", notes)

    def test_reflection_fast_flag_noted(self):
        # Default flags build fast/; slow/ is the unsupported fallback.
        notes = self.by_version[("reflection", "2.1.9")]["notes"]
        self.assertIn("fast/Data/Reflection.hs", notes)
        self.assertIn("slow", notes)


class Wave17PositiveTest(unittest.TestCase):
    """Valid Wave 17 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def assert_wave17_shape(self, name: str, version: str,
                            files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        want = self.by_version[(name, version)]["classification"]
        self.assertEqual(report["classification"], want,
                         f"{name}-{version} shape diverged from overlay verdict")

    def test_only_pure_shape(self):
        # Derive*/Safe pragmas with no CPP/TH/FFI stay unchanged-pure,
        # like src/Data/Tuple/Only.hs.
        self.assert_wave17_shape("Only", "0.1", {
            "src/Data/Tuple/Only.hs": (
                "module Data.Tuple.Only where\n"
                "{-# LANGUAGE DeriveGeneric #-}\n"
                "{-# LANGUAGE Safe #-}\n"
                "newtype Only a = Only { fromOnly :: a }\n"),
        })

    def test_onetuple_cpp_shape(self):
        # MIN_VERSION_base CPP stays shim-required, like
        # src/Data/Tuple/Solo.hs.
        self.assert_wave17_shape("OneTuple", "0.4.3", {
            "src/Data/Tuple/Solo.hs": (
                "module Data.Tuple.Solo where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,18,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_onetuple_th_shape(self):
        # A TH-quotes helper stays shim-required, like
        # src/Data/Tuple/Solo/TH.hs.
        self.assert_wave17_shape("OneTuple", "0.4.3", {
            "src/Data/Tuple/Solo/TH.hs": (
                "module Data.Tuple.Solo.TH where\n"
                "{-# LANGUAGE TemplateHaskellQuotes #-}\n"
                "$(return [])\n"),
        })

    def test_th_compat_cpp_th_shape(self):
        # MIN_VERSION_template_haskell CPP + TH staging stays
        # shim-required, like src/Language/Haskell/TH/Syntax/Compat.hs.
        self.assert_wave17_shape("th-compat", "0.1.7", {
            "src/Language/Haskell/TH/Syntax/Compat.hs": (
                "module Language.Haskell.TH.Syntax.Compat where\n"
                "{-# LANGUAGE CPP #-}\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        })

    def test_reflection_cpp_th_shape(self):
        # CPP + TH-quotes stays shim-required, like
        # fast/Data/Reflection.hs.
        self.assert_wave17_shape("reflection", "2.1.9", {
            "src/Data/Reflection.hs": (
                "module Data.Reflection where\n"
                "{-# LANGUAGE CPP #-}\n"
                "{-# LANGUAGE TemplateHaskellQuotes #-}\n"
                "x = 1\n"),
        })

    def test_wave17_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat, _want_lic in WAVE17_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_version[(name, version)]["sha256"],
                                 pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave17NegativeTest(unittest.TestCase):
    """Adversarial Wave 17 inputs fail closed, never silently pure/shim."""

    def test_prim_smuggled_into_only_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Tuple/Only.hs": (
                "module Data.Tuple.Only where\nf x = x\n"),
            "src/Data/Tuple/Only/Bad.hs": (
                "module Data.Tuple.Only.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_onetuple_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Tuple/Solo.hs": (
                "module Data.Tuple.Solo where\nf x = x\n"),
            "cbits/solo-bad.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_reflection_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Reflection.hs": (
                "module Data.Reflection where\nf x = x\n"),
            "cbits/refl_fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_ghc_api_smuggled_into_th_compat_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Language/Haskell/TH/Syntax/Compat.hs": (
                "module Language.Haskell.TH.Syntax.Compat where\n"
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
        # ghc-exactprint stay locked to the GHC 9.12 AST API.
        by_name = {p["name"] for p in load_overlay()["packages"]}
        for name in WAVE17_BLOCKED:
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")

    def test_wave17_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 17.
        by_version = {(p["name"], p["version"])
                      for p in load_overlay()["packages"]}
        for name, version in (("Only", "0.2"),
                              ("OneTuple", "0.4.2"),
                              ("th-compat", "0.1.5"),
                              ("reflection", "2.1.8")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
