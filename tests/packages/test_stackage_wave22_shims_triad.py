# SPDX-License-Identifier: Apache-2.0
"""Wave 22 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R19: the free-monad/adjunction closure (`invariant-0.6.5`,
  `free-5.2`, `adjunctions-4.4.4`, `kan-extensions-5.2.8`) plus the
  `monad-control` companion `lifted-base-0.2.3.12` was missing from
  `packages/status.json`, leaving the overlay at 150 packages. The
  Hackage `revision 8` of `free-5.2` widens its library template-haskell
  bound to `template-haskell >= 2.11 && < 2.25` (the sdist tarball still
  carries the rev0 `template-haskell < 2.21` bound), which cleanly resolves
  the `free` block on the GHC 9.14.1 `template-haskell-2.24.0.0` and
  transitively unblocks `adjunctions` and `kan-extensions`
  (`kan-extensions` additionally rides the Wave 22 `invariant`
  admission). All 5 sdists were fetched from Hackage and SRI-verified
  with `nix hash file --sri`, the 19 support sdists (`assoc`,
  `base-orphans`, `bifunctors`, `comonad`, `contravariant`, `distributive`,
  `hashable`, `indexed-traversable`, `monad-control`, `profunctors`,
  `semigroupoids`, `semigroups`, `StateVar`, `tagged`, `th-abstraction`,
  `transformers-base`, `transformers-compat`, `unordered-containers`,
  `void`, at their existing overlay pins) were re-fetched and verified
  byte-identical to their overlay pins, all 56 new library modules plus
  the support closure compiled cleanly with store GHC 9.14.1
  `--make -j2 -O0` (exit 0; only pre-existing upstream warnings), and a
  combined driver printed deterministic output
  (`wave22-invariant=41`, `wave22-free=66`,
  `wave22-adjunctions=41`, `wave22-kan=43`, `wave22-lifted=44`, exit 0,
  stable across reruns). `MIN_VERSION_` macros for the source-built
  support packages come from GHC itself (registered scratch units are
  exposed, so no `-optP-include` header is needed and none is passed).
  `lifted-base-0.2.3.12` (2018) needs `-XNondecreasingIndentation`: its
  let-bound do-blocks sit at exactly the bound-variable column (same wart
  class as Wave 7 `happy-lib` `ProduceCode.lhs` under this GHC).
  `witherable-0.5` stays honestly blocked (its library needs the
  unadmitted `vector` plus `indexed-traversable-instances`, which itself
  needs `vector`), as does `indexed-traversable-instances`.

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave22RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after; the pre-change tree is resolved via the
  R19 marker commit, falling back to HEAD while uncommitted).
- `Wave22PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 22 package's real scan evidence classify
  exactly to the overlay's classification, and every Wave 22 SRI
  matches its lane-verified Hackage hash.
- `Wave22NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and pinned-but-wrong
  versions plus bound-blocked packages are refused overlay entry.
"""
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import package_surface_scanner as scanner

# None of the five are pinned in nix/stackage-914-snapshot.nix: that
# oracle file carries only the Wave 5-12 era pins plus honestly-blocked
# leftovers, so the SRIs below are the lane-verified
# `nix hash file --sri` hashes of the Hackage sdists, whose versions
# follow upstream (adjunctions-4.4.4 and kan-extensions-5.2.8 are the
# current Hackage tips; free-5.2 needs its Hackage revision 8).
WAVE22_PINNED = (
    ("invariant", "0.6.5", "shim-required", "pure", "BSD-2-Clause"),
    ("free", "5.2", "shim-required", "pure", "BSD-3-Clause"),
    ("adjunctions", "4.4.4", "shim-required", "pure", "BSD-2-Clause"),
    ("kan-extensions", "5.2.8", "shim-required", "pure", "BSD-3-Clause"),
    ("lifted-base", "0.2.3.12", "shim-required", "pure", "BSD-3-Clause"),
)

WAVE22_HASHES = {
    "invariant": "sha256-Ymvex8kl+w8ViW3Md2mSywCl/PmSEVKME+dTXnI5bjo=",
    "free": "sha256-coZ/fIkXMmN2Vzbo05XpQpHxqupibssdZz1yzpC5T4k=",
    "adjunctions": "sha256-IUCNm9PHQzG1V86GKB5ZL1ZGbhnSp+PzfkBlIDpmMUU=",
    "kan-extensions": "sha256-922qRKgNQjyEnV+1UuKiCx4vR7Y4yImjTLGlvRqwjSE=",
    "lifted-base": "sha256-wTSpX1Z1Cq6AbjiVe7A8WWJ82hYDSvngCgK2mUdDF8U=",
}

WAVE22_DRIVER_TOKENS = {
    "invariant": ("wave22-invariant=41",),
    "free": ("wave22-free=66",),
    "adjunctions": ("wave22-adjunctions=41",),
    "kan-extensions": ("wave22-kan=43",),
    "lifted-base": ("wave22-lifted=44",),
}

# Packages deliberately refused Wave 22 entry: witherable-0.5's library
# needs vector plus indexed-traversable-instances, and
# indexed-traversable-instances needs the unadmitted vector package.
# free/adjunctions/kan-extensions are NOT blocked: the free revision 8
# template-haskell widening unblocks the whole chain.
WAVE22_BLOCKED = ("witherable", "indexed-traversable-instances")

# R19 marker: unique to the Wave 22 overlay entries (quote-free so it
# matches the raw JSON bytes). The pre-change tree is the marker
# commit's first parent; while the fix is still uncommitted (no marker
# commit yet) the parent is HEAD itself.
R19_MARKER = "wave22-kan=43"


def resolve_pre_change_commit() -> str:
    """Resolve the pre-R19 tree: marker commit's parent, else HEAD."""
    r = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", R19_MARKER, "--", "packages/status.json"],
        capture_output=True, text=True, cwd=ROOT)
    lines = (r.stdout or "").strip().splitlines()
    if r.returncode == 0 and lines and lines[0].strip().split():
        return lines[0].strip().split()[0]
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
    tmp = Path(tempfile.mkdtemp(prefix="wave22-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave22RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def test_wave22_packages_present_with_hash_and_license(self):
        # R19: the five-package closure was absent.
        for name, version, _want_class, _want_cat, want_lic in WAVE22_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                key = (name, version)
                self.assertIn(key, self.by_version, f"{name}-{version} missing (R19)")
                entry = self.by_version[key]
                self.assertEqual(entry["sha256"], WAVE22_HASHES[name])
                self.assertEqual(entry["license"], want_lic)

    def test_wave22_categories_and_classifications(self):
        for name, version, want_class, want_cat, _want_lic in WAVE22_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave22_scanner_evidence_notes(self):
        for name, version, _want_class, _want_cat, _want_lic in WAVE22_PINNED:
            with self.subTest(package=name):
                notes = self.by_version[(name, version)]["notes"]
                self.assertIn("scanner(", notes,
                              f"{name} lacks scanner evidence in notes")

    def test_wave22_driver_evidence_notes(self):
        for name, version, _want_class, _want_cat, _want_lic in WAVE22_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave22 driver printed",
                              self.by_version[(name, version)]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave22_driver_tokens_in_notes(self):
        for name, tokens in WAVE22_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    version = next(v for n, v, _, _, _ in WAVE22_PINNED
                                   if n == name)
                    self.assertIn(token,
                                  self.by_version[(name, version)]["notes"],
                                  f"{name} notes lack exact token {token!r}")

    def test_wave22_absent_pre_change(self):
        # Failing-first characterization: the R19 defect is exactly that
        # the pre-change tree lacks all five admissions (overlay at 150).
        pre = load_overlay_at(resolve_pre_change_commit())["packages"]
        by_version = {(p["name"], p["version"]) for p in pre}
        for name, version, _, _, _ in WAVE22_PINNED:
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version,
                                 f"{name}-{version} unexpectedly pre-admitted")
        self.assertEqual(len(pre), 150,
                         "pre-change overlay must be the 150-package Wave 21 tree")

    def test_free_rev8_noted(self):
        # The sdist tarball carries the rev0 bound
        # (template-haskell < 2.21); Hackage revision 8 (not the sdist)
        # widens template-haskell past the GHC 9.14 th-2.24.
        notes = self.by_version[("free", "5.2")]["notes"]
        self.assertIn("revision 8", notes)
        self.assertIn("2.25", notes)
        self.assertIn("2.21", notes)

    def test_adjunctions_free_chain_noted(self):
        # adjunctions consumes free; kan-extensions consumes adjunctions,
        # free, and invariant.
        notes = self.by_version[("adjunctions", "4.4.4")]["notes"]
        self.assertIn("free", notes)
        self.assertIn("Data.Functor.Rep", notes)
        kan_notes = self.by_version[("kan-extensions", "5.2.8")]["notes"]
        self.assertIn("adjunctions", kan_notes)
        self.assertIn("invariant", kan_notes)

    def test_free_th_staging_noted(self):
        # The library stages TH splices at build time
        # (makeFree in Control.Monad.Free.TH).
        notes = self.by_version[("free", "5.2")]["notes"]
        self.assertIn("template_haskell", notes)
        self.assertIn("sandbox", notes)

    def test_invariant_th_staging_noted(self):
        # Invariant's TH helper module stages splices at build time.
        notes = self.by_version[("invariant", "0.6.5")]["notes"]
        self.assertIn("template_haskell", notes)
        self.assertIn("sandbox", notes)

    def test_lifted_base_ndi_noted(self):
        # 2018-era let-bound do-block layout needs the
        # NondecreasingIndentation relaxation under GHC 9.14.1 (same wart
        # class as Wave 7 happy-lib ProduceCode.lhs).
        notes = self.by_version[("lifted-base", "0.2.3.12")]["notes"]
        self.assertIn("NondecreasingIndentation", notes)
        self.assertIn("GHC-58481", notes)


class Wave22PositiveTest(unittest.TestCase):
    """Valid Wave 22 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        pkgs = load_overlay()["packages"]
        cls.by_version = {(p["name"], p["version"]): p for p in pkgs}

    def assert_wave22_shape(self, name: str, version: str,
                            files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        want = self.by_version[(name, version)]["classification"]
        self.assertEqual(report["classification"], want,
                         f"{name}-{version} shape diverged from overlay verdict")

    def test_invariant_th_shape(self):
        # A CPP+TH library module stays shim-required, like
        # src/Data/Functor/Invariant/TH.hs.
        self.assert_wave22_shape("invariant", "0.6.5", {
            "src/Data/Functor/Invariant/TH.hs": (
                "module Data.Functor.Invariant.TH where\n"
                "{-# LANGUAGE CPP, TemplateHaskell #-}\n"
                "#if MIN_VERSION_tagged(0,8,6)\n"
                "x = 1\n"
                "#endif\n"
                "$(return [])\n"),
        })

    def test_free_th_shape(self):
        # A CPP+TH library module stays shim-required, like
        # src/Control/Monad/Free/TH.hs.
        self.assert_wave22_shape("free", "5.2", {
            "src/Control/Monad/Free/TH.hs": (
                "module Control.Monad.Free.TH where\n"
                "{-# LANGUAGE CPP, TemplateHaskell #-}\n"
                "#if MIN_VERSION_template_haskell(2,11,0)\n"
                "x = 1\n"
                "#endif\n"
                "$(return [])\n"),
        })

    def test_adjunctions_cpp_shape(self):
        # CPP alone stays shim-required, like
        # src/Data/Functor/Adjunction.hs.
        self.assert_wave22_shape("adjunctions", "4.4.4", {
            "src/Data/Functor/Adjunction.hs": (
                "module Data.Functor.Adjunction where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,9,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_kan_extensions_cpp_shape(self):
        # CPP alone stays shim-required, like
        # src/Data/Functor/Kan/Lan.hs.
        self.assert_wave22_shape("kan-extensions", "5.2.8", {
            "src/Data/Functor/Kan/Lan.hs": (
                "module Data.Functor.Kan.Lan where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,11,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_lifted_base_cpp_shape(self):
        # A MIN_VERSION/CPP-gated library module stays shim-required,
        # like src/Control/Concurrent/MVar/Lifted.hs.
        self.assert_wave22_shape("lifted-base", "0.2.3.12", {
            "src/Control/Concurrent/MVar/Lifted.hs": (
                "module Control.Concurrent.MVar.Lifted where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,3,0)\n"
                "x = 1\n"
                "#endif\n"),
        })

    def test_wave22_sri_match_lane_verified_hashes(self):
        for name, version, _want_class, _want_cat, _want_lic in WAVE22_PINNED:
            with self.subTest(package=name):
                entry = self.by_version[(name, version)]
                self.assertEqual(entry["sha256"], WAVE22_HASHES[name],
                                 f"hash drift for {name}-{version}")

    def test_wave22_hackage_provenance_noted(self):
        # The snapshot oracle carries no Wave 22 pins, so provenance is
        # the lane-recorded Hackage fetch plus `nix hash file --sri`.
        for name, version, _want_class, _want_cat, _want_lic in WAVE22_PINNED:
            with self.subTest(package=name):
                notes = self.by_version[(name, version)]["notes"]
                self.assertIn("Hackage", notes)
                self.assertIn("nix hash file --sri", notes)


class Wave22NegativeTest(unittest.TestCase):
    """Adversarial Wave 22 inputs fail closed, never silently pure/shim."""

    def test_prim_smuggled_into_invariant_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Functor/Invariant.hs": (
                "module Data.Functor.Invariant where\nf x = x\n"),
            "src/Data/Functor/Invariant/Bad.hs": (
                "module Data.Functor.Invariant.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_free_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Control/Monad/Free.hs": (
                "module Control.Monad.Free where\nf x = x\n"),
            "cbits/free-bad.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_adjunctions_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Functor/Adjunction.hs": (
                "module Data.Functor.Adjunction where\nf x = x\n"),
            "cbits/adj-fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_ghc_api_smuggled_into_kan_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Data/Functor/Kan/Lan.hs": (
                "module Data.Functor.Kan.Lan where\n"
                "import GHC.StgToCmm.Monad\n"),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_ghc_api", report["surfaces"])

    def test_th_only_package_never_pure(self):
        # Template Haskell staging alone forces shim-required, never
        # unchanged-pure.
        report = scanner.scan_directory(write_tree({
            "src/Data/LiftedTH.hs": (
                "module Data.LiftedTH where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("template_haskell", report["surfaces"])

    def test_bound_blocked_packages_refused_overlay_entry(self):
        # witherable-0.5's library needs the unadmitted vector package
        # plus indexed-traversable-instances, which itself needs vector.
        # The free/adjunctions/kan-extensions chain is deliberately NOT
        # blocked: this wave admits it via the free revision 8
        # template-haskell widening.
        by_name = {p["name"] for p in load_overlay()["packages"]}
        for name in WAVE22_BLOCKED:
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")

    def test_wave22_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without lane verification must not alias
        # Wave 22.
        by_version = {(p["name"], p["version"])
                      for p in load_overlay()["packages"]}
        for name, version in (("invariant", "0.6.4"),
                              ("free", "5.1.4"),
                              ("adjunctions", "4.4.3"),
                              ("kan-extensions", "5.2.7"),
                              ("lifted-base", "0.2.3.10")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_version)


if __name__ == "__main__":
    unittest.main()
