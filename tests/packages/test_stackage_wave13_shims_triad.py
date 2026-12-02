# SPDX-License-Identifier: Apache-2.0
"""Wave 13 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R10: Stackage Wave 13 packages `ghc-paths-0.1.0.12`,
  `template-haskell-lift-0.1.0.0`, `template-haskell-quasiquoter-0.1.0.0`,
  `test-framework-0.8.2.3`, `test-framework-hunit-0.3.0.3`, and
  `test-framework-quickcheck2-0.3.0.7`
  (all pinned in `nix/stackage-914-snapshot.nix`) were missing from
  `packages/status.json`. All six are `pure` `shim-required`:
  `ghc-paths` ships a single CPP-placeholder module filled by its
  build-type Custom `Setup.hs` (`-DGHC_PATHS_*` from the configuring
  GHC); `template-haskell-lift` / `template-haskell-quasiquoter`
  carry CPP + TH staging over `ghc-internal` under `impl(ghc>=9.12)`
  (the quasiquoter module is `Safe`); `test-framework` declares
  cabal-level `default-extensions: CPP` (plus `impl(ghc)`
  `Cpp-Options: -DCOMPILER_GHC`) with the CPP pragma site in
  `src/Test/Framework/Runners/Console/Table.hs`;
  `test-framework-hunit` carries a CPP pragma in its single provider
  module; `test-framework-quickcheck2` carries CPP in its single
  provider module plus cabal `Other-Extensions: CPP` with
  `#if !MIN_VERSION_QuickCheck(2,12,0)` guards (true for pinned
  QuickCheck-2.17.1.0, so legacy code is excluded).
  All six sdists were fetched from Hackage (absent from `/nix/store`),
  SRI-verified with `nix hash file --sri` against the snapshot pin
  (as were the scratch dep sdists `regex-base-0.94.0.3`,
  `regex-posix-0.96.0.2`, `ansi-terminal-1.1.5`,
  `ansi-terminal-types-1.1.3`, `colour-2.3.7`, `prettyprinter-1.7.2`,
  `prettyprinter-ansi-terminal-1.1.4`,
  `prettyprinter-compat-ansi-wl-pprint-1.1.1`, `tagged-0.8.10`,
  `hostname-1.0`, `random-1.3.1`, `splitmix-0.1.3.2`,
  `data-array-byte-0.1.0.2`, `xml-1.3.14`, `HUnit-1.6.2.0`,
  `QuickCheck-2.17.1.0`, `call-stack-0.4.0`, `syb-0.7.4`),
  library modules compiled cleanly with store GHC 9.14.1 `--make -j2`
  (per-package flags: exact `-DGHC_PATHS_*` emulation of what
  `Setup.hs` generates for `ghc-paths`; `colour` built as a registered
  trusted unit emulating cabal per-package trust for the `Safe`
  `ansi-terminal-types` import; `Paths_regex_base` /
  `Paths_regex_posix` stubs for autogen modules; `hsc2hs` for
  `Wrap.hsc`; exact `MIN_VERSION_random` / `MIN_VERSION_QuickCheck`
  emulation with the remaining `MIN_VERSION_*` predefined by GHC 9.14;
  `-DCOMPILER_GHC` per the `impl(ghc)` cabal stanza; `-Imisc` plus
  `-optP-Wno-expansion-to-defined` for the pre-existing upstream
  `version-compatibility-macros.h` clang wart; `ansi-wl-pprint`
  resolved to its real `prettyprinter-compat-ansi-wl-pprint`
  implementation; `cbits/myfree.o` + `cbits-apple/init.o`
  `-DSPLITMIX_INIT_C` for the link on darwin),
  and a combined driver printed deterministic output
  (`wave13-lift=AppE (ConE GHC.Internal.Types.I#) (LitE (IntPrimL 42))`
  + `wave13-qq=refused` + `wave13-paths=<store-ghc-libdir>` +
  `wave13-plus: [OK]` + `wave13-rev: [OK, passed 100 tests]`,
  exit 0).
  `doctest-parallel-0.4.1` and `ghc-exactprint-1.12.1.0` stay
  un-admitted: `ghc-exactprint` is locked to the GHC 9.12 AST API
  (`ghc >=9.12 && <9.13`, `base >=4.21 && <4.22`) and fails against
  the pinned 9.14.1 `ghc` API with genuine `GRHSs`/`XCGRHS`
  type errors; `doctest-parallel` imports its parsers, so it is
  transitively blocked.

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave13RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after).
- `Wave13PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 13 package's real scan evidence classify exactly
  to the overlay's classification, and every Wave 13 SRI pin matches its
  nix oracle verbatim.
- `Wave13NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and the two blocked
  packages (`doctest-parallel`, `ghc-exactprint`) plus near-miss
  versions are refused overlay entry.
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
WAVE13_PINNED = (
    ("ghc-paths", "0.1.0.12", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("template-haskell-lift", "0.1.0.0", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("template-haskell-quasiquoter", "0.1.0.0", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("test-framework", "0.8.2.3", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("test-framework-hunit", "0.3.0.3", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("test-framework-quickcheck2", "0.3.0.7", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
)

WAVE13_HASHES = {
    "ghc-paths": "sha256-bsvmdtBzyweYnGHOTFcJxOZ8vv3S1VpAlfk4i2/ixIQ=",
    "template-haskell-lift": "sha256-+iIeAhhQPo+7RH3A7UBeQ/E8UEAFUITMDLbKZQGn8Sc=",
    "template-haskell-quasiquoter": "sha256-DsrnjmLe+3NZOTioYQyGBPhd52jH9mOpaEo5cdoR9Rs=",
    "test-framework": "sha256-MQp4bJAMOp6OodikRwifXBHYswKNIhgqI7NL9uHHxV4=",
    "test-framework-hunit": "sha256-ZnsGg2zU5S969i4QPzO8UbhMrLhBnL8dDHkmHNnUu0Y=",
    "test-framework-quickcheck2": "sha256-fn0MTr9Lkh/jUCDiUbekLFmnvkCk/4wXCuZtOmad95U=",
}

WAVE13_DRIVER_TOKENS = {
    "template-haskell-lift": (
        "wave13-lift=AppE (ConE GHC.Internal.Types.I#) (LitE (IntPrimL 42))",),
    "template-haskell-quasiquoter": ("wave13-qq=refused",),
    "ghc-paths": ("wave13-paths=", "ghc-9.14.1"),
    "test-framework": ("Passed 2, Failed 0",),
    "test-framework-hunit": ("wave13-plus: [OK]",),
    "test-framework-quickcheck2": ("wave13-rev: [OK, passed 100 tests]",),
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
    tmp = Path(tempfile.mkdtemp(prefix="wave13-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave13RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def test_ghc_paths_present_with_snapshot_hash(self):
        # R10: ghc-paths-0.1.0.12 was absent from the overlay.
        self.assertIn("ghc-paths", self.by_name,
                      "ghc-paths missing from overlay (R10)")
        entry = self.by_name["ghc-paths"]
        self.assertEqual(entry["version"], "0.1.0.12")
        self.assertEqual(entry["sha256"], WAVE13_HASHES["ghc-paths"])

    def test_template_haskell_lift_present_with_snapshot_hash(self):
        # R10: template-haskell-lift-0.1.0.0 was absent from the overlay.
        self.assertIn("template-haskell-lift", self.by_name,
                      "template-haskell-lift missing from overlay (R10)")
        entry = self.by_name["template-haskell-lift"]
        self.assertEqual(entry["version"], "0.1.0.0")
        self.assertEqual(entry["sha256"],
                         WAVE13_HASHES["template-haskell-lift"])

    def test_template_haskell_quasiquoter_present_with_snapshot_hash(self):
        # R10: template-haskell-quasiquoter-0.1.0.0 was absent from the overlay.
        self.assertIn("template-haskell-quasiquoter", self.by_name,
                      "template-haskell-quasiquoter missing from overlay (R10)")
        entry = self.by_name["template-haskell-quasiquoter"]
        self.assertEqual(entry["version"], "0.1.0.0")
        self.assertEqual(entry["sha256"],
                         WAVE13_HASHES["template-haskell-quasiquoter"])

    def test_test_framework_present_with_snapshot_hash(self):
        # R10: test-framework-0.8.2.3 was absent from the overlay.
        # (Wave 12 explicitly refused it entry without a wave admission;
        # this wave is that admission.)
        self.assertIn("test-framework", self.by_name,
                      "test-framework missing from overlay (R10)")
        entry = self.by_name["test-framework"]
        self.assertEqual(entry["version"], "0.8.2.3")
        self.assertEqual(entry["sha256"], WAVE13_HASHES["test-framework"])

    def test_test_framework_hunit_present_with_snapshot_hash(self):
        # R10: test-framework-hunit-0.3.0.3 was absent from the overlay.
        self.assertIn("test-framework-hunit", self.by_name,
                      "test-framework-hunit missing from overlay (R10)")
        entry = self.by_name["test-framework-hunit"]
        self.assertEqual(entry["version"], "0.3.0.3")
        self.assertEqual(entry["sha256"],
                         WAVE13_HASHES["test-framework-hunit"])

    def test_test_framework_quickcheck2_present_with_snapshot_hash(self):
        # R10: test-framework-quickcheck2-0.3.0.7 was absent from the overlay.
        self.assertIn("test-framework-quickcheck2", self.by_name,
                      "test-framework-quickcheck2 missing from overlay (R10)")
        entry = self.by_name["test-framework-quickcheck2"]
        self.assertEqual(entry["version"], "0.3.0.7")
        self.assertEqual(entry["sha256"],
                         WAVE13_HASHES["test-framework-quickcheck2"])

    def test_wave13_categories_and_classifications(self):
        for name, _version, _nix_rel, want_class, want_cat in WAVE13_PINNED:
            with self.subTest(package=name):
                entry = self.by_name[name]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave13_native_deps_empty(self):
        # All six Wave 13 libraries declare no system (C) libraries.
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE13_PINNED:
            with self.subTest(package=name):
                self.assertEqual(self.by_name[name]["native_deps"], [],
                                 f"{name} must declare no native deps")

    def test_wave13_scanner_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE13_PINNED:
            with self.subTest(package=name):
                self.assertIn("scanner(", self.by_name[name]["notes"],
                              f"{name} lacks scanner evidence in notes")

    def test_wave13_driver_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE13_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave13 driver printed",
                              self.by_name[name]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave13_driver_tokens_in_notes(self):
        for name, tokens in WAVE13_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    self.assertIn(token, self.by_name[name]["notes"],
                                  f"{name} notes lack exact driver token {token!r}")

    def test_ghc_paths_custom_setup_noted(self):
        # The CPP placeholders are filled by the Custom Setup.hs, which the
        # wave emulated exactly against the store GHC.
        notes = self.by_name["ghc-paths"]["notes"]
        self.assertIn("Custom", notes)
        self.assertIn("Setup.hs", notes)
        self.assertIn("GHC_PATHS_LIBDIR", notes)
        self.assertIn("library-attributed", notes)

    def test_lift_th_split_noted(self):
        # Lift.hs stages TH over ghc-internal under impl(ghc>=9.12).
        notes = self.by_name["template-haskell-lift"]["notes"]
        self.assertIn("Language.Haskell.TH.Lift", notes)
        self.assertIn("template_haskell", notes)
        self.assertIn("ghc-internal", notes)

    def test_quasiquoter_safe_and_refusal_noted(self):
        # The quasiquoter module is Safe and its default quoter refuses.
        notes = self.by_name["template-haskell-quasiquoter"]["notes"]
        self.assertIn("Safe", notes)
        self.assertIn("defaultQuasiQuoter", notes)
        self.assertIn("template_haskell", notes)
        self.assertIn("ghc-internal", notes)

    def test_test_framework_trust_and_staging_noted(self):
        # The colour trusted-unit emulation, Paths stubs, hsc2hs, and the
        # MIN_VERSION emulation must be recorded.
        notes = self.by_name["test-framework"]["notes"]
        self.assertIn("trusted", notes)
        self.assertIn("Paths_regex_posix", notes)
        self.assertIn("hsc2hs", notes)
        self.assertIn("MIN_VERSION_QuickCheck", notes)
        self.assertIn("COMPILER_GHC", notes)
        self.assertIn("library-attributed", notes)
        self.assertIn("prettyprinter-compat-ansi-wl-pprint", notes)

    def test_test_framework_hunit_provider_noted(self):
        notes = self.by_name["test-framework-hunit"]["notes"]
        self.assertIn("Test.Framework.Providers.HUnit", notes)
        self.assertIn("HUnit", notes)
        self.assertIn("library-attributed", notes)

    def test_test_framework_quickcheck2_guards_noted(self):
        # The MIN_VERSION_QuickCheck(2,12,0) guards exclude legacy code for
        # the pinned QuickCheck-2.17.1.0.
        notes = self.by_name["test-framework-quickcheck2"]["notes"]
        self.assertIn("MIN_VERSION_QuickCheck(2,12,0)", notes)
        self.assertIn("QuickCheck-2.17.1.0", notes)
        self.assertIn("Other-Extensions", notes)
        self.assertIn("library-attributed", notes)


class Wave13PositiveTest(unittest.TestCase):
    """Valid Wave 13 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def assert_wave13_shape(self, name: str, files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        self.assertEqual(report["classification"], self.by_name[name]["classification"],
                         f"{name} shape diverged from overlay verdict")

    def test_ghc_paths_cpp_shape(self):
        # A CPP-placeholder module like GHC/Paths.hs stays shim-required.
        self.assert_wave13_shape("ghc-paths", {
            "GHC/Paths.hs": (
                "module GHC.Paths where\n"
                "{-# LANGUAGE CPP #-}\n"
                "libdir = GHC_PATHS_LIBDIR\n"),
            "Setup.hs": (
                "module Main where\n"
                "{-# LANGUAGE CPP #-}\n"
                "main = return ()\n"),
        })

    def test_lift_cpp_and_th_shape(self):
        self.assert_wave13_shape("template-haskell-lift", {
            "src/Language/Haskell/TH/Lift.hs": (
                "module Language.Haskell.TH.Lift where\n"
                "{-# LANGUAGE CPP #-}\n"
                "{-# LANGUAGE TemplateHaskellQuotes #-}\n"
                "x = 1\n"),
        })

    def test_quasiquoter_cpp_and_th_shape(self):
        self.assert_wave13_shape("template-haskell-quasiquoter", {
            "src/Language/Haskell/TH/QuasiQuoter.hs": (
                "module Language.Haskell.TH.QuasiQuoter where\n"
                "{-# LANGUAGE Safe #-}\n"
                "{-# LANGUAGE CPP #-}\n"
                "$(return [])\n"),
        })

    def test_test_framework_cpp_shape(self):
        # A pragma-only CPP module like Table.hs keeps the tree
        # shim-required [cpp].
        report = scanner.scan_directory(write_tree({
            "src/Test/Framework/Runners/Console/Table.hs": (
                "module Test.Framework.Runners.Console.Table where\n"
                "{-# LANGUAGE CPP #-}\n"
                "f x = x\n"),
            "test-framework.cabal": (
                "cabal-version: 1.18\n"
                "name: test-framework\n"
                "version: 0.8.2.3\n"
                "library\n"
                "  default-extensions: CPP\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("cpp", report["surfaces"])

    def test_test_framework_hunit_cpp_shape(self):
        self.assert_wave13_shape("test-framework-hunit", {
            "Test/Framework/Providers/HUnit.hs": (
                "module Test.Framework.Providers.HUnit where\n"
                "{-# LANGUAGE CPP #-}\n"
                "f x = x\n"),
        })

    def test_test_framework_quickcheck2_cabal_cpp_shape(self):
        # Cabal Other-Extensions CPP plus a MIN_VERSION guard keeps the
        # tree shim-required [cpp].
        report = scanner.scan_directory(write_tree({
            "test-framework-quickcheck2.cabal": (
                "cabal-version: 1.18\n"
                "name: test-framework-quickcheck2\n"
                "version: 0.3.0.7\n"
                "library\n"
                "  other-extensions: CPP\n"),
            "Test/Framework/Providers/QuickCheck2.hs": (
                "module Test.Framework.Providers.QuickCheck2 where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if !MIN_VERSION_QuickCheck(2,12,0)\n"
                "old = 1\n"
                "#endif\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("cpp", report["surfaces"])

    def test_wave13_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat in WAVE13_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_name[name]["sha256"], pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave13NegativeTest(unittest.TestCase):
    """Adversarial Wave 13 inputs fail closed, never silently pure."""

    def test_prim_smuggled_into_hunit_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Test/Framework/Providers/HUnit.hs": (
                "module Test.Framework.Providers.HUnit where\n"
                "{-# LANGUAGE CPP #-}\n"),
            "Test/Framework/Providers/HUnit/Bad.hs": (
                "module Test.Framework.Providers.HUnit.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_tf_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Test/Framework.hs": (
                "module Test.Framework where\nf x = x\n"),
            "cbits/tf_badge.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_paths_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "GHC/Paths.hs": (
                "module GHC.Paths where\n"
                "{-# LANGUAGE CPP #-}\n"
                "libdir = GHC_PATHS_LIBDIR\n"),
            "cbits/paths_fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_th_smuggled_into_pure_shape_refused(self):
        # A TH splice in an otherwise pure tree must keep it out of
        # unchanged-pure and surface template_haskell.
        report = scanner.scan_directory(write_tree({
            "Test/DocTest/Helpers.hs": (
                "module Test.DocTest.Helpers where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertNotEqual(report["classification"], "unchanged-pure")
        self.assertIn("template_haskell", report["surfaces"])

    def test_cmm_smuggled_into_qc2_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Test/Framework/Providers/QuickCheck2.hs": (
                "module Test.Framework.Providers.QuickCheck2 where\n"
                "{-# LANGUAGE CPP #-}\n"),
            "cbits/qc2.cmm": 'section "qc2" { }\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("handwritten_cmm", report["surfaces"])

    def test_blocked_packages_pinned_but_refused_overlay_entry(self):
        # doctest-parallel-0.4.1 and ghc-exactprint-1.12.1.0 stay out:
        # ghc-exactprint is locked to the GHC 9.12 AST API and fails
        # against the pinned 9.14.1 ghc API; doctest-parallel imports
        # its parsers and is transitively blocked.
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        for name in ("doctest-parallel", "ghc-exactprint"):
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")
        pins = load_nix_pins("nix/stackage-914-snapshot.nix")
        self.assertIn(("doctest-parallel", "0.4.1"), pins,
                      "doctest-parallel-0.4.1 expected SRI-pinned in snapshot")
        self.assertIn(("ghc-exactprint", "1.12.1.0"), pins,
                      "ghc-exactprint-1.12.1.0 expected SRI-pinned in snapshot")

    def test_wave13_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 13.
        by_name = {(p["name"], p["version"]) for p in load_overlay()["packages"]}
        for name, version in (("ghc-paths", "0.1.0.11"),
                              ("template-haskell-lift", "0.1.1.0"),
                              ("template-haskell-quasiquoter", "0.1.1.0"),
                              ("test-framework", "0.8.2.2"),
                              ("test-framework-hunit", "0.3.0.2"),
                              ("test-framework-quickcheck2", "0.3.0.6")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_name)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
