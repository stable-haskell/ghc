# SPDX-License-Identifier: Apache-2.0
"""Wave 12 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R9: Stackage Wave 12 packages `file-embed-0.0.16.0`,
  `optparse-applicative-0.19.0.0`, `regex-tdfa-1.3.2.7`, `tasty-1.5.5`,
  `tasty-hunit-0.10.2`, and `tasty-quickcheck-0.11.1`
  (all pinned in `nix/stackage-914-snapshot.nix`) were missing from
  `packages/status.json`. Five are `pure` `shim-required`, one is
  `pure` `unchanged-pure`, and one is `pure` `unsupported-private-rts`:
  `file-embed` library CPP + TemplateHaskell in `Data/FileEmbed.hs`
  (test-only TH in `test/main.hs`); `optparse-applicative` library CPP in
  5 `src/` modules (the 5 `template_haskell` hits in
  `src/Options/Applicative/BashCompletion.hs` are bash `$(...)` command
  substitution inside string literals, not TH splices — zero
  TemplateHaskell pragmas and zero template-haskell build-dep in the
  library; TH is confined to `tests/test.hs`); `regex-tdfa` library
  `default-extensions` declare `ForeignFunctionInterface` +
  `UnliftedFFITypes` (+ `MagicHash`/`UnboxedTuples`) with
  `other-extensions: CPP` (INV-FFI-003, hence
  `unsupported-private-rts`), plus `template_haskell` in
  `lib/Text/Regex/TDFA/ReadRegex.hs`; `tasty` library CPP in 5 `Test/`
  modules plus cabal-level `default-extensions: CPP`, with
  `foreign import capi safe "wchar.h wcwidth"` in
  `Test/Tasty/Ingredients/ConsoleReporter.hs` (under `-DUSE_WCWIDTH`,
  matching default `flag(unix)`); `tasty-hunit` with zero CPP/FFI/TH
  surfaces in all 5 files; `tasty-quickcheck` with a surface-clean
  single library module (`Test.Tasty.QuickCheck`) whose CPP surface
  comes from the cabal library `default-extensions: CPP`.
  All six sdists were fetched from Hackage (absent from `/nix/store`),
  SRI-verified with `nix hash file --sri` against the snapshot pin
  (as were the twelve scratch dep sdists `colour-2.3.7`,
  `ansi-terminal-types-1.1.3`, `ansi-terminal-1.1.5`,
  `terminal-size-0.3.4`, `prettyprinter-1.7.2`,
  `prettyprinter-ansi-terminal-1.1.4`, `tagged-0.8.10`,
  `regex-base-0.94.0.3`, `splitmix-0.1.3.2`, `random-1.3.1`,
  `QuickCheck-2.17.1.0`, `call-stack-0.4.0`),
  library modules compiled cleanly with store GHC 9.14.1 `--make -j2`
  (per-package flags: `-XSafe -XNoImplicitPrelude` for `regex-base`,
  `-Imisc` for both prettyprinters, `hsc2hs` for the `terminal-size`
  `Posix.hsc`, `cbits-apple/init.c` + `-DSPLITMIX_INIT_C=1` for
  `splitmix` on darwin, `-DUSE_WCWIDTH`, `MIN_VERSION_*` emulation with
  only the three scratch-built packages defined since GHC 9.14
  predefines the rest, `-optP-Wno-expansion-to-defined` for the
  pre-existing upstream `version-compatibility-macros.h` clang wart,
  `Paths_*` stubs for the two `autogen-modules`),
  and a combined driver printed deterministic output
  (`file-embed=5` + `optparse=wave12` + `regex=True` +
  `tasty=built` + `tasty=done`).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave12RegressionTest`: exact failing-first reproducers (fail before
  the fix, pass after).
- `Wave12PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 12 package's real scan evidence classify exactly
  to the overlay's classification, and every Wave 12 SRI pin matches its
  nix oracle verbatim.
- `Wave12NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and unadmitted
  packages (post-wave-13: `doctest-parallel` / `ghc-exactprint`,
  near-miss versions) are refused overlay entry. (`test-framework`
  was refused here only until its wave 13 admission.)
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
WAVE12_PINNED = (
    ("file-embed", "0.0.16.0", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("optparse-applicative", "0.19.0.0", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("regex-tdfa", "1.3.2.7", "nix/stackage-914-snapshot.nix",
     "unsupported-private-rts", "pure"),
    ("tasty", "1.5.5", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("tasty-hunit", "0.10.2", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure"),
    ("tasty-quickcheck", "0.11.1", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
)

WAVE12_HASHES = {
    "file-embed": "sha256-XxhnLv+TY1VVfN0WOQVFEgXX7iJ0LtrDE90nz0Kj9BU=",
    "optparse-applicative": "sha256-zxau79ghcwx3OER/p8a3rafKHJzCVADWTvKDKU00WHE=",
    "regex-tdfa": "sha256-kJtQ0MtwO72PDmJ+2l1xAbz8fDcyBbLhohh+msz5qGI=",
    "tasty": "sha256-X8Sam3Ymka+hh8TfDfENyVrxr3EvRV0gA5vGOv3zRyI=",
    "tasty-hunit": "sha256-WvAfp8HvmLMk2gYuNveZhqixuD/wz2/VP5XZdrQeA/Y=",
    "tasty-quickcheck": "sha256-49TedFXtNC+IdNhGht74l7ijFs4ZhGHaGBBtih9jJGo=",
}

WAVE12_DRIVER_TOKENS = {
    "file-embed": ("file-embed=5",),
    "optparse-applicative": ("optparse=wave12",),
    "regex-tdfa": ("regex=True",),
    "tasty": ("tasty=built", "tasty=done"),
    "tasty-hunit": ("tasty=done",),
    "tasty-quickcheck": ("tasty=done",),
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
    tmp = Path(tempfile.mkdtemp(prefix="wave12-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave12RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def test_file_embed_present_with_snapshot_hash(self):
        # R9: file-embed-0.0.16.0 was absent from the overlay.
        self.assertIn("file-embed", self.by_name,
                      "file-embed missing from overlay (R9)")
        entry = self.by_name["file-embed"]
        self.assertEqual(entry["version"], "0.0.16.0")
        self.assertEqual(entry["sha256"], WAVE12_HASHES["file-embed"])

    def test_optparse_applicative_present_with_snapshot_hash(self):
        # R9: optparse-applicative-0.19.0.0 was absent from the overlay.
        self.assertIn("optparse-applicative", self.by_name,
                      "optparse-applicative missing from overlay (R9)")
        entry = self.by_name["optparse-applicative"]
        self.assertEqual(entry["version"], "0.19.0.0")
        self.assertEqual(entry["sha256"],
                         WAVE12_HASHES["optparse-applicative"])

    def test_regex_tdfa_present_with_snapshot_hash(self):
        # R9: regex-tdfa-1.3.2.7 was absent from the overlay.
        self.assertIn("regex-tdfa", self.by_name,
                      "regex-tdfa missing from overlay (R9)")
        entry = self.by_name["regex-tdfa"]
        self.assertEqual(entry["version"], "1.3.2.7")
        self.assertEqual(entry["sha256"], WAVE12_HASHES["regex-tdfa"])

    def test_tasty_present_with_snapshot_hash(self):
        # R9: tasty-1.5.5 was absent from the overlay.
        self.assertIn("tasty", self.by_name,
                      "tasty missing from overlay (R9)")
        entry = self.by_name["tasty"]
        self.assertEqual(entry["version"], "1.5.5")
        self.assertEqual(entry["sha256"], WAVE12_HASHES["tasty"])

    def test_tasty_hunit_present_with_snapshot_hash(self):
        # R9: tasty-hunit-0.10.2 was absent from the overlay.
        self.assertIn("tasty-hunit", self.by_name,
                      "tasty-hunit missing from overlay (R9)")
        entry = self.by_name["tasty-hunit"]
        self.assertEqual(entry["version"], "0.10.2")
        self.assertEqual(entry["sha256"], WAVE12_HASHES["tasty-hunit"])

    def test_tasty_quickcheck_present_with_snapshot_hash(self):
        # R9: tasty-quickcheck-0.11.1 was absent from the overlay.
        self.assertIn("tasty-quickcheck", self.by_name,
                      "tasty-quickcheck missing from overlay (R9)")
        entry = self.by_name["tasty-quickcheck"]
        self.assertEqual(entry["version"], "0.11.1")
        self.assertEqual(entry["sha256"],
                         WAVE12_HASHES["tasty-quickcheck"])

    def test_wave12_categories_and_classifications(self):
        for name, _version, _nix_rel, want_class, want_cat in WAVE12_PINNED:
            with self.subTest(package=name):
                entry = self.by_name[name]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave12_native_deps_empty(self):
        # All six Wave 12 libraries declare no system (C) libraries.
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE12_PINNED:
            with self.subTest(package=name):
                self.assertEqual(self.by_name[name]["native_deps"], [],
                                 f"{name} must declare no native deps")

    def test_wave12_scanner_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE12_PINNED:
            with self.subTest(package=name):
                self.assertIn("scanner(", self.by_name[name]["notes"],
                              f"{name} lacks scanner evidence in notes")

    def test_wave12_driver_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE12_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave12 driver printed",
                              self.by_name[name]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave12_driver_tokens_in_notes(self):
        for name, tokens in WAVE12_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    self.assertIn(token, self.by_name[name]["notes"],
                                  f"{name} notes lack exact driver token {token!r}")

    def test_file_embed_th_split_noted(self):
        # Library TH lives in Data/FileEmbed.hs; test/main.hs TH is
        # test-only.
        notes = self.by_name["file-embed"]["notes"]
        self.assertIn("Data/FileEmbed.hs", notes)
        self.assertIn("template_haskell", notes)
        self.assertIn("test-only", notes)

    def test_optparse_bash_false_positive_noted(self):
        # The src/ template_haskell hits are bash $(...) inside string
        # literals, not TH splices: zero TH pragmas/deps in the library.
        notes = self.by_name["optparse-applicative"]["notes"]
        self.assertIn("BashCompletion.hs", notes)
        self.assertIn("string literals", notes)
        self.assertIn("template_haskell", notes)
        self.assertIn("tests/test.hs", notes)
        self.assertIn("library-attributed", notes)

    def test_regex_tdfa_ffi_surfaces_noted(self):
        # UnliftedFFITypes/ForeignFunctionInterface come from the library
        # default-extensions (INV-FFI-003), plus ReadRegex.hs TH.
        notes = self.by_name["regex-tdfa"]["notes"]
        self.assertIn("UnliftedFFITypes", notes)
        self.assertIn("ForeignFunctionInterface", notes)
        self.assertIn("ReadRegex.hs", notes)
        self.assertIn("library-attributed", notes)

    def test_tasty_wcwidth_and_flags_noted(self):
        # capi wcwidth under USE_WCWIDTH plus the terminal-size guard and
        # the ansi-terminal MIN_VERSION check must be recorded.
        notes = self.by_name["tasty"]["notes"]
        self.assertIn("wcwidth", notes)
        self.assertIn("USE_WCWIDTH", notes)
        self.assertIn("MIN_VERSION_ansi_terminal", notes)
        self.assertIn("MIN_VERSION_terminal_size", notes)
        self.assertIn("library-attributed", notes)
        self.assertIn("default-extensions", notes)
        self.assertIn("flag(unix)", notes)

    def test_tasty_hunit_zero_surface_noted(self):
        # tasty-hunit ships zero CPP/FFI/TH surfaces in all 5 files.
        notes = self.by_name["tasty-hunit"]["notes"]
        self.assertIn("zero CPP/FFI/TH", notes)
        self.assertIn("5 files", notes)

    def test_tasty_quickcheck_cabal_cpp_noted(self):
        # The single Test.Tasty.QuickCheck module is surface-clean; its
        # CPP surface comes from the cabal library default-extensions.
        notes = self.by_name["tasty-quickcheck"]["notes"]
        self.assertIn("Test.Tasty.QuickCheck", notes)
        self.assertIn("default-extensions", notes)
        self.assertIn("library-attributed", notes)


class Wave12PositiveTest(unittest.TestCase):
    """Valid Wave 12 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def assert_wave12_shape(self, name: str, files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        self.assertEqual(report["classification"], self.by_name[name]["classification"],
                         f"{name} shape diverged from overlay verdict")

    def test_file_embed_cpp_and_th_shape(self):
        self.assert_wave12_shape("file-embed", {
            "Data/FileEmbed.hs": (
                "module Data.FileEmbed where\n"
                "{-# LANGUAGE CPP #-}\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
            "test/main.hs": (
                "module Main where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        })

    def test_optparse_cpp_shape(self):
        # MIN_VERSION-style CPP guards keep the tree shim-required [cpp].
        report = scanner.scan_directory(write_tree({
            "src/Options/Applicative/BashCompletion.hs": (
                "module Options.Applicative.BashCompletion where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_base(4,0,0)\n"
                "f x = x\n"
                "#endif\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("cpp", report["surfaces"])

    def test_regex_tdfa_ffi_shape(self):
        # default-extensions ForeignFunctionInterface + UnliftedFFITypes
        # is a private-RTS surface (INV-FFI-003).
        report = scanner.scan_directory(write_tree({
            "regex-tdfa.cabal": (
                "cabal-version: 2.4\n"
                "name: regex-tdfa\n"
                "version: 1.3.2.7\n"
                "library\n"
                "  default-extensions: ForeignFunctionInterface UnliftedFFITypes\n"
                "  other-extensions: CPP\n"),
            "lib/Text/Regex/TDFA/ReadRegex.hs": (
                "module Text.Regex.TDFA.ReadRegex where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_tasty_cabal_cpp_and_capi_shape(self):
        # Cabal-level default-extensions CPP plus a capi wcwidth import
        # keeps the tree shim-required [cpp, ordinary_ffi].
        report = scanner.scan_directory(write_tree({
            "tasty.cabal": (
                "cabal-version: 2.4\n"
                "name: tasty\n"
                "version: 1.5.5\n"
                "library\n"
                "  default-extensions: CPP\n"),
            "Test/Tasty/Ingredients/ConsoleReporter.hs": (
                "module Test.Tasty.Ingredients.ConsoleReporter where\n"
                "foreign import capi safe \"wchar.h wcwidth\" wcwidth :: Int -> Int\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("cpp", report["surfaces"])
        self.assertIn("ordinary_ffi", report["surfaces"])

    def test_tasty_hunit_pure_shape(self):
        self.assert_wave12_shape("tasty-hunit", {
            "Test/Tasty/HUnit.hs": (
                "module Test.Tasty.HUnit where\n"
                "f x = x + 1\n"),
            "tasty-hunit.cabal": (
                "cabal-version: 2.4\nname: tasty-hunit\nversion: 0.10.2\n"),
        })

    def test_tasty_quickcheck_cabal_cpp_shape(self):
        self.assert_wave12_shape("tasty-quickcheck", {
            "tasty-quickcheck.cabal": (
                "cabal-version: 2.4\n"
                "name: tasty-quickcheck\n"
                "version: 0.11.1\n"
                "library\n"
                "  default-extensions: CPP\n"),
            "Test/Tasty/QuickCheck.hs": (
                "module Test.Tasty.QuickCheck where\n"
                "f x = x\n"),
        })

    def test_wave12_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat in WAVE12_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_name[name]["sha256"], pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave12NegativeTest(unittest.TestCase):
    """Adversarial Wave 12 inputs fail closed, never silently pure."""

    def test_prim_smuggled_into_file_embed_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Data/FileEmbed.hs": (
                "module Data.FileEmbed where\n"
                "{-# LANGUAGE CPP #-}\n"
                "$(return [])\n"),
            "Data/FileEmbed/Bad.hs": (
                "module Data.FileEmbed.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_tasty_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Test/Tasty.hs": (
                "module Test.Tasty where\nf x = x\n"),
            "cbits/tasty_badge.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_optparse_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Options/Applicative.hs": (
                "module Options.Applicative where\nf x = x\n"),
            "cbits/opt_fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_th_smuggled_into_hunit_shape_refused(self):
        # A TH splice in an otherwise pure tree must keep it out of
        # unchanged-pure and surface template_haskell.
        report = scanner.scan_directory(write_tree({
            "Test/Tasty/HUnit.hs": (
                "module Test.Tasty.HUnit where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertNotEqual(report["classification"], "unchanged-pure")
        self.assertIn("template_haskell", report["surfaces"])

    def test_cmm_smuggled_into_quickcheck_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Test/Tasty/QuickCheck.hs": (
                "module Test.Tasty.QuickCheck where\n"
                "{-# LANGUAGE CPP #-}\n"),
            "cbits/tqc.cmm": 'section "tqc" { }\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("handwritten_cmm", report["surfaces"])

    def test_blocked_packages_pinned_but_refused_overlay_entry(self):
        # Wave 13 admitted test-framework-0.8.2.3 with full compile +
        # driver evidence, superseding the wave 12 refusal for that package.
        # The refusal target moves to the genuinely blocked packages:
        # doctest-parallel-0.4.1 and ghc-exactprint-1.12.1.0 stay out
        # (ghc-exactprint is locked to the GHC 9.12 AST API and fails
        # against the pinned 9.14.1 ghc API; doctest-parallel imports
        # its parsers and is transitively blocked).
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        self.assertIn("test-framework", by_name,
                      "test-framework admitted by wave 13")
        for name in ("doctest-parallel", "ghc-exactprint"):
            with self.subTest(package=name):
                self.assertNotIn(name, by_name,
                                 f"{name} must stay out without a compiling wave admission")
        pins = load_nix_pins("nix/stackage-914-snapshot.nix")
        self.assertIn(("doctest-parallel", "0.4.1"), pins,
                      "doctest-parallel-0.4.1 expected SRI-pinned in snapshot")
        self.assertIn(("ghc-exactprint", "1.12.1.0"), pins,
                      "ghc-exactprint-1.12.1.0 expected SRI-pinned in snapshot")

    def test_wave12_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 12.
        by_name = {(p["name"], p["version"]) for p in load_overlay()["packages"]}
        for name, version in (("file-embed", "0.0.15.0"),
                              ("optparse-applicative", "0.18.1.0"),
                              ("regex-tdfa", "1.3.2.6"),
                              ("tasty", "1.5.4"),
                              ("tasty-hunit", "0.10.1"),
                              ("tasty-quickcheck", "0.11.0")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_name)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
