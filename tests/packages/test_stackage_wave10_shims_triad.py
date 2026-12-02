# SPDX-License-Identifier: Apache-2.0
"""Wave 10 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R7: Stackage Wave 10 packages `terminal-size-0.3.4`,
  `code-page-0.2.1`, `th-abstraction-0.7.2.0`,
  `ansi-wl-pprint-1.1.1`, `prettyprinter-ansi-terminal-1.1.4`, and
  `prettyprinter-compat-ansi-wl-pprint-1.1.1`
  (all pinned in `nix/stackage-914-snapshot.nix`) were missing from
  `packages/status.json`. One is `pure` `unchanged-pure`
  (`ansi-wl-pprint`, a single `PackageImports` re-export module with
  zero CPP/FFI/TH surfaces) and five are `shim-required`
  (`terminal-size` library CPP around `__GLASGOW_HASKELL__`/`mingw32_HOST_OS`
  guards plus `CApiFFI` ioctl in `Posix.hsc`, with `Windows.hs`
  `os(Windows)`-confined; `code-page` library CPP behind `#ifdef WINDOWS`
  plus cabal-level `include-dirs`/`includes` ordinary-ffi, with
  `System.Win32.CodePage.hsc` fully `#ifdef WINDOWS`-guarded and empty
  off-Windows; `th-abstraction` library CPP in `Internal.hs` plus
  `template_haskell` in all three library modules with test-only TH in
  `test/`; `prettyprinter-ansi-terminal` library CPP via
  `version-compatibility-macros.h` plus cabal-level `include-dirs: misc`;
  `prettyprinter-compat-ansi-wl-pprint` library plus cabal-level CPP).
  All six sdists were fetched from Hackage (absent from `/nix/store`),
  SRI-verified with `nix hash file --sri` against the snapshot pin,
  library modules compiled cleanly with store GHC 9.14.1 `--make -j2`
  (plus `hsc2hs` for `Posix.hsc` and a scratch package db registering
  the SRI-matched `colour`/`ansi-terminal-types`/`ansi-terminal`/
  `prettyprinter` dep closure so the `PackageImports` re-export and
  Safe-Haskell trusted imports resolve), and a combined driver printed
  deterministic output (`terminal-size=Window {height = 24, width = 80}` +
  `code-page=65001` + `th-abstraction=a` + `ansi-wl-pprint=wave10` +
  `prettyprinter-compat=compatok` +
  `prettyprinter-ansi-terminal` with the `\\ESC[0;91mwave10\\ESC[0m` render).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave10RegressionTest`: exact failing-first reproducers (fail before the
  fix, pass after).
- `Wave10PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 10 package's real scan evidence classify exactly
  to the overlay's classification, and every Wave 10 SRI pin matches its
  nix oracle verbatim.
- `Wave10NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and unpinned packages
  (`vty`, `brick`) plus near-miss versions are refused overlay entry.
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
WAVE10_PINNED = (
    ("terminal-size", "0.3.4", "nix/stackage-914-snapshot.nix",
     "shim-required", "network-process-time"),
    ("code-page", "0.2.1", "nix/stackage-914-snapshot.nix",
     "shim-required", "network-process-time"),
    ("th-abstraction", "0.7.2.0", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("ansi-wl-pprint", "1.1.1", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure"),
    ("prettyprinter-ansi-terminal", "1.1.4", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("prettyprinter-compat-ansi-wl-pprint", "1.1.1",
     "nix/stackage-914-snapshot.nix", "shim-required", "pure"),
)

WAVE10_HASHES = {
    "terminal-size": "sha256-sPBw1pJs2qzzpBLFUY5cI6/KHg7QCAilMoyW5Gi2f0k=",
    "code-page": "sha256-svkOGcYe2Kb/cpX38SPUqZE8eQ1M8sYCm8KZKT/bKqo=",
    "th-abstraction": "sha256-lGZUvNjqLf99AFgGGGGoyJi+mt3yDJLTz6U7Z55zdiI=",
    "ansi-wl-pprint": "sha256-fJrPzCpK7/+/ORX7piHnt+ivTqYoqXwbWyo7wN9kMQU=",
    "prettyprinter-ansi-terminal": "sha256-kSzTQNXCWDER4urrmqA7h1UcouPdeLv9NGdWufHmyf4=",
    "prettyprinter-compat-ansi-wl-pprint": "sha256-tYr2sLur2UmtsqdX6g1qHnCGdEL3AFqXnBVv888G5Do=",
}

WAVE10_DRIVER_TOKENS = {
    "terminal-size": ("terminal-size=Window {height = 24, width = 80}",),
    "code-page": ("code-page=65001",),
    "th-abstraction": ("th-abstraction=a",),
    "ansi-wl-pprint": ("ansi-wl-pprint=wave10",),
    "prettyprinter-compat-ansi-wl-pprint": ("prettyprinter-compat=compatok",),
    "prettyprinter-ansi-terminal": (
        'prettyprinter-ansi-terminal="\\ESC[0;91mwave10\\ESC[0m"',),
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
    tmp = Path(tempfile.mkdtemp(prefix="wave10-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave10RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def test_terminal_size_present_with_snapshot_hash(self):
        # R7: terminal-size-0.3.4 was absent from the overlay.
        self.assertIn("terminal-size", self.by_name,
                      "terminal-size missing from overlay (R7)")
        entry = self.by_name["terminal-size"]
        self.assertEqual(entry["version"], "0.3.4")
        self.assertEqual(entry["sha256"], WAVE10_HASHES["terminal-size"])

    def test_code_page_present_with_snapshot_hash(self):
        # R7: code-page-0.2.1 was absent from the overlay.
        self.assertIn("code-page", self.by_name,
                      "code-page missing from overlay (R7)")
        entry = self.by_name["code-page"]
        self.assertEqual(entry["version"], "0.2.1")
        self.assertEqual(entry["sha256"], WAVE10_HASHES["code-page"])

    def test_th_abstraction_present_with_snapshot_hash(self):
        # R7: th-abstraction-0.7.2.0 was absent from the overlay.
        self.assertIn("th-abstraction", self.by_name,
                      "th-abstraction missing from overlay (R7)")
        entry = self.by_name["th-abstraction"]
        self.assertEqual(entry["version"], "0.7.2.0")
        self.assertEqual(entry["sha256"], WAVE10_HASHES["th-abstraction"])

    def test_ansi_wl_pprint_present_with_snapshot_hash(self):
        # R7: ansi-wl-pprint-1.1.1 was absent from the overlay.
        self.assertIn("ansi-wl-pprint", self.by_name,
                      "ansi-wl-pprint missing from overlay (R7)")
        entry = self.by_name["ansi-wl-pprint"]
        self.assertEqual(entry["version"], "1.1.1")
        self.assertEqual(entry["sha256"], WAVE10_HASHES["ansi-wl-pprint"])

    def test_prettyprinter_ansi_terminal_present_with_snapshot_hash(self):
        # R7: prettyprinter-ansi-terminal-1.1.4 was absent from the overlay.
        self.assertIn("prettyprinter-ansi-terminal", self.by_name,
                      "prettyprinter-ansi-terminal missing from overlay (R7)")
        entry = self.by_name["prettyprinter-ansi-terminal"]
        self.assertEqual(entry["version"], "1.1.4")
        self.assertEqual(entry["sha256"],
                         WAVE10_HASHES["prettyprinter-ansi-terminal"])

    def test_prettyprinter_compat_present_with_snapshot_hash(self):
        # R7: prettyprinter-compat-ansi-wl-pprint-1.1.1 was absent.
        self.assertIn("prettyprinter-compat-ansi-wl-pprint", self.by_name,
                      "prettyprinter-compat-ansi-wl-pprint missing (R7)")
        entry = self.by_name["prettyprinter-compat-ansi-wl-pprint"]
        self.assertEqual(entry["version"], "1.1.1")
        self.assertEqual(
            entry["sha256"],
            WAVE10_HASHES["prettyprinter-compat-ansi-wl-pprint"])

    def test_wave10_categories_and_classifications(self):
        for name, _version, _nix_rel, want_class, want_cat in WAVE10_PINNED:
            with self.subTest(package=name):
                entry = self.by_name[name]
                self.assertEqual(entry["category"], want_cat,
                                 f"{name} miscategorized")
                self.assertEqual(entry["classification"], want_class,
                                 f"{name} misclassified")
                self.assertEqual(entry["native_deps"], [],
                                 f"{name} must declare no native deps")
                self.assertEqual(entry["verification_status"],
                                 "scanner-verified-source",
                                 f"{name} must be scanner-verified")

    def test_wave10_scanner_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE10_PINNED:
            with self.subTest(package=name):
                self.assertIn("scanner(", self.by_name[name]["notes"],
                              f"{name} lacks scanner evidence in notes")

    def test_wave10_driver_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE10_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave10 driver printed",
                              self.by_name[name]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave10_driver_tokens_in_notes(self):
        for name, tokens in WAVE10_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    self.assertIn(token, self.by_name[name]["notes"],
                                  f"{name} notes lack exact driver token {token!r}")

    def test_terminal_size_hsc_and_windows_split_noted(self):
        # The .hsc ioctl module plus the os(Windows)-confined Windows.hs
        # split must be recorded, never left as unexplained findings.
        notes = self.by_name["terminal-size"]["notes"]
        self.assertIn("Posix.hsc", notes)
        self.assertIn("hsc2hs", notes)
        self.assertIn("mingw32_HOST_OS", notes)
        self.assertIn("os(Windows)-confined", notes)
        self.assertIn("library-attributed", notes)

    def test_terminal_size_preexisting_warning_noted(self):
        # The -Wderiving-typeable warning is pre-existing upstream (explicit
        # Typeable in Window deriving, redundant since GHC 8.10), not a
        # regression introduced by this slice.
        notes = self.by_name["terminal-size"]["notes"]
        self.assertIn("-Wderiving-typeable", notes)
        self.assertIn("Common.hs:37", notes)

    def test_code_page_windows_split_noted(self):
        # The cabal include-dirs/includes -DWINDOWS stanza plus the fully
        # #ifdef WINDOWS-guarded Win32 .hsc (empty off-Windows) split must
        # be recorded.
        notes = self.by_name["code-page"]["notes"]
        self.assertIn("#ifdef WINDOWS", notes)
        self.assertIn("empty off-Windows", notes)
        self.assertIn("windows_cconv.h", notes)
        self.assertIn("library-attributed", notes)

    def test_th_abstraction_test_th_split_noted(self):
        # Library CPP lives only in Internal.hs while template_haskell
        # spans all three library modules; test/ TH is test-only.
        notes = self.by_name["th-abstraction"]["notes"]
        self.assertIn("Internal.hs", notes)
        self.assertIn("template_haskell", notes)
        self.assertIn("test-only", notes)

    def test_ansi_wl_pprint_zero_surface_documented(self):
        # ansi-wl-pprint is the only Wave 10 package with no CPP/FFI/TH
        # surfaces at all; the PackageImports re-export shape must be
        # recorded explicitly.
        notes = self.by_name["ansi-wl-pprint"]["notes"]
        self.assertIn("zero CPP/FFI/TH surfaces", notes)
        self.assertIn("PackageImports", notes)

    def test_ansi_wl_pprint_preexisting_deprecation_noted(self):
        # The compat unit self-declares DEPRECATED, so importing it warns
        # even in a warning-clean build; that pre-existing upstream notice
        # must be recorded, not mistaken for new fallout.
        notes = self.by_name["ansi-wl-pprint"]["notes"]
        self.assertIn("DEPRECATED", notes)
        self.assertIn("-Wdeprecations", notes)

    def test_pp_terminal_include_dirs_noted(self):
        # The cabal include-dirs: misc ordinary_ffi surface plus the
        # version-compatibility-macros.h CPP in Internal.hs must be
        # recorded as the library-attributed split.
        notes = self.by_name["prettyprinter-ansi-terminal"]["notes"]
        self.assertIn("include-dirs: misc", notes)
        self.assertIn("version-compatibility-macros.h", notes)
        self.assertIn("library-attributed", notes)

    def test_compat_cpp_and_deprecated_noted(self):
        notes = self.by_name["prettyprinter-compat-ansi-wl-pprint"]["notes"]
        self.assertIn("MIN_VERSION_base", notes)
        self.assertIn("DEPRECATED", notes)
        self.assertIn("library-attributed", notes)


class Wave10PositiveTest(unittest.TestCase):
    """Valid Wave 10 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def assert_wave10_shape(self, name: str, files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        self.assertEqual(report["classification"], self.by_name[name]["classification"],
                         f"{name} shape diverged from overlay verdict")

    def test_terminal_size_cpp_and_hsc_shape(self):
        # Library CPP (__GLASGOW_HASKELL__ version guard) plus a CApiFFI
        # .hsc ioctl module keeps the tree shim-required [cpp,
        # ordinary_ffi] — the shape the overlay attributes to the unix
        # branch (Windows.hs is os(Windows)-confined).
        report = scanner.scan_directory(write_tree({
            "src/System/Console/Terminal/Common.hs": (
                "module System.Console.Terminal.Common where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if __GLASGOW_HASKELL__ >= 702\n"
                "f x = x\n"
                "#endif\n"),
            "src/System/Console/Terminal/Posix.hsc": (
                "module System.Console.Terminal.Posix where\n"
                "{-# LANGUAGE CApiFFI #-}\n"
                "import Foreign.C.Types\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("ordinary_ffi", report["surfaces"])
        self.assertIn("cpp", report["surfaces"])

    def test_code_page_cpp_and_ffi_shape(self):
        # Library CPP (#ifdef WINDOWS alias) plus an ordinary ccall keeps
        # the tree shim-required [cpp, ordinary_ffi] — the shape the
        # overlay attributes to the unix branch (Win32 .hsc is empty
        # off-Windows).
        report = scanner.scan_directory(write_tree({
            "src/System/IO/CodePage/Internal.hs": (
                "module System.IO.CodePage.Internal where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#ifdef WINDOWS\n"
                "f x = x\n"
                "#else\n"
                "g x = x\n"
                "#endif\n"),
            "src/System/IO/CodePage.hs": (
                "module System.IO.CodePage where\n"
                'foreign import ccall unsafe "getcodepage" c_g :: IO Int\n'),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("ordinary_ffi", report["surfaces"])
        self.assertIn("cpp", report["surfaces"])

    def test_th_abstraction_cpp_and_th_shape(self):
        self.assert_wave10_shape("th-abstraction", {
            "src/Language/Haskell/TH/Datatype/Internal.hs": (
                "module Language.Haskell.TH.Datatype.Internal where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if MIN_VERSION_template_haskell(2,12,0)\n"
                "f x = x\n"
                "#endif\n"),
            "src/Language/Haskell/TH/Datatype.hs": (
                "module Language.Haskell.TH.Datatype where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        })

    def test_ansi_wl_pprint_pure_shape(self):
        # A PackageImports re-export shim with no CPP/FFI/TH stays
        # unchanged-pure — the overlay verdict for ansi-wl-pprint.
        self.assert_wave10_shape("ansi-wl-pprint", {
            "Text/PrettyPrint/ANSI/Leijen.hs": (
                "module Text.PrettyPrint.ANSI.Leijen where\n"
                "{-# LANGUAGE PackageImports #-}\n"
                "{-# LANGUAGE Trustworthy #-}\n"
                "import \"some-compat\" Text.PrettyPrint.ANSI.Leijen\n"
                "f x = x\n"),
        })

    def test_pp_terminal_cabal_and_cpp_shape(self):
        # Cabal-level CPP/include-dirs plus a library #include keep the
        # tree shim-required [cpp, ordinary_ffi] — the shape the overlay
        # attributes to misc/version-compatibility-macros.h.
        report = scanner.scan_directory(write_tree({
            "prettyprinter-ansi-terminal.cabal": (
                "cabal-version: 1.12\n"
                "name: prettyprinter-ansi-terminal\n"
                "version: 1.1.4\n"
                "library\n"
                "  hs-source-dirs: src\n"
                "  include-dirs: misc\n"
                "  other-extensions: CPP\n"),
            "src/Prettyprinter/Render/Terminal/Internal.hs": (
                "module Prettyprinter.Render.Terminal.Internal where\n"
                "{-# LANGUAGE CPP #-}\n"
                '#include "version-compatibility-macros.h"\n'),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("ordinary_ffi", report["surfaces"])
        self.assertIn("cpp", report["surfaces"])

    def test_compat_cpp_shape(self):
        self.assert_wave10_shape("prettyprinter-compat-ansi-wl-pprint", {
            "prettyprinter-compat-ansi-wl-pprint.cabal": (
                "cabal-version: 1.12\n"
                "name: prettyprinter-compat-ansi-wl-pprint\n"
                "version: 1.1.1\n"
                "library\n"
                "  hs-source-dirs: src\n"
                "  other-extensions: CPP\n"),
            "src/Text/PrettyPrint/ANSI/Leijen.hs": (
                "module Text.PrettyPrint.ANSI.Leijen where\n"
                "{-# LANGUAGE CPP #-}\n"
                "#if !(MIN_VERSION_base(4,11,0))\n"
                "f x = x\n"
                "#endif\n"),
        })

    def test_wave10_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat in WAVE10_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_name[name]["sha256"], pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave10NegativeTest(unittest.TestCase):
    """Adversarial Wave 10 inputs fail closed, never silently pure."""

    def test_prim_smuggled_into_terminal_size_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/System/Console/Terminal/Common.hs": (
                "module System.Console.Terminal.Common where\ndata Window a = Window a a\n"),
            "src/System/Console/Terminal/Bad.hs": (
                "module System.Console.Terminal.Bad where\n"
                'foreign import prim "p" p :: Int# -> Int#\n'),
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_code_page_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/System/IO/CodePage.hs": (
                "module System.IO.CodePage where\nf x = x\n"),
            "cbits/codepage_badge.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_th_abstraction_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Language/Haskell/TH/Datatype.hs": (
                "module Language.Haskell.TH.Datatype where\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"),
            "cbits/fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_th_smuggled_into_wl_pprint_shape_refused(self):
        # A TH splice in an otherwise pure re-export shim must not stay
        # unchanged-pure: template_haskell must appear and the verdict
        # must not collapse to unchanged-pure.
        report = scanner.scan_directory(write_tree({
            "Text/PrettyPrint/ANSI/Leijen.hs": (
                "module Text.PrettyPrint.ANSI.Leijen where\n"
                "{-# LANGUAGE PackageImports #-}\n"
                "{-# LANGUAGE TemplateHaskell #-}\n"
                "$(return [])\n"),
        }))
        self.assertNotEqual(report["classification"], "unchanged-pure")
        self.assertIn("template_haskell", report["surfaces"])

    def test_cmm_smuggled_into_compat_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "src/Text/PrettyPrint/ANSI/Leijen.hs": (
                "module Text.PrettyPrint.ANSI.Leijen where\n"
                "{-# LANGUAGE CPP #-}\n"),
            "cbits/layout.cmm": 'section "layout" { }\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("handwritten_cmm", report["surfaces"])

    def test_vty_unpinned_refused_overlay_entry(self):
        # vty (terminal UI, wave-adjacent domain) has no SRI sdist pin in
        # either nix oracle, so the overlay must refuse it until a
        # nix-lane SRI prefetch pin exists.
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        self.assertNotIn("vty", by_name,
                         "vty must stay out without an SRI pin")
        for nix_rel in ("nix/stackage-914-snapshot.nix",
                        "nix/cabal-bootstrap-hackage.nix"):
            pins = load_nix_pins(nix_rel)
            self.assertFalse(any(n == "vty" for (n, _v) in pins),
                             f"vty unexpectedly SRI-pinned in {nix_rel}")

    def test_brick_unpinned_refused_overlay_entry(self):
        # brick (terminal UI, wave-adjacent domain) likewise stays out.
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        self.assertNotIn("brick", by_name,
                         "brick must stay out without an SRI pin")
        for nix_rel in ("nix/stackage-914-snapshot.nix",
                        "nix/cabal-bootstrap-hackage.nix"):
            pins = load_nix_pins(nix_rel)
            self.assertFalse(any(n == "brick" for (n, _v) in pins),
                             f"brick unexpectedly SRI-pinned in {nix_rel}")

    def test_wave10_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 10.
        by_name = {(p["name"], p["version"]) for p in load_overlay()["packages"]}
        for name, version in (("terminal-size", "0.3.3"),
                              ("code-page", "0.2.0"),
                              ("th-abstraction", "0.7.1.0"),
                              ("ansi-wl-pprint", "1.1.0"),
                              ("prettyprinter-ansi-terminal", "1.1.3"),
                              ("prettyprinter-compat-ansi-wl-pprint", "1.1.0")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_name)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
