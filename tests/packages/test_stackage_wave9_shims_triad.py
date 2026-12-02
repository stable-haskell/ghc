# SPDX-License-Identifier: Apache-2.0
"""Wave 9 overlay/shim triad (INV-QUAL-007) for Stackage 9.14 conformance.

Covers the overlay defect repaired in this slice:

- Regression R6: Stackage Wave 9 packages `xml-1.3.14`,
  `nanospec-0.2.2`, `Glob-0.10.2`, `temporary-1.3`,
  `hspec-expectations-0.8.4`, and `hostname-1.0`
  (all pinned in `nix/stackage-914-snapshot.nix`) were missing from
  `packages/status.json`. One is `pure` `unchanged-pure` (`xml`, with
  zero CPP/FFI/TH surfaces) and five are `shim-required` (`nanospec`
  library CPP around a `#ifdef TEST` export guard; `Glob` library CPP
  plus Windows-only `mingw32_HOST_OS` FFI; `temporary` library CPP
  behind `mingw32_HOST_OS`/`MIN_VERSION_base` guards; `hspec-expectations`
  library CPP in two modules; `hostname` cabal-level CPP/FFI extensions
  with a `#ifdef WINDOWS` split between a Win32 stdcall branch and a
  plain `gethostname` ccall unix branch). All six sdists were fetched
  from Hackage (absent from `/nix/store`), SRI-verified with
  `nix hash file --sri` against the snapshot pin, library modules
  compiled cleanly with store GHC 9.14.1, and a combined driver printed
  deterministic output (`xml=a`, `/wave9/one/ OK` +
  `1 example(s), 0 failure(s)` + `nanospec=pass`, `glob=True`,
  `temporary=ok`, `expectations=ok`, `hostname=ok`).

Structure (INV-QUAL-007 `+` / `-` / regression triad):

- `Wave9RegressionTest`: exact failing-first reproducers (fail before the
  fix, pass after).
- `Wave9PositiveTest`: valid general/boundary inputs — synthetic trees
  shaped like each Wave 9 package's real scan evidence classify exactly
  to the overlay's classification, and every Wave 9 SRI pin matches its
  nix oracle verbatim.
- `Wave9NegativeTest`: adversarial inputs fail closed — smuggled
  private-RTS surfaces never classify pure/shim, and unpinned packages
  (`vector`, `lens`) plus near-miss versions are refused overlay entry.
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
WAVE9_PINNED = (
    ("xml", "1.3.14", "nix/stackage-914-snapshot.nix",
     "unchanged-pure", "pure"),
    ("nanospec", "0.2.2", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("Glob", "0.10.2", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("temporary", "1.3", "nix/stackage-914-snapshot.nix",
     "shim-required", "network-process-time"),
    ("hspec-expectations", "0.8.4", "nix/stackage-914-snapshot.nix",
     "shim-required", "pure"),
    ("hostname", "1.0", "nix/stackage-914-snapshot.nix",
     "shim-required", "network-process-time"),
)

WAVE9_HASHES = {
    "xml": "sha256-MtGhqfIaWRdthGl/lq46E6AZhCDj5PHEirurfSQlAT0=",
    "nanospec": "sha256-zxTMwrKWyRAADNw+tRs3OJs+uUE5OEuVVdt5uBKFleU=",
    "Glob": "sha256-avZyrIQn01y9QtZBQtwoj+qyZvC+ktrjxpbohg2Bc8A=",
    "temporary": "sha256-jEQpk2lLX/yoI86GSvlb0oQftSZO5RHGHPSMxx2HmJA=",
    "hspec-expectations": "sha256-e43efiMOz9qQyV/YBHiyRKReaGAvs91KdvRxBhm+If8=",
    "hostname": "sha256-m0PasbbaUh81aFsgVV2gBzjI4TbrlyRYx4YkJAapz1w=",
}

WAVE9_DRIVER_TOKENS = {
    "xml": ("xml=a",),
    "nanospec": ("/wave9/one/ OK", "1 example(s), 0 failure(s)",
                 "nanospec=pass"),
    "Glob": ("glob=True",),
    "temporary": ("temporary=ok",),
    "hspec-expectations": ("expectations=ok",),
    "hostname": ("hostname=ok",),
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
    tmp = Path(tempfile.mkdtemp(prefix="wave9-triad-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class Wave9RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the repaired overlay defect."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def test_xml_present_with_snapshot_hash(self):
        # R6: xml-1.3.14 was absent from the overlay.
        self.assertIn("xml", self.by_name,
                      "xml missing from overlay (R6)")
        entry = self.by_name["xml"]
        self.assertEqual(entry["version"], "1.3.14")
        self.assertEqual(entry["sha256"], WAVE9_HASHES["xml"])

    def test_nanospec_present_with_snapshot_hash(self):
        # R6: nanospec-0.2.2 was absent from the overlay.
        self.assertIn("nanospec", self.by_name,
                      "nanospec missing from overlay (R6)")
        entry = self.by_name["nanospec"]
        self.assertEqual(entry["version"], "0.2.2")
        self.assertEqual(entry["sha256"], WAVE9_HASHES["nanospec"])

    def test_glob_present_with_snapshot_hash(self):
        # R6: Glob-0.10.2 was absent from the overlay.
        self.assertIn("Glob", self.by_name,
                      "Glob missing from overlay (R6)")
        entry = self.by_name["Glob"]
        self.assertEqual(entry["version"], "0.10.2")
        self.assertEqual(entry["sha256"], WAVE9_HASHES["Glob"])

    def test_temporary_present_with_snapshot_hash(self):
        # R6: temporary-1.3 was absent from the overlay.
        self.assertIn("temporary", self.by_name,
                      "temporary missing from overlay (R6)")
        entry = self.by_name["temporary"]
        self.assertEqual(entry["version"], "1.3")
        self.assertEqual(entry["sha256"], WAVE9_HASHES["temporary"])

    def test_hspec_expectations_present_with_snapshot_hash(self):
        # R6: hspec-expectations-0.8.4 was absent from the overlay.
        self.assertIn("hspec-expectations", self.by_name,
                      "hspec-expectations missing from overlay (R6)")
        entry = self.by_name["hspec-expectations"]
        self.assertEqual(entry["version"], "0.8.4")
        self.assertEqual(entry["sha256"], WAVE9_HASHES["hspec-expectations"])

    def test_hostname_present_with_snapshot_hash(self):
        # R6: hostname-1.0 was absent from the overlay.
        self.assertIn("hostname", self.by_name,
                      "hostname missing from overlay (R6)")
        entry = self.by_name["hostname"]
        self.assertEqual(entry["version"], "1.0")
        self.assertEqual(entry["sha256"], WAVE9_HASHES["hostname"])

    def test_wave9_categories_and_classifications(self):
        for name, _version, _nix_rel, want_class, want_cat in WAVE9_PINNED:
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

    def test_wave9_scanner_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE9_PINNED:
            with self.subTest(package=name):
                self.assertIn("scanner(", self.by_name[name]["notes"],
                              f"{name} lacks scanner evidence in notes")

    def test_wave9_driver_evidence_notes(self):
        for name, _version, _nix_rel, _want_class, _want_cat in WAVE9_PINNED:
            with self.subTest(package=name):
                self.assertIn("wave9 driver printed", self.by_name[name]["notes"],
                              f"{name} lacks driver evidence in notes")

    def test_wave9_driver_tokens_in_notes(self):
        for name, tokens in WAVE9_DRIVER_TOKENS.items():
            for token in tokens:
                with self.subTest(package=f"{name}:{token}"):
                    self.assertIn(token, self.by_name[name]["notes"],
                                  f"{name} notes lack exact driver token {token!r}")

    def test_xml_zero_surface_documented(self):
        # xml is the only Wave 9 package with no CPP/FFI/TH surface at
        # all; the overlay must record that explicitly.
        notes = self.by_name["xml"]["notes"]
        self.assertIn("zero CPP/FFI/TH surfaces", notes)

    def test_nanospec_test_guard_split(self):
        # Library CPP is the #ifdef TEST export guard in
        # src/Test/Hspec.hs; the remaining CPP is test-only
        # Test/HspecSpec.hs — the whole-tree/library split must be
        # documented.
        notes = self.by_name["nanospec"]["notes"]
        self.assertIn("src/Test/Hspec.hs", notes)
        self.assertIn("#ifdef TEST", notes)
        self.assertIn("test-only", notes)

    def test_glob_windows_ffi_confined(self):
        # The library FFI surface is Windows-only (mingw32_HOST_OS
        # stanza, GetFileAttributesW); the os(windows) confinement must
        # be recorded, never left as an unexplained whole-tree finding.
        notes = self.by_name["Glob"]["notes"]
        self.assertIn("mingw32_HOST_OS", notes)
        self.assertIn("os(windows)", notes)
        self.assertIn("library-attributed", notes)
        self.assertIn("test-only", notes)

    def test_temporary_mingw_guards_noted(self):
        # Library CPP is the mingw32_HOST_OS/MIN_VERSION_base guards in
        # System/IO/Temp.hs; the remaining CPP is test-only.
        notes = self.by_name["temporary"]["notes"]
        self.assertIn("mingw32_HOST_OS", notes)
        self.assertIn("System/IO/Temp.hs", notes)
        self.assertIn("test-only", notes)

    def test_expectations_three_modules_documented(self):
        notes = self.by_name["hspec-expectations"]["notes"]
        self.assertIn("3 library modules", notes)
        self.assertIn("Expectations/Contrib.hs", notes)

    def test_hostname_windows_split_noted(self):
        # The cabal Extensions and the #ifdef WINDOWS split (Win32
        # stdcall vs unix gethostname ccall) must be recorded.
        notes = self.by_name["hostname"]["notes"]
        self.assertIn("os(windows)", notes)
        self.assertIn("library-attributed", notes)
        self.assertIn("#ifdef WINDOWS", notes)
        self.assertIn("gethostname", notes)


class Wave9PositiveTest(unittest.TestCase):
    """Valid Wave 9 shapes classify exactly to their overlay verdicts."""

    @classmethod
    def setUpClass(cls):
        cls.by_name = {p["name"]: p for p in load_overlay()["packages"]}

    def assert_wave9_shape(self, name: str, files: dict[str, str]) -> None:
        report = scanner.scan_directory(write_tree(files))
        self.assertEqual(report["classification"], self.by_name[name]["classification"],
                         f"{name} shape diverged from overlay verdict")

    def test_xml_pure_shape(self):
        self.assert_wave9_shape("xml", {
            "Text/XML/Light/Types.hs": "module Text.XML.Light.Types where\ndata Element = Element\n",
            "Text/XML/Light.hs": "module Text.XML.Light where\nimport Text.XML.Light.Types\nf x = x\n",
        })

    def test_nanospec_library_cpp_shape(self):
        self.assert_wave9_shape("nanospec", {
            "src/Test/Hspec.hs": "module Test.Hspec where\n{-# LANGUAGE CPP #-}\n#ifdef TEST\nf x = x\n#endif\n",
        })

    def test_glob_windows_ffi_shape(self):
        # Library CPP plus a mingw32-guarded Windows FFI import keeps
        # the tree shim-required [cpp, ordinary_ffi] — the shape the
        # overlay attributes to os(windows).
        report = scanner.scan_directory(write_tree({
            "System/FilePath/Glob/Utils.hs": (
                "module System.FilePath.Glob.Utils where\\n"
                "{-# LANGUAGE CPP #-}\\n"
                "#if mingw32_HOST_OS\\n"
                'foreign import stdcall unsafe "windows.h GetFileAttributesW" '
                "c_f :: Int -> IO Int\\n"
                "#endif\\n"),
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("ordinary_ffi", report["surfaces"])
        self.assertIn("cpp", report["surfaces"])

    def test_temporary_cpp_shape(self):
        self.assert_wave9_shape("temporary", {
            "System/IO/Temp.hs": "module System.IO.Temp where\n{-# LANGUAGE CPP, ScopedTypeVariables #-}\n#ifdef mingw32_HOST_OS\nf x = x\n#else\ng x = x\n#endif\n",
        })

    def test_expectations_cpp_shape(self):
        self.assert_wave9_shape("hspec-expectations", {
            "src/Test/Hspec/Expectations.hs": "module Test.Hspec.Expectations where\n{-# LANGUAGE CPP #-}\nf x = x\n",
            "src/Test/Hspec/Expectations/Contrib.hs": "module Test.Hspec.Expectations.Contrib where\n{-# LANGUAGE CPP #-}\ng x = x\n",
        })

    def test_hostname_cabal_ffi_shape(self):
        # Cabal-level CPP/FFI extensions plus a foreign import keep the
        # tree shim-required [cpp, ordinary_ffi] — the shape the
        # overlay attributes to the WINDOWS/unix split.
        report = scanner.scan_directory(write_tree({
            "hostname.cabal": "cabal-version: 1.12\nname: hostname\nversion: 1.0\nlibrary\n  exposed-modules: Network.HostName\n  extensions: CPP, ForeignFunctionInterface\n",
            "Network/HostName.hs": 'module Network.HostName where\nforeign import ccall unsafe "gethostname" c_gh :: Int -> IO Int\n',
        }))
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("ordinary_ffi", report["surfaces"])
        self.assertIn("cpp", report["surfaces"])

    def test_wave9_sri_pins_match_nix_oracles(self):
        for name, version, nix_rel, _want_class, _want_cat in WAVE9_PINNED:
            with self.subTest(package=name):
                pins = load_nix_pins(nix_rel)
                self.assertIn((name, version), pins,
                              f"{name}-{version} missing from {nix_rel}")
                self.assertEqual(self.by_name[name]["sha256"], pins[(name, version)],
                                 f"hash drift for {name}-{version}")


class Wave9NegativeTest(unittest.TestCase):
    """Adversarial Wave 9 inputs fail closed, never silently pure."""

    def test_prim_smuggled_into_xml_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Text/XML/Light/Types.hs": "module Text.XML.Light.Types where\ndata Element = Element\n",
            "Text/XML/Light/Bad.hs": 'module Text.XML.Light.Bad where\nforeign import prim "p" p :: Int# -> Int#\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("foreign_import_prim", report["surfaces"])

    def test_rts_header_smuggled_into_hostname_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "Network/HostName.hs": "module Network.HostName where\ngetHostName = return \"h\"\n",
            "cbits/hostname_badge.c": '#include "Rts.h"\nStgClosure *p;\n',
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_asm_smuggled_into_temporary_shape_refused(self):
        report = scanner.scan_directory(write_tree({
            "System/IO/Temp.hs": "module System.IO.Temp where\n{-# LANGUAGE CPP #-}\n",
            "cbits/fast.s": ".text\n",
        }))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("inline_or_external_asm", report["surfaces"])

    def test_th_smuggled_into_nanospec_shape_refused(self):
        # A TH splice in an otherwise CPP-only package must not stay
        # shim-pure: template_haskell must appear and the verdict must
        # not collapse to unchanged-pure.
        report = scanner.scan_directory(write_tree({
            "src/Test/Hspec.hs": "module Test.Hspec where\n{-# LANGUAGE TemplateHaskell #-}\n$(return [])\n",
        }))
        self.assertNotEqual(report["classification"], "unchanged-pure")
        self.assertIn("template_haskell", report["surfaces"])

    def test_vector_unpinned_refused_overlay_entry(self):
        # vector has no SRI sdist pin in either nix oracle, so the
        # overlay must refuse it until a nix-lane SRI prefetch pin exists.
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        self.assertNotIn("vector", by_name,
                         "vector must stay out without an SRI pin")
        for nix_rel in ("nix/stackage-914-snapshot.nix",
                        "nix/cabal-bootstrap-hackage.nix"):
            pins = load_nix_pins(nix_rel)
            self.assertFalse(any(n == "vector" for (n, _v) in pins),
                             f"vector unexpectedly SRI-pinned in {nix_rel}")

    def test_lens_unpinned_refused_overlay_entry(self):
        # lens has no SRI sdist pin in either nix oracle either.
        by_name = {p["name"]: p for p in load_overlay()["packages"]}
        self.assertNotIn("lens", by_name,
                         "lens must stay out without an SRI pin")
        for nix_rel in ("nix/stackage-914-snapshot.nix",
                        "nix/cabal-bootstrap-hackage.nix"):
            pins = load_nix_pins(nix_rel)
            self.assertFalse(any(n == "lens" for (n, _v) in pins),
                             f"lens unexpectedly SRI-pinned in {nix_rel}")

    def test_wave9_wrong_versions_refused_overlay_entry(self):
        # Near-miss versions without snapshot pins must not alias Wave 9.
        by_name = {(p["name"], p["version"]) for p in load_overlay()["packages"]}
        for name, version in (("xml", "1.3.13"),
                              ("nanospec", "0.2.1"),
                              ("Glob", "0.10.1"),
                              ("temporary", "1.2"),
                              ("hspec-expectations", "0.8.3"),
                              ("hostname", "0.9")):
            with self.subTest(package=f"{name}-{version}"):
                self.assertNotIn((name, version), by_name)
                pins = load_nix_pins("nix/stackage-914-snapshot.nix")
                self.assertNotIn((name, version), pins,
                                 f"{name}-{version} unexpectedly pinned")


if __name__ == "__main__":
    unittest.main()
