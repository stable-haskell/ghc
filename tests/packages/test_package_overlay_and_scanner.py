# SPDX-License-Identifier: Apache-2.0
"""Phase 24 overlay and surface-scanner qualification (Goals 0016/0026)."""
import json
import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import package_surface_scanner as scanner
from ghc_jvm import _encode_unit

REQUIRED_CATEGORIES = {
    "pure",
    "bytes-text",
    "compression",
    "network-process-time",
    "crypto-ffi",
    "boot-core",
}
ALLOWED_CATEGORIES = REQUIRED_CATEGORIES | {"build-tool"}
ALLOWED_CLASSIFICATIONS = {
    "unchanged-pure",
    "boot-precompiled",
    "ffi-allowlisted",
    "shim-required",
    "unsupported-private-rts",
}
ALLOWED_ORIGINS = {"ghc-9.14-boot", "hackage-pinned"}
ALLOWED_VERIFICATION = {"scanner-verified-source", "cabal-metadata-pinned"}
REQUIRED_FIELDS = {
    "name",
    "version",
    "category",
    "classification",
    "license",
    "origin",
    "sha256",
    "native_deps",
    "verification_status",
    "patches",
    "notes",
    "owner",
}
OWNER = "Moritz Angermann <moritz@zw3rk.com>"
SRI = re.compile(r"^sha256-[A-Za-z0-9+/]{43}=$")

EXPECTED_TOTAL = 150
EXPECTED_CATEGORIES = {
    "pure": 91,
    "bytes-text": 11,
    "compression": 4,
    "network-process-time": 18,
    "crypto-ffi": 6,
    "boot-core": 16,
    "build-tool": 4,
}
EXPECTED_CLASSIFICATIONS = {
    "shim-required": 97,
    "unchanged-pure": 19,
    "ffi-allowlisted": 7,
    "unsupported-private-rts": 14,
    "boot-precompiled": 13,
}
EXPECTED_VERIFICATION = {
    "scanner-verified-source": 140,
    "cabal-metadata-pinned": 10,
}


def write_tree(files: dict[str, str]) -> Path:
    tmp = Path(tempfile.mkdtemp(prefix="pkg-scan-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
    return tmp


class OverlaySchemaTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        doc = json.loads((ROOT / "packages" / "status.json").read_text())
        cls.packages = doc["packages"]

    def test_exact_package_count(self):
        self.assertEqual(len(self.packages), EXPECTED_TOTAL)

    def test_per_category_breakdown(self):
        from collections import Counter
        self.assertEqual(dict(Counter(p["category"] for p in self.packages)),
                         EXPECTED_CATEGORIES)

    def test_per_classification_breakdown(self):
        from collections import Counter
        self.assertEqual(dict(Counter(p["classification"] for p in self.packages)),
                         EXPECTED_CLASSIFICATIONS)

    def test_per_verification_breakdown(self):
        from collections import Counter
        self.assertEqual(
            dict(Counter(p["verification_status"] for p in self.packages)),
            EXPECTED_VERIFICATION)

    def test_at_least_fifty_packages(self):
        self.assertGreaterEqual(len(self.packages), 50)

    def test_required_categories_covered(self):
        have = {p["category"] for p in self.packages}
        self.assertTrue(REQUIRED_CATEGORIES <= have, f"missing: {REQUIRED_CATEGORIES - have}")

    def test_schema_fields_and_enums(self):
        for p in self.packages:
            with self.subTest(package=p.get("name")):
                self.assertEqual(set(p.keys()), REQUIRED_FIELDS)
                self.assertIsInstance(p["name"], str)
                self.assertTrue(p["name"])
                self.assertIsInstance(p["version"], str)
                self.assertTrue(p["version"])
                self.assertIn(p["category"], ALLOWED_CATEGORIES)
                self.assertIn(p["classification"], ALLOWED_CLASSIFICATIONS)
                self.assertIn(p["origin"], ALLOWED_ORIGINS)
                self.assertIn(p["verification_status"], ALLOWED_VERIFICATION)
                self.assertIsInstance(p["license"], str)
                self.assertTrue(p["license"])
                self.assertTrue(p["sha256"] is None or SRI.match(p["sha256"]),
                                f"bad sha256: {p['sha256']}")
                self.assertIsInstance(p["native_deps"], list)
                self.assertTrue(all(isinstance(d, str) for d in p["native_deps"]))
                self.assertIsInstance(p["patches"], list)
                self.assertIsInstance(p["notes"], str)
                self.assertTrue(p["notes"].strip())
                self.assertEqual(p["owner"], OWNER)

    def test_unique_name_version(self):
        keys = [(p["name"], p["version"]) for p in self.packages]
        self.assertEqual(len(keys), len(set(keys)))

    def test_nix_hashes_match_exactly(self):
        nix_text = (ROOT / "nix" / "cabal-bootstrap-hackage.nix").read_text()
        tarballs = nix_text.split("cabalFiles")[0]
        rows = re.findall(
            r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', tarballs)
        self.assertGreaterEqual(len(rows), 27)
        overlay = {(p["name"], p["version"]): p["sha256"] for p in self.packages}
        for name, _url, want in rows:
            m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", name)
            self.assertIsNotNone(m, f"unparseable nix key {name}")
            key = (m.group(1), m.group(2))
            self.assertIn(key, overlay, f"nix package {name} missing from overlay")
            self.assertEqual(overlay[key], want, f"hash mismatch for {name}")

    def test_hackage_pinned_entries_carry_sri(self):
        for p in self.packages:
            if p["origin"] == "hackage-pinned":
                self.assertIsNotNone(p["sha256"], f"{p['name']} lacks SRI")
                self.assertTrue(SRI.match(p["sha256"]), f"{p['name']} bad SRI")

    def test_heap_and_ghci_are_unsupported_private_rts(self):
        by_name = {p["name"]: p for p in self.packages}
        for name in ("ghc-heap", "ghci"):
            self.assertEqual(by_name[name]["classification"], "unsupported-private-rts",
                             f"{name} must be unsupported-private-rts (INV-FFI-003)")

    def test_scanner_verified_entries_document_evidence(self):
        for p in self.packages:
            if p["verification_status"] == "scanner-verified-source":
                self.assertIn("scanner(", p["notes"],
                              f"{p['name']} lacks scanner evidence in notes")

    def test_snapshot_wave5_pins_match(self):
        """Wave 5 overlay entries carry the exact Stackage snapshot SRI pins.

        `Diff-1.0.2` and `dlist-1.0` are pinned in
        `nix/stackage-914-snapshot.nix` (read-only oracle); the overlay must
        repeat those hashes verbatim. Catches version drift and typos.
        """
        nix_text = (ROOT / "nix" / "stackage-914-snapshot.nix").read_text()
        rows = re.findall(
            r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', nix_text)
        snapshot = {}
        for name, _url, want in rows:
            m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", name)
            self.assertIsNotNone(m, f"unparseable snapshot nix key {name}")
            snapshot[(m.group(1), m.group(2))] = want
        by_name = {p["name"]: p for p in self.packages}
        for name, version in (("Diff", "1.0.2"), ("dlist", "1.0")):
            with self.subTest(package=name):
                self.assertIn(name, by_name, f"{name} missing from overlay")
                entry = by_name[name]
                self.assertEqual(entry["version"], version)
                key = (name, version)
                self.assertIn(key, snapshot, f"{name}-{version} missing from snapshot nix")
                self.assertEqual(entry["sha256"], snapshot[key],
                                 f"hash drift for {name}-{version}")

    def test_snapshot_wave15_pins_match(self):
        """Wave 15 overlay entries carry the exact Stackage snapshot SRI pins.

        `hashable-1.5.1.0`, `atomic-counter-0.1.2.4`, and
        `os-string-2.0.8` are pinned in
        `nix/stackage-914-snapshot.nix` (read-only oracle); the overlay
        must repeat those hashes verbatim. Catches version drift and
        typos. The older bootstrap versions stay under their own
        `cabal-bootstrap-hackage.nix` oracle (see
        `test_nix_hashes_match_exactly`).
        """
        nix_text = (ROOT / "nix" / "stackage-914-snapshot.nix").read_text()
        rows = re.findall(
            r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', nix_text)
        snapshot = {}
        for name, _url, want in rows:
            m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", name)
            self.assertIsNotNone(m, f"unparseable snapshot nix key {name}")
            snapshot[(m.group(1), m.group(2))] = want
        by_version = {(p["name"], p["version"]): p for p in self.packages}
        for name, version in (("hashable", "1.5.1.0"),
                              ("atomic-counter", "0.1.2.4"),
                              ("os-string", "2.0.8")):
            with self.subTest(package=name):
                key = (name, version)
                self.assertIn(key, by_version, f"{name}-{version} missing from overlay")
                self.assertIn(key, snapshot, f"{name}-{version} missing from snapshot nix")
                self.assertEqual(by_version[key]["sha256"], snapshot[key],
                                 f"hash drift for {name}-{version}")

    def test_snapshot_wave16_pins_match(self):
        """Wave 16 overlay entries carry the exact Stackage snapshot SRI pins.

        `StateVar-1.2.2`, `distributive-0.6.3`,
        `contravariant-1.5.6`, `indexed-traversable-0.1.5`, and
        `comonad-5.0.10` are pinned in
        `nix/stackage-914-snapshot.nix` (read-only oracle); the overlay
        must repeat those hashes verbatim. Catches version drift and
        typos. All five versions are dictated by upstream
        nightly-2026-11-22.
        """
        nix_text = (ROOT / "nix" / "stackage-914-snapshot.nix").read_text()
        rows = re.findall(
            r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', nix_text)
        snapshot = {}
        for name, _url, want in rows:
            m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", name)
            self.assertIsNotNone(m, f"unparseable snapshot nix key {name}")
            snapshot[(m.group(1), m.group(2))] = want
        by_version = {(p["name"], p["version"]): p for p in self.packages}
        for name, version in (("StateVar", "1.2.2"),
                              ("distributive", "0.6.3"),
                              ("contravariant", "1.5.6"),
                              ("indexed-traversable", "0.1.5"),
                              ("comonad", "5.0.10")):
            with self.subTest(package=name):
                key = (name, version)
                self.assertIn(key, by_version, f"{name}-{version} missing from overlay")
                self.assertIn(key, snapshot, f"{name}-{version} missing from snapshot nix")
                self.assertEqual(by_version[key]["sha256"], snapshot[key],
                                 f"hash drift for {name}-{version}")

    def test_snapshot_wave17_pins_match(self):
        """Wave 17 overlay entries carry the exact Stackage snapshot SRI pins.

        `Only-0.1`, `OneTuple-0.4.3`, `th-compat-0.1.7`, and
        `reflection-2.1.9` are pinned in
        `nix/stackage-914-snapshot.nix` (read-only oracle); the overlay
        must repeat those hashes verbatim. Catches version drift and
        typos. All four versions are dictated by upstream
        nightly-2026-11-22. The older bootstrap `th-compat-0.1.6`
        stays under its own `cabal-bootstrap-hackage.nix` oracle (see
        `test_nix_hashes_match_exactly`).
        """
        nix_text = (ROOT / "nix" / "stackage-914-snapshot.nix").read_text()
        rows = re.findall(
            r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', nix_text)
        snapshot = {}
        for name, _url, want in rows:
            m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", name)
            self.assertIsNotNone(m, f"unparseable snapshot nix key {name}")
            snapshot[(m.group(1), m.group(2))] = want
        by_version = {(p["name"], p["version"]): p for p in self.packages}
        for name, version in (("Only", "0.1"),
                              ("OneTuple", "0.4.3"),
                              ("th-compat", "0.1.7"),
                              ("reflection", "2.1.9")):
            with self.subTest(package=name):
                key = (name, version)
                self.assertIn(key, by_version, f"{name}-{version} missing from overlay")
                self.assertIn(key, snapshot, f"{name}-{version} missing from snapshot nix")
                self.assertEqual(by_version[key]["sha256"], snapshot[key],
                                 f"hash drift for {name}-{version}")

    def test_snapshot_wave18_pins_match(self):
        """Wave 18 overlay entries carry the exact Stackage snapshot SRI pins.

        `split-0.2.5.1`, `integer-logarithms-1.0.5`,
        `semigroups-0.20.1`, `safe-0.3.21`, `stm-split-0.0.2.1`, and
        `concurrent-split-0.0.1.1` are pinned in
        `nix/stackage-914-snapshot.nix` (read-only oracle); the overlay
        must repeat those hashes verbatim. Catches version drift and
        typos. All six versions are dictated by upstream
        nightly-2026-11-22.
        """
        nix_text = (ROOT / "nix" / "stackage-914-snapshot.nix").read_text()
        rows = re.findall(
            r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', nix_text)
        snapshot = {}
        for name, _url, want in rows:
            m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", name)
            self.assertIsNotNone(m, f"unparseable snapshot nix key {name}")
            snapshot[(m.group(1), m.group(2))] = want
        by_version = {(p["name"], p["version"]): p for p in self.packages}
        for name, version in (("split", "0.2.5.1"),
                              ("integer-logarithms", "1.0.5"),
                              ("semigroups", "0.20.1"),
                              ("safe", "0.3.21"),
                              ("stm-split", "0.0.2.1"),
                              ("concurrent-split", "0.0.1.1")):
            with self.subTest(package=name):
                key = (name, version)
                self.assertIn(key, by_version, f"{name}-{version} missing from overlay")
                self.assertIn(key, snapshot, f"{name}-{version} missing from snapshot nix")
                self.assertEqual(by_version[key]["sha256"], snapshot[key],
                                 f"hash drift for {name}-{version}")

    def test_snapshot_wave19_pins_match(self):
        """Wave 19 overlay entries carry the exact Stackage snapshot SRI pins.

        `clock-0.8.4`, `data-default-0.8.0.2`,
        `data-default-class-0.2.0.0`, `extensible-exceptions-0.1.1.4`,
        `transformers-base-0.4.6.1`, `mmorph-1.2.2`, and
        `monad-control-1.0.3.1` are pinned in
        `nix/stackage-914-snapshot.nix` (read-only oracle); the overlay
        must repeat those hashes verbatim. Catches version drift and
        typos. All seven versions are dictated by upstream
        nightly-2026-11-22.
        """
        nix_text = (ROOT / "nix" / "stackage-914-snapshot.nix").read_text()
        rows = re.findall(
            r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', nix_text)
        snapshot = {}
        for name, _url, want in rows:
            m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", name)
            self.assertIsNotNone(m, f"unparseable snapshot nix key {name}")
            snapshot[(m.group(1), m.group(2))] = want
        by_version = {(p["name"], p["version"]): p for p in self.packages}
        for name, version in (("clock", "0.8.4"),
                              ("data-default", "0.8.0.2"),
                              ("data-default-class", "0.2.0.0"),
                              ("extensible-exceptions", "0.1.1.4"),
                              ("transformers-base", "0.4.6.1"),
                              ("mmorph", "1.2.2"),
                              ("monad-control", "1.0.3.1")):
            with self.subTest(package=name):
                key = (name, version)
                self.assertIn(key, by_version, f"{name}-{version} missing from overlay")
                self.assertIn(key, snapshot, f"{name}-{version} missing from snapshot nix")
                self.assertEqual(by_version[key]["sha256"], snapshot[key],
                                 f"hash drift for {name}-{version}")

    def test_snapshot_wave20_pins_match(self):
        """Wave 20 overlay entries carry the exact lane-verified SRI pins.

        `void-0.7.4`, `primitive-0.9.1.0`, `MonadRandom-0.6.2.1`,
        `tf-random-0.5`, and `cereal-0.5.8.3` are NOT pinned in
        `nix/stackage-914-snapshot.nix` (that 101-entry oracle is
        exhausted: only the honestly-blocked
        `doctest-parallel`/`ghc-exactprint` are missing from the
        overlay), so the overlay must repeat the `nix hash file --sri`
        Hackage hashes verified in-lane verbatim. Catches version
        drift and typos. All five versions are dictated by upstream
        nightly-2026-11-22.
        """
        by_version = {(p["name"], p["version"]): p for p in self.packages}
        for name, version, want in (("void", "0.7.4",
                                     "sha256-Yf95CWHts0/WU+YvnzcCB5L0FvMpsS6HVJFp5/Yk/fk="),
                                    ("primitive", "0.9.1.0",
                                     "sha256-RLTeQYE8e8Xbilf4fDYSoGm2UIaUYmi6FlCXJS69PXY="),
                                    ("MonadRandom", "0.6.2.1",
                                     "sha256-sxA7R1+mz00U7xsbzgtLAAJtcLaOiEKs/oe4lOSxeLY="),
                                    ("tf-random", "0.5",
                                     "sha256-LjDOwCezE8nheU0yZjXY/F95tr9udYCrSwAYba3IhRA="),
                                    ("cereal", "0.5.8.3",
                                     "sha256-mZBSIGYbJuW9kRML2XclVJOGCKWx1xckCm6zMRIeD2o=")):
            with self.subTest(package=name):
                key = (name, version)
                self.assertIn(key, by_version, f"{name}-{version} missing from overlay")
                self.assertEqual(by_version[key]["sha256"], want,
                                 f"hash drift for {name}-{version}")

    def test_snapshot_wave21_pins_match(self):
        """Wave 21 overlay entries carry the exact lane-verified SRI pins.

        `assoc-1.1.1`, `bifunctors-5.6.3`, `profunctors-5.6.3`,
        `semigroupoids-6.0.2`, `either-5.0.3`, and `these-1.2.1` are NOT
        pinned in `nix/stackage-914-snapshot.nix` (that 101-entry oracle
        is exhausted: only the honestly-blocked
        `doctest-parallel`/`ghc-exactprint` are missing from the
        overlay), so the overlay must repeat the `nix hash file --sri`
        Hackage hashes verified in-lane verbatim. Catches version
        drift and typos. All six versions are dictated by upstream
        nightly-2026-11-22; the assoc `x-revision: 2` (base <4.23),
        either `x-revision: 3`, and these `x-revision: 3`
        (base <4.23, hashable <1.6) Hackage revisions admit the pinned
        base-4.22 and hashable-1.5.1.0.
        """
        by_version = {(p["name"], p["version"]): p for p in self.packages}
        for name, version, want in (("assoc", "1.1.1",
                                     "sha256-IxFJt/7wn13ZWvUSKGFeOyltvQ+q3soFPgZEpLE7D/Y="),
                                    ("bifunctors", "5.6.3",
                                     "sha256-rXo1fwIvTHgMUFBA1z8cBqT9aXtKC6thI7vXO1XYEVw="),
                                    ("profunctors", "5.6.3",
                                     "sha256-ucb0JzaNLoEeTEi1kAUhhnJFj9LwCgLL77i+nHUcDvM="),
                                    ("semigroupoids", "6.0.2",
                                     "sha256-5IJY5JVCJF72xY1/QZqD0dGrkbAT2Sw7XIx8BI2qoS4="),
                                    ("either", "5.0.3",
                                     "sha256-bWZpHoSVWpCi0Wn3HPUcg9dsFBY1y42ipg3f/KSASAE="),
                                    ("these", "1.2.1",
                                     "sha256-F9bZMzZe2r+AGHAELBQDvdN8xTAPqi/MqYDezasi5N4=")):
            with self.subTest(package=name):
                key = (name, version)
                self.assertIn(key, by_version, f"{name}-{version} missing from overlay")
                self.assertEqual(by_version[key]["sha256"], want,
                                 f"hash drift for {name}-{version}")

    def test_snapshot_wave14_pins_match(self):
        """Wave 14 overlay entries carry the exact Stackage snapshot SRI pins.

        `async-2.2.6`, `splitmix-0.1.3.2`,
        `directory-ospath-streaming-0.3`, `tar-0.7.2.0`, and `zlib-0.7.1.1`
        are pinned in `nix/stackage-914-snapshot.nix` (read-only oracle);
        the overlay must repeat those hashes verbatim. Catches version
        drift and typos. The older bootstrap versions stay under their own
        `cabal-bootstrap-hackage.nix` oracle (see
        `test_nix_hashes_match_exactly`).
        """
        nix_text = (ROOT / "nix" / "stackage-914-snapshot.nix").read_text()
        rows = re.findall(
            r'"([^"]+)" = fetchurl \{\s+url = "([^"]+)";\s+hash = "([^"]+)";', nix_text)
        snapshot = {}
        for name, _url, want in rows:
            m = re.match(r"^(.*?)-([0-9][0-9a-zA-Z.\-]*)$", name)
            self.assertIsNotNone(m, f"unparseable snapshot nix key {name}")
            snapshot[(m.group(1), m.group(2))] = want
        by_version = {(p["name"], p["version"]): p for p in self.packages}
        for name, version in (("async", "2.2.6"),
                              ("splitmix", "0.1.3.2"),
                              ("directory-ospath-streaming", "0.3"),
                              ("tar", "0.7.2.0"),
                              ("zlib", "0.7.1.1")):
            with self.subTest(package=name):
                key = (name, version)
                self.assertIn(key, by_version, f"{name}-{version} missing from overlay")
                self.assertIn(key, snapshot, f"{name}-{version} missing from snapshot nix")
                self.assertEqual(by_version[key]["sha256"], snapshot[key],
                                 f"hash drift for {name}-{version}")


class ScannerUnitTest(unittest.TestCase):
    def test_pure_source(self):
        findings = scanner.scan_source_text("A.hs", "module A where\nf x = x + 1\n")
        self.assertEqual(findings, [])
        self.assertEqual(scanner.classify(set()), "unchanged-pure")

    def test_ordinary_ffi(self):
        findings = scanner.scan_source_text(
            "F.hs", 'module F where\nforeign import ccall unsafe "f" f :: Int -> IO Int\n')
        self.assertEqual({f["surface"] for f in findings}, {"ordinary_ffi"})
        self.assertEqual(scanner.classify({"ordinary_ffi"}), "ffi-allowlisted")

    def test_template_haskell(self):
        findings = scanner.scan_source_text(
            "T.hs", "module T where\n{-# LANGUAGE TemplateHaskell #-}\n$(return [])\n")
        surfaces = {f["surface"] for f in findings}
        self.assertIn("template_haskell", surfaces)

    def test_splice_only(self):
        findings = scanner.scan_source_text("S.hs", "module S where\ng = $(foo 1)\n")
        self.assertEqual({f["surface"] for f in findings}, {"template_haskell"})

    def test_cmm_file(self):
        findings = scanner.scan_source_text("X.cmm", "section \"x\" { }\n")
        self.assertEqual({f["surface"] for f in findings}, {"handwritten_cmm"})

    def test_foreign_import_prim(self):
        findings = scanner.scan_source_text(
            "P.hs", 'module P where\nforeign import prim "p" p :: Int# -> Int#\n')
        self.assertEqual({f["surface"] for f in findings}, {"foreign_import_prim"})

    def test_multiline_foreign_import_prim(self):
        findings = scanner.scan_source_text(
            "P.hs", 'module P where\nforeign import\n  prim "p" p :: Int# -> Int#\n')
        self.assertEqual({f["surface"] for f in findings}, {"foreign_import_prim"})

    def test_combined_language_pragma(self):
        findings = scanner.scan_source_text(
            "T.hs",
            "module T where\n{-# LANGUAGE ScopedTypeVariables, CPP, TemplateHaskell #-}\n")
        surfaces = {f["surface"] for f in findings}
        self.assertIn("cpp", surfaces)
        self.assertIn("template_haskell", surfaces)

    def test_language_pragma_capi_and_prim_extensions(self):
        findings = scanner.scan_source_text(
            "E.hs",
            "module E where\n{-# LANGUAGE CApiFFI, GHCForeignImportPrim, UnliftedFFITypes #-}\n")
        surfaces = {f["surface"] for f in findings}
        self.assertIn("ordinary_ffi", surfaces)
        self.assertIn("foreign_import_prim", surfaces)

    def test_comment_stripped_line_comment(self):
        findings = scanner.scan_source_text(
            "A.hs", "module A where\n-- foreign import prim \"p\" p :: Int# -> Int#\nf = 1\n")
        self.assertEqual(findings, [])

    def test_comment_stripped_block_comment(self):
        findings = scanner.scan_source_text(
            "A.hs", "module A where\n{- foreign import prim \"p\" p :: Int# -> Int# -}\nf = 1\n")
        self.assertEqual(findings, [])

    def test_comment_stripped_nested_block_comment(self):
        findings = scanner.scan_source_text(
            "A.hs", "module A where\n{- outer {- inner -} CPP -}\nf = 1\n")
        self.assertEqual(findings, [])

    def test_string_literal_not_a_comment(self):
        findings = scanner.scan_source_text(
            "A.hs",
            'module A where\ns = "-- not a comment"\n'
            'foreign import ccall unsafe "f" f :: Int -> IO Int\n')
        self.assertEqual({f["surface"] for f in findings}, {"ordinary_ffi"})

    def test_spaced_rts_include(self):
        for text in ('# include "Rts.h"\n', '#\tinclude "Rts.h"\n', '#include <Rts.h>\n'):
            findings = scanner.scan_source_text("R.h", text)
            self.assertEqual({f["surface"] for f in findings}, {"private_rts_header"},
                             text)

    def test_rts_header(self):
        findings = scanner.scan_source_text(
            "R.c", '#include "Rts.h"\nStgClosure *p;\n')
        self.assertEqual({f["surface"] for f in findings}, {"private_rts_header"})
        angle = scanner.scan_source_text("R2.c", "#include <Rts.h>\n")
        self.assertEqual({f["surface"] for f in angle}, {"private_rts_header"})

    def test_h_header_scanned(self):
        report = scanner.scan_directory(write_tree({"R.h": '# include "Rts.h"\n'}))
        self.assertEqual(report["classification"], "unsupported-private-rts")
        self.assertIn("private_rts_header", report["surfaces"])

    def test_private_ghc_api(self):
        findings = scanner.scan_source_text(
            "G.hs", "module G where\nimport GHC.StgToCmm.Monad\nimport GHC.Cmm.Expr\n")
        self.assertEqual({f["surface"] for f in findings}, {"private_ghc_api"})

    def test_cpp(self):
        findings = scanner.scan_source_text(
            "C.hs", "module C where\n{-# LANGUAGE CPP #-}\n#define X 1\n")
        self.assertEqual({f["surface"] for f in findings}, {"cpp"})

    def test_foreign_export(self):
        findings = scanner.scan_source_text(
            "E.hs", 'module E where\nforeign export ccall "e" e :: Int -> IO Int\n')
        self.assertEqual({f["surface"] for f in findings}, {"foreign_export"})
        self.assertEqual(scanner.classify({"foreign_export"}), "shim-required")

    def test_stdcall_and_javascript_conventions(self):
        for conv in ("stdcall", "javascript"):
            findings = scanner.scan_source_text(
                "F.hs", f'module F where\nforeign import {conv} unsafe "f" f :: Int -> IO Int\n')
            self.assertEqual({f["surface"] for f in findings}, {"ordinary_ffi"}, conv)

    def test_assembly_files(self):
        for name in ("x.s", "x.S"):
            findings = scanner.scan_source_text(name, ".text\n")
            self.assertEqual({f["surface"] for f in findings},
                             {"inline_or_external_asm"}, name)
        self.assertEqual(scanner.classify({"inline_or_external_asm"}),
                         "unsupported-private-rts")

    def test_cabal_cmm_and_asm_sources(self):
        findings = scanner.scan_source_text(
            "foo.cabal",
            "cabal-version: 2.4\nname: foo\nlibrary\n"
            "  cmm-sources: Foo.cmm\n  asm-sources: cbits/g.s\n")
        surfaces = {f["surface"] for f in findings}
        self.assertIn("handwritten_cmm", surfaces)
        self.assertIn("inline_or_external_asm", surfaces)

    def test_cabal_default_extensions(self):
        findings = scanner.scan_source_text(
            "foo.cabal",
            "cabal-version: 2.4\nname: foo\nlibrary\n"
            "  default-extensions: CPP TemplateHaskell\n")
        surfaces = {f["surface"] for f in findings}
        self.assertIn("cpp", surfaces)
        self.assertIn("template_haskell", surfaces)

    def test_cabal_c_sources(self):
        findings = scanner.scan_source_text(
            "foo.cabal",
            "cabal-version: 2.4\nname: foo\nlibrary\n  c-sources: cbits/f.c\n")
        self.assertEqual({f["surface"] for f in findings}, {"ordinary_ffi"})

    def test_classification_precedence(self):
        self.assertEqual(
            scanner.classify({"ordinary_ffi", "template_haskell"}), "shim-required")
        self.assertEqual(
            scanner.classify({"ordinary_ffi", "foreign_import_prim"}),
            "unsupported-private-rts")
        self.assertEqual(scanner.classify({"cpp"}), "shim-required")
        self.assertEqual(
            scanner.classify({"ordinary_ffi", "inline_or_external_asm"}),
            "unsupported-private-rts")


class ScannerFailClosedTest(unittest.TestCase):
    def test_missing_root_raises(self):
        with self.assertRaises(ValueError):
            scanner.scan_directory("/nonexistent-pkg-scan-root-xyz")

    def test_file_root_raises(self):
        with self.assertRaises(ValueError):
            scanner.scan_directory(ROOT / "packages" / "status.json")

    def test_empty_directory_raises(self):
        with self.assertRaises(ValueError):
            scanner.scan_directory(Path(tempfile.mkdtemp(prefix="pkg-scan-empty-")))

    def test_no_scannable_files_raises(self):
        with self.assertRaises(ValueError):
            scanner.scan_directory(write_tree({"README.md": "nothing scannable\n"}))

    def test_cli_missing_root_nonzero(self):
        import subprocess
        r = subprocess.run(
            [sys.executable, str(ROOT / "scripts" / "package_surface_scanner.py"),
             "/nonexistent-pkg-scan-root-xyz"],
            capture_output=True, text=True)
        self.assertNotEqual(r.returncode, 0)

    def test_quote_inside_block_comment_does_not_hide_following_code(self):
        src = 'module M where\n{- 5" screen -}\nforeign import ccall "x" c_x :: IO ()\n'
        findings = scanner.scan_source_text("M.hs", src)
        surfaces = {f["surface"] for f in findings}
        self.assertIn("ordinary_ffi", surfaces)
        self.assertEqual(scanner.classify(surfaces), "ffi-allowlisted")

    def test_multiline_indented_cabal_fields_and_extensions_alias(self):
        cabal = (
            "name: demo\n"
            "version: 0.1.0.0\n"
            "library\n"
            "  default-extensions:\n"
            "    ScopedTypeVariables\n"
            "    CPP\n"
            "  extensions:\n"
            "    TemplateHaskell\n"
            "  c-sources:\n"
            "    cbits/x.c\n"
        )
        findings = scanner.scan_source_text("demo.cabal", cabal)
        surfaces = {f["surface"] for f in findings}
        self.assertIn("cpp", surfaces)
        self.assertIn("template_haskell", surfaces)
        self.assertIn("ordinary_ffi", surfaces)
        self.assertEqual(scanner.classify(surfaces), "shim-required")


class ScannerDirectoryTest(unittest.TestCase):
    def test_synthetic_pure_package(self):
        root = write_tree({
            "A.hs": "module A where\nf x = x + 1\n",
            "pkg.cabal": "cabal-version: 2.4\nname: a\nversion: 0.1\n",
        })
        report = scanner.scan_directory(root)
        self.assertEqual(report["classification"], "unchanged-pure")
        self.assertEqual(report["surfaces"], [])
        self.assertEqual(report["files_scanned"], 2)

    def test_synthetic_ffi_and_th_package(self):
        root = write_tree({
            "F.hs": 'module F where\nforeign import ccall unsafe "f" f :: Int -> IO Int\n',
            "T.hs": "module T where\n{-# LANGUAGE TemplateHaskell #-}\n",
        })
        report = scanner.scan_directory(root)
        self.assertEqual(report["classification"], "shim-required")
        self.assertIn("ordinary_ffi", report["surfaces"])
        self.assertIn("template_haskell", report["surfaces"])

    def test_synthetic_cmm_prim_rts_package(self):
        root = write_tree({
            "X.cmm": "section \"x\" { }\n",
            "P.hs": 'module P where\nforeign import prim "p" p :: Int# -> Int#\n',
            "R.c": '#include "Rts.h"\n',
        })
        report = scanner.scan_directory(root)
        self.assertEqual(report["classification"], "unsupported-private-rts")
        for surface in ("handwritten_cmm", "foreign_import_prim", "private_rts_header"):
            self.assertIn(surface, report["surfaces"])

    def test_deterministic_repeat_scan(self):
        root = write_tree({
            "B.hs": 'module B where\nforeign import capi unsafe "f" f :: Int -> IO Int\n',
            "C.hs": "module C where\n{-# LANGUAGE CPP #-}\n",
        })
        first = scanner.scan_directory(root)
        second = scanner.scan_directory(root)
        self.assertEqual(first, second)

    @unittest.skipUnless((ROOT / "native-hs" / "plan").is_dir(),
                         "sparse lane worktree without native-hs/plan")
    def test_real_repo_comment_only_ffi_is_pure(self):
        # native-hs/plan documents FFI calls only inside Haskell line comments
        # (folded heir of the retired plan-model island, e.g.
        # ModuleParkedInputForeign); comment stripping must not report
        # them (no false positives).
        report = scanner.scan_directory(ROOT / "native-hs" / "plan")
        self.assertGreater(report["files_scanned"], 0)
        self.assertEqual(report["classification"], "unchanged-pure")

    @unittest.skipUnless((ROOT / "frontend" / "app").is_dir(),
                         "sparse lane worktree without frontend/app")
    def test_real_repo_frontend_directory(self):
        report = scanner.scan_directory(ROOT / "frontend" / "app")
        self.assertGreater(report["files_scanned"], 0)
        self.assertIn("private_ghc_api", report["surfaces"])
        self.assertEqual(report["classification"], "unsupported-private-rts")


class EncodeUnitTest(unittest.TestCase):
    def test_identity_units(self):
        for unit in ("main", "base", "ghc-prim", "ghc-bignum", "ghc-internal"):
            self.assertEqual(_encode_unit(unit), unit, unit)

    def test_versioned_encoding(self):
        self.assertEqual(_encode_unit("pkg-core-0.1.0.0"), "pkg-core-0zi1zi0zi0")
        self.assertEqual(_encode_unit("pkg-algo-0.1.0.0"), "pkg-algo-0zi1zi0zi0")

    def test_printable_ascii_escapes(self):
        self.assertEqual(_encode_unit("z"), "zz")
        self.assertEqual(_encode_unit("a.b"), "azib")
        self.assertEqual(_encode_unit("a b"), "azx20b")
        self.assertEqual(_encode_unit("a+b"), "azx2bb")

    def test_empty_refused(self):
        with self.assertRaises(ValueError):
            _encode_unit("")

    def test_control_refused(self):
        for bad in ("a\x00b", "a\x1fb", "a\nb", "a\tb"):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    _encode_unit(bad)

    def test_non_ascii_refused(self):
        for bad in ("ünit", "pkg–core", "aé", "a\U0001F600b", "a\x7fb"):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    _encode_unit(bad)


if __name__ == "__main__":
    unittest.main()
