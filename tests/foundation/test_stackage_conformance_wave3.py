#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-3 driver tests for scripts/run_stackage_conformance.py.

Covers the prefetch honesty contract (only hash-verified tarballs are
staged; unverified or absent tarballs stay missing, never downloaded)
and the report-artifact checks. All fixtures are local temp dirs; no
builds, no network, no remote hosts.
"""
from __future__ import annotations

import base64
import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_conformance as driver


def _sri(data: bytes) -> str:
    return "sha256-" + base64.b64encode(hashlib.sha256(data).digest()).decode()


def _snapshot(entries: list[dict]) -> dict:
    return {
        "name": "stackage-914",
        "upstream": "nightly-2026-11-22",
        "compiler": "ghc-9.12.4",
        "packageCount": len(entries),
        "packages": entries,
    }


class SriDecode(unittest.TestCase):
    def test_valid_sri_round_trip(self) -> None:
        data = b"hello-wave3"
        digest = hashlib.sha256(data).hexdigest()
        self.assertEqual(driver.sri_to_hex(_sri(data)), digest)

    def test_rejects_non_sha256(self) -> None:
        self.assertIsNone(driver.sri_to_hex("md5-aaaa"))
        self.assertIsNone(driver.sri_to_hex(""))

    def test_rejects_bad_base64(self) -> None:
        self.assertIsNone(driver.sri_to_hex("sha256-!!!"))

    def test_rejects_wrong_length(self) -> None:
        short = "sha256-" + base64.b64encode(b"short").decode()
        self.assertIsNone(driver.sri_to_hex(short))


class SnapshotPins(unittest.TestCase):
    def test_only_sdist_sri_entries_pinned(self) -> None:
        doc = _snapshot([
            {"name": "a", "version": "1", "hashKind": "sdist-sri",
             "hash": _sri(b"a")},
            {"name": "b", "version": "2", "hashKind": "pantry-tree",
             "hash": "deadbeef"},
            {"name": "c", "version": "3", "hashKind": "sdist-sri",
             "hash": "bogus"},
        ])
        with tempfile.TemporaryDirectory() as tmp:
            snap = Path(tmp) / "snap.json"
            snap.write_text(json.dumps(doc), encoding="utf-8")
            pins = driver.snapshot_sdist_pins(snap)
        self.assertIn("a-1", pins)
        self.assertNotIn("b-2", pins)
        self.assertNotIn("c-3", pins)


class PrefetchHonesty(unittest.TestCase):
    def test_stages_verified_and_reports_missing(self) -> None:
        good = b"good-tarball-bytes"
        pins = {"good-1.0": hashlib.sha256(good).hexdigest(),
                "absent-2.0": "0" * 64}
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "store"
            src.mkdir()
            (src / "good-1.0.tar.gz").write_bytes(good)
            out = Path(tmp) / "out"
            doc = _snapshot([
                {"name": "good", "version": "1.0",
                 "hashKind": "sdist-sri",
                 "hash": "sha256-" + base64.b64encode(
                     bytes.fromhex(pins["good-1.0"])).decode()},
                {"name": "absent", "version": "2.0",
                 "hashKind": "sdist-sri",
                 "hash": "sha256-" + base64.b64encode(
                     bytes.fromhex(pins["absent-2.0"])).decode()},
            ])
            pins = {e["name"] + "-" + e["version"]: driver.sri_to_hex(e["hash"])
                    for e in doc["packages"] if e.get("hashKind") == "sdist-sri"
                    and driver.sri_to_hex(e.get("hash", ""))}
            staged, missing = driver.prefetch(pins, out, [src])
            self.assertEqual(staged, 1)
            self.assertEqual(missing, ["absent-2.0"])
            self.assertTrue((out / "good-1.0.tar.gz").is_file())

    def test_refuses_hash_mismatch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "store"
            src.mkdir()
            (src / "evil-1.0.tar.gz").write_bytes(b"tampered")
            out = Path(tmp) / "out"
            doc = _snapshot([
                {"name": "evil", "version": "1.0",
                 "hashKind": "sdist-sri", "hash": _sri(b"genuine")},
            ])
            pins = {e["name"] + "-" + e["version"]: driver.sri_to_hex(e["hash"])
                    for e in doc["packages"] if e.get("hashKind") == "sdist-sri"
                    and driver.sri_to_hex(e.get("hash", ""))}
            staged, missing = driver.prefetch(pins, out, [src])
            self.assertEqual(staged, 0)
            self.assertEqual(missing, ["evil-1.0"])
            self.assertFalse((out / "evil-1.0.tar.gz").exists())

    def test_missing_search_dir_is_honest(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            doc = _snapshot([
                {"name": "gone", "version": "9.9",
                 "hashKind": "sdist-sri", "hash": _sri(b"x")},
            ])
            pins = {e["name"] + "-" + e["version"]: driver.sri_to_hex(e["hash"])
                    for e in doc["packages"]}
            staged, missing = driver.prefetch(
                pins, out, [Path(tmp) / "no-such-dir"])
            self.assertEqual(staged, 0)
            self.assertEqual(missing, ["gone-9.9"])

    def test_keeps_valid_dest_without_copy(self) -> None:
        data = b"already-there"
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            out.mkdir()
            (out / "keep-1.0.tar.gz").write_bytes(data)
            doc = _snapshot([
                {"name": "keep", "version": "1.0",
                 "hashKind": "sdist-sri", "hash": _sri(data)},
            ])
            pins = {e["name"] + "-" + e["version"]: driver.sri_to_hex(e["hash"])
                    for e in doc["packages"]}
            staged, missing = driver.prefetch(pins, out, [])
            self.assertEqual(staged, 1)
            self.assertEqual(missing, [])


class NixPins(unittest.TestCase):
    def test_parses_pin_entries(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            nix = Path(tmp) / "pins.nix"
            nix.write_text(
                '{ fetchurl }:\n{\n'
                '  "a-1" = fetchurl { url = "https://hackage.haskell.org/package/a-1/a-1.tar.gz"; hash = "'
                + _sri(b"a") + '"; };\n'
                '  "b-2" = fetchurl { url = "https://hackage.haskell.org/package/b-2/b-2.tar.gz"; hash = "bogus"; };\n'
                '}\n', encoding="utf-8")
            pins = driver.nix_sdist_pins(nix)
        self.assertIn("a-1", pins)
        self.assertNotIn("b-2", pins)
        self.assertEqual(pins["a-1"], hashlib.sha256(b"a").hexdigest())

    def test_repo_pin_file_parses(self) -> None:
        pins = driver.nix_sdist_pins(ROOT / "nix" / "stackage-914-snapshot.nix")
        self.assertGreaterEqual(len(pins), 68)
        self.assertIn("colour-2.3.7", pins)
        self.assertIn("ansi-terminal-types-1.1.3", pins)


class ReportChecks(unittest.TestCase):
    def test_report_urls_names_four_artifacts(self) -> None:
        urls = driver.report_urls(Path("/tmp/r"))
        self.assertEqual(
            set(urls),
            {"json", "markdown", "pixel_json", "pixel_png"},
        )

    def test_complete_dir_has_no_problems(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            for key, path in driver.report_urls(rep).items():
                path.write_bytes(b"x")
            self.assertEqual(driver.check_reports_present(rep), [])

    def test_missing_and_empty_reported(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            urls = driver.report_urls(rep)
            urls["json"].write_bytes(b"{}")
            urls["markdown"].write_bytes(b"")
            problems = driver.check_reports_present(rep)
            self.assertIn("empty:markdown", problems)
            self.assertIn("missing:pixel_json", problems)
            self.assertIn("missing:pixel_png", problems)


class ParserWiring(unittest.TestCase):
    def test_subcommands_parse(self) -> None:
        ap = driver.build_parser()
        args = ap.parse_args(["prefetch", "--out", "/tmp/o"])
        self.assertEqual(args.command, "prefetch")
        args = ap.parse_args(["report", "--report-dir", "/tmp/r"])
        self.assertEqual(args.command, "report")
        args = ap.parse_args(
            ["run-all", "--binary", "/tmp/b", "--sdists", "/tmp/s",
             "--work", "/tmp/w", "--report-dir", "/tmp/r",
             "--tiers", "HUnit,QuickCheck tasty"])
        self.assertEqual(args.command, "run-all")
        self.assertEqual(args.tiers, "HUnit,QuickCheck tasty")


if __name__ == "__main__":
    unittest.main()
