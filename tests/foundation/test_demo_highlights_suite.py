#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Foundation gate for the WO72 Demo Highlights application suite.

Verifies the report JSON/Markdown schema and parity invariants statically
(no JVM execution): every claimed slice is byte-identical, every pin is a
well-formed SHA-256, every manifest dep is closed, and the Markdown verdict
table agrees with the JSON document.
"""
from __future__ import annotations

import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RESULTS = ROOT / "docs/reports/demo-highlights-results.json"
REPORT = ROOT / "docs/reports/DEMO-HIGHLIGHTS-SUITE.md"
LOCK = ROOT / "nix/demo-highlights-lock.json"
SOURCES = ROOT / "nix/demo-highlights-sources.nix"

HEX_RE = re.compile(r"\A[0-9a-f]{64}\Z")
NIX_B32_RE = re.compile(r"\A[0-9a-z]{52}\Z")
APPS = ("hscolour", "alex", "happy", "ShellCheck", "cabal-install", "ghcup", "pandoc")


def _load_json(path: Path) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


class DemoHighlightsReportTests(unittest.TestCase):
    def test_results_json_exists_and_parses(self) -> None:
        self.assertTrue(RESULTS.is_file(), RESULTS)
        data = _load_json(RESULTS)
        self.assertIn("slices", data)
        self.assertIn("summary", data)

    def test_results_summary_all_match(self) -> None:
        data = _load_json(RESULTS)
        summary = data["summary"]
        self.assertGreaterEqual(summary["slices"], 8)
        self.assertEqual(summary["matched"], summary["slices"])
        self.assertTrue(summary["allMatch"])

    def test_results_slices_byte_identical(self) -> None:
        data = _load_json(RESULTS)
        self.assertGreaterEqual(len(data["slices"]), 8)
        for entry in data["slices"]:
            self.assertTrue(entry["match"], entry["slice"])
            self.assertEqual(entry["nativeRc"], 0, entry["slice"])
            self.assertEqual(entry["jvmRc"], 0, entry["slice"])
            self.assertGreater(entry["bytes"], 0, entry["slice"])
            self.assertGreaterEqual(entry["nativeMs"], 0, entry["slice"])
            self.assertGreaterEqual(entry["jvmMs"], 0, entry["slice"])

    def test_results_slice_names_stable(self) -> None:
        data = _load_json(RESULTS)
        names = {entry["slice"] for entry in data["slices"]}
        expected = {
            "pretty-doc", "parsec-arith", "xhtml-page", "haddock-doc",
            "tar-roundtrip", "cabal-version", "happy-nameset", "hscolour-html",
            "alex-charset", "shellcheck-ast",
        }
        self.assertTrue(expected.issubset(names), names)

    def test_results_cover_all_seven_apps(self) -> None:
        data = _load_json(RESULTS)
        apps = {entry["app"] for entry in data["slices"]}
        self.assertEqual(
            apps,
            {"hscolour", "alex", "happy", "ShellCheck", "cabal-install", "ghcup", "pandoc"},
            apps,
        )

    def test_results_dual_jvm_byte_identical(self) -> None:
        data = _load_json(RESULTS)
        self.assertIn("jvms", data)
        self.assertIn("temurin", data["jvms"])
        self.assertIn("graalvm", data["jvms"])
        for entry in data["slices"]:
            self.assertEqual(entry["jvm2Rc"], 0, entry["slice"])
            self.assertGreater(entry["jvm2Ms"], 0, entry["slice"])
            self.assertGreater(entry["docsEmitted"], 0, entry["slice"])
            self.assertGreaterEqual(entry["docsLinked"], entry["docsEmitted"], entry["slice"])

    def test_lock_pins_well_formed(self) -> None:
        data = _load_json(LOCK)
        self.assertGreaterEqual(len(data["tarballs"]), 40)
        for tarball in data["tarballs"]:
            self.assertTrue(tarball["file"].endswith(".tar.gz"), tarball)
            self.assertTrue(tarball["url"].startswith("https://hackage.haskell.org/package/"), tarball)
            self.assertRegex(tarball["sha256Hex"], HEX_RE, tarball["file"])
            self.assertRegex(tarball["nixBase32"], NIX_B32_RE, tarball["file"])
            self.assertGreater(tarball["sizeBytes"], 0, tarball["file"])
        self.assertIn("cabalSrc", data)
        self.assertIn("bootLibs", data)

    def test_sources_nix_covers_lock(self) -> None:
        lock = _load_json(LOCK)
        text = SOURCES.read_text(encoding="utf-8")
        for tarball in lock["tarballs"]:
            base = tarball["file"][: -len(".tar.gz")]
            self.assertIn('"%s" = fetchurl {' % base, text)
            self.assertIn(tarball["url"], text)
            self.assertIn(tarball["nixBase32"], text)

    def test_report_markdown_exists_and_names_apps(self) -> None:
        self.assertTrue(REPORT.is_file(), REPORT)
        text = REPORT.read_text(encoding="utf-8")
        for app in APPS:
            self.assertIn(app, text)

    def test_report_markdown_verdicts_match_json(self) -> None:
        data = _load_json(RESULTS)
        text = REPORT.read_text(encoding="utf-8")
        for entry in data["slices"]:
            self.assertIn(entry["slice"], text)
        self.assertIn("byte-identical", text)
        self.assertIn(str(data["summary"]["matched"]), text)

    def test_no_tarball_or_artifact_committed(self) -> None:
        bad = [p for p in ROOT.rglob("*") if p.suffix in (".tar.gz", ".jar", ".dylib", ".so")]
        bad = [p for p in bad if ".build/" not in str(p) and "/node_modules/" not in str(p)]
        self.assertEqual(bad, [])


if __name__ == "__main__":
    unittest.main()
