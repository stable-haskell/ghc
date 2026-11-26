#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-4 driver tests for scripts/run_stackage_conformance.py.

Covers the Wave 4 differential ``test-suite`` runner wiring: the exact
triage taxonomy, artifact URLs, ``diff-triage.json`` validation, and the
fail-closed artifact gate (diverged comparisons must capture a
reproducer; ``pass`` must not demand one). All fixtures are local temp
dirs; no builds, no network, no remote hosts.
"""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_conformance as driver


def _report(package: str = "p", suite: str = "s",
            classification: str = "pass", **extra) -> dict:
    doc = {
        "package": package,
        "suite": suite,
        "native_rc": 0,
        "target_rc": 0,
        "pass_count": 100,
        "fail_count": 0,
        "stdout_hash": "ab" * 32,
        "classification": classification,
        "timed_out": False,
        "reproducer": "",
    }
    doc.update(extra)
    return doc


def _write_pass_dir(rep: Path, classification: str = "pass") -> None:
    urls = driver.diff_triage_urls(rep)
    urls["json"].write_text(json.dumps(_report(classification=classification)),
                            encoding="utf-8")
    urls["markdown"].write_text("# Stackage Wave 4\n\nVerdict: PASS\n",
                                encoding="utf-8")


class Taxonomy(unittest.TestCase):
    def test_exact_seven_buckets(self) -> None:
        self.assertEqual(
            set(driver.DIFF_TRIAGE_CLASSES),
            {"pass", "compile-frontend", "th-impurity", "c-ffi-symbol",
             "primop-semantics", "async-rts", "output-diff"},
        )

    def test_required_keys_match_tuple(self) -> None:
        self.assertEqual(
            set(driver.DIFF_TRIAGE_REQUIRED_KEYS),
            {"package", "suite", "native_rc", "target_rc", "pass_count",
             "fail_count", "stdout_hash", "classification", "timed_out",
             "reproducer"},
        )


class DiffTriageUrls(unittest.TestCase):
    def test_names_three_artifacts(self) -> None:
        urls = driver.diff_triage_urls(Path("/tmp/r"))
        self.assertEqual(set(urls), {"json", "markdown", "reproducer"})
        self.assertTrue(str(urls["json"]).endswith("diff-triage.json"))
        self.assertTrue(str(urls["markdown"]).endswith("DIFF-TRIAGE.md"))
        self.assertTrue(str(urls["reproducer"]).endswith("reproducer.sh"))


class ParseDiffTriage(unittest.TestCase):
    def test_accepts_valid_pass_report(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "diff-triage.json"
            path.write_text(json.dumps(_report()), encoding="utf-8")
            doc = driver.parse_diff_triage(path)
            self.assertEqual(doc["classification"], "pass")
            self.assertEqual(doc["pass_count"], 100)

    def test_accepts_every_taxonomy_bucket(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            for bucket in sorted(driver.DIFF_TRIAGE_CLASSES):
                path = Path(tmp) / "diff-triage.json"
                path.write_text(json.dumps(_report(classification=bucket)),
                                encoding="utf-8")
                self.assertEqual(
                    driver.parse_diff_triage(path)["classification"], bucket)

    def test_rejects_missing_key(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "diff-triage.json"
            doc = _report()
            del doc["stdout_hash"]
            path.write_text(json.dumps(doc), encoding="utf-8")
            with self.assertRaises(ValueError):
                driver.parse_diff_triage(path)

    def test_rejects_unknown_classification(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "diff-triage.json"
            path.write_text(
                json.dumps(_report(classification="timeout")),
                encoding="utf-8")
            with self.assertRaises(ValueError):
                driver.parse_diff_triage(path)

    def test_rejects_non_object(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "diff-triage.json"
            path.write_text("[1, 2]", encoding="utf-8")
            with self.assertRaises(ValueError):
                driver.parse_diff_triage(path)


class CheckDiffTriagePresent(unittest.TestCase):
    def test_pass_dir_needs_no_reproducer(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_pass_dir(rep, "pass")
            self.assertEqual(driver.check_diff_triage_present(rep), [])

    def test_missing_artifacts_reported(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            self.assertIn("missing:json",
                          driver.check_diff_triage_present(rep))
            _write_pass_dir(rep, "pass")
            # Removing the markdown leaves only that problem.
            driver.diff_triage_urls(rep)["markdown"].unlink()
            self.assertEqual(driver.check_diff_triage_present(rep),
                             ["missing:markdown"])

    def test_empty_json_reported(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_pass_dir(rep, "pass")
            driver.diff_triage_urls(rep)["json"].write_bytes(b"")
            self.assertEqual(driver.check_diff_triage_present(rep),
                             ["empty:json"])

    def test_divergence_without_reproducer_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_pass_dir(rep, "output-diff")
            self.assertEqual(driver.check_diff_triage_present(rep),
                             ["missing:reproducer"])

    def test_divergence_with_reproducer_passes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_pass_dir(rep, "async-rts")
            driver.diff_triage_urls(rep)["reproducer"].write_text(
                "#!/bin/sh\nnative a; target b || true\n", encoding="utf-8")
            self.assertEqual(driver.check_diff_triage_present(rep), [])

    def test_empty_reproducer_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_pass_dir(rep, "c-ffi-symbol")
            driver.diff_triage_urls(rep)["reproducer"].write_bytes(b"")
            self.assertEqual(driver.check_diff_triage_present(rep),
                             ["empty:reproducer"])

    def test_bad_classification_reported(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_pass_dir(rep, "pass")
            driver.diff_triage_urls(rep)["json"].write_text(
                json.dumps(_report(classification="pending")),
                encoding="utf-8")
            problems = driver.check_diff_triage_present(rep)
            self.assertEqual(len(problems), 1)
            self.assertTrue(problems[0].startswith("bad-classification:"))


class ParserWiring(unittest.TestCase):
    def test_diff_triage_subcommand_parses(self) -> None:
        ap = driver.build_parser()
        args = ap.parse_args(
            ["diff-triage", "--binary", "/tmp/b",
             "--native-bin", "/tmp/n", "--target-bin", "/tmp/t",
             "--work", "/tmp/w", "--report-dir", "/tmp/r"])
        self.assertEqual(args.command, "diff-triage")
        self.assertEqual(args.package, "pkg")
        self.assertEqual(args.suite, "suite")
        self.assertEqual(args.seed, "42")
        self.assertEqual(args.timeout, 60)


if __name__ == "__main__":
    unittest.main()
