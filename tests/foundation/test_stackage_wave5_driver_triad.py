#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-5 driver triad for scripts/run_stackage_conformance.py gates.

Covers the Wave 1-5 summary-count and pixel-facet gate
(``campaign_summary_problems`` / ``gates`` subcommand): valid reports pass,
corrupt or inconsistent reports fail closed with a deterministic problem
(never a crash), and the Diff-1.0.2 regression record -- a package whose
``buildStatus`` carries ``missing-module-dep`` for
``Data.Algorithm.Diff`` -- buckets and gates cleanly. All fixtures are
local temp dirs; no builds, no network, no remote hosts.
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

PNG_SIG = bytes([137, 80, 78, 71, 13, 10, 26, 10])
PNG_IEND = bytes([0, 0, 0, 0, 73, 69, 78, 68, 174, 66, 96, 130])

# Diff-1.0.2 regression: the library whose stanza sources live under a
# hs-source-dirs subdir (src/Data/Algorithm/Diff.hs) failed downstream
# resolution with this status before the wave-unit exposure repair.
DIFF_MISSING_MODULE = (
    "build-failed:missing-module-dep:Could not find module "
    "'Data.Algorithm.Diff'"
)


def _suite(name: str = "spec", native_exit=None, verdict="pass-exact",
           graal_verdict="pass-exact") -> dict:
    return {"suite": name, "nativeExit": native_exit, "verdict": verdict,
            "graalVerdict": graal_verdict}


def _package(name: str, wave: int, build_status: str,
             suites: list) -> dict:
    return {"name": name, "wave": wave, "buildStatus": build_status,
            "suites": suites}


def _doc(packages: list, **over) -> dict:
    doc = {
        "snapshot": "stackage-914",
        "upstream": "nightly-2026-01-01",
        "compiler": "ghc-9.14",
        "targetId": "jvm-temurin25",
        "targetStatus": "available",
        "graalStatus": "available",
        "cacheHits": 0,
        "cacheMisses": 0,
        "packageCount": len(packages),
        "summary": {"nativePassed": 1, "nativeTotal": 1, "targetBlocked": 0},
        "targetSummary": {"temurinPassed": 1, "graalPassed": 1,
                          "totalPassed": 2},
        "waveCounts": {"5": 2},
        "statusCounts": {"built": 1, "build-failed": 1},
        "packages": packages,
    }
    doc.update(over)
    return doc


def _fixture_packages() -> list:
    return [
        _package("Diff", 5, "built",
                 [_suite("spec", 0, "pass-exact", "pass-exact")]),
        _package("w5ghostdep", 5, DIFF_MISSING_MODULE,
                 [_suite("driver", None,
                         "compile-failure:missing-deps:W5NoSuchPkg",
                         "compile-failure:missing-deps:W5NoSuchPkg")]),
    ]


def _fixture_cells() -> list:
    return [
        {"package": "Diff", "suite": "spec", "target": "native-ghc914",
         "verdict": "native-pass"},
        {"package": "Diff", "suite": "spec", "target": "jvm-temurin25",
         "verdict": "pass-exact"},
        {"package": "Diff", "suite": "spec", "target": "jvm-graalvm25",
         "verdict": "pass-exact"},
        {"package": "w5ghostdep", "suite": "driver",
         "target": "native-ghc914", "verdict": "native-not-built"},
        {"package": "w5ghostdep", "suite": "driver",
         "target": "jvm-temurin25",
         "verdict": "compile-failure:missing-deps:W5NoSuchPkg"},
        {"package": "w5ghostdep", "suite": "driver",
         "target": "jvm-graalvm25",
         "verdict": "compile-failure:missing-deps:W5NoSuchPkg"},
    ]


def _write_gate_dir(rep: Path, doc: dict, cells: list,
                    png: bytes = PNG_SIG + b"wave5" + PNG_IEND) -> None:
    urls = driver.report_urls(rep)
    urls["json"].write_text(json.dumps(doc), encoding="utf-8")
    urls["pixel_json"].write_text(
        json.dumps({"cells": cells,
                    "summary": {"cells": len(cells),
                                "targets": {"native-ghc914": 2,
                                            "jvm-temurin25": 2,
                                            "jvm-graalvm25": 2},
                                "verdicts": {"native-pass": 1,
                                             "pass-exact": 2,
                                             "native-not-built": 1,
                                             "compile-failure": 2}}}),
        encoding="utf-8")
    urls["pixel_png"].write_bytes(png)


def _write_pass_dir(rep: Path) -> None:
    _write_gate_dir(rep, _doc(_fixture_packages()), _fixture_cells())


class StatusBucket(unittest.TestCase):
    def test_plain_status_is_its_own_bucket(self) -> None:
        self.assertEqual(driver._status_bucket("built"), "built")

    def test_colon_suffix_never_enters_bucket(self) -> None:
        self.assertEqual(
            driver._status_bucket(
                "build-failed:ghc-compile-failure:phase gcc"),
            "build-failed")

    def test_diff_missing_module_buckets_as_build_failed(self) -> None:
        self.assertEqual(driver._status_bucket(DIFF_MISSING_MODULE),
                         "build-failed")


class PixelCellMapping(unittest.TestCase):
    def test_native_exit_zero_maps_to_pass(self) -> None:
        doc = {"packages": [_package("p", 5, "built",
                                     [_suite("s", 0, "pass-exact",
                                             "pass-normalized")])]}
        cells = driver._expected_pixel_cells(doc)
        by_target = {c["target"]: c["verdict"] for c in cells}
        self.assertEqual(by_target["native-ghc914"], "native-pass")
        self.assertEqual(by_target["jvm-temurin25"], "pass-exact")
        self.assertEqual(by_target["jvm-graalvm25"], "pass-normalized")

    def test_missing_native_leg_maps_to_not_built(self) -> None:
        doc = {"packages": [_package("p", 5, "built",
                                     [_suite("s", None, "temurin-not-run",
                                             "graal-not-run")])]}
        by_target = {c["target"]: c["verdict"]
                     for c in driver._expected_pixel_cells(doc)}
        self.assertEqual(by_target["native-ghc914"], "native-not-built")

    def test_nonzero_native_exit_carries_code(self) -> None:
        doc = {"packages": [_package("p", 5, "built",
                                     [_suite("s", 3, "pass-exact",
                                             "pass-exact")])]}
        by_target = {c["target"]: c["verdict"]
                     for c in driver._expected_pixel_cells(doc)}
        self.assertEqual(by_target["native-ghc914"], "native-fail:3")


class GatesPass(unittest.TestCase):
    def test_valid_wave5_report_gates_clean(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_pass_dir(rep)
            self.assertEqual(driver.campaign_summary_problems(rep), [])

    def test_gates_subcommand_parses(self) -> None:
        ap = driver.build_parser()
        args = ap.parse_args(["gates", "--report-dir", "/tmp/r"])
        self.assertEqual(args.command, "gates")


class GatesRefuse(unittest.TestCase):
    def _problems(self, rep: Path) -> list:
        return driver.campaign_summary_problems(rep)

    def test_malformed_json_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_pass_dir(rep)
            driver.report_urls(rep)["json"].write_text("{nope",
                                                       encoding="utf-8")
            problems = self._problems(rep)
            self.assertEqual(len(problems), 1)
            self.assertTrue(problems[0].startswith("bad-json:"))

    def test_non_object_json_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_pass_dir(rep)
            driver.report_urls(rep)["json"].write_text("[1, 2]",
                                                       encoding="utf-8")
            self.assertEqual(self._problems(rep), ["bad-json:not-object"])

    def test_missing_summary_key_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            doc = _doc(_fixture_packages())
            del doc["waveCounts"]
            _write_gate_dir(rep, doc, _fixture_cells())
            self.assertEqual(self._problems(rep), ["missing:waveCounts"])

    def test_count_mismatch_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            doc = _doc(_fixture_packages())
            doc["packageCount"] = 7
            _write_gate_dir(rep, doc, _fixture_cells())
            self.assertIn("count:packageCount!=2", self._problems(rep))

    def test_tampered_summary_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            doc = _doc(_fixture_packages())
            doc["summary"] = {"nativePassed": 2, "nativeTotal": 1,
                              "targetBlocked": 0}
            _write_gate_dir(rep, doc, _fixture_cells())
            self.assertIn("count:summary-mismatch", self._problems(rep))

    def test_dropped_pixel_cell_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_gate_dir(rep, _doc(_fixture_packages()),
                            _fixture_cells()[:-1])
            problems = self._problems(rep)
            self.assertIn("pixel:cells-mismatch", problems)

    def test_corrupt_png_signature_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_gate_dir(rep, _doc(_fixture_packages()),
                            _fixture_cells(), png=b"not-a-png")
            problems = self._problems(rep)
            self.assertIn("bad-pixel-png:signature", problems)


class DiffRegression(unittest.TestCase):
    def test_diff_missing_module_record_gates_clean(self) -> None:
        """Regression: the Diff-1.0.2 ``missing-module Data.Algorithm.Diff``
        campaign record must bucket as ``build-failed`` and gate clean."""
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            _write_pass_dir(rep)
            problems = driver.campaign_summary_problems(rep)
            self.assertEqual(problems, [])
            doc = json.loads(
                driver.report_urls(rep)["json"].read_text(
                    encoding="utf-8"))
            ghost = [p for p in doc["packages"]
                     if p["name"] == "w5ghostdep"][0]
            self.assertIn("Data.Algorithm.Diff", ghost["buildStatus"])
            self.assertEqual(doc["statusCounts"], {"built": 1,
                                                   "build-failed": 1})


if __name__ == "__main__":
    unittest.main()
