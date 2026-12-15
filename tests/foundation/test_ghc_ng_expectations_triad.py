# SPDX-License-Identifier: Apache-2.0
"""ADR 0034 is additive. Regrading a run is never a side effect."""
import hashlib
import json
from pathlib import Path
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import testsuite_pixel_matrix as pixel

CATALOG = ROOT / "docs/testing/testsuite-catalog.json"
OVERLAY = ROOT / "docs/testing/ghc-ng-expectations.json"
SIZE = "perf/size:size_hello_obj"
LIB = "perf/size:array_dir"


class ArtifactExpectations(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.store = Path(tmp.name) / "runs.json"
        self.spec = json.loads(OVERLAY.read_bytes())
        self.run = dict(target="temurin-jar", way="normal", commit="0" * 40,
                        outcomes={SIZE: "FAIL:COMPILE", LIB: "PASS",
                                  "lib/base:executablePath": "FAIL",
                                  "ffi/should_run:ffi020": "FAIL"})
        self.data = dict(schema=1, catalog_sha256=self.spec["catalog_sha256"], runs=[self.run])

    def report(self):
        self.store.write_text(json.dumps(self.data))
        before = self.store.read_bytes()
        result = pixel.artifact_report(CATALOG, self.store, self.run["target"],
                                       self.run["way"], self.run["commit"])
        self.assertEqual(self.store.read_bytes(), before)
        return {e["id"]: e for e in result["entries"]}

    def test_regression_preserve_failure_pass_and_absence(self):
        rows = self.report()
        self.assertEqual(rows[SIZE]["upstream"], "FAIL:COMPILE")
        self.assertEqual(rows[SIZE]["artifact_contract"], "module-jar")
        self.assertEqual(rows[LIB]["upstream"], "PASS")
        self.assertIsNone(rows["perf/size:array_so"]["upstream"])
        self.assertNotIn("ffi/should_run:ffi020", rows)
        # Audit 2026-12-15: executablePath is RTS behaviour, never exempted.
        self.assertNotIn("lib/base:executablePath", rows)
        self.assertFalse(any("pass" in row for row in rows.values()))

    def test_positive_exact_catalog_and_jvm_variants(self):
        self.assertEqual(self.spec["catalog_sha256"], hashlib.sha256(CATALOG.read_bytes()).hexdigest())
        for self.run["target"] in ("temurin-jar", "graal-jar"):
            rows = self.report()
            self.assertEqual(len(rows), 70)
            self.assertEqual(sum(v["artifact_contract"] == "package-archive"
                                 for v in rows.values()), 64)
            self.assertEqual(rows["perf/size:libdir"]["artifact_contract"], "boot-archive")
            pkg = [i for i, v in rows.items() if v["artifact_contract"] == "package-archive"]
            self.assertEqual(sum(i.endswith("_dir") for i in pkg), 32)
            self.assertEqual(sum(i.endswith("_so") for i in pkg), 32)
            for stem in ("size_hello_artifact", "size_hello_unicode"):
                self.assertEqual(rows["perf/size:" + stem]["artifact_contract"], "executable-jar")
                self.assertEqual(rows["perf/size:" + stem + "_gzip"]["artifact_contract"], "gzip-jar")

    def test_negative_reject_regrading_out_of_scope_or_incomplete_overlay(self):
        for replacement in ("ffi/should_run:ffi020", "perf/size:*", LIB, "perf/size:libdir", None,
                            "lib/base:executablePath", "driver:libdir", "driver:T15396"):
            spec = json.loads(OVERLAY.read_bytes())
            spec["contracts"]["module-jar"] = [] if replacement is None else [replacement]
            self.store.write_text(json.dumps(spec))
            with self.subTest(replacement=replacement), self.assertRaises(ValueError):
                pixel.artifact_contracts(CATALOG, self.store)
        self.store.write_text(OVERLAY.read_text().replace('"schema": 1', '"schema": 0, "schema": 1'))
        with self.assertRaisesRegex(ValueError, "duplicate"):
            pixel.artifact_contracts(CATALOG, self.store)

    def test_negative_no_unrelated_targets_mixed_revisions_or_ambiguous_runs(self):
        for target, way in (("stock", "normal"), ("ghc-ng-ncg", "normal"), ("temurin-jar", "O2")):
            self.run.update(target=target, way=way)
            with self.assertRaises(ValueError):
                self.report()
        self.run.update(target="temurin-jar", way="normal")
        self.data["runs"].append(self.run)
        with self.assertRaises(ValueError):
            self.report()
        self.data["runs"].pop()
        self.data["catalog_sha256"] = "0" * 64
        with self.assertRaises(ValueError):
            self.report()
