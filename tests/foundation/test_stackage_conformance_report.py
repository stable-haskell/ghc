#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Stackage 9.14 conformance campaign reports: committed results stay honest.

The differential campaign (``native-hs/stackage-conformance/``,
``ghc-stackage-conformance run-all`` over the real Stackage Nightly snapshot
and live Hackage sdists) writes ``docs/reports/stackage-914-conformance.json``,
``docs/reports/STACKAGE-914-CONFORMANCE.md`` and the 2D pixel-matrix facet
(``docs/reports/stackage-914-pixel-matrix.json`` /
``docs/reports/stackage-914-pixel-matrix.png``). This suite pins the
load-bearing properties independently, mirroring the campaign checker's
(``stackage-conformance-check``) thresholds exactly -- never weakening them:

- All four report artifacts exist and are non-empty; the PNG carries a valid
  signature and trailer.
- The JSON names the ``stackage-914`` snapshot, carries the upstream Nightly
  and compiler, and holds at least 20 package records.
- At least 20 suite verdicts are present, every Temurin and GraalVM verdict
  is in the allowed taxonomy (no ``pending``, no ``timeout``, no native-side
  semantic mismatch), at least 20 native legs passed, Temurin holds the
  Wave-1 bar (>= 12 differential-parity legs), GraalVM clears a live-leg
  majority (>= 6), and both targets together clear >= 24
  (``pass-exact``/``pass-normalized``).
- All 25 tier packages (the Wave-1 twenty plus Diff, directory,
  regex-base, regex-tdfa, text) are present with profiles.
- The Markdown carries the campaign title, native-leg summary, per-target
  Temurin/GraalVM summaries, CAS cache accounting, per-target results
  table, divergence reproducer section, and the ``run-all`` command.
- The pixel facet holds at least 60 cells (three targets per suite:
  native-ghc914, jvm-temurin25, jvm-graalvm25).
- The pinned snapshots (``nix/stackage-914-snapshot.json`` /
  ``nix/stackage-914-snapshot.nix``) cover 2000+ Nightly packages with
  sdist hashes for the tier set.
"""

from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPORTS = ROOT / "docs" / "reports"
REPORT_JSON = REPORTS / "stackage-914-conformance.json"
REPORT_MD = REPORTS / "STACKAGE-914-CONFORMANCE.md"
PIXEL_JSON = REPORTS / "stackage-914-pixel-matrix.json"
PIXEL_PNG = REPORTS / "stackage-914-pixel-matrix.png"
SNAP_JSON = ROOT / "nix" / "stackage-914-snapshot.json"
SNAP_NIX = ROOT / "nix" / "stackage-914-snapshot.nix"

TIER_PACKAGES = [
    "filepath",
    "os-string",
    "pretty",
    "xhtml",
    "stm",
    "exceptions",
    "parsec",
    "transformers",
    "mtl",
    "array",
    "deepseq",
    "containers",
    "bytestring",
    "binary",
    "time",
    "tar",
    "base16-bytestring",
    "base64-bytestring",
    "edit-distance",
    "zlib",
    "Diff",
    "directory",
    "regex-base",
    "regex-tdfa",
    "text",
]

ALLOWED_VERDICTS = {
    "pass-exact",
    "pass-normalized",
    "test-failure-parity",
    "timeout",
    "compile-failure:target-backend-unavailable",
    "compile-failure:graal-backend-unavailable",
    # Native compile failures carry no detail suffix; admitted exactly as
    # the campaign checker does (StackageConformanceCheck.hs testCampaign).
    "compile-failure:ghc-compile-failure",
}

ALLOWED_SUBSTRINGS = (
    "missing-deps",
    "build-failed",
    "unpack",
    "hash-mismatch",
    "no-cabal",
    "cabal-parse",
    "driver-compile",
    "semantic-mismatch:driver",
)

# Prefix rules mirror stackage-conformance-check's isPrefixOf gate exactly:
# verdicts for explicitly-skipped JVM legs (unsupported native code, missing
# frontend docs, JVM compile failures) behind the compile-failure bucket,
# plus honestly-reported target divergences (native-exit/target-exit pairs
# are real differential signal per INV-TEST-001..003, never skipped).
# Both JVM backends share the jvm- bucket namespace; graalvm- buckets are
# admitted for future backend-specific failures.
ALLOWED_PREFIXES = (
    "compile-failure:jvm-",
    "compile-failure:graalvm-",
    "semantic-mismatch:native-exit=",
)

PNG_SIGNATURE = bytes([137, 80, 78, 71, 13, 10, 26, 10])
PNG_IEND = bytes([0, 0, 0, 0, 73, 69, 78, 68, 174, 66, 96, 130])


def _load_json(path: Path) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


def _verdict_allowed(verdict: str) -> bool:
    return (
        verdict in ALLOWED_VERDICTS
        or any(sub in verdict for sub in ALLOWED_SUBSTRINGS)
        or verdict.startswith(ALLOWED_PREFIXES)
    )


class StackageConformanceReportFiles(unittest.TestCase):
    def test_artifacts_exist_and_nonempty(self) -> None:
        for path in (REPORT_JSON, REPORT_MD, PIXEL_JSON, PIXEL_PNG):
            self.assertTrue(path.is_file(), f"missing artifact {path}")
            self.assertGreater(path.stat().st_size, 0, f"empty artifact {path}")

    def test_pixel_png_integrity(self) -> None:
        raw = PIXEL_PNG.read_bytes()
        self.assertTrue(raw.startswith(PNG_SIGNATURE), "png signature")
        self.assertTrue(raw.endswith(PNG_IEND), "png trailer")
        self.assertIn(b"IHDR", raw, "png header chunk")


class StackageConformanceReportContent(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.report = _load_json(REPORT_JSON)
        cls.suites = [
            suite
            for package in cls.report["packages"]
            for suite in package["suites"]
        ]

    def test_snapshot_identity(self) -> None:
        self.assertEqual(self.report.get("snapshot"), "stackage-914")
        self.assertTrue(self.report.get("upstream"), "upstream recorded")
        self.assertTrue(self.report.get("compiler"), "compiler recorded")
        self.assertGreaterEqual(len(self.report["packages"]), 20)

    def test_suite_count_and_verdict_taxonomy(self) -> None:
        self.assertGreaterEqual(len(self.suites), 20)
        for suite in self.suites:
            for key in ("verdict", "graalVerdict"):
                self.assertIn(key, suite, f"dual-target key {key}")
                verdict = suite[key]
                self.assertTrue(
                    _verdict_allowed(verdict), f"verdict allowed: {verdict}"
                )
                self.assertFalse(
                    verdict.startswith("semantic-mismatch:native")
                    and not verdict.startswith("semantic-mismatch:native-exit="),
                    f"no native semantic mismatch: {verdict}",
                )
                self.assertNotEqual(verdict, "pending", "no pending")
                self.assertNotEqual(verdict, "timeout", "no timeouts")

    def test_native_legs_passed(self) -> None:
        native_passes = sum(
            1 for suite in self.suites if suite.get("nativeExit") == 0
        )
        self.assertGreaterEqual(native_passes, 20)

    def test_jvm_differential_parity(self) -> None:
        # Mirrors stackage-conformance-check's "jvm differential parity
        # legs >=12" gate exactly: suites whose native and JVM legs both
        # executed and agreed byte-for-byte or up to normalization.
        # Covers the from-source JVM emission of pretty/parsec (no
        # pre-emitted docs) and the stored-links classpath for
        # bytestring-family foreign workers: 9 before, >=13 after.
        temurin_passes = sum(
            1
            for suite in self.suites
            if suite.get("verdict") in ("pass-exact", "pass-normalized")
        )
        self.assertGreaterEqual(temurin_passes, 12)
        graal_passes = sum(
            1
            for suite in self.suites
            if suite.get("graalVerdict") in ("pass-exact", "pass-normalized")
        )
        self.assertGreaterEqual(graal_passes, 6)
        self.assertGreaterEqual(temurin_passes + graal_passes, 24)

    def test_cache_accounting_present(self) -> None:
        self.assertIn("cacheHits", self.report, "cache hits key")
        self.assertIn("cacheMisses", self.report, "cache misses key")
        self.assertGreaterEqual(self.report["cacheHits"], 0)
        self.assertGreaterEqual(self.report["cacheMisses"], 0)
        self.assertGreater(
            self.report["cacheHits"] + self.report["cacheMisses"], 0
        )

    def test_reproducers_honest(self) -> None:
        for suite in self.suites:
            self.assertIn("repro", suite, "repro key")
            diverged = suite.get("verdict", "").startswith(
                "semantic-mismatch:"
            ) or suite.get("graalVerdict", "").startswith("semantic-mismatch:")
            if diverged:
                self.assertTrue(suite["repro"], "diverged suite has repro")

    def test_tier_packages_present(self) -> None:
        names = {package["name"] for package in self.report["packages"]}
        for tier in TIER_PACKAGES:
            self.assertIn(tier, names, f"tier package {tier}")

    def test_profiles_present(self) -> None:
        profiles = [
            package["profile"]
            for package in self.report["packages"]
            if package.get("profile")
        ]
        self.assertGreaterEqual(len(profiles), 20)


class StackageConformanceReportMarkdown(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.text = REPORT_MD.read_text(encoding="utf-8")

    def test_title_and_summary(self) -> None:
        self.assertTrue(
            self.text.startswith("# Stackage 9.14 Conformance Campaign"),
            "md title",
        )
        self.assertIn("Native legs passed:", self.text, "md native summary")
        self.assertIn("Temurin 25 legs passed:", self.text, "md temurin summary")
        self.assertIn("GraalVM 25 legs passed:", self.text, "md graal summary")
        self.assertIn("CAS cache:", self.text, "md cache summary")

    def test_table_and_repro(self) -> None:
        self.assertIn(
            "| package | version | profile | wave | build | suite | origin | verdict |",
            self.text,
            "md table header",
        )
        self.assertIn(
            "| package | suite | native | jvm-temurin25 | jvm-graalvm25 |",
            self.text,
            "md per-target table",
        )
        self.assertIn(
            "## Divergence reproducers", self.text, "md reproducer section"
        )
        self.assertIn(
            "ghc-stackage-conformance run-all", self.text, "md repro command"
        )


class StackageConformancePixelFacet(unittest.TestCase):
    def test_cells(self) -> None:
        doc = _load_json(PIXEL_JSON)
        self.assertIn("cells", doc, "pixel cells key")
        self.assertGreaterEqual(len(doc["cells"]), 60, "pixel cells >= 60")

    def test_stratified_targets(self) -> None:
        doc = _load_json(PIXEL_JSON)
        targets = [cell["target"] for cell in doc["cells"]]
        for target in ("native-ghc914", "jvm-temurin25", "jvm-graalvm25"):
            self.assertGreaterEqual(
                targets.count(target), 20, f"pixel facet {target}"
            )


class StackageSnapshotPins(unittest.TestCase):
    def test_snapshot_shape(self) -> None:
        snap = _load_json(SNAP_JSON)
        self.assertEqual(snap.get("name"), "stackage-914")
        self.assertGreaterEqual(len(snap["packages"]), 2000)

    def test_tier_pins_present(self) -> None:
        snap = _load_json(SNAP_JSON)
        names = {entry["name"] for entry in snap["packages"]}
        for tier in TIER_PACKAGES:
            self.assertIn(tier, names, f"snapshot tier {tier}")

    def test_nix_pins(self) -> None:
        text = SNAP_NIX.read_text(encoding="utf-8")
        self.assertIn("Apache-2.0", text, "nix spdx")
        self.assertIn("fetchurl", text, "nix fetchurl")
        for key in (
            "filepath-1.5.4.0",
            "os-string-2.0.8",
            "pretty-1.1.3.6",
            "stm-2.5.3.1",
            "tar-0.7.2.0",
            "zlib-0.7.1.1",
            "Diff-1.0.2",
            "directory-1.3.10.0",
            "regex-base-0.94.0.3",
            "regex-tdfa-1.3.2.7",
            "text-2.1.3",
        ):
            self.assertIn(key, text, f"nix pins {key}")


if __name__ == "__main__":
    unittest.main()
