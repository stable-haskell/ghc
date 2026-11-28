#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Stackage pixel-report triad for scripts/render_stackage_pixel_report.py.

Covers the deterministic Stackage 9.14 pixel-facet renderer that
normalizes ``stackage-914-conformance.json`` and projects Wave-5/Wave-6
differential results into a JSON/SVG/HTML summary (INV-TEST-004
same-source provenance, fail-closed on missing/malformed inputs or
unverified claims):

- regression: the committed campaign report renders deterministically
  (two renders agree byte-for-byte) with one pixel per suite x target
  (45 suites x 3 targets = 135 cells) and recomputed summary counts;
- positive (+): valid boundary and real-corpus inputs render the right
  buckets -- a minimal ``pass-exact`` suite lands green, divergences
  with reproducers land red, Wave-6 and Wave-5B overlays project their
  extra cells, and ``check`` exits 0;
- negative (-): corrupt, missing, or adversarial inputs are refused
  deterministically -- absent files, malformed JSON, missing provenance
  keys, wrong snapshots, unknown/``pending``/``timeout`` verdicts,
  unverified pass claims (non-zero exits), short ``buildKey``/``testKey``
  bindings, reproducer-less divergences, and corrupt wave overlays all
  exit non-zero (or raise) and write no output (never a crash, never a
  silent green).
"""

from __future__ import annotations

import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import render_stackage_pixel_report as pxr

COMMITTED = ROOT / "docs" / "reports" / "stackage-914-conformance.json"

PASS_KEY = "59a8deb599ab84726a86e388d240d7783bc424938f94a18764332672b2ab853d"
TEST_KEY = "162772e10ff378130d6546845dc37a9c70d1a57a54338075130b0e18394d7126"


def _suite(package="p", suite="s", verdict="pass-exact",
           graal_verdict="pass-exact", native_exit=0, target_exit=0,
           graal_exit=0, repro="", origin="driver"):
    return {
        "package": "%s-1.0" % package,
        "suite": suite,
        "origin": origin,
        "suiteType": "exitcode-stdio-1.0",
        "profile": "pure",
        "nativeExit": native_exit,
        "targetExit": target_exit,
        "verdict": verdict,
        "detail": "",
        "graalExit": graal_exit,
        "graalVerdict": graal_verdict,
        "graalDetail": "",
        "repro": repro,
        "buildKey": PASS_KEY,
        "testKey": TEST_KEY,
    }


def _doc(suites, **over):
    packages = [{
        "name": "p",
        "version": "1.0",
        "profile": "pure",
        "wave": 2,
        "buildStatus": "built",
        "suites": suites,
    }]
    doc = {
        "snapshot": "stackage-914",
        "upstream": "nightly-2026-11-22",
        "compiler": "ghc-9.12.4",
        "targetId": "native-oracle-9.14+jvm-temurin-25+jvm-graalvm-25",
        "artifactAbi": "artifact-abi-v5",
        "seedConfig": "seed-42",
        "graalStatus": "available",
        "cacheHits": 1,
        "cacheMisses": 2,
        "packageCount": 1,
        "packages": packages,
    }
    doc.update(over)
    return doc


def _write_conformance(tmp: Path, doc: dict, name="conf.json") -> Path:
    path = tmp / name
    path.write_text(json.dumps(doc), encoding="utf-8")
    return path


def _w6_suite(path: Path, package="w6-pure", suite="hello",
              classification="pass", native_rc=0, target_rc=0,
              reproducer="", timed_out=False):
    doc = {
        "package": package,
        "suite": suite,
        "native_rc": native_rc,
        "target_rc": target_rc,
        "pass_count": 1,
        "fail_count": 0,
        "stdout_hash": hashlib.sha256(b"w6").hexdigest(),
        "classification": classification,
        "timed_out": timed_out,
        "reproducer": reproducer,
        "source_sha256": hashlib.sha256(b"source").hexdigest(),
        "origin": "probe",
    }
    (path / ("%s-%s.suite.json" % (package, suite))).write_text(
        json.dumps(doc), encoding="utf-8")


def _w6_wave(path: Path, suites: list[str], counts: dict):
    (path / "w6-wave.json").write_text(json.dumps({
        "snapshot": "stackage-914",
        "wave": 6,
        "seed": "42",
        "suites": sorted(suites),
        "counts": counts,
        "problems": [],
    }), encoding="utf-8")


class Regression(unittest.TestCase):
    """Regression: the committed campaign renders deterministically."""

    def test_committed_report_renders_135_cells(self) -> None:
        report = pxr.build_report(COMMITTED, None, None)
        self.assertEqual(report["schema"], 1)
        self.assertEqual(len(report["cells"]), 135)
        self.assertEqual(report["summary"]["suites"], 45)
        for target in ("native-ghc914", "jvm-temurin25",
                       "jvm-graalvm25"):
            self.assertEqual(
                report["summary"]["targets"][target], 45,
                "pixel facet carries every suite on %s" % target)

    def test_committed_render_is_byte_deterministic(self) -> None:
        first = pxr.build_report(COMMITTED, None, None)
        second = pxr.build_report(COMMITTED, None, None)
        self.assertEqual(
            json.dumps(first, sort_keys=True),
            json.dumps(second, sort_keys=True))
        self.assertEqual(pxr.render_svg(first), pxr.render_svg(second))
        svg = pxr.render_svg(first)
        self.assertEqual(
            pxr.render_html(first, svg), pxr.render_html(second, svg))

    def test_summary_counts_recompute_from_cells(self) -> None:
        report = pxr.build_report(COMMITTED, None, None)
        by_bucket: dict[str, int] = {}
        for cell in report["cells"]:
            by_bucket[cell["bucket"]] = by_bucket.get(cell["bucket"], 0) + 1
        self.assertEqual(dict(report["summary"]["buckets"]), by_bucket)
        temurin = sum(
            1 for c in report["cells"]
            if c["target"] == "jvm-temurin25"
            and c["verdict"] in ("pass-exact", "pass-normalized"))
        self.assertEqual(report["summary"]["temurinPassed"], temurin)
        self.assertGreaterEqual(temurin, 12)
        total = (report["summary"]["temurinPassed"]
                 + report["summary"]["graalPassed"])
        self.assertGreaterEqual(total, 24)

    def test_committed_cli_check_passes(self) -> None:
        self.assertEqual(
            pxr.main(["check", "--conformance", str(COMMITTED)]), 0)


class Positive(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus inputs render truly."""

    def test_minimal_pass_suite_is_green_on_all_targets(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = _write_conformance(
                Path(tmp), _doc([_suite()]))
            report = pxr.build_report(path, None, None)
            buckets = {(c["target"], c["bucket"]) for c in report["cells"]}
            self.assertEqual(
                buckets,
                {("native-ghc914", "pass"),
                 ("jvm-temurin25", "pass"),
                 ("jvm-graalvm25", "pass")})

    def test_boundary_verdicts_bucket_honestly(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = _write_conformance(Path(tmp), _doc([
                _suite(suite="parity",
                       verdict="compile-failure:missing-deps:QuickCheck",
                       graal_verdict="compile-failure:missing-deps:QuickCheck",
                       native_exit=None, target_exit=None, graal_exit=None),
                _suite(suite="parity2", verdict="test-failure-parity",
                       graal_verdict="test-failure-parity",
                       native_exit=1, target_exit=1, graal_exit=1),
                _suite(suite="div", verdict="semantic-mismatch:native-exit=0"
                       " target-exit=3", native_exit=0, target_exit=3,
                       graal_exit=3,
                       graal_verdict="semantic-mismatch:native-exit=0"
                       " target-exit=3",
                       repro="native driver; jvm-temurin25 driver"),
            ]))
            report = pxr.build_report(path, None, None)
            by_suite = {(c["suite"], c["target"]): c["bucket"]
                        for c in report["cells"]}
            self.assertEqual(
                by_suite[("parity", "jvm-temurin25")], "blocked")
            self.assertEqual(
                by_suite[("parity", "native-ghc914")], "not-built")
            self.assertEqual(
                by_suite[("parity2", "jvm-temurin25")], "parity")
            self.assertEqual(
                by_suite[("div", "jvm-temurin25")], "mismatch")

    def test_real_corpus_render_writes_json_svg_html(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            code = pxr.main(["render", "--conformance", str(COMMITTED),
                             "--out-dir", str(out)])
            self.assertEqual(code, 0)
            for name in ("stackage-pixel-report.json",
                         "stackage-pixel-report.svg",
                         "stackage-pixel-report.html"):
                self.assertTrue((out / name).is_file(), name)
            blob = json.loads((out / "stackage-pixel-report.json")
                              .read_text(encoding="utf-8"))
            self.assertEqual(len(blob["cells"]), 135)
            svg = (out / "stackage-pixel-report.svg").read_text(
                encoding="utf-8")
            self.assertIn("<svg", svg)
            self.assertIn("#22c55e", svg)
            page = (out / "stackage-pixel-report.html").read_text(
                encoding="utf-8")
            self.assertIn("INV-TEST-004", page)

    def test_wave6_overlay_projects_probe_cells(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            wave = root / "wave"
            wave.mkdir()
            _w6_suite(wave)
            _w6_wave(wave, ["w6-pure:hello"], {"pass": 1})
            conf = _write_conformance(root, _doc([_suite()]))
            report = pxr.build_report(conf, wave, None)
            wave_cells = [c for c in report["cells"]
                          if c["target"].startswith("wave6-")]
            self.assertEqual(len(wave_cells), 2)
            self.assertTrue(all(c["verdict"] == "w6-pass"
                                for c in wave_cells))
            self.assertTrue(all(c["bucket"] == "pass"
                                for c in wave_cells))
            self.assertEqual(report["provenance"]["waves"][0]["wave"], 6)

    def test_wave5_overlay_projects_rollup_cells(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            rollup = root / "pixel-matrix-wave5b.json"
            rollup.write_text(json.dumps({
                "wave": "5B",
                "cells": [{
                    "package": "text",
                    "suite": "wave5b-probe",
                    "target": "jvm-temurin25",
                    "verdict": "pass-exact",
                }],
            }), encoding="utf-8")
            conf = _write_conformance(root, _doc([_suite()]))
            report = pxr.build_report(conf, None, rollup)
            extra = [c for c in report["cells"]
                     if c["origin"] == "wave5b-probe"]
            self.assertEqual(len(extra), 1)
            self.assertEqual(extra[0]["bucket"], "pass")


class Negative(unittest.TestCase):
    """Negative (-): corrupt, missing, or adversarial inputs fail closed."""

    def _refused(self, doc=None, raw=None, wave=None, wave5=None) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            conf = root / "conf.json"
            if raw is not None:
                conf.write_text(raw, encoding="utf-8")
            elif doc is not None:
                conf.write_text(json.dumps(doc), encoding="utf-8")
            out = root / "out"
            with self.assertRaises(pxr.PixelError):
                pxr.build_report(conf, wave, wave5)
            self.assertEqual(
                pxr.main(["check", "--conformance", str(conf)]), 1)
            self.assertFalse(out.exists(), "refused render writes no output")

    def test_missing_file_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "nope.json"
            with self.assertRaises(pxr.PixelError):
                pxr.build_report(missing, None, None)
            self.assertEqual(
                pxr.main(["check", "--conformance", str(missing)]), 1)

    def test_malformed_json_is_refused(self) -> None:
        self._refused(raw="{nope")

    def test_missing_provenance_key_is_refused(self) -> None:
        doc = _doc([_suite()])
        del doc["seedConfig"]
        self._refused(doc=doc)

    def test_wrong_snapshot_is_refused(self) -> None:
        self._refused(doc=_doc([_suite()], snapshot="stackage-915"))

    def test_empty_provenance_is_refused(self) -> None:
        self._refused(doc=_doc([_suite()], upstream=""))

    def test_package_count_mismatch_is_refused(self) -> None:
        self._refused(doc=_doc([_suite()], packageCount=7))

    def test_unknown_verdict_is_refused(self) -> None:
        self._refused(doc=_doc([_suite(verdict="pending")]))

    def test_timeout_verdict_is_never_rendered(self) -> None:
        self._refused(doc=_doc([_suite(verdict="timeout")]))

    def test_unverified_temurin_pass_claim_is_refused(self) -> None:
        self._refused(doc=_doc([_suite(verdict="pass-exact",
                                        native_exit=0, target_exit=3)]))

    def test_unverified_graal_pass_claim_is_refused(self) -> None:
        self._refused(doc=_doc([_suite(graal_verdict="pass-normalized",
                                        native_exit=0, graal_exit=4)]))

    def test_short_build_key_binding_is_refused(self) -> None:
        suite = _suite()
        suite["buildKey"] = "deadbeef"
        self._refused(doc=_doc([suite]))

    def test_missing_test_key_binding_is_refused(self) -> None:
        suite = _suite()
        del suite["testKey"]
        self._refused(doc=_doc([suite]))

    def test_divergence_without_reproducer_is_refused(self) -> None:
        self._refused(doc=_doc([_suite(
            verdict="semantic-mismatch:native-exit=0 target-exit=3",
            native_exit=0, target_exit=3, graal_exit=3,
            graal_verdict="semantic-mismatch:native-exit=0 target-exit=3",
            repro="")]))
    def test_non_exitcode_suite_type_is_refused(self) -> None:
        suite = _suite()
        suite["suiteType"] = "exitcode-stdio-2.0"
        self._refused(doc=_doc([suite]))

    def test_unknown_bucket_raises(self) -> None:
        with self.assertRaises(pxr.PixelError):
            pxr.bucket_of("magical-verdict")

    def test_corrupt_wave6_overlay_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            wave = root / "wave"
            wave.mkdir()
            _w6_suite(wave, classification="bogus-bucket")
            _w6_wave(wave, ["w6-pure:hello"], {"bogus-bucket": 1})
            conf = _write_conformance(root, _doc([_suite()]))
            with self.assertRaises(pxr.PixelError):
                pxr.build_report(conf, wave, None)

    def test_wave6_divergence_without_reproducer_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            wave = root / "wave"
            wave.mkdir()
            _w6_suite(wave, classification="output-diff",
                      native_rc=0, target_rc=1, reproducer="")
            _w6_wave(wave, ["w6-pure:hello"], {"output-diff": 1})
            conf = _write_conformance(root, _doc([_suite()]))
            with self.assertRaises(pxr.PixelError):
                pxr.build_report(conf, wave, None)

    def test_wave6_tampered_counts_are_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            wave = root / "wave"
            wave.mkdir()
            _w6_suite(wave)
            _w6_wave(wave, ["w6-pure:hello"], {"pass": 99})
            conf = _write_conformance(root, _doc([_suite()]))
            with self.assertRaises(pxr.PixelError):
                pxr.build_report(conf, wave, None)

    def test_adversarial_wave5_target_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            rollup = root / "pixel-matrix-wave5b.json"
            rollup.write_text(json.dumps({
                "wave": "5B",
                "cells": [{
                    "package": "text",
                    "suite": "wave5b-probe",
                    "target": "jvm-evil",
                    "verdict": "pass-exact",
                }],
            }), encoding="utf-8")
            conf = _write_conformance(root, _doc([_suite()]))
            with self.assertRaises(pxr.PixelError):
                pxr.build_report(conf, None, rollup)


if __name__ == "__main__":
    unittest.main()
