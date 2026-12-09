# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w261): flagship + Stackage dashboards cleanly
consume live Linux-9 receipts (``flagships_wave1.json`` /
``stackage_l0.json``) with provenance badges, canonical variant keys,
freshness age warnings, and fail-closed refusal of synthetic /
unprovenanced rows (INV-TEST-004 / INV-TEST-005).

All fixtures live in temp dirs: the repo ``docs/reports/`` tree is
never read for mutation and never written by this triad.

(+) Provenanced live rows (valid ``canonical_source_sha256``, passing
seeded canary, ``x86_64-linux`` platform, canonical variant) render a
``LIVE Linux-9`` provenance badge, appear in the JSON snapshot's
live section, and keep ``--check`` green; a fresh receipt shows no
freshness warning while a stale one (>14d) warns but still renders.

(-) Synthetic rows (hand-emitter fingerprints / ``synthetic: true``),
unprovenanced executed rows (missing/malformed SHA, canary not
``True``), non-Linux platforms, and unknown variant keys are refused:
the cell degrades to PENDING with a refusal note, the snapshot lists
the refusal, and ``--check`` fails closed (exit 1).

Regression: with no live receipt present both renderers behave exactly
as before (9 apps / 71 packages, canonical columns, deterministic
re-render, no ``live_*`` snapshot section), and a refused live row can
never resurrect a flagship target ``PASS``.
"""

from __future__ import annotations

import importlib.util
import json
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


flag = _load("render_flagship_dashboard")
stk = _load("render_stackage_dashboard")

SHA = "ab" * 32
FRESH_TS = "2026-12-09T00:00:00Z"
NOW = "2026-12-10 00:00 UTC"
STALE_TS = "2026-01-01T00:00:00Z"


def _write_repo(files: dict[str, str]) -> Path:
    tmp = Path(tempfile.mkdtemp(prefix="w261-live-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    return tmp


def _flagship_status() -> dict:
    probes = [{
        "probe": f"{name}-probe", "verdict": "pass",
        "detail": "byte-identical stdout", "compile_rc": 0, "run_rc": 0,
        "source_sha256": SHA, "stdout": "ok\n",
    } for name in flag.EXPECTED_APPS]
    apps = [{
        "name": name, "package": name, "version": "9.9",
        "kind": "live-probe", "status": "probed-pass",
        "blocker": "honest blocker", "probes": [f"{name}-probe"],
    } for name in flag.EXPECTED_APPS]
    return {"apps": apps, "probes": probes}


def _live_row(**over) -> dict:
    row = {
        "app": "cabal-install", "variant": "temurin-jar",
        "status": "PROBED", "platform": "x86_64-linux",
        "canonical_source_sha256": SHA,
        "seeded_canary_passed": True,
        "compiler_bin": "/nix/store/x-ghc/bin/ghc",
        "commit": "abc1234", "host": "linux-9",
        "timestamp": FRESH_TS,
    }
    row.update(over)
    return row


def _wave1(rows, **over) -> dict:
    doc = {"schema": "flagships-wave1-v1", "platform": "x86_64-linux",
           "timestamp": FRESH_TS, "rows": rows}
    doc.update(over)
    return doc


def _flagship_repo(wave1: dict | None) -> Path:
    files = {"docs/reports/flagship-apps-status.json":
             json.dumps(_flagship_status())}
    if wave1 is not None:
        files["docs/reports/flagships_wave1.json"] = json.dumps(wave1)
    return _write_repo(files)


def _stackage_repo(l0: dict | None):
    pkgs = [{"name": f"pkg{i:02d}", "version": "1.0", "wave": 0,
             "profile": "l0", "layer": "L0", "buildStatus": "unknown",
             "suites": []} for i in range(71)]
    files = {
        "docs/reports/stackage-914-conformance.json":
            json.dumps({"packages": pkgs}),
        "docs/reports/stackage-matrix-runs.json": json.dumps({"cells": {}}),
    }
    if l0 is not None:
        files["docs/reports/stackage_l0.json"] = json.dumps(l0)
    return _write_repo(files)


def _stk_l0_row(**over) -> dict:
    row = {
        "package": "pkg00", "variant": "stock", "status": "PASS",
        "platform": "x86_64-linux",
        "canonical_source_sha256": SHA,
        "seeded_canary_passed": True,
        "compiler_bin": "/nix/store/x-ghc/bin/ghc",
        "commit": "abc1234", "host": "linux-9",
        "timestamp": FRESH_TS,
    }
    row.update(over)
    return row


class TestPositiveLiveConsumption(unittest.TestCase):
    def test_flagship_provenanced_row_badges_and_checks_green(self):
        repo = _flagship_repo(_wave1([_live_row()]))
        try:
            _, records, _, snapshot, html_text = flag.build(
                repo, generated=NOW)
            rec = {r["name"]: r for r in records}["cabal-install"]
            tgt = {t["variant"]: t for t in rec["targets"]}["temurin-jar"]
            self.assertEqual(tgt["live_badge"], "LIVE Linux-9")
            self.assertFalse(tgt["live_refused"])
            self.assertIn("LIVE Linux-9", html_text)
            live = snapshot["live_wave1"]
            self.assertEqual(live["rows_accepted"], 1)
            self.assertEqual(live["rows_refused"], 0)
            self.assertEqual(live["refusals"], [])
            self.assertFalse(live["freshness"]["stale"])
            self.assertIsNone(live["freshness"]["warning"])
            self.assertEqual(
                flag.main(["--repo-root", str(repo), "--check"]), 0)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_stackage_provenanced_row_badges_and_checks_green(self):
        l0 = {"schema": "stackage-l0-v1", "platform": "x86_64-linux",
              "timestamp": FRESH_TS, "rows": [_stk_l0_row()]}
        repo = _stackage_repo(l0)
        try:
            _, records, _, snapshot, html_text = stk.build(
                repo, generated=NOW)
            rec = {r["name"]: r for r in records}["pkg00"]
            cell = {c["variant"]: c for c in rec["cells"]}["stock"]
            self.assertEqual(cell["live_badge"], "LIVE Linux-9")
            self.assertFalse(cell["live_refused"])
            self.assertIn("LIVE Linux-9", html_text)
            self.assertEqual(snapshot["live_l0"]["rows_accepted"], 1)
            self.assertEqual(
                stk.main(["--repo-root", str(repo), "--check"]), 0)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_stale_receipt_warns_but_renders(self):
        repo = _flagship_repo(_wave1([_live_row()], timestamp=STALE_TS))
        try:
            _, _, _, snapshot, html_text = flag.build(repo, generated=NOW)
            fresh = snapshot["live_wave1"]["freshness"]
            self.assertTrue(fresh["stale"])
            self.assertIn("STALE", fresh["warning"])
            self.assertIn("STALE", html_text)
            self.assertEqual(
                flag.main(["--repo-root", str(repo), "--check"]), 0)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_nested_provenance_and_source_sha_alias_accepted(self):
        row = _live_row()
        del row["canonical_source_sha256"], row["seeded_canary_passed"]
        row["provenance"] = {"source_sha256": SHA,
                             "seeded_canary_passed": True,
                             "provenance_mode": "canonical-hs-pipeline"}
        self.assertEqual(flag.live_row_refusals(row), [])
        self.assertEqual(flag.live_provenance_badge(row)[0],
                         "LIVE Linux-9")


class TestNegativeRefusals(unittest.TestCase):
    def _assert_flagship_refused(self, row):
        repo = _flagship_repo(_wave1([row]))
        try:
            _, records, _, snapshot, html_text = flag.build(
                repo, generated=NOW)
            rec = {r["name"]: r for r in records}["cabal-install"]
            tgt = {t["variant"]: t
                   for t in rec["targets"]}.get(row.get("variant"),
                                                rec["targets"][0])
            # Refused executed claims never render as executed data.
            self.assertTrue(tgt["live_refused"])
            self.assertEqual(tgt["status"], "PENDING")
            self.assertEqual(tgt["samples"], [])
            self.assertGreaterEqual(
                len(snapshot["live_wave1"]["refusals"]), 1)
            self.assertNotIn("LIVE Linux-9", html_text)
            self.assertEqual(
                flag.main(["--repo-root", str(repo), "--check"]), 1)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_synthetic_marker_row_refused(self):
        self._assert_flagship_refused(
            _live_row(benchmark="WasmGcLiveWasiEmitter"))

    def test_synthetic_flag_row_refused(self):
        self._assert_flagship_refused(_live_row(synthetic=True))

    def test_unprovenanced_missing_sha_refused(self):
        row = _live_row()
        del row["canonical_source_sha256"]
        self._assert_flagship_refused(row)

    def test_malformed_sha_refused(self):
        self._assert_flagship_refused(
            _live_row(canonical_source_sha256="not-a-sha"))

    def test_failing_canary_refused(self):
        self._assert_flagship_refused(_live_row(seeded_canary_passed=False))

    def test_non_linux_platform_refused(self):
        self._assert_flagship_refused(
            _live_row(platform="aarch64-darwin"))

    def test_unknown_variant_refused_and_never_pass(self):
        row = _live_row(variant="bogus-variant", status="PASS")
        refusals = flag.live_row_refusals(row)
        self.assertTrue(any("variant" in r for r in refusals))
        repo = _flagship_repo(_wave1([row]))
        try:
            _, records, summary, snapshot, _ = flag.build(
                repo, generated=NOW)
            self.assertEqual(summary["target_pass"], 0)
            for rec in records:
                for tgt in rec["targets"]:
                    self.assertNotEqual(tgt["status"], "PASS")
            self.assertGreaterEqual(
                len(snapshot["live_wave1"]["refusals"]), 1)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_stackage_unprovenanced_row_refused(self):
        row = _stk_l0_row()
        del row["canonical_source_sha256"]
        l0 = {"platform": "x86_64-linux", "timestamp": FRESH_TS,
              "rows": [row]}
        repo = _stackage_repo(l0)
        try:
            _, records, _, snapshot, _ = stk.build(repo, generated=NOW)
            rec = {r["name"]: r for r in records}["pkg00"]
            cell = {c["variant"]: c for c in rec["cells"]}["stock"]
            self.assertTrue(cell["live_refused"])
            self.assertEqual(cell["status"], "PENDING")
            self.assertGreaterEqual(
                len(snapshot["live_l0"]["refusals"]), 1)
            self.assertEqual(
                stk.main(["--repo-root", str(repo), "--check"]), 1)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_receipt_level_synthetic_payload_refused(self):
        doc = _wave1([_live_row()], note="LlvmPhaseBExpandedCorpus")
        problems = flag.validate_live_receipt(doc)
        self.assertTrue(any("synthetic" in p.lower() for p in problems))


class TestRegressionNoLiveReceipt(unittest.TestCase):
    def test_flagship_without_wave1_unchanged(self):
        repo = _flagship_repo(None)
        try:
            _, records, summary, snapshot, html_text = flag.build(
                repo, generated=NOW)
            self.assertNotIn("live_wave1", snapshot)
            self.assertEqual([r["name"] for r in records],
                             list(flag.EXPECTED_APPS))
            self.assertEqual(flag.check_outputs(html_text, snapshot,
                                                records), [])
            again = flag.build(repo, generated=NOW)[4]
            self.assertEqual(again, html_text)
            self.assertEqual(
                flag.main(["--repo-root", str(repo), "--check"]), 0)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_stackage_without_l0_unchanged(self):
        repo = _stackage_repo(None)
        try:
            _, records, _, snapshot, html_text = stk.build(
                repo, generated=NOW)
            self.assertNotIn("live_l0", snapshot)
            self.assertEqual(len(records), 71)
            self.assertEqual(stk.check_outputs(html_text, snapshot,
                                               records), [])
            self.assertEqual(
                stk.main(["--repo-root", str(repo), "--check"]), 0)
        finally:
            shutil.rmtree(repo, ignore_errors=True)

    def test_unknown_age_receipt_warns(self):
        doc = _wave1([_live_row()])
        del doc["timestamp"]
        fresh = flag.live_freshness(doc, generated=NOW)
        self.assertIsNone(fresh["age_seconds"])
        self.assertIn("UNKNOWN AGE", fresh["warning"])


if __name__ == "__main__":
    unittest.main()
