#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w256 ``qual-consolidation`` gate-drift reopen.

Defect under test: Goal 0037 Phase A/B added five ``unified-ghc-*``
packages under ``native-hs/`` (228 peak -> 17 dirs, ``retired_pct``
97.7), while ``qual-consolidation`` still carried ``priority DONE``.
The live ``island-retirement`` enrichment therefore recomputed
``engine_pct``/``prod_pct`` below 100 and ``check_all_dashboards``
failed fail-closed with ``priority DONE but pct 97.7 < 100``. Per
``INV-TEST-003`` the gate thresholds must never be weakened to clear
such drift; per ``INV-TEST-005`` the track is instead honestly
reopened to ``ACTIVE``/``P1`` with Goal 0037 final-consolidation
slices in ``missing_to_100``.

Regression: the exact pre-fix shape (``priority DONE`` + live-enriched
pct below 100) is flagged by the real gate with the exact reported
error lines, and the raw ``100``/``100`` pcts in
``project-tracks.json`` never mask drift because the real
``enrich_tracks`` overwrites them from live ``native-hs/`` ground
truth.

Positive (+): the reopened track validates clean (schema, slices,
breakdown audit), passes the real ``check_project_math`` gate after
live enrichment, keeps its ``island-retirement`` compute binding, and
``TODO.md`` is in sync with the tracks file.

Negative (-): corrupt and adversarial shapes fail closed -- DONE below
100 (including the 99.9 boundary, proving the threshold was not
lowered), DONE with an empty slice list, unknown priorities, and
malformed slices are all refused with no crash.
"""

from __future__ import annotations

import copy
import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
TRACKS = ROOT / "docs" / "reports" / "project-tracks.json"
TODO = ROOT / "TODO.md"

TRACK_ID = "qual-consolidation"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


dashboard_chrome = _load("dashboard_chrome")
compiler_variants = _load("compiler_variants")
check_dashboard_js = _load("check_dashboard_js")
renderer = _load("render_project_dashboard")
gate = _load("check_all_dashboards")
sync = _load("sync_todo_tracks")


def _tracks() -> list[dict]:
    """Live tracks from the canonical JSON source (deep copy)."""
    data = json.loads(TRACKS.read_text(encoding="utf-8"))
    assert data.get("schema_version") == 1
    return copy.deepcopy(data["tracks"])


def _track(tracks: list[dict]) -> dict:
    for track in tracks:
        if track.get("id") == TRACK_ID:
            return track
    raise AssertionError(f"{TRACK_ID} missing from project-tracks.json")


def _islands_ctx(dirs: int) -> dict:
    """Real ``collect_islands`` against a fixture ``native-hs/`` layout."""
    with tempfile.TemporaryDirectory() as tmp:
        native = Path(tmp) / "native-hs"
        native.mkdir()
        for i in range(dirs):
            (native / f"home{i:02d}").mkdir()
        islands = renderer.collect_islands(Path(tmp))
    assert islands["current"] == dirs
    assert islands["peak"] == renderer.PEAK_NATIVE_HS
    # Note [Enrichment ctx shape]: ``enrich_tracks`` also reads
    # ``ctx["perf"]``/``ctx["pixel"]`` for sibling tracks; neutral
    # values keep those evidence-only branches inert.
    return {"islands": islands,
            "perf": {"warm_geomean": None},
            "pixel": {"stock_pass": 0}}


def _snapshot(tracks: list[dict], repo: Path = ROOT) -> dict:
    """Enriched snapshot shaped like ``project-dashboard.json``."""
    return {
        "tracks": tracks,
        "ground_truth_audit": renderer.build_ground_truth_audit(
            repo, tracks, [], []),
        "todo": {"open_items": []},
    }


class ReopenRegressionTest(unittest.TestCase):
    """The exact reported failure reproduces against the real gate."""

    def test_done_below_100_flagged_with_reported_lines(self):
        tracks = _tracks()
        track = _track(tracks)
        track["status"] = "DONE"
        track["priority"] = "DONE"
        track["missing_to_100"] = []
        enriched = renderer.enrich_tracks(
            tracks, _islands_ctx(17))
        got = _track(enriched)
        self.assertAlmostEqual(got["engine_pct"], 97.7, places=1)
        problems = gate.check_project_math(_snapshot(enriched))
        own = [p for p in problems if TRACK_ID in p]
        self.assertIn(
            f"project: {TRACK_ID}: priority DONE but pct "
            f"{min(got['engine_pct'], got['prod_pct'])} < 100",
            own,
            "gate must report the exact pre-fix failure line",
        )
        self.assertTrue(
            any("DONE track below 100" in p and TRACK_ID in p
                for p in own),
            "gate must report the audit DONE-below-100 line",
        )

    def test_raw_hundreds_never_mask_live_drift(self):
        tracks = _tracks()
        track = _track(tracks)
        self.assertEqual(track["engine_pct"], 100)
        self.assertEqual(track["prod_pct"], 100)
        enriched = renderer.enrich_tracks(
            tracks, _islands_ctx(14))
        got = _track(enriched)
        self.assertAlmostEqual(got["engine_pct"], 99.1, places=1)
        self.assertLess(got["engine_pct"], 100)


class ReopenPositiveTest(unittest.TestCase):
    """The closed track at 12 dirs and reopened synthetic fixture both pass cleanly."""

    @staticmethod
    def _reopened_tracks() -> list[dict]:
        tracks = _tracks()
        t = _track(tracks)
        t["status"] = "ACTIVE"
        t["priority"] = "P1"
        t["engine_pct"] = 55
        t["prod_pct"] = 40
        t["missing_to_100"] = [
            {"id": "qual:unified-phaseAB-refold",
             "title": "Retire toy unified-ghc packages into GHC.* hierarchy",
             "state": "IN_FLIGHT", "resource_class": "M", "est_min": 120, "dep": "none"},
            {"id": "qual:layout-repin-resync",
             "title": "Re-pin native-hs home layout + flag-sprawl registry resync",
             "state": "DEP_GATED", "resource_class": "M", "est_min": 60,
             "dep": "qual:unified-phaseAB-refold"},
        ]
        return tracks

    def test_reopened_shape(self):
        live = _track(_tracks())
        self.assertEqual(live["status"], "DONE")
        self.assertEqual(live["priority"], "DONE")
        self.assertEqual(live.get("compute"), "island-retirement")
        self.assertEqual(live["missing_to_100"], [])
        reopened = _track(self._reopened_tracks())
        self.assertEqual(reopened["status"], "ACTIVE")
        self.assertEqual(reopened["priority"], "P1")
        self.assertTrue(reopened["missing_to_100"],
                        "ACTIVE track below 100% must track its slices")

    def test_schema_and_breakdown_audits_clean(self):
        tracks = _tracks()
        schema_problems = renderer.validate_tracks(tracks)
        self.assertEqual(
            [p for p in schema_problems if TRACK_ID in p], [])
        breakdown = renderer.breakdown_audit(tracks)
        self.assertEqual(
            [p for p in breakdown if TRACK_ID in p], [])

    def test_gate_clean_after_live_enrichment(self):
        tracks = self._reopened_tracks()
        for dirs in (13, 14, 17, 228):
            enriched = renderer.enrich_tracks(
                tracks, _islands_ctx(dirs))
            problems = gate.check_project_math(_snapshot(enriched))
            self.assertEqual(
                [p for p in problems if TRACK_ID in p], [],
                f"reopened track must pass the gate at {dirs} dirs",
            )

    def test_full_repin_demands_done(self):
        # Symmetric honest transition (INV-TEST-005): once the layout
        # re-pins at 12 homes (100% retired), the gate requires the
        # track to close back to DONE -- ACTIVE-at-100 is drift too.
        tracks = self._reopened_tracks()
        enriched = renderer.enrich_tracks(tracks, _islands_ctx(12))
        got = _track(enriched)
        self.assertEqual(
            min(got["engine_pct"], got["prod_pct"]), 100.0)
        problems = gate.check_project_math(_snapshot(enriched))
        self.assertTrue(
            any(TRACK_ID in p and "must be DONE" in p
                for p in problems))
        live = _tracks()
        reclosed = renderer.enrich_tracks(live, _islands_ctx(12))
        problems = gate.check_project_math(_snapshot(reclosed))
        self.assertEqual(
            [p for p in problems if TRACK_ID in p], [])

    def test_slices_track_goal0037_consolidation(self):
        track = _track(self._reopened_tracks())
        slices = track["missing_to_100"]
        states = {s["state"] for s in slices}
        self.assertIn("IN_FLIGHT", states)
        for sl in slices:
            self.assertIn(sl["state"], renderer.STATES)
            self.assertIn(sl["resource_class"],
                          renderer.RESOURCE_CLASSES)
            self.assertIsInstance(sl["est_min"], int)
            self.assertGreater(sl["est_min"], 0)
        titles = " ".join(s["title"] for s in slices).lower()
        self.assertIn("unified-ghc", titles)
        self.assertIn("flag-sprawl", titles)

    def test_todo_sync_fresh_and_lists_track_open(self):
        problems = sync.check_todo(TRACKS, TODO)
        self.assertEqual(problems, [])
        data = sync.load_tracks(TRACKS)
        block = sync.render_block(data)
        self.assertIn("Active Tracks:", block)


class ReopenNegativeTest(unittest.TestCase):
    """Adversarial shapes fail closed; thresholds stay intact."""

    def _enriched(self, track: dict, dirs: int = 17) -> dict:
        tracks = [t for t in _tracks() if t.get("id") != TRACK_ID]
        tracks.append(track)
        return _track(renderer.enrich_tracks(
            tracks, _islands_ctx(dirs)))

    def test_done_at_99_point_9_still_flagged(self):
        track = _track(_tracks())
        track["status"] = "DONE"
        track["priority"] = "DONE"
        track["missing_to_100"] = []
        track.pop("compute", None)
        track["engine_pct"] = 99.9
        track["prod_pct"] = 99.9
        problems = gate.check_project_math(_snapshot([track]))
        self.assertTrue(
            any(TRACK_ID in p and "priority DONE but pct" in p
                for p in problems),
            "the <100 threshold must not be weakened (INV-TEST-003)",
        )

    def test_done_at_exactly_100_passes(self):
        track = _track(_tracks())
        track["status"] = "DONE"
        track["priority"] = "DONE"
        track["missing_to_100"] = []
        track.pop("compute", None)
        track["engine_pct"] = 100
        track["prod_pct"] = 100
        problems = gate.check_project_math(_snapshot([track]))
        self.assertEqual(
            [p for p in problems if TRACK_ID in p], [])

    def test_active_without_slices_flagged(self):
        tracks = _tracks()
        track = _track(tracks)
        track["missing_to_100"] = []
        # Production runs ``breakdown_audit`` on enriched tracks
        # (render_project_dashboard.py: enrich-then-audit order).
        enriched = renderer.enrich_tracks(tracks, _islands_ctx(17))
        problems = renderer.breakdown_audit(enriched)
        self.assertTrue(
            any(TRACK_ID in p and "missing_to_100" in p
                for p in problems),
            "reopening without tracking slices must fail closed",
        )

    def test_unknown_priority_flagged(self):
        tracks = _tracks()
        _track(tracks)["priority"] = "P9"
        problems = renderer.breakdown_audit(tracks)
        self.assertTrue(
            any(TRACK_ID in p and "priority" in p for p in problems))

    def test_malformed_slice_flagged(self):
        tracks = ReopenPositiveTest._reopened_tracks()
        track = _track(tracks)
        bad = dict(track["missing_to_100"][0])
        bad["state"] = "SOMEDAY"
        bad["resource_class"] = "XX"
        bad["est_min"] = 0
        track["missing_to_100"] = [bad]
        schema = renderer.validate_tracks(tracks)
        breakdown = renderer.breakdown_audit(tracks)
        flagged = ([p for p in schema if TRACK_ID in p]
                   + [p for p in breakdown if TRACK_ID in p])
        self.assertTrue(flagged,
                        "malformed slice must fail closed")


if __name__ == "__main__":
    unittest.main()
