# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 93 triad: honest, self-calibrating time predictions (INV-QUAL-007).

- Regression: class X with few samples and worse calibrated MAE falls back
  to ``mult == 1.0`` (``guarded_fallback == True``), and the guarded
  ``r2_cal >= r2_raw`` (the unguarded ``-0.13`` below raw ``+0.24`` never
  returns).
- Positive (+): a class with 15+ samples whose calibration improves MAE
  keeps its multiplier; queue ingestion deduplicates by job id and records
  real ``actual_min``; the Gantt header renders a P50/P80 ETA range.
- Negative (-): corrupt/missing queue JSON, ``elapsed_s`` below the 60s
  floor, and failed/cancelled jobs are refused fail-closed with zero
  mutations to ``estimate-calibration.json``.
"""

import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


est = _load("render_estimation_dashboard")
proj = _load("render_project_dashboard")
ing = _load("ingest_calibration_samples")


def _rec(sid, tid="t-gen", rc="M", est_min=20, actual_min=10,
         completed_at="2026-11-27"):
    return {"slice_id": sid, "track_id": tid, "resource_class": rc,
            "est_min": est_min, "actual_min": actual_min,
            "completed_at": completed_at}


def _write_calib(repo: Path, records, name="estimate-calibration.json"):
    reports = repo / "docs" / "reports"
    reports.mkdir(parents=True, exist_ok=True)
    (reports / name).write_text(
        json.dumps({"notes": "lane93 triad fixture",
                    "records": records}), encoding="utf-8")
    return Path("docs/reports") / name


def _x_like_real(n=11):
    """11 X records shaped like the real thin class: mostly fast probes
    (ratios far below 1) with one heavy outlier, so the unguarded median
    (~0.49x) halves heavy builds while calibrated MAE exceeds raw MAE."""
    ratios = [0.14, 0.22, 0.31, 0.35, 0.40, 0.49, 0.55, 0.61, 0.70, 0.85,
              2.37]
    return [_rec(f"x{i}", tid="t-x", rc="X", est_min=120,
                 actual_min=round(120 * ratios[i], 1),
                 completed_at=f"2026-11-2{i % 9 + 1}")
            for i in range(n)]


class GuardRegressionTest(unittest.TestCase):
    """The Class X failure mode stays fixed."""

    def test_x_eleven_samples_falls_back_to_unit(self):
        records = _x_like_real(11)
        # A healthy M class keeps the build honest overall.
        records += [_rec(f"m{i}", rc="M", est_min=45, actual_min=30,
                         completed_at=f"2026-11-1{i % 9 + 1}")
                    for i in range(20)]
        unguarded_rows = est.walk_forward(est.collect_samples(records))
        guard_info = est.decide_guarded_fallback(unguarded_rows)
        x = guard_info["X"]
        self.assertTrue(x["guarded_fallback"])
        self.assertIn("11 samples", x["guard_reason"])
        disabled = {c for c, d in guard_info.items()
                    if d["guarded_fallback"]}
        rows = est.walk_forward(est.collect_samples(records),
                                disabled_classes=disabled)
        summary = est.summarize(rows, guard_info=guard_info)
        xc = summary["per_class"]["X"]
        self.assertEqual(xc["samples"], 11)
        self.assertEqual(xc["mult"], 1.0)
        self.assertTrue(xc["guarded_fallback"])
        self.assertTrue(xc["guard_reason"])
        # The unguarded median would have halved heavy builds.
        self.assertLess(xc["unguarded_mult"], 1.0)
        # Guarded calibration no longer scores worse than raw.
        self.assertGreaterEqual(summary["r2_cal"], summary["r2_raw"])

    def test_real_data_x_guarded_and_r2_honest(self):
        _generated, rows, summary, _payload, _snap, _total = est.build(REPO)
        xc = summary["per_class"]["X"]
        self.assertTrue(xc["guarded_fallback"])
        self.assertEqual(xc["mult"], 1.0)
        self.assertTrue(xc["guard_reason"])
        self.assertGreaterEqual(summary["r2_cal"], summary["r2_raw"])
        self.assertGreater(summary["r2_cal"], 0.0)
        self.assertLessEqual(summary["cal_mae"], summary["raw_mae"])
        self.assertEqual(est.audit_rows(rows, summary), [])


class GuardPositiveTest(unittest.TestCase):
    """Trusted classes, ingestion, and the P50/P80 header."""

    def test_trusted_class_applies_its_multiplier(self):
        # 20 M samples at a steady ~0.5x ratio: calibration helps.
        records = [_rec(f"m{i}", rc="M", est_min=40,
                         actual_min=20 + (i % 3),
                         completed_at=f"2026-11-{i % 28 + 1:02d}")
                    for i in range(20)]
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            rel = _write_calib(repo, records)
            _generated, rows, summary, _p, _s, _t = est.build(
                repo, calib_rel=rel)
            mc = summary["per_class"]["M"]
            self.assertFalse(mc["guarded_fallback"])
            self.assertAlmostEqual(mc["mult"], 0.5, delta=0.1)
            self.assertLess(mc["mult"], 1.0)
            self.assertLessEqual(mc["cal_mae"], mc["raw_mae"])
            # The project dashboard applies the same trusted multiplier.
            calib = proj.collect_estimate_calibration(repo)
            self.assertFalse(calib["per_class"]["M"]["guarded_fallback"])
            factor = proj._calibration_factor(calib, "M")
            self.assertAlmostEqual(factor, mc["mult"], places=6)

    def test_queue_ingestion_dedups_and_records_real_actual(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            rel = _write_calib(repo, [_rec("already", rc="M", est_min=45,
                                           actual_min=30)])
            queue = repo / "queue.json"
            queue.write_text(json.dumps({"jobs": [
                {"id": "already", "label": "dup",
                 "status": "done", "started_at": 1000.0,
                 "finished_at": 1000.0 + 45 * 60},
                {"id": "job-new", "label": "fresh-check",
                 "status": "done", "started_at": 2000.0,
                 "finished_at": 2000.0 + 23 * 60 + 24.0},
            ]}), encoding="utf-8")
            added = ing.sync_queue_into_calibration(
                repo, queue_path=queue, calib_rel=rel)
            self.assertEqual(added, 1)
            data = json.loads((repo / rel).read_text(encoding="utf-8"))
            self.assertEqual(len(data["records"]), 2)
            fresh = [r for r in data["records"]
                     if r["slice_id"] == "job-new"][0]
            # Real elapsed time, class default (M:45) explicitly tagged.
            self.assertAlmostEqual(fresh["actual_min"], 23.4, places=1)
            self.assertEqual(fresh["est_min"], 45)
            self.assertEqual(fresh["est_source"], "class-default")
            # Re-ingesting the same queue adds nothing (id dedup).
            again = ing.sync_queue_into_calibration(
                repo, queue_path=queue, calib_rel=rel)
            self.assertEqual(again, 0)

    def test_gantt_header_renders_p50_p80_eta_range(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            rel = _write_calib(repo, _x_like_real(11) + [
                _rec(f"m{i}", rc="M", est_min=45, actual_min=30,
                     completed_at=f"2026-11-1{i % 9 + 1}")
                for i in range(20)])
            calib = proj.collect_estimate_calibration(repo)
        self.assertIsNotNone(calib["p50_ratio"])
        self.assertIsNotNone(calib["p80_ratio"])
        tracks = [proj.compute_gantt_schedule.__globals__ and {
            "id": "t1", "title": "T1", "short_title": "T1",
            "status": "ACTIVE", "engine_pct": 50, "prod_pct": 40,
            "evidence": "e", "blocker": "b", "depends_on": [],
            "priority": "P1",
            "missing_to_100": [
                {"id": "cardano", "title": "cardano-node slice",
                 "state": "READY_PARALLEL", "resource_class": "X",
                 "est_min": 480, "dep": "none"}]}]
        gantt = proj.compute_gantt_schedule(tracks, calibration=calib)
        section = proj.render_gantt_section(
            {"tracks": tracks, "gantt": gantt, "calibration": calib})
        self.assertIn("ETA P50:", section)
        self.assertIn("P80:", section)
        self.assertIn("nominal", section)
        self.assertIn("conservative", section)
        # Markdown carries the same honest range.
        md = proj.render_md({"commits": {"head": "abc", "branch": "b",
                                         "commits_24h": 0, "commits_7d": 0,
                                         "commits_14d": 0, "commits_28d": 0,
                                         "commits_56d": 0,
                                         "commits_since_start": 0,
                                         "peak_hour": {},
                                         "start_date": "2026-08-20",
                                         "recent": []},
                             "generated_utc": "now",
                             "perf": {"warm_geomean": 1.0,
                                      "paired_cells": 35, "lt1": 0, "lt2": 0},
                             "pixel": {"jvm_pass": 1, "stock_pass": 1,
                                       "parity_pct": 100.0},
                             "islands": {}, "worktrees": [],
                             "todo": {"pct": 0, "done": 0, "total": 0,
                                      "open_items": []},
                             "flags": {"keep": 0, "retire": 0},
                             "commits_24h": 0, "tracks": tracks,
                             "breakdown": {"in_flight": 0,
                                           "ready_parallel": 1,
                                           "dep_gated": 0,
                                           "incomplete_tracks": 1},
                             "capacity": {"p0_unblockers": 0,
                                          "p0_in_flight": 0, "p0_ready": 0,
                                          "class_counts": {"L": 0, "M": 0,
                                                           "H": 0, "X": 1},
                                          "est_min_total": 480},
                             "calibration": calib, "gantt": gantt,
                             "remotes": {"hosts": []}, "ecosystem": {},
                             "pixel_series": {}, "flag_series": {},
                             "todo_series": {}})
        self.assertIn("P50 (nominal) ETA", md)
        self.assertIn("P80 (conservative) ETA", md)


class IngestNegativeTest(unittest.TestCase):
    """Corrupt, short, or failed jobs never mutate the calibration file."""

    def _snapshot(self, repo: Path, rel: Path):
        return (repo / rel).read_bytes()

    def test_corrupt_and_missing_queue_refused_without_mutation(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            rel = _write_calib(repo, [_rec("keep", rc="M")])
            before = self._snapshot(repo, rel)
            # Missing file.
            self.assertEqual(
                ing.sync_queue_into_calibration(
                    repo, queue_path=repo / "absent.json", calib_rel=rel), 0)
            # Corrupt JSON.
            bad = repo / "bad.json"
            bad.write_text("{oops", encoding="utf-8")
            self.assertEqual(
                ing.sync_queue_into_calibration(
                    repo, queue_path=bad, calib_rel=rel), 0)
            # No jobs list.
            nojobs = repo / "nojobs.json"
            nojobs.write_text(json.dumps({"jobs": "nope"}), encoding="utf-8")
            self.assertEqual(
                ing.sync_queue_into_calibration(
                    repo, queue_path=nojobs, calib_rel=rel), 0)
            self.assertEqual(self._snapshot(repo, rel), before)

    def test_short_elapsed_and_bad_status_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            rel = _write_calib(repo, [_rec("keep", rc="M")])
            before = self._snapshot(repo, rel)
            queue = repo / "queue.json"
            queue.write_text(json.dumps({"jobs": [
                {"id": "short", "label": "too-fast", "status": "done",
                 "elapsed_s": 30},
                {"id": "zero", "label": "zero", "status": "done",
                 "elapsed_s": 0},
                {"id": "neg", "label": "neg", "status": "done",
                 "started_at": 200.0, "finished_at": 100.0},
                {"id": "failed", "label": "boom", "status": "failed",
                 "started_at": 100.0, "finished_at": 100.0 + 3600},
                {"id": "cancelled", "label": "nah", "status": "cancelled",
                 "started_at": 100.0, "finished_at": 100.0 + 3600},
                {"id": "", "label": "noid", "status": "done",
                 "started_at": 100.0, "finished_at": 100.0 + 3600},
                {"id": "nolabel", "label": "", "status": "done",
                 "started_at": 100.0, "finished_at": 100.0 + 3600},
            ]}), encoding="utf-8")
            self.assertEqual(
                ing.sync_queue_into_calibration(
                    repo, queue_path=queue, calib_rel=rel), 0)
            data = json.loads((repo / rel).read_text(encoding="utf-8"))
            self.assertEqual(len(data["records"]), 1)
            self.assertEqual(self._snapshot(repo, rel), before)
            # A failed ingest into an unreadable calibration also adds zero.
            missing_rel = Path("docs/reports/missing.json")
            self.assertEqual(
                ing.sync_queue_into_calibration(
                    repo, queue_path=queue, calib_rel=missing_rel), 0)
            self.assertFalse((repo / missing_rel).exists())


if __name__ == "__main__":
    unittest.main()
