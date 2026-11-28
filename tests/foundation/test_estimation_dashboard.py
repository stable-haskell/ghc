# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Unit tests for the estimation-model & loss-over-time dashboard (Lane 45).

Triad discipline (INV-QUAL-007):
- Positive (+): walk-forward calibration uses strictly prior same-class
  samples (zero lookahead), loss metrics match exact hand-computed math,
  HTML/JSON render cleanly and ``--check`` passes with zero emojis or
  external URLs.
- Negative (-): empty/corrupt/negative/zero ``est_min`` or ``actual_min``
  records fail closed cleanly without ``ZeroDivisionError`` or ``ValueError``
  from ``math.log``.
- Regression: the real ``docs/reports/estimate-calibration.json`` renders
  deterministically and ``--check`` passes.
"""

import importlib.util
import json
import math
import re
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


def _rec(sid, tid="t-m", rc="M", est_min=20, actual_min=10,
         completed_at="2026-11-27"):
    return {"slice_id": sid, "track_id": tid, "resource_class": rc,
            "est_min": est_min, "actual_min": actual_min,
            "completed_at": completed_at}


def _rows(records):
    return est.walk_forward(est.collect_samples(records))


class WalkForwardPositiveTest(unittest.TestCase):
    """Walk-forward uses strictly prior same-class samples; math is exact."""

    def test_prior_only_no_lookahead(self):
        # Same-class ratios [2.0, 2.0, 2.0, 0.5]: the 4th sample must use
        # the median of the first three only, not its own ratio.
        recs = [_rec(f"s{i}", est_min=10,
                     actual_min=(20 if i < 3 else 5),
                     completed_at=f"2026-11-2{i}") for i in range(4)]
        rows = _rows(recs)
        self.assertEqual([r["mult"] for r in rows[:3]], [1.0, 1.0, 1.0])
        self.assertAlmostEqual(rows[3]["mult"], 2.0)
        self.assertAlmostEqual(rows[3]["cal_pred"], 20.0)
        # The 5th sample now sees the 0.5 ratio as a prior.
        recs.append(_rec("s4", est_min=10, actual_min=10,
                         completed_at="2026-11-24"))
        rows = _rows(recs)
        self.assertAlmostEqual(rows[4]["mult"], 2.0)

    def test_priors_are_per_class(self):
        recs = [_rec("m0", rc="M", est_min=10, actual_min=30,
                      completed_at="2026-11-20"),
                _rec("m1", rc="M", est_min=10, actual_min=30,
                      completed_at="2026-11-21"),
                _rec("m2", rc="M", est_min=10, actual_min=30,
                      completed_at="2026-11-22"),
                _rec("l0", rc="L", est_min=10, actual_min=11,
                      completed_at="2026-11-23")]
        rows = _rows(recs)
        last = [r for r in rows if r["slice_id"] == "l0"][0]
        # M priors must not leak into the L multiplier.
        self.assertEqual(last["mult"], 1.0)
        self.assertAlmostEqual(last["cal_pred"], 10.0)

    def test_multiplier_clamp(self):
        high = [_rec(f"h{i}", rc="L", est_min=10, actual_min=100,
                     completed_at=f"2026-11-1{i}") for i in range(4)]
        self.assertAlmostEqual(_rows(high)[3]["mult"], 3.0)
        low = [_rec(f"l{i}", rc="L", est_min=100, actual_min=1,
                    completed_at=f"2026-11-1{i}") for i in range(4)]
        self.assertAlmostEqual(_rows(low)[3]["mult"], 0.35)

    def test_exact_loss_math(self):
        recs = [_rec(f"s{i}", est_min=10,
                     actual_min=(20 if i < 3 else 10),
                     completed_at=f"2026-11-2{i}") for i in range(4)]
        rows = _rows(recs)
        # Raw: abs errs [10, 10, 10, 0]; cal (mult 2.0 at step 4): all 10.
        self.assertEqual([r["raw_abs"] for r in rows], [10, 10, 10, 0])
        self.assertEqual([r["cal_abs"] for r in rows], [10, 10, 10, 10])
        self.assertAlmostEqual(rows[3]["cum_raw_mae"], 7.5)
        self.assertAlmostEqual(rows[3]["cum_cal_mae"], 10.0)
        self.assertAlmostEqual(rows[3]["cum_raw_rmse"], math.sqrt(75))
        self.assertAlmostEqual(rows[3]["cum_cal_rmse"], 10.0)
        self.assertAlmostEqual(rows[3]["cum_raw_ll"],
                               (3 * math.log(2) + 0.0) / 4)
        self.assertAlmostEqual(rows[3]["cum_cal_ll"], math.log(2))
        self.assertAlmostEqual(rows[3]["cum_raw_hit"], 0.25)
        self.assertAlmostEqual(rows[3]["cum_cal_hit"], 0.0)
        # Rolling window shorter than 8 falls back to all available samples.
        self.assertAlmostEqual(rows[3]["roll_raw_mae"], 7.5)
        self.assertAlmostEqual(rows[3]["roll_cal_mae"], 10.0)

    def test_rolling_8_uses_last_eight(self):
        recs = [_rec(f"s{i}", est_min=10, actual_min=10 + i,
                      completed_at=f"2026-11-{i + 1:02d}")
                for i in range(10)]
        rows = _rows(recs)
        # Raw abs errs are [0..9]; rolling-8 at step 10 covers errs 2..9.
        self.assertAlmostEqual(rows[9]["roll_raw_mae"],
                               sum(range(2, 10)) / 8.0)
        self.assertAlmostEqual(rows[9]["cum_raw_mae"], sum(range(10)) / 10.0)

    def test_per_class_summary_math(self):
        recs = [_rec(f"s{i}", est_min=10,
                     actual_min=(20 if i < 3 else 10),
                     completed_at=f"2026-11-2{i}") for i in range(4)]
        summary = est.summarize(_rows(recs))
        pc = summary["per_class"]["M"]
        self.assertEqual(pc["samples"], 4)
        self.assertAlmostEqual(pc["mult"], 2.0)
        self.assertAlmostEqual(pc["raw_mae"], 7.5)
        self.assertAlmostEqual(pc["cal_mae"], 10.0)
        # Mean bias is actual - calibrated prediction.
        self.assertAlmostEqual(
            pc["mean_bias"], ((20 - 10) * 3 + (10 - 20)) / 4.0)
        self.assertAlmostEqual(pc["min_ratio"], 1.0)
        self.assertAlmostEqual(pc["max_ratio"], 2.0)

    def test_html_json_render_cleanly_and_check_passes(self):
        recs = [_rec(f"s{i}", est_min=10, actual_min=12 + i,
                      completed_at=f"2026-11-2{i}") for i in range(4)]
        generated, rows, summary, payload, snapshot, _total = est.build(
            REPO, calib_rel=Path("docs/reports/estimate-calibration.json"))
        html_text = est.render_html(generated, rows, summary, payload)
        for section in ("Key Metrics", "Estimation Loss Over Time",
                        "Predicted vs Actual Parity",
                        "Per-Class Calibration Summary",
                        "Chronological Sample Ledger"):
            self.assertIn(section, html_text)
        self.assertIn('id="loss-svg"', html_text)
        for key in ("cum_mae", "roll_mae", "cum_ll", "cum_rmse"):
            self.assertIn(f'data-m="{key}"', html_text)
        self.assertIn('id="loss-tip"', html_text)
        self.assertIn("position: fixed", html_text)
        self.assertIn("ghc_jvm_theme", html_text)
        self.assertIn('href="project-dashboard.html"', html_text)
        self.assertIn("y = x", html_text)
        self.assertNotIn("http://", html_text)
        self.assertNotIn("https://", html_text)
        self.assertEqual(est.check_outputs(html_text, snapshot), [])
        self.assertEqual(
            est.main(["--repo-root", str(REPO), "--check"]), 0)
        self.assertEqual(snapshot["schema_version"], 1)
        self.assertEqual(len(snapshot["rows"]), len(rows))


class FailClosedNegativeTest(unittest.TestCase):
    """Corrupt or degenerate records never raise; they are skipped."""

    def test_degenerate_records_skipped_without_raise(self):
        anchor = "2026-11-27T03:00:00+00:00"
        bad = [
            _rec("zero-est", est_min=0),
            _rec("neg-est", est_min=-5),
            _rec("zero-actual", actual_min=0),
            _rec("neg-actual", actual_min=-3),
            _rec("str-est", est_min="many"),
            _rec("bool-est", est_min=True),
            _rec("nan-est", est_min=float("nan")),
            _rec("inf-actual", actual_min=float("inf")),
            _rec("bad-class", rc="Q"),
            _rec("no-date", completed_at=None),
            _rec("empty-date", completed_at=""),
            _rec("garbage-date", completed_at="not-a-date"),
            {"slice_id": "missing-track", "resource_class": "M",
             "est_min": 10, "actual_min": 5, "completed_at": anchor},
            {"track_id": "t-m", "resource_class": "M",
             "est_min": 10, "actual_min": 5, "completed_at": anchor},
            "not-a-dict",
            None,
        ]
        # Must not raise ZeroDivisionError or ValueError (math.log).
        self.assertEqual(est.collect_samples(bad), [])
        self.assertEqual(est.walk_forward([]), [])
        summary = est.summarize([])
        self.assertEqual(summary["samples"], 0)
        self.assertIsNone(summary["raw_mae"])
        generated = "2026-11-27 00:00 UTC"
        _loss, payload = est._loss_svg([])
        html_text = est.render_html(generated, [], summary, payload)
        snap = est.render_snapshot(generated, [], summary, 0)
        self.assertEqual(est.check_outputs(html_text, snap), [])
        self.assertIn("No valid samples", html_text)

    def test_exact_predictions_never_divide_by_zero(self):
        recs = [_rec(f"s{i}", est_min=15, actual_min=15,
                     completed_at=f"2026-11-2{i}") for i in range(3)]
        summary = est.summarize(_rows(recs))
        self.assertEqual(summary["raw_mae"], 0.0)
        self.assertEqual(summary["mae_improve_pct"], 0.0)
        self.assertEqual(summary["raw_ll"], 0.0)

    def test_corrupt_and_missing_calibration_fail_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            (repo / "empty.json").write_text("{}", encoding="utf-8")
            (repo / "garbage.json").write_text("{oops", encoding="utf-8")
            (repo / "nolist.json").write_text('{"records": {}}',
                                              encoding="utf-8")
            for name in ("empty.json", "garbage.json", "nolist.json",
                         "absent.json"):
                generated, rows, summary, payload, snap, _t = est.build(
                    repo, calib_rel=Path(name))
                self.assertEqual(rows, [])
                self.assertEqual(summary["samples"], 0)
                html_text = est.render_html(generated, rows, summary,
                                            payload)
                self.assertEqual(est.check_outputs(html_text, snap), [])
            self.assertEqual(
                est.main(["--repo-root", tmp, "--calib-json", "absent.json",
                          "--check"]), 0)


class RealDataRegressionTest(unittest.TestCase):
    """The shipped calibration file renders deterministically."""

    @classmethod
    def setUpClass(cls):
        cls.generated, cls.rows, cls.summary, cls.payload, cls.snapshot, \
            cls.total = est.build(REPO)
        cls.html = est.render_html(cls.generated, cls.rows, cls.summary,
                                   cls.payload)

    def test_real_sample_count_and_order(self):
        calib = json.loads(
            (REPO / "docs/reports/estimate-calibration.json")
            .read_text(encoding="utf-8"))["records"]
        self.assertEqual(self.total, len(calib))
        self.assertEqual(len(self.rows), len(calib))
        # Chronological with file order as the same-day tie-break: the
        # date-only midnight epoch sorts before same-day timed stamps, so
        # the first file record leads.
        self.assertEqual(self.rows[0]["slice_id"], calib[0]["slice_id"])
        self.assertEqual(self.rows[0]["mult"], 1.0)
        # Walk-forward order matches chronological (epoch, file_idx) order.
        samples = est.collect_samples(calib)
        epochs = [s["epoch"] for s in samples]
        self.assertEqual(epochs, sorted(epochs))
        self.assertEqual([r["slice_id"] for r in self.rows],
                         [s["slice_id"] for s in samples])
        # Ledger carries one row per valid sample.
        ledger_rows = re.findall(r"<tr><td class=\"num\">(\d+)</td>",
                                 self.html)
        self.assertEqual(len(ledger_rows), len(self.rows))
        self.assertEqual([int(v) for v in ledger_rows],
                         list(range(1, len(self.rows) + 1)))

    def test_real_kpis_are_sane(self):
        summary = self.summary
        self.assertGreater(summary["samples"], 0)
        for key in ("raw_mae", "cal_mae", "raw_rmse", "cal_rmse",
                    "raw_ll", "cal_ll"):
            self.assertGreaterEqual(summary[key], 0.0)
        for key in ("raw_hit", "cal_hit"):
            self.assertGreaterEqual(summary[key], 0.0)
            self.assertLessEqual(summary[key], 1.0)
        for c in ("L", "M", "H", "X"):
            mult = summary["per_class"][c]["mult"]
            self.assertGreaterEqual(mult, 0.35)
            self.assertLessEqual(mult, 3.0)

    def test_audit_breakdown_passes_on_real_rows(self):
        self.assertEqual(est.audit_rows(self.rows, self.summary), [])

    def test_audit_flags_lookahead_and_broken_math(self):
        import copy
        tampered = copy.deepcopy(self.rows)
        # Simulate lookahead: the first M row uses the full-history median.
        for r in tampered:
            if r["resource_class"] == "M":
                r["mult"] = 0.64
                r["cal_pred"] = r["est_min"] * 0.64
                break
        problems = est.audit_rows(tampered, self.summary)
        self.assertTrue(any("mult" in p for p in problems))
        broken = copy.deepcopy(self.rows)
        broken[5]["cum_raw_mae"] += 1.0
        problems = est.audit_rows(broken, self.summary)
        self.assertTrue(any("cum_raw_mae" in p for p in problems))
        shuffled = copy.deepcopy(self.rows)
        shuffled[0], shuffled[1] = shuffled[1], shuffled[0]
        self.assertTrue(est.audit_rows(shuffled, self.summary))

    def test_render_is_deterministic_and_check_passes(self):
        html2 = est.render_html(self.generated, self.rows, self.summary,
                                self.payload)
        self.assertEqual(html2, self.html)
        snap2 = est.render_snapshot(self.generated, self.rows, self.summary,
                                    self.total)
        self.assertEqual(snap2, self.snapshot)
        self.assertEqual(est.check_outputs(self.html, self.snapshot), [])
        self.assertEqual(est.main(["--repo-root", str(REPO), "--check"]), 0)
        self.assertEqual(
            est.main(["--repo-root", str(REPO), "--check",
                      "--audit-breakdown"]), 0)

    def test_written_json_is_valid_json_without_literal_backslash_n(self):
        raw = (REPO / "docs/reports/estimation-dashboard.json").read_text(
            encoding="utf-8")
        self.assertFalse(raw.endswith("\\n"), "literal \\n corrupts JSON")
        parsed = json.loads(raw)
        self.assertEqual(parsed["summary"]["samples"],
                         self.summary["samples"])


if __name__ == "__main__":
    unittest.main()
