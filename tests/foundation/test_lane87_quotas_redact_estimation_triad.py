# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for Lane 87.

Covers: LKG cache + weekly pace computation (``scripts/agent_quotas.py``),
header-inline pace-colored weekly quotas (``render_project_dashboard.py`` +
``dashboard_chrome.py``), expanded redaction masking
(``dashboard_chrome.redact_toggle_js``), and estimation-dashboard clarity
(``R2``, rolling-20 median, loss-curve subtitle).
"""

from __future__ import annotations

import json
import stat
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import agent_quotas as aq  # noqa: E402
import dashboard_chrome as chrome  # noqa: E402

import importlib.util as _ilu  # noqa: E402


def _load(name: str):
    spec = _ilu.spec_from_file_location(name, ROOT / "scripts" / (name + ".py"))
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


rpd = _load("render_project_dashboard")
est = _load("render_estimation_dashboard")

# Note [Lane 87 quota fixtures]: realistic CodexBarCLI payload shapes with
# account identity replaced by example.com placeholders (real PII never
# belongs in fixtures either).
CLAUDE_WEEKLY_PAYLOAD = json.dumps([{
    "provider": "claude",
    "usage": {
        "updatedAt": "2026-11-30T01:29:52Z",
        "primary": None,
        "secondary": {
            "windowMinutes": 10080,
            "resetsAt": "2030-12-04T18:00:00Z",
            "usedPercent": 49,
            "resetDescription": "Dec 5 at 3:00AM",
        },
        "tertiary": None,
    },
    "pace": {
        "secondary": {
            "expectedUsedPercent": 33,
            "summary": "16% in deficit | Expected 33% used",
        },
    },
    "rateWindowLabels": {"secondary": "Weekly"},
}])


def _write_cli(tmp: str, body: str) -> str:
    fake = Path(tmp) / "CodexBarCLI"
    fake.write_text(body, encoding="utf-8")
    fake.chmod(fake.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP
               | stat.S_IXOTH)
    return str(fake)


def _rec(sid: str, est_min: float, actual_min: float, day: str,
         rclass: str = "M") -> dict:
    return {"slice_id": sid, "track_id": "t", "resource_class": rclass,
            "est_min": est_min, "actual_min": actual_min,
            "completed_at": day}


class Lane87RegressionTest(unittest.TestCase):
    """Regression: LKG fallback, redaction patterns, header-inline panel."""

    def test_regression_lkg_fallback_on_timeout(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            lkg = str(Path(tmp) / "agent-quotas-lkg.json")
            good_cli = _write_cli(
                tmp, "#!/bin/sh\ncat <<'EOF'\n"
                + CLAUDE_WEEKLY_PAYLOAD + "\nEOF\n")
            first = aq.probe_agent_quotas(
                providers=["claude"], timeout_s=10.0,
                cli_path=good_cli, lkg_path=lkg)
            self.assertEqual(first["providers"][0]["status"], "ok")
            cached_at = first["providers"][0].get("cached_at")
            self.assertTrue(cached_at)
            weekly_left = first["providers"][0]["weekly"]["remaining_pct"]
            # A corrupt-then-timeout probe must fall back to the LKG entry.
            slow = Path(tmp) / "SlowCLI"
            slow.write_text("#!/bin/sh\nsleep 30\n", encoding="utf-8")
            slow.chmod(slow.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP
                       | stat.S_IXOTH)
            second = aq.probe_agent_quotas(
                providers=["claude"], timeout_s=1.0,
                cli_path=str(slow), lkg_path=lkg)
            card = second["providers"][0]
            self.assertEqual(card["status"], "ok")
            self.assertTrue(card.get("stale"))
            self.assertEqual(card.get("cached_at"), cached_at)
            self.assertEqual(card["weekly"]["remaining_pct"], weekly_left)
            self.assertIn("timed out", (card.get("stale_reason") or ""))

    def test_regression_redact_patterns_cover_ghc_th_terms(self) -> None:
        js = chrome.redact_toggle_js()
        for pattern in ("pure-th", "pureth", "9\\.14",
                        "template-haskell", "template haskell",
                        "ghc-jvm", "ghc-ng", "haskell", "spliceth",
                        "hadrian", "\\bth\\b"):
            with self.subTest(pattern=pattern):
                self.assertIn(pattern, js)
        # Bare ghc as its own alternative (surrounded by pipes), and the
        # SVG text/tspan pass covering Gantt lane labels like pure-th.
        self.assertIn("|ghc|", js)
        self.assertIn('"text,tspan"', js)

    def test_regression_quotas_panel_inside_header(self) -> None:
        ctx = rpd.build_context(ROOT, probe=False)
        html_text = rpd.render_html(ctx)
        open_tag = '<header class="topbar cockpit-header">'
        start = html_text.index(open_tag)
        end = html_text.index("</header>", start)
        header = html_text[start:end]
        self.assertIn('id="agent-quotas-panel"', header)
        self.assertLess(header.index("<h1>"),
                        header.index('id="agent-quotas-panel"'))
        for prov in ("muse", "antigravity", "claude", "codex"):
            self.assertIn(f'data-quota-provider="{prov}"', header)


class Lane87PositiveTest(unittest.TestCase):
    """Positive (+): pace colors, R2, rolling-20 median, subtitle."""

    def test_positive_pace_color_classification(self) -> None:
        self.assertEqual(aq._classify_pace_status(51.0, -5.0), "green")
        self.assertEqual(aq._classify_pace_status(51.0, 0.0), "green")
        self.assertEqual(aq._classify_pace_status(51.0, 0.1), "amber")
        self.assertEqual(aq._classify_pace_status(51.0, 15.0), "amber")
        self.assertEqual(aq._classify_pace_status(51.0, 15.1), "red")
        self.assertEqual(aq._classify_pace_status(5.0, -40.0), "red")
        self.assertEqual(aq._classify_pace_status(4.9, None), "red")
        # End to end: CodexBar expected 33% vs used 49% burns +16 -> red.
        card = aq.parse_codexbar_payload(
            CLAUDE_WEEKLY_PAYLOAD, provider_fallback="claude")[0]
        self.assertEqual(card["weekly"]["pace_status"], "red")
        self.assertAlmostEqual(card["weekly"]["burn_delta"], 16.0)
        # Under budget (expected 60%, used 49%) renders green.
        cooler = CLAUDE_WEEKLY_PAYLOAD.replace(
            '"expectedUsedPercent": 33', '"expectedUsedPercent": 60')
        calm = aq.parse_codexbar_payload(
            cooler, provider_fallback="claude")[0]
        self.assertEqual(calm["weekly"]["pace_status"], "green")
        # Slightly over (expected 40%, used 49%) renders amber.
        warm = CLAUDE_WEEKLY_PAYLOAD.replace(
            '"expectedUsedPercent": 33', '"expectedUsedPercent": 40')
        mild = aq.parse_codexbar_payload(
            warm, provider_fallback="claude")[0]
        self.assertEqual(mild["weekly"]["pace_status"], "amber")

    def test_positive_estimation_renders_r2_and_subtitle(self) -> None:
        recs = [_rec(f"s{i}", est_min=10.0 + i, actual_min=12.0 + 2 * i,
                     day=f"2026-11-2{i % 9}") for i in range(6)]
        rows = est.walk_forward(est.collect_samples(recs))
        summary = est.summarize(rows)
        self.assertIsNotNone(summary["r2_raw"])
        self.assertIsNotNone(summary["r2_cal"])
        self.assertIsNotNone(summary["roll20_raw_med_ll"])
        self.assertIsNotNone(summary["roll20_cal_med_ll"])
        generated = "2026-11-30 00:00 UTC"
        _loss, payload = est._loss_svg(rows)
        html_text = est.render_html(generated, rows, summary, payload)
        self.assertIn("R²", html_text)
        self.assertIn(
            "Error/loss curves — lower → 0 is better; "
            "cumulative averages retain early outliers.", html_text)
        self.assertEqual(est.check_outputs(html_text,
                                           est.render_snapshot(
                                               generated, rows,
                                               summary, len(recs))), [])


class Lane87NegativeTest(unittest.TestCase):
    """Negative (-): corrupt LKG fails closed; zero-variance R2."""

    def test_negative_corrupt_lkg_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            corrupt = str(Path(tmp) / "agent-quotas-lkg.json")
            Path(corrupt).write_text("{not valid json!!!", encoding="utf-8")
            try:
                cached = aq._read_lkg(corrupt)
            except Exception as exc:  # noqa: BLE001 - must never raise
                self.fail(f"_read_lkg raised on corrupt file: {exc}")
            self.assertEqual(cached, {})
            # A failed probe with a corrupt cache keeps the error card.
            slow = _write_cli(tmp, "#!/bin/sh\nsleep 30\n")
            try:
                result = aq.probe_agent_quotas(
                    providers=["claude"], timeout_s=1.0,
                    cli_path=slow, lkg_path=corrupt)
            except Exception as exc:  # noqa: BLE001 - must never raise
                self.fail(f"probe_agent_quotas raised: {exc}")
            card = result["providers"][0]
            self.assertEqual(card["status"], "error")
            self.assertFalse(card.get("stale"))
            # Non-dict / missing cache shapes also fail closed.
            Path(corrupt).write_text("[1, 2, 3]", encoding="utf-8")
            self.assertEqual(aq._read_lkg(corrupt), {})

    def test_negative_zero_variance_r2_no_division_by_zero(self) -> None:
        recs = [_rec(f"s{i}", est_min=15.0, actual_min=15.0,
                     day=f"2026-11-2{i}") for i in range(3)]
        rows = est.walk_forward(est.collect_samples(recs))
        try:
            summary = est.summarize(rows)
        except ZeroDivisionError as exc:
            self.fail(f"summarize divided by zero: {exc}")
        self.assertIsNone(summary["r2_raw"])
        self.assertIsNone(summary["r2_cal"])
        self.assertIsNone(est._r_squared([], []))
        self.assertIsNone(est._r_squared([5.0], [4.0]))
        generated = "2026-11-30 00:00 UTC"
        _loss, payload = est._loss_svg(rows)
        try:
            html_text = est.render_html(generated, rows, summary, payload)
        except Exception as exc:  # noqa: BLE001 - must never raise
            self.fail(f"render_html raised on zero-variance R2: {exc}")
        self.assertIn("n/a", html_text)
        self.assertEqual(est.check_outputs(html_text,
                                           est.render_snapshot(
                                               generated, rows,
                                               summary, len(recs))), [])


if __name__ == "__main__":
    unittest.main()
