#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 + / - / regression triad for Lane 100.

Plugs the INV-TEST-004 leak where ``docs/reports/PERF-DASHBOARD.md`` and
``docs/reports/perf-dashboard.html`` rendered ratio-projected
``JVM-T ms`` / ``JVM-G ms`` NoFib scaling numbers (``geomean-`` /
``single-point-ratio-projection`` from ``nofib-scaling-multibackend.json``)
as directly measured ``ms``.

- Regression: ``sanitize_scaling_data_for_render()`` and
  ``quarantine_scaling_md_rows()`` quarantine ``jvm_temurin`` /
  ``jvm_graalvm`` projection cells, and the live rendered
  ``PERF-DASHBOARD.md`` / ``perf-dashboard.html`` contain zero projected
  JVM scaling rows.
- Positive (+): genuine directly measured multi-speed cells
  (``method == "direct-measured"`` with ``canonical_source_sha256``
  provenance) pass through and render cleanly.
- Negative (-): missing / unknown / projected / synthetic methods are
  refused fail-closed without crashing ``perf_dashboard.py --render``.
"""

from __future__ import annotations

import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
REPORTS = ROOT / "docs" / "reports"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as pd  # noqa: E402
from perf_nofib_scaling import (  # noqa: E402
    load_nofib_scaling_data,
    render_nofib_scaling_md,
)

_CANONICAL_SHA = "9f" * 32

_NATIVE_CELL = {
    "ms": 0.132,
    "ratio": 1.0,
    "throughput": 136.0,
    "method": "native-measured",
    "notes": "ghc -O2 warm mean",
    "stdout": "100\n",
}


def _cell(method: str | None, ms: float = 0.384,
          **extra: object) -> dict:
    cell: dict = {
        "ms": ms,
        "ratio": 2.91,
        "throughput": 47.0,
        "stdout": "100\n",
    }
    if method is not None:
        cell["method"] = method
    cell.update(extra)
    return cell


def _scaling_data(temurin_method: str | None,
                  graalvm_method: str | None,
                  temurin_extra: dict | None = None,
                  graalvm_extra: dict | None = None) -> dict:
    """One-program / three-speed scaling dataset with chosen methods."""
    cells: dict = {}
    for speed in ("fast", "norm", "slow"):
        cells[speed] = {
            "native": dict(_NATIVE_CELL),
            "jvm_temurin": _cell(temurin_method,
                                **(temurin_extra or {})),
            "jvm_graalvm": _cell(graalvm_method, ms=0.622,
                                 **(graalvm_extra or {})),
            "clr": _cell("single-point-ratio-projection", ms=0.19),
            "wasmgc": _cell("geomean-ratio-projection", ms=0.002),
            "llvm": _cell("single-point-ratio-projection", ms=0.001),
        }
    return {"programs": ["tak"], "cells": {"tak": cells}, "meta": {}}


def _no_accept_snapshot() -> dict:
    """Snapshot with no canonical-accept provenance anywhere."""
    return {"id": "quarantine-triadi"}


def _live_scaling_section(path: Path, start: str, end: str) -> str:
    text = path.read_text(encoding="utf-8")
    begin = text.find(start)
    if begin < 0:
        return ""
    stop = text.find(end, begin + len(start))
    if stop < 0:
        return text[begin:]
    return text[begin:stop]


class ScalingQuarantineRegression(unittest.TestCase):
    """The exact leak: projected JVM-T / JVM-G cells must not render."""

    def test_sanitize_quarantines_projected_jvm_series(self) -> None:
        data = _scaling_data("single-point-ratio-projection",
                             "geomean-ratio-projection")
        sanitized = pd.sanitize_scaling_data_for_render(
            _no_accept_snapshot(), data)
        for speed in ("fast", "norm", "slow"):
            row = sanitized["cells"]["tak"][speed]
            self.assertIsNone(row["jvm_temurin"],
                              f"{speed}: projected JVM-T survived sanitize")
            self.assertIsNone(row["jvm_graalvm"],
                              f"{speed}: projected JVM-G survived sanitize")
            self.assertIsNone(row["clr"])
            self.assertIsNone(row["wasmgc"])
            self.assertIsNone(row["llvm"])
            # The native baseline reference is untouched.
            self.assertEqual(row["native"]["ms"], 0.132)

    def test_sanitize_quarantines_perf_history_jvm_method(self) -> None:
        data = _scaling_data("perf-history", "geomean-ratio-projection")
        sanitized = pd.sanitize_scaling_data_for_render(
            _no_accept_snapshot(), data)
        self.assertIsNone(
            sanitized["cells"]["tak"]["fast"]["jvm_temurin"])

    def test_md_rows_quarantine_projected_jvm_cells(self) -> None:
        data = _scaling_data("single-point-ratio-projection",
                             "geomean-ratio-projection")
        sanitized = pd.sanitize_scaling_data_for_render(
            _no_accept_snapshot(), data)
        md = pd.quarantine_scaling_md_rows(
            render_nofib_scaling_md(_no_accept_snapshot(), data),
            _no_accept_snapshot(), sanitized)
        self.assertNotIn("0.384", md)
        self.assertNotIn("0.622", md)
        self.assertIn(pd.QUARANTINE_TEXT, md)
        self.assertIn("| tak |", md)

    def test_gated_md_renders_notice_with_zero_direct_cells(self) -> None:
        data = _scaling_data("single-point-ratio-projection",
                             "geomean-ratio-projection")
        md = pd.render_nofib_scaling_gated_md(
            _no_accept_snapshot(), data)
        self.assertIn(pd.SCALING_QUARANTINE_NOTICE, md)
        self.assertNotIn("0.384", md)
        self.assertNotIn("0.622", md)

    def test_gated_html_has_no_projected_jvm_bars(self) -> None:
        data = _scaling_data("single-point-ratio-projection",
                             "geomean-ratio-projection")
        html = pd.render_nofib_scaling_gated_html(
            _no_accept_snapshot(), data)
        self.assertIn('<section id="nofib-scaling">', html)
        self.assertIn(pd.SCALING_QUARANTINE_NOTICE, html)
        self.assertNotIn('data-backend="jvm_temurin"', html)
        self.assertNotIn('data-backend="jvm_graalvm"', html)
        self.assertNotIn("0.384 ms", html)
        self.assertNotIn("0.622 ms", html)

    def test_live_rendered_dashboards_have_zero_projected_jvm_rows(
            self) -> None:
        md_path = REPORTS / "PERF-DASHBOARD.md"
        html_path = REPORTS / "perf-dashboard.html"
        self.assertTrue(md_path.is_file(), "PERF-DASHBOARD.md missing")
        self.assertTrue(html_path.is_file(), "perf-dashboard.html missing")
        md = md_path.read_text(encoding="utf-8")
        html = html_path.read_text(encoding="utf-8")
        self.assertNotIn("geomean-ratio-projection", md)
        self.assertNotIn("single-point-ratio-projection", md)
        self.assertNotIn("geomean-ratio-projection", html)
        self.assertNotIn("single-point-ratio-projection", html)
        # The live projection corpus carries no directly measured
        # multi-speed cells, so the scaling section must be the honest
        # notice — never numeric JVM-T / JVM-G ``ms`` cells.
        live = load_nofib_scaling_data()
        if not pd._scaling_has_direct_cells(
                pd.sanitize_scaling_data_for_render({}, live)):
            section = _live_scaling_section(
                md_path, "## NoFib input-size / time scaling", "## ")
            self.assertIn(pd.SCALING_QUARANTINE_NOTICE, section)
            self.assertNotIn("JVM-T ms |", section)
            scaling_html = _live_scaling_section(
                html_path, '<section id="nofib-scaling">', "</section>")
            self.assertNotIn('data-backend="jvm_temurin"', scaling_html)
            self.assertNotIn('data-backend="jvm_graalvm"', scaling_html)


class ScalingQuarantinePositive(unittest.TestCase):
    """Genuine directly measured cells pass through and render."""

    def test_direct_measured_jvm_cells_survive(self) -> None:
        sha = {"canonical_source_sha256": _CANONICAL_SHA}
        data = _scaling_data("direct-measured", "direct-measured",
                             temurin_extra=dict(sha),
                             graalvm_extra=dict(sha))
        sanitized = pd.sanitize_scaling_data_for_render(
            _no_accept_snapshot(), data)
        row = sanitized["cells"]["tak"]["fast"]
        self.assertEqual(row["jvm_temurin"]["ms"], 0.384)
        self.assertEqual(row["jvm_graalvm"]["ms"], 0.622)

    def test_direct_measured_cells_render_cleanly(self) -> None:
        sha = {"canonical_source_sha256": _CANONICAL_SHA}
        data = _scaling_data("direct-measured", "direct-measured",
                             temurin_extra=dict(sha),
                             graalvm_extra=dict(sha))
        snapshot = _no_accept_snapshot()
        md = pd.render_nofib_scaling_gated_md(snapshot, data)
        self.assertNotIn(pd.SCALING_QUARANTINE_NOTICE, md)
        self.assertIn("0.384", md)
        self.assertIn("0.622", md)
        html = pd.render_nofib_scaling_gated_html(snapshot, data)
        self.assertNotIn(pd.SCALING_QUARANTINE_NOTICE, html)
        self.assertIn('data-backend="jvm_temurin"', html)
        self.assertIn('data-backend="jvm_graalvm"', html)

    def test_native_baseline_always_renders(self) -> None:
        data = _scaling_data("single-point-ratio-projection",
                             "geomean-ratio-projection")
        sanitized = pd.sanitize_scaling_data_for_render(
            _no_accept_snapshot(), data)
        self.assertEqual(
            sanitized["cells"]["tak"]["slow"]["native"]["ms"], 0.132)


class ScalingQuarantineNegative(unittest.TestCase):
    """Refuse malformed methods fail-closed without crashing the render."""

    def test_missing_method_refused(self) -> None:
        data = _scaling_data(None, None)
        sanitized = pd.sanitize_scaling_data_for_render(
            _no_accept_snapshot(), data)
        row = sanitized["cells"]["tak"]["fast"]
        self.assertIsNone(row["jvm_temurin"])
        self.assertIsNone(row["jvm_graalvm"])

    def test_unknown_and_synthetic_methods_refused(self) -> None:
        for method in ("mystery-method", "SYNTHETIC-CORPUS",
                       "Geomean-Ratio-Projection", "unmeasured", ""):
            with self.subTest(method=method):
                data = _scaling_data(method, method)
                sanitized = pd.sanitize_scaling_data_for_render(
                    _no_accept_snapshot(), data)
                row = sanitized["cells"]["tak"]["norm"]
                self.assertIsNone(row["jvm_temurin"])
                self.assertIsNone(row["jvm_graalvm"])

    def test_direct_measured_without_sha_refused(self) -> None:
        data = _scaling_data("direct-measured", "direct-measured")
        sanitized = pd.sanitize_scaling_data_for_render(
            _no_accept_snapshot(), data)
        row = sanitized["cells"]["tak"]["fast"]
        self.assertIsNone(row["jvm_temurin"])
        self.assertIsNone(row["jvm_graalvm"])

    def test_gated_renders_survive_empty_and_malformed_data(self) -> None:
        snapshot = _no_accept_snapshot()
        for bad in ({}, {"programs": [], "cells": {}},
                    {"programs": ["tak"], "cells": "nope"},
                    {"programs": ["tak"],
                     "cells": {"tak": {"fast": "nope"}}}):
            with self.subTest(bad=bad):
                md = pd.render_nofib_scaling_gated_md(snapshot, bad)
                self.assertIn("NoFib input-size / time scaling", md)
                html = pd.render_nofib_scaling_gated_html(snapshot, bad)
                self.assertIn('<section id="nofib-scaling">', html)

    def test_quarantine_md_without_scaling_data_fails_closed(self) -> None:
        data = _scaling_data("direct-measured", "direct-measured",
                             temurin_extra={
                                 "canonical_source_sha256": _CANONICAL_SHA},
                             graalvm_extra={
                                 "canonical_source_sha256": _CANONICAL_SHA})
        md = render_nofib_scaling_md(_no_accept_snapshot(), data)
        quarantined = pd.quarantine_scaling_md_rows(
            md, _no_accept_snapshot())
        self.assertNotIn("0.384", quarantined)
        self.assertNotIn("0.622", quarantined)
        self.assertIn(pd.QUARANTINE_TEXT, quarantined)


if __name__ == "__main__":
    unittest.main()
