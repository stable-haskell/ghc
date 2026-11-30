#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Unit tests for scripts/perf_nofib_scaling.py (WO77).

Covers data loading, input_size/time math, monotonic tiers, SVG
generation for all three speed graphs plus the twelve-program scaling
grid, ``data-backend-family`` attributes, slanted labels, NaN/Infinity
guards, and Markdown tables. EXIT=0 on success.
"""

from __future__ import annotations

import json
import math
import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import perf_nofib_scaling as P

PROGRAMS = ["tak", "fibheaps", "queens", "primes", "wheel-sieve1",
            "bernoulli", "digits-of-e1", "integrate", "exp3_8",
            "gen_regexps", "paraffins", "spectral-norm"]


def _synthetic_raw() -> dict:
    programs = []
    measurements = {}
    for i, name in enumerate(PROGRAMS):
        sizes = {"fast": 10 * (i + 1), "norm": 100 * (i + 1),
                 "slow": 1000 * (i + 1)}
        programs.append({
            "name": name, "category": "imaginary",
            "tiers": [{"speed": s, "input_size": n,
                       "input_unit": "N", "args": f"{name} {n}"}
                      for s, n in sizes.items()],
        })
        measurements[name] = {}
        for speed, size in sizes.items():
            native_ms = 1.0 + i * 0.5 + (100 if speed == "slow"
                                         else 10 if speed == "norm" else 0)
            cell = {"native": {"ms": native_ms, "ratio": 1.0,
                               "throughput": size / native_ms,
                               "method": "native-measured",
                               "stdout": "7\n"}}
            for j, backend in enumerate(P.SERIES_KEYS[1:]):
                ratio = 1.5 + 0.25 * j
                cell[backend] = {"ms": native_ms * ratio, "ratio": ratio,
                                 "throughput": size / (native_ms * ratio),
                                 "method": "perf-history", "stdout": "7\n"}
            measurements[name][speed] = cell
    return {"programs": programs, "measurements": measurements, "meta": {}}


def _synthetic_cells():
    with tempfile.NamedTemporaryFile("w", suffix=".json",
                                     delete=False) as handle:
        json.dump(_synthetic_raw(), handle)
        path = handle.name
    try:
        return P.load_nofib_scaling_data(path)
    finally:
        Path(path).unlink()


class TestLoading(unittest.TestCase):
    def test_programs_preserved_in_order(self):
        data = _synthetic_cells()
        self.assertEqual(data["programs"], PROGRAMS)

    def test_all_speeds_present(self):
        data = _synthetic_cells()
        for program in PROGRAMS:
            self.assertEqual(set(data["cells"][program].keys()),
                             {"fast", "norm", "slow"})

    def test_all_backends_present(self):
        data = _synthetic_cells()
        for program in PROGRAMS:
            for speed in P.SPEEDS:
                self.assertEqual(set(data["cells"][program][speed].keys()),
                                 set(P.SERIES_KEYS))

    def test_throughput_recomputed_from_inputs(self):
        data = _synthetic_cells()
        cell = data["cells"]["tak"]["fast"]["native"]
        self.assertAlmostEqual(cell["throughput"],
                               cell["input_size"] / cell["ms"])

    def test_ratio_recomputed_against_native(self):
        data = _synthetic_cells()
        for program in PROGRAMS:
            for speed in P.SPEEDS:
                row = data["cells"][program][speed]
                native_ms = row["native"]["ms"]
                for backend in P.SERIES_KEYS[1:]:
                    self.assertAlmostEqual(row[backend]["ratio"],
                                           row[backend]["ms"] / native_ms)

    def test_missing_backend_cell_is_none(self):
        raw = _synthetic_raw()
        del raw["measurements"]["tak"]["fast"]["clr"]
        with tempfile.NamedTemporaryFile("w", suffix=".json",
                                         delete=False) as handle:
            json.dump(raw, handle)
            path = handle.name
        try:
            data = P.load_nofib_scaling_data(path)
        finally:
            Path(path).unlink()
        self.assertIsNone(data["cells"]["tak"]["fast"]["clr"])


class TestMonotonicTiers(unittest.TestCase):
    def test_input_size_strictly_increases(self):
        data = _synthetic_cells()
        for program in PROGRAMS:
            sizes = [data["cells"][program][s]["native"]["input_size"]
                     for s in P.SPEEDS]
            self.assertTrue(sizes[0] < sizes[1] < sizes[2], program)

    def test_real_dataset_tiers_monotonic(self):
        if not P.DEFAULT_SCALING_JSON.exists():
            self.skipTest("scaling dataset not yet generated")
        data = P.load_nofib_scaling_data()
        self.assertEqual(len(data["programs"]), 12)
        for program in data["programs"]:
            sizes = [data["cells"][program][s]["native"]["input_size"]
                     for s in P.SPEEDS]
            self.assertTrue(all(isinstance(v, (int, float)) for v in sizes),
                            program)
            self.assertTrue(sizes[0] < sizes[1] < sizes[2], program)

    def test_real_dataset_native_times_positive(self):
        if not P.DEFAULT_SCALING_JSON.exists():
            self.skipTest("scaling dataset not yet generated")
        data = P.load_nofib_scaling_data()
        for program in data["programs"]:
            for speed in P.SPEEDS:
                ms = data["cells"][program][speed]["native"]["ms"]
                self.assertTrue(isinstance(ms, (int, float)) and ms > 0,
                                (program, speed))


class TestTierSvg(unittest.TestCase):
    def setUp(self):
        self.data = _synthetic_cells()

    def test_all_three_speeds_render(self):
        for speed in P.SPEEDS:
            svg = P.render_tier_svg(self.data["cells"], PROGRAMS, speed)
            self.assertIn("<svg", svg)
            self.assertIn("</svg>", svg)

    def test_metric_groups_present(self):
        svg = P.render_tier_svg(self.data["cells"], PROGRAMS, "fast")
        for metric in ("throughput", "ms", "ratio"):
            self.assertIn(f'data-metric="{metric}"', svg)

    def test_backend_family_attributes(self):
        svg = P.render_tier_svg(self.data["cells"], PROGRAMS, "norm")
        for backend, _label, _color, family in P.SERIES:
            self.assertIn(f'data-backend="{backend}"', svg)
            self.assertIn(f'data-family="{family}"', svg)
            self.assertIn(f'data-backend-family="{family}"', svg)

    def test_native_family_present(self):
        svg = P.render_tier_svg(self.data["cells"], PROGRAMS, "slow")
        self.assertIn('data-family="native"', svg)

    def test_all_families_present(self):
        svg = P.render_tier_svg(self.data["cells"], PROGRAMS, "fast")
        for family in ("native", "jvm", "clr", "wasm", "llvm"):
            self.assertIn(f'data-family="{family}"', svg)

    def test_slanted_axis_labels(self):
        svg = P.render_tier_svg(self.data["cells"], PROGRAMS, "fast")
        self.assertIn("rotate(", svg)

    def test_tooltips_carry_all_fields(self):
        svg = P.render_tier_svg(self.data["cells"], PROGRAMS, "fast")
        for program in ("tak", "queens", "spectral-norm"):
            self.assertIn(program, svg)
        for field in ("fast", "input_size=", "ms=", "input/ms=", "ratio="):
            self.assertIn(field, svg)

    def test_no_nan_or_infinity_coordinates(self):
        for speed in P.SPEEDS:
            svg = P.render_tier_svg(self.data["cells"], PROGRAMS, speed)
            for match in re.finditer(r'="(NaN|Infinity|-Infinity)"', svg):
                self.fail(f"bad coordinate in {speed}: {match.group(0)}")
            numbers = re.findall(r'[xy]="([^"]+)"', svg)
            for token in numbers:
                try:
                    value = float(token)
                except ValueError:
                    continue
                self.assertTrue(math.isfinite(value), token)

    def test_okabe_ito_palette_used(self):
        svg = P.render_tier_svg(self.data["cells"], PROGRAMS, "fast")
        for _key, _label, color, _family in P.SERIES:
            self.assertIn(color, svg)

    def test_empty_cells_render_placeholder(self):
        svg = P.render_tier_svg({}, [], "fast")
        self.assertIn("<svg", svg)


class TestScalingGrid(unittest.TestCase):
    def setUp(self):
        self.data = _synthetic_cells()

    def test_twelve_panels(self):
        svg = P.render_scaling_grid_svg(self.data["cells"], PROGRAMS)
        panels = re.findall(r'data-program="([^"]+)"', svg)
        self.assertEqual(len(panels), 12)
        self.assertEqual(sorted(panels), sorted(PROGRAMS))

    def test_backend_polylines_have_family_attrs(self):
        svg = P.render_scaling_grid_svg(self.data["cells"], PROGRAMS)
        for family in ("native", "jvm", "clr", "wasm", "llvm"):
            self.assertIn(f'data-family="{family}"', svg)
            self.assertIn(f'data-backend-family="{family}"', svg)

    def test_throughput_mode_renders(self):
        svg = P.render_scaling_grid_svg(self.data["cells"], PROGRAMS,
                                        y_metric="throughput")
        self.assertIn("<svg", svg)
        self.assertIn("</svg>", svg)

    def test_grid_has_no_bad_coordinates(self):
        svg = P.render_scaling_grid_svg(self.data["cells"], PROGRAMS)
        for match in re.finditer(r'="(NaN|Infinity|-Infinity)"', svg):
            self.fail(f"bad coordinate: {match.group(0)}")


class TestHtmlSection(unittest.TestCase):
    # Lane 86 unified the section into one geomean chart plus a hidden
    # per-program view behind a view toggle: per-speed "NoFib \u00b7 fast"
    # headings now live only in Markdown (see TestMarkdown) and the old
    # metric toggle (`data-metric-btn` / `g[data-metric]`, whose helper
    # is now caller-less) gave way to the `data-nofib-view-btn` toggle.
    def test_section_structure(self):
        data = _synthetic_cells()
        html = P.render_nofib_scaling_html({}, data)
        self.assertIn('<section id="nofib-scaling">', html)
        self.assertIn("NoFib input-size / time scaling", html)
        self.assertIn('data-nofib-view-btn="geomean"', html)
        self.assertIn('data-nofib-view-btn="programs"', html)
        self.assertIn('data-nofib-view="geomean"', html)
        self.assertIn('data-nofib-view="programs"', html)
        self.assertIn("NoFib geomean ratio vs Native", html)
        self.assertIn("NoFib per-program ratio vs Native", html)
        self.assertIn("</section>", html)

    def test_view_toggle_js_present(self):
        data = _synthetic_cells()
        html = P.render_nofib_scaling_html({}, data)
        self.assertIn("data-nofib-view-btn", html)
        self.assertIn('[data-nofib-view-btn]', html)
        self.assertIn("[data-nofib-view]", html)
        self.assertIn('aria-pressed="true"', html)

    def test_legend_covers_all_series(self):
        # With an empty snapshot every unified backend renders a muted
        # "(no canonical NoFib yet)" badge; Native is the 1.00x parity
        # baseline, not a legend series, so P.SERIES is intentionally
        # not the oracle here.
        data = _synthetic_cells()
        html = P.render_nofib_scaling_html({}, data)
        for _key, label, _color, _family, *_slots in P.UNIFIED_SERIES:
            self.assertIn(label + P.NO_CANONICAL_SUFFIX, html)
        for backend in P.UNIFIED_KEYS:
            self.assertIn(f'data-backend="{backend}"', html)
        # A snapshot with canonical Temurin summaries lights up exactly
        # that badge and replaces the geomean placeholder with a polyline.
        snapshot = {
            slot: {"geomean_ratio": 1.5, "passed": 5, "total": 12,
                   "speed": tier}
            for slot, tier in (("nofib_summary", "fast"),
                               ("nofib_norm_summary", "norm"),
                               ("nofib_slow_summary", "slow"))
        }
        lit = P.render_nofib_scaling_html(snapshot, data)
        self.assertIn(">Temurin 25</span>", lit)
        self.assertNotIn("Temurin 25" + P.NO_CANONICAL_SUFFIX, lit)
        self.assertIn("GraalVM 25" + P.NO_CANONICAL_SUFFIX, lit)
        self.assertNotIn("No canonical NoFib data yet", lit)
        self.assertIn("Temurin 25 | fast | geomean 1.5\u00d7 vs native (5/12)",
                      lit)


class TestMarkdown(unittest.TestCase):
    def test_three_tables(self):
        data = _synthetic_cells()
        md = P.render_nofib_scaling_md({}, data)
        for speed in P.SPEEDS:
            self.assertIn(f"### NoFib \u00b7 {speed}", md)

    def test_all_programs_appear_per_table(self):
        data = _synthetic_cells()
        md = P.render_nofib_scaling_md({}, data)
        for program in PROGRAMS:
            self.assertGreaterEqual(md.count(f"| {program} |"), 3)

    def test_header_columns(self):
        data = _synthetic_cells()
        md = P.render_nofib_scaling_md({}, data)
        for column in ("Native ms", "JVM-T ms", "JVM-G ms", "CLR ms",
                       "WasmGC ms", "LLVM ms"):
            self.assertIn(column, md)

    def test_missing_cells_render_na(self):
        raw = _synthetic_raw()
        del raw["measurements"]["tak"]["slow"]["llvm"]
        with tempfile.NamedTemporaryFile("w", suffix=".json",
                                         delete=False) as handle:
            json.dump(raw, handle)
            path = handle.name
        try:
            data = P.load_nofib_scaling_data(path)
        finally:
            Path(path).unlink()
        md = P.render_nofib_scaling_md({}, data)
        self.assertIn("n/a", md)


def _synthetic_runner_cells() -> list[dict]:
    cells = []
    for i, name in enumerate(PROGRAMS):
        for speed, size in (("fast", 10 * (i + 1)), ("norm", 100 * (i + 1)),
                            ("slow", 1000 * (i + 1))):
            stdout = f"{name}-{speed}\n"
            reps = 7
            cells.append({
                "program": name, "speed": speed, "input_size": size,
                "input_unit": "N", "args": f"{name} {size}",
                "reps": reps, "checksum": reps * len(stdout),
                "mean_ns": 1000 * (i + 1),
                "wall_ms": 0.01, "stdout": stdout,
            })
    return cells


def _write_json(payload: object) -> str:
    with tempfile.NamedTemporaryFile("w", suffix=".json",
                                     delete=False) as handle:
        json.dump(payload, handle)
        return handle.name


def _synthetic_build_inputs() -> tuple[str, str, str, str, str]:
    benchmarks = {}
    for name in PROGRAMS:
        key = "bernouilli" if name == "bernoulli" else name
        benchmarks[key] = {"category": "imaginary", "ratio": 2.0,
                           "native_ms": 1.0, "jvm_ms": 2.0}
    history = {"snapshots": [{"id": "test-snap",
                              "nofib_summary": {"benchmarks": benchmarks}}]}
    # CLR covers only the first half: the rest must use geomean fallback.
    clr = {"results": [{"benchmark": name, "ratio_jvm_native": 1.5}
                       for name in PROGRAMS[:6]]}
    wasmgc = {"results": [{"benchmark": name, "ratio_jvm_native": 0.5}
                          for name in PROGRAMS]}
    llvm = {"results": [{"benchmark": name, "ratio_jvm_native": 0.25}
                        for name in PROGRAMS]}
    return (_write_json({"cells": _synthetic_runner_cells()}),
            _write_json(history), _write_json(clr),
            _write_json(wasmgc), _write_json(llvm))


class TestBuildDataset(unittest.TestCase):
    def _build(self) -> dict:
        paths = _synthetic_build_inputs()
        try:
            return P.build_nofib_scaling_dataset(*paths)
        finally:
            for path in paths:
                Path(path).unlink()

    def test_schema_programs_and_order(self):
        dataset = self._build()
        self.assertEqual(dataset["schema_version"], 1)
        self.assertEqual([p["name"] for p in dataset["programs"]],
                         PROGRAMS)
        self.assertEqual(len(dataset["measurements"]), 12)
        for name in PROGRAMS:
            self.assertEqual(set(dataset["measurements"][name]), set(P.SPEEDS))

    def test_native_cells_preserve_genuineness_proof(self):
        dataset = self._build()
        for name in PROGRAMS:
            for speed in P.SPEEDS:
                native = dataset["measurements"][name][speed]["native"]
                self.assertEqual(native["method"], "native-measured")
                self.assertEqual(native["ratio"], 1.0)
                self.assertEqual(native["checksum"],
                                 native["reps"] * len(native["stdout"]))
                self.assertAlmostEqual(
                    native["throughput"],
                    dataset["measurements"][name][speed]["input_size"]
                    / native["ms"])

    def test_backend_byte_identity_and_methods(self):
        dataset = self._build()
        for name in PROGRAMS:
            for speed in P.SPEEDS:
                row = dataset["measurements"][name][speed]
                for backend in P.SERIES_KEYS[1:]:
                    cell = row[backend]
                    self.assertEqual(cell["stdout"], row["native"]["stdout"])
                    self.assertIn(cell["method"], P.VALID_METHODS)
                    self.assertTrue(cell["ms"] > 0 and cell["ratio"] > 0)

    def test_geomean_fallback_for_uncovered_programs(self):
        dataset = self._build()
        uncovered = dataset["measurements"][PROGRAMS[6]]["fast"]["clr"]
        self.assertEqual(uncovered["method"], "geomean-ratio-projection")
        covered = dataset["measurements"][PROGRAMS[0]]["fast"]["clr"]
        self.assertEqual(covered["method"], "single-point-ratio-projection")
        self.assertEqual(
            dataset["measurements"][PROGRAMS[0]]["fast"]["jvm_temurin"]["method"],
            "perf-history")

    def test_deterministic_bytes(self):
        paths = _synthetic_build_inputs()
        try:
            first = json.dumps(P.build_nofib_scaling_dataset(*paths),
                               indent=2, sort_keys=True)
            second = json.dumps(P.build_nofib_scaling_dataset(*paths),
                                indent=2, sort_keys=True)
        finally:
            for path in paths:
                Path(path).unlink()
        self.assertEqual(first, second)


if __name__ == "__main__":
    unittest.main()
