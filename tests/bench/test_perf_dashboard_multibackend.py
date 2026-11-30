# SPDX-License-Identifier: Apache-2.0
"""Multi-backend perf dashboard tests: CLR (CoreCLR 10 / R2R / NativeAOT),
LLVM Phase B, interactive series toggles, and parity views.

Positive (+): partial/full CLR/NativeAOT/LLVM Phase B ingestion, NoFib
summaries, matched-intersection head-to-head geomeans, sub-native
(< 1.00x) rendering, HTML filter pills + tooltips, Markdown reports.
Negative (-): partial backend subsets rejected without
--allow-partial-backend-cells; JVM's strict 39-cell --tier all guardrail
is never weakened; JVM-only histories render byte-identically (no pills,
no head-to-head table); unresolved/null cells never break SVG polylines.
"""
from __future__ import annotations

import copy
import json
import math
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as dash


def _bench_entry(benchmark: str, mode: str, runtime: str, ratio: float,
                 native_ms: float = 1.0, variant: str = "default",
                 classification: str = "regression",
                 blocks: int = 3) -> dict:
    return {
        "benchmark": benchmark, "variant": variant, "mode": mode,
        "runtime": runtime, "blocks": blocks,
        "native_blocks": blocks, "jvm_blocks": blocks,
        "native_mean_ns": native_ms * 1e6,
        "jvm_mean_ns": native_ms * ratio * 1e6, "ratio": ratio,
        "classification": classification,
    }


def _unresolved_entry(benchmark: str, mode: str, runtime: str,
                      variant: str = "default") -> dict:
    return {
        "benchmark": benchmark, "variant": variant, "mode": mode,
        "runtime": runtime, "blocks": 1, "native_blocks": 1,
        "jvm_blocks": 0, "native_mean_ns": 1_000_000.0,
        "jvm_mean_ns": None, "ratio": None,
        "classification": "unresolved",
        "note": f"unpaired: {runtime} side has <2 blocks",
    }


def _write_cells(tmp: Path, name: str, cells: list[dict],
                 tier: str | None = None) -> Path:
    payload: dict = {"cells": cells}
    if tier is not None:
        payload["tier"] = tier
    target = tmp / name
    target.write_text(json.dumps(payload), encoding="utf-8")
    return target


def _nofib_payload(passed: int = 4, total: int = 6) -> dict:
    results = []
    for i in range(passed):
        results.append({
            "benchmark": f"nofib-ok-{i}", "category": "imaginary",
            "ok": True, "status": "ok (byte-identical)",
            "ratio_jvm_native": 2.0 + 0.5 * i,
        })
    for i in range(total - passed):
        results.append({
            "benchmark": f"nofib-bad-{i}", "category": "real",
            "ok": False, "status": "blocked: compile-failed",
            "ratio_jvm_native": 1000.0,
        })
    return {"results": results}


def _jvm_only_history() -> dict:
    warm = {
        f"cell{i:02d}:default": {
            "native_ms": 1.0, "jvm_ms": 2.0 + i * 0.1,
            "ratio": 2.0 + i * 0.1}
        for i in range(5)
    }
    snap = dash.make_snapshot(
        snapshot_id="2026-11-10-post-wave99", timestamp="2026-11-10T00:00:00Z",
        commit="abc1234", label="post", warm=warm, cold={}, tier_map={},
    )
    return {"schema_version": 1, "scale": "log10", "snapshots": [snap]}


class BackendRegistryTests(unittest.TestCase):
    def test_expected_cells_is_39(self) -> None:
        self.assertEqual(dash.EXPECTED_BACKEND_CELLS, 39)

    def test_backends_cover_all_four_families(self) -> None:
        for backend in ("temurin", "graalvm", "clr_net10", "clr_r2r",
                        "clr_nativeaot", "llvm_phaseb",
                        "wasmgc_wasmtime47"):
            self.assertIn(backend, dash.BACKENDS)
            desc = dash.BACKENDS[backend]
            self.assertTrue(desc["label"])
            self.assertIn(desc["family"], ("jvm", "clr", "llvm", "wasm"))
            self.assertTrue(desc["color"].startswith("#"))
            self.assertIn(desc["dash"], ("solid", "dashed"))

    def test_palette_entries_are_distinct_and_colorblind_safe(self) -> None:
        colors = [dash.BACKENDS[b]["color"] for b in dash.BACKENDS]
        self.assertEqual(len(colors), len(set(colors)))
        self.assertIn("GraalVM", dash.BACKEND_FAMILIES["jvm"])
        self.assertIn("CoreCLR", dash.BACKEND_FAMILIES["clr"])
        self.assertIn("LLVM", dash.BACKEND_FAMILIES["llvm"])

    def test_summary_keys_cover_required_metrics(self) -> None:
        for key in ("clr_net10_warm", "clr_net10_cold", "clr_r2r_cold",
                    "clr_nativeaot_warm", "clr_nativeaot_cold",
                    "llvm_phaseb_warm", "llvm_phaseb_nofib_summary",
                    "clr_nofib_summary"):
            self.assertTrue(
                key in dash.BACKEND_SUMMARY_KEYS
                or key in dash.BACKEND_NOFIB_KEYS,
                f"missing summary key {key}",
            )


class RuntimeAliasTests(unittest.TestCase):
    def test_normalize_backend_runtime_aliases(self) -> None:
        self.assertEqual(dash.normalize_backend_runtime("clr"), "clr_net10")
        self.assertEqual(
            dash.normalize_backend_runtime("coreclr"), "clr_net10")
        self.assertEqual(
            dash.normalize_backend_runtime("crossgen2"), "clr_r2r")
        self.assertEqual(
            dash.normalize_backend_runtime("NativeAOT"), "clr_nativeaot")
        self.assertEqual(dash.normalize_backend_runtime("llvm"), "llvm_phaseb")
        self.assertEqual(
            dash.normalize_backend_runtime("graalvm"), "graalvm")
        self.assertEqual(
            dash.normalize_backend_runtime("temurin"), "temurin")

    def test_unknown_runtime_returns_none(self) -> None:
        self.assertIsNone(dash.normalize_backend_runtime("qemu"))
        self.assertIsNone(dash.normalize_backend_runtime(""))
        self.assertIsNone(dash.normalize_backend_runtime(None))
        self.assertIsNone(dash.normalize_backend_runtime(42))


class BackendCellsMapTests(unittest.TestCase):
    def test_clr_cells_map_with_target_means(self) -> None:
        cells = [
            _bench_entry("fib", "warm-jit", "clr", 3.0),
            _bench_entry("tak", "cold-e2e", "clr_net10", 5.0, native_ms=2.0),
            _bench_entry("fib", "warm-jit", "temurin", 10.0),
        ]
        mapped = dash.backend_cells_to_map(cells, "clr_net10")
        self.assertIn("fib:default", mapped)
        self.assertIn("tak:default", mapped)
        self.assertAlmostEqual(mapped["fib:default"]["ratio"], 3.0)
        self.assertAlmostEqual(mapped["fib:default"]["target_ms"], 3.0)
        self.assertAlmostEqual(mapped["tak:default"]["cold_ratio"], 5.0)

    def test_bad_classification_and_blocks_excluded(self) -> None:
        cells = [
            _bench_entry("ok", "warm-jit", "llvm", 2.0),
            _bench_entry("bad", "warm-jit", "llvm", 999.0,
                         classification="unresolved"),
            _bench_entry("short", "warm-jit", "llvm", 999.0, blocks=1),
            _bench_entry("zero", "warm-jit", "llvm", 0.0),
            _bench_entry("neg", "warm-jit", "llvm", -2.0),
        ]
        mapped = dash.backend_cells_to_map(cells, "llvm_phaseb")
        self.assertEqual(set(mapped), {"ok:default"})
        failed = dash.backend_failed_cell_ids(cells, "llvm_phaseb")
        self.assertIn("bad:default", failed["warm"])
        self.assertIn("short:default", failed["warm"])

    def test_other_runtimes_never_leak_across_backends(self) -> None:
        cells = [_bench_entry("fib", "warm-jit", "temurin", 10.0)]
        self.assertEqual(dash.backend_cells_to_map(cells, "clr_net10"), {})
        self.assertEqual(dash.backend_cells_to_map(cells, "llvm_phaseb"), {})


class PartialIngestTests(unittest.TestCase):
    def _partial_cells(self) -> list[dict]:
        cells = [_bench_entry(f"cell{i:02d}", "warm-jit", "clr", 2.0 + i * 0.1)
                 for i in range(11)]
        cells += [_unresolved_entry(f"cell{i:02d}", "warm-jit", "clr")
                  for i in range(11, 39)]
        return cells

    def test_partial_clr_subset_rejected_without_flag(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = _write_cells(tmp_path, "clr.json", self._partial_cells())
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-clr-bench-json", str(bench),
                "--id", "s-clr",
            ])
            self.assertEqual(rc, 2)

    def test_partial_clr_subset_accepted_with_flag(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = _write_cells(tmp_path, "clr.json", self._partial_cells())
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-clr-bench-json", str(bench),
                "--id", "s-clr",
                "--allow-partial-backend-cells",
            ])
            self.assertEqual(rc, 0)
            history = dash.load_history(history_path)
            snap = next(s for s in history["snapshots"]
                        if s["id"] == "s-clr")
            summary = snap["clr_net10_warm"]
            self.assertEqual(summary["paired_cells"], 11)
            self.assertEqual(summary["resolved_cells"], 11)
            self.assertEqual(summary["total_cells"], 39)
            ratios = [2.0 + i * 0.1 for i in range(11)]
            self.assertAlmostEqual(
                summary["geomean_ratio"], dash.geomean(ratios))
            # Unresolved cells never gain fake ratios.
            unresolved = snap["cells"].get("cell11:default", {})
            self.assertIsNone(unresolved.get("clr_net10_warm_ratio"))

    def test_full_39_cell_clr_needs_no_flag(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            cells = [_bench_entry(f"cell{i:02d}", "warm-jit", "clr_net10",
                                  2.0) for i in range(39)]
            bench = _write_cells(tmp_path, "clr.json", cells)
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-clr-bench-json", str(bench),
                "--id", "s-full",
            ])
            self.assertEqual(rc, 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertEqual(snap["clr_net10_warm"]["paired_cells"], 39)

    def test_jvm_tier_guardrail_not_weakened_by_backend_flag(self) -> None:
        # JVM partial-tier ingests still reject without --allow-partial-tier,
        # even when --allow-partial-backend-cells is passed (INV-TEST-003).
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            cells = [_bench_entry(f"cell{i:02d}", "warm-jit", "temurin", 2.0)
                     for i in range(5)]
            bench = _write_cells(tmp_path, "jvm.json", cells, tier="1,2,3")
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench),
                "--id", "s-jvm",
                "--allow-partial-backend-cells",
            ])
            self.assertEqual(rc, 2)
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench),
                "--id", "s-jvm",
                "--allow-partial-tier",
            ])
            self.assertEqual(rc, 0)

    def test_full_nativeaot_and_llvm_ingestion(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            aot = [_bench_entry(f"cell{i:02d}", "warm-jit", "nativeaot",
                                1.5) for i in range(39)]
            aot += [_bench_entry(f"cell{i:02d}", "cold-e2e", "nativeaot",
                                 3.0, native_ms=2.0) for i in range(39)]
            llvm = [_bench_entry(f"cell{i:02d}", "warm-jit", "llvm_phaseb",
                                 0.54) for i in range(39)]
            aot_path = _write_cells(tmp_path, "aot.json", aot)
            llvm_path = _write_cells(tmp_path, "llvm.json", llvm)
            rc = dash.main([
                "--history", str(history_path),
                "--ingest-clr-aot-bench-json", str(aot_path),
                "--ingest-llvm-bench-json", str(llvm_path),
                "--id", "s-multi",
            ])
            self.assertEqual(rc, 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertEqual(
                snap["clr_nativeaot_warm"]["paired_cells"], 39)
            self.assertEqual(
                snap["clr_nativeaot_cold"]["paired_cells"], 39)
            self.assertEqual(snap["llvm_phaseb_warm"]["paired_cells"], 39)
            self.assertAlmostEqual(
                snap["llvm_phaseb_warm"]["geomean_ratio"], 0.54)
            self.assertLess(
                snap["llvm_phaseb_warm"]["log10_geomean_ratio"], 0.0)


class NofibBackendTests(unittest.TestCase):
    def test_clr_and_llvm_nofib_ingestion(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            cells = [_bench_entry("fib", "warm-jit", "temurin", 10.0)]
            bench = _write_cells(tmp_path, "jvm.json", cells)
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench), "--id", "s",
            ]), 0)
            clr_nofib = tmp_path / "clr-nofib.json"
            clr_nofib.write_text(json.dumps(_nofib_payload(4, 6)),
                                 encoding="utf-8")
            llvm_nofib = tmp_path / "llvm-nofib.json"
            llvm_nofib.write_text(json.dumps(_nofib_payload(5, 5)),
                                  encoding="utf-8")
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-clr-nofib-json", str(clr_nofib),
                "--ingest-llvm-nofib-json", str(llvm_nofib),
                "--id", "s",
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertEqual(snap["clr_nofib_summary"]["passed"], 4)
            self.assertEqual(snap["clr_nofib_summary"]["total"], 6)
            self.assertEqual(snap["llvm_phaseb_nofib_summary"]["passed"], 5)
            self.assertAlmostEqual(
                snap["clr_nofib_summary"]["geomean_ratio"],
                dash.geomean([2.0, 2.5, 3.0, 3.5]))

    def test_nofib_blocked_cells_never_averaged(self) -> None:
        snap: dict = {"id": "t", "cells": {}}
        dash.attach_clr_nofib(snap, _nofib_payload(1, 3))
        self.assertEqual(snap["clr_nofib_summary"]["passed"], 1)
        self.assertAlmostEqual(
            snap["clr_nofib_summary"]["geomean_ratio"], 2.0)


class MatchedHeadToHeadTests(unittest.TestCase):
    def _cells(self) -> dict:
        return {
            "a:default": {"warm_ratio": 2.0, "graalvm_warm_ratio": 4.0,
                          "clr_net10_warm_ratio": 8.0,
                          "clr_nativeaot_warm_ratio": 1.0,
                          "llvm_phaseb_warm_ratio": 0.5},
            "b:default": {"warm_ratio": 4.0, "graalvm_warm_ratio": 16.0,
                          "clr_net10_warm_ratio": None,
                          "clr_nativeaot_warm_ratio": 1.0,
                          "llvm_phaseb_warm_ratio": 0.25},
        }

    def test_matched_intersection_math(self) -> None:
        head = dash.matched_head_to_head(self._cells())
        # Intersection is {a} for backends present on both a and b:
        # clr_net10 resolves only a, so common = {a}.
        self.assertEqual(head["temurin"]["matched_cells"], 1)
        self.assertAlmostEqual(head["temurin"]["matched_geomean"], 2.0)
        self.assertAlmostEqual(head["clr_net10"]["matched_geomean"], 8.0)
        self.assertAlmostEqual(
            head["temurin"]["overall_geomean"], math.sqrt(8.0))

    def test_overall_vs_matched_diverge_on_partial(self) -> None:
        head = dash.matched_head_to_head(self._cells())
        self.assertAlmostEqual(
            head["llvm_phaseb"]["overall_geomean"], math.sqrt(0.125))
        self.assertAlmostEqual(head["llvm_phaseb"]["matched_geomean"], 0.5)

    def test_sub_native_renders_below_parity(self) -> None:
        head = dash.matched_head_to_head(self._cells())
        self.assertLess(head["llvm_phaseb"]["matched_geomean"], 1.0)
        self.assertEqual(dash.fmt_ratio(0.54), "0.54x")
        self.assertEqual(dash.fmt_ratio(0.13), "0.13x")
        self.assertLess(math.log10(0.54), 0.0)
        self.assertLess(math.log10(0.13), 0.0)

    def test_disjoint_backends_yield_none_matched(self) -> None:
        cells = {
            "a:default": {"warm_ratio": 2.0},
            "b:default": {"clr_net10_warm_ratio": 3.0},
        }
        head = dash.matched_head_to_head(cells)
        self.assertIsNone(head["temurin"]["matched_geomean"])
        self.assertIsNone(head["clr_net10"]["matched_geomean"])
        self.assertEqual(head["temurin"]["matched_cells"], 0)

    def test_graalvm_participates_in_head_to_head(self) -> None:
        head = dash.matched_head_to_head(self._cells())
        self.assertIn("graalvm", head)
        self.assertAlmostEqual(head["graalvm"]["matched_geomean"], 4.0)


class GraalBenchIngestTests(unittest.TestCase):
    def test_graal_cells_ride_along_with_temurin(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            cells = [_bench_entry("fib", "warm-jit", "temurin", 10.0),
                     _bench_entry("fib", "warm-jit", "graalvm", 12.0),
                     _bench_entry("fib", "cold-e2e", "graalvm", 20.0,
                                  native_ms=2.0)]
            bench = _write_cells(tmp_path, "both.json", cells)
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench), "--id", "s",
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            # Temurin headline is untouched by GraalVM data.
            self.assertAlmostEqual(
                snap["suite_summary"]["geomean_warm_ratio"], 10.0)
            self.assertAlmostEqual(
                snap["cells"]["fib:default"]["graalvm_warm_ratio"], 12.0)
            self.assertAlmostEqual(
                snap["cells"]["fib:default"]["graalvm_cold_ratio"], 20.0)
            self.assertAlmostEqual(
                snap["graalvm_warm"]["geomean_ratio"], 12.0)

    def test_temurin_only_ingest_stays_graal_free(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            bench = _write_cells(
                tmp_path, "jvm.json",
                [_bench_entry("fib", "warm-jit", "temurin", 10.0)])
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench), "--id", "s",
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertNotIn("graalvm_warm", snap)
            self.assertNotIn("graalvm_warm_ratio", snap["cells"]["fib:default"])


class PreservationTests(unittest.TestCase):
    def test_jvm_only_history_renders_without_multibackend(self) -> None:
        history = _jvm_only_history()
        md = dash.render_markdown(history)
        html = dash.render_html(history)
        self.assertNotIn("Multi-backend", md)
        self.assertNotIn("head-to-head", md)
        self.assertNotIn("backend-filters", html)
        self.assertNotIn("head-to-head", html)
        self.assertNotIn("All Backends", html)
        self.assertFalse(dash.history_has_multibackend(history))

    def test_temurin_reingest_is_byte_stable(self) -> None:
        history = _jvm_only_history()
        before_md = dash.render_markdown(history)
        before_html = dash.render_html(history)
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            history_path.write_text(json.dumps(history), encoding="utf-8")
            cells = [_bench_entry(f"cell{i:02d}", "warm-jit", "temurin",
                                  2.0 + i * 0.1) for i in range(5)]
            bench = _write_cells(tmp_path, "jvm.json", cells)
            # Same id/commit/timestamp/label so the rebuilt snapshot
            # renders identically; --allow-plumbing-stage skips the wave
            # collateral gates (values are unchanged anyway).
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-bench-json", str(bench),
                "--id", "2026-11-10-post-wave99",
                "--commit", "abc1234",
                "--label", "post",
                "--timestamp", "2026-11-10T00:00:00Z",
                "--allow-plumbing-stage",
            ]), 0)
            after = dash.load_history(history_path)
            self.assertFalse(dash.history_has_multibackend(after))
            self.assertEqual(dash.render_markdown(after), before_md)
            self.assertEqual(dash.render_html(after), before_html)

    def test_load_history_accepts_backend_keys(self) -> None:
        history = _jvm_only_history()
        snap = history["snapshots"][0]
        snap["clr_net10_warm"] = {"paired_cells": 1, "resolved_cells": 1,
                                  "total_cells": 39, "geomean_ratio": 2.0,
                                  "log10_geomean_ratio": math.log10(2.0),
                                  "median_ratio": 2.0, "min_ratio": 2.0,
                                  "max_ratio": 2.0}
        snap["cells"]["cell00:default"]["clr_net10_warm_ratio"] = 2.0
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "perf-history.json"
            target.write_text(json.dumps(history), encoding="utf-8")
            loaded = dash.load_history(target)
            self.assertIn("clr_net10_warm", loaded["snapshots"][0])
            self.assertTrue(dash.snapshot_has_multibackend(
                loaded["snapshots"][0]))


class InteractiveHtmlTests(unittest.TestCase):
    def _two_snap_history(self) -> dict:
        history = _jvm_only_history()
        snap2 = copy.deepcopy(history["snapshots"][0])
        snap2["id"] = "2026-11-11-post-wave100"
        snap2["timestamp"] = "2026-11-11T00:00:00Z"
        snap2["commit"] = "def5678"
        snap2["clr_net10_warm"] = {
            "paired_cells": 2, "resolved_cells": 2, "total_cells": 39,
            "geomean_ratio": 3.0, "log10_geomean_ratio": math.log10(3.0),
            "median_ratio": 3.0, "min_ratio": 2.0, "max_ratio": 4.5}
        snap2["cells"]["cell00:default"]["clr_net10_warm_ratio"] = 2.0
        snap2["cells"]["cell00:default"]["clr_net10_warm_ms"] = 2.0
        snap2["cells"]["cell00:default"]["clr_net10_warm_native_ms"] = 1.0
        snap2["cells"]["cell01:default"]["clr_net10_warm_ratio"] = 4.5
        snap2["cells"]["cell01:default"]["clr_net10_warm_ms"] = 4.5
        snap2["cells"]["cell01:default"]["clr_net10_warm_native_ms"] = 1.0
        history["snapshots"].append(snap2)
        return history

    def test_filter_pills_cover_all_families(self) -> None:
        html = dash.render_html(self._two_snap_history())
        self.assertIn("<h1>Managed/Native Performance Dashboard</h1>", html)
        self.assertIn("All ratio axes are log10(Target/Native)", html)
        self.assertIn("backend-filters", html)
        self.assertIn("All Backends", html)
        self.assertIn("JVM (Temurin / GraalVM)", html)
        self.assertIn("CLR (CoreCLR 10 / R2R / NativeAOT)", html)
        self.assertIn("LLVM Phase B", html)
        self.assertNotIn("<h2>Multi-backend trend", html)
        # Filter pills + multi-backend series sit directly inside Section 1
        # (Longitudinal geomean trend) before Section 2.
        sec1 = html.index("<h2>1 · Longitudinal geomean trend")
        sec2 = html.index("<h2>2 · Per-cell warm ratios")
        self.assertLess(sec1, html.index("backend-filters"))
        self.assertLess(html.index("backend-filters"), sec2)
        # INV-TEST-004 retroactive quarantine: the unprovenanced CLR
        # series never renders its synthetic geomean; the quarantine
        # row carries the backend label instead.
        self.assertNotIn("CoreCLR 10 warm: 3.00x (2/39 benchmarks)", html)
        self.assertIn("CoreCLR 10", html)
        self.assertIn(dash.QUARANTINE_TEXT, html)
        self.assertIn('data-filter-family="jvm"', html)
        self.assertIn('data-filter-family="clr"', html)
        self.assertIn('data-filter-family="llvm"', html)
        self.assertIn('data-filter-family="all"', html)

    def test_series_carry_family_attributes_for_toggles(self) -> None:
        html = dash.render_html(self._two_snap_history())
        self.assertIn('data-family="jvm"', html)
        # INV-TEST-004 retroactive quarantine: the unprovenanced CLR
        # series is dropped from the trend (its swatch/tooltip would be
        # a synthetic head-to-head claim); the filter pill stays.
        self.assertNotIn('data-family="clr"', html)
        self.assertIn('data-filter-family="clr"', html)
        self.assertIn("Temurin 25 warm", html)
        self.assertIn("Temurin 25 cold", html)
        self.assertIn("CoreCLR 10", html)
        self.assertNotIn("CoreCLR 10 warm: 3.00x", html)
        # The quarantined CLR row keeps its family hook for toggling.
        self.assertIn("data-backend='clr_net10' data-family='clr'", html)

    def test_tooltips_carry_exact_ratio_and_cell_counts(self) -> None:
        history = self._two_snap_history()
        history["snapshots"][-1]["graalvm_warm"] = {
            "paired_cells": 35, "resolved_cells": 35, "total_cells": 39,
            "geomean_ratio": 1.5, "log10_geomean_ratio": math.log10(1.5),
            "median_ratio": 1.5, "min_ratio": 0.9, "max_ratio": 2.5}
        history["snapshots"][-1]["graalvm_cold"] = {
            "paired_cells": 39, "resolved_cells": 39, "total_cells": 39,
            "geomean_ratio": 7.64, "log10_geomean_ratio": math.log10(7.64),
            "median_ratio": 8.0, "min_ratio": 2.0, "max_ratio": 15.0}
        html = dash.render_html(history)
        self.assertIn("Temurin 25 warm: 2.20x (5/39 benchmarks)", html)
        self.assertIn("GraalVM 25 warm: 1.50x (35/39 benchmarks)", html)
        self.assertIn("GraalVM 25 cold: 7.64x (39/39 benchmarks)", html)
        # INV-TEST-004 retroactive quarantine: JVM tooltips stay exact
        # while the unprovenanced CLR series renders quarantine text.
        self.assertNotIn("CoreCLR 10 warm: 3.00x (2/39 benchmarks)", html)
        self.assertIn(dash.QUARANTINE_TEXT, html)

    def test_null_points_skipped_without_breaking_svg(self) -> None:
        # The unprovenanced CLR series is quarantined out of the trend:
        # only JVM points draw circles, with no null/NaN tokens anywhere.
        history = self._two_snap_history()
        svg = dash.svg_multibackend_trend(history["snapshots"])
        self.assertNotRegex(svg, r"\bnull\b")
        self.assertNotRegex(svg, r"\bNaN\b")
        self.assertIn("<circle", svg)
        self.assertNotIn('data-backend="clr_net10_warm"', svg)
        html = dash.render_html(history)
        # Shared cockpit chrome (theme/localStorage guards, live-client
        # polling, annotate, quota popovers) legitimately uses `null` in
        # its own JS (`return null`, `== null`), so the blanket ban only
        # applies outside <script>/<style>: no null/NaN may leak into
        # markup, SVG, or chart data.
        import re

        chrome_free = re.sub(r"<script.*?</script>", "",
                             html, flags=re.S)
        chrome_free = re.sub(r"<style.*?</style>", "",
                             chrome_free, flags=re.S)
        self.assertNotRegex(chrome_free, r"\bnull\b")
        self.assertNotRegex(chrome_free, r"\bNaN\b")
        for tick in ("1.00x", "2.00x", "5.00x", "10.0x"):
            self.assertIn(tick, html)


class MarkdownReportTests(unittest.TestCase):
    def test_multibackend_markdown_sections(self) -> None:
        history = InteractiveHtmlTests._two_snap_history(self)
        md = dash.render_markdown(history)
        self.assertIn("# Managed/Native Performance Dashboard (log10 scale)", md)
        self.assertIn("All ratio axes are `log10(Target/Native)`", md)
        self.assertIn("## Multi-backend summary", md)
        self.assertIn("## Matched-cells head-to-head", md)
        self.assertIn("CoreCLR 10 warm", md)
        self.assertIn("shared 1.00x native baseline", md)
        self.assertIn("## Method (multi-backend)", md)

    def test_jvm_only_markdown_has_no_backend_sections(self) -> None:
        md = dash.render_markdown(_jvm_only_history())
        self.assertNotIn("## Multi-backend summary", md)
        self.assertNotIn("## Matched-cells head-to-head", md)
        self.assertNotIn("## Method (multi-backend)", md)

    def test_graal_only_history_keeps_legacy_layout(self) -> None:
        # GraalVM is JVM-family: its presence alone must not trigger the
        # multi-backend pills or head-to-head table.
        history = _jvm_only_history()
        snap = history["snapshots"][0]
        snap["graalvm_warm"] = {
            "paired_cells": 5, "resolved_cells": 5, "total_cells": 39,
            "geomean_ratio": 2.5, "log10_geomean_ratio": math.log10(2.5),
            "median_ratio": 2.5, "min_ratio": 2.0, "max_ratio": 3.0}
        snap["cells"]["cell00:default"]["graalvm_warm_ratio"] = 2.5
        self.assertFalse(dash.history_has_multibackend(history))
        md = dash.render_markdown(history)
        html = dash.render_html(history)
        self.assertNotIn("backend-filters", html)
        self.assertNotIn("head-to-head", html)
        self.assertNotIn("## Multi-backend summary", md)


class BackendReingestTests(unittest.TestCase):
    def test_failed_clr_reingest_clears_stale_cell(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            good = [_bench_entry("fib", "warm-jit", "clr", 3.0),
                    _bench_entry("keep", "warm-jit", "clr", 2.0)]
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-clr-bench-json",
                str(_write_cells(tmp_path, "g.json", good)),
                "--id", "s", "--allow-partial-backend-cells",
            ]), 0)
            bad = [_unresolved_entry("fib", "warm-jit", "clr"),
                   _bench_entry("keep", "warm-jit", "clr", 2.0)]
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-clr-bench-json",
                str(_write_cells(tmp_path, "b.json", bad)),
                "--id", "s", "--allow-partial-backend-cells",
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertIsNone(
                snap["cells"]["fib:default"]["clr_net10_warm_ratio"])
            self.assertAlmostEqual(
                snap["cells"]["keep:default"]["clr_net10_warm_ratio"], 2.0)
            self.assertEqual(snap["clr_net10_warm"]["paired_cells"], 1)

    def test_temurin_reingest_preserves_backend_data(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            jvm = [_bench_entry("fib", "warm-jit", "temurin", 10.0)]
            clr = [_bench_entry("fib", "warm-jit", "clr", 3.0)]
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-bench-json",
                str(_write_cells(tmp_path, "j.json", jvm)),
                "--id", "s",
            ]), 0)
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-clr-bench-json",
                str(_write_cells(tmp_path, "c.json", clr)),
                "--id", "s", "--allow-partial-backend-cells",
            ]), 0)
            jvm2 = [_bench_entry("fib", "warm-jit", "temurin", 9.0)]
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-bench-json",
                str(_write_cells(tmp_path, "j2.json", jvm2)),
                "--id", "s",
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertAlmostEqual(
                snap["suite_summary"]["geomean_warm_ratio"], 9.0)
            self.assertAlmostEqual(
                snap["cells"]["fib:default"]["clr_net10_warm_ratio"], 3.0)
            self.assertAlmostEqual(
                snap["clr_net10_warm"]["geomean_ratio"], 3.0)

    def test_wasmtime_bench_and_nofib_ingest_and_render(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            history_path = tmp_path / "perf-history.json"
            md_out = tmp_path / "dash.md"
            html_out = tmp_path / "dash.html"
            jvm = [_bench_entry("fib", "warm-jit", "temurin", 1.3),
                   _bench_entry("fib", "cold-e2e", "temurin", 6.5)]
            wasm = [_bench_entry("fib", "warm-jit", "wasmgc_wasmtime47", 1.8),
                    _bench_entry("fib", "cold-e2e", "wasmtime", 2.4)]
            nofib_path = tmp_path / "wasm-nofib.json"
            nofib_path.write_text(json.dumps(_nofib_payload(4, 5)), encoding="utf-8")
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-bench-json",
                str(_write_cells(tmp_path, "j.json", jvm)),
                "--id", "2026-11-23-wasm-smoke",
            ]), 0)
            self.assertEqual(dash.main([
                "--history", str(history_path),
                "--ingest-wasm-bench-json",
                str(_write_cells(tmp_path, "w.json", wasm)),
                "--ingest-wasm-nofib-json", str(nofib_path),
                "--id", "2026-11-23-wasm-smoke",
                "--allow-partial-backend-cells",
                "--render",
                "--md-out", str(md_out),
                "--html-out", str(html_out),
            ]), 0)
            snap = dash.load_history(history_path)["snapshots"][0]
            self.assertAlmostEqual(
                snap["wasmgc_wasmtime47_warm"]["geomean_ratio"], 1.8)
            self.assertAlmostEqual(
                snap["wasmgc_wasmtime47_cold"]["geomean_ratio"], 2.4)
            self.assertEqual(snap["wasmgc_nofib_summary"]["passed"], 4)
            html = html_out.read_text(encoding="utf-8")
            md = md_out.read_text(encoding="utf-8")
            # INV-TEST-004 retroactive quarantine: legacy (claim-free)
            # ingests still land in the ledger, but render quarantine
            # text — never synthetic tooltips — until canonical
            # provenance arrives.
            self.assertNotIn("Wasmtime 47 warm: 1.80x", html)
            self.assertNotIn("Wasmtime 47 cold: 2.40x", html)
            self.assertIn('data-filter-family="wasm"', html)
            self.assertIn("Wasmtime 47", md)
            self.assertNotIn("1.80x (1/39", md)
            self.assertIn(dash.QUARANTINE_TEXT, md)
            self.assertIn(dash.QUARANTINE_TEXT, html)

    def test_dumbbell_plots_multibackend_markers_and_family_hooks(self) -> None:
        import re

        old = {"collatz:default": {"warm_ratio": 9.10}}
        new = {
            "collatz:default": {
                "warm_ratio": 0.52,
                "graalvm_warm_ratio": 0.53,
                "clr_net10_warm_ratio": 2.96,
                "clr_net10_warm_ms": 4.74,
                "clr_net10_warm_native_ms": 1.61,
                "wasmgc_wasmtime47_warm_ratio": 0.519,
                "llvm_phaseb_warm_ratio": 0.005,
            }
        }
        svg = dash.svg_dumbbell(
            old, new, "2026-11-09-pre-wave1", "2026-11-23-post-wave35i"
        )
        for backend, family, label in (
            ("temurin", "jvm", "wave-35i"),
            ("graalvm", "jvm", "GraalVM 25 warm @ wave-35i"),
            ("clr_net10", "clr", "CoreCLR 10 warm @ wave-35i"),
            ("wasmgc_wasmtime47", "wasm", "Wasmtime 47 warm @ wave-35i"),
            ("llvm_phaseb", "llvm", "LLVM Phase B warm @ wave-35i"),
        ):
            self.assertIn(
                f'data-backend="{backend}" data-family="{family}"', svg
            )
            self.assertIn(label, svg)
        self.assertIn("4.74 ms vs 1.61 ms native", svg)
        for cx_s in re.findall(r'<circle cx="([0-9.]+)"', svg):
            self.assertGreaterEqual(float(cx_s), 250.0)
        swatches = dash._dumbbell_multibackend_swatches_html(new)
        for label in ("GraalVM 25 warm", "CoreCLR 10 warm",
                      "Wasmtime 47 warm", "LLVM Phase B warm"):
            self.assertIn(label, swatches)

    def test_host_provenance_and_per_wave_folded_by_default(self) -> None:
        history = {
            "schema_version": 1,
            "snapshots": [
                {
                    "id": "2026-11-09-pre-wave1",
                    "timestamp": "2026-11-09T00:00:00Z",
                    "commit": "d860ad7db",
                    "label": "baseline",
                    "host": "aarch64-darwin-3",
                    "ncpu": 8,
                    "max_loadavg_1m": 2.1,
                    "suite_summary": {
                        "paired_cells": 1,
                        "geomean_warm_ratio": 9.10,
                        "log10_geomean_warm_ratio": 0.959,
                        "geomean_cold_ratio": 12.0,
                    },
                    "cells": {"collatz:default": {"warm_ratio": 9.10}},
                },
                {
                    "id": "2026-11-23-post-wave35i",
                    "timestamp": "2026-11-23T00:00:00Z",
                    "commit": "d6b7906cf",
                    "label": "wave 35i",
                    "host": "aarch64-darwin-4",
                    "ncpu": 8,
                    "max_loadavg_1m": 3.4,
                    "suite_summary": {
                        "paired_cells": 1,
                        "geomean_warm_ratio": 1.27,
                        "log10_geomean_warm_ratio": 0.104,
                        "geomean_cold_ratio": 7.03,
                    },
                    "cells": {"collatz:default": {"warm_ratio": 0.52}},
                },
            ],
        }
        html = dash.render_html(history)
        md = dash.render_markdown(history)
        self.assertIn(
            '<details class="fold-section"><summary>Host provenance (2 snapshots)</summary>',
            html,
        )
        self.assertIn(
            '<details class="fold-section"><summary>Per-wave optimizations (2 waves)</summary>',
            html,
        )
        self.assertNotIn("<details open", html)
        self.assertIn(
            "<details>\n<summary><strong>Host provenance</strong> (2 snapshots)</summary>",
            md,
        )
        self.assertIn(
            "<details>\n<summary><strong>Per-wave optimizations</strong> (2 waves)</summary>",
            md,
        )
        self.assertNotIn("<details open", md)

    def test_svg_dumbbell_slanted_ticks_and_backend_coverage_columns(self) -> None:
        import re

        old = {
            "collatz:default": {"warm_ratio": 9.10, "native_ms": 0.45, "jvm_ms": 4.10},
            "stm-contended-bank:default": {"warm_ratio": 6.10, "native_ms": 2.00, "jvm_ms": 12.20},
        }
        new = {
            "collatz:default": {
                "warm_ratio": 0.52, "native_ms": 0.45, "jvm_ms": 0.23,
                "graalvm_warm_ratio": 0.56,
                "clr_net10_warm_ratio": 2.96,
                "wasmgc_wasmtime47_warm_ratio": 0.52,
                "llvm_phaseb_warm_ratio": 0.14,
            },
            "stm-contended-bank:default": {
                "warm_ratio": 3.97, "native_ms": 2.00, "jvm_ms": 7.94,
                "graalvm_warm_ratio": 4.10,
            },
        }
        svg = dash.svg_dumbbell(old, new, "baseline", "wave-35i")
        # 1. X-axis tick labels are slanted (-45 deg) so dense log ticks stay readable.
        rotations = re.findall(r'transform="rotate\(-45 [0-9.]+ [0-9.]+\)"', svg)
        self.assertGreaterEqual(len(rotations), 8)
        # 2. Y-axis per-backend coverage headers (T, G, C, W, L) + dots:
        # measured cells render a solid dot, failed cells a hollow
        # why-not dot, unrun cells a faint middle dot (Lane 66 merged
        # the old fail rail into these dots; the old checkmarks are gone).
        for short_code, label_snip in (
            ("T", "Temurin 25 warm coverage (2/2 cells)"),
            ("G", "GraalVM 25 warm coverage (2/2 cells)"),
            ("C", "CoreCLR 10 warm coverage (1/2 cells)"),
            ("W", "Wasmtime 47 warm coverage (1/2 cells)"),
            ("L", "LLVM Phase B warm coverage (1/2 cells)"),
        ):
            self.assertIn(label_snip, svg)
            self.assertIn(f">{short_code}</text>", svg)
        self.assertIn(
            "CoreCLR 10 \u00b7 collatz:default: 2.96x</title>\u25CF</text>",
            svg)
        self.assertIn(
            "CoreCLR 10 \u00b7 stm-contended-bank:default: "
            "not yet run on this snapshot</title>\u00b7</text>",
            svg,
        )
        # 3. JVM-only inputs render only the Temurin coverage column:
        # Lane 66 made T a first-class column (every cell/backend pair
        # renders measured/hollow/unrun exactly once), so one column
        # (18px + 14px pad) widens 880 -> 912 while G/C/A/W/L stay out.
        jvm_only_svg = dash.svg_dumbbell(old, old, "baseline", "baseline")
        self.assertIn('viewBox="0 0 912 ', jvm_only_svg)
        self.assertIn("Temurin 25 warm coverage (2/2 cells)", jvm_only_svg)
        self.assertEqual(jvm_only_svg.count("warm coverage ("), 1)
        self.assertIn('transform="rotate(-45 ', jvm_only_svg)


if __name__ == "__main__":
    unittest.main()
