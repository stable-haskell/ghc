# SPDX-License-Identifier: Apache-2.0
"""Tier-4 compile vs cold-e2e split (Astra Plan Item 4).

``run_native_vs_jvm_bench.py`` emits two Tier-4 telemetry kinds that
must never be conflated (INV-TEST-002): ``type == "compile"`` receipts
time the compiler itself (compiler self-performance), while
``mode == "cold-e2e"`` executions of the tiny built Tier-4 binaries
(``compile-module-graph``, ``self-compile-hello``) measure runtime
binary startup (~22.7x), never compilation.

Test triad (INV-QUAL-007):

* Regression: a ``type == "compile"`` receipt carrying runtime-shaped
  fields (cold-e2e mode, blocks, means, ratio) was ingested into the
  runtime cold map pre-fix and could be misread as a compiler signal.
  Post-fix it is refused by every runtime map and captured only as
  self-performance.
* Positive (+): valid compile receipts (several compilers/scopes)
  reduce to self-performance metrics, ride a snapshot as a recorded
  compile summary, and render alongside Tier-4 runtime rows that are
  explicitly labeled ``cold-e2e`` runtime (not compiler
  self-performance).
* Negative (-): corrupt compile receipts (failed/censored status,
  non-positive/non-finite/missing wall time, missing coordinates) are
  refused without crashing; snapshots without compile telemetry
  render ``UNRUN`` / ``not yet recorded`` and never fall back to
  cold-e2e startup ratios.
"""

from __future__ import annotations

import math
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as dash


def _runtime_cell(
    benchmark: str = "self-compile-hello",
    variant: str = "backend",
    ratio: float = 22.7,
) -> dict:
    return {
        "benchmark": benchmark,
        "variant": variant,
        "mode": "cold-e2e",
        "runtime": "temurin",
        "opt_level": "O1",
        "blocks": 3,
        "native_blocks": 3,
        "jvm_blocks": 3,
        "native_mean_ns": 22_700_000.0,
        "jvm_mean_ns": 515_000_000.0,
        "native_geomean_ns": 22_700_000.0,
        "jvm_geomean_ns": 515_000_000.0,
        "ratio": ratio,
        "classification": "regression",
    }


def _compile_receipt(
    benchmark: str = "self-compile-hello",
    variant: str = "backend",
    compiler: str = "native-ghc",
    scope: str = "backend",
    wall_ns: object = 515_000_000.0,
    status: str = "ok",
) -> dict:
    return {
        "type": "compile",
        "benchmark": benchmark,
        "variant": variant,
        "compiler": compiler,
        "scope": scope,
        "wall_ns": wall_ns,
        "status": status,
    }


def _snapshot_with_tier4_cold() -> dict:
    cells = dash.bench_cells_to_map([_runtime_cell()])
    warm, cold = dash._split_bench_map(cells)
    return dash.make_snapshot(
        snapshot_id="post-wave99",
        timestamp="2026-11-30T00:00:00Z",
        commit="abc123def456",
        label="post",
        warm=warm,
        cold=cold,
    )


class ReceiptKindTests(unittest.TestCase):
    def test_compile_type_marks_self_performance(self) -> None:
        self.assertEqual(dash.receipt_kind({"type": "compile"}), "compile")
        self.assertEqual(dash.receipt_kind({"type": " Compile "}), "compile")
        self.assertTrue(dash.is_compile_receipt({"type": "compile"}))

    def test_runtime_kinds_never_mark_compile(self) -> None:
        for entry in (
            {},
            {"type": "runtime"},
            {"type": ""},
            {"type": None},
            {"type": "COMPILE-FAILED"},
            {"mode": "cold-e2e"},
            "compile",
            None,
        ):
            self.assertEqual(dash.receipt_kind(entry), "runtime")
            self.assertFalse(dash.is_compile_receipt(entry))

    def test_tier4_runtime_cell_prefixes(self) -> None:
        self.assertTrue(
            dash.is_tier4_runtime_cell("compile-module-graph:default"))
        self.assertTrue(
            dash.is_tier4_runtime_cell("self-compile-hello:backend"))
        self.assertTrue(
            dash.is_tier4_runtime_cell("self-compile-hello:source_composite"))
        self.assertFalse(dash.is_tier4_runtime_cell("fib:default"))
        self.assertFalse(dash.is_tier4_runtime_cell(None))


class RegressionCompileNotRuntimeTests(unittest.TestCase):
    """A compile-typed record must never land in runtime maps."""

    def test_runtime_shaped_compile_receipt_refused_by_runtime_map(
        self,
    ) -> None:
        sneaky = _runtime_cell()
        sneaky["type"] = "compile"
        merged = dash.bench_cells_to_map([_runtime_cell(), sneaky])
        # The genuine runtime cell stays; the compile-typed twin (same
        # benchmark:variant, runtime-shaped fields) must not merge in.
        self.assertIn("self-compile-hello:backend", merged)
        self.assertNotIn("cold_ratio_from_compile", merged)
        lone = dash.bench_cells_to_map([sneaky])
        self.assertEqual(lone, {})

    def test_compile_receipt_never_counts_as_runtime_failure(self) -> None:
        sneaky = _compile_receipt(status="compile-failed")
        self.assertEqual(
            dash.bench_failed_cell_ids([sneaky]), {"warm": set(), "cold": set()})
        # A compile-typed failure carrying runtime-shaped fields must not
        # pollute the cold failure set either (pre-fix it did, wiping a
        # genuine runtime measurement on re-ingest invalidation).
        sneaky_shaped = _compile_receipt(status="compile-failed")
        sneaky_shaped.update({
            "mode": "cold-e2e", "runtime": "temurin", "blocks": 0,
            "native_blocks": 0, "jvm_blocks": 0,
            "native_mean_ns": 22_700_000.0, "jvm_mean_ns": 515_000_000.0,
            "ratio": None, "classification": "regression",
        })
        self.assertEqual(
            dash.bench_failed_cell_ids([sneaky_shaped]),
            {"warm": set(), "cold": set()})
        self.assertIn(
            "self-compile-hello:backend:native-ghc:backend",
            dash.compile_failed_cell_ids([sneaky]),
        )

    def test_compile_receipt_captured_only_as_self_performance(self) -> None:
        sneaky = _runtime_cell()
        sneaky["type"] = "compile"
        sneaky["compiler"] = "native-ghc"
        sneaky["scope"] = "backend"
        sneaky["wall_ns"] = 515_000_000.0
        sneaky["status"] = "ok"
        compiled = dash.compile_cells_to_map([sneaky])
        self.assertIn(
            "self-compile-hello:backend:native-ghc:backend", compiled)
        self.assertAlmostEqual(
            compiled["self-compile-hello:backend:native-ghc:backend"]
            ["wall_ms"],
            515.0,
        )

    def test_tier4_cold_snapshot_renders_unrun_without_fallback(
        self,
    ) -> None:
        snap = _snapshot_with_tier4_cold()
        self.assertEqual(
            snap["compile_summary"]["status"], dash.COMPILE_STATUS_UNRUN)
        md = dash.render_tier4_split_markdown(snap)
        self.assertIn("cold-e2e", md)
        self.assertIn("not compiler self-performance", md)
        self.assertIn("UNRUN", md)
        self.assertIn("not yet recorded", md)
        # The compile subsection must not parrot the cold startup ratio.
        compile_part = md.split("### Compiler self-performance", 1)[1]
        self.assertNotIn("22.70", compile_part)


class PositiveSplitTests(unittest.TestCase):
    """Valid compile + runtime telemetry separates cleanly end to end."""

    def test_mixed_ingest_splits_both_maps(self) -> None:
        cells = [
            _runtime_cell(),
            _compile_receipt(),
            _compile_receipt(
                compiler="jvm-stage2", scope="source_composite",
                variant="source_composite",
                wall_ns=1_200_000_000.0,
            ),
        ]
        runtime = dash.bench_cells_to_map(cells)
        self.assertEqual(set(runtime), {"self-compile-hello:backend"})
        self.assertIn("cold_ratio", runtime["self-compile-hello:backend"])
        compiled = dash.compile_cells_to_map(cells)
        self.assertEqual(
            set(compiled),
            {
                "self-compile-hello:backend:native-ghc:backend",
                "self-compile-hello:source_composite:jvm-stage2:"
                "source_composite",
            },
        )

    def test_snapshot_records_compile_and_labels_runtime(self) -> None:
        runtime = dash.bench_cells_to_map([_runtime_cell()])
        warm, cold = dash._split_bench_map(runtime)
        compiled = dash.compile_cells_to_map([_compile_receipt()])
        snap = dash.make_snapshot(
            snapshot_id="post-wave99",
            timestamp="2026-11-30T00:00:00Z",
            commit="abc123def456",
            label="post",
            warm=warm,
            cold=cold,
            compile_cells=compiled,
        )
        summary = snap["compile_summary"]
        self.assertEqual(summary["status"], dash.COMPILE_STATUS_RECORDED)
        self.assertEqual(summary["count"], 1)
        section = dash.tier4_split_section(snap)
        self.assertEqual(len(section["runtime_cells"]), 1)
        row = section["runtime_cells"][0]
        self.assertEqual(row["mode"], "cold-e2e")
        self.assertIn("not compiler self-performance", row["what"])
        md = dash.render_tier4_split_markdown(snap)
        self.assertIn("self-compile-hello:backend:native-ghc:backend", md)
        self.assertIn("native-ghc", md)
        html = dash.render_tier4_split_html(snap)
        self.assertIn("cold-e2e", html)
        self.assertIn("self-compile-hello:backend:native-ghc:backend", html)

    def test_full_renderers_include_tier4_section(self) -> None:
        snap = _snapshot_with_tier4_cold()
        history = {"schema_version": 1, "scale": "log10", "snapshots": [snap]}
        md = dash.render_markdown(history)
        self.assertIn("Tier-4 runtime vs compiler self-performance", md)
        self.assertIn("UNRUN", md)
        html = dash.render_html(history)
        self.assertIn("tier4-split", html)
        self.assertIn("UNRUN", html)


class NegativeSplitTests(unittest.TestCase):
    """Corrupt or absent compile telemetry fails closed, never crashes."""

    def test_bad_compile_receipts_refused(self) -> None:
        bad = [
            _compile_receipt(status="compile-failed"),
            _compile_receipt(status="compile-timeout"),
            _compile_receipt(status="missing-prerequisite"),
            _compile_receipt(wall_ns=0.0),
            _compile_receipt(wall_ns=-5.0),
            _compile_receipt(wall_ns=float("nan")),
            _compile_receipt(wall_ns=float("inf")),
            _compile_receipt(wall_ns=True),
            _compile_receipt(wall_ns=None),
            _compile_receipt(wall_ns="515ms"),
            _compile_receipt(compiler=""),
            _compile_receipt(scope=""),
            {"type": "compile", "status": "ok", "wall_ns": 1.0},
            {"type": "runtime", "benchmark": "b", "variant": "v",
             "compiler": "c", "scope": "s", "wall_ns": 1.0, "status": "ok"},
            _runtime_cell(),
            None,
            "compile",
            42,
        ]
        self.assertEqual(dash.compile_cells_to_map(bad), {})
        self.assertEqual(
            dash.compile_failed_cell_ids(
                [e for e in bad if isinstance(e, dict)]
            ),
            {
                "self-compile-hello:backend:native-ghc:backend",
            },
        )

    def test_missing_compile_telemetry_is_unrun(self) -> None:
        for empty in (None, {}, {"other": {}}, {"k": {"wall_ms": -1.0}}):
            summary = dash.build_compile_summary(empty)
            self.assertEqual(summary["status"], dash.COMPILE_STATUS_UNRUN)
            self.assertEqual(summary["cells"], {})
            self.assertIn("not yet recorded", summary["note"])
        snap: dict = {"id": "x", "cells": {}}
        section = dash.tier4_split_section(snap)
        self.assertEqual(section["runtime_cells"], [])
        self.assertEqual(
            section["compile"]["status"], dash.COMPILE_STATUS_UNRUN)
        self.assertIn("UNRUN", dash.render_tier4_split_markdown(snap))
        self.assertIn("UNRUN", dash.render_tier4_split_html(snap))
        self.assertEqual(dash.tier4_split_section({})["runtime_cells"], [])

    def test_nonpositive_runtime_ratios_never_become_tier4_rows(self) -> None:
        snap = {
            "id": "x",
            "cells": {
                "self-compile-hello:backend": {
                    "native_cold_ms": 22.7,
                    "jvm_cold_ms": 515.0,
                    "cold_ratio": 0.0,
                },
                "compile-module-graph:default": {
                    "native_cold_ms": 1.0,
                    "jvm_cold_ms": 2.0,
                    "cold_ratio": float("nan"),
                },
                "fib:default": {
                    "native_cold_ms": 1.0,
                    "jvm_cold_ms": 20.0,
                    "cold_ratio": 20.0,
                },
            },
        }
        section = dash.tier4_split_section(snap)
        self.assertEqual(section["runtime_cells"], [])
        md = dash.render_tier4_split_markdown(snap)
        self.assertIn("no Tier-4 runtime cells resolved", md)


if __name__ == "__main__":
    unittest.main()
