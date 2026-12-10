#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: perf measurement hygiene (w278-s5c).

Audit of ``run_linux9_stratified_perf.py`` (measurer) and
``perf_nofib_scaling.py`` (renderer): quiet-host assessment, warm-vs-cold
separation, exact SHA-256 source digests (INV-TEST-004), canonical variant
naming (``scripts/compiler_variants.py``, COMPILER-VARIANTS.md).

* regression: a noisy host refuses a ``--require-quiet-host`` run before
  any compile/receipt; the stratified matrix is exactly the canonical
  registry subset (no ad-hoc spellings).
* positive (+): quiet load assesses quiet; a synthetic scaling cell keeps
  its ``canonical_source_sha256``, gains ``timing_class=warm`` and the
  canonical variant key.
* negative (-): invalid load/cpu/threshold inputs, unknown series keys,
  and digest-less cells fail closed visibly (raise / ``None`` /
  ``unspecified``), never silently pass as measured.
"""

from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import compiler_variants as cv  # noqa: E402
import perf_nofib_scaling as scaling  # noqa: E402
import run_linux9_stratified_perf as runner  # noqa: E402

_SHA = "ab" * 32


class QuietHostRegressionTests(unittest.TestCase):
    def test_noisy_host_refuses_required_quiet_run(self) -> None:
        """Regression: --require-quiet-host with impossible load -> exit 2, no receipt."""
        with tempfile.TemporaryDirectory(prefix="w278-quiet-") as tmp:
            out = Path(tmp) / "receipt.json"
            rc = runner.main([
                "--suite", str(Path(tmp) / "no-suite"), "--tiers", "tier1",
                "--variants", "stock", "--platform", "x86_64-linux",
                "--allow-foreign-platform", "--iterations", "1",
                "--require-quiet-host", "--max-load-per-core", "0.001",
                "--out", str(out)])
            self.assertEqual(rc, 2)
            self.assertFalse(out.exists())

    def test_matrix_is_canonical_registry_subset(self) -> None:
        """Regression: matrix spellings all come from COMPILER-VARIANTS registry."""
        self.assertTrue(set(runner.MATRIX_VARIANTS) <= set(cv.VARIANT_BY_KEY))
        self.assertEqual(
            runner.MATRIX_VARIANTS,
            tuple(k for k in cv.VARIANT_ORDER
                  if k in runner.MATRIX_VARIANTS))


class PositiveTests(unittest.TestCase):
    def test_quiet_load_assesses_quiet(self) -> None:
        snap = runner.assess_quiet_host((0.4, 0.5, 0.6), 4, 1.0)
        self.assertTrue(snap["quiet"])
        self.assertAlmostEqual(snap["load_per_core"], 0.1)
        self.assertEqual(snap["cpu_count"], 4)

    def test_snapshot_shape(self) -> None:
        snap = runner.quiet_host_snapshot(1.0)
        self.assertEqual(set(snap), {"loadavg_1m", "cpu_count",
                                     "load_per_core", "max_load_per_core",
                                     "quiet"})
        self.assertIsInstance(snap["quiet"], bool)

    def test_scaling_cell_keeps_digest_warm_and_canonical(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w278-scale-") as tmp:
            cell = {"ms": 2.0, "method": "direct-measured",
                    "notes": "warm mean", "canonical_source_sha256": _SHA}
            data = {"programs": [{"name": "p1", "tiers": [
                        {"speed": s, "input_size": 10}
                        for s in ("fast", "norm", "slow")]}],
                    "measurements": {"p1": {"fast": {
                        "native": dict(cell), "jvm_temurin": dict(cell)}}}}
            path = Path(tmp) / "scaling.json"
            path.write_text(json.dumps(data), encoding="utf-8")
            loaded = scaling.load_nofib_scaling_data(path)
            got = loaded["cells"]["p1"]["fast"]["jvm_temurin"]
            self.assertEqual(got["canonical_source_sha256"], _SHA)
            self.assertEqual(got["timing_class"], "warm")
            self.assertEqual(got["canonical_variant"], "temurin-jar")
        self.assertEqual(
            scaling.canonical_variant_for_series("jvm_graalvm"), "graal-jar")
        self.assertEqual(scaling.canonical_variant_for_series("native"), "stock")


class NegativeTests(unittest.TestCase):
    def test_invalid_quiet_inputs_raise(self) -> None:
        for loads, cpu, thresh in [((1.0,), 0, 1.0), ((-1.0,), 4, 1.0),
                                   ((1.0,), 4, 0.0), ((float("nan"),), 4, 1.0)]:
            with self.assertRaises(ValueError):
                runner.assess_quiet_host(loads, cpu, thresh)  # type: ignore[arg-type]

    def test_noisy_load_is_not_quiet(self) -> None:
        self.assertFalse(
            runner.assess_quiet_host((40.0, 1.0, 1.0), 4, 1.0)["quiet"])

    def test_unknown_series_and_digestless_cell_fail_closed(self) -> None:
        with self.assertRaises(ValueError):
            scaling.canonical_variant_for_series("graal-exe")
        with tempfile.TemporaryDirectory(prefix="w278-scale-neg-") as tmp:
            data = {"programs": [{"name": "p1", "tiers": [
                        {"speed": s, "input_size": 10}
                        for s in ("fast", "norm", "slow")]}],
                    "measurements": {"p1": {"fast": {"jvm_temurin": {
                        "ms": 2.0, "method": "direct-measured"}}}}}
            path = Path(tmp) / "scaling.json"
            path.write_text(json.dumps(data), encoding="utf-8")
            got = scaling.load_nofib_scaling_data(path)[
                "cells"]["p1"]["fast"]["jvm_temurin"]
            self.assertIsNone(got["canonical_source_sha256"])
            self.assertEqual(got["timing_class"], "unspecified")


if __name__ == "__main__":
    unittest.main()
