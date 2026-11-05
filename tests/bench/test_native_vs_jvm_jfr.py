# SPDX-License-Identifier: Apache-2.0
"""JFR attribution: self vs inclusive samples, populated summaries."""
from __future__ import annotations

import csv
import json
import sys
import tempfile
import unittest
from pathlib import Path

HARNESS = Path(__file__).resolve().parents[2] / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))

from jfr_hotlist import (  # noqa: E402
    jfr_sample_attribution,
    parse_jfr_hot_methods,
    write_hot_lists,
)


def frame(cls: str, method: str) -> dict:
    return {
        "method": {
            "class": cls, "name": method, "descriptor": "()V",
        },
        "compilation": "c2",
    }


SAMPLE_JSON = {
    "events": [
        {"type": "jdk.ExecutionSample",
         "stackTrace": {"frames": [frame("A", "hot"), frame("B", "caller")]}},
        {"type": "jdk.ExecutionSample",
         "stackTrace": {"frames": [frame("A", "hot"), frame("C", "other")]}},
        {"type": "jdk.ExecutionSample",
         "stackTrace": {"frames": [frame("B", "caller"), frame("A", "hot")]}},
        {"type": "jdk.Compilation",
         "method": {"class": "A", "name": "hot", "descriptor": "()V"},
         "compilePhase": "emit"},
        {"type": "jdk.GarbageCollection",
         "collector": "G1", "duration": 12.5},
    ]
}


class AttributionTests(unittest.TestCase):
    def test_self_counts_top_frame_only(self) -> None:
        self_counts, inclusive_counts, total = jfr_sample_attribution(
            SAMPLE_JSON
        )
        self.assertEqual(total, 3)
        hot_key = ("A", "hot", "()V", "c2")
        self.assertEqual(self_counts[hot_key], 2)
        # Inclusive counts every distinct method per sample stack.
        self.assertEqual(inclusive_counts[hot_key], 3)
        self.assertEqual(
            inclusive_counts[("B", "caller", "()V", "c2")], 2
        )

    def test_hot_methods_rank_by_self_samples(self) -> None:
        hot = parse_jfr_hot_methods(SAMPLE_JSON)
        self.assertEqual(hot[0].class_name, "A")
        self.assertEqual(hot[0].method, "hot")
        self.assertEqual(hot[0].samples, 2)


class SummaryTests(unittest.TestCase):
    def test_summaries_are_populated_never_empty(self) -> None:
        hot = parse_jfr_hot_methods(SAMPLE_JSON)
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            paths = write_hot_lists(
                out, hot, total_samples=3, jfr_json=SAMPLE_JSON
            )
            with paths["hot-methods.csv"].open(encoding="utf-8") as fh:
                rows = list(csv.DictReader(fh))
            self.assertIn("self_samples", rows[0])
            self.assertIn("inclusive_samples", rows[0])
            by_method = {r["method"]: r for r in rows}
            self.assertEqual(by_method["hot"]["self_samples"], "2")
            self.assertEqual(by_method["hot"]["inclusive_samples"], "3")
            comp = json.loads(
                paths["compilation-summary.json"].read_text(encoding="utf-8"))
            self.assertEqual(comp["events"], 1)
            self.assertNotEqual(comp, {})
            alloc = json.loads(
                paths["allocation-summary.json"].read_text(encoding="utf-8"))
            self.assertIn("allocated_bytes", alloc)
            gc = json.loads(
                paths["gc-summary.json"].read_text(encoding="utf-8"))
            self.assertEqual(gc["events"], 1)
            self.assertAlmostEqual(gc["total_pause_ms"], 12.5)


if __name__ == "__main__":
    unittest.main()
