# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for pixel cluster-delta triage (Wave 180 task 15).

Covers ``cluster_family`` / ``parse_junit_tallies`` /
``compute_cluster_delta`` / ``compute_cluster_deltas`` / ``--cluster-delta``
in ``scripts/analyze_pixel_clusters.py`` against the ``pixel_auto_ingest``
JUnit tally contract (``temurin-jar``, ``graal-jar``, ``opt``, ``normal``).

Regression: fail-closed triage input -- truncated XML, a wrong root, a
nameless (or whitespace-only-named) testcase, a zero-testcase file, and a
cross-facet (target/way) delta diff all raise ``StoreError`` instead of
yielding a partial tally or attributing another facet's backlog movement.

Positive (+): a synthetic two-commit ``temurin-jar/normal`` + ``graal-jar/opt``
fixture yields the exact deterministic new-pass / new-regression /
persistent split with RTS/codegen/FFI family tags and ``(-open, -count,
suite, runner, transition)`` ranking; a SKIPPED/BLOCKED landing never counts
as a pass; one-sided tests are ignored; and ``parse_junit_tallies`` matches
``pixel_auto_ingest.summarize_junit`` on a real-corpus-shaped JUnit sample.

Negative (-): corrupt/degenerate inputs fail closed -- malformed XML, wrong
root, nameless/blank testcase, empty file, unreadable path, malformed run
records, non-object stock outcomes, and gated/SKIPPED/BLOCKED landings.
"""

from __future__ import annotations

import importlib.util
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


apc = _load("analyze_pixel_clusters")
pai = _load("pixel_auto_ingest")

JUNIT_SAMPLE = """<?xml version="1.0"?>
<testsuite tests="7">
  <testcase classname="normal" name="t1(normal)"/>
  <testcase classname="normal" name="t2(normal)"><failure type="Assertion failure">boom</failure></testcase>
  <testcase classname="normal" name="t3(normal)"><failure type="Unexpected pass">yay</failure></testcase>
  <testcase classname="normal" name="t4(normal)"><error type="Unexpected failure">bad</error></testcase>
  <testcase classname="normal" name="t5(normal)"><failure type="Expected fail">known</failure></testcase>
  <testcase classname="normal" name="t6(normal)"><failure type="fragile test">flaky</failure></testcase>
  <testcase classname="normal" name="t7(normal)"><skipped/></testcase>
</testsuite>
"""

EXPECTED_TALLY = {"testcases": 7, "passed": 1, "failed": 2,
                  "unexpected_pass": 1, "skipped": 1, "expected": 2}


def _run(rid, commit, target, way, outcomes):
    return {"run_id": rid, "commit": commit, "timestamp": rid,
            "target": target, "way": way, "outcomes": dict(outcomes)}


def _facet_fixture():
    stock = {"rts/a": "PASS", "codegen/b": "PASS", "ffi/c": "PASS",
             "rename/d": "PASS", "rts/e": "PASS", "rts/f": "PASS",
             "solo/g": "PASS"}
    prev = _run("prev", "c1", "temurin-jar", "normal", {
        "rts/a": "FAIL", "codegen/b": "FAIL", "ffi/c": "FAIL",
        "rename/d": "FAIL", "rts/e": "PASS", "rts/f": "SKIPPED",
        "solo/g": "FAIL",
    })
    latest = _run("latest", "c2", "temurin-jar", "normal", {
        "rts/a": "FAIL", "codegen/b": "PASS", "ffi/c": "SKIPPED",
        "rename/d": "BLOCKED", "rts/e": "FAIL", "rts/f": "FAIL",
    })
    by_id = {tid: {"r": "ghc"} for tid in stock}
    return stock, prev, latest, by_id


class ClusterDeltaTriad(unittest.TestCase):
    def test_regression_fail_closed_inputs(self):
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.xml"
            bad.write_text("<testsuite><testcase name=\"x\">")
            with self.assertRaises(apc.StoreError):
                apc.parse_junit_tallies(bad)
            wrong = Path(tmp) / "wrong.xml"
            wrong.write_text("<report><testcase name=\"x\"/></report>")
            with self.assertRaises(apc.StoreError):
                apc.parse_junit_tallies(wrong)
            nameless = Path(tmp) / "nameless.xml"
            nameless.write_text(
                "<testsuite><testcase name=\"\"/></testsuite>")
            with self.assertRaises(apc.StoreError):
                apc.parse_junit_tallies(nameless)
            blank = Path(tmp) / "blank.xml"
            blank.write_text(
                "<testsuite><testcase name=\"   \"/></testsuite>")
            with self.assertRaises(apc.StoreError):
                apc.parse_junit_tallies(blank)
            empty = Path(tmp) / "empty.xml"
            empty.write_text("<testsuite></testsuite>")
            with self.assertRaises(apc.StoreError):
                apc.parse_junit_tallies(empty)
        stock, prev, latest, by_id = _facet_fixture()
        other = _run("latest", "c2", "graal-jar", "opt",
                     dict(latest["outcomes"]))
        with self.assertRaises(apc.StoreError):
            apc.compute_cluster_delta(prev, other, stock, by_id)

    def test_positive_deterministic_delta_ranking(self):
        stock, prev, latest, by_id = _facet_fixture()
        delta = apc.compute_cluster_delta(prev, latest, stock, by_id)
        self.assertEqual(delta["counts"], {"new_passes": 1,
                                           "new_regressions": 2,
                                           "persistent": 1, "net": -1})
        self.assertEqual(delta["new_passes"], ["codegen/b"])
        self.assertEqual(delta["new_regressions"], ["rts/e", "rts/f"])
        self.assertEqual(delta["persistent"], ["rts/a"])
        # SKIPPED/BLOCKED landings are not passes; one-sided tests ignored.
        self.assertNotIn("ffi/c", delta["new_passes"])
        self.assertNotIn("rename/d", delta["new_passes"])
        self.assertNotIn("solo/g", delta["new_passes"] + delta["persistent"])
        fams = {c["suite_top"]: c["family"]
                for c in (delta["new_pass_clusters"]
                          + delta["new_regression_clusters"]
                          + delta["persistent_clusters"])}
        self.assertEqual(fams, {"codegen": "codegen", "rts": "rts"})
        self.assertEqual(apc.cluster_family("codeGen"), "codegen")
        self.assertEqual(apc.cluster_family("FFI"), "ffi")
        self.assertEqual(apc.cluster_family("concurrent"), "rts")
        self.assertEqual(apc.cluster_family("rename"), "other")
        self.assertEqual(delta["top_persistent_families"],
                         [{"family": "rts", "persistent": 1}])
        # Deterministic re-run.
        again = apc.compute_cluster_delta(prev, latest, stock, by_id)
        self.assertEqual(delta, again)
        # Multi-facet ranking covers temurin-jar/normal and graal-jar/opt.
        prev2 = _run("p2", "c1", "graal-jar", "opt",
                     {"rts/a": "FAIL", "ffi/z": "FAIL"})
        latest2 = _run("l2", "c2", "graal-jar", "opt",
                       {"rts/a": "FAIL", "ffi/z": "PASS"})
        stock2 = {"rts/a": "PASS", "ffi/z": "PASS"}
        deltas = apc.compute_cluster_deltas(
            [prev, latest, prev2, latest2],
            {**stock, **stock2}, {**by_id, "ffi/z": {"r": "ghc"}})
        self.assertEqual([(d["target"], d["way"]) for d in deltas],
                         [("graal-jar", "opt"), ("temurin-jar", "normal")])

    def test_positive_junit_parity_with_ingest(self):
        with tempfile.TemporaryDirectory() as tmp:
            sample = Path(tmp) / "sample.xml"
            sample.write_text(JUNIT_SAMPLE)
            self.assertEqual(apc.parse_junit_tallies(sample), EXPECTED_TALLY)
            self.assertEqual(dict(pai.summarize_junit(sample)),
                             dict(EXPECTED_TALLY))

    def test_negative_malformed_runs_and_gated_landings(self):
        stock, prev, latest, by_id = _facet_fixture()
        with self.assertRaises(apc.StoreError):
            apc.compute_cluster_delta({"target": "temurin-jar"}, latest,
                                      stock, by_id)
        with self.assertRaises(apc.StoreError):
            apc.compute_cluster_delta(prev, latest, ["not", "a", "dict"],
                                      by_id)
        with self.assertRaises(apc.StoreError):
            apc.parse_junit_tallies(
                ROOT / "does-not-exist-w180-clusters.xml")
        # Gated/SKIPPED landings never count as passes.
        prev_g = _run("p", "c1", "temurin-jar", "normal", {"rts/a": "FAIL"})
        latest_g = _run("l", "c2", "temurin-jar", "normal",
                        {"rts/a": "UNEXPECTED_PASS"})
        delta = apc.compute_cluster_delta(prev_g, latest_g,
                                          {"rts/a": "PASS"}, {"rts/a": {"r": "ghc"}})
        self.assertEqual(delta["new_passes"], [])
        self.assertEqual(delta["counts"]["new_passes"], 0)


if __name__ == "__main__":
    unittest.main()
