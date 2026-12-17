#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w305): Pixel ingest merge / cluster triage accuracy.

Regression: (1) a testcase whose first <failure> is generic but a later
child is unexpected-pass/skipped was tallied by the *last* child in
summarize_junit/parse_junit_tallies, unlike merge_shard_junits'
_testcase_outcome (first child wins); (2) the inline runtests summary
form ``N test cases, of which M were skipped`` merged as 0/0.
Positive: split-form summaries and gated delta/errsig semantics hold.
Negative: corrupt/truncated XML, wrong root, nameless/empty files and
duplicate-metric summaries fail closed with no fabricated counts.
"""
from __future__ import annotations
import sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import analyze_pixel_clusters as clusters  # noqa: E402
import pixel_auto_ingest as ingest  # noqa: E402

def summary(line: str, framework: int = 2) -> str:
    return ("SUMMARY for test run started at Tue Dec  9 17:00:00 2026 \n"
            "0:10:00 spent to go through\n   10 total tests, which gave rise to\n"
            f"{line}\n       0 had missing libraries\n\n"
            "   5 expected passes\n       1 expected failures\n\n"
            f"       {framework} caused framework failures\n"
            "       1 caused framework warnings\n       3 unexpected passes\n"
            "       4 unexpected failures\n       0 unexpected stat failures\n"
            "       0 fragile tests\n")

INLINE = "   9 test cases, of which 1 were skipped"
SPLIT = "   9 test cases, of which\n       1 were skipped"
MULTI_CHILD = ('<testsuite><testcase classname="normal" name="t1(normal)">'
    '<failure type="Failure">x</failure><failure type="Unexpected pass">y</failure>'
    '</testcase><testcase classname="normal" name="t2(normal)">'
    '<failure type="Failure">x</failure><skipped/></testcase></testsuite>')

def merge_summaries(td: Path, texts: list) -> tuple:
    paths = []
    for i, text in enumerate(texts):
        p = td / f"s{i}.txt"; p.write_text(text, encoding="utf-8"); paths.append(p)
    out = td / "merged.txt"
    return ingest.merge_shard_summaries(paths, out), out

def run(target: str, rid: str, commit: str, outcomes: dict) -> dict:
    return {"target": target, "way": "normal", "run_id": rid,
            "commit": commit, "outcomes": outcomes}

class MergeSummaryTests(unittest.TestCase):
    def test_regression_inline_test_cases_skipped_sum(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            ok, out = merge_summaries(Path(td), [summary(INLINE), summary(INLINE, 3)])
            self.assertTrue(ok); text = out.read_text(encoding="utf-8")
            self.assertIn("18 test cases, of which", text)
            self.assertIn("2 were skipped", text)
            self.assertIn("5 caused framework failures", text)

    def test_positive_split_form_and_unexpected_sums(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            ok, out = merge_summaries(Path(td), [summary(SPLIT), summary(SPLIT)])
            self.assertTrue(ok); text = out.read_text(encoding="utf-8")
            self.assertIn("18 test cases, of which", text)
            self.assertIn("10 expected passes", text)
            self.assertIn("6 unexpected passes", text)
            self.assertIn("8 unexpected failures", text)

    def test_negative_duplicate_metric_fails_closed(self) -> None:
        dup = summary(SPLIT).replace("       1 expected failures\n",
                                     "       1 expected failures\n       1 expected failures\n")
        with tempfile.TemporaryDirectory() as td:
            ok, out = merge_summaries(Path(td), [dup])
            self.assertFalse(ok); self.assertFalse(out.exists())

class JunitClassificationTests(unittest.TestCase):
    def _write(self, td: Path, text: str) -> Path:
        p = td / "j.xml"; p.write_text(text, encoding="utf-8"); return p

    def test_regression_first_failure_child_wins_everywhere(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            p = self._write(Path(td), MULTI_CHILD)
            want = {"testcases": 2, "passed": 0, "failed": 2,
                    "unexpected_pass": 0, "skipped": 0, "expected": 0}
            self.assertEqual(ingest.summarize_junit(p), want)
            self.assertEqual(clusters.parse_junit_tallies(p), want)

    def test_positive_multi_shard_fail_wins(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            td = Path(td); a = self._write(td, MULTI_CHILD); b = td / "b.xml"
            b.write_text('<testsuite><testcase classname="normal" '
                         'name="t1(normal)"/></testsuite>', encoding="utf-8")
            got = clusters.parse_junit_tallies_multi([b, a])
            self.assertEqual((got["testcases"], got["failed"]), (2, 2))

    def test_negative_corrupt_xml_fails_closed(self) -> None:
        bad = ["<testsuites><testsuite><testcase", "<html/>", "<testsuites/>",
               '<testsuite><testcase name=" "/></testsuite>']
        with tempfile.TemporaryDirectory() as td:
            for text in bad:
                p = self._write(Path(td), text)
                with self.assertRaises(ValueError): ingest.summarize_junit(p)
                with self.assertRaises(clusters.StoreError):
                    clusters.parse_junit_tallies(p)
                with self.assertRaises(clusters.StoreError):
                    clusters.parse_junit_tallies_multi([p])

class DeltaAndErrsigTests(unittest.TestCase):
    def test_positive_gated_landings_never_regressed_or_clustered(self) -> None:
        prev = run("temurin-jar", "r1", "a", {"a1": "PASS", "a2": "PASS",
                    "a3": "PASS", "a4": "FAIL:COMPILE_TIMEOUT"})
        latest = run("temurin-jar", "r2", "b", {"a1": "UNEXPECTED_PASS",
                    "a2": "EXPECTED_BROKEN", "a3": "SKIPPED", "a4": "PASS"})
        delta = clusters.compute_facet_delta(prev, latest)
        self.assertEqual(delta["counts"]["regressed"], 1)
        self.assertEqual(delta["counts"]["fixed"], 1)
        self.assertEqual(delta["counts"]["timeout_eliminated"], 1)
        sigs = clusters.compute_error_sig_clusters([prev, latest], {})
        self.assertEqual([(c["errsig"], c["members"]) for c in sigs],
                         [("SKIPPED", ["a3"])])

    def test_negative_delta_cross_facet_fails_closed(self) -> None:
        prev = run("temurin-jar", "r1", "a", {"a1": "PASS"})
        other = run("graal-jar", "r2", "b", {"a1": "FAIL"})
        with self.assertRaises(clusters.StoreError):
            clusters.compute_facet_delta(prev, other)

if __name__ == "__main__":
    unittest.main()
