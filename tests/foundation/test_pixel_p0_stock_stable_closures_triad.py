# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel stock/stable-closures lane (P0).

Covers the genuine runner/parser/timeout defects found while auditing
the ``stock`` / ``stock-stable-ghc`` residual failures (newest runs:
``normal`` 12, ``optasm`` 23, ``ghci`` 31, ``threaded1`` 11,
``threaded2`` 11) and the ``temurin-jar`` timeout/matrix gaps:

* ``scripts/testsuite_pixel_matrix.py``: upstream JUnit
  ``type='fragile failure'`` outcomes collapsed to ``FAIL``, although
  the upstream oracle counts fragile separately (``N fragile tests``)
  and its driver exit code ignores them -- e.g. the newest
  ``stock-stable-ghc/normal`` run reports 12 store ``FAIL``s against
  the oracle's own 9 unexpected failures, the 3 extras carrying
  ``fragile failure`` details.  They now map to ``fail_expected``
  (``EXPECTED_BROKEN`` downstream).  Framework failures stay ``FAIL``.
* ``scripts/testsuite_pixel_matrix.py``: ``parse_runtests_summary``
  inherited the previous verdict section across unrecognized headers,
  so entries under the informational ``Framework warnings:`` list were
  misattributed to the previous failure section.  Every header line
  now ends the previous section (unknown headers reset to ``None``).
* ``scripts/profile_pixel_timeouts.py``: ``select_sample`` only
  accepted the legacy ``stock-ghc-oracle`` baseline label while ingest
  stores the canonical ``stock`` label (see
  ``canonical_matrix_target``); both are accepted now.  A facet with
  no ``PASS -> FAIL:COMPILE_TIMEOUT`` cluster fails closed instead of
  returning an empty sample that downstream would measure and report
  over zero evidence.  The report title names the actual selection.

Regression: exact reproducers that failed before the fix.  Positive
(+): valid verdicts/sections/labels keep working, pinned against real
corpus evidence (pinned ``.T`` sources, committed run-store details,
the oracle's own summary accounting).  Negative (-): corrupt inputs
and unknown verdicts fail closed; nothing is invented.
"""

from __future__ import annotations

import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
STORE = ROOT / "docs" / "reports" / "testsuite-pixel-normal.json"
PINNED_TESTS = Path(
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests")


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


TPM = _load("testsuite_pixel_matrix")
TPARSER = _load("testsuite_t_parser")
PROF = _load("profile_pixel_timeouts")

# Exact reproducer for the fragile-conflation regression: upstream
# marks T3171-style outcomes ``type='fragile failure'`` (see
# ``testsuite/driver/junit.py``).  Before the fix the raw verdict was
# ``FAIL`` (and ``EXPECTED_BROKEN`` accounting lost it); after the fix
# it is ``fail_expected``.
FRAGILE_JUNIT = (
    "<testsuite>"
    '<testcase classname="normal" name="T3171(normal)">'
    '<failure type="fragile failure" message="fragile">flaky</failure>'
    "</testcase>"
    "</testsuite>")

# Exact reproducer for the section-bleed regression: the informational
# ``Framework warnings:`` list must record no outcome.  Before the fix
# ``concurrent T1234`` inherited the previous ``Unexpected failures:``
# verdict (``FAIL``); after the fix it is ignored.
BLEED_SUMMARY = (
    "OVERALL SUMMARY for test run started at X\n"
    "Unexpected failures:\n"
    "   codeGen/should_run  PopCnt [output mismatch] (normal)\n"
    "Framework warnings:\n"
    "   concurrent  T1234 [some warning] (normal)\n")


def canonical_synthetic_store():
    """Synthetic store with canonical labels and a timeout cluster."""
    outcomes = {
        "codeGen/should_run:cc0": "FAIL:COMPILE_TIMEOUT",
        "typecheck/should_compile:tc0": "FAIL:COMPILE_TIMEOUT",
        "numeric/should_run:n0": "FAIL:COMPILE_TIMEOUT",
        "rts/T0:T0": "FAIL:COMPILE_TIMEOUT",
    }
    base = dict(outcomes)
    for key in base:
        base[key] = "PASS"
    return {"schema": 1, "runs": [
        {"run_id": "base", "target": "stock",
         "way": "normal", "commit": "a",
         "timestamp": "2026-01-01T00:00:00Z", "outcomes": base},
        {"run_id": "facet", "target": "temurin-jar", "way": "opt",
         "commit": "b", "timestamp": "2026-01-02T00:00:00Z",
         "outcomes": outcomes},
    ]}


def empty_cluster_store():
    """Baseline plus a facet with no PASS -> COMPILE_TIMEOUT cluster."""
    outcomes = {
        "codeGen/should_run:cc0": "FAIL",
        "typecheck/should_compile:tc0": "PASS",
    }
    base = {key: "PASS" for key in outcomes}
    return {"schema": 1, "runs": [
        {"run_id": "base", "target": "stock",
         "way": "normal", "commit": "a",
         "timestamp": "2026-01-01T00:00:00Z", "outcomes": base},
        {"run_id": "facet", "target": "temurin-jar", "way": "opt",
         "commit": "b", "timestamp": "2026-01-02T00:00:00Z",
         "outcomes": outcomes},
    ]}


class FragileIngestRegressionTest(unittest.TestCase):
    """Regression leg: fragile and section-bleed reproducers."""

    def _parse_junit(self, text):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "j.xml"
            path.write_text(text, encoding="utf-8")
            return TPM.parse_runtests_junit(str(path))

    def test_fragile_failure_maps_to_fail_expected_not_fail(self):
        entries = self._parse_junit(FRAGILE_JUNIT)
        self.assertEqual(len(entries), 1)
        self.assertEqual(entries[0][3], "fail_expected")
        self.assertEqual(
            TPM.classify_ingested(entries[0][3], {"g": ["fragile"]},
                                  "normal", apply_gates=False),
            "EXPECTED_BROKEN")

    def test_framework_warnings_do_not_bleed_into_failures(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "s.txt"
            path.write_text(BLEED_SUMMARY, encoding="utf-8")
            entries = TPM.parse_runtests_summary(str(path))
        self.assertEqual(
            entries,
            [("codeGen/should_run", "PopCnt", "normal", "FAIL")])

    def test_canonical_stock_baseline_is_accepted(self):
        store = canonical_synthetic_store()
        sample, facet, base, counts = PROF.select_sample(
            store, "temurin-jar", "opt")
        self.assertEqual(facet, "facet")
        self.assertEqual(base, "base")
        self.assertEqual(len(sample), 4)
        self.assertEqual(
            counts,
            {"codeGen": 1, "typecheck": 1, "numeric": 1, "rts": 1})

    def test_empty_cluster_fails_closed(self):
        with self.assertRaises(PROF.ProfileError) as ctx:
            PROF.select_sample(empty_cluster_store(),
                               "temurin-jar", "opt")
        self.assertIn("FAIL:COMPILE_TIMEOUT", str(ctx.exception))


class PositiveClosuresTest(unittest.TestCase):
    """Positive (+) leg: valid verdicts keep working end to end."""

    def _parse_junit(self, text):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "j.xml"
            path.write_text(text, encoding="utf-8")
            return TPM.parse_runtests_junit(str(path))

    def test_unexpected_and_framework_failures_stay_fail(self):
        junit = (
            "<testsuite>"
            '<testcase classname="normal" name="a(normal)">'
            '<failure type="unexpected failure" message="bad exit">x</failure>'
            "</testcase>"
            '<testcase classname="normal" name="b(normal)">'
            '<error type="framework failure" message="fw">y</error>'
            "</testcase>"
            '<testcase classname="normal" name="c(normal)"/>'
            "</testsuite>")
        raws = {t: r for _, t, _, r in self._parse_junit(junit)}
        self.assertEqual(raws, {"a": "FAIL", "b": "FAIL", "c": "PASS"})

    def test_all_known_sections_parse_and_pre_section_lines_ignored(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "s.txt"
            path.write_text(
                "OVERALL SUMMARY for test run started at X\n"
                "   codeGen/should_run  Early [x] (normal)\n"
                "Unexpected passes:\n"
                "   concurrent  T1 [ok] (normal)\n"
                "Unexpected failures:\n"
                "   codeGen/should_run  T2 [bad] (normal)\n"
                "Expected failures:\n"
                "   rts  T3 [known] (normal)\n",
                encoding="utf-8")
            entries = TPM.parse_runtests_summary(str(path))
        self.assertEqual(
            entries,
            [("concurrent", "T1", "normal", "unexpected_pass"),
             ("codeGen/should_run", "T2", "normal", "FAIL"),
             ("rts", "T3", "normal", "fail_expected")])

    def test_real_store_fragile_evidence_matches_oracle_accounting(self):
        store = PROF.load_store(str(STORE))
        target = None
        for run in store["runs"]:
            if run.get("run_id", "").endswith("a67784a40"):
                target = run
        self.assertIsNotNone(target)
        details = target.get("details", {})
        fails = [key for key, val in target["outcomes"].items()
                 if val == "FAIL"]
        fragile = [key for key in fails
                   if str(details.get(key, "")).startswith(
                       "fragile failure")]
        # The oracle's own summary counts 9 unexpected failures; the 3
        # fragile outcomes below are the exact extras the conflated
        # ingest reported as unexpected FAILs.
        self.assertEqual(len(fragile), 3)
        self.assertIn("9 unexpected failures",
                      target.get("summary_text", ""))
        self.assertEqual(
            sorted(fragile),
            ["cmm/should_fail:T24474-cmm-override-g0",
             "ghci/should_run:T3171",
             "rts/linker/T24171:T24171"])

    def test_parser_extracts_real_expectation_markers(self):
        src = (PINNED_TESTS / "ghci/should_run/all.T").read_text(
            encoding="utf-8")
        parsed = TPARSER.parse_t_source(
            src, t_relpath="ghci/should_run/all.T",
            suite_relpath="ghci/should_run")
        by_name = {rec["name"]: rec for rec in parsed.records}
        rec = by_name["T3171"]
        self.assertIn("fragile", rec["gates"])
        kinds = [mark["kind"] for mark in rec["markers"]]
        self.assertIn("fragile", kinds)
        src = (PINNED_TESTS / "concurrent/should_run/all.T").read_text(
            encoding="utf-8")
        parsed = TPARSER.parse_t_source(
            src, t_relpath="concurrent/should_run/all.T",
            suite_relpath="concurrent/should_run")
        by_name = {rec["name"]: rec for rec in parsed.records}
        rec = by_name["T367_letnoescape"]
        self.assertIn("expect_broken_for", rec["gates"])
        self.assertEqual(
            [(mark["ticket"], mark["ways"]) for mark in rec["markers"]
             if mark["kind"] == "expect_broken_for"],
            [(7297, ["optllvm"])])

    def test_report_title_names_actual_selection(self):
        metrics = {
            "fixtures": [{"test_id": "codeGen/should_run:cc0",
                          "path": "cc0.hs", "kind": "k", "hs_bytes": 7}],
            "baselines": {},
            "multifile": {"status": "unavailable"},
            "toolchain": {},
            "scaling": {
                "stage_a_frontend": {"points": 0, "r2_linear": 0.0,
                                     "r2_quadratic": 0.0,
                                     "verdict": "insufficient"},
                "stage_b_lowering": {"points": 0, "r2_linear": 0.0,
                                     "r2_quadratic": 0.0,
                                     "verdict": "insufficient"}}}
        report = PROF.build_report(
            ["codeGen/should_run:cc0"], "facet", "base",
            {"codeGen": 1}, ("codeGen",), metrics,
            {"verdict": "constant", "deadline_s": 30.0,
             "median_stage_a_s": None, "median_stage_b_s": None,
             "single_module_total_s": None, "cold_start_share": None,
             "phase_totals_s": {}, "reasons": []}, None)
        report["selection"]["target"] = "temurin-jar"
        report["selection"]["way"] = "opt"
        text = PROF.render_markdown(report)
        self.assertIn("# Pixel timeout stage profile (temurin-jar/opt)",
                      text)
        self.assertIn("codeGen/should_run:cc0", text)


class NegativeClosuresTest(unittest.TestCase):
    """Negative (-) leg: corrupt and unknown inputs fail closed."""

    def test_unknown_failure_type_stays_fail_never_invented(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "j.xml"
            path.write_text(
                "<testsuite>"
                '<testcase classname="normal" name="z(normal)">'
                '<failure type="mysterious new bucket">???</failure>'
                "</testcase></testsuite>",
                encoding="utf-8")
            entries = TPM.parse_runtests_junit(str(path))
        self.assertEqual(entries[0][3], "FAIL")

    def test_malformed_junit_and_missing_summary_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.xml"
            bad.write_text("<testsuite><oops>", encoding="utf-8")
            with self.assertRaises(ValueError):
                TPM.parse_runtests_junit(str(bad))
            with self.assertRaises(ValueError):
                TPM.parse_runtests_summary(str(Path(tmp) / "absent.txt"))

    def test_unknown_status_never_renders_silently(self):
        with self.assertRaises(ValueError):
            TPM.canonical_status("SOME_FUTURE_VERDICT")
        with self.assertRaises(ValueError):
            TPM.fine_bucket("SOME_FUTURE_VERDICT")

    def test_store_without_baseline_names_baseline(self):
        store = {"schema": 1, "runs": [
            {"run_id": "x", "target": "jvm-temurin", "way": "O2",
             "outcomes": {}}]}
        with self.assertRaises(PROF.ProfileError) as ctx:
            PROF.select_sample(store)
        self.assertIn("baseline", str(ctx.exception))

    def test_store_without_facet_names_facet(self):
        store = {"schema": 1, "runs": [
            {"run_id": "b", "target": "stock",
             "way": "normal", "outcomes": {}}]}
        with self.assertRaises(PROF.ProfileError) as ctx:
            PROF.select_sample(store, "temurin-jar", "opt")
        self.assertIn("temurin-jar/opt", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
