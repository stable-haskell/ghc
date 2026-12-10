#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w277-s2d): perf ``[pre_cmd failed: 2]`` routing.

Regression: on darwin-4 (ada174bf9) ``size_hello_artifact_gzip`` and
``size_hello_unicode_gzip`` surfaced as plain ``FAIL`` pixels. Their
summary reason ``[pre_cmd failed: 2]`` is a harness/framework failure
(setup never ran the test), but both parsers dropped the reason and
mapped every framework failure to ``FAIL``, conflating "never ran"
with a real regression -- and, under gates, masking it as
EXPECTED_BROKEN. Fix: reason-aware routing to
``BLOCKED:PRE_CMD_FAILED`` in summary + JUnit parsers (mirrored in
``testsuite_expected``), so ``classify_ingested`` yields ``BLOCKED``.

Positive (+): both size_hello names, case/whitespace variants, and a
JUnit framework failure carrying the pre_cmd detail route BLOCKED;
retries keep FAIL-wins. Negative (-): other framework reasons
(``[exit code]``, ``[post_cmd failed: 2]``, bare ``[pre_cmd]``) and
real unexpected failures stay FAIL; XPASS/expect_broken tagging is
unchanged -- no real expectation is loosened (INV-TEST-001/003).
"""
import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


TPM = _load("testsuite_pixel_matrix")
EXP = _load("testsuite_expected")
NAMES = ("size_hello_artifact_gzip", "size_hello_unicode_gzip")


def _summary(text):
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "s.txt"
        path.write_text(text, encoding="utf-8")
        return TPM.parse_runtests_summary(str(path))


def _junit(body):
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "j.xml"
        path.write_text("<testsuite>%s</testsuite>" % body, encoding="utf-8")
        return TPM.parse_runtests_junit(str(path))


class PrecmdRoutingTriad(unittest.TestCase):
    def test_regression_size_hello_precmd_summary_is_blocked(self):
        entries = _summary(
            "Framework failures:\n"
            "   perf/should_run  size_hello_artifact_gzip "
            "[pre_cmd failed: 2] (normal)\n"
            "   perf/should_run  size_hello_unicode_gzip "
            "[pre_cmd failed: 2] (normal)\n")
        self.assertEqual([e[1] for e in entries], list(NAMES))
        for _dir, _name, _way, raw in entries:
            self.assertEqual(raw, "BLOCKED:PRE_CMD_FAILED")
            gated = {"id": "perf/should_run:x", "g": ["expect_broken"]}
            self.assertEqual(
                TPM.classify_ingested(raw, gated, "normal"), "BLOCKED")

    def test_positive_junit_and_case_variants_route_blocked(self):
        raws = {t: r for _d, t, _w, r in _junit(
            '<testcase classname="normal" name="size_hello_unicode_gzip'
            '(normal)"><error type="framework failure" message="fw">'
            "setup [PRE_CMD  FAILED: 2]</error></testcase>")}
        self.assertEqual(raws["size_hello_unicode_gzip"],
                         "BLOCKED:PRE_CMD_FAILED")
        entries = _summary(
            "Framework failures:\n   perf/should_run  t1 "
            "[pre_cmd failed: 2] (normal)\n")
        self.assertEqual(entries[0][3], EXP.PRE_CMD_FAILED_RAW)
        self.assertEqual(TPM.classify_ingested(
            EXP.PRE_CMD_FAILED_RAW, {"g": []}, "normal"), "BLOCKED")

    def test_positive_fail_wins_retry_collapse(self):
        test = {"id": "perf/should_run:x", "g": []}
        self.assertEqual(
            TPM._cell_status(["BLOCKED:PRE_CMD_FAILED", "FAIL"],
                             test, "normal"), "FAIL")

    def test_negative_real_and_other_framework_failures_stay_fail(self):
        entries = _summary(
            "Unexpected failures:\n   perf/should_run  real1 "
            "[exit code] (normal)\n"
            "Framework failures:\n   perf/should_run  fw1 "
            "[exit code] (normal)\n   perf/should_run  fw2 "
            "[post_cmd failed: 2] (normal)\n   perf/should_run  fw3 "
            "[pre_cmd] (normal)\n")
        self.assertEqual([e[3] for e in entries], ["FAIL"] * 4)
        raws = {t: r for _d, t, _w, r in _junit(
            '<testcase classname="normal" name="fwobj(normal)">'
            '<error type="framework failure" message="fw">y</error>'
            "</testcase>")}
        self.assertEqual(raws["fwobj"], "FAIL")

    def test_negative_expectations_not_loosened(self):
        broken = {"id": "perf/should_run:x", "g": ["expect_broken"]}
        self.assertEqual(TPM.classify_ingested(
            "unexpected_pass", broken, "normal"), "UNEXPECTED_PASS")
        self.assertEqual(TPM.classify_ingested(
            "FAIL", broken, "normal"), "EXPECTED_BROKEN")
        diag = TPM.xpass_diagnostic(
            "BLOCKED:PRE_CMD_FAILED", {"g": []}, "normal")
        self.assertEqual((diag["status"], diag["genuine"]),
                         ("BLOCKED", False))

    def test_negative_mirror_agreement_and_fail_closed_predicate(self):
        self.assertEqual(TPM.PRE_CMD_FAILED_RAW, EXP.PRE_CMD_FAILED_RAW)
        for text in ("[pre_cmd failed: 2]", "Pre_Cmd   Failed", "", None, 2):
            self.assertEqual(TPM.is_pre_cmd_failed(text),
                             EXP.is_pre_cmd_failed(text))
        self.assertTrue(EXP.is_pre_cmd_failed("[pre_cmd failed: 2]"))
        self.assertFalse(EXP.is_pre_cmd_failed("[pre_cmd]"))
        self.assertFalse(EXP.is_pre_cmd_failed(None))
        self.assertEqual(EXP.precmd_blocked_raw("PASS", "pre_cmd failed"),
                         "PASS")


if __name__ == "__main__":
    unittest.main()
