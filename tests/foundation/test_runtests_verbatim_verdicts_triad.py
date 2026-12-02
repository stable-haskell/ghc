# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 112 INV-QUAL-007 triad: ``ingest_runtests`` keeps verdicts verbatim.

Upstream ``runtests.py`` natively evaluates every ``.T`` file's
``expect_broken`` / ``when(opsys(...), ...)`` guards and already
distinguishes ``expected pass`` from ``unexpected pass`` /
``expected failure`` in its JUnit XML + summary output.  Per
``INV-TEST-001``, :func:`ingest_runtests` must therefore preserve those
verdicts verbatim (``apply_gates=False``) instead of re-applying the
static cross-platform catalog gates, which misclassified 71-76 upstream
expected passes as ``UNEXPECTED_PASS``.
"""

import importlib.util
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")


class RuntestsVerbatimVerdictsTriadTest(unittest.TestCase):
    """INV-QUAL-007 triad for verbatim ``runtests.py`` verdict ingestion."""

    def _by_id(self):
        tests = [
            {"id": "concurrent:T1234", "b": 1, "s": "concurrent",
             "f": "concurrent/all.T", "l": 1, "n": "T1234",
             "r": "compile", "col": 0,
             "g": ["expect_broken"]},
            {"id": "codeGen/should_run:PopCnt", "b": 1,
             "s": "codeGen/should_run", "f": "codeGen/should_run/all.T",
             "l": 2, "n": "PopCnt", "r": "compile", "col": 1},
            {"id": "th:TH_mkName", "b": 1, "s": "th",
             "f": "th/all.T", "l": 3, "n": "TH_mkName",
             "r": "compile", "col": 2,
             "g": ["expect_broken"]},
        ]
        return {t["id"]: t for t in tests}

    def _ingest(self, by_id, junit_text, summary_text=None):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            junit_p = Path(tmp) / "junit.xml"
            junit_p.write_text(junit_text, encoding="utf-8")
            kwargs = {}
            if summary_text is not None:
                sum_p = Path(tmp) / "summary.txt"
                sum_p.write_text(summary_text, encoding="utf-8")
                kwargs["summary_path"] = str(sum_p)
            runs = tpm.ingest_runtests(str(junit_p), by_id,
                                      target="jvm", way="normal",
                                      commit="abcdef1234567890",
                                      **kwargs)
        return runs

    def test_regression_gated_pass_stays_pass(self):
        # Regression: a JUnit PASS for a test whose catalog entry carries
        # an expect_broken gate used to be reclassified to
        # UNEXPECTED_PASS by the static catalog gates.  Upstream already
        # evaluated the expectation natively (an expected pass IS a
        # pass there), so the verdict must stay PASS verbatim.
        by_id = self._by_id()
        junit = ('<testsuite>'
                 '<testcase classname="normal" name="T1234(normal)"/>'
                 '<testcase classname="normal" name="PopCnt(normal)"/>'
                 '</testsuite>')
        runs = self._ingest(by_id, junit)
        self.assertEqual(runs[0]["outcomes"]["concurrent:T1234"], "PASS")
        self.assertEqual(
            runs[0]["outcomes"]["codeGen/should_run:PopCnt"], "PASS")

    def test_positive_upstream_xpass_and_xfail_preserved(self):
        # Positive (+): explicit upstream UNEXPECTED_PASS (unexpected
        # pass in the summary) and EXPECTED_BROKEN (expected failure in
        # the summary) survive ingestion verbatim — including on a
        # gated test, where the source verdict already encodes the
        # expectation outcome.
        by_id = self._by_id()
        junit = ('<testsuite>'
                 '<testcase classname="normal" name="T1234(normal)"/>'
                 '<testcase classname="normal" name="PopCnt(normal)"/>'
                 '<testcase classname="normal" name="TH_mkName(normal)"/>'
                 '</testsuite>')
        summary = (
            "OVERALL SUMMARY for test run started at Thu Nov 27 10:00:00 UTC 2026\n"
            "  3 total tests, which gave rise to\n"
            "  3 test cases, of which\n"
            "  1 expected passes\n"
            "  1 expected failures\n"
            "  1 unexpected passes\n"
            "\n"
            "Unexpected passes:\n"
            "   concurrent  T1234 [unexpected] (normal)\n"
            "Expected failures:\n"
            "   th  TH_mkName [broken] (normal)\n"
        )
        runs = self._ingest(by_id, junit, summary)
        self.assertEqual(runs[0]["outcomes"]["concurrent:T1234"],
                         "UNEXPECTED_PASS")
        self.assertEqual(runs[0]["outcomes"]["th:TH_mkName"],
                         "EXPECTED_BROKEN")
        # The untouched expected pass stays a plain PASS.
        self.assertEqual(
            runs[0]["outcomes"]["codeGen/should_run:PopCnt"], "PASS")

    def test_negative_ledger_sources_still_apply_gates(self):
        # Negative (-): sources without native expectation evaluation
        # (the ledger) still apply the static catalog gates through the
        # unchanged apply_gates=True default.
        gated = self._by_id()["concurrent:T1234"]
        self.assertEqual(tpm.classify_ingested("PASS", gated, "normal"),
                         "UNEXPECTED_PASS")
        self.assertEqual(tpm.classify_ingested("FAIL", gated, "normal"),
                         "EXPECTED_BROKEN")
        # And the default was not flipped globally.
        import inspect
        self.assertTrue(
            inspect.signature(tpm.classify_ingested)
            .parameters["apply_gates"].default)


if __name__ == "__main__":
    unittest.main()
