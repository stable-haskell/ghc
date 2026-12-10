# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w273-s1c): stale XPASS audit (annotations/,
should_fail, th/) in ``testsuite_pixel_matrix.classify_ingested``.

Regression: w271 recognized only inline req_th/req_interp gates and
exact suites ``th``/``th/overloaded``. It missed (a) minimal records
whose suite is uniformly req_th/req_interp in pinned ``all.T``
(``annotations/should_*``, th sub-suites) and (b) way-precise
``expect_broken_for``: ``th:T25252`` xb ``[[25260, ['ext-interp']]]``
leaves only the stale req_th funnel on ``normal``, yet the blanket
gate-tag guard kept XPASS. Genuine/gateless/raw-FAIL unchanged.
"""
from __future__ import annotations
import importlib.util
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

def _load(name):
    spec = importlib.util.spec_from_file_location(
        "w273_" + name, str(ROOT / "scripts" / (name + ".py")))
    mod = importlib.util.module_from_spec(spec)
    sys.modules["w273_" + name] = mod
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
CI = tpm.classify_ingested
XP = ("unexpected_pass", "pass_unexpected", "XPASS", "UNEXPECTED_PASS")


def _t(tid, s=None, r="compile", g=None, xb=None):
    t = {"id": tid, "r": r}
    if s is not None:
        t["s"] = s
    if g is not None:
        t["g"] = g
    if xb is not None:
        t["xb"] = xb
    return t

class Regression(unittest.TestCase):
    def test_minimal_audited_suites_normalize(self):
        cases = [
            _t("annotations/should_compile:ann01"),
            _t("annotations/should_fail:annfail01", r="compile_fail"),
            _t("annotations/should_compile/th:annth_make",
               r="makefile_test"),
            _t("th/should_compile/T13949:T13949", r="multimod_compile"),
            _t("th/T2014:T2014", r="makefile_test"),
            _t("annotations/should_fail:annfail02",
               s="annotations/should_fail", r="compile_fail"),
        ]
        for t in cases:
            for raw in XP:
                self.assertEqual(CI(raw, t, "normal", apply_gates=False),
                                 "PASS", (raw, t["id"]))

    def test_way_mismatched_expect_broken_for_normalizes(self):
        # Catalog shape of th:T25252: xb applies to ext-interp only.
        t = _t("th:T25252", s="th",
               g=["arch_specific", "expect_broken_for", "req_c",
                  "req_th"], xb=[[25260, ["ext-interp"]]])
        self.assertEqual(CI("unexpected_pass", t, "normal",
                            apply_gates=False), "PASS")
        self.assertEqual(CI("unexpected_pass", t, "ext-interp",
                            apply_gates=False), "UNEXPECTED_PASS")

class Positive(unittest.TestCase):
    def test_catalog_shapes_normalize(self):
        cases = [
            _t("annotations/should_compile:ann01",
               "annotations/should_compile", g=["req_th"]),
            _t("annotations/should_fail:annfail01",
               "annotations/should_fail", "compile_fail", ["req_th"]),
            _t("dependent/should_fail:RAE_T32a", "dependent/should_fail",
               "compile_fail", ["req_th"]),
            _t("th:ClosedFam1TH", "th"),
            _t("th/overloaded:TH_overloaded_csp", "th/overloaded",
               "compile_and_run"),
        ]
        for t in cases:
            for raw in XP:
                self.assertEqual(CI(raw, t, "normal"), "PASS", t["id"])
            self.assertEqual(tpm._cell_status(["unexpected_pass"], t,
                                              "normal"), "PASS", t["id"])

class Negative(unittest.TestCase):
    def test_genuine_expectations_preserved(self):
        cases = [
            _t("th:T13587", "th", g=["expect_broken"], xb=[13587]),
            _t("annotations/should_compile/T13818:T13818",
               "annotations/should_compile/T13818", "multimod_compile",
               ["req_interp", "expect_broken"], [13818]),
            _t("x:T", "th", g=["expect_fail"]),
            _t("th:T20674", "th/T20674", "multimod_compile",
               ["expect_broken"], [20674]),
        ]
        for t in cases:
            self.assertEqual(CI("unexpected_pass", t, "normal",
                                apply_gates=False), "UNEXPECTED_PASS",
                             t["id"])

    def test_gateless_non_audited_preserved(self):
        cases = [
            _t("th/wasm:T25473", "th/wasm", "multimod_compile"),
            _t("th/TH_linker:path_with_commas", "th/TH_linker",
               "makefile_test"),
            _t("parser/should_fail:X", "parser/should_fail",
               "compile_fail"),
            _t("codeGen/should_run:PopCnt", "codeGen/should_run",
               "compile_and_run"),
        ]
        for t in cases:
            self.assertEqual(CI("unexpected_pass", t, "normal",
                                apply_gates=False), "UNEXPECTED_PASS",
                             t["id"])
            self.assertEqual(CI("PASS", t, "normal"), "PASS", t["id"])

    def test_raw_fail_never_passes(self):
        cases = [
            _t("annotations/should_fail:annfail01",
               "annotations/should_fail", "compile_fail", ["req_th"]),
            _t("th:ClosedFam1TH", "th"),
        ]
        for t in cases:
            for raw in ("FAIL", "fail", "unexpected_failure",
                        "FAIL:COMPILE",
                        "FAIL:UNEXPECTED_COMPILE_SUCCESS"):
                for gates in (True, False):
                    self.assertEqual(
                        CI(raw, t, "normal", apply_gates=gates), "FAIL",
                        (raw, t["id"], gates))


if __name__ == "__main__":
    unittest.main()
