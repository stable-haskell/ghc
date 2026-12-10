# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w276-s2d): XPASS summary reporting hygiene.

Regression: the pixel-matrix and ``testsuite_expected`` mirrors
disagreed on tuple ``xb`` entries (way-precise in one, broken-on-every
-way in the other) and on malformed ``xb`` (genuine vs unknown), so
cluster counts depended on which copy triaged them; string ``ways``
matched by substring; nested ``.../should_fail/...`` suites bucketed
under their parent instead of ``should_fail``; and noisy raw statuses
(whitespace/case from stderr-flavoured sources) fell to ``NOT_RUN``.
Real FAILs stay FAIL (INV-TEST-003): normalization never upgrades one.
"""
from __future__ import annotations
import importlib.util, sys, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

def _load(name, alias):
    spec = importlib.util.spec_from_file_location(
        alias, str(ROOT / "scripts" / (name + ".py")))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[alias] = mod
    spec.loader.exec_module(mod)
    return mod

tpm = _load("testsuite_pixel_matrix", "w276_tpm")
te = _load("testsuite_expected", "w276_te")
CI, DIAG, COUNTS = tpm.classify_ingested, tpm.xpass_diagnostic, tpm.xpass_triage_counts

def _t(tid, s=None, r="compile", g=None, xb=None):
    t = {"id": tid, "r": r}
    if s is not None: t["s"] = s
    if g is not None: t["g"] = g
    if xb is not None: t["xb"] = xb
    return t

GENUINE = _t("th:T13587", "th", g=["expect_broken"], xb=[13587])
TUPLE_XB = _t("th:T25252", "th", g=["req_th"], xb=[(25260, ["ext-interp"])])
STALE = _t("th:ClosedFam1TH", "th")
NESTED_SF = _t("parser/should_fail/sub:Y", "parser/should_fail/sub",
               "compile_fail")
BADLEN = _t("th:Bad", "th", g=["req_th"], xb=[[1, ["normal"], "x"]])
STRWAYS = _t("th:Bad2", "th", g=["req_th"], xb=[[1, "normal-ext"]])

class Regression(unittest.TestCase):
    def test_mirrors_agree_on_xb(self):
        # Tuple xb is way-precise in both copies; malformed xb fails
        # closed to unknown in both (never genuine, never stale).
        self.assertEqual(DIAG("unexpected_pass", TUPLE_XB, "normal")["tag"],
                         "stale_req_th")
        self.assertEqual(te.xpass_tag(TUPLE_XB, "normal"), "stale_req_th")
        self.assertEqual(DIAG("unexpected_pass", TUPLE_XB, "ext-interp")["tag"],
                         "genuine_expect_broken")
        for bad in (BADLEN, STRWAYS):
            d = DIAG("unexpected_pass", bad, "normal")
            self.assertEqual((d["tag"], d["status"]),
                             ("unknown", "UNEXPECTED_PASS"), bad["id"])
            self.assertEqual(te.xpass_tag(bad, "normal"), "unknown", bad["id"])

    def test_nested_should_fail_buckets_and_counts(self):
        for t, bucket in ((NESTED_SF, "should_fail"),
                          (_t("a/b/should_fail:Z", "a/b/should_fail"), "should_fail"),
                          (_t("th/should_fail:Z", "th/should_fail"), "th"),
                          (_t("annotations/should_fail:Z",
                              "annotations/should_fail"), "annotations")):
            self.assertEqual(te.suite_bucket(t), bucket, t["id"])
            self.assertEqual(DIAG("XPASS", t, "normal")["bucket"], bucket, t["id"])
        counts = COUNTS({NESTED_SF["id"]: "unexpected_pass"},
                        {NESTED_SF["id"]: NESTED_SF}, "normal")
        self.assertEqual(counts, {"should_fail:gateless": 1})

    def test_noisy_raw_status_normalizes(self):
        self.assertEqual(CI("  unexpected_pass\n", GENUINE, "normal"),
                         "UNEXPECTED_PASS")
        self.assertEqual(DIAG(" XPass ", GENUINE, "normal")["tag"],
                         "genuine_expect_broken")
        self.assertEqual(CI("Unexpected Pass", STALE, "normal"), "PASS")
        for fn in (tpm.normalize_raw_status, te.normalize_raw_status):
            self.assertEqual(fn(" fail:compile "), "FAIL:COMPILE")
            self.assertEqual(fn("??"), "??")

class Positive(unittest.TestCase):
    def test_genuine_and_stale_preserved(self):
        d = DIAG("unexpected_pass", GENUINE, "normal")
        self.assertEqual((d["status"], d["genuine"]), ("UNEXPECTED_PASS", True))
        self.assertEqual(CI("unexpected_pass", STALE, "normal"), "PASS")
        counts = COUNTS({GENUINE["id"]: "unexpected_pass", STALE["id"]: "unexpected_pass"},
                        {GENUINE["id"]: GENUINE, STALE["id"]: STALE}, "normal")
        self.assertEqual(counts, {"th:genuine_expect_broken": 1})

    def test_suite_spelling_variants_bucket_same(self):
        for suite in ("parser/should_fail", "parser\\should_fail",
                      "./parser/should_fail/", "parser//should_fail"):
            t = _t("parser/should_fail:Y", suite, "compile_fail")
            self.assertEqual(te.suite_bucket(t), "should_fail", suite)
            self.assertEqual(DIAG("XPASS", t, "normal")["bucket"],
                             "should_fail", suite)
        t = _t("./th:Y", "./th\\", g=["req_th"])
        self.assertEqual(DIAG("unexpected_pass", t, "normal")["tag"],
                         "stale_req_th")

class Negative(unittest.TestCase):
    def test_failures_never_weakened(self):
        for t in (GENUINE, STALE, TUPLE_XB):
            for raw in ("FAIL", " fail ", "FAIL:COMPILE", "fail:run_timeout"):
                self.assertNotEqual(CI(raw, t, "normal"), "PASS", (raw, t["id"]))
        self.assertEqual(CI(" fail:compile ", STALE, "normal"), "FAIL")
        self.assertEqual(CI("FAIL", GENUINE, "normal"), "EXPECTED_BROKEN")
        self.assertEqual(DIAG("FAIL", GENUINE, "normal")["tag"], "not_xpass")

    def test_malformed_and_unknown_fail_closed(self):
        for t in (BADLEN, STRWAYS, None, "nope", {}):
            d = DIAG("unexpected_pass", t, "normal")
            self.assertEqual((d["tag"], d["status"]),
                             ("unknown", "UNEXPECTED_PASS"), repr(t))
        self.assertEqual(CI("garbage-status", STALE, "normal"), "NOT_RUN")
        self.assertEqual(CI(None, STALE, "normal"), "NOT_RUN")

if __name__ == "__main__":
    unittest.main()
