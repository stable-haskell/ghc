# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w275-s2d): XPASS classification surfacing.

Regression: ``classify_ingested`` already normalizes stale file-scoped
``req_th`` XPASS to PASS and keeps genuine ``expect_broken`` XPASS, but
every surviving UNEXPECTED_PASS in the top buckets (``th/``,
``annotations/``, ``should_fail/``) rendered identically -- dashboard
triage could not tell a genuinely implemented pass (upstream should
drop the marker) from a gateless/missing-expectation diagnostic that
still needs audit. ``xpass_diagnostic``/``xpass_triage_counts`` tag
each XPASS ``genuine_*`` vs ``stale_req_th`` vs ``gateless``/``unknown``
per bucket; real FAILs stay strict (INV-TEST-003).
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

tpm = _load("testsuite_pixel_matrix", "w275_tpm")
te = _load("testsuite_expected", "w275_te")
CI, DIAG = tpm.classify_ingested, tpm.xpass_diagnostic

def _t(tid, s=None, r="compile", g=None, xb=None):
    t = {"id": tid, "r": r}
    if s is not None: t["s"] = s
    if g is not None: t["g"] = g
    if xb is not None: t["xb"] = xb
    return t

GENUINE = _t("th:T13587", "th", g=["expect_broken"], xb=[13587])
EXFAIL = _t("parser/should_fail:X", "parser/should_fail",
            "compile_fail", ["expect_fail"])
STALE_INLINE = _t("annotations/should_compile:ann01",
                  "annotations/should_compile", g=["req_th"])
STALE_FILE = _t("th:ClosedFam1TH", "th")
GATELESS_THSF = [_t("th/wasm:T25473", "th/wasm", "multimod_compile"),
                 _t("parser/should_fail:Z", "parser/should_fail",
                    "compile_fail"),
                 _t("codeGen/should_fail:Y", "codeGen/should_fail",
                    "compile_fail")]
MISMATCH = _t("th:T25252", "th", g=["expect_broken_for", "req_th"],
              xb=[[25260, ["ext-interp"]]])

class Regression(unittest.TestCase):
    def test_xpass_buckets_now_tagged(self):
        cases = [(GENUINE, "th", "genuine_expect_broken"),
                 (EXFAIL, "should_fail", "genuine_expect_fail"),
                 (STALE_INLINE, "annotations", "stale_req_th"),
                 (STALE_FILE, "th", "stale_req_th")]
        for t, bucket, tag in cases:
            d = DIAG("unexpected_pass", t, "normal")
            self.assertEqual((d["bucket"], d["tag"]), (bucket, tag), t["id"])
            self.assertEqual(te.xpass_tag(t, "normal"), tag, t["id"])
            self.assertEqual(te.suite_bucket(t), bucket, t["id"])
        for t in GATELESS_THSF:
            d = DIAG("XPASS", t, "normal")
            self.assertEqual(d["tag"], "gateless", t["id"])
            self.assertFalse(d["genuine"], t["id"])

    def test_triage_counts_split_genuine_from_gateless(self):
        tests = [GENUINE, STALE_FILE] + GATELESS_THSF
        by_id = {t["id"]: t for t in tests}
        outcomes = {t["id"]: "unexpected_pass" for t in tests}
        counts = tpm.xpass_triage_counts(outcomes, by_id, "normal")
        self.assertEqual(counts["th:genuine_expect_broken"], 1)
        self.assertEqual(counts["th:gateless"], 1)
        self.assertEqual(counts["should_fail:gateless"], 2)
        self.assertNotIn("th:stale_req_th", counts)  # normalized to PASS

class Positive(unittest.TestCase):
    def test_stale_normalizes_genuine_preserved(self):
        for t in (STALE_INLINE, STALE_FILE):
            self.assertEqual(CI("unexpected_pass", t, "normal"), "PASS")
            self.assertFalse(DIAG("unexpected_pass", t, "normal")["genuine"])
        for t, tag in ((GENUINE, "genuine_expect_broken"),
                       (EXFAIL, "genuine_expect_fail")):
            d = DIAG("unexpected_pass", t, "normal")
            self.assertEqual(CI("unexpected_pass", t, "normal"),
                             "UNEXPECTED_PASS")
            self.assertEqual(d["tag"], tag)
            self.assertTrue(d["genuine"])
        # Way-mismatched xb: stale funnel on normal, genuine on ext-interp.
        self.assertEqual(DIAG("unexpected_pass", MISMATCH, "normal")["tag"],
                         "stale_req_th")
        self.assertEqual(DIAG("unexpected_pass", MISMATCH,
                              "ext-interp")["tag"], "genuine_expect_broken")

class Negative(unittest.TestCase):
    def test_real_failures_stay_strict(self):
        for t in (GENUINE, STALE_INLINE, STALE_FILE, EXFAIL):
            self.assertEqual(DIAG("FAIL", t, "normal")["tag"], "not_xpass")
        # Ungated FAIL stays FAIL; gated FAIL is EXPECTED_BROKEN (upstream
        # semantics) -- either way a real failure never becomes PASS/XPASS.
        for t in (STALE_INLINE, STALE_FILE):
            for raw in ("FAIL", "FAIL:COMPILE", "FAIL:RUN_TIMEOUT"):
                self.assertEqual(CI(raw, t, "normal"), "FAIL", (raw, t["id"]))
        for raw in ("FAIL", "FAIL:COMPILE"):
            self.assertEqual(CI(raw, GENUINE, "normal"), "EXPECTED_BROKEN")

    def test_malformed_fails_closed_unknown(self):
        bad = _t("th:Bad", "th", g=["req_th"], xb=[[1, ["normal"], "x"]])
        for t in (bad, None, "nope", {}):
            d = DIAG("unexpected_pass", t, "normal")
            self.assertEqual(d["tag"], "unknown", repr(t))
            self.assertEqual(d["status"], "UNEXPECTED_PASS", repr(t))

if __name__ == "__main__":
    unittest.main()
