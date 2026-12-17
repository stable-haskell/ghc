# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w325): pixel/expected gate + reason mirror parity.

Regression: ``testsuite_pixel_matrix`` kept local loose copies of the
``testsuite_expected`` predicates.  Two divergences changed verdicts
on malformed/noisy inputs while valid catalog evidence matched:

* ``normalize_raw_status`` reason logic: the pixel copy kept a
  spurious leading ``_`` (``FAIL: pre cmd failed`` ->
  ``FAIL:_PRE_CMD_FAILED``) and kept an empty reason (``FAIL:`` ->
  ``FAIL:``), where the expected copy strips separator underscores
  and drops the empty reason.
* ``_gates`` strictness: the pixel copy used ``test.get("g") or []``,
  so a bare-string ``g="expect_broken"`` substring-matched to a
  genuine tag and a string ``xb`` iterated chars to genuine, where
  the expected copy fails closed (``ValueError`` -> ``unknown``).

Fix: the pixel predicates delegate to the shared
``testsuite_expected`` helpers when importable (local fallbacks kept
synced).  Valid records (catalog ``g`` is always a list or absent;
``xb`` entries are tickets or ``[ticket, ways]``) classify exactly
as before; only malformed shapes and noisy reason spellings change,
and a FAIL token never becomes PASS/XPASS (INV-TEST-003).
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

tpm = _load("testsuite_pixel_matrix", "w325_tpm")
te = _load("testsuite_expected", "w325_te")
CI, DIAG, NORM = tpm.classify_ingested, tpm.xpass_diagnostic, tpm.normalize_raw_status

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
GATELESS = _t("parser/should_fail:Z", "parser/should_fail", "compile_fail")
MISMATCH = _t("th:T25252", "th", g=["expect_broken_for", "req_th"],
              xb=[[25260, ["ext-interp"]]])

VALID_RECORDS = [
    GENUINE, EXFAIL, STALE_INLINE, STALE_FILE, GATELESS, MISMATCH,
    _t("x:T4", "th", "compile", ["expect_fail", "arch_specific"]),
    _t("x:T5", "th", "run", ["expect_fail"]),
    _t("x:T9", "th", "compile", g=("req_interp",)),
    _t("x:T10", "th", "compile", xb=[(123, ["normal"])]),
    _t("x:T11", "th", "compile", xb=[None]),
    _t("x:T12", "th/overloaded", "compile"),
]

class Regression(unittest.TestCase):
    def test_normalize_reason_now_matches_expected(self):
        cases = [
            ("FAIL: pre cmd failed", "FAIL:PRE_CMD_FAILED"),
            ("FAIL: compile timeout", "FAIL:COMPILE_TIMEOUT"),
            ("fail:__run__", "FAIL:RUN"),
            ("FAIL:", "FAIL"),
            ("fail:_", "FAIL"),
        ]
        for raw, want in cases:
            self.assertEqual(NORM(raw), want, raw)
            self.assertEqual(te.normalize_raw_status(raw), want, raw)

    def test_malformed_gates_no_longer_grant_genuine(self):
        bad = [
            _t("th:BadG", "th", g="expect_broken"),
            _t("th:BadX", "th", xb="13587"),
            _t("th:BadE", "th", xb=["oops"]),
        ]
        for t in bad:
            d = DIAG("unexpected_pass", t, "normal")
            self.assertEqual(d["tag"], "unknown", repr(t))
            self.assertEqual(d["status"], "UNEXPECTED_PASS", repr(t))
            self.assertEqual(te.xpass_tag(t, "normal"), "unknown", repr(t))

class Positive(unittest.TestCase):
    def test_valid_predicates_match_expected_exactly(self):
        for t in VALID_RECORDS:
            for way in ("normal", "ext-interp"):
                self.assertEqual(tpm._expect_broken(t, way),
                                 te.expect_broken(t, way), (t["id"], way))
                self.assertEqual(tpm._stale_req_th_xpass(t, way),
                                 te.stale_req_th_xpass(t, way), (t["id"], way))
            self.assertEqual(tpm._expect_fail_gated(t),
                             te.expect_fail_gated(t), t["id"])
            self.assertEqual(list(tpm._gates(t)), list(te._gates(t)), t["id"])
            self.assertEqual(DIAG("unexpected_pass", t, "normal")["tag"],
                             te.xpass_tag(t, "normal"), t["id"])

    def test_valid_verdicts_unchanged(self):
        # Genuine XPASS preserved; stale req_th XPASS normalized to PASS.
        self.assertEqual(CI("unexpected_pass", GENUINE, "normal"),
                         "UNEXPECTED_PASS")
        self.assertEqual(CI("unexpected_pass", STALE_INLINE, "normal"), "PASS")
        self.assertEqual(CI("unexpected_pass", STALE_FILE, "normal"), "PASS")
        self.assertEqual(CI("unexpected_pass", MISMATCH, "normal"), "PASS")
        self.assertEqual(CI("unexpected_pass", MISMATCH, "ext-interp"),
                         "UNEXPECTED_PASS")
        self.assertEqual(CI("FAIL", GENUINE, "normal"), "EXPECTED_BROKEN")
        self.assertEqual(CI("FAIL:COMPILE", EXFAIL, "normal"),
                         "EXPECTED_BROKEN")
        self.assertEqual(CI("FAIL", GATELESS, "normal"), "FAIL")

    def test_valid_normalize_spellings_unchanged(self):
        cases = [
            ("FAIL:COMPILE", "FAIL:COMPILE"),
            ("fail:compile_timeout", "FAIL:COMPILE_TIMEOUT"),
            ("blocked:pre_cmd_failed", "BLOCKED:PRE_CMD_FAILED"),
            (" pass ", "PASS"),
            (" XPASS ", "UNEXPECTED_PASS"),
            ("way_na", "SKIPPED"),
            ("weird_status", "weird_status"),
        ]
        for raw, want in cases:
            self.assertEqual(NORM(raw), want, raw)
            self.assertEqual(te.normalize_raw_status(raw), want, raw)
        self.assertIsNone(NORM(None))
        self.assertEqual(NORM(7), 7)

class Negative(unittest.TestCase):
    def test_malformed_gates_fail_closed(self):
        bad_gates = ["expect_broken", {"expect_broken": 1}, 123, True,
                     b"expect_broken"]
        for g in bad_gates:
            t = _t("th:Bad", "th", g=g)
            with self.assertRaises(ValueError, msg=repr(g)):
                tpm._gates(t)
            with self.assertRaises(ValueError, msg=repr(g)):
                te._gates(t)
            d = DIAG("unexpected_pass", t, "normal")
            self.assertEqual((d["tag"], d["status"]),
                             ("unknown", "UNEXPECTED_PASS"), repr(g))

    def test_malformed_xb_fails_closed(self):
        bad_xb = ["13587", {"t": 1}, [True], ["oops"], [1.5], [{}],
                  [[1]], [[1, 2, "x"]], [[1, "normal"]]]
        for xb in bad_xb:
            t = _t("th:Bad", "th", g=["req_th"], xb=xb)
            with self.assertRaises(ValueError, msg=repr(xb)):
                tpm._expect_broken(t, "normal")
            with self.assertRaises(ValueError, msg=repr(xb)):
                te.expect_broken(t, "normal")
            d = DIAG("unexpected_pass", t, "normal")
            self.assertEqual((d["tag"], d["status"]),
                             ("unknown", "UNEXPECTED_PASS"), repr(xb))

    def test_non_dict_and_fail_tokens_fail_closed(self):
        for t in (None, "nope", {}):
            d = DIAG("unexpected_pass", t, "normal")
            self.assertEqual(d["tag"], "unknown", repr(t))
            self.assertEqual(d["status"], "UNEXPECTED_PASS", repr(t))
        # A FAIL token never becomes PASS/XPASS, however noisy.
        for raw in ("FAIL: pre cmd failed", "FAIL:", "fail:_"):
            self.assertTrue(str(NORM(raw)).startswith("FAIL"), raw)
            self.assertEqual(CI(raw, STALE_INLINE, "normal"), "FAIL", raw)
            self.assertEqual(CI(raw, GENUINE, "normal"),
                             "EXPECTED_BROKEN", raw)

if __name__ == "__main__":
    unittest.main()
