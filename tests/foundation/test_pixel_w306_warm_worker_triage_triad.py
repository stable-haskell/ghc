# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w306): warm worker, .T parser, expected, triage.

Regression: malformed ``xb``/``gates`` failed open to genuine XPASS;
``FAIL: <reason>`` gained a leading underscore; multiline ``_seg``
leaked whole lines (runner bleed); merged triage came from per-file
top-truncated lists (wrong global top, suites sum != count); the warm
pool leaked ambient ``GHCRTS`` and accepted non-positive timeouts.
"""
from __future__ import annotations
import importlib.util, json, os, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
def _load(name, alias):
    spec = importlib.util.spec_from_file_location(alias, str(ROOT / "scripts" / (name + ".py")))
    mod = importlib.util.module_from_spec(spec); sys.modules[alias] = mod
    spec.loader.exec_module(mod); return mod
te, tp = _load("testsuite_expected", "w306_te"), _load("testsuite_t_parser", "w306_tp")
tt, ww = _load("pixel_top_cluster_triage", "w306_tt"), _load("testsuite_warm_worker", "w306_ww")
STUB = r'''
import json, os, sys
for line in sys.stdin:
    req = json.loads(line)
    if req.get("op") == "ping":
        print(json.dumps({"ok": True}), flush=True); continue
    if "CRASH" in req.get("argv", []): sys.exit(3)
    out = "cwd=%s ghcrts=%r" % (req.get("cwd"), os.environ.get("GHCRTS"))
    print(json.dumps({"id": req.get("id"), "rc": 0, "stdout": out, "stderr": ""}), flush=True)
'''
class ExpectedRegression(unittest.TestCase):
    def test_malformed_xb_and_gates_fail_closed_unknown(self):
        for bad in ({"id": "th:X", "xb": "13587"}, {"id": "th:X", "xb": {"a": 1}},
                    {"id": "th:X", "xb": ["13587"]}, {"id": "th:X", "g": "expect_broken"}):
            self.assertEqual(te.xpass_tag(bad, "normal"), "unknown", bad)
    def test_reason_after_colon_space_has_no_leading_underscore(self):
        self.assertEqual(te.normalize_raw_status("FAIL: pre cmd failed"), "FAIL:PRE_CMD_FAILED")
        self.assertEqual(te.normalize_raw_status("fail: compile error"), "FAIL:COMPILE_ERROR")
class ExpectedPositiveNegative(unittest.TestCase):
    def test_valid_xb_still_genuine_and_fail_never_pass(self):
        t = {"id": "th:T1", "g": ["expect_broken"], "xb": [13587]}
        self.assertEqual(te.xpass_tag(t, "normal"), "genuine_expect_broken")
        t2 = {"id": "th:T2", "xb": [[1, ["normal"]]]}
        self.assertEqual(te.xpass_tag(t2, "normal"), "genuine_expect_broken")
        self.assertEqual(te.xpass_tag(t2, "optasm"), "stale_req_th")  # th file-scoped funnel
        for raw in ("FAIL", "fail", "FAIL:COMPILE", "unexpected failure"):
            self.assertNotIn(te.normalize_raw_status(raw), ("PASS", "UNEXPECTED_PASS"))
class ParserRegression(unittest.TestCase):
    SRC = ("test('T8', when(windowsonly,\n         extra_files(['y.hs'])), compile, ['T8.hs'])\n"
           "test('T9', [when(c, expect_broken_for(42, ['optasm'])),\n"
           "          extra_files(['z.hs'])], compile, ['T9.hs'])\n"
           "test('T10', [when(c, expect_broken_for(7),\n"
           "          extra_files(['w.hs']))], compile, ['T10.hs'])\n")
    def _recs(self, src):
        return tp.parse_t_source(src, t_relpath="all.T", suite_relpath="s").records
    def test_multiline_opts_src_is_bounded_to_node(self):
        recs = self._recs(self.SRC)
        self.assertEqual(recs[0]["opts_srcs"], ["when(windowsonly, extra_files(['y.hs']))"])
    def test_marker_ways_bounded_to_own_call(self):
        recs = self._recs(self.SRC)
        self.assertEqual(recs[1]["markers"][0]["ways"], ["optasm"])
        self.assertIsNone(recs[2]["markers"][0]["ways"])  # no bleed from next opt
class ParserPositiveNegative(unittest.TestCase):
    def test_extra_files_string_and_list_forms_dynamic_unclaimed(self):
        src = ("test('A', [extra_files('solo.hs')], compile, ['A.hs'])\n"
               "test('B', [extra_files(['a.hs', 'b.hs'])], compile, ['B.hs'])\n"
               "test('C', [extra_files(dynamic)], compile, ['C.hs'])\n")
        recs = tp.parse_t_source(src, t_relpath="all.T", suite_relpath="s").records
        self.assertEqual(recs[0]["exec"]["ef"], ["solo.hs"])
        self.assertEqual(recs[1]["exec"]["ef"], ["a.hs", "b.hs"])
        self.assertEqual(recs[2]["exec"]["ef"], [])
def _junit(path, rows):
    cases = "".join('<testcase name="%s(normal)"><failure type="unexpected failure" '
                    'message="%s">x</failure></testcase>' % r for r in rows)
    Path(path).write_text("<testsuite>%s</testsuite>" % cases)
class TriageRegression(unittest.TestCase):
    def test_merged_top_before_truncation_suites_sum_to_count(self):
        with tempfile.TemporaryDirectory() as d:
            d = Path(d)
            (d / "cat.json").write_text(json.dumps({"tests": [
                {"id": "s:A1", "n": "A1", "s": "s"}, {"id": "s:A2", "n": "A2", "s": "s"},
                {"id": "s:B1", "n": "B1", "s": "s"}, {"id": "s:B2", "n": "B2", "s": "s"}]}))
            _junit(d / "f1.xml", [("A1", "bad exit code (3)"), ("B1", "foreign operation foo"),
                                  ("B2", "foreign operation foo")])
            _junit(d / "f2.xml", [("A2", "bad exit code (3)"), ("B1", "foreign operation foo")])
            rep = tt.build_report([str(d / "f1.xml"), str(d / "f2.xml")], str(d / "cat.json"), top=1)
            self.assertEqual((rep["clusters"][0]["bucket"], rep["clusters"][0]["count"]),
                             ("exit-code-3", 2))
            full = tt.build_report([str(d / "f1.xml"), str(d / "f2.xml")], str(d / "cat.json"), top=20)
            for c in full["clusters"]:
                self.assertEqual(sum(c["suites"].values()), c["count"], c)
    def test_malformed_xml_fails_closed(self):
        with tempfile.TemporaryDirectory() as d:
            p = Path(d) / "bad.xml"; p.write_text("<testsuite><testcase>")
            with self.assertRaises(tt.TriageError): tt.parse_junit(str(p))
class WarmRegression(unittest.TestCase):
    def _pool(self, tmp):
        stub = Path(tmp) / "stub.py"; stub.write_text(STUB)
        return ww.WarmCompilerPool(worker_argv=[sys.executable, str(stub)])
    def test_ghcrts_scrubbed_and_cwd_is_per_request(self):
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.dict(os.environ, {"GHCRTS": "-N2"}):
                pool = self._pool(tmp)
                try:
                    rc, out, _ = pool.compile(["A.hs"], tmp, 5000)
                    rc2, out2, _ = pool.compile(["B.hs"], "/tmp", 5000)
                finally: pool.close()
            self.assertEqual((rc, rc2), (0, 0))
            self.assertIn("ghcrts=None", out)
            self.assertIn("cwd=" + tmp, out); self.assertIn("cwd=/tmp", out2)
            self.assertEqual(pool.spawn_count, 1)
    def test_nonpositive_timeout_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            pool = self._pool(tmp)
            try:
                with self.assertRaises(ValueError): pool.compile(["A.hs"], tmp, 0)
            finally: pool.close()
    def test_crash_does_not_poison_next_request(self):
        with tempfile.TemporaryDirectory() as tmp:
            pool = self._pool(tmp)
            try:
                rc, _, _ = pool.compile(["CRASH"], tmp, 5000)
                rc2, _, _ = pool.compile(["A.hs"], tmp, 5000)
            finally: pool.close()
            self.assertIsNone(rc); self.assertEqual(rc2, 0)
if __name__ == "__main__":
    unittest.main()
