#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""W307 triad: fail-closed audits of the testsuite runner scripts.

Regression: boot_archive_stamp let a fresh last duplicate stamp line
hide a stale first one and reported fresh when an explicitly requested
closure dir was missing; testsuite_th_gate crashed (AttributeError,
not GateRefused) on malformed case containers and double-counted
duplicate case ids; pixel-matrix shard merge ranked
BLOCKED:PRE_CMD_FAILED below SKIPPED; ghc_testsuite_run scrubbed only
exact-case PYTHONPATH/PYTHONHOME. Positive (+): identical-duplicate
stamps stay fresh, PASS still outranks blocked, GHCRTS channel kept.
Negative (-): conflicting duplicates unstamped, missing closure stale,
malformed gate input refuses, every PYTHON* variable scrubbed.
"""
import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

def _load(name):
    spec = importlib.util.spec_from_file_location(
        "w307_" + name, ROOT / "scripts" / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules["w307_" + name] = mod
    spec.loader.exec_module(mod)
    return mod


bas = _load("boot_archive_stamp")
gate = _load("testsuite_th_gate")
pm = _load("testsuite_pixel_matrix")
runner = _load("ghc_testsuite_run")


def _w(root, rel, data):
    p = root / rel
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_bytes(data)


class StampDuplicateTriad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.base = Path(tmp.name)
        self.tree = self.base / "tree"
        _w(self.tree, "native-hs/mstg/M.hs", b"module M where\n")
        _w(self.tree, "jvm/rts/src/R.java", b"class R {}\n")
        self.dig = bas.compute_digests(self.tree)

    def _ev(self, text):
        ev = self.base / "ev.txt"
        ev.write_text(text, encoding="utf-8")
        return ev

    def test_regression_conflicting_duplicate_stamp_never_fresh(self):
        text = ("compiler_rts_source_sha256: %s\n" % ("b" * 64)
                + "compiler_rts_source_sha256: %s\n" % self.dig[bas.SOURCE_SHA_KEY]
                + "compiler_rts_bytecode_sha256: %s\n" % self.dig[bas.BYTECODE_SHA_KEY])
        self.assertIsNone(bas.parse_recorded_stamps(text)[bas.SOURCE_SHA_KEY])
        self.assertEqual(bas.check(self._ev(text), self.tree)["status"],
                         bas.STATUS_UNSTAMPED)

    def test_positive_single_and_identical_duplicate_stamps_fresh(self):
        ev = self._ev("producer x\n")
        closure = self.base / "closure"
        closure.mkdir()
        bas.stamp(ev, self.tree, closure)
        self.assertEqual(bas.check(ev, self.tree, closure)["status"], bas.STATUS_FRESH)
        stamped = ev.read_text(encoding="utf-8")
        ev.write_text(stamped + stamped.splitlines()[0] + "\n", encoding="utf-8")
        self.assertEqual(bas.check(ev, self.tree)["status"], bas.STATUS_FRESH)

    def test_negative_missing_closure_dir_is_stale_not_fresh(self):
        ev = self._ev("producer x\n")
        bas.stamp(ev, self.tree)
        result = bas.check(ev, self.tree, self.base / "no-such-closure")
        self.assertEqual(result["status"], bas.STATUS_STALE)


class ThGateMalformedTriad(unittest.TestCase):
    def test_regression_malformed_and_duplicate_cases_refuse(self):
        for bad in ("notalist", {"id": "x"}, 42, None, ["x"], [7], [None]):
            with self.assertRaises(gate.GateRefused, msg=repr(bad)):
                gate.report_gate_impact(bad, True, False, False)
        case = {"id": "th:T1", "gates": ["req_th"], "raw": "pass"}
        with self.assertRaises(gate.GateRefused):
            gate.report_gate_impact([case, dict(case)], True, False, False)

    def test_positive_well_formed_report_unchanged(self):
        report = gate.report_gate_impact(
            [{"id": "th:T1", "gates": ["req_th"], "raw": "pass"},
             {"id": "ghci:G1", "gates": ["req_interp"], "raw": "fail"}],
            True, False, False)
        self.assertEqual(report["moved_count"], 1)
        self.assertEqual(report["unmoved_expect_fail"], ["ghci:G1"])


class PixelMergeBlockedTriad(unittest.TestCase):
    def _doc(self, path, inner):
        path.write_text('<testsuites><testsuite name="s">%s</testsuite></testsuites>'
                        % inner, encoding="utf-8")

    def test_regression_blocked_precmd_beats_skipped_in_merge(self):
        with tempfile.TemporaryDirectory() as td:
            td = Path(td)
            a, b, out = td / "a.xml", td / "b.xml", td / "m.xml"
            self._doc(a, '<testcase name="T1(normal)" classname="normal">'
                         '<failure type="failure" message="pre_cmd failed: x"/>'
                         '</testcase>')
            self._doc(b, '<testcase name="T1(normal)" classname="normal">'
                         '<skipped/></testcase>')
            pm.merge_shard_junits([str(a), str(b)], str(out))
            self.assertEqual(pm.parse_runtests_junit(str(out)),
                             [(None, "T1", "normal", "BLOCKED:PRE_CMD_FAILED")])
            self._doc(b, '<testcase name="T1(normal)" classname="normal"/>')
            pm.merge_shard_junits([str(a), str(b)], str(out))
            self.assertEqual(pm.parse_runtests_junit(str(out)),
                             [(None, "T1", "normal", "PASS")])


class RunnerEnvScrubTriad(unittest.TestCase):
    def test_regression_all_python_startup_vars_scrubbed_any_case(self):
        env = {"PYTHONPATH": "/evil", "pythonpath": "/evil",
               "PYTHONHOME": "/evil", "PYTHONSTARTUP": "/evil.py",
               "PYTHONBREAKPOINT": "evil.break", "PYTHONINSPECT": "1",
               "GHCRTS": "-evil", "BENIGN_KEEP": "kept"}
        self.assertEqual(runner.scrub_python_env(dict(env)),
                         {"GHCRTS": "-evil", "BENIGN_KEEP": "kept"})
        self.assertEqual(env["PYTHONPATH"], "/evil")  # input untouched


if __name__ == "__main__":
    unittest.main()
