# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: upstream ``req_th`` -> ``have_th`` gate separation (w255-06).

Regression: per ``w254-04``, all 455 temurin-jar ``UNEXPECTED_PASS``
(365 ``th/``, 19 ``annotations/``, 27 ``should_fail``) occur because
upstream ``testlib.py`` ties ``req_th`` to ``have_interp``, whereas
GHC-JVM runs PureTH (``have_th=True``, ``have_interp=False``). The old
gate forces ``expect='fail'`` on every ``req_th`` test while PureTH
genuinely passes them, so the lane verdict is ``XPASS`` instead of
``PASS``. The upstream patch
(``patches/ghc-9.14/0001-...-have_th-distinct-from-have_interp.patch``)
generalizes the ``js_arch()`` carve-out into ``config.have_th``; the new
gate runs ``req_th`` tests on the PureTH lane while ``req_interp``
(genuinely interpreter-only tests) keeps the exact historical behavior.

Positive (+): with ``have_th=None`` the new gate is line-for-line
equivalent to the old gate on every legacy configuration; explicit
``have_th=True``/``False`` overrides in both directions (including the
JS lane); the ``ghc_dynamic()`` way omit is preserved; the impact
report moves exactly the ``req_th``-gated subset (451/455) while the 4
directly ``req_interp``-gated cells stay put.

Negative (-): non-bool gate inputs fail closed; unknown gates fail
closed; a moved test whose raw outcome is a failure refuses promotion
(a raw failure can never become PASS/XPASS); verdict spellings are
outputs, never re-ingested inputs; every moved test keeps its old
disposition so no expectation is erased (INV-TEST-001/003).
"""

from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
HELPER = REPO / "scripts" / "testsuite_th_gate.py"
PATCH = (
    REPO
    / "patches"
    / "ghc-9.14"
    / "0001-testsuite-req_th-use_have_th-distinct-from-have_interp.patch"
)


def _load_helper():
    spec = importlib.util.spec_from_file_location("testsuite_th_gate", HELPER)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


gate = _load_helper()
GateRefused = gate.GateRefused

# The PureTH lane: TH without GHCi.
PURETH = {"have_th": True, "have_interp": False, "is_js_arch": False}


def _synthetic_455() -> list:
    # Shape of the pinned 455 (w254-04): 451 effective-``req_th`` cells
    # that genuinely pass under PureTH, plus 4 directly
    # ``req_interp``-gated cells that stay expected-failures.
    cases = [
        {"id": "th:t%03d" % i, "gates": ["req_th"], "raw": "pass"}
        for i in range(365)
    ]
    cases += [
        {"id": "annotations:a%02d" % i, "gates": ["req_th"], "raw": "pass"}
        for i in range(19)
    ]
    cases += [
        {"id": "should_fail:s%02d" % i, "gates": ["req_th"], "raw": "pass"}
        for i in range(67 - 27, 67)
    ]
    # 365 + 19 + 27 = 411 file/inline ``req_th`` cells; the remaining 40
    # effective-``req_th`` cells come from file-scoped ``setTestOpts``.
    cases += [
        {"id": "th/filescoped:%02d" % i, "gates": ["req_th"], "raw": "pass"}
        for i in range(40)
    ]
    cases += [
        {"id": "interp-only:g%02d" % i, "gates": ["req_interp"], "raw": "fail"}
        for i in range(4)
    ]
    return cases


class RegressionGateSeparation(unittest.TestCase):
    def test_old_gate_forces_expect_fail_on_pureth_lane(self):
        disp = gate.legacy_req_th_disposition(
            have_interp=False, is_js_arch=False
        )
        self.assertTrue(
            disp["expect_fail"],
            "old req_th funnels into req_interp: have_interp=False "
            "forces expect='fail' (the 455 XPASS mechanism)",
        )

    def test_old_gate_yields_xpass_when_pureth_passes(self):
        self.assertEqual(
            gate.classify_verdict(True, "pass"),
            "XPASS",
            "expect_fail + genuine pass is exactly the pinned XPASS verdict",
        )

    def test_new_gate_runs_pureth_lane_as_pass(self):
        disp = gate.req_th_disposition(**PURETH)
        self.assertFalse(disp["expect_fail"])
        self.assertEqual(gate.classify_verdict(disp["expect_fail"], "pass"), "PASS")

    def test_interp_only_tests_keep_expect_fail(self):
        disp = gate.req_interp_disposition(have_interp=False)
        self.assertTrue(disp["expect_fail"])
        self.assertEqual(gate.classify_verdict(disp["expect_fail"], "fail"), "XFAIL")
        self.assertEqual(gate.classify_verdict(disp["expect_fail"], "pass"), "XPASS")

    def test_patch_separates_gates(self):
        text = PATCH.read_text(encoding="utf-8")
        self.assertIn("def have_th() -> bool:", text)
        self.assertIn("self.have_th = None # type: Optional[bool]", text)
        self.assertIn("return config.have_interp or js_arch()", text)
        self.assertIn("+    if have_th():", text)
        self.assertIn("+        opts.expect = 'fail'", text)
        # JS early-return preserved verbatim (run, no way omit).
        self.assertIn("+            return normal;", text)
        # The ghc_dynamic() way omit survives unchanged.
        self.assertIn(
            "    if ghc_dynamic():\n"
            "         return _omit_ways(name, opts, ['profasm', 'profthreaded'])",
            text,
        )

    def test_patch_leaves_req_interp_definition_untouched(self):
        removed_calls = [
            line
            for line in PATCH.read_text(encoding="utf-8").splitlines()
            if line.startswith("-") and "req_interp(" in line
        ]
        added_calls = [
            line
            for line in PATCH.read_text(encoding="utf-8").splitlines()
            if line.startswith("+") and "req_interp(" in line
        ]
        self.assertEqual(
            removed_calls,
            ["-    req_interp(name, opts);"],
            "the only req_interp call removed is the req_th funnel",
        )
        self.assertEqual(
            added_calls, [], "no new req_interp call may be introduced"
        )
        def_lines = [
            line
            for line in PATCH.read_text(encoding="utf-8").splitlines()
            if "def req_interp" in line
        ]
        self.assertEqual(def_lines, [], "req_interp itself is never redefined")

    def test_patch_hunk_counts_match_bodies(self):
        import re

        lines = PATCH.read_text(encoding="utf-8").split("\n")
        # Drop the split artifact of the trailing newline, which is not a
        # hunk line. Truly empty lines *inside* a hunk stay: they are
        # blank context lines.
        if lines and lines[-1] == "":
            lines = lines[:-1]
        for n, line in enumerate(lines):
            match = re.match(r"@@ -(\d+),(\d+) \+(\d+),(\d+) @@", line)
            if not match:
                continue
            _o_start, o_cnt, _n_start, n_cnt = map(int, match.groups())
            body = []
            for following in lines[n + 1 :]:
                if following == "" or following[:1] in (" ", "-", "+"):
                    body.append(following)
                    continue
                break
            old = sum(1 for b in body if b == "" or b.startswith((" ", "-")))
            new = sum(1 for b in body if b == "" or b.startswith((" ", "+")))
            self.assertEqual(
                (old, new),
                (o_cnt, n_cnt),
                "hunk %s body does not match its header" % line,
            )


class PositiveGateBehavior(unittest.TestCase):
    def test_legacy_equivalence_on_every_configuration(self):
        for have_interp in (False, True):
            for is_js in (False, True):
                for dynamic in (False, True):
                    with self.subTest(
                        have_interp=have_interp, is_js=is_js, dynamic=dynamic
                    ):
                        self.assertEqual(
                            gate.req_th_disposition(
                                None, have_interp, is_js, dynamic
                            ),
                            gate.legacy_req_th_disposition(
                                have_interp, is_js, dynamic
                            ),
                            "have_th=None must preserve history exactly",
                        )

    def test_explicit_override_both_directions(self):
        # Opt in without an interpreter (the PureTH lane).
        self.assertFalse(
            gate.req_th_disposition(True, False, False)["expect_fail"]
        )
        # Explicit opt-out wins even where the interpreter exists.
        self.assertTrue(
            gate.req_th_disposition(False, True, False)["expect_fail"]
        )
        # Historical JS behavior preserved under auto ...
        self.assertFalse(
            gate.req_th_disposition(None, False, True)["expect_fail"]
        )
        # ... while an explicit opt-out is honored there too.
        self.assertTrue(
            gate.req_th_disposition(False, False, True)["expect_fail"]
        )

    def test_dynamic_way_omit_preserved(self):
        for have_th in (None, True, False):
            with self.subTest(have_th=have_th):
                self.assertEqual(
                    gate.req_th_disposition(have_th, False, False, True)["omit"],
                    ["profasm", "profthreaded"],
                )
                self.assertEqual(
                    gate.req_th_disposition(have_th, False, False, False)["omit"],
                    [],
                )
        # JS early-return never omits, under either gate.
        self.assertEqual(
            gate.req_th_disposition(None, False, True, True)["omit"], []
        )
        self.assertEqual(
            gate.legacy_req_th_disposition(False, True, True)["omit"], []
        )

    def test_impact_report_moves_exactly_req_th_subset(self):
        report = gate.report_gate_impact(_synthetic_455(), **PURETH)
        self.assertEqual(report["total"], 455)
        self.assertEqual(report["moved_count"], 451)
        for entry in report["moved"]:
            self.assertEqual(entry["gates"], ["req_th"])
            self.assertEqual(
                (entry["old_expect_fail"], entry["new_expect_fail"]),
                (True, False),
            )
        self.assertEqual(len(report["unmoved_expect_fail"]), 4)
        self.assertEqual(report["unmoved_run"], [])

    def test_helper_cli_reports_demo_corpus(self):
        proc = subprocess.run(
            [sys.executable, str(HELPER), "--have-th", "true"],
            capture_output=True,
            text=True,
            check=False,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        report = json.loads(proc.stdout)
        self.assertEqual(report["moved_count"], 1)
        self.assertEqual(report["moved"][0]["id"], "th:TH_mkName")
        self.assertEqual(report["unmoved_expect_fail"], ["ghci:ghci001"])


class NegativeGateRefusal(unittest.TestCase):
    def test_non_bool_gate_inputs_fail_closed(self):
        for bad in ("true", "yes", 1, 0, 1.0, [], {}):
            with self.subTest(bad=bad):
                with self.assertRaises(GateRefused):
                    gate.resolve_have_th(bad, False, False)
                with self.assertRaises(GateRefused):
                    gate.resolve_have_th(None, bad, False)
                with self.assertRaises(GateRefused):
                    gate.resolve_have_th(None, False, bad)

    def test_unknown_and_malformed_gates_fail_closed(self):
        with self.assertRaises(GateRefused):
            gate.report_gate_impact(
                [{"id": "x", "gates": ["req_plugins"], "raw": "pass"}], **PURETH
            )
        with self.assertRaises(GateRefused):
            gate.report_gate_impact(
                [{"id": "x", "gates": "req_th", "raw": "pass"}], **PURETH
            )
        with self.assertRaises(GateRefused):
            gate.report_gate_impact(
                [{"id": "", "gates": ["req_th"], "raw": "pass"}], **PURETH
            )
        with self.assertRaises(GateRefused):
            gate.report_gate_impact(
                [{"id": "x", "gates": ["req_th"], "raw": "UNEXPECTED_PASS"}],
                **PURETH,
            )

    def test_raw_failure_never_promotes(self):
        # A moved test that raw-fails must refuse, not become PASS.
        with self.assertRaises(GateRefused):
            gate.report_gate_impact(
                [{"id": "th:broken", "gates": ["req_th"], "raw": "fail"}],
                **PURETH,
            )
        for expect in (False, True):
            self.assertNotIn(
                gate.classify_verdict(expect, "fail"), ("PASS", "XPASS")
            )

    def test_verdict_spellings_are_outputs_not_inputs(self):
        for spelling in ("PASS", "FAIL", "XPASS", "XFAIL", "EXPECTED_BROKEN", ""):
            with self.subTest(spelling=spelling):
                with self.assertRaises(GateRefused):
                    gate.classify_verdict(False, spelling)

    def test_moved_entries_keep_old_disposition(self):
        report = gate.report_gate_impact(
            [{"id": "th:t", "gates": ["req_th"], "raw": "pass"}], **PURETH
        )
        (entry,) = report["moved"]
        self.assertEqual(
            (entry["old_expect_fail"], entry["new_expect_fail"], entry["raw"]),
            (True, False, "pass"),
        )


if __name__ == "__main__":
    unittest.main()
