# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: temurin-jar 455 UNEXPECTED_PASS triage (w254-04).

Regression: the 455 ``UNEXPECTED_PASS`` cells on
``runtests:temurin-jar:normal:0bb194330`` (365 ``th/``, 19
``annotations/``, 27 ``should_fail``) looked inexplicable from repo
data alone -- the catalog records no ``req_th``/``expect_broken`` gate
for 364 of the 365 ``th`` cells, and no repo overlay maps
``gated_goal_0014_th_ghci`` eligibility to an expectation. The true
model is upstream's file-scoped ``setTestOpts(req_th)``
(``testsuite/tests/th/all.T`` lines 7-10,
``testsuite/tests/th/overloaded/all.T`` lines 9-10), which the lane
enforces as ``req_th`` -> ``req_interp`` -> ``expect='fail'`` while it
honestly reports ``config.have_interp=False``. PureTH now genuinely
passes these cells, so the stale interp expectation surfaces them as
unexpected passes while stock (``have_interp=True``) reports plain
PASS. ``scripts/run_pureth_burndown.py`` models this via
``has_effective_req_th_gate`` / ``FILE_SCOPED_REQ_TH_SUITES``.

Positive (+): the pinned run decomposes exactly to 365/19/27; every
``should_fail`` XPASS cell runs a ``compile_fail``-family runner
(XPASS there means testlib saw the required compile rejection, i.e.
no exit-0 masking); every executed ``th`` cell passed (zero FAIL);
451/455 cells are effective-``req_th`` and the remaining 4 are
directly ``req_interp``-gated, so the stale-expectation chain explains
100% with no overlay.

Negative (-): eligibility tags never feed expectations (a
``gated_goal_0014_th_ghci`` test with a raw PASS stays PASS and a raw
FAIL stays FAIL under gate application); a gateless PASS is never
promoted to XPASS by gates; no raw failure spelling can classify as
XPASS/PASS under either gate mode (exit-0 on a compile-fail check
fails closed to FAIL/EXPECTED_BROKEN); the pinned run's 121
should_fail FAILs prove that alarm path fires live; every XPASS id
resolves in the catalog (the run carries zero unmatched ids).
"""

from __future__ import annotations

import importlib.util
import json
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
STORE = REPO / "docs/reports/testsuite-pixel-normal.json"
CATALOG = REPO / "docs/testing/testsuite-catalog.json"

PINNED_RUN = "runtests:temurin-jar:normal:0bb194330"
STOCK_RUN = "runtests:stock:normal:64daecef3"

# (suite prefix, name) probes from the pivot work order.
PROBES = [
    "th:TH_mkName",
    "annotations/should_compile:ann01",
    "annotations/should_fail:annfail01",
    "annotations/should_compile:T14129",
    "annotations/should_compile:T19374a",
]

COMPILE_FAIL_RUNNERS = frozenset(
    {
        "compile_fail",
        "multimod_compile_fail",
        "multi_compile_fail",
        "typecheck_fail",
        "backpack_compile_fail",
    }
)


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


burndown = _load("run_pureth_burndown")
tpm = _load("testsuite_pixel_matrix")


def _store_runs():
    return {r["run_id"]: r for r in json.loads(STORE.read_text(encoding="utf-8"))["runs"]}


def _catalog_by_id():
    return {t["id"]: t for t in json.loads(CATALOG.read_text(encoding="utf-8"))["tests"]}


def _xpass(run):
    return sorted(k for k, v in run["outcomes"].items() if v == "UNEXPECTED_PASS")


class XpassTriageRegressionTest(unittest.TestCase):
    """The confusion this slice removes, pinned against recorded evidence."""

    def test_probes_xpass_on_lane_but_pass_on_stock(self):
        runs = _store_runs()
        lane = runs[PINNED_RUN]["outcomes"]
        stock = runs[STOCK_RUN]["outcomes"]
        for tid in PROBES:
            self.assertEqual(lane.get(tid), "UNEXPECTED_PASS", tid + " must XPASS on the lane")
            self.assertEqual(stock.get(tid), "PASS", tid + " must PASS on stock")

    def test_gateless_th_probe_has_effective_req_th_gate(self):
        by_id = _catalog_by_id()
        test = by_id["th:TH_mkName"]
        self.assertNotIn("req_th", test.get("g") or [], "catalog records no inline gate")
        self.assertTrue(
            burndown.has_effective_req_th_gate(test),
            "file-scoped setTestOpts(req_th) must cover th:TH_mkName",
        )
        self.assertIn("th", burndown.FILE_SCOPED_REQ_TH_SUITES)

    def test_effective_gate_model_covers_xpass(self):
        runs = _store_runs()
        by_id = _catalog_by_id()
        ups = _xpass(runs[PINNED_RUN])
        self.assertEqual(len(ups), 455)
        unexplained = [
            tid
            for tid in ups
            if not burndown.has_effective_req_th_gate(by_id[tid])
            and "req_interp" not in (by_id[tid].get("g") or [])
        ]
        self.assertEqual(unexplained, [], "every XPASS cell must sit under the stale expectation")


class XpassTriagePositiveTest(unittest.TestCase):
    """The XPASS set is exactly the claimed decomposition of genuine passes."""

    def test_pinned_run_decomposes_365_19_27(self):
        runs = _store_runs()
        ups = _xpass(runs[PINNED_RUN])
        th = [t for t in ups if t.startswith("th")]
        ann = [t for t in ups if t.startswith("annotations")]
        sf = [t for t in ups if "should_fail" in t]
        self.assertEqual((len(ups), len(th), len(ann), len(sf)), (455, 365, 19, 27))

    def test_should_fail_xpass_means_rejected_compile(self):
        runs = _store_runs()
        by_id = _catalog_by_id()
        ups = _xpass(runs[PINNED_RUN])
        sf = [t for t in ups if "should_fail" in t]
        self.assertEqual(len(sf), 27)
        for tid in sf:
            self.assertIn(
                by_id[tid]["r"],
                COMPILE_FAIL_RUNNERS,
                tid + " must run a compile-fail runner (XPASS = correctly rejected)",
            )

    def test_executed_th_cells_all_passed(self):
        runs = _store_runs()
        outcomes = runs[PINNED_RUN]["outcomes"]
        th_statuses = {v for k, v in outcomes.items() if k.startswith("th")}
        self.assertEqual(th_statuses, {"UNEXPECTED_PASS"}, "every executed th cell passed")

    def test_universe_tallies_match_effective_model(self):
        tests = json.loads(CATALOG.read_text(encoding="utf-8"))["tests"]
        universe = burndown.select_universe(tests)
        inline = sum(1 for t in universe if burndown.has_req_th_gate(t))
        effective = sum(1 for t in universe if burndown.has_effective_req_th_gate(t))
        self.assertGreater(inline, 0)
        self.assertGreater(effective, inline, "file scope must add coverage")
        self.assertEqual(
            effective - inline,
            sum(
                1
                for t in universe
                if burndown.has_effective_req_th_gate(t) and not burndown.has_req_th_gate(t)
            ),
        )


class XpassTriageNegativeTest(unittest.TestCase):
    """Fail-closed boundaries: no faked PASS, no softened FAIL, no leakage."""

    def test_eligibility_never_feeds_expectations(self):
        gated = {
            "id": "th:TH_mkName",
            "s": "th",
            "n": "TH_mkName",
            "r": "compile",
            "e": "gated_goal_0014_th_ghci",
        }
        self.assertEqual(
            tpm.classify_ingested("PASS", gated, "normal", apply_gates=True), "PASS"
        )
        self.assertEqual(
            tpm.classify_ingested("FAIL", gated, "normal", apply_gates=True), "FAIL"
        )

    def test_gateless_pass_never_promoted_by_gates(self):
        probe = {"id": "codeGen/should_run:PopCnt", "s": "codeGen/should_run", "r": "compile"}
        self.assertEqual(
            tpm.classify_ingested("PASS", probe, "normal", apply_gates=True), "PASS"
        )

    def test_no_raw_failure_classifies_as_xpass(self):
        gated = {
            "id": "th:TH_mkName",
            "s": "th",
            "n": "TH_mkName",
            "r": "compile",
            "g": ["req_th"],
            "e": "gated_goal_0014_th_ghci",
        }
        ungated = {"id": "codeGen/should_run:PopCnt", "s": "codeGen/should_run", "r": "compile"}
        raws = [
            "FAIL",
            "fail",
            "unexpected_failure",
            "FAIL:COMPILE",
            "FAIL:TIMEOUT",
            "FAIL:UNEXPECTED_COMPILE_SUCCESS",
        ]
        for raw in raws:
            for test in (gated, ungated):
                for gates in (True, False):
                    status = tpm.classify_ingested(raw, test, "normal", apply_gates=gates)
                    self.assertIn(
                        status,
                        ("FAIL", "EXPECTED_BROKEN"),
                        "%r on %s (gates=%s) must stay failed, got %s"
                        % (raw, test["id"], gates, status),
                    )

    def test_should_fail_fail_alarm_is_live(self):
        runs = _store_runs()
        outcomes = runs[PINNED_RUN]["outcomes"]
        sf = {k: v for k, v in outcomes.items() if "should_fail" in k}
        tally: dict[str, int] = {}
        for v in sf.values():
            tally[v] = tally.get(v, 0) + 1
        self.assertEqual(
            tally,
            {"PASS": 1792, "FAIL": 121, "UNEXPECTED_PASS": 27, "EXPECTED_BROKEN": 1},
            "the fail-closed alarm path must fire (FAIL), not silence, "
            "wrongly-accepted compile-fail checks",
        )

    def test_all_xpass_ids_resolve_without_leakage(self):
        runs = _store_runs()
        by_id = _catalog_by_id()
        run = runs[PINNED_RUN]
        ups = _xpass(run)
        missing = [t for t in ups if t not in by_id]
        self.assertEqual(missing, [])
        self.assertEqual(run.get("unmatched", []), [])


if __name__ == "__main__":
    unittest.main()
