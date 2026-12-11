#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w280-s5a triad: phase-2 flag-sprawl governance stays exact.

Regression: A9 passed a registry that silently shrank the
keep-user / keep-diagnostic sets, resurrected a pruned retire
toggle as a keep row, used an unknown kind, duplicated a name
across kinds, dropped the rationale, shipped negative reads, or
grew an extra summary key. Positive: the live registry is exact
(147 = 47 keep-user + 100 keep-diagnostic, zero retire rows, no
obsolete rows) and A9 stays clean on it and on a valid synthetic
registry. Negative: every gap above, plus any retire row, is
CRITICAL (fail closed, no crash).

Retired names are fragment-built so this file adds no live rows.
"""
import json
import sys
import unittest
from collections import Counter
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import audit_perf_dashboard as apd  # noqa: E402

REG = REPO / "docs" / "reports" / "flag-sprawl-registry.json"
RETIRED = "ghcjvm." + "fastRuntime"
BUCKETS = ("keep-user", "keep-diagnostic",
           "retire-commit-default", "retire-dead")
KINDS = ("sysprop", "env", "compiler-flag")


def row(name, bucket, kind="sysprop", reads=1, rationale="fixture"):
    return {"name": name, "kind": kind, "bucket": bucket,
            "rationale": rationale, "production_reads": reads}


def valid_rows():
    rows = [row(f"x.u{i}", "keep-user") for i in range(47)]
    return rows + [row(f"x.d{i}", "keep-diagnostic") for i in range(100)]


def reg_of(rows, extra_summary=None):
    summary = {"total": len(rows),
               **{b: Counter(r["bucket"] for r in rows).get(b, 0)
                  for b in BUCKETS},
               **{k: Counter(r["kind"] for r in rows).get(k, 0)
                  for k in KINDS}}
    summary.update(extra_summary or {})
    return {"summary": summary, "flags": rows}


def crits(reg):
    findings = apd.detect_flag_sprawl_retirements(reg)
    assert findings and all(f["detector"] == "A9"
                            and f["severity"] == "CRITICAL"
                            for f in findings), findings
    return findings


class FlagSprawlSub150TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.reg = json.loads(REG.read_text(encoding="utf-8"))
        cls.flags = cls.reg["flags"]

    def test_regression_live_registry_exact_no_obsolete(self):
        s = self.reg["summary"]
        self.assertEqual((s["total"], len(self.flags)), (147, 147))
        self.assertEqual((s["keep-user"], s["keep-diagnostic"]), (47, 100))
        self.assertEqual((s["retire-commit-default"], s["retire-dead"]),
                         (0, 0))
        self.assertEqual({f["bucket"] for f in self.flags},
                         {"keep-user", "keep-diagnostic"})
        self.assertNotIn(RETIRED, {f["name"] for f in self.flags})
        for f in self.flags:
            self.assertTrue(f["rationale"].strip(), f["name"])
            self.assertGreaterEqual(f["production_reads"], 0, f["name"])

    def test_positive_a9_clean_live_and_valid_synthetic(self):
        self.assertEqual(apd.detect_flag_sprawl_retirements(self.reg), [])
        audit = apd.run_audit({}, None, None, flag_registry=self.reg)
        self.assertEqual([f for f in audit["findings"]
                          if f["detector"] == "A9"], [])
        self.assertEqual(apd.detect_flag_sprawl_retirements(
            reg_of(valid_rows())), [])

    def test_negative_shrunk_keeps_and_resurrected_retire(self):
        shrunk = reg_of(valid_rows()[:2])
        self.assertTrue(crits(shrunk))
        rows = valid_rows()
        rows[0] = row(RETIRED, "keep-user")
        findings = crits(reg_of(rows))
        self.assertTrue(any(RETIRED in f["message"] for f in findings))
        rows = valid_rows() + [row("x.dead", "retire-dead")]
        self.assertTrue(crits(reg_of(rows)))
        rows = valid_rows() + [row("x.ready", "retire-commit-default")]
        self.assertTrue(crits(reg_of(rows)))

    def test_negative_malformed_rows_and_summary(self):
        cases = []
        rows = valid_rows()
        rows[0] = row("x.u0", "keep-user", kind="bogus-kind")
        cases.append(reg_of(rows))
        rows = valid_rows()
        rows[1] = row("x.u0", "keep-user", kind="env")
        cases.append(reg_of(rows))
        rows = valid_rows()
        rows[0] = row("x.u0", "keep-user", rationale="  ")
        cases.append(reg_of(rows))
        rows = valid_rows()
        rows[0] = row("x.u0", "keep-user", reads=-1)
        cases.append(reg_of(rows))
        cases.append(reg_of(valid_rows(), {"bogus-key": 1}))
        cases.append({"summary": {}, "flags": "nope"})
        for bad in cases:
            self.assertTrue(crits(bad), bad)


if __name__ == "__main__":
    unittest.main()
