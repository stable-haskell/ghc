# SPDX-License-Identifier: Apache-2.0
"""w278-s5a triad: retire ready flag-sprawl rows, keep documented switches.

Regression: the registry held a mention-only phantom ``retire-dead`` row
(no production read, no override: a bare engine literal, not a switch)
and a zero-production-read ``retire-commit-default`` alias row.
Positive: every keep-user (47) / keep-diagnostic (100) switch remains,
and each remaining retire-commit-default row still has a live
production reader, so it is not ready to prune.
Negative: detector A9 in ``scripts/audit_perf_dashboard.py`` fails
closed (CRITICAL, no crash) on retire-dead rows, zero-read
retire-commit-default rows, duplicate rows, summary drift, and
malformed registries.

Flag names are fragment-built so this file adds no live registry rows.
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
PHANTOM = "ghcjvm." + "validator"
DEAD_ALIAS = "ghcjvm.rts." + "fastRuntime"
KEEP_USER_SPOT = "ghcjvm." + "allowUserFfi"
KEEP_DIAG_SPOT = "ghcjvm.rts." + "profOutput"


def load_reg():
    return json.loads(REG.read_text(encoding="utf-8"))


def row(name, bucket, reads=1, kind="sysprop"):
    return {"name": name, "kind": kind, "bucket": bucket,
            "production_reads": reads}


def reg_of(rows):
    counts = Counter(r["bucket"] for r in rows)
    kinds = Counter(r["kind"] for r in rows)
    summary = {"total": len(rows), **dict(counts), **dict(kinds)}
    return {"summary": summary, "flags": rows}


class FlagSprawlCleanupTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.reg = load_reg()
        cls.flags = cls.reg["flags"]
        cls.by_name = {f["name"]: f for f in cls.flags}

    def test_regression_ready_rows_pruned(self):
        self.assertEqual([f for f in self.flags
                          if f["bucket"] == "retire-dead"], [])
        self.assertNotIn(PHANTOM, self.by_name)
        self.assertNotIn(DEAD_ALIAS, self.by_name)
        self.assertEqual(self.reg["summary"]["retire-dead"], 0)

    def test_positive_keep_switches_preserved(self):
        s = self.reg["summary"]
        self.assertEqual(s["keep-user"], 47)
        self.assertEqual(s["keep-diagnostic"], 100)
        self.assertEqual(self.by_name[KEEP_USER_SPOT]["bucket"],
                         "keep-user")
        self.assertEqual(self.by_name[KEEP_DIAG_SPOT]["bucket"],
                         "keep-diagnostic")
        # Not-ready remainder: live production readers only.
        for f in self.flags:
            if f["bucket"] == "retire-commit-default":
                self.assertGreaterEqual(f["production_reads"], 1, f["name"])

    def test_positive_summary_matches_flags(self):
        s = self.reg["summary"]
        self.assertEqual(s["total"], len(self.flags))
        self.assertEqual(s["total"],
                         sum(s[b] for b in ("keep-user", "keep-diagnostic",
                                            "retire-commit-default",
                                            "retire-dead")))
        for bucket, n in Counter(f["bucket"] for f in self.flags).items():
            self.assertEqual(s[bucket], n, bucket)
        for kind, n in Counter(f["kind"] for f in self.flags).items():
            self.assertEqual(s[kind], n, kind)
        keys = [(f["kind"], f["name"]) for f in self.flags]
        self.assertEqual(len(keys), len(set(keys)))

    def test_negative_a9_detector_fail_closed(self):
        cases = [
            reg_of([row("x.dead", "retire-dead", reads=0)]),
            reg_of([row("x.ready", "retire-commit-default", reads=0)]),
            {"summary": {"total": 9}, "flags": [row("x.ok", "keep-user")]},
            {"summary": {}, "flags": "nope"},
            reg_of([row("x.dup", "keep-user"), row("x.dup", "keep-user")]),
            reg_of([{"kind": "sysprop", "bucket": "keep-user"}]),
            "not-a-dict",
        ]
        for bad in cases:
            findings = apd.detect_flag_sprawl_retirements(bad)
            self.assertTrue(findings, bad)
            self.assertTrue(all(f["severity"] == "CRITICAL"
                                and f["detector"] == "A9" for f in findings))

    def test_positive_a9_live_registry_clean(self):
        self.assertEqual(apd.detect_flag_sprawl_retirements(self.reg), [])
        audit = apd.run_audit({}, None, None, flag_registry=self.reg)
        self.assertEqual([f for f in audit["findings"]
                          if f["detector"] == "A9"], [])


if __name__ == "__main__":
    unittest.main()
