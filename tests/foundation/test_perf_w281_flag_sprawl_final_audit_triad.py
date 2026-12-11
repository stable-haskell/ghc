#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w281-s5a triad: phase-2 flag-sprawl final cleanup stays exact.

Regression: at w281 entry the registry held zero retire rows, but
A9 still passed float summary counts (``47.0 == 47``), padded flag
names, corrupt optional numeric fields, or empty ``default`` /
non-list ``defining`` when present. Positive: live registry exact
(147 = 47 + 100, zero retire rows), its ``phase2_final_cleanup``
doc records retired toggles and retained override-only keeps with
reasons, A9 clean on live/valid synthetics, and the auditor CLI
``--check --fail-on-critical`` exits 0. Negative: every gap above,
any retire row, and any resurrected toggle is CRITICAL.
Flag names are fragment-built / from the auditor pin (no new rows).
"""
import json
import subprocess
import sys
import unittest
from collections import Counter
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import audit_perf_dashboard as apd  # noqa: E402

REG = REPO / "docs" / "reports" / "flag-sprawl-registry.json"
BUCKETS = ("keep-user", "keep-diagnostic",
           "retire-commit-default", "retire-dead")
KINDS = ("sysprop", "env", "compiler-flag")
OPTIONAL_NUM = ("production_mentions", "test_refs", "override_refs", "hot_reads")
OVERRIDE_ONLY = ("ghcjvm.bench." + "metrics", "ghcjvm." + "profile",
                 "ghcjvm." + "tracejit")


def row(name, bucket, kind="sysprop", reads=1, **extra):
    base = {"name": name, "kind": kind, "bucket": bucket,
            "rationale": "fixture", "production_reads": reads}
    base.update(extra)
    return base


def valid_rows():
    rows = [row(f"x.u{i}", "keep-user") for i in range(47)]
    return rows + [row(f"x.d{i}", "keep-diagnostic") for i in range(100)]


def reg_of(rows, summary_mut=None):
    summary = {"total": len(rows),
               **{b: Counter(r["bucket"] for r in rows).get(b, 0)
                  for b in BUCKETS},
               **{k: Counter(r["kind"] for r in rows).get(k, 0)
                  for k in KINDS}}
    if summary_mut:
        summary_mut(summary)
    return {"summary": summary, "flags": rows}


def crits(reg):
    findings = apd.detect_flag_sprawl_retirements(reg)
    assert findings and all(f["detector"] == "A9"
                            and f["severity"] == "CRITICAL"
                            for f in findings), findings
    return findings


class FlagSprawlFinalAuditTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.reg = json.loads(REG.read_text(encoding="utf-8"))
        cls.flags = cls.reg["flags"]

    def test_regression_live_registry_exact_zero_retire(self):
        s = self.reg["summary"]
        self.assertEqual((s["total"], len(self.flags)), (147, 147))
        self.assertEqual((s["keep-user"], s["keep-diagnostic"]), (47, 100))
        self.assertEqual((s["retire-commit-default"], s["retire-dead"]), (0, 0))
        self.assertEqual({f["bucket"] for f in self.flags},
                         {"keep-user", "keep-diagnostic"})
        doc = self.reg["phase2_final_cleanup"]
        self.assertEqual({t["name"] for t in doc["retired_toggles"]},
                         set(apd.RETIRED_FLAG_NAMES))
        self.assertTrue(all(t["reason"].strip() for t in doc["retired_toggles"]))
        self.assertTrue({f["name"] for f in self.flags}
                        .isdisjoint(apd.RETIRED_FLAG_NAMES))
        self.assertEqual({o["name"] for o in doc["override_only_keeps"]},
                         set(OVERRIDE_ONLY))
        for name in OVERRIDE_ONLY:
            entry = next(f for f in self.flags if f["name"] == name)
            self.assertEqual((entry["production_reads"],
                              entry["production_mentions"]), (0, 0))
            self.assertGreater(entry["override_refs"], 0, name)

    def test_positive_a9_clean_live_synthetic_and_cli(self):
        self.assertEqual(apd.detect_flag_sprawl_retirements(self.reg), [])
        audit = apd.run_audit({}, None, None, flag_registry=self.reg)
        self.assertEqual([f for f in audit["findings"]
                          if f["detector"] == "A9"], [])
        rows = valid_rows()
        rows[0].update({k: 2 for k in OPTIONAL_NUM},
                       default="unset", defining=[])
        self.assertEqual(apd.detect_flag_sprawl_retirements(
            reg_of(rows)), [])
        script = REPO / "scripts" / "audit_perf_dashboard.py"
        proc = subprocess.run([sys.executable, str(script), "--check",
                               "--fail-on-critical"],
                              capture_output=True, text=True, timeout=180)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("critical=0", proc.stdout)

    def test_negative_retire_and_resurrected_rows(self):
        for bucket in ("retire-dead", "retire-commit-default"):
            self.assertTrue(crits(reg_of(
                valid_rows() + [row("x.dead", bucket)])))
        rows = valid_rows()
        rows[0] = row(apd.RETIRED_FLAG_NAMES[0], "keep-user")
        findings = crits(reg_of(rows))
        self.assertTrue(any(apd.RETIRED_FLAG_NAMES[0] in f["message"]
                            for f in findings))
        self.assertTrue(crits(reg_of(valid_rows()[:2])))

    def test_negative_numeric_and_shape_gaps(self):
        cases = [reg_of(valid_rows(),
                        lambda s: s.update({"keep-user": 47.0})),
                 reg_of(valid_rows(),
                        lambda s: s.update({"total": True}))]
        for field, bad in (("production_mentions", True),
                           ("test_refs", -1), ("override_refs", "3"),
                           ("hot_reads", 1.5)):
            rows = valid_rows()
            rows[0] = row("x.u0", "keep-user", **{field: bad})
            cases.append(reg_of(rows))
        rows = valid_rows()
        rows[0] = row(" x.u0 ", "keep-user")
        cases.append(reg_of(rows))
        rows = valid_rows()
        rows[0] = row("x.u0", "keep-user", default="  ", defining="x")
        cases.append(reg_of(rows))
        for bad in cases:
            self.assertTrue(crits(bad), bad)


if __name__ == "__main__":
    unittest.main()
