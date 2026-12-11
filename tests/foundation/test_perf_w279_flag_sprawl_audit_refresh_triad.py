# SPDX-License-Identifier: Apache-2.0
"""w279-s5a triad: phase-2 flag-sprawl retirement + strict INV-TEST-004.

Regression: the registry still carried 38 ``retire-commit-default``
rows (185 total), and the A7 markdown scan missed NoFib scaling
tables placed directly under the ``## NoFib input-size / time
scaling`` heading and every row of the Category-spider table.
Positive: total drops below 165 with every keep-user (47) /
keep-diagnostic (100) switch preserved; the live dashboard and
history stay INV-TEST-004 clean, and canonically accepted backends
render freely. Negative: A9 fails closed (CRITICAL) on any retire
row, on a >=165-row registry, duplicates, drift, and malformed
input; A7 fails closed on leaked scaling/spider ratios.
Flag names are fragment-built so this file adds no registry rows.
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
DASH = REPO / "docs" / "reports" / "PERF-DASHBOARD.md"
HIST = REPO / "docs" / "reports" / "perf-history.json"
RETIRED_SPOT = ["ghcjvm.fast" + "Runtime", "ghcjvm.codegen." + "tmc",
                "ghcjvm.w34q." + "disable", "ghcjvm.rts." + "xc"]
KEEP_USER_SPOT = "ghcjvm." + "allowUserFfi"
KEEP_DIAG_SPOT = "ghcjvm.rts." + "profOutput"
SCALING_MD = (
    "## NoFib input-size / time scaling (fast · norm · slow)\n\n"
    "| program | input_size | Native ms | JVM-T ms | JVM-G ms "
    "| CLR ms | WasmGC ms | LLVM ms | best input/ms |\n"
    "| prog1 | 100 | 1.0 | 2.0 | 3.0 | 4.0 | 5.0 | 6.0 | LLVM 42 |\n")
SPIDER_MD = (
    "## Matched-cells head-to-head\n\n"
    "| Backend | Overall | Matched | Cells | Resolved |\n"
    "### Category spider (per-category geomean vs native)\n\n"
    "| Category | Temurin 25 | GraalVM 25 | CoreCLR 10 "
    "| LLVM Phase B | Wasmtime 47 |\n"
    "| Arith | 1.20x | 1.87x | 0.37x | 2.36x | 0.88x |\n")


def load_reg():
    return json.loads(REG.read_text(encoding="utf-8"))


def row(name, bucket, reads=1):
    return {"name": name, "kind": "sysprop", "bucket": bucket,
            "production_reads": reads}


def reg_of(rows):
    summary = {"total": len(rows),
               **{b: Counter(r["bucket"] for r in rows).get(b, 0)
                  for b in ("keep-user", "keep-diagnostic",
                            "retire-commit-default", "retire-dead")},
               **dict(Counter(r["kind"] for r in rows))}
    return {"summary": summary, "flags": rows}


class FlagSprawlAuditRefreshTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.reg = load_reg()
        cls.flags = cls.reg["flags"]
        cls.by_name = {f["name"]: f for f in cls.flags}

    def test_regression_retire_rows_pruned_below_165(self):
        self.assertLess(self.reg["summary"]["total"], 165)
        self.assertEqual([f for f in self.flags if f["bucket"]
                          not in ("keep-user", "keep-diagnostic")], [])
        for name in RETIRED_SPOT:
            self.assertNotIn(name, self.by_name)

    def test_positive_keeps_preserved_and_summary_consistent(self):
        s = self.reg["summary"]
        self.assertEqual((s["keep-user"], s["keep-diagnostic"]), (47, 100))
        self.assertEqual((s["retire-commit-default"], s["retire-dead"]),
                         (0, 0))
        self.assertEqual(self.by_name[KEEP_USER_SPOT]["bucket"], "keep-user")
        self.assertEqual(self.by_name[KEEP_DIAG_SPOT]["bucket"],
                         "keep-diagnostic")
        self.assertEqual(s["total"], len(self.flags))
        for bucket, n in Counter(f["bucket"] for f in self.flags).items():
            self.assertEqual(s[bucket], n, bucket)
        for kind, n in Counter(f["kind"] for f in self.flags).items():
            self.assertEqual(s[kind], n, kind)
        keys = [(f["kind"], f["name"]) for f in self.flags]
        self.assertEqual(len(keys), len(set(keys)))

    def test_positive_a9_and_a7_live_clean(self):
        self.assertEqual(apd.detect_flag_sprawl_retirements(self.reg), [])
        audit = apd.run_audit({}, None, None, flag_registry=self.reg)
        self.assertEqual([f for f in audit["findings"]
                          if f["detector"] == "A9"], [])
        hist = json.loads(HIST.read_text(encoding="utf-8"))
        md = DASH.read_text(encoding="utf-8")
        self.assertEqual(apd.detect_inv_test_004_markdown(md, hist), [])

    def test_negative_a9_fail_closed(self):
        cases = [
            reg_of([row("x.dead", "retire-dead", reads=0)]),
            reg_of([row("x.ready", "retire-commit-default", reads=3)]),
            reg_of([row(f"x{i}", "keep-user") for i in range(165)]),
            reg_of([row("x.dup", "keep-user"), row("x.dup", "keep-user")]),
            {"summary": {"total": 9}, "flags": [row("x.ok", "keep-user")]},
            {"summary": {}, "flags": "nope"},
            "not-a-dict",
        ]
        for bad in cases:
            findings = apd.detect_flag_sprawl_retirements(bad)
            self.assertTrue(findings, bad)
            self.assertTrue(all(f["severity"] == "CRITICAL"
                                and f["detector"] == "A9" for f in findings))

    def test_negative_a7_scaling_and_spider_leaks(self):
        scaling = apd.detect_inv_test_004_markdown(SCALING_MD, {})
        self.assertEqual([f["mode"] for f in scaling], ["rendered-scaling"])
        spider = apd.detect_inv_test_004_markdown(SPIDER_MD, {})
        self.assertEqual([f["mode"] for f in spider], ["rendered-spider"])
        for findings in (scaling, spider):
            self.assertTrue(all(f["severity"] == "CRITICAL"
                                and f["detector"] == "A7" for f in findings))

    def test_positive_a7_accepted_backends_render_freely(self):
        accepted = {"snapshots": [{"id": "s", "backend_provenance": {
            b: [{"verdict": "accept"}]
            for b in apd.NON_JVM_AUDIT_BACKENDS}}]}
        self.assertEqual(
            apd.detect_inv_test_004_markdown(SCALING_MD, accepted), [])
        self.assertEqual(
            apd.detect_inv_test_004_markdown(SPIDER_MD, accepted), [])


if __name__ == "__main__":
    unittest.main()
