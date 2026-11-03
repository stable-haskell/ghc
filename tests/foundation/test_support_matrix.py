#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0017 support/known-limit claim matrix: generated reports stay honest.

`scripts/generate_support_matrix.py --write` produces
`docs/reports/support-matrix.json` and `docs/reports/SUPPORT-MATRIX.md`
from live repository data; `--check` refuses anything stale. This suite
pins the load-bearing properties independently:

- ``--check`` succeeds (reports exist and match fresh output byte-for-byte).
- All four classification categories are present and non-empty (20 product
  claims: 11 specified, 2 target-defined, 2 implementation-dependent,
  5 unsupported) plus the separate ``qualification_harnesses`` section
  (INV-TEST-001: harnesses evaluate, never self-certify).
- Every evidence file exists and its recorded SHA-256 matches the tree.
- Every evidence target names a real Makefile target.
- ``makefile_targets()`` never reports the ``CHECKS`` variable assignment
  as a target.
- The upstream, package, and defect summaries match their live sources
  (ledger, status.json, DEFECTS.md) recomputed here, not copied; normal-way
  PASS means *all* latest records pass (MIXED histories never count), every
  row carries a freshness label, and the ledger revision is bound to the
  pinned sources manifest.
- Mutating a hash, dropping a rationale, inventing a target, reopening a
  defect, unpinning a target-defined edge, or mixing source revisions is
  rejected by validation.
"""
from __future__ import annotations

import copy
import hashlib
import json
import re
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import generate_support_matrix as gsm  # noqa: E402
import ghc_testsuite_ledger as ledger  # noqa: E402

SCRIPT = ROOT / "scripts" / "generate_support_matrix.py"
JSON_PATH = ROOT / "docs" / "reports" / "support-matrix.json"

EXPECTED_CLASSIFICATIONS = {
    "specified",
    "target-defined",
    "implementation-dependent",
    "unsupported",
}

EXPECTED_CLAIM_COUNTS = {
    "specified": 11,
    "target-defined": 2,
    "implementation-dependent": 2,
    "unsupported": 5,
}


def _load_matrix() -> dict:
    return json.loads(JSON_PATH.read_text(encoding="utf-8"))


class SupportMatrixCheck(unittest.TestCase):
    def test_check_succeeds(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPT), "--check"],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 0, f"--check failed:\n{proc.stderr}")

    def test_classifications_present_and_nonempty(self) -> None:
        doc = _load_matrix()
        counts = doc["claim_counts_by_classification"]
        self.assertEqual(set(counts), EXPECTED_CLASSIFICATIONS)
        self.assertEqual(counts, EXPECTED_CLAIM_COUNTS)
        self.assertEqual(sum(counts.values()), 20)
        self.assertEqual(len(doc["feature_claims"]), 20)

    def test_qualification_harnesses_separate(self) -> None:
        doc = _load_matrix()
        self.assertIn("qualification_harnesses", doc)
        harness_ids = [h["id"] for h in doc["qualification_harnesses"]]
        self.assertIn("qual-multi-gc-and-bench", harness_ids)
        claim_ids = [c["id"] for c in doc["feature_claims"]]
        self.assertNotIn("qual-multi-gc-and-bench", claim_ids)
        for harness in doc["qualification_harnesses"]:
            self.assertEqual(harness.get("role"), "qualification-harness")
            self.assertTrue(harness["rationale"])
            self.assertTrue(harness["evidence_targets"])

    def test_makefile_targets_excludes_checks_variable(self) -> None:
        targets = gsm.makefile_targets()
        self.assertNotIn("CHECKS", targets)
        self.assertIn("check", targets)
        self.assertIn("support-matrix-check", targets)
        self.assertIn("rts-opt-gc-check", targets)

    def test_evidence_files_exist_and_hashes_match(self) -> None:
        doc = _load_matrix()
        for claim in doc["feature_claims"] + doc["qualification_harnesses"]:
            for entry in claim["evidence_files"]:
                path = ROOT / entry["path"]
                self.assertTrue(
                    path.is_file(), f"{claim['id']}: missing {entry['path']}"
                )
                live = hashlib.sha256(path.read_bytes()).hexdigest()
                self.assertEqual(
                    entry["sha256"], live, f"{claim['id']}: stale {entry['path']}"
                )

    def test_evidence_targets_exist_in_makefile(self) -> None:
        doc = _load_matrix()
        targets = gsm.makefile_targets()
        for claim in doc["feature_claims"] + doc["qualification_harnesses"]:
            for target in claim["evidence_targets"]:
                self.assertIn(target, targets, f"{claim['id']}: {target}")

    def test_upstream_summary_matches_ledger(self) -> None:
        doc = _load_matrix()
        up = doc["upstream_conformance"]
        data = ledger.read(ROOT / "state" / "ghc-testsuite" / "ledger.json")
        report = ledger.report(data, ledger.git_commit(ROOT))
        latest = report["latest"]
        normal = [r for r in latest if r["way"] == "normal"]
        by_test: dict[tuple[str, str], list[dict]] = {}
        for r in normal:
            by_test.setdefault((r["suite"], r["test"]), []).append(r)
        # All-PASS only: a test counts as passing when EVERY latest
        # normal-way record passes. MIXED histories never count.
        live_pass_tests = sorted(
            f"{suite}/{test}"
            for (suite, test), records in by_test.items()
            if all(r["outcome"] == "PASS" for r in records)
        )
        self.assertEqual(
            up["normal_pass_records"],
            sum(1 for r in normal if r["outcome"] == "PASS"),
        )
        self.assertEqual(up["normal_pass_distinct_tests"], len(live_pass_tests))
        self.assertEqual(up["normal_pass_tests"], live_pass_tests)
        # Representative: PASS only if all pass, else MIXED or the outcome.
        live_table = []
        for (suite, test) in sorted(by_test):
            records = by_test[(suite, test)]
            outcomes = sorted(r["outcome"] for r in records)
            distinct = sorted(set(outcomes))
            if len(distinct) > 1:
                representative = "MIXED:" + ",".join(distinct)
            elif distinct[0] == "PASS":
                representative = "PASS"
            else:
                representative = outcomes[0]
            fresh = sorted({r.get("freshness", "") for r in records})
            freshness = fresh[0] if len(fresh) == 1 else "MIXED:" + ",".join(fresh)
            live_table.append(
                {
                    "suite": suite,
                    "test": test,
                    "latest_outcomes": outcomes,
                    "representative": representative,
                    "freshness": freshness,
                }
            )
        self.assertEqual(up["normal_way_table"], live_table)
        for row in up["normal_way_table"]:
            self.assertTrue(row["freshness"], f"{row['suite']}/{row['test']}")
            if row["representative"].startswith("MIXED:"):
                self.assertNotIn(
                    f"{row['suite']}/{row['test']}", up["normal_pass_tests"]
                )
        freshness_counts: dict[str, int] = {}
        for row in live_table:
            freshness_counts[row["freshness"]] = (
                freshness_counts.get(row["freshness"], 0) + 1
            )
        self.assertEqual(
            up["normal_freshness_counts"], dict(sorted(freshness_counts.items()))
        )
        # Revision binding: ledger events carry exactly the pinned manifest rev.
        manifest = json.loads((ROOT / "sources" / "manifest.json").read_text())
        ghc_rev = next(
            s["rev"] for s in manifest["sources"] if s["id"] == "ghc-src"
        )
        self.assertEqual(doc["sources_manifest"]["ghc_src_rev"], ghc_rev)
        self.assertEqual(up["ghc_source_rev"], ghc_rev)
        self.assertEqual(
            up["distinct_ghc_source_revs"],
            sorted({e.get("ghc_source_rev", "") for e in data["events"]}),
        )
        self.assertEqual(up["distinct_ghc_source_revs"], [ghc_rev])
        self.assertEqual(up["retained_records"], report["retained_records"])
        self.assertEqual(up["active_test_way_records"], report["active_test_way_records"])
        g1 = [r for r in latest if r["way"] == "g1"]
        self.assertEqual(
            up["g1_skipped_records"], sum(1 for r in g1 if r["outcome"] == "SKIPPED")
        )
        self.assertEqual(
            up["g1_skipped_distinct_tests"], len({(r["suite"], r["test"]) for r in g1})
        )

    def test_package_overlay_matches_status(self) -> None:
        doc = _load_matrix()
        live = json.loads((ROOT / "packages" / "status.json").read_text(encoding="utf-8"))
        pkgs = live["packages"]
        self.assertEqual(doc["packages"]["total_packages"], 60)
        self.assertEqual(doc["packages"]["total_packages"], len(pkgs))

        def counts(key: str) -> dict[str, int]:
            out: dict[str, int] = {}
            for p in pkgs:
                out[p[key]] = out.get(p[key], 0) + 1
            return dict(sorted(out.items()))

        self.assertEqual(doc["packages"]["by_category"], counts("category"))
        self.assertEqual(doc["packages"]["by_classification"], counts("classification"))
        self.assertEqual(
            doc["packages"]["by_verification_status"], counts("verification_status")
        )
        self.assertEqual(
            doc["packages"]["unsupported_private_rts"],
            sorted(p["name"] for p in pkgs if p["classification"] == "unsupported-private-rts"),
        )

    def test_defect_closure_matches_defects_md(self) -> None:
        doc = _load_matrix()
        text = (ROOT / "DEFECTS.md").read_text(encoding="utf-8")
        status: dict[int, bool] = {}
        for mark, num in re.findall(r"^- \[(x| )\] \*\*D-(\d+)\*\*", text, re.M):
            status[int(num)] = mark == "x" and status.get(int(num), True)
        # Uncapped parse: every D-NNN checkbox item, floor of D-001..D-048.
        expected = set(range(1, max(status) + 1))
        self.assertEqual(set(status), expected)
        self.assertGreaterEqual(len(status), 48)
        self.assertTrue(all(status.values()))
        self.assertGreaterEqual(doc["defects"]["total_tracked"], 48)
        self.assertTrue(doc["defects"]["all_closed"])
        self.assertEqual(doc["defects"]["open"], [])

    def test_mutations_are_rejected(self) -> None:
        doc = _load_matrix()
        self.assertEqual(gsm.validate_matrix(doc), [])
        mutated_hash = copy.deepcopy(doc)
        first = mutated_hash["feature_claims"][0]["evidence_files"][0]
        first["sha256"] = "0" * 63 + ("1" if first["sha256"][-1] != "1" else "2")
        self.assertTrue(gsm.validate_matrix(mutated_hash))
        mutated_rationale = copy.deepcopy(doc)
        for claim in mutated_rationale["feature_claims"]:
            if claim["classification"] != "specified":
                claim["rationale"] = ""
                break
        self.assertTrue(gsm.validate_matrix(mutated_rationale))
        mutated_specified = copy.deepcopy(doc)
        for claim in mutated_specified["feature_claims"]:
            if claim["classification"] == "specified":
                claim["rationale"] = "Supported: some passing suites."
                break
        self.assertTrue(gsm.validate_matrix(mutated_specified))
        mutated_target = copy.deepcopy(doc)
        mutated_target["feature_claims"][0]["evidence_targets"] = [
            "no-such-target-xyz"
        ]
        self.assertTrue(gsm.validate_matrix(mutated_target))

    def test_weakened_gates_are_rejected(self) -> None:
        doc = _load_matrix()
        self.assertEqual(gsm.validate_matrix(doc), [])
        # Reopened defect fails closed.
        reopened = copy.deepcopy(doc)
        reopened["defects"]["all_closed"] = False
        reopened["defects"]["open"] = [48]
        self.assertTrue(gsm.validate_matrix(reopened))
        # Unpinned target-defined edge fails closed.
        unpinned = copy.deepcopy(doc)
        unpinned["primops"]["target_defined_defects_closed"] = False
        self.assertTrue(gsm.validate_matrix(unpinned))
        # Ledger/manifest revision mismatch fails closed.
        mismatched = copy.deepcopy(doc)
        mismatched["upstream_conformance"]["ghc_source_rev"] = "0" * 40
        self.assertTrue(gsm.validate_matrix(mismatched))
        # Mixed source revisions fail closed.
        mixed_revs = copy.deepcopy(doc)
        mixed_revs["upstream_conformance"]["distinct_ghc_source_revs"] = sorted(
            [doc["sources_manifest"]["ghc_src_rev"], "1" * 40]
        )
        self.assertTrue(gsm.validate_matrix(mixed_revs))
        # MIXED row counted as passing fails closed.
        mixed_pass = copy.deepcopy(doc)
        for row in mixed_pass["upstream_conformance"]["normal_way_table"]:
            if row["representative"].startswith("MIXED:"):
                mixed_pass["upstream_conformance"]["normal_pass_tests"].append(
                    f"{row['suite']}/{row['test']}"
                )
                break
        else:
            self.skipTest("no MIXED normal-way row to exercise")
        self.assertTrue(gsm.validate_matrix(mixed_pass))
        # Missing freshness label fails closed.
        no_fresh = copy.deepcopy(doc)
        no_fresh["upstream_conformance"]["normal_way_table"][0]["freshness"] = ""
        self.assertTrue(gsm.validate_matrix(no_fresh))


if __name__ == "__main__":
    unittest.main()
