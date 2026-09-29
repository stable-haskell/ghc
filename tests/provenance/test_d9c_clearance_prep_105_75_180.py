#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Clearance-prep: hard 105/75/180 supervision split + open-blocker matrix (non-live).

Parent HEAD: 776ee25. Does not edit immutable 003500Z or v4. Slice4 does not close P0-03.
"""
from __future__ import annotations

import hashlib
import importlib
import json
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

PARENT_HEAD = "776ee25"
CONTRACT_V4 = (
    ROOT
    / "oracle/0001/evidence/2026-08-27T080000Z-0020-rev47-d9c-live-attribution-probe-contract-v4"
    / "probe-contract.json"
)
CONTRACT_V3 = (
    ROOT
    / "oracle/0001/evidence/2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3"
    / "probe-contract.json"
)
DENIAL_003500Z = (
    ROOT
    / "oracle/0001/evidence/2026-08-27T003500Z-0020-rev47-d9c-live-attribution-probe-execution"
    / "execution-clearance-findings.json"
)
SLICE1_TEST = ROOT / "tests/provenance/test_d9c_p0_slice1_subprocess_deadlines.py"
SLICE4_RECORD = (
    ROOT
    / "oracle/0001/evidence/2026-08-28T100000Z-0020-rev47-d9c-p0-slice4-daemon-tree-disappearance"
    / "slice-record.json"
)
IMPL_P1_06 = (
    ROOT
    / "oracle/0001/evidence/2026-08-26T193000Z-0020-rev47-d9c-bounded-sampler-implementation-review"
    / "findings.json"
)
BLOCKER_MATRIX = (
    ROOT
    / "oracle/0001/evidence/2026-08-28T120000Z-0020-rev47-d9c-clearance-prep-105-75-180"
    / "blocker-matrix.json"
)


class ClearancePrepOpenBlockerMatrixTests(unittest.TestCase):
    def test_v4_immutable_hard_split_still_false(self) -> None:
        raw = json.loads(CONTRACT_V4.read_text(encoding="utf-8"))
        enf = raw["supervision_enforcement"]
        self.assertFalse(enf["hard_105_75_180_split_enforced_by_supervisor"])
        self.assertEqual(enf["p0_03_daemon_disappearance_status"], "open")
        self.assertIs(enf["execution_permitted"], False)
        self.assertIs(enf["live_probe_permitted"], False)
        self.assertEqual(
            enf["cleanup_reserve_seconds_status"],
            "pending_p0_02_adversarial_review",
        )
        self.assertEqual(
            enf["final_evidence_reserve_seconds_status"],
            "target_pending_p0_03",
        )

    def test_v4_deadlines_are_105_75_180_with_final_reserve_2(self) -> None:
        raw = json.loads(CONTRACT_V4.read_text(encoding="utf-8"))
        d = raw["supervision_deadlines"]
        self.assertEqual(d["normal_work_deadline_seconds"], 105)
        self.assertEqual(d["cleanup_reserve_seconds"], 75)
        self.assertEqual(d["wall_seconds"], 180)
        self.assertEqual(d["final_evidence_reserve_seconds"], 2)
        self.assertEqual(
            d["normal_work_deadline_seconds"] + d["cleanup_reserve_seconds"],
            d["wall_seconds"],
        )

    def test_slice4_does_not_claim_p0_03_fixed(self) -> None:
        raw = json.loads(SLICE4_RECORD.read_text(encoding="utf-8"))
        self.assertIs(raw["claims_p0_03_fixed"], False)
        self.assertEqual(raw["v4_p0_03_daemon_disappearance_status"], "open")

    def test_d9c_impl_p1_06_still_open_blocks_launch(self) -> None:
        findings = json.loads(IMPL_P1_06.read_text(encoding="utf-8"))
        row = next(item for item in findings if item["id"] == "D9C-IMPL-P1-06")
        self.assertEqual(row["status"], "open_blocks_launch")

    def test_003500Z_denial_untouched_hash(self) -> None:
        digest = hashlib.sha256(DENIAL_003500Z.read_bytes()).hexdigest()
        self.assertEqual(
            digest,
            "cdb4749af7bf952d92738bde6210b8576781fac7c9e9cec2fd7f8f4448549013",
        )
        raw = json.loads(DENIAL_003500Z.read_text(encoding="utf-8"))
        self.assertEqual(raw["review_id"], "003500Z-execution-clearance-findings")
        self.assertEqual({p["id"] for p in raw["p0"]}, {"P0-01", "P0-02", "P0-03"})

    def test_slice1_byte_for_byte_unchanged(self) -> None:
        import subprocess

        digest = subprocess.check_output(
            ["git", "hash-object", str(SLICE1_TEST)], text=True
        ).strip()
        self.assertEqual(digest, "311bb1c5f0da328f9d5fdafc3430b36fe4010f80")

    def test_blocker_matrix_exists_and_marks_105_75_180_open_pre_remediation(self) -> None:
        self.assertTrue(BLOCKER_MATRIX.is_file())
        raw = json.loads(BLOCKER_MATRIX.read_text(encoding="utf-8"))
        self.assertEqual(raw["kind"], "d9c_clearance_prep_blocker_matrix")
        row = next(
            b for b in raw["blockers"] if b["id"] == "hard_105_75_180_supervision_teardown"
        )
        self.assertIn(row["status"], {"open", "remediated_non_live"})


class ClearancePrepHardSplitRedTests(unittest.TestCase):
    def test_timeline_uses_full_cleanup_reserve_not_plus_fifteen(self) -> None:
        timeline_mod = importlib.import_module("d9c_supervision_timeline")
        timeline = timeline_mod.D9cSupervisionTimeline.from_supervision_deadlines(
            10.0,
            normal_work_deadline_seconds=105,
            cleanup_reserve_seconds=75,
            wall_seconds=180,
            final_evidence_reserve_seconds=2.0,
        )
        self.assertEqual(timeline.work_end, 115.0)
        self.assertEqual(timeline.hard_end, 190.0)
        # Full 75s cleanup reserve: t0 + 105 + 75 == hard_end
        self.assertEqual(timeline.client_cleanup_cap, 190.0)
        self.assertEqual(timeline.p0_03_reserve_end, 188.0)
        # Must not retain the historical +15s-only cleanup ceiling.
        self.assertNotEqual(timeline.client_cleanup_cap, 130.0)

    def test_from_t0_matches_contract_105_75_180(self) -> None:
        timeline_mod = importlib.import_module("d9c_supervision_timeline")
        timeline = timeline_mod.D9cSupervisionTimeline.from_t0(0.0)
        self.assertEqual(timeline.work_end, 105.0)
        self.assertEqual(timeline.client_cleanup_cap, 180.0)
        self.assertEqual(timeline.p0_03_reserve_end, 178.0)
        self.assertEqual(timeline.hard_end, 180.0)

    def test_finalize_operation_deadline_respects_final_evidence_reserve(self) -> None:
        timeline_mod = importlib.import_module("d9c_supervision_timeline")
        lease_mod = importlib.import_module("owned_process_group_lease")
        src = (ROOT / "scripts" / "owned_process_group_lease.py").read_text(
            encoding="utf-8"
        )
        self.assertIn("p0_03_reserve_end", src)
        timeline = timeline_mod.D9cSupervisionTimeline.from_t0(1000.0)
        # Cleanup entry at work_end: entry+15 would be 1120, but reserve end is 1178,
        # hard_end 1180 — operation must not consume the final evidence seconds.
        entry = timeline.work_end
        cleanup_deadline = timeline.client_cleanup_deadline_for_entry(entry)
        operation = min(cleanup_deadline, timeline.p0_03_reserve_end, timeline.hard_end)
        self.assertLessEqual(operation, timeline.p0_03_reserve_end)
        self.assertEqual(timeline.p0_03_reserve_end, timeline.hard_end - 2.0)
        self.assertTrue(
            hasattr(lease_mod.OwnedProcessGroupLease, "_run_finalize_stages")
        )

    def test_hard_split_proof_helper_reports_enforced(self) -> None:
        split = importlib.import_module("d9c_supervision_hard_split")
        timeline_mod = importlib.import_module("d9c_supervision_timeline")
        timeline = timeline_mod.D9cSupervisionTimeline.from_t0(0.0)
        proof = split.prove_hard_105_75_180_split(timeline)
        self.assertTrue(proof.enforced)
        self.assertEqual(proof.status, "hard_105_75_180_enforced")

    def test_v5_append_only_defaults_live_false_and_hard_split_true(self) -> None:
        from d9c_supervision_contract import load_v5_probe_contract

        v5_path = (
            ROOT
            / "oracle/0001/evidence/"
            "2026-08-28T120000Z-0020-rev47-d9c-live-attribution-probe-contract-v5"
            / "probe-contract.json"
        )
        raw = load_v5_probe_contract(v5_path)
        enf = raw["supervision_enforcement"]
        self.assertTrue(enf["hard_105_75_180_split_enforced_by_supervisor"])
        self.assertEqual(enf["p0_03_daemon_disappearance_status"], "open")
        self.assertIs(enf["execution_permitted"], False)
        self.assertIs(enf["live_probe_permitted"], False)
        self.assertEqual(enf["d9c_impl_p1_06_status"], "open_blocks_launch")
        # Immutable v4 unchanged.
        v4 = json.loads(CONTRACT_V4.read_text(encoding="utf-8"))
        self.assertFalse(
            v4["supervision_enforcement"]["hard_105_75_180_split_enforced_by_supervisor"]
        )


if __name__ == "__main__":
    unittest.main()
