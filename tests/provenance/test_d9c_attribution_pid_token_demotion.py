#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""045000Z: PID↔drv-token association is optional telemetry, not a launch blocker.

Preserves Goal 0020 acceptance criteria text, rule-14 bounds, and consumed
034500Z capture bytes. Does not authorize a new D9c stimulus clearance.
"""
from __future__ import annotations

import hashlib
import json
import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import d9c_one_shot_execution_clearance as clearance  # noqa: E402

DEMOTION = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-29T045000Z-0020-rev47-attribution-pid-token-demotion-decision"
)
CONSUMED_034500Z = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-29T034500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)
GOAL_0020 = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
CAPTURE_SHA = (
    "78784d49bd5578e51d32881c27014d7044c535d5ecd6f210776e34137914e831"
)
# Distinctive Goal 0020 AC phrases that must remain present (criteria unchanged).
AC_PHRASES = (
    "A second clean build (or Nix substitution from the same",
    "A recorded build of that derivation used network `disabled`.",
    "That SHA-256 matches the file bytes.",
)


def _sha(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class AttributionPidTokenDemotionTests(unittest.TestCase):
    def test_module_constants_demote_launch_blocker(self) -> None:
        self.assertIs(clearance.ATTRIBUTION_PID_TO_DRV_TOKEN_IS_LAUNCH_BLOCKER, False)
        self.assertEqual(
            clearance.ATTRIBUTION_PID_TO_DRV_TOKEN_ROLE, "optional_telemetry"
        )
        self.assertEqual(clearance.ATTRIBUTION_DEMOTION_EVIDENCE_ID, DEMOTION.name)
        # Rule-14 envelope unchanged.
        self.assertEqual(clearance.STANDING_GOAL_0020_WALL_SECONDS, 14400)
        self.assertEqual(clearance.STANDING_GOAL_0020_NO_OUTPUT_SECONDS, 3600)
        self.assertEqual(clearance.STANDING_GOAL_0020_MAX_JOBS, 1)
        self.assertEqual(clearance.STANDING_GOAL_0020_CORES, 4)

    def test_decision_record_demotes_without_closing_probe_labels(self) -> None:
        row = json.loads((DEMOTION / "decision.json").read_text(encoding="utf-8"))
        self.assertEqual(row["verdict"], "DEMOTION")
        self.assertIs(row["decision"]["pid_to_drv_token_is_launch_blocker"], False)
        self.assertEqual(
            row["decision"]["pid_to_drv_token_association_role"], "optional_telemetry"
        )
        self.assertIs(row["decision"]["blocks_goal_0020_standing_auth_ac6"], False)
        self.assertIs(row["decision"]["requires_new_d9c_stimulus_clearance"], False)
        self.assertIs(row["unchanged"]["goal_0020_acceptance_criteria"], True)
        self.assertIs(row["unchanged"]["agents_rule_14_bounds"], True)
        self.assertIs(row["live_probe_permitted"], False)
        labels = row["probe_labels_remain_open_not_preclosed"]
        self.assertEqual(
            labels["p0_03_daemon_disappearance_status"],
            "open_outcome_based_until_capture",
        )
        self.assertEqual(
            labels["d9c_impl_p1_06_status"], "open_outcome_based_until_capture"
        )

    def test_goal_0020_acceptance_criteria_text_unchanged_phrases(self) -> None:
        text = GOAL_0020.read_text(encoding="utf-8")
        for phrase in AC_PHRASES:
            self.assertIn(phrase, text)
        # Association must not appear as an AC obligation.
        self.assertIsNone(
            re.search(r"associated_daemon_pid|PID.?to.?drv.?token", text, re.I)
        )

    def test_034500Z_capture_immutable_and_append_only_demotion_bound(self) -> None:
        self.assertEqual(
            _sha(CONSUMED_034500Z / "attribution-probe-result.json"), CAPTURE_SHA
        )
        marker = json.loads(
            (
                CONSUMED_034500Z
                / "append-only-attribution-demotion-20260829T045000Z.json"
            ).read_text(encoding="utf-8")
        )
        self.assertEqual(marker["demotion_decision_evidence_id"], DEMOTION.name)
        self.assertIs(marker["pid_to_drv_token_is_launch_blocker"], False)
        self.assertEqual(marker["capture_result_sha256_immutable"], CAPTURE_SHA)
        # No new AUTHORIZED / no 043500Z package in-tree.
        self.assertFalse((CONSUMED_034500Z / "AUTHORIZED").exists())
        self.assertFalse(
            (
                ROOT
                / "oracle/0001/evidence"
                / "2026-08-29T043500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
            ).exists()
        )

    def test_active_oneshot_id_remains_consumed_034500Z(self) -> None:
        self.assertEqual(clearance.ONE_SHOT_EVIDENCE_ID, CONSUMED_034500Z.name)
        self.assertNotIn("043500Z", clearance.ONE_SHOT_EVIDENCE_ID)

    def test_next_path_is_existing_standing_auth_check_rebuild(self) -> None:
        row = json.loads((DEMOTION / "decision.json").read_text(encoding="utf-8"))
        nxt = row["next_goal_0020_path_after_accept"]
        self.assertEqual(
            nxt["existing_evidence_id"],
            "2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth",
        )
        self.assertIn("standing-auth", nxt["path"])
        self.assertIn("not another D9c", nxt["status"])


if __name__ == "__main__":
    unittest.main()
