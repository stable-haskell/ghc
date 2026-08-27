#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first design tests for D9c live attribution probe (113500Z)."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PROBE_EVIDENCE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T113500Z-0020-rev47-d9c-live-attribution-probe-design"
)
PROBE_CONTRACT = PROBE_EVIDENCE / "probe-contract.json"
REV47_DRV = (
    "/nix/store/c6x86xrqcx6f5sdcdcwyzcmk8phsy82i-ghc-jvm-native-oracle-9.14.drv"
)


class LiveAttributionProbeDesignTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = json.loads(PROBE_CONTRACT.read_text(encoding="utf-8"))

    def test_probe_runner_module_exists(self) -> None:
        import scripts.d9c_live_attribution_probe as probe  # noqa: F401

        self.assertTrue(hasattr(probe, "run_supervised_attribution_probe"))

    def test_preflight_probe_launch_exists(self) -> None:
        from scripts.d9c_live_attribution_probe import preflight_probe_launch

        self.assertTrue(callable(preflight_probe_launch))

    def test_probe_caps_no_output_is_1200(self) -> None:
        self.assertEqual(self.contract["caps"]["no_output_seconds"], 180)

    def test_probe_wall_less_than_oracle_14400(self) -> None:
        self.assertLessEqual(self.contract["caps"]["wall_seconds"], 14400)
        self.assertEqual(self.contract["caps"]["wall_seconds"], 180)

    def test_probe_max_jobs_and_cores(self) -> None:
        self.assertEqual(self.contract["caps"]["max_jobs"], 1)
        self.assertEqual(self.contract["caps"]["cores"], 4)

    def test_probe_explicitly_not_rev47_oracle_drv(self) -> None:
        self.assertNotIn(
            REV47_DRV,
            json.dumps(self.contract["client_argv_template"]),
        )
        self.assertEqual(
            self.contract["explicitly_not"]["rev47_oracle_drv"],
            REV47_DRV,
        )

    def test_authorized_gate_required(self) -> None:
        gate = self.contract["authorized_gate"]
        self.assertEqual(gate["marker_file"], "AUTHORIZED")
        self.assertEqual(gate["companion_record"], "authorized.json")
        self.assertFalse(gate["agents_rule_14_applies"])

    def test_sidecar_schema_fields_present(self) -> None:
        required = set(self.contract["required_sidecar_fields"])
        self.assertIn("attribution_worst_state", required)
        self.assertIn("associated_daemon_pid", required)
        self.assertIn("outcome", required)

    def test_closes_p1_06_planning(self) -> None:
        self.assertEqual(self.contract["closes_planning_for"], "D9C-IMPL-P1-06")

    def test_probe_contract_schema_version_2_at_frozen_design_path(self) -> None:
        self.assertEqual(self.contract["schema_version"], 2)

    def test_probe_supervision_deadlines_absent_at_frozen_design_path(self) -> None:
        self.assertNotIn("supervision_deadlines", self.contract)

    def test_v3_contract_has_supervision_deadlines(self) -> None:
        v3_path = ROOT / (
            "oracle/0001/evidence/"
            "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
        )
        v3 = json.loads(v3_path.read_text(encoding="utf-8"))
        self.assertEqual(v3["schema_version"], 3)
        deadlines = v3["supervision_deadlines"]
        self.assertEqual(deadlines["wall_seconds"], 180)
        self.assertEqual(deadlines["cleanup_reserve_seconds"], 75)
        self.assertEqual(deadlines["normal_work_deadline_seconds"], 105)


if __name__ == "__main__":
    unittest.main()
