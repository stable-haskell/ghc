#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Rev2 failing-first design tests: stimulus window + preflight (113500Z)."""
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


class LiveAttributionProbeStimulusDesignTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = json.loads(PROBE_CONTRACT.read_text(encoding="utf-8"))

    def test_no_output_lte_wall(self) -> None:
        caps = self.contract["caps"]
        self.assertTrue(caps["no_output_lte_wall"])
        self.assertLessEqual(caps["no_output_seconds"], caps["wall_seconds"])

    def test_diagnostic_caps_180_not_oracle(self) -> None:
        caps = self.contract["caps"]
        self.assertEqual(caps["wall_seconds"], 180)
        self.assertEqual(caps["no_output_seconds"], 180)
        self.assertLess(caps["wall_seconds"], 14400)

    def test_stimulus_build_phase_45_seconds(self) -> None:
        stim = self.contract["stimulus_derivation"]
        self.assertEqual(stim["build_phase_seconds"], 45)
        self.assertEqual(stim["flake_attr"], "d9c-attribution-probe-stimulus")

    def test_preflight_requires_output_absent(self) -> None:
        pre = self.contract["preflight"]
        self.assertTrue(pre["requires_output_absent"])
        self.assertEqual(pre["hold_if_output_present"], "HOLD_OUTPUT_PRESENT")

    def test_preflight_output_absent_helper_exists(self) -> None:
        from scripts.d9c_live_attribution_probe import preflight_probe_output_absent

        self.assertTrue(callable(preflight_probe_output_absent))

    def test_exact_client_argv_uses_stimulus_drv_not_rev47(self) -> None:
        argv = self.contract["client_argv_exact"]
        joined = " ".join(argv)
        self.assertIn("d9c-attribution-probe-stimulus.drv", joined)
        self.assertNotIn(REV47_DRV, joined)
        self.assertEqual(argv[0], "nix")
        self.assertIn("--offline", argv)

    def test_pinned_drv_path_required_before_execution(self) -> None:
        stim = self.contract["stimulus_derivation"]
        self.assertIsNotNone(stim["pinned_drv_path"])
        self.assertIsNotNone(stim["pinned_drv_token"])
        self.assertIn(stim["pinned_drv_token"], stim["pinned_drv_path"])
        self.assertTrue(str(stim["pinned_drv_path"]).endswith("-d9c-attribution-probe-stimulus.drv"))

    def test_sidecar_includes_builder_window_classification(self) -> None:
        required = set(self.contract["required_sidecar_fields"])
        self.assertIn("builder_window_classification", required)
        self.assertIn("stimulus_window_observed", required)
        self.assertIn("classification_reason", required)
        self.assertIn("output_absent_proven", required)
        values = set(self.contract["builder_window_classification_values"])
        self.assertEqual(values, {"ok", "no_builder_window", "token_association_failure"})

    def test_classify_builder_window_helper_exists(self) -> None:
        from scripts.d9c_live_attribution_probe import classify_builder_window

        self.assertTrue(callable(classify_builder_window))

    def test_p1_03_blocks_execution_in_findings(self) -> None:
        findings = json.loads((PROBE_EVIDENCE / "findings.json").read_text())
        p103 = next(f for f in findings if f["id"] == "D9C-PROBE-P1-03")
        self.assertEqual(p103["severity"], "P1")
        self.assertEqual(p103["status"], "open_blocks_execution")
        ids = {f["id"] for f in findings}
        self.assertNotIn("D9C-PROBE-P2-02", ids)


if __name__ == "__main__":
    unittest.main()
