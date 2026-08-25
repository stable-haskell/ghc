#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wire 18 success record: one realization, not Goal/AC6 completion."""
from __future__ import annotations

import json
import os
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T102400Z-0020-p-det-optp-stage2-hsc2hs-cc-rsp-odir-standing-auth-wire-18"
)
OUT = Path(
    "/nix/store/1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14"
)
DRV = Path(
    "/nix/store/4wma2186y8iigv06dwscv0a2xld4587n-ghc-jvm-native-oracle-9.14.drv"
)
MANIFEST = ROOT / "artifacts/native-ghc/manifest.json"
HELPER = "84af39af0657d51e4e7986b744e811a91ccda0c1f18e8c97ba30ec276bd05b4c"
GHC_SHA = "d48ea7725e436d3e66f6854d10206024fc43154f0c406e8cb9bfef31fa2c8a7f"
OUT_HASH = "sha256:1ppavbj533acx7bawvfyk6nsxqa5jxxxmgi3f60a65prxpdzhz5k"


class Wire18SuccessRecordTests(unittest.TestCase):
    def test_evidence_bundle_present(self) -> None:
        for name in (
            "README.md",
            "ARTIFACT-CHECKS.md",
            "measurements.json",
            "decision.json",
            "launch-verification.json",
            "launch-verification-complete.json",
            "wrapper.log",
            "supervise.stdout",
            "nix-build.stderr.log",
        ):
            self.assertTrue((EV / name).is_file(), msg=name)

    def test_launch_verification_preserved_ok(self) -> None:
        launch = json.loads((EV / "launch-verification.json").read_text())
        self.assertTrue(launch["ok"])
        self.assertEqual(launch["mode"], "launch")
        self.assertTrue(launch["heartbeat_seen"])

    def test_post_completion_verifier_expected_supervisor_gone(self) -> None:
        complete = json.loads(
            (EV / "launch-verification-complete.json").read_text()
        )
        self.assertEqual(complete["mode"], "complete")
        self.assertFalse(complete["ok"])
        self.assertEqual(complete["reason"], "supervisor_not_alive")
        self.assertTrue(complete["heartbeat_seen"])

    def test_done_exit_zero_footer(self) -> None:
        wrap = (EV / "wrapper.log").read_text(encoding="utf-8")
        self.assertIn("done exit=0", wrap)
        self.assertIn("wall=1880.3s", wrap)
        self.assertIn("helper=84af39af", wrap)

    def test_measurements_match_store_identity(self) -> None:
        m = json.loads((EV / "measurements.json").read_text())
        self.assertEqual(m["wire_exit"], 0)
        self.assertEqual(m["helper_sha256"], HELPER)
        self.assertEqual(m["out"], str(OUT))
        self.assertEqual(m["drv"], str(DRV))
        self.assertEqual(m["nix_output_hash"], OUT_HASH)
        self.assertEqual(m["binaries"]["ghc_sha256"], GHC_SHA)
        self.assertFalse(m["goal_0020_complete"])
        self.assertFalse(m["reproducibility_proof"])
        self.assertFalse(m["artifacts_native_ghc_manifest_rebound"])
        self.assertIn("Second supervised", m["next_reproducibility_criterion"])

    def test_decision_not_goal_complete(self) -> None:
        d = json.loads((EV / "decision.json").read_text())
        self.assertEqual(d["status"], "completed_success")
        self.assertEqual(d["classification"], "one_successful_realization")
        self.assertFalse(d["goal_0020_complete"])
        self.assertFalse(d["reproducibility_proof"])
        self.assertEqual(d["result"]["exit"], 0)
        self.assertFalse(d["supervision"]["post_completion_invalidates_launch"])

    def test_out_and_drv_exist_when_store_present(self) -> None:
        if not OUT.is_dir():
            self.skipTest("wire-18 out not present on this host")
        self.assertTrue((OUT / "bin" / "ghc").is_file())
        self.assertTrue(os.access(OUT / "bin" / "ghc", os.X_OK))
        hsc = Path(os.path.realpath(OUT / "e4-host-ghc" / "bin" / "hsc2hs"))
        self.assertTrue(hsc.is_file())
        self.assertTrue(DRV.exists())

    def test_committed_artifact_manifest_not_rebound(self) -> None:
        man = json.loads(MANIFEST.read_text(encoding="utf-8"))
        self.assertNotEqual(man["nix_output_path"], str(OUT))
        self.assertNotEqual(man["binary_sha256"], GHC_SHA)

    def test_readme_states_not_repro_not_complete(self) -> None:
        text = (EV / "README.md").read_text(encoding="utf-8")
        self.assertIn("one successful realization", text.lower())
        self.assertIn("not", text.lower())
        self.assertIn("reproducibility", text.lower())
        self.assertIn("Goal 0020 completion", text)
        self.assertIn("Do not start wire 19", text)
        self.assertIn("supervisor_not_alive", text)


if __name__ == "__main__":
    unittest.main()
