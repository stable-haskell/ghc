#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 160000Z Rev47 first-realization success."""

from __future__ import annotations

import json
import os
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T160000Z-0020-rev47-first-realization-standing-auth"
)
OUT = Path(
    "/nix/store/rrrvffhfj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14"
)
DRV = Path(
    "/nix/store/4q5aj1ps08fs65r8pgq6d52lf8jsgjzc-ghc-jvm-native-oracle-9.14.drv"
)
HELPER = "799e680d719969ffcfbc979e075cfb0ffe11d5a5e554bc4e8237b2cf209d97d6"
GHC_SHA = "87f81d5627f8af89a2e0fb6a9a35b8302440b73095496ec3558d6d20edafa10c"
OUT_HASH = "sha256:172nmfw9l2s3sz7yl1ana46s8zvb4slrj3s2hc2pl9qj9dqjrpxw"


class Rev47FirstRealizationStandingAuth160000ZTests(unittest.TestCase):
    def test_evidence_bundle_present(self) -> None:
        for name in (
            "README.md",
            "ARTIFACT-CHECKS.md",
            "preflight.json",
            "launch-command.json",
            "launch-verification.json",
            "launch-verification-complete.json",
            "measurements.json",
            "conclusion.json",
            "decision.json",
            "wrapper.log",
            "supervise.stdout",
            "nix-build.stderr.log",
            "resources-launch.json",
            "resources-complete.json",
        ):
            self.assertTrue((EV / name).is_file(), msg=name)

    def test_success_gates_not_ac6(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        d = json.loads((EV / "decision.json").read_text(encoding="utf-8"))
        self.assertEqual(c["outcome"], "SUCCESS")
        self.assertEqual(c["done_exit"], 0)
        self.assertTrue(c["first_realization_succeeded"])
        self.assertTrue(c["primop_hs_incl_production_cleared"])
        self.assertFalse(c["goal_0020_complete"])
        self.assertFalse(c["reproducibility_proof"])
        self.assertFalse(c["ac6"])
        self.assertFalse(c["check_rebuild_permitted_now"])
        self.assertFalse(c["wire20_permitted"])
        self.assertTrue(c["standing_auth_attempt_consumed"])
        self.assertEqual(m["supervise"]["wall_seconds"], 2241.7)
        self.assertTrue(m["rev47_out_valid_after"])
        self.assertEqual(d["classification"], "one_successful_realization")

    def test_launch_and_drv_out_identity(self) -> None:
        lv = json.loads((EV / "launch-verification.json").read_text(encoding="utf-8"))
        self.assertTrue(lv["ok"])
        pre = json.loads((EV / "preflight.json").read_text(encoding="utf-8"))
        self.assertIn("4q5aj1ps", pre["rev47_drv"])
        self.assertIn("rrrvffhf", pre["rev47_out"])
        self.assertEqual(pre["helper_sha256"], HELPER)
        wrap = (EV / "wrapper.log").read_text(encoding="utf-8")
        self.assertIn("done exit=0", wrap)
        self.assertIn("wall=2241.7s", wrap)
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["nix_output_hash"], OUT_HASH)
        self.assertEqual(m["binaries"]["ghc_sha256"], GHC_SHA)

    def test_log_production_clearance(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        err = (EV / "nix-build.stderr.log").read_text(encoding="utf-8")
        self.assertEqual(m["log_summary"]["error_fatal"], 0)
        self.assertEqual(m["log_summary"]["builder_failed"], 0)
        self.assertEqual(m["log_summary"]["primop_missing_tokens"], 0)
        self.assertIn("Completed    ghc-9.14", err)
        self.assertIn("Completed    ghc-bin-9.14", err)
        self.assertIn("Completed    haddock-2.33.0", err)
        self.assertIn("fixupPhase completed", err)
        self.assertNotIn("primop-vector-uniques.hs-incl", err)
        self.assertNotIn("OptPOutStableError", err)
        pc = m["production_cleared"]
        self.assertTrue(pc["rev47_package_dist_build_hs_incl"])
        self.assertTrue(pc["rev46_package_dist_build_h"])
        self.assertTrue(pc["ghc_host_completed"])

    def test_post_complete_launch_verifier_expected(self) -> None:
        complete = json.loads(
            (EV / "launch-verification-complete.json").read_text(encoding="utf-8")
        )
        self.assertEqual(complete["mode"], "complete")
        self.assertFalse(complete["ok"])
        self.assertEqual(complete["reason"], "supervisor_not_alive")
        self.assertTrue(complete["heartbeat_seen"])

    def test_out_and_drv_exist_when_store_present(self) -> None:
        if not OUT.is_dir():
            self.skipTest("rev47 out not present on this host")
        self.assertTrue((OUT / "bin" / "ghc").is_file())
        self.assertTrue(os.access(OUT / "bin" / "ghc", os.X_OK))
        ghc_build = OUT / "stage2/build/host/aarch64-apple-darwin/ghc-9.14/build"
        self.assertGreaterEqual(len(list(ghc_build.glob("*.hs-incl"))), 20)
        self.assertTrue(DRV.exists())
        link = ROOT / ".cache/native-ghc-standing-auth-rev47-first"
        if link.is_symlink():
            self.assertEqual(os.path.realpath(link), str(OUT))


if __name__ == "__main__":
    unittest.main()
