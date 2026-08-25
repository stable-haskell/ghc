#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 140000Z Rev46 first-realization failure."""

from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T140000Z-0020-rev46-first-realization-standing-auth"
)
FORENSICS = ROOT / ".cache/forensics/rev46-first-140000Z/8a2v95l9-incomplete"
GHC_BUILD = (
    FORENSICS / "stage2/build/host/aarch64-apple-darwin/ghc-9.14/build"
)
DIR_BUILD = (
    FORENSICS
    / "stage2/build/host/aarch64-apple-darwin/directory-1.3.10.0/build"
)
HEADER_SHA = (
    "8637973883d8c8288c3926ea77536a7a7ca5209aeccd0f076f05e2e1779857d8"
)
PRIMOP_SHA = {
    "primop-vector-uniques.hs-incl": (
        "fecedaed773d5f2a57852a2eaeb46003bcba01990aefa3690b08209e83250287"
    ),
    "primop-data-decl.hs-incl": (
        "d9490cec4846bc28f4cf91cef6a1ea0a14a38048bb21a9af1310560af553ff54"
    ),
    "primop-vector-tys-exports.hs-incl": (
        "fcd058ec6dd84ff9e5f055330d963f343fe4a6bf19eccfe2ee94f91a862247cf"
    ),
}


class Rev46FirstRealizationStandingAuth140000ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not FORENSICS.is_dir():
            raise unittest.SkipTest("140000Z forensics tree not preserved")
        if not GHC_BUILD.is_dir():
            raise unittest.SkipTest("140000Z forensics ghc build root not preserved")

    def test_failure_gates_and_partial_success(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(c["outcome"], "FAIL")
        self.assertTrue(c["rev46_partial_success"])
        self.assertTrue(c["hsdirectoryconfig_production_cleared"])
        self.assertTrue(c["directory_host_completed"])
        self.assertTrue(c["hpc_host_completed"])
        self.assertTrue(c["process_host_completed"])
        self.assertTrue(c["runghc_host_completed"])
        self.assertTrue(c["hsc2hs_host_completed"])
        self.assertTrue(c["ghci_host_completed"])
        self.assertTrue(c["standing_auth_attempt_consumed"])
        self.assertFalse(c["check_rebuild_permitted_now"])
        self.assertFalse(c["wire20_permitted"])
        self.assertEqual(m["supervise"]["wall_seconds"], 1604.5)
        self.assertFalse(m["rev46_out_valid_after"])

    def test_failure_class_ghc_primop_hs_incl(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            c["failure_class"],
            "stage2_host_ghc_hscpp_missing_primop_hs_incl_build_root",
        )
        self.assertEqual(m["failure"]["phase"], "Haskell C pre-processor")
        self.assertEqual(m["failure"]["package"], "host:ghc-9.14")
        self.assertTrue(m["failure"]["is_stage2_package_dist_build_suffix"])
        self.assertFalse(m["failure"]["rev46_shadow_has_hs_incl"])
        self.assertTrue(m["failure"]["rev46_shadow_has_hsdirectoryconfig"])

    def test_forensics_primop_files_and_directory_header(self) -> None:
        hsd = DIR_BUILD / "HsDirectoryConfig.h"
        self.assertTrue(hsd.is_file())
        self.assertEqual(
            hashlib.sha256(hsd.read_bytes()).hexdigest(), HEADER_SHA
        )
        for name, sha in PRIMOP_SHA.items():
            path = GHC_BUILD / name
            self.assertTrue(path.is_file(), name)
            self.assertEqual(hashlib.sha256(path.read_bytes()).hexdigest(), sha)
        self.assertGreaterEqual(len(list(GHC_BUILD.glob("*.hs-incl"))), 20)

    def test_launch_and_drv(self) -> None:
        lv = json.loads((EV / "launch-verification.json").read_text(encoding="utf-8"))
        self.assertTrue(lv["ok"])
        pre = json.loads((EV / "preflight.json").read_text(encoding="utf-8"))
        self.assertIn("wqy6rcff", pre["rev46_drv"])
        self.assertIn("8a2v95l9", pre["rev46_out"])
        wrap = (EV / "wrapper.log").read_text(encoding="utf-8")
        self.assertIn("done exit=1", wrap)
        self.assertIn("wall=1604.5s", wrap)
        err = (EV / "nix-build.stderr.log").read_text(encoding="utf-8")
        self.assertIn("primop-vector-uniques.hs-incl", err)
        self.assertIn("Completed    directory-1.3.10.0 (lib)", err)
        self.assertIn("Completed    runghc-9.14 (exe:runghc)", err)


if __name__ == "__main__":
    unittest.main()
