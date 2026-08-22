#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CABAL-SYNTAX-HASKELL2010 falsified wire tests (830000Z).

820000Z MAY: wired a95fd399 helper for one supervised NEW-drv; falsifier met
(host OptPOutStableError + host failure); helper reverted to de900dd4.

FACT (740000Z): stage2 build Cabal-syntax does not use e4-host-ghc OptP wrap;
build 140/140 is not evidence about semantic probes.
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
WIRE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T830000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-semantic-wire"
)
PREV = WIRE / "prev_optp_out_stable.py"
HOST_LOG = (
    WIRE
    / "captured/346c8c7smrxhp7j79prayicx74vmscgh/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
BUILD_LOG = (
    WIRE
    / "captured/346c8c7smrxhp7j79prayicx74vmscgh/stage2-logs/build/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PREV_SHA = LIVE_SHA
WIRED_SHA = (
    "a95fd399e69322fd4f0e85d2f937343697c645e515b6c27ffdb7b01e48209ee6"
)
WIRED = WIRE / "wired_optp_out_stable.py"
HOST_LOG_SHA = (
    "9bf3ccec8f8d8cc1590d7f4afa5c3d97778d83815297340115af4064f05e54eb"
)
BUILD_LOG_SHA = (
    "2d62970bb020a8d66b9d52fa19059d859ebd942b16e3e49a3e7955e1ac8ce52d"
)
NIX_LOG_SHA = (
    "453a6b82b105d1bb9c8c07680e71672fbd2f4efd2c09aea2ee15ab6b9f16cc8c"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalSyntaxHaskell2010FalsifiedWireTests(unittest.TestCase):
    def test_live_helper_restored(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(_sha256(PREV), PREV_SHA)
        self.assertNotIn(
            "is_cabal_library_make_haskell2010_optp_probe",
            LIVE.read_text(encoding="utf-8"),
        )

    def test_wired_snapshot_pinned(self) -> None:
        self.assertEqual(_sha256(WIRED), WIRED_SHA)
        self.assertEqual(_sha256(PREV), PREV_SHA)
        src = WIRED.read_text(encoding="utf-8")
        self.assertIn("is_cabal_library_make_haskell2010_optp_probe", src)

    def test_host_package_log_has_optp_error(self) -> None:
        self.assertEqual(_sha256(HOST_LOG), HOST_LOG_SHA)
        text = HOST_LOG.read_text(encoding="utf-8")
        self.assertIn("OptPOutStableError", text)
        self.assertIn("Building library for Cabal-syntax-3.17.0.0", text)
        self.assertNotIn("[  1 of 140]", text)

    def test_build_package_log_no_optp_not_probe_evidence(self) -> None:
        """740000Z FACT: build path is not OptP-wrapped; 140/140 is neutral."""
        self.assertEqual(_sha256(BUILD_LOG), BUILD_LOG_SHA)
        text = BUILD_LOG.read_text(encoding="utf-8")
        self.assertIn("[140 of 140]", text)
        self.assertIn("Installing library", text)
        self.assertNotIn("OptPOutStableError", text)
        self.assertEqual(text.count("OptPOutStableError"), 0)

    def test_measurements_falsifier_met(self) -> None:
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["falsifier_met"])
        self.assertTrue(m["helper_reverted"])
        self.assertTrue(m["cabal_syntax_stage2_build_completed"])
        self.assertFalse(m["stage2_build_uses_optp_wrap"])
        self.assertTrue(m["stage2_build_not_probe_evidence"])
        self.assertEqual(m["build_package_log_optp_lines"], 0)
        self.assertEqual(m["host_package_log_optp_lines"], 1)
        self.assertFalse(m["cabal_syntax_stage2_host_completed"])
        self.assertTrue(m["optp_error_at_host_configure"])
        self.assertEqual(m["live_helper_restored_sha256"], LIVE_SHA)
        self.assertEqual(m["wired_helper_sha256"], WIRED_SHA)
        self.assertEqual(m["host_package_log_sha256"], HOST_LOG_SHA)
        self.assertEqual(m["build_package_log_sha256"], BUILD_LOG_SHA)
        self.assertEqual(m["nix_build_log_sha256"], NIX_LOG_SHA)
        self.assertEqual(m["next_downstream_completed"], "stage2 host process-1.6.29.0 (lib)")
        self.assertEqual(m["build_path_fact_ref"], "740000Z")


if __name__ == "__main__":
    unittest.main()
