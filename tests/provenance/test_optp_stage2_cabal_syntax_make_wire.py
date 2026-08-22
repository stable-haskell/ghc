#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CABAL-SYNTAX-MAKE falsified wire tests (730000Z).

720000Z MAY: wired 9fab9f39 helper for one supervised NEW-drv; falsifier met
(host OptPOutStableError + host failure); helper reverted to de900dd4.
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
    "2026-08-22T730000Z-0020-p-det-optp-stage2-cabal-syntax-make-wire"
)
PREV = WIRE / "prev_optp_out_stable.py"
HOST_LOG = (
    WIRE
    / "captured/d3402mv6/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
BUILD_LOG = (
    WIRE
    / "captured/d3402mv6/stage2-logs/build/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PREV_SHA = LIVE_SHA
WIRED_SHA = (
    "9fab9f39a144e368af5ef27b2865007abf6a1c709a73fca2139020ae1341823a"
)
WIRED = WIRE / "wired_optp_out_stable.py"
HOST_LOG_SHA = (
    "9bf3ccec8f8d8cc1590d7f4afa5c3d97778d83815297340115af4064f05e54eb"
)
BUILD_LOG_SHA = (
    "8ebdae46097fb59e07f5b7dc5621126fd98e6a2697451c68dbbb0be56a3a738c"
)
NIX_LOG_SHA = (
    "b04b958511f465cf8528d080b25bc13aa9b3853569caf65fd21fe79b9a12ac39"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalSyntaxMakeFalsifiedWireTests(unittest.TestCase):
    def test_live_helper_restored(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(_sha256(PREV), PREV_SHA)
        self.assertNotIn("library_make_shadow_root", LIVE.read_text(encoding="utf-8"))

    def test_wired_snapshot_pinned(self) -> None:
        self.assertEqual(_sha256(WIRED), WIRED_SHA)
        self.assertEqual(_sha256(PREV), PREV_SHA)

    def test_host_package_log_has_optp_error(self) -> None:
        self.assertEqual(_sha256(HOST_LOG), HOST_LOG_SHA)
        text = HOST_LOG.read_text(encoding="utf-8")
        self.assertIn("OptPOutStableError", text)
        self.assertIn("Building library for Cabal-syntax-3.17.0.0", text)
        self.assertNotIn("[  1 of 140]", text)

    def test_build_package_log_completed_140(self) -> None:
        self.assertEqual(_sha256(BUILD_LOG), BUILD_LOG_SHA)
        text = BUILD_LOG.read_text(encoding="utf-8")
        self.assertIn("[140 of 140]", text)
        self.assertIn("Installing library", text)
        self.assertNotIn("OptPOutStableError", text)

    def test_measurements_falsifier_met(self) -> None:
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["falsifier_met"])
        self.assertTrue(m["helper_reverted"])
        self.assertTrue(m["cabal_syntax_stage2_build_completed"])
        self.assertFalse(m["cabal_syntax_stage2_host_completed"])
        self.assertTrue(m["optp_error_at_host_configure"])
        self.assertEqual(m["live_helper_restored_sha256"], LIVE_SHA)
        self.assertEqual(m["wired_helper_sha256"], WIRED_SHA)
        self.assertEqual(m["host_package_log_sha256"], HOST_LOG_SHA)
        self.assertEqual(m["build_package_log_sha256"], BUILD_LOG_SHA)
        self.assertEqual(m["nix_build_log_sha256"], NIX_LOG_SHA)


if __name__ == "__main__":
    unittest.main()
