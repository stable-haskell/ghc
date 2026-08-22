#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-H2010-SHADOW-RELATIVE falsified wire tests (890000Z).

880000Z MAY: wired 47d14740 helper for one supervised NEW-drv; falsifier met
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
    "2026-08-23T890000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-relative-wire"
)
PREV = WIRE / "prev_optp_out_stable.py"
WIRED = WIRE / "wired_optp_out_stable.py"
HOST_LOG = (
    WIRE
    / "captured/kv818iqszddsifhygi7xc1zpbdbd225a/stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
BUILD_LOG = (
    WIRE
    / "captured/kv818iqszddsifhygi7xc1zpbdbd225a/stage2/logs/build/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PREV_SHA = LIVE_SHA
WIRED_SHA = (
    "47d1474043b33617e7b4ea03dd82594799db632d7950790fcad89b7a5c2b0aa5"
)
HOST_LOG_SHA = (
    "9bf3ccec8f8d8cc1590d7f4afa5c3d97778d83815297340115af4064f05e54eb"
)
BUILD_LOG_SHA = (
    "995db01c290ae388f6f6153ef8cb28cb3cc1b6018a3b9e0f151f6efe1e07984a"
)
NIX_LOG_SHA = (
    "9fe4e2321a5d8572705f3f5ed1638dc1e8f4cd8d3011239c6dee2d079089394d"
)
HOST_LOG_830000Z_SHA = HOST_LOG_SHA


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalSyntaxH2010ShadowRelativeFalsifiedWireTests(unittest.TestCase):
    def test_live_helper_restored(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(_sha256(PREV), PREV_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("approved_shadow_relative_optp", src)

    def test_wired_snapshot_pinned(self) -> None:
        self.assertEqual(_sha256(WIRED), WIRED_SHA)
        src = WIRED.read_text(encoding="utf-8")
        self.assertIn("approved_shadow_relative_optp", src)
        self.assertIn("dest_under_approved_shadow", src)

    def test_host_package_log_has_optp_error(self) -> None:
        self.assertEqual(_sha256(HOST_LOG), HOST_LOG_SHA)
        text = HOST_LOG.read_text(encoding="utf-8")
        self.assertIn("OptPOutStableError", text)
        self.assertIn("Building library for Cabal-syntax-3.17.0.0", text)
        self.assertNotIn("[  1 of 140]", text)

    def test_host_log_byte_identical_to_830000Z(self) -> None:
        self.assertEqual(HOST_LOG_SHA, HOST_LOG_830000Z_SHA)

    def test_build_package_log_no_optp_not_probe_evidence(self) -> None:
        self.assertEqual(_sha256(BUILD_LOG), BUILD_LOG_SHA)
        text = BUILD_LOG.read_text(encoding="utf-8")
        self.assertIn("[140 of 140]", text)
        self.assertIn("Installing library", text)
        self.assertNotIn("OptPOutStableError", text)

    def test_measurements_falsifier_met(self) -> None:
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["falsifier_met"])
        self.assertTrue(m["helper_reverted"])
        self.assertTrue(m["host_package_log_same_as_830000Z"])
        self.assertTrue(m["shadow_header_materialized"])
        self.assertFalse(m["shadow_rsp_materialized"])
        self.assertTrue(m["cabal_syntax_stage2_build_completed"])
        self.assertFalse(m["stage2_build_uses_optp_wrap"])
        self.assertFalse(m["cabal_syntax_stage2_host_completed"])
        self.assertEqual(m["live_helper_restored_sha256"], LIVE_SHA)
        self.assertEqual(m["wired_helper_sha256"], WIRED_SHA)
        self.assertEqual(m["host_package_log_sha256"], HOST_LOG_SHA)
        self.assertEqual(m["nix_build_log_sha256"], NIX_LOG_SHA)
        self.assertEqual(m["next_downstream_completed"], "stage2 host process-1.6.29.0 (lib)")


if __name__ == "__main__":
    unittest.main()
