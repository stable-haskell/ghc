#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CABAL-SYNTAX capture v2 wire tests (700000Z).

690000Z MAY: one supervised v2 capture build; enablement removed post-capture.
Pins restored live recipe, v2 capture excerpts, and package-log routing.
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE_NIX = ROOT / "nix/native-ghc.nix"
FLAKE = ROOT / "flake.nix"
LIVE_HELPER = ROOT / "nix/optp_out_stable.py"
WIRE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T700000Z-0020-p-det-optp-stage2-cabal-syntax-capture-v2-wire"
)
CAPTURE = WIRE / "captured/cabal-syntax-optp-capture-v2.txt"
PKG_LOG = (
    WIRE
    / "captured/5qbzcn4a/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_FLAKE_SHA = "da4f6fc3a797ef47bb9794912830adf201d9d2dbbca3ebc6b1193ddb74d077b2"
LIVE_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
CAPTURE_FILE_SHA = (
    "579cc1ba42528f24bac260f6627b244cec5add504b6d86f0100fe304b1716f96"
)
EXC_LINE_SHA = (
    "6d9da8dca7a52fc391072c1d1025e6265909a2bf09ce2154e38374f25fa70ce9"
)
V2_LINE_SHA = (
    "1eef93907970c42723a3df3feb1d3a4eed74a0aa07d28fcad3c642f61d8a90e4"
)
RSP_LINE_SHA = (
    "e1cd1183404df3491b583f3e360ef47dd0754b9151bcbaeb70963e13d14a43ce"
)
NIX_LOG_SHA = (
    "166088b9ebac0d9727af309dbfc45300eaa93629b65bded048ce8b889b97a5e6"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalSyntaxCaptureV2WirePinTests(unittest.TestCase):
    def test_live_recipe_restored(self) -> None:
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(FLAKE), LIVE_FLAKE_SHA)
        self.assertEqual(_sha256(LIVE_HELPER), LIVE_HELPER_SHA)
        self.assertNotIn("optpCaptureBuild", LIVE_NIX.read_text(encoding="utf-8"))
        self.assertNotIn("native-ghc-capture", FLAKE.read_text(encoding="utf-8"))
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE_V2", LIVE_HELPER.read_text(encoding="utf-8"))

    def test_v2_capture_excerpt_pinned(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        self.assertEqual(_sha256(CAPTURE), CAPTURE_FILE_SHA)
        self.assertIn("OptPCaptureExc v1 err=other msg=source dir is not writable", text)
        self.assertIn("OptPArgvCapture v2 modes=--make leftover=140 rsp=1 n=215 err=other", text)
        self.assertIn("OptPRspCapture v1 leftover=140 n=215", text)
        exc = [ln for ln in text.splitlines() if ln.startswith("OptPCaptureExc")][0]
        v2 = [ln for ln in text.splitlines() if ln.startswith("OptPArgvCapture v2")][0]
        rsp = [ln for ln in text.splitlines() if ln.startswith("OptPRspCapture")][0]
        self.assertEqual(hashlib.sha256(exc.encode()).hexdigest(), EXC_LINE_SHA)
        self.assertEqual(hashlib.sha256(v2.encode()).hexdigest(), V2_LINE_SHA)
        self.assertEqual(hashlib.sha256(rsp.encode()).hexdigest(), RSP_LINE_SHA)

    def test_package_log_has_v2_capture_parent_log_does_not(self) -> None:
        pkg = PKG_LOG.read_text(encoding="utf-8")
        parent = (WIRE / "nix-build.log").read_text(encoding="utf-8")
        self.assertIn("OptPCaptureExc", pkg)
        self.assertIn("OptPArgvCapture v2", pkg)
        self.assertIn("OptPRspCapture", pkg)
        self.assertNotIn("OptPCaptureExc", parent)
        self.assertNotIn("OptPArgvCapture v2", parent)
        self.assertNotIn("OptPRspCapture", parent)
        self.assertEqual(_sha256(WIRE / "nix-build.log"), NIX_LOG_SHA)

    def test_measurements_pinned(self) -> None:
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["optp_capture_in_package_log"])
        self.assertFalse(m["optp_capture_in_parent_log"])
        self.assertTrue(m["forensic_reconstruction_complete"])
        self.assertTrue(m["base_completed"])
        self.assertEqual(m["exc_line_sha256"], EXC_LINE_SHA)
        self.assertEqual(m["v2_line_sha256"], V2_LINE_SHA)
        self.assertEqual(m["rsp_line_sha256"], RSP_LINE_SHA)
        self.assertEqual(m["live_nix_restored_sha256"], LIVE_NIX_SHA)


if __name__ == "__main__":
    unittest.main()
