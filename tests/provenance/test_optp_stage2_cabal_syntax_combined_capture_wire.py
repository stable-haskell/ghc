#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CABAL-SYNTAX combined capture wire tests (760000Z).

750000Z MAY: one supervised combined capture build; enablement removed
post-capture. Pins restored live recipe, combined capture excerpts, and
package-log routing.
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
    "2026-08-23T760000Z-0020-p-det-optp-stage2-cabal-syntax-combined-capture-wire"
)
CAPTURE = WIRE / "captured/cabal-syntax-optp-combined-capture.txt"
PKG_LOG = (
    WIRE
    / "captured/d4x8nwk17ln3zsn4ymivfgxbmc7y5nrx/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_FLAKE_SHA = "da4f6fc3a797ef47bb9794912830adf201d9d2dbbca3ebc6b1193ddb74d077b2"
LIVE_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
CAPTURE_FILE_SHA = (
    "9c10ce3cae99030a9d04ad3ab792c84ed884bc2252c284bf7400f886149359e5"
)
STABLE_LINE_SHA = (
    "2bb76ce992f67c0d860691d5dbaaee4e80d9d5e093704f88633ebbe660f6fd9d"
)
V1_LINE_SHA = (
    "646654abf1a09a4426d3c34397446e019d95be36e0a06ab5d45194fad85f4d71"
)
EXC_LINE_SHA = (
    "6d9da8dca7a52fc391072c1d1025e6265909a2bf09ce2154e38374f25fa70ce9"
)
V2_LINE_SHA = (
    "46e574671bb4591d1ab082c9e1a086bf4a3481d2c2330e6a75d6feeb0ee75e91"
)
RSP_LINE_SHA = (
    "2dd3610cac724413e228fd797ffa46f467e9fef59a430bc9614483ed978b212d"
)
NIX_LOG_SHA = (
    "6ea70b9710a4632bee8d200d52f059a8a7c8343e312f139dedd6c91150a9aa5e"
)
PKG_LOG_SHA = (
    "53bb69a0bd22950e1986ca44375e865f3116e71d0bd570456908388cea304568"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalSyntaxCombinedCaptureWirePinTests(unittest.TestCase):
    def test_live_recipe_restored(self) -> None:
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(FLAKE), LIVE_FLAKE_SHA)
        self.assertEqual(_sha256(LIVE_HELPER), LIVE_HELPER_SHA)
        self.assertNotIn("optpCaptureBuild", LIVE_NIX.read_text(encoding="utf-8"))
        self.assertNotIn("native-ghc-capture", FLAKE.read_text(encoding="utf-8"))
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE_V2", LIVE_HELPER.read_text(encoding="utf-8"))

    def test_combined_capture_excerpt_pinned(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        self.assertEqual(_sha256(CAPTURE), CAPTURE_FILE_SHA)
        lines = text.splitlines()
        self.assertEqual(lines[0], "OptPOutStableError")
        self.assertIn("OptPCaptureExc v1 err=other msg=source dir is not writable", text)
        self.assertIn("OptPArgvCapture v2 modes=--make leftover=140 rsp=1 n=215 err=other", text)
        self.assertIn("OptPRspCapture v1 leftover=140 n=215", text)
        stable = lines[0]
        v1 = [ln for ln in lines if ln.startswith("OptPArgvCapture v1")][0]
        exc = [ln for ln in lines if ln.startswith("OptPCaptureExc")][0]
        v2 = [ln for ln in lines if ln.startswith("OptPArgvCapture v2")][0]
        rsp = [ln for ln in lines if ln.startswith("OptPRspCapture")][0]
        self.assertEqual(hashlib.sha256(stable.encode()).hexdigest(), STABLE_LINE_SHA)
        self.assertEqual(hashlib.sha256(v1.encode()).hexdigest(), V1_LINE_SHA)
        self.assertEqual(hashlib.sha256(exc.encode()).hexdigest(), EXC_LINE_SHA)
        self.assertEqual(hashlib.sha256(v2.encode()).hexdigest(), V2_LINE_SHA)
        self.assertEqual(hashlib.sha256(rsp.encode()).hexdigest(), RSP_LINE_SHA)

    def test_package_log_has_combined_capture_parent_log_does_not(self) -> None:
        pkg = PKG_LOG.read_text(encoding="utf-8")
        parent = (WIRE / "nix-build.log").read_text(encoding="utf-8")
        self.assertEqual(_sha256(PKG_LOG), PKG_LOG_SHA)
        self.assertIn("OptPOutStableError", pkg)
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
        self.assertEqual(m["optp_invocation_count"], 1)
        self.assertEqual(m["exc_line_sha256"], EXC_LINE_SHA)
        self.assertEqual(m["v2_line_sha256"], V2_LINE_SHA)
        self.assertEqual(m["rsp_line_sha256"], RSP_LINE_SHA)
        self.assertEqual(m["live_nix_restored_sha256"], LIVE_NIX_SHA)
        self.assertEqual(m["wired_helper_sha256"], _sha256(WIRE / "wired_optp_out_stable.py"))


if __name__ == "__main__":
    unittest.main()
