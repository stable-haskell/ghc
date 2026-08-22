#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CABAL-SYNTAX capture wire tests (660000Z).

650000Z MAY: one supervised capture build; enablement removed post-capture.
Pins restored live recipe, capture excerpt, and package-log routing.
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
    "2026-08-22T660000Z-0020-p-det-optp-stage2-cabal-syntax-capture-wire"
)
CAPTURE = WIRE / "captured/cabal-syntax-optp-argv-capture.txt"
PKG_LOG = (
    WIRE
    / "captured/bql5hykw/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_FLAKE_SHA = "da4f6fc3a797ef47bb9794912830adf201d9d2dbbca3ebc6b1193ddb74d077b2"
LIVE_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
CAPTURE_FILE_SHA = (
    "aead648743988e9c59f7d3934b407957db1fe895268a76c9674855aafbd76ca4"
)
CAPTURE_LINE_SHA = (
    "646654abf1a09a4426d3c34397446e019d95be36e0a06ab5d45194fad85f4d71"
)
NIX_LOG_SHA = (
    "6b05bc5da697f642d915a088f0591e7430d88ad7c604991d7d56fe799eb92cef"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalSyntaxCaptureWirePinTests(unittest.TestCase):
    def test_live_recipe_restored(self) -> None:
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(FLAKE), LIVE_FLAKE_SHA)
        self.assertEqual(_sha256(LIVE_HELPER), LIVE_HELPER_SHA)
        self.assertNotIn("optpCaptureBuild", LIVE_NIX.read_text(encoding="utf-8"))
        self.assertNotIn("native-ghc-capture", FLAKE.read_text(encoding="utf-8"))

    def test_capture_excerpt_pinned(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        self.assertEqual(_sha256(CAPTURE), CAPTURE_FILE_SHA)
        self.assertIn("OptPOutStableError", text)
        self.assertIn("modes=--make leftover=140 rsp=1 n=40 err=other", text)
        line = [ln for ln in text.splitlines() if ln.startswith("OptPArgvCapture")][0]
        self.assertEqual(hashlib.sha256(line.encode()).hexdigest(), CAPTURE_LINE_SHA)

    def test_package_log_has_capture_parent_log_does_not(self) -> None:
        pkg = PKG_LOG.read_text(encoding="utf-8")
        parent = (WIRE / "nix-build.log").read_text(encoding="utf-8")
        self.assertIn("OptPArgvCapture", pkg)
        self.assertIn("OptPOutStableError", pkg)
        self.assertNotIn("OptPArgvCapture", parent)
        self.assertNotIn("OptPOutStableError", parent)
        self.assertEqual(_sha256(WIRE / "nix-build.log"), NIX_LOG_SHA)

    def test_measurements_pinned(self) -> None:
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["optp_argv_capture_in_package_log"])
        self.assertFalse(m["optp_argv_capture_in_parent_log"])
        self.assertTrue(m["base_completed"])
        self.assertTrue(m["distinct_from_base_install_abi_hash"])
        self.assertEqual(m["capture_line_sha256"], CAPTURE_LINE_SHA)
        self.assertEqual(m["live_nix_restored_sha256"], LIVE_NIX_SHA)


if __name__ == "__main__":
    unittest.main()
