#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CAPTURE-ENABLEMENT: temporary sandbox env injection.

Base capture wire (500000Z): enablement removed after capture record. Helper
40d54cf3 remains env-gated only when optpCaptureBuild is wired.
"""
from __future__ import annotations

import hashlib
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE_NIX = ROOT / "nix/native-ghc.nix"
FLAKE = ROOT / "flake.nix"
EV = ROOT / (
    "oracle/0001/evidence/2026-08-22T420000Z-0020-p-det-optp-stage2-capture-enablement"
)
WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T500000Z-0020-p-det-optp-stage2-base-capture-wire"
)
PROPOSED_NIX = EV / "proposed_native_ghc.nix"
PREV_NIX = WIRE / "prev_native_ghc.nix"
WIRED_NIX = WIRE / "wired_native_ghc.nix"
FLAKE_FRAGMENT = EV / "proposed_flake_packages.fragment"
PREV_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
WIRED_NIX_SHA = (
    "e9e2ad48070fbc9a142735c071244a69b935842b6f67ad5c4e0c660867d6e958"
)
PROPOSED_NIX_SHA = WIRED_NIX_SHA


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def native_ghc_call_block(flake: str) -> str:
    match = re.search(
        r"native-ghc = pkgs\.callPackage \./nix/native-ghc\.nix \{.*?\n          \};",
        flake,
        re.S,
    )
    if not match:
        raise AssertionError("native-ghc callPackage block not found")
    return match.group(0)


class CaptureEnablementLiveTests(unittest.TestCase):
    def test_live_no_capture_enablement_after_base_capture(self) -> None:
        self.assertEqual(_sha256(LIVE_NIX), PREV_NIX_SHA)
        text = LIVE_NIX.read_text(encoding="utf-8")
        self.assertNotIn("optpCaptureBuild", text)
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE", text)

    def test_live_flake_has_no_native_ghc_capture(self) -> None:
        flake = FLAKE.read_text(encoding="utf-8")
        self.assertNotIn("native-ghc-capture", flake)
        block = native_ghc_call_block(flake)
        self.assertNotIn("optpCaptureBuild", block)
        self.assertNotIn("optpCaptureBuild = true", flake)


class CaptureEnablementEvidenceTests(unittest.TestCase):
    def test_wired_snapshot_matches_proposed(self) -> None:
        self.assertTrue(WIRED_NIX.is_file())
        self.assertTrue(PREV_NIX.is_file())
        self.assertEqual(_sha256(WIRED_NIX), WIRED_NIX_SHA)
        self.assertEqual(_sha256(PROPOSED_NIX), PROPOSED_NIX_SHA)
        self.assertEqual(_sha256(PREV_NIX), PREV_NIX_SHA)

    def test_prior_hp2ps_capture_log_preserved(self) -> None:
        prior = ROOT / (
            "oracle/0001/evidence/2026-08-22T440000Z-0020-p-det-optp-stage2-capture-enablement-wire"
            "/captured/stage2-cabal-logs/hp2ps-0.1-hp2ps.log"
        )
        self.assertTrue(prior.is_file())
        text = prior.read_text(encoding="utf-8")
        self.assertIn("OptPArgvCapture v1", text)
        self.assertIn("modes=--make", text)

    def test_proposal_flake_fragment_scoped(self) -> None:
        frag = FLAKE_FRAGMENT.read_text(encoding="utf-8")
        self.assertIn("native-ghc-capture", frag)
        self.assertIn("optpCaptureBuild = true", frag)


if __name__ == "__main__":
    unittest.main()
