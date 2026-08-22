#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CAPTURE-ENABLEMENT: sandbox env injection.

Wired at 440000Z (430000Z MAY): optpCaptureBuild ? false on live nix;
.#native-ghc-capture sets optpCaptureBuild=true. Helper/wrapper unchanged.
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
    "oracle/0001/evidence/2026-08-22T440000Z-0020-p-det-optp-stage2-capture-enablement-wire"
)
PROPOSED_NIX = EV / "proposed_native_ghc.nix"
PREV_NIX = WIRE / "prev_native_ghc.nix"
FLAKE_FRAGMENT = EV / "proposed_flake_packages.fragment"
PREV_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_NIX_SHA = (
    "e9e2ad48070fbc9a142735c071244a69b935842b6f67ad5c4e0c660867d6e958"
)
PROPOSED_NIX_SHA = LIVE_NIX_SHA


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _build_phase(text: str) -> str:
    match = re.search(r"buildPhase = ''\n(.*?)  '';\n\n  installPhase", text, re.S)
    if not match:
        raise AssertionError("buildPhase block missing")
    return match.group(1)


def _cabal_heredoc(build_phase: str) -> str:
    match = re.search(
        r"cat > _build/cabal/bin/cabal <<EOF\n(.*?)    EOF",
        build_phase,
        re.S,
    )
    if not match:
        raise AssertionError("cabal heredoc missing")
    return match.group(1)


def native_ghc_call_block(flake: str) -> str:
    match = re.search(
        r"native-ghc = pkgs\.callPackage \./nix/native-ghc\.nix \{.*?\n          \};",
        flake,
        re.S,
    )
    if not match:
        raise AssertionError("native-ghc callPackage block not found")
    return match.group(0)


def native_ghc_capture_block(flake: str) -> str:
    match = re.search(
        r"native-ghc-capture = pkgs\.callPackage \./nix/native-ghc\.nix \{.*?\n          \};",
        flake,
        re.S,
    )
    if not match:
        raise AssertionError("native-ghc-capture callPackage block not found")
    return match.group(0)


class CaptureEnablementWiredPinTests(unittest.TestCase):
    def test_live_matches_proposed_and_prev_preserved(self) -> None:
        self.assertTrue(PREV_NIX.is_file())
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(PROPOSED_NIX), PROPOSED_NIX_SHA)
        self.assertEqual(_sha256(PREV_NIX), PREV_NIX_SHA)

    def test_live_has_optp_capture_param_default_off(self) -> None:
        text = LIVE_NIX.read_text(encoding="utf-8")
        self.assertIn("optpCaptureBuild ? false", text)
        bp = _build_phase(text)
        self.assertIn("lib.optionalString optpCaptureBuild", bp)
        cabal = _cabal_heredoc(bp)
        self.assertIn("export GHC_JVM_OPTP_CAPTURE=${optpCaptureEnv}", cabal)

    def test_live_flake_has_capture_output_only_on_capture_block(self) -> None:
        flake = FLAKE.read_text(encoding="utf-8")
        self.assertIn("native-ghc-capture", flake)
        block = native_ghc_call_block(flake)
        cap = native_ghc_capture_block(flake)
        self.assertNotIn("optpCaptureBuild", block)
        self.assertIn("optpCaptureBuild = true", cap)

    def test_prev_had_no_capture(self) -> None:
        text = PREV_NIX.read_text(encoding="utf-8")
        self.assertNotIn("optpCaptureBuild", text)
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE", text)


class CaptureEnablementProposalTests(unittest.TestCase):
    def test_proposed_flake_fragment_scoped(self) -> None:
        frag = FLAKE_FRAGMENT.read_text(encoding="utf-8")
        self.assertIn("native-ghc-capture", frag)
        self.assertIn("optpCaptureBuild = true", frag)
        self.assertNotIn("native-ghc =", frag)

    def test_proposal_documents_removal_before_ac6(self) -> None:
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("Remove enablement", proposal)
        self.assertIn("native-ghc-capture", proposal)


if __name__ == "__main__":
    unittest.main()
