#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-BASE capture proposal tests (fail-first on live).

After MAKE wire partial success (470000Z): hp2ps/unlit complete; base-4.22.0.0
bare OptPOutStableError. Proposed re-enablement from 420000Z for one base argv
capture build. Not wired. Not MAKE probe generalization.
"""
from __future__ import annotations

import hashlib
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE_NIX = ROOT / "nix/native-ghc.nix"
FLAKE = ROOT / "flake.nix"
LIVE_HELPER = ROOT / "nix/optp_out_stable.py"
WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T470000Z-0020-p-det-optp-stage2-make-semantic-wire"
)
BASE_EV = ROOT / (
    "oracle/0001/evidence/2026-08-22T480000Z-0020-p-det-optp-stage2-base-capture-proposal"
)
BASE_WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T500000Z-0020-p-det-optp-stage2-base-capture-wire"
)
ENABLE_EV = ROOT / (
    "oracle/0001/evidence/2026-08-22T420000Z-0020-p-det-optp-stage2-capture-enablement"
)
PROPOSED_NIX = ENABLE_EV / "proposed_native_ghc.nix"
FLAKE_FRAGMENT = ENABLE_EV / "proposed_flake_packages.fragment"
HP2PS_LOG = WIRE / "captured/0c76rq9/stage2-cabal-logs/hp2ps-0.1-hp2ps.log"
UNLIT_LOG = WIRE / "captured/0c76rq9/stage2-cabal-logs/unlit-0.1-unlit.log"
BASE_LOG = WIRE / "captured/0c76rq9/stage2-cabal-logs/base-4.22.0.0.log"
PROPOSAL_PARENT_HELPER_SHA = (
    "8c4fb4f12fa98b1359576fc93ad782436376ae9cf5786a1954d9753f91376f84"
)
CURRENT_LIVE_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
# 2026-09-02T073000Z TEST-REPAIR: CURRENT_LIVE_HELPER_SHA and LIVE_NIX_SHA pin
# nix/optp_out_stable.py and nix/native-ghc.nix as they stood at specific past
# commits (1bc406a and cb13b8d respectively); both live files have since moved
# forward through legitimate revisions. Re-anchored to immutable frozen copies
# of those exact commits instead of the live, ever-moving files. See
# oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/TEST-REPAIR.md.
LIVE_HELPER_AT_1BC406A = ROOT / (
    "oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/"
    "frozen-snapshots/optp_out_stable_at_1bc406a.py"
)
LIVE_NIX_AT_CB13B8D = ROOT / (
    "oracle/0001/evidence/2026-09-02T073000Z-0020-host-link-order-serial-jobs/"
    "frozen-snapshots/native_ghc_at_cb13b8d.nix"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
PROPOSED_NIX_SHA = (
    "e9e2ad48070fbc9a142735c071244a69b935842b6f67ad5c4e0c660867d6e958"
)
HP2PS_LOG_SHA = (
    "c314f4c16f5f3d1332e74eca1b8cd6358d6d454ce0281c4620ea33aca730f54d"
)
UNLIT_LOG_SHA = (
    "4f2389cca794fda297a62b02974d54cf853acad0b419f1a19f3783e632b43f61"
)
BASE_LOG_SHA = (
    "6500007a74f17237d166ea02388ee38eca4f1aa1ba7d5f6dcc561a21b752079f"
)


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


class BaseCaptureProposalPinTests(unittest.TestCase):
    def test_pins(self) -> None:
        # Re-anchored (2026-09-02T073000Z TEST-REPAIR): were
        # assertEqual(_sha256(LIVE_HELPER), CURRENT_LIVE_HELPER_SHA) and
        # assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA) against the live,
        # ever-moving files.
        self.assertEqual(_sha256(LIVE_HELPER_AT_1BC406A), CURRENT_LIVE_HELPER_SHA)
        self.assertNotEqual(_sha256(LIVE_HELPER), PROPOSAL_PARENT_HELPER_SHA)
        self.assertEqual(_sha256(LIVE_NIX_AT_CB13B8D), LIVE_NIX_SHA)
        self.assertEqual(_sha256(PROPOSED_NIX), PROPOSED_NIX_SHA)
        self.assertEqual(_sha256(HP2PS_LOG), HP2PS_LOG_SHA)
        self.assertEqual(_sha256(UNLIT_LOG), UNLIT_LOG_SHA)
        self.assertEqual(_sha256(BASE_LOG), BASE_LOG_SHA)
        self.assertIn("is_cabal_make_optp_probe", LIVE_HELPER.read_text(encoding="utf-8"))


class BaseCaptureFailFirstLiveTests(unittest.TestCase):
    def test_live_no_capture_enablement_after_capture(self) -> None:
        # Re-anchored (2026-09-02T073000Z TEST-REPAIR): was
        # assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA). The genuine ongoing
        # invariant -- current native-ghc.nix/flake.nix never re-introduce
        # capture enablement -- stays checked against the real live files below.
        self.assertEqual(_sha256(LIVE_NIX_AT_CB13B8D), LIVE_NIX_SHA)
        text = LIVE_NIX.read_text(encoding="utf-8")
        self.assertNotIn("optpCaptureBuild", text)
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE", text)
        flake = FLAKE.read_text(encoding="utf-8")
        self.assertNotIn("native-ghc-capture", flake)
        self.assertNotIn("optpCaptureBuild", native_ghc_call_block(flake))


class BaseCapturePreservedLogTests(unittest.TestCase):
    def test_hp2ps_unlit_succeeded(self) -> None:
        hp2ps = HP2PS_LOG.read_text(encoding="utf-8")
        unlit = UNLIT_LOG.read_text(encoding="utf-8")
        self.assertIn("Configuring executable", hp2ps)
        self.assertIn("Installing executable hp2ps", hp2ps)
        self.assertNotIn("OptPOutStableError", hp2ps)
        self.assertIn("Configuring executable", unlit)
        self.assertIn("Installing executable unlit", unlit)
        self.assertNotIn("OptPOutStableError", unlit)

    def test_base_bare_optp_error(self) -> None:
        base = BASE_LOG.read_text(encoding="utf-8")
        self.assertIn("Configuring library for base-4.22.0.0", base)
        self.assertIn("OptPOutStableError", base)
        self.assertNotIn("OptPArgvCapture", base)

    def test_measurements_match_logs(self) -> None:
        import json

        m = json.loads((BASE_EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["hp2ps_log_sha256"], HP2PS_LOG_SHA)
        self.assertEqual(m["base_log_sha256"], BASE_LOG_SHA)


class BaseCaptureExtractedTests(unittest.TestCase):
    def test_base_capture_line_recovered(self) -> None:
        cap = BASE_WIRE / "captured/base-optp-argv-capture.txt"
        base_log = BASE_WIRE / "captured/fn83yaj/stage2-cabal-logs/base-4.22.0.0.log"
        self.assertTrue(cap.is_file())
        self.assertTrue(base_log.is_file())
        text = cap.read_text(encoding="utf-8")
        self.assertIn("OptPArgvCapture v1", text)
        self.assertIn("modes=--make leftover=241", text)
        self.assertIn("rsp=1", text)
        self.assertIn("err=missing-source", text)
        self.assertNotIn("err=no-primary-source", text)
        self.assertIn(text.strip(), base_log.read_text(encoding="utf-8"))


class BaseCaptureProposedEnablementTests(unittest.TestCase):
    def test_proposed_nix_exports_capture_when_true(self) -> None:
        text = PROPOSED_NIX.read_text(encoding="utf-8")
        self.assertIn("optpCaptureBuild ? false", text)
        self.assertIn("GHC_JVM_OPTP_CAPTURE=1", text)
        self.assertIn("optpCaptureEnv", text)

    def test_flake_fragment_scoped_to_capture_output(self) -> None:
        frag = FLAKE_FRAGMENT.read_text(encoding="utf-8")
        self.assertIn("native-ghc-capture", frag)
        self.assertIn("optpCaptureBuild = true", frag)
        self.assertNotIn("native-ghc =", frag)

    def test_proposal_rejects_make_generalization(self) -> None:
        prop = (BASE_EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("must **not** be\ngeneralized", prop.replace("\r\n", "\n"))
        self.assertIn("fresh", prop.lower())


if __name__ == "__main__":
    unittest.main()
