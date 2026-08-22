#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-PATH-TRACE wire tests (790000Z).

780000Z MAY: one supervised path-trace capture build; enablement removed
post-capture. Pins restored live recipe, path-trace excerpts, rejection branch.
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
    "2026-08-23T790000Z-0020-p-det-optp-stage2-cabal-syntax-path-trace-wire"
)
CAPTURE = WIRE / "captured/cabal-syntax-optp-path-trace-capture.txt"
PKG_LOG = (
    WIRE
    / "captured/12kacb1jhz22hd2al6ja2mrlwghlh5il/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_FLAKE_SHA = "da4f6fc3a797ef47bb9794912830adf201d9d2dbbca3ebc6b1193ddb74d077b2"
LIVE_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
CAPTURE_FILE_SHA = (
    "42d1c79f391f94fe001b51ff6f5fcf4f77abbfe836131fcba162e11f8dc01efb"
)
MATERIALIZE_LINE_SHA = (
    "ad83f881327e4bc6d00653706da65a6d23e554afd4a548f68023fd2186b0f266"
)
REJECT_LINE_SHA = (
    "88938b3f393af6a78fee0cdc3b83515c52d3367172ae138647447e80ef98d78d"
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
    "00cf9b7e79736ca45ddfd92dfa89c6426d50d5e829061cf059c02e06a6d4e3ab"
)
PKG_LOG_SHA = (
    "bcb76eda784573a6ee278e398aea61e6bf33a58fd71d81e30969a9207494c3fc"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalSyntaxPathTraceWirePinTests(unittest.TestCase):
    def test_live_recipe_restored(self) -> None:
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(FLAKE), LIVE_FLAKE_SHA)
        self.assertEqual(_sha256(LIVE_HELPER), LIVE_HELPER_SHA)
        self.assertNotIn("optpCaptureBuild", LIVE_NIX.read_text(encoding="utf-8"))
        self.assertNotIn("native-ghc-capture", FLAKE.read_text(encoding="utf-8"))
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE_PATH_TRACE", LIVE_HELPER.read_text(encoding="utf-8"))

    def test_path_trace_excerpt_pinned(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        self.assertEqual(_sha256(CAPTURE), CAPTURE_FILE_SHA)
        trace = [ln for ln in text.splitlines() if ln.startswith("OptPPathTrace")]
        self.assertEqual(len(trace), 2)
        self.assertTrue(all("ord=1" in ln for ln in trace))
        mat = [ln for ln in trace if "evt=materialize" in ln][0]
        rej = [ln for ln in trace if "evt=reject" in ln][0]
        self.assertEqual(hashlib.sha256(mat.encode()).hexdigest(), MATERIALIZE_LINE_SHA)
        self.assertEqual(hashlib.sha256(rej.encode()).hexdigest(), REJECT_LINE_SHA)
        self.assertIn("branch=dest_root_not_writable", rej)
        self.assertIn("role=materialize_one", rej)
        self.assertIn("topo_h=83e4d9838257af90", rej)
        self.assertIn("w_ok=0", rej)

    def test_v2_capture_lines_present(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        self.assertIn("OptPCaptureExc v1 err=other msg=source dir is not writable", text)
        self.assertIn("OptPArgvCapture v2 modes=--make leftover=140 rsp=1 n=215 err=other", text)
        self.assertIn("OptPRspCapture v1 leftover=140 n=215", text)
        exc = [ln for ln in text.splitlines() if ln.startswith("OptPCaptureExc")][0]
        v2 = [ln for ln in text.splitlines() if ln.startswith("OptPArgvCapture v2")][0]
        rsp = [ln for ln in text.splitlines() if ln.startswith("OptPRspCapture")][0]
        self.assertEqual(hashlib.sha256(exc.encode()).hexdigest(), EXC_LINE_SHA)
        self.assertEqual(hashlib.sha256(v2.encode()).hexdigest(), V2_LINE_SHA)
        self.assertEqual(hashlib.sha256(rsp.encode()).hexdigest(), RSP_LINE_SHA)

    def test_package_log_has_trace_parent_log_does_not(self) -> None:
        pkg = PKG_LOG.read_text(encoding="utf-8")
        parent = (WIRE / "nix-build.log").read_text(encoding="utf-8")
        self.assertEqual(_sha256(PKG_LOG), PKG_LOG_SHA)
        self.assertIn("OptPPathTrace", pkg)
        self.assertNotIn("OptPPathTrace", parent)
        self.assertNotIn("OptPCaptureExc", parent)
        self.assertEqual(_sha256(WIRE / "nix-build.log"), NIX_LOG_SHA)

    def test_no_library_make_shadow_trace(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        self.assertNotIn("no_writable_candidate", text)
        self.assertNotIn("evt=cwd_role", text)
        self.assertNotIn("evt=selected", text)

    def test_measurements_pinned(self) -> None:
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["rejection_branch"], "dest_root_not_writable")
        self.assertEqual(m["rejection_role"], "materialize_one")
        self.assertEqual(m["rejection_topo_h"], "83e4d9838257af90")
        self.assertFalse(m["library_make_shadow_trace_present"])
        self.assertEqual(m["optp_path_trace_line_count"], 2)
        self.assertEqual(m["reject_line_sha256"], REJECT_LINE_SHA)
        self.assertEqual(m["live_nix_restored_sha256"], LIVE_NIX_SHA)


if __name__ == "__main__":
    unittest.main()
