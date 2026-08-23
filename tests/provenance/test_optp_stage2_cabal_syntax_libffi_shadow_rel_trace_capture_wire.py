#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP libffi shadow-rel trace capture wire tests (100000Z).

990000Z MAY: one supervised capture; live restored post-capture.
Pins OptPShadowRelTrace falsifier on stage2 host libffi no_out_optp class.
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
    "2026-08-23T100000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-shadow-rel-trace-capture-wire"
)
CAPTURE = WIRE / "captured/libffi-clib-stage2-host-optp-capture.txt"
PKG_LOG = (
    WIRE
    / "captured/4jzinf6sip7nyywmfx3j96v5rpbc197v-ghc-jvm-native-oracle-9.14/"
    "stage2/logs/host/aarch64-apple-darwin/"
    "libffi-clib-3.5.2-5b7136032210c6a6043f23c131f562aec81019d6d7a720d6a992c62205c9977d"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_FLAKE_SHA = "da4f6fc3a797ef47bb9794912830adf201d9d2dbbca3ebc6b1193ddb74d077b2"
LIVE_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
WIRED_HELPER_SHA = (
    "ef999da9f0f43357a543c422ebb0ccb8416e6556a6bd31931e59295ccaa40d8c"
)
CAPTURE_FILE_SHA = (
    "42549c4cfd78cef0505713054d0c2a21f3de0a34f350997dc618ab400b690e23"
)
ENTER_LINE_SHA = (
    "31cbfb000dcec9964f3685b5e2d3c1c64a56e205418514a5b374c149149daaeb"
)
BRANCH_LINE_SHA = (
    "fec79dd24adf68754d6ef2a3407be3830ab7a3c09443404da6d5838fef890e75"
)
EXC_LINE_SHA = (
    "beee8a52ed7eacb52022d89ec56d6fe49d582e8f5707e73755433e3b82e921ba"
)
V2_LINE_SHA = (
    "fb4a326809dab9eca6facfabddc5fd4ae666482eedb4d2a67a7c7f14d66bc1c8"
)
RSP_LINE_SHA = (
    "d988af130fd8a68439f4881c70f4ffb8a04541a0315fa74792b937ef04df1782"
)
ERROR_LINE_SHA = (
    "c4f46f2a013ef3f6d126571327941fecef2251740f38c8c9d7cf9fe2e7cb931d"
)
PKG_LOG_SHA = (
    "9366dc639c6a592ec9ebacaa22a775ae55c9bffba2c6de714741f64f91a43f8c"
)
NIX_LOG_SHA = (
    "2df8c431333d8bd06f49b4d78f93e074f8089db65dbca6412955435183a7251f"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _line_sha(line: str) -> str:
    return hashlib.sha256(line.encode("utf-8")).hexdigest()


class LibffiShadowRelCaptureWireTests(unittest.TestCase):
    def test_live_recipe_restored(self) -> None:
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(FLAKE), LIVE_FLAKE_SHA)
        self.assertEqual(_sha256(LIVE_HELPER), LIVE_HELPER_SHA)
        self.assertNotIn("optpCaptureBuild", LIVE_NIX.read_text(encoding="utf-8"))
        self.assertNotIn("native-ghc-capture-libffi", FLAKE.read_text(encoding="utf-8"))
        self.assertNotIn(
            "OptPShadowRelTrace",
            LIVE_HELPER.read_text(encoding="utf-8"),
        )

    def test_wired_helper_snapshot_pinned(self) -> None:
        self.assertEqual(_sha256(WIRE / "wired_optp_out_stable.py"), WIRED_HELPER_SHA)

    def test_shadow_rel_trace_falsifier_pinned(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        self.assertEqual(_sha256(CAPTURE), CAPTURE_FILE_SHA)
        lines = [ln for ln in text.splitlines() if ln.strip()]
        self.assertEqual(len(lines), 8)
        self.assertEqual(_line_sha(lines[0]), V2_LINE_SHA)
        self.assertEqual(_line_sha(lines[1]), RSP_LINE_SHA)
        self.assertEqual(_line_sha(lines[2]), EXC_LINE_SHA)
        self.assertIn(
            "site=ghc_argv_after_transform_rsp gate=dest_not_under_approved_shadow",
            lines[3],
        )
        self.assertIn("source_dirs_n=0 branch=no_out_optp", lines[3])
        self.assertIn(
            "site=approved_shadow_relative_optp gate=dest_not_under_approved_shadow",
            lines[4],
        )
        self.assertEqual(_line_sha(lines[5]), ENTER_LINE_SHA)
        self.assertEqual(_line_sha(lines[6]), BRANCH_LINE_SHA)
        self.assertEqual(_line_sha(lines[7]), ERROR_LINE_SHA)

    def test_distinct_no_out_optp_not_h2010(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        self.assertIn("phase=branch name=no_out_optp order=0", text)
        self.assertIn("modes=-c", text)
        self.assertIn("n=27", text)
        self.assertNotIn("h2010_probe=", text)
        self.assertNotIn("OptPH2010ProbeTrace", text)
        self.assertIn("shadow relative path escapes cwd", text)

    def test_stage2_cabal_syntax_log_absent(self) -> None:
        stage2_host = (
            WIRE
            / "captured/4jzinf6sip7nyywmfx3j96v5rpbc197v-ghc-jvm-native-oracle-9.14/"
            "stage2/logs/host/aarch64-apple-darwin"
        )
        self.assertFalse(any(stage2_host.glob("Cabal-syntax*")))

    def test_package_log_pinned(self) -> None:
        self.assertEqual(_sha256(PKG_LOG), PKG_LOG_SHA)
        text = PKG_LOG.read_text(encoding="utf-8")
        self.assertIn("OptPShadowRelTrace", text)
        self.assertIn("OptPLibffiTrace", text)
        self.assertIn("OptPOutStableError", text)

    def test_measurements_capture_complete(self) -> None:
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["capture_complete"])
        self.assertTrue(m["helper_reverted"])
        self.assertTrue(m["capture_enabled_removed"])
        self.assertFalse(m["h2010_stage2_host_cabal_syntax_reached"])
        self.assertTrue(m["shadow_rel_trace_falsifier_met"])
        self.assertEqual(m["branch_name"], "no_out_optp")
        self.assertEqual(m["shadow_rel_gate"], "dest_not_under_approved_shadow")
        self.assertEqual(m["source_dirs_n"], 0)
        self.assertEqual(m["wired_helper_sha256"], WIRED_HELPER_SHA)
        self.assertEqual(m["live_helper_restored_sha256"], LIVE_HELPER_SHA)
        self.assertEqual(m["nix_build_log_sha256"], NIX_LOG_SHA)
        self.assertEqual(m["capture_extract_sha256"], CAPTURE_FILE_SHA)


if __name__ == "__main__":
    unittest.main()
