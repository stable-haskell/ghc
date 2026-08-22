#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-H2010 combined shadow-rsp @ abort wire tests (940000Z).

930000Z MAY: wired d1cc1226 helper for one supervised NEW-drv; wire success
criteria not met (stage2 libffi abort before stage2 host Cabal-syntax);
helper reverted to de900dd4.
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
    "2026-08-23T940000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-rsp-at-wire"
)
PREV = WIRE / "prev_optp_out_stable.py"
WIRED = WIRE / "wired_optp_out_stable.py"
OUT = "xcgj3blfvrmkwcqg4ra07ls7l45ihh1c-ghc-jvm-native-oracle-9.14"
STAGE1_HOST = (
    WIRE / f"captured/{OUT}/stage1/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
STAGE1_BUILD = (
    WIRE / f"captured/{OUT}/stage1/logs/build/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
STAGE2_LIBFFI = (
    WIRE
    / f"captured/{OUT}/stage2/logs/host/aarch64-apple-darwin/"
    "libffi-clib-3.5.2-5b7136032210c6a6043f23c131f562aec81019d6d7a720d6a992c62205c9977d"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PREV_SHA = LIVE_SHA
WIRED_SHA = (
    "d1cc1226efec139290ed60f189bde10869bbc18f0e2a75fb0339e79b73c8c2f4"
)
STAGE1_HOST_SHA = (
    "9f9f1e375b9d927ec2bb6efe748c637cbf791e1bd60410a76dc83f33e7ab117d"
)
STAGE1_BUILD_SHA = (
    "3069cfae47f8effff00c8a760e22b3596f6130d008fdd87d4a53d2c3e4347c87"
)
STAGE2_LIBFFI_SHA = (
    "dc57ef771163caf3c45cec14ec03f7fc739be088ef12577e38b9722110215c56"
)
NIX_LOG_SHA = (
    "30bec3d97c82acf9abc89dab83537ffdbd36803671cbb6d9be8505208eb8720a"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalSyntaxH2010ShadowRspAtAbortWireTests(unittest.TestCase):
    def test_live_helper_restored(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(_sha256(PREV), PREV_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("approved_shadow_relative_at_token", src)

    def test_wired_snapshot_pinned(self) -> None:
        self.assertEqual(_sha256(WIRED), WIRED_SHA)
        src = WIRED.read_text(encoding="utf-8")
        self.assertIn("approved_shadow_relative_at_token", src)
        self.assertIn("assert_no_foreign_rsp_forward", src)
        self.assertIn("writable_rsp_root", src)

    def test_stage1_host_full_compile_no_optp(self) -> None:
        self.assertEqual(_sha256(STAGE1_HOST), STAGE1_HOST_SHA)
        text = STAGE1_HOST.read_text(encoding="utf-8")
        self.assertIn("[  1 of 140]", text)
        self.assertIn("[140 of 140]", text)
        self.assertNotIn("OptPOutStableError", text)

    def test_stage2_cabal_syntax_not_reached(self) -> None:
        stage2_host = WIRE / f"captured/{OUT}/stage2/logs/host/aarch64-apple-darwin"
        self.assertFalse(any(stage2_host.glob("Cabal-syntax*")))

    def test_stage2_libffi_optp_abort(self) -> None:
        self.assertEqual(_sha256(STAGE2_LIBFFI), STAGE2_LIBFFI_SHA)
        text = STAGE2_LIBFFI.read_text(encoding="utf-8")
        self.assertIn("OptPOutStableError", text)

    def test_stage1_build_log_pinned(self) -> None:
        self.assertEqual(_sha256(STAGE1_BUILD), STAGE1_BUILD_SHA)
        text = STAGE1_BUILD.read_text(encoding="utf-8")
        self.assertIn("[140 of 140]", text)

    def test_measurements_abort_before_falsifier(self) -> None:
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["falsifier_met"])
        self.assertTrue(m["helper_reverted"])
        self.assertFalse(m["h2010_stage2_host_cabal_syntax_reached"])
        self.assertTrue(m["cabal_syntax_stage1_host_full_compile"])
        self.assertTrue(m["stage2_libffi_host_optp_error"])
        self.assertFalse(m["shadow_rsp_materialized"])
        self.assertEqual(m["live_helper_restored_sha256"], LIVE_SHA)
        self.assertEqual(m["wired_helper_sha256"], WIRED_SHA)
        self.assertEqual(m["nix_build_log_sha256"], NIX_LOG_SHA)
        self.assertEqual(m["failure_site"], "stage2 host libffi-clib-3.5.2 (lib) build")


if __name__ == "__main__":
    unittest.main()
