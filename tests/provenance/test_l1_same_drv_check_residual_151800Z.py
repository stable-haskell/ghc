#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization: L1 closed stage1 UsageFile class; tool Paths sticky residual.

Locks 151800Z same-drv check facts against preserved outs when present.
Skips (does not fail) if store paths are absent.
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

BASE = Path("/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/hnaca7lav7psbmjab0wahxcqszlw9hd5-ghc-jvm-native-oracle-9.14")
EV = Path(
    "oracle/0001/evidence/2026-08-30T151800Z-0020-rev49-l1-rts-headers-inject-I-"
    "same-drv-nix-build-check-package"
)
NOREGS = (
    "cabal-store/stage1/host/aarch64-apple-darwin/lib/ghc-9.14/"
    "GHC/Platform/NoRegs.hi"
)
PATHS_ALEX_HS = (
    "stage1/build/build/aarch64-apple-darwin/"
    "alex-3.5.4.0-e-alex-1d22a193a7589ac3c3b878e54f51e28277fe0a44bef28b03d379209537d80d25/"
    "build/alex/autogen/Paths_alex.hs"
)


def md5(p: Path) -> str:
    return hashlib.md5(p.read_bytes()).hexdigest()


@unittest.skipUnless(BASE.is_dir() and CHECK.is_dir(), "preserved L1 check outs absent")
class L1CheckResidual151800ZTests(unittest.TestCase):
    def test_conclusion_ac6_false(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertIs(c["ac6"], False)
        self.assertEqual(c["exit_code"], 1)
        self.assertTrue(c["l1_usagefile_closed_stage1_host"])

    def test_positive_stage1_noregs_equal_and_shadow(self) -> None:
        b, c = BASE / NOREGS, CHECK / NOREGS
        self.assertEqual(md5(b), md5(c))
        for p in (b, c):
            data = p.read_bytes()
            self.assertIn(b".p-det-optp-out-stable", data)
            self.assertIn(b"rts-headers", data)
            self.assertIn(b"MachRegs.h", data)
            # realization hash must not sit near MachRegs include
            out_hash = p.parts[3].split("-", 1)[0].encode() if False else b""
        # explicit: neither out hash adjacent to MachRegs in either file
        for p, oh in (
            (b, b"0rrzas9hvjkyh0qm7aqimc4ks6sxk03x"),
            (c, b"hnaca7lav7psbmjab0wahxcqszlw9hd5"),
        ):
            data = p.read_bytes()
            i = data.find(b"MachRegs.h")
            self.assertGreaterEqual(i, 0)
            window = data[max(0, i - 200) : i + 20]
            self.assertNotIn(oh, window)

    def test_negative_paths_alex_hs_equal_but_not_check_out_hash(self) -> None:
        """Tool Paths .hs converge; must not claim check $out in final .hs."""
        b, c = BASE / PATHS_ALEX_HS, CHECK / PATHS_ALEX_HS
        self.assertEqual(b.read_bytes(), c.read_bytes())
        text = b.read_text(encoding="utf-8", errors="replace")
        self.assertIn("0rrzas9hvjkyh0qm7aqimc4ks6sxk03x", text)
        self.assertNotIn("hnaca7lav7psbmjab0wahxcqszlw9hd5", text)
        self.assertEqual(md5(b), "c9549d8f55bded50464ab60f73b34487")

    def test_evidence_names_tool_paths_sticky_root(self) -> None:
        char = json.loads(
            (EV / "residual-characterization/characterization.json").read_text(
                encoding="utf-8"
            )
        )
        self.assertTrue(char["l1_closed_prior_usagefile_opaque_class"])
        self.assertEqual(
            char["smallest_remaining_root_class"],
            "stage1_tool_paths_out_store_hash_self_reference_sticky_hi",
        )
        self.assertEqual(
            char["paths_alex"]["hi_src_hash_base"],
            "c9549d8f55bded50464ab60f73b34487",
        )
        self.assertEqual(
            char["paths_alex"]["hi_src_hash_check"],
            "c7355f9dcf0562e81121f058f9048cc2",
        )
        self.assertTrue(char["paths_alex"]["hi_src_matches_hs_base"])
        self.assertFalse(char["paths_alex"]["hi_src_matches_hs_check"])


if __name__ == "__main__":
    unittest.main()
