# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Packaging retention guard: the standalone JAR keeps both frame bodies.

Select with:
  python3 -B -m unittest -v test_frame_assemble_retention

Pure offline source controls only: no GHC, no JVM, no network, no build.
Proves the HIGH finding-1 fix: `AssembleExecutable.extractProgram`
whitelists EXACTLY the two frozen `FrameBridge` resources
(`FRAME_PATH` + `FRAME_RECEIPT_PATH`) alongside the six older
evidence entries, with no broad META-INF admission. Functional
copied-JAR qualification stays owed to the Root assembled batch.
"""
from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ASSEMBLE = ROOT / "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java"
MAIN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Main.java"
FRAME_BRIDGE = ROOT / "jvm/compiler/src/ghcjvm/compiler/FrameBridge.java"

FRAME_PATH = "META-INF/ghcjvm/non-tail-frame-plan.json"
FRAME_RECEIPT_PATH = "META-INF/ghcjvm/non-tail-frame-plan-receipt.json"


class FrameAssembleRetention(unittest.TestCase):
    def test_frame_path_constants_frozen(self) -> None:
        text = FRAME_BRIDGE.read_text()
        self.assertIn('FRAME_PATH = "%s"' % FRAME_PATH, text)
        self.assertIn('FRAME_RECEIPT_PATH = "%s"' % FRAME_RECEIPT_PATH, text)

    def test_whitelist_admits_both_frame_resources(self) -> None:
        text = ASSEMBLE.read_text()
        self.assertIn("!name.equals(FrameBridge.FRAME_PATH)", text)
        self.assertIn("!name.equals(FrameBridge.FRAME_RECEIPT_PATH)", text)

    def test_no_broad_meta_inf_admission(self) -> None:
        text = ASSEMBLE.read_text()
        self.assertIn('name.startsWith("META-INF/")', text)
        # The filter must stay an exact-constant whitelist: no prefix
        # pass-through for the frame directory and no endsWith escape.
        self.assertNotIn("non-tail-frame", text.replace(
            "FrameBridge.FRAME_PATH", "").replace(
            "FrameBridge.FRAME_RECEIPT_PATH", ""))

    def test_program_jar_embeds_both_before_assembly(self) -> None:
        text = MAIN.read_text()
        self.assertIn("FrameBridge.FRAME_RECEIPT_PATH, frameReceipt", text)
        self.assertIn("FrameBridge.FRAME_PATH, frameSel.frameBytes()", text)


if __name__ == "__main__":
    unittest.main()
