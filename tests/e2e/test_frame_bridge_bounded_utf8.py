# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Bounded strict bridge guard: FrameBridge never decodes unbounded lossy bytes.

Select with:
  python3 -B -m unittest -v test_frame_bridge_bounded_utf8

Pure offline source controls only: no GHC, no JVM, no network, no build.
Proves the MEDIUM finding-3 fix: the sidecar read is bounded at
`PlanFrame111.MAX_BYTES + 1` BEFORE decode, decode is STRICT UTF-8
(`CodingErrorAction.REPORT`, malformed bytes refuse), the handle
closes (`try`-with-resources), and symlinks stay unfollowed
(`NOFOLLOW_LINKS`, regular-file fail-closed). Otherwise embedded raw
frame bytes can differ from the Codegen re-encoded receipt.
Functional oversized/malformed/valid-JAR qualification stays owed to
the Root assembled batch.
"""
from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BRIDGE = ROOT / "jvm/compiler/src/ghcjvm/compiler/FrameBridge.java"
PLAN = ROOT / "jvm/compiler/src/ghcjvm/compiler/plan/PlanFrame111.java"


class FrameBridgeBoundedStrict(unittest.TestCase):
    def test_bounded_read_before_decode(self) -> None:
        text = BRIDGE.read_text()
        self.assertIn("readBounded(side, in, PlanFrame111.MAX_BYTES)", text)
        self.assertIn("MAX_BYTES + 1", text.replace(
            "maxBytes + 1", "MAX_BYTES + 1"))

    def test_no_unbounded_sidecar_read(self) -> None:
        text = BRIDGE.read_text()
        self.assertNotIn("Files.readAllBytes(side)", text)

    def test_strict_utf8_refuses_malformed(self) -> None:
        text = BRIDGE.read_text()
        self.assertIn("CodingErrorAction.REPORT", text)
        self.assertIn("malformed UTF-8", text)
        self.assertIn("decodeStrict(side, raw)", text)

    def test_no_lossy_sidecar_decode(self) -> None:
        text = BRIDGE.read_text()
        self.assertNotIn("new String(raw, StandardCharsets.UTF_8)", text)

    def test_handle_closes_and_symlinks_unfollowed(self) -> None:
        text = BRIDGE.read_text()
        self.assertIn("try (InputStream in = Files.newInputStream(side, LinkOption.NOFOLLOW_LINKS))", text)
        self.assertIn("LinkOption.NOFOLLOW_LINKS", text)
        self.assertIn("not a regular file", text)

    def test_one_mib_bound_shared_with_plan(self) -> None:
        self.assertIn("MAX_BYTES = 1 << 20", PLAN.read_text())


if __name__ == "__main__":
    unittest.main()
