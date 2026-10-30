# SPDX-License-Identifier: Apache-2.0
"""Source binding and contract checks for the no-op Java startup control."""
from __future__ import annotations

import hashlib
from pathlib import Path
import unittest


ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / "tests/e2e/fixtures/startup-noop-control/StartupNoop.java"
FIXTURE_SHA256 = "ca13f2ffbfa967a6c0e1d70e1e48dc4b886649c691203ee89928e26a319b5a93"


class StartupNoopControlFixture(unittest.TestCase):
    def test_source_binding_and_minimal_output_contract(self) -> None:
        source = FIXTURE.read_bytes()
        self.assertEqual(hashlib.sha256(source).hexdigest(), FIXTURE_SHA256)
        text = source.decode("utf-8")
        for required in (
            "public final class StartupNoop",
            "public static void main(String[] args)",
            "ManagementFactory.getRuntimeMXBean().getUptime()",
            "System.nanoTime()",
            'System.getProperty(\"ghcjvm.startup.noop.trace\")',
            "StandardOpenOption.CREATE_NEW",
        ):
            with self.subTest(required=required):
                self.assertIn(required, text)
        self.assertNotIn("System.out", text)
        self.assertNotIn("System.err", text)
        self.assertNotIn("java.net.", text)
        self.assertNotIn("ProcessBuilder", text)


if __name__ == "__main__":
    unittest.main()
