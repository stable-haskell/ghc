# SPDX-License-Identifier: Apache-2.0
"""Goal 0006: ADR 0013 litmus L1–L5 (seed 0x00060013, N=1000).

Each litmus prints an ok line for the correct path and for its plant.
Forbidden outcomes must be zero on the correct path; plants must be seen.
"""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402

RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
TEST_CLASSES = ROOT / ".build" / "jvm" / "rts-test"
EXPECTED_LINES = 12


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


class LitmusCheck(unittest.TestCase):
    def test_l1_through_l5_pass_with_plants(self) -> None:
        self.assertTrue(RTS_CLASSES.is_dir() and TEST_CLASSES.is_dir(), "run `make jvm` first")
        r = procgroup.run(
            [java(), "-Xmx1g", "-cp", os.pathsep.join([str(RTS_CLASSES), str(TEST_CLASSES)]),
             "ghcjvm.rts.LitmusCheck"],
            capture_output=True, text=True, timeout=300)
        lines = [line for line in r.stdout.splitlines() if line]
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual(len(lines), EXPECTED_LINES, r.stdout)
        self.assertTrue(all(line.startswith("ok ") for line in lines), r.stdout)
        for needed in ("L1 release-publish", "L1 plant", "L2 single-owner", "L2 plant",
                       "L3 waiter/owner", "L3 concurrent", "L3 plant", "L4 owner-death", "L4 plant",
                       "L5 CAF registry", "L5 plant:"):
            self.assertTrue(any(needed in line for line in lines), f"missing: {needed}")


if __name__ == "__main__":
    unittest.main()
