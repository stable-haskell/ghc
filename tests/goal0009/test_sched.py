# SPDX-License-Identifier: Apache-2.0
"""Goal 0009: scheduler/MVar/throwTo cases (≥150) via SchedCheck."""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402

RTS = ROOT / ".build" / "jvm" / "rts"
TEST = ROOT / ".build" / "jvm" / "rts-test"
MINIMUM = 150


def java() -> str:
    home = os.environ.get("JAVA_HOME", "")
    return str(Path(home) / "bin" / "java") if home else "java"


class SchedCases(unittest.TestCase):
    def test_at_least_one_hundred_fifty_scheduler_cases(self) -> None:
        cp = os.pathsep.join([str(RTS), str(TEST)])
        r = procgroup.run(
            [java(), "-Xmx1g", "-cp", cp, "ghcjvm.rts.SchedCheck"],
            cwd=str(ROOT),
            timeout=120,
        )
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        lines = [ln for ln in r.stdout.splitlines() if ln.startswith("ok ")]
        self.assertGreaterEqual(len(lines), MINIMUM, r.stdout)
        self.assertTrue(any(ln.startswith("sched-cases ") for ln in r.stdout.splitlines()), r.stdout)


if __name__ == "__main__":
    unittest.main()
