# SPDX-License-Identifier: Apache-2.0
"""Goal 0022 finding F7, Goal 0005 freeze §11: what the live-extent check costs.

A check used to scan the reference stack from the stack pointer to the end of
its array. After deep recursion the array stays large, so a run checked at depth
n cost about n^2 slot reads: P10LocalWord at -O0 took 0.36 s at 30,000 and 3.3 s
at 100,000 with `--check-live-extent`, and 0.19 s at 1,000,000 without it. The
check now stops at a high-water mark that a passing check lowers to the stack
pointer.

`ghcjvm.rts.LiveExtentScan` (jvm/rts/test) runs from a plain main:
- a stale reference slot above the stack pointer is detected, including one
  pushed after a check that passed, and the first stale slot is named;
- a clean unwind from depth 200,000, checked before every pop, passes every
  check and scans at most two slots per push;
- control: over the same unwind, the old scan, from the stack pointer to the
  array's length, covers at least 1,000 times as many slots.

Not covered: wall time is not asserted, and the counts are read through
reflection on `Fiber`'s private fields; the word stack is not checked, as
before. `tests/e2e/test_runtime.py` keeps the Goal 0022 plants.

Run through `make goal0005-tests`, inside `nix develop`, after `make jvm`.
"""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
TEST_CLASSES = ROOT / ".build" / "jvm" / "rts-test"
CHECKS = (
    "a stale slot above the stack pointer is detected",
    "a stale slot pushed after a passing check is detected",
    "the first stale slot is named",
    "a deep unwind passes every check",
    "a deep unwind scans at most two slots per push",
    "control: the scan to the array's length covers at least 1000 times as many slots",
)


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


class LiveExtentScan(unittest.TestCase):
    def test_every_check_passes(self) -> None:
        self.assertTrue(RTS_CLASSES.is_dir() and TEST_CLASSES.is_dir(), "run `make jvm` first")
        r = procgroup.run([java(), "-Xmx1g", "-cp", os.pathsep.join([str(RTS_CLASSES), str(TEST_CLASSES)]),
                           "ghcjvm.rts.LiveExtentScan"], timeout=300)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertEqual([line for line in r.stdout.splitlines() if line], [f"ok {name}" for name in CHECKS])


if __name__ == "__main__":
    unittest.main()
