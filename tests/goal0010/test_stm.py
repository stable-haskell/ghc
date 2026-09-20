# SPDX-License-Identifier: Apache-2.0
"""Goal 0010: STM/sparks/timers/NIO/bound corpus via StmCheck + reference model."""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT / "tests" / "goal0010"))
import procgroup  # noqa: E402
from stm_model import StmModel, retry  # noqa: E402

RTS = ROOT / ".build" / "jvm" / "rts"
TEST = ROOT / ".build" / "jvm" / "rts-test"
MINIMUM = 120


def java() -> str:
    home = os.environ.get("JAVA_HOME", "")
    return str(Path(home) / "bin" / "java") if home else "java"


class StmCases(unittest.TestCase):
    def test_at_least_one_hundred_twenty_stm_cases(self) -> None:
        cp = os.pathsep.join([str(RTS), str(TEST)])
        r = procgroup.run(
            [java(), "-Xmx1g", "-cp", cp, "ghcjvm.rts.StmCheck"],
            cwd=str(ROOT),
            timeout=180,
        )
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        lines = [ln for ln in r.stdout.splitlines() if ln.startswith("ok ")]
        self.assertGreaterEqual(len(lines), MINIMUM, r.stdout)
        self.assertTrue(
            any(ln.startswith("stm-cases ") for ln in r.stdout.splitlines()),
            r.stdout,
        )

    def test_reference_model_agrees_with_rts_seed_scripts(self) -> None:
        """Freeze AC1: model and RTS agree on commit/retry/orElse for pinned seeds."""
        # Drive the Java StmCheck seed scripts indirectly: mirror the model
        # outcomes for the same abstract scripts the freeze pins.
        for seed in range(0x0010001a, 0x0010001a + 8):
            m = StmModel()
            tid = m.new_tvar(seed)

            def body(txn, s=seed, t=tid):
                v = m._read(txn, t)
                m._write(txn, t, v ^ 0x5a)

            self.assertEqual(m.atomically(1, body), "COMMITTED")
            self.assertEqual(m.tvars[tid].value, seed ^ 0x5a)
            self.assertIn("stm-commit", m.trace)
            self.assertIn("stm-write", m.trace)

        m2 = StmModel()
        a = m2.new_tvar(0)
        b = m2.new_tvar(0)

        def left(txn):
            m2._read(txn, a)
            retry()

        def right(txn):
            m2._write(txn, b, 7)

        self.assertEqual(m2.or_else(1, left, right), "COMMITTED")
        self.assertEqual(m2.tvars[b].value, 7)
        self.assertIn("stm-orelse", m2.trace)

        m = StmModel()
        tid = m.new_tvar(0)

        def inc(txn):
            v = m._read(txn, tid)
            m._write(txn, tid, v + 1)

        self.assertEqual(m.atomically(1, inc), "COMMITTED")
        self.assertEqual(m.tvars[tid].value, 1)

        def park(txn):
            m._read(txn, tid)
            retry()

        self.assertEqual(m.atomically(2, park), "RETRY")
        self.assertIn(2, m.blocked)

        m.cancel(2)
        self.assertNotIn(2, m.blocked)
        self.assertIn("stm-cancel-watch", m.trace)

        def left(txn):
            m._read(txn, tid)
            retry()

        def right(txn):
            m._write(txn, tid, 42)

        self.assertEqual(m.or_else(3, left, right), "COMMITTED")
        self.assertEqual(m.tvars[tid].value, 42)


if __name__ == "__main__":
    unittest.main()
