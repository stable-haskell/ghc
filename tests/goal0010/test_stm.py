# SPDX-License-Identifier: Apache-2.0
"""Goal 0010: STM/sparks/timers/NIO/bound corpus via StmCheck + reference model."""
from __future__ import annotations

import os
import re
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


def _model_events(trace: list[str]) -> str:
    return ",".join(e for e in trace if e.startswith("stm-"))


def _parse_rts_events(line: str) -> str:
    m = re.search(r"events=([a-z0-9,\-]*)", line)
    assert m, line
    return m.group(1)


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

    def test_stm_child_log_cases_exact(self) -> None:
        """Ancestor-log inheritance + inconsistent-merge repair (75cfa36b).

        45/45 fixed cases; parent-red on read-inherits-grandparent-write
        plus a receiver-only mutant red close the discriminator.
        """
        cp = os.pathsep.join([str(RTS), str(TEST)])
        r = procgroup.run(
            [java(), "-Xmx256m", "-cp", cp, "ghcjvm.rts.StmChildLogCheck"],
            cwd=str(ROOT),
            timeout=120,
        )
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("stm-child-log-cases 45", r.stdout.splitlines(), r.stdout)

    def test_reference_model_agrees_with_rts_seed_scripts(self) -> None:
        """Freeze AC1: model and RTS agree on traces for the same pinned scripts."""
        cp = os.pathsep.join([str(RTS), str(TEST)])
        r = procgroup.run(
            [java(), "-Xmx1g", "-cp", cp, "ghcjvm.rts.StmTraceDump"],
            cwd=str(ROOT),
            timeout=60,
        )
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        lines = [ln for ln in r.stdout.splitlines() if ln.startswith("script=")]
        self.assertGreaterEqual(len(lines), 2, r.stdout)

        # Script 1: xor-seed at freeze pin 0x0010001a
        seed = 0x0010001A
        m = StmModel()
        tid = m.new_tvar(seed)

        def body(txn, s=seed, t=tid):
            v = m._read(txn, t)
            m._write(txn, t, v ^ 0x5A)

        self.assertEqual(m.atomically(1, body), "COMMITTED")
        xor_line = next(ln for ln in lines if "script=xor-seed" in ln)
        self.assertEqual(_parse_rts_events(xor_line), _model_events(m.trace), xor_line)

        # Script 2: orElse right-commit
        m2 = StmModel()
        a = m2.new_tvar(0)
        b = m2.new_tvar(0)

        def left(txn):
            m2._read(txn, a)
            retry()

        def right(txn):
            m2._write(txn, b, 7)

        self.assertEqual(m2.or_else(1, left, right), "COMMITTED")
        orelse_line = next(ln for ln in lines if "script=orelse-right" in ln)
        self.assertEqual(
            _parse_rts_events(orelse_line), _model_events(m2.trace), orelse_line
        )

        # Extra model-only boundary scripts still exercised (cancel / park).
        m3 = StmModel()
        tid3 = m3.new_tvar(0)

        def park(txn):
            m3._read(txn, tid3)
            retry()

        self.assertEqual(m3.atomically(2, park), "RETRY")
        m3.cancel(2)
        self.assertIn("stm-cancel-watch", m3.trace)


if __name__ == "__main__":
    unittest.main()
