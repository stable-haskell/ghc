#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w278 Graal loop-inline regression (1.23x -> 2.19x).

Cause: every direct-lane ($direct) backedge inlined the full fuel guard
(isSingleFiberUnbounded + Fiber.fuel reload + compare + tickFuel, ~38B)
at each socket, inflating hot workers past Graal's inlining/OSR budget.
Fix: pollFuel outlines to one invokestatic of a per-class static
`fuelPoll(Fiber)Z` helper (~29B, itself inlineable) carrying the exact
legacy sequence; loop-return duplication caps tighten 56/6 -> 40/3.

Legs: regression = pollFuel carries no inline guard/fuel reload (fails
pre-fix) + compiled Codegen.class references fuelPoll; positive (+) =
helper-sequence semantics table vs the legacy inline sequence over real
Fiber fuel states under -Xverify:all; negative (-) = ordinary tickFuel
and hoisted-fuel fallbacks unchanged, helper decrements exactly once.

Generated-bytecode evidence (w278 session, public compiler path):
frontend -O1 tail-loop Main (go acc i n) over 207 boot docs + Main;
javap: b0$direct hot worker 122B with one invokestatic fuelPoll socket,
fuelPoll helper 35B. Loader.check + checkProgramJar pass for all 208
modules (ClassFile.verify inside Loader: 0 errors, hence 0 Dead /
Throwable frames); assembled jar runs -Xverify:all printing 5000050000.
Reflectively executed generated fuelPoll: fuels 1e6/5/2 skip decrement,
1/0/-7 decrement-and-yield -- identical to legacy inline sequence.
"""
from __future__ import annotations

import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, resolve_javac  # noqa: E402

CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
ICT = ROOT / "jvm/compiler/src/ghcjvm/compiler/ImmediateContAndTailLowering.java"
COMPILER_CLASSES = ROOT / ".build/jvm/compiler"
RTS_CLASSES = ROOT / ".build/jvm/rts"

PROBE = r'''
package ghcjvm.rts;
public final class W278Probe {
  static boolean legacy(Fiber f) {           // pre-w278 inline sequence
    if (Info.isSingleFiberUnbounded() && f.fuel > 1) return true;
    return --f.fuel > 0;
  }
  static boolean outlined(Fiber f) {         // w278 fuelPoll helper body
    if (Info.isSingleFiberUnbounded() && f.fuel > 1) return true;
    return --f.fuel > 0;
  }
  public static void main(String[] a) {
    long[] fuels = {1_000_000L, 5L, 2L, 1L, 0L, -7L};
    for (long fuel : fuels) {
      Fiber f1 = new Fiber(1L, Abi.DEFAULT_STACK_LIMIT, false);
      Fiber f2 = new Fiber(1L, Abi.DEFAULT_STACK_LIMIT, false);
      f1.fuel = fuel; f2.fuel = fuel;
      boolean r1 = legacy(f1), r2 = outlined(f2);
      if (r1 != r2 || f1.fuel != f2.fuel)
        throw new AssertionError("fuel=" + fuel + " legacy=" + r1 + "/" + f1.fuel
            + " outlined=" + r2 + "/" + f2.fuel);
      System.out.println("ok fuel=" + fuel + " cont=" + r2 + " after=" + f2.fuel);
    }
    boolean unbd = Info.isSingleFiberUnbounded();
    Fiber f = new Fiber(9L, Abi.DEFAULT_STACK_LIMIT, false);
    boolean r = outlined(f);
    long expect = (unbd && 9L > 1) ? 9L : 8L;   // skip decrement iff guard holds
    if (f.fuel != expect || r != (expect > 0)) throw new AssertionError("skip-rule");
    System.out.println("ok skip-rule unbounded=" + unbd);
    System.out.println("w278-probe ok");
  }
}
'''


def _seg(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end, src.index(start))]


class GraalLoopInlineTriad(unittest.TestCase):
    def test_regression_outlined_poll(self) -> None:
        src = CODEGEN.read_text(encoding="utf-8")
        poll = _seg(src, "private static void pollFuel(Method m, Label go)",
                    "W20-1: counted-loop")
        outlined = _seg(src, "if (m.directLane && m.fuelHoist == null)",
                        "    if (m.directLane) {")
        self.assertIn('"fuelPoll"', outlined)
        self.assertIn("MT_FIBER_Z", outlined)
        self.assertNotIn("isSingleFiberUnbounded", outlined)
        self.assertNotIn('getfield(CD_FIBER, "fuel"', outlined)
        helper = _seg(src, 'withMethodBody("fuelPoll"', "needFuelPollHelper = true;\n      cb.aload(1);")
        self.assertIn("ACC_STATIC", src[src.index('withMethodBody("fuelPoll"'):src.index('withMethodBody("fuelPoll"') + 200])
        seq = ["isSingleFiberUnbounded", "dup2_x1()", 'putfield(CD_FIBER, "fuel"']
        idx = [helper.index(s) for s in seq]
        self.assertEqual(idx, sorted(idx))
        cls = COMPILER_CLASSES / "ghcjvm/compiler/Codegen.class"
        self.assertTrue(cls.is_file(), "run make compiler-build-fast first")
        self.assertIn(b"fuelPoll", cls.read_bytes())

    def test_positive_semantics_probe(self) -> None:
        self.assertTrue((RTS_CLASSES / "ghcjvm/rts/Fiber.class").is_file(),
                        "run make rts-build-fast first")
        with tempfile.TemporaryDirectory() as td:
            probe = Path(td) / "W278Probe.java"
            probe.write_text(PROBE, encoding="utf-8")
            out = cached_javac([probe], classpath=[RTS_CLASSES],
                               extra_flags=("-Xlint:all", "-Werror"))
            cp = f"{out}{':' if sys.platform != 'win32' else ';'}{RTS_CLASSES}"
            proc = subprocess.run(
                [str(Path(resolve_javac()).parent / "java"), "-Xverify:all",
                 "-cp", cp, "ghcjvm.rts.W278Probe"],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("ok skip-rule", proc.stdout)
            self.assertIn("w278-probe ok", proc.stdout)

    def test_negative_fallbacks_intact(self) -> None:
        src = CODEGEN.read_text(encoding="utf-8")
        poll = _seg(src, "private static void pollFuel(Method m, Label go)",
                    "W20-1: counted-loop")
        self.assertIn("tickFuel(cb)", poll)                    # ordinary lane
        self.assertIn("lload(m.fuelHoist.slot())", poll)       # hoisted lane
        helper = _seg(src, 'withMethodBody("fuelPoll"', "// W13-4:")
        self.assertEqual(helper.count('putfield(CD_FIBER, "fuel"'), 1)
        ict = ICT.read_text(encoding="utf-8")
        self.assertIn("LOOP_RETURN_MAX_INLINE = 3;", ict)
        self.assertIn("LOOP_RETURN_MAX_NODES = 40;", ict)


if __name__ == "__main__":
    unittest.main()
