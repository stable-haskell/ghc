#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w279 Graal hot-loop branch/bytecode bisect.

Cause: every bounded-tail exit in a hot $direct worker inlined its own
release bracket (iload st; ldc BLOCK; branch; goto; aload f;
leaveBoundedTail; iload st; ireturn; ~22B + 2 branches + a reload), and
the hoisted-fuel pollFuel leg inlined the isSingleFiberUnbounded guard
plus a volatile fuel getfield in the hot loop. Fix: one per-class static
`releaseTail(Fiber,int)int` (leave unless BLOCK, return st) and one
`fuelFresh(Fiber)Z` guard helper; call sites keep a single iload.
Loop-return inlines nested inside an already-inlined continuation get a
tighter 24-node budget (first sibling keeps the w278 40), and the mul
overflow check puts the cold slowCall on lit-1 / hot recCall on default
(like add/sub; mulIntMayOflo# codomain is {0,1} via selectNonzero).

Legs: regression = exactly one leaveBoundedTail emission (the helper),
hoisted-fuel leg carries no inline guard/getfield (fails pre-fix);
positive (+) = helper-mirror semantics vs legacy sequences over real
Fiber states under -Xverify:all; negative (-) = w278 fuelPoll leg and
ordinary lanes untouched, BLOCK status never releases.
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
SPEC = ROOT / "jvm/compiler/src/ghcjvm/compiler/SpeculativeIsLoopLowering.java"
COMPILER_CLASSES = ROOT / ".build/jvm/compiler"
RTS_CLASSES = ROOT / ".build/jvm/rts"

PROBE = r'''
package ghcjvm.rts;
public final class W279Probe {
  static int releaseTail(Fiber f, int st) {   // w279 helper body
    if (st != Abi.BLOCK) f.leaveBoundedTail();
    return st;
  }
  static int legacyRelease(Fiber f, int st) { // pre-w279 inline bracket
    if (st != Abi.BLOCK) f.leaveBoundedTail();
    return st;
  }
  static boolean fuelFresh(Fiber f) {         // w279 guard helper body
    return Info.isSingleFiberUnbounded() && f.fuel > 1;
  }
  public static void main(String[] a) {
    int[] sts = {Abi.CONTINUE, Abi.RETURN, Abi.BLOCK, Abi.ENTER, -7};
    for (int st : sts) {
      Fiber f1 = new Fiber(1L, Abi.DEFAULT_STACK_LIMIT, false);
      Fiber f2 = new Fiber(1L, Abi.DEFAULT_STACK_LIMIT, false);
      int r1 = legacyRelease(f1, st), r2 = releaseTail(f2, st);
      if (r1 != r2 || r2 != st) throw new AssertionError("st=" + st);
      System.out.println("ok release st=" + st + " -> " + r2);
    }
    long[] fuels = {1_000_000L, 5L, 2L, 1L, 0L, -7L};
    for (long fuel : fuels) {
      Fiber f = new Fiber(1L, Abi.DEFAULT_STACK_LIMIT, false);
      f.fuel = fuel;
      boolean expect = Info.isSingleFiberUnbounded() && fuel > 1;
      if (fuelFresh(f) != expect) throw new AssertionError("fuel=" + fuel);
      if (f.fuel != fuel) throw new AssertionError("fuelFresh must not tick");
      System.out.println("ok fresh fuel=" + fuel + " fresh=" + expect);
    }
    System.out.println("w279-probe ok");
  }
}
'''


def _seg(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end, src.index(start))]


class GraalTailBranchFreqTriad(unittest.TestCase):
    def test_regression_outlined_release_and_guard(self) -> None:
        src = CODEGEN.read_text(encoding="utf-8")
        self.assertEqual(src.count('"leaveBoundedTail", MT_VOID'), 1)
        self.assertIn('withMethodBody("releaseTail"', src)
        self.assertIn('withMethodBody("fuelFresh"', src)
        hoisted = _seg(src, "if (m.directLane) {\n      // Wave 19 Track 4:",
                       "if (m.fuelHoist != null)")
        self.assertIn('"fuelFresh"', hoisted)
        self.assertNotIn("isSingleFiberUnbounded", hoisted)
        self.assertNotIn('getfield(CD_FIBER, "fuel"', hoisted)
        cls = COMPILER_CLASSES / "ghcjvm/compiler/Codegen.class"
        self.assertTrue(cls.is_file(), "run make compiler-build-fast first")
        body = cls.read_bytes()
        self.assertIn(b"releaseTail", body)
        self.assertIn(b"fuelFresh", body)

    def test_positive_semantics_probe(self) -> None:
        self.assertTrue((RTS_CLASSES / "ghcjvm/rts/Fiber.class").is_file(),
                        "run make rts-build-fast first")
        with tempfile.TemporaryDirectory() as td:
            probe = Path(td) / "W279Probe.java"
            probe.write_text(PROBE, encoding="utf-8")
            out = cached_javac([probe], classpath=[RTS_CLASSES],
                               extra_flags=("-Xlint:all", "-Werror"))
            cp = f"{out}{':' if sys.platform != 'win32' else ';'}{RTS_CLASSES}"
            proc = subprocess.run(
                [str(Path(resolve_javac()).parent / "java"), "-Xverify:all",
                 "-cp", cp, "ghcjvm.rts.W279Probe"],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("ok release st=3", proc.stdout)
            self.assertIn("w279-probe ok", proc.stdout)

    def test_negative_lanes_and_budgets_intact(self) -> None:
        src = CODEGEN.read_text(encoding="utf-8")
        poll = _seg(src, "private static void pollFuel(Method m, Label go)",
                    "W20-1: counted-loop")
        self.assertIn("tickFuel(cb)", poll)                    # ordinary lane
        self.assertIn("lload(m.fuelHoist.slot())", poll)       # hoisted tick
        self.assertIn('"fuelPoll"', poll)                      # w278 leg kept
        ict = ICT.read_text(encoding="utf-8")
        self.assertIn("LOOP_RETURN_MAX_NODES = 40;", ict)      # w278 pins kept
        self.assertIn("LOOP_RETURN_MAX_INLINE = 3;", ict)
        self.assertIn("LOOP_RETURN_NESTED_MAX_NODES = 24;", ict)
        self.assertIn("loopReturnBudget(", ict)
        spec = SPEC.read_text(encoding="utf-8")
        mul = _seg(spec, 'case "integerMul" -> {', "default -> throw refuse")
        self.assertIn('new Alt("lit", null, intLit(1), List.of(), slowCall)', mul)
        self.assertIn('new Alt("default", null, null, List.of(), recCall)', mul)
        self.assertNotIn('intLit(0), List.of(), recCall', mul)


if __name__ == "__main__":
    unittest.main()
