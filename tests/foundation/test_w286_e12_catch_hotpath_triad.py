#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w286-e12: allocation-free catch/mask hot paths.

Regression: word-underflow popCatchNoExc and empty-stack inline pop used to
throw after partial mutation; they now decline with zero mutation.
Positive: compiled/lazy/wide push+pop round-trips, inline pops, bulk
popFromReturnPoint, RaiseOps re-raise. Negative: poll/checking/wrong-geometry
declines stay zero-mutation; null payload faults, null fiber throws.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class E12Check {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  private static final Info POP = ApplyFrame.voidFrame();
  private static void decline(String n, Fiber f, java.util.function.BooleanSupplier s) {
    int r = f.stackDepthRefs(), w = f.stackDepthWords(), m = f.mask; long fu = f.fuel;
    ok(n, !s.getAsBoolean() && f.stackDepthRefs() == r && f.stackDepthWords() == w
        && f.fuel == fu && f.mask == m);
  }
  public static void main(String[] a) {
    Fiber f = new Fiber(1000000L, 100000, false);
    Object handler = new Object(); Info tramp = CatchFrame.standardTrampoline();
    // Regression: stolen word -> popCatchNoExc declines, zero mutation (was AIOOBE mid-pop).
    ok("e12.reg-setup", CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, POP));
    int d = f.stackDepthRefs(); f.popW();
    decline("e12.reg-word-underflow", f, () -> ExceptionFamily.popCatchNoExc(f, POP, d, CatchFrame.compiledFrame(), 4, 1));
    ok("e12.reg-top-intact", f.rs[f.rsp - 1] == POP && f.rs[f.rsp - 2] == CatchFrame.compiledFrame());
    // Regression: empty-stack inline pop declines instead of throwing in topInfo().
    Fiber empty = new Fiber(1000000L, 100000, false);
    ok("e12.reg-inline-empty", !CatchFrame.popCompiledInline(empty, POP, 0) && empty.rsp == 0);
    // Positive: 1000 compiled/lazy/wide no-exc round-trips, depths conserved, slots nulled.
    Fiber g = new Fiber(1000000L, 100000, false);
    for (int i = 0; i < 1000; i++) {
      int r0 = g.stackDepthRefs(), w0 = g.stackDepthWords();
      if (!CatchFrame.pushCompiledWithPop(g, tramp, handler, Abi.UNMASKED, POP)) throw new AssertionError("push");
      int dd = g.stackDepthRefs();
      if (!ExceptionFamily.popCatchNoExc(g, POP, dd, CatchFrame.compiledFrame(), 4, 1)
          || g.stackDepthRefs() != r0 || g.stackDepthWords() != w0 || g.rs[g.rsp] != null) throw new AssertionError("pop");
    }
    ok("e12.pos-roundtrips", true);
    ok("e12.pos-lazy-push", CatchFrame.pushCompiledLazy2WithPop(g, tramp, handler, null, Abi.UNMASKED, POP));
    ok("e12.pos-lazy-pop", ExceptionFamily.popCatchNoExc(g, POP, g.stackDepthRefs(), CatchFrame.compiledLazyFrame(), 5, 1));
    int packed = CatchFrame.withNestedMask((1 << 8) | Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE);
    ok("e12.pos-wide-push", CatchFrame.pushCompiledLazyWideWithPop(g, tramp, handler, null, null, null, 7L, 8L, packed, POP));
    g.mask = Abi.MASKED_UNINTERRUPTIBLE;
    ok("e12.pos-wide-pop-mask", ExceptionFamily.popCatchNoExc(g, POP, g.stackDepthRefs(), CatchFrame.compiledLazyWideFrame(), 7, 3)
        && g.mask == Abi.MASKED_INTERRUPTIBLE);
    // Positive: inline pops (direct depth/top read) and bulk popFromReturnPoint.
    ok("e12.pos-inline-push", CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, POP));
    f.popW(); f.pushW(Abi.UNMASKED); // restore stolen word alignment for inline pop
    ok("e12.pos-inline-pop", CatchFrame.popCompiledInline(f, POP, f.stackDepthRefs()));
    ok("e12.pos-bulk-push", CatchFrame.pushCompiledWithPop(g, tramp, handler, Abi.UNMASKED, POP));
    int br = g.stackDepthRefs(), bw = g.stackDepthWords();
    CatchFrame.popFromReturnPoint(g);
    ok("e12.pos-bulk-pop", g.stackDepthRefs() == br - 4 && g.stackDepthWords() == bw - 1 && g.rs[g.rsp] == null);
    ok("e12.pos-bulk-wide", CatchFrame.pushCompiledLazyWideWithPop(g, tramp, handler, handler, null, null, 1L, 2L, (1 << 8) | Abi.UNMASKED, POP));
    int wr = g.stackDepthRefs(), ww = g.stackDepthWords();
    CatchFrame.popFromReturnPoint(g);
    ok("e12.pos-bulk-wide-pop", g.stackDepthRefs() == wr - 7 && g.stackDepthWords() == ww - 3);
    // Positive: RaiseOps same-payload re-raise reuses wrapper; payload identity preserved.
    Object payload = new Object();
    ok("e12.pos-raise", RaiseOps.raise(g, payload) == Abi.RAISE && g.raised != null && g.raised.payload() == payload);
    HsException first = g.raised;
    ok("e12.pos-reraise", RaiseOps.raise(g, payload) == Abi.RAISE && g.raised == first);
    // Negative: declines are zero-mutation; null payload faults; null fiber throws.
    ok("e12.neg-setup", CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, POP));
    int d0 = f.stackDepthRefs(); f.pollFlags = 1;
    decline("e12.neg-poll", f, () -> ExceptionFamily.popCatchNoExc(f, POP, d0, CatchFrame.compiledFrame(), 4, 1));
    f.pollFlags = 0;
    decline("e12.neg-geometry", f, () -> ExceptionFamily.popCatchNoExc(f, POP, d0, CatchFrame.compiledFrame(), 5, 3));
    decline("e12.neg-nullfiber", f, () -> ExceptionFamily.popCatchNoExc(null, POP, d0, CatchFrame.compiledFrame(), 4, 1));
    ok("e12.neg-cleanup", ExceptionFamily.popCatchNoExc(f, POP, d0, CatchFrame.compiledFrame(), 4, 1));
    int fr = RaiseOps.raise(g, null);
    ok("e12.neg-null-payload", fr == Abi.FAULT && g.raised == first);
    boolean npe = false;
    try { RaiseOps.raise(null, payload); } catch (NullPointerException e) { npe = true; }
    ok("e12.neg-null-fiber", npe);
    System.out.println("e12 all cases passed");
  }
}
"""
class E12TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w286e12-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "E12Check.java"; src.write_text(JAVA, encoding="utf-8")
        owned = [RTS / n for n in ("CatchFrame.java", "ExceptionFamily.java", "RaiseOps.java")]
        cls.cp = cached_javac([src, *owned], classpath=[RTS_CP], extra_flags=())
    def test_regression_shape(self) -> None:
        for name, needle in (("CatchFrame.java", "popFromReturnPoint"), ("ExceptionFamily.java", "popCatchNoExc"), ("RaiseOps.java", "raiseUser")):
            self.assertIn(needle, (RTS / name).read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Dghcjvm.fastRuntime=true", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.E12Check"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:])
        self.assertIn("e12 all cases passed", p.stdout)
if __name__ == "__main__":
    unittest.main()
