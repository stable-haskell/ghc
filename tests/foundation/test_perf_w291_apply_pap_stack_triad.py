#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w291-e11: Apply/Pap/Stack exact-arity + frame sizing.
Pre-fix: void-shape guards demanded a spare slot (depth+1 <= limit) though
exact saturation pushes zero slots (at-limit fibers fell back to a void push
that failed reserve); Stack defaults stranded slots on Info refusal; cold
arms hand-rolled reserve+push; Pap probed before capacity fault. Fix:
zero-headroom guards, rollback defaults, exact pair reserves, early fault.
Regression: at-limit RefVoid/WordVoid saturation. Positive (+): exact
(0,4)/(1,3)/(2,2) reserves in order, thunk ENTER framing, Pap saturation.
Negative (-): pair refusal pushes nothing, rollback, 257-word fault clean.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
APPLY = ROOT / "jvm/rts/src/ghcjvm/rts/Apply.java"
PAP = ROOT / "jvm/rts/src/ghcjvm/rts/Pap.java"
STACK = ROOT / "jvm/rts/src/ghcjvm/rts/Stack.java"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.util.ArrayList;
public final class W291Check {
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n, int wa, int ra, int formal) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, n, wa, ra, formal, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  private static final class StubStack implements Stack {
    int dr, dw; boolean canReserve = true, refuseInfo = false;
    final ArrayList<String> reserves = new ArrayList<>();
    final ArrayList<String> pushes = new ArrayList<>();
    public boolean reserve(int w, int r) { reserves.add(w + "," + r); return canReserve; }
    public void pushW(long v) { dw++; pushes.add("W" + v); }
    public void pushR(Object o) { dr++; pushes.add("R" + o); }
    public void pushInfo(Info i) { dr++; pushes.add("I"); }
    public void pushContinuation(Info i) {
      if (refuseInfo) throw new IllegalStateException("special refused");
      dr++; pushes.add("I");
    }
    public long popW() { dw--; return 0L; } public Object popR() { dr--; return null; }
    public Info topInfo() { return null; }
    public int depthWords() { return dw; } public int depthRefs() { return dr; }
    public String summary() { return "stub"; }
  }
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  private static Fiber fiber(long lim) { return new Fiber(100000L, (int) lim, false); }
  public static void main(String[] a) {
    Info funRV = new DoneCode("rv", 0, 1, 2).info(0);   // ref + void formals
    Info funWV = new DoneCode("wv", 1, 0, 2).info(0);   // word + void formals
    Info fun = new DoneCode("f", 0, 0, 20).info(0);
    // Regression: exact-arity void saturation at the limit needs zero slots.
    Fiber fr = fiber(1); fr.pushR("pad");
    int str = Apply.applyRefVoid(fr, new Pap.C0(funRV, 2), "arg");
    ok("w291.reg-refvoid-at-limit", str == Abi.CONTINUE && fr.next == funRV
        && "arg".equals(fr.r[0]) && fr.depthRefs() == 1);
    Fiber fw = fiber(1); fw.pushR("pad");
    int stw = Apply.applyWordVoid(fw, new Pap.C0(funWV, 2), 9L);
    ok("w291.reg-wordvoid-at-limit", stw == Abi.CONTINUE && fw.next == funWV
        && fw.w[0] == 9L && fw.depthRefs() == 1);
    StubStack ss = new StubStack();
    boolean p2 = ss.tryPushTwoRefFrames("a1", ApplyFrame.ref(), "a0", ApplyFrame.ref())
        && ss.tryPushWordRefFrames(7L, ApplyFrame.word(), "r", ApplyFrame.ref())
        && ss.tryPushTwoWordFrames(1L, ApplyFrame.word(), 2L, ApplyFrame.word());
    ok("w291.pos-twoframe", p2 && ss.reserves.equals(java.util.List.of("0,4", "1,3", "2,2"))
        && ss.pushes.equals(java.util.List.of("Ra1", "I", "Ra0", "I", "W7", "I", "Rr", "I", "W1", "I", "W2", "I"))
        && ss.dr == 9 && ss.dw == 3);
    // Positive: thunk cold arm frames both args (a0 on top) and ENTERs.
    Fiber ft = fiber(100000);
    Thunk t = Thunk.of0(Info.thunk(new DoneCode("t", 0, 0, 0), 0, "t"));
    int stt = Apply.applyRR(ft, t, "a0", "a1");
    ok("w291.pos-thunk-enter", stt == Abi.ENTER && ft.r[0] == t && ft.depthRefs() == 4
        && "a0".equals(ft.popRefFrame()) && "a1".equals(ft.popRefFrame()));
    Fiber fp = fiber(100000);
    int stp = new Pap.C0(fun, 1).apply1W(fp, 42L);
    ok("w291.pos-pap-sat", stp == Abi.CONTINUE && fp.w[0] == 42L && fp.next == fun);
    // Negative: pair refusal is atomic.
    StubStack sb = new StubStack(); sb.canReserve = false;
    boolean refused = !sb.tryPushTwoRefFrames("a1", ApplyFrame.ref(), "a0", ApplyFrame.ref())
        && !sb.tryPushTwoWordFrames(1L, ApplyFrame.word(), 2L, ApplyFrame.word());
    ok("w291.neg-twoframe-refusal", refused && sb.dr == 0 && sb.dw == 0 && sb.pushes.isEmpty()
        && sb.reserves.equals(java.util.List.of("0,4", "2,2")));
    // Negative: fused push rolls back when the Info push refuses (was dr == 1).
    StubStack sr = new StubStack(); sr.refuseInfo = true;
    boolean threw = false;
    try { sr.pushRefFrame("v", ApplyFrame.ref()); } catch (IllegalStateException e) { threw = true; }
    ok("w291.neg-fused-rollback", threw && sr.dr == 0 && sr.dw == 0);
    // Negative: 257-word saturating apply faults, next/stack untouched.
    long[] many = new long[257];
    Pap big = new Pap.N(Pap.derivedInfo(fun), fun, many, new Object[0], new byte[257], 1);
    Fiber fx = fiber(100000); fx.pushR("keep");
    int stx = big.apply1W(fx, 1L);
    ok("w291.neg-capacity-fault", stx == Abi.FAULT && fx.next == null && fx.depthRefs() == 1);
    System.out.println("w291 all cases passed");
  }
}
"""

class W291Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Apply.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w291-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W291Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_shape(self) -> None:
        a, p, s = (x.read_text(encoding="utf-8") for x in (APPLY, PAP, STACK))
        # Zero-headroom void-shape guards: no spurious +1 slot demand.
        self.assertNotIn("stackDepthRefs() + 1 <= f.stackLimit()", a)
        for name in ("tryPushTwoRefFrames", "tryPushWordRefFrames", "tryPushTwoWordFrames"):
            self.assertIn(name, s)
        self.assertIn("rollbackPush", s)
        # Cold two-arg arms ride the exact pair reserve, not hand reserves.
        for helper in ("tryPushTwoRefFrames", "tryPushWordRefFrames", "tryPushTwoWordFrames"):
            self.assertIn(helper, a)
        self.assertNotIn("if (!f.reserve(0, 4))", a)
        # Pap capacity fault precedes speculation in both saturating arms.
        for probe in ("tryDirectWordKnown(f, this", "tryDirectRefKnown(f, this"):
            head = p.split(probe)[0]
            self.assertIn("Abi.REGISTER_CAPACITY", head.rsplit("apply1", 1)[-1])
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Xverify:all", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}",
                            "ghcjvm.rts.W291Check"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w291.reg-refvoid-at-limit", "ok w291.reg-wordvoid-at-limit",
                  "ok w291.pos-twoframe", "ok w291.pos-thunk-enter", "ok w291.pos-pap-sat",
                  "ok w291.neg-twoframe-refusal", "ok w291.neg-fused-rollback",
                  "ok w291.neg-capacity-fault", "w291 all cases passed"):
            self.assertIn(m, p.stdout)
