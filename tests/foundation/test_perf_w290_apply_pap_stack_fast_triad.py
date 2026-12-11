#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w290-e06: Apply/Pap/Stack fast framing + capacity guards.
Pre-fix: typed apply2** duplicated the cold Thunk/asPap path (no Pap-first
shortcut); enterFromStack refused on the conservative wIdx+arityLeft bound
even when the exact lane image fits REGISTER_CAPACITY; Stack fused-push
defaults had no reserve guard. Fix: typed entries delegate to the untyped
Pap-first bodies; enterSaturated* are the one cascade shared with
Pap.apply2**; enterFromStack pre-scans exact final lanes; Stack.tryPush*
reserve once before any push (single-frame sites keep atomic refusal).
Regression: void-heavy exact-fit drain + source-shape counts.
Positive (+): exact-fit saturation, typed Pap/Info saturation and
oversaturation framing, stub tryPush success.
Negative (-): exact-overflow drain refuses with stack untouched, stub
tryPush refusal pushes nothing, tiny-limit oversaturation faults clean.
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
public final class W290Check {
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n, int formal) { self = Info.blockWithFormal(this, 0, Abi.FUNCTION, n, 0, 0, formal, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  private static final class StubStack implements Stack {
    int dr, dw; boolean canReserve = true;
    public boolean reserve(int w, int r) { return canReserve; }
    public void pushW(long v) { dw++; } public void pushR(Object o) { dr++; }
    public void pushInfo(Info i) { dr++; } public void pushContinuation(Info i) { dr++; }
    public long popW() { dw--; return 0L; } public Object popR() { dr--; return null; }
    public Info topInfo() { return null; }
    public int depthWords() { return dw; } public int depthRefs() { return dr; } public String summary() { return "stub"; }
  }
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  private static Fiber fiber() { return new Fiber(100000L, 100000, false); }
  public static void main(String[] a) {
    Info fun = new DoneCode("f", 20).info(0);
    // Regression: exact-fit drain. Old bound 0+260 > 256 refused; exact
    // image is 1 word + 0 refs (259 void frames take no lane), so it enters.
    Fiber f = fiber(); f.reserve(0, 259);
    for (int i = 0; i < 259; i++) f.pushInfo(ApplyFrame.voidFrame());
    int st = Apply.drainApply(f, new Pap.C0(fun, 260), Apply.HEAD_WORD, 42L, null);
    ok("w290.exact-fit-voids", st == Abi.CONTINUE && f.next == fun && f.w[0] == 42L
        && f.depthRefs() == 0 && f.depthWords() == 0);
    // Positive: mixed exact fit (head word + word/ref/void frames).
    Fiber fm = fiber();
    fm.pushInfo(ApplyFrame.voidFrame()); fm.pushRefFrame("r", ApplyFrame.ref());
    fm.pushWordFrame(9L, ApplyFrame.word());
    int stm = Apply.drainApply(fm, new Pap.C0(fun, 4), Apply.HEAD_WORD, 7L, null);
    ok("w290.exact-fit-mixed", stm == Abi.CONTINUE && fm.w[0] == 7L
        && fm.w[1] == 9L && "r".equals(fm.r[0]) && fm.depthRefs() == 0 && fm.depthWords() == 0);
    // Positive: typed two-arg entries saturate Pap and bare-Info targets.
    Fiber ft = fiber();
    int stt = Apply.apply2WW(ft, new Pap.C0(fun, 2), 3L, 4L);
    ok("w290.typed-pap-sat", stt == Abi.CONTINUE && ft.w[0] == 3L && ft.w[1] == 4L && ft.next == fun);
    Info fun2 = new DoneCode("g", 2).info(0);
    Fiber fi = fiber();
    int sti = Apply.apply2WR(fi, fun2, 5L, "x");
    ok("w290.typed-info-sat", sti == Abi.CONTINUE && fi.w[0] == 5L && "x".equals(fi.r[0]) && fi.next == fun2);
    // Positive: Pap.apply2RR oversaturation pushes one guarded frame, enters with head.
    Fiber fo = fiber();
    int sto = new Pap.C0(fun, 1).apply2RR(fo, "a", "b");
    ok("w290.pap-oversat", sto == Abi.CONTINUE && "a".equals(fo.r[0]) && fo.depthRefs() == 2);
    // Positive: Stack.tryPush* reserve-then-push on a permissive stub.
    StubStack ss = new StubStack();
    boolean pushed = ss.tryPushRefFrame("v", ApplyFrame.ref()) && ss.tryPushWordFrame(1L, ApplyFrame.word())
        && ss.tryPushContinuation(ApplyFrame.voidFrame());
    ok("w290.trypush-ok", pushed && ss.dr == 4 && ss.dw == 1);
    // Negative: exact-overflow drain refuses (-1) with the stack untouched.
    Fiber fx = fiber(); fx.reserve(260, 299);
    for (int i = 0; i < 260; i++) fx.pushWordFrame((long) i, ApplyFrame.word());
    for (int i = 0; i < 39; i++) fx.pushInfo(ApplyFrame.voidFrame());
    int stx = Apply.drainApply(fx, new Pap.C0(fun, 300), Apply.HEAD_WORD, 1L, null);
    ok("w290.neg-exact-overflow", stx == -1 && fx.depthWords() == 260 && fx.depthRefs() == 299);
    // Negative: tryPush* refusal pushes nothing on either lane.
    StubStack sb = new StubStack(); sb.canReserve = false;
    boolean refused = !sb.tryPushRefFrame("v", ApplyFrame.ref()) && !sb.tryPushWordFrame(1L, ApplyFrame.word())
        && !sb.tryPushContinuation(ApplyFrame.voidFrame());
    ok("w290.neg-trypush", refused && sb.dr == 0 && sb.dw == 0);
    // Negative: tiny stack limit makes oversaturation fault before any push.
    Fiber fl = new Fiber(100000L, 1, false);
    int stl = new Pap.C0(fun, 1).apply2RR(fl, "a", "b");
    ok("w290.neg-limit-oversat", stl == Abi.RAISE && fl.depthRefs() == 0 && fl.depthWords() == 0);
    System.out.println("w290 all cases passed");
  }
}
"""

class W290Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Apply.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W290Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_shape(self) -> None:
        a, p, s = (x.read_text(encoding="utf-8") for x in (APPLY, PAP, STACK))
        # Typed apply2** delegate once to the Pap-first untyped bodies: each
        # indirection peak now appears only in the untyped cold twin.
        for peak, want in (("resolveIndirectionPap(f, thunk, 2, 3)", 1),
                           ("resolveIndirectionPap(f, thunk, 0, 5)", 1),
                           ("resolveIndirectionPap(f, thunk, 1, 4)", 2)):
            self.assertEqual(a.count(peak), want, peak)
        self.assertIn("return applyWW(f, fn, w0, w1);", a)
        self.assertIn("return applyRR(f, fn, r0, r1);", a)
        # One saturation cascade: Pap.apply2** ride Apply.enterSaturated*.
        self.assertNotIn("private static int enterSaturatedWW", a)
        self.assertIn("return Apply.enterSaturatedWW(f, this, w0, w1);", p)
        self.assertIn("return Apply.enterSaturatedRR(f, this, r0, r1);", p)
        # Capacity guards live on Stack; exact-fit scan lives in Pap.
        for name in ("tryPushRefFrame", "tryPushWordFrame", "tryPushContinuation"):
            self.assertIn(name, s)
        self.assertNotIn("wIdx + pap.arityLeft", p)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Xverify:all", "-Dghcjvm.fastRuntime=true",
                            "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W290Check"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w290.exact-fit-voids", "ok w290.exact-fit-mixed", "ok w290.typed-pap-sat",
                  "ok w290.typed-info-sat", "ok w290.pap-oversat", "ok w290.trypush-ok",
                  "ok w290.neg-exact-overflow", "ok w290.neg-trypush", "ok w290.neg-limit-oversat",
                  "w290 all cases passed"):
            self.assertIn(m, p.stdout)
