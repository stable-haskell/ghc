#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w294-e02: Apply/Pap/Stack/Thunk inline-budget slimming.
Pre-fix: lane tables carried TAG_N arms (88/155B), infoOf (71B) a 9-arm
switch, installCaptures sat at 323B re-casting per field, extend*Flat
(267B) carried mixed arms, applyWord/Ref (150B) cold adopt tails,
enterSaturated* duplicated tails, Stack pairs duplicated rollback,
forceDirect duplicated its settled-Con tail. Fix: outline cold arms to
twins, single-cast locals, tag-range infoOf, shared tails. Behavior,
order, faults byte-identical. Regression: shape asserts fail pre-fix.
Positive (+): flat installs, mixed extends, N adopt, settled force.
Negative (-): capacity fault, lane OOB, force RETURN, pair atomicity."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.util.ArrayList;
public final class W294Check {
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n, int wa, int ra, int formal) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, n, wa, ra, formal, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  private static final class StubStack implements Stack {
    int dr, dw; boolean canReserve = true;
    final ArrayList<String> pushes = new ArrayList<>();
    public boolean reserve(int w, int r) { return canReserve; }
    public void pushW(long v) { dw++; pushes.add("W"); }
    public void pushR(Object o) { dr++; pushes.add("R"); }
    public void pushInfo(Info i) { dr++; pushes.add("I"); }
    public void pushContinuation(Info i) { dr++; pushes.add("I"); }
    public long popW() { dw--; return 0L; } public Object popR() { dr--; return null; }
    public Info topInfo() { return null; }
    public int depthWords() { return dw; } public int depthRefs() { return dr; }
    public String summary() { return "stub"; }
  }
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  private static Fiber fiber() { return new Fiber(100000L, 100000, false); }
  public static void main(String[] a) {
    Info fun = new DoneCode("f", 0, 0, 4).info(0);
    // Regression: two-arg saturation tails (WW clears stale r0 at rLen 0).
    Fiber fw = fiber(); fw.r[0] = "stale";
    int sw = Apply.applyWW(fw, new Pap.C0(fun, 2), 3L, 4L);
    ok("w294.reg-sat-ww", sw == Abi.CONTINUE && fw.w[0] == 3L && fw.w[1] == 4L
        && fw.r[0] == null && fw.next == fun);
    Fiber fr = fiber();
    int sr = Apply.applyRR(fr, new Pap.W1(fun, 9L, 2), "x", "y");
    ok("w294.reg-sat-rr", sr == Abi.CONTINUE && fr.w[0] == 9L
        && "x".equals(fr.r[0]) && "y".equals(fr.r[1]) && fr.next == fun);
    Fiber fwr = fiber();
    int swr = Apply.applyWR(fwr, new Pap.R1(fun, "cap", 2), 5L, "z");
    ok("w294.reg-sat-wr", swr == Abi.CONTINUE && fwr.w[0] == 5L
        && "cap".equals(fwr.r[0]) && "z".equals(fwr.r[1]));
    // Regression: mixed flat extends (W1R1 + word -> W2R1; W1R1 + ref -> W1R2).
    Object step = new Pap.C0(fun, 5).applyWord(1L);
    step = ((Pap) step).applyRef("r0");
    Object mixed = ((Pap) step).applyWord(2L);
    ok("w294.reg-extend-word-mixed", mixed instanceof Pap.W2R1 p && p.w0 == 1L && p.w1 == 2L
        && "r0".equals(p.r0) && p.arityLeft == 2 && p.argReps().length == 3);
    Object mixed2 = ((Pap) step).applyRef("r1");
    ok("w294.reg-extend-ref-mixed", mixed2 instanceof Pap.W1R2 q && q.w0 == 1L
        && "r0".equals(q.r0) && "r1".equals(q.r1) && q.arityLeft == 2);
    // Positive: N-shape lane tables + general adopt tail.
    Pap np = new Pap.N(Pap.derivedInfo(fun), fun, new long[] {9L}, new Object[] {"c"},
        new byte[] {0, 1}, 3);
    Object grown = np.applyWord(10L);
    ok("w294.pos-n-adopt", grown instanceof Pap p && p.arityLeft == 2
        && Apply.wordCountOf(p) == 2 && Apply.refCountOf(p) == 1
        && Apply.wordAt(p, 0) == 9L && Apply.wordAt(p, 1) == 10L
        && "c".equals(Apply.refAt(p, 0)) && Apply.argRepsOf(p).length == 3);
    ok("w294.pos-n-info", Apply.infoOf(np) == np.info() && Apply.infoOf(np) == Pap.derivedInfo(fun));
    // Positive: settled-Con direct force pops the frame, returns MIN_VALUE.
    Con con = Con.of0(7);
    Thunk t = Thunk.of0(Info.thunk(new DoneCode("t", 0, 0, 0), 0, "t")); t.publish(con);
    Info cont = new DoneCode("cont", 0, 0, 0).info(0);
    Fiber ff = fiber(); ff.pushContinuation(cont);
    int sf = Thunk.forceDirect(ff, t, cont, ff.depthRefs());
    ok("w294.pos-force-settled", sf == Integer.MIN_VALUE && ff.r[0] == con && ff.depthRefs() == 0);
    // Negative: depth mismatch returns RETURN, frame NOT popped, r0 = Con.
    Thunk t2 = Thunk.of0(Info.thunk(new DoneCode("t2", 0, 0, 0), 0, "t2")); t2.publish(con);
    Fiber fm = fiber(); fm.pushContinuation(cont);
    int sm = Thunk.forceDirect(fm, t2, cont, fm.depthRefs() + 1);
    ok("w294.neg-force-mismatch", sm == Abi.RETURN && fm.r[0] == con && fm.depthRefs() == 1);
    // Negative: over-capacity saturation faults clean; lane OOB throws.
    Pap big = new Pap.N(Pap.derivedInfo(fun), fun, new long[257], new Object[0], new byte[257], 1);
    Fiber fx = fiber(); fx.pushR("keep");
    int sx = big.apply1W(fx, 1L);
    boolean oob = false;
    try { Apply.wordAt(np, 5); } catch (IndexOutOfBoundsException e) { oob = true; }
    ok("w294.neg-capacity-oob", sx == Abi.FAULT && fx.next == null && fx.depthRefs() == 1 && oob);
    // Negative: pair-push refusal writes nothing.
    StubStack sb = new StubStack(); sb.canReserve = false;
    boolean refused = !sb.tryPushTwoWordFrames(1L, ApplyFrame.word(), 2L, ApplyFrame.word());
    ok("w294.neg-pair-refusal", refused && sb.dr == 0 && sb.dw == 0 && sb.pushes.isEmpty());
    System.out.println("w294 all cases passed");
  }
}
"""
def _seg(text: str, lo: str, hi: str) -> str: return text.split(lo)[1].split(hi)[0]
class W294Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Apply.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w294-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W294Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        a = (SRC / "Apply.java").read_text(encoding="utf-8")
        p = (SRC / "Pap.java").read_text(encoding="utf-8")
        s = (SRC / "Stack.java").read_text(encoding="utf-8")
        t = (SRC / "Thunk.java").read_text(encoding="utf-8")
        for name in ("wordCountSlow", "refCountSlow", "argRepsSlow", "finishSaturated"): self.assertIn(name, a)
        self.assertNotIn("case Pap.TAG_N -> ((Pap.N) pap).words.length", a); self.assertNotIn("case Pap.TAG_N -> ((Pap.N) pap).refs.length", a)
        for name in ("extendWordFlatMixed", "extendRefFlatMixed", "applyWordGeneral", "applyRefGeneral"): self.assertIn(name, p)
        self.assertNotIn("((W2R2) this).w0", p); self.assertNotIn("((W2R2) pap).w0", p)
        self.assertGreaterEqual(s.count("throw rollbackPush(w0, r0, e)"), 6)
        seg = _seg(t, "public static int forceDirect(Fiber", "private static int forceDirectBodySlow(")
        self.assertEqual(seg.count("leaveDirect"), 3)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Dghcjvm.fastRuntime=true", "-Xverify:all",
                            "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W294Check"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w294.reg-sat-ww", "ok w294.reg-sat-rr", "ok w294.reg-sat-wr",
                  "ok w294.reg-extend-word-mixed", "ok w294.reg-extend-ref-mixed",
                  "ok w294.pos-n-adopt", "ok w294.pos-n-info", "ok w294.pos-force-settled",
                  "ok w294.neg-force-mismatch", "ok w294.neg-capacity-oob",
                  "ok w294.neg-pair-refusal", "w294 all cases passed"):
            self.assertIn(m, p.stdout)
