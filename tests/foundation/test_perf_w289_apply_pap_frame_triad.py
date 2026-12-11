#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w289-e06: Apply/Pap/Stack zero-scratch curried folds.
Pre-fix: k>=5 fold allocated 3 scratch arrays and faulted half-drained;
k=4 allocated a holder per frame; Pap tails used virtual lane readers;
Stack fused-pop defaults popped blind. Fix: read-only pre-pass proves
shape+depths, pops store into exact final lanes (canonical reps <=8,
element fill past it); Pap tails ride Apply's
Regression: scratch gone from source + bytecode. Positive (+): k=6 mixed,
k=4 scalar, >8 long-reps folds; N-pap growth + saturated package.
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
public final class W289Check {
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n, int formal) { self = Info.blockWithFormal(this, 0, Abi.FUNCTION, n, 0, 0, formal, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  private static final class StubStack implements Stack {
    int dr, dw, pops;
    public boolean reserve(int w, int r) { return true; }
    public void pushW(long v) { dw++; } public void pushR(Object o) { dr++; }
    public void pushInfo(Info i) { dr++; } public void pushContinuation(Info i) { dr++; }
    public long popW() { pops++; dw--; return 0L; } public Object popR() { pops++; dr--; return null; }
    public Info topInfo() { return null; }
    public int depthWords() { return dw; } public int depthRefs() { return dr; } public String summary() { return "stub"; }
  }
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  private static Fiber fiber() { return new Fiber(100000L, 100000, false); }
  public static void main(String[] a) {
    Info fun = new DoneCode("f", 20).info(0);
    // Positive: k=6 mixed fold (general arm), canonical reps (total 6).
    Fiber f = fiber();
    f.pushWordFrame(30L, ApplyFrame.word()); f.pushRefFrame("r2", ApplyFrame.ref());
    f.pushInfo(ApplyFrame.voidFrame()); f.pushWordFrame(10L, ApplyFrame.word());
    f.pushRefFrame("r1", ApplyFrame.ref()); f.pushWordFrame(99L, ApplyFrame.word());
    int st = Apply.drainApply(f, new Pap.C0(fun, 10), Apply.HEAD_REF, 0L, "head");
    ok("w289.k6-fold", st == Abi.RETURN && f.r[0] instanceof Pap grown && grown.arityLeft == 3
        && "head".equals(Apply.refAt(grown, 0)) && "r1".equals(Apply.refAt(grown, 1)) && "r2".equals(Apply.refAt(grown, 2))
        && Apply.wordAt(grown, 0) == 99L && Apply.wordAt(grown, 1) == 10L && Apply.wordAt(grown, 2) == 30L
        && grown.argReps().length == 6 && f.depthRefs() == 0 && f.depthWords() == 0);
    // Positive: k=4 scalar fold (no holder objects), word lanes in pop order.
    Fiber f4 = fiber();
    for (long v : new long[] {40L, 30L, 20L, 10L}) f4.pushWordFrame(v, ApplyFrame.word());
    int st4 = Apply.drainApply(f4, new Pap.C0(fun, 8), Apply.HEAD_WORD, 99L, null);
    ok("w289.k4-fold", st4 == Abi.RETURN && f4.r[0] instanceof Pap g4 && g4.arityLeft == 3
        && Apply.wordAt(g4, 0) == 99L && Apply.wordAt(g4, 1) == 10L
        && Apply.wordAt(g4, 2) == 20L && Apply.wordAt(g4, 3) == 30L && Apply.wordAt(g4, 4) == 40L);
    // Positive: >8 total reps ride the element-fill arm on an N source.
    Pap src = Pap.ofN(new Pap.W1(fun, 7L, 12).info(), fun, new long[] {1L, 2L},
        new Object[] {"a", "b"}, new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_REF, Abi.REP_REF}, 14);
    Fiber fl = fiber();
    for (int i = 1; i <= 6; i++) fl.pushRefFrame("x" + i, ApplyFrame.ref());
    int stl = Apply.drainApply(fl, src, Apply.HEAD_WORD, 77L, null);
    ok("w289.long-reps", stl == Abi.RETURN && fl.r[0] instanceof Pap gl && gl.arityLeft == 7
        && gl.argReps().length == 11 && Apply.wordAt(gl, 2) == 77L
        && "a".equals(Apply.refAt(gl, 0)) && "x6".equals(Apply.refAt(gl, 2))
        && "x1".equals(Apply.refAt(gl, 7)));
    // Positive: Pap general + saturated tails keep exact lane images.
    Object grownN = Pap.ofN(src.info(), fun, new long[] {5L}, new Object[] {"x"},
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 3).applyWord(6L);
    Object sat = new Pap.W1(fun, 7L, 1).applyWord(8L);
    ok("w289.pap-tails", grownN instanceof Pap gn && Apply.wordAt(gn, 0) == 5L && Apply.wordAt(gn, 1) == 6L
        && "x".equals(Apply.refAt(gn, 0)) && gn.arityLeft == 2
        && sat instanceof Pap.Saturated s && s.words()[0] == 7L && s.words()[1] == 8L);
    // Negative: word markers with no word slots refuse before any pop.
    Fiber fb = fiber();
    for (int i = 0; i < 5; i++) fb.pushInfo(ApplyFrame.word());
    boolean refused = false;
    try { Apply.drainApply(fb, new Pap.C0(fun, 12), Apply.HEAD_REF, 0L, "h"); }
    catch (IllegalStateException e) { refused = "drained ApplyFrame run is malformed or under-depth".equals(e.getMessage()); }
    ok("w289.neg-malformed", refused && fb.depthRefs() == 5 && fb.depthWords() == 0);
    // Negative: fused-pop defaults refuse under-depth with zero pops.
    StubStack stub = new StubStack(); stub.dr = 1; stub.dw = 0;
    boolean r1 = false, r2 = false;
    try { stub.popRefFrame(); } catch (IllegalStateException e) { r1 = true; }
    try { stub.popWordFrame(); } catch (IllegalStateException e) { r2 = true; }
    ok("w289.neg-stack", r1 && r2 && stub.pops == 0 && stub.dr == 1);
    System.out.println("w289 all cases passed");
  }
}
"""

def _general_block() -> str:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(RTS_CP), "ghcjvm.rts.Apply"],
                         capture_output=True, text=True, timeout=120).stdout
    block, on = [], False
    for line in out.splitlines():
        if "combineDrainedGeneral(" in line and line.startswith("  "):
            on = True
        elif on and line.strip() == "":
            break
        if on:
            block.append(line)
    return "\n".join(block)

class W289Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Apply.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W289Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_shape(self) -> None:
        a, p, s = (x.read_text(encoding="utf-8") for x in (APPLY, PAP, STACK))
        for banned in ("new int[k]", "new long[k]", "new Object[k]"):
            self.assertNotIn(banned, a, banned)
        self.assertIn("Apply.wordCountOf(this)", p); self.assertIn("Apply.infoOf(this)", p)
        self.assertIn("fusedPopUnderflow", s)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_regression_bytecode(self) -> None:
        block = _general_block()
        self.assertTrue(block, "combineDrainedGeneral found")
        self.assertNotIn("newarray", block); self.assertNotIn("anewarray", block)

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Xverify:all", "-Dghcjvm.fastRuntime=true",
                            "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W289Check"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w289.k6-fold", "ok w289.k4-fold", "ok w289.long-reps", "ok w289.pap-tails",
                  "ok w289.neg-malformed", "ok w289.neg-stack", "w289 all cases passed"):
            self.assertIn(m, p.stdout)
