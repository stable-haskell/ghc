#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w287-e13: fused frame traffic + Pap-first apply2 entries.

Pre-fix: Pap two-argument oversaturation pushed the surplus frame as
pushW/pushR + pushContinuation (2 dispatches, 2 checking branches, 2 rsp/rhw
updates); Pap.enterFromStack drained each frame as popR discard + popR/popW
(2 causal truncates); Apply.applyRR/RW/WR/WW tested Thunk then re-tested Pap
inside asPap on every settled-Pap call. Fix (Note [W287 ...] in Pap/Apply/
Stack): Pap oversaturation pushes via the fused Stack push*Frame API,
enterFromStack drains via fused pop*Frame, and the four untyped two-argument
entries dispatch Pap-first with verbatim *Cold twins. Every oversaturation
arm keeps its single upfront reserve, so overflow/spill and safepoint
placement are unchanged (INV-STACK-001..005). Regression: pre-fix shapes fail
the structural + fused-count legs. Positive (+): Pap undersaturation,
oversaturation frame/fuel/depth exactness, saturation drain incl. void
discard, thunk ENTER preserved. Negative (-): tiny-limit reserve failure
mutates nothing, formal-0 and non-function targets fault via the cold twins.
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
public final class W287Check {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n);
  }
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n) { self = Info.block(this, 0, Abi.FUNCTION, n, 0, 0, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  public static void main(String[] a) {
    Info fun = Info.blockWithFormal(new DoneCode("f"), 0, Abi.FUNCTION, "f", 0, 0, 8, 8, 0);
    // Positive: Pap-first undersaturation folds both args into one Pap.
    Fiber f = new Fiber(100000L, 100000, false);
    int st = Apply.applyRR(f, new Pap.C0(fun, 4), "a0", "a1");
    Pap folded = (Pap) f.r[0];
    ok("w287.papfirst-under", st == Abi.RETURN && folded.arityLeft == 2
        && "a0".equals(Apply.refAt(folded, 0)) && "a1".equals(Apply.refAt(folded, 1)));
    // Positive: oversaturation pushes ONE fused frame (framesPushed delta 1).
    Fiber fo = new Fiber(100000L, 100000, false);
    long fp0 = fo.framesPushed;
    st = Apply.applyRR(fo, new Pap.C0(fun, 1), "a0", "a1");
    ok("w287.oversat-rr", st == Abi.CONTINUE && fo.next == fun && "a0".equals(fo.r[0])
        && fo.depthRefs() == 2 && fo.framesPushed - fp0 == 1 && "a1".equals(fo.popRefFrame()));
    Fiber fw = new Fiber(100000L, 100000, false);
    fp0 = fw.framesPushed;
    st = Apply.applyWW(fw, new Pap.C0(fun, 1), 5L, 6L);
    ok("w287.oversat-ww", st == Abi.CONTINUE && fw.w[0] == 5L && fw.depthWords() == 1
        && fw.depthRefs() == 1 && fw.framesPushed - fp0 == 1 && fw.popWordFrame() == 6L);
    // Positive: saturation drain pops lane frames fused, discards void Info.
    Fiber fd = new Fiber(100000L, 100000, false);
    fd.pushWordFrame(11L, ApplyFrame.word());
    fd.pushContinuation(ApplyFrame.voidFrame());
    fd.pushRefFrame("x", ApplyFrame.ref());
    st = Pap.enterFromStack(fd, new Pap.C0(fun, 4), Apply.HEAD_WORD, 7L, null);
    ok("w287.drain", st == Abi.CONTINUE && fd.w[0] == 7L && fd.w[1] == 11L
        && "x".equals(fd.r[0]) && fd.depthRefs() == 0 && fd.depthWords() == 0);
    // Positive: thunk cold twin still pushes both frames and ENTERs.
    Thunk t = Thunk.of0(Info.thunk(new DoneCode("t"), 0, "t"));
    st = Apply.applyRR(fd, t, "a0", "a1");
    ok("w287.thunk-enter", st == Abi.ENTER && fd.r[0] == t && fd.depthRefs() == 4);
    fd.popRefFrame(); fd.popRefFrame();
    // Negative: reserve failure at a full logical limit mutates nothing.
    Fiber ft = new Fiber(100000L, 8, false);
    for (int i = 0; i < 4; i++) ft.pushRefFrame("p" + i, ApplyFrame.ref());
    st = Apply.applyWW(ft, new Pap.C0(fun, 1), 5L, 6L);
    ok("w287.neg-reserve", st == Abi.RAISE && ft.depthWords() == 0 && ft.depthRefs() == 8);
    // Negative: formal-0 and non-function targets fault via the cold twins.
    Info zero = Info.blockWithFormal(new DoneCode("z"), 0, Abi.FUNCTION, "z", 0, 0, 0, 0, 0);
    ok("w287.neg-formal0", Apply.applyRR(f, zero, "a", "b") == Abi.FAULT);
    ok("w287.neg-nonfunction", Apply.applyWW(f, "nope", 1L, 2L) == Abi.FAULT);
    System.out.println("w287 all cases passed");
  }
}
"""
def _sizes() -> dict[str, int]:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(RTS_CP), "ghcjvm.rts.Apply",
                          "ghcjvm.rts.Pap"], capture_output=True, text=True, timeout=120).stdout
    sizes: dict[str, int] = {}
    cur = None
    for line in out.splitlines():
        s = line.strip()
        if not line[:1].isspace():
            cur = None
        elif s and s[0].isdigit() and ":" in s and cur:
            sizes[cur] = max(sizes[cur], int(s.split(":", 1)[0]))
        elif s.endswith(";") and "(" in s and not s[0].isdigit():
            cur = s.split("(", 1)[0].split()[-1]; sizes.setdefault(cur, 0)
    return sizes
class W287Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Apply.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w287-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W287Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        a, p, s = (x.read_text(encoding="utf-8") for x in (APPLY, PAP, STACK))
        self.assertIn("Note [W287 Pap-First Two-Argument Entries]", a)
        self.assertIn("Note [W287 Fused Oversaturation and Drain Frame Traffic]", p)
        self.assertIn("W287 contract", s)
        for cold in ("applyRRCold", "applyRWCold", "applyWRCold", "applyWWCold"):
            self.assertIn(cold, a)
        self.assertNotIn("f.pushW(w1);", p); self.assertNotIn("f.pushR(r1);", p)
        self.assertEqual(p.count("f.pushWordFrame("), 2); self.assertEqual(p.count("f.pushRefFrame("), 2)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_bytecode(self) -> None:
        sizes = _sizes()
        for n in ("applyRR", "applyRW", "applyWR", "applyWW", "enterFromStack"):
            self.assertIn(n, sizes); self.assertLessEqual(sizes[n], 325, n)
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W287Check"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w287.papfirst-under", "ok w287.oversat-rr", "ok w287.oversat-ww",
                  "ok w287.drain", "ok w287.thunk-enter", "ok w287.neg-reserve",
                  "ok w287.neg-formal0", "ok w287.neg-nonfunction", "w287 all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
