#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w280-s4c: hot Apply/Thunk loops under FreqInlineSize.

Pre-fix (measured code_length): forceDirect 311B, forceForApplyDirect
313B, enterForCaseReturnSlow 322B, combineDrained1 295B, combineDrained4
284B -- inside C2's 325B FreqInlineSize but with no headroom to inline into generated callers.
Fix is pure code motion: Note [W280
Direct-Force Inline Budget] outlines the shared gate prefix
(directForceGateClosed) + settled-stack predicate (settledStackIntact) and folds ENTER declines into the shared tail;
combineDrained1's tail rides foldDrained (void lanes, aritySub 2); combineDrained4's pops ride popDrainedFrame. Slot reads stay the single slotAcquireOf getAcquire
pairing with the release store (INV-RTS-004); stack traffic stays on
the explicit Fiber stack (INV-STACK-001/002/003). Post-fix hot entries
<=260B (80% of 325B): 234/225/231/91/128B resp. Regression: pre-fix
shapes fail structural + <=260B legs. Positive (+): settled-Con/Pap
direct force, case return, k=1/k=4 folds exact. Negative (-): closed
gate (fuel/checking/non-Thunk) and disturbed-stack declines keep
statuses, r[0], grant balance.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
APPLY = ROOT / "jvm/rts/src/ghcjvm/rts/Apply.java"; THUNK = ROOT / "jvm/rts/src/ghcjvm/rts/Thunk.java"
RTS_CP = ROOT / ".build/jvm/rts"
BUDGET = 260
JAVA = r"""package ghcjvm.rts;
public final class W280Check {
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n) { self = Info.block(this, 0, Abi.FUNCTION, n, 0, 0, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  private static Thunk claimed(Fiber f, String n) {
    Thunk t = Thunk.of0(Info.thunk(new DoneCode(n), 0, n));
    if (!t.tryClaimUnevaluated(f)) throw new AssertionError("claim"); return t; }
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  public static void main(String[] a) {
    Info ret = Info.block(new DoneCode("ret"), 0, Abi.RETURN_POINT, "ret", 0, 0, 0, 0);
    Info fun = Info.blockWithFormal(new DoneCode("f"), 0, Abi.FUNCTION, "f", 0, 0, 8, 0, 0);
    Con con = new Con.W1(Info.constructor("C", 0, new byte[] {Abi.REP_INT}), 42L);
    Pap pap = new Pap.W1(fun, 7L, 1);
    Fiber f = new Fiber(100000L, 100000, false);
    Thunk tc = claimed(f, "tc"); tc.publish(con);
    ok("w280.slot-pairing", tc.payload() == con && tc.stateAcquire() == Thunk.INDIRECTION);
    f.pushContinuation(ret);
    int d0 = f.stackDepthRefs();
    ok("w280.forceDirect", Thunk.forceDirect(f, tc, ret, d0) == Integer.MIN_VALUE
        && f.r[0] == con && f.stackDepthRefs() == d0 - 1 && f.directDepth == 0);
    Thunk tp = claimed(f, "tp"); tp.publish(pap);
    f.pushWordFrame(99L, ApplyFrame.word()); int d1 = f.stackDepthRefs(); Info top1 = f.topInfo();
    ok("w280.forceForApply", Thunk.forceForApplyDirect(f, tp, top1, d1) == Integer.MIN_VALUE
        && f.r[0] == pap && f.stackDepthRefs() == d1 && f.directDepth == 0);
    ok("w280.disturbed-apply", Thunk.forceForApplyDirect(f, tp, ret, d1 + 5) == Abi.ENTER
        && f.r[0] == tp && f.directDepth == 0);
    f.popR(); f.popW(); f.pushContinuation(ret);
    ok("w280.caseReturn", Thunk.enterForCaseReturn(f, tc) == Abi.RETURN && f.r[0] == con
        && Thunk.enterForCaseReturn(f, con) == Abi.RETURN && f.r[0] == con && f.directDepth == 0);
    ok("w280.disturbed-case", Thunk.forceDirect(f, tc, ret, d0 + 9) == Abi.RETURN
        && f.r[0] == con && f.directDepth == 0);
    Fiber fg = new Fiber(100000L, 100000, false); fg.fuel = 1;
    ok("w280.neg-fuel", Thunk.forceDirect(fg, tc, ret, 0) == Abi.ENTER && fg.r[0] == tc
        && Thunk.forceForApplyDirect(fg, tp, top1, 0) == Abi.ENTER && fg.directDepth == 0);
    Fiber fc = new Fiber(100000L, 100000, true);
    ok("w280.neg-checking-nonthunk", Thunk.forceDirect(fc, tc, ret, 0) == Abi.ENTER
        && Thunk.forceDirect(fc, con, ret, 0) == Abi.ENTER && fc.r[0] == con && fc.directDepth == 0);
    Fiber fd = new Fiber(100000L, 100000, false);
    Pap base1 = new Pap.W1(fun, 7L, 4); fd.pushRefFrame("tag", ApplyFrame.ref());
    Pap r1 = Apply.combineDrained(fd, base1, Apply.HEAD_WORD, 5L, null, 1);
    ok("w280.fold1", Apply.wordAt(r1, 0) == 7L && Apply.wordAt(r1, 1) == 5L && Apply.refAt(r1, 0) == "tag" && r1.arityLeft == 2 && fd.stackDepthRefs() == 0);
    Pap base4 = new Pap.W1(fun, 7L, 8);
    fd.pushWordFrame(11L, ApplyFrame.word()); fd.pushWordFrame(22L, ApplyFrame.word()); fd.pushWordFrame(33L, ApplyFrame.word()); fd.pushWordFrame(44L, ApplyFrame.word());
    Pap r4 = Apply.combineDrained(fd, base4, Apply.HEAD_WORD, 5L, null, 4);
    ok("w280.fold4", Apply.wordAt(r4, 0) == 7L && Apply.wordAt(r4, 1) == 5L && Apply.wordAt(r4, 2) == 44L
        && Apply.wordAt(r4, 3) == 33L && Apply.wordAt(r4, 4) == 22L && Apply.wordAt(r4, 5) == 11L
        && r4.arityLeft == 3 && fd.stackDepthRefs() == 0);
    System.out.println("w280 all cases passed");
  }
}
"""

def _sizes() -> dict[str, int]:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(RTS_CP), "ghcjvm.rts.Apply",
                          "ghcjvm.rts.Thunk", "ghcjvm.rts.Fiber", "ghcjvm.rts.Stack"],
                         capture_output=True, text=True, timeout=120).stdout
    sizes: dict[str, int] = {}
    cur = None
    for line in out.splitlines():
        s = line.strip()
        if not line[:1].isspace():
            cur = None
        elif s and s[0].isdigit() and ":" in s and cur:
            sizes[cur] = max(sizes[cur], int(s.split(":", 1)[0]))
        elif s.endswith(";") and "(" in s and not s[0].isdigit():
            cur = s.split("(", 1)[0].split()[-1]
            sizes.setdefault(cur, 0)
    return sizes

HOT = ("forceDirect", "forceForApplyDirect", "enterForCaseReturnSlow", "enterForCaseReturn",
       "combineDrained", "combineDrained1", "combineDrained2", "combineDrained3",
       "combineDrained4", "drainApply", "resolveIndirectionPap", "peekIndirectionPap",
       "applyWord", "applyRef", "applyVoid", "applyRefVoid", "applyWordVoid",
       "wordAt", "refAt", "payload", "slotAcquireOf", "pushRefFrame", "popRefFrame")

class W280Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Apply.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W280Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_shape(self) -> None:
        a, t = APPLY.read_text(encoding="utf-8"), THUNK.read_text(encoding="utf-8")
        self.assertIn("Note [W280 Direct-Force Inline Budget]", t)
        self.assertEqual(t.count("directForceGateClosed(f)"), 3)
        self.assertEqual(t.count("settledStackIntact(f,"), 3)
        self.assertEqual(t.count("break; //"), 8)
        self.assertIn("popDrainedFrame(f, refFrame, wordFrame)", a)
        self.assertEqual(a.count("popDrainedFrame(f, refFrame, wordFrame)"), 4)
        self.assertIn("HEAD_VOID, 0L, null, HEAD_VOID, 0L, null, 2", a)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_regression_bytecode(self) -> None:
        sizes = _sizes()
        for n in HOT:
            self.assertIn(n, sizes); self.assertLessEqual(sizes[n], BUDGET, n)

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Xverify:all", "-Dghcjvm.fastRuntime=true", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}",
                            "ghcjvm.rts.W280Check"], capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w280.slot-pairing", "ok w280.forceDirect", "ok w280.forceForApply", "ok w280.caseReturn",
                  "ok w280.fold1", "ok w280.fold4", "ok w280.neg-fuel", "ok w280.neg-checking-nonthunk",
                  "ok w280.disturbed-apply", "ok w280.disturbed-case", "w280 all cases passed"):
            self.assertIn(m, p.stdout)

if __name__ == "__main__": unittest.main()
