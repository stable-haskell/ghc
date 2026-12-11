#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w293-e02: exception/STM allocation+dispatch slimming.
Pre-fix: parkBoth allocated a fresh HsException per both-retry; frame legs
paid popR+popW pairs; restartOuter cloned empty word lanes, copy+reversed
chunks, duplicated mask/catch arms; wide catch allocated two ArrayLists
and walked captures three times. Fix: STM_RETRY_SHARED carrier, fused
popWordFrame/popRefFrame/discardRefs, adopt() EMPTY_WORDS, pre-sized
reverse-built chunks, merged restart arm, scalar wide lanes, hot-first
arity guards. Regression: source+bytecode shapes. Positive (+): retry
run/finishInline merges, both-retry park identity, non-retry abort
retention, catchStm push/run merge+bypass, shouldBypass matrix, nested
abortChild retention. Negative (-): push outside atomically#, wrong-depth
finishInline (stack intact), null-child run faults, null-parent unwind.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[2]))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build/jvm/rts"; CMP = ROOT / ".build/jvm/compiler"
RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"; CMP_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler"
RTS3 = [RTS_SRC / f"{n}.java" for n in ("CatchStmFrame", "CatchRetryFrame", "StmCatchOps")]
CMP2 = [CMP_SRC / f"{n}.java" for n in ("ExceptionFamily", "CatchStmFamily")]
JAVA = r'''
package ghcjvm.rts;
public final class W293Check {
  static final java.util.List<String> TRACE = StmTxn.NO_TRACE;
  static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  static Fiber fiber() { return new Fiber(100000L, 100000, false); }
  static void retryStack(Fiber f, StmTxn outer, long phase) {
    f.pushR(outer.beginOrElse()); f.pushR("R"); f.pushR(outer);
    f.pushW(phase); f.pushInfo(CatchRetryFrame.frame()); }
  public static void main(String[] a) {
    Fiber f1 = fiber(); StmTxn o1 = new StmTxn(TRACE); f1.currentTxn = o1;
    ok("w293.retry-push", CatchRetryFrame.push(f1, "L", "R") && f1.rsp == 4);
    ok("w293.retry-finish-inline", CatchRetryFrame.finishInline(f1, 4) == Integer.MIN_VALUE && f1.rsp == 0 && f1.depthWords() == 0 && f1.currentTxn == o1);
    Fiber f2 = fiber(); StmTxn o2 = new StmTxn(TRACE); f2.currentTxn = o2;
    CatchRetryFrame.push(f2, "L", "R"); f2.currentTxn = o2.beginOrElse();
    ok("w293.retry-run", CatchRetryFrame.frame().code.run(0, f2) == Abi.RETURN && f2.rsp == 0 && f2.currentTxn == o2);
    Fiber f3 = fiber(); StmTxn o3 = new StmTxn(TRACE); f3.currentTxn = o3.beginOrElse();
    retryStack(f3, o3, 1); f3.raised = HsException.STM_RETRY_SHARED;
    ok("w293.retry-park-shared", CatchRetryFrame.frame().code.unwind(f3) == Abi.RAISE && f3.raised == HsException.STM_RETRY_SHARED && f3.rsp == 0 && f3.currentTxn == o3);
    Fiber f4 = fiber(); StmTxn o4 = new StmTxn(TRACE); TVar tv = new TVar(1, TRACE);
    f4.currentTxn = o4.beginOrElse(); f4.currentTxn.read(tv);
    retryStack(f4, o4, 0); HsException user = new HsException(HsException.USER, "x");
    f4.raised = user;
    ok("w293.retry-nonretry-abort", CatchRetryFrame.frame().code.unwind(f4) == Abi.RAISE && f4.raised == user && f4.rsp == 0 && f4.currentTxn == o4 && o4.validate());
    Fiber f5 = fiber(); StmTxn o5 = new StmTxn(TRACE); f5.currentTxn = o5;
    ok("w293.catchstm-push", CatchStmFrame.push(f5, "A", "H") && f5.rsp == 4 && f5.currentTxn != null && f5.currentTxn != o5);
    ok("w293.catchstm-run-merged", CatchStmFrame.frame().code.run(0, f5) == Abi.RETURN && f5.rsp == 0 && f5.currentTxn == o5);
    Fiber f6 = fiber(); f6.currentTxn = o5;
    CatchStmFrame.push(f6, "A", "H"); f6.raised = HsException.STM_RETRY_SHARED;
    ok("w293.catchstm-unwind-bypass", CatchStmFrame.frame().code.unwind(f6) == Abi.RAISE && f6.rsp == 0 && f6.currentTxn == o5 && f6.raised == HsException.STM_RETRY_SHARED);
    Fiber fb = fiber(); fb.deliveringAsync = true; fb.raised = user;
    boolean bAsync = CatchStmFrame.shouldBypass(fb);
    fb.deliveringAsync = false; fb.raised = null; boolean bNull = CatchStmFrame.shouldBypass(fb);
    fb.raised = HsException.STM_RETRY_SHARED; boolean bShared = CatchStmFrame.shouldBypass(fb);
    fb.raised = new HsException(HsException.STM_RETRY, null); boolean bFresh = CatchStmFrame.shouldBypass(fb);
    fb.raised = user;
    ok("w293.bypass-matrix", bAsync && bNull && bShared && bFresh && !CatchStmFrame.shouldBypass(fb));
    StmTxn pa = new StmTxn(TRACE); pa.read(new TVar(1, TRACE));
    StmTxn ch = pa.beginOrElse(); ch.read(new TVar(2, TRACE));
    StmCatchOps.abortChild(null, ch); StmCatchOps.abortChild(pa, null);
    StmCatchOps.abortChild(pa, ch);
    ok("w293.abort-child", pa.validate());
    Fiber fn = fiber();
    ok("w293.neg-push-outside", !CatchRetryFrame.push(fn, "L", "R") && fn.rsp == 0 && !CatchStmFrame.push(fn, "A", "H") && fn.rsp == 0);
    Fiber fw = fiber(); fw.currentTxn = new StmTxn(TRACE);
    CatchRetryFrame.push(fw, "L", "R");
    ok("w293.neg-finish-depth", CatchRetryFrame.finishInline(fw, 999) == Abi.RETURN && fw.rsp == 4 && fw.topInfo() == CatchRetryFrame.frame());
    fw.currentTxn = null;
    boolean runFault = CatchRetryFrame.frame().code.run(0, fw) == Abi.FAULT;
    Fiber fc = fiber(); fc.currentTxn = new StmTxn(TRACE);
    CatchStmFrame.push(fc, "A", "H"); fc.currentTxn = null;
    ok("w293.neg-run-null-child", runFault && CatchStmFrame.frame().code.run(0, fc) == Abi.FAULT);
    Fiber fp = fiber(); fp.pushR(null); fp.pushR("A"); fp.pushR("H");
    fp.pushInfo(CatchStmFrame.frame()); fp.raised = user;
    ok("w293.neg-unwind-null-parent", CatchStmFrame.frame().code.unwind(fp) == Abi.FAULT && fp.rsp == 0);
    System.out.println("w293 all cases passed");
  }
}
'''
def _block(cp: Path, clsname: str, needle: str) -> str:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(cp), clsname],
                         capture_output=True, text=True, timeout=120).stdout
    block, on = [], False
    for line in out.splitlines():
        if needle in line and line.startswith("  "): on = True
        elif on and line.strip() == "": break
        if on: block.append(line)
    return "\n".join(block)
class W293Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.rts_cls = cached_javac(RTS3, classpath=[RTS])
        cls.cmp_cls = cached_javac(CMP2, classpath=[cls.rts_cls, RTS, CMP])
        cls.tmp = tempfile.TemporaryDirectory(prefix="w293exc-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W293Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[cls.rts_cls, cls.cmp_cls, RTS, CMP])
        parts = [cls.cp, cls.rts_cls, cls.cmp_cls, RTS, CMP]
        p = subprocess.run([shutil.which("java") or "java", "-Xverify:all",
                            "-cp", os.pathsep.join(str(q) for q in parts),
                            "ghcjvm.rts.W293Check"],
                           capture_output=True, text=True, timeout=120)
        assert p.returncode == 0, p.stdout + p.stderr
        cls.out = p.stdout
    def test_regression_shape(self) -> None:
        stm, retry, ops, exc = (x.read_text(encoding="utf-8") for x in (*RTS3, CMP2[0]))
        self.assertNotIn("new HsException(HsException.STM_RETRY", retry)
        self.assertIn("popWordFrame", retry); self.assertIn("popRefFrame", retry)
        self.assertIn("popRefFrame", stm); self.assertIn("discardRefs(4)", ops)
        self.assertIn("EMPTY_WORDS", ops); self.assertIn("FrameSnap.adopt", ops)
        self.assertNotIn("refLocals", exc); self.assertNotIn("new ArrayList<>", exc)
        self.assertIn("emitRefLane", exc)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_bytecode(self) -> None:
        park = _block(self.rts_cls, "ghcjvm.rts.CatchRetryFrame", "parkBoth(")
        self.assertTrue(park, "parkBoth found")
        self.assertIn("STM_RETRY_SHARED", park); self.assertNotIn("HsException.\"<init>\"", park)
        merge = _block(self.rts_cls, "ghcjvm.rts.CatchRetryFrame", "int popAndMerge(")
        self.assertTrue(merge, "popAndMerge found")
        self.assertIn("popWordFrame", merge); self.assertIn("popRefFrame", merge)
        self.assertNotIn("Fiber.popW:", merge)
    def test_positive_negative(self) -> None:
        for mk in ("ok w293.retry-push", "ok w293.retry-finish-inline", "ok w293.retry-run",
                   "ok w293.retry-park-shared", "ok w293.retry-nonretry-abort",
                   "ok w293.catchstm-push", "ok w293.catchstm-run-merged",
                   "ok w293.catchstm-unwind-bypass", "ok w293.bypass-matrix",
                   "ok w293.abort-child", "ok w293.neg-push-outside",
                   "ok w293.neg-finish-depth", "ok w293.neg-run-null-child",
                   "ok w293.neg-unwind-null-parent", "w293 all cases passed"):
            self.assertIn(mk, self.out, mk)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
if __name__ == "__main__":
    unittest.main()
