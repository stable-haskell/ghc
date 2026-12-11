#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w290-e15: catch/mask/raise unwind slimming II.
Pre-fix: per-pop restoreNestedMaskIfFolded+hasNestedMask calls, frame()
twice per mask finish, outlined deliveryDue per verdict, MaskFrame
finish legs paid the delivery probe on the poll-due bounce leg, fresh
trace-capturing NPE per RaiseOps null-fiber misuse. Fix: inlined
nested-mask bit test, hoisted frame identity, delivery test folded
into verdictOk (De Morgan dual), poll-first inline bounce legs with
cold-tail probe (INV-RTS-002 verdicts intact), one shared NPE.
Regression: source + bytecode shapes. Positive (+): catch geometries
incl. folded-mask restore, mask finishes, delivery-due bounce, nested
inline, raise reuse. Negative (-): wrong identity, word-stolen, null
payload/fiber refuse closed, zero mutation (shared NPE instance).
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SRC3 = [ROOT / f"jvm/rts/src/ghcjvm/rts/{n}.java" for n in ("ExceptionFamily", "MaskFrame", "RaiseOps")]
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class W290ExcCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  private static Fiber fiber() { return new Fiber(100000L, 100000, false); }
  public static void main(String[] a) {
    Info catchInfo = CatchFrame.compiledFrame(), popInfo = MaskFrame.frame();
    Fiber f = fiber(); long fuel0 = f.fuel;
    f.pushW(7L); f.pushR("h"); f.pushR("x"); f.pushInfo(catchInfo); f.pushInfo(popInfo);
    ok("w290.catch-compiled", ExceptionFamily.popCatchNoExc(f, popInfo, 4, catchInfo, 4, 1)
        && f.rsp == 0 && f.depthWords() == 0 && f.fuel == fuel0 - 1);
    Fiber f2 = fiber(); f2.mask = Abi.MASKED_INTERRUPTIBLE;
    long packed = CatchFrame.withNestedMask(0, Abi.MASKED_INTERRUPTIBLE);
    f2.pushW(packed); f2.pushR("a"); f2.pushR("b"); f2.pushR("c");
    f2.pushInfo(catchInfo); f2.pushInfo(popInfo);
    ok("w290.catch-folded-mask", ExceptionFamily.popCatchNoExc(f2, popInfo, 5, catchInfo, 5, 1)
        && f2.rsp == 0 && f2.mask == 0);
    Fiber f3 = fiber(); f3.mask = Abi.MASKED_UNINTERRUPTIBLE;
    f3.pushW(CatchFrame.withNestedMask(0, Abi.MASKED_UNINTERRUPTIBLE)); f3.pushW(11L); f3.pushW(22L);
    for (int i = 0; i < 5; i++) f3.pushR("s" + i);
    f3.pushInfo(catchInfo); f3.pushInfo(popInfo);
    ok("w290.catch-wide", ExceptionFamily.popCatchNoExc(f3, popInfo, 7, catchInfo, 7, 3)
        && f3.rsp == 0 && f3.depthWords() == 0 && f3.mask == 0);
    Fiber fm = fiber(); MaskFrame.push(fm, Abi.MASKED_INTERRUPTIBLE);
    fm.mask = Abi.MASKED_UNINTERRUPTIBLE;
    ok("w290.mask-finish", ExceptionFamily.finishMaskNoExc(fm, 1)
        && fm.rsp == 0 && fm.mask == Abi.MASKED_INTERRUPTIBLE && fm.depthWords() == 0);
    Fiber fi = fiber(); MaskFrame.push(fi, 0); fi.mask = 2;
    ok("w290.finish-inline", MaskFrame.finishInline(fi, 1, null) && fi.mask == 0 && fi.rsp == 0);
    Fiber fd = fiber(); MaskFrame.push(fd, 0); fd.mask = 2; fd.pollFlags = 1;
    ok("w290.finish-delivery-bounce", !MaskFrame.finishInline(fd, 1, null)
        && fd.fuel == 0 && fd.mask == 0 && fd.rsp == 0);
    Fiber fn = fiber(); fn.mask = Abi.MASKED_INTERRUPTIBLE;
    ok("w290.nested-inline", MaskFrame.finishNestedInline(fn, packed) && fn.mask == 0);
    Fiber fr = fiber(); Object p1 = new Object();
    int st1 = RaiseOps.raise(fr, p1);
    HsException w1 = fr.peekCachedUserExceptionForTest();
    int st2 = RaiseOps.raise(fr, p1);
    ok("w290.raise-reuse", st1 == Abi.RAISE && st2 == Abi.RAISE && w1 != null
        && fr.peekCachedUserExceptionForTest() == w1 && fr.raised == w1 && w1.payload() == p1);
    Fiber fb = fiber(); long fbFuel = fb.fuel;
    fb.pushW(3L); fb.pushR("h"); fb.pushR("x"); fb.pushInfo(catchInfo); fb.pushInfo(popInfo);
    ok("w290.neg-catch-id", !ExceptionFamily.popCatchNoExc(fb, popInfo, 4, CatchFrame.frame(), 4, 1)
        && fb.rsp == 4 && fb.fuel == fbFuel && fb.depthWords() == 1);
    Fiber fw = fiber();
    fw.pushR("h"); fw.pushR("x"); fw.pushInfo(catchInfo); fw.pushInfo(popInfo);
    ok("w290.neg-word-stolen", !ExceptionFamily.popCatchNoExc(fw, popInfo, 4, catchInfo, 4, 1)
        && fw.rsp == 4 && fw.topInfo() == popInfo);
    Fiber fn2 = fiber(); fn2.mask = Abi.MASKED_UNINTERRUPTIBLE;
    ok("w290.neg-nested", !MaskFrame.finishNestedInline(fn2, packed)
        && fn2.mask == Abi.MASKED_UNINTERRUPTIBLE);
    Fiber fn3 = fiber(); fn3.mask = Abi.MASKED_INTERRUPTIBLE; fn3.pollFlags = 1;
    ok("w290.neg-nested-delivery", !MaskFrame.finishNestedInline(fn3, packed)
        && fn3.fuel == 0 && fn3.mask == 0);
    Fiber fp = fiber(); int stp = RaiseOps.raise(fp, null);
    NullPointerException e1 = null, e2 = null;
    try { RaiseOps.raise(null, p1); } catch (NullPointerException e) { e1 = e; }
    try { RaiseOps.raise(null, p1); } catch (NullPointerException e) { e2 = e; }
    ok("w290.neg-raise-null", stp == Abi.FAULT && fp.raised == null && e1 != null && e1 == e2
        && "raise without a fiber".equals(e1.getMessage()));
    System.out.println("w290 all cases passed");
  }
}
"""
def _stale() -> bool:
    cls = RTS_CP / "ghcjvm/rts/MaskFrame.class"
    return not cls.is_file() or any(p.stat().st_mtime > cls.stat().st_mtime for p in SRC3)
def _block(clsname: str, needle: str) -> str:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(RTS_CP), clsname],
                         capture_output=True, text=True, timeout=120).stdout
    block, on = [], False
    for line in out.splitlines():
        if needle in line and line.startswith("  "): on = True
        elif on and line.strip() == "": break
        if on: block.append(line)
    return "\n".join(block)
class W290Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _stale():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290exc-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W290ExcCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        exc, msk, rse = (x.read_text(encoding="utf-8") for x in SRC3)
        self.assertNotIn("CatchFrame.restoreNestedMaskIfFolded(f, packed)", exc)
        self.assertIn("NESTED_MASK_ACTIVE_BIT", exc)
        self.assertIn("NULL_FIBER_NPE", rse)
        self.assertEqual(rse.count("new NullPointerException"), 1)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_bytecode(self) -> None:
        pop = _block("ghcjvm.rts.ExceptionFamily", "popCatchNoExc")
        self.assertTrue(pop, "popCatchNoExc found")
        self.assertNotIn("restoreNestedMaskIfFolded", pop)
        self.assertNotIn("hasNestedMask", pop)
        fin = _block("ghcjvm.rts.MaskFrame", "boolean finishInline(")
        self.assertTrue(fin, "finishInline found")
        poll = fin.find("pollFlags"); probe = fin.find("hasPendingDelivery")
        self.assertTrue(0 <= poll < probe, "poll word read precedes delivery probe")
        finm = _block("ghcjvm.rts.ExceptionFamily", "finishMaskNoExc")
        self.assertEqual(finm.count("MaskFrame.frame"), 1, finm)
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Xverify:all", "-Dghcjvm.fastRuntime=true",
                            "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W290ExcCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for mk in ("ok w290.catch-compiled", "ok w290.catch-folded-mask", "ok w290.catch-wide",
                   "ok w290.mask-finish", "ok w290.finish-inline", "ok w290.finish-delivery-bounce",
                   "ok w290.nested-inline", "ok w290.raise-reuse", "ok w290.neg-catch-id",
                   "ok w290.neg-word-stolen", "ok w290.neg-nested", "ok w290.neg-nested-delivery",
                   "ok w290.neg-raise-null", "w290 all cases passed"):
            self.assertIn(mk, p.stdout)
