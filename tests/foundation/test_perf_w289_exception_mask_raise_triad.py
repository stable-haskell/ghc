#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w289-e15: exception/mask/raise push-pop slimming.
Pre-fix: MaskFrame finish/run/unwind paid popR+popW pairs plus
stackDepthRefs/topInfo hops; ExceptionFamily mask finish paid the same
pair and catch pops looped; RaiseOps hot body carried cold null legs.
Fix: fused popWordFrame, direct depth/top reads (rsp<1 declines),
unrolled catch geometries, single-pass nested-mask bits, outlined
RaiseOps cold legs. Regression: source shapes + unwind bytecode.
Positive (+): compiled/lazy2/wide pops, mask/inline/nested finishes,
raise wrapper reuse. Negative (-): wrong identity, word-stolen,
empty inline, clobbered nested mask, null payload/fiber: no mutation.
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
public final class W289ExcCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  private static Fiber fiber() { return new Fiber(100000L, 100000, false); }
  public static void main(String[] a) {
    Info catchInfo = CatchFrame.compiledFrame(), popInfo = MaskFrame.frame();
    Fiber f = fiber(); long fuel0 = f.fuel;
    f.pushW(7L); f.pushR("h"); f.pushR("x"); f.pushInfo(catchInfo); f.pushInfo(popInfo);
    ok("w289.catch-compiled", ExceptionFamily.popCatchNoExc(f, popInfo, 4, catchInfo, 4, 1)
        && f.rsp == 0 && f.depthWords() == 0 && f.fuel == fuel0 - 1);
    Fiber f2 = fiber(); f2.mask = Abi.MASKED_INTERRUPTIBLE;
    long packed = CatchFrame.withNestedMask(0, Abi.MASKED_INTERRUPTIBLE);
    f2.pushW(packed); f2.pushR("a"); f2.pushR("b"); f2.pushR("c");
    f2.pushInfo(catchInfo); f2.pushInfo(popInfo);
    ok("w289.catch-lazy2-nested", ExceptionFamily.popCatchNoExc(f2, popInfo, 5, catchInfo, 5, 1)
        && f2.rsp == 0 && f2.mask == 0);
    Fiber f3 = fiber(); f3.mask = Abi.MASKED_UNINTERRUPTIBLE;
    f3.pushW(CatchFrame.withNestedMask(0, Abi.MASKED_UNINTERRUPTIBLE)); f3.pushW(11L); f3.pushW(22L);
    for (int i = 0; i < 5; i++) f3.pushR("s" + i);
    f3.pushInfo(catchInfo); f3.pushInfo(popInfo);
    ok("w289.catch-wide", ExceptionFamily.popCatchNoExc(f3, popInfo, 7, catchInfo, 7, 3)
        && f3.rsp == 0 && f3.depthWords() == 0 && f3.mask == 0);
    Fiber fm = fiber();
    ok("w289.mask-push", MaskFrame.push(fm, Abi.MASKED_INTERRUPTIBLE) && fm.rsp == 1);
    fm.mask = Abi.MASKED_UNINTERRUPTIBLE;
    ok("w289.mask-finish", ExceptionFamily.finishMaskNoExc(fm, 1)
        && fm.rsp == 0 && fm.mask == Abi.MASKED_INTERRUPTIBLE && fm.depthWords() == 0);
    Fiber fi = fiber(); MaskFrame.push(fi, 0); fi.mask = 2;
    ok("w289.finish-inline", MaskFrame.finishInline(fi, 1, null) && fi.mask == 0 && fi.rsp == 0);
    Fiber fs = fiber(); fs.pushInfo(MaskFrame.frame());
    ok("w289.finish-skipped", MaskFrame.finishInline(fs, -1, MaskFrame.frame()));
    Fiber fn = fiber(); fn.mask = Abi.MASKED_INTERRUPTIBLE;
    ok("w289.nested-inline", MaskFrame.finishNestedInline(fn, packed) && fn.mask == 0);
    Fiber fr = fiber(); Object p1 = new Object();
    int st1 = RaiseOps.raise(fr, p1);
    HsException w1 = fr.peekCachedUserExceptionForTest();
    int st2 = RaiseOps.raise(fr, p1);
    ok("w289.raise-reuse", st1 == Abi.RAISE && st2 == Abi.RAISE && w1 != null
        && fr.peekCachedUserExceptionForTest() == w1 && fr.raised == w1 && w1.payload() == p1);
    Object p2 = new Object(); RaiseOps.raise(fr, p2);
    ok("w289.raise-fresh", fr.raised != w1 && fr.raised.payload() == p2);
    Fiber fb = fiber(); long fbFuel = fb.fuel;
    fb.pushW(3L); fb.pushR("h"); fb.pushR("x"); fb.pushInfo(catchInfo); fb.pushInfo(popInfo);
    ok("w289.neg-catch-id", !ExceptionFamily.popCatchNoExc(fb, popInfo, 4, CatchFrame.frame(), 4, 1)
        && fb.rsp == 4 && fb.fuel == fbFuel && fb.depthWords() == 1);
    Fiber fw = fiber();
    fw.pushR("h"); fw.pushR("x"); fw.pushInfo(catchInfo); fw.pushInfo(popInfo);
    ok("w289.neg-word-stolen", !ExceptionFamily.popCatchNoExc(fw, popInfo, 4, catchInfo, 4, 1)
        && fw.rsp == 4 && fw.topInfo() == popInfo);
    Fiber fm2 = fiber(); MaskFrame.push(fm2, 0); fm2.popW();
    ok("w289.neg-mask-word", !ExceptionFamily.finishMaskNoExc(fm2, 1) && fm2.rsp == 1);
    ok("w289.neg-inline-empty", !MaskFrame.finishInline(fiber(), 1, null));
    Fiber fn2 = fiber(); fn2.mask = Abi.MASKED_UNINTERRUPTIBLE;
    ok("w289.neg-nested", !MaskFrame.finishNestedInline(fn2, packed)
        && fn2.mask == Abi.MASKED_UNINTERRUPTIBLE);
    Fiber fp = fiber(); int stp = RaiseOps.raise(fp, null);
    boolean npe = false;
    try { RaiseOps.raise(null, p1); } catch (NullPointerException e) { npe = true; }
    ok("w289.neg-raise-null", stp == Abi.FAULT && fp.raised == null && npe);
    System.out.println("w289 all cases passed");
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
class W289Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _stale():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289exc-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W289ExcCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        exc, msk, rse = (x.read_text(encoding="utf-8") for x in SRC3)
        for banned in ("f.popR()", "f.popW()"):
            self.assertNotIn(banned, msk, banned)
        self.assertNotIn("stackDepthRefs()", msk); self.assertNotIn("topInfo()", msk)
        self.assertNotIn("f.popR()", exc)
        self.assertIn("f.popWordFrame()", msk); self.assertIn("f.popWordFrame()", exc)
        self.assertIn("raiseCold", rse)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_bytecode(self) -> None:
        block = _block("ghcjvm.rts.MaskFrame", "int unwind(ghcjvm.rts.Fiber)")
        self.assertTrue(block, "MaskFrame.unwind found")
        self.assertIn("popWordFrame", block)
        self.assertNotIn("Fiber.popR:", block); self.assertNotIn("Fiber.popW:", block)
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Xverify:all", "-Dghcjvm.fastRuntime=true",
                            "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W289ExcCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for mk in ("ok w289.catch-compiled", "ok w289.catch-lazy2-nested", "ok w289.catch-wide",
                   "ok w289.mask-push", "ok w289.mask-finish", "ok w289.finish-inline",
                   "ok w289.finish-skipped", "ok w289.nested-inline", "ok w289.raise-reuse",
                   "ok w289.raise-fresh", "ok w289.neg-catch-id", "ok w289.neg-word-stolen",
                   "ok w289.neg-mask-word", "ok w289.neg-inline-empty", "ok w289.neg-nested",
                   "ok w289.neg-raise-null", "w289 all cases passed"):
            self.assertIn(mk, p.stdout)
