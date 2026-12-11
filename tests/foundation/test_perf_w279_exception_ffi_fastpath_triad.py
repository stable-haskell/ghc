#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w279-s4d: zero-mutation-decline bulk no-exc catch/mask pops + pin-first FFM leaves. Negatives decline with zero mutation / never pin."""
from __future__ import annotations
import os, re, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
EXC = ROOT / "jvm/rts/src/ghcjvm/rts/ExceptionFamily.java"
UFF = ROOT / "jvm/rts/src/ghcjvm/rts/UnsafeFfiFastPath.java"
BOOT = ROOT / "jvm/rts/src/ghcjvm/rts/FfiDowncallBootstrap.java"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
public final class W279ExcFfiCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  private static final Info POP = ApplyFrame.voidFrame();
  private static void decline(String n, Fiber f, java.util.function.BooleanSupplier s) {
    int r = f.stackDepthRefs(), w = f.stackDepthWords(); long fu = f.fuel; int m = f.mask;
    ok(n, !s.getAsBoolean() && f.stackDepthRefs() == r && f.stackDepthWords() == w && f.fuel == fu && f.mask == m);
  }
  public static void main(String[] a) throws Exception {
    Fiber f = new Fiber(1000000L, 100000, false);
    Object handler = new Object();
    Info tramp = CatchFrame.standardTrampoline();
    // Positive: 2000 compiled catch push/pop round-trips, depths conserved.
    for (int i = 0; i < 2000; i++) {
      int r0 = f.stackDepthRefs(), w0 = f.stackDepthWords();
      if (!CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, POP)) throw new AssertionError("push");
      int d = f.stackDepthRefs();
      if (!ExceptionFamily.popCatchNoExc(f, POP, d, CatchFrame.compiledFrame(), 4, 1)
          || f.stackDepthRefs() != r0 || f.stackDepthWords() != w0 || f.rs[f.rsp] != null) throw new AssertionError("pop");
    }
    // Lazy2 (5,1) and wide (7,3) with folded nested-mask restore.
    ok("w279.lazy-push", CatchFrame.pushCompiledLazy2WithPop(f, tramp, handler, null, Abi.UNMASKED, POP));
    int dl = f.stackDepthRefs();
    ok("w279.lazy-pop", ExceptionFamily.popCatchNoExc(f, POP, dl, CatchFrame.compiledLazyFrame(), 5, 1));
    int packed = CatchFrame.withNestedMask((2 << 8) | Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE);
    ok("w279.wide-push", CatchFrame.pushCompiledLazyWideWithPop(f, tramp, handler, null, null, null, 7L, 8L, packed, POP));
    int dw = f.stackDepthRefs(); f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    ok("w279.wide-pop", ExceptionFamily.popCatchNoExc(f, POP, dw, CatchFrame.compiledLazyWideFrame(), 7, 3)
        && f.mask == Abi.MASKED_INTERRUPTIBLE);
    // Mask frame finish + skipped-mask verdict.
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    ok("w279.mask-push", MaskFrame.push(f, Abi.UNMASKED));
    int dm = f.stackDepthRefs();
    ok("w279.mask-finish", ExceptionFamily.finishMaskNoExc(f, dm) && f.mask == Abi.UNMASKED);
    long fu = f.fuel;
    ok("w279.mask-skip", ExceptionFamily.finishMaskSkippedNoExc(f, 0, null) && f.fuel == fu - 1);
    decline("w279.neg-skip-top", f, () -> ExceptionFamily.finishMaskSkippedNoExc(f, -f.stackDepthRefs(), POP));
    // Negative: every decline is zero-mutation.
    ok("w279.setup", CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, POP));
    int d0 = f.stackDepthRefs();
    decline("w279.neg-depth", f, () -> ExceptionFamily.popCatchNoExc(f, POP, d0 + 1, CatchFrame.compiledFrame(), 4, 1));
    decline("w279.neg-catchinfo", f, () -> ExceptionFamily.popCatchNoExc(f, POP, d0, CatchFrame.compiledLazyFrame(), 4, 1));
    decline("w279.neg-geometry", f, () -> ExceptionFamily.popCatchNoExc(f, POP, d0, CatchFrame.compiledFrame(), 5, 3));
    f.pollFlags = 1;
    decline("w279.neg-poll", f, () -> ExceptionFamily.popCatchNoExc(f, POP, d0, CatchFrame.compiledFrame(), 4, 1));
    f.pollFlags = 0; long savedFuel = f.fuel; f.fuel = 1;
    // fuel=1 declines (zero mutation keeps fuel at 1), then restore.
    ok("w279.neg-fuel", !ExceptionFamily.popCatchNoExc(f, POP, d0, CatchFrame.compiledFrame(), 4, 1)
        && f.fuel == 1 && f.stackDepthRefs() == d0);
    f.fuel = savedFuel;
    Fiber chk = new Fiber(1000000L, 100000, true);
    ok("w279.chk-push", CatchFrame.pushCompiledWithPop(chk, tramp, handler, Abi.UNMASKED, POP));
    int dc = chk.stackDepthRefs();
    decline("w279.neg-checking", chk, () -> ExceptionFamily.popCatchNoExc(chk, POP, dc, CatchFrame.compiledFrame(), 4, 1));
    ok("w279.compact-loop+w279.cleanup", ExceptionFamily.popCatchNoExc(f, POP, d0, CatchFrame.compiledFrame(), 4, 1));
    // Positive/negative: pinned critical FFM leaves.
    MethodType ii = MethodType.methodType(int.class, int.class), ll = MethodType.methodType(long.class, long.class);
    MethodType dd = MethodType.methodType(double.class, double.class);
    ok("w279.ffi-values", UnsafeFfiFastPath.absFast(-7) == 7 && UnsafeFfiFastPath.labsFast(-9L) == 9L
        && UnsafeFfiFastPath.llabsFast(-11L) == 11L && UnsafeFfiFastPath.fabsFast(-1.5) == 1.5);
    ok("w279.ffi-pinned", UnsafeFfiFastPath.isPinned("abs") && UnsafeFfiFastPath.isPinned("labs")
        && UnsafeFfiFastPath.isPinned("llabs") && UnsafeFfiFastPath.isPinned("fabs")
        && !UnsafeFfiFastPath.isPinned("nope") && !UnsafeFfiFastPath.isPinned(null));
    ok("w279.ffi-pin-handle", UnsafeFfiFastPath.pinnedHandle("abs", "int32->int32", ii) != null
        && UnsafeFfiFastPath.pinnedHandle("abs", "int32->int32", ii) == UnsafeFfiFastPath.preboundHandle("abs")
        && UnsafeFfiFastPath.pinnedHandle("labs", "int64->int64", ll) != null
        && UnsafeFfiFastPath.pinnedHandle("fabs", "double->double", dd) != null);
    ok("w279.neg-pin", UnsafeFfiFastPath.pinnedHandle("abs", "int64->int64", ii) == null
        && UnsafeFfiFastPath.pinnedHandle("abs", "int32->int32", ll) == null
        && UnsafeFfiFastPath.pinnedHandle("nope", "int32->int32", ii) == null
        && UnsafeFfiFastPath.pinnedHandle(null, null, null) == null
        && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "safe", false, false)
        && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", true, false)
        && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", false, true));
    // Bootstrap binds the pinned handle pin-first, exact target identity.
    java.lang.invoke.CallSite cs = FfiDowncallBootstrap.bootstrapPlan1(MethodHandles.lookup(), "abs", ii, "int32->int32");
    ok("w279.boot-pin", cs.getTarget() == UnsafeFfiFastPath.preboundHandle("abs"));
    System.out.println("w279 all cases passed");
  }
}
"""
def _sizes() -> dict[str, int]:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(RTS_CP), "ghcjvm.rts.ExceptionFamily",
                          "ghcjvm.rts.UnsafeFfiFastPath", "ghcjvm.rts.FfiDowncallBootstrap"],
                         capture_output=True, text=True, timeout=120).stdout
    sizes: dict[str, int] = {}
    cur = None
    for line in out.splitlines():
        s = line.strip()
        if not line[:1].isspace():
            cur = None
        elif cur and (m := re.match(r"(\d+):\s+[a-z]", s)) and int(m.group(1)) < 100000:
            sizes[cur] = max(sizes[cur], int(m.group(1)))
        elif s.endswith(";") and "(" in s and not s[0].isdigit():
            cur = s.split("(", 1)[0].split()[-1]; sizes.setdefault(cur, 0)
    return sizes
class W279Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/ExceptionFamily.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W279ExcFfiCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        exc, uff, boot = (p.read_text(encoding="utf-8") for p in (EXC, UFF, BOOT))
        for m in ("popCatchNoExc", "finishMaskNoExc", "finishMaskSkippedNoExc", "restoreNestedMaskIfFolded"):
            self.assertIn(m, exc)
        self.assertIn("pinnedHandle", uff); self.assertIn("isPinned", uff)
        self.assertLess(boot.index("pinnedHandle(symbol, sig, type)"), boot.index("resolveDowncallPlan(symbol, sig)"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_bytecode(self) -> None:
        sizes = _sizes()
        for n in ("popCatchNoExc", "finishMaskNoExc", "finishMaskSkippedNoExc",
                  "pinnedHandle", "isPinned", "isUnsafeFastEligible", "isPinnedType"):
            self.assertIn(n, sizes); self.assertLessEqual(sizes[n], 325, n)
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Dghcjvm.fastRuntime=true", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}",
                            "ghcjvm.rts.W279ExcFfiCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode == 0, True, p.stdout[-2000:] + p.stderr[-2000:])
        for m in ("ok w279.wide-pop", "ok w279.neg-fuel", "ok w279.neg-checking",
                  "ok w279.ffi-pinned", "ok w279.neg-pin", "ok w279.boot-pin", "w279 all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
