#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w293-e01: exception-catch-unwind hot-path slimming.
Pre-fix: AsyncUnwind scans paid frame() accessor loads plus a four-identity
CatchFrame.isFrame test per frame on the 20x async walk; mask restore paid
popR+popW; every CatchFrame pop/raise entry carried the live fast-runtime
property probe and the pending-async switchpoint+queue probe verbatim
toward the C2 FreqInlineSize budget on the 16x sync trajectory; MaskFrame
carried two verbatim finish verdict tails. Fix: single precomputed
Info.unwindKind catch byte + hoisted identities in both async scans, fused
popWordFrame mask restore, startup-inline/cold-live fast-runtime split,
one outlined pendingAsyncCold behind the poll-word-first tests, one shared
MaskFrame.finishVerdict tail. Verdicts and throwTo masking order are
bit-identical (INV-RTS-002, INV-STACK-002); no workload identity.
Regression: source + bytecode shapes (old code fails: isFrame in the walk,
six verbatim probes, duplicated tails). Positive (+): mask-finish, nested
inline, delivery bounce, compiled pop round-trip, async mask restore and
async catch delivery through AsyncUnwind.run. Negative (-): null fiber,
unarmed run, non-Info top, wrong nested mask, wrong pop identity, null
trampoline push all refuse closed with zero mutation.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SRC3 = [ROOT / f"jvm/rts/src/ghcjvm/rts/{n}.java" for n in ("AsyncUnwind", "CatchFrame", "MaskFrame")]
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class W293UnwindCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  private static Fiber fiber() { return new Fiber(100000L, 100000, false); }
  private static void arm(Fiber f, Object p) { f.raised = f.wrapUserException(p); f.deliveringAsync = true; }
  public static void main(String[] a) {
    Fiber fm = fiber(); MaskFrame.push(fm, 0); fm.mask = 2;
    ok("w293.mask-finish-inline", MaskFrame.finishInline(fm, 1, null) && fm.mask == 0 && fm.rsp == 0);
    Fiber fn = fiber(); fn.mask = Abi.MASKED_INTERRUPTIBLE;
    long packed = CatchFrame.withNestedMask(0, Abi.MASKED_INTERRUPTIBLE);
    ok("w293.nested-inline", MaskFrame.finishNestedInline(fn, packed) && fn.mask == 0);
    Fiber fd = fiber(); MaskFrame.push(fd, 0); fd.mask = 2; fd.pollFlags = 1;
    ok("w293.finish-delivery-bounce", !MaskFrame.finishInline(fd, 1, null)
        && fd.fuel == 0 && fd.mask == 0 && fd.rsp == 0);
    Fiber fc = fiber(); Info popCatch = MaskFrame.frame();
    boolean pushed = CatchFrame.pushCompiledWithPop(fc, CatchFrame.standardTrampoline(), new Object(), 0, popCatch);
    ok("w293.compiled-pop-roundtrip", pushed
        && CatchFrame.popCompiledInline(fc, popCatch, 4) && fc.rsp == 0 && fc.depthWords() == 0);
    Fiber fa = fiber(); MaskFrame.push(fa, 0); fa.mask = Abi.MASKED_UNINTERRUPTIBLE; arm(fa, new Object());
    AsyncUnwind.run(fa);
    ok("w293.async-mask-restore", fa.mask == 0 && fa.rsp == 0 && !fa.deliveringAsync);
    Fiber fh = fiber(); CatchFrame.push(fh, MaskFrame.frame(), 0); MaskFrame.push(fh, 0);
    fh.mask = Abi.MASKED_UNINTERRUPTIBLE; arm(fh, new Object());
    int stc = AsyncUnwind.run(fh);
    ok("w293.async-catch-delivery", stc == Abi.CONTINUE && fh.raised == null
        && fh.mask == Abi.MASKED_INTERRUPTIBLE && fh.rsp == 1);
    Fiber fb = fiber(); fb.pushR("junk"); arm(fb, new Object());
    ok("w293.neg-noninfo-top", AsyncUnwind.run(fb) == Abi.FAULT && fb.rsp == 1);
    Fiber fu = fiber();
    ok("w293.neg-unarmed-run", AsyncUnwind.run(fu) == Abi.FAULT && fu.rsp == 0);
    NullPointerException npe = null;
    try { AsyncUnwind.run(null); } catch (NullPointerException e) { npe = e; }
    ok("w293.neg-null-fiber", npe != null && "async unwind without a fiber".equals(npe.getMessage()));
    Fiber fn2 = fiber(); fn2.mask = Abi.MASKED_UNINTERRUPTIBLE;
    ok("w293.neg-nested-mask", !MaskFrame.finishNestedInline(fn2, packed)
        && fn2.mask == Abi.MASKED_UNINTERRUPTIBLE);
    Fiber fw = fiber(); long fwFuel = fw.fuel;
    CatchFrame.pushCompiledWithPop(fw, CatchFrame.standardTrampoline(), new Object(), 0, popCatch);
    ok("w293.neg-pop-identity", !CatchFrame.popCompiledInline(fw, CatchFrame.frame(), 4)
        && fw.rsp == 4 && fw.fuel == fwFuel);
    Fiber fp = fiber();
    ok("w293.neg-null-trampoline", !CatchFrame.pushCompiled(fp, null, new Object(), 0)
        && fp.rsp == 0 && fp.depthWords() == 0);
    System.out.println("w293 all cases passed");
  }
}
"""
def _stale() -> bool:
    cls = RTS_CP / "ghcjvm/rts/AsyncUnwind.class"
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
class W293Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _stale():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w293unwind-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W293UnwindCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        au, cf, mf = (x.read_text(encoding="utf-8") for x in SRC3)
        self.assertEqual(au.count("Info.UNWIND_CATCH"), 4)
        self.assertNotIn("CatchFrame.isFrame", au)
        self.assertIn("isFastRuntimeLiveCold", cf)
        self.assertIn("pendingAsyncCold", cf)
        self.assertEqual(cf.count("RtsSwitchPoints.isNoAsyncThrow() && f.hasPendingAsync()"), 1)
        self.assertIn("finishVerdict", mf)
        self.assertEqual(mf.count("hasPendingDelivery(f)"), 2)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_bytecode(self) -> None:
        walk = _block("ghcjvm.rts.AsyncUnwind", "unwindWithoutCapture")
        self.assertTrue(walk, "unwindWithoutCapture found")
        self.assertIn("unwindKind", walk)
        self.assertNotIn("isFrame", walk)
        self.assertNotIn("popR", _block("ghcjvm.rts.AsyncUnwind", "restoreMaskNoCapture"))
        pop = _block("ghcjvm.rts.CatchFrame", "popCompiledInline")
        self.assertTrue(pop, "popCompiledInline found")
        self.assertIn("pendingAsyncCold", pop)
        self.assertNotIn("hasPendingAsync", pop)
        fin = _block("ghcjvm.rts.MaskFrame", "boolean finishInline(")
        self.assertTrue(fin, "finishInline found")
        self.assertTrue(0 <= fin.find("pollFlags") < fin.find("hasPendingDelivery"),
                        "poll word read precedes delivery probe")
        nest = _block("ghcjvm.rts.MaskFrame", "finishNestedInline")
        self.assertTrue(nest, "finishNestedInline found")
        self.assertIn("finishVerdict", nest)
        self.assertNotIn("hasPendingDelivery", nest)
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Xverify:all", "-Dghcjvm.fastRuntime=true",
                            "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W293UnwindCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for mk in ("ok w293.mask-finish-inline", "ok w293.nested-inline", "ok w293.finish-delivery-bounce",
                   "ok w293.compiled-pop-roundtrip", "ok w293.async-mask-restore",
                   "ok w293.async-catch-delivery", "ok w293.neg-noninfo-top", "ok w293.neg-unarmed-run",
                   "ok w293.neg-null-fiber", "ok w293.neg-nested-mask", "ok w293.neg-pop-identity",
                   "ok w293.neg-null-trampoline", "w293 all cases passed"):
            self.assertIn(mk, p.stdout)
