#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-e01): catch-unwind slimming (sync/async/clean-exit).
Regression: bulk pops called truncateCausalToRsp unconditionally per level,
fused pushers wrote popCatch via pushContinuation, finishRaiseInline
recomputed stackDepthRefs(), emitCatch emitted infoLoad at 3 sites.
Fix: truncateCausalIfLive guard, pushPopCatch (checking refusal delegated
bit-exact), direct depth, popCatch hoisted to one local (Note [W288 Catch
Unwind Slimming]; CatchStmFamily pinned unchanged). (+): clean/sync/causal/
cold-retry cycles. (-): null/wrong-geometry zero-mutation refusals,
STM_RETRY/checking declines."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/CatchFrame.java"
CMP_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java"
STM_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler/CatchStmFamily.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import com.sun.management.ThreadMXBean;
import java.lang.classfile.ClassFile; import java.lang.classfile.attribute.CodeAttribute;
import java.lang.management.ManagementFactory; import java.util.*;
public final class W288Probe {
  static Info PC = Info.block(new Code() {
    public int run(int l, Fiber f) { return Abi.RETURN; }
    public Info info(int l) { return null; } }, 0, Abi.RETURN_POINT, "<pop>", 0, 0, 0, 0);
  static void ok(List<String> bad, String n, boolean b) {
    System.out.println((b ? "ok w288: " : "FAIL ") + n); if (!b) bad.add(n); }
  static Fiber fiber(boolean chk) { Fiber f = new Fiber(50_000, 1 << 16, chk); f.fuel = 1_000_000_000L; return f; }
  static int len(Class<?> cls, String name) throws Exception {
    try (var in = cls.getResourceAsStream(cls.getSimpleName() + ".class")) {
      int best = -1;
      for (var m : ClassFile.of().parse(in.readAllBytes()).methods())
        if (m.methodName().stringValue().equals(name) && m.code().isPresent()
            && m.code().get() instanceof CodeAttribute at) best = Math.max(best, at.codeLength());
      return best; } }
  static boolean cycle(Fiber f, Object h, Object pay, int d0, int n, boolean raise) {
    for (int i = 0; i < n; i++) {
      if (!CatchFrame.pushCompiledWithPop(f, CatchFrame.standardTrampoline(), h, 0, PC)) return false;
      if (raise) { f.raiseUser(pay); int s = CatchFrame.tryUnwindSyncRaiseInline(f, PC, d0 + 4);
        if (s == Integer.MIN_VALUE) return false;
        if (s > 0) { f.popR(); f.popW(); f.mask = 0; } f.r[0] = null;
      } else if (!CatchFrame.popCompiledInline(f, PC, d0 + 4)) return false;
      if (f.stackDepthRefs() != d0 || f.stackDepthWords() != 0) return false; }
    return true; }
  public static void main(String[] a) throws Exception {
    List<String> bad = new ArrayList<>(); Object h = new Object(), pay = new Object();
    for (String m : new String[] {"pushCompiledWithPop", "pushCompiledLazy2WithPop", "pushCompiledLazyWideWithPop",
        "popCompiledInline", "tryUnwindSyncRaiseInline", "truncateCausalIfLive", "pushPopCatch", "finishRaiseInline"}) {
      int v = len(CatchFrame.class, m); ok(bad, "budget-" + m, v < 0 || v <= 325); }
    Fiber f = fiber(false); int d0 = f.stackDepthRefs();
    ok(bad, "p-clean-cycle", cycle(f, h, pay, d0, 1000, false)); ok(bad, "p-sync-cycle", cycle(f, h, pay, d0, 1000, true));
    Fiber fc = fiber(false);
    var frF = Fiber.class.getDeclaredField("causalFrameRsp"); frF.setAccessible(true);
    frF.set(fc, new int[] {9999, 0, 0, 0});
    var ccF = Fiber.class.getDeclaredField("causalCallerCc"); ccF.setAccessible(true);
    ccF.set(fc, new long[4]); fc.activeThunkUpdateDepth = 1;
    boolean causalOk = CatchFrame.pushCompiledWithPop(fc, CatchFrame.standardTrampoline(), h, 0, PC);
    fc.raiseUser(pay); int cs = CatchFrame.tryUnwindSyncRaiseInline(fc, PC, d0 + 4);
    ok(bad, "p-causal-truncate", causalOk && cs != Integer.MIN_VALUE && fc.activeThunkUpdateDepth == 0);
    if (cs > 0) { fc.popR(); fc.popW(); fc.mask = 0; } fc.r[0] = null;
    Fiber fr = fiber(false); boolean rok = CatchFrame.pushCompiled(fr, CatchFrame.standardTrampoline(), h, Abi.MASKED_INTERRUPTIBLE); fr.raise(HsException.STM_RETRY_SHARED);
    int rst = CatchFrame.compiledFrame().code.unwind(fr);
    ok(bad, "p-cold-retry", rok && rst == Abi.RAISE && fr.stackDepthRefs() == d0
        && fr.mask == Abi.MASKED_INTERRUPTIBLE);
    ThreadMXBean mx = (ThreadMXBean) ManagementFactory.getThreadMXBean();
    if (mx.isThreadAllocatedMemorySupported()) { mx.setThreadAllocatedMemoryEnabled(true);
      cycle(f, h, pay, d0, 20_000, true); cycle(f, h, pay, d0, 20_000, false);
      long id = Thread.currentThread().threadId(), b0 = mx.getThreadAllocatedBytes(id);
      cycle(f, h, pay, d0, 50_000, true); cycle(f, h, pay, d0, 50_000, false);
      long used = mx.getThreadAllocatedBytes(id) - b0;
      System.out.println("w288 alloc bytes/100k cycles: " + used);
      ok(bad, "p-zero-alloc", used >= 0 && used < 8192); } else { ok(bad, "p-zero-alloc", true); }
    Fiber fn = fiber(false); int nd = fn.stackDepthRefs();
    ok(bad, "n-null-push", !CatchFrame.pushCompiledWithPop(fn, null, h, 0, PC)
        && !CatchFrame.pushCompiledWithPop(fn, CatchFrame.standardTrampoline(), null, 0, PC)
        && !CatchFrame.pushCompiledWithPop(fn, CatchFrame.standardTrampoline(), h, 0, null)
        && fn.stackDepthRefs() == nd && fn.stackDepthWords() == 0);
    ok(bad, "n-null-lazy", !CatchFrame.pushCompiledLazy2WithPop(fn, null, h, h, 0, PC)
        && !CatchFrame.pushCompiledWithPop(fn, null, null, 0, null) && fn.stackDepthRefs() == nd);
    boolean pok = CatchFrame.pushCompiledWithPop(fn, CatchFrame.standardTrampoline(), h, 0, PC);
    ok(bad, "n-wrong-pop", pok && !CatchFrame.popCompiledInline(fn, PC, nd + 99)
        && fn.stackDepthRefs() == nd + 4);
    ok(bad, "n-clean-after-wrong", CatchFrame.popCompiledInline(fn, PC, nd + 4)
        && fn.stackDepthRefs() == nd);
    boolean sok = CatchFrame.pushCompiledWithPop(fn, CatchFrame.standardTrampoline(), h, 0, PC);
    fn.raised = HsException.STM_RETRY_SHARED;
    ok(bad, "n-retry-declines", sok && CatchFrame.tryUnwindSyncRaiseInline(fn, PC, nd + 4) == Integer.MIN_VALUE
        && fn.stackDepthRefs() == nd + 4 && fn.raised != null); fn.raised = null; fn.popR(); fn.popR(); fn.popR(); fn.popR(); fn.popW();
    Fiber fk = fiber(true); boolean kok = CatchFrame.pushCompiledWithPop(fk, CatchFrame.standardTrampoline(), h, 0, PC); fk.raiseUser(pay);
    ok(bad, "n-checking-declines", kok && CatchFrame.tryUnwindSyncRaiseInline(fk, PC, d0 + 4) == Integer.MIN_VALUE
        && fk.raised != null);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); } System.out.println("w288 all cases passed");
  }
}
"""
def _run() -> str:
    stale = any(not (COMP / rel).is_file() or s.stat().st_mtime > (COMP / rel).stat().st_mtime for s, rel in
                ((RTS_SRC, "ghcjvm/rts/CatchFrame.class"), (CMP_SRC, "ghcjvm/compiler/ExceptionFamily.class")))
    if stale:
        p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    tmp = tempfile.TemporaryDirectory(prefix="w288e01-"); src = Path(tmp.name) / "W288Probe.java"
    src.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([src], classpath=[COMP, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-Dghcjvm.fastRuntime=true",
                        "-Dghcjvm.allowUserFfi=true", "-cp", f"{classes}:{COMP}:{RTS}",
                        "ghcjvm.rts.W288Probe"], capture_output=True, text=True, timeout=300, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class CatchUnwindFastTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None: cls.out = _run()
    def test_regression_source_pins(self) -> None:
        t = RTS_SRC.read_text()
        for tok in ("Note [W288 Catch Unwind Slimming]", "truncateCausalIfLive(", "pushPopCatch(f, popCatch)"):
            self.assertIn(tok, t, tok)
        self.assertEqual(t.count("f.truncateCausalToRsp("), 2, "helper + guarded site only")
        self.assertEqual(t.count("f.pushContinuation(popCatch)"), 1, "checking delegation only")
        e = CMP_SRC.read_text()
        self.assertEqual(e.count("ctx.infoLoad(popCatch)"), 1, "popCatch load not hoisted")
        self.assertIn("popCatchSlot", e)
        self.assertIn("catchSTM#", STM_SRC.read_text())
    def test_positive(self) -> None:
        for leg in ("p-clean-cycle", "p-sync-cycle", "p-causal-truncate", "p-cold-retry", "p-zero-alloc"):
            self.assertIn("ok w288: " + leg, self.out, leg)
    def test_negative_and_loc(self) -> None:
        for leg in ("n-null-push", "n-null-lazy", "n-wrong-pop", "n-clean-after-wrong",
                    "n-retry-declines", "n-checking-declines"):
            self.assertIn("ok w288: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
