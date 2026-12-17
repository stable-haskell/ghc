#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w291-e04: per-spawn/underflow overhead cuts.
Regression: charged wrappers re-entered newByteArrayBytes (call + dead
negative branch) after ByteArrayOps proved size>=0; pool stash paid a
ThreadLocalMap probe per checkout/release; acquireInto revalidated a
shape release already proved; underflow walk re-called frame() per hop.
Fix (verdict-identical; overflow/limit refusals unchanged): inlined
charge formula, stash thread cache (ThreadLocal fallback), trusted pool
install (validating entry kept), hoisted underflow descriptor.
(+): roundtrip+scrub, formula/totals/wrap, spill+restore. (-): nulls,
negative no-charge, OWED, wrong-shape/full-pool untouched, miss
bankless, over-limit reserve refused."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
RTS_CP = ROOT / ".build/jvm/rts"
SRC = [RTS / n for n in ("Fiber.java", "AllocationCharge.java", "StackBankPool.java")]
POS = ("pos-pool-roundtrip", "pos-charge-formula", "pos-charge-wrap", "pos-spill-restore")
NEG = ("neg-charge-nulls", "neg-pool-full-untouched", "neg-pool-wrongshape", "neg-reserve-limit", "neg-install-shape")
REG = ("reg-charge-inline", "reg-stash-thread-cache")
JAVA = r"""package ghcjvm.rts;
public final class W291E04Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static boolean throwsType(Runnable r, Class<?> c) { try { r.run(); return false; } catch (Throwable t) { return c.isInstance(t); } }
  public static void main(String[] x) {
    leg("reg-charge-inline", () -> { // fused leg: buffered + atomic totals at formula boundaries
      Fiber bf = new Fiber(100000L, 100000, false); bf.nurseryBufferingActive = true;
      AllocationCharge.newByteArrayCharged(bf, 0L); AllocationCharge.newByteArrayCharged(bf, 7L);
      AllocationCharge.newPinnedByteArrayCharged(bf, 8L); AllocationCharge.newAlignedPinnedByteArrayCharged(bf, 9L, 8L);
      yes(bf.unchargedAllocBytes == 96L && bf.allocCounter.get() == 0L, "buffered boundary totals " + bf.unchargedAllocBytes);
      bf.flushNurseryAndDeactivate(); yes(bf.allocCounter.get() == -96L && !bf.nurseryBufferingActive, "flush total"); });
    leg("reg-stash-thread-cache", () -> { // same-thread fast cache + cross-thread fallback/re-seed, no pair cross-talk
      StackBankPool p = new StackBankPool();
      for (int i = 0; i < 3; i++) { long[] ws = new long[64]; Object[] rs = new Object[64]; Fiber f = Fiber.newScheduledFiber(1000L, 100000, false);
        yes(p.release(ws, rs, 0) && p.acquireInto(f) && f.exportForClone().ws == ws, "same-thread roundtrip " + i); }
      boolean[] seen = new boolean[2];
      Thread t = new Thread(() -> { long[] ws = new long[64]; Object[] rs = new Object[64]; rs[0] = "w"; Fiber f = Fiber.newScheduledFiber(1000L, 100000, false);
        seen[0] = p.release(ws, rs, 1) && p.acquireInto(f) && f.exportForClone().ws == ws && rs[0] == null; });
      t.start(); try { t.join(10000); } catch (InterruptedException e) { throw new AssertionError(e); }
      yes(!t.isAlive() && seen[0], "cross-thread stash roundtrip");
      long[] ws = new long[64]; Object[] rs = new Object[64]; Fiber f = Fiber.newScheduledFiber(1000L, 100000, false);
      yes(p.release(ws, rs, 0) && p.acquireInto(f) && f.exportForClone().ws == ws, "main re-seed roundtrip"); });
    leg("pos-pool-roundtrip", () -> {
      StackBankPool p = new StackBankPool();
      long[] ws = new long[64]; Object[] rs = new Object[64]; rs[0] = "s0"; rs[2] = "s2"; Fiber f = Fiber.newScheduledFiber(1000L, 100000, false);
      yes(p.release(ws, rs, 3) && p.acquireInto(f), "pool roundtrip missed");
      yes(f.exportForClone().ws == ws && f.exportForClone().rs == rs, "pair identity");
      yes(rs[0] == null && rs[2] == null && p.acquireHits() == 1 && f.allocatedStackBytes() == 1024L, "scrub/hits/bytes"); });
    leg("pos-charge-formula", () -> {
      yes(AllocationCharge.newByteArrayBytes(0L) == 16L && AllocationCharge.newByteArrayBytes(7L) == 24L, "formula lo");
      yes(AllocationCharge.newByteArrayBytes(8L) == 24L && AllocationCharge.newByteArrayBytes(9L) == 32L, "formula mid");
      Fiber af = new Fiber(100000L, 100000, false); AllocationCharge.chargeAfterSuccess(af, 24L); AllocationCharge.newPinnedByteArrayCharged(af, 8L);
      yes(af.allocCounter.get() == -48L, "atomic totals"); });
    leg("pos-charge-wrap", () -> {
      Fiber af = new Fiber(100000L, 100000, false); AllocationCharge.chargeAfterSuccess(af, Long.MAX_VALUE); AllocationCharge.chargeAfterSuccess(af, Long.MAX_VALUE);
      yes(af.allocCounter.get() == 2L, "wrap total " + af.allocCounter.get()); });
    leg("pos-spill-restore", () -> {
      Fiber f = new Fiber(100000L, 100000, false);
      yes(f.reserve(0, 1020), "grow reserve refused"); Object keep = new Object(); f.pushR(keep);
      for (int i = 1; i < 1020; i++) f.pushR(null);
      yes(f.reserve(0, 10), "spill reserve refused"); Fiber.StackView v = f.exportForClone();
      yes(v.rsp == 2 && v.committedR == 1020 && v.rs[0] instanceof Fiber.SavedSegment, "spill shape rsp=" + v.rsp);
      f.restoreSegment((Fiber.SavedSegment) v.rs[0]); Fiber.StackView w = f.exportForClone();
      yes(w.rsp == 1020 && w.committedR == 0 && w.rs[0] == keep, "restore shape rsp=" + w.rsp); });
    leg("neg-charge-nulls", () -> {
      yes(throwsType(() -> AllocationCharge.chargeAfterSuccess(null, 1L), NullPointerException.class), "null fiber accepted");
      yes(throwsType(() -> AllocationCharge.newByteArrayCharged(null, 8L), NullPointerException.class), "null charged accepted");
      yes(throwsType(() -> AllocationCharge.newByteArrayBytes(-5L), IndexOutOfBoundsException.class), "negative size accepted");
      yes(throwsType(() -> AllocationCharge.otherKindBytes("MVar"), UnsupportedOperationException.class), "OWED kind counted");
      Fiber af = new Fiber(100000L, 100000, false); yes(throwsType(() -> AllocationCharge.newByteArrayCharged(af, -1L), IndexOutOfBoundsException.class), "neg charged alloc accepted");
      yes(af.allocCounter.get() == 0L && af.unchargedAllocBytes == 0L, "failed alloc charged"); });
    leg("neg-pool-full-untouched", () -> {
      StackBankPool p = new StackBankPool();
      for (int i = 0; i < 9; i++) yes(p.release(new long[64], new Object[64], 0), "early decline " + i);
      long[] ws = new long[64]; Object[] rs = new Object[64]; rs[0] = "keep"; yes(!p.release(ws, rs, 1), "full pool accepted 10th pair"); yes(!p.release(null, rs, 1) && !p.release(ws, null, 1), "null lane accepted");
      yes(rs[0] == "keep", "declined release scrubbed caller arrays"); });
    leg("neg-pool-wrongshape", () -> {
      StackBankPool p = new StackBankPool();
      yes(!p.release(new long[32], new Object[32], 0) && !p.release(new long[64], new Object[128], 0), "wrong shape retained");
      Fiber f = Fiber.newScheduledFiber(1000L, 100000, false); long[] w0 = f.exportForClone().ws; Object[] r0 = f.exportForClone().rs; yes(!p.acquireInto(f) && p.acquireMisses() == 1, "empty pool hit");
      yes(f.exportForClone().ws == w0 && f.exportForClone().rs == r0, "miss changed banks");
      Fiber g = Fiber.newPooledScheduledFiber(null, 0, 1000L, 100000, false);
      yes(g.exportForClone().ws.length == 64 && g.exportForClone().rs.length == 64, "fresh-default banks shape"); });
    leg("neg-reserve-limit", () -> {
      Fiber f = new Fiber(100000L, 2000, false); int beforeR = f.exportForClone().rsp;
      yes(!f.reserve(0, 3000), "over-limit reserve accepted");
      yes(f.exportForClone().rsp == beforeR && f.raised != null, "refused reserve mutated depths"); });
    leg("neg-install-shape", () -> {
      Fiber f = Fiber.newScheduledFiber(1000L, 100000, false); long[] w0 = f.exportForClone().ws; Object[] r0 = f.exportForClone().rs; yes(throwsType(() -> f.installPooledBanks(new long[32], new Object[32]), IllegalArgumentException.class), "wrong shape installed");
      yes(throwsType(() -> f.installPooledBanks(null, new Object[64]), IllegalArgumentException.class), "null lane installed");
      yes(f.exportForClone().ws == w0 && f.exportForClone().rs == r0, "refused install touched banks"); });
    System.out.println(fails == 0 ? "W291E04 OK" : "W291E04 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        fib, chg, pool = (p.read_text() for p in SRC)
        funnel = chg[chg.index("private static ByteArray chargeCounted"):chg.index("public static void chargeAfterSuccess")]
        self.assertIn(">>> 3", funnel); self.assertNotIn("newByteArrayBytes(nBytes)", funnel); self.assertIn("getAndAdd(-bytes)", funnel)
        self.assertIn("rejectNegativeSize", chg[chg.index("public static long newByteArrayBytes"):chg.index("public static long otherKindBytes")])
        into = pool[pool.index("boolean acquireInto(Fiber f)"):pool.index("boolean release(long[] ws, Object[] rs)")]
        self.assertLess(into.index("stashForThread()"), into.index("synchronized (this)")); self.assertIn("installTrustedBanks(ws, rs)", into)
        self.assertIn("record StashEntry(Thread owner, Stash cell)", pool)
        self.assertIn("volatile StashEntry stashEntry;", pool)
        self.assertIn("entry.owner() == t", pool)
        self.assertNotIn("volatile Thread stashOwner;", pool)
        self.assertIn("void installTrustedBanks(long[] banksW, Object[] banksR)", fib)
        inst = fib[fib.index("void installPooledBanks(long[] banksW, Object[] banksR)"):fib.index("void installTrustedBanks")]
        self.assertIn("IllegalArgumentException", inst); recv = fib[fib.index("private Info effectiveReceiverInfo"):fib.index("public void clearResultBank")]
        self.assertIn("Info underflow = UnderflowFrame.frame();", recv); self.assertIn("entry == underflow", recv)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS_CP / "ghcjvm/rts/Fiber.class"
        stale = not cls_file.is_file() or any(s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in SRC)
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w291e04-"); cls.addClassCleanup(cls.tmp.cleanup); src = Path(cls.tmp.name) / "W291E04Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-Dghcjvm.fastRuntime=true", "--enable-native-access=ALL-UNNAMED", "-cp", f"{self.cp}:{RTS_CP}", "ghcjvm.rts.W291E04Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
