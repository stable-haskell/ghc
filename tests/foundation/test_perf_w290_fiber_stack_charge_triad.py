#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w290-e05: per-spawn and underflow overhead cuts.
Regression: AllocationCharge re-probed null/nursery through two funnel
calls per charge; StackBankPool took the monitor on every empty-pool miss
and full-pool decline; offerBanksToPool paid caps lookup before the shape
decline; restoreSegment Arrays.fill-barriered already-null slots. Fix
(verdict-identical; overflow/allocation-limit refusals unchanged): fused
charge leg, volatile-size monitor-free declines (lock stays authoritative), shape-first pool offer, guarded restore scrub, direct spill stores.
(+): pool roundtrip, charge totals/wrap, spill+restore at 1024. (-): null
fiber, negative size, OWED kind, wrong-shape install, full-pool decline
untouched caller arrays, empty-pool miss, over-limit reserve refused."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
RTS_CP = ROOT / ".build/jvm/rts"
SRC = [RTS / n for n in ("Fiber.java", "AllocationCharge.java", "StackBankPool.java")]
POS = ("pos-pool-roundtrip", "pos-charge-totals", "pos-charge-wrap", "pos-spill-restore")
NEG = ("neg-charge-nulls", "neg-pool-full-untouched", "neg-pool-miss-bankless", "neg-reserve-limit", "neg-install-shape")
REG = ("reg-charge-funnel-shape", "reg-pool-fastdecline-shape")
JAVA = r"""package ghcjvm.rts;
public final class W290E05Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static boolean throwsType(Runnable r, Class<?> c) { try { r.run(); return false; } catch (Throwable t) { return c.isInstance(t); } }
  public static void main(String[] x) {
    leg("reg-charge-funnel-shape", () -> { // behavior through the fused leg: buffered + atomic totals
      Fiber bf = new Fiber(100000L, 100000, false); bf.nurseryBufferingActive = true;
      AllocationCharge.newByteArrayCharged(bf, 8L);
      yes(bf.unchargedAllocBytes == 24L && bf.allocCounter.get() == 0L, "buffered charged total");
      bf.flushNurseryAndDeactivate();
      yes(bf.allocCounter.get() == -24L && !bf.nurseryBufferingActive, "flush total"); });
    leg("reg-pool-fastdecline-shape", () -> { // empty-pool miss + full-pool decline stay verdict-identical
      StackBankPool e = new StackBankPool(); Fiber mf = Fiber.newScheduledFiber(1000L, 100000, false);
      yes(!e.acquireInto(mf) && mf.exportForClone().ws.length == Fiber.INITIAL_BANK_SLOTS, "miss changed banks");
      StackBankPool p = new StackBankPool();
      for (int i = 0; i < 9; i++) yes(p.release(new long[64], new Object[64], 0), "release " + i + " declined early"); });
    leg("pos-pool-roundtrip", () -> {
      StackBankPool p = new StackBankPool();
      long[] ws = new long[64]; Object[] rs = new Object[64]; rs[0] = "s0"; rs[2] = "s2";
      Fiber f = Fiber.newScheduledFiber(1000L, 100000, false);
      yes(p.release(ws, rs, 3) && p.acquireInto(f), "pool roundtrip missed");
      yes(f.exportForClone().ws == ws && f.exportForClone().rs == rs, "pair identity");
      yes(rs[0] == null && rs[2] == null && p.acquireHits() == 1, "scrub/hits"); });
    leg("pos-charge-totals", () -> {
      Fiber af = new Fiber(100000L, 100000, false);
      AllocationCharge.chargeAfterSuccess(af, 24L); AllocationCharge.newPinnedByteArrayCharged(af, 8L);
      AllocationCharge.newAlignedPinnedByteArrayCharged(af, 0L, 8L);
      yes(af.allocCounter.get() == -64L && AllocationCharge.newByteArrayBytes(9L) == 32L, "atomic totals/formula"); });
    leg("pos-charge-wrap", () -> {
      Fiber af = new Fiber(100000L, 100000, false);
      AllocationCharge.chargeAfterSuccess(af, Long.MAX_VALUE);
      AllocationCharge.chargeAfterSuccess(af, Long.MAX_VALUE);
      yes(af.allocCounter.get() == 2L, "wrap total " + af.allocCounter.get()); });
    leg("pos-spill-restore", () -> {
      Fiber f = new Fiber(100000L, 100000, false);
      yes(f.reserve(0, 1020), "grow reserve refused"); Object keep = new Object(); f.pushR(keep);
      for (int i = 1; i < 1020; i++) f.pushR(null);
      yes(f.reserve(0, 10), "spill reserve refused");
      Fiber.StackView v = f.exportForClone();
      yes(v.rsp == 2 && v.committedR == 1020 && v.rs[0] instanceof Fiber.SavedSegment, "spill shape rsp=" + v.rsp + " cR=" + v.committedR);
      f.restoreSegment((Fiber.SavedSegment) v.rs[0]); Fiber.StackView w = f.exportForClone();
      yes(w.rsp == 1020 && w.committedR == 0 && w.rs[0] == keep, "restore shape rsp=" + w.rsp); });
    leg("neg-charge-nulls", () -> {
      yes(throwsType(() -> AllocationCharge.chargeAfterSuccess(null, 1L), NullPointerException.class), "null fiber accepted");
      yes(throwsType(() -> AllocationCharge.newByteArrayBytes(-5L), IndexOutOfBoundsException.class), "negative size accepted");
      yes(throwsType(() -> AllocationCharge.otherKindBytes("MVar"), UnsupportedOperationException.class), "OWED kind counted");
      Fiber af = new Fiber(100000L, 100000, false);
      yes(throwsType(() -> AllocationCharge.newByteArrayCharged(af, -1L), IndexOutOfBoundsException.class), "neg charged alloc accepted");
      yes(af.allocCounter.get() == 0L && af.unchargedAllocBytes == 0L, "failed alloc charged"); });
    leg("neg-pool-full-untouched", () -> {
      StackBankPool p = new StackBankPool();
      for (int i = 0; i < 9; i++) yes(p.release(new long[64], new Object[64], 0), "early decline " + i);
      long[] ws = new long[64]; Object[] rs = new Object[64]; rs[0] = "keep";
      yes(!p.release(ws, rs, 1), "full pool accepted 10th pair");
      yes(rs[0] == "keep", "declined release scrubbed caller arrays"); });
    leg("neg-pool-miss-bankless", () -> {
      StackBankPool e = new StackBankPool(); Fiber f = Fiber.newScheduledFiber(1000L, 100000, false);
      long[] w0 = f.exportForClone().ws; Object[] r0 = f.exportForClone().rs;
      yes(!e.acquireInto(f) && e.acquireMisses() == 1, "empty pool hit");
      yes(f.exportForClone().ws == w0 && f.exportForClone().rs == r0, "miss changed banks");
      Fiber g = Fiber.newPooledScheduledFiber(null, 0, 1000L, 100000, false);
      yes(g.exportForClone().ws.length == 64 && g.exportForClone().rs.length == 64, "fresh-default banks shape"); });
    leg("neg-reserve-limit", () -> {
      Fiber f = new Fiber(100000L, 2000, false); int beforeR = f.exportForClone().rsp;
      yes(!f.reserve(0, 3000), "over-limit reserve accepted");
      yes(f.exportForClone().rsp == beforeR && f.raised != null, "refused reserve mutated depths"); });
    leg("neg-install-shape", () -> {
      Fiber f = Fiber.newScheduledFiber(1000L, 100000, false);
      long[] w0 = f.exportForClone().ws; Object[] r0 = f.exportForClone().rs;
      yes(throwsType(() -> f.installPooledBanks(new long[32], new Object[32]), IllegalArgumentException.class), "wrong shape installed");
      yes(f.exportForClone().ws == w0 && f.exportForClone().rs == r0, "refused install touched banks"); });
    System.out.println(fails == 0 ? "W290E05 OK" : "W290E05 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        fib, chg, pool = (p.read_text() for p in SRC)
        funnel = chg[chg.index("private static ByteArray chargeCounted"):chg.index("public static void chargeAfterSuccess")]
        self.assertNotIn("chargeAfterSuccess(f, newByteArrayBytes(nBytes))", funnel); self.assertIn("getAndAdd(-bytes)", funnel)
        direct = chg[chg.index("public static void chargeAfterSuccess"):chg.index("public static ByteArray newByteArrayCharged")]
        self.assertIn("f.allocCounter.getAndAdd(-bytes);", direct); self.assertNotIn("AllocationCounterOps.chargeCurrent(f, bytes);", direct)
        into = pool[pool.index("boolean acquireInto(Fiber f)"):pool.index("boolean release(long[] ws, Object[] rs)")]
        self.assertLess(into.index("size == 0"), into.index("synchronized (this)")); self.assertIn("volatile int size;", pool)
        rel = pool[pool.index("boolean release(long[] ws, Object[] rs, int liveRhw)"):pool.index("private static void scrub")]
        self.assertLess(rel.index("size >= MAX_PAIRS"), rel.index("synchronized (this)"))
        offer = fib[fib.index("private void offerBanksToPool"):fib.index("Note [Slice G fiber carrier recycling]")]
        self.assertLess(offer.index("INITIAL_BANK_SLOTS"), offer.index("caps.get(c)"))
        restore = fib[fib.index("void restoreSegment(SavedSegment prev)"):fib.index("private int grow(int current, int needed)")]
        self.assertNotIn("Arrays.fill(departingRs", restore); self.assertIn("rs[0] = prev;", fib[fib.index("private void spillSegment()"):fib.index("void restoreSegment")])
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS_CP / "ghcjvm/rts/Fiber.class"
        stale = not cls_file.is_file() or any(s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in SRC)
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290e05-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W290E05Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-Dghcjvm.fastRuntime=true",
                            "--enable-native-access=ALL-UNNAMED", "-cp", f"{self.cp}:{RTS_CP}",
                            "ghcjvm.rts.W290E05Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
