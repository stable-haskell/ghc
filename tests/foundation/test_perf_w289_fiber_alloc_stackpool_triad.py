#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w289-e05: slim Fiber nursery + StackBankPool paths.

Spawn/park transitions shed per-transition bookkeeping: StackBankPool
hits/misses are plain longs (no AtomicLong RMW fence on a stash hit;
shared-path increments stay exact under the monitor), acquireInto installs
pooled banks with no BankPair record allocation, recycled-carrier
counter reset uses lazySet (shell still
unpublished under the checkout lock), and AllocationCharge's buffered leg
accumulates directly (identical to chargeCurrent's active leg) without
the snapshot load or funnel call. Totals, scrub post-state, and refusals
are unchanged.
* regression: plain-long pool counters, acquireInto present, release
  scrub stays under the monitor after the full-pool decline (untouched
  caller arrays), lazySet in Fiber, snap-gated charge gone.
* positive (+): pooled roundtrip installs the same arrays scrubbed;
  buffered charges (snap true and false) and atomic charges land exact
  totals; charged byte-array allocation counts 8*(2+ceil(n/8)).
* negative (-): null fiber, negative size, OWED kind, wrong-size/null
  bank release declined, empty-pool acquireInto miss leaves banks empty.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class W289Check {
  static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  static boolean throwsType(Runnable r, Class<?> c) {
    try { r.run(); return false; } catch (Throwable t) { return c.isInstance(t); } }
  public static void main(String[] a) {
    // Positive: pool roundtrip installs released arrays, scrubbed to bound.
    StackBankPool p = new StackBankPool();
    long[] ws = new long[Fiber.INITIAL_BANK_SLOTS];
    Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
    rs[0] = "s0"; rs[1] = "s1"; rs[3] = "s3";
    ok("w289.release-stash", p.release(ws, rs, 4));
    Fiber f = Fiber.newScheduledFiber(1000L, 100000, false);
    ok("w289.acquireInto-hit", p.acquireInto(f));
    Fiber.StackView v = f.exportForClone();
    ok("w289.same-arrays", v.ws == ws && v.rs == rs);
    boolean clean = true;
    for (int i = 0; i < 4; i++) clean &= rs[i] == null;
    ok("w289.scrubbed", clean && p.acquireHits() == 1 && p.acquireMisses() == 0);
    // Positive: buffered charges land exact totals with either snap bit.
    Fiber bf = new Fiber(100000L, 100000, false);
    bf.nurseryBufferingActive = true; bf.singleUnboundedSnap = false;
    AllocationCharge.chargeAfterSuccess(bf, 48L);
    ok("w289.buffered-nosnap", bf.unchargedAllocBytes == 48L && bf.allocCounter.get() == 0L);
    bf.singleUnboundedSnap = true;
    AllocationCharge.chargeAfterSuccess(bf, 16L);
    ok("w289.buffered-snap", bf.unchargedAllocBytes == 64L);
    bf.flushNurseryAlloc();
    ok("w289.flush-total", bf.allocCounter.get() == -64L && bf.unchargedAllocBytes == 0L);
    Fiber af = new Fiber(100000L, 100000, false);
    AllocationCharge.chargeAfterSuccess(af, 24L);
    ok("w289.atomic-charge", af.allocCounter.get() == -24L);
    AllocationCharge.newByteArrayCharged(af, 8L);
    ok("w289.bytearray-charge", af.allocCounter.get() == -48L);
    // Negative: refusals fail closed; declines leave state untouched.
    ok("w289.neg-null-fiber", throwsType(() -> AllocationCharge.chargeAfterSuccess(null, 1L), NullPointerException.class));
    ok("w289.neg-neg-size", throwsType(() -> AllocationCharge.newByteArrayBytes(-5L), IndexOutOfBoundsException.class));
    ok("w289.neg-owed-kind", throwsType(() -> AllocationCharge.otherKindBytes("MVar"), UnsupportedOperationException.class));
    ok("w289.neg-wrong-size", !p.release(new long[32], new Object[32], 0));
    ok("w289.neg-null-banks", !p.release(null, null, 0));
    StackBankPool empty = new StackBankPool();
    Fiber mf = Fiber.newScheduledFiber(1000L, 100000, false);
    ok("w289.neg-acquire-miss", !empty.acquireInto(mf) && empty.acquireMisses() == 1);
    ok("w289.neg-bad-mount", throwsType(() -> mf.mountPooledBanks(new long[32], new Object[32]), IllegalArgumentException.class));
    System.out.println("w289 all cases passed");
  }
}
"""
class W289Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Fiber.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W289Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        pool = (RTS / "StackBankPool.java").read_text(encoding="utf-8")
        fib = (RTS / "Fiber.java").read_text(encoding="utf-8")
        chg = (RTS / "AllocationCharge.java").read_text(encoding="utf-8")
        self.assertNotIn("AtomicLong hits", pool); self.assertNotIn("AtomicLong misses", pool)
        self.assertIn("private long hits;", pool); self.assertIn("private long misses;", pool)
        self.assertIn("boolean acquireInto(Fiber f)", pool)
        self.assertLessEqual(pool.count("new BankPair"), 2)
        rel = pool[pool.index("boolean release(long[] ws, Object[] rs, int liveRhw)"):]
        self.assertLess(rel.index("synchronized (this)"), rel.index("scrub(rs, liveRhw);", rel.index("synchronized (this)")))
        self.assertIn("void installPooledBanks(long[] banksW, Object[] banksR)", fib)
        self.assertIn("allocCounter.lazySet(0L);", fib)
        self.assertIn(".bankPool.acquireInto(f)", fib)
        self.assertNotIn("f.nurseryBufferingActive && f.singleUnboundedSnap", chg)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        env = dict(os.environ); env["LC_ALL"] = "C"
        p = subprocess.run(["java", "-Xverify:all", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}",
                            "ghcjvm.rts.W289Check"], capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w289.release-stash", "ok w289.acquireInto-hit", "ok w289.same-arrays",
                  "ok w289.scrubbed", "ok w289.buffered-nosnap", "ok w289.buffered-snap",
                  "ok w289.flush-total", "ok w289.atomic-charge", "ok w289.bytearray-charge",
                  "ok w289.neg-null-fiber", "ok w289.neg-neg-size", "ok w289.neg-owed-kind",
                  "ok w289.neg-wrong-size", "ok w289.neg-null-banks", "ok w289.neg-acquire-miss",
                  "ok w289.neg-bad-mount", "w289 all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
