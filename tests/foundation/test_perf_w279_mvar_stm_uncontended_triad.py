#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w279-s4b: uncontended MVar/STM fast-path streamlines.

MVar's ten single-carrier gates shared one fused lane
(``singleCarrierLane``: mounted capability's opaque carrier probe before
the global registration probe, strictly stronger conjunction) and read
the cell with ``STATE.getOpaque`` inside the verified branch (sole-writer
premise; publish stays ``setRelease``, multi-cap lanes keep
``getAcquire``+CAS). ``Capability.isCurrentCarrierOpaque`` is the fused
probe; ``StmTxn`` read/write null refusals are inline compares with a
cold helper (same NPE type/message). Regression: pre-fix shape had ten
volatile ``STATE.get`` gates and no fused lane. Positive (+): sync-fast
ping-pong incl. null payload, 2-TVar bank conservation. Negative (-):
misses leave the cell intact, null TVar refuses, second carrier faults.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MV, ST, CAP = (ROOT / f"jvm/rts/src/ghcjvm/rts/{n}.java" for n in ("MVar", "StmTxn", "Capability"))
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.util.List;
import java.util.concurrent.CountDownLatch;
public final class W279MVarCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  public static void main(String[] a) throws Exception {
    Fiber f = new Fiber(1000000L, 100000, false);
    MVar mv = new MVar();
    ok("w279.neg-empty-miss", mv.tryTakeSyncFast(f) == MVar.FAST_MISS
        && mv.tryReadSyncFast(f) == MVar.FAST_MISS && mv.isEmpty());
    for (int i = 0; i < 2000; i++) {
      ok("w279.pp-put", mv.tryPutSyncFast(f, (long) i)) ;
      if (i == 1999) break;
      ok("w279.pp-read", (Long) mv.tryReadSyncFast(f) == (long) i);
      ok("w279.pp-take", (Long) mv.tryTakeSyncFast(f) == (long) i);
    }
    ok("w279.pp-last", (Long) mv.tryTakeSyncFast(f) == 1999L);
    // Negative: put into FULL refuses and leaves the value intact.
    ok("w279.neg-full-put", mv.tryPutSyncFast(f, "x") && !mv.tryPutSyncFast(f, "y")
        && "x".equals(mv.tryReadSyncFast(f)) && "x".equals(mv.tryTakeSyncFast(f)));
    // Null payload round-trips as a real value, not a miss.
    ok("w279.null-payload", mv.tryPutSyncFast(f, null)
        && mv.tryReadSyncFast(f) == null && mv.tryTakeSyncFast(f) == null && mv.isEmpty());
    // Capability fused probe + second-carrier refusal.
    Capability cap = new Capability(0);
    Thread self = Thread.currentThread();
    ok("w279.cap-unbound", !cap.isCurrentCarrierOpaque());
    cap.casBind(self);
    try {
      ok("w279.cap-bound", cap.isCurrentCarrierOpaque());
      CountDownLatch hold = new CountDownLatch(1);
      Thread other = Thread.ofPlatform().start(() -> {
        try { hold.await(); } catch (InterruptedException e) { Thread.currentThread().interrupt(); }
      });
      boolean fault = false;
      try { cap.casBind(other); } catch (IllegalStateException e) { fault = true; }
      hold.countDown(); other.join();
      ok("w279.neg-second-carrier", fault && cap.isCurrentCarrierOpaque());
    } finally { cap.casUnbind(self); }
    ok("w279.cap-unbound2", !cap.isCurrentCarrierOpaque());
    // STM bank: read-your-write + conservation over 500 transfers.
    List<String> noTrace = StmTxn.NO_TRACE;
    TVar accA = new TVar(500L, noTrace);
    TVar accB = new TVar(0L, noTrace);
    for (int i = 0; i < 500; i++) {
      StmTxn txn = StmTxn.acquire(f, noTrace);
      long av = (Long) txn.read(accA);
      txn.write(accA, av - 1);
      ok("w279.stm-ryw", (Long) txn.read(accA) == av - 1);
      txn.write(accB, (Long) txn.read(accB) + 1);
      ok("w279.stm-commit", txn.finish(f, false) == StmTxn.Outcome.COMMITTED);
    }
    ok("w279.stm-conservation", (Long) accA.readRaw() + (Long) accB.readRaw() == 500L);
    // Negative: null TVar refuses with the exact B3 messages, mutating nothing.
    StmTxn txn2 = StmTxn.acquire(f, noTrace);
    String rm = null, wm = null;
    try { txn2.read(null); } catch (NullPointerException e) { rm = e.getMessage(); }
    try { txn2.write(null, 1L); } catch (NullPointerException e) { wm = e.getMessage(); }
    ok("w279.neg-null-tvar", "readTVar# of null TVar".equals(rm)
        && "writeTVar# of null TVar".equals(wm));
    txn2.finish(f, false);
    System.out.println("w279 all cases passed");
  }
}
"""
def _sizes() -> dict[str, int]:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(RTS_CP), "ghcjvm.rts.MVar",
                          "ghcjvm.rts.StmTxn", "ghcjvm.rts.Capability"],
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
            cur = s.split("(", 1)[0].split()[-1]; sizes.setdefault(cur, 0)
    return sizes
class W279Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/MVar.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W279MVarCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        mv, st, cap = (p.read_text(encoding="utf-8") for p in (MV, ST, CAP))
        self.assertEqual(mv.count("singleCarrierLane(f)"), 10)
        self.assertEqual(mv.count("STATE.getOpaque(this)"), 10)
        self.assertNotIn("STATE.get(this)", mv)
        self.assertIn("boolean isCurrentCarrierOpaque()", cap)
        self.assertIn("nullTVarCold", st)
        self.assertNotIn("Objects.requireNonNull(tv", st)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_bytecode(self) -> None:
        sizes = _sizes()
        for n in ("put", "take", "read", "tryPutSyncFast", "tryTakeSyncFast",
                  "tryReadSyncFast", "singleCarrierLane", "isCurrentCarrierOpaque",
                  "carrierOpaque", "nullTVarCold"):
            self.assertIn(n, sizes); self.assertLessEqual(sizes[n], 325, n)
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W279MVarCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:])
        for m in ("ok w279.neg-empty-miss", "ok w279.pp-last", "ok w279.neg-full-put",
                  "ok w279.null-payload", "ok w279.cap-bound", "ok w279.neg-second-carrier",
                  "ok w279.stm-conservation", "ok w279.neg-null-tvar",
                  "w279 all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
