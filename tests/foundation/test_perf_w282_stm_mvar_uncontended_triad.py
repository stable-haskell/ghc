#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w282-s5b: uncontended STM/MVar witness-load tightening.
Pre-fix: each sync-fast MVar op loaded f.mountedCap twice (fastSyncGate inbox
leg + singleCarrierLane), tryRead lacked the single-carrier Contended-FULL
direct read read()/tryReadSyncFast already had (forced an RtsLock trip), and
StmTxn 1-2 TVar read/write reloaded inlineSize 4x per op (8x in indexOf).
Fix threads one entry witness (capability / inlineSize) through each gate;
every VarHandle mode (opaque/release verified lane, acquire+CAS general,
locked contended) and trace/bank shape is unchanged (INV-RTS-002/-004).
(+): sync-fast + bank MVar ping-pong incl. null payload and tryRead flag,
1/2/3/8-TVar STM commits with read-your-write. (-): empty-take/read miss,
full-put refusal leaves value intact, null TVar read/write NPEs."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MV = ROOT / "jvm/rts/src/ghcjvm/rts/MVar.java"
ST = ROOT / "jvm/rts/src/ghcjvm/rts/StmTxn.java"
RTS = ROOT / ".build/jvm/rts"
POS = ("mvar-syncfast-pingpong", "mvar-bank-roundtrip", "mvar-null-payload", "stm-small-commit")
NEG = ("mvar-empty-refuses", "mvar-full-refuses", "stm-null-tvar-refuses")
JAVA = r"""package ghcjvm.rts;
import java.util.List;
public final class W282S5bCheck {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static final Fiber F = new Fiber(1000000L, 100000, false);
  static final List<String> NT = StmTxn.NO_TRACE;
  public static void main(String[] a) {
    leg("mvar-syncfast-pingpong", () -> {
      MVar mv = new MVar();
      for (int i = 0; i < 500; i++) {
        yes(mv.tryPutSyncFast(F, (long) i), "put " + i);
        yes((Long) mv.tryReadSyncFast(F) == (long) i, "readsync " + i);
        yes(mv.tryRead(F) == Abi.CONTINUE && F.w[0] == 1 && (Long) F.r[0] == (long) i, "tryRead " + i);
        yes((Long) mv.tryTakeSyncFast(F) == (long) i, "take " + i);
      }
      yes(mv.isEmpty(), "drained");
    });
    leg("mvar-bank-roundtrip", () -> {
      MVar mv = new MVar();
      F.r[1] = "v1"; yes(mv.put(F) == Abi.CONTINUE, "put");
      yes(mv.read(F) == Abi.CONTINUE && "v1".equals(F.r[0]) && F.r[1] == null, "read");
      yes(mv.tryRead(F) == Abi.CONTINUE && F.w[0] == 1 && "v1".equals(F.r[0]), "tryRead");
      yes(mv.take(F) == Abi.CONTINUE && "v1".equals(F.r[0]) && F.r[1] == null, "take");
      F.r[1] = 7L; yes(mv.tryPut(F) == Abi.CONTINUE && F.w[0] == 1, "tryPut");
      yes(mv.tryTake(F) == Abi.CONTINUE && F.w[0] == 1 && (Long) F.r[0] == 7L, "tryTake");
    });
    leg("mvar-null-payload", () -> {
      MVar mv = new MVar();
      yes(mv.tryPutSyncFast(F, null) && mv.tryReadSyncFast(F) == null && mv.tryTakeSyncFast(F) == null && mv.isEmpty(), "sync-null");
      F.r[1] = null; yes(mv.put(F) == Abi.CONTINUE && mv.tryRead(F) == Abi.CONTINUE && F.w[0] == 1 && F.r[0] == null, "bank-null-read");
      yes(mv.take(F) == Abi.CONTINUE && F.r[0] == null && mv.isEmpty(), "bank-null-take");
    });
    leg("stm-small-commit", () -> {
      TVar x = new TVar(10L, NT), y = new TVar(20L, NT), z = new TVar(30L, NT);
      StmTxn t = StmTxn.acquire(F, NT);
      yes((Long) t.read(x) == 10L, "read1"); t.write(x, 11L);
      yes((Long) t.read(x) == 11L, "read-your-write");
      yes((Long) t.read(y) == 20L, "read2"); t.write(y, 21L);
      yes((Long) t.read(z) == 30L, "read3-general"); t.write(z, 31L);
      yes(t.finish(F, false) == StmTxn.Outcome.COMMITTED, "commit3");
      yes((Long) x.snapshot().value == 11L && (Long) y.snapshot().value == 21L && (Long) z.snapshot().value == 31L, "published");
      TVar[] many = new TVar[8]; StmTxn t2 = StmTxn.acquire(F, NT);
      for (int i = 0; i < 8; i++) { many[i] = new TVar((long) i, NT); yes((Long) t2.read(many[i]) == (long) i, "read8-" + i); t2.write(many[i], (long) (i + 100)); }
      yes(t2.finish(F, false) == StmTxn.Outcome.COMMITTED, "commit8");
      for (int i = 0; i < 8; i++) yes((Long) many[i].snapshot().value == (long) (i + 100), "pub8-" + i);
      StmTxn t3 = StmTxn.acquire(F, NT);
      yes((Long) t3.read(x) == 11L && t3.finish(F, false) == StmTxn.Outcome.COMMITTED, "pooled-reuse-readonly");
    });
    leg("mvar-empty-refuses", () -> {
      MVar mv = new MVar();
      yes(mv.tryTakeSyncFast(F) == MVar.FAST_MISS && mv.tryReadSyncFast(F) == MVar.FAST_MISS, "sync-miss");
      yes(mv.tryRead(F) == Abi.CONTINUE && F.w[0] == 0, "tryRead0");
      yes(mv.tryTake(F) == Abi.CONTINUE && F.w[0] == 0 && mv.isEmpty(), "tryTake0");
    });
    leg("mvar-full-refuses", () -> {
      MVar mv = new MVar();
      yes(mv.tryPutSyncFast(F, "keep") && !mv.tryPutSyncFast(F, "drop"), "sync-put-full");
      F.r[1] = "drop2"; yes(mv.tryPut(F) == Abi.CONTINUE && F.w[0] == 0, "bank-put-full");
      yes("keep".equals(mv.tryReadSyncFast(F)) && "keep".equals(mv.tryTakeSyncFast(F)) && mv.isEmpty(), "intact-after-refusal");
    });
    leg("stm-null-tvar-refuses", () -> {
      StmTxn t = StmTxn.acquire(F, NT); String rm = null, wm = null;
      try { t.read(null); } catch (NullPointerException e) { rm = e.getMessage(); }
      try { t.write(null, 1); } catch (NullPointerException e) { wm = e.getMessage(); }
      yes("readTVar# of null TVar".equals(rm) && "writeTVar# of null TVar".equals(wm), "npe-msgs");
      t.finish(F, false);
    });
    System.out.println(fails == 0 ? "W282 SUMMARY ok" : "W282 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_witness_shapes(self) -> None:
        mv, st = MV.read_text(), ST.read_text()
        self.assertIn("singleCarrierLane(cap)", mv); self.assertIn("fastSyncGate(f, cap)", mv)
        self.assertIn("singleCarrierLane(Capability c)", mv)
        self.assertIn("Note [W282 Single Witness Capability Load]", mv)
        self.assertIn("readSmall2(tv, n)", st); self.assertIn("writeSmall2(tv, value, n)", st)
        self.assertNotIn("return readSmall2(tv);", st); self.assertNotIn("if (!fastSyncGate(f))", mv)
        self.assertGreaterEqual(mv.count("instanceof Contended c && c.full"), 2)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS / "ghcjvm/rts/MVar.class"
        stale = not cls_file.is_file() or any(s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in (MV, ST))
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w282-s5b-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W282S5bCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{RTS}", "ghcjvm.rts.W282S5bCheck"],
                           cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-4000:] + p.stdout[-4000:])
        for marker in POS + NEG:
            self.assertIn("ok " + marker, p.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
