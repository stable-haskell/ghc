#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w284-s5a: slim uncontended MVar/STM fast paths.

TVar optimistic snapshots drop their redundant VALUE/VERSION re-reads
(6 acquires -> 4): every writer brackets VALUE/VERSION releases with
SEQ (odd in flight, even after), so an unchanged even SEQ bracket alone
proves no commit interleaved (Note [Snapshot Version Stability / ABA]);
single-capability publishes ride the shared publishReleases leaf;
StmTxn.validateReads skips its speculative pre-scan for inline-only
<=2-TVar logs (authoritative under-lock check unchanged); MVar's dead
queue predicates are retired. All VarHandle ordering (INV-RTS-004) and
contention fallbacks (bounded triples -> commitLock, CAS -> RtsLock
slow paths) are unchanged.
* regression: val2/ver2 reads gone, per-method getAcquire counts drop
  (snapshotSeam 6->4, appendSnapshotInto 8->6, appendSnapshotIntoSmall
  6->4), pre-scan skip + dead-predicate removal present.
* positive (+): consistent (version,value) pairs across commits incl.
  same-value ABA republish inside the seam window; fresh/stale STM
  validation; MVar put/read/take roundtrip.
* negative (-): version-mismatched writes abort without publishing;
  tryTake/tryPut on empty/full cells fail without parking.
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
public final class W284Check {
  static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  static void commit(TVar t, long ver, Object v) { t.commitLock.lock();
    try { t.publishWriteFused(ver, v, null, 0); } finally { t.commitLock.unlock(); } }
  public static void main(String[] a) {
    TVar t = new TVar("A", StmTxn.NO_TRACE);
    TVar.Snapshot s0 = t.snapshot();
    ok("w284.tvar-initial", s0.version == 1 && "A".equals(s0.value));
    commit(t, 1, "B");
    TVar.Snapshot s1 = t.snapshot();
    ok("w284.tvar-commit", s1.version == 2 && "B".equals(s1.value));
    // ABA: republish same value inside the seam window; no torn pair.
    TVar.Snapshot s2 = t.snapshotSeam(() -> { commit(t, 2, "X"); commit(t, 3, "B"); }, null);
    ok("w284.tvar-aba-consistent", s2.version == 4 && "B".equals(s2.value));
    // Negative: mismatched writes abort without publishing.
    ok("w284.neg-locked-abort", !t.applyWriteLocked(99, "Z", null) && "B".equals(t.snapshot().value));
    ok("w284.neg-singlecap-abort", t.publishWriteSingleCap(99, "Z", null, 0) == TVar.COMMIT_ABORTED
        && "B".equals(t.snapshot().value) && t.version() == 4);
    // StmTxn <=2-TVar validation: fresh true, externally bumped false.
    StmTxn tx = new StmTxn(StmTxn.NO_TRACE);
    ok("w284.stm-read", "B".equals(tx.read(t)));
    ok("w284.stm-validate-fresh", tx.validate());
    commit(t, 4, "C");
    ok("w284.stm-validate-stale", !tx.validate());
    // MVar uncontended roundtrip on the CAS lane (unmounted fiber).
    MVar mv = new MVar(); Fiber f = new Fiber(100000L, 100000, false);
    f.r[1] = "v1"; ok("w284.mvar-put", mv.put(f) == Abi.CONTINUE && mv.isFull());
    ok("w284.mvar-read", mv.read(f) == Abi.CONTINUE && "v1".equals(f.r[0]));
    f.r[1] = "v2"; ok("w284.neg-mvar-tryput-full", mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 0);
    ok("w284.mvar-take", mv.take(f) == Abi.CONTINUE && "v1".equals(f.r[0]) && mv.isEmpty());
    ok("w284.neg-mvar-trytake-empty", mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0);
    System.out.println("w284 all cases passed");
  }
}
"""
def _acquires(method: str) -> int:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(RTS_CP), "ghcjvm.rts.TVar"],
                         capture_output=True, text=True, timeout=120).stdout
    n, on = 0, False
    for line in out.splitlines():
        s = line.strip()
        if s.endswith(";") and "(" in s and not s[0].isdigit():
            on = s.split("(", 1)[0].split()[-1] == method
        elif on and "VarHandle.getAcquire" in s:
            n += 1
    return n
class W284Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/TVar.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w284-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W284Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        tv = (RTS / "TVar.java").read_text(encoding="utf-8")
        tx = (RTS / "StmTxn.java").read_text(encoding="utf-8")
        mv = (RTS / "MVar.java").read_text(encoding="utf-8")
        self.assertNotIn("val2", tv); self.assertNotIn("ver2", tv)
        self.assertEqual(tv.count("SEQ.getAcquire(this)"), 6)
        self.assertEqual(tv.count("publishReleases(expectedVersion, newValue)"), 4)
        self.assertIn("overflowReads == null && inlineSize <= 2", tx)
        self.assertNotIn("boolean hasTakeWaiters()", mv)
        self.assertNotIn("boolean queuesEmpty()", mv)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_bytecode(self) -> None:
        self.assertEqual(_acquires("snapshotSeam"), 4)
        self.assertEqual(_acquires("appendSnapshotInto"), 6)
        self.assertEqual(_acquires("appendSnapshotIntoSmall"), 4)
    def test_positive_negative(self) -> None:
        env = dict(os.environ); env["LC_ALL"] = "C"
        p = subprocess.run(["java", "-Xverify:all", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}",
                            "ghcjvm.rts.W284Check"], capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w284.tvar-initial", "ok w284.tvar-commit", "ok w284.tvar-aba-consistent",
                  "ok w284.neg-locked-abort", "ok w284.neg-singlecap-abort", "ok w284.stm-read",
                  "ok w284.stm-validate-fresh", "ok w284.stm-validate-stale", "ok w284.mvar-put",
                  "ok w284.mvar-read", "ok w284.neg-mvar-tryput-full", "ok w284.mvar-take",
                  "ok w284.neg-mvar-trytake-empty", "w284 all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
