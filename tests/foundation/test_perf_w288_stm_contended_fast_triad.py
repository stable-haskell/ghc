#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-e03): contended STM fast logging/validation.
Regression: single-TVar commits blocked on commitLock.lock() (no stale probe
or TTAS spin), validateReads n<=2 rode generic lockInlineN + 8-slot chain,
readSlow/write-tail misses allocated TVar.Snapshot on nested/full-log shapes.
Fix: acquireSingle TTAS+stale probe, validateInline1/2, recordReadFast
(W288 Notes in sources; StmFamily emission owner pinned by w199 unchanged).
Positive: contended single increments, 2-TVar ring, nested merge, fresh/stale
validate, 9-TVar overflow. Negative: outside/null refusals, stale abort, empty retry."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"; CMP_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler"
JAVA = r'''
package ghcjvm.rts;
import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.*;
import java.util.concurrent.*;
import java.util.concurrent.atomic.*;
public final class W288Probe {
  static void ok(List<String> bad, String n, boolean b) {
    System.out.println((b ? "ok w288: " : "FAIL ") + n); if (!b) bad.add(n); }
  static Fiber fiber() { return new Fiber(50_000, 1 << 16, false); }
  static int len(Class<?> cls, String name) throws Exception {
    try (var in = cls.getResourceAsStream(cls.getSimpleName() + ".class")) {
      byte[] bytes = in.readAllBytes(); int best = -1;
      for (var m : ClassFile.of().parse(bytes).methods()) {
        if (m.methodName().stringValue().equals(name) && m.code().isPresent()
            && m.code().get() instanceof CodeAttribute attr) {
          best = Math.max(best, attr.codeLength()); } }
      return best; } }
  static void budget(List<String> bad) throws Exception {
    for (String m : new String[] {"read", "write", "finishInline1", "validateReads",
        "validateInline1", "validateInline2", "acquireSingle", "recordReadFast"}) {
      int v = len(StmTxn.class, m); ok(bad, "budget-" + m, v < 0 || v <= 325); }
    for (String m : new String[] {"appendSnapshotIntoIfRoom", "applyWriteSingleCap"}) {
      int v = len(TVar.class, m); ok(bad, "budget-" + m, v < 0 || v <= 325); } }
  public static void main(String[] a) throws Exception {
    List<String> bad = new ArrayList<>(); List<String> trace = StmTxn.NO_TRACE;
    budget(bad);
    TVar c = new TVar(0L, trace); AtomicLong done = new AtomicLong();
    AtomicBoolean fail = new AtomicBoolean(); CountDownLatch go = new CountDownLatch(1);
    Thread[] ts = new Thread[4];
    for (int w = 0; w < 4; w++) { ts[w] = Thread.ofPlatform().start(() -> {
      Fiber f = fiber(); try { go.await(); } catch (InterruptedException e) { return; }
      for (int k = 0; k < 250 && !fail.get(); k++) { while (true) {
        StmTxn t = StmTxn.acquire(f, trace); long v = (Long) t.read(c); t.write(c, v + 1);
        var o = t.finish(f, false);
        if (o == StmTxn.Outcome.COMMITTED) { done.incrementAndGet(); break; }
        if (o != StmTxn.Outcome.ABORTED) { fail.set(true); break; } } } }); }
    go.countDown(); for (Thread t : ts) { t.join(120000); }
    ok(bad, "p-single-contend", !fail.get() && done.get() == 1000 && (Long) c.readRaw() == 1000L);
    TVar[] acc = new TVar[4]; for (int i = 0; i < 4; i++) { acc[i] = new TVar(100000L, trace); }
    AtomicBoolean fail2 = new AtomicBoolean(); CountDownLatch go2 = new CountDownLatch(1);
    Thread[] ts2 = new Thread[4];
    for (int w = 0; w < 4; w++) { final TVar from = acc[w], to = acc[(w + 1) % 4];
      ts2[w] = Thread.ofPlatform().start(() -> {
      Fiber f = fiber(); try { go2.await(); } catch (InterruptedException e) { return; }
      for (int k = 0; k < 150 && !fail2.get(); k++) { while (true) {
        StmTxn t = StmTxn.acquire(f, trace);
        long av = (Long) t.read(from); t.write(from, av - 1);
        long bv = (Long) t.read(to); t.write(to, bv + 1);
        var o = t.finish(f, false);
        if (o == StmTxn.Outcome.COMMITTED) { break; }
        if (o != StmTxn.Outcome.ABORTED && o != StmTxn.Outcome.CONFLICT) { fail2.set(true); break; } } } }); }
    go2.countDown(); for (Thread t : ts2) { t.join(120000); }
    long sum = 0; for (TVar tv : acc) { sum += (Long) tv.readRaw(); }
    ok(bad, "p-bank-ring", !fail2.get() && sum == 400000L);
    TVar na = new TVar(1, trace), nb = new TVar(2, trace); StmTxn parent = new StmTxn(trace); parent.read(na);
    StmTxn child = parent.beginOrElse(); child.read(nb); child.write(nb, 3);
    ok(bad, "p-nested-merge", parent.commitChildEx(child) == StmTxn.ChildCommit.MERGED
        && parent.finish(fiber(), false) == StmTxn.Outcome.COMMITTED && (Integer) nb.readRaw() == 3);
    TVar v1 = new TVar(1, trace), v2 = new TVar(2, trace);
    StmTxn fresh1 = new StmTxn(trace); fresh1.read(v1);
    StmTxn fresh2 = new StmTxn(trace); fresh2.read(v1); fresh2.read(v2);
    boolean freshOk = fresh1.validate() && fresh2.validate(); StmTxn bump = new StmTxn(trace); bump.read(v1); bump.write(v1, 9); bump.finish(fiber(), false);
    ok(bad, "p-validate", freshOk && !fresh1.validate() && !fresh2.validate());
    TVar[] nine = new TVar[9]; StmTxn big = new StmTxn(trace);
    for (int i = 0; i < 9; i++) { nine[i] = new TVar(i, trace); big.read(nine[i]); big.write(nine[i], i + 100); }
    boolean bigOk = big.finish(fiber(), false) == StmTxn.Outcome.COMMITTED;
    for (int i = 0; i < 9 && bigOk; i++) { bigOk = (Integer) nine[i].readRaw() == i + 100; }
    ok(bad, "p-overflow9", bigOk);
    boolean outside = false, outsideW = false, nullR = false, nullW = false, nullF = false;
    TVar tv = new TVar(1, trace);
    try { Stm.readTVar(fiber(), tv); } catch (IllegalStateException e) { outside = true; }
    try { Stm.writeTVar(fiber(), tv, 2); } catch (IllegalStateException e) { outsideW = true; }
    try { new StmTxn(trace).read(null); } catch (NullPointerException e) { nullR = true; }
    try { new StmTxn(trace).write(null, 1); } catch (NullPointerException e) { nullW = true; }
    try { Stm.readTVar(null, tv); } catch (NullPointerException e) { nullF = true; }
    ok(bad, "n-refusals", outside && outsideW && nullR && nullW && nullF && (Integer) tv.readRaw() == 1);
    TVar sv = new TVar(10, trace); StmTxn stale = new StmTxn(trace); stale.read(sv); stale.write(sv, 11);
    StmTxn ext = new StmTxn(trace); ext.read(sv); ext.write(sv, 99); ext.finish(fiber(), false);
    ok(bad, "n-stale-single", stale.finish(fiber(), false) == StmTxn.Outcome.ABORTED
        && (Integer) sv.readRaw() == 99);
    ok(bad, "n-empty-retry", new StmTxn(trace).finish(fiber(), true) == StmTxn.Outcome.ABORTED);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
    System.out.println("w288 all cases passed");
  }
}
'''
def _run() -> str:
    rts_cls = cached_javac([RTS_SRC / "StmTxn.java", RTS_SRC / "TVar.java"], classpath=[RTS, COMPILER])
    cmp_cls = cached_javac([CMP_SRC / "StmFamily.java"], classpath=[rts_cls, RTS, COMPILER])
    src = ROOT / ".build" / "test-javac-cache" / "w288e03-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W288Probe.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[rts_cls, cmp_cls, RTS, COMPILER])
    cp = [classes, rts_cls, cmp_cls, RTS, COMPILER]
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(q) for q in cp),
                        "ghcjvm.rts.W288Probe"], capture_output=True, text=True, timeout=300, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class StmContendedFastTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_regression_fast_paths(self) -> None:
        t = (RTS_SRC / "StmTxn.java").read_text()
        for tok in ("Note [W288 Single-TVar Contended Acquisition]", "boolean acquireSingle(",
                    "validateInline1", "validateInline2", "recordReadFast"):
            self.assertIn(tok, t, tok)
        v = (RTS_SRC / "TVar.java").read_text()
        self.assertIn("appendSnapshotIntoIfRoom", v)
        self.assertIn("Note [W288 Contended Snapshot Fast Logging]", v)
    def test_positive(self) -> None:
        for leg in ("p-single-contend", "p-bank-ring", "p-nested-merge", "p-validate", "p-overflow9"):
            self.assertIn("ok w288: " + leg, self.out, leg)
    def test_negative_and_loc(self) -> None:
        for leg in ("n-refusals", "n-stale-single", "n-empty-retry"):
            self.assertIn("ok w288: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
