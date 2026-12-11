#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w291-e06): stm-contended Graal regression cut.
Regression: contended 1-TVar TX paid read/writeSmall2 call layer, SEQ quadruple
VarHandle acquires, publishWriteFused+publishReleases chain, per-watch reentrant
cancelWatch in retry cleanup (12.7x -> 15.8x). Fix: inline slot-0 hit in read/write,
plain pair inside SEQ bracket, TVar.publishWriteFusedSingle, single-pass
cancelWatchLocked cleanup (W291 Notes; StmFamily emission unchanged).
Positive: single increments, bank ring, read-your-writes, retry park/cleanup, overflow9.
Negative: refusals, stale abort, empty retry."""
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
public final class W291Probe {
  static void ok(List<String> bad, String n, boolean b) {
    System.out.println((b ? "ok w291: " : "FAIL ") + n); if (!b) bad.add(n); }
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
    for (String m : new String[] {"read", "write", "finishInline1", "finishInline1Locked",
        "clearWatchesOnWake", "acquireSingle"}) {
      int v = len(StmTxn.class, m); ok(bad, "budget-" + m, v < 0 || v <= 325); }
    for (String m : new String[] {"publishWriteFusedSingle", "cancelWatchLocked",
        "appendSnapshotIntoSmall"}) {
      int v = len(TVar.class, m); ok(bad, "budget-" + m, v >= 0 && v <= 325); } }
  public static void main(String[] a) throws Exception {
    List<String> bad = new ArrayList<>(); List<String> trace = StmTxn.NO_TRACE;
    budget(bad);
    TVar c = new TVar(0L, trace); AtomicLong done = new AtomicLong();
    AtomicBoolean fail = new AtomicBoolean(); CountDownLatch go = new CountDownLatch(1);
    Thread[] ts = new Thread[4];
    for (int w = 0; w < 4; w++) { ts[w] = Thread.ofPlatform().start(() -> {
      Fiber f = fiber(); try { go.await(); } catch (InterruptedException e) { return; }
      for (int k = 0; k < 200 && !fail.get(); k++) { while (true) {
        StmTxn t = StmTxn.acquire(f, trace); long v = (Long) t.read(c); t.write(c, v + 1);
        if ((Long) t.read(c) != v + 1) { fail.set(true); }
        var o = t.finish(f, false);
        if (o == StmTxn.Outcome.COMMITTED) { done.incrementAndGet(); break; }
        if (o != StmTxn.Outcome.ABORTED) { fail.set(true); break; } } } }); }
    go.countDown(); for (Thread t : ts) { t.join(120000); }
    ok(bad, "r-single-contend", !fail.get() && done.get() == 800 && (Long) c.readRaw() == 800L);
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
    TVar ryw = new TVar(7, trace); StmTxn rt = new StmTxn(trace);
    rt.write(ryw, 8); boolean rywOk = (Integer) rt.read(ryw) == 8;
    rywOk &= rt.finish(fiber(), false) == StmTxn.Outcome.COMMITTED && (Integer) ryw.readRaw() == 8;
    ok(bad, "p-read-your-writes", rywOk);
    TVar pk = new TVar(1, trace); Fiber pf = fiber(); StmTxn pt = new StmTxn(trace);
    pt.read(pk); pt.requestRetry();
    boolean parked = pt.finish(pf, true) == StmTxn.Outcome.RETRY
        && pf.stmWatchTokens != null && pf.stmWatchTokens.size() == 1;
    StmTxn bump = new StmTxn(trace); bump.read(pk); bump.write(pk, 2); bump.finish(fiber(), false);
    boolean cleaned = pf.stmWatchTokens.isEmpty();
    StmTxn.clearWatchesOnWake(pf); StmTxn.cancelWatches(pf);
    ok(bad, "p-retry-park-cleanup", parked && cleaned && pf.stmWatchTokens.isEmpty());
    TVar[] nine = new TVar[9]; StmTxn big = new StmTxn(trace);
    for (int i = 0; i < 9; i++) { nine[i] = new TVar(i, trace); big.read(nine[i]); big.write(nine[i], i + 100); }
    boolean bigOk = big.finish(fiber(), false) == StmTxn.Outcome.COMMITTED;
    for (int i = 0; i < 9 && bigOk; i++) { bigOk = (Integer) nine[i].readRaw() == i + 100; }
    ok(bad, "p-overflow9", bigOk);
    boolean outside = false, outsideW = false, nullR = false, nullW = false;
    TVar tv = new TVar(1, trace);
    try { Stm.readTVar(fiber(), tv); } catch (IllegalStateException e) { outside = true; }
    try { Stm.writeTVar(fiber(), tv, 2); } catch (IllegalStateException e) { outsideW = true; }
    try { new StmTxn(trace).read(null); } catch (NullPointerException e) { nullR = true; }
    try { new StmTxn(trace).write(null, 1); } catch (NullPointerException e) { nullW = true; }
    ok(bad, "n-refusals", outside && outsideW && nullR && nullW && (Integer) tv.readRaw() == 1);
    TVar sv = new TVar(10, trace); StmTxn stale = new StmTxn(trace); stale.read(sv); stale.write(sv, 11);
    StmTxn ext = new StmTxn(trace); ext.read(sv); ext.write(sv, 99); ext.finish(fiber(), false);
    ok(bad, "n-stale-single", stale.finish(fiber(), false) == StmTxn.Outcome.ABORTED && (Integer) sv.readRaw() == 99);
    ok(bad, "n-empty-retry", new StmTxn(trace).finish(fiber(), true) == StmTxn.Outcome.ABORTED);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
    System.out.println("w291 all cases passed");
  }
}
'''
def _run() -> str:  # compile RTS+compiler lanes, then the probe
    rts_cls = cached_javac([RTS_SRC / "StmTxn.java", RTS_SRC / "TVar.java"], classpath=[RTS, COMPILER])
    cmp_cls = cached_javac([CMP_SRC / "StmFamily.java"], classpath=[rts_cls, RTS, COMPILER])
    src = ROOT / ".build" / "test-javac-cache" / "w291e06-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W291Probe.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[rts_cls, cmp_cls, RTS, COMPILER])
    cp = [classes, rts_cls, cmp_cls, RTS, COMPILER]
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(q) for q in cp),
                        "ghcjvm.rts.W291Probe"], capture_output=True, text=True, timeout=300, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class StmContendedW291Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None: cls.out = _run()
    def test_regression_fast_lanes(self) -> None:
        t = (RTS_SRC / "StmTxn.java").read_text()
        for tok in ("Note [W291 Single-TVar Fused Commit]", "publishWriteFusedSingle",
                    "cancelWatchLocked", "clearWatchesSingle"):
            self.assertIn(tok, t, tok)
        v = (RTS_SRC / "TVar.java").read_text()
        for tok in ("publishWriteFusedSingle", "cancelWatchLocked",
                    "Note [W291 Contended Snapshot Plain Pair]"):
            self.assertIn(tok, v, tok)
    def test_positive(self) -> None:
        for leg in ("p-bank-ring", "p-read-your-writes", "p-retry-park-cleanup", "p-overflow9"): self.assertIn("ok w291: " + leg, self.out, leg)
    def test_regression_and_negative(self) -> None:
        self.assertIn("ok w291: r-single-contend", self.out)
        for leg in ("n-refusals", "n-stale-single", "n-empty-retry"):
            self.assertIn("ok w291: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
