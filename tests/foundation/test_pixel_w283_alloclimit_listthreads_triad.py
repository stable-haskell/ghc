#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w283-s1b): allocLimit1/listThreads1 rc=3 closure.

Regression: closures of ``enableAllocationLimit`` (foreign
``rts_enableThreadAllocationLimit``) and ``showThreadId`` (foreign
``rts_getThreadId`` via ``print`` of ``listThreads1``) died at link
(rc=3): Admission refused those foreign ops and Codegen had no pinned
dispatch, though the RTS legs (MallocOps intercepts, AllocationCounterOps,
ThreadObserveOps) already existed. Fix: Admission exact-shape rows +
Codegen pinned emitters. Positive: allocLimit1 sequence (arm via carrier,
counter crosses zero, poll raises AllocationLimitExceeded + 300KiB grace,
disarm), listThreads1 sequence (spawn-ordered frozen snapshot containing
self, fresh per call, stable under later spawns), ThreadId query legs.
Negative: garbage/null carriers refuse REFUSED, state untouched.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm" / "rts"
ADMISSION = REPO / "jvm/compiler/src/ghcjvm/compiler/Admission.java"
CODEGEN = REPO / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
PROBE = r"""
package ghcjvm.rts;
public final class W283Probe {
  private W283Probe() {}
  private static final class NeverCode extends Code {
    public int run(int l, Fiber f) { return f.fault("entered during w283 probe"); }
    public Info info(int l) { return null; }
  }
  private static final Info DUMMY = Info.blockWithFormal(new NeverCode(), 0, Abi.FUNCTION, "w283-dummy", 0, 0, 0, 0, 0);
  private static Fiber root(Scheduler s) { return s.newRoot(0, 1000, 64, false, DUMMY, false); }
  private static void ok(String n, boolean b) {
    if (!b) { throw new AssertionError(n); }
    System.out.println("ok " + n);
  }
  private static void refuses(String n, Runnable r) {
    try { r.run(); } catch (IllegalStateException e) {
      ok(n, e.getMessage() != null && e.getMessage().contains("REFUSED")); return;
    }
    throw new AssertionError(n);
  }
  public static void main(String[] x) {
    Scheduler s = new Scheduler(1);
    Fiber f = root(s); Fiber g = root(s);
    ThreadId tidF = ThreadId.forFiber(f); ThreadId tidG = ThreadId.forFiber(g);
    Object r1 = MallocOps.invokeForeign("rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {tidF});
    ok("regression-arm", r1 == null && f.allocLimitEnabled && !g.allocLimitEnabled);
    AllocationCounterOps.setCurrent(f, 10L * 1024L);
    for (int k = 0; k < 2000; k++) { AllocationCounterOps.chargeCurrent(f, 16L); }
    ok("regression-negative", AllocationCounterOps.readCurrent(f) < 0L);
    int rc = Dispatcher.pollAsync(f, "w283-alloclimit1");
    ok("regression-raise", rc == Abi.RAISE && f.deliveringAsync && f.raised != null
        && f.raised.payload() == RtsExceptions.allocationLimitExceeded());
    ok("regression-grace", f.allocCounter.get() == 300L * 1024L);
    ok("positive-disarm", MallocOps.invokeForeign("rts_disableThreadAllocationLimit", "unlifted->void", new Object[] {tidF}) == null && !f.allocLimitEnabled);
    HsArray snap1 = ThreadObserveOps.listThreads(f);
    ok("regression-self-listed", snap1.isFrozen() && snap1.length() == 2 && snap1.read(0) == tidF && snap1.read(1) == tidG);
    HsArray snap2 = ThreadObserveOps.listThreads(f);
    ok("positive-fresh-array", snap2 != snap1 && snap2.length() == 2 && snap2.read(0) == tidF);
    root(s);
    ok("positive-snapshot-stable", snap1.length() == 2);
    ok("positive-grown-census", ThreadObserveOps.listThreads(f).length() == 3);
    ok("positive-getid", ThreadObserveOps.rtsGetThreadId(tidF) == tidF.id && MallocOps.rtsGetThreadIdFast(tidG) == tidG.id);
    ok("positive-cmp-eq", ThreadObserveOps.cmpThread(tidF, tidF) == 0L && ThreadObserveOps.cmpThread(tidF, tidG) < 0L && MallocOps.eqThreadFast(tidF, tidF) == 1L);
    ok("positive-read-other", AllocationCounterOps.readOther(f, tidG) == AllocationCounterOps.readCurrent(g));
    refuses("negative-enable-garbage", () -> MallocOps.invokeForeign("rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {Long.valueOf(7L)}));
    refuses("negative-disable-null", () -> MallocOps.invokeForeign("rts_disableThreadAllocationLimit", "unlifted->void", new Object[] {null}));
    ok("negative-flag-untouched", !f.allocLimitEnabled && !g.allocLimitEnabled);
    long before = AllocationCounterOps.readCurrent(g);
    int st = AllocationCounterOps.setOther(f, 5L, "ThreadId 1");
    ok("negative-setother-refused", st == Abi.FAULT && AllocationCounterOps.readCurrent(g) == before);
    try { ThreadObserveOps.listThreads((Fiber) null); throw new AssertionError("negative-null-list"); }
    catch (NullPointerException e) { System.out.println("ok negative-null-list"); }
    System.out.println("ok W283Probe");
  }
}
"""

class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.javac = resolve_javac()
        cls.java = str(Path(cls.javac).parent / "java")
        if not (BUILD / "ghcjvm/rts/AllocationCounterOps.class").is_file():
            env = dict(os.environ); env["PATH"] = str(Path(cls.javac).parent) + os.pathsep + env.get("PATH", "")
            subprocess.run(["make", "rts-build-fast"], cwd=REPO, env=env, check=True, timeout=1200, capture_output=True, text=True)
        src = Path(tempfile.mkdtemp(prefix="w283probe-")) / "W283Probe.java"
        src.write_text(PROBE, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[BUILD], javac_bin=cls.javac, timeout_s=600)
    def run_probe(self):
        p = subprocess.run([self.java, "-cp", f"{self.cp}:{BUILD}", "ghcjvm.rts.W283Probe"], capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        return p.stdout
    def test_regression_wiring(self):
        adm = ADMISSION.read_text(encoding="utf-8"); cg = CODEGEN.read_text(encoding="utf-8")
        for needle in ("rts_getThreadId", "eq_thread", "cmp_thread", "rts_enableThreadAllocationLimit",
                       "rts_disableThreadAllocationLimit", "threadIdQueryForeign(op)", "allocLimitForeign(op)"):
            self.assertIn(needle, adm)
        for needle in ("emitThreadIdQueryForeign", "emitAllocLimitForeign"):
            self.assertIn(needle, cg)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_and_regression_runtime(self):
        out = self.run_probe()
        for needle in ("regression-arm", "regression-raise", "regression-grace", "regression-self-listed",
                       "positive-disarm", "positive-fresh-array", "positive-snapshot-stable",
                       "positive-grown-census", "positive-getid", "positive-cmp-eq", "positive-read-other"):
            self.assertIn("ok " + needle, out)
    def test_negative_refusals(self):
        out = self.run_probe()
        for needle in ("negative-enable-garbage", "negative-disable-null", "negative-flag-untouched",
                       "negative-setother-refused", "negative-null-list"):
            self.assertIn("ok " + needle, out)

if __name__ == "__main__":
    unittest.main()
