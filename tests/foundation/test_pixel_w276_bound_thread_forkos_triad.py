#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pixel w276-s3a Conc.Bound unblock triad: forkOS thread association.

Scope: BoundTask.java, BoundThread.java, ThreadOps.java, this module.
Finding: bound state was tracked without ownership -- no forkOS_createThread/
forkOS_entry association, no carrier-side enter/exit scope, no detach or
dead-carrier cleanup, DONE fibers attachable, and flag-only
isCurrentThreadBound# carrier-blind. Triad (INV-QUAL-007): regression =
prior runBound/task transfer behavior retained; positive (+) = create on a
dedicated platform carrier, composed primop answers 1 inside, exit cleans
osBound/task/scope; negative (-) = null/DONE/schedulerless creation,
wrong-carrier entry, foreign exit, double enter/exit, stranger/outstanding
detach, DONE attach, null predicates -- all fail closed without mutation.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = {n: ROOT / f"jvm/rts/src/ghcjvm/rts/{n}.java" for n in ("BoundTask", "BoundThread", "ThreadOps")}
DRIVER = r"""package ghcjvm.rts;
import java.util.ArrayList;
import java.util.concurrent.atomic.*;
public final class W276Driver {
  private W276Driver() {}
  static int n;
  static void ck(String s, boolean b, String d) { System.out.println((b ? "ok " : "FAIL ") + s + (b ? "" : ": " + d)); if (!b) throw new AssertionError(s + ": " + d); n++; }
  interface Run { void run() throws Exception; }
  static boolean npe(Run r) { try { r.run(); return false; } catch (NullPointerException e) { return true; } catch (Exception e) { return false; } }
  static boolean ise(Run r) { try { r.run(); return false; } catch (IllegalStateException e) { return true; } catch (Exception e) { return false; } }
  static Fiber fib(boolean bound) { Fiber f = new Fiber(1000L, 64, false); f.osBound = bound; return f; }
  static void createEntryExit() throws Exception {
    Scheduler s = new Scheduler(1); Fiber parent = fib(false); parent.scheduler = s; parent.capId = 0;
    AtomicReference<ThreadOps.ForkOsThread> ref = new AtomicReference<>();
    AtomicBoolean inPrimop = new AtomicBoolean(), inScope = new AtomicBoolean(), foreignExit = new AtomicBoolean();
    ThreadOps.ForkOsThread a = ThreadOps.forkOS_createThread(parent, new Object(), () -> {
      ThreadOps.ForkOsThread self = ref.get();
      inPrimop.set(ThreadOps.isCurrentThreadBound(self.fiber(), self.task(), self.bound()) == 1L);
      inScope.set(self.bound().isCurrentThreadBound() && self.task().isCurrentThreadBound(self.fiber(), Thread.currentThread()));
      Thread q = new Thread(() -> foreignExit.set(ise(() -> ThreadOps.forkOS_exit(self)))); q.start();
      try { q.join(5000); } catch (InterruptedException e) { throw new AssertionError(e); }
    });
    ref.set(a);
    ck("create-osbound", a.fiber().osBound, "child not bound");
    ck("create-attached", a.task().boundFiber() == a.fiber() && a.task().boundCarrier() == a.carrier(), "task not attached");
    ck("create-carrier", a.carrier().getState() == Thread.State.NEW && !a.carrier().isVirtual() && a.carrier().getName().startsWith("ghcjvm-forkOS"), a.carrier().getName());
    ck("create-primop-zero", ThreadOps.isCurrentThreadBound(a.fiber(), a.task(), a.bound()) == 0L, "bound before entry");
    ck("neg-entry-wrong-thread", ise(() -> ThreadOps.forkOS_entry(a)) && a.bound().boundFiber() == null && !a.bound().wasEntered(), "foreign entry mutated");
    a.carrier().start(); a.carrier().join(10000);
    ck("entry-carrier-died", !a.carrier().isAlive(), "carrier hung");
    ck("entry-primop-one", inPrimop.get(), "primop 0 on carrier");
    ck("entry-scope-inside", inScope.get(), "scope mismatch inside");
    ck("entry-foreign-exit-refused", foreignExit.get(), "foreign exit admitted");
    ck("exit-cleans", !a.fiber().osBound && a.task().boundFiber() == null && a.bound().boundFiber() == null, "association leaked");
    ck("exit-scope-closed", !a.bound().isBoundCarrier(a.carrier()) && a.bound().wasEntered(), "scope not closed");
    ck("exit-primop-zero", ThreadOps.isCurrentThreadBound(a.fiber(), a.task(), a.bound()) == 0L, "bound after exit");
  }
  static void manualScope() throws Exception {
    BoundThread bt = new BoundThread(new ArrayList<>()); Fiber f = fib(false); bt.enter(f);
    ck("scope-enter-binds", f.osBound && bt.isCurrentThreadBound() && bt.boundFiber() == f, "not bound");
    AtomicBoolean refused = new AtomicBoolean(); Thread q = new Thread(() -> refused.set(ise(bt::exit))); q.start(); q.join(5000);
    ck("neg-foreign-exit", refused.get() && bt.isCurrentThreadBound(), "foreign exit mutated");
    ck("neg-double-enter", ise(() -> bt.enter(fib(false))), "double enter admitted");
    bt.exit();
    ck("scope-exit-cleans", !f.osBound && bt.boundFiber() == null && !bt.isCurrentThreadBound(), "leaked");
    ck("neg-exit-twice", ise(bt::exit) && npe(() -> bt.enter(null)), "bad exit/entry admitted");
  }
  static void runBoundRegression() throws Exception {
    BoundThread bt = new BoundThread(new ArrayList<>()); AtomicBoolean inside = new AtomicBoolean(), guard = new AtomicBoolean();
    String out = bt.runBound(() -> { inside.set(bt.isCurrentThreadBound()); guard.set(ise(() -> bt.runBound(() -> "x"))); return "ok"; });
    ck("runbound-inside", "ok".equals(out) && inside.get(), "inside false");
    ck("runbound-active-guard", guard.get(), "nested runBound admitted");
    ck("runbound-outside", !bt.isCurrentThreadBound() && bt.wasEntered() && bt.carrierJvmThreadId() > 0, "stale scope");
  }
  static void taskCleanupAndPrimop() throws Exception {
    Fiber done = fib(true); done.state = FiberState.DONE;
    ck("neg-attach-done", ise(() -> new BoundTask().attach(done, new Thread("w276-d"))), "done attached");
    BoundTask t = new BoundTask(); Fiber f = fib(true); Thread carrier = new Thread("w276-c"); t.attach(f, carrier);
    ck("neg-detach-stranger", !t.detach(new Thread("w276-s")) && t.boundFiber() == f, "stranger detached");
    long g = t.offer();
    ck("neg-detach-offered", !t.detach(carrier) && t.isLive(g) && f.osBound, "offered detached");
    t.revokeOnNativeReturn();
    ck("detach-clean", t.detach(carrier) && t.boundFiber() == null && !f.osBound, "not detached");
    ck("neg-detach-again", !t.detach(carrier) && npe(() -> t.detach(null)), "bad detach admitted");
    BoundTask p = new BoundTask(); Fiber pf = fib(true); Thread pc = new Thread("w276-p"); p.attach(pf, pc);
    ck("task-predicate", p.isCurrentThreadBound(pf, pc) && !p.isCurrentThreadBound(pf, new Thread("w276-q")) && !p.isCurrentThreadBound(fib(true), pc), "predicate wrong");
    ck("neg-predicate-nulls", npe(() -> p.isCurrentThreadBound(null, pc)) && npe(() -> p.isCurrentThreadBound(pf, null)), "null admitted");
    Thread dead = new Thread("w276-dead"); dead.start(); dead.join(5000);
    BoundTask d = new BoundTask(); Fiber df = fib(true); d.attach(df, dead);
    ck("deadcarrier-cleanup", d.detachIfCarrierDead() && d.boundFiber() == null && !df.osBound, "dead carrier kept");
    ck("livecarrier-kept", !p.detachIfCarrierDead() && p.boundFiber() == pf, "live carrier detached");
    ck("neg-primop-null", npe(() -> ThreadOps.isCurrentThreadBound(null, null, null)), "admitted");
    ck("neg-primop-flag-only", ThreadOps.isCurrentThreadBound(fib(true), null, null) == 0L, "flag-only bound");
  }
  static void createRefusals() {
    Scheduler s = new Scheduler(1); Fiber parent = fib(false); parent.scheduler = s; parent.capId = 0;
    ck("neg-create-null", npe(() -> ThreadOps.forkOS_createThread(null, new Object())) && npe(() -> ThreadOps.forkOS_createThread(parent, null)), "admitted");
    Fiber done = fib(false); done.scheduler = s; done.capId = 0; done.state = FiberState.DONE;
    ck("neg-create-done", ise(() -> ThreadOps.forkOS_createThread(done, new Object())), "admitted");
    ck("neg-create-nosched", ise(() -> ThreadOps.forkOS_createThread(fib(false), new Object())), "admitted");
    ck("neg-entryexit-null", npe(() -> ThreadOps.forkOS_entry(null)) && npe(() -> ThreadOps.forkOS_exit(null)), "admitted");
  }
  public static void main(String[] args) throws Exception {
    createEntryExit(); manualScope(); runBoundRegression(); taskCleanupAndPrimop(); createRefusals();
    System.out.println("w276-driver-cases " + n);
  }
}
"""
class W276BoundThreadForkOsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not RTS.is_dir():
            raise unittest.SkipTest("missing RTS classes (run make rts-build-fast)")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w276-")); cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        src = cls.tmp / "W276Driver.java"; src.write_text(DRIVER, encoding="utf-8")
        cls.classes = cached_javac([src], classpath=[RTS]); cls._out = None
        cls.java = shutil.which("java") or str(Path(shutil.which("javac") or "/bin/false").parent / "java")

    def _run(self):
        if self._out is None:
            cp = os.pathsep.join([str(self.classes), str(RTS)])
            p = subprocess.run([self.java, "-Xmx1g", "-Xverify:all", "--enable-native-access=ALL-UNNAMED", "-cp", cp, "ghcjvm.rts.W276Driver"], capture_output=True, text=True, timeout=300, stdin=subprocess.DEVNULL)
            self._out = (p.returncode, p.stdout + p.stderr)
        return self._out

    def _legs(self, names):
        code, out = self._run(); self.assertEqual(code, 0, out)
        for leg in names: self.assertIn("ok " + leg, out)

    def test_regression_spans_and_prior_behavior(self):
        bt = SRC["BoundThread"].read_text(encoding="utf-8")
        self.assertIn("return entered && Thread.currentThread() == carrier.get();", bt); self.assertIn("carrier.set(null);", bt)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self._legs(["runbound-inside", "runbound-outside", "detach-clean"])
    def test_positive_forkos_lifecycle(self):
        self._legs(["create-osbound", "create-attached", "create-carrier", "create-primop-zero", "entry-primop-one", "entry-scope-inside", "entry-carrier-died", "exit-cleans", "exit-scope-closed", "exit-primop-zero", "scope-enter-binds", "scope-exit-cleans", "task-predicate", "deadcarrier-cleanup"])
    def test_negative_fail_closed(self):
        self._legs(["neg-create-null", "neg-create-done", "neg-create-nosched", "neg-entry-wrong-thread", "neg-entryexit-null", "neg-foreign-exit", "neg-double-enter", "neg-exit-twice", "neg-attach-done", "neg-detach-stranger", "neg-detach-offered", "neg-detach-again", "neg-predicate-nulls", "neg-primop-null", "neg-primop-flag-only", "livecarrier-kept", "runbound-active-guard"])

if __name__ == "__main__":
    unittest.main()
