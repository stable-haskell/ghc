#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w290-e04: thread-ring park/unpark contention cuts.
Regression: every multi-cap step paid a failing carrier CAS per foreign cap
(unbindOtherCaps sweep + casUnbind), every burst inbox post re-read
mountedFiber/markInboxPending, drainInbox re-stored an already-raised
inboxPending tail flag, tryBeginFastDispatch opened/closed an owner activity
(and dequeue/restored) before its decline checks, and tryChainNextLocked paid
timer/timeout/weak due probes before the empty-queue leg. Fix
(verdict-identical, INV-RTS-001/002 safepoints kept):
opaque-guarded unbind CAS (Capability+Scheduler); mounted leg only on the
inboxPending false->true transition, guarded drain tail store (Capability);
decline pre-checks before OwnerActivity.begin/dequeue, empty-queue leg
before due probes (Scheduler); fused runChained lookup + guarded
tailBudget re-arm (Dispatcher). (+): ring step-to-DONE (1+2 caps), 200-post burst drain, mounted mark,
owner unbind clears. (-): foreign unbind/bind refused (O2T-D1 intact),
stale wake on DONE is a no-op, bad capId refused."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
RTS_CP = ROOT / ".build/jvm/rts"
SRC = [RTS / n for n in ("Capability.java", "Scheduler.java", "Dispatcher.java")]
POS = ("pos-ring-step-done", "pos-multicap-ring", "pos-burst-drain", "pos-mounted-mark", "pos-unbind-owner")
NEG = ("neg-unbind-foreign", "neg-stale-wake-done", "neg-bad-cap")
REG = ("reg-unbind-guard-shape", "reg-precheck-order")
JAVA = r"""package ghcjvm.rts;
public final class W290E04Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  public static void main(String[] x) {
    leg("reg-unbind-guard-shape", () -> { // pre-fix: casUnbind CASed unconditionally (exclusive line per foreign cap)
      Scheduler s = new Scheduler(1); s.bindCarrier(0);
      Capability c = s.caps.get(0); c.casUnbind(Thread.currentThread());
      yes(c.carrier == null, "owner unbind did not clear");
      c.casUnbind(Thread.currentThread());
      yes(c.carrier == null, "repeat unbind faulted"); });
    leg("reg-precheck-order", () -> { // pre-fix: activity begin/dequeue preceded decline checks; behavior must be identical
      Scheduler s = new Scheduler(1); Fiber f = s.newFiber(0);
      for (int i = 0; i < 50 && f.state != FiberState.DONE; i++) s.stepCapability(0);
      yes(f.state == FiberState.DONE, "fiber not DONE after declined fast turns: " + f.state); });
    leg("pos-ring-step-done", () -> { // thread-ring shape: enqueue/dequeue/dispatch hops to DONE
      Scheduler s = new Scheduler(1); Fiber[] fs = new Fiber[8];
      for (int i = 0; i < 8; i++) fs[i] = s.newFiber(0);
      Capability c = s.caps.get(0);
      for (int step = 0; step < 200 && c.runnable() > 0; step++) s.stepCapability(0);
      for (Fiber f : fs) yes(f.state == FiberState.DONE, "fiber not DONE: " + f.state);
      yes(c.runnable() == 0 && c.runq.isEmpty() && !s.stepCapability(0), "ring not quiescent"); });
    leg("pos-multicap-ring", () -> {
      Scheduler s = new Scheduler(2); Fiber a = s.newFiber(0), b = s.newFiber(1);
      for (int i = 0; i < 200 && (a.state != FiberState.DONE || b.state != FiberState.DONE); i++) { s.stepCapability(0); s.stepCapability(1); }
      yes(a.state == FiberState.DONE && b.state == FiberState.DONE, "multicap ring states " + a.state + "/" + b.state); });
    leg("pos-burst-drain", () -> { // 200 posts drain fully; batch scratch retains nothing
      Scheduler s = new Scheduler(1); Fiber done = s.newFiber(0);
      for (int i = 0; i < 200 && done.state != FiberState.DONE; i++) s.stepCapability(0);
      Capability c = s.caps.get(0); Object tok = new Object();
      for (int i = 0; i < 200; i++) c.inbox.addLast(new MessageWakeup(done, tok));
      yes(c.inbox.size() == 200 && c.inboxPending, "posts not queued");
      c.drainInbox();
      yes(c.inbox.isEmpty() && !c.inboxPending, "inbox not drained");
      for (Message m : c.drainBatch) yes(m == null, "batch slot retains a message");
      yes(!c.drainActive, "drain guard stuck"); });
    leg("pos-mounted-mark", () -> { // transition post marks the mounted fiber; burst posts keep the bit
      Scheduler s = new Scheduler(1); Fiber f = s.newFiber(0);
      Capability c = s.caps.get(0); c.mountedFiber = f; f.pollFlags = 0;
      Object tok = new Object();
      c.inbox.addLast(new MessageWakeup(f, tok));
      yes((f.pollFlags & Fiber.POLL_INBOX_BIT) != 0, "transition post did not mark mounted fiber");
      c.inbox.addLast(new MessageWakeup(f, tok));
      yes((f.pollFlags & Fiber.POLL_INBOX_BIT) != 0 && c.inboxPending, "burst post lost the mark"); });
    leg("pos-unbind-owner", () -> {
      Scheduler s = new Scheduler(1); s.bindCarrier(0);
      Capability c = s.caps.get(0); yes(c.carrier == Thread.currentThread(), "not bound");
      s.unbindCarrier(0); yes(c.carrier == null, "owner unbind did not clear"); });
    leg("neg-unbind-foreign", () -> { // foreign unbind is a no-op; foreign second bind still faults (O2T-D1)
      Scheduler s = new Scheduler(1); s.bindCarrier(0);
      Capability c = s.caps.get(0); boolean[] refused = {false};
      Thread t = new Thread(() -> { c.casUnbind(Thread.currentThread());
        try { s.bindCarrier(0); } catch (IllegalStateException e) { refused[0] = true; } });
      t.start(); try { t.join(); } catch (InterruptedException e) { throw new AssertionError(e); }
      yes(c.carrier == Thread.currentThread(), "foreign unbind cleared the carrier");
      yes(refused[0], "foreign second bind accepted");
      s.unbindCarrier(0); });
    leg("neg-stale-wake-done", () -> { // wrong-token wake on a DONE fiber drains as a pure no-op
      Scheduler s = new Scheduler(1); Fiber done = s.newFiber(0);
      for (int i = 0; i < 200 && done.state != FiberState.DONE; i++) s.stepCapability(0);
      Capability c = s.caps.get(0);
      c.inbox.addLast(new MessageWakeup(done, new Object())); c.drainInbox();
      yes(done.state == FiberState.DONE && c.runnable() == 0 && c.inbox.isEmpty(), "stale wake resurrected DONE fiber"); });
    leg("neg-bad-cap", () -> {
      Scheduler s = new Scheduler(1); boolean refused = false;
      try { s.stepCapability(7); } catch (IllegalArgumentException e) { refused = true; }
      yes(refused, "bad capId accepted"); });
    System.out.println(fails == 0 ? "W290E04 OK" : "W290E04 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        cap, sched, disp = (p.read_text() for p in SRC)
        raised = cap[cap.index("private void raised()"):cap.index("public void addFirst")]
        self.assertLess(raised.index("if (!inboxPending)"), raised.index("Fiber mounted = mountedFiber;"))
        self.assertIn("carrierOpaque() != self", cap[cap.index("void casUnbind"):cap.index("carrierOpaque() {")])
        self.assertIn("!inboxPending && !inbox.isEmpty()", cap)
        sweep = sched[sched.index("private void unbindOtherCaps"):sched.index("void runCapabilityLoop")]
        self.assertIn("carrierOpaque() == self", sweep)
        tb = sched[sched.index("private Fiber tryBeginFastDispatch"):]
        self.assertLess(tb.index("pendingMigrationCount != 0 || c.dispatchingFiber != null"), tb.index("OwnerActivity.begin(this, c)"))
        chain = sched[sched.index("private Fiber tryChainNextLocked"):]
        self.assertLess(chain.index("c.runq.isEmpty()"), chain.index("timers.hasDueFast()"))
        self.assertGreaterEqual(disp.count("cap.tailBudget != Capability.TAIL_BUDGET"), 3)
        self.assertIn("caps.get(id) == cap", disp)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS_CP / "ghcjvm/rts/Scheduler.class"
        stale = not cls_file.is_file() or any(src.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for src in SRC)
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290e04-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W290E04Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-Dghcjvm.fastRuntime=true",
                            "--enable-native-access=ALL-UNNAMED", "-cp", f"{self.cp}:{RTS_CP}",
                            "ghcjvm.rts.W290E04Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
