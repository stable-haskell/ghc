#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w291-e03: thread-ring park/unpark contention cuts.
Regression: step() paid caps.size() + modulo divisions per capability probe
per empty ring step, unbindOtherCaps allocated an Iterator per call, bind/
unbind captured currentThread twice, CarrierPool.acquire bumped the shared
counter table inside its leaf monitor, and pollAsync took RtsLock.LOCK at
every BLOCK/CONTINUE safe point whose poll word held only the inbox hint
bit. Fix (verdict-identical, INV-RTS-001/002 safepoints kept): one size()
per step + conditional-subtract wrap + modulo-free rr advance, indexed
unbind sweep, single currentThread capture (Scheduler); attribution bump
after the pool monitor releases (Capability); inbox-only poll word declines
unlocked when no async bit/field leg is set (Dispatcher).
(+): 3-cap step() ring to DONE, inbox-only decline leaves word untouched,
pool hit/miss verdicts. (-): deliveringAsync still RAISEs through the
locked leg, skip one-shot still consumed, foreign unbind/bind refused,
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
POS = ("pos-ring-step-done", "pos-inbox-only-decline", "pos-pool-hit-miss")
NEG = ("neg-delivering-raises", "neg-skip-consumed", "neg-unbind-foreign", "neg-stale-wake-done", "neg-bad-cap")
REG = ("reg-ring-wrap", "reg-bind-capture")
JAVA = r"""package ghcjvm.rts;
public final class W291E03Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static void toDone(Scheduler s, Fiber f) { for (int i = 0; i < 200 && f.state != FiberState.DONE; i++) s.stepCapability(0); yes(f.state == FiberState.DONE, "not DONE: " + f.state); }
  public static void main(String[] x) {
    leg("reg-ring-wrap", () -> { // pre-fix: (rr+i)%size + (idx+1)%size divisions per probe; visit order must be identical
      Scheduler s = new Scheduler(3); Fiber[] fs = {s.newFiber(0), s.newFiber(1), s.newFiber(2)};
      for (int i = 0; i < 300 && !s.step(); i++) { }
      for (int i = 0; i < 600 && (fs[0].state != FiberState.DONE || fs[1].state != FiberState.DONE || fs[2].state != FiberState.DONE); i++) s.step();
      for (Fiber f : fs) yes(f.state == FiberState.DONE, "ring fiber not DONE: " + f.state);
      yes(!s.step(), "idle ring step() not false"); });
    leg("reg-bind-capture", () -> { // pre-fix: two currentThread captures per bind/unbind; verdicts unchanged
      Scheduler s = new Scheduler(1); s.bindCarrier(0);
      Capability c = s.caps.get(0); yes(c.carrier == Thread.currentThread(), "not bound");
      s.unbindCarrier(0); yes(c.carrier == null, "unbind did not clear"); });
    leg("pos-ring-step-done", () -> {
      Scheduler s = new Scheduler(2); Fiber[] fs = new Fiber[8];
      for (int i = 0; i < 8; i++) fs[i] = s.newFiber(i % 2);
      for (int i = 0; i < 800 && s.step(); i++) { }
      for (Fiber f : fs) yes(f.state == FiberState.DONE, "fiber not DONE: " + f.state); });
    leg("pos-inbox-only-decline", () -> { // inbox hint bit alone: unlocked -1, word untouched (no lock, no refresh)
      Scheduler s = new Scheduler(1); Fiber f = s.newFiber(0);
      f.pollFlags = Fiber.POLL_INBOX_BIT; f.deliveringAsync = false; f.skipAsyncPoll = false;
      int r = Dispatcher.pollAsync(f, "w291-test");
      yes(r == -1, "inbox-only poll did not decline -1: " + r);
      yes(f.pollFlags == Fiber.POLL_INBOX_BIT, "decline mutated the poll word: " + f.pollFlags); });
    leg("pos-pool-hit-miss", () -> { // bump moved outside the monitor; checkout verdicts unchanged
      Scheduler s = new Scheduler(1); Capability c = s.caps.get(0);
      yes(c.carrierPool.acquire(1 << 20) == null, "empty pool hit");
      Fiber done = s.newFiber(0); toDone(s, done);
      yes(c.carrierPool.release(done), "release declined");
      yes(c.carrierPool.acquire(done.stackLimit()) == done, "pool did not return the shell");
      yes(c.carrierPool.acquire(done.stackLimit()) == null, "drained pool hit"); });
    leg("neg-delivering-raises", () -> { // committed delivery must still RAISE via the locked leg, never the decline
      Scheduler s = new Scheduler(1); Fiber f = s.newFiber(0);
      f.pollFlags = Fiber.POLL_INBOX_BIT; f.deliveringAsync = true;
      try { yes(Dispatcher.pollAsync(f, "w291-neg") == Abi.RAISE, "delivering poll did not RAISE"); }
      finally { f.deliveringAsync = false; f.refreshPollFlags(); } });
    leg("neg-skip-consumed", () -> { // skip one-shot leg precedes the decline and clears itself exactly as before
      Scheduler s = new Scheduler(1); Fiber f = s.newFiber(0);
      f.pollFlags = Fiber.POLL_INBOX_BIT | Fiber.POLL_SKIP_BIT; f.skipAsyncPoll = true; f.deliveringAsync = false;
      yes(Dispatcher.pollAsync(f, "w291-neg") == -1, "skip poll not -1");
      yes(!f.skipAsyncPoll, "skip one-shot not consumed"); });
    leg("neg-unbind-foreign", () -> {
      Scheduler s = new Scheduler(1); s.bindCarrier(0);
      Capability c = s.caps.get(0); boolean[] refused = {false};
      Thread t = new Thread(() -> { c.casUnbind(Thread.currentThread());
        try { s.bindCarrier(0); } catch (IllegalStateException e) { refused[0] = true; } });
      t.start(); try { t.join(); } catch (InterruptedException e) { throw new AssertionError(e); }
      yes(c.carrier == Thread.currentThread(), "foreign unbind cleared the carrier");
      yes(refused[0], "foreign second bind accepted");
      s.unbindCarrier(0); });
    leg("neg-stale-wake-done", () -> {
      Scheduler s = new Scheduler(1); Fiber done = s.newFiber(0); toDone(s, done);
      Capability c = s.caps.get(0);
      c.inbox.addLast(new MessageWakeup(done, new Object())); c.drainInbox();
      yes(done.state == FiberState.DONE && c.runnable() == 0 && c.inbox.isEmpty(), "stale wake resurrected DONE fiber"); });
    leg("neg-bad-cap", () -> {
      Scheduler s = new Scheduler(1); boolean refused = false;
      try { s.stepCapability(7); } catch (IllegalArgumentException e) { refused = true; }
      yes(refused, "bad capId accepted"); });
    System.out.println(fails == 0 ? "W291E03 OK" : "W291E03 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        cap, sched, disp = (p.read_text() for p in SRC)
        step = sched[sched.index("public boolean step() {"):sched.index("public void runUntilIdle()")]
        self.assertIn("int nCaps = caps.size();", step)
        self.assertNotIn("int idx = (rr + i) %", step); self.assertNotIn("rr = (idx + 1) %", step)
        self.assertIn("idx -= nCaps;", step); self.assertIn("idx + 1 == nCaps ? 0 : idx + 1", step)
        sweep = sched[sched.index("private void unbindOtherCaps"):sched.index("void runCapabilityLoop")]
        self.assertIn("caps.get(i)", sweep); self.assertNotIn("for (Capability c : caps)", sweep)
        bind = sched[sched.index("void bindCarrier(int capId)"):sched.index("void runCapabilityLoop")]
        self.assertEqual(bind.count("Thread.currentThread()"), 2)  # one capture + javadoc refs only in unbindCarrier(int) region
        pool = cap[cap.index("Fiber acquire(int stackLimit) {"):cap.index("synchronized boolean release")]
        self.assertLess(pool.index("synchronized (this)"), pool.index("bumpCarrierPoolHit()"))
        poll = disp[disp.index("static int pollAsync(Fiber f, String site) {"):]
        self.assertLess(poll.index("(f.pollFlags & POLL_ASYNC_BITS) == 0"), poll.index("synchronized (RtsLock.LOCK)"))
        self.assertIn("Fiber.POLL_DELIVERING_BIT", disp)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS_CP / "ghcjvm/rts/Scheduler.class"
        stale = not cls_file.is_file() or any(src.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for src in SRC)
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w291e03-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W291E03Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-Dghcjvm.fastRuntime=true",
                            "--enable-native-access=ALL-UNNAMED", "-cp", f"{self.cp}:{RTS_CP}",
                            "ghcjvm.rts.W291E03Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
