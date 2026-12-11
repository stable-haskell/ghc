#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w294-e03: Capability/Scheduler/Dispatcher/Fiber wakeup cuts.
Pre-fix: drainInbox read inboxPending twice; handoff/direct-wake gates paid
the isSingleCapability probe before the cheap fiber legs; fast dispatch
re-read dispatchingFiber post-dequeue and used volatile carrier reads in
lock-held/lock-free prologues; Dispatcher outer+fallback entries called
enterNurseryBuffering unguarded; Fiber.mount re-stored volatile links and
re-read mountedCap via refreshPollFlags; markInboxPending read pollFlags
twice. Fix verdict-identical (INV-RTS-001/002/004): fused reads, pure-read
gate reorder under RtsLock.LOCK, opaque carrier legs, guarded re-arms.
(+): ring DONE (1+2 caps), handoff bypass, burst drain, mount pollword both
arms, mounted mark. (-): wrong-token fallback, foreign unbind/bind refused, stale DONE wake no-op, bad capId refused."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
RTS_CP = ROOT / ".build/jvm/rts"
SRC = [RTS / n for n in ("Capability.java", "Scheduler.java", "Dispatcher.java", "Fiber.java")]
POS = ("pos-ring-step-done", "pos-multicap-ring", "pos-burst-drain", "pos-handoff-bypass", "pos-mount-pollword", "pos-mounted-mark")
NEG = ("neg-wrong-token-wake", "neg-unbind-foreign", "neg-stale-wake-done", "neg-bad-cap")
REG = ("reg-mount-pollword", "reg-fastdispatch-decline")
JAVA = r"""package ghcjvm.rts;
public final class W294E03Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static void toDone(Scheduler s, Fiber f) { for (int i = 0; i < 200 && f.state != FiberState.DONE; i++) s.stepCapability(f.capId); }
  static Fiber blockedMvar(Scheduler s, Object tok) { Fiber f = s.newFiber(0); s.block(f); f.state = FiberState.BLOCKED; f.waitToken = tok; f.blockedOn = new MVar(); return f; }
  public static void main(String[] x) {
    leg("reg-mount-pollword", () -> { // fused mount refresh: both arms publish the live inbox bit
      Scheduler s = new Scheduler(1); Fiber f = Fiber.newScheduledFiber(1000L, 64, false); f.scheduler = s; f.capId = 0; Capability c = s.caps.get(0);
      c.inbox.addLast(new MessageWakeup(f, new Object())); f.mount(c);
      yes((f.pollFlags & Fiber.POLL_INBOX_BIT) != 0, "normal-arm mount missed raised inbox");
      yes(c.mountedFiber == f && f.mountedCap == c, "mount links not set");
      c.drainInbox(); f.mount(c);
      yes((f.pollFlags & Fiber.POLL_INBOX_BIT) == 0, "already-mounted arm kept stale bit"); });
    leg("reg-fastdispatch-decline", () -> { Scheduler s = new Scheduler(1); Fiber f = s.newFiber(0); toDone(s, f);
      yes(f.state == FiberState.DONE, "fiber not DONE: " + f.state); });
    leg("pos-ring-step-done", () -> { Scheduler s = new Scheduler(1); Fiber[] fs = new Fiber[8];
      for (int i = 0; i < 8; i++) fs[i] = s.newFiber(0); Capability c = s.caps.get(0);
      for (int step = 0; step < 200 && c.runnable() > 0; step++) s.stepCapability(0);
      for (Fiber f : fs) yes(f.state == FiberState.DONE, "fiber not DONE: " + f.state);
      yes(c.runnable() == 0 && c.runq.isEmpty() && !s.stepCapability(0), "ring not quiescent"); });
    leg("pos-multicap-ring", () -> { Scheduler s = new Scheduler(2); Fiber a = s.newFiber(0), b = s.newFiber(1);
      for (int i = 0; i < 200 && (a.state != FiberState.DONE || b.state != FiberState.DONE); i++) { s.stepCapability(0); s.stepCapability(1); }
      yes(a.state == FiberState.DONE && b.state == FiberState.DONE, "multicap states " + a.state + "/" + b.state); });
    leg("pos-handoff-bypass", () -> { RtsSwitchPoints.resetForTests(); // matching-token MVar wake: direct READY + stash, then DONE
      Scheduler s = new Scheduler(1); s.bindCarrier(0); Capability c = s.caps.get(0);
      Fiber g = s.newFiber(0); s.block(g); c.dispatchingFiber = g;
      Object tok = new Object(); Fiber f = blockedMvar(s, tok); s.postHandoffWakeLocked(f, tok);
      yes(f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null, "bypass did not detach: " + f.state);
      yes(c.inbox.isEmpty(), "bypass allocated an inbox message"); c.dispatchingFiber = null; toDone(s, f);
      yes(f.state == FiberState.DONE, "woken fiber not DONE: " + f.state); s.unbindCarrier(0); });
    leg("pos-burst-drain", () -> { Scheduler s = new Scheduler(1); Fiber done = s.newFiber(0); toDone(s, done);
      Capability c = s.caps.get(0); Object tok = new Object();
      for (int i = 0; i < 200; i++) c.inbox.addLast(new MessageWakeup(done, tok));
      yes(c.inbox.size() == 200 && c.inboxPending, "posts not queued"); c.drainInbox();
      yes(c.inbox.isEmpty() && !c.inboxPending, "inbox not drained");
      for (Message m : c.drainBatch) yes(m == null, "batch slot retains a message"); });
    leg("pos-mount-pollword", () -> { Scheduler s = new Scheduler(1); Fiber f = Fiber.newScheduledFiber(1000L, 64, false); f.scheduler = s; Capability c = s.caps.get(0);
      f.pollFlags = Fiber.POLL_INBOX_BIT; f.mount(c);
      yes(f.pollFlags == 0, "quiet mount kept stale bit: " + f.pollFlags); });
    leg("pos-mounted-mark", () -> { Scheduler s = new Scheduler(1); Fiber f = s.newFiber(0);
      Capability c = s.caps.get(0); c.mountedFiber = f; f.pollFlags = 0; Object tok = new Object();
      c.inbox.addLast(new MessageWakeup(f, tok)); yes((f.pollFlags & Fiber.POLL_INBOX_BIT) != 0, "transition post did not mark");
      c.inbox.addLast(new MessageWakeup(f, tok));
      yes((f.pollFlags & Fiber.POLL_INBOX_BIT) != 0 && c.inboxPending, "burst post lost mark"); });
    leg("neg-wrong-token-wake", () -> { // reordered gate declines: fallback message, stays BLOCKED
      Scheduler s = new Scheduler(1); s.bindCarrier(0); Capability c = s.caps.get(0);
      Fiber g = s.newFiber(0); s.block(g); c.dispatchingFiber = g;
      Fiber f = blockedMvar(s, new Object()); s.postHandoffWakeLocked(f, new Object());
      yes(f.state == FiberState.BLOCKED && f.blockedOn != null, "wrong-token wake detached fiber");
      yes(c.inbox.size() == 1, "fallback handoff missing: " + c.inbox.size());
      c.dispatchingFiber = null; s.unbindCarrier(0); });
    leg("neg-unbind-foreign", () -> {
      Scheduler s = new Scheduler(1); s.bindCarrier(0); Capability c = s.caps.get(0); boolean[] refused = {false};
      Thread t = new Thread(() -> { c.casUnbind(Thread.currentThread());
        try { s.bindCarrier(0); } catch (IllegalStateException e) { refused[0] = true; } });
      t.start(); try { t.join(); } catch (InterruptedException e) { throw new AssertionError(e); }
      yes(c.carrier == Thread.currentThread(), "foreign unbind cleared carrier");
      yes(refused[0], "foreign second bind accepted"); s.unbindCarrier(0); });
    leg("neg-stale-wake-done", () -> {
      Scheduler s = new Scheduler(1); Fiber done = s.newFiber(0); toDone(s, done); Capability c = s.caps.get(0);
      c.inbox.addLast(new MessageWakeup(done, new Object())); c.drainInbox();
      yes(done.state == FiberState.DONE && c.runnable() == 0 && c.inbox.isEmpty(), "stale wake resurrected DONE"); });
    leg("neg-bad-cap", () -> { Scheduler s = new Scheduler(1); boolean refused = false;
      try { s.stepCapability(7); } catch (IllegalArgumentException e) { refused = true; }
      yes(refused, "bad capId accepted"); });
    System.out.println(fails == 0 ? "W294E03 OK" : "W294E03 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
def _seg(text: str, lo: str, hi: str) -> str: return text.split(lo)[1].split(hi)[0]
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        cap, sched, disp, fib = (p.read_text() for p in SRC)
        self.assertIn("boolean pending = inboxPending", cap)
        drain = _seg(cap, "public void drainInbox()", "Scheduler s = scheduler;")
        self.assertLess(drain.index("boolean pending = inboxPending"), drain.index("if (pending)"))
        hand = _seg(sched, "void postHandoffWakeLocked(Fiber fiber, Object token)", "postHandoffWakeFallbackLocked(c, fiber, token);")
        self.assertLess(hand.index("fiber.state == FiberState.BLOCKED"), hand.index("RtsSwitchPoints.isSingleCapability()"))
        direct = _seg(sched, "boolean tryDirectWakeLocked(", "void applyInboxMessage(")
        self.assertLess(direct.index("fiber.state == FiberState.BLOCKED"), direct.index("RtsSwitchPoints.isSingleCapability()"))
        tb = _seg(sched, "private Fiber tryBeginFastDispatch", "private void restoreFastDispatchCold")
        self.assertIn("c.carrierOpaque() != Thread.currentThread()", tb)
        self.assertEqual(tb.count("c.dispatchingFiber != null"), 1)
        self.assertIn("c.carrierOpaque() == self", _seg(sched, "public boolean stepCapability(int capId)", "traceStepCapabilityRefuseSlow"))
        self.assertGreaterEqual(disp.count("if (!f.nurseryBufferingActive)"), 4)
        mount = _seg(fib, "void mount(Capability cap)", "private void saveUnmountOverflowBanks")
        self.assertEqual(mount.count("pollBits(cap.inboxPending)"), 2)
        self.assertIn("if (cap.mountedFiber != this)", mount)
        self.assertIn("int seen = pollFlags", fib)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS_CP / "ghcjvm/rts/Scheduler.class"
        stale = not cls_file.is_file() or any(src.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for src in SRC)
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w294e03-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W294E03Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-Dghcjvm.fastRuntime=true",
                            "--enable-native-access=ALL-UNNAMED", "-cp", f"{self.cp}:{RTS_CP}",
                            "ghcjvm.rts.W294E03Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
