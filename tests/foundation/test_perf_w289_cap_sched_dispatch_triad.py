#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w289-e04: ring/enumerate latency fastpaths.

Regression: threadIdSnapshot built via nested censusEligibleSnapshot
(reentrant lock + throwaway ArrayList per epoch miss) under the global
lock, censusEligibleSnapshot returned a mutable shared ArrayList (one
mutation corrupts the cache), drainInbox locked once per message, and
every safe point re-walked scheduler->caps.get with a full queue poll.
Fix: volatile-epoch seqlock census hits + zero-copy FrozenFiberList +
single-lock tid build (Scheduler); reusable 64-slot FIFO poll batch +
quiet early-exit (Capability); cap-direct drainAtSafePoint(f, cap)
skipping the walk and quiet queue poll (Dispatcher).
(+): enumerate identity, ring step-to-DONE, 200-message batch drain,
quiet resync. (-): frozen mutation refused, removed fiber excluded,
standalone drains no-op."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
RTS_CP = ROOT / ".build/jvm/rts"
SRC = [RTS / n for n in ("Capability.java", "Scheduler.java", "Dispatcher.java")]
POS = ("pos-enumerate-identity", "pos-ring-step-done", "pos-drain-batch", "pos-quiet-resync")
NEG = ("neg-frozen-mutation", "neg-removed-excluded", "neg-standalone-drain")
REG = ("reg-frozen-mutation-refused", "reg-enumerate-fresh-epoch")
JAVA = r"""package ghcjvm.rts;
import java.util.List;
public final class W289E04Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  public static void main(String[] x) {
    leg("reg-frozen-mutation-refused", () -> { // pre-fix: shared mutable ArrayList accepted the add
      Scheduler s = new Scheduler(1);
      s.newFiber(0);
      List<Fiber> view = s.censusEligibleSnapshot();
      boolean addRefused = false, setRefused = false;
      try { view.add(view.get(0)); } catch (UnsupportedOperationException e) { addRefused = true; }
      try { view.set(0, view.get(0)); } catch (UnsupportedOperationException e) { setRefused = true; }
      yes(addRefused && setRefused, "mutable frozen census view");
      yes(s.censusEligibleSnapshot().size() == 1, "cache corrupted by refused mutation"); });
    leg("reg-enumerate-fresh-epoch", () -> { // spawn bumps epoch: stale array never returned
      Scheduler s = new Scheduler(1);
      Object[] before = s.threadIdSnapshot();
      s.newFiber(0);
      Object[] after = s.threadIdSnapshot();
      yes(before != after && after.length == before.length + 1, "stale tid array reused"); });
    leg("pos-enumerate-identity", () -> {
      Scheduler s = new Scheduler(1);
      s.newFiber(0); s.newFiber(0);
      yes(s.threadIdSnapshot() == s.threadIdSnapshot(), "tid cache not identity-stable");
      yes(s.censusEligibleSnapshot() == s.censusEligibleSnapshot(), "census view not identity-stable");
      yes(s.censusEligibleSnapshot().size() == 2 && s.threadIdSnapshot().length == 2, "sizes"); });
    leg("pos-ring-step-done", () -> { // thread-ring shape: enqueue/dequeue/dispatch hops to DONE
      Scheduler s = new Scheduler(1);
      Fiber[] fs = new Fiber[8];
      for (int i = 0; i < 8; i++) fs[i] = s.newFiber(0);
      Capability c = s.caps.get(0);
      for (int step = 0; step < 200 && c.runnable() > 0; step++) s.stepCapability(0);
      for (Fiber f : fs) yes(f.state == FiberState.DONE, "fiber not DONE: " + f.state);
      yes(c.runnable() == 0 && c.runq.isEmpty(), "runq not empty"); });
    leg("pos-drain-batch", () -> { // 200 posts drain fully; batch scratch retains nothing
      Scheduler s = new Scheduler(1);
      Fiber done = s.newFiber(0);
      for (int i = 0; i < 200 && done.state != FiberState.DONE; i++) s.stepCapability(0);
      Capability c = s.caps.get(0);
      Object tok = new Object();
      for (int i = 0; i < 200; i++) c.inbox.addLast(new MessageWakeup(done, tok));
      yes(c.inbox.size() == 200 && c.inboxPending, "posts not queued");
      c.drainInbox();
      yes(c.inbox.isEmpty() && !c.inboxPending, "inbox not drained");
      for (Message m : c.drainBatch) yes(m == null, "batch slot retains a message");
      yes(!c.drainActive, "drain guard stuck"); });
    leg("pos-quiet-resync", () -> { // quiet cap-direct drain resyncs a stale poll word, no queue poll
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      Capability c = s.caps.get(0);
      f.mountedCap = c; c.inboxPending = false;
      f.skipAsyncPoll = false; f.pollFlags = Fiber.POLL_INBOX_BIT;
      Dispatcher.drainAtSafePoint(f, c);
      yes((f.pollFlags & Fiber.POLL_INBOX_BIT) == 0, "stale inbox bit survived quiet drain"); });
    leg("neg-standalone-drain", () -> {
      Capability lone = new Capability(9);
      lone.drainInbox();
      Fiber bare = new Fiber(1000L, 10000, false);
      yes(!Dispatcher.inboxPending(bare, null), "standalone inboxPending true");
      Dispatcher.drainAtSafePoint(bare, null); });
    leg("neg-removed-excluded", () -> { // termination bump: removed fiber leaves the next snapshot
      Scheduler s = new Scheduler(1);
      Fiber up = s.newUpcallFiber();
      yes(s.censusEligibleSnapshot().size() == 1, "upcall fiber not enumerated");
      s.finishUpcallFiber(up);
      yes(s.censusEligibleSnapshot().size() == 0 && s.threadIdSnapshot().length == 0, "removed fiber retained"); });
    leg("neg-frozen-mutation", () -> {
      Scheduler s = new Scheduler(1);
      s.newFiber(0);
      List<Fiber> view = s.censusEligibleSnapshot();
      boolean refused = false;
      try { view.remove(0); } catch (UnsupportedOperationException e) { refused = true; }
      yes(refused && view.size() == 1, "remove accepted on frozen view"); });
    System.out.println(fails == 0 ? "W289E04 OK" : "W289E04 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        cap, sched, disp = (p.read_text() for p in SRC)
        self.assertIn("FrozenFiberList", sched); self.assertIn("censusArmOwedVolatile", sched)
        self.assertIn("volatile long threadCensusEpoch", sched)
        self.assertNotIn("cachedCensusSnapshot", sched)
        self.assertIn("drainBatch", cap); self.assertIn("DRAIN_BATCH", cap)
        self.assertIn("drainAtSafePoint(Fiber f, Capability cap)", disp)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS_CP / "ghcjvm/rts/Scheduler.class"
        stale = not cls_file.is_file() or any(src.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for src in SRC)
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289e04-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W289E04Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-Dghcjvm.fastRuntime=true",
                            "--enable-native-access=ALL-UNNAMED", "-cp", f"{self.cp}:{RTS_CP}",
                            "ghcjvm.rts.W289E04Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
