#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w277-s3a, ThreadDelay001 bad exit 3 on darwin-4):
upstream ThreadDelay001 asserts ``threadDelay`` sleeps AT LEAST the asked
microseconds (0,100,500,...) measured on the wall clock. Regression: REAL
timers converted us->whole-ms and compared truncated ms clocks twice, so a
delay could fire up to 1ms EARLY (100us request waking in <100us when armed
just before a ms boundary). Positive: 0/negative us prompt, huge-us parks
saturated (never wraps/immediate) yet throwTo still cancels promptly.
Negative: null fiber NPE, timerless fiber FAULTs, VIRTUAL advance saturates
instead of wrapping negative. Fix: nanosecond deadlines in TimerService.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"; BUILD = ROOT / ".build/jvm/rts"
def _bin(n):
    h = os.environ.get("JAVA_HOME", ""); c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)
def _fresh():
    cls = BUILD / "ghcjvm/rts/Delay.class"
    return cls.is_file() and all(cls.stat().st_mtime >= (RTS / f).stat().st_mtime
                                  for f in ("Delay.java", "TimerService.java", "Scheduler.java"))
PROBE = r'''
package ghcjvm.rts;
import java.util.ArrayList;
import java.util.concurrent.locks.LockSupport;
public final class W277Probe {
  static void ok(String n, boolean c) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) System.exit(2); }
  static Fiber fresh(Scheduler s) { Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f; }
  static HsException ex(String p) { return new HsException(HsException.USER, p); }
  static boolean awaitReady(Scheduler s, Fiber f, long timeoutMs) {
    long end = System.nanoTime() + timeoutMs * 1_000_000L;
    while (System.nanoTime() < end) {
      s.pollIngress(); s.drainOwnerInbox(s.caps.get(0));
      if (f.state != FiberState.BLOCKED) return true;
      LockSupport.parkNanos(100_000L);
    }
    return f.state != FiberState.BLOCKED;
  }
  static long delayElapsedUs(Scheduler s, long us) throws Throwable {
    Fiber f = fresh(s); long t0 = System.nanoTime();
    if (Delay.delayUs(f, us) != Abi.BLOCK) return -1;
    if (!awaitReady(s, f, 5000)) return -2;
    return (System.nanoTime() - t0) / 1_000L;
  }
  public static void main(String[] a) throws Throwable {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.REAL, new ArrayList<>());
    s.attachTimers(ts); s.bindCarrier(0);
    boolean neverEarly2ms = true, neverEarly100us = true;
    for (int i = 0; i < 24; i++) {
      long e2 = delayElapsedUs(s, 2_000L); neverEarly2ms &= e2 >= 2_000L && e2 < 50_000L;
      long e100 = delayElapsedUs(s, 100L); neverEarly100us &= e100 >= 100L && e100 < 50_000L;
    }
    ok("reg.never-early-2ms", neverEarly2ms);
    ok("reg.never-early-100us", neverEarly100us);
    Fiber vz = fresh(s);
    ok("pos.zero-parks-then-wakes", Delay.delayUs(vz, 0L) == Abi.BLOCK && awaitReady(s, vz, 1000) && vz.blockedOn == null);
    Fiber vn = fresh(s);
    ok("pos.negative-prompt", Delay.delayUs(vn, -12345L) == Abi.BLOCK && awaitReady(s, vn, 1000));
    Fiber vmin = fresh(s);
    ok("pos.min-us-prompt", Delay.delayUs(vmin, Long.MIN_VALUE) == Abi.BLOCK && awaitReady(s, vmin, 1000));
    Fiber vh = fresh(s), sh = fresh(s);
    ok("pos.huge-us-parks-saturated", Delay.delayUs(vh, Long.MAX_VALUE) == Abi.BLOCK
        && vh.state == FiberState.BLOCKED && ts.peekNextDeadline() > 1_000_000_000_000L);
    HsException eh = ex("huge"); long t0 = System.nanoTime();
    String ack = s.throwTo(sh, vh, eh);
    long elMs = (System.nanoTime() - t0) / 1_000_000L;
    ok("pos.huge-throwto-prompt", "delivered".equals(ack) && vh.raised == eh && elMs < 2000);
    Fiber vd = fresh(s), sd = fresh(s);
    Delay.delayUs(vd, 60_000_000L); HsException ed = ex("d"); t0 = System.nanoTime();
    ack = s.throwTo(sd, vd, ed); elMs = (System.nanoTime() - t0) / 1_000_000L;
    ok("pos.throwto-while-delayed", "delivered".equals(ack) && vd.raised == ed && elMs < 2000 && ts.peekNextDeadline() == Long.MAX_VALUE);
    boolean npe = false; try { Delay.delayUs(null, 1L); } catch (NullPointerException n) { npe = true; }
    ok("neg.null-fiber", npe);
    Scheduler bare = new Scheduler(1); Fiber fb = fresh(bare);
    ok("neg.no-timers-faults", Delay.delayUs(fb, 1000L) == Abi.FAULT);
    TimerService tv = new TimerService(TimerService.Mode.VIRTUAL, new ArrayList<>());
    Fiber vv = fresh(s); tv.arm(vv, 5L);
    tv.advanceVirtual(Long.MAX_VALUE); tv.advanceVirtual(Long.MAX_VALUE);
    ok("neg.virtual-advance-saturates", tv.now() == Long.MAX_VALUE);
    s.unbindCarrier(0); s.shutdown(); System.out.println("ALL-OK");
  }
}
'''
class W277S3aTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _bin("java") or not _bin("javac"): raise unittest.SkipTest("no JDK here")
        if not _fresh():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            if p.returncode != 0 or not _fresh(): raise unittest.SkipTest("rts-build-fast unavailable")
        cls.td = tempfile.TemporaryDirectory(); src = Path(cls.td.name) / "ghcjvm/rts"; src.mkdir(parents=True)
        (src / "W277Probe.java").write_text(PROBE, encoding="utf-8")
        fresh = cached_javac([src / "W277Probe.java"], classpath=[BUILD], extra_flags=("-Xlint:all", "-Werror"), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in (fresh, BUILD))
        p = subprocess.run([_bin("java"), "-Xverify:all", "-cp", cls.cp, "ghcjvm.rts.W277Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        cls.out, cls.rc = p.stdout + p.stderr, p.returncode
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    def _legs(self, *legs):
        for leg in legs: self.assertIn("ok " + leg, self.out, leg + "\n" + self.out)
    def test_regression_never_early(self):
        self._legs("reg.never-early-2ms", "reg.never-early-100us")
    def test_positive_prompt_and_saturated(self):
        self._legs("pos.zero-parks-then-wakes", "pos.negative-prompt", "pos.min-us-prompt",
                   "pos.huge-us-parks-saturated", "pos.huge-throwto-prompt", "pos.throwto-while-delayed")
        self.assertEqual(self.rc, 0, self.out); self.assertIn("ALL-OK", self.out)
    def test_negative_fail_closed(self):
        self._legs("neg.null-fiber", "neg.no-timers-faults", "neg.virtual-advance-saturates")
    def test_source_pins_and_loc_budget(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertIn("deadlineNanos", (RTS / "TimerService.java").read_text())
        self.assertIn("armNanos", (RTS / "Delay.java").read_text())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
