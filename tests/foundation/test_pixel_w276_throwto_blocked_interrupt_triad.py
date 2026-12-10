#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w276-s3c, INV-RTS-002): throwTo vs blocked fibers.
Regression: a throwTo landing while RUNNING commits ``raised`` (or queues a
deliverable pending request) pre-park; ``Delay.delayUs``/``FdWaitOps.waitRead``
parked anyway (60s/unbounded). Both now deliver pre-park under the park lock.
Positive: prompt cancel of ``delay#``/``waitRead#`` parks, MI delivery, MU
deferral delivering once on unmask with sender released. Negative: null
delay fiber/target, bad fd raises without parking, null-scheduler blocker,
MU-pending still parks (no early delivery under MU).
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
                                  for f in ("Delay.java", "FdWaitOps.java"))
PROBE = r'''
package ghcjvm.rts;
import java.lang.foreign.*; import java.lang.invoke.MethodHandle; import java.util.ArrayList;
public final class W276Probe {
  static void ok(String n, boolean c) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) System.exit(2); }
  static Fiber fresh(Scheduler s) { Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f; }
  static HsException ex(String p) { return new HsException(HsException.USER, p); }
  @SuppressWarnings("restricted") public static void main(String[] a) throws Throwable {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.REAL, new ArrayList<>());
    s.attachTimers(ts); s.bindCarrier(0);
    Fiber v = fresh(s), sd = fresh(s); long t0 = System.nanoTime();
    ok("pos.delay-parked", Delay.delayUs(v, 60_000_000L) == Abi.BLOCK);
    HsException e1 = ex("d1"); String ack = s.throwTo(sd, v, e1);
    long el = (System.nanoTime() - t0) / 1_000_000L;
    ok("pos.delay-throwto-prompt", "delivered".equals(ack) && v.raised == e1 && el < 2000 && ts.peekNextDeadline() == Long.MAX_VALUE);
    Fiber vm = fresh(s), sm = fresh(s); vm.mask = Abi.MASKED_UNINTERRUPTIBLE;
    Delay.delayUs(vm, 60_000_000L); HsException e2 = ex("d2"); ack = s.throwTo(sm, vm, e2);
    ok("pos.mu-deferred", "blocked".equals(ack) && vm.raised == null && sm.blockedOn instanceof ThrowToBlocker);
    vm.mask = Abi.UNMASKED;
    ok("pos.mu-unmask-delivers", vm.asyncHarness.tryDeliver(vm, "u") == Abi.RAISE && vm.raised == e2 && sm.state != FiberState.BLOCKED);
    Fiber vi = fresh(s), si = fresh(s); vi.mask = Abi.MASKED_INTERRUPTIBLE;
    Delay.delayUs(vi, 60_000_000L); HsException e3 = ex("d3"); s.throwTo(si, vi, e3);
    ok("pos.mi-delay-delivers", vi.raised == e3);
    java.lang.foreign.Linker lk = java.lang.foreign.Linker.nativeLinker();
    MethodHandle pipe = null, close = null;
    for (String c : new String[] {"/usr/lib/libc.dylib", "libc.so.6"}) {
      try { SymbolLookup l = SymbolLookup.libraryLookup(c, Arena.global());
        pipe = lk.downcallHandle(l.findOrThrow("pipe"), FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
        close = lk.downcallHandle(l.findOrThrow("close"), FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT)); break;
      } catch (Throwable t) { pipe = null; }
    }
    ok("pos.pipe-bound", pipe != null); int rfd, wfd;
    try (Arena ar = Arena.ofConfined()) { MemorySegment seg = ar.allocate(8);
      ok("pos.pipe-rc", (int) pipe.invokeExact(seg) == 0);
      rfd = seg.get(ValueLayout.JAVA_INT, 0); wfd = seg.get(ValueLayout.JAVA_INT, 4); }
    Fiber vf = fresh(s), sf = fresh(s);
    ok("pos.fd-parked", FdWaitOps.waitRead(vf, rfd) == Abi.BLOCK);
    HsException e4 = ex("f4"); t0 = System.nanoTime(); ack = s.throwTo(sf, vf, e4);
    el = (System.nanoTime() - t0) / 1_000_000L;
    ok("pos.fd-throwto-prompt", "delivered".equals(ack) && vf.raised == e4 && el < 2000 && !FdWaitOps.hasPendingFor(s));
    Fiber vmu = fresh(s), smu = fresh(s); vmu.mask = Abi.MASKED_UNINTERRUPTIBLE;
    boolean parked = FdWaitOps.waitRead(vmu, rfd) == Abi.BLOCK;
    HsException e5 = ex("f5"); ack = s.throwTo(smu, vmu, e5);
    boolean deferred = parked && "blocked".equals(ack) && vmu.raised == null;
    vmu.mask = Abi.UNMASKED;
    ok("pos.mu-fd-unmask-delivers", deferred && vmu.asyncHarness.tryDeliver(vmu, "u") == Abi.RAISE && vmu.raised == e5);
    Fiber vr = fresh(s), sr = fresh(s); HsException e6 = ex("r6"); s.throwTo(sr, vr, e6);
    ok("reg.delay-no-park-when-raised", Delay.delayUs(vr, 60_000_000L) == Abi.RAISE && vr.state != FiberState.BLOCKED);
    Fiber vr2 = fresh(s), sr2 = fresh(s); HsException e7 = ex("r7"); s.throwTo(sr2, vr2, e7);
    ok("reg.fd-no-park-when-raised", FdWaitOps.waitRead(vr2, rfd) == Abi.RAISE && vr2.state != FiberState.BLOCKED);
    Fiber vp = fresh(s), sp = fresh(s); vp.mask = Abi.MASKED_UNINTERRUPTIBLE;
    HsException e8 = ex("r8"); s.throwTo(sp, vp, e8); vp.mask = Abi.UNMASKED;
    ok("reg.delay-pending-delivered-at-park", Delay.delayUs(vp, 60_000_000L) == Abi.RAISE && vp.raised == e8 && sp.state != FiberState.BLOCKED);
    Fiber vmi = fresh(s), smi = fresh(s); vmi.mask = Abi.MASKED_INTERRUPTIBLE;
    HsException e9 = ex("r9"); s.throwTo(smi, vmi, e9);
    ok("reg.mi-pending-delivered-at-park", Delay.delayUs(vmi, 60_000_000L) == Abi.RAISE && vmi.raised == e9);
    Fiber vmp = fresh(s), smp = fresh(s); vmp.mask = Abi.MASKED_UNINTERRUPTIBLE;
    HsException e10 = ex("r10"); s.throwTo(smp, vmp, e10);
    boolean muParked = Delay.delayUs(vmp, 60_000_000L) == Abi.BLOCK && vmp.raised == null;
    vmp.mask = Abi.UNMASKED;
    ok("neg.mu-prepark-still-parks", muParked && vmp.asyncHarness.tryDeliver(vmp, "u") == Abi.RAISE && vmp.raised == e10);
    boolean npe = false; try { Delay.delayUs(null, 1L); } catch (NullPointerException n) { npe = true; }
    ok("neg.delay-null-fiber", npe); npe = false;
    try { s.throwTo(sd, null, e1); } catch (NullPointerException n) { npe = true; }
    ok("neg.throwto-null-target", npe); Fiber vb = fresh(s);
    ok("neg.fd-badfd-not-park", FdWaitOps.waitRead(vb, -1L) == Abi.RAISE && vb.state != FiberState.BLOCKED);
    npe = false;
    try { new ThrowToBlocker(null, new MessageThrowTo(v, sd, e1, true), null, true); } catch (NullPointerException n) { npe = true; }
    ok("neg.blocker-null-scheduler", npe);
    int ca = (int) close.invokeExact(rfd), cb = (int) close.invokeExact(wfd);
    if (ca + cb != 0) throw new IllegalStateException("close");
    s.unbindCarrier(0); s.shutdown(); System.out.println("ALL-OK");
  }
}
'''
class W276S3cTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _bin("java") or not _bin("javac"): raise unittest.SkipTest("no JDK here")
        if not _fresh():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            if p.returncode != 0 or not _fresh(): raise unittest.SkipTest("rts-build-fast unavailable")
        cls.td = tempfile.TemporaryDirectory(); src = Path(cls.td.name) / "ghcjvm/rts"; src.mkdir(parents=True)
        (src / "W276Probe.java").write_text(PROBE, encoding="utf-8")
        fresh = cached_javac([src / "W276Probe.java"], classpath=[BUILD], extra_flags=("-Xlint:all", "-Werror"), timeout_s=600)
        cls.cp = os.pathsep.join(str(p) for p in (fresh, BUILD))
        p = subprocess.run([_bin("java"), "--enable-native-access=ALL-UNNAMED", "-Xverify:all", "-cp", cls.cp, "ghcjvm.rts.W276Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        cls.out, cls.rc = p.stdout + p.stderr, p.returncode
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    def _legs(self, *legs):
        for leg in legs: self.assertIn("ok " + leg, self.out, leg + "\n" + self.out)
    def test_regression_prepark_never_parks(self):
        self._legs("reg.delay-no-park-when-raised", "reg.fd-no-park-when-raised", "reg.delay-pending-delivered-at-park", "reg.mi-pending-delivered-at-park")
    def test_positive_prompt_delivery(self):
        self._legs("pos.delay-parked", "pos.delay-throwto-prompt", "pos.mu-deferred", "pos.mu-unmask-delivers", "pos.mi-delay-delivers", "pos.fd-parked", "pos.fd-throwto-prompt", "pos.mu-fd-unmask-delivers")
        self.assertEqual(self.rc, 0, self.out); self.assertIn("ALL-OK", self.out)
    def test_negative_fail_closed(self):
        self._legs("neg.delay-null-fiber", "neg.throwto-null-target", "neg.fd-badfd-not-park", "neg.blocker-null-scheduler", "neg.mu-prepark-still-parks")
    def test_source_pins_and_loc_budget(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertIn("preparkRaise", (RTS / "Delay.java").read_text())
        self.assertIn("preparkRaise", (RTS / "FdWaitOps.java").read_text())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
