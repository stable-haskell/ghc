#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w281-s1d): Pixel RTS residual edges.

Delay (ThreadDelay001 audit, no defect -- pinned): saturation boundary
us==MAX/1000 converts exactly, +1us saturates and parks (throwTo still
cancels); VIRTUAL delay#0 prompt, VIRTUAL 1500us never fires before 2ms.
Regression (trace001): HsHandle.traceToStderr bypassed the C-stdio drain,
so libc-buffered foreign output could overtake the trace line on a merged
stream. Regression (testmblockalloc guard): realloc reported the size cap
before validating interior/closed pointers, and a just-under-cap calloc
product fell through to the raw FFM "Unable to allocate" OOM text.
+: buffered-stderr trace flush emits one flushed line; null-realloc and
small allocs behave; near-cap calloc OOM names op/size/cap deterministically.
-: null trace refuses with no flush side effect; negative realloc keeps the
old segment; null/timerless delay fails closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"; BUILD = ROOT / ".build/jvm/rts"
SRCS = ("Delay.java", "HsHandle.java", "MallocOps.java")
def _fresh():
    cls = BUILD / "ghcjvm/rts/MallocOps.class"
    return cls.is_file() and all(cls.stat().st_mtime >= (RTS / f).stat().st_mtime for f in SRCS)
PROBE = r'''
package ghcjvm.rts;
import java.io.*; import java.nio.charset.StandardCharsets; import java.util.ArrayList;
import java.util.concurrent.locks.LockSupport;
public final class W281Probe {
  static void ok(String n, boolean c) { System.out.println((c ? "PASS " : "FAIL ") + n); if (!c) System.exit(2); }
  static String msg(Runnable r) { try { r.run(); return "NO-THROW"; } catch (Throwable t) { return t.getClass().getSimpleName() + ":" + t.getMessage(); } }
  static Fiber fresh(Scheduler s) { Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f; }
  static boolean awaitReady(Scheduler s, Fiber f, long ms) {
    long end = System.nanoTime() + ms * 1_000_000L;
    while (System.nanoTime() < end) { s.pollIngress(); s.drainOwnerInbox(s.caps.get(0));
      if (f.state != FiberState.BLOCKED) return true; LockSupport.parkNanos(100_000L); }
    return f.state != FiberState.BLOCKED; }
  public static void main(String[] a) throws Throwable {
    PrintStream origErr = System.err; ByteArrayOutputStream cap = new ByteArrayOutputStream();
    System.setErr(new PrintStream(new BufferedOutputStream(cap), false, StandardCharsets.UTF_8));
    MallocOps.markCStdioDirty(); boolean dirty = MallocOps.isCStdioDirty();
    int n = HsHandle.traceToStderr("hello-trace"); System.setErr(origErr);
    ok("R.trace-drains-cstdio", dirty && !MallocOps.isCStdioDirty());
    ok("+trace-buffered-stderr-line", n == 12 && cap.toString(StandardCharsets.UTF_8).equals("hello-trace\n"));
    MallocOps.markCStdioDirty();
    String nm = msg(() -> HsHandle.traceToStderr(null));
    ok("-trace-null-no-flush-side-effect", nm.startsWith("IllegalStateException:REFUSED:") && MallocOps.isCStdioDirty());
    MallocOps.flushCStdioIfNeeded();
    Addr keep = MallocOps.malloc(16); keep.writeInt8Off(0, (byte) 0x41);
    Addr interior = Addr.nativeAddr((NativeSegment) keep.owner, 4);
    ok("R.realloc-interior-before-cap", msg(() -> MallocOps.realloc(interior, Long.MAX_VALUE)).contains("interior"));
    Addr dead = MallocOps.malloc(8); MallocOps.free(dead);
    ok("R.realloc-closed-before-cap", msg(() -> MallocOps.realloc(dead, Long.MAX_VALUE)).contains("closed"));
    ok("+realloc-null-overcap", msg(() -> MallocOps.realloc(null, Long.MAX_VALUE)).contains("exceeds max malloc cap"));
    ok("+realloc-overcap-keeps-old", keep.readInt8Off(0) == 0x41 && !((NativeSegment) keep.owner).isClosed());
    String mc = msg(() -> MallocOps.calloc(Long.MAX_VALUE / 1000, 1000));
    ok("R.calloc-near-cap-named-oom", mc.startsWith("OutOfMemoryError:REFUSED: calloc of ") && mc.contains("exceeds available host memory") && !mc.contains("Unable to allocate"));
    Addr z = MallocOps.calloc(4, 0); ok("+calloc-zero-each", z != null); MallocOps.free(z);
    ok("-realloc-negative-keeps-old", msg(() -> MallocOps.realloc(keep, -5)).contains("negative") && keep.readInt8Off(0) == 0x41);
    MallocOps.free(keep);
    Scheduler s = new Scheduler(1); TimerService ts = new TimerService(TimerService.Mode.REAL, new ArrayList<>());
    s.attachTimers(ts); s.bindCarrier(0); Fiber f1 = fresh(s);
    ok("+delay-sat-boundary-parks", Delay.delayUs(f1, Long.MAX_VALUE / 1000 + 1) == Abi.BLOCK
        && f1.state == FiberState.BLOCKED && ts.peekNextDeadline() > 1_000_000_000_000L);
    HsException eh = new HsException(HsException.USER, "x"); Fiber sh = fresh(s);
    ok("+delay-sat-boundary-throwto", "delivered".equals(s.throwTo(sh, f1, eh)) && f1.raised == eh);
    boolean npe = false; try { Delay.delayUs(null, 1L); } catch (NullPointerException e) { npe = true; }
    ok("-delay-null-fiber", npe);
    Scheduler bare = new Scheduler(1);
    ok("-delay-no-timers-faults", Delay.delayUs(fresh(bare), 1000L) == Abi.FAULT);
    TimerService tv = new TimerService(TimerService.Mode.VIRTUAL, new ArrayList<>());
    Scheduler sv = new Scheduler(1); sv.attachTimers(tv); sv.bindCarrier(0); Fiber vz = fresh(sv);
    ok("+delay-virtual-zero-prompt", Delay.delayUs(vz, 0L) == Abi.BLOCK && awaitReady(sv, vz, 1000));
    Fiber v15 = fresh(sv); int r15 = Delay.delayUs(v15, 1500L); tv.advanceVirtual(1); sv.pollIngress();
    boolean stillBlocked = v15.state == FiberState.BLOCKED; tv.advanceVirtual(1);
    ok("+delay-virtual-never-early", r15 == Abi.BLOCK && stillBlocked && awaitReady(sv, v15, 1000));
    sv.unbindCarrier(0); sv.shutdown(); s.unbindCarrier(0); s.shutdown(); System.out.println("ALL-OK");
  }
}
'''
class W281S1dTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        find_banned_git_log_s(__file__)
        if not shutil.which("javac") or not shutil.which("java"): raise unittest.SkipTest("no JDK here")
        if not _fresh():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            if p.returncode != 0 or not _fresh(): raise unittest.SkipTest("rts-build-fast unavailable: " + p.stdout[-500:] + p.stderr[-500:])
        cls.td = tempfile.TemporaryDirectory(); src = Path(cls.td.name) / "W281Probe.java"
        src.write_text(PROBE, encoding="utf-8")
        cls.classes = cached_javac([src], classpath=[BUILD])
        p = subprocess.run(["java", "--enable-native-access=ALL-UNNAMED", "-cp", f"{cls.classes}:{BUILD}", "ghcjvm.rts.W281Probe"],
                           cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        cls.out, cls.rc = p.stdout + p.stderr, p.returncode
    @classmethod
    def tearDownClass(cls): cls.td.cleanup()
    def _legs(self, *legs):
        for leg in legs: self.assertIn("PASS " + leg, self.out, leg + "\n" + self.out)
    def test_regression(self):
        self._legs("R.trace-drains-cstdio", "R.realloc-interior-before-cap", "R.realloc-closed-before-cap", "R.calloc-near-cap-named-oom")
    def test_positive(self):
        self._legs("+trace-buffered-stderr-line", "+realloc-null-overcap", "+realloc-overcap-keeps-old", "+calloc-zero-each",
                   "+delay-sat-boundary-parks", "+delay-sat-boundary-throwto", "+delay-virtual-zero-prompt", "+delay-virtual-never-early")
        self.assertEqual(self.rc, 0, self.out); self.assertIn("ALL-OK", self.out)
    def test_negative(self):
        self._legs("-trace-null-no-flush-side-effect", "-realloc-negative-keeps-old", "-delay-null-fiber", "-delay-no-timers-faults")
    def test_source_pins_and_loc_budget(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertIn("flushCStdioIfNeeded", (RTS / "HsHandle.java").read_text())
        self.assertIn("newSegment", (RTS / "MallocOps.java").read_text())
        self.assertIn("saturate", (RTS / "Delay.java").read_text())
if __name__ == "__main__": unittest.main()
