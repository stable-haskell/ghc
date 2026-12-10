# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w271-s3e RTS IO/exception failures.
Root cause (topHandler01): unix c_kill (signalProcess) had no RTS leg;
PosixPidOps only carried getpid, so System.Posix.Process programs
link-refused (EXIT_LINK). Fix: PosixPidOps.kill validates int32 lanes
and delegates to SignalTerminal.killPid (kernel rc, errno on -1 only,
pure profile REFUSED). Regression: pre-fix source has no kill entry.
Positive (+): kill(self,0)=0; fdReady cold/warm zero-timeout on empty
pipe = 0 (hReady002), EOF = 1; dup2 alias survives source close
(hDuplicateTo001); USER wrapper identity reuse (exceptionsrun002).
Negative (-): out-of-int32 lanes, pure-profile kill, huge fdReady,
max-pid kill refuse/fail deterministically.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.*; import java.lang.invoke.*;
import java.util.concurrent.locks.LockSupport;
public final class W271Probe {
  private static int failures;
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++;
  }
  static MethodHandle PIPE, WRITE, CLOSE;
  @SuppressWarnings("restricted")
  public static void main(String[] a) throws Throwable {
    java.lang.foreign.Linker lk = java.lang.foreign.Linker.nativeLinker();
    SymbolLookup s = null;
    for (String c : PosixLibcLookup.candidates()) {
      try { s = SymbolLookup.libraryLookup(c, Arena.global()); break; } catch (Throwable e) {}
    }
    PIPE = lk.downcallHandle(s.findOrThrow("pipe"), FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
    WRITE = lk.downcallHandle(s.findOrThrow("write"), FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG));
    CLOSE = lk.downcallHandle(s.findOrThrow("close"), FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
    try { PosixPidOps.kill(2147483648L, 0L); check("neg-kill-huge-pid", false); }
    catch (IllegalStateException e) { check("neg-kill-huge-pid", e.getMessage().contains("REFUSED")); }
    try { PosixPidOps.kill(1L, -2147483649L); check("neg-kill-huge-sig", false); }
    catch (IllegalStateException e) { check("neg-kill-huge-sig", e.getMessage().contains("REFUSED")); }
    try { PosixPidOps.kill(1L, 0L); check("neg-kill-pure-refused", false); }
    catch (IllegalStateException e) { check("neg-kill-pure-refused", e.getMessage().contains("REFUSED")); }
    PosixTermOps.selectNativeProfile(); SignalTerminal.selectNativeProfile();
    DeviceErrno.set(99);
    check("kill-self-zero", PosixPidOps.kill(PosixPidOps.getpid(), 0L) == 0 && DeviceErrno.get() == 99);
    check("neg-kill-maxpid", PosixPidOps.kill(2147483647L, 9L) == -1 && DeviceErrno.get() == 3);
    int[] p = pipe(); Scheduler sch = new Scheduler(1);
    try {
      Fiber f = sch.newFiber(0); f.next = ContinueResume.frame();
      int rc = FdWaitOps.fdReadySafe(f, p[0], 0L, 0L); boolean coldOk;
      if (rc == Abi.BLOCK) {
        boolean done = false;
        for (int i = 0; i < 3000 && !done; i++) {
          sch.caps.get(0).drainInbox(); done = f.state == FiberState.READY;
          if (!done) LockSupport.parkNanos(1000000L);
        }
        coldOk = done && f.w[0] == 0L;
      } else coldOk = rc == Abi.CONTINUE && f.w[0] == 0L;
      check("ready-cold-empty-zero", coldOk);
      Fiber g = sch.newFiber(0); g.next = ContinueResume.frame();
      check("ready-warm-empty-zero", FdWaitOps.fdReadySafe(g, p[0], 0L, 0L) == Abi.CONTINUE && g.w[0] == 0L);
      check("neg-ready-huge-ebadf", FdWaitOps.fdReadySafe(g, 2147483648L, 0L, 0L) == Abi.CONTINUE && g.w[0] == -1L);
      closeRaw(p[1]);
      Fiber e = sch.newFiber(0); e.next = ContinueResume.frame();
      check("ready-eof-one", FdWaitOps.fdReadySafe(e, p[0], 0L, 0L) == Abi.CONTINUE && e.w[0] == 1L);
      check("pollready-eof-one", FdWaitOps.pollReady(p[0], 0L, 0L) == 1);
    } finally { sch.shutdown(); closeRaw(p[0]); }
    PosixFdOps.selectNativeProfile();
    int[] q = pipe(); long inc = PosixFdTable.incarnationOf(9);
    check("dup2-alias-rc", PosixFdOps.dup2(q[1], 9L) == 9);
    check("dup2-bumped", PosixFdTable.incarnationOf(9) > inc);
    check("dup2-write-alias", writeRaw(9, "marker") == 6L);
    check("dup2-close-source", PosixFdOps.close(q[1]) == 0);
    check("dup2-write-after-close", writeRaw(9, "more!!") == 6L && !PosixFdTable.isKnownClosed(9));
    closeRaw(q[0]); closeRaw(9);
    Scheduler s2 = new Scheduler(1);
    try {
      Fiber f = s2.newFiber(0); Object pay = new Object();
      HsException w = f.wrapUserException(pay);
      check("user-wrap-identity", w == f.wrapUserException(pay) && HsException.USER.equals(w.tag()) && w.payload() == pay);
      check("user-wrap-fresh", f.wrapUserException(new Object()) != w);
    } finally { s2.shutdown(); }
    if (failures != 0) { System.out.println("w271-probe FAIL " + failures); System.exit(1); }
    System.out.println("w271-probe PASS");
  }
  static int[] pipe() throws Throwable {
    try (Arena ar = Arena.ofConfined()) {
      MemorySegment m = ar.allocate(ValueLayout.JAVA_INT, 2L);
      if ((int) PIPE.invokeExact(m) != 0) throw new IllegalStateException("pipe");
      return new int[] {m.get(ValueLayout.JAVA_INT, 0), m.get(ValueLayout.JAVA_INT, 4)};
    }
  }
  static long writeRaw(int fd, String s) throws Throwable {
    byte[] b = s.getBytes(java.nio.charset.StandardCharsets.UTF_8);
    try (Arena ar = Arena.ofConfined()) {
      MemorySegment m = ar.allocate(b.length);
      for (int i = 0; i < b.length; i++) m.set(ValueLayout.JAVA_BYTE, i, b[i]);
      return (long) WRITE.invokeExact(fd, m, (long) b.length);
    }
  }
  static void closeRaw(int fd) throws Throwable { int ignored = (int) CLOSE.invokeExact(fd); }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W271Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)
class W271RtsIoExceptionsTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "PosixPidOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W271Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W271Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive_kill_ready_dup_user(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("w271-probe PASS", p.stdout)
  def test_negative_refusals_in_probe_output(self):
    p = self._probe()
    for leg in ("neg-kill-huge-pid", "neg-kill-huge-sig", "neg-kill-pure-refused", "neg-kill-maxpid", "neg-ready-huge-ebadf"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression_kill_leg_present(self):
    self.assertIn("public static int kill(", (RTS_SRC / "PosixPidOps.java").read_text(encoding="utf-8"))
    self.assertIn("static int killPid(", (RTS_SRC / "SignalTerminal.java").read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
