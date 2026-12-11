# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w287-p01 (poll/select/kqueue readiness hardening).

Defects (pre-fix, live on base): DevicePoll revents predicates fail OPEN on
the -1 probe sentinel (all bits set) and POLLPRI is not read readiness;
negative scalar fd throws REFUSED instead of -1/EBADF fail-closed;
waitReady probes before the interrupt check, so ready stdin answers 1
despite a set flag on finite/infinite waits; NioWait trusts isReadable
alone (no ready-interest mask), uses the signal budget unclamped, can chase
a flooding writer forever in drainSource, and masks the null-fiber NPE
behind ClosedChannelException once closed.
Regression: sentinel/negative-fd/EINTR-entry/null-fiber legs.
Positive (+): POLLPRI/stray-bit table, kevent masks, zero-probe under flag,
errno preservation, NioWait drain/fast-path/close, tryAwait interrupt null.
Negative (-): fd 99 REFUSED errno-preserved (inline+safe), tryAwait(-1), null NPE. """
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.util.ArrayList;
public final class W287Probe {
  static int failures;
  static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++; }
  static boolean refusedInline() { DeviceErrno.set(DeviceErrno.EIO);
    try { DevicePoll.ready(99L, 0L, 0L, 0L); return false; }
    catch (IllegalStateException e) { return e.getMessage().startsWith("REFUSED") && DeviceErrno.get() == DeviceErrno.EIO; } }
  static boolean refusedSafe() { DeviceErrno.set(DeviceErrno.EIO);
    try { FdReadySafe.ready(99L, 0L, 0L, 0L); return false; }
    catch (IllegalStateException e) { return e.getMessage().startsWith("REFUSED") && DeviceErrno.get() == DeviceErrno.EIO; } }
  public static void main(String[] a) throws Throwable {
    NativeBootstrap.selectNativeCritical();
    check("reg-neg-revents-failclosed", !DevicePoll.pollReadReady(-1)
        && !DevicePoll.pollIsReady(-1, false) && !DevicePoll.pollIsReady(-1, true)
        && !DevicePoll.pollIsHangup(-1) && !DevicePoll.pollIsPipeEof(-1));
    DeviceErrno.set(DeviceErrno.EIO);
    check("reg-neg-fd-ebadf", DevicePoll.ready(-1L, 0L, 0L, 0L) == -1L && DeviceErrno.get() == DeviceErrno.EBADF);
    DeviceErrno.set(DeviceErrno.EIO);
    check("reg-neg-fd-safe-ready", FdReadySafe.ready(-9L, 1L, 0L, 0L) == -1L && DeviceErrno.get() == DeviceErrno.EBADF);
    DeviceErrno.set(DeviceErrno.EIO);
    FdReadySafe.Outcome oc = FdReadySafe.call(-9L, 1L, 0L, 0L);
    check("reg-neg-fd-safe-call", oc.answer() == -1L && oc.errno() == DeviceErrno.EBADF && DeviceErrno.get() == DeviceErrno.EIO);
    FdReadySafe.Outcome os = FdReadySafe.tryTake(FdReadySafe.submitPoll(-2L, 0L, 0L, 0L));
    check("reg-neg-fd-split", os != null && os.answer() == -1L && os.errno() == DeviceErrno.EBADF);
    Thread.currentThread().interrupt();
    long ri = DevicePoll.ready(0L, 0L, 60_000L, 0L);
    boolean kept = Thread.currentThread().isInterrupted(); Thread.interrupted();
    check("reg-eintr-entry-finite", ri == -1L && DeviceErrno.get() == DeviceErrno.EINTR && kept);
    Thread.currentThread().interrupt();
    long rn = DevicePoll.ready(0L, 0L, -1L, 0L);
    boolean kept2 = Thread.currentThread().isInterrupted(); Thread.interrupted();
    check("reg-eintr-entry-infinite", rn == -1L && DeviceErrno.get() == DeviceErrno.EINTR && kept2);
    check("pos-revents-table", DevicePoll.pollReadReady(DevicePoll.POLLPRI)
        && DevicePoll.pollReadReady(DevicePoll.POLLIN | 0x40)
        && !DevicePoll.pollIsReady(0x40, false) && !DevicePoll.pollReadReady(0x4000)
        && DevicePoll.pollIsReady(DevicePoll.POLLHUP, false)
        && !DevicePoll.pollReadReady(DevicePoll.POLLHUP)
        && DevicePoll.pollIsPipeEof(DevicePoll.POLLIN | DevicePoll.POLLHUP | 0x40));
    check("pos-kevent-masks", DevicePoll.keventIsEof((short) DevicePoll.EV_EOF)
        && DevicePoll.keventIsReady(DevicePoll.EVFILT_WRITE, (short) DevicePoll.EV_ERROR)
        && !DevicePoll.keventIsReady(999, (short) 0)
        && DevicePoll.keventIsReady(999, (short) DevicePoll.EV_EOF));
    Thread.currentThread().interrupt();
    long rz = DevicePoll.ready(1L, 1L, 0L, 0L);
    boolean keptz = Thread.currentThread().isInterrupted(); Thread.interrupted();
    check("pos-zero-probe-under-flag", rz == 1L && keptz);
    DeviceErrno.set(DeviceErrno.EIO);
    check("pos-write-ready-preserves", DevicePoll.ready(1L, 1L, 0L, 0L) == 1L
        && DeviceErrno.get() == DeviceErrno.EIO);
    { NioWait svc = new NioWait(new ArrayList<>());
      boolean npeOpen = false; try { svc.waitReadable(null); } catch (NullPointerException e) { npeOpen = true; }
      check("pos-nio-empty-fastpath", svc.poll() == 0 && svc.selectNowCalls() == 0 && npeOpen);
      var pf = NioWait.class.getDeclaredField("pipe"); pf.setAccessible(true);
      var sf = NioWait.class.getDeclaredField("selector"); sf.setAccessible(true);
      ((java.nio.channels.Pipe) pf.get(svc)).source().register((java.nio.channels.Selector) sf.get(svc), java.nio.channels.SelectionKey.OP_READ);
      svc.signal();
      check("pos-nio-signal-drain", svc.poll() == 0 && svc.selectNowCalls() >= 1);
      long calls = svc.selectNowCalls();
      check("pos-nio-fastpath-after-drain", svc.poll() == 0 && svc.selectNowCalls() == calls);
      svc.close(); svc.close();
      boolean npeClosed = false;
      try { svc.waitReadable(null); } catch (NullPointerException e) { npeClosed = true; }
      check("reg-nio-null-after-close", npeClosed && svc.poll() == 0); }
    { FdReadySafe.PollHandle h = new FdReadySafe.PollHandle(new FdReadySafe.PollTask(0L, 0L, -1L, 0L));
      Thread.currentThread().interrupt();
      FdReadySafe.Outcome o = FdReadySafe.tryAwait(h, 5_000L);
      boolean kepta = Thread.currentThread().isInterrupted(); Thread.interrupted();
      check("pos-tryawait-interrupt-null", o == null && kepta); }
    check("neg-unknown-fd-refused", refusedInline()); check("neg-safe-unknown-refused", refusedSafe());
    boolean negBudget = false, npe = false;
    try { FdReadySafe.tryAwait(new FdReadySafe.PollHandle(new FdReadySafe.PollTask(1L, 1L, 0L, 0L)), -1L); }
    catch (IllegalArgumentException e) { negBudget = true; }
    try { FdReadySafe.tryAwait(null, 1L); } catch (NullPointerException e) { npe = true; }
    check("neg-tryawait-refusals", negBudget && npe);
    if (failures != 0) { System.out.println("w287-probe FAIL " + failures); System.exit(1); }
    System.out.println("w287-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  rfd, wfd = os.pipe(); os.close(wfd)  # closed pipe: stdin at EOF, no writers
  try: return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W287Probe"], cwd=str(ROOT), stdin=rfd, capture_output=True, text=True, timeout=180, env=env)
  finally: os.close(rfd)
class W287PollNioFdReadyTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "DevicePoll.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name); (work / "W287Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W287Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    self.assertIn("w287-probe PASS", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe()
    for leg in ("neg-unknown-fd-refused", "neg-safe-unknown-refused", "neg-tryawait-refusals",
                "reg-neg-revents-failclosed", "reg-neg-fd-ebadf", "reg-nio-null-after-close"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression(self):
    p = self._probe()
    for leg in ("reg-neg-fd-safe-ready", "reg-neg-fd-safe-call", "reg-neg-fd-split",
                "reg-eintr-entry-finite", "reg-eintr-entry-infinite",
                "pos-zero-probe-under-flag", "pos-tryawait-interrupt-null"):
      self.assertIn(f"ok {leg}", p.stdout)
    src = (RTS_SRC / "DevicePoll.java").read_text(encoding="utf-8")
    for sig in ("pollReadReady", "POLLPRI", "EBADF"):
      self.assertIn(sig, src)
    self.assertIn("fd < 0L", (RTS_SRC / "FdReadySafe.java").read_text(encoding="utf-8"))
    self.assertIn("interestOps", (RTS_SRC / "NioWait.java").read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
