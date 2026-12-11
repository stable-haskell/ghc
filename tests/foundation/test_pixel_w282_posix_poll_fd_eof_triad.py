# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w282-s1c (POSIX process/unix/poll refinement).

Defects (pre-fix, live on base):
* DevicePoll fd-0 read-poll used available()==0 at closed-pipe EOF, so it
  answered 0 on timeout and never returned for msecs<0, where poll(2)
  answers POLLIN|POLLHUP (ready) at once. A zero-timeout native poll probe
  now classifies POLLIN|POLLERR ready (pipe EOF wakes), POLLHUP-only and
  POLLNVAL-only (/dev/null shapes) not ready; available() fallback.
* FdReadySafe had only untimed awaitPermit; tryAwait(h, millis) parks
  bounded, returns null unconsumed on timeout/interrupt, refuses negatives.
* DirectoryAndProcessOps cached raw Java exitValue(): signal death came
  back 128+sig (143) where native GHC (pinned 9.14.1 oracle) is -sig (-15).
  normalizeExitCode maps the 129..192 band to -sig in cacheExit; rest passes.
Regression: closed-pipe stdin answers 1 promptly (zero, finite, infinite,
and through the FdReadySafe lane); sh kill -TERM $$ waits -15.
Positive (+): write-poll errno preservation, read-ready classification
table, tryAwait arrival + retry-after-timeout, exit 7/255 identity.
Negative (-): unknown-fd refusal preserves errno, tryAwait(-1) refuses,
null handle NPEs, unknown process handle stays -1."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
public final class W282Probe {
  static int failures;
  static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++; }
  static long timed(long fd, long w, long ms) {
    long t0 = System.nanoTime(); long r = DevicePoll.ready(fd, w, ms, 0L);
    check("pos-eof-prompt-" + ms, System.nanoTime() - t0 < 3_000_000_000L); return r; }
  public static void main(String[] a) throws Throwable {
    NativeBootstrap.selectNativeCritical();
    // Harness stdin is a closed pipe: POLLIN|POLLHUP at EOF.
    check("reg-closed-pipe-eof-zero", timed(0L, 0L, 0L) == 1L);
    check("reg-closed-pipe-eof-finite", timed(0L, 0L, 60_000L) == 1L);
    check("pos-pipe-eof-classified", DevicePoll.pollReadReady(
        DevicePoll.POLLIN | DevicePoll.POLLHUP)
        && DevicePoll.pollIsPipeEof(DevicePoll.POLLIN | DevicePoll.POLLHUP));
    DeviceErrno.set(DeviceErrno.EIO);
    check("pos-safe-eof-via-lane", FdReadySafe.ready(0L, 0L, 0L, 0L) == 1L && DeviceErrno.get() == DeviceErrno.EIO);
    Thread quick = new Thread(() -> {
      long r = DevicePoll.ready(0L, 0L, -1L, 0L);
      check("reg-closed-pipe-eof-infinite", r == 1L); });
    quick.start(); quick.join(3_000L);
    check("reg-infinite-eof-returns", !quick.isAlive());
    check("pos-readready-table", DevicePoll.pollReadReady(DevicePoll.POLLIN)
        && DevicePoll.pollReadReady(DevicePoll.POLLERR)
        && !DevicePoll.pollReadReady(DevicePoll.POLLHUP)
        && !DevicePoll.pollReadReady(DevicePoll.POLLNVAL)
        && !DevicePoll.pollReadReady(0));
    check("pos-normalize-table",
        DirectoryAndProcessOps.normalizeExitCode(0) == 0
        && DirectoryAndProcessOps.normalizeExitCode(7) == 7
        && DirectoryAndProcessOps.normalizeExitCode(128) == 128
        && DirectoryAndProcessOps.normalizeExitCode(129) == -1
        && DirectoryAndProcessOps.normalizeExitCode(143) == -15
        && DirectoryAndProcessOps.normalizeExitCode(192) == -64
        && DirectoryAndProcessOps.normalizeExitCode(193) == 193
        && DirectoryAndProcessOps.normalizeExitCode(255) == 255);
    { FdReadySafe.PollHandle h = FdReadySafe.submitPoll(1L, 1L, 0L, 0L);
      FdReadySafe.Outcome o = FdReadySafe.tryAwait(h, 5_000L);
      check("pos-tryawait-arrival", o != null && o.answer() == 1L); }
    { FdReadySafe.PollTask t = new FdReadySafe.PollTask(0L, 0L, -1L, 0L);
      FdReadySafe.PollHandle h = new FdReadySafe.PollHandle(t);
      long t0 = System.nanoTime();
      FdReadySafe.Outcome o = FdReadySafe.tryAwait(h, 60L);
      long dt = (System.nanoTime() - t0) / 1_000_000L;
      t.gate.release();
      check("pos-tryawait-timeout-retains", o == null && dt >= 40L
          && FdReadySafe.tryAwait(h, 1_000L) != null); }
    DeviceErrno.set(DeviceErrno.EIO);
    boolean refused = false;
    try { DevicePoll.ready(99L, 0L, 0L, 0L); }
    catch (IllegalStateException e) { refused = e.getMessage().startsWith("REFUSED"); }
    check("neg-unknown-fd-refused", refused && DeviceErrno.get() == DeviceErrno.EIO);
    boolean negBudget = false, npe = false;
    try { FdReadySafe.tryAwait(new FdReadySafe.PollHandle(
        new FdReadySafe.PollTask(1L, 1L, 0L, 0L)), -1L); }
    catch (IllegalArgumentException e) { negBudget = true; }
    try { FdReadySafe.tryAwait(null, 1L); } catch (NullPointerException e) { npe = true; }
    check("neg-tryawait-refusals", negBudget && npe);
    { long h = DirectoryAndProcessOps.spawnProcess(
        new String[]{"sh", "-c", "kill -TERM $$"}, null);
      int rc = DirectoryAndProcessOps.waitForProcess(h);
      check("reg-sigterm-normalized", rc == -15 && rc == -15
          && DirectoryAndProcessOps.getProcessExitCode(h) == -15); }
    { long h = DirectoryAndProcessOps.spawnProcess(new String[]{"sh", "-c", "exit 7"}, null);
      check("pos-exit7-identity", DirectoryAndProcessOps.waitForProcess(h) == 7); }
    { long h = DirectoryAndProcessOps.spawnProcess(new String[]{"sh", "-c", "exit 255"}, null);
      check("pos-exit255-identity", DirectoryAndProcessOps.waitForProcess(h) == 255); }
    check("neg-unknown-process-handle",
        DirectoryAndProcessOps.getProcessExitCode(999999999L) == -1
        && DirectoryAndProcessOps.waitForProcess(999999999L) == -1);
    if (failures != 0) { System.out.println("w282-probe FAIL " + failures); System.exit(1); }
    System.out.println("w282-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  rfd, wfd = os.pipe(); os.close(wfd)  # closed pipe: stdin at EOF, no writers
  try:
    return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W282Probe"], cwd=str(ROOT), stdin=rfd, capture_output=True, text=True, timeout=180, env=env)
  finally:
    os.close(rfd)
class W282PosixPollFdEofTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "DirectoryAndProcessOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W282Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W282Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    self.assertIn("w282-probe PASS", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe()
    for leg in ("neg-unknown-fd-refused", "neg-tryawait-refusals", "neg-unknown-process-handle"):
      self.assertIn(f"ok {leg}", p.stdout)
  def test_regression(self):
    p = self._probe()
    for leg in ("reg-closed-pipe-eof-zero", "reg-closed-pipe-eof-finite",
                "reg-closed-pipe-eof-infinite", "reg-infinite-eof-returns",
                "reg-sigterm-normalized", "pos-tryawait-timeout-retains",
                "pos-exit255-identity"):
      self.assertIn(f"ok {leg}", p.stdout)
    src = (RTS_SRC / "DevicePoll.java").read_text(encoding="utf-8")
    for sig in ("pollReadReady", "pollProbeHandle", "POLL_PROBE"):
      self.assertIn(sig, src)
    self.assertIn("public static Outcome tryAwait(PollHandle h, long timeoutMillis)",
                  (RTS_SRC / "FdReadySafe.java").read_text(encoding="utf-8"))
    self.assertIn("static int normalizeExitCode(int raw)",
                  (RTS_SRC / "DirectoryAndProcessOps.java").read_text(encoding="utf-8"))
if __name__ == "__main__": unittest.main()
