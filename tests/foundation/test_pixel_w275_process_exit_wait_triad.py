# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w275-s3a (System.Process exit/wait, Posix pgid).
Defect: only blocking waitForProcessExitCode existed -- getProcessExitCode
(process009 poll loop), waitForProcess and getProcessGroupIDOf had no RTS
leg, so a running child could never be polled and its pgid never read.
Fix: getProcessExitCode (non-blocking poll, PROCESS_RUNNING=-2, -1 unknown),
waitForProcess (blocking, cached), terminateProcess (enhanced refusals),
getProcessGroupIDOf/getProcessGroupIDOfPid/getProcessPid via the PROCS
table + EXIT_CACHE. Regression: pre-fix poll on a sleeper must block or be
absent; here it answers -2 at once. Positive (+): sleeper poll/pgid/pid,
terminate -> nonzero cached wait, exit-7 cache idempotence, poll-to-exit.
Negative (-): negative/unknown handle and pid refuse closed (-1) everywhere."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.nio.file.*;
public final class W275Probe {
  static int failures;
  static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++; }
  public static void main(String[] a) throws Throwable {
    NativeBootstrap.selectNativeCritical();
    long unk = 999999999L;
    { long h = DirectoryAndProcessOps.spawnProcess(
        new String[]{"sh", "-c", "sleep 2"}, null);
      long pid = DirectoryAndProcessOps.getProcessPid(h);
      long pgid = DirectoryAndProcessOps.getProcessGroupIDOf(h);
      int poll = DirectoryAndProcessOps.getProcessExitCode(h);
      check("reg-poll-running-nonblocking", h > 0 && poll == -2
          && DirectoryAndProcessOps.PROCESS_RUNNING == -2
          && DirectoryAndProcessOps.processAlive(h) == 1);
      check("pos-pgid-handle-equals-pid-leg", pid > 0 && pgid > 0
          && pgid == DirectoryAndProcessOps.getProcessGroupIDOfPid(pid));
      check("pos-terminate-then-wait", DirectoryAndProcessOps.terminateProcess(h) == 0);
      int rc = DirectoryAndProcessOps.waitForProcess(h);
      check("pos-wait-cache-after-terminate", rc != 0 && rc != -1 && rc != -2
          && DirectoryAndProcessOps.getProcessExitCode(h) == rc
          && DirectoryAndProcessOps.waitForProcess(h) == rc
          && DirectoryAndProcessOps.waitForProcessExitCode(h) == rc
          && DirectoryAndProcessOps.processAlive(h) == 0); }
    { long h = DirectoryAndProcessOps.spawnProcess(
        new String[]{"sh", "-c", "exit 7"}, null);
      int rc = DirectoryAndProcessOps.waitForProcess(h);
      check("pos-exit7-wait-poll-idempotent", rc == 7
          && DirectoryAndProcessOps.getProcessExitCode(h) == 7
          && DirectoryAndProcessOps.waitForProcess(h) == 7); }
    { long h = DirectoryAndProcessOps.spawnProcess(
        new String[]{"true"}, null);
      int poll = -2;
      for (int i = 0; i < 250 && poll == -2; i++) {
        poll = DirectoryAndProcessOps.getProcessExitCode(h);
        if (poll == -2) Thread.sleep(20); }
      check("pos-poll-until-exit-then-cache", h > 0 && poll == 0
          && DirectoryAndProcessOps.waitForProcess(h) == 0); }
    { Path dir = Files.createTempDirectory("w275s3a-");
      long dh = DirectoryAndProcessOps.opendir(dir.toString());
      check("neg-dir-handle-refused", dh > 0
          && DirectoryAndProcessOps.getProcessExitCode(dh) == -1
          && DirectoryAndProcessOps.waitForProcess(dh) == -1
          && DirectoryAndProcessOps.terminateProcess(dh) == -1
          && DirectoryAndProcessOps.getProcessGroupIDOf(dh) == -1
          && DirectoryAndProcessOps.getProcessPid(dh) == -1);
      DirectoryAndProcessOps.closedir(dh); }
    { check("neg-negative-unknown-handle-pid",
        DirectoryAndProcessOps.getProcessExitCode(-1L) == -1
        && DirectoryAndProcessOps.getProcessExitCode(0L) == -1
        && DirectoryAndProcessOps.getProcessExitCode(unk) == -1
        && DirectoryAndProcessOps.waitForProcess(-5L) == -1
        && DirectoryAndProcessOps.waitForProcess(unk) == -1
        && DirectoryAndProcessOps.terminateProcess(-1L) == -1
        && DirectoryAndProcessOps.terminateProcess(unk) == -1
        && DirectoryAndProcessOps.getProcessGroupIDOf(-1L) == -1
        && DirectoryAndProcessOps.getProcessGroupIDOf(unk) == -1
        && DirectoryAndProcessOps.getProcessGroupIDOfPid(-1L) == -1
        && DirectoryAndProcessOps.getProcessGroupIDOfPid(0L) == -1
        && DirectoryAndProcessOps.getProcessGroupIDOfPid(unk) == -1
        && DirectoryAndProcessOps.getProcessGroupIDOfPid(3000000000L) == -1
        && DirectoryAndProcessOps.getProcessPid(-1L) == -1
        && DirectoryAndProcessOps.getProcessPid(unk) == -1); }
    if (failures != 0) { System.out.println("w275-probe FAIL " + failures); System.exit(1); }
    System.out.println("w275-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W275Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)
class W275ProcessExitWaitTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "DirectoryAndProcessOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W275Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W275Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    self.assertIn("w275-probe PASS", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe(); self.assertIn("ok neg-negative-unknown-handle-pid", p.stdout)
    self.assertIn("ok neg-dir-handle-refused", p.stdout)
  def test_regression(self):
    p = self._probe()
    for leg in ("reg-poll-running-nonblocking", "pos-pgid-handle-equals-pid-leg",
                "pos-terminate-then-wait", "pos-exit7-wait-poll-idempotent",
                "pos-poll-until-exit-then-cache"):
      self.assertIn(f"ok {leg}", p.stdout)
    src = (RTS_SRC / "DirectoryAndProcessOps.java").read_text(encoding="utf-8")
    for sig in ("public static int getProcessExitCode(long handle)",
                "public static int waitForProcess(long handle)",
                "public static long getProcessGroupIDOf(long handle)",
                "spawnProcessInherit(String[] argv, String cwd)",
                "DeviceErrno.set(21)"):
      self.assertIn(sig, src)
if __name__ == "__main__": unittest.main()
