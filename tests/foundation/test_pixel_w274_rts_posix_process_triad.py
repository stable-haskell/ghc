# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w274-s3e (process002/005/008, T6145, T4114a).
Defect: spawnProcess DISCARDed child stdio + closed stdin, so inherit
(rawSystem, process008) printed nothing and UseHandle/pipe shapes
(process002 outfile, process005 cat chain) had no RTS leg at all; and
getcwd answered the frozen startup user.dir, stale after native chdir.
Fix: spawnProcessInherit (inheritIO), spawnProcessFd (-1 inherit,
>=0 via /dev/fd/<fd>), live getcwd(3) downcall w/ user.dir fallback.
Regression: pre-fix inherit spawn emits no "testing"; no fd leg exists.
Positive (+): process008 inherit echo, process002 fd=file out+err,
process005 pipe2->cat->file byte-exact "123\\n", T4114a doesFileExist
shape (access F_OK + fileStatus regular) and T6145 removeFile shape
(unlink regular), getcwd tracks native chdir. Negative (-): fd<-1,
unopen fd, empty argv, traversal cwd, unknown handles refuse closed."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.*;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
public final class W274Probe {
  static int failures;
  static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++; }
  static Addr pathAddr(String s) {
    byte[] raw = s.getBytes(StandardCharsets.UTF_8);
    Addr p = MallocOps.malloc(raw.length + 1L);
    MemorySegment mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < raw.length; i++) mem.set(ValueLayout.JAVA_BYTE, p.token + i, raw[i]);
    mem.set(ValueLayout.JAVA_BYTE, p.token + raw.length, (byte) 0);
    return p; }
  static Addr bytesAddr(byte[] raw) {
    Addr p = MallocOps.malloc(Math.max(1L, raw.length));
    MemorySegment mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < raw.length; i++) mem.set(ValueLayout.JAVA_BYTE, p.token + i, raw[i]);
    return p; }
  static int openW(Path p) {
    return PosixFdOps.open(pathAddr(p.toString()),
        (long) (PosixFdOps.oWronly() | PosixFdOps.oCreat() | PosixOpenFlags.O_TRUNC), 420L); }
  @SuppressWarnings("restricted")
  static int nativeChdir(String s) throws Throwable {
    var sym = java.lang.foreign.Linker.nativeLinker().defaultLookup().find("chdir").orElseThrow();
    var mh = java.lang.foreign.Linker.nativeLinker().downcallHandle(sym, FunctionDescriptor.of(
        ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
    try (var arena = Arena.ofConfined()) {
      return (int) mh.invokeExact(arena.allocateFrom(s, StandardCharsets.UTF_8)); } }
  public static void main(String[] a) throws Throwable {
    NativeBootstrap.selectNativeCritical();
    Path dir = Files.createTempDirectory("w274s3e-");
    { long h = DirectoryAndProcessOps.spawnProcessInherit(
        new String[]{"sh", "-c", "echo testing"}, null);
      check("reg-inherit-rawsystem", h > 0
          && DirectoryAndProcessOps.waitForProcessExitCode(h) == 0); }
    { int fd = openW(dir.resolve("process002.out"));
      long h = DirectoryAndProcessOps.spawnProcessFd(new String[]{
          "sh", "-c", "echo out-line; echo err-line >&2"}, null, -1, fd, fd);
      int rc = h > 0 ? DirectoryAndProcessOps.waitForProcessExitCode(h) : -99;
      PosixFdOps.close(fd);
      String got = Files.readString(dir.resolve("process002.out"));
      check("pos-fd-file-bidi", rc == 0 && got.contains("out-line")
          && got.contains("err-line")); }
    { Addr fds = MallocOps.malloc(8L);
      int pr = PosixFdOps.pipe2(fds, 0L);
      MemorySegment fm = ((NativeSegment) fds.owner).segment();
      int rfd = fm.get(ValueLayout.JAVA_INT, fds.token);
      int wfd = fm.get(ValueLayout.JAVA_INT, fds.token + 4);
      int out = openW(dir.resolve("cat.out"));
      long h = DirectoryAndProcessOps.spawnProcessFd(
          new String[]{"cat"}, null, rfd, out, -1);
      PosixFdOps.close(rfd);
      byte[] data = "123\n".getBytes(StandardCharsets.UTF_8);
      long wr = PosixFdOps.write(wfd, bytesAddr(data), data.length);
      PosixFdOps.close(wfd);
      int rc = h > 0 ? DirectoryAndProcessOps.waitForProcessExitCode(h) : -99;
      PosixFdOps.close(out);
      check("pos-pipe-cat-chain", pr == 0 && wr == 4 && rc == 0
          && Files.readString(dir.resolve("cat.out")).equals("123\n")); }
    { Path keep = dir.resolve("T4114aSub.hi"); Files.writeString(keep, "x");
      var st = DirectoryAndProcessOps.fileStatus(keep.toString());
      Path rm = dir.resolve("Test.hs"); Files.writeString(rm, "module Test where\n");
      check("pos-t4114a-exists-shape", st != null && st.isRegularFile()
          && DirectoryAndProcessOps.accessPath(keep.toString(), 0) == 0
          && DirectoryAndProcessOps.accessPath(dir.resolve("nope.hi").toString(), 0) == -1);
      check("pos-t6145-removefile-shape", DirectoryAndProcessOps.unlinkPath(rm.toString()) == 0
          && !Files.exists(rm)); }
    { Path sub = Files.createDirectory(dir.resolve("sub"));
      int rc = nativeChdir(sub.toString());
      check("pos-getcwd-live", rc == 0 && sub.toRealPath().toString()
          .equals(DirectoryAndProcessOps.getcwd())); }
    { check("neg-spawn-fd-refusals",
        DirectoryAndProcessOps.spawnProcessFd(new String[]{"true"}, null, -2, -1, -1) == -1
        && DirectoryAndProcessOps.spawnProcessFd(new String[]{"true"}, null, -1, 99999, -1) == -1
        && DirectoryAndProcessOps.spawnProcessFd(new String[]{"true"}, "../evil", -1, -1, -1) == -1
        && DirectoryAndProcessOps.spawnProcessInherit(new String[0], null) == -1
        && DirectoryAndProcessOps.waitForProcessExitCode(-1L) == -1
        && DirectoryAndProcessOps.terminateProcess(-1L) == -1); }
    if (failures != 0) { System.out.println("w274-probe FAIL " + failures); System.exit(1); }
    System.out.println("w274-probe PASS");
  }
}
"""
def _run(cp: str) -> subprocess.CompletedProcess:
  java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
  env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}; env.pop("JAVA_TOOL_OPTIONS", None)
  return subprocess.run([java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W274Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)
class W274RtsPosixProcessTriad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "DirectoryAndProcessOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W274Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W274Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache")
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def _probe(self): return _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
  def test_positive(self):
    p = self._probe(); self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
    self.assertIn("w274-probe PASS", p.stdout); self.assertIn("testing", p.stdout)
  def test_negative_fail_closed(self):
    p = self._probe(); self.assertIn("ok neg-spawn-fd-refusals", p.stdout)
  def test_regression(self):
    p = self._probe()
    for leg in ("reg-inherit-rawsystem", "pos-fd-file-bidi", "pos-pipe-cat-chain",
                "pos-t4114a-exists-shape", "pos-t6145-removefile-shape", "pos-getcwd-live"):
      self.assertIn(f"ok {leg}", p.stdout)
    src = (RTS_SRC / "DirectoryAndProcessOps.java").read_text(encoding="utf-8")
    for sig in ("spawnProcessInherit(String[] argv, String cwd)",
                "spawnProcessFd(String[] argv, String cwd,"):
      self.assertIn(sig, src)
if __name__ == "__main__": unittest.main()
