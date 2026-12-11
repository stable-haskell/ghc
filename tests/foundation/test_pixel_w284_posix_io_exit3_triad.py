# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w284-s1a (POSIX/IO exit-3 closure).
Defects (pre-fix, observed): no fsync leg (hFlush doFlush refused);
poll(null,0,t) refused instead of the C sleep shape; DevicePoll
write-poll blindly answered 1 (full pipe ready) via a loader-search
probe with an available() fallback. Regression: O_CREAT write+fsync+
seek+read, dup shares offset, full-pipe write-poll 0, closed-pipe
stdin EOF ready, /dev/null stdin not ready. Positive (+): O_EXCL
EEXIST(17), write-poll ready preserves errno, poll() POLLIN hit,
fsync preserves errno. Negative (-): fsync closed EBADF, lseek pipe
ESPIPE(29), lseek negative EINVAL, open missing ENOENT(2), poll(null,1)
and ready(99) refused; refusals preserve errno."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.*;
public final class W284Probe {
  static int failures;
  static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++; }
  static Addr pathAddr(String s) {
    byte[] raw = s.getBytes(StandardCharsets.UTF_8);
    Addr p = MallocOps.malloc(raw.length + 1L);
    var mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < raw.length; i++) mem.set(java.lang.foreign.ValueLayout.JAVA_BYTE, p.token + i, raw[i]);
    mem.set(java.lang.foreign.ValueLayout.JAVA_BYTE, p.token + raw.length, (byte) 0); return p; }
  static Addr bytesAddr(byte[] raw) {
    Addr p = MallocOps.malloc(Math.max(1L, (long) raw.length));
    var mem = ((NativeSegment) p.owner).segment();
    for (int i = 0; i < raw.length; i++) mem.set(java.lang.foreign.ValueLayout.JAVA_BYTE, p.token + i, raw[i]);
    return p; }
  static byte[] back(Addr p, int n) {
    var mem = ((NativeSegment) p.owner).segment(); byte[] o = new byte[n];
    for (int i = 0; i < n; i++) o[i] = mem.get(java.lang.foreign.ValueLayout.JAVA_BYTE, p.token + i);
    return o; }
  public static void main(String[] a) throws Throwable {
    NativeBootstrap.selectNativeCritical();
    Path dir = Files.createTempDirectory("w284");
    Path f = dir.resolve("io.dat");
    int fd = PosixFdOps.open(pathAddr(f.toString()), (long) (PosixFdOps.oRdwr() | PosixFdOps.oCreat()), 384L);
    byte[] seed = "w284-seed".getBytes(StandardCharsets.UTF_8);
    Addr w = bytesAddr(seed);
    check("reg-open-creat-write", fd >= 0 && PosixFdOps.write(fd, w, seed.length) == seed.length);
    MallocOps.free(w);
    DeviceErrno.set(DeviceErrno.EIO);
    check("pos-fsync-preserves-errno", PosixFdOps.fsync(fd) == 0 && DeviceErrno.get() == DeviceErrno.EIO);
    int dupfd = PosixFdOps.dup(fd);
    check("reg-lseek-dup-share", dupfd >= 0 && PosixFdOps.lseek64(dupfd, 0L, PosixFdOps.seekSet()) == 0L);
    Addr r = MallocOps.malloc((long) seed.length); check("reg-seek-readback", PosixFdOps.read(dupfd, r, seed.length) == seed.length
        && java.util.Arrays.equals(back(r, seed.length), seed)
        && PosixFdOps.lseek(fd, -((long) seed.length), PosixFdOps.seekCur()) == 0L);
    MallocOps.free(r);
    check("pos-oexcl-exists", PosixFdOps.open(pathAddr(f.toString()),
        (long) (PosixFdOps.oRdwr() | PosixFdOps.oCreat() | PosixOpenFlags.O_EXCL), 384L) == -1
        && DeviceErrno.get() == 17);
    check("neg-open-missing", PosixFdOps.open(pathAddr(dir.resolve("nope").toString()),
        (long) PosixFdOps.oRdonly(), 0L) == -1 && DeviceErrno.get() == 2);
    check("neg-lseek-negative", PosixFdOps.lseek(fd, -1L, PosixFdOps.seekSet()) == -1L
        && DeviceErrno.get() == DeviceErrno.EINVAL);
    check("reg-poll-nfds0-null", PosixFdOps.poll(null, 0L, 1L) == 0);
    Addr pair = MallocOps.malloc(8L); var pm = ((NativeSegment) pair.owner).segment(); check("pos-pipe2", PosixFdOps.pipe2(pair, 0L) == 0);
    int rfd = pm.get(java.lang.foreign.ValueLayout.JAVA_INT, pair.token);
    int wfd = pm.get(java.lang.foreign.ValueLayout.JAVA_INT, pair.token + 4L);
    check("neg-lseek-pipe-espipe", PosixFdOps.lseek(rfd, 0L, PosixFdOps.seekSet()) == -1L
        && DeviceErrno.get() == PosixFdOps.ESPIPE);
    Addr one = bytesAddr(new byte[] {65}); PosixFdOps.write(wfd, one, 1L); MallocOps.free(one);
    Addr set = MallocOps.malloc(8L); var sm = ((NativeSegment) set.owner).segment();
    sm.set(java.lang.foreign.ValueLayout.JAVA_INT, set.token, rfd);
    sm.set(java.lang.foreign.ValueLayout.JAVA_SHORT, set.token + 4L, (short) DevicePoll.POLLIN);
    int prc = PosixFdOps.poll(set, 1L, 0L); check("pos-poll-one-fd", prc == 1 && (sm.get(java.lang.foreign.ValueLayout.JAVA_SHORT, set.token + 6L) & DevicePoll.POLLIN) != 0);
    DeviceErrno.set(DeviceErrno.EIO);
    check("pos-write-poll-ready", DevicePoll.ready(1L, 1L, 0L, 0L) == 1L && DeviceErrno.get() == DeviceErrno.EIO);
    int saved = PosixFdOps.dup(1L); PosixFdOps.c_fcntl(wfd, PosixFdOps.fcntlSetfl(), (long) (PosixFdOps.c_fcntl(wfd, PosixFdOps.fcntlGetfl(), 0L) | PosixFdOps.oNonblock()));
    Addr chunk = MallocOps.malloc(4096L); while (PosixFdOps.write(wfd, chunk, 4096L) > 0L) { }
    PosixFdOps.dup2(wfd, 1L);
    long full = DevicePoll.ready(1L, 1L, 0L, 0L);
    PosixFdOps.dup2(saved, 1L);
    check("reg-fullpipe-write-poll-zero", full == 0L);
    if (a[0].equals("pipe")) {
      check("reg-stdin-eof-zero", DevicePoll.ready(0L, 0L, 0L, 0L) == 1L);
      Thread t = new Thread(() -> check("reg-stdin-eof-infinite", DevicePoll.ready(0L, 0L, -1L, 0L) == 1L));
      t.start(); t.join(3000L); check("reg-stdin-eof-returns", !t.isAlive());
    } else {
      check("pos-devnull-notready", DevicePoll.ready(0L, 0L, 0L, 0L) == 0L);
    }
    check("neg-fsync-closed", PosixFdOps.close(fd) == 0 && PosixFdOps.fsync(fd) == -1
        && DeviceErrno.get() == DeviceErrno.EBADF);
    DeviceErrno.set(DeviceErrno.EIO);
    boolean r1 = false, r2 = false;
    try { PosixFdOps.poll(null, 1L, 0L); } catch (IllegalStateException e) { r1 = e.getMessage().startsWith("REFUSED"); }
    try { DevicePoll.ready(99L, 0L, 0L, 0L); } catch (IllegalStateException e) { r2 = e.getMessage().startsWith("REFUSED"); }
    check("neg-null-and-unknown-refused", r1 && r2 && DeviceErrno.get() == DeviceErrno.EIO);
    if (failures != 0) { System.out.println("w284-probe FAIL " + failures); System.exit(1); }
    System.out.println("w284-probe PASS");
  }
}
"""
def _home() -> Path:
  jh = os.environ.get("JAVA_HOME", ""); fb = Path("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")
  for cand in (jh, str(fb)):
    if cand and (Path(cand) / "bin" / "java").is_file(): return Path(cand)
  raise unittest.SkipTest("no JDK home; set JAVA_HOME (temurin-25)")
def _run(cp: str, mode: str) -> subprocess.CompletedProcess:
  home = _home(); env = dict(os.environ); env.pop("JAVA_TOOL_OPTIONS", None)
  if mode == "pipe":
    rfd, wfd = os.pipe(); os.close(wfd)
    try: return subprocess.run([str(home/"bin"/"java"), "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W284Probe", mode], cwd=str(ROOT), stdin=rfd, capture_output=True, text=True, timeout=180, env=env)
    finally: os.close(rfd)
  with open(os.devnull, "rb") as dn:
    return subprocess.run([str(home/"bin"/"java"), "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, "ghcjvm.rts.W284Probe", mode], cwd=str(ROOT), stdin=dn, capture_output=True, text=True, timeout=180, env=env)
class W284PosixIoExit3Triad(unittest.TestCase):
  @classmethod
  def setUpClass(cls):
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "PosixFdOps.class").is_file():
      raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
    cls._tmp = tempfile.TemporaryDirectory(); work = Path(cls._tmp.name)
    (work / "W284Probe.java").write_text(PROBE, encoding="utf-8")
    cls.probe_dir = cached_javac([work / "W284Probe.java"], classpath=[RTS_CLASSES], cache_root=work / "cache", javac_bin=str(_home() / "bin" / "javac"))
    cls.cp = f"{cls.probe_dir}{os.pathsep}{RTS_CLASSES}"
  @classmethod
  def tearDownClass(cls): cls._tmp.cleanup()
  def test_positive_and_regression(self):
    for mode, legs in (("pipe", ("reg-open-creat-write", "pos-fsync-preserves-errno", "reg-lseek-dup-share", "reg-seek-readback", "reg-poll-nfds0-null", "pos-poll-one-fd", "pos-write-poll-ready", "reg-fullpipe-write-poll-zero", "reg-stdin-eof-zero", "reg-stdin-eof-infinite")), ("devnull", ("pos-devnull-notready",))):
      p = _run(self.cp, mode); self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
      self.assertIn("w284-probe PASS", p.stdout)
      for leg in legs: self.assertIn(f"ok {leg}", p.stdout)
  def test_negative_fail_closed(self):
    p = _run(self.cp, "pipe")
    for leg in ("neg-open-missing", "neg-lseek-negative", "neg-lseek-pipe-espipe", "neg-fsync-closed", "neg-null-and-unknown-refused", "pos-oexcl-exists"):
      self.assertIn(f"ok {leg}", p.stdout)
    src = (RTS_SRC / "PosixFdOps.java").read_text(encoding="utf-8")
    self.assertIn("public static int fsync(long fd)", src)
    dp = (RTS_SRC / "DevicePoll.java").read_text(encoding="utf-8")
    self.assertIn("waitReady", dp); self.assertNotIn("availableStdin", dp)
    self.assertNotIn("defaultLookup", dp)
if __name__ == "__main__": unittest.main()
