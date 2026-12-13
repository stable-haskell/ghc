// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
/** Temp-only PosixCwdOps chdir/fchdir triad (slot cwd60): regression is the
 * absolute chdir round-trip the pinned changeWorkingDirectory callers need;
 * positive covers relative descent/ascent, fchdir on a directory fd, and
 * errno preservation on success; negative covers missing/non-directory
 * targets publishing ENOENT/ENOTDIR, bad fds publishing EBADF/ENOTDIR, and
 * null/pure/unterminated/out-of-lane inputs refusing with errno untouched.
 * The process cwd is saved via getcwd first and restored in a finally
 * block; every filesystem effect stays inside one temporary directory. */
public final class PosixCwd60Check {
  private PosixCwd60Check() {}
  private static final int ENOENT = 2, ENOTDIR = 20, EBADF = 9;
  private static String orig;
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static void expectRefuse(String msg, Runnable body) {
    try { body.run(); }
    catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"), msg + ": REFUSED expected");
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal, call succeeded");
  }
  private static final class PathSeg implements AutoCloseable {
    final NativeSegment seg; final Addr addr;
    PathSeg(String text) {
      byte[] b = text.getBytes(StandardCharsets.UTF_8);
      seg = new NativeSegment(b.length + 1L);
      for (int i = 0; i < b.length; i++) seg.setByte(i, b[i]);
      seg.setByte(b.length, (byte) 0);
      addr = seg.addr(0L);
    }
    @Override public void close() { seg.close(); }
  }
  private static String cwd() {
    NativeSegment seg = new NativeSegment(8192L);
    try {
      Addr buf = seg.addr(0L);
      check(PosixCwdOps.getcwd(buf, 8192L) == buf, "getcwd returns its buffer");
      StringBuilder sb = new StringBuilder();
      for (long i = 0L; ; i++) {
        byte b = seg.getByte(i);
        if (b == 0) break;
        sb.append((char) b);
      }
      return sb.toString();
    } finally { seg.close(); }
  }
  private static int chdirText(String text) {
    try (PathSeg p = new PathSeg(text)) { return PosixCwdOps.chdir(p.addr); }
  }
  private static void restore() {
    check(chdirText(orig) == 0, "restore chdir to saved cwd");
    check(cwd().equals(orig), "cwd restored to saved cwd");
  }
  private static int openFd(String text) {
    try (PathSeg p = new PathSeg(text)) { return PosixFdOps.open(p.addr, 0L, 0L); }
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    orig = cwd();
    Path dir = Files.createTempDirectory("posixcwd60");
    try {
      Files.createDirectory(dir.resolve("sub"));
      Files.write(dir.resolve("plain.txt"), new byte[] {1});
      String tmp = dir.toFile().getCanonicalPath();
      String sub = dir.resolve("sub").toFile().getCanonicalPath();
      runTriad(tmp, sub, dir.resolve("plain.txt").toString());
      System.out.println("PosixCwd60Check: PASS (regression + positive + negative)");
    } finally {
      restore();
      deleteTree(dir);
    }
  }
  private static void runTriad(String tmp, String sub, String file) {
    // Regression: absolute chdir moves the real kernel cwd (seen via getcwd).
    check(chdirText(tmp) == 0, "chdir(tmp) succeeds");
    check(cwd().equals(tmp), "getcwd after chdir(tmp) is tmp");
    restore();
    // Positive: relative descent and ascent resolve against the live cwd.
    check(chdirText(tmp) == 0, "chdir(tmp) again");
    check(chdirText("sub") == 0 && cwd().equals(sub), "chdir(sub) relative");
    check(chdirText("..") == 0 && cwd().equals(tmp), "chdir(..) relative ascent");
    restore();
    // Positive: success preserves the errno cell exactly, like C.
    DeviceErrno.set(4242);
    check(chdirText(tmp) == 0, "chdir(tmp) for errno check");
    check(DeviceErrno.get() == 4242, "successful chdir preserves errno");
    restore();
    // Positive: fchdir on an open directory fd moves the cwd.
    int fd = openFd(tmp);
    check(fd >= 0, "open tmp dir fd=" + fd);
    try {
      check(PosixCwdOps.fchdir(fd) == 0, "fchdir(dir fd) succeeds");
      check(cwd().equals(tmp), "getcwd after fchdir is tmp");
    } finally { PosixFdOps.close(fd); }
    restore();
    // Negative: kernel failures publish errno and leave the cwd unchanged.
    check(chdirText(tmp + "/missing-xyz") == -1, "chdir(missing) returns -1");
    check(DeviceErrno.get() == ENOENT, "chdir(missing) publishes ENOENT, got " + DeviceErrno.get());
    check(cwd().equals(orig), "failed chdir leaves cwd unchanged");
    check(chdirText(file) == -1, "chdir(file) returns -1");
    check(DeviceErrno.get() == ENOTDIR, "chdir(file) publishes ENOTDIR, got " + DeviceErrno.get());
    check(PosixCwdOps.fchdir(-1L) == -1, "fchdir(-1) returns -1");
    check(DeviceErrno.get() == EBADF, "fchdir(-1) publishes EBADF, got " + DeviceErrno.get());
    int ffd = openFd(file);
    check(ffd >= 0, "open plain file fd=" + ffd);
    try {
      check(PosixCwdOps.fchdir(ffd) == -1, "fchdir(file fd) returns -1");
      check(DeviceErrno.get() == ENOTDIR, "fchdir(file) publishes ENOTDIR, got " + DeviceErrno.get());
    } finally { PosixFdOps.close(ffd); }
    check(cwd().equals(orig), "failed fchdir leaves cwd unchanged");
    // Negative: structural faults refuse before any downcall, errno untouched.
    DeviceErrno.set(4242);
    expectRefuse("chdir null path", () -> PosixCwdOps.chdir(null));
    expectRefuse("chdir pure address", () -> PosixCwdOps.chdir(Addr.pure(0L)));
    NativeSegment unterminated = new NativeSegment(3L);
    try {
      for (int i = 0; i < 3; i++) unterminated.setByte(i, (byte) 'a');
      Addr bad = unterminated.addr(0L);
      expectRefuse("unterminated chdir path", () -> PosixCwdOps.chdir(bad));
    } finally { unterminated.close(); }
    expectRefuse("fchdir out-of-int32 fd", () -> PosixCwdOps.fchdir(0x1_0000_0000L));
    check(DeviceErrno.get() == 4242, "all refusals preserve errno");
    check(cwd().equals(orig), "refusals leave cwd unchanged");
  }
  private static void deleteTree(Path dir) throws IOException {
    try (var w = Files.walk(dir)) {
      w.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
    }
  }
}
