// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.Comparator;
/** Temp-only PosixAtOps triad (atops59): regression missing-path -1/ENOENT;
 * positive fstatat/fchmodat/utimensat on a temp directory tree (NIO is the
 * independent oracle for mode/mtime); negative bad flags and malformed
 * path/stat/dirfd inputs fail closed with errno untouched. */
public final class PosixAt59Check {
  private PosixAt59Check() {}
  private static final long AT_FDCWD = -100L;
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static void expectRefuse(String msg, Runnable body) {
    try {
      body.run();
    } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"),
          msg + ": REFUSED expected");
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal, call succeeded");
  }
  /** NUL-terminated guest path segment. */
  private static final class Seg implements AutoCloseable {
    final NativeSegment seg;
    final Addr addr;
    Seg(String text) {
      this(text, true);
    }
    Seg(String text, boolean nul) {
      byte[] b = text.getBytes(StandardCharsets.UTF_8);
      seg = new NativeSegment(b.length + (nul ? 1L : 0L));
      for (int i = 0; i < b.length; i++) seg.setByte(i, b[i]);
      if (nul) seg.setByte(b.length, (byte) 0);
      addr = seg.addr(0L);
    }
    @Override public void close() { seg.close(); }
  }
  private static long modeOf(NativeSegment seg) {
    int off = PosixTermOps.stModeOff();
    return PosixTermOps.stModeWidth() == 2 ? seg.getShort(off) & 0xffffL : seg.getInt(off);
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    Path dir = Files.createTempDirectory("posixat59");
    try {
      Files.createDirectory(dir.resolve("sub"));
      Files.createFile(dir.resolve("sub/file.txt"));
      runTriad(dir);
      System.out.println("PosixAt59Check: PASS (regression + positive + negative)");
    } finally {
      deleteTree(dir);
    }
  }
  private static void runTriad(Path dir) throws Exception {
    int dirfd;
    try (Seg p = new Seg(dir.toString())) {
      dirfd = PosixFdOps.open(p.addr, 0L, 0L);
      check(dirfd >= 0, "open temp dir fd=" + dirfd);
    }
    NativeSegment stat = new NativeSegment(PosixTermOps.statStructSize());
    try {
      try (Seg sub = new Seg("sub"); Seg file = new Seg("sub/file.txt");
          Seg missing = new Seg("missing-xyz"); Seg abs = new Seg(dir.toString())) {
        // Positive: fstatat by dirfd+relative, AT_FDCWD+absolute; dir/reg types.
        DeviceErrno.set(4242);
        check(PosixAtOps.fstatat(dirfd, sub.addr, stat.addr(0L), 0L) == 0, "fstatat sub rc0");
        check(DeviceErrno.get() == 4242, "successful fstatat preserves errno");
        check(PosixStatFieldsOps.sIsDir(modeOf(stat)) == 1, "fstatat sub is a directory");
        check(PosixAtOps.fstatat(AT_FDCWD, abs.addr, stat.addr(0L), 0L) == 0, "fstatat AT_FDCWD rc0");
        check(PosixStatFieldsOps.sIsDir(modeOf(stat)) == 1, "fstatat AT_FDCWD is a directory");
        check(PosixAtOps.fstatat(dirfd, file.addr, stat.addr(0L), 0L) == 0, "fstatat file rc0");
        check(PosixStatFieldsOps.sIsReg(modeOf(stat)) == 1, "fstatat file is regular");
        // Positive: fchmodat 0700 on sub, NIO oracle agrees; restore 0755.
        check(PosixAtOps.fchmodat(dirfd, sub.addr, 0700L, 0L) == 0, "fchmodat sub rc0");
        check(PosixFilePermissions.toString(Files.getPosixFilePermissions(dir.resolve("sub")))
            .equals("rwx------"), "fchmodat set exactly 0700");
        check(PosixAtOps.fchmodat(dirfd, sub.addr, 0755L, 0L) == 0, "fchmodat restore rc0");
        // Positive: utimensat delegation — NULL times (now), then epoch timespec pair.
        check(PosixAtOps.utimensat(dirfd, file.addr, null, 0L) == 0, "utimensat null-times rc0");
        NativeSegment times = new NativeSegment(32L);
        try {
          check(PosixAtOps.utimensat(AT_FDCWD, abs.addr, times.addr(0L), 0L) == 0,
              "utimensat epoch-times rc0");
          check(Files.getLastModifiedTime(dir).toMillis() == 0L, "utimensat set epoch mtime");
        } finally {
          times.close();
        }
        // Regression: missing relative path answers -1 + ENOENT on both new legs.
        check(PosixAtOps.fstatat(dirfd, missing.addr, stat.addr(0L), 0L) == -1,
            "fstatat missing rc-1");
        check(DeviceErrno.get() == 2, "fstatat missing publishes ENOENT, got " + DeviceErrno.get());
        check(PosixAtOps.fchmodat(dirfd, missing.addr, 0600L, 0L) == -1, "fchmodat missing rc-1");
        check(DeviceErrno.get() == 2, "fchmodat missing publishes ENOENT");
        // Negative: unadmitted flag bit -> EINVAL/-1 before any syscall
        // (a missing path still answers EINVAL, never ENOENT).
        check(PosixAtOps.fstatat(dirfd, missing.addr, stat.addr(0L), 1L << 20) == -1,
            "fstatat bad-flag rc-1");
        check(DeviceErrno.get() == DeviceErrno.EINVAL, "fstatat bad flag publishes EINVAL");
        check(PosixAtOps.fchmodat(dirfd, missing.addr, 0600L, 1L << 20) == -1,
            "fchmodat bad-flag rc-1");
        check(DeviceErrno.get() == DeviceErrno.EINVAL, "fchmodat bad flag publishes EINVAL");
      }
      // Negative: malformed inputs refuse loudly, errno untouched, no syscall.
      DeviceErrno.set(4242);
      expectRefuse("fstatat null path", () -> PosixAtOps.fstatat(dirfd, null, stat.addr(0L), 0L));
      try (Seg ok = new Seg("sub")) {
        expectRefuse("fstatat null stat", () -> PosixAtOps.fstatat(dirfd, ok.addr, null, 0L));
        expectRefuse("fstatat nonnative stat",
            () -> PosixAtOps.fstatat(dirfd, ok.addr, Addr.nullAddr(), 0L));
        expectRefuse("fstatat out-of-int32 dirfd",
            () -> PosixAtOps.fstatat(0x1_0000_0000L, ok.addr, stat.addr(0L), 0L));
        expectRefuse("fchmodat out-of-int32 mode",
            () -> PosixAtOps.fchmodat(dirfd, ok.addr, 0x1_0000_0000L, 0L));
        NativeSegment shortStat = new NativeSegment(8L);
        try {
          expectRefuse("fstatat short stat buffer",
              () -> PosixAtOps.fstatat(dirfd, ok.addr, shortStat.addr(0L), 0L));
        } finally {
          shortStat.close();
        }
      }
      try (Seg bad = new Seg("sub", false)) {
        expectRefuse("fstatat unterminated path",
            () -> PosixAtOps.fstatat(dirfd, bad.addr, stat.addr(0L), 0L));
      }
      check(DeviceErrno.get() == 4242, "all refusals preserve errno");
    } finally {
      stat.close();
      check(PosixFdOps.close(dirfd) == 0, "close dirfd rc0");
    }
  }
  private static void deleteTree(Path dir) throws IOException {
    if (dir == null || !Files.exists(dir)) return;
    try (var walk = Files.walk(dir)) {
      walk.sorted(Comparator.reverseOrder()).forEach(p -> {
        try { Files.deleteIfExists(p); }
        catch (IOException e) { throw new IllegalStateException("cleanup failed", e); }
      });
    }
  }
}
