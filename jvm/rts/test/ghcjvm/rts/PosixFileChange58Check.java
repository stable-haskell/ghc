// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.BasicFileAttributes;
import java.nio.file.attribute.FileTime;
import java.time.Instant;
/** Temp-only PosixFileChangeOps triad (times58): regression utimes/futimes/
 * truncate were unsupported; positive explicit+null times, fd form, shrink/
 * extend, errno preserved on success; negative short/unterminated/pure spans
 * refuse before any call, bad fd and negative length return -1 with errno. */
public final class PosixFileChange58Check {
  private PosixFileChange58Check() {}
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static void expectRefuse(String msg, Runnable body) {
    try {
      body.run();
    } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"), msg + ": REFUSED expected");
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal, call succeeded");
  }
  private static final class PathSeg implements AutoCloseable {
    final NativeSegment seg;
    final Addr addr;
    PathSeg(String text, boolean terminate) {
      byte[] bytes = text.getBytes(StandardCharsets.UTF_8);
      seg = new NativeSegment(bytes.length + 1L);
      for (int i = 0; i < bytes.length; i++) seg.setByte(i, bytes[i]);
      seg.setByte(bytes.length, terminate ? (byte) 0 : (byte) 'x');
      addr = seg.addr(0L);
    }
    @Override public void close() { seg.close(); }
  }
  private static NativeSegment timesSeg(long atimeSec, long mtimeSec) {
    NativeSegment seg = new NativeSegment(32L);
    seg.setLong(0L, atimeSec);
    seg.setLong(8L, 0L);
    seg.setLong(16L, mtimeSec);
    seg.setLong(24L, 0L);
    return seg;
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    check(PosixFileChangeOps.allBound(), "all three libc symbols bound");
    Path dir = Files.createTempDirectory("filechange58");
    Path file = dir.resolve("f.txt");
    try {
      Files.write(file, new byte[16]);
      run(file);
      System.out.println("PosixFileChange58Check: PASS (regression + positive + negative)");
    } finally {
      Files.deleteIfExists(file);
      Files.deleteIfExists(dir.resolve("missing.txt"));
      Files.deleteIfExists(dir);
    }
  }
  private static void run(Path file) throws IOException {
    String path = file.toString();
    long atimeSec = 1000000000L;
    long mtimeSec = 1200000000L;
    // Positive/regression: utimes explicit timeval[2] actually stamps.
    try (PathSeg p = new PathSeg(path, true); NativeSegment t = timesSeg(atimeSec, mtimeSec)) {
      DeviceErrno.set(4242);
      check(PosixFileChangeOps.utimes(p.addr, t.addr(0L)) == 0, "utimes explicit rc");
      check(DeviceErrno.get() == 4242, "utimes success preserves errno");
      BasicFileAttributes a = Files.readAttributes(file, BasicFileAttributes.class);
      check(a.lastModifiedTime().equals(FileTime.from(Instant.ofEpochSecond(mtimeSec))), "utimes mtime stamped");
      check(a.lastAccessTime().equals(FileTime.from(Instant.ofEpochSecond(atimeSec))), "utimes atime stamped");
    }
    // Negative: short times span refuses before any call; bytes+errno untouched.
    try (PathSeg p = new PathSeg(path, true); NativeSegment t = new NativeSegment(16L)) {
      t.setLong(16L - 8L, 42L);
      DeviceErrno.set(4242);
      expectRefuse("short times span", () -> PosixFileChangeOps.utimes(p.addr, t.addr(0L)));
      check(DeviceErrno.get() == 4242, "refused utimes leaves errno");
      check(Files.readAttributes(file, BasicFileAttributes.class).lastModifiedTime()
          .equals(FileTime.from(Instant.ofEpochSecond(mtimeSec))), "refused utimes leaves mtime");
    }
    // Positive: null times crosses as C NULL (both now), via nullAddr and Java null.
    try (PathSeg p = new PathSeg(path, true)) {
      DeviceErrno.set(4242);
      check(PosixFileChangeOps.utimes(p.addr, Addr.nullAddr()) == 0, "utimes nullAddr rc");
      check(DeviceErrno.get() == 4242, "utimes NULL success preserves errno");
      long mtime = Files.readAttributes(file, BasicFileAttributes.class).lastModifiedTime().toMillis();
      check(Math.abs(mtime - System.currentTimeMillis()) < 60000L, "utimes NULL stamps now");
      check(PosixFileChangeOps.utimes(p.addr, null) == 0, "utimes Java-null times rc");
    }
    // Negative: unterminated and pure paths refuse; missing file is C -1+errno.
    try (PathSeg p = new PathSeg(path, false); NativeSegment t = timesSeg(atimeSec, mtimeSec)) {
      expectRefuse("unterminated utimes path", () -> PosixFileChangeOps.utimes(p.addr, t.addr(0L)));
    }
    expectRefuse("pure utimes path",
        () -> PosixFileChangeOps.utimes(Addr.pure(0L), Addr.nullAddr()));
    try (PathSeg p = new PathSeg(file.getParent().resolve("missing.txt").toString(), true)) {
      DeviceErrno.set(4242);
      check(PosixFileChangeOps.utimes(p.addr, Addr.nullAddr()) == -1, "utimes missing rc -1");
      check(DeviceErrno.get() == 2 /* ENOENT on both profiles */, "utimes missing errno ENOENT");
    }
    // Positive/regression: futimes on a real fd; null times; then close.
    int fd;
    try (PathSeg p = new PathSeg(path, true)) {
      fd = PosixFdOps.open(p.addr, PosixFdOps.oRdwr(), 0L);
      check(fd >= 0, "open temp fd");
    }
    try (NativeSegment t = timesSeg(atimeSec + 7L, mtimeSec + 9L)) {
      DeviceErrno.set(4242);
      check(PosixFileChangeOps.futimes(fd, t.addr(0L)) == 0, "futimes explicit rc");
      check(DeviceErrno.get() == 4242, "futimes success preserves errno");
      BasicFileAttributes a = Files.readAttributes(file, BasicFileAttributes.class);
      check(a.lastModifiedTime().equals(FileTime.from(Instant.ofEpochSecond(mtimeSec + 9L))), "futimes mtime stamped");
      check(PosixFileChangeOps.futimes(fd, null) == 0, "futimes null times rc");
    }
    // Negative: out-of-lane fd refuses; bad fd is C -1+EBADF (errno, not refusal).
    expectRefuse("futimes fd outside int32", () -> PosixFileChangeOps.futimes(0x100000000L, null));
    DeviceErrno.set(4242);
    check(PosixFileChangeOps.futimes(999999L, null) == -1, "futimes bad fd rc -1");
    check(DeviceErrno.get() == DeviceErrno.EBADF, "futimes bad fd errno EBADF");
    check(PosixFdOps.close(fd) == 0, "close temp fd");
    // Positive/regression: truncate shrinks, extends with zeros, to zero.
    try (PathSeg p = new PathSeg(path, true)) {
      DeviceErrno.set(4242);
      check(PosixFileChangeOps.truncate(p.addr, 4L) == 0, "truncate shrink rc");
      check(DeviceErrno.get() == 4242, "truncate success preserves errno");
      check(Files.size(file) == 4L, "truncate shrank to 4");
      check(PosixFileChangeOps.truncate(p.addr, 64L) == 0, "truncate extend rc");
      check(Files.size(file) == 64L, "truncate extended to 64");
      check(Files.readAllBytes(file)[63] == 0, "truncate extension zero-filled");
      check(PosixFileChangeOps.truncate(p.addr, 0L) == 0 && Files.size(file) == 0L, "truncate to zero");
    }
    // Negative: negative length is kernel -1+EINVAL; missing file -1+ENOENT.
    try (PathSeg p = new PathSeg(path, true)) {
      DeviceErrno.set(4242);
      check(PosixFileChangeOps.truncate(p.addr, -1L) == -1, "truncate negative rc -1");
      check(DeviceErrno.get() == DeviceErrno.EINVAL, "truncate negative errno EINVAL");
    }
    try (PathSeg p = new PathSeg(file.getParent().resolve("missing.txt").toString(), true)) {
      check(PosixFileChangeOps.truncate(p.addr, 1L) == -1, "truncate missing rc -1");
      check(DeviceErrno.get() == 2 /* ENOENT on both profiles */, "truncate missing errno ENOENT");
    }
    expectRefuse("pure truncate path", () -> PosixFileChangeOps.truncate(Addr.pure(0L), 0L));
  }
}
