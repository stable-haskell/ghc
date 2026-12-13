// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.util.Comparator;

/**
 * {@link PosixFileChangeOps#futimens} checks (slot atsync60): the
 * hi-res fd timestamp leg behind {@code setFdTimesHiRes}. All effects
 * stay in one temp directory.
 *
 * <p>Regression: no {@code futimens} leg existed. Positive: explicit
 * {@code timespec[2]} stamps land, NULL stamps both to now. Negative:
 * bad fd publishes EBADF; out-of-int32 fd and short times spans refuse
 * before any downcall with errno untouched.
 */
public final class FutimensAtsync60Check {
  private FutimensAtsync60Check() {}
  private static int passed, failed;
  private static Path tmp;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    tmp = Files.createTempDirectory("futimens60");
    seg = new NativeSegment(4096);
    try {
      PosixFdOps.selectNativeProfile();
      run("regression.explicit-timespec", FutimensAtsync60Check::explicit);
      run("positive.null-times-now", FutimensAtsync60Check::nullTimes);
      run("negative.bad-fd-ebadf", FutimensAtsync60Check::badFd);
      run("negative.fd-outside-int32", FutimensAtsync60Check::fdLane);
      run("negative.short-timespan", FutimensAtsync60Check::shortSpan);
    } finally {
      seg.close();
      try (var w = Files.walk(tmp)) {
        w.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
      }
    }
    System.out.println("futimens60 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Addr path(String p) {
    byte[] b = p.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < b.length; i++) seg.setByte(i, b[i]);
    seg.setByte(b.length, (byte) 0);
    return seg.addr(0);
  }
  private static Addr times(long aSec, long aNsec, long mSec, long mNsec) {
    seg.setLong(1024, aSec); seg.setLong(1032, aNsec);
    seg.setLong(1040, mSec); seg.setLong(1048, mNsec);
    return seg.addr(1024);
  }
  private static int open(Path p) {
    int fd = PosixFdOps.open(path(p.toString()), 2L, 0L); // O_RDWR
    req(fd >= 0, "open fd=" + fd + " errno=" + DeviceErrno.get());
    return fd;
  }
  private static void explicit() throws Throwable {
    Path p = tmp.resolve("stamp.txt");
    Files.write(p, new byte[] {1});
    int fd = open(p);
    try {
      DeviceErrno.set(4242);
      int rc = PosixFileChangeOps.futimens(fd, times(1_000_000_000L, 123_000_000L,
          1_100_000_000L, 456_000_000L));
      req(rc == 0, "rc=" + rc + " errno=" + DeviceErrno.get());
      req(DeviceErrno.get() == 4242, "success preserves errno");
    } finally { PosixFdOps.close(fd); }
    FileTime mt = Files.getLastModifiedTime(p);
    req(mt.toInstant().getEpochSecond() == 1_100_000_000L, "mtime=" + mt);
  }
  private static void nullTimes() throws Throwable {
    Path p = tmp.resolve("now.txt");
    Files.write(p, new byte[] {1});
    Files.setLastModifiedTime(p, FileTime.fromMillis(1_000_000_000L * 1000L));
    int fd = open(p);
    try {
      int rc = PosixFileChangeOps.futimens(fd, Addr.nullAddr());
      req(rc == 0, "rc=" + rc + " errno=" + DeviceErrno.get());
    } finally { PosixFdOps.close(fd); }
    req(Files.getLastModifiedTime(p).toMillis() > 1_000_000_000L * 1000L,
        "mtime not bumped to now");
  }
  private static void badFd() throws Throwable {
    int rc = PosixFileChangeOps.futimens(-1L, times(1L, 0L, 1L, 0L));
    req(rc == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + rc + " errno=" + DeviceErrno.get());
  }
  private static void fdLane() throws Throwable {
    DeviceErrno.set(4242);
    try {
      PosixFileChangeOps.futimens(1L << 40, times(1L, 0L, 1L, 0L));
      req(false, "out-of-int32 fd accepted");
    } catch (IllegalStateException e) {
      req(e.getMessage() != null && e.getMessage().contains("outside the int32 lane"),
          "msg=" + e.getMessage());
    }
    req(DeviceErrno.get() == 4242, "errno touched");
  }
  private static void shortSpan() throws Throwable {
    Path p = tmp.resolve("short.txt");
    Files.write(p, new byte[] {1});
    int fd = open(p);
    try {
      DeviceErrno.set(4242);
      try {
        PosixFileChangeOps.futimens(fd, seg.addr(seg.byteSize() - 8));
        req(false, "short timespan accepted");
      } catch (IllegalStateException e) {
        req(DeviceErrno.get() == 4242, "errno touched");
      }
    } finally { PosixFdOps.close(fd); }
  }
}
