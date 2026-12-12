// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
/** Temp-only PosixDirOps triad (dirrt57): regression stale/double-close refusals;
 * positive real opendir/fdopendir navigation + balance; negative fabricated,
 * drifted, tampered, unterminated, and missing-path inputs fail closed. */
public final class PosixDir57Check {
  private PosixDir57Check() {}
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
  /** NUL-terminated path segment handed to opendir/open. */
  private static final class PathSeg implements AutoCloseable {
    final NativeSegment seg;
    final Addr addr;
    PathSeg(String text) {
      byte[] bytes = text.getBytes(StandardCharsets.UTF_8);
      seg = new NativeSegment(bytes.length + 1L);
      for (int i = 0; i < bytes.length; i++) {
        seg.setByte(i, bytes[i]);
      }
      seg.setByte(bytes.length, (byte) 0);
      addr = seg.addr(0L);
    }
    @Override public void close() { seg.close(); }
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    Path dir = Files.createTempDirectory("posixdir57");
    try {
      Files.createFile(dir.resolve("entry.txt"));
      Files.createDirectory(dir.resolve("sub"));
      runTriad(dir);
      System.out.println("PosixDir57Check: PASS (regression + positive + negative)");
    } finally {
      deleteTree(dir);
    }
  }
  private static void runTriad(Path dir) {
    String path = dir.toString();
    check(PosixDirOps.liveStreamCountForTest() == 0, "no live streams at start");
    // ---- Positive: actual opendir I/O, navigation round-trip, balance.
    Addr d;
    NativeSegment env;
    long bits;
    long pos;
    try (PathSeg p = new PathSeg(path)) {
      DeviceErrno.set(4242);
      d = PosixDirOps.opendir(p.addr);
      check(d != Addr.nullAddr() && d.profile() == Addr.Profile.NATIVE && d.token == 0L, "opendir token-0 handle");
      check(DeviceErrno.get() == 4242, "successful opendir preserves errno");
      check(PosixDirOps.liveStreamCountForTest() == 1, "one live stream after opendir");
      env = (NativeSegment) d.owner;
      bits = env.getLong(0L);
      pos = PosixDirOps.telldir(d);
      check(DeviceErrno.get() == 4242, "successful telldir preserves errno");
      PosixDirOps.seekdir(d, pos);
      check(PosixDirOps.telldir(d) == pos, "seekdir(telldir) round-trips");
      PosixDirOps.rewinddir(d);
      // A directory cookie is opaque. Darwin replaces the cookie for
      // the initial position after rewinddir. Use the current one.
      pos = PosixDirOps.telldir(d);
      check(pos != -1, "telldir after rewind");
      PosixDirOps.seekdir(d, pos);
      check(PosixDirOps.telldir(d) == pos, "rewinddir then seekdir(telldir) round-trips");
    }
    // Negative: tampered bits refuse; restored bits work again.
    env.setLong(0L, 0L);
    expectRefuse("tampered envelope telldir", () -> PosixDirOps.telldir(d));
    env.setLong(0L, bits);
    check(PosixDirOps.telldir(d) == pos, "restored envelope telldir works");
    expectRefuse("token-drift telldir", () -> PosixDirOps.telldir(env.addr(4L)));
    // ---- Regression: closedir consumes exactly once; every stale use refuses.
    check(PosixDirOps.closedir(d) == 0, "closedir returns 0");
    check(env.isClosed(), "closedir closes the envelope exactly once");
    check(PosixDirOps.liveStreamCountForTest() == 0, "no live streams after closedir");
    expectRefuse("double closedir", () -> PosixDirOps.closedir(d));
    expectRefuse("stale telldir after close", () -> PosixDirOps.telldir(d));
    expectRefuse("stale seekdir after close", () -> PosixDirOps.seekdir(d, 0L));
    expectRefuse("stale rewinddir after close", () -> PosixDirOps.rewinddir(d));
    // ---- Positive: fdopendir takes ownership; closedir closes the fd.
    try (PathSeg p = new PathSeg(path)) {
      int fd = PosixFdOps.open(p.addr, 0L, 0L);
      check(fd >= 0, "open of the directory succeeds, fd=" + fd);
      Addr fdStream = PosixDirOps.fdopendir(fd);
      check(fdStream.profile() == Addr.Profile.NATIVE, "fdopendir returns a native handle");
      check(PosixDirOps.liveStreamCountForTest() == 1, "one live stream after fdopendir");
      long fpos = PosixDirOps.telldir(fdStream);
      PosixDirOps.seekdir(fdStream, fpos);
      check(PosixDirOps.telldir(fdStream) == fpos, "fdopendir stream seek/tell round-trips");
      check(PosixDirOps.closedir(fdStream) == 0, "fdopendir stream closedir returns 0");
      check(PosixDirOps.liveStreamCountForTest() == 0, "no live streams after fd closedir");
    }
    // ---- Negative: missing path publishes ENOENT and returns null.
    try (PathSeg p = new PathSeg(path + "/missing-xyz")) {
      Addr missing = PosixDirOps.opendir(p.addr);
      check(missing == Addr.nullAddr(), "opendir of a missing path returns nullAddr");
      check(DeviceErrno.get() == 2, "opendir missing path publishes ENOENT");
      check(PosixDirOps.liveStreamCountForTest() == 0, "failed opendir registers nothing");
    }
    // ---- Negative: malformed inputs refuse with errno untouched.
    DeviceErrno.set(4242);
    expectRefuse("opendir null path", () -> PosixDirOps.opendir(null));
    check(DeviceErrno.get() == 4242, "refused opendir preserves errno");
    expectRefuse("telldir null handle", () -> PosixDirOps.telldir(null));
    NativeSegment fabricated = new NativeSegment(8L);
    try {
      expectRefuse("fabricated handle telldir", () -> PosixDirOps.telldir(fabricated.addr(0L)));
    } finally {
      fabricated.close();
    }
    NativeSegment unterminated = new NativeSegment(3L);
    try {
      for (int i = 0; i < 3; i++) unterminated.setByte(i, (byte) 'a');
      expectRefuse("unterminated opendir path", () -> PosixDirOps.opendir(unterminated.addr(0L)));
    } finally {
      unterminated.close();
    }
    check(DeviceErrno.get() == 4242, "all refusals preserve errno");
    // ---- Negative: bad fdopendir lanes fail at the right layer.
    Addr badFd = PosixDirOps.fdopendir(-1L);
    check(badFd == Addr.nullAddr(), "fdopendir(-1) returns nullAddr");
    check(DeviceErrno.get() == 9, "fdopendir(-1) publishes EBADF, got " + DeviceErrno.get());
    expectRefuse("fdopendir out-of-int32 fd", () -> PosixDirOps.fdopendir(0x1_0000_0000L));
    check(PosixDirOps.liveStreamCountForTest() == 0, "no live streams at end");
  }
  private static void deleteTree(Path dir) throws IOException {
    if (dir == null || !Files.exists(dir)) return;
    try (var walk = Files.walk(dir)) {
      walk.sorted(Comparator.reverseOrder()).forEach(p -> {
        try {
          Files.deleteIfExists(p);
        } catch (IOException e) {
          throw new IllegalStateException("cleanup failed for " + p, e);
        }
      });
    }
  }
}
