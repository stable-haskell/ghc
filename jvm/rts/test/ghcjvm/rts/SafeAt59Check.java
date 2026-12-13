// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.concurrent.locks.LockSupport;
/** SafeIoOps fstatat/fchmodat/utimensat checks (slot atsafe59): safe *at calls queue on the safe-io lane; a worker runs the genuine libc downcall via PosixAtOps. All effects stay in one temp directory. */
public final class SafeAt59Check {
  private SafeAt59Check() {}
  private static final int ENOENT = 2;
  private static final long SO = 1024L, TO = 2048L;
  private static int passed, failed;
  private static Path tmp;
  private static Scheduler s;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    tmp = Files.createTempDirectory("safeat59");
    s = new Scheduler(1);
    seg = new NativeSegment(4096);
    try {
      run("regression.fstatat-size", SafeAt59Check::fstatatSize);
      run("positive.fchmodat-mode", SafeAt59Check::fchmodatMode);
      run("positive.utimensat-times", SafeAt59Check::utimensatTimes);
      run("positive.utimensat-null-now", SafeAt59Check::utimensatNull);
      run("positive.dirfd-relative-fstatat", SafeAt59Check::dirfdRelative);
      run("negative.missing-enoent", SafeAt59Check::missing);
      run("negative.bad-flags-einval", SafeAt59Check::badFlags);
      run("negative.structural-faults", SafeAt59Check::structural);
      run("negative.unterminated-path", SafeAt59Check::unterminated);
    } finally {
      seg.close(); s.shutdown();
      try (var w = Files.walk(tmp)) { w.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete()); }
    }
    System.out.println("safeat59 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static long atFdcwd() { return PosixLibcLookup.isDarwinOs(System.getProperty("os.name", "")) ? -2L : -100L; }
  private static Fiber parkable() { Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f; }
  private static Addr path(String p) {
    byte[] b = p.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < b.length; i++) seg.setByte(i, b[i]);
    seg.setByte(b.length, (byte) 0);
    return seg.addr(0);
  }
  private static Addr statBuf() { for (long i = SO; i < SO + 256L; i++) seg.setByte(i, (byte) 0); return seg.addr(SO); }
  private static Path file(String n, byte[] b) throws Throwable { Path p = tmp.resolve(n); Files.write(p, b); return p; }
  private static long statSize() { return seg.getLong(SO + PosixTermOps.stSizeOff()); }
  private static int posixMode(Path p) throws Throwable { return (Integer) Files.getAttribute(p, "unix:mode"); }
  private static MessageSafeIoComplete await(Fiber f) {
    long deadline = System.nanoTime() + 5_000_000_000L;
    MessageSafeIoComplete c = null;
    while (c == null) {
      synchronized (RtsLock.LOCK) {
        for (Message m : s.caps.get(0).inbox) if (m instanceof MessageSafeIoComplete x && x.target() == f) c = x;
      }
      if (c == null) { req(System.nanoTime() - deadline < 0L, "no completion in 5s"); LockSupport.parkNanos(5_000_000L); }
    }
    req(c.token() == f.waitToken, "token mismatch");
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) { s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete); }
    req(NativeOpLease.leasedCount(seg) == 0, "lease stuck");
    return c;
  }
  private static void queued(int rc, Fiber f) { req(rc == Abi.BLOCK && f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE, "rc=" + rc + " fault=" + f.faultMessage()); }
  private static void fstatatSize() throws Throwable {
    Path p = file("reg.txt", new byte[] {1, 2, 3, 4, 5});
    Fiber f = parkable();
    queued(SafeIoOps.fstatatSafe(f, atFdcwd(), path(p.toString()), statBuf(), 0L), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == 0L && c.errno() == 0 && c.failureText() == null && statSize() == 5L, "c=" + c + " size=" + statSize());
  }
  private static void fchmodatMode() throws Throwable {
    Path p = file("mode.txt", new byte[] {1});
    Fiber f = parkable();
    queued(SafeIoOps.fchmodatSafe(f, atFdcwd(), path(p.toString()), 0600L, 0L), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == 0L && c.failureText() == null && (posixMode(p) & 0777) == 0600, "c=" + c);
  }
  private static void utimensatTimes() throws Throwable {
    Path p = file("times.txt", new byte[] {1});
    long sec = 1_000_000_000L;
    seg.setLong(TO, sec); seg.setLong(TO + 8L, 0L); seg.setLong(TO + 16L, sec); seg.setLong(TO + 24L, 0L);
    Fiber f = parkable();
    queued(SafeIoOps.utimensatSafe(f, atFdcwd(), path(p.toString()), seg.addr(TO), 0L), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == 0L && c.failureText() == null && Files.getLastModifiedTime(p).toMillis() == sec * 1000L, "c=" + c);
  }
  private static void utimensatNull() throws Throwable {
    Path p = file("now.txt", new byte[] {1});
    Fiber f = parkable();
    queued(SafeIoOps.utimensatSafe(f, atFdcwd(), path(p.toString()), Addr.nullAddr(), 0L), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == 0L && c.errno() == 0 && c.failureText() == null, "c=" + c);
  }
  private static void dirfdRelative() throws Throwable {
    PosixFdOps.selectNativeProfile();
    int fd = PosixFdOps.open(path(tmp.toString()), 0L, 0L);
    req(fd >= 0, "open dir fd=" + fd);
    try {
      file("rel.txt", new byte[] {1, 2, 3});
      Fiber f = parkable();
      queued(SafeIoOps.fstatatSafe(f, fd, path("rel.txt"), statBuf(), 0L), f);
      MessageSafeIoComplete c = await(f);
      req(c.result() == 0L && c.failureText() == null && statSize() == 3L, "c=" + c);
    } finally { PosixFdOps.close(fd); }
  }
  private static void missing() throws Throwable {
    Fiber f = parkable();
    queued(SafeIoOps.fstatatSafe(f, atFdcwd(), path(tmp.resolve("missing.txt").toString()), statBuf(), 0L), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == -1L && c.errno() == ENOENT && c.failureText() == null, "c=" + c);
  }
  private static void badFlags() throws Throwable {
    Path p = file("keep.txt", new byte[] {1});
    int before = posixMode(p);
    Fiber f = parkable();
    queued(SafeIoOps.fchmodatSafe(f, atFdcwd(), path(p.toString()), 0600L, 0x1L), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == -1L && c.errno() == DeviceErrno.EINVAL && c.failureText() == null && posixMode(p) == before, "c=" + c);
  }
  private static void structural() {
    Fiber f1 = parkable(), f2 = parkable(), f3 = parkable();
    req(SafeIoOps.fstatatSafe(f1, atFdcwd(), path(tmp.toString()), null, 0L) == Abi.FAULT && f1.faultMessage().startsWith("REFUSED:"), "null stat");
    req(SafeIoOps.fstatatSafe(f2, atFdcwd(), path(tmp.toString()), seg.addr(4088L), 0L) == Abi.FAULT && f2.faultMessage().startsWith("REFUSED:"), "short stat");
    req(SafeIoOps.utimensatSafe(f3, atFdcwd(), path(tmp.toString()), seg.addr(4080L), 0L) == Abi.FAULT, "short times");
    boolean npe = false;
    try { SafeIoOps.fchmodatSafe(null, atFdcwd(), seg.addr(SO), 0600L, 0L); } catch (NullPointerException e) { npe = true; }
    req(npe && f1.state != FiberState.BLOCKED && f2.state != FiberState.BLOCKED && f3.state != FiberState.BLOCKED, "fault shape");
    req(NativeOpLease.leasedCount(seg) == 0, "lease leaked on fault path");
  }
  private static void unterminated() throws Throwable {
    Path p = file("unterminated.txt", new byte[] {1});
    for (int i = 0; i < seg.byteSize(); i++) seg.setByte(i, (byte) 'x');
    Fiber f = parkable();
    queued(SafeIoOps.fchmodatSafe(f, atFdcwd(), seg.addr(0), 0600L, 0L), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == -1L && Files.exists(p) && c.failureText() != null && c.failureText().startsWith("SafeIoOps: worker fchmodat failed:"), "c=" + c);
  }
}
