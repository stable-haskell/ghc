// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.concurrent.locks.LockSupport;

/**
 * {@link SafeIoOps#unlinkatSafe} checks (slot unlink58): safe ccall unlinkat
 * queues on the safe-io lane; a worker runs the genuine libc downcall. All
 * effects stay in one temp directory; completions assert on the posted
 * {@link MessageSafeIoComplete} (owner-apply lands it in {@code f.w[0]}).
 */
public final class SafeUnlink58Check {
  private SafeUnlink58Check() {}
  private static final int ENOENT = 2;
  private static int passed, failed;
  private static Path tmp;
  private static Scheduler s;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    tmp = Files.createTempDirectory("safeunlink58");
    s = new Scheduler(1);
    seg = new NativeSegment(4096);
    try {
      run("regression.safe-unlinkat-file", SafeUnlink58Check::regFile);
      run("positive.dirfd-relative", SafeUnlink58Check::dirfdRelative);
      run("positive.removedir", SafeUnlink58Check::removeDir);
      run("positive.static-path", SafeUnlink58Check::staticPath);
      run("negative.missing-enoent", SafeUnlink58Check::missing);
      run("negative.bad-flags-einval", SafeUnlink58Check::badFlags);
      run("negative.structural-faults", SafeUnlink58Check::structural);
      run("negative.unterminated-path", SafeUnlink58Check::unterminated);
    } finally {
      seg.close();
      s.shutdown();
      try (var w = Files.walk(tmp)) {
        w.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
      }
    }
    System.out.println("safeunlink58 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static boolean darwin() { return PosixLibcLookup.isDarwinOs(System.getProperty("os.name", "")); }
  private static long atFdcwd() { return darwin() ? -2L : -100L; }
  private static long atRemovedir() { return darwin() ? 0x80L : 0x200L; }
  private static Fiber parkable() {
    Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f;
  }
  private static Addr path(String p) {
    byte[] b = p.getBytes(StandardCharsets.UTF_8);
    req(b.length + 1 <= seg.byteSize(), "path over segment");
    for (int i = 0; i < b.length; i++) seg.setByte(i, b[i]);
    seg.setByte(b.length, (byte) 0);
    return seg.addr(0);
  }
  private static Path file(String n) throws Throwable {
    Path p = tmp.resolve(n); Files.write(p, new byte[] {1}); return p;
  }
  /** One queued call: BLOCK, park on lane, exact completion, lease released. */
  private static MessageSafeIoComplete call(long d, Addr p, long fl) {
    Fiber f = parkable();
    int rc = SafeIoOps.unlinkatSafe(f, d, p, fl);
    req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
    req(f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE, "not parked");
    long deadline = System.nanoTime() + 5_000_000_000L;
    MessageSafeIoComplete c = null;
    while (c == null) {
      synchronized (RtsLock.LOCK) {
        for (Message m : s.caps.get(0).inbox) if (m instanceof MessageSafeIoComplete x && x.target() == f) c = x;
      }
      if (c == null) {
        req(System.nanoTime() - deadline < 0L, "no completion in 5s");
        LockSupport.parkNanos(5_000_000L);
      }
    }
    req(c.token() == f.waitToken, "token mismatch");
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) { s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete); }
    req(NativeOpLease.leasedCount(seg) == 0, "path lease stuck");
    return c;
  }
  private static void regFile() throws Throwable {
    Path p = file("reg.txt");
    MessageSafeIoComplete c = call(atFdcwd(), path(p.toString()), 0L);
    req(c.result() == 0L && c.errno() == 0 && c.failureText() == null && !Files.exists(p), "c=" + c);
  }
  private static void dirfdRelative() throws Throwable {
    PosixFdOps.selectNativeProfile();
    int fd = PosixFdOps.open(path(tmp.toString()), 0L, 0L);
    req(fd >= 0, "open dir fd=" + fd);
    try {
      Path p = file("rel.txt");
      MessageSafeIoComplete c = call(fd, path("rel.txt"), 0L);
      req(c.result() == 0L && c.failureText() == null && !Files.exists(p), "c=" + c);
    } finally { PosixFdOps.close(fd); }
  }
  private static void removeDir() throws Throwable {
    Path d = Files.createDirectory(tmp.resolve("empty-dir"));
    MessageSafeIoComplete c = call(atFdcwd(), path(d.toString()), atRemovedir());
    req(c.result() == 0L && c.failureText() == null && !Files.exists(d), "c=" + c);
  }
  private static void staticPath() throws Throwable {
    Path p = file("static.txt");
    byte[] b = p.toString().getBytes(StandardCharsets.UTF_8);
    MessageSafeIoComplete c = call(atFdcwd(), Addr.staticBytes(b), 0L);
    req(c.result() == 0L && c.failureText() == null && !Files.exists(p), "c=" + c);
  }
  private static void missing() throws Throwable {
    MessageSafeIoComplete c = call(atFdcwd(), path(tmp.resolve("missing.txt").toString()), 0L);
    req(c.result() == -1L && c.errno() == ENOENT && c.failureText() == null, "c=" + c);
  }
  private static void badFlags() throws Throwable {
    Path p = file("keep.txt");
    MessageSafeIoComplete c = call(atFdcwd(), path(p.toString()), 0x1L);
    req(c.result() == -1L && c.errno() == DeviceErrno.EINVAL && c.failureText() == null && Files.exists(p), "c=" + c);
  }
  private static void structural() throws Throwable {
    Path p = file("struct.txt");
    Addr a = path(p.toString());
    Fiber f1 = parkable(), f2 = parkable();
    req(SafeIoOps.unlinkatSafe(f1, 1L << 40, a, 0L) == Abi.FAULT
        && f1.faultMessage().startsWith("REFUSED:"), "dirfd fault shape");
    req(SafeIoOps.unlinkatSafe(f2, atFdcwd(), Addr.pure(0L), 0L) == Abi.FAULT
        && f2.faultMessage().startsWith("REFUSED:"), "pure fault shape");
    req(SafeIoOps.unlinkatSafe(parkable(), atFdcwd(), null, 0L) == Abi.FAULT, "null path");
    boolean npe = false;
    try { SafeIoOps.unlinkatSafe(null, atFdcwd(), a, 0L); }
    catch (NullPointerException e) { npe = true; }
    req(npe, "null fiber did not throw");
    req(f1.state != FiberState.BLOCKED && f2.state != FiberState.BLOCKED, "fault parked");
    req(Files.exists(p), "file removed on structural fault");
    req(NativeOpLease.leasedCount(seg) == 0, "lease leaked on fault path");
  }
  private static void unterminated() throws Throwable {
    Path p = file("unterminated.txt");
    for (int i = 0; i < seg.byteSize(); i++) seg.setByte(i, (byte) 'x');
    MessageSafeIoComplete c = call(atFdcwd(), seg.addr(0), 0L);
    req(c.result() == -1L && c.failureText() != null && Files.exists(p)
        && c.failureText().startsWith("SafeIoOps: worker unlinkat failed:"), "c=" + c);
  }
}
