// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.concurrent.locks.LockSupport;
/**
 * {@link SafeIoOps#fsyncSafe}/{@link SafeIoOps#tcdrainSafe} checks (slot
 * drain60): capi-safe fsync/tcdrain queue on the safe-io lane; workers run
 * {@link PosixFdOps#fsync}/{@link PosixTerminalControlOps#tcdrain}. Effects
 * stay in one temp directory plus one disposable pty pair.
 */
public final class SafeDrain60Check {
  private SafeDrain60Check() {}
  private static int passed, failed;
  private static Path tmp;
  private static Scheduler s;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  private interface FdFn { int apply(Fiber f, long fd); }

  public static void main(String[] args) throws Throwable {
    tmp = Files.createTempDirectory("safedrain60");
    s = new Scheduler(1);
    seg = new NativeSegment(4096);
    try {
      run("regression.fsync-tempfile", SafeDrain60Check::regFsync);
      run("positive.fsync-after-write", SafeDrain60Check::fsyncAfterWrite);
      run("positive.tcdrain-pty", SafeDrain60Check::tcdrainPty);
      run("negative.invalid-fds-ebadf", SafeDrain60Check::invalidFds);
      run("negative.tcdrain-regular-enotty", SafeDrain60Check::tcdrainRegular);
      run("negative.structural-faults", SafeDrain60Check::structural);
    } finally {
      seg.close(); s.shutdown();
      try (var w = Files.walk(tmp)) {
        w.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
      }
    }
    System.out.println("safedrain60 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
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
  private static int openTmp(String name) throws Throwable {
    Path p = tmp.resolve(name);
    Files.write(p, new byte[] {1});
    int fd = PosixFdOps.open(path(p.toString()), 2L, 0L); // O_RDWR both profiles
    req(fd >= 0, "open fd=" + fd + " errno=" + DeviceErrno.get());
    return fd;
  }
  /** One queued call: BLOCK, park on lane, exact posted completion. */
  private static MessageSafeIoComplete call(FdFn fn, long fd) {
    Fiber f = parkable();
    int rc = fn.apply(f, fd);
    req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
    req(f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE, "not parked");
    long deadline = System.nanoTime() + 5_000_000_000L;
    MessageSafeIoComplete c = null;
    while (c == null) {
      synchronized (RtsLock.LOCK) {
        for (Message m : s.caps.get(0).inbox) {
          if (m instanceof MessageSafeIoComplete x && x.target() == f) c = x;
        }
      }
      if (c == null) {
        req(System.nanoTime() - deadline < 0L, "no completion in 5s");
        LockSupport.parkNanos(5_000_000L);
      }
    }
    req(c.token() == f.waitToken, "token mismatch");
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete);
    }
    return c;
  }
  private static void regFsync() throws Throwable {
    PosixFdOps.selectNativeProfile();
    int fd = openTmp("reg.txt");
    try {
      MessageSafeIoComplete c = call(SafeIoOps::fsyncSafe, fd);
      req(c.result() == 0L && c.errno() == 0 && c.failureText() == null, "c=" + c);
    } finally { PosixFdOps.close(fd); }
  }
  private static void fsyncAfterWrite() throws Throwable {
    int fd = openTmp("written.txt");
    try {
      seg.setByte(0, (byte) 7);
      req(PosixFdOps.write(fd, seg.addr(0), 1L) == 1L, "write failed");
      MessageSafeIoComplete c = call(SafeIoOps::fsyncSafe, fd);
      req(c.result() == 0L && c.failureText() == null, "c=" + c);
    } finally { PosixFdOps.close(fd); }
  }
  private static void tcdrainPty() throws Throwable {
    try (NativeSegment mSeg = new NativeSegment(4);
        NativeSegment sSeg = new NativeSegment(4)) {
      int rc = PosixTermOps.openpty(mSeg.addr(0), sSeg.addr(0),
          Addr.nullAddr(), Addr.nullAddr(), Addr.nullAddr());
      req(rc == 0, "openpty rc=" + rc);
      int master = mSeg.getInt(0), slave = sSeg.getInt(0);
      req(master >= 0 && slave >= 0 && master != slave, "pty fds");
      try {
        MessageSafeIoComplete c = call(SafeIoOps::tcdrainSafe, slave);
        req(c.result() == 0L && c.errno() == 0 && c.failureText() == null, "c=" + c);
      } finally {
        PosixFdOps.close(slave);
        PosixFdOps.close(master);
      }
    }
  }
  private static void invalidFds() {
    MessageSafeIoComplete a = call(SafeIoOps::fsyncSafe, -1L);
    req(a.result() == -1L && a.errno() == DeviceErrno.EBADF && a.failureText() == null, "a=" + a);
    MessageSafeIoComplete b = call(SafeIoOps::tcdrainSafe, -1L);
    req(b.result() == -1L && b.errno() == DeviceErrno.EBADF && b.failureText() == null, "b=" + b);
  }
  private static void tcdrainRegular() throws Throwable {
    int fd = openTmp("plain.txt");
    try {
      MessageSafeIoComplete c = call(SafeIoOps::tcdrainSafe, fd);
      req(c.result() == -1L && c.errno() == DeviceErrno.ENOTTY && c.failureText() == null, "c=" + c);
    } finally { PosixFdOps.close(fd); }
  }
  private static void structural() {
    Fiber f1 = parkable(), f2 = parkable();
    req(SafeIoOps.fsyncSafe(f1, 1L << 40) == Abi.FAULT
        && f1.faultMessage().startsWith("REFUSED:"), "fsync lane fault");
    req(SafeIoOps.tcdrainSafe(f2, 1L << 40) == Abi.FAULT
        && f2.faultMessage().startsWith("REFUSED:"), "tcdrain lane fault");
    boolean npe = false;
    try { SafeIoOps.fsyncSafe(null, 0L); } catch (NullPointerException e) { npe = true; }
    req(npe, "null fiber did not throw");
    req(f1.state != FiberState.BLOCKED && f2.state != FiberState.BLOCKED, "fault parked");
  }
}
