// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.concurrent.locks.LockSupport;
/**
 * {@link SafeIoOps#lseekSafe} checks: bare {@code ccall safe} lseek queues
 * on the safe-io lane; workers run {@link PosixFdOps#lseek}. Effects stay
 * in one temp directory plus one disposable pipe pair. Owner apply is
 * driven for real (capability {@code drainInbox}): the staged word and
 * the device-errno settlement are asserted on the fiber, not only in
 * the posted completion. The pure-profile refusal runs first, before
 * the one-way {@link PosixFdOps#selectNativeProfile()} in {@code main}.
 */
public final class SafeLseekCheck {
  private SafeLseekCheck() {}
  private static int passed, failed;
  private static Path tmp;
  private static Scheduler s;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }

  public static void main(String[] args) throws Throwable {
    tmp = Files.createTempDirectory("safe-lseek");
    s = new Scheduler(1);
    seg = new NativeSegment(4096);
    try {
      // Pure profile first: native selection below is one-way.
      run("negative.pure-profile-refuses", SafeLseekCheck::pureProfileRefuses);
      PosixFdOps.selectNativeProfile();
      run("regression.seek-set-end-cur", SafeLseekCheck::seekPositions);
      run("regression.owner-apply-settlement", SafeLseekCheck::ownerApplySettlement);
      run("positive.seek-beyond-eof", SafeLseekCheck::seekBeyondEof);
      run("negative.bad-fd-ebadf", SafeLseekCheck::badFd);
      run("negative.in-lane-boundaries", SafeLseekCheck::inLaneBoundaries);
      run("negative.pipe-espipe", SafeLseekCheck::pipeEspipe);
      run("negative.bad-whence-einval", SafeLseekCheck::badWhence);
      run("negative.structural-faults", SafeLseekCheck::structural);
    } finally {
      SafeIoOps.detach(s);
      seg.close();
      s.shutdown();
      try (var w = Files.walk(tmp)) {
        w.sorted(Comparator.reverseOrder()).forEach(p -> p.toFile().delete());
      }
    }
    System.out.println("safe-lseek passed=" + passed + " failed=" + failed);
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
    Files.write(p, "0123456789".getBytes(StandardCharsets.UTF_8));
    int fd = PosixFdOps.open(path(p.toString()), 2L, 0L); // O_RDWR both profiles
    req(fd >= 0, "open fd=" + fd + " errno=" + DeviceErrno.get());
    return fd;
  }
  /** One queued seek: BLOCK, park on lane, exact posted completion. */
  private static MessageSafeIoComplete call(long fd, long offset, long whence) {
    Fiber f = parkable();
    f.deviceErrno = 12345;
    int rc = SafeIoOps.lseekSafe(f, fd, offset, whence);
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
    s.caps.get(0).drainInbox();
    req(f.state == FiberState.READY && f.waitToken == null && f.blockedOn == null,
        "completion did not release owner wait");
    if (c.failureText() == null) {
      req(f.faultMessage() == null && f.readHandoffWord0() == c.result(),
          "owner did not stage " + c);
      req(f.deviceErrno == (c.result() < 0 ? c.errno() : 12345),
          "device errno=" + f.deviceErrno + " after " + c);
    }
    return c;
  }
  private static void pureProfileRefuses() {
    req(!PosixFdOps.isNativeProfile(), "native profile already selected");
    Fiber f = call(0L, 0L, 0L).target();
    req(f.faultMessage() != null
        && f.faultMessage().startsWith("SafeIoOps: worker native job failed:")
        && f.faultMessage().contains("REFUSED: PosixFdOps lseek requires the native"
            + " profile; pure profile has no libc binding"),
        "fault=" + f.faultMessage());
    // Worker-failure channel: no word staged, device cell preserved.
    req(f.readHandoffWord0() == 0L && f.deviceErrno == 12345,
        "w0=" + f.readHandoffWord0() + " errno=" + f.deviceErrno);
    req(f.state == FiberState.READY, "state=" + f.state);
  }
  private static void seekPositions() throws Throwable {
    int fd = openTmp("reg.txt");
    try {
      MessageSafeIoComplete a = call(fd, 4L, 0L); // SEEK_SET
      req(a.result() == 4L && a.errno() == 0 && a.failureText() == null, "set=" + a);
      MessageSafeIoComplete b = call(fd, -2L, 1L); // SEEK_CUR
      req(b.result() == 2L && b.errno() == 0 && b.failureText() == null, "cur=" + b);
      MessageSafeIoComplete c = call(fd, 0L, 2L); // SEEK_END
      req(c.result() == 10L && c.errno() == 0 && c.failureText() == null, "end=" + c);
    } finally { PosixFdOps.close(fd); }
  }
  private static void ownerApplySettlement() throws Throwable {
    int fd = openTmp("apply.txt");
    try {
      long wide = 4294967303L;
      req(call(fd, wide, 0).result() == wide, "wide SEEK_SET truncated");
      req(call(fd, -2L, 1).result() == wide - 2, "negative SEEK_CUR");
      MessageSafeIoComplete invalid = call(fd, 0, 99);
      req(invalid.result() == -1 && invalid.errno() == DeviceErrno.EINVAL
          && invalid.failureText() == null, "bad whence=" + invalid);
      req(call(fd, 0, 1).result() == wide - 2, "failed seek changed position");

      // Replay a completed request after changing both observable slots.
      // A stale completion must leave the newer state alone.
      Fiber f = invalid.target();
      f.writeHandoffWord0(73);
      f.deviceErrno = 12345;
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).inbox.addLast(invalid);
      }
      s.caps.get(0).drainInbox();
      req(f.readHandoffWord0() == 73 && f.deviceErrno == 12345
          && f.state == FiberState.READY, "completion applied twice");
    } finally { PosixFdOps.close(fd); }
  }
  private static void seekBeyondEof() throws Throwable {
    int fd = openTmp("sparse.txt");
    try {
      MessageSafeIoComplete c = call(fd, 100L, 0L);
      req(c.result() == 100L && c.failureText() == null, "c=" + c);
    } finally { PosixFdOps.close(fd); }
  }
  private static void badFd() {
    MessageSafeIoComplete c = call(-1L, 0L, 0L);
    req(c.result() == -1L && c.errno() == DeviceErrno.EBADF && c.failureText() == null,
        "c=" + c);
  }
  private static void inLaneBoundaries() throws Throwable {
    // In-lane extremes queue and complete from the kernel, never FAULT.
    MessageSafeIoComplete a = call(-2L, 0L, 0L);
    req(a.result() == -1L && a.errno() == DeviceErrno.EBADF && a.failureText() == null,
        "fd-2 c=" + a);
    MessageSafeIoComplete b = call((long) Integer.MAX_VALUE, 0L, 0L);
    req(b.result() == -1L && b.errno() == DeviceErrno.EBADF && b.failureText() == null,
        "fd-max c=" + b);
    int fd = openTmp("bounds.txt");
    try {
      MessageSafeIoComplete c = call(fd, 0L, -1L);
      req(c.result() == -1L && c.errno() == DeviceErrno.EINVAL && c.failureText() == null,
          "whence-1 c=" + c);
      MessageSafeIoComplete d = call(fd, 0L, (long) Integer.MIN_VALUE);
      req(d.result() == -1L && d.errno() == DeviceErrno.EINVAL && d.failureText() == null,
          "whence-min c=" + d);
      // SEEK_CUR overflow to a negative offset is EINVAL, like C.
      MessageSafeIoComplete e = call(fd, 5L, 0L);
      req(e.result() == 5L && e.failureText() == null, "set5 c=" + e);
      MessageSafeIoComplete g = call(fd, Long.MIN_VALUE, 1L); // SEEK_CUR
      req(g.result() == -1L && g.errno() == DeviceErrno.EINVAL && g.failureText() == null,
          "cur-overflow c=" + g);
    } finally { PosixFdOps.close(fd); }
  }
  private static void pipeEspipe() {
    req(PosixFdOps.pipe(seg.addr(0)) == 0, "pipe failed");
    int rfd = seg.getInt(0), wfd = seg.getInt(4);
    req(rfd >= 0 && wfd >= 0 && rfd != wfd, "pipe fds");
    try {
      MessageSafeIoComplete c = call(rfd, 0L, 0L);
      req(c.result() == -1L && c.errno() == PosixFdOps.ESPIPE && c.failureText() == null,
          "c=" + c);
    } finally {
      PosixFdOps.close(rfd);
      PosixFdOps.close(wfd);
    }
  }
  private static void badWhence() throws Throwable {
    int fd = openTmp("whence.txt");
    try {
      MessageSafeIoComplete c = call(fd, 0L, 99L);
      req(c.result() == -1L && c.errno() == DeviceErrno.EINVAL && c.failureText() == null,
          "c=" + c);
    } finally { PosixFdOps.close(fd); }
  }
  private static void structural() {
    structCase(1L << 40, 0L, 0L,
        "REFUSED: SafeIoOps lseekSafe fd 1099511627776 outside the int32 lane");
    structCase((long) Integer.MAX_VALUE + 1L, 0L, 0L,
        "REFUSED: SafeIoOps lseekSafe fd 2147483648 outside the int32 lane");
    structCase((long) Integer.MIN_VALUE - 1L, 0L, 0L,
        "REFUSED: SafeIoOps lseekSafe fd -2147483649 outside the int32 lane");
    structCase(0L, 0L, 1L << 33,
        "REFUSED: SafeIoOps lseekSafe whence 8589934592 outside the int32 lane");
    structCase(0L, 0L, (long) Integer.MIN_VALUE - 1L,
        "REFUSED: SafeIoOps lseekSafe whence -2147483649 outside the int32 lane");
    boolean npe = false;
    try { SafeIoOps.lseekSafe(null, 0L, 0L, 0L); } catch (NullPointerException e) { npe = true; }
    req(npe, "null fiber did not throw");
  }
  private static void structCase(long fd, long off, long whence, String exactReason) {
    Fiber f = parkable();
    req(SafeIoOps.lseekSafe(f, fd, off, whence) == Abi.FAULT, "no fault fd=" + fd);
    req(exactReason.equals(f.faultMessage()), "fault=" + f.faultMessage());
    req(f.state != FiberState.BLOCKED, "fault parked");
  }
}
