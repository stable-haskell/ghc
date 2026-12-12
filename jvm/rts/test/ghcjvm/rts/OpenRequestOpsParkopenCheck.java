// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.lang.foreign.MemorySegment;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.atomic.AtomicReference;
/**
 * Behavioral triad for {@link OpenRequestOps} via its public submit legs, the real scheduler
 * completion apply, and the real {@link PosixFdOps#open} downcall. No process creation, no
 * network, no ambient paths: the FIFO is made by the in-process {@link PosixFdOps#mkfifo}
 * downcall and temp files live under the working directory. Run with
 * {@code --enable-native-access=ALL-UNNAMED}. Positive: safe/interruptible opens of a real
 * file deliver a kernel fd in {@code w[0]} and preserve the errno cell. Negative: a missing
 * path delivers {@code -1} with exact {@code ENOENT}; malformed lanes, carrier, profile, and
 * buffers fault with the exact refusal text and take no lease. Regression: a safe FIFO open
 * defers cancel ({@code NOT_INTERRUPTIBLE}); an interruptible open cancelled while ACTIVE in
 * {@code open(2)} is {@code REMOVED}, never posts an fd, and its lease is reclaimed.
 */
public final class OpenRequestOpsParkopenCheck {
  private OpenRequestOpsParkopenCheck() {}
  private static final long O_RDONLY = 0L;
  private static final int ENOENT = 2; // Linux and Darwin
  private static void check(boolean cond, String what) {
    if (!cond) throw new AssertionError("parkopen FAIL: " + what); }
  private static NativeSegment segOf(String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(b.length);
    seg.segment().copyFrom(MemorySegment.ofArray(b)); return seg; }
  private static Addr addrOf(String s) { return Addr.nativeAddr(segOf(s), 0L); }
  private static Fiber fiber(Scheduler s) {
    Fiber f = s == null ? new Fiber(Abi.DEFAULT_FUEL, 1024, false) : s.newFiber(0);
    f.next = ContinueResume.frame();
    return f; }
  private static void drainUntil(Scheduler s, Fiber f, long millis) throws InterruptedException {
    long deadline = System.nanoTime() + millis * 1_000_000L;
    while (System.nanoTime() < deadline) {
      s.caps.get(0).drainInbox();
      if (f.state == FiberState.READY) return;
      Thread.sleep(2L); }
    s.caps.get(0).drainInbox(); }
  private static void awaitClaimed(OpenRequestOps.Request r) throws InterruptedException {
    long deadline = System.nanoTime() + 5_000_000_000L;
    while (System.nanoTime() < deadline) {
      synchronized (RtsLock.LOCK) { if (r.claimed) return; }
      Thread.sleep(2L); }
    throw new AssertionError("parkopen FAIL: request never claimed"); }
  private static void expectFault(Fiber f, Addr a, long flags, long mode, String msg) {
    check(OpenRequestOps.openSafe(f, a, flags, mode) == Abi.FAULT, "FAULT for: " + msg);
    check(msg.equals(f.faultMessage()), "exact refusal, got: " + f.faultMessage());
    check(f.state != FiberState.BLOCKED, "fault must not park"); }
  private static Thread writer(String fifo, AtomicReference<Throwable> err) {
    Addr a = addrOf(fifo + "\0");
    Thread t = new Thread(() -> {
      try {
        int fd = PosixFdOps.open(a, 1L /* O_WRONLY */, 0L);
        if (fd >= 0) PosixFdOps.close(fd);
      } catch (Throwable th) { err.set(th); } }, "parkopen-fifo-writer");
    t.setDaemon(true); t.start();
    return t; }
  public static void main(String[] argv) throws Exception {
    PosixFdOps.selectNativeProfile();
    new Capability(0); Scheduler scheduler = new Scheduler(1);
    Path dir = Files.createTempDirectory(Path.of("").toAbsolutePath(), "parkopen-");
    try {
      Path real = dir.resolve("real.txt"); Files.writeString(real, "x");
      String realStr = real.toString();
      String missing = dir.resolve("missing.txt").toString();
      String fifoStr = dir.resolve("fifo").toString();
      check(PosixFdOps.mkfifo(addrOf(fifoStr + "\0"), 0644L) == 0, "in-process mkfifo must succeed");
      // (+) safe open of a real file: BLOCK, fd in w[0] after apply, errno preserved.
      NativeSegment safeSeg = segOf(realStr + "\0");
      Fiber safeF = fiber(scheduler);
      safeF.deviceErrno = 77;
      check(OpenRequestOps.openSafe(safeF, Addr.nativeAddr(safeSeg, 0L), O_RDONLY, 0L) == Abi.BLOCK, "safe must park");
      drainUntil(scheduler, safeF, 5000L);
      check(safeF.state == FiberState.READY && safeF.w[0] >= 0L, "safe must wake with fd");
      check(safeF.deviceErrno == 77, "success must preserve errno cell");
      check(PosixFdOps.close(safeF.w[0]) == 0, "delivered fd must close");
      check(NativeOpLease.leasedCount(safeSeg) == 0, "safe lease must release");
      // (+) interruptible open of a real file delivers the same way.
      Fiber intF = fiber(scheduler);
      check(OpenRequestOps.openInterruptible(intF, addrOf(realStr + "\0"), O_RDONLY, 0L) == Abi.BLOCK, "int must park");
      drainUntil(scheduler, intF, 5000L);
      check(intF.w[0] >= 0L, "interruptible must deliver fd");
      check(PosixFdOps.close(intF.w[0]) == 0, "delivered fd must close");
      // (-) missing path: -1 with exact ENOENT in the target cell.
      Fiber missF = fiber(scheduler);
      missF.deviceErrno = 77;
      OpenRequestOps.openSafe(missF, addrOf(missing + "\0"), O_RDONLY, 0L);
      drainUntil(scheduler, missF, 5000L);
      check(missF.w[0] == -1L, "missing must deliver -1, got " + missF.w[0]);
      check(missF.deviceErrno == ENOENT, "missing errno must be ENOENT, got " + missF.deviceErrno);
      // (-) invalid lanes / carrier / profile / buffers: exact refusals, no lease.
      Addr good = addrOf(realStr + "\0");
      expectFault(fiber(scheduler), good, 1L << 32, 0L, "REFUSED: OpenRequestOps flags 4294967296 outside the int32 lane");
      expectFault(fiber(scheduler), good, O_RDONLY, 1L << 32, "REFUSED: OpenRequestOps mode 4294967296 outside the int lane");
      expectFault(fiber(scheduler), null, O_RDONLY, 0L, "REFUSED: OpenRequestOps open with null Addr");
      expectFault(fiber(scheduler), Addr.pure(0L), O_RDONLY, 0L, "REFUSED: OpenRequestOps open path is not a NATIVE Addr");
      NativeSegment closed = segOf(realStr + "\0");
      Addr closedAddr = Addr.nativeAddr(closed, 0L);
      closed.close();
      expectFault(fiber(scheduler), closedAddr, O_RDONLY, 0L, "REFUSED: OpenRequestOps open path owner closed or missing");
      check(NativeOpLease.leasedCount(closed) == 0, "closed-owner refusal takes no lease");
      expectFault(fiber(scheduler), Addr.nativeAddr(segOf("abc"), 0L), O_RDONLY, 0L, "REFUSED: OpenRequestOps open path has no NUL in 3 bytes");
      NativeSegment noSched = segOf(realStr + "\0");
      expectFault(fiber(null), Addr.nativeAddr(noSched, 0L), O_RDONLY, 0L, "REFUSED: OpenRequestOps submit requires a scheduler for completion post");
      check(NativeOpLease.leasedCount(noSched) == 0, "no-scheduler refusal must reclaim lease");
      // (-) safe FIFO open: cancel defers, fd still delivers after rendezvous.
      Fiber fifoF = fiber(scheduler);
      OpenRequestOps.openSafe(fifoF, addrOf(fifoStr + "\0"), O_RDONLY, 0L);
      check(fifoF.clearBlockForAsync() == CancelResult.NOT_INTERRUPTIBLE, "safe cancel must defer");
      check(fifoF.state == FiberState.BLOCKED, "safe fiber stays parked after cancel");
      AtomicReference<Throwable> err1 = new AtomicReference<>();
      Thread w1 = writer(fifoStr, err1);
      drainUntil(scheduler, fifoF, 5000L);
      w1.join(5000L);
      check(err1.get() == null, "fifo writer failed: " + err1.get());
      check(fifoF.w[0] >= 0L, "safe fifo open must deliver fd after rendezvous");
      check(PosixFdOps.close(fifoF.w[0]) == 0, "fifo fd must close");
      // Regression: interruptible cancel while ACTIVE in open(2); lease reclaimed, no fd posted.
      NativeSegment actSeg = segOf(fifoStr + "\0");
      Fiber actF = fiber(scheduler);
      actF.w[0] = -777L;
      OpenRequestOps.openInterruptible(actF, Addr.nativeAddr(actSeg, 0L), O_RDONLY, 0L);
      OpenRequestOps.Request req;
      synchronized (RtsLock.LOCK) { req = OpenRequestOps.INT_LANE.requests.peek(); }
      check(req != null, "interruptible request must link");
      awaitClaimed(req);
      check(actF.clearBlockForAsync() == CancelResult.REMOVED, "active cancel must remove");
      check(actF.state == FiberState.READY, "removed fiber must be READY to unwind");
      AtomicReference<Throwable> err2 = new AtomicReference<>();
      Thread w2 = writer(fifoStr, err2);
      w2.join(5000L);
      check(err2.get() == null, "fifo writer failed: " + err2.get());
      long deadline = System.nanoTime() + 5_000_000_000L;
      while (NativeOpLease.leasedCount(actSeg) != 0 && System.nanoTime() < deadline) Thread.sleep(2L);
      check(NativeOpLease.leasedCount(actSeg) == 0, "abandoned lease must release");
      drainUntil(scheduler, actF, 200L);
      check(actF.w[0] == -777L, "abandoned fd must never post, got " + actF.w[0]);
    } finally {
      try (var stream = Files.list(dir)) {
        stream.forEach(p -> { try { Files.deleteIfExists(p); } catch (Exception e) { /* cleanup only */ } }); }
      Files.deleteIfExists(dir);
    }
    System.out.println("OpenRequestOpsParkopenCheck: ok");
  }
}
