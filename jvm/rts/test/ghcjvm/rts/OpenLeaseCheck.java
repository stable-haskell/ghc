// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.lang.foreign.MemorySegment;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.atomic.AtomicReference;
/**
 * Lease-lifetime triad for {@link OpenRequestOps#copyPath} via the public submit legs, the
 * real scheduler completion apply, and the real {@link PosixFdOps} downcalls. Regression: the
 * guest owner must be pinned BEFORE the NUL scan — a guest {@code close} racing the scan
 * refuses loudly instead of invalidating storage mid-copy, and the pin is gone afterwards.
 * Positive: once the private copy exists the guest segment closes freely while the open
 * still delivers its fd from the private copy; a scheduler-detached ACTIVE open drops its
 * fd and posts nothing. Negative: unterminated and closed-owner paths fault with the exact
 * refusals and leak no lease. Run with {@code --enable-native-access=ALL-UNNAMED}.
 */
public final class OpenLeaseCheck {
  private OpenLeaseCheck() {}
  private static final long O_RDONLY = 0L;
  private static void check(boolean cond, String what) {
    if (!cond) throw new AssertionError("openlease FAIL: " + what); }
  private static NativeSegment segOf(String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(b.length);
    seg.segment().copyFrom(MemorySegment.ofArray(b)); return seg; }
  private static Addr addrOf(String s) { return Addr.nativeAddr(segOf(s), 0L); }
  private static Fiber fiber(Scheduler s) {
    Fiber f = s.newFiber(0);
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
    throw new AssertionError("openlease FAIL: request never claimed"); }
  private static void awaitLeaseGone(NativeSegment seg) throws InterruptedException {
    long deadline = System.nanoTime() + 5_000_000_000L;
    while (NativeOpLease.leasedCount(seg) != 0 && System.nanoTime() < deadline) Thread.sleep(2L);
    check(NativeOpLease.leasedCount(seg) == 0, "guest lease must release"); }
  private static Thread writer(String fifo, AtomicReference<Throwable> err) {
    Addr a = addrOf(fifo + "\0");
    Thread t = new Thread(() -> {
      try {
        int fd = PosixFdOps.open(a, 1L /* O_WRONLY */, 0L);
        if (fd >= 0) PosixFdOps.close(fd);
      } catch (Throwable th) { err.set(th); } }, "openlease-fifo-writer");
    t.setDaemon(true); t.start();
    return t; }
  public static void main(String[] argv) throws Exception {
    PosixFdOps.selectNativeProfile();
    new Capability(0); Scheduler scheduler = new Scheduler(1);
    Path dir = Files.createTempDirectory(Path.of("").toAbsolutePath(), "openlease-");
    try {
      Path real = dir.resolve("real.txt"); Files.writeString(real, "x");
      String realStr = real.toString();
      String fifoStr = dir.resolve("fifo").toString();
      check(PosixFdOps.mkfifo(addrOf(fifoStr + "\0"), 0644L) == 0, "in-process mkfifo must succeed");
      // Regression: guest close racing the pre-scan/copy must refuse while pinned.
      // A 64 MiB unterminated span keeps the submit thread inside the scan long
      // enough to observe the pin deterministically via leasedCount.
      int bigLen = 64 * 1024 * 1024;
      NativeSegment bigSeg = new NativeSegment(bigLen);
      bigSeg.segment().fill((byte) 'a');
      Fiber scanF = fiber(scheduler);
      Addr bigAddr = Addr.nativeAddr(bigSeg, 0L);
      Thread submitter = new Thread(() -> OpenRequestOps.openSafe(scanF, bigAddr, O_RDONLY, 0L),
          "openlease-scan-submit");
      submitter.setDaemon(true); submitter.start();
      long pinDeadline = System.nanoTime() + 5_000_000_000L;
      while (NativeOpLease.leasedCount(bigSeg) != 1 && System.nanoTime() < pinDeadline) {
        Thread.sleep(1L); }
      check(NativeOpLease.leasedCount(bigSeg) == 1, "scan must run under the guest pin");
      String closeRefusal = null;
      try { bigSeg.close(); } catch (IllegalStateException e) { closeRefusal = e.getMessage(); }
      check("REFUSED: NativeSegment close with 1 in-flight safe-io leases".equals(closeRefusal),
          "racing guest close must refuse under pin, got: " + closeRefusal);
      submitter.join(10_000L);
      check(!submitter.isAlive(), "scan submit must finish");
      check(scanF.faultMessage() != null
          && scanF.faultMessage().equals(
              "REFUSED: OpenRequestOps open path has no NUL in " + bigLen + " bytes"),
          "exact no-NUL refusal, got: " + scanF.faultMessage());
      check(NativeOpLease.leasedCount(bigSeg) == 0, "scan pin must release on refusal");
      bigSeg.close(); // succeeds only once the pin is gone
      // (+) Guest segment closes freely after the copy; the private copy still opens.
      NativeSegment guestSeg = segOf(realStr + "\0");
      Fiber okF = fiber(scheduler);
      check(OpenRequestOps.openSafe(okF, Addr.nativeAddr(guestSeg, 0L), O_RDONLY, 0L) == Abi.BLOCK,
          "real open must park");
      check(NativeOpLease.leasedCount(guestSeg) == 0, "guest pin must not cross the park");
      guestSeg.close();
      drainUntil(scheduler, okF, 5000L);
      check(okF.w[0] >= 0L, "private copy must deliver fd after guest close");
      check(PosixFdOps.close(okF.w[0]) == 0, "delivered fd must close");
      // (-) Closed owner faults with the exact refusal and takes no lease.
      NativeSegment deadSeg = segOf(realStr + "\0");
      Addr deadAddr = Addr.nativeAddr(deadSeg, 0L);
      deadSeg.close();
      Fiber deadF = fiber(scheduler);
      check(OpenRequestOps.openSafe(deadF, deadAddr, O_RDONLY, 0L) == Abi.FAULT, "closed must fault");
      check("REFUSED: OpenRequestOps open path owner closed or missing".equals(deadF.faultMessage()),
          "exact closed refusal, got: " + deadF.faultMessage());
      check(NativeOpLease.leasedCount(deadSeg) == 0, "closed-owner refusal takes no lease");
      // (-) Detach of an ACTIVE FIFO open: worker drops the fd, posts nothing, lease freed.
      NativeSegment fifoSeg = segOf(fifoStr + "\0");
      Fiber detF = fiber(scheduler);
      detF.w[0] = -777L;
      OpenRequestOps.openInterruptible(detF, Addr.nativeAddr(fifoSeg, 0L), O_RDONLY, 0L);
      OpenRequestOps.Request req;
      synchronized (RtsLock.LOCK) { req = OpenRequestOps.INT_LANE.requests.peek(); }
      check(req != null, "interruptible request must link");
      awaitClaimed(req);
      OpenRequestOps.detach(scheduler);
      check(!OpenRequestOps.hasPendingFor(scheduler), "detach must unlink the scheduler");
      AtomicReference<Throwable> werr = new AtomicReference<>();
      Thread w = writer(fifoStr, werr);
      w.join(5000L);
      check(werr.get() == null, "fifo writer failed: " + werr.get());
      // Worker completion frees the capacity slot in complete(), whose drop
      // branch then closes the fresh fd; poll that slot, then re-check leases.
      long slotDeadline = System.nanoTime() + 5_000_000_000L;
      boolean counted;
      do {
        synchronized (RtsLock.LOCK) { counted = req.counted; }
        if (!counted) break;
        Thread.sleep(2L);
      } while (System.nanoTime() < slotDeadline);
      check(!req.counted, "detached worker must complete and free its slot");
      awaitLeaseGone(fifoSeg);
      drainUntil(scheduler, detF, 200L);
      check(detF.w[0] == -777L, "detached fd must never post, got " + detF.w[0]);
    } finally {
      try (var stream = Files.list(dir)) {
        stream.forEach(p -> { try { Files.deleteIfExists(p); } catch (Exception e) { /* cleanup only */ } }); }
      Files.deleteIfExists(dir);
    }
    System.out.println("OpenLeaseCheck: ok");
  }
}
