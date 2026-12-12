// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.locks.LockSupport;
/** OfdWaitOps checks: Darwin 91 / Linux 38 park (never block caller) when contended, wake
 * after release on the private snapshot, cancel leaves guest flock identical, malformed
 * guests refuse. Standalone fibers settle inline in w[0].
 * Run: timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.OfdWaitCheck */
public final class OfdWaitCheck {
  private OfdWaitCheck() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static void check(String n, boolean ok, String d) {
    System.out.println((ok ? "ok " : "FAIL ") + n + (ok ? "" : ": " + d));
    if (!ok) FAILURES.add(n);
  }
  private static NativeSegment darwinBuf(int t) { NativeSegment s = new NativeSegment(24L); s.setShort(20L, (short) t); return s; }
  private static NativeSegment linuxBuf(int t) { NativeSegment s = new NativeSegment(32L); s.setShort(0L, (short) t); return s; }
  private static Fiber parkableFiber(Scheduler sched) {
    Fiber f = sched.newFiber(0); f.next = ContinueResume.frame(); f.w[0] = -999L; return f;
  }
  private static boolean awaitSettled(Fiber f) {
    // A worker only posts a completion. The owner consumes the exact
    // token, writes the result and unlinks the waiter before resuming.
    for (int i = 0; i < 5000; i++) {
      f.scheduler.caps.get(0).drainInbox();
      if (f.state == FiberState.READY) {
        return f.waitToken == null && f.blockedOn == null && f.w[0] == 0L;
      }
      LockSupport.parkNanos(1_000_000L);
    }
    return false;
  }
  private static boolean hasReq(Fiber f) {
    synchronized (RtsLock.LOCK) { return f.waitToken instanceof WaitEdge e && OfdWaitOps.hasRequest(OfdWaitOps.LANE, f, e); }
  }
  private static int lock(long fd, long cmd, NativeSegment s) { return PosixFdOps.fcntlOfdLock(fd, cmd, Addr.nativeAddr(s, 0)); }
  private static void expectRefused(String n, Runnable r) {
    try { r.run(); check(n, false, "returned normally"); }
    catch (IllegalStateException e) { check(n, e.getMessage() != null && e.getMessage().startsWith("REFUSED"), "wrong: " + e.getMessage()); }
    catch (Throwable t) { check(n, false, "wrong throwable: " + t); }
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    Path tmp = Files.createTempFile("ofdwait", ".bin");
    List<NativeSegment> segs = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    int fd1 = -1, fd2 = -1;
    try {
      byte[] path = (tmp + "\0").getBytes(StandardCharsets.UTF_8);
      NativeSegment pathSeg = new NativeSegment(path.length); segs.add(pathSeg);
      for (int i = 0; i < path.length; i++) pathSeg.setByte(i, path[i]);
      fd1 = PosixFdOps.open(Addr.nativeAddr(pathSeg, 0), PosixFdOps.oRdwr(), 0L);
      fd2 = PosixFdOps.open(Addr.nativeAddr(pathSeg, 0), PosixFdOps.oRdwr(), 0L);
      check("open.two-fds", fd1 >= 0 && fd2 >= 0 && fd1 != fd2, fd1 + "/" + fd2);
      // Regression (+): Darwin 91 contended parks promptly (formerly blocked caller).
      NativeSegment dWr = darwinBuf(3), dGuest = darwinBuf(3), dUn = darwinBuf(2), dQ = darwinBuf(3);
      segs.addAll(List.of(dWr, dGuest, dUn, dQ));
      check("darwin.hold-wr90", lock(fd1, 90L, dWr) == 0, "errno=" + DeviceErrno.get());
      Fiber f1 = parkableFiber(sched);
      int rc = OfdWaitOps.request(f1, fd2, 91L, Addr.nativeAddr(dGuest, 0));
      check("darwin91.contended-blocks", rc == Abi.BLOCK && f1.state == FiberState.BLOCKED, "rc=" + rc);
      check("darwin91.hasRequest", hasReq(f1), "waitToken=" + f1.waitToken);
      dGuest.setShort(20L, (short) 1); // guest mutation after park must not affect snapshot attempt
      check("darwin.release", lock(fd1, 90L, dUn) == 0, "errno=" + DeviceErrno.get());
      check("darwin91.wakes-acquired", awaitSettled(f1), "w0=" + f1.w[0]);
      rc = lock(fd1, 92L, dQ);
      check("darwin91.snapshot-wr-held", rc == 0 && dQ.getShort(20L) == 3, "type=" + dQ.getShort(20L));
      check("darwin91.guest-untouched", dGuest.getShort(20L) == 1, "guest=" + dGuest.getShort(20L));
      check("darwin91.cleanup", lock(fd2, 90L, dUn) == 0, "errno=" + DeviceErrno.get());
      // Cancellation: contended park, REMOVED, guest byte-identical, no hold left.
      check("cancel.rehold", lock(fd1, 90L, dWr) == 0, "errno=" + DeviceErrno.get());
      Fiber f2 = parkableFiber(sched);
      rc = OfdWaitOps.request(f2, fd2, 91L, Addr.nativeAddr(dGuest, 0));
      check("cancel.contended-blocks", rc == Abi.BLOCK, "rc=" + rc);
      byte[] before = new byte[24];
      for (int i = 0; i < 24; i++) before[i] = dGuest.getByte(i);
      CancelResult cr;
      synchronized (RtsLock.LOCK) { cr = OfdWaitOps.LANE.cancel(f2, f2.waitToken); }
      boolean identical = cr == CancelResult.REMOVED;
      for (int i = 0; i < 24 && identical; i++) identical = dGuest.getByte(i) == before[i];
      check("cancel.removed-guest-identical", identical, "cr=" + cr);
      check("cancel.unlinked", !hasReq(f2), "still linked");
      check("cancel.unlock-holder", lock(fd1, 90L, dUn) == 0, "errno=" + DeviceErrno.get());
      check("cancel.no-hold-left", lock(fd2, 90L, dWr) == 0, "errno=" + DeviceErrno.get());
      check("cancel.cleanup", lock(fd2, 90L, dUn) == 0, "errno=" + DeviceErrno.get());
      // Linux (+): 38 -> 37 translation, 32-byte flock, type@0.
      NativeSegment lWr = linuxBuf(1), lGuest = linuxBuf(1), lUn = linuxBuf(2);
      segs.addAll(List.of(lWr, lGuest, lUn));
      check("linux.hold-wr37", lock(fd1, 37L, lWr) == 0, "errno=" + DeviceErrno.get());
      Fiber f3 = parkableFiber(sched);
      rc = OfdWaitOps.request(f3, fd2, 38L, Addr.nativeAddr(lGuest, 0));
      check("linux38.contended-blocks", rc == Abi.BLOCK, "rc=" + rc);
      check("linux.release", lock(fd1, 37L, lUn) == 0, "errno=" + DeviceErrno.get());
      check("linux38.wakes-acquired", awaitSettled(f3), "w0=" + f3.w[0]);
      check("linux.cleanup", lock(fd2, 37L, lUn) == 0, "errno=" + DeviceErrno.get());
      // Negative: 90 inline EAGAIN, bad Darwin type EINVAL, undersized guest REFUSED.
      check("neg.rehold", lock(fd1, 90L, dWr) == 0, "errno=" + DeviceErrno.get());
      Fiber f4 = parkableFiber(sched);
      rc = OfdWaitOps.request(f4, fd2, 90L, Addr.nativeAddr(dGuest, 0));
      check("neg.darwin90-inline-eagain", rc == Abi.CONTINUE && f4.w[0] == -1L && DeviceErrno.get() == DeviceErrno.EAGAIN,
          "rc=" + rc + " w0=" + f4.w[0] + " errno=" + DeviceErrno.get());
      check("neg.release", lock(fd1, 90L, dUn) == 0, "errno=" + DeviceErrno.get());
      NativeSegment dBad = darwinBuf(0); segs.add(dBad);
      Fiber f5 = parkableFiber(sched);
      rc = OfdWaitOps.request(f5, fd1, 91L, Addr.nativeAddr(dBad, 0));
      check("neg.darwin91-badtype-einval", rc == Abi.CONTINUE && f5.w[0] == -1L && DeviceErrno.get() == DeviceErrno.EINVAL,
          "rc=" + rc + " w0=" + f5.w[0] + " errno=" + DeviceErrno.get());
      NativeSegment tiny = new NativeSegment(23L); segs.add(tiny); tiny.setShort(20L, (short) 3);
      Fiber f6 = parkableFiber(sched);
      final var liveFd = fd1;
      expectRefused("neg.darwin91-undersized", () -> OfdWaitOps.request(f6, liveFd, 91L, Addr.nativeAddr(tiny, 0)));
      synchronized (RtsLock.LOCK) {
        check("neg.lane-empty", OfdWaitOps.LANE.waiters.isEmpty(), "waiters leaked");
      }
    } finally {
      sched.shutdown();
      if (fd1 >= 0) PosixFdOps.close(fd1);
      if (fd2 >= 0) PosixFdOps.close(fd2);
      for (NativeSegment s : segs) s.close();
      Files.deleteIfExists(tmp);
    }
    System.out.println("OfdWaitCheck: " + (FAILURES.isEmpty() ? "PASS" : "FAIL " + FAILURES));
    if (!FAILURES.isEmpty()) System.exit(1);
  }
}
