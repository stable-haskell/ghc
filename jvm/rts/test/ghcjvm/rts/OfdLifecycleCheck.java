// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.locks.LockSupport;
/** OfdWaitOps lifecycle checks (slot ofdcycle33): a parked SETLKW whose fd is closed and
 * reused mid-park settles fail-closed and never locks the new description; uncontended and
 * contended Darwin 91 / POSIX 9 waits still park and acquire; null-scheduler parks fault,
 * cmd 7 refuses, and a closed/misaligned guest flock fails closed (never BLOCK, never locks).
 * Run: timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.OfdLifecycleCheck */
public final class OfdLifecycleCheck {
  private OfdLifecycleCheck() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static void check(String n, boolean ok, String d) {
    System.out.println((ok ? "ok " : "FAIL ") + n + (ok ? "" : ": " + d));
    if (!ok) FAILURES.add(n);
  }
  private static NativeSegment darwinBuf(int t) { NativeSegment s = new NativeSegment(24L); s.setShort(20L, (short) t); return s; }
  private static int lock(long fd, long cmd, NativeSegment s) { return PosixFdOps.fcntlOfdLock(fd, cmd, Addr.nativeAddr(s, 0)); }
  private static boolean settled(Fiber f) {
    synchronized (RtsLock.LOCK) {
      for (OfdWaitOps.Waiter w : OfdWaitOps.LANE.waiters) if (w.fiber == f && w.settled) return true;
    } return false;
  }
  private static boolean awaitSettled(Fiber f) {
    for (int i = 0; i < 5000 && !settled(f); i++) LockSupport.parkNanos(1_000_000L);
    return settled(f);
  }
  private static Fiber schedFiber(Scheduler s) {
    Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f;
  }
  private static int openTmp(NativeSegment pathSeg, List<NativeSegment> keep) {
    int fd = PosixFdOps.open(Addr.nativeAddr(pathSeg, 0), PosixFdOps.oRdwr(), 0L);
    return fd;
  }
  private static NativeSegment pathSeg(Path p, List<NativeSegment> keep) {
    byte[] b = (p + "\0").getBytes(StandardCharsets.UTF_8);
    NativeSegment s = new NativeSegment(b.length); keep.add(s);
    for (int i = 0; i < b.length; i++) s.setByte(i, b[i]);
    return s;
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    Scheduler sched = new Scheduler(1);
    Path tmpA = Files.createTempFile("ofdlife-a", ".bin");
    Path tmpB = Files.createTempFile("ofdlife-b", ".bin");
    List<NativeSegment> segs = new ArrayList<>();
    List<Integer> fds = new ArrayList<>();
    try {
      NativeSegment pA = pathSeg(tmpA, segs), pB = pathSeg(tmpB, segs);
      NativeSegment wr = darwinBuf(3), un = darwinBuf(2), guest = darwinBuf(3), q = darwinBuf(3);
      segs.addAll(List.of(wr, un, guest, q));
      int fd1 = openTmp(pA, segs); fds.add(fd1);
      int fd2 = openTmp(pA, segs); fds.add(fd2);
      check("open.two-fds", fd1 >= 0 && fd2 >= 0 && fd1 != fd2, fd1 + "/" + fd2);
      // Regression: close+reuse fd2 mid-park; the stale retry must settle EBADF-side
      // (no hold on the reused number), never acquire it for the new file.
      check("reg.hold", lock(fd1, 90L, wr) == 0, "errno=" + DeviceErrno.get());
      Fiber fr = schedFiber(sched);
      int rc = OfdWaitOps.request(fr, fd2, 91L, Addr.nativeAddr(guest, 0));
      check("reg.contended-blocks", rc == Abi.BLOCK, "rc=" + rc);
      check("reg.close", PosixFdOps.close(fd2) == 0, "errno=" + DeviceErrno.get());
      int fd3 = openTmp(pB, segs); fds.add(fd3);
      check("reg.dup2-reuse", PosixFdOps.dup2(fd3, fd2) == fd2, "errno=" + DeviceErrno.get());
      check("reg.release-holder", lock(fd1, 90L, un) == 0, "errno=" + DeviceErrno.get());
      check("reg.settles-stale", awaitSettled(fr), "waiter never settled");
      int fd4 = openTmp(pB, segs); fds.add(fd4);
      check("reg.no-lock-on-reused", lock(fd4, 90L, wr) == 0, "errno=" + DeviceErrno.get());
      check("reg.probe-cleanup", lock(fd4, 90L, un) == 0, "errno=" + DeviceErrno.get());
      // Positive: contended Darwin 91 parks, wakes acquired on release (GETLK sees WR).
      int fd5 = openTmp(pA, segs); fds.add(fd5);
      check("pos.rehold", lock(fd1, 90L, wr) == 0, "errno=" + DeviceErrno.get());
      Fiber fp = schedFiber(sched);
      rc = OfdWaitOps.request(fp, fd5, 91L, Addr.nativeAddr(guest, 0));
      check("pos.darwin91-blocks", rc == Abi.BLOCK, "rc=" + rc);
      check("pos.release", lock(fd1, 90L, un) == 0, "errno=" + DeviceErrno.get());
      check("pos.settles", awaitSettled(fp), "waiter never settled");
      rc = lock(fd1, 92L, q);
      check("pos.hold-visible", rc == 0 && q.getShort(20L) == 3, "type=" + q.getShort(20L));
      check("pos.cleanup", lock(fd5, 90L, un) == 0, "errno=" + DeviceErrno.get());
      // Positive: Darwin POSIX 9 translates to 8 and parks the same way (never direct).
      check("pos9.rehold", lock(fd1, 90L, wr) == 0, "errno=" + DeviceErrno.get());
      Fiber f9 = schedFiber(sched);
      rc = OfdWaitOps.request(f9, fd5, 9L, Addr.nativeAddr(guest, 0));
      check("pos9.blocks-not-direct", rc == Abi.BLOCK, "rc=" + rc);
      check("pos9.release", lock(fd1, 90L, un) == 0, "errno=" + DeviceErrno.get());
      check("pos9.settles", awaitSettled(f9), "waiter never settled");
      rc = lock(fd1, 92L, q);
      check("pos9.hold-visible", rc == 0 && q.getShort(20L) == 3, "type=" + q.getShort(20L));
      check("pos9.cleanup", lock(fd5, 8L, un) == 0, "errno=" + DeviceErrno.get());
      // Negative: null-scheduler park faults (no strand, no waiter linked).
      check("neg.hold", lock(fd1, 90L, wr) == 0, "errno=" + DeviceErrno.get());
      Fiber fn = new Fiber(100_000L, 1024, false); fn.next = ContinueResume.frame();
      rc = OfdWaitOps.request(fn, fd5, 91L, Addr.nativeAddr(guest, 0));
      boolean linked;
      synchronized (RtsLock.LOCK) {
        linked = false;
        for (OfdWaitOps.Waiter w : OfdWaitOps.LANE.waiters) if (w.fiber == fn) linked = true;
      }
      check("neg.null-scheduler-faults", rc == Abi.FAULT && !linked && fn.faultMessage() != null
          && fn.faultMessage().startsWith("REFUSED"), "rc=" + rc + " fault=" + fn.faultMessage());
      // Negative: cmd 7 (Linux F_SETLKW == Darwin F_GETLK) refuses, never issued.
      boolean refused7 = false;
      try { OfdWaitOps.request(schedFiber(sched), fd5, 7L, Addr.nativeAddr(guest, 0)); }
      catch (IllegalStateException e) { refused7 = e.getMessage() != null && e.getMessage().startsWith("REFUSED"); }
      check("neg.cmd7-refused", refused7, "no REFUSED throw");
      // Negative: closed guest segment fails closed (throw or fault), never BLOCK/hang.
      NativeSegment closedSeg = darwinBuf(3); closedSeg.close();
      boolean closedFailClosed = false;
      try {
        int r2 = OfdWaitOps.request(schedFiber(sched), fd5, 91L, Addr.nativeAddr(closedSeg, 0));
        closedFailClosed = r2 == Abi.FAULT;
      } catch (IllegalStateException e) {
        closedFailClosed = e.getMessage() != null && e.getMessage().startsWith("REFUSED");
      }
      check("neg.closed-guest-fail-closed", closedFailClosed, "returned BLOCK or locked");
      // Negative: misaligned flock base refuses before any lock effect.
      NativeSegment mis = new NativeSegment(25L); segs.add(mis); mis.setShort(21L, (short) 3);
      boolean misRefused = false;
      try { OfdWaitOps.request(schedFiber(sched), fd5, 91L, Addr.nativeAddr(mis, 1L)); }
      catch (IllegalStateException e) { misRefused = e.getMessage() != null && e.getMessage().startsWith("REFUSED"); }
      check("neg.misaligned-refused", misRefused, "no REFUSED throw");
      check("neg.holder-intact", lock(fd1, 90L, un) == 0, "errno=" + DeviceErrno.get());
    } finally {
      for (int fd : fds) { if (fd >= 0) PosixFdOps.close(fd); }
      for (NativeSegment s : segs) s.close();
      Files.deleteIfExists(tmpA); Files.deleteIfExists(tmpB);
    }
    System.out.println("OfdLifecycleCheck: " + (FAILURES.isEmpty() ? "PASS" : "FAIL " + FAILURES));
    if (!FAILURES.isEmpty()) System.exit(1);
  }
}
