// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.concurrent.locks.LockSupport;
/** PosixDelayOps checks (slot delay61): safe sleep/nanosleep queue via submitNative; a worker runs the genuine libc downcall. Only 0s/1ms sleeps. No writes outside this process's segments. */
public final class PosixDelay61Check {
  private PosixDelay61Check() {}
  private static final long REQ = 0L, REM = 64L;
  private static int passed, failed;
  private static Scheduler s;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    PosixFdOps.selectNativeProfile();
    s = new Scheduler(1);
    seg = new NativeSegment(4096);
    try {
      run("regression.sleep-zero-scheduler", PosixDelay61Check::sleepZeroSched);
      run("regression.nanosleep-zero-scheduler", PosixDelay61Check::nanosleepZeroSched);
      run("positive.sleep-zero-direct", PosixDelay61Check::sleepZeroDirect);
      run("positive.nanosleep-1ms-direct-null-rem", PosixDelay61Check::nanosleepDirect);
      run("positive.nanosleep-1ms-scheduler", PosixDelay61Check::nanosleepSched);
      run("positive.nanosleep-readonly-req-direct", PosixDelay61Check::readonlyReqDirect);
      run("negative.kernel-einval-direct", PosixDelay61Check::kernelEinval);
      run("negative.structural-faults", PosixDelay61Check::structural);
    } finally {
      seg.close(); s.shutdown();
    }
    System.out.println("posixdelay61 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber parkable() { Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f; }
  private static Addr timespec(long at, long sec, long nsec) {
    seg.setLong(at, sec); seg.setLong(at + 8L, nsec); return seg.addr(at);
  }
  private static Addr rem() { seg.setLong(REM, 0L); seg.setLong(REM + 8L, 0L); return seg.addr(REM); }
  private static void noLeases() { req(NativeOpLease.leasedCount(seg) == 0, "lease stuck"); }
  private static MessageSafeIoComplete await(Fiber f) {
    long deadline = System.nanoTime() + 5_000_000_000L;
    MessageSafeIoComplete c = null;
    while (c == null) {
      synchronized (RtsLock.LOCK) {
        for (Message m : s.caps.get(0).inbox) if (m instanceof MessageSafeIoComplete x && x.target() == f) c = x;
      }
      if (c == null) { req(System.nanoTime() - deadline < 0L, "no completion in 5s"); LockSupport.parkNanos(5_000_000L); }
    }
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) { s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete); }
    noLeases();
    return c;
  }
  private static void queued(int rc, Fiber f) { req(rc == Abi.BLOCK && f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE, "rc=" + rc + " fault=" + f.faultMessage()); }
  private static void faulted(int rc, Fiber f, String what) {
    req(rc == Abi.FAULT && f.faultMessage() != null && f.faultMessage().startsWith("REFUSED:")
        && f.state != FiberState.BLOCKED && f.blockedOn == null, what + " rc=" + rc + " msg=" + f.faultMessage());
  }
  private static void sleepZeroSched() {
    Fiber f = parkable();
    queued(PosixDelayOps.sleepSafe(f, 0L), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == 0L && c.failureText() == null, "c=" + c);
  }
  private static void nanosleepZeroSched() {
    Fiber f = parkable();
    queued(PosixDelayOps.nanosleepSafe(f, timespec(REQ, 0L, 0L), rem()), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == 0L && c.failureText() == null, "c=" + c);
  }
  private static void sleepZeroDirect() {
    SafeIoOps.NativeJob job = PosixDelayOps.sleepJob(0L);
    try {
      req(job.run() == 0L && job.resultAddr() == null, "direct sleep nonzero or Addr result");
    } finally { job.release(); }
    noLeases();
  }
  private static void nanosleepDirect() throws Throwable {
    for (Addr remArg : new Addr[] {Addr.nullAddr(), null}) {
      SafeIoOps.NativeJob job = PosixDelayOps.nanosleepJob(timespec(REQ, 0L, 1_000_000L), remArg);
      try {
        req(job.run() == 0L && job.resultAddr() == null, "direct nanosleep rem=" + remArg);
      } finally { job.release(); }
      noLeases();
    }
  }
  private static void nanosleepSched() {
    Fiber f = parkable();
    queued(PosixDelayOps.nanosleepSafe(f, timespec(REQ, 0L, 1_000_000L), rem()), f);
    MessageSafeIoComplete c = await(f);
    req(c.result() == 0L && c.failureText() == null, "c=" + c);
  }
  private static void readonlyReqDirect() {
    byte[] bytes = new byte[16];
    bytes[8] = 1; // tv_nsec low byte: 1ns on little-endian pinned profiles
    NativeSegment ro = NativeSegment.readOnlyBytes(bytes);
    try {
      SafeIoOps.NativeJob job = PosixDelayOps.nanosleepJob(ro.addr(0), rem());
      try { req(job.run() == 0L, "readonly req nanosleep nonzero"); } finally { job.release(); }
    } finally { noLeases(); } // readOnlyBytes rides an automatic scope: no explicit close
  }
  private static void kernelEinval() {
    long[][] bad = {{0L, 1_000_000_000L}, {-1L, 0L}};
    for (long[] ts : bad) {
      SafeIoOps.NativeJob job = PosixDelayOps.nanosleepJob(timespec(REQ, ts[0], ts[1]), rem());
      try {
        long rc = job.run();
        req(rc == -1L && DeviceErrno.get() == DeviceErrno.EINVAL,
            "ts=" + ts[0] + "/" + ts[1] + " rc=" + rc + " errno=" + DeviceErrno.get());
      } finally { job.release(); DeviceErrno.set(0); }
      noLeases();
    }
  }
  private static void structural() {
    Fiber f1 = parkable(), f2 = parkable(), f3 = parkable(), f4 = parkable(), f5 = parkable();
    faulted(PosixDelayOps.sleepSafe(f1, -1L), f1, "neg-seconds");
    faulted(PosixDelayOps.sleepSafe(f2, 1L << 32), f2, "huge-seconds");
    faulted(PosixDelayOps.nanosleepSafe(f3, null, rem()), f3, "null-req");
    faulted(PosixDelayOps.nanosleepSafe(f4, seg.addr(4088L), rem()), f4, "short-req");
    faulted(PosixDelayOps.nanosleepSafe(f5, timespec(REQ, 0L, 0L), Addr.pure(8L)), f5, "pure-rem");
    NativeSegment ro = NativeSegment.readOnlyBytes(new byte[16]);
    Fiber f6 = parkable();
    try {
      faulted(PosixDelayOps.nanosleepSafe(f6, timespec(REQ, 0L, 0L), ro.addr(0)), f6, "readonly-rem");
      req(NativeOpLease.leasedCount(ro) == 0, "readonly-rem lease leaked");
    } finally { /* automatic scope: no explicit close */ }
    boolean npe = false;
    try { PosixDelayOps.sleepSafe(null, 0L); } catch (NullPointerException e) { npe = true; }
    boolean npe2 = false;
    try { PosixDelayOps.nanosleepSafe(null, seg.addr(REQ), null); } catch (NullPointerException e) { npe2 = true; }
    req(npe && npe2, "null fiber must NPE");
    noLeases();
  }
}
