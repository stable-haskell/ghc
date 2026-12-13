// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.concurrent.locks.LockSupport;
/**
 * {@link PosixSemaphoreOps} checks (slot semjava61). NO case creates a host-visible
 * semaphore: queued calls use a nonexistent name without O_CREAT (-1/ENOENT).
 */
public final class semjava61SemaphoreCheck {
  private semjava61SemaphoreCheck() {}
  private static final int ENOENT = 2;
  private static final String MISSING = "/g37-" + java.util.UUID.randomUUID().toString().replace("-", "").substring(0, 24);
  private static int passed, failed;
  private static Scheduler s;
  private static NativeSegment seg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    PosixFdOps.selectNativeProfile();
    s = new Scheduler(1);
    seg = new NativeSegment(4096);
    try {
      run("regression.open-nocreat-enoent", semjava61SemaphoreCheck::openNoCreate);
      run("positive.unlink-missing", semjava61SemaphoreCheck::unlinkMissing);
      run("positive.static-name", semjava61SemaphoreCheck::staticName);
      run("positive.direct-jobs", semjava61SemaphoreCheck::directJobs);
      run("positive.all-bound", () -> req(PosixSemaphoreOps.allBound(), "symbols unbound"));
      run("negative.forged-handle", semjava61SemaphoreCheck::forgedHandle);
      run("negative.structural-faults", semjava61SemaphoreCheck::structural);
      run("negative.unterminated-name", semjava61SemaphoreCheck::unterminated);
    } finally {
      seg.close();
      s.shutdown();
    }
    System.out.println("semjava61 passed=" + passed + " failed=" + failed);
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
  private static Addr name(String p) {
    byte[] b = p.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < b.length; i++) seg.setByte(i, b[i]);
    seg.setByte(b.length, (byte) 0);
    return seg.addr(0);
  } /** One queued call: BLOCK, then the exact posted completion. */
  private static MessageSafeIoComplete await(Fiber f) {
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
  private static void openNoCreate() {
    Fiber f = parkable();
    int rc = PosixSemaphoreOps.sem_openSafe(f, name(MISSING), 0L, 0L, 0L);
    req(rc == Abi.BLOCK && f.state == FiberState.BLOCKED, "rc=" + rc + " fault=" + f.faultMessage());
    MessageSafeIoComplete c = await(f);
    req(c.result() == -1L && c.errno() == ENOENT && c.failureText() == null, "c=" + c);
    req(NativeOpLease.leasedCount(seg) == 0, "name lease stuck");
  }
  private static void unlinkMissing() {
    Fiber f = parkable();
    int rc = PosixSemaphoreOps.sem_unlinkSafe(f, name(MISSING));
    req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
    MessageSafeIoComplete c = await(f);
    req(c.result() == -1L && c.errno() == ENOENT && c.failureText() == null, "c=" + c);
    req(NativeOpLease.leasedCount(seg) == 0, "name lease stuck");
  }
  private static void staticName() {
    Fiber f = parkable();
    Addr st = Addr.staticBytes(MISSING.getBytes(StandardCharsets.UTF_8));
    int rc = PosixSemaphoreOps.sem_unlinkSafe(f, st);
    req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
    MessageSafeIoComplete c = await(f);
    req(c.result() == -1L && c.errno() == ENOENT && c.failureText() == null, "c=" + c);
  }
  /** Direct job/ABI: run() on this thread, errno cell and Addr handoff asserted. */
  private static void directJobs() throws Throwable {
    Addr a = name(MISSING);
    long len = MISSING.length() + 1L;
    NativeOpLease lease = NativeOpLease.acquireSpan(a, len);
    var job = new PosixSemaphoreOps.SemOpenJob(
        seg.segment().asSlice(0, len), null, lease, 0, 0, 0);
    long rc = job.run();
    req(rc == -1L && DeviceErrno.get() == ENOENT, "open rc/errno=" + rc + "/" + DeviceErrno.get());
    req(job.resultAddr() != null && job.resultAddr() == Addr.nullAddr(), "NULL handoff shape");
    job.release();
    req(NativeOpLease.leasedCount(seg) == 0, "direct lease stuck");
    NativeOpLease lease2 = NativeOpLease.acquireSpan(a, len);
    var job2 = new PosixSemaphoreOps.SemUnlinkJob(seg.segment().asSlice(0, len), null, lease2);
    req(job2.run() == -1L && DeviceErrno.get() == ENOENT, "unlink direct shape");
    job2.release();
    req(NativeOpLease.leasedCount(seg) == 0, "direct lease2 stuck");
  }
  /** A guest-allocated address is never passed to libc as a semaphore handle. */
  private static void forgedHandle() {
    Addr fake = seg.addr(0);
    Fiber f1 = parkable(), f2 = parkable(), f3 = parkable(), f4 = parkable();
    req(PosixSemaphoreOps.sem_postSafe(f1, fake) == Abi.FAULT, "post forged");
    req(PosixSemaphoreOps.sem_trywaitSafe(f2, fake) == Abi.FAULT, "trywait forged");
    req(PosixSemaphoreOps.sem_closeSafe(f3, fake) == Abi.FAULT, "close forged");
    req(PosixSemaphoreOps.sem_getvalueSafe(f4, fake, seg.addr(16)) == Abi.FAULT, "getvalue forged");
    req(f1.faultMessage().startsWith("REFUSED:") && f1.state != FiberState.BLOCKED, "fault shape");
    req(NativeOpLease.leasedCount(seg) == 0, "lease leaked on forged handle");
    req(PosixSemaphoreOps.sem_postSafe(parkable(), Addr.pure(7L)) == Abi.FAULT, "pure handle");
    req(PosixSemaphoreOps.sem_postSafe(parkable(), fake.plus(1L)) == Abi.FAULT, "offset handle");
    req(PosixSemaphoreOps.sem_postSafe(parkable(), null) == Abi.FAULT, "null handle");
  }
  private static void structural() {
    Addr a = name(MISSING);
    Fiber f1 = parkable(), f2 = parkable(), f3 = parkable(), f4 = parkable();
    req(PosixSemaphoreOps.sem_openSafe(f1, Addr.pure(0L), 0L, 0L, 0L) == Abi.FAULT, "pure name");
    req(PosixSemaphoreOps.sem_openSafe(f2, a, 1L << 40, 0L, 0L) == Abi.FAULT, "oflag lane");
    req(PosixSemaphoreOps.sem_openSafe(f3, a, 0L, 0L, -1L) == Abi.FAULT, "negative value");
    req(PosixSemaphoreOps.sem_openSafe(f4, a, 0L, 0L, 0x1_0000_0000L) == Abi.FAULT, "value lane");
    req(f1.faultMessage().startsWith("REFUSED:") && f1.state != FiberState.BLOCKED, "fault shape");
    boolean npe = false;
    try { PosixSemaphoreOps.sem_unlinkSafe(null, a); }
    catch (NullPointerException e) { npe = true; }
    req(npe, "null fiber did not throw");
    req(NativeOpLease.leasedCount(seg) == 0, "lease leaked on fault path");
  }
  private static void unterminated() {
    for (int i = 0; i < seg.byteSize(); i++) seg.setByte(i, (byte) 'x');
    Fiber f = parkable();
    req(PosixSemaphoreOps.sem_unlinkSafe(f, seg.addr(0)) == Abi.FAULT, "unterminated name");
    req(f.faultMessage().startsWith("REFUSED:"), "fault shape");
    req(NativeOpLease.leasedCount(seg) == 0, "lease leaked");
  }
}
