// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.locks.LockSupport;
/** SemaphoreWaitOps checks (slot semsched63) through the public sem_waitSafe /
 * sem_waitInterruptible legs. Offline always: forged/offset/null/static handles fault
 * closed and a SEMAPHORE_WAIT fiber classifies BLOCKED_ON_C_CALL. Named-semaphore
 * positives run only under -Dghcjvm.semwait63.namedSem=true (supervisor: private Linux
 * tmpfs namespace; unique name unlinked right after open, closed at the end).
 * Run: timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.SemaphoreWaitSched63Check */
public final class SemaphoreWaitSched63Check {
  private SemaphoreWaitSched63Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static Scheduler sched;
  private static void check(String n, boolean ok, String d) {
    System.out.println((ok ? "ok " : "FAIL ") + n + (ok ? "" : ": " + d));
    if (!ok) FAILURES.add(n);
  }
  private static Fiber fiber() {
    Fiber f = sched.newFiber(0); f.next = ContinueResume.frame(); f.w[0] = -999L; return f;
  }
  private static boolean awaitReady(Fiber f) {
    for (int i = 0; i < 8000; i++) {
      sched.caps.get(0).drainInbox();
      if (f.state == FiberState.READY && f.waitToken == null) return true;
      LockSupport.parkNanos(1_000_000L);
    }
    return false;
  }
  private static boolean awaitSettled(Fiber f, long wantW0) {
    return awaitReady(f) && f.w[0] == wantW0;
  }
  private static Addr awaitAddr(Fiber f) {
    for (int i = 0; i < 8000; i++) {
      sched.caps.get(0).drainInbox();
      Object v = f.r.length > 0 && f.r[0] instanceof Addr ? f.r[0] : f.parkR0;
      if (f.state == FiberState.READY && f.waitToken == null && v instanceof Addr a) return a;
      LockSupport.parkNanos(1_000_000L);
    }
    return null;
  }
  private static long callInt(Fiber f, int rc) {
    if (rc == Abi.CONTINUE) return f.w[0];
    return rc == Abi.BLOCK && awaitReady(f) ? f.w[0] : -777L;
  }
  private static long trywait(Addr sem) {
    Fiber f = fiber(); return callInt(f, PosixSemaphoreOps.sem_trywaitSafe(f, sem));
  }
  private static long post(Addr sem) {
    Fiber f = fiber(); return callInt(f, PosixSemaphoreOps.sem_postSafe(f, sem));
  }
  private static boolean hasReq(Fiber f) {
    synchronized (RtsLock.LOCK) {
      return f.waitToken instanceof WaitEdge e
          && (SemaphoreWaitOps.hasRequest(SemaphoreWaitOps.SAFE_LANE, f, e)
              || SemaphoreWaitOps.hasRequest(SemaphoreWaitOps.INTERRUPTIBLE_LANE, f, e));
    }
  }
  private static void negatives() {
    NativeSegment forged = new NativeSegment(128L);
    Fiber f1 = fiber(); Fiber f2 = fiber(); Fiber f3 = fiber(); Fiber f4 = fiber(); Fiber f5 = fiber();
    check("neg.forged-int", PosixSemaphoreOps.sem_waitInterruptible(f1, Addr.nativeAddr(forged, 0L)) == Abi.FAULT
        && f1.faultMessage() != null && f1.state != FiberState.BLOCKED, "forged interruptible");
    check("neg.forged-safe", PosixSemaphoreOps.sem_waitSafe(f2, Addr.nativeAddr(forged, 0L)) == Abi.FAULT, "forged safe");
    check("neg.offset", PosixSemaphoreOps.sem_waitInterruptible(f3, Addr.nativeAddr(forged, 8L)) == Abi.FAULT, "offset");
    check("neg.null", PosixSemaphoreOps.sem_waitSafe(f4, null) == Abi.FAULT, "null");
    check("neg.static", PosixSemaphoreOps.sem_waitInterruptible(f5,
        Addr.staticBytes(new byte[] {'/', 'x', 0})) == Abi.FAULT, "static");
    if (!forged.isClosed()) forged.close();
    Fiber fs = fiber();
    WaitEdge e = new WaitEdge(WaitEdge.Kind.SEMAPHORE_WAIT, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
        SemaphoreWaitOps.SAFE_LANE, fs, 0L);
    fs.state = FiberState.BLOCKED; fs.blockedOn = SemaphoreWaitOps.SAFE_LANE; fs.waitToken = e;
    check("status.blocked-on-c-call",
        ThreadOps.status(ThreadId.forFiber(fs))[0] == ThreadOps.BLOCKED_ON_C_CALL, "kind mapping");
    fs.waitToken = null;
    check("status.in-flight", ThreadOps.status(ThreadId.forFiber(fs))[0] == ThreadOps.BLOCKED_ON_C_CALL, "wait resource");
    fs.blockedOn = null;
    check("status.detached", ThreadOps.status(ThreadId.forFiber(fs))[0] == ThreadOps.NOT_BLOCKED, "no resource");
  }
  private static void positives() throws Exception {
    String name = "/jgs63" + ProcessHandle.current().pid() + "x" + System.nanoTime();
    Addr nameAddr = Addr.staticBytes(name.getBytes(StandardCharsets.US_ASCII));
    Fiber fOpen = fiber();
    int rc = PosixSemaphoreOps.sem_openSafe(fOpen, nameAddr, PosixFdOps.oCreat(), 0L, 1L);
    Addr sem = rc == Abi.BLOCK ? awaitAddr(fOpen) : null;
    check("open.settles-handle", sem != null && sem.profile() == Addr.Profile.NATIVE, "rc=" + rc);
    Fiber fUn = fiber();
    check("unlink.immediate-0", callInt(fUn, PosixSemaphoreOps.sem_unlinkSafe(fUn, nameAddr)) == 0L, "unlink");
    Fiber fW = fiber(); // regression/positive: claim settles 0 and decrements the count
    rc = PosixSemaphoreOps.sem_waitInterruptible(fW, sem);
    check("waitint.parks", rc == Abi.BLOCK && fW.state == FiberState.BLOCKED && hasReq(fW), "rc=" + rc);
    check("waitint.settles-0", awaitSettled(fW, 0L), "w0=" + fW.w[0]);
    check("waitint.claim-decremented", trywait(sem) == -1L, "trywait after claim");
    Fiber fC = fiber(); // active-wait lease: close refuses, waiter is not starved
    rc = PosixSemaphoreOps.sem_waitInterruptible(fC, sem);
    check("activewait.parks", rc == Abi.BLOCK && hasReq(fC), "rc=" + rc);
    Fiber fClose1 = fiber();
    int crc = PosixSemaphoreOps.sem_closeSafe(fClose1, sem);
    check("activewait.close-refused", crc == Abi.BLOCK && awaitReady(fClose1)
        && fClose1.faultMessage() != null, "rc=" + crc + " fault=" + fClose1.faultMessage());
    check("activewait.post-0", post(sem) == 0L, "post during refused close");
    check("activewait.settles-0", awaitSettled(fC, 0L), "w0=" + fC.w[0]);
    Fiber fX = fiber(); // cancel before claim (value 0) eats no token
    rc = PosixSemaphoreOps.sem_waitInterruptible(fX, sem);
    check("cancelwait.parks", rc == Abi.BLOCK, "rc=" + rc);
    CancelResult cr;
    synchronized (RtsLock.LOCK) { cr = SemaphoreWaitOps.INTERRUPTIBLE_LANE.cancel(fX, fX.waitToken); }
    check("cancelwait.removed", cr == CancelResult.REMOVED, "cr=" + cr);
    check("cancelwait.post-0", post(sem) == 0L, "post");
    for (int i = 0; i < 200; i++) LockSupport.parkNanos(1_000_000L);
    check("cancelwait.token-intact", trywait(sem) == 0L, "trywait after cancel+post");
    Fiber fU = fiber(); // safe wait refuses cancel, then wakes on post
    rc = PosixSemaphoreOps.sem_waitSafe(fU, sem);
    check("safewait.parks", rc == Abi.BLOCK, "rc=" + rc);
    synchronized (RtsLock.LOCK) { cr = SemaphoreWaitOps.SAFE_LANE.cancel(fU, fU.waitToken); }
    check("safewait.cancel-refused", cr == CancelResult.NOT_INTERRUPTIBLE, "cr=" + cr);
    check("safewait.post-0", post(sem) == 0L, "post");
    check("safewait.settles-0", awaitSettled(fU, 0L), "w0=" + fU.w[0]);
    Fiber fClose2 = fiber(); // lease drained: close succeeds, closed handle faults
    check("close.after-wait-0", callInt(fClose2, PosixSemaphoreOps.sem_closeSafe(fClose2, sem)) == 0L, "close");
    Fiber fD = fiber();
    check("neg.closed-handle", PosixSemaphoreOps.sem_waitInterruptible(fD, sem) == Abi.FAULT, "closed");
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    sched = new Scheduler(1);
    try {
      negatives();
      if (Boolean.getBoolean("ghcjvm.semwait63.namedSem")) positives();
      else System.out.println("skip named-semaphore positives: -Dghcjvm.semwait63.namedSem not set");
    } finally {
      sched.shutdown();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("SemaphoreWaitSched63Check: FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("SemaphoreWaitSched63Check: ok");
  }
}
