// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.locks.LockSupport;
/** WaitpidRace71 checks (slot rawrace71): cold-start publication race fan-out, pure refusal,
 * real native lookup, legacy JDK child guards on both raw legs. MUST run in a FRESH VM: the
 * first native-profile waitpid lookup happens inside the 8-thread race below, so no earlier
 * code path in this JVM may call waitpidAvailable/waitpid/waitpidStatus after profile select.
 * Run: timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.WaitPidRace71Check */
public final class WaitPidRace71Check {
  private WaitPidRace71Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static final List<NativeSegment> SEGS = new ArrayList<>();
  private static void check(String n, boolean ok, String d) {
    System.out.println((ok ? "ok " : "FAIL ") + n + (ok ? "" : ": " + d));
    if (!ok) FAILURES.add(n);
  }
  private static Fiber fiber(Scheduler s) {
    Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); f.w[0] = -999L; return f;
  }
  private static NativeSegment seg() {
    NativeSegment s = new NativeSegment(4L); s.setInt(0L, -999); SEGS.add(s); return s;
  }
  private static long spawnSh(String script) {
    return DirectoryAndProcessOps.spawnProcess(new String[] {"/bin/sh", "-c", script}, null);
  }
  /** Bounded WNOHANG sync-twin retries; returns kernel pid or -1. */
  private static int twinPoll(long pid, Addr st) {
    int rc = 0;
    for (int i = 0; i < 9000 && rc == 0; i++) {
      rc = PosixPidOps.waitpid(pid, st, 1L);
      if (rc == 0) LockSupport.parkNanos(1_000_000L);
    }
    return rc;
  }
  public static void main(String[] args) throws Exception {
    // ---- Pure phase (fresh VM, nothing selected): refusal caches no binding. ----
    check("pure.available-false", !PosixPidOps.waitpidAvailable(), "bound in pure profile");
    DeviceErrno.set(4242);
    String pureMsg = null;
    try { PosixPidOps.waitpidStatus(424242L, 1); } catch (IllegalStateException e) { pureMsg = e.getMessage(); }
    check("pure.waitpidStatus-refused", pureMsg != null && pureMsg.contains("REFUSED")
        && pureMsg.contains("native profile") && DeviceErrno.get() == 4242, "msg=" + pureMsg);
    // Legacy JDK child spawned while pure: posixUsable() is false, ProcessBuilder shape.
    long legHandle = spawnSh("sleep 3; exit 13");
    long legPid = DirectoryAndProcessOps.pidForHandle(legHandle);
    check("pure.legacy-spawned", legHandle > 0 && legPid > 0
        && DirectoryAndProcessOps.isLegacyHandle(legHandle), "h=" + legHandle + " pid=" + legPid);
    Scheduler sched = new Scheduler(1);
    try {
      PosixFdOps.selectNativeProfile(); PosixTermOps.selectNativeProfile(); SignalTerminal.selectNativeProfile();
      // ---- Regression (cold start): >2 threads race the FIRST waitpid lookup/publish.
      // waitpidBinding must publish the handle before the volatile waitpidTried flag can
      // be observed; a stale null handle read here answers false/-refused spuriously.
      int threads = 8;
      CountDownLatch ready = new CountDownLatch(threads), go = new CountDownLatch(1);
      AtomicInteger bad = new AtomicInteger();
      List<Thread> racers = new ArrayList<>();
      for (int t = 0; t < threads; t++) {
        final int ti = t;
        Thread th = new Thread(() -> {
          ready.countDown();
          try {
            go.await();
            for (int i = 0; i < 200; i++) if (!PosixPidOps.waitpidAvailable()) bad.incrementAndGet();
            if (ti % 2 == 0) for (int i = 0; i < 20; i++) {
              if (PosixPidOps.waitpidStatus(2_000_000_000L, PosixPidOps.WNOHANG) != -1) bad.incrementAndGet();
            }
          } catch (Throwable e) { bad.incrementAndGet(); }
        });
        racers.add(th); th.start();
      }
      ready.await(); go.countDown();
      for (Thread th : racers) { th.join(30_000L); if (th.isAlive()) bad.incrementAndGet(); }
      check("coldstart.race8-all-bound", bad.get() == 0 && PosixPidOps.waitpidAvailable(), "bad=" + bad.get());
      // Positive: real native lookup reaps a posix_spawn child exactly once (status leg).
      long hPos = spawnSh("exit 7"); long pidPos = DirectoryAndProcessOps.pidForHandle(hPos);
      int raw = PosixPidOps.waitpidStatus(pidPos, 0);
      int again = PosixPidOps.waitpidStatus(pidPos, 1);
      check("native.status-reaps-once", !DirectoryAndProcessOps.isLegacyHandle(hPos) && raw == (7 << 8)
          && again == -1 && DeviceErrno.get() == DeviceErrno.ECHILD
          && DirectoryAndProcessOps.waitForProcess(hPos) == 7, "raw=" + raw + " again=" + again);
      // Positive: sync twin (waitpid leg) claims the registry with the exact word.
      long hTwin = spawnSh("exit 11"); long pidTwin = DirectoryAndProcessOps.pidForHandle(hTwin);
      NativeSegment stTwin = seg();
      check("native.twin-reaps", twinPoll(pidTwin, Addr.nativeAddr(stTwin, 0)) == (int) pidTwin
          && stTwin.getInt(0L) == (11 << 8) && DirectoryAndProcessOps.waitForProcess(hTwin) == 11, "st=" + stTwin.getInt(0L));
      // ---- Legacy guard: raw legs must fail closed ECHILD with no downcall/reap.
      DeviceErrno.set(4242);
      int legPoll = PosixPidOps.waitpidStatus(legPid, 1);
      int legBlock = PosixPidOps.waitpidStatus(legPid, 0);
      check("legacy.status-guarded", legPoll == -1 && legBlock == -1
          && DeviceErrno.get() == DeviceErrno.ECHILD, "poll=" + legPoll + " block=" + legBlock);
      NativeSegment stLeg = seg(); DeviceErrno.set(4242);
      int legTwin = PosixPidOps.waitpid(legPid, Addr.nativeAddr(stLeg, 0), 1L);
      check("legacy.waitpid-guarded", legTwin == -1 && DeviceErrno.get() == DeviceErrno.ECHILD
          && stLeg.getInt(0L) == -999, "rc=" + legTwin + " errno=" + DeviceErrno.get());
      NativeSegment stLegI = seg(); Fiber fLegI = fiber(sched); DeviceErrno.set(4242);
      int legIrc = ProcessWaitOps.waitpid(fLegI, legPid, Addr.nativeAddr(stLegI, 0), 0L);
      check("legacy.interruptible-guarded", legIrc == Abi.CONTINUE && fLegI.w[0] == -1L
          && DeviceErrno.get() == DeviceErrno.ECHILD && stLegI.getInt(0L) == -999, "errno=" + DeviceErrno.get());
      // Legacy cancellation: park a handle wait on the running legacy child, cancel it,
      // then the raw guards must still hold and the JDK reaper must still own the exit.
      NativeSegment outLeg = seg(); Fiber fLeg = fiber(sched);
      int prc = ProcessWaitOps.waitForProcess(fLeg, legHandle, Addr.nativeAddr(outLeg, 0));
      CancelResult cr = CancelResult.LOST;
      if (prc == Abi.BLOCK) {
        synchronized (RtsLock.LOCK) { cr = ProcessWaitOps.LANE.cancel(fLeg, fLeg.waitToken); }
      }
      check("legacy.cancel-parked", prc == Abi.BLOCK ? cr == CancelResult.REMOVED && outLeg.getInt(0L) == -999
          : fLeg.w[0] == 0L && outLeg.getInt(0L) == 13, "prc=" + prc + " cr=" + cr);
      DeviceErrno.set(4242);
      int postCancel = PosixPidOps.waitpid(legPid, Addr.nativeAddr(stLeg, 0), 1L);
      check("legacy.post-cancel-guarded", postCancel == -1 && DeviceErrno.get() == DeviceErrno.ECHILD
          && stLeg.getInt(0L) == -999 && PosixPidOps.waitpidStatus(legPid, 1) == -1, "rc=" + postCancel);
      // No raw double-reap: the JDK-owned child still yields its exact code via the handle.
      check("legacy.jdk-reaper-owns-exit", DirectoryAndProcessOps.waitForProcess(legHandle) == 13, "not 13");
      DeviceErrno.set(4242);
      int postReap = PosixPidOps.waitpid(legPid, Addr.nativeAddr(stLeg, 0), 1L);
      check("neg.legacy-post-reap-echild", postReap == -1 && DeviceErrno.get() == DeviceErrno.ECHILD
          && stLeg.getInt(0L) == -999, "rc=" + postReap + " errno=" + DeviceErrno.get());
    } finally {
      if (legHandle > 0 && DirectoryAndProcessOps.cachedExit(legHandle) == null) {
        DirectoryAndProcessOps.terminateProcess(legHandle);
      }
      for (NativeSegment s : SEGS) { if (!s.isClosed()) s.close(); }
      sched.shutdown();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("WaitPidRace71Check: FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("WaitPidRace71Check: ok");
  }
}
