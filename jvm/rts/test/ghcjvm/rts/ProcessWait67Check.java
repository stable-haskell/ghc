// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.locks.LockSupport;
/** Waitclaim67 checks: terminal-only orphan preserve, generation guard, eldest eviction,
 * exclusive reap + sync-twin orphan consume, no phantom orphan after sync handle wait.
 * Real owned children only; temp dirs only via spawn fixtures. Run: timeout 120 java
 * --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.ProcessWait67Check */
public final class ProcessWait67Check {
  private ProcessWait67Check() {}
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
  private static boolean awaitSettled(Fiber f, long wantW0) {
    for (int i = 0; i < 9000; i++) {
      f.scheduler.caps.get(0).drainInbox();
      if (f.state == FiberState.READY) {
        return f.waitToken == null && f.blockedOn == null && f.w[0] == wantW0;
      }
      LockSupport.parkNanos(1_000_000L);
    }
    return false;
  }
  private static boolean handleWait(Fiber f, long h, NativeSegment out) {
    int rc = ProcessWaitOps.waitForProcess(f, h, Addr.nativeAddr(out, 0));
    return rc == Abi.CONTINUE ? f.w[0] == 0L : awaitSettled(f, 0L);
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile(); PosixTermOps.selectNativeProfile(); SignalTerminal.selectNativeProfile();
    check("waitpid.available", PosixPidOps.waitpidAvailable(), "missing native waitpid");
    Scheduler sched = new Scheduler(1);
    try {
      // Regression (fix3): non-terminal words are never preserved as orphans.
      long hLive = spawnSh("sleep 30"); long pidLive = DirectoryAndProcessOps.pidForHandle(hLive);
      DirectoryAndProcessOps.preserveRawOnCancel(pidLive, 0xffff);
      DirectoryAndProcessOps.preserveRawOnCancel(pidLive, 0x7f | (19 << 8));
      check("orphan.nonterminal-refused", DirectoryAndProcessOps.consumeOrphanRaw(pidLive) == null, "preserved");
      // Regression (fix1): while the pid is live-registered, preserve is generation-refused.
      DirectoryAndProcessOps.preserveRawOnCancel(pidLive, 7 << 8);
      check("orphan.live-generation-refused", DirectoryAndProcessOps.consumeOrphanRaw(pidLive) == null, "preserved");
      check("orphan.live-untouched", DirectoryAndProcessOps.handleForPid(pidLive) == hLive
          && DirectoryAndProcessOps.cachedExit(hLive) == null, "untracked/cached");
      DirectoryAndProcessOps.terminateProcess(hLive); NativeSegment outLive = seg();
      check("orphan.live-still-waitable", handleWait(fiber(sched), hLive, outLive) && outLive.getInt(0L) == -15, "out=" + outLive.getInt(0L));
      // Regression (fix1 capacity): eldest evicted at capacity, newest retained.
      long base = 2_000_000L;
      for (int i = 0; i < 1025; i++) DirectoryAndProcessOps.preserveRawOnCancel(base + i, 7 << 8);
      boolean eldestGone = DirectoryAndProcessOps.consumeOrphanRaw(base) == null;
      Integer newest = DirectoryAndProcessOps.consumeOrphanRaw(base + 1024);
      check("orphan.capacity-evicts-eldest", eldestGone && newest != null && newest == (7 << 8), "newest=" + newest);
      for (int i = 1; i < 1024; i++) DirectoryAndProcessOps.consumeOrphanRaw(base + i);
      // A kernel winner must never expose a second successful raw wait.
      // The old eager save produced a second rc=pid instead of ECHILD.
      long hOnce = spawnSh("exit 7"), pidOnce = DirectoryAndProcessOps.pidForHandle(hOnce);
      int raw = PosixPidOps.waitpidStatus(pidOnce, 0);
      NativeSegment dup = seg();
      int again = PosixPidOps.waitpid(pidOnce, Addr.nativeAddr(dup, 0), 1L);
      check("raw.exactly-one", raw == (7 << 8) && again == -1 && dup.getInt(0) == -999
          && DeviceErrno.get() == DeviceErrno.ECHILD, "raw=" + raw + " again=" + again);
      // Reproduce the state of a kernel reap that then lost to cancellation.
      DirectoryAndProcessOps.preserveRawOnCancel(pidOnce, raw);
      DeviceErrno.set(4242);
      check("twin.consumes-cancel-orphan",
          PosixPidOps.waitpid(pidOnce, Addr.nativeAddr(dup, 0), 1L) == pidOnce
          && dup.getInt(0) == (7 << 8) && DeviceErrno.get() == 4242, "status=" + dup.getInt(0));
      check("twin.orphan-consumed-once", PosixPidOps.waitpid(pidOnce, Addr.nativeAddr(seg(), 0), 1L) == -1
          && DeviceErrno.get() == DeviceErrno.ECHILD, "errno=" + DeviceErrno.get());
      // If cancellation precedes exit no poller owns the child. A synchronous
      // retry must still obtain its exact status, from the kernel or the cache.
      long hCan = spawnSh("sleep 0.2; exit 9"); long pidCan = DirectoryAndProcessOps.pidForHandle(hCan);
      NativeSegment stCan = seg(); Fiber fCan = fiber(sched);
      int rc = ProcessWaitOps.waitpid(fCan, pidCan, Addr.nativeAddr(stCan, 0), 0L);
      CancelResult cr = CancelResult.LOST;
      if (rc == Abi.BLOCK) {
        synchronized (RtsLock.LOCK) { cr = ProcessWaitOps.LANE.cancel(fCan, fCan.waitToken); }
      }
      NativeSegment stTwin = seg(); DeviceErrno.set(4242);
      int trc = PosixPidOps.waitpid(pidCan, Addr.nativeAddr(stTwin, 0), 0L);
      check("cancel.raw-retry", rc == Abi.BLOCK && cr == CancelResult.REMOVED && stCan.getInt(0) == -999
          && trc == (int) pidCan && stTwin.getInt(0L) == (9 << 8) && DeviceErrno.get() == 4242,
          "rc=" + rc + " cr=" + cr + " trc=" + trc + " errno=" + DeviceErrno.get());
      // Positive: registry cache intact after twin consumption; handle wait still serves it.
      NativeSegment outCan = seg();
      check("twin.handle-cache-intact", handleWait(fiber(sched), hCan, outCan) && outCan.getInt(0L) == 9, "out=" + outCan.getInt(0L));
      // Negative: second twin attempt fails closed ECHILD (orphan consumed exactly once).
      DeviceErrno.set(4242);
      int trc2 = PosixPidOps.waitpid(pidCan, Addr.nativeAddr(seg(), 0), 1L);
      check("neg.twin-second-echild", trc2 == -1 && DeviceErrno.get() == DeviceErrno.ECHILD, "rc=" + trc2 + " errno=" + DeviceErrno.get());
      // Regression (fix2 discard): sync handle wait leaves no phantom orphan behind.
      long hSync = spawnSh("exit 21");
      check("sync.handle-wait", DirectoryAndProcessOps.waitForProcess(hSync) == 21, "wrong code");
      NativeSegment stSync = seg(); Fiber fSync = fiber(sched); DeviceErrno.set(4242);
      long pidSync = DirectoryAndProcessOps.pidForHandle(hSync);
      int src = ProcessWaitOps.waitpid(fSync, pidSync, Addr.nativeAddr(stSync, 0), 1L);
      check("neg.no-phantom-orphan", src == Abi.CONTINUE && fSync.w[0] == -1L
          && DeviceErrno.get() == DeviceErrno.ECHILD && stSync.getInt(0L) == -999, "errno=" + DeviceErrno.get());
      // Negative: explicit unsupported selector stays EINVAL, word untouched.
      NativeSegment stSel = seg(); Fiber fSel = fiber(sched); DeviceErrno.set(4242);
      int erc = ProcessWaitOps.waitpid(fSel, -1L, Addr.nativeAddr(stSel, 0), 0L);
      check("neg.selector-einval", erc == Abi.CONTINUE && fSel.w[0] == -1L && DeviceErrno.get() == DeviceErrno.EINVAL
          && stSel.getInt(0L) == -999, "errno=" + DeviceErrno.get());
    } finally {
      for (NativeSegment s : SEGS) { if (!s.isClosed()) s.close(); }
      sched.shutdown();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("ProcessWait67Check: FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("ProcessWait67Check: ok");
  }
}
