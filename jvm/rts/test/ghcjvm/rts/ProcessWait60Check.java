// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.locks.LockSupport;
/** ProcessWaitOps checks (slot waitops60): signal-death regression (-15, never the running
 * sentinel), exit-code inline/parked positives through the guest word, raw waitpid claim,
 * cancel-then-rewait from cache, and fail-closed selector/range/double-reap negatives.
 * Run: timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.ProcessWait60Check */
public final class ProcessWait60Check {
  private ProcessWait60Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static void check(String n, boolean ok, String d) {
    System.out.println((ok ? "ok " : "FAIL ") + n + (ok ? "" : ": " + d));
    if (!ok) FAILURES.add(n);
  }
  private static Fiber fiber(Scheduler s) {
    Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); f.w[0] = -999L; return f;
  }
  private static boolean awaitSettled(Fiber f, long wantW0) {
    for (int i = 0; i < 8000; i++) {
      f.scheduler.caps.get(0).drainInbox();
      if (f.state == FiberState.READY) {
        return f.waitToken == null && f.blockedOn == null && f.w[0] == wantW0;
      }
      LockSupport.parkNanos(1_000_000L);
    }
    return false;
  }
  private static long spawnSh(String script) {
    return DirectoryAndProcessOps.spawnProcess(new String[] {"/bin/sh", "-c", script}, null);
  }
  private static boolean hasReq(Fiber f) {
    synchronized (RtsLock.LOCK) {
      return f.waitToken instanceof WaitEdge e && ProcessWaitOps.hasRequest(ProcessWaitOps.LANE, f, e);
    }
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    check("waitpid.available", PosixPidOps.waitpidAvailable(), "missing native waitpid");
    Scheduler sched = new Scheduler(1);
    List<NativeSegment> segs = new ArrayList<>();
    try {
      // Regression: SIGTERM death decodes to -15 (not PROCESS_RUNNING, not 143).
      long hTerm = spawnSh("kill -TERM $$");
      check("spawn.term", hTerm > 0, "h=" + hTerm);
      long pidTerm = DirectoryAndProcessOps.pidForHandle(hTerm);
      NativeSegment outTerm = new NativeSegment(4L); segs.add(outTerm); outTerm.setInt(0L, -999);
      Fiber fTerm = fiber(sched);
      int rc = ProcessWaitOps.waitForProcess(fTerm, hTerm, Addr.nativeAddr(outTerm, 0));
      boolean done = rc == Abi.CONTINUE ? fTerm.w[0] == 0L : awaitSettled(fTerm, 0L);
      check("term.settles-0", done, "rc=" + rc + " w0=" + fTerm.w[0]);
      check("term.decoded-minus15", outTerm.getInt(0L) == -15, "out=" + outTerm.getInt(0L));
      // Negative: raw waitpid after the claim loses with a FRESH ECHILD cell.
      DeviceErrno.set(4242);
      NativeSegment st0 = new NativeSegment(4L); segs.add(st0); st0.setInt(0L, -999);
      Fiber f0 = fiber(sched);
      rc = ProcessWaitOps.waitpid(f0, pidTerm, Addr.nativeAddr(st0, 0), 1L);
      check("double-reap.minus1-echild", rc == Abi.CONTINUE && f0.w[0] == -1L
          && DeviceErrno.get() == DeviceErrno.ECHILD && st0.getInt(0L) == -999,
          "rc=" + rc + " w0=" + f0.w[0] + " errno=" + DeviceErrno.get());
      // Positive: exit 7 through the guest word (inline or parked, either settles).
      long h7 = spawnSh("exit 7");
      NativeSegment out7 = new NativeSegment(4L); segs.add(out7); out7.setInt(0L, -999);
      Fiber f7 = fiber(sched);
      rc = ProcessWaitOps.waitForProcess(f7, h7, Addr.nativeAddr(out7, 0));
      done = rc == Abi.CONTINUE ? f7.w[0] == 0L : awaitSettled(f7, 0L);
      check("exit7.settles-0", done && out7.getInt(0L) == 7,
          "rc=" + rc + " w0=" + f7.w[0] + " out=" + out7.getInt(0L));
      // Positive: raw waitpid WNOHANG claims exit 3; word is 3<<8, result is the pid.
      long h3 = spawnSh("exit 3");
      long pid3 = DirectoryAndProcessOps.pidForHandle(h3);
      NativeSegment st3 = new NativeSegment(4L); segs.add(st3); st3.setInt(0L, -999);
      long got = 0L;
      for (int i = 0; i < 5000 && got == 0L; i++) {
        Fiber fw = fiber(sched);
        ProcessWaitOps.waitpid(fw, pid3, Addr.nativeAddr(st3, 0), 1L);
        got = fw.w[0];
        if (got == 0L) LockSupport.parkNanos(1_000_000L);
      }
      check("rawpid.claims-exit3", got == pid3 && st3.getInt(0L) == (3 << 8),
          "got=" + got + " pid=" + pid3 + " word=" + st3.getInt(0L));
      // Positive: a running child parks (BLOCK) and wakes on exit.
      long hSleep = spawnSh("sleep 1");
      NativeSegment outS = new NativeSegment(4L); segs.add(outS); outS.setInt(0L, -999);
      Fiber fS = fiber(sched);
      rc = ProcessWaitOps.waitForProcess(fS, hSleep, Addr.nativeAddr(outS, 0));
      check("sleep.parks", rc == Abi.BLOCK && fS.state == FiberState.BLOCKED && hasReq(fS), "rc=" + rc);
      check("sleep.wakes-0", awaitSettled(fS, 0L) && outS.getInt(0L) == 0,
          "w0=" + fS.w[0] + " out=" + outS.getInt(0L));
      // Cancel a parked waiter; the child exits later and a re-wait reads the cache.
      long hCancel = spawnSh("sleep 1");
      NativeSegment outC = new NativeSegment(4L); segs.add(outC); outC.setInt(0L, -999);
      Fiber fC = fiber(sched);
      rc = ProcessWaitOps.waitForProcess(fC, hCancel, Addr.nativeAddr(outC, 0));
      check("cancel.parks", rc == Abi.BLOCK, "rc=" + rc);
      CancelResult cr;
      synchronized (RtsLock.LOCK) { cr = ProcessWaitOps.LANE.cancel(fC, fC.waitToken); }
      check("cancel.removed", cr == CancelResult.REMOVED, "cr=" + cr);
      outC.setInt(0L, 0x15151515); // caller has reused the cancelled output
      NativeSegment outC2 = new NativeSegment(4L); segs.add(outC2); outC2.setInt(0L, -999);
      Fiber fC2 = fiber(sched);
      rc = ProcessWaitOps.waitForProcess(fC2, hCancel, Addr.nativeAddr(outC2, 0));
      done = rc == Abi.CONTINUE ? fC2.w[0] == 0L : awaitSettled(fC2, 0L);
      check("cancel.output-untouched", outC.getInt(0L) == 0x15151515, "late status write");
      check("cancel.rewait-cached-0", done && outC2.getInt(0L) == 0,
          "rc=" + rc + " w0=" + fC2.w[0] + " out=" + outC2.getInt(0L));
      // Negatives: selector pid, out-of-int32 pid, bad option bits: -1/EINVAL, word untouched.
      long[][] bad = {{-1L, 0L}, {0L, 0L}, {1L << 40, 0L}, {2L, 1L << 20}};
      String[] names = {"neg.selector-any", "neg.selector-zero", "neg.pid-range", "neg.options"};
      for (int i = 0; i < bad.length; i++) {
        NativeSegment stB = new NativeSegment(4L); segs.add(stB); stB.setInt(0L, -999);
        Fiber fB = fiber(sched);
        DeviceErrno.set(4242);
        int brc = ProcessWaitOps.waitpid(fB, bad[i][0], Addr.nativeAddr(stB, 0), bad[i][1]);
        check(names[i], brc == Abi.CONTINUE && fB.w[0] == -1L
            && DeviceErrno.get() == DeviceErrno.EINVAL && stB.getInt(0L) == -999,
            "rc=" + brc + " w0=" + fB.w[0] + " errno=" + DeviceErrno.get());
      }
      // Negative: unknown handle fails closed EBADF without touching the word.
      NativeSegment outU = new NativeSegment(4L); segs.add(outU); outU.setInt(0L, -999);
      Fiber fU = fiber(sched);
      rc = ProcessWaitOps.waitForProcess(fU, 987654321L, Addr.nativeAddr(outU, 0));
      check("neg.unknown-handle", rc == Abi.CONTINUE && fU.w[0] == -1L
          && DeviceErrno.get() == DeviceErrno.EBADF && outU.getInt(0L) == -999,
          "rc=" + rc + " w0=" + fU.w[0] + " errno=" + DeviceErrno.get());
    } finally {
      for (NativeSegment s : segs) {
        if (!s.isClosed()) s.close();
      }
      sched.shutdown();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("ProcessWait60Check: FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("ProcessWait60Check: ok");
  }
}
