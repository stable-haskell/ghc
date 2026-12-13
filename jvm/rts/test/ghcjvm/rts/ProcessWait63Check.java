// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.locks.LockSupport;
/** ProcessWait checks (slot waitfix63): terminal-only claim, claim-loser cache re-read, sync
 * twin registry claim (incl. NULL status), cancel-after-claim raw preservation, SIGINT -2.
 * Real owned children only. Run: timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.ProcessWait63Check */
public final class ProcessWait63Check {
  private ProcessWait63Check() {}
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
  private static long spawnSh(String script) {
    return DirectoryAndProcessOps.spawnProcess(new String[] {"/bin/sh", "-c", script}, null);
  }
  /** Bounded WNOHANG raw retries on fresh fibers; returns settled w[0] (word lands in st). */
  private static long rawPoll(Scheduler s, long pid, NativeSegment st) {
    long got = 0L;
    for (int i = 0; i < 9000 && got == 0L; i++) {
      Fiber fw = fiber(s); ProcessWaitOps.waitpid(fw, pid, Addr.nativeAddr(st, 0), 1L); got = fw.w[0];
      if (got == 0L) LockSupport.parkNanos(1_000_000L);
    }
    return got;
  }
  /** Wait a handle wait out (inline settle or parked completion); guest word lands in out. */
  private static boolean handleWait(Fiber f, long h, NativeSegment out) {
    int rc = ProcessWaitOps.waitForProcess(f, h, Addr.nativeAddr(out, 0));
    return rc == Abi.CONTINUE ? f.w[0] == 0L : awaitSettled(f, 0L);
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
    PosixFdOps.selectNativeProfile(); PosixTermOps.selectNativeProfile(); SignalTerminal.selectNativeProfile();
    check("waitpid.available", PosixPidOps.waitpidAvailable(), "missing native waitpid");
    Scheduler sched = new Scheduler(1);
    try {
      // Regression (terminal-only): continued/stopped words never claim a live child.
      long hLive = spawnSh("sleep 30"); long pidLive = DirectoryAndProcessOps.pidForHandle(hLive);
      check("nonterminal.continued-minus2", DirectoryAndProcessOps.claimRawReaped(pidLive, 0xffff) == -2L, "claimed");
      check("nonterminal.stopped-minus2", DirectoryAndProcessOps.claimRawReaped(pidLive, 0x7f | (19 << 8)) == -2L, "claimed");
      check("nonterminal.not-cached", DirectoryAndProcessOps.cachedExit(hLive) == null && DirectoryAndProcessOps.handleForPid(pidLive) == hLive, "untracked/cached");
      DirectoryAndProcessOps.terminateProcess(hLive); NativeSegment outLive = seg();
      check("nonterminal.child-still-waitable", handleWait(fiber(sched), hLive, outLive) && outLive.getInt(0L) == -15, "out=" + outLive.getInt(0L));
      // Positive: SIGINT death decodes to -2 through the guest word (never the running sentinel).
      long hInt = spawnSh("kill -INT $$"); NativeSegment outInt = seg();
      check("sigint.decoded-minus2", handleWait(fiber(sched), hInt, outInt) && outInt.getInt(0L) == -2, "out=" + outInt.getInt(0L));
      // Positive: two concurrent same-handle waiters both settle from the winner's cache.
      long hTwo = spawnSh("sleep 1; exit 5");
      NativeSegment outA = seg(), outB = seg(); Fiber fA = fiber(sched), fB = fiber(sched);
      int rcA = ProcessWaitOps.waitForProcess(fA, hTwo, Addr.nativeAddr(outA, 0));
      int rcB = ProcessWaitOps.waitForProcess(fB, hTwo, Addr.nativeAddr(outB, 0));
      boolean doneA = rcA == Abi.CONTINUE ? fA.w[0] == 0L : awaitSettled(fA, 0L);
      boolean doneB = rcB == Abi.CONTINUE ? fB.w[0] == 0L : awaitSettled(fB, 0L);
      check("losers.concurrent.same-handle", doneA && doneB && outA.getInt(0L) == 5 && outB.getInt(0L) == 5, "a=" + outA.getInt(0L) + " b=" + outB.getInt(0L));
      // Regression (sync twin): unsafe waitpid claims the registry; handle wait reads cache.
      long hTwin = spawnSh("exit 11"); long pidTwin = DirectoryAndProcessOps.pidForHandle(hTwin);
      NativeSegment stTwin = seg(); int trc = twinPoll(pidTwin, Addr.nativeAddr(stTwin, 0));
      check("twin.claims-registry", trc == (int) pidTwin && stTwin.getInt(0L) == (11 << 8) && DirectoryAndProcessOps.waitForProcess(hTwin) == 11, "rc=" + trc);
      // Regression (status null): NULL-status twin reap still claims the registry.
      long hNull = spawnSh("exit 12"); long pidNull = DirectoryAndProcessOps.pidForHandle(hNull);
      int nrc = twinPoll(pidNull, null);
      check("twin.null-status-claims", nrc == (int) pidNull && DirectoryAndProcessOps.waitForProcess(hNull) == 12, "rc=" + nrc);
      // Negative: raw wait after a handle claim fails closed ECHILD (fresh cell), word untouched.
      long hDbl = spawnSh("exit 3"); NativeSegment outDbl = seg();
      boolean dblDone = handleWait(fiber(sched), hDbl, outDbl);
      NativeSegment stDbl = seg(); Fiber fDbl2 = fiber(sched); DeviceErrno.set(4242);
      int drc = ProcessWaitOps.waitpid(fDbl2, DirectoryAndProcessOps.pidForHandle(hDbl), Addr.nativeAddr(stDbl, 0), 1L);
      check("neg.double-reap-echild", dblDone && drc == Abi.CONTINUE && fDbl2.w[0] == -1L && DeviceErrno.get() == DeviceErrno.ECHILD && stDbl.getInt(0L) == -999, "errno=" + DeviceErrno.get());
      // Positive: mixed raw+handle waiters; handle waiter always gets the code.
      long hMix = spawnSh("sleep 1; exit 6"); long pidMix = DirectoryAndProcessOps.pidForHandle(hMix);
      NativeSegment stMix = seg(), outMix = seg(); Fiber fMixR = fiber(sched), fMixH = fiber(sched);
      ProcessWaitOps.waitpid(fMixR, pidMix, Addr.nativeAddr(stMix, 0), 0L);
      boolean doneH = handleWait(fMixH, hMix, outMix);
      boolean rawWon = fMixR.w[0] == pidMix && stMix.getInt(0L) == (6 << 8);
      boolean rawLost = rawWon || awaitSettled(fMixR, -1L);
      check("mixed.handle-always-wins-code", doneH && outMix.getInt(0L) == 6 && rawLost, "h=" + outMix.getInt(0L));
      // Positive: cancel a parked raw waiter before exit; a retry reaps the exact word once.
      long hCan = spawnSh("sleep 1; exit 9"); long pidCan = DirectoryAndProcessOps.pidForHandle(hCan);
      NativeSegment stCan = seg(), stRetry = seg(); Fiber fCan = fiber(sched);
      int rc = ProcessWaitOps.waitpid(fCan, pidCan, Addr.nativeAddr(stCan, 0), 0L);
      check("cancelraw.parks", rc == Abi.BLOCK, "rc=" + rc);
      CancelResult cr; synchronized (RtsLock.LOCK) { cr = ProcessWaitOps.LANE.cancel(fCan, fCan.waitToken); }
      stCan.setInt(0L, 0x15151515);
      long got = cr == CancelResult.REMOVED ? rawPoll(sched, pidCan, stRetry) : -1L;
      check("cancelraw.retry-reaps-word", cr == CancelResult.REMOVED && got == pidCan && stRetry.getInt(0L) == (9 << 8), "got=" + got);
      check("cancelraw.output-untouched", stCan.getInt(0L) == 0x15151515, "late status write");
      // Cancel racing the exit: cancel wins -> retry reaps; settle wins -> word delivered exactly once.
      for (int t = 0; t < 4; t++) {
        long hRace = spawnSh("sleep 0.05; exit 9"); long pidRace = DirectoryAndProcessOps.pidForHandle(hRace);
        NativeSegment stRace = seg(); Fiber fRace = fiber(sched);
        int rrc = ProcessWaitOps.waitpid(fRace, pidRace, Addr.nativeAddr(stRace, 0), 0L);
        if (rrc != Abi.BLOCK) {
          check("cancelrace" + t, fRace.w[0] == pidRace && stRace.getInt(0L) == (9 << 8), "inline settle");
          continue;
        }
        LockSupport.parkNanos(50_000_000L);
        CancelResult crr; synchronized (RtsLock.LOCK) { crr = ProcessWaitOps.LANE.cancel(fRace, fRace.waitToken); }
        if (crr == CancelResult.REMOVED) {
          long rg = rawPoll(sched, pidRace, seg());
          check("cancelrace" + t + ".removed-retry", rg == pidRace, "got=" + rg + " pid=" + pidRace);
        } else {
          boolean win = awaitSettled(fRace, pidRace) && stRace.getInt(0L) == (9 << 8);
          check("cancelrace" + t + ".lost-delivered", win, "w0=" + fRace.w[0] + " word=" + stRace.getInt(0L));
        }
      }
      // Negatives: selector EINVAL and unknown-handle EBADF, words untouched.
      NativeSegment stSel = seg(); Fiber fSel = fiber(sched); DeviceErrno.set(4242);
      int src = ProcessWaitOps.waitpid(fSel, -1L, Addr.nativeAddr(stSel, 0), 0L);
      check("neg.selector-einval", src == Abi.CONTINUE && fSel.w[0] == -1L && DeviceErrno.get() == DeviceErrno.EINVAL && stSel.getInt(0L) == -999, "errno=" + DeviceErrno.get());
      NativeSegment outUnk = seg(); Fiber fUnk = fiber(sched); DeviceErrno.set(4242);
      int urc = ProcessWaitOps.waitForProcess(fUnk, 987654321L, Addr.nativeAddr(outUnk, 0));
      check("neg.unknown-handle-ebadf", urc == Abi.CONTINUE && fUnk.w[0] == -1L && DeviceErrno.get() == DeviceErrno.EBADF && outUnk.getInt(0L) == -999, "errno=" + DeviceErrno.get());
    } finally {
      for (NativeSegment s : SEGS) { if (!s.isClosed()) s.close(); }
      sched.shutdown();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("ProcessWait63Check: FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("ProcessWait63Check: ok");
  }
}
