// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * W311 triad check: PosixFdTable negative-fd bounds + self-dup2 lock/epoch
 * no-op, PosixSpawnOps failure cleanup/errno (T1780/process shape),
 * ProcessWaitOps fail-closed lanes, WaitStatusOps decoding, Delay
 * negative/overflow parking. Fresh VM required (native spawn legs).
 * Prints {@code w311-check PASS} and exits 0 only when every leg holds.
 */
public final class FdTableSpawnWaitW311Check {
  private FdTableSpawnWaitW311Check() {}

  private static int failures;
  private static final List<NativeSegment> SEGS = new ArrayList<>();

  private static void ck(String name, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + name);
    if (!ok) failures++;
  }

  private static boolean throwsIAE(Runnable r) {
    try {
      r.run();
      return false;
    } catch (IllegalArgumentException e) {
      return true;
    }
  }

  private static NativeSegment seg(long bytes) {
    NativeSegment s = new NativeSegment(bytes);
    SEGS.add(s);
    return s;
  }

  private static Addr cstr(String text) {
    byte[] b = text.getBytes(StandardCharsets.UTF_8);
    NativeSegment s = seg(b.length + 1L);
    for (int i = 0; i < b.length; i++) {
      s.setByte(i, b[i]);
    }
    return Addr.nativeAddr(s, 0L);
  }

  private static Addr cArray(String... items) {
    NativeSegment arr = seg((items.length + 1L) * 8L);
    Addr base = Addr.nativeAddr(arr, 0L);
    for (int i = 0; i < items.length; i++) {
      NativePointerStoreOps.writeAddrOff(base, i, cstr(items[i]));
    }
    return base;
  }

  private static Addr slot4() {
    return Addr.nativeAddr(seg(4L), 0L);
  }

  private static int runSpawn(String prog, int[] wantErrno, String[] wantDoing) {
    NativeSegment failed = seg(8L);
    Addr failedAddr = Addr.nativeAddr(failed, 0L);
    int h = PosixSpawnOps.runInteractiveProcess(
        cArray(prog), Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L,
        slot4(), slot4(), slot4(), Addr.nullAddr(), Addr.nullAddr(), 0L, failedAddr);
    wantErrno[0] = DeviceErrno.get();
    if (wantDoing != null) {
      wantDoing[0] = CStringOps.decodeCString(failedAddr.readAddrOff(0L));
    }
    return h;
  }

  public static void main(String[] args) {
    // --- Regression: negative fds must never enter the fd table / lock registry.
    ck("reg-neg-lockfile",
        PosixFdTable.lockFile(-1, 7L, 7L, 1) == -1
            && PosixFdTable.lockFile(-5L) == -1
            && PosixFdTable.unlockFile(-1L) == 1);
    ck("reg-neg-note-closed",
        throwsIAE(() -> PosixFdTable.noteClosed(-3)) && !PosixFdTable.isKnownClosed(-3));
    ck("reg-neg-note-opened",
        throwsIAE(() -> PosixFdTable.noteOpened(-3)) && PosixFdTable.describeForTest(-3) == -1L);
    PosixFdTable.forgetForTest(91);
    ck("reg-neg-note-alias-target",
        throwsIAE(() -> PosixFdTable.noteAlias(-3, 5)) && PosixFdTable.describeForTest(-3) == -1L);
    ck("reg-neg-note-alias-source",
        throwsIAE(() -> PosixFdTable.noteAlias(91, -3)) && PosixFdTable.describeForTest(91) == -1L);

    // --- Regression: dup2(x,x) on an unknown-but-open x is a kernel no-op:
    // it materializes the mirror row but must keep any lock hold and epoch.
    PosixFdTable.forgetForTest(92);
    PosixFdTable.resetLocksForTest();
    boolean selfDup2 = PosixFdTable.lockFile(92, 11L, 12L, 0) == 0
        && PosixFdTable.incarnationOf(92) == -1L;
    PosixFdTable.noteAlias(92, 92);
    selfDup2 &= PosixFdTable.incarnationOf(92) == -1L
        && PosixFdTable.lockFile(92, 11L, 12L, 1) == -1
        && PosixFdTable.unlockFile(92L) == 0;
    ck("reg-self-dup2-unknown-keeps-lock", selfDup2);
    PosixFdTable.forgetForTest(92);

    // --- Positive: ordinary alias/replace/close and lock conflict semantics.
    PosixFdTable.forgetForTest(93);
    PosixFdTable.forgetForTest(94);
    PosixFdTable.noteOpened(93);
    long desc = PosixFdTable.describeForTest(93);
    PosixFdTable.noteAlias(94, 93);
    long epoch94 = PosixFdTable.incarnationOf(94);
    PosixFdTable.noteAlias(94, 93);
    boolean alias = desc > 0 && PosixFdTable.describeForTest(94) == desc
        && epoch94 >= 0 && PosixFdTable.incarnationOf(94) == epoch94;
    PosixFdTable.noteClosed(94);
    alias &= PosixFdTable.isKnownClosed(94) && PosixFdTable.describeForTest(94) == -1L;
    ck("pos-alias-replace-close", alias);
    PosixFdTable.forgetForTest(93);
    PosixFdTable.forgetForTest(94);
    PosixFdTable.resetLocksForTest();
    boolean locks = PosixFdTable.lockFile(95, 1L, 2L, 0) == 0
        && PosixFdTable.lockFile(96, 1L, 2L, 0) == 0
        && PosixFdTable.lockFile(97, 1L, 2L, 1) == -1
        && PosixFdTable.lockFile(95, 1L, 2L, 1) == -1
        && PosixFdTable.unlockFile(95L) == 0
        && PosixFdTable.unlockFile(96L) == 0
        && PosixFdTable.lockFile(97, 1L, 2L, 1) == 0
        && PosixFdTable.unlockFile(97L) == 0;
    ck("pos-lock-shared-exclusive", locks);
    PosixFdTable.resetLocksForTest();

    // --- Positive/negative: wait-status decoding (pinned per-profile cores).
    int exit3 = 3 << 8;
    int sig9core = 9 | 0x80;
    int stop20 = (20 << 8) | 0x7f;
    ck("pos-waitstatus-exit-signal-stop",
        WaitStatusOps.wifExitedOn(true, exit3) == 1 && WaitStatusOps.wifExitedOn(false, exit3) == 1
            && WaitStatusOps.wExitStatusOn(true, exit3) == 3
            && WaitStatusOps.wExitStatusOn(false, exit3) == 3
            && WaitStatusOps.wifSignaledOn(true, sig9core) == 1
            && WaitStatusOps.wifSignaledOn(false, sig9core) == 1
            && WaitStatusOps.wTermSigOn(true, sig9core) == 9
            && WaitStatusOps.wCoreDumpOn(false, sig9core) == 128
            && WaitStatusOps.wifStoppedOn(true, stop20) == 1
            && WaitStatusOps.wifStoppedOn(false, stop20) == 1
            && WaitStatusOps.wStopSigOn(true, stop20) == 20
            && WaitStatusOps.wStopSigOn(false, stop20) == 20);
    ck("pos-waitstatus-continued",
        WaitStatusOps.wifStoppedOn(true, 0x137f) == 0
            && WaitStatusOps.wifStoppedOn(false, 0x137f) == 1
            && WaitStatusOps.wifStoppedOn(false, 0xffff) == 0);
    ck("neg-waitstatus-signaled127",
        WaitStatusOps.wifSignaledOn(true, 0x7f) == 0
            && WaitStatusOps.wifSignaledOn(false, 0x7f) == 0);

    // --- Negative/overflow: Delay parks (never wraps to an immediate fire).
    ck("pos-delay-negative-parks", delayBlocks(-1000L));
    ck("pos-delay-overflow-parks", delayBlocks(Long.MAX_VALUE));

    // --- Negative: ProcessWaitOps fail-closed lanes never park or downcall.
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    DeviceErrno.set(0);
    boolean waitNeg = ProcessWaitOps.waitpid(f, -1L, Addr.nullAddr(), 0L) == Abi.CONTINUE
        && f.w[0] == -1 && DeviceErrno.get() == DeviceErrno.EINVAL;
    DeviceErrno.set(0);
    waitNeg &= ProcessWaitOps.waitpid(f, 5L, Addr.nullAddr(), 1L << 20) == Abi.CONTINUE
        && f.w[0] == -1 && DeviceErrno.get() == DeviceErrno.EINVAL;
    DeviceErrno.set(0);
    waitNeg &= ProcessWaitOps.waitForProcess(f, 0L, Addr.nullAddr()) == Abi.CONTINUE
        && f.w[0] == -1 && DeviceErrno.get() == DeviceErrno.EBADF;
    ck("neg-processwait-fail-closed", waitNeg);
    sched.shutdown();

    // --- Spawn (native): missing program fails -1/exec/ENOENT with no fd leak;
    // a real spawn publishes parent ends, closes child ends, and reaps 0.
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    var recordedBefore = PosixFdTable.openRecordedFdsAtLeast3();
    int[] errnoBox = new int[1];
    String[] doingBox = new String[1];
    int missing = runSpawn("/nonexistent-w311-prog", errnoBox, doingBox);
    ck("reg-spawn-missing-errno-cleanup",
        missing == -1 && errnoBox[0] == 2 && "exec".equals(doingBox[0])
            && PosixFdTable.openRecordedFdsAtLeast3().equals(recordedBefore));
    NativeSegment inS = seg(4L);
    NativeSegment outS = seg(4L);
    NativeSegment errS = seg(4L);
    NativeSegment fdS = seg(8L);
    int handle = PosixSpawnOps.runInteractiveProcess(
        cArray("/bin/sh", "-c", "exit 0"), Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L,
        Addr.nativeAddr(inS, 0L), Addr.nativeAddr(outS, 0L), Addr.nativeAddr(errS, 0L),
        Addr.nullAddr(), Addr.nullAddr(), 0L, Addr.nativeAddr(fdS, 0L));
    boolean spawnOk = handle > 0;
    if (spawnOk) {
      int pin = inS.getInt(0L);
      int pout = outS.getInt(0L);
      int perr = errS.getInt(0L);
      spawnOk = pin >= 3 && pout >= 3 && perr >= 3
          && PosixFdTable.openRecordedFdsAtLeast3().containsAll(List.of(pin, pout, perr));
      PosixFdOps.close(pin);
      PosixFdOps.close(pout);
      PosixFdOps.close(perr);
      spawnOk &= DirectoryAndProcessOps.waitForProcess(handle) == 0
          && PosixFdTable.openRecordedFdsAtLeast3().equals(recordedBefore);
    }
    ck("pos-spawn-pipes-published-reaped", spawnOk);

    for (NativeSegment s : SEGS) {
      s.close();
    }
    System.out.println("failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("w311-check PASS");
  }

  private static boolean delayBlocks(long us) {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    int st = Delay.delayUs(f, us);
    boolean ok = st == Abi.BLOCK && f.state == FiberState.BLOCKED;
    s.shutdown();
    return ok;
  }
}
