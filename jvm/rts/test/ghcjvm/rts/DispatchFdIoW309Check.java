// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * W309 triad for Dispatcher status pass-through, FdReadySafe split-poll
 * closed-stdio handling, HsHandle close/invoke, LibcStdioOps refusals, and
 * EventManagerStore/IOManagerThreadStore lifecycle.
 */
public final class DispatchFdIoW309Check {
  private DispatchFdIoW309Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void ck(String name, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + name);
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static final class StatusCode extends Code {
    private final int status;
    private final Info self;

    StatusCode(int status, String name) {
      this.status = status;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return status;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class PapCode extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w309pap", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static int dispatch(int status) {
    StatusCode code = new StatusCode(status, "w309-status-" + status);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    f.next = code.self;
    int got = Dispatcher.run(f);
    if (status == 999) {
      String msg = f.faultMessage();
      ck("neg-dispatch-unknown-fault-message",
          msg != null && msg.contains("not implemented"));
    }
    return got;
  }

  private static boolean refused(Runnable r, String needle) {
    try {
      r.run();
      return false;
    } catch (IllegalStateException e) {
      return String.valueOf(e.getMessage()).contains(needle);
    }
  }

  public static void main(String[] argv) {
    // Dispatcher: EXIT_REQUEST and FAULT pass through never rewritten.
    ck("pos-dispatch-exit-request", dispatch(Abi.EXIT_REQUEST) == Abi.EXIT_REQUEST);
    ck("pos-dispatch-fault", dispatch(Abi.FAULT) == Abi.FAULT);
    ck("pos-dispatch-done", dispatch(Abi.DONE) == Abi.DONE);
    ck("neg-dispatch-unknown-status", dispatch(999) == Abi.FAULT);

    // FdReadySafe split poll: recorded-closed stdio must fail closed with
    // EBADF inline on every entry, including submitPoll (the hWaitForInput
    // split seam); a negative fd likewise, without a lane hop.
    DeviceErrno.set(DeviceErrno.EINVAL);
    FdReadySafe.Outcome neg = FdReadySafe.call(-5L, 0L, 0L, 0L);
    ck("pos-fdready-negative-call",
        neg.answer() == -1L && neg.errno() == DeviceErrno.EBADF
            && DeviceErrno.get() == DeviceErrno.EINVAL);
    ck("pos-fdready-negative-ready",
        FdReadySafe.ready(-5L, 0L, 0L, 0L) == -1L
            && DeviceErrno.get() == DeviceErrno.EBADF);
    FdReadySafe.Outcome negSplit = FdReadySafe.tryTake(FdReadySafe.submitPoll(-5L, 0L, -1L, 0L));
    ck("pos-fdready-negative-submitpoll",
        negSplit != null && negSplit.answer() == -1L && negSplit.errno() == DeviceErrno.EBADF);

    DeviceErrno.set(DeviceErrno.EINVAL);
    long w1 = FdReadySafe.ready(1L, 1L, 0L, 0L);
    ck("pos-fdready-write-ready-errno-preserved",
        w1 == 1L && DeviceErrno.get() == DeviceErrno.EINVAL);

    PosixFdTable.noteClosed(2);
    try {
      FdReadySafe.Outcome closedSplit = FdReadySafe.tryTake(FdReadySafe.submitPoll(2L, 1L, 0L, 0L));
      ck("reg-fdready-submitpoll-closed-stdio-ebadf",
          closedSplit != null && closedSplit.answer() == -1L
              && closedSplit.errno() == DeviceErrno.EBADF);
      DeviceErrno.set(DeviceErrno.EINVAL);
      ck("reg-fdready-call-closed-stdio-ebadf",
          FdReadySafe.call(2L, 1L, 0L, 0L).answer() == -1L
              && DeviceErrno.get() == DeviceErrno.EINVAL);
    } finally {
      PosixFdTable.forgetForTest(2);
    }
    PosixFdTable.noteClosed(0);
    try {
      // Infinite-budget split poll on a recorded-closed stdin must complete
      // inline, never park the lane behind a POLLNVAL-only wait.
      FdReadySafe.Outcome closedIn = FdReadySafe.tryTake(FdReadySafe.submitPoll(0L, 0L, -1L, 0L));
      ck("reg-fdready-submitpoll-closed-stdin-infinite",
          closedIn != null && closedIn.answer() == -1L && closedIn.errno() == DeviceErrno.EBADF);
    } finally {
      PosixFdTable.forgetForTest(0);
    }

    // HsHandle: close is idempotent, invoke/buffer after close refuse,
    // staged bytes survive close for the final drain (w277 oracle).
    PapCode pc = new PapCode();
    HsHandle hh = HsHandle.export(
        Pap.ofN(Info.block(pc, 0, Abi.PAP, "w309h", 0, 0, 0, 0), pc.self,
            new long[0], new Object[0], new byte[0], 1));
    hh.bufferEncoded("keep".getBytes(StandardCharsets.UTF_8));
    hh.close();
    hh.close();
    boolean invokeRefused = false;
    try {
      hh.invoke();
    } catch (IllegalStateException e) {
      invokeRefused = e.getMessage() != null && e.getMessage().contains("closed");
    }
    ck("pos-hshandle-close-idempotent-invoke-refused", hh.isClosed() && invokeRefused);
    ck("neg-hshandle-buffer-after-close",
        refused(() -> hh.bufferEncoded(new byte[] {1}), "after close"));
    ck("pos-hshandle-pending-survives-close",
        new String(hh.flushEncodingBuffer(), StandardCharsets.UTF_8).equals("keep"));

    // LibcStdioOps pure refusals preserve the caller errno cell.
    DeviceErrno.set(DeviceErrno.EINVAL);
    ck("neg-libc-putchar-range",
        refused(() -> LibcStdioOps.putchar(128L), "REFUSED")
            && refused(() -> LibcStdioOps.putchar(-129L), "REFUSED")
            && DeviceErrno.get() == DeviceErrno.EINVAL);
    ck("neg-libc-putchar-no-profile",
        refused(() -> LibcStdioOps.putchar(65L), "REFUSED")
            && DeviceErrno.get() == DeviceErrno.EINVAL);

    // EventManagerStore: fd cells record only -1/>=0; below-sentinel refuses.
    ck("neg-eventmanager-fd-below-sentinel",
        refused(() -> EventManagerStore.setTimerManagerControlFd(-2), "REFUSED")
            && refused(() -> EventManagerStore.setIOManagerWakeupFd(-99), "REFUSED"));
    EventManagerStore.setTimerManagerControlFd(7);
    EventManagerStore.setIOManagerWakeupFd(-1);
    ck("pos-eventmanager-fd-record",
        EventManagerStore.timerManagerControlFd() == 7
            && EventManagerStore.ioManagerWakeupFd() == -1);
    EventManagerStore.setTimerManagerControlFd(-1);

    // Global stores: GET on empty is nullAddr, first winner wins, refused
    // carriers do not mutate, quiescent close frees only the winner.
    StableTable.StablePtr s1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr s2 = StableTable.RUNTIME.mkPtr(new Object());
    try {
      ck("pos-eventmanager-get-empty",
          EventManagerStore.getOrSetSystemEventThread(null) instanceof Addr a
              && a.profile() == Addr.Profile.PURE && a.token == 0L);
      ck("pos-eventmanager-first-winner",
          EventManagerStore.getOrSetSystemEventThread(s1) == s1
              && EventManagerStore.getOrSetSystemEventThread(s2) == s1
              && EventManagerStore.getOrSetSystemEventThread(null) == s1);
      ck("neg-eventmanager-foreign-carrier",
          refused(() -> EventManagerStore.getOrSetSystemEventThread(new Object()), "REFUSED")
              && EventManagerStore.getOrSetSystemEventThread(null) == s1);
      ck("pos-iomanager-first-winner-cleanup",
          IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(s2) == s2
              && IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(null) == s2);
    } finally {
      RuntimeGlobalStore.systemEventThread().closeQuiescent();
      RuntimeGlobalStore.systemEventIOManagerThread().closeQuiescent();
    }
    ck("pos-globalstores-close-empties",
        EventManagerStore.getOrSetSystemEventThread(null) instanceof Addr
            && IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(null)
                instanceof Addr);
    if (StableTable.RUNTIME.contains(s2)) {
      StableTable.RUNTIME.free(s2.id);
    }

    System.out.println("failures=" + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
    System.out.println("DispatchFdIoW309Check PASS");
  }
}
