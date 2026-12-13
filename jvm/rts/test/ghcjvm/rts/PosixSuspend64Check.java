// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.Map;
import java.util.concurrent.locks.LockSupport;
/** PosixSuspendOps sigsuspend triad (slot suspend64, async rewrite
 * sigwait65): regression = pure profile parks asynchronously (no native
 * sigsuspend downcall, no SafeIo worker occupied, snapshot lease already
 * released) and wakes -1/EINTR only on an actually delivered unmasked
 * signo; positive = read-only const sigset snapshots verbatim and parks;
 * negative = null/pure/short/lifted spans refuse pre-park. Deliveries are
 * fed through the ingress dispatch seam — no host signal is ever sent.
 * No writes outside temp fixtures. */
public final class PosixSuspend64Check {
  private PosixSuspend64Check() {}
  private static final int SENTINEL = 77;
  private static int passed, failed;
  private static NativeSegment seg, lifted, ro;
  private static Scheduler s;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    seg = new NativeSegment(4096);
    lifted = new NativeSegment(4096);
    StableTable.StablePtr carrier = new StableTable.StablePtr(1L, new Object(), null);
    lifted.setLiftedCells(
        new NativeSegment.StablePtrCellTable(Map.of(0L, new NativeSegment.StablePtrCell(carrier))));
    byte[] mask = new byte[PosixSuspendOps.sigsetBytes() + 1];
    ro = NativeSegment.readOnlyCString(mask);
    s = new Scheduler(1);
    try {
      run("regression.async-park-wakes-eintr", PosixSuspend64Check::asyncPark);
      run("positive.readonly-const-snapshot", PosixSuspend64Check::readonlySnapshot);
      run("negative.structural-refusals", PosixSuspend64Check::structural);
      run("negative.safe-faults-before-park", PosixSuspend64Check::safeFaults);
    } finally {
      SignalWaitOps.detach(s);
      seg.close(); lifted.close(); s.shutdown();
    }
    System.out.println("suspend64 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber parkable() {
    Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); f.w[0] = -999L; return f;
  }
  private static boolean awaitReady(Fiber f) {
    for (int i = 0; i < 8000; i++) {
      s.caps.get(0).drainInbox();
      if (f.state == FiberState.READY && f.waitToken == null) return true;
      LockSupport.parkNanos(1_000_000L);
    }
    return false;
  }
  private static void refused(Runnable r, String what) {
    boolean thrown = false;
    try { r.run(); } catch (IllegalStateException e) {
      thrown = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    req(thrown, what + " not REFUSED");
  }
  private static void asyncPark() {
    seg.segment().fill((byte) 0);
    Fiber f = parkable();
    int rc = PosixSuspendOps.sigsuspendSafe(f, seg.addr(0));
    req(rc == Abi.BLOCK, "rc=" + rc + " not BLOCK (async park expected)");
    req(f.state == FiberState.BLOCKED && f.waitToken instanceof WaitEdge, "fiber not parked");
    req(SignalWaitOps.waiterCount() == 1, "waiter not linked in SignalWaitOps");
    req(NativeOpLease.leasedCount(seg) == 0, "snapshot lease still held during park");
    SignalWaitOps.onDeliveredBytes(new byte[] {(byte) 2});
    req(awaitReady(f), "fiber did not wake on delivered signo 2");
    req(f.w[0] == -1L, "w0=" + f.w[0] + " want -1");
    req(f.deviceErrno == DeviceErrno.EINTR, "errno=" + f.deviceErrno + " want EINTR");
    req(SignalWaitOps.waiterCount() == 0, "waiter not unlinked after wake");
  }
  private static void readonlySnapshot() {
    byte[] snap = PosixSuspendOps.snapshotMask(ro.addr(0));
    req(snap.length == PosixSuspendOps.sigsetBytes(), "snapshot length " + snap.length);
    req(NativeOpLease.leasedCount(ro) == 0, "read-only lease leaked");
    Fiber f = parkable();
    req(PosixSuspendOps.sigsuspendSafe(f, ro.addr(0)) == Abi.BLOCK, "read-only mask did not park");
    SignalWaitOps.onDeliveredBytes(new byte[] {(byte) 15});
    req(awaitReady(f) && f.w[0] == -1L, "read-only waiter did not settle -1");
  }
  private static void structural() {
    DeviceErrno.set(SENTINEL);
    refused(() -> PosixSuspendOps.snapshotMask(null), "null set");
    refused(() -> PosixSuspendOps.snapshotMask(Addr.pure(0L)), "pure set");
    refused(() -> PosixSuspendOps.snapshotMask(seg.addr(seg.byteSize() - 2L)), "short set");
    refused(() -> PosixSuspendOps.snapshotMask(lifted.addr(0)), "lifted set");
    req(DeviceErrno.get() == SENTINEL, "errno touched by structural refusal");
    req(NativeOpLease.leasedCount(seg) == 0, "seg lease leaked");
    req(NativeOpLease.leasedCount(lifted) == 0, "lifted lease leaked");
  }
  private static void safeFaults() {
    Fiber f1 = parkable(), f2 = parkable(), f3 = parkable();
    DeviceErrno.set(SENTINEL);
    req(PosixSuspendOps.sigsuspendSafe(f1, null) == Abi.FAULT
        && f1.faultMessage().startsWith("REFUSED:"), "null set not FAULT");
    req(PosixSuspendOps.sigsuspendSafe(f2, Addr.pure(0L)) == Abi.FAULT
        && f2.faultMessage().startsWith("REFUSED:"), "pure set not FAULT");
    req(PosixSuspendOps.sigsuspendSafe(f3, seg.addr(seg.byteSize() - 2L)) == Abi.FAULT
        && f3.faultMessage().startsWith("REFUSED:"), "short set not FAULT");
    boolean npe = false;
    try { PosixSuspendOps.sigsuspendSafe(null, seg.addr(0)); }
    catch (NullPointerException e) { npe = true; }
    req(npe, "null fiber not NPE");
    req(f1.state != FiberState.BLOCKED && f2.state != FiberState.BLOCKED
        && f3.state != FiberState.BLOCKED, "faulted fiber parked");
    req(SignalWaitOps.waiterCount() == 0, "fault path linked a waiter");
    req(DeviceErrno.get() == SENTINEL, "errno touched by safe faults");
    req(NativeOpLease.leasedCount(seg) == 0, "lease leaked on fault path");
  }
}
