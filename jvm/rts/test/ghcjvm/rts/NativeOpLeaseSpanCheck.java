// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Span-factory checks for {@link NativeOpLease} (Goal 0028 bound-span slice).
 *
 * <p>Covers the frozen span surface: {@link NativeOpLease#acquireSpan} plus
 * {@link NativeOpLease#hasFd} and the loud {@link NativeOpLease#fd()} refusal
 * for spans. The fd path keeps its existing assertions in {@link SafeIoCheck}
 * and {@link NativeSegmentCloseCheck}; nothing there is rewritten here.
 */
public final class NativeOpLeaseSpanCheck {
  private NativeOpLeaseSpanCheck() {}

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: NativeOpLeaseSpanCheck");
    }
    spanLifecycle();
    laneShape();
    failureLeavesNoPin();
    spanPinsClose();
    orderDiscipline();
    readonlySpanOk();
    System.out.println("nativeoplease-span-cases 6");
  }

  /** Span acquire/release lifecycle with idempotent release. */
  private static void spanLifecycle() {
    NativeSegment seg = new NativeSegment(32);
    try {
      Addr buf = seg.addr(4);
      require(NativeOpLease.leasedCount(seg) == 0, "fresh segment counted");
      NativeOpLease span = NativeOpLease.acquireSpan(buf, 8L);
      try {
        require(NativeOpLease.leasedCount(seg) == 1, "span did not pin");
        require(span.buf() == buf, "span buf accessor moved");
        require(span.count() == 8L, "span count accessor moved");
        require(!span.hasFd(), "span reports an fd lane");
      } finally {
        span.release();
      }
      require(NativeOpLease.leasedCount(seg) == 0, "span release did not unpin");
      span.release();
      require(NativeOpLease.leasedCount(seg) == 0, "repeat span release moved the count");
    } finally {
      seg.close();
    }
    require(seg.isClosed(), "close after span release did not revoke owner");
  }

  /** Lane shape: fd leases carry the lane, spans loudly refuse it. */
  private static void laneShape() {
    NativeSegment seg = new NativeSegment(32);
    try {
      NativeOpLease fdLease = NativeOpLease.acquire(1L, seg.addr(0), 8L);
      try {
        require(fdLease.hasFd(), "fd lease lost its lane");
        require(fdLease.fd() == 1L, "fd accessor moved");
      } finally {
        fdLease.release();
      }
      NativeOpLease span = NativeOpLease.acquireSpan(seg.addr(0), 8L);
      try {
        try {
          span.fd();
          throw new AssertionError("span fd() unexpectedly returned");
        } catch (IllegalStateException expected) {
          require(expected.getMessage() != null && expected.getMessage().startsWith("REFUSED:"),
              "span fd() wrong refusal: " + expected.getMessage());
        }
      } finally {
        span.release();
      }
      // One registry: an fd lease and a span lease share the pin count.
      NativeOpLease a = NativeOpLease.acquire(1L, seg.addr(0), 8L);
      NativeOpLease b = NativeOpLease.acquireSpan(seg.addr(8), 8L);
      try {
        require(NativeOpLease.leasedCount(seg) == 2, "mixed leases did not share the registry");
      } finally {
        a.release();
        b.release();
      }
      require(NativeOpLease.leasedCount(seg) == 0, "mixed release left pins");
    } finally {
      seg.close();
    }
  }

  /**
   * OOM-safe ordering, failure side: every refused acquire — validation, the
   * authoritative closed check, and the errno channel — leaves no registry
   * entry behind, so a failed allocation can never strand a pin.
   */
  private static void failureLeavesNoPin() {
    NativeSegment seg = new NativeSegment(32);
    try {
      expectRefused(() -> NativeOpLease.acquireSpan(null, 8L), "null buf");
      expectRefused(() -> NativeOpLease.acquireSpan(Addr.pure(0L), 8L), "pure buf");
      expectRefused(() -> NativeOpLease.acquireSpan(seg.addr(24), 16L), "overrun span");
      require(NativeOpLease.leasedCount(seg) == 0, "refused span acquire pinned");
      expectRefused(() -> NativeOpLease.acquire(1L, null, 8L), "fd null buf");
      require(NativeOpLease.leasedCount(seg) == 0, "refused fd acquire pinned");
    } finally {
      seg.close();
    }
    // Authoritative closed check: the doomed Addr survives close (addr() would
    // refuse), and the acquire against it fails closed with no entry.
    NativeSegment doomed = new NativeSegment(32);
    Addr doomedAddr = doomed.addr(0);
    doomed.close();
    expectRefused(() -> NativeOpLease.acquireSpan(doomedAddr, 8L), "closed owner");
    require(NativeOpLease.leasedCount(doomed) == 0, "closed-check failure pinned");

    // Errno channel: records-dead fd takes ErrnoFailure with no pin.
    NativeSegment live = new NativeSegment(32);
    int rd = 424242;
    try {
      PosixFdTable.forgetForTest(rd);
      PosixFdTable.noteAlias(rd, rd);
      PosixFdTable.noteClosed(rd);
      try {
        NativeOpLease.acquire(rd, live.addr(0), 8L);
        throw new AssertionError("records-dead acquire unexpectedly succeeded");
      } catch (NativeOpLease.ErrnoFailure expected) {
        require(expected.errno() == DeviceErrno.EBADF, "wrong records-dead errno");
      }
      require(NativeOpLease.leasedCount(live) == 0, "errno-path acquire pinned");
    } finally {
      PosixFdTable.forgetForTest(rd);
      live.close();
    }
  }

  /** A span lease pins storage against close exactly like an fd lease. */
  private static void spanPinsClose() {
    NativeSegment seg = new NativeSegment(32);
    NativeOpLease span = NativeOpLease.acquireSpan(seg.addr(0), 8L);
    try {
      expectRefused(seg::close, "span-pinned close");
      require(!seg.isClosed() && NativeOpLease.leasedCount(seg) == 1,
          "span close refusal changed owner or pins");
    } finally {
      span.release();
    }
    require(NativeOpLease.leasedCount(seg) == 0, "span release did not unpin");
    seg.close();
    require(seg.isClosed(), "close after span release did not revoke owner");
  }

  /**
   * Order discipline: span acquire/release nests under {@code RtsLock} (the
   * frozen {@code RtsLock -> segment} direction). The span path takes no fd,
   * so no fd lookup can occur inside the segment monitor.
   */
  private static void orderDiscipline() {
    NativeSegment seg = new NativeSegment(32);
    try {
      synchronized (RtsLock.LOCK) {
        NativeOpLease span = NativeOpLease.acquireSpan(seg.addr(0), 8L);
        try {
          require(NativeOpLease.leasedCount(seg) == 1, "RtsLock-held span did not pin");
        } finally {
          span.release();
        }
        require(NativeOpLease.leasedCount(seg) == 0, "RtsLock-held release left pins");
      }
    } finally {
      seg.close();
    }
  }

  /** Direction-neutral: a read-only buffer is a valid span source. */
  private static void readonlySpanOk() {
    NativeSegment ro = NativeSegment.readOnlyCString(new byte[] {4, 0});
    NativeOpLease span = NativeOpLease.acquireSpan(ro.addr(0), 1L);
    try {
      require(NativeOpLease.leasedCount(ro) == 1, "readonly span refused");
      require(!span.hasFd(), "readonly span reports an fd lane");
    } finally {
      span.release();
    }
    require(NativeOpLease.leasedCount(ro) == 0, "readonly span release left pins");
  }

  private static void expectRefused(Runnable action, String what) {
    try {
      action.run();
      throw new AssertionError(what + " unexpectedly succeeded");
    } catch (IllegalStateException expected) {
      require(expected.getMessage() != null && expected.getMessage().startsWith("REFUSED:"),
          what + " wrong refusal: " + expected.getMessage());
    }
  }

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError(message);
    }
  }
}
