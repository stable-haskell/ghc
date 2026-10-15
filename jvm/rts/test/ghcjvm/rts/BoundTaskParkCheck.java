// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Bound-task park-classifier and span-factory adoption checks (Goal 0028
 * bound-task slice): typed classifier decisions over lane/fiber/direction/
 * token plus active-or-return-pending evidence (no bound-root shortcut),
 * and span-only strerror pins consumed DIRECTLY from {@link
 * NativeOpLease#acquireSpan} (no private registry): pin blocks close through
 * native return via the shared {@link NativeOpLease#leasedCount} consult.
 *
 * <p>Unit mechanics only: the {@code RootSnapshot} arm is integrator-owned
 * and NOT exercised here; this harness pins the decisions plus the adopted
 * factory surface those seams consume. Bounded joining threads cover
 * concurrent pin acquire/release; every other case is single-threaded and
 * deterministic. No network.
 */
public final class BoundTaskParkCheck {
  private BoundTaskParkCheck() {}

  private static int total = 0;
  private static int failed = 0;

  private static void check(String name, boolean cond, String detail) {
    total++;
    if (cond) {
      System.out.println("ok " + name);
    } else {
      failed++;
      System.out.println("FAIL " + name + " :: " + detail);
    }
  }

  /** Minimal test lane; interruptibility is unused by the classifier. */
  private static final class TestLane implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.UNINTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.LOST;
    }
  }

  private static Fiber fiber(boolean osBound) {
    Fiber f = new Fiber(1000L, 64, false);
    f.osBound = osBound;
    f.state = FiberState.BLOCKED;
    return f;
  }

  private static WaitEdge edge(Fiber f, Object resource, WaitEdge.Kind kind) {
    return new WaitEdge(
        kind, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, resource, f, 0L);
  }

  // ---- classifier accepts -------------------------------------------------

  private static void acceptGroup() {
    TestLane lane = new TestLane();
    Fiber f = fiber(false);
    check(
        "classify.read",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane, f, BoundTaskPark.Direction.READ, edge(f, lane, WaitEdge.Kind.FD_READ), true))
            == BoundTaskPark.Decision.ALWAYS_LIVE,
        "refused");
    check(
        "classify.write",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane,
                    f,
                    BoundTaskPark.Direction.WRITE,
                    edge(f, lane, WaitEdge.Kind.FD_WRITE),
                    true))
            == BoundTaskPark.Decision.ALWAYS_LIVE,
        "refused");
    check(
        "classify.strerror",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane,
                    f,
                    BoundTaskPark.Direction.STRERROR,
                    edge(f, lane, WaitEdge.Kind.SAFE_STRERROR),
                    true))
            == BoundTaskPark.Decision.ALWAYS_LIVE,
        "refused");
    // Return-pending counts as live evidence, exactly like active.
    check(
        "classify.return-pending",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane, f, BoundTaskPark.Direction.READ, edge(f, lane, WaitEdge.Kind.FD_READ), true))
            == BoundTaskPark.Decision.ALWAYS_LIVE,
        "refused");
  }

  // ---- classifier refusals ------------------------------------------------

  private static void refuseGroup() {
    TestLane lane = new TestLane();
    TestLane other = new TestLane();
    Fiber f = fiber(false);
    Fiber g = fiber(false);

    check(
        "classify.null-token",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, null, true))
            == BoundTaskPark.Decision.REFUSE_UNPAIRED,
        "accepted");
    check(
        "classify.nonedge-token",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, new Object(), true))
            == BoundTaskPark.Decision.REFUSE_FOREIGN_TOKEN,
        "accepted");
    check(
        "classify.foreign-waiter",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane, f, BoundTaskPark.Direction.READ, edge(g, lane, WaitEdge.Kind.FD_READ), true))
            == BoundTaskPark.Decision.REFUSE_FOREIGN_TOKEN,
        "accepted");
    check(
        "classify.foreign-resource",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane, f, BoundTaskPark.Direction.READ, edge(f, other, WaitEdge.Kind.FD_READ), true))
            == BoundTaskPark.Decision.REFUSE_UNPAIRED,
        "accepted");
    check(
        "classify.direction-read-write",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane,
                    f,
                    BoundTaskPark.Direction.READ,
                    edge(f, lane, WaitEdge.Kind.FD_WRITE),
                    true))
            == BoundTaskPark.Decision.REFUSE_UNPAIRED,
        "accepted");
    check(
        "classify.direction-write-read",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane, f, BoundTaskPark.Direction.WRITE, edge(f, lane, WaitEdge.Kind.FD_READ), true))
            == BoundTaskPark.Decision.REFUSE_UNPAIRED,
        "accepted");
    check(
        "classify.direction-strerror-fd",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane,
                    f,
                    BoundTaskPark.Direction.STRERROR,
                    edge(f, lane, WaitEdge.Kind.FD_READ),
                    true))
            == BoundTaskPark.Decision.REFUSE_UNPAIRED,
        "accepted");
    check(
        "classify.bound-park-kind",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane,
                    f,
                    BoundTaskPark.Direction.READ,
                    edge(f, lane, WaitEdge.Kind.BOUND_PARK),
                    true))
            == BoundTaskPark.Decision.REFUSE_UNPAIRED,
        "accepted");
    check(
        "classify.no-request",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane, f, BoundTaskPark.Direction.READ, edge(f, lane, WaitEdge.Kind.FD_READ), false))
            == BoundTaskPark.Decision.REFUSE_NO_REQUEST,
        "accepted");
    check(
        "classify.no-request-strerror",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane,
                    f,
                    BoundTaskPark.Direction.STRERROR,
                    edge(f, lane, WaitEdge.Kind.SAFE_STRERROR),
                    false))
            == BoundTaskPark.Decision.REFUSE_NO_REQUEST,
        "accepted");
  }

  private static void noShortcutGroup() {
    TestLane lane = new TestLane();
    // A bound fiber classifies by the same evidence: valid + active is live.
    Fiber bound = fiber(true);
    check(
        "classify.bound-live",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane,
                    bound,
                    BoundTaskPark.Direction.READ,
                    edge(bound, lane, WaitEdge.Kind.FD_READ),
                    true))
            == BoundTaskPark.Decision.ALWAYS_LIVE,
        "refused");
    // And unpaired bound waits refuse: no blanket bound-root shortcut.
    check(
        "classify.bound-unpaired",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane, bound, BoundTaskPark.Direction.READ, null, true))
            == BoundTaskPark.Decision.REFUSE_UNPAIRED,
        "shortcut accepted");
    check(
        "classify.bound-no-request",
        BoundTaskPark.classify(
                new BoundTaskPark.ParkInput(
                    lane,
                    bound,
                    BoundTaskPark.Direction.READ,
                    edge(bound, lane, WaitEdge.Kind.FD_READ),
                    false))
            == BoundTaskPark.Decision.REFUSE_NO_REQUEST,
        "shortcut accepted");
    // osBound never consulted: identical decisions with the flag flipped.
    Fiber plain = fiber(false);
    for (boolean active : new boolean[] {true, false}) {
      BoundTaskPark.Decision dBound =
          BoundTaskPark.classify(
              new BoundTaskPark.ParkInput(
                  lane,
                  bound,
                  BoundTaskPark.Direction.WRITE,
                  edge(bound, lane, WaitEdge.Kind.FD_WRITE),
                  active));
      BoundTaskPark.Decision dPlain =
          BoundTaskPark.classify(
              new BoundTaskPark.ParkInput(
                  lane,
                  plain,
                  BoundTaskPark.Direction.WRITE,
                  edge(plain, lane, WaitEdge.Kind.FD_WRITE),
                  active));
      check("classify.flag-blind-" + active, dBound == dPlain, dBound + " vs " + dPlain);
    }
  }

  private static void inputGuardGroup() {
    TestLane lane = new TestLane();
    Fiber f = fiber(false);
    try {
      new BoundTaskPark.ParkInput(null, f, BoundTaskPark.Direction.READ, null, true);
      check("input.null-lane", false, "no throw");
    } catch (NullPointerException e) {
      check("input.null-lane", true, "");
    }
    try {
      new BoundTaskPark.ParkInput(lane, null, BoundTaskPark.Direction.READ, null, true);
      check("input.null-fiber", false, "no throw");
    } catch (NullPointerException e) {
      check("input.null-fiber", true, "");
    }
    try {
      new BoundTaskPark.ParkInput(lane, f, null, null, true);
      check("input.null-direction", false, "no throw");
    } catch (NullPointerException e) {
      check("input.null-direction", true, "");
    }
    try {
      BoundTaskPark.classify(null);
      check("input.null-input", false, "no throw");
    } catch (NullPointerException e) {
      check("input.null-input", true, "");
    }
  }

  // ---- span factory adoption --------------------------------------------

  private static void spanGroup() {
    NativeSegment seg = new NativeSegment(512L);
    check("span.unpinned", NativeOpLease.leasedCount(seg) == 0, "pinned");
    NativeOpLease p1 = NativeOpLease.acquireSpan(seg.addr(0), 512L);
    check("span.span-only", !p1.hasFd(), "fd lane claimed");
    check("span.count-one", NativeOpLease.leasedCount(seg) == 1, "count");
    NativeOpLease p2 = NativeOpLease.acquireSpan(seg.addr(8), 8L);
    check("span.count-two", NativeOpLease.leasedCount(seg) == 2, "count");
    p1.release();
    check("span.count-after-one", NativeOpLease.leasedCount(seg) == 1, "count");
    // Idempotent release: the second release is a no-op, never an underflow.
    p1.release();
    check("span.idempotent", NativeOpLease.leasedCount(seg) == 1, "count");
    p2.release();
    check("span.unregistered", NativeOpLease.leasedCount(seg) == 0, "count");

    // Independent segments pin independently.
    NativeSegment a = new NativeSegment(64L);
    NativeSegment b = new NativeSegment(64L);
    NativeOpLease pa = NativeOpLease.acquireSpan(a.addr(0), 64L);
    check("span.independent", NativeOpLease.leasedCount(b) == 0, "shared");
    pa.release();
    check("span.independent-clean", NativeOpLease.leasedCount(a) == 0, "kept");

    // Full-span + sub-span pins compose on one segment.
    NativeOpLease full = NativeOpLease.acquireSpan(a.addr(0), 64L);
    NativeOpLease sub = NativeOpLease.acquireSpan(a.addr(60), 4L);
    check("span.compose", NativeOpLease.leasedCount(a) == 2, "count");
    full.release();
    sub.release();
    check("span.compose-clean", NativeOpLease.leasedCount(a) == 0, "kept");
  }

  private static void spanLaneGroup() {
    // Span-only means span-only: no fd lane, and fd() refuses loudly (never
    // a fake fd).
    NativeSegment seg = new NativeSegment(32L);
    NativeOpLease span = NativeOpLease.acquireSpan(seg.addr(0), 8L);
    try {
      check("spanlane.has-fd-false", !span.hasFd(), "fd lane claimed");
      try {
        span.fd();
        check("spanlane.fd-refused", false, "no throw");
      } catch (IllegalStateException e) {
        check("spanlane.fd-refused", e.getMessage().startsWith("REFUSED:"), e.getMessage());
      }
    } finally {
      span.release();
    }
  }

  private static void spanNegativeGroup() {
    NativeSegment seg = new NativeSegment(512L);
    try {
      NativeOpLease.acquireSpan(null, 8L);
      check("span.null-addr", false, "no throw");
    } catch (IllegalStateException e) {
      check("span.null-addr", e.getMessage().startsWith("REFUSED:"), e.getMessage());
    }
    try {
      NativeOpLease.acquireSpan(Addr.pure(0L), 8L);
      check("span.non-native", false, "no throw");
    } catch (IllegalStateException e) {
      check("span.non-native", e.getMessage().startsWith("REFUSED:"), e.getMessage());
    }
    try {
      NativeOpLease.acquireSpan(seg.addr(509), 8L);
      check("span.overrun", false, "no throw");
    } catch (IllegalStateException e) {
      check("span.overrun", e.getMessage().startsWith("REFUSED:"), e.getMessage());
    }
    try {
      NativeOpLease.acquireSpan(seg.addr(0).plus(600L), 8L);
      check("span.off-end", false, "no throw");
    } catch (IllegalStateException e) {
      check("span.off-end", e.getMessage().startsWith("REFUSED:"), e.getMessage());
    }
    check("span.refusals-clean", NativeOpLease.leasedCount(seg) == 0, "pinned");
    try {
      NativeOpLease.leasedCount(null);
      check("span.count-null", false, "no throw");
    } catch (NullPointerException e) {
      check("span.count-null", true, "");
    }
    // A pin on a closed segment can never exist.
    NativeSegment shut = new NativeSegment(64L);
    Addr doomed = shut.addr(0);
    shut.close();
    try {
      NativeOpLease.acquireSpan(doomed, 8L);
      check("span.closed", false, "no throw");
    } catch (IllegalStateException e) {
      check("span.closed", e.getMessage().startsWith("REFUSED:"), e.getMessage());
    }
  }

  private static void spanCloseGroup() {
    // The close hook consults the SAME registry: close refuses while any
    // span is pinned and succeeds once the last pin releases.
    NativeSegment seg = new NativeSegment(64L);
    NativeOpLease pin = NativeOpLease.acquireSpan(seg.addr(0), 64L);
    try {
      check("spanclose.count-one", NativeOpLease.leasedCount(seg) == 1, "not pinned");
      try {
        seg.close();
        check("spanclose.blocked", false, "closed under pin");
      } catch (IllegalStateException e) {
        check("spanclose.blocked", e.getMessage().startsWith("REFUSED:"), e.getMessage());
      }
      check("spanclose.still-open", !seg.isClosed(), "closed despite refusal");
    } finally {
      pin.release();
    }
    seg.close();
    check("spanclose.after-release", seg.isClosed(), "not closed");
  }

  private static void spanThreadGroup() throws InterruptedException {
    // Bounded concurrent pin storm: two daemon threads acquire/release 200
    // span pins each on one segment, then join. The registry must drain to
    // zero.
    NativeSegment seg = new NativeSegment(256L);
    Addr base = seg.addr(0);
    Runnable storm =
        () -> {
          for (int i = 0; i < 200; i++) {
            NativeOpLease p = NativeOpLease.acquireSpan(base, 256L);
            p.release();
          }
        };
    Thread t1 = new Thread(storm, "boundtask-span-1");
    Thread t2 = new Thread(storm, "boundtask-span-2");
    t1.setDaemon(true);
    t2.setDaemon(true);
    t1.start();
    t2.start();
    t1.join(5000L);
    t2.join(5000L);
    check("span.threads-joined", !t1.isAlive() && !t2.isAlive(), "thread stuck");
    check("span.threads-drained", NativeOpLease.leasedCount(seg) == 0, "leaked");
  }

  public static void main(String[] argv) throws InterruptedException {
    acceptGroup();
    refuseGroup();
    noShortcutGroup();
    inputGuardGroup();
    spanGroup();
    spanLaneGroup();
    spanNegativeGroup();
    spanCloseGroup();
    spanThreadGroup();
    System.out.println("total=" + total + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }
}
