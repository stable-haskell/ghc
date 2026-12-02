// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Fail-closed audit for the RTS fiber/scheduler surface owned by lane
 * {@code rts-fiber-sched-audit}: explicit-stack spine ({@link Fiber}),
 * capability scheduler ({@link Scheduler} throwTo safe points), {@link
 * MaskFrame} restore discipline, and {@link UnderflowFrame} segment links.
 *
 * <p>See Note [Underflow link fail-closed] in {@link UnderflowFrame} for the
 * repaired defect: {@code unwind} used to swallow a corrupt {@code
 * SavedSegment} link and keep raising with the segment chain broken, while
 * {@code run} already faulted. Both exits now fault identically
 * (INV-STACK-002).
 */
public final class UnderflowUnwindLinkFailClosedCheck {
  private UnderflowUnwindLinkFailClosedCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean condition) {
    checks++;
    if (!condition) {
      failures++;
      System.err.println("FAIL " + name);
    } else {
      System.out.println("PASS " + name);
    }
  }

  private static void reserveOrThrow(Fiber f, int words, int refs) {
    if (!f.reserve(words, refs)) {
      throw new AssertionError("setup reserve failed: " + f.faultMessage());
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 16384, true);
    f.pushInfo(Stop.frame(0, 0));
    return f;
  }

  /** Push filler frames until a real spill installs a live underflow link. */
  private static void spillOnce(Fiber f) {
    while (f.topInfo() != UnderflowFrame.frame()) {
      reserveOrThrow(f, 0, 1);
      if (f.topInfo() == UnderflowFrame.frame()) {
        break;
      }
      f.pushInfo(Pass.FRAME);
      if (f.stackDepthRefs() > 8 * Abi.INITIAL_STACK) {
        throw new AssertionError("no spill under filler");
      }
    }
    if (!(f.rs[0] instanceof Fiber.SavedSegment)) {
      throw new AssertionError("spill installed no SavedSegment link");
    }
  }

  /**
   * Regression (INV-QUAL-007): a corrupt link under a live underflow frame
   * must fault on unwind, exactly like run. Pre-fix this returned RAISE
   * with no fault (silent swallow, broken segment chain).
   */
  private static void regressionCorruptUnwindFaults() {
    Fiber f = fiber();
    spillOnce(f);
    f.rs[0] = new Object();
    int st = UnderflowFrame.frame().code.unwind(f);
    check("regression unwind corrupt link faults",
        st == Abi.FAULT
            && f.faultMessage() != null
            && f.faultMessage().contains("UNDERFLOW without a SavedSegment"));
  }

  /** Positive: sync raise across one real spill reaches the catch handler. */
  private static void positiveSpillRaiseReachesHandler() {
    Object payload = new Object();
    Handler handler = new Handler(payload);
    Fiber f = fiber();
    if (!CatchFrame.push(f, handler.entry, Abi.UNMASKED)) {
      throw new AssertionError("catch push failed: " + f.faultMessage());
    }
    spillOnce(f);
    f.next = new Raiser(payload).entry;
    int status = Dispatcher.run(f);
    check("positive spill raise reaches handler",
        status == Abi.DONE && handler.calls == 1 && handler.matched);
  }

  /** Positive: raise across two segment links restores both, depths exact. */
  private static void positiveTwoLinkUnwindRestores() {
    Object payload = new Object();
    Handler handler = new Handler(payload);
    Fiber f = fiber();
    if (!CatchFrame.push(f, handler.entry, Abi.UNMASKED)) {
      throw new AssertionError("catch push failed: " + f.faultMessage());
    }
    spillOnce(f);
    // Fill the fresh segment until it spills a second time.
    while (f.segmentCount() < 3) {
      reserveOrThrow(f, 0, 1);
      if (f.topInfo() == UnderflowFrame.frame() && f.segmentCount() == 3) {
        break;
      }
      f.pushInfo(Pass.FRAME);
      if (f.stackDepthRefs() > 16 * Abi.INITIAL_STACK) {
        throw new AssertionError("no second spill");
      }
    }
    check("positive two links installed", f.segmentCount() == 3);
    f.next = new Raiser(payload).entry;
    int status = Dispatcher.run(f);
    check("positive two-link raise reaches handler",
        status == Abi.DONE && handler.calls == 1 && handler.matched);
    check("positive two-link raise restores single segment", f.segmentCount() == 1);
  }

  /**
   * Positive: a mask restore pushed below a spill is honoured by the unwind
   * that crosses the underflow link (INV-RTS-002 masking state survives
   * segment migration; INV-STACK-002 state stays on the explicit stack).
   */
  private static void positiveMaskRestoreAcrossSpill() {
    Object payload = new Object();
    Handler handler = new Handler(payload);
    Fiber f = fiber();
    if (!CatchFrame.push(f, handler.entry, Abi.UNMASKED)) {
      throw new AssertionError("catch push failed: " + f.faultMessage());
    }
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("mask push failed: " + f.faultMessage());
    }
    spillOnce(f);
    f.next = new Raiser(payload).entry;
    int status = Dispatcher.run(f);
    check("positive mask unwind across spill completes",
        status == Abi.DONE && handler.calls == 1 && handler.matched);
    check("positive mask unwind across spill restores mask",
        f.mask == Abi.MASKED_INTERRUPTIBLE);
  }

  /**
   * Positive: deep schedule permutation — every one of the six enqueue
   * orderings of three opaque pending requests drains in exact LIFO order
   * (native RaiseAsync.c:523-524), and the masked slot drains oldest-last.
   * Opaque payloads only: no benchmark, symbol, or constant recognition
   * (INV-QUAL-006).
   */
  private static void positiveSchedulePermutations() {
    Object[] reqs = {new Object(), new Object(), new Object()};
    int[][] orders = {
        {0, 1, 2}, {0, 2, 1}, {1, 0, 2}, {1, 2, 0}, {2, 0, 1}, {2, 1, 0},
    };
    for (int[] order : orders) {
      Fiber f = fiber();
      for (int k : order) {
        f.enqueueAsync(new AsyncReq(0L, new HsException(HsException.USER, reqs[k]), "perm", null));
      }
      boolean lifo = true;
      for (int j = order.length - 1; j >= 0; j--) {
        AsyncReq got = f.pollAsync();
        if (got == null || got.exception.payload() != reqs[order[j]]) {
          lifo = false;
          break;
        }
      }
      check("positive async LIFO order " + order[0] + order[1] + order[2],
          lifo && !f.hasPendingAsync());
    }
    // Masked slot holds the oldest; deque entries (newer) drain first.
    Fiber g = fiber();
    Object oldest = new Object();
    Object newer = new Object();
    g.maskedSlot = new AsyncReq(0L, new HsException(HsException.USER, oldest), "slot", null);
    g.enqueueAsync(new AsyncReq(0L, new HsException(HsException.USER, newer), "deque", null));
    AsyncReq first = g.pollAsync();
    AsyncReq second = g.pollAsync();
    check("positive masked slot drains oldest-last",
        first != null && first.exception.payload() == newer
            && second != null && second.exception.payload() == oldest
            && !g.hasPendingAsync());
  }

  /** Negative: null link on unwind faults instead of throwing NPE. */
  private static void negativeNullLinkUnwind() {
    Fiber f = fiber();
    spillOnce(f);
    f.rs[0] = null;
    int st = Abi.RAISE + Abi.FAULT + 1000;
    try {
      st = UnderflowFrame.frame().code.unwind(f);
    } catch (RuntimeException e) {
      check("negative null link unwind never escapes (" + e + ")", false);
      return;
    }
    check("negative null link unwind faults",
        st == Abi.FAULT
            && f.faultMessage() != null
            && f.faultMessage().contains("UNDERFLOW without a SavedSegment"));
  }

  /** Negative: wrong-type link on unwind faults instead of mis-restoring. */
  private static void negativeWrongTypeLinkUnwind() {
    Fiber f = fiber();
    spillOnce(f);
    f.rs[0] = "not-a-segment";
    int st = UnderflowFrame.frame().code.unwind(f);
    check("negative wrong-type link unwind faults",
        st == Abi.FAULT
            && f.faultMessage() != null
            && f.faultMessage().contains("UNDERFLOW without a SavedSegment"));
  }

  /** Negative: corrupt link on the return path faults (pre-existing pin). */
  private static void negativeRunCorruptLink() {
    Fiber f = fiber();
    spillOnce(f);
    f.rs[0] = new Object();
    int st = UnderflowFrame.frame().code.run(0, f);
    check("negative run corrupt link faults",
        st == Abi.FAULT
            && f.faultMessage() != null
            && f.faultMessage().contains("UNDERFLOW without a SavedSegment"));
  }

  /**
   * Negative: two corrupt links stop at the first fault end-to-end through
   * the real dispatcher unwind loop (no cascade, no hang, no escape).
   */
  private static void negativeDoubleCorruptStopsAtFirst() {
    Object payload = new Object();
    Fiber f = fiber();
    if (!CatchFrame.push(f, new Handler(payload).entry, Abi.UNMASKED)) {
      throw new AssertionError("catch push failed: " + f.faultMessage());
    }
    spillOnce(f);
    while (f.segmentCount() < 3) {
      reserveOrThrow(f, 0, 1);
      if (f.topInfo() == UnderflowFrame.frame() && f.segmentCount() == 3) {
        break;
      }
      f.pushInfo(Pass.FRAME);
      if (f.stackDepthRefs() > 16 * Abi.INITIAL_STACK) {
        throw new AssertionError("no second spill");
      }
    }
    f.rs[0] = new Object();
    f.next = new Raiser(payload).entry;
    int status = Abi.DONE + Abi.FAULT + 1000;
    try {
      status = Dispatcher.run(f);
    } catch (RuntimeException e) {
      check("negative double corrupt never escapes (" + e + ")", false);
      return;
    }
    check("negative double corrupt stops at first fault",
        status == Abi.FAULT
            && f.faultMessage() != null
            && f.faultMessage().contains("UNDERFLOW without a SavedSegment"));
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      System.err.println("UnderflowUnwindLinkFailClosedCheck takes no arguments");
      System.exit(2);
    }
    regressionCorruptUnwindFaults();
    positiveSpillRaiseReachesHandler();
    positiveTwoLinkUnwindRestores();
    positiveMaskRestoreAcrossSpill();
    positiveSchedulePermutations();
    negativeNullLinkUnwind();
    negativeWrongTypeLinkUnwind();
    negativeRunCorruptLink();
    negativeDoubleCorruptStopsAtFirst();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("UnderflowUnwindLinkFailClosedCheck: " + checks + " checks passed");
  }

  private static final class Pass extends Code {
    private static final Pass CODE = new Pass();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "audit-pass", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.popR();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  private static final class Raiser extends Code {
    final Object payload;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "audit-raise", 0, 0, 0, 0);

    Raiser(Object payload) {
      this.payload = payload;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(new HsException(HsException.USER, payload));
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static final class Handler extends Code {
    final Object payload;
    int calls;
    boolean matched;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "audit-handler", 0, 1, 0, 0);

    Handler(Object payload) {
      this.payload = payload;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      matched = f.r[0] == payload;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }
}
