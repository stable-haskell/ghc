// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Wave-147 cluster triad: {@code array/should_run} empty/accumulated-array
 * bounds/indexing/freeze shapes ({@code arr006}, {@code arr010}) and TSO
 * allocation-limit tracking plus async {@code AllocationLimitExceeded}
 * delivery ({@code allocLimit1}, {@code allocLimit3}).
 *
 * <p>Root causes repaired in this slice (both fail-open holes, fixed
 * generally with no per-test special casing):
 * <ul>
 *   <li>{@link HsArray#copyTo} skipped every range check for an empty copy
 *   while {@code ghcjvm.checkPrimBounds} was set, so an out-of-range (even
 *   negative) zero-length copy was silently accepted in the checking lane.
 *   Every copy now validates identically on every flag setting (end-exact
 *   offsets pass, negative and past-end offsets refuse), the D-141 house
 *   rule pinned for the byte-array copies. See Note [Empty-copy validation
 *   parity] in {@link HsArray}.</li>
 *   <li>{@code rts_enableThreadAllocationLimit} / {@code
 *   rts_disableThreadAllocationLimit} returned silently when the carrier did
 *   not resolve to a {@link ThreadId} holder or {@link Fiber}, leaving the
 *   program running without (or with) its requested limit and hanging a
 *   limit test instead of failing closed at the arming site. Unresolvable
 *   carriers now refuse loudly with {@code REFUSED}. See Note
 *   [Limit-carrier fail-closed arming] in {@link MallocOps}.</li>
 * </ul>
 *
 * <p>Test classes per INV-QUAL-007:
 * <ul>
 *   <li>regression: the exact failing-first shapes (flag-on out-of-range
 *   empty copy accepted; garbage-carrier enable/disable silently ignored)
 *   now refuse.</li>
 *   <li>positive (+): valid, boundary, and testsuite-mirror inputs end to
 *   end: the {@code arr006} empty-array lifecycle, the {@code arr010}
 *   accumulate/freeze/read shape with exact values, and the full limit
 *   flow (set, FFI arm, charge past zero, safe-point trip with the exact
 *   limit payload and grace reset, masked deferral, post-unmask delivery,
 *   FFI disarm).</li>
 *   <li>negative (-): corrupt carriers, out-of-range/negative indices and
 *   sizes, shrink-grow, and null fibers refuse deterministically with
 *   identical exception types and untouched counters/flags.</li>
 * </ul>
 *
 * <p>Hand-rolled harness discipline (no jcstress): deterministic, single
 * threaded, loud failures. The 300&nbsp;KiB post-trip grace reset is the
 * pinned production value (verified by {@code
 * PerfDispatcherLoaderB3Check}); the pinned native default and its {@code
 * +RTS -xq} tuning stay out of scope here.
 */
public final class ArrAllocLimitClusterCheck {
  private ArrAllocLimitClusterCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void refuses(
      String name, Class<? extends RuntimeException> type, Runnable action) {
    try {
      action.run();
    } catch (RuntimeException e) {
      check(name, type.isInstance(e), "got " + e);
      return;
    }
    check(name, false, "accepted (no refusal)");
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during arr-alloc-limit cluster check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Info dummyInfo() {
    return Info.blockWithFormal(new NeverCode(), 0, Abi.FUNCTION, "arr-alloc-limit-dummy",
        0, 0, 0, 0, 0);
  }

  private static Fiber rootFiber(Scheduler s) {
    return s.newRoot(0, 1000, 64, false, dummyInfo(), false);
  }

  // --- regression: failing-first shapes now refuse ---

  private static void copyHoleClosed() {
    String prev = System.getProperty("ghcjvm.checkPrimBounds");
    System.setProperty("ghcjvm.checkPrimBounds", "true");
    try {
      HsArray src = HsArray.newFilled(4, "x");
      HsArray dst = HsArray.newFilled(4, null);
      // The hole: these were silently accepted before the fix.
      refuses("regression:copy-zero-past-end-flagon", IndexOutOfBoundsException.class,
          () -> src.copyTo(dst, 99, 99, 0));
      refuses("regression:copy-zero-negative-flagon", IndexOutOfBoundsException.class,
          () -> src.copyTo(dst, -1, 0, 0));
      refuses("regression:copy-zero-dst-negative-flagon", IndexOutOfBoundsException.class,
          () -> src.copyTo(dst, 0, -1, 0));
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.checkPrimBounds");
      } else {
        System.setProperty("ghcjvm.checkPrimBounds", prev);
      }
    }
  }

  private static void armingHoleClosed() {
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    ThreadId.forFiber(f);
    // The hole: these silently returned null with the limit disarmed.
    refuses("regression:enable-long-carrier", IllegalStateException.class,
        () -> MallocOps.invokeForeign("rts_enableThreadAllocationLimit", "unlifted->void",
            new Object[] {Long.valueOf(7L)}));
    refuses("regression:enable-null-carrier", IllegalStateException.class,
        () -> MallocOps.invokeForeign("rts_enableThreadAllocationLimit", "unlifted->void",
            new Object[] {null}));
    refuses("regression:enable-no-args", IllegalStateException.class,
        () -> MallocOps.invokeForeign("rts_enableThreadAllocationLimit", "unlifted->void",
            new Object[0]));
    refuses("regression:disable-string-carrier", IllegalStateException.class,
        () -> MallocOps.invokeForeign("rts_disableThreadAllocationLimit", "unlifted->void",
            new Object[] {"ThreadId 1"}));
    check("regression:refusals-leave-disarmed", !f.allocLimitEnabled, "flag moved");
  }

  // --- positive: arr006 empty-array lifecycle ---

  private static void emptyArrayLifecycle() {
    // array (1,0) []: newArray# 0#, unsafeFreezeArray#, zero reads.
    HsArray empty = HsArray.newFilled(0, null);
    check("arr006:length-zero", empty.length() == 0, "length=" + empty.length());
    HsArray frozen = empty.unsafeFreeze();
    check("arr006:freeze-alias", frozen == empty && empty.isFrozen(), "alias/frozen");
    check("arr006:frozen-length", frozen.length() == 0, "length=" + frozen.length());
    check("arr006:freeze-slice-empty",
        empty.freezeSlice(0, 0).length() == 0 && empty.freezeSlice(0, 0).isFrozen(), "slice");
    check("arr006:clone-slice-empty", empty.cloneSlice(0, 0).length() == 0, "clone");
    HsArray dst = HsArray.newFilled(0, null);
    empty.copyTo(dst, 0, 0, 0);
    check("arr006:copy-empty-end-exact", true, "returned");
    HsArray thawed = frozen.unsafeThaw();
    check("arr006:thaw-alias", thawed == frozen && !frozen.isFrozen(), "thaw");
    // Empty-array indexing refuses on both frozen and mutable views.
    refuses("arr006:neg-read-empty", IndexOutOfBoundsException.class, () -> frozen.read(0));
    refuses("arr006:neg-write-empty", IndexOutOfBoundsException.class, () -> thawed.write(0, "x"));
  }

  // --- positive: arr010 accumulate/freeze/read shape ---

  private static void accumArrayShape() {
    // hist (0,10) over [1..20,1..20]: newArray# 11#, 40 guarded writes,
    // unsafeFreezeArray#, 11 reads with exact values.
    HsArray marr = HsArray.newFilled(11, 0L);
    for (int k = 0; k < 40; k++) {
      int i = (k % 20) + 1;
      if (i >= 1 && i <= 10) {
        long old = (Long) marr.read(i);
        marr.write(i, old + 1L);
      }
    }
    HsArray arr = marr.unsafeFreeze();
    long[] expect = {0L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L};
    boolean exact = arr.length() == 11;
    for (int i = 0; i <= 10 && exact; i++) {
      exact &= Long.valueOf(expect[i]).equals(arr.read(i));
    }
    check("arr010:accum-exact", exact, "values");
    check("arr010:sizeof", arr.length() == 11, "length=" + arr.length());
    // Thawed alias observes the same closure (MM-8); clone is independent.
    HsArray alias = arr.unsafeThaw();
    alias.write(0, 9L);
    check("arr010:thaw-alias-visible", Long.valueOf(9L).equals(arr.read(0)), "alias");
    HsArray clone = HsArray.newFilled(11, 0L);
    arr.copyTo(clone, 0, 0, 11);
    clone.write(0, 0L);
    check("arr010:copy-independent", Long.valueOf(9L).equals(arr.read(0)), "shared");
  }

  // --- positive: allocLimit1 track + deliver ---

  private static void limitTrackAndDeliver() {
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    ThreadId tid = ThreadId.forFiber(f);
    Object ret = MallocOps.invokeForeign(
        "rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
    check("alloclimit1:enable-returns-null", ret == null && f.allocLimitEnabled, "armed=" + f.allocLimitEnabled);
    AllocationCounterOps.setCurrent(f, 10L * 1024L);
    check("alloclimit1:counter-set",
        AllocationCounterOps.readCurrent(f) == 10L * 1024L, "counter");
    for (int k = 0; k < 2000; k++) {
      AllocationCounterOps.chargeCurrent(f, 16L);
    }
    check("alloclimit1:counter-negative", f.allocCounter.get() < 0L, "counter=" + f.allocCounter.get());
    int rc = Dispatcher.pollAsync(f, "arr-cluster-limit1");
    check("alloclimit1:poll-raises", rc == Abi.RAISE, "rc=" + rc);
    check("alloclimit1:delivering",
        f.deliveringAsync && f.raised != null, "delivering=" + f.deliveringAsync);
    check("alloclimit1:payload-is-limit",
        f.raised != null && f.raised.payload() == RtsExceptions.allocationLimitExceeded(),
        "payload=" + f.raised);
    check("alloclimit1:grace-reset",
        f.allocCounter.get() == 300L * 1024L, "counter=" + f.allocCounter.get());
    Object ret2 = MallocOps.invokeForeign(
        "rts_disableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
    check("alloclimit1:disable", ret2 == null && !f.allocLimitEnabled, "armed=" + f.allocLimitEnabled);
  }

  // --- positive: allocLimit3 masked deferral then delivery ---

  private static void limitMaskedDeferral() {
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    ThreadId tid = ThreadId.forFiber(f);
    MallocOps.invokeForeign(
        "rts_enableThreadAllocationLimit", "unlifted->void", new Object[] {tid});
    AllocationCounterOps.setCurrent(f, 10L * 1024L);
    for (int k = 0; k < 2000; k++) {
      AllocationCounterOps.chargeCurrent(f, 16L);
    }
    // mask_: the breach must enqueue without delivering.
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    int rc = Dispatcher.pollAsync(f, "arr-cluster-limit3-masked");
    check("alloclimit3:masked-defers",
        rc == -1 && !f.deliveringAsync && f.raised == null, "rc=" + rc);
    check("alloclimit3:masked-resets-counter",
        f.allocCounter.get() == 300L * 1024L, "counter=" + f.allocCounter.get());
    // Unmask: the pending breach delivers exactly once with the limit payload.
    f.mask = Abi.UNMASKED;
    int rc2 = Dispatcher.pollAsync(f, "arr-cluster-limit3-unmasked");
    check("alloclimit3:unmasked-raises", rc2 == Abi.RAISE, "rc=" + rc2);
    check("alloclimit3:payload-is-limit",
        f.deliveringAsync && f.raised != null
            && f.raised.payload() == RtsExceptions.allocationLimitExceeded(),
        "raised=" + f.raised);
  }

  // --- negative: fail-closed bounds and carriers ---

  private static void negativeRefusals() {
    HsArray a = HsArray.newFilled(3, "x");
    refuses("neg:read-hi", IndexOutOfBoundsException.class, () -> a.read(3));
    refuses("neg:read-negative", IndexOutOfBoundsException.class, () -> a.read(-1));
    refuses("neg:write-hi", IndexOutOfBoundsException.class, () -> a.write(3, "y"));
    refuses("neg:cas-hi", IndexOutOfBoundsException.class,
        () -> a.compareAndExchange(3, "x", "y"));
    refuses("neg:shrink-grow", IndexOutOfBoundsException.class, () -> a.shrink(4));
    refuses("neg:shrink-negative", IndexOutOfBoundsException.class, () -> a.shrink(-1));
    refuses("neg:clone-past-end", IndexOutOfBoundsException.class, () -> a.cloneSlice(2, 2));
    refuses("neg:freeze-past-end", IndexOutOfBoundsException.class, () -> a.freezeSlice(0, 4));
    refuses("neg:copy-negative-n", IndexOutOfBoundsException.class,
        () -> a.copyTo(HsArray.newFilled(3, null), 0, 0, -1));
    refuses("neg:new-negative", IllegalArgumentException.class, () -> HsArray.newFilled(-1, "x"));
    Scheduler s = new Scheduler(1);
    Fiber f = rootFiber(s);
    ThreadId.forFiber(f);
    refuses("neg:enable-garbage-leaves-disarmed", IllegalStateException.class,
        () -> MallocOps.invokeForeign("rts_enableThreadAllocationLimit", "unlifted->void",
            new Object[] {new Object()}));
    check("neg:garbage-leaves-disarmed", !f.allocLimitEnabled, "flag moved");
    try {
      AllocationCounterOps.setCurrent(null, 1L);
      check("neg:null-fiber-set", false, "accepted");
    } catch (NullPointerException e) {
      check("neg:null-fiber-set", true, "thrown");
    }
  }

  public static void main(String[] args) {
    copyHoleClosed();
    armingHoleClosed();
    emptyArrayLifecycle();
    accumArrayShape();
    limitTrackAndDeliver();
    limitMaskedDeferral();
    negativeRefusals();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("arr-alloc-limit-cluster-cases " + passed);
  }
}
