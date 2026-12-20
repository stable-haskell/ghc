// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.Callable;

/**
 * Behavioral triad for the heap-overflow allocation exit (overflow1):
 * an over-capacity charged byte-array allocation is refused before
 * allocation as {@code HeapOverflowExit} (still an
 * {@link ArithmeticException} with the identical {@code "size " + n}
 * message, counter untouched), the process boundary maps that typed
 * evidence to exit 251 instead of the exit-4 fault, and every other
 * refusal keeps its exact pre-existing shape — negative size, bad
 * alignment (which precedes even an over-capacity size), a host
 * {@link OutOfMemoryError} from an in-capacity backing reservation, and
 * a lookalike fault string carrying the signal's class name as text.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.HeapOverflowAllocCheck}. Prints one deterministic summary
 * line; exits nonzero on any failure. The two boundary-mapping probes
 * emit the bare heap-overflow report to this process's fd 2 (the report
 * under test); verdicts are on stdout.
 */
public final class HeapOverflowAllocCheck {
  private HeapOverflowAllocCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok) {
    if (!ok) {
      FAILURES.add(name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** Capture the throw of {@code body}, or null when it returns normally. */
  private static Throwable thrown(Runnable body) {
    try {
      body.run();
      return null;
    } catch (Throwable t) {
      return t;
    }
  }

  /**
   * Regression (overflow1 shape): {@code newByteArray# (maxInt# -# 10#)}
   * reaches the charged wrapper with {@code Long.MAX_VALUE - 10}. Before
   * the fix this surfaced as a plain {@link ArithmeticException} fault
   * (exit 4, {@code ghc-jvm: fault:} lines); it must now be the typed
   * heap-overflow signal carrying size, fiber, and cause, with the
   * allocation counter bit-identical.
   */
  private static void regression() {
    long size = Long.MAX_VALUE - 10L;
    Fiber f = fiber();
    long mark = 500L;
    AllocationCounterOps.setCurrent(f, mark);

    Throwable t = thrown(() -> AllocationCharge.newByteArrayCharged(f, size));
    check("reg-plain-type", t instanceof HeapOverflowExit);
    check("reg-plain-arith", t instanceof ArithmeticException);
    check("reg-plain-message",
        t != null && ("size " + size).equals(t.getMessage()));
    check("reg-plain-size",
        t instanceof HeapOverflowExit && ((HeapOverflowExit) t).size() == size);
    check("reg-plain-fiber",
        t instanceof HeapOverflowExit && ((HeapOverflowExit) t).fiber() == f);
    check("reg-plain-cause", t != null && t.getCause() instanceof ArithmeticException);
    check("reg-plain-untouched", AllocationCounterOps.readCurrent(f) == mark);

    Throwable boundary = thrown(() -> AllocationCharge.newByteArrayCharged(f, 1L << 31));
    check("reg-capacity-type", boundary instanceof HeapOverflowExit);
    check("reg-capacity-untouched", AllocationCounterOps.readCurrent(f) == mark);

    Throwable pinned = thrown(() -> AllocationCharge.newPinnedByteArrayCharged(f, Long.MAX_VALUE));
    check("reg-pinned-type", pinned instanceof HeapOverflowExit);
    check("reg-pinned-untouched", AllocationCounterOps.readCurrent(f) == mark);

    Throwable aligned = thrown(
        () -> AllocationCharge.newAlignedPinnedByteArrayCharged(f, Long.MAX_VALUE, 16L));
    check("reg-aligned-type", aligned instanceof HeapOverflowExit);
    check("reg-aligned-untouched", AllocationCounterOps.readCurrent(f) == mark);
  }

  /** Positive: ordinary charged allocations still allocate and charge exactly. */
  private static void positive() {
    Fiber f = fiber();
    ByteArray plain = AllocationCharge.newByteArrayCharged(f, 8L);
    check("pos-plain-len", plain.length() == 8);
    check("pos-plain-charge", AllocationCounterOps.readCurrent(f) == -24L);
    ByteArray pinned = AllocationCharge.newPinnedByteArrayCharged(f, 9L);
    check("pos-pinned-len", pinned.length() == 9);
    check("pos-pinned-charge", AllocationCounterOps.readCurrent(f) == -56L);
    ByteArray aligned = AllocationCharge.newAlignedPinnedByteArrayCharged(f, 16L, 16L);
    check("pos-aligned-len", aligned.length() == 16);
    check("pos-aligned-charge", AllocationCounterOps.readCurrent(f) == -88L);
    ByteArray zero = AllocationCharge.newByteArrayCharged(f, 0L);
    check("pos-zero-len", zero.length() == 0);
    check("pos-zero-charge", AllocationCounterOps.readCurrent(f) == -104L);
  }

  /**
   * Negative: every non-allocation refusal keeps its exact pre-existing
   * type and is never translated to the heap-overflow signal — negative
   * size, bad alignment, null fiber, and the offset lane
   * ({@code ByteArrayOps} checkSize outside an allocation entry point).
   */
  private static void negative() {
    Fiber f = fiber();
    long mark = 500L;
    AllocationCounterOps.setCurrent(f, mark);

    Throwable neg = thrown(() -> AllocationCharge.newByteArrayCharged(f, -1L));
    check("neg-size-type", neg instanceof IndexOutOfBoundsException);
    check("neg-size-not-heap", !(neg instanceof HeapOverflowExit));

    Throwable align = thrown(
        () -> AllocationCharge.newAlignedPinnedByteArrayCharged(f, 8L, 0L));
    check("neg-align-type", align instanceof IllegalArgumentException);
    check("neg-align-not-heap", !(align instanceof HeapOverflowExit));

    Throwable nullFiber = thrown(() -> AllocationCharge.newByteArrayCharged(null, 8L));
    check("neg-null-type", nullFiber instanceof NullPointerException);
    check("neg-null-not-heap", !(nullFiber instanceof HeapOverflowExit));

    ByteArray small = ByteArrayOps.newByteArray(8L);
    Throwable offset = thrown(() -> ByteArrayOps.indexWord8(small, Long.MAX_VALUE));
    check("neg-offset-type", offset instanceof ArithmeticException);
    check("neg-offset-not-heap", !(offset instanceof HeapOverflowExit));
    check("neg-offset-message",
        offset != null && ("size " + Long.MAX_VALUE).equals(offset.getMessage()));

    check("neg-untouched", AllocationCounterOps.readCurrent(f) == mark);

    // Alignment precedes capacity: an over-capacity size with a bad
    // alignment keeps the alignment refusal, exactly as the allocating
    // lane ordered it before the capacity guard existed.
    Throwable alignFirst = thrown(
        () -> AllocationCharge.newAlignedPinnedByteArrayCharged(f, Long.MAX_VALUE, 0L));
    check("neg-align-first-type", alignFirst instanceof IllegalArgumentException);
    check("neg-align-first-not-heap", !(alignFirst instanceof HeapOverflowExit));
    check("neg-align-first-untouched", AllocationCounterOps.readCurrent(f) == mark);

    // Host exhaustion is not guest overflow: an in-capacity request whose
    // backing reservation the host refuses (under the documented
    // {@code -Xmx1g} run this 2 GiB backing fails fast) surfaces as the
    // host {@link OutOfMemoryError} itself — never translated, counter
    // untouched. On a heap large enough to satisfy it the allocation
    // simply succeeds; either way it is never the heap-overflow signal.
    Fiber fOom = fiber();
    AllocationCounterOps.setCurrent(fOom, mark);
    Throwable oom = thrown(
        () -> AllocationCharge.newByteArrayCharged(fOom, (long) Integer.MAX_VALUE));
    check("neg-hostoom-not-heap", !(oom instanceof HeapOverflowExit));
    check("neg-hostoom-shape", oom == null || oom instanceof OutOfMemoryError);
    if (oom != null) {
      check("neg-hostoom-untouched", AllocationCounterOps.readCurrent(fOom) == mark);
    }
  }

  /**
   * Boundary mapping: only typed evidence decides exit 251 at the process
   * boundary (never the exit-4 fault, and never the prim-bounds 134) —
   * the thrown signal itself, the typed outcome mark copied from the
   * fiber, and the fiber's typed mark in {@code classify}. A fault string
   * that merely looks like the signal's {@code String.valueOf} rendering
   * (the regression: pre-fix this spoofed exit 251 by prefix match) keeps
   * the plain fault mapping on every lane, as does a plain capacity
   * {@link ArithmeticException}.
   */
  private static void boundary() {
    Fiber f = fiber();
    Callable<Integer> raise = () -> {
      throw new HeapOverflowExit(f, 5L, new ArithmeticException("size 5"));
    };
    check("bnd-guard-251", Main.guardTopLevel(raise) == Abi.EXIT_HEAP_OVERFLOW);

    Callable<Integer> plainRaise = () -> {
      throw new ArithmeticException("size 5");
    };
    check("bnd-guard-plain-4", Main.guardTopLevel(plainRaise) == Abi.EXIT_FAULT);

    Main.IoOutcome o = new Main.IoOutcome();
    o.owned = true;
    o.saved = true;
    o.fault = "ghcjvm.rts.HeapOverflowExit: size 5";
    o.heapOverflow = true;
    check("bnd-outcome-251", Main.mapIoOutcome("prog.jar", f, o, false) == 251);

    Main.IoOutcome lookalike = new Main.IoOutcome();
    lookalike.owned = true;
    lookalike.saved = true;
    lookalike.fault = "ghcjvm.rts.HeapOverflowExit: size 5";
    check("bnd-lookalike-fault-4",
        Main.mapIoOutcome("prog.jar", f, lookalike, false) == Abi.EXIT_FAULT);

    Main.IoOutcome plain = new Main.IoOutcome();
    plain.owned = true;
    plain.saved = true;
    plain.fault = "java.lang.ArithmeticException: size 5";
    check("bnd-plain-fault-4", Main.mapIoOutcome("prog.jar", f, plain, false) == Abi.EXIT_FAULT);

    Fiber typed = fiber();
    typed.faultHeapOverflow("ghcjvm.rts.HeapOverflowExit: size 5");
    check("bnd-classify-typed-251", Main.classify(typed, Abi.FAULT, "prog") == 251);

    typed.fault("ordinary fault");
    check("bnd-plain-replaces-mark", !typed.heapOverflowFault());
    typed.faultHeapOverflow("capacity");
    typed.clearFault();
    check("bnd-cleared", !typed.heapOverflowFault() && typed.faultMessage() == null);
    typed.faultHeapOverflow("capacity");
    synchronized (RtsLock.LOCK) {
      typed.resetForCarrierReuse();
    }
    check("bnd-reused", !typed.heapOverflowFault() && typed.faultMessage() == null);

    Fiber spoof = fiber();
    spoof.fault("ghcjvm.rts.HeapOverflowExit: size 5");
    check("bnd-classify-lookalike-4",
        Main.classify(spoof, Abi.FAULT, "prog") == Abi.EXIT_FAULT);
  }

  public static void main(String[] args) {
    regression();
    positive();
    negative();
    boundary();
    if (!FAILURES.isEmpty()) {
      throw new AssertionError("HeapOverflowAllocCheck failures: " + FAILURES);
    }
    System.out.println("heapoverflow-alloc-check: passed=" + checks + " failed=0");
  }
}
