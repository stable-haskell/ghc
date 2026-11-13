// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * Focused pins for guest allocation charging ({@link AllocationCharge}):
 * the exact {@code 8*(2+ceil(n/8))} byte-count table (small sizes plus the
 * wrap boundary, cross-checked by exact {@link BigInteger} arithmetic),
 * negative-size and other-kind refusals, charge-after-success-only ordering
 * (success charges exactly; every allocation failure leaves the counter
 * bit-identical), no-throw/no-yield charge application (extreme values with
 * register/stack/scheduler/fault sentinels preserved), other-fiber charge
 * isolation, and charge exactness under concurrent writers.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.AllocationChargeCheck}. Prints one deterministic summary line.
 * Exit 0 means every probe passed; any failure throws with the probe name.
 */
public final class AllocationChargeCheck {
  private AllocationChargeCheck() {}

  private static int checks;
  private static final long SENTINEL = 0x123456789abcdef0L;
  /** Largest payload with no formula wrap: 8*(2+ceil(n/8)) stays positive. */
  private static final long NO_WRAP_TOP = 9223372036854775784L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("AllocationChargeCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during allocationcharge check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info DUMMY = Info.blockWithFormal(
      NEVER, 0, Abi.FUNCTION, "allocationcharge-dummy", 0, 0, 0, 0, 0);

  private static Fiber root(Scheduler s) {
    return s.newRoot(0, 1000, 64, false, DUMMY, false);
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t));
      return;
    }
    check(name, false);
  }

  /**
   * Independent formula route: exact {@code 8*(2+ceil(n/8))} in {@link
   * BigInteger} (add-then-divide ceil, exact multiply), reduced mod 2^64.
   * Shares no code path with the shift/add/multiply route under test.
   */
  private static long bigFormula(long n) {
    BigInteger payload =
        BigInteger.valueOf(n).add(BigInteger.valueOf(7)).divide(BigInteger.valueOf(8));
    BigInteger bytes = payload.add(BigInteger.valueOf(2)).multiply(BigInteger.valueOf(8));
    return bytes.mod(BigInteger.ONE.shiftLeft(64)).longValue();
  }

  private static void formulaRow(long n, long want) {
    long got = AllocationCharge.newByteArrayBytes(n);
    check("formula-n" + n, got == want);
    check("formula-big-n" + n, bigFormula(n) == want);
  }

  private static void formulaTable() {
    formulaRow(0L, 16L);
    formulaRow(1L, 24L);
    formulaRow(7L, 24L);
    formulaRow(8L, 24L);
    formulaRow(9L, 32L);
    formulaRow(15L, 32L);
    formulaRow(16L, 32L);
    formulaRow(17L, 40L);
    formulaRow(24L, 40L);
    formulaRow(25L, 48L);
    formulaRow(100L, 120L);
    // Wrap boundary pair: last exact row, then first wrapped row.
    formulaRow(NO_WRAP_TOP, 9223372036854775800L);
    formulaRow(NO_WRAP_TOP + 1, Long.MIN_VALUE);
    formulaRow(Long.MAX_VALUE - 7, Long.MIN_VALUE + 8);
    formulaRow(Long.MAX_VALUE, Long.MIN_VALUE + 16);
    // Negative sizes have no count (mirror of the allocation size refusal).
    expectThrow("formula-neg1", IndexOutOfBoundsException.class,
        () -> AllocationCharge.newByteArrayBytes(-1L));
    expectThrow("formula-negmin", IndexOutOfBoundsException.class,
        () -> AllocationCharge.newByteArrayBytes(Long.MIN_VALUE));
  }

  private static void expectOwed(String name, String kind) {
    try {
      AllocationCharge.otherKindBytes(kind);
      check(name, false);
    } catch (UnsupportedOperationException owed) {
      check(name, owed.getMessage() != null && owed.getMessage().contains("OWED"));
    }
  }

  private static void refusals() {
    expectOwed("owed-array", "Array");
    expectOwed("owed-mutvar", "MutVar");
    expectOwed("owed-empty", "");
    expectThrow("owed-null", NullPointerException.class,
        () -> AllocationCharge.otherKindBytes(null));
    // Null fibers fail fast, before any allocation or counter contact.
    expectThrow("null-charge", NullPointerException.class,
        () -> AllocationCharge.chargeAfterSuccess(null, 24L));
    expectThrow("null-plain", NullPointerException.class,
        () -> AllocationCharge.newByteArrayCharged(null, 8L));
    expectThrow("null-pinned", NullPointerException.class,
        () -> AllocationCharge.newPinnedByteArrayCharged(null, 8L));
    expectThrow("null-aligned", NullPointerException.class,
        () -> AllocationCharge.newAlignedPinnedByteArrayCharged(null, 8L, 8L));
  }

  private static void afterSuccessOnly() {
    // Success legs: allocation succeeds, exact charge lands, array is real.
    Fiber f = fiber();
    ByteArray plain8 = AllocationCharge.newByteArrayCharged(f, 8L);
    check("plain8-len", plain8.length() == 8);
    check("plain8-charge", AllocationCounterOps.readCurrent(f) == -24L);
    ByteArray plain0 = AllocationCharge.newByteArrayCharged(f, 0L);
    check("plain0-len", plain0.length() == 0);
    check("plain0-charge", AllocationCounterOps.readCurrent(f) == -40L);
    ByteArray pinned9 = AllocationCharge.newPinnedByteArrayCharged(f, 9L);
    check("pinned9-len", pinned9.length() == 9);
    check("pinned9-charge", AllocationCounterOps.readCurrent(f) == -72L);
    ByteArray aligned8 = AllocationCharge.newAlignedPinnedByteArrayCharged(f, 8L, 8L);
    check("aligned8-len", aligned8.length() == 8);
    check("aligned8-charge", AllocationCounterOps.readCurrent(f) == -96L);
    check("success-stack-untouched", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);

    // Failure legs: every allocation throw leaves the counter bit-identical.
    Fiber g = fiber();
    long mark = 500L;
    AllocationCounterOps.setCurrent(g, mark);
    expectThrow("fail-neg", IndexOutOfBoundsException.class,
        () -> AllocationCharge.newByteArrayCharged(g, -1L));
    check("fail-neg-untouched", AllocationCounterOps.readCurrent(g) == mark);
    expectThrow("fail-huge", ArithmeticException.class,
        () -> AllocationCharge.newByteArrayCharged(g, 1L << 31));
    check("fail-huge-untouched", AllocationCounterOps.readCurrent(g) == mark);
    expectThrow("fail-max", ArithmeticException.class,
        () -> AllocationCharge.newByteArrayCharged(g, Long.MAX_VALUE));
    check("fail-max-untouched", AllocationCounterOps.readCurrent(g) == mark);
    expectThrow("fail-pinned-neg", IndexOutOfBoundsException.class,
        () -> AllocationCharge.newPinnedByteArrayCharged(g, -1L));
    check("fail-pinned-neg-untouched", AllocationCounterOps.readCurrent(g) == mark);
    expectThrow("fail-pinned-huge", ArithmeticException.class,
        () -> AllocationCharge.newPinnedByteArrayCharged(g, 1L << 31));
    check("fail-pinned-huge-untouched", AllocationCounterOps.readCurrent(g) == mark);
    expectThrow("fail-aligned-align", IllegalArgumentException.class,
        () -> AllocationCharge.newAlignedPinnedByteArrayCharged(g, 8L, 0L));
    check("fail-aligned-align-untouched", AllocationCounterOps.readCurrent(g) == mark);
    expectThrow("fail-aligned-neg", IndexOutOfBoundsException.class,
        () -> AllocationCharge.newAlignedPinnedByteArrayCharged(g, -1L, 8L));
    check("fail-aligned-neg-untouched", AllocationCounterOps.readCurrent(g) == mark);
    check("fail-stack-untouched", g.stackDepthWords() == 0 && g.stackDepthRefs() == 0);
  }

  private static void chargeExtreme(Fiber f, long installed, long bytes, long want, String name) {
    // Direct seam install: the setter entry would clear stale refs (its
    // documented contract), which would mask the charge's register behavior.
    f.allocCounter.set(installed);
    AllocationCharge.chargeAfterSuccess(f, bytes);
    check(name, AllocationCounterOps.readCurrent(f) == want);
  }

  private static void noThrowNoYield() {
    Fiber[] fibers = {fiber(), root(new Scheduler(1))};
    String[] tags = {"bare", "root"};
    for (int k = 0; k < fibers.length; k++) {
      Fiber f = fibers[k];
      String tag = tags[k];
      // Install sentinels after the setter (the setter clears stale refs;
      // the charge must not touch registers at all).
      AllocationCounterOps.setCurrent(f, 0L);
      f.writeHandoffWord(0, SENTINEL);
      Object ref = new Object();
      f.writeHandoffRef(0, ref);
      long yields = f.yields;
      long fuel = f.fuel;
      boolean yieldFlag = f.yieldToScheduler;
      int id = f.id;
      int cap = f.capId;
      int sw = f.stackDepthWords();
      int sr = f.stackDepthRefs();
      // Extreme charges: exact, wrapping, never throwing (a throw would
      // fail the check outright). Deeply negative results trip no limit.
      chargeExtreme(f, 0L, 0L, 0L, tag + "-zero");
      chargeExtreme(f, 0L, 1L, -1L, tag + "-one");
      chargeExtreme(f, 100L, 30L, 70L, tag + "-sub");
      chargeExtreme(f, Long.MIN_VALUE, 1L, Long.MAX_VALUE, tag + "-min-wrap");
      chargeExtreme(f, Long.MAX_VALUE, -1L, Long.MIN_VALUE, tag + "-max-wrap");
      chargeExtreme(f, 0L, Long.MIN_VALUE, Long.MIN_VALUE, tag + "-min-charge");
      chargeExtreme(f, Long.MIN_VALUE, Long.MIN_VALUE, 0L, tag + "-min-self");
      chargeExtreme(f, -1L, Long.MAX_VALUE, Long.MIN_VALUE, tag + "-top-wrap");
      chargeExtreme(f, Long.MAX_VALUE, Long.MAX_VALUE, 0L, tag + "-max-self");
      // Nothing but the counter moved: no yield, park, fault, or
      // register/stack/scheduler contact.
      check(tag + "-w0", f.readHandoffWord(0) == SENTINEL);
      check(tag + "-ref", f.readHandoffRef(0) == ref);
      check(tag + "-fault", f.faultMessage() == null);
      check(tag + "-yield-flag", f.yieldToScheduler == yieldFlag);
      check(tag + "-yields", f.yields == yields);
      check(tag + "-fuel", f.fuel == fuel);
      check(tag + "-id", f.id == id && f.capId == cap);
      check(tag + "-stack", f.stackDepthWords() == sw && f.stackDepthRefs() == sr);
    }
  }

  private static void isolation() {
    Scheduler s = new Scheduler(1);
    Fiber a = root(s);
    Fiber b = root(s);
    Fiber c = root(s);
    AllocationCharge.chargeAfterSuccess(a, 24L);
    check("iso-a", AllocationCounterOps.readCurrent(a) == -24L);
    check("iso-b-untouched", AllocationCounterOps.readCurrent(b) == 0L);
    ByteArray got = AllocationCharge.newByteArrayCharged(a, 9L);
    check("iso-len", got.length() == 9);
    check("iso-a2", AllocationCounterOps.readCurrent(a) == -56L);
    check("iso-b-untouched2", AllocationCounterOps.readCurrent(b) == 0L);
    AllocationCharge.chargeAfterSuccess(b, 16L);
    check("iso-b", AllocationCounterOps.readCurrent(b) == -16L);
    check("iso-a-untouched", AllocationCounterOps.readCurrent(a) == -56L);
    check("iso-c-untouched", AllocationCounterOps.readCurrent(c) == 0L);
  }

  private static void concurrentCharges() throws InterruptedException {
    // Raw charges linearize exactly.
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, 24000L);
    int writers = 4;
    int perWriter = 250;
    Thread[] threads = new Thread[writers];
    for (int i = 0; i < writers; i++) {
      threads[i] = new Thread(() -> {
        for (int j = 0; j < perWriter; j++) {
          AllocationCharge.chargeAfterSuccess(f, 24L);
        }
      });
      threads[i].start();
    }
    for (Thread t : threads) {
      t.join(30_000L);
      check("raw-join", !t.isAlive());
    }
    check("raw-concurrent-exact", AllocationCounterOps.readCurrent(f) == 0L);

    // Wrapper allocate-and-charge linearizes exactly too.
    Fiber g = fiber();
    int allocThreads = 4;
    int perThread = 50;
    List<Throwable> failures = Collections.synchronizedList(new ArrayList<>());
    Thread[] allocs = new Thread[allocThreads];
    for (int i = 0; i < allocThreads; i++) {
      allocs[i] = new Thread(() -> {
        try {
          for (int j = 0; j < perThread; j++) {
            ByteArray ba = AllocationCharge.newByteArrayCharged(g, 8L);
            if (ba.length() != 8) {
              throw new AssertionError("concurrent wrapper length " + ba.length());
            }
          }
        } catch (Throwable t) {
          failures.add(t);
        }
      });
      allocs[i].start();
    }
    for (Thread t : allocs) {
      t.join(30_000L);
      check("alloc-join", !t.isAlive());
    }
    check("alloc-no-failure", failures.isEmpty());
    check("alloc-concurrent-exact",
        AllocationCounterOps.readCurrent(g) == -(long) allocThreads * perThread * 24L);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("no modes: runs all legs");
    }
    formulaTable();
    refusals();
    afterSuccessOnly();
    noThrowNoYield();
    isolation();
    concurrentCharges();
    System.out.println("ok AllocationChargeCheck " + checks);
  }
}
