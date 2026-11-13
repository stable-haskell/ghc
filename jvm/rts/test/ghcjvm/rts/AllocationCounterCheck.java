// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused pins for the thread allocation-counter setter slice ({@link
 * AllocationCounterOps}): frozen-seam initial 0, setter replacement (never
 * accumulation), charge subtraction with two's-complement wrap, other-thread
 * targeting with fiber independence, refusal legs (unresolvable {@code
 * ThreadId#} carriers refuse with {@code REFUSED} before any counter
 * contact; null fibers fail fast), charge atomicity under concurrent
 * writers, and retained-observation legs (multi-charge accumulation,
 * wrap-to-positive via a large charge, monotonic decrease) mirroring the
 * Haskell fixture's retained arms in exact Java longs.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.AllocationCounterCheck}. Prints one deterministic summary line.
 */
public final class AllocationCounterCheck {
  private AllocationCounterCheck() {}

  private static int checks;
  private static final long SENTINEL = 0x123456789abcdef0L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("AllocationCounterCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during allocationcounter check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info DUMMY = Info.blockWithFormal(
      NEVER, 0, Abi.FUNCTION, "allocationcounter-dummy", 0, 0, 0, 0, 0);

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

  private static void initialAndReplace() {
    Fiber f = fiber();
    check("initial-zero", AllocationCounterOps.readCurrent(f) == 0L);
    f.w[0] = SENTINEL;
    f.r[0] = new Object();
    int status = AllocationCounterOps.setCurrent(f, 100L);
    check("set-status", status == Abi.RETURN);
    check("set-installs", AllocationCounterOps.readCurrent(f) == 100L);
    check("set-stack-untouched", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    check("set-w0-preserved", f.w[0] == SENTINEL);
    check("set-clears-stale-refs", f.r[0] == null);
    // Replacement, never accumulation.
    check("reset-status", AllocationCounterOps.setCurrent(f, 5L) == Abi.RETURN);
    check("reset-replaces", AllocationCounterOps.readCurrent(f) == 5L);
    // Extreme values install exactly (signed Int64, no clamping).
    check("set-min", AllocationCounterOps.setCurrent(f, Long.MIN_VALUE) == Abi.RETURN
        && AllocationCounterOps.readCurrent(f) == Long.MIN_VALUE);
    check("set-max", AllocationCounterOps.setCurrent(f, Long.MAX_VALUE) == Abi.RETURN
        && AllocationCounterOps.readCurrent(f) == Long.MAX_VALUE);
    check("set-negative", AllocationCounterOps.setCurrent(f, -1L) == Abi.RETURN
        && AllocationCounterOps.readCurrent(f) == -1L);
  }

  private static void chargeSubtractsAndWraps() {
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, 100L);
    AllocationCounterOps.chargeCurrent(f, 30L);
    check("charge-subtracts", AllocationCounterOps.readCurrent(f) == 70L);
    // Wrap: 0 - 1 stays representable as -1 (never a limit trip here).
    AllocationCounterOps.setCurrent(f, 0L);
    AllocationCounterOps.chargeCurrent(f, 1L);
    check("charge-wraps-below-zero", AllocationCounterOps.readCurrent(f) == -1L);
    // Long.MIN_VALUE charge: 0 + (-MIN_VALUE) mod 2^64 = MIN_VALUE.
    AllocationCounterOps.setCurrent(f, 0L);
    AllocationCounterOps.chargeCurrent(f, Long.MIN_VALUE);
    check("charge-min-wraps", AllocationCounterOps.readCurrent(f) == Long.MIN_VALUE);
    // MAX + 1 wraps to MIN.
    AllocationCounterOps.setCurrent(f, Long.MAX_VALUE);
    AllocationCounterOps.chargeCurrent(f, -1L);
    check("charge-negative-adds-wraps",
        AllocationCounterOps.readCurrent(f) == Long.MIN_VALUE);
    // Zero charge is a no-op read-modify-write.
    AllocationCounterOps.setCurrent(f, 42L);
    AllocationCounterOps.chargeCurrent(f, 0L);
    check("charge-zero-noop", AllocationCounterOps.readCurrent(f) == 42L);
    check("charge-stack-untouched", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  private static void otherThread() {
    Scheduler s = new Scheduler(1);
    Fiber current = root(s);
    Fiber other = root(s);
    ThreadId self = ThreadId.forFiber(current);
    ThreadId peer = ThreadId.forFiber(other);
    check("other-initial-zero",
        AllocationCounterOps.readCurrent(current) == 0L
            && AllocationCounterOps.readCurrent(other) == 0L);
    current.writeHandoffWord(0, SENTINEL);
    current.writeHandoffRef(0, new Object());
    Object targetRef = new Object();
    other.writeHandoffRef(0, targetRef);
    int cw = current.stackDepthWords();
    int cr = current.stackDepthRefs();
    int ow = other.stackDepthWords();
    int oref = other.stackDepthRefs();
    int status = AllocationCounterOps.setOther(current, 42L, peer);
    check("other-status", status == Abi.RETURN);
    check("other-installs", AllocationCounterOps.readOther(current, peer) == 42L);
    check("other-current-untouched", AllocationCounterOps.readCurrent(current) == 0L);
    check("other-w0-preserved", current.readHandoffWord(0) == SENTINEL);
    check("other-clears-current-refs", current.readHandoffRef(0) == null);
    check("other-target-registers-untouched", other.readHandoffRef(0) == targetRef);
    check("other-stack-untouched",
        current.stackDepthWords() == cw && current.stackDepthRefs() == cr
            && other.stackDepthWords() == ow && other.stackDepthRefs() == oref);
    // Replaces on the target, never accumulates.
    check("other-reset", AllocationCounterOps.setOther(current, 7L, peer) == Abi.RETURN
        && AllocationCounterOps.readCurrent(other) == 7L);
    // Self holder through the other entry is a plain raw write to self.
    check("other-self-holder", AllocationCounterOps.setOther(current, 9L, self) == Abi.RETURN
        && AllocationCounterOps.readCurrent(current) == 9L
        && AllocationCounterOps.readCurrent(other) == 7L);
    // Fibers stay independent.
    Fiber third = root(s);
    check("other-independence", AllocationCounterOps.readCurrent(third) == 0L);
  }

  private static void expectOtherRefused(
      String name, Fiber current, Fiber other, Object carrier, long currentMark, long otherMark) {
    AllocationCounterOps.setCurrent(current, currentMark);
    AllocationCounterOps.setCurrent(other, otherMark);
    current.writeHandoffWord(0, SENTINEL);
    Object stale = new Object();
    current.writeHandoffRef(0, stale);
    int cw = current.stackDepthWords();
    int cr = current.stackDepthRefs();
    int status = AllocationCounterOps.setOther(current, 1234L, carrier);
    check(name + " status", status == Abi.FAULT);
    check(name + " needle",
        current.faultMessage() != null
            && current.faultMessage().contains("REFUSED")
            && current.faultMessage().contains("setOtherThreadAllocationCounter#"));
    // Pure refusal: no counter contact happened.
    check(name + " current untouched", AllocationCounterOps.readCurrent(current) == currentMark);
    check(name + " other untouched", AllocationCounterOps.readCurrent(other) == otherMark);
    check(name + " w0 preserved", current.readHandoffWord(0) == SENTINEL);
    check(name + " refs preserved", current.readHandoffRef(0) == stale);
    check(name + " stack untouched",
        current.stackDepthWords() == cw && current.stackDepthRefs() == cr);
  }

  private static void refusals() {
    Scheduler s = new Scheduler(1);
    Fiber current = root(s);
    Fiber other = root(s);
    ThreadId.forFiber(current);
    ThreadId peer = ThreadId.forFiber(other);
    expectOtherRefused("refuse-null", current, other, null, 11L, 22L);
    expectOtherRefused("refuse-object", current, other, new Object(), 11L, 22L);
    expectOtherRefused("refuse-string", current, other, "ThreadId 1", 11L, 22L);
    // A resolvable carrier still works after refusals (no stuck state).
    check("refuse-then-ok", AllocationCounterOps.setOther(current, 33L, peer) == Abi.RETURN
        && AllocationCounterOps.readCurrent(other) == 33L);
    // Value-returning read refuses by throwing (no status channel).
    expectThrow("readOther-null", IllegalStateException.class,
        () -> AllocationCounterOps.readOther(current, null));
    expectThrow("readOther-object", IllegalStateException.class,
        () -> AllocationCounterOps.readOther(current, new Object()));
    try {
      AllocationCounterOps.readOther(current, new Object());
      check("readOther-needle", false);
    } catch (IllegalStateException refused) {
      check("readOther-needle",
          refused.getMessage() != null && refused.getMessage().contains("REFUSED"));
    }
    // Null fibers fail fast, before any carrier contact.
    expectThrow("null-setCurrent", NullPointerException.class,
        () -> AllocationCounterOps.setCurrent(null, 1L));
    expectThrow("null-setOther", NullPointerException.class,
        () -> AllocationCounterOps.setOther(null, 1L, peer));
    expectThrow("null-readCurrent", NullPointerException.class,
        () -> AllocationCounterOps.readCurrent(null));
    expectThrow("null-readOther", NullPointerException.class,
        () -> AllocationCounterOps.readOther(null, peer));
    expectThrow("null-charge", NullPointerException.class,
        () -> AllocationCounterOps.chargeCurrent(null, 1L));
  }

  private static void concurrentCharges() throws InterruptedException {
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, 1000L);
    int writers = 4;
    int perWriter = 250;
    Thread[] threads = new Thread[writers];
    for (int i = 0; i < writers; i++) {
      threads[i] = new Thread(() -> {
        for (int j = 0; j < perWriter; j++) {
          AllocationCounterOps.chargeCurrent(f, 1L);
        }
      });
      threads[i].start();
    }
    for (Thread t : threads) {
      t.join(30_000L);
      check("charge-join", !t.isAlive());
    }
    // Charges linearize: exactly writers*perWriter bytes subtracted.
    check("charge-concurrent-exact", AllocationCounterOps.readCurrent(f) == 0L);
  }

  private static void retainedObservations() {
    Fiber f = fiber();
    // Multi-charge accumulation mirrors the Haskell retained-big arm's
    // ~1.8MB in exact Java longs (no ~4KiB approx here).
    AllocationCounterOps.setCurrent(f, 0L);
    for (int i = 0; i < 10; i++) {
      AllocationCounterOps.chargeCurrent(f, 180_000L);
    }
    check("retained-accumulates-exact", AllocationCounterOps.readCurrent(f) == -1_800_000L);
    // Wrap via charge mirrors retained-wrap: MIN+100k minus 1.8MB wraps positive.
    AllocationCounterOps.setCurrent(f, Long.MIN_VALUE + 100_000L);
    AllocationCounterOps.chargeCurrent(f, 1_800_000L);
    long wrapped = AllocationCounterOps.readCurrent(f);
    check("retained-wrap-positive", wrapped > 0L);
    check("retained-wrap-exact", wrapped == Long.MIN_VALUE + 100_000L - 1_800_000L);
    // Monotonic decrease mirrors retained-mono.
    AllocationCounterOps.setCurrent(f, 1_000_000_000_000L);
    AllocationCounterOps.chargeCurrent(f, 840_000L);
    long o1 = AllocationCounterOps.readCurrent(f);
    AllocationCounterOps.chargeCurrent(f, 960_000L);
    long o2 = AllocationCounterOps.readCurrent(f);
    check("retained-mono-o1", o1 == 1_000_000_000_000L - 840_000L);
    check("retained-mono-o2", o2 == 1_000_000_000_000L - 1_800_000L);
    check("retained-mono-order", o2 < o1 && o1 < 1_000_000_000_000L);
  }

  private static void crossThreadSetVisible() throws InterruptedException {
    Fiber f = fiber();
    Thread writer = new Thread(() -> AllocationCounterOps.setCurrent(f, 0x123456789abcdef0L));
    writer.start();
    writer.join(30_000L);
    check("set-join", !writer.isAlive());
    // Join-ordered read observes the release store (acquire load).
    check("set-cross-thread", AllocationCounterOps.readCurrent(f) == 0x123456789abcdef0L);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("no modes: runs all legs");
    }
    initialAndReplace();
    chargeSubtractsAndWraps();
    otherThread();
    refusals();
    concurrentCharges();
    crossThreadSetVisible();
    retainedObservations();
    System.out.println("ok AllocationCounterCheck " + checks);
  }
}
