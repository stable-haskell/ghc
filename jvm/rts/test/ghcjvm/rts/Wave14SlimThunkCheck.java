// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.util.List;

/**
 * W14-1 slim-Thunk regression check (ADR 0013 amendment; W14-4 24B): the
 * sealed single-slot hierarchy stays within its allocation budget, and
 * the multiplexed {@code stateOrPayload} machine preserves the waiter,
 * revert, re-claim, clearing, and collision-carrier behavior.
 *
 * <p>Size legs measure allocated bytes per instance via
 * {@link ThreadMXBean#getThreadAllocatedBytes} and assert the exact
 * {@code -XX:+UseCompactObjectHeaders} budgets: 24 B for base/CAF/
 * {@code R1}/{@code N}, 32 B for {@code R2}/{@code W1}/{@code W1R1} (any
 * added field spills to the next 8 B row and fails). Run this check with
 * {@code -XX:+UseCompactObjectHeaders}; under default headers the same
 * objects measure 32 B. Functional legs cover contended waiter wakeup,
 * L4 revert, ApStack re-claim plus D-180 restore, captured-environment
 * clearing on final publish (and its deliberate absence on ApStack
 * publish), BoxedPayload round-trips for collision values, and
 * recursive-let knot-tying through the base {@code setEnv*} family
 * (thin and general payloads, plus L4-revert preservation).
 */
public final class Wave14SlimThunkCheck {
  private Wave14SlimThunkCheck() {}

  private static int fails;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok slim." + name);
    } else {
      System.out.println("FAIL slim." + name + ": " + detail);
      fails++;
    }
  }

  public static void main(String[] args) {
    sizeLegs();
    waiterWakeupLeg();
    revertLeg();
    apStackReclaimLeg();
    clearingLeg();
    collisionLeg();
    knotTyingLeg();
    if (fails != 0) {
      System.err.println("slim-thunk: " + fails + " failure(s)");
      System.exit(1);
    }
    System.out.println("slim-thunk cases passed");
  }

  private static Info thunkInfo() {
    return Info.thunk(
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            f.r[0] = null;
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return null;
          }
        },
        0,
        "w14slim");
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  // ------------------------------------------------------------------
  // Allocation budgets (W14-4). Exact under -XX:+UseCompactObjectHeaders
  // (8B header, 8B rows): base/CAF/R1/N are one header + 4 slots + the CAF
  // bit = 21B -> 24B; R2/W1/W1R1 add one more slot = 25/29B -> 32B. The
  // pre-W14-1 64B objects exceed every one.
  // ------------------------------------------------------------------

  private interface ThunkMaker {
    Thunk make(Info info);
  }

  private static long bytesPerInstance(ThunkMaker maker, Info info, int n) {
    com.sun.management.ThreadMXBean mx =
        (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
    if (!mx.isThreadAllocatedMemorySupported()) {
      throw new IllegalStateException("thread allocation accounting unsupported");
    }
    if (!mx.isThreadAllocatedMemoryEnabled()) {
      mx.setThreadAllocatedMemoryEnabled(true);
    }
    // Warmup: compile the loop and settle the TLAB before measuring.
    Object[] warm = new Object[n];
    for (int i = 0; i < n; i++) {
      warm[i] = maker.make(info);
    }
    int live = 0;
    for (int i = 0; i < n; i++) {
      if (warm[i] != null) {
        live++;
      }
    }
    if (live != n) {
      throw new IllegalStateException("warmup lost instances");
    }
    Object[] hold = new Object[n];
    long before = mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
    for (int i = 0; i < n; i++) {
      hold[i] = maker.make(info);
    }
    long after = mx.getThreadAllocatedBytes(Thread.currentThread().threadId());
    int kept = 0;
    for (int i = 0; i < n; i++) {
      if (hold[i] != null) {
        kept++;
      }
    }
    if (kept != n) {
      throw new IllegalStateException("measurement lost instances");
    }
    return (after - before) / n;
  }

  private static void sizeLegs() {
    Info info = thunkInfo();
    int n = 100_000;
    long base = bytesPerInstance(i -> new Thunk(i), info, n);
    long of0 = bytesPerInstance(Thunk::of0, info, n);
    long r1 = bytesPerInstance(i -> Thunk.ofRef1(i, Boolean.TRUE), info, n);
    long r2 = bytesPerInstance(i -> Thunk.ofRef2(i, Boolean.TRUE, Boolean.FALSE), info, n);
    long w1 = bytesPerInstance(i -> Thunk.ofWord1(i, 7L), info, n);
    long w1r1 = bytesPerInstance(i -> Thunk.ofWord1Ref1(i, 9L, Boolean.TRUE), info, n);
    long nGeneral =
        bytesPerInstance(i -> Thunk.of(i, new long[] {1L, 2L}, new Object[] {Boolean.TRUE}), info, n);
    long nEmpty = bytesPerInstance(i -> new Thunk.N(i, null, null), info, n);
    long caf = bytesPerInstance(Thunk::cafThunk, info, n);
    System.out.println(
        "slim.bytes base="
            + base
            + " of0="
            + of0
            + " r1="
            + r1
            + " r2="
            + r2
            + " w1="
            + w1
            + " w1r1="
            + w1r1
            + " nGeneral="
            + nGeneral
            + " nEmpty="
            + nEmpty
            + " caf="
            + caf);
    check("size.base", base <= 24, "base 0-capture allocated " + base + "B");
    check("size.of0", of0 <= 24, "of0 allocated " + of0 + "B");
    check("size.r1", r1 <= 24, "R1 allocated " + r1 + "B (arrays would add 16B+)");
    check("size.r2", r2 <= 32, "R2 allocated " + r2 + "B");
    check("size.w1", w1 <= 32, "W1 allocated " + w1 + "B");
    check("size.w1r1", w1r1 <= 32, "W1R1 allocated " + w1r1 + "B");
    check("size.n-obj", nEmpty <= 24, "N object allocated " + nEmpty + "B");
    check("size.n-total", nGeneral <= 112, "general shape total " + nGeneral + "B");
    check("size.caf", caf <= 24, "CAF cell allocated " + caf + "B");
  }

  // ------------------------------------------------------------------
  // Functional legs.
  // ------------------------------------------------------------------

  private static void waiterWakeupLeg() {
    Info info = thunkInfo();
    Con value =
        Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {1}, new Object[0]);
    Thunk t = new Thunk(info);
    t.tryClaimForTest();
    Fiber waiter = freshFiber();
    waiter.reserve(0, 1);
    waiter.r[0] = t;
    int st = t.enter(waiter);
    check("wait.park", st == Abi.BLOCK, "enter status " + st);
    t.publish(value);
    check(
        "wait.wake",
        waiter.blockedOn == null && t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value,
        "blockedOn=" + waiter.blockedOn + " state=" + t.stateAcquire());
  }

  private static void revertLeg() {
    Info info = thunkInfo();
    Thunk t = Thunk.ofRef1(info, Boolean.TRUE);
    check("revert.claim", t.tryClaimForTest(), "claim failed");
    check("revert.revert", t.revertOwnerDeathForTest(), "revert failed");
    check("revert.unevaluated", t.stateAcquire() == Thunk.UNEVALUATED, "state " + t.stateAcquire());
    check("revert.env-kept", t.refCount() == 1, "env lost on revert");
    Fiber f = freshFiber();
    check("revert.enter", t.enter(f) == Abi.CONTINUE, "re-enter did not claim");
  }

  private static void apStackReclaimLeg() {
    Info info = thunkInfo();
    ApStack ap = new ApStack(List.of());
    Thunk t = Thunk.ofRef1(info, Boolean.TRUE);
    t.tryClaimForTest();
    t.publishApStack(ap);
    check(
        "apstack.env-cleared",
        t.refCount() == 0 && t.stateAcquire() == Thunk.INDIRECTION,
        "suspension publish must release the env like every publish");
    Fiber f = freshFiber();
    int st = t.enter(f);
    check("apstack.reclaim", st == Abi.CONTINUE && f.next == ap.entry(), "status " + st);
    t.revertBlackhole();
    check(
        "apstack.restore",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == ap,
        "D-180 restore failed");
  }

  private static void clearingLeg() {
    Info info = thunkInfo();
    Thunk r1 = Thunk.ofRef1(info, Boolean.TRUE);
    r1.publish(new Object());
    check(
        "clear.final",
        r1.refCount() == 0 && r1.wordCount() == 0 && r1.refs().length == 0,
        "final publish retained the env");
    Thunk w1r1 = Thunk.ofWord1Ref1(info, 42L, Boolean.FALSE);
    w1r1.publishRaise(new HsException(HsException.USER, RtsExceptions.nonTermination()));
    check(
        "clear.raise",
        w1r1.refCount() == 0 && w1r1.wordCount() == 0,
        "raise publish retained the env");
  }

  private static void collisionLeg() {
    Info info = thunkInfo();
    Fiber carrier = freshFiber();
    Thunk t = Thunk.of0(info);
    t.publish(carrier);
    check(
        "boxed.fiber",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == carrier,
        "Fiber value did not round-trip");
    Fiber f = freshFiber();
    int st = t.enter(f);
    check("boxed.enter", st == Abi.RETURN && f.r[0] == carrier, "status " + st);
    Thunk u = Thunk.of0(info);
    u.publish(null);
    check(
        "boxed.null",
        u.stateAcquire() == Thunk.INDIRECTION && u.payload() == null,
        "null value did not round-trip");
  }

  /**
   * Recursive-let knot-tying through the base {@code setEnv*} family
   * (W14-4): the compiler backend emits {@code new Thunk(info)} plus
   * {@code setEnv*} for recursive groups, so the base slot must load the
   * thin and general payloads onto the registers at claim time — and an
   * L4 owner-death revert must preserve the knot for re-entry (the env
   * lives outside the multiplexed slot; only a final publish clears it).
   */
  private static void knotTyingLeg() {
    Info info = thunkInfo();
    Object payload = new Object();
    // Thin knot payload: no array, loads straight into r[0].
    Thunk thin = new Thunk(info);
    thin.setEnvRef1(payload);
    check(
        "knot.thin-shape",
        thin.refCount() == 1 && thin.wordCount() == 0 && thin.refAt(0) == payload,
        "thin knot shape refCount=" + thin.refCount());
    Fiber f = freshFiber();
    check("knot.thin-claim", thin.enter(f) == Abi.CONTINUE, "thin knot claim failed");
    check("knot.thin-loaded", f.r[0] == payload, "thin knot env did not reach r[0]");
    // General knot payload: Env lanes for words and refs.
    Thunk gen = new Thunk(info);
    gen.setEnv(new long[] {7L, 8L}, new Object[] {payload});
    check(
        "knot.gen-shape",
        gen.refCount() == 1 && gen.wordCount() == 2 && gen.wordAt(0) == 7L
            && gen.wordAt(1) == 8L && gen.refAt(0) == payload,
        "general knot shape words=" + gen.wordCount() + " refs=" + gen.refCount());
    Fiber g = freshFiber();
    check("knot.gen-claim", gen.enter(g) == Abi.CONTINUE, "general knot claim failed");
    check(
        "knot.gen-loaded",
        g.w[0] == 7L && g.w[1] == 8L && g.r[0] == payload,
        "general knot env did not reach the registers");
    // L4 owner-death revert over a knot thunk keeps the env for re-entry.
    Thunk knot = new Thunk(info);
    knot.setEnv(new long[] {9L}, new Object[] {payload});
    check("knot.revert-claim", knot.tryClaimForTest(), "knot claim failed");
    check("knot.revert", knot.revertOwnerDeathForTest(), "knot revert failed");
    check(
        "knot.revert-env-kept",
        knot.stateAcquire() == Thunk.UNEVALUATED && knot.refCount() == 1
            && knot.wordCount() == 1 && knot.wordAt(0) == 9L && knot.refAt(0) == payload,
        "revert lost the knot env");
    Fiber h = freshFiber();
    check("knot.reenter", knot.enter(h) == Abi.CONTINUE, "knot re-entry did not claim");
    check(
        "knot.reenter-loaded",
        h.w[0] == 9L && h.r[0] == payload,
        "re-entered knot env did not reach the registers");
  }

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info entry;

    ConstBody(Con value) {
      this.value = value;
      this.entry = Info.thunk(this, 0, "w14slim-const");
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }
}
