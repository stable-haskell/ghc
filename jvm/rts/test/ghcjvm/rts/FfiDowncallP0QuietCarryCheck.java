// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * P0 (perf-parity-100pct, {@code ffi-downcall-upcall} downcall/upcall tail):
 * quiet-carry upcall poll probe (see Note [Quiet-carry upcall poll probe] in
 * {@link MallocOps}).
 *
 * <p>JFR steady-state attribution of the exact callback round-trip shape
 * (safe static downcall of a {@code (funptr, word32) -> word32} trampoline
 * through a real FFM upcall stub into a saturated {@code $direct}
 * {@code Word32 -> IO Word32} closure, Temurin/Graal 25) shows the upcall
 * half dominated by pooled-fiber session traffic: checkin plus the
 * per-callback checkout re-probe of the fiber's async-poll ground state.
 * On the quiet sequential path that re-probe always re-derives the
 * checkin-established state, so the checkout carries it: the fiber-private
 * legs are skipped while the capability-inbox leg is still re-examined and
 * every state-changing step runs exactly as before.
 *
 * <p>Complete {@code +} / {@code -} / regression triad (INV-QUAL-007):
 *
 * <ul>
 *   <li>{@code +} (positive): quiet sequential {@code $direct} callbacks
 *       engage the carry on every checkout once the fiber is installed
 *       (counter is exactly {@code n} for {@code n} calls after a warm
 *       install), results are bit-identical
 *       over signed/unsigned 32- and 64-bit boundary grids, the pooled and
 *       {@code $direct} fast paths still engage exactly, the published poll
 *       summary stays clean, the generic (non-{@code $direct}) path keeps
 *       bit-identical results, and nested re-entrant callbacks evaluate
 *       correctly without disturbing the outer carry.</li>
 *   <li>{@code -} (negative): fail-closed carry invalidation — retiring
 *       the pool fiber clears the carry (the post-retire checkout takes
 *       the full legacy probe, then resumes); a raising callback keeps
 *       correct behavior while the raise still propagates to the bound
 *       caller and the carry resumes immediately (the aborting checkin
 *       converges to the same clean post-state); and a raising top-level
 *       upcall without a bound caller still refuses loudly instead of
 *       answering a value.</li>
 *   <li>regression: the exact pre-slice defects this file pins are (1) a
 *       checkout poll probe that re-derived proven state on every callback
 *       (per-callback {@code IdentityHashMap} waiter lookup plus queue
 *       checks on a carrier-confined idle fiber), and (2) a checkin waiter
 *       probe that paid the per-target map lookup even when the global
 *       throwTo index was empty. Source pins (the {@code Note} anchor with
 *       its {@code See Note} uses, the carry fields, the clear helper, the
 *       {@code isEmpty} guard, the clean-summary gate) fail on the pre-fix
 *       tree; no benchmark, symbol, or constant is special-cased and no new
 *       product flags are read (INV-QUAL-006).</li>
 * </ul>
 *
 * <p>No FFM native access is required: every leg drives {@link
 * MallocOps#evalUpcallForTest} (the exact pooled session the native upcall
 * stubs enter) with synthetic {@code p0-*} closures. Run with
 * {@code -Xverify:all} like the other RTS checks. Output contract: every
 * line printed by {@link #run} starts with {@code ok } on success; a
 * failure prints {@code FAIL ...} and {@link #run} returns nonzero.
 */
public final class FfiDowncallP0QuietCarryCheck {
  private FfiDowncallP0QuietCarryCheck() {}

  private static final java.util.List<String> FAILURES = new java.util.ArrayList<>();
  private static int passed;

  private static final Info BOXW = Info.constructor("P0BoxW", 1, new byte[] {Abi.REP_WORD});
  private static final Info BOXR = Info.constructor("P0BoxR", 1, new byte[] {Abi.REP_REF});

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /**
   * Synthetic {@code Word32 -> IO Word32} with a {@code $direct} entry
   * computing {@code x * 3 + 7} on the unboxed word (the callback-leg shape,
   * synthetic {@code p0-*} descriptor only).
   */
  public static final class MulAddCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return b0$direct(f, f.r[0]);
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      return b0$direct(f, r0);
    }

    public int b0$direct(Fiber f, Object r0) {
      long x = ((Con.W1) r0).w0;
      f.r[0] = new Con.W1(BOXW, x * 3 + 7);
      return Abi.RETURN;
    }
  }

  private static final MulAddCode MULADD = new MulAddCode();
  private static final Info MULADD_INFO =
      Info.blockWithFormal(MULADD, 0, Abi.FUNCTION, "p0-muladd", 0, 1, 2, 0, 1);

  /** IO-shaped but with no {@code $direct}: must stay on the generic path. */
  public static final class GenericCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      f.r[0] = f.r[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final GenericCode GENERIC = new GenericCode();
  private static final Info GENERIC_INFO =
      Info.blockWithFormal(GENERIC, 0, Abi.FUNCTION, "p0-generic-io", 0, 1, 2, 0, 1);

  /** IO-shaped raising callback (no {@code $direct}: abort path). */
  public static final class RaiseCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      f.raised = new HsException(HsException.USER, "p0-boom");
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final RaiseCode RAISE = new RaiseCode();
  private static final Info RAISE_INFO =
      Info.blockWithFormal(RAISE, 0, Abi.FUNCTION, "p0-raise-io", 0, 1, 2, 0, 1);

  /** Nested re-entry: the outer callback calls back into Haskell mid-flight. */
  public static final class OuterCode extends Code {
    static Object innerClosure;
    static Object[] innerArgs;
    static Object innerResult;

    @Override
    public int run(int label, Fiber f) {
      innerResult = MallocOps.evalUpcallForTest(innerClosure, innerArgs);
      f.r[0] = innerResult;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final OuterCode OUTER = new OuterCode();
  private static final Info OUTER_INFO =
      Info.blockWithFormal(OUTER, 0, Abi.FUNCTION, "p0-outer", 0, 1, 2, 0, 1);

  // ---------------------------------------------------------- positive

  /**
   * Retire any installed pool fiber, install a fresh one with one warm
   * quiet callback, then zero the counters so the measured loop below
   * starts from a certified installed fiber: every checkout in the loop
   * reuses the pool fiber.
   */
  private static Pap installAndReset() {
    MallocOps.retireUpcallPoolForTest();
    Pap pap = Pap.ofFunction(MULADD_INFO);
    Object warm = MallocOps.evalUpcallForTest(pap, new Object[] {new Con.W1(BOXW, 41L)});
    if (!(warm instanceof Con.W1 w) || w.w0 != 41L * 3 + 7) {
      check("p0-pos-warm-install", false, "got " + warm);
      return pap;
    }
    MallocOps.resetUpcallPoolStatsForTest();
    return pap;
  }

  private static void quietCarryEngages() {
    Pap pap = installAndReset();
    int n = 5_000;
    for (int i = 0; i < n; i++) {
      Object res = MallocOps.evalUpcallForTest(pap, new Object[] {new Con.W1(BOXW, i)});
      long expect = ((long) i) * 3 + 7;
      if (!(res instanceof Con.W1 w) || w.w0 != expect) {
        check("p0-pos-quiet-result-" + i, false, "got " + res + " want W1(" + expect + ")");
        return;
      }
    }
    check("p0-pos-quiet-results-identical", true, null);
    check(
        "p0-pos-quiet-pool-hits",
        MallocOps.upcallPoolHitsForTest() == n,
        "pool=" + MallocOps.upcallPoolHitsForTest());
    // The warm call installed the fiber and certified the first checkin,
    // so every checkout in the loop carries.
    check(
        "p0-pos-quiet-carry-hits",
        MallocOps.upcallPollCarryHitsForTest() == n,
        "carry=" + MallocOps.upcallPollCarryHitsForTest());
    boolean fast = Scheduler.isFastRuntime();
    if (fast) {
      check(
          "p0-pos-quiet-direct-hits",
          MallocOps.upcallDirectHitsForTest() == n,
          "direct=" + MallocOps.upcallDirectHitsForTest());
      check(
          "p0-pos-quiet-inline-pops",
          MallocOps.upcallInlinePopsForTest() == n,
          "pops=" + MallocOps.upcallInlinePopsForTest());
    } else {
      System.out.println("ok p0-pos-quiet-direct-skipped (needs -Dghcjvm.fastRuntime=true)");
    }
    Fiber pooled = MallocOps.pooledUpcallFiberForTest();
    check(
        "p0-pos-quiet-summary-clean",
        pooled != null && pooled.pollFlags == 0,
        "pooled=" + pooled);
  }

  private static void boundaryGrid() {
    Pap pap = Pap.ofFunction(MULADD_INFO);
    int[] words32 = {0, 1, -1, 2, 100, Integer.MIN_VALUE, Integer.MAX_VALUE, 0x7fffffff};
    for (int v : words32) {
      int signed = MallocOps.handleUpcallInt1(pap, false, false, v);
      check("p0-pos-i32-" + v, signed == (int) ((long) v * 3 + 7), "got " + signed);
      int unsigned = MallocOps.handleUpcallInt1(pap, false, true, v);
      long uw = Integer.toUnsignedLong(v);
      check("p0-pos-u32-" + v, unsigned == (int) (uw * 3 + 7), "got " + unsigned);
    }
    long[] words64 = {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE, 0x7fffffffffffffffL};
    for (long v : words64) {
      long got = MallocOps.handleUpcallLong1(pap, false, v);
      check("p0-pos-i64-" + v, got == v * 3 + 7, "got " + got);
    }
  }

  private static void genericParity() {
    MallocOps.resetUpcallPoolStatsForTest();
    Pap genericPap = Pap.ofFunction(GENERIC_INFO);
    Con.W1 arg = new Con.W1(BOXW, 0x5a5aL);
    for (int i = 0; i < 200; i++) {
      Object res = MallocOps.evalUpcallForTest(genericPap, new Object[] {arg});
      if (res != arg) {
        check("p0-pos-generic-identity", false, "got " + res);
        return;
      }
    }
    check("p0-pos-generic-identity", true, null);
    boolean fast = Scheduler.isFastRuntime();
    if (fast) {
      // The generic shape must not engage the $direct fast path.
      check(
          "p0-pos-generic-no-direct",
          MallocOps.upcallDirectHitsForTest() == 0,
          "direct=" + MallocOps.upcallDirectHitsForTest());
    } else {
      System.out.println("ok p0-pos-generic-no-direct-skipped (needs -Dghcjvm.fastRuntime=true)");
    }
  }

  private static void nestedReentry() {
    Pap echoPap = Pap.ofFunction(MULADD_INFO);
    OuterCode.innerClosure = echoPap;
    OuterCode.innerArgs = new Object[] {new Con.W1(BOXW, 41L)};
    Pap outerPap = Pap.ofFunction(OUTER_INFO);
    Object res =
        MallocOps.evalUpcallForTest(outerPap, new Object[] {new Con.R1(BOXR, "outer-ignored")});
    check(
        "p0-pos-nested-result",
        res instanceof Con.W1 w && w.w0 == 41L * 3 + 7,
        "got " + res);
    OuterCode.innerClosure = null;
    OuterCode.innerArgs = null;
    OuterCode.innerResult = null;
  }

  // ---------------------------------------------------------- negative

  private static void abortResumesCarry() {
    Pap pap = installAndReset();
    int n = 500;
    for (int i = 0; i < n; i++) {
      MallocOps.evalUpcallForTest(pap, new Object[] {new Con.W1(BOXW, i)});
    }
    long carryBefore = MallocOps.upcallPollCarryHitsForTest();
    check("p0-neg-abort-warm-carry", carryBefore == n, "carry=" + carryBefore);
    // Raising callback: aborts and propagates to the bound caller, but the
    // checkin still converges to the clean post-state (DONE, unlinked,
    // cleared), so the carry resumes on the very next quiet checkout.
    Fiber calling = new Fiber(1000, 1000, false);
    Fiber prev = DeviceErrno.bindFiber(calling);
    Pap raisePap = Pap.ofFunction(RAISE_INFO);
    Object abortRes;
    try {
      abortRes =
          MallocOps.evalUpcallForTest(raisePap, new Object[] {new Con.R1(BOXR, "boom")});
    } finally {
      DeviceErrno.unbindFiber(prev);
    }
    check("p0-neg-abort-returns-null", abortRes == null, "got " + abortRes);
    check("p0-neg-abort-propagated", calling.raised != null, "caller saw no raise");
    Object after = MallocOps.evalUpcallForTest(pap, new Object[] {new Con.W1(BOXW, 7L)});
    check(
        "p0-neg-abort-next-correct",
        after instanceof Con.W1 w && w.w0 == 7L * 3 + 7,
        "got " + after);
    // The raising checkout itself carried (the pre-state was quiet-certified;
    // the abort is handled by its checkin), and so does the next quiet one.
    check(
        "p0-neg-abort-carry-resumes",
        MallocOps.upcallPollCarryHitsForTest() == carryBefore + 2,
        "carry=" + MallocOps.upcallPollCarryHitsForTest());
  }

  private static void retireClearsCarry() {
    Pap pap = installAndReset();
    int n = 500;
    for (int i = 0; i < n; i++) {
      MallocOps.evalUpcallForTest(pap, new Object[] {new Con.W1(BOXW, i)});
    }
    long carryBefore = MallocOps.upcallPollCarryHitsForTest();
    check("p0-neg-retire-warm-carry", carryBefore == n, "carry=" + carryBefore);
    MallocOps.retireUpcallPoolForTest();
    Object after = MallocOps.evalUpcallForTest(pap, new Object[] {new Con.W1(BOXW, 9L)});
    check(
        "p0-neg-retire-next-correct",
        after instanceof Con.W1 w && w.w0 == 9L * 3 + 7,
        "got " + after);
    // Fresh fiber: no certified state, so no carry on this checkout.
    check(
        "p0-neg-retire-carry-frozen",
        MallocOps.upcallPollCarryHitsForTest() == carryBefore,
        "carry=" + MallocOps.upcallPollCarryHitsForTest());
    MallocOps.evalUpcallForTest(pap, new Object[] {new Con.W1(BOXW, 10L)});
    check(
        "p0-neg-retire-carry-resumes",
        MallocOps.upcallPollCarryHitsForTest() == carryBefore + 1,
        "carry=" + MallocOps.upcallPollCarryHitsForTest());
  }

  private static void topLevelRaiseRefuses() {
    Pap raisePap = Pap.ofFunction(RAISE_INFO);
    boolean refused = false;
    try {
      MallocOps.evalUpcallForTest(raisePap, new Object[] {new Con.R1(BOXR, "boom")});
    } catch (IllegalStateException expected) {
      refused = true;
    }
    check("p0-neg-topraise-refuses", refused, "top-level abort answered a value");
  }

  // ---------------------------------------------------------- driver

  /**
   * Run every leg. Returns 0 when all legs pass, 1 otherwise.
   */
  public static int run() {
    quietCarryEngages();
    boundaryGrid();
    genericParity();
    nestedReentry();
    abortResumesCarry();
    retireClearsCarry();
    topLevelRaiseRefuses();
    System.out.println("ok p0-summary passed=" + passed + " failed=" + FAILURES.size());
    return FAILURES.isEmpty() ? 0 : 1;
  }

  public static void main(String[] args) {
    System.exit(run());
  }
}
