// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Behavioral triad for {@link ByteArray#sumWord8Strip}, the finite
 * guarded read-only Word8 sum strip: packed low-32 unsigned byte sum
 * of the granted prefix, high-32 committed iteration count, {@code 0}
 * declines pristine before any debit.
 *
 * <p>Regression leg: on the base code the method does not exist, so
 * this check fails to compile/link and the eager per-byte body is the
 * only sum path. Positive legs: differential sums against the scalar
 * per-byte oracle over frozen arrays of many lengths (including
 * ragged ends, unaligned/offset spans crossing word boundaries, zero
 * bytes, 128/255 high-bit bytes, a span of exactly the 4096 cap, and
 * an 8192 span committed caller-style over two calls), one
 * fuel/tail-budget debit per committed element, epoch released.
 * Negative legs: every doubt declines with packed {@code 0} and no
 * debit (null fiber/carrier, non-ByteArray carrier, unfrozen carrier,
 * pinned-at-birth carrier, empty/inverted/negative/overflowing span,
 * span past the logical length, and each {@code tailGuardOps} leg
 * armed in turn: fuel, checking, poll word, raised, delivering,
 * alloc-limit, debug stepping, inbox pending, no capability, zero
 * tail budget); a mid-strip refusal returns the exact granted prefix
 * so the caller falls through to the eager body at the first
 * uncommitted byte. Late-invalidation legs: single-capability and
 * no-pin-or-shrink speculation invalidation, a pinned owner, and a
 * shrunk logical length each decline before any debit, and a
 * post-shrink in-bounds span succeeds again once speculation is
 * restored for tests. Alias legs pin that the strip mutates nothing
 * (thawed/owner aliases byte-identical afterwards) while sequential
 * alias writes before the call are observed.
 */
public final class Word8ScanStripCheck {
  private Word8ScanStripCheck() {}

  private static int failures;

  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) {
      failures++;
    }
  }

  private static Fiber fiber(long fuel, int tailBudget) {
    Fiber f = new Fiber(fuel, Abi.DEFAULT_STACK_LIMIT, false);
    Capability cap = new Capability(341);
    cap.tailBudget = tailBudget;
    f.mountedCap = cap;
    return f;
  }

  private static long packed(long sum, long count) {
    return (count << 32) | (sum & 0xFFFFFFFFL);
  }

  private static long scalarSum(ByteArray ba, long lo, long hi) {
    long s = 0L;
    for (long i = lo; i < hi; i++) {
      s += ByteArrayOps.indexWord8(ba, i);
    }
    return s;
  }

  private static boolean epochFreeAfter() {
    int slot = ByteArray.enterFastEpoch();
    if (slot < 0) {
      return false;
    }
    ByteArray.exitFastEpoch(slot);
    return true;
  }

  /** Mutable array filled with {@code (i*37+11) & 0xFF} (includes 0/128/255 lanes). */
  private static ByteArray patternMutable(int n) {
    ByteArray ba = ByteArrayOps.newByteArray(n);
    for (int i = 0; i < n; i++) {
      ByteArrayOps.writeWord8(ba, i, (i * 37 + 11) & 0xFF);
    }
    return ba;
  }

  private static ByteArray allByteMutable(int n, int v) {
    ByteArray ba = ByteArrayOps.newByteArray(n);
    for (int i = 0; i < n; i++) {
      ByteArrayOps.writeWord8(ba, i, v);
    }
    return ba;
  }

  private static boolean bytesUnchanged(ByteArray ba, int n, int[] want) {
    for (int i = 0; i < n; i++) {
      if (ByteArrayOps.indexWord8(ba, i) != want[i]) {
        return false;
      }
    }
    return true;
  }

  private static int[] snapshot(ByteArray ba, int n) {
    int[] out = new int[n];
    for (int i = 0; i < n; i++) {
      out[i] = (int) ByteArrayOps.indexWord8(ba, i);
    }
    return out;
  }

  private static void positiveLegs() {
    // All-255 span: signed-byte trap (255 must sum unsigned) + debits.
    ByteArray f255 = allByteMutable(32, 0xFF).freeze();
    Fiber f = fiber(64, 100);
    long p = ByteArray.sumWord8Strip(f, f255, 0, 16);
    check("pos-all255-packed", p == packed(16L * 255L, 16L));
    check("pos-all255-debits", f.fuel == 48L && f.mountedCap.tailBudget == 84);
    check("pos-all255-epoch-released", epochFreeAfter());
    check("pos-all255-bytes-unchanged",
        ByteArrayOps.indexWord8(f255, 0) == 255L
            && ByteArrayOps.indexWord8(f255, 15) == 255L
            && ByteArrayOps.indexWord8(f255, 16) == 255L);

    // Differential over an unaligned span crossing word boundaries:
    // bytes before lo and after hi in the edge words are non-zero and
    // must not contribute (mask proof in both directions).
    ByteArray pat = patternMutable(64).freeze();
    long want = scalarSum(pat, 3, 61);
    Fiber f2 = fiber(1000, 1000);
    long p2 = ByteArray.sumWord8Strip(f2, pat, 3, 61);
    check("pos-pattern-offset-differential", p2 == packed(want, 58L)
        && f2.fuel == 1000L - 58L && f2.mountedCap.tailBudget == 1000 - 58
        && epochFreeAfter());

    // Ragged end at a nonWordMultiple capacity, and a mid-word span.
    ByteArray ragged = patternMutable(13).freeze();
    check("pos-ragged-full", ByteArray.sumWord8Strip(fiber(64, 100), ragged, 0, 13)
        == packed(scalarSum(ragged, 0, 13), 13L));
    check("pos-ragged-midword", ByteArray.sumWord8Strip(fiber(64, 100), ragged, 5, 13)
        == packed(scalarSum(ragged, 5, 13), 8L));

    // Single byte and exactly-one-word spans.
    check("pos-single-byte", ByteArray.sumWord8Strip(fiber(64, 100), pat, 7, 8)
        == packed(scalarSum(pat, 7, 8), 1L));
    check("pos-one-word", ByteArray.sumWord8Strip(fiber(64, 100), pat, 8, 16)
        == packed(scalarSum(pat, 8, 16), 8L));

    // All-zero span: packed is count-only (distinguishable from decline 0).
    ByteArray zeros = allByteMutable(16, 0).freeze();
    check("pos-zeros-count-only",
        ByteArray.sumWord8Strip(fiber(64, 100), zeros, 0, 16) == packed(0L, 16L));

    // Exactly the cap: 4096 * 255 fits the low word with room to spare.
    ByteArray capExact = allByteMutable(4096, 0xFF).freeze();
    check("pos-cap-exact",
        ByteArray.sumWord8Strip(fiber(100000, 100000), capExact, 0, 4096)
            == packed(4096L * 255L, 4096L) && epochFreeAfter());

    // Past the cap: first call commits exactly one capped chunk; a
    // caller-style second call at the committed index completes the
    // differential total. No third call is needed or made.
    ByteArray big = patternMutable(8192).freeze();
    Fiber fb = fiber(100000, 100000);
    long acc = 0L;
    long idx = 0L;
    long pA = ByteArray.sumWord8Strip(fb, big, idx, 8192);
    acc += pA & 0xFFFFFFFFL;
    idx += pA >>> 32;
    long pB = ByteArray.sumWord8Strip(fb, big, idx, 8192);
    acc += pB & 0xFFFFFFFFL;
    idx += pB >>> 32;
    check("pos-cap-caller-two-call-differential",
        (pA >>> 32) == 4096L && (pB >>> 32) == 4096L && idx == 8192L
            && acc == scalarSum(big, 0, 8192)
            && fb.fuel == 100000L - 8192L && fb.mountedCap.tailBudget == 100000 - 8192
            && epochFreeAfter());

    // Read-only idempotence: a second strip over the same span with a
    // fresh fiber returns the identical packed result.
    check("pos-readonly-idempotent",
        ByteArray.sumWord8Strip(fiber(64, 100), pat, 3, 61) == p2);
  }

  private static void declineLeg(String leg, Fiber f, Object carrier, long lo, long hi) {
    long fuelBefore = f == null ? 0L : f.fuel;
    int budgetBefore = f == null || f.mountedCap == null ? 0 : f.mountedCap.tailBudget;
    long p = ByteArray.sumWord8Strip(f, carrier, lo, hi);
    boolean untouched = f == null
        || (f.fuel == fuelBefore
            && (f.mountedCap == null || f.mountedCap.tailBudget == budgetBefore));
    check(leg, p == 0L && untouched && epochFreeAfter());
  }

  private static ByteArray frozenPat16() {
    return patternMutable(16).freeze();
  }

  private static void gateRefusalLegs() {
    Fiber poll = fiber(64, 100);
    poll.pollFlags = Fiber.POLL_INBOX_BIT;
    declineLeg("neg-poll-armed", poll, frozenPat16(), 0, 16);

    Fiber checking = new Fiber(64, Abi.DEFAULT_STACK_LIMIT, true);
    Capability capC = new Capability(341);
    capC.tailBudget = 100;
    checking.mountedCap = capC;
    declineLeg("neg-checking", checking, frozenPat16(), 0, 16);

    Fiber raised = fiber(64, 100);
    raised.raised = new HsException(HsException.USER, "word8-scan-strip-probe");
    declineLeg("neg-raised", raised, frozenPat16(), 0, 16);

    Fiber delivering = fiber(64, 100);
    delivering.deliveringAsync = true;
    declineLeg("neg-delivering-async", delivering, frozenPat16(), 0, 16);

    Fiber allocLimit = fiber(64, 100);
    allocLimit.allocLimitEnabled = true;
    declineLeg("neg-alloc-limit", allocLimit, frozenPat16(), 0, 16);

    Fiber stepping = fiber(64, 100);
    stepping.debugStepping = true;
    declineLeg("neg-debug-stepping", stepping, frozenPat16(), 0, 16);

    Fiber inbox = fiber(64, 100);
    inbox.mountedCap.inboxPending = true;
    declineLeg("neg-inbox-pending", inbox, frozenPat16(), 0, 16);

    declineLeg("neg-fuel-one", fiber(1, 100), frozenPat16(), 0, 16);
    declineLeg("neg-tail-budget-zero", fiber(64, 0), frozenPat16(), 0, 16);

    Fiber noCap = new Fiber(64, Abi.DEFAULT_STACK_LIMIT, false);
    noCap.mountedCap = null;
    declineLeg("neg-no-capability", noCap, frozenPat16(), 0, 16);
  }

  private static void shapeDeclineLegs() {
    declineLeg("neg-null-fiber", null, frozenPat16(), 0, 16);
    declineLeg("neg-null-carrier", fiber(64, 100), null, 0, 16);
    declineLeg("neg-non-bytearray-carrier", fiber(64, 100), new Object(), 0, 16);
    declineLeg("neg-unfrozen-carrier", fiber(64, 100), patternMutable(16), 0, 16);
    declineLeg("neg-empty-span", fiber(64, 100), frozenPat16(), 4, 4);
    declineLeg("neg-inverted-span", fiber(64, 100), frozenPat16(), 12, 4);
    declineLeg("neg-negative-lo", fiber(64, 100), frozenPat16(), -1, 16);
    declineLeg("neg-span-past-length", fiber(64, 100), frozenPat16(), 0, 17);
    // Signed-overflow adversarial spans: hi-lo must never wrap into a
    // plausible grant; every one declines pristine.
    declineLeg("neg-hi-max-value", fiber(64, 100), frozenPat16(), 0, Long.MAX_VALUE);
    declineLeg("neg-lo-near-max", fiber(64, 100), frozenPat16(),
        Long.MAX_VALUE - 1L, Long.MAX_VALUE);
    declineLeg("neg-lo-min-value", fiber(64, 100), frozenPat16(),
        Long.MIN_VALUE, Long.MIN_VALUE + 16L);
    declineLeg("neg-pinned-at-birth",
        fiber(64, 100), ByteArrayOps.newPinnedByteArray(16).freeze(), 0, 16);
  }

  private static void midRefusalLegs() {
    // Tail budget exhausts after two grants: exact granted prefix.
    ByteArray pat = frozenPat16();
    Fiber fb = fiber(64, 2);
    long p = ByteArray.sumWord8Strip(fb, pat, 0, 16);
    check("neg-mid-tail-budget-prefix", p == packed(scalarSum(pat, 0, 2), 2L)
        && fb.fuel == 62L && fb.mountedCap.tailBudget == 0 && epochFreeAfter());

    // Fuel drains to the fuel>1 leg after three grants.
    Fiber ff = fiber(4, 100);
    long p2 = ByteArray.sumWord8Strip(ff, pat, 0, 16);
    check("neg-mid-fuel-prefix", p2 == packed(scalarSum(pat, 0, 3), 3L)
        && ff.fuel == 1L && ff.mountedCap.tailBudget == 97 && epochFreeAfter());

    // Fuel 2 grants exactly the first element (grant debits to 1).
    Fiber f1 = fiber(2, 100);
    long p3 = ByteArray.sumWord8Strip(f1, pat, 0, 16);
    check("neg-fuel-two-single-grant", p3 == packed(scalarSum(pat, 0, 1), 1L)
        && f1.fuel == 1L && f1.mountedCap.tailBudget == 99 && epochFreeAfter());

    // Mid-word refusal: offset span stops at the same grant count and
    // sums only the granted bytes of the first edge word.
    Fiber fo = fiber(64, 3);
    long p4 = ByteArray.sumWord8Strip(fo, pat, 5, 16);
    check("neg-mid-offset-prefix", p4 == packed(scalarSum(pat, 5, 8), 3L)
        && fo.fuel == 61L && fo.mountedCap.tailBudget == 0 && epochFreeAfter());
  }

  private static void aliasLegs() {
    ByteArray mutable = patternMutable(32);
    int[] before = snapshot(mutable, 32);
    ByteArray frozen = mutable.freeze();
    ByteArray thawed = frozen.thaw();
    Fiber f = fiber(1000, 1000);
    long p = ByteArray.sumWord8Strip(f, frozen, 4, 28);
    check("pos-alias-strip-differential",
        p == packed(scalarSum(frozen, 4, 28), 24L) && epochFreeAfter());
    check("pos-alias-thawed-unchanged", bytesUnchanged(thawed, 32, before));
    check("pos-alias-owner-unchanged", bytesUnchanged(mutable, 32, before));

    // Sequential alias writes are observed by the next strip (shared
    // storage), and the strip itself still mutates nothing.
    ByteArrayOps.writeWord8(thawed, 4, 0xFF);
    ByteArrayOps.writeWord8(mutable, 27, 0xFF);
    int[] afterWrites = snapshot(frozen, 32);
    long p2 = ByteArray.sumWord8Strip(fiber(1000, 1000), frozen, 4, 28);
    check("pos-alias-sequential-writes-observed",
        p2 == packed(scalarSum(frozen, 4, 28), 24L)
            && bytesUnchanged(thawed, 32, afterWrites) && epochFreeAfter());
  }

  private static void lateInvalidationLegs() {
    boolean ok = false;
    try {
      RtsSwitchPoints.invalidateSingleCapability();
      Fiber f = fiber(64, 100);
      long p = ByteArray.sumWord8Strip(f, frozenPat16(), 0, 16);
      ok = p == 0L && f.fuel == 64L && f.mountedCap.tailBudget == 100;
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    check("neg-late-single-capability-invalidation", ok && epochFreeAfter());

    ok = false;
    try {
      RtsSwitchPoints.invalidateNoPinOrShrink();
      Fiber f = fiber(64, 100);
      long p = ByteArray.sumWord8Strip(f, frozenPat16(), 0, 16);
      ok = p == 0L && f.fuel == 64L && f.mountedCap.tailBudget == 100;
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    check("neg-late-no-pin-or-shrink-invalidation", ok && epochFreeAfter());

    // A pinned owner declines pristine (the frozen carrier shares the
    // owner's pin slot). Pin also retires the speculation; the pin
    // revalidation inside the epoch declines even after a test reset.
    ByteArray mutable = patternMutable(16);
    ByteArray frozen = mutable.freeze();
    ok = false;
    try {
      mutable.pin();
      Fiber f = fiber(64, 100);
      long p = ByteArray.sumWord8Strip(f, frozen, 0, 16);
      ok = p == 0L && f.fuel == 64L && f.mountedCap.tailBudget == 100;
      RtsSwitchPoints.resetForTests();
      Fiber f2 = fiber(64, 100);
      long p2 = ByteArray.sumWord8Strip(f2, frozen, 0, 16);
      ok &= p2 == 0L && f2.fuel == 64L && f2.mountedCap.tailBudget == 100;
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    check("neg-pinned-owner-decline", ok && epochFreeAfter());

    // Shrink moves the shared logical length: an over-length span
    // declines, and after a test reset an in-bounds span sums the
    // surviving prefix exactly.
    ByteArray shrinkMutable = patternMutable(32);
    ByteArray shrinkFrozen = shrinkMutable.freeze();
    ok = false;
    try {
      ByteArrayOps.shrink(shrinkMutable, 8);
      Fiber f = fiber(64, 100);
      long p = ByteArray.sumWord8Strip(f, shrinkFrozen, 0, 32);
      ok = p == 0L && f.fuel == 64L && f.mountedCap.tailBudget == 100;
      RtsSwitchPoints.resetForTests();
      Fiber f2 = fiber(64, 100);
      long p2 = ByteArray.sumWord8Strip(f2, shrinkFrozen, 0, 8);
      ok &= p2 == packed(scalarSum(shrinkFrozen, 0, 8), 8L);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    check("neg-shrink-length-decline-then-prefix", ok && epochFreeAfter());
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    positiveLegs();
    gateRefusalLegs();
    shapeDeclineLegs();
    midRefusalLegs();
    aliasLegs();
    lateInvalidationLegs();
    if (failures != 0) {
      System.out.println("word8-scan-strip FAIL " + failures);
      System.exit(1);
    }
    System.out.println("word8-scan-strip PASS");
  }
}
