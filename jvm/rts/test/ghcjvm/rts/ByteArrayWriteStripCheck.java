// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Behavioral triad for {@link ByteArrayOps#writeWord8Strip}, the finite
 * guarded counted byte-store strip emitted by the production lowerer.
 *
 * <p>Regression leg: on the base code the method does not exist, so this
 * check fails to compile/link and the generated counted fill loop has no
 * epoch-coalesced strip. Positive legs: full completion with exact
 * euclidean-mod bytes (including a negative seed), one bounded-tail
 * grant debited per element, epoch released after the call, and a span
 * past the chunk cap returning status 3 at the cap. Negative legs:
 * every doubt declines with status 0 before any store or gate (poll
 * word armed, zero or negative divisor, span past the logical length,
 * frozen carrier, unevaluated or non-{@code I#} seed, empty or inverted
 * span, null fiber); a mid-strip post-store grant refusal returns
 * status 2 with the exact next index after the last completed store,
 * and a mid-strip pre-store refusal (direct-force gate closing as fuel
 * drains) returns the distinct status 3 before storing that element.
 *
 * <p>Mode-aware: {@code Thunk.FAST_RUNTIME} (the public launch flags
 * {@code ghcjvm.fastRuntime} / {@code ghcjvm.allowUserFfi}) gates the
 * direct-force prefix, so in default mode the gate is always closed
 * and every scenario must decline with status 0 before any store or
 * gate debit (no test-only toggle is introduced); in fast mode the
 * full strong assertions above apply. The epoch-safety leg runs in
 * both modes: with the raw no-async-throw flag invalidated, the strip
 * must fail closed inside the epoch (decline, untouched) instead of
 * taking the lock-backed pending-async probe there.
 */
public final class ByteArrayWriteStripCheck {
  private ByteArrayWriteStripCheck() {}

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

  private static Object seed(long v) {
    Info info = Info.constructor(
        "GHC.Internal.Types.I#", 1, new byte[] {Abi.REP_WORD});
    return new Con.W1(info, v);
  }

  private static byte expected(long i, long seedWord, long d) {
    // Positive divisors only: the strip's adjust formula is the
    // euclidean mod term there.
    return (byte) Math.floorMod(i + seedWord, d);
  }

  private static boolean bytesMatch(
      ByteArray ba, long lo, long hi, long seedWord, long d) {
    for (long i = lo; i < hi; i++) {
      if (ByteArrayOps.indexWord8(ba, i) != (expected(i, seedWord, d) & 0xFFL)) {
        return false;
      }
    }
    return true;
  }

  // Mirrors Thunk.FAST_RUNTIME exactly (same two public launch flags).
  private static boolean fastMode() {
    return Boolean.getBoolean("ghcjvm.allowUserFfi")
        || Boolean.getBoolean("ghcjvm.fastRuntime");
  }

  private static ByteArray filledN(int n) {
    ByteArray ba = ByteArrayOps.newByteArray(n);
    for (int i = 0; i < n; i++) {
      ByteArrayOps.writeWord8(ba, i, 0xEE);
    }
    return ba;
  }

  private static boolean epochFreeAfter() {
    int slot = ByteArray.enterFastEpoch();
    if (slot < 0) {
      return false;
    }
    ByteArray.exitFastEpoch(slot);
    return true;
  }

  private static void positiveLegs(boolean fast) {
    if (!fast) {
      // Default mode: directForceGateClosed is always true, so every
      // strip declines before any store or gate debit.
      declineLeg("off-pos-full-decline", fiber(64, 100), filledN(32), seed(5), 0, 16, 251);
      declineLeg("off-pos-negative-seed-decline", fiber(64, 100), filledN(32),
          seed(-300), 3, 20, 7);
      ByteArray big = filledN(8192);
      Fiber f3 = fiber(100000, 100000);
      long[] out3 = {-9L};
      long st3 = ByteArrayOps.writeWord8Strip(f3, big, seed(5), 0, 8192, 251, out3);
      check("off-pos-chunk-decline", st3 == 0L && out3[0] == -9L
          && f3.fuel == 100000L && f3.mountedCap.tailBudget == 100000
          && ByteArrayOps.indexWord8(big, 0) == 0xEEL
          && ByteArrayOps.indexWord8(big, 4096) == 0xEEL
          && ByteArrayOps.indexWord8(big, 8191) == 0xEEL
          && epochFreeAfter());
      return;
    }
    ByteArray ba = ByteArrayOps.newByteArray(32);
    for (int i = 0; i < 32; i++) {
      ByteArrayOps.writeWord8(ba, i, 0xEE);
    }
    Fiber f = fiber(64, 100);
    long fuelBefore = f.fuel;
    long[] out = {-1L};
    long st = ByteArrayOps.writeWord8Strip(f, ba, seed(5), 0, 16, 251, out);
    check("pos-full-status1", st == 1L && out[0] == 16L);
    check("pos-full-bytes", bytesMatch(ba, 0, 16, 5, 251));
    check("pos-full-outside-untouched",
        ByteArrayOps.indexWord8(ba, 16) == 0xEEL
            && ByteArrayOps.indexWord8(ba, 31) == 0xEEL);
    check("pos-one-grant-per-element",
        f.fuel == fuelBefore - 16 && f.mountedCap.tailBudget == 100 - 16);
    check("pos-epoch-released", epochFreeAfter());

    ByteArray neg = ByteArrayOps.newByteArray(32);
    Fiber f2 = fiber(64, 100);
    long[] out2 = {-1L};
    long st2 = ByteArrayOps.writeWord8Strip(f2, neg, seed(-300), 3, 20, 7, out2);
    check("pos-negative-seed", st2 == 1L && out2[0] == 20L
        && bytesMatch(neg, 3, 20, -300, 7));

    // Chunk cap: a span past the cap stores exactly one chunk, pays
    // one grant per stored element, and stops at the cap (status 3).
    ByteArray big = ByteArrayOps.newByteArray(8192);
    for (int i = 0; i < 8192; i++) {
      ByteArrayOps.writeWord8(big, i, 0xEE);
    }
    Fiber f3 = fiber(100000, 100000);
    long fuel3 = f3.fuel;
    long[] out3 = {-1L};
    long st3 = ByteArrayOps.writeWord8Strip(f3, big, seed(5), 0, 8192, 251, out3);
    check("pos-chunk-cap-status3", st3 == 3L && out3[0] == 4096L
        && bytesMatch(big, 0, 4096, 5, 251)
        && ByteArrayOps.indexWord8(big, 4096) == 0xEEL
        && f3.fuel == fuel3 - 4096
        && epochFreeAfter());
  }

  private static void midRefusalLeg(boolean fast) {
    if (!fast) {
      declineLeg("off-mid-grant-decline", fiber(64, 2), filled(), seed(5), 0, 16, 251);
      declineLeg("off-mid-prestore-decline", fiber(4, 100), filled(), seed(5), 0, 16, 251);
      check("off-epoch-released", epochFreeAfter());
      return;
    }
    ByteArray ba = ByteArrayOps.newByteArray(16);
    for (int i = 0; i < 16; i++) {
      ByteArrayOps.writeWord8(ba, i, 0xEE);
    }
    Fiber f = fiber(64, 2);
    long[] out = {-1L};
    long st = ByteArrayOps.writeWord8Strip(f, ba, seed(5), 0, 16, 251, out);
    check("neg-mid-grant-refusal-next-index", st == 2L && out[0] == 3L);
    check("neg-mid-grant-refusal-bytes",
        bytesMatch(ba, 0, 3, 5, 251)
            && ByteArrayOps.indexWord8(ba, 3) == 0xEEL
            && ByteArrayOps.indexWord8(ba, 15) == 0xEEL);
    check("neg-mid-grant-refusal-epoch-released", epochFreeAfter());

    // Pre-store refusal distinct from post-store: with fuel 4 the
    // direct-force gate (fuel <= 2) closes before element 2, after two
    // granted stores; status 3 stops before storing element 2.
    ByteArray ba3 = filled();
    Fiber fPre = fiber(4, 100);
    long[] outPre = {-1L};
    long stPre = ByteArrayOps.writeWord8Strip(fPre, ba3, seed(5), 0, 16, 251, outPre);
    check("neg-mid-prestore-refusal-status3", stPre == 3L && outPre[0] == 2L
        && bytesMatch(ba3, 0, 2, 5, 251)
        && ByteArrayOps.indexWord8(ba3, 2) == 0xEEL
        && fPre.fuel == 2L
        && epochFreeAfter());
  }

  private static void declineLeg(String leg, Fiber f, Object baObj, Object seedObj,
      long lo, long hi, long d) {
    long fuelBefore = f == null ? 0L : f.fuel;
    long[] out = {-9L};
    long st = ByteArrayOps.writeWord8Strip(f, baObj, seedObj, lo, hi, d, out);
    boolean untouched = true;
    if (baObj instanceof ByteArray ba) {
      for (int i = 0; i < 16 && i < ba.length(); i++) {
        untouched &= ByteArrayOps.indexWord8(ba, i) == 0xEEL;
      }
    }
    check(leg, st == 0L && out[0] == -9L && untouched
        && (f == null || f.fuel == fuelBefore));
  }

  private static ByteArray filled() {
    ByteArray ba = ByteArrayOps.newByteArray(16);
    for (int i = 0; i < 16; i++) {
      ByteArrayOps.writeWord8(ba, i, 0xEE);
    }
    return ba;
  }

  private static void negativeLegs() {
    Fiber poll = fiber(64, 100);
    poll.pollFlags = Fiber.POLL_INBOX_BIT;
    declineLeg("neg-poll-armed", poll, filled(), seed(5), 0, 16, 251);

    declineLeg("neg-zero-divisor", fiber(64, 100), filled(), seed(5), 0, 16, 0);
    declineLeg("neg-negative-divisor", fiber(64, 100), filled(), seed(5), 0, 16, -7);
    declineLeg("neg-span-past-length", fiber(64, 100), filled(), seed(5), 0, 17, 251);
    declineLeg("neg-negative-lo", fiber(64, 100), filled(), seed(5), -1, 16, 251);
    declineLeg("neg-empty-span", fiber(64, 100), filled(), seed(5), 4, 4, 251);
    declineLeg("neg-unevaluated-seed", fiber(64, 100), filled(), new Object(), 0, 16, 251);

    Info charInfo = Info.constructor(
        "GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_WORD});
    declineLeg("neg-char-seed", fiber(64, 100), filled(),
        new Con.W1(charInfo, 5), 0, 16, 251);

    ByteArray frozen = ByteArrayOps.freeze(filled());
    declineLeg("neg-frozen", fiber(64, 100), frozen, seed(5), 0, 16, 251);

    ByteArray ba = filled();
    long[] out = {-9L};
    long st = ByteArrayOps.writeWord8Strip(null, ba, seed(5), 0, 16, 251, out);
    check("neg-null-fiber", st == 0L && out[0] == -9L
        && ByteArrayOps.indexWord8(ba, 0) == 0xEEL);
  }

  // Epoch safety: with the raw no-async-throw flag invalidated, the
  // lock-backed pending-async probe would be owed inside the epoch;
  // the strip must instead fail closed (decline, untouched) and the
  // eager body owns the exact delivery outside the epoch.
  private static void epochSafetyLeg() {
    ByteArray ba = filled();
    Fiber f = fiber(64, 100);
    long[] out = {-9L};
    boolean ok = false;
    try {
      RtsSwitchPoints.invalidateNoAsyncThrow();
      long st = ByteArrayOps.writeWord8Strip(f, ba, seed(5), 0, 16, 251, out);
      ok = st == 0L && out[0] == -9L && f.fuel == 64L
          && f.mountedCap.tailBudget == 100 && epochFreeAfter();
      for (int i = 0; i < 16; i++) {
        ok &= ByteArrayOps.indexWord8(ba, i) == 0xEEL;
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    check("neg-noasync-flag-inside-epoch-decline", ok);
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    boolean fast = fastMode();
    positiveLegs(fast);
    midRefusalLeg(fast);
    negativeLegs();
    epochSafetyLeg();
    if (failures != 0) {
      System.out.println("bytearray-write-strip FAIL " + failures);
      System.exit(1);
    }
    System.out.println("bytearray-write-strip PASS");
  }
}
