// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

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
 * Residue legs pin the rolling-residue form: divisor {@code 1} and
 * {@code Long.MAX_VALUE}, negative seeds at that divisor, the signed
 * {@code Long.MAX_VALUE -> Long.MIN_VALUE} wrap of {@code i + seed}
 * (exact recompute there; a naive increment diverges), the wrap carried
 * across the chunk cap, the wrap landing exactly on the first element
 * of the next chunk (the second call re-derives the residue at
 * {@code t = Long.MIN_VALUE} instead of rolling the previous chunk's
 * residue forward), an unaligned word-boundary span leaving every
 * neighbouring byte untouched, and a thawed-alias strip visible through
 * the shared storage. Refusals landing after the wrapped store keep the
 * exact next index and grant accounting.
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
 *
 * <p>Race legs: a paired-thread schedule races the direct strip over
 * bytes {@code 0..6} against a neighbour {@code writeInt8} on disjoint
 * byte {@code 7} of the same heap word, under both the restored
 * default single-capability speculation and the fallen-speculation
 * fallback, asserting no lost write on either side and untouched
 * bytes {@code 8..15} after both threads finish each round.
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

  // Rolling-residue legs: exact euclidean residues for divisor 1 and
  // Long.MAX_VALUE, the signed MAX->MIN wrap (where a naive +1 rolling
  // residue diverges), the wrap carried over the chunk cap, an
  // unaligned span preserving every neighbouring byte, and shared
  // storage through a thawed alias. Default mode declines all of them.
  private static void residueLegs(boolean fast) {
    if (!fast) {
      declineLeg("off-residue-divisor1-decline", fiber(64, 100), filled(), seed(5), 0, 16, 1);
      declineLeg("off-residue-wrap-decline", fiber(64, 100), filled(),
          seed(Long.MAX_VALUE - 2L), 0, 16, Long.MAX_VALUE);
      return;
    }
    // Divisor 1: residue is always 0; one grant per element.
    ByteArray one = filled();
    Fiber f1 = fiber(64, 100);
    long[] out1 = {-1L};
    long st1 = ByteArrayOps.writeWord8Strip(f1, one, seed(-300), 2, 14, 1, out1);
    check("pos-divisor1", st1 == 1L && out1[0] == 14L
        && bytesMatch(one, 2, 14, -300, 1)
        && ByteArrayOps.indexWord8(one, 1) == 0xEEL
        && ByteArrayOps.indexWord8(one, 14) == 0xEEL
        && f1.fuel == 52L && f1.mountedCap.tailBudget == 88
        && epochFreeAfter());

    // Divisor Long.MAX_VALUE at positive and negative t.
    ByteArray maxPos = filled();
    long[] outMaxPos = {-1L};
    long stMaxPos = ByteArrayOps.writeWord8Strip(fiber(64, 100), maxPos,
        seed(5), 0, 16, Long.MAX_VALUE, outMaxPos);
    check("pos-max-divisor-positive-seed", stMaxPos == 1L && outMaxPos[0] == 16L
        && bytesMatch(maxPos, 0, 16, 5, Long.MAX_VALUE));

    ByteArray maxNeg = filled();
    long[] outMaxNeg = {-1L};
    long stMaxNeg = ByteArrayOps.writeWord8Strip(fiber(64, 100), maxNeg,
        seed(-3), 0, 16, Long.MAX_VALUE, outMaxNeg);
    check("pos-max-divisor-negative-seed", stMaxNeg == 1L && outMaxNeg[0] == 16L
        && bytesMatch(maxNeg, 0, 16, -3, Long.MAX_VALUE));

    // Signed wrap MAX->MIN of t: exact residue at the wrapped element
    // (divisor 7: 6, where +1 rolling without recompute gives 1).
    ByteArray wrap = filled();
    Fiber fw = fiber(64, 100);
    long[] outW = {-1L};
    long stW = ByteArrayOps.writeWord8Strip(fw, wrap,
        seed(Long.MAX_VALUE - 2L), 0, 16, 7, outW);
    check("pos-signed-wrap-divisor7", stW == 1L && outW[0] == 16L
        && bytesMatch(wrap, 0, 16, Long.MAX_VALUE - 2L, 7)
        && fw.fuel == 48L && fw.mountedCap.tailBudget == 84
        && epochFreeAfter());

    ByteArray wrapMax = filled();
    long[] outWM = {-1L};
    long stWM = ByteArrayOps.writeWord8Strip(fiber(64, 100), wrapMax,
        seed(Long.MAX_VALUE - 2L), 0, 16, Long.MAX_VALUE, outWM);
    check("pos-signed-wrap-max-divisor", stWM == 1L && outWM[0] == 16L
        && bytesMatch(wrapMax, 0, 16, Long.MAX_VALUE - 2L, Long.MAX_VALUE));

    // Wrap early in a span past the chunk cap: status 3 at the cap and
    // the post-wrap rolling tail stays exact through element 4095.
    ByteArray big = filledN(8192);
    Fiber fb = fiber(100000, 100000);
    long[] outB = {-1L};
    long stB = ByteArrayOps.writeWord8Strip(fb, big,
        seed(Long.MAX_VALUE - 2L), 0, 8192, 251, outB);
    check("pos-signed-wrap-chunk-cap", stB == 3L && outB[0] == 4096L
        && bytesMatch(big, 0, 4096, Long.MAX_VALUE - 2L, 251)
        && ByteArrayOps.indexWord8(big, 4096) == 0xEEL
        && fb.fuel == 100000L - 4096L
        && epochFreeAfter());

    // Unaligned span crossing word boundaries: neighbours untouched.
    ByteArray span = filledN(32);
    long[] outS = {-1L};
    long stS = ByteArrayOps.writeWord8Strip(fiber(64, 100), span,
        seed(-300), 5, 13, 251, outS);
    boolean neighbours = true;
    for (int i = 0; i < 32; i++) {
      if ((i < 5 || i >= 13) && ByteArrayOps.indexWord8(span, i) != 0xEEL) {
        neighbours = false;
      }
    }
    check("pos-unaligned-word-boundary", stS == 1L && outS[0] == 13L
        && bytesMatch(span, 5, 13, -300, 251) && neighbours);

    // Thawed alias over frozen storage: strip lands in shared storage.
    ByteArray base = filled();
    ByteArray thawed = ByteArrayOps.thaw(ByteArrayOps.freeze(base));
    long[] outA = {-1L};
    long stA = ByteArrayOps.writeWord8Strip(fiber(64, 100), thawed,
        seed(5), 0, 16, 251, outA);
    check("pos-thawed-alias-shared-storage", stA == 1L && outA[0] == 16L
        && bytesMatch(thawed, 0, 16, 5, 251)
        && bytesMatch(base, 0, 16, 5, 251));
  }

  // Signed wrap exactly at the chunk transition: with
  // seedWord = Long.MAX_VALUE - 4095 and the per-element step of 1 in
  // t = i + seedWord, element 4095 is the last of the first chunk at
  // t = Long.MAX_VALUE and element 4096 opens the next chunk at
  // t = Long.MIN_VALUE. The intra-chunk MAX->MIN recompute branch is
  // never taken across the calls; the second call must re-derive the
  // residue exactly from MIN_VALUE (floorMod(MIN_VALUE, 251) = 91,
  // where rolling the MAX residue forward by one would give 160).
  // Default mode declines both calls before any store or charge.
  private static void chunkTransitionWrapLegs(boolean fast) {
    long seedWord = Long.MAX_VALUE - 4095L;
    if (!fast) {
      ByteArray off = filledN(8200);
      Fiber fo1 = fiber(100000, 100000);
      long[] outOff1 = {-9L};
      long stOff1 = ByteArrayOps.writeWord8Strip(fo1, off, seed(seedWord),
          0, 8200, 251, outOff1);
      Fiber fo2 = fiber(100000, 100000);
      long[] outOff2 = {-9L};
      long stOff2 = ByteArrayOps.writeWord8Strip(fo2, off, seed(seedWord),
          4096, 8200, 251, outOff2);
      check("off-wrap-at-chunk-transition-decline", stOff1 == 0L && outOff1[0] == -9L
          && stOff2 == 0L && outOff2[0] == -9L
          && fo1.fuel == 100000L && fo1.mountedCap.tailBudget == 100000
          && fo2.fuel == 100000L && fo2.mountedCap.tailBudget == 100000
          && ByteArrayOps.indexWord8(off, 0) == 0xEEL
          && ByteArrayOps.indexWord8(off, 4095) == 0xEEL
          && ByteArrayOps.indexWord8(off, 4096) == 0xEEL
          && ByteArrayOps.indexWord8(off, 8199) == 0xEEL
          && epochFreeAfter());
      return;
    }
    // First call: span past the cap stores exactly the first chunk
    // (status 3 at 4096); everything from 4096 on stays untouched and
    // the charges are exactly one grant per stored element.
    ByteArray big = filledN(8200);
    Fiber f = fiber(100000, 100000);
    long[] out1 = {-1L};
    long st1 = ByteArrayOps.writeWord8Strip(f, big, seed(seedWord),
        0, 8200, 251, out1);
    check("pos-wrap-at-chunk-transition-first-cap", st1 == 3L && out1[0] == 4096L
        && bytesMatch(big, 0, 4096, seedWord, 251)
        && ByteArrayOps.indexWord8(big, 4096) == 0xEEL
        && ByteArrayOps.indexWord8(big, 8191) == 0xEEL
        && ByteArrayOps.indexWord8(big, 8199) == 0xEEL
        && f.fuel == 100000L - 4096L && f.mountedCap.tailBudget == 100000 - 4096
        && epochFreeAfter());
    // Second call resumes at the wrapped element: a full chunk that
    // ends exactly at hi completes with status 1 (not the cap status).
    long[] out2 = {-1L};
    long st2 = ByteArrayOps.writeWord8Strip(f, big, seed(seedWord),
        out1[0], 8192, 251, out2);
    check("pos-wrap-at-chunk-transition-second-call", st2 == 1L && out2[0] == 8192L
        && bytesMatch(big, 4096, 8192, seedWord, 251)
        && ByteArrayOps.indexWord8(big, 4096) == 91L
        && ByteArrayOps.indexWord8(big, 8192) == 0xEEL
        && ByteArrayOps.indexWord8(big, 8199) == 0xEEL
        && f.fuel == 100000L - 8192L && f.mountedCap.tailBudget == 100000 - 8192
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

    // Post-store refusal after the wrapped store: budget 3 grants the
    // stores at indices 0..2; index 3 is the MAX->MIN wrapped element
    // (exact residue), then the grant refuses with next index 4.
    ByteArray baW = filled();
    Fiber fW = fiber(64, 3);
    long[] outW = {-1L};
    long stW = ByteArrayOps.writeWord8Strip(fW, baW,
        seed(Long.MAX_VALUE - 2L), 0, 16, 7, outW);
    check("neg-wrap-poststore-refusal", stW == 2L && outW[0] == 4L
        && bytesMatch(baW, 0, 4, Long.MAX_VALUE - 2L, 7)
        && ByteArrayOps.indexWord8(baW, 4) == 0xEEL
        && fW.fuel == 61L && fW.mountedCap.tailBudget == 0
        && epochFreeAfter());

    // Pre-store refusal after the wrapped store: fuel 6 drains to the
    // closed gate (fuel 2) after four granted stores including the
    // wrapped element; status 3 stops before storing index 4.
    ByteArray baP = filled();
    Fiber fP = fiber(6, 100);
    long[] outP = {-1L};
    long stP = ByteArrayOps.writeWord8Strip(fP, baP,
        seed(Long.MAX_VALUE - 2L), 0, 16, 7, outP);
    check("neg-wrap-prestore-refusal-status3", stP == 3L && outP[0] == 4L
        && bytesMatch(baP, 0, 4, Long.MAX_VALUE - 2L, 7)
        && ByteArrayOps.indexWord8(baP, 4) == 0xEEL
        && fP.fuel == 2L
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

  // Paired-thread disjoint-byte race (regression + positive legs).
  // The strip stores bytes 0..6 while the neighbour thread hammers
  // disjoint byte 7 of the same heap word via writeInt8. On the
  // forbidden whole-word words[] RMW lane (2e10f609a, under
  // singleCapWords) the strip's stale whole-word write-back clobbers
  // byte 7 back to the seed byte -- a lost write this schedule exists
  // to catch. The exact-width strip (entry913) and the
  // fallen-speculation fallback both keep every write. In default
  // mode the strip declines (status 0, bytes 0..6 untouched) and only
  // the neighbour write lands. Synchronization is barrier rendezvous
  // only (no sleeps, no time thresholds): startBarrier releases both
  // workers together each round, doneBarrier re-joins them (and this
  // thread) before any image check, and the next startBarrier cannot
  // release until this thread has finished checking. The strip
  // thread owns the only Fiber; the neighbour thread never touches
  // it (no shared Fiber). Workers are daemon threads joined with a
  // bounded join and interrupted on any barrier fault.
  private static final int RACE_ROUNDS = 32;
  private static final int RACE_NEIGHBOUR_WRITES = 256;
  private static final byte RACE_NEIGHBOUR_BYTE = (byte) 0x3C;

  private static void raceLegs(boolean fast) {
    raceSchedule("pos-race-singlecap", fast, false);
    raceSchedule("pos-race-fallback-speculation-fallen", fast, true);
  }

  private static void raceSchedule(String leg, boolean fast, boolean fallback) {
    RtsSwitchPoints.resetForTests();
    boolean speculationLive;
    try {
      if (fallback) {
        // True fallback path: single-capability speculation fallen, so
        // the strip takes the segment lane, not any words[] lane.
        RtsSwitchPoints.invalidateSingleCapability();
        speculationLive = RtsSwitchPoints.isSingleCapabilityAndNoPinOrShrink();
      } else {
        // Default single-cap speculation restored (the regime in which
        // the forbidden whole-word RMW lane was taken).
        speculationLive = RtsSwitchPoints.isSingleCapabilityAndNoPinOrShrink();
      }
    } catch (Throwable t) {
      RtsSwitchPoints.resetForTests();
      check(leg, false);
      return;
    }
    ByteArray ba = filled();
    Fiber stripFiber = fiber(100000, 100000);
    long[] out = {-1L};
    long[] status = {-1L};
    AtomicReference<Throwable> fault = new AtomicReference<>();
    CyclicBarrier startBarrier = new CyclicBarrier(3);
    CyclicBarrier doneBarrier = new CyclicBarrier(3);
    Thread stripper = new Thread(() -> {
      try {
        for (int round = 0; round < RACE_ROUNDS; round++) {
          startBarrier.await(10, TimeUnit.SECONDS);
          status[0] = ByteArrayOps.writeWord8Strip(
              stripFiber, ba, seed(5), 0, 7, 251, out);
          doneBarrier.await(10, TimeUnit.SECONDS);
        }
      } catch (Throwable t) {
        fault.compareAndSet(null, t);
      }
    });
    Thread neighbour = new Thread(() -> {
      try {
        for (int round = 0; round < RACE_ROUNDS; round++) {
          startBarrier.await(10, TimeUnit.SECONDS);
          for (int k = 0; k < RACE_NEIGHBOUR_WRITES; k++) {
            ba.writeInt8(7, RACE_NEIGHBOUR_BYTE);
          }
          doneBarrier.await(10, TimeUnit.SECONDS);
        }
      } catch (Throwable t) {
        fault.compareAndSet(null, t);
      }
    });
    stripper.setDaemon(true);
    neighbour.setDaemon(true);
    boolean ok = speculationLive == !fallback;
    int roundsDone = 0;
    try {
      stripper.start();
      neighbour.start();
      for (int round = 0; round < RACE_ROUNDS; round++) {
        for (int i = 0; i < 16; i++) {
          ByteArrayOps.writeWord8(ba, i, 0xEE);
        }
        startBarrier.await(10, TimeUnit.SECONDS);
        doneBarrier.await(10, TimeUnit.SECONDS);
        roundsDone++;
        boolean roundOk = fault.get() == null
            && ByteArrayOps.indexWord8(ba, 7) == (RACE_NEIGHBOUR_BYTE & 0xFFL);
        if (fast) {
          roundOk &= status[0] == 1L && out[0] == 7L && bytesMatch(ba, 0, 7, 5, 251);
        } else {
          roundOk &= status[0] == 0L && out[0] == -1L;
          for (int i = 0; i < 7; i++) {
            roundOk &= ByteArrayOps.indexWord8(ba, i) == 0xEEL;
          }
        }
        for (int i = 8; i < 16; i++) {
          roundOk &= ByteArrayOps.indexWord8(ba, i) == 0xEEL;
        }
        ok &= roundOk;
      }
    } catch (Throwable t) {
      fault.compareAndSet(null, t);
      ok = false;
    } finally {
      stripper.interrupt();
      neighbour.interrupt();
      try {
        stripper.join(10000);
        neighbour.join(10000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        ok = false;
      }
      RtsSwitchPoints.resetForTests();
    }
    ok &= fault.get() == null && roundsDone == RACE_ROUNDS
        && !stripper.isAlive() && !neighbour.isAlive() && epochFreeAfter();
    check(leg, ok);
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    boolean fast = fastMode();
    positiveLegs(fast);
    residueLegs(fast);
    chunkTransitionWrapLegs(fast);
    midRefusalLeg(fast);
    negativeLegs();
    epochSafetyLeg();
    raceLegs(fast);
    if (failures != 0) {
      System.out.println("bytearray-write-strip FAIL " + failures);
      System.exit(1);
    }
    System.out.println("bytearray-write-strip PASS");
  }
}
