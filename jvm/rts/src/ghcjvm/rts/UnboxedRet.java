// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 23: pure-{@code <init>} immutable return carriers for multi-result
 * {@code $unboxed} sibling workers.
 *
 * <p>A worker returning an unboxed tuple {@code (# a, b, ... #)} cannot use
 * the single-lane raw convention ({@code long} / {@code Object}) of {@code
 * $pure} / {@code $pureRec}, and the universal polymorphic {@code Code.run} /
 * {@code $direct} return ABI stays untouched (the ISO-01 lesson: changing the
 * mixed-caller return status regresses C2 through bytecode bloat). Instead
 * each eligible worker gets a dedicated static {@code b<N>$unboxed} sibling
 * entrypoint returning one of these small immutable carriers, called only by
 * statically-known intra-module and {@code ImportBootstrap} cross-module case
 * callers.
 *
 * <p>Every carrier is {@code 100%-pure-<init>}: the constructor performs only
 * the field stores ({@code this.f = f;}), with zero static counters, zero
 * fences, and zero registration side effects. HotSpot C2 Escape Analysis
 * ({@code -XX:+DoEscapeAnalysis}) and Graal Partial Escape Analysis
 * scalar-replace a fresh carrier across inlined {@code $unboxed} calls
 * directly into CPU registers: 0 heap bytes in steady state, zero nested-call
 * clobber (each call owns its carrier, unlike mutable {@code Capability}
 * scratch), and zero stale GC roots on the RTS (no {@code retR*} lane can
 * retain a dead reference, INV-HEAP-002 exact by construction).
 *
 * <p>The single {@link #BOUNCE} sentinel is the bounce convention: a worker
 * that exhausts its depth budget, fuel quantum, or guard channel (or whose
 * nested worker already bounced) returns {@code BOUNCE} instead of a carrier,
 * and the root call site runs the normal explicit-stack path. A {@code null}
 * carrier never occurs on a correct path; callers compare against {@code
 * BOUNCE} with reference equality.
 *
 * <p>Admitted lane shapes (Wave 23 v1): at most 4 scalar lanes ({@code long}
 * word lanes incl. 64-bit opaques, {@code double} float lanes) and at most 2
 * reference lanes, restricted to the eight shapes below. Anything else keeps
 * the eager {@code Fiber.w[]}/{@code r[]} path (fail-closed admission in
 * {@code PureWorkerLowering}).
 */
public class UnboxedRet {
  /**
   * Bounce convention: a worker that exhausts its depth budget, fuel
   * quantum, or guard channel (or whose nested worker already bounced)
   * returns {@code null} instead of a carrier, and every caller unwinds to
   * its own bounce path at once (the root call site runs the normal
   * explicit-stack path). {@code null} is verifier-clean for every carrier
   * return type (a base-class sentinel could not be returned as a specific
   * {@code Ret*}), costs one {@code ifnonnull} at each check, and can never
   * escape: every check sits directly on the producing invoke, so a missed
   * check fails loud with a {@code NullPointerException}, never silently.
   */
  private UnboxedRet() {}

  /** Two word lanes {@code (# Int#, Int# #)}, {@code (# Word#, Word# #)}. */
  public static final class RetWW extends UnboxedRet {
    public final long w0;
    public final long w1;

    public RetWW(long w0, long w1) {
      this.w0 = w0;
      this.w1 = w1;
    }
  }

  /** Three word lanes {@code (# Word#, Word#, Word# #)}. */
  public static final class RetWWW extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final long w2;

    public RetWWW(long w0, long w1, long w2) {
      this.w0 = w0;
      this.w1 = w1;
      this.w2 = w2;
    }
  }

  /** Four word lanes (wide carry/state tuples). */
  public static final class RetWWWW extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final long w2;
    public final long w3;

    public RetWWWW(long w0, long w1, long w2, long w3) {
      this.w0 = w0;
      this.w1 = w1;
      this.w2 = w2;
      this.w3 = w3;
    }
  }

  /** One word plus one double lane (float pair workers). */
  public static final class RetWD extends UnboxedRet {
    public final long w0;
    public final double d0;

    public RetWD(long w0, double d0) {
      this.w0 = w0;
      this.d0 = d0;
    }
  }

  /** Two double lanes {@code (# Double#, Double# #)}. */
  public static final class RetDD extends UnboxedRet {
    public final double d0;
    public final double d1;

    public RetDD(double d0, double d1) {
      this.d0 = d0;
      this.d1 = d1;
    }
  }

  /** One word plus one reference lane {@code (# Int#, a #)}. */
  public static final class RetWR extends UnboxedRet {
    public final long w0;
    public final Object r0;

    public RetWR(long w0, Object r0) {
      this.w0 = w0;
      this.r0 = r0;
    }
  }

  /** Two words plus one reference lane (state+value+carry workers). */
  public static final class RetW2R1 extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final Object r0;

    public RetW2R1(long w0, long w1, Object r0) {
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
    }
  }

  /** Two reference lanes (boxed pair workers). */
  public static final class RetRR extends UnboxedRet {
    public final Object r0;
    public final Object r1;

    public RetRR(Object r0, Object r1) {
      this.r0 = r0;
      this.r1 = r1;
    }
  }

  /**
   * Build the carrier for a completed eager call from the register banks:
   * word lanes from {@code f.w[0..n)}, reference lanes via {@link
   * Fiber#takeR} (which clears the slot, so no stale root survives the
   * transfer). Used by the {@code ImportBootstrap} cold path when the target
   * exposes no compiled {@code $unboxed} entry. Only the eight admitted
   * shapes construct; anything else refuses fail-closed.
   *
   * @param f the fiber holding the eager result lanes
   * @param words number of word lanes (0, 1, 2, 3, or 4 per the shape table)
   * @param refs number of reference lanes (0, 1, or 2 per the shape table)
   * @param doubles how many of the leading word lanes are {@code double} lanes
   *     (0, except 1 for {@code (word, double)} and 2 for {@code (double,
   *     double)}); double lanes ride the word bank as raw bits
   */
  public static UnboxedRet fromBanks(Fiber f, int words, int refs, int doubles) {
    if (words == 2 && refs == 0 && doubles == 0) {
      return new RetWW(f.w[0], f.w[1]);
    }
    if (words == 3 && refs == 0 && doubles == 0) {
      return new RetWWW(f.w[0], f.w[1], f.w[2]);
    }
    if (words == 4 && refs == 0 && doubles == 0) {
      return new RetWWWW(f.w[0], f.w[1], f.w[2], f.w[3]);
    }
    if (words == 2 && refs == 0 && doubles == 1) {
      return new RetWD(f.w[0], Double.longBitsToDouble(f.w[1]));
    }
    if (words == 2 && refs == 0 && doubles == 2) {
      return new RetDD(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]));
    }
    if (words == 1 && refs == 1 && doubles == 0) {
      return new RetWR(f.w[0], f.takeR(0));
    }
    if (words == 2 && refs == 1 && doubles == 0) {
      return new RetW2R1(f.w[0], f.w[1], f.takeR(0));
    }
    if (words == 0 && refs == 2) {
      return new RetRR(f.takeR(0), f.takeR(1));
    }
    throw new LinkageError(
        "REFUSED: UnboxedRet has no carrier for " + words + " words, " + refs + " refs, "
            + doubles + " doubles");
  }
}
