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
 * <p>The bounce convention is a {@code null} carrier (W308 doc alignment
 * with the sentinel field note below; no {@code BOUNCE} object exists): a
 * worker that exhausts its depth budget, fuel quantum, or guard channel
 * (or whose nested worker already bounced) returns {@code null} instead of
 * a carrier, and the root call site runs the normal explicit-stack path.
 * Callers null-check the producing invoke directly, so a missed check
 * fails loud with a {@code NullPointerException}, never silently.
 *
 * <p>Admitted lane shapes (Wave 23, Track E): at most 4 scalar lanes ({@code long}
 * word lanes incl. 64-bit opaques, {@code double}/{@code float} lanes) and at most 4
 * reference lanes, restricted to the 130 shapes below (the Wave 23
 * fifteen plus the Track E twenty-four: the missing double+reference pairs
 * and the full word/double scalar cube at arities 3-4; plus the Wave 294
 * seven Float# pairs; plus the Wave 296 eighty-four Float#-bearing shapes
 * completing the full {word, double, float} scalar cube at arities 3-4).
 * Anything else keeps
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

  /** One reference plus one word lane {@code (# a, Int# #)}. */
  public static final class RetRW extends UnboxedRet {
    public final Object r0;
    public final long w0;

    public RetRW(Object r0, long w0) {
      this.r0 = r0;
      this.w0 = w0;
    }
  }

  /** Three reference lanes {@code (# a, b, c #)}. */
  public static final class RetRRR extends UnboxedRet {
    public final Object r0;
    public final Object r1;
    public final Object r2;

    public RetRRR(Object r0, Object r1, Object r2) {
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
    }
  }

  /** One double plus one word lane (float pair, double first). */
  public static final class RetDW extends UnboxedRet {
    public final double d0;
    public final long w0;

    public RetDW(double d0, long w0) {
      this.d0 = d0;
      this.w0 = w0;
    }
  }

  /** One reference plus two word lanes {@code (# a, Word#, Word# #)}. */
  public static final class RetRWW extends UnboxedRet {
    public final Object r0;
    public final long w0;
    public final long w1;

    public RetRWW(Object r0, long w0, long w1) {
      this.r0 = r0;
      this.w0 = w0;
      this.w1 = w1;
    }
  }

  /** One word plus two reference lanes {@code (# Word#, a, b #)}. */
  public static final class RetWRR extends UnboxedRet {
    public final long w0;
    public final Object r0;
    public final Object r1;

    public RetWRR(long w0, Object r0, Object r1) {
      this.w0 = w0;
      this.r0 = r0;
      this.r1 = r1;
    }
  }

  /** Two references plus one word lane {@code (# a, b, Word# #)}. */
  public static final class RetRRW extends UnboxedRet {
    public final Object r0;
    public final Object r1;
    public final long w0;

    public RetRRW(Object r0, Object r1, long w0) {
      this.r0 = r0;
      this.r1 = r1;
      this.w0 = w0;
    }
  }

  /** Four reference lanes {@code (# a, b, c, d #)}. */
  public static final class RetRRRR extends UnboxedRet {
    public final Object r0;
    public final Object r1;
    public final Object r2;
    public final Object r3;

    public RetRRRR(Object r0, Object r1, Object r2, Object r3) {
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
      this.r3 = r3;
    }
  }

  /* Track E generalization: the missing double+reference 2-lane pairs and
   * the full word/double scalar cube at arities 3-4. Every class stays a
   * pure carrier (final instance fields only) so C2/Graal scalar-replace
   * them exactly like the Wave 23 fifteen. Field order is per-kind
   * counters in lane order (w, d, r), matching the existing carriers. */

  /** One double plus one reference lane {@code (# Double#, a #)}. */
  public static final class RetDR extends UnboxedRet {
    public final double d0;
    public final Object r0;

    public RetDR(double d0, Object r0) {
      this.d0 = d0;
      this.r0 = r0;
    }
  }

  /** One reference plus one double lane {@code (# a, Double# #)}. */
  public static final class RetRD extends UnboxedRet {
    public final Object r0;
    public final double d0;

    public RetRD(Object r0, double d0) {
      this.r0 = r0;
      this.d0 = d0;
    }
  }

  /** Three double lanes {@code (# Double#, Double#, Double# #)}. */
  public static final class RetDDD extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final double d2;

    public RetDDD(double d0, double d1, double d2) {
      this.d0 = d0;
      this.d1 = d1;
      this.d2 = d2;
    }
  }

  /** Two words plus one double lane, in order. */
  public static final class RetWWD extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final double d0;

    public RetWWD(long w0, long w1, double d0) {
      this.w0 = w0;
      this.w1 = w1;
      this.d0 = d0;
    }
  }

  /** Word, double, word lanes, in order. */
  public static final class RetWDW extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final long w1;

    public RetWDW(long w0, double d0, long w1) {
      this.w0 = w0;
      this.d0 = d0;
      this.w1 = w1;
    }
  }

  /** Double, word, word lanes, in order. */
  public static final class RetDWW extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final long w1;

    public RetDWW(double d0, long w0, long w1) {
      this.d0 = d0;
      this.w0 = w0;
      this.w1 = w1;
    }
  }

  /** Word, double, double lanes, in order. */
  public static final class RetWDD extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final double d1;

    public RetWDD(long w0, double d0, double d1) {
      this.w0 = w0;
      this.d0 = d0;
      this.d1 = d1;
    }
  }

  /** Double, word, double lanes, in order. */
  public static final class RetDWD extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final double d1;

    public RetDWD(double d0, long w0, double d1) {
      this.d0 = d0;
      this.w0 = w0;
      this.d1 = d1;
    }
  }

  /** Double, double, word lanes, in order. */
  public static final class RetDDW extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final long w0;

    public RetDDW(double d0, double d1, long w0) {
      this.d0 = d0;
      this.d1 = d1;
      this.w0 = w0;
    }
  }

  /** Four double lanes (wide float state tuples). */
  public static final class RetDDDD extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final double d2;
    public final double d3;

    public RetDDDD(double d0, double d1, double d2, double d3) {
      this.d0 = d0;
      this.d1 = d1;
      this.d2 = d2;
      this.d3 = d3;
    }
  }

  /** Double plus three word lanes, in order. */
  public static final class RetDWWW extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final long w1;
    public final long w2;

    public RetDWWW(double d0, long w0, long w1, long w2) {
      this.d0 = d0;
      this.w0 = w0;
      this.w1 = w1;
      this.w2 = w2;
    }
  }

  /** Word, double plus two word lanes, in order. */
  public static final class RetWDWW extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final long w1;
    public final long w2;

    public RetWDWW(long w0, double d0, long w1, long w2) {
      this.w0 = w0;
      this.d0 = d0;
      this.w1 = w1;
      this.w2 = w2;
    }
  }

  /** Two words, double, word lanes, in order. */
  public static final class RetWWDW extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final double d0;
    public final long w2;

    public RetWWDW(long w0, long w1, double d0, long w2) {
      this.w0 = w0;
      this.w1 = w1;
      this.d0 = d0;
      this.w2 = w2;
    }
  }

  /** Three words plus one double lane, in order. */
  public static final class RetWWWD extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final long w2;
    public final double d0;

    public RetWWWD(long w0, long w1, long w2, double d0) {
      this.w0 = w0;
      this.w1 = w1;
      this.w2 = w2;
      this.d0 = d0;
    }
  }

  /** Double, double plus two word lanes, in order. */
  public static final class RetDDWW extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final long w0;
    public final long w1;

    public RetDDWW(double d0, double d1, long w0, long w1) {
      this.d0 = d0;
      this.d1 = d1;
      this.w0 = w0;
      this.w1 = w1;
    }
  }

  /** Double, word, double, word lanes, in order. */
  public static final class RetDWDW extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final double d1;
    public final long w1;

    public RetDWDW(double d0, long w0, double d1, long w1) {
      this.d0 = d0;
      this.w0 = w0;
      this.d1 = d1;
      this.w1 = w1;
    }
  }

  /** Double, word plus word, double lanes, in order. */
  public static final class RetDWWD extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final long w1;
    public final double d1;

    public RetDWWD(double d0, long w0, long w1, double d1) {
      this.d0 = d0;
      this.w0 = w0;
      this.w1 = w1;
      this.d1 = d1;
    }
  }

  /** Word, double, double, word lanes, in order. */
  public static final class RetWDDW extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final double d1;
    public final long w1;

    public RetWDDW(long w0, double d0, double d1, long w1) {
      this.w0 = w0;
      this.d0 = d0;
      this.d1 = d1;
      this.w1 = w1;
    }
  }

  /** Word, double, word, double lanes, in order. */
  public static final class RetWDWD extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final long w1;
    public final double d1;

    public RetWDWD(long w0, double d0, long w1, double d1) {
      this.w0 = w0;
      this.d0 = d0;
      this.w1 = w1;
      this.d1 = d1;
    }
  }

  /** Two words plus two double lanes, in order. */
  public static final class RetWWDD extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final double d0;
    public final double d1;

    public RetWWDD(long w0, long w1, double d0, double d1) {
      this.w0 = w0;
      this.w1 = w1;
      this.d0 = d0;
      this.d1 = d1;
    }
  }

  /** Triple double plus word lanes, in order. */
  public static final class RetDDDW extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final double d2;
    public final long w0;

    public RetDDDW(double d0, double d1, double d2, long w0) {
      this.d0 = d0;
      this.d1 = d1;
      this.d2 = d2;
      this.w0 = w0;
    }
  }

  /** Double, double, word, double lanes, in order. */
  public static final class RetDDWD extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final long w0;
    public final double d2;

    public RetDDWD(double d0, double d1, long w0, double d2) {
      this.d0 = d0;
      this.d1 = d1;
      this.w0 = w0;
      this.d2 = d2;
    }
  }

  /** Double, word plus double, double lanes, in order. */
  public static final class RetDWDD extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final double d1;
    public final double d2;

    public RetDWDD(double d0, long w0, double d1, double d2) {
      this.d0 = d0;
      this.w0 = w0;
      this.d1 = d1;
      this.d2 = d2;
    }
  }

  /** Word plus triple double lanes, in order. */
  public static final class RetWDDD extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final double d1;
    public final double d2;

    public RetWDDD(long w0, double d0, double d1, double d2) {
      this.w0 = w0;
      this.d0 = d0;
      this.d1 = d1;
      this.d2 = d2;
    }
  }

  /* Wave 294: the missing Float# lane pairs. Every other scalar rep rides a
   * carrier (word/double/ref at arities 2-4, double+ref pairs above), but
   * Float# had none, so an unboxed-sum alternative carrying a Float#
   * (unboxedsums3 `(# Void | Float# #)`, unboxedsums6 nested sums) could
   * not ride the $unboxed / ImportBootstrap carrier ABI at all. A Float#
   * lane is a native `float` field here (the DOUBLE analogue); on the
   * eager bank it rides f.w as its raw IEEE-754 binary32 bits,
   * zero-extended, exactly like every other word-lane value. Field order
   * is per-kind counters in lane order (w, d, f, r), matching the carriers
   * above. */

  /** One float plus one word lane {@code (# Float#, Word# #)}. */
  public static final class RetFW extends UnboxedRet {
    public final float f0;
    public final long w0;

    public RetFW(float f0, long w0) {
      this.f0 = f0;
      this.w0 = w0;
    }
  }

  /** One word plus one float lane {@code (# Word#, Float# #)}. */
  public static final class RetWF extends UnboxedRet {
    public final long w0;
    public final float f0;

    public RetWF(long w0, float f0) {
      this.w0 = w0;
      this.f0 = f0;
    }
  }

  /** Two float lanes {@code (# Float#, Float# #)}. */
  public static final class RetFF extends UnboxedRet {
    public final float f0;
    public final float f1;

    public RetFF(float f0, float f1) {
      this.f0 = f0;
      this.f1 = f1;
    }
  }

  /** One float plus one reference lane {@code (# Float#, a #)}. */
  public static final class RetFR extends UnboxedRet {
    public final float f0;
    public final Object r0;

    public RetFR(float f0, Object r0) {
      this.f0 = f0;
      this.r0 = r0;
    }
  }

  /** One reference plus one float lane {@code (# a, Float# #)}. */
  public static final class RetRF extends UnboxedRet {
    public final Object r0;
    public final float f0;

    public RetRF(Object r0, float f0) {
      this.r0 = r0;
      this.f0 = f0;
    }
  }

  /** One float plus one double lane {@code (# Float#, Double# #)}. */
  public static final class RetFD extends UnboxedRet {
    public final float f0;
    public final double d0;

    public RetFD(float f0, double d0) {
      this.f0 = f0;
      this.d0 = d0;
    }
  }

  /** One double plus one float lane {@code (# Double#, Float# #)}. */
  public static final class RetDF extends UnboxedRet {
    public final double d0;
    public final float f0;

    public RetDF(double d0, float f0) {
      this.d0 = d0;
      this.f0 = f0;
    }
  }

  /* Wave 296: the Float# completion of the scalar cube. Track E
   * completed every word/double shape at arities 3-4 and Wave 294
   * added the Float# pairs; the shapes below complete the full
   * {word, double, float} cube at arities 3-4 (every shape naming
   * at least one Float# lane), so an unboxed-sum worker returning
   * any flattened scalar lane list over these kinds has an exact
   * carrier. Field order is per-kind counters in lane order
   * (w, d, f), matching the carriers above; a Float# lane reads
   * its raw binary32 bits zero-extended in f.w. */

  /** Lanes in order: long, long, float. */
  public static final class RetWWF extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final float f0;

    public RetWWF(long w0, long w1, float f0) {
      this.w0 = w0;
      this.w1 = w1;
      this.f0 = f0;
    }
  }

  /** Lanes in order: long, double, float. */
  public static final class RetWDF extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final float f0;

    public RetWDF(long w0, double d0, float f0) {
      this.w0 = w0;
      this.d0 = d0;
      this.f0 = f0;
    }
  }

  /** Lanes in order: long, float, long. */
  public static final class RetWFW extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final long w1;

    public RetWFW(long w0, float f0, long w1) {
      this.w0 = w0;
      this.f0 = f0;
      this.w1 = w1;
    }
  }

  /** Lanes in order: long, float, double. */
  public static final class RetWFD extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final double d0;

    public RetWFD(long w0, float f0, double d0) {
      this.w0 = w0;
      this.f0 = f0;
      this.d0 = d0;
    }
  }

  /** Lanes in order: long, float, float. */
  public static final class RetWFF extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final float f1;

    public RetWFF(long w0, float f0, float f1) {
      this.w0 = w0;
      this.f0 = f0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: double, long, float. */
  public static final class RetDWF extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final float f0;

    public RetDWF(double d0, long w0, float f0) {
      this.d0 = d0;
      this.w0 = w0;
      this.f0 = f0;
    }
  }

  /** Lanes in order: double, double, float. */
  public static final class RetDDF extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final float f0;

    public RetDDF(double d0, double d1, float f0) {
      this.d0 = d0;
      this.d1 = d1;
      this.f0 = f0;
    }
  }

  /** Lanes in order: double, float, long. */
  public static final class RetDFW extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final long w0;

    public RetDFW(double d0, float f0, long w0) {
      this.d0 = d0;
      this.f0 = f0;
      this.w0 = w0;
    }
  }

  /** Lanes in order: double, float, double. */
  public static final class RetDFD extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final double d1;

    public RetDFD(double d0, float f0, double d1) {
      this.d0 = d0;
      this.f0 = f0;
      this.d1 = d1;
    }
  }

  /** Lanes in order: double, float, float. */
  public static final class RetDFF extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final float f1;

    public RetDFF(double d0, float f0, float f1) {
      this.d0 = d0;
      this.f0 = f0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: float, long, long. */
  public static final class RetFWW extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final long w1;

    public RetFWW(float f0, long w0, long w1) {
      this.f0 = f0;
      this.w0 = w0;
      this.w1 = w1;
    }
  }

  /** Lanes in order: float, long, double. */
  public static final class RetFWD extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final double d0;

    public RetFWD(float f0, long w0, double d0) {
      this.f0 = f0;
      this.w0 = w0;
      this.d0 = d0;
    }
  }

  /** Lanes in order: float, long, float. */
  public static final class RetFWF extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final float f1;

    public RetFWF(float f0, long w0, float f1) {
      this.f0 = f0;
      this.w0 = w0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: float, double, long. */
  public static final class RetFDW extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final long w0;

    public RetFDW(float f0, double d0, long w0) {
      this.f0 = f0;
      this.d0 = d0;
      this.w0 = w0;
    }
  }

  /** Lanes in order: float, double, double. */
  public static final class RetFDD extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final double d1;

    public RetFDD(float f0, double d0, double d1) {
      this.f0 = f0;
      this.d0 = d0;
      this.d1 = d1;
    }
  }

  /** Lanes in order: float, double, float. */
  public static final class RetFDF extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final float f1;

    public RetFDF(float f0, double d0, float f1) {
      this.f0 = f0;
      this.d0 = d0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: float, float, long. */
  public static final class RetFFW extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final long w0;

    public RetFFW(float f0, float f1, long w0) {
      this.f0 = f0;
      this.f1 = f1;
      this.w0 = w0;
    }
  }

  /** Lanes in order: float, float, double. */
  public static final class RetFFD extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final double d0;

    public RetFFD(float f0, float f1, double d0) {
      this.f0 = f0;
      this.f1 = f1;
      this.d0 = d0;
    }
  }

  /** Lanes in order: float, float, float. */
  public static final class RetFFF extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final float f2;

    public RetFFF(float f0, float f1, float f2) {
      this.f0 = f0;
      this.f1 = f1;
      this.f2 = f2;
    }
  }

  /** Lanes in order: long, long, long, float. */
  public static final class RetWWWF extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final long w2;
    public final float f0;

    public RetWWWF(long w0, long w1, long w2, float f0) {
      this.w0 = w0;
      this.w1 = w1;
      this.w2 = w2;
      this.f0 = f0;
    }
  }

  /** Lanes in order: long, long, double, float. */
  public static final class RetWWDF extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final double d0;
    public final float f0;

    public RetWWDF(long w0, long w1, double d0, float f0) {
      this.w0 = w0;
      this.w1 = w1;
      this.d0 = d0;
      this.f0 = f0;
    }
  }

  /** Lanes in order: long, long, float, long. */
  public static final class RetWWFW extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final float f0;
    public final long w2;

    public RetWWFW(long w0, long w1, float f0, long w2) {
      this.w0 = w0;
      this.w1 = w1;
      this.f0 = f0;
      this.w2 = w2;
    }
  }

  /** Lanes in order: long, long, float, double. */
  public static final class RetWWFD extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final float f0;
    public final double d0;

    public RetWWFD(long w0, long w1, float f0, double d0) {
      this.w0 = w0;
      this.w1 = w1;
      this.f0 = f0;
      this.d0 = d0;
    }
  }

  /** Lanes in order: long, long, float, float. */
  public static final class RetWWFF extends UnboxedRet {
    public final long w0;
    public final long w1;
    public final float f0;
    public final float f1;

    public RetWWFF(long w0, long w1, float f0, float f1) {
      this.w0 = w0;
      this.w1 = w1;
      this.f0 = f0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: long, double, long, float. */
  public static final class RetWDWF extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final long w1;
    public final float f0;

    public RetWDWF(long w0, double d0, long w1, float f0) {
      this.w0 = w0;
      this.d0 = d0;
      this.w1 = w1;
      this.f0 = f0;
    }
  }

  /** Lanes in order: long, double, double, float. */
  public static final class RetWDDF extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final double d1;
    public final float f0;

    public RetWDDF(long w0, double d0, double d1, float f0) {
      this.w0 = w0;
      this.d0 = d0;
      this.d1 = d1;
      this.f0 = f0;
    }
  }

  /** Lanes in order: long, double, float, long. */
  public static final class RetWDFW extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final float f0;
    public final long w1;

    public RetWDFW(long w0, double d0, float f0, long w1) {
      this.w0 = w0;
      this.d0 = d0;
      this.f0 = f0;
      this.w1 = w1;
    }
  }

  /** Lanes in order: long, double, float, double. */
  public static final class RetWDFD extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final float f0;
    public final double d1;

    public RetWDFD(long w0, double d0, float f0, double d1) {
      this.w0 = w0;
      this.d0 = d0;
      this.f0 = f0;
      this.d1 = d1;
    }
  }

  /** Lanes in order: long, double, float, float. */
  public static final class RetWDFF extends UnboxedRet {
    public final long w0;
    public final double d0;
    public final float f0;
    public final float f1;

    public RetWDFF(long w0, double d0, float f0, float f1) {
      this.w0 = w0;
      this.d0 = d0;
      this.f0 = f0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: long, float, long, long. */
  public static final class RetWFWW extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final long w1;
    public final long w2;

    public RetWFWW(long w0, float f0, long w1, long w2) {
      this.w0 = w0;
      this.f0 = f0;
      this.w1 = w1;
      this.w2 = w2;
    }
  }

  /** Lanes in order: long, float, long, double. */
  public static final class RetWFWD extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final long w1;
    public final double d0;

    public RetWFWD(long w0, float f0, long w1, double d0) {
      this.w0 = w0;
      this.f0 = f0;
      this.w1 = w1;
      this.d0 = d0;
    }
  }

  /** Lanes in order: long, float, long, float. */
  public static final class RetWFWF extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final long w1;
    public final float f1;

    public RetWFWF(long w0, float f0, long w1, float f1) {
      this.w0 = w0;
      this.f0 = f0;
      this.w1 = w1;
      this.f1 = f1;
    }
  }

  /** Lanes in order: long, float, double, long. */
  public static final class RetWFDW extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final double d0;
    public final long w1;

    public RetWFDW(long w0, float f0, double d0, long w1) {
      this.w0 = w0;
      this.f0 = f0;
      this.d0 = d0;
      this.w1 = w1;
    }
  }

  /** Lanes in order: long, float, double, double. */
  public static final class RetWFDD extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final double d0;
    public final double d1;

    public RetWFDD(long w0, float f0, double d0, double d1) {
      this.w0 = w0;
      this.f0 = f0;
      this.d0 = d0;
      this.d1 = d1;
    }
  }

  /** Lanes in order: long, float, double, float. */
  public static final class RetWFDF extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final double d0;
    public final float f1;

    public RetWFDF(long w0, float f0, double d0, float f1) {
      this.w0 = w0;
      this.f0 = f0;
      this.d0 = d0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: long, float, float, long. */
  public static final class RetWFFW extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final float f1;
    public final long w1;

    public RetWFFW(long w0, float f0, float f1, long w1) {
      this.w0 = w0;
      this.f0 = f0;
      this.f1 = f1;
      this.w1 = w1;
    }
  }

  /** Lanes in order: long, float, float, double. */
  public static final class RetWFFD extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final float f1;
    public final double d0;

    public RetWFFD(long w0, float f0, float f1, double d0) {
      this.w0 = w0;
      this.f0 = f0;
      this.f1 = f1;
      this.d0 = d0;
    }
  }

  /** Lanes in order: long, float, float, float. */
  public static final class RetWFFF extends UnboxedRet {
    public final long w0;
    public final float f0;
    public final float f1;
    public final float f2;

    public RetWFFF(long w0, float f0, float f1, float f2) {
      this.w0 = w0;
      this.f0 = f0;
      this.f1 = f1;
      this.f2 = f2;
    }
  }

  /** Lanes in order: double, long, long, float. */
  public static final class RetDWWF extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final long w1;
    public final float f0;

    public RetDWWF(double d0, long w0, long w1, float f0) {
      this.d0 = d0;
      this.w0 = w0;
      this.w1 = w1;
      this.f0 = f0;
    }
  }

  /** Lanes in order: double, long, double, float. */
  public static final class RetDWDF extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final double d1;
    public final float f0;

    public RetDWDF(double d0, long w0, double d1, float f0) {
      this.d0 = d0;
      this.w0 = w0;
      this.d1 = d1;
      this.f0 = f0;
    }
  }

  /** Lanes in order: double, long, float, long. */
  public static final class RetDWFW extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final float f0;
    public final long w1;

    public RetDWFW(double d0, long w0, float f0, long w1) {
      this.d0 = d0;
      this.w0 = w0;
      this.f0 = f0;
      this.w1 = w1;
    }
  }

  /** Lanes in order: double, long, float, double. */
  public static final class RetDWFD extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final float f0;
    public final double d1;

    public RetDWFD(double d0, long w0, float f0, double d1) {
      this.d0 = d0;
      this.w0 = w0;
      this.f0 = f0;
      this.d1 = d1;
    }
  }

  /** Lanes in order: double, long, float, float. */
  public static final class RetDWFF extends UnboxedRet {
    public final double d0;
    public final long w0;
    public final float f0;
    public final float f1;

    public RetDWFF(double d0, long w0, float f0, float f1) {
      this.d0 = d0;
      this.w0 = w0;
      this.f0 = f0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: double, double, long, float. */
  public static final class RetDDWF extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final long w0;
    public final float f0;

    public RetDDWF(double d0, double d1, long w0, float f0) {
      this.d0 = d0;
      this.d1 = d1;
      this.w0 = w0;
      this.f0 = f0;
    }
  }

  /** Lanes in order: double, double, double, float. */
  public static final class RetDDDF extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final double d2;
    public final float f0;

    public RetDDDF(double d0, double d1, double d2, float f0) {
      this.d0 = d0;
      this.d1 = d1;
      this.d2 = d2;
      this.f0 = f0;
    }
  }

  /** Lanes in order: double, double, float, long. */
  public static final class RetDDFW extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final float f0;
    public final long w0;

    public RetDDFW(double d0, double d1, float f0, long w0) {
      this.d0 = d0;
      this.d1 = d1;
      this.f0 = f0;
      this.w0 = w0;
    }
  }

  /** Lanes in order: double, double, float, double. */
  public static final class RetDDFD extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final float f0;
    public final double d2;

    public RetDDFD(double d0, double d1, float f0, double d2) {
      this.d0 = d0;
      this.d1 = d1;
      this.f0 = f0;
      this.d2 = d2;
    }
  }

  /** Lanes in order: double, double, float, float. */
  public static final class RetDDFF extends UnboxedRet {
    public final double d0;
    public final double d1;
    public final float f0;
    public final float f1;

    public RetDDFF(double d0, double d1, float f0, float f1) {
      this.d0 = d0;
      this.d1 = d1;
      this.f0 = f0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: double, float, long, long. */
  public static final class RetDFWW extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final long w0;
    public final long w1;

    public RetDFWW(double d0, float f0, long w0, long w1) {
      this.d0 = d0;
      this.f0 = f0;
      this.w0 = w0;
      this.w1 = w1;
    }
  }

  /** Lanes in order: double, float, long, double. */
  public static final class RetDFWD extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final long w0;
    public final double d1;

    public RetDFWD(double d0, float f0, long w0, double d1) {
      this.d0 = d0;
      this.f0 = f0;
      this.w0 = w0;
      this.d1 = d1;
    }
  }

  /** Lanes in order: double, float, long, float. */
  public static final class RetDFWF extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final long w0;
    public final float f1;

    public RetDFWF(double d0, float f0, long w0, float f1) {
      this.d0 = d0;
      this.f0 = f0;
      this.w0 = w0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: double, float, double, long. */
  public static final class RetDFDW extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final double d1;
    public final long w0;

    public RetDFDW(double d0, float f0, double d1, long w0) {
      this.d0 = d0;
      this.f0 = f0;
      this.d1 = d1;
      this.w0 = w0;
    }
  }

  /** Lanes in order: double, float, double, double. */
  public static final class RetDFDD extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final double d1;
    public final double d2;

    public RetDFDD(double d0, float f0, double d1, double d2) {
      this.d0 = d0;
      this.f0 = f0;
      this.d1 = d1;
      this.d2 = d2;
    }
  }

  /** Lanes in order: double, float, double, float. */
  public static final class RetDFDF extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final double d1;
    public final float f1;

    public RetDFDF(double d0, float f0, double d1, float f1) {
      this.d0 = d0;
      this.f0 = f0;
      this.d1 = d1;
      this.f1 = f1;
    }
  }

  /** Lanes in order: double, float, float, long. */
  public static final class RetDFFW extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final float f1;
    public final long w0;

    public RetDFFW(double d0, float f0, float f1, long w0) {
      this.d0 = d0;
      this.f0 = f0;
      this.f1 = f1;
      this.w0 = w0;
    }
  }

  /** Lanes in order: double, float, float, double. */
  public static final class RetDFFD extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final float f1;
    public final double d1;

    public RetDFFD(double d0, float f0, float f1, double d1) {
      this.d0 = d0;
      this.f0 = f0;
      this.f1 = f1;
      this.d1 = d1;
    }
  }

  /** Lanes in order: double, float, float, float. */
  public static final class RetDFFF extends UnboxedRet {
    public final double d0;
    public final float f0;
    public final float f1;
    public final float f2;

    public RetDFFF(double d0, float f0, float f1, float f2) {
      this.d0 = d0;
      this.f0 = f0;
      this.f1 = f1;
      this.f2 = f2;
    }
  }

  /** Lanes in order: float, long, long, long. */
  public static final class RetFWWW extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final long w1;
    public final long w2;

    public RetFWWW(float f0, long w0, long w1, long w2) {
      this.f0 = f0;
      this.w0 = w0;
      this.w1 = w1;
      this.w2 = w2;
    }
  }

  /** Lanes in order: float, long, long, double. */
  public static final class RetFWWD extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final long w1;
    public final double d0;

    public RetFWWD(float f0, long w0, long w1, double d0) {
      this.f0 = f0;
      this.w0 = w0;
      this.w1 = w1;
      this.d0 = d0;
    }
  }

  /** Lanes in order: float, long, long, float. */
  public static final class RetFWWF extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final long w1;
    public final float f1;

    public RetFWWF(float f0, long w0, long w1, float f1) {
      this.f0 = f0;
      this.w0 = w0;
      this.w1 = w1;
      this.f1 = f1;
    }
  }

  /** Lanes in order: float, long, double, long. */
  public static final class RetFWDW extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final double d0;
    public final long w1;

    public RetFWDW(float f0, long w0, double d0, long w1) {
      this.f0 = f0;
      this.w0 = w0;
      this.d0 = d0;
      this.w1 = w1;
    }
  }

  /** Lanes in order: float, long, double, double. */
  public static final class RetFWDD extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final double d0;
    public final double d1;

    public RetFWDD(float f0, long w0, double d0, double d1) {
      this.f0 = f0;
      this.w0 = w0;
      this.d0 = d0;
      this.d1 = d1;
    }
  }

  /** Lanes in order: float, long, double, float. */
  public static final class RetFWDF extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final double d0;
    public final float f1;

    public RetFWDF(float f0, long w0, double d0, float f1) {
      this.f0 = f0;
      this.w0 = w0;
      this.d0 = d0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: float, long, float, long. */
  public static final class RetFWFW extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final float f1;
    public final long w1;

    public RetFWFW(float f0, long w0, float f1, long w1) {
      this.f0 = f0;
      this.w0 = w0;
      this.f1 = f1;
      this.w1 = w1;
    }
  }

  /** Lanes in order: float, long, float, double. */
  public static final class RetFWFD extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final float f1;
    public final double d0;

    public RetFWFD(float f0, long w0, float f1, double d0) {
      this.f0 = f0;
      this.w0 = w0;
      this.f1 = f1;
      this.d0 = d0;
    }
  }

  /** Lanes in order: float, long, float, float. */
  public static final class RetFWFF extends UnboxedRet {
    public final float f0;
    public final long w0;
    public final float f1;
    public final float f2;

    public RetFWFF(float f0, long w0, float f1, float f2) {
      this.f0 = f0;
      this.w0 = w0;
      this.f1 = f1;
      this.f2 = f2;
    }
  }

  /** Lanes in order: float, double, long, long. */
  public static final class RetFDWW extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final long w0;
    public final long w1;

    public RetFDWW(float f0, double d0, long w0, long w1) {
      this.f0 = f0;
      this.d0 = d0;
      this.w0 = w0;
      this.w1 = w1;
    }
  }

  /** Lanes in order: float, double, long, double. */
  public static final class RetFDWD extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final long w0;
    public final double d1;

    public RetFDWD(float f0, double d0, long w0, double d1) {
      this.f0 = f0;
      this.d0 = d0;
      this.w0 = w0;
      this.d1 = d1;
    }
  }

  /** Lanes in order: float, double, long, float. */
  public static final class RetFDWF extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final long w0;
    public final float f1;

    public RetFDWF(float f0, double d0, long w0, float f1) {
      this.f0 = f0;
      this.d0 = d0;
      this.w0 = w0;
      this.f1 = f1;
    }
  }

  /** Lanes in order: float, double, double, long. */
  public static final class RetFDDW extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final double d1;
    public final long w0;

    public RetFDDW(float f0, double d0, double d1, long w0) {
      this.f0 = f0;
      this.d0 = d0;
      this.d1 = d1;
      this.w0 = w0;
    }
  }

  /** Lanes in order: float, double, double, double. */
  public static final class RetFDDD extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final double d1;
    public final double d2;

    public RetFDDD(float f0, double d0, double d1, double d2) {
      this.f0 = f0;
      this.d0 = d0;
      this.d1 = d1;
      this.d2 = d2;
    }
  }

  /** Lanes in order: float, double, double, float. */
  public static final class RetFDDF extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final double d1;
    public final float f1;

    public RetFDDF(float f0, double d0, double d1, float f1) {
      this.f0 = f0;
      this.d0 = d0;
      this.d1 = d1;
      this.f1 = f1;
    }
  }

  /** Lanes in order: float, double, float, long. */
  public static final class RetFDFW extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final float f1;
    public final long w0;

    public RetFDFW(float f0, double d0, float f1, long w0) {
      this.f0 = f0;
      this.d0 = d0;
      this.f1 = f1;
      this.w0 = w0;
    }
  }

  /** Lanes in order: float, double, float, double. */
  public static final class RetFDFD extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final float f1;
    public final double d1;

    public RetFDFD(float f0, double d0, float f1, double d1) {
      this.f0 = f0;
      this.d0 = d0;
      this.f1 = f1;
      this.d1 = d1;
    }
  }

  /** Lanes in order: float, double, float, float. */
  public static final class RetFDFF extends UnboxedRet {
    public final float f0;
    public final double d0;
    public final float f1;
    public final float f2;

    public RetFDFF(float f0, double d0, float f1, float f2) {
      this.f0 = f0;
      this.d0 = d0;
      this.f1 = f1;
      this.f2 = f2;
    }
  }

  /** Lanes in order: float, float, long, long. */
  public static final class RetFFWW extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final long w0;
    public final long w1;

    public RetFFWW(float f0, float f1, long w0, long w1) {
      this.f0 = f0;
      this.f1 = f1;
      this.w0 = w0;
      this.w1 = w1;
    }
  }

  /** Lanes in order: float, float, long, double. */
  public static final class RetFFWD extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final long w0;
    public final double d0;

    public RetFFWD(float f0, float f1, long w0, double d0) {
      this.f0 = f0;
      this.f1 = f1;
      this.w0 = w0;
      this.d0 = d0;
    }
  }

  /** Lanes in order: float, float, long, float. */
  public static final class RetFFWF extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final long w0;
    public final float f2;

    public RetFFWF(float f0, float f1, long w0, float f2) {
      this.f0 = f0;
      this.f1 = f1;
      this.w0 = w0;
      this.f2 = f2;
    }
  }

  /** Lanes in order: float, float, double, long. */
  public static final class RetFFDW extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final double d0;
    public final long w0;

    public RetFFDW(float f0, float f1, double d0, long w0) {
      this.f0 = f0;
      this.f1 = f1;
      this.d0 = d0;
      this.w0 = w0;
    }
  }

  /** Lanes in order: float, float, double, double. */
  public static final class RetFFDD extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final double d0;
    public final double d1;

    public RetFFDD(float f0, float f1, double d0, double d1) {
      this.f0 = f0;
      this.f1 = f1;
      this.d0 = d0;
      this.d1 = d1;
    }
  }

  /** Lanes in order: float, float, double, float. */
  public static final class RetFFDF extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final double d0;
    public final float f2;

    public RetFFDF(float f0, float f1, double d0, float f2) {
      this.f0 = f0;
      this.f1 = f1;
      this.d0 = d0;
      this.f2 = f2;
    }
  }

  /** Lanes in order: float, float, float, long. */
  public static final class RetFFFW extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final float f2;
    public final long w0;

    public RetFFFW(float f0, float f1, float f2, long w0) {
      this.f0 = f0;
      this.f1 = f1;
      this.f2 = f2;
      this.w0 = w0;
    }
  }

  /** Lanes in order: float, float, float, double. */
  public static final class RetFFFD extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final float f2;
    public final double d0;

    public RetFFFD(float f0, float f1, float f2, double d0) {
      this.f0 = f0;
      this.f1 = f1;
      this.f2 = f2;
      this.d0 = d0;
    }
  }

  /** Lanes in order: float, float, float, float. */
  public static final class RetFFFF extends UnboxedRet {
    public final float f0;
    public final float f1;
    public final float f2;
    public final float f3;

    public RetFFFF(float f0, float f1, float f2, float f3) {
      this.f0 = f0;
      this.f1 = f1;
      this.f2 = f2;
      this.f3 = f3;
    }
  }

  /**
   * Build the carrier for a completed eager call from the register banks:
   * word lanes from {@code f.w[0..n)}, reference lanes via {@link
   * Fiber#takeR} (which clears the slot, so no stale root survives the
   * transfer). Used by the {@code ImportBootstrap} cold path when the target
   * exposes no compiled {@code $unboxed} entry. Only the count-unambiguous
   * admitted shapes construct; order-ambiguous count triples keep the
   * fail-closed refusal (the exact-class {@link #fromCarrier} path below
   * serves every admitted shape).
   *
   * @param f the fiber holding the eager result lanes
   * @param words number of word lanes (0, 1, 2, 3, or 4 per the shape table)
   * @param refs number of reference lanes (0, 1, or 2 per the shape table)
   * @param doubles how many of the leading word lanes are {@code double} lanes
   *     (0, except 1 for {@code (word, double)}, 2 for {@code (double,
   *     double)}, 3 for {@code (double, double, double)}, and 4 for four
   *     doubles); double lanes ride the word bank as raw bits
   */
  public static UnboxedRet fromBanks(Fiber f, int words, int refs, int doubles) {
    // B3 (perf-con-info-b3): lane-kind split keeps every entry on this
    // fast path under FreqInlineSize (325 B). The word/double-only arms
    // and the reference-carrying arms are disjoint (every old arm tests
    // refs == 0 or not), so the mapping is identical arm for arm,
    // including the exact refusal message for unadmitted triples.
    if (refs == 0) {
      return fromBanksWord(f, words, doubles);
    }
    return fromBanksRef(f, words, refs, doubles);
  }

  /**
   * B3 word/double-only {@link #fromBanks} arm: reached only when {@code
   * refs == 0}, so the refusal message prints {@code 0 refs} exactly like
   * the old joint entry for the same inputs.
   */
  private static UnboxedRet fromBanksWord(Fiber f, int words, int doubles) {
    if (words == 2 && doubles == 0) {
      return new RetWW(f.w[0], f.w[1]);
    }
    if (words == 3 && doubles == 0) {
      return new RetWWW(f.w[0], f.w[1], f.w[2]);
    }
    if (words == 4 && doubles == 0) {
      return new RetWWWW(f.w[0], f.w[1], f.w[2], f.w[3]);
    }
    if (words == 2 && doubles == 1) {
      return new RetWD(f.w[0], Double.longBitsToDouble(f.w[1]));
    }
    if (words == 2 && doubles == 2) {
      return new RetDD(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]));
    }
    if (words == 3 && doubles == 3) {
      return new RetDDD(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]),
          Double.longBitsToDouble(f.w[2]));
    }
    if (words == 4 && doubles == 4) {
      return new RetDDDD(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]),
          Double.longBitsToDouble(f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    throw refuseNoCarrierWords(words, doubles);
  }

  /**
   * B3 reference-carrying {@link #fromBanks} arm: the count conditions
   * (including the {@code doubles} checks exactly where the old joint
   * entry had them) and the refusal message are unchanged.
   */
  private static UnboxedRet fromBanksRef(Fiber f, int words, int refs, int doubles) {
    if (words == 1 && refs == 1 && doubles == 0) {
      return new RetWR(f.w[0], f.takeR(0));
    }
    if (words == 2 && refs == 1 && doubles == 0) {
      return new RetW2R1(f.w[0], f.w[1], f.takeR(0));
    }
    // Wave 294: the ref-only arms must also refuse a nonzero doubles count
    // instead of silently dropping double lanes the triple claims carried.
    if (words == 0 && refs == 2 && doubles == 0) {
      return new RetRR(f.takeR(0), f.takeR(1));
    }
    if (words == 0 && refs == 3 && doubles == 0) {
      return new RetRRR(f.takeR(0), f.takeR(1), f.takeR(2));
    }
    if (words == 0 && refs == 4 && doubles == 0) {
      return new RetRRRR(f.takeR(0), f.takeR(1), f.takeR(2), f.takeR(3));
    }
    throw refuseNoCarrierTriple(words, refs, doubles);
  }

  /**
   * W23: order-exact carrier construction from the register banks for the
   * full 39-shape table. The triple form above cannot distinguish order
   * variants sharing one triple ({@code WR} vs {@code RW}, {@code WD} vs
   * {@code DW}, {@code WWR} vs {@code RWW}, {@code WRR} vs {@code RRW});
   * this entry switches on the exact carrier class so the {@code
   * ImportBootstrap} cold path stays exact for every admitted shape.
   * Reference lanes transfer via {@link Fiber#takeR} (no stale roots).
   */
  public static UnboxedRet fromCarrier(Class<?> carrier, Fiber f) {
    if (carrier == RetWW.class) {
      return new RetWW(f.w[0], f.w[1]);
    }
    if (carrier == RetWWW.class) {
      return new RetWWW(f.w[0], f.w[1], f.w[2]);
    }
    if (carrier == RetWWWW.class) {
      return new RetWWWW(f.w[0], f.w[1], f.w[2], f.w[3]);
    }
    if (carrier == RetWD.class) {
      return new RetWD(f.w[0], Double.longBitsToDouble(f.w[1]));
    }
    if (carrier == RetDW.class) {
      return new RetDW(Double.longBitsToDouble(f.w[0]), f.w[1]);
    }
    if (carrier == RetDD.class) {
      return new RetDD(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]));
    }
    if (carrier == RetWR.class) {
      return new RetWR(f.w[0], f.takeR(0));
    }
    if (carrier == RetRW.class) {
      Object r0 = f.takeR(0);
      return new RetRW(r0, f.w[0]);
    }
    if (carrier == RetW2R1.class) {
      return new RetW2R1(f.w[0], f.w[1], f.takeR(0));
    }
    if (carrier == RetRWW.class) {
      Object r0 = f.takeR(0);
      return new RetRWW(r0, f.w[0], f.w[1]);
    }
    if (carrier == RetRR.class) {
      return new RetRR(f.takeR(0), f.takeR(1));
    }
    if (carrier == RetRRR.class) {
      return new RetRRR(f.takeR(0), f.takeR(1), f.takeR(2));
    }
    if (carrier == RetRRRR.class) {
      return new RetRRRR(f.takeR(0), f.takeR(1), f.takeR(2), f.takeR(3));
    }
    if (carrier == RetWRR.class) {
      Object r0 = f.takeR(0);
      Object r1 = f.takeR(1);
      return new RetWRR(f.w[0], r0, r1);
    }
    if (carrier == RetRRW.class) {
      Object r0 = f.takeR(0);
      Object r1 = f.takeR(1);
      return new RetRRW(r0, r1, f.w[0]);
    }
    if (carrier == RetDR.class) {
      Object r0 = f.takeR(0);
      return new RetDR(Double.longBitsToDouble(f.w[0]), r0);
    }
    if (carrier == RetRD.class) {
      Object r0 = f.takeR(0);
      return new RetRD(r0, Double.longBitsToDouble(f.w[0]));
    }
    if (carrier == RetDDD.class) {
      return new RetDDD(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]),
          Double.longBitsToDouble(f.w[2]));
    }
    if (carrier == RetWWD.class) {
      return new RetWWD(f.w[0], f.w[1], Double.longBitsToDouble(f.w[2]));
    }
    if (carrier == RetWDW.class) {
      return new RetWDW(f.w[0], Double.longBitsToDouble(f.w[1]), f.w[2]);
    }
    if (carrier == RetDWW.class) {
      return new RetDWW(Double.longBitsToDouble(f.w[0]), f.w[1], f.w[2]);
    }
    if (carrier == RetWDD.class) {
      return new RetWDD(f.w[0], Double.longBitsToDouble(f.w[1]),
          Double.longBitsToDouble(f.w[2]));
    }
    if (carrier == RetDWD.class) {
      return new RetDWD(Double.longBitsToDouble(f.w[0]), f.w[1],
          Double.longBitsToDouble(f.w[2]));
    }
    if (carrier == RetDDW.class) {
      return new RetDDW(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]), f.w[2]);
    }
    if (carrier == RetDDDD.class) {
      return new RetDDDD(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]),
          Double.longBitsToDouble(f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetDWWW.class) {
      return new RetDWWW(Double.longBitsToDouble(f.w[0]), f.w[1], f.w[2], f.w[3]);
    }
    if (carrier == RetWDWW.class) {
      return new RetWDWW(f.w[0], Double.longBitsToDouble(f.w[1]), f.w[2], f.w[3]);
    }
    if (carrier == RetWWDW.class) {
      return new RetWWDW(f.w[0], f.w[1], Double.longBitsToDouble(f.w[2]), f.w[3]);
    }
    if (carrier == RetWWWD.class) {
      return new RetWWWD(f.w[0], f.w[1], f.w[2], Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetDDWW.class) {
      return new RetDDWW(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]),
          f.w[2], f.w[3]);
    }
    if (carrier == RetDWDW.class) {
      return new RetDWDW(Double.longBitsToDouble(f.w[0]), f.w[1],
          Double.longBitsToDouble(f.w[2]), f.w[3]);
    }
    if (carrier == RetDWWD.class) {
      return new RetDWWD(Double.longBitsToDouble(f.w[0]), f.w[1], f.w[2],
          Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetWDDW.class) {
      return new RetWDDW(f.w[0], Double.longBitsToDouble(f.w[1]),
          Double.longBitsToDouble(f.w[2]), f.w[3]);
    }
    if (carrier == RetWDWD.class) {
      return new RetWDWD(f.w[0], Double.longBitsToDouble(f.w[1]), f.w[2],
          Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetWWDD.class) {
      return new RetWWDD(f.w[0], f.w[1], Double.longBitsToDouble(f.w[2]),
          Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetDDDW.class) {
      return new RetDDDW(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]),
          Double.longBitsToDouble(f.w[2]), f.w[3]);
    }
    if (carrier == RetDDWD.class) {
      return new RetDDWD(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]),
          f.w[2], Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetDWDD.class) {
      return new RetDWDD(Double.longBitsToDouble(f.w[0]), f.w[1],
          Double.longBitsToDouble(f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetWDDD.class) {
      return new RetWDDD(f.w[0], Double.longBitsToDouble(f.w[1]),
          Double.longBitsToDouble(f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    // Wave 294 float pairs: a Float# bank lane is its raw binary32 bits
    // zero-extended in f.w, so the (int) cast recovers the exact pattern
    // (negative floats included); reference lanes transfer via takeR.
    if (carrier == RetFW.class) {
      return new RetFW(Float.intBitsToFloat((int) f.w[0]), f.w[1]);
    }
    if (carrier == RetWF.class) {
      return new RetWF(f.w[0], Float.intBitsToFloat((int) f.w[1]));
    }
    if (carrier == RetFF.class) {
      return new RetFF(Float.intBitsToFloat((int) f.w[0]),
          Float.intBitsToFloat((int) f.w[1]));
    }
    if (carrier == RetFR.class) {
      Object r0 = f.takeR(0);
      return new RetFR(Float.intBitsToFloat((int) f.w[0]), r0);
    }
    if (carrier == RetRF.class) {
      Object r0 = f.takeR(0);
      return new RetRF(r0, Float.intBitsToFloat((int) f.w[0]));
    }
    if (carrier == RetFD.class) {
      return new RetFD(Float.intBitsToFloat((int) f.w[0]),
          Double.longBitsToDouble(f.w[1]));
    }
    if (carrier == RetDF.class) {
      return new RetDF(Double.longBitsToDouble(f.w[0]),
          Float.intBitsToFloat((int) f.w[1]));
    }
    if (carrier == RetWWF.class) {
      return new RetWWF(f.w[0], f.w[1], Float.intBitsToFloat((int) f.w[2]));
    }
    if (carrier == RetWDF.class) {
      return new RetWDF(f.w[0], Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]));
    }
    if (carrier == RetWFW.class) {
      return new RetWFW(f.w[0], Float.intBitsToFloat((int) f.w[1]), f.w[2]);
    }
    if (carrier == RetWFD.class) {
      return new RetWFD(f.w[0], Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]));
    }
    if (carrier == RetWFF.class) {
      return new RetWFF(f.w[0], Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]));
    }
    if (carrier == RetDWF.class) {
      return new RetDWF(Double.longBitsToDouble(f.w[0]), f.w[1], Float.intBitsToFloat((int) f.w[2]));
    }
    if (carrier == RetDDF.class) {
      return new RetDDF(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]));
    }
    if (carrier == RetDFW.class) {
      return new RetDFW(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), f.w[2]);
    }
    if (carrier == RetDFD.class) {
      return new RetDFD(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]));
    }
    if (carrier == RetDFF.class) {
      return new RetDFF(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]));
    }
    if (carrier == RetFWW.class) {
      return new RetFWW(Float.intBitsToFloat((int) f.w[0]), f.w[1], f.w[2]);
    }
    if (carrier == RetFWD.class) {
      return new RetFWD(Float.intBitsToFloat((int) f.w[0]), f.w[1], Double.longBitsToDouble(f.w[2]));
    }
    if (carrier == RetFWF.class) {
      return new RetFWF(Float.intBitsToFloat((int) f.w[0]), f.w[1], Float.intBitsToFloat((int) f.w[2]));
    }
    if (carrier == RetFDW.class) {
      return new RetFDW(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), f.w[2]);
    }
    if (carrier == RetFDD.class) {
      return new RetFDD(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), Double.longBitsToDouble(f.w[2]));
    }
    if (carrier == RetFDF.class) {
      return new RetFDF(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]));
    }
    if (carrier == RetFFW.class) {
      return new RetFFW(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), f.w[2]);
    }
    if (carrier == RetFFD.class) {
      return new RetFFD(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]));
    }
    if (carrier == RetFFF.class) {
      return new RetFFF(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]));
    }
    if (carrier == RetWWWF.class) {
      return new RetWWWF(f.w[0], f.w[1], f.w[2], Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetWWDF.class) {
      return new RetWWDF(f.w[0], f.w[1], Double.longBitsToDouble(f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetWWFW.class) {
      return new RetWWFW(f.w[0], f.w[1], Float.intBitsToFloat((int) f.w[2]), f.w[3]);
    }
    if (carrier == RetWWFD.class) {
      return new RetWWFD(f.w[0], f.w[1], Float.intBitsToFloat((int) f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetWWFF.class) {
      return new RetWWFF(f.w[0], f.w[1], Float.intBitsToFloat((int) f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetWDWF.class) {
      return new RetWDWF(f.w[0], Double.longBitsToDouble(f.w[1]), f.w[2], Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetWDDF.class) {
      return new RetWDDF(f.w[0], Double.longBitsToDouble(f.w[1]), Double.longBitsToDouble(f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetWDFW.class) {
      return new RetWDFW(f.w[0], Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]), f.w[3]);
    }
    if (carrier == RetWDFD.class) {
      return new RetWDFD(f.w[0], Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetWDFF.class) {
      return new RetWDFF(f.w[0], Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetWFWW.class) {
      return new RetWFWW(f.w[0], Float.intBitsToFloat((int) f.w[1]), f.w[2], f.w[3]);
    }
    if (carrier == RetWFWD.class) {
      return new RetWFWD(f.w[0], Float.intBitsToFloat((int) f.w[1]), f.w[2], Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetWFWF.class) {
      return new RetWFWF(f.w[0], Float.intBitsToFloat((int) f.w[1]), f.w[2], Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetWFDW.class) {
      return new RetWFDW(f.w[0], Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]), f.w[3]);
    }
    if (carrier == RetWFDD.class) {
      return new RetWFDD(f.w[0], Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetWFDF.class) {
      return new RetWFDF(f.w[0], Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetWFFW.class) {
      return new RetWFFW(f.w[0], Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]), f.w[3]);
    }
    if (carrier == RetWFFD.class) {
      return new RetWFFD(f.w[0], Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetWFFF.class) {
      return new RetWFFF(f.w[0], Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetDWWF.class) {
      return new RetDWWF(Double.longBitsToDouble(f.w[0]), f.w[1], f.w[2], Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetDWDF.class) {
      return new RetDWDF(Double.longBitsToDouble(f.w[0]), f.w[1], Double.longBitsToDouble(f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetDWFW.class) {
      return new RetDWFW(Double.longBitsToDouble(f.w[0]), f.w[1], Float.intBitsToFloat((int) f.w[2]), f.w[3]);
    }
    if (carrier == RetDWFD.class) {
      return new RetDWFD(Double.longBitsToDouble(f.w[0]), f.w[1], Float.intBitsToFloat((int) f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetDWFF.class) {
      return new RetDWFF(Double.longBitsToDouble(f.w[0]), f.w[1], Float.intBitsToFloat((int) f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetDDWF.class) {
      return new RetDDWF(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]), f.w[2], Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetDDDF.class) {
      return new RetDDDF(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]), Double.longBitsToDouble(f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetDDFW.class) {
      return new RetDDFW(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]), f.w[3]);
    }
    if (carrier == RetDDFD.class) {
      return new RetDDFD(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetDDFF.class) {
      return new RetDDFF(Double.longBitsToDouble(f.w[0]), Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetDFWW.class) {
      return new RetDFWW(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), f.w[2], f.w[3]);
    }
    if (carrier == RetDFWD.class) {
      return new RetDFWD(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), f.w[2], Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetDFWF.class) {
      return new RetDFWF(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), f.w[2], Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetDFDW.class) {
      return new RetDFDW(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]), f.w[3]);
    }
    if (carrier == RetDFDD.class) {
      return new RetDFDD(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetDFDF.class) {
      return new RetDFDF(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetDFFW.class) {
      return new RetDFFW(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]), f.w[3]);
    }
    if (carrier == RetDFFD.class) {
      return new RetDFFD(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetDFFF.class) {
      return new RetDFFF(Double.longBitsToDouble(f.w[0]), Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetFWWW.class) {
      return new RetFWWW(Float.intBitsToFloat((int) f.w[0]), f.w[1], f.w[2], f.w[3]);
    }
    if (carrier == RetFWWD.class) {
      return new RetFWWD(Float.intBitsToFloat((int) f.w[0]), f.w[1], f.w[2], Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetFWWF.class) {
      return new RetFWWF(Float.intBitsToFloat((int) f.w[0]), f.w[1], f.w[2], Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetFWDW.class) {
      return new RetFWDW(Float.intBitsToFloat((int) f.w[0]), f.w[1], Double.longBitsToDouble(f.w[2]), f.w[3]);
    }
    if (carrier == RetFWDD.class) {
      return new RetFWDD(Float.intBitsToFloat((int) f.w[0]), f.w[1], Double.longBitsToDouble(f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetFWDF.class) {
      return new RetFWDF(Float.intBitsToFloat((int) f.w[0]), f.w[1], Double.longBitsToDouble(f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetFWFW.class) {
      return new RetFWFW(Float.intBitsToFloat((int) f.w[0]), f.w[1], Float.intBitsToFloat((int) f.w[2]), f.w[3]);
    }
    if (carrier == RetFWFD.class) {
      return new RetFWFD(Float.intBitsToFloat((int) f.w[0]), f.w[1], Float.intBitsToFloat((int) f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetFWFF.class) {
      return new RetFWFF(Float.intBitsToFloat((int) f.w[0]), f.w[1], Float.intBitsToFloat((int) f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetFDWW.class) {
      return new RetFDWW(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), f.w[2], f.w[3]);
    }
    if (carrier == RetFDWD.class) {
      return new RetFDWD(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), f.w[2], Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetFDWF.class) {
      return new RetFDWF(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), f.w[2], Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetFDDW.class) {
      return new RetFDDW(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), Double.longBitsToDouble(f.w[2]), f.w[3]);
    }
    if (carrier == RetFDDD.class) {
      return new RetFDDD(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), Double.longBitsToDouble(f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetFDDF.class) {
      return new RetFDDF(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), Double.longBitsToDouble(f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetFDFW.class) {
      return new RetFDFW(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]), f.w[3]);
    }
    if (carrier == RetFDFD.class) {
      return new RetFDFD(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetFDFF.class) {
      return new RetFDFF(Float.intBitsToFloat((int) f.w[0]), Double.longBitsToDouble(f.w[1]), Float.intBitsToFloat((int) f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetFFWW.class) {
      return new RetFFWW(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), f.w[2], f.w[3]);
    }
    if (carrier == RetFFWD.class) {
      return new RetFFWD(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), f.w[2], Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetFFWF.class) {
      return new RetFFWF(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), f.w[2], Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetFFDW.class) {
      return new RetFFDW(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]), f.w[3]);
    }
    if (carrier == RetFFDD.class) {
      return new RetFFDD(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetFFDF.class) {
      return new RetFFDF(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), Double.longBitsToDouble(f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    if (carrier == RetFFFW.class) {
      return new RetFFFW(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]), f.w[3]);
    }
    if (carrier == RetFFFD.class) {
      return new RetFFFD(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]), Double.longBitsToDouble(f.w[3]));
    }
    if (carrier == RetFFFF.class) {
      return new RetFFFF(Float.intBitsToFloat((int) f.w[0]), Float.intBitsToFloat((int) f.w[1]), Float.intBitsToFloat((int) f.w[2]), Float.intBitsToFloat((int) f.w[3]));
    }
    throw refuseNoCarrier(carrier);
  }

  /** Cold refusal builder (see Note [B3 RTS Concurrency Sched Inline Budget] in {@link ForkOps}). */
  private static LinkageError refuseNoCarrierWords(int words, int doubles) {
    return new LinkageError(
        "REFUSED: UnboxedRet has no carrier for " + words + " words, 0 refs, "
            + doubles + " doubles");
  }

  /** Cold refusal builder (see Note [B3 RTS Concurrency Sched Inline Budget] in {@link ForkOps}). */
  private static LinkageError refuseNoCarrierTriple(int words, int refs, int doubles) {
    return new LinkageError(
        "REFUSED: UnboxedRet has no carrier for " + words + " words, " + refs + " refs, "
            + doubles + " doubles");
  }

  /** Cold refusal builder (see Note [B3 RTS Concurrency Sched Inline Budget] in {@link ForkOps}). */
  private static LinkageError refuseNoCarrier(Class<?> carrier) {
    return new LinkageError("REFUSED: UnboxedRet has no carrier for " + carrier);
  }
}
