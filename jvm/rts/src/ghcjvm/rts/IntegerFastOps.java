// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.ByteOrder;

/**
 * Wave 33F Pillar 1 / Wave 33K: synchronous pure-Java fast paths for evaluated
 * {@code Integer} values ({@code IS}/{@code IP}/{@code IN}).
 *
 * <p>Every entry point unwraps its arguments with {@link
 * BigNatOps#unwrapEvaluatedCon} and declines ({@code null}/{@code false}/
 * {@code Integer#MIN_VALUE}) unless every argument is an evaluated {@code
 * IS}, {@code IP}, or {@code IN} constructor matching the given {@link Info}
 * identities. A decline tells the compiler's {@code emitIntegerCallSite}
 * medium path to fall back to the normal imported call, preserving exact
 * lazy forcing order and {@code DivideByZero} semantics. In particular a
 * zero divisor ({@code IS 0}) always declines so the standard {@code
 * divZeroError} imported call runs.
 *
 * <p>Wave 33K removes the per-call {@code View} and eager {@link BigInteger}
 * conversions from all hot paths: {@link #evalCompare}, {@link #evalToWord},
 * and {@link #evalUnaryOrNull} operate directly on {@code Con.W1} words and
 * {@code ByteArray} limbs with zero {@link BigInteger} allocations;
 * {@link #evalBinaryOrNull} and {@link #evalPairToScratch} run branchless
 * 64-bit {@code long} arithmetic for {@code IS}/{@code IS}, O(1) {@code 2^64}
 * limb extraction for {@code carry-overflow}, and delegate multi-limb
 * arithmetic directly to {@link BigNatOps}'s pure-limb kernels (restoring
 * {@code f.r[0]} on binary calls so no stale scratch root escapes,
 * INV-HEAP-002).
 *
 * <p>Opcode numbering mirrors {@code ghcjvm.compiler.IntegerCallSiteIntrinsic}
 * (the RTS cannot depend on the compiler): binary {@code ADD=0}, {@code
 * SUB=1}, {@code MUL=2}, {@code XOR=3}, {@code AND=4}, {@code OR=5}, {@code
 * QUOT=6}, {@code REM=7}, {@code DIV=8}, {@code MOD=9}, {@code GCD=13};
 * conversion {@code TO_INT=30}, {@code TO_WORD=31}, {@code TO_DOUBLE=32},
 * {@code TO_FLOAT=33}; shift {@code SHIFT_L=40}, {@code SHIFT_R=41}; unary (compiler-local)
 * {@code negate=0}, {@code abs=1}, {@code signum=2}; pair {@code
 * integerQuotRem#=0}, {@code integerDivMod#=1}.
 */
public final class IntegerFastOps {
  private IntegerFastOps() {}

  /** Binary opcodes (mirror {@code IntegerCallSiteIntrinsic}). */
  public static final int ADD = 0;
  public static final int SUB = 1;
  public static final int MUL = 2;
  public static final int XOR = 3;
  public static final int AND = 4;
  public static final int OR = 5;
  public static final int QUOT = 6;
  public static final int REM = 7;
  public static final int DIV = 8;
  public static final int MOD = 9;
  /**
   * Evaluated {@code integerGcd} (total: {@code gcd(x, 0) == abs(x)},
   * {@code gcd(0, 0) == 0}, always non-negative). The result needs no
   * divisor or overflow guard: the only unrepresentable small result is
   * {@code 2^63} ({@code gcd(MIN_VALUE, 0)} and {@code gcd(MIN_VALUE,
   * MIN_VALUE)}), which the wide leg packs as {@code IP}.
   */
  public static final int GCD = 13;

  /** Conversion opcodes (mirror {@code IntegerCallSiteIntrinsic}). */
  public static final int TO_INT = 30;
  public static final int TO_WORD = 31;
  /** {@code Integer -> Double#} conversion (mirror {@code IntegerCallSiteIntrinsic}). */
  public static final int TO_DOUBLE = 32;
  /** {@code Integer -> Float#} conversion (mirror {@code IntegerCallSiteIntrinsic}). */
  public static final int TO_FLOAT = 33;

  /** Shift opcodes (mirror {@code IntegerCallSiteIntrinsic}). */
  public static final int SHIFT_L = 40;
  public static final int SHIFT_R = 41;

  /** Unary opcodes (mirror {@code Codegen.integerUnaryOp}). */
  public static final int NEGATE = 0;
  public static final int ABS = 1;
  public static final int SIGNUM = 2;

  /** Pair opcodes (mirror {@code Codegen.integerPairOp}). */
  public static final int QUOT_REM = 0;
  public static final int DIV_MOD = 1;

  /** Three-way {@code compareInteger} opcode (mirror {@code IntegerCallSiteIntrinsic}). */
  public static final int COMPARE3 = 26;

  private static final BigInteger TWO_POW_63 = BigInteger.ONE.shiftLeft(63);

  /**
   * Hard raw-backing bound for the synchronous {@link #evalBinaryOrNull}
   * entry: at most this many 64-bit limbs (8192 bytes) per operand, judged
   * by {@link ByteArray#length()} alone. Mirrors the existing 1024-limb
   * numeric limits in {@code BigNatOps} ({@code GCD_LIMB_CAP} and
   * {@code KNUTH64_DIVIDEND_CAP}); past it the general imported call owns
   * the operand. See Note [Bounded synchronous binary entry].
   */
  private static final int EVAL_BINARY_RAW_LIMB_CAP = 1024;

  /**
   * Host little-endian gate mirroring {@code ByteArray}'s private {@code
   * HEAP_WORDS_LE} (kept local since that flag is private, exactly as in
   * {@code BigNatOps}): only on an LE host do {@code words[]} lanes read
   * back exactly what the little-endian {@code readInt64} byte path
   * observes. See Note [Single-pass canonical validation].
   */
  private static final boolean HEAP_WORDS_LE =
      ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;

  /**
   * Unwrap and certify one evaluated {@code Integer} constructor against the
   * exact {@code isInfo}/{@code ipInfo}/{@code inInfo} descriptors without
   * allocating a {@link BigInteger} or wrapper object.
   */
  private static Con unwrapValid(Object obj, Info isInfo, Info ipInfo, Info inInfo) {
    return unwrapValid(obj, isInfo, ipInfo, inInfo, Integer.MAX_VALUE);
  }

  private static Con unwrapValid(Object obj, Info isInfo, Info ipInfo, Info inInfo, int maxLimbs) {
    Con c = BigNatOps.unwrapEvaluatedCon(obj);
    return obsOf(c, isInfo, ipInfo, inInfo, maxLimbs) >= 0L ? c : null;
  }

  /**
   * Packed validation observation for an already-unwrapped constructor:
   * {@code -1} declines; otherwise {@code (rawLimbs << 32) | effLimbs}
   * with {@code effLimbs >= 1} (an {@code IS} observation is raw {@code 0},
   * eff {@code 1}). One pass proves both the raw-cap bound and the
   * non-zero-top property; consuming legs reuse the packed pair instead
   * of re-measuring the backing (See Note [Single-pass canonical
   * validation]). Pure: no registers, charges, or backing mutation.
   */
  private static long obsOf(Con c, Info isInfo, Info ipInfo, Info inInfo, int maxLimbs) {
    if (c == null || c.info == null) {
      return -1L;
    }
    Info info = c.info;
    if (info == isInfo) {
      return c instanceof Con.W1 ? 1L : -1L;
    }
    if (info == ipInfo || info == inInfo) {
      if (!(c instanceof Con.R1 r) || !(r.r0 instanceof ByteArray ba)) {
        return -1L;
      }
      return wideObs(ba, maxLimbs);
    }
    return -1L;
  }

  /** Raw/effective limb observation of one wide backing, or {@code -1} to decline. */
  private static long wideObs(ByteArray ba, int maxLimbs) {
    // Canonical virgin lane: a non-null unpinned view proves no Pin was
    // ever installed on this allocation (the birth-fast leg proves it by
    // speculation, the null-pin leg by the volatile slot read), and no
    // shrink/resize/pin/monitor path runs without first installing that
    // Pin under its monitor -- so the logical length still equals the
    // final capacity and one top-down scan over the live words observes
    // exactly what length()+effLimbs observed, with no length() call, no
    // ensurePin() monitor creation, and no allocation. The exact-shape
    // conjuncts mirror ByteArray.canonicalBigNatWordsOrNull.
    if (HEAP_WORDS_LE) {
      long[] w = ba.wordsIfUnpinned();
      if (w != null) {
        int cap = ba.capacityPlain();
        if (cap != 0 && (cap & 7) == 0 && w.length == (cap >>> 3)) {
          int raw = cap >>> 3;
          if (raw > maxLimbs) {
            return -1L;
          }
          int eff = raw;
          while (eff > 0 && w[eff - 1] == 0L) {
            eff--;
          }
          return eff > 0 ? (((long) raw << 32) | (eff & 0xFFFF_FFFFL)) : -1L;
        }
      }
    }
    // General lane: the exact pre-existing certification, unchanged --
    // logical length first (raw cap judged before any trim walk, See
    // Note [Bounded synchronous binary entry]), then the trimmed count.
    int byteLen = ba.length();
    if (byteLen == 0 || (byteLen & 7) != 0 || (byteLen >>> 3) > maxLimbs) {
      return -1L;
    }
    int eff = effLimbs(ba, byteLen >>> 3);
    return eff > 0 ? ((((long) (byteLen >>> 3)) << 32) | (eff & 0xFFFF_FFFFL)) : -1L;
  }

  /**
   * Effective (non-zero-trimmed) limb count of a validated limb array,
   * without fetching the magnitude (See Note [Trim without a magnitude loan]).
   */
  private static int effLimbs(ByteArray ba, int n) {
    n = Math.min(n, ba.length() >>> 3);
    int fast = ba.unpinnedEffLimbsOrNeg(n);
    if (fast >= 0) {
      return fast;
    }
    while (n > 0 && ba.readInt64((n - 1) << 3) == 0L) {
      n--;
    }
    return n;
  }

  // Note [Trim without a magnitude loan]
  //
  // <p>Every fast entry certifies operands through {@link #unwrapValid},
  // which judged wide constructors by their trimmed limb count alone --
  // but fetched the whole magnitude first ({@link BigNatOps#limbsDirect}:
  // a fresh {@code long[]} copy plus a per-limb {@code readInt64} loan
  // walk for pinned or multi-capability backings) only to scan that copy
  // top-down for its first non-zero limb. The consuming legs then fetched
  // the magnitude again, so a hot binary call paid the copy-and-loan walk
  // at least twice per wide operand before any arithmetic.
  //
  // <p>The trim now rides the same two lanes {@code BigNatOps.effLen}
  // proves equivalent: the unpinned {@code words[]} scan when its bound
  // admits {@code n} ({@link ByteArray#unpinnedEffLimbsOrNeg}), else a
  // read-only top-down {@code readInt64} scan that stops at the first
  // non-zero limb -- one loan for canonical shapes, no temporary storage
  // on any shape. {@code n} is clamped to the live raw limb count first,
  // preserving the old {@code min(n, limbs.length)} bound exactly.
  // Outputs, declines ({@code eff > 0} in {@link #unwrapValid}, the
  // 1024-limb GCD cap on the packed observation), and allocation charges
  // are bit-identical on every input; limb <em>values</em> still enter
  // through the single {@code limbsDirect} fetches in the consuming legs,
  // and the {@link BigInteger} conversion fallback keeps delegating to
  // {@link BigNatOps#toBigInteger} (its conversion cache and bulk
  // VarHandle lane already decode a magnitude once, in bulk). No
  // benchmark, symbol, width, or value special-casing: gating is only on
  // the backing lane the array already inhabits.

  // Note [Single-pass canonical validation]
  //
  // <p>Certification used to measure every wide operand at least twice
  // per fast call -- {@code length()} plus a trim walk in {@link
  // #unwrapValid}, then the same again in the consuming legs
  // ({@code evalDivShort} re-derivation, the GCD cap re-check) -- and
  // each {@code length()} on a monitor-virgin backing outside the
  // single-capability speculation installed a fresh {@code Pin} monitor
  // via {@code ensurePin()} for a read-only question (the measured
  // GraalVM {@code ByteArray.length} / both-VM {@code ensurePin} and
  // {@code ByteArray$Pin} allocation profiles). {@link #obsOf} now proves
  // the raw cap and the non-zero top in one pass and packs
  // {@code (rawLimbs, effLimbs)} for the consuming legs; {@link
  // #unwrapValid} is the packed observation projected back to the
  // constructor, so every decline is unchanged.
  //
  // <p>The canonical lane is guarded by existing proven APIs only: an LE
  // host, a non-null {@link ByteArray#wordsIfUnpinned} view, and the
  // exact shape {@code capacityPlain() % 8 == 0 &&
  // words.length == capacity >>> 3} (the {@code
  // canonicalBigNatWordsOrNull} conjuncts). A non-null view means the
  // allocation never installed a Pin -- by speculation on the birth-fast
  // leg, by the volatile null read on the other -- and every {@code
  // shrink}/{@code resize}/{@code pin} path installs that Pin under its
  // monitor before mutating the logical length, so length still equals
  // the final capacity and the words scan observes exactly what the
  // general lane observes. Any doubt -- pinned, shrunk, ragged,
  // capacity-mismatched, or BE backings -- takes the general lane
  // verbatim. Reuse rests on the same immutable-magnitude contract every
  // {@code limbsDirect} consumer already relies on: magnitudes are
  // frozen payloads, never mutated through a sharing alias (undefined
  // use), and any monitored mutation installs the Pin, permanently
  // retiring the canonical lane for that allocation. No value, width, or
  // benchmark gating: the lane is selected only by the backing's own
  // monitor history.

  /** Sign (-1, 0, 1) of an already-validated {@code Integer} constructor. */
  private static int signOf(Con c, Info isInfo, Info ipInfo) {
    if (c.info == isInfo) {
      return Long.signum(((Con.W1) c).w0);
    }
    return c.info == ipInfo ? 1 : -1;
  }

  /** True when {@code isInfo}/{@code ipInfo}/{@code inInfo} have GHC's standard tags 1/2/3. */
  private static boolean standardTags(Info isInfo, Info ipInfo, Info inInfo) {
    return isInfo != null && ipInfo != null && inInfo != null
        && isInfo.tag == 1 && ipInfo.tag == 2 && inInfo.tag == 3;
  }

  /** Convert an already-validated {@code Integer} constructor to {@link BigInteger} (cold fallback). */
  private static BigInteger toBigInteger(Con c, Info isInfo, Info inInfo) {
    if (c.info == isInfo) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    return c.info == inInfo ? mag.negate() : mag;
  }

  /** True when a validated {@code IP} constructor equals {@code 2^64} ({@code [0L, 1L]}). */
  private static boolean isTwoPow64IP(Con c, Info ipInfo, long obs) {
    if (c.info != ipInfo || (int) obs != 2) {
      return false;
    }
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    long[] limbs = BigNatOps.limbsDirect(ba);
    return limbs[0] == 0L && limbs[1] == 1L;
  }

  // Note [Bounded synchronous binary entry]
  // Check the raw byte count on the same snapshot as the payload.
  // Even a padded operand must decline before a trim walk, a backing
  // copy, or a large arithmetic kernel can delay the next guest poll.

  // Note [Bounded pair entry]
  //
  // <p>{@link #evalPairBoundedToScratch} shares the {@link
  // #evalPairToScratch} worker with {@code rawCap =
  // EVAL_BINARY_RAW_LIMB_CAP} and {@code requireCanonical}: {@link #obsOf}
  // judges the raw cap before its trim walk, and the packed (raw, eff)
  // observation then refuses padded wide operands (raw != eff) before the
  // quotRem cache derive, any {@code limbsDirect} fetch, division, charge,
  // or register write. One validation pass per operand, exactly as the
  // unbounded entry pays; the bounded leg adds none. Hazards downstream of
  // the pre-checks are inherited unchanged on canonical operands, with one
  // derive-side exception: {@code BigNatOps.deriveDivModFromQuotRem} declines
  // pre-charge on a cached pair built by a different constructor family
  // and, in its opposite-sign fallback, probes q/r/divisor/unit before
  // {@code integerSub} can charge or write {@code f.r[0]} -- the decline
  // a mixed non-standard family (standard IS with alt-tag IP/IN, which
  // the identity checks accept but the tag probes refuse) previously
  // reached after that charge. Every decline on these entries therefore
  // happens before any charge or register write; a derive miss simply
  // re-derives the pair on the caller's normal leg.

  /**
   * Evaluated {@code Integer} binary operator, or {@code null} to run the
   * normal imported call. {@code QUOT}/{@code REM} truncate toward zero;
   * {@code DIV}/{@code MOD} floor toward negative infinity (the {@code
   * r.signum()}/{@code bb.signum()} correction, never Java's truncating
   * {@code divide}/{@code remainder} alone). A zero divisor declines so
   * {@code divZeroError} runs. An operand whose raw backing exceeds the
   * synchronous entry bound declines before any limb scan (See Note
   * [Bounded synchronous binary entry]).
   */
  public static Con evalBinaryOrNull(
      Fiber f, int binOp, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    Con ca = BigNatOps.unwrapEvaluatedCon(a);
    long oa = obsOf(ca, isInfo, ipInfo, inInfo, EVAL_BINARY_RAW_LIMB_CAP);
    Con cb = BigNatOps.unwrapEvaluatedCon(b);
    long ob = obsOf(cb, isInfo, ipInfo, inInfo, EVAL_BINARY_RAW_LIMB_CAP);
    if (oa < 0L || ob < 0L) {
      return null;
    }
    // w287-e15: GCD is total and has no divisor guard; route it to the
    // certified gcd entry instead of declining every shape (the small
    // leg and the wide BigNat switch both refused the opcode). The
    // packed observations ride along (See Note [Single-pass canonical
    // validation]); the binary raw cap already bounds both operands, so
    // the GCD entry's own eff cap is re-checked on the same pair.
    if (binOp == GCD) {
      return evalGcdValidated(f, ca, cb, oa, ob, isInfo, ipInfo, inInfo);
    }
    if (ca.info == isInfo && cb.info == isInfo) {
      Con small = evalBinarySmall(
          f, binOp, ((Con.W1) ca).w0, ((Con.W1) cb).w0, isInfo, ipInfo, inInfo);
      if (small != null) {
        return small;
      }
      if ((((Con.W1) cb).w0 == 0L && binOp >= QUOT && binOp <= MOD) || binOp < ADD || binOp > MOD) {
        return null;
      }
    }
    return evalBinaryWide(f, binOp, ca, cb, oa, ob, isInfo, ipInfo, inInfo);
  }

  /**
   * Fast 64-bit {@code IS op IS} leg. Overflow answers in registers
   * (w287-e15, See Note [Fixnum-range overflow legs]): {@code ADD}/
   * {@code SUB} overflow magnitudes are {@code |x| + |y|}, at most
   * {@code 2^64}, packed by {@link #boxSignedMag128}; {@code MUL}
   * overflow packs the exact 128-bit product magnitude from
   * {@link #mul128Mag}. {@code QUOT}/{@code DIV} of
   * {@code Long#MIN_VALUE / -1} packs {@code 2^63} directly instead of
   * declining to the wide decode, and {@code DIV}/{@code MOD} run one
   * truncating division plus a multiply-subtract flooring correction
   * instead of {@code Math.floorDiv}/{@code floorMod}. Returns
   * {@code null} on div-by-zero, unknown op, or (only via the raw
   * {@link #evalBinaryIS} entry, which carries no {@code IP}/{@code IN}
   * descriptors) an overflow result needing a wide pack.
   */
  private static Con evalBinarySmall(
      Fiber f, int binOp, long x, long y, Info isInfo, Info ipInfo, Info inInfo) {
    switch (binOp) {
      case ADD -> {
        long s = x + y;
        if (((x ^ s) & (y ^ s)) >= 0L) {
          return BigNatOps.boxIS(f, s, isInfo);
        }
        long ua = unsignedAbs(x);
        long magLo = ua + unsignedAbs(y);
        long carry = Long.compareUnsigned(magLo, ua) < 0L ? 1L : 0L;
        return ipInfo == null
            ? null : boxSignedMag128(f, x < 0L, carry, magLo, isInfo, ipInfo, inInfo);
      }
      case SUB -> {
        long d = x - y;
        if (((x ^ y) & (x ^ d)) >= 0L) {
          return BigNatOps.boxIS(f, d, isInfo);
        }
        long ua = unsignedAbs(x);
        long magLo = ua + unsignedAbs(y);
        long carry = Long.compareUnsigned(magLo, ua) < 0L ? 1L : 0L;
        return ipInfo == null
            ? null : boxSignedMag128(f, x < 0L, carry, magLo, isInfo, ipInfo, inInfo);
      }
      case MUL -> {
        long lo = x * y;
        if (Math.multiplyHigh(x, y) == (lo >> 63)) {
          return BigNatOps.boxIS(f, lo, isInfo);
        }
        if (ipInfo == null) {
          return null;
        }
        long[] mag = mul128Mag(x, y);
        return boxSignedMag128(f, (x < 0L) != (y < 0L), mag[1], mag[0], isInfo, ipInfo, inInfo);
      }
      case XOR -> {
        return BigNatOps.boxIS(f, x ^ y, isInfo);
      }
      case AND -> {
        return BigNatOps.boxIS(f, x & y, isInfo);
      }
      case OR -> {
        return BigNatOps.boxIS(f, x | y, isInfo);
      }
      case QUOT -> {
        if (y == 0L) {
          return null;
        }
        if (x == Long.MIN_VALUE && y == -1L) {
          return ipInfo == null
              ? null : boxSignedMag(f, false, Long.MIN_VALUE, isInfo, ipInfo, inInfo);
        }
        return BigNatOps.boxIS(f, x / y, isInfo);
      }
      case REM -> {
        return y != 0L ? BigNatOps.boxIS(f, x % y, isInfo) : null;
      }
      case DIV -> {
        if (y == 0L) {
          return null;
        }
        if (x == Long.MIN_VALUE && y == -1L) {
          return ipInfo == null
              ? null : boxSignedMag(f, false, Long.MIN_VALUE, isInfo, ipInfo, inInfo);
        }
        long q = x / y;
        long r = x - q * y;
        return BigNatOps.boxIS(
            f, (r == 0L || (r < 0L) == (y < 0L)) ? q : q - 1L, isInfo);
      }
      case MOD -> {
        if (y == 0L) {
          return null;
        }
        if (x == Long.MIN_VALUE && y == -1L) {
          return BigNatOps.boxIS(f, 0L, isInfo);
        }
        long q = x / y;
        long r = x - q * y;
        return BigNatOps.boxIS(
            f, (r == 0L || (r < 0L) == (y < 0L)) ? r : r + y, isInfo);
      }
      case GCD -> {
        long g = BigNatOps.gcdWordUnsigned(unsignedAbs(x), unsignedAbs(y));
        return g >= 0L
            ? BigNatOps.boxIS(f, g, isInfo)
            : (ipInfo == null
                ? null : boxSignedMag(f, false, g, isInfo, ipInfo, inInfo));
      }
      default -> {
        return null;
      }
    }
  }

  /*
   * Note [Fixnum-range overflow legs]
   *
   * <p>w287-e15: {@code IS op IS} results that overflow one signed word
   * still fit a 128-bit magnitude computed in registers, so they answer
   * here with one canonical pack instead of declining to the multi-limb
   * {@link BigNatOps} kernels (magnitude clone plus limb loops). No
   * shape, width, or value special-casing: every overflowed
   * {@code ADD}/{@code SUB}/{@code MUL} takes the same leg, gated only
   * on the overflow predicates already present and on the wide
   * descriptors being available (the raw-payload
   * {@link #evalBinaryIS} entry has none and declines exactly where it
   * declined before).
   *
   * <p>{@code ADD} overflow needs same-sign operands and {@code SUB}
   * overflow needs differing signs; either way the result magnitude is
   * {@code |x| + |y|} over unsigned magnitudes, at most {@code 2^64}
   * (the {@code MIN_VALUE + MIN_VALUE} carry), with the result sign
   * taken from {@code x}. {@code MUL} magnitude is the unsigned
   * {@code (hi:lo)} product negated in 128 bits when negative
   * ({@link #mul128Mag}). {@code DIV}/{@code MOD} flooring is one
   * truncating division, an exact multiply-subtract remainder, and a
   * conditional one-step correction — bit-identical to
   * {@code Math.floorDiv}/{@code floorMod} on every non-zero divisor,
   * with {@code MIN_VALUE / -1} packed as {@code 2^63} ({@code QUOT}/
   * {@code DIV}) or answered {@code 0} ({@code MOD}). Packs are
   * canonical and charged like {@link #boxSignedMag} (48 bytes).
   */

  /** Unsigned 128-bit magnitude {@code {lo, hi}} of {@code x * y}. */
  private static long[] mul128Mag(long x, long y) {
    long hi = Math.multiplyHigh(x, y);
    long lo = x * y;
    if (hi >= 0L) {
      return new long[] {lo, hi};
    }
    return new long[] {-lo, ~hi + (lo == 0L ? 1L : 0L)};
  }

  /**
   * Canonical pack of a sign plus an unsigned 128-bit magnitude
   * ({@code magHi:magLo}): delegates to {@link #boxSignedMag} when the
   * magnitude fits one word, else packs two limbs under
   * {@code IP}/{@code IN} (See Note [Fixnum-range overflow legs]).
   */
  private static Con boxSignedMag128(
      Fiber f, boolean neg, long magHi, long magLo,
      Info isInfo, Info ipInfo, Info inInfo) {
    if (magHi == 0L) {
      return boxSignedMag(f, neg, magLo, isInfo, ipInfo, inInfo);
    }
    ByteArray ba = BigNatOps.pack(new long[] {magLo, magHi}, 2);
    AllocationCharge.chargeAfterSuccess(f, 48L);
    return new Con.R1(neg ? inInfo : ipInfo, ba);
  }

  /** True iff the validated IP magnitude in {@code cb} exceeds {@code av >= 0}. */
  private static boolean ipMagnitudeExceeds(Con cb, long ob, long av) {
    int eff = (int) ob;
    if (eff != 1) {
      return eff > 1;
    }
    ByteArray ba = (ByteArray) ((Con.R1) cb).r0;
    long[] limbs = BigNatOps.limbsDirect(ba);
    return Long.compareUnsigned(limbs[0], av) > 0L;
  }

  /** Outlined multi-limb / overflow binary path (keeps {@link #evalBinaryOrNull} sub-325B). */
  private static Con evalBinaryWide(
      Fiber f, int binOp, Con ca, Con cb, long oa, long ob,
      Info isInfo, Info ipInfo, Info inInfo) {
    if (cb.info == isInfo && ((Con.W1) cb).w0 == 0L
        && binOp >= QUOT && binOp <= MOD) {
      return null;
    }
    // Fast special cases for carry-overflow / small-vs-wide:
    // (1) 0 <= a < b (b an IP magnitude above one signed word) =>
    // quot=div=0, rem=mod=a. The magnitude test is load-bearing: an IP
    // divisor may carry a single limb below 2^63 (e.g. IP(5)), where the
    // shortcut would wrongly answer 0/a for e.g. 10/5; those shapes fall
    // through to evalDivShort below, which decides by unsigned magnitude.
    if (binOp >= QUOT && binOp <= MOD && cb.info == ipInfo) {
      if (ca.info == isInfo) {
        long av = ((Con.W1) ca).w0;
        if (av >= 0L && ipMagnitudeExceeds(cb, ob, av)) {
          return (binOp == QUOT || binOp == DIV) ? BigNatOps.boxIS(f, 0L, isInfo) : ca;
        }
      }
    }
    // See Note [Single-word and magnitude-shortcut division]: exact
    // register-only answers for single-word magnitudes and for
    // |a| <= |b| (zero BigInteger, zero scratch, canonical packs).
    // B3: this probe runs before the 2^64 divisor leg below. It decodes
    // both sides once and answers every 2^64 shape identically (eff == 1
    // answers quot = 0 / rem = a, the equal case answers (|q| = 1, r = 0),
    // and only the eff == 2 greater case declines to the leg), so probing
    // it first removes the leg's redundant divisor decode on every shape it
    // decides. Bit-identical outputs and charges on every input.
    if (binOp >= QUOT && binOp <= MOD) {
      Con fast = evalDivShort(f, binOp, ca, cb, oa, ob, isInfo, ipInfo, inInfo);
      if (fast != null) {
        return fast;
      }
    }
    if (binOp >= QUOT && binOp <= MOD && cb.info == ipInfo) {
      // (2) Non-negative a divided/modded by 2^64 (IP([0L, 1L])): O(1) limb extraction.
      // Slice H: single-decode (one limbsDirect fetch; the eff count
      // rides the packed validation observation).
      // B3: reached only for shapes the probe above declines (eff == 2
      // greater, or wider dividends).
      if (ca.info == ipInfo && isTwoPow64IP(cb, ipInfo, ob)) {
        ByteArray ba = (ByteArray) ((Con.R1) ca).r0;
        long[] limbs = BigNatOps.limbsDirect(ba);
        int eff = (int) oa;
        if (eff == 1) {
          return (binOp == QUOT || binOp == DIV) ? BigNatOps.boxIS(f, 0L, isInfo) : ca;
        }
        if (eff == 2) {
          return (binOp == QUOT || binOp == DIV)
              ? evalFromWord(f, limbs[1], isInfo, ipInfo)
              : evalFromWord(f, limbs[0], isInfo, ipInfo);
        }
      }
    }
    if (standardTags(isInfo, ipInfo, inInfo)) {
      return evalBinaryBigNat(f, binOp, ca, cb, isInfo, ipInfo, inInfo);
    }
    return evalBinaryBigInteger(f, binOp, ca, cb, isInfo, ipInfo, inInfo);
  }

  /** Pure-limb delegation to {@link BigNatOps} with exact {@code f.r[0]} restoration (INV-HEAP-002). */
  private static Con evalBinaryBigNat(
      Fiber f, int binOp, Con ca, Con cb, Info isInfo, Info ipInfo, Info inInfo) {
    Object savedR0 = f.r[0];
    boolean ok = switch (binOp) {
      case ADD -> BigNatOps.integerAdd(f, ca, cb, isInfo, ipInfo, inInfo);
      case SUB -> BigNatOps.integerSub(f, ca, cb, isInfo, ipInfo, inInfo);
      case MUL -> BigNatOps.integerMul(f, ca, cb, isInfo, ipInfo, inInfo);
      case XOR -> BigNatOps.integerXor(f, ca, cb, isInfo, ipInfo, inInfo);
      case AND -> BigNatOps.integerAnd(f, ca, cb, isInfo, ipInfo, inInfo);
      case OR -> BigNatOps.integerOr(f, ca, cb, isInfo, ipInfo, inInfo);
      case QUOT -> BigNatOps.integerQuot(f, ca, cb, isInfo, ipInfo, inInfo);
      case REM -> BigNatOps.integerRem(f, ca, cb, isInfo, ipInfo, inInfo);
      case DIV -> BigNatOps.integerDiv(f, ca, cb, isInfo, ipInfo, inInfo);
      case MOD -> BigNatOps.integerMod(f, ca, cb, isInfo, ipInfo, inInfo);
      default -> false;
    };
    Object res = ok ? f.r[0] : null;
    f.r[0] = savedR0;
    return res instanceof Con con ? con : null;
  }

  /** Cold BigInteger fallback (only for synthetic tests with non-standard Info tags). */
  private static Con evalBinaryBigInteger(
      Fiber f, int binOp, Con ca, Con cb, Info isInfo, Info ipInfo, Info inInfo) {
    BigInteger ba = toBigInteger(ca, isInfo, inInfo);
    BigInteger bb = toBigInteger(cb, isInfo, inInfo);
    BigInteger r;
    switch (binOp) {
      case ADD -> r = ba.add(bb);
      case SUB -> r = ba.subtract(bb);
      case MUL -> r = ba.multiply(bb);
      case XOR -> r = ba.xor(bb);
      case AND -> r = ba.and(bb);
      case OR -> r = ba.or(bb);
      case QUOT -> r = ba.divide(bb);
      case REM -> r = ba.remainder(bb);
      case DIV, MOD -> {
        BigInteger[] qr = ba.divideAndRemainder(bb);
        BigInteger q = qr[0];
        BigInteger rem = qr[1];
        if (rem.signum() != 0 && ((rem.signum() < 0) != (bb.signum() < 0))) {
          q = q.subtract(BigInteger.ONE);
          rem = rem.add(bb);
        }
        r = binOp == DIV ? q : rem;
      }
      default -> {
        return null;
      }
    }
    return BigNatOps.packInteger(f, r, isInfo, ipInfo, inInfo);
  }

  /**
   * Note [Single-word and magnitude-shortcut division]
   *
   * <p>Exact register-only {@code QUOT}/{@code REM}/{@code DIV}/{@code MOD}
   * (single) and {@code integerQuotRem#}/{@code integerDivMod#} (pair) legs
   * for two shapes the small-{@code IS} legs miss and Knuth answers slowly:
   *
   * <ul>
   *   <li>both magnitudes fit in one unsigned word: either side is an
   *       {@code IS} (magnitude as an unsigned pattern, {@code Long#MIN_VALUE}
   *       included as {@code 2^63}) or a single-effective-limb {@code IP}/
   *       {@code IN} (magnitude below {@code 2^64}). One unsigned hardware
   *       division plus sign rules decides, with zero {@link BigInteger},
   *       zero scratch arrays, and zero limb clones.</li>
   *   <li>magnitude shortcuts: {@code |a| < |b|} answers {@code (0, a)} for
   *       the truncating pair (and {@code q = 0} / {@code r = a} singly),
   *       flooring to {@code (0, a)} on same signs and {@code q = -1} with a
   *       delegated modulus on differing signs; {@code |a| == |b|} answers
   *       {@code (|q| = 1, r = 0)} on every operator (exact, so truncating
   *       and flooring agree). The compare is one trim walk per wide side
   *       plus a top-down unsigned limb scan, all over zero-copy views.</li>
   * </ul>
   *
   * <p>Gating is only on constructor class, signs, and effective limb
   * counts: no benchmark, symbol, width, or value special-casing, so every
   * caller (small mixed words, {@code 2^63}-edge magnitudes, multi-limb
   * divisors above their dividend) takes the same legs. GHC semantics hold
   * exactly: {@code QUOT}/{@code REM} truncate toward zero, {@code DIV}/
   * {@code MOD} floor toward negative infinity, a zero divisor declines
   * ({@code null}/{@code false}) so {@code divZeroError} runs, and packs
   * are canonical ({@code Long#MIN_VALUE} boxes as {@code IS}, never as a
   * one-limb {@code IN}). Anything else (a larger dividend, a differing-sign
   * flooring modulus, an unknown operator) fails closed to the existing
   * {@link BigNatOps} chain, so outputs are bit-identical on every input.
   * Aliased remainders ({@code r = a}) publish no new charge, matching the
   * same-length alias precedent in {@link BigNatOps#integerQuotRem}; fresh
   * quotients box (and charge) normally through {@link BigNatOps#boxIS}.
   */
  private static Con evalDivShort(
      Fiber f, int binOp, Con ca, Con cb, long oa, long ob,
      Info isInfo, Info ipInfo, Info inInfo) {
    int sa = signOf(ca, isInfo, ipInfo);
    int sb = signOf(cb, isInfo, ipInfo);
    ByteArray ba = null;
    ByteArray bb = null;
    int ea = 1;
    int eb = 1;
    long ua = 0L;
    long ub = 0L;
    // Deferred-loan probe: each wide side's trimmed limb count rides the
    // packed validation observation (See Note [Single-pass canonical
    // validation]) -- no magnitude fetch, no second trim walk.
    // Limb values are fetched only for the leg that decides the answer:
    // the single-word leg reads one limb per wide side, the |a| <= |b|
    // shortcut is decided by limb counts when they differ, and only an
    // equal-length compare inside evalDivMagShort needs the limbs. The
    // old shape fetched limbsDirect for both wide sides up front, so an
    // unequal-length fallback -- the common multi-limb profile shape --
    // paid two magnitude copies (limbsOf loan walks on pinned backings)
    // just to decline. Bit-identical outputs, declines, and charges.
    if (ca.info == isInfo) {
      ua = unsignedAbs(((Con.W1) ca).w0);
    } else {
      ba = (ByteArray) ((Con.R1) ca).r0;
      ea = (int) oa;
      if (ea == 0) {
        return null;
      }
    }
    if (cb.info == isInfo) {
      ub = unsignedAbs(((Con.W1) cb).w0);
    } else {
      bb = (ByteArray) ((Con.R1) cb).r0;
      eb = (int) ob;
      if (eb == 0) {
        return null;
      }
    }
    if (ea == 1 && eb == 1) {
      if (ba != null) {
        ua = singleLimb(ba);
      }
      if (bb != null) {
        ub = singleLimb(bb);
      }
      return evalDivSingleWord(f, binOp, sa, sb, ua, ub, isInfo, ipInfo, inInfo);
    }
    return evalDivMagShort(f, binOp, ca, sa, sb, ea, eb, ba, bb, isInfo);
  }

  /**
   * The one effective limb of a validated wide operand known to trim to
   * a single limb: the unpinned {@code words[]} view when present, else
   * exactly one {@code readInt64(0)} -- never a whole-backing copy of a
   * possibly padded pinned array just to read limb zero. Read-only.
   */
  private static long singleLimb(ByteArray ba) {
    long[] w = ba.wordsIfUnpinned();
    return w != null && w.length > 0 ? w[0] : ba.readInt64(0);
  }

  /**
   * Top-down unsigned compare of two trimmed wide magnitudes of equal
   * effective length {@code n}, over zero-copy unpinned views when both
   * sides offer one; otherwise one {@link BigNatOps#limbsDirect} loan
   * per side (a snapshot copy only on the pinned lane) taken here, at
   * the only point an equal-length compare actually needs the limbs.
   * No per-limb volatile reads on the unpinned lane.
   */
  private static int compareWideEqual(ByteArray ba, ByteArray bb, int n) {
    long[] wa = ba.wordsIfUnpinned();
    long[] wb = bb.wordsIfUnpinned();
    if (wa != null && wb != null && wa.length >= n && wb.length >= n) {
      return compareEqualLimbs(wa, wb, n);
    }
    return compareEqualLimbs(BigNatOps.limbsDirect(ba), BigNatOps.limbsDirect(bb), n);
  }

  /** Unsigned single-word division with exact GHC truncation/floor semantics. */
  private static Con evalDivSingleWord(
      Fiber f, int binOp, int sa, int sb, long ua, long ub,
      Info isInfo, Info ipInfo, Info inInfo) {
    if (ub == 0L) {
      return null;
    }
    // w281-s4a: one hardware division: the remainder is an exact
    // multiply-subtract (qmag*ub <= ua < 2^64, so the product never wraps).
    long qmag = Long.divideUnsigned(ua, ub);
    long rmag = ua - qmag * ub;
    boolean qneg = (sa < 0) != (sb < 0);
    return switch (binOp) {
      case QUOT -> boxSignedMag(f, qmag != 0L && qneg, qmag, isInfo, ipInfo, inInfo);
      case REM -> boxSignedMag(f, sa < 0 && rmag != 0L, rmag, isInfo, ipInfo, inInfo);
      case DIV, MOD -> {
        if (rmag == 0L || sa == sb || sa == 0) {
          yield binOp == DIV
              ? boxSignedMag(f, qmag != 0L && qneg, qmag, isInfo, ipInfo, inInfo)
              : boxSignedMag(f, sa < 0 && rmag != 0L, rmag, isInfo, ipInfo, inInfo);
        }
        // Flooring adjust: the true quotient is negative, so it rounds one
        // further from zero (qmag + 1 cannot overflow: the adjust needs
        // ub >= 2, hence qmag <= (2^64 - 1) / 2) and the modulus takes the
        // divisor's sign with magnitude ub - rmag.
        yield binOp == DIV
            ? boxSignedMag(f, true, qmag + 1L, isInfo, ipInfo, inInfo)
            : boxSignedMag(f, sb < 0, ub - rmag, isInfo, ipInfo, inInfo);
      }
      default -> null;
    };
  }

  /**
   * Magnitude-shortcut division for {@code |a| <= |b|} with a multi-limb
   * side. Returns {@code null} (fail closed to {@link BigNatOps}) on a
   * larger dividend, a differing-sign flooring modulus (which needs a real
   * subtraction), or an unknown operator.
   */
  private static Con evalDivMagShort(
      Fiber f, int binOp, Con ca, int sa, int sb, int ea, int eb,
      ByteArray ba, ByteArray bb, Info isInfo) {
    int cmp;
    if (ea != eb) {
      cmp = Integer.compare(ea, eb);
    } else {
      // Equal effective lengths here are multi-limb on both sides (the
      // one-limb shape took the single-word leg), so both backings are
      // present; the null arm is the old defensive fail-closed.
      if (ba == null || bb == null) {
        return null;
      }
      cmp = compareWideEqual(ba, bb, ea);
    }
    if (cmp > 0) {
      return null;
    }
    if (cmp < 0) {
      return switch (binOp) {
        case QUOT -> BigNatOps.boxIS(f, 0L, isInfo);
        case REM -> ca;
        case DIV -> BigNatOps.boxIS(f, (sa == 0 || sa == sb) ? 0L : -1L, isInfo);
        case MOD -> (sa == 0 || sa == sb) ? ca : null;
        default -> null;
      };
    }
    if (sa == 0 || sb == 0) {
      return null;
    }
    return switch (binOp) {
      case QUOT, DIV -> BigNatOps.boxIS(f, sa == sb ? 1L : -1L, isInfo);
      case REM, MOD -> BigNatOps.boxIS(f, 0L, isInfo);
      default -> null;
    };
  }

  /**
   * Canonical pack of a sign plus an unsigned 64-bit magnitude: zero and
   * sub-{@code 2^63} magnitudes box as {@code IS} ({@code Long#MIN_VALUE}
   * included, never as a one-limb {@code IN}); larger magnitudes pack one
   * canonical limb under {@code IP}/{@code IN}. See Note [Single-word and
   * magnitude-shortcut division].
   */
  private static Con boxSignedMag(
      Fiber f, boolean neg, long mag, Info isInfo, Info ipInfo, Info inInfo) {
    if (mag == 0L) {
      return BigNatOps.boxIS(f, 0L, isInfo);
    }
    if ((mag & Long.MIN_VALUE) == 0L) {
      return BigNatOps.boxIS(f, neg ? -mag : mag, isInfo);
    }
    if (neg && mag == Long.MIN_VALUE) {
      return BigNatOps.boxIS(f, Long.MIN_VALUE, isInfo);
    }
    ByteArray ba = BigNatOps.pack(new long[] {mag}, 1);
    AllocationCharge.chargeAfterSuccess(f, 48L);
    return new Con.R1(neg ? inInfo : ipInfo, ba);
  }

  /**
   * Pair-answering twin of {@link #evalDivShort}. On success writes
   * {@code f.r[0] = q} / {@code f.r[1] = r} and returns {@code true} (a
   * successful truncating pair is remembered for the flooring derive, like
   * every other {@code integerQuotRem} lane); otherwise returns
   * {@code false} with the registers untouched. See Note [Single-word and
   * magnitude-shortcut division].
   */
  private static boolean evalPairShort(
      Fiber f, int pairOp, Con ca, Con cb, long oa, long ob,
      Info isInfo, Info ipInfo, Info inInfo) {
    if (pairOp != QUOT_REM && pairOp != DIV_MOD) {
      return false;
    }
    int sa = signOf(ca, isInfo, ipInfo);
    int sb = signOf(cb, isInfo, ipInfo);
    long[] la = null;
    long[] lb = null;
    int ea = 1;
    int eb = 1;
    long ua;
    long ub;
    if (ca.info == isInfo) {
      ua = unsignedAbs(((Con.W1) ca).w0);
    } else {
      ByteArray ba = (ByteArray) ((Con.R1) ca).r0;
      la = BigNatOps.limbsDirect(ba);
      ea = (int) oa;
      if (ea == 0) {
        return false;
      }
      ua = ea == 1 ? la[0] : 0L;
    }
    if (cb.info == isInfo) {
      ub = unsignedAbs(((Con.W1) cb).w0);
    } else {
      ByteArray bb = (ByteArray) ((Con.R1) cb).r0;
      lb = BigNatOps.limbsDirect(bb);
      eb = (int) ob;
      if (eb == 0) {
        return false;
      }
      ub = eb == 1 ? lb[0] : 0L;
    }
    if (ea == 1 && eb == 1) {
      return evalPairSingleWord(f, pairOp, ca, cb, sa, sb, ua, ub, isInfo, ipInfo, inInfo);
    }
    int cmp;
    if (ea != eb) {
      cmp = Integer.compare(ea, eb);
    } else {
      if (la == null || lb == null) {
        return false;
      }
      cmp = compareEqualLimbs(la, lb, ea);
    }
    if (cmp > 0) {
      return false;
    }
    return evalPairShortMag(f, pairOp, ca, cb, sa, sb, cmp, isInfo);
  }

  /**
   * Magnitude-decided pair arms for {@code |a| <= |b|} (See Note [Single-word
   * and magnitude-shortcut division]). B3 outline: this cold-by-shape tail
   * (multi-limb compare decided) lives out of line so {@link #evalPairShort}
   * stays under the C2 {@code FreqInlineSize} budget. Reached only with
   * {@code cmp <= 0}; the {@code cmp < 0} arms answer {@code (0, a)} for the
   * truncating pair (flooring to {@code (0, a)} on same signs, {@code q = -1}
   * with a delegated modulus on differing signs) and the {@code cmp == 0}
   * arms answer {@code (|q| = 1, r = 0)}. Bit-identical to the inline arms
   * on every input.
   */
  private static boolean evalPairShortMag(
      Fiber f, int pairOp, Con ca, Con cb, int sa, int sb, int cmp, Info isInfo) {
    if (cmp < 0) {
      if (pairOp == QUOT_REM) {
        Con q = BigNatOps.boxIS(f, 0L, isInfo);
        f.r[0] = q;
        f.r[1] = ca;
        BigNatOps.noteQuotRemPair(ca, cb, q, ca);
        return true;
      }
      if (sa == 0 || sa == sb) {
        f.r[0] = BigNatOps.boxIS(f, 0L, isInfo);
        f.r[1] = ca;
        return true;
      }
      return false;
    }
    if (sa == 0 || sb == 0) {
      return false;
    }
    Con q = BigNatOps.boxIS(f, sa == sb ? 1L : -1L, isInfo);
    Con r = BigNatOps.boxIS(f, 0L, isInfo);
    f.r[0] = q;
    f.r[1] = r;
    if (pairOp == QUOT_REM) {
      BigNatOps.noteQuotRemPair(ca, cb, q, r);
    }
    return true;
  }

  /** Unsigned single-word pair with exact GHC truncation/floor semantics. */
  private static boolean evalPairSingleWord(
      Fiber f, int pairOp, Con ca, Con cb, int sa, int sb, long ua, long ub,
      Info isInfo, Info ipInfo, Info inInfo) {
    if (ub == 0L) {
      return false;
    }
    // w281-s4a: one hardware division: the remainder is an exact
    // multiply-subtract (qmag*ub <= ua < 2^64, so the product never wraps).
    long qmag = Long.divideUnsigned(ua, ub);
    long rmag = ua - qmag * ub;
    boolean qneg = (sa < 0) != (sb < 0);
    if (pairOp == QUOT_REM) {
      Con q = boxSignedMag(f, qmag != 0L && qneg, qmag, isInfo, ipInfo, inInfo);
      Con r = boxSignedMag(f, sa < 0 && rmag != 0L, rmag, isInfo, ipInfo, inInfo);
      f.r[0] = q;
      f.r[1] = r;
      BigNatOps.noteQuotRemPair(ca, cb, q, r);
      return true;
    }
    if (rmag == 0L || sa == sb || sa == 0) {
      f.r[0] = boxSignedMag(f, qmag != 0L && qneg, qmag, isInfo, ipInfo, inInfo);
      f.r[1] = boxSignedMag(f, sa < 0 && rmag != 0L, rmag, isInfo, ipInfo, inInfo);
      return true;
    }
    f.r[0] = boxSignedMag(f, true, qmag + 1L, isInfo, ipInfo, inInfo);
    f.r[1] = boxSignedMag(f, sb < 0, ub - rmag, isInfo, ipInfo, inInfo);
    return true;
  }

  /**
   * Evaluated {@code integerQuotRem#} ({@code pairOp == 0}, truncating) or
   * {@code integerDivMod#} ({@code pairOp == 1}, flooring). On success packs
   * both results, writes {@code f.r[0] = q} and {@code f.r[1] = r}, and
   * returns {@code true}; the caller reads them with {@code f.takeR}. Any
   * unevaluated argument or zero divisor returns {@code false} with the
   * registers untouched.
   */
  public static boolean evalPairToScratch(
      Fiber f, int pairOp, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    return evalPairToScratchWorker(
        f, pairOp, a, b, isInfo, ipInfo, inInfo, Integer.MAX_VALUE, false);
  }

  /**
   * Bounded twin of {@link #evalPairToScratch} with the identical descriptor
   * for generated code that must not synchronously enter an expensive pair
   * division. A wide operand whose raw backing exceeds
   * {@link #EVAL_BINARY_RAW_LIMB_CAP} limbs declines inside {@link #obsOf}
   * before any trim walk (raw judged first, See Note [Bounded synchronous
   * binary entry]), and a padded wide operand (raw != effective limbs)
   * declines on the packed observation immediately after -- both before the
   * quotRem cache derive, any magnitude fetch, division, allocation charge,
   * or register write, so a decline leaves {@code f.r[0]}/{@code f.r[1]} and
   * the allocation counter untouched and the ordinary fallback runs instead.
   * Zero, unsupported, malformed, and inconsistent carriers decline exactly
   * as the unbounded entry. Canonical operands at or under the cap take the
   * identical worker, outputs, charges, and aliasing as
   * {@link #evalPairToScratch}; the packed observation is the only scan, so
   * the bounded leg adds no validation pass. See Note [Bounded pair entry].
   */
  public static boolean evalPairBoundedToScratch(
      Fiber f, int pairOp, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    return evalPairToScratchWorker(
        f, pairOp, a, b, isInfo, ipInfo, inInfo, EVAL_BINARY_RAW_LIMB_CAP, true);
  }

  /** True when a validated wide operand is padded (raw limbs != effective limbs). */
  private static boolean paddedWide(Con c, long obs, Info isInfo) {
    return c.info != isInfo && (int) (obs >>> 32) != (int) obs;
  }

  private static boolean evalPairToScratchWorker(
      Fiber f, int pairOp, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo,
      int rawCap, boolean requireCanonical) {
    if (pairOp != QUOT_REM && pairOp != DIV_MOD) {
      return false;
    }
    Con ca = BigNatOps.unwrapEvaluatedCon(a);
    long oa = obsOf(ca, isInfo, ipInfo, inInfo, rawCap);
    Con cb = BigNatOps.unwrapEvaluatedCon(b);
    long ob = obsOf(cb, isInfo, ipInfo, inInfo, rawCap);
    if (oa < 0L || ob < 0L) {
      return false;
    }
    // Bounded leg only: refuse padded wide operands on the packed
    // observation, before the cache derive below and every charging or
    // register-writing leg (See Note [Bounded pair entry]).
    if (requireCanonical && (paddedWide(ca, oa, isInfo) || paddedWide(cb, ob, isInfo))) {
      return false;
    }
    // W34Y: derive a DIV_MOD from the just-computed QUOT_REM on this exact
    // pair (the integer-divmod checkPair shape) before any division work;
    // the wide path below stores through BigNatOps.integerQuotRem.
    if (pairOp == DIV_MOD
        && BigNatOps.deriveDivModFromQuotRem(f, ca, cb, isInfo, ipInfo, inInfo)) {
      return true;
    }
    if (ca.info == isInfo && cb.info == isInfo) {
      // IS/IS pairs divide through the single shared unsigned single-word
      // leg (one hardware division either way, exact register-only
      // truncation/flooring with the MIN_VALUE-as-2^63 magnitude). The old
      // inline Java-division copy answered identically on every pair it
      // accepted and declined exactly where this leg answers (zero
      // divisors decline here; MIN_VALUE / -1 used to fall through to
      // evalPairWide, which reaches this same leg), so retiring the copy
      // keeps every output bit-identical while the two entries share one
      // division implementation that cannot drift.
      // See Note [Single-word and magnitude-shortcut division].
      long x = ((Con.W1) ca).w0;
      long y = ((Con.W1) cb).w0;
      return evalPairSingleWord(f, pairOp, ca, cb,
          Long.signum(x), Long.signum(y), unsignedAbs(x), unsignedAbs(y),
          isInfo, ipInfo, inInfo);
    }
    return evalPairWide(f, pairOp, ca, cb, oa, ob, isInfo, ipInfo, inInfo);
  }

  private static boolean evalPairWide(
      Fiber f, int pairOp, Con ca, Con cb, long oa, long ob,
      Info isInfo, Info ipInfo, Info inInfo) {
    // See Note [Single-word and magnitude-shortcut division]: exact
    // register-only pairs for single-word magnitudes and |a| <= |b|.
    if (evalPairShort(f, pairOp, ca, cb, oa, ob, isInfo, ipInfo, inInfo)) {
      return true;
    }
    if (standardTags(isInfo, ipInfo, inInfo)) {
      return pairOp == QUOT_REM
          ? BigNatOps.integerQuotRem(f, ca, cb, isInfo, ipInfo, inInfo)
          : BigNatOps.integerDivMod(f, ca, cb, isInfo, ipInfo, inInfo);
    }
    BigInteger ba = toBigInteger(ca, isInfo, inInfo);
    BigInteger bb = toBigInteger(cb, isInfo, inInfo);
    // B2: the non-standard-tags BigInteger fallback refused to divide by
    // zero by crashing; every other division leg (including the singles
    // fallback directly above) declines with registers untouched instead.
    if (bb.signum() == 0) {
      return false;
    }
    BigInteger[] qr = ba.divideAndRemainder(bb);
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (pairOp == DIV_MOD && r.signum() != 0 && ((r.signum() < 0) != (bb.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(bb);
    }
    f.r[0] = BigNatOps.packInteger(f, q, isInfo, ipInfo, inInfo);
    f.r[1] = BigNatOps.packInteger(f, r, isInfo, ipInfo, inInfo);
    return true;
  }

  /**
   * Three-way comparison of two evaluated {@code Integer} values, or {@code
   * Integer.MIN_VALUE} when either side is not an evaluated {@code IS}/
   * {@code IP}/{@code IN}. Zero allocation on every path: sign differences
   * decide in O(1), same-sign {@code IS} values compare as signed longs,
   * {@code IS} vs {@code IP}/{@code IN} decides by magnitude class, and
   * same-sign {@code IP}/{@code IN} values compare raw limbs directly.
   */
  public static int evalCompare(Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    // Direct IS/IS leg (w279-s1c): two W1 boxes with the exact IS info
    // compare as signed longs with no unwrap/trim walk at all.
    if (a instanceof Con.W1 wa && b instanceof Con.W1 wb
        && wa.info == isInfo && wb.info == isInfo) {
      return Long.compare(wa.w0, wb.w0);
    }
    Con ca = BigNatOps.unwrapEvaluatedCon(a);
    long oa = obsOf(ca, isInfo, ipInfo, inInfo, Integer.MAX_VALUE);
    Con cb = BigNatOps.unwrapEvaluatedCon(b);
    long ob = obsOf(cb, isInfo, ipInfo, inInfo, Integer.MAX_VALUE);
    if (oa < 0L || ob < 0L) {
      return Integer.MIN_VALUE;
    }
    boolean aSmall = ca.info == isInfo;
    boolean bSmall = cb.info == isInfo;
    if (aSmall && bSmall) {
      return Long.compare(((Con.W1) ca).w0, ((Con.W1) cb).w0);
    }
    int sa = signOf(ca, isInfo, ipInfo);
    int sb = signOf(cb, isInfo, ipInfo);
    if (sa != sb) {
      return Integer.compare(sa, sb);
    }
    if (aSmall != bSmall) {
      // Same non-zero sign, different magnitude classes: |IS| < 2^63 <= |IP| = |IN|,
      // except IS(Long.MIN_VALUE) whose magnitude is exactly 2^63 and can
      // equal (single-limb 2^63) or trail (multi-limb) the wide side; the
      // class shortcut would misorder (and asymmetrically misorder) that
      // edge, so decide it by an unsigned magnitude compare instead.
      long wSmall = aSmall ? ((Con.W1) ca).w0 : ((Con.W1) cb).w0;
      if (wSmall != Long.MIN_VALUE) {
        return sa > 0 ? (aSmall ? -1 : 1) : (aSmall ? 1 : -1);
      }
      Con wide = aSmall ? cb : ca;
      ByteArray ba = (ByteArray) ((Con.R1) wide).r0;
      long[] wl = BigNatOps.limbsDirect(ba);
      int cmpMag = (int) (aSmall ? ob : oa) != 1
          ? -1 : Long.compareUnsigned(Long.MIN_VALUE, wl[0]);
      int magCmpAB = aSmall ? cmpMag : -cmpMag;
      return sa > 0 ? magCmpAB : -magCmpAB;
    }
    int cmp = BigNatOps.compareRawLimbs(
        (ByteArray) ((Con.R1) ca).r0, (ByteArray) ((Con.R1) cb).r0);
    return sa > 0 ? cmp : -cmp;
  }

  /**
   * Evaluated {@code integerToWord#} ({@code cnvOp == 31}) and {@code
   * integerToInt#} ({@code cnvOp == 30}): identical low-64-bit
   * two's-complement truncation. {@code IS} reads the word; {@code IP}
   * reads the low limb; {@code IN} negates the low limb. Writes {@code f.w[0]}
   * and returns {@code true}, or {@code false} when unevaluated.
   */
  public static boolean evalToWord(
      Fiber f, int cnvOp, Object a, Info isInfo, Info ipInfo, Info inInfo) {
    if (cnvOp != TO_INT && cnvOp != TO_WORD) {
      return false;
    }
    Con c = unwrapValid(a, isInfo, ipInfo, inInfo);
    if (c == null) {
      return false;
    }
    long w;
    if (c.info == isInfo) {
      w = ((Con.W1) c).w0;
    } else {
      ByteArray ba = (ByteArray) ((Con.R1) c).r0;
      long lo = BigNatOps.limbsDirect(ba)[0];
      w = c.info == inInfo ? -lo : lo;
    }
    f.w[0] = w;
    return true;
  }

  /**
   * Note [Small-shift and float-conversion fast legs]
   *
   * <p>Register-only legs for the remaining hot {@code Integer} shapes the
   * {@code IS}/{@code IP}/{@code IN} medium path did not cover: {@code
   * integerShiftL#} / {@code integerShiftR#} on small values and {@code
   * Integer -> Double#} / {@code Float#} conversion. Tight recursive loops
   * (power ladders, factorial and Bernoulli recurrences, {@code fromIntegral}
   * lifts feeding floating-point kernels) hit these shapes per iteration;
   * routing them through the general limb kernels paid a {@link BigInteger}
   * conversion or a magnitude clone plus a scratch staging array per call
   * even when the answer is forced by one machine word.
   *
   * <p>Every leg is gated only on constructor class, exact {@code Info}
   * identity (via {@link #unwrapValid}, unlike the uncertified {@link
   * BigNatOps} shift entry), sign, effective limb count, and the unsigned
   * {@code 65536} shift-count cap shared with {@link BigNatOps}: no
   * benchmark, symbol, or value special-casing. A zero shift aliases the
   * immutable input. {@code IS} left shifts answer only on the round-trip
   * proof {@code (x << n) >> n == x}; single-limb wide shifts answer only
   * when the shifted magnitude still fits one limb (right shifts apply the
   * floor correction for {@code IN}); anything wider, any negative or
   * over-cap count, and any unevaluated argument declines ({@code null} /
   * {@code false}) to the normal imported call, so outputs are
   * bit-identical on every input and lazy forcing order is preserved.
   *
   * <p>Float conversions use the JVM's correctly rounded {@code long ->
   * double} / {@code float} widening for {@code IS} values and for
   * single-limb magnitudes below {@code 2^63} (the signed-positive limb
   * range, negated for {@code IN}); magnitudes at or above {@code 2^63}
   * and multi-limb values decline rather than risk an unsigned double
   * rounding. Results are written as raw bits to {@code f.w[0]} (the
   * {@link #evalToWord} scratch convention): the full 64-bit pattern for
   * {@code Double#}, the low 32 bits for {@code Float#}. No {@code IS}/
   * {@code IP}/{@code IN} wrapper, {@link BigInteger}, or limb array is
   * allocated on any accepted leg (the one-limb {@code IP}/{@code IN}
   * packs go through {@link #boxSignedMag}).
   */
  public static Con evalShiftOrNull(
      Fiber f, int shiftOp, Object a, long n, Info isInfo, Info ipInfo, Info inInfo) {
    if (shiftOp != SHIFT_L && shiftOp != SHIFT_R) {
      return null;
    }
    if (Long.compareUnsigned(n, 65536L) > 0) {
      return null;
    }
    Con c = BigNatOps.unwrapEvaluatedCon(a);
    long oc = obsOf(c, isInfo, ipInfo, inInfo, Integer.MAX_VALUE);
    if (oc < 0L) {
      return null;
    }
    if (n == 0L) {
      return c;
    }
    if (c.info == isInfo) {
      long x = ((Con.W1) c).w0;
      if (x == 0L) {
        return c;
      }
      if (shiftOp == SHIFT_R) {
        long r = n < 64L ? x >> n : (x < 0L ? -1L : 0L);
        return BigNatOps.boxIS(f, r, isInfo);
      }
      if (n >= 64L) {
        return null;
      }
      long r = x << n;
      return (r >> n) == x ? BigNatOps.boxIS(f, r, isInfo) : null;
    }
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    long[] limbs = BigNatOps.limbsDirect(ba);
    if ((int) oc != 1) {
      return null;
    }
    long mag = limbs[0];
    boolean neg = c.info == inInfo;
    if (shiftOp == SHIFT_R) {
      if (n >= 64L) {
        return BigNatOps.boxIS(f, neg ? -1L : 0L, isInfo);
      }
      long rmag = mag >>> n;
      if (neg && (mag & ((1L << n) - 1L)) != 0L) {
        rmag++;
      }
      return boxSignedMag(f, neg && rmag != 0L, rmag, isInfo, ipInfo, inInfo);
    }
    if (n >= 64L) {
      return null;
    }
    long rmag = mag << n;
    return (rmag >>> n) == mag
        ? boxSignedMag(f, neg, rmag, isInfo, ipInfo, inInfo) : null;
  }

  /**
   * Evaluated {@code Integer -> Double#} ({@code cnvOp == 32}) and {@code
   * Float#} ({@code 33}) conversion (See Note [Small-shift and
   * float-conversion fast legs]). Writes raw bits to {@code f.w[0]} and
   * returns {@code true}, or {@code false} (registers untouched) on any
   * unevaluated argument, unknown opcode, or wide magnitude outside the
   * exactly-convertible single-limb range.
   */
  public static boolean evalToFloat(
      Fiber f, int cnvOp, Object a, Info isInfo, Info ipInfo, Info inInfo) {
    if (cnvOp != TO_DOUBLE && cnvOp != TO_FLOAT) {
      return false;
    }
    Con c = BigNatOps.unwrapEvaluatedCon(a);
    long oc = obsOf(c, isInfo, ipInfo, inInfo, Integer.MAX_VALUE);
    if (oc < 0L) {
      return false;
    }
    long w;
    boolean neg = false;
    if (c.info == isInfo) {
      w = ((Con.W1) c).w0;
    } else {
      ByteArray ba = (ByteArray) ((Con.R1) c).r0;
      long[] limbs = BigNatOps.limbsDirect(ba);
      if ((int) oc != 1) {
        return false;
      }
      w = limbs[0];
      if (w < 0L) {
        return false;
      }
      neg = c.info == inInfo;
    }
    if (cnvOp == TO_DOUBLE) {
      double d = (double) w;
      f.w[0] = Double.doubleToRawLongBits(neg ? -d : d);
    } else {
      float fv = (float) w;
      f.w[0] = Float.floatToRawIntBits(neg ? -fv : fv);
    }
    return true;
  }

  /**
   * Evaluated {@code integerNegate} ({@code unaOp == 0}), {@code
   * integerAbs} ({@code 1}), {@code integerSignum} ({@code 2}), or {@code
   * null} to run the normal imported call. Zero {@link BigInteger} and zero
   * wrapper allocation on every hot leg.
   */
  public static Con evalUnaryOrNull(
      Fiber f, int unaOp, Object a, Info isInfo, Info ipInfo, Info inInfo) {
    Con c = BigNatOps.unwrapEvaluatedCon(a);
    long oc = obsOf(c, isInfo, ipInfo, inInfo, Integer.MAX_VALUE);
    if (oc < 0L) {
      return null;
    }
    if (c.info == isInfo) {
      long w = ((Con.W1) c).w0;
      if (unaOp == SIGNUM) {
        return BigNatOps.boxIS(f, Long.signum(w), isInfo);
      }
      if (unaOp == ABS) {
        if (w >= 0L) {
          return c;
        }
        if (w == Long.MIN_VALUE) {
          return BigNatOps.packInteger(f, TWO_POW_63, isInfo, ipInfo, inInfo);
        }
        return BigNatOps.boxIS(f, -w, isInfo);
      }
      if (unaOp == NEGATE) {
        if (w == Long.MIN_VALUE) {
          return BigNatOps.packInteger(f, TWO_POW_63, isInfo, ipInfo, inInfo);
        }
        return BigNatOps.boxIS(f, -w, isInfo);
      }
      return null;
    }
    boolean positive = c.info == ipInfo;
    if (unaOp == SIGNUM) {
      return BigNatOps.boxIS(f, positive ? 1L : -1L, isInfo);
    }
    if (unaOp == ABS) {
      if (positive) {
        return c;
      }
      Con out = new Con.R1(ipInfo, ((Con.R1) c).r0);
      AllocationCharge.chargeAfterSuccess(f, 24L);
      return out;
    }
    if (unaOp == NEGATE) {
      ByteArray limbs = (ByteArray) ((Con.R1) c).r0;
      if (positive && isExactlyTwoPow63(limbs, oc)) {
        return BigNatOps.boxIS(f, Long.MIN_VALUE, isInfo);
      }
      Con out = new Con.R1(positive ? inInfo : ipInfo, limbs);
      AllocationCharge.chargeAfterSuccess(f, 24L);
      return out;
    }
    return null;
  }

  /**
   * True when the limb array holds exactly the magnitude 2^63. B3I:
   * single-decode (general buffer sizing, zero workload special-casing):
   * the old shape paid two {@code limbsDirect} fetches plus one trim walk;
   * one fetch plus one walk decides identically on every input.
   */
  private static boolean isExactlyTwoPow63(ByteArray limbs, long obs) {
    if ((int) obs != 1) {
      return false;
    }
    long[] w = BigNatOps.limbsDirect(limbs);
    return w[0] == Long.MIN_VALUE;
  }

  /**
   * Evaluated {@code integerGcd}, or {@code null} to run the normal
   * imported call. Total (never raises, never diverges): {@code gcd(x, 0)
   * == abs(x)}, {@code gcd(0, 0) == 0}, always non-negative. The small
   * leg runs a pure 64-bit binary GCD with zero {@link BigInteger}
   * allocation; either side being {@link Long#MIN_VALUE} (whose magnitude
   * needs the {@code 2^63} {@code IP} packing) takes the wide leg, which
   * delegates to {@link BigNatOps#integerGcd} with exact {@code f.r[0]}
   * restoration (INV-HEAP-002). A decline ({@code null}) on any
   * unevaluated argument preserves exact lazy forcing order.
   */
  public static Con evalGcdOrNull(
      Fiber f, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    Con ca = BigNatOps.unwrapEvaluatedCon(a);
    long oa = obsOf(ca, isInfo, ipInfo, inInfo, Integer.MAX_VALUE);
    Con cb = BigNatOps.unwrapEvaluatedCon(b);
    long ob = obsOf(cb, isInfo, ipInfo, inInfo, Integer.MAX_VALUE);
    if (oa < 0L || ob < 0L) {
      return null;
    }
    return evalGcdValidated(f, ca, cb, oa, ob, isInfo, ipInfo, inInfo);
  }

  /** GCD body on already-validated constructors and packed observations. */
  private static Con evalGcdValidated(
      Fiber f, Con ca, Con cb, long oa, long ob, Info isInfo, Info ipInfo, Info inInfo) {
    if (ca.info == isInfo && cb.info == isInfo) {
      long x = ((Con.W1) ca).w0;
      long y = ((Con.W1) cb).w0;
      if (x != Long.MIN_VALUE && y != Long.MIN_VALUE) {
        long ax = x < 0L ? -x : x;
        long ay = y < 0L ? -y : y;
        return BigNatOps.boxIS(f, BigNatOps.gcdWordUnsigned(ax, ay), isInfo);
      }
    }
    // See Note [Zero, unit, and single-limb GCD fast paths].
    Con fast = evalGcdFast(f, ca, cb, oa, ob, isInfo, ipInfo, inInfo);
    if (fast != null) {
      return fast;
    }
    // Boundedness (see Note [Integer fast calls] in the production
    // lowerer): past the pure-limb Stein cap the delegated
    // BigNatOps.integerGcd chain falls back to an unbounded
    // BigInteger.gcd, which must not run synchronously inside a
    // fast call. Decline instead; the general imported call owns
    // arbitrarily large operands. The zero/unit/equal fast legs
    // above already answered every large shape they decide, so
    // this guard only ever declines the unbounded remainder.
    // Threshold mirrors BigNatOps' GCD_LIMB_CAP (1024 limbs).
    if ((int) oa > 1024 || (int) ob > 1024) {
      return null;
    }
    Object savedR0 = f.r[0];
    boolean ok = BigNatOps.integerGcd(f, ca, cb, isInfo, ipInfo, inInfo);
    Object res = ok ? f.r[0] : null;
    f.r[0] = savedR0;
    return res instanceof Con con ? con : null;
  }

  /**
   * Note [Zero, unit, and single-limb GCD fast paths]
   *
   * <p>Every exact-arithmetic {@code Ratio} normalization divides by
   * {@code gcd(num, den)}, and the textbook recurrences behind the
   * {@code bernoulli} family reduce against small or repeated
   * magnitudes on almost every step (absorbing zeros from empty
   * products, unit denominators from {@code fromIntegral} lifts, and
   * single-limb cofactors from factorial quotients). Routing all of
   * those through {@link BigNatOps#integerGcd} pays two full
   * magnitude clones plus the pure-limb Stein loop (or a {@link
   * java.math.BigInteger} fallback) per call even when the answer is
   * forced by one operand alone.
   *
   * <p>This lane answers those shapes with zero clones and zero {@link
   * java.math.BigInteger} allocation: a zero operand answers {@code
   * abs} of the other side (aliasing canonical non-negative inputs,
   * sharing the backing under a fresh positive constructor for
   * negative wide inputs, exactly like {@link #evalUnaryOrNull}'s
   * {@code ABS} leg); a unit-magnitude operand forces {@code IS(1)};
   * equal magnitudes answer {@code abs}; and pairs whose magnitudes
   * both fit in one unsigned word (every {@code IS} value, {@code
   * Long#MIN_VALUE} included as the unsigned magnitude {@code 2^63},
   * plus single-effective-limb wide values) run the pure 64-bit
   * unsigned binary GCD ({@link BigNatOps#gcdWordUnsigned}) straight
   * into the small box or a single-limb pack.
   *
   * <p>Gating is only on signs, zero, unit magnitude, magnitude
   * equality, and single-limb shape: no benchmark, symbol, width, or
   * value special-casing, so every caller (Ratio normalization,
   * {@code integerGcd} call sites, and synthetic checks alike) takes
   * the same legs. A miss returns {@code null} and the caller runs
   * the exact existing {@link BigNatOps#integerGcd} chain, so outputs
   * are bit-identical on every input.
   */
  private static Con evalGcdFast(
      Fiber f, Con ca, Con cb, long oa, long ob, Info isInfo, Info ipInfo, Info inInfo) {
    boolean aSmall = ca.info == isInfo;
    boolean bSmall = cb.info == isInfo;
    long wa = aSmall ? ((Con.W1) ca).w0 : 0L;
    long wb = bSmall ? ((Con.W1) cb).w0 : 0L;
    // Absorbing zeros: gcd(0, x) == abs(x). Wide values are never zero
    // (unwrapValid enforces a non-zero effective limb count), so only
    // the IS legs can hit.
    if (aSmall && wa == 0L) {
      return absOf(f, cb, isInfo, ipInfo, inInfo);
    }
    if (bSmall && wb == 0L) {
      return absOf(f, ca, isInfo, ipInfo, inInfo);
    }
    // Single decode per wide side: backing fetch plus one trim walk.
    long[] la = null;
    long[] lb = null;
    int ea = 0;
    int eb = 0;
    if (!aSmall) {
      ByteArray ba = (ByteArray) ((Con.R1) ca).r0;
      la = BigNatOps.limbsDirect(ba);
      ea = (int) oa;
    }
    if (!bSmall) {
      ByteArray bb = (ByteArray) ((Con.R1) cb).r0;
      lb = BigNatOps.limbsDirect(bb);
      eb = (int) ob;
    }
    // Unit magnitudes: gcd(1, x) == gcd(x, 1) == 1.
    Con unit = evalGcdFastUnit(f, aSmall, bSmall, wa, wb, la, lb, ea, eb, isInfo);
    if (unit != null) {
      return unit;
    }
    // Equal magnitudes: gcd(x, x) == gcd(x, -x) == abs(x). A both-small
    // pair reaching here holds a Long.MIN_VALUE side (every other
    // both-small shape left through the 64-bit leg above); the
    // single-word leg below answers it exactly, so no equal-magnitude
    // shortcut is needed on that shape.
    Con eq = evalGcdFastEqual(
        f, ca, aSmall, bSmall, wa, wb, la, lb, ea, eb, isInfo, ipInfo, inInfo);
    if (eq != null) {
      return eq;
    }
    // w280: 1-2 limb pairs (at least one side genuinely 2-limb wide, or
    // a wide side against a small side) ride the register-only 128-bit
    // GCD lane before the single-word tail declines them to the exact
    // BigNatOps chain (two magnitude clones + Stein loop). Zero clones,
    // zero temporary arrays; single-word pairs keep the word tail.
    Con wide = evalGcdFast128(f, aSmall, bSmall, wa, wb, la, lb, ea, eb, isInfo, ipInfo);
    if (wide != null) {
      return wide;
    }
    // Single-word pairs: both magnitudes fit in one unsigned word, so
    // the register-only unsigned binary GCD decides with zero clones
    // and zero wrapper allocation. Zero, unit, and equal shapes already
    // returned, but the leg below stays total (fail-closed single-limb
    // pack when the mathematical result needs the full 64-bit range).
    return evalGcdFastWord(f, aSmall, bSmall, wa, wb, la, lb, ea, eb, isInfo, ipInfo);
  }

  /**
   * Unit-magnitude GCD leg (See Note [Zero, unit, and single-limb GCD fast
   * paths]). B3 outline: this cold-by-shape arm lives out of line for the
   * same inline budget. Answers {@code IS(1)} when either side has unit
   * magnitude, or {@code null} (the caller continues to the
   * equal-magnitude leg). Bit-identical to the inline arm on every input.
   */
  private static Con evalGcdFastUnit(
      Fiber f, boolean aSmall, boolean bSmall, long wa, long wb,
      long[] la, long[] lb, int ea, int eb, Info isInfo) {
    boolean aOne = aSmall ? (wa == 1L || wa == -1L) : (ea == 1 && la[0] == 1L);
    boolean bOne = bSmall ? (wb == 1L || wb == -1L) : (eb == 1 && lb[0] == 1L);
    if (aOne || bOne) {
      return BigNatOps.boxIS(f, 1L, isInfo);
    }
    return null;
  }

  /**
   * Equal-magnitude GCD leg (See Note [Zero, unit, and single-limb GCD fast
   * paths]). B3 outline: this cold-by-shape arm lives out of line so {@link
   * #evalGcdFast} stays under the C2 {@code FreqInlineSize} budget. Answers
   * {@code abs} of either side on a magnitude match, or {@code null} when
   * the magnitudes differ (the caller continues to the single-word tail).
   * The both-wide compare rides the shared {@link #compareEqualLimbs} scan;
   * bit-identical to the inline arms on every input.
   */
  private static Con evalGcdFastEqual(
      Fiber f, Con ca, boolean aSmall, boolean bSmall,
      long wa, long wb, long[] la, long[] lb, int ea, int eb,
      Info isInfo, Info ipInfo, Info inInfo) {
    if (!aSmall && !bSmall) {
      if (ea == eb && compareEqualLimbs(la, lb, ea) == 0) {
        return absOf(f, ca, isInfo, ipInfo, inInfo);
      }
    } else if (aSmall && !bSmall) {
      if (eb == 1 && lb[0] == unsignedAbs(wa)) {
        return absOf(f, ca, isInfo, ipInfo, inInfo);
      }
    } else if (!aSmall && bSmall) {
      if (ea == 1 && la[0] == unsignedAbs(wb)) {
        return absOf(f, ca, isInfo, ipInfo, inInfo);
      }
    }
    return null;
  }

  /**
   * Single-word GCD tail (See Note [Zero, unit, and single-limb GCD fast
   * paths]). B3 outline: the register-only unsigned binary GCD plus the
   * fail-closed single-limb pack live out of line for the same inline
   * budget. Answers the GCD for pairs whose magnitudes both fit in one
   * unsigned word, or {@code null} when a side needs more than one limb
   * (the caller falls through to the exact {@link BigNatOps} chain).
   * Bit-identical to the inline tail on every input.
   */
  private static Con evalGcdFastWord(
      Fiber f, boolean aSmall, boolean bSmall, long wa, long wb,
      long[] la, long[] lb, int ea, int eb, Info isInfo, Info ipInfo) {
    boolean aWord = aSmall || ea == 1;
    boolean bWord = bSmall || eb == 1;
    if (!aWord || !bWord) {
      return null;
    }
    long ua = aSmall ? unsignedAbs(wa) : la[0];
    long ub = bSmall ? unsignedAbs(wb) : lb[0];
    long g = BigNatOps.gcdWordUnsigned(ua, ub);
    if (g >= 0L) {
      return BigNatOps.boxIS(f, g, isInfo);
    }
    ByteArray ba = BigNatOps.pack(new long[] {g}, 1);
    AllocationCharge.chargeAfterSuccess(f, 48L);
    return new Con.R1(ipInfo, ba);
  }

  /**
   * w280: 128-bit GCD arm (See Note [Zero, unit, and single-limb GCD fast
   * paths]). Answers when both magnitudes fit in two limbs and at least
   * one side is genuinely 2-limb (smaller shapes keep the word tail
   * below, bit-identical either way); otherwise {@code null}. Magnitudes
   * decode into scalar (hi:lo) pairs straight from the borrowed limb
   * views / small words — zero clones, zero temporary arrays — and the
   * register-only {@link BigNatOps#gcd128Con} core boxes the answer.
   */
  private static Con evalGcdFast128(
      Fiber f, boolean aSmall, boolean bSmall, long wa, long wb,
      long[] la, long[] lb, int ea, int eb, Info isInfo, Info ipInfo) {
    boolean a2 = aSmall || ea == 2;
    boolean b2 = bSmall || eb == 2;
    boolean aLe2 = aSmall || ea <= 2;
    boolean bLe2 = bSmall || eb <= 2;
    if (!aLe2 || !bLe2 || !(a2 && !aSmall || b2 && !bSmall)) {
      return null;
    }
    long a1 = aSmall ? 0L : (ea > 1 ? la[1] : 0L);
    long a0 = aSmall ? unsignedAbs(wa) : la[0];
    long b1 = bSmall ? 0L : (eb > 1 ? lb[1] : 0L);
    long b0 = bSmall ? unsignedAbs(wb) : lb[0];
    return BigNatOps.gcd128Con(f, a1, a0, b1, b0, isInfo, ipInfo);
  }

  /** Unsigned magnitude of a small word as an unsigned 64-bit pattern. */
  private static long unsignedAbs(long w) {
    return w == Long.MIN_VALUE ? Long.MIN_VALUE : (w < 0L ? -w : w);
  }

  /**
   * Top-down unsigned scan of two equal-length trimmed limb views (both
   * non-null). B3: the single shared scan for the three magnitude compares
   * ({@link #evalDivMagShort}, {@link #evalPairShort}, {@link #evalGcdFast});
   * the old shape paid one inline loop per leg, keeping the two larger legs
   * over the C2 {@code FreqInlineSize} budget. Pure function of its
   * arguments; identical answers on every input.
   */
  private static int compareEqualLimbs(long[] la, long[] lb, int n) {
    for (int i = n - 1; i >= 0; i--) {
      int c = Long.compareUnsigned(la[i], lb[i]);
      if (c != 0) {
        return c;
      }
    }
    return 0;
  }

  /**
   * Non-negative image of a validated {@code Integer} constructor: {@code
   * IS} answers the constructor itself, a boxed negation, or the {@code
   * 2^63} pack; {@code IP} aliases itself; {@code IN} shares the input
   * backing under a fresh positive constructor (the {@code ABS} ownership
   * split). Returns {@code null} on a non-{@code IS/IP/IN} tag so the
   * caller falls back to the exact existing chain.
   */
  private static Con absOf(Fiber f, Con c, Info isInfo, Info ipInfo, Info inInfo) {
    if (c.info == isInfo) {
      long w = ((Con.W1) c).w0;
      if (w >= 0L) {
        return c;
      }
      if (w == Long.MIN_VALUE) {
        return BigNatOps.packInteger(f, TWO_POW_63, isInfo, ipInfo, inInfo);
      }
      return BigNatOps.boxIS(f, -w, isInfo);
    }
    if (c.info == ipInfo) {
      return c;
    }
    if (c.info == inInfo) {
      Con out = new Con.R1(ipInfo, ((Con.R1) c).r0);
      AllocationCharge.chargeAfterSuccess(f, 24L);
      return out;
    }
    return null;
  }

  /**
   * Infallible {@code integerFromWord#}: non-negative words box as {@code
   * IS}; words with the high bit set (unsigned {@code >= 2^63}) pack a
   * single limb as {@code IP}.
   */
  public static Con evalFromWord(Fiber f, long w, Info isInfo, Info ipInfo) {
    if (w >= 0L) {
      return BigNatOps.boxIS(f, w, isInfo);
    }
    ByteArray ba = BigNatOps.pack(new long[] {w}, 1);
    AllocationCharge.chargeAfterSuccess(f, 48L);
    return new Con.R1(ipInfo, ba);
  }

  /*
   * Note [Direct static Integer entries without temporary closures]
   *
   * <p>w279-s1c ({@code integer-divmod} Phase-2 perf): direct
   * {@code invokestatic}-shaped entries for the hot shapes so a caller that
   * already holds primitive payloads (an {@code IS} word, a {@code Word#}
   * payload, or a scalarized unboxed local) never allocates temporary
   * {@code Integer} boxes just to unbox them again inside the fast path.
   * {@link #compareIS}, {@link #evalBinaryIS}, and {@link #evalPairIS} take
   * raw {@code long} payloads; the named boxed entries
   * ({@link #compareInteger}, {@link #andInteger}, {@link #orInteger},
   * {@link #xorInteger}, {@link #quotRemInteger}, {@link #divModInteger})
   * are thin direct delegations to {@link #evalCompare},
   * {@link #evalBinaryOrNull}, and {@link #evalPairToScratch}, so every
   * decline (unevaluated argument, zero divisor, unknown opcode, overflow)
   * and every allocation charge is exactly the existing medium-path
   * behaviour. The primitive pair entry does not seed the
   * quotRem-to-divMod derive cache: it has no input boxes to key on, and
   * skipping the note leaves that cache untouched rather than poisoned.
   */
  /** Signed three-way compare of two raw {@code IS} payloads. */
  public static int compareIS(long x, long y) {
    return Long.compare(x, y);
  }

  /** Three-way {@code compareInteger}; {@code Integer.MIN_VALUE} declines. */
  public static int compareInteger(Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    return evalCompare(a, b, isInfo, ipInfo, inInfo);
  }

  /** Direct {@code IS op IS} on raw payloads; {@code null} declines like {@link #evalBinaryOrNull}. */
  public static Con evalBinaryIS(Fiber f, int binOp, long x, long y, Info isInfo) {
    // No wide descriptors on this raw-payload entry: overflow results
    // needing an IP/IN pack decline (null), exactly as before w287-e15.
    return evalBinarySmall(f, binOp, x, y, isInfo, null, null);
  }

  /**
   * {@code IS(scalar) * boxed} with the scalar operand held unboxed, or
   * {@code null} to run the normal imported call (See Note [Scalar-word
   * multiply without input box] in {@code BigNatOps}). Answers exactly
   * what {@link #evalBinaryOrNull}{@code (f, MUL, IS(scalar), boxed, ...)}
   * answers -- same canonical result, same alias legs, same allocation
   * charge -- except that no {@code IS(scalar)} box is constructed or
   * charged here (that box, when a caller chooses to make one, is the
   * caller's own allocation). The boxed operand is certified by the
   * same single-pass {@link #obsOf} proof and raw-limb cap as the
   * binary entry; any miss (unevaluated thunk, foreign or mismatched
   * descriptor, malformed or zero wide backing, oversized backing)
   * declines before any allocation, charge, or register write, so a
   * decline has no observable effect.
   */
  public static Con evalMulScalarOrNull(
      Fiber f, long scalar, Object boxed, Info isInfo, Info ipInfo, Info inInfo) {
    if (isInfo == null) {
      return null;
    }
    Con cb = BigNatOps.unwrapEvaluatedCon(boxed);
    long ob = obsOf(cb, isInfo, ipInfo, inInfo, EVAL_BINARY_RAW_LIMB_CAP);
    if (ob < 0L) {
      return null;
    }
    if (cb.info == isInfo) {
      // IS * IS, including the 128-bit overflow pack, through the same
      // small leg (and charge) as the binary entry. An overflow with
      // no IP descriptor declines inside that leg before allocating.
      return evalBinarySmall(f, MUL, scalar, ((Con.W1) cb).w0, isInfo, ipInfo, inInfo);
    }
    if (standardTags(isInfo, ipInfo, inInfo)) {
      int bSign = cb.info == ipInfo ? 1 : -1;
      return BigNatOps.integerMulScalarWord(
          f, scalar, cb, bSign, (int) ob, isInfo, ipInfo, inInfo);
    }
    // Non-standard descriptors: the same BigInteger fallback the binary
    // entry's wide leg takes, on the scalar value directly.
    BigInteger product =
        BigInteger.valueOf(scalar).multiply(toBigInteger(cb, isInfo, inInfo));
    return BigNatOps.packInteger(f, product, isInfo, ipInfo, inInfo);
  }

  /** Direct {@code integerAnd} entry; {@code null} declines to the imported call. */
  public static Con andInteger(Fiber f, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    return evalBinaryOrNull(f, AND, a, b, isInfo, ipInfo, inInfo);
  }

  /** Direct {@code integerOr} entry; {@code null} declines to the imported call. */
  public static Con orInteger(Fiber f, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    return evalBinaryOrNull(f, OR, a, b, isInfo, ipInfo, inInfo);
  }

  /** Direct {@code integerXor} entry; {@code null} declines to the imported call. */
  public static Con xorInteger(Fiber f, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    return evalBinaryOrNull(f, XOR, a, b, isInfo, ipInfo, inInfo);
  }

  /**
   * Direct pair division on raw {@code IS} payloads (truncating for
   * {@link #QUOT_REM}, flooring for {@link #DIV_MOD}). Writes
   * {@code f.r[0] = q} / {@code f.r[1] = r} and returns {@code true}, or
   * {@code false} with registers untouched on a zero divisor or unknown
   * pair opcode. No input boxes are allocated or consulted.
   */
  public static boolean evalPairIS(
      Fiber f, int pairOp, long x, long y, Info isInfo, Info ipInfo, Info inInfo) {
    if (pairOp != QUOT_REM && pairOp != DIV_MOD) {
      return false;
    }
    long ub = unsignedAbs(y);
    if (ub == 0L) {
      return false;
    }
    int sa = Long.signum(x);
    int sb = Long.signum(y);
    long ua = unsignedAbs(x);
    // w281-s4a: one hardware division: the remainder is an exact
    // multiply-subtract (qmag*ub <= ua < 2^64, so the product never wraps).
    long qmag = Long.divideUnsigned(ua, ub);
    long rmag = ua - qmag * ub;
    boolean qneg = (sa < 0) != (sb < 0);
    if (pairOp == QUOT_REM || rmag == 0L || sa == sb || sa == 0) {
      f.r[0] = boxSignedMag(f, qmag != 0L && qneg, qmag, isInfo, ipInfo, inInfo);
      f.r[1] = boxSignedMag(f, sa < 0 && rmag != 0L, rmag, isInfo, ipInfo, inInfo);
      return true;
    }
    f.r[0] = boxSignedMag(f, true, qmag + 1L, isInfo, ipInfo, inInfo);
    f.r[1] = boxSignedMag(f, sb < 0, ub - rmag, isInfo, ipInfo, inInfo);
    return true;
  }

  /** Direct {@code integerQuotRem#} to scratch; {@code false} declines with registers untouched. */
  public static boolean quotRemInteger(
      Fiber f, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    return evalPairToScratch(f, QUOT_REM, a, b, isInfo, ipInfo, inInfo);
  }

  /** Direct {@code integerDivMod#} to scratch; {@code false} declines with registers untouched. */
  public static boolean divModInteger(
      Fiber f, Object a, Object b, Info isInfo, Info ipInfo, Info inInfo) {
    return evalPairToScratch(f, DIV_MOD, a, b, isInfo, ipInfo, inInfo);
  }
}
