// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.math.BigInteger;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Wave 16-4 checks for {@link BigNatOps}: cached {@link Info#chargeBytes},
 * the {@code boxIS} seam (INTLIKE {@code -128..255} shared-box hit plus the
 * exact allocCounter charge), inline-{@code IS} RTS paths for every
 * {@code Integer} op (including {@code Long.MIN_VALUE}/{@code Long.MAX_VALUE}
 * and the {@code IS}-to-{@code IP}/{@code IN} overflow boundaries),
 * {@code GHC.Internal.Real} ({@code Data.Ratio}) {@code reduce} /
 * {@code (%)} / {@code $wreduce} intrinsics (zero denominators decline so
 * {@code RatioZeroDenominatorError} still raises from STG, negative
 * denominators flip, {@code Long.MIN_VALUE} and large {@code IP}/
 * {@code IN} shapes run the pure-limb {@code BigNat} GCD plus quotient
 * path), the explicit-cap show overloads ({@code 10,000}-digit {@code
 * show} stays on the fast D&amp;C path and matches {@link
 * BigInteger#toString()} through the explicit cap, while the default
 * 2048-byte cap still refuses with registers and allocation counter
 * untouched and non-canonical zero-padded backings always refuse, with
 * exact per-chunk {@code allocLimitEnabled} charging), 1-4 limb scalar fast paths and the
 * fused {@code mulMod}/{@code powMod} for 1-4 limb moduli (all against a
 * {@link BigInteger} oracle, used only inside this test), and a
 * benchmark-only unshipped {@code libgmp} {@code mpn_*} FFM A/B headroom
 * probe (pure-JVM {@code BigNatOps} remains the sole shipped
 * implementation; the probe never fails the suite).
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -cp <classes>
 * ghcjvm.rts.Wave16BigNatAndRatioCheck}. Prints one deterministic summary
 * line plus the A/B table; any failure throws.
 */
@SuppressWarnings("restricted")
public final class Wave16BigNatAndRatioCheck {
  private Wave16BigNatAndRatioCheck() {}

  private static int checks;

  /** Downcall-result sink so benchmark calls are not dead code. */
  private static volatile long sink;

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();
  private static final long SENTINEL_W = 0x123456789abcdef0L;
  private static final long SENTINEL_W2 = 0x0fedcba987654321L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave16BigNatAndRatioCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static Info linkedInfo(String name, int tag, byte[] reps, String[] sems) {
    Info info = Info.constructor(name, tag, reps, sems);
    int ptrs = 0;
    for (String s : sems) {
      if (s.equals("lifted") || s.equals("unlifted") || s.equals("boxed")) {
        ptrs++;
      }
    }
    int sizeWords = HeapClosureOps.constructorSizeWords(info);
    int nonptrWords = sizeWords - HeapClosureOps.HEADER_WORDS - ptrs;
    info.attachHeapInfo(new Info.HeapInfo(Addr.nullAddr(), Addr.nullAddr(),
        Info.constrNativeType(ptrs, nonptrWords), tag - 1, ptrs, nonptrWords,
        HeapClosureOps.fieldOffsets(info)));
    return info;
  }

  private static final Info INFO_IS =
      linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info INFO_IP =
      linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_IN =
      linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_CONS = linkedInfo(":", 2,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  private static final Info INFO_CHAR = linkedInfo("GHC.Internal.Types.C#", 1,
      new byte[] {Abi.REP_WORD}, new String[] {"word"});
  private static final Info INFO_RATIO = linkedInfo(":%", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});

  private static void armSentinels(Fiber f) {
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    f.w[0] = SENTINEL_W;
    f.w[1] = SENTINEL_W2;
  }

  private static void checkUntouched(String name, Fiber f) {
    check(name + "-r0-untouched", f.r[0] == SENTINEL_R);
    check(name + "-r1-untouched", f.r[1] == SENTINEL_R2);
    check(name + "-w0-untouched", f.w[0] == SENTINEL_W);
    check(name + "-w1-untouched", f.w[1] == SENTINEL_W2);
  }

  /** Canonical {@code BigNat#} for a non-negative value. */
  private static ByteArray bn(BigInteger v) {
    return BigNatOps.fromBigInteger(v);
  }

  /** Canonical (possibly untrimmed) raw limb array. */
  private static ByteArray raw(long... limbs) {
    ByteArray out = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) {
      out.writeInt64(i << 3, limbs[i]);
    }
    return out;
  }

  /** Check a {@code BigNat#} result equals the oracle with canonical shape. */
  private static void checkBigNat(String name, ByteArray got, BigInteger want) {
    check(name + "-value", BigNatOps.toBigInteger(got).equals(want));
    int n = got.length() >>> 3;
    if (want.signum() == 0) {
      check(name + "-zero-shape", n == 0);
    } else {
      check(name + "-nonzero-shape", n > 0 && got.readInt64((n - 1) << 3) != 0L);
    }
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, bn(v));
    }
    return new Con.R1(INFO_IN, bn(v.negate()));
  }

  private static BigInteger integerOf(Object c) {
    Con k = BigNatOps.unwrapEvaluatedCon(c);
    if (k instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    Con.R1 r = (Con.R1) k;
    ByteArray ba = (ByteArray) r.r0;
    BigInteger mag = BigNatOps.toBigInteger(ba);
    return k.info == INFO_IN ? mag.negate() : mag;
  }

  /**
   * Read a {@code [Char]} spine built on top of the caller-supplied
   * {@code tail} (the intrinsic links the tail without forcing it).
   */
  private static String listToString(Object list, Object tail) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    int guard = 0;
    while (cur != tail) {
      if (!(cur instanceof Con.R2 cell)) {
        throw new AssertionError("malformed [Char] spine element: " + cur);
      }
      Con ch = (Con) cell.r0;
      if (!(ch instanceof Con.W1 w)) {
        throw new AssertionError("non-C# cell: " + ch);
      }
      sb.append((char) w.w0);
      cur = cell.r1;
      if (++guard > 50_000_000) {
        throw new AssertionError("list spine cycle");
      }
    }
    return sb.toString();
  }

  /** All {@code C#} cells of a {@code [Char]} spine, head to tail. */
  private static List<Con> listChars(Object list, Object tail) {
    List<Con> out = new ArrayList<>();
    Object cur = list;
    int guard = 0;
    while (cur != tail) {
      if (!(cur instanceof Con.R2 cell)) {
        throw new AssertionError("malformed [Char] spine element: " + cur);
      }
      out.add((Con) cell.r0);
      cur = cell.r1;
      if (++guard > 50_000_000) {
        throw new AssertionError("list spine cycle");
      }
    }
    return out;
  }

  // ---------------------------------------------------------- chargeBytes

  private static void chargeBytes() {
    // The W16-6 formula: 8 * constructorSizeWords (one STG header word
    // plus packed payload words), byte-identical to the Codegen
    // per-constructor charge and the HeapClosureOps runtime query.
    // IS/IP/IN/C# carry one payload word (16 bytes); (:) and (:%) carry
    // two (24 bytes).
    check("chargeBytes-IS", INFO_IS.chargeBytes == 16L);
    check("chargeBytes-IP", INFO_IP.chargeBytes == 16L);
    check("chargeBytes-IN", INFO_IN.chargeBytes == 16L);
    check("chargeBytes-CONS", INFO_CONS.chargeBytes == 24L);
    check("chargeBytes-RATIO", INFO_RATIO.chargeBytes == 24L);
    check("chargeBytes-CHAR", INFO_CHAR.chargeBytes == 16L);
    // Parity with the runtime size query on every constructor fixture.
    check("chargeBytes-parity-IS",
        INFO_IS.chargeBytes == 8L * HeapClosureOps.constructorSizeWords(INFO_IS));
    check("chargeBytes-parity-IP",
        INFO_IP.chargeBytes == 8L * HeapClosureOps.constructorSizeWords(INFO_IP));
    check("chargeBytes-parity-IN",
        INFO_IN.chargeBytes == 8L * HeapClosureOps.constructorSizeWords(INFO_IN));
    check("chargeBytes-parity-CONS",
        INFO_CONS.chargeBytes == 8L * HeapClosureOps.constructorSizeWords(INFO_CONS));
    check("chargeBytes-parity-RATIO",
        INFO_RATIO.chargeBytes == 8L * HeapClosureOps.constructorSizeWords(INFO_RATIO));
    check("chargeBytes-parity-CHAR",
        INFO_CHAR.chargeBytes == 8L * HeapClosureOps.constructorSizeWords(INFO_CHAR));
    // Mixed reference/word fields: one pointer word plus one payload word,
    // one header word (24 bytes), again matching the runtime query.
    Info mixed = linkedInfo("T", 1, new byte[] {Abi.REP_REF, Abi.REP_INT},
        new String[] {"lifted", "int"});
    check("chargeBytes-mixed", mixed.chargeBytes == 24L);
    check("chargeBytes-parity-mixed",
        mixed.chargeBytes == 8L * HeapClosureOps.constructorSizeWords(mixed));
    // Non-constructor descriptors count entry widths instead of fields.
    Info thunkish = Info.thunk(null, 0, "t");
    check("chargeBytes-thunk", thunkish.chargeBytes == 16L);
    // Legacy descriptors without semantic tags keep the same packing on
    // raw lanes (one word here); the runtime size query still refuses
    // them instead of inferring semantics.
    Info legacy = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
    check("chargeBytes-legacy-formula", legacy.chargeBytes == 16L);
    boolean refused = false;
    try {
      HeapClosureOps.constructorSizeWords(legacy);
    } catch (IllegalStateException expected) {
      refused = true;
    }
    check("chargeBytes-legacy-refused", refused);
  }

  // ----------------------------------------------------------------- boxIS

  private static void boxIS() {
    Fiber f = fiber();
    f.allocCounter.set(1_000_000L);
    // INTLIKE -128..255 hits the shared per-descriptor table.
    Con five = BigNatOps.boxIS(f, 5L, INFO_IS);
    check("boxIS-5-value", five instanceof Con.W1 w && w.w0 == 5L);
    check("boxIS-5-shared", BigNatOps.boxIS(f, 5L, INFO_IS) == five);
    check("boxIS-neg128-shared", BigNatOps.boxIS(f, -128L, INFO_IS) == BigNatOps.boxIS(f, -128L, INFO_IS));
    check("boxIS-255-shared", BigNatOps.boxIS(f, 255L, INFO_IS) == BigNatOps.boxIS(f, 255L, INFO_IS));
    // Out of range allocates fresh cells.
    Con big1 = BigNatOps.boxIS(f, 1000L, INFO_IS);
    Con big2 = BigNatOps.boxIS(f, 1000L, INFO_IS);
    check("boxIS-1000-value", big1 instanceof Con.W1 w && w.w0 == 1000L);
    check("boxIS-1000-fresh", big1 != big2);
    Con minCell = BigNatOps.boxIS(f, Long.MIN_VALUE, INFO_IS);
    check("boxIS-min-value", minCell instanceof Con.W1 w && w.w0 == Long.MIN_VALUE);
    // Exact one-constructor charge on every leg (INTLIKE hits included).
    long before = f.allocCounter.get();
    BigNatOps.boxIS(f, 7L, INFO_IS);
    check("boxIS-charge-hit", before - f.allocCounter.get() == 16L);
    before = f.allocCounter.get();
    BigNatOps.boxIS(f, 10_000L, INFO_IS);
    check("boxIS-charge-miss", before - f.allocCounter.get() == 16L);
  }

  // -------------------------------------------------- Integer differentials

  private static final BigInteger[] SPOT = {
    BigInteger.valueOf(Long.MIN_VALUE),
    BigInteger.valueOf(Long.MIN_VALUE).add(BigInteger.ONE),
    BigInteger.ONE.shiftLeft(64).negate(),
    BigInteger.ONE.shiftLeft(64).negate().subtract(BigInteger.ONE),
    BigInteger.valueOf(-129L),
    BigInteger.valueOf(-128L),
    BigInteger.valueOf(-127L),
    BigInteger.valueOf(-1L),
    BigInteger.ZERO,
    BigInteger.ONE,
    BigInteger.valueOf(127L),
    BigInteger.valueOf(128L),
    BigInteger.valueOf(255L),
    BigInteger.valueOf(256L),
    BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
    BigInteger.ONE.shiftLeft(64),
    BigInteger.valueOf(Long.MAX_VALUE).subtract(BigInteger.ONE),
    BigInteger.valueOf(Long.MAX_VALUE),
    BigInteger.TEN.pow(30),
    BigInteger.TEN.pow(30).negate(),
    BigInteger.TEN.pow(100),
    BigInteger.TEN.pow(100).negate().subtract(BigInteger.ONE),
  };

  private static void checkIntegerShape(String name, Object got, BigInteger want) {
    Con k = BigNatOps.unwrapEvaluatedCon(got);
    if (want.bitLength() <= 63) {
      check(name + "-IS-shape",
          k instanceof Con.W1 && k.info == INFO_IS && ((Con.W1) k).w0 == want.longValue());
    } else if (want.signum() > 0) {
      check(name + "-IP-shape", k instanceof Con.R1 && k.info == INFO_IP);
    } else {
      check(name + "-IN-shape", k instanceof Con.R1 && k.info == INFO_IN);
    }
    check(name + "-value", integerOf(got).equals(want));
  }

  private static void integerArithmetic() {
    for (BigInteger x : SPOT) {
      for (BigInteger y : SPOT) {
        String tag = "intop(" + x + "," + y + ")";
        Fiber f = fiber();
        if (BigNatOps.integerAdd(f, conInteger(x), conInteger(y), INFO_IS, INFO_IP, INFO_IN)) {
          checkIntegerShape(tag + "-add", f.r[0], x.add(y));
        } else {
          throw new AssertionError(tag + "-add declined");
        }
        f = fiber();
        if (BigNatOps.integerSub(f, conInteger(x), conInteger(y), INFO_IS, INFO_IP, INFO_IN)) {
          checkIntegerShape(tag + "-sub", f.r[0], x.subtract(y));
        } else {
          throw new AssertionError(tag + "-sub declined");
        }
        f = fiber();
        if (BigNatOps.integerMul(f, conInteger(x), conInteger(y), INFO_IS, INFO_IP, INFO_IN)) {
          checkIntegerShape(tag + "-mul", f.r[0], x.multiply(y));
        } else {
          throw new AssertionError(tag + "-mul declined");
        }
      }
      String tag = "intun(" + x + ")";
      Fiber f = fiber();
      if (BigNatOps.integerNegate(f, conInteger(x), INFO_IS, INFO_IP, INFO_IN)) {
        checkIntegerShape(tag + "-neg", f.r[0], x.negate());
      } else {
        throw new AssertionError(tag + "-neg declined");
      }
      f = fiber();
      if (BigNatOps.integerAbs(f, conInteger(x), INFO_IS, INFO_IP, INFO_IN)) {
        checkIntegerShape(tag + "-abs", f.r[0], x.abs());
      } else {
        throw new AssertionError(tag + "-abs declined");
      }
      // Thunk/foreign declinations leave registers untouched.
      f = fiber();
      armSentinels(f);
      check(tag + "-add-thunk-decline",
          !BigNatOps.integerAdd(f, new Object(), conInteger(x), INFO_IS, INFO_IP, INFO_IN));
      checkUntouched(tag + "-add-thunk", f);
      f = fiber();
      armSentinels(f);
      check(tag + "-neg-thunk-decline",
          !BigNatOps.integerNegate(f, new Object(), INFO_IS, INFO_IP, INFO_IN));
      checkUntouched(tag + "-neg-thunk", f);
    }
    // Overflow boundaries IS -> IP and IS -> IN.
    Fiber f = fiber();
    BigInteger max = BigInteger.valueOf(Long.MAX_VALUE);
    BigInteger min = BigInteger.valueOf(Long.MIN_VALUE);
    check("add-max1", BigNatOps.integerAdd(f, conInteger(max), conInteger(BigInteger.ONE),
        INFO_IS, INFO_IP, INFO_IN));
    checkIntegerShape("add-max1", f.r[0], max.add(BigInteger.ONE));
    f = fiber();
    check("sub-min1", BigNatOps.integerSub(f, conInteger(min), conInteger(BigInteger.ONE),
        INFO_IS, INFO_IP, INFO_IN));
    checkIntegerShape("sub-min1", f.r[0], min.subtract(BigInteger.ONE));
    f = fiber();
    check("mul-max2", BigNatOps.integerMul(f, conInteger(max), conInteger(BigInteger.TWO),
        INFO_IS, INFO_IP, INFO_IN));
    checkIntegerShape("mul-max2", f.r[0], max.multiply(BigInteger.TWO));
    f = fiber();
    check("mul-minmin", BigNatOps.integerMul(f, conInteger(min), conInteger(min),
        INFO_IS, INFO_IP, INFO_IN));
    checkIntegerShape("mul-minmin", f.r[0], min.multiply(min));
    f = fiber();
    check("neg-min", BigNatOps.integerNegate(f, conInteger(min), INFO_IS, INFO_IP, INFO_IN));
    checkIntegerShape("neg-min", f.r[0], min.negate());
    f = fiber();
    check("abs-min", BigNatOps.integerAbs(f, conInteger(min), INFO_IS, INFO_IP, INFO_IN));
    checkIntegerShape("abs-min", f.r[0], min.abs());
  }

 private static final Object FALSE_S = new Object();
  private static final Object TRUE_S = new Object();
  private static final Object LT_S = new Object();
  private static final Object EQ_S = new Object();
  private static final Object GT_S = new Object();

  private static void integerComparisons() {
    for (BigInteger x : SPOT) {
      for (BigInteger y : SPOT) {
        int cmp = x.compareTo(y);
        String tag = "cmp(" + x + "," + y + ")";
        // Primop Int# legs: w0 is 1/0.
        Fiber f = fiber();
        check(tag + "-eqhash", BigNatOps.integerEq(f, conInteger(x), conInteger(y)));
        check(tag + "-eqhash-value", (f.w[0] == 1L) == x.equals(y));
        f = fiber();
        check(tag + "-nehash", BigNatOps.integerNe(f, conInteger(x), conInteger(y)));
        check(tag + "-nehash-value", (f.w[0] == 1L) != x.equals(y));
        f = fiber();
        check(tag + "-lthash", BigNatOps.integerLt(f, conInteger(x), conInteger(y)));
        check(tag + "-lthash-value", (f.w[0] == 1L) == (cmp < 0));
        f = fiber();
        check(tag + "-lehash", BigNatOps.integerLe(f, conInteger(x), conInteger(y)));
        check(tag + "-lehash-value", (f.w[0] == 1L) == (cmp <= 0));
        f = fiber();
        check(tag + "-gthash", BigNatOps.integerGt(f, conInteger(x), conInteger(y)));
        check(tag + "-gthash-value", (f.w[0] == 1L) == (cmp > 0));
        f = fiber();
        check(tag + "-gehash", BigNatOps.integerGe(f, conInteger(x), conInteger(y)));
        check(tag + "-gehash-value", (f.w[0] == 1L) == (cmp >= 0));
        // Boxed Bool legs answer the exact passed constructors.
        f = fiber();
        check(tag + "-eq", BigNatOps.integerEqBoxed(f, conInteger(x), conInteger(y),
            FALSE_S, TRUE_S));
        check(tag + "-eq-value", (f.r[0] == TRUE_S) == x.equals(y));
        f = fiber();
        check(tag + "-ne", BigNatOps.integerNeBoxed(f, conInteger(x), conInteger(y),
            FALSE_S, TRUE_S));
        check(tag + "-ne-value", (f.r[0] == TRUE_S) != x.equals(y));
        f = fiber();
        check(tag + "-lt", BigNatOps.integerLtBoxed(f, conInteger(x), conInteger(y),
            FALSE_S, TRUE_S));
        check(tag + "-lt-value", (f.r[0] == TRUE_S) == (cmp < 0));
        f = fiber();
        check(tag + "-le", BigNatOps.integerLeBoxed(f, conInteger(x), conInteger(y),
            FALSE_S, TRUE_S));
        check(tag + "-le-value", (f.r[0] == TRUE_S) == (cmp <= 0));
        f = fiber();
        check(tag + "-gt", BigNatOps.integerGtBoxed(f, conInteger(x), conInteger(y),
            FALSE_S, TRUE_S));
        check(tag + "-gt-value", (f.r[0] == TRUE_S) == (cmp > 0));
        f = fiber();
        check(tag + "-ge", BigNatOps.integerGeBoxed(f, conInteger(x), conInteger(y),
            FALSE_S, TRUE_S));
        check(tag + "-ge-value", (f.r[0] == TRUE_S) == (cmp >= 0));
        // Boxed Ordering answers the exact passed constructors.
        f = fiber();
        check(tag + "-compare", BigNatOps.integerCompare(f, conInteger(x), conInteger(y),
            LT_S, EQ_S, GT_S));
        Object wantOrd = cmp < 0 ? LT_S : (cmp == 0 ? EQ_S : GT_S);
        check(tag + "-compare-value", f.r[0] == wantOrd);
        // Thunk declinations leave registers untouched.
        f = fiber();
        armSentinels(f);
        check(tag + "-lt-thunk-decline",
            !BigNatOps.integerLt(f, new Object(), conInteger(y)));
        checkUntouched(tag + "-lt-thunk", f);
        f = fiber();
        armSentinels(f);
        check(tag + "-eqbox-thunk-decline",
            !BigNatOps.integerEqBoxed(f, new Object(), conInteger(y), FALSE_S, TRUE_S));
        checkUntouched(tag + "-eqbox-thunk", f);
      }
    }
  }

  // ------------------------------------------------------------- show lift

  private static void showLift() {
    // Wide magnitudes render on the fast D&C path through the
    // explicit-cap overload and match BigInteger.
    BigInteger big = BigInteger.TEN.pow(10_000).subtract(BigInteger.ONE);
    String want = big.toString();
    check("show-10k-digits", want.length() == 10_000);
    Fiber f = fiber();
    Object tail = new Object();
    check("show-10k-fires",
        BigNatOps.integerToString(f, conInteger(big), tail, INFO_CONS, INFO_CHAR, 8 << 20));
    check("show-10k-value", listToString(f.r[0], tail).equals(want));
    // The default cap still refuses them (lazy STG chunking fallback),
    // with registers, tail, and allocation counter untouched.
    Fiber fCap = fiber();
    Object tailCap = new Object();
    armSentinels(fCap);
    long capBefore = fCap.allocCounter.get();
    check("show-10k-capped",
        !BigNatOps.integerToString(fCap, conInteger(big), tailCap, INFO_CONS, INFO_CHAR));
    checkUntouched("show-10k-capped", fCap);
    check("show-10k-capped-alloc", fCap.allocCounter.get() == capBefore);
    // The old 2048-byte refusal boundary (257 limbs) renders through the
    // explicit-cap overload ...
    BigInteger limb257 = BigInteger.ONE.shiftLeft(257 * 64 - 1).add(BigInteger.valueOf(12345));
    Fiber f2 = fiber();
    Object tail2 = new Object();
    check("show-257limb-fires",
        BigNatOps.integerToString(f2, conInteger(limb257), tail2, INFO_CONS, INFO_CHAR, 8 << 20));
    check("show-257limb-value",
        listToString(f2.r[0], tail2).equals(limb257.toString()));
    // ... but still refuses at the default cap.
    Fiber f2c = fiber();
    Object tail2c = new Object();
    armSentinels(f2c);
    long limbBefore = f2c.allocCounter.get();
    check("show-257limb-capped",
        !BigNatOps.integerToString(f2c, conInteger(limb257), tail2c, INFO_CONS, INFO_CHAR));
    checkUntouched("show-257limb-capped", f2c);
    check("show-257limb-capped-alloc", f2c.allocCounter.get() == limbBefore);
    // Non-canonical zero-padded magnitudes (257 raw limbs, one effective
    // limb) refuse on every leg: the default cap and the explicit-cap
    // overload, integerToString and cshowsPrec2, IP and IN, with
    // registers, tail, and allocation counter untouched.
    long[] paddedLimbs = new long[257];
    paddedLimbs[0] = 1L;
    Object[] paddedCons = {
        new Con.R1(INFO_IP, raw(paddedLimbs)),
        new Con.R1(INFO_IN, raw(paddedLimbs)),
    };
    String[] paddedTags = {"show-pad-ip", "show-pad-in"};
    for (int i = 0; i < paddedCons.length; i++) {
      Fiber fp = fiber();
      Object tailP = new Object();
      armSentinels(fp);
      long padBefore = fp.allocCounter.get();
      check(paddedTags[i] + "-tostr",
          !BigNatOps.integerToString(fp, paddedCons[i], tailP, INFO_CONS, INFO_CHAR));
      checkUntouched(paddedTags[i] + "-tostr", fp);
      check(paddedTags[i] + "-tostr-alloc", fp.allocCounter.get() == padBefore);
      Fiber fpWide = fiber();
      Object tailWide = new Object();
      armSentinels(fpWide);
      long padWideBefore = fpWide.allocCounter.get();
      check(paddedTags[i] + "-tostr-wide",
          !BigNatOps.integerToString(fpWide, paddedCons[i], tailWide,
              INFO_CONS, INFO_CHAR, 8 << 20));
      checkUntouched(paddedTags[i] + "-tostr-wide", fpWide);
      check(paddedTags[i] + "-tostr-wide-alloc", fpWide.allocCounter.get() == padWideBefore);
      for (long p : new long[] {0L, 7L}) {
        Fiber fq = fiber();
        Object tailQ = new Object();
        armSentinels(fq);
        long precBefore = fq.allocCounter.get();
        check(paddedTags[i] + "-prec-" + p,
            !BigNatOps.cshowsPrec2(fq, p, paddedCons[i], tailQ, INFO_CONS, INFO_CHAR));
        checkUntouched(paddedTags[i] + "-prec-" + p, fq);
        check(paddedTags[i] + "-prec-alloc-" + p, fq.allocCounter.get() == precBefore);
      }
    }
    // Zero fresh C# allocation: repeated digits share the static box,
    // within one show and across separate shows.
    Fiber f3 = fiber();
    Object tail3 = new Object();
    check("show-111-fires",
        BigNatOps.integerToString(f3, conInteger(BigInteger.valueOf(111L)), tail3,
            INFO_CONS, INFO_CHAR));
    List<Con> ones = listChars(f3.r[0], tail3);
    check("show-111-len", ones.size() == 3);
    check("show-111-shared", ones.get(0) == ones.get(1) && ones.get(1) == ones.get(2));
    Fiber f4 = fiber();
    Object tail4 = new Object();
    check("show-111b-fires",
        BigNatOps.integerToString(f4, conInteger(BigInteger.valueOf(111L)), tail4,
            INFO_CONS, INFO_CHAR));
    check("show-111-cross-shared", listChars(f4.r[0], tail4).get(0) == ones.get(0));
    // Negative shapes keep their exact rendering via cshowsPrec2
    // (parenthesized when p > 6), on the same fused ASCII path.
    Fiber f5 = fiber();
    Object tail5 = new Object();
    check("show-neg-fires",
        BigNatOps.cshowsPrec2(f5, 0L, conInteger(BigInteger.valueOf(-90210L)), tail5,
            INFO_CONS, INFO_CHAR));
    check("show-neg-value", listToString(f5.r[0], tail5).equals("-90210"));
    Fiber f5b = fiber();
    Object tail5b = new Object();
    check("show-negparen-fires",
        BigNatOps.cshowsPrec2(f5b, 7L, conInteger(BigInteger.valueOf(-90210L)), tail5b,
            INFO_CONS, INFO_CHAR));
    check("show-negparen-value", listToString(f5b.r[0], tail5b).equals("(-90210)"));
    Fiber f6 = fiber();
    Object tail6 = new Object();
    check("show-zero-fires",
        BigNatOps.integerToString(f6, conInteger(BigInteger.ZERO), tail6,
            INFO_CONS, INFO_CHAR));
    check("show-zero-value", listToString(f6.r[0], tail6).equals("0"));
  }

  private static void showCharging() {
    // Exact per-chunk [Char] charging under allocLimitEnabled: 40 bytes
    // per char (24-byte CONS + 16-byte C#) for the semantic fixtures,
    // matching 8 * constructorSizeWords on each descriptor.
    BigInteger v = BigInteger.TEN.pow(3000).subtract(BigInteger.ONE);
    Fiber f = fiber();
    f.allocLimitEnabled = true;
    f.allocCounter.set(10_000_000L);
    Object tail = new Object();
    check("show-charge-fires",
        BigNatOps.integerToString(f, conInteger(v), tail, INFO_CONS, INFO_CHAR));
    long debit = 10_000_000L - f.allocCounter.get();
    check("show-charge-exact", debit == 3000L * 40L);
    check("show-charge-value", listToString(f.r[0], tail).equals(v.toString()));
    // A nearly-exhausted limit goes negative promptly (the dispatcher
    // trips AllocationLimitExceeded at the next safe point).
    Fiber g = fiber();
    g.allocLimitEnabled = true;
    g.allocCounter.set(1000L);
    Object tailG = new Object();
    check("show-charge-trips",
        BigNatOps.integerToString(g, conInteger(v), tailG, INFO_CONS, INFO_CHAR));
    check("show-charge-negative", g.allocCounter.get() < 0L);
  }

  // ------------------------------------------------------------------ Ratio

  private static void checkRatio(String name, Object got, BigInteger wantN, BigInteger wantD) {
    check(name + "-ratio-shape", got instanceof Con.R2);
    Con.R2 r = (Con.R2) got;
    check(name + "-num", integerOf(r.r0).equals(wantN));
    check(name + "-den", integerOf(r.r1).equals(wantD));
  }

  private static void ratioReduce() {
    long[][] pairs = {
      {6L, 8L}, {-6L, 8L}, {6L, -8L}, {-6L, -8L}, {0L, 5L}, {7L, 7L},
      {12L, 18L}, {1L, 3L}, {-1L, 3L}, {Long.MAX_VALUE, Long.MAX_VALUE - 1},
      {Long.MAX_VALUE, 2L}, {-(1L << 62), 1L << 62},
    };
    for (long[] nd : pairs) {
      BigInteger n = BigInteger.valueOf(nd[0]);
      BigInteger d = BigInteger.valueOf(nd[1]);
      BigInteger g = n.gcd(d);
      BigInteger rn = n.divide(g);
      BigInteger rd = d.divide(g);
      if (rd.signum() < 0) {
        rn = rn.negate();
        rd = rd.negate();
      }
      String tag = "ratio(" + n + "," + d + ")";
      Fiber f = fiber();
      check(tag + "-fires",
          BigNatOps.rationalReduce(f, null, conInteger(n), conInteger(d),
              INFO_IS, INFO_IP, INFO_IN, INFO_RATIO));
      checkRatio(tag, f.r[0], rn, rd);
      // The $wreduce worker answers the same pair unboxed.
      Fiber w = fiber();
      check(tag + "-pair-fires",
          BigNatOps.rationalReducePair(w, null, conInteger(n), conInteger(d),
              INFO_IS, INFO_IP, INFO_IN));
      check(tag + "-pair-num", integerOf(w.r[0]).equals(rn));
      check(tag + "-pair-den", integerOf(w.r[1]).equals(rd));
    }
    // Long.MIN_VALUE runs the pure-limb path (never overflows).
    BigInteger min = BigInteger.valueOf(Long.MIN_VALUE);
    Fiber f = fiber();
    check("ratio-min-fires",
        BigNatOps.rationalReduce(f, null, conInteger(min), conInteger(BigInteger.ONE),
            INFO_IS, INFO_IP, INFO_IN, INFO_RATIO));
    checkRatio("ratio-min", f.r[0], min, BigInteger.ONE);
    f = fiber();
    check("ratio-min2-fires",
        BigNatOps.rationalReduce(f, null, conInteger(BigInteger.valueOf(4L)), conInteger(min),
            INFO_IS, INFO_IP, INFO_IN, INFO_RATIO));
    checkRatio("ratio-min2", f.r[0], BigInteger.ONE.negate(),
        BigInteger.valueOf(Long.MIN_VALUE / 4).negate());
    // Large IP/IN shapes reduce via the pure-limb BigNat GCD + quotients.
    BigInteger bn = BigInteger.TEN.pow(60).add(BigInteger.valueOf(123456789L));
    BigInteger bd = BigInteger.TEN.pow(40).add(BigInteger.valueOf(987654321L));
    BigInteger g = bn.gcd(bd);
    BigInteger rn = bn.divide(g);
    BigInteger rd = bd.divide(g);
    f = fiber();
    check("ratio-big-fires",
        BigNatOps.rationalReduce(f, null, conInteger(bn), conInteger(bd),
            INFO_IS, INFO_IP, INFO_IN, INFO_RATIO));
    checkRatio("ratio-big", f.r[0], rn, rd);
    // Both-negative IN shapes normalize to a positive denominator.
    BigInteger nn = BigInteger.TEN.pow(50).negate();
    BigInteger nd = BigInteger.valueOf(-18L);
    BigInteger gg = nn.gcd(nd);
    BigInteger en = nn.divide(gg).negate();
    BigInteger ed = nd.divide(gg).negate();
    f = fiber();
    check("ratio-negneg-fires",
        BigNatOps.rationalReduce(f, null, conInteger(nn), conInteger(nd),
            INFO_IS, INFO_IP, INFO_IN, INFO_RATIO));
    checkRatio("ratio-negneg", f.r[0], en, ed);
  }

  private static void ratioRefusals() {
    // Zero denominators decline with registers untouched so STG raises
    // RatioZeroDenominatorError exactly as before.
    Fiber f = fiber();
    armSentinels(f);
    check("ratio-zero-decline",
        !BigNatOps.rationalReduce(f, null, conInteger(BigInteger.valueOf(5L)),
            conInteger(BigInteger.ZERO), INFO_IS, INFO_IP, INFO_IN, INFO_RATIO));
    checkUntouched("ratio-zero", f);
    f = fiber();
    armSentinels(f);
    check("ratio-zerozero-decline",
        !BigNatOps.rationalReduce(f, null, conInteger(BigInteger.ZERO),
            conInteger(BigInteger.ZERO), INFO_IS, INFO_IP, INFO_IN, INFO_RATIO));
    checkUntouched("ratio-zerozero", f);
    f = fiber();
    armSentinels(f);
    check("ratio-pair-zero-decline",
        !BigNatOps.rationalReducePair(f, null, conInteger(BigInteger.ONE),
            conInteger(BigInteger.ZERO), INFO_IS, INFO_IP, INFO_IN));
    checkUntouched("ratio-pair-zero", f);
    // Thunks and foreign constructors decline without allocation.
    f = fiber();
    armSentinels(f);
    long before = f.allocCounter.get();
    check("ratio-thunk-decline",
        !BigNatOps.rationalReduce(f, null, new Object(),
            conInteger(BigInteger.ONE), INFO_IS, INFO_IP, INFO_IN, INFO_RATIO));
    checkUntouched("ratio-thunk", f);
    check("ratio-thunk-nocharge", f.allocCounter.get() == before);
  }

  // -------------------------------------------- 1-4 limb scalar differentials

  private static final long[] LIMB_SPOT = {
    0L, 1L, 2L, 3L, 127L, 128L, 255L, 256L, 0xFFFFFFFFL, 0x100000000L,
    0x7FFFFFFFFFFFFFFFL, 0x8000000000000000L, 0xFFFFFFFFFFFFFFFFL,
    0x123456789ABCDEF0L, 0x0FEDCBA987654321L,
  };

  private static BigInteger u(long v) {
    return new BigInteger(1, new byte[] {
      (byte) (v >>> 56), (byte) (v >>> 48), (byte) (v >>> 40), (byte) (v >>> 32),
      (byte) (v >>> 24), (byte) (v >>> 16), (byte) (v >>> 8), (byte) v});
  }

  private static BigInteger limbsValue(long[] limbs, int n) {
    BigInteger v = BigInteger.ZERO;
    for (int i = n - 1; i >= 0; i--) {
      v = v.shiftLeft(64).or(u(limbs[i]));
    }
    return v;
  }

  private static void smallAddSub() {
    for (long a0 : LIMB_SPOT) {
      for (long b0 : LIMB_SPOT) {
        for (long a1 : new long[] {0L, 1L, 0xFFFFFFFFFFFFFFFFL}) {
          for (long b1 : new long[] {0L, 1L, 0xFFFFFFFFFFFFFFFFL}) {
            ByteArray av = raw(a0, a1);
            ByteArray bv = raw(b0, b1);
            BigInteger xa = limbsValue(new long[] {a0, a1}, 2);
            BigInteger xb = limbsValue(new long[] {b0, b1}, 2);
            // bigNatAdd on the 2-limb shape rides addSmall.
            Fiber f = fiber();
            check("addsmall-fires", BigNatOps.bigNatAdd(f, av, bv));
            checkBigNat("addsmall", (ByteArray) f.r[0], xa.add(xb));
            // bigNatSub rides subSmall; refusal parity on a < b.
            f = fiber();
            boolean ok = BigNatOps.bigNatSub(f, av, bv);
            if (xa.compareTo(xb) < 0) {
              check("subsmall-refuses", !ok);
            } else {
              check("subsmall-fires", ok);
              checkBigNat("subsmall", (ByteArray) f.r[0], xa.subtract(xb));
            }
            // Untrimmed carriers give canonical results.
            f = fiber();
            check("addsmall-untrimmed",
                BigNatOps.bigNatAdd(f, raw(a0, a1, 0L, 0L), raw(b0, b1)));
            checkBigNat("addsmall-untrimmed", (ByteArray) f.r[0], xa.add(xb));
          }
        }
      }
    }
    // Direct kernel spot checks: addSmall carry out, subSmall null.
    ByteArray max4 = raw(0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL,
        0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL);
    checkBigNat("addsmall-carryout", BigNatOps.addSmall(max4, 4, raw(1L), 1),
        BigInteger.ONE.shiftLeft(256));
    check("subsmall-null", BigNatOps.subSmall(raw(1L), 1, raw(2L), 1) == null);
    check("subsmall-equal", BigNatOps.subSmall(raw(5L, 7L), 2, raw(5L, 7L), 2) != null);
  }

  private static void smallMulSqr() {
    for (long a0 : LIMB_SPOT) {
      for (long b0 : LIMB_SPOT) {
        BigInteger xa = u(a0);
        BigInteger xb = u(b0);
        check("mul11-" + a0 + "-" + b0,
            limbsValue(BigNatOps.mul11(a0, b0), 2).equals(xa.multiply(xb)));
        check("sqr11-" + a0,
            limbsValue(BigNatOps.sqr11(a0), 2).equals(xa.multiply(xa)));
        for (long a1 : new long[] {0L, 1L, 0xFFFFFFFFFFFFFFFFL}) {
          for (long b1 : new long[] {0L, 1L, 0xFFFFFFFFFFFFFFFFL}) {
            BigInteger ya = xa.or(u(a1).shiftLeft(64));
            BigInteger yb = xb.or(u(b1).shiftLeft(64));
            check("mul22-" + a0 + "-" + a1 + "-" + b0 + "-" + b1,
                limbsValue(BigNatOps.mul22(a0, a1, b0, b1), 5).equals(ya.multiply(yb)));
            check("sqr22-" + a0 + "-" + a1,
                limbsValue(BigNatOps.sqr22(a0, a1), 5).equals(ya.multiply(ya)));
            for (long a2 : new long[] {0L, 0x123456789ABCDEF0L}) {
              for (long b2 : new long[] {0L, 0x0FEDCBA987654321L}) {
                BigInteger za = ya.or(u(a2).shiftLeft(128));
                BigInteger zb = yb.or(u(b2).shiftLeft(128));
                // 3-limb rides mul44 with a zero top limb.
                check("mul44-3-" + a2 + "-" + b2,
                    limbsValue(BigNatOps.mul44(a0, a1, a2, 0L, b0, b1, b2, 0L), 9)
                        .equals(za.multiply(zb)));
                // bigNatMul/bigNatSqr dispatch through the scalar kernels.
                Fiber f = fiber();
                check("mul44-fires", BigNatOps.bigNatMul(f,
                    raw(a0, a1, a2, 0xFFFFFFFFFFFFFFFFL),
                    raw(b0, b1, b2, 0xFFFFFFFFFFFFFFFFL)));
                BigInteger wa = za.or(BigInteger.ONE.shiftLeft(192)
                    .multiply(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
                BigInteger wb = zb.or(BigInteger.ONE.shiftLeft(192)
                    .multiply(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
                checkBigNat("mul44", (ByteArray) f.r[0], wa.multiply(wb));
                f = fiber();
                check("sqr44-fires", BigNatOps.bigNatSqr(f,
                    raw(a0, a1, a2, 0x100000000L)));
                BigInteger sa = za.or(BigInteger.ONE.shiftLeft(192 + 32));
                checkBigNat("sqr44", (ByteArray) f.r[0], sa.multiply(sa));
              }
            }
          }
        }
      }
    }
  }

  private static void smallQuotRem() {
    for (long a0 : LIMB_SPOT) {
      for (long b0 : LIMB_SPOT) {
        if (b0 == 0L) {
          continue;
        }
        // 1/2-limb dividends by a single-limb divisor: the quot128 leg.
        BigInteger xa = u(a0);
        BigInteger xb = u(b0);
        Fiber f = fiber();
        check("quotrem11-fires", BigNatOps.bigNatQuotRem(f, bn(xa), bn(xb)));
        checkBigNat("quotrem11-q", (ByteArray) f.r[0], xa.divide(xb));
        checkBigNat("quotrem11-r", (ByteArray) f.r[1], xa.remainder(xb));
        // Multi-limb dividend, single-limb divisor, any trimmed length.
        BigInteger ya = xa.or(u(0x123456789ABCDEF0L).shiftLeft(64))
            .or(u(0x0FEDCBA987654321L).shiftLeft(128));
        f = fiber();
        check("quotrem31-fires", BigNatOps.bigNatQuotRem(f, bn(ya), bn(xb)));
        checkBigNat("quotrem31-q", (ByteArray) f.r[0], ya.divide(xb));
        checkBigNat("quotrem31-r", (ByteArray) f.r[1], ya.remainder(xb));
      }
    }
    // 2-4 limb divisors: the normalized base-2^64 Knuth leg.
    long[][] divShapes = {
      {0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL},
      {0x123456789ABCDEF0L, 0x0FEDCBA987654321L, 0x1111111111111111L},
      {1L, 0L, 0L, 1L},
      {0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL,
        0xFFFFFFFFFFFFFFFFL},
    };
    for (long[] dv : divShapes) {
      BigInteger d = limbsValue(dv, dv.length);
      for (long[] uv : divShapes) {
        BigInteger n = limbsValue(uv, uv.length);
        if (n.compareTo(d) < 0) {
          Fiber f = fiber();
          check("quotrem-small-lt", BigNatOps.bigNatQuotRem(f, bn(n), bn(d)));
          checkBigNat("quotrem-small-lt-q", (ByteArray) f.r[0], BigInteger.ZERO);
          checkBigNat("quotrem-small-lt-r", (ByteArray) f.r[1], n);
          continue;
        }
        Fiber f = fiber();
        check("quotrem-small-fires", BigNatOps.bigNatQuotRem(f, bn(n), bn(d)));
        checkBigNat("quotrem-small-q", (ByteArray) f.r[0], n.divide(d));
        checkBigNat("quotrem-small-r", (ByteArray) f.r[1], n.remainder(d));
        f = fiber();
        check("quot-small-fires", BigNatOps.bigNatQuot(f, bn(n), bn(d)));
        checkBigNat("quot-small", (ByteArray) f.r[0], n.divide(d));
        f = fiber();
        check("rem-small-fires", BigNatOps.bigNatRem(f, bn(n), bn(d)));
        checkBigNat("rem-small", (ByteArray) f.r[0], n.remainder(d));
      }
    }
    // Zero divisor and dividend-smaller refusals preserve registers.
    Fiber f = fiber();
    armSentinels(f);
    check("quotrem-zero-decline", !BigNatOps.bigNatQuotRem(f, raw(5L), new ByteArray(0)));
    checkUntouched("quotrem-zero", f);
  }

  private static void smallGcd() {
    for (long a0 : LIMB_SPOT) {
      for (long b0 : LIMB_SPOT) {
        BigInteger xa = u(a0);
        BigInteger xb = u(b0);
        Fiber f = fiber();
        check("gcd-word", BigNatOps.bigNatGcd(f, raw(a0), raw(b0)));
        checkBigNat("gcd-word-v", (ByteArray) f.r[0], xa.gcd(xb));
      }
    }
    long[][] gcdShapes = {
      {0L}, {1L}, {0xFFFFFFFFFFFFFFFFL},
      {0x123456789ABCDEF0L, 0x0FEDCBA987654321L},
      {0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL},
      {0x100000000L, 0x200000000L, 0x300000000L},
      {0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL,
        0xFFFFFFFFFFFFFFFFL},
    };
    for (long[] av : gcdShapes) {
      for (long[] bv : gcdShapes) {
        BigInteger xa = limbsValue(av, av.length);
        BigInteger xb = limbsValue(bv, bv.length);
        BigInteger want = xa.gcd(xb);
        Fiber f = fiber();
        check("gcd-small-fires", BigNatOps.bigNatGcd(f, raw(av), raw(bv)));
        checkBigNat("gcd-small", (ByteArray) f.r[0], want);
        // gcdPair directly on the 2-limb shapes.
        if (av.length <= 2 && bv.length <= 2 && want.bitLength() >= 0) {
          long a1 = av.length > 1 ? av[1] : 0L;
          long b1 = bv.length > 1 ? bv[1] : 0L;
          if (av.length + bv.length > 0
              && (limbsValue(av, av.length).signum() != 0
                  || limbsValue(bv, bv.length).signum() != 0)) {
            long[] g = BigNatOps.gcdPair(a1, av[0], b1, bv[0]);
            check("gcdpair-" + xa + "-" + xb,
                limbsValue(g, g.length).equals(want));
          }
        }
      }
    }
  }

  private static void smallMulModPowMod() {
    Random rnd = new Random(0x164L);
    // Fused mulMod for 1-4 limb moduli, differential vs BigInteger.
    int[] sizes = {1, 2, 3, 4};
    for (int mn : sizes) {
      for (int trial = 0; trial < 24; trial++) {
        long[] m = new long[mn];
        for (int i = 0; i < mn; i++) {
          m[i] = rnd.nextLong();
        }
        if (limbsValue(m, mn).signum() == 0) {
          m[0] = 1L;
        }
        int an = 1 + rnd.nextInt(4);
        int bn = 1 + rnd.nextInt(4);
        long[] a = new long[an];
        long[] b = new long[bn];
        for (int i = 0; i < an; i++) {
          a[i] = rnd.nextLong();
        }
        for (int i = 0; i < bn; i++) {
          b[i] = rnd.nextLong();
        }
        BigInteger xa = limbsValue(a, an);
        BigInteger xb = limbsValue(b, bn);
        BigInteger xm = limbsValue(m, mn);
        BigInteger want = xa.multiply(xb).remainder(xm);
        long[] got = BigNatOps.mulModLimbs(a, an, b, bn, m, mn);
        check("mulmod-m" + mn + "-t" + trial,
            limbsValue(got, got.length).equals(want));
      }
    }
    // Zero operands give the canonical empty residue.
    check("mulmod-zero-a", BigNatOps.mulModLimbs(new long[0], 0,
        new long[] {5L}, 1, new long[] {7L}, 1).length == 0);
    long[] zmod = BigNatOps.mulModLimbs(new long[] {5L}, 1, new long[] {6L}, 1,
        new long[] {1L}, 1);
    check("mulmod-zero-mod",
        limbsValue(zmod, zmod.length).equals(BigInteger.ZERO));
    // powModSmall for 1-4 limb moduli (odd, even, single-word).
    long[][] mods = {
      {7L}, {0xFFFFFFFFFFFFFFC5L}, {2147483647L},
      {0x123456789ABCDEF1L, 0x0FEDCBA987654321L},
      {0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFEL},
      {0x100000000L, 0x200000000L},
      {0x11L, 0x22L, 0x33L},
      {0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL,
        0xFFFFFFFFFFFFFFFFL},
    };
    for (long[] mv : mods) {
      BigInteger xm = limbsValue(mv, mv.length);
      long[][] bases = {{0L}, {1L}, {2L}, {0x123456789ABCDEF0L, 0xFEDCBA9876543210L}};
      long[][] exps = {{0L}, {1L}, {2L}, {63L}, {64L}, {0x12345L, 0x6789L}};
      for (long[] bv : bases) {
        for (long[] ev : exps) {
          BigInteger xb = limbsValue(bv, bv.length);
          BigInteger xe = limbsValue(ev, ev.length);
          BigInteger want = xb.modPow(xe, xm);
          long[] bt = trimCopy(bv, bv.length);
          long[] et = trimCopy(ev, ev.length);
          long[] got = BigNatOps.powModSmall(bt, bt.length, et, et.length,
              mv, mv.length);
          check("powmodsmall-" + xm.toString(16) + "-" + xb + "-" + xe,
              limbsValue(got, got.length).equals(want));
        }
      }
    }
    // bigNatPowMod dispatches the 1-4 limb fused driver identically.
    Fiber f = fiber();
    check("powmod-entry",
        BigNatOps.bigNatPowMod(f, bn(BigInteger.valueOf(7L)),
            bn(BigInteger.valueOf(123456L)), bn(BigInteger.valueOf(1000L))));
    checkBigNat("powmod-entry-v", (ByteArray) f.r[0],
        BigInteger.valueOf(7L).modPow(BigInteger.valueOf(123456L),
            BigInteger.valueOf(1000L)));
    f = fiber();
    check("powmod-entry-even",
        BigNatOps.bigNatPowMod(f, bn(BigInteger.valueOf(7L)),
            bn(BigInteger.valueOf(123456L)), bn(BigInteger.valueOf(1024L))));
    checkBigNat("powmod-entry-even-v", (ByteArray) f.r[0],
        BigInteger.valueOf(7L).modPow(BigInteger.valueOf(123456L),
            BigInteger.valueOf(1024L)));
    // Exponent zero answers one (all moduli).
    f = fiber();
    check("powmod-expzero",
        BigNatOps.bigNatPowMod(f, bn(BigInteger.valueOf(7L)),
            new ByteArray(0), bn(BigInteger.valueOf(1000L))));
    checkBigNat("powmod-expzero-v", (ByteArray) f.r[0], BigInteger.ONE);
  }

  private static long[] trimCopy(long[] limbs, int n) {
    int eff = n;
    while (eff > 0 && limbs[eff - 1] == 0L) {
      eff--;
    }
    long[] out = new long[eff];
    System.arraycopy(limbs, 0, out, 0, eff);
    return out;
  }

  // ------------------------------------------- libgmp FFM A/B headroom probe
  //
  // Benchmark-only, test-only, and never shipped: pure-JVM BigNatOps
  // remains the sole shipped implementation (INV-COMP-003). Bindings go
  // through the pinned Nix JDK 25 FFM API
  // (Linker.Option.critical(true)) with heap MemorySegments passed
  // directly. When libgmp is absent from minimal sandboxes the probe
  // reports unavailable and passes; it never fails the suite.

  private static Path findLibGmp() {
    String mapName = System.mapLibraryName("gmp");
    List<String> candidates = new ArrayList<>();
    String ldflags = System.getenv("NIX_LDFLAGS");
    if (ldflags != null) {
      for (String tok : ldflags.split("\\s+")) {
        if (tok.startsWith("-L")) {
          Path dir = Path.of(tok.substring(2));
          Path direct = dir.resolve(mapName);
          candidates.add(direct.toString());
          Path so = dir.resolve("libgmp.so");
          candidates.add(so.toString());
          Path dylib = dir.resolve("libgmp.dylib");
          candidates.add(dylib.toString());
        }
      }
    }
    for (String c : candidates) {
      Path p = Path.of(c);
      if (Files.isRegularFile(p)) {
        return p;
      }
    }
    Path store = Path.of("/nix/store");
    if (Files.isDirectory(store)) {
      try (DirectoryStream<Path> top = Files.newDirectoryStream(store, "*gmp*")) {
        for (Path entry : top) {
          for (String lib : new String[] {"lib/" + mapName, "lib/libgmp.so",
              "lib/libgmp.dylib"}) {
            Path p = entry.resolve(lib);
            if (Files.isRegularFile(p)) {
              return p;
            }
          }
        }
      } catch (Exception ignored) {
        // Fall through to unavailable.
      }
    }
    return null;
  }

  private static void libgmpProbe() {
    Path lib = findLibGmp();
    if (lib == null) {
      System.out.println("[libgmp] unavailable in this sandbox; "
          + "pure-JVM BigNatOps remains the shipped implementation. SKIP A/B.");
      return;
    }
    System.out.println("[libgmp] candidate: " + lib);
    // The lookup arena stays open for the whole probe: closing it would
    // unload the library out from under the downcall handles.
    try (Arena arena = Arena.ofConfined()) {
      Linker linker = Linker.nativeLinker();
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(lib, arena);
      } catch (Throwable t) {
        System.out.println("[libgmp] libraryLookup failed (" + t + "); SKIP A/B.");
        return;
      }
      var mulAddr = lookup.find("__gmpn_mul_n").orElse(null);
      var divAddr = lookup.find("__gmpn_tdiv_qr").orElse(null);
      var gcdAddr = lookup.find("__gmpn_gcd").orElse(null);
      if (mulAddr == null || divAddr == null || gcdAddr == null) {
        System.out.println("[libgmp] mpn_* symbols not found; SKIP A/B.");
        return;
      }
      Linker.Option critical = Linker.Option.critical(true);
      // __gmpn_mul_n(mp_ptr rp, mp_srcptr s1p, mp_srcptr s2p, mp_size_t n).
      MethodHandle mulN = linker.downcallHandle(mulAddr,
          FunctionDescriptor.ofVoid(ValueLayout.ADDRESS, ValueLayout.ADDRESS,
              ValueLayout.ADDRESS, ValueLayout.JAVA_LONG),
          critical);
      MethodHandle divQr = linker.downcallHandle(divAddr,
          FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.ADDRESS,
              ValueLayout.ADDRESS, ValueLayout.JAVA_LONG, ValueLayout.ADDRESS,
              ValueLayout.JAVA_LONG, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG),
          critical);
      MethodHandle gcdFn = linker.downcallHandle(gcdAddr,
          FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.ADDRESS,
              ValueLayout.ADDRESS, ValueLayout.JAVA_LONG, ValueLayout.ADDRESS,
              ValueLayout.JAVA_LONG),
          critical);
      System.out.println("| limbs (bits) | op | jvm ns/op | gmp ns/op | gmp/jvm |");
      System.out.println("|---|---|---|---|---|");
      int[] sizes = {1, 2, 4, 16, 64};
      for (int n : sizes) {
        long[] a = new long[n];
        long[] b = new long[n];
        long[] m = new long[n];
        Random rnd = new Random(0xC10C4L + n);
        for (int i = 0; i < n; i++) {
          a[i] = rnd.nextLong();
          b[i] = rnd.nextLong();
          m[i] = rnd.nextLong();
        }
        m[n - 1] |= Long.MIN_VALUE;
        if (limbsValue(m, n).signum() == 0) {
          m[0] = 1L;
        }
        // Keep the benchmark/vector operands nonzero for __gmpn_gcd.
        a[0] |= 1L;
        // Correctness spot check on this vector (informational only).
        checkGmpVector(n, a, b, m, mulN, divQr, gcdFn);
        // Benchmark mul: BigNatOps.bigNatMul vs __gmpn_mul_n.
        ByteArray av = raw(a);
        ByteArray bv = raw(b);
        Fiber f = fiber();
        Runnable jvmMul = () -> BigNatOps.bigNatMul(f, av, bv);
        long[] rp = new long[2 * n];
        MemorySegment rpSeg = MemorySegment.ofArray(rp);
        MemorySegment aSeg = MemorySegment.ofArray(a);
        MemorySegment bSeg = MemorySegment.ofArray(b);
        Runnable gmpMul = () -> {
          try {
            mulN.invokeExact(rpSeg, aSeg, bSeg, (long) n);
          } catch (Throwable t) {
            throw new RuntimeException(t);
          }
        };
        reportRow(n, "mul", jvmMul, gmpMul);
        // Benchmark div: bigNatQuotRem vs __gmpn_tdiv_qr.
        long[] nn = new long[2 * n];
        System.arraycopy(a, 0, nn, 0, n);
        System.arraycopy(b, 0, nn, n, Math.min(b.length, n));
        ByteArray nv = raw(nn);
        ByteArray mv = raw(m);
        Runnable jvmDiv = () -> BigNatOps.bigNatQuotRem(f, nv, mv);
        long[] qp = new long[2 * n + 1];
        long[] rp2 = new long[n];
        MemorySegment qpSeg = MemorySegment.ofArray(qp);
        MemorySegment rp2Seg = MemorySegment.ofArray(rp2);
        MemorySegment nnSeg = MemorySegment.ofArray(nn);
        MemorySegment mSeg = MemorySegment.ofArray(m);
        Runnable gmpDiv = () -> {
          try {
            sink = (long) divQr.invokeExact(qpSeg, rp2Seg, 0L, nnSeg,
                (long) nn.length, mSeg, (long) n);
          } catch (Throwable t) {
            throw new RuntimeException(t);
          }
        };
        reportRow(n, "div", jvmDiv, gmpDiv);
        // Benchmark gcd: bigNatGcd vs __gmpn_gcd.
        Runnable jvmGcd = () -> BigNatOps.bigNatGcd(f, av, mv);
        long[] gp = new long[n + 1];
        MemorySegment gpSeg = MemorySegment.ofArray(gp);
        Runnable gmpGcd = () -> {
          try {
            sink = (long) gcdFn.invokeExact(gpSeg, aSeg, (long) n, mSeg,
                (long) n);
          } catch (Throwable t) {
            throw new RuntimeException(t);
          }
        };
        reportRow(n, "gcd", jvmGcd, gmpGcd);
      }
    } catch (Throwable t) {
      System.out.println("[libgmp] probe failed (" + t + "); SKIP A/B.");
    }
  }

  private static void checkGmpVector(int n, long[] a, long[] b, long[] m,
      MethodHandle mulN, MethodHandle divQr, MethodHandle gcdFn) {
    try {
      BigInteger xa = limbsValue(a, a.length);
      BigInteger xb = limbsValue(b, b.length);
      BigInteger xm = limbsValue(m, m.length);
      long[] rp = new long[2 * n];
      mulN.invokeExact(MemorySegment.ofArray(rp), MemorySegment.ofArray(a),
          MemorySegment.ofArray(b), (long) n);
      boolean mulOk = limbsValue(rp, rp.length).equals(xa.multiply(xb));
      long[] qp = new long[2 * n + 1];
      long[] rr = new long[n];
      long[] nn = new long[2 * n];
      System.arraycopy(a, 0, nn, 0, n);
      System.arraycopy(b, 0, nn, n, Math.min(b.length, n));
      BigInteger xn = limbsValue(nn, nn.length);
      // tdiv_qr with qxn = 0 divides the full 2n-limb numerator.
      sink = (long) divQr.invokeExact(MemorySegment.ofArray(qp), MemorySegment.ofArray(rr), 0L,
          MemorySegment.ofArray(nn), (long) nn.length, MemorySegment.ofArray(m),
          (long) n);
      BigInteger[] qr = xn.divideAndRemainder(xm);
      boolean divOk = limbsValue(qp, qp.length).equals(qr[0])
          && limbsValue(rr, rr.length).equals(qr[1]);
      long[] gp = new long[n + 1];
      sink = (long) gcdFn.invokeExact(MemorySegment.ofArray(gp), MemorySegment.ofArray(a),
          (long) n, MemorySegment.ofArray(m), (long) n);
      boolean gcdOk =
          limbsValue(gp, gp.length).equals(xa.gcd(xm));
      if (!mulOk || !divOk || !gcdOk) {
        System.out.println("[libgmp] vector n=" + n + " MISMATCH "
            + "(mul=" + mulOk + " div=" + divOk + " gcd=" + gcdOk
            + "); probe is informational only, suite continues.");
      }
    } catch (Throwable t) {
      System.out.println("[libgmp] vector n=" + n + " error (" + t
          + "); probe is informational only, suite continues.");
    }
  }

  private static void reportRow(int n, String op, Runnable jvm, Runnable gmp) {
    // Warmup, then measure.
    for (int i = 0; i < 200; i++) {
      jvm.run();
      gmp.run();
    }
    int iters = n <= 4 ? 2000 : 200;
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      jvm.run();
    }
    long tj = System.nanoTime() - t0;
    t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      gmp.run();
    }
    long tg = System.nanoTime() - t0;
    double jns = (double) tj / iters;
    double gns = (double) tg / iters;
    double ratio = jns == 0 ? Double.NaN : gns / jns;
    System.out.println("| " + n + " (" + (n * 64) + ") | " + op + " | "
        + String.format("%.1f", jns) + " | " + String.format("%.1f", gns) + " | "
        + String.format("%.3f", ratio) + " |");
  }

  // ------------------------------------------------------------------ driver

  public static void main(String[] args) {
    chargeBytes();
    boxIS();
    integerArithmetic();
    integerComparisons();
    showLift();
    showCharging();
    ratioReduce();
    ratioRefusals();
    smallAddSub();
    smallMulSqr();
    smallQuotRem();
    smallGcd();
    smallMulModPowMod();
    libgmpProbe();
    System.out.println("Wave16BigNatAndRatioCheck: " + checks + " checks passed");
  }
}
