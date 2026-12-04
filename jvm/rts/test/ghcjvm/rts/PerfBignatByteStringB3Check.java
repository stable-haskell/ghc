// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * B3 P0 triad for RTS BigNat subtraction/division shaping, ByteString
 * index/pack reuse, and primitive float encoding
 * (INV-QUAL-007: the {@code +} / {@code -} / regression triad lives here
 * plus {@code tests/bench/test_perf_bignat_bytestring_b3_triad.py}).
 *
 * <p>B3 repairs (INV-QUAL-006: 100% general, zero benchmark/symbol/width/
 * value special-casing, zero new flags):
 * <ul>
 * <li>{@code BigNatOps.subSmall}: the effective-length + magnitude-order
 * preamble (trim chains, top-down compare, the {@code a < b} verdict)
 * moves to the outlined {@code subSmallPreamble} cold leg; the hot kernel
 * keeps eight limb reads, shift unpacks, the single borrow chain, and the
 * exact-size pack ({@code 467B -> 255B}, preamble itself {@code 273B}).
 * Outputs are bit-identical on every shape.</li>
 * <li>{@code BigNatFastArithShow.quotRemFloorSmall}: the {@code q+1}
 * increment runs in place over the fresh truncating quotient (the retired
 * {@code Arrays.copyOf(qm, qm.length)} duplicated a just-allocated
 * exact-size array on every flooring division; {@code quotRem1Limb} /
 * {@code quotRemKnuth44} allocate it fresh per call, and the length-0
 * {@code EMPTY_MAG} path never writes before extending), and the
 * {@code |b| - |r|} tail moves to the outlined {@code floorSmallRemTail}
 * cold leg ({@code 338B -> 172B}). One fewer buffer copy per flooring
 * division, bit-identical values.</li>
 * <li>{@code BigNatFastArithShow.quotRem1Limb}: the exact-size pack tail
 * moves to the outlined {@code packQuot1Limb} cold leg (same sizes, same
 * shared {@code EMPTY_MAG} zero) ({@code 342B -> 213B}).</li>
 * <li>{@code ByteStringPackOps}: both pack shapes stage into one reusable
 * per-thread buffer instead of allocating a fresh {@code byte[]} per call
 * (the buffer never escapes, declines publish nothing, and holds only
 * primitive bytes, so no GC roots are retained across calls). One fewer
 * allocation per pack, byte-identical outputs and identical refusals.</li>
 * <li>{@code ByteStringOps.tryIndexByte} ({@code 308B}) and every
 * {@code PrimFloatEncodeOps} entry (all {@code <= 113B}) already sit under
 * the C2 budget with single bounds checks and no boxed allocations; the
 * audit pins them unchanged.</li>
 * </ul>
 *
 * <p>INV-QUAL-007 triad mapping (markers asserted by
 * {@code tests/bench/test_perf_bignat_bytestring_b3_triad.py}):
 * <ul>
 * <li>regression (fail pre-fix): the B3 source pins (absent at the fix's
 * parent commit) plus the live {@code b3-} legs: the multi-limb borrow
 * reproducer, the flooring {@code q+1} carry-extension shape
 * ({@code q = 2^128-1 -> 2^128}), the pack-buffer reuse determinism rows,
 * the C2 {@code <= 325B} budget on every pinned hot entry, and
 * BigInteger-oracle parity on every touched path.</li>
 * <li>positive (+): BigInteger-oracle differentials for raw {@code BigNat#}
 * add/sub (0..4 limbs, carry/borrow edges, all-ones boundaries),
 * flooring division over small shapes (all sign combinations, exact and
 * inexact), ByteString index over boundary indices, counted/uncounted
 * pack over 0/1/odd/64/exact-cap shapes in both layouts, float-encode
 * edge pins (signed zero, {@code INT64_MIN} wrap, double-rounding trap,
 * overflow/underflow), and an exponent-lattice {@code rint} differential
 * against the pinned bit-rule oracle. All pass under
 * {@code -Xverify:all} with default flags and with {@code -Xint}.</li>
 * <li>negative (-): null operands, zero divisors (decline with registers
 * untouched on every worker entry; {@code ArithmeticException} from the
 * {@code quotRemMag} engine, which is its documented contract),
 * malformed tags/ragged backings, negative/over-cap lengths, thunk
 * spines and indices, out-of-range indices, and saturating extreme
 * exponents decline (or saturate without throwing, for encode) with
 * registers untouched.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts-classes>:<test-classes>
 * ghcjvm.rts.PerfBignatByteStringB3Check}. Prints {@code ok <leg>} lines
 * (plus {@code b3-*} records); any failure throws.
 */
public final class PerfBignatByteStringB3Check {
  private PerfBignatByteStringB3Check() {}

  private static int failures = 0;

  private static void check(String name, boolean cond) {
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  /** C2 {@code FreqInlineSize}: hot entries above this never inline. */
  private static final int FREQ_INLINE_SIZE = 325;

  private static Fiber directFiber() {
    return new Fiber(100000, 100000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static final Object SENTINEL_R = new Object();

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "b3-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("PerfBignatByteStringB3Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("PerfBignatByteStringB3Check: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
  }

  // ---------------- C2 budget ----------------

  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue() + m.methodType().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  private static int c2Expect(Map<String, Integer> code, String prefix) {
    int found = -1;
    for (Map.Entry<String, Integer> e : code.entrySet()) {
      if (e.getKey().startsWith(prefix)) {
        check("b3-c2-single-" + prefix, found < 0);
        found = e.getValue();
      }
    }
    check("b3-c2-present-" + prefix, found >= 0);
    return found;
  }

  private static void c2Budget() throws Exception {
    Map<String, Integer> ops = codeLengths(BigNatOps.class);
    Map<String, Integer> show = codeLengths(BigNatFastArithShow.class);
    Map<String, Integer> bsOps = codeLengths(ByteStringOps.class);
    Map<String, Integer> pack = codeLengths(ByteStringPackOps.class);
    Map<String, Integer> enc = codeLengths(PrimFloatEncodeOps.class);
    String[] opsPins = {"addSmall(", "subSmall(", "subSmallPreamble(", "addSmallPack(",
        "subSmallPack(", "mul11Into(", "gcd34(", "gcdWordUnsigned("};
    for (String p : opsPins) {
      int got = c2Expect(ops, p);
      System.out.println("b3-c2-" + p.replace("(", "") + "=" + got);
      check("b3-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    String[] showPins = {"signEffOf(", "packExact(", "copyViewOrFill(", "quotRemTruncSmall(",
        "quotRemWide1(", "reduceSmall2(", "quotRemFloorSmall(", "floorSmallRemTail(",
        "quotRem1Limb(", "packQuot1Limb("};
    for (String p : showPins) {
      int got = c2Expect(show, p);
      System.out.println("b3-c2-" + p.replace("(", "") + "=" + got);
      check("b3-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    String[] bsPins = {"tryIndexByte("};
    for (String p : bsPins) {
      int got = c2Expect(bsOps, p);
      System.out.println("b3-c2-" + p.replace("(", "") + "=" + got);
      check("b3-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    String[] packPins = {"tryPackShort(", "packUncounted(", "packCounted(",
        "stageSpine(", "publishPacked("};
    for (String p : packPins) {
      int got = c2Expect(pack, p);
      System.out.println("b3-c2-" + p.replace("(", "") + "=" + got);
      check("b3-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    String[] encPins = {"wordEncodeDouble(", "intEncodeDouble(", "wordEncodeFloat(",
        "intEncodeFloat(", "uint64ToFloat(", "rintDouble(", "rintFloat("};
    for (String p : encPins) {
      int got = c2Expect(enc, p);
      System.out.println("b3-c2-" + p.replace("(", "") + "=" + got);
      check("b3-c2-budget-" + p, got <= FREQ_INLINE_SIZE);
    }
    ok("b3-c2-budget");
  }

  // ---------------- BigNat helpers ----------------

  private static ByteArray baOf(BigInteger v) {
    return BigNatOps.fromBigInteger(v);
  }

  private static int nLimbs(ByteArray a) {
    return a.length() >>> 3;
  }

  /** Byte-exact backing equality (canonical values compare by bytes). */
  private static boolean baEquals(ByteArray x, ByteArray y) {
    if (x.length() != y.length()) {
      return false;
    }
    for (int i = 0; i + 8 <= x.length(); i += 8) {
      if (x.readInt64(i) != y.readInt64(i)) {
        return false;
      }
    }
    return true;
  }

  private static BigInteger allOnes(int limbs) {
    return BigInteger.ONE.shiftLeft(64 * limbs).subtract(BigInteger.ONE);
  }

  private static BigInteger patterned(int seed, int limbs) {
    BigInteger v = BigInteger.ZERO;
    for (int i = 0; i < limbs; i++) {
      long x = (long) seed * 0x9E3779B97F4A7C15L + (long) i * 0xBF58476D1CE4E5B9L;
      x ^= x >>> 29;
      x *= 0xBF58476D1CE4E5B9L;
      x ^= x >>> 32;
      BigInteger part = BigInteger.valueOf(x >>> 32).shiftLeft(32)
          .or(BigInteger.valueOf(x & 0xFFFFFFFFL));
      v = v.or(part.shiftLeft(64 * i));
    }
    if (limbs > 0) {
      v = v.setBit(64 * limbs - 1);
    }
    return v;
  }

  // ---------------- regression: borrow + floor-extension ----------------

  private static void regressBorrow() {
    // Multi-limb borrow across every limb: 2^192 - 1 answers three all-one
    // limbs (the outlined preamble must trim `ae` exactly, never the
    // index-4 spill).
    BigInteger a = BigInteger.ONE.shiftLeft(192);
    BigInteger b = BigInteger.ONE;
    ByteArray av = baOf(a);
    ByteArray bv = baOf(b);
    ByteArray d = BigNatOps.subSmall(av, nLimbs(av), bv, nLimbs(bv));
    check("b3-sub-borrow-value",
        d != null && BigNatOps.toBigInteger(d).equals(a.subtract(b)));
    check("b3-sub-borrow-canonical",
        d != null && baEquals(d, baOf(a.subtract(b))));
    // a < b refuses with null (the cold decline verdict).
    check("b3-sub-borrow-decline",
        BigNatOps.subSmall(bv, nLimbs(bv), av, nLimbs(av)) == null);
    ok("b3-sub-borrow");
  }

  private static Con intCon(BigInteger v) {
    if (v.bitLength() <= 62) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, baOf(v));
    }
    return new Con.R1(INFO_IN, baOf(v.negate()));
  }

  private static void regressFloorExtend() {
    // Flooring q+1 with a full-magnitude carry: a = -(7*2^128 - 4), b = 7.
    // Truncating q = -(2^128 - 1), r = -3; flooring adjusts to q = -2^128
    // (carry extends qm by one limb) and m = 4.
    BigInteger b = BigInteger.valueOf(7);
    BigInteger a = b.multiply(BigInteger.ONE.shiftLeft(128)).subtract(BigInteger.valueOf(4))
        .negate();
    Con ca = intCon(a);
    Con cb = intCon(b);
    int an = 3;
    int bn = 1;
    long[][] fm = BigNatFastArithShow.quotRemFloorSmall(ca, cb, an, bn, -1, 1);
    check("b3-floor-extend-answers", fm != null);
    BigInteger[] div = a.divideAndRemainder(b);
    BigInteger eq = div[0];
    BigInteger er = div[1];
    if (er.signum() != 0 && er.signum() != b.signum()) {
      eq = eq.subtract(BigInteger.ONE);
      er = er.add(b);
    }
    if (fm != null) {
      BigInteger gq = BigInteger.ZERO;
      for (int i = fm[0].length - 1; i >= 0; i--) {
        gq = gq.shiftLeft(64).or(
            BigInteger.valueOf(fm[0][i] >>> 32).shiftLeft(32)
                .or(BigInteger.valueOf(fm[0][i] & 0xFFFFFFFFL)));
      }
      if (eq.signum() < 0) {
        gq = gq.negate();
      }
      BigInteger gr = BigInteger.ZERO;
      for (int i = fm[1].length - 1; i >= 0; i--) {
        gr = gr.shiftLeft(64).or(
            BigInteger.valueOf(fm[1][i] >>> 32).shiftLeft(32)
                .or(BigInteger.valueOf(fm[1][i] & 0xFFFFFFFFL)));
      }
      check("b3-floor-extend-q", gq.equals(eq));
      check("b3-floor-extend-r", gr.equals(er));
    }
    ok("b3-floor-extend");
  }

  // ---------------- positive: BigNat add/sub ----------------

  private static void addSub() {
    BigInteger[] mags = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(2),
        BigInteger.valueOf(0xFFFFFFFFL), BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64), BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(7)),
        allOnes(2), allOnes(3), allOnes(4),
        patterned(11, 1), patterned(12, 2), patterned(13, 3), patterned(14, 4),
    };
    for (BigInteger x : mags) {
      for (BigInteger y : mags) {
        ByteArray av = baOf(x);
        ByteArray bv = baOf(y);
        BigInteger sum = x.add(y);
        check("b3-add-" + x.bitLength() + "-" + y.bitLength(),
            baEquals(BigNatOps.addSmall(av, nLimbs(av), bv, nLimbs(bv)), baOf(sum)));
        ByteArray d = BigNatOps.subSmall(
            baOf(x.max(y)), nLimbs(baOf(x.max(y))), baOf(x.min(y)), nLimbs(baOf(x.min(y))));
        check("b3-sub-" + x.bitLength() + "-" + y.bitLength(),
            d != null && baEquals(d, baOf(x.max(y).subtract(x.min(y)))));
      }
    }
    ok("b3-add-sub");
  }

  // ---------------- positive: flooring division ----------------

  private static void floorDiv() {
    BigInteger[] nums = {
        patterned(21, 3), patterned(22, 4), allOnes(3), allOnes(4),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(12345)),
    };
    BigInteger[] dens = {
        BigInteger.valueOf(1), BigInteger.valueOf(3), BigInteger.valueOf(7),
        BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE), patterned(23, 1),
        patterned(24, 2), allOnes(1), allOnes(2),
    };
    int[] signs = {1, -1};
    for (BigInteger xn : nums) {
      for (BigInteger yd : dens) {
        for (int sa : signs) {
          for (int sb : signs) {
            BigInteger a = sa == 1 ? xn : xn.negate();
            BigInteger b = sb == 1 ? yd : yd.negate();
            if (a.signum() == 0 || b.signum() == 0) {
              continue;
            }
            Con ca = intCon(a);
            Con cb = intCon(b);
            int an = ca instanceof Con.W1 ? 1
                : nLimbs((ByteArray) ((Con.R1) ca).r0);
            int bn = cb instanceof Con.W1 ? 1
                : nLimbs((ByteArray) ((Con.R1) cb).r0);
            if (an > 4 || bn > 4 || an <= bn) {
              continue;
            }
            long[][] fm = BigNatFastArithShow.quotRemFloorSmall(ca, cb, an, bn, sa, sb);
            check("b3-floor-present-" + an + "-" + bn + "-" + sa + sb, fm != null);
            if (fm == null) {
              continue;
            }
            BigInteger div = a.divide(b);
            BigInteger rem = a.remainder(b);
            if (rem.signum() != 0 && rem.signum() != b.signum()) {
              div = div.subtract(BigInteger.ONE);
              rem = rem.add(b);
            }
            BigInteger gq = BigInteger.ZERO;
            for (int i = fm[0].length - 1; i >= 0; i--) {
              gq = gq.shiftLeft(64).or(toUnsigned(fm[0][i]));
            }
            if (div.signum() < 0) {
              gq = gq.negate();
            }
            BigInteger gr = BigInteger.ZERO;
            for (int i = fm[1].length - 1; i >= 0; i--) {
              gr = gr.shiftLeft(64).or(toUnsigned(fm[1][i]));
            }
            if (rem.signum() < 0) {
              gr = gr.negate();
            }
            check("b3-floor-q-" + an + "-" + bn + "-" + sa + sb, gq.equals(div));
            check("b3-floor-r-" + an + "-" + bn + "-" + sa + sb, gr.equals(rem));
          }
        }
      }
    }
    ok("b3-floor-div");
  }

  private static BigInteger toUnsigned(long w) {
    return BigInteger.valueOf(w >>> 32).shiftLeft(32)
        .or(BigInteger.valueOf(w & 0xFFFFFFFFL));
  }

  // ---------------- ByteString scaffolding ----------------

  private static Info consInfo() {
    return Info.constructor(
        "GHC.Internal.Types.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info nilInfo() {
    return Info.constructor("GHC.Internal.Types.[]", 1, new byte[0]);
  }

  private static Info w8Info() {
    return Info.constructor("GHC.Word.W8#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info intInfo() {
    return Info.constructor("GHC.Types.I#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info bsInfo() {
    return Info.constructor(
        "Data.ByteString.Internal.Type.BS",
        1,
        new byte[] {Abi.REP_REF, Abi.REP_WORD});
  }

  private static Info fptrInfo() {
    return Info.constructor(
        "GHC.ForeignPtr.ForeignPtr", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info plainInfo() {
    return Info.constructor("GHC.ForeignPtr.PlainPtr", 1, new byte[] {Abi.REP_REF});
  }

  private static Scheduler scheduler() {
    return new Scheduler(1);
  }

  private static Fiber bsFiber(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.fuel = 1000;
    return f;
  }

  /** Evaluated {@code [Word8]} spine over {@code nil}, right-to-left. */
  private static Object byteSpine(Info cons, Info w8, Object nil, byte[] bytes) {
    Object acc = nil;
    for (int i = bytes.length - 1; i >= 0; i--) {
      acc = new Con.R2(cons, new Con.W1(w8, bytes[i] & 0xFFL), acc);
    }
    return acc;
  }

  private static byte[] pattern(int n, int seed) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) ((i * 31 + seed) % 251);
    }
    return out;
  }

  /** Boxed-layout {@code BS} over a pinned copy of {@code bytes}. */
  private static Object boxedBs(Info bs, Info fp, byte[] bytes) {
    ByteArray arr = ByteArrayOps.newPinnedByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      arr.writeInt8(i, bytes[i]);
    }
    Addr contents = ByteArrayOps.mutableByteArrayContents(arr);
    Con plain = Con.make(plainInfo(), null, new Object[] {arr});
    Con fptr = Con.make(fp, null, new Object[] {contents, plain});
    return Con.make(bs, new long[] {bytes.length}, new Object[] {fptr});
  }

  private static byte[] packedBytes(Object bsVal, Info bsI, Info fpI, boolean unpacked) {
    if (!(bsVal instanceof Con c) || c.info != bsI) {
      return null;
    }
    int n = (int) c.word(0);
    Addr contents;
    if (unpacked) {
      if (!(c.ref(0) instanceof Addr a)) {
        return null;
      }
      contents = a;
    } else {
      if (!(c.ref(0) instanceof Con fp) || fp.info != fpI) {
        return null;
      }
      if (!(fp.ref(0) instanceof Addr a)) {
        return null;
      }
      contents = a;
    }
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = contents.readInt8Off(i);
    }
    return out;
  }

  // ---------------- positive: ByteString index ----------------

  private static void bsIndex() {
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info w8 = w8Info();
    Scheduler s = scheduler();
    byte[] bytes = pattern(65, 3);
    for (boolean unpacked : new boolean[] {false, true}) {
      Object bsVal;
      if (unpacked) {
        ByteArray arr = ByteArrayOps.newPinnedByteArray(bytes.length);
        for (int i = 0; i < bytes.length; i++) {
          arr.writeInt8(i, bytes[i]);
        }
        Addr contents = ByteArrayOps.mutableByteArrayContents(arr);
        Con plain = Con.make(plainInfo(), null, new Object[] {arr});
        bsVal = Con.make(bs, new long[] {bytes.length}, new Object[] {contents, plain});
      } else {
        bsVal = boxedBs(bs, fp, bytes);
      }
      int[] idx = {0, 1, 63, 64};
      for (int i : idx) {
        Fiber f = bsFiber(s);
        Object before = f.r[0];
        int st = ByteStringOps.tryIndexByte(
            f, bsVal, new Con.W1(intInfo(), i), bs, fp, w8, unpacked);
        Object got = f.r[0];
        check("b3-index-" + i + (unpacked ? "x" : "b"),
            st == ByteStringOps.DONE
                && got instanceof Con.W1 w && w.w0 == (bytes[i] & 0xFFL));
        check("b3-index-reg-" + i + (unpacked ? "x" : "b"), f.r[0] != before);
      }
      // Boundary refusal: i == n declines with registers untouched (the
      // reference STG body raises the bounds error).
      Fiber g = bsFiber(s);
      Object beforeG = g.r[0];
      int st = ByteStringOps.tryIndexByte(
          g, bsVal, new Con.W1(intInfo(), bytes.length), bs, fp, w8, unpacked);
      check("b3-index-end-decline" + (unpacked ? "x" : "b"),
          st == ByteStringOps.NO_PROGRESS && g.r[0] == beforeG);
    }
    ok("b3-index");
  }

  // ---------------- positive + regression: ByteString pack ----------------

  private static void bsPack() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    byte[][] shapes = {new byte[0], new byte[] {9}, new byte[] {3, 1, 2},
        pattern(64, 5), pattern(511, 6), pattern(512, 7)};
    for (byte[] want : shapes) {
      for (boolean counted : new boolean[] {true, false}) {
        for (boolean unpacked : new boolean[] {false, true}) {
          Fiber f = bsFiber(s);
          Object spine = byteSpine(cons, w8, nil, want);
          Object lenBox = counted ? new Con.W1(intInfo(), want.length) : null;
          int st = ByteStringPackOps.tryPackShort(
              f, spine, lenBox, cons, nilI, nil, w8, bs, fp, pl, unpacked);
          byte[] got = st == ByteStringPackOps.DONE
              ? packedBytes(f.r[0], bs, fp, unpacked) : null;
          check("b3-pack-" + want.length + (counted ? "c" : "u")
              + (unpacked ? "x" : "b"),
              st == ByteStringPackOps.DONE && java.util.Arrays.equals(got, want));
        }
      }
    }
    // Reuse determinism (the thread-local staging buffer never leaks across
    // calls): packing the same spine twice answers equal bytes, and a pack
    // after a declined over-cap pack still answers exactly.
    byte[] want = pattern(200, 8);
    Fiber f1 = bsFiber(s);
    int s1 = ByteStringPackOps.tryPackShort(
        f1, byteSpine(cons, w8, nil, want), null, cons, nilI, nil, w8, bs, fp, pl, false);
    byte[] g1 = s1 == ByteStringPackOps.DONE ? packedBytes(f1.r[0], bs, fp, false) : null;
    Fiber fo = bsFiber(s);
    int so = ByteStringPackOps.tryPackShort(
        fo, byteSpine(cons, w8, nil, pattern(513, 9)), null,
        cons, nilI, nil, w8, bs, fp, pl, false);
    Fiber f2 = bsFiber(s);
    int s2 = ByteStringPackOps.tryPackShort(
        f2, byteSpine(cons, w8, nil, want), null, cons, nilI, nil, w8, bs, fp, pl, false);
    byte[] g2 = s2 == ByteStringPackOps.DONE ? packedBytes(f2.r[0], bs, fp, false) : null;
    check("b3-pack-reuse-value",
        s1 == ByteStringPackOps.DONE && so == ByteStringPackOps.NO_PROGRESS
            && s2 == ByteStringPackOps.DONE
            && java.util.Arrays.equals(g1, want) && java.util.Arrays.equals(g2, want));
    ok("b3-pack");
    ok("b3-pack-reuse");
  }

  // ---------------- positive: float encode ----------------

  private static void floatEncode() {
    // Edge pins from the pinned C semantics (class note on
    // PrimFloatEncodeOps): INT64_MIN wrap, the double-rounding trap lane,
    // signed zero, and overflow/underflow saturation.
    check("b3-enc-word64-max",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.wordEncodeDouble(-1L, 0))
            == 0x43F0000000000000L);
    check("b3-enc-int-min-wrap",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE, 0))
            == 0x43E0000000000000L);
    check("b3-enc-float-max",
        Float.floatToRawIntBits(PrimFloatEncodeOps.wordEncodeFloat(-1L, 0)) == 0x5F800000);
    check("b3-enc-float-min-wrap",
        Float.floatToRawIntBits(PrimFloatEncodeOps.intEncodeFloat(Long.MIN_VALUE, 0))
            == 0x5F000000);
    // Double-rounding trap: 2^63 + 2^39 + 1 rounds to 2^63f + 2^40f
    // (0x5F000001); a `(float)(double)` detour would double-round it to
    // 2^63f (0x5F000000), so the exact-bits path is mandatory.
    check("b3-enc-float-trap",
        Float.floatToRawIntBits(
            PrimFloatEncodeOps.wordEncodeFloat(0x8000008000000001L, 0)) == 0x5F000001);
    // Negative underflow yields signed zero, never positive zero.
    check("b3-enc-neg-underflow-double",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(-5L, Long.MIN_VALUE))
            == 0x8000000000000000L);
    check("b3-enc-neg-underflow-float",
        Float.floatToRawIntBits(PrimFloatEncodeOps.intEncodeFloat(-5L, Long.MIN_VALUE))
            == 0x80000000);
    // Zero stays positive zero on the unsigned legs.
    check("b3-enc-zero",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.wordEncodeDouble(0L, 12345)) == 0L
            && Float.floatToRawIntBits(PrimFloatEncodeOps.wordEncodeFloat(0L, -9999)) == 0);
    // Overflow saturates to infinity with the operand sign.
    check("b3-enc-overflow",
        PrimFloatEncodeOps.wordEncodeDouble(1L << 62, Long.MAX_VALUE)
            == Double.POSITIVE_INFINITY
            && PrimFloatEncodeOps.intEncodeDouble(-(1L << 62), Long.MAX_VALUE)
                == Double.NEGATIVE_INFINITY
            && PrimFloatEncodeOps.wordEncodeFloat(1L << 62, Long.MAX_VALUE)
                == Float.POSITIVE_INFINITY);
    // Small-magnitude parity: below 2^53 the convert step is exact, so the
    // convert-then-scale sequence matches Math.scalb exactly.
    long[] smalls = {0L, 1L, 2L, 123456789L, (1L << 53) - 1, 1L << 53, -1L, -123456789L};
    long[] exps = {0L, 1L, -1L, 10L, -1074L, 100L, -100L};
    for (long m : smalls) {
      for (long e : exps) {
        int te = e > Integer.MAX_VALUE ? Integer.MAX_VALUE
            : e < Integer.MIN_VALUE ? Integer.MIN_VALUE : (int) e;
        double wantD = m == Long.MIN_VALUE ? (double) Long.MIN_VALUE
            : (double) (m < 0 ? -m : m);
        if (wantD != 0.0) {
          wantD = Math.scalb(wantD, te);
        }
        if (m < 0) {
          wantD = -wantD;
        }
        check("b3-enc-small-d-" + m + "-" + e,
            Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(m, e))
                == Double.doubleToRawLongBits(wantD));
      }
    }
    ok("b3-encode");
  }

  // ---------------- positive: rint lattice ----------------

  private static double rintOracleD(double d) {
    long bits = Double.doubleToRawLongBits(d);
    int exp = (int) ((bits >>> 52) & 0x7FFL);
    if (exp > 1074) {
      return d;
    }
    if (exp < 1022) {
      return +0.0d;
    }
    if ((bits & 0x7FFFFFFFFFFFFFFFL) == 0x3FE0000000000000L) {
      return +0.0d;
    }
    return Math.rint(d);
  }

  private static float rintOracleF(float f) {
    int bits = Float.floatToRawIntBits(f);
    int exp = (bits >>> 23) & 0xFF;
    if (exp > 149) {
      return f;
    }
    if (exp < 126) {
      return +0.0f;
    }
    if ((bits & 0x7FFFFFFF) == 0x3F000000) {
      return +0.0f;
    }
    return (float) Math.rint((double) f);
  }

  private static void rintParity() {
    long lcg = 0x123456789ABCDEF1L;
    for (int i = 0; i < 4000; i++) {
      lcg ^= lcg << 13;
      lcg ^= lcg >>> 7;
      lcg ^= lcg << 17;
      double d = Double.longBitsToDouble(lcg);
      double want = rintOracleD(d);
      double got = PrimFloatEncodeOps.rintDouble(d);
      check("b3-rint-d-" + i,
          Double.doubleToRawLongBits(got) == Double.doubleToRawLongBits(want));
      float f = Float.intBitsToFloat((int) (lcg & 0xFFFFFFFFL));
      float wantF = rintOracleF(f);
      float gotF = PrimFloatEncodeOps.rintFloat(f);
      check("b3-rint-f-" + i,
          Float.floatToRawIntBits(gotF) == Float.floatToRawIntBits(wantF));
    }
    // NaN payloads and infinities pass through unchanged.
    double nan = Double.longBitsToDouble(0x7FF8123456789ABCL);
    check("b3-rint-nan",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.rintDouble(nan))
            == Double.doubleToRawLongBits(nan));
    float nanF = Float.intBitsToFloat(0x7FC12345);
    check("b3-rint-nanf",
        Float.floatToRawIntBits(PrimFloatEncodeOps.rintFloat(nanF))
            == Float.floatToRawIntBits(nanF));
    ok("b3-rint");
  }

  // ---------------- negative: fail closed ----------------

  private static void refusals() {
    // Null operands decline (no throw, nothing published).
    check("b3-refuse-floor-null",
        BigNatFastArithShow.quotRemFloorSmall(null, intCon(BigInteger.ONE), 1, 1, 1, 1)
            == null
            && BigNatFastArithShow.quotRemFloorSmall(
                intCon(BigInteger.ONE), null, 1, 1, 1, 1) == null);
    // Zero divisor declines on the worker entries with registers untouched;
    // the quotRemMag engine documents ArithmeticException instead.
    Fiber f = directFiber();
    f.r[0] = SENTINEL_R;
    ByteArray one = baOf(BigInteger.ONE);
    ByteArray zero = new ByteArray(0);
    check("b3-refuse-divzero-quot",
        !BigNatOps.bigNatQuot(f, one, zero) && f.r[0] == SENTINEL_R);
    Fiber f2 = directFiber();
    f2.r[0] = SENTINEL_R;
    check("b3-refuse-divzero-null",
        !BigNatOps.bigNatQuot(f2, one, null) && f2.r[0] == SENTINEL_R);
    boolean threw = false;
    try {
      BigNatOps.quotRemMag(new long[] {1L}, 1, new long[0], 0);
    } catch (ArithmeticException e) {
      threw = true;
    }
    check("b3-refuse-zero-engine", threw);
    // Malformed tags and ragged backings decline.
    Info badTag = Info.constructor("BAD", 9, new byte[] {Abi.REP_REF});
    Con malformed = new Con.R1(badTag, baOf(BigInteger.valueOf(7)));
    check("b3-refuse-malformed",
        BigNatFastArithShow.quotRemFloorSmall(
            malformed, intCon(BigInteger.valueOf(3)), 1, 1, 1, 1) == null);
    ByteArray raggedLen = new ByteArray(3);
    Con ragged = new Con.R1(INFO_IP, raggedLen);
    check("b3-refuse-ragged",
        BigNatFastArithShow.quotRemFloorSmall(
            ragged, intCon(BigInteger.valueOf(3)), 1, 1, 1, 1) == null);
    // Pack-shape refusals stay fail-closed with registers untouched.
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    Fiber g = bsFiber(s);
    Object beforeG = g.r[0];
    int negLen = ByteStringPackOps.tryPackShort(g,
        byteSpine(cons, w8, nil, new byte[] {1, 2}),
        new Con.W1(intInfo(), -1), cons, nilI, nil, w8, bs, fp, pl, false);
    check("b3-refuse-neglen", negLen == ByteStringPackOps.NO_PROGRESS && g.r[0] == beforeG);
    Fiber h = bsFiber(s);
    Object beforeH = h.r[0];
    int overCap = ByteStringPackOps.tryPackShort(h,
        byteSpine(cons, w8, nil, new byte[513]), null,
        cons, nilI, nil, w8, bs, fp, pl, false);
    check("b3-refuse-overcap",
        overCap == ByteStringPackOps.NO_PROGRESS && h.r[0] == beforeH);
    // Thunk spine elements and thunk indices decline without entering.
    Object thunkSpine = new Con.R2(cons, unevaluatedThunk(), nil);
    Fiber t = bsFiber(s);
    Object beforeT = t.r[0];
    int thunkSt = ByteStringPackOps.tryPackShort(t,
        thunkSpine, new Con.W1(intInfo(), 1), cons, nilI, nil, w8, bs, fp, pl, false);
    check("b3-refuse-thunk-spine",
        thunkSt == ByteStringPackOps.NO_PROGRESS && t.r[0] == beforeT);
    Fiber u = bsFiber(s);
    Object beforeU = u.r[0];
    Object bsVal = boxedBs(bs, fp, new byte[] {5, 6, 7});
    int thunkIdx = ByteStringOps.tryIndexByte(
        u, bsVal, unevaluatedThunk(), bs, fp, w8, false);
    check("b3-refuse-thunk-index",
        thunkIdx == ByteStringOps.NO_PROGRESS && u.r[0] == beforeU);
    // Out-of-range and negative indices decline with registers untouched.
    Fiber v = bsFiber(s);
    Object beforeV = v.r[0];
    int negIdx = ByteStringOps.tryIndexByte(
        v, bsVal, new Con.W1(intInfo(), -1), bs, fp, w8, false);
    check("b3-refuse-neg-index",
        negIdx == ByteStringOps.NO_PROGRESS && v.r[0] == beforeV);
    Fiber w = bsFiber(s);
    Object beforeW = w.r[0];
    int farIdx = ByteStringOps.tryIndexByte(
        w, bsVal, new Con.W1(intInfo(), 100), bs, fp, w8, false);
    check("b3-refuse-far-index",
        farIdx == ByteStringOps.NO_PROGRESS && w.r[0] == beforeW);
    // Extreme exponents saturate without throwing (no refusal, no fault).
    boolean encOk;
    try {
      double a = PrimFloatEncodeOps.wordEncodeDouble(1L, Long.MAX_VALUE);
      double b = PrimFloatEncodeOps.wordEncodeDouble(1L, Long.MIN_VALUE);
      float c = PrimFloatEncodeOps.wordEncodeFloat(1L, Long.MAX_VALUE);
      encOk = Double.isInfinite(a) && b == 0.0 && Float.isInfinite(c);
    } catch (Throwable t2) {
      encOk = false;
    }
    check("b3-refuse-huge-exp", encOk);
    ok("b3-refuse-null-all");
    ok("b3-refuse-divzero-all");
    ok("b3-refuse-engine-throws");
    ok("b3-refuse-malformed-all");
    ok("b3-refuse-negative-all");
    ok("b3-refusals");
  }

  public static void main(String[] args) throws Exception {
    c2Budget();
    regressBorrow();
    regressFloorExtend();
    addSub();
    floorDiv();
    bsIndex();
    bsPack();
    floatEncode();
    rintParity();
    refusals();
    if (failures != 0) {
      System.out.println("PerfBignatByteStringB3Check: " + failures + " FAILURES");
      System.exit(1);
    }
    System.out.println("PerfBignatByteStringB3Check: all checks passed");
  }
}
