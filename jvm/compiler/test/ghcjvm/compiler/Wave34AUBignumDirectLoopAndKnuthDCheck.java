// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.AotWarmupMain;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Wave 34AU gate: direct/compiled counted-loop modular MAC, pure-limb
 * Knuth-D reciprocal crossover ({@code 32 -> 256} limbs), and the
 * re-pinned show divide-and-conquer threshold.
 *
 * <ul>
 *   <li>Counted shapes: {@link BigNatOps#countedSpecializedShape} tags the
 *   canonical single-accumulator MAC body as {@code 1}, the 15-quad
 *   double-MAC probe body as {@code 2}, the real 16-quad {@code
 *   arithKernel} body (javap-verified against the compiled {@code
 *   benchmarks/suite/tier2/bignum-arith-show/Main.hs}: per-round linear
 *   limbs, two in-body reductions, accumulator MAC, in-body counter step,
 *   MOV epilogue) as {@code 3}, and near-miss bodies (extra quad,
 *   swapped opcodes, out-of-range registers, empty input) as {@code 0};
 *   matched bodies agree with {@link BigInteger} across {@code bits = 64,
 *   256, 2048, 4096, 8192} (both {@code an < bn} and {@code an >= bn}
 *   accumulators), {@code 0/1/32} rounds, and the zero-modulus fault
 *   leg.</li>
 *   <li>Knuth-D: 10,000+ randomized plus adversarial {@code quotRem} pairs
 *   ({@code bn = 2, 3, 4, 16, 31, 32, 33, 64, 128, 255, 256, 257} with
 *   {@code an = bn (divSameLen), bn + 1, 2 * bn}) plus signed {@code
 *   quotRem}/{@code divMod} pairs agree with {@link
 *   BigInteger#divideAndRemainder} (quotient, remainder, reconstruction,
 *   and remainder bounds), including deliberate D3/D4 {@code qhat}
 *   over-estimation triggers (all-ones tops, max remainders, top-equal
 *   segments, single-bit divisors).</li>
 *   <li>Show: {@code integerToStringBytes} is byte-identical to {@link
 *   BigInteger#toString} across {@code 1..300} limbs plus exact
 *   {@code 10^19}/{@code 10^304}/{@code 10^608}/{@code 10^1216} boundary
 *   values, {@code 2^4096 - 159}, negatives, and the
 *   {@code sentinel-t22671} refusal boundary.</li>
 *   <li>Shift/sub: {@code integerShiftL(1, bits)} and {@code integerSub(2 ^
 *   bits, k)} agree with {@link BigInteger} across word-boundary and
 *   multi-thousand-bit shapes.</li>
 *   <li>Sizes: every new hot entry of this wave measures {@code < 325B} of
 *   JVM bytecode straight from the class bytes.</li>
 * </ul>
 *
 * <p>Standalone: {@code main} prints one deterministic summary line; any
 * failure throws. No timings, no network, no native toolchain.
 */
public final class Wave34AUBignumDirectLoopAndKnuthDCheck {
  private Wave34AUBignumDirectLoopAndKnuthDCheck() {}

  private static int passed = 0;
  private static int failed = 0;
  private static final List<String> failures = new ArrayList<>();

  private static void check(boolean cond, String name) {
    if (cond) {
      passed++;
    } else {
      failed++;
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

  public static void main(String[] args) throws Exception {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    shapeTags();
    modMacParity();
    modMacSliceEParity();
    knuthParity();
    divmodWideParity();
    showParity();
    shiftSubParity();
    sizes();
    check(AotWarmupMain.trainBigNatOps(256) == 1, "warmup:train256-green");
    System.out.println("wave34au-bignum-direct-loop-and-knuthd " + passed + " passed, " + failed + " failed");
    if (failed != 0) {
      throw new AssertionError("wave34au failures: " + failures);
    }
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger conToBig(Object o) {
    if (o instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (o instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger m = BigNatOps.toBigInteger(ba);
      return r.info != null && r.info.tag == 3 ? m.negate() : m;
    }
    throw new AssertionError("not an Integer con: " + o);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** {@code Code} attribute {@code code_length} of a named method, parsed from raw class bytes. */
  private static int codeLengthOf(Class<?> cls, String method) throws Exception {
    String res = "/" + cls.getName().replace('.', '/') + ".class";
    byte[] bytes;
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new IllegalStateException("no class bytes for " + cls);
      }
      bytes = in.readAllBytes();
    }
    java.io.DataInputStream d =
        new java.io.DataInputStream(new java.io.ByteArrayInputStream(bytes));
    if (d.readInt() != 0xCAFEBABE) {
      throw new IllegalStateException("bad class magic");
    }
    d.readUnsignedShort();
    d.readUnsignedShort();
    int cpCount = d.readUnsignedShort();
    String[] utf8 = new String[cpCount];
    int i = 1;
    while (i < cpCount) {
      int tag = d.readUnsignedByte();
      switch (tag) {
        case 1 -> {
          utf8[i] = d.readUTF();
          i++;
        }
        case 3, 4 -> {
          d.readInt();
          i++;
        }
        case 5, 6 -> {
          d.readLong();
          i += 2;
        }
        case 7, 8, 16, 19, 20 -> {
          d.readUnsignedShort();
          i++;
        }
        case 9, 10, 11, 12, 17, 18 -> {
          d.readInt();
          i++;
        }
        case 15 -> {
          d.readByte();
          d.readUnsignedShort();
          i++;
        }
        default -> throw new IllegalStateException("bad cp tag " + tag);
      }
    }
    d.readUnsignedShort();
    d.readUnsignedShort();
    d.readUnsignedShort();
    int ifaces = d.readUnsignedShort();
    d.skipBytes(ifaces * 2);
    int fields = d.readUnsignedShort();
    for (int f = 0; f < fields; f++) {
      d.skipBytes(6);
      int attrs = d.readUnsignedShort();
      for (int a = 0; a < attrs; a++) {
        d.skipBytes(2);
        int len = d.readInt();
        d.skipBytes(len);
      }
    }
    int methods = d.readUnsignedShort();
    for (int m = 0; m < methods; m++) {
      d.skipBytes(2);
      String name = utf8[d.readUnsignedShort()];
      d.skipBytes(2);
      int attrs = d.readUnsignedShort();
      for (int a = 0; a < attrs; a++) {
        String aname = utf8[d.readUnsignedShort()];
        int len = d.readInt();
        if (method.equals(name) && "Code".equals(aname)) {
          d.skipBytes(4); // max_stack + max_locals
          return d.readInt(); // code_length
        }
        d.skipBytes(len);
      }
    }
    throw new IllegalStateException("no method " + method);
  }

  // ------------------------------------------------------------- shape tags

  private static String shapeAProg() {
    return BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 3, 0, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 3, 3, 3,
        BigNatOps.COUNTED_OP_INT_ADD, 3, 3, 2,
        BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 3,
        BigNatOps.COUNTED_OP_INT_MOD, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
  }

  private static String shapeBProg() {
    return BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_W_CMP_GE, 32, 2, 3,
        BigNatOps.COUNTED_OP_W_NEG, 33, 2, 0,
        BigNatOps.COUNTED_OP_W_SEL, 34, 32, (2 << 6) | 33,
        BigNatOps.COUNTED_OP_W_ADD, 35, 34, 4,
        BigNatOps.COUNTED_OP_INT_FROM_W, 32, 0, 0,
        BigNatOps.COUNTED_OP_INT_FROM_W, 33, 35, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 34, 32, 1,
        BigNatOps.COUNTED_OP_INT_MUL, 35, 33, 2,
        BigNatOps.COUNTED_OP_INT_ADD, 36, 35, 34,
        BigNatOps.COUNTED_OP_INT_ADD, 37, 36, 3,
        BigNatOps.COUNTED_OP_INT_MOD, 38, 37, 4,
        BigNatOps.COUNTED_OP_INT_MUL, 39, 38, 38,
        BigNatOps.COUNTED_OP_INT_ADD, 40, 0, 39,
        BigNatOps.COUNTED_OP_INT_MOD, 0, 40, 4,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
  }

  /**
   * The real 16-quad {@code arithKernel} body, decoded from the compiled
   * {@code bignum-arith-show} {@code Main.class} constant pool
   * (all three {@code runCountedIntegerLoop} sites share it): per-round
   * linear limbs around the in-body counter step, two in-body reductions,
   * the accumulator MAC, and the MOV epilogue. Register numbers are the
   * observed ones (the matcher is operand-agnostic).
   */
  private static String shapeCProg() {
    return BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 32, 0, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 33, 32, 1,
        BigNatOps.COUNTED_OP_INT_ADD, 36, 35, 33,
        BigNatOps.COUNTED_OP_INT_ADD, 37, 36, 3,
        BigNatOps.COUNTED_OP_W_ADD, 36, 0, 4,
        BigNatOps.COUNTED_OP_INT_FROM_W, 38, 36, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 39, 38, 1,
        BigNatOps.COUNTED_OP_INT_ADD, 42, 41, 39,
        BigNatOps.COUNTED_OP_INT_ADD, 43, 42, 3,
        BigNatOps.COUNTED_OP_INT_MOD, 44, 43, 4,
        BigNatOps.COUNTED_OP_INT_MOD, 45, 37, 4,
        BigNatOps.COUNTED_OP_INT_MUL, 46, 45, 44,
        BigNatOps.COUNTED_OP_INT_ADD, 47, 0, 46,
        BigNatOps.COUNTED_OP_INT_MOD, 48, 47, 4,
        BigNatOps.COUNTED_OP_INT_MOV, 0, 48, 0,
        BigNatOps.COUNTED_OP_W_MOV, 0, 36, 0);
  }

  private static void shapeTags() {
    check(BigNatOps.countedSpecializedShape(shapeAProg()) == 1, "shape:tag-a");
    check(BigNatOps.countedSpecializedShape(shapeBProg()) == 2, "shape:tag-b");
    check(BigNatOps.countedSpecializedShape(shapeCProg()) == 3, "shape:tag-c-real");
    // QUOT/REM in a DIV position keeps the shape (same driver, other op).
    String quotA = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 3, 0, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 3, 3, 3,
        BigNatOps.COUNTED_OP_INT_ADD, 3, 3, 2,
        BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 3,
        BigNatOps.COUNTED_OP_INT_QUOT, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
    check(BigNatOps.countedSpecializedShape(quotA) == 1, "shape:tag-a-quot");
    // All three DIV positions of tag 3 accept QUOT/REM (same driver).
    String quotC = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 32, 0, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 33, 32, 1,
        BigNatOps.COUNTED_OP_INT_ADD, 36, 35, 33,
        BigNatOps.COUNTED_OP_INT_ADD, 37, 36, 3,
        BigNatOps.COUNTED_OP_W_ADD, 36, 0, 4,
        BigNatOps.COUNTED_OP_INT_FROM_W, 38, 36, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 39, 38, 1,
        BigNatOps.COUNTED_OP_INT_ADD, 42, 41, 39,
        BigNatOps.COUNTED_OP_INT_ADD, 43, 42, 3,
        BigNatOps.COUNTED_OP_INT_QUOT, 44, 43, 4,
        BigNatOps.COUNTED_OP_INT_REM, 45, 37, 4,
        BigNatOps.COUNTED_OP_INT_MUL, 46, 45, 44,
        BigNatOps.COUNTED_OP_INT_ADD, 47, 0, 46,
        BigNatOps.COUNTED_OP_INT_MOD, 48, 47, 4,
        BigNatOps.COUNTED_OP_INT_MOV, 0, 48, 0,
        BigNatOps.COUNTED_OP_W_MOV, 0, 36, 0);
    check(BigNatOps.countedSpecializedShape(quotC) == 3, "shape:tag-c-quot-rem");
    // Near misses fall back to the generic runner.
    String extraQuad = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 3, 0, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 3, 3, 3,
        BigNatOps.COUNTED_OP_INT_MOV, 4, 3, 0,
        BigNatOps.COUNTED_OP_INT_ADD, 3, 4, 2,
        BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 3,
        BigNatOps.COUNTED_OP_INT_MOD, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
    check(BigNatOps.countedSpecializedShape(extraQuad) == 0, "shape:miss-extra");
    String swapped = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_MUL, 3, 3, 3,
        BigNatOps.COUNTED_OP_INT_FROM_W, 3, 0, 0,
        BigNatOps.COUNTED_OP_INT_ADD, 3, 3, 2,
        BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 3,
        BigNatOps.COUNTED_OP_INT_MOD, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
    check(BigNatOps.countedSpecializedShape(swapped) == 0, "shape:miss-order");
    String badReg = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 64, 0, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 3, 3, 3,
        BigNatOps.COUNTED_OP_INT_ADD, 3, 3, 2,
        BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 3,
        BigNatOps.COUNTED_OP_INT_MOD, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
    check(BigNatOps.countedSpecializedShape(badReg) == 0, "shape:miss-reg");
    check(BigNatOps.countedSpecializedShape("") == 0, "shape:miss-empty");
    check(BigNatOps.countedSpecializedShape(null) == 0, "shape:miss-null");
  }

  // -------------------------------------------------------- counted parity

  private static final int[] AU_BITS = {64, 256, 2048, 4096, 8192};

  private static BigInteger wantShapeA(
      BigInteger mod, BigInteger cval, long start, int rounds) {
    BigInteger acc = BigInteger.ZERO;
    for (long r = start; r < start + rounds; r++) {
      BigInteger rr = BigInteger.valueOf(r);
      acc = acc.add(rr.multiply(rr).add(cval)).mod(mod);
    }
    return acc;
  }

  private static void modMacParity() {
    BigInteger cval = BigInteger.valueOf(123456789L);
    String bodyA = shapeAProg();
    for (int bits : AU_BITS) {
      BigInteger mod = BigInteger.ONE.shiftLeft(bits).subtract(BigInteger.valueOf(159));
      Object modCon = conInteger(mod);
      Object cCon = conInteger(cval);
      int rounds = 32;
      Fiber f = freshFiber();
      long c0 = f.jvmDirectCharge;
      Con got = BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE,
          conInteger(BigInteger.ZERO),
          new Object[] {modCon, cCon}, new long[] {0L, rounds, 0L, 0L, 1L}, "", bodyA);
      BigInteger want = wantShapeA(mod, cval, 0L, rounds);
      check(got != null && conToBig(got).equals(want) && !f.jvmDirectAbort,
          "counted:a-bits-" + bits);
      check(f.jvmDirectCharge - c0 > 0, "counted:a-charge-" + bits);
      // Nonzero counter start exercises the exit comparison off origin.
      Fiber f5 = freshFiber();
      Con got5 = BigNatOps.runCountedIntegerLoop(f5, BigNatOps.COUNTED_CMP_GE,
          conInteger(BigInteger.ZERO),
          new Object[] {modCon, cCon}, new long[] {5L, 37L, 0L, 0L, 1L}, "", bodyA);
      check(got5 != null && conToBig(got5).equals(wantShapeA(mod, cval, 5L, rounds)),
          "counted:a-offset-" + bits);
    }
    // Wide accumulator start (an >= bn on every round) plus zero/one trips.
    BigInteger mod4096 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    Object modCon = conInteger(mod4096);
    Object cCon = conInteger(cval);
    BigInteger bigAcc = BigInteger.ONE.shiftLeft(300).add(BigInteger.valueOf(987654321L));
    Fiber fw = freshFiber();
    Con gotW = BigNatOps.runCountedIntegerLoop(fw, BigNatOps.COUNTED_CMP_GE,
        conInteger(bigAcc), new Object[] {modCon, cCon},
        new long[] {0L, 32L, 0L, 0L, 1L}, "", shapeAProg());
    BigInteger wantW = bigAcc;
    for (long r = 0; r < 32; r++) {
      BigInteger rr = BigInteger.valueOf(r);
      wantW = wantW.add(rr.multiply(rr).add(cval)).mod(mod4096);
    }
    check(gotW != null && conToBig(gotW).equals(wantW), "counted:a-wide-acc");
    Fiber fz = freshFiber();
    Con zeroTrip = BigNatOps.runCountedIntegerLoop(fz, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.valueOf(9)),
        new Object[] {modCon, cCon}, new long[] {5L, 5L, 0L, 0L, 1L}, "", shapeAProg());
    check(zeroTrip instanceof Con.W1 wz && wz.w0 == 9L, "counted:a-zero-trip");
    Fiber f1 = freshFiber();
    Con oneTrip = BigNatOps.runCountedIntegerLoop(f1, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.ZERO),
        new Object[] {modCon, cCon}, new long[] {0L, 1L, 0L, 0L, 1L}, "", shapeAProg());
    check(oneTrip != null && conToBig(oneTrip).equals(wantShapeA(mod4096, cval, 0L, 1)),
        "counted:a-one-trip");
    // Zero modulus faults exactly like the generic runner.
    Fiber ff = freshFiber();
    Con fault = BigNatOps.runCountedIntegerLoop(ff, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.ZERO),
        new Object[] {conInteger(BigInteger.ZERO), cCon},
        new long[] {0L, 4L, 0L, 0L, 1L}, "", shapeAProg());
    check(fault == null && ff.jvmDirectAbort, "counted:a-fault");
    // Generic-fallback body (extra MOV, shape tag 0) stays exact.
    String fallbackBody = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 3, 0, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 3, 3, 3,
        BigNatOps.COUNTED_OP_INT_MOV, 4, 3, 0,
        BigNatOps.COUNTED_OP_INT_ADD, 3, 4, 2,
        BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 3,
        BigNatOps.COUNTED_OP_INT_MOD, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
    check(BigNatOps.countedSpecializedShape(fallbackBody) == 0, "counted:fallback-tag");
    Fiber fb = freshFiber();
    Con gotB = BigNatOps.runCountedIntegerLoop(fb, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.ZERO),
        new Object[] {modCon, cCon}, new long[] {0L, 32L, 0L, 0L, 1L}, "", fallbackBody);
    check(gotB != null && conToBig(gotB).equals(wantShapeA(mod4096, cval, 0L, 32)),
        "counted:fallback-parity");
    // Double-MAC arithKernel body (shape tag 2) at two widths, simulated
    // round by round in BigInteger through the identical quad order.
    for (int bits : new int[] {256, 4096}) {
      BigInteger mod = BigInteger.ONE.shiftLeft(bits).subtract(BigInteger.valueOf(159));
      BigInteger x1 = BigInteger.valueOf(6364136223846793005L).add(BigInteger.ONE);
      BigInteger x2 = BigInteger.valueOf(1442695040888963407L);
      BigInteger x3 = new BigInteger("9E3779B97F4A7C15", 16);
      long w2 = 607263L;
      long w3 = 0L;
      Fiber f = freshFiber();
      Con got = BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE,
          conInteger(BigInteger.ZERO),
          new Object[] {conInteger(x1), conInteger(x2), conInteger(x3), conInteger(mod)},
          new long[] {0L, 32L, w2, w3, 1L}, "", shapeBProg());
      BigInteger w32 = BigInteger.valueOf(w2).compareTo(BigInteger.valueOf(w3)) >= 0
          ? BigInteger.ONE : BigInteger.ZERO;
      BigInteger w33 = BigInteger.valueOf(-w2);
      BigInteger w34 = w32.signum() != 0 ? BigInteger.valueOf(w2) : w33;
      BigInteger w35 = w34.add(BigInteger.ONE);
      BigInteger acc = BigInteger.ZERO;
      for (long r = 0; r < 32; r++) {
        BigInteger t0 = BigInteger.valueOf(r);
        BigInteger p1 = t0.multiply(x1);
        BigInteger p2 = w35.multiply(x2);
        BigInteger s = p2.add(p1).add(x3).mod(mod);
        acc = acc.add(s.multiply(s)).mod(mod);
      }
      check(got != null && conToBig(got).equals(acc) && !f.jvmDirectAbort,
          "counted:b-bits-" + bits);
    }
    // Negative addend exercises the flooring MOD leg inside the driver.
    BigInteger negC = BigInteger.valueOf(-5L);
    Fiber fn = freshFiber();
    Con gotN = BigNatOps.runCountedIntegerLoop(fn, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.ZERO),
        new Object[] {modCon, conInteger(negC)}, new long[] {0L, 32L, 0L, 0L, 1L}, "",
        shapeAProg());
    check(gotN != null && conToBig(gotN).equals(wantShapeA(mod4096, negC, 0L, 32)),
        "counted:a-neg-addend");
    // Real arithKernel body (shape tag 3) at two widths, simulated round
    // by round in BigInteger through the identical quad order: per-round
    // linear limbs, two in-body reductions, accumulator MAC, in-body
    // counter step, MOV epilogue. The hoisted per-call constants ride a
    // two-MOV prelude (the real 12-quad prelude computes the same regs).
    String preC = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_MOV, 35, 5, 0,
        BigNatOps.COUNTED_OP_INT_MOV, 41, 6, 0);
    for (int bits : new int[] {256, 4096}) {
      BigInteger mod = BigInteger.ONE.shiftLeft(bits).subtract(BigInteger.valueOf(159));
      BigInteger step = BigInteger.valueOf(1442695040888963407L);
      BigInteger cst = new BigInteger("9E3779B97F4A7C15", 16);
      BigInteger xb = BigInteger.valueOf(6364136223846793005L).add(BigInteger.ONE);
      BigInteger yb = xb.add(BigInteger.valueOf(104729L));
      Fiber f = freshFiber();
      long c0 = f.jvmDirectCharge;
      Con got = BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE,
          conInteger(BigInteger.ZERO),
          new Object[] {
            conInteger(step), conInteger(BigInteger.ZERO), conInteger(cst),
            conInteger(mod), conInteger(xb), conInteger(yb)},
          new long[] {0L, 32L, 0L, 0L, 1L, 0L}, preC, shapeCProg());
      BigInteger acc = BigInteger.ZERO;
      for (long r = 0; r < 32; r++) {
        BigInteger x = xb.add(BigInteger.valueOf(r).multiply(step)).add(cst).mod(mod);
        BigInteger y = yb.add(BigInteger.valueOf(r + 1).multiply(step)).add(cst).mod(mod);
        acc = acc.add(x.multiply(y)).mod(mod);
      }
      check(got != null && conToBig(got).equals(acc) && !f.jvmDirectAbort,
          "counted:c-bits-" + bits);
      check(f.jvmDirectCharge - c0 > 0, "counted:c-charge-" + bits);
    }
    // Zero modulus faults exactly like the generic runner (first in-body
    // reduction aborts with the anti-retry cooldown).
    Fiber fz3 = freshFiber();
    Con fault3 = BigNatOps.runCountedIntegerLoop(fz3, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.ZERO),
        new Object[] {
          conInteger(BigInteger.ONE), conInteger(BigInteger.ZERO),
          conInteger(BigInteger.ZERO), conInteger(BigInteger.ZERO),
          conInteger(BigInteger.ZERO), conInteger(BigInteger.ZERO)},
        new long[] {0L, 4L, 0L, 0L, 1L, 0L}, preC, shapeCProg());
    check(fault3 == null && fz3.jvmDirectAbort, "counted:c-fault");
    // Wide accumulator start (an >= bn): the final reduction performs a
    // genuine multi-limb division through the pure-limb leg.
    BigInteger wideAcc =
        mod4096.multiply(BigInteger.valueOf(3)).add(BigInteger.valueOf(12345));
    for (int bits : new int[] {256, 4096}) {
      BigInteger mod = BigInteger.ONE.shiftLeft(bits).subtract(BigInteger.valueOf(159));
      BigInteger step = BigInteger.valueOf(1442695040888963407L);
      BigInteger cst = new BigInteger("9E3779B97F4A7C15", 16);
      BigInteger xb = BigInteger.valueOf(6364136223846793005L).add(BigInteger.ONE);
      BigInteger yb = xb.add(BigInteger.valueOf(104729L));
      BigInteger acc0 = mod.multiply(BigInteger.valueOf(3)).add(BigInteger.valueOf(12345));
      Fiber f = freshFiber();
      Con got = BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE,
          conInteger(acc0),
          new Object[] {
            conInteger(step), conInteger(BigInteger.ZERO), conInteger(cst),
            conInteger(mod), conInteger(xb), conInteger(yb)},
          new long[] {0L, 32L, 0L, 0L, 1L, 0L}, preC, shapeCProg());
      BigInteger acc = acc0;
      for (long r = 0; r < 32; r++) {
        BigInteger x = xb.add(BigInteger.valueOf(r).multiply(step)).add(cst).mod(mod);
        BigInteger y = yb.add(BigInteger.valueOf(r + 1).multiply(step)).add(cst).mod(mod);
        acc = acc.add(x.multiply(y)).mod(mod);
      }
      check(got != null && conToBig(got).equals(acc) && !f.jvmDirectAbort,
          "counted:c-wide-" + bits);
    }
    // Wide QUOT/REM through the pure-limb leg (truncating, both signs).
    String quotW = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 3, 0, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 3, 3, 3,
        BigNatOps.COUNTED_OP_INT_ADD, 3, 3, 2,
        BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 3,
        BigNatOps.COUNTED_OP_INT_QUOT, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
    String remW = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 3, 0, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 3, 3, 3,
        BigNatOps.COUNTED_OP_INT_ADD, 3, 3, 2,
        BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 3,
        BigNatOps.COUNTED_OP_INT_REM, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
    for (BigInteger acc0 : new BigInteger[] {wideAcc, wideAcc.negate()}) {
      Fiber fq = freshFiber();
      Con gotQ = BigNatOps.runCountedIntegerLoop(fq, BigNatOps.COUNTED_CMP_GE,
          conInteger(acc0), new Object[] {modCon, cCon},
          new long[] {0L, 8L, 0L, 0L, 1L}, "", quotW);
      BigInteger wantQ = acc0;
      for (long r = 0; r < 8; r++) {
        BigInteger rr = BigInteger.valueOf(r);
        wantQ = wantQ.add(rr.multiply(rr)).add(cval).divide(mod4096);
      }
      check(gotQ != null && conToBig(gotQ).equals(wantQ) && !fq.jvmDirectAbort,
          "counted:quot-wide-" + (acc0.signum() < 0 ? "neg" : "pos"));
      Fiber fr = freshFiber();
      Con gotR = BigNatOps.runCountedIntegerLoop(fr, BigNatOps.COUNTED_CMP_GE,
          conInteger(acc0), new Object[] {modCon, cCon},
          new long[] {0L, 8L, 0L, 0L, 1L}, "", remW);
      BigInteger wantR = acc0;
      for (long r = 0; r < 8; r++) {
        BigInteger rr = BigInteger.valueOf(r);
        wantR = wantR.add(rr.multiply(rr)).add(cval).remainder(mod4096);
      }
      check(gotR != null && conToBig(gotR).equals(wantR) && !fr.jvmDirectAbort,
          "counted:rem-wide-" + (acc0.signum() < 0 ? "neg" : "pos"));
    }
  }

  // -------------------------------------------- slice E narrow/wide parity

  /**
   * Slice E: the tag-3 {@code arithKernel} body through the decomposed
   * dispatcher ({@code execModMacC} narrow vs wide lanes) agrees with
   * {@link BigInteger} at 1-limb divisors (every round's registers fit the
   * narrow lane whenever intermediates stay small) and 2-limb divisors
   * (wide fallback), with identical charges on repeat runs; QUOT/REM tag-3
   * variants and a 1-limb zero divisor (fault, exactly like the generic
   * runner) complete the triad. The oracle simulates the identical quad
   * order round by round.
   */
  private static void modMacSliceEParity() {
    String preC = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_MOV, 35, 5, 0,
        BigNatOps.COUNTED_OP_INT_MOV, 41, 6, 0);
    BigInteger step = BigInteger.valueOf(1442695040888963407L);
    BigInteger cst = new BigInteger("9E3779B97F4A7C15", 16);
    BigInteger xb = BigInteger.valueOf(6364136223846793005L).add(BigInteger.ONE);
    BigInteger yb = xb.add(BigInteger.valueOf(104729L));
    for (int bits : new int[] {64, 128}) {
      BigInteger mod = BigInteger.ONE.shiftLeft(bits).subtract(BigInteger.valueOf(159));
      for (long rounds : new long[] {1L, 8L, 32L}) {
        Fiber f = freshFiber();
        long c0 = f.jvmDirectCharge;
        Con got = BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE,
            conInteger(BigInteger.ZERO),
            new Object[] {
              conInteger(step), conInteger(BigInteger.ZERO), conInteger(cst),
              conInteger(mod), conInteger(xb), conInteger(yb)},
            new long[] {0L, rounds, 0L, 0L, 1L, 0L}, preC, shapeCProg());
        // Oracle: per-round linear limbs, two in-body reductions, MAC.
        BigInteger acc = BigInteger.ZERO;
        for (long r = 0; r < rounds; r++) {
          BigInteger rr = BigInteger.valueOf(r);
          BigInteger x = xb.add(rr.multiply(step)).add(cst).mod(mod);
          BigInteger y = yb.add(BigInteger.valueOf(r + 1).multiply(step)).add(cst).mod(mod);
          acc = acc.add(x.multiply(y)).mod(mod);
        }
        check(got != null && conToBig(got).equals(acc) && !f.jvmDirectAbort,
            "slice-e:c-bits-" + bits + "-" + rounds);
        check(f.jvmDirectCharge - c0 > 0, "slice-e:c-charge-" + bits + "-" + rounds);
        // Deterministic charges: the same loop twice charges identically
        // whichever lane each round took.
        Fiber f2 = freshFiber();
        Con got2 = BigNatOps.runCountedIntegerLoop(f2, BigNatOps.COUNTED_CMP_GE,
            conInteger(BigInteger.ZERO),
            new Object[] {
              conInteger(step), conInteger(BigInteger.ZERO), conInteger(cst),
              conInteger(mod), conInteger(xb), conInteger(yb)},
            new long[] {0L, rounds, 0L, 0L, 1L, 0L}, preC, shapeCProg());
        check(got2 != null && conToBig(got2).equals(acc) && !f2.jvmDirectAbort
            && f2.jvmDirectCharge == f.jvmDirectCharge,
            "slice-e:c-charge-deterministic-" + bits + "-" + rounds);
      }
    }
    // QUOT/REM in the tag-3 DIV positions at a 1-limb divisor.
    BigInteger mod64 = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.valueOf(159));
    for (int divOp : new int[] {
        BigNatOps.COUNTED_OP_INT_QUOT, BigNatOps.COUNTED_OP_INT_REM}) {
      String body = BigNatOps.encodeCountedProg(
          BigNatOps.COUNTED_OP_INT_FROM_W, 32, 0, 0,
          BigNatOps.COUNTED_OP_INT_MUL, 33, 32, 1,
          BigNatOps.COUNTED_OP_INT_ADD, 36, 35, 33,
          BigNatOps.COUNTED_OP_INT_ADD, 37, 36, 3,
          BigNatOps.COUNTED_OP_W_ADD, 36, 0, 4,
          BigNatOps.COUNTED_OP_INT_FROM_W, 38, 36, 0,
          BigNatOps.COUNTED_OP_INT_MUL, 39, 38, 1,
          BigNatOps.COUNTED_OP_INT_ADD, 42, 41, 39,
          BigNatOps.COUNTED_OP_INT_ADD, 43, 42, 3,
          divOp, 44, 43, 4,
          divOp, 45, 37, 4,
          BigNatOps.COUNTED_OP_INT_MUL, 46, 45, 44,
          BigNatOps.COUNTED_OP_INT_ADD, 47, 0, 46,
          divOp, 48, 47, 4,
          BigNatOps.COUNTED_OP_INT_MOV, 0, 48, 0,
          BigNatOps.COUNTED_OP_W_MOV, 0, 36, 0);
      check(BigNatOps.countedSpecializedShape(body) == 3, "slice-e:shape-quotrem-tag");
      Fiber f = freshFiber();
      Con got = BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE,
          conInteger(BigInteger.ZERO),
          new Object[] {
            conInteger(step), conInteger(BigInteger.ZERO), conInteger(cst),
            conInteger(mod64), conInteger(xb), conInteger(yb)},
          new long[] {0L, 8L, 0L, 0L, 1L, 0L}, preC, body);
      BigInteger acc = BigInteger.ZERO;
      for (long r = 0; r < 8; r++) {
        BigInteger rr = BigInteger.valueOf(r);
        BigInteger x = xb.add(rr.multiply(step)).add(cst);
        x = divOp == BigNatOps.COUNTED_OP_INT_QUOT ? x.divide(mod64) : x.remainder(mod64);
        BigInteger y = yb.add(BigInteger.valueOf(r + 1).multiply(step)).add(cst);
        y = divOp == BigNatOps.COUNTED_OP_INT_QUOT ? y.divide(mod64) : y.remainder(mod64);
        acc = acc.add(x.multiply(y));
        acc = divOp == BigNatOps.COUNTED_OP_INT_QUOT ? acc.divide(mod64) : acc.remainder(mod64);
      }
      check(got != null && conToBig(got).equals(acc) && !f.jvmDirectAbort,
          "slice-e:c-divop-" + divOp);
    }
    // Negative (-): a 1-limb zero divisor faults through the dispatcher
    // with the abort recorded (never a result, never a hang).
    Fiber fz = freshFiber();
    Con fault = BigNatOps.runCountedIntegerLoop(fz, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.ZERO),
        new Object[] {
          conInteger(BigInteger.ONE), conInteger(BigInteger.ZERO),
          conInteger(BigInteger.ZERO), conInteger(BigInteger.ZERO),
          conInteger(BigInteger.ZERO), conInteger(BigInteger.ZERO)},
        new long[] {0L, 4L, 0L, 0L, 1L, 0L}, preC, shapeCProg());
    check(fault == null && fz.jvmDirectAbort, "slice-e:c-fault");
  }

  // ---------------------------------------------------------- knuth parity

  private static final int[] AU_BN_SIZES = {2, 3, 4, 16, 31, 32, 33, 64, 128, 255, 256, 257};

  private static int limbCount(BigInteger v) {
    return (v.bitLength() + 63) / 64;
  }

  private static BigInteger randLimbs(Random rng, int limbs, boolean normalized) {
    BigInteger v = new BigInteger(64 * limbs, rng);
    if (limbCount(v) < limbs) {
      v = v.setBit(64 * (limbs - 1));
    }
    if (normalized) {
      v = v.setBit(64 * limbs - 1);
    } else if (limbs > 1) {
      v = v.clearBit(64 * limbs - 1);
      if (limbCount(v) < limbs) {
        v = v.setBit(64 * (limbs - 1));
      }
    }
    return v;
  }

  private static int knuthCase(BigInteger a, BigInteger b, String tag) {
    ByteArray av = BigNatOps.fromBigInteger(a);
    ByteArray bv = BigNatOps.fromBigInteger(b);
    Fiber f = freshFiber();
    if (!BigNatOps.bigNatQuotRem(f, av, bv)
        || !(f.r[0] instanceof ByteArray qBa) || !(f.r[1] instanceof ByteArray rBa)) {
      check(false, "knuth:refused-" + tag);
      return 1;
    }
    BigInteger q = BigNatOps.toBigInteger(qBa);
    BigInteger r = BigNatOps.toBigInteger(rBa);
    BigInteger[] want = a.divideAndRemainder(b);
    if (!q.equals(want[0]) || !r.equals(want[1])) {
      check(false, "knuth:oracle-" + tag + "-a" + a.bitLength() + "-b" + b.bitLength());
    } else {
      check(true, "knuth:oracle-" + tag);
    }
    if (!q.multiply(b).add(r).equals(a) || r.signum() < 0 || r.compareTo(b) >= 0) {
      check(false, "knuth:reconstruct-" + tag);
    } else {
      check(true, "knuth:reconstruct-" + tag);
    }
    return 1;
  }

  private static void knuthParity() {
    Random rng = new Random(0x34AA11L);
    int cases = 0;
    for (int bn : AU_BN_SIZES) {
      for (int mult = 1; mult <= 2; mult++) {
        int an = bn * mult + 1;
        if (an > 514) {
          continue;
        }
        // Randomized pairs, alternating normalized/unnormalized divisors.
        for (int t = 0; t < 380; t++) {
          BigInteger b = randLimbs(rng, bn, (t & 1) == 0);
          BigInteger a = randLimbs(rng, an, (t & 2) == 0);
          if (a.compareTo(b) < 0) {
            a = a.add(b);
          }
          knuthCase(a, b, "rand-" + bn + "-" + mult + "-" + t);
          cases++;
        }
        // Structured pairs with a known quotient shape (a = b*t + r).
        for (int t = 0; t < 60; t++) {
          BigInteger b = randLimbs(rng, bn, (t & 1) == 0);
          int qBits = Math.max(1, 64 * (an - bn) - (t % 17));
          BigInteger tq = new BigInteger(qBits, rng).add(BigInteger.ONE);
          BigInteger tr = new BigInteger(Math.max(1, 64 * bn - 1), rng).mod(b);
          knuthCase(b.multiply(tq).add(tr), b, "struct-" + bn + "-" + mult + "-" + t);
          cases++;
        }
      }
      cases += knuthAdversarial(rng, bn);
    }
    // Equal-length pairs ride divSameLenInto; pin them on both sides of the
    // raised crossover as well.
    for (int bn : AU_BN_SIZES) {
      for (int t = 0; t < 20; t++) {
        BigInteger b = randLimbs(rng, bn, (t & 1) == 0);
        BigInteger r = new BigInteger(Math.max(1, 64 * bn - 1), rng).mod(b);
        BigInteger a = b.add(r);
        if (limbCount(a) != bn) {
          a = b;
        }
        knuthCase(a, b, "eqlen-" + bn + "-" + t);
        cases++;
      }
    }
    check(cases >= 10000, "knuth:count-" + cases);
  }

  private static int knuthAdversarial(Random rng, int bn) {
    int cases = 0;
    BigInteger ones = BigInteger.ONE.shiftLeft(64 * bn).subtract(BigInteger.ONE);
    BigInteger uBig = randLimbs(rng, Math.min(514, 2 * bn), true);
    cases += knuthCase(uBig, ones, "adv-ones-" + bn);
    // Exact and near multiples: q in {1, 2}, r in {0, 1, v - 1}.
    BigInteger v = randLimbs(rng, bn, true);
    cases += knuthCase(v, v, "adv-self-" + bn);
    cases += knuthCase(v.shiftLeft(1), v, "adv-2v-" + bn);
    cases += knuthCase(v.shiftLeft(1).subtract(BigInteger.ONE), v, "adv-2v-1-" + bn);
    cases += knuthCase(v.shiftLeft(1).add(BigInteger.ONE), v, "adv-2v+1-" + bn);
    cases += knuthCase(v.add(BigInteger.ONE), v, "adv-v+1-" + bn);
    BigInteger vmax1 = v.subtract(BigInteger.ONE);
    if (vmax1.signum() > 0) {
      cases += knuthCase(vmax1, v, "adv-v-1-" + bn);
    }
    // Single-bit divisors: normalization shift extremes (0 and 63).
    BigInteger powTop = BigInteger.ONE.shiftLeft(64 * bn - 1);
    cases += knuthCase(randLimbs(rng, Math.min(514, 2 * bn), true), powTop, "adv-powtop-" + bn);
    BigInteger powLow = BigInteger.ONE.shiftLeft(64 * (bn - 1));
    cases += knuthCase(randLimbs(rng, Math.min(514, 2 * bn), true), powLow, "adv-powlow-" + bn);
    // All-ones top two limbs: every early quotient digit starts clamped
    // at base - 1 (the D3 leg) and near-max remainders force D6 add-back
    // probes down the whole digit chain.
    BigInteger vOnes2 = ones;
    BigInteger uMax = vOnes2.multiply(BigInteger.valueOf(3)).add(vOnes2.subtract(BigInteger.ONE));
    if (limbCount(uMax) <= 514) {
      cases += knuthCase(uMax, vOnes2, "adv-maxrem-" + bn);
    }
    // Dividend top limbs equal to the divisor top (rhatHi pressure).
    BigInteger vTop = v;
    int vTopBits = vTop.bitLength();
    BigInteger uTopEq = vTop.shiftLeft(64).add(new BigInteger(64, rng));
    if (limbCount(uTopEq) <= 514 && uTopEq.compareTo(vTop) >= 0) {
      cases += knuthCase(uTopEq, vTop, "adv-topeq-" + bn + "-" + vTopBits);
    }
    // Alternating bit patterns through every limb.
    long[] alt = new long[bn];
    for (int i = 0; i < bn; i++) {
      alt[i] = (i & 1) == 0 ? 0xAAAAAAAAAAAAAAAAL : 0x5555555555555555L;
    }
    BigInteger vAlt = new BigInteger(1, limbsToBytes(alt));
    if (limbCount(vAlt) == bn) {
      cases += knuthCase(randLimbs(rng, Math.min(514, 2 * bn), true), vAlt, "adv-alt-" + bn);
    }
    // Zero-interleaved limbs (sparse divisor, top bit set so the
    // magnitude holds exactly bn limbs).
    byte[] sparse = new byte[bn * 8];
    sparse[sparse.length - 1] = 1;
    sparse[0] = (byte) 0x80;
    BigInteger vSparse = new BigInteger(1, sparse);
    if (limbCount(vSparse) == bn) {
      cases += knuthCase(randLimbs(rng, Math.min(514, 2 * bn), true), vSparse,
          "adv-sparse-" + bn);
    }
    return cases;
  }

  private static byte[] limbsToBytes(long[] limbs) {
    byte[] out = new byte[limbs.length * 8];
    for (int i = 0; i < limbs.length; i++) {
      long w = limbs[limbs.length - 1 - i];
      for (int j = 0; j < 8; j++) {
        out[i * 8 + j] = (byte) (w >>> (56 - 8 * j));
      }
    }
    return out;
  }

  // ------------------------------------------------------ wide signed divmod

  private static void divmodWideParity() {
    int[] limbs = {2, 33, 64, 128, 255, 256};
    Random rng = new Random(0xD1FF1DL);
    for (int bn : limbs) {
      List<BigInteger[]> pairs = new ArrayList<>();
      BigInteger bPos = randLimbs(rng, bn, true);
      BigInteger bNeg = bPos.negate();
      for (int t = 0; t < 6; t++) {
        BigInteger a = randLimbs(rng, bn + 1 + (t % 3), (t & 1) == 0);
        if (a.compareTo(bPos) < 0) {
          a = a.add(bPos);
        }
        pairs.add(new BigInteger[] {a, bPos});
        pairs.add(new BigInteger[] {a.negate(), bPos});
        pairs.add(new BigInteger[] {a, bNeg});
        pairs.add(new BigInteger[] {a.negate(), bNeg});
      }
      pairs.add(new BigInteger[] {bPos, bPos});
      pairs.add(new BigInteger[] {bPos.negate(), bPos});
      pairs.add(new BigInteger[] {bPos.multiply(BigInteger.TWO), bPos});
      pairs.add(new BigInteger[] {bPos.multiply(BigInteger.TWO).add(BigInteger.ONE), bNeg});
      for (int p = 0; p < pairs.size(); p++) {
        BigInteger a = pairs.get(p)[0];
        BigInteger b = pairs.get(p)[1];
        BigInteger[] tq = a.divideAndRemainder(b);
        BigInteger fq = tq[0];
        BigInteger fr = tq[1];
        if (!fr.equals(BigInteger.ZERO) && (fr.signum() < 0) != (b.signum() < 0)) {
          fq = fq.subtract(BigInteger.ONE);
          fr = fr.add(b);
        }
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        Fiber f1 = freshFiber();
        check(BigNatOps.integerQuotRem(f1, ca, cb, INFO_IS, INFO_IP, INFO_IN),
            "divmod:wide-qr-refused-" + bn + "-" + p);
        if (f1.r[0] instanceof Con q && f1.r[1] instanceof Con r) {
          check(conToBig(q).equals(tq[0]) && conToBig(r).equals(tq[1]),
              "divmod:wide-qr-" + bn + "-" + p);
          check(tq[0].multiply(b).add(tq[1]).equals(a)
              && (tq[1].signum() == 0 || tq[1].signum() == a.signum())
              && tq[1].abs().compareTo(b.abs()) < 0,
              "divmod:wide-qr-law-" + bn + "-" + p);
        } else {
          check(false, "divmod:wide-qr-shape-" + bn + "-" + p);
        }
        Fiber f2 = freshFiber();
        check(BigNatOps.integerDivMod(f2, ca, cb, INFO_IS, INFO_IP, INFO_IN),
            "divmod:wide-dm-refused-" + bn + "-" + p);
        if (f2.r[0] instanceof Con q && f2.r[1] instanceof Con r) {
          check(conToBig(q).equals(fq) && conToBig(r).equals(fr),
              "divmod:wide-dm-" + bn + "-" + p);
          check(fq.multiply(b).add(fr).equals(a) && fr.abs().compareTo(b.abs()) < 0,
              "divmod:wide-dm-law-" + bn + "-" + p);
        } else {
          check(false, "divmod:wide-dm-shape-" + bn + "-" + p);
        }
      }
    }
    Object zero = conInteger(BigInteger.ZERO);
    Object five = conInteger(BigInteger.valueOf(5));
    Fiber fz = freshFiber();
    check(!BigNatOps.integerQuotRem(fz, five, zero, INFO_IS, INFO_IP, INFO_IN),
        "divmod:wide-zero-qr");
    Fiber fz2 = freshFiber();
    check(!BigNatOps.integerDivMod(fz2, five, zero, INFO_IS, INFO_IP, INFO_IN),
        "divmod:wide-zero-dm");
  }

  // ------------------------------------------------------------- show parity

  private static void showCase(BigInteger v, String tag) {
    String ref = v.toString();
    // Past 256 limbs (2048 bytes) the default-cap entry refuses by
    // contract; exercise the explicit-maxBytes overload there instead.
    byte[] flat = (v.bitLength() + 7) / 8 > 2048
        ? BigNatOps.integerToStringBytes(conInteger(v), Integer.MAX_VALUE)
        : BigNatOps.integerToStringBytes(conInteger(v));
    check(flat != null && new String(flat, StandardCharsets.US_ASCII).equals(ref),
        "show:flat-" + tag);
    ByteArray box = BigNatOps.integerToStringBytesBoxed(conInteger(v));
    if (box == null) {
      check(false, "show:boxed-" + tag);
      return;
    }
    byte[] payload = box.payload();
    check(box.length() == ref.length()
        && new String(payload, 0, box.length(), StandardCharsets.US_ASCII).equals(ref),
        "show:boxed-" + tag);
  }

  private static void showParity() {
    Random rng = new Random(0x5A0A11L);
    for (int k = 1; k <= 300; k++) {
      showCase(randLimbs(rng, k, (k & 1) == 0), "rand-" + k);
    }
    int[] ones = {9, 16, 17, 32, 33, 35, 36, 37, 64, 65, 127, 128, 129, 255, 256, 257, 300};
    for (int k : ones) {
      showCase(BigInteger.ONE.shiftLeft(64 * k).subtract(BigInteger.ONE), "ones-" + k);
    }
    showCase(BigInteger.TEN.pow(19), "e19");
    showCase(BigInteger.TEN.pow(304).subtract(BigInteger.ONE), "e304m");
    showCase(BigInteger.TEN.pow(304), "e304");
    showCase(BigInteger.TEN.pow(304).add(BigInteger.ONE), "e304p");
    showCase(BigInteger.TEN.pow(608).subtract(BigInteger.ONE), "e608m");
    showCase(BigInteger.TEN.pow(608), "e608");
    showCase(BigInteger.TEN.pow(608).add(BigInteger.ONE), "e608p");
    showCase(BigInteger.TEN.pow(1216).subtract(BigInteger.ONE), "e1216m");
    showCase(BigInteger.TEN.pow(1216), "e1216");
    BigInteger mod4096 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    showCase(mod4096, "mod4096");
    showCase(mod4096.negate(), "neg-mod4096");
    showCase(BigInteger.ZERO, "zero");
    showCase(BigInteger.ONE.negate(), "neg-one");
    // sentinel-t22671 boundary: the full 315653-digit render rides the
    // > 256-limb BigInteger leg through the explicit-maxBytes overload,
    // while the default cap refuses.
    BigInteger sentinel = BigInteger.ONE.shiftLeft(1 << 20);
    String ref = sentinel.toString();
    byte[] wide = BigNatOps.integerToStringBytes(conInteger(sentinel), Integer.MAX_VALUE);
    check(wide != null && new String(wide, StandardCharsets.US_ASCII).equals(ref),
        "show:sentinel-wide");
    check(BigNatOps.integerToStringBytes(conInteger(sentinel)) == null, "show:sentinel-refused");
  }

  // ---------------------------------------------------------- shift/sub legs

  private static void shiftSubParity() {
    int[] bits = {64, 65, 100, 127, 128, 129, 255, 256, 2048, 4095, 4096, 8192};
    BigInteger[] kvals = {
      BigInteger.ONE, BigInteger.valueOf(158), BigInteger.valueOf(159),
      BigInteger.valueOf(160),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.TWO)};
    Object one = conInteger(BigInteger.ONE);
    for (int b : bits) {
      BigInteger pow = BigInteger.ONE.shiftLeft(b);
      Fiber fs = freshFiber();
      check(BigNatOps.integerShiftL(fs, one, b, INFO_IS, INFO_IP, INFO_IN)
          && conToBig(fs.r[0]).equals(pow), "shift:one-" + b);
      for (BigInteger k : kvals) {
        if (k.compareTo(pow) >= 0) {
          continue;
        }
        Fiber fm = freshFiber();
        Object minuend = conInteger(pow);
        Object subtrahend = conInteger(k);
        check(BigNatOps.integerSub(fm, minuend, subtrahend, INFO_IS, INFO_IP, INFO_IN)
            && conToBig(fm.r[0]).equals(pow.subtract(k)), "shift:sub-" + b + "-k" + k.bitLength());
      }
    }
    for (int b : new int[] {64, 4096}) {
      BigInteger npow = BigInteger.ONE.shiftLeft(b).negate();
      Fiber fs = freshFiber();
      check(BigNatOps.integerShiftL(fs, conInteger(BigInteger.ONE.negate()), b,
          INFO_IS, INFO_IP, INFO_IN) && conToBig(fs.r[0]).equals(npow), "shift:neg-" + b);
    }
  }

  // ------------------------------------------------------------- size budget

  private static void sizes() throws Exception {
    String[] hot = {
      "quotRemKnuth64", "quotRemKnuth64On", "knuthStep64",
      "execCountedBody", "execModMacA", "execModMacB", "execModMacC",
      "matchModMacBody", "matchModMacC", "pureDivWordInto", "pureDivSameLenInto",
      "pureDivKnuthInto", "countedDivPure",
      "countedSpecializedShape", "countedDiv", "countedDivSlow",
      "execCountedQuads", "stepCountedRound"};
    for (String m : hot) {
      int len = codeLengthOf(BigNatOps.class, m);
      check(len < 325, "size:" + m + "-" + len);
    }
  }
}
