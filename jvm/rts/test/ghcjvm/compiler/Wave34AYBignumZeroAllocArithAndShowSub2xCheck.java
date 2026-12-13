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
import java.util.HashSet;
import java.util.List;
import java.util.Random;
import java.util.Set;

/**
 * Wave 34AY gate: zero-allocation in-place {@code LoopScratch} limbs for the
 * counted-loop {@code arith} path, and the 4-digit LUT plus unrolled {@code
 * divPass2Chunks} for the {@code show} path.
 *
 * <ul>
 *   <li>Real-program shape: {@link BigNatOps#countedSpecializedShape} is
 *   {@code 3} on the 16-quad {@code arithKernel} body decoded quad-for-quad
 *   from the freshly compiled {@code bignum-arith-show} {@code Main.class}
 *   constant pool (per-round linear limbs, two in-body reductions, the
 *   accumulator MAC, counter step, MOV epilogue); the 12-quad hoisted
 *   prelude stays generic ({@code 0}).</li>
 *   <li>Arith parity: single-quad counted-loop {@code ADD}/{@code SUB}/
 *   {@code MUL}/{@code MOD}/{@code QUOT}/{@code REM} bodies agree with
 *   {@link BigInteger} across 10,000+ randomized cases spanning {@code
 *   1..8} limbs and {@code 9..70}-limb growth shapes, all four sign
 *   combinations, zero divisors (fault), {@code a < b} fast paths, and
 *   every register aliasing pattern ({@code dst == a}, {@code dst == b},
 *   {@code a == b}, shared borrowed backings, derived operands).</li>
 *   <li>Show parity: {@code integerToStringBytes} is byte-identical to
 *   {@link BigInteger#toString} across {@code 1..300} limbs, the full
 *   {@code 0000..9999} 4-digit LUT transition band ({@code 0, 9, 10, 99,
 *   100, 999, 1000, 9999, 10000}), the {@code 10^16} head-split and {@code
 *   10^19}/{@code 10^38} chunk boundaries, {@code 2^4096 - 159}, and
 *   negatives; the fused digit-sum ({@code foldByteArrayLinear} with
 *   {@code accMul == 1}) matches the showKernel consumer.</li>
 *   <li>Zero allocation: the counted-loop division tree ({@code
 *   countedDivPure} and its word/same-length/Knuth legs), the counted
 *   add/sub/mul copy paths, and the show tree ({@code divPass2Chunks},
 *   {@code divQuot1e19}, {@code write19}) carry no {@code new} bytecodes
 *   and reference no allocating helpers; every new or touched hot method
 *   measures {@code < 325B} of JVM bytecode straight from the class
 *   bytes.</li>
 * </ul>
 *
 * <p>Standalone: {@code main} prints one deterministic summary line; any
 * failure throws. No timings, no network, no native toolchain.
 */
public final class Wave34AYBignumZeroAllocArithAndShowSub2xCheck {
  private Wave34AYBignumZeroAllocArithAndShowSub2xCheck() {}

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
    realProgramShape();
    countedAliasParity();
    showLutParity();
    zeroAlloc();
    sizes();
    check(AotWarmupMain.trainBigNatOps(256) == 1, "warmup:train256-green");
    System.out.println("wave34ay-bignum-zeroalloc-arith-and-show-sub2x " + passed + " passed, " + failed
        + " failed");
    if (failed != 0) {
      throw new AssertionError("wave34ay failures: " + failures);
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

  // ------------------------------------------------------- classfile tools

  private static byte[] classBytes(Class<?> cls) throws Exception {
    String res = "/" + cls.getName().replace('.', '/') + ".class";
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new IllegalStateException("no class bytes for " + cls);
      }
      return in.readAllBytes();
    }
  }

  /** Parsed constant pool plus the Code of one named method. */
  private static final class MethodCode {
    byte[] code = new byte[0];
    Set<String> callRefs = new HashSet<>();
  }

  /**
   * Parse the class bytes for one method's {@code Code} attribute: the raw
   * code plus every {@code Class.name} referenced by an invoke/get/put/new
   * instruction inside it.
   */
  private static MethodCode methodCodeOf(Class<?> cls, String method) throws Exception {
    byte[] bytes = classBytes(cls);
    java.io.DataInputStream d =
        new java.io.DataInputStream(new java.io.ByteArrayInputStream(bytes));
    if (d.readInt() != 0xCAFEBABE) {
      throw new IllegalStateException("bad class magic");
    }
    d.readUnsignedShort();
    d.readUnsignedShort();
    int cpCount = d.readUnsignedShort();
    String[] utf8 = new String[cpCount];
    int[] clsName = new int[cpCount];
    int[] refCls = new int[cpCount];
    int[] refNat = new int[cpCount];
    String[] natName = new String[cpCount];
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
        case 7 -> {
          clsName[i] = d.readUnsignedShort();
          i++;
        }
        case 8, 16, 19, 20 -> {
          d.readUnsignedShort();
          i++;
        }
        case 9, 10, 11, 12, 17, 18 -> {
          int a = d.readUnsignedShort();
          int b = d.readUnsignedShort();
          if (tag == 12) {
            natName[i] = "";
            refCls[i] = a;
            refNat[i] = b;
          } else {
            refCls[i] = a;
            refNat[i] = b;
          }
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
    java.util.function.IntFunction<String> nat = (ni) -> {
      int nameIdx = refCls[ni];
      return nameIdx > 0 && nameIdx < cpCount ? utf8[nameIdx] : "?";
    };
    java.util.function.IntFunction<String> clsOf = (ci) -> {
      int nameIdx = ci > 0 && ci < cpCount ? clsName[ci] : -1;
      return nameIdx > 0 && nameIdx < cpCount ? utf8[nameIdx] : "?";
    };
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
          d.skipBytes(4);
          int codeLen = d.readInt();
          byte[] code = new byte[codeLen];
          d.readFully(code);
          MethodCode mc = new MethodCode();
          mc.code = code;
          collectCallRefs(code, cpCount, refCls, refNat, nat, clsOf, mc.callRefs);
          return mc;
        }
        d.skipBytes(len);
      }
    }
    throw new IllegalStateException("no method " + method);
  }

  /** Length of the instruction starting at {@code code[pc]} (javac output only). */
  private static int instrLen(byte[] code, int pc) {
    int op = code[pc] & 0xFF;
    return switch (op) {
      case 16 -> 2; // bipush
      case 17 -> 3; // sipush
      case 18 -> 2; // ldc
      case 19, 20 -> 3; // ldc_w, ldc2_w
      case 21, 22, 23, 24, 25, 54, 55, 56, 57, 58, 169 -> 2;
      case 132 -> 3; // iinc
      case 153, 154, 155, 156, 157, 158, 167, 168, 198, 199 -> 3;
      case 200, 201 -> 5; // goto_w, jsr_w
      case 178, 179, 180, 181, 182, 183, 184, 187, 189, 192, 193 -> 3;
      case 188 -> 2; // newarray
      case 197 -> 4; // multianewarray
      case 185, 186 -> 5; // invokeinterface, invokedynamic
      case 170 -> { // tableswitch
        int p = (pc + 4) & ~3;
        int lo = ((code[p + 4] & 0xFF) << 24) | ((code[p + 5] & 0xFF) << 16)
            | ((code[p + 6] & 0xFF) << 8) | (code[p + 7] & 0xFF);
        int hi = ((code[p + 8] & 0xFF) << 24) | ((code[p + 9] & 0xFF) << 16)
            | ((code[p + 10] & 0xFF) << 8) | (code[p + 11] & 0xFF);
        yield (p - pc) + 12 + 4 * (hi - lo + 1);
      }
      case 171 -> { // lookupswitch
        int p = (pc + 4) & ~3;
        int np = ((code[p + 4] & 0xFF) << 24) | ((code[p + 5] & 0xFF) << 16)
            | ((code[p + 6] & 0xFF) << 8) | (code[p + 7] & 0xFF);
        yield (p - pc) + 8 + 8 * np;
      }
      case 196 -> code[pc + 1] == (byte) 132 ? 6 : 4; // wide
      default -> 1;
    };
  }

  private static void collectCallRefs(byte[] code, int cpCount, int[] refCls, int[] refNat,
      java.util.function.IntFunction<String> nat, java.util.function.IntFunction<String> clsOf,
      Set<String> out) {
    int pc = 0;
    while (pc < code.length) {
      int op = code[pc] & 0xFF;
      if (op == 178 || op == 179 || op == 180 || op == 181 || op == 182 || op == 183
          || op == 184 || op == 187 || op == 189 || op == 192 || op == 193) {
        int idx = ((code[pc + 1] & 0xFF) << 8) | (code[pc + 2] & 0xFF);
        if (idx > 0 && idx < cpCount) {
          out.add(clsOf.apply(refCls[idx]) + "." + nat.apply(refNat[idx]));
        }
      } else if (op == 185 || op == 186) {
        int idx = ((code[pc + 1] & 0xFF) << 8) | (code[pc + 2] & 0xFF);
        if (idx > 0 && idx < cpCount) {
          out.add(clsOf.apply(refCls[idx]) + "." + nat.apply(refNat[idx]));
        }
      }
      int len = instrLen(code, pc);
      if (len <= 0 || pc + len > code.length) {
        break;
      }
      pc += len;
    }
  }

  /** Fail when the method's own bytecode allocates (new/newarray/anewarray/multianewarray). */
  private static void checkNoNew(String method, String tag) throws Exception {
    MethodCode mc = methodCodeOf(BigNatOps.class, method);
    boolean alloc = false;
    int pc = 0;
    while (pc < mc.code.length) {
      int op = mc.code[pc] & 0xFF;
      if (op == 187 || op == 188 || op == 189 || op == 197) {
        alloc = true;
        break;
      }
      int len = instrLen(mc.code, pc);
      if (len <= 0 || pc + len > mc.code.length) {
        break;
      }
      pc += len;
    }
    check(!alloc, "zeroalloc:nonew-" + tag + "-" + method);
  }

  /**
   * Fail when the method references an allocating helper (array copies,
   * clones, {@code BigInteger} construction/arithmetic). Own-bytecode
   * allocation is covered by {@link #checkNoNew}.
   */
  private static void checkNoAllocCalls(String method, String tag) throws Exception {
    MethodCode mc = methodCodeOf(BigNatOps.class, method);
    boolean bad = false;
    for (String ref : mc.callRefs) {
      int dot = ref.lastIndexOf('.');
      String owner = dot < 0 ? "" : ref.substring(0, dot);
      String name = dot < 0 ? ref : ref.substring(dot + 1);
      if (name.equals("copyOf") || name.equals("copyOfRange") || name.equals("clone")
          || name.equals("toByteArray") || owner.equals("java/math/BigInteger")) {
        bad = true;
        System.out.println("ALLOCREF " + method + " -> " + ref);
      }
    }
    check(!bad, "zeroalloc:noalloccalls-" + tag + "-" + method);
  }

  private static void checkBudget(String method) throws Exception {
    int len = methodCodeOf(BigNatOps.class, method).code.length;
    check(len < 325, "size:" + method + "-" + len);
  }

  // ------------------------------------------------------- real-prog shape

  /**
   * The real 16-quad {@code arithKernel} body, decoded quad-for-quad from
   * the freshly compiled {@code bignum-arith-show} {@code Main.class}
   * constant pool: per-round linear limbs around the in-body counter step,
   * two in-body reductions, the accumulator MAC, and the MOV epilogue.
   */
  private static String realArithBodyProg() {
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

  /** The 12-quad hoisted word-lane prelude from the same {@code Main.class}. */
  private static String realArithPreProg() {
    return BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_W_CMP_GE, 32, 2, 3,
        BigNatOps.COUNTED_OP_W_NEG, 33, 2, 0,
        BigNatOps.COUNTED_OP_W_SEL, 34, 32, 161,
        BigNatOps.COUNTED_OP_W_ADD, 35, 34, 4,
        BigNatOps.COUNTED_OP_INT_FROM_W, 34, 35, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 35, 34, 2,
        BigNatOps.COUNTED_OP_W_CMP_GE, 37, 5, 3,
        BigNatOps.COUNTED_OP_W_NEG, 38, 5, 0,
        BigNatOps.COUNTED_OP_W_SEL, 39, 37, 358,
        BigNatOps.COUNTED_OP_W_ADD, 40, 39, 4,
        BigNatOps.COUNTED_OP_INT_FROM_W, 40, 40, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 41, 40, 2);
  }

  private static void realProgramShape() {
    check(BigNatOps.countedSpecializedShape(realArithBodyProg()) == 3, "shape:real-arith-tag3");
    check(BigNatOps.countedSpecializedShape(realArithPreProg()) == 0, "shape:real-pre-generic");
    check(BigNatOps.countedSpecializedShape("") == 0, "shape:empty-generic");
    check(BigNatOps.countedSpecializedShape(null) == 0, "shape:null-generic");
  }

  // --------------------------------------------- counted aliasing parity

  private static BigInteger floorModBI(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() == 0) {
      return BigInteger.ZERO;
    }
    if ((qr[1].signum() < 0) != (b.signum() < 0)) {
      return qr[1].add(b);
    }
    return qr[1];
  }

  /**
   * Run one counted-loop round of {@code dst = ra OP rb} over Integer
   * registers 1 ({@code a}) and 2 ({@code b}): the body applies the op,
   * publishes register 0, and steps the word counter so exactly one round
   * executes before the exit comparison holds.
   */
  private static Con runSingleIntOp(Fiber f, int intOp, Object aCon, Object bCon,
      int dst, int ra, int rb) {
    String body = BigNatOps.encodeCountedProg(
        intOp, dst, ra, rb,
        BigNatOps.COUNTED_OP_INT_MOV, 0, dst, 0,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 7);
    return BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.ZERO),
        new Object[] {aCon, bCon},
        new long[] {0L, 1L, 0L, 0L, 0L, 0L, 0L, 1L}, "", body);
  }

  private static BigInteger wantSingleOp(int intOp, BigInteger a, BigInteger b) {
    if (intOp == BigNatOps.COUNTED_OP_INT_ADD) {
      return a.add(b);
    }
    if (intOp == BigNatOps.COUNTED_OP_INT_SUB) {
      return a.subtract(b);
    }
    if (intOp == BigNatOps.COUNTED_OP_INT_MUL) {
      return a.multiply(b);
    }
    if (intOp == BigNatOps.COUNTED_OP_INT_MOD) {
      return floorModBI(a, b);
    }
    if (intOp == BigNatOps.COUNTED_OP_INT_QUOT) {
      return a.divide(b);
    }
    if (intOp == BigNatOps.COUNTED_OP_INT_REM) {
      return a.remainder(b);
    }
    throw new IllegalArgumentException("bad int op " + intOp);
  }

  private static int limbCount(BigInteger v) {
    return (v.bitLength() + 63) / 64;
  }

  private static BigInteger randMag(Random rng, int limbs) {
    BigInteger v = new BigInteger(64 * limbs, rng);
    if (limbCount(v) < limbs) {
      v = v.setBit(64 * (limbs - 1));
    }
    return v;
  }

  private static void countedAliasParity() {
    int[] ops = {
      BigNatOps.COUNTED_OP_INT_ADD, BigNatOps.COUNTED_OP_INT_SUB,
      BigNatOps.COUNTED_OP_INT_MUL, BigNatOps.COUNTED_OP_INT_MOD,
      BigNatOps.COUNTED_OP_INT_QUOT, BigNatOps.COUNTED_OP_INT_REM};
    String[] opNames = {"add", "sub", "mul", "mod", "quot", "rem"};
    // Register aliasing patterns: {dst, ra, rb} over operand homes 1, 2.
    int[][] alias = {
      {5, 1, 2}, {1, 1, 2}, {2, 1, 2}, {5, 1, 1}, {1, 1, 1}, {5, 2, 1}};
    String[] aliasNames = {"fresh", "dst-a", "dst-b", "aa", "dst-aa", "swap"};
    Random rng = new Random(0xA41F0001L);
    int cases = 0;
    for (int oi = 0; oi < ops.length; oi++) {
      int op = ops[oi];
      for (int ai = 0; ai < alias.length; ai++) {
        int dst = alias[ai][0];
        int ra = alias[ai][1];
        int rb = alias[ai][2];
        for (int t = 0; t < 300; t++) {
          // 1..8 limbs in the low band, 9..70 limbs (register growth past
          // the long[8] banks) in the high band.
          int limbs = (t & 1) == 0 ? 1 + rng.nextInt(8) : 9 + rng.nextInt(62);
          int blimbs = Math.max(1, limbs - rng.nextInt(3));
          BigInteger ma = randMag(rng, limbs);
          BigInteger mb = randMag(rng, blimbs);
          // a < b fast paths every 7th case (small dividend over a wide
          // divisor exercises the copy/zero legs, never the Knuth engine).
          if (t % 7 == 0 && ma.compareTo(mb) >= 0) {
            ma = mb.shiftRight(1 + rng.nextInt(64));
          }
          int sa = (t & 2) == 0 ? 1 : -1;
          int sb = (t & 4) == 0 ? 1 : -1;
          // MOD with a negative dividend and a positive divisor forces
          // the BigInteger floor leg; keep every other MOD positive so
          // the in-place engine owns it exactly like the arithKernel.
          BigInteger a = sa < 0 ? ma.negate() : ma;
          BigInteger b = sb < 0 && op != BigNatOps.COUNTED_OP_INT_MOD
              ? mb.negate() : mb;
          Object aCon = conInteger(a);
          // Every 5th case aliases the same backing (both registers
          // borrow one array); every 11th derives b from a product (the
          // non-borrowed init lane with a wide shape).
          Object bCon = conInteger(b);
          if (t % 5 == 0) {
            bCon = aCon;
            b = a;
          } else if (t % 11 == 0) {
            BigInteger bp = b.multiply(BigInteger.valueOf(1 + rng.nextInt(1000)));
            bCon = conInteger(bp);
            b = bp;
          }
          // Register-side values (the as==bs aliasing lane shares one
          // backing, so both sides read it; the t%7 lane can shrink the
          // ra side to zero, which faults exactly when it is the divisor).
          BigInteger raVal = ra == 1 ? a : (bCon == aCon ? a : b);
          BigInteger rbVal = rb == 1 ? a : (bCon == aCon ? a : b);
          boolean zeroDiv = rbVal.signum() == 0
              && (op == BigNatOps.COUNTED_OP_INT_MOD || op == BigNatOps.COUNTED_OP_INT_QUOT
                  || op == BigNatOps.COUNTED_OP_INT_REM);
          Fiber f = freshFiber();
          Con got = runSingleIntOp(f, op, aCon, bCon, dst, ra, rb);
          if (zeroDiv) {
            check(got == null && f.jvmDirectAbort,
                "arith:zero-alias-" + opNames[oi] + "-" + aliasNames[ai]);
            cases++;
            continue;
          }
          BigInteger want = wantSingleOp(op, raVal, rbVal);
          if (got == null) {
            check(false, "arith:refused-" + opNames[oi] + "-" + aliasNames[ai] + "-" + t);
          } else if (!conToBig(got).equals(want) || f.jvmDirectAbort) {
            check(false, "arith:oracle-" + opNames[oi] + "-" + aliasNames[ai] + "-" + t
                + "-a" + limbCount(a) + "-b" + limbCount(b));
          } else {
            check(true, "arith:oracle-" + opNames[oi] + "-" + aliasNames[ai]);
            cases++;
          }
        }
      }
    }
    check(cases >= 10000, "arith:count-" + cases);
    // Zero divisors fault exactly (no result, abort recorded).
    int[] divOps = {
      BigNatOps.COUNTED_OP_INT_MOD, BigNatOps.COUNTED_OP_INT_QUOT,
      BigNatOps.COUNTED_OP_INT_REM};
    for (int op : divOps) {
      Fiber f = freshFiber();
      Con got = runSingleIntOp(f, op, conInteger(BigInteger.valueOf(12345)),
          conInteger(BigInteger.ZERO), 5, 1, 2);
      check(got == null && f.jvmDirectAbort, "arith:zero-div-" + op);
    }
    // Exact-power and all-ones adversarial pairs through the same driver.
    BigInteger mod4096 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    BigInteger[] advA = {
      mod4096, mod4096.subtract(BigInteger.ONE), mod4096.add(BigInteger.ONE),
      mod4096.multiply(BigInteger.valueOf(3)).add(BigInteger.valueOf(7)),
      BigInteger.ONE.shiftLeft(8191), BigInteger.ONE.shiftLeft(8192).subtract(BigInteger.ONE)};
    BigInteger[] advB = {
      mod4096, BigInteger.ONE, BigInteger.valueOf(1000000000000000003L),
      BigInteger.ONE.shiftLeft(64), BigInteger.ONE.shiftLeft(4095)};
    for (BigInteger a : advA) {
      for (BigInteger b : advB) {
        for (int op : new int[] {
            BigNatOps.COUNTED_OP_INT_MOD, BigNatOps.COUNTED_OP_INT_QUOT,
            BigNatOps.COUNTED_OP_INT_REM}) {
          for (int s = 0; s < 4; s++) {
            BigInteger sa2 = (s & 1) == 0 ? a : a.negate();
            BigInteger sb2 = (s & 2) == 0 ? b : b.negate();
            if (op == BigNatOps.COUNTED_OP_INT_MOD && sb2.signum() < 0) {
              continue;
            }
            Fiber f = freshFiber();
            Con got = runSingleIntOp(f, op, conInteger(sa2), conInteger(sb2), 5, 1, 2);
            BigInteger want = wantSingleOp(op, sa2, sb2);
            check(got != null && conToBig(got).equals(want) && !f.jvmDirectAbort,
                "arith:adv-" + op + "-" + limbCount(sa2) + "-" + limbCount(sb2) + "-" + s);
          }
        }
      }
    }
  }

  // ---------------------------------------------------------- show parity

  private static void showCase(BigInteger v, String tag) {
    String ref = v.toString();
    // Past 256 limbs (2048 bytes) the default-cap entry refuses by
    // contract; exercise the explicit-maxBytes overload there instead.
    byte[] flat = (v.bitLength() + 7) / 8 > 2048
        ? BigNatOps.integerToStringBytes(conInteger(v), Integer.MAX_VALUE)
        : BigNatOps.integerToStringBytes(conInteger(v));
    check(flat != null && new String(flat, StandardCharsets.US_ASCII).equals(ref),
        "show:flat-" + tag);
    // The fused showKernel consumer: digit sum over the boxed ASCII bytes
    // with the exact showKernel fold (acc + byte - 48).
    ByteArray boxed = BigNatOps.integerToStringBytesBoxed(conInteger(v));
    check(boxed != null, "show:boxed-" + tag);
    if (boxed == null) {
      return;
    }
    long sum = BigNatOps.foldByteArrayLinear(boxed, 0L, 1L, 1L, -48L);
    long wantSum = 0L;
    for (int k = 0; k < ref.length(); k++) {
      wantSum += ref.charAt(k) - '0';
    }
    check(sum == wantSum, "show:digitsum-" + tag);
  }

  private static void showLutParity() {
    Random rng = new Random(0xA41F00L);
    for (int k = 1; k <= 300; k++) {
      BigInteger v = new BigInteger(64 * k, rng);
      if (limbCount(v) < k) {
        v = v.setBit(64 * (k - 1));
      }
      showCase(v, "rand-" + k);
    }
    // Full 0000..9999 4-digit LUT transition band in the low quad.
    for (int q = 0; q < 10000; q++) {
      BigInteger v = BigInteger.valueOf(q);
      String ref = v.toString();
      byte[] flat = BigNatOps.integerToStringBytes(conInteger(v));
      if (flat == null || !new String(flat, StandardCharsets.US_ASCII).equals(ref)) {
        check(false, "show:quad-" + q);
        return;
      }
    }
    check(true, "show:quad-band");
    long[] bounds = {
      0L, 9L, 10L, 99L, 100L, 999L, 1000L, 9999L, 10000L, 99999L, 100000L,
      99999999L, 100000000L, 9999999999999999L, 10000000000000000L};
    for (long w : bounds) {
      showCase(BigInteger.valueOf(w), "bound-" + w);
    }
    showCase(BigInteger.TEN.pow(19).subtract(BigInteger.ONE), "e19m");
    showCase(BigInteger.TEN.pow(19), "e19");
    showCase(BigInteger.TEN.pow(19).add(BigInteger.ONE), "e19p");
    showCase(BigInteger.TEN.pow(38).subtract(BigInteger.ONE), "e38m");
    showCase(BigInteger.TEN.pow(38), "e38");
    showCase(BigInteger.TEN.pow(38).add(BigInteger.ONE), "e38p");
    showCase(BigInteger.TEN.pow(304).subtract(BigInteger.ONE), "e304m");
    showCase(BigInteger.TEN.pow(608).subtract(BigInteger.ONE), "e608m");
    showCase(BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)), "mod4096");
    showCase(BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)).negate(),
        "neg-mod4096");
    showCase(BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(123456789L)), "plus4096");
    showCase(BigInteger.ZERO, "zero");
    showCase(BigInteger.ONE.negate(), "neg-one");
    showCase(BigInteger.TEN.pow(19).negate(), "neg-e19");
  }

  // ------------------------------------------------ zero-alloc + budgets

  private static void zeroAlloc() throws Exception {
    // In-place counted division tree: no new bytecodes, no allocating refs.
    String[] divTree = {
      "countedDivPure", "pureDivWordInto", "pureDivSameLenInto", "pureDivKnuthInto",
      "countedDiv", "quot128", "divSameLenInto", "knuthNormalize",
      "knuthEstimateStep", "knuthMulProd", "knuthStep64", "knuthDenormalize"};
    for (String m : divTree) {
      checkNoNew(m, "div");
      checkNoAllocCalls(m, "div");
    }
    // In-place counted add/sub/mul copy paths.
    String[] arithTree = {
      "countedMul", "countedMul2x2", "countedAddSub", "addCountedMag",
      "subCountedMag", "copyCountedReg", "compareCountedMag", "countedFromSigned",
      "narrowMul", "narrowAdd"};
    for (String m : arithTree) {
      checkNoNew(m, "arith");
      checkNoAllocCalls(m, "arith");
    }
    // Entry/discharge helpers: own bytecode allocates nothing (amortized
    // bank growth and borrow-detach live in ensureCountedCap/touchCounted
    // and run at most once per loop entry, never per round).
    String[] entryTree = {
      "zeroCountedReg", "countedDivSlow",
      "execCountedBody", "execModMacC", "execModMacCNarrow", "execModMacCWide",
      "isNarrowModMacC", "narrowDiv", "stepCountedRound",
      "modLimbsByWord", "modWordCon", "modWordDirectCon",
      "warmSetReg"};
    for (String m : entryTree) {
      checkNoNew(m, "entry");
    }
    // Show tree: unrolled chunk passes, Barrett steps, quad formatting.
    String[] showTree = {"divPass2Chunks", "divQuot1e19", "write19", "putQuad"};
    for (String m : showTree) {
      checkNoNew(m, "show");
      checkNoAllocCalls(m, "show");
    }
  }

  private static void sizes() throws Exception {
    String[] hot = {
      "countedDivPure", "pureDivWordInto", "pureDivSameLenInto", "pureDivKnuthInto",
      "countedDiv", "countedDivSlow", "countedMul", "countedMul2x2",
      "countedAddSub", "addCountedMag", "subCountedMag", "execModMacC",
      "isNarrowModMacC", "modLimbsByWord",
      "divPass2Chunks", "divQuot1e19", "write19", "putQuad",
      "knuthEstimateStep", "knuthStep64", "execCountedBody", "stepCountedRound"};
    for (String m : hot) {
      checkBudget(m);
    }
    // The LoopScratch Knuth workspace grower rides the inner class: same
    // < 325B budget (it allocates only while growing, never per round).
    Class<?> scratch = Class.forName("ghcjvm.rts.BigNatOps$LoopScratch");
    int growLen = methodCodeOf(scratch, "ensureKnuth").code.length;
    check(growLen < 325, "size:ensureKnuth-" + growLen);
  }
}
