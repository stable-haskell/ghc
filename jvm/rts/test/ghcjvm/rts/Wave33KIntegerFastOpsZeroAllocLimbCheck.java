// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.math.BigInteger;

/**
 * Wave 33K Gate-1 check: zero-View / zero-BigInteger pure-limb paths in
 * {@link IntegerFastOps} — full differential against {@link BigInteger}
 * across 1-limb, 2-limb ({@code 2^64} {@code carry-overflow} shapes), and
 * 4-limb ({@code integer-divmod} 256-bit) operands, exact {@code f.r[0]}
 * preservation (INV-HEAP-002), non-standard Info tag fallback, zero-allocation
 * proof for {@code evalCompare} / {@code evalToWord}, and negative refusals.
 */
public final class Wave33KIntegerFastOpsZeroAllocLimbCheck {
  private Wave33KIntegerFastOpsZeroAllocLimbCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static BigInteger decode(Con c, Info isInfo, Info ipInfo, Info inInfo) {
    if (c == null) {
      throw new AssertionError("unexpected null Con");
    }
    if (c.info == isInfo) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    if (c.info == ipInfo) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    }
    if (c.info == inInfo) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0).negate();
    }
    throw new AssertionError("unexpected Info: " + c.info);
  }

  private static BigInteger refBinary(int op, BigInteger a, BigInteger b) {
    return switch (op) {
      case IntegerFastOps.ADD -> a.add(b);
      case IntegerFastOps.SUB -> a.subtract(b);
      case IntegerFastOps.MUL -> a.multiply(b);
      case IntegerFastOps.XOR -> a.xor(b);
      case IntegerFastOps.AND -> a.and(b);
      case IntegerFastOps.OR -> a.or(b);
      case IntegerFastOps.QUOT -> a.divide(b);
      case IntegerFastOps.REM -> a.remainder(b);
      case IntegerFastOps.DIV, IntegerFastOps.MOD -> {
        BigInteger[] qr = a.divideAndRemainder(b);
        BigInteger q = qr[0];
        BigInteger r = qr[1];
        if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
          q = q.subtract(BigInteger.ONE);
          r = r.add(b);
        }
        yield op == IntegerFastOps.DIV ? q : r;
      }
      default -> throw new IllegalArgumentException("bad op " + op);
    };
  }

  private static void runDifferential(Info isInfo, Info ipInfo, Info inInfo, String tag) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    BigInteger two63 = BigInteger.ONE.shiftLeft(63);
    BigInteger two64 = BigInteger.ONE.shiftLeft(64);
    BigInteger[] vals = {
      BigInteger.ZERO,
      BigInteger.ONE,
      BigInteger.valueOf(-1),
      BigInteger.valueOf(7),
      BigInteger.valueOf(-13),
      BigInteger.valueOf(Long.MAX_VALUE),
      BigInteger.valueOf(Long.MIN_VALUE),
      two63,
      two63.add(BigInteger.valueOf(5)),
      two63.negate().subtract(BigInteger.ONE),
      two64.subtract(BigInteger.ONE),
      two64,
      two64.add(BigInteger.valueOf(7)),
      two64.add(two63),
      two64.shiftLeft(1).subtract(BigInteger.valueOf(2)),
      two64.negate(),
      new BigInteger("123456789012345678901234567890123456789012345678901234567890123456789"),
      new BigInteger("-98765432109876543210987654321098765432109876543210987654321098765432"),
    };
    Con[] cons = new Con[vals.length];
    for (int i = 0; i < vals.length; i++) {
      cons[i] = BigNatOps.packInteger(f, vals[i], isInfo, ipInfo, inInfo);
    }

    int[] binOps = {
      IntegerFastOps.ADD, IntegerFastOps.SUB, IntegerFastOps.MUL,
      IntegerFastOps.XOR, IntegerFastOps.AND, IntegerFastOps.OR,
      IntegerFastOps.QUOT, IntegerFastOps.REM, IntegerFastOps.DIV, IntegerFastOps.MOD
    };
    Object r0Sentinel = new Object();
    for (int i = 0; i < vals.length; i++) {
      // Unary ops
      for (int una : new int[] {IntegerFastOps.NEGATE, IntegerFastOps.ABS, IntegerFastOps.SIGNUM}) {
        Con got = IntegerFastOps.evalUnaryOrNull(f, una, cons[i], isInfo, ipInfo, inInfo);
        BigInteger exp = switch (una) {
          case IntegerFastOps.NEGATE -> vals[i].negate();
          case IntegerFastOps.ABS -> vals[i].abs();
          case IntegerFastOps.SIGNUM -> BigInteger.valueOf(vals[i].signum());
          default -> throw new AssertionError();
        };
        check(tag + ":unary(" + una + "," + i + ")",
            decode(got, isInfo, ipInfo, inInfo).equals(exp),
            "got=" + decode(got, isInfo, ipInfo, inInfo) + " exp=" + exp);
      }
      // ToWord / ToInt
      for (int cnv : new int[] {IntegerFastOps.TO_INT, IntegerFastOps.TO_WORD}) {
        boolean ok = IntegerFastOps.evalToWord(f, cnv, cons[i], isInfo, ipInfo, inInfo);
        check(tag + ":toWord(" + cnv + "," + i + ")",
            ok && f.w[0] == vals[i].longValue(),
            "ok=" + ok + " got=" + f.w[0] + " exp=" + vals[i].longValue());
      }
      for (int j = 0; j < vals.length; j++) {
        // Compare
        int cmp = IntegerFastOps.evalCompare(cons[i], cons[j], isInfo, ipInfo, inInfo);
        check(tag + ":cmp(" + i + "," + j + ")",
            Integer.signum(cmp) == Integer.signum(vals[i].compareTo(vals[j])),
            "got=" + cmp + " exp=" + vals[i].compareTo(vals[j]));
        // Binary ops + f.r[0] preservation (INV-HEAP-002)
        for (int op : binOps) {
          f.r[0] = r0Sentinel;
          Con got = IntegerFastOps.evalBinaryOrNull(f, op, cons[i], cons[j], isInfo, ipInfo, inInfo);
          check(tag + ":r0-preserved(" + op + "," + i + "," + j + ")",
              f.r[0] == r0Sentinel, "f.r[0] clobbered");
          if (vals[j].signum() == 0 && op >= IntegerFastOps.QUOT && op <= IntegerFastOps.MOD) {
            check(tag + ":divzero-decline(" + op + "," + i + ")", got == null, "accepted 0");
          } else {
            BigInteger exp = refBinary(op, vals[i], vals[j]);
            BigInteger act = decode(got, isInfo, ipInfo, inInfo);
            check(tag + ":bin(" + op + "," + i + "," + j + ")",
                act.equals(exp), "got=" + act + " exp=" + exp);
          }
        }
        // Pair ops
        for (int pop : new int[] {IntegerFastOps.QUOT_REM, IntegerFastOps.DIV_MOD}) {
          boolean ok = IntegerFastOps.evalPairToScratch(f, pop, cons[i], cons[j], isInfo, ipInfo, inInfo);
          if (vals[j].signum() == 0) {
            check(tag + ":pair-divzero(" + pop + "," + i + ")", !ok, "accepted 0");
          } else {
            check(tag + ":pair-ok(" + pop + "," + i + "," + j + ")", ok, "declined");
            BigInteger expQ = refBinary(pop == IntegerFastOps.QUOT_REM ? IntegerFastOps.QUOT : IntegerFastOps.DIV, vals[i], vals[j]);
            BigInteger expR = refBinary(pop == IntegerFastOps.QUOT_REM ? IntegerFastOps.REM : IntegerFastOps.MOD, vals[i], vals[j]);
            BigInteger actQ = decode((Con) f.r[0], isInfo, ipInfo, inInfo);
            BigInteger actR = decode((Con) f.r[1], isInfo, ipInfo, inInfo);
            check(tag + ":pair-val(" + pop + "," + i + "," + j + ")",
                actQ.equals(expQ) && actR.equals(expR),
                "got=(" + actQ + "," + actR + ") exp=(" + expQ + "," + expR + ")");
          }
        }
      }
    }
    f.r[0] = null;
    f.r[1] = null;
  }

  private static void testZeroAllocCompareAndToWord(Info isInfo, Info ipInfo, Info inInfo) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    Con a = BigNatOps.packInteger(
        f,
        new BigInteger("123456789012345678901234567890123456789012345678901234567890123456789"),
        isInfo, ipInfo, inInfo);
    Con b = BigNatOps.packInteger(
        f,
        new BigInteger("123456789012345678901234567890123456789012345678901234567890123456788"),
        isInfo, ipInfo, inInfo);
    Con neg = BigNatOps.packInteger(
        f,
        new BigInteger("-98765432109876543210987654321098765432109876543210987654321098765432"),
        isInfo, ipInfo, inInfo);
    // Warmup C2
    long sink = 0;
    for (int i = 0; i < 20_000; i++) {
      sink += IntegerFastOps.evalCompare(a, b, isInfo, ipInfo, inInfo);
      sink += IntegerFastOps.evalCompare(neg, a, isInfo, ipInfo, inInfo);
      IntegerFastOps.evalToWord(f, IntegerFastOps.TO_WORD, a, isInfo, ipInfo, inInfo);
      sink += f.w[0];
      IntegerFastOps.evalToWord(f, IntegerFastOps.TO_INT, neg, isInfo, ipInfo, inInfo);
      sink += f.w[0];
    }
    var bean = (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
    long before = bean.getCurrentThreadAllocatedBytes();
    for (int i = 0; i < 10_000; i++) {
      sink += IntegerFastOps.evalCompare(a, b, isInfo, ipInfo, inInfo);
      sink += IntegerFastOps.evalCompare(neg, a, isInfo, ipInfo, inInfo);
      IntegerFastOps.evalToWord(f, IntegerFastOps.TO_WORD, a, isInfo, ipInfo, inInfo);
      sink += f.w[0];
      IntegerFastOps.evalToWord(f, IntegerFastOps.TO_INT, neg, isInfo, ipInfo, inInfo);
      sink += f.w[0];
    }
    long delta = bean.getCurrentThreadAllocatedBytes() - before;
    check("w33k:zero-alloc-cmp-toword", delta == 0L, "allocated " + delta + " bytes (sink=" + sink + ")");
  }

  private static void testNegativeCases(Info isInfo, Info ipInfo, Info inInfo) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    Con one = BigNatOps.boxIS(f, 1L, isInfo);
    // Zero-limb ByteArray in IP must be rejected (canonical IP > 0)
    ByteArray zeroLimb = BigNatOps.pack(new long[] {0L}, 1);
    Con badIp = new Con.R1(ipInfo, zeroLimb);
    check("w33k:reject-zero-limb-ip-bin",
        IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD, badIp, one, isInfo, ipInfo, inInfo) == null,
        "accepted zero-limb IP");
    check("w33k:reject-zero-limb-ip-cmp",
        IntegerFastOps.evalCompare(badIp, one, isInfo, ipInfo, inInfo) == Integer.MIN_VALUE,
        "accepted zero-limb IP in cmp");
    check("w33k:reject-zero-limb-ip-toword",
        !IntegerFastOps.evalToWord(f, IntegerFastOps.TO_WORD, badIp, isInfo, ipInfo, inInfo),
        "accepted zero-limb IP in toWord");
    check("w33k:reject-zero-limb-ip-unary",
        IntegerFastOps.evalUnaryOrNull(f, IntegerFastOps.NEGATE, badIp, isInfo, ipInfo, inInfo) == null,
        "accepted zero-limb IP in unary");
    // Foreign constructor sharing tag=1 must be rejected
    Info foreign = Info.constructor("Foreign", 1, new byte[] {Abi.REP_WORD});
    Con fCon = new Con.W1(foreign, 7L);
    check("w33k:reject-foreign-tag1",
        IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD, fCon, one, isInfo, ipInfo, inInfo) == null,
        "accepted foreign tag=1");
    // Bad opcodes rejected
    check("w33k:reject-bad-binop",
        IntegerFastOps.evalBinaryOrNull(f, 99, one, one, isInfo, ipInfo, inInfo) == null,
        "accepted bad binop");
    check("w33k:reject-bad-pairop",
        !IntegerFastOps.evalPairToScratch(f, 99, one, one, isInfo, ipInfo, inInfo),
        "accepted bad pairop");
    check("w33k:reject-bad-unaop",
        IntegerFastOps.evalUnaryOrNull(f, 99, one, isInfo, ipInfo, inInfo) == null,
        "accepted bad unaop");
  }

  public static void main(String[] args) {
    Info isStd = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
    Info ipStd = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
    Info inStd = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
    runDifferential(isStd, ipStd, inStd, "std");

    // Non-standard Info tags exercise the BigInteger fallback cleanly.
    Info isAlt = Info.constructor("IS", 10, new byte[] {Abi.REP_WORD});
    Info ipAlt = Info.constructor("IP", 20, new byte[] {Abi.REP_REF});
    Info inAlt = Info.constructor("IN", 30, new byte[] {Abi.REP_REF});
    runDifferential(isAlt, ipAlt, inAlt, "alt");

    testZeroAllocCompareAndToWord(isStd, ipStd, inStd);
    testNegativeCases(isStd, ipStd, inStd);

    System.out.println("wave33k-integer-fastops-zero-alloc-limb-cases ok (" + passed + " checks)");
  }
}
