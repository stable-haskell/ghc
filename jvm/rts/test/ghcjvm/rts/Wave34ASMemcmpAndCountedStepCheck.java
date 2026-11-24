// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * Wave 34AS gate: zero-FFM cross-space {@code memcmp} plus the surgical
 * {@code BigNatOps.stepCountedRound} JIT-threshold fix.
 *
 * <p>Memcmp half: {@link MallocOps#memcmpCrossSpace} across all four carrier
 * pairs ({@code ByteArray} x {@code ByteArray}, {@code ByteArray} x {@code
 * NativeSegment}, {@code NativeSegment} x {@code ByteArray}, {@code
 * NativeSegment} x {@code NativeSegment}, plus {@code STATIC} literal legs)
 * for the short {@code k-nucleotide} lengths at every interior offset
 * {@code 0..7}, against an independent in-test oracle. Covers the unsigned
 * high-bit rule ({@code 0x80} sorts above {@code 0x7F}, exact positive
 * difference, never a negative signed-byte diff), exact prefix-match plus
 * last-byte difference magnitudes, {@code n == 0} answering {@code 0}
 * without dereferencing, and fail-closed refusal parity (overruns,
 * base-outside-span, NULL, raw absolute, {@code MANAGED}, unknown carriers,
 * negative lengths throw; freed/closed segments throw).
 *
 * <p>Counted-step half: {@code stepCountedRound} exists with the compact
 * single-round shape (private static, six parameters, {@code long} result,
 * {@code < 100B} of bytecode measured straight from the class bytes), an
 * arithKernel-shaped {@code runCountedIntegerLoop} program matches an
 * independent {@link BigInteger} oracle exactly (including the zero-trip and
 * divide-by-zero fault legs that the helper owns), and {@link
 * AotWarmupMain#trainBigNatOps} stays green.
 */
public final class Wave34ASMemcmpAndCountedStepCheck {
  private Wave34ASMemcmpAndCountedStepCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  /** Independent oracle: first differing unsigned byte difference, like C. */
  private static long refMemcmp(byte[] a, int ao, byte[] b, int bo, int n) {
    for (int i = 0; i < n; i++) {
      int x = a[ao + i] & 0xFF;
      int y = b[bo + i] & 0xFF;
      if (x != y) {
        return (long) (x - y);
      }
    }
    return 0L;
  }

  private static byte[] pattern(int n, int seed) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) ((i * 31 + seed) & 0xFF);
    }
    return out;
  }

  private static NativeSegment filledSegment(byte[] pat) {
    NativeSegment ns = new NativeSegment(pat.length);
    for (int i = 0; i < pat.length; i++) {
      ns.setByte(i, pat[i]);
    }
    return ns;
  }

  private static ByteArray filledArray(byte[] pat) {
    ByteArray ba = new ByteArray(pat.length, false);
    for (int i = 0; i < pat.length; i++) {
      ba.writeInt8(i, pat[i]);
    }
    return ba;
  }

  private static void expectRefused(String label, Runnable r, Class<? extends RuntimeException> kind) {
    try {
      r.run();
    } catch (RuntimeException e) {
      check(label, kind.isInstance(e), "wrong refusal: " + e);
      return;
    }
    check(label, false, "no refusal");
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

  private static BigInteger conToBigInteger(Con c) {
    if (c instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      return c.info.tag == 3 ? mag.negate() : mag;
    }
    throw new IllegalStateException("not an Integer Con: " + c);
  }

  public static void main(String[] args) throws Exception {
    byte[] patA = pattern(256, 7);
    byte[] patB = pattern(256, 19);
    NativeSegment nsA = filledSegment(patA);
    NativeSegment nsB = filledSegment(patB);
    ByteArray baA = filledArray(patA);
    ByteArray baB = filledArray(patB);
    byte[] litA = pattern(256, 7);
    byte[] litB = pattern(256, 19);
    int[] lens = {0, 1, 2, 3, 4, 6, 7, 8, 9, 12, 16, 18, 31, 32, 64};

    // 1. Carrier matrix x (offset, length) sweep against the oracle.
    for (int o0 = 0; o0 < 8; o0++) {
      for (int o1 = 0; o1 < 8; o1++) {
        for (int n : lens) {
          String tag = "o0=" + o0 + " o1=" + o1 + " n=" + n;
          check("segxseg:" + tag,
              MallocOps.memcmpCrossSpace(nsA.addr(o0), nsB.addr(o1), n)
                  == refMemcmp(patA, o0, patB, o1, n),
              tag);
          check("baxseg:" + tag,
              MallocOps.memcmpCrossSpace(baA, nsB.addr(o1), n)
                  == refMemcmp(patA, 0, patB, o1, n),
              tag);
          check("segxba:" + tag,
              MallocOps.memcmpCrossSpace(nsA.addr(o0), baB, n)
                  == refMemcmp(patA, o0, patB, 0, n),
              tag);
          check("staticxseg:" + tag,
              MallocOps.memcmpCrossSpace(Addr.box(litA, o0), nsB.addr(o1), n)
                  == refMemcmp(litA, o0, patB, o1, n),
              tag);
          check("segxstatic:" + tag,
              MallocOps.memcmpCrossSpace(nsA.addr(o0), Addr.box(litB, o1), n)
                  == refMemcmp(patA, o0, litB, o1, n),
              tag);
          check("staticxstatic:" + tag,
              MallocOps.memcmpCrossSpace(Addr.box(litA, o0), Addr.box(litB, o1), n)
                  == refMemcmp(litA, o0, litB, o1, n),
              tag);
        }
      }
      for (int n : lens) {
        check("baxba:o0=" + o0 + ":n=" + n,
            MallocOps.memcmpCrossSpace(baA, baB, n) == refMemcmp(patA, 0, patB, 0, n),
            "baxba");
      }
    }

    // 2. Unsigned high-bit rule: 0x80 sorts above 0x7F with an exact
    // positive difference, never a negative signed-byte diff.
    ByteArray hi = filledArray(new byte[] {(byte) 0x80});
    ByteArray lo = filledArray(new byte[] {(byte) 0x7F});
    check("unsigned:80>7f", MallocOps.memcmpCrossSpace(hi, lo, 1) == 1L, "got sign");
    check("unsigned:7f<80", MallocOps.memcmpCrossSpace(lo, hi, 1) == -1L, "got sign");
    byte[] eightHi = {(byte) 1, 2, 3, 4, 5, 6, 7, 8, (byte) 0x80};
    byte[] eightLo = {(byte) 1, 2, 3, 4, 5, 6, 7, 8, (byte) 0x00};
    check("unsigned:tail-hibyte",
        MallocOps.memcmpCrossSpace(filledSegment(eightHi).addr(0),
            filledSegment(eightLo).addr(0), 9)
            == 128L,
        "word/tail boundary");

    // 3. Exact prefix match plus last-byte difference (both directions).
    byte[] pre = pattern(16, 3);
    byte[] preDiff = pre.clone();
    preDiff[15] = (byte) (preDiff[15] + 17);
    long preExp = (pre[15] & 0xFF) - (preDiff[15] & 0xFF);
    NativeSegment nsPre = filledSegment(pre);
    NativeSegment nsPreDiff = filledSegment(preDiff);
    check("prefix:15-zero",
        MallocOps.memcmpCrossSpace(nsPre.addr(0), nsPreDiff.addr(0), 15) == 0L, "prefix");
    check("prefix:16-diff",
        MallocOps.memcmpCrossSpace(nsPre.addr(0), nsPreDiff.addr(0), 16) == preExp
            && preExp != 0L,
        "last-byte exp=" + preExp);
    check("prefix:16-neg",
        MallocOps.memcmpCrossSpace(nsPreDiff.addr(0), nsPre.addr(0), 16) == -preExp, "neg");

    // 4. Fail-closed refusal parity (same exception classes as the
    // existing MallocOps contracts).
    check("edge:n0-null", MallocOps.memcmpCrossSpace(null, null, 0) == 0L, "n=0");
    check("edge:n0-seg",
        MallocOps.memcmpCrossSpace(nsA.addr(200), nsB.addr(200), 0) == 0L, "n=0");
    expectRefused("edge:null",
        () -> MallocOps.memcmpCrossSpace(null, nsB.addr(0), 4), IndexOutOfBoundsException.class);
    expectRefused("edge:purezero",
        () -> MallocOps.memcmpCrossSpace(Addr.nullAddr(), nsB.addr(0), 4),
        IndexOutOfBoundsException.class);
    expectRefused("edge:overrun",
        () -> MallocOps.memcmpCrossSpace(nsA.addr(250), nsB.addr(0), 16),
        IndexOutOfBoundsException.class);
    expectRefused("edge:base-outside",
        () -> MallocOps.memcmpCrossSpace(nsA.addr(257), nsB.addr(0), 1L),
        IndexOutOfBoundsException.class);
    expectRefused("edge:static-overrun",
        () -> MallocOps.memcmpCrossSpace(Addr.box(litA, 255), nsB.addr(0), 3),
        IndexOutOfBoundsException.class);
    NativeSegment doomed = filledSegment(new byte[] {1, 2, 3, 4});
    Addr doomedAddr = doomed.addr(0);
    MallocOps.free(doomedAddr);
    expectRefused("edge:freed",
        () -> MallocOps.memcmpCrossSpace(doomedAddr, nsB.addr(0), 2),
        IllegalStateException.class);
    expectRefused("edge:rawabs",
        () -> MallocOps.memcmpCrossSpace(Addr.pure(0x1000L), nsB.addr(0), 2),
        IllegalStateException.class);
    Info isInfo = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
    Con.W1 wkey = new Con.W1(isInfo, 42L);
    Addr managed = HeapAddrOps.fromValue(wkey);
    check("edge:managed-shape", managed.profile() == Addr.Profile.MANAGED, "profile");
    expectRefused("edge:managed",
        () -> MallocOps.memcmpCrossSpace(managed, nsB.addr(0), 2), IllegalStateException.class);
    expectRefused("edge:unsupported",
        () -> MallocOps.memcmpCrossSpace("not-an-addr", nsB.addr(0), 2),
        IllegalStateException.class);
    expectRefused("edge:negative",
        () -> MallocOps.memcmpCrossSpace(nsA.addr(0), nsB.addr(0), -1L),
        IllegalStateException.class);
    expectRefused("edge:ba-overrun",
        () -> MallocOps.memcmpCrossSpace(baA, nsB.addr(0), 257L), IndexOutOfBoundsException.class);

    // 5. stepCountedRound shape: private static, six parameters, long
    // result, and under 100B of bytecode.
    java.lang.reflect.Method step =
        java.util.Arrays.stream(BigNatOps.class.getDeclaredMethods())
            .filter(m -> m.getName().equals("stepCountedRound"))
            .findFirst()
            .orElseThrow(() -> new IllegalStateException("no stepCountedRound"));
    int mods = step.getModifiers();
    check("step:shape",
        java.lang.reflect.Modifier.isPrivate(mods) && java.lang.reflect.Modifier.isStatic(mods)
            && step.getParameterCount() == 6 && step.getReturnType() == long.class,
        "mods=" + mods + " params=" + step.getParameterCount());
    int codeLen = codeLengthOf(BigNatOps.class, "stepCountedRound");
    check("step:size", codeLen < 100, "code_length=" + codeLen);

    // 6. arithKernel-shaped counted loop parity against BigInteger:
    // acc = sum_{r=0}^{N-1} ((r*r + c) mod m), r carried in w[0].
    Info infoIS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
    Info infoIP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
    Info infoIN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
    BigNatOps.cacheIntegerInfos(infoIS, infoIP, infoIN);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    BigInteger mod = BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(7));
    BigInteger cval = BigInteger.valueOf(123456789L);
    Con modCon = new Con.R1(infoIP, BigNatOps.fromBigInteger(mod));
    Con cCon = new Con.W1(infoIS, cval.longValueExact());
    int rounds = 32;
    String body =
        BigNatOps.encodeCountedProg(
            BigNatOps.COUNTED_OP_INT_FROM_W, 3, 0, 0,
            BigNatOps.COUNTED_OP_INT_MUL, 3, 3, 3,
            BigNatOps.COUNTED_OP_INT_ADD, 3, 3, 2,
            BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 3,
            BigNatOps.COUNTED_OP_INT_MOD, 0, 0, 1,
            BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
    Con got =
        BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE, new Con.W1(infoIS, 0L),
            new Object[] {modCon, cCon}, new long[] {0L, rounds, 0L, 0L, 1L}, "", body);
    BigInteger want = BigInteger.ZERO;
    for (int r = 0; r < rounds; r++) {
      BigInteger rr = BigInteger.valueOf(r);
      want = want.add(rr.multiply(rr).add(cval)).mod(mod);
    }
    check("counted:arith", got != null && conToBigInteger(got).equals(want) && !f.jvmDirectAbort,
        "got=" + got + " want=" + want);
    // Zero-trip leg: exit already holds, accInit untouched.
    Con zero =
        BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE, new Con.W1(infoIS, 9L),
            new Object[] {modCon, cCon}, new long[] {5L, 5L, 0L, 0L, 1L}, "", body);
    check("counted:zerotrip",
        zero instanceof Con.W1 wz && wz.w0 == 9L && !f.jvmDirectAbort, "zero=" + zero);
    // Fault leg: divide by a zero register refuses with the abort flag.
    Con zeroMod = new Con.W1(infoIS, 0L);
    Con fault =
        BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE, new Con.W1(infoIS, 0L),
            new Object[] {zeroMod, cCon}, new long[] {0L, 4L, 0L, 0L, 1L}, "", body);
    check("counted:fault", fault == null && f.jvmDirectAbort, "fault leg");
    f.jvmDirectAbort = false;

    // 7. AotWarmupMain training stays green at unit scale.
    check("warmup:train256", AotWarmupMain.trainBigNatOps(256) == 1, "train256");

    System.out.println("PASS Wave34ASMemcmpAndCountedStepCheck checks=" + passed);
  }
}
