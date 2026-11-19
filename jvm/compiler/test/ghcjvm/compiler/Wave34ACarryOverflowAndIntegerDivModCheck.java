// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.AotWarmupMain;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.JvmDirectSupport;
import ghcjvm.rts.LinkerCondyBootstrap;
import ghcjvm.rts.Loader;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.ThreadObserveOps;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.UnboxedRet;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.math.BigInteger;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;

/**
 * Wave 34A Gate-1: {@code $jvmDirect} lowering and zero-{@code
 * BigInteger} fast paths for the {@code carry-overflow} ({@code 8.69x} to
 * below {@code 1.5x}) and {@code integer-divmod} ({@code 10.24x} to below
 * {@code 2.0x}) hot loops.
 *
 * <p>Section 1 is a differential oracle fuzz (every expectation against
 * {@link BigInteger}): the new {@link BigNatOps} register helpers and
 * {@link ThreadObserveOps#listIndexDirect} across randomized and boundary
 * shapes. Section 2 compiles both real {@code -O2} fixtures, runs
 * {@link Loader#check} on every generated classfile, and proves the
 * loop workers are emitted as {@code $jvmDirect} methods. Section 3
 * runs the RTS warmup entrypoint and proves the single-fiber guard
 * still holds.
 */
public final class Wave34ACarryOverflowAndIntegerDivModCheck {
  private Wave34ACarryOverflowAndIntegerDivModCheck() {}

  private static int checks = 0;
  private static final List<String> failures = new ArrayList<>();

  private static void check(boolean cond, String name) {
    checks++;
    if (!cond) {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void ok(String name) {
    checks++;
  }

  private static void fail(String name, String detail) {
    checks++;
    failures.add(name + " :: " + detail);
    System.out.println("FAIL " + name + " :: " + detail);
  }

  public static void main(String[] args) throws Exception {
    resolveInputs();
    divModFuzz();
    if (!failures.isEmpty()) {
      throw report();
    }
    wordFuzz();
    if (!failures.isEmpty()) {
      throw report();
    }
    absNegSignumCmpFuzz();
    if (!failures.isEmpty()) {
      throw report();
    }
    pairFuzz();
    if (!failures.isEmpty()) {
      throw report();
    }
    listIndexFuzz();
    if (!failures.isEmpty()) {
      throw report();
    }
    fixtureAdmission("carry-overflow");
    if (!failures.isEmpty()) {
      throw report();
    }
    fixtureAdmission("integer-divmod");
    if (!failures.isEmpty()) {
      throw report();
    }
    check(RtsSwitchPoints.isSingleFiberUnbounded(), "w34a.warmup-single-fiber");
    System.out.println("ok wave34a-checks=" + checks);
    System.out.flush();
    // The warmup entrypoint exits the JVM itself (0 on success); it runs
    // last so every focused check above already reported.
    AotWarmupMain.main(new String[0]);
  }

  private static AssertionError report() {
    return new AssertionError("wave34a failures=" + failures.size()
        + " checks=" + checks + " :: " + String.join("; ", failures));
  }

  private static Path fixtureMain = null;
  private static Path harnessPath = null;
  private static Path bootDocsDir = null;
  private static String fixtureName = null;

  private static Path firstExisting(String... names) {
    for (String n : names) {
      Path p = Paths.get(n);
      if (Files.exists(p)) {
        return p;
      }
    }
    return null;
  }

  private static void resolveInputs() {
    bootDocsDir = firstExisting(".build/boot-archive/docs", "../../.build/boot-archive/docs");
    check(bootDocsDir != null && Files.isDirectory(bootDocsDir),
        "w34a.boot-docs-present");
    if (bootDocsDir == null) {
      throw new IllegalStateException("missing boot docs beside the worktree");
    }
  }

  // ------------------------------------------------- Integer carrier helpers

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static Fiber intFiber() {
    return new Fiber(1000, 1000, false);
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

  private static BigInteger decodeInteger(Object o) {
    if (o instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (o instanceof Con.R1 rc && rc.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      return rc.info.tag == 2 ? mag : mag.negate();
    }
    throw new IllegalArgumentException("not an Integer con: " + o);
  }

  /** Never-running code for unevaluated-thunk carriers. */
  private static final class NeverInt extends Code {
    final Info self = Info.thunk(this, 0, "w34ANever");

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("w34A: thunk forced");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverInt().self, new long[0], new Object[0]);
  }

  private static Thunk evaluatedThunk(Object v) {
    Thunk t = new Thunk(new NeverInt().self, new long[0], new Object[0]);
    t.publish(v);
    return t;
  }

  /** Floor quotient, matching GHC's {@code integerDiv}. */
  private static BigInteger floorDiv(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      return qr[0].subtract(BigInteger.ONE);
    }
    return qr[0];
  }

  /** Floor remainder, matching GHC's {@code integerMod}. */
  private static BigInteger floorMod(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      return qr[1].add(b);
    }
    return qr[1];
  }

  private static void checkValue(String op, String detail, BigInteger want, Con got) {
    if (got == null) {
      fail("w34a.fuzz-" + op + "-answered", detail);
      return;
    }
    BigInteger decoded;
    try {
      decoded = decodeInteger(got);
    } catch (Exception e) {
      fail("w34a.fuzz-" + op + "-decode", detail + " :: " + e);
      return;
    }
    if (!decoded.equals(want)) {
      fail("w34a.fuzz-" + op + "-value",
          detail + " want " + want + " got " + decoded);
      return;
    }
    ok("w34a.fuzz-" + op);
  }

  /** Randomized 0..6-limb signed shapes plus every 64-bit boundary. */
  private static List<BigInteger> w34aShapes() {
    BigInteger u64max = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    List<BigInteger> shapes = new ArrayList<>(List.of(
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.ONE.negate(),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63),
        BigInteger.ONE.shiftLeft(63).negate(),
        u64max,
        u64max.negate(),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(127).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(128),
        BigInteger.ONE.shiftLeft(128).negate()));
    for (int k = 1; k <= 6; k++) {
      BigInteger maxk = BigInteger.ONE.shiftLeft(64 * k).subtract(BigInteger.ONE);
      shapes.add(maxk);
      shapes.add(maxk.negate());
      shapes.add(BigInteger.ONE.shiftLeft(64 * k));
      shapes.add(BigInteger.ONE.shiftLeft(64 * k).negate());
      shapes.add(BigInteger.ONE.shiftLeft(64 * k - 1).add(BigInteger.valueOf(7)));
      shapes.add(BigInteger.ONE.shiftLeft(64 * k - 1).add(BigInteger.valueOf(7)).negate());
    }
    return shapes;
  }

  // --------------------------------------- Test 1: div/mod register fuzz

  private static void divModFuzz() {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    List<BigInteger> shapes = w34aShapes();
    BigInteger twoPow64 = BigInteger.ONE.shiftLeft(64);
    Random rng = new Random(0x34A1L);
    int cases = 0;
    // Targeted Long.MIN_VALUE / -1 edges: -MIN_VALUE needs 65 bits.
    BigInteger min = BigInteger.valueOf(Long.MIN_VALUE);
    BigInteger[][] minPairs = {
        {min, min}, {min, BigInteger.valueOf(-1L)}, {BigInteger.valueOf(-1L), min},
        {min, BigInteger.ONE}, {BigInteger.ONE, min},
        {BigInteger.valueOf(Long.MAX_VALUE), min}, {min, BigInteger.valueOf(Long.MAX_VALUE)},
        {min, BigInteger.valueOf(2L)}, {BigInteger.valueOf(2L), min},
    };
    for (BigInteger[] pair : minPairs) {
      checkDivModPair(pair[0], pair[1]);
      cases += 2;
      if (!failures.isEmpty()) {
        return;
      }
    }
    // Targeted 2^64 divisor (IP([0L, 1L])) across 0..3-limb dividends.
    BigInteger[] pow64Dividends = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.ONE.shiftLeft(63), twoPow64.subtract(BigInteger.ONE),
        twoPow64, twoPow64.add(BigInteger.ONE),
        twoPow64.add(BigInteger.valueOf(987654321L)),
        BigInteger.ONE.shiftLeft(127).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(127), BigInteger.ONE.shiftLeft(128),
        BigInteger.ONE.shiftLeft(128).add(twoPow64).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(191).add(BigInteger.valueOf(7)),
    };
    for (BigInteger a : pow64Dividends) {
      checkDivModPair(a, twoPow64);
      cases += 2;
      if (!failures.isEmpty()) {
        return;
      }
    }
    // Randomized 1..6-limb signed pairs.
    while (cases < 3200) {
      BigInteger a = shapes.get(rng.nextInt(shapes.size()));
      BigInteger b = shapes.get(rng.nextInt(shapes.size()));
      checkDivModPair(a, b);
      cases += 2;
      if (!failures.isEmpty()) {
        return;
      }
    }
    // Zero divisor: integerDivDirect answers null with the anti-retry
    // cooldown (the eager path raises divZeroError exactly). The older
    // integerModDirect answers bare null (the emitter's null check aborts
    // to the eager path); it must never answer a value.
    for (BigInteger a : new BigInteger[] {
        BigInteger.ZERO, BigInteger.ONE, min, twoPow64, twoPow64.negate()}) {
      Object ca = conInteger(a);
      Object cz = conInteger(BigInteger.ZERO);
      Fiber f = intFiber();
      check(BigNatOps.integerDivDirect(f, ca, cz) == null
          && f.jvmDirectAbort
          && f.jvmDirectCooldown == JvmDirectSupport.ABORT_COOLDOWN,
          "w34a.fuzz-div-zero-divisor");
      Fiber g = intFiber();
      check(BigNatOps.integerModDirect(g, ca, cz) == null,
          "w34a.fuzz-div-zero-modulus");
    }
    // Unevaluated thunks: null with the transient thunk abort and zero
    // cooldown, so the eager fallback forces exactly and the next call
    // re-enters.
    Object good = conInteger(BigInteger.valueOf(42));
    Thunk lazy = unevaluatedThunk();
    Fiber f = intFiber();
    check(BigNatOps.integerDivDirect(f, lazy, good) == null
        && f.jvmDirectAbort && f.jvmDirectCooldown == 0,
        "w34a.fuzz-div-thunk-a");
    Fiber g = intFiber();
    check(BigNatOps.integerDivDirect(g, good, lazy) == null
        && g.jvmDirectAbort && g.jvmDirectCooldown == 0,
        "w34a.fuzz-div-thunk-b");
    // The older integerModDirect keeps its exact contract (bare null on an
    // unevaluated operand; the emitter's shared null check aborts to the
    // eager path, which forces exactly): it must never answer a value.
    Fiber h = intFiber();
    check(BigNatOps.integerModDirect(h, lazy, good) == null,
        "w34a.fuzz-mod-thunk-a");
    Fiber k = intFiber();
    check(BigNatOps.integerModDirect(k, good, lazy) == null,
        "w34a.fuzz-mod-thunk-b");
    System.out.println("info w34a.divmod-cases=" + cases);
    check(failures.isEmpty(), "w34a.divmod-differential-fuzz");
  }

  private static void checkDivModPair(BigInteger a, BigInteger b) {
    Object ca = conInteger(a);
    Object cb = conInteger(b);
    Fiber f = intFiber();
    if (b.signum() != 0) {
      checkValue("div", a + " div " + b, floorDiv(a, b),
          BigNatOps.integerDivDirect(f, ca, cb));
      Fiber g = intFiber();
      checkValue("mod", a + " mod " + b, floorMod(a, b),
          BigNatOps.integerModDirect(g, ca, cb));
    }
  }

  // --------------------------------- Test 2: fromWord/toWord register fuzz

  private static void wordFuzz() {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    long[] words = {
        0L, 1L, 2L, 42L, 104729L, -42L,
        Long.MAX_VALUE, Long.MIN_VALUE, -1L, -2L,
        6364136223846793005L, 1442695040888963407L, -6364136223846793005L,
    };
    for (long u : words) {
      BigInteger want = u >= 0L ? BigInteger.valueOf(u)
          : BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(u));
      Fiber f = intFiber();
      checkValue("fromword", "fromWord# " + u, want,
          BigNatOps.integerFromWordDirect(f, u));
      if (!failures.isEmpty()) {
        return;
      }
    }
    // maxBound :: Word (-1L) packs as a positive 1-limb IP, never a
    // negative IS.
    Fiber f = intFiber();
    Con maxBound = BigNatOps.integerFromWordDirect(f, -1L);
    check(maxBound instanceof Con.R1 && maxBound.info.tag == 2
        && decodeInteger(maxBound).equals(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)),
        "w34a.fuzz-fromword-maxbound-ip");
    // minBound-as-unsigned (2^63) is a 1-limb IP too.
    Fiber g = intFiber();
    Con minUnsigned = BigNatOps.integerFromWordDirect(g, Long.MIN_VALUE);
    check(minUnsigned instanceof Con.R1 && minUnsigned.info.tag == 2
        && decodeInteger(minUnsigned).equals(BigInteger.ONE.shiftLeft(63)),
        "w34a.fuzz-fromword-minbound-ip");
    Random rng = new Random(0x34A2L);
    int cases = words.length + 2;
    while (cases < 600) {
      long u = rng.nextLong();
      BigInteger want = u >= 0L ? BigInteger.valueOf(u)
          : BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(u));
      checkValue("fromword", "fromWord# " + u, want,
          BigNatOps.integerFromWordDirect(intFiber(), u));
      cases++;
      if (!failures.isEmpty()) {
        return;
      }
    }
    // toWord: low 64 bits reinterpreted unsigned, across signs and widths.
    BigInteger twoPow64 = BigInteger.ONE.shiftLeft(64);
    List<BigInteger> shapes = w34aShapes();
    for (BigInteger v : shapes) {
      long want = v.mod(twoPow64).longValue();
      Fiber h = intFiber();
      long got = BigNatOps.integerToWordDirect(h, conInteger(v));
      if (h.jvmDirectAbort || got != want) {
        fail("w34a.fuzz-toword-value", v + " want " + want + " got " + got);
        return;
      }
      ok("w34a.fuzz-toword");
    }
    // toWord on an unevaluated thunk aborts (0L is dead on the abort path).
    Fiber k = intFiber();
    check(BigNatOps.integerToWordDirect(k, unevaluatedThunk()) == 0L
        && k.jvmDirectAbort && k.jvmDirectCooldown == 0,
        "w34a.fuzz-toword-thunk");
    System.out.println("info w34a.word-cases=" + (cases + shapes.size()));
    check(failures.isEmpty(), "w34a.word-differential-fuzz");
  }

  // ------------------------- Test 3: abs/negate/signum/cmp register fuzz

  private static void absNegSignumCmpFuzz() {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    List<BigInteger> shapes = w34aShapes();
    for (BigInteger v : shapes) {
      Object cv = conInteger(v);
      checkValue("abs", "abs " + v, v.abs(),
          BigNatOps.integerAbsDirect(intFiber(), cv));
      if (!failures.isEmpty()) {
        return;
      }
      checkValue("negate", "negate " + v, v.negate(),
          BigNatOps.integerNegateDirect(intFiber(), cv));
      if (!failures.isEmpty()) {
        return;
      }
      checkValue("signum", "signum " + v, BigInteger.valueOf(v.signum()),
          BigNatOps.integerSignumDirect(intFiber(), cv));
      if (!failures.isEmpty()) {
        return;
      }
    }
    // IS(Long.MIN_VALUE) <-> IP([Long.MIN_VALUE]) canonical round-trip:
    // abs(-2^63) is +2^63 (a 1-limb IP); its negation is IS(MIN_VALUE).
    Object minIs = conInteger(BigInteger.valueOf(Long.MIN_VALUE));
    Fiber f = intFiber();
    Con absMin = BigNatOps.integerAbsDirect(f, minIs);
    check(absMin instanceof Con.R1 && absMin.info.tag == 2
        && decodeInteger(absMin).equals(BigInteger.ONE.shiftLeft(63)),
        "w34a.fuzz-abs-minvalue-ip");
    Fiber g = intFiber();
    Con negAbsMin = BigNatOps.integerNegateDirect(g, absMin);
    check(negAbsMin instanceof Con.W1 w && w.w0 == Long.MIN_VALUE,
        "w34a.fuzz-negate-2pow63-is");
    // abs/negate of an unevaluated thunk: transient abort, zero cooldown.
    Object good = conInteger(BigInteger.valueOf(7));
    Fiber h = intFiber();
    check(BigNatOps.integerAbsDirect(h, unevaluatedThunk()) == null
        && h.jvmDirectAbort && h.jvmDirectCooldown == 0,
        "w34a.fuzz-abs-thunk");
    Fiber k = intFiber();
    check(BigNatOps.integerNegateDirect(k, unevaluatedThunk()) == null
        && k.jvmDirectAbort && k.jvmDirectCooldown == 0,
        "w34a.fuzz-negate-thunk");
    Fiber m = intFiber();
    check(BigNatOps.integerSignumDirect(m, unevaluatedThunk()) == null
        && m.jvmDirectAbort && m.jvmDirectCooldown == 0,
        "w34a.fuzz-signum-thunk");
    // All six comparison selectors across signs and widths.
    Random rng = new Random(0x34A3L);
    int cases = 0;
    int[] ops = {
        BigNatOps.CMP_EQ, BigNatOps.CMP_NE, BigNatOps.CMP_LT,
        BigNatOps.CMP_LE, BigNatOps.CMP_GT, BigNatOps.CMP_GE,
    };
    String[] opNames = {"eq", "ne", "lt", "le", "gt", "ge"};
    while (cases < 1200) {
      BigInteger a = shapes.get(rng.nextInt(shapes.size()));
      BigInteger b = shapes.get(rng.nextInt(shapes.size()));
      Object ca = conInteger(a);
      Object cb = conInteger(b);
      int c = a.compareTo(b);
      long[] want = {
          c == 0 ? 1L : 0L, c != 0 ? 1L : 0L, c < 0 ? 1L : 0L,
          c <= 0 ? 1L : 0L, c > 0 ? 1L : 0L, c >= 0 ? 1L : 0L,
      };
      for (int i = 0; i < ops.length; i++) {
        Fiber cf = intFiber();
        long got = BigNatOps.integerCmpDirect(cf, ca, cb, ops[i]);
        if (cf.jvmDirectAbort || got != want[i]) {
          fail("w34a.fuzz-cmp-value",
              a + " " + opNames[i] + " " + b + " want " + want[i] + " got " + got);
          return;
        }
        ok("w34a.fuzz-cmp");
      }
      cases++;
    }
    // Comparison against an unevaluated thunk: transient abort, zero cooldown.
    Fiber t = intFiber();
    check(BigNatOps.integerCmpDirect(t, unevaluatedThunk(), good, BigNatOps.CMP_EQ) == 0L
        && t.jvmDirectAbort && t.jvmDirectCooldown == 0,
        "w34a.fuzz-cmp-thunk");
    System.out.println("info w34a.abscmp-cases=" + (shapes.size() * 3 + cases * 6));
    check(failures.isEmpty(), "w34a.abscmp-differential-fuzz");
  }

  // ----------------------------------- Test 4: quotRem/divMod pair fuzz

  private static void pairFuzz() {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    List<BigInteger> shapes = w34aShapes();
    Random rng = new Random(0x34A4L);
    int cases = 0;
    // Targeted Long.MIN_VALUE / -1 edges (the overflow pair needs limbs).
    BigInteger min = BigInteger.valueOf(Long.MIN_VALUE);
    BigInteger[][] minPairs = {
        {min, min}, {min, BigInteger.valueOf(-1L)}, {BigInteger.valueOf(-1L), min},
        {min, BigInteger.ONE}, {BigInteger.ONE, min},
        {min, BigInteger.valueOf(2L)}, {BigInteger.valueOf(2L), min},
    };
    for (BigInteger[] pair : minPairs) {
      checkPairValues(pair[0], pair[1]);
      cases += 2;
      if (!failures.isEmpty()) {
        return;
      }
    }
    // Targeted 0 <= a < b (the quotient-zero fast path).
    BigInteger twoPow64 = BigInteger.ONE.shiftLeft(64);
    BigInteger[][] smallWide = {
        {BigInteger.ZERO, twoPow64}, {BigInteger.ONE, twoPow64},
        {BigInteger.valueOf(42), twoPow64},
        {BigInteger.valueOf(42), BigInteger.ONE.shiftLeft(128)},
        {BigInteger.ONE.shiftLeft(63), twoPow64},
    };
    for (BigInteger[] pair : smallWide) {
      checkPairValues(pair[0], pair[1]);
      cases += 2;
      if (!failures.isEmpty()) {
        return;
      }
    }
    while (cases < 2400) {
      BigInteger a = shapes.get(rng.nextInt(shapes.size()));
      BigInteger b = shapes.get(rng.nextInt(shapes.size()));
      checkPairValues(a, b);
      cases += 2;
      if (!failures.isEmpty()) {
        return;
      }
    }
    // Zero divisor: null with the anti-retry cooldown on both pairs.
    for (BigInteger a : new BigInteger[] {
        BigInteger.ZERO, BigInteger.ONE, min, twoPow64}) {
      Object ca = conInteger(a);
      Object cz = conInteger(BigInteger.ZERO);
      Fiber f = intFiber();
      check(BigNatOps.integerQuotRemDirect(f, ca, cz) == null
          && f.jvmDirectAbort
          && f.jvmDirectCooldown == JvmDirectSupport.ABORT_COOLDOWN,
          "w34a.fuzz-pair-zero-quotrem");
      Fiber g = intFiber();
      check(BigNatOps.integerDivModDirect(g, ca, cz) == null
          && g.jvmDirectAbort
          && g.jvmDirectCooldown == JvmDirectSupport.ABORT_COOLDOWN,
          "w34a.fuzz-pair-zero-divmod");
    }
    // Unevaluated thunks: transient abort, zero cooldown.
    Object good = conInteger(BigInteger.valueOf(42));
    Thunk lazy = unevaluatedThunk();
    Fiber f = intFiber();
    check(BigNatOps.integerQuotRemDirect(f, lazy, good) == null
        && f.jvmDirectAbort && f.jvmDirectCooldown == 0,
        "w34a.fuzz-pair-thunk-qr");
    Fiber g = intFiber();
    check(BigNatOps.integerDivModDirect(g, good, lazy) == null
        && g.jvmDirectAbort && g.jvmDirectCooldown == 0,
        "w34a.fuzz-pair-thunk-dm");
    System.out.println("info w34a.pair-cases=" + cases);
    check(failures.isEmpty(), "w34a.pair-differential-fuzz");
  }

  private static void checkPairValues(BigInteger a, BigInteger b) {
    Object ca = conInteger(a);
    Object cb = conInteger(b);
    if (b.signum() == 0) {
      return;
    }
    BigInteger[] trunc = a.divideAndRemainder(b);
    Fiber f = intFiber();
    UnboxedRet.RetRR qr = BigNatOps.integerQuotRemDirect(f, ca, cb);
    if (qr == null || f.jvmDirectAbort) {
      fail("w34a.fuzz-pair-qr-answered", a + " `quotRem` " + b);
      return;
    }
    checkValue("qr-q", a + " quot " + b, trunc[0], (Con) qr.r0);
    if (!failures.isEmpty()) {
      return;
    }
    checkValue("qr-r", a + " rem " + b, trunc[1], (Con) qr.r1);
    if (!failures.isEmpty()) {
      return;
    }
    Fiber g = intFiber();
    UnboxedRet.RetRR dm = BigNatOps.integerDivModDirect(g, ca, cb);
    if (dm == null || g.jvmDirectAbort) {
      fail("w34a.fuzz-pair-dm-answered", a + " `divMod` " + b);
      return;
    }
    checkValue("dm-q", a + " div " + b, floorDiv(a, b), (Con) dm.r0);
    if (!failures.isEmpty()) {
      return;
    }
    checkValue("dm-r", a + " mod " + b, floorMod(a, b), (Con) dm.r1);
  }

  // ---------------------------------------- Test 5: listIndex spine fuzz

  /**
   * The link-canonical {@code (:)} descriptor, published into the test
   * JVM exactly the way a real program link publishes it (same canonical
   * constructor key bytes as {@code ListOps}, same
   * {@link LinkerCondyBootstrap#publishInfo} path the {@link ghcjvm.rts.Linker}
   * uses per linked constructor). Identity with this descriptor is the
   * whole admission contract of the indexing loop.
   */
  private static final Info CONS_INFO =
      Info.constructor(":", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});

  static {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", "GHC.Internal.Types");
    id.put("name", ":");
    id.put("ns", "d");
    id.put("unit", "ghc-internal");
    LinkerCondyBootstrap.publishInfo(Json.render(id), CONS_INFO);
  }

  /** An evaluated {@code (:)} spine of {@code n} integer elements. */
  private static Object consList(int n) {
    Object tail = conInteger(BigInteger.valueOf(4096L + n));
    for (int i = n - 1; i >= 0; i--) {
      tail = new Con.R2(CONS_INFO, conInteger(BigInteger.valueOf(i)), tail);
    }
    return tail;
  }

  private static void listIndexFuzz() {
    // Evaluated spines of length 0..128: head, middle, and last answer
    // the element; out-of-bounds and negative indices refuse with the
    // anti-retry cooldown (the eager STG path raises exactly).
    int cases = 0;
    for (int n = 0; n <= 128; n++) {
      Object xs = consList(n);
      if (n > 0) {
        for (long idx : new long[] {0L, n / 2L, n - 1L}) {
          Fiber f = intFiber();
          Object got = ThreadObserveOps.listIndexDirect(f, xs, idx);
          BigInteger want = BigInteger.valueOf(idx);
          if (f.jvmDirectAbort || got == null || !decodeInteger(got).equals(want)) {
            fail("w34a.fuzz-list-index-value", "n=" + n + " idx=" + idx);
            return;
          }
          ok("w34a.fuzz-list-index");
          cases++;
        }
      }
      Fiber oob = intFiber();
      check(ThreadObserveOps.listIndexDirect(oob, xs, n) == null
          && oob.jvmDirectAbort
          && oob.jvmDirectCooldown == JvmDirectSupport.ABORT_COOLDOWN,
          "w34a.fuzz-list-index-oob");
      Fiber neg = intFiber();
      check(ThreadObserveOps.listIndexDirect(neg, xs, -1L) == null
          && neg.jvmDirectAbort
          && neg.jvmDirectCooldown == JvmDirectSupport.ABORT_COOLDOWN,
          "w34a.fuzz-list-index-negative");
      cases += 2;
      if (!failures.isEmpty()) {
        return;
      }
    }
    // Lazy spine cells: an unevaluated tail aborts transiently with zero
    // cooldown, so forcing the spine once lets the next call re-enter.
    Object lazyTail = new Con.R2(CONS_INFO, conInteger(BigInteger.ZERO), unevaluatedThunk());
    Fiber s = intFiber();
    check(ThreadObserveOps.listIndexDirect(s, lazyTail, 1L) == null
        && s.jvmDirectAbort && s.jvmDirectCooldown == 0,
        "w34a.fuzz-list-index-lazy-spine");
    // A published (indirection-resolved) spine cell behaves the same: the
    // tail thunk publishes the next cons cell, whose head answers.
    Object forcedTail = new Con.R2(CONS_INFO, conInteger(BigInteger.ZERO),
        evaluatedThunk(new Con.R2(CONS_INFO, conInteger(BigInteger.ONE),
            conInteger(BigInteger.valueOf(4097)))));
    Fiber ps = intFiber();
    Object pgot = ThreadObserveOps.listIndexDirect(ps, forcedTail, 1L);
    check(pgot != null && !ps.jvmDirectAbort && decodeInteger(pgot).equals(BigInteger.ONE),
        "w34a.fuzz-list-index-forced-spine");
    // Lazy element cells: the spine resolves but the head is unevaluated.
    Object lazyHead = new Con.R2(CONS_INFO, unevaluatedThunk(),
        conInteger(BigInteger.valueOf(9)));
    Fiber e = intFiber();
    check(ThreadObserveOps.listIndexDirect(e, lazyHead, 0L) == null
        && e.jvmDirectAbort && e.jvmDirectCooldown == 0,
        "w34a.fuzz-list-index-lazy-element");
    // A published head answers directly.
    Object forcedHead = new Con.R2(CONS_INFO, evaluatedThunk(conInteger(BigInteger.valueOf(7))),
        conInteger(BigInteger.valueOf(9)));
    Fiber pe = intFiber();
    Object hegot = ThreadObserveOps.listIndexDirect(pe, forcedHead, 0L);
    check(hegot != null && !pe.jvmDirectAbort && decodeInteger(hegot).equals(BigInteger.valueOf(7)),
        "w34a.fuzz-list-index-forced-element");
    // Null list and null fiber refuse fail-closed.
    Fiber z = intFiber();
    check(ThreadObserveOps.listIndexDirect(z, null, 0L) == null
        && z.jvmDirectAbort && z.jvmDirectCooldown == 0,
        "w34a.fuzz-list-index-null");
    System.out.println("info w34a.list-cases=" + (cases + 5));
    check(failures.isEmpty(), "w34a.list-differential-fuzz");
  }

  // ----------------------- Test 6: real -O2 fixture admission + Loader

  private static byte[] compileFixture(String name) throws Exception {
    fixtureName = name;
    fixtureMain = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/" + name + "/Main.jstg.json",
        "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/" + name + "/Main.jstg.json");
    harnessPath = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/" + name + "/BenchmarkHarness.jstg.json",
        "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/" + name
            + "/BenchmarkHarness.jstg.json");
    check(fixtureMain != null, "w34a." + name + ".fixture-present");
    check(harnessPath != null, "w34a." + name + ".harness-present");
    if (fixtureMain == null || harnessPath == null) {
      throw new IllegalStateException("missing fixture beside the worktree: " + name);
    }
    Path work = Files.createTempDirectory("w34a-" + name + "-");
    Path jar = work.resolve(name + ".jar");
    Path statsJson = work.resolve("stats.json");
    List<String> argv = new ArrayList<>(List.of("--opt-jstg=default", "--jar",
        jar.toString(), "--boot-docs", bootDocsDir.toString(),
        "--stats-json", statsJson.toString(),
        fixtureMain.toString()));
    argv.add(harnessPath.toString());
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "w34a." + name + ".real-compile");
    if (status != 0) {
      return null;
    }
    Map<String, byte[]> app = new HashMap<>();
    try (JarFile jf = new JarFile(jar.toFile())) {
      java.util.Enumeration<JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        JarEntry je = en.nextElement();
        if (je.getName().endsWith(".class")) {
          app.put(je.getName(), jf.getInputStream(je).readAllBytes());
        }
      }
    } catch (Exception e) {
      fail("w34a." + name + ".real-jar", String.valueOf(e));
      return null;
    }
    byte[] mainClass = null;
    for (Map.Entry<String, byte[]> e : app.entrySet()) {
      String key = e.getKey();
      if (key.endsWith("Main.class")) {
        String className = key.substring(0, key.length() - ".class".length());
        try {
          Loader.check(className, className, e.getValue());
          ok("w34a." + name + ".loader-check-main");
        } catch (Loader.Rejected ex) {
          fail("w34a." + name + ".loader-check-main", className + ": " + ex.getMessage());
          return null;
        }
        if (mainClass == null
            || key.endsWith("hs/main/Main.class") || key.equals("hs/main/Main.class")) {
          mainClass = e.getValue();
        }
      } else {
        String className = key.substring(0, key.length() - ".class".length());
        try {
          Loader.check(className, className, e.getValue());
        } catch (Loader.Rejected ex) {
          fail("w34a." + name + ".loader-check", className + ": " + ex.getMessage());
          return null;
        }
      }
    }
    check(mainClass != null, "w34a." + name + ".main-class-present");
    return mainClass;
  }

  /** Invoke targets per {@code $jvmDirect} method of the Main class. */
  private static Map<String, List<String>> directHelperRefs(byte[] mainClass) throws Exception {
    Map<String, List<String>> refs = new LinkedHashMap<>();
    for (MethodModel m : ClassFile.of().parse(mainClass).methods()) {
      String name = m.methodName().stringValue();
      if (!name.matches("(?:b|jd)\\d+\\$jvmDirect")) {
        continue;
      }
      List<String> calls = new ArrayList<>();
      if (m.code().isPresent()) {
        for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
          if (el instanceof InvokeInstruction inv) {
            calls.add(inv.method().owner().asInternalName() + "."
                + inv.method().name().stringValue());
          }
        }
      }
      refs.put(name, calls);
    }
    return refs;
  }

  private static void fixtureAdmission(String name) throws Exception {
    byte[] mainClass = compileFixture(name);
    if (mainClass == null) {
      return;
    }
    Map<String, List<String>> refs = directHelperRefs(mainClass);
    System.out.println("info w34a." + name + ".jvm-direct-workers=" + refs.size());
    if ("carry-overflow".equals(name)) {
      boolean hasListIndex = false;
      boolean hasDivOrMod = false;
      for (List<String> calls : refs.values()) {
        if (calls.contains("ghcjvm/rts/ThreadObserveOps.listIndexDirect")) {
          hasListIndex = true;
        }
        if (calls.contains("ghcjvm/rts/BigNatOps.integerDivDirect")
            || calls.contains("ghcjvm/rts/BigNatOps.integerModDirect")) {
          hasDivOrMod = true;
        }
      }
      check(!refs.isEmpty(), "w34a.carry-overflow.jd-worker-admitted");
      check(hasListIndex, "w34a.carry-overflow.wgo1-list-index");
      check(hasDivOrMod, "w34a.carry-overflow.wgo1-divmod");
    } else {
      boolean hasPair = false;
      boolean hasAbsOrCmp = false;
      for (List<String> calls : refs.values()) {
        if (calls.contains("ghcjvm/rts/BigNatOps.integerQuotRemDirect")
            || calls.contains("ghcjvm/rts/BigNatOps.integerDivModDirect")) {
          hasPair = true;
        }
        if (calls.contains("ghcjvm/rts/BigNatOps.integerAbsDirect")
            || calls.contains("ghcjvm/rts/BigNatOps.integerCmpDirect")) {
          hasAbsOrCmp = true;
        }
      }
      check(refs.size() >= 2, "w34a.integer-divmod.jd-workers-admitted");
      check(hasPair, "w34a.integer-divmod.wgo1-pair");
      check(hasAbsOrCmp, "w34a.integer-divmod.signedaround-abscmp");
    }
    checkWgo1JoinCalls(name, refs);
  }

  /**
   * Wave 34A part 2: the {@code $wgo1} loop worker (the 3-arg+free lifted
   * loop calling {@code listIndexDirect} in {@code carry-overflow} and
   * {@code integerQuotRemDirect}/{@code integerDivModDirect} in {@code
   * integer-divmod}) must carry at most one out-of-line {@code
   * jd*$jvmDirect} call (the single loop-exit join). Every per-iteration
   * {@code $j1..$j9} join lowers to an in-method label instead.
   */
  private static void checkWgo1JoinCalls(String name, Map<String, List<String>> refs) {
    Map<String, List<String>> candidates = new LinkedHashMap<>();
    for (Map.Entry<String, List<String>> e : refs.entrySet()) {
      boolean isWgo1;
      if ("carry-overflow".equals(name)) {
        isWgo1 = e.getValue().contains("ghcjvm/rts/ThreadObserveOps.listIndexDirect");
      } else {
        isWgo1 = e.getValue().contains("ghcjvm/rts/BigNatOps.integerQuotRemDirect")
            || e.getValue().contains("ghcjvm/rts/BigNatOps.integerDivModDirect");
      }
      if (isWgo1) {
        candidates.put(e.getKey(), e.getValue());
      }
    }
    check(!candidates.isEmpty(), "w34a." + name + ".wgo1-found");
    if (candidates.isEmpty()) {
      return;
    }
    // THE $wgo1 loop worker: the candidate that never calls another
    // candidate. Entry wrappers and peels tail-call the loop (a sibling
    // $jvmDirect edge with depth - 1); the loop itself only calls the
    // single loop-exit join.
    int worst = -1;
    int loops = 0;
    for (Map.Entry<String, List<String>> e : candidates.entrySet()) {
      boolean callsCandidate = false;
      for (String c : e.getValue()) {
        String callee = c.substring(c.lastIndexOf('.') + 1);
        if (callee.matches("(?:b|jd)\\d+\\$jvmDirect") && candidates.containsKey(callee)) {
          callsCandidate = true;
          break;
        }
      }
      if (callsCandidate) {
        continue;
      }
      loops++;
      int jdCalls = 0;
      for (String c : e.getValue()) {
        String callee = c.substring(c.lastIndexOf('.') + 1);
        if (callee.matches("jd\\d+\\$jvmDirect")) {
          jdCalls++;
        }
      }
      System.out.println("info w34a." + name + ".wgo1-jd-calls=" + jdCalls);
      if (jdCalls > worst) {
        worst = jdCalls;
      }
    }
    check(loops >= 1, "w34a." + name + ".wgo1-found");
    if (loops >= 1) {
      if (worst <= 1) {
        ok("w34a." + name + ".wgo1-inline-joins");
      } else {
        fail("w34a." + name + ".wgo1-inline-joins", "jd-calls=" + worst);
      }
    }
  }
}
