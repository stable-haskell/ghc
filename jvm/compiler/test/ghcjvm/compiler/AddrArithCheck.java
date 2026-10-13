// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.util.List;
import java.util.Map;

/**
 * Focused AddrArith slice check: {@code minusAddr#} ({@code Addr# -> Addr#
 * -> Int#}) and {@code remAddr#} ({@code Addr# -> Int# -> Int#}) emitter
 * emit/verify/run against independent oracles, plus refusal arms.
 *
 * <p>Pinned semantics ({@code primops/vendor/primops.txt.pp}, table rows
 * {@code AddrSubOp}/{@code AddrRemOp}, both {@code NoEffect} (2, 1)
 * scalar): minus is same-owner wraparound difference; rem is the unsigned
 * address remainder (GHC {@code mo_wordURem}; native uses the absolute FFM
 * address). Static-profile operands stay REFUSED, as do cross-profile /
 * cross-owner minus and rem by zero (target-defined, pre-existing {@code
 * Addr} contracts verified in {@code jvm/rts/src/ghcjvm/rts/Addr.java};
 * this slice adds no new decision there).
 *
 * <p>Oracles: minus expects primitive wraparound {@code a - b},
 * cross-checked against signed {@link BigInteger} subtraction; rem
 * expects the unsigned {@link BigInteger} remainder, cross-checked
 * against {@link Long#remainderUnsigned}. Pure tokens carry the
 * arithmetic proof (null-relative values agree with native bit for bit,
 * per the {@code conformance/addr} precedents); the native leg asserts
 * same-owner values (minus) and emitter/RTS call-through consistency
 * (rem over absolute addresses, where only the RTS knows the base).
 *
 * <p>Modes: direct family-emitter emit/verify/run (default); {@code
 * --registered} additionally proves the registered Spec shapes and
 * admission (post-coordinator-wiring; fails on the parent with the
 * admission refusal, which is the failing-first red).
 */
public final class AddrArithCheck {
  private AddrArithCheck() {}

  private static final String MINUS = "minusAddr#";
  private static final String REM = "remAddr#";

  private static final AddrAddFamily FAMILY = new AddrAddFamily();
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  private interface MinusOp {
    long apply(Addr a, Addr b) throws Throwable;
  }

  private interface RemOp {
    long apply(Addr a, long modulus) throws Throwable;
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  /** Same-owner diff corpus: zero, positive, negative, and wraparound. */
  private static final long[][] MINUS_PAIRS = {
    {0L, 0L},
    {5L, 0L}, {0L, 5L}, {5L, 5L},
    {7L, 3L}, {3L, 7L},
    {-3L, 4L}, {4L, -3L},
    {42L, 42L},
    {1_000_007L, 0L}, {0L, 1_000_007L},
    {Long.MAX_VALUE, 0L}, {0L, Long.MAX_VALUE},
    {Long.MIN_VALUE, 1L}, {1L, Long.MIN_VALUE},
    {Long.MAX_VALUE, Long.MAX_VALUE}, {Long.MIN_VALUE, Long.MIN_VALUE},
    {Long.MAX_VALUE, Long.MIN_VALUE}, {Long.MIN_VALUE, Long.MAX_VALUE},
    {-1L, 1L}, {1L, -1L}, {-1L, -1L},
    {Long.MAX_VALUE, -1L}, {-1L, Long.MIN_VALUE},
    {0x0123456789ABCDEFL, 0xFEDCBA9876543210L},
    {0xFEDCBA9876543210L, 0x0123456789ABCDEFL},
  };

  /**
   * Unsigned rem corpus: small values, maxBound-bit tokens, modulus-1
   * patterns, and the unsigned-modulus lane patterns (negative {@code
   * Int#} moduli read as words under the frozen {@code Addr.rem}
   * {@code remainderUnsigned} contract; kept out of the native-diffed
   * corpus since native lowering there is unverified by this slice).
   */
  private static final long[][] REM_PAIRS = {
    {0L, 1L}, {0L, 5L},
    {5L, 1L}, {5L, 3L}, {7L, 3L}, {100L, 7L},
    {17L, 1L}, {1L, 17L}, {17L, 16L}, {16L, 17L},
    {Long.MAX_VALUE, 3L}, {Long.MAX_VALUE, Long.MAX_VALUE},
    {Long.MAX_VALUE - 1, Long.MAX_VALUE}, {Long.MAX_VALUE, 7L},
    {-1L, 1L}, {-1L, 3L}, {-1L, 5L}, {-8L, 5L}, {-1L, 7L}, {-1L, 16L},
    {Long.MIN_VALUE, 3L}, {Long.MIN_VALUE, 7L}, {Long.MIN_VALUE, Long.MAX_VALUE},
    {0x0123456789ABCDEFL, 0x100000000L}, {0xFEDCBA9876543210L, 123456789L},
    {5L, -1L}, {-8L, -1L}, {-1L, -1L}, {0L, -1L}, {Long.MIN_VALUE, -1L},
    {7L, -3L}, {-7L, -3L},
  };

  private static int minusCount;
  private static int remCount;
  private static int refusalCount;

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  /** Emit the minus word lane, verify the class, then invoke it through the JVM. */
  private static MethodHandle emitMinus(String tag, Primops.Emitter emitter, int pad)
      throws Throwable {
    require(emitter != null, "missing family emitter: " + MINUS);
    int[] a = pad == 0 ? new int[] {0, 1} : new int[] {2, 3};
    int[] r = pad == 0 ? new int[] {2} : new int[] {4};
    ClassDesc[] params = pad == 0
        ? new ClassDesc[] {CD_ADDR, CD_ADDR}
        : new ClassDesc[] {ConstantDescs.CD_long, CD_ADDR, CD_ADDR};
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.AddrArithMinus" + tag),
        clb -> clb.withMethodBody("op", MethodTypeDesc.of(ConstantDescs.CD_long, params),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, a, r);
              cb.lload(r[0]);
              cb.lreturn();
            }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + MINUS + tag);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    if (pad == 0) {
      return lookup.findStatic(lookup.lookupClass(), "op",
          MethodType.methodType(long.class, Addr.class, Addr.class));
    }
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class, Addr.class, Addr.class));
  }

  /** Emit the rem word lane, verify the class, then invoke it through the JVM. */
  private static MethodHandle emitRem(String tag, Primops.Emitter emitter, int pad)
      throws Throwable {
    require(emitter != null, "missing family emitter: " + REM);
    int[] a = pad == 0 ? new int[] {0, 1} : new int[] {2, 3};
    int[] r = pad == 0 ? new int[] {3} : new int[] {5};
    ClassDesc[] params = pad == 0
        ? new ClassDesc[] {CD_ADDR, ConstantDescs.CD_long}
        : new ClassDesc[] {ConstantDescs.CD_long, CD_ADDR, ConstantDescs.CD_long};
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.AddrArithRem" + tag),
        clb -> clb.withMethodBody("op", MethodTypeDesc.of(ConstantDescs.CD_long, params),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, a, r);
              cb.lload(r[0]);
              cb.lreturn();
            }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + REM + tag);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    if (pad == 0) {
      return lookup.findStatic(lookup.lookupClass(), "op",
          MethodType.methodType(long.class, Addr.class, long.class));
    }
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class, Addr.class, long.class));
  }

  private static MinusOp minusOf(MethodHandle plain, MethodHandle padded, int pad) {
    if (pad == 0) {
      return (a, b) -> (long) plain.invokeExact(a, b);
    }
    return (a, b) -> (long) padded.invokeExact(0L, a, b);
  }

  private static RemOp remOf(MethodHandle plain, MethodHandle padded, int pad) {
    if (pad == 0) {
      return (a, m) -> (long) plain.invokeExact(a, m);
    }
    return (a, m) -> (long) padded.invokeExact(0L, a, m);
  }

  private static long minusExpected(long a, long b) {
    long want = a - b;
    require(BigInteger.valueOf(a).subtract(BigInteger.valueOf(b)).longValue() == want,
        "minus oracle skew: " + a + "," + b);
    return want;
  }

  private static long remExpected(long token, long modulus) {
    require(modulus != 0L, "rem oracle called with zero modulus");
    long want = new BigInteger(Long.toUnsignedString(token))
        .mod(new BigInteger(Long.toUnsignedString(modulus))).longValue();
    require(Long.remainderUnsigned(token, modulus) == want,
        "rem oracle skew: " + token + "," + modulus);
    return want;
  }

  private static void minusCase(MinusOp op, long a, long b) throws Throwable {
    long want = minusExpected(a, b);
    long got = op.apply(Addr.pure(a), Addr.pure(b));
    require(got == want, "minusAddr# " + a + "," + b + " want " + want + " got " + got);
    minusCount++;
  }

  private static void remCase(RemOp op, long token, long modulus) throws Throwable {
    long want = remExpected(token, modulus);
    long got = op.apply(Addr.pure(token), modulus);
    require(got == want,
        "remAddr# " + token + "," + modulus + " want " + want + " got " + got);
    remCount++;
  }

  /** Assert REFUSED; never assert a result on the refused domain. */
  private static void requireRefused(String tag, ThrowingRunnable body, String mustContain) {
    try {
      body.run();
    } catch (IllegalStateException expected) {
      require(expected.getMessage() != null && expected.getMessage().contains(mustContain),
          tag + ": refusal message drift: " + expected.getMessage());
      refusalCount++;
      return;
    } catch (Throwable t) {
      throw new AssertionError(tag + ": wrong throw: " + t);
    }
    throw new AssertionError(tag + ": silently defined, expected REFUSED containing \""
        + mustContain + "\"");
  }

  private static long nextSeed(long seed) {
    seed ^= seed << 13;
    seed ^= seed >>> 7;
    seed ^= seed << 17;
    return seed;
  }

  private static void pureLeg(MinusOp m0, MinusOp m1, RemOp r0, RemOp r1) throws Throwable {
    // Unsigned pins shared with conformance/addr/AddrUnsignedOrdRem.
    require(remExpected(-8L, 5L) == 3L, "unsigned rem pin drift");
    require(remExpected(-1L, 5L) == 0L, "maxBound rem pin drift");
    require(remExpected(5L, -1L) == 5L, "unsigned-modulus pin drift");
    for (long[] pair : MINUS_PAIRS) {
      minusCase(m0, pair[0], pair[1]);
      minusCase(m1, pair[0], pair[1]);
    }
    for (long[] pair : REM_PAIRS) {
      remCase(r0, pair[0], pair[1]);
      remCase(r1, pair[0], pair[1]);
    }
    long seed = 0x4144524152495448L;
    for (int i = 0; i < 256; i++) {
      seed = nextSeed(seed);
      long a = seed;
      seed = nextSeed(seed);
      minusCase(i % 2 == 0 ? m0 : m1, a, seed);
      seed = nextSeed(seed);
      long token = seed;
      seed = nextSeed(seed);
      long modulus = seed == 0L ? 1L : seed;
      remCase(i % 2 == 0 ? r0 : r1, token, modulus);
    }
  }

  private static void nativeLeg(MinusOp m0, MinusOp m1, RemOp r0, RemOp r1) throws Throwable {
    try (NativeSegment s1 = new NativeSegment(64); NativeSegment s2 = new NativeSegment(64)) {
      Addr hi = Addr.nativeAddr(s1, 8);
      Addr lo = Addr.nativeAddr(s1, 3);
      Addr base = Addr.nativeAddr(s1, 0);
      Addr other = Addr.nativeAddr(s2, 0);
      require(m0.apply(hi, lo) == 5L, "native minus layout 0");
      minusCount++;
      require(m1.apply(hi, lo) == 5L, "native minus layout 1");
      minusCount++;
      require(m0.apply(base, base) == 0L, "native minus zero");
      minusCount++;
      require(m1.apply(lo, hi) == -5L, "native minus negative");
      minusCount++;
      requireRefused("minus/cross-owner-0", () -> m0.apply(hi, other),
          "distinct NativeSegment owners");
      requireRefused("minus/cross-owner-1", () -> m1.apply(hi, other),
          "distinct NativeSegment owners");
      requireRefused("minus/cross-profile", () -> m0.apply(Addr.pure(1L), hi), "cross-profile");
      // Native rem rides the absolute address: assert emitter/RTS
      // call-through consistency here; arithmetic is pinned on pure tokens.
      Addr rn = Addr.nativeAddr(s1, 8);
      for (long m : new long[] {1L, 3L, 5L, 7L, 16L, 100L}) {
        long want = rn.rem(m);
        require(r0.apply(rn, m) == want, "native rem layout 0, modulus " + m);
        remCount++;
        require(r1.apply(rn, m) == want, "native rem layout 1, modulus " + m);
        remCount++;
      }
      requireRefused("rem/native-by-zero", () -> r0.apply(rn, 0L), "by zero");
    }
  }

  private static void staticLeg(MinusOp m0, MinusOp m1, RemOp r0, RemOp r1) {
    Addr sA = Addr.staticBytes(new byte[] {'a', 'b'});
    Addr sB = Addr.staticBytes(new byte[] {'a', 'b'});
    Addr sA1 = sA.plus(1L);
    requireRefused("minus/static-same-owner", () -> m0.apply(sA, sA1), MINUS);
    requireRefused("minus/static-distinct", () -> m1.apply(sA, sB), MINUS);
    requireRefused("minus/static-pure", () -> m0.apply(sA, Addr.pure(0L)), MINUS);
    requireRefused("minus/pure-static", () -> m0.apply(Addr.pure(0L), sA), MINUS);
    requireRefused("rem/static-0", () -> r0.apply(sA, 5L), REM);
    requireRefused("rem/static-1", () -> r1.apply(sA, 5L), REM);
    requireRefused("rem/by-zero-0", () -> r0.apply(Addr.pure(7L), 0L), "by zero");
    requireRefused("rem/by-zero-1", () -> r1.apply(Addr.pure(7L), 0L), "by zero");
  }

  /** Adjacent established row: plusAddr# still emits, verifies, and adds. */
  private static void adjacentPlus(boolean integrated) throws Throwable {
    Primops.Emitter plus = integrated
        ? Primops.spec("plusAddr#").emitter()
        : FAMILY.emitters().get("plusAddr#");
    require(plus != null, "missing family emitter: plusAddr#");
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.AddrArithPlusProbe"),
        clb -> clb.withMethodBody("op",
            MethodTypeDesc.of(CD_ADDR, CD_ADDR, ConstantDescs.CD_long),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              plus.emit(cb, new int[] {0, 1}, new int[] {2});
              cb.aload(2);
              cb.areturn();
            }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: plusAddr#");
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle op = lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(Addr.class, Addr.class, long.class));
    Addr got = (Addr) op.invokeExact(Addr.pure(10L), 5L);
    require(got.asPureToken() == 15L, "adjacent plusAddr#: " + got.asPureToken());
    System.out.println("ok adjacent plusAddr#");
  }

  private static Admission.Verdict admit(
      String name, List<Rep> operands, List<Rep> results, int argumentCount) {
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    Ident a = new Ident("a", "id", "u", null, "value", "a", null, 0);
    Ident b = new Ident("b", "id", "u", null, "value", "b", null, 1);
    List<Binder> params = List.of(new Binder(a, List.of(operands.get(0)), false),
        new Binder(b, List.of(operands.get(1)), false));
    List<Arg> args = List.<Arg>of(new VarArg(a), new VarArg(b)).subList(0, argumentCount);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, results, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void registeredRow(
      String name, List<Rep> args, List<Rep> results, Rep poisonFirst) {
    // Positive admission first: on the parent this shows the admission
    // refusal text ("primop <name> is not supported"), the failing-first
    // red. The Spec shape check follows (post-wiring both pass).
    Admission.Verdict positive = admit(name, args, results, 2);
    require(positive.refusal() == null,
        "positive admission refused: " + name + ": " + positive.refusal());
    Primops.Spec spec = Primops.spec(name);
    require(spec.arity() == 2 && spec.results() == 1
        && spec.argReps().equals(args) && spec.resultReps().equals(results),
        "wrong registered shape: " + name);
    require(admit(name, args, results, 1).refusal() != null,
        "wrong arity admitted: " + name);
    require(admit(name, args, List.of(results.get(0), results.get(0)), 2).refusal() != null,
        "wrong result count admitted: " + name);
    require(admit(name, List.of(poisonFirst, args.get(1)), results, 2).refusal() != null,
        "wrong operand rep admitted: " + name);
    require(admit(name, args, List.of(Rep.DOUBLE), 2).refusal() != null,
        "wrong result rep admitted: " + name);
  }

  private static void registered() {
    // On the parent both rows refuse admission ("primop <name> is not
    // supported"), which is the failing-first red; the coordinator's
    // Spec+registration wiring turns these green.
    registeredRow(MINUS, List.of(Rep.ADDR, Rep.ADDR), List.of(Rep.INT), Rep.DOUBLE);
    registeredRow(REM, List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT), Rep.DOUBLE);
    System.out.println("ok 2 registered Spec shapes + admission");
  }

  public static void main(String[] args) throws Throwable {
    boolean integrated;
    if (args.length == 0) {
      integrated = false;
    } else if (args.length == 1 && args[0].equals("--registered")) {
      integrated = true;
    } else {
      System.err.println("usage: AddrArithCheck [--registered]");
      System.exit(2);
      return;
    }
    if (integrated) {
      registered();
    }
    Primops.Emitter minus = integrated
        ? Primops.spec(MINUS).emitter()
        : FAMILY.emitters().get(MINUS);
    Primops.Emitter rem = integrated
        ? Primops.spec(REM).emitter()
        : FAMILY.emitters().get(REM);
    MethodHandle minusPlain = emitMinus("0", minus, 0);
    MethodHandle minusPadded = emitMinus("1", minus, 1);
    MethodHandle remPlain = emitRem("0", rem, 0);
    MethodHandle remPadded = emitRem("1", rem, 1);
    MinusOp m0 = minusOf(minusPlain, minusPadded, 0);
    MinusOp m1 = minusOf(minusPlain, minusPadded, 1);
    RemOp r0 = remOf(remPlain, remPadded, 0);
    RemOp r1 = remOf(remPlain, remPadded, 1);
    pureLeg(m0, m1, r0, r1);
    nativeLeg(m0, m1, r0, r1);
    staticLeg(m0, m1, r0, r1);
    adjacentPlus(integrated);
    System.out.println("AddrArithCheck: PASS (" + minusCount + " minus cases, "
        + remCount + " rem cases, " + refusalCount + " refusals, 4 verified classes"
        + (integrated ? ", admission proven" : "") + ")");
  }
}
