// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AotWarmupMain;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

/**
 * Wave 34AZ gate: general {@code Integer ^ Integral} fast path
 * ({@link BigNatOps#integerPow} for {@code (Integer, Int#)} workers plus
 * {@link BigNatOps#integerPowInteger} for the lifted-exponent
 * {@code powImpl_$spowImpl2} behind the {@code 2 ^ (2 ^ (20 :: Int))}
 * sentinel).
 *
 * <p>Step-1 ground truth (verified on {@code aarch64-darwin-3} against the
 * freshly compiled {@code bignum-arith-show} {@code Main.jstg.json} and the
 * boot-archive {@code GHC.Internal.Real} class): the two runtime
 * {@code 2 ^ bits} sites (arith's {@code modulus} and show's
 * {@code rendered}) call {@code $w$spowImpl1(IS(2), bits#)} under an inlined
 * {@code bits < 0 -> Negative exponent} guard, and the sentinel calls
 * {@code powImpl_$spowImpl2(2, 2^20)}. The boot archive already routes
 * {@code $w$spowImpl1} through {@code integerPowInt} (entry block) and
 * {@code integerPowIntDirect} ({@code $jvmDirect}); this wave generalizes
 * the algorithm behind those entries to every base/exponent and adds the
 * lifted-exponent edge, so both kernel shapes compile to
 * {@code BigNatOps.integerPow*} with zero STG recursive frames.
 *
 * <ul>
 *   <li>Emission: synth {@code arith/show}-shaped workers (lifted-base
 *   loop calling {@code $w$spowImpl1}, lifted-base/lifted-exp loop calling
 *   {@code powImpl_$spowImpl2}) compile to methods invoking
 *   {@code ghcjvm/rts/BigNatOps.integerPow} (exact
 *   {@code (Fiber, Object, long)} descriptor) and
 *   {@code ...integerPowInteger} (exact
 *   {@code (Fiber, Object, Object)} descriptor) respectively; the old
 *   {@code $jvmDirect} target {@code integerPowIntDirect} is no longer
 *   emitted for these shapes (it delegates to {@code integerPow}, so
 *   boot-archive linkage is unchanged).</li>
 *   <li>Strictness: {@code (error "unreachable" :: Integer) ^ (0 :: Int)}
 *   is {@code IS(1)} on all three entries without forcing the base (a
 *   throwing thunk proves it); thunk operands with {@code exp != 0} and
 *   every negative exponent decline, so the exact Haskell
 *   {@code Negative exponent} error path runs unchanged.</li>
 *   <li>Differential: exhaustive vs {@link BigInteger#pow} across bases
 *   {@code -17..17}, {@code +-2^k} ({@code k = 1..100}), multi-limb bases
 *   and exponents {@code 0..64} plus {@code 65/100/1000/4096/8192} spots,
 *   including the 63/64-limb pure-limb/BigInteger crossover boundary and
 *   {@code 2 ^ (2 ^ 20)} (bit-exact, {@code 2^20 + 1} bits).</li>
 *   <li>Budgets: every new or touched hot method measures {@code < 325B}
 *   of JVM bytecode straight from the class bytes.</li>
 * </ul>
 *
 * <p>Standalone: {@code main} prints one deterministic summary line; any
 * failure throws. No timings, no network, no native toolchain.
 */
public final class Wave34AZIntegerPowSub2xCheck {
  private Wave34AZIntegerPowSub2xCheck() {}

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
      return rc.info != null && rc.info.tag == 3 ? mag.negate() : mag;
    }
    throw new IllegalArgumentException("not an Integer con: " + o);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** Unevaluated-thunk carrier: never run by a refusing helper. */
  static final class LazyIntThunk extends Code {
    final Info self;
    final Object payload;
    LazyIntThunk(Object payload) {
      this.self = Info.thunk(this, 0, "w34azLazy");
      this.payload = payload;
    }

    @Override
    public Info info(int label) {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = payload;
      return Abi.RETURN;
    }
  }

  /** Bottom carrier: forcing it fails the run, so DONE proves no forcing. */
  static final class ThrowThunk extends Code {
    final Info self;
    ThrowThunk() {
      this.self = Info.thunk(this, 0, "w34azThrow");
    }

    @Override
    public Info info(int label) {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("w34az: bottom thunk forced");
    }
  }

  public static void main(String[] args) throws Exception {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    emission();
    strictness();
    differential();
    budgets();
    loaderResolve();
    check(AotWarmupMain.trainBigNatOps(256) == 1, "warmup:train256-green");
    System.out.println("wave34az-integer-pow-sub2x " + passed + " passed, " + failed + " failed");
    if (failed != 0) {
      throw new AssertionError("wave34az failures: " + failures);
    }
  }

  // ------------------------------------------------- synth emission docs

  private static final List<Rep> INT1 = List.of(Rep.INT);
  private static final List<Rep> LIFTED1 = List.of(Rep.LIFTED);

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Real");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Real", "v", name,
        null, -1);
  }

  private static Ident extFunId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident bignumConId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Bignum.Integer");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Bignum.Integer", "d", name, null, -1);
  }

  private static String bignumConKey(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Bignum.Integer");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return Json.render(m);
  }

  private static Lit intL(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Binder lb(String name, int ord, Rep rep) {
    return new Binder(lid(name, ord), List.of(rep), false);
  }

  private static Map<String, Constructor> integerCons() {
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(bignumConKey("IS"),
        new Constructor(bignumConId("IS"), null, 1, 1, List.of(Rep.INT), null));
    cons.put(bignumConKey("IP"),
        new Constructor(bignumConId("IP"), null, 2, 1, List.of(Rep.UNLIFTED), null));
    cons.put(bignumConKey("IN"),
        new Constructor(bignumConId("IN"), null, 3, 1, List.of(Rep.UNLIFTED), null));
    return cons;
  }

  private static Ident powId(String powName) {
    return extFunId("ghc-internal", "GHC.Internal.Real", powName);
  }

  /**
   * Local stub of the {@code GHC.Internal.Real} pow worker the loop calls
   * (in-program definition, so no boot docs are needed): the entry block
   * still fires on the {@code $w$spowImpl1} shape exactly like the boot
   * archive, while the loop's call site exercises the {@code $jvmDirect}
   * edge. Bodies are dummies (bytes are scanned, never executed).
   */
  private static Bind powWorker(String powName, boolean liftedExp) {
    Ident fn = powId(powName);
    Binder baseB = new Binder(lid("pwbase", 101), LIFTED1, false);
    Binder expB = new Binder(lid("pwexp", 102), liftedExp ? LIFTED1 : INT1, false);
    return new Bind(new Binder(fn, LIFTED1, true),
        new Closure("reentrant", "none", List.of(), List.of(baseB, expB),
            new App(baseB.id(), List.of()), LIFTED1, false));
  }

  /**
   * Arith/show-shaped worker: a lifted countdown loop whose exit tail-calls
   * the local {@code $w$spowImpl1(base, exp)} (lifted base, word exp),
   * exactly like {@code bignum-arith-show}'s inlined {@code 2 ^ bits} sites.
   */
  private static Bind loopPowW() {
    Ident n = lid("n", 20);
    Ident base = lid("base", 21);
    Ident exp = lid("exp", 22);
    Ident loop = gid("loopPowW");
    Ident t = lid("t", 23);
    Ident n1 = lid("n1", 24);
    Expr step = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intL("1"))), INT1, null),
        new Binder(n1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(loop, List.of(new VarArg(n1), new VarArg(base), new VarArg(exp))))));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intL("0"))), INT1, null),
        new Binder(t, INT1, false), primAlt(),
        List.of(
            new Alt("lit", null, intL("1"), List.of(),
                new App(powId("$w$spowImpl1"),
                    List.of(new VarArg(base), new VarArg(exp)))),
            new Alt("default", null, null, List.of(), step)));
    return new Bind(new Binder(loop, LIFTED1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(base, LIFTED1, false),
                new Binder(exp, INT1, false)),
            body, LIFTED1, false));
  }

  /**
   * Sentinel-shaped worker: the same countdown loop, but the exit
   * tail-calls the lifted-exponent {@code powImpl_$spowImpl2(base, exp)}
   * (both lifted), like {@code 2 ^ (2 ^ (20 :: Int))}.
   */
  private static Bind loopPowL() {
    Ident n = lid("n", 30);
    Ident base = lid("base", 31);
    Ident exp = lid("exp", 32);
    Ident loop = gid("loopPowL");
    Ident t = lid("t", 33);
    Ident n1 = lid("n1", 34);
    Expr step = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intL("1"))), INT1, null),
        new Binder(n1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(loop, List.of(new VarArg(n1), new VarArg(base), new VarArg(exp))))));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intL("0"))), INT1, null),
        new Binder(t, INT1, false), primAlt(),
        List.of(
            new Alt("lit", null, intL("1"), List.of(),
                new App(powId("powImpl_$spowImpl2"),
                    List.of(new VarArg(base), new VarArg(exp)))),
            new Alt("default", null, null, List.of(), step)));
    return new Bind(new Binder(loop, LIFTED1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(base, LIFTED1, false),
                new Binder(exp, LIFTED1, false)),
            body, LIFTED1, false));
  }

  private static Doc powDoc(Bind worker, Bind loop, String powName) {
    Ident entry = gid("runPow");
    boolean liftedExp = powName.equals("powImpl_$spowImpl2");
    List<Binder> formals = liftedExp
        ? List.of(lb("base", 41, Rep.LIFTED), lb("exp", 42, Rep.LIFTED))
        : List.of(lb("base", 41, Rep.LIFTED), lb("exp", 42, Rep.INT));
    List<Arg> callArgs = List.of(new LitArg(intL("1")),
        new VarArg(lid("base", 41)), new VarArg(lid("exp", 42)));
    Bind run = new Bind(new Binder(entry, LIFTED1, true),
        new Closure("reentrant", "current", List.of(), formals,
            new App(loop.binder().id(), callArgs), LIFTED1, false));
    return new Doc("ghc-internal", "GHC.Internal.Real", List.of(),
        List.of(new BindGroup(true, List.of(worker, loop)),
            new BindGroup(false, List.of(run))),
        integerCons(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes) {
  }

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException("refused " + b.binder().id().name() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile());
  }

  /** Exact helper invocations ({@code owner.name:descriptor}) in the blob. */
  private static List<String> helperInvokes(byte[] bytes, String owner, String name) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      Optional<CodeModel> code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      for (CodeElement el : code.get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          out.add(m.methodName().stringValue() + " -> " + name + ":"
              + inv.method().type().stringValue());
        }
      }
    }
    return out;
  }

  private static void emission() throws Exception {
    Compiled powW =
        compileDoc(powDoc(powWorker("$w$spowImpl1", false), loopPowW(), "$w$spowImpl1"));
    List<String> wInvokes = helperInvokes(powW.bytes(), "ghcjvm/rts/BigNatOps", "integerPow");
    check(!wInvokes.isEmpty(), "emit:arith-show-invokes-integerPow");
    boolean wExact = wInvokes.stream().anyMatch(
        s -> s.contains("(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)Lghcjvm/rts/Con;"));
    check(wExact, "emit:arith-show-integerPow-descriptor");
    List<String> wEntry = helperInvokes(powW.bytes(), "ghcjvm/rts/BigNatOps", "integerPowInt");
    check(!wEntry.isEmpty(), "emit:arith-show-entryblock-intact");
    List<String> wOld = helperInvokes(powW.bytes(), "ghcjvm/rts/BigNatOps", "integerPowIntDirect");
    check(wOld.isEmpty(), "emit:arith-show-no-legacy-direct");

    Compiled powL = compileDoc(
        powDoc(powWorker("powImpl_$spowImpl2", true), loopPowL(), "powImpl_$spowImpl2"));
    List<String> lInvokes = helperInvokes(powL.bytes(), "ghcjvm/rts/BigNatOps", "integerPowInteger");
    check(!lInvokes.isEmpty(), "emit:sentinel-invokes-integerPowInteger");
    boolean lExact = lInvokes.stream().anyMatch(s -> s.contains(
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Lghcjvm/rts/Con;"));
    check(lExact, "emit:sentinel-integerPowInteger-descriptor");
    List<String> lWord = helperInvokes(powL.bytes(), "ghcjvm/rts/BigNatOps", "integerPow");
    check(lWord.isEmpty(), "emit:sentinel-no-word-helper");
  }

  private static void strictness() {
    Fiber f = freshFiber();
    // Non-strict zero exponent: a throwing base proves no forcing.
    Object boom = new Thunk(new ThrowThunk().self);
    Con one = BigNatOps.integerPow(f, boom, 0L);
    check(one instanceof Con.W1 w && w.w0 == 1L, "strict:direct-boom-0-is-1");
    check(BigNatOps.integerPowInt(f, boom, 0L, INFO_IS, INFO_IP, INFO_IN)
        && f.r[0] instanceof Con.W1 w0 && w0.w0 == 1L, "strict:eager-boom-0-is-1");
    Con oneL = BigNatOps.integerPowInteger(f, boom, conInteger(BigInteger.ZERO));
    check(oneL instanceof Con.W1 wL && wL.w0 == 1L, "strict:lifted-boom-0-is-1");
    // Unevaluated operands with nonzero exponents decline (STG forces).
    Object lazy = new Thunk(new LazyIntThunk(conInteger(BigInteger.TWO)).self);
    check(BigNatOps.integerPow(f, lazy, 10L) == null, "strict:direct-lazy-declines");
    check(!BigNatOps.integerPowInt(f, lazy, 10L, INFO_IS, INFO_IP, INFO_IN),
        "strict:eager-lazy-declines");
    check(BigNatOps.integerPowInteger(f, conInteger(BigInteger.TWO), lazy) == null,
        "strict:lifted-lazy-exp-declines");
    check(BigNatOps.integerPowInteger(f, lazy, conInteger(BigInteger.valueOf(10L))) == null,
        "strict:lifted-lazy-base-declines");
    // Negative exponents decline everywhere (Haskell Negative exponent path).
    Object two = conInteger(BigInteger.TWO);
    check(BigNatOps.integerPow(f, two, -1L) == null, "strict:direct-neg-declines");
    check(!BigNatOps.integerPowInt(f, two, -1L, INFO_IS, INFO_IP, INFO_IN),
        "strict:eager-neg-declines");
    check(BigNatOps.integerPowInteger(f, two, conInteger(BigInteger.ONE.negate())) == null,
        "strict:lifted-neg-declines");
    check(BigNatOps.integerPowInteger(f, two, conInteger(BigInteger.ONE.negate().shiftLeft(70)))
        == null, "strict:lifted-bigneg-declines");
    // Absurd exponents decline rather than hanging (STG parity).
    check(BigNatOps.integerPowInteger(f, two, conInteger(BigInteger.ONE.shiftLeft(40))) == null,
        "strict:lifted-huge-declines");
    // Exponent one answers the forced base itself (identity, no copy).
    Object big = conInteger(BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)));
    check(BigNatOps.integerPow(f, big, 1L) == big, "strict:direct-one-identity");
    check(BigNatOps.integerPowInt(f, big, 1L, INFO_IS, INFO_IP, INFO_IN) && f.r[0] == big,
        "strict:eager-one-identity");
  }

  private static void checkPowCase(Fiber f, BigInteger base, long exp, String tag) {
    BigInteger want = base.pow((int) exp);
    Object cb = conInteger(base);
    boolean okE = BigNatOps.integerPowInt(f, cb, exp, INFO_IS, INFO_IP, INFO_IN);
    Con gotD = BigNatOps.integerPow(f, cb, exp);
    Con gotL = BigNatOps.integerPowInteger(f, cb, conInteger(BigInteger.valueOf(exp)));
    check(okE && f.r[0] instanceof Con gotE && decodeInteger(gotE).equals(want),
        "diff:eager-" + tag + "-base=" + base + "-exp=" + exp);
    check(gotD != null && decodeInteger(gotD).equals(want),
        "diff:direct-" + tag + "-base=" + base + "-exp=" + exp);
    check(gotL != null && decodeInteger(gotL).equals(want),
        "diff:lifted-" + tag + "-base=" + base + "-exp=" + exp);
  }

  private static void differential() {
    Fiber f = freshFiber();
    List<BigInteger> bases = new ArrayList<>();
    for (long v = -17; v <= 17; v++) {
      bases.add(BigInteger.valueOf(v));
    }
    for (int k = 1; k <= 100; k++) {
      bases.add(BigInteger.TWO.pow(k));
      bases.add(BigInteger.TWO.pow(k).negate());
    }
    bases.add(BigInteger.ONE.shiftLeft(127));
    bases.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    bases.add(BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159)));
    bases.add(BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(123456789L)));
    bases.add(BigInteger.TEN.pow(50));
    bases.add(BigInteger.TEN.pow(50).negate());
    bases.add(BigInteger.valueOf(Long.MIN_VALUE));
    bases.add(BigInteger.valueOf(Long.MAX_VALUE));
    long[] smallExps = new long[65];
    for (int e = 0; e <= 64; e++) {
      smallExps[e] = e;
    }
    long[] spots = {65L, 100L, 1000L, 4096L, 8192L};
    int cases = 0;
    for (BigInteger base : bases) {
      for (long exp : smallExps) {
        checkPowCase(f, base, exp, "small");
        cases++;
      }
      for (long exp : spots) {
        checkPowCase(f, base, exp, "spot");
        cases++;
      }
    }
    // 63/64-limb pure-limb/BigInteger crossover boundary, both sides.
    checkPowCase(f, BigInteger.ONE.shiftLeft(63), 63L, "x63");
    checkPowCase(f, BigInteger.ONE.shiftLeft(63), 64L, "x64");
    checkPowCase(f, BigInteger.valueOf(3L), 2016L, "x63b");
    checkPowCase(f, BigInteger.valueOf(3L), 2017L, "x64b");
    cases += 4;
    // Sentinel magnitude: 2 ^ (2 ^ 20), bit-exact at 2^20 + 1 bits.
    Con sentinel = BigNatOps.integerPowInteger(f, conInteger(BigInteger.TWO),
        conInteger(BigInteger.valueOf(1 << 20)));
    check(sentinel != null && decodeInteger(sentinel).equals(BigInteger.TWO.pow(1 << 20)),
        "diff:sentinel-value");
    check(sentinel != null && decodeInteger(sentinel).bitLength() == (1 << 20) + 1,
        "diff:sentinel-bitlength");
    System.out.println("wave34az differential cases: " + cases + " bases x exps (x3 entries)");
  }

  private static int codeSize(Class<?> cls, String method) throws Exception {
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
          d.readUnsignedShort();
          d.readUnsignedShort();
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
    d.skipBytes(d.readUnsignedShort() * 2);
    int fields = d.readUnsignedShort();
    for (int f = 0; f < fields; f++) {
      d.skipBytes(6);
      int attrs = d.readUnsignedShort();
      for (int a = 0; a < attrs; a++) {
        d.skipBytes(2);
        d.skipBytes(d.readInt());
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
          d.skipBytes(4);
          int codeLen = d.readInt();
          System.out.println("wave34az size:" + method + "=" + codeLen + "B");
          return codeLen;
        }
        d.skipBytes(len);
      }
    }
    throw new IllegalStateException("no method " + method);
  }

  private static void budgets() throws Exception {
    String[] hot = {"integerPow", "integerPowInteger", "integerPowInt", "integerPowIntDirect",
        "powResult", "powShiftBuild", "powGeneral", "powBinaryExp", "singleBitShift",
        "magBitLength", "trimLimbs"};
    for (String m : hot) {
      check(codeSize(BigNatOps.class, m) < 325, "size:" + m);
    }
  }

  private static void loaderResolve() throws Exception {
    BigNatOps.class.getMethod("integerPow", Fiber.class, Object.class, long.class);
    check(true, "loader-resolve-integerPow");
    BigNatOps.class.getMethod("integerPowInteger", Fiber.class, Object.class, Object.class);
    check(true, "loader-resolve-integerPowInteger");
    BigNatOps.class.getMethod("integerPowIntDirect", Fiber.class, Object.class, long.class);
    check(true, "loader-resolve-integerPowIntDirect");
  }
}
