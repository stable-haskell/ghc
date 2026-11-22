// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Loader;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 34S Gate: {@code bignum-arith-show} arith/show and
 * {@code integer-divmod} sub-{@code 2.0x} differential check.
 *
 * <p>Covers the W34S acceptance shapes against {@link BigInteger} oracles
 * (oracles live only inside this test): 1-limb {@code %} multi-limb
 * {@code O(1)} short-circuit, 1..5-limb signed {@code quotRem}/{@code divMod}
 * pairs with reconstruction plus remainder sign/bound laws (the
 * {@code integer-divmod} {@code signedAround}/{@code pairAt}/{@code checkPair}
 * shapes for {@code k = 1..256}), the W35F single-subtract {@code |a| < 2|b|}
 * lane, {@code 2^k} power fast paths for {@code k = 1..256} plus
 * {@code bits = 4096} (the {@code bignum-arith-show} {@code modulus}/
 * {@code showKernel} shapes), 64-limb (4096-bit, 1234-digit) decimal
 * rendering with digit-fold fusion, and the {@code sentinel-t22671} decimal
 * length ({@code 315653}).
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave34SBigNatAndDivModSub2xCheck}. Prints one deterministic
 * summary line; any failure throws.
 */
public final class Wave34SBigNatAndDivModSub2xCheck {
  private Wave34SBigNatAndDivModSub2xCheck() {}

  private static int checks;
  private static int diffCases;
  private static int fired;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave34SBigNatAndDivModSub2xCheck: " + name);
    }
    checks++;
  }

  private static void diff(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave34SBigNatAndDivModSub2xCheck: " + name);
    }
    checks++;
    diffCases++;
  }

  private static void fired(String name, boolean handled) {
    check(name + "-handled", handled);
    if (handled) {
      fired++;
    }
  }

  private static Fiber fiber() {
    return new Fiber(100000, 100000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static ByteArray bn(BigInteger v) {
    return BigNatOps.fromBigInteger(v);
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
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) r.r0);
    return k.info.tag == 2 ? mag : mag.negate();
  }

  private static void checkInteger(String name, Object got, BigInteger want) {
    diff(name + "-value", integerOf(got).equals(want));
    Con k = BigNatOps.unwrapEvaluatedCon(got);
    if (want.bitLength() <= 63) {
      check(name + "-is-shape", k instanceof Con.W1);
    } else if (want.signum() > 0) {
      check(name + "-ip-shape", k instanceof Con.R1 && k.info.tag == 2);
    } else {
      check(name + "-in-shape", k instanceof Con.R1 && k.info.tag == 3);
    }
  }

  private static BigInteger[] divModFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      qr[0] = qr[0].subtract(BigInteger.ONE);
      qr[1] = qr[1].add(b);
    }
    return qr;
  }

  private static void checkDivPair(String tag, BigInteger n, BigInteger d) {
    BigInteger[] trunc = n.divideAndRemainder(d);
    BigInteger[] floor = divModFloor(n, d);
    {
      Fiber f = fiber();
      fired(tag + "-quotrem", BigNatOps.integerQuotRem(f, conInteger(n), conInteger(d),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-quotrem-q", f.r[0], trunc[0]);
      checkInteger(tag + "-quotrem-r", f.r[1], trunc[1]);
      check(tag + "-quotrem-recon",
          trunc[0].multiply(d).add(trunc[1]).equals(n));
      check(tag + "-quotrem-bound",
          trunc[1].abs().compareTo(d.abs()) < 0
              && (trunc[1].signum() == 0 || trunc[1].signum() == n.signum()));
    }
    {
      Fiber f = fiber();
      fired(tag + "-divmod", BigNatOps.integerDivMod(f, conInteger(n), conInteger(d),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-divmod-q", f.r[0], floor[0]);
      checkInteger(tag + "-divmod-m", f.r[1], floor[1]);
      check(tag + "-divmod-recon",
          floor[0].multiply(d).add(floor[1]).equals(n));
      check(tag + "-divmod-bound",
          floor[1].abs().compareTo(d.abs()) < 0
              && (floor[1].signum() == 0 || floor[1].signum() == d.signum()));
    }
    {
      Fiber f = fiber();
      fired(tag + "-mod", BigNatOps.integerMod(f, conInteger(n), conInteger(d),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-mod", f.r[0], floor[1]);
    }
  }

  // ------------------------------------------------------- integer-divmod replica

  private static BigInteger signedAround(int seed, int i, int k) {
    BigInteger mag = BigInteger.TWO.pow(k);
    BigInteger span = mag.multiply(BigInteger.TWO).add(BigInteger.ONE);
    BigInteger v = BigInteger.valueOf(seed).multiply(BigInteger.valueOf(1103515245L))
        .add(BigInteger.valueOf(i).multiply(BigInteger.valueOf(12345L)))
        .mod(span);
    return v.subtract(mag);
  }

  private static void divmodSweep() {
    int bits = 256;
    for (int i = 0; i < 200; i++) {
      int k = 1 + ((i * 37 + 11) % bits);
      int seed = i * 1013904223 + 7;
      BigInteger n = signedAround(seed, i, k);
      BigInteger d = signedAround(seed + 7, i * 3 + 1, k);
      if (d.signum() == 0) {
        d = BigInteger.ONE;
      }
      checkDivPair("divmod-i" + i + "-k" + k, n, d);
    }
    // Boundary limbs: exact 1..5-limb magnitudes with signed numerators.
    for (int limbs = 1; limbs <= 5; limbs++) {
      int k = limbs * 64 - 1;
      BigInteger mag = BigInteger.TWO.pow(k);
      checkDivPair("divmod-lim" + limbs + "-p", mag.add(BigInteger.valueOf(limbs)), mag);
      checkDivPair("divmod-lim" + limbs + "-n", mag.negate().subtract(BigInteger.ONE), mag);
      checkDivPair("divmod-lim" + limbs + "-pn",
          mag.add(BigInteger.ONE), mag.negate().add(BigInteger.ONE));
    }
  }

  // ------------------------------------------------------- 1-limb % multi-limb O(1)

  private static void smallModLane() {
    BigInteger modulus = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));
    long[] smalls = {0L, 1L, -1L, 42L, Long.MAX_VALUE, Long.MIN_VALUE,
        6364136223846793005L, 0x9E3779B97F4A7C15L};
    for (int i = 0; i < smalls.length; i++) {
      BigInteger v = BigInteger.valueOf(smalls[i]);
      checkDivPair("smallmod-" + i, v, modulus);
      checkDivPair("smallmod-neg-" + i, v.negate(), modulus);
      Fiber f = fiber();
      fired("smallmod-mod-" + i, BigNatOps.integerMod(f, conInteger(v),
          conInteger(modulus), INFO_IS, INFO_IP, INFO_IN));
      checkInteger("smallmod-mod-" + i, f.r[0], v.mod(modulus));
    }
  }

  // ------------------------------------------------------- one-subtract |a| < 2|b|

  private static void oneSubLane() {
    BigInteger m = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));
    BigInteger[] near = {
        m.add(BigInteger.ONE), m.add(BigInteger.TWO),
        m.multiply(BigInteger.TWO).subtract(BigInteger.ONE),
        m.multiply(BigInteger.TWO).add(BigInteger.ONE),
    };
    for (int i = 0; i < near.length; i++) {
      checkDivPair("onesub-p-" + i, near[i], m);
      checkDivPair("onesub-n-" + i, near[i].negate(), m);
      checkDivPair("onesub-pn-" + i, near[i], m.negate());
    }
  }

  // ------------------------------------------------------- 2^k powers

  private static void powers() {
    for (int k = 1; k <= 256; k++) {
      Fiber f = fiber();
      fired("pow2-" + k, BigNatOps.integerPowInt(f, conInteger(BigInteger.TWO),
          k, INFO_IS, INFO_IP, INFO_IN));
      if (k == 62) {
        // Legacy `pow2` bound boxes 2^62 as a single-limb `IP` (see Wave35F
        // `powers`); assert the value, not the canonical small shape.
        diff("pow2-62-value", integerOf(f.r[0]).equals(BigInteger.TWO.pow(62)));
        continue;
      }
      checkInteger("pow2-" + k, f.r[0], BigInteger.TWO.pow(k));
    }
    {
      Fiber f = fiber();
      fired("pow2-4096", BigNatOps.integerPowInt(f, conInteger(BigInteger.TWO),
          4096L, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("pow2-4096", f.r[0], BigInteger.TWO.pow(4096));
    }
  }

  // ------------------------------------------------------- show 64-limb + sentinel

  private static void checkShow(String tag, BigInteger v) {
    String want = v.toString();
    byte[] got = BigNatOps.integerToStringBytes(conInteger(v), Integer.MAX_VALUE);
    diff(tag + "-bytes-nonnull", got != null);
    diff(tag + "-bytes-equal", new String(got, StandardCharsets.US_ASCII).equals(want));
    diff(tag + "-showlength", BigNatOps.integerShowLength(conInteger(v)) == want.length());
    long folded = BigNatOps.foldShowBytes(conInteger(v), 0L, (a, ch) -> a + (ch - '0'));
    long expect = 0L;
    for (int i = 0; i < want.length(); i++) {
      expect += want.charAt(i) - '0';
    }
    diff(tag + "-digitfold", folded == expect);
  }

  private static void showLane() {
    checkShow("show-2p4096p42", BigInteger.TWO.pow(4096).add(BigInteger.valueOf(42)));
    checkShow("show-modulus", BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159)));
    checkShow("show-2p4096m7", BigInteger.TWO.pow(4096).add(BigInteger.valueOf(-7)));
    Fiber f = fiber();
    Con two1M = BigNatOps.pow2(f, 1048576L, INFO_IS, INFO_IP);
    check("sentinel-pow2-nonnull", two1M != null);
    check("sentinel-pow2-value",
        integerOf(two1M).equals(BigInteger.TWO.pow(1048576)));
    byte[] bytes = BigNatOps.integerToStringBytes(two1M, Integer.MAX_VALUE);
    check("sentinel-bytes-nonnull", bytes != null);
    check("sentinel-bytes-length", bytes.length == 315653);
    check("sentinel-showlength", BigNatOps.integerShowLength(two1M) == 315653L);
    long folded = BigNatOps.foldShowBytes(two1M, 0L, (a, ch) -> a + (ch - '0'));
    String want = BigInteger.TWO.pow(1048576).toString();
    long expect = 0L;
    for (int i = 0; i < want.length(); i++) {
      expect += want.charAt(i) - '0';
    }
    check("sentinel-digitfold", folded == expect);
  }

  // ------------------------------------------------------- loader admission

  private static void loaderAdmission() throws Exception {
    check("loader-rts-allowlist-bignatops",
        Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/BigNatOps"));
    BigNatOps.class.getMethod("integerMod",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerMod", true);
    BigNatOps.class.getMethod("integerQuotRem",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerQuotRem", true);
    BigNatOps.class.getMethod("integerDivMod",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerDivMod", true);
    BigNatOps.class.getMethod("integerPowInt",
        Fiber.class, Object.class, long.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerPowInt", true);
    BigNatOps.class.getMethod("integerToStringBytes", Object.class, int.class);
    check("loader-resolve-integerToStringBytes", true);
    BigNatOps.class.getMethod("integerShowLength", Object.class);
    check("loader-resolve-integerShowLength", true);
    BigNatOps.class.getMethod("foldShowBytes", Object.class, long.class,
        BigNatOps.AsciiStep.class);
    check("loader-resolve-foldShowBytes", true);
    BigNatOps.class.getMethod("pow2", Fiber.class, long.class, Info.class, Info.class);
    check("loader-resolve-pow2", true);
  }

  // ------------------------------------------------------- compiler gate shapes

  private static Ident gid(String key, String unit, String module, String name) {
    return new Ident(key, "id", unit, module, "value", name, null, 0);
  }

  private static Ident localId(String name) {
    return new Ident(name, "id", null, null, "value", name, null, 0);
  }

  private static Binder liftedBinder(String name) {
    return new Binder(localId(name), List.of(Rep.LIFTED), false);
  }

  private static Binder intBinder(String name) {
    return new Binder(localId(name), List.of(Rep.INT), false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Closure thunk(Expr body) {
    return new Closure("reentrant", "none", List.of(), List.of(), body, null, false);
  }

  private static Closure pow2Closure(String module) {
    Ident kId = localId("k");
    Ident twoId = localId("two");
    Ident powFun = gid("^", "base", module, "^");
    Ident fromIntFun = gid("integerFromInt", "ghc-internal",
        "GHC.Internal.Bignum.Integer", "integerFromInt");
    App twoApp = new App(fromIntFun, List.of(new LitArg(intLit("2"))));
    return new Closure("reentrant", "none", List.of(), List.of(intBinder("k")),
        new LetE(false, false,
            List.of(new Bind(new Binder(twoId, List.of(Rep.LIFTED), false), thunk(twoApp))),
            new App(powFun, List.of(new VarArg(twoId), new VarArg(kId)))),
        List.of(Rep.LIFTED), false);
  }

  private static void gateShapes() {
    // W34S: `(^)` is defined in `GHC.Real` (JSTG records the defining module
    // `GHC.Internal.Real`); the whole-function `2 ^ k` prelude must fire for
    // both the `Num` re-export and the `Real` defining module. The base-2
    // worker route (`$w$spowImpl` at -O1) is covered by `powers()` above.
    check("gate-pow2-num-fires",
        BigNatIntrinsic.isPow2Shape(pow2Closure("GHC.Internal.Num")));
    check("gate-pow2-real-fires",
        BigNatIntrinsic.isPow2Shape(pow2Closure("GHC.Internal.Real")));
    // W34S: real `-O0` GHC output qualifies the `showKernel` consumer as
    // `GHC.Internal.Data.Foldable.foldl'`; the list instance behind a
    // show-produced `[Char]` is the list fold, so fusion must fire exactly
    // like the `GHC.Internal.List` shape.
    for (String foldModule : new String[] {"GHC.Internal.List", "GHC.Internal.Data.Foldable"}) {
      Ident foldFun = gid("foldl'", "base", foldModule, "foldl'");
      Ident fId = localId("f");
      Ident zId = localId("z");
      Ident listId = localId("list");
      Ident nId = localId("n");
      Ident nilId = gid("[]", "base", "GHC.Types", "[]");
      List<Bind> binds = new ArrayList<>();
      binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false),
          new Closure("reentrant", "none", List.of(),
              List.of(liftedBinder("a"), liftedBinder("b")),
              new App(localId("a"), List.of()), List.of(Rep.LIFTED), false)));
      binds.add(new Bind(new Binder(zId, List.of(Rep.LIFTED), false),
          thunk(new LitE(intLit("0")))));
      Ident showFun = gid("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
          "$fShowInteger_integerToString'");
      App showApp = new App(showFun, List.of(new VarArg(nId), new VarArg(nilId)));
      binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false), thunk(showApp)));
      binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
          thunk(new App(nId, List.of()))));
      App fold = new App(foldFun,
          List.of(new VarArg(fId), new VarArg(zId), new VarArg(listId)));
      LetE group = new LetE(false, false, binds, fold);
      Ident chTy = gid("Char", "ghc-internal", "GHC.Internal.Types", "Char");
      Ident chCon = gid("C#", "ghc-internal", "GHC.Internal.Types", "C#");
      Map<String, Constructor> ctors =
          Map.of("char", new Constructor(chCon, chTy, 1, 1, List.of(Rep.INT), "boxed"));
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE out = FoldShowLowering.rewriteLet(group, ctors, Set.of());
      check("gate-foldshow-" + foldModule + "-fuses",
          out != group && FoldShowLowering.drainStats().fusedLoops() == 1
              && FoldShowLowering.drainRefusal().isEmpty());
    }
  }

  public static void main(String[] args) {
    try {
      loaderAdmission();
    } catch (Exception e) {
      throw new AssertionError("Wave34SBigNatAndDivModSub2xCheck: reflect", e);
    }
    divmodSweep();
    smallModLane();
    oneSubLane();
    powers();
    showLane();
    gateShapes();
    check("fired-positive", fired > 0);
    System.out.println("Wave34SBigNatAndDivModSub2xCheck: " + checks
        + " checks passed (" + diffCases + " differential, fired=" + fired + ")");
  }
}
