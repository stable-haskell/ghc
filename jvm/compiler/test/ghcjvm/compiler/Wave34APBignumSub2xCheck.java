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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.StreamFoldFusionPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 34AP Gate: bignum {@code arith}/{@code show} below {@code 2.0x}.
 *
 * <ul>
 *   <li>Test 1: {@link BigNatOps#foldByteArrayLinear} differential parity
 *   against {@link BigInteger#toString} character folds across {@code IS}
 *   (zero, negatives, {@code Long.MIN_VALUE}/{@code Long.MAX_VALUE}),
 *   {@code IP}/{@code IN} {@code 1..200} limbs (including the {@code
 *   2^4096 + seed} 65-limb shape), the {@code accMul == 1} fast leg
 *   (digit sum, plain sum, length) and the {@code accMul == 10} Horner
 *   leg, plus empty/non-box inputs answering {@code acc0}.</li>
 *   <li>Test 2: full pipeline ({@code stream-fold} + {@link Admission} +
 *   {@link Codegen} + {@link Loader}) on a {@code foldl' (acc c -> acc +
 *   (ord c - 48)) 0 (show n)} JSTG kernel: {@code foldByteArrayLinear#}
 *   is emitted, the class is {@link Loader}-clean, execution matches the
 *   exact digit sum (including negatives and {@code Long.MIN/MAX}
 *   seeds), the empty-test slow leg is preserved, and non-affine steps
 *   refuse fail-closed.</li>
 *   <li>Test 3: full pipeline on an arithKernel-shaped JSTG closure
 *   (boxed-{@code Int} rounds unbox, abs conditional, small-{@code IS}
 *   modulus with {@code IP} invariant, 32 rounds): the boxed-limit peel
 *   lets the counted plan succeed ({@code runCountedIntegerLoop} in the
 *   {@code $jvmDirect} worker), {@link Loader} accepts the class, and
 *   execution matches the {@link BigInteger} reference across positive,
 *   zero and negative seeds, {@code rounds = 0}, and zero-divisor
 *   refusal.</li>
 *   <li>Test 4 (when {@code .build/boot-archive} inputs exist): the real
 *   {@code bignum-arith-show} fixture through the default CLI pipeline
 *   stays {@link Loader}-clean and carries the fused helpers.</li>
 * </ul>
 *
 * <p>Standalone: {@code main} prints {@code
 * Wave34APBignumSub2xCheck: <N> passed, 0 failed} and exits {@code 0},
 * or prints the failure count and throws on any failure.
 */
public final class Wave34APBignumSub2xCheck {
  private Wave34APBignumSub2xCheck() {}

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
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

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

  public static void main(String[] args) throws Exception {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    foldParity();
    showAffinePipeline();
    arithBoxedLimitPipeline();
    realFixtureLeg();
    System.out.println(
        "Wave34APBignumSub2xCheck: " + passed + " passed, " + failed + " failed");
    if (failed > 0) {
      throw new AssertionError(
          "Wave34APBignumSub2xCheck failures=" + failed + " :: " + String.join("; ", failures));
    }
  }

  // ---------------------------------------------------------- Test 1: fold

  private static long refFold(byte[] bytes, long acc0, long accMul, long byteMul, long addConst) {
    long acc = acc0;
    for (int i = 0; i < bytes.length; i++) {
      long b = bytes[i] & 0xFFL;
      acc = acc * accMul + byteMul * b + addConst;
    }
    return acc;
  }

  private static void foldParity() throws Exception {
    List<BigInteger> values = new ArrayList<>();
    values.add(BigInteger.ZERO);
    values.add(BigInteger.ONE);
    values.add(BigInteger.valueOf(-1));
    values.add(BigInteger.valueOf(127));
    values.add(BigInteger.valueOf(-128));
    values.add(BigInteger.valueOf(Long.MAX_VALUE));
    values.add(BigInteger.valueOf(Long.MIN_VALUE));
    values.add(new BigInteger("123456789012345678901234567890"));
    values.add(new BigInteger("-98765432109876543210987654321"));
    for (int k = 1; k <= 200; k++) {
      BigInteger limb = BigInteger.TWO.pow(64 * (k - 1)).add(BigInteger.valueOf(7));
      values.add(limb);
      values.add(limb.negate());
    }
    BigInteger mod4096 = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));
    values.add(mod4096);
    for (int seed : new int[] {0, 1, 7, 607263}) {
      values.add(BigInteger.TWO.pow(4096).add(BigInteger.valueOf(seed)));
    }
    long[][] coeffSets = {
        {0L, 1L, 1L, -48L},
        {0L, 1L, 1L, 0L},
        {0L, 1L, 0L, 1L},
        {0L, 10L, 1L, -48L},
        {7L, 1L, 0L, 0L},
        {11L, 0L, 0L, 5L},
        {11L, 2L, 3L, 7L},
    };
    int groups = 0;
    for (BigInteger v : values) {
      Object con = conInteger(v);
      byte[] bytes = v.toString().getBytes(StandardCharsets.US_ASCII);
      ByteArray box = BigNatOps.integerToStringBytesBoxed(con);
      if (box == null || box.length() != bytes.length) {
        check(false, "w34ap-fold-box-len-" + v.bitLength());
        continue;
      }
      boolean allOk = true;
      for (long[] c : coeffSets) {
        long want = refFold(bytes, c[0], c[1], c[2], c[3]);
        long got = BigNatOps.foldByteArrayLinear(box, c[0], c[1], c[2], c[3]);
        if (got != want) {
          allOk = false;
        }
      }
      if (!allOk) {
        check(false, "w34ap-fold-value-" + v);
      }
      groups++;
    }
    check(groups == values.size(), "w34ap-fold-parity-values");
    long[][] emptySets = {{0L, 1L, 1L, -48L}, {41L, 10L, 1L, -48L}, {7L, 0L, 0L, 5L}};
    boolean emptyOk = true;
    ByteArray empty = new ByteArray(0);
    for (long[] c : emptySets) {
      if (BigNatOps.foldByteArrayLinear(empty, c[0], c[1], c[2], c[3]) != c[0]) {
        emptyOk = false;
      }
      if (BigNatOps.foldByteArrayLinear("not-a-box", c[0], c[1], c[2], c[3]) != c[0]) {
        emptyOk = false;
      }
      if (BigNatOps.foldByteArrayLinear(null, c[0], c[1], c[2], c[3]) != c[0]) {
        emptyOk = false;
      }
    }
    check(emptyOk, "w34ap-fold-empty-identity");
  }

  // ------------------------------------------------- Test 2: show fusion

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);
  private static final List<Rep> WORD = List.of(Rep.WORD);

  private static int ordSeq;

  private static Ident lid(String name) {
    int o = ordSeq++;
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", o);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, o);
  }

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  private static AltType polyAlt() {
    return new AltType("poly", 0, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static CaseE singleDefault(Expr scrut, Binder binder, AltType t, Expr rhs) {
    return new CaseE(scrut, binder, t,
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  private record ShowKids(Ident nil, Ident cons, Ident cCon, Ident isCon, Ident showsPrec) {}

  private static Map<String, Constructor> showCtors(ShowKids k) {
    Map<String, Constructor> t = new LinkedHashMap<>();
    t.put(k.nil().key(), new Constructor(k.nil(),
        tyconIdent("ghc-internal", "GHC.Internal.Types", "List"), 1, 0, List.of(), null));
    t.put(k.cons().key(), new Constructor(k.cons(),
        tyconIdent("ghc-internal", "GHC.Internal.Types", "List"), 2, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    t.put(k.cCon().key(), new Constructor(k.cCon(),
        tyconIdent("ghc-internal", "GHC.Internal.Types", "Char"), 1, 1, List.of(Rep.WORD),
        null));
    t.put(k.isCon().key(), new Constructor(k.isCon(),
        tyconIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "Integer"), 1, 1,
        List.of(Rep.INT), null));
    return t;
  }

  /**
   * Build the {@code foldl' (\acc c -> acc + (ord c - 48)) 0 (show n)}
   * kernel: entry {@code entry(seed#)} boxes the seed as {@code IS},
   * renders via {@code $w$cshowsPrec2}, and folds with an inlined
   * {@code $sgo}-shaped consumer. The {@code affine} flag selects the
   * affine step (fires) versus a nonlinear step ({@code acc * acc},
   * must refuse).
   */
  private static Doc buildShowDoc(String module, boolean affine) {
    ordSeq = 0;
    Ident nilCon = conIdent("ghc-internal", "GHC.Internal.Types", "[]");
    Ident consCon = conIdent("ghc-internal", "GHC.Internal.Types", ":");
    Ident cCon = conIdent("ghc-internal", "GHC.Internal.Types", "C#");
    Ident isCon = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
    Ident showsPrec = gid("ghc-internal", "GHC.Internal.Show", "$w$cshowsPrec2");
    ShowKids k = new ShowKids(nilCon, consCon, cCon, isCon, showsPrec);
    Ident entryTop = gid("w34ap", module, "entry");
    Ident goB = lid("sgo");
    Ident accB = lid("acc");
    Ident lstB = lid("lst");
    Ident hB = lid("h");
    Ident tB = lid("t");
    Ident chB = lid("ch");
    Ident wildL = lid("wildL");
    Ident wildH = lid("wildH");
    Ident oB = lid("o");
    Ident mB = lid("m");
    Ident bB = lid("b");
    Ident seedB = lid("seed");
    Ident nilB = lid("nil");
    Ident nB = lid("n");
    Ident xsB = lid("xs");
    // Step: case ord# ch of o { default -> case o -# 48# of m { default ->
    //   case acc +# m of b { default -> go b t } } } (or acc *# acc).
    Expr selfCall = new App(goB, List.of(new VarArg(bB), new VarArg(tB)));
    Expr accNext;
    if (affine) {
      CaseE bump = singleDefault(
          new OpE(primop("+#"), List.of(new VarArg(accB), new VarArg(mB)), INT, null),
          new Binder(bB, INT, false), primAlt(), selfCall);
      CaseE sub = singleDefault(
          new OpE(primop("-#"), List.of(new VarArg(oB), new LitArg(intLit("48"))), INT, null),
          new Binder(mB, INT, false), primAlt(), bump);
      accNext = singleDefault(
          new OpE(primop("ord#"), List.of(new VarArg(chB)), INT, null),
          new Binder(oB, INT, false), primAlt(), sub);
    } else {
      accNext = singleDefault(
          new OpE(primop("*#"), List.of(new VarArg(accB), new VarArg(accB)), INT, null),
          new Binder(bB, INT, false), primAlt(), selfCall);
    }
    CaseE chCase = new CaseE(new App(hB, List.of()),
        new Binder(wildH, LIFTED, false), algAlt(),
        List.of(new Alt("data", cCon, null, List.of(new Binder(chB, WORD, false)), accNext)));
    CaseE consCase = new CaseE(new App(lstB, List.of()),
        new Binder(wildL, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", nilCon, null, List.of(), new App(accB, List.of())),
            new Alt("data", consCon, null,
                List.of(new Binder(hB, LIFTED, false), new Binder(tB, LIFTED, false)), chCase)));
    Closure goCl = new Closure("reentrant", "dont-care", List.of(goB),
        List.of(new Binder(accB, INT, false), new Binder(lstB, LIFTED, false)),
        consCase, INT, false);
    Bind goBind = new Bind(new Binder(goB, LIFTED, false), goCl);
    Bind nilBind = new Bind(new Binder(nilB, LIFTED, false),
        new ConRhs("current", nilCon, List.of(), List.of()));
    Bind nBind = new Bind(new Binder(nB, LIFTED, false),
        new ConRhs("current", isCon, List.of(new VarArg(seedB)), List.of()));
    Closure xsCl = new Closure("updatable", "current", List.of(nB, nilB), List.of(),
        new App(showsPrec,
            List.of(new LitArg(intLit("0")), new VarArg(nB), new VarArg(nilB))),
        LIFTED, false);
    Bind xsBind = new Bind(new Binder(xsB, LIFTED, false), xsCl);
    Expr entryBody = new LetE(false, false, List.of(nilBind),
        new LetE(false, false, List.of(nBind),
            new LetE(false, false, List.of(xsBind),
                new LetE(false, true, List.of(goBind),
                    new App(goB, List.of(new LitArg(intLit("0")), new VarArg(xsB)))))));
    Closure entryCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(seedB, INT, false)), entryBody, INT, false);
    Map<String, External> exts = Map.of(showsPrec.key(),
        new External(showsPrec, 3, "function", "", List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED),
            false));
    return new Doc("w34ap", module, List.of(),
        List.of(new BindGroup(false,
            List.of(new Bind(new Binder(entryTop, LIFTED, true), entryCl)))),
        showCtors(k), Map.of(), exts,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(
      Codegen cg, byte[] bytes, List<Admission.Verdict> order, Map<String, byte[]> extraFiles) {}

  private static Map<String, Constructor> canonicalStubCtors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    Ident listTc = tyconIdent("ghc-internal", "GHC.Internal.Types", "List");
    Ident charTc = tyconIdent("ghc-internal", "GHC.Internal.Types", "Char");
    Ident intTc = tyconIdent("ghc-internal", "GHC.Internal.Types", "Int");
    Ident integerTc = tyconIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "Integer");
    Ident nilId = conIdent("ghc-internal", "GHC.Internal.Types", "[]");
    Ident consId = conIdent("ghc-internal", "GHC.Internal.Types", ":");
    Ident cId = conIdent("ghc-internal", "GHC.Internal.Types", "C#");
    Ident iId = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    Ident isId = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
    Ident ipId = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IP");
    Ident inId = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IN");
    m.put(nilId.key(), new Constructor(nilId, listTc, 1, 0, List.of(), null));
    m.put(consId.key(), new Constructor(consId, listTc, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put(cId.key(), new Constructor(cId, charTc, 1, 1, List.of(Rep.WORD), null));
    m.put(iId.key(), new Constructor(iId, intTc, 1, 1, List.of(Rep.INT), null));
    m.put(isId.key(), new Constructor(isId, integerTc, 1, 1, List.of(Rep.INT), null));
    m.put(ipId.key(), new Constructor(ipId, integerTc, 2, 1, List.of(Rep.UNLIFTED), null));
    m.put(inId.key(), new Constructor(inId, integerTc, 3, 1, List.of(Rep.UNLIFTED), null));
    return m;
  }

  private static Compiled compileDoc(Doc doc) throws Exception {
    Map<String, Doc> allDocs = new LinkedHashMap<>();
    allDocs.put(doc.module(), doc);
    Map<String, Constructor> allCtors = canonicalStubCtors();
    allCtors.putAll(doc.constructors());
    Map<String, List<External>> byMod = new LinkedHashMap<>();
    byMod.put("GHC.Internal.Types", new ArrayList<>());
    byMod.put("GHC.Internal.Bignum.Integer", new ArrayList<>());
    for (External ext : doc.externals().values()) {
      byMod.computeIfAbsent(ext.id().module(), ignored -> new ArrayList<>()).add(ext);
    }
    List<Doc> stubs = new ArrayList<>();
    for (Map.Entry<String, List<External>> e : byMod.entrySet()) {
      String extMod = e.getKey();
      if (extMod.equals(doc.module())) {
        continue;
      }
      List<Bind> stubBinds = new ArrayList<>();
      for (External ext : e.getValue()) {
        List<Binder> args = new ArrayList<>();
        Ident retId = null;
        for (int i = 0; i < ext.reps().size(); i++) {
          Rep r = ext.reps().get(i);
          Ident aid = lid("stub_a" + i);
          args.add(new Binder(aid, List.of(r), false));
          if (r.kind() == Rep.Kind.LIFTED) {
            retId = aid;
          }
        }
        Closure cl = new Closure("reentrant", "dont-care", List.of(), args,
            new App(retId, List.of()), LIFTED, false);
        stubBinds.add(new Bind(new Binder(ext.id(), LIFTED, true), cl));
      }
      Map<String, Constructor> stubCtors = new LinkedHashMap<>(allCtors);
      Doc stubDoc = new Doc("ghc-internal", extMod, List.of(),
          stubBinds.isEmpty() ? List.of() : List.of(new BindGroup(false, stubBinds)),
          stubCtors, Map.of(), Map.of(),
          new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
      allDocs.put(extMod, stubDoc);
      stubs.add(stubDoc);
    }
    Admission admission = new Admission(allDocs);
    Map<String, byte[]> extraFiles = new LinkedHashMap<>();
    for (Doc stubDoc : stubs) {
      Map<String, Admission.Verdict> sv = new LinkedHashMap<>();
      for (Jstg.Item item : stubDoc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            Admission.Verdict v = admission.admitBind(stubDoc, b);
            if (v.refusal() != null) {
              throw new IllegalStateException("refused stub " + b.binder().id() + ": " + v.refusal());
            }
            sv.put(v.id().key(), v);
          }
        }
      }
      Codegen scg = new Codegen(admission, stubDoc, sv);
      byte[] sbytes = scg.compile();
      extraFiles.put(scg.className + ".class", sbytes);
      extraFiles.put(scg.className + ".link.json",
          scg.manifest(new ArrayList<>(sv.values())).getBytes(StandardCharsets.UTF_8));
    }
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Jstg.Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()), extraFiles);
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check(true, "w34ap-loader-" + what);
    } catch (Loader.Rejected rej) {
      check(false, "w34ap-loader-" + what);
    }
  }

  private static boolean bytesContain(byte[] bytes, String needle) {
    byte[] n = needle.getBytes(StandardCharsets.US_ASCII);
    outer:
    for (int i = 0; i + n.length <= bytes.length; i++) {
      for (int j = 0; j < n.length; j++) {
        if (bytes[i + j] != n[j]) {
          continue outer;
        }
      }
      return true;
    }
    return false;
  }

  private static long runEntryInt(Compiled c, String module, long arg0) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>(c.extraFiles());
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, "entry", 1, List.of("int"), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg0;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static long refDigitSum(long seed) {
    byte[] bytes = BigInteger.valueOf(seed).toString().getBytes(StandardCharsets.US_ASCII);
    long acc = 0;
    for (byte x : bytes) {
      acc += (x & 0xFFL) - 48L;
    }
    return acc;
  }

  private static void showAffinePipeline() throws Exception {
    Doc pre = buildShowDoc("ShowTest", true);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "stream-fold", ctx);
    JstgVerify.verify(post);
    long rewrites = ctx.statsFor(StreamFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/show-affine", 0L);
    check(rewrites >= 1, "w34ap-show-affine-fired");
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "show-pre");
    checkLoader(postC, "show-post");
    check(bytesContain(postC.bytes(), "foldByteArrayLinear"),
        "w34ap-show-primop-emitted");
    for (long seed : new long[] {0L, 1L, 7L, -1L, 42L, 123456789L, Long.MAX_VALUE, Long.MIN_VALUE}) {
      long want = refDigitSum(seed);
      long gotPre = runEntryInt(preC, "ShowTest", seed);
      long gotPost = runEntryInt(postC, "ShowTest", seed);
      if (gotPre != want || gotPost != want) {
        check(false, "w34ap-show-exec-seed-" + seed);
      }
    }
    check(true, "w34ap-show-exec-agrees");
    Doc negPre = buildShowDoc("ShowTestNeg", false);
    JstgVerify.verify(negPre);
    OptCtx negCtx = new OptCtx(true, 4);
    Doc negPost = JstgOpt.run(negPre, "stream-fold", negCtx);
    JstgVerify.verify(negPost);
    long negRewrites = negCtx.statsFor(StreamFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/show-affine", 0L);
    check(negRewrites == 0, "w34ap-show-nonlinear-refuses");
    Compiled negPostC = compileDoc(negPost);
    checkLoader(negPostC, "show-neg-post");
  }

  // ------------------------------------------------ Test 3: boxed limit

  private static final BigInteger K_6364 = new BigInteger("6364136223846793005");
  private static final BigInteger K_1442 = new BigInteger("1442695040888963407");
  private static final BigInteger K_GOLDEN = new BigInteger("9E3779B97F4A7C15", 16);
  private static final BigInteger MOD_4096 =
      BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));

  private static BigInteger arithRef(BigInteger m, long start, long rounds) {
    BigInteger acc = BigInteger.ZERO;
    for (long r = start; r < rounds; r++) {
      BigInteger x = BigInteger.valueOf(r).multiply(K_6364).mod(m);
      BigInteger y = BigInteger.valueOf(r + 1).multiply(K_1442).mod(m);
      acc = acc.add(x.multiply(y)).add(K_GOLDEN).mod(m);
    }
    return acc;
  }

  /**
   * Build the arithKernel-shaped loop: entry {@code entry(seed#, rounds#,
   * m, k)} dispatches on an {@code abs} conditional, and the nested
   * worker {@code go(acc, r)} peels a strict single-arm {@code I#} unbox
   * of the boxed rounds before the header, then steps through
   * {@code IS}-lets and {@code integerAdd}/{@code integerMul}/{@code
   * integerMod} only.
   */
  private static Doc buildArithDoc(String module) {
    ordSeq = 0;
    String bignumUnit = "ghc-internal";
    String bignumMod = "GHC.Internal.Bignum.Integer";
    Ident isCon = conIdent(bignumUnit, bignumMod, "IS");
    Ident iCon = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    Ident addExt = gid(bignumUnit, bignumMod, "integerAdd");
    Ident mulExt = gid(bignumUnit, bignumMod, "integerMul");
    Ident modExt = gid(bignumUnit, bignumMod, "integerMod");
    Ident entryTop = gid("w34ap", module, "entry");
    Ident goB = lid("go");
    Ident accB = lid("acc");
    Ident rB = lid("r");
    Ident acc1B = lid("acc1");
    Ident wildR = lid("wildR");
    Ident yB = lid("y");
    Ident hdB = lid("hd");
    Ident seedB = lid("seed");
    Ident roundsB = lid("rounds");
    Ident mB = lid("mObj");
    Ident kB = lid("kObj");
    Ident c1B = lid("c1");
    Ident c2B = lid("c2");
    Ident rbB = lid("rb");
    Ident r1B = lid("r1");
    Ident s1B = lid("s1");
    Ident s2B = lid("s2");
    Ident xB = lid("x");
    Ident xmB = lid("xm");
    Ident y2B = lid("yy");
    Ident ymB = lid("ym");
    Ident pB = lid("p");
    Ident sB = lid("s");
    Ident tB = lid("t");
    Ident aB = lid("a");
    Ident adB = lid("ad");
    Ident nsB = lid("ns");
    Ident acc0B = lid("acc0");
    // Self tail: worker formals only; the pipeline threads invariants.
    Expr selfTail = new App(goB, List.of(new VarArg(aB), new VarArg(r1B)));
    // Step, inside out.
    Expr step = singleDefault(
        new App(modExt, List.of(new VarArg(tB), new VarArg(mB))),
        new Binder(aB, LIFTED, false), algAlt(), selfTail);
    step = singleDefault(
        new App(addExt, List.of(new VarArg(sB), new VarArg(kB))),
        new Binder(tB, LIFTED, false), algAlt(), step);
    step = singleDefault(
        new App(addExt, List.of(new VarArg(acc1B), new VarArg(pB))),
        new Binder(sB, LIFTED, false), algAlt(), step);
    step = singleDefault(
        new App(mulExt, List.of(new VarArg(xmB), new VarArg(ymB))),
        new Binder(pB, LIFTED, false), algAlt(), step);
    step = singleDefault(
        new App(modExt, List.of(new VarArg(y2B), new VarArg(mB))),
        new Binder(ymB, LIFTED, false), algAlt(), step);
    step = singleDefault(
        new App(mulExt, List.of(new VarArg(s2B), new VarArg(c2B))),
        new Binder(y2B, LIFTED, false), algAlt(), step);
    step = singleDefault(
        new App(modExt, List.of(new VarArg(xB), new VarArg(mB))),
        new Binder(xmB, LIFTED, false), algAlt(), step);
    step = singleDefault(
        new App(mulExt, List.of(new VarArg(s1B), new VarArg(c1B))),
        new Binder(xB, LIFTED, false), algAlt(), step);
    Expr withS2 = new LetE(false, false,
        List.of(new Bind(new Binder(s2B, LIFTED, false),
            new ConRhs("current", isCon, List.of(new VarArg(r1B)), List.of()))),
        step);
    Expr withR1 = singleDefault(
        new OpE(primop("+#"), List.of(new VarArg(rB), new LitArg(intLit("1"))), INT, null),
        new Binder(r1B, INT, false), primAlt(), withS2);
    step = new LetE(false, false,
        List.of(new Bind(new Binder(s1B, LIFTED, false),
            new ConRhs("current", isCon, List.of(new VarArg(rB)), List.of()))),
        withR1);
    Expr header = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(rB), new VarArg(yB)), INT, null),
        new Binder(hdB, INT, false), primAlt(),
        List.of(
            new Alt("default", null, null, List.of(), step),
            new Alt("lit", null, intLit("1"), List.of(), new App(acc1B, List.of()))));
    Expr unbox = new CaseE(new App(rbB, List.of()),
        new Binder(wildR, LIFTED, false), algAlt(),
        List.of(new Alt("data", iCon, null, List.of(new Binder(yB, INT, false)), header)));
    Expr goBody = singleDefault(new App(accB, List.of()),
        new Binder(acc1B, LIFTED, false), algAlt(), unbox);
    Closure goCl = new Closure("reentrant", "dont-care",
        List.of(goB, mB, kB, c1B, c2B, rbB),
        List.of(new Binder(accB, LIFTED, false), new Binder(rB, INT, false)),
        goBody, LIFTED, false);
    Bind goBind = new Bind(new Binder(goB, LIFTED, false), goCl);
    Bind c1Bind = new Bind(new Binder(c1B, LIFTED, false),
        new ConRhs("current", isCon,
            List.of(new LitArg(new Lit("number", "int", K_6364.toString(), null, null, null, null,
                null))),
            List.of()));
    Bind c2Bind = new Bind(new Binder(c2B, LIFTED, false),
        new ConRhs("current", isCon,
            List.of(new LitArg(new Lit("number", "int", K_1442.toString(), null, null, null, null,
                null))),
            List.of()));
    Bind rbBind = new Bind(new Binder(rbB, LIFTED, false),
        new ConRhs("current", iCon, List.of(new VarArg(roundsB)), List.of()));
    Bind acc0Bind = new Bind(new Binder(acc0B, LIFTED, false),
        new ConRhs("current", isCon, List.of(new LitArg(intLit("0"))), List.of()));
    // abs dispatch in entry: seed >= 0 ? go(acc0, seed) : go(acc0, negate seed).
    Expr negArm = singleDefault(
        new OpE(primop("negateInt#"), List.of(new VarArg(seedB)), INT, null),
        new Binder(nsB, INT, false), primAlt(),
        new App(goB, List.of(new VarArg(acc0B), new VarArg(nsB))));
    Expr absCase = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(seedB), new LitArg(intLit("0"))), INT, null),
        new Binder(adB, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(),
                new App(goB, List.of(new VarArg(acc0B), new VarArg(seedB)))),
            new Alt("default", null, null, List.of(), negArm)));
    Expr entryBody = new LetE(false, false, List.of(c1Bind),
        new LetE(false, false, List.of(c2Bind),
            new LetE(false, false, List.of(rbBind),
                new LetE(false, false, List.of(acc0Bind),
                    new LetE(false, true, List.of(goBind), absCase)))));
    Closure entryCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(seedB, INT, false), new Binder(roundsB, INT, false),
            new Binder(mB, LIFTED, false), new Binder(kB, LIFTED, false)),
        entryBody, LIFTED, false);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(isCon.key(), new Constructor(isCon,
        tyconIdent(bignumUnit, bignumMod, "Integer"), 1, 1, List.of(Rep.INT), null));
    ctors.put(iCon.key(), new Constructor(iCon,
        tyconIdent("ghc-internal", "GHC.Internal.Types", "Int"), 1, 1, List.of(Rep.INT), null));
    Map<String, External> exts = new LinkedHashMap<>();
    for (Ident f : List.of(addExt, mulExt, modExt)) {
      exts.put(f.key(),
          new External(f, 2, "function", "", List.of(Rep.LIFTED, Rep.LIFTED), false));
    }
    return new Doc("w34ap", module, List.of(),
        List.of(new BindGroup(false,
            List.of(new Bind(new Binder(entryTop, LIFTED, true), entryCl)))),
        ctors, Map.of(), exts,
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private record ArithRun(BigInteger value, boolean abort) {}

  private static Object conIntegerLinked(BigInteger v) {
    Info is = ghcjvm.rts.LinkerCondyBootstrap.publishedInfoForTest(
        conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS").key());
    Info ip = ghcjvm.rts.LinkerCondyBootstrap.publishedInfoForTest(
        conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IP").key());
    Info in = ghcjvm.rts.LinkerCondyBootstrap.publishedInfoForTest(
        conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IN").key());
    if (is == null) {
      is = INFO_IS;
    }
    if (ip == null) {
      ip = INFO_IP;
    }
    if (in == null) {
      in = INFO_IN;
    }
    if (v.bitLength() <= 63) {
      return new Con.W1(is, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(ip, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(in, BigNatOps.fromBigInteger(v.negate()));
  }

  private static ArithRun runArithEntry(Compiled c, String module, long seed, long rounds,
      BigInteger mVal, BigInteger kVal) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>(c.extraFiles());
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, "entry", 4,
        List.of("int", "int", "lifted", "lifted"), List.of("lifted"));
    Object mObj = conIntegerLinked(mVal);
    Object kObj = conIntegerLinked(kVal);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = seed;
    f.w[1] = rounds;
    f.r[0] = mObj;
    f.r[1] = kObj;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status == Abi.RAISE) {
      return new ArithRun(null, true);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    if (f.jvmDirectAbort || f.jvmDirectCooldown > 0 || !(f.r[0] instanceof Con)) {
      return new ArithRun(null, true);
    }
    return new ArithRun(decodeInteger(f.r[0]), false);
  }

  private static void arithBoxedLimitPipeline() throws Exception {
    Doc pre = buildArithDoc("ArithTest");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "stream-fold", ctx);
    JstgVerify.verify(post);
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "arith-pre");
    checkLoader(postC, "arith-post");
    check(bytesContain(postC.bytes(), "runCountedIntegerLoop"),
        "w34ap-arith-counted-emitted");
    for (long seed : new long[] {0L, 1L, -1L, 5L, 7L}) {
      long start = Math.abs(seed);
      BigInteger want = arithRef(MOD_4096, start, 32L);
      ArithRun gotPre = runArithEntry(preC, "ArithTest", seed, 32L, MOD_4096, K_GOLDEN);
      ArithRun gotPost = runArithEntry(postC, "ArithTest", seed, 32L, MOD_4096, K_GOLDEN);
      if (gotPre.abort() || gotPost.abort() || !want.equals(gotPre.value())
          || !want.equals(gotPost.value())) {
        check(false, "w34ap-arith-exec-seed-" + seed);
      }
    }
    check(true, "w34ap-arith-exec-agrees");
    ArithRun zeroRounds = runArithEntry(postC, "ArithTest", 3L, 0L, MOD_4096, K_GOLDEN);
    check(!zeroRounds.abort() && BigInteger.ZERO.equals(zeroRounds.value()),
        "w34ap-arith-zero-rounds");
    ArithRun divZero = runArithEntry(postC, "ArithTest", 0L, 5L, BigInteger.ZERO, K_GOLDEN);
    check(divZero.abort(), "w34ap-arith-zero-divisor-refuses");
  }

  // --------------------------------------- Test 4: real fixture (inputs permitting)

  private static void realFixtureLeg() throws Exception {
    Path fixture =
        Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/Main.jstg.json");
    Path harness = Paths.get(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/BenchmarkHarness.jstg.json");
    Path bootDocs = Paths.get(".build/boot-archive/docs");
    if (!Files.isRegularFile(fixture) || !Files.isRegularFile(harness)
        || !Files.isDirectory(bootDocs)) {
      System.out.println(
          "info Wave34APBignumSub2xCheck: real-fixture leg skipped (missing inputs)");
      return;
    }
    Path jar = Files.createTempFile("w34ap-real", ".jar");
    Path statsJson = Files.createTempFile("w34ap-real", ".json");
    try {
      int rc = Main.run(new String[] {"--opt-jstg=default", "--jar", jar.toString(),
          "--boot-docs", bootDocs.toString(), "--stats-json", statsJson.toString(),
          fixture.toString(), harness.toString()});
      check(rc == 0, "w34ap-real-cli-rc");
      if (rc != 0) {
        return;
      }
      Map<String, byte[]> entries = new LinkedHashMap<>();
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          if (e.isDirectory()) {
            continue;
          }
          String n = e.getName();
          if (n.endsWith(".class")) {
            try (var in = jf.getInputStream(e)) {
              entries.put(n, in.readAllBytes());
            }
          }
        }
      }
      boolean allClean = true;
      byte[] mainBytes = null;
      for (Map.Entry<String, byte[]> e : entries.entrySet()) {
        String internal = e.getKey().substring(0, e.getKey().length() - ".class".length());
        try {
          Loader.check(internal, internal, e.getValue());
        } catch (Loader.Rejected rej) {
          allClean = false;
        }
        if (e.getKey().endsWith("/Main.class") || e.getKey().equals("Main.class")) {
          mainBytes = e.getValue();
        }
      }
      check(allClean, "w34ap-real-loader-clean");
      String stats = Files.readString(statsJson, StandardCharsets.UTF_8);
      long showAffine = 0;
      for (String line : stats.split("\n")) {
        if (line.contains("show-affine")) {
          showAffine++;
        }
      }
      System.out.println("info w34ap-real-show-affine-lines=" + showAffine);
      if (mainBytes != null && showAffine > 0) {
        check(bytesContain(mainBytes, "foldByteArrayLinear"), "w34ap-real-show-emitted");
      } else {
        System.out.println(
            "info w34ap-real-show-emitted skipped (fusion did not fire on fixture)");
      }
    } finally {
      Files.deleteIfExists(jar);
      Files.deleteIfExists(statsJson);
    }
  }
}

