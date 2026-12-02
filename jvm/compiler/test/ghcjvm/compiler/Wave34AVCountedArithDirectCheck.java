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
import ghcjvm.rts.Thunk;
import ghcjvm.rts.HsException;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 34AV gate: direct typed lowering for admitted counted-arithmetic
 * graphs (See Note [Counted-Arith Direct Lowering] in {@code
 * JvmDirectWorkerLowering}).
 *
 * <ul>
 *   <li>Test 1 (add loop): a minimal counted loop ({@code acc} plus one
 *   {@code integerAdd} with an invariant over an {@code IS} counter,
 *   literal limit) lowers through the direct path ({@code
 *   integerAddDirect} in the worker bytes) while retaining the legacy
 *   runner as the fail-closed slow path ({@code runCountedIntegerLoop}
 *   still present). The class is {@link Loader}-clean and execution
 *   matches the {@link BigInteger} reference across negative/zero/
 *   positive starts, wide accumulators, and the zero-trip exit.</li>
 *   <li>Test 2 (mod loop): the same shape with an {@code integerMod}
 *   step through a counter-derived {@code IS} (the signed from-word
 *   leg) exercises the division fault leg: a zero divisor aborts (the
 *   slow path reproduces the runner's cooldown abort), a zero-trip
 *   entry with a zero divisor still exits with the accumulator, and
 *   non-zero divisors match the floor-mod reference, including
 *   negative counters.</li>
 *   <li>Test 3 (entry gates): a raising-thunk accumulator aborts
 *   both on the zero-trip exit and on the looping path, matching the
 *   runner's entry gates; a valid accumulator on the zero-trip path
 *   exits with no recorded abort.</li>
 *   <li>Test 3b (direct entry pins): a non-{@code Integer} evaluated
 *   box is refused by the new direct entry gates, pinned via the
 *   bridge {@code jvmDirectAborts} counter.</li>
 *   <li>Test 6 (helper-call profitability): a two-link {@code
 *   integerAdd} chain per round stays inside the direct helper-call
 *   budget and lowers direct; a five-link chain exceeds it, keeps the
 *   legacy runner, and still executes the closed form exactly (plus
 *   the zero-trip and raising-accumulator legs).</li>
 * </ul>
 *
 * <p>Standalone: {@code main} prints {@code
 * Wave34AVCountedArithDirectCheck: <N> passed, 0 failed} and exits
 * {@code 0}, or prints the failure count and throws on any failure.
 */
public final class Wave34AVCountedArithDirectCheck {
  private Wave34AVCountedArithDirectCheck() {}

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

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  /** Non-{@code Integer} box for the entry-gate refusals (tag outside 1/2/3). */
  private static final Info INFO_INTBOX =
      Info.constructor("I#", 9, new byte[] {Abi.REP_INT});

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
      check(true, "w34av-loader-" + what);
    } catch (Loader.Rejected rej) {
      check(false, "w34av-loader-" + what);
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

  /**
   * Minimal counted loop: entry {@code (acc, seed#, m)} runs {@code
   * go(acc, seed)} against the literal limit {@code limit}. The add shape
   * threads one {@code integerAdd} of the accumulator with the
   * invariant; the mod shape threads one {@code integerMod} of the
   * counter-derived {@code IS} (the signed from-word leg). Both end at
   * the unique self tail.
   */
  private static Doc buildLoopDoc(String module, String stepOp, long limit) {
    return buildLoopDocSel(module, stepOp, limit, null);
  }

  /**
   * Counted-loop variant whose counter bump threads a two-arm word
   * select, exercising the multi-branch stack shape behind the
   * {@code b32$jvmDirect} offset-385 mismatch: the bump scrutinee is
   * {@code case r ==# 2 of { lit L -> r +# 1; default -> r +# 2 }}
   * (planned to a {@code COUNTED_OP_W_SEL} quad when {@code L} is
   * {@code "1"}). A non-{@code 0/1} {@code selectLit} (e.g. {@code
   * "2"}) is outside the direct vocabulary and refuses the counted
   * lane fail-closed. Only the add step is supported here.
   */
  private static Doc buildSelectLoopDoc(String module, long limit, String selectLit) {
    return buildLoopDocSel(module, "integerAdd", limit, selectLit);
  }

  private static Doc buildLoopDocSel(
      String module, String stepOp, long limit, String selectBadLit) {
    ordSeq = 0;
    String bignumUnit = "ghc-internal";
    String bignumMod = "GHC.Internal.Bignum.Integer";
    Ident isCon = conIdent(bignumUnit, bignumMod, "IS");
    Ident stepExt = gid(bignumUnit, bignumMod, stepOp);
    Ident entryTop = gid("w34av", module, "entry");
    Ident goB = lid("go");
    Ident accB = lid("acc");
    Ident rB = lid("r");
    Ident acc1B = lid("acc1");
    Ident hdB = lid("hd");
    Ident mB = lid("m");
    Ident tB = lid("t");
    Ident r1B = lid("r1");
    Ident sB = lid("s");
    Ident seedB = lid("seed");
    boolean viaCounter = "integerMod".equals(stepOp);
    Expr selfTail = new App(goB, List.of(new VarArg(tB), new VarArg(r1B)));
    Ident xB = viaCounter ? sB : acc1B;
    Expr step = singleDefault(
        new App(stepExt, List.of(new VarArg(xB), new VarArg(mB))),
        new Binder(tB, LIFTED, false), algAlt(), selfTail);
    Expr bumpScrut = new OpE(primop("+#"),
        List.of(new VarArg(rB), new LitArg(intLit("1"))), INT, null);
    if (selectBadLit != null) {
      Ident wB = lid("w");
      Expr add1 = new OpE(primop("+#"),
          List.of(new VarArg(rB), new LitArg(intLit("1"))), INT, null);
      Expr add2 = new OpE(primop("+#"),
          List.of(new VarArg(rB), new LitArg(intLit("2"))), INT, null);
      String litVal = selectBadLit;
      Expr selScrut = new OpE(primop("==#"),
          List.of(new VarArg(rB), new LitArg(intLit("2"))), INT, null);
      bumpScrut = new CaseE(selScrut, new Binder(wB, INT, false), primAlt(),
          List.of(new Alt("lit", null, intLit(litVal), List.of(), add1),
              new Alt("default", null, null, List.of(), add2)));
    }
    Expr bump = singleDefault(
        bumpScrut,
        new Binder(r1B, INT, false), primAlt(), step);
    Expr round = bump;
    if (viaCounter) {
      round = new LetE(false, false,
          List.of(new Bind(new Binder(sB, LIFTED, false),
              new ConRhs("current", isCon, List.of(new VarArg(rB)), List.of()))),
          bump);
    }
    Expr header = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(rB), new LitArg(intLit(Long.toString(limit)))), INT, null),
        new Binder(hdB, INT, false), primAlt(),
        List.of(
            new Alt("default", null, null, List.of(), round),
            new Alt("lit", null, intLit("1"), List.of(), new App(acc1B, List.of()))));
    Expr goBody = singleDefault(new App(accB, List.of()),
        new Binder(acc1B, LIFTED, false), algAlt(), header);
    Closure goCl = new Closure("reentrant", "dont-care",
        List.of(goB, mB),
        List.of(new Binder(accB, LIFTED, false), new Binder(rB, INT, false)),
        goBody, LIFTED, false);
    Bind goBind = new Bind(new Binder(goB, LIFTED, false), goCl);
    Expr entryBody = new LetE(false, true, List.of(goBind),
        new App(goB, List.of(new VarArg(accB), new VarArg(seedB))));
    Closure entryCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(accB, LIFTED, false), new Binder(seedB, INT, false),
            new Binder(mB, LIFTED, false)),
        entryBody, LIFTED, false);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(isCon.key(), new Constructor(isCon,
        tyconIdent(bignumUnit, bignumMod, "Integer"), 1, 1, List.of(Rep.INT), null));
    Map<String, External> exts = new LinkedHashMap<>();
    exts.put(stepExt.key(),
        new External(stepExt, 2, "function", "", List.of(Rep.LIFTED, Rep.LIFTED), false));
    return new Doc("w34av", module, List.of(),
        List.of(new BindGroup(false,
            List.of(new Bind(new Binder(entryTop, LIFTED, true), entryCl)))),
        ctors, Map.of(), exts,
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private record Run(BigInteger value, boolean abort, long aborts) {}

  private static Run runLoopEntry(
      Compiled c, String module, Object accObj, long seed, BigInteger mVal) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>(c.extraFiles());
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, "entry", 3,
        List.of("lifted", "int", "lifted"), List.of("lifted"));
    Object mObj = conInteger(mVal);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = accObj;
    f.w[0] = seed;
    f.r[1] = mObj;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status == Abi.RAISE || status == Abi.FAULT) {
      return new Run(null, true, f.jvmDirectAborts);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    if (f.jvmDirectAbort || f.jvmDirectCooldown > 0 || !(f.r[0] instanceof Con)) {
      return new Run(null, true, f.jvmDirectAborts);
    }
    return new Run(decodeInteger(f.r[0]), false, f.jvmDirectAborts);
  }

  // ------------------------------------------------ Test 1: add loop

  private static BigInteger addRef(BigInteger acc0, BigInteger m, long seed, long limit) {
    if (seed >= limit) {
      return acc0;
    }
    return acc0.add(m.multiply(BigInteger.valueOf(limit - seed)));
  }

  private static void addPipeline() throws Exception {
    Doc pre = buildLoopDoc("AddTest", "integerAdd", 5L);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "stream-fold", ctx);
    JstgVerify.verify(post);
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "add-pre");
    checkLoader(postC, "add-post");
    check(bytesContain(preC.bytes(), "integerAddDirect"), "w34av-add-direct-emitted-pre");
    check(bytesContain(postC.bytes(), "integerAddDirect"), "w34av-add-direct-emitted");
    check(bytesContain(postC.bytes(), "runCountedIntegerLoop"), "w34av-add-slowpath-retained");
    BigInteger wide = BigInteger.TWO.pow(70).add(BigInteger.valueOf(12345));
    BigInteger negWide = BigInteger.TWO.pow(100).negate();
    for (long seed : new long[] {-2L, -1L, 0L, 1L, 4L, 5L, 6L}) {
      for (BigInteger m : new BigInteger[] {
          BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(-7), wide, negWide}) {
        BigInteger want = addRef(BigInteger.ZERO, m, seed, 5L);
        for (Compiled c : List.of(preC, postC)) {
          Run got = runLoopEntry(c, "AddTest", conInteger(BigInteger.ZERO), seed, m);
          if (got.abort() || !want.equals(got.value())) {
            check(false, "w34av-add-exec-seed-" + seed + "-m-" + m);
          }
        }
      }
    }
    check(true, "w34av-add-exec-agrees");
    for (BigInteger acc0 : new BigInteger[] {
        BigInteger.valueOf(7), BigInteger.TWO.pow(80).negate()}) {
      for (long seed : new long[] {-1L, 5L}) {
        BigInteger want = addRef(acc0, BigInteger.valueOf(3), seed, 5L);
        Run got = runLoopEntry(postC, "AddTest", conInteger(acc0), seed, BigInteger.valueOf(3));
        if (got.abort() || !want.equals(got.value())) {
          check(false, "w34av-add-wide-acc-" + acc0 + "-seed-" + seed);
        }
      }
    }
    check(true, "w34av-add-wide-acc-agrees");
  }

  // ------------------------------------------------ Test 2: mod loop

  private static void modPipeline() throws Exception {
    Doc pre = buildLoopDoc("ModTest", "integerMod", 5L);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "stream-fold", ctx);
    JstgVerify.verify(post);
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "mod-pre");
    checkLoader(postC, "mod-post");
    check(bytesContain(preC.bytes(), "integerModDirect"), "w34av-mod-direct-emitted-pre");
    check(bytesContain(postC.bytes(), "integerModDirect"), "w34av-mod-direct-emitted");
    check(bytesContain(postC.bytes(), "runCountedIntegerLoop"), "w34av-mod-slowpath-retained");
    BigInteger wideMod = BigInteger.TWO.pow(65).add(BigInteger.valueOf(29));
    for (long seed : new long[] {-3L, -1L, 0L, 4L, 5L, 6L}) {
      for (BigInteger m : new BigInteger[] {
          BigInteger.ONE, BigInteger.valueOf(2), BigInteger.valueOf(3),
          BigInteger.valueOf(7), BigInteger.valueOf(100), wideMod}) {
        BigInteger want = seed < 5 ? BigInteger.valueOf(4).mod(m) : BigInteger.ZERO;
        for (Compiled c : List.of(preC, postC)) {
          Run got = runLoopEntry(c, "ModTest", conInteger(BigInteger.ZERO), seed, m);
          if (got.abort() || !want.equals(got.value())) {
            check(false, "w34av-mod-exec-seed-" + seed + "-m-" + m);
          }
        }
      }
    }
    check(true, "w34av-mod-exec-agrees");
    Run divZero = runLoopEntry(postC, "ModTest", conInteger(BigInteger.ZERO), 0L, BigInteger.ZERO);
    check(divZero.abort(), "w34av-mod-zero-divisor-refuses");
    Run zeroTripZeroDiv =
        runLoopEntry(postC, "ModTest", conInteger(BigInteger.ZERO), 5L, BigInteger.ZERO);
    check(!zeroTripZeroDiv.abort() && BigInteger.ZERO.equals(zeroTripZeroDiv.value()),
        "w34av-mod-zero-trip-zero-divisor-exits");
  }

  // ------------------------------------------------ Test 3: entry gates

  private static void entryGateRefusals() throws Exception {
    Doc pre = buildLoopDoc("GateTest", "integerAdd", 5L);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "stream-fold", ctx);
    JstgVerify.verify(post);
    Compiled postC = compileDoc(post);
    checkLoader(postC, "gate-post");
    // A raising thunk is a well-typed unevaluated accumulator (Haskell
    // `error "boom"`): every layer must refuse it. The direct peek gate
    // aborts speculation, the legacy runner's entry gates return null,
    // and the eager worker raises on force, so end-to-end is an abort
    // on both the looping and the zero-trip path.
    Thunk raising = new Thunk(
        Info.thunk(new NeverEntered(), 0, "w34av-unevaluated"), new long[0], new Object[0]);
    raising.publishRaise(new HsException(HsException.USER, "w34av-boom"));
    Run looping = runLoopEntry(postC, "GateTest", raising, 0L, BigInteger.valueOf(3));
    check(looping.abort(), "w34av-gate-raising-acc-looping-refuses");
    Run zeroTrip = runLoopEntry(postC, "GateTest", raising, 5L, BigInteger.valueOf(3));
    check(zeroTrip.abort(), "w34av-gate-raising-acc-zero-trip-refuses");
    Run sane = runLoopEntry(
        postC, "GateTest", conInteger(BigInteger.valueOf(42)), 5L, BigInteger.valueOf(3));
    check(!sane.abort() && sane.aborts() == 0
        && BigInteger.valueOf(42).equals(sane.value()),
        "w34av-gate-valid-acc-zero-trip-exits");
  }

  // ------------------------------------------------ Test 3b: direct entry pins
  //
  // A non-{@code Integer} evaluated box (tag outside 1/2/3) is refused
  // by the direct entry gates ({@code integerToWordDirect} fails the
  // shape check, the abort block runs, and the slow path re-checks the
  // same gates), which the bridge records in {@code jvmDirectAborts}.
  // Pinning the counter locks the new validation in: if entry-gate
  // refusal regresses, no abort is recorded. No end-to-end value is
  // asserted here: after a refused speculation the bridge re-runs the
  // pre-existing eager fallback, whose leniency on ill-typed boxes is
  // outside this lane (Codegen.java and jvm/rts are untouched).

  private static void directEntryRefusalPins() throws Exception {
    Doc pre = buildLoopDoc("PinTest", "integerAdd", 5L);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "stream-fold", ctx);
    JstgVerify.verify(post);
    Compiled postC = compileDoc(post);
    checkLoader(postC, "pin-post");
    check(bytesContain(postC.bytes(), "integerAddDirect"), "w34av-pin-direct-emitted");
    Object badAcc = new Con.W1(INFO_INTBOX, 7L);
    Run looping = runLoopEntry(postC, "PinTest", badAcc, 0L, BigInteger.valueOf(3));
    check(looping.aborts() >= 1, "w34av-pin-bad-acc-looping-refused");
    Run zeroTrip = runLoopEntry(postC, "PinTest", badAcc, 5L, BigInteger.valueOf(3));
    check(zeroTrip.aborts() >= 1, "w34av-pin-bad-acc-zero-trip-refused");
  }

  // ------------------------------------------------ Test 5: word select in the loop body
  //
  // Multi-branch counted-arithmetic stack shape behind the {@code
  // b32$jvmDirect} offset-385 mismatch: the counter bump selects
  // between two next words on {@code r ==# 2} (a {@code
  // COUNTED_OP_W_SEL} quad whose long condition the fixed emitter
  // compares against zero before branching). The class must verify
  // under {@link Loader} on both the pre- and post-optimizer documents,
  // keep the legacy runner as the fail-closed slow path, and execute
  // the reference recurrence on both select legs, wide accumulators,
  // and the zero-trip exit.

  private static BigInteger selectRef(BigInteger acc0, BigInteger m, long seed, long limit) {
    BigInteger acc = acc0;
    long r = seed;
    while (r < limit) {
      acc = acc.add(m);
      r = r == 2L ? r + 1 : r + 2;
    }
    return acc;
  }

  private static void selectPipeline() throws Exception {
    Doc pre = buildSelectLoopDoc("SelectTest", 5L, "1");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "stream-fold", ctx);
    JstgVerify.verify(post);
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "select-pre");
    checkLoader(postC, "select-post");
    check(bytesContain(preC.bytes(), "integerAddDirect"), "w34av-select-direct-emitted-pre");
    check(bytesContain(postC.bytes(), "integerAddDirect"), "w34av-select-direct-emitted");
    check(bytesContain(postC.bytes(), "runCountedIntegerLoop"), "w34av-select-slowpath-retained");
    BigInteger wide = BigInteger.TWO.pow(70).add(BigInteger.valueOf(12345));
    for (long seed : new long[] {-1L, 0L, 1L, 2L, 4L, 5L, 6L}) {
      for (BigInteger m : new BigInteger[] {
          BigInteger.ONE, BigInteger.valueOf(-7), wide}) {
        BigInteger want = selectRef(BigInteger.ZERO, m, seed, 5L);
        for (Compiled c : List.of(preC, postC)) {
          Run got = runLoopEntry(c, "SelectTest", conInteger(BigInteger.ZERO), seed, m);
          if (got.abort() || !want.equals(got.value())) {
            check(false, "w34av-select-exec-seed-" + seed + "-m-" + m);
          }
        }
      }
    }
    check(true, "w34av-select-exec-agrees");
    for (BigInteger acc0 : new BigInteger[] {
        BigInteger.valueOf(7), BigInteger.TWO.pow(80).negate()}) {
      for (long seed : new long[] {-1L, 5L}) {
        BigInteger want = selectRef(acc0, BigInteger.valueOf(3), seed, 5L);
        Run got = runLoopEntry(postC, "SelectTest", conInteger(acc0), seed, BigInteger.valueOf(3));
        if (got.abort() || !want.equals(got.value())) {
          check(false, "w34av-select-wide-acc-" + acc0 + "-seed-" + seed);
        }
      }
    }
    check(true, "w34av-select-wide-acc-agrees");
    Run zeroTrip = runLoopEntry(
        postC, "SelectTest", conInteger(BigInteger.valueOf(42)), 5L, BigInteger.valueOf(3));
    check(!zeroTrip.abort() && BigInteger.valueOf(42).equals(zeroTrip.value()),
        "w34av-select-zero-trip-exits");
  }

  // ------------------------------------------------ Test 5b: out-of-vocabulary select refuses
  //
  // A select on a non-{@code 0/1} literal is outside the direct
  // vocabulary ({@code compileWordSel} admits only {@code 0}/{@code 1}
  // arms): the plan refuses fail-closed, the worker still verifies
  // under {@link Loader}, executes the reference recurrence exactly,
  // and carries no counted-loop slow path (the counted lane never
  // engaged).

  /**
   * Reference for the refused shape: the comparison answer is always
   * {@code 0}/{@code 1}, so a {@code lit 2} arm never matches and the
   * default arm ({@code r +# 2}) runs every round.
   */
  private static BigInteger selectBadRef(BigInteger acc0, BigInteger m, long seed, long limit) {
    BigInteger acc = acc0;
    long r = seed;
    while (r < limit) {
      acc = acc.add(m);
      r = r + 2;
    }
    return acc;
  }

  private static void selectRefusalPin() throws Exception {
    Doc pre = buildSelectLoopDoc("BadSelectTest", 5L, "2");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "stream-fold", ctx);
    JstgVerify.verify(post);
    Compiled postC = compileDoc(post);
    checkLoader(postC, "select-badlit-post");
    check(!bytesContain(postC.bytes(), "runCountedIntegerLoop"),
        "w34av-select-badlit-refused-fallback");
    for (long seed : new long[] {-1L, 0L, 2L, 5L}) {
      BigInteger want = selectBadRef(BigInteger.ZERO, BigInteger.valueOf(3), seed, 5L);
      Run got = runLoopEntry(postC, "BadSelectTest", conInteger(BigInteger.ZERO), seed,
          BigInteger.valueOf(3));
      if (got.abort() || !want.equals(got.value())) {
        check(false, "w34av-select-badlit-exec-seed-" + seed);
      }
    }
    check(true, "w34av-select-badlit-exec-agrees");
  }

  // ------------------------------------------------ Test 6: helper-call profitability budget
  //
  // A chain of single-default {@code integerAdd} cases per round carries
  // one helper call per link. A short chain (two adds) stays inside the
  // direct helper-call budget and lowers direct; a long chain (five
  // adds) exceeds it, so the validator refuses the direct path
  // fail-closed and the worker keeps the legacy runner (See Note
  // [Counted-Arith Direct Lowering], profitability, in {@code
  // JvmDirectWorkerLowering}). Execution matches the closed form on
  // every input either way, the zero-trip exit carries the initial
  // accumulator, and a raising accumulator aborts through the legacy
  // entry gates.

  /**
   * Counted-loop document chaining {@code adds} single-default {@code
   * integerAdd} cases per round: each link feeds the next through a
   * fresh int temporary, ending at the unique self tail.
   */
  private static Doc buildMultiAddLoopDoc(String module, int adds, long limit) {
    ordSeq = 0;
    String bignumUnit = "ghc-internal";
    String bignumMod = "GHC.Internal.Bignum.Integer";
    Ident isCon = conIdent(bignumUnit, bignumMod, "IS");
    Ident stepExt = gid(bignumUnit, bignumMod, "integerAdd");
    Ident entryTop = gid("w34av", module, "entry");
    Ident goB = lid("go");
    Ident accB = lid("acc");
    Ident rB = lid("r");
    Ident acc1B = lid("acc1");
    Ident hdB = lid("hd");
    Ident mB = lid("m");
    Ident r1B = lid("r1");
    Ident seedB = lid("seed");
    List<Ident> linkB = new ArrayList<>();
    for (int i = 0; i < adds; i++) {
      linkB.add(lid("t" + i));
    }
    Expr tail = new App(goB, List.of(new VarArg(linkB.get(adds - 1)), new VarArg(r1B)));
    for (int i = adds - 1; i >= 0; i--) {
      Arg prev = i == 0 ? new VarArg(acc1B) : new VarArg(linkB.get(i - 1));
      tail = singleDefault(
          new App(stepExt, List.of(prev, new VarArg(mB))),
          new Binder(linkB.get(i), LIFTED, false), algAlt(), tail);
    }
    Expr bump = singleDefault(
        new OpE(primop("+#"), List.of(new VarArg(rB), new LitArg(intLit("1"))), INT, null),
        new Binder(r1B, INT, false), primAlt(), tail);
    Expr header = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(rB), new LitArg(intLit(Long.toString(limit)))), INT, null),
        new Binder(hdB, INT, false), primAlt(),
        List.of(
            new Alt("default", null, null, List.of(), bump),
            new Alt("lit", null, intLit("1"), List.of(), new App(acc1B, List.of()))));
    Expr goBody = singleDefault(new App(accB, List.of()),
        new Binder(acc1B, LIFTED, false), algAlt(), header);
    Closure goCl = new Closure("reentrant", "dont-care", List.of(goB, mB),
        List.of(new Binder(accB, LIFTED, false), new Binder(rB, INT, false)),
        goBody, LIFTED, false);
    Bind goBind = new Bind(new Binder(goB, LIFTED, false), goCl);
    Expr entryBody = new LetE(false, true, List.of(goBind),
        new App(goB, List.of(new VarArg(accB), new VarArg(seedB))));
    Closure entryCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(accB, LIFTED, false), new Binder(seedB, INT, false),
            new Binder(mB, LIFTED, false)),
        entryBody, LIFTED, false);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(isCon.key(), new Constructor(isCon,
        tyconIdent(bignumUnit, bignumMod, "Integer"), 1, 1, List.of(Rep.INT), null));
    Map<String, External> exts = new LinkedHashMap<>();
    exts.put(stepExt.key(),
        new External(stepExt, 2, "function", "", List.of(Rep.LIFTED, Rep.LIFTED), false));
    return new Doc("w34av", module, List.of(),
        List.of(new BindGroup(false,
            List.of(new Bind(new Binder(entryTop, LIFTED, true), entryCl)))),
        ctors, Map.of(), exts,
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /** Closed form for the chained-add recurrence. */
  private static BigInteger multiAddRef(BigInteger acc0, BigInteger m, long seed, long limit, int adds) {
    if (seed >= limit) {
      return acc0;
    }
    return acc0.add(m.multiply(BigInteger.valueOf(limit - seed)).multiply(BigInteger.valueOf(adds)));
  }

  private static void multiCallProfitabilityPin() throws Exception {
    // Boundary: a two-link chain stays inside the budget and lowers direct.
    Doc twoPre = buildMultiAddLoopDoc("TwoAddTest", 2, 5L);
    JstgVerify.verify(twoPre);
    OptCtx twoCtx = new OptCtx(true, 4);
    Doc twoPost = JstgOpt.run(twoPre, "stream-fold", twoCtx);
    JstgVerify.verify(twoPost);
    Compiled twoC = compileDoc(twoPost);
    checkLoader(twoC, "twoadd-post");
    check(bytesContain(twoC.bytes(), "integerAddDirect"), "w34av-twoadd-direct-emitted");
    for (long seed : new long[] {-1L, 0L, 2L, 5L, 6L}) {
      BigInteger want = multiAddRef(BigInteger.ZERO, BigInteger.valueOf(3), seed, 5L, 2);
      Run got = runLoopEntry(twoC, "TwoAddTest", conInteger(BigInteger.ZERO), seed,
          BigInteger.valueOf(3));
      if (got.abort() || !want.equals(got.value())) {
        check(false, "w34av-twoadd-exec-seed-" + seed);
      }
    }
    check(true, "w34av-twoadd-exec-agrees");
    // Over budget: a five-link chain refuses the direct path fail-closed,
    // keeps the legacy runner, and executes the closed form exactly.
    Doc fivePre = buildMultiAddLoopDoc("FiveAddTest", 5, 5L);
    JstgVerify.verify(fivePre);
    OptCtx fiveCtx = new OptCtx(true, 4);
    Doc fivePost = JstgOpt.run(fivePre, "stream-fold", fiveCtx);
    JstgVerify.verify(fivePost);
    Compiled fiveC = compileDoc(fivePost);
    checkLoader(fiveC, "fiveadd-post");
    check(!bytesContain(fiveC.bytes(), "integerAddDirect"), "w34av-multicall-no-direct");
    check(bytesContain(fiveC.bytes(), "runCountedIntegerLoop"), "w34av-multicall-legacy-emitted");
    BigInteger wide = BigInteger.TWO.pow(70).add(BigInteger.valueOf(12345));
    for (long seed : new long[] {-1L, 0L, 2L, 4L}) {
      for (BigInteger m : new BigInteger[] {BigInteger.ONE, BigInteger.valueOf(-7), wide}) {
        BigInteger want = multiAddRef(BigInteger.ZERO, m, seed, 5L, 5);
        Run got = runLoopEntry(fiveC, "FiveAddTest", conInteger(BigInteger.ZERO), seed, m);
        if (got.abort() || !want.equals(got.value())) {
          check(false, "w34av-multicall-exec-seed-" + seed + "-m-" + m);
        }
      }
    }
    check(true, "w34av-multicall-exec-agrees");
    Run zeroTrip = runLoopEntry(
        fiveC, "FiveAddTest", conInteger(BigInteger.valueOf(42)), 5L, BigInteger.valueOf(3));
    check(!zeroTrip.abort() && BigInteger.valueOf(42).equals(zeroTrip.value()),
        "w34av-multicall-zero-trip-exits");
    Thunk raising = new Thunk(
        Info.thunk(new NeverEntered(), 0, "w34av-unevaluated"), new long[0], new Object[0]);
    raising.publishRaise(new HsException(HsException.USER, "w34av-boom"));
    Run looping = runLoopEntry(fiveC, "FiveAddTest", raising, 0L, BigInteger.valueOf(3));
    check(looping.abort(), "w34av-multicall-raising-acc-refuses");
  }

  /** Thunk code that must never run: forcing it is a test failure. */
  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Wave34AVCountedArithDirectCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Wave34AVCountedArithDirectCheck: thunk info read");
    }
  }

  // ------------------------------------------------ Test 4: scale timing
  //
  // End-to-end timing of the direct-lowered loop at 200k rounds (about
  // 49 quantum windows, so the fuel slow tail is covered too). The
  // canary result proves real execution rather than a prebaked answer;
  // the bound is a smoke budget, not a dashboard claim.

  private static void timingLeg() throws Exception {
    long limit = 200_000L;
    Doc pre = buildLoopDoc("TimeTest", "integerAdd", limit);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "stream-fold", ctx);
    JstgVerify.verify(post);
    Compiled postC = compileDoc(post);
    checkLoader(postC, "time-post");
    check(bytesContain(postC.bytes(), "integerAddDirect"), "w34av-time-direct-emitted");
    BigInteger m = BigInteger.valueOf(3);
    BigInteger want = addRef(BigInteger.ZERO, m, 0L, limit);
    long t0 = System.nanoTime();
    Run got = runLoopEntry(postC, "TimeTest", conInteger(BigInteger.ZERO), 0L, m);
    long ms = (System.nanoTime() - t0) / 1_000_000L;
    System.out.println("w34av-timing-direct rounds=" + limit + " ms=" + ms);
    check(!got.abort() && want.equals(got.value()), "w34av-time-direct-agrees");
    check(ms < 120_000L, "w34av-time-direct-budget");
  }

  public static void main(String[] args) throws Exception {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    addPipeline();
    modPipeline();
    entryGateRefusals();
    directEntryRefusalPins();
    selectPipeline();
    selectRefusalPin();
    multiCallProfitabilityPin();
    timingLeg();
    System.out.println(
        "Wave34AVCountedArithDirectCheck: " + passed + " passed, " + failed + " failed");
    if (failed > 0) {
      throw new AssertionError(
          "Wave34AVCountedArithDirectCheck failures=" + failed + " :: " + String.join("; ", failures));
    }
  }
}
