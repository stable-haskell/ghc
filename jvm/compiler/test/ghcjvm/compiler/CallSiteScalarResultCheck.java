// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for scalarized call-site results (Note [Scalarized
// call-site results]) and the divisor-guard -1 fold. A saturated call to a
// known single-field-strict function that is immediately scrutinized by a
// matching single-alternative case delivers the payload with no box and no
// allocation charge (the call-site NEW disappears; the pre-existing
// box-escape scalar-replaces the single-use result box, so the scalar
// caller emits no Con$W1 at all); anything else (a default arm on an
// unknown result shape, a live case binder, an unknown callee) keeps the
// boxing path or the imported call and still evaluates exactly. A
// module-local eta-forwarder hop (the benchmark wrapper shape) collapses
// to the boot call first via the pre-existing forwarder call-through,
// then scalarizes identically. The -1 divisor arm of a guarded remInt#
// folds into the remainder check when the dividend is already evaluated. All gates key on constructor shapes,
// alternative counts, binder lanes, and evaluated-ness: no workload,
// benchmark, module, or symbol recognition beyond the pre-existing
// call-site intrinsic tables.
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
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgPass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

public final class CallSiteScalarResultCheck {
  private CallSiteScalarResultCheck() {}

  static final List<String> FAILURES = new ArrayList<>();
  static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  static final List<Rep> INTS = List.of(Rep.INT);
  static final List<Rep> WORD64S = List.of(Rep.WORD64);
  static final List<Rep> WORDS = List.of(Rep.WORD);

  static int ord = 0;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok said: " : "FAIL said: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, ord++);
  }

  static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(tb(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }

  static Expr primBind(OpE op, Ident b, Expr body) {
    return new CaseE(op, lb(b, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), body)));
  }

  static Expr primBindW(OpE op, Ident b, Expr body) {
    return new CaseE(op, lb(b, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), body)));
  }

  static Doc docOfUnit(String unit, String module, List<BindGroup> groups,
      Map<String, Constructor> ctors, Map<String, External> externals) {
    return new Doc(unit, module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  static final String POP = "$fBitsWord64_$cpopCount";
  static final String CLZ = "$fFiniteBitsWord64_$ccountLeadingZeros";
  static final String CTZ = "$fFiniteBitsWord64_$ccountTrailingZeros";
  static final String SWP = "byteSwap64";

  static final Ident W64 = conIdent("ghc-internal", "GHC.Internal.Word", "W64#");
  static final Ident IHASH = conIdent("ghc-internal", "GHC.Internal.Types", "I#");

  static Map<String, Constructor> boxCtors() {
    Map<String, Constructor> c = new LinkedHashMap<>();
    c.put(W64.key(), new Constructor(W64, null, 1, 1, WORD64S, null));
    c.put(IHASH.key(), new Constructor(IHASH, null, 1, 1, INTS, null));
    return c;
  }

  static void addWordExternals(Map<String, External> ext, String unit, String module,
      String pop, String clz, String ctz, String swap) {
    for (String n : List.of(pop, clz, ctz, swap)) {
      Ident f = gid(unit, module, n);
      ext.put(f.key(), new External(f, 1, "function", "", LIFTED, false));
    }
  }

  // Stub worker: \a -> case a of W64# w -> case <op> w of r ->
  //   case word2Int# r of ri -> I# ri. Exact bit-count semantics.
  static Bind mkIntStub(Ident f, String op) {
    Ident a = lid("sa");
    Ident w = lid("sw");
    Ident r = lid("sr");
    Ident ri = lid("sri");
    Ident b = lid("sb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(b, List.of()));
    body = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INTS, null), ri, body);
    body = primBindW(new OpE(primop(op), List.of(new VarArg(w)), WORDS, null), r, body);
    body = new CaseE(new App(a, List.of()), lb(lid("scb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  // \a -> case a of W64# w -> case byteSwap64# w of s -> W64# s. Exact.
  static Bind mkSwapStub(Ident f) {
    Ident a = lid("xa");
    Ident w = lid("xw");
    Ident s = lid("xs");
    Ident b = lid("xb");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", W64, List.of(new VarArg(s)), List.of()))),
        new App(b, List.of()));
    body = new CaseE(new OpE(primop("byteSwap64#"), List.of(new VarArg(w)), WORD64S, null),
        lb(s, WORD64S), primAlt(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("xcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(w, WORD64S)), body)));
    return fun(f, List.of(lb(a, LIFTED)), LIFTED, body);
  }

  static Doc stubModule(String unit, String module, String pop, String clz, String ctz,
      String swap) {
    List<Bind> binds = new ArrayList<>();
    binds.add(mkIntStub(gid(unit, module, pop), "popCnt64#"));
    binds.add(mkIntStub(gid(unit, module, clz), "clz64#"));
    binds.add(mkIntStub(gid(unit, module, ctz), "ctz64#"));
    binds.add(mkSwapStub(gid(unit, module, swap)));
    return docOfUnit(unit, module, List.of(new BindGroup(false, binds)), boxCtors(), Map.of());
  }

  // One boxed Word64 element mapped to I#(pop + clz + ctz + swapped):
  // the four call sites are case scrutinees with single data alternatives
  // and dead case binders (the scalarizable shape of the fused loop).
  static Expr mkSumBody(Ident y, Ident pop, Ident clz, Ident ctz, Ident swp) {
    Ident p = lid("p1");
    Ident c = lid("c1");
    Ident t = lid("t1");
    Ident s = lid("s1");
    Ident w = lid("w1");
    Ident si = lid("si1");
    Ident s1 = lid("s11");
    Ident s2 = lid("s22");
    Ident tot = lid("stot");
    Ident b = lid("sb");
    Expr tail = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(tot)), List.of()))),
        new App(b, List.of()));
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(s2), new VarArg(si)), INTS, null),
        tot, tail);
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(s1), new VarArg(t)), INTS, null),
        s2, tail);
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(p), new VarArg(c)), INTS, null),
        s1, tail);
    tail = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(w)), INTS, null), si, tail);
    tail = primBindW(new OpE(primop("word64ToWord#"), List.of(new VarArg(s)), WORDS, null), w,
        tail);
    Expr inner = new CaseE(new App(swp, List.of(new VarArg(y))), lb(lid("swcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(s, WORD64S)), tail)));
    inner = new CaseE(new App(ctz, List.of(new VarArg(y))), lb(lid("ctcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(t, INTS)), inner)));
    inner = new CaseE(new App(clz, List.of(new VarArg(y))), lb(lid("clcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(c, INTS)), inner)));
    return new CaseE(new App(pop, List.of(new VarArg(y))), lb(lid("pocb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), inner)));
  }

  // Same as mkSumBody but the pop case binder stays live in the arm (the
  // arm re-enters the box), so scalarization must fail closed to the
  // boxing path while staying exact.
  static Expr mkSumBodyLiveBinder(Ident y, Ident pop, Ident clz, Ident ctz, Ident swp) {
    Ident cb = lid("livecb");
    Ident lp = lid("lp");
    Expr inner = mkSumBodyTail(y, clz, ctz, swp, lp);
    return new CaseE(new App(pop, List.of(new VarArg(y))), lb(cb, LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null,
            List.of(lb(lp, INTS)), reenterBox(cb, inner))));
  }

  static Expr mkSumBodyTail(Ident y, Ident clz, Ident ctz, Ident swp, Ident p) {
    Ident s = lid("s1");
    Ident t = lid("t1");
    Ident c = lid("c1");
    Ident w = lid("w1");
    Ident si = lid("si1");
    Ident s1 = lid("s11");
    Ident s2 = lid("s22");
    Ident tot = lid("stot");
    Ident b = lid("sb");
    Expr tail = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(tot)), List.of()))),
        new App(b, List.of()));
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(s2), new VarArg(si)), INTS, null),
        tot, tail);
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(s1), new VarArg(t)), INTS, null),
        s2, tail);
    tail = primBind(new OpE(primop("+#"), List.of(new VarArg(p), new VarArg(c)), INTS, null),
        s1, tail);
    tail = primBind(new OpE(primop("word2Int#"), List.of(new VarArg(w)), INTS, null), si, tail);
    tail = primBindW(new OpE(primop("word64ToWord#"), List.of(new VarArg(s)), WORDS, null), w,
        tail);
    Expr inner = new CaseE(new App(swp, List.of(new VarArg(y))), lb(lid("swcb"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(s, WORD64S)), tail)));
    inner = new CaseE(new App(ctz, List.of(new VarArg(y))), lb(lid("ctcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(t, INTS)), inner)));
    return new CaseE(new App(clz, List.of(new VarArg(y))), lb(lid("clcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(c, INTS)), inner)));
  }

  // Re-enter the scrutinee box before continuing: mentions the case binder.
  static Expr reenterBox(Ident cb, Expr inner) {
    return new CaseE(new App(cb, List.of()), lb(lid("rcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(lid("rq"), INTS)), inner)));
  }

  record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  static Compiled compileDoc(Doc doc, Map<String, Doc> extra) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extra != null) {
      all.putAll(extra);
    }
    Admission admission = new Admission(all);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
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
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
    } catch (Loader.Rejected rej) {
      throw new IllegalStateException("loader rejected " + what + ": " + rej);
    }
  }

  static Map<String, byte[]> filesOf(String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json", cg.manifest(order).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  static Object runRefs(Info entry, Object... refs) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  static long runInts(Info entry, long... words) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.pushInfo(Stop.frame(1, 0));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  static long unboxW(Object box) {
    if (box instanceof Con.W1 w) {
      return w.w0;
    }
    throw new IllegalStateException("not a W1: " + box);
  }

  static Object boxW64(long w) {
    return Con.make(Info.constructor("T:W64#", 1, new byte[] {Abi.REP_WORD}), new long[] {w},
        new Object[0]);
  }

  static Object boxI(long v) {
    return Con.make(Info.constructor("T:I#", 1, new byte[] {Abi.REP_INT}), new long[] {v},
        new Object[0]);
  }

  record BytecodeFeatures(long bitCount, long newW1, long fiberEnter, long indy) {}

  record MethodFeatures(String name, long newW1, long bitCount) {}

  static List<MethodFeatures> scanMethods(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    List<MethodFeatures> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      long nw = 0;
      long bc = 0;
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction iv) {
          String o = iv.owner().asInternalName();
          String n = iv.name().stringValue();
          if (o.equals("java/lang/Long")
              && (n.equals("bitCount") || n.equals("numberOfLeadingZeros")
                  || n.equals("numberOfTrailingZeros") || n.equals("reverseBytes"))) {
            bc++;
          }
        } else if (el instanceof NewObjectInstruction ni) {
          if (ni.className().asInternalName().equals("ghcjvm/rts/Con$W1")) {
            nw++;
          }
        }
      }
      out.add(new MethodFeatures(m.methodName().stringValue(), nw, bc));
    }
    return out;
  }

  static BytecodeFeatures scanCaller(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    long bitCount = 0;
    long newW1 = 0;
    long fiberEnter = 0;
    long indy = 0;
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction iv) {
          String o = iv.owner().asInternalName();
          String n = iv.name().stringValue();
          if (o.equals("java/lang/Long")
              && (n.equals("bitCount") || n.equals("numberOfLeadingZeros")
                  || n.equals("numberOfTrailingZeros") || n.equals("reverseBytes"))) {
            bitCount++;
          } else if (o.startsWith("ghcjvm/rts/Fiber") && n.equals("enter")) {
            fiberEnter++;
          }
        } else if (el instanceof NewObjectInstruction ni) {
          if (ni.className().asInternalName().equals("ghcjvm/rts/Con$W1")) {
            newW1++;
          }
        } else if (el instanceof java.lang.classfile.instruction.InvokeDynamicInstruction) {
          indy++;
        }
      }
    }
    return new BytecodeFeatures(bitCount, newW1, fiberEnter, indy);
  }

  static long wantSum(long w) {
    return (long) Long.bitCount(w) + Long.numberOfLeadingZeros(w)
        + Long.numberOfTrailingZeros(w) + Long.reverseBytes(w);
  }

  static final long[] EDGES = {0L, 1L, -1L, 7L, 0x8000000000000000L, Long.MAX_VALUE,
      Long.MIN_VALUE, 0x123456789ABCDEF0L};

  static void wordBitCases() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    Doc stubs = stubModule("ghc-internal", "GHC.Internal.Word", POP, CLZ, CTZ, SWP);
    // Scalar module: sum4 has four single-alt scrutinized call sites.
    Map<String, External> extS = new LinkedHashMap<>();
    addWordExternals(extS, "ghc-internal", "GHC.Internal.Word", POP, CLZ, CTZ, SWP);
    Ident yS = lid("ysum");
    Bind sum4 = fun(gid("u", "MS", "sum4"), List.of(lb(yS, LIFTED)), LIFTED,
        mkSumBody(yS, gid("ghc-internal", "GHC.Internal.Word", POP),
            gid("ghc-internal", "GHC.Internal.Word", CLZ),
            gid("ghc-internal", "GHC.Internal.Word", CTZ),
            gid("ghc-internal", "GHC.Internal.Word", SWP)));
    Doc docS = docOfUnit("u", "MS", List.of(new BindGroup(false, List.of(sum4))), boxCtors(),
        extS);
    Compiled cS = compileDoc(docS, Map.of(stubs.module(), stubs));
    Compiled cW = compileDoc(stubs, Map.of(docS.module(), docS));
    checkLoader(cS, "scalar caller");
    checkLoader(cW, "word stubs");
    BytecodeFeatures fS = scanCaller(cS.bytes());
    check("regression scalar word-bit sites keep the Long fast path",
        fS.bitCount() >= 4, "bitCount-family=" + fS.bitCount());
    check("regression scalar word-bit sites need no fiber enter",
        fS.fiberEnter() == 0, "fiberEnter=" + fS.fiberEnter());
    check("regression scalar word-bit sites allocate no boxes",
        fS.newW1() == 0, "NEW Con$W1=" + fS.newW1());
    Map<String, byte[]> filesS = new LinkedHashMap<>();
    filesS.putAll(filesOf(cS.cg().className, cS.bytes(), cS.cg(), cS.order()));
    filesS.putAll(filesOf(cW.cg().className, cW.bytes(), cW.cg(), cW.order()));
    Info sum4Info = new Linker(filesS).link("MS", "sum4", 1, List.of("lifted"), List.of("lifted"));
    // Boxed-retention module: live case binder on the pop site.
    Map<String, External> extB = new LinkedHashMap<>();
    addWordExternals(extB, "ghc-internal", "GHC.Internal.Word", POP, CLZ, CTZ, SWP);
    Ident yB = lid("ysumb");
    Bind sum4b = fun(gid("u", "MB", "sum4b"), List.of(lb(yB, LIFTED)), LIFTED,
        mkSumBodyLiveBinder(yB, gid("ghc-internal", "GHC.Internal.Word", POP),
            gid("ghc-internal", "GHC.Internal.Word", CLZ),
            gid("ghc-internal", "GHC.Internal.Word", CTZ),
            gid("ghc-internal", "GHC.Internal.Word", SWP)));
    Doc docB = docOfUnit("u", "MB", List.of(new BindGroup(false, List.of(sum4b))), boxCtors(),
        extB);
    Compiled cB = compileDoc(docB, Map.of(stubs.module(), stubs));
    Compiled cW2 = compileDoc(stubs, Map.of(docB.module(), docB));
    checkLoader(cB, "boxed-retention caller");
    BytecodeFeatures fB = scanCaller(cB.bytes());
    check("negative live case binder keeps exactly the call-site box",
        fB.newW1() == 1, "NEW Con$W1=" + fB.newW1());
    Map<String, byte[]> filesB = new LinkedHashMap<>();
    filesB.putAll(filesOf(cB.cg().className, cB.bytes(), cB.cg(), cB.order()));
    filesB.putAll(filesOf(cW2.cg().className, cW2.bytes(), cW2.cg(), cW2.order()));
    Info sum4bInfo =
        new Linker(filesB).link("MB", "sum4b", 1, List.of("lifted"), List.of("lifted"));
    // Unknown-module module: same shape, GB callees take the imported call.
    Doc gbStubs = stubModule("gb", "GB", "myPop", "myClz", "myCtz", "mySwap");
    Map<String, External> extN = new LinkedHashMap<>();
    addWordExternals(extN, "gb", "GB", "myPop", "myClz", "myCtz", "mySwap");
    Ident yN = lid("ysumn");
    Bind sumN = fun(gid("u", "MN", "sumN"), List.of(lb(yN, LIFTED)), LIFTED,
        mkSumBody(yN, gid("gb", "GB", "myPop"), gid("gb", "GB", "myClz"),
            gid("gb", "GB", "myCtz"), gid("gb", "GB", "mySwap")));
    Doc docN = docOfUnit("u", "MN", List.of(new BindGroup(false, List.of(sumN))), boxCtors(),
        extN);
    Compiled cN = compileDoc(docN, Map.of(gbStubs.module(), gbStubs));
    Compiled cG = compileDoc(gbStubs, Map.of(docN.module(), docN));
    checkLoader(cN, "unknown-module caller");
    BytecodeFeatures fN = scanCaller(cN.bytes());
    check("negative unknown callee keeps the imported call",
        fN.indy() >= 1, "invokedynamic=" + fN.indy());
    Map<String, byte[]> filesN = new LinkedHashMap<>();
    filesN.putAll(filesOf(cN.cg().className, cN.bytes(), cN.cg(), cN.order()));
    filesN.putAll(filesOf(cG.cg().className, cG.bytes(), cG.cg(), cG.order()));
    Info sumNInfo = new Linker(filesN).link("MN", "sumN", 1, List.of("lifted"), List.of("lifted"));
    // Positive: edge corpus exact on every path.
    for (long w : EDGES) {
      Object arg = boxW64(w);
      long want = wantSum(w);
      long gotS = unboxW(runRefs(sum4Info, arg));
      check("positive word-bit edge " + w + " scalar exact", gotS == want,
          "got=" + gotS + " want=" + want);
      long gotB = unboxW(runRefs(sum4bInfo, arg));
      check("positive word-bit edge " + w + " retained exact", gotB == want,
          "got=" + gotB + " want=" + want);
      long gotN = unboxW(runRefs(sumNInfo, arg));
      check("positive word-bit edge " + w + " slow path exact", gotN == want,
          "got=" + gotN + " want=" + want);
    }
  }

  static Expr boxIntResult(Ident v) {
    Ident b = lid("bx");
    return new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(v)), List.of()))),
        new App(b, List.of()));
  }

  // Exact floor-mod stub for GHC.Internal.Base.modInt:
  // r = rem, then the sign fixup (r == 0 -> r; r < 0 == y < 0 -> r; else r + y).
  static Bind mkModStub(Ident f) {
    Ident a = lid("ma");
    Ident b = lid("mb");
    Ident x = lid("mx");
    Ident y = lid("my");
    Ident r = lid("mr");
    Ident s = lid("ms");
    Expr boxAdd = primBind(new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(y)), INTS, null),
        s, boxIntResult(s));
    Expr negR = new CaseE(new OpE(primop("<#"), List.of(new VarArg(y), new LitArg(intLit("0"))),
        INTS, null), lb(lid("mn"), INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), boxIntResult(r)),
            new Alt("default", null, null, List.of(), boxAdd)));
    Expr posR = new CaseE(new OpE(primop("<#"), List.of(new VarArg(y), new LitArg(intLit("0"))),
        INTS, null), lb(lid("mp"), INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), boxAdd),
            new Alt("default", null, null, List.of(), boxIntResult(r))));
    Expr sign = new CaseE(new OpE(primop("<#"), List.of(new VarArg(r), new LitArg(intLit("0"))),
        INTS, null), lb(lid("msg"), INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), negR),
            new Alt("default", null, null, List.of(), posR)));
    Expr body = primBind(new OpE(primop("remInt#"), List.of(new VarArg(x), new VarArg(y)), INTS,
        null), r, new CaseE(
            new OpE(primop("==#"), List.of(new VarArg(r), new LitArg(intLit("0"))), INTS, null),
            lb(lid("mz"), INTS), primAlt(Rep.INT),
            List.of(new Alt("lit", null, intLit("1"), List.of(), boxIntResult(r)),
                new Alt("default", null, null, List.of(), sign))));
    body = new CaseE(new App(b, List.of()), lb(lid("mcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(y, INTS)), body)));
    body = new CaseE(new App(a, List.of()), lb(lid("mca"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(x, INTS)), body)));
    return fun(f, List.of(lb(a, LIFTED), lb(b, LIFTED)), LIFTED, body);
  }

  static final long[][] MOD_EDGES = {{10, 3}, {-10, 3}, {10, -3}, {-10, -3}, {0, 5}, {7, -1},
      {-7, 2}, {7, 1}, {Long.MIN_VALUE, 3}, {Long.MAX_VALUE, -7}, {123456789L, -12345L},
      {Long.MIN_VALUE, -1}};

  static void baseArithCases() throws Exception {
    Doc baseStubs = docOfUnit("ghc-internal", "GHC.Internal.Base",
        List.of(new BindGroup(false,
            List.of(mkModStub(gid("ghc-internal", "GHC.Internal.Base", "modInt"))))),
        boxCtors(), Map.of());
    // Scalar module: case (modInt a b) of I# r -> I# (r + 1).
    Map<String, External> extS = new LinkedHashMap<>();
    Ident modS = gid("ghc-internal", "GHC.Internal.Base", "modInt");
    extS.put(modS.key(), new External(modS, 2, "function", "", List.of(Rep.LIFTED, Rep.LIFTED),
        false));
    Ident aS = lid("am");
    Ident bS = lid("bm");
    Ident rS = lid("rm");
    Ident sS = lid("sm");
    Expr tailS = primBind(new OpE(primop("+#"), List.of(new VarArg(rS), new LitArg(intLit("1"))),
        INTS, null), sS, boxIntResult(sS));
    Bind modAdd = fun(gid("u", "MQ", "modAdd"), List.of(lb(aS, LIFTED), lb(bS, LIFTED)), LIFTED,
        new CaseE(new App(modS, List.of(new VarArg(aS), new VarArg(bS))), lb(lid("mcb2"), LIFTED),
            algAlt(), List.of(new Alt("data", IHASH, null, List.of(lb(rS, INTS)), tailS))));
    Doc docS =
        docOfUnit("u", "MQ", List.of(new BindGroup(false, List.of(modAdd))), boxCtors(), extS);
    Compiled cS = compileDoc(docS, Map.of(baseStubs.module(), baseStubs));
    Compiled cBse = compileDoc(baseStubs, Map.of(docS.module(), docS));
    checkLoader(cS, "scalar mod caller");
    BytecodeFeatures fS = scanCaller(cS.bytes());
    check("regression scalar modInt site needs no fiber enter",
        fS.fiberEnter() == 0, "fiberEnter=" + fS.fiberEnter());
    check("regression scalar modInt site allocates no boxes",
        fS.newW1() == 0, "NEW Con$W1=" + fS.newW1());
    Map<String, byte[]> filesS = new LinkedHashMap<>();
    filesS.putAll(filesOf(cS.cg().className, cS.bytes(), cS.cg(), cS.order()));
    filesS.putAll(filesOf(cBse.cg().className, cBse.bytes(), cBse.cg(), cBse.order()));
    Info modAddInfo =
        new Linker(filesS).link("MQ", "modAdd", 2, List.of("lifted", "lifted"), List.of("lifted"));
    // Boxed-retention module: the mod case binder stays live.
    Map<String, External> extB = new LinkedHashMap<>();
    Ident modB = gid("ghc-internal", "GHC.Internal.Base", "modInt");
    extB.put(modB.key(), new External(modB, 2, "function", "", List.of(Rep.LIFTED, Rep.LIFTED),
        false));
    Ident aB = lid("amb");
    Ident bB = lid("bmb");
    Ident cbB = lid("mcbb");
    Ident rB = lid("rmb");
    Ident rqB = lid("rq");
    Expr tailB = new CaseE(new App(cbB, List.of()), lb(lid("mrcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(rqB, INTS)), boxIntResult(rqB))));
    Bind modAddB = fun(gid("u", "MQB", "modAddB"), List.of(lb(aB, LIFTED), lb(bB, LIFTED)), LIFTED,
        new CaseE(new App(modB, List.of(new VarArg(aB), new VarArg(bB))), lb(cbB, LIFTED), algAlt(),
            List.of(new Alt("data", IHASH, null, List.of(lb(rB, INTS)), tailB))));
    Doc docB =
        docOfUnit("u", "MQB", List.of(new BindGroup(false, List.of(modAddB))), boxCtors(), extB);
    Compiled cB = compileDoc(docB, Map.of(baseStubs.module(), baseStubs));
    Compiled cBse2 = compileDoc(baseStubs, Map.of(docB.module(), docB));
    checkLoader(cB, "boxed-retention mod caller");
    BytecodeFeatures fB = scanCaller(cB.bytes());
    check("negative live mod binder keeps exactly the call-site box",
        fB.newW1() == 1, "NEW Con$W1=" + fB.newW1());
    Map<String, byte[]> filesB = new LinkedHashMap<>();
    filesB.putAll(filesOf(cB.cg().className, cB.bytes(), cB.cg(), cB.order()));
    filesB.putAll(filesOf(cBse2.cg().className, cBse2.bytes(), cBse2.cg(), cBse2.order()));
    Info modAddBInfo = new Linker(filesB).link("MQB", "modAddB", 2, List.of("lifted", "lifted"),
        List.of("lifted"));
    for (long[] e : MOD_EDGES) {
      long want = Math.floorMod(e[0], e[1]);
      long gotS = unboxW(runRefs(modAddInfo, boxI(e[0]), boxI(e[1])));
      check("positive modInt edge " + e[0] + " " + e[1] + " scalar exact",
          gotS == want + 1, "got=" + gotS + " want=" + (want + 1));
      long gotB = unboxW(runRefs(modAddBInfo, boxI(e[0]), boxI(e[1])));
      check("positive modInt edge " + e[0] + " " + e[1] + " retained exact", gotB == want,
          "got=" + gotB + " want=" + want);
    }
    // Divisor zero fails closed through the imported call (no hang, no wrong
    // value): the stub-free slow path raises instead of returning.
    try {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      f.fuel = 1L << 55;
      if (!f.reserve(4, 64)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.r[0] = boxI(10L);
      f.r[1] = boxI(0L);
      f.pushInfo(Stop.frame(0, 1));
      f.next = modAddInfo;
      int status = pump(f);
      check("negative modInt zero divisor fails closed", status != Abi.DONE,
          "status=" + status);
    } catch (Throwable ex) {
      check("negative modInt zero divisor fails closed", true, "");
    }
  }

  // tdiv n d k e0 = case d of { 0# -> e0; -1# -> k;
  //   _ -> case remInt# n dd of { 0# -> k; _ -> n + d } }.
  // The dividend n is a formal (evaluated), so the -1 arm folds.
  static Bind mkTdiv() {
    Ident go = gid("u", "MG", "tdiv");
    Ident n = lid("tn");
    Ident d = lid("td");
    Ident k = lid("tk");
    Ident e0 = lid("te");
    Ident dd = lid("tdd");
    Ident r = lid("tr");
    Ident nd = lid("tnd");
    Expr cont = primBind(
        new OpE(primop("+#"), List.of(new VarArg(n), new VarArg(d)), INTS, null), nd,
        new App(nd, List.of()));
    Expr remCase = new CaseE(
        new OpE(primop("remInt#"), List.of(new VarArg(n), new VarArg(dd)), INTS, null),
        lb(r, INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new App(k, List.of())),
            new Alt("default", null, null, List.of(), cont)));
    Expr guard = new CaseE(new App(d, List.of()), lb(dd, INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new App(e0, List.of())),
            new Alt("lit", null, intLit("-1"), List.of(), new App(k, List.of())),
            new Alt("default", null, null, List.of(), remCase)));
    return fun(go, List.of(lb(n, INTS), lb(d, INTS), lb(k, INTS), lb(e0, INTS)), INTS, guard);
  }

  static Bind mkInc() {
    Ident f = gid("u", "MGU", "inc");
    Ident a = lid("inca");
    Ident s = lid("incs");
    return fun(f, List.of(lb(a, INTS)), LIFTED, primBind(
        new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(intLit("1"))), INTS, null), s,
        boxIntResult(s)));
  }

  // tdivT d k e0 = let x = inc d in case d of { 0# -> e0; -1# -> k;
  //   _ -> case x of xh -> case remInt# xh dd of { 0# -> k; _ -> xh + d } }.
  // The dividend xh is forced by a nested case inside the default arm, so it
  // is not evaluated on entry to the divisor guard: the -1 arm must stay
  // (dropping it would force a possibly-bottom x on the y == -1 path).
  static Bind mkTdivT(Ident inc) {
    Ident go = gid("u", "MGU", "tdivT");
    Ident d = lid("ttd");
    Ident k = lid("ttk");
    Ident e0 = lid("tte");
    Ident x = lid("ttx");
    Ident xh = lid("ttxh");
    Ident dd = lid("ttdd");
    Ident r = lid("ttr");
    Ident xd = lid("ttxd");
    Expr cont = primBind(
        new OpE(primop("+#"), List.of(new VarArg(xh), new VarArg(d)), INTS, null), xd,
        new App(xd, List.of()));
    Expr remCase = new CaseE(
        new OpE(primop("remInt#"), List.of(new VarArg(xh), new VarArg(dd)), INTS, null),
        lb(r, INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new App(k, List.of())),
            new Alt("default", null, null, List.of(), cont)));
    Expr forceX = new CaseE(new App(x, List.of()), lb(lid("fxcb"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(xh, INTS)), remCase)));
    Expr guard = new CaseE(new App(d, List.of()), lb(dd, INTS), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new App(e0, List.of())),
            new Alt("lit", null, intLit("-1"), List.of(), new App(k, List.of())),
            new Alt("default", null, null, List.of(), forceX)));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(x, LIFTED),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(inc, List.of(new VarArg(d))), LIFTED, false))),
        guard);
    return fun(go, List.of(lb(d, INTS), lb(k, INTS), lb(e0, INTS)), INTS, body);
  }

  static long countNegOneAlts(Expr e) {
    if (e instanceof CaseE c) {
      long n = 0;
      for (Alt a : c.alts()) {
        if ("lit".equals(a.c()) && a.lit() != null && "-1".equals(a.lit().value())) {
          n++;
        }
        n += countNegOneAlts(a.rhs());
      }
      return n + countNegOneAlts(c.scrut());
    }
    if (e instanceof LetE l) {
      long n = countNegOneAlts(l.body());
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += countNegOneAlts(cl.body());
        }
      }
      return n;
    }
    if (e instanceof TickE t) {
      return countNegOneAlts(t.body());
    }
    return 0;
  }

  static long countNegOneInDoc(Doc doc) {
    long n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl) {
            n += countNegOneAlts(cl.body());
          }
        }
      }
    }
    return n;
  }

  static void divGuardCases() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    JstgPass peephole = JstgOpt.forName("peephole-licm");
    // Positive: the dividend is a formal, so the -1 arm folds.
    Doc docT = docOfUnit("u", "MG", List.of(new BindGroup(false, List.of(mkTdiv()))), Map.of(),
        Map.of());
    OptCtx ctxT = new OptCtx();
    Doc optT = JstgOpt.runPasses(docT, List.of(peephole), ctxT);
    long rewroteT = ctxT.statsFor("peephole-licm").counters()
        .getOrDefault("rewrote/div-neg-one-guard-fold", 0L);
    check("regression divisor guard -1 arm folds with evaluated dividend",
        rewroteT == 1, "rewrote=" + rewroteT);
    check("regression folded guard keeps the zero arm",
        countNegOneInDoc(optT) == 0, "negOneAlts=" + countNegOneInDoc(optT));
    Compiled cT = compileDoc(optT, Map.of());
    checkLoader(cT, "folded div guard");
    Map<String, byte[]> filesT = new LinkedHashMap<>();
    filesT.putAll(filesOf(cT.cg().className, cT.bytes(), cT.cg(), cT.order()));
    Info tdiv = new Linker(filesT).link("MG", "tdiv", 4,
        List.of("int", "int", "int", "int"), List.of("int"));
    long[][] edges = {{10, 3, 100, 200}, {-10, 3, 100, 200}, {10, -3, 100, 200},
        {-10, -3, 100, 200}, {9, 3, 100, 200}, {10, -1, 100, 200}, {10, 1, 100, 200},
        {10, 0, 100, 200}, {0, 7, 100, 200}, {7, 7, 100, 200}, {-7, -7, 100, 200}};
    for (long[] q : edges) {
      long want = q[1] == 0 ? q[3] : (q[0] % q[1] == 0 ? q[2] : q[0] + q[1]);
      long got = runInts(tdiv, q[0], q[1], q[2], q[3]);
      check("positive div guard edge " + q[0] + " " + q[1] + " exact", got == want,
          "got=" + got + " want=" + want);
    }
    // Negative: a let-bound thunk dividend keeps the guard.
    Bind inc = mkInc();
    Doc docU = docOfUnit("u", "MGU",
        List.of(new BindGroup(false, List.of(inc, mkTdivT(inc.binder().id())))), boxCtors(),
        Map.of());
    OptCtx ctxU = new OptCtx();
    Doc optU = JstgOpt.runPasses(docU, List.of(peephole), ctxU);
    long rewroteU = ctxU.statsFor("peephole-licm").counters()
        .getOrDefault("rewrote/div-neg-one-guard-fold", 0L);
    check("negative thunk dividend keeps the divisor guard", rewroteU == 0,
        "rewrote=" + rewroteU);
    check("negative thunk dividend keeps the minus-one arm",
        countNegOneInDoc(optU) >= 1, "negOneAlts=" + countNegOneInDoc(optU));
    Compiled cU = compileDoc(optU, Map.of());
    checkLoader(cU, "retained div guard");
    Map<String, byte[]> filesU = new LinkedHashMap<>();
    filesU.putAll(filesOf(cU.cg().className, cU.bytes(), cU.cg(), cU.order()));
    Info tdivT = new Linker(filesU).link("MGU", "tdivT", 3,
        List.of("int", "int", "int"), List.of("int"));
    long[][] edgesU = {{9, 3, 100, 200}, {10, 3, 100, 200}, {10, 0, 100, 200}, {0, 5, 100, 200}};
    for (long[] q : edgesU) {
      long x = q[0] + 1;
      long want = q[0] == 0 ? q[3] : (x % q[0] == 0 ? q[2] : x + q[0]);
      long got = runInts(tdivT, q[0], q[2], q[3]);
      check("positive thunk guard edge " + q[0] + " exact", got == want,
          "got=" + got + " want=" + want);
    }
  }

  // Local-forwarder leg mirroring the benchmark wrappers (Main.wrapPop =
  // \a -> $fBitsWord64_$cpopCount a): the forwarder hop must collapse to
  // the boot call, which then scalarizes exactly like the direct site.
  static void forwardedWordBitCases() throws Exception {
    System.setProperty("ghcjvm.codegen.importBootstrapForce", "true");
    Doc stubs = stubModule("ghc-internal", "GHC.Internal.Word", POP, CLZ, CTZ, SWP);
    Ident pop = gid("ghc-internal", "GHC.Internal.Word", POP);
    Ident fwd = gid("u", "MF", "myPop");
    Ident fa = lid("fwa");
    Bind fwdB = fun(fwd, List.of(lb(fa, LIFTED)), LIFTED,
        new App(pop, List.of(new VarArg(fa))));
    Map<String, External> ext = new LinkedHashMap<>();
    ext.put(pop.key(), new External(pop, 1, "function", "", LIFTED, false));
    Ident y = lid("fwy");
    Ident p = lid("fwp");
    Ident s = lid("fws");
    Expr tail = primBind(
        new OpE(primop("+#"), List.of(new VarArg(p), new LitArg(intLit("1"))), INTS, null),
        s, boxIntResult(s));
    Bind sumF = fun(gid("u", "MF", "sumF"), List.of(lb(y, LIFTED)), LIFTED,
        new CaseE(new App(fwd, List.of(new VarArg(y))), lb(lid("fwcb"), LIFTED), algAlt(),
            List.of(new Alt("data", IHASH, null, List.of(lb(p, INTS)), tail))));
    Doc doc = docOfUnit("u", "MF", List.of(new BindGroup(false, List.of(fwdB, sumF))),
        boxCtors(), ext);
    JstgPass forwarder = JstgOpt.forName("forwarder-call-through");
    OptCtx ctx = new OptCtx();
    Doc opt = JstgOpt.runPasses(doc, List.of(forwarder), ctx);
    long rewrote = ctx.statsFor("forwarder-call-through").counters()
        .getOrDefault("rewrote/forward-call", 0L);
    check("regression local word-bit forwarder retargets to the boot call", rewrote >= 1,
        "rewrote=" + rewrote);
    Compiled cS = compileDoc(opt, Map.of(stubs.module(), stubs));
    Compiled cW = compileDoc(stubs, Map.of(opt.module(), opt));
    checkLoader(cS, "forwarded pop caller");
    checkLoader(cW, "word stubs");
    BytecodeFeatures fS = scanCaller(cS.bytes());
    check("regression forwarded popCount site keeps the Long fast path", fS.bitCount() >= 1,
        "bitCount-family=" + fS.bitCount());
    check("regression forwarded popCount site needs no fiber enter", fS.fiberEnter() == 0,
        "fiberEnter=" + fS.fiberEnter());
    // The retained forwarder definition keeps its boxing tail call (one
    // NEW); the retargeted call site itself must need no box: some
    // $direct method uses the Long fast path with zero NEW.
    check("regression forwarded definition keeps one box", fS.newW1() == 1,
        "NEW Con$W1=" + fS.newW1());
    boolean scalarSite = false;
    for (MethodFeatures mf : scanMethods(cS.bytes())) {
      if (mf.bitCount() >= 1 && mf.newW1() == 0) {
        scalarSite = true;
      }
    }
    check("regression forwarded popCount call site needs no box", scalarSite, "");
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.putAll(filesOf(cS.cg().className, cS.bytes(), cS.cg(), cS.order()));
    files.putAll(filesOf(cW.cg().className, cW.bytes(), cW.cg(), cW.order()));
    Info sumFInfo = new Linker(files).link("MF", "sumF", 1, List.of("lifted"), List.of("lifted"));
    for (long w : EDGES) {
      long want = (long) Long.bitCount(w) + 1;
      long got = unboxW(runRefs(sumFInfo, boxW64(w)));
      check("positive forwarded popCount edge " + w + " exact", got == want,
          "got=" + got + " want=" + want);
    }
  }

  public static int run() throws Exception {
    wordBitCases();
    baseArithCases();
    divGuardCases();
    forwardedWordBitCases();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("call-site-scalar-result-cases ok");
  }
}
