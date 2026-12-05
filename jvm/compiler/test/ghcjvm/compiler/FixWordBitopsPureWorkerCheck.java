// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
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
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.MethodModel;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Triad for the default-only {@code data} case fix in the pure worker.
 *
 * <p>A {@code case} over a lifted scrutinee that carries no {@code data}
 * alternatives (only {@code __DEFAULT}, as strictness driving produces)
 * used to fail lowering with {@code pure worker: data case needs an
 * alternative} in both the single-lane ({@code dataCase}) and multi-lane
 * ({@code multiDataCase}) paths. The direct worker already handled that
 * shape by binding and lowering the default arm, refusing only when no
 * default exists; the pure worker now mirrors it, refusing only the
 * alternative-less case. No workload, module, or symbol is recognized:
 * every gate keys on alternative counts and binder lanes.
 *
 * <ul>
 *   <li>Regression: default-only data cases (live binder and void binder,
 *   single-lane and multi-lane) compile, verify, and execute exactly;
 *   they failed before the fix.</li>
 *   <li>Positive (+): the neighboring single-data paths (one data arm
 *   with and without a default) and the direct 64-bit count path keep
 *   compiling, verifying, and executing exactly.</li>
 *   <li>Negative (-): the alternative-less data case still refuses
 *   deterministically with no crash or hang.</li>
 * </ul>
 */
public final class FixWordBitopsPureWorkerCheck {
  private FixWordBitopsPureWorkerCheck() {}

  static final List<String> FAILURES = new ArrayList<>();
  static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  static final List<Rep> INTS = List.of(Rep.INT);
  static final List<Rep> WORD64S = List.of(Rep.WORD64);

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
    m.put("ord", ord);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", null, null, "v", name, null, ord++);
  }

  static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  static Ident tyconIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "tycon", unit, module, "t", name, null, -1);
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

  static final Ident W64 = conIdent("ghc-internal", "GHC.Internal.Word", "W64#");
  static final Ident IHASH = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  static final Ident PAIR = conIdent("ghc-prim", "GHC.Prim", "(#,#)");
  static final Ident PAIR_TY = tyconIdent("ghc-prim", "GHC.Prim", "(#,#)");

  static Map<String, Constructor> boxCtors() {
    Map<String, Constructor> c = new LinkedHashMap<>();
    c.put(W64.key(), new Constructor(W64, null, 1, 1, WORD64S, null));
    c.put(IHASH.key(), new Constructor(IHASH, null, 1, 1, INTS, null));
    return c;
  }

  static Doc docOfUnit(String unit, String module, List<BindGroup> groups,
      Map<String, Constructor> ctors) {
    return new Doc(unit, module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), Map.<String, External>of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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
      check("regression " + what + " passes the verifying loader", true, "");
    } catch (Loader.Rejected rej) {
      check("regression " + what + " passes the verifying loader", false, String.valueOf(rej));
    }
  }

  static final Map<String, Map<String, byte[]>> LINKED = new LinkedHashMap<>();

  static Map<String, byte[]> filesOf(String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json", cg.manifest(order).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  static Info linkEntry(String module, String entry, List<String> args, List<String> res)
      throws Exception {
    return new Linker(LINKED.values().stream().reduce(new LinkedHashMap<>(),
        (a, b) -> {
          a.putAll(b);
          return a;
        })).link(module, entry, args.size(), args, res);
  }

  static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  static Object boxW64(long w) {
    return boxW64Tag(w, 1);
  }

  // Same W64# family, non-1 tag: exercises the default arm of a
  // one-data-plus-default case (both single-constructor test boxes share
  // tag 1, so an I# box cannot discriminate the arms by tag).
  static Object boxW64Tag(long w, int tag) {
    return Con.make(Info.constructor("T:W64#", tag, new byte[] {Abi.REP_WORD}), new long[] {w},
        new Object[0]);
  }

  static Object boxI(long i) {
    return Con.make(Info.constructor("T:I#", 1, new byte[] {Abi.REP_WORD}), new long[] {i},
        new Object[0]);
  }

  static long unboxW(Object box) {
    if (box instanceof Con.W1 w1) {
      return w1.w0;
    }
    throw new IllegalStateException("not a W1: " + box);
  }

  static Object runRefs(Info entry, Object ref) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.r[0] = ref;
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  static boolean hasWorker(byte[] bytes, String infix) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().contains(infix)) {
        return true;
      }
    }
    return false;
  }

  static Bind mkDriver(Ident name, Ident tgt, List<Rep> resultReps) {
    Ident w = lid("gdW");
    return fun(name, List.of(lb(w, LIFTED)), resultReps,
        new App(tgt, List.of(new VarArg(w))));
  }

  static final List<Rep> WORDS = List.of(Rep.WORD);

  // I# (word2Int# (popCnt64# s)): WORD result per the primop spec, converted
  // explicitly (a bare WORD64S result refuses with a lane mismatch).
  static Expr popBox(String tag, Ident s) {
    Ident r = lid(tag + "R");
    Ident ri = lid(tag + "RI");
    Ident bx = lid(tag + "BX");
    Expr boxed = new LetE(false, false,
        List.of(new Bind(lb(bx, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(ri)), List.of()))),
        new App(bx, List.of()));
    Expr conv = new CaseE(new OpE(primop("word2Int#"), List.of(new VarArg(r)), INTS, null),
        lb(ri, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxed)));
    return new CaseE(new OpE(primop("popCnt64#"), List.of(new VarArg(s)), WORDS, null),
        lb(r, WORDS), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), conv)));
  }

  // Eager unboxing driver: case w of { W64# x -> tgt x } feeds an unboxed
  // target from a lifted entry point. The driver itself stays eager (a case
  // over a lazy formal never enters a worker); the target keeps its worker.
  static Bind mkUnboxDriver(Ident name, Ident tgt) {
    Ident w = lid("udW");
    Ident x = lid("udX");
    Expr body = new CaseE(new App(w, List.of()), lb(lid("udCB"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(x, WORD64S)),
            new App(tgt, List.of(new VarArg(x))))));
    return fun(name, List.of(lb(w, LIFTED)), LIFTED, body);
  }

  // f x = case (W64# x) of b { __DEFAULT -> case b of { W64 s -> I#(popcount s) } }:
  // default-only with a live binder. The ConE scrutinee is evaluated (a case
  // over a lazy formal never enters a worker, so admission would keep it
  // $direct and never exercise PureWorkerLowering.dataCase); the primop
  // body keeps the leaf $pure verdict with a provable value lane.
  static Bind mkLiveDefaultOnly(Ident f) {
    Ident x = lid("ldA");
    Ident b = lid("ldB");
    Ident s = lid("ldS");
    Expr box = new ConE(W64, List.of(new VarArg(x)), List.of(WORD64S));
    Expr inner = new CaseE(new App(b, List.of()), lb(lid("ldCB"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(s, WORD64S)), popBox("ld", s))));
    Expr body = new CaseE(box, lb(b, LIFTED), algAlt(),
        List.of(new Alt("default", null, null, List.of(), inner)));
    return fun(f, List.of(lb(x, WORD64S)), LIFTED, body);
  }

  // g x = case (W64# x) of _ { __DEFAULT -> I# 41 }: default-only, binder absent.
  static Bind mkVoidDefaultOnly(Ident g) {
    Ident x = lid("vdA");
    Ident u = lid("vdU");
    Expr box = new ConE(W64, List.of(new VarArg(x)), List.of(WORD64S));
    Expr body = new CaseE(box, lb(u, List.of()), algAlt(),
        List.of(new Alt("default", null, null, List.of(),
            boxIntConst("41", lid("vdT")))));
    return fun(g, List.of(lb(x, WORD64S)), LIFTED, body);
  }

  static void regressionSingleLane() throws Exception {
    Ident f = gid("u", "FxdLive", "f");
    Ident go = gid("u", "FxdLive", "go");
    List<Bind> binds = new ArrayList<>();
    binds.add(mkLiveDefaultOnly(f));
    binds.add(mkUnboxDriver(go, f));
    Doc doc = docOfUnit("u", "FxdLive", List.of(new BindGroup(false, binds)), boxCtors());
    Compiled c;
    try {
      c = compileDoc(doc, null);
    } catch (Codegen.Failure e) {
      check("regression single-lane default-only compiles", false, String.valueOf(e.getMessage()));
      return;
    }
    check("regression single-lane default-only compiles", true, "");
    checkLoader(c, "single-lane default-only");
    check("regression single-lane default-only emits a worker",
        hasWorker(c.bytes(), "$pure"), "no $pure method");
    Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
    LINKED.put("live", files);
    for (long w : new long[] {0L, 1L, -1L, 0x0123456789ABCDEFL, Long.MIN_VALUE}) {
      Object out = runRefs(linkEntry("FxdLive", "go", List.of("lifted"), List.of("lifted")),
          boxW64(w));
      check("regression single-lane default-only live binder exact",
          unboxW(out) == Long.bitCount(w), "w=" + w + " got=" + unboxW(out));
    }
    System.out.println("ok said: single-lane default-only exact");
  }

  static void regressionVoidBinder() throws Exception {
    Ident g = gid("u", "FxdVoid", "g");
    Ident go = gid("u", "FxdVoid", "go");
    List<Bind> binds = new ArrayList<>();
    binds.add(mkVoidDefaultOnly(g));
    binds.add(mkUnboxDriver(go, g));
    Doc doc = docOfUnit("u", "FxdVoid", List.of(new BindGroup(false, binds)), boxCtors());
    Compiled c;
    try {
      c = compileDoc(doc, null);
    } catch (Codegen.Failure e) {
      check("regression void-binder default-only compiles", false, String.valueOf(e.getMessage()));
      return;
    }
    check("regression void-binder default-only compiles", true, "");
    checkLoader(c, "void-binder default-only");
    check("regression void-binder default-only emits a worker",
        hasWorker(c.bytes(), "$pure"), "no $pure method");
    Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
    LINKED.put("vbid", files);
    for (long w : new long[] {0L, 42L, -1L}) {
      Object out = runRefs(linkEntry("FxdVoid", "go", List.of("lifted"), List.of("lifted")),
          boxW64(w));
      check("regression void-binder default-only exact", unboxW(out) == 41L,
          "w=" + w + " got=" + unboxW(out));
    }
    System.out.println("ok said: void-binder default-only exact");
  }

  static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }

  static Expr primBind(OpE op, Ident b, Expr body) {
    return new CaseE(op, lb(b, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), body)));
  }

  static Expr boxIntConst(String v, Ident t) {
    return new LetE(false, false,
        List.of(new Bind(lb(t, LIFTED),
            new ConRhs("none", IHASH, List.of(new LitArg(intLit(v))), List.of()))),
        new App(t, List.of()));
  }

  static void regressionMultiLane() throws Exception {
    // w x = case (W64# x) of b { __DEFAULT -> (# 3, 4 #) }: default-only in
    // a two-lane worker. The ConE scrutinee is evaluated (a case over a
    // lazy formal never multi-admits, so admission would keep it $direct
    // and never exercise PureWorkerLowering.multiDataCase); the driver
    // unboxes and folds the carrier to a single box.
    Ident w = gid("u", "FxdMulti", "w");
    Ident go = gid("u", "FxdMulti", "go");
    Ident x = lid("mlX");
    Ident u = lid("mlU");
    Expr tuple = new ConE(PAIR,
        List.of(new LitArg(intLit("3")), new LitArg(intLit("4"))),
        List.of(List.of(Rep.INT), List.of(Rep.INT)));
    Expr box = new ConE(W64, List.of(new VarArg(x)), List.of(WORD64S));
    Expr wbody = new CaseE(box, lb(u, LIFTED),
        new AltType("alg", 0, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(), tuple)));
    Bind wb = fun(w, List.of(lb(x, WORD64S)), List.of(Rep.INT, Rep.INT), wbody);
    Ident p = lid("mlP");
    Ident q = lid("mlQ");
    Ident r = lid("mlR");
    Ident b = lid("mlB");
    Ident gw = lid("mlGW");
    Ident gx = lid("mlGX");
    Ident zb = lid("mlZB");
    // The fold adds the two carrier lanes; the prim case binds the sum,
    // which the box then captures.
    Expr fold = new CaseE(new OpE(primop("+#"), List.of(new VarArg(p), new VarArg(q)), INTS, null),
        lb(r, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxIntConstFrom(r, b))));
    Expr ginner = new CaseE(new App(w, List.of(new VarArg(gx))), lb(zb, List.of(Rep.INT, Rep.INT)),
        new AltType("multi", 2, null, null),
        List.of(new Alt("data", PAIR, null, List.of(lb(p, INTS), lb(q, INTS)), fold)));
    Expr gbody = new CaseE(new App(gw, List.of()), lb(lid("mlCB"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(gx, WORD64S)), ginner)));
    Bind gb = fun(go, List.of(lb(gw, LIFTED)), LIFTED, gbody);
    Map<String, Constructor> ctors = boxCtors();
    ctors.put(PAIR.key(),
        new Constructor(PAIR, PAIR_TY, 1, 2, List.of(Rep.INT, Rep.INT), "tuple"));
    List<Bind> binds = new ArrayList<>();
    binds.add(wb);
    binds.add(gb);
    Doc doc = docOfUnit("u", "FxdMulti", List.of(new BindGroup(false, binds)), ctors);
    Compiled c;
    try {
      c = compileDoc(doc, null);
    } catch (Codegen.Failure e) {
      check("regression multi-lane default-only compiles", false, String.valueOf(e.getMessage()));
      return;
    }
    check("regression multi-lane default-only compiles", true, "");
    checkLoader(c, "multi-lane default-only");
    check("regression multi-lane default-only emits a multi worker",
        hasWorker(c.bytes(), "$unboxed") || hasWorker(c.bytes(), "$pureRec"),
        "no $unboxed/$pureRec method");
    Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
    LINKED.put("multi", files);
    Object out = runRefs(linkEntry("FxdMulti", "go", List.of("lifted"), List.of("lifted")),
        boxW64(9L));
    check("regression multi-lane default-only exact", unboxW(out) == 7L,
        "got=" + unboxW(out));
    System.out.println("ok said: multi-lane default-only exact");
  }

  static Expr boxIntConstFrom(Ident r, Ident b) {
    return new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(r)), List.of()))),
        new App(b, List.of()));
  }

  static void negativeAltLess() {
    // case a of {} over lifted: no alternative at all must stay refused.
    Ident h = gid("u", "FxdNeg", "h");
    Ident a = lid("ngA");
    Ident b = lid("ngB");
    Expr body = new CaseE(new App(a, List.of()), lb(b, LIFTED), algAlt(), List.of());
    Bind bind = fun(h, List.of(lb(a, LIFTED)), LIFTED, body);
    Doc doc = docOfUnit("u", "FxdNeg", List.of(new BindGroup(false, List.of(bind))), boxCtors());
    try {
      Compiled c = compileDoc(doc, null);
      check("negative alternative-less data case refuses", false,
          "compiled with " + c.bytes().length + " bytes");
    } catch (Codegen.Failure e) {
      check("negative alternative-less data case refuses",
          String.valueOf(e.getMessage()).contains("needs an alternative"),
          String.valueOf(e.getMessage()));
    } catch (IllegalStateException e) {
      check("negative alternative-less data case refuses", true,
          "admission refused: " + String.valueOf(e.getMessage()));
    } catch (Exception e) {
      check("negative alternative-less data case refuses", false,
          "unexpected: " + e);
    }
    System.out.println("ok said: alternative-less refusal fail-closed");
  }

  static void positiveNeighbors() throws Exception {
    // One data arm plus a default: tag dispatch must reach both arms.
    Ident d1 = gid("u", "FxdNb", "d1");
    Ident w1 = lid("nbW1");
    Expr rhs1 = boxIntConst("11", lid("nb1"));
    Expr rhs2 = boxIntConst("22", lid("nb2"));
    Expr body1 = new CaseE(new App(w1, List.of()), lb(lid("nbB1"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(lid("nbF"), WORD64S)), rhs1),
            new Alt("default", null, null, List.of(), rhs2)));
    // Single data arm, no default: the fast path must stay exact.
    Ident d2 = gid("u", "FxdNb", "d2");
    Ident w2 = lid("nbW2");
    Expr body2 = new CaseE(new App(w2, List.of()), lb(lid("nbB2"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(lid("nbG"), WORD64S)),
            boxIntConst("33", lid("nb3")))));
    // Direct 64-bit count shape from the failing family: exact counts.
    Ident p = gid("u", "FxdNb", "pop");
    Ident w3 = lid("nbW3");
    Ident pw = lid("nbPW");
    Ident pr = lid("nbPR");
    Ident pb = lid("nbPB");
    Expr popBody = new CaseE(new App(w3, List.of()), lb(lid("nbB3"), LIFTED), algAlt(),
        List.of(new Alt("data", W64, null, List.of(lb(pw, WORD64S)), popBox("nb", pw)),
            new Alt("default", null, null, List.of(), boxIntConst("-1", lid("nbT")))));
    List<Bind> binds = new ArrayList<>();
    binds.add(fun(d1, List.of(lb(w1, LIFTED)), LIFTED, body1));
    binds.add(fun(d2, List.of(lb(w2, LIFTED)), LIFTED, body2));
    binds.add(fun(p, List.of(lb(w3, LIFTED)), LIFTED, popBody));
    binds.add(mkDriver(gid("u", "FxdNb", "go1"), d1, LIFTED));
    binds.add(mkDriver(gid("u", "FxdNb", "go2"), d2, LIFTED));
    binds.add(mkDriver(gid("u", "FxdNb", "goPop"), p, LIFTED));
    Doc doc = docOfUnit("u", "FxdNb", List.of(new BindGroup(false, binds)), boxCtors());
    Compiled c;
    try {
      c = compileDoc(doc, null);
    } catch (Codegen.Failure e) {
      check("positive neighboring data paths compile", false, String.valueOf(e.getMessage()));
      return;
    }
    check("positive neighboring data paths compile", true, "");
    checkLoader(c, "neighboring data paths");
    Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
    LINKED.put("nb", files);
    Object hit = runRefs(linkEntry("FxdNb", "go1", List.of("lifted"), List.of("lifted")),
        boxW64(5L));
    check("positive one-data-plus-default data arm exact", unboxW(hit) == 11L,
        "got=" + unboxW(hit));
    Object miss = runRefs(linkEntry("FxdNb", "go1", List.of("lifted"), List.of("lifted")),
        boxW64Tag(7L, 2));
    check("positive one-data-plus-default default arm exact", unboxW(miss) == 22L,
        "got=" + unboxW(miss));
    Object fast = runRefs(linkEntry("FxdNb", "go2", List.of("lifted"), List.of("lifted")),
        boxW64(5L));
    check("positive single-data fast path exact", unboxW(fast) == 33L, "got=" + unboxW(fast));
    for (long wd : new long[] {0L, 1L, 0x8000000000000000L, -1L, 0x0123456789ABCDEFL}) {
      Object pc = runRefs(linkEntry("FxdNb", "goPop", List.of("lifted"), List.of("lifted")),
          boxW64(wd));
      check("positive direct count exact", unboxW(pc) == (long) Long.bitCount(wd),
          "w=" + wd + " got=" + unboxW(pc));
    }
    System.out.println("ok said: neighboring data paths exact");
  }

  public static int run() {
    FAILURES.clear();
    LINKED.clear();
    try {
      regressionSingleLane();
    } catch (Exception e) {
      check("regression single-lane default-only compiles", false, String.valueOf(e));
    }
    try {
      regressionVoidBinder();
    } catch (Exception e) {
      check("regression void-binder default-only compiles", false, String.valueOf(e));
    }
    try {
      regressionMultiLane();
    } catch (Exception e) {
      check("regression multi-lane default-only compiles", false, String.valueOf(e));
    }
    negativeAltLess();
    try {
      positiveNeighbors();
    } catch (Exception e) {
      check("positive neighboring data paths compile", false, String.valueOf(e));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("fix-wordbitops-pureworker-cases ok");
  }
}
