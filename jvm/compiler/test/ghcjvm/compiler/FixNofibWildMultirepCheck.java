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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.DemandThunkElisionPass;
import ghcjvm.compiler.opt.OptCtx;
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
 * Triad for the NoFib wild-multirep link fix in {@link DemandThunkElisionPass}.
 *
 * <p>A strict call site over an unboxed-tuple scrutinee (NoFib {@code
 * imaginary/paraffins} {@code Main.$w$wloop}: {@code case ($wradical_generator
 * wild2) of wild3 [int, lifted, int, unlifted] { (#,,,#) ... }}) was wrapped
 * by the strict-actual prefetch with the site binder reused on a fresh {@code
 * poly} single-default case. The wrapper binds a multi-rep binder to a lifted
 * value, which no lowering supports: the legacy dispatch binds every non-void
 * case binder, so {@code Codegen.Method.bind} threw {@code binder wild3#4 has
 * several representations} and the module refused at link. A single word-lane
 * binder reused the same way would instead store a reference into a word slot
 * (a downstream verifier fault). The wrapper binder is always dead (the inner
 * site rebinds the same key and the binder is not in scope in its own
 * scrutinee), so declining the prefetch on unbindable binders loses no
 * semantics: the site keeps its dedicated lowering.
 *
 * <ul>
 *   <li>Regression: multi-rep and word-lane sites are no longer wrapped;
 *   the pass output compiles, verifies, and executes exactly. Both shapes
 *   failed before the fix (link refusal / loader rejection).</li>
 *   <li>Positive (+): single-lifted and void binders are still prefetched
 *   (the optimization is intact on healthy shapes) and execute exactly.</li>
 *   <li>Negative (-): a hand-built invalid {@code poly} case with a
 *   multi-rep binder still refuses deterministically at the backstop, and
 *   unprefetchable actuals stay unwrapped.</li>
 * </ul>
 */
public final class FixNofibWildMultirepCheck {
  private FixNofibWildMultirepCheck() {}

  static final List<String> FAILURES = new ArrayList<>();
  static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  static final List<Rep> INTS = List.of(Rep.INT);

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

  static AltType polyAlt() {
    return new AltType("poly", 0, null, null);
  }

  static AltType multiAlt(int arity) {
    return new AltType("multi", arity, null, null);
  }

  static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }

  static final Ident IHASH = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  static final Ident PAIR = conIdent("ghc-prim", "GHC.Prim", "(#,#)");
  static final Ident PAIR_TY = conIdent("ghc-prim", "GHC.Prim", "(#,#)");

  static Map<String, Constructor> boxCtors() {
    Map<String, Constructor> c = new LinkedHashMap<>();
    c.put(IHASH.key(), new Constructor(IHASH, null, 1, 1, INTS, null));
    return c;
  }

  static Map<String, Constructor> pairCtors() {
    Map<String, Constructor> c = boxCtors();
    c.put(PAIR.key(), new Constructor(PAIR, PAIR_TY, 1, 2, List.of(Rep.INT, Rep.INT), "tuple"));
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
      check("loader accepts " + what, true, "");
    } catch (Loader.Rejected rej) {
      check("loader accepts " + what, false, String.valueOf(rej));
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

  static Object boxI(long i) {
    return Con.make(Info.constructor("T:I#", 1, new byte[] {Abi.REP_WORD}), new long[] {i},
        new Object[0]);
  }

  static long unboxI(Object box) {
    if (box instanceof Con c) {
      return c.word0();
    }
    throw new IllegalStateException("not a Con: " + box);
  }

  static Bind mkDriver(Ident name, Ident tgt) {
    Ident w = lid("gdW");
    return fun(name, List.of(lb(w, LIFTED)), LIFTED, new App(tgt, List.of(new VarArg(w))));
  }

  static Expr boxIntOf(Ident r, Ident b) {
    return new LetE(false, false,
        List.of(new Bind(lb(b, LIFTED),
            new ConRhs("none", IHASH, List.of(new VarArg(r)), List.of()))),
        new App(b, List.of()));
  }

  static Expr boxIntConst(String v, Ident t) {
    return new LetE(false, false,
        List.of(new Bind(lb(t, LIFTED),
            new ConRhs("none", IHASH, List.of(new LitArg(intLit(v))), List.of()))),
        new App(t, List.of()));
  }

  /** True when a {@code poly} case directly wraps a {@code multi} case. */
  static boolean hasPolyWrappedMulti(Expr e) {
    if (e instanceof CaseE c) {
      if (c.altType() != null && "poly".equals(c.altType().t()) && c.alts() != null) {
        for (Alt a : c.alts()) {
          if (a != null && "default".equals(a.c()) && a.rhs() instanceof CaseE inner
              && inner.altType() != null && "multi".equals(inner.altType().t())) {
            return true;
          }
        }
      }
      if (containsPolyWrappedMulti(c.scrut())) {
        return true;
      }
      if (c.alts() != null) {
        for (Alt a : c.alts()) {
          if (a != null && containsPolyWrappedMulti(a.rhs())) {
            return true;
          }
        }
      }
      return false;
    }
    return containsPolyWrappedMulti(e);
  }

  static boolean containsPolyWrappedMulti(Expr e) {
    if (e == null) {
      return false;
    }
    if (e instanceof CaseE) {
      return hasPolyWrappedMulti(e);
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && containsPolyWrappedMulti(c.body())) {
          return true;
        }
      }
      return containsPolyWrappedMulti(l.body());
    }
    return false;
  }

  static boolean hasWordLanePolyBinder(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && polyBinderWordBad(c.body())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  static boolean polyBinderWordBad(Expr e) {
    if (e instanceof CaseE c) {
      if (c.altType() != null && "poly".equals(c.altType().t()) && c.binder() != null
          && c.binder().reps() != null && c.binder().reps().size() == 1) {
        Rep r = c.binder().reps().get(0);
        if (r != null && !r.isVoid() && !r.isRef()) {
          return true;
        }
      }
      if (c.scrut() != null && polyBinderWordBad(c.scrut())) {
        return true;
      }
      if (c.alts() != null) {
        for (Alt a : c.alts()) {
          if (a != null && a.rhs() != null && polyBinderWordBad(a.rhs())) {
            return true;
          }
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && polyBinderWordBad(c.body())) {
          return true;
        }
      }
      return polyBinderWordBad(l.body());
    }
    return false;
  }

  /** True when any {@code poly} case in the document carries a multi-rep binder. */
  static boolean hasMultiRepPolyBinder(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && polyBinderBad(c.body())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  static boolean polyBinderBad(Expr e) {
    if (e instanceof CaseE c) {
      if (c.altType() != null && "poly".equals(c.altType().t()) && c.binder() != null
          && c.binder().reps() != null && c.binder().reps().size() > 1) {
        return true;
      }
      if (c.scrut() != null && polyBinderBad(c.scrut())) {
        return true;
      }
      if (c.alts() != null) {
        for (Alt a : c.alts()) {
          if (a != null && a.rhs() != null && polyBinderBad(a.rhs())) {
            return true;
          }
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && polyBinderBad(c.body())) {
          return true;
        }
      }
      return polyBinderBad(l.body());
    }
    return false;
  }

  static int countWrappers(Expr e) {
    if (e instanceof CaseE c) {
      int n = ("poly".equals(c.altType() == null ? null : c.altType().t())
          && c.scrut() instanceof App s && s.args().isEmpty()) ? 1 : 0;
      if (c.alts() != null) {
        for (Alt a : c.alts()) {
          if (a != null && a.rhs() != null) {
            n += countWrappers(a.rhs());
          }
        }
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          n += countWrappers(c.body());
        }
      }
      return n + countWrappers(l.body());
    }
    return 0;
  }

  static DemandThunkElisionPass.StrictSig lazySig(int arity, int pos) {
    return new DemandThunkElisionPass.StrictSig(arity, Map.of(pos, DemandThunkElisionPass.Kind.LAZY_S));
  }

  static Doc runPass(Doc doc, Map<String, DemandThunkElisionPass.StrictSig> env) {
    return new DemandThunkElisionPass(env).apply(new OptCtx(), doc);
  }

  static Expr bodyOf(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && name.equals(b.binder().id().name())) {
            return c.body();
          }
        }
      }
    }
    return null;
  }

  // A minimized paraffins $w$wloop: a strict call returning an unboxed pair.
  // mk y = case 3# of _ { __DEFAULT -> (# 3#, 4# #) } (2-tuple stands in for
  // the 4-tuple; any multi-rep binder triggers the same legacy-bind refusal).
  // The body deliberately never cases the formal: a nullary formal scrutinee
  // would derive ENTRY strictness and overwrite the injected LAZY_S fact the
  // prefetch needs, so the reproducer would not fire even pre-fix.
  static Bind mkPair(Ident mk, Ident y) {
    Ident u = lid("mkU");
    Expr tuple = new ConE(PAIR, List.of(new LitArg(intLit("3")), new LitArg(intLit("4"))),
        List.of(List.of(Rep.INT), List.of(Rep.INT)));
    Expr body = new CaseE(new LitE(intLit("3")), lb(u, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tuple)));
    return fun(mk, List.of(lb(y, LIFTED)), List.of(Rep.INT, Rep.INT), body);
  }

  static void regressionMultiRep() throws Exception {
    Ident mk = gid("u", "Rgm", "mk");
    Ident go = gid("u", "Rgm", "go");
    Ident run = gid("u", "Rgm", "run");
    Ident y = lid("rgY");
    Ident x = lid("rgX");
    Ident ds = lid("rgDS");
    Ident a = lid("rgA");
    Ident b = lid("rgB");
    Ident r = lid("rgR");
    Ident t = lid("rgT");
    Expr fold = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INTS, null),
        lb(r, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxIntOf(r, t))));
    Expr site = new CaseE(new App(mk, List.of(new VarArg(x))),
        lb(ds, List.of(Rep.INT, Rep.INT)), multiAlt(2),
        List.of(new Alt("data", PAIR, null, List.of(lb(a, INTS), lb(b, INTS)), fold)));
    List<Bind> binds = new ArrayList<>();
    binds.add(mkPair(mk, y));
    binds.add(fun(go, List.of(lb(x, LIFTED)), LIFTED, site));
    binds.add(mkDriver(run, go));
    Doc doc = docOfUnit("u", "Rgm", List.of(new BindGroup(false, binds)), pairCtors());
    Doc out = runPass(doc, Map.of(mk.key(), lazySig(1, 0)));
    Expr goOut = bodyOf(out, "go");
    check("regression multi-rep site keeps its multi lowering",
        goOut != null && !hasMultiRepPolyBinder(out) && !hasWordLanePolyBinder(out),
        "prefetch emitted bad-rep poly binder");
    System.out.println("ok said: multi-rep site keeps its multi lowering");
    Compiled c;
    try {
      c = compileDoc(out, null);
    } catch (Codegen.Failure e) {
      check("regression multi-rep output compiles", false, String.valueOf(e.getMessage()));
      return;
    }
    check("regression multi-rep output compiles", true, "");
    System.out.println("ok said: multi-rep output compiles without several-representations");
    checkLoader(c, "multi-rep output");
    Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
    LINKED.put("rgm", files);
    Object v = runRefs(linkEntry("Rgm", "run", List.of("lifted"), List.of("lifted")), boxI(99L));
    check("regression multi-rep executes exact", unboxI(v) == 7L, "got=" + unboxI(v));
    System.out.println("ok said: multi-rep executes exact");
  }

  // A strict call returning one word lane: the site binder cannot name the
  // lifted actual on a poly wrapper either (reference into a word slot).
  static void regressionWordLane() throws Exception {
    Ident mk = gid("u", "Rgw", "mk");
    Ident go = gid("u", "Rgw", "go");
    Ident run = gid("u", "Rgw", "run");
    Ident y = lid("rwY");
    Ident x = lid("rwX");
    Ident u = lid("rwU");
    Ident b = lid("rwB");
    Ident t = lid("rwT");
    // As above: no formal scrutinee, so the injected LAZY_S survives.
    Expr mkBody = new CaseE(new LitE(intLit("0")), lb(u, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new LitArg(intLit("1")), new LitArg(intLit("2"))),
                INTS, null))));
    Expr site = new CaseE(new App(mk, List.of(new VarArg(x))), lb(b, INTS),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxIntOf(b, t))));
    List<Bind> binds = new ArrayList<>();
    binds.add(fun(mk, List.of(lb(y, LIFTED)), INTS, mkBody));
    binds.add(fun(go, List.of(lb(x, LIFTED)), LIFTED, site));
    binds.add(mkDriver(run, go));
    Doc doc = docOfUnit("u", "Rgw", List.of(new BindGroup(false, binds)), boxCtors());
    Doc out = runPass(doc, Map.of(mk.key(), lazySig(1, 0)));
    Expr goOut = bodyOf(out, "go");
    check("regression word-lane site keeps its prim lowering",
        goOut != null && !hasMultiRepPolyBinder(out) && !hasWordLanePolyBinder(out),
        "prefetch emitted bad-rep word-lane binder");
    System.out.println("ok said: word-lane site keeps its prim lowering");
    Compiled c;
    try {
      c = compileDoc(out, null);
    } catch (Codegen.Failure e) {
      check("regression word-lane output compiles", false, String.valueOf(e.getMessage()));
      return;
    }
    check("regression word-lane output compiles", true, "");
    checkLoader(c, "word-lane output");
    Map<String, byte[]> files = filesOf(c.cg().className, c.bytes(), c.cg(), c.order());
    LINKED.put("rgw", files);
    Object v = runRefs(linkEntry("Rgw", "run", List.of("lifted"), List.of("lifted")), boxI(5L));
    check("regression word-lane executes exact", unboxI(v) == 3L, "got=" + unboxI(v));
    System.out.println("ok said: word-lane executes exact");
  }

  // Healthy single-lifted sites are still prefetched and stay exact.
  static void positiveLifted() throws Exception {
    Ident g = gid("u", "Pos", "g");
    Ident f = gid("u", "Pos", "f");
    Ident go = gid("u", "Pos", "go");
    Ident run = gid("u", "Pos", "run");
    Ident n = lid("poN");
    Ident y = lid("poY");
    Ident x = lid("poX");
    Ident u = lid("poU");
    Ident b = lid("poB");
    Ident v = lid("poV");
    Ident w = lid("poW");
    Ident t = lid("poT");
    // g n = n (entry-strict; never a prefetch callee itself).
    Bind gb = fun(g, List.of(lb(n, INTS)), INTS, new App(n, List.of()));
    // f y = case (g 41#) of _ { __DEFAULT -> y }: not entry-derivable, so
    // the injected LAZY_S signature survives the sweep.
    Expr fbody = new CaseE(new App(g, List.of(new LitArg(intLit("41")))), lb(u, INTS),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(y, List.of()))));
    Bind fb = fun(f, List.of(lb(y, LIFTED)), LIFTED, fbody);
    // go x = case (f x) of b { __DEFAULT -> case b of { I# v -> I# (v +# 1#) } }.
    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(intLit("1"))), INTS, null),
        lb(w, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxIntOf(w, t))));
    Expr inner = new CaseE(new App(b, List.of()), lb(lid("poCB"), LIFTED), algAlt(),
        List.of(new Alt("data", IHASH, null, List.of(lb(v, INTS)), bump)));
    Expr site = new CaseE(new App(f, List.of(new VarArg(x))), lb(b, LIFTED), polyAlt(),
        List.of(new Alt("default", null, null, List.of(), inner)));
    List<Bind> binds = new ArrayList<>();
    binds.add(gb);
    binds.add(fb);
    binds.add(fun(go, List.of(lb(x, LIFTED)), LIFTED, site));
    binds.add(mkDriver(run, go));
    Doc doc = docOfUnit("u", "Pos", List.of(new BindGroup(false, binds)), boxCtors());
    Doc out = runPass(doc, Map.of(f.key(), lazySig(1, 0)));
    Expr goOut = bodyOf(out, "go");
    check("positive lifted site still prefetched",
        goOut != null && goOut instanceof CaseE c && "poly".equals(c.altType().t())
            && c.alts() != null && c.alts().size() == 1
            && "default".equals(c.alts().get(0).c())
            && c.alts().get(0).rhs() instanceof CaseE,
        "no prefetch wrapper on the healthy site");
    System.out.println("ok said: lifted site still prefetched");
    Compiled cc;
    try {
      cc = compileDoc(out, null);
    } catch (Codegen.Failure e) {
      check("positive prefetched output compiles", false, String.valueOf(e.getMessage()));
      return;
    }
    check("positive prefetched output compiles", true, "");
    checkLoader(cc, "prefetched output");
    Map<String, byte[]> files = filesOf(cc.cg().className, cc.bytes(), cc.cg(), cc.order());
    LINKED.put("pos", files);
    Object r = runRefs(linkEntry("Pos", "run", List.of("lifted"), List.of("lifted")), boxI(41L));
    check("positive prefetched program executes exact", unboxI(r) == 42L, "got=" + unboxI(r));
    System.out.println("ok said: prefetched program executes exact");
  }

  // Void binders still prefetch (nothing to bind on the wrapper).
  static void positiveVoid() throws Exception {
    Ident g = gid("u", "Pov", "g");
    Ident f = gid("u", "Pov", "f");
    Ident go = gid("u", "Pov", "go");
    Ident run = gid("u", "Pov", "run");
    Ident n = lid("pvN");
    Ident y = lid("pvY");
    Ident x = lid("pvX");
    Ident u = lid("pvU");
    Ident hole = lid("pvH");
    Bind gb = fun(g, List.of(lb(n, INTS)), INTS, new App(n, List.of()));
    Expr fbody = new CaseE(new App(g, List.of(new LitArg(intLit("7")))), lb(u, INTS),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(y, List.of()))));
    Bind fb = fun(f, List.of(lb(y, LIFTED)), LIFTED, fbody);
    Ident t = lid("pvT");
    Expr site = new CaseE(new App(f, List.of(new VarArg(x))), lb(hole, List.of()),
        polyAlt(), List.of(new Alt("default", null, null, List.of(), boxIntConst("43", t))));
    List<Bind> binds = new ArrayList<>();
    binds.add(gb);
    binds.add(fb);
    binds.add(fun(go, List.of(lb(x, LIFTED)), LIFTED, site));
    binds.add(mkDriver(run, go));
    Doc doc = docOfUnit("u", "Pov", List.of(new BindGroup(false, binds)), boxCtors());
    Doc out = runPass(doc, Map.of(f.key(), lazySig(1, 0)));
    Expr goOut = bodyOf(out, "go");
    check("positive void site still prefetched",
        goOut != null && goOut instanceof CaseE c && "poly".equals(c.altType().t()),
        "no prefetch wrapper on the void site");
    System.out.println("ok said: void site still prefetched");
    Compiled cc;
    try {
      cc = compileDoc(out, null);
    } catch (Codegen.Failure e) {
      check("positive void output compiles", false, String.valueOf(e.getMessage()));
      return;
    }
    check("positive void output compiles", true, "");
    checkLoader(cc, "void output");
    Map<String, byte[]> files = filesOf(cc.cg().className, cc.bytes(), cc.cg(), cc.order());
    LINKED.put("pov", files);
    Object r = runRefs(linkEntry("Pov", "run", List.of("lifted"), List.of("lifted")), boxI(1L));
    check("positive void program executes exact", unboxI(r) == 43L, "got=" + unboxI(r));
    System.out.println("ok said: void program executes exact");
  }

  static void negativeBackstop() {
    // A hand-built invalid shape (poly case, multi-rep binder) bypassing the
    // pass must still refuse loudly at the backstop, never miscompile.
    Ident h = gid("u", "Neg", "h");
    Ident a = lid("ngA");
    Ident b = lid("ngB");
    Ident t = lid("ngT");
    Expr body = new CaseE(new App(a, List.of()), lb(b, List.of(Rep.INT, Rep.INT)), polyAlt(),
        List.of(new Alt("default", null, null, List.of(), boxIntConst("9", t))));
    Doc doc = docOfUnit("u", "Neg",
        List.of(new BindGroup(false, List.of(fun(h, List.of(lb(a, LIFTED)), LIFTED, body)))),
        boxCtors());
    try {
      Compiled c = compileDoc(doc, null);
      check("negative multi-rep poly binder refuses", false,
          "compiled with " + c.bytes().length + " bytes");
    } catch (Codegen.Failure e) {
      check("negative multi-rep poly binder refuses",
          String.valueOf(e.getMessage()).contains("several representations"),
          String.valueOf(e.getMessage()));
    } catch (IllegalStateException e) {
      check("negative multi-rep poly binder refuses", true,
          "admission refused: " + String.valueOf(e.getMessage()));
    } catch (Exception e) {
      check("negative multi-rep poly binder refuses", false, "unexpected: " + e);
    }
    System.out.println("ok said: multi-rep backstop refusal fail-closed");
  }

  static void negativeUnliftedActual() throws Exception {
    // A strict call over an unboxed actual is not a prefetch site: the poly
    // force is not wire-representable there. The document must round-trip
    // the pass structurally unchanged (no wrapper, no crash).
    Ident mk = gid("u", "Nga", "mk");
    Ident go = gid("u", "Nga", "go");
    Ident w = lid("naW");
    Ident v = lid("naV");
    Ident u = lid("naU");
    Ident r = lid("naR");
    Ident t = lid("naT");
    Expr mkBody = new CaseE(new App(w, List.of()), lb(u, LIFTED), algAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(w), new LitArg(intLit("1"))), INTS,
                null))));
    Expr site = new CaseE(new App(mk, List.of(new VarArg(v))), lb(r, INTS),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxIntOf(r, t))));
    List<Bind> binds = new ArrayList<>();
    binds.add(fun(mk, List.of(lb(w, INTS)), INTS, mkBody));
    binds.add(fun(go, List.of(lb(v, INTS)), LIFTED, site));
    Doc doc = docOfUnit("u", "Nga", List.of(new BindGroup(false, binds)), boxCtors());
    Doc out = runPass(doc, Map.of(mk.key(), lazySig(1, 0)));
    Expr goOut = bodyOf(out, "go");
    check("negative unlifted actual declined",
        goOut != null && countWrappers(goOut) == 0, "unexpected prefetch wrapper");
    System.out.println("ok said: unlifted actual declined fail-closed");
  }

  public static int run() {
    FAILURES.clear();
    LINKED.clear();
    try {
      regressionMultiRep();
    } catch (Exception e) {
      check("regression multi-rep output compiles", false, String.valueOf(e));
    }
    try {
      regressionWordLane();
    } catch (Exception e) {
      check("regression word-lane output compiles", false, String.valueOf(e));
    }
    try {
      positiveLifted();
    } catch (Exception e) {
      check("positive prefetched output compiles", false, String.valueOf(e));
    }
    try {
      positiveVoid();
    } catch (Exception e) {
      check("positive void output compiles", false, String.valueOf(e));
    }
    negativeBackstop();
    try {
      negativeUnliftedActual();
    } catch (Exception e) {
      check("negative unlifted actual declined", false, String.valueOf(e));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("fix-nofib-wild-multirep-cases ok");
  }
}
