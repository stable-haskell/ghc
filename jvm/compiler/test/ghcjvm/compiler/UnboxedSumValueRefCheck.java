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
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Unboxed-value first-class use and refused value-use attribution.
 *
 * <p>Distills the {@code unpack_sums_6} link-failure class to its general
 * JSTG shape: a void-argument helper used as a value through a
 * two-argument run-handler applier. The two halves share the identical
 * entry shape; only the helper's resolvability flips the outcome. When
 * the helper's unit is absent, the value-use sites
 * ({@code functionVal}/{@code undersatPap}) must keep refusing the user
 * (fail-closed), but the refusal carries the callee's own recorded
 * reason so the manifest and the link error attribute the reachable
 * failure to its root cause instead of only naming the refused callee.
 * When the helper is present, the same shape must keep compiling,
 * linking, and executing exactly (multi-lane constructor match and lazy
 * forcing alongside).
 */
public final class UnboxedSumValueRefCheck {
  private UnboxedSumValueRefCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    refusedValueUseCarriesCalleeReason();
    undersatPapCarriesCalleeReason();
    admittedFirstClassValueExecutes();
    multiLaneConstructorExecutes();
    lazyThunkForcesExactly();
    unsupportedPrimopStillRefusesFailClosed();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("unboxed-sum-value-ref-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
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

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit wordLit(String value) {
    return new Lit("number", "word", value, null, null, null, null, null);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);

  private static Ident voidIdent() {
    return gid("ghc-internal", "GHC.Internal.Prim", "void#");
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc docOfUnit(String unit, String module, List<BindGroup> groups,
      Map<String, Constructor> ctors, Map<String, External> externals) {
    return new Doc(unit, module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private static Map<String, External> withVoid(Map<String, External> extra) {
    Map<String, External> out = new LinkedHashMap<>(extra);
    out.put(voidIdent().key(), new External(voidIdent(), 0, "absent", "", List.of(), false));
    return out;
  }

  private static Map<String, Constructor> integerCtors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Ident is = conIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "IS");
    out.put(is.key(), new Constructor(is, null, 1, 1, List.of(Rep.INT), null));
    return out;
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order,
      Map<String, Admission.Verdict> verdicts) {}

  /**
   * Admit every binding, then emit with the driver retry loop: a failure
   * owned by one binding refuses that binding and the module is emitted
   * again, exactly like the production driver.
   */
  private static Compiled compileDoc(Doc doc, Map<String, Doc> extraModules) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extraModules != null) {
      all.putAll(extraModules);
    }
    Admission admission = new Admission(all);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    List<Admission.Verdict> order = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          verdicts.put(v.id().key(), v);
          order.add(v);
        }
      }
    }
    Codegen cg = null;
    byte[] bytes = null;
    for (int attempt = 0; attempt < 10; attempt++) {
      cg = new Codegen(admission, doc, verdicts);
      try {
        bytes = cg.compile();
        break;
      } catch (Codegen.Failure f) {
        Admission.Verdict v = f.owner() == null ? null : verdicts.get(f.owner().key());
        if (v == null || v.refusal() != null) {
          throw f;
        }
        Admission.Verdict refused = new Admission.Verdict(v.id(), f.getMessage(), v.refs());
        verdicts.put(v.id().key(), refused);
        order.set(order.indexOf(v), refused);
      }
    }
    if (bytes == null) {
      throw new IllegalStateException("emission did not converge");
    }
    return new Compiled(cg, bytes, order, verdicts);
  }

  private static String refusalOf(Compiled c, String key) {
    Admission.Verdict v = c.verdicts().get(key);
    return v == null ? null : v.refusal();
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("uvr: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("uvr: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Fiber runEntry(Info info) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(ghcjvm.rts.Stop.frame(0, 1));
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault="
          + f.faultMessage() + " next=" + f.next);
    }
    return f;
  }

  private static BigInteger toBig(Object c) {
    if (c instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    throw new IllegalStateException("not a small Integer: " + c);
  }

  // ------------------------------------------------- regression: attribution

  /**
   * A helper refused for an absent unit, used as a value by the entry: the
   * entry must still be refused (fail-closed), and its refusal must carry
   * the helper's own recorded reason, not just the helper's name.
   */
  private static void refusedValueUseCarriesCalleeReason() {
    try {
      Ident missing = gid("nope-unit", "NopeMod", "nopeFun");
      Ident h = gid("u", "VR", "h");
      Ident g = gid("u", "VR", "g");
      Ident e = gid("u", "VR", "e");
      Ident v = lid("vr-v", 0);
      Ident f = lid("vr-f", 1);
      Bind helper = fun(h, List.of(voidBinder(v)), LIFTED, new App(missing, List.of()));
      // Identical applier to the admitted half: the entry shape is
      // byte-identical modulo the helper's resolvability; only the
      // helper's absence flips the outcome from execution to refusal.
      Bind applier = fun(g, List.of(localBinder(f, LIFTED), voidBinder(v)), LIFTED,
          new App(f, List.of(new VarArg(voidIdent()))));
      Bind entry = fun(e, List.of(voidBinder(v)), LIFTED,
          new App(g, List.of(new VarArg(h), new VarArg(voidIdent()))));
      // Mirrors the run-handler shape: a saturated call whose first
      // argument is the refused helper flowing by value.
      Doc doc = docOfUnit("u", "VR",
          List.of(new BindGroup(false, List.of(helper, applier, entry))),
          Map.of(), withVoid(Map.of()));
      Compiled c = compileDoc(doc, null);
      String helperRefusal = refusalOf(c, h.key());
      check("uvr: helper refused for the absent unit",
          helperRefusal != null && helperRefusal.contains("not in the program"),
          String.valueOf(helperRefusal));
      String entryRefusal = refusalOf(c, e.key());
      check("uvr: entry still refused (fail-closed)",
          entryRefusal != null && entryRefusal.contains("use of refused binding"),
          String.valueOf(entryRefusal));
      check("uvr: entry refusal carries the callee reason",
          entryRefusal != null && entryRefusal.contains("not in the program")
              && entryRefusal.contains("NopeMod"),
          String.valueOf(entryRefusal));
      String manifest = c.cg().manifest(c.order());
      Admission.Verdict entryVerdict = c.verdicts().get(e.key());
      check("uvr: manifest keeps the refused edge for link attribution",
          manifest.contains("not in the program")
              && entryVerdict != null && entryVerdict.refs().contains(h.key()),
          manifest.substring(0, Math.min(300, manifest.length())));
    } catch (Throwable t) {
      check("uvr: refused value-use attribution", false, String.valueOf(t));
    }
  }

  /**
   * Same attribution through the under-saturated PAP path: a refused
   * two-argument helper applied to one argument refuses the user with
   * the callee reason attached.
   */
  private static void undersatPapCarriesCalleeReason() {
    try {
      Ident missing = gid("nope-unit", "NopeMod", "nopeFun");
      Ident h2 = gid("u", "VR2", "h2");
      Ident e2 = gid("u", "VR2", "e2");
      Ident v = lid("vr2-v", 0);
      Ident u = lid("vr2-u", 1);
      Bind helper = fun(h2, List.of(voidBinder(v), localBinder(u, LIFTED)), LIFTED,
          new App(missing, List.of()));
      Bind entry = fun(e2, List.of(voidBinder(v)), LIFTED,
          new App(h2, List.of(new VarArg(voidIdent()))));
      Doc doc = docOfUnit("u", "VR2",
          List.of(new BindGroup(false, List.of(helper, entry))),
          Map.of(), withVoid(Map.of()));
      Compiled c = compileDoc(doc, null);
      String entryRefusal = refusalOf(c, e2.key());
      check("uvr: under-saturated use still refused (fail-closed)",
          entryRefusal != null && entryRefusal.contains("use of refused binding"),
          String.valueOf(entryRefusal));
      check("uvr: under-saturated refusal carries the callee reason",
          entryRefusal != null && entryRefusal.contains("not in the program"),
          String.valueOf(entryRefusal));
    } catch (Throwable t) {
      check("uvr: undersat PAP attribution", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- positive: it executes

  /**
   * Admitted half of the duality: the exact run-handler entry shape with
   * the helper present. The helper takes a single void argument (like the
   * floated {@code main1} loop), flows as a first-class value into the
   * two-argument applier, and the applier transfers to it through the
   * exact single-void unknown apply. The program links and runs exactly.
   */
  private static void admittedFirstClassValueExecutes() {
    try {
      Map<String, Constructor> ctors = integerCtors();
      Constructor is = ctors.get(conIdent("ghc-internal",
          "GHC.Internal.Bignum.Integer", "IS").key());
      Ident k = gid("u", "UV", "k42");
      Ident ap = gid("u", "UV", "ap");
      Ident go = gid("u", "UV", "go");
      Ident v = lid("uv-v", 0);
      Ident f = lid("uv-f", 1);
      Bind const42 = fun(k, List.of(voidBinder(v)), LIFTED,
          new ConE(is.id(), List.of(new LitArg(intLit("42"))), List.of(INT)));
      // ap f v = f v over a local function variable (exact single-void
      // unknown apply); the void actual carries no lane.
      Bind apply = fun(ap, List.of(localBinder(f, LIFTED), voidBinder(v)),
          LIFTED, new App(f, List.of(new VarArg(voidIdent()))));
      Bind entry = fun(go, List.of(voidBinder(v)), LIFTED,
          new App(ap, List.of(new VarArg(k), new VarArg(voidIdent()))));
      Doc doc = docOfUnit("u", "UV",
          List.of(new BindGroup(false, List.of(const42, apply, entry))),
          ctors, withVoid(Map.of()));
      Compiled c = compileDoc(doc, null);
      check("uvr: first-class module admits clean",
          refusalOf(c, go.key()) == null && refusalOf(c, k.key()) == null,
          "go=" + refusalOf(c, go.key()) + " k=" + refusalOf(c, k.key()));
      checkLoader(c, "first-class module");
      Map<String, byte[]> files = new LinkedHashMap<>();
      files.put(c.cg().className + ".class", c.bytes());
      files.put(c.cg().className + ".link.json",
          c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
      Info entryInfo = new Linker(files).link("UV", "go", 1, List.of(), List.of("lifted"));
      Fiber done = runEntry(entryInfo);
      check("uvr: first-class apply evaluates exactly",
          toBig(done.r[0]).equals(BigInteger.valueOf(42)), String.valueOf(done.r[0]));
    } catch (Throwable t) {
      check("uvr: admitted first-class value executes", false, String.valueOf(t));
    }
  }

  /**
   * Multi-lane constructor match (the unpacked-payload shape: one field,
   * several physical lanes) builds, matches, and evaluates exactly.
   */
  private static void multiLaneConstructorExecutes() {
    try {
      Map<String, Constructor> ctors = integerCtors();
      Ident ubox = conIdent("u", "UV", "UB");
      Ident tycon = tyconIdent("u", "UV", "U");
      ctors.put(ubox.key(),
          new Constructor(ubox, tycon, 1, 1, List.of(Rep.WORD, Rep.INT), null));
      Constructor is = ctors.get(conIdent("ghc-internal",
          "GHC.Internal.Bignum.Integer", "IS").key());
      Ident mk = gid("u", "UV", "mk");
      Ident get = gid("u", "UV", "get");
      Ident t = gid("u", "UV", "t");
      Ident v = lid("uvm-v", 0);
      Ident tag = lid("uvm-tag", 1);
      Ident pay = lid("uvm-pay", 2);
      Bind make = fun(mk, List.of(voidBinder(v)), LIFTED,
          new ConE(ubox, List.of(new LitArg(wordLit("3")), new LitArg(intLit("7"))),
              List.of(WORD, INT)));
      Expr match = new CaseE(new App(mk, List.of(new VarArg(voidIdent()))),
          localBinder(v, LIFTED), new AltType("alg", 0, tycon, Rep.LIFTED),
          List.of(new Alt("data", ubox, null,
              List.of(localBinder(tag, WORD), localBinder(pay, INT)),
              new ConE(is.id(), List.of(new VarArg(pay)), List.of(INT)))));
      Bind getPay = fun(get, List.of(voidBinder(v)), LIFTED, match);
      Bind entry = fun(t, List.of(voidBinder(v)), LIFTED,
          new App(get, List.of(new VarArg(voidIdent()))));
      Map<String, TyConEntry> tycons = new LinkedHashMap<>();
      tycons.put(tycon.key(), new TyConEntry(tycon, List.of(ubox), List.of(1)));
      Doc doc = new Doc("u", "UV", List.of(),
          new ArrayList<Item>(List.of(new BindGroup(false, List.of(make, getPay, entry)))),
          ctors, tycons, withVoid(Map.of()),
          new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
      Compiled c = compileDoc(doc, null);
      check("uvr: multi-lane module admits clean",
          refusalOf(c, t.key()) == null, String.valueOf(refusalOf(c, t.key())));
      checkLoader(c, "multi-lane module");
      Map<String, byte[]> files = new LinkedHashMap<>();
      files.put(c.cg().className + ".class", c.bytes());
      files.put(c.cg().className + ".link.json",
          c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
      Info entryInfo = new Linker(files).link("UV", "t", 1, List.of(), List.of("lifted"));
      Fiber done = runEntry(entryInfo);
      check("uvr: multi-lane match evaluates exactly",
          toBig(done.r[0]).equals(BigInteger.valueOf(7)), String.valueOf(done.r[0]));
    } catch (Throwable t) {
      check("uvr: multi-lane constructor executes", false, String.valueOf(t));
    }
  }

  /**
   * Lazy forcing through a constructor match evaluates exactly (the
   * strict-payload/lazy-box complement next to the multi-lane shape).
   */
  private static void lazyThunkForcesExactly() {
    try {
      Map<String, Constructor> ctors = integerCtors();
      Constructor is = ctors.get(conIdent("ghc-internal",
          "GHC.Internal.Bignum.Integer", "IS").key());
      Ident th = gid("u", "UVL", "th");
      Ident f = gid("u", "UVL", "f");
      Ident v = lid("uvl-v", 0);
      Ident w = lid("uvl-w", 1);
      Bind thunk = new Bind(topBinder(th, LIFTED),
          new Closure("updatable", "none", List.of(), List.of(),
              new ConE(is.id(), List.of(new LitArg(intLit("5"))), List.of(INT)),
              LIFTED, false));
      Ident integerTycon = tyconIdent("ghc-internal", "GHC.Internal.Bignum.Integer", "Integer");
      Expr force = new CaseE(new App(th, List.of()),
          localBinder(v, LIFTED), new AltType("alg", 0, integerTycon, Rep.LIFTED),
          List.of(new Alt("data", is.id(), null, List.of(localBinder(w, INT)),
              new ConE(is.id(), List.of(new VarArg(w)), List.of(INT)))));
      Bind entry = fun(f, List.of(voidBinder(v)), LIFTED, force);
      Doc doc = docOfUnit("u", "UVL",
          List.of(new BindGroup(false, List.of(thunk, entry))),
          ctors, withVoid(Map.of()));
      Compiled c = compileDoc(doc, null);
      check("uvr: lazy module admits clean",
          refusalOf(c, f.key()) == null, String.valueOf(refusalOf(c, f.key())));
      checkLoader(c, "lazy module");
      Map<String, byte[]> files = new LinkedHashMap<>();
      files.put(c.cg().className + ".class", c.bytes());
      files.put(c.cg().className + ".link.json",
          c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
      Info entryInfo = new Linker(files).link("UVL", "f", 1, List.of(), List.of("lifted"));
      Fiber done = runEntry(entryInfo);
      check("uvr: lazy forcing evaluates exactly",
          toBig(done.r[0]).equals(BigInteger.valueOf(5)), String.valueOf(done.r[0]));
    } catch (Throwable t) {
      check("uvr: lazy thunk forces exactly", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- negative: fail-closed

  /**
   * A genuinely unsupported primop stays refused, and using it as a
   * value still refuses the user with the exact historical prefix.
   */
  private static void unsupportedPrimopStillRefusesFailClosed() {
    try {
      Ident bad = gid("u", "VN", "bad");
      Ident e = gid("u", "VN", "e");
      Ident g = gid("u", "VN", "g");
      Ident v = lid("vn-v", 0);
      Ident f = lid("vn-f", 1);
      Op bogus = new Op("primop", "bogusPrimopXYZ", null, null, null, null, null);
      Bind helper = fun(bad, List.of(voidBinder(v)), INT,
          new OpE(bogus, List.of(), INT, null));
      Bind applier = fun(g, List.of(localBinder(f, LIFTED)), INT,
          new LitE(intLit("9")));
      Bind entry = fun(e, List.of(voidBinder(v)), INT,
          new App(g, List.of(new VarArg(bad))));
      Doc doc = docOfUnit("u", "VN",
          List.of(new BindGroup(false, List.of(helper, applier, entry))),
          Map.of(), withVoid(Map.of()));
      Compiled c = compileDoc(doc, null);
      String helperRefusal = refusalOf(c, bad.key());
      check("uvr: unsupported primop stays refused",
          helperRefusal != null && helperRefusal.contains("is not supported"),
          String.valueOf(helperRefusal));
      String entryRefusal = refusalOf(c, e.key());
      check("uvr: value-use of unsupported helper still refused",
          entryRefusal != null
              && entryRefusal.startsWith("use of refused binding VN.bad as a value"),
          String.valueOf(entryRefusal));
    } catch (Throwable t) {
      check("uvr: unsupported primop fail-closed", false, String.valueOf(t));
    }
  }
}
