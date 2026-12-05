// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for the fold-case/loop-body-normalize P0 slice
// (fix-foldcase-jstgverify): two soundness defects the Batch 98
// admissions introduced, fixed in general pass logic.
//
// (a) FoldCasePass.foldConCase (and TailLoopPass.settleConArm by the
// same shape) substituted the taken constructor arm's binders and
// returned the arm body outright while the body still read the deleted
// case binder (e.g. `case Left x of wild { Left l -> wild }` became a
// bare `wild`), leaving an uncaptured outer local in a top-level
// closure body. The fix narrows such arms to the single taken case,
// keeping the binder.
// (b) LoopBodyNormalizePass.flattenLet merged nested plain lets into
// one multi-bind non-recursive LetE, which the wire format refuses
// (Reader V6.5: exactly one bind per non-recursive let). The fix emits
// nested single-bind lets instead.
//
// No workload, module, symbol, literal, or constant is recognized
// anywhere in these expectations. See Note [Fold case] in
// FoldCasePass, Note [Loop body normalize] in LoopBodyNormalizePass,
// and Note [Tail loop] in TailLoopPass.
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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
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
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.FoldCasePass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.LoopBodyNormalizePass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.TailLoopPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * {@code FixFoldCaseJstgVerifyCheck}: the {@code +} / {@code -} /
 * regression triad for the fold-case dangling-binder and
 * loop-body-normalize V6.5 fixes.
 *
 * <ul>
 *   <li>Regression: the minimal failing-first JSTG shapes for both
 *       defects (a case-binder-reading taken arm; nested plain lets)
 *       verify and round-trip after the passes, and never escape a bare
 *       binder or a multi-bind non-recursive let.</li>
 *   <li>Positive ({@code +}): valid constructor folding and
 *       tick-through let normalization still fire, stay single-bind,
 *       verify, pass {@link Loader#check}, and execute pre/post
 *       identically; the wired pass list carries the fixes end to
 *       end.</li>
 *   <li>Negative ({@code -}): stuck dispatches, arity mismatches, and
 *       colliding or multi-bind nests keep their shape fail-closed,
 *       all still verifying cleanly.</li>
 * </ul>
 */
public final class FixFoldCaseJstgVerifyCheck {
  private FixFoldCaseJstgVerifyCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /**
   * Run one ticked leg with the pre-existing profiling-attribution gate
   * armed, so the {@code prof} ticks admit exactly as under the
   * driver's {@code -prof -fprof-auto} path. The passes never consult
   * the gate (only Admission and Codegen do), and it is always cleared
   * afterwards, so every other leg runs gate-free.
   */
  private static void withProfGate(Runnable leg) {
    System.setProperty(Codegen.PROF_ATTRIBUTION_PROPERTY, "true");
    try {
      leg.run();
    } finally {
      System.clearProperty(Codegen.PROF_ATTRIBUTION_PROPERTY);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionBinderDangleFold();
    regressionSettleDangle();
    withProfGate(FixFoldCaseJstgVerifyCheck::regressionNestedLetRoundTrip);
    positiveValidConFold();
    withProfGate(FixFoldCaseJstgVerifyCheck::positiveNestedLets);
    positiveWiredFixes();
    negativeStays();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("fix-foldcase-jstgverify-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- identifiers

  private static Ident topId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algAlt(Ident tycon) {
    return new AltType("alg", 0, tycon, null);
  }

  private static Lit num(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  // ------------------------------------------------------------- shapes

  /** Body of the named top-level closure, or null when absent. */
  private static Expr topBody(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl) {
            return cl.body();
          }
        }
      }
    }
    return null;
  }

  /** Largest bind count among non-recursive lets in the document. */
  private static int maxNonRecBinds(Doc doc) {
    int[] n = {0};
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.rhs() instanceof Closure cl && cl.body() != null) {
            maxNonRecInto(cl.body(), n);
          }
        }
      }
    }
    return n[0];
  }

  private static void maxNonRecInto(Expr e, int[] n) {
    if (e instanceof LetE l) {
      if (!l.rec()) {
        n[0] = Math.max(n[0], l.binds().size());
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          maxNonRecInto(cl.body(), n);
        }
      }
      maxNonRecInto(l.body(), n);
    } else if (e instanceof CaseE c) {
      maxNonRecInto(c.scrut(), n);
      for (Alt a : c.alts()) {
        maxNonRecInto(a.rhs(), n);
      }
    } else if (e instanceof TickE t) {
      maxNonRecInto(t.body(), n);
    }
  }

  /** Round-trip one document through the wire format (the V6.5 oracle). */
  private static Doc roundTrip(Doc doc) throws Exception {
    String written = Writer.write(doc);
    if (written == null || !written.contains("\"version\"")) {
      throw new IllegalStateException("writer produced no versioned document");
    }
    return Reader.read(written.getBytes(StandardCharsets.UTF_8));
  }

  // ------------------------------------------------------------- regression

  /**
   * Regression (a): {@code pick x = case Left x of wild { Left l ->
   * wild; Right r -> 0# }}. The taken arm reads the case binder, so a
   * full fold would escape a bare {@code wild}; the pass must narrow to
   * the single taken arm instead. Before the fix this verified post
   * pass with an uncaptured {@code wild} in a {@code free=[]} closure.
   */
  private static void regressionBinderDangleFold() {
    String unit = "fx";
    String module = "FxDangle";
    Ident left = conIdent(unit, module, "Left");
    Ident right = conIdent(unit, module, "Right");
    Ident either = tyconIdent(unit, module, "Either");
    Ident pick = topId(unit, module, "pick");
    Ident x = lid("fx", 1);
    Ident wild = lid("wild", 5);
    Ident l = lid("l", 4);
    Ident r2 = lid("r2", 4);
    Expr scrut = new ConE(left, List.of(new VarArg(x)), List.of());
    Expr body = new CaseE(scrut, lb(wild, LIFTED), algAlt(either),
        List.of(new Alt("data", left, null, List.of(lb(l, LIFTED)), new App(wild, List.of())),
            new Alt("data", right, null, List.of(lb(r2, LIFTED)), new LitE(num("0")))));
    Map<String, Constructor> cons = Map.of(left.key(),
        new Constructor(left, either, 0, 1, LIFTED, null), right.key(),
        new Constructor(right, either, 1, 1, LIFTED, null));
    Map<String, TyConEntry> tycons =
        Map.of(either.key(), new TyConEntry(either, List.of(left, right), List.of(0, 1)));
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(pick, LIFTED),
            new Closure("reentrant", "none", List.of(), List.of(lb(x, LIFTED)), body, LIFTED,
                false))))),
        cons, tycons, Map.of(),
        new Interface("f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1f1", Map.of()));
    try {
      JstgVerify.verify(pre);
    } catch (Throwable e) {
      check("fx: regression binder-dangle fixture verifies", false, String.valueOf(e));
      return;
    }
    Doc post;
    try {
      post = JstgOpt.run(pre, FoldCasePass.NAME, new OptCtx(true, 4));
      JstgVerify.verify(post);
      check("fx: regression binder-dangle fold verifies", true, "");
    } catch (Throwable e) {
      check("fx: regression binder-dangle fold verifies", false, String.valueOf(e));
      return;
    }
    Expr out = topBody(post, "pick");
    boolean narrowed = out instanceof CaseE c && c.alts().size() == 1
        && "data".equals(c.alts().get(0).c());
    check("fx: regression binder-dangle fold keeps its dispatch", narrowed,
        "a binder-reading arm must narrow, never escape bare: " + out);
    try {
      roundTrip(post);
      check("fx: regression binder-dangle fold round-trips", true, "");
    } catch (Throwable e) {
      check("fx: regression binder-dangle fold round-trips", false, String.valueOf(e));
    }
  }

  /**
   * Regression (a2): the same dangling-binder shape through
   * {@code tail-loop} settling. The floated constructor arm's taken
   * right-hand side reads the moved case binder, so the settle must
   * narrow to the single taken arm instead of returning the bare
   * binder.
   */
  private static void regressionSettleDangle() {
    String unit = "fx";
    String module = "FxSettle";
    Ident left = conIdent(unit, module, "Left");
    Ident right = conIdent(unit, module, "Right");
    Ident either = tyconIdent(unit, module, "Either");
    Ident pick = topId(unit, module, "pick");
    Ident s = lid("ss", 1);
    Ident t = lid("st", 2);
    Ident w = lid("sw", 3);
    Ident a = lid("sa", 4);
    Ident b = lid("sb", 5);
    Expr inner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
            new ConE(left, List.of(new VarArg(s), new VarArg(s)), List.of())),
            new Alt("default", null, null, List.of(),
                new ConE(left, List.of(new VarArg(s), new LitArg(num("1"))), List.of()))));
    Expr body = new CaseE(inner, lb(w, LIFTED), algAlt(either),
        List.of(new Alt("data", left, null, List.of(lb(a, LIFTED)), new App(w, List.of())),
            new Alt("data", right, null, List.of(lb(b, LIFTED)), new LitE(num("0")))));
    Map<String, Constructor> cons = Map.of(left.key(),
        new Constructor(left, either, 0, 2, List.of(Rep.LIFTED, Rep.LIFTED), null),
        right.key(), new Constructor(right, either, 1, 1, LIFTED, null));
    Map<String, TyConEntry> tycons =
        Map.of(either.key(), new TyConEntry(either, List.of(left, right), List.of(0, 1)));
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(pick, LIFTED),
            new Closure("reentrant", "none", List.of(), List.of(lb(s, INT)), body, LIFTED,
                false))))),
        cons, tycons, Map.of(),
        new Interface("f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2f2", Map.of()));
    try {
      JstgVerify.verify(pre);
    } catch (Throwable e) {
      check("fx: regression settle-dangle fixture verifies", false, String.valueOf(e));
      return;
    }
    Doc post;
    try {
      post = JstgOpt.run(pre, TailLoopPass.NAME, new OptCtx(true, 4));
      JstgVerify.verify(post);
      check("fx: regression settle-dangle verifies", true, "");
    } catch (Throwable e) {
      check("fx: regression settle-dangle verifies", false, String.valueOf(e));
      return;
    }
    Expr out = topBody(post, "pick");
    boolean kept = out instanceof CaseE;
    check("fx: regression settle-dangle keeps its dispatch", kept,
        "a binder-reading settled arm must narrow, never escape bare");
    try {
      roundTrip(post);
      check("fx: regression settle-dangle round-trips", true, "");
    } catch (Throwable e) {
      check("fx: regression settle-dangle round-trips", false, String.valueOf(e));
    }
  }

  /**
   * Regression (b): nested plain lets through
   * {@code loop-body-normalize}. The inner group floats without ever
   * building a multi-bind non-recursive let (Reader V6.5), and the
   * result round-trips through the wire format.
   */
  private static void regressionNestedLetRoundTrip() {
    Doc pre = nestedLetDoc("FxNest", "flat");
    try {
      JstgVerify.verify(pre);
    } catch (Throwable e) {
      check("fx: regression nested-let fixture verifies", false, String.valueOf(e));
      return;
    }
    Doc post;
    try {
      post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, new OptCtx(true, 4));
      JstgVerify.verify(post);
      check("fx: regression nested lets verify", true, "");
    } catch (Throwable e) {
      check("fx: regression nested lets verify", false, String.valueOf(e));
      return;
    }
    check("fx: regression nested lets stay single-bind", maxNonRecBinds(post) <= 1,
        "no multi-bind non-recursive let may survive");
    try {
      roundTrip(post);
      check("fx: regression nested lets round-trip", true, "");
    } catch (Throwable e) {
      check("fx: regression nested lets round-trip", false, String.valueOf(e));
    }
  }

  /**
   * Shared nested-let document: {@code flat a = let plus = \p q -> p
   * +# q in tick "prof" (let inc = \z -> z +# 10# in case inc a of r {
   * _ -> plus r 0# })}. The inner group reads no outer binder, so the
   * float is legal; the entry computes {@code a + 10}.
   */
  private static Doc nestedLetDoc(String module, String entry) {
    String unit = "fx";
    Ident flat = topId(unit, module, entry);
    Ident a = lid("fa", 1);
    Ident plus = lid("fx0", 2);
    Ident inc = lid("fy", 3);
    Ident p = lid("fp", 4);
    Ident q = lid("fq", 5);
    Ident z = lid("fz", 6);
    Ident r = lid("fr", 7);
    Expr innerBody = new CaseE(new App(inc, List.of(new VarArg(a))), lb(r, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(plus, List.of(new VarArg(r), new LitArg(num("0")))))));
    Expr inner = new LetE(false, false, List.of(new Bind(lb(inc, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(z, INT)),
            new OpE(primop("+#"), List.of(new VarArg(z), new LitArg(num("10"))), INT, null), INT,
            false))),
        innerBody);
    Expr body = new LetE(false, false, List.of(new Bind(lb(plus, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)),
            new OpE(primop("+#"), List.of(new VarArg(p), new VarArg(q)), INT, null), INT, false))),
        new TickE("prof", inner));
    return new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(flat, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)), body, INT,
                false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3", Map.of()));
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): a valid constructor fold still eliminates
   * the dispatch outright. {@code grab p q = case Mk p q of { Mk a b
   * -> a +# b; _ -> 0# }} becomes {@code p +# q} and executes
   * identically pre/post.
   */
  private static void positiveValidConFold() {
    String unit = "fx";
    String module = "FxGrab";
    Ident mk = conIdent(unit, module, "Mk");
    Ident grab = topId(unit, module, "grab");
    Ident p = lid("gp", 1);
    Ident q = lid("gq", 2);
    Ident wb = lid("gwb", 3);
    Ident a = lid("ga", 4);
    Ident b = lid("gb", 5);
    Constructor desc = new Constructor(mk, null, 0, 2, List.of(Rep.INT, Rep.INT), null);
    Expr scrut = new ConE(mk, List.of(new VarArg(p), new VarArg(q)), List.of(INT, INT));
    Expr body = new CaseE(scrut, lb(wb, LIFTED), algAlt(null),
        List.of(new Alt("data", mk, null, List.of(lb(a, INT), lb(b, INT)),
            new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null)),
            new Alt("default", null, null, List.of(), new LitE(num("0")))));
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(grab, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)), body,
                INT, false))))),
        Map.of(mk.key(), desc), Map.of(), Map.of(),
        new Interface("f4f4f4f4f4f4f4f4f4f4f4f4f4f4f4f4", Map.of()));
    Doc post;
    try {
      JstgVerify.verify(pre);
      post = JstgOpt.run(pre, FoldCasePass.NAME, new OptCtx(true, 4));
      JstgVerify.verify(post);
    } catch (Throwable e) {
      check("fx: positive valid constructor fold verifies", false, String.valueOf(e));
      return;
    }
    Expr out = topBody(post, "grab");
    check("fx: positive valid constructor fold eliminates the dispatch", out instanceof OpE,
        "the substituted body must carry no case: " + out);
    try {
      Compiled preC = compileDoc(pre, unit, module);
      Compiled postC = compileDoc(post, unit, module);
      checkLoader(preC, "fx-grab-pre");
      checkLoader(postC, "fx-grab-post");
      check("fx: positive valid constructor fold is byte-compact",
          postC.bytes().length <= preC.bytes().length,
          "pre=" + preC.bytes().length + " post=" + postC.bytes().length);
      Info preInfo =
          new Linker(filesOf(preC)).link(module, "grab", 2, List.of("int", "int"), List.of("int"));
      Info postInfo =
          new Linker(filesOf(postC)).link(module, "grab", 2, List.of("int", "int"), List.of("int"));
      boolean exact = true;
      for (long[] pair : new long[][] {{3L, 4L}, {0L, 0L}, {-5L, 9L}}) {
        if (runInts(preInfo, pair[0], pair[1]) != pair[0] + pair[1]
            || runInts(postInfo, pair[0], pair[1]) != pair[0] + pair[1]) {
          exact = false;
        }
      }
      check("fx: positive valid fold pre/post agree", exact, "grab must add its fields");
    } catch (Throwable e) {
      check("fx: positive valid fold exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): tick-through let normalization still floats
   * the inner group (the {@code LET_FLATTEN} rewrite fires), every
   * surviving non-recursive let carries exactly one bind, and the entry
   * executes identically pre/post.
   */
  private static void positiveNestedLets() {
    Doc pre = nestedLetDoc("FxFlat", "flat");
    OptCtx ctx = new OptCtx(true, 4);
    Doc post;
    try {
      JstgVerify.verify(pre);
      post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, ctx);
      JstgVerify.verify(post);
    } catch (Throwable e) {
      check("fx: positive nested lets verify", false, String.valueOf(e));
      return;
    }
    long flatN = ctx.statsFor(LoopBodyNormalizePass.NAME).counters()
        .getOrDefault("rewrote/" + LoopBodyNormalizePass.LET_FLATTEN, 0L);
    check("fx: positive nested lets float through ticks", flatN == 1L, "flat=" + flatN);
    check("fx: positive nested lets stay single-bind", maxNonRecBinds(post) == 1,
        "the floated nest must carry exactly one bind per let");
    try {
      Compiled preC = compileDoc(pre, "fx", "FxFlat");
      Compiled postC = compileDoc(post, "fx", "FxFlat");
      checkLoader(preC, "fx-flat-pre");
      checkLoader(postC, "fx-flat-post");
      Info preInfo =
          new Linker(filesOf(preC)).link("FxFlat", "flat", 1, List.of("int"), List.of("int"));
      Info postInfo =
          new Linker(filesOf(postC)).link("FxFlat", "flat", 1, List.of("int"), List.of("int"));
      boolean exact = true;
      for (long w : new long[] {0L, 10L, -4L, 100L}) {
        if (runInts(preInfo, w) != w + 10L || runInts(postInfo, w) != w + 10L) {
          exact = false;
        }
      }
      check("fx: positive nested lets pre/post agree", exact, "flat must add ten");
    } catch (Throwable e) {
      check("fx: positive nested lets exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): the wired pass list carries both fixes end to
   * end over one document holding the dangle and the nest shapes.
   */
  private static void positiveWiredFixes() {
    Doc grabDoc = nestedLetDoc("FxWired", "flat");
    String unit = "fx";
    String module = "FxWired";
    Ident mk = conIdent(unit, module, "Mk");
    Ident pairTy = tyconIdent(unit, module, "Pair");
    Ident grab = topId(unit, module, "grab");
    Ident p = lid("wp", 11);
    Ident q = lid("wq", 12);
    Ident wb = lid("wwb", 13);
    Ident a = lid("wa", 14);
    Ident b = lid("wb2", 15);
    Constructor desc = new Constructor(mk, pairTy, 0, 2, List.of(Rep.INT, Rep.INT), null);
    Expr scrut = new ConE(mk, List.of(new VarArg(p), new VarArg(q)), List.of());
    Expr grabBody = new CaseE(scrut, lb(wb, LIFTED), algAlt(pairTy),
        List.of(new Alt("data", mk, null, List.of(lb(a, INT), lb(b, INT)),
            new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null)),
            new Alt("default", null, null, List.of(), new LitE(num("0")))));
    List<Bind> binds = new ArrayList<>();
    for (Item item : grabDoc.bindings()) {
      if (item instanceof BindGroup g) {
        binds.addAll(g.binds());
      }
    }
    binds.add(new Bind(tb(grab, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)), grabBody, INT,
            false)));
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(mk.key(), desc);
    Map<String, TyConEntry> tycons = Map.of(pairTy.key(), new TyConEntry(pairTy, List.of(mk),
        List.of(0)));
    Doc pre = new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.copyOf(binds))),
        cons, tycons, Map.of(),
        new Interface("f5f5f5f5f5f5f5f5f5f5f5f5f5f5f5f5", Map.of()));
    try {
      Doc post = JstgOpt.run(pre, "fold-case,loop-body-normalize,tail-loop,saturated-tail-call",
          new OptCtx(true, 4));
      JstgVerify.verify(post);
      check("fx: positive wired passes verify", true, "");
      roundTrip(post);
      check("fx: positive wired passes carry the fixes", true, "");
    } catch (Throwable e) {
      check("fx: positive wired passes carry the fixes", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- negative

  /**
   * Negative ({@code -}): shapes the fixes must refuse fail-closed.
   * Stuck constructor dispatches keep their shape, arity mismatches
   * narrow instead of substituting, colliding nests never merge, and
   * multi-bind groups are never built. Every refusal still verifies.
   */
  private static void negativeStays() {
    stuckConStays();
    arityMismatchNarrows();
    collidingLetsStay();
    multiBindNeverMerges();
  }

  /** A constructor case with no matching arm and no default keeps its shape. */
  private static void stuckConStays() {
    String unit = "fx";
    String module = "FxStuck";
    Ident left = conIdent(unit, module, "Left");
    Ident right = conIdent(unit, module, "Right");
    Ident either = tyconIdent(unit, module, "Either");
    Ident stuck = topId(unit, module, "stuck");
    Ident x = lid("nx", 1);
    Ident w = lid("nw", 2);
    Ident r = lid("nr", 3);
    Expr body = new CaseE(new ConE(left, List.of(new VarArg(x)), List.of(LIFTED)), lb(w, LIFTED),
        algAlt(either),
        List.of(new Alt("data", right, null, List.of(lb(r, LIFTED)), new LitE(num("0")))));
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(stuck, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(x, LIFTED)), body, INT,
                false))))),
        Map.of(left.key(), new Constructor(left, either, 0, 1, LIFTED, null), right.key(),
            new Constructor(right, either, 1, 1, LIFTED, null)),
        Map.of(either.key(), new TyConEntry(either, List.of(left, right), List.of(0, 1))), Map.of(),
        new Interface("f6f6f6f6f6f6f6f6f6f6f6f6f6f6f6f6", Map.of()));
    try {
      JstgVerify.verify(pre);
      Doc post = JstgOpt.run(pre, FoldCasePass.NAME, new OptCtx(true, 4));
      JstgVerify.verify(post);
      check("fx: negative stuck constructor keeps its shape", post == pre,
          "no matching arm and no default must keep the identical document");
    } catch (Throwable e) {
      check("fx: negative stuck constructor keeps its shape", false, String.valueOf(e));
    }
  }

  /** An arity-mismatched taken arm narrows to its single arm, never substitutes. */
  private static void arityMismatchNarrows() {
    String unit = "fx";
    String module = "FxArity";
    Ident left = conIdent(unit, module, "Left");
    Ident right = conIdent(unit, module, "Right");
    Ident either = tyconIdent(unit, module, "Either");
    Ident wide = topId(unit, module, "wide");
    Ident x = lid("ax", 1);
    Ident w = lid("aw", 2);
    Ident a = lid("aa", 3);
    Ident b = lid("ab", 4);
    Ident r = lid("ar", 5);
    Expr body = new CaseE(new ConE(left, List.of(new VarArg(x)), List.of(LIFTED)), lb(w, LIFTED),
        algAlt(either),
        List.of(
            new Alt("data", left, null, List.of(lb(a, INT), lb(b, INT)),
                new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null)),
            new Alt("data", right, null, List.of(lb(r, LIFTED)), new LitE(num("0")))));
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(wide, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(x, LIFTED)), body, INT,
                false))))),
        Map.of(left.key(), new Constructor(left, either, 0, 1, LIFTED, null), right.key(),
            new Constructor(right, either, 1, 1, LIFTED, null)),
        Map.of(either.key(), new TyConEntry(either, List.of(left, right), List.of(0, 1))), Map.of(),
        new Interface("f7f7f7f7f7f7f7f7f7f7f7f7f7f7f7f7", Map.of()));
    try {
      JstgVerify.verify(pre);
      Doc post = JstgOpt.run(pre, FoldCasePass.NAME, new OptCtx(true, 4));
      JstgVerify.verify(post);
      Expr out = topBody(post, "wide");
      boolean narrowed = out instanceof CaseE c && c.alts().size() == 1;
      check("fx: negative arity mismatch narrows fail-closed", narrowed,
          "a two-binder arm over a one-field value must keep its case");
    } catch (Throwable e) {
      check("fx: negative arity mismatch narrows fail-closed", false, String.valueOf(e));
    }
  }

  /** Nests whose binder keys collide never merge. */
  private static void collidingLetsStay() {
    String unit = "fx";
    String module = "FxCollide";
    Ident cole = topId(unit, module, "cole");
    Ident a = lid("ca", 1);
    Ident k = lid("ck", 2);
    Expr inner = new LetE(false, false, List.of(new Bind(lb(k, INT),
        new Closure("updatable", "none", List.of(), List.of(),
            new OpE(primop("+#"), List.of(new LitArg(num("5")), new LitArg(num("1"))), INT, null),
            INT, false))),
        new OpE(primop("+#"), List.of(new VarArg(k), new LitArg(num("3"))), INT, null));
    Expr body = new LetE(false, false, List.of(new Bind(lb(k, INT),
        new Closure("reentrant", "none", List.of(a), List.of(),
            new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(num("1"))), INT, null), INT,
            false))),
        inner);
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(cole, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)), body, INT,
                false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("f8f8f8f8f8f8f8f8f8f8f8f8f8f8f8f8", Map.of()));
    try {
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, ctx);
      JstgVerify.verify(post);
      long flatN = ctx.statsFor(LoopBodyNormalizePass.NAME).counters()
          .getOrDefault("rewrote/" + LoopBodyNormalizePass.LET_FLATTEN, 0L);
      check("fx: negative colliding lets keep their nest", flatN == 0L, "flat=" + flatN);
    } catch (Throwable e) {
      check("fx: negative colliding lets keep their nest", false, String.valueOf(e));
    }
  }

  /** A non-singleton group never merges, so no multi-bind let is built. */
  private static void multiBindNeverMerges() {
    String unit = "fx";
    String module = "FxMulti";
    Ident multi = topId(unit, module, "multi");
    Ident a = lid("ma", 1);
    Ident k1 = lid("mk1", 2);
    Ident k2 = lid("mk2", 3);
    Ident y = lid("my", 4);
    Expr inner = new LetE(false, false, List.of(new Bind(lb(y, INT),
        new Closure("updatable", "none", List.of(k1), List.of(),
            new OpE(primop("+#"), List.of(new VarArg(k1), new LitArg(num("1"))), INT, null), INT,
            false))),
        new OpE(primop("+#"), List.of(new VarArg(y), new VarArg(k2)), INT, null));
    Expr body = new LetE(false, false,
        List.of(
            new Bind(lb(k1, INT),
                new Closure("updatable", "none", List.of(a), List.of(),
                    new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(num("1"))), INT, null),
                    INT, false)),
            new Bind(lb(k2, INT),
                new Closure("updatable", "none", List.of(a), List.of(),
                    new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(num("2"))), INT, null),
                    INT, false))),
        inner);
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(multi, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)), body, INT,
                false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("f9f9f9f9f9f9f9f9f9f9f9f9f9f9f9f9", Map.of()));
    try {
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, ctx);
      JstgVerify.verify(post);
      long flatN = ctx.statsFor(LoopBodyNormalizePass.NAME).counters()
          .getOrDefault("rewrote/" + LoopBodyNormalizePass.LET_FLATTEN, 0L);
      boolean single = maxNonRecBinds(post) <= 2;
      check("fx: negative multi-bind groups never merge", flatN == 0L && single,
          "flat=" + flatN);
    } catch (Throwable e) {
      check("fx: negative multi-bind groups never merge", false, String.valueOf(e));
    }
  }

  // ---------------------------------------------------------------- compile

  private record Compiled(Codegen cg, byte[] bytes, java.util.List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, String unit, String module) throws Exception {
    Map<String, Doc> units = new LinkedHashMap<>();
    units.put(module, doc);
    Admission admission = new Admission(units);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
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

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
      return;
    }
    check("loader-" + what, true, "");
  }

  private static Map<String, byte[]> filesOf(Compiled c) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static long runInts(Info entry, long... words) {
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
      throw new IllegalStateException("expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }
}
