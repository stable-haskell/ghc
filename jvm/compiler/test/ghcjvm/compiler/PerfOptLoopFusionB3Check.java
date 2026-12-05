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
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.CountedArrayLoopPass;
import ghcjvm.compiler.opt.EnumFoldFusionPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.LoopBodyNormalizePass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.ResultWrappedTmcPass;
import ghcjvm.compiler.opt.StreamFoldFusionPass;
import ghcjvm.compiler.opt.TailLoopPass;
import ghcjvm.rts.Json;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Lane {@code perf(opt-loop-fusion-b3)} acceptance check.
 *
 * <p>Covers the loop/fusion/TMC hot-path allocation slice across the six
 * owned passes with a complete {@code +}/{@code -}/regression triad. The
 * slice removes redundant compiler work while every rewrite decision stays
 * byte-identical:
 *
 * <ul>
 *   <li>regression: the hot matchers no longer allocate on the fail-fast
 *       path (lazy per-node and per-group lists, shared lane probes,
 *       outlined cold diagnostics, fused single walks, saturating counts).
 *       The identity and refusal legs below fail if any owned pass
 *       rebuilds or rewrites the trigger-free document, and the positive
 *       legs fail if a fused walk or outlined helper changes a decision.</li>
 *   <li>positive (+): the let-flatten and case-of-let rules still fire
 *       (plain, tick-wrapped, and single-bind fast paths), the
 *       case-of-case float still fires and settles its literal arm, and
 *       every owned pass verifies clean on the real-corpus document.</li>
 *   <li>negative (-): shadowed or over-budget shapes keep their form with
 *       zero rewrites and identical references, and every owned pass
 *       leaves the trigger-free document untouched
 *       (zero rewrites, Writer-identical, reference-identical).</li>
 * </ul>
 *
 * <p>Gate 1 (loop-body-normalize): nested single-bind lets flatten;
 * shadowed nests refuse; case-of-let floats with and without ticks.
 *
 * <p>Gate 2 (tail-loop): nested case floats and settles its literal arm;
 * over-budget nests (10 copies) refuse identically.
 *
 * <p>Gate 3 (negatives): all six owned passes leave the trigger-free
 * identity document untouched.
 *
 * <p>Gate 4 (positive, real corpus): the {@code bytearray-compare-copy}
 * {@code Main} document verifies clean through each owned pass.
 */
public final class PerfOptLoopFusionB3Check {
  private PerfOptLoopFusionB3Check() {}

  private static final Path REAL_BA_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytearray-compare-copy/Main.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1LoopBodyNormalize();
      gate2TailLoop();
      gate3NoTriggerRefusals();
      gate4CorpusPasses();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "PerfOptLoopFusionB3Check: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
      System.out.println("PerfOptLoopFusionB3Check PASSED");
    }
  }

  private static void check(boolean cond, String name) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  // ------------------------------------------------------------ scaffold

  private static final String UNIT = "b3lf";
  private static final String MODULE = "B3lfCheck";

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static int uqSeq = 0;

  private static Ident uq(String base) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", base + "_" + (uqSeq++));
    m.put("ns", "v");
    m.put("ord", 0);
    return new Ident(Json.render(m), "binding", null, null, "v",
        base + "_" + (uqSeq - 1), null, 0);
  }

  private static Ident voidIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "void#");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Prim",
        "v", "void#", null, -1);
  }

  private static Binder topBinder(String name, List<Rep> reps) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MODULE);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Binder(new Ident(Json.render(m), "binding", UNIT, MODULE, "v",
        name, null, -1), reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit numLit(String type, String value) {
    return new Lit("number", type, value, null, null, null, null, null);
  }

  private static VarArg var(Ident id) {
    return new VarArg(id);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Alt defaultAlt(Expr rhs) {
    return new Alt("default", null, null, List.of(), rhs);
  }

  private static Alt litAlt(String value, Expr rhs) {
    return new Alt("lit", null, numLit("int", value), List.of(), rhs);
  }

  private static final Ident SOLO_CON = conIdent("GHC.Internal.Types", "MkSolo#");
  private static final Ident SOLO_TY = tyconIdent("GHC.Internal.Types", "Tuple");

  private static Ident conIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "constructor", UNIT, module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "tycon", UNIT, module, "t", name, null, -1);
  }

  private static Doc freshDoc(List<Bind> entries) {
    return freshGroupDoc(false, entries);
  }

  private static Doc freshGroupDoc(boolean rec, List<Bind> entries) {
    Ident st = voidIdent();
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(SOLO_CON.key(),
        new Constructor(SOLO_CON, SOLO_TY, 1, 1, List.of(), "tuple"));
    return new Doc(UNIT, MODULE, List.of(), List.of(new BindGroup(rec, entries)),
        cons, Map.of(), Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /** Plain reentrant thunk returning the given literal. */
  private static Bind thunkBind(Ident id, String value) {
    Closure cl = new Closure("reentrant", "none", List.of(), List.of(),
        new LitE(numLit("int", value)), LIFTED, false);
    return new Bind(localBinder(id, LIFTED), cl);
  }

  private static Expr topBody(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl) {
            return cl.body();
          }
        }
      }
    }
    return null;
  }

  // ------------------------------------------------------------ Gate 1
  // LoopBodyNormalizePass: flatten fires, shadows refuse, case floats.

  private static void gate1LoopBodyNormalize() throws Exception {
    Ident a = uq("a");
    Ident x = uq("x");
    Ident y = uq("y");

    // Positive: nested single-bind plain lets flatten (lazy rebuild path).
    Expr innerBody = new App(a, List.<Arg>of());
    LetE inner = new LetE(false, false, List.of(thunkBind(y, "2")), innerBody);
    LetE outer = new LetE(false, false, List.of(thunkBind(x, "1")), inner);
    Closure outerCl = new Closure("reentrant", "none", List.of(), List.of(localBinder(a, INT)),
        outer, INT, false);
    Doc pre = freshDoc(List.of(new Bind(topBinder("bench", INT), outerCl)));
    JstgVerify.verify(pre);
    String before = Writer.write(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, ctx);
    JstgVerify.verify(post);
    check(ctx.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites() == 1,
        "b3.loopfusion-let-flatten-fires",
        "rewrote=" + ctx.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites());
    check(Writer.write(post).equals(before), "b3.loopfusion-let-flatten-stable");
    check(post != pre, "b3.loopfusion-let-flatten-rebuilt");

    // Negative: an inner right-hand side reading the outer binder keeps
    // its nest (single-key fast-path refusal).
    Ident x2 = uq("x2");
    Ident y2 = uq("y2");
    Ident a2 = uq("a2");
    Closure shadowRhs = new Closure("reentrant", "none", List.of(x2), List.of(),
        new App(x2, List.<Arg>of()), LIFTED, false);
    Bind shadowInner = new Bind(localBinder(y2, LIFTED), shadowRhs);
    LetE shadowIn = new LetE(false, false, List.of(shadowInner), new App(a2, List.<Arg>of()));
    LetE shadowOut = new LetE(false, false, List.of(thunkBind(x2, "1")), shadowIn);
    Closure shadowTop = new Closure("reentrant", "none", List.of(), List.of(localBinder(a2, INT)),
        shadowOut, INT, false);
    Doc spre = freshDoc(List.of(new Bind(topBinder("shadow", INT), shadowTop)));
    JstgVerify.verify(spre);
    OptCtx sctx = new OptCtx(true, 4);
    Doc spost = JstgOpt.run(spre, LoopBodyNormalizePass.NAME, sctx);
    JstgVerify.verify(spost);
    check(sctx.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites() == 0,
        "b3.loopfusion-let-shadow-zero");
    check(spost == spre, "b3.loopfusion-let-shadow-identical");

    // Positive: case-of-let floats the case inside the single-bind let.
    Ident b = uq("b");
    Ident w = uq("w");
    Ident a3 = uq("a3");
    LetE scrut = new LetE(false, false, List.of(thunkBind(b, "3")),
        new LitE(numLit("int", "4")));
    CaseE cse = new CaseE(scrut, localBinder(w, INT), primAlt(),
        List.of(defaultAlt(new LitE(numLit("int", "5")))));
    Closure cseTop = new Closure("reentrant", "none", List.of(), List.of(localBinder(a3, INT)),
        cse, INT, false);
    Doc cpre = freshDoc(List.of(new Bind(topBinder("coflet", INT), cseTop)));
    JstgVerify.verify(cpre);
    OptCtx cctx = new OptCtx(true, 4);
    Doc cpost = JstgOpt.run(cpre, LoopBodyNormalizePass.NAME, cctx);
    JstgVerify.verify(cpost);
    check(cctx.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites() == 1,
        "b3.loopfusion-case-of-let-fires");
    check(topBody(cpost) instanceof LetE, "b3.loopfusion-case-of-let-is-let");

    // Positive with ticks: the tick prefix peels and re-wraps (cold path).
    Ident b4 = uq("b4");
    Ident w4 = uq("w4");
    Ident a4 = uq("a4");
    LetE tscrut = new LetE(false, false, List.of(thunkBind(b4, "6")),
        new LitE(numLit("int", "7")));
    CaseE tcse = new CaseE(new TickE("tick", tscrut), localBinder(w4, INT), primAlt(),
        List.of(defaultAlt(new LitE(numLit("int", "8")))));
    Closure tcseTop = new Closure("reentrant", "none", List.of(), List.of(localBinder(a4, INT)),
        tcse, INT, false);
    Doc tpre = freshDoc(List.of(new Bind(topBinder("ticklet", INT), tcseTop)));
    JstgVerify.verify(tpre);
    OptCtx tctx = new OptCtx(true, 4);
    Doc tpost = JstgOpt.run(tpre, LoopBodyNormalizePass.NAME, tctx);
    JstgVerify.verify(tpost);
    check(tctx.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites() == 1,
        "b3.loopfusion-tick-let-fires");
    check(topBody(tpost) instanceof LetE, "b3.loopfusion-tick-let-is-let");
  }

  // ------------------------------------------------------------ Gate 2
  // TailLoopPass: nested case floats and settles; over-budget refuses.

  private static void gate2TailLoop() throws Exception {
    Ident f = uq("f");
    Ident bi = uq("bi");
    Ident bo = uq("bo");
    Ident a = uq("a");

    // Positive: the inner literal arm settles under the prim outer case.
    CaseE inner = new CaseE(new App(f, List.<Arg>of()), localBinder(bi, INT), primAlt(),
        List.of(litAlt("1", new LitE(numLit("int", "9")))));
    CaseE outer = new CaseE(inner, localBinder(bo, INT), primAlt(),
        List.of(litAlt("1", new LitE(numLit("int", "10"))),
            defaultAlt(new LitE(numLit("int", "11")))));
    Closure top = new Closure("reentrant", "none", List.of(f), List.of(localBinder(a, INT)),
        outer, INT, false);
    // `f` resolves as a sibling top-level binding (rec group).
    Bind fBind = new Bind(new Binder(f, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(),
            new LitE(numLit("int", "3")), LIFTED, false));
    Doc pre = freshGroupDoc(true,
        List.of(new Bind(topBinder("float", INT), top), fBind));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, TailLoopPass.NAME, ctx);
    JstgVerify.verify(post);
    check(ctx.statsFor(TailLoopPass.NAME).rewrittenSites() >= 1,
        "b3.loopfusion-case-float-fires");
    Expr got = topBody(post);
    check(got instanceof CaseE gc && gc.scrut() instanceof App,
        "b3.loopfusion-case-float-settled");

    // Negative: 2 inner arms times 5 outer arms exceeds the copy budget.
    List<Alt> manyOuter = new ArrayList<>();
    manyOuter.add(litAlt("1", new LitE(numLit("int", "1"))));
    manyOuter.add(litAlt("2", new LitE(numLit("int", "2"))));
    manyOuter.add(litAlt("3", new LitE(numLit("int", "3"))));
    manyOuter.add(litAlt("4", new LitE(numLit("int", "4"))));
    manyOuter.add(defaultAlt(new LitE(numLit("int", "5"))));
    CaseE bigInner = new CaseE(new App(f, List.<Arg>of()), localBinder(uq("bi2"), INT),
        primAlt(), List.of(litAlt("1", new LitE(numLit("int", "6"))),
            defaultAlt(new LitE(numLit("int", "7")))));
    CaseE bigOuter = new CaseE(bigInner, localBinder(uq("bo2"), INT), primAlt(), manyOuter);
    Closure bigTop = new Closure("reentrant", "none", List.of(f), List.of(localBinder(a, INT)),
        bigOuter, INT, false);
    Bind fBind2 = new Bind(new Binder(f, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(),
            new LitE(numLit("int", "3")), LIFTED, false));
    Doc bpre = freshGroupDoc(true,
        List.of(new Bind(topBinder("bigfloat", INT), bigTop), fBind2));
    JstgVerify.verify(bpre);
    OptCtx bctx = new OptCtx(true, 4);
    Doc bpost = JstgOpt.run(bpre, TailLoopPass.NAME, bctx);
    JstgVerify.verify(bpost);
    check(bctx.statsFor(TailLoopPass.NAME).rewrittenSites() == 0,
        "b3.loopfusion-over-budget-zero");
    check(bpost == bpre, "b3.loopfusion-over-budget-identical");
  }

  // ------------------------------------------------------------ Gate 3
  // Negative: every owned pass leaves the trigger-free document alone.

  private static final List<String> OWNED_PASSES = List.of(
      CountedArrayLoopPass.NAME,
      EnumFoldFusionPass.NAME,
      LoopBodyNormalizePass.NAME,
      ResultWrappedTmcPass.NAME,
      StreamFoldFusionPass.NAME,
      TailLoopPass.NAME);

  private static void gate3NoTriggerRefusals() throws Exception {
    Ident a = uq("a");
    Doc pre = freshDoc(List.of(new Bind(topBinder("bench", INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(a, INT)),
            new App(a, List.<Arg>of()), INT, false))));
    JstgVerify.verify(pre);
    String before = Writer.write(pre);
    for (String pass : OWNED_PASSES) {
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, pass, ctx);
      JstgVerify.verify(post);
      check(ctx.statsFor(pass).rewrittenSites() == 0,
          "b3.loopfusion-neg-" + pass + "-zero",
          "rewrote=" + ctx.statsFor(pass).rewrittenSites());
      check(Writer.write(post).equals(before), "b3.loopfusion-neg-" + pass + "-unchanged");
      check(post == pre, "b3.loopfusion-neg-" + pass + "-identical");
    }
  }

  // ------------------------------------------------------------ Gate 4
  // Positive: the real-corpus document verifies clean through each pass.

  private static void gate4CorpusPasses() throws Exception {
    Doc main = Reader.read(Files.readAllBytes(REAL_BA_MAIN));
    for (String pass : OWNED_PASSES) {
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(main, pass, ctx);
      try {
        JstgVerify.verify(post);
        check(true, "b3.loopfusion-corpus-" + pass + "-verify");
      } catch (Throwable th) {
        check(false, "b3.loopfusion-corpus-" + pass + "-verify", String.valueOf(th));
      }
      System.out.println("info b3.loopfusion corpus pass=" + pass
          + " rewrites=" + ctx.statsFor(pass).rewrittenSites());
    }
  }
}
