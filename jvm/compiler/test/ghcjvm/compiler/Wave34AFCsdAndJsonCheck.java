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
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.ConstructorSpecializePass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.ResultWrappedTmcPass;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 34AF focused check: the {@code real/eff/CSD} constructor-specialize
 * pathology and the {@code json-parse-render} pair-element TMC win.
 *
 * <p>Findings pinned here (measured on the real {@code -O1} JSTG; see the
 * class notes below for the method):
 *
 * <ul>
 *   <li>{@code real/eff/CSD} compiles to a dictionary-passing recursive
 *       worker ({@code $wcstimes} taking three dictionary formals plus an
 *       unboxed {@code Int#} counter, dispatching through {@code prim}
 *       and single-{@code I#} cases plus a default-only {@code poly} case
 *       over a dictionary application). {@code ConstructorSpecializePass}
 *       performs zero rewrites on both CSD modules, and the full
 *       {@code default} pipeline output is byte-identical with the pass
 *       removed: the pass never touched CSD. The {@code csd-noop} group
 *       below pins that neutrality on a faithful miniature so no future
 *       guard relaxation can regress the CSD handler shape.</li>
 *   <li>{@code ConstructorSpecializePass} carries a per-binder growth
 *       budget (three times, or 256 nodes more than, the initial body) that
 *       bounds the exponential compounding a case-float cascade can produce
 *       across fixpoint sweeps on deep handler stacks. The
 *       {@code csd-growth-bound} group pins the invariant on a synthetic
 *       floatable nest: the pass still fires, and the result stays within
 *       the budget.</li>
 *   <li>{@code Jstg.Json} keeps 100% of its {@code Either}/{@code Tuple2}
 *       specialization: 20 matches and 20 rewrites
 *       ({@code either-case-float} 15, {@code scrutinee-inline} 5), pinned
 *       exactly. The {@code scrutinee-inline} count is 5 (not 3) since the
 *       guard re-scope in {@code 57956c3a6} dropped the callee
 *       boxed-constructor requirement; the remaining scalar-unbox/seq
 *       exclusion still applies to that rule only.</li>
 *   <li>{@code Main} (render side) fires exactly 2
 *       {@code either-case-float} rewrites and zero
 *       {@code scrutinee-inline}: both are default-only {@code List} outer
 *       cases in the {@code replace} helper admitted by the same guard
 *       re-scope (the old outer multi-arm gate is gone). Both are
 *       semantics-preserving case-of-case floats, {@code JstgVerify}-green
 *       and size-neutral (165835 bytes before and after), so the render
 *       side keeps no {@code Either}/{@code Tuple2} specialization.</li>
 *   <li>{@code restOfObject} (the object-side list builder: every JSON
 *       object element flows through it) missed
 *       {@code result-wrapped-tmc} because its accumulated element is a
 *       freshly built {@code (key, val)} pair cell, giving the
 *       recursion-result chain three {@code ConRhs} lets instead of two.
 *       The {@code either-right-tuple-tmc-pair-elem} variant lifts it into
 *       the same tail-recursive slab worker as {@code restOfArray}, removing
 *       two heap lets per object element.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave34AFCsdAndJsonCheck}.
 */
public final class Wave34AFCsdAndJsonCheck {
  private Wave34AFCsdAndJsonCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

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

  private static String firstExisting(String... candidates) {
    for (String c : candidates) {
      if (Files.exists(Paths.get(c))) {
        return c;
      }
    }
    throw new AssertionError("missing " + String.join(" / ", candidates));
  }

  private static String fixture(String name) {
    return firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/" + name,
        "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/" + name);
  }

  /** Local ident (module {@code null}, like GHC-emitted locals). */
  private static Ident lid(String name, int ord) {
    return new Ident("l#" + name + "#" + ord, "binding", "u", null, "v", name, null, ord);
  }

  /** Top-level ident of the synthetic module {@code M}. */
  private static Ident top(String name, int ord) {
    return new Ident("M#" + name, "binding", "u", "M", "v", name, null, ord);
  }

  private static Binder binder(Ident id, Rep rep) {
    return new Binder(id, List.of(rep), false);
  }

  private static long nodes(Expr e) {
    if (e instanceof App || e instanceof ghcjvm.compiler.Jstg.ConE
        || e instanceof ghcjvm.compiler.Jstg.OpE || e instanceof ghcjvm.compiler.Jstg.LitE) {
      return 1;
    }
    if (e instanceof CaseE ce) {
      long n = 1 + nodes(ce.scrut());
      for (Alt a : ce.alts()) {
        n += nodes(a.rhs());
      }
      return n;
    }
    if (e instanceof ghcjvm.compiler.Jstg.LetE l) {
      long n = 1;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          n += nodes(c.body());
        } else {
          n += 1;
        }
      }
      return n + nodes(l.body());
    }
    if (e instanceof ghcjvm.compiler.Jstg.TickE t) {
      return 1 + nodes(t.body());
    }
    return 1;
  }

  private static long bindNodes(Bind b) {
    if (b.rhs() instanceof Closure c) {
      return 1 + nodes(c.body());
    }
    return 1;
  }

  /**
   * Faithful miniature of the CSD hot handler: a recursive worker taking
   * dictionary formals plus an unboxed counter, dispatching through a
   * {@code prim} case, a single-{@code I#} {@code alg} case, and a
   * default-only {@code poly} case over a dictionary application, with a
   * saturated self-call in the arm.
   */
  private static Doc csdMiniDoc() {
    Ident goId = top("go", 0);
    Ident dId = lid("d", 1);
    Ident nId = lid("n", 2);
    Ident wildId = lid("wild", 3);
    Ident wwId = lid("ww", 4);
    Ident wild2Id = lid("wild2", 5);
    Ident conId = new Ident("con#I#", "constructor", "u", null, "d", "I#", null, 6);
    // Reader requires (and Writer always emits) a tycon on every alg
    // alt-type; use the faithful Int tycon for the I# dispatch so the
    // miniature round-trips exactly like real GHC-emitted JSTG.
    Ident intTycon = new Ident("tycon#Int", "tycon", "ghc-internal",
        "GHC.Internal.Types", "t", "Int", null, 7);
    Expr recCall = new App(goId, List.of(new VarArg(dId), new VarArg(wwId)));
    CaseE inner = new CaseE(new App(dId, List.of(new VarArg(wwId))),
        binder(wild2Id, Rep.LIFTED), new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), recCall)));
    CaseE outer = new CaseE(new App(nId, List.of()),
        binder(wildId, Rep.LIFTED), new AltType("alg", 0, intTycon, Rep.LIFTED),
        List.of(new Alt("data", conId, null, List.of(binder(wwId, Rep.INT)), inner)));
    Closure goCl = new Closure("reentrant", "current", List.of(),
        List.of(binder(dId, Rep.LIFTED), binder(nId, Rep.INT)),
        outer, List.of(Rep.LIFTED), false);
    Bind go = new Bind(new Binder(goId, List.of(Rep.LIFTED), true), goCl);
    return new Doc("u", "M", List.of(), List.of(new BindGroup(true, List.of(go))),
        java.util.Map.of(), java.util.Map.of(), java.util.Map.of(),
        new Interface("0", java.util.Map.of()));
  }

  /** The pass leaves the CSD handler shape byte-identical and rewrite-free. */
  private static void csdNoop() {
    try {
      Doc doc = csdMiniDoc();
      JstgVerify.verify(doc);
      int algCases = 0;
      int appFuns = 0;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            if (b.rhs() instanceof Closure c) {
              algCases += countAlg(c.body());
              appFuns += countApps(c.body());
            }
          }
        }
      }
      check(algCases >= 1 && appFuns >= 2, "w34af-csd-nonvacuous",
          "algCases=" + algCases + " appFuns=" + appFuns);
      OptCtx ctx = new OptCtx(false, 4);
      Doc out = JstgOpt.run(doc, "constructor-specialize", ctx);
      JstgVerify.verify(out);
      check(ctx.statsFor("constructor-specialize").matchedSites() == 0
          && ctx.statsFor("constructor-specialize").rewrittenSites() == 0,
          "w34af-csd-noop", ctx.statsFor("constructor-specialize").toString());
      check(Writer.write(out).equals(Writer.write(doc)), "w34af-csd-byte-stable", "");
    } catch (Exception e) {
      check(false, "w34af-csd-noop", String.valueOf(e));
    }
  }

  private static int countAlg(Expr e) {
    int n = 0;
    if (e instanceof CaseE ce) {
      if (ce.altType() != null && "alg".equals(ce.altType().t())) {
        n++;
      }
      n += countAlg(ce.scrut());
      for (Alt a : ce.alts()) {
        n += countAlg(a.rhs());
      }
    } else if (e instanceof ghcjvm.compiler.Jstg.LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          n += countAlg(c.body());
        }
      }
      n += countAlg(l.body());
    } else if (e instanceof ghcjvm.compiler.Jstg.TickE t) {
      n += countAlg(t.body());
    }
    return n;
  }

  private static int countApps(Expr e) {
    int n = 0;
    if (e instanceof App) {
      n++;
    }
    if (e instanceof CaseE ce) {
      n += countApps(ce.scrut());
      for (Alt a : ce.alts()) {
        n += countApps(a.rhs());
      }
    } else if (e instanceof ghcjvm.compiler.Jstg.LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          n += countApps(c.body());
        }
      }
      n += countApps(l.body());
    } else if (e instanceof ghcjvm.compiler.Jstg.TickE t) {
      n += countApps(t.body());
    }
    return n;
  }

  private static Ident conIdent(String name, int[] seq) {
    return new Ident("con#" + name + "#" + seq[0], "constructor", "u", null,
        "d", name, null, seq[0]++);
  }

  /**
   * One floatable nest level: {@code case (case (f x) of A1/A2) of P1/Q1}.
   * Levels above zero nest a further floatable case in each arm, so every
   * sweep re-exposes floatable nests inside the copies the previous sweep
   * made — the compounding shape the per-binder growth budget bounds.
   */
  private static Expr nestLevel(int level, Ident scrutFun, Ident scrutArg,
      List<Ident> pool, int[] cursor, int[] seq) {
    if (level == 0) {
      Ident f = pool.get(cursor[0]++);
      return new App(f, List.of(new VarArg(scrutArg)));
    }
    Ident wA = lid("wA", seq[0]++);
    Ident w1 = lid("w1", seq[0]++);
    Ident p = lid("p", seq[0]++);
    Ident q = lid("q", seq[0]++);
    Ident r = lid("r", seq[0]++);
    Ident s = lid("s", seq[0]++);
    Ident dF = pool.get(cursor[0]++);
    Ident dG = pool.get(cursor[0]++);
    Expr e1 = nestLevel(level - 1, pool.get(cursor[0]++), p, pool, cursor, seq);
    Expr e2 = nestLevel(level - 1, pool.get(cursor[0]++), q, pool, cursor, seq);
    CaseE inner = new CaseE(new App(scrutFun, List.of(new VarArg(scrutArg))),
        binder(wA, Rep.LIFTED), new AltType("alg", 0, null, Rep.LIFTED),
        List.of(
            new Alt("data", conIdent("A1", seq), null, List.of(binder(p, Rep.LIFTED)), e1),
            new Alt("data", conIdent("A2", seq), null, List.of(binder(q, Rep.LIFTED)), e2)));
    return new CaseE(inner, binder(w1, Rep.LIFTED),
        new AltType("alg", 0, null, Rep.LIFTED),
        List.of(
            new Alt("data", conIdent("P1", seq), null, List.of(binder(r, Rep.LIFTED)),
                new App(dF, List.of(new VarArg(r)))),
            new Alt("data", conIdent("Q1", seq), null, List.of(binder(s, Rep.LIFTED)),
                new App(dG, List.of(new VarArg(s))))));
  }

  private static Doc floatNestDoc() {
    List<Ident> pool = new ArrayList<>();
    for (int i = 0; i < 48; i++) {
      pool.add(lid("d" + i, 100 + i));
    }
    Ident xId = lid("x", 200);
    int[] cursor = {0};
    int[] seq = {1000};
    Expr body = nestLevel(3, pool.get(cursor[0]++), xId, pool, cursor, seq);
    List<Binder> args = new ArrayList<>();
    args.add(binder(xId, Rep.LIFTED));
    for (Ident d : pool) {
      args.add(binder(d, Rep.LIFTED));
    }
    Ident nestId = top("nest", 0);
    Closure cl = new Closure("reentrant", "current", List.of(), args, body,
        List.of(Rep.LIFTED), false);
    Bind b = new Bind(new Binder(nestId, List.of(Rep.LIFTED), true), cl);
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(b))),
        java.util.Map.of(), java.util.Map.of(), java.util.Map.of(),
        new Interface("0", java.util.Map.of()));
  }

  /** {@code Jstg.Json} keeps 100% of its Either/Tuple2 specialization. */
  private static void jsonSpecializeKept() {
    try {
      Doc json = Reader.read(Files.readAllBytes(Paths.get(fixture("Jstg.Json.jstg.json"))));
      OptCtx ctx = new OptCtx(false, 4);
      Doc out = JstgOpt.run(json, "constructor-specialize", ctx);
      JstgVerify.verify(out);
      OptCtx.PassStats st = ctx.statsFor("constructor-specialize");
      check(st.matchedSites() == 20 && st.rewrittenSites() == 20,
          "w34af-json-csp-total", st.toString());
      check(st.counters().getOrDefault("rewrote/either-case-float", 0L) == 15,
          "w34af-json-case-float", st.toString());
      check(st.counters().getOrDefault("rewrote/scrutinee-inline", 0L) == 5,
          "w34af-json-scrut-inline", st.toString());
      Doc main = Reader.read(Files.readAllBytes(Paths.get(fixture("Main.jstg.json"))));
      OptCtx mctx = new OptCtx(false, 4);
      Doc mainOut = JstgOpt.run(main, "constructor-specialize", mctx);
      JstgVerify.verify(mainOut);
      OptCtx.PassStats mst = mctx.statsFor("constructor-specialize");
      check(mst.matchedSites() == 2 && mst.rewrittenSites() == 2
          && mst.counters().getOrDefault("rewrote/either-case-float", 0L) == 2
          && mst.counters().getOrDefault("rewrote/scrutinee-inline", 0L) == 0,
          "w34af-main-csp-render", mst.toString());
    } catch (Exception e) {
      check(false, "w34af-json-csp-total", String.valueOf(e));
    }
  }

  /**
   * The object-side builder is lifted: the classic {@code restOfArray} rule
   * still fires exactly once, and the new pair-element rule fires exactly
   * once for {@code restOfObject}, both routed through the slab lane.
   */
  private static void tmcPairElem() {
    try {
      Doc json = Reader.read(Files.readAllBytes(Paths.get(fixture("Jstg.Json.jstg.json"))));
      OptCtx ctx = new OptCtx(false, 4);
      Doc out = JstgOpt.run(json, "result-wrapped-tmc", ctx);
      JstgVerify.verify(out);
      OptCtx.PassStats st = ctx.statsFor("result-wrapped-tmc");
      check(st.counters().getOrDefault("rewrote/either-right-tuple-tmc", 0L) == 1,
          "w34af-tmc-classic-kept", st.toString());
      check(st.counters().getOrDefault("rewrote/either-right-tuple-tmc-pair-elem", 0L) == 1,
          "w34af-tmc-pair-elem", st.toString());
      String text = Writer.write(out);
      check(text.contains("restOfArray$tmc") && text.contains("restOfObject$tmc"),
          "w34af-tmc-workers", "array=" + text.contains("restOfArray$tmc")
              + " object=" + text.contains("restOfObject$tmc"));
      check(text.contains("tmc_slab_acc") && text.contains("tmc_elem_acc")
          && text.contains("tmc_flip_rev"), "w34af-tmc-slab-lane", "");
      for (String name : new String[]{"Jstg.Json.jstg.json", "Main.jstg.json"}) {
        Doc d = Reader.read(Files.readAllBytes(Paths.get(fixture(name))));
        JstgVerify.verify(JstgOpt.run(d, "default", new OptCtx(false, 4)));
      }
      check(true, "w34af-default-total", "");
    } catch (Exception e) {
      check(false, "w34af-tmc-pair-elem", String.valueOf(e));
    }
  }

  public static void main(String[] args) {
    csdNoop();
    growthBound();
    jsonSpecializeKept();
    tmcPairElem();
    System.out.println("wave34af-checks " + passed + "/" + total + " passed");
    if (!failures.isEmpty()) {
      System.out.println("FAILURES:");
      for (String fl : failures) {
        System.out.println("  - " + fl);
      }
      System.exit(1);
    }
  }

  /** Case-float still fires on nested handler stacks, but growth is bounded. */
  private static void growthBound() {
    try {
      Doc doc = floatNestDoc();
      JstgVerify.verify(doc);
      long before = 0;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            before += bindNodes(b);
          }
        }
      }
      OptCtx ctx = new OptCtx(false, 4);
      Doc out = JstgOpt.run(doc, "constructor-specialize", ctx);
      JstgVerify.verify(out);
      long rewritten = ctx.statsFor("constructor-specialize").rewrittenSites();
      long after = 0;
      for (Item item : out.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            after += bindNodes(b);
          }
        }
      }
      check(rewritten >= 1, "w34af-growth-fires", "rewrote=" + rewritten);
      check(after > before, "w34af-growth-nonvacuous",
          "before=" + before + " after=" + after);
      check(after <= 3 * before + 256, "w34af-growth-bound",
          "before=" + before + " after=" + after);
    } catch (Exception e) {
      check(false, "w34af-growth-bound", String.valueOf(e));
    }
  }
}
