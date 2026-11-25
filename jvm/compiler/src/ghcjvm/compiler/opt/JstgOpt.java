// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.ImportDirectLowering;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.rts.Abi;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28B: registry and pipeline driver for {@code opt :: MSTG -> MSTG}.
 *
 * <p>Specs: {@code "none"}/{@code ""} runs zero passes and returns the
 * document identically; {@code "default"} runs
 * {@code [char-builder-sink, peephole-licm, counted-array-loop,
 * stream-fold, peephole-licm, result-wrapped-tmc, constructor-specialize,
 * known-hof-specialize, demand-thunk-elision, lambda-lift]}; otherwise a
 * comma-separated pass list.
 * Unknown names fail closed with {@link IllegalArgumentException}. With
 * {@link OptCtx#lintEnabled()}, {@link JstgVerify} runs before pass 0 and
 * after every pass, attributing the exact offending pass.
 *
 * <p>Per-binding 2.3-draft {@link OptFacts} are carried across passes on
 * the rewritten document (arity-sensitive {@code one_shot} /
 * {@code strictness} are dropped when a pass changes a closure's arity,
 * value-level {@code tag_sig} / {@code cpr} survive), so
 * {@link ghcjvm.compiler.Writer} round-trips optimized documents and
 * {@link ghcjvm.compiler.Admission} keeps its facts.
 */
public final class JstgOpt {
  private JstgOpt() {}

  /** Run the named passes over {@code doc}. */
  public static Doc run(Doc doc, String passSpec, OptCtx ctx) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    if (passSpec == null) {
      throw new IllegalArgumentException("passSpec is null");
    }
    return runPasses(doc, resolve(passSpec.trim()), ctx);
  }

  /**
   * Run an explicit pass list over {@code doc} (used by tooling and tests
   * to inject custom passes, e.g. fail-closed lint probes).
   */
  public static Doc runPasses(Doc doc, List<JstgPass> passes, OptCtx ctx) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    if (passes == null) {
      throw new IllegalArgumentException("passes is null");
    }
    OptCtx c = ctx == null ? new OptCtx() : ctx;
    if (passes.isEmpty()) {
      return doc;
    }
    if (c.lintEnabled()) {
      try {
        JstgVerify.verify(doc);
      } catch (JstgVerifyException e) {
        throw new JstgVerifyException(e.path(), "before pass " + passes.get(0).name()
            + ": " + e.getMessage());
      }
    }
    Doc out = doc;
    for (JstgPass p : passes) {
      out = p.apply(c, out);
      if (out == null) {
        throw new IllegalStateException("pass " + p.name() + " returned null");
      }
      carryFacts(doc, out);
      doc = out;
      if (c.lintEnabled()) {
        try {
          JstgVerify.verify(out);
        } catch (JstgVerifyException e) {
          throw new JstgVerifyException(e.path(), "after pass " + p.name() + ": " + e.getMessage());
        }
      }
    }
    return out;
  }

  private static List<JstgPass> resolve(String spec) {
    if (spec.isEmpty() || spec.equals("none")) {
      return List.of();
    }
    if (spec.equals("default")) {
      // Wave 34R: KnownHofSpecializePass runs in default to specialize
      // module-local HOF loops (e.g. downcalls c_transformUnsafe) before
      // LambdaLiftPass. Wave 34T-V2: ResultWrappedTmcPass
      // ("result-wrapped-tmc") runs in default AFTER StreamFoldFusionPass
      // (and the second PeepholeLicmPass that cleans fusion debris), so
      // list producers that fusion reduces to zero allocation are never
      // rewritten into slab accumulators; only genuinely materialized
      // survivor lists use TMC. Its slab accumulator cells lower to
      // Con.tmcSlabPrepend (plain Con.R2 under
      // -Dghcjvm.w34q.disable=true) and its terminator to materializeTmcSlab.
      // Wave 34Z-P2: ConstructorSpecializePass ("constructor-specialize")
      // runs in default AFTER ResultWrappedTmcPass and BEFORE
      // KnownHofSpecializePass, so TMC still sees the same list-producer
      // shapes as before (its pinned either-right-tuple-tmc site is
      // unaffected) while Either/Tuple2 case trees are floated and reduced
      // on TMC-settled input before HOF specialization and lambda lifting.
      return List.of(new CharBuilderSinkPass(),
          new PeepholeLicmPass(), new CountedArrayLoopPass(), new StreamFoldFusionPass(),
          new PeepholeLicmPass(), new ResultWrappedTmcPass(),
          new ConstructorSpecializePass(), new KnownHofSpecializePass(),
          new DemandThunkElisionPass(), new LambdaLiftPass());
    }
    List<JstgPass> out = new ArrayList<>();
    for (String name : spec.split(",")) {
      String n = name.trim();
      if (n.isEmpty()) {
        continue;
      }
      out.add(forName(n));
    }
    return out;
  }

  /** Resolve one pass name; public for tooling and tests. */
  public static JstgPass forName(String name) {
    return switch (name) {
      case "result-wrapped-tmc" -> new ResultWrappedTmcPass();
      case "char-builder-sink" -> new CharBuilderSinkPass();
      case "peephole-licm" -> new PeepholeLicmPass();
      case "stream-fold" -> new StreamFoldFusionPass();
      case "counted-array-loop" -> new CountedArrayLoopPass();
      case "constructor-specialize" -> new ConstructorSpecializePass();
      case "known-hof-specialize" -> new KnownHofSpecializePass();
      case "demand-thunk-elision" -> new DemandThunkElisionPass();
      case "lambda-lift" -> new LambdaLiftPass();
      default -> throw new IllegalArgumentException("unknown JSTG opt pass " + name);
    };
  }

  /**
   * Re-file the per-binder facts intake for a rewritten document so the
   * new identity stays consumable by {@code Admission} and
   * {@code Writer}. Arity-sensitive facts are dropped exactly when a pass
   * changed the closure arity or RHS kind.
   *
   * <p>Local binder ordinals reset per top-level closure, so equal keys
   * across sibling closures name distinct binders. Carried facts resolve by
   * {@code Bind} identity first (passes often leave a {@code Bind} reference
   * untouched), then by per-top-level-scope key (in-place rewrites keep
   * local binds inside the same top-level bind; {@code LambdaLiftPass} lifts
   * to fresh global names that simply carry no facts). Like {@link
   * ghcjvm.compiler.Reader}, collided keys are omitted from the key-level
   * map while every carried {@code Bind} keeps its own exact facts.
   */
  static void carryFacts(Doc from, Doc to) {
    if (to == null || from == to) {
      return;
    }
    String version = ImportDirectLowering.docVersion(from);
    if (version == null) {
      version = Abi.JSTG_ABI.substring("jstg-".length());
    }
    // Untouched Bind references (identity) plus per-top-level-scope maps for
    // rebuilt binds. Identity covers passes that reuse Bind objects;
    // scope maps cover in-place nested rewrites.
    IdentityHashMap<Bind, Bind> identityOld = new IdentityHashMap<>();
    Map<String, Bind> oldTopBinds = new LinkedHashMap<>();
    Map<String, Map<String, Bind>> oldByTopScope = new LinkedHashMap<>();
    for (Item item : from.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          identityOld.put(b, b);
          String topKey = b.binder().id().key();
          oldTopBinds.put(topKey, b);
          Map<String, Bind> scope =
              oldByTopScope.computeIfAbsent(topKey, k -> new LinkedHashMap<>());
          collectOldNested(b, scope, identityOld);
        }
      }
    }
    Map<String, OptFacts> carriedKeyFacts = new HashMap<>();
    IdentityHashMap<Bind, OptFacts> carriedBindFacts = new IdentityHashMap<>();
    Set<String> seenKeys = new HashSet<>();
    Set<String> collidedKeys = new HashSet<>();
    boolean any = false;
    for (Item item : to.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind cur : g.binds()) {
          String topKey = cur.binder().id().key();
          if (carryOne(from, cur, topKey, true, identityOld, oldTopBinds, oldByTopScope,
              carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys)) {
            any = true;
          }
          carryNested(from, cur, topKey, identityOld, oldTopBinds, oldByTopScope,
              carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
        }
      }
    }
    if ((any || !carriedBindFacts.isEmpty()) && !"2.3-draft".equals(version)) {
      version = "2.3-draft";
    }
    ImportDirectLowering.registerDoc(to, version, carriedKeyFacts, carriedBindFacts);
  }

  /**
   * Resolve one rewritten {@code Bind} to its facts and record them.
   * Returns true when facts were carried for {@code cur}.
   */
  private static boolean carryOne(Doc from, Bind cur, String topKey, boolean isTop,
      IdentityHashMap<Bind, Bind> identityOld, Map<String, Bind> oldTopBinds,
      Map<String, Map<String, Bind>> oldByTopScope, Map<String, OptFacts> carriedKeyFacts,
      IdentityHashMap<Bind, OptFacts> carriedBindFacts, Set<String> seenKeys,
      Set<String> collidedKeys) {
    String key = cur.binder().id().key();
    if (!seenKeys.add(key)) {
      collidedKeys.add(key);
      carriedKeyFacts.remove(key);
    }
    Bind old = identityOld.get(cur);
    if (old == null) {
      if (isTop) {
        old = oldTopBinds.get(key);
      } else {
        Map<String, Bind> scope = oldByTopScope.get(topKey);
        if (scope != null) {
          old = scope.get(key);
        }
      }
    }
    OptFacts facts =
        old != null ? ImportDirectLowering.optFactsFor(from, old)
            : ImportDirectLowering.optFactsFor(from, key);
    if (facts == null) {
      return false;
    }
    OptFacts next = null;
    if (cur.rhs() instanceof Closure curCl) {
      if (old != null && old.rhs() instanceof Closure oldCl
          && oldCl.args().size() == curCl.args().size()) {
        next = facts;
      } else if (facts.tagSig() != null || facts.cpr() != null) {
        next = new OptFacts(facts.tagSig(), null, null, facts.cpr());
      }
    } else if (!(cur.rhs() instanceof Closure) && (facts.tagSig() != null || facts.cpr() != null)) {
      // Value-level facts survive a closure->constructor kind change;
      // arity facts cannot.
      next = new OptFacts(facts.tagSig(), null, null, facts.cpr());
    }
    if (next == null) {
      return false;
    }
    carriedBindFacts.put(cur, next);
    if (!collidedKeys.contains(key)) {
      carriedKeyFacts.put(key, next);
    }
    return true;
  }

  /** Recursively carry facts for the nested binds of one rewritten bind. */
  private static void carryNested(Doc from, Bind parent, String topKey,
      IdentityHashMap<Bind, Bind> identityOld, Map<String, Bind> oldTopBinds,
      Map<String, Map<String, Bind>> oldByTopScope, Map<String, OptFacts> carriedKeyFacts,
      IdentityHashMap<Bind, OptFacts> carriedBindFacts, Set<String> seenKeys,
      Set<String> collidedKeys) {
    if (parent.rhs() instanceof Closure c) {
      carryNestedExpr(from, c.body(), topKey, identityOld, oldTopBinds, oldByTopScope,
          carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
    }
  }

  private static void carryNestedExpr(Doc from, Expr e, String topKey,
      IdentityHashMap<Bind, Bind> identityOld, Map<String, Bind> oldTopBinds,
      Map<String, Map<String, Bind>> oldByTopScope, Map<String, OptFacts> carriedKeyFacts,
      IdentityHashMap<Bind, OptFacts> carriedBindFacts, Set<String> seenKeys,
      Set<String> collidedKeys) {
    if (e instanceof CaseE c) {
      carryNestedExpr(from, c.scrut(), topKey, identityOld, oldTopBinds, oldByTopScope,
          carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
      for (var a : c.alts()) {
        carryNestedExpr(from, a.rhs(), topKey, identityOld, oldTopBinds, oldByTopScope,
            carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        carryOne(from, b, topKey, false, identityOld, oldTopBinds, oldByTopScope,
            carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
        carryNested(from, b, topKey, identityOld, oldTopBinds, oldByTopScope, carriedKeyFacts,
            carriedBindFacts, seenKeys, collidedKeys);
      }
      carryNestedExpr(from, l.body(), topKey, identityOld, oldTopBinds, oldByTopScope,
          carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
    } else if (e instanceof TickE t) {
      carryNestedExpr(from, t.body(), topKey, identityOld, oldTopBinds, oldByTopScope,
          carriedKeyFacts, carriedBindFacts, seenKeys, collidedKeys);
    }
  }

  /** File every nested bind of one old top-level bind into its scope map. */
  private static void collectOldNested(
      Bind b, Map<String, Bind> scope, IdentityHashMap<Bind, Bind> identityOld) {
    if (b.rhs() instanceof Closure c) {
      collectOldNestedExpr(c.body(), scope, identityOld);
    }
  }

  private static void collectOldNestedExpr(
      Expr e, Map<String, Bind> scope, IdentityHashMap<Bind, Bind> identityOld) {
    if (e instanceof CaseE c) {
      collectOldNestedExpr(c.scrut(), scope, identityOld);
      for (var a : c.alts()) {
        collectOldNestedExpr(a.rhs(), scope, identityOld);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        identityOld.put(b, b);
        scope.put(b.binder().id().key(), b);
        collectOldNested(b, scope, identityOld);
      }
      collectOldNestedExpr(l.body(), scope, identityOld);
    } else if (e instanceof TickE t) {
      collectOldNestedExpr(t.body(), scope, identityOld);
    }
  }

  /** Every {@link Bind} in the document, top-level and nested. */
  static Map<String, Bind> allBinds(Doc doc) {
    Map<String, Bind> out = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.put(b.binder().id().key(), b);
          collectBinds(b, out);
        }
      }
    }
    return out;
  }

  private static void collectBinds(Bind b, Map<String, Bind> out) {
    if (b.rhs() instanceof Closure c) {
      collectExpr(c.body(), out);
    }
  }

  private static void collectExpr(Expr e, Map<String, Bind> out) {
    if (e instanceof CaseE c) {
      collectExpr(c.scrut(), out);
      for (var a : c.alts()) {
        collectExpr(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.put(b.binder().id().key(), b);
        collectBinds(b, out);
      }
      collectExpr(l.body(), out);
    } else if (e instanceof TickE t) {
      collectExpr(t.body(), out);
    }
  }
}
