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
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 28B: registry and pipeline driver for {@code opt :: MSTG -> MSTG}.
 *
 * <p>Specs: {@code "none"}/{@code ""} runs zero passes and returns the
 * document identically; {@code "default"} runs
 * {@code [char-builder-sink, peephole-licm, stream-fold, counted-array-loop,
 * peephole-licm, lambda-lift]}; otherwise a comma-separated pass list. Unknown names fail
 * closed with {@link IllegalArgumentException}. With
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
      return List.of(new CharBuilderSinkPass(), new PeepholeLicmPass(),
          new StreamFoldFusionPass(), new CountedArrayLoopPass(),
          new PeepholeLicmPass(), new LambdaLiftPass());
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
      case "char-builder-sink" -> new CharBuilderSinkPass();
      case "peephole-licm" -> new PeepholeLicmPass();
      case "stream-fold" -> new StreamFoldFusionPass();
      case "counted-array-loop" -> new CountedArrayLoopPass();
      case "lambda-lift" -> new LambdaLiftPass();
      default -> throw new IllegalArgumentException("unknown JSTG opt pass " + name);
    };
  }

  /**
   * Re-file the per-binder facts intake for a rewritten document so the
   * new identity stays consumable by {@code Admission} and
   * {@code Writer}. Arity-sensitive facts are dropped exactly when a pass
   * changed the closure arity or RHS kind.
   */
  static void carryFacts(Doc from, Doc to) {
    if (to == null || from == to) {
      return;
    }
    String version = ImportDirectLowering.docVersion(from);
    if (version == null) {
      version = Abi.JSTG_ABI.substring("jstg-".length());
    }
    Map<String, Bind> oldBinds = allBinds(from);
    Map<String, Bind> newBinds = allBinds(to);
    Map<String, OptFacts> carried = new HashMap<>();
    boolean any = false;
    for (Map.Entry<String, Bind> e : newBinds.entrySet()) {
      OptFacts facts = ImportDirectLowering.optFactsFor(from, e.getKey());
      if (facts == null) {
        continue;
      }
      Bind old = oldBinds.get(e.getKey());
      Bind cur = e.getValue();
      if (cur.rhs() instanceof Closure curCl) {
        if (old != null && old.rhs() instanceof Closure oldCl
            && oldCl.args().size() == curCl.args().size()) {
          carried.put(e.getKey(), facts);
          any = true;
        } else if (facts.tagSig() != null || facts.cpr() != null) {
          carried.put(e.getKey(),
              new OptFacts(facts.tagSig(), null, null, facts.cpr()));
          any = true;
        }
      } else if (!(cur.rhs() instanceof Closure)
          && (facts.tagSig() != null || facts.cpr() != null)) {
        // Value-level facts survive a closure->constructor kind change;
        // arity facts cannot.
        carried.put(e.getKey(), new OptFacts(facts.tagSig(), null, null, facts.cpr()));
        any = true;
      }
    }
    if (any && !"2.3-draft".equals(version)) {
      version = "2.3-draft";
    }
    ImportDirectLowering.registerDoc(to, version, carried);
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
