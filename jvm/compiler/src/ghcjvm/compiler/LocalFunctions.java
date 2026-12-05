// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/**
 * The local known functions of one top-level body (Goal 0005 freeze §7.6,
 * ADR 0012 sections 3 and 7).
 *
 * <p>A local known function is a {@code let} (not {@code let-no-escape})
 * binding whose right-hand side is a re-entrant closure with at least one
 * argument, where every use of its identity is the function of a call with
 * exactly its argument count, or an element of the {@code free} list of a
 * join point, of another local known function, or of its own closure. This
 * is the largest such set, computed as a fixed point, as
 * {@code scripts/goal0005_classify.py} computes it.
 *
 * <p>No closure object exists for one at run time: it becomes a block with
 * its own {@code Info}, whose extra parameters are its lifted free variables.
 */
final class LocalFunctions {
  private enum Use { CALL, FREE, OTHER }

  /*
   * Note [B3 Compiler Support Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot-path allocation discipline for the compiler support lane
   * (FrameBridge / PlanBridge / PlanCollectionBridge / Primops /
   * LocalFunctions / Wave9Region / Main driver helpers /
   * SourceDriver / SelfHostedBootstrapDriver / RefusalHistogram):
   * the absent-key sentinels below are shared statics (no per-query
   * empty set/list), and every scan uses indexed loops (no streams,
   * lambdas, or per-node iterators). The greatest-fixed-point
   * semantics and lifted-variable order are unchanged.
   */
  private static final List<Occurrence> NO_USES = List.of();
  private static final Set<String> NO_DEPENDENTS = Set.of();

  private record Occurrence(Use use, int args, String owner) {}

  private final Map<String, Closure> chosen;
  private final Map<String, List<Ident>> lifted = new HashMap<>();

  private LocalFunctions(Map<String, Closure> chosen) {
    this.chosen = chosen;
  }

  static final LocalFunctions NONE = new LocalFunctions(Map.of());

  /** The local known functions of {@code body}, a top-level closure's body. */
  static LocalFunctions of(Expr body) {
    Scan s = new Scan();
    s.expr(body);
    Map<String, Closure> chosen = new TreeMap<>(s.candidates);
    // Reverse-dependency worklist: removing a candidate can only invalidate
    // FREE uses owned by it, so only its dependents need rechecking.
    // Preserves the exact greatest-fixed-point semantics without copying the
    // key set every round.
    Map<String, Set<String>> dependents = new HashMap<>();
    for (Map.Entry<String, List<Occurrence>> e : s.uses.entrySet()) {
      String key = e.getKey();
      List<Occurrence> occs = e.getValue();
      for (int i = 0, n = occs.size(); i < n; i++) {
        Occurrence o = occs.get(i);
        if (o.use() == Use.FREE && o.owner() != null) {
          dependents.computeIfAbsent(o.owner(), k -> new HashSet<>()).add(key);
        }
      }
    }
    ArrayDeque<String> queue = new ArrayDeque<>();
    for (String key : chosen.keySet()) {
      if (hasBadUse(key, chosen.get(key).args().size(), s, chosen)) {
        queue.add(key);
      }
    }
    while (!queue.isEmpty()) {
      String key = queue.removeFirst();
      if (!chosen.containsKey(key)) {
        continue;
      }
      if (!hasBadUse(key, chosen.get(key).args().size(), s, chosen)) {
        continue;
      }
      chosen.remove(key);
      // B3 Compiler Support Perf: shared absent-key sentinel, no per-query empty set.
      for (String dep : dependents.getOrDefault(key, NO_DEPENDENTS)) {
        if (chosen.containsKey(dep)) {
          queue.add(dep);
        }
      }
    }
    return new LocalFunctions(Map.copyOf(chosen));
  }

  private static boolean hasBadUse(String key, int arity, Scan s, Map<String, Closure> chosen) {
    // B3 Compiler Support Perf: indexed scan over a shared sentinel.
    List<Occurrence> occs = s.uses.getOrDefault(key, NO_USES);
    for (int i = 0, n = occs.size(); i < n; i++) {
      Occurrence o = occs.get(i);
      boolean ok = switch (o.use()) {
        case CALL -> o.args() == arity;
        case FREE -> s.joins.contains(o.owner()) || chosen.containsKey(o.owner()) || o.owner().equals(key);
        case OTHER -> false;
      };
      if (!ok) {
        return true;
      }
    }
    return false;
  }

  boolean contains(Ident id) {
    return chosen.containsKey(id.key());
  }

  int arity(Ident id) {
    return chosen.get(id.key()).args().size();
  }

  /**
   * The lifted free variables of local known function {@code id}: the free
   * lists of every local known function reachable from it through free lists,
   * minus the local known functions, each variable once, in the order a
   * depth-first walk of those lists meets it.
   */
  List<Ident> lifted(Ident id) {
    return lifted.computeIfAbsent(id.key(), k -> {
      List<Ident> out = new ArrayList<>();
      // B3: one set serves both roles. A key already expanded is never
      // re-expanded (the old {@code visited} role); an ident already emitted
      // is never re-emitted (the old {@code seen} role). The merge is sound
      // because a chosen key can never take the emit branch (the
      // {@code chosen.containsKey} arm always wins), so no ident is ever
      // wrongly suppressed by an expanded-function key.
      walk(k, new HashSet<>(), out);
      return List.copyOf(out);
    });
  }

  private void walk(String key, Set<String> expandedOrEmitted, List<Ident> out) {
    if (!expandedOrEmitted.add(key)) {
      return;
    }
    // B3 Compiler Support Perf: indexed scan, no per-node iterator.
    List<Ident> free = chosen.get(key).free();
    for (int i = 0, n = free.size(); i < n; i++) {
      Ident v = free.get(i);
      if (chosen.containsKey(v.key())) {
        walk(v.key(), expandedOrEmitted, out);
      } else if (expandedOrEmitted.add(v.key())) {
        out.add(v);
      }
    }
  }

  /** Every use of every local identity in one body, and the candidate and join bindings. */
  private static final class Scan {
    final Map<String, Closure> candidates = new HashMap<>();
    final Set<String> joins = new LinkedHashSet<>();
    final Map<String, List<Occurrence>> uses = new HashMap<>();

    void note(Ident id, Use use, int args, String owner) {
      uses.computeIfAbsent(id.key(), x -> new ArrayList<>()).add(new Occurrence(use, args, owner));
    }

    void value(Arg a) {
      if (a instanceof VarArg va) {
        note(va.id(), Use.OTHER, 0, null);
      }
    }

    /** Indexed argument scan: no per-node lambda or iterator (see Note [B3 Compiler Support Perf]). */
    void values(List<Arg> args) {
      for (int i = 0, n = args.size(); i < n; i++) {
        value(args.get(i));
      }
    }

    void expr(Expr e) {
      switch (e) {
        case App app -> {
          note(app.fun(), Use.CALL, app.args().size(), null);
          values(app.args());
        }
        case LitE l -> {}
        case ConE c -> values(c.args());
        case OpE op -> values(op.args());
        case CaseE c -> {
          expr(c.scrut());
          List<Alt> alts = c.alts();
          for (int i = 0, n = alts.size(); i < n; i++) {
            expr(alts.get(i).rhs());
          }
        }
        case LetE let -> {
          List<Bind> binds = let.binds();
          for (int i = 0, n = binds.size(); i < n; i++) {
            Bind b = binds.get(i);
            String key = b.binder().id().key();
            switch (b.rhs()) {
              case Closure cl -> {
                if (let.noEscape()) {
                  joins.add(key);
                } else if (cl.update().equals("reentrant") && !cl.args().isEmpty()) {
                  candidates.put(key, cl);
                }
                List<Ident> free = cl.free();
                for (int j = 0, m = free.size(); j < m; j++) {
                  note(free.get(j), Use.FREE, 0, key);
                }
                expr(cl.body());
              }
              case ConRhs con -> values(con.args());
            }
          }
          expr(let.body());
        }
        case TickE t -> expr(t.body());
      }
    }
  }
}
