// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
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
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28E: {@code [Char]} append/escape/builder sinking
 * ({@code "char-builder-sink"}).
 *
 * <p>Gate 1 findings (real {@code -O1 -fdicts-strict -fspec-constr
 * -flate-dmd-danal -funbox-small-strict-fields} {@code json-parse-render}
 * {@code Main.jstg.json} / {@code Jstg.Json.jstg.json}): the renderer
 * allocates millions of transient {@code (:)} / {@code Thunk} cells through
 * three structural shapes, all matched here by shape (never by benchmark
 * module or binder names):
 *
 * <ul>
 *   <li>Short ASCII static strings ( {@code ","}, {@code "["}, {@code "]"},
 *       {@code "{"}, {@code "}"}, {@code "\""}, {@code "null"},
 *       {@code "true"}, {@code "false"}, {@code "\\n"}, ... ) sit behind
 *       top-level {@code StringItem} bytes and reach the heap only through
 *       {@code unpackCString#} / {@code unpackAppendCString#} helper calls
 *       ({@code 17 + 18} sites in {@code Main}, {@code 21 + 37} in
 *       {@code Jstg.Json}).</li>
 *   <li>{@code [] ++ ys} / {@code xs ++ []} identity appends ({@code [] ++
 *       lvl29}, {@code sc2 ++ []}, ...).</li>
 *   <li>Left-nested {@code (xs ++ ys) ++ zs} through single-use lets, which
 *       copy {@code xs} twice per nesting level.</li>
 * </ul>
 *
 * <p>Rules (all fail-closed; every gate below refuses the site when it does
 * not hold):
 *
 * <ol>
 *   <li><b>{@code append-assoc}.</b> {@code let t = x ++ y in (... t ++ z ...)}
 *       with exactly one use of {@code t}, in first-argument position, no
 *       closure boundary and no shadowing of {@code x}/{@code y} on the path,
 *       rewrites to {@code let f = y ++ z in (... x ++ f ...)} with the dead
 *       {@code t} binding dropped. Denotationally identical on all inputs
 *       including {@code _|_}; forcing order ({@code x} spine, then
 *       {@code y}, then {@code z}) is unchanged.</li>
 *   <li><b>{@code append-nil-left}.</b> {@code [] ++ ys -> ys}.</li>
 *   <li><b>{@code append-nil-right}.</b> {@code xs ++ [] -> xs}.</li>
 *   <li><b>{@code unpack-cstring}.</b> {@code unpackCString# s} with
 *       {@code s} resolving to short printable-ASCII bytes ({@code len <= 8},
 *       no NUL, no bytes {@code >= 0x80}) unrolls to a direct {@code (:)} /
 *       {@code C#} chain ending in {@code []}. Laziness-equivalent: the tail
 *       is not forced until the last cons cell is demanded.</li>
 *   <li><b>{@code unpack-append}.</b> {@code unpackAppendCString# s rest}
 *       unrolls the same way with tail {@code rest}.</li>
 * </ol>
 *
 * <p>Function identity is structural: {@code ++} is an application whose
 * function is named {@code ++} and declared in {@code doc.externals()} with
 * arity 2 (likewise {@code unpackCString#}/1,
 * {@code unpackAppendCString#}/2, and the {@code []} value external with
 * arity 0); constructor shapes ({@code :} with 2 fields, {@code []} with 0,
 * {@code C#} with 1) are confirmed against {@code doc.constructors()}.
 * Builder identity is structural too: a builder is any top-level closure
 * applied (fully, to atomic arguments, with all-{@code LIFTED} parameters)
 * in head position of {@code ++}; no function or module name is ever
 * consulted.
 *
 * <ol>
 *   <li value="6"><b>{@code builder-sink}.</b> {@code let h = f(args) in
 *       (... h ++ t ...)} (single use, head position, no closure boundary,
 *       no shadowing on the path) and the top-level-thunk equivalent
 *       {@code hv ++ t} with {@code hv = f(args)} rewrite to
 *       {@code f_sink(args..., t)}, where the synthesized top-level
 *       {@code f_sink(params..., tail)} is {@code f}'s body with
 *       {@code ++ tail} pushed into every return position: self-calls become
 *       {@code f_sink} calls, {@code []} becomes {@code tail},
 *       {@code x:[]} becomes {@code x:tail}, nested appends
 *       re-associate, pure {@code (:)} cells thread the tail through, and a
 *       cold non-sinkable call floats over the tail
 *       ({@code let w = call in w ++ tail}); anything else (primops,
 *       literals, non-{@code :} constructors) refuses the site. The worker lands in
 *       the builder's group (marked recursive) and shares the builder's
 *       update/ccs/free/reps. Case-bound builder results
 *       ({@code case (f x) of w -> ... w ++ t ...}) are left alone: dropping
 *       the case would change what is forced, so that shape stays a
 *       follow-up.</li>
 *   <li value="7"><b>{@code builder-sink} unpack tails.</b> A builder return
 *       of {@code unpackCString# s} unrolls directly onto {@code tail}, and
 *       {@code unpackAppendCString# s rest} unrolls its static prefix onto a
 *       fresh {@code w = rest ++ tail} thunk (or directly onto
 *       {@code tail} when {@code rest} is {@code []}). When the prefix is
 *       not a short printable-ASCII static, the tail still threads through:
 *       {@code unpackAppendCString# s rest ++ tail} becomes
 *       {@code let w = rest ++ tail in unpackAppendCString# s w}. Every
 *       variant is denotationally {@code R ++ tail} with the head cells
 *       demanded before {@code tail}, never after.</li>
 *   <li value="8"><b>{@code builder-sink} cross-builder.</b> A builder
 *       return of {@code g(gargs)} where {@code g} is another sinkable
 *       top-level builder (reentrant, all-{@code LIFTED} parameters, empty
 *       capture, exact arity) becomes {@code g_sink(gargs..., tail)}.
 *       Workers pre-register their {@code _sink} ident before pushing, so
 *       mutual recursion ({@code render}-like loops calling each other)
 *       sinks on both edges instead of refusing the cycle; a failed attempt
 *       rolls back every worker minted during it, so no dangling worker
 *       reference can survive.</li>
 *   <li value="9"><b>{@code builder-sink} deep-sink.</b> After pushing
 *       {@code tail} into a non-recursive {@code let} body, a nested
 *       {@code let w = v ++ tail in ...} whose {@code v} is bound in the
 *       same group to a single-use builder call {@code v = g(gargs)} (no
 *       self-reference, no other use, {@code tail} unshadowed on the path)
 *       rewrites the bind to {@code v = g_sink(gargs..., tail)} and inlines
 *       {@code w := v}. This turns one-copy-per-level compositions into
 *       zero-copy tail threading without changing forcing order: both the
 *       old thunk and the new one demand the builder spine before
 *       {@code tail}.</li>
 * </ol>
 *
 * <ol>
 *   <li value="10"><b>{@code builder-sink} through thunks.</b> The single-use
 *       search also descends into nested non-recursive
 *       {@code updatable}/{@code single-entry} thunk bodies: a use
 *       {@code h ++ t} inside {@code let w = h ++ t in ...} sinks exactly
 *       like a direct use (the worker replaces the append in {@code w}'s
 *       body and {@code w}'s {@code free} list is repaired). This composes
 *       with {@code cons-append}: a builder result flowing into a cons cell
 *       that is then appended sinks through the minted tail thunk with no
 *       copy. Evaluation order is unchanged (the updatable/single-entry
 *       thunk is entered at most once, and the worker demands the builder
 *       spine before the tail exactly like the original append).</li>
 *   <li value="11"><b>{@code take-eq-prefix}.</b> {@code case ($w...take ww
 *       s) of p -> case (eqString p needle) of {True -> A; False -> B}} with
 *       {@code needle} resolving through top-level statics (string items,
 *       {@code unpackCString#}, {@code unpackAppendCString#}, {@code (:)}
 *       chains of character literals) to ASCII bytes of length {@code k}
 *       ({@code 0 <= k <= 8}) and {@code ww} statically equal to
 *       {@code k} becomes an inline unrolled prefix match on {@code s}
 *       (nested {@code (:)} / {@code C#} cases with one {@code ord#} +
 *       literal-alt case per character), returning {@code A} after
 *       {@code k} matches and {@code B} on any mismatch or short spine.
 *       Zero {@code (:)} cells are allocated. When {@code ww} is statically
 *       below {@code k} the whole expression is constantly {@code B}.
 *       Guards (fail-closed): single-default-alt outer case, exact
 *       {@code True}/{@code False} inner alts, {@code p} and the inner
 *       binder unreferenced in {@code A}/{@code B}, statically terminating
 *       {@code ww}, fully static ASCII needle. When the needle or the
 *       length is dynamic (such as the benchmark's computed replacement
 *       text), the same shape instead calls the shared module-level
 *       recursive worker {@code cbs_eqTakePrefix} (an exact denotational
 *       match for {@code eqString ($wunsafeTake ww s) needle}, including
 *       its whole-list behavior for short lengths) and cases on the
 *       result. Guards: integer or variable length, variable list and
 *       needle, {@code p} absent from the call.
 *       </li>
 *   <li value="12"><b>{@code elem-static}.</b> {@code elem dict x xs} with
 *       the standard character-equality dictionary, {@code x} a variable,
 *       and {@code xs} resolving through the same static chain to
 *       {@code k} ASCII bytes ({@code 0 <= k <= 8}) becomes an inline
 *       {@code C#} + {@code ord#} literal cascade returning
 *       {@code True}/{@code False} constructor values, with no list spine,
 *       dictionary dispatch, or per-element method call. Guards: the
 *       dictionary is the imported character-equality dictionary, the list
 *       is fully static ASCII, and the element is atomic.</li>
 * </ol>
 *
 * <p>All matching stays structural: no benchmark module, binder, or
 * function name is ever consulted (library shapes such as {@code ++},
 * {@code unpackCString#}, {@code eqString}, the list/boolean/character
 * constructors, and the character-equality dictionary are identified by
 * declaration-table shape, never by benchmark origin). New rewrites reuse
 * the existing {@code builder-sink} counters (thunk descent is a sub-step
 * of the enclosing site, counted once at that site); the prefix rules carry
 * their own {@code take-eq-prefix} / {@code elem-static} counters.
 */
public final class CharBuilderSinkPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "char-builder-sink";

  /** Longest static byte string unrolled into a cons chain. */
  private static final int MAX_UNROLL = 8;

  private int freshSeq;
  private Set<String> taken;
  private Map<String, byte[]> strings;
  private Map<String, Constructor> ctors;
  private Map<String, External> exts;
  private Ident consColon;
  private Ident consNilCon;
  private Ident conChar;
  private Ident nilValue;
  private boolean canUnroll;
  /** Nullary/leaf constructors and types for the prefix-match rules. */
  private Ident conTrue;
  private Ident conFalse;
  private Ident conCharU;
  private Ident conIntBox;
  private Ident tyChar;
  private Ident tyList;
  private Map<String, TyConEntry> tycons;
  /** Pre-pass snapshot of every top-level bind, by key. */
  private Map<String, Bind> topBinds;
  /** Pre-pass group index (into the rebuilt item list) per top-level key. */
  private Map<String, Integer> topGroupIdx;
  /** Rewritten top-level binds, filled as groups are processed. */
  private Map<String, Bind> rewrittenTop;
  /** Synthesized tail-specialized builders, by source builder key. */
  private Map<String, Ident> sinks;
  /** Keys of synthesized workers: never re-sink a sink. */
  private Set<String> sinkKeys;
  /** New binds appended to their source group after traversal. */
  private List<PendingSink> pendingSinks;
  /** Dynamic prefix-match worker, minted once per module (see below). */
  private Ident eqTakeWorker;
  /** Module-top-level worker binds appended as one trailing group. */
  private List<Bind> pendingTopWorkers;
  /** Owning document identity: synthesized top-level workers need global idents. */
  private String docModule;
  private String docUnit;

  private record PendingSink(int groupIdx, Bind bind) {}

  /** TEMPORARY diagnostics (removed before commit): pushTail failure points. */
  private static boolean debug() {
    return System.getProperty("w28e.debug") != null;
  }

  private static void dbg(String fKey, String where, Object r) {
    if (!debug()) {
      return;
    }
    String s;
    if (r instanceof App a) {
      StringBuilder sb = new StringBuilder("App(").append(a.fun().name()).append(")");
      s = sb.toString();
    } else if (r instanceof ConE c) {
      s = "ConE(" + c.con().name() + "," + c.args().size() + ")";
    } else if (r instanceof CaseE) {
      s = "CaseE";
    } else if (r instanceof LetE) {
      s = "LetE";
    } else if (r instanceof TickE) {
      s = "TickE";
    } else {
      s = String.valueOf(r);
    }
    System.out.println("w28e-dbg pushTail-null fKey=" + fKey + " at=" + where + " r=" + s);
  }

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    docModule = doc.module();
    docUnit = doc.unit();
    tycons = doc.tycons() == null ? Map.of() : doc.tycons();
    freshSeq = 0;
    taken = new LinkedHashSet<>();
    strings = new LinkedHashMap<>();
    ctors = doc.constructors() == null ? Map.of() : doc.constructors();
    exts = doc.externals() == null ? Map.of() : doc.externals();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          taken.add(b.binder().id().key());
        }
      } else if (item instanceof StringItem s) {
        taken.add(s.binder().id().key());
        strings.put(s.binder().id().key(), s.bytes().clone());
      }
    }
    for (String k : ctors.keySet()) {
      taken.add(k);
    }
    for (String k : exts.keySet()) {
      taken.add(k);
    }
    topBinds = new LinkedHashMap<>();
    topGroupIdx = new LinkedHashMap<>();
    rewrittenTop = new LinkedHashMap<>();
    sinks = new LinkedHashMap<>();
    sinkKeys = new LinkedHashSet<>();
    pendingSinks = new ArrayList<>();
    eqTakeWorker = null;
    pendingTopWorkers = new ArrayList<>();
    int groupIdx = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          topBinds.put(b.binder().id().key(), b);
          topGroupIdx.put(b.binder().id().key(), groupIdx);
          collectTakenBinders(b.rhs());
        }
      }
      groupIdx++;
    }
    consColon = findCon(":", 2);
    consNilCon = findCon("[]", 0);
    conChar = findCon("C#", 1);
    conTrue = findCon("True", 0);
    conFalse = findCon("False", 0);
    conCharU = findCon("C#", 1);
    conIntBox = findCon("I#", 1);
    tyChar = findTycon("Char");
    tyList = findTycon("List");
    nilValue = findNilValue();
    canUnroll = consColon != null && consNilCon != null && conChar != null && nilValue != null;
    Set<String> nilVars = new LinkedHashSet<>();
    if (nilValue != null) {
      nilVars.add(nilValue.key());
    }
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof ConRhs c && isNilCon(c.con()) && c.args().isEmpty()) {
            nilVars.add(b.binder().id().key());
          }
        }
      }
    }
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          binds.add(rewriteTopBind(ctx, b, nilVars));
        }
        items.add(new BindGroup(g.rec(), List.copyOf(binds)));
      } else {
        items.add(item);
      }
    }
    if (!pendingSinks.isEmpty()) {
      List<Item> grown = new ArrayList<>();
      for (Item item : items) {
        if (item instanceof BindGroup g) {
          List<Bind> binds = new ArrayList<>(g.binds());
          boolean rec = g.rec();
          for (PendingSink p : pendingSinks) {
            if (p.groupIdx() == grown.size()) {
              binds.add(p.bind());
              rec = true;
            }
          }
          grown.add(new BindGroup(rec, List.copyOf(binds)));
        } else {
          grown.add(item);
        }
      }
      items = grown;
    }
    if (!pendingTopWorkers.isEmpty()) {
      items.add(new BindGroup(true, List.copyOf(pendingTopWorkers)));
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /** Every binder key declared inside {@code rhs} (args, lets, cases). */
  private void collectTakenBinders(Rhs rhs) {
    if (rhs instanceof Closure c) {
      for (Binder a : c.args()) {
        taken.add(a.id().key());
      }
      collectTakenExpr(c.body());
    } else if (rhs instanceof ConRhs c) {
      for (Arg a : c.args()) {
        if (a instanceof VarArg v) {
          taken.add(v.id().key());
        }
      }
    }
  }

  private void collectTakenExpr(Expr e) {
    if (e instanceof CaseE c) {
      collectTakenExpr(c.scrut());
      taken.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          taken.add(b.id().key());
        }
        collectTakenExpr(a.rhs());
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        taken.add(b.binder().id().key());
        collectTakenBinders(b.rhs());
      }
      collectTakenExpr(l.body());
    } else if (e instanceof TickE t) {
      collectTakenExpr(t.body());
    }
  }

  private static Set<String> withoutBinders(Set<String> vars, List<Binder> binders) {
    if (vars.isEmpty() || binders.isEmpty()) {
      return vars;
    }
    Set<String> out = null;
    for (Binder b : binders) {
      String k = b.id().key();
      if (vars.contains(k)) {
        if (out == null) {
          out = new LinkedHashSet<>(vars);
        }
        out.remove(k);
      }
    }
    return out == null ? vars : out;
  }

  private Bind rewriteTopBind(OptCtx ctx, Bind b, Set<String> nilVars) {
    if (b.rhs() instanceof Closure c) {
      Set<String> scopeNil = withoutBinders(nilVars, c.args());
      Expr body = rewriteExpr(ctx, c.body(), scopeNil);
      Bind out;
      if (body != c.body()) {
        out = new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
            c.args(), body, c.typeReps(), c.deadEnd()));
      } else {
        out = b;
      }
      rewrittenTop.put(b.binder().id().key(), out);
      return out;
    }
    rewrittenTop.put(b.binder().id().key(), b);
    return b;
  }

  private Bind rewriteBind(OptCtx ctx, Bind b, Set<String> nilVars) {
    if (b.rhs() instanceof Closure c) {
      Set<String> scopeNil = withoutBinders(nilVars, c.args());
      Expr body = rewriteExpr(ctx, c.body(), scopeNil);
      if (body != c.body()) {
        return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
            c.args(), body, c.typeReps(), c.deadEnd()));
      }
    }
    return b;
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, Set<String> nilVars) {
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut(), nilVars);
      Set<String> afterScrut = withoutBinders(nilVars, List.of(c.binder()));
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Set<String> altNil = withoutBinders(afterScrut, a.binders());
        Expr rhs = rewriteExpr(ctx, a.rhs(), altNil);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      CaseE out = !changed ? c
          : new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
      Expr pre = tryTakeEqPrefix(ctx, out);
      return pre != null ? pre : out;
    }
    if (e instanceof LetE l) {
      Set<String> inner = new LinkedHashSet<>(nilVars);
      for (Bind b : l.binds()) {
        inner.remove(b.binder().id().key());
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof ConRhs cr && isNilCon(cr.con()) && cr.args().isEmpty()) {
          inner.add(b.binder().id().key());
        } else if (b.rhs() instanceof Closure cl && cl.args().isEmpty()
            && cl.body() instanceof App a && a.args().isEmpty()
            && nilValue != null && a.fun().key().equals(nilValue.key())) {
          inner.add(b.binder().id().key());
        }
      }
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = rewriteBind(ctx, b, l.rec() ? inner : nilVars);
        if (nb != b) {
          changed = true;
        }
        binds.add(nb);
      }
      Expr body = rewriteExpr(ctx, l.body(), inner);
      if (body != l.body()) {
        changed = true;
      }
      LetE rebuilt = changed
          ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body)
          : l;
      Expr assoc = tryAssocLet(ctx, rebuilt);
      if (assoc != null) {
        return assoc;
      }
      Expr consAppend = tryConsAppendLet(ctx, rebuilt);
      if (consAppend != null) {
        return consAppend;
      }
      Expr sink = trySinkLet(ctx, rebuilt, nilVars);
      if (sink != null) {
        return sink;
      }
      return rebuilt;
    }
    if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), nilVars);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    if (e instanceof App a) {
      return tryAppRules(ctx, a, nilVars);
    }
    return e;
  }

  // ------------------------------------------------------------ rule: assoc
  private Expr tryAssocLet(OptCtx ctx, LetE l) {
    if (l.rec()) {
      return null;
    }
    for (Bind t : l.binds()) {
      Expr r = tryAssocOne(ctx, l, t);
      if (r != null) {
        return r;
      }
    }
    return null;
  }

  private Expr tryAssocOne(OptCtx ctx, LetE l, Bind t) {
    if (!(t.rhs() instanceof Closure tc) || !tc.args().isEmpty()) {
      return null;
    }
    if (!(tc.body() instanceof App plus) || !isAppendFun(plus) || plus.args().size() != 2) {
      return null;
    }
    if (!(plus.args().get(0) instanceof VarArg xa)
        || !(plus.args().get(1) instanceof VarArg ya)) {
      return null;
    }
    String tk = t.binder().id().key();
    String xk = xa.id().key();
    String yk = ya.id().key();
    if (tk.equals(xk) || tk.equals(yk)) {
      return null;
    }
    for (Bind s : l.binds()) {
      if (s == t) {
        continue;
      }
      String sk = s.binder().id().key();
      if (sk.equals(xk) || sk.equals(yk)) {
        return null;
      }
      if (countUses(s.rhs(), tk) != 0) {
        return null;
      }
    }
    if (countUses(tc.body(), tk) != 0) {
      return null;
    }
    ctx.recordMatch(NAME, "append-assoc");
    if (countUses(l.body(), tk) != 1) {
      return null;
    }
    UseSite use = findUse(l.body(), tk);
    if (use == null || use.inClosure() || use.binders().contains(tk)) {
      return null;
    }
    if (!(use.node() instanceof App ua) || !isAppendFun(ua) || ua.args().size() != 2) {
      return null;
    }
    if (!ua.fun().key().equals(plus.fun().key())) {
      return null;
    }
    if (!(ua.args().get(0) instanceof VarArg ut)
        || !ut.id().key().equals(tk)
        || !(ua.args().get(1) instanceof VarArg za)) {
      return null;
    }
    if (use.binders().contains(xk) || use.binders().contains(yk)) {
      return null;
    }
    Ident y = ya.id();
    Ident z = za.id();
    Ident f = freshLocal("cbs_append");
    Closure fCl = new Closure(tc.update(), tc.ccs(), captureFor(List.of(y, z)), List.of(),
        new App(plus.fun(), List.of(new VarArg(y), new VarArg(z))),
        tc.typeReps(), tc.deadEnd());
    Expr inner = new App(plus.fun(),
        List.of(new VarArg(xa.id()), new VarArg(f)));
    Expr wrapped = new LetE(false, false,
        List.of(new Bind(new Binder(f, List.of(Rep.LIFTED), false), fCl)), inner);
    Expr body = replaceAt(l.body(), use.path(), wrapped, tk);
    if (body == null) {
      return null;
    }
    List<Bind> binds = new ArrayList<>();
    for (Bind b : l.binds()) {
      if (b != t) {
        binds.add(b);
      }
    }
    ctx.recordRewrite(NAME, "append-assoc");
    if (binds.isEmpty()) {
      return body;
    }
    return new LetE(l.noEscape(), false, List.copyOf(binds), body);
  }

  // --------------------------------------------- rule: cons-append (W28E JFR)
  //
  // <p>Local single-use {@code (h : t) ++ rhs}: when a non-recursive
  // {@code LetE} binds {@code c = (:) h t} (a {@link ConRhs} cons cell) used
  // exactly once, in head position of {@code ++}, with no closure boundary
  // and no shadowing of the cell's head/tail on the path, rewrite to
  // {@code let w = t ++ rhs in (:) h w} and drop {@code c}. Denotationally
  // {@code (h : t) ++ rhs === h : (t ++ rhs)} on all inputs including
  // {@code _|_} (neither side forces {@code h}, {@code t} or {@code rhs}
  // before producing the head cons), and the new {@code t ++ rhs} append
  // is immediately visible to {@code builder-sink} in the next rewrite
  // pass.
  private Expr tryConsAppendLet(OptCtx ctx, LetE l) {
    if (l.rec() || consColon == null) {
      return null;
    }
    for (Bind c : l.binds()) {
      Expr r = tryConsAppendOne(ctx, l, c);
      if (r != null) {
        return r;
      }
    }
    return null;
  }

  private Expr tryConsAppendOne(OptCtx ctx, LetE l, Bind c) {
    if (!(c.rhs() instanceof ConRhs cr) || !cr.con().key().equals(consColon.key())
        || cr.args().size() != 2 || !(cr.args().get(1) instanceof VarArg t)) {
      return null;
    }
    Arg h = cr.args().get(0);
    String ck = c.binder().id().key();
    String tk = t.id().key();
    if (ck.equals(tk)) {
      return null;
    }
    String hk = h instanceof VarArg hv ? hv.id().key() : null;
    if (ck.equals(hk)) {
      return null;
    }
    for (Bind s : l.binds()) {
      if (s == c) {
        continue;
      }
      // A sibling binding either side of the cell would be captured
      // wrongly when the head/tail references move to the use site
      // (non-recursive lets scope every bind in the body).
      String sk = s.binder().id().key();
      if (sk.equals(ck) || sk.equals(tk) || sk.equals(hk)) {
        return null;
      }
      if (countUses(s.rhs(), ck) != 0) {
        return null;
      }
    }
    if (countUses(cr, ck) != 0) {
      return null;
    }
    ctx.recordMatch(NAME, "cons-append");
    if (countUses(l.body(), ck) != 1) {
      return null;
    }
    UseSite use = findUse(l.body(), ck);
    if (use == null || use.inClosure() || use.binders().contains(ck)) {
      return null;
    }
    if (!(use.node() instanceof App ua) || !isAppendFun(ua) || ua.args().size() != 2) {
      return null;
    }
    if (!(ua.args().get(0) instanceof VarArg uc) || !uc.id().key().equals(ck)
        || !(ua.args().get(1) instanceof VarArg rhs)) {
      return null;
    }
    // The head/tail references move from the bind scope to the use site:
    // refuse when the path rebinds them. (The rhs stays at its own site.)
    if (use.binders().contains(tk)
        || (hk != null && use.binders().contains(hk))) {
      return null;
    }
    Constructor colon = ctors.get(consColon.key());
    if (colon == null || colon.fieldReps() == null || colon.fieldReps().size() != 2) {
      return null;
    }
    Ident w = freshLocal("cbs_ca");
    Closure wc = new Closure("updatable", "current",
        captureFor(List.of(t.id(), rhs.id())),
        List.of(),
        new App(ua.fun(), List.of(new VarArg(t.id()), new VarArg(rhs.id()))),
        List.of(Rep.LIFTED), false);
    Expr inner = new ConE(cr.con(), List.of(h, new VarArg(w)), List.of());
    Expr wrapped = new LetE(false, false,
        List.of(new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc)), inner);
    Expr body = replaceAt(l.body(), use.path(), wrapped, ck);
    if (body == null) {
      return null;
    }
    List<Bind> binds = new ArrayList<>();
    for (Bind b : l.binds()) {
      if (b != c) {
        binds.add(b);
      }
    }
    ctx.recordRewrite(NAME, "cons-append");
    if (binds.isEmpty()) {
      return body;
    }
    return new LetE(l.noEscape(), false, List.copyOf(binds), body);
  }

  private int countUses(Rhs rhs, String key) {
    if (rhs instanceof Closure c) {
      return countUses(c.body(), key);
    }
    if (rhs instanceof ConRhs c) {
      int n = 0;
      for (Arg a : c.args()) {
        if (a instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    return 0;
  }

  private int countUses(Expr e, String key) {
    if (e instanceof App a) {
      int n = a.fun().key().equals(key) ? 1 : 0;
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof ConE c) {
      int n = 0;
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof OpE o) {
      int n = 0;
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof CaseE c) {
      int n = countUses(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countUses(a.rhs(), key);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        n += countUses(b.rhs(), key);
      }
      return n + countUses(l.body(), key);
    }
    if (e instanceof TickE t) {
      return countUses(t.body(), key);
    }
    return 0;
  }

  private record UseSite(Expr node, List<Step> path, Set<String> binders, boolean inClosure) {}

  private record Step(int kind, int index) {}

  private static final int SCRUT = 0;
  private static final int ALT = 1;
  private static final int LET_BODY = 2;
  private static final int TICK_BODY = 3;
  /** Descend into binds[i]'s empty-argument thunk body. */
  private static final int BIND_BODY = 4;

  private UseSite findUse(Expr root, String key) {
    List<Step> path = new ArrayList<>();
    Set<String> binders = new LinkedHashSet<>();
    return findUse(root, key, path, binders, false);
  }

  private UseSite findUse(Expr e, String key, List<Step> path, Set<String> binders,
      boolean inClosure) {
    if (e instanceof App a) {
      boolean hit = a.fun().key().equals(key);
      if (!hit) {
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(key)) {
            hit = true;
            break;
          }
        }
      }
      if (hit) {
        return new UseSite(e, List.copyOf(path), Set.copyOf(binders), inClosure);
      }
      return null;
    }
    if (e instanceof CaseE c) {
      path.add(new Step(SCRUT, -1));
      UseSite s = findUse(c.scrut(), key, path, binders, inClosure);
      path.remove(path.size() - 1);
      if (s != null) {
        return s;
      }
      binders.add(c.binder().id().key());
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        List<String> added = new ArrayList<>();
        for (Binder b : a.binders()) {
          if (binders.add(b.id().key())) {
            added.add(b.id().key());
          }
        }
        path.add(new Step(ALT, i));
        UseSite r = findUse(a.rhs(), key, path, binders, inClosure);
        path.remove(path.size() - 1);
        binders.removeAll(added);
        if (r != null) {
          return r;
        }
      }
      binders.remove(c.binder().id().key());
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        binders.add(b.binder().id().key());
      }
      // A use inside a nested at-most-once thunk body is transparent to
      // sinking (the thunk is entered at most once, so pushing the append
      // into it changes neither demand order nor sharing). Function bodies
      // (non-empty arguments) and other re-enterable closures stay an
      // opaque closure boundary, as before.
      UseSite thru = null;
      boolean abort = false;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        if (!(b.rhs() instanceof Closure cl)) {
          continue;
        }
        if (!cl.args().isEmpty() || !isTransparentThunk(cl)) {
          if (findUse(cl.body(), key, path, binders, true) != null) {
            abort = true;
            break;
          }
          continue;
        }
        path.add(new Step(BIND_BODY, i));
        UseSite s = findUse(cl.body(), key, path, binders, inClosure);
        path.remove(path.size() - 1);
        if (s != null) {
          if (thru != null) {
            thru = null;
            abort = true;
            break;
          }
          thru = s;
        }
      }
      UseSite found = null;
      if (!abort && thru == null) {
        path.add(new Step(LET_BODY, -1));
        found = findUse(l.body(), key, path, binders, inClosure);
        path.remove(path.size() - 1);
      }
      for (Bind b : l.binds()) {
        binders.remove(b.binder().id().key());
      }
      if (abort) {
        return null;
      }
      return thru != null ? thru : found;
    }
    if (e instanceof TickE t) {
      path.add(new Step(TICK_BODY, -1));
      UseSite s = findUse(t.body(), key, path, binders, inClosure);
      path.remove(path.size() - 1);
      return s;
    }
    return null;
  }

  /**
   * Binds entered through a {@link #BIND_BODY} step have their {@code free}
   * list recomputed from the new body (dropping {@code droppedKey}, the
   * sunk binding); other steps never enter a bind and ignore it.
   */
  private Expr replaceAt(Expr e, List<Step> path, Expr replacement) {
    return replaceAt(e, path, replacement, null);
  }

  private Expr replaceAt(Expr e, List<Step> path, Expr replacement,
      String droppedKey) {
    if (path.isEmpty()) {
      return replacement;
    }
    Step s = path.get(0);
    List<Step> rest = path.subList(1, path.size());
    if (e instanceof CaseE c) {
      if (s.kind() == SCRUT) {
        Expr scrut = replaceAt(c.scrut(), rest, replacement, droppedKey);
        if (scrut == null) {
          return null;
        }
        return new CaseE(scrut, c.binder(), c.altType(), c.alts());
      }
      if (s.kind() == ALT && s.index() >= 0 && s.index() < c.alts().size()) {
        List<Alt> alts = new ArrayList<>();
        for (int i = 0; i < c.alts().size(); i++) {
          Alt a = c.alts().get(i);
          if (i == s.index()) {
            Expr rhs = replaceAt(a.rhs(), rest, replacement, droppedKey);
            if (rhs == null) {
              return null;
            }
            alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          } else {
            alts.add(a);
          }
        }
        return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
      }
      return null;
    }
    if (e instanceof LetE l) {
      if (s.kind() == LET_BODY) {
        Expr body = replaceAt(l.body(), rest, replacement, droppedKey);
        if (body == null) {
          return null;
        }
        return new LetE(l.noEscape(), l.rec(), l.binds(), body);
      }
      if (s.kind() == BIND_BODY && s.index() >= 0 && s.index() < l.binds().size()) {
        List<Bind> binds = new ArrayList<>();
        for (int i = 0; i < l.binds().size(); i++) {
          Bind b = l.binds().get(i);
          if (i != s.index()) {
            binds.add(b);
            continue;
          }
          if (!(b.rhs() instanceof Closure cl) || !cl.args().isEmpty()
              || !isTransparentThunk(cl)) {
            return null;
          }
          Expr nb = replaceAt(cl.body(), rest, replacement, droppedKey);
          if (nb == null) {
            return null;
          }
          List<Ident> free = repairedFree(cl, nb, droppedKey);
          binds.add(new Bind(b.binder(),
              new Closure(cl.update(), cl.ccs(), free, cl.args(), nb,
                  cl.typeReps(), cl.deadEnd())));
        }
        return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), l.body());
      }
      return null;
    }
    if (e instanceof TickE t) {
      if (s.kind() == TICK_BODY) {
        Expr body = replaceAt(t.body(), rest, replacement, droppedKey);
        if (body == null) {
          return null;
        }
        return new TickE(t.tick(), body);
      }
      return null;
    }
    return null;
  }

  /** An at-most-once thunk body is transparent to single-use sinking. */
  private static boolean isTransparentThunk(Closure cl) {
    return cl.args().isEmpty()
        && ("updatable".equals(cl.update()) || "single-entry".equals(cl.update()));
  }

  /**
   * Recompute a thunk's {@code free} list after a replacement landed inside
   * its body: keep surviving entries in order, drop {@code droppedKey}, and
   * add genuinely free identifiers of the new body (locals only, no
   * duplicates, no top-level or external entries).
   */
  private List<Ident> repairedFree(Closure cl, Expr nb, String droppedKey) {
    LinkedHashSet<String> seen = new LinkedHashSet<>();
    List<Ident> out = new ArrayList<>();
    for (Ident id : cl.free()) {
      if ((droppedKey == null || !id.key().equals(droppedKey)) && seen.add(id.key())) {
        out.add(id);
      }
    }
    for (Ident id : captureFor(freeIdents(nb))) {
      if ((droppedKey == null || !id.key().equals(droppedKey)) && seen.add(id.key())) {
        out.add(id);
      }
    }
    return List.copyOf(out);
  }

  /** Identifiers occurring free in {@code e} (binder-aware). */
  private static List<Ident> freeIdents(Expr e) {
    List<Ident> out = new ArrayList<>();
    collectFree(e, new LinkedHashSet<>(), out);
    return out;
  }

  private static void collectFree(Expr e, Set<String> bound, List<Ident> out) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key())) {
        out.add(a.fun());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id());
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id());
        }
      }
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id());
        }
      }
      return;
    }
    if (e instanceof LitE) {
      return;
    }
    if (e instanceof CaseE c) {
      collectFree(c.scrut(), bound, out);
      Set<String> inner = new LinkedHashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new LinkedHashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        collectFree(a.rhs(), alt, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      Set<String> inner = new LinkedHashSet<>(bound);
      for (Bind b : l.binds()) {
        inner.add(b.binder().id().key());
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Set<String> scope = new LinkedHashSet<>(inner);
          for (Binder p : cl.args()) {
            scope.add(p.id().key());
          }
          collectFree(cl.body(), scope, out);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && !inner.contains(v.id().key())) {
              out.add(v.id());
            }
          }
        }
      }
      collectFree(l.body(), inner, out);
      return;
    }
    if (e instanceof TickE t) {
      collectFree(t.body(), bound, out);
    }
  }

  // --------------------------------------------- rule: builder-sink (let)
  private Expr trySinkLet(OptCtx ctx, LetE l, Set<String> nilVars) {
    if (l.rec()) {
      return null;
    }
    for (Bind h : l.binds()) {
      Expr r = trySinkOne(ctx, l, h, nilVars);
      if (r != null) {
        return r;
      }
    }
    return null;
  }

  private Expr trySinkOne(OptCtx ctx, LetE l, Bind h, Set<String> nilVars) {
    if (!(h.rhs() instanceof Closure hc) || !hc.args().isEmpty()) {
      return null;
    }
    if (!(hc.body() instanceof App call)) {
      return null;
    }
    String tk = h.binder().id().key();
    if (call.fun().key().equals(tk)) {
      return null;
    }
    for (Bind s : l.binds()) {
      if (s == h) {
        continue;
      }
      String sk = s.binder().id().key();
      if (sk.equals(call.fun().key())) {
        return null;
      }
      for (Arg fa : call.args()) {
        if (fa instanceof VarArg v && v.id().key().equals(sk)) {
          return null;
        }
      }
      if (countUses(s.rhs(), tk) != 0) {
        return null;
      }
    }
    if (countUses(hc.body(), tk) != 0) {
      return null;
    }
    ctx.recordMatch(NAME, "builder-sink");
    if (countUses(l.body(), tk) != 1) {
      return null;
    }
    UseSite use = findUse(l.body(), tk);
    if (use == null || use.inClosure() || use.binders().contains(tk)) {
      return null;
    }
    if (!(use.node() instanceof App ua) || !isAppendFun(ua) || ua.args().size() != 2) {
      return null;
    }
    if (!(ua.args().get(0) instanceof VarArg uh) || !uh.id().key().equals(tk)) {
      return null;
    }
    if (!(ua.args().get(1) instanceof VarArg tv)) {
      return null;
    }
    Set<String> pathBinders = use.binders();
    for (Arg fa : call.args()) {
      if (fa instanceof VarArg v && pathBinders.contains(v.id().key())) {
        return null;
      }
    }
    if (pathBinders.contains(tv.id().key()) || pathBinders.contains(call.fun().key())) {
      return null;
    }
    Ident sink = ensureSink(call, ua.fun());
    if (sink == null) {
      return null;
    }
    List<Arg> nargs = new ArrayList<>(call.args());
    nargs.add(new VarArg(tv.id()));
    Expr rep = new App(sink, List.copyOf(nargs));
    Expr body = replaceAt(l.body(), use.path(), rep, tk);
    if (body == null) {
      return null;
    }
    List<Bind> binds = new ArrayList<>();
    for (Bind b : l.binds()) {
      if (b != h) {
        binds.add(b);
      }
    }
    ctx.recordRewrite(NAME, "builder-sink");
    if (binds.isEmpty()) {
      return body;
    }
    return new LetE(l.noEscape(), false, List.copyOf(binds), body);
  }

  /** Newest rewritten (or snapshot) top-level bind for {@code key}. */
  private Bind currentTop(String key) {
    Bind b = rewrittenTop.get(key);
    if (b != null) {
      return b;
    }
    return topBinds.get(key);
  }

  /**
   * Return the tail-specialized worker for the builder applied by
   * {@code call}, synthesizing {@code f_sink(params..., cbs_tail)} on first use.
   *
   * <p>CRITICAL: the extra tail formal MUST be a fresh local {@link Ident}
   * ({@code module == null}), never the call-site argument {@code tv} (which
   * may be a top-level CAF or external {@code Ident} with {@code module != null},
   * causing {@link #captureFor} to drop {@code tail} from nested thunks'
   * {@code free()} lists and shadowing the top-level symbol across reused call
   * sites).
   */
  private Ident ensureSink(App call, Ident appendFun) {
    String fKey = call.fun().key();
    Ident known = sinks.get(fKey);
    if (known != null) {
      return known;
    }
    if (sinkKeys.contains(fKey)) {
      return null;
    }
    Bind fb = topBinds.get(fKey);
    if (fb == null || !(fb.rhs() instanceof Closure f)) {
      return null;
    }
    Bind fresh = currentTop(fKey);
    Closure src = (fresh != null && fresh.rhs() instanceof Closure c) ? c : f;
    if (src.args().isEmpty() || !"reentrant".equals(src.update()) || !src.free().isEmpty()) {
      return null;
    }
    if (call.args().size() != src.args().size()) {
      return null;
    }
    for (Binder p : src.args()) {
      if (!p.reps().equals(List.of(Rep.LIFTED))) {
        return null;
      }
    }
    Ident tail = freshLocal("cbs_tail");
    // The worker is appended as a top-level bind, so it needs a global
    // (module-qualified) ident: backend admission resolves same-document
    // calls through the program scope, which never sees local idents.
    Ident sink = freshTop("cbs_sink");
    // Pre-register before pushing so mutual recursion resolves on both
    // edges: a nested reference to this builder (or any builder whose
    // synthesis is already in flight) sees the worker ident instead of
    // recursing forever. A failed attempt rolls everything minted during
    // it back, so no dangling worker reference can survive.
    Set<String> before = new LinkedHashSet<>(sinks.keySet());
    int mark = pendingSinks.size();
    sinks.put(fKey, sink);
    Expr pushed = pushTail(src.body(), tail, appendFun, fKey, src.args().size(),
        sink);
    if (pushed == null) {
      sinks.keySet().retainAll(before);
      while (pendingSinks.size() > mark) {
        pendingSinks.remove(pendingSinks.size() - 1);
      }
      return null;
    }
    List<Binder> sargs = new ArrayList<>(src.args());
    sargs.add(new Binder(tail, List.of(Rep.LIFTED), false));
    Closure sc = new Closure("reentrant", src.ccs(), List.of(),
        List.copyOf(sargs), pushed, src.typeReps(), src.deadEnd());
    Bind sb = new Bind(new Binder(sink, fb.binder().reps(), false), sc);
    Integer gi = topGroupIdx.get(fKey);
    if (gi == null) {
      sinks.keySet().retainAll(before);
      while (pendingSinks.size() > mark) {
        pendingSinks.remove(pendingSinks.size() - 1);
      }
      return null;
    }
    pendingSinks.add(new PendingSink(gi, sb));
    sinkKeys.add(sink.key());
    taken.add(sink.key());
    return sink;
  }

  /**
   * Every referenced key that is neither top-level nor external must be
   * listed in a nested closure's {@code free} (heap-capture soundness).
   */
  private List<Ident> captureFor(List<Ident> refs) {
    // S2: deduplicate (y == z, or the same local twice) and drop
    // top-level/external idents so Closure.free() never holds duplicate or
    // non-local entries (JstgVerify rule 3).
    LinkedHashSet<String> seen = new LinkedHashSet<>();
    List<Ident> out = new ArrayList<>();
    for (Ident id : refs) {
      if (id.module() == null && !topBinds.containsKey(id.key()) && !exts.containsKey(id.key())
          && seen.add(id.key())) {
        out.add(id);
      }
    }
    return List.copyOf(out);
  }

  /**
   * Push a trailing {@code ++ tail} into a builder return position, so the
   * synthesized worker computes {@code R ++ tail} with no outer spine copy.
   * Returns {@code null} fail-closed on any unhandled shape.
   */
  private Expr pushTail(Expr r, Ident tail, Ident appendFun, String fKey,
      int arity, Ident sink) {
    if (r instanceof App a) {
      if (a.args().isEmpty()) {
        // A bare variable return is a nullary application in JSTG.
        if (isNilRef(a.fun().key())) {
          return new App(tail, List.of());
        }
        // (a) The variable names a 0-arg singleton cons string (e.g. an
        // unpacked punctuation literal): {@code z ++ tail} with
        // {@code z = ch : []} is exactly {@code ch : tail}, with no
        // intermediate cell and no append.
        if (consColon != null) {
          Bind zb = currentTop(a.fun().key());
          if (zb != null && zb.rhs() instanceof Closure zc && zc.args().isEmpty()
              && zc.free().isEmpty() && zc.body() instanceof ConE zc2
              && zc2.con().key().equals(consColon.key()) && zc2.args().size() == 2
              && zc2.args().get(1) instanceof VarArg ztl
              && isNilRef(ztl.id().key())) {
            return new ConE(zc2.con(),
                List.of(zc2.args().get(0), new VarArg(tail)), zc2.argReps());
          }
        }
        return new App(appendFun,
            List.of(new VarArg(a.fun()), new VarArg(tail)));
      }
      if (a.fun().key().equals(fKey) && a.args().size() == arity) {
        List<Arg> nargs = new ArrayList<>(a.args());
        nargs.add(new VarArg(tail));
        return new App(sink, List.copyOf(nargs));
      }
      if (isAppendFun(a) && a.args().size() == 2
          && a.args().get(0) instanceof VarArg p
          && a.args().get(1) instanceof VarArg q) {
        if (isNilRef(p.id().key())) {
          return new App(appendFun, List.of(new VarArg(q.id()), new VarArg(tail)));
        }
        if (isNilRef(q.id().key())) {
          return new App(appendFun, List.of(new VarArg(p.id()), new VarArg(tail)));
        }
        Ident w = freshLocal("cbs_w");
        Closure wc = new Closure("updatable", "current",
            captureFor(List.of(q.id(), tail)),
            List.of(),
            new App(appendFun, List.of(new VarArg(q.id()), new VarArg(tail))),
            List.of(Rep.LIFTED), false);
        Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
        Expr inner = new App(appendFun,
            List.of(new VarArg(p.id()), new VarArg(w)));
        return new LetE(false, false, List.of(wb), inner);
      }
      if (isUnpackFun(a, 1) && a.args().size() == 1) {
        // A static-string leaf unrolls directly onto the tail: the prefix
        // cells are allocated once, already threaded, with no outer copy.
        byte[] bytes = resolveBytes(a.args().get(0));
        if (bytes == null || !validBytes(bytes)) {
          return null;
        }
        return buildChain(bytes, new VarArg(tail));
      }
      if (isUnpackFun(a, 2) && a.args().size() == 2
          && a.args().get(1) instanceof VarArg rest) {
        // Prefix cells unrolled onto (rest ++ tail); the fresh thunk keeps
        // laziness (rest is untouched until the prefix is consumed) while
        // the deep-sink step below folds it away when rest is a builder.
        byte[] bytes = resolveBytes(a.args().get(0));
        if (bytes != null && validBytes(bytes)) {
          if (isNilRef(rest.id().key())
              || rest.id().key().equals(tail.key())) {
            return buildChain(bytes, new VarArg(tail));
          }
          Ident w = freshLocal("cbs_w");
          Closure wc = new Closure("updatable", "current",
              captureFor(List.of(rest.id(), tail)),
              List.of(),
              new App(appendFun,
                  List.of(new VarArg(rest.id()), new VarArg(tail))),
              List.of(Rep.LIFTED), false);
          Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
          return new LetE(false, false, List.of(wb),
              buildChain(bytes, new VarArg(w)));
        }
        // Non-static prefix: still thread the tail through the rest, so
        // the outer copy disappears even though the prefix stays packed.
        if (isNilRef(rest.id().key())) {
          return new App(a.fun(), List.of(a.args().get(0), new VarArg(tail)));
        }
        Ident w = freshLocal("cbs_w");
        Closure wc = new Closure("updatable", "current",
            captureFor(List.of(rest.id(), tail)),
            List.of(),
            new App(appendFun,
                List.of(new VarArg(rest.id()), new VarArg(tail))),
            List.of(Rep.LIFTED), false);
        Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
        return new LetE(false, false, List.of(wb),
            new App(a.fun(), List.of(a.args().get(0), new VarArg(w))));
      }
      if (!a.fun().key().equals(fKey) || a.args().size() != arity) {
        // Cross-builder edge: another sinkable builder's result appended
        // to this tail is that builder's worker applied to the tail.
        // Pre-registration in ensureSink resolves mutual recursion; the
        // tail ident itself is never sunk through (it is already a tail).
        boolean hitsTail = false;
        for (Arg fa : a.args()) {
          if (fa instanceof VarArg v && v.id().key().equals(tail.key())) {
            hitsTail = true;
            break;
          }
        }
        if (!hitsTail) {
          Ident gs = ensureSink(a, appendFun);
          if (gs != null) {
            List<Arg> nargs = new ArrayList<>(a.args());
            nargs.add(new VarArg(tail));
            return new App(gs, List.copyOf(nargs));
          }
        }
      }
      // Cold-arm fallback: a fully applied foreign call, primop wrapper, or
      // external helper returning {@code [Char]} cannot sink, but must not
      // veto the whole builder. Float it over the tail instead:
      // {@code let w = a in w ++ tail} denotes {@code a ++ tail} exactly
      // (the updatable thunk is forced immediately by {@code ++}, before
      // the tail is ever demanded), so hot arms still sink with zero copies.
      boolean hitsTailArg = a.fun().key().equals(tail.key());
      if (!hitsTailArg) {
        for (Arg fa : a.args()) {
          if (fa instanceof VarArg v && v.id().key().equals(tail.key())) {
            hitsTailArg = true;
            break;
          }
        }
      }
      if (hitsTailArg) {
        return null;
      }
      Ident w = freshLocal("cbs_w");
      List<Ident> refs = new ArrayList<>();
      refs.add(a.fun());
      for (Arg fa : a.args()) {
        if (fa instanceof VarArg v) {
          refs.add(v.id());
        }
      }
      Closure wc = new Closure("updatable", "current", captureFor(refs), List.of(), a,
          List.of(Rep.LIFTED), false);
      Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
      return new LetE(false, false, List.of(wb),
          new App(appendFun, List.of(new VarArg(w), new VarArg(tail))));
    }
    if (r instanceof ConE c) {
      // A nil base case returns with the tail directly: {@code [] ++ tail}
      // is exactly {@code tail} (no forcing either way). This must precede
      // the cons check: a {@code []} constructor is not a {@code :} cell.
      if (isNilCon(c.con()) && c.args().isEmpty()) {
        return new App(tail, List.of());
      }
      if (consColon == null || !c.con().key().equals(consColon.key())
          || c.args().size() != 2 || !(c.args().get(1) instanceof VarArg tl)) {
        return null;
      }
      if (isNilRef(tl.id().key())) {
        return new ConE(c.con(),
            List.of(c.args().get(0), new VarArg(tail)), c.argReps());
      }
      Ident w = freshLocal("cbs_w");
      Closure wc = new Closure("updatable", "current",
          captureFor(List.of(tl.id(), tail)),
          List.of(),
          new App(appendFun, List.of(new VarArg(tl.id()), new VarArg(tail))),
          List.of(Rep.LIFTED), false);
      Bind wb = new Bind(new Binder(w, List.of(Rep.LIFTED), false), wc);
      Expr inner = new ConE(c.con(), List.of(c.args().get(0), new VarArg(w)),
          c.argReps());
      return new LetE(false, false, List.of(wb), inner);
    }
    if (r instanceof CaseE c) {
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Expr pr = pushTail(a.rhs(), tail, appendFun, fKey, arity, sink);
        if (pr == null) {
          return null;
        }
        alts.add(pr == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), pr));
      }
      return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
    }
    if (r instanceof LetE l) {
      Expr rec = tryPushTailConsRec(l, tail, fKey, arity, sink);
      if (rec != null) {
        return rec;
      }
      Expr pb = pushTail(l.body(), tail, appendFun, fKey, arity, sink);
      if (pb == null) {
        return null;
      }
      if (pb == l.body()) {
        return l;
      }
      LetE rebuilt = new LetE(l.noEscape(), l.rec(), l.binds(), pb);
      if (l.rec()) {
        return rebuilt;
      }
      return deepSinkLets(rebuilt, tail, appendFun);
    }
    if (r instanceof TickE t) {
      Expr pb = pushTail(t.body(), tail, appendFun, fKey, arity, sink);
      if (pb == null) {
        return null;
      }
      return new TickE(t.tick(), pb);
    }
    return null;
  }

  /**
   * (b) Recursive cons-tail: when a builder body is a non-recursive let
   * whose body is a pure chain of {@code (:)} cells (a {@link ConE} head
   * link, then {@link ConRhs} links through the binds) ending in a variable
   * bound to a 0-arg {@code f(recArgs)} tail call, rewrite that tail bind
   * to {@code f_sink(recArgs..., tail)}. Semantics:
   * {@code (h1 : ... : f(ys)) ++ tail === h1 : ... : f_sink(ys, tail)} —
   * lazy and bottom-preserving with zero {@code ++} spine copy.
   */
  private Expr tryPushTailConsRec(LetE l, Ident tail, String fKey, int arity,
      Ident sink) {
    if (l.noEscape() || l.rec() || consColon == null) {
      return null;
    }
    Map<String, Bind> byKey = new LinkedHashMap<>();
    for (Bind b : l.binds()) {
      if (byKey.put(b.binder().id().key(), b) != null) {
        return null;
      }
    }
    // The new tail parameter must not be captured by the let, and the
    // builder key must resolve to the builder itself, not a local shadow.
    for (Bind b : l.binds()) {
      String sk = b.binder().id().key();
      if (sk.equals(tail.key()) || sk.equals(fKey)) {
        return null;
      }
    }
    if (!(l.body() instanceof ConE head) || !head.con().key().equals(consColon.key())
        || head.args().size() != 2 || !(head.args().get(1) instanceof VarArg ht)) {
      return null;
    }
    Set<String> seen = new LinkedHashSet<>();
    seen.add(head.args().get(0) instanceof VarArg hv ? hv.id().key() : "");
    String need = ht.id().key();
    List<String> links = new ArrayList<>();
    while (true) {
      if (!seen.add(need)) {
        return null;
      }
      Bind b = byKey.get(need);
      if (b == null) {
        return null;
      }
      if (b.rhs() instanceof ConRhs cr && cr.con().key().equals(consColon.key())
          && cr.args().size() == 2 && cr.args().get(1) instanceof VarArg nx) {
        links.add(need);
        need = nx.id().key();
        continue;
      }
      if (b.rhs() instanceof Closure cl && cl.args().isEmpty()
          && cl.body() instanceof App f && f.fun().key().equals(fKey)
          && f.args().size() == arity) {
        // Every chain link is used exactly once (as the previous link's
        // tail); the recursive tail the same. Anything else means the
        // chain shares structure the rewrite would duplicate or corrupt.
        List<String> chain = new ArrayList<>(links);
        chain.add(need);
        for (String k : chain) {
          int uses = countUses(l.body(), k);
          for (Bind s : l.binds()) {
            uses += countUses(s.rhs(), k);
          }
          if (uses != 1) {
            return null;
          }
        }
        List<Ident> free = new ArrayList<>(cl.free());
        free.add(tail);
        List<Arg> nargs = new ArrayList<>(f.args());
        nargs.add(new VarArg(tail));
        Closure sunk = new Closure(cl.update(), cl.ccs(),
            captureFor(free), List.of(),
            new App(sink, List.copyOf(nargs)), cl.typeReps(), cl.deadEnd());
        List<Bind> binds = new ArrayList<>();
        for (Bind s : l.binds()) {
          binds.add(s == b
              ? new Bind(s.binder(), sunk)
              : s);
        }
        return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), l.body());
      }
      return null;
    }
  }

  /**
   * Fold nested {@code let w = v ++ tail in inner} thunks (minted by the
   * append/cons/unpack arms above) into same-group builder binds
   * {@code v = g(gargs)}: the bind becomes {@code g_sink(gargs..., tail)}
   * and {@code w} inlines to {@code v}. Fail-closed on every hazard (other
   * uses of {@code v}, self-reference, shadowing of {@code v} or
   * {@code tail} on the path, unsinkable {@code g}).
   */
  private Expr deepSinkLets(LetE l, Ident tail, Ident appendFun) {
    List<Bind> binds = new ArrayList<>(l.binds());
    Expr body = l.body();
    // Phase A: cons-cell passthrough (see tryFoldConsCell). A
    // {@code w = s2 ++ tail} sitting over a single-use {@code (:)} cell
    // {@code s2} becomes a tail thunk over the cell tail plus a cell over
    // that thunk, which phase B then folds into the cell tail's builder.
    int guardA = binds.size() + 4;
    boolean changedA = true;
    while (changedA && guardA-- > 0) {
      changedA = false;
      for (int i = 0; i < binds.size(); i++) {
        Expr next = tryFoldConsCell(binds, i, body, tail, appendFun);
        if (next != null) {
          body = next;
          changedA = true;
          break;
        }
      }
    }
    int guard = binds.size() + 4;
    boolean changed = true;
    while (changed && guard-- > 0) {
      changed = false;
      for (int i = 0; i < binds.size(); i++) {
        Bind b = binds.get(i);
        if (!(b.rhs() instanceof Closure bc) || !bc.args().isEmpty()) {
          continue;
        }
        if (!(bc.body() instanceof App call)) {
          continue;
        }
        String vk = b.binder().id().key();
        if (vk.equals(tail.key())) {
          continue;
        }
        if (countUses(bc.body(), vk) != 0) {
          continue;
        }
        int uses = countUses(body, vk);
        for (int j = 0; j < binds.size(); j++) {
          if (j != i) {
            uses += countUses(binds.get(j).rhs(), vk);
          }
        }
        if (uses != 1) {
          continue;
        }
        TailThunk found = findTailThunk(body, vk, tail, appendFun);
        if (found == null) {
          continue;
        }
        Ident gs = ensureSink(call, appendFun);
        if (gs == null) {
          continue;
        }
        List<Arg> nargs = new ArrayList<>(call.args());
        nargs.add(new VarArg(tail));
        List<Ident> free = new ArrayList<>(bc.free());
        free.add(tail);
        Closure sunk = new Closure(bc.update(), bc.ccs(),
            captureFor(free), List.of(),
            new App(gs, List.copyOf(nargs)), bc.typeReps(), bc.deadEnd());
        binds.set(i, new Bind(b.binder(), sunk));
        Expr inlined = substVar(found.inner(), found.wKey(), b.binder().id());
        if (inlined == null) {
          binds.set(i, b);
          continue;
        }
        Expr rep = replaceAt(body, found.path(), inlined);
        if (rep == null) {
          binds.set(i, b);
          continue;
        }
        // Drop the now-unused alias bind (its other binds stay put).
        body = rep;
        changed = true;
        break;
      }
    }
    if (binds.isEmpty()) {
      return body;
    }
    return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
  }

  /**
   * Cons-cell passthrough for {@link #deepSinkLets} phase A: when a pushed
   * {@code w = s2 ++ tail} thunk sits over a single-use bind {@code s2}
   * whose right-hand side is a {@code (:)} cell with tail {@code s1} — either
   * a {@link ConRhs} value cell or a thunk {@link Closure} returning a
   * {@link ConE} cell — push the append through the cell:
   * {@code (ch : s1) ++ tail === ch : (s1 ++ tail)}. A fresh
   * {@code w1 = s1 ++ tail} thunk is minted and the cell rebuilt over
   * {@code w1}; the existing builder-call fold then sinks {@code w1} into
   * {@code s1}'s builder. Returns the new body, or null when no fold applies.
   * Fail-closed on every hazard (other uses, self-reference, shadowing of
   * the cell tail or head on the path to the use).
   */
  private Expr tryFoldConsCell(List<Bind> binds, int i, Expr body, Ident tail,
      Ident appendFun) {
    if (consColon == null) {
      return null;
    }
    Bind b = binds.get(i);
    String vk = b.binder().id().key();
    if (vk.equals(tail.key())) {
      return null;
    }
    // Cell shape: head argument, {@code (:)} constructor, tail variable.
    Arg headArg;
    Ident cellCon;
    String cellCcs;
    List<String> cellTicks;
    boolean inPlace;
    Rhs rhs = b.rhs();
    if (rhs instanceof ConRhs cr) {
      if (!cr.con().key().equals(consColon.key()) || cr.args().size() != 2
          || !(cr.args().get(1) instanceof VarArg)) {
        return null;
      }
      headArg = cr.args().get(0);
      cellCon = cr.con();
      cellCcs = cr.ccs();
      cellTicks = cr.ticks();
      inPlace = false;
    } else if (rhs instanceof Closure bc && bc.args().isEmpty()
        && bc.body() instanceof ConE ce && ce.con().key().equals(consColon.key())
        && ce.args().size() == 2 && ce.args().get(1) instanceof VarArg) {
      headArg = ce.args().get(0);
      cellCon = ce.con();
      cellCcs = bc.ccs();
      cellTicks = List.of();
      inPlace = true;
    } else {
      return null;
    }
    VarArg s1 = (VarArg) (rhs instanceof ConRhs cr2 ? cr2.args().get(1)
        : ((ConE) ((Closure) rhs).body()).args().get(1));
    String s1Key = s1.id().key();
    if (s1Key.equals(vk)) {
      return null;
    }
    if (headArg instanceof VarArg hv && hv.id().key().equals(vk)) {
      return null;
    }
    if (countUses(b.rhs(), vk) != 0) {
      return null;
    }
    int uses = countUses(body, vk);
    for (int j = 0; j < binds.size(); j++) {
      if (j != i) {
        uses += countUses(binds.get(j).rhs(), vk);
      }
    }
    if (uses != 1) {
      return null;
    }
    TailThunk found = findTailThunk(body, vk, tail, appendFun);
    if (found == null) {
      return null;
    }
    // The new thunk and rebuilt cell sit at the use site: the cell tail
    // and a variable head must not be rebound on the path there (a top-level
    // or literal head is immune by construction).
    if (found.binders().contains(s1Key)) {
      return null;
    }
    if (headArg instanceof VarArg hv2 && found.binders().contains(hv2.id().key())) {
      return null;
    }
    if (inPlace) {
      return foldConsCellInPlace(binds, i, body, tail, appendFun, found, s1, headArg,
          cellCon, cellCcs);
    }
    return foldConsCellNested(binds, i, body, tail, appendFun, found, s1, headArg,
        cellCon, cellCcs, cellTicks);
  }

  /** Mint {@code w1 = s1 ++ tail} (updatable, capturing only {@code s1}). */
  private Bind mintTailThunk(Ident w1, VarArg s1, Ident tail, Ident appendFun, String ccs) {
    Closure w1c = new Closure("updatable", ccs,
        captureFor(List.of(s1.id(), tail)),
        List.of(),
        new App(appendFun, List.of(new VarArg(s1.id()), new VarArg(tail))),
        List.of(Rep.LIFTED), false);
    return new Bind(new Binder(w1, List.of(Rep.LIFTED), false), w1c);
  }

  /**
   * ConRhs variant: remove the cell bind from the group and re-establish it
   * (over the fresh tail thunk) in a nested let at the use site, where the
   * tail thunk's right-hand side can see the same scope the cell did.
   */
  private Expr foldConsCellNested(List<Bind> binds, int i, Expr body, Ident tail,
      Ident appendFun, TailThunk found, VarArg s1, Arg headArg, Ident cellCon,
      String cellCcs, List<String> cellTicks) {
    Bind b = binds.get(i);
    Expr inlined = substVar(found.inner(), found.wKey(), b.binder().id());
    if (inlined == null) {
      return null;
    }
    Ident w1 = freshLocal("cbs_w");
    Bind w1b = mintTailThunk(w1, s1, tail, appendFun, cellCcs);
    Bind s2b = new Bind(b.binder(),
        new ConRhs(cellCcs, cellCon, List.of(headArg, new VarArg(w1)), cellTicks));
    Expr nested = new LetE(false, false, List.of(w1b),
        new LetE(false, false, List.of(s2b), inlined));
    Expr rep = replaceAt(body, found.path(), nested);
    if (rep == null) {
      return null;
    }
    binds.remove(i);
    return rep;
  }

  /**
   * Closure variant: rewrite the thunk body in place to build the cell over
   * the fresh tail thunk. The tail becomes reachable from the closure, so it
   * joins the closure's {@code free} list (as every other tail threading
   * does).
   */
  private Expr foldConsCellInPlace(List<Bind> binds, int i, Expr body, Ident tail,
      Ident appendFun, TailThunk found, VarArg s1, Arg headArg, Ident cellCon,
      String cellCcs) {
    Bind b = binds.get(i);
    Closure bc = (Closure) b.rhs();
    ConE ce = (ConE) bc.body();
    Expr inlined = substVar(found.inner(), found.wKey(), b.binder().id());
    if (inlined == null) {
      return null;
    }
    Ident w1 = freshLocal("cbs_w");
    Bind w1b = mintTailThunk(w1, s1, tail, appendFun, cellCcs);
    Expr cellBody = new LetE(false, false, List.of(w1b),
        new ConE(cellCon, List.of(headArg, new VarArg(w1)), ce.argReps()));
    List<Ident> free = new ArrayList<>(bc.free());
    free.add(tail);
    Closure sunk = new Closure(bc.update(), bc.ccs(), captureFor(free), bc.args(),
        cellBody, bc.typeReps(), bc.deadEnd());
    binds.set(i, new Bind(b.binder(), sunk));
    Expr rep = replaceAt(body, found.path(), inlined);
    if (rep == null) {
      binds.set(i, b);
      return null;
    }
    return rep;
  }

  /** A nested single-bind {@code let w = v ++ tail in inner} use site. */
  private record TailThunk(List<Step> path, String wKey, Expr inner, Set<String> binders) {}

  /**
   * Locate a nested {@code let w = v ++ tail in inner} in body positions
   * (lets, case scrutinees/alts, ticks). Never descends into bind right-hand
   * sides: the alias thunks this folds are always built in body position.
   * Returns null when {@code v} or {@code tail} is rebound on the path.
   */
  private TailThunk findTailThunk(Expr e, String vKey, Ident tail, Ident appendFun) {
    return findTailThunk(e, vKey, tail, appendFun,
        new ArrayList<>(), new LinkedHashSet<>());
  }

  private TailThunk findTailThunk(Expr e, String vKey, Ident tail, Ident appendFun,
      List<Step> path, Set<String> binders) {
    if (e instanceof LetE l) {
      if (!l.rec() && l.binds().size() == 1) {
        Bind w = l.binds().get(0);
        if (w.rhs() instanceof Closure wc && wc.args().isEmpty()
            && wc.body() instanceof App ua && isAppendFun(ua) && ua.args().size() == 2
            && ua.args().get(0) instanceof VarArg uh && uh.id().key().equals(vKey)
            && ua.args().get(1) instanceof VarArg ut
            && ut.id().key().equals(tail.key())
            && ua.fun().key().equals(appendFun.key())
            && !binders.contains(vKey) && !binders.contains(tail.key())) {
          return new TailThunk(List.copyOf(path), w.binder().id().key(), l.body(),
              Set.copyOf(binders));
        }
      }
      for (Bind b : l.binds()) {
        binders.add(b.binder().id().key());
      }
      path.add(new Step(LET_BODY, -1));
      TailThunk found = findTailThunk(l.body(), vKey, tail, appendFun, path, binders);
      path.remove(path.size() - 1);
      for (Bind b : l.binds()) {
        binders.remove(b.binder().id().key());
      }
      return found;
    }
    if (e instanceof CaseE c) {
      path.add(new Step(SCRUT, -1));
      TailThunk s = findTailThunk(c.scrut(), vKey, tail, appendFun, path, binders);
      path.remove(path.size() - 1);
      if (s != null) {
        return s;
      }
      binders.add(c.binder().id().key());
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        List<String> added = new ArrayList<>();
        for (Binder bd : a.binders()) {
          if (binders.add(bd.id().key())) {
            added.add(bd.id().key());
          }
        }
        path.add(new Step(ALT, i));
        TailThunk r = findTailThunk(a.rhs(), vKey, tail, appendFun, path, binders);
        path.remove(path.size() - 1);
        binders.removeAll(added);
        if (r != null) {
          return r;
        }
      }
      binders.remove(c.binder().id().key());
      return null;
    }
    if (e instanceof TickE t) {
      path.add(new Step(TICK_BODY, -1));
      TailThunk s = findTailThunk(t.body(), vKey, tail, appendFun, path, binders);
      path.remove(path.size() - 1);
      return s;
    }
    return null;
  }

  /**
   * Substitute {@code VarArg(wKey)} with {@code v} everywhere in
   * {@code e}. Shadowing-aware: returns null (fail-closed) when a use sits
   * under a rebinder for {@code v}'s key. {@code wKey} is always a freshly
   * minted ident, so it can never be rebound.
   */
  private Expr substVar(Expr e, String wKey, Ident v) {
    if (e instanceof App a) {
      List<Arg> out = new ArrayList<>();
      boolean same = true;
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg x && x.id().key().equals(wKey)) {
          out.add(new VarArg(v));
          same = false;
        } else {
          out.add(arg);
        }
      }
      Ident fun = a.fun().key().equals(wKey) ? v : a.fun();
      if (same && fun == a.fun()) {
        return a;
      }
      return new App(fun, List.copyOf(out));
    }
    if (e instanceof ConE c) {
      List<Arg> out = new ArrayList<>();
      boolean same = true;
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg x && x.id().key().equals(wKey)) {
          out.add(new VarArg(v));
          same = false;
        } else {
          out.add(arg);
        }
      }
      return same ? c : new ConE(c.con(), List.copyOf(out), c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> out = new ArrayList<>();
      boolean same = true;
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg x && x.id().key().equals(wKey)) {
          out.add(new VarArg(v));
          same = false;
        } else {
          out.add(arg);
        }
      }
      return same ? o : new OpE(o.op(), List.copyOf(out), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE c) {
      Expr scrut = substVar(c.scrut(), wKey, v);
      if (scrut == null) {
        return null;
      }
      if (c.binder().id().key().equals(v.key())) {
        return scrut == c.scrut() ? c : new CaseE(scrut, c.binder(), c.altType(), c.alts());
      }
      List<Alt> alts = new ArrayList<>();
      boolean same = scrut == c.scrut();
      for (Alt a : c.alts()) {
        boolean shadow = false;
        for (Binder bd : a.binders()) {
          if (bd.id().key().equals(v.key())) {
            shadow = true;
            break;
          }
        }
        if (shadow) {
          if (countUses(a.rhs(), wKey) != 0) {
            return null;
          }
          alts.add(a);
          continue;
        }
        Expr rhs = substVar(a.rhs(), wKey, v);
        if (rhs == null) {
          return null;
        }
        same = same && rhs == a.rhs();
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (same) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // Fail-closed shadowing rule: any rebinder for v in this let while w
      // is used anywhere under it aborts the substitution. (w is freshly
      // minted, so it can never be rebound; v may shadow.)
      boolean rebindsV = false;
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(v.key())) {
          rebindsV = true;
          break;
        }
      }
      if (rebindsV) {
        if (countUses(l, wKey) != 0) {
          return null;
        }
        return l;
      }
      List<Bind> binds = new ArrayList<>();
      boolean same = true;
      for (Bind b : l.binds()) {
        Rhs rhs = substVarRhs(b.rhs(), wKey, v);
        if (rhs == null) {
          return null;
        }
        same = same && rhs == b.rhs();
        binds.add(rhs == b.rhs() ? b : new Bind(b.binder(), rhs));
      }
      Expr body = substVar(l.body(), wKey, v);
      if (body == null) {
        return null;
      }
      same = same && body == l.body();
      return same ? l : new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = substVar(t.body(), wKey, v);
      if (body == null) {
        return null;
      }
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private Rhs substVarRhs(Rhs rhs, String wKey, Ident v) {
    if (rhs instanceof Closure c) {
      for (Binder a : c.args()) {
        if (a.id().key().equals(v.key())) {
          if (countUses(c.body(), wKey) != 0) {
            return null;
          }
          return c;
        }
      }
      Expr body = substVar(c.body(), wKey, v);
      if (body == null) {
        return null;
      }
      if (body == c.body()) {
        return c;
      }
      List<Ident> free = new ArrayList<>(c.free());
      boolean mentionsV = false;
      for (Ident id : free) {
        if (id.key().equals(v.key())) {
          mentionsV = true;
          break;
        }
      }
      if (!mentionsV && countUses(body, v.key()) != 0) {
        free.add(v);
      }
      return new Closure(c.update(), c.ccs(), captureFor(free), c.args(),
          body, c.typeReps(), c.deadEnd());
    }
    if (rhs instanceof ConRhs c) {
      List<Arg> out = new ArrayList<>();
      boolean same = true;
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg x && x.id().key().equals(wKey)) {
          out.add(new VarArg(v));
          same = false;
        } else {
          out.add(arg);
        }
      }
      return same ? c : new ConRhs(c.ccs(), c.con(), List.copyOf(out), c.ticks());
    }
    return rhs;
  }

  // -------------------------------------------- rules: prefix matches
  //
  // <p>Both rules replace per-character list allocation and traversal with
  // an inline unrolled matcher built only from shapes the backend already
  // admits elsewhere in real documents: {@code (:)} / {@code C#} data
  // cases, a direct {@code ord#} scrutinee, and {@code lit} alternatives on
  // the primitive result (all attested in the wild). No benchmark module,
  // binder, or function name is consulted.

  private boolean isTakeFun(App a) {
    if (a.args().size() != 2 || !a.fun().name().endsWith("unsafeTake")) {
      return false;
    }
    External e = exts.get(a.fun().key());
    return e != null && e.arity() == 2;
  }

  private boolean isEqStringFun(App a) {
    if (a.args().size() != 2 || !"eqString".equals(a.fun().name())) {
      return false;
    }
    External e = exts.get(a.fun().key());
    return e != null && e.arity() == 2;
  }

  private boolean isElemFun(App a) {
    if (a.args().size() != 3 || !"elem".equals(a.fun().name())) {
      return false;
    }
    External e = exts.get(a.fun().key());
    return e != null && e.arity() == 3;
  }

  /** The compiler-known character-equality dictionary (imported, never local). */
  private boolean isCharEqDict(Arg a) {
    return a instanceof VarArg v && "$fEqChar".equals(v.id().name())
        && v.id().module() != null;
  }

  private Ident findTycon(String name) {
    for (TyConEntry t : tycons.values()) {
      if (name.equals(t.id().name())) {
        return t.id();
      }
    }
    return null;
  }

  private static byte[] checkedBytes(byte[] b) {
    if (b == null || b.length > MAX_UNROLL) {
      return null;
    }
    byte[] out = b.clone();
    return validBytes(out) ? out : null;
  }

  private static byte[] concatChecked(byte[] h, byte[] t) {
    if (h == null || t == null || h.length + t.length > MAX_UNROLL) {
      return null;
    }
    byte[] out = new byte[h.length + t.length];
    System.arraycopy(h, 0, out, 0, h.length);
    System.arraycopy(t, 0, out, h.length, t.length);
    return validBytes(out) ? out : null;
  }

  /**
   * Static ASCII bytes behind an argument: string literals, string items,
   * and {@code (:)} chains of character literals over
   * {@code unpackCString#} / {@code unpackAppendCString#} statics, all
   * through non-recursive top-level links. Anything dynamic yields null.
   */
  private byte[] resolveStaticBytes(Arg a) {
    return resolveStaticBytes(a, 0);
  }

  private byte[] resolveStaticBytes(Arg a, int depth) {
    if (depth > 6) {
      return null;
    }
    if (a instanceof LitArg l && "string".equals(l.lit().kind())
        && l.lit().bytes() != null) {
      return checkedBytes(l.lit().bytes());
    }
    if (!(a instanceof VarArg v)) {
      return null;
    }
    byte[] direct = strings.get(v.id().key());
    if (direct != null) {
      return checkedBytes(direct);
    }
    // Snapshot first: the pass's own unpack rules may already have unrolled
    // this thunk in `rewrittenTop`; the pre-pass body still denotes the same
    // static bytes (all rewrites are meaning-preserving).
    Bind b = topBinds.get(v.id().key());
    if (b == null) {
      b = currentTop(v.id().key());
    }
    if (b == null || b.rhs() == null) {
      return null;
    }
    if (b.rhs() instanceof ConRhs cr) {
      return consChainBytes(cr.con(), cr.args(), depth);
    }
    if (b.rhs() instanceof Closure cl && cl.args().isEmpty()) {
      if (cl.body() instanceof App app) {
        if (isUnpackFun(app, 1) && app.args().size() == 1) {
          return resolveStaticBytes(app.args().get(0), depth + 1);
        }
        if (isUnpackFun(app, 2) && app.args().size() == 2) {
          return concatChecked(
              resolveStaticBytes(app.args().get(0), depth + 1),
              resolveStaticBytes(app.args().get(1), depth + 1));
        }
        return null;
      }
      if (cl.body() instanceof ConE ce) {
        return consChainBytes(ce.con(), ce.args(), depth);
      }
    }
    return null;
  }

  /** A {@code (:)} chain of character literals ending in a static tail. */
  private byte[] consChainBytes(Ident con, List<Arg> args, int depth) {
    List<Byte> out = new ArrayList<>();
    Ident curCon = con;
    List<Arg> cur = args;
    while (true) {
      if (depth > 6 || out.size() > MAX_UNROLL) {
        return null;
      }
      if (consColon == null || !curCon.key().equals(consColon.key())
          || cur.size() != 2) {
        return null;
      }
      if (!(cur.get(0) instanceof LitArg lh) || !"char".equals(lh.lit().kind())
          || lh.lit().value() == null) {
        return null;
      }
      int cp;
      try {
        cp = Integer.parseInt(lh.lit().value());
      } catch (NumberFormatException ex) {
        return null;
      }
      if (cp < 0 || cp > 255) {
        return null;
      }
      out.add((byte) cp);
      Arg tail = cur.get(1);
      if (tail instanceof VarArg vt && isNilRef(vt.id().key())) {
        break;
      }
      if (!(tail instanceof VarArg)) {
        return null;
      }
      byte[] rest = resolveStaticBytes(tail, depth + 1);
      if (rest == null) {
        return null;
      }
      for (byte x : rest) {
        out.add(x);
      }
      break;
    }
    if (out.size() > MAX_UNROLL) {
      return null;
    }
    byte[] res = new byte[out.size()];
    for (int i = 0; i < out.size(); i++) {
      res[i] = out.get(i);
    }
    return validBytes(res) ? res : null;
  }

  /**
   * A statically known take length: a numeric literal, or a top-level
   * {@code I# k} value (the boxed length the frontend threads into the
   * worker). Anything dynamic yields null.
   */
  private Integer resolveStaticInt(Arg a) {
    if (a instanceof LitArg l && "number".equals(l.lit().kind())
        && l.lit().value() != null) {
      try {
        return Integer.valueOf(l.lit().value());
      } catch (NumberFormatException ex) {
        return null;
      }
    }
    if (a instanceof VarArg v && conIntBox != null) {
      Bind b = topBinds.get(v.id().key());
      if (b == null) {
        b = currentTop(v.id().key());
      }
      if (b == null || b.rhs() == null) {
        return null;
      }
      Ident con = null;
      List<Arg> args = null;
      if (b.rhs() instanceof ConRhs cr) {
        con = cr.con();
        args = cr.args();
      } else if (b.rhs() instanceof Closure cl && cl.args().isEmpty()
          && cl.body() instanceof ConE ce) {
        con = ce.con();
        args = ce.args();
      }
      if (con != null && con.key().equals(conIntBox.key()) && args.size() == 1
          && args.get(0) instanceof LitArg l2 && "number".equals(l2.lit().kind())
          && l2.lit().value() != null) {
        try {
          return Integer.valueOf(l2.lit().value());
        } catch (NumberFormatException ex) {
          return null;
        }
      }
    }
    return null;
  }

  private static Lit intLit(int value) {
    return new Lit("number", "int", Integer.toString(value),
        null, null, null, null, null);
  }

  private static Op ordOp() {
    return new Op("primop", "ord#", null, null, null, null, null);
  }

  private AltType primIntAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private AltType algAlt(Ident tycon) {
    return new AltType("alg", 0, tycon, null);
  }

  /**
   * {@code case (take# ww s) of p -> case (eqString p needle) of
   * {True -> hit; False -> miss}} with a fully static needle of length
   * {@code k} and a statically known {@code ww}: for {@code ww == k} an
   * inline k-prefix match on {@code s}; for {@code ww < k} constantly
   * {@code miss} (the taken prefix can never be that long). A longer
   * {@code ww} refuses the site: the taken prefix could exceed the needle.
   */
  private Expr tryTakeEqPrefix(OptCtx ctx, CaseE c) {
    if (!(c.scrut() instanceof App take) || !isTakeFun(take)) {
      return null;
    }
    if (!(take.args().get(1) instanceof VarArg s)) {
      return null;
    }
    if (c.alts().size() != 1) {
      return null;
    }
    Alt outer = c.alts().get(0);
    if (!"default".equals(outer.c()) || !outer.binders().isEmpty()) {
      return null;
    }
    String pKey = c.binder().id().key();
    if (!(outer.rhs() instanceof CaseE inner)) {
      return null;
    }
    if (!(inner.scrut() instanceof App eq) || !isEqStringFun(eq)) {
      return null;
    }
    if (!(eq.args().get(0) instanceof VarArg p)
        || !p.id().key().equals(pKey)) {
      return null;
    }
    if (!(eq.args().get(1) instanceof VarArg)) {
      return null;
    }
    if (inner.alts().size() != 2) {
      return null;
    }
    Expr hit = null;
    Expr miss = null;
    for (Alt a : inner.alts()) {
      if (!"data".equals(a.c()) || a.con() == null || !a.binders().isEmpty()) {
        return null;
      }
      if (conTrue != null && a.con().key().equals(conTrue.key())) {
        if (hit != null) {
          return null;
        }
        hit = a.rhs();
      } else if (conFalse != null && a.con().key().equals(conFalse.key())) {
        if (miss != null) {
          return null;
        }
        miss = a.rhs();
      } else {
        return null;
      }
    }
    if (hit == null || miss == null) {
      return null;
    }
    String wKey = inner.binder().id().key();
    if (countUses(hit, pKey) != 0 || countUses(miss, pKey) != 0
        || countUses(hit, wKey) != 0 || countUses(miss, wKey) != 0) {
      return null;
    }
    byte[] needle = resolveStaticBytes(eq.args().get(1));
    Integer w = resolveStaticInt(take.args().get(0));
    if (tyList == null || tyChar == null || conCharU == null) {
      return null;
    }
    if (needle != null && needle.length <= MAX_UNROLL && w != null && w >= 0) {
      // Fast path: fully static needle of length k with a statically known
      // take length. Unchanged from the original rule.
      ctx.recordMatch(NAME, "take-eq-prefix");
      if (w < needle.length) {
        ctx.recordRewrite(NAME, "take-eq-prefix");
        return miss;
      }
      if (w != needle.length) {
        return null;
      }
      ctx.recordRewrite(NAME, "take-eq-prefix");
      return buildPrefixMatch(s.id(), needle, hit, miss);
    }
    // Dynamic path: the needle or the take length (or both) is computed at
    // run time, so no inline unrolling applies. Synthesize the shared
    // recursive worker instead (see ensureEqTakePrefixWorker).
    return tryTakeEqPrefixDynamic(ctx, take, s, eq, pKey, inner, hit, miss);
  }

  /**
   * Dynamic {@code take-eq-prefix}: the needle or the take length (or both)
   * is computed at run time. Rewrites
   * {@code case ($wunsafeTake ww s) of p -> case (eqString p needle)
   * of {True -> hit; False -> miss}} to a call of the shared module-level
   * worker {@code cbs_eqTakePrefix ww s needle} (minted once per module),
   * cased on with the original inner binder and alts. Guards (fail-closed):
   * the take length is a variable (an {@code Int#} local in a verified
   * document) or an integer literal, the scrutinee list and the needle are
   * variables, {@code p} and the inner binder are unused in
   * {@code hit}/{@code miss} (checked by the caller), and none of the three
   * call arguments is {@code p} itself (the outer binder disappears).
   * The new scrutinee sits exactly where the old one did, so no binder on
   * any path can change meaning.
   */
  private Expr tryTakeEqPrefixDynamic(OptCtx ctx, App take, VarArg s, App eq,
      String pKey, CaseE inner, Expr hit, Expr miss) {
    if (!(eq.args().get(1) instanceof VarArg needleVar)) {
      return null;
    }
    Arg wArg = take.args().get(0);
    String wKey;
    if (wArg instanceof VarArg v) {
      wKey = v.id().key();
    } else if (wArg instanceof LitArg l && "number".equals(l.lit().kind())) {
      wKey = null;
    } else {
      return null;
    }
    if ((wKey != null && wKey.equals(pKey)) || s.id().key().equals(pKey)
        || needleVar.id().key().equals(pKey)) {
      return null;
    }
    if (conTrue == null || conFalse == null || consColon == null || consNilCon == null) {
      return null;
    }
    ctx.recordMatch(NAME, "take-eq-prefix");
    Ident worker = ensureEqTakePrefixWorker();
    if (worker == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "take-eq-prefix");
    Expr call = new App(worker, List.of(wArg, s, needleVar));
    return new CaseE(call, inner.binder(), inner.altType(), List.of(
        new Alt("data", conTrue, null, List.of(), hit),
        new Alt("data", conFalse, null, List.of(), miss)));
  }

  /**
   * Mint (once per module) the shared recursive worker
   * {@code cbs_eqTakePrefix(ww :: Int#, ds :: [Char], needle :: [Char])},
   * denoting {@code eqString ($wunsafeTake ww ds) needle} exactly:
   * the spine of {@code ds} is forced first, then the spine of
   * {@code needle}, then each character pair is unboxed and compared with
   * {@code eqChar#}; on equality with {@code ww ==# 1#} only a null tail
   * still matches, otherwise the worker recurses on {@code ww -# 1#}.
   * This mirrors {@code unsafeTake} bit-for-bit — including its whole-list
   * behavior for {@code ww <= 0} (which falls out of the recursion with no
   * special arm) — while allocating zero {@code (:)} cells itself.
   */
  private Ident ensureEqTakePrefixWorker() {
    if (eqTakeWorker != null) {
      return eqTakeWorker;
    }
    if (consColon == null || consNilCon == null || conCharU == null
        || conTrue == null || conFalse == null || tyList == null || tyChar == null) {
      return null;
    }
    Ident worker = freshTop("cbs_eqTakePrefix");
    Binder wwB = new Binder(freshLocal("cbs_eqW"), List.of(Rep.INT), false);
    Binder dsB = new Binder(freshLocal("cbs_eqDs"), List.of(Rep.LIFTED), false);
    Binder ndB = new Binder(freshLocal("cbs_eqNeedle"), List.of(Rep.LIFTED), false);
    Expr body = buildEqTakeBody(worker, wwB.id(), dsB.id(), ndB.id());
    Closure cl = new Closure("reentrant", "current", List.of(),
        List.of(wwB, dsB, ndB), body, List.of(Rep.LIFTED), false);
    pendingTopWorkers.add(new Bind(new Binder(worker, List.of(Rep.LIFTED), false), cl));
    eqTakeWorker = worker;
    return worker;
  }

  private Op eqCharOp() {
    return new Op("primop", "eqChar#", null, null, null, null, null);
  }

  private Op minusOp() {
    return new Op("primop", "-#", null, null, null, null, null);
  }

  /** Worker body for {@link #ensureEqTakePrefixWorker} (see its contract). */
  private Expr buildEqTakeBody(Ident worker, Ident ww, Ident ds, Ident needle) {
    List<Rep> lifted = List.of(Rep.LIFTED);
    List<Rep> ints = List.of(Rep.INT);
    List<Rep> words = List.of(Rep.WORD);
    Expr hit = new ConE(conTrue, List.of(), List.of());
    Expr miss = new ConE(conFalse, List.of(), List.of());
    // Fresh binders for every case/alt position (Verify + round-trip need
    // globally unique locals).
    Ident dsW = freshLocal("cbs_eqW");
    Ident nW1 = freshLocal("cbs_eqW");
    Ident cB = freshLocal("cbs_eqC");
    Ident csB = freshLocal("cbs_eqCs");
    Ident nW2 = freshLocal("cbs_eqW");
    Ident dB = freshLocal("cbs_eqD");
    Ident nsB = freshLocal("cbs_eqNs");
    Ident cW = freshLocal("cbs_eqW");
    Ident chB = freshLocal("cbs_eqCh");
    Ident dW = freshLocal("cbs_eqW");
    Ident dhB = freshLocal("cbs_eqCh");
    Ident eW = freshLocal("cbs_eqW");
    Ident wwW = freshLocal("cbs_eqW");
    Ident ww1B = freshLocal("cbs_eqN");
    Ident nsW = freshLocal("cbs_eqW");
    Ident u1 = freshLocal("cbs_eqU");
    Ident u2 = freshLocal("cbs_eqU");
    Ident u3 = freshLocal("cbs_eqU");
    Ident u4 = freshLocal("cbs_eqU");
    // Innermost first: the ww ==# 1# base case and its decrement step.
    Expr nsCase = new CaseE(new App(nsB, List.of()),
        new Binder(nsW, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), hit),
            new Alt("data", consColon, null,
                List.of(new Binder(u1, lifted, false), new Binder(u2, lifted, false)),
                miss)));
    Expr recCall = new App(worker,
        List.of(new VarArg(ww1B), new VarArg(csB), new VarArg(nsB)));
    Expr decCase = new CaseE(
        new OpE(minusOp(), List.of(new VarArg(ww), new LitArg(intLit(1))), ints, null),
        new Binder(ww1B, ints, false), primIntAlt(),
        List.of(new Alt("default", null, null, List.of(), recCall)));
    Expr wwCase = new CaseE(new App(ww, List.of()),
        new Binder(wwW, ints, false), primIntAlt(),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), nsCase),
            new Alt("default", null, null, List.of(), decCase)));
    Expr eqCase = new CaseE(
        new OpE(eqCharOp(), List.of(new VarArg(chB), new VarArg(dhB)), ints, null),
        new Binder(eW, ints, false), primIntAlt(),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), wwCase),
            new Alt("default", null, null, List.of(), miss)));
    Expr dCase = new CaseE(new App(dB, List.of()),
        new Binder(dW, lifted, false), algAlt(tyChar),
        List.of(
            new Alt("data", conCharU, null, List.of(new Binder(dhB, words, false)), eqCase),
            new Alt("default", null, null, List.of(), miss)));
    Expr cCase = new CaseE(new App(cB, List.of()),
        new Binder(cW, lifted, false), algAlt(tyChar),
        List.of(
            new Alt("data", conCharU, null, List.of(new Binder(chB, words, false)), dCase),
            new Alt("default", null, null, List.of(), miss)));
    Expr needleCons = new CaseE(new App(needle, List.of()),
        new Binder(nW2, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), miss),
            new Alt("data", consColon, null,
                List.of(new Binder(dB, lifted, false), new Binder(nsB, lifted, false)),
                cCase)));
    Expr needleEmpty = new CaseE(new App(needle, List.of()),
        new Binder(nW1, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), hit),
            new Alt("data", consColon, null,
                List.of(new Binder(u3, lifted, false), new Binder(u4, lifted, false)),
                miss)));
    return new CaseE(new App(ds, List.of()),
        new Binder(dsW, lifted, false), algAlt(tyList),
        List.of(
            new Alt("data", consNilCon, null, List.of(), needleEmpty),
            new Alt("data", consColon, null,
                List.of(new Binder(cB, lifted, false), new Binder(csB, lifted, false)),
                needleCons)));
  }

  /**
   * Inline k-prefix match on the list variable {@code s}: nested
   * {@code (:)} / {@code C#} cases with one {@code ord#} literal-alt case
   * per character, returning {@code hit} after {@code k} matches and
   * {@code miss} on any mismatch or short spine. Zero allocation.
   */
  private Expr buildPrefixMatch(Ident s, byte[] needle, Expr hit, Expr miss) {
    Expr out = hit;
    Ident rest = s;
    for (int i = needle.length - 1; i >= 0; i--) {
      int b = needle[i] & 0xFF;
      Ident ci = freshLocal("w28_c");
      Ident ri = freshLocal("w28_r");
      Ident hi = freshLocal("w28_h");
      Ident ow = freshLocal("w28_ow");
      Ident cw = freshLocal("w28_cw");
      Ident sw = freshLocal("w28_sw");
      Expr ordCase = new CaseE(
          new OpE(ordOp(), List.of(new VarArg(hi)), List.of(Rep.INT), null),
          new Binder(ow, List.of(Rep.INT), false),
          primIntAlt(),
          List.of(
              new Alt("lit", null, intLit(b), List.of(), out),
              new Alt("default", null, null, List.of(), miss)));
      Expr charCase = new CaseE(new App(ci, List.of()),
          new Binder(cw, List.of(Rep.LIFTED), false),
          algAlt(tyChar),
          List.of(
              new Alt("data", conCharU, null,
                  List.of(new Binder(hi, List.of(Rep.WORD), false)), ordCase),
              new Alt("default", null, null, List.of(), miss)));
      out = new CaseE(new App(rest, List.of()),
          new Binder(sw, List.of(Rep.LIFTED), false),
          algAlt(tyList),
          List.of(
              new Alt("data", consColon, null,
                  List.of(new Binder(ci, List.of(Rep.LIFTED), false),
                      new Binder(ri, List.of(Rep.LIFTED), false)),
                  charCase),
              new Alt("default", null, null, List.of(), miss)));
      rest = ri;
    }
    return out;
  }

  /**
   * {@code elem dict x xs} with the character-equality dictionary and a
   * fully static ASCII list: an inline {@code C#} + {@code ord#} literal
   * cascade over {@code x} returning constructor {@code True}/{@code False}
   * values, with no spine, dictionary, or per-element call.
   */
  private Expr tryElemStatic(OptCtx ctx, App a) {
    if (!isElemFun(a)) {
      return null;
    }
    if (!isCharEqDict(a.args().get(0))) {
      return null;
    }
    if (!(a.args().get(1) instanceof VarArg x)) {
      return null;
    }
    byte[] bytes = resolveStaticBytes(a.args().get(2));
    if (bytes == null || bytes.length > MAX_UNROLL) {
      return null;
    }
    if (tyChar == null || conCharU == null || conTrue == null
        || conFalse == null) {
      return null;
    }
    ctx.recordMatch(NAME, "elem-static");
    Expr hit = new ConE(conTrue, List.of(), List.of());
    Expr miss = new ConE(conFalse, List.of(), List.of());
    ctx.recordRewrite(NAME, "elem-static");
    return buildElemTest(x.id(), bytes, hit, miss);
  }

  /** Inline character-membership cascade over {@code x} (see above). */
  private Expr buildElemTest(Ident x, byte[] bytes, Expr hit, Expr miss) {
    Ident cw = freshLocal("w28_ew");
    Ident hi = freshLocal("w28_eh");
    Expr chain = miss;
    for (int i = bytes.length - 1; i >= 0; i--) {
      int b = bytes[i] & 0xFF;
      Ident ow = freshLocal("w28_eow");
      chain = new CaseE(
          new OpE(ordOp(), List.of(new VarArg(hi)), List.of(Rep.INT), null),
          new Binder(ow, List.of(Rep.INT), false),
          primIntAlt(),
          List.of(
              new Alt("lit", null, intLit(b), List.of(), hit),
              new Alt("default", null, null, List.of(), chain)));
    }
    return new CaseE(new App(x, List.of()),
        new Binder(cw, List.of(Rep.LIFTED), false),
        algAlt(tyChar),
        List.of(
            new Alt("data", conCharU, null,
                List.of(new Binder(hi, List.of(Rep.WORD), false)), chain),
            new Alt("default", null, null, List.of(), miss)));
  }

  // ------------------------------------------------------- rules: app sites
  private Expr tryAppRules(OptCtx ctx, App a, Set<String> nilVars) {
    Expr elem = tryElemStatic(ctx, a);
    if (elem != null) {
      return elem;
    }
    if (isAppendFun(a) && a.args().size() == 2
        && a.args().get(0) instanceof VarArg && a.args().get(1) instanceof VarArg) {
      String lk = ((VarArg) a.args().get(0)).id().key();
      String rk = ((VarArg) a.args().get(1)).id().key();
      if (isNilRef(lk) || nilVars.contains(lk)) {
        ctx.recordMatch(NAME, "append-nil-left");
        ctx.recordRewrite(NAME, "append-nil-left");
        return new App(((VarArg) a.args().get(1)).id(), List.of());
      }
      if (isNilRef(rk) || nilVars.contains(rk)) {
        ctx.recordMatch(NAME, "append-nil-right");
        ctx.recordRewrite(NAME, "append-nil-right");
        return new App(((VarArg) a.args().get(0)).id(), List.of());
      }
      Ident hv = ((VarArg) a.args().get(0)).id();
      Ident tv = ((VarArg) a.args().get(1)).id();
      Bind hb = currentTop(hv.key());
      // S1: never duplicate a top-level "updatable" CAF across call sites.
      // Rewriting hv ++ tv with a shared CAF hv would sink a private tail
      // into shared code (or duplicate the CAF body per use); only
      // "single-entry" top-level closures may sink here. Local single-use
      // let thunks keep flowing through trySinkOne below.
      if (hb != null && hb.rhs() instanceof Closure hc && hc.args().isEmpty()
          && !"updatable".equals(hc.update())
          && hc.body() instanceof App call && !call.fun().key().equals(hv.key())) {
        ctx.recordMatch(NAME, "builder-sink");
        Ident sink = ensureSink(call, a.fun());
        if (sink != null) {
          List<Arg> nargs = new ArrayList<>(call.args());
          nargs.add(new VarArg(tv));
          ctx.recordRewrite(NAME, "builder-sink");
          return new App(sink, List.copyOf(nargs));
        }
      }
    }
    if (canUnroll && a.fun().name().equals("unpackCString#") && a.args().size() == 1
        && isUnpackFun(a, 1)) {
      ctx.recordMatch(NAME, "unpack-cstring");
      byte[] bytes = resolveBytes(a.args().get(0));
      if (bytes != null && validBytes(bytes)) {
        Expr chain = buildChain(bytes, new VarArg(nilValue));
        if (chain != null) {
          ctx.recordRewrite(NAME, "unpack-cstring");
          return chain;
        }
      }
      return a;
    }
    if (canUnroll && a.fun().name().equals("unpackAppendCString#") && a.args().size() == 2
        && isUnpackFun(a, 2)) {
      ctx.recordMatch(NAME, "unpack-append");
      byte[] bytes = resolveBytes(a.args().get(0));
      if (bytes != null && validBytes(bytes)) {
        Expr chain = buildChain(bytes, a.args().get(1));
        if (chain != null) {
          ctx.recordRewrite(NAME, "unpack-append");
          return chain;
        }
      }
      return a;
    }
    return a;
  }

  private boolean isAppendFun(App a) {
    if (!"++".equals(a.fun().name())) {
      return false;
    }
    External e = exts.get(a.fun().key());
    return e != null && e.arity() == 2;
  }

  private boolean isUnpackFun(App a, int arity) {
    External e = exts.get(a.fun().key());
    return e != null && e.arity() == arity;
  }

  private boolean isNilRef(String key) {
    External e = exts.get(key);
    if (e != null && "[]".equals(e.id().name()) && e.arity() == 0) {
      return true;
    }
    Constructor c = ctors.get(key);
    return c != null && "[]".equals(c.id().name())
        && c.fieldReps() != null && c.fieldReps().isEmpty();
  }

  private boolean isNilCon(Ident con) {
    if (con == null) {
      return false;
    }
    Constructor c = ctors.get(con.key());
    if (c != null) {
      return "[]".equals(con.name()) && c.fieldReps() != null && c.fieldReps().isEmpty();
    }
    return "[]".equals(con.name());
  }

  private Ident findCon(String name, int fields) {
    for (Constructor c : ctors.values()) {
      if (name.equals(c.id().name()) && c.fieldReps() != null
          && c.fieldReps().size() == fields) {
        return c.id();
      }
    }
    return null;
  }

  private Ident findNilValue() {
    for (External e : exts.values()) {
      if ("[]".equals(e.id().name()) && e.arity() == 0) {
        return e.id();
      }
    }
    return null;
  }

  private byte[] resolveBytes(Arg a) {
    if (a instanceof VarArg v) {
      return strings.get(v.id().key());
    }
    if (a instanceof LitArg l && "string".equals(l.lit().kind())) {
      return l.lit().bytes();
    }
    return null;
  }

  private static boolean validBytes(byte[] bytes) {
    if (bytes == null || bytes.length > MAX_UNROLL) {
      return false;
    }
    for (byte b : bytes) {
      int u = b & 0xFF;
      if (u == 0x09 || u == 0x0A || u == 0x0D) {
        continue;
      }
      if (u < 0x20 || u > 0x7E) {
        return false;
      }
    }
    return true;
  }

  private Expr buildChain(byte[] bytes, Arg tail) {
    if (!(tail instanceof VarArg tv)) {
      return null;
    }
    int n = bytes.length;
    if (n == 0) {
      return new App(tv.id(), List.of());
    }
    List<Ident> heads = new ArrayList<>(n);
    List<Ident> cells = new ArrayList<>(n);
    List<Lit> lits = new ArrayList<>(n);
    for (byte b : bytes) {
      heads.add(freshLocal("cbs_h"));
      cells.add(freshLocal("cbs_c"));
      lits.add(new Lit("char", null, Integer.toString(b & 0xFF),
          null, null, null, null, null));
    }
    // Innermost first: wrapping iteration i adds lets inside the lets for
    // j > i, so cell i (depending on cell i+1) ends up deeper than cell
    // i+1. The final tree reads let h_{n-1} in let c_{n-1} in ... in
    // let h_0 in let c_0 in c_0, where every ConRhs mentions only
    // outer-scope variables (never a same-group sibling), exactly like
    // frontend-emitted unpack nests.
    Expr body = new App(cells.get(0), List.of());
    for (int i = 0; i < n; i++) {
      Arg next = (i == n - 1) ? new VarArg(tv.id()) : new VarArg(cells.get(i + 1));
      Bind cell = new Bind(new Binder(cells.get(i), List.of(Rep.LIFTED), false),
          new ConRhs("current", consColon,
              List.of(new VarArg(heads.get(i)), next), List.of()));
      Bind head = new Bind(new Binder(heads.get(i), List.of(Rep.LIFTED), false),
          new ConRhs("current", conChar, List.of(new LitArg(lits.get(i))), List.of()));
      body = new LetE(false, false, List.of(head),
          new LetE(false, false, List.of(cell), body));
    }
    return body;
  }

  /**
   * Mint a fresh top-level ident in the owning document's namespace.
   * Shares the {@link #freshSeq} counter with {@link #freshLocal} so the
   * numeric suffixes stay unique across both namespaces.
   */
  private Ident freshTop(String base) {
    for (int i = 0; ; i++) {
      String name = base + "_" + (freshSeq + i);
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("module", docModule);
      m.put("name", name);
      m.put("ns", "v");
      m.put("unit", docUnit);
      Ident id = new Ident(Json.render(m), "binding", docUnit, docModule, "v", name, null, -1);
      if (taken.add(id.key())) {
        freshSeq += i + 1;
        return id;
      }
    }
  }

  private Ident freshLocal(String base) {
    for (int i = 0; ; i++) {
      String name = base + "_" + (freshSeq + i);
      int ord = 1000000 + freshSeq + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", ord);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
      if (taken.add(id.key())) {
        freshSeq += i + 1;
        return id;
      }
    }
  }
}
