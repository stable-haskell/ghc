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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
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
 *       {@code x:[]} becomes {@code x:tail}, and nested appends
 *       re-associate; anything else (foreign calls, primops, literals,
 *       non-{@code :} constructors) refuses the site. The worker lands in
 *       the builder's group (marked recursive) and shares the builder's
 *       update/ccs/free/reps. Case-bound builder results
 *       ({@code case (f x) of w -> ... w ++ t ...}) are left alone: dropping
 *       the case would change what is forced, so that shape stays a
 *       follow-up.</li>
 * </ol>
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
  /** Pre-pass snapshot of every top-level bind, by key. */
  private Map<String, Bind> topBinds;
  /** Pre-pass group index (into the rebuilt item list) per top-level key. */
  private Map<String, Integer> topGroupIdx;
  /** Rewritten top-level binds, filled as groups are processed. */
  private Map<String, Bind> rewrittenTop;
  /** Synthesized tail-specialized builders, by source builder key. */
  private Map<String, Ident> sinks;
  /** New binds appended to their source group after traversal. */
  private List<PendingSink> pendingSinks;
  /** Owning document identity: synthesized top-level workers need global idents. */
  private String docModule;
  private String docUnit;

  private record PendingSink(int groupIdx, Bind bind) {}

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    docModule = doc.module();
    docUnit = doc.unit();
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
    pendingSinks = new ArrayList<>();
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

  private Bind rewriteTopBind(OptCtx ctx, Bind b, Set<String> nilVars) {
    if (b.rhs() instanceof Closure c) {
      Expr body = rewriteExpr(ctx, c.body(), nilVars);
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
      Expr body = rewriteExpr(ctx, c.body(), nilVars);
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
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = rewriteExpr(ctx, a.rhs(), nilVars);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Set<String> inner = new LinkedHashSet<>(nilVars);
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
    Expr body = replaceAt(l.body(), use.path(), wrapped);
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
    Expr body = replaceAt(l.body(), use.path(), wrapped);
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
      boolean abort = false;
      UseSite found = null;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          if (findUse(cl.body(), key, path, binders, true) != null) {
            abort = true;
            break;
          }
        }
      }
      if (!abort) {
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
      return found;
    }
    if (e instanceof TickE t) {
      path.add(new Step(TICK_BODY, -1));
      UseSite s = findUse(t.body(), key, path, binders, inClosure);
      path.remove(path.size() - 1);
      return s;
    }
    return null;
  }

  private Expr replaceAt(Expr e, List<Step> path, Expr replacement) {
    if (path.isEmpty()) {
      return replacement;
    }
    Step s = path.get(0);
    List<Step> rest = path.subList(1, path.size());
    if (e instanceof CaseE c) {
      if (s.kind() == SCRUT) {
        Expr scrut = replaceAt(c.scrut(), rest, replacement);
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
            Expr rhs = replaceAt(a.rhs(), rest, replacement);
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
        Expr body = replaceAt(l.body(), rest, replacement);
        if (body == null) {
          return null;
        }
        return new LetE(l.noEscape(), l.rec(), l.binds(), body);
      }
      return null;
    }
    if (e instanceof TickE t) {
      if (s.kind() == TICK_BODY) {
        Expr body = replaceAt(t.body(), rest, replacement);
        if (body == null) {
          return null;
        }
        return new TickE(t.tick(), body);
      }
      return null;
    }
    return null;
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
    Ident sink = ensureSink(ctx, call, tv.id(), ua.fun(), nilVars);
    if (sink == null) {
      return null;
    }
    List<Arg> nargs = new ArrayList<>(call.args());
    nargs.add(new VarArg(tv.id()));
    Expr rep = new App(sink, List.copyOf(nargs));
    Expr body = replaceAt(l.body(), use.path(), rep);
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
   * {@code call}, synthesizing {@code f_sink(params..., tail)} on first use.
   * The caller records the match; this returns {@code null} fail-closed.
   */
  private Ident ensureSink(
      OptCtx ctx, App call, Ident tail, Ident appendFun, Set<String> nilVars) {
    String fKey = call.fun().key();
    Ident known = sinks.get(fKey);
    if (known != null) {
      return known;
    }
    Bind fb = topBinds.get(fKey);
    if (fb == null || !(fb.rhs() instanceof Closure f)) {
      return null;
    }
    Bind fresh = currentTop(fKey);
    Closure src = (fresh != null && fresh.rhs() instanceof Closure c) ? c : f;
    if (call.args().size() != src.args().size()) {
      return null;
    }
    for (Binder p : src.args()) {
      if (!p.reps().equals(List.of(Rep.LIFTED))) {
        return null;
      }
    }
    Set<String> params = new LinkedHashSet<>();
    for (Binder p : src.args()) {
      params.add(p.id().key());
    }
    if (params.contains(tail.key())) {
      return null;
    }
    for (Ident fr : src.free()) {
      if (fr.key().equals(tail.key())) {
        return null;
      }
    }
    Set<String> inner = new LinkedHashSet<>();
    collectBodyBinders(src.body(), inner);
    if (inner.contains(tail.key())) {
      return null;
    }
    // The worker is appended as a top-level bind, so it needs a global
    // (module-qualified) ident: backend admission resolves same-document
    // calls through the program scope, which never sees local idents.
    Ident sink = freshTop("cbs_sink");
    Expr pushed = pushTail(src.body(), tail, appendFun, fKey, src.args().size(),
        sink);
    if (pushed == null) {
      return null;
    }
    List<Binder> sargs = new ArrayList<>(src.args());
    sargs.add(new Binder(tail, List.of(Rep.LIFTED), false));
    Closure sc = new Closure(src.update(), src.ccs(), src.free(),
        List.copyOf(sargs), pushed, src.typeReps(), src.deadEnd());
    Bind sb = new Bind(new Binder(sink, fb.binder().reps(), false), sc);
    sinks.put(fKey, sink);
    Integer gi = topGroupIdx.get(fKey);
    if (gi == null) {
      sinks.remove(fKey);
      return null;
    }
    pendingSinks.add(new PendingSink(gi, sb));
    taken.add(sink.key());
    return sink;
  }

  /** Every binder key declared inside {@code e} (lets, cases, closures). */
  private void collectBodyBinders(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      collectBodyBinders(c.scrut(), out);
      out.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectBodyBinders(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure c) {
          for (Binder a : c.args()) {
            out.add(a.id().key());
          }
          collectBodyBinders(c.body(), out);
        }
      }
      collectBodyBinders(l.body(), out);
    } else if (e instanceof TickE t) {
      collectBodyBinders(t.body(), out);
    }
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
      return null;
    }
    if (r instanceof ConE c) {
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
      return new LetE(l.noEscape(), l.rec(), l.binds(), pb);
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

  // ------------------------------------------------------- rules: app sites
  private Expr tryAppRules(OptCtx ctx, App a, Set<String> nilVars) {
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
        Ident sink = ensureSink(ctx, call, tv, a.fun(), nilVars);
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
