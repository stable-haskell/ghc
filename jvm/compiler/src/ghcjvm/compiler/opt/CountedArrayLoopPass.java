// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28C pass ({@code "counted-array-loop"}): general counted byte-loop
 * 8-byte vectorization over {@code ByteArray#} and {@code Addr#}.
 *
 * <p>Matches any counted tail-recursive loop (a single-binding {@code rec}
 * local closure or top-level closure) that steps a monotonic {@code Int#}
 * index {@code i} by {@code +# 1} up to a loop-invariant bound {@code len}
 * ({@code case >=# i len} or {@code case <# i len} with the standard
 * exit-when-{@code i >= len} layout):
 *
 * <ul>
 *   <li><b>Reduce</b>: the body loads one unsigned byte at index {@code i}
 *       ({@code indexWord8Array#}, {@code readWord8Array#},
 *       {@code readWord8OffAddr#} possibly over {@code plusAddr#}) and folds
 *       it into an integer/word accumulator with an associative op
 *       ({@code +#} / {@code plusWord#}).</li>
 *   <li><b>Gather</b>: the same counted shape, but the fold is a bitwise
 *       gather ({@code or#} / {@code xor#} over {@code Word#}) of the loaded
 *       byte shifted into its little-endian lane ({@code uncheckedShiftL#}
 *       of the zero-extended byte by {@code *# idx 8} in either operand
 *       order), as in little-endian {@code foldl'} word assembly. The fast
 *       word loop folds the loaded word directly with the same op instead
 *       of the SWAR byte sum; lane/iteration correspondence (hence
 *       {@code or#}/{@code xor#} equivalence with the scalar loop at every
 *       index, including wrapped shifts past bit 63) follows from the
 *       backend's masking shifts and little-endian word lanes.</li>
 *   <li><b>Fill</b>: the body computes a pure scalar byte value from the
 *       index (pure integer/word ALU and conversions over the index and
 *       loop-invariant values only; {@code remInt#}-style divisors must be
 *       non-zero literals) and stores it with {@code writeWord8Array#} /
 *       {@code writeWord8OffAddr#} via a nested single-argument join.</li>
 * </ul>
 *
 * <p>Rewrite: the loop head gains an in-loop dispatch. When the index is
 * 8-aligned and at least 8 elements remain, control enters a fresh nested
 * word loop over word index {@code k} that processes 8 bytes per iteration
 * (one {@code indexWordArray#} / {@code readWordOffAddr#} load with a 6-op
 * SWAR byte sum for reductions, or one coalesced {@code writeWordArray#} /
 * {@code writeWordOffAddr#} store of 8 packed lanes for fills) and then
 * tail-calls the original scalar loop for the exact
 * {@code i = (wordCount << 3) .. len - 1} epilogue. Misaligned or short
 * iterations run the untouched original body. Semantics (bounds checks,
 * exit values, state threading, exception points for well-defined programs)
 * are preserved: every accessed byte lies within the original index range,
 * and the epilogue reuses the original loop verbatim.
 *
 * <p>Never matches benchmark-specific names, literals, or modules: matching
 * is purely structural over primop names and loop shape, and every
 * constructed primop is guarded by {@link Primops#supported}. Bails out
 * (leaving the site untouched) on any unrecognized shape.
 *
 * <p>Note [Touch keep-alive in counted loops]
 * -------------------------------------------
 * GHC emits a keep-alive {@code case touch#(buf, void#) of _ -> REST}
 * after an {@code Addr#} read whose buffer must stay alive across the
 * read (the raw address is not a garbage-collector root). The reduce
 * and gather chain walk accepts exactly one such case, positioned after
 * the load, with a void state token, an empty binder, and a single
 * binder-free {@code data} alternative; the touched buffer must be
 * loop-invariant by the same bar as the load buffer (neither a loop
 * argument nor chain-bound, resolvable from outside). The fast word
 * loop re-emits the touch once per word iteration immediately after the
 * word load, mirroring the scalar load-touch order, so every accessed
 * byte keeps its original keep-alive. A touch before the load, a second
 * touch, a non-void state token or binder, a non-data alternative, a
 * loop-varying buffer, or an unsupported {@code touch#} lane all fail
 * closed and keep the original loop.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the raw/derived binding counts come from one
 * fused walk, the exit-test scratch set is reused across alternatives,
 * and the emit/copy scratch lists are pre-sized from their known bounds.
 * Every rewrite decision is unchanged.
 */
public final class CountedArrayLoopPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "counted-array-loop";

  /** Mask literals for the 8-byte SWAR sum (all fit in signed 64 bits). */
  private static final String MASK_LO = "71777214294589695"; // 0x00FF00FF00FF00FF
  private static final String MASK_MID = "281470681808895"; // 0x0000FFFF0000FFFF
  private static final String MASK_SUM = "65535"; // 0xFFFF

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    Ctx c = new Ctx(ctx, doc);
    // Lazy per-group lists: unchanged groups (the common case on
    // non-matching documents) share the input list instead of paying one
    // ArrayList plus one defensive copy per visited group. See Note
    // [Counted-array hot-path allocation].
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = null;
        List<Bind> src = g.binds();
        for (int i = 0; i < src.size(); i++) {
          Bind nb = rewriteBind(c, src.get(i));
          if (nb != src.get(i)) {
            if (binds == null) {
              binds = new ArrayList<>(src);
            }
            binds.set(i, nb);
            changed = true;
          }
        }
        items.add(binds == null ? item : new BindGroup(g.rec(), List.copyOf(binds)));
      } else {
        items.add(item);
      }
    }
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  // ------------------------------------------------------------ pass state

  /** Per-run state: doc scope keys, the fresh-name supply, and stats. */
  private static final class Ctx {
    final OptCtx ctx;
    final Set<String> topKeys = new HashSet<>();
    final Set<String> extKeys = new HashSet<>();
    final Set<String> used = new HashSet<>();
    Ident voidIdent;
    int freshSeq;
    /** Memoized lane gate: one 17-lookup probe per document, not per loop. */
    Boolean lanes;

    /** True when every constructed primop is admitted in this profile. */
    boolean lanes() {
      if (lanes == null) {
        lanes = lanesAvailable();
      }
      return lanes;
    }

    Ctx(OptCtx ctx, Doc doc) {
      this.ctx = ctx;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            topKeys.add(b.binder().id().key());
            collectKeysBind(b, used);
          }
        } else if (item instanceof ghcjvm.compiler.Jstg.StringItem s) {
          topKeys.add(s.binder().id().key());
          used.add(s.binder().id().key());
        }
      }
      if (doc.externals() != null) {
        extKeys.addAll(doc.externals().keySet());
        for (String k : doc.externals().keySet()) {
          used.add(k);
        }
      }
      // The per-bind loop above already collected every binding key, so a
      // second document walk here would re-scan identical subtrees.
      voidIdent = findVoid(doc);
    }

    /** Mint a fresh local ident whose key collides with nothing in scope. */
    Ident mint(String base) {
      for (int i = 0; ; i++) {
        String name = "calw" + base + (i == 0 ? "" : i);
        Map<String, Object> m = new LinkedHashMap<>();
        m.put("entity", "binding");
        m.put("name", name);
        m.put("ns", "v");
        m.put("ord", 0);
        String key = Json.render(m);
        if (!used.contains(key)) {
          used.add(key);
          return new Ident(key, "binding", null, null, "v", name, null, 0);
        }
      }
    }
  }

  private static void collectKeysBind(Bind b, Set<String> out) {
    out.add(b.binder().id().key());
    if (b.rhs() instanceof Closure c) {
      for (Binder a : c.args()) {
        out.add(a.id().key());
      }
      collectKeysExpr(c.body(), out);
    }
  }

  private static void collectKeysExpr(Expr e, Set<String> out) {
    if (e instanceof App a) {
      out.add(a.fun().key());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof ConE c) {
      out.add(c.con().key());
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
    } else if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectKeysExpr(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectKeysExpr(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        collectKeysBind(b, out);
      }
      collectKeysExpr(l.body(), out);
    } else if (e instanceof TickE t) {
      collectKeysExpr(t.body(), out);
    }
  }

  /** True for a zero-width binder (empty reps or a single void rep). */
  private static boolean isVoidBinder(Binder b) {
    if (b.reps().isEmpty()) {
      return true;
    }
    return b.reps().size() == 1 && b.reps().get(0).isVoid();
  }

  /**
   * A state/carry arg that resolves to a void loop parameter carries no
   * runtime lane: re-emit it as the {@code void#} external (zero local slots,
   * zero {@code free} capture) instead of a block local.
   */
  private static Arg voidOrState(Ctx c, Head h, Arg st) {
    if (st instanceof VarArg v) {
      for (Binder a : h.args()) {
        if (a.id().key().equals(v.id().key()) && isVoidBinder(a)) {
          return var(c.voidIdent);
        }
      }
    }
    return st;
  }

  /** The {@code void#} external ident, or a canonically-keyed fallback. */
  private static Ident findVoid(Doc doc) {
    if (doc.externals() != null) {
      for (Map.Entry<String, ghcjvm.compiler.Jstg.External> e : doc.externals().entrySet()) {
        if ("void#".equals(e.getValue().id().name())) {
          return e.getValue().id();
        }
      }
    }
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "void#");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Prim",
        "v", "void#", null, -1);
  }

  // ------------------------------------------------------------ traversal

  private static Bind rewriteBind(Ctx c, Bind b) {
    if (!(b.rhs() instanceof Closure cl)) {
      return b;
    }
    Expr body = rewriteExpr(c, cl.body());
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(),
        new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
            cl.typeReps(), cl.deadEnd()));
  }

  private static Expr rewriteExpr(Ctx c, Expr e) {
    if (e instanceof CaseE ce) {
      Expr scrut = rewriteExpr(c, ce.scrut());
      List<Alt> alts = null;
      boolean changed = scrut != ce.scrut();
      for (int i = 0; i < ce.alts().size(); i++) {
        Alt a = ce.alts().get(i);
        Expr rhs = rewriteExpr(c, a.rhs());
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(ce.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          changed = true;
        }
      }
      if (!changed) {
        return e;
      }
      return new CaseE(scrut, ce.binder(), ce.altType(),
          alts == null ? ce.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = null;
      boolean changed = false;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Bind nb = rewriteBind(c, b);
        if (nb != b) {
          if (binds == null) {
            binds = new ArrayList<>(l.binds());
          }
          binds.set(i, nb);
          changed = true;
        }
      }
      Expr body = rewriteExpr(c, l.body());
      if (body != l.body()) {
        changed = true;
      }
      LetE rebuilt = changed
          ? new LetE(l.noEscape(), l.rec(),
              binds == null ? l.binds() : List.copyOf(binds), body)
          : l;
      Expr matched = tryMatchLoop(c, rebuilt);
      return matched != null ? matched : rebuilt;
    }
    if (e instanceof TickE t) {
      Expr body = rewriteExpr(c, t.body());
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  // ------------------------------------------------------------ builders

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> WORD8 = List.of(Rep.WORD8);
  private static final List<Rep> EMPTY_REPS = List.of();

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static boolean isIntLit(Arg a, String value) {
    return a instanceof LitArg l && "number".equals(l.lit().kind())
        && "int".equals(l.lit().type()) && value.equals(l.lit().value());
  }

  private static long intLitValue(Arg a, long fallback) {
    if (a instanceof LitArg l && "number".equals(l.lit().kind())
        && l.lit().value() != null) {
      try {
        return Long.parseLong(l.lit().value());
      } catch (NumberFormatException e) {
        return fallback;
      }
    }
    return fallback;
  }

  private static AltType primAlt(Rep rep) {
    return new AltType("prim", 0, null, rep);
  }

  private static Alt defaultAlt(Expr rhs) {
    return new Alt("default", null, null, List.of(), rhs);
  }

  private static Alt litAlt(String value, Expr rhs) {
    return new Alt("lit", null, intLit(value), List.of(), rhs);
  }

  /** {@code case scrut of b -> rhs} with a single default alternative. */
  private static Expr caseDefault(Expr scrut, Binder binder, AltType altType, Expr rhs) {
    return new CaseE(scrut, binder, altType, List.of(defaultAlt(rhs)));
  }

  /** {@code case scrut of b -> rhs} with a primitive alt type. */
  private static Expr primCase(Binder binder, Rep rep, Expr scrut, Expr rhs) {
    return new CaseE(scrut, binder, primAlt(rep), List.of(defaultAlt(rhs)));
  }

  private static OpE op(String name, List<Arg> args, List<Rep> resultReps) {
    return new OpE(primop(name), List.copyOf(args), List.copyOf(resultReps), null);
  }

  private static VarArg var(Ident id) {
    return new VarArg(id);
  }

  private static boolean argKey(Arg a, String key) {
    return a instanceof VarArg v && v.id().key().equals(key);
  }

  /**
   * Every primop this pass may construct. Hoisted to a shared constant so
   * the memoized per-document probe ({@link Ctx#lanes}) does not pay one
   * 19-element array allocation per document. See Note [Counted-array
   * hot-path allocation].
   */
  private static final String[] LANE_PROBES = {"+#", "-#", "<#", ">=#", "andI#",
      "uncheckedIShiftRA#", "uncheckedIShiftL#", "indexWordArray#",
      "writeWordArray#", "readWordOffAddr#", "writeWordOffAddr#", "and#",
      "or#", "xor#", "uncheckedShiftL#", "uncheckedShiftRL#", "plusWord#",
      "int2Word#", "word2Int#"};

  /**
   * True when every constructed primop below is admitted in this profile.
   * {@code word8ToWord#}/{@code wordToWord8#} are deliberately absent: they
   * are only <em>matched</em> in scalar loop bodies (frontend -O1 emits them
   * for byte loads/stores) and never constructed by this pass, whose SWAR
   * packing and byte-sum lanes use {@code int2Word#}/{@code word2Int#}.
   */
  private static boolean lanesAvailable() {
    for (String p : LANE_PROBES) {
      if (!Primops.supported(p)) {
        return false;
      }
    }
    return true;
  }

  // ------------------------------------------------------------ loop head

  /*
   * Note [Counted-array hot-path allocation]
   * ----------------------------------------
   * Every single-binding {@code rec} let in the document is a counted-loop
   * candidate, but real loops are rare, so the head matcher must not
   * allocate on the fail-fast path:
   *
   * <ul>
   *   <li>The per-group rewrite lists are lazy: unchanged groups share the
   *       input list instead of paying one {@code ArrayList} plus one
   *       defensive copy per visited group.</li>
   *   <li>The 19-probe lane gate ({@link #LANE_PROBES}) is a shared
   *       constant, not a per-document array.</li>
   *   <li>The unboxing peel below runs only behind the
   *       {@link #isPeelCandidate} shape precheck and lives in the outlined
   *       {@link #coldPeelLoopUnboxes} cold method, so the hot head matcher
   *       stays well under the C2 325-byte inline budget. The peel never
   *       copies the whole-document key sets: loop-locality is tested
   *       directly against the formals and head binders
   *       ({@link #coldIsLocalKey}), and outer visibility against the
   *       document sets plus the (small) loop capture list
   *       ({@link #coldIsOuterRef}).</li>
   *   <li>Binder-frequency gates use capped single-key counts
   *       ({@link #countKeyBound}) and first-repeat detection
   *       ({@link #hasDuplicateBinds}) instead of full boxed histograms,
   *       exiting on the second hit.</li>
   * </ul>
   *
   * <p>All gates still fail closed on exactly the same shapes: the refactor
   * only removes allocations and redundant walks, never a check.
   */

  /** Peeled unboxing prefix shared by the plain and affine head paths. */
  private record Peel(Expr bodyArm, List<CaseE> unboxes, Set<String> keys) {}

  /**
   * Cheap shape precheck for the loop-invariant unboxing peel: the body arm
   * opens with a single-alt data case over a bare application. Only then
   * does the caller enter the allocating {@link #coldPeelLoopUnboxes}.
   */
  private static boolean isPeelCandidate(Expr bodyArm) {
    return bodyArm instanceof CaseE uc && "alg".equals(uc.altType().t())
        && uc.alts().size() == 1 && "data".equals(uc.alts().get(0).c())
        && uc.scrut() instanceof App ua && ua.args().isEmpty();
  }

  /** True when {@code sk} is loop-local: a head binder or a loop formal. */
  private static boolean coldIsLocalKey(List<Binder> args, String loopKey,
      String keyA, String keyB, String keyC, String sk) {
    if (sk.equals(loopKey) || sk.equals(keyA)) {
      return true;
    }
    if ((keyB != null && sk.equals(keyB)) || (keyC != null && sk.equals(keyC))) {
      return true;
    }
    return isLoopArgKey(args, sk);
  }

  /**
   * True when {@code sk} resolves outside the loop: a document-level name,
   * an external, the loop capture list, or an already-peeled key.
   */
  private static boolean coldIsOuterRef(Ctx c, Closure loop, Set<String> peeledKeys, String sk) {
    if (c.topKeys.contains(sk) || c.extKeys.contains(sk) || peeledKeys.contains(sk)) {
      return true;
    }
    for (Ident f : loop.free()) {
      if (f.key().equals(sk)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Outlined cold peel of loop-invariant single-constructor unboxing cases
   * at the top of a counted-loop body arm. Plain loops pass the exit binder
   * as {@code keyA} with null {@code keyB}/{@code keyC}; affine loops pass
   * both exit binders plus the derived index key. Returns the narrowed body
   * arm with the peeled prefix (possibly empty).
   */
  private static Peel coldPeelLoopUnboxes(Ctx c, Closure loop, List<Binder> args,
      String loopKey, String keyA, String keyB, String keyC, Expr bodyArm) {
    List<CaseE> peeledUnboxes = new ArrayList<>();
    Set<String> peeledKeys = new HashSet<>();
    while (isPeelCandidate(bodyArm)) {
      CaseE uc = (CaseE) bodyArm;
      String sk = ((App) uc.scrut()).fun().key();
      if (coldIsLocalKey(args, loopKey, keyA, keyB, keyC, sk)
          || !coldIsOuterRef(c, loop, peeledKeys, sk)) {
        break;
      }
      boolean conflict = coldIsLocalKey(args, loopKey, keyA, keyB, keyC,
          uc.binder().id().key());
      for (Binder ub : uc.alts().get(0).binders()) {
        if (coldIsLocalKey(args, loopKey, keyA, keyB, keyC, ub.id().key())) {
          conflict = true;
        }
      }
      if (conflict) {
        break;
      }
      peeledUnboxes.add(uc);
      peeledKeys.add(uc.binder().id().key());
      for (Binder ub : uc.alts().get(0).binders()) {
        peeledKeys.add(ub.id().key());
      }
      bodyArm = uc.alts().get(0).rhs();
    }
    return new Peel(bodyArm, peeledUnboxes, peeledKeys);
  }

  /**
   * Note [Affine counted index]
   * ----------------------------
   * Real {@code -O1} bytestring/builder loops do not always count the used
   * index directly. GHC floats an offset addition out of the loop and counts
   * a raw counter instead:
   *
   * <pre>
   * let rec wgo raw acc = case +#(base, raw) of d ->
   *     case <#(d, 0) of { default -> case >=#(d, len) of
   *         { default -> BODY(d); lit 1 -> exit }; lit 1 -> exit }
   *     in wgo 0 acc0
   * </pre>
   *
   * The used index {@code d} is <em>affine-derived</em> ({@code base +# raw}
   * with a loop-invariant {@code base}) and stepped under a <em>double
   * bound</em> ({@code 0 <= d < len}, either nesting order, either test
   * polarity, each test continuing exactly on its in-range side). The raw
   * counter
   * steps by exactly {@code +# 1}; the base never changes; hence the derived
   * index steps by exactly 1 as well, and every accessed byte lies within
   * the original {@code [0, len)} range.
   *
   * <p>Soundness rests on four narrow, mechanically checked properties
   * (each fails closed to "not a counted loop"):
   * <ol>
   *   <li>Stride 1: exactly one prelude operand is the loop {@code Int#}
   *       counter; the other (variable or int literal) is loop-invariant
   *       (see {@link #parseAffineHead}), so {@code d} advances by 1 per
   *       raw step. Scaled ({@code *#}), differenced, or doubly-varying
   *       preludes refuse.</li>
   *   <li>Double-bound dominance: the lower test proves {@code d >= 0}
   *       (bound literal {@code 0} only) and the upper test proves
   *       {@code d < len} (invariant bound, same bar as plain lengths), so
   *       the dispatch range is in-bounds by construction. Offset-shifted
   *       lower bounds, {@code <=#}/{@code >#} operators, and non-dominating
   *       layouts refuse.</li>
   *   <li>Overflow transparency: the dispatch and the word loop reuse
   *       the head-bound derived value (no recomputation, hence the exact
   *       head value including any wrap), and the word-loop epilogue
   *       resumes the scalar loop at the threaded raw counter, which
   *       advanced by exactly 8 per word iteration and therefore equals
   *       the scalar's repeated {@code +# 1} steps modulo 2^64. No new
   *       wrap is introduced.</li>
   *   <li>Feedback integrity: an affine fold must fold the threaded
   *       accumulator itself (never the raw counter, the derived index, or
   *       another loop-varying value, which the scalar loop reads fresh
   *       each iteration without feedback); affine fill values must be pure
   *       in the derived index. Anything else refuses.</li>
   * </ol>
   *
   * <p>See Note [Join unroll in-nest references] for the switched-exit
   * loops this head alone does not cover.
   *
   * <p>Parsed counted-loop head shared by the reduce and fill matchers.
   */
  private record Head(
      String loopKey,
      int idxPos,
      String idxKey,
      Arg lenArg,
      String lenKey,
      String exitBinderKey,
      Expr bodyArm,
      Expr exitArm,
      Alt bodyAlt,
      Alt exitAlt,
      Set<String> loopBinders,
      List<CaseE> peeledUnboxes,
      Set<String> peeledKeys,
      List<Binder> args,
      // See Note [Affine counted index]: plain loops carry affine=false,
      // rawKey=idxKey, and null/empty affine fields.
      boolean affine,
      String rawKey,
      String baseKey,
      Arg baseArg,
      String exitBinderKey2,
      Expr exitArm2,
      List<CaseE> headSpine) {}

  private static Expr tryMatchLoop(Ctx c, LetE l) {
    if (!l.rec() || l.binds().size() != 1) {
      return null;
    }
    Bind b = l.binds().get(0);
    if (!(b.rhs() instanceof Closure loop)) {
      return null;
    }
    if (hasTick(loop.body())) {
      return null;
    }
    Expr early = tryJoinUnroll(c, l, b, loop);
    if (early != null) {
      return early;
    }
    if (!c.lanes()) {
      return null;
    }
    Head h = parseHead(c, b.binder(), loop);
    if (h == null) {
      return null;
    }
    // See Note [Affine counted index]: affine double-bound heads are
    // counted separately so firing floors can tell them apart.
    c.ctx.recordMatch(NAME, h.affine() ? "loop-head-affine" : "loop-head");
    Expr out = tryReduce(c, l, b, loop, h);
    if (out != null) {
      return out;
    }
    out = tryFill(c, l, b, loop, h);
    if (out != null) {
      c.ctx.recordRewrite(NAME, "fill");
      return out;
    }
    out = tryArrayFusion(c, l, b, loop, h);
    if (out != null) {
      c.ctx.recordRewrite(NAME, "array-fusion");
      return out;
    }
    return null;
  }

  private static boolean hasTick(Expr e) {
    if (e instanceof TickE) {
      return true;
    }
    if (e instanceof CaseE ce) {
      if (hasTick(ce.scrut())) {
        return true;
      }
      for (Alt a : ce.alts()) {
        if (hasTick(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && hasTick(cl.body())) {
          return true;
        }
      }
      return hasTick(l.body());
    }
    return false;
  }

  /** The two arms of a counted exit test: the int-literal arm and default. */
  private record LitDef(Alt litArm, Alt defaultArm) {}

  /**
   * Split a primitive {@code Int#} exit test into its literal and default
   * arms. Fails closed (null) on anything but exactly one {@code lit 0/1}
   * arm and one {@code default} arm, both binder-free.
   */
  private static LitDef splitLitDefault(CaseE exit) {
    if (exit.alts().size() != 2) {
      return null;
    }
    Alt litArm = null;
    Alt defaultArm = null;
    for (Alt a : exit.alts()) {
      if (a.c().equals("lit") && a.binders().isEmpty() && a.lit() != null
          && "number".equals(a.lit().kind()) && "int".equals(a.lit().type())
          && ("0".equals(a.lit().value()) || "1".equals(a.lit().value()))) {
        if (litArm != null) {
          return null;
        }
        litArm = a;
      } else if (a.c().equals("default") && a.binders().isEmpty()) {
        if (defaultArm != null) {
          return null;
        }
        defaultArm = a;
      } else {
        return null;
      }
    }
    if (litArm == null || defaultArm == null) {
      return null;
    }
    return new LitDef(litArm, defaultArm);
  }

  /*
   * Note [Reversed counted bound test]
   * -----------------------------------
   * GHC also spells the counted exit test with the bound first:
   * {@code case <=#(len, idx)} (exit on true, {@code idx >= len}) or
   * {@code case >#(len, idx)} (continue on true, {@code idx < len}). Both
   * are the exact complements of the forward {@code >=#}/{@code <#} forms
   * over {@code (idx, len)}, so {@link #canonBoundOp} folds them onto the
   * canonical forward operator and every downstream layout check
   * ({@link #isStandardLayout}, {@link #boundDirection}) runs unchanged on
   * the canonical spelling. Only the two complementary reversed pairings
   * are admitted: reversed {@code <#} ({@code len < idx}, i.e.
   * {@code idx > len}) and reversed {@code >=#} ({@code len >= idx}, i.e.
   * {@code idx <= len}) are off-by-one bounds that would admit
   * {@code idx == len} (or drop the last element), so they fail closed,
   * as do degenerate tests naming the index on both sides. In the plain
   * head the forward reading wins when the first operand already names a
   * loop {@code Int#} argument (the pre-existing behaviour, preserved
   * bit-for-bit); the reversed reading is tried only when the forward
   * index identification fails, so no previously matched loop changes
   * shape. Reversed operators are only matched, never constructed, and
   * are additionally gated on {@link Primops#supported}.
   */
  private static String canonBoundOp(String op, boolean reversed) {
    if (!reversed) {
      return op.equals(">=#") || op.equals("<#") ? op : null;
    }
    if (op.equals(">#") && Primops.supported(op)) {
      return "<#";
    }
    if (op.equals("<=#") && Primops.supported(op)) {
      return ">=#";
    }
    return null;
  }

  /**
   * True for the standard exit-when-false layout: the body arm runs exactly
   * while the bound test is false ({@code idx < len} for either operator).
   */
  private static boolean isStandardLayout(String op, boolean litIsBody, String litVal) {
    if (op.equals(">=#")) {
      return litIsBody ? litVal.equals("0") : litVal.equals("1");
    }
    return litIsBody ? litVal.equals("1") : litVal.equals("0");
  }

  /** One counted bound test split into its continuing and exiting sides. */
  private record TestSplit(
      Expr bodyArm, Expr exitArm, Alt bodyAlt, Alt exitAlt,
      boolean litIsBody, String litVal, Arg boundArg, String op) {}

  /**
   * Split a single counted bound test ({@code >=#}/{@code <#} over
   * {@code idxKey}) into its body and exit sides, requiring the standard
   * layout. The body side is the one containing loop progress (a self-call,
   * else a nested store join for fills). Fails closed on any other shape.
   */
  private static TestSplit splitCountedTest(String loopKey, CaseE t, String idxKey) {
    TestSplit s = splitCountedTestRaw(loopKey, t, idxKey);
    if (s == null) {
      return null;
    }
    // Standard layout only: the body runs exactly while idx < len, i.e. on
    // the test-false side for {@code >=#} and the test-true side for
    // {@code <#} (see isStandardLayout).
    if (!isStandardLayout(s.op(), s.litIsBody(), s.litVal())) {
      return null;
    }
    return s;
  }

  /**
   * Split a single counted bound test into sides without enforcing a bound
   * direction: the affine double-bound path classifies upper vs lower
   * afterwards (see boundDirection).
   */
  private static TestSplit splitCountedTestRaw(String loopKey, CaseE t, String idxKey) {
    if (!(t.scrut() instanceof OpE test)) {
      return null;
    }
    String rawOp = test.op().name();
    if (test.args().size() != 2 || !test.resultReps().equals(INT)) {
      return null;
    }
    if (!t.altType().t().equals("prim")) {
      return null;
    }
    // See Note [Reversed counted bound test]: exactly one operand names
    // the index; a reversed test carries the bound first and only the
    // complementary operators (># / <=#) canonicalize.
    boolean leftIdx = test.args().get(0) instanceof VarArg lv
        && lv.id().key().equals(idxKey);
    boolean rightIdx = test.args().get(1) instanceof VarArg rv
        && rv.id().key().equals(idxKey);
    if (leftIdx == rightIdx) {
      return null;
    }
    String op = canonBoundOp(rawOp, rightIdx);
    if (op == null) {
      return null;
    }
    Arg boundArg = test.args().get(rightIdx ? 0 : 1);
    LitDef arms = splitLitDefault(t);
    if (arms == null) {
      return null;
    }
    boolean litHasSelf = containsApp(arms.litArm().rhs(), loopKey);
    boolean defaultHasSelf = containsApp(arms.defaultArm().rhs(), loopKey);
    Expr bodyArm;
    Expr exitArm;
    if (litHasSelf != defaultHasSelf) {
      bodyArm = litHasSelf ? arms.litArm().rhs() : arms.defaultArm().rhs();
      exitArm = litHasSelf ? arms.defaultArm().rhs() : arms.litArm().rhs();
      if (containsApp(exitArm, loopKey)) {
        return null;
      }
    } else if (!litHasSelf) {
      // No direct self-call in either arm: a fill candidate discovers its
      // nested store join below; anything else is not a counted loop.
      String jInLit = findStoreJoin(arms.litArm().rhs(), loopKey);
      String jInDefault = findStoreJoin(arms.defaultArm().rhs(), loopKey);
      if (jInLit == null && jInDefault == null) {
        return null;
      }
      if (jInLit != null && jInDefault != null) {
        return null;
      }
      bodyArm = jInLit != null ? arms.litArm().rhs() : arms.defaultArm().rhs();
      exitArm = jInLit != null ? arms.defaultArm().rhs() : arms.litArm().rhs();
    } else {
      return null;
    }
    boolean litIsBody = bodyArm == arms.litArm().rhs();
    String litVal = arms.litArm().lit().value();
    Alt bodyAlt = litIsBody ? arms.litArm() : arms.defaultArm();
    Alt exitAlt = litIsBody ? arms.defaultArm() : arms.litArm();
    return new TestSplit(bodyArm, exitArm, bodyAlt, exitAlt,
        litIsBody, litVal, boundArg, op);
  }

  /**
   * Parse the counted-loop head: a prim-int exit test over an {@code Int#}
   * loop argument with the standard exit-when-{@code i >= len} layout, and
   * a body arm containing loop progress (a self-call for reductions, a
   * nested-join call for fills). An offset-addition prelude takes the
   * affine double-bound path (see Note [Affine counted index]).
   */
  private static Head parseHead(Ctx c, Binder loopBinder, Closure loop) {
    String loopKey = loopBinder.id().key();
    if (!(loop.body() instanceof CaseE exit)) {
      return null;
    }
    // See Note [Affine counted index]: an offset-addition prelude takes the
    // affine double-bound path; anything else takes the plain path below.
    if (exit.scrut() instanceof OpE pre && pre.op().name().equals("+#")) {
      return parseAffineHead(c, loopBinder, loop, exit);
    }
    if (!(exit.scrut() instanceof OpE test)) {
      return null;
    }
    String rawOp = test.op().name();
    if (test.args().size() != 2 || !test.resultReps().equals(INT)) {
      return null;
    }
    if (!exit.altType().t().equals("prim")) {
      return null;
    }
    // See Note [Reversed counted bound test]: the forward reading (first
    // operand is the loop Int# index) wins exactly as before; only when it
    // fails do we try the reversed reading (index second, bound first).
    List<Binder> args = loop.args();
    String idxKey = null;
    int idxPos = -1;
    Arg lenArg = null;
    boolean reversed = false;
    if (test.args().get(0) instanceof VarArg fwd) {
      for (int i = 0; i < args.size(); i++) {
        if (args.get(i).id().key().equals(fwd.id().key())) {
          if (!args.get(i).reps().equals(INT)) {
            return null;
          }
          idxPos = i;
          idxKey = fwd.id().key();
        }
      }
      if (idxPos >= 0) {
        lenArg = test.args().get(1);
      }
    }
    if (idxPos < 0 && test.args().get(1) instanceof VarArg rev) {
      for (int i = 0; i < args.size(); i++) {
        if (args.get(i).id().key().equals(rev.id().key())) {
          if (!args.get(i).reps().equals(INT)) {
            return null;
          }
          idxPos = i;
          idxKey = rev.id().key();
        }
      }
      if (idxPos >= 0) {
        reversed = true;
        lenArg = test.args().get(0);
      }
    }
    if (idxPos < 0 || idxKey == null || lenArg == null) {
      return null;
    }
    String op = canonBoundOp(rawOp, reversed);
    if (op == null) {
      return null;
    }
    String lenKey = lenArg instanceof VarArg lv ? lv.id().key() : null;
    LitDef arms = splitLitDefault(exit);
    if (arms == null) {
      return null;
    }
    Alt litArm = arms.litArm();
    Alt defaultArm = arms.defaultArm();
    boolean litHasSelf = containsApp(litArm.rhs(), loopKey);
    boolean defaultHasSelf = containsApp(defaultArm.rhs(), loopKey);
    Expr bodyArm;
    Expr exitArm;
    if (litHasSelf != defaultHasSelf) {
      bodyArm = litHasSelf ? litArm.rhs() : defaultArm.rhs();
      exitArm = litHasSelf ? defaultArm.rhs() : litArm.rhs();
      if (containsApp(exitArm, loopKey)) {
        return null;
      }
    } else if (!litHasSelf) {
      // No direct self-call in either arm: a fill candidate discovers its
      // nested store join below; anything else is not a counted loop.
      String jInLit = findStoreJoin(litArm.rhs(), loopKey);
      String jInDefault = findStoreJoin(defaultArm.rhs(), loopKey);
      if (jInLit == null && jInDefault == null) {
        return null;
      }
      if (jInLit != null && jInDefault != null) {
        return null;
      }
      bodyArm = jInLit != null ? litArm.rhs() : defaultArm.rhs();
      exitArm = jInLit != null ? defaultArm.rhs() : litArm.rhs();
    } else {
      return null;
    }
    // Standard layout only: the body runs exactly while idx < len.
    boolean litIsBody = bodyArm == litArm.rhs();
    String litVal = litArm.lit().value();
    if (!isStandardLayout(op, litIsBody, litVal)) {
      return null;
    }
    Alt bodyAlt = litIsBody ? litArm : defaultArm;
    Alt exitAlt = litIsBody ? defaultArm : litArm;
    // Peel loop-invariant single-constructor unboxing cases at the top of the
    // body arm (e.g. `case src of { Ptr addr -> case seed of { I# y -> ... } }`)
    // so `addr` and `y` unbox once on entry to the fast/scalar body arm while
    // remaining unforced when idx >= len. The peel is outlined cold behind
    // its shape precheck (see Note [Counted-array hot-path allocation]); the
    // empty-prefix case shares immutable empties instead of copying.
    List<CaseE> peeledUnboxes = List.of();
    Set<String> peeledKeys = Set.of();
    if (isPeelCandidate(bodyArm)) {
      Peel peel = coldPeelLoopUnboxes(c, loop, args, loopKey,
          exit.binder().id().key(), null, null, bodyArm);
      bodyArm = peel.bodyArm();
      peeledUnboxes = peel.unboxes();
      peeledKeys = peel.keys();
    }
    Set<String> loopBinders = new HashSet<>();
    loopBinders.add(loopKey);
    for (Binder a : args) {
      loopBinders.add(a.id().key());
    }
    loopBinders.add(exit.binder().id().key());
    collectBoundKeys(exitArm, loopBinders);
    collectBoundKeys(bodyArm, loopBinders);
    if (lenKey != null && loopBinders.contains(lenKey)
        && !lenKey.equals(idxKey)) {
      // Bound shadowed or loop-carried: the dispatch could not see it.
      boolean isArg = false;
      for (Binder a : args) {
        if (a.id().key().equals(lenKey)) {
          isArg = true;
        }
      }
      if (isArg || boundBelowHead(loop.body(), lenKey)) {
        return null;
      }
    }
    return new Head(loopKey, idxPos, idxKey, lenArg, lenKey,
        exit.binder().id().key(), bodyArm, exitArm, bodyAlt, exitAlt,
        loopBinders, List.copyOf(peeledUnboxes), Set.copyOf(peeledKeys), args,
        false, idxKey, null, null, null, null, null);
  }

  /**
   * Parse the affine counted-loop head (see Note [Affine counted index]):
   * an offset-addition prelude {@code case +#(base, raw) of d} followed by
   * two nested single-bound tests on {@code d} proving {@code 0 <= d < len}
   * (either nesting order, either operator polarity with the standard
   * exit-when-false layout). Fails closed on any non-affine shape.
   */
  private static Head parseAffineHead(Ctx c, Binder loopBinder, Closure loop,
      CaseE pre) {
    String loopKey = loopBinder.id().key();
    OpE plus = (OpE) pre.scrut();
    if (plus.args().size() != 2 || !plus.resultReps().equals(INT)) {
      return null;
    }
    if (!pre.altType().t().equals("prim") || pre.alts().size() != 1) {
      return null;
    }
    Alt preAlt = pre.alts().get(0);
    if (!preAlt.c().equals("default") || !preAlt.binders().isEmpty()) {
      return null;
    }
    if (!pre.binder().reps().equals(INT)) {
      return null;
    }
    String derivedKey = pre.binder().id().key();
    List<Binder> args = loop.args();
    // Exactly one prelude operand is the loop Int# counter (the raw index);
    // the other is the loop-invariant base (a variable or int literal).
    int rawPos = -1;
    String rawKey = null;
    Arg baseArg = null;
    String baseKey = null;
    for (int s = 0; s < 2; s++) {
      Arg a = plus.args().get(s);
      if (a instanceof VarArg v) {
        for (int i = 0; i < args.size(); i++) {
          if (args.get(i).id().key().equals(v.id().key())) {
            if (!args.get(i).reps().equals(INT)) {
              return null;
            }
            if (rawPos >= 0) {
              // Doubly-varying prelude (stride 2): not stride 1.
              return null;
            }
            rawPos = i;
            rawKey = v.id().key();
          }
        }
      }
    }
    if (rawPos < 0) {
      return null;
    }
    for (int s = 0; s < 2; s++) {
      Arg a = plus.args().get(s);
      if (a instanceof VarArg v && v.id().key().equals(rawKey)) {
        continue;
      }
      if (baseArg != null) {
        return null;
      }
      baseArg = a;
    }
    if (baseArg == null) {
      return null;
    }
    if (baseArg instanceof VarArg bv) {
      baseKey = bv.id().key();
      if (baseKey.equals(rawKey) || baseKey.equals(derivedKey)) {
        return null;
      }
      if (isLoopArgKey(args, baseKey)) {
        // A second loop argument as base varies per iteration.
        return null;
      }
    } else if (baseArg instanceof LitArg l) {
      if (!"number".equals(l.lit().kind()) || !"int".equals(l.lit().type())) {
        return null;
      }
    } else {
      return null;
    }
    if (derivedKey.equals(rawKey)) {
      return null;
    }
    for (Binder a : args) {
      if (a.id().key().equals(derivedKey)) {
        return null;
      }
    }
    // Outer bound test: one side continues into the inner test.
    if (!(preAlt.rhs() instanceof CaseE outer)) {
      return null;
    }
    if (outerOpName(outer) == null) {
      return null;
    }
    TestSplit oSplit = splitCountedTestRaw(loopKey, outer, derivedKey);
    if (oSplit == null) {
      return null;
    }
    if (!(oSplit.bodyArm() instanceof CaseE inner)) {
      // The continuing side must be the inner bound test itself.
      return null;
    }
    if (outerOpName(inner) == null) {
      return null;
    }
    TestSplit iSplit = splitCountedTestRaw(loopKey, inner, derivedKey);
    if (iSplit == null) {
      return null;
    }
    // One test proves the lower bound (d >= 0, literal 0 only), the other
    // the upper bound (d < len, invariant bound). Either nesting order.
    int outerDir = boundDirection(oSplit);
    int innerDir = boundDirection(iSplit);
    if (outerDir == 0 || innerDir == 0 || outerDir == innerDir) {
      return null;
    }
    TestSplit upper = outerDir == 1 ? oSplit : iSplit;
    Arg lenArg = upper.boundArg();
    String lenKey = lenArg instanceof VarArg lv ? lv.id().key() : null;
    Expr bodyArm = iSplit.bodyArm();
    Expr exitArm = oSplit.exitArm();
    Expr exitArm2 = iSplit.exitArm();
    Alt bodyAlt = iSplit.bodyAlt();
    Alt exitAlt = iSplit.exitAlt();
    List<CaseE> spine = List.of(pre, outer, inner);
    String exitBinderKey = outer.binder().id().key();
    String exitBinderKey2 = inner.binder().id().key();
    // Freshness: the head binders must not collide with the raw counter,
    // the base, or the length.
    if (derivedKey.equals(lenKey) || rawKey.equals(lenKey)
        || (baseKey != null && baseKey.equals(lenKey))) {
      return null;
    }
    if (exitBinderKey.equals(rawKey) || exitBinderKey.equals(derivedKey)
        || exitBinderKey2.equals(rawKey) || exitBinderKey2.equals(derivedKey)
        || exitBinderKey.equals(exitBinderKey2)) {
      return null;
    }
    if (baseKey != null && (baseKey.equals(exitBinderKey)
        || baseKey.equals(exitBinderKey2))) {
      return null;
    }
    // Peel loop-invariant unboxing cases exactly as the plain path does
    // (outlined cold behind the shape precheck; see Note [Counted-array
    // hot-path allocation]).
    List<CaseE> peeledUnboxes = List.of();
    Set<String> peeledKeys = Set.of();
    if (isPeelCandidate(bodyArm)) {
      Peel peel = coldPeelLoopUnboxes(c, loop, args, loopKey, exitBinderKey,
          exitBinderKey2, derivedKey, bodyArm);
      bodyArm = peel.bodyArm();
      peeledUnboxes = peel.unboxes();
      peeledKeys = peel.keys();
    }
    Set<String> loopBinders = new HashSet<>();
    loopBinders.add(loopKey);
    for (Binder a : args) {
      loopBinders.add(a.id().key());
    }
    loopBinders.add(exitBinderKey);
    loopBinders.add(exitBinderKey2);
    loopBinders.add(derivedKey);
    collectBoundKeys(exitArm, loopBinders);
    collectBoundKeys(exitArm2, loopBinders);
    collectBoundKeys(bodyArm, loopBinders);
    // The raw counter must not be rebound below the head (the matchers and
    // the dispatch read the head-bound value), and the derived index is
    // bound exactly once, by the prelude itself. One fused walk counts
    // both keys (see Note [B3 Opt Pass Throughput]).
    int[] bindCounts = countBinds2(loop.body(), rawKey, derivedKey);
    if (bindCounts[0] != 0 || bindCounts[1] != 1) {
      return null;
    }
    if (lenKey != null && !lenKey.equals(derivedKey)) {
      if (isLoopArgKey(args, lenKey) || boundBelowHead(loop.body(), lenKey)) {
        return null;
      }
    } else if (lenKey != null) {
      return null;
    }
    if (baseKey != null) {
      if (isLoopArgKey(args, baseKey) || boundBelowHead(loop.body(), baseKey)) {
        return null;
      }
    }
    return new Head(loopKey, rawPos, derivedKey, lenArg, lenKey,
        exitBinderKey, bodyArm, exitArm, bodyAlt, exitAlt,
        loopBinders, List.copyOf(peeledUnboxes), Set.copyOf(peeledKeys), args,
        true, rawKey, baseKey, baseArg, exitBinderKey2, exitArm2, spine);
  }

  private static boolean isLoopArgKey(List<Binder> args, String key) {
    if (key == null) {
      return false;
    }
    for (Binder a : args) {
      if (a.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static String outerOpName(CaseE t) {
    // See Note [Reversed counted bound test]: the affine gate only checks
    // non-null; the split itself canonicalizes reversed spellings.
    if (t.scrut() instanceof OpE o
        && (o.op().name().equals(">=#") || o.op().name().equals("<#")
            || o.op().name().equals(">#") || o.op().name().equals("<=#"))) {
      return o.op().name();
    }
    return null;
  }

  /**
   * Bound direction of a split test: {@code +1} for an upper bound
   * ({@code d < B}, body continues exactly there), {@code -1} for a lower
   * bound ({@code d >= 0} against the literal {@code 0}), {@code 0} for any
   * degenerate or non-dominating layout. The arm carrying the literal
   * determines the taken scrutinee value on each side (a {@code default}
   * arm is taken exactly when the scrutinee differs from the literal), so
   * the check is semantic rather than layout-positional: an upper bound
   * continues on the test-false side for {@code >=#} and the test-true
   * side for {@code <#}; a lower bound is the exact complement.
   */
  private static int boundDirection(TestSplit s) {
    int lit = Integer.parseInt(s.litVal());
    int sb = s.litIsBody() ? lit : 1 - lit;
    boolean upperShape = s.op().equals(">=#") ? sb == 0 : sb == 1;
    if (!(s.boundArg() instanceof LitArg l) || !isIntLit(l, "0")) {
      return upperShape ? 1 : 0;
    }
    return upperShape ? 0 : -1;
  }

  /** True when {@code e} contains an application of {@code fun} anywhere. */
  private static boolean containsApp(Expr e, String fun) {
    if (e instanceof App a) {
      return a.fun().key().equals(fun);
    }
    if (e instanceof CaseE c) {
      if (containsApp(c.scrut(), fun)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsApp(a.rhs(), fun)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && containsApp(cl.body(), fun)) {
          return true;
        }
      }
      return containsApp(l.body(), fun);
    }
    if (e instanceof TickE t) {
      return containsApp(t.body(), fun);
    }
    return false;
  }

  /**
   * Find a nested non-recursive single-argument join whose body tail-calls
   * the loop (the fill store join). Returns its key, or null.
   */
  private static String findStoreJoin(Expr e, String loopKey) {
    String found = null;
    List<LetE> groups = new ArrayList<>();
    collectLets(e, groups);
    for (LetE l : groups) {
      if (l.rec()) {
        continue;
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.args().size() == 1
            && containsApp(cl.body(), loopKey)) {
          if (found != null && !found.equals(b.binder().id().key())) {
            return null;
          }
          found = b.binder().id().key();
        }
      }
    }
    return found;
  }

  private static void collectLets(Expr e, List<LetE> out) {
    if (e instanceof CaseE c) {
      collectLets(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectLets(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      out.add(l);
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectLets(cl.body(), out);
        }
      }
      collectLets(l.body(), out);
    } else if (e instanceof TickE t) {
      collectLets(t.body(), out);
    }
  }

  /** Every key bound anywhere inside {@code e} (case/alt/let/closure args). */
  private static void collectBoundKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectBoundKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectBoundKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            out.add(a.id().key());
          }
          collectBoundKeys(cl.body(), out);
        }
      }
      collectBoundKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      collectBoundKeys(t.body(), out);
    }
  }

  /**
   * True when {@code key} is (re)bound below the loop head exit test. One
   * scratch set is reused across alternatives (see Note [B3 Opt Pass
   * Throughput]).
   */
  private static boolean boundBelowHead(Expr body, String key) {
    if (!(body instanceof CaseE exit)) {
      return true;
    }
    Set<String> bound = new HashSet<>();
    for (Alt a : exit.alts()) {
      bound.clear();
      collectBoundKeys(a.rhs(), bound);
      if (bound.contains(key)) {
        return true;
      }
    }
    return false;
  }

  // ------------------------------------------------------------ reduce

  // B2: the 8-byte unaligned AsInt readers (indexWord8ArrayAsInt# and
  // friends read a full Int64 lane) are refused here: this pass rewrites a
  // single-byte counted loop, and an 8-byte lane read is never that shape.
  private static final Set<String> R_LOAD_OPS =
      Set.of("indexWord8Array#", "readWord8Array#", "readWord8OffAddr#");
  private static final Set<String> R_ZEXT_OPS =
      Set.of("word8ToWord#", "word2Int#", "int2Word#");
  private static final Set<String> R_FOLD_OPS = Set.of("+#", "plusWord#");
  // W34Q bitwise-gather folds: or#/xor# over Word# only, and only when the
  // folded operand is an uncheckedShiftL# of the loaded byte by *# idx 8
  // (either operand order). Checked/64-bit shift towers and masked lanes
  // fail closed: their overflow guards break the linear case chain.
  // W292 widening: and# joins or#/xor# (see Note [Gather fold widening]),
  // and a shifted plusWord# operand is classified as a gather in the sum
  // branch below, whose word loop then folds the loaded word directly.
  private static final Set<String> G_FOLD_OPS = Set.of("or#", "xor#", "and#");
  private static final Set<String> G_SHIFT_OPS = Set.of("uncheckedShiftL#");
  private static final Set<String> G_SCALE_OPS = Set.of("*#");
  // See Note [Gather amount shift form]: the lane amount may also be
  // spelled uncheckedIShiftL# idx 3 (idx * 8 as a shift); the value-side
  // shift stays restricted to uncheckedShiftL# over the loaded byte.
  private static final Set<String> G_AMOUNT_SHIFT_OPS = Set.of("uncheckedIShiftL#");

  /*
   * Note [Gather amount shift form]
   * -------------------------------
   * A gather lane amount is a pure function of the counted index:
   * {@code idx *# 8} (either operand order) or, equivalently in wrapping
   * {@code Int#} arithmetic, {@code uncheckedIShiftL# idx 3}. Both forms
   * denote the same bit pattern for every index, including overflow, so
   * the word loop's lane correspondence is unchanged. The amount side
   * only is widened: the value side must remain an
   * {@code uncheckedShiftL#} of the zero-extended byte, because an
   * {@code Int#} shift there would compute a signed lane the
   * {@code or#}/{@code xor#} word fold does not reproduce. Any other
   * amount definition (a different literal, a non-index operand, a
   * checked shift) still fails closed.
   *
   * <p>Note [Gather fold widening]
   * --------------------------------
   * The gather word loop folds the loaded 64-bit word directly with the
   * scalar fold operator, so admission is limited to operators whose
   * per-lane action commutes with packing eight lane-shifted bytes into
   * one word. Within one word block the scalar iterations shift their
   * bytes into lanes {@code 8*0 .. 8*7} (the backend masks shift amounts
   * modulo 64, so block-relative lanes are exact for every absolute
   * index, including wrapped shifts past bit 63). For the bitwise
   * operators {@code or#}/{@code xor#}/{@code and#} each bit belongs to
   * exactly one lane, hence folding the packed word once is bit-identical
   * to folding the eight shifted bytes in sequence. For {@code plusWord#}
   * the eight shifted bytes occupy disjoint bit ranges, so their sum is
   * exactly the packed word value and addition modulo 2^64 is
   * associative: {@code acc + b0 + (b1<<8) + ...} equals
   * {@code acc + W} for every accumulator and every byte block, with no
   * cross-lane carry because the addends never overlap. All four
   * operators are total wrapping operations: no traps, no partiality,
   * and no overflow guard whose reordering could become observable.
   * {@code minusWord#} and {@code timesWord#} stay excluded even though
   * repeated subtraction is arithmetically associative modulo 2^64,
   * because admitting four more spellings for a shape GHC's little-endian
   * word assembly does not emit would widen the trusted surface without
   * a corresponding corpus shape; division, remainder, and shifts as
   * the fold itself remain excluded outright (trapping or
   * lane-reordering). A shifted {@code plusWord#} is recognised in the
   * sum branch by the same {@link #resolvesGather} proof the bitwise
   * gathers use, never by operand shape alone, and the
   * loop-carried accumulator side must still resolve from outside the
   * chain, so an aliased accumulator (a chain binder shadowing the
   * threaded value) fails closed exactly as before. The reconstructed
   * operator is the matched one, gated on
   * {@link Primops#supported} by the shared lane probe
   * ({@code and#} and {@code plusWord#} are both probed there).
   */

  /**
   * Wave 34Q fast-path kill switch: {@code -Dghcjvm.w34q.disable=true}
   * skips the bitwise-gather fold rule so the disabled pipeline is exactly
   * the pre-W34Q behavior for A/B comparison.
   */
  private static boolean w34qDisabled() {
    return "true".equalsIgnoreCase(System.getProperty("ghcjvm.w34q.disable", "false"));
  }

  /** A fully validated scalar byte-reduction loop ready to vectorize. */
  private record RMatch(
      boolean addr,
      String bufKey,
      Arg bufArg,
      Arg stateArg,
      boolean plusAddr,
      String plusBaseKey,
      Arg baseArg,
      String loadBinderKey,
      // Scalar multi-read shape to mirror (null for pure loads).
      Ident tupleCon,
      AltType multiAlt,
      AltType loadPrimAlt,
      List<Rep> loadCaseReps,
      String foldOp,
      String operandKey,
      String foldBinderKey,
      List<Rep> accReps,
      String stepBinderKey,
      int accPos,
      Set<String> chainBinders,
      boolean gather,
      // Void-state keep-alive touch after the load (see Note [Touch
      // keep-alive in counted loops]); all null when the chain has none.
      String touchBufKey,
      Arg touchBufArg,
      AltType touchAltType,
      Ident touchCon) {}

  private record Def(String op, List<Arg> args) {}

  private static Expr tryReduce(Ctx c, LetE l, Bind b, Closure loop, Head h) {
    RMatch m = matchReduceBody(h);
    if (m == null) {
      return null;
    }
    Set<String> chain = m.chainBinders();
    if (chain.contains(m.plusBaseKey())) {
      return null;
    }
    if (m.plusAddr()) {
      // The buffer pointer is derived in-body as plusAddr#(base, idx), so
      // only the base carries loop invariance: it must be neither a loop
      // argument nor chain-bound, and resolvable from outside.
      if (isLoopArg(h, m.plusBaseKey())
          || h.loopBinders().contains(m.plusBaseKey())) {
        return null;
      }
      if (!resolvable(c, loop, h, m.plusBaseKey())) {
        return null;
      }
    } else {
      if (m.bufKey().equals(h.idxKey())) {
        return null;
      }
      if (isLoopArg(h, m.bufKey())) {
        return null;
      }
      if (chain.contains(m.bufKey())) {
        return null;
      }
      if (!resolvable(c, loop, h, m.bufKey())) {
        return null;
      }
    }
    if (h.lenKey() != null && !h.lenKey().equals(h.idxKey())) {
      if (isLoopArg(h, h.lenKey()) || chain.contains(h.lenKey())) {
        return null;
      }
      if (!resolvable(c, loop, h, h.lenKey())) {
        return null;
      }
    }
    if (h.affine() && h.baseKey() != null) {
      // See Note [Affine counted index] (stride 1): the prelude base is
      // loop-invariant by the same bar as the buffer and the length.
      if (isLoopArg(h, h.baseKey()) || chain.contains(h.baseKey())
          || h.baseKey().equals(h.lenKey())) {
        return null;
      }
      if (!resolvable(c, loop, h, h.baseKey())) {
        return null;
      }
    }
    if (m.touchBufKey() != null) {
      // See Note [Touch keep-alive in counted loops]: the touched buffer
      // is loop-invariant by the same bar as the load buffer.
      if (isLoopArg(h, m.touchBufKey()) || chain.contains(m.touchBufKey())) {
        return null;
      }
      if (!resolvable(c, loop, h, m.touchBufKey())) {
        return null;
      }
    }
    Expr out = buildReduce(c, l, b, loop, h, m);
    if (out == null) {
      return null;
    }
    c.ctx.recordRewrite(NAME, m.gather() ? "gather" : "reduce");
    return out;
  }

  private static boolean isLoopArg(Head h, String key) {
    if (key == null) {
      return false;
    }
    for (Binder a : h.args()) {
      if (a.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static boolean resolvable(Ctx c, Closure loop, Head h, String key) {
    if (c.topKeys.contains(key) || c.extKeys.contains(key)
        || h.peeledKeys().contains(key)) {
      return true;
    }
    for (Ident f : loop.free()) {
      if (f.key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Match a linear single-arm case chain ending in a tail self-call:
   * exactly one byte load, zero-extension to the fold operand, one
   * associative fold into a loop-carried accumulator, and one
   * {@code +# idx 1} step.
   */
  private static RMatch matchReduceBody(Head h) {
    if (h.exitBinderKey().equals(h.idxKey())) {
      return null;
    }
    Set<String> shadow = new HashSet<>();
    shadow.add(h.exitBinderKey());
    if (h.affine()) {
      // See Note [Affine counted index]: the inner bound binder is a second
      // above-chain name with the same collision guard.
      shadow.add(h.exitBinderKey2());
    }
    Map<String, Def> defs = new HashMap<>();
    Map<String, Def> gdefs = new HashMap<>();
    Map<String, String> plusBases = new HashMap<>();
    Map<String, Arg> plusBaseArgs = new HashMap<>();
    String loadOp = null;
    String bufKey = null;
    Arg bufArg = null;
    Arg stateArg = null;
    boolean plusAddr = false;
    String plusBaseKey = null;
    Arg baseArg = null;
    String loadBinderKey = null;
    AltType loadPrimAlt = null;
    List<Rep> loadCaseReps = null;
    Ident tupleCon = null;
    AltType multiAlt = null;
    String foldOp = null;
    String operandKey = null;
    String foldBinderKey = null;
    String foldAccKey = null;
    List<Rep> accReps = null;
    String stepBinderKey = null;
    boolean gather = false;
    String touchBufKey = null;
    Arg touchBufArg = null;
    AltType touchAltType = null;
    Ident touchCon = null;
    Expr e = h.bodyArm();
    while (true) {
      if (e instanceof App tail) {
        if (!tail.fun().key().equals(h.loopKey())) {
          return null;
        }
        if (tail.args().size() != h.args().size()) {
          return null;
        }
        if (loadOp == null || foldOp == null || stepBinderKey == null) {
          return null;
        }
        if (!argKey(tail.args().get(h.idxPos()), stepBinderKey)) {
          return null;
        }
        int accPos = -1;
        for (int p = 0; p < tail.args().size(); p++) {
          if (p != h.idxPos() && argKey(tail.args().get(p), foldBinderKey)) {
            if (accPos >= 0) {
              return null;
            }
            accPos = p;
          }
        }
        if (accPos < 0) {
          return null;
        }
        if (!h.args().get(accPos).reps().equals(accReps)) {
          return null;
        }
        Set<String> chain = new HashSet<>();
        collectBoundKeys(h.bodyArm(), chain);
        for (int p = 0; p < tail.args().size(); p++) {
          if (p == h.idxPos() || p == accPos) {
            continue;
          }
          // B4: every extra accumulator/state argument must be
          // loop-invariant: passed through unchanged. Literals and void#
          // are allowed only for void binders, which carry no runtime
          // lane; anything else (a chain-bound temp, a swapped argument)
          // refuses the site.
          Arg a = tail.args().get(p);
          if (a instanceof VarArg v
              && v.id().key().equals(h.args().get(p).id().key())) {
            continue;
          }
          if ((a instanceof LitArg
              || (a instanceof VarArg vv && "void#".equals(vv.id().name())))
              && isVoidBinder(h.args().get(p))) {
            continue;
          }
          return null;
        }
        if (stepBinderKey.equals(foldBinderKey)) {
          return null;
        }
        if (h.affine()) {
          // See Note [Affine counted index] (feedback integrity): the fold
          // must consume the threaded accumulator itself. A fold over the
          // raw counter, the derived index, or any other loop-varying value
          // reads that value fresh every iteration without feedback, which
          // the word loop (accumulator plus lane aggregate) would drop.
          if (foldAccKey == null
              || !foldAccKey.equals(h.args().get(accPos).id().key())) {
            return null;
          }
        }
        boolean tailOk;
        if (gather) {
          tailOk = resolvesGather(gdefs, defs, operandKey, loadBinderKey, h);
        } else {
          String resolved = resolveZext(defs, operandKey);
          tailOk = resolved != null && resolved.equals(loadBinderKey);
        }
        if (!tailOk) {
          return null;
        }
        boolean addr = loadOp.equals("readWord8OffAddr#");
        return new RMatch(addr, bufKey, bufArg, stateArg, plusAddr,
            plusBaseKey, baseArg, loadBinderKey, tupleCon, multiAlt,
            loadPrimAlt, loadCaseReps, foldOp, operandKey, foldBinderKey,
            accReps, stepBinderKey, accPos, chain, gather,
            touchBufKey, touchBufArg, touchAltType, touchCon);
      }
      if (!(e instanceof CaseE ce)) {
        return null;
      }
      if (ce.alts().size() != 1) {
        return null;
      }
      Alt alt = ce.alts().get(0);
      if (!(ce.scrut() instanceof OpE op)) {
        return null;
      }
      String on = op.op().name();
      String binderKey = ce.binder().id().key();
      if (R_LOAD_OPS.contains(on)) {
        if (loadOp != null) {
          return null;
        }
        LoadParsed lp = parseLoad(op, ce, h, shadow, plusBases, plusBaseArgs);
        if (lp == null) {
          return null;
        }
        loadOp = on;
        bufKey = lp.bufKey;
        bufArg = lp.bufArg;
        stateArg = lp.stateArg;
        plusAddr = lp.plusAddr;
        plusBaseKey = lp.plusBaseKey;
        baseArg = lp.baseArg;
        loadBinderKey = alt.binders().size() == 1
            ? alt.binders().get(0).id().key()
            : binderKey;
        if (lp.multi) {
          if (!alt.c().equals("data") || alt.binders().size() != 1
              || alt.con() == null) {
            return null;
          }
          tupleCon = alt.con();
          multiAlt = ce.altType();
          loadCaseReps = ce.binder().reps();
        } else {
          if (!alt.c().equals("default") || !alt.binders().isEmpty()) {
            return null;
          }
          loadPrimAlt = ce.altType();
          loadCaseReps = ce.binder().reps();
        }
      } else if (R_ZEXT_OPS.contains(on)) {
        defs.put(binderKey, new Def(on, op.args()));
      } else if (G_SHIFT_OPS.contains(on) || G_SCALE_OPS.contains(on)
          || G_AMOUNT_SHIFT_OPS.contains(on)) {
        // W34Q gather-chain definitions, kept in a separate map so the sum
        // path (resolveZext) never observes them. See Note [Gather amount
        // shift form]: amount-shift definitions land here too, and only
        // isGatherScale ever reads them as an amount.
        if (op.args().size() != 2) {
          return null;
        }
        gdefs.put(binderKey, new Def(on, op.args()));
      } else if (on.equals("+#") && stepBinderKey == null
          && isStepShape(op, h, shadow)) {
        // The index step claims +# before the fold branch below: a step
        // has a literal 1 operand while a fold takes two variables.
        if (!ce.binder().reps().equals(INT)) {
          return null;
        }
        stepBinderKey = binderKey;
      } else if (R_FOLD_OPS.contains(on)) {
        if (foldOp != null) {
          return null;
        }
        if (op.args().size() != 2) {
          return null;
        }
        Arg a0 = op.args().get(0);
        Arg a1 = op.args().get(1);
        String operand;
        if (a0 instanceof VarArg v0 && a1 instanceof VarArg v1 && loadBinderKey != null) {
          // Either operand order folds: the load side zero-extends the
          // loaded byte, so it is chain-bound by construction (the load
          // itself or a zext step); the accumulator side must instead come
          // from outside the chain (a loop-carried value). The accumulator
          // is resolved positionally at the tail call.
          boolean o1load = resolvesTo(defs, v1.id().key(), loadBinderKey);
          boolean o0load = resolvesTo(defs, v0.id().key(), loadBinderKey);
          // See Note [Gather fold widening]: a plusWord# whose loaded
          // operand is lane-shifted is a gather, not a byte sum. The
          // shifted proof runs through resolvesGather exactly like the
          // bitwise gathers; an unshifted plusWord# keeps the sum shape.
          boolean o1gather = on.equals("plusWord#")
              && resolvesGather(gdefs, defs, v1.id().key(), loadBinderKey, h);
          boolean o0gather = on.equals("plusWord#")
              && resolvesGather(gdefs, defs, v0.id().key(), loadBinderKey, h);
          if (o1gather != o0gather) {
            String accKey = o1gather ? v0.id().key() : v1.id().key();
            if (shadow.contains(accKey)) {
              return null;
            }
            operand = o1gather ? v1.id().key() : v0.id().key();
            foldAccKey = accKey;
            gather = true;
          } else if (o1load != o0load) {
            String accKey = o1load ? v0.id().key() : v1.id().key();
            if (shadow.contains(accKey)) {
              return null;
            }
            operand = o1load ? v1.id().key() : v0.id().key();
            foldAccKey = accKey;
          } else {
            return null;
          }
        } else {
          return null;
        }
        List<Rep> reps = ce.binder().reps();
        if (on.equals("+#") && !reps.equals(INT)) {
          return null;
        }
        if (on.equals("plusWord#") && !reps.equals(WORD)) {
          return null;
        }
        foldOp = on;
        operandKey = operand;
        foldBinderKey = binderKey;
        accReps = reps;
      } else if (!w34qDisabled() && G_FOLD_OPS.contains(on)) {
        // W34Q bitwise-gather fold: or#/xor#/and# of a shifted load (see
        // Note [Gather fold widening]). Only the
        // first fold op in the chain is considered; anything else bails
        // (fail closed, like the sum path above).
        if (foldOp != null) {
          return null;
        }
        if (op.args().size() != 2) {
          return null;
        }
        Arg a0 = op.args().get(0);
        Arg a1 = op.args().get(1);
        String operand;
        if (a0 instanceof VarArg v0 && a1 instanceof VarArg v1 && loadBinderKey != null) {
          // Exactly one side is the shifted load (shift of the
          // zero-extended byte by *# idx 8); the accumulator side must
          // instead come from outside the chain (a loop-carried value).
          boolean o1load = resolvesGather(gdefs, defs, v1.id().key(), loadBinderKey, h);
          boolean o0load = resolvesGather(gdefs, defs, v0.id().key(), loadBinderKey, h);
          if (o1load != o0load) {
            String accKey = o1load ? v0.id().key() : v1.id().key();
            if (shadow.contains(accKey)) {
              return null;
            }
            operand = o1load ? v1.id().key() : v0.id().key();
            foldAccKey = accKey;
          } else {
            return null;
          }
        } else {
          return null;
        }
        List<Rep> reps = ce.binder().reps();
        if (!reps.equals(WORD)) {
          return null;
        }
        foldOp = on;
        gather = true;
        operandKey = operand;
        foldBinderKey = binderKey;
        accReps = reps;
      } else if (on.equals("plusAddr#")) {
        if (op.args().size() != 2 || !(op.args().get(0) instanceof VarArg vb)
            || !(op.args().get(1) instanceof VarArg vi)) {
          return null;
        }
        if (!vi.id().key().equals(h.idxKey()) || shadow.contains(h.idxKey())) {
          return null;
        }
        if (shadow.contains(vb.id().key())) {
          return null;
        }
        plusBases.put(binderKey, vb.id().key());
        plusBaseArgs.put(binderKey, op.args().get(0));
      } else if (on.equals("touch#")) {
        // See Note [Touch keep-alive in counted loops]: exactly one
        // void-state keep-alive after the load, with an empty-binder
        // single data alternative. Anything else fails closed.
        if (loadOp == null || touchBufKey != null) {
          return null;
        }
        if (!Primops.supported("touch#")) {
          return null;
        }
        if (op.args().size() != 2 || !(op.args().get(0) instanceof VarArg tv)
            || !(op.args().get(1) instanceof VarArg sv)
            || !"void#".equals(sv.id().name())) {
          return null;
        }
        if (!ce.binder().reps().isEmpty() || ce.alts().size() != 1) {
          return null;
        }
        Alt ta = ce.alts().get(0);
        if (!"data".equals(ta.c()) || ta.con() == null
            || !ta.binders().isEmpty()) {
          return null;
        }
        if (shadow.contains(tv.id().key())) {
          return null;
        }
        touchBufKey = tv.id().key();
        touchBufArg = op.args().get(0);
        touchAltType = ce.altType();
        touchCon = ta.con();
      } else {
        return null;
      }
      shadow.add(binderKey);
      for (Binder ab : alt.binders()) {
        shadow.add(ab.id().key());
      }
      e = alt.rhs();
    }
  }

  /**
   * True for the {@code +# idx 1} / {@code +# 1 idx} index step shape. The
   * stepped counter is the raw counter (see Note [Affine counted index]),
   * which is the used index itself for plain loops.
   */
  private static boolean isStepShape(OpE op, Head h, Set<String> shadow) {
    if (op.args().size() != 2) {
      return false;
    }
    String stepKey = h.affine() ? h.rawKey() : h.idxKey();
    Arg a0 = op.args().get(0);
    Arg a1 = op.args().get(1);
    boolean fwd = a0 instanceof VarArg v0 && v0.id().key().equals(stepKey)
        && !shadow.contains(stepKey) && isIntLit(a1, "1");
    boolean bwd = a1 instanceof VarArg v1 && v1.id().key().equals(stepKey)
        && !shadow.contains(stepKey) && isIntLit(a0, "1");
    return fwd || bwd;
  }

  private static boolean resolvesTo(Map<String, Def> defs, String key, String target) {
    String r = resolveZext(defs, key);
    return r != null && r.equals(target);
  }

  /**
   * Follow a fill-narrowing definition chain to its source. Single-operand
   * conversions ({@code int2Word#}, {@code wordToWord8#},
   * {@code word8ToWord#}) continue through their variable operand; masking
   * conjunctions ({@code andI#}, {@code and#}, recorded only with a 255
   * literal) continue through their single variable operand. Anything else
   * ends the chain: provenance is attributed only to an unambiguous
   * join-parameter source, since the word loop rebuilds each lane from the
   * value function and re-masks to 8 bits when packing.
   */
  private static String resolveNarrow(Map<String, Def> defs, String key) {
    Set<String> seen = new HashSet<>();
    String k = key;
    while (defs.containsKey(k)) {
      if (!seen.add(k)) {
        return null;
      }
      Def d = defs.get(k);
      if (!F_NARROW_OPS.contains(d.op())) {
        return null;
      }
      String next = null;
      for (Arg a : d.args()) {
        if (a instanceof VarArg v) {
          if (next != null) {
            return null;
          }
          next = v.id().key();
        } else if (!(a instanceof LitArg)) {
          return null;
        }
      }
      if (next == null) {
        return null;
      }
      k = next;
    }
    return k;
  }

  private static boolean resolvesNarrowTo(Map<String, Def> defs, String key,
      String target) {
    String r = resolveNarrow(defs, key);
    return r != null && r.equals(target);
  }

  /** Follow a zero-extension-only definition chain to its source. */
  private static String resolveZext(Map<String, Def> defs, String key) {
    Set<String> seen = new HashSet<>();
    String k = key;
    while (defs.containsKey(k)) {
      if (!seen.add(k)) {
        return null;
      }
      Def d = defs.get(k);
      if (!R_ZEXT_OPS.contains(d.op())) {
        return null;
      }
      if (d.args().size() != 1 || !(d.args().get(0) instanceof VarArg v)) {
        return null;
      }
      k = v.id().key();
    }
    return k;
  }

  /**
   * W34Q: true when {@code key} is a gather-shifted load, i.e. an
   * {@code uncheckedShiftL#} definition whose value side zero-extends to
   * {@code loadKey} and whose amount side is {@code *# idx 8} (either
   * operand order). Both operands must be variables; any other shape fails
   * closed.
   */
  private static boolean resolvesGather(Map<String, Def> gdefs,
      Map<String, Def> defs, String key, String loadKey, Head h) {
    Def d = gdefs.get(key);
    if (d == null || !G_SHIFT_OPS.contains(d.op()) || d.args().size() != 2) {
      return false;
    }
    if (!(d.args().get(0) instanceof VarArg v0)
        || !(d.args().get(1) instanceof VarArg v1)) {
      return false;
    }
    boolean o0val = loadKey.equals(resolveZext(defs, v0.id().key()));
    boolean o1val = loadKey.equals(resolveZext(defs, v1.id().key()));
    if (o0val == o1val) {
      return false;
    }
    String amtKey = o0val ? v1.id().key() : v0.id().key();
    return isGatherScale(gdefs, amtKey, h);
  }

  /**
   * W34Q: true when {@code key} is a gather amount definition.
   * See Note [Gather amount shift form]: {@code *# idx 8} in either
   * operand order, or {@code uncheckedIShiftL# idx 3} in either order.
   * The shift-by-3 amount is recognised only here, never as the
   * value-side shift (which {@link #resolvesGather} restricts to
   * {@link #G_SHIFT_OPS}), so an {@code Int#} value shift still fails
   * closed.
   */
  private static boolean isGatherScale(Map<String, Def> gdefs, String key, Head h) {
    Def d = gdefs.get(key);
    if (d == null || d.args().size() != 2) {
      return false;
    }
    Arg a0 = d.args().get(0);
    Arg a1 = d.args().get(1);
    if (G_SCALE_OPS.contains(d.op())) {
      boolean fwd = a0 instanceof VarArg v0 && v0.id().key().equals(h.idxKey())
          && isIntLit(a1, "8");
      boolean bwd = a1 instanceof VarArg v1 && v1.id().key().equals(h.idxKey())
          && isIntLit(a0, "8");
      return fwd || bwd;
    }
    if (G_AMOUNT_SHIFT_OPS.contains(d.op())) {
      boolean fwd = a0 instanceof VarArg v0 && v0.id().key().equals(h.idxKey())
          && isIntLit(a1, "3");
      boolean bwd = a1 instanceof VarArg v1 && v1.id().key().equals(h.idxKey())
          && isIntLit(a0, "3");
      return fwd || bwd;
    }
    return false;
  }

  private record LoadParsed(String bufKey, Arg bufArg, Arg stateArg,
      boolean plusAddr, String plusBaseKey, Arg baseArg, boolean multi) {}

  // ------------------------------------------------------------ reduce build

  private static Expr buildReduce(Ctx c, LetE l, Bind b, Closure loop,
      Head h, RMatch m) {
    Ident wId = c.mint("W");
    Binder wBinder = new Binder(wId, List.of(Rep.LIFTED), false);
    Binder kA = new Binder(c.mint("k"), INT, false);
    Binder accA = new Binder(c.mint("acc"), m.accReps(), false);
    Binder wcA = new Binder(c.mint("wc"), INT, false);
    // See Note [Affine counted index]: the word loop threads the raw counter
    // alongside the word index; at exit the threaded raw value is exactly
    // the scalar resumption point (raw0 + 8*(wc-k0)).
    Binder r0A = h.affine() ? new Binder(c.mint("r"), INT, false) : null;
    List<Binder> trailA = new ArrayList<>();
    for (int p = 0; p < h.args().size(); p++) {
      if (p != h.idxPos() && p != m.accPos() && !isVoidBinder(h.args().get(p))) {
        trailA.add(new Binder(c.mint("t"), h.args().get(p).reps(), false));
      }
    }
    VarArg idxV = var(h.args().get(h.idxPos()).id());
    VarArg accV = var(h.args().get(m.accPos()).id());
    // Word-loop body.
    Expr wordBody = buildReduceWord(c, b.binder().id(), h, m, wId, kA, accA,
        wcA, r0A, trailA);
    if (wordBody == null) {
      return null;
    }
    List<Binder> wArgs = new ArrayList<>();
    wArgs.add(kA);
    wArgs.add(accA);
    wArgs.add(wcA);
    if (r0A != null) {
      wArgs.add(r0A);
    }
    wArgs.addAll(trailA);
    Set<String> group = Set.of(wId.key());
    List<Ident> wFree = computeFree(c, loop, h, group, wArgs, wordBody);
    if (wFree == null) {
      return null;
    }
    // A true let-no-escape join ("jumped-to"): LambdaLift leaves it in
    // place and Admission admits its tail jumps with zero refusals.
    Closure wCl = new Closure("jumped-to", loop.ccs(), wFree, List.copyOf(wArgs),
        wordBody, loop.typeReps(), loop.deadEnd());
    // Dispatch call: W(k0, acc, wc, [r0,] trailing...). Trailing values are
    // the original loop arguments (bound by the enclosing loop closure), not
    // W's fresh parameters.
    Binder k0B = new Binder(c.mint("k0"), INT, false);
    Binder wcB = new Binder(c.mint("wc"), INT, false);
    List<Arg> entryArgs = new ArrayList<>();
    entryArgs.add(var(k0B.id()));
    entryArgs.add(accV);
    entryArgs.add(var(wcB.id()));
    if (r0A != null) {
      entryArgs.add(idxV);
    }
    for (int p = 0; p < h.args().size(); p++) {
      if (p != h.idxPos() && p != m.accPos() && !isVoidBinder(h.args().get(p))) {
        entryArgs.add(var(h.args().get(p).id()));
      }
    }
    Expr fast = new App(wId, List.copyOf(entryArgs));
    fast = primCase(wcB, Rep.INT,
        op("uncheckedIShiftRA#", List.of(h.lenArg(), new LitArg(intLit("3"))), INT),
        fast);
    VarArg countV = idxV;
    if (h.affine()) {
      // Dispatch on the head-bound derived index itself (see Note [Affine
      // counted index]): the wrapper nests the dispatch under the prelude,
      // so the prelude binder is in scope with the exact head value,
      // including any wrap.
      countV = new VarArg(h.headSpine().get(0).binder().id());
      fast = primCase(k0B, Rep.INT,
          op("uncheckedIShiftRA#", List.of(countV, new LitArg(intLit("3"))),
              INT),
          fast);
    } else {
      fast = primCase(k0B, Rep.INT,
          op("uncheckedIShiftRA#", List.of(idxV, new LitArg(intLit("3"))), INT),
          fast);
    }
    Expr dispatch = buildDispatch(c, h, countV, fast);
    if (h.affine()) {
      return wrapAffineLoop(c, l, b, loop, h, List.of(new Bind(wBinder, wCl)),
          dispatch);
    }
    return wrapLoop(c, l, b, loop, h, List.of(new Bind(wBinder, wCl)), dispatch);
  }

  /**
   * Shared dispatch: aligned with at least 8 remaining runs the fast word
   * loop, everything else runs the untouched scalar body.
   */
  private static Expr buildDispatch(Ctx c, Head h, VarArg idxV, Expr fast) {
    Binder alB = new Binder(c.mint("al"), INT, false);
    Binder remB = new Binder(c.mint("rem"), INT, false);
    Binder ltB = new Binder(c.mint("lt"), INT, false);
    Expr scalar = h.bodyArm();
    Expr checkRem = new CaseE(
        op("<#", List.of(var(remB.id()), new LitArg(intLit("8"))), INT),
        ltB, primAlt(Rep.INT),
        List.of(defaultAlt(fast), litAlt("1", scalar)));
    Expr sub = primCase(remB, Rep.INT,
        op("-#", List.of(h.lenArg(), idxV), INT), checkRem);
    return new CaseE(
        op("andI#", List.of(idxV, new LitArg(intLit("7"))), INT),
        alB, primAlt(Rep.INT),
        List.of(defaultAlt(scalar), litAlt("0", sub)));
  }

  /** Word-loop body for reductions (arrays and addresses). */
  private static Expr buildReduceWord(Ctx c, Ident loopId, Head h, RMatch m,
      Ident wId, Binder kA, Binder accA, Binder wcA, Binder r0A,
      List<Binder> trailA) {
    Arg bufArg = m.plusAddr() ? m.baseArg() : m.bufArg();
    // Step tail: W(k+1, acc', wc, [r0+8,] trailing...).
    Binder kB = new Binder(c.mint("k"), INT, false);
    Binder accB = new Binder(c.mint("acc"), m.accReps(), false);
    Binder r0nB = r0A != null ? new Binder(c.mint("r"), INT, false) : null;
    List<Arg> stepArgs = new ArrayList<>();
    stepArgs.add(var(kB.id()));
    stepArgs.add(var(accB.id()));
    stepArgs.add(var(wcA.id()));
    if (r0nB != null) {
      stepArgs.add(var(r0nB.id()));
    }
    for (Binder t : trailA) {
      stepArgs.add(var(t.id()));
    }
    Expr stepTail = new App(wId, List.copyOf(stepArgs));
    if (r0nB != null) {
      // See Note [Affine counted index]: one word covers 8 derived bytes,
      // hence 8 raw steps; the threaded raw value stays exactly in step
      // with the word index modulo 2^64.
      stepTail = primCase(r0nB, Rep.INT,
          op("+#", List.of(var(r0A.id()), new LitArg(intLit("8"))), INT),
          stepTail);
    }
    Expr step = primCase(kB, Rep.INT,
        op("+#", List.of(var(kA.id()), new LitArg(intLit("1"))), INT), stepTail);
    // Load one 64-bit word into wB.
    Binder wB = new Binder(c.mint("w"), WORD, false);
    // Fold into the accumulator: the SWAR 8-byte sum for reductions, or the
    // loaded word directly for bitwise gathers (same or#/xor# op, with the
    // little-endian lane layout matching the scalar shift amounts).
    Binder sumB = new Binder(c.mint("sum"), WORD, false);
    Expr fold;
    if (m.gather()) {
      fold = primCase(accB, m.accReps().get(0),
          op(m.foldOp(), List.of(var(accA.id()), var(wB.id())), WORD), step);
    } else if (m.foldOp().equals("+#")) {
      Binder sB = new Binder(c.mint("s"), INT, false);
      fold = primCase(sB, Rep.INT, op("word2Int#", List.of(var(sumB.id())), INT),
          primCase(accB, m.accReps().get(0),
              op("+#", List.of(var(accA.id()), var(sB.id())), INT), step));
    } else {
      fold = primCase(accB, m.accReps().get(0),
          op("plusWord#", List.of(var(accA.id()), var(sumB.id())), WORD), step);
    }
    // Gather loops fold the word as loaded; reductions SWAR-sum its bytes.
    // A void-state keep-alive touch runs per word iteration immediately
    // after the word load, mirroring the scalar load-touch order
    // (see Note [Touch keep-alive in counted loops]).
    Expr wordTail = m.gather() ? fold : buildSwar(c, wB, sumB, fold);
    if (m.touchBufKey() != null) {
      wordTail = caseTouch(c, m, wordTail);
    }
    Expr core;
    if (m.addr()) {
      Binder rcB = new Binder(c.mint("rc"), WORD, false);
      Binder rvB = new Binder(c.mint("rv"), WORD, false);
      core = new CaseE(
          op("readWordOffAddr#",
              List.of(bufArg, var(kA.id()), voidOrState(c, h, m.stateArg())), WORD),
          rcB, m.multiAlt(), List.of(new Alt("data", m.tupleCon(), null,
              List.of(rvB),
              primCase(wB, Rep.WORD, new App(rvB.id(), List.of()), wordTail))));
    } else {
      core = primCase(wB, Rep.WORD,
          op("indexWordArray#", List.of(bufArg, var(kA.id())), WORD), wordTail);
    }
    // Loop head with scalar epilogue.
    Binder baseB = new Binder(c.mint("base"), INT, false);
    Binder geB = new Binder(c.mint("ge"), INT, false);
    List<Arg> epiArgs = new ArrayList<>();
    for (int p = 0; p < h.args().size(); p++) {
      if (isVoidBinder(h.args().get(p))) {
        epiArgs.add(var(c.voidIdent));
      } else if (p == h.idxPos()) {
        // Plain loops resume at wc*8; affine loops resume at the threaded
        // raw counter, which advanced exactly 8 per word iteration.
        epiArgs.add(r0A != null ? var(r0A.id()) : var(baseB.id()));
      } else if (p == m.accPos()) {
        epiArgs.add(var(accA.id()));
      } else {
        epiArgs.add(var(trailFor(trailA, h, m.accPos(), p).id()));
      }
    }
    Expr epiTail = new App(loopId, List.copyOf(epiArgs));
    Expr epi = r0A != null ? epiTail : primCase(baseB, Rep.INT,
        op("uncheckedIShiftL#",
            List.of(var(wcA.id()), new LitArg(intLit("3"))), INT),
        epiTail);
    return new CaseE(op(">=#", List.of(var(kA.id()), var(wcA.id())), INT), geB,
        primAlt(Rep.INT), List.of(defaultAlt(core), litAlt("1", epi)));
  }

  /**
   * Re-emit the scalar void-state keep-alive touch around the fast-loop
   * tail: {@code case touch#(buf, void#) of (_ :: (##)) -> tail}. The
   * buffer is loop-invariant (checked in {@link #tryReduce}), the state
   * token is {@code void#} (no threading), and the binder is fresh void,
   * so the touch executes once per word iteration exactly where the
   * scalar touch executed once per byte iteration. See Note [Touch
   * keep-alive in counted loops].
   */
  private static Expr caseTouch(Ctx c, RMatch m, Expr tail) {
    Binder tB = new Binder(c.mint("tch"), EMPTY_REPS, false);
    return new CaseE(
        op("touch#", List.of(m.touchBufArg(), var(c.voidIdent)), List.of()),
        tB, m.touchAltType(), List.of(new Alt("data", m.touchCon(), null, List.of(), tail)));
  }

  /**
   * SWAR sum of the 8 bytes of {@code wB} into a fresh sum binder feeding
   * {@code tail}: {@code t1 = (w & m1) + ((w >>> 8) & m1)};
   * {@code t2 = (t1 & m2) + ((t1 >>> 16) & m2)};
   * {@code sum = (t2 + (t2 >>> 32)) & 0xFFFF}. Exact: every lane holds at
   * most 2040, so no cross-lane overflow occurs.
   */
  private static Expr buildSwar(Ctx c, Binder wB, Binder sumB, Expr tail) {
    Binder m1B = new Binder(c.mint("m1"), WORD, false);
    Binder m2B = new Binder(c.mint("m2"), WORD, false);
    Binder m3B = new Binder(c.mint("m3"), WORD, false);
    Binder tAB = new Binder(c.mint("tA"), WORD, false);
    Binder s1B = new Binder(c.mint("s1"), WORD, false);
    Binder tBB = new Binder(c.mint("tB"), WORD, false);
    Binder t1B = new Binder(c.mint("t1"), WORD, false);
    Binder tCB = new Binder(c.mint("tC"), WORD, false);
    Binder s2B = new Binder(c.mint("s2"), WORD, false);
    Binder tDB = new Binder(c.mint("tD"), WORD, false);
    Binder t2B = new Binder(c.mint("t2"), WORD, false);
    Binder s3B = new Binder(c.mint("s3"), WORD, false);
    Binder t3B = new Binder(c.mint("t3"), WORD, false);
    Expr e = tail;
    e = primCase(sumB, Rep.WORD,
        op("and#", List.of(var(t3B.id()), var(m3B.id())), WORD), e);
    e = primCase(t3B, Rep.WORD,
        op("plusWord#", List.of(var(t2B.id()), var(s3B.id())), WORD), e);
    e = primCase(s3B, Rep.WORD,
        op("uncheckedShiftRL#", List.of(var(t2B.id()), new LitArg(intLit("32"))),
            WORD),
        e);
    e = primCase(t2B, Rep.WORD,
        op("plusWord#", List.of(var(tCB.id()), var(tDB.id())), WORD), e);
    e = primCase(tDB, Rep.WORD,
        op("and#", List.of(var(s2B.id()), var(m2B.id())), WORD), e);
    e = primCase(s2B, Rep.WORD,
        op("uncheckedShiftRL#", List.of(var(t1B.id()), new LitArg(intLit("16"))),
            WORD),
        e);
    e = primCase(tCB, Rep.WORD,
        op("and#", List.of(var(t1B.id()), var(m2B.id())), WORD), e);
    e = primCase(t1B, Rep.WORD,
        op("plusWord#", List.of(var(tAB.id()), var(tBB.id())), WORD), e);
    e = primCase(tBB, Rep.WORD,
        op("and#", List.of(var(s1B.id()), var(m1B.id())), WORD), e);
    e = primCase(s1B, Rep.WORD,
        op("uncheckedShiftRL#", List.of(var(wB.id()), new LitArg(intLit("8"))),
            WORD),
        e);
    e = primCase(tAB, Rep.WORD,
        op("and#", List.of(var(wB.id()), var(m1B.id())), WORD), e);
    e = primCase(m3B, Rep.WORD,
        op("int2Word#", List.of(new LitArg(intLit(MASK_SUM))), WORD), e);
    e = primCase(m2B, Rep.WORD,
        op("int2Word#", List.of(new LitArg(intLit(MASK_MID))), WORD), e);
    e = primCase(m1B, Rep.WORD,
        op("int2Word#", List.of(new LitArg(intLit(MASK_LO))), WORD), e);
    return e;
  }

  // ------------------------------------------------------------ fill

  // Total ALU only: every op here is copied verbatim into each word-lane
  // value segment, so notI#/not# (bitwise complement, no traps) widen the
  // fill scan exactly like the shifts already listed; trapping or
  // memory ops stay refused by omission.
  private static final Set<String> F_VALUE_OPS = Set.of(
      "+#", "-#", "*#", "quotInt#", "remInt#", "divInt#", "modInt#",
      "quotWord#", "remWord#", "divWord#", "modWord#",
      "andI#", "orI#", "xorI#", "negateInt#",
      "narrow8Int#", "narrow16Int#", "narrow32Int#",
      "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
      "plusWord#", "minusWord#", "timesWord#", "and#", "or#", "xor#",
      "uncheckedShiftL#", "uncheckedShiftRL#", "notI#", "not#",
      "int2Word#", "word2Int#", "word8ToWord#", "wordToWord8#",
      "plusAddr#", "minusAddr#",
      "<#", "<=#", "==#", "/=#", ">=#", ">#",
      "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#");
  private static final Set<String> F_DIV_OPS = Set.of(
      "quotInt#", "remInt#", "divInt#", "modInt#",
      "quotWord#", "remWord#", "divWord#", "modWord#");
  private static final Set<String> F_NARROW_OPS = Set.of(
      "int2Word#", "wordToWord8#", "word8ToWord#", "andI#", "and#");

  /** A validated scalar byte-fill loop ready to coalesce. */
  private record FMatch(
      boolean addr,
      Arg bufArg,
      String bufKey,
      boolean plusAddr,
      Arg baseArg,
      String plusBaseKey,
      String joinKey,
      String valueParamKey,
      List<Rep> valueReps,
      Arg writeState,
      Ident tupleCon,
      AltType multiAlt,
      Expr valueSeg,
      Set<String> chainBinders) {}

  private static Expr tryFill(Ctx c, LetE l, Bind b, Closure loop, Head h) {
    FMatch m = matchFillBody(c, loop, h);
    if (m == null) {
      return null;
    }
    Set<String> chain = m.chainBinders();
    if (chain.contains(m.plusBaseKey())) {
      return null;
    }
    if (m.plusAddr()) {
      // The buffer pointer is derived in-body as plusAddr#(base, idx), so
      // only the base carries loop invariance: it must be neither a loop
      // argument nor chain-bound, and resolvable from outside.
      if (isLoopArg(h, m.plusBaseKey())
          || h.loopBinders().contains(m.plusBaseKey())) {
        return null;
      }
      if (!resolvable(c, loop, h, m.plusBaseKey())) {
        return null;
      }
    } else {
      if (m.bufKey().equals(h.idxKey())) {
        return null;
      }
      if (isLoopArg(h, m.bufKey())) {
        return null;
      }
      if (chain.contains(m.bufKey())) {
        return null;
      }
      if (!resolvable(c, loop, h, m.bufKey())) {
        return null;
      }
    }
    if (h.lenKey() != null && !h.lenKey().equals(h.idxKey())) {
      if (isLoopArg(h, h.lenKey()) || chain.contains(h.lenKey())) {
        return null;
      }
      if (!resolvable(c, loop, h, h.lenKey())) {
        return null;
      }
    }
    if (h.affine() && h.baseKey() != null) {
      // See Note [Affine counted index] (stride 1): the prelude base is
      // loop-invariant by the same bar as the buffer and the length.
      if (isLoopArg(h, h.baseKey()) || chain.contains(h.baseKey())
          || h.baseKey().equals(h.lenKey())) {
        return null;
      }
      if (!resolvable(c, loop, h, h.baseKey())) {
        return null;
      }
    }
    return buildFill(c, l, b, loop, h, m);
  }

  /**
   * Match a fill loop: the body arm computes a pure byte value (total
   * integer/word ALU over the index and loop-invariant values, with only
   * non-zero-literal divisors and nullary applications) and tail-calls a
   * nested single-argument store join that narrows, writes, steps, and
   * recurses.
   */
  private static FMatch matchFillBody(Ctx c, Closure loop, Head h) {
    if (h.exitBinderKey().equals(h.idxKey())) {
      return null;
    }
    String joinKey = findStoreJoin(h.bodyArm(), h.loopKey());
    if (joinKey == null) {
      return matchInlineFillBody(c, loop, h);
    }
    // Capped single-key counts instead of a full boxed histogram: the gates
    // only distinguish 0/1/2+ bindings, so the walk exits on the second hit.
    // See Note [Counted-array hot-path allocation].
    if (countKeyBound(h.bodyArm(), joinKey, 2) != 1
        || countKeyBound(h.bodyArm(), h.loopKey(), 1) != 0) {
      return null;
    }
    Bind joinBind = findBind(h.bodyArm(), joinKey);
    if (joinBind == null || !(joinBind.rhs() instanceof Closure joinCl)) {
      return null;
    }
    if (joinCl.args().size() != 1) {
      return null;
    }
    String valueParamKey = joinCl.args().get(0).id().key();
    if (rebound(joinCl.body(), valueParamKey)) {
      return null;
    }
    JStore js = matchJoinStore(h, joinCl, valueParamKey);
    if (js == null) {
      return null;
    }
    if (rebound(joinCl.body(), h.idxKey())) {
      return null;
    }
    Tails t = transformTails(h.bodyArm(), joinKey, h.loopKey());
    if (t == null || !t.hasTail()) {
      return null;
    }
    if (containsKeyRef(t.expr(), joinKey) || containsKeyRef(t.expr(), h.loopKey())) {
      return null;
    }
    // The join parameter type certifies the value lane; literal tails must
    // be plain ints (word lanes have no literal syntax in scope).
    List<Rep> valueReps = joinCl.args().get(0).reps();
    if (!valueReps.equals(INT) && !valueReps.equals(WORD)) {
      return null;
    }
    for (Arg v : t.tailVals()) {
      if (v instanceof LitArg l) {
        if (!valueReps.equals(INT) || !"number".equals(l.lit().kind())
            || !"int".equals(l.lit().type())) {
          return null;
        }
      }
    }
    Set<String> chain = new HashSet<>();
    collectBoundKeys(h.bodyArm(), chain);
    return new FMatch(js.addr(), js.bufArg(), js.bufKey(), js.plusAddr(),
        js.baseArg(), js.plusBaseKey(), joinKey, valueParamKey, valueReps,
        js.stateArg(), js.tupleCon(), js.multiAlt(), t.expr(), chain);
  }

  /**
   * Wave 34Z fallback: match a LICM-inlined constant fill. PeepholeLicmPass
   * beta-reduces a single-use noEscape store join ({@code App(fj, [v])} whose
   * body is the narrow/write/step chain) into the body arm directly, so
   * {@link #findStoreJoin} finds no join and the classic path refuses. The
   * inlined chain is matched with the shared {@link #matchStoreChain} core;
   * the value root (the variable or int literal the narrow chain bottoms out
   * at) must be loop-invariant under the same bar {@link #tryFill} applies
   * to the buffer and length: not the index, not a loop argument, not bound
   * inside the arm, and resolvable from outside the loop. Only shapes the
   * classic path already rejects (no store join present) reach here, so
   * existing rewrites are unaffected.
   */
  private static FMatch matchInlineFillBody(Ctx c, Closure loop, Head h) {
    JStore js = matchStoreChain(h, h.bodyArm(), null);
    if (js == null || js.valueRoot() == null) {
      return null;
    }
    Expr valueSeg;
    List<Rep> valueReps;
    String rootKey;
    if (js.valueRoot() instanceof LitArg ll) {
      if (!"number".equals(ll.lit().kind()) || !"int".equals(ll.lit().type())) {
        return null;
      }
      valueSeg = new LitE(ll.lit());
      valueReps = INT;
      rootKey = null;
    } else if (js.valueRoot() instanceof VarArg vv) {
      rootKey = vv.id().key();
      if (rootKey.equals(h.idxKey())) {
        return null;
      }
      // Note [Carried scalar fill root]: a root naming a loop argument is
      // loop-invariant by construction here: matchStoreChain already proved
      // every non-index tail argument is passed through as the identical
      // binder, so the carried INT#/WORD# lane never changes across the
      // back-edge. Fusing it lets the word loop broadcast the scalar once
      // into a register WORD lane (constWp) instead of re-reading/boxing
      // per byte; a boxed (non-INT/WORD) or rep-mismatched carried root, a
      // chain-rebound root, or a tail that rewrites the lane (refused in
      // matchStoreChain) all fail closed to the scalar loop. 0-trip and
      // negative-length entries never reach the word loop: buildDispatch
      // gates on alignment plus at least 8 remaining, else the untouched
      // scalar epilogue runs.
      boolean carried = isLoopArg(h, rootKey);
      Set<String> chain = new HashSet<>();
      collectBoundKeys(h.bodyArm(), chain);
      if (chain.contains(rootKey)) {
        return null;
      }
      if (!carried && !resolvable(c, loop, h, rootKey)) {
        return null;
      }
      valueReps = inlineValueReps(js.valueViaOp());
      if (valueReps == null
          || (!valueReps.equals(INT) && !valueReps.equals(WORD))) {
        return null;
      }
      if (carried) {
        List<Rep> rootReps = null;
        for (Binder a : h.args()) {
          if (a.id().key().equals(rootKey)) {
            rootReps = a.reps();
          }
        }
        if (rootReps == null || !rootReps.equals(valueReps)) {
          return null;
        }
      }
      valueSeg = new App(vv.id(), List.of());
    } else {
      return null;
    }
    Set<String> chain = new HashSet<>();
    collectBoundKeys(h.bodyArm(), chain);
    return new FMatch(js.addr(), js.bufArg(), js.bufKey(), js.plusAddr(),
        js.baseArg(), js.plusBaseKey(), null, rootKey, valueReps,
        js.stateArg(), js.tupleCon(), js.multiAlt(), valueSeg, chain);
  }

  /**
   * Recover the runtime rep of an inlined fill value root from the primop
   * that directly consumed it. A well-typed narrow chain consumes its source
   * at a fixed primop input rep, so the consuming op certifies the lane;
   * {@code null} (a direct store with no narrowing) or a non-byte-lane
   * input refuses.
   */
  private static List<Rep> inlineValueReps(String viaOp) {
    if (viaOp == null) {
      return null;
    }
    return switch (viaOp) {
      case "int2Word#", "andI#" -> INT;
      case "wordToWord8#", "and#" -> WORD;
      default -> null;
    };
  }

  /** Value root of a store chain: the narrow source plus its consuming op. */
  private record VRoot(Arg root, String viaOp) {}

  /**
   * Follow single-source narrow definitions from the stored value down to
   * the value root: the first argument not narrow-bound (a variable, kept
   * with its identity) or a lone int literal bottoming out the chain.
   * {@code viaOp} names the primop that directly consumed the root
   * ({@code null} for a direct store with no narrowing).
   */
  private static VRoot deriveValueRoot(Arg storeValArg, Map<String, Def> defs,
      String storeValKey) {
    if (!(storeValArg instanceof VarArg)) {
      return null;
    }
    Set<String> seen = new HashSet<>();
    String k = storeValKey;
    VarArg root = (VarArg) storeValArg;
    String viaOp = null;
    while (defs.containsKey(k)) {
      if (!seen.add(k)) {
        return null;
      }
      Def d = defs.get(k);
      VarArg v = null;
      int vars = 0;
      LitArg lit = null;
      int lits = 0;
      for (Arg a : d.args()) {
        if (a instanceof VarArg vv) {
          vars++;
          v = vv;
        } else if (a instanceof LitArg ll) {
          lits++;
          lit = ll;
        } else {
          return null;
        }
      }
      if (vars == 1) {
        viaOp = d.op();
        root = v;
        k = v.id().key();
      } else if (vars == 0 && lits == 1 && lit != null) {
        return new VRoot(lit, d.op());
      } else {
        return null;
      }
    }
    return new VRoot(root, viaOp);
  }

  private record JStore(boolean addr, Arg bufArg, String bufKey, boolean plusAddr,
      Arg baseArg, String plusBaseKey, Arg stateArg, Ident tupleCon, AltType multiAlt,
      Arg valueRoot, String valueViaOp) {}

  /** Match the nested store join: narrow, write, step, tail-call the loop. */
  private static JStore matchJoinStore(Head h, Closure joinCl, String valueParamKey) {
    return matchStoreChain(h, joinCl.body(), valueParamKey);
  }

  /**
   * Shared narrow/write/step/tail-call chain matcher. {@code valueParamKey}
   * names the store join's value parameter; {@code null} selects the Wave 34Z
   * inlined shape, where PeepholeLicmPass already beta-reduced a single-use
   * noEscape store join into the body arm and the value root is derived from
   * the narrow chain instead (carried in the returned {@link JStore}).
   */
  private static JStore matchStoreChain(Head h, Expr body, String valueParamKeyOrNull) {
    Set<String> shadow = new HashSet<>();
    Map<String, Def> defs = new HashMap<>();
    Map<String, String> plusBases = new HashMap<>();
    Map<String, Arg> plusBaseArgs = new HashMap<>();
    String storeOp = null;
    Arg bufArg = null;
    String bufKey = null;
    Arg baseArg = null;
    String plusBaseKey = null;
    Arg stateArg = null;
    Ident tupleCon = null;
    AltType multiAlt = null;
    String stepBinderKey = null;
    String storeValKey = null;
    Arg storeValArg = null;
    Expr e = body;
    while (true) {
      if (e instanceof App tail) {
        if (!tail.fun().key().equals(h.loopKey())) {
          return null;
        }
        if (tail.args().size() != h.args().size()) {
          return null;
        }
        if (storeOp == null || stepBinderKey == null || storeValKey == null
            || storeValArg == null) {
          return null;
        }
        if (!argKey(tail.args().get(h.idxPos()), stepBinderKey)) {
          return null;
        }
        Set<String> chain = new HashSet<>();
        collectBoundKeys(h.bodyArm(), chain);
        for (int p = 0; p < tail.args().size(); p++) {
          if (p == h.idxPos()) {
            continue;
          }
          // B4: every extra argument must be loop-invariant (see the
          // reduce-side tail check above): the same binder passed through
          // unchanged, with literals/void# only for void binders.
          Arg a = tail.args().get(p);
          if (a instanceof VarArg v
              && v.id().key().equals(h.args().get(p).id().key())) {
            continue;
          }
          if ((a instanceof LitArg
              || (a instanceof VarArg vv && "void#".equals(vv.id().name())))
              && isVoidBinder(h.args().get(p))) {
            continue;
          }
          return null;
        }
        Arg valueRoot;
        String valueViaOp;
        if (valueParamKeyOrNull != null) {
          if (!resolvesNarrowTo(defs, storeValKey, valueParamKeyOrNull)) {
            return null;
          }
          if (shadow.contains(valueParamKeyOrNull)) {
            return null;
          }
          valueRoot = null;
          valueViaOp = null;
        } else {
          VRoot vr = deriveValueRoot(storeValArg, defs, storeValKey);
          if (vr == null || vr.root() == null) {
            return null;
          }
          if (vr.root() instanceof VarArg rv
              && shadow.contains(rv.id().key())) {
            return null;
          }
          valueRoot = vr.root();
          valueViaOp = vr.viaOp();
        }
        boolean addr = storeOp.equals("writeWord8OffAddr#");
        return new JStore(addr, bufArg, bufKey,
            plusBaseKey != null, baseArg, plusBaseKey, stateArg, tupleCon,
            multiAlt, valueRoot, valueViaOp);
      }
      if (!(e instanceof CaseE ce)) {
        return null;
      }
      if (ce.alts().size() != 1) {
        return null;
      }
      Alt alt = ce.alts().get(0);
      if (!(ce.scrut() instanceof OpE op)) {
        return null;
      }
      String on = op.op().name();
      String binderKey = ce.binder().id().key();
      if (on.equals("writeWord8Array#") || on.equals("writeWord8OffAddr#")) {
        if (storeOp != null) {
          return null;
        }
        if (op.args().size() != 4) {
          return null;
        }
        // A direct buffer operand must not be rebound in the chain. A
        // plusAddr# result pointer is chain-bound by construction (its case
        // precedes the store) and is validated against plusBases below instead.
        if (!(op.args().get(0) instanceof VarArg vb)
            || (shadow.contains(vb.id().key())
                && !plusBases.containsKey(vb.id().key()))) {
          return null;
        }
        Arg idxA = op.args().get(1);
        boolean directIdx = idxA instanceof VarArg vi
            && vi.id().key().equals(h.idxKey()) && !shadow.contains(h.idxKey());
        boolean plusIdx = false;
        if (!directIdx) {
          if (!(idxA instanceof LitArg) || !isIntLit(idxA, "0")) {
            return null;
          }
          plusIdx = plusBases.containsKey(vb.id().key());
          if (!plusIdx) {
            return null;
          }
        }
        if (!(op.args().get(2) instanceof VarArg vw)) {
          return null;
        }
        Arg st = op.args().get(3);
        if (!(st instanceof VarArg) && !(st instanceof LitArg)) {
          return null;
        }
        if (!alt.c().equals("data") || !alt.binders().isEmpty()
            || alt.con() == null) {
          return null;
        }
        storeOp = on;
        bufArg = op.args().get(0);
        bufKey = vb.id().key();
        if (plusIdx) {
          plusBaseKey = plusBases.get(vb.id().key());
          baseArg = plusBaseArgs.get(vb.id().key());
        }
        stateArg = st;
        tupleCon = alt.con();
        multiAlt = ce.altType();
        storeValKey = vw.id().key();
        storeValArg = vw;
        // No shadow check here: the stored value legitimately comes from
        // the chain (a narrowing step over the join parameter, or the join
        // parameter itself). Provenance is enforced at the tail call by
        // resolvesTo(storeValKey, valueParamKeyOrNull) through narrow ops
        // only (or deriveValueRoot for the inlined shape below).
      } else if (F_NARROW_OPS.contains(on)) {
        if (on.equals("andI#") || on.equals("and#")) {
          boolean okLit = false;
          for (Arg a : op.args()) {
            if (a instanceof LitArg && intLitValue(a, -1) == 255) {
              okLit = true;
            }
          }
          if (!okLit) {
            return null;
          }
        }
        defs.put(binderKey, new Def(on, op.args()));
      } else if (on.equals("+#") && stepBinderKey == null
          && isStepShape(op, h, shadow)) {
        if (!ce.binder().reps().equals(INT)) {
          return null;
        }
        stepBinderKey = binderKey;
      } else if (on.equals("plusAddr#")) {
        if (op.args().size() != 2 || !(op.args().get(0) instanceof VarArg pb)
            || !(op.args().get(1) instanceof VarArg pi)) {
          return null;
        }
        if (!pi.id().key().equals(h.idxKey()) || shadow.contains(h.idxKey())) {
          return null;
        }
        if (shadow.contains(pb.id().key())) {
          return null;
        }
        plusBases.put(binderKey, pb.id().key());
        plusBaseArgs.put(binderKey, op.args().get(0));
      } else {
        return null;
      }
      shadow.add(binderKey);
      for (Binder ab : alt.binders()) {
        shadow.add(ab.id().key());
      }
      e = alt.rhs();
    }
  }

  /** True when {@code key} is bound more than once inside {@code e}. */
  private static boolean rebound(Expr e, String key) {
    return countKeyBound(e, key, 2) > 1;
  }

  /**
   * Count bindings of {@code key} under {@code e}, saturating at
   * {@code cap}: the walk exits as soon as {@code cap} hits are seen, so
   * frequency gates never pay a full-subtree boxed histogram for a
   * many-binder body. Shadowing-unaware, exactly like the histogram it
   * replaces: every binder occurrence counts. See Note [Counted-array
   * hot-path allocation].
   */
  private static int countKeyBound(Expr e, String key, int cap) {
    int[] n = {0};
    countKeyBoundInto(e, key, cap, n);
    return n[0];
  }

  /** Returns true once the saturated count is reached (fail-fast unwind). */
  private static boolean countKeyBoundInto(Expr e, String key, int cap, int[] n) {
    if (e instanceof CaseE c) {
      if (c.binder().id().key().equals(key) && ++n[0] >= cap) {
        return true;
      }
      if (countKeyBoundInto(c.scrut(), key, cap, n)) {
        return true;
      }
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          if (b.id().key().equals(key) && ++n[0] >= cap) {
            return true;
          }
        }
        if (countKeyBoundInto(a.rhs(), key, cap, n)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(key) && ++n[0] >= cap) {
          return true;
        }
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            if (a.id().key().equals(key) && ++n[0] >= cap) {
              return true;
            }
          }
          if (countKeyBoundInto(cl.body(), key, cap, n)) {
            return true;
          }
        }
      }
      return countKeyBoundInto(l.body(), key, cap, n);
    }
    if (e instanceof TickE t) {
      return countKeyBoundInto(t.body(), key, cap, n);
    }
    return false;
  }

  private static Bind findBind(Expr e, String key) {
    if (e instanceof CaseE c) {
      Bind found = findBind(c.scrut(), key);
      if (found != null) {
        return found;
      }
      for (Alt a : c.alts()) {
        found = findBind(a.rhs(), key);
        if (found != null) {
          return found;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(key)) {
          return b;
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Bind found = findBind(cl.body(), key);
          if (found != null) {
            return found;
          }
        }
      }
      return findBind(l.body(), key);
    }
    if (e instanceof TickE t) {
      return findBind(t.body(), key);
    }
    return null;
  }

  /** True when a bare variable reference to {@code key} occurs in {@code e}. */
  private static boolean containsKeyRef(Expr e, String key) {
    Map<String, Integer> seen = new HashMap<>();
    return containsKeyRefInto(e, key, seen);
  }

  private static boolean containsKeyRefInto(Expr e, String key,
      Map<String, Integer> seen) {
    if (e instanceof App a) {
      if (a.fun().key().equals(key)) {
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (containsKeyRefInto(c.scrut(), key, seen)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsKeyRefInto(a.rhs(), key, seen)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl
            && containsKeyRefInto(cl.body(), key, seen)) {
          return true;
        }
      }
      return containsKeyRefInto(l.body(), key, seen);
    }
    if (e instanceof TickE t) {
      return containsKeyRefInto(t.body(), key, seen);
    }
    return false;
  }

  /** Value-segment rewrite with join tails replaced by value returns. */
  private record Tails(Expr expr, boolean hasTail, List<Arg> tailVals) {}

  /**
   * Rewrite the fill value segment into a byte-returning expression: every
   * path must end in a {@code J(v)} tail (replaced by a value return), and
   * the segment may only use total integer/word ALU, comparisons, and
   * conversions over the index and loop-invariant values, with nullary
   * applications and non-zero-literal divisors. Bails (null) on anything
   * else, on memory operations, on loop/join references outside the
   * replaced tails, and on tails in scrutinee position.
   */
  private static Tails transformTails(Expr e, String joinKey, String loopKey) {
    if (e instanceof App a) {
      if (a.fun().key().equals(joinKey)) {
        if (a.args().size() != 1) {
          return null;
        }
        Arg v = a.args().get(0);
        if (v instanceof VarArg vv) {
          if (vv.id().key().equals(joinKey) || vv.id().key().equals(loopKey)) {
            return null;
          }
          return new Tails(new App(vv.id(), List.of()), true, List.of(v));
        }
        if (v instanceof LitArg) {
          return new Tails(new LitE(((LitArg) v).lit()), true, List.of(v));
        }
        return null;
      }
      if (a.fun().key().equals(loopKey)) {
        return null;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && (v.id().key().equals(joinKey)
            || v.id().key().equals(loopKey))) {
          return null;
        }
      }
      if (!a.args().isEmpty()) {
        return null;
      }
      return new Tails(e, false, List.of());
    }
    if (e instanceof OpE o) {
      String on = o.op().name();
      if (!F_VALUE_OPS.contains(on)) {
        return null;
      }
      if (o.resultReps().size() != 1) {
        return null;
      }
      if (F_DIV_OPS.contains(on)) {
        if (o.args().size() < 2) {
          return null;
        }
        if (intLitValue(o.args().get(1), 0) == 0) {
          return null;
        }
      }
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && (v.id().key().equals(joinKey)
            || v.id().key().equals(loopKey))) {
          return null;
        }
      }
      return new Tails(e, false, List.of());
    }
    if (e instanceof ConE ce) {
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v && (v.id().key().equals(joinKey)
            || v.id().key().equals(loopKey))) {
          return null;
        }
      }
      return new Tails(e, false, List.of());
    }
    if (e instanceof LitE) {
      return new Tails(e, false, List.of());
    }
    if (e instanceof CaseE ce) {
      Tails scrut = transformTails(ce.scrut(), joinKey, loopKey);
      if (scrut == null || scrut.hasTail()) {
        return null;
      }
      // Pre-sized from the arm count (see Note [B3 Opt Pass Throughput]).
      List<Alt> alts = new ArrayList<>(ce.alts().size());
      boolean allTail = true;
      List<Arg> vals = new ArrayList<>(ce.alts().size());
      for (Alt a : ce.alts()) {
        Tails r = transformTails(a.rhs(), joinKey, loopKey);
        if (r == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), r.expr()));
        allTail &= r.hasTail();
        vals.addAll(r.tailVals());
      }
      if (!allTail) {
        return null;
      }
      return new Tails(
          new CaseE(scrut.expr(), ce.binder(), ce.altType(), List.copyOf(alts)),
          true, List.copyOf(vals));
    }
    if (e instanceof LetE l) {
      List<Bind> kept = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(joinKey)) {
          continue;
        }
        if (b.rhs() instanceof Closure cl) {
          Tails rb = transformTails(cl.body(), joinKey, loopKey);
          if (rb == null || rb.hasTail()) {
            return null;
          }
          kept.add(new Bind(b.binder(), new Closure(cl.update(), cl.ccs(),
              cl.free(), cl.args(), rb.expr(), cl.typeReps(), cl.deadEnd())));
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v && (v.id().key().equals(joinKey)
                || v.id().key().equals(loopKey))) {
              return null;
            }
          }
          kept.add(b);
        } else {
          return null;
        }
      }
      Tails body = transformTails(l.body(), joinKey, loopKey);
      if (body == null) {
        return null;
      }
      Expr out = kept.size() == l.binds().size()
          ? new LetE(l.noEscape(), l.rec(), List.copyOf(kept), body.expr())
          : kept.isEmpty() ? body.expr()
              : new LetE(l.noEscape(), l.rec(), List.copyOf(kept), body.expr());
      return new Tails(out, body.hasTail(), body.tailVals());
    }
    return null;
  }

  // ------------------------------------------------------------ fill build

  /**
   * Shared wrapper: nest the new join(s) inside the loop's body arm with
   * the alignment dispatch, leaving the exit arm untouched.
   */
  private static Expr wrapLoop(Ctx c, LetE l, Bind b, Closure loop, Head h,
      List<Bind> nestBinds, Expr dispatch) {
    // The nest is a true let-no-escape recursive join: every call to the
    // word loop (dispatch entry + step-tail self-recursion) is already in
    // tail position with return reps loop.typeReps(), so Admission admits
    // the jumps with zero refusals and LambdaLift leaves the join in place
    // (never passing the outer loop id as a value argument). The backend
    // lowers the join directly to an in-method goto loop.
    LetE nest = new LetE(true, true, List.copyOf(nestBinds), dispatch);
    Expr wrapped = nest;
    for (int i = h.peeledUnboxes().size() - 1; i >= 0; i--) {
      CaseE uc = h.peeledUnboxes().get(i);
      Alt a0 = uc.alts().get(0);
      wrapped = new CaseE(uc.scrut(), uc.binder(), uc.altType(),
          List.of(new Alt(a0.c(), a0.con(), a0.lit(), a0.binders(), wrapped)));
    }
    Alt newBodyAlt = new Alt(h.bodyAlt().c(), h.bodyAlt().con(),
        h.bodyAlt().lit(), h.bodyAlt().binders(), wrapped);
    List<Alt> alts = new ArrayList<>();
    for (Alt a : ((CaseE) loop.body()).alts()) {
      alts.add(a == h.bodyAlt() ? newBodyAlt : a);
    }
    CaseE exit = (CaseE) loop.body();
    CaseE rebuilt =
        new CaseE(exit.scrut(), exit.binder(), exit.altType(), List.copyOf(alts));
    Closure rebuiltLoop = new Closure(loop.update(), loop.ccs(), loop.free(),
        loop.args(), rebuilt, loop.typeReps(), loop.deadEnd());
    List<Bind> binds = List.of(new Bind(b.binder(), rebuiltLoop));
    return new LetE(l.noEscape(), l.rec(), binds, l.body());
  }

  /**
   * Affine wrapper (see Note [Affine counted index]): nest the new join(s)
   * inside the inner bound test's body arm with the alignment dispatch,
   * leaving the prelude, both bound tests, and both exit arms untouched.
   * The dispatch stays under the prelude binder, so the scalar fallback and
   * every derived-index reference keep the exact head-bound value.
   */
  private static Expr wrapAffineLoop(Ctx c, LetE l, Bind b, Closure loop, Head h,
      List<Bind> nestBinds, Expr dispatch) {
    // Same join discipline as wrapLoop above.
    LetE nest = new LetE(true, true, List.copyOf(nestBinds), dispatch);
    Expr wrapped = nest;
    for (int i = h.peeledUnboxes().size() - 1; i >= 0; i--) {
      CaseE uc = h.peeledUnboxes().get(i);
      Alt a0 = uc.alts().get(0);
      wrapped = new CaseE(uc.scrut(), uc.binder(), uc.altType(),
          List.of(new Alt(a0.c(), a0.con(), a0.lit(), a0.binders(), wrapped)));
    }
    List<CaseE> spine = h.headSpine();
    CaseE inner = spine.get(2);
    Alt newBodyAlt = new Alt(h.bodyAlt().c(), h.bodyAlt().con(),
        h.bodyAlt().lit(), h.bodyAlt().binders(), wrapped);
    List<Alt> innerAlts = new ArrayList<>();
    for (Alt a : inner.alts()) {
      innerAlts.add(a == h.bodyAlt() ? newBodyAlt : a);
    }
    CaseE newInner = new CaseE(inner.scrut(), inner.binder(), inner.altType(),
        List.copyOf(innerAlts));
    CaseE outer = spine.get(1);
    List<Alt> outerAlts = new ArrayList<>();
    boolean outerReplaced = false;
    for (Alt a : outer.alts()) {
      if (!outerReplaced && a.rhs() == spine.get(2)) {
        outerReplaced = true;
        outerAlts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), newInner));
      } else {
        outerAlts.add(a);
      }
    }
    if (!outerReplaced) {
      return null;
    }
    CaseE newOuter = new CaseE(outer.scrut(), outer.binder(), outer.altType(),
        List.copyOf(outerAlts));
    CaseE pre = spine.get(0);
    if (!(pre.alts().size() == 1 && pre.alts().get(0).rhs() == spine.get(1))) {
      return null;
    }
    Alt preAlt = pre.alts().get(0);
    CaseE newPre = new CaseE(pre.scrut(), pre.binder(), pre.altType(),
        List.of(new Alt(preAlt.c(), preAlt.con(), preAlt.lit(),
            preAlt.binders(), newOuter)));
    Closure rebuiltLoop = new Closure(loop.update(), loop.ccs(), loop.free(),
        loop.args(), newPre, loop.typeReps(), loop.deadEnd());
    List<Bind> binds = List.of(new Bind(b.binder(), rebuiltLoop));
    return new LetE(l.noEscape(), l.rec(), binds, l.body());
  }

  private record AffineMod(CaseE outerUnbox, Binder unboxValB, long stride,
      Arg offArg, long mod) {}

  private static boolean isSinglePrimIntCase(Expr e, String opName, int arity) {
    return e instanceof CaseE ce && "prim".equals(ce.altType().t())
        && ce.binder().reps().equals(INT) && ce.alts().size() == 1
        && "default".equals(ce.alts().get(0).c())
        && ce.alts().get(0).binders().isEmpty()
        && ce.scrut() instanceof OpE o && opName.equals(o.op().name())
        && o.args().size() == arity;
  }

  private static boolean isVarWithKey(Arg a, String key) {
    return a instanceof VarArg v && v.id().key().equals(key);
  }

  private static boolean argRefsKey(Arg a, String key) {
    return a instanceof VarArg v && v.id().key().equals(key);
  }

  /**
   * Recognize GHC's canonical {@code (stride * idx + off) `mod` M} fill value
   * segment (with optional loop-invariant {@code case box of { I# y -> ... }}
   * unboxing), enabling strength reduction to a single preheader division and
   * branchless modular addition across the 8-byte word loop.
   */
  private static AffineMod matchAffineMod(Expr rawSeg, String idxKey, Rep valRep) {
    if (valRep != Rep.INT) {
      return null;
    }
    Expr cur = rawSeg;
    CaseE outerUnbox = null;
    Binder unboxValB = null;
    if (cur instanceof CaseE uc && "alg".equals(uc.altType().t())
        && uc.alts().size() == 1 && "data".equals(uc.alts().get(0).c())
        && uc.alts().get(0).binders().size() == 1
        && uc.alts().get(0).binders().get(0).reps().equals(INT)
        && !containsKeyRefInto(uc.scrut(), idxKey, new HashMap<>())) {
      outerUnbox = uc;
      unboxValB = uc.alts().get(0).binders().get(0);
      cur = uc.alts().get(0).rhs();
    }
    long stride = 1;
    String scaledKey = idxKey;
    if (isSinglePrimIntCase(cur, "*#", 2)) {
      CaseE mc = (CaseE) cur;
      OpE mo = (OpE) mc.scrut();
      Arg a0 = mo.args().get(0);
      Arg a1 = mo.args().get(1);
      long k1 = intLitValue(a1, 0);
      long k0 = intLitValue(a0, 0);
      if (isVarWithKey(a0, idxKey) && k1 >= 1 && k1 <= (1L << 20)) {
        stride = k1;
        scaledKey = mc.binder().id().key();
        cur = mc.alts().get(0).rhs();
      } else if (isVarWithKey(a1, idxKey) && k0 >= 1 && k0 <= (1L << 20)) {
        stride = k0;
        scaledKey = mc.binder().id().key();
        cur = mc.alts().get(0).rhs();
      }
    }
    Arg offArg = null;
    String xKey = null;
    if (isSinglePrimIntCase(cur, "+#", 2)) {
      CaseE ac = (CaseE) cur;
      OpE ao = (OpE) ac.scrut();
      Arg a0 = ao.args().get(0);
      Arg a1 = ao.args().get(1);
      if (isVarWithKey(a0, scaledKey) && !argRefsKey(a1, idxKey)
          && (scaledKey.equals(idxKey) || !argRefsKey(a1, scaledKey))) {
        offArg = a1;
        xKey = ac.binder().id().key();
        cur = ac.alts().get(0).rhs();
      } else if (isVarWithKey(a1, scaledKey) && !argRefsKey(a0, idxKey)
          && (scaledKey.equals(idxKey) || !argRefsKey(a0, scaledKey))) {
        offArg = a0;
        xKey = ac.binder().id().key();
        cur = ac.alts().get(0).rhs();
      }
    }
    if (offArg == null || xKey == null) {
      return null;
    }
    if (!(cur instanceof CaseE rc) || !"prim".equals(rc.altType().t())
        || !rc.binder().reps().equals(INT) || rc.alts().size() != 2
        || !(rc.scrut() instanceof OpE ro) || !"remInt#".equals(ro.op().name())
        || ro.args().size() != 2 || !isVarWithKey(ro.args().get(0), xKey)) {
      return null;
    }
    long mod = intLitValue(ro.args().get(1), 0);
    if (mod < 2 || mod > (1L << 20)) {
      return null;
    }
    String rKey = rc.binder().id().key();
    Alt litZero = null;
    Alt defAlt = null;
    for (Alt a : rc.alts()) {
      if (!a.binders().isEmpty()) {
        return null;
      }
      if ("default".equals(a.c())) {
        defAlt = a;
      } else if ("lit".equals(a.c()) && a.lit() != null
          && "0".equals(a.lit().value())) {
        litZero = a;
      }
    }
    if (litZero == null || defAlt == null) {
      return null;
    }
    boolean zeroOk = (litZero.rhs() instanceof LitE le
        && "0".equals(le.lit().value()))
        || (litZero.rhs() instanceof App za && za.args().isEmpty()
            && za.fun().key().equals(rKey));
    if (!zeroOk) {
      return null;
    }
    // Match default: c0 = x <# 0; c1 = c0 & 1; c2 = 0 -# c1; c3 = c2 & mod;
    // v = r +# c3 -> App(v, []).
    // W34Q: PeepholeLicmPass.tryFoldNegSignShift folds the c0/c1/c2 triple
    // into a single arithmetic shift c2 = uncheckedIShiftRA#(x, 63); accept
    // that folded form as well as the unfolded 3-step form.
    Expr d = defAlt.rhs();
    String c2Key;
    Expr d3;
    if (isSinglePrimIntCase(d, "uncheckedIShiftRA#", 2)
        && ((CaseE) d).scrut() instanceof OpE sh
        && isVarWithKey(sh.args().get(0), xKey)
        && isIntLit(sh.args().get(1), "63")) {
      CaseE ss = (CaseE) d;
      c2Key = ss.binder().id().key();
      d3 = ss.alts().get(0).rhs();
    } else {
      if (!isSinglePrimIntCase(d, "<#", 2)) {
        return null;
      }
      CaseE s0 = (CaseE) d;
      OpE o0 = (OpE) s0.scrut();
      if (!isVarWithKey(o0.args().get(0), xKey) || !isIntLit(o0.args().get(1), "0")) {
        return null;
      }
      String c0Key = s0.binder().id().key();
      Expr d1 = s0.alts().get(0).rhs();
      if (!isSinglePrimIntCase(d1, "andI#", 2)) {
        return null;
      }
      CaseE s1 = (CaseE) d1;
      OpE o1 = (OpE) s1.scrut();
      boolean c1Ok = (isVarWithKey(o1.args().get(0), c0Key)
              && isIntLit(o1.args().get(1), "1"))
          || (isIntLit(o1.args().get(0), "1")
              && isVarWithKey(o1.args().get(1), c0Key));
      if (!c1Ok) {
        return null;
      }
      String c1Key = s1.binder().id().key();
      Expr d2 = s1.alts().get(0).rhs();
      if (!isSinglePrimIntCase(d2, "-#", 2)) {
        return null;
      }
      CaseE s2 = (CaseE) d2;
      OpE o2 = (OpE) s2.scrut();
      if (!isIntLit(o2.args().get(0), "0") || !isVarWithKey(o2.args().get(1), c1Key)) {
        return null;
      }
      c2Key = s2.binder().id().key();
      d3 = s2.alts().get(0).rhs();
    }
    if (!isSinglePrimIntCase(d3, "andI#", 2)) {
      return null;
    }
    CaseE s3 = (CaseE) d3;
    OpE o3 = (OpE) s3.scrut();
    boolean c3Ok = (isVarWithKey(o3.args().get(0), c2Key)
            && intLitValue(o3.args().get(1), -1) == mod)
        || (intLitValue(o3.args().get(0), -1) == mod
            && isVarWithKey(o3.args().get(1), c2Key));
    if (!c3Ok) {
      return null;
    }
    String c3Key = s3.binder().id().key();
    Expr d4 = s3.alts().get(0).rhs();
    if (!isSinglePrimIntCase(d4, "+#", 2)) {
      return null;
    }
    CaseE s4 = (CaseE) d4;
    OpE o4 = (OpE) s4.scrut();
    boolean sumOk = (isVarWithKey(o4.args().get(0), rKey)
            && isVarWithKey(o4.args().get(1), c3Key))
        || (isVarWithKey(o4.args().get(0), c3Key)
            && isVarWithKey(o4.args().get(1), rKey));
    if (!sumOk) {
      return null;
    }
    String vKey = s4.binder().id().key();
    Expr tail = s4.alts().get(0).rhs();
    if (!(tail instanceof App ta) || !ta.args().isEmpty()
        || !ta.fun().key().equals(vKey)) {
      return null;
    }
    return new AffineMod(outerUnbox, unboxValB, stride, offArg, mod);
  }

  private static Expr buildFill(Ctx c, LetE l, Bind b, Closure loop, Head h,
      FMatch m) {
    if (m.valueReps().size() != 1) {
      return null;
    }
    Rep valRep = m.valueReps().get(0);
    AffineMod aff = matchAffineMod(m.valueSeg(), h.idxKey(), valRep);
    Expr flatSeg = null;
    boolean loopInvariantVal = false;
    if (aff == null) {
      flatSeg = ifConvertToSingleTail(c, m.valueSeg(), valRep);
      if (flatSeg == null || countTailLeaves(flatSeg) != 1) {
        return null;
      }
      loopInvariantVal = !containsKeyRefInto(flatSeg, h.idxKey(), new HashMap<>());
      if (h.affine()
          && containsKeyRefInto(flatSeg, h.rawKey(), new HashMap<>())) {
        // See Note [Affine counted index] (feedback integrity): per-lane
        // values are pure in the derived index; a raw-counter reference
        // would read the entry raw value for all 8 lanes.
        return null;
      }
    } else if (h.affine() && aff.offArg() != null
        && argRefsKey(aff.offArg(), h.rawKey())) {
      // Same hazard through the modular preheader offset.
      return null;
    }
    Ident wId = c.mint("W");
    Binder wBinder = new Binder(wId, List.of(Rep.LIFTED), false);
    Binder kA = new Binder(c.mint("k"), INT, false);
    Binder wcA = new Binder(c.mint("wc"), INT, false);
    Binder constWpA = loopInvariantVal ? new Binder(c.mint("cwp"), WORD, false) : null;
    Binder modRA = aff != null ? new Binder(c.mint("mr"), INT, false) : null;
    // See Note [Affine counted index]: the word loop threads the raw counter
    // alongside the word index; at exit the threaded raw value is exactly
    // the scalar resumption point.
    Binder r0A = h.affine() ? new Binder(c.mint("r"), INT, false) : null;
    List<Binder> trailA = new ArrayList<>();
    for (int p = 0; p < h.args().size(); p++) {
      if (p != h.idxPos() && !isVoidBinder(h.args().get(p))) {
        trailA.add(new Binder(c.mint("t"), h.args().get(p).reps(), false));
      }
    }
    VarArg idxV = var(h.args().get(h.idxPos()).id());
    Expr wordBody = buildFillWord(c, b.binder().id(), h, m, aff, flatSeg,
        constWpA, modRA, wId, kA, wcA, r0A, trailA);
    if (wordBody == null) {
      return null;
    }
    Set<String> group = Set.of(wId.key());
    List<Binder> wArgs = new ArrayList<>();
    wArgs.add(kA);
    wArgs.add(wcA);
    if (constWpA != null) {
      wArgs.add(constWpA);
    }
    if (modRA != null) {
      wArgs.add(modRA);
    }
    if (r0A != null) {
      wArgs.add(r0A);
    }
    wArgs.addAll(trailA);
    List<Ident> wFree = computeFree(c, loop, h, group, wArgs, wordBody);
    if (wFree == null) {
      return null;
    }
    // A true let-no-escape join ("jumped-to"): LambdaLift leaves it in
    // place and Admission admits its tail jumps with zero refusals.
    Closure wCl = new Closure("jumped-to", loop.ccs(), wFree, List.copyOf(wArgs),
        wordBody, loop.typeReps(), loop.deadEnd());
    // Dispatch call: W(k0, wc, [constWp | modR,] [r0,] trailing...).
    Binder k0B = new Binder(c.mint("k0"), INT, false);
    Binder wcB = new Binder(c.mint("wc"), INT, false);
    Binder wpInitB = loopInvariantVal ? new Binder(c.mint("wpi"), WORD, false) : null;
    Binder rInitB = aff != null ? new Binder(c.mint("mri"), INT, false) : null;
    List<Arg> entryArgs = new ArrayList<>();
    entryArgs.add(var(k0B.id()));
    entryArgs.add(var(wcB.id()));
    if (wpInitB != null) {
      entryArgs.add(var(wpInitB.id()));
    }
    if (rInitB != null) {
      entryArgs.add(var(rInitB.id()));
    }
    if (r0A != null) {
      entryArgs.add(idxV);
    }
    for (int p = 0; p < h.args().size(); p++) {
      if (p != h.idxPos() && !isVoidBinder(h.args().get(p))) {
        entryArgs.add(var(h.args().get(p).id()));
      }
    }
    // The used index at entry: the raw counter for plain loops, the
    // head-bound derived index for affine loops (see Note [Affine counted
    // index]). The wrapper nests the dispatch under the prelude, so the
    // prelude binder is in scope with the exact head value.
    VarArg valIdxV = h.affine()
        ? new VarArg(h.headSpine().get(0).binder().id())
        : idxV;
    Expr fast = new App(wId, List.copyOf(entryArgs));
    if (wpInitB != null) {
      Binder v0B = new Binder(c.mint("v0"), m.valueReps(), false);
      Expr bcast = broadcastByteToWord(c, v0B, valRep, wpInitB, fast);
      fast = spliceTail(c, flatSeg, h.idxKey(), valIdxV.id(), v0B, valRep, bcast,
          new HashMap<>());
      if (fast == null) {
        return null;
      }
    }
    fast = primCase(wcB, Rep.INT,
        op("uncheckedIShiftRA#", List.of(h.lenArg(), new LitArg(intLit("3"))), INT),
        fast);
    if (h.affine()) {
      fast = primCase(k0B, Rep.INT,
          op("uncheckedIShiftRA#", List.of(valIdxV, new LitArg(intLit("3"))),
              INT),
          fast);
    } else {
      fast = primCase(k0B, Rep.INT,
          op("uncheckedIShiftRA#", List.of(idxV, new LitArg(intLit("3"))), INT),
          fast);
    }
    if (aff != null) {
      fast = buildAffineModInit(c, h, aff, valIdxV, rInitB, fast);
      if (fast == null) {
        return null;
      }
    }
    Expr dispatch = buildDispatch(c, h, valIdxV, fast);
    if (dispatch == null) {
      return null;
    }
    if (h.affine()) {
      return wrapAffineLoop(c, l, b, loop, h, List.of(new Bind(wBinder, wCl)),
          dispatch);
    }
    return wrapLoop(c, l, b, loop, h, List.of(new Bind(wBinder, wCl)), dispatch);
  }

  /**
   * Preheader setup for {@link AffineMod}: unbox {@code seed} once if boxed,
   * verify {@code |off| <= 2^60} (so {@code stride * idx + off} never wraps
   * 64-bit {@code Int#} across {@code [0, len)}), and compute {@code rInit =
   * (stride * idx + off) mod M} once with a single {@code remInt#}.
   */
  private static Expr buildAffineModInit(Ctx c, Head h, AffineMod aff,
      VarArg idxV, Binder rInitB, Expr fastCont) {
    Map<String, Ident> env = new HashMap<>();
    Binder freshUnboxW = null;
    Binder freshUnboxV = null;
    Expr freshUnboxScrut = null;
    if (aff.outerUnbox() != null) {
      freshUnboxScrut = copyNonTail(c, aff.outerUnbox().scrut(), "", idxV.id(), env);
      if (freshUnboxScrut == null) {
        return null;
      }
      freshUnboxW = new Binder(c.mint("uw"), aff.outerUnbox().binder().reps(), false);
      freshUnboxV = new Binder(c.mint("uv"), aff.unboxValB().reps(), false);
      env.put(aff.outerUnbox().binder().id().key(), freshUnboxW.id());
      env.put(aff.unboxValB().id().key(), freshUnboxV.id());
    }
    Arg offVal = remapArg(aff.offArg(), "", idxV.id(), env);
    if (offVal == null) {
      return null;
    }
    String modS = String.valueOf(aff.mod());
    Binder x0B = new Binder(c.mint("mx0"), INT, false);
    Binder rem0B = new Binder(c.mint("mrm"), INT, false);
    Binder negB = new Binder(c.mint("mng"), INT, false);
    Binder n1B = new Binder(c.mint("mn1"), INT, false);
    Binder mskB = new Binder(c.mint("mmk"), INT, false);
    Binder adjB = new Binder(c.mint("mad"), INT, false);
    Expr init = primCase(rInitB, Rep.INT,
        op("+#", List.of(var(rem0B.id()), var(adjB.id())), INT), fastCont);
    init = primCase(adjB, Rep.INT,
        op("andI#", List.of(var(mskB.id()), new LitArg(intLit(modS))), INT), init);
    init = primCase(mskB, Rep.INT,
        op("-#", List.of(new LitArg(intLit("0")), var(n1B.id())), INT), init);
    init = primCase(n1B, Rep.INT,
        op("andI#", List.of(var(negB.id()), new LitArg(intLit("1"))), INT), init);
    init = primCase(negB, Rep.INT,
        op("<#", List.of(var(rem0B.id()), new LitArg(intLit("0"))), INT), init);
    init = primCase(rem0B, Rep.INT,
        op("remInt#", List.of(var(x0B.id()), new LitArg(intLit(modS))), INT), init);
    if (aff.stride() == 1) {
      init = primCase(x0B, Rep.INT, op("+#", List.of(idxV, offVal), INT), init);
    } else {
      Binder scB = new Binder(c.mint("msc"), INT, false);
      init = primCase(x0B, Rep.INT, op("+#", List.of(var(scB.id()), offVal), INT), init);
      init = primCase(scB, Rep.INT,
          op("*#", List.of(idxV, new LitArg(intLit(String.valueOf(aff.stride())))), INT),
          init);
    }
    // Runtime guard: |offVal| <= 2^60, so stride*idx + offVal never wraps
    // 64-bit Int#. The other summand is bounded without a runtime check:
    // compile-time |stride| <= 2^20 (enforced by the *# matcher in
    // matchAffineMod) and Int buffer lengths bound |idx|, so
    // |stride * idx| stays far below 2^63 and the guarded add cannot
    // overflow.
    String maxSafe = String.valueOf(1L << 60);
    String minSafe = String.valueOf(-(1L << 60));
    Binder ltMinB = new Binder(c.mint("mlt"), INT, false);
    Binder gtMaxB = new Binder(c.mint("mgt"), INT, false);
    Binder badB = new Binder(c.mint("mbd"), INT, false);
    Expr guarded = new CaseE(
        op("orI#", List.of(var(ltMinB.id()), var(gtMaxB.id())), INT),
        badB, primAlt(Rep.INT),
        List.of(defaultAlt(h.bodyArm()), litAlt("0", init)));
    guarded = primCase(gtMaxB, Rep.INT,
        op(">#", List.of(offVal, new LitArg(intLit(maxSafe))), INT), guarded);
    guarded = primCase(ltMinB, Rep.INT,
        op("<#", List.of(offVal, new LitArg(intLit(minSafe))), INT), guarded);
    if (aff.outerUnbox() != null) {
      Alt origAlt = aff.outerUnbox().alts().get(0);
      guarded = new CaseE(freshUnboxScrut, freshUnboxW, aff.outerUnbox().altType(),
          List.of(new Alt("data", origAlt.con(), null, List.of(freshUnboxV), guarded)));
    }
    return guarded;
  }

  /** Step one modular lane: {@code dst = (base + step) >= mod ? base+step-mod : base+step}. */
  private static Expr buildModStep(Ctx c, Ident baseId, long step, long mod,
      Binder dstB, Expr cont) {
    if (step == 0) {
      return primCase(dstB, Rep.INT, new App(baseId, List.of()), cont);
    }
    String stepS = String.valueOf(step);
    String modS = String.valueOf(mod);
    Binder tB = new Binder(c.mint("mt"), INT, false);
    Binder geB = new Binder(c.mint("mge"), INT, false);
    Binder mkB = new Binder(c.mint("mmk"), INT, false);
    Binder sbB = new Binder(c.mint("msb"), INT, false);
    Expr e = primCase(dstB, Rep.INT,
        op("-#", List.of(var(tB.id()), var(sbB.id())), INT), cont);
    e = primCase(sbB, Rep.INT,
        op("andI#", List.of(var(mkB.id()), new LitArg(intLit(modS))), INT), e);
    e = primCase(mkB, Rep.INT,
        op("-#", List.of(new LitArg(intLit("0")), var(geB.id())), INT), e);
    e = primCase(geB, Rep.INT,
        op(">=#", List.of(var(tB.id()), new LitArg(intLit(modS))), INT), e);
    return primCase(tB, Rep.INT,
        op("+#", List.of(var(baseId), new LitArg(intLit(stepS))), INT), e);
  }

  /** Broadcast one byte lane {@code v0B} across all 8 bytes of {@code wpOutB}. */
  private static Expr broadcastByteToWord(Ctx c, Binder v0B, Rep valRep,
      Binder wpOutB, Expr tail) {
    Binder b0 = new Binder(c.mint("b0"), WORD, false);
    Binder s1 = new Binder(c.mint("bs1"), WORD, false);
    Binder b2 = new Binder(c.mint("b2"), WORD, false);
    Binder s2 = new Binder(c.mint("bs2"), WORD, false);
    Binder b4 = new Binder(c.mint("b4"), WORD, false);
    Binder s4 = new Binder(c.mint("bs4"), WORD, false);
    Binder mFF = new Binder(c.mint("mff"), WORD, false);
    Expr e = primCase(wpOutB, Rep.WORD,
        op("or#", List.of(var(b4.id()), var(s4.id())), WORD), tail);
    e = primCase(s4, Rep.WORD,
        op("uncheckedShiftL#", List.of(var(b4.id()), new LitArg(intLit("32"))), WORD), e);
    e = primCase(b4, Rep.WORD,
        op("or#", List.of(var(b2.id()), var(s2.id())), WORD), e);
    e = primCase(s2, Rep.WORD,
        op("uncheckedShiftL#", List.of(var(b2.id()), new LitArg(intLit("16"))), WORD), e);
    e = primCase(b2, Rep.WORD,
        op("or#", List.of(var(b0.id()), var(s1.id())), WORD), e);
    e = primCase(s1, Rep.WORD,
        op("uncheckedShiftL#", List.of(var(b0.id()), new LitArg(intLit("8"))), WORD), e);
    if (valRep == Rep.INT) {
      Binder w0 = new Binder(c.mint("w0"), WORD, false);
      e = primCase(b0, Rep.WORD,
          op("and#", List.of(var(w0.id()), var(mFF.id())), WORD), e);
      e = primCase(w0, Rep.WORD,
          op("int2Word#", List.of(var(v0B.id())), WORD), e);
    } else {
      e = primCase(b0, Rep.WORD,
          op("and#", List.of(var(v0B.id()), var(mFF.id())), WORD), e);
    }
    return primCase(mFF, Rep.WORD,
        op("int2Word#", List.of(new LitArg(intLit("255"))), WORD), e);
  }

  /** Word-loop body for fills: 8 lanes, one coalesced store, scalar epilogue. */
  private static Expr buildFillWord(Ctx c, Ident loopId, Head h, FMatch m,
      AffineMod aff, Expr flatSeg, Binder constWpA, Binder modRA, Ident wId,
      Binder kA, Binder wcA, Binder r0A, List<Binder> trailA) {
    Arg bufArg = m.plusAddr() ? m.baseArg() : m.bufArg();
    // Step tail: W(k+1, wc, [constWp | rNext,] [r0+8,] trailing...).
    Binder kB = new Binder(c.mint("k"), INT, false);
    Binder rNextB = modRA != null ? new Binder(c.mint("mrn"), INT, false) : null;
    Binder r0nB = r0A != null ? new Binder(c.mint("r"), INT, false) : null;
    List<Arg> stepArgs = new ArrayList<>();
    stepArgs.add(var(kB.id()));
    stepArgs.add(var(wcA.id()));
    if (constWpA != null) {
      stepArgs.add(var(constWpA.id()));
    }
    if (rNextB != null) {
      stepArgs.add(var(rNextB.id()));
    }
    if (r0nB != null) {
      stepArgs.add(var(r0nB.id()));
    }
    for (Binder t : trailA) {
      stepArgs.add(var(t.id()));
    }
    Expr stepTail = new App(wId, List.copyOf(stepArgs));
    if (r0nB != null) {
      // See Note [Affine counted index]: one word covers 8 derived bytes,
      // hence 8 raw steps.
      stepTail = primCase(r0nB, Rep.INT,
          op("+#", List.of(var(r0A.id()), new LitArg(intLit("8"))), INT),
          stepTail);
    }
    Expr step = primCase(kB, Rep.INT,
        op("+#", List.of(var(kA.id()), new LitArg(intLit("1"))), INT), stepTail);
    // Store the packed word.
    Binder wpB = constWpA != null ? constWpA : new Binder(c.mint("wp"), WORD, false);
    Arg stateV = mapState(c, h, m, trailA);
    if (stateV == null) {
      return null;
    }
    // Word stores declare zero result lanes (the VOID State# lane is elided
    // by the frontend convention); the case keeps the scalar (##) data alt.
    String storeOp = m.addr() ? "writeWordOffAddr#" : "writeWordArray#";
    Expr store = new CaseE(
        op(storeOp, List.of(bufArg, var(kA.id()), var(wpB.id()), stateV), EMPTY_REPS),
        new Binder(c.mint("s"), EMPTY_REPS, false), m.multiAlt(),
        List.of(new Alt("data", m.tupleCon(), null, List.of(), step)));
    Expr word;
    if (constWpA != null) {
      word = store;
    } else if (aff != null && modRA != null && rNextB != null) {
      // Parallel depth-1 offsets from modRA: every lane j=1..7 and rNext
      // depends directly on modRA (critical path = 1 step instead of 8 serial
      // steps), exploiting superscalar ILP across all 8 lanes.
      List<Binder> vB = new ArrayList<>();
      vB.add(modRA);
      for (int j = 1; j < 8; j++) {
        vB.add(new Binder(c.mint("v"), INT, false));
      }
      long step8 = (8L * aff.stride()) % aff.mod();
      Expr afterPack = buildModStep(c, modRA.id(), step8, aff.mod(), rNextB, store);
      Expr pack = buildPack(c, vB, INT, aff.mod() <= 256, wpB, afterPack);
      if (pack == null) {
        return null;
      }
      Expr lanes = pack;
      for (int j = 7; j >= 1; j--) {
        long stepJ = ((long) j * aff.stride()) % aff.mod();
        lanes = buildModStep(c, modRA.id(), stepJ, aff.mod(), vB.get(j), lanes);
      }
      word = lanes;
    } else {
      // Straight-line 8-lane unroll: flatSeg has exactly 1 tail leaf and zero
      // nested joins, so spliceTail emits a linear chain of primitive ALU
      // cases that stays 100% inside W's single JVM goto loop.
      Rep valRep = m.valueReps().get(0);
      Binder laneB = new Binder(c.mint("lane"), INT, false);
      List<Binder> vB = new ArrayList<>();
      for (int j = 0; j < 8; j++) {
        vB.add(new Binder(c.mint("v"), m.valueReps(), false));
      }
      Expr pack = buildPack(c, vB, m.valueReps(), false, wpB, store);
      if (pack == null) {
        return null;
      }
      Expr lanes = pack;
      for (int j = 7; j >= 1; j--) {
        Binder lB = new Binder(c.mint("l"), INT, false);
        Expr inlined = spliceTail(c, flatSeg, h.idxKey(), lB.id(), vB.get(j),
            valRep, lanes, new HashMap<>());
        if (inlined == null) {
          return null;
        }
        lanes = primCase(lB, Rep.INT,
            op("+#", List.of(var(laneB.id()), new LitArg(intLit(String.valueOf(j)))),
                INT),
            inlined);
      }
      Expr inlined0 = spliceTail(c, flatSeg, h.idxKey(), laneB.id(), vB.get(0),
          valRep, lanes, new HashMap<>());
      if (inlined0 == null) {
        return null;
      }
      word = primCase(laneB, Rep.INT,
          op("uncheckedIShiftL#", List.of(var(kA.id()), new LitArg(intLit("3"))),
              INT),
          inlined0);
    }
    // Loop head with scalar epilogue.
    Binder baseB = new Binder(c.mint("base"), INT, false);
    Binder geB = new Binder(c.mint("ge"), INT, false);
    List<Arg> epiArgs = new ArrayList<>();
    for (int p = 0; p < h.args().size(); p++) {
      if (isVoidBinder(h.args().get(p))) {
        epiArgs.add(var(c.voidIdent));
      } else if (p == h.idxPos()) {
        // Plain loops resume at wc*8; affine loops resume at the threaded
        // raw counter (see Note [Affine counted index]).
        epiArgs.add(r0A != null ? var(r0A.id()) : var(baseB.id()));
      } else {
        epiArgs.add(var(trailFor(trailA, h, -1, p).id()));
      }
    }
    Expr epiTail = new App(loopId, List.copyOf(epiArgs));
    Expr epi = r0A != null ? epiTail : primCase(baseB, Rep.INT,
        op("uncheckedIShiftL#",
            List.of(var(wcA.id()), new LitArg(intLit("3"))), INT),
        epiTail);
    return new CaseE(op(">=#", List.of(var(kA.id()), var(wcA.id())), INT), geB,
        primAlt(Rep.INT), List.of(defaultAlt(word), litAlt("1", epi)));
  }

  /** Count zero-arg {@code App} / {@code LitE} tail leaves. */
  private static int countTailLeaves(Expr e) {
    if (e instanceof CaseE ce) {
      int sum = 0;
      for (Alt a : ce.alts()) {
        sum += countTailLeaves(a.rhs());
      }
      return sum;
    }
    if (e instanceof LetE l) {
      return countTailLeaves(l.body());
    }
    if (e instanceof TickE t) {
      return countTailLeaves(t.body());
    }
    if ((e instanceof App a && a.args().isEmpty()) || e instanceof LitE) {
      return 1;
    }
    return 99;
  }

  private static boolean hasUnsafeDivOp(Expr e) {
    if (e instanceof OpE o) {
      if (!F_DIV_OPS.contains(o.op().name())) {
        return false;
      }
      if (o.args().size() < 2) {
        return true;
      }
      long d = intLitValue(o.args().get(1), 0);
      return d == 0 || d == -1;
    }
    if (e instanceof CaseE ce) {
      if (hasUnsafeDivOp(ce.scrut())) {
        return true;
      }
      for (Alt a : ce.alts()) {
        if (hasUnsafeDivOp(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && hasUnsafeDivOp(cl.body())) {
          return true;
        }
      }
      return hasUnsafeDivOp(l.body());
    }
    if (e instanceof TickE t) {
      return hasUnsafeDivOp(t.body());
    }
    return false;
  }

  /**
   * If-convert any multi-arm primitive {@link CaseE} inside a validated fill
   * value segment into straight-line branchless bit-mask selects so the
   * resulting expression has a single tail leaf and zero nested {@code LetE}
   * joins (keeping all 8 unrolled lanes inside one JVM {@code goto} loop).
   */
  private static Expr ifConvertToSingleTail(Ctx c, Expr e, Rep valRep) {
    if ((e instanceof App a && a.args().isEmpty()) || e instanceof LitE) {
      return e;
    }
    if (e instanceof TickE t) {
      Expr b = ifConvertToSingleTail(c, t.body(), valRep);
      return b == null ? null : new TickE(t.tick(), b);
    }
    if (e instanceof CaseE ce) {
      if (ce.alts().size() == 1) {
        Alt a0 = ce.alts().get(0);
        Expr rhs = ifConvertToSingleTail(c, a0.rhs(), valRep);
        if (rhs == null) {
          return null;
        }
        return new CaseE(ce.scrut(), ce.binder(), ce.altType(),
            List.of(new Alt(a0.c(), a0.con(), a0.lit(), a0.binders(), rhs)));
      }
      if (!"prim".equals(ce.altType().t()) || ce.binder().reps().size() != 1) {
        return null;
      }
      Rep sRep = ce.binder().reps().get(0);
      if ((sRep != Rep.INT && sRep != Rep.WORD)
          || (valRep != Rep.INT && valRep != Rep.WORD)) {
        return null;
      }
      Alt defAlt = null;
      List<Alt> litAlts = new ArrayList<>();
      for (Alt a : ce.alts()) {
        if (!a.binders().isEmpty() || hasUnsafeDivOp(a.rhs())) {
          return null;
        }
        if ("default".equals(a.c())) {
          if (defAlt != null) {
            return null;
          }
          defAlt = a;
        } else if ("lit".equals(a.c()) && a.lit() != null
            && "number".equals(a.lit().kind())) {
          litAlts.add(a);
        } else {
          return null;
        }
      }
      if (defAlt == null || litAlts.isEmpty()) {
        return null;
      }
      Expr defFlat = ifConvertToSingleTail(c, defAlt.rhs(), valRep);
      if (defFlat == null) {
        return null;
      }
      List<Expr> litFlats = new ArrayList<>();
      for (Alt a : litAlts) {
        Expr lf = ifConvertToSingleTail(c, a.rhs(), valRep);
        if (lf == null) {
          return null;
        }
        litFlats.add(lf);
      }
      List<Rep> vReps = List.of(valRep);
      List<Binder> resBinders = new ArrayList<>();
      resBinders.add(new Binder(c.mint("iv"), vReps, false));
      for (int i = 0; i < litAlts.size(); i++) {
        resBinders.add(new Binder(c.mint("iv"), vReps, false));
      }
      Expr chain = new App(resBinders.get(litAlts.size()).id(), List.of());
      String eqOp = sRep == Rep.INT ? "==#" : "eqWord#";
      for (int i = litAlts.size() - 1; i >= 0; i--) {
        Binder prevB = resBinders.get(i);
        Binder nextB = resBinders.get(i + 1);
        Binder armB = new Binder(c.mint("ia"), vReps, false);
        Binder eqB = new Binder(c.mint("ieq"), INT, false);
        Binder maskI = new Binder(c.mint("imk"), INT, false);
        Binder diffB = new Binder(c.mint("idf"), vReps, false);
        Binder mskdB = new Binder(c.mint("ims"), vReps, false);
        Expr sel;
        if (valRep == Rep.INT) {
          sel = primCase(nextB, Rep.INT,
              op("xorI#", List.of(var(prevB.id()), var(mskdB.id())), INT), chain);
          sel = primCase(mskdB, Rep.INT,
              op("andI#", List.of(var(diffB.id()), var(maskI.id())), INT), sel);
          sel = primCase(diffB, Rep.INT,
              op("xorI#", List.of(var(armB.id()), var(prevB.id())), INT), sel);
        } else {
          Binder maskW = new Binder(c.mint("imw"), WORD, false);
          sel = primCase(nextB, Rep.WORD,
              op("xor#", List.of(var(prevB.id()), var(mskdB.id())), WORD), chain);
          sel = primCase(mskdB, Rep.WORD,
              op("and#", List.of(var(diffB.id()), var(maskW.id())), WORD), sel);
          sel = primCase(diffB, Rep.WORD,
              op("xor#", List.of(var(armB.id()), var(prevB.id())), WORD), sel);
          sel = primCase(maskW, Rep.WORD,
              op("int2Word#", List.of(var(maskI.id())), WORD), sel);
        }
        sel = primCase(maskI, Rep.INT,
            op("-#", List.of(new LitArg(intLit("0")), var(eqB.id())), INT), sel);
        sel = primCase(eqB, Rep.INT,
            op(eqOp, List.of(var(ce.binder().id()), new LitArg(litAlts.get(i).lit())),
                INT),
            sel);
        chain = spliceTail(c, litFlats.get(i), "", ce.binder().id(), armB, valRep,
            sel, new HashMap<>());
        if (chain == null) {
          return null;
        }
      }
      Expr full = spliceTail(c, defFlat, "", ce.binder().id(), resBinders.get(0),
          valRep, chain, new HashMap<>());
      if (full == null) {
        return null;
      }
      return new CaseE(ce.scrut(), ce.binder(), ce.altType(),
          List.of(defaultAlt(full)));
    }
    return null;
  }

  /**
   * Rewrite a tail-position expression so every tail leaf jumps to the lane
   * join: zero-arg {@code App(v,[])} becomes {@code App(cjId,[v,voids])} and
   * {@code LitE(lit)} becomes {@code App(cjId,[lit,voids])}. Intermediate
   * scrutinees and let bindings are copied (renamed) without jumping.
   */
  private static Expr jumpTail(Ctx c, Expr e, String idxKey, Ident laneIdx,
      Ident cjId, Map<String, Ident> env) {
    if (e instanceof CaseE ce) {
      Expr scrut = copyNonTail(c, ce.scrut(), idxKey, laneIdx, env);
      if (scrut == null) {
        return null;
      }
      Binder freshBinder =
          new Binder(c.mint("c"), ce.binder().reps(), false);
      Map<String, Ident> inner = new HashMap<>(env);
      inner.put(ce.binder().id().key(), freshBinder.id());
      List<Alt> alts = new ArrayList<>();
      for (Alt a : ce.alts()) {
        Map<String, Ident> altEnv = new HashMap<>(inner);
        List<Binder> freshAlt = new ArrayList<>();
        for (Binder ab : a.binders()) {
          Binder fb = new Binder(c.mint("a"), ab.reps(), false);
          altEnv.put(ab.id().key(), fb.id());
          freshAlt.add(fb);
        }
        Expr rhs = jumpTail(c, a.rhs(), idxKey, laneIdx, cjId, altEnv);
        if (rhs == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(freshAlt), rhs));
      }
      return new CaseE(scrut, freshBinder, ce.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, Ident> groupFresh = new HashMap<>();
      for (Bind b : l.binds()) {
        groupFresh.put(b.binder().id().key(), c.mint("b"));
      }
      Map<String, Ident> rhsEnv = new HashMap<>(env);
      if (l.rec()) {
        rhsEnv.putAll(groupFresh);
      }
      List<Bind> freshBinds = new ArrayList<>();
      for (Bind b : l.binds()) {
        Binder fb = new Binder(groupFresh.get(b.binder().id().key()),
            b.binder().reps(), false);
        Rhs rhs = copyNonTailRhs(c, b.rhs(), idxKey, laneIdx, rhsEnv);
        if (rhs == null) {
          return null;
        }
        freshBinds.add(new Bind(fb, rhs));
      }
      Map<String, Ident> bodyEnv = new HashMap<>(env);
      bodyEnv.putAll(groupFresh);
      Expr body = jumpTail(c, l.body(), idxKey, laneIdx, cjId, bodyEnv);
      if (body == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(freshBinds), body);
    }
    if (e instanceof TickE t) {
      Expr body = jumpTail(c, t.body(), idxKey, laneIdx, cjId, env);
      if (body == null) {
        return null;
      }
      return new TickE(t.tick(), body);
    }
    if (e instanceof App a && a.args().isEmpty()) {
      Ident fun = remapIdent(a.fun(), idxKey, laneIdx, env);
      return new App(cjId, List.of(new VarArg(fun)));
    }
    if (e instanceof LitE le) {
      return new App(cjId, List.of(new LitArg(le.lit())));
    }
    return null;
  }

  /**
   * Splice the lane continuation at every tail of a tail-position
   * expression. Tails are the zero-arg {@code App(v,[])} / {@code LitE}
   * leaves produced by {@link #transformTails}; intermediate scrutinees
   * and let bindings are copied (renamed) without splicing.
   */
  private static Expr spliceTail(Ctx c, Expr e, String idxKey, Ident laneIdx,
      Binder vB, Rep rep, Expr cont, Map<String, Ident> env) {
    if (e instanceof CaseE ce) {
      Expr scrut = copyNonTail(c, ce.scrut(), idxKey, laneIdx, env);
      if (scrut == null) {
        return null;
      }
      Binder freshBinder =
          new Binder(c.mint("c"), ce.binder().reps(), false);
      Map<String, Ident> inner = new HashMap<>(env);
      inner.put(ce.binder().id().key(), freshBinder.id());
      List<Alt> alts = new ArrayList<>();
      for (Alt a : ce.alts()) {
        Map<String, Ident> altEnv = new HashMap<>(inner);
        List<Binder> freshAlt = new ArrayList<>();
        for (Binder ab : a.binders()) {
          Binder fb = new Binder(c.mint("a"), ab.reps(), false);
          altEnv.put(ab.id().key(), fb.id());
          freshAlt.add(fb);
        }
        Expr rhs = spliceTail(c, a.rhs(), idxKey, laneIdx, vB, rep, cont, altEnv);
        if (rhs == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(freshAlt), rhs));
      }
      return new CaseE(scrut, freshBinder, ce.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // Binds are non-tail helpers; only the body is in tail position.
      Map<String, Ident> groupFresh = new HashMap<>();
      for (Bind b : l.binds()) {
        groupFresh.put(b.binder().id().key(),
            c.mint("b"));
      }
      Map<String, Ident> rhsEnv = new HashMap<>(env);
      if (l.rec()) {
        rhsEnv.putAll(groupFresh);
      }
      List<Bind> freshBinds = new ArrayList<>();
      for (Bind b : l.binds()) {
        Binder fb = new Binder(groupFresh.get(b.binder().id().key()),
            b.binder().reps(), false);
        Rhs rhs = copyNonTailRhs(c, b.rhs(), idxKey, laneIdx, rhsEnv);
        if (rhs == null) {
          return null;
        }
        freshBinds.add(new Bind(fb, rhs));
      }
      Map<String, Ident> bodyEnv = new HashMap<>(env);
      bodyEnv.putAll(groupFresh);
      Expr body = spliceTail(c, l.body(), idxKey, laneIdx, vB, rep, cont, bodyEnv);
      if (body == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(freshBinds), body);
    }
    if (e instanceof TickE t) {
      Expr body = spliceTail(c, t.body(), idxKey, laneIdx, vB, rep, cont, env);
      if (body == null) {
        return null;
      }
      return new TickE(t.tick(), body);
    }
    if (e instanceof App a && a.args().isEmpty()) {
      Expr leaf = copyNonTail(c, e, idxKey, laneIdx, env);
      if (leaf == null) {
        return null;
      }
      return primCase(vB, rep, leaf, cont);
    }
    if (e instanceof LitE) {
      return primCase(vB, rep, e, cont);
    }
    return null;
  }

  /** Copy a non-tail expression with fresh binders and index substitution. */
  private static Expr copyNonTail(Ctx c, Expr e, String idxKey, Ident laneIdx,
      Map<String, Ident> env) {
    if (e instanceof App a) {
      Ident fun = remapIdent(a.fun(), idxKey, laneIdx, env);
      List<Arg> args = new ArrayList<>();
      for (Arg arg : a.args()) {
        Arg r = remapArg(arg, idxKey, laneIdx, env);
        if (r == null) {
          return null;
        }
        args.add(r);
      }
      return new App(fun, List.copyOf(args));
    }
    if (e instanceof ConE ce) {
      List<Arg> args = new ArrayList<>();
      for (Arg arg : ce.args()) {
        Arg r = remapArg(arg, idxKey, laneIdx, env);
        if (r == null) {
          return null;
        }
        args.add(r);
      }
      return new ConE(ce.con(), List.copyOf(args), ce.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> args = new ArrayList<>();
      for (Arg arg : o.args()) {
        Arg r = remapArg(arg, idxKey, laneIdx, env);
        if (r == null) {
          return null;
        }
        args.add(r);
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof LitE) {
      return e;
    }
    if (e instanceof CaseE ce) {
      Expr scrut = copyNonTail(c, ce.scrut(), idxKey, laneIdx, env);
      if (scrut == null) {
        return null;
      }
      Binder fb = new Binder(c.mint("c"), ce.binder().reps(), false);
      Map<String, Ident> inner = new HashMap<>(env);
      inner.put(ce.binder().id().key(), fb.id());
      List<Alt> alts = new ArrayList<>();
      for (Alt a : ce.alts()) {
        Map<String, Ident> altEnv = new HashMap<>(inner);
        List<Binder> freshAlt = new ArrayList<>();
        for (Binder ab : a.binders()) {
          Binder fab = new Binder(c.mint("a"), ab.reps(), false);
          altEnv.put(ab.id().key(), fab.id());
          freshAlt.add(fab);
        }
        Expr rhs = copyNonTail(c, a.rhs(), idxKey, laneIdx, altEnv);
        if (rhs == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(freshAlt), rhs));
      }
      return new CaseE(scrut, fb, ce.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, Ident> groupFresh = new HashMap<>();
      for (Bind b : l.binds()) {
        groupFresh.put(b.binder().id().key(), c.mint("b"));
      }
      Map<String, Ident> rhsEnv = new HashMap<>(env);
      if (l.rec()) {
        rhsEnv.putAll(groupFresh);
      }
      List<Bind> freshBinds = new ArrayList<>();
      for (Bind b : l.binds()) {
        Binder fb = new Binder(groupFresh.get(b.binder().id().key()),
            b.binder().reps(), false);
        Rhs rhs = copyNonTailRhs(c, b.rhs(), idxKey, laneIdx, rhsEnv);
        if (rhs == null) {
          return null;
        }
        freshBinds.add(new Bind(fb, rhs));
      }
      Map<String, Ident> bodyEnv = new HashMap<>(env);
      bodyEnv.putAll(groupFresh);
      Expr body = copyNonTail(c, l.body(), idxKey, laneIdx, bodyEnv);
      if (body == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(freshBinds), body);
    }
    if (e instanceof TickE t) {
      Expr body = copyNonTail(c, t.body(), idxKey, laneIdx, env);
      if (body == null) {
        return null;
      }
      return new TickE(t.tick(), body);
    }
    return null;
  }

  private static Rhs copyNonTailRhs(Ctx c, Rhs rhs, String idxKey, Ident laneIdx,
      Map<String, Ident> env) {
    if (rhs instanceof Closure cl) {
      Map<String, Ident> inner = new HashMap<>(env);
      List<Binder> freshArgs = new ArrayList<>();
      for (Binder a : cl.args()) {
        Binder fa = new Binder(c.mint("p"), a.reps(), false);
        inner.put(a.id().key(), fa.id());
        freshArgs.add(fa);
      }
      List<Ident> freshFree = new ArrayList<>();
      for (Ident f : cl.free()) {
        freshFree.add(remapIdent(f, idxKey, laneIdx, env));
      }
      Expr body = copyNonTail(c, cl.body(), idxKey, laneIdx, inner);
      if (body == null) {
        return null;
      }
      return new Closure(cl.update(), cl.ccs(), List.copyOf(freshFree),
          List.copyOf(freshArgs), body, cl.typeReps(), cl.deadEnd());
    }
    if (rhs instanceof ConRhs cr) {
      List<Arg> args = new ArrayList<>();
      for (Arg arg : cr.args()) {
        Arg r = remapArg(arg, idxKey, laneIdx, env);
        if (r == null) {
          return null;
        }
        args.add(r);
      }
      return new ConRhs(cr.ccs(), cr.con(), List.copyOf(args), cr.ticks());
    }
    return null;
  }

  private static Ident remapIdent(Ident id, String idxKey, Ident laneIdx,
      Map<String, Ident> env) {
    Ident mapped = env.get(id.key());
    if (mapped != null) {
      return mapped;
    }
    if (id.key().equals(idxKey)) {
      return laneIdx;
    }
    return id;
  }

  private static Arg remapArg(Arg arg, String idxKey, Ident laneIdx,
      Map<String, Ident> env) {
    if (arg instanceof VarArg v) {
      return new VarArg(remapIdent(v.id(), idxKey, laneIdx, env));
    }
    if (arg instanceof LitArg) {
      return arg;
    }
    return null;
  }

  /**
   * Map the scalar join's write-state argument into the word loop: loop
   * trailing parameters map to their word-loop counterparts, externals and
   * other loop-invariant values are shared verbatim.
   */
  private static Arg mapState(Ctx c, Head h, FMatch m, List<Binder> trailA) {
    Arg st = m.writeState();
    if (st instanceof LitArg) {
      return st;
    }
    if (!(st instanceof VarArg v)) {
      return null;
    }
    String key = v.id().key();
    for (int p = 0; p < h.args().size(); p++) {
      if (h.args().get(p).id().key().equals(key)) {
        if (isVoidBinder(h.args().get(p))) {
          return var(c.voidIdent);
        }
        return var(trailFor(trailA, h, -1, p).id());
      }
    }
    if (m.chainBinders().contains(key)) {
      return null;
    }
    return st;
  }

  /**
   * Pack 8 byte values into one little-endian word via a balanced binary OR
   * tree (depth 3 instead of 7): {@code ((b0|(b1<<8)) | ((b2<<16)|(b3<<24))) |
   * (((b4<<32)|(b5<<40)) | ((b6<<48)|(b7<<56)))}.
   */
  private static Expr buildPack(Ctx c, List<Binder> vB, List<Rep> valueReps,
      boolean knownByteBounded, Binder wpB, Expr tail) {
    Binder mFF = knownByteBounded ? null : new Binder(c.mint("mff"), WORD, false);
    List<Binder> pB = new ArrayList<>();
    List<Binder> sB = new ArrayList<>();
    for (int j = 0; j < 8; j++) {
      pB.add(new Binder(c.mint("p"), WORD, false));
      if (j > 0) {
        sB.add(new Binder(c.mint("s"), WORD, false));
      }
    }
    Binder t01 = new Binder(c.mint("q"), WORD, false);
    Binder t23 = new Binder(c.mint("q"), WORD, false);
    Binder t45 = new Binder(c.mint("q"), WORD, false);
    Binder t67 = new Binder(c.mint("q"), WORD, false);
    Binder t03 = new Binder(c.mint("q"), WORD, false);
    Binder t47 = new Binder(c.mint("q"), WORD, false);
    Expr e = tail;
    e = primCase(wpB, Rep.WORD,
        op("or#", List.of(var(t03.id()), var(t47.id())), WORD), e);
    e = primCase(t47, Rep.WORD,
        op("or#", List.of(var(t45.id()), var(t67.id())), WORD), e);
    e = primCase(t03, Rep.WORD,
        op("or#", List.of(var(t01.id()), var(t23.id())), WORD), e);
    e = primCase(t67, Rep.WORD,
        op("or#", List.of(var(sB.get(5).id()), var(sB.get(6).id())), WORD), e);
    e = primCase(t45, Rep.WORD,
        op("or#", List.of(var(sB.get(3).id()), var(sB.get(4).id())), WORD), e);
    e = primCase(t23, Rep.WORD,
        op("or#", List.of(var(sB.get(1).id()), var(sB.get(2).id())), WORD), e);
    e = primCase(t01, Rep.WORD,
        op("or#", List.of(var(pB.get(0).id()), var(sB.get(0).id())), WORD), e);
    for (int j = 7; j >= 1; j--) {
      e = primCase(sB.get(j - 1), Rep.WORD,
          op("uncheckedShiftL#",
              List.of(var(pB.get(j).id()), new LitArg(intLit(String.valueOf(8 * j)))),
                  WORD),
          e);
    }
    for (int j = 7; j >= 0; j--) {
      if (valueReps.equals(INT)) {
        if (knownByteBounded) {
          e = primCase(pB.get(j), Rep.WORD,
              op("int2Word#", List.of(var(vB.get(j).id())), WORD), e);
        } else {
          Binder wB = new Binder(c.mint("w"), WORD, false);
          e = primCase(pB.get(j), Rep.WORD,
              op("and#", List.of(var(wB.id()), var(mFF.id())), WORD), e);
          e = primCase(wB, Rep.WORD,
              op("int2Word#", List.of(var(vB.get(j).id())), WORD), e);
        }
      } else {
        if (knownByteBounded) {
          e = primCase(pB.get(j), Rep.WORD, new App(vB.get(j).id(), List.of()), e);
        } else {
          e = primCase(pB.get(j), Rep.WORD,
              op("and#", List.of(var(vB.get(j).id()), var(mFF.id())), WORD), e);
        }
      }
    }
    if (mFF != null) {
      e = primCase(mFF, Rep.WORD,
          op("int2Word#", List.of(new LitArg(intLit("255"))), WORD), e);
    }
    return e;
  }

  private static Binder trailFor(List<Binder> trailA, Head h, int accPos, int p) {
    int ti = 0;
    for (int q = 0; q < h.args().size(); q++) {
      if (q != h.idxPos() && q != accPos && !isVoidBinder(h.args().get(q))) {
        if (q == p) {
          return trailA.get(ti);
        }
        ti++;
      }
    }
    throw new IllegalStateException("no trailing binder for " + p);
  }

  // ------------------------------------------------------------ free lists

  /** Collect {@code VarArg}/{@code App.fun} references in order of appearance. */
  private static void collectRefs(Expr e, Map<String, Ident> out) {
    if (e instanceof App a) {
      out.putIfAbsent(a.fun().key(), a.fun());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          out.putIfAbsent(v.id().key(), v.id());
        }
      }
    } else if (e instanceof ConE ce) {
      out.putIfAbsent(ce.con().key(), ce.con());
      for (Arg arg : ce.args()) {
        if (arg instanceof VarArg v) {
          out.putIfAbsent(v.id().key(), v.id());
        }
      }
    } else if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          out.putIfAbsent(v.id().key(), v.id());
        }
      }
    } else if (e instanceof CaseE ce) {
      collectRefs(ce.scrut(), out);
      for (Alt a : ce.alts()) {
        collectRefs(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          for (Ident f : cl.free()) {
            out.putIfAbsent(f.key(), f);
          }
          collectRefs(cl.body(), out);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg v) {
              out.putIfAbsent(v.id().key(), v.id());
            }
          }
        }
      }
      collectRefs(l.body(), out);
    } else if (e instanceof TickE t) {
      collectRefs(t.body(), out);
    }
  }

  /**
   * Compute the exact {@code free} list for a synthesized closure: every
   * referenced ident that is neither bound inside, nor a parameter, nor a
   * top-level or external name. Returns null when a reference resolves to
   * none of the caller's known scopes (fail closed).
   */
  private static List<Ident> computeFree(Ctx c, Closure loop, Head h,
      Set<String> groupKeys, List<Binder> params, Expr body) {
    Map<String, Ident> refs = new LinkedHashMap<>();
    collectRefs(body, refs);
    Set<String> inner = new HashSet<>();
    for (Binder p : params) {
      inner.add(p.id().key());
    }
    collectBoundKeys(body, inner);
    Set<String> allowed = new HashSet<>();
    for (Binder a : h.args()) {
      allowed.add(a.id().key());
    }
    allowed.add(h.exitBinderKey());
    allowed.add(h.loopKey());
    allowed.addAll(h.peeledKeys());
    for (Ident f : loop.free()) {
      allowed.add(f.key());
    }
    allowed.addAll(groupKeys);
    List<Ident> free = new ArrayList<>();
    for (Map.Entry<String, Ident> e : refs.entrySet()) {
      String k = e.getKey();
      if (inner.contains(k)) {
        continue;
      }
      if (c.topKeys.contains(k) || c.extKeys.contains(k)) {
        continue;
      }
      if (!allowed.contains(k)) {
        return null;
      }
      free.add(e.getValue());
    }
    return List.copyOf(free);
  }

  /**
   * Validate one scalar byte load against the counted index, accepting the
   * array-direct and {@code plusAddr#}-composed address shapes.
   */
  private static LoadParsed parseLoad(OpE op, CaseE ce, Head h,
      Set<String> shadow, Map<String, String> plusBases,
      Map<String, Arg> plusBaseArgs) {
    String on = op.op().name();
    // B2: AsInt readers are refused (they read a full 8-byte Int64 lane,
    // never a single byte); only the plain 1-byte shapes below match.
    String shape = on;
    if (shape.equals("indexWord8Array#")) {
      if (op.args().size() != 2 || !(op.args().get(0) instanceof VarArg vb)
          || !(op.args().get(1) instanceof VarArg vi)) {
        return null;
      }
      if (!vi.id().key().equals(h.idxKey()) || shadow.contains(h.idxKey())) {
        return null;
      }
      if (shadow.contains(vb.id().key())) {
        return null;
      }
      return new LoadParsed(vb.id().key(), op.args().get(0), null, false, null,
          null, false);
    }
    if (shape.equals("readWord8Array#") || shape.equals("readWord8OffAddr#")) {
      if (op.args().size() != 3 || !(op.args().get(0) instanceof VarArg vb)
          || (!(op.args().get(2) instanceof VarArg)
              && !(op.args().get(2) instanceof LitArg))) {
        return null;
      }
      Arg off = op.args().get(1);
      Arg state = op.args().get(2);
      // A direct buffer operand must not be rebound in the chain. A
      // plusAddr# result pointer is chain-bound by construction (its case
      // precedes the load) and is validated against plusBases below instead.
      if (shadow.contains(vb.id().key()) && !plusBases.containsKey(vb.id().key())) {
        return null;
      }
      if (shape.equals("readWord8Array#")) {
        if (!(off instanceof VarArg vo) || !vo.id().key().equals(h.idxKey())
            || shadow.contains(h.idxKey())) {
          return null;
        }
        return new LoadParsed(vb.id().key(), op.args().get(0), state, false,
            null, null, true);
      }
      // Address shape: (plusAddr# base idx, 0) or (base, idx).
      if (off instanceof LitArg && isIntLit(off, "0")) {
        String base = plusBases.get(vb.id().key());
        Arg baseArg = plusBaseArgs.get(vb.id().key());
        if (base == null || baseArg == null) {
          return null;
        }
        return new LoadParsed(vb.id().key(), op.args().get(0), state, true,
            base, baseArg, true);
      }
      if (off instanceof VarArg vo && vo.id().key().equals(h.idxKey())
          && !shadow.contains(h.idxKey())) {
        return new LoadParsed(vb.id().key(), op.args().get(0), state, false,
            null, null, true);
      }
      return null;
    }
    return null;
  }

  // ------------------------------------------------------------ join-point counted unroll (Wave 34Z)

  /**
   * Wave 34Z join-point counted-loop unroll ({@code "join-counted-unroll"}).
   *
   * <p>Recognizes the GHC exitification shape of a counted strict loop with a
   * peeled last iteration: a single-binding recursive {@code let} worker
   * {@code W(i :: Int#, acc)} whose body is a common effect prefix (bounds
   * guards, one {@code readWord8OffAddr#} load, {@code touch#}) ending in a
   * switch dispatch {@code case i of L -> EXIT; _ -> FOLD}, where {@code FOLD}
   * folds the loaded byte into {@code acc} and tail-calls {@code W(i + 1,
   * acc')} and {@code EXIT} is a single call {@code E(...)} to an exit join
   * bound outside this nest (which folds the final byte and continues the
   * outer loop).
   *
   * <p>When the single entry call in the nest body passes a literal start
   * index {@code i0 <= L} with trip count {@code T = L - i0 + 1 <= 64}, the
   * rule replaces the entry call with {@code T} straight-line copies of the
   * effect prefix (guards, loads, touches replicated verbatim with the same
   * addresses, values, and error continuations, in the same order), each
   * non-final copy continuing with its fold and the final copy continuing
   * with the exit call, and drops the now-unreachable worker bind. The
   * dispatch, the per-iteration join calls, and the index recomputation
   * disappear; every load, guard, touch, and error edge is preserved
   * bit-for-bit.
   *
   * <p>Soundness argument. The reference terminates exactly when the start
   * index reaches {@code L} from below (the index provably advances by one
   * per iteration, see the increment gate below), which the trip-count gate
   * requires; divergent starts ({@code i0 > L}) are refused. Every unrolled
   * copy performs exactly the reference iteration's effects with exactly the
   * reference values (index equality follows by induction from the
   * increment proof; the accumulator threads the reference fold results
   * through the same case binders). Error arms are replicated verbatim, so
   * out-of-bounds behavior (including {@code HasCallStack} payloads, which
   * take the same computed index argument) fires at the same iteration with
   * the same values. Ticks anywhere in the worker refuse the site (no
   * profiling-count change), as do non-atomic entry arguments, shadowed
   * worker/exit keys, and any callee bound inside the nest that is neither
   * substituted nor freshened per copy.
   *
   * <p>Note [Join unroll in-nest references]
   * ----------------------------------------
   * The copier substitutes three keys per iteration (the index and
   * accumulator formals and the dispatch binder, mapped to the iteration's
   * literal, the threaded value, and the same literal) and freshens every
   * other binder under the body to a per-copy ident. Two gates keep that
   * mapping exact, and both fail closed:
   * <ol>
   *   <li>The callee gate allows an in-nest-bound call head only when the
   *       head is the worker itself or a substituted/freshened key; any
   *       other in-nest callee would be copied verbatim into a scope where
   *       its binder is gone. Anything else refuses.</li>
   *   <li>No binder key may be bound twice under the body
   *       ({@link #hasDuplicateBinds}): the per-copy map holds one ident
   *       per key, so a shadowed key would alias two live values. The
   *       substituted keys can never collide (formals are never rebound
   *       and the dispatch binder is counted exactly once), and the arm
   *       binders are collected alongside the prefix binders
   *       ({@link #unrollBinderKeys}), so every copied reference resolves
   *       to the copy's own value.</li>
   *   <li>The exit fun position is never a formal or the dispatch binder: a
   *       tail "return" ({@code acc(...)} with the accumulator in fun
   *       position) is not an exit-join call, and the copier substitutes
   *       argument positions only, so accepting it would splice a dangling
   *       reference to the dropped worker's formal into the entry
   *       position.</li>
   * </ol>
   *
   * <p>See Note [Affine counted index] for the offset-prelude loops whose
   * linear counted shape this unrolling complements.
   */
  private static Expr tryJoinUnroll(Ctx c, LetE l, Bind b, Closure loop) {
    if (loop.args().size() != 2) {
      return null;
    }
    Binder idxB = loop.args().get(0);
    Binder accB = loop.args().get(1);
    if (!idxB.reps().equals(INT)) {
      return null;
    }
    if (accB.reps().size() != 1 || accB.reps().get(0).isVoid()) {
      return null;
    }
    String wKey = b.binder().id().key();
    String idxKey = idxB.id().key();
    String accKey = accB.id().key();
    // The dispatch: exactly one `case idx of` with default + int-literal arms.
    Dispatch d = findDispatch(loop.body(), idxKey);
    if (d == null) {
      return null;
    }
    if (!(d.exitAlt().rhs() instanceof App exitApp)) {
      return null;
    }
    String exitKey = exitApp.fun().key();
    if (exitKey.equals(wKey)) {
      return null;
    }
    // The exit must be a genuine join bound outside the worker nest. A
    // formal (the index/accumulator) or the dispatch binder in fun position
    // is a tail "return", not an exit-join call: the copier substitutes only
    // argument positions, so it would splice a dangling reference to the
    // dropped worker's formal into the entry position. Fail closed.
    // See Note [Join unroll in-nest references].
    if (exitKey.equals(idxKey) || exitKey.equals(accKey)
        || exitKey.equals(d.node().binder().id().key())) {
      return null;
    }
    Expr fold = d.foldRhs();
    // Exactly one self-call in the fold arm, no exit-join use.
    List<App> selfCalls = collectApps(fold, wKey);
    if (selfCalls.size() != 1) {
      return null;
    }
    App selfCall = selfCalls.get(0);
    if (selfCall.args().size() != 2 || !(selfCall.args().get(0) instanceof VarArg)
        || !(selfCall.args().get(1) instanceof VarArg)) {
      return null;
    }
    if (!collectApps(fold, exitKey).isEmpty()) {
      return null;
    }
    // Every callee except the worker must resolve outside this nest, so the
    // replicated copies observe the identical scope at the entry position.
    // Zero-arg reads of the per-iteration substituted values (the index,
    // the accumulator, the dispatch binder) and calls to joins bound under
    // the nest are replicated per copy instead: the copier substitutes the
    // former and freshens the latter (see Note [Join unroll in-nest
    // references]).
    Set<String> boundHere = new HashSet<>();
    collectBindKeys(l, boundHere);
    if (!boundHere.contains(wKey)) {
      return null;
    }
    // No binder key may be bound twice under the body: the copier maps each
    // key to one fresh ident per iteration, so a shadowed key would alias
    // two live values.
    if (hasDuplicateBinds(loop.body())) {
      return null;
    }
    Set<String> subKeys = new HashSet<>();
    subKeys.add(idxKey);
    subKeys.add(accKey);
    subKeys.add(d.node().binder().id().key());
    Set<String> freshKeys = new HashSet<>(unrollBinderKeys(loop.body(), d, subKeys));
    List<App> bodyApps = new ArrayList<>();
    collectAllApps(loop.body(), bodyApps);
    for (App a : bodyApps) {
      String k = a.fun().key();
      if (k.equals(wKey) || subKeys.contains(k) || freshKeys.contains(k)) {
        continue;
      }
      if (boundHere.contains(k)) {
        return null;
      }
    }
    // No shadowing of the worker or the exit inside the fold arm.
    Set<String> foldBinds = new HashSet<>();
    collectBindKeys(fold, foldBinds);
    if (foldBinds.contains(wKey) || foldBinds.contains(exitKey)) {
      return null;
    }
    Set<String> bodyBinds = new HashSet<>();
    collectBindKeys(loop.body(), bodyBinds);
    if (bodyBinds.contains(exitKey)) {
      return null;
    }
    // See Note [Multi-stride counted unroll]: the index provably advances
    // by a constant stride in [1, 8]: the self-call index argument is
    // bound by a `+# [x, S]` (either order) over the current index value
    // (the formal, the dispatch binder, or one of their case aliases).
    // For S > 1 the accumulator must ride a scalar Int#/Word# lane,
    // never a boxed lane, across the unrolled copies.
    String nextIdxKey = ((VarArg) selfCall.args().get(0)).id().key();
    String accNextKey = ((VarArg) selfCall.args().get(1)).id().key();
    long stride = indexStride(fold, nextIdxKey, idxKey,
        d.node().binder().id().key());
    if (stride < 1) {
      return null;
    }
    if (stride > 1 && !accB.reps().equals(INT) && !accB.reps().equals(WORD)) {
      return null;
    }
    // The single entry call in the nest body, with a literal start index.
    // The nest body must not rebind the worker (no shadowing to resolve).
    Set<String> restBinds = new HashSet<>();
    collectBindKeys(l.body(), restBinds);
    if (restBinds.contains(wKey)) {
      return null;
    }
    List<App> entries = collectApps(l.body(), wKey);
    if (entries.size() != 1) {
      return null;
    }
    App entry = entries.get(0);
    if (entry.args().size() != 2 || !(entry.args().get(0) instanceof LitArg)) {
      return null;
    }
    long first;
    try {
      first = Long.parseLong(((LitArg) entry.args().get(0)).lit().value());
    } catch (NumberFormatException e) {
      return null;
    }
    if (!"number".equals(((LitArg) entry.args().get(0)).lit().kind())
        || !"int".equals(((LitArg) entry.args().get(0)).lit().type())) {
      return null;
    }
    Arg accInit = entry.args().get(1);
    if (!(accInit instanceof VarArg) && !(accInit instanceof LitArg)) {
      return null;
    }
    long last = d.last();
    if (first > last) {
      return null;
    }
    // See Note [Multi-stride counted unroll]: the copier substitutes the
    // Java-long literals first + k*stride and the span test computes
    // last - first, so both endpoints must sit well inside the long
    // range for that arithmetic to be exact rather than wrapping. The
    // 2^60 window keeps first + k*stride (k < trips <= 128, stride <= 16)
    // and last - first (within 2^61) exact in signed 64 bits; endpoints
    // outside it refuse the unroll instead of substituting wrapped
    // literal indices GHC would never have produced.
    if (first < -(1L << 60) || first > (1L << 60)
        || last < -(1L << 60) || last > (1L << 60)) {
      return null;
    }
    // See Note [Multi-stride counted unroll]: a non-divisible span never
    // hits the lit-arm index in the scalar shape, so it refuses here
    // (0-trip and negative spans already refused above).
    if ((last - first) % stride != 0) {
      return null;
    }
    long trips = (last - first) / stride + 1;
    // W296 widening: the straight-line copy budget rises from 64 to
    // 128 trips; the substituted indices first + k*stride stay exact
    // inside the 2^60 window above (k < 128, stride <= 16), and every
    // other gate (divisible span, scalar accumulator lane for S > 1)
    // is unchanged, so a wider unroll proof is the same proof.
    if (trips < 1 || trips > 128) {
      return null;
    }
    // Formals are never rebound inside the body (or substitution and the
    // increment proof could resolve to a shadowing binder). The dispatch
    // subtree binds nothing but its own binder (empty alt binders), so any
    // body rebind is a genuine shadow.
    if (bodyBinds.contains(idxKey) || bodyBinds.contains(accKey)) {
      return null;
    }
    // The dispatch binder is bound exactly once (at the dispatch itself).
    if (countBinds(loop.body(), d.node().binder().id().key()) != 1) {
      return null;
    }
    // The only worker application in the whole body is the fold self-call,
    // and the worker is never rebound in the body either.
    if (bodyBinds.contains(wKey)) {
      return null;
    }
    if (collectApps(loop.body(), wKey).size() != 1) {
      return null;
    }
    // Nested closures must not capture the formals or the dispatch binder
    // (a free list cannot name the per-iteration substitution values).
    if (closureCaptures(loop.body(), idxKey, accKey,
        d.node().binder().id().key())) {
      return null;
    }
    // Build T straight-line copies.
    Expr unrolled = UnrollCopier.build(c, loop.body(), d, idxKey, accKey,
        accNextKey, selfCall, first, (int) trips, accInit, stride);
    if (unrolled == null) {
      return null;
    }
    Expr rest = replaceAppByIdentity(l.body(), entry, unrolled);
    if (rest == l.body()) {
      return null;
    }
    c.ctx.recordMatch(NAME, "join-counted-unroll");
    c.ctx.recordRewrite(NAME, "join-counted-unroll");
    return rest;
  }

  /**
   * Every binder key the per-copy copier must freshen: all binders under
   * the body except the dispatch node itself (whose binder is substituted,
   * never freshened), plus all binders under the fold and exit arms, which
   * are copied separately with the same per-copy map. Keys in
   * {@code subKeys} (the substituted formals and dispatch binder) are never
   * collected. See Note [Join unroll in-nest references].
   */
  private static List<String> unrollBinderKeys(Expr body, Dispatch d,
      Set<String> subKeys) {
    List<String> keys = new ArrayList<>();
    Set<String> seen = new HashSet<>(subKeys);
    UnrollCopier.collectCopyBinders(body, d.node(), keys, seen);
    UnrollCopier.collectCopyBinders(d.foldRhs(), null, keys, seen);
    UnrollCopier.collectCopyBinders(d.exitAlt().rhs(), null, keys, seen);
    return keys;
  }

  /**
   * True when some binder key is bound more than once under {@code e}.
   * First-repeat detection with a single set instead of a full boxed
   * histogram: the walk exits on the first duplicate instead of counting
   * every binder. Shadowing-unaware, exactly like the histogram it
   * replaces. See Note [Counted-array hot-path allocation].
   */
  private static boolean hasDuplicateBinds(Expr e) {
    Set<String> seen = new HashSet<>();
    return hasDuplicateBindsInto(e, seen);
  }

  /** Returns true on the first repeated binder key (fail-fast unwind). */
  private static boolean hasDuplicateBindsInto(Expr e, Set<String> seen) {
    if (e instanceof CaseE c) {
      if (!seen.add(c.binder().id().key())) {
        return true;
      }
      if (hasDuplicateBindsInto(c.scrut(), seen)) {
        return true;
      }
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          if (!seen.add(b.id().key())) {
            return true;
          }
        }
        if (hasDuplicateBindsInto(a.rhs(), seen)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (!seen.add(b.binder().id().key())) {
          return true;
        }
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            if (!seen.add(a.id().key())) {
              return true;
            }
          }
          if (hasDuplicateBindsInto(cl.body(), seen)) {
            return true;
          }
        }
      }
      return hasDuplicateBindsInto(l.body(), seen);
    }
    if (e instanceof TickE t) {
      return hasDuplicateBindsInto(t.body(), seen);
    }
    return false;
  }

  /**
   * Count bindings of two keys in one walk, with exactly the {@link
   * #countBinds} counting discipline per key. Returns {@code [n1, n2]}.
   * See Note [B3 Opt Pass Throughput].
   */
  private static int[] countBinds2(Expr e, String key1, String key2) {
    int[] n = new int[2];
    countBinds2Into(e, key1, key2, n);
    return n;
  }

  /** Fused two-key binding counter, mirroring {@link #countBinds} branch for branch. */
  private static void countBinds2Into(Expr e, String key1, String key2, int[] n) {
    if (e instanceof CaseE c) {
      if (c.binder().id().key().equals(key1)) {
        n[0]++;
      }
      if (c.binder().id().key().equals(key2)) {
        n[1]++;
      }
      countBinds2Into(c.scrut(), key1, key2, n);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          if (b.id().key().equals(key1)) {
            n[0]++;
          }
          if (b.id().key().equals(key2)) {
            n[1]++;
          }
        }
        countBinds2Into(a.rhs(), key1, key2, n);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(key1)) {
          n[0]++;
        }
        if (b.binder().id().key().equals(key2)) {
          n[1]++;
        }
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            if (a.id().key().equals(key1)) {
              n[0]++;
            }
            if (a.id().key().equals(key2)) {
              n[1]++;
            }
          }
          countBinds2Into(cl.body(), key1, key2, n);
        }
      }
      countBinds2Into(l.body(), key1, key2, n);
      return;
    }
    if (e instanceof TickE t) {
      countBinds2Into(t.body(), key1, key2, n);
    }
  }

  /** Count binds introducing {@code key} under {@code e}. */
  private static int countBinds(Expr e, String key) {
    int n = 0;
    if (e instanceof CaseE c) {
      if (c.binder().id().key().equals(key)) {
        n++;
      }
      n += countBinds(c.scrut(), key);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          if (b.id().key().equals(key)) {
            n++;
          }
        }
        n += countBinds(a.rhs(), key);
      }
      return n;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().key().equals(key)) {
          n++;
        }
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            if (a.id().key().equals(key)) {
              n++;
            }
          }
          n += countBinds(cl.body(), key);
        }
      }
      return n + countBinds(l.body(), key);
    }
    if (e instanceof TickE t) {
      return countBinds(t.body(), key);
    }
    return 0;
  }

  /** True when a closure under {@code e} captures a substituted key in its free list. */
  private static boolean closureCaptures(Expr e, String... keys) {
    if (e instanceof CaseE c) {
      if (closureCaptures(c.scrut(), keys)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (closureCaptures(a.rhs(), keys)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          for (Ident f : cl.free()) {
            for (String k : keys) {
              if (f.key().equals(k)) {
                return true;
              }
            }
          }
          if (closureCaptures(cl.body(), keys)) {
            return true;
          }
        }
      }
      return closureCaptures(l.body(), keys);
    }
    if (e instanceof TickE t) {
      return closureCaptures(t.body(), keys);
    }
    return false;
  }

  /** The peeled-dispatch split of a join-loop body. */
  private record Dispatch(CaseE node, Alt foldAlt, Alt exitAlt, long last,
      Expr foldRhs, App exitApp) {}

  /**
   * Find the single peeled dispatch in {@code body}: the only case whose
   * scrutinee is a bare application of the index formal, with exactly a
   * {@code default} arm (the fold) and an int-literal arm (the peeled last
   * iteration). Fails closed on zero or several candidates.
   */
  private static Dispatch findDispatch(Expr body, String idxKey) {
    List<CaseE> cands = new ArrayList<>();
    collectIdxDispatches(body, idxKey, cands);
    if (cands.size() != 1) {
      return null;
    }
    CaseE ce = cands.get(0);
    if (ce.alts().size() != 2) {
      return null;
    }
    Alt def = null;
    Alt lit = null;
    for (Alt a : ce.alts()) {
      if ("default".equals(a.c()) && a.binders().isEmpty()) {
        if (def != null) {
          return null;
        }
        def = a;
      } else if ("lit".equals(a.c()) && a.binders().isEmpty() && a.lit() != null
          && "number".equals(a.lit().kind()) && "int".equals(a.lit().type())
          && a.lit().value() != null) {
        if (lit != null) {
          return null;
        }
        lit = a;
      } else {
        return null;
      }
    }
    if (def == null || lit == null) {
      return null;
    }
    long last;
    try {
      last = Long.parseLong(lit.lit().value());
    } catch (NumberFormatException e) {
      return null;
    }
    if (!(lit.rhs() instanceof App exitApp)) {
      return null;
    }
    return new Dispatch(ce, def, lit, last, def.rhs(), exitApp);
  }

  /** Collect cases scrutinizing a bare application of {@code idxKey}. */
  private static void collectIdxDispatches(Expr e, String idxKey, List<CaseE> out) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof App s && s.args().isEmpty()
          && s.fun().key().equals(idxKey)) {
        out.add(c);
      }
      collectIdxDispatches(c.scrut(), idxKey, out);
      for (Alt a : c.alts()) {
        collectIdxDispatches(a.rhs(), idxKey, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectIdxDispatches(cl.body(), idxKey, out);
        }
      }
      collectIdxDispatches(l.body(), idxKey, out);
      return;
    }
    if (e instanceof TickE t) {
      collectIdxDispatches(t.body(), idxKey, out);
      return;
    }
    if (e instanceof App a) {
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg) {
          continue;
        }
      }
      return;
    }
  }

  /**
   * Note [Multi-stride counted unroll]
   * ----------------------------------
   * The constant index stride of a fold, or {@code -1} when unproven: the
   * self-call index argument is case-bound to {@code +# [x, S]} (either
   * order) where {@code x} is the current index value (the formal or a
   * case alias of a bare application of the formal) and {@code S} is an
   * int literal in {@code [1, 16]} (widened from {@code [1, 8]}: the
   * copier substitutes literal indices, so a wider literal stride costs
   * no additional proof obligation beyond the exact trip count and the
   * endpoint overflow window enforced by the caller). Stride 1 is the
   * original shape. A
   * zero, negative, or oversized literal refuses (fail closed): the
   * unrolled copies substitute the literal index {@code first + k*S}
   * and thread the accumulator as a plain scalar argument, so no
   * boxed index or accumulator is ever materialised, but only a
   * positive bounded step keeps the trip count exact. The caller
   * additionally requires {@code (last - first) % S == 0} (the lit-arm
   * index is hit exactly; a non-divisible span would loop forever in
   * the scalar shape and must not be unrolled) and, for {@code S > 1},
   * a scalar {@code Int#}/{@code Word#} accumulator lane.
   */
  private static long indexStride(Expr fold, String nextKey, String idxKey,
      String dispatchAliasKey) {
    Set<String> aliases = new HashSet<>();
    aliases.add(idxKey);
    if (dispatchAliasKey != null) {
      // The dispatch `case idx of wild -> ...` binds wild to the index
      // value itself; real -O1 folds step from the dispatch binder.
      aliases.add(dispatchAliasKey);
    }
    collectIdxAliases(fold, idxKey, aliases);
    List<CaseE> adds = new ArrayList<>();
    collectPlusOneCases(fold, adds);
    for (CaseE c : adds) {
      if (!c.binder().id().key().equals(nextKey)) {
        continue;
      }
      if (!(c.scrut() instanceof OpE o) || !"+#".equals(o.op().name())
          || o.args().size() != 2) {
        continue;
      }
      Arg a0 = o.args().get(0);
      Arg a1 = o.args().get(1);
      String other = null;
      Arg strideArg = null;
      if (a0 instanceof LitArg && a1 instanceof VarArg v1) {
        other = v1.id().key();
        strideArg = a0;
      } else if (a1 instanceof LitArg && a0 instanceof VarArg v0) {
        other = v0.id().key();
        strideArg = a1;
      }
      if (other == null || !aliases.contains(other)) {
        continue;
      }
      // See Note [Multi-stride counted unroll]: the step case bound to
      // the threaded index argument is the stride proof; an out-of-range
      // literal there refuses the whole unroll rather than searching on.
      long stride = intLitValue(strideArg, -1);
      if (stride < 1 || stride > 16
          || !(strideArg instanceof LitArg l && "int".equals(l.lit().type()))) {
        return -1;
      }
      return stride;
    }
    return -1;
  }

  /** Case binders of bare applications of the index formal (value aliases). */
  private static void collectIdxAliases(Expr e, String idxKey, Set<String> out) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof App s && s.args().isEmpty()
          && s.fun().key().equals(idxKey)) {
        out.add(c.binder().id().key());
      }
      collectIdxAliases(c.scrut(), idxKey, out);
      for (Alt a : c.alts()) {
        collectIdxAliases(a.rhs(), idxKey, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectIdxAliases(cl.body(), idxKey, out);
        }
      }
      collectIdxAliases(l.body(), idxKey, out);
      return;
    }
    if (e instanceof TickE t) {
      collectIdxAliases(t.body(), idxKey, out);
    }
  }

  /** Cases whose scrutinee is a {@code +#} application. */
  private static void collectPlusOneCases(Expr e, List<CaseE> out) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof OpE o && "+#".equals(o.op().name())) {
        out.add(c);
      }
      collectPlusOneCases(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectPlusOneCases(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectPlusOneCases(cl.body(), out);
        }
      }
      collectPlusOneCases(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      collectPlusOneCases(t.body(), out);
    }
  }

  /** All application nodes in {@code e} with the given head key. */
  private static List<App> collectApps(Expr e, String key) {
    List<App> out = new ArrayList<>();
    collectAppsInto(e, key, out);
    return out;
  }

  private static void collectAppsInto(Expr e, String key, List<App> out) {
    if (e instanceof App a) {
      if (a.fun().key().equals(key)) {
        out.add(a);
      }
      return;
    }
    if (e instanceof ConE c) {
      return;
    }
    if (e instanceof OpE o) {
      return;
    }
    if (e instanceof CaseE c) {
      collectAppsInto(c.scrut(), key, out);
      for (Alt a : c.alts()) {
        collectAppsInto(a.rhs(), key, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectAppsInto(cl.body(), key, out);
        }
      }
      collectAppsInto(l.body(), key, out);
      return;
    }
    if (e instanceof TickE t) {
      collectAppsInto(t.body(), key, out);
      return;
    }
  }

  /** Every application node in {@code e}, regardless of head. */
  private static void collectAllApps(Expr e, List<App> out) {
    if (e instanceof App a) {
      out.add(a);
      return;
    }
    if (e instanceof CaseE c) {
      collectAllApps(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectAllApps(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectAllApps(cl.body(), out);
        }
      }
      collectAllApps(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      collectAllApps(t.body(), out);
    }
  }

  /** Every binder key introduced anywhere under {@code e}. */
  private static void collectBindKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectBindKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectBindKeys(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            out.add(a.id().key());
          }
          collectBindKeys(cl.body(), out);
        }
      }
      collectBindKeys(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      collectBindKeys(t.body(), out);
    }
  }

  /** Every binder key introduced anywhere under a let node (binds + body). */
  private static void collectBindKeys(LetE l, Set<String> out) {
    for (Bind b : l.binds()) {
      out.add(b.binder().id().key());
      if (b.rhs() instanceof Closure cl) {
        for (Binder a : cl.args()) {
          out.add(a.id().key());
        }
        collectBindKeys(cl.body(), out);
      }
    }
    collectBindKeys(l.body(), out);
  }

  /**
   * Replace the exact {@code target} application node (by identity) with
   * {@code repl}, rebuilding the spine. Bind right-hand sides are descended
   * into (the nest body provably binds no shadowing worker key, so
   * resolution is unambiguous); scrutinees are descended as well.
   */
  private static Expr replaceAppByIdentity(Expr e, App target, Expr repl) {
    if (e instanceof App a) {
      return a == target ? repl : e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = replaceAppByIdentity(c.scrut(), target, repl);
      List<Alt> alts = null;
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        Expr rhs = replaceAppByIdentity(a.rhs(), target, repl);
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      if (scrut == c.scrut() && alts == null) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = null;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        if (b.rhs() instanceof Closure cl) {
          Expr nb = replaceAppByIdentity(cl.body(), target, repl);
          if (nb != cl.body()) {
            if (binds == null) {
              binds = new ArrayList<>(l.binds());
            }
            binds.set(i, new Bind(b.binder(), new Closure(cl.update(), cl.ccs(),
                cl.free(), cl.args(), nb, cl.typeReps(), cl.deadEnd())));
          }
        }
      }
      Expr body = replaceAppByIdentity(l.body(), target, repl);
      if ((binds == null) && body == l.body()) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr inner = replaceAppByIdentity(t.body(), target, repl);
      return inner == t.body() ? e : new TickE(t.tick(), inner);
    }
    return e;
  }

  /**
   * Straight-line copy builder for the unrolled iteration nest. Copy {@code k}
   * replicates the effect prefix with the index formal substituted by
   * {@code first + k}, the accumulator formal by the threaded value, and the
   * dispatch binder by the same index literal; every other binder the copy
   * introduces is renamed to a globally fresh ident. The copy's hole (at the
   * dispatch position) holds the fold arm for non-final copies — with its
   * self-call slot holding the next copy — and the substituted exit call for
   * the final copy.
   *
   * <p>Two passes: the first mints every copy's freshening map and resolves
   * the accumulator value entering each iteration (the image of the previous
   * copy's self-call accumulator argument); the second assembles the copies
   * inside-out.
   */
  private static final class UnrollCopier {
    private UnrollCopier() {}

    static Expr build(Ctx c, Expr body, Dispatch d, String idxKey, String accKey,
        String accNextKey, App selfCall, long first, int trips, Arg accInit,
        long stride) {
      // Every binder one copy may introduce (whole body minus the dropped
      // dispatch node, whose binder is substituted, not renamed, plus the
      // fold and exit arm binders copied separately with the same map).
      // See Note [Join unroll in-nest references].
      Set<String> subKeys = new HashSet<>();
      subKeys.add(idxKey);
      subKeys.add(accKey);
      subKeys.add(d.node().binder().id().key());
      List<String> binderKeys = unrollBinderKeys(body, d, subKeys);
      List<Map<String, Ident>> fks = new ArrayList<>();
      List<Arg> enters = new ArrayList<>();
      Arg accOut = accInit;
      for (int k = 0; k < trips; k++) {
        Map<String, Ident> fk = new LinkedHashMap<>();
        for (String key : binderKeys) {
          fk.put(key, c.mint("ju"));
        }
        fks.add(fk);
        enters.add(accOut);
        accOut = nextAcc(fk, accNextKey, accKey, accOut, selfCall);
        if (accOut == null) {
          return null;
        }
      }
      Expr next = null;
      for (int k = trips - 1; k >= 0; k--) {
        Map<String, Ident> fk = fks.get(k);
        Map<String, Arg> s = new HashMap<>();
        // See Note [Multi-stride counted unroll]: copy k sees the literal
        // index first + k*stride on the scalar Int# lane; the accumulator
        // threads as the plain entering argument, never re-boxed.
        s.put(idxKey, new LitArg(intLit(Long.toString(first + k * stride))));
        s.put(accKey, enters.get(k));
        s.put(d.node().binder().id().key(),
            new LitArg(intLit(Long.toString(first + k * stride))));
        boolean isLast = (k == trips - 1);
        Expr arm;
        if (isLast) {
          arm = new CopyState(s, fk, null, null).copy(d.exitAlt().rhs());
        } else {
          arm = new CopyState(s, fk, selfCall, next).copy(d.foldRhs());
        }
        if (arm == null) {
          return null;
        }
        next = new CopyState(s, fk, d.node(), arm).copy(body);
        if (next == null) {
          return null;
        }
      }
      return next;
    }

    /**
     * The accumulator value flowing into the iteration after copy {@code k}:
     * the freshened case binder holding this copy's fold result, the entering
     * value when the self-call threads the formal through unchanged, or the
     * named outer value when the self-call passes one (the gates prove the
     * reference is loop-invariant, hence still in scope at the use).
     */
    private static Arg nextAcc(Map<String, Ident> fk, String accNextKey,
        String accKey, Arg accOut, App selfCall) {
      Arg raw = selfCall.args().get(1);
      if (!(raw instanceof VarArg v)) {
        return null;
      }
      String k = v.id().key();
      if (k.equals(accKey)) {
        return accOut;
      }
      Ident n = fk.get(k);
      if (n != null) {
        return new VarArg(n);
      }
      return raw;
    }

    /** Binder keys introduced under {@code e}, skipping the dispatch subtree. */
    private static void collectCopyBinders(Expr e, CaseE skip, List<String> out,
        Set<String> seen) {
      if (e == skip) {
        return;
      }
      if (e instanceof CaseE c) {
        addBinder(c.binder(), out, seen);
        collectCopyBinders(c.scrut(), skip, out, seen);
        for (Alt a : c.alts()) {
          for (Binder b : a.binders()) {
            addBinder(b, out, seen);
          }
          collectCopyBinders(a.rhs(), skip, out, seen);
        }
        return;
      }
      if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          addBinder(b.binder(), out, seen);
          if (b.rhs() instanceof Closure cl) {
            for (Binder a : cl.args()) {
              addBinder(a, out, seen);
            }
            collectCopyBinders(cl.body(), skip, out, seen);
          }
        }
        collectCopyBinders(l.body(), skip, out, seen);
        return;
      }
      if (e instanceof TickE t) {
        collectCopyBinders(t.body(), skip, out, seen);
      }
    }

    private static void addBinder(Binder b, List<String> out, Set<String> seen) {
      if (seen.add(b.id().key())) {
        out.add(b.id().key());
      }
    }
  }

  /**
   * Freshening substitution copier. Every binder in the copied subtree maps
   * to a per-copy fresh ident (fail-closed when a binder has none); formal
   * references listed in {@code sub} map to the iteration's values. The
   * matcher gates forbid any shadowing of substituted keys inside the copied
   * subtree, so no scope tracking is needed. When {@code holeTarget} is
   * non-null, that exact node is replaced by {@code holeFill} instead of
   * being copied.
   */
  private static final class CopyState {
    private final Map<String, Arg> sub;
    private final Map<String, Ident> fresh;
    private final Expr holeTarget;
    private final Expr holeFill;

    CopyState(Map<String, Arg> sub, Map<String, Ident> fresh, Expr holeTarget,
        Expr holeFill) {
      this.sub = sub;
      this.fresh = fresh;
      this.holeTarget = holeTarget;
      this.holeFill = holeFill;
    }

    Expr copy(Expr e) {
      if (e == null) {
        return null;
      }
      if (holeTarget != null && e == holeTarget) {
        return holeFill;
      }
      if (e instanceof App a) {
        Ident fun = funOf(a.fun());
        List<Arg> args = new ArrayList<>();
        for (Arg arg : a.args()) {
          args.add(copyArg(arg));
        }
        return new App(fun, List.copyOf(args));
      }
      if (e instanceof ConE c) {
        List<Arg> args = new ArrayList<>();
        for (Arg arg : c.args()) {
          args.add(copyArg(arg));
        }
        return new ConE(c.con(), List.copyOf(args), c.argReps());
      }
      if (e instanceof LitE) {
        return e;
      }
      if (e instanceof OpE o) {
        List<Arg> args = new ArrayList<>();
        for (Arg arg : o.args()) {
          args.add(copyArg(arg));
        }
        return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
      }
      if (e instanceof CaseE c) {
        Expr scrut = copy(c.scrut());
        if (scrut == null) {
          return null;
        }
        Binder binder = freshBinder(c.binder());
        if (binder == null) {
          return null;
        }
        // Pre-sized from the arm/binder counts (see Note [B3 Opt Pass
        // Throughput]).
        List<Alt> alts = new ArrayList<>(c.alts().size());
        for (Alt a : c.alts()) {
          List<Binder> binders = new ArrayList<>(a.binders().size());
          for (Binder b : a.binders()) {
            Binder nb = freshBinder(b);
            if (nb == null) {
              return null;
            }
            binders.add(nb);
          }
          Expr rhs = copy(a.rhs());
          if (rhs == null) {
            return null;
          }
          alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(binders), rhs));
        }
        return new CaseE(scrut, binder, c.altType(), List.copyOf(alts));
      }
      if (e instanceof LetE l) {
        // Pre-sized from the group/formal counts (see Note [B3 Opt Pass
        // Throughput]).
        List<Bind> binds = new ArrayList<>(l.binds().size());
        for (Bind b : l.binds()) {
          Binder nb = freshBinder(b.binder());
          if (nb == null) {
            return null;
          }
          Rhs rhs;
          if (b.rhs() instanceof Closure cl) {
            List<Binder> args = new ArrayList<>(cl.args().size());
            for (Binder a : cl.args()) {
              Binder na = freshBinder(a);
              if (na == null) {
                return null;
              }
              args.add(na);
            }
            List<Ident> free = copyIdents(cl.free());
            Expr cbody = copy(cl.body());
            if (cbody == null) {
              return null;
            }
            rhs = new Closure(cl.update(), cl.ccs(), free, List.copyOf(args),
                cbody, cl.typeReps(), cl.deadEnd());
          } else if (b.rhs() instanceof ConRhs cr) {
            List<Arg> args = new ArrayList<>(cr.args().size());
            for (Arg arg : cr.args()) {
              args.add(copyArg(arg));
            }
            rhs = new ConRhs(cr.ccs(), cr.con(), List.copyOf(args), cr.ticks());
          } else {
            return null;
          }
          binds.add(new Bind(nb, rhs));
        }
        Expr body = copy(l.body());
        if (body == null) {
          return null;
        }
        return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
      }
      if (e instanceof TickE t) {
        Expr inner = copy(t.body());
        return inner == null ? null : new TickE(t.tick(), inner);
      }
      return null;
    }

    private Ident funOf(Ident f) {
      Ident n = fresh.get(f.key());
      return n == null ? f : n;
    }

    private Arg copyArg(Arg a) {
      if (a instanceof VarArg v) {
        String k = v.id().key();
        Ident n = fresh.get(k);
        if (n != null) {
          return new VarArg(n);
        }
        Arg s = sub.get(k);
        if (s != null) {
          return s;
        }
        return a;
      }
      return a;
    }

    private Binder freshBinder(Binder b) {
      Ident n = fresh.get(b.id().key());
      if (n == null) {
        return null;
      }
      return new Binder(n, b.reps(), b.exported());
    }

    private List<Ident> copyIdents(List<Ident> ids) {
      List<Ident> out = new ArrayList<>();
      for (Ident id : ids) {
        Ident n = fresh.get(id.key());
        out.add(n == null ? id : n);
      }
      return List.copyOf(out);
    }
  }

  // ------------------------------------------------- Array# element fusion
  //
  // Note [Counted Array# element fusion]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Two counted shapes step a plain Int# index over an Array#-family
  // carrier with one element operation per iteration:
  //
  //   fold: case indexArray# arr idx of (# e #) ->
  //           case +# acc e of acc2 -> case +# idx 1 of idx2 ->
  //             loop(acc2, idx2, arr, len, ...)
  //   fill: case writeArray# marr idx val st of st1 ->
  //           case +# idx 1 of idx2 -> loop(idx2, ..., st1)
  //
  // The rewrite fuses a strict left fold (fold) or a generator fill
  // (fill) over the counted index: when both idx < len and idx+1 < len
  // hold at the loop head, two element steps run back to back (loads and
  // stores in the original order, the identical +# fold in the identical
  // operand order) and control tail-calls the original loop at idx+2;
  // every other entry (0 or 1 elements left, negative or empty ranges)
  // runs the untouched scalar body verbatim as the epilogue. The nested
  // dispatch is load-bearing for bounds soundness: idx < len alone would
  // let idx+1 wrap when idx is Int# max and len <= 0, whereas the pair of
  // tests also covers the idx = -1 wrap-to-0 case, so the second
  // indexArray#/writeArray# only ever runs at an index the scalar loop
  // itself would have visited next. A negative idx still reaches the
  // fused arm only when both tests pass, and then indexArray# raises the
  // same bounds error the scalar head would raise first.
  //
  // Strict FV gate (all fail closed, scalar loop kept): plain heads only
  // (no affine prelude, no peeled unboxes); len is the captured
  // invariant bound (parseHead forbids a threaded/shadowed bound), and
  // arr, acc and (for fills) val/state are loop arguments threaded
  // unchanged or exactly as the
  // scalar tail threads them; the fold operands are precisely the
  // loop-carried accumulator and the loaded element; every chain binder
  // is distinct from the loop arguments and the exit-test binder, and
  // the exit arm mentions none of them. Any extra free variable, swapped
  // tail argument, rep mismatch, or unsupported primop refuses the site.

  /** Parsed fold shape: positions plus the load-case shape to re-emit. */
  private record AIdxMatch(int arrPos, int accPos, Ident tupleCon,
      AltType loadAltType, boolean swapped) {}

  /** Parsed fill shape: positions of arr/state/val loop arguments. */
  private record AWriteMatch(int arrPos, int statePos, int valPos,
      AltType writeAltType) {}

  /** True when {@code key} is mentioned free-ish anywhere in {@code e}. */
  private static boolean mentionsKey(Expr e, String key) {
    if (e instanceof App a) {
      if (a.fun().key().equals(key)) {
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof ConE c) {
      if (c.con().key().equals(key)) {
        return true;
      }
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (mentionsKey(c.scrut(), key)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (mentionsKey(a.rhs(), key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && mentionsKey(cl.body(), key)) {
          return true;
        }
      }
      return mentionsKey(l.body(), key);
    }
    if (e instanceof TickE t) {
      return mentionsKey(t.body(), key);
    }
    return false;
  }

  /** Loop-argument position of {@code key} with exactly {@code reps}. */
  private static int argPosReps(Head h, String key, List<Rep> reps) {
    for (int i = 0; i < h.args().size(); i++) {
      Binder a = h.args().get(i);
      if (a.id().key().equals(key) && a.reps().equals(reps)) {
        return i;
      }
    }
    return -1;
  }

  /** True when every non-special tail arg threads its own loop arg. */
  private static boolean tailThreadsArgs(Head h, App tail, int skipA, int skipB) {
    for (int p = 0; p < tail.args().size(); p++) {
      if (p == skipA || p == skipB) {
        continue;
      }
      Arg a = tail.args().get(p);
      if (a instanceof VarArg v && v.id().key().equals(h.args().get(p).id().key())) {
        continue;
      }
      if ((a instanceof LitArg
          || (a instanceof VarArg vv && "void#".equals(vv.id().name())))
          && isVoidBinder(h.args().get(p))) {
        continue;
      }
      return false;
    }
    return true;
  }

  /** Distinct from every loop argument and each other, and not the idx. */
  private static boolean chainBindersFresh(Head h, List<String> keys) {
    Set<String> seen = new HashSet<>();
    for (String k : keys) {
      if (!seen.add(k) || k.equals(h.idxKey()) || k.equals(h.loopKey())) {
        return false;
      }
      for (Binder a : h.args()) {
        if (a.id().key().equals(k)) {
          return false;
        }
      }
    }
    return true;
  }

  /**
   * One {@code case +# idx 1 of sb -> REST} step case, or null when the
   * shape differs in any binder, literal, rep, or alternative.
   */
  private record StepCase(String stepKey, Expr rest) {}

  private static StepCase matchStepCase(Expr e, String idxKey) {
    if (!(e instanceof CaseE sc) || sc.alts().size() != 1
        || !sc.altType().t().equals("prim")
        || !sc.binder().reps().equals(INT)) {
      return null;
    }
    Alt alt = sc.alts().get(0);
    if (!alt.c().equals("default") || !alt.binders().isEmpty() || alt.lit() != null) {
      return null;
    }
    if (!(sc.scrut() instanceof OpE plus) || !plus.op().name().equals("+#")
        || plus.args().size() != 2 || !plus.resultReps().equals(INT)
        || !argKey(plus.args().get(0), idxKey)
        || !isIntLit(plus.args().get(1), "1")) {
      return null;
    }
    return new StepCase(sc.binder().id().key(), alt.rhs());
  }

  /** Parse the indexArray# strict-fold body; null on any deviation. */
  private static AIdxMatch matchArrayFold(Head h) {
    if (!(h.bodyArm() instanceof CaseE lc) || lc.alts().size() != 1
        || !(lc.scrut() instanceof OpE load)
        || !load.op().name().equals("indexArray#") || load.args().size() != 2
        || !load.resultReps().equals(List.of(Rep.LIFTED))
        || !(load.args().get(0) instanceof VarArg arrV)
        || !argKey(load.args().get(1), h.idxKey())) {
      return null;
    }
    int arrPos = argPosReps(h, arrV.id().key(), List.of(Rep.UNLIFTED));
    Alt alt = lc.alts().get(0);
    if (arrPos < 0 || !alt.c().equals("data") || alt.binders().size() != 1
        || !alt.binders().get(0).reps().equals(INT)) {
      return null;
    }
    String elemKey = alt.binders().get(0).id().key();
    if (!(alt.rhs() instanceof CaseE fc) || fc.alts().size() != 1
        || !fc.altType().t().equals("prim") || !fc.binder().reps().equals(INT)
        || !(fc.scrut() instanceof OpE fold) || !fold.op().name().equals("+#")
        || fold.args().size() != 2 || !fold.resultReps().equals(INT)) {
      return null;
    }
    Alt falt = fc.alts().get(0);
    if (!falt.c().equals("default") || !falt.binders().isEmpty()
        || falt.lit() != null) {
      return null;
    }
    int accPos;
    boolean swapped;
    if (argKey(fold.args().get(0), elemKey)
        && fold.args().get(1) instanceof VarArg accV) {
      swapped = true;
      accPos = argPosReps(h, accV.id().key(), INT);
    } else if (argKey(fold.args().get(1), elemKey)
        && fold.args().get(0) instanceof VarArg accV) {
      swapped = false;
      accPos = argPosReps(h, accV.id().key(), INT);
    } else {
      return null;
    }
    if (accPos < 0 || accPos == h.idxPos() || accPos == arrPos) {
      return null;
    }
    StepCase step = matchStepCase(falt.rhs(), h.idxKey());
    if (step == null || !(step.rest() instanceof App tail)
        || !tail.fun().key().equals(h.loopKey())
        || tail.args().size() != h.args().size()
        || !argKey(tail.args().get(h.idxPos()), step.stepKey())
        || !argKey(tail.args().get(accPos), fc.binder().id().key())
        || !tailThreadsArgs(h, tail, h.idxPos(), accPos)) {
      return null;
    }
    if (!chainBindersFresh(h, List.of(lc.binder().id().key(), elemKey,
        fc.binder().id().key(), step.stepKey()))
        || mentionsKey(h.exitArm(), elemKey)
        || mentionsKey(h.exitArm(), fc.binder().id().key())
        || mentionsKey(h.exitArm(), step.stepKey())) {
      return null;
    }
    return new AIdxMatch(arrPos, accPos, alt.con(), lc.altType(), swapped);
  }

  /** Parse the writeArray# generator-fill body; null on any deviation. */
  private static AWriteMatch matchArrayFill(Head h) {
    if (!(h.bodyArm() instanceof CaseE wc) || wc.alts().size() != 1
        || !wc.altType().t().equals("prim") || !wc.binder().reps().equals(List.of(Rep.VOID))
        || !(wc.scrut() instanceof OpE store)
        || !store.op().name().equals("writeArray#") || store.args().size() != 4
        || !store.resultReps().equals(List.of(Rep.VOID))
        || !(store.args().get(0) instanceof VarArg arrV)
        || !argKey(store.args().get(1), h.idxKey())
        || !(store.args().get(2) instanceof VarArg valV)
        || !(store.args().get(3) instanceof VarArg stV)) {
      return null;
    }
    Alt alt = wc.alts().get(0);
    int arrPos = argPosReps(h, arrV.id().key(), List.of(Rep.UNLIFTED));
    int statePos = argPosReps(h, stV.id().key(), List.of(Rep.VOID));
    int valPos = -1;
    for (int i = 0; i < h.args().size(); i++) {
      if (h.args().get(i).id().key().equals(valV.id().key())) {
        valPos = i;
      }
    }
    if (!alt.c().equals("default") || !alt.binders().isEmpty() || alt.lit() != null
        || arrPos < 0 || statePos < 0 || valPos < 0
        || valPos == h.idxPos() || valPos == arrPos || valPos == statePos
        || statePos == h.idxPos() || arrPos == h.idxPos()) {
      return null;
    }
    StepCase step = matchStepCase(alt.rhs(), h.idxKey());
    if (step == null || !(step.rest() instanceof App tail)
        || !tail.fun().key().equals(h.loopKey())
        || tail.args().size() != h.args().size()
        || !argKey(tail.args().get(h.idxPos()), step.stepKey())
        || !argKey(tail.args().get(statePos), wc.binder().id().key())
        || !tailThreadsArgs(h, tail, h.idxPos(), statePos)) {
      return null;
    }
    if (!chainBindersFresh(h, List.of(wc.binder().id().key(), step.stepKey()))
        || mentionsKey(h.exitArm(), wc.binder().id().key())
        || mentionsKey(h.exitArm(), step.stepKey())) {
      return null;
    }
    return new AWriteMatch(arrPos, statePos, valPos, wc.altType());
  }

  /** Rebuild the loop with {@code dispatch} as its body arm (see wrapLoop). */
  private static Expr rebuildLoopBody(Ctx c, LetE l, Bind b, Closure loop,
      Head h, Expr dispatch) {
    Alt newBodyAlt = new Alt(h.bodyAlt().c(), h.bodyAlt().con(),
        h.bodyAlt().lit(), h.bodyAlt().binders(), dispatch);
    List<Alt> alts = new ArrayList<>();
    for (Alt a : ((CaseE) loop.body()).alts()) {
      alts.add(a == h.bodyAlt() ? newBodyAlt : a);
    }
    CaseE exit = (CaseE) loop.body();
    CaseE rebuilt = new CaseE(exit.scrut(), exit.binder(), exit.altType(),
        List.copyOf(alts));
    Closure rebuiltLoop = new Closure(loop.update(), loop.ccs(), loop.free(),
        loop.args(), rebuilt, loop.typeReps(), loop.deadEnd());
    return new LetE(l.noEscape(), l.rec(),
        List.of(new Bind(b.binder(), rebuiltLoop)), l.body());
  }

  /** Nested bounds dispatch: scalar epilogue unless two steps fit. */
  private static Expr arrayDispatch(Ctx c, Head h, Binder ip1B, Expr fused) {
    Binder ltInner = new Binder(c.mint("lt"), INT, false);
    Binder ltOuter = new Binder(c.mint("lt"), INT, false);
    Expr inner = new CaseE(
        op("<#", List.of(var(ip1B.id()), h.lenArg()), INT), ltInner,
        primAlt(Rep.INT), List.of(defaultAlt(fused), litAlt("1", h.bodyArm())));
    Expr withIp1 = primCase(ip1B, Rep.INT,
        op("+#", List.of(var(h.args().get(h.idxPos()).id()),
            new LitArg(intLit("1"))), INT),
        inner);
    return new CaseE(
        op("<#", List.of(var(h.args().get(h.idxPos()).id()), h.lenArg()), INT),
        ltOuter, primAlt(Rep.INT),
        List.of(defaultAlt(withIp1), litAlt("1", h.bodyArm())));
  }

  /**
   * Fuse a counted indexArray# strict fold or writeArray# fill (see Note
   * [Counted Array# element fusion]). Plain heads only; every constructed
   * primop must be admitted by Primops.supported.
   */
  private static Expr tryArrayFusion(Ctx c, LetE l, Bind b, Closure loop, Head h) {
    // parseHead contract: the bound is a captured invariant, never a
    // threaded argument and never shadowed below the head.
    boolean lenCaptured = false;
    for (Ident f : loop.free()) {
      if (f.key().equals(h.lenKey())) {
        lenCaptured = true;
      }
    }
    if (h.affine() || !h.peeledUnboxes().isEmpty() || h.lenKey() == null
        || !lenCaptured || argPosReps(h, h.lenKey(), INT) >= 0
        || !Primops.supported("indexArray#") || !Primops.supported("writeArray#")
        || !Primops.supported("+#") || !Primops.supported("<#")) {
      return null;
    }
    AIdxMatch fm = matchArrayFold(h);
    if (fm != null) {
      Binder ip1B = new Binder(c.mint("ip1"), INT, false);
      Binder idx2B = new Binder(c.mint("idx2"), INT, false);
      Binder elemB0 = new Binder(c.mint("e0"), INT, false);
      Binder elemB1 = new Binder(c.mint("e1"), INT, false);
      Binder fb0 = new Binder(c.mint("f0"), INT, false);
      Binder fb1 = new Binder(c.mint("f1"), INT, false);
      Binder tb0 = new Binder(c.mint("tb"), List.of(Rep.LIFTED), false);
      Binder tb1 = new Binder(c.mint("tb"), List.of(Rep.LIFTED), false);
      Ident origTailFun = ((App) lastTail(h)).fun();
      List<Arg> tailArgs = new ArrayList<>(((App) lastTail(h)).args());
      tailArgs.set(h.idxPos(), var(idx2B.id()));
      tailArgs.set(fm.accPos(), var(fb1.id()));
      Expr tail = primCase(idx2B, Rep.INT,
          op("+#", List.of(var(ip1B.id()), new LitArg(intLit("1"))), INT),
          new App(origTailFun, List.copyOf(tailArgs)));
      Expr fold1 = primCase(fb1, Rep.INT,
          op("+#", fm.swapped()
              ? List.of(var(elemB1.id()), var(fb0.id()))
              : List.of(var(fb0.id()), var(elemB1.id())), INT),
          tail);
      Expr load1 = new CaseE(
          op("indexArray#", List.of(
              var(h.args().get(fm.arrPos()).id()), var(ip1B.id())),
              List.of(Rep.LIFTED)),
          tb1, fm.loadAltType(),
          List.of(new Alt("data", fm.tupleCon(), null, List.of(elemB1), fold1)));
      Expr fold0 = primCase(fb0, Rep.INT,
          op("+#", fm.swapped()
              ? List.of(var(elemB0.id()),
                  var(h.args().get(fm.accPos()).id()))
              : List.of(var(h.args().get(fm.accPos()).id()),
                  var(elemB0.id())), INT),
          load1);
      Expr load0 = new CaseE(
          op("indexArray#", List.of(
              var(h.args().get(fm.arrPos()).id()),
              var(h.args().get(h.idxPos()).id())),
              List.of(Rep.LIFTED)),
          tb0, fm.loadAltType(),
          List.of(new Alt("data", fm.tupleCon(), null, List.of(elemB0), fold0)));
      return rebuildLoopBody(c, l, b, loop, h, arrayDispatch(c, h, ip1B, load0));
    }
    AWriteMatch wm = matchArrayFill(h);
    if (wm != null) {
      Binder ip1B = new Binder(c.mint("ip1"), INT, false);
      Binder idx2B = new Binder(c.mint("idx2"), INT, false);
      Binder w0B = new Binder(c.mint("w0"), List.of(Rep.VOID), false);
      Binder w1B = new Binder(c.mint("w1"), List.of(Rep.VOID), false);
      // Recover the scalar tail argument template (val threads unchanged).
      App scalarTail = (App) lastTail(h);
      List<Arg> tailArgs = new ArrayList<>(scalarTail.args());
      tailArgs.set(h.idxPos(), var(idx2B.id()));
      tailArgs.set(wm.statePos(), var(w1B.id()));
      Expr tail = primCase(idx2B, Rep.INT,
          op("+#", List.of(var(ip1B.id()), new LitArg(intLit("1"))), INT),
          new App(scalarTail.fun(), List.copyOf(tailArgs)));
      Arg valArg = var(h.args().get(wm.valPos()).id());
      Expr store1 = primCase(w1B, Rep.VOID,
          op("writeArray#", List.of(
              var(h.args().get(wm.arrPos()).id()), var(ip1B.id()), valArg,
              var(w0B.id())), List.of(Rep.VOID)),
          tail);
      Expr store0 = primCase(w0B, Rep.VOID,
          op("writeArray#", List.of(
              var(h.args().get(wm.arrPos()).id()),
              var(h.args().get(h.idxPos()).id()), valArg,
              var(h.args().get(wm.statePos()).id())), List.of(Rep.VOID)),
          store1);
      return rebuildLoopBody(c, l, b, loop, h, arrayDispatch(c, h, ip1B, store0));
    }
    return null;
  }

  /** The scalar tail App of a matched fold/fill body arm. */
  private static Expr lastTail(Head h) {
    Expr e = h.bodyArm();
    while (e instanceof CaseE ce && ce.alts().size() == 1) {
      e = ce.alts().get(0).rhs();
    }
    return e;
  }

}
