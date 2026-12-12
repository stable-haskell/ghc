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
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * General unboxed constant folding ({@code "int-word-const-fold"}).
 *
 * <p>Folds what the existing shape passes never evaluate: an {@link OpE}
 * over manifest unboxed literals, and a {@code prim} {@link CaseE} over a
 * manifest literal scrutinee. No benchmark, module, symbol, or literal is
 * recognized anywhere: every rule is keyed only on primop names, literal
 * kinds, and expression shapes. See Note [Unboxed Int/Word constant
 * folding].
 *
 * <p>Note [Unboxed Int/Word constant folding]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Two rules, both closed under the 64-bit machine model
 * (INV-COMP-003) and both producing only manifest literals:
 *
 * <ul>
 *   <li>{@code const-op-fold}: a single-result pure {@code primop} with
 *       all-literal {@code number} operands is replaced by its value.
 *       Covered lanes are the total machine-word operators: {@code +#},
 *       {@code -#}, {@code *#}, {@code andI#}, {@code orI#}, {@code
 *       xorI#}, {@code negateInt#}, {@code notI#} on {@code int}; {@code
 *       plusWord#}, {@code minusWord#}, {@code timesWord#}, {@code and#},
 *       {@code or#}, {@code xor#}, {@code not#} on {@code word}; the
 *       single-result shifts {@code uncheckedIShiftL#}, {@code
 *       uncheckedIShiftRA#}, {@code uncheckedIShiftRL#}, {@code
 *       uncheckedShiftL#}, {@code uncheckedShiftRL#}; the
 *       order predicates ({@code ==#}, {@code /=#}, {@code <#}, {@code
 *       <=#}, {@code >#}, {@code >=#} on {@code int}; {@code eqWord#},
 *       {@code neWord#}, {@code ltWord#}, {@code leWord#}, {@code
 *       gtWord#}, {@code geWord#} on {@code word}) which yield {@code
 *       int} {@code 1} or {@code 0}; and the total bit-reinterpret and
 *       width conversions ({@code int2Word#}, {@code word2Int#},
 *       {@code intToInt64#}, {@code int64ToWord64#}, {@code
 *       word32ToWord#}, {@code wordToWord32#}, {@code word8ToWord#},
 *       {@code wordToWord8#}). Java {@code long} arithmetic is
 *       two's-complement 64-bit, exactly the target word size, so
 *       add/sub/mul/bitwise/negate fold bit-identically; {@code quotInt#}
 *       and {@code remInt#} use truncating division like the emitter;
 *       {@code quotWord#} and {@code remWord#} use unsigned division;
 *       conversions reinterpret or narrow/widen the 64-bit pattern
 *       exactly like the emitter ({@code int2Word#}/{@code word2Int#} and
 *       {@code int64ToWord64#} reinterpret the bits, {@code intToInt64#}
 *       is the 64-bit identity, {@code word32ToWord#}/{@code
 *       word8ToWord#} zero-extend, {@code wordToWord32#}/{@code
 *       wordToWord8#} narrow modulo 2^32/2^8). Narrowing sources wider
 *       than their lane fail closed (a malformed literal the verifier
 *       would refuse first). Three error-adjacent shapes fail closed
 *       and keep the original site: a zero divisor (the program must
 *       still raise the divide-by-zero error), {@code quotInt#}/{@code
 *       remInt#} on {@code Long.MIN_VALUE} by {@code -1} (the only
 *       overflow edge), and any shift amount outside {@code [0, 64)}
 *       (the unchecked contract promises nothing there, so the pass
 *       assumes nothing). Multi-result primops ({@code quotRemInt#},
 *       {@code addIntC#}, {@code timesInt2#}, {@code mulIntMayOflo#}),
 *       the sign-extending {@code narrow*} family, floating-point
 *       primops, and every {@code primcall} or {@code foreign} call
 *       are never matched.</li>
 *   <li>{@code prim-lit-case}: {@code case LitE(l) of b { ... }} with a
 *       {@code prim} alternative type selects the unique matching {@code
 *       lit} arm by (kind, type, numeric value) equality, else the
 *       unique {@code default} arm, and substitutes the binder for the
 *       literal via {@link Substitution} (a literal duplicates no work
 *       and raises no effect, so the substitution is always sound when
 *       it succeeds). When the binder is absent from the taken {@code
 *       default} arm, the substitution is a no-op and the case only
 *       narrows to the single arm, preserving the scrutinee's forcing
 *       evaluation (see Note [Forcing cases over manifest values] in
 *       {@code FoldCasePass}). Fail-closed when no arm matches and
 *       there is no default, when two {@code lit} arms match, when the
 *       selected arm binds anything, or when substitution refuses. The
 *       companion {@code alg} case fold already lives in {@code
 *       PeepholeLicmPass}; this rule covers the {@code prim} half it
 *       never sees.</li>
 * </ul>
 *
 * <p>Note [Var-op algebraic identities]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * {@code var-op-identity}: a binary primop in either lane whose operands
 * are a variable plus a well-typed manifest literal (either order for the
 * commutative ops), or the same variable twice, folds by the machine-word
 * algebra: absorbent literals ({@code x andI# 0 = 0}, {@code x *# 0 = 0},
 * {@code x orI# (-1) = -1}), identity literals ({@code x +# 0 = x},
 * {@code x andI# (-1) = x}, {@code x <<# 0 = x}, ...), self-cancellation
 * ({@code x -# x = 0}, {@code x xorI# x = 0}) and self-comparison
 * ({@code x ==# x = 1}, {@code x <# x = 0}, ...), plus {@code 0 -# x}
 * rewriting to {@code negateInt# x}. Bit patterns are compared as parsed
 * 64-bit values, so the word lane's all-ones literal (unsigned
 * {@code 2^64-1}) is the same {@code -1L} pattern as the int lane's.
 * Strictness is preserved without a binder-rep environment: a primop
 * operand in valid JSTG is already an evaluated unboxed value (the
 * verifier admits no other shape there), so returning the variable (in
 * the canonical zero-argument {@code App} variable form) or a manifest
 * literal drops no unevaluated thunk and forces nothing new; the single
 * result rep is additionally required to match the lane (comparisons
 * yield {@code int}). Everything else fails closed and keeps the site:
 * non-trivial literals ({@code x andI# 255}), out-of-range shift amounts
 * (the unchecked contract promises nothing at {@code 64}), zero divisors,
 * distinct variables, and literals of the wrong lane type. Results are
 * {@code LitE}, a variable {@code App}, or one atomic {@code OpE}, so a
 * sweep still cannot enable a fold in an already-visited subtree beyond
 * what {@code prim-lit-case} already accounts for.
 *
 * <p>Note [Nested shift/mask reassociation]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * {@code nested-shift-mask}: JSTG primop operands are atomic, so a
 * nested shift/mask chain arrives as a let-bound (or case-bound)
 * zero-argument primop thunk feeding an outer primop. The sweep
 * threads a binder-key environment of those thunks (scope-correct:
 * let binders shadow outer entries, recursive groups contribute none,
 * a case binder maps to its {@code OpE} scrutinee) and reassociates
 * the provable pairs in two's-complement 64-bit arithmetic: same-kind
 * shifts compose by adding amounts ({@code (x <<# a) <<# b = x <<#
 * (a+b)} when {@code a+b < 64}), masks compose by conjunction
 * ({@code (x & m1) & m2 = x & (m1 & m2)}), and a shift-out/in pair at
 * equal amounts collapses to one mask ({@code (x <<# a) >>u# a = x &
 * ((-1) >>> a)} and its mirror). The result is a single {@code OpE}
 * over the inner variable operand, so no work is duplicated and the
 * thunk binder stays available to its other uses. Everything else
 * fails closed: sums reaching {@code 64} (outside the unchecked
 * contract), cross-lane or wrong-literal-type operands, non-literal
 * amounts, and inner operands that are not a bare variable.
 *
 * <p>Note [Bitmask composition and extremal compares]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * {@code bitmask-fold} strengthens both lanes without ever widening the
 * 64-bit contract. Nested (let-bound, via {@link #letBodyEnv}) bitwise
 * pairs reassociate exactly as masks do: {@code orI#} and {@code xorI#}
 * compose by disjunction/conjunction of the literal masks ({@code (x |
 * a) | b = x | (a | b)}, {@code (x ^ a) ^ b = x ^ (a ^ b)}), with the
 * absorbing outcomes folded ({@code a | b = -1} yields all-ones,
 * {@code a ^ b = 0} yields the bare variable, {@code a ^ b = -1} yields
 * one {@code notI#}/{@code not#}). Absorption collapses one level:
 * {@code (x & a) | a = x | a} and {@code (x | a) & a = x & a}. A mask
 * that only covers bits a shift has already vacated annihilates:
 * {@code (x <<# a) & m = 0} when {@code m >>> a = 0} and {@code (x
 * >>u# a) & m = 0} when {@code m << a = 0} (with {@code a} in
 * {@code [1, 64)}), and {@code (x >>a# a) <<# a = x & (-1 << a)} mirrors
 * the existing shift-out/in pair. Double negation cancels:
 * {@code notI# (notI# x) = x} (and the word lane). Directly, {@code x
 * xor# (-1)} rewrites to one {@code not#}. Finally, an order predicate
 * against the lane extremum is constant for every machine word
 * ({@code x <# MIN = 0}, {@code x <=# MAX = 1}, unsigned {@code x <u
 * 0 = 0}, {@code x <=u 2^64-1 = 1}, and mirrors), so it folds to
 * {@code 1}/{@code 0} in either operand order; equality against an
 * extremum is never constant and stays. Cross-lane pairs, non-literal
 * masks, live-bit masks, and non-extremal compares fail closed.
 *
 * <p>Note [Power-of-two and nested arithmetic reassociation (w293)]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Direct identities extend the multiply/divide lanes by the 64-bit bit
 * pattern of the literal: {@code x *# 2^k = x <<# k} and {@code x *#
 * (-1) = negateInt# x} (both operand orders for the commutative
 * multiply), {@code x quotInt# 1 = x}, {@code x remInt# 1 = 0}, unsigned
 * {@code x quotWord# 2^k = x >>u# k} and {@code x remWord# 2^k = x &
 * (2^k - 1)}. Signed division by a power of two is never a shift
 * (truncation toward zero differs from arithmetic shift) and division
 * or remainder by {@code -1} never folds (the {@code Long.MIN_VALUE}
 * edge traps), so both fail closed, as do non-power-of-two literals.
 * Nested add/subtract and multiply thunks join the let/case
 * environment ({@link #isNestedPrimop}) under the same
 * {@link #closureEnv} capture projection as the shift/mask family:
 * {@code (x + a) - b = x + (a - b)} and mirrors (a zero net yields the
 * bare variable), {@code (x * a) * b = x * (a * b)} with the
 * absorbing/identity products folded, and double {@code negateInt#}
 * cancels. All arithmetic wraps in two's-complement 64-bit {@code
 * long}, bit-identical to the emitter on both lanes.
 *
 * <p>Note [Same-var add, extremum minus, mul-shift compose, sign-known
 * compares (w296)]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * {@code x +# x = x <<# 1} (and the word lane): doubling is one left
 * shift in wrapping 64-bit arithmetic. {@code x -# MIN = x +# MIN}:
 * negation fixes the {@code Long.MIN_VALUE} bit pattern, so subtracting
 * it is adding it, in either lane. A multiply by a power of two
 * composes with a nested left shift into one shift by the summed
 * amount ({@code (x <<# a) *# 2^k = x <<# (a+k)}, and its mirror),
 * guarded by the same {@code [0, 64)} amount window as shift
 * composition. Finally an order predicate against {@code 0} over a
 * let-bound sign-clearing thunk is constant: {@code (x andI# m) >=# 0}
 * and {@code (x >>u# a) >=# 0} ({@code a >= 1}) always hold because the
 * inner result's sign bit is zero, and {@code <# 0} never does; the
 * mirrored literal-first spellings fold through
 * {@link #flipCompare}. Out-of-range amounts, negative masks, word-lane
 * comparisons, and non-zero comparison literals fail closed.
 *
 * <p>Termination: no rule creates a {@link CaseE}, and a reassociation
 * replaces the outer site with one {@link OpE} over a bare variable
 * (strictly less nesting), so the per-sweep {@link OpE} and {@link CaseE}
 * counts never grow and each firing strictly decreases one of them or
 * the nesting depth; the fixpoint loop ends
 * when a sweep rewrites nothing. One sweep is a single bottom-up walk
 * with no tables and no per-binding scans, so the pass is linear in the
 * document size.
 *
 * <p>See Note [Identity-stable no-op passes] in {@link JstgOpt}: every
 * helper returns its input reference unless a nested rewrite really
 * changed something, so a document with no foldable site costs one
 * discovery walk instead of a rebuild.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the sweep list is pre-sized from the binding
 * count (per-group bind lists are already lazy prefix-copies) and the
 * literal substitution uses an immutable singleton map. Every rewrite
 * decision is unchanged.
 */
public final class IntWordConstFoldPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "int-word-const-fold";

  /** Rule names for match/rewrite statistics. */
  public static final String CONST_OP_FOLD = "const-op-fold";
  public static final String VAR_OP_IDENTITY = "var-op-identity";
  public static final String NESTED_SHIFT_MASK = "nested-shift-mask";
  public static final String BITMASK_FOLD = "bitmask-fold";
  public static final String ARITH_REASSOC = "arith-reassoc";
  public static final String PRIM_LIT_CASE = "prim-lit-case";

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    OptCtx c = ctx == null ? new OptCtx() : ctx;
    Doc out = doc;
    boolean changed = false;
    while (true) {
      Sweep sweep = sweep(c, out);
      if (!sweep.changed()) {
        return changed ? sweep.doc() : doc;
      }
      changed = true;
      out = sweep.doc();
      // A bottom-up sweep already propagates parent-enabling folds: children
      // rewrite before their parents, so a const-op-fold can never enable a
      // new fold above it in a later sweep. Only a prim-lit-case that really
      // substituted a literal into an already-visited arm can enable one;
      // without that, the next sweep is provably a no-op walk, so skip it.
      if (!sweep.litFired()) {
        return out;
      }
    }
  }

  /** One bottom-up sweep; see Note [Unboxed Int/Word constant folding]. */
  private record Sweep(Doc doc, boolean changed, boolean litFired) {}

  /*
   * Note [Lazy group rebuild cse-simpl-b3]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A sweep over a fold-free document used to allocate one {@code
   * ArrayList} per top-level group just to rediscover the input binds.
   * The walk now reuses the input bind list until the first folded bind
   * and copies only then; the identity-stable contract (input document
   * back when nothing fires) is unchanged, and every fold decision is
   * byte-identical.
   */
  private static Sweep sweep(OptCtx ctx, Doc doc) {
    // Set when a prim-lit-case really substituted a literal (the only
    // sweep action that can enable a fold in an already-visited subtree).
    boolean[] litFired = {false};
    // Pre-sized sweep list; per-group bind lists are already lazy
    // prefix-copies (see Note [B3 Opt Pass Throughput]).
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        // See Note [Lazy group rebuild cse-simpl-b3].
        List<Bind> binds = null;
        boolean groupChanged = false;
        List<Bind> src = g.binds();
        for (int i = 0; i < src.size(); i++) {
          Bind b = src.get(i);
          Bind nb = rewriteBind(ctx, b, litFired, Map.of());
          if (nb != b && binds == null) {
            binds = new ArrayList<>(src.subList(0, i));
          }
          if (binds != null) {
            binds.add(nb);
          }
          groupChanged |= nb != b;
        }
        items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
        changed |= groupChanged;
      } else {
        items.add(item);
      }
    }
    // See Note [Identity-stable no-op passes] in JstgOpt.
    if (!changed) {
      return new Sweep(doc, false, false);
    }
    return new Sweep(new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface()), true, litFired[0]);
  }

  private static Bind rewriteBind(OptCtx ctx, Bind b, boolean[] litFired,
      Map<String, OpE> env) {
    if (b == null || !(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    Expr body = rewriteExpr(ctx, cl.body(), litFired, closureEnv(env, cl));
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  /**
   * Project {@code outer} across a nested {@link Closure} boundary: an outer
   * shift/mask mapping stays usable inside {@code cl.body()} only when the
   * replacement's operand variable is already in {@code cl.free()} and neither
   * key nor operand is shadowed by {@code cl.args()}. Keeping an uncaptured
   * outer local would introduce a free-variable reference that {@code JstgVerify}
   * rightly rejects.
   */
  private static Map<String, OpE> closureEnv(Map<String, OpE> outer, Closure cl) {
    if (outer.isEmpty()) {
      return outer;
    }
    Set<String> free = new HashSet<>();
    if (cl.free() != null) {
      for (Ident id : cl.free()) {
        if (id != null && id.key() != null) {
          free.add(id.key());
        }
      }
    }
    Set<String> shadowed = Set.of();
    if (cl.args() != null && !cl.args().isEmpty()) {
      shadowed = new HashSet<>();
      for (Binder bd : cl.args()) {
        if (bd != null && bd.id() != null && bd.id().key() != null) {
          shadowed.add(bd.id().key());
        }
      }
    }
    Map<String, OpE> out = null;
    for (Map.Entry<String, OpE> entry : outer.entrySet()) {
      if (shadowed.contains(entry.getKey())) {
        continue;
      }
      OpE op = entry.getValue();
      if (op == null || op.args() == null || op.args().isEmpty()) {
        continue;
      }
      Ident v0 = varOperand(op.args().get(0));
      if (v0 == null || shadowed.contains(v0.key()) || !free.contains(v0.key())) {
        continue;
      }
      if (out == null) {
        out = new HashMap<>();
      }
      out.put(entry.getKey(), op);
    }
    return out == null ? Map.of() : out;
  }

  private static Expr rewriteExpr(OptCtx ctx, Expr e, boolean[] litFired,
      Map<String, OpE> env) {
    if (e instanceof OpE o) {
      // OpE operands are atomic Args: no Expr children to visit first.
      // See Note [Same-var add, extremum minus, mul-shift compose,
      // sign-known compares (w296)]: a multiply or comparison over a
      // let-bound thunk is offered to the nested rules first, because
      // the direct fold would otherwise consume it as a shallower
      // identity over the thunk variable and hide the composition.
      Expr folded = nestedFirst(ctx, o, env);
      if (folded == null) {
        folded = foldOp(ctx, o);
      }
      if (folded == null) {
        folded = foldNestedShiftMask(ctx, o, env);
      }
      return folded == null ? e : folded;
    }
    if (e instanceof CaseE c) {
      // Cold case arm lives out of line so the hot walker stays small
      // enough to inline (see the C2 budget pins in
      // PerfOptCseSimplB3Check).
      return rewriteCaseExpr(ctx, c, litFired, env);
    }
    if (e instanceof LetE l) {
      List<Bind> binds = null;
      if (l.binds() != null) {
        for (int i = 0; i < l.binds().size(); i++) {
          Bind b = l.binds().get(i);
          Bind nb = b == null ? null : rewriteBind(ctx, b, litFired, env);
          if (nb != b) {
            if (binds == null) {
              binds = new ArrayList<>(l.binds());
            }
            binds.set(i, nb);
          }
        }
      }
      // See Note [Nested shift/mask reassociation]: the body sees this
      // group's own shift/mask thunks; bind right-hand sides were
      // rewritten under the outer environment above.
      Expr body = l.body() == null ? null
          : rewriteExpr(ctx, l.body(), litFired,
              letBodyEnv(env, binds == null ? l.binds() : binds, l.rec()));
      if (binds == null && body == l.body()) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr inner = t.body() == null ? null : rewriteExpr(ctx, t.body(), litFired, env);
      if (inner == t.body()) {
        return e;
      }
      return new TickE(t.tick(), inner);
    }
    return e;
  }

  /**
   * Cold {@code CaseE} arm of {@link #rewriteExpr}: pure move, no
   * decision change.
   */
  private static Expr rewriteCaseExpr(OptCtx ctx, CaseE c, boolean[] litFired,
      Map<String, OpE> env) {
    Expr scrut = c.scrut() == null ? null : rewriteExpr(ctx, c.scrut(), litFired, env);
    // See Note [Nested shift/mask reassociation]: arms see the case
    // binder mapped to a shift/mask scrutinee primop (and no stale entry
    // for the binder key from an outer scope).
    Map<String, OpE> altEnv = env;
    if (c.binder() != null && c.binder().id() != null && c.binder().id().key() != null) {
      OpE scrutOp = scrut instanceof OpE so ? nestedOpOf(so) : null;
      Map<String, OpE> copy = new HashMap<>(env);
      copy.remove(c.binder().id().key());
      if (scrutOp != null) {
        copy.put(c.binder().id().key(), scrutOp);
      }
      altEnv = copy;
    }
    List<Alt> alts = null;
    if (c.alts() != null) {
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        if (a == null || a.rhs() == null) {
          continue;
        }
        Expr rhs = rewriteExpr(ctx, a.rhs(), litFired, altEnv);
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
    }
    CaseE rebuilt = c;
    if ((scrut != c.scrut()) || alts != null) {
      rebuilt = new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    PrimFold folded = foldPrimLitCase(ctx, rebuilt);
    if (folded == null) {
      return rebuilt;
    }
    if (folded.substituted()) {
      litFired[0] = true;
    }
    return folded.expr();
  }

  // ------------------------------------------------------- nested-shift-mask

  /** True for the shift/mask primop names the reassociation composes. */
  private static boolean isNestedPrimop(String name) {
    return switch (name) {
      case "andI#", "and#", "orI#", "or#", "xorI#", "xor#", "notI#", "not#",
          "uncheckedIShiftL#", "uncheckedIShiftRA#",
          "uncheckedIShiftRL#", "uncheckedShiftL#", "uncheckedShiftRL#",
          "+#", "-#", "plusWord#", "minusWord#", "*#", "timesWord#", "negateInt#" -> true;
      default -> false;
    };
  }

  /** True for the unary bitwise complement primop names (one per lane). */
  private static boolean isNotPrimop(String name) {
    return "notI#".equals(name) || "not#".equals(name);
  }

  /** True for the unary nested primop names (complements and int negation). */
  private static boolean isUnaryNestedPrimop(String name) {
    return isNotPrimop(name) || "negateInt#".equals(name);
  }

  /** Shift-family tag: {@code L}, {@code RA}, {@code RL}, or empty. */
  private static String shiftKind(String name) {
    return switch (name) {
      case "uncheckedIShiftL#", "uncheckedShiftL#" -> "L";
      case "uncheckedIShiftRA#" -> "RA";
      case "uncheckedIShiftRL#", "uncheckedShiftRL#" -> "RL";
      default -> "";
    };
  }

  /**
   * The primop of {@code e} when it is a single-result shift/mask
   * primop site eligible for the environment, else null. See Note
   * [Nested shift/mask reassociation].
   */
  private static OpE nestedOpOf(Expr e) {
    if (!(e instanceof OpE o) || o.op() == null || !"primop".equals(o.op().k())
        || o.op().name() == null || !isNestedPrimop(o.op().name())
        || o.args() == null || o.args().size() != (isUnaryNestedPrimop(o.op().name()) ? 1 : 2)
        || o.resultReps() == null
        || o.resultReps().size() != 1 || o.resultReps().get(0) == null) {
      return null;
    }
    return o;
  }

  /**
   * Body environment for one let group: outer entries shadowed by the
   * group's binder keys, plus the group's own zero-argument shift/mask
   * thunks (non-recursive groups only; a recursive thunk may read its
   * siblings, so it never enters the environment). The binder's single
   * representation must match the primop result representation.
   */
  private static Map<String, OpE> letBodyEnv(Map<String, OpE> env, List<Bind> binds,
      boolean rec) {
    if (binds == null || binds.isEmpty()) {
      return env;
    }
    Map<String, OpE> out = new HashMap<>(env);
    for (Bind b : binds) {
      if (b != null && b.binder() != null && b.binder().id() != null
          && b.binder().id().key() != null) {
        out.remove(b.binder().id().key());
      }
    }
    if (!rec) {
      for (Bind b : binds) {
        if (b == null || b.binder() == null || b.binder().id() == null
            || b.binder().id().key() == null || b.binder().reps() == null
            || b.binder().reps().size() != 1 || b.binder().reps().get(0) == null
            || !(b.rhs() instanceof Closure cl) || cl.args() == null
            || !cl.args().isEmpty()) {
          continue;
        }
        OpE op = nestedOpOf(cl.body());
        if (op != null && op.resultReps().get(0).kind() == b.binder().reps().get(0).kind()) {
          out.put(b.binder().id().key(), op);
        }
      }
    }
    return out;
  }

  /**
   * Offer a multiply/comparison over a let-bound variable to the nested
   * rules before the direct fold. See Note [Same-var add, extremum
   * minus, mul-shift compose, sign-known compares (w296)]. Returns null
   * for every other shape so the direct fold keeps first claim there.
   */
  private static Expr nestedFirst(OptCtx ctx, OpE o, Map<String, OpE> env) {
    if (env == null || env.isEmpty() || o.op() == null || o.op().name() == null
        || o.args() == null || o.args().size() != 2) {
      return null;
    }
    String name = o.op().name();
    if (!isMulOp(name) && !isComparisonOp(name)) {
      return null;
    }
    Ident v0 = varOperand(o.args().get(0));
    Ident v1 = varOperand(o.args().get(1));
    if ((v0 == null || !env.containsKey(v0.key()))
        && (v1 == null || !env.containsKey(v1.key()))) {
      return null;
    }
    return foldNestedShiftMask(ctx, o, env);
  }

  /**
   * Constant outcome of an int order predicate against {@code 0} over a
   * let-bound sign-clearing thunk. See Note [Same-var add, extremum
   * minus, mul-shift compose, sign-known compares (w296)]. Returns null
   * (fail closed) on any other shape: a word-lane predicate, a non-zero
   * literal, a negative mask, a zero logical-shift amount, or an inner
   * primop outside the sign-clearing pair.
   */
  private static Expr foldSignKnownCompare(OptCtx ctx, OpE o, String name, IntLane lane,
      Map<String, OpE> env) {
    if (lane != IntLane.INT) {
      return null;
    }
    Ident var = null;
    String op = null;
    Long l1 = litOperand(name, 1, o.args().get(1), lane);
    Long l0 = litOperand(name, 0, o.args().get(0), lane);
    Ident v0 = varOperand(o.args().get(0));
    Ident v1 = varOperand(o.args().get(1));
    if (v0 != null && l1 != null && l1 == 0L) {
      var = v0;
      op = name;
    } else if (v1 != null && l0 != null && l0 == 0L) {
      var = v1;
      op = flipCompare(name);
    }
    if (var == null) {
      return null;
    }
    OpE inner = env.get(var.key());
    if (inner == null || inner.op() == null || inner.op().name() == null
        || inner.args() == null || inner.args().size() != 2
        || inner.resultReps() == null || inner.resultReps().size() != 1
        || inner.resultReps().get(0) == null
        || inner.resultReps().get(0).kind() != Rep.Kind.INT
        || varOperand(inner.args().get(0)) == null) {
      return null;
    }
    String inName = inner.op().name();
    boolean signClear;
    if ("andI#".equals(inName)) {
      Long m = litOperand(inName, 1, inner.args().get(1), lane);
      signClear = m != null && m >= 0;
    } else if ("uncheckedIShiftRL#".equals(inName)) {
      Long a = litOperand(inName, 1, inner.args().get(1), lane);
      signClear = a != null && a >= 1 && a < 64;
    } else {
      signClear = false;
    }
    if (!signClear) {
      return null;
    }
    Long r;
    if (">=#".equals(op)) {
      r = Long.valueOf(1L);
    } else if ("<#".equals(op)) {
      r = Long.valueOf(0L);
    } else {
      return null;
    }
    ctx.recordMatch(NAME, BITMASK_FOLD);
    ctx.recordRewrite(NAME, BITMASK_FOLD);
    return litResult(lane, name, r);
  }

  /**
   * Reassociate one outer shift/mask primop over a variable bound to an
   * inner shift/mask primop in {@code env}. See Note [Nested shift/mask
   * reassociation]. Returns null (fail closed) on any other shape.
   */
  private static Expr foldNestedShiftMask(OptCtx ctx, OpE o, Map<String, OpE> env) {
    if (env == null || env.isEmpty() || o.op() == null || !"primop".equals(o.op().k())
        || o.op().name() == null || o.args() == null
        || o.args().size() != (isUnaryNestedPrimop(o.op().name()) ? 1 : 2)
        || o.resultReps() == null || o.resultReps().size() != 1
        || o.resultReps().get(0) == null) {
      return null;
    }
    String name = o.op().name();
    // See Note [Same-var add, extremum minus, mul-shift compose,
    // sign-known compares (w296)]: comparisons are not nested primops;
    // they compose only by the sign-known rule (int lane, int result).
    if (isComparisonOp(name)) {
      IntLane cmpLane = laneOf(name);
      if (cmpLane != IntLane.INT || o.resultReps().get(0).kind() != Rep.Kind.INT) {
        return null;
      }
      return foldSignKnownCompare(ctx, o, name, cmpLane, env);
    }
    if (!isNestedPrimop(name)) {
      return null;
    }
    IntLane lane = laneOf(name);
    if (lane == null || lane == IntLane.CONV
        || o.resultReps().get(0).kind() != (lane == IntLane.INT ? Rep.Kind.INT : Rep.Kind.WORD)) {
      return null;
    }
    // See Note [Bitmask composition and extremal compares]: the unary
    // lane composes with itself only by cancellation.
    if (isNotPrimop(name)) {
      return foldDoubleNegation(ctx, o, name, lane, env);
    }
    // See Note [Power-of-two and nested arithmetic reassociation (w293)]:
    // double negation in the int lane cancels like double complement.
    if ("negateInt#".equals(name)) {
      return foldDoubleNegate(ctx, o, env);
    }
    Ident v0 = varOperand(o.args().get(0));
    if (v0 == null) {
      return null;
    }
    OpE inner = env.get(v0.key());
    if (inner == null || inner.op() == null || inner.op().name() == null
        || inner.args() == null || inner.args().size() != 2
        || inner.resultReps() == null || inner.resultReps().size() != 1
        || inner.resultReps().get(0) == null
        || inner.resultReps().get(0).kind() != o.resultReps().get(0).kind()) {
      return null;
    }
    String inName = inner.op().name();
    if (laneOf(inName) != lane || !isNestedPrimop(inName)) {
      return null;
    }
    Ident x = varOperand(inner.args().get(0));
    Long i1 = litOperand(inName, 1, inner.args().get(1), lane);
    if (x == null && isMulOp(inName)) {
      // See Note [Same-var add, extremum minus, mul-shift compose,
      // sign-known compares (w296)]: a commutative multiply may spell
      // its literal first; the variable operand is still the value.
      x = varOperand(inner.args().get(1));
      i1 = litOperand(inName, 0, inner.args().get(0), lane);
    }
    Long o1 = litOperand(name, 1, o.args().get(1), lane);
    if (x == null || i1 == null || o1 == null) {
      return null;
    }
    // See Note [Power-of-two and nested arithmetic reassociation (w293)].
    Expr arith = foldArithReassoc(ctx, o, name, inName, lane, x, i1, o1);
    if (arith != null) {
      return arith;
    }
    String outName = null;
    Long outLit = null;
    String litType = null;
    String rule = NESTED_SHIFT_MASK;
    String outerKind = shiftKind(name);
    String innerKind = shiftKind(inName);
    // See Note [Bitmask composition and extremal compares].
    boolean orPair = ("orI#".equals(name) && "orI#".equals(inName))
        || ("or#".equals(name) && "or#".equals(inName));
    boolean xorPair = ("xorI#".equals(name) && "xorI#".equals(inName))
        || ("xor#".equals(name) && "xor#".equals(inName));
    boolean absorbOr = ("orI#".equals(name) && "andI#".equals(inName))
        || ("or#".equals(name) && "and#".equals(inName));
    boolean absorbAnd = ("andI#".equals(name) && "orI#".equals(inName))
        || ("and#".equals(name) && "or#".equals(inName));
    boolean andOuter = "andI#".equals(name) || "and#".equals(name);
    if (!outerKind.isEmpty() && outerKind.equals(innerKind)) {
      if (!inShiftRange(i1) || !inShiftRange(o1) || i1 + o1 >= 64) {
        return null;
      }
      outName = name;
      outLit = i1 + o1;
      litType = "int";
    } else if (("andI#".equals(name) && "andI#".equals(inName))
        || ("and#".equals(name) && "and#".equals(inName))) {
      outName = name;
      outLit = i1 & o1;
      litType = lane == IntLane.INT ? "int" : "word";
    } else if ("RL".equals(outerKind) && "L".equals(innerKind) && i1.equals(o1)
        && inShiftRange(i1)) {
      outName = lane == IntLane.INT ? "andI#" : "and#";
      outLit = -1L >>> i1;
      litType = lane == IntLane.INT ? "int" : "word";
    } else if ("L".equals(outerKind) && "RL".equals(innerKind) && i1.equals(o1)
        && inShiftRange(i1)) {
      outName = lane == IntLane.INT ? "andI#" : "and#";
      outLit = -1L << i1;
      litType = lane == IntLane.INT ? "int" : "word";
    } else if (orPair) {
      long v = i1 | o1;
      if (v == -1L) {
        ctx.recordMatch(NAME, BITMASK_FOLD);
        ctx.recordRewrite(NAME, BITMASK_FOLD);
        return litResult(lane, name, -1L);
      }
      outName = name;
      outLit = v;
      litType = lane == IntLane.INT ? "int" : "word";
      rule = BITMASK_FOLD;
    } else if (xorPair) {
      long v = i1 ^ o1;
      if (v == 0) {
        ctx.recordMatch(NAME, BITMASK_FOLD);
        ctx.recordRewrite(NAME, BITMASK_FOLD);
        return new App(x, List.of());
      }
      if (v == -1L) {
        ctx.recordMatch(NAME, BITMASK_FOLD);
        ctx.recordRewrite(NAME, BITMASK_FOLD);
        return notOf(o, x, lane);
      }
      outName = name;
      outLit = v;
      litType = lane == IntLane.INT ? "int" : "word";
      rule = BITMASK_FOLD;
    } else if ((absorbOr || absorbAnd) && i1.equals(o1)) {
      // (x & a) | a = x | a and (x | a) & a = x & a: one level drops.
      outName = name;
      outLit = i1;
      litType = lane == IntLane.INT ? "int" : "word";
      rule = BITMASK_FOLD;
    } else if ("L".equals(outerKind) && "RA".equals(innerKind) && i1.equals(o1)
        && inShiftRange(i1)) {
      // Arithmetic shift right then left at one amount keeps sign bits
      // replicated above the cut: exactly the low-mask mirror above.
      outName = lane == IntLane.INT ? "andI#" : "and#";
      outLit = -1L << i1;
      litType = lane == IntLane.INT ? "int" : "word";
    } else if (andOuter && "L".equals(innerKind) && inShiftRange(i1) && i1 > 0
        && (o1 >>> i1) == 0) {
      // The mask covers only bits the left shift vacated: result is 0.
      ctx.recordMatch(NAME, BITMASK_FOLD);
      ctx.recordRewrite(NAME, BITMASK_FOLD);
      return litResult(lane, name, 0);
    } else if (andOuter && "RL".equals(innerKind) && inShiftRange(i1) && i1 > 0
        && (o1 << i1) == 0) {
      // The mask covers only bits the logical shift vacated: result is 0.
      ctx.recordMatch(NAME, BITMASK_FOLD);
      ctx.recordRewrite(NAME, BITMASK_FOLD);
      return litResult(lane, name, 0);
    } else if ("L".equals(outerKind) && isMulOp(inName) && isPow2Bits(i1)
        && inShiftRange(o1) && o1 + Long.numberOfTrailingZeros(i1) < 64) {
      // See Note [Same-var add, extremum minus, mul-shift compose,
      // sign-known compares (w296)]: (x * 2^k) << a = x << (k + a).
      outName = name;
      outLit = o1 + Long.numberOfTrailingZeros(i1);
      litType = "int";
    } else if ("L".equals(innerKind) && isMulOp(name) && isPow2Bits(o1)
        && inShiftRange(i1) && i1 + Long.numberOfTrailingZeros(o1) < 64) {
      // (x << a) * 2^k = x << (a + k), in the lane's left-shift spelling.
      outName = lane == IntLane.INT ? "uncheckedIShiftL#" : "uncheckedShiftL#";
      outLit = i1 + Long.numberOfTrailingZeros(o1);
      litType = "int";
    } else {
      return null;
    }
    ctx.recordMatch(NAME, rule);
    Op orig = o.op();
    Expr out = new OpE(new Op(orig.k(), outName, orig.unit(), orig.conv(), orig.safety(),
        orig.target(), orig.isFunction()),
        List.of(new VarArg(x),
            new LitArg(new Lit("number", litType, format(lane, outName, outLit),
                null, null, null, null, null))),
        o.resultReps(), null);
    ctx.recordRewrite(NAME, rule);
    return out;
  }

  /**
   * Cancel a double negation over a let-bound complement thunk. See
   * Note [Bitmask composition and extremal compares]. Returns null
   * (fail closed) on any other shape: mixed lanes, a non-complement
   * inner primop, or a non-variable inner operand.
   */
  private static Expr foldDoubleNegation(OptCtx ctx, OpE o, String name, IntLane lane,
      Map<String, OpE> env) {
    Ident v0 = varOperand(o.args().get(0));
    if (v0 == null) {
      return null;
    }
    OpE inner = env.get(v0.key());
    if (inner == null || inner.op() == null || !name.equals(inner.op().name())
        || inner.args() == null || inner.args().size() != 1
        || inner.resultReps() == null || inner.resultReps().size() != 1
        || inner.resultReps().get(0) == null
        || inner.resultReps().get(0).kind() != o.resultReps().get(0).kind()) {
      return null;
    }
    Ident x = varOperand(inner.args().get(0));
    if (x == null) {
      return null;
    }
    ctx.recordMatch(NAME, BITMASK_FOLD);
    ctx.recordRewrite(NAME, BITMASK_FOLD);
    return new App(x, List.of());
  }

  /**
   * Cancel {@code negateInt# (negateInt# x)} over a let-bound thunk. See
   * Note [Power-of-two and nested arithmetic reassociation (w293)].
   * Returns null (fail closed) on any other shape.
   */
  private static Expr foldDoubleNegate(OptCtx ctx, OpE o, Map<String, OpE> env) {
    Ident v0 = varOperand(o.args().get(0));
    if (v0 == null) {
      return null;
    }
    OpE inner = env.get(v0.key());
    if (inner == null || inner.op() == null || !"negateInt#".equals(inner.op().name())
        || inner.args() == null || inner.args().size() != 1
        || inner.resultReps() == null || inner.resultReps().size() != 1
        || inner.resultReps().get(0) == null
        || inner.resultReps().get(0).kind() != o.resultReps().get(0).kind()) {
      return null;
    }
    Ident x = varOperand(inner.args().get(0));
    if (x == null) {
      return null;
    }
    ctx.recordMatch(NAME, ARITH_REASSOC);
    ctx.recordRewrite(NAME, ARITH_REASSOC);
    return new App(x, List.of());
  }

  /** True for {@code +#}/{@code -#}/{@code plusWord#}/{@code minusWord#}. */
  private static boolean isAddSubOp(String name) {
    return "+#".equals(name) || "-#".equals(name)
        || "plusWord#".equals(name) || "minusWord#".equals(name);
  }

  /** True for {@code *#}/{@code timesWord#}. */
  private static boolean isMulOp(String name) {
    return "*#".equals(name) || "timesWord#".equals(name);
  }

  /**
   * Reassociate one outer add/subtract or multiply primop over a
   * let-bound inner primop of the same family and lane. See Note
   * [Power-of-two and nested arithmetic reassociation (w293)]. Returns
   * null (fail closed) on any cross-family or cross-lane pair.
   */
  private static Expr foldArithReassoc(OptCtx ctx, OpE o, String name, String inName,
      IntLane lane, Ident x, long i1, long o1) {
    if (isAddSubOp(name) && isAddSubOp(inName)) {
      long net = ("-#".equals(inName) || "minusWord#".equals(inName) ? -i1 : i1)
          + ("-#".equals(name) || "minusWord#".equals(name) ? -o1 : o1);
      ctx.recordMatch(NAME, ARITH_REASSOC);
      ctx.recordRewrite(NAME, ARITH_REASSOC);
      if (net == 0) {
        return new App(x, List.of());
      }
      String plus = lane == IntLane.INT ? "+#" : "plusWord#";
      return litBinOp(o, plus, x, lane == IntLane.INT ? "int" : "word",
          format(lane, plus, net));
    }
    if (isMulOp(name) && isMulOp(inName)) {
      long prod = i1 * o1;
      ctx.recordMatch(NAME, ARITH_REASSOC);
      ctx.recordRewrite(NAME, ARITH_REASSOC);
      if (prod == 0) {
        return litResult(lane, name, 0);
      }
      if (prod == 1) {
        return new App(x, List.of());
      }
      return litBinOp(o, name, x, lane == IntLane.INT ? "int" : "word",
          format(lane, name, prod));
    }
    return null;
  }

  /** One binary primop {@code name var lit} in {@code o}'s field shape and reps. */
  private static Expr litBinOp(OpE o, String name, Ident var, String litType, String litVal) {
    Op orig = o.op();
    return new OpE(new Op(orig.k(), name, orig.unit(), orig.conv(), orig.safety(),
        orig.target(), orig.isFunction()),
        List.of(new VarArg(var),
            new LitArg(new Lit("number", litType, litVal, null, null, null, null, null))),
        o.resultReps(), null);
  }

  /** One complement primop over {@code var} in {@code o}'s lane and reps. */
  private static Expr notOf(OpE o, Ident var, IntLane lane) {
    Op orig = o.op();
    String notName = lane == IntLane.INT ? "notI#" : "not#";
    return new OpE(new Op(orig.k(), notName, orig.unit(), orig.conv(), orig.safety(),
        orig.target(), orig.isFunction()), List.of(new VarArg(var)), o.resultReps(), null);
  }

  // ------------------------------------------------------------ const-op-fold

  /**
   * Fold one all-literal pure single-result Int#/Word# primop.
   * See Note [Unboxed Int/Word constant folding]. Returns null (fail
   * closed) on any non-matching shape, unparseable literal, or
   * error-adjacent input.
   */
  private static Expr foldOp(OptCtx ctx, OpE o) {
    if (o.op() == null || !"primop".equals(o.op().k()) || o.op().name() == null
        || o.args() == null || o.resultReps() == null) {
      return null;
    }
    String name = o.op().name();
    IntLane lane = laneOf(name);
    if (lane == null || !isArityOk(name, o.args().size())) {
      return null;
    }
    Expr identity = foldIdentity(ctx, o, name, lane);
    if (identity != null) {
      return identity;
    }
    long[] vals = new long[o.args().size()];
    for (int i = 0; i < o.args().size(); i++) {
      Arg a = o.args().get(i);
      if (!(a instanceof LitArg la) || la.lit() == null
          || !"number".equals(la.lit().kind()) || la.lit().type() == null
          || la.lit().value() == null) {
        return null;
      }
      String want = lane.operandType(name, i);
      if (!want.equals(la.lit().type())) {
        return null;
      }
      Long parsed = needsUnsignedParse(la.lit().type()) ? parseWord(la.lit().value())
          : parseInt(la.lit().value());
      if (parsed == null) {
        return null;
      }
      vals[i] = parsed;
    }
    ctx.recordMatch(NAME, CONST_OP_FOLD);
    Long result = eval(name, vals);
    if (result == null) {
      return null;
    }
    ctx.recordRewrite(NAME, CONST_OP_FOLD);
    return new LitE(new Lit("number", lane.resultType(name), format(lane, name, result),
        null, null, null, null, null));
  }

  /**
   * Fold one variable/literal or same-variable algebraic identity. See
   * Note [Var-op algebraic identities]. Returns null (fail closed) on any
   * other shape.
   */
  private static Expr foldIdentity(OptCtx ctx, OpE o, String name, IntLane lane) {
    if (lane == IntLane.CONV || o.args().size() != 2 || o.resultReps() == null
        || o.resultReps().size() != 1 || o.resultReps().get(0) == null) {
      return null;
    }
    Rep.Kind resultKind = o.resultReps().get(0).kind();
    boolean comparison = isComparisonOp(name);
    if (comparison ? resultKind != Rep.Kind.INT
        : resultKind != (lane == IntLane.INT ? Rep.Kind.INT : Rep.Kind.WORD)) {
      return null;
    }
    Ident v0 = varOperand(o.args().get(0));
    Ident v1 = varOperand(o.args().get(1));
    Long l0 = litOperand(name, 0, o.args().get(0), lane);
    Long l1 = litOperand(name, 1, o.args().get(1), lane);
    Expr out = null;
    if (v0 != null && v1 != null && v0.key().equals(v1.key())) {
      out = switch (name) {
        // See Note [Same-var add, extremum minus, mul-shift compose,
        // sign-known compares (w296)]: x + x doubles, one left shift.
        case "+#", "plusWord#" -> shiftBy(o,
            lane == IntLane.INT ? "uncheckedIShiftL#" : "uncheckedShiftL#", v0, 1);
        case "-#", "minusWord#", "xorI#", "xor#" -> litResult(lane, name, 0);
        case "==#", "eqWord#", "<=#", "leWord#", ">=#", "geWord#" -> litResult(lane, name, 1);
        case "/=#", "neWord#", "<#", "ltWord#", ">#", "gtWord#" -> litResult(lane, name, 0);
        case "andI#", "and#", "orI#", "or#" -> new App(v0, List.of());
        default -> null;
      };
    } else if (v0 != null && l1 != null) {
      out = varLitIdentity(lane, name, o, v0, l1, true);
    } else if (v1 != null && l0 != null
        && (isCommutativeOp(name) || isComparisonOp(name))) {
      out = varLitIdentity(lane, name, o, v1, l0, false);
    } else if ("-#".equals(name) && l0 != null && l0 == 0L && v1 != null) {
      Op orig = o.op();
      out = new OpE(new Op(orig.k(), "negateInt#", orig.unit(), orig.conv(), orig.safety(),
          orig.target(), orig.isFunction()), List.of(new VarArg(v1)), o.resultReps(), null);
    }
    if (out == null) {
      return null;
    }
    ctx.recordMatch(NAME, VAR_OP_IDENTITY);
    ctx.recordRewrite(NAME, VAR_OP_IDENTITY);
    return out;
  }

  /** Identity for {@code var <op> lit} ({@code varFirst}) or its mirror. */
  private static Expr varLitIdentity(IntLane lane, String name, OpE o, Ident var, long lit,
      boolean varFirst) {
    if (isComparisonOp(name)) {
      Long r = extremalCompare(lane, name, lit, varFirst);
      return r == null ? null : litResult(lane, name, r);
    }
    return switch (name) {
      case "andI#", "and#" -> lit == 0 ? litResult(lane, name, 0)
          : lit == -1L ? new App(var, List.of()) : null;
      case "orI#", "or#" -> lit == 0 ? new App(var, List.of())
          : lit == -1L ? litResult(lane, name, -1L) : null;
      case "xorI#", "xor#" -> lit == 0 ? new App(var, List.of())
          : lit == -1L ? notOf(o, var, lane) : null;
      case "+#", "plusWord#" -> lit == 0 ? new App(var, List.of()) : null;
      case "*#", "timesWord#" -> mulIdentity(lane, name, o, var, lit);
      case "quotInt#" -> varFirst && lit == 1 ? new App(var, List.of()) : null;
      case "quotWord#" -> quotWordIdentity(o, var, lit, varFirst);
      case "remInt#" -> varFirst && lit == 1 ? litResult(lane, name, 0) : null;
      case "remWord#" -> remWordIdentity(lane, o, var, lit, varFirst);
      case "-#", "minusWord#" -> minusIdentity(lane, name, o, var, lit, varFirst);
      case "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
          "uncheckedShiftL#", "uncheckedShiftRL#" ->
          varFirst && lit == 0 ? new App(var, List.of()) : null;
      default -> null;
    };
  }

  /**
   * Subtract identity: {@code x - 0 = x}, and {@code x - MIN = x + MIN}
   * because negation fixes the {@code Long.MIN_VALUE} bit pattern in
   * both lanes. See Note [Same-var add, extremum minus, mul-shift
   * compose, sign-known compares (w296)]. Returns null (fail closed)
   * for a literal-first form or any other literal.
   */
  private static Expr minusIdentity(IntLane lane, String name, OpE o, Ident var, long lit,
      boolean varFirst) {
    if (!varFirst) {
      return null;
    }
    if (lit == 0) {
      return new App(var, List.of());
    }
    if (lit != Long.MIN_VALUE) {
      return null;
    }
    String plus = lane == IntLane.INT ? "+#" : "plusWord#";
    return litBinOp(o, plus, var, lane == IntLane.INT ? "int" : "word",
        format(lane, plus, lit));
  }

  /**
   * Multiply identity by bit pattern. See Note [Power-of-two and nested
   * arithmetic reassociation (w293)]: zero/one fold as before, int
   * {@code -1} becomes {@code negateInt#}, and a power-of-two pattern
   * {@code 2^k} (either operand order, the multiply is commutative)
   * becomes a left shift by {@code k} in {@code [1, 64)}.
   */
  private static Expr mulIdentity(IntLane lane, String name, OpE o, Ident var, long lit) {
    if (lit == 0) {
      return litResult(lane, name, 0);
    }
    if (lit == 1) {
      return new App(var, List.of());
    }
    if (lane == IntLane.INT && lit == -1L) {
      Op orig = o.op();
      return new OpE(new Op(orig.k(), "negateInt#", orig.unit(), orig.conv(), orig.safety(),
          orig.target(), orig.isFunction()), List.of(new VarArg(var)), o.resultReps(), null);
    }
    if (!isPow2Bits(lit)) {
      return null;
    }
    String shift = lane == IntLane.INT ? "uncheckedIShiftL#" : "uncheckedShiftL#";
    return shiftBy(o, shift, var, Long.numberOfTrailingZeros(lit));
  }

  /**
   * Unsigned quotient by one or a power of two. See Note
   * [Power-of-two and nested arithmetic reassociation (w293)]. Returns
   * null (fail closed) for a literal-first form or any other divisor.
   */
  private static Expr quotWordIdentity(OpE o, Ident var, long lit, boolean varFirst) {
    if (!varFirst) {
      return null;
    }
    if (lit == 1) {
      return new App(var, List.of());
    }
    if (!isPow2Bits(lit)) {
      return null;
    }
    return shiftBy(o, "uncheckedShiftRL#", var, Long.numberOfTrailingZeros(lit));
  }

  /**
   * Unsigned remainder by one or a power of two: {@code x remWord#
   * 2^k = x and# (2^k - 1)}. See Note [Power-of-two and nested
   * arithmetic reassociation (w293)]. Returns null (fail closed)
   * otherwise.
   */
  private static Expr remWordIdentity(IntLane lane, OpE o, Ident var, long lit,
      boolean varFirst) {
    if (!varFirst) {
      return null;
    }
    if (lit == 1) {
      return litResult(lane, "remWord#", 0);
    }
    if (!isPow2Bits(lit)) {
      return null;
    }
    return litBinOp(o, "and#", var, "word", Long.toUnsignedString(lit - 1));
  }

  /** One shift primop {@code var} by a manifest {@code int} amount {@code k}. */
  private static Expr shiftBy(OpE o, String name, Ident var, int k) {
    return litBinOp(o, name, var, "int", Integer.toString(k));
  }

  /** True when the 64-bit pattern is a single set bit: {@code 2^k}, {@code k < 64}. */
  private static boolean isPow2Bits(long v) {
    return v != 0 && (v & (v - 1)) == 0;
  }

  /**
   * Constant outcome of an order predicate against a lane extremum, or
   * null when the predicate varies with the variable. See Note
   * [Bitmask composition and extremal compares]: the literal-as-second
   * operand is normalized by flipping the predicate ({@code lit < x}
   * is {@code x > lit}), after which both the always-true extremum
   * ({@code x > MIN}, {@code x <= MAX}) and the always-false one
   * ({@code x < MIN}, {@code x > MAX}) fold; equality never does.
   */
  private static Long extremalCompare(IntLane lane, String name, long lit, boolean varFirst) {
    long lo = lane == IntLane.WORD ? 0L : Long.MIN_VALUE;
    long hi = lane == IntLane.WORD ? -1L : Long.MAX_VALUE;
    String op = varFirst ? name : flipCompare(name);
    return switch (op) {
      case "<#", "ltWord#" -> lit == lo ? Long.valueOf(0L) : null;
      case "<=#", "leWord#" -> lit == hi ? Long.valueOf(1L) : null;
      case ">#", "gtWord#" -> {
        if (lit == hi) {
          yield Long.valueOf(0L);
        }
        yield lit == lo ? Long.valueOf(1L) : null;
      }
      case ">=#", "geWord#" -> {
        if (lit == lo) {
          yield Long.valueOf(1L);
        }
        yield lit == hi ? Long.valueOf(0L) : null;
      }
      default -> null;
    };
  }

  /** The same predicate with operands swapped; equality maps to itself. */
  private static String flipCompare(String name) {
    return switch (name) {
      case "<#" -> ">#";
      case "<=#" -> ">=#";
      case ">#" -> "<#";
      case ">=#" -> "<=#";
      case "ltWord#" -> "gtWord#";
      case "leWord#" -> "geWord#";
      case "gtWord#" -> "ltWord#";
      case "geWord#" -> "leWord#";
      default -> name;
    };
  }

  /** Manifest literal result in the lane's result type; see Note [Var-op algebraic identities]. */
  private static Expr litResult(IntLane lane, String name, long value) {
    return new LitE(new Lit("number", lane.resultType(name), format(lane, name, value),
        null, null, null, null, null));
  }

  /** Variable operand ident, or null for any other arg shape. */
  private static Ident varOperand(Arg a) {
    if (a instanceof VarArg va && va.id() != null && va.id().key() != null) {
      return va.id();
    }
    return null;
  }

  /** Parsed literal operand in the lane's expected type, or null (fail closed). */
  private static Long litOperand(String name, int index, Arg a, IntLane lane) {
    if (!(a instanceof LitArg la) || la.lit() == null || !"number".equals(la.lit().kind())
        || la.lit().type() == null || la.lit().value() == null
        || !lane.operandType(name, index).equals(la.lit().type())) {
      return null;
    }
    return needsUnsignedParse(la.lit().type()) ? parseWord(la.lit().value())
        : parseInt(la.lit().value());
  }

  private static boolean isComparisonOp(String name) {
    return switch (name) {
      case "==#", "/=#", "<#", "<=#", ">#", ">=#",
          "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#" -> true;
      default -> false;
    };
  }

  private static boolean isCommutativeOp(String name) {
    return switch (name) {
      case "+#", "*#", "andI#", "orI#", "xorI#",
          "plusWord#", "timesWord#", "and#", "or#", "xor#" -> true;
      default -> false;
    };
  }

  /** Which 64-bit lane an op folds in; null when the op never folds. */
  private enum IntLane {
    INT, WORD, CONV;

    String operandType(String name, int index) {
      if (this == CONV) {
        return convOperandType(name);
      }
      if (this == INT) {
        return "int";
      }
      // Shift counts are Int# on both lanes (see Primops.shiftSpec).
      if (index == 1 && (name.equals("uncheckedShiftL#") || name.equals("uncheckedShiftRL#"))) {
        return "int";
      }
      return "word";
    }

    String resultType(String name) {
      if (this == CONV) {
        return convResultType(name);
      }
      // Order predicates yield Int# 1 or 0 on both lanes.
      if (this == WORD && isWordComparison(name)) {
        return "int";
      }
      return this == INT ? "int" : "word";
    }
  }

  private static IntLane laneOf(String name) {
    return switch (name) {
      case "+#", "-#", "*#", "andI#", "orI#", "xorI#", "negateInt#", "notI#",
          "quotInt#", "remInt#", "uncheckedIShiftL#", "uncheckedIShiftRA#",
          "uncheckedIShiftRL#", "==#", "/=#", "<#", "<=#", ">#", ">=#" -> IntLane.INT;
      case "plusWord#", "minusWord#", "timesWord#", "and#", "or#", "xor#", "not#",
          "quotWord#", "remWord#", "uncheckedShiftL#", "uncheckedShiftRL#",
          "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#" -> IntLane.WORD;
      case "int2Word#", "word2Int#", "intToInt64#", "int64ToWord64#",
          "word32ToWord#", "wordToWord32#", "word8ToWord#", "wordToWord8#" ->
          IntLane.CONV;
      default -> null;
    };
  }

  /**
   * Operand literal type for one conversion primop. Keyed only on the
   * primop name; every conversion here is unary. See Note [Unboxed
   * Int/Word constant folding].
   */
  private static String convOperandType(String name) {
    return switch (name) {
      case "int2Word#", "intToInt64#" -> "int";
      case "word2Int#", "wordToWord32#", "wordToWord8#" -> "word";
      case "int64ToWord64#" -> "int64";
      case "word32ToWord#" -> "word32";
      case "word8ToWord#" -> "word8";
      default -> "int";
    };
  }

  /**
   * Result literal type for one conversion primop. The unsigned widths
   * ({@code word}, {@code word32}, {@code word64}, {@code word8}) format
   * as unsigned decimals, the signed widths as signed. See Note
   * [Unboxed Int/Word constant folding].
   */
  private static String convResultType(String name) {
    return switch (name) {
      case "int2Word#", "word32ToWord#", "word8ToWord#" -> "word";
      case "word2Int#" -> "int";
      case "intToInt64#" -> "int64";
      case "int64ToWord64#" -> "word64";
      case "wordToWord32#" -> "word32";
      case "wordToWord8#" -> "word8";
      default -> "int";
    };
  }

  /**
   * True for the literal types that format as unsigned decimals. The
   * 64-bit full-width types additionally require unsigned parsing (their
   * maximum values do not fit a signed decimal); narrower unsigned
   * widths parse as signed decimals without loss.
   */
  private static boolean isUnsignedLitType(String type) {
    return "word".equals(type) || "word64".equals(type)
        || "word32".equals(type) || "word8".equals(type);
  }

  /** True for the literal types that require unsigned-decimal parsing. */
  private static boolean needsUnsignedParse(String type) {
    return "word".equals(type) || "word64".equals(type);
  }

  private static boolean isWordComparison(String name) {
    return switch (name) {
      case "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#" -> true;
      default -> false;
    };
  }

  private static boolean isArityOk(String name, int arity) {
    return switch (name) {
      case "negateInt#", "notI#", "not#",
          "int2Word#", "word2Int#", "intToInt64#", "int64ToWord64#",
          "word32ToWord#", "wordToWord32#", "word8ToWord#", "wordToWord8#" ->
          arity == 1;
      default -> arity == 2;
    };
  }

  private static Long parseInt(String value) {
    try {
      return Long.parseLong(value);
    } catch (NumberFormatException e) {
      return null;
    }
  }

  private static Long parseWord(String value) {
    try {
      return Long.parseUnsignedLong(value);
    } catch (NumberFormatException e) {
      return null;
    }
  }

  private static String format(IntLane lane, String name, long result) {
    if (lane == IntLane.CONV) {
      return isUnsignedLitType(convResultType(name)) ? Long.toUnsignedString(result)
          : Long.toString(result);
    }
    if (lane == IntLane.WORD && !isWordComparison(name)) {
      return Long.toUnsignedString(result);
    }
    return Long.toString(result);
  }

  /**
   * True when a literal value fits an unsigned lane of the given width.
   * Over-wide sources fail closed (a malformed literal the verifier would
   * refuse first). See Note [Unboxed Int/Word constant folding].
   */
  private static boolean inWidth(long value, int bits) {
    return value >= 0 && (bits >= 64 || value <= ((1L << bits) - 1));
  }

  /**
   * Evaluate the op on parsed operand values; null fails closed
   * (zero divisor, {@code MIN_VALUE} by {@code -1}, out-of-range
   * shift). See Note [Unboxed Int/Word constant folding].
   */
  private static Long eval(String name, long[] v) {
    return switch (name) {
      case "+#" -> v[0] + v[1];
      case "-#" -> v[0] - v[1];
      case "*#" -> v[0] * v[1];
      case "andI#", "and#" -> v[0] & v[1];
      case "orI#", "or#" -> v[0] | v[1];
      case "xorI#", "xor#" -> v[0] ^ v[1];
      case "negateInt#" -> -v[0];
      case "notI#", "not#" -> ~v[0];
      case "int2Word#", "word2Int#", "intToInt64#", "int64ToWord64#" -> v[0];
      case "word32ToWord#" -> inWidth(v[0], 32) ? v[0] : null;
      case "word8ToWord#" -> inWidth(v[0], 8) ? v[0] : null;
      case "wordToWord32#" -> v[0] & 0xFFFFFFFFL;
      case "wordToWord8#" -> v[0] & 0xFFL;
      case "quotInt#" -> {
        if (v[1] == 0 || (v[0] == Long.MIN_VALUE && v[1] == -1)) {
          yield null;
        }
        yield v[0] / v[1];
      }
      case "remInt#" -> {
        if (v[1] == 0 || (v[0] == Long.MIN_VALUE && v[1] == -1)) {
          yield null;
        }
        yield v[0] % v[1];
      }
      case "quotWord#" -> v[1] == 0 ? null : Long.divideUnsigned(v[0], v[1]);
      case "remWord#" -> v[1] == 0 ? null : Long.remainderUnsigned(v[0], v[1]);
      case "uncheckedIShiftL#", "uncheckedShiftL#" -> inShiftRange(v[1]) ? v[0] << v[1] : null;
      case "uncheckedIShiftRA#" -> inShiftRange(v[1]) ? v[0] >> v[1] : null;
      case "uncheckedIShiftRL#", "uncheckedShiftRL#" ->
          inShiftRange(v[1]) ? v[0] >>> v[1] : null;
      case "plusWord#" -> v[0] + v[1];
      case "minusWord#" -> v[0] - v[1];
      case "timesWord#" -> v[0] * v[1];
      case "==#", "eqWord#" -> wordEq(name, v) ? 1L : 0L;
      case "/=#", "neWord#" -> wordEq(name, v) ? 0L : 1L;
      case "<#", "ltWord#" -> wordLt(name, v) ? 1L : 0L;
      case "<=#", "leWord#" -> (wordLt(name, v) || wordEq(name, v)) ? 1L : 0L;
      case ">#", "gtWord#" -> (!wordLt(name, v) && !wordEq(name, v)) ? 1L : 0L;
      case ">=#", "geWord#" -> !wordLt(name, v) ? 1L : 0L;
      default -> null;
    };
  }

  private static boolean isIntComparison(String name) {
    return switch (name) {
      case "==#", "/=#", "<#", "<=#", ">#", ">=#" -> true;
      default -> false;
    };
  }

  private static boolean wordEq(String name, long[] v) {
    if (isIntComparison(name)) {
      return v[0] == v[1];
    }
    return Long.compareUnsigned(v[0], v[1]) == 0;
  }

  private static boolean wordLt(String name, long[] v) {
    if (isIntComparison(name)) {
      return v[0] < v[1];
    }
    return Long.compareUnsigned(v[0], v[1]) < 0;
  }

  private static boolean inShiftRange(long amount) {
    return amount >= 0 && amount < 64;
  }

  // ----------------------------------------------------------- prim-lit-case

  /** One prim-lit-case fold: the folded body plus whether a literal was substituted. */
  private record PrimFold(Expr expr, boolean substituted) {}

  /**
   * Fold {@code case LitE of b { ... }} with a {@code prim} alternative
   * type. See Note [Unboxed Int/Word constant folding]. Returns null
   * (fail closed) on any non-matching shape.
   *
   * <p>Substitution runs directly: the identity-stable
   * {@link Substitution} returns the arm unchanged when the binder is
   * absent, so no separate occurs-free pre-walk is needed (one walk
   * instead of two).
   */
  private static PrimFold foldPrimLitCase(OptCtx ctx, CaseE c) {
    if (c == null || !(c.scrut() instanceof LitE lit) || lit.lit() == null
        || c.binder() == null || c.binder().id() == null
        || c.altType() == null || !"prim".equals(c.altType().t())
        || c.alts() == null || c.alts().isEmpty()) {
      return null;
    }
    ctx.recordMatch(NAME, PRIM_LIT_CASE);
    Alt hit = null;
    Alt dflt = null;
    for (Alt a : c.alts()) {
      if (a == null || a.c() == null || a.rhs() == null) {
        return null;
      }
      if ("lit".equals(a.c())) {
        if (a.lit() == null || a.binders() == null || !a.binders().isEmpty()) {
          return null;
        }
        if (litMatches(lit.lit(), a.lit())) {
          if (hit != null) {
            return null;
          }
          hit = a;
        }
      } else if ("default".equals(a.c())) {
        if (dflt != null || a.binders() == null || !a.binders().isEmpty()) {
          return null;
        }
        dflt = a;
      } else {
        return null;
      }
    }
    Alt chosen = hit != null ? hit : dflt;
    if (chosen == null) {
      return null;
    }
    String binderKey = c.binder().id().key();
    Expr rhs = chosen.rhs();
    Expr out = Substitution.apply(Map.of(binderKey, new LitArg(lit.lit())), rhs);
    if (out == null) {
      return null;
    }
    if (out == rhs && chosen == dflt) {
      // See Note [Forcing cases over manifest values] in FoldCasePass:
      // the binder is absent from the default arm, so the substitution
      // is a no-op and replacing the case would delete the scrutinee's
      // forcing evaluation (a manifest string literal materializes its
      // static, which admission and the link manifest account for).
      // Narrow to the single default arm instead; arms that consume
      // the literal (out != rhs) still eliminate below. Deleted lit
      // arms bind nothing (checked above), so no stored capture can
      // orphan.
      if (c.alts().size() == 1 && c.alts().get(0) == chosen) {
        return null;
      }
      CaseE single = new CaseE(c.scrut(), c.binder(), c.altType(), List.of(chosen));
      ctx.recordRewrite(NAME, PRIM_LIT_CASE);
      return new PrimFold(single, false);
    }
    ctx.recordRewrite(NAME, PRIM_LIT_CASE);
    return new PrimFold(out, out != rhs);
  }

  /** Literal equality: exact match, else numeric compare for number lits. */
  private static boolean litMatches(Lit scrut, Lit arm) {
    if (scrut.equals(arm)) {
      return true;
    }
    if (!"number".equals(scrut.kind()) || !"number".equals(arm.kind())
        || scrut.type() == null || arm.type() == null
        || !scrut.type().equals(arm.type())
        || scrut.value() == null || arm.value() == null) {
      return false;
    }
    if ("int".equals(scrut.type())) {
      Long a = parseInt(scrut.value());
      Long b = parseInt(arm.value());
      return a != null && b != null && a.equals(b);
    }
    if ("word".equals(scrut.type())) {
      Long a = parseWord(scrut.value());
      Long b = parseWord(arm.value());
      return a != null && b != null && a.equals(b);
    }
    return false;
  }
}
