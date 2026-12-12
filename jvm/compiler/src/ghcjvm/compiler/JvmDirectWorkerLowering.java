// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_String;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_byte;
import static java.lang.constant.ConstantDescs.CD_char;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.JvmDirectSupport;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.DynamicCallSiteDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.concurrent.ConcurrentHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;
import java.util.function.Predicate;

/**
 * W24: depth-bounded {@code $jvmDirect} structured-recursion workers over
 * strict/WHNF ADTs, {@code ByteArray}, and {@code HsArray}.
 *
 * <p>{@code $pureRec} (W16-5a) bans lifted references, constructor
 * allocation, and lifted-scrutinee {@code case} from speculation, pinning
 * every recursive tree/list/AST traversal (rb-tree {@code lookup}/{@code
 * ins}, nqueens {@code safe}, binary-trees {@code make}/{@code check'},
 * boyer, veritas, clausify, sorting) onto 50-150 instructions of {@code
 * Fiber} frame push/pop plus {@code Info} continuation dispatch per
 * recursion node. {@code $jvmDirect} lifts exactly those three bans while
 * preserving 100% of INV-STACK-001..005, INV-RTS-001..004, and
 * INV-HEALTH-001..005 (see {@link JvmDirectSupport} for the runtime side):
 *
 * <ul>
 *   <li>Eligible SCCs: self/mutually-recursive intra-module functions
 *   taking scalar ({@code long}) and/or lifted reference ({@code Object})
 *   args and returning a single scalar or lifted WHNF reference ({@code
 *   Con}, {@code ByteArray}, {@code HsArray}). W24 admits only {@code
 *   INT}/{@code WORD}/{@code LIFTED}/{@code UNLIFTED} lanes (the tree/list
 *   shapes above); 64-bit, sub-word-op, and FP lanes stay on the eager
 *   path (fail-closed follow-up).</li>
 *   <li>Algebraic {@code case} over lifted scrutinees: the worker peeks
 *   with {@code Thunk.unwrapWhnf} (single acquire) and fast-paths {@code
 *   instanceof Con} + {@code con.tag()} (W19-3 inline tag) with typed
 *   field extraction ({@code w0/r0..} shape fields, falling back cleanly
 *   to {@code con.word(i)}/{@code con.ref(i)} only where shapes demand).
 *   An unevaluated {@code Thunk} on the scrutinized path bails out.</li>
 *   <li>Constructor allocation ({@code ConE}, non-recursive {@code LetE}
 *   {@code ConRhs} bindings): flat {@code Con.*} shapes plus accumulation
 *   into {@code f.jvmDirectCharge}, flushed through {@code
 *   AllocationCharge.chargeAfterSuccess} exactly once by the entry bridge
 *   on commit (aborts discard the accumulator, so the eager re-execution
 *   charges exactly once; honors {@code SP_SINGLE_FIBER_UNBOUNDED} via the
 *   shared charge path).</li>
 *   <li>Read-only {@code ByteArray} ({@code indexInt8Array#},
 *   {@code indexWord8Array#}, {@code indexIntArray#} and word/16/32/64
 *   siblings, {@code sizeofByteArray#}) and immutable {@code HsArray}
 *   ({@code indexArray#} via the frozen plain {@code payload[i]} path,
 *   {@code sizeofArray#}) alongside pure scalar arithmetic/comparison.
 *   Writes, freezes, copies, and CAS stay refused (state-threaded).</li>
 *   <li>Recursive calls pass {@code depth - 1}; self-tail calls loop in
 *   constant Java stack with a local {@code JVM_DIRECT_QUANTUM} countdown
 *   plus one async poll per backedge (zero Fiber heap traffic while the
 *   single-fiber unbounded guard holds; the legacy per-fiber fuel RMW
 *   takes over once it falls) that consume no depth.</li>
 *   <li>Bailout discipline: before recursing or on a loop quantum the
 *   worker checks {@code depth <= 0 || f.pollFlags != 0} plus the quantum
 *   countdown (with per-fiber {@code checking} / {@code deliveringAsync}
 *   / {@code allocLimitEnabled} gates and a total-step cap); a bare
 *   {@code yieldToScheduler} never preempts (it is the permanent state
 *   of every scheduled program fiber) — only genuine multi-fiber
 *   round-robin expiry aborts. A {@code null} WHNF peek bails out at
 *   once. The abort block sets {@code f.jvmDirectAbort} and the {@code
 *   ABORT_COOLDOWN} (failed speculation only: depth/total-step
 *   exhaustion, multi-fiber quantum expiry, shape deopts); transient
 *   scheduler preemption takes the yield block with zero cooldown. The
 *   entry bridge clears the flag and runs the normal {@code
 *   $direct}/continuation machine with identical Haskell semantics and
 *   strictly O(1) bounded extra work (never exponential retry on deep
 *   binary trees).</li>
 * </ul>
 *
 * <p>Overlap with {@code $pureRec} is resolved by precedence: a {@code
 * $pureRec}-admitted SCC keeps its proven worker (byte-identical); {@code
 * $jvmDirect} covers everything {@code $pureRec} rejects on lanes (any SCC
 * whose body or signature threads a lifted reference).
 */
final class JvmDirectWorkerLowering {
  private JvmDirectWorkerLowering() {}

  /**
   * B3: cold refusal builders, out of the hot emit paths. Every helper
   * returns the byte-identical {@link Codegen.Failure} message the inline
   * shape built, so only hot-method size changes (C2 inline budget), never
   * refusal text or fail-closed behavior.
   */
  private static Codegen.Failure refuseNotInScope(String kind, Object id) {
    return new Codegen.Failure("jvmDirect: " + kind + " " + id + " is not in scope");
  }

  /** B3: cold detail refusal (see {@link #refuseNotInScope} for the contract). */
  private static Codegen.Failure refuseDetail(String mid, Object v) {
    return new Codegen.Failure("jvmDirect: " + mid + " " + v);
  }

  /** B3: cold bad-primop refusal (see {@link #refuseNotInScope} for the contract). */
  private static Codegen.Failure refuseBadPrimop(String name) {
    return new Codegen.Failure("jvmDirect: bad primop " + name);
  }

  /** B3: cold bad-division refusal (see {@link #refuseNotInScope} for the contract). */
  private static Codegen.Failure refuseBadDivision(String name) {
    return new Codegen.Failure("jvmDirect: bad division primop " + name);
  }

  /** W24: global toggle property (enabled by default; read compiler-side). */
  static final String JVM_DIRECT_PROPERTY = "ghcjvm.codegen.jvmDirect";

  /** W24: per-speculation Java-frame bound property (default 64). */
  static final String JVM_DIRECT_MAX_DEPTH_PROPERTY = "ghcjvm.codegen.jvmDirectMaxDepth";

  /** Whether {@code $jvmDirect} speculation is enabled (default true). */
  static boolean enabled() {
    return JvmDirectSupport.enabled();
  }

  /**
   * B3 V2: last resolved depth bound behind the live property read. {@link
   * System#getProperty(String)} hands back the same {@code String} reference
   * while the property is untouched, so a reference-equal raw value reuses
   * the cached verdict with no parse; any changed property re-parses and
   * re-caches, preserving the exact dynamic contract below. General: keyed
   * by the live property value, never by benchmark or symbol.
   */
  private static volatile String cachedMaxDepthRaw;

  /** B3 V2: verdict cached alongside {@link #cachedMaxDepthRaw}. */
  private static volatile int cachedMaxDepthVal = -1;

  /** Current per-speculation depth bound emitted at bridge entries (clamped to at least 1). */
  static int maxDepth() {
    String raw = System.getProperty(JVM_DIRECT_MAX_DEPTH_PROPERTY);
    if (raw == null) {
      return JvmDirectSupport.MAX_JVM_DIRECT_DEPTH;
    }
    String cached = cachedMaxDepthRaw;
    if (cached != null && (raw == cached || raw.equals(cached))) {
      return cachedMaxDepthVal;
    }
    int v;
    try {
      v = Math.max(1, Integer.parseInt(raw));
    } catch (NumberFormatException ignored) {
      v = JvmDirectSupport.MAX_JVM_DIRECT_DEPTH;
    }
    cachedMaxDepthRaw = raw;
    cachedMaxDepthVal = v;
    return v;
  }

  /**
   * W29W: compiler-side mirror of the MallocOps critical-leaf allowlist
   * for post-call gate elision (no MallocOps change). Normalizes the
   * label exactly like MallocOps.cleanSymbolName (trailing token after
   * space, single leading '&amp;') and matches the exact O(1) pure-leaf
   * set; deny-first substrings fail closed to the fully-gated sequence.
   * Package-visible for the Wave34R check.
   */
  static boolean isKnownPureLeafLabel(String label) {
    String clean = label == null ? "" : label.trim();
    int sp = clean.lastIndexOf(' ');
    if (sp >= 0) {
      clean = clean.substring(sp + 1).trim();
    }
    if (clean.startsWith("&")) {
      clean = clean.substring(1).trim();
    }
    switch (clean) {
      case "abs", "labs", "llabs", "imaxabs",
          "htonl", "htons", "ntohl", "ntohs",
          "fabs",
          "sin", "cos", "tan", "asin", "acos", "atan", "atan2",
          "sinh", "cosh", "tanh", "asinh", "acosh", "atanh",
          "exp", "exp2", "expm1", "log", "log2", "log10", "log1p",
          "pow", "sqrt", "cbrt", "hypot",
          "ceil", "floor", "trunc", "round", "rint", "nearbyint",
          "fmod", "remainder", "copysign", "fmax", "fmin", "fdim", "fma",
          "ldexp", "scalbn", "ilogb", "logb",
          "erf", "erfc", "lgamma", "tgamma",
          "j0", "j1", "y0", "y1":
        break;
      default:
        return false;
    }
    // B3 V2: the deny scan runs over the already-normalized exact-lowercase
    // allowlist member, so the old per-call toLowerCase round-trip (which
    // could never change an exact-lowercase match) and the per-call deny
    // array are both gone; the shared table below is the same vocabulary.
    for (String d : PURE_LEAF_DENY) {
      if (clean.contains(d)) {
        return false;
      }
    }
    return true;
  }

  /**
   * B3 V2: deny-first substrings for {@link #isKnownPureLeafLabel}, hoisted
   * out of the per-label path (same vocabulary, same order, same
   * fail-closed verdicts as the old per-call array).
   */
  private static final String[] PURE_LEAF_DENY = {"callback", "upcall", "reenter", "sleep", "wait",
      "read", "write", "open", "close", "flush", "printf", "malloc", "free", "realloc", "calloc",
      "mmap", "munmap", "fork", "exec", "kill", "raise", "abort", "exit"};

  /** Verdict for one same-module top-level {@code FUNCTION} closure. */
  record Verdict(boolean jvmDirect) {
    static final Verdict NONE = new Verdict(false);
  }

  private static boolean isWordKind(Rep.Kind k) {
    return switch (k) {
      case INT, WORD, INT8, INT16, INT32, INT64, WORD8, WORD16, WORD32, WORD64 -> true;
      default -> false;
    };
  }

  private static boolean isRefKind(Rep.Kind k) {
    return k == Rep.Kind.LIFTED || k == Rep.Kind.UNLIFTED || k == Rep.Kind.ADDR;
  }

  /**
   * W24b: whether a rep is an admitted {@code $jvmDirect} value lane: a
   * long-carried word lane (all of which ride the JVM {@code long},
   * sub-word values in canonical masked form) or a reference lane.
   * Floating-point, vector, and boxed lanes stay refused.
   *
   * <p>W28G: {@code Rep.Kind.ADDR} rides the lane exactly like {@code
   * Rep.UNLIFTED}: on the JVM it is an {@code Object} local/param/return
   * ({@code slotWidth = 1}, {@code CD_Object}), it is unlifted (never a
   * {@code Thunk}, never scrutinizes algebraic constructors, never goes
   * through constructor unwrapping), and every admission/emission site
   * that branches on unlifted-vs-lifted treats {@code ADDR} identically
   * to {@code UNLIFTED}.
   */
  private static boolean isAdmittedLane(Rep r) {
    if (r == null || r.isVoid()) {
      return false;
    }
    Rep.Kind k = r.kind();
    return isWordKind(k) || isRefKind(k);
  }

  /** W24b: whether a rep is the zero-width state token (void or empty). */
  private static boolean isVoidRep(Rep r) {
    return r == null || r.isVoid();
  }

  /**
   * W24b: whether a binder is a zero-width formal (empty reps, as the
   * frontend emits for {@code State#} parameters, or an explicit void
   * rep). Void formals take no JVM slot and no method parameter.
   */
  private static boolean isVoidFormal(Binder b) {
    return b.reps() == null || b.reps().isEmpty()
        || (b.reps().size() == 1 && b.reps().get(0).isVoid());
  }

  /**
   * W24b: whether an argument is the global state token {@code void#}
   * ({@code GHC.Internal.Prim.void#}), which never carries a value and
   * is skipped at call sites and primop applications alike.
   */
  private static boolean isStateToken(Arg a) {
    if (a instanceof VarArg va) {
      var id = va.id();
      return "void#".equals(id.name()) && "GHC.Internal.Prim".equals(id.module());
    }
    return false;
  }

  /**
   * W24b: whether a constructor name is an unboxed-tuple sequencing form
   * whose nullary application is the erased state identity: {@code (##)}
   * (the empty tuple) or argument-free {@code MkSolo#}.
   */
  static boolean isStateCon(String conName) {
    return "(##)".equals(conName) || "MkSolo#".equals(conName);
  }

  /**
   * W24b: value lane of a numeric literal, or null when the literal
   * cannot ride a worker lane (chars, strings, floats, labels). Total:
   * analysis stays fail-closed instead of throwing out of the whole
   * module compile.
   */
  static Rep litLane(Lit l) {
    if (l == null) {
      return null;
    }
    if ("char".equals(l.kind())) {
      return Rep.WORD;
    }
    if (!"number".equals(l.kind())) {
      return null;
    }
    String t = l.type();
    if (t == null) {
      return null;
    }
    return switch (t) {
      case "int" -> Rep.INT;
      case "word" -> Rep.WORD;
      case "int8" -> Rep.INT8;
      case "int16" -> Rep.INT16;
      case "int32" -> Rep.INT32;
      case "int64" -> Rep.INT64;
      case "word8" -> Rep.WORD8;
      case "word16" -> Rep.WORD16;
      case "word32" -> Rep.WORD32;
      case "word64" -> Rep.WORD64;
      default -> null;
    };
  }

  /**
   * W281-s1b: canonical signed 64-bit pattern of a number/char literal,
   * delegating to the emitter's {@code litWord} so ColdArmOutlining's
   * duplicate-lit key and worker dispatch agree bit-for-bit.
   */
  static long litWordBits(Lit l) throws Codegen.Failure {
    return Emitter.litWord(l);
  }

  /**
   * W28F-2: external Integer workers admitted as total edges inside
   * {@code $jvmDirect} speculation ({@code bignum-arith-show:arith}:
   * {@code Main.$wlimb} calls {@code integerMul}/{@code integerAdd}, the
   * lifted arith-kernel {@code $wgo} loop calls
   * {@code integerMul}/{@code integerAdd}/{@code integerMod} plus
   * {@code integerToInt#} in scrutinee position, and the divisor-zero
   * guard calls {@code divZeroError}).
   *
   * <p>The emitter routes these to the {@link ghcjvm.rts.BigNatOps}
   * register helpers (null answer aborts to the eager path, which forces
   * and raises exactly), so the analysis treats them as pure with the
   * declared lanes: two lifted arguments to a lifted {@code Integer} for
   * the binary workers, one lifted argument to an {@code Int#} word for
   * {@code integerToInt#}. {@code divZeroError} (a zero-argument external
   * thunk) is a deopt edge with a lifted lane: the caller stays admitted
   * and the emitter aborts before the call, so the eager machine raises
   * exactly. Every other unknown/foreign target still refuses the caller.
   */
  private static final String BIGNUM_INTEGER_MOD = "GHC.Internal.Bignum.Integer";
  private static final String BIGNUM_REAL_MOD = "GHC.Internal.Real";
  private static final String BIGNUM_LIST_MOD = "GHC.Internal.List";

  /**
   * Wave 34A: an admitted two-result carry/overflow primop: two same-lane
   * args and two word-lane results, bound by a {@code multi} unboxed-tuple
   * {@code case} (never in value position). Lanes mirror the authoritative
   * shapes exactly (note {@code subWordC#}'s borrow-out is {@code INT},
   * and {@code plusWord2#}'s high carry comes first).
   */
  record MultiDef(Rep.Kind in0, Rep.Kind in1, Rep.Kind out0, Rep.Kind out1) {}

  /**
   * Wave 34A/w291-e08: every two-result primop admitted in {@code $jvmDirect}
   * multi cases. Since w291-e08 the simultaneous division pairs
   * {@code quotRemInt#} / {@code quotRemWord#} (one division, both halves in
   * long locals, no boxed pair carrier) and {@code addWordC#} (parity with
   * {@code $pureRec}) join the carry/overflow rows.
   */
  private static final Map<String, MultiDef> MULTI_OPS = Map.ofEntries(
      Map.entry("addIntC#", new MultiDef(Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("subIntC#", new MultiDef(Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("addWordC#", new MultiDef(Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("plusWord2#", new MultiDef(Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("subWordC#", new MultiDef(Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("timesWord2#", new MultiDef(Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("quotRemInt#", new MultiDef(Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("quotRemWord#", new MultiDef(Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      // w293-e05: narrow simultaneous quotRem pairs (parity with $pureRec;
      // SizedFamily single-division discipline, results re-narrowed).
      Map.entry("quotRemInt8#", new MultiDef(Rep.Kind.INT8, Rep.Kind.INT8, Rep.Kind.INT8, Rep.Kind.INT8)),
      Map.entry("quotRemInt16#", new MultiDef(Rep.Kind.INT16, Rep.Kind.INT16, Rep.Kind.INT16, Rep.Kind.INT16)),
      Map.entry("quotRemInt32#", new MultiDef(Rep.Kind.INT32, Rep.Kind.INT32, Rep.Kind.INT32, Rep.Kind.INT32)),
      Map.entry("quotRemWord8#", new MultiDef(Rep.Kind.WORD8, Rep.Kind.WORD8, Rep.Kind.WORD8, Rep.Kind.WORD8)),
      Map.entry("quotRemWord16#", new MultiDef(Rep.Kind.WORD16, Rep.Kind.WORD16, Rep.Kind.WORD16, Rep.Kind.WORD16)),
      Map.entry("quotRemWord32#", new MultiDef(Rep.Kind.WORD32, Rep.Kind.WORD32, Rep.Kind.WORD32, Rep.Kind.WORD32)));

  static boolean isBignumDirectCall(Ident fun) {
    if (fun == null || !BIGNUM_INTEGER_MOD.equals(fun.module())) {
      return false;
    }
    return switch (fun.name()) {
      case "integerAdd", "integerSub", "integerMul", "integerMod", "integerQuot", "integerRem",
          "integerDiv", "integerGcd" ->
        true;
      default -> false;
    };
  }

  static boolean isBignumToIntCall(Ident fun) {
    return fun != null && BIGNUM_INTEGER_MOD.equals(fun.module())
        && "integerToInt#".equals(fun.name());
  }

  /**
   * Wave 34A: single-result {@code Integer} unary workers ({@code
   * integerAbs}, {@code integerNegate}, {@code integerSignum} in {@code
   * GHC.Internal.Bignum.Integer}): one lifted argument to a lifted
   * {@code Integer}, routed to the {@code BigNatOps} register helpers.
   */
  static boolean isBignumUnaryCall(Ident fun) {
    if (fun == null || !BIGNUM_INTEGER_MOD.equals(fun.module())) {
      return false;
    }
    return switch (fun.name()) {
      case "integerAbs", "integerNegate", "integerSignum" -> true;
      default -> false;
    };
  }

  /**
   * Wave 34A: {@code integerFromWord#} in {@code
   * GHC.Internal.Bignum.Integer} (unsigned {@code Word#} to {@code
   * Integer}): one non-ref word/int argument (bound formal or numeric
   * literal) to a lifted {@code Integer}.
   */
  static boolean isBignumFromWordCall(Ident fun) {
    return fun != null && BIGNUM_INTEGER_MOD.equals(fun.module())
        && "integerFromWord#".equals(fun.name());
  }

  /**
   * Wave 34A: {@code integerToWord#} in {@code
   * GHC.Internal.Bignum.Integer} ({@code Integer} to {@code Word#}): one
   * lifted argument to a word lane.
   */
  static boolean isBignumToWordCall(Ident fun) {
    return fun != null && BIGNUM_INTEGER_MOD.equals(fun.module())
        && "integerToWord#".equals(fun.name());
  }

  /**
   * Wave 34A: signed {@code Integer} comparison workers ({@code
   * integerEq#}, {@code integerNe#}, {@code integerLt#}, {@code
   * integerLe#}, {@code integerGt#}, {@code integerGe#} in {@code
   * GHC.Internal.Bignum.Integer}): two lifted arguments to an {@code
   * Int#}, routed to {@code BigNatOps.integerCmpDirect} with the
   * matching {@code CMP_*} selector.
   */
  static boolean isBignumCmpCall(Ident fun) {
    if (fun == null || !BIGNUM_INTEGER_MOD.equals(fun.module())) {
      return false;
    }
    return switch (fun.name()) {
      case "integerEq#", "integerNe#", "integerLt#", "integerLe#", "integerGt#",
          "integerGe#" ->
        true;
      default -> false;
    };
  }

  /**
   * Wave 34A: {@code GHC.Internal.List.$w!!} (worker of {@code (!!)}):
   * three arguments (error thunk, spine, index) to the lifted element,
   * routed to {@code ThreadObserveOps.listIndexDirect} (the error thunk
   * is verified but never loaded: the helper raises through the eager
   * path on out-of-bounds).
   */
  static boolean isListIndexCall(Ident fun) {
    return fun != null && BIGNUM_LIST_MOD.equals(fun.module())
        && "$w!!".equals(fun.name());
  }

  /**
   * Wave 34A: two-result {@code Integer} pair workers ({@code
   * integerQuotRem#}, {@code integerDivMod#} in {@code
   * GHC.Internal.Bignum.Integer}). They appear only as the scrutinee of
   * a two-result {@code (#,#)} {@code multi} case (never in bare
   * callValue/callTail, since they answer an unboxed pair).
   */
  static boolean isBignumPairCall(Ident fun) {
    return fun != null && BIGNUM_INTEGER_MOD.equals(fun.module())
        && ("integerQuotRem#".equals(fun.name()) || "integerDivMod#".equals(fun.name()));
  }

  static boolean isDivZeroCall(Ident fun) {
    return fun != null && BIGNUM_REAL_MOD.equals(fun.module())
        && "divZeroError".equals(fun.name());
  }

  /**
   * W28G: {@code GHC.Internal.Real.overflowError} is the same zero-argument
   * external-thunk shape as {@code divZeroError}: a cold shift-overflow
   * guard (e.g. in {@code readWord32LE}/{@code readWord64LE}) that
   * deoptimizes to the eager path, which raises exactly. Mirrored at
   * every {@code divZeroError} admission/emission site.
   */
  static boolean isOverflowCall(Ident fun) {
    return fun != null && BIGNUM_REAL_MOD.equals(fun.module())
        && "overflowError".equals(fun.name());
  }

  /**
   * Note [Guard-absorbed division]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * (p0-direct-loop-fold) A divisor guard {@code case v of w { 0# ->
   * bottom; default -> body }} where the zero arm is a recognized bottom
   * (see {@link #isBottomArm}) and the default arm evaluates a guarded
   * division on the same value needs no runtime zero test inside a
   * worker: the guarded division aborts to the eager path on a zero
   * divisor, and the eager path re-executes the guard and raises
   * exactly as before. The admission half (see the case scan and the
   * lane walk) skips bottom arms in lane agreement — a bottom value
   * inhabits every lane — and the emission half (see the word-case
   * driver) drops the dispatch and binds the value straight through
   * whenever a same-key guarded division sits on the default arm's
   * strict spine. Every deviation fails closed (non-bottom zero arm,
   * missing default arm, bound arm binders, non-variable scrutinee,
   * divisor key mismatch, division hidden under a conditional arm or a
   * nested closure): the legacy dispatch is emitted unchanged.
   *
   * <p>Soundness rests on three facts. First, the zero arm provably
   * diverges: it is a recognized bottom call, never a value. Second,
   * the guarded division provably aborts on a zero divisor (see the
   * division emitter), so falling through with a zero value reaches the
   * eager path exactly as taking the zero arm would. Third, the
   * default-arm spine between the guard and the division is total: only
   * case scrutinees, strict let bodies, and the division itself are
   * traversed, never conditional arms or nested closures, so no
   * divergence or effect can intervene before the division aborts.
   */
  static boolean isBottomArm(Alt a) {
    if (a == null || a.binders() == null || !a.binders().isEmpty()) {
      return false;
    }
    if (!(a.rhs() instanceof App app) || app.args() == null || !app.args().isEmpty()) {
      return false;
    }
    // W276-s1c: a zero-argument absent-sum arm is a bottom arm too (it
    // never returns a lane), so mixed word-lane joins stay admissible.
    return isDivZeroCall(app.fun()) || isOverflowCall(app.fun())
        || isAbsentSumCall(app.fun());
  }

  /** See Note [Guard-absorbed division] (p0-direct-loop-fold). */
  static boolean isZeroIntLit(Lit l) {
    return l != null && "number".equals(l.kind())
        && ("int".equals(l.type()) || "word".equals(l.type()))
        && "0".equals(l.value());
  }

  /** See Note [Guard-absorbed division] (p0-direct-loop-fold). */
  static boolean isGuardedDivOp(String name) {
    return "quotInt#".equals(name) || "remInt#".equals(name) || DIV_UNSIGNED.contains(name);
  }

  /** See Note [Guard-absorbed division] (p0-direct-loop-fold). */
  static boolean divOnSpine(Expr e, Set<String> keys, Set<String> bound) {
    // B3 V2: one snapshot copy at entry; the walk below backtracks in place,
    // so a deep let spine costs O(binds) total instead of O(depth^2) copies.
    // Callers keep the same signature and verdicts; the entry copy keeps the
    // caller's set immutable.
    return divOnSpineMut(e, keys, new HashSet<>(bound));
  }

  /**
   * B3 V2: the backtracking divisor-spine walk behind {@link #divOnSpine}.
   * {@code bound} is owned by this walk: each {@code LetE} level records
   * only the keys it newly added and removes exactly those after the body,
   * so sibling subtrees never observe each other's binders. Verdicts match
   * the old per-level-copy shape on every input.
   */
  private static boolean divOnSpineMut(Expr e, Set<String> keys, Set<String> bound) {
    if (e instanceof OpE op) {
      if (op.op() != null && op.args() != null && op.args().size() == 2
          && isGuardedDivOp(op.op().name()) && op.args().get(1) instanceof VarArg dv
          && dv.id() != null && keys.contains(dv.id().key())
          && !bound.contains(dv.id().key())) {
        return true;
      }
      return false;
    }
    if (e instanceof CaseE ce) {
      return ce.scrut() != null && divOnSpineMut(ce.scrut(), keys, bound);
    }
    if (e instanceof LetE le) {
      if (le.body() == null) {
        return false;
      }
      List<String> added = null;
      if (le.binds() != null) {
        for (Bind b : le.binds()) {
          if (b != null && b.binder() != null && b.binder().id() != null) {
            String k = b.binder().id().key();
            if (bound.add(k)) {
              if (added == null) {
                added = new ArrayList<>();
              }
              added.add(k);
            }
          }
        }
      }
      boolean found = divOnSpineMut(le.body(), keys, bound);
      if (added != null) {
        bound.removeAll(added);
      }
      return found;
    }
    if (e instanceof TickE te) {
      return te.body() != null && divOnSpineMut(te.body(), keys, bound);
    }
    return false;
  }


  /**
   * W28F: {@code GHC.Internal.Real} power workers admitted as total edges
   * inside {@code $jvmDirect} speculation: {@code $w$spowImpl1} and
   * {@code $w$spowImpl} (both {@code (Integer, Int#) -> Integer}). The
   * emitter routes these to {@link ghcjvm.rts.BigNatOps#integerPow}
   * (O(1) {@code pow2} for {@code IS(2)} bases, general single-bit-shift,
   * pure-limb, and {@code BigInteger.pow} legs otherwise; {@code null} on
   * {@code exp < 0} aborts to the eager path, so the GHC negative-exponent
   * error runs exactly).
   *
   * <p>W34AZ: {@code powImpl_$spowImpl2} ({@code (Integer, Integer) ->
   * Integer}, the lifted-exponent worker behind the {@code 2 ^ (2 ^ (20 ::
   * Int))} sentinel) is admitted too. The emitter routes it to {@link
   * ghcjvm.rts.BigNatOps#integerPowInteger}, which declines astronomical
   * or negative exponents so the original STG body runs exactly as before.
   */
  static boolean isPowImplCall(Ident fun) {
    if (fun == null || !BIGNUM_REAL_MOD.equals(fun.module())) {
      return false;
    }
    return switch (fun.name()) {
      case "$w$spowImpl1", "$w$spowImpl", "powImpl_$spowImpl2" -> true;
      default -> false;
    };
  }

  /**
   * Wave 33Q: whether {@code fun} is an admitted bignum worker that peeks at
   * least one lifted {@code Integer} reference argument via {@code
   * Thunk.unwrapWhnf}. Used by {@code emitBignumEntryRefWhnf} to pre-peek
   * entry reference formals before recursing deeply (e.g. {@code Rsa.power n m
   * (code chunk)}, which otherwise recurses 752 steps to {@code n == 0} before
   * touching {@code x} on the unwind and hitting {@code abortThunkPeek}).
   */
  static boolean isAnyBignumRefOp(Ident fun) {
    return isBignumDirectCall(fun)
        || isBignumToIntCall(fun)
        || isBignumUnaryCall(fun)
        || isBignumToWordCall(fun)
        || isBignumCmpCall(fun)
        || isBignumPairCall(fun)
        || isPowImplCall(fun);
  }

  static void collectBignumEntryRefs(
      Expr e, Set<String> entryRefs, Set<String> shadowed, Set<String> hit) {
    Emitter.collectBignumEntryRefs(e, entryRefs, shadowed, hit);
  }

  /**
   * Wave 31: higher-order devirtualization inside {@code $jvmDirect}
   * (graduate, committed on). Admission and emission agree; dynamic {@code
   * App(VarArg f, args)} sites devirtualize. The runtime honors the same
   * committed behavior independently (see
   * {@link ghcjvm.rts.JvmDirectSupport#hoDevirtEnabled}).
   */
  static boolean hoDevirtEnabled() {
    return true;
  }

  /**
   * Wave 31: lane shape of one higher-order call site: the count of
   * word-lane versus reference-lane call arguments. Exactly the shapes
   * with a {@link ghcjvm.rts.JvmDirectSupport} call helper ({@code
   * (W)/(WW) -> long}, {@code (R)/(RR) -> Object}); the call result lane
   * is contextual (tail workers and prim/ref scrutinees) and checked by
   * the runtime resolve gate, which bounces on mismatch.
   */
  record HoShape(int nWords, int nRefs) {}

  /** Wave 31: the supported higher-order shape, or null (fail-closed). */
  static HoShape hoShape(int nWords, int nRefs) {
    if ((nWords == 1 && nRefs == 0) || (nWords == 2 && nRefs == 0)
        || (nWords == 0 && nRefs == 1) || (nWords == 0 && nRefs == 2)) {
      return new HoShape(nWords, nRefs);
    }
    return null;
  }

  /**
   * Wave 31: the higher-order shape of a dynamic call's argument lanes,
   * or null when any lane is void, unadmitted, or the mix has no call
   * helper. Pure shape gate over already-resolved lanes (both the
   * analysis and the emitter build the lane list from their own scope).
   */
  static HoShape hoArgShape(List<Rep> argLanes) {
    int words = 0;
    int refs = 0;
    for (Rep r : argLanes) {
      if (!isAdmittedLane(r)) {
        return null;
      }
      if (r.isRef()) {
        refs++;
      } else {
        words++;
      }
    }
    return hoShape(words, refs);
  }

  /**
   * Wave 31: whether a body holds any replay-barrier op (fail-closed). A
   * body with no {@code OpE} at all is clean; a primop outside {@link
   * #HO_REPLAY_SAFE_PRIMOPS} (mutation, allocation, FFI) bars higher-order
   * devirtualization for the whole replay unit, as does any non-primop op
   * (unknown effect vocabulary refuses rather than admits).
   */
  static boolean hasHoBarrier(Expr e) {
    if (e instanceof OpE op && op.op() != null && isThreadForeignOp(op)) {
      // W29G: pure RTS ThreadId# foreign reads replay exactly.
      return false;
    }
    if (e instanceof OpE op && op.op() != null
        && (!"primop".equals(op.op().k())
            || !HO_REPLAY_SAFE_PRIMOPS.contains(op.op().name()))) {
      return true;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && hasHoBarrier(c.body())) {
          return true;
        }
      }
      return hasHoBarrier(l.body());
    }
    if (e instanceof CaseE c) {
      if (hasHoBarrier(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (hasHoBarrier(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof TickE t) {
      return hasHoBarrier(t.body());
    }
    return false;
  }

  /**
   * W29V: sequencing firewall for workers containing an irreversible op:
   * an unsafe-scalar C downcall (C side effects) or an unconditionally
   * mutating {@code MutableByteArray#} atomic (write/cas-win/fetch). Such
   * an op must never be replayed by a later bounce in the same
   * straight-line pass: every bounce-capable operation (reference-lane
   * case dispatch, a non-tail call, a call after atomic dirt, a
   * non-self call after foreign dirt, thunk force, ref-peeking or
   * aborting primop) that follows an executed irreversible op in
   * evaluation order refuses the worker, so the eager machine runs it
   * exactly. Replay-safe word primops, word-lane cases, and further
   * irreversible (non-bouncing) ops may follow freely, as may anything
   * before the first irreversible op; self-tail transfers after foreign
   * dirt are exempt (loop-back fuel/poll checks are the accepted
   * speculation model, shared with every stateful loop). A losing CAS
   * mutates nothing, so the mismatch arm of an {@code ==#} test over
   * the bound CAS result replays safely from the pre-CAS state (see
   * {@link #casWinLossSplit}). Returns true for workers without an
   * irreversible op.
   */
  static boolean foreignUnsafeSequenceOk(String selfKey, Closure cl,
      Function<String, String> resolve) {
    if (cl == null || cl.body() == null || !mentionsIrreversibleOp(cl.body())) {
      return true;
    }
    return seqState(cl.body(), selfKey, resolve, Seq.CLEAN, true) != Seq.BAD;
  }

  /** W29V: sequencing-walk states. */
  private enum Seq {
    CLEAN,
    DIRTY_FOREIGN,
    DIRTY_ATOMIC,
    BAD
  }

  private static Seq seqJoin(Seq a, Seq b) {
    if (a == Seq.BAD || b == Seq.BAD) {
      return Seq.BAD;
    }
    if (a == Seq.DIRTY_ATOMIC || b == Seq.DIRTY_ATOMIC) {
      return Seq.DIRTY_ATOMIC;
    }
    if (a == Seq.DIRTY_FOREIGN || b == Seq.DIRTY_FOREIGN) {
      return Seq.DIRTY_FOREIGN;
    }
    return Seq.CLEAN;
  }

  /** W29V: whether a body contains a statically gated unsafe C downcall. */
  private static boolean mentionsUserForeignOp(Expr e) {
    if (e instanceof OpE op) {
      // W259: dirty alloc/event/fd legs take the same strict entry lane
      // (multi-fiber entry with low fuel refuses before any effect).
      return isDirectUserUnsafeForeignOp(op) || isW259DirtyForeignOp(op);
    }
    if (e instanceof TickE t) {
      return mentionsUserForeignOp(t.body());
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && mentionsUserForeignOp(c.body())) {
          return true;
        }
      }
      return mentionsUserForeignOp(l.body());
    }
    if (e instanceof CaseE c) {
      if (mentionsUserForeignOp(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (mentionsUserForeignOp(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    return false;
  }

  /**
   * W29AL: whether a body contains a statically gated unsafe C downcall
   * outside the static pure-leaf set ({@link #isKnownPureLeafLabel}).
   */
  private static boolean mentionsGatedUserForeignOp(Expr e) {
    if (e instanceof OpE op) {
      return isDirectUserUnsafeForeignOp(op)
          && op.op() != null
          && !isKnownPureLeafLabel(op.op().name());
    }
    if (e instanceof TickE t) {
      return mentionsGatedUserForeignOp(t.body());
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && mentionsGatedUserForeignOp(c.body())) {
          return true;
        }
      }
      return mentionsGatedUserForeignOp(l.body());
    }
    if (e instanceof CaseE c) {
      if (mentionsGatedUserForeignOp(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (mentionsGatedUserForeignOp(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    return false;
  }

  /** W29V: whether a body contains a statically gated irreversible op. */
  private static boolean mentionsIrreversibleOp(Expr e) {
    if (e instanceof OpE op) {
      // W259: the dirty alloc/event/fd legs join the irreversible set
      // (their eager re-execution after an abort would diverge).
      return isDirectUserUnsafeForeignOp(op) || isDirectMutatingAtomicOp(op)
          || isW259DirtyForeignOp(op);
    }
    if (e instanceof TickE t) {
      return mentionsIrreversibleOp(t.body());
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && mentionsIrreversibleOp(c.body())) {
          return true;
        }
      }
      return mentionsIrreversibleOp(l.body());
    }
    if (e instanceof CaseE c) {
      if (mentionsIrreversibleOp(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (mentionsIrreversibleOp(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    return false;
  }

  /**
   * W29V: whether an equality case tests a CAS result for the win/loss
   * split: a non-multi case scrutinizing {@code ==#} with one side
   * naming the bound CAS result, and a positively identified winning
   * arm (literal {@code 1}). Every other arm is a loss (a losing CAS
   * returns a value different from the expected old value).
   */
  private static boolean isCasResultTest(CaseE eq, String resultKey) {
    if (eq.altType() != null && "multi".equals(eq.altType().t())) {
      return false;
    }
    if (!(eq.scrut() instanceof OpE sop) || sop.op() == null
        || !"primop".equals(sop.op().k()) || !"==#".equals(sop.op().name())) {
      return false;
    }
    if (sop.args() == null) {
      return false;
    }
    boolean mentionsResult = false;
    for (Arg arg : sop.args()) {
      if (arg instanceof VarArg va && va.id() != null
          && resultKey.equals(va.id().key())) {
        mentionsResult = true;
      }
    }
    if (!mentionsResult || eq.alts() == null) {
      return false;
    }
    for (Alt a : eq.alts()) {
      if (a != null && "lit".equals(a.c()) && a.lit() != null
          && "1".equals(a.lit().value())) {
        return true;
      }
    }
    return false;
  }

  /**
   * W29V: walk an {@code ==#} CAS-result test. The winning arm ({@code
   * 1}) runs after a mutating CAS, so no call may follow it; every
   * other arm runs after a losing CAS (which mutated nothing), so it
   * replays safely from the pre-CAS state. Neither arm inherits tail
   * (the test sits in a multi-case arm position).
   */
  private static Seq casTestSplit(CaseE eq, String selfKey,
      Function<String, String> resolve, Seq preCas) {
    Seq out = preCas;
    for (Alt a : eq.alts()) {
      if (a != null && "lit".equals(a.c()) && a.lit() != null
          && "1".equals(a.lit().value())) {
        out = seqJoin(out, seqState(a.rhs(), selfKey, resolve, Seq.DIRTY_ATOMIC, false));
      } else if (a != null) {
        out = seqJoin(out, seqState(a.rhs(), selfKey, resolve, preCas, false));
      }
    }
    return out;
  }

  /**
   * W29V: CAS win/loss split at a multi case scrutinizing a win/loss
   * CAS op. When an arm body (through ticks) tests the bound result
   * with {@code ==#}, the winning arm walks atomic-dirty and every
   * other arm walks the pre-CAS state; arms without such a test walk
   * atomic-dirty. Returns null when no arm carries a result test (the
   * caller takes the normal conservative path).
   */
  private static Seq casWinLossSplit(CaseE c, String selfKey,
      Function<String, String> resolve, Seq in) {
    if (!(c.scrut() instanceof OpE op) || !isDirectCasWinLossOp(op)) {
      return null;
    }
    if (c.alts() == null || c.alts().isEmpty()) {
      return null;
    }
    boolean armTail = false;
    Seq out = in;
    boolean applied = false;
    for (Alt a : c.alts()) {
      if (a == null) {
        return null;
      }
      Expr body = a.rhs();
      while (body instanceof TickE t) {
        body = t.body();
      }
      String resultKey = null;
      if (a.binders() != null && a.binders().size() == 2
          && a.binders().get(1) != null && a.binders().get(1).id() != null) {
        resultKey = a.binders().get(1).id().key();
      }
      if (resultKey != null && body instanceof CaseE eq
          && isCasResultTest(eq, resultKey)) {
        out = seqJoin(out, casTestSplit(eq, selfKey, resolve, in));
        applied = true;
      } else {
        out = seqJoin(out, seqState(a.rhs(), selfKey, resolve, Seq.DIRTY_ATOMIC, armTail));
      }
    }
    return applied ? out : null;
  }

  /**
   * W29V: the sequencing walk. {@code in} is the dirt accumulated
   * earlier in the same straight-line pass (foreign C side effects vs
   * atomic mutation, which differ in the calls they tolerate);
   * {@code tail} marks the transfer-exempt tail position (mirroring
   * {@link #collectTailApps}: multi arms never inherit tail).
   * {@code selfKey}/{@code resolve} identify self-tail transfers
   * through the lambda-lifted local alias scope.
   */
  private static Seq seqState(Expr e, String selfKey, Function<String, String> resolve,
      Seq in, boolean tail) {
    if (e instanceof LitE || e instanceof ConE) {
      return in;
    }
    if (e instanceof TickE t) {
      return seqState(t.body(), selfKey, resolve, in, tail);
    }
    if (e instanceof OpE op) {
      // W259: dirty alloc/event/fd legs sequence exactly like unsafe C
      // downcalls (same accepted raise-during-effect race, same atomic
      // firewall).
      if (isDirectUserUnsafeForeignOp(op) || isW259DirtyForeignOp(op)) {
        // Back-to-back downcalls admit: no abort point sits between
        // them (only the accepted raise-during-C race, shared with a
        // single downcall). Atomic dirt first refuses below instead:
        // a bounds-check abort would replay the mutation.
        if (in == Seq.DIRTY_ATOMIC) {
          return Seq.BAD;
        }
        return Seq.DIRTY_FOREIGN;
      }
      if (isDirectMutatingAtomicOp(op)) {
        // An unconditional write/fetch mutates, and its own
        // bounds-check abort would replay earlier dirt: only a clean
        // pass may execute one.
        if (in != Seq.CLEAN) {
          return Seq.BAD;
        }
        return Seq.DIRTY_ATOMIC;
      }
      if (in != Seq.CLEAN && seqOpBounces(op)) {
        return Seq.BAD;
      }
      return in;
    }
    if (e instanceof App app) {
      if (in == Seq.DIRTY_ATOMIC) {
        // After atomic dirt no call of any kind may follow: a nested
        // abort unwinds through flagPropagate and the entry bridge
        // replays the mutation, and even a self-tail backedge can take
        // a fuel abort mid-loop.
        return Seq.BAD;
      }
      if (in == Seq.DIRTY_FOREIGN) {
        // After a C downcall only a self-tail transfer may follow: it
        // loops within the same invocation, while any other call (even
        // tail to a sibling) can unwind-and-replay the C side effect
        // from the entry bridge. Self-tail loops rely on the entry
        // fuel gate (see entryGates) against mid-loop quantum aborts.
        if (tail && app.args() != null && !app.args().isEmpty() && app.fun() != null
            && selfKey != null && resolve != null
            && selfKey.equals(resolve.apply(app.fun().key()))) {
          return in;
        }
        return Seq.BAD;
      }
      return in;
    }
    if (e instanceof LetE l) {
      Seq cur = in;
      for (Bind b : l.binds()) {
        if (!(b.rhs() instanceof Closure tc)) {
          continue;
        }
        if (tc.args() != null && !tc.args().isEmpty()) {
          continue;
        }
        boolean speculative = b.binder() != null && b.binder().reps() != null
            && b.binder().reps().equals(List.of(Rep.LIFTED));
        if (!speculative) {
          continue;
        }
        Seq r = seqState(tc.body(), selfKey, resolve, cur, false);
        if (r == Seq.BAD) {
          return Seq.BAD;
        }
        if (cur != Seq.CLEAN || r != Seq.CLEAN) {
          return Seq.BAD;
        }
      }
      return seqState(l.body(), selfKey, resolve, cur, tail);
    }
    if (e instanceof CaseE c) {
      Seq split = casWinLossSplit(c, selfKey, resolve, in);
      if (split != null) {
        return split;
      }
      Seq s = seqState(c.scrut(), selfKey, resolve, in, false);
      if (s == Seq.BAD) {
        return Seq.BAD;
      }
      Seq after = in != Seq.CLEAN ? in : s;
      Rep scrutRep = altRep(c);
      if (after != Seq.CLEAN && scrutRep != null && scrutRep.isRef()
          && (c.altType() == null || !"multi".equals(c.altType().t()))) {
        return Seq.BAD;
      }
      Seq out = after;
      // W29V: tail flows through foreign-multi arms (an MkSolo#/(##)
      // downcall result case sequences a value, so the arm body carries
      // the transfer exactly like a value case; the emitter lowers it
      // via userForeignMulti/userForeignVoidMulti tail arms). Every
      // other multi arm stays non-tail: state sequencing, CAS pairs,
      // and atomic multis never transfer.
      // W259: dirty alloc/event/fd multis transfer the same way (the
      // emitter lowers them via the W259 tail arms below); clean W259
      // multis stay non-tail like the set_errno precedent.
      boolean foreignMulti = c.scrut() instanceof OpE fop
          && (isDirectUserUnsafeForeignOp(fop) || isW259DirtyForeignOp(fop));
      boolean armTail = tail && (foreignMulti
          || c.altType() == null || !"multi".equals(c.altType().t()));
      for (Alt a : c.alts()) {
        out = seqJoin(out, seqState(a.rhs(), selfKey, resolve, after, armTail));
      }
      return out;
    }
    return in;
  }

  /**
   * W29V: whether a value-position op can transfer to an abort/yield
   * block (peek, bounds abort, call, guarded division): such an op
   * following an executed downcall would replay it, so the sequencing
   * walk refuses that order. Pure word arithmetic, tag reads, and
   * pointer-identity tests never bounce.
   */
  private static boolean seqOpBounces(OpE op) {
    if (op == null || op.op() == null) {
      return true;
    }
    if (isThreadForeignOp(op) || isDirectUserUnsafeForeignOp(op)) {
      return true;
    }
    if (!"primop".equals(op.op().k())) {
      return true;
    }
    String name = op.op().name();
    if ("tagToEnum#".equals(name) || "reallyUnsafePtrEquality#".equals(name)) {
      return false;
    }
    if (MULTI_OPS.containsKey(name)) {
      return false;
    }
    SDef def = SCALAR_OPS.get(name);
    if (def != null) {
      return def.cat() == SOp.DIV;
    }
    return true;
  }

  /**
   * Wave 31: dynamic calls in tail position of one node body (mirrors
   * {@code Emitter.tail}: applications are tail; {@code let} bodies and
   * value-case arms inherit; scrutinees, nested closure bodies, and
   * {@code multi} (state-sequencing) arms never are — a dynamic call
   * after a state edge has no emitter path, so it stays refused and
   * runs eagerly). Tail calls replay from the entry arguments, so they
   * need no purity gate.
   */
  static void collectTailApps(Expr e, boolean inTail, Set<App> out) {
    if (e instanceof App app) {
      if (inTail && app.args() != null && !app.args().isEmpty()) {
        out.add(app);
      }
      return;
    }
    if (e instanceof TickE t) {
      collectTailApps(t.body(), inTail, out);
      return;
    }
    if (e instanceof LetE l) {
      collectTailApps(l.body(), inTail, out);
      return;
    }
    if (e instanceof CaseE c) {
      collectTailApps(c.scrut(), false, out);
      boolean armTail = inTail && (c.altType() == null || !"multi".equals(c.altType().t()));
      for (Alt a : c.alts()) {
        collectTailApps(a.rhs(), armTail, out);
      }
    }
  }

  /**
   * Wave 31: dynamic calls in case-scrutinee position (the only
   * non-trivial value consumer of an argument-simple call). Mirrors
   * {@code collectScrutineeCalls}: scrutinee spines only; a bare
   * application in value position is never a scrutinee, and arm bodies
   * are only walked for nested cases.
   */
  static void collectScrutineeApps(Expr e, Set<App> out) {
    if (e instanceof App) {
      return;
    }
    if (e instanceof TickE t) {
      collectScrutineeApps(t.body(), out);
      return;
    }
    if (e instanceof LetE l) {
      collectScrutineeApps(l.body(), out);
      return;
    }
    if (e instanceof CaseE c) {
      scrutineeApps(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectScrutineeApps(a.rhs(), out);
      }
    }
  }

  /** Wave 31: scrutinee-spine walk for {@link #collectScrutineeApps}. */
  private static void scrutineeApps(Expr e, Set<App> out) {
    if (e instanceof App app) {
      if (app.args() != null && !app.args().isEmpty()) {
        out.add(app);
      }
      return;
    }
    if (e instanceof TickE t) {
      scrutineeApps(t.body(), out);
      return;
    }
    if (e instanceof LetE l) {
      scrutineeApps(l.body(), out);
      return;
    }
    if (e instanceof CaseE c) {
      // State sequencing has no higher-order emitter path (a dynamic call
      // in a `multi` scrutinee would fail loudly in `callValue`), so the
      // whole `multi` scrutinee subtree stays out of the scrutinee set
      // (fail-closed; `multi` arm bodies are still walked by the caller).
      if (c.altType() != null && "multi".equals(c.altType().t())) {
        return;
      }
      scrutineeApps(c.scrut(), out);
    }
  }

  /**
   * Wave 31 (M5): the exact higher-order tail-commit set of one analyzed
   * node: identity set of tail-position dynamic calls passing the full
   * {@link Scan#hoAdmitted} gate (shape, lane/direction match, position,
   * barrier-free replay unit) for the node's declared result direction.
   * The commit walk ({@link #exprCommits}) consults this set instead of
   * its own widened rule, so all three admission points (commit walk, case
   * admission, emitter shape check) agree exactly.
   */
  private static Set<App> collectHoTailCommits(Scan probe, Map<String, Lifted> lifted,
      String key, Closure cl) {
    Rep res = resultRep(cl);
    boolean word = res != null && !res.isVoid() && !res.isRef();
    Map<String, Rep> scope = nodeScope(probe, lifted, key, cl);
    Set<App> out = Collections.newSetFromMap(new IdentityHashMap<>());
    for (App app : probe.tailHo) {
      if (probe.hoAdmitted(app, scope, word)) {
        out.add(app);
      }
    }
    return out;
  }

  /**
   * W24: whether a constructor shape is built inline by the {@code
   * $jvmDirect} emitter (every flat shape; {@code N} stays on the eager
   * path, mirroring the {@code $pure} {@code fixedShape} rule).
   */
  static boolean fixedShape(int words, int refs) {
    if (words == 0 && refs == 0) {
      return true;
    }
    if (words == 1 && refs == 0) {
      return true;
    }
    if (words == 2 && refs == 0) {
      return true;
    }
    if (words == 0 && refs >= 1 && refs <= 4) {
      return true;
    }
    if (words == 1 && refs >= 1 && refs <= 4) {
      return true;
    }
    if (words == 2 && refs >= 1 && refs <= 3) {
      return true;
    }
    if ((words == 3 || words == 4) && refs == 0) {
      return true;
    }
    // W25 wide-flat: 3-word + 1-ref constructors build inline through
    // the generic shapeClass path (Con.W3R1 exists; W3R2 does not yet —
    // added only if rb-tree JSTG proves 3 words + 2 refs).
    if (words == 3 && refs == 1) {
      return true;
    }
    // Track E: wide pure-reference constructors (R5-R8 exist in Con and
    // lower through the same generic Con.shape/shapeClass path as every
    // admitted shape above), so the bound — not the emitter — was the only
    // refusal. Wide tuples/records build inline instead of falling to ConN.
    if (words == 0 && refs >= 5 && refs <= 8) {
      return true;
    }
    return false;
  }

  /**
   * W24e: scope a binding-site local key by its top-level owner. Local
   * binder ordinals reset per top-level function, so bare {@code $j#0}
   * collides module-wide; scoping keeps each top function's locals
   * distinct (fail-closed: no cross-function free/alias contamination).
   */
  static String scopedLocalKey(String topOwnerKey, String localKey) {
    return topOwnerKey + "::" + localKey;
  }

  /** W24e: top owner of a node: lifted workers use their owner, else self. */
  private static String ownerOf(String nodeKey, Map<String, Lifted> lifted) {
    Lifted l = lifted.get(nodeKey);
    return l != null ? l.ownerKey() : nodeKey;
  }

  /**
   * W24b: one lambda-lifted local closure: a {@code let}-bound function
   * whose read-only free variables become extra method parameters. The
   * synthetic key is unique per binding ({@code owner + "#lift" + index});
   * the method itself takes the non-void free reps followed by the
   * non-void formal reps, so recursion and helper calls lower to plain
   * depth-bounded invokes with identical Haskell semantics.
   */
  record Lifted(String key, String ownerKey, String localKey, List<String> freeKeys,
      List<Rep> freeReps, Closure closure, boolean selfRec) {
    /** Effective method params: non-void free reps then non-void formals. */
    List<Rep> params() {
      List<Rep> ps = new ArrayList<>(freeReps);
      for (Binder a : closure.args()) {
        if (!isVoidFormal(a)) {
          ps.add(a.reps().get(0));
        }
      }
      return List.copyOf(ps);
    }

    /** Declared result: the single non-void result rep, or void. */
    Rep declaredResult() {
      return JvmDirectWorkerLowering.resultRep(closure);
    }
  }

  /**
   * W24c: full admission outcome: top-level verdicts, the admitted
   * lambda-lifted workers (emitted as {@code jd<N>$jvmDirect} methods),
   * and every collected lifted worker including refused ones. The
   * emitter resolves calls through admitted workers directly and
   * deoptimizes calls to refused lifted locals (their binding-site names
   * stay known functions); without the full map a refused callee would
   * fail loudly instead of bailing out to the eager path.
   */
  record Analysis(Map<String, Verdict> verdicts, Map<String, Lifted> lifted,
      Map<String, Lifted> allLifted) {}

  /**
   * W24c: control exception ending emission of the current region. A
   * deoptimizing call (or any terminal tail transfer) leaves the rest of
   * the enclosing arm unreachable; continuing to emit there would plant
   * unreachable bytecode, which java.lang.classfile replaces with
   * nop/athrow plus Throwable StackMapTable frames that the Loader
   * allowlist rightly refuses (even a few bytes suffice). Throwing skips
   * the dead remainder: caught at arm boundaries (the loop continues
   * with the live siblings) and at method level (the live prefix plus
   * the deopt jump stay, then the abort block). Deliberately NOT a
   * {@link Codegen.Failure} so mishandled control never becomes a
   * silent F4 refusal: it either lands on a join or escapes loudly.
   */
  static final class DeadCode extends RuntimeException {
    @java.io.Serial
    private static final long serialVersionUID = 1L;

    DeadCode() {
      super(null, null, false, false);
    }
  }

  static Analysis analyze(
      Map<String, Closure> fns,
      Map<String, Closure> callers,
      Function<String, List<Rep>> conFields,
      Predicate<String> isTupleCon,
      Predicate<String> blocked,
      Predicate<String> excluded,
      Map<String, PureWorkerLowering.Verdict> pureVerdicts,
      Set<String> pureCalled,
      Map<String, Rep> staticRefs) {
    return analyze(fns, callers, conFields, isTupleCon, blocked, excluded,
        pureVerdicts, pureCalled, staticRefs, "unknown");
  }

  /**
   * WO-NOFIB-JVMDIRECT-UNLOCK: module-attributed admission. {@code module}
   * names the compiled module for the refusal histogram only; verdicts are
   * identical to the module-blind entry.
   */
  static Analysis analyze(
      Map<String, Closure> fns,
      Map<String, Closure> callers,
      Function<String, List<Rep>> conFields,
      Predicate<String> isTupleCon,
      Predicate<String> blocked,
      Predicate<String> excluded,
      Map<String, PureWorkerLowering.Verdict> pureVerdicts,
      Set<String> pureCalled,
      Map<String, Rep> staticRefs,
      String module) {
    // W24b pass 1: collect lambda-liftable local closures (shapes and
    // binding-site scopes) across every top-level body, including nested
    // lets inside already-collected closures.
    // W24e: scoped alias/purity discipline. Local ordinals reset per
    // top-level function, so every alias is keyed by
    // scopedLocalKey(topOwner, localKey). A preliminary purity pass over
    // the direct (unclosed) frees decides transitive closure membership:
    // pure joins participate, impure joins are skipped (no pollution).
    Map<String, Lifted> rawLifted = pruneFellowFrees(collectLifted(fns));
    Map<String, Closure> rawAll = new LinkedHashMap<>(fns);
    for (Lifted l : rawLifted.values()) {
      rawAll.put(l.key(), l.closure());
    }
    Map<String, String> rawAlias = new LinkedHashMap<>();
    for (Lifted l : rawLifted.values()) {
      rawAlias.put(scopedLocalKey(l.ownerKey(), l.localKey()), l.key());
    }
    // W31: higher-order devirtualization is committed on (the runtime
    // honors the same behavior independently via its own static final).
    boolean hoOn = hoDevirtEnabled();
    Map<String, Boolean> prelimPure = computePurity(rawAll, rawLifted, rawAlias,
        conFields, isTupleCon, staticRefs, hoOn,
        computeReplayBarriers(rawAll, rawLifted, rawAlias), null);
    Map<String, Lifted> lifted = closeTransitiveFrees(rawLifted, prelimPure);
    Map<String, Closure> all = new LinkedHashMap<>(fns);
    for (Lifted l : lifted.values()) {
      all.put(l.key(), l.closure());
    }
    // W24e: local-name resolution for lambda-lifted workers: every call
    // through a lifted local's binding-site name means its worker node,
    // scoped by the caller's top-level owner.
    Map<String, String> alias = new LinkedHashMap<>();
    for (Lifted l : lifted.values()) {
      alias.put(scopedLocalKey(l.ownerKey(), l.localKey()), l.key());
    }
    // W31 (M4b): replay-unit barriers before any admission runs, so every
    // higher-order gate (purity, lanes, commit exits) sees the same unit.
    Map<String, Boolean> unitBarriers = computeReplayBarriers(all, lifted, alias);
    Map<String, String> scanRefusal = new LinkedHashMap<>();
    Map<String, Boolean> pure =
        computePurity(all, lifted, alias, conFields, isTupleCon, staticRefs, hoOn,
            unitBarriers, scanRefusal);
    Map<String, Rep> bodyLane = new LinkedHashMap<>();
    Map<String, Set<App>> hoCommit = new LinkedHashMap<>();
    for (Map.Entry<String, Closure> e : all.entrySet()) {
      Scan probe = new Scan(all, lifted, alias, pure, conFields, isTupleCon, staticRefs);
      probe.topOwner = ownerOf(e.getKey(), lifted);
      probe.hoOn = hoOn;
      probe.unitBarriers = unitBarriers;
      probe.initHo(e.getKey(), e.getValue());
      bodyLane.put(e.getKey(),
          probe.laneOf(e.getValue().body(), nodeScope(probe, lifted, e.getKey(), e.getValue())));
      hoCommit.put(e.getKey(), collectHoTailCommits(probe, lifted, e.getKey(), e.getValue()));
    }
    Map<String, String> layers = new LinkedHashMap<>();
    Map<String, Boolean> rec = admitAll(fns, lifted, alias, all, callers, pure, bodyLane,
        blocked, excluded, conFields, pureVerdicts, pureCalled, hoOn, hoCommit, layers,
        scanRefusal);
    // W29V: sequencing firewall for workers containing an unsafe-scalar
    // C downcall (covers every admission path above: roots, helpers,
    // and lifted loops). Removing an admission is always sound for the
    // call-target fixpoint (callers of a removed node deoptimize at the
    // site, exactly like never-admitted callees).
    for (String k : all.keySet()) {
      if (Boolean.TRUE.equals(rec.get(k))) {
        // W29V: self-tail resolution through the lambda-lifted local
        // alias scope (mirrors Ctx.resolveKey for the emitter).
        String owner = ownerOf(k, lifted);
        Function<String, String> resolve =
            q -> alias.getOrDefault(scopedLocalKey(owner, q), q);
        if (!foreignUnsafeSequenceOk(k, all.get(k), resolve)) {
          rec.put(k, false);
          layers.put(k, "UNSAFE_SEQUENCE");
        }
      }
    }
    Map<String, Verdict> out = new LinkedHashMap<>();
    for (String k : fns.keySet()) {
      out.put(k, new Verdict(rec.getOrDefault(k, false)));
    }
    Map<String, Lifted> admittedLifted = new LinkedHashMap<>();
    for (Lifted l : lifted.values()) {
      if (Boolean.TRUE.equals(rec.get(l.key()))) {
        admittedLifted.put(l.key(), l);
      }
    }
    // WO-NOFIB-JVMDIRECT-UNLOCK: opt-in refusal histogram (one line per
    // top-level closure plus one per collected lifted worker). Disabled by
    // default; when disabled no file is touched and verdicts are unchanged.
    if (RefusalHistogram.enabled()) {
      for (String k : fns.keySet()) {
        String outcome = Boolean.TRUE.equals(rec.get(k))
            ? "ADMITTED"
            : "REFUSED:" + layers.getOrDefault(k, "UNADMITTED");
        RefusalHistogram.record("jvmDirect", module, k, outcome);
      }
      for (Lifted l : lifted.values()) {
        String lk = l.key();
        String outcome = Boolean.TRUE.equals(rec.get(lk))
            ? "ADMITTED_LIFTED"
            : "REFUSED:" + layers.getOrDefault(lk, "UNADMITTED");
        RefusalHistogram.record("jvmDirect", module, lk, outcome);
      }
    }
    return new Analysis(out, admittedLifted, lifted);
  }

  /** W24e: purity fixpoint over one node set with a scoped alias. */
  private static Map<String, Boolean> computePurity(
      Map<String, Closure> all,
      Map<String, Lifted> lifted,
      Map<String, String> alias,
      Function<String, List<Rep>> conFields,
      Predicate<String> isTupleCon,
      Map<String, Rep> staticRefs,
      boolean hoOn,
      Map<String, Boolean> unitBarriers,
      Map<String, String> refusalOut) {
    Map<String, Boolean> pure = new LinkedHashMap<>();
    for (String k : all.keySet()) {
      pure.put(k, true);
    }
    boolean changed = true;
    while (changed) {
      changed = false;
      for (Map.Entry<String, Closure> e : all.entrySet()) {
        Scan scan = new Scan(all, lifted, alias, pure, conFields, isTupleCon, staticRefs);
        scan.topOwner = ownerOf(e.getKey(), lifted);
        scan.hoOn = hoOn;
        scan.unitBarriers = unitBarriers;
        scan.initHo(e.getKey(), e.getValue());
        scan.initSubterms(e.getValue());
        Scan.traceArmed = Scan.traceTarget != null && e.getKey().contains(Scan.traceTarget);
        scan.traceNode = e.getKey();
        boolean ok =
            scan.expr(e.getValue().body(), nodeScope(scan, lifted, e.getKey(), e.getValue()),
                new HashSet<>());
        Scan.traceArmed = false;
        if (refusalOut != null) {
          refusalOut.put(e.getKey(), scan.refusal);
        }
        if (pure.get(e.getKey()) && !ok) {
          pure.put(e.getKey(), false);
          changed = true;
        }
      }
    }
    return pure;
  }

  // ---------------- Note [General Strict-ADT Direct Worker Lowering] ----------------
  //
  // G2 general recursive strict-ADT worker admission (INV-QUAL-006): every
  // rule below keys ONLY on general STG/JSTG semantics — constructor arity,
  // field reps (word vs reference lanes), strictness/demand (case-binder
  // evaluation, join-point update flags), recursion structure (SCC shape,
  // caller/callee edges), and closed-world link reachability. Never on
  // benchmark names, module names, symbol names, type names, constructor
  // names, or literal constants.
  //
  // A recursive worker over a multi-constructor strict ADT (a tree/node
  // type with mixed word and child-pointer fields, scrutinized by nested
  // data cases and rebuilt by constructor allocation on return) usually
  // shares its body with pure non-recursive helpers: balancing rewrites,
  // error continuations, and join-point exits. The closed-world call graph
  // then contains caller<->callee bootstrap pairs (the helper calls the
  // join, the join is only called from the helper), and neither side can
  // admit first under a strict target-resolution rule: the helper waits on
  // the join while the join waits on an admitted caller.
  //
  // The helper-closure fixpoint therefore admits a member whose only
  // unresolved targets are fellow pure nodes (members that passed the
  // purity, signature, and lane gates but are still waiting on their own
  // callers). Those sites are deopt edges exactly like the roots fixpoint
  // and the documented contract above: the worker aborts to the eager
  // machine before the call, which runs the callee with exact Haskell
  // semantics (INV-STACK-001..005, INV-RTS-002). Later fixpoint rounds
  // upgrade the sites once the callees admit; a callee that never admits
  // keeps its site eager, which stays sound. Unknown (out-of-program)
  // targets still refuse the caller fail-closed, and every recursive
  // worker still passes the depth/fuel/total-step guards, the scrutinee
  // deopt validation, and the commit-exit rule below unchanged.
  //
  // Laziness is preserved because admission never forces evaluation: a
  // lifted scrutinee is peeked with Thunk.unwrapWhnf and bails out on an
  // unevaluated thunk, and only strict (evaluated-by-construction) fields
  // and case-bound WHNF values flow into worker locals. Each use site
  // below carries a See-reference back to this note.

  /**
   * W24b: nodes admitted to {@code $jvmDirect} emission: the W24 cyclic
   * roots (self/mutually recursive same-module SCCs with an external
   * caller, byte-identical to the W24 rule) plus two helper classes that
   * the Wave 22-Gate sentinels require (See Note [General Strict-ADT
   * Direct Worker Lowering]):
   *
   * <ul>
   *   <li>Non-recursive same-module helpers (rb-tree-map {@code $wbalance}
   *   called from {@code ins}, nqueens/tail-sum/bytearray join points
   *   {@code $j} called from their loops, error-case builders) called
   *   from an admitted worker. Every helper call passes {@code depth - 1}
   *   and propagates the abort flag, so co-recursion through helpers
   *   stays bounded exactly like mutual recursion.</li>
   *   <li>Self-recursive lambda-lifted loops called from any compiled
   *   body (bytearray fill/checksum drivers, tail-sum {@code $wgo}):
   *   eager call sites speculate through the same entry bridge the
   *   workers use, so refused owners still reach the fast loop.</li>
   * </ul>
   *
   * <p>Every admitted node's call targets must resolve to a fellow
   * admitted member or an emitted total {@code $pure} leaf
   * (guarded-division abort-cell leaves excluded, as in W24). A call to
   * any other known same-module function keeps the caller admitted but
   * deoptimizes at that site (abort before the call, so the eager
   * re-execution runs it exactly); calls to unknown/foreign targets
   * refuse the caller exactly like W24.
   */
  private static Map<String, Boolean> admitAll(
      Map<String, Closure> fns,
      Map<String, Lifted> lifted,
      Map<String, String> alias,
      Map<String, Closure> all,
      Map<String, Closure> callers,
      Map<String, Boolean> pure,
      Map<String, Rep> bodyLane,
      Predicate<String> blocked,
      Predicate<String> excluded,
      Function<String, List<Rep>> conFields,
      Map<String, PureWorkerLowering.Verdict> pureVerdicts,
      Set<String> pureCalled,
      boolean hoOn,
      Map<String, Set<App>> hoCommit,
      Map<String, String> layers,
      Map<String, String> scanRefusal) {
    Map<String, Boolean> rec = new LinkedHashMap<>();
    for (String k : all.keySet()) {
      rec.put(k, false);
    }
    if (!enabled()) {
      for (String k : all.keySet()) {
        layers.put(k, "GLOBAL_OFF");
      }
      return rec;
    }
    Map<String, Set<String>> succ = new LinkedHashMap<>();
    for (Map.Entry<String, Closure> e : all.entrySet()) {
      Set<String> edges = new HashSet<>();
      collectCalls(e.getValue().body(), all, alias, ownerOf(e.getKey(), lifted), edges);
      succ.put(e.getKey(), edges);
    }
    Set<String> nodes = new HashSet<>();
    for (String k : all.keySet()) {
      if (!Boolean.TRUE.equals(pure.get(k))) {
        String r = scanRefusal == null ? null : scanRefusal.get(k);
        layers.put(k, r == null ? "IMPURE" : "IMPURE:" + r);
        continue;
      }
      if (!jvmDirectSig(all.get(k))) {
        layers.put(k, "BAD_SIG");
        continue;
      }
      String blockKey = lifted.containsKey(k) ? lifted.get(k).ownerKey() : k;
      if (blocked.test(blockKey) || (!lifted.containsKey(k) && excluded.test(k))) {
        if (Scan.traceTarget != null && k.contains(Scan.traceTarget)) {
          System.err.println("W24WHY node " + k + " blocked=" + blocked.test(blockKey)
              + " excluded=" + (!lifted.containsKey(k) && excluded.test(k)));
        }
        layers.put(k, blocked.test(blockKey) ? "BLOCKED" : "EXCLUDED_PURE_REC");
        continue;
      }
      Rep declared = resultRep(all.get(k));
      List<Rep> multi = multiResultLanes(all.get(k));
      Rep lane = bodyLane.get(k);
      if (isMultiLanes(multi)) {
        // W278-s2c: the declared product lanes are the body's result
        // type by construction (frontend-arbitrated); the single-lane
        // body walk only proves the body is laneable at all (a tuple
        // tail walks as the lifted product lane). Lifted workers keep
        // the legacy convention: their free-variable threading has no
        // carrier bridge yet, so they stay refused fail-closed.
        if (lane == null || lifted.containsKey(k)) {
          layers.put(k, "LANE_MISMATCH");
          continue;
        }
      } else if (lane == null || declared == null || lane.isRef() != declared.isRef()
          || (!lane.equals(declared) && !Admission.sameWordLane(lane, declared))) {
        // W276-s1c: unboxed-sum tag results cross INT/WORD on the one long
        // lane (Admission.sameWordLane), as in the arm-join lane walk.
        layers.put(k, "LANE_MISMATCH");
        continue;
      }
      nodes.add(k);
    }
    if (System.getProperty("jvmDirect.debug") != null) {
      for (String k : all.keySet()) {
        Closure c = all.get(k);
        System.err.println("W24DBG node=" + k + " pure=" + pure.get(k)
            + " sig=" + jvmDirectSig(c) + " lane=" + bodyLane.get(k)
            + " declared=" + resultRep(c)
            + " inNodes=" + nodes.contains(k));
      }
    }
    Map<String, Integer> comp = strongComponents(nodes, succ);
    Map<Integer, Integer> compSize = new HashMap<>();
    for (int c : comp.values()) {
      compSize.put(c, compSize.getOrDefault(c, 0) + 1);
    }
    Map<String, Boolean> cyclic = new LinkedHashMap<>();
    for (String k : nodes) {
      boolean selfLoop = succ.getOrDefault(k, Set.of()).contains(k);
      cyclic.put(k, selfLoop || compSize.getOrDefault(comp.get(k), 0) > 1);
    }
    // W24 roots: cyclic top-level members (lifted loops use the helper
    // and self-rec rules below instead).
    Map<String, Boolean> admit = new LinkedHashMap<>();
    for (String k : all.keySet()) {
      admit.put(k, !lifted.containsKey(k) && nodes.contains(k)
          && Boolean.TRUE.equals(cyclic.get(k)));
    }
    // Target closure over the greatest fixpoint: a candidate stays
    // admitted exactly when every call target is a fellow admitted
    // member or an emitted total $pure leaf. Targets that are known
    // same-module functions but neither (impure, unfit signature,
    // blocked) do NOT refuse the caller: the emitter deoptimizes at
    // that site (abort before the call). Unknown/foreign targets refuse,
    // exactly like W24.
    boolean changed = true;
    while (changed) {
      changed = false;
      for (String m : all.keySet()) {
        if (!Boolean.TRUE.equals(admit.get(m))) {
          continue;
        }
        for (String t : succ.getOrDefault(m, Set.of())) {
          if (!all.containsKey(t)) {
            admit.put(m, false);
            layers.put(m, "UNKNOWN_TARGET:" + t);
            changed = true;
            break;
          }
          if (Boolean.TRUE.equals(admit.get(t))) {
            continue;
          }
          if (!nodes.contains(t)) {
            // Known but unfit: deopt site (emitter aborts before calling).
            continue;
          }
          PureWorkerLowering.Verdict tv =
              pureVerdicts.getOrDefault(t, PureWorkerLowering.Verdict.NONE);
          if (tv.leaf() && tv.pureSig() && !tv.pureGuarded() && pureCalled.contains(t)) {
            continue;
          }
          // Fellow candidate, not yet admitted: wait for the fixpoint
          // (the helper rule below may still admit it when called from
          // admitted code). The emitter deoptimizes at the site while
          // the callee stays unadmitted, so keeping the caller is sound.
          continue;
        }
      }
    }
    if (!admit.containsValue(true)) {
      // No roots: helpers and self-rec loops below still need a seed, so
      // there is nothing to admit. (Lifted self-rec loops are seeded
      // below independently of roots.)
      return seedLiftedSelfRec(fns, lifted, alias, all, callers, succ, admit, rec,
          pureVerdicts, pureCalled, comp, cyclic, nodes, hoCommit, layers);
    }
    Map<String, Set<String>> callerSucc = new LinkedHashMap<>();
    for (Map.Entry<String, Closure> e : callers.entrySet()) {
      Set<String> edges = new HashSet<>();
      collectCalls(e.getValue().body(), all, alias, e.getKey(), edges);
      callerSucc.put(e.getKey(), edges);
    }
    Map<Integer, Boolean> compExternal = new HashMap<>();
    for (Map.Entry<String, Set<String>> e : callerSucc.entrySet()) {
      for (String t : e.getValue()) {
        if (!Boolean.TRUE.equals(admit.get(t))) {
          continue;
        }
        Integer tc = comp.get(t);
        Integer cc = comp.get(e.getKey());
        if (tc == null || cc == null || !tc.equals(cc)) {
          compExternal.put(tc, true);
        }
      }
    }
    // W24d: lifted callers count as external too. A top-level cycle driven
    // only from a lambda-lifted body (rb-tree `ins` from a SpecConstr fold
    // lambda) is live code, not a purely internal cycle: its own entry
    // prologue speculates on every call, so no call-site bridge is needed.
    for (Map.Entry<String, Set<String>> e : succ.entrySet()) {
      if (callerSucc.containsKey(e.getKey())) {
        continue;
      }
      for (String t : e.getValue()) {
        if (!Boolean.TRUE.equals(admit.get(t))) {
          continue;
        }
        Integer tc = comp.get(t);
        Integer cc = comp.get(e.getKey());
        if (tc == null || cc == null || !tc.equals(cc)) {
          compExternal.put(tc, true);
        }
      }
    }
    for (String k : all.keySet()) {
      if (lifted.containsKey(k)) {
        continue;
      }
      if (Boolean.TRUE.equals(admit.get(k))
          && Boolean.TRUE.equals(compExternal.get(comp.get(k)))) {
        rec.put(k, true);
      } else if (Boolean.TRUE.equals(admit.get(k))) {
        // Cyclic but purely internal: keep unadmitted (W24 rule), unless
        // called from admitted code (helper rule, closed below). W31: a
        // top-level HO-callee-shaped candidate is live to dynamic Pap
        // application (resolveHo binds its $jvmDirect method at runtime),
        // which the static call graph cannot see, so the external-caller
        // gate does not apply while hoDevirt is on. The W24e commit-exit
        // rule below still applies; the admit entry stays set so fellow
        // targets resolve exactly like externally rooted members.
        if (hoOn && Scan.hoCalleeShape(all.get(k))) {
          rec.put(k, true);
        } else {
          admit.put(k, false);
          layers.put(k, "INTERNAL_CYCLE");
        }
      }
    }
    // w279-s2b: acyclic chain depths in the rooted helper closure below.
    Map<String, Integer> chainDepth = new HashMap<>();
    // Helper closure: any candidate called from an admitted node is
    // admitted when its own targets resolve (deopt sites included).
    // Lifted self-recursive loops called from any compiled body are
    // admitted: eager call sites bridge through the worker method.
    // W24e: pure non-recursive jumped-to joins participate (loop exits);
    // no blanket isDeadJoin veto (impure joins are already excluded via
    // the purity/signature nodes gate).
    changed = true;
    while (changed) {
      changed = false;
      // Seed: lifted self-rec loops with any caller (node or top-level), plus
      // Track E mutually-recursive lifted SCCs whose component has a caller
      // outside itself (mirroring the top-level roots rule; the shared
      // depth-1/fuel/total-step guards bound them identically).
      for (Lifted l : lifted.values()) {
        if (Boolean.TRUE.equals(rec.get(l.key())) || !nodes.contains(l.key())) {
          continue;
        }
        // A self-edge through the local-name alias counts as recursion too:
        // real JSTG free lists may or may not name the recursive binder.
        boolean selfLoop =
            l.selfRec() || succ.getOrDefault(l.key(), Set.of()).contains(l.key());
        boolean seed = selfLoop && hasCaller(l.key(), succ, callerSucc);
        if (!seed && !selfLoop) {
          Integer lc = comp.get(l.key());
          seed = lc != null && compSize.getOrDefault(lc, 0) > 1
              && sccHasExternalCaller(l.key(), comp, succ, callerSucc);
        }
        if (seed) {
          rec.put(l.key(), true);
          changed = true;
        }
      }
      for (String m : all.keySet()) {
        if (Boolean.TRUE.equals(rec.get(m)) || !nodes.contains(m)) {
          continue;
        }
        if (lifted.containsKey(m) && !(lifted.get(m).selfRec() && hasCaller(m, succ, callerSucc))) {
          // Acyclic lifted: needs an admitted caller, OR (W28F-3F) is an
          // unswitched/peeled entry wrapper with a live caller that calls
          // into an already-admitted worker.
          boolean linked = callsFromAdmitted(m, all, succ, rec)
              || (hasCaller(m, succ, callerSucc) && callsAdmitted(m, succ, rec));
          if (!linked) {
            layers.put(m, "NO_ADMITTED_CALLER");
            continue;
          }
        } else if (!lifted.containsKey(m)) {
          // Top-level: members need an admitted caller; the
          // external-caller gate above already admitted live cyclic
          // members. W24d: a cyclic member called from admitted code is
          // live too (the caller bridges through the worker method), so
          // the admitted-caller check below covers cyclic members as
          // well. Truly internal cycles still refuse: admission only
          // grows from already-admitted callers.
          boolean fromAdmitted = false;
          for (String n : all.keySet()) {
            if (Boolean.TRUE.equals(rec.get(n)) && succ.getOrDefault(n, Set.of()).contains(m)) {
              fromAdmitted = true;
              break;
            }
          }
          // w279-s2b: acyclic nested helper with a live caller but no
          // admitted caller seeds from its own targets (pure leaves /
          // admitted workers) up to the chain cap (INV-STACK-004).
          // w280-s2b: an acyclic strict multi-lane leaf/wrapper likewise
          // seeds itself (its targets still resolve below; fellow multi
          // tails ride the scalarized carrier, depth-1 per hop).
          int chainD = acyclicChainDepth(m, succ, rec, pureVerdicts, pureCalled, chainDepth);
          if (!fromAdmitted && !(chainD >= 1 && chainD <= MAX_ACYCLIC_JVM_CHAIN
              && !Boolean.TRUE.equals(cyclic.get(m)) && hasCaller(m, succ, callerSucc))
              && !(isStrictMultiNode(m, all) && !Boolean.TRUE.equals(cyclic.get(m))
                  && hasCaller(m, succ, callerSucc))) {
            layers.put(m, "NO_ADMITTED_CALLER");
            continue;
          }
          if (chainD >= 1) {
            chainDepth.put(m, chainD);
          }
        }
        String badTarget =
            targetsResolve(m, succ, rec, all, nodes, pureVerdicts, pureCalled, admit);
        if (badTarget == null) {
          rec.put(m, true);
          changed = true;
        } else if (all.containsKey(badTarget) && nodes.contains(badTarget)) {
          // G2 fellow-target bootstrap (See Note [General Strict-ADT
          // Direct Worker Lowering]): a helper whose only unresolved
          // targets are fellow pure nodes still admits. Those sites are
          // deopt edges exactly like the roots fixpoint above, and later
          // rounds upgrade them once the callees admit (a callee that
          // never admits keeps its site eager, which stays sound).
          rec.put(m, true);
          changed = true;
        } else {
          layers.put(m, "TARGETS_UNRESOLVED:" + badTarget);
        }
      }
    }
    // W24c: drop workers whose scrutinee spine would deoptimize (dead
    // dispatch labels poison the class file; the eager path runs them).
    validateScrutineeDeopt(all, alias, lifted, rec, pureVerdicts, pureCalled, layers);
    // W24e: every recursive worker must have a commit exit (a syntactic
    // path that returns a value or tail-calls an admitted helper/join that
    // commits). Loops whose every exit deoptimizes can never commit and
    // would only burn iterations before aborting (O(N^2) re-entry risk).
    enforceCommitExits(all, lifted, succ, callerSucc, rec, pureVerdicts, pureCalled, alias, cyclic,
        hoCommit, layers);
    if (System.getProperty("jvmDirect.debug") != null) {
      for (Map.Entry<String, Boolean> e : rec.entrySet()) {
        if (Boolean.TRUE.equals(e.getValue())) {
          System.err.println("W24REC admitted=" + e.getKey());
        }
      }
    }
    return rec;
  }

  /**
   * W24e: drop every recursive admitted worker with no commit exit, then
   * orphan helpers left without an admitted caller, to a fixpoint. A
   * worker is recursive when it self-loops or sits in a multi-node SCC.
   */
  private static boolean callsFromAdmitted(
      String m, Map<String, Closure> all, Map<String, Set<String>> succ, Map<String, Boolean> rec) {
    for (String n : all.keySet()) {
      if (Boolean.TRUE.equals(rec.get(n)) && succ.getOrDefault(n, Set.of()).contains(m)) {
        return true;
      }
    }
    return false;
  }

  private static boolean callsAdmitted(
      String m, Map<String, Set<String>> succ, Map<String, Boolean> rec) {
    for (String n : succ.getOrDefault(m, Set.of())) {
      if (Boolean.TRUE.equals(rec.get(n))) {
        return true;
      }
    }
    return false;
  }

  /**
   * w279-s2b bound: maximum acyclic nested-helper chain admitted to
   * {@code $jvmDirect} without an admitted caller (helper -> helper ->
   * ... -> admitted worker / total {@code $pure} leaf). Fellow calls pass
   * {@code depth - 1} under the shared max-depth bound, so Java frames stay
   * bounded (INV-STACK-004); the cap only bounds emitted worker count.
   */
  static final int MAX_ACYCLIC_JVM_CHAIN = 8;

  /**
   * w280-s2b: whether {@code m} is a strict multi-field numeric node: a
   * 2-3 all-word-lane result (see {@link #multiResultLanes}) whose fellow
   * tails/consumers ride the scalarized carrier. Such acyclic nodes seed
   * themselves in both helper closures above; cyclic products keep the
   * W24 root rule unchanged.
   */
  private static boolean isStrictMultiNode(String m, Map<String, Closure> all) {
    Closure cl = all.get(m);
    return cl != null && isMultiLanes(multiResultLanes(cl));
  }

  /**
   * w279-s2b: chain depth of {@code m} when every call target is an
   * already-admitted worker (its recorded acyclic depth, 0 for cyclic
   * roots) or a total unguarded {@code $pure} leaf (depth 0); -1 otherwise
   * (including zero targets). Least-fixpoint friendly: a caller admits in
   * a later round than its acyclic callee, never earlier.
   */
  private static int acyclicChainDepth(
      String m, Map<String, Set<String>> succ, Map<String, Boolean> rec,
      Map<String, PureWorkerLowering.Verdict> pureVerdicts, Set<String> pureCalled,
      Map<String, Integer> depth) {
    Set<String> targets = succ.getOrDefault(m, Set.of());
    if (targets.isEmpty()) {
      return -1;
    }
    int d = 0;
    for (String t : targets) {
      if (Boolean.TRUE.equals(rec.get(t))) {
        d = Math.max(d, depth.getOrDefault(t, 0));
        continue;
      }
      PureWorkerLowering.Verdict tv =
          pureVerdicts.getOrDefault(t, PureWorkerLowering.Verdict.NONE);
      if (!(tv.leaf() && tv.pureSig() && !tv.pureGuarded() && pureCalled.contains(t))) {
        return -1;
      }
    }
    return d + 1;
  }

  private static void enforceCommitExits(Map<String, Closure> all,
      Map<String, Lifted> lifted, Map<String, Set<String>> succ,
      Map<String, Set<String>> callerSucc, Map<String, Boolean> rec,
      Map<String, PureWorkerLowering.Verdict> pureVerdicts, Set<String> pureCalled,
      Map<String, String> alias, Map<String, Boolean> cyclic,
      Map<String, Set<App>> hoCommit, Map<String, String> layers) {
    boolean firstPass = true;
    boolean changed = true;
    while (changed) {
      changed = false;
      for (String k : all.keySet()) {
        if (!Boolean.TRUE.equals(rec.get(k))) {
          continue;
        }
        // W24e: Tarjan cyclicity (self-loop or any multi-node SCC —
        // pairwise edge checks miss 3+ cycles, so use the SCC map).
        if (!Boolean.TRUE.equals(cyclic.get(k))) {
          continue;
        }
        if (!hasCommitExit(k, all, lifted, alias, rec, pureVerdicts, pureCalled,
            new HashSet<>(), hoCommit)) {
          rec.put(k, false);
          layers.put(k, "NO_COMMIT");
          changed = true;
          if (System.getProperty("jvmDirect.debug") != null) {
            System.err.println("W24E no-commit refuse=" + k);
          }
        }
      }
      if (changed || firstPass) {
        firstPass = false;
        // Orphan helpers: admitted non-recursive nodes with neither an
        // admitted caller nor a live wrapper link into an admitted callee.
        boolean orphanChanged = true;
        while (orphanChanged) {
          orphanChanged = false;
          for (String k : all.keySet()) {
            if (!Boolean.TRUE.equals(rec.get(k))) {
              continue;
            }
            if (Boolean.TRUE.equals(cyclic.get(k))) {
              continue;
            }
            boolean keep = callsFromAdmitted(k, all, succ, rec)
                || (lifted.containsKey(k)
                    && hasCaller(k, succ, callerSucc)
                    && callsAdmitted(k, succ, rec));
            if (!keep && lifted.containsKey(k)) {
              rec.put(k, false);
              layers.put(k, "ORPHAN_HELPER");
              orphanChanged = true;
            }
          }
          changed = changed || orphanChanged;
        }
      }
    }
  }

  /**
   * W24e: whether {@code key}'s body has a syntactic commit path: reaches
   * a value return ({@code ConE}/{@code LitE}/{@code OpE}/nullary
   * scope value) or tail-calls an admitted non-self helper/join that
   * itself commits, rather than every exit hitting an unadmitted
   * (deopt) target. Self-calls loop, they do not commit. Total
   * {@code $pure} leaves commit. {@code visited} guards mutual recursion.
   */
  private static boolean hasCommitExit(String key, Map<String, Closure> all,
      Map<String, Lifted> lifted, Map<String, String> alias, Map<String, Boolean> rec,
      Map<String, PureWorkerLowering.Verdict> pureVerdicts,
      Set<String> pureCalled, Set<String> visited, Map<String, Set<App>> hoCommit) {
    if (!visited.add(key)) {
      return false;
    }
    Closure cl = all.get(key);
    if (cl == null) {
      return false;
    }
    return exprCommits(cl.body(), key, all, lifted, alias, rec, pureVerdicts, pureCalled,
        visited, hoCommit);
  }

  private static boolean exprCommits(Expr e, String self, Map<String, Closure> all,
      Map<String, Lifted> lifted, Map<String, String> alias, Map<String, Boolean> rec,
      Map<String, PureWorkerLowering.Verdict> pureVerdicts,
      Set<String> pureCalled, Set<String> visited, Map<String, Set<App>> hoCommit) {
    if (e instanceof LitE || e instanceof ConE || e instanceof OpE) {
      return true;
    }
    if (e instanceof TickE t) {
      return exprCommits(t.body(), self, all, lifted, alias, rec, pureVerdicts, pureCalled,
          visited, hoCommit);
    }
    if (e instanceof LetE l) {
      return exprCommits(l.body(), self, all, lifted, alias, rec, pureVerdicts, pureCalled,
          visited, hoCommit);
    }
    if (e instanceof CaseE c) {
      for (Alt a : c.alts()) {
        if (exprCommits(a.rhs(), self, all, lifted, alias, rec, pureVerdicts, pureCalled,
            new HashSet<>(visited), hoCommit)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof App app) {
      String owner = ownerOf(self, lifted);
      String t =
          alias.getOrDefault(scopedLocalKey(owner, app.fun().key()), app.fun().key());
      if (t.equals(self)) {
        return false;
      }
      // W31 (M5): a tail-reachable dynamic call commits with the callee's
      // value only when it passes the full higher-order gate (this walk
      // only visits body/arm positions, never scrutinees): the precomputed
      // per-node commit set holds exactly the tail apps admitted by
      // shape, lane/direction match, position, and replay-unit barrier.
      // Unknown globals, known static callees, mismatched lanes, and
      // barrier units never appear in the set, so they do not commit.
      // Static primop helpers and known callees keep their existing rules.
      if (hoCommit.getOrDefault(self, Set.of()).contains(app)) {
        return true;
      }
      if (Boolean.TRUE.equals(rec.get(t))) {
        // Admitted non-self target commits iff its body commits. A
        // present-but-unadmitted callee does NOT commit: its call site
        // deoptimizes (the emitter aborts before the call), so counting
        // its body would admit loops that speculate N steps and then
        // abort at the exit anyway.
        return hasCommitExit(t, all, lifted, alias, rec, pureVerdicts, pureCalled,
            new HashSet<>(visited), hoCommit);
      }
      PureWorkerLowering.Verdict tv =
          pureVerdicts.getOrDefault(t, PureWorkerLowering.Verdict.NONE);
      if (tv.leaf() && tv.pureSig() && !tv.pureGuarded() && pureCalled.contains(t)) {
        return true;
      }
      if (isBignumDirectCall(app.fun()) || isBignumToIntCall(app.fun())
          || isPowImplCall(app.fun())
          || isBignumUnaryCall(app.fun()) || isBignumFromWordCall(app.fun())
          || isBignumToWordCall(app.fun()) || isBignumCmpCall(app.fun())
          || isListIndexCall(app.fun())) {
        return true;
      }
      // A bare local load (empty-arg app of a name no worker owns) is a
      // value return in tail position (see Emitter.tail): it commits.
      if (app.args().isEmpty() && !all.containsKey(t)) {
        return true;
      }
      return false;
    }
    return false;
  }

  /**
   * W24b: seed pass when no cyclic root exists (every candidate is a DAG
   * or isolated loop): admit lifted self-recursive loops called from any
   * compiled body, then close under the helper rule. Returns the final
   * map directly.
   */
  private static Map<String, Boolean> seedLiftedSelfRec(
      Map<String, Closure> fns,
      Map<String, Lifted> lifted,
      Map<String, String> alias,
      Map<String, Closure> all,
      Map<String, Closure> callers,
      Map<String, Set<String>> succ,
      Map<String, Boolean> admit,
      Map<String, Boolean> rec,
      Map<String, PureWorkerLowering.Verdict> pureVerdicts,
      Set<String> pureCalled,
      Map<String, Integer> comp,
      Map<String, Boolean> cyclic,
      Set<String> nodes,
      Map<String, Set<App>> hoCommit,
      Map<String, String> layers) {
    Map<String, Set<String>> callerSucc = new LinkedHashMap<>();
    for (Map.Entry<String, Closure> e : callers.entrySet()) {
      Set<String> edges = new HashSet<>();
      collectCalls(e.getValue().body(), all, alias, e.getKey(), edges);
      callerSucc.put(e.getKey(), edges);
    }
    // w279-s2b: acyclic chain depths for helpers admitted below without
    // an admitted caller (seeded from pure-leaf/admitted targets upward).
    Map<String, Integer> chainDepth = new HashMap<>();
    boolean changed = true;
    while (changed) {
      changed = false;
      for (Lifted l : lifted.values()) {
        if (Boolean.TRUE.equals(rec.get(l.key())) || !nodes.contains(l.key())) {
          continue;
        }
        // A self-edge through the local-name alias counts as recursion too:
        // real JSTG free lists may or may not name the recursive binder.
        // Track E: multi-node lifted SCCs seed exactly like self-loops when
        // their component has an outside caller (mirroring the rooted path).
        boolean selfLoop =
            l.selfRec() || succ.getOrDefault(l.key(), Set.of()).contains(l.key());
        boolean seed = selfLoop && hasCaller(l.key(), succ, callerSucc);
        if (!seed && !selfLoop && Boolean.TRUE.equals(cyclic.get(l.key()))) {
          seed = sccHasExternalCaller(l.key(), comp, succ, callerSucc);
        }
        if (seed) {
          rec.put(l.key(), true);
          changed = true;
        }
      }
      for (String m : all.keySet()) {
        if (Boolean.TRUE.equals(rec.get(m)) || !nodes.contains(m)) {
          continue;
        }
        // W24d: no cyclic veto here either (see the rooted path above):
        // admission grows only from already-admitted callers.
        int chainD = acyclicChainDepth(m, succ, rec, pureVerdicts, pureCalled, chainDepth);
        boolean linked = callsFromAdmitted(m, all, succ, rec)
            || (lifted.containsKey(m)
                && !Boolean.TRUE.equals(cyclic.get(m))
                && hasCaller(m, succ, callerSucc)
                && callsAdmitted(m, succ, rec))
            // w279-s2b: acyclic top-level nested helper seeded by its own
            // targets (pure leaves / admitted workers), mirroring the
            // lifted arm above; depth caps the chain (INV-STACK-004).
            // w280-s2b: acyclic strict multi-lane leaves/wrappers seed
            // identically (no cyclic root exists to seed from).
            || (!lifted.containsKey(m)
                && !Boolean.TRUE.equals(cyclic.get(m))
                && hasCaller(m, succ, callerSucc)
                && chainD >= 1 && chainD <= MAX_ACYCLIC_JVM_CHAIN)
            || (!lifted.containsKey(m)
                && !Boolean.TRUE.equals(cyclic.get(m))
                && isStrictMultiNode(m, all)
                && hasCaller(m, succ, callerSucc));
        if (!linked) {
          layers.put(m, "NO_ADMITTED_CALLER");
          continue;
        }
        String seedBad =
            targetsResolve(m, succ, rec, all, nodes, pureVerdicts, pureCalled, admit);
        if (seedBad == null) {
          rec.put(m, true);
          if (chainD >= 1) {
            chainDepth.put(m, chainD);
          }
          changed = true;
        } else if (all.containsKey(seedBad) && nodes.contains(seedBad)) {
          // G2 fellow-target bootstrap, mirrored from the rooted path
          // (See Note [General Strict-ADT Direct Worker Lowering]): a
          // helper in a module with no cyclic top-level roots faces the
          // same caller<->callee bootstrap deadlock (the helper waits on
          // a fellow pure node while that node waits on an admitted
          // caller), so it admits on the identical deopt-edge contract:
          // the site aborts to the eager machine until the callee
          // admits, and later fixpoint rounds upgrade it. Without this
          // mirror, modules whose recursion lives entirely in lifted
          // locals (worker/wrapper splits, join-point nests) admit
          // strictly less than identical modules with a cyclic top-level
          // member, for no semantic reason. Unknown targets still refuse
          // fail-closed below, and the scrutinee/commit guards run
          // unchanged afterwards.
          rec.put(m, true);
          changed = true;
        } else {
          layers.put(m, "TARGETS_UNRESOLVED:" + seedBad);
        }
      }
    }
    // W24c: same dead-dispatch guard as the rooted path (lifted loops
    // with scrutinee deopts refuse identically).
    validateScrutineeDeopt(all, alias, lifted, rec, pureVerdicts, pureCalled, layers);
    enforceCommitExits(all, lifted, succ, callerSucc, rec, pureVerdicts, pureCalled, alias, cyclic,
        hoCommit, layers);
    if (System.getProperty("jvmDirect.debug") != null) {
      for (Map.Entry<String, Boolean> e : rec.entrySet()) {
        if (Boolean.TRUE.equals(e.getValue())) {
          System.err.println("W24REC admitted=" + e.getKey());
        }
      }
    }
    return rec;
  }

  /** W24b: whether any compiled body calls {@code key}. */
  private static boolean hasCaller(String key, Map<String, Set<String>> succ,
      Map<String, Set<String>> callerSucc) {
    for (Set<String> edges : succ.values()) {
      if (edges.contains(key)) {
        return true;
      }
    }
    for (Set<String> edges : callerSucc.values()) {
      if (edges.contains(key)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Track E: whether a lifted loop's Tarjan component has a caller outside
   * the component. Top-level mutual SCCs gate on exactly this ({@code
   * compExternal}: a purely internal cycle keeps the eager path); lifted
   * loops previously seeded only self-loops, so a mutually-recursive
   * lifted SCC with an external caller was refused while the identical
   * top-level shape was admitted. Callers with no component entry
   * (unadmitted nodes, top-level-only bodies) count as outside. The
   * admitted SCC stays bounded by the shared depth-1 sibling-call,
   * fuel-quantum, and total-step guards (INV-STACK-004/005), exactly like
   * top-level mutual recursion.
   */
  private static boolean sccHasExternalCaller(String key, Map<String, Integer> comp,
      Map<String, Set<String>> succ, Map<String, Set<String>> callerSucc) {
    Integer c = comp.get(key);
    if (c == null) {
      return hasCaller(key, succ, callerSucc);
    }
    for (Map.Entry<String, Set<String>> e : succ.entrySet()) {
      if (e.getValue().contains(key)) {
        Integer sc = comp.get(e.getKey());
        if (sc == null || !sc.equals(c)) {
          return true;
        }
      }
    }
    for (Map.Entry<String, Set<String>> e : callerSucc.entrySet()) {
      if (e.getValue().contains(key)) {
        Integer sc = comp.get(e.getKey());
        if (sc == null || !sc.equals(c)) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * W24b: whether every call target of {@code m} resolves under the
   * admission discipline: admitted members and total {@code $pure} leaves
   * link directly; known-but-unadmitted same-module functions become
   * deopt sites (emitter aborts before calling). Unknown targets fail.
   *
   * <p>WO-NOFIB-JVMDIRECT-UNLOCK: returns the first blocking target key,
   * or null when every target resolves. Null-ness is exactly the legacy
   * boolean; the key feeds the refusal histogram only.
   */
  private static String targetsResolve(String m, Map<String, Set<String>> succ,
      Map<String, Boolean> rec, Map<String, Closure> all, Set<String> nodes,
      Map<String, PureWorkerLowering.Verdict> pureVerdicts, Set<String> pureCalled,
      Map<String, Boolean> admit) {
    for (String t : succ.getOrDefault(m, Set.of())) {
      if (!all.containsKey(t)) {
        return t;
      }
      if (Boolean.TRUE.equals(rec.get(t))) {
        continue;
      }
      if (!nodes.contains(t)) {
        continue;
      }
      PureWorkerLowering.Verdict tv =
          pureVerdicts.getOrDefault(t, PureWorkerLowering.Verdict.NONE);
      if (tv.leaf() && tv.pureSig() && !tv.pureGuarded() && pureCalled.contains(t)) {
        continue;
      }
      if (Boolean.TRUE.equals(admit.get(t))) {
        continue;
      }
      return t;
    }
    return null;
  }

  /** Iterative Tarjan SCC over {@code nodes} (mirrors $pureRec; iterative). */
  private static Map<String, Integer> strongComponents(
      Set<String> nodes, Map<String, Set<String>> succ) {
    Map<String, Integer> index = new HashMap<>();
    Map<String, Integer> low = new HashMap<>();
    Map<String, Integer> comp = new HashMap<>();
    Deque<String> stack = new ArrayDeque<>();
    Set<String> onStack = new HashSet<>();
    int[] next = {0};
    int[] ncomp = {0};
    record Frame(String v, java.util.Iterator<String> it) {}
    for (String root : nodes) {
      if (index.containsKey(root)) {
        continue;
      }
      index.put(root, next[0]);
      low.put(root, next[0]);
      next[0]++;
      stack.push(root);
      onStack.add(root);
      Deque<Frame> work = new ArrayDeque<>();
      work.push(new Frame(root, succ.getOrDefault(root, Set.of()).iterator()));
      while (!work.isEmpty()) {
        Frame f = work.peek();
        if (f.it().hasNext()) {
          String w = f.it().next();
          if (!nodes.contains(w)) {
            continue;
          }
          if (!index.containsKey(w)) {
            index.put(w, next[0]);
            low.put(w, next[0]);
            next[0]++;
            stack.push(w);
            onStack.add(w);
            work.push(new Frame(w, succ.getOrDefault(w, Set.of()).iterator()));
          } else if (onStack.contains(w)) {
            low.put(f.v(), Math.min(low.get(f.v()), index.get(w)));
          }
        } else {
          work.pop();
          if (!work.isEmpty()) {
            String parent = work.peek().v();
            low.put(parent, Math.min(low.get(parent), low.get(f.v())));
          }
          if (low.get(f.v()).equals(index.get(f.v()))) {
            int c = ncomp[0]++;
            String w;
            do {
              w = stack.pop();
              onStack.remove(w);
              comp.put(w, c);
            } while (!w.equals(f.v()));
          }
        }
      }
    }
    return comp;
  }

  /**
   * W24b: declared result rep of a closure: the single non-void result
   * rep, or void when every result is zero-width (a state-threaded loop
   * returning only the erased token). Null unless the results are exactly
   * one value lane or all void.
   */
  static Rep resultRep(Closure cl) {
    if (cl.typeReps() == null) {
      return null;
    }
    List<Rep> rs = new ArrayList<>();
    for (Rep r : cl.typeReps()) {
      if (r != null && !r.isVoid()) {
        rs.add(r);
      }
    }
    return rs.size() == 1 ? rs.get(0) : (rs.isEmpty() ? Rep.VOID : null);
  }

  /**
   * W278-s2c: scalarized strict-product result lanes of a closure: 2-3
   * non-void results, every lane a word kind, with an admitted
   * {@code UnboxedRet} carrier shape ({@link PureWorkerLowering#multiResult}).
   * Such a {@code $jvmDirect} worker returns the lanes in the
   * escape-analysis-scalarized carrier instead of allocating a boxed
   * {@code Con} product at its tail and immediately destructuring it at
   * the consuming {@code multi} case; the carrier never escapes the
   * inlined call (its fields are extracted into locals at the call
   * site), so no intermediate boxed carrier object is allocated in
   * steady state. Empty for every other shape (reference/double lanes,
   * 4+ lanes, single-lane results): those keep the legacy convention
   * exactly. General and lane-keyed only.
   */
  static List<Rep> multiResultLanes(Closure cl) {
    List<Rep> rs = PureWorkerLowering.multiResult(cl);
    if (rs == null || rs.size() > 3) {
      return List.of();
    }
    for (Rep r : rs) {
      if (!isWordKind(r.kind())) {
        return List.of();
      }
    }
    return rs;
  }

  /** W278-s2c: whether a lane list is a scalarized multi-lane result. */
  static boolean isMultiLanes(List<Rep> lanes) {
    return lanes != null && lanes.size() >= 2;
  }

  /**
   * w283-s4a bound: non-void value formals of one {@code $jvmDirect}
   * worker, aligned with the {@code $pure} cap (8) and the Codegen
   * {@code directUnboxedFormalsOk} lane gate. One worker method per
   * admitted closure regardless of arity, so widening 6-&gt;8 adds no
   * methods (METHODS_SAFE census unchanged in count; descriptors grow
   * by at most two lanes against the POOL_SAFE-gated census). Depth,
   * quantum, and total-step bounce bounds are untouched
   * (INV-STACK-004): recursive calls still pass {@code depth - 1}.
   */
  static final int MAX_JVM_DIRECT_FORMALS = 8;

  /**
   * W24b: whether the closure's signature fits the raw {@code $jvmDirect}
   * convention: at most {@link #MAX_JVM_DIRECT_FORMALS} non-void formals
   * of admitted value lanes (long-carried word lanes including 64-bit
   * and sub-word, plus lifted, unlifted, and address references;
   * zero-width state formals are erased and take no slot), and exactly
   * one non-void admitted result — or an all-void (state-threaded)
   * result. Vector, boxed, and FP lanes stay on the eager path
   * (fail-closed).
   */
  static boolean jvmDirectSig(Closure cl) {
    int values = 0;
    for (Binder a : cl.args()) {
      if (isVoidFormal(a)) {
        continue;
      }
      if (a.reps() == null || a.reps().size() != 1 || !isAdmittedLane(a.reps().get(0))) {
        return false;
      }
      values++;
    }
    if (values > MAX_JVM_DIRECT_FORMALS) {
      return false;
    }
    Rep r = resultRep(cl);
    if (r != null && (r.isVoid() || isAdmittedLane(r))) {
      return true;
    }
    // W278-s2c: a 2-3 word-lane strict product result rides the carrier
    // convention (see {@link #multiResultLanes}); all other multi-lane
    // shapes stay refused here.
    return isMultiLanes(multiResultLanes(cl));
  }

  /**
   * Whether an expression is constructor-rooted (evaluates to a value, so
   * casing on it forces nothing). Only consulted for reference results.
   */
  private static boolean rootConE(Expr e) {
    if (e instanceof ConE) {
      return true;
    }
    if (e instanceof TickE t) {
      return rootConE(t.body());
    }
    if (e instanceof LetE l) {
      return !l.rec() && rootConE(l.body());
    }
    return false;
  }

  /**
   * W34B: whether a let binding is a speculative-thunk-shaped right-hand
   * side: a zero-argument {@code updatable} closure in a non-recursive
   * group that is not a lambda-lifted worker (those are separate nodes,
   * walked on their own). Such bodies evaluate inline in the owner's
   * worker, so their call edges belong to the owner (a self-edge through
   * a right-subtree thunk is what makes a structural fold recursive).
   */
  private static boolean isInlineThunkBody(LetE l, Bind b, Closure tc, String owner,
      Map<String, String> alias) {
    return !l.rec()
        && (tc.args() == null || tc.args().isEmpty())
        && "updatable".equals(tc.update())
        && !alias.containsKey(scopedLocalKey(owner, b.binder().id().key()));
  }

  /**
   * W24b: call edges of one node body. A call through a lambda-lifted
   * local's binding-site name resolves to its worker node via {@code alias}
   * (scoped local key to synthetic worker key). Lifted closure bodies are separate
   * nodes walked on their own, so {@code let} contributes only its own
   * body here, plus W34B inline speculative-thunk bodies (those evaluate
   * in the owner's worker, so their edges belong to the owner).
   * W24e: {@code owner} is the node's top-level owner; resolution uses
   * scopedLocalKey(owner, funKey) so cross-function same-ord locals never
   * collide.
   */
  private static void collectCalls(Expr e, Map<String, Closure> all,
      Map<String, String> alias, String owner, Set<String> out) {
    if (e instanceof App app) {
      String target =
          alias.getOrDefault(scopedLocalKey(owner, app.fun().key()), app.fun().key());
      if (all.containsKey(target)) {
        out.add(target);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure tc && isInlineThunkBody(l, b, tc, owner, alias)) {
          collectCalls(tc.body(), all, alias, owner, out);
        }
      }
      collectCalls(l.body(), all, alias, owner, out);
    } else if (e instanceof CaseE c) {
      collectCalls(c.scrut(), all, alias, owner, out);
      for (Alt a : c.alts()) {
        collectCalls(a.rhs(), all, alias, owner, out);
      }
    } else if (e instanceof ConE) {
      return;
    } else if (e instanceof TickE t) {
      collectCalls(t.body(), all, alias, owner, out);
    }
  }

  /**
   * W24c: call edges on case-scrutinee spines only. A scrutinee that
   * evaluates through a call (including through a nested scrutinee or a
   * strict let body; let right-hand sides contribute no calls, exactly as
   * in {@link #collectCalls}) forces the emitter to place a deopt {@code
   * goto abortLab} before the dispatch. Every label bound after that
   * transfer (arm labels, the default label, the join) is unreachable,
   * and java.lang.classfile replaces such dead blocks with nop/athrow
   * plus Throwable StackMapTable frames, which the Loader allowlist
   * rightly refuses. Calls in arm bodies are unaffected: their dispatch
   * stays live, so a deopt there is a sound cold-path bailout.
   */
  private static void collectScrutineeCalls(Expr e, Map<String, Closure> all,
      Map<String, String> alias, String owner, Set<String> out) {
    if (e instanceof App app) {
      String target =
          alias.getOrDefault(scopedLocalKey(owner, app.fun().key()), app.fun().key());
      if (all.containsKey(target)) {
        out.add(target);
      }
    } else if (e instanceof LetE l) {
      collectScrutineeCalls(l.body(), all, alias, owner, out);
    } else if (e instanceof CaseE c) {
      collectScrutineeCalls(c.scrut(), all, alias, owner, out);
    } else if (e instanceof TickE t) {
      collectScrutineeCalls(t.body(), all, alias, owner, out);
    }
  }

  /**
   * Wave 31 (M4b): replay-unit barrier per node key. A bounce at a
   * higher-order site replays the whole speculation from the entry
   * arguments (the owner, its lifted and fellow workers, and everything
   * they transitively call), so the barrier must cover every member of
   * that unit, not just the node holding the site. Units are the
   * undirected connected components of the static call graph (an abort in
   * the callee replays the caller's prefix and vice versa); the barrier
   * is the OR of {@link #hasHoBarrier} over member bodies, including
   * nested closure bodies. Absent nodes fail closed (barrier assumed).
   * Pure ({@code $pure}) callees are pure by verdict and contribute none.
   */
  static Map<String, Boolean> computeReplayBarriers(Map<String, Closure> all,
      Map<String, Lifted> lifted, Map<String, String> alias) {
    Map<String, String> parent = new LinkedHashMap<>();
    for (String k : all.keySet()) {
      parent.put(k, k);
    }
    for (Map.Entry<String, Closure> e : all.entrySet()) {
      String owner = ownerOf(e.getKey(), lifted);
      Set<String> edges = new HashSet<>();
      collectUnitCalls(e.getValue().body(), all, alias, owner, edges);
      for (String t : edges) {
        union(parent, e.getKey(), t);
      }
    }
    Map<String, Boolean> rootBarrier = new HashMap<>();
    for (Map.Entry<String, Closure> e : all.entrySet()) {
      if (hasHoBarrier(e.getValue().body())) {
        rootBarrier.put(find(parent, e.getKey()), true);
      }
    }
    Map<String, Boolean> out = new LinkedHashMap<>();
    for (String k : all.keySet()) {
      out.put(k, rootBarrier.getOrDefault(find(parent, k), false));
    }
    return out;
  }

  /** Union-find find with path compression over node keys. */
  private static String find(Map<String, String> parent, String k) {
    String p = parent.get(k);
    if (p == null || p.equals(k)) {
      return k;
    }
    String r = find(parent, p);
    parent.put(k, r);
    return r;
  }

  /** Union-find union over node keys (unknown keys attach fail-closed). */
  private static void union(Map<String, String> parent, String a, String b) {
    if (!parent.containsKey(a) || !parent.containsKey(b)) {
      return;
    }
    parent.put(find(parent, a), find(parent, b));
  }

  /**
   * Wave 31 (M4b): static call targets of one body for replay-unit
   * formation: the top-level edges plus every nested closure body
   * (let-bound joins/closures hold calls the top walk skips). Over-
   * approximation only grows components, which stays sound (fail-closed).
   */
  private static void collectUnitCalls(Expr e, Map<String, Closure> all,
      Map<String, String> alias, String owner, Set<String> out) {
    collectCalls(e, all, alias, owner, out);
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          collectUnitCalls(c.body(), all, alias, owner, out);
        }
      }
      collectUnitCalls(l.body(), all, alias, owner, out);
    } else if (e instanceof CaseE c) {
      collectUnitCalls(c.scrut(), all, alias, owner, out);
      for (Alt a : c.alts()) {
        collectUnitCalls(a.rhs(), all, alias, owner, out);
      }
    } else if (e instanceof TickE t) {
      collectUnitCalls(t.body(), all, alias, owner, out);
    }
  }

  /**
   * W24c: refuse workers whose emission would bind labels in dead code. A
   * scrutinee-spine call may only target a fellow admitted worker or a
   * total {@code $pure} leaf (both link with a live call, exactly like
   * the {@link #targetsResolve} discipline); anything else deoptimizes
   * before the dispatch and poisons the class file (see {@link
   * #collectScrutineeCalls}). Runs to a fixpoint: refusing a worker can
   * orphan a scrutinee edge of its own callers, never a live arm edge, so
   * arm-position deopts of the survivors stay sound.
   */
  private static void validateScrutineeDeopt(Map<String, Closure> all,
      Map<String, String> alias, Map<String, Lifted> lifted, Map<String, Boolean> rec,
      Map<String, PureWorkerLowering.Verdict> pureVerdicts, Set<String> pureCalled,
      Map<String, String> layers) {
    boolean changed = true;
    while (changed) {
      changed = false;
      for (Map.Entry<String, Closure> e : all.entrySet()) {
        String m = e.getKey();
        if (!Boolean.TRUE.equals(rec.get(m))) {
          continue;
        }
        Set<String> edges = new HashSet<>();
        collectScrutineeCalls(e.getValue().body(), all, alias, ownerOf(m, lifted), edges);
        for (String t : edges) {
          if (Boolean.TRUE.equals(rec.get(t))) {
            continue;
          }
          PureWorkerLowering.Verdict tv =
              pureVerdicts.getOrDefault(t, PureWorkerLowering.Verdict.NONE);
          if (tv.leaf() && tv.pureSig() && !tv.pureGuarded() && pureCalled.contains(t)) {
            continue;
          }
          rec.put(m, false);
          layers.put(m, "SCRUTINEE_DEOPT:" + t);
          changed = true;
          if (System.getProperty("jvmDirect.debug") != null) {
            System.err.println("W24C scrutinee-deopt refuse=" + m + " via=" + t);
          }
          break;
        }
      }
    }
  }

  /** W24b: one lambda-lift candidate: shape plus binding-site scope. */
  private record Cand(String key, String ownerKey, String localKey, Closure closure,
      Map<String, Rep> scope, boolean noEscape) {}

  /**
   * W24b pass 1: collect lambda-liftable local closures across every
   * top-level body. Gathering records binding-site scopes first (so
   * forward sibling references resolve); resolution then drops
   * unliftable candidates. Nested lets inside collected closures are
   * gathered with the closure's own scope.
   */
  private static Map<String, Lifted> collectLifted(Map<String, Closure> fns) {
    Map<String, Cand> cands = new LinkedHashMap<>();
    int[] n = {0};
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      gather(e.getValue().body(), scopeForTop(e.getValue()), e.getKey(), cands, n);
    }
    // W24e: intra-top-level duplication is ambiguous: two distinct Cands
    // with the exact same (ownerKey, localKey) (e.g. disjoint sibling
    // lets reusing ord 0) would share one scoped alias entry. Refuse both
    // fail-closed (zero misbinding).
    Map<String, List<Cand>> byScoped = new LinkedHashMap<>();
    for (Cand c : cands.values()) {
      byScoped.computeIfAbsent(scopedLocalKey(c.ownerKey(), c.localKey()),
          k -> new ArrayList<>()).add(c);
    }
    Set<String> ambiguous = new HashSet<>();
    for (Map.Entry<String, List<Cand>> e : byScoped.entrySet()) {
      if (e.getValue().size() > 1) {
        ambiguous.add(e.getKey());
        if (System.getProperty("jvmDirect.debug") != null) {
          System.err.println("W24E ambiguous scoped local " + e.getKey()
              + " cands=" + e.getValue().size());
        }
      }
    }
    Set<String> keys = new HashSet<>(fns.keySet());
    keys.addAll(cands.keySet());
    Map<String, Lifted> out = new LinkedHashMap<>();
    for (Cand c : cands.values()) {
      if (ambiguous.contains(scopedLocalKey(c.ownerKey(), c.localKey()))) {
        continue;
      }
      Lifted l = resolveLifted(c, keys);
      if (l != null) {
        out.put(l.key(), l);
      }
    }
    return out;
  }

  /**
   * W24b: analysis scope for one node body: the formal lanes plus, for a
   * lambda-lifted loop/helper, its read-only captured free variables
   * (which call sites pass explicitly, so they are in scope throughout
   * the body exactly like formals).
   */
  private static Map<String, Rep> nodeScope(Scan scan, Map<String, Lifted> lifted, String key,
      Closure cl) {
    Map<String, Rep> scope = scan.scopeFor(cl);
    Lifted l = lifted.get(key);
    if (l != null) {
      for (int i = 0; i < l.freeKeys().size(); i++) {
        scope.put(l.freeKeys().get(i), l.freeReps().get(i));
      }
    }
    return scope;
  }

  private static Map<String, Rep> scopeForTop(Closure cl) {
    Map<String, Rep> scope = new LinkedHashMap<>();
    for (Binder a : cl.args()) {
      if (isVoidFormal(a)) {
        scope.put(a.id().key(), Rep.VOID);
      } else if (a.reps() != null && a.reps().size() == 1 && isAdmittedLane(a.reps().get(0))) {
        scope.put(a.id().key(), a.reps().get(0));
      }
    }
    return scope;
  }

  /**
   * W24b: drop fellow-worker frees from every lifted worker. A free naming
   * a fellow lifted worker is a static worker call, never a captured
   * value: keeping it would force a worker parameter the emitter has no
   * closure object to pass. Thunks and data stay captured (they resolve
   * through the binding-site scope and ride as parameters).
   * W24e: scoped by top owner, so same-ord locals from different
   * top-level functions never alias.
   */
  private static Map<String, Lifted> pruneFellowFrees(Map<String, Lifted> lifted) {
    Set<String> fellowScoped = new HashSet<>();
    for (Lifted l : lifted.values()) {
      fellowScoped.add(scopedLocalKey(l.ownerKey(), l.localKey()));
    }
    Map<String, Lifted> out = new LinkedHashMap<>();
    for (Lifted l : lifted.values()) {
      List<String> keys = new ArrayList<>();
      List<Rep> reps = new ArrayList<>();
      for (int i = 0; i < l.freeKeys().size(); i++) {
        if (fellowScoped.contains(scopedLocalKey(l.ownerKey(), l.freeKeys().get(i)))) {
          continue;
        }
        keys.add(l.freeKeys().get(i));
        reps.add(l.freeReps().get(i));
      }
      out.put(l.key(), new Lifted(l.key(), l.ownerKey(), l.localKey(),
          List.copyOf(keys), List.copyOf(reps), l.closure(), l.selfRec()));
    }
    return out;
  }

  /**
   * W24e: transitive data-free closure. A worker calling a fellow worker
   * must carry the callee's data frees (the call site passes them
   * through): fellow function keys stay static calls, but every data
   * free of every (transitively) called fellow joins the caller's
   * parameters. Pure joins participate (loop exits like {@code $j} must
   * close into their callers); callees that fail the preliminary purity
   * pass contribute nothing (their call sites deoptimize instead, so
   * impure error/IO joins never pollute caller free sets). Workers
   * exceeding the free cap drop out fail-closed. All aliasing is scoped
   * by top owner (see {@link #scopedLocalKey}).
   */
  private static Map<String, Lifted> closeTransitiveFrees(Map<String, Lifted> lifted,
      Map<String, Boolean> prelimPure) {
    Map<String, String> alias = new LinkedHashMap<>();
    for (Lifted l : lifted.values()) {
      alias.put(scopedLocalKey(l.ownerKey(), l.localKey()), l.key());
    }
    // W24d: fellow callees per worker plus, for each caller->callee
    // edge, the names bound on every path to the call (intersection
    // over the caller's call sites). A callee data free bound at every
    // use site loads from the worker's own frame, so it must not join
    // the entry parameters (entry bridges could never supply it).
    // Likewise a callee free that is already a non-void formal of the
    // caller rides that formal's local: duplicating it as a free would
    // demand a same-named variable at every entry bridge.
    Map<String, Set<String>> callees = new LinkedHashMap<>();
    Map<String, Map<String, Set<String>>> edgeBound = new LinkedHashMap<>();
    Map<String, Set<String>> formalKeys = new LinkedHashMap<>();
    for (Lifted l : lifted.values()) {
      Set<String> cs = new LinkedHashSet<>();
      Map<String, Set<String>> bounds = new LinkedHashMap<>();
      collectFellowCalls(l.closure().body(), alias, l.ownerKey(), lifted.keySet(), Set.of(), cs,
          bounds);
      callees.put(l.key(), cs);
      edgeBound.put(l.key(), bounds);
      Set<String> fk = new LinkedHashSet<>();
      for (var a : l.closure().args()) {
        if (a.reps() != null && a.reps().size() == 1 && !a.reps().get(0).isVoid()) {
          fk.add(a.id().key());
        }
      }
      formalKeys.put(l.key(), fk);
    }
    Map<String, LinkedHashMap<String, Rep>> tf = new LinkedHashMap<>();
    for (Lifted l : lifted.values()) {
      LinkedHashMap<String, Rep> m = new LinkedHashMap<>();
      for (int i = 0; i < l.freeKeys().size(); i++) {
        m.put(l.freeKeys().get(i), l.freeReps().get(i));
      }
      tf.put(l.key(), m);
    }
    boolean changed = true;
    while (changed) {
      changed = false;
      for (Lifted l : lifted.values()) {
        LinkedHashMap<String, Rep> m = tf.get(l.key());
        for (String c : callees.getOrDefault(l.key(), Set.of())) {
          // W24e: impure callees contribute nothing (deopt edge); pure
          // joins and helpers close transitively.
          if (!Boolean.TRUE.equals(prelimPure.get(c))) {
            continue;
          }
          LinkedHashMap<String, Rep> cm = tf.get(c);
          if (cm == null) {
            continue;
          }
          for (Map.Entry<String, Rep> e : cm.entrySet()) {
            if (e.getKey().equals(l.localKey()) || e.getKey().equals(l.key())) {
              continue;
            }
            // W24e: scoped fellow-function check (same top owner only).
            if (alias.containsKey(scopedLocalKey(l.ownerKey(), e.getKey()))) {
              continue;
            }
            // W24d: bound at every use site, so the internal call loads
            // it from the worker's own frame: not an entry parameter.
            // Likewise a caller formal: the internal call loads the
            // formal's local, so no duplicate free is needed.
            Set<String> atSites = edgeBound.getOrDefault(l.key(), Map.of())
                .getOrDefault(c, Set.of());
            if (atSites.contains(e.getKey())) {
              continue;
            }
            if (formalKeys.getOrDefault(l.key(), Set.of()).contains(e.getKey())) {
              continue;
            }
            if (!m.containsKey(e.getKey())) {
              m.put(e.getKey(), e.getValue());
              changed = true;
            }
          }
        }
      }
    }
    Map<String, Lifted> out = new LinkedHashMap<>();
    for (Lifted l : lifted.values()) {
      LinkedHashMap<String, Rep> m = tf.get(l.key());
      // W24d: cap the merged pass-through set fail-closed. The merge
      // invariant is load-bearing: every caller's set covers every
      // fellow callee's set, so worker-to-worker calls always find
      // their arguments (the emitter throws loudly otherwise, refusing
      // the owner). Truncating instead would break fellow calls, and
      // the bytearray $j/$wgo dispatch tangle measures transitively-
      // closed sets up to 19 names; 24 leading params stay far below
      // the JVM 255-slot method limit.
      if (m.size() > 24) {
        continue;
      }
      out.put(l.key(), new Lifted(l.key(), l.ownerKey(), l.localKey(),
          List.copyOf(new ArrayList<>(m.keySet())),
          List.copyOf(new ArrayList<>(m.values())), l.closure(), l.selfRec()));
    }
    return out;
  }

  /**
   * W24d: fellow-worker calls plus, per callee, the names bound on every
   * path to the call (intersection over the call sites, starting from
   * {@code bound}). Let/case binders extend the bound set through the
   * body, scrutinee, and alternative RHSs; nested closures capture the
   * enclosing bound names, so the walk descends with the accumulated set.
   */
  private static void collectFellowCalls(Expr e, Map<String, String> alias,
      String owner, Set<String> liftedKeys, Set<String> bound, Set<String> out,
      Map<String, Set<String>> edgeBound) {
    if (e instanceof App app) {
      String key =
          alias.getOrDefault(scopedLocalKey(owner, app.fun().key()), app.fun().key());
      if (liftedKeys.contains(key)) {
        out.add(key);
        if (edgeBound.containsKey(key)) {
          edgeBound.get(key).retainAll(bound);
        } else {
          edgeBound.put(key, new LinkedHashSet<>(bound));
        }
      }
      return;
    }
    if (e instanceof LetE l) {
      Set<String> inner = new LinkedHashSet<>(bound);
      for (var b : l.binds()) {
        inner.add(b.binder().id().key());
      }
      for (var b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          String bKey =
              alias.getOrDefault(scopedLocalKey(owner, b.binder().id().key()),
                  b.binder().id().key());
          if (liftedKeys.contains(bKey)) {
            continue;
          }
          Set<String> cBound = new LinkedHashSet<>(inner);
          for (var a : c.args()) {
            cBound.add(a.id().key());
          }
          collectFellowCalls(c.body(), alias, owner, liftedKeys, cBound, out, edgeBound);
        }
      }
      collectFellowCalls(l.body(), alias, owner, liftedKeys, inner, out, edgeBound);
      return;
    }
    if (e instanceof CaseE c) {
      collectFellowCalls(c.scrut(), alias, owner, liftedKeys, bound, out, edgeBound);
      Set<String> arm = new LinkedHashSet<>(bound);
      if (c.binder() != null && c.binder().id() != null) {
        arm.add(c.binder().id().key());
      }
      for (Alt a : c.alts()) {
        Set<String> alt = new LinkedHashSet<>(arm);
        if (a.binders() != null) {
          for (var b : a.binders()) {
            alt.add(b.id().key());
          }
        }
        collectFellowCalls(a.rhs(), alias, owner, liftedKeys, alt, out, edgeBound);
      }
      return;
    }
    if (e instanceof TickE t) {
      collectFellowCalls(t.body(), alias, owner, liftedKeys, bound, out, edgeBound);
    }
  }

  private static void gather(Expr e, Map<String, Rep> scope, String owner,
      Map<String, Cand> cands, int[] n) {
    if (e instanceof LetE l) {
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      List<Cand> fresh = new ArrayList<>();
      // First pass: every bound name is visible to nested closures. Thunks
      // (zero-arg closures) and local functions contribute their declared
      // rep exactly like constructor bindings; closure bodies resolve fellow
      // references through the node/alias maps, so over-approximating the
      // static scope here stays fail-closed (unresolvable names still
      // refuse in resolveLifted, and call sites refuse unmaterialized
      // locals).
      for (var b : l.binds()) {
        if (!isVoidFormal(b.binder()) && b.binder().reps() != null
            && b.binder().reps().size() == 1 && isAdmittedLane(b.binder().reps().get(0))) {
          inner.put(b.binder().id().key(), b.binder().reps().get(0));
        }
      }
      for (var b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Cand cand = new Cand(owner + "#lift" + (n[0]++), owner,
              b.binder().id().key(), c, new LinkedHashMap<>(inner), l.noEscape());
          cands.put(cand.key(), cand);
          fresh.add(cand);
        }
      }
      for (Cand c : fresh) {
        Map<String, Rep> cscope = new LinkedHashMap<>(inner);
        for (Binder a : c.closure().args()) {
          if (isVoidFormal(a)) {
            cscope.put(a.id().key(), Rep.VOID);
          } else if (a.reps() != null && a.reps().size() == 1
              && isAdmittedLane(a.reps().get(0))) {
            cscope.put(a.id().key(), a.reps().get(0));
          }
        }
        gather(c.closure().body(), cscope, owner, cands, n);
      }
      gather(l.body(), inner, owner, cands, n);
    } else if (e instanceof CaseE c) {
      gather(c.scrut(), scope, owner, cands, n);
      for (Alt a : c.alts()) {
        Map<String, Rep> inner = new LinkedHashMap<>(scope);
        // The case binder names the WHNF scrutinee on every arm path
        // (prim-case values flow through it); a nested loop capturing
        // it receives it as a read-only free variable.
        if (c.binder() != null && !isVoidFormal(c.binder())
            && c.binder().reps() != null && c.binder().reps().size() == 1
            && isAdmittedLane(c.binder().reps().get(0))) {
          inner.put(c.binder().id().key(), c.binder().reps().get(0));
        }
        if (a.binders() != null) {
          for (Binder b : a.binders()) {
            if (!isVoidFormal(b) && b.reps() != null && b.reps().size() == 1
                && isAdmittedLane(b.reps().get(0))) {
              inner.put(b.id().key(), b.reps().get(0));
            }
          }
        }
        gather(a.rhs(), inner, owner, cands, n);
      }
    } else if (e instanceof TickE t) {
      gather(t.body(), scope, owner, cands, n);
    }
  }

  /**
   * W24b: resolve one candidate: drop thunks (zero-arg closures carry
   * update/memoization semantics no worker may duplicate), demand
   * admitted value lanes on formals (at most {@link #MAX_JVM_DIRECT_FORMALS}) and on every
   * read-only captured free variable (at most 6; the state token erases),
   * and skip fellow-node references (calls, not captures). Unbound free
   * variables refuse the candidate (fail-closed).
   */
  private static void liftDbg(Cand c, String msg) {
    if (System.getProperty("jvmDirect.debug") != null) {
      System.err.println("W24LIFT owner=" + c.ownerKey() + " local=" + c.localKey()
          + " cand=" + c.key() + " " + msg);
    }
  }

  private static Lifted resolveLifted(Cand c, Set<String> keys) {
    Closure cl = c.closure();
    if (cl.args().isEmpty() && !("jumped-to".equals(cl.update()) && c.noEscape())) {
      liftDbg(c, "refuse zero-arg (thunk)");
      return null;
    }
    int values = 0;
    for (Binder a : cl.args()) {
      if (isVoidFormal(a)) {
        continue;
      }
      if (a.reps() == null || a.reps().size() != 1 || !isAdmittedLane(a.reps().get(0))) {
        liftDbg(c, "refuse formal " + a.id().key() + " reps=" + a.reps());
        return null;
      }
      values++;
    }
    if (values > MAX_JVM_DIRECT_FORMALS) {
      liftDbg(c, "refuse >" + MAX_JVM_DIRECT_FORMALS + " value formals");
      return null;
    }
    Rep r = resultRep(cl);
    if (r == null || (!r.isVoid() && !isAdmittedLane(r))) {
      liftDbg(c, "refuse result " + r + " typeReps=" + cl.typeReps());
      return null;
    }
    List<String> freeKeys = new ArrayList<>();
    List<Rep> freeReps = new ArrayList<>();
    boolean selfRec = false;
    if (cl.free() == null || cl.free().isEmpty()) {
      liftDbg(c, "note empty free list");
    }
    for (Ident f : cl.free()) {
      if (f.key().equals(c.localKey()) || f.key().equals(c.key())) {
        selfRec = true;
        continue;
      }
      if (keys.contains(f.key())) {
        continue;
      }
      Rep rep = c.scope().get(f.key());
      if (rep == null) {
        liftDbg(c, "refuse unbound free " + f.key());
        return null;
      }
      if (rep.isVoid()) {
        continue;
      }
      if (!isAdmittedLane(rep)) {
        liftDbg(c, "refuse free " + f.key() + " rep=" + rep);
        return null;
      }
      freeKeys.add(f.key());
      freeReps.add(rep);
    }
    // W24d/W29G: join-shaped candidates (void-only formals or let-no-escape
    // join points such as bignum-arith-show's $j2/$j3) may close over more
    // context; their workers are outlined blocks like the eager join machine
    // emits (transitive merge stays capped at 24 slots in closeTransitiveFrees).
    // The cap stays tight for heap-allocated value-carrying functions.
    boolean joinShaped = values == 0 || c.noEscape();
    if (freeKeys.size() > (joinShaped ? 16 : 6)) {
      liftDbg(c, "refuse >" + (joinShaped ? 16 : 6) + " frees");
      return null;
    }
    liftDbg(c, "LIFTED selfRec=" + selfRec + " frees=" + freeKeys);
    return new Lifted(c.key(), c.ownerKey(), c.localKey(), List.copyOf(freeKeys),
        List.copyOf(freeReps), cl, selfRec);
  }

  /** W24: shape category of an admitted scalar primop (mirrors $pure). */
  private enum SOp {
    BINARY, CMP, SHIFT, CONV, NEGNOT, DIV, BITOP,
    /**
     * W28E: unsigned comparison (two same-lane word args, one {@code INT}
     * 1/0 result). Emitted via {@code Long.compareUnsigned} instead of
     * {@code lcmp}; branches identically afterwards.
     */
    UCMP
  }

  /** W24: admission shape of one admitted scalar primop. */
  private record SDef(SOp cat, Rep.Kind in0, Rep.Kind in1, Rep.Kind out) {}

  private static SDef def(SOp cat, Rep.Kind in0, Rep.Kind in1, Rep.Kind out) {
    return new SDef(cat, in0, in1, out);
  }

  /**
   * Wave 43 slice 26: word value of a scalar-identity literal operand,
   * or null. Only the {@code number} kind (signed int family,
   * unsigned word family) and the {@code char} kind are probed, with
   * the same type coverage as {@link #litWord}; {@code float}/{@code
   * double} and unparseable values answer null and keep the reference
   * emission path (fail closed, never a bogus fold).
   */
  static Long identityWordOrNull(Lit l) {
    if (l == null) {
      return null;
    }
    if ("char".equals(l.kind())) {
      try {
        return Long.parseLong(l.value());
      } catch (NumberFormatException e) {
        return null;
      }
    }
    if (!"number".equals(l.kind())) {
      return null;
    }
    try {
      if ("int".equals(l.type()) || "int8".equals(l.type()) || "int16".equals(l.type())
          || "int32".equals(l.type()) || "int64".equals(l.type())) {
        return Long.parseLong(l.value());
      }
      if ("word".equals(l.type()) || "word8".equals(l.type()) || "word16".equals(l.type())
          || "word32".equals(l.type()) || "word64".equals(l.type())) {
        return Long.parseUnsignedLong(l.value());
      }
    } catch (NumberFormatException e) {
      return null;
    }
    return null;
  }

  /** Wave 43 slice 26: identity-word probe over an argument. */
  static Long identityArgWordOrNull(Arg a) {
    if (!(a instanceof LitArg la)) {
      return null;
    }
    return identityWordOrNull(la.lit());
  }

  /**
   * Wave 43 slice 26: the surviving operand of a scalar-identity
   * BINARY site, or null when the site keeps the reference two-operand
   * emission. The name sets mirror the BINARY emission switch exactly
   * (deliberately no {@code or64#}: the switch refuses it, and this
   * helper must never turn that refusal into a success). The
   * identities hold mod 2^64 on the shared JVM-long carrier of all
   * four lanes. Deliberately no {@code +#} fold and no zero fold (see
   * the PureWorkerLowering twin); {@code 0 - x} is negation and is
   * never folded; DIV sites are untouched.
   */
  static Arg binaryIdentitySurvivor(String name, java.util.List<Arg> args) {
    if (args == null || args.size() != 2) {
      return null;
    }
    Long lhs = identityArgWordOrNull(args.get(0));
    Long rhs = identityArgWordOrNull(args.get(1));
    switch (name) {
      case "-#", "subInt64#", "minusWord#", "subWord64#" -> {
        if (rhs != null && rhs == 0L) {
          return args.get(0);
        }
        return null;
      }
      case "*#", "timesInt64#", "timesWord#", "timesWord64#" -> {
        if (lhs != null && lhs == 1L) {
          return args.get(1);
        }
        if (rhs != null && rhs == 1L) {
          return args.get(0);
        }
        return null;
      }
      case "andI#", "and#", "and64#" -> {
        if (lhs != null && lhs == -1L) {
          return args.get(1);
        }
        if (rhs != null && rhs == -1L) {
          return args.get(0);
        }
        return null;
      }
      case "orI#", "or#" -> {
        if (lhs != null && lhs == 0L) {
          return args.get(1);
        }
        if (rhs != null && rhs == 0L) {
          return args.get(0);
        }
        return null;
      }
      case "xorI#", "xor#", "xor64#" -> {
        if (lhs != null && lhs == 0L) {
          return args.get(1);
        }
        if (rhs != null && rhs == 0L) {
          return args.get(0);
        }
        return null;
      }
      default -> {
        return null;
      }
    }
  }

  /**
   * Wave 43 slice 26: whether a SHIFT site is an admitted shift name
   * shifting by the literal count {@code 0} (the identity on every
   * lane: the JVM masks the distance and {@code 0 & 63 == 0}). Any
   * other name, a malformed arity, or a non-zero/non-literal count
   * answers false and keeps the reference path including the default
   * refusal arm.
   */
  static boolean isAdmittedShiftByZero(String name, java.util.List<Arg> args) {
    switch (name) {
      case "uncheckedIShiftL#", "uncheckedShiftL#",
          "uncheckedIShiftRA#",
          "uncheckedIShiftRL#", "uncheckedShiftRL#" -> {
        if (args == null || args.size() != 2) {
          return false;
        }
        Long count = identityArgWordOrNull(args.get(1));
        return count != null && count == 0L;
      }
      default -> {
        return false;
      }
    }
  }

  /**
   * W24: every total scalar primop admitted in {@code $jvmDirect} workers
   * (INT/WORD lanes only; names and lane shapes mirror {@code Primops}
   * exactly). Guarded division ({@code DIV}) checks the divisor nonzero
   * and bails out to the shared abort block; every other entry is total.
   * 64-bit, narrow, FMA, FP, and multi-result primops stay refused
   * (fail-closed follow-up).
   */
  static final Map<String, SDef> SCALAR_OPS = Map.ofEntries(
      Map.entry("+#", def(SOp.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("-#", def(SOp.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("*#", def(SOp.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("==#", def(SOp.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("/=#", def(SOp.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("<#", def(SOp.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("<=#", def(SOp.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry(">#", def(SOp.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry(">=#", def(SOp.CMP, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("uncheckedIShiftL#", def(SOp.SHIFT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("uncheckedIShiftRA#", def(SOp.SHIFT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("uncheckedIShiftRL#", def(SOp.SHIFT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("andI#", def(SOp.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("orI#", def(SOp.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("xorI#", def(SOp.BINARY, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("notI#", def(SOp.NEGNOT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("and#", def(SOp.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("or#", def(SOp.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("xor#", def(SOp.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("not#", def(SOp.NEGNOT, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("uncheckedShiftL#", def(SOp.SHIFT, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("uncheckedShiftRL#", def(SOp.SHIFT, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("quotInt#", def(SOp.DIV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("remInt#", def(SOp.DIV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      Map.entry("quotWord#", def(SOp.DIV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("remWord#", def(SOp.DIV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("int2Word#", def(SOp.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("word2Int#", def(SOp.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("chr#", def(SOp.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("ord#", def(SOp.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("popCnt#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("popCnt8#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("popCnt16#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("popCnt32#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("clz#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("clz8#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("clz16#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("clz32#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("ctz#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("ctz8#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("ctz16#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("ctz32#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("byteSwap#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("byteSwap16#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("byteSwap32#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("bitReverse#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("bitReverse8#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("bitReverse16#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("bitReverse32#", new SDef(SOp.BITOP, Rep.Kind.WORD, Rep.Kind.INT, Rep.Kind.WORD)),
      // W24b: negation (nqueens $ssafe diagonal guard).
      Map.entry("negateInt#", def(SOp.NEGNOT, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT)),
      // W24b: 64-bit lanes (tail-sum:int64). All ride the JVM long, so
      // arithmetic is bitwise-identical to the 32-bit entries above.
      Map.entry("plusInt64#", def(SOp.BINARY, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT64)),
      Map.entry("and64#", def(SOp.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("xor64#", def(SOp.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("gtInt64#", def(SOp.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      // W28E: Char#/Word# equality is sign-insensitive, so CMP (lcmp) is
      // exact; ordering on Char#/Word#/Word64# is unsigned (GHC StgToCmm
      // order), so UCMP (Long.compareUnsigned). Int64# ordering is signed.
      Map.entry("eqChar#", def(SOp.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("neChar#", def(SOp.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("ltChar#", def(SOp.UCMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("leChar#", def(SOp.UCMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("gtChar#", def(SOp.UCMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("geChar#", def(SOp.UCMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("eqWord#", def(SOp.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("neWord#", def(SOp.CMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("ltWord#", def(SOp.UCMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("leWord#", def(SOp.UCMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("gtWord#", def(SOp.UCMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("geWord#", def(SOp.UCMP, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.INT)),
      Map.entry("plusWord#", def(SOp.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("minusWord#", def(SOp.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("timesWord#", def(SOp.BINARY, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD)),
      Map.entry("eqInt64#", def(SOp.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("neInt64#", def(SOp.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("ltInt64#", def(SOp.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("leInt64#", def(SOp.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("geInt64#", def(SOp.CMP, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("subInt64#", def(SOp.BINARY, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT64)),
      Map.entry("timesInt64#", def(SOp.BINARY, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT64)),
      Map.entry("plusWord64#", def(SOp.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("subWord64#", def(SOp.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("timesWord64#", def(SOp.BINARY, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD64)),
      Map.entry("eqWord64#", def(SOp.CMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("neWord64#", def(SOp.CMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("ltWord64#", def(SOp.UCMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("leWord64#", def(SOp.UCMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("gtWord64#", def(SOp.UCMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("geWord64#", def(SOp.UCMP, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT)),
      Map.entry("int64ToInt#", def(SOp.CONV, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.INT)),
      Map.entry("intToInt64#", def(SOp.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT64)),
      Map.entry("int64ToWord64#", def(SOp.CONV, Rep.Kind.INT64, Rep.Kind.INT64, Rep.Kind.WORD64)),
      Map.entry("word64ToInt64#", def(SOp.CONV, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.INT64)),
      // W24b: sub-word canonicalization (bytearray-compare-copy checksum).
      // Producers mask to width; conversions re-establish the canonical
      // masked form exactly like the eager narrowValue paths.
      Map.entry("word8ToWord#", def(SOp.CONV, Rep.Kind.WORD8, Rep.Kind.WORD8, Rep.Kind.WORD)),
      Map.entry("wordToWord8#", def(SOp.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD8)),
      // W29V: remaining sub-word conversions (narrow edge lanes). Sign
      // extension / masking mirrors the eager narrowValue paths.
      Map.entry("int8ToInt#", def(SOp.CONV, Rep.Kind.INT8, Rep.Kind.INT8, Rep.Kind.INT)),
      Map.entry("intToInt8#", def(SOp.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT8)),
      Map.entry("int16ToInt#", def(SOp.CONV, Rep.Kind.INT16, Rep.Kind.INT16, Rep.Kind.INT)),
      Map.entry("intToInt16#", def(SOp.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT16)),
      Map.entry("word16ToWord#", def(SOp.CONV, Rep.Kind.WORD16, Rep.Kind.WORD16, Rep.Kind.WORD)),
      Map.entry("wordToWord16#", def(SOp.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD16)),
      Map.entry("int32ToInt#", def(SOp.CONV, Rep.Kind.INT32, Rep.Kind.INT32, Rep.Kind.INT)),
      Map.entry("intToInt32#", def(SOp.CONV, Rep.Kind.INT, Rep.Kind.INT, Rep.Kind.INT32)),
      Map.entry("word32ToWord#", def(SOp.CONV, Rep.Kind.WORD32, Rep.Kind.WORD32, Rep.Kind.WORD)),
      Map.entry("wordToWord32#", def(SOp.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD32)),
      Map.entry("word64ToWord#", def(SOp.CONV, Rep.Kind.WORD64, Rep.Kind.WORD64, Rep.Kind.WORD)),
      Map.entry("wordToWord64#", def(SOp.CONV, Rep.Kind.WORD, Rep.Kind.WORD, Rep.Kind.WORD64)));

  /** W24: unsigned guarded-division primops (emitted via divideUnsigned). */
  static final Set<String> DIV_UNSIGNED = Set.of("quotWord#", "remWord#");

  /** W24: read-only array primop arities: name to (argCount, resultKind). */
  static final Map<String, Rep> ARRAY_READ_RESULT = Map.ofEntries(
      Map.entry("sizeofByteArray#", Rep.INT),
      Map.entry("sizeofArray#", Rep.INT),
      Map.entry("sizeofSmallArray#", Rep.INT),
      Map.entry("indexIntArray#", Rep.INT),
      Map.entry("indexWordArray#", Rep.WORD),
      Map.entry("indexInt8Array#", Rep.INT8),
      Map.entry("indexWord8Array#", Rep.WORD8),
      Map.entry("indexInt16Array#", Rep.INT16),
      Map.entry("indexWord16Array#", Rep.WORD16),
      Map.entry("indexInt32Array#", Rep.INT32),
      Map.entry("indexWord32Array#", Rep.WORD32),
      Map.entry("indexInt64Array#", Rep.INT64),
      Map.entry("indexWord64Array#", Rep.WORD64),
      Map.entry("indexArray#", Rep.LIFTED),
      Map.entry("indexSmallArray#", Rep.LIFTED));

  /**
   * W24b: admission shape of one state-threaded primop. Argument lanes
   * mirror {@code Primops} exactly, with {@code VOID} for the erased
   * state token; results list the non-state components in order (empty
   * for a pure sequencing effect). Only non-suspending
   * {@code ByteArray#}/{@code MutableByteArray#} scalar read/write,
   * length, freeze, compare, and copy primops are admitted: allocation
   * slow paths, freezes, and copies never park, and every out-of-range
   * index raises through the same bounds path the emitter pre-checks
   * (abort-then-eager-raise, so observable behavior is identical).
   */
  private record StateDef(List<Rep> args, List<Rep> results) {}

  private static StateDef sdef(List<Rep> args, List<Rep> results) {
    return new StateDef(List.copyOf(args), List.copyOf(results));
  }

  static final Map<String, StateDef> STATE_OPS = Map.ofEntries(
      Map.entry("newByteArray#",
          sdef(List.of(Rep.INT, Rep.VOID), List.of(Rep.UNLIFTED))),
      Map.entry("unsafeFreezeByteArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.UNLIFTED))),
      Map.entry("writeWord8Array#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.WORD8, Rep.VOID), List.of())),
      Map.entry("writeInt8Array#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT8, Rep.VOID), List.of())),
      // W34D: 8-byte Int# element load/store (sieve array fast path).
      // The idx lane is an element index (byteOffset = idx * 8); the
      // emitter pre-checks overflow and byte bounds before calling
      // ByteArrayOps.indexInt/writeInt.
      Map.entry("readIntArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.INT))),
      Map.entry("writeIntArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of())),
      // W29Z-P3-T1: MutVar state ops (mirror MutVarFamily lane shapes
      // exactly: the cell lane is the unlifted MutVar reference, the value
      // lane is the lifted reference, the erased state token is last, and
      // results list only the non-state components). readMutVar# answers
      // one lifted reference; writeMutVar# answers none;
      // atomicSwapMutVar# answers the previous reference. 2-result MutVar
      // ops (casMutVar#, atomicModifyMutVar2#, atomicModifyMutVar_#) stay
      // refused: no 2-result pair path exists (fail-closed, as before).
      Map.entry("readMutVar#",
          sdef(List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.LIFTED))),
      Map.entry("writeMutVar#",
          sdef(List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of())),
      Map.entry("atomicSwapMutVar#",
          sdef(List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.LIFTED))),
      // W29V: sequentially consistent ByteArray atomics (mirror
      // ByteArrayAtomicFamily/NarrowByteArrayCasFamily lane shapes
      // exactly). The idx lane is an element index carried as a long;
      // the erased state token is last; results list the non-state
      // component only. fetchNandIntArray# is deliberately absent: the
      // eager Spec emitter refuses it (NandFamily handler-owned, D5),
      // so there is no exact eager target to mirror.
      Map.entry("atomicReadIntArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.INT))),
      Map.entry("atomicWriteIntArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of())),
      Map.entry("casIntArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.INT, Rep.VOID),
              List.of(Rep.INT))),
      Map.entry("casInt32Array#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT32, Rep.INT32, Rep.VOID),
              List.of(Rep.INT32))),
      Map.entry("casInt64Array#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT64, Rep.INT64, Rep.VOID),
              List.of(Rep.INT64))),
      Map.entry("casInt8Array#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT8, Rep.INT8, Rep.VOID),
              List.of(Rep.INT8))),
      Map.entry("casInt16Array#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT16, Rep.INT16, Rep.VOID),
              List.of(Rep.INT16))),
      Map.entry("fetchAddIntArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
              List.of(Rep.INT))),
      Map.entry("fetchSubIntArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
              List.of(Rep.INT))),
      Map.entry("fetchAndIntArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
              List.of(Rep.INT))),
      Map.entry("fetchOrIntArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
              List.of(Rep.INT))),
      Map.entry("fetchXorIntArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
              List.of(Rep.INT))),
      Map.entry("compareByteArrays#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT),
              List.of(Rep.INT))),
      Map.entry("copyByteArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
              List.of())),
      Map.entry("copyMutableByteArray#",
          sdef(List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
              List.of())),
      Map.entry("sizeofMutableByteArray#",
          sdef(List.of(Rep.UNLIFTED), List.of(Rep.INT))),
      // W28G: state-threaded Addr# byte load/store (bytestring-builder
      // checksum/LE-reader loops). Shapes mirror the eager families
      // exactly: the reference lane is the Addr object, the word lane
      // the byte offset (and stored value), the erased state token last.
      Map.entry("readWord8OffAddr#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.WORD8))),
      Map.entry("writeWord8OffAddr#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.WORD8, Rep.VOID), List.of())),
      // W34X: multi-byte Word8As Addr# load/store (bytestring-builder
      // encodeRecord LE words). Shapes mirror the eager OffAddr16/
      // OffAddr32Byte/OffAddr64 families exactly: the reference lane is
      // the Addr object, the int lane the raw byte offset (no element
      // scaling: unaligned-tolerant), the value lane the narrow/wide
      // lane for stores, the erased state token last. Reads answer one
      // lane; writes answer none. No bounds pre-check here: the RTS
      // entry points own the exact eager bounds/refusal behavior
      // (checked token addition, FFM span faults, pure/static refusals
      // raise in the helper, never in the worker).
      Map.entry("readWord8OffAddrAsInt16#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.INT16))),
      Map.entry("readWord8OffAddrAsWord16#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.WORD16))),
      Map.entry("writeWord8OffAddrAsInt16#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.INT16, Rep.VOID), List.of())),
      Map.entry("writeWord8OffAddrAsWord16#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.WORD16, Rep.VOID), List.of())),
      Map.entry("readWord8OffAddrAsInt32#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.INT32))),
      Map.entry("readWord8OffAddrAsWord32#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.WORD32))),
      Map.entry("writeWord8OffAddrAsInt32#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.INT32, Rep.VOID), List.of())),
      Map.entry("writeWord8OffAddrAsWord32#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.WORD32, Rep.VOID), List.of())),
      Map.entry("readWord8OffAddrAsInt64#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.INT64))),
      Map.entry("readWord8OffAddrAsWord64#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.WORD64))),
      Map.entry("writeWord8OffAddrAsInt64#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.INT64, Rep.VOID), List.of())),
      Map.entry("writeWord8OffAddrAsWord64#",
          sdef(List.of(Rep.ADDR, Rep.INT, Rep.WORD64, Rep.VOID), List.of())));

  /**
   * W24b: whether an op name is a state-threaded primop (sequenced via a
   * {@code multi} case; the token itself is erased).
   */
  static boolean isStateOp(String name) {
    return STATE_OPS.containsKey(name);
  }

  /**
   * W28G: admission shape of one pure {@code Addr#} primop: two lane
   * operands and one lane result (kinds mirror {@code Primops}
   * exactly). All are total on admitted lanes or refuse inside the RTS
   * entry point exactly like the eager path (pure/static profile
   * refusals, cross-profile minus, FFM span faults), so the emitter
   * routes them through the same helpers with no extra pre-check.
   */
  private record ADef(Rep.Kind in0, Rep.Kind in1, Rep.Kind out) {}

  private static ADef adef(Rep.Kind in0, Rep.Kind in1, Rep.Kind out) {
    return new ADef(in0, in1, out);
  }

  /** W28G: pure {@code Addr#} primops admitted in {@code $jvmDirect}. */
  static final Map<String, ADef> ADDR_PURE_OPS = Map.ofEntries(
      Map.entry("plusAddr#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.ADDR)),
      Map.entry("minusAddr#",
          adef(Rep.Kind.ADDR, Rep.Kind.ADDR, Rep.Kind.INT)),
      Map.entry("eqAddr#",
          adef(Rep.Kind.ADDR, Rep.Kind.ADDR, Rep.Kind.INT)),
      Map.entry("indexWord8OffAddr#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.WORD8)),
      Map.entry("indexInt8OffAddr#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.INT8)),
      Map.entry("indexCharOffAddr#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.WORD)),
      Map.entry("indexWord8OffAddrAsChar#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.WORD)),
      // W34X: pure multi-byte Word8As Addr# indexing (bytestring-builder
      // little-endian readers over pinned buffers). Same unaligned
      // byte-offset contract as the state-threaded reads above; effect
      // difference is sequencing-only (F-P1), so the emitter issues the
      // same load with no extra keep-alive.
      Map.entry("indexWord8OffAddrAsInt16#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.INT16)),
      Map.entry("indexWord8OffAddrAsWord16#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.WORD16)),
      Map.entry("indexWord8OffAddrAsInt32#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.INT32)),
      Map.entry("indexWord8OffAddrAsWord32#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.WORD32)),
      Map.entry("indexWord8OffAddrAsInt64#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.INT64)),
      Map.entry("indexWord8OffAddrAsWord64#",
          adef(Rep.Kind.ADDR, Rep.Kind.INT, Rep.Kind.WORD64)));

  /**
   * W28G: whether an op name is {@code touch#}: the keep-alive fence
   * over any single non-void reference lane plus the erased state
   * token, sequenced via a {@code multi} case with no results. The
   * reference position is rep-polymorphic (any admitted reference
   * lane), so it is checked structurally rather than through {@link
   * #STATE_OPS}.
   */
  static boolean isTouchOp(String name) {
    return "touch#".equals(name);
  }

  /**
   * W28G: whether an op name is {@code mutableByteArrayContents#}: the
   * pure (stateless) {@code MutableByteArray#} reference to {@code
   * Addr#} reference projection.
   */
  static boolean isMbaContentsOp(String name) {
    return "mutableByteArrayContents#".equals(name);
  }

  /**
   * W29G: whether an {@code OpE} is a pure RTS {@code ThreadId#} foreign op:
   * {@code foreign static} {@code eq_thread} / {@code cmp_thread} /
   * {@code rts_getThreadId} with one scalar word/int result lane. Structural
   * shape only (no scope): arities are {@code [t1]} or {@code [t1, void#]}
   * for {@code rts_getThreadId}, {@code [t1, t2]} or {@code [t1, t2, void#]}
   * for the comparisons. Full reference-lane checks run with scope in
   * {@code Scan.threadOp}; admission and emission consult that gate.
   */
  static boolean isThreadForeignOp(OpE op) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())
        || !"static".equals(op.op().target())) {
      return false;
    }
    String label = op.op().name();
    boolean two = "eq_thread".equals(label) || "cmp_thread".equals(label);
    boolean one = "rts_getThreadId".equals(label);
    if (!two && !one) {
      return false;
    }
    if (op.resultReps() == null || op.resultReps().size() != 1) {
      return false;
    }
    Rep res = op.resultReps().get(0);
    if (res == null || res.isVoid() || res.isRef()) {
      return false;
    }
    switch (res.kind()) {
      case INT, WORD, WORD8, INT8, INT16, WORD16, INT32, WORD32, INT64, WORD64 -> {
      }
      default -> {
        return false;
      }
    }
    if (op.args() == null) {
      return false;
    }
    int n = op.args().size();
    return two ? (n == 2 || n == 3) : (n == 1 || n == 2);
  }

  /* W29V: the {@code $jvmDirect} unsafe-FFI scalar downcall and atomic
   * {@code MutableByteArray#} CAS lowering (graduate, committed on). */

  /**
   * W261: the {@code createAdjustor} C label (see the W261 predicates
   * below; Admission has no pinned row, the generic user-FFI row routes
   * it into {@code MallocOps.invokeForeign}'s pre-plan switch). Declared
   * ahead of {@link #DEDICATED_FOREIGN_LABELS} so the set initializer can
   * reference it.
   */
  static final String CREATE_ADJUSTOR_LABEL = "createAdjustor";

  /**
   * W29V: labels owned by dedicated {@code Codegen.emitForeign} branches
   * (every {@code Admission.*_LABEL} matched before the {@code
   * ghcjvm.allowUserFfi} fallthrough to {@code emitUserForeign}, plus the
   * pure RTS {@code ThreadId#} helpers routed inside {@code
   * emitUserForeign} itself). A {@code $jvmDirect} unsafe downcall never
   * takes these paths: the eager dedicated emitters keep their exact
   * semantics and the worker falls back instead. Referenced (not copied)
   * so a rename fails the build instead of silently changing routing.
   * W259: the pinned alloc/event/fd rows stay in this set (they never
   * take the generic indy downcall) and lower through the dedicated
   * W259 worker emitters instead, into the same RTS legs Codegen calls.
   * W261: the environment-write ({@code setenv} / {@code
   * __hsbase_unsetenv}), IO-manager control-fd, and {@code
   * createAdjustor} rows join the set and lower through the dedicated
   * W261 worker emitters instead.
   */
  static final Set<String> DEDICATED_FOREIGN_LABELS = Set.of(
      Admission.H1_WRITE_LABEL,
      Admission.MD5_INIT_LABEL, Admission.MD5_UPDATE_LABEL, Admission.MD5_FINAL_LABEL,
      Admission.LIBDW_POOL_TAKE_LABEL, Admission.LIBDW_POOL_CLEAR_LABEL,
      Admission.LIBDW_GET_BACKTRACE_LABEL, Admission.LIBDW_LOOKUP_LOCATION_LABEL,
      Admission.IPE_LABEL,
      Admission.ICONV_LOCALE_LABEL, Admission.ICONV_OPEN_LABEL,
      Admission.ICONV_CLOSE_LABEL, Admission.ICONV_CONVERT_LABEL,
      Admission.FD_ERRNO_LABEL, Admission.CLOCK_MONOTONIC_NSEC_LABEL,
      Admission.FD_BOUND_LABEL, Admission.FD_STRERROR_LABEL,
      Admission.FD_READ_UNSAFE_LABEL, Admission.FD_WRITE_UNSAFE_LABEL,
      Admission.FD_READ_SAFE_LABEL, Admission.FD_WRITE_SAFE_LABEL,
      Admission.FD_READY_LABEL, Admission.FD_DUP_LABEL, Admission.FD_UNLOCK_LABEL,
      Admission.POLL_LABEL, Admission.KQUEUE_LABEL, Admission.KEVENT_LABEL,
      Admission.FD_CLOSE_LABEL, Admission.STDIO_PUTCHAR_LABEL,
      Admission.FD_ISATTY_LABEL, Admission.FD_LSEEK_LABEL,
      Admission.SEEK_SET_LABEL, Admission.SEEK_CUR_LABEL, Admission.SEEK_END_LABEL,
      Admission.FD_FTRUNCATE_LABEL, Admission.FD_DUP2_LABEL,
      Admission.FCNTL_GETFL_LABEL, Admission.FCNTL_SETFL_LABEL,
      Admission.FCNTL_READ_LABEL, Admission.FCNTL_WRITE_LABEL,
      Admission.FCNTL_OFD_LOCK_LABEL,
      Admission.O_NONBLOCK_LABEL, Admission.O_RDONLY_LABEL,
      Admission.O_WRONLY_LABEL, Admission.O_RDWR_LABEL,
      Admission.O_APPEND_LABEL, Admission.O_CREAT_LABEL,
      Admission.O_NOCTTY_LABEL, Admission.FD_OPEN_LABEL,
      Admission.FD_LOCK_LABEL, Admission.RTS_ISTHREADED_LABEL,
      Admission.SIG_INSTALL_LABEL, Admission.REPORT_STACK_OVERFLOW_LABEL,
      Admission.ERROR_BELCH_LABEL, Admission.DEBUG_BELCH_LABEL,
      Admission.REPORT_HEAP_OVERFLOW_LABEL,
      Admission.GET_PROG_ARGV_LABEL, Admission.GET_FULL_PROG_ARGV_LABEL,
      Admission.FLOAT_WORD_DOUBLE_LABEL, Admission.FLOAT_INT_DOUBLE_LABEL,
      Admission.FLOAT_WORD_FLOAT_LABEL, Admission.FLOAT_INT_FLOAT_LABEL,
      Admission.RINT_DOUBLE_LABEL, Admission.RINT_FLOAT_LABEL,
      Admission.SHUTDOWN_EXIT_LABEL, Admission.SHUTDOWN_SIGNAL_LABEL,
      Admission.TERMIOS_LFLAG_LABEL, Admission.TERMIOS_POKE_LFLAG_LABEL,
      Admission.TERMIOS_PTR_C_CC_LABEL, Admission.TERMIOS_ICANON_LABEL,
      Admission.TERMIOS_ECHO_LABEL, Admission.TERMIOS_VMIN_LABEL,
      Admission.TERMIOS_VTIME_LABEL, Admission.TERMIOS_TCSANOW_LABEL,
      Admission.TERMIOS_SIGTTOU_LABEL, Admission.TERMIOS_SIG_BLOCK_LABEL,
      Admission.TERMIOS_SIG_SETMASK_LABEL, Admission.TERMIOS_SIZEOF_TERMIOS_LABEL,
      Admission.TERMIOS_SIZEOF_STAT_LABEL, Admission.TERMIOS_SIZEOF_SIGSET_LABEL,
      Admission.TERMIOS_BUFSIZ_LABEL, Admission.TCGETATTR_WRAPPER_LABEL,
      Admission.SIGEMPTYSET_WRAPPER_LABEL, Admission.SIGADDSET_WRAPPER_LABEL,
      Admission.SIGPROCMASK_WRAPPER_LABEL, Admission.TCSETATTR_WRAPPER_LABEL,
      Admission.SAVED_TERMIOS_GET_LABEL, Admission.SAVED_TERMIOS_SET_LABEL,
      Admission.MALLOC_LABEL, Admission.FREE_LABEL, Admission.MEMMOVE_LABEL,
      Admission.MEMCPY_LABEL, Admission.GETENV_LABEL,
      Admission.SETENV_LABEL, Admission.UNSETENV_LABEL,
      Admission.TIMER_MANAGER_CONTROL_FD_LABEL, Admission.IO_MANAGER_WAKEUP_FD_LABEL,
      Admission.IO_MANAGER_CONTROL_FD_LABEL, CREATE_ADJUSTOR_LABEL,
      Admission.STRLEN_LABEL,
      Admission.FLOAT_NAN_LABEL, Admission.FLOAT_INFINITE_LABEL,
      Admission.FLOAT_DENORMAL_LABEL, Admission.FLOAT_NEGZERO_LABEL,
      Admission.FLOAT_FINITE_LABEL, Admission.DOUBLE_NAN_LABEL,
      Admission.DOUBLE_INFINITE_LABEL, Admission.DOUBLE_DENORMAL_LABEL,
      Admission.DOUBLE_NEGZERO_LABEL, Admission.DOUBLE_FINITE_LABEL,
      Admission.FSTAT_LABEL, Admission.ST_DEV_LABEL, Admission.ST_INO_LABEL,
      Admission.ST_MODE_LABEL, Admission.ST_SIZE_LABEL,
      Admission.S_ISDIR_LABEL, Admission.S_ISREG_LABEL, Admission.S_ISCHR_LABEL,
      Admission.S_ISBLK_LABEL, Admission.S_ISFIFO_LABEL, Admission.S_ISSOCK_LABEL,
      Admission.EVENT_MANAGER_STORE_LABEL, Admission.TIMER_MANAGER_STORE_LABEL,
      Admission.SIGNAL_HANDLER_STORE_LABEL,
      Admission.EVENT_IO_MANAGER_THREAD_STORE_LABEL,
      Admission.TIMER_IO_MANAGER_THREAD_STORE_LABEL,
      Admission.HS_FREE_STABLE_PTR_LABEL,
      Admission.S0_REALM_LABEL, Admission.S0_CAPTURE_LABEL,
      Admission.S0_WRITEBACK_LABEL, Admission.S0_RELEASE_LABEL,
      Admission.PERFORM_MAJOR_GC_LABEL, Admission.PERFORM_BLOCKING_MAJOR_GC_LABEL,
      Admission.PERFORM_GC_LABEL, Admission.SET_MAIN_THREAD_LABEL,
      "eq_thread", "cmp_thread", "rts_getThreadId");

  /**
   * W257-01: Pixel foreign legs wired into {@code $jvmDirect} workers.
   *
   * <p>Three routing classes, all sound by construction:
   *
   * <ul>
   *   <li>Pure query legs (the {@code __hscore_o_*} nullary consts, {@code
   *   __hscore_f_getfd}, and the {@code __hscore_s_isreg} / {@code
   *   __hscore_s_isdir} mode predicates) evaluate inline to the matching
   *   {@link ghcjvm.rts.PosixOpenFlags} static fields and helpers. They
   *   read no heap object, park no fiber, and touch no errno cell, so
   *   they are replay-safe in every position.</li>
   *   <li>The fcntl downcall ({@code c_fcntl}) evaluates inline to the
   *   existing synchronous {@link ghcjvm.rts.PosixFdOps}{@code
   *   .fcntlRead}/{@code .fcntlWrite} legs (referenced read-only; the
   *   sibling lane owns that file). {@code PosixOpenFlags} supplies the
   *   {@code F_*} command consts this call threads.</li>
   *   <li>The advisory GC hooks ({@code performGC}, {@code
   *   performMajorGC}) sequence through a void {@code multi} case to
   *   the matching {@link ghcjvm.rts.RtsErrorAndMonadOps} legs. The
   *   legs never throw and never assume collection happened
   *   (INV-HEAP-002); a worker abort followed by eager re-execution
   *   only double-counts an advisory hint, which no semantic consumer
   *   observes.</li>
   *   <li>Everything else ({@code W257_DEOPT_FOREIGN}: diagnostics,
   *   MVar, directory/process handles, and the absent-sum panic) is a
   *   deopt edge: the caller stays admitted and the emitter aborts
   *   before the site, so the eager machine executes the effect (or
   *   raises) exactly once. Speculation must never duplicate stderr
   *   output, filesystem mutation, handle allocation, cell mutation,
   *   or a Haskell raise.</li>
   * </ul>
   */
  static final Map<String, String> W257_PIXEL_CONST_FIELDS = Map.ofEntries(
      Map.entry("__hscore_o_nonblock", "O_NONBLOCK"),
      Map.entry("__hscore_o_noctty", "O_NOCTTY"),
      Map.entry("__hscore_o_wronly", "O_WRONLY"),
      Map.entry("__hscore_o_append", "O_APPEND"),
      Map.entry("__hscore_o_rdwr", "O_RDWR"),
      Map.entry("__hscore_o_rdonly", "O_RDONLY"),
      Map.entry("__hscore_o_creat", "O_CREAT"),
      Map.entry("__hscore_o_excl", "O_EXCL"),
      Map.entry("__hscore_o_trunc", "O_TRUNC"),
      Map.entry("__hscore_o_binary", "O_BINARY"),
      Map.entry("__hscore_f_getfd", "F_GETFD"));

  /** W257-01: stat-mode predicate labels to {@code PosixOpenFlags} methods. */
  static final Map<String, String> W257_PIXEL_PRED_METHODS = Map.of(
      "__hscore_s_isreg", "s_isreg",
      "__hscore_s_isdir", "s_isdir");

  /**
   * W257-01: advisory GC hook labels routed to {@code
   * RtsErrorAndMonadOps}. {@code performBlockingMajorGC} has no leg
   * there and stays on the eager path.
   */
  static final Set<String> W257_GC_LABELS = Set.of("performGC", "performMajorGC");

  /**
   * W257-01: Pixel foreign labels that deoptimize in {@code $jvmDirect}
   * workers (admit the caller, abort before the site). Observable
   * effects and raises execute exactly once on the eager path (the
   * sibling lane owns the eager {@code Codegen} legs).
   *
   * <p>Two owner groups, one abort discipline:
   *
   * <ul>
   *   <li>{@link ghcjvm.rts.RtsErrorAndMonadOps} owns the absent-sum
   *   panic, the stderr diagnostics, and the MVar try-put leg;</li>
   *   <li>{@link ghcjvm.rts.DirectoryAndProcessOps} owns the
   *   directory-handle and path legs ({@code mkdir}, {@code opendir} /
   *   {@code readdir} / {@code closedir}, {@code realpath}, {@code
   *   getcwd}).</li>
   * </ul>
   */
  static final Set<String> W257_DEOPT_RTSERR = Set.of(
      "absentSumFieldError",
      "debugBelch", "debugBelch2",
      "hsTryPutMVar002C");

  /**
   * W257-01: deopt labels owned by {@code DirectoryAndProcessOps}.
   * W269-03: completed with {@code unlink} (eager-supported via
   * {@code DirectoryAndProcessOps.unlinkPath}; previously fell through
   * to the generic user-foreign path in direct workers) and the
   * remaining unix/directory path labels whose fail-closed RTS legs
   * exist ({@code rmdir}/{@code rename}/{@code link}/{@code symlink}/
   * {@code readlink}/{@code chmod}/{@code access}/{@code mkfifo}/
   * {@code utime}). All JDK/FFM mechanics stay inside
   * {@code DirectoryAndProcessOps}; generated bytecode references only
   * that allowlisted facade. Creat/pipe/fork/waitpid have no RTS leg
   * and stay refused (never deopted into a downcall).
   */
  static final Set<String> W257_DEOPT_DIRPROC = Set.of(
      "__hscore_mkdir", "readdir", "opendir", "closedir", "realpath", "getcwd",
      "unlink", "rmdir", "rename", "link", "symlink", "readlink",
      "chmod", "access", "mkfifo", "utime");

  /** W257-01: whether {@code label} names an admitted Pixel const. */
  static boolean isW257PixelConstLabel(String label) {
    return label != null && W257_PIXEL_CONST_FIELDS.containsKey(label);
  }

  /** W257-01: {@code PosixOpenFlags} field for a const label, else null. */
  static String w257PixelConstField(String label) {
    return label == null ? null : W257_PIXEL_CONST_FIELDS.get(label);
  }

  /** W257-01: {@code PosixOpenFlags} helper for a predicate label, else null. */
  static String w257PixelPredMethod(String label) {
    return label == null ? null : W257_PIXEL_PRED_METHODS.get(label);
  }

  /** W257-01: whether {@code label} names an admitted GC hook. */
  static boolean isW257GcLabel(String label) {
    return label != null && W257_GC_LABELS.contains(label);
  }

  /** W257-01: whether {@code label} names a Pixel deopt edge (either owner). */
  static boolean isW257DeoptForeignLabel(String label) {
    return label != null
        && (W257_DEOPT_RTSERR.contains(label) || W257_DEOPT_DIRPROC.contains(label));
  }

  /**
   * W257-01: whether an argument is the erased state token in a
   * scope-free Pixel shape check: the wired global {@code void#}
   * (either Prim unit) or a void rubbish literal.
   */
  static boolean isW257VoidToken(Arg a) {
    if (a instanceof VarArg va) {
      return va.id() != null && "void#".equals(va.id().name())
          && ("GHC.Internal.Prim".equals(va.id().module())
              || "GHC.Prim".equals(va.id().module()));
    }
    if (a instanceof LitArg la) {
      return la.lit() != null && "rubbish".equals(la.lit().kind());
    }
    return false;
  }

  /**
   * W257-01: scope-free lane of a Pixel shape-check argument: a
   * scope-bound rep, or {@code INT} for a numeric literal.
   */
  static Rep w257ArgLane(Arg a, Map<String, Rep> scope) {
    if (a instanceof VarArg va) {
      return scope == null ? null : scope.get(va.id().key());
    }
    if (a instanceof LitArg la) {
      if (la.lit() == null || !"number".equals(la.lit().kind())) {
        return null;
      }
      return Rep.INT;
    }
    return null;
  }

  /** W257-01: whether a lane is a plain scalar word lane. */
  static boolean isW257WordLane(Rep r) {
    return r != null && !r.isVoid() && !r.isRef();
  }

  /**
   * W257-01: whether {@code op} is an admitted nullary Pixel const
   * ({@code foreign ccall unsafe static} function of {@code (void#)}
   * to {@code [INT32]}).
   */
  static boolean isW257PixelConstOp(OpE op) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!isW257PixelConstLabel(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 1
        || !isW257VoidToken(op.args().get(0))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().equals(List.of(Rep.INT32));
  }

  /**
   * W262-01: whether {@code op} is the admitted pinned {@code getpid}
   * shape ({@code foreign ccall unsafe static} function of {@code
   * (void#)} to {@code [INT32]} under {@link Admission#GETPID_LABEL}).
   * The leg ({@code PosixPidOps.getpid}) is pure-JDK, synchronous, and
   * effect-free (no heap read, no fiber, no errno cell), so it
   * evaluates inline in a {@code $jvmDirect} worker and is
   * replay-safe. Every other conv, safety, target, function flag,
   * arity, or result rep stays refused.
   */
  static boolean isW262GetpidOp(OpE op) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!Admission.GETPID_LABEL.equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 1
        || !isW257VoidToken(op.args().get(0))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().equals(List.of(Rep.INT32));
  }

  /**
   * W257-01: whether {@code op} is an admitted Pixel stat-mode
   * predicate ({@code foreign ccall unsafe static} function of a
   * scalar word mode plus the erased token to {@code [INT32]}).
   * Lanes resolve through {@code lanes} (the Scan scope view or the
   * emitter {@code foreignArgRep} view).
   */
  static boolean isW257PixelPredOp(OpE op, Function<Arg, Rep> lanes) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (w257PixelPredMethod(op.op().name()) == null
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2) {
      return false;
    }
    if (lanes == null || !isW257WordLane(lanes.apply(op.args().get(0)))) {
      return false;
    }
    if (!isW257VoidToken(op.args().get(1))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().equals(List.of(Rep.INT32));
  }

  /**
   * W257-01: whether {@code op} is the admitted two-argument fcntl
   * read shape ({@code foreign ccall unsafe static c_fcntl} of {@code
   * (int32, int32, void#)} to {@code [INT32]}), routed to {@code
   * PosixFdOps.fcntlRead}.
   */
  static boolean isW257FcntlReadOp(OpE op, Function<Arg, Rep> lanes) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!"c_fcntl".equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 3) {
      return false;
    }
    if (lanes == null
        || !isW257WordLane(lanes.apply(op.args().get(0)))
        || !isW257WordLane(lanes.apply(op.args().get(1)))) {
      return false;
    }
    if (!isW257VoidToken(op.args().get(2))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().equals(List.of(Rep.INT32));
  }

  /**
   * W257-01: whether {@code op} is the admitted three-argument fcntl
   * write shape ({@code foreign ccall unsafe static c_fcntl} of
   * {@code (int32, int32, int32, void#)} to {@code [INT32]}), routed
   * to {@code PosixFdOps.fcntlWrite}. Address-carrying ({@code F_OFD_*}
   * lock) shapes stay refused.
   */
  static boolean isW257FcntlWriteOp(OpE op, Function<Arg, Rep> lanes) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!"c_fcntl".equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 4) {
      return false;
    }
    if (lanes == null) {
      return false;
    }
    for (int i = 0; i < 3; i++) {
      if (!isW257WordLane(lanes.apply(op.args().get(i)))) {
        return false;
      }
    }
    if (!isW257VoidToken(op.args().get(3))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().equals(List.of(Rep.INT32));
  }

  /**
   * W257-01: whether {@code op} is an admitted advisory GC hook
   * ({@code foreign ccall safe static} function of {@code (void#)}
   * with no results, sequenced through a void {@code multi} case).
   */
  static boolean isW257GcOp(OpE op) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!isW257GcLabel(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"safe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 1
        || !isW257VoidToken(op.args().get(0))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().isEmpty();
  }

  /**
   * W257-01: whether {@code op} is a Pixel deopt edge (a {@code
   * foreign} op under a {@link #W257_DEOPT_RTSERR} or {@link
   * #W257_DEOPT_DIRPROC} label). Shape is deliberately unchecked
   * beyond the foreign kind: the emitter aborts before evaluating
   * anything, so the eager machine executes every admitted shape
   * exactly.
   */
  static boolean isW257DeoptForeignOp(OpE op) {
    return op != null && op.op() != null && "foreign".equals(op.op().k())
        && isW257DeoptForeignLabel(op.op().name());
  }

  /**
   * W258-05: Pixel fd/errno legs wired into {@code $jvmDirect} workers
   * (job-1692: {@code dup}/{@code dup2}/{@code isatty}/{@code lseek64}
   * had {@code PosixFdOps} homes but no worker lowering, and {@code
   * __hscore_set_errno} had neither an RTS leg nor a lowering).
   *
   * <p>Routing mirrors the admitted eager shapes in {@link Admission}
   * exactly (referenced, not copied, so a rename fails the build):
   * <ul>
   *   <li>{@code dup}/{@code isatty}: {@code foreign ccall unsafe
   *   static} {@code (int32, void#) -> int32} into {@code
   *   PosixFdOps.dup}/{@code .isatty} (the direct libc legs: dup
   *   aliases the fd, isatty probes every fd unlike the stdio-only
   *   {@code DeviceTty} heuristic the eager row uses).</li>
   *   <li>{@code dup2}: {@code foreign ccall unsafe static} {@code
   *   (int32, int32, void#) -> int32} into {@code PosixFdOps.dup2}.</li>
   *   <li>{@code lseek64}: {@code foreign ccall unsafe static} {@code
   *   (int32, int64, int32, void#) -> int64} into {@code
   *   PosixFdOps.lseek64} (the 64-bit {@code lseek} handle; no
   *   separate symbol on Darwin).</li>
   *   <li>{@code __hscore_get_errno}: {@code foreign ccall unsafe
   *   static} {@code (void#) -> int32} into {@code
   *   RtsErrorAndMonadOps.__hscore_get_errno} (pure errno-cell read,
   *   replay-safe: a re-read after an abort observes the current cell,
   *   which is exactly the eager order).</li>
   *   <li>{@code __hscore_set_errno}: {@code foreign ccall unsafe
   *   static} {@code (int32, void#) -> []} into {@code
   *   RtsErrorAndMonadOps.__hscore_set_errno}, sequenced through a
   *   void {@code multi} case like the advisory GC hooks.</li>
   * </ul>
   *
   * <p>Like the admitted fcntl legs, the syscall legs execute inline
   * as synchronous downcalls (same replay caveat class as the inlined
   * user-unsafe downcalls: speculation never parks mid-call and async
   * delivery happens at the gates, but an abort after the call with an
   * eager re-execution repeats it; the legs themselves stay
   * fail-closed with errno on failure).
   */
  private static boolean isW258ForeignShape(OpE op, String label,
      Function<Arg, Rep> lanes, int words, List<Rep> results) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!label.equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != words + 1) {
      return false;
    }
    if (lanes == null) {
      return false;
    }
    for (int i = 0; i < words; i++) {
      if (!isW257WordLane(lanes.apply(op.args().get(i)))) {
        return false;
      }
    }
    if (!isW257VoidToken(op.args().get(words))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().equals(results);
  }

  /** W258-05: whether {@code op} is the admitted {@code dup} shape. */
  static boolean isW258DupOp(OpE op, Function<Arg, Rep> lanes) {
    return isW258ForeignShape(op, "dup", lanes, 1, List.of(Rep.INT32));
  }

  /** W258-05: whether {@code op} is the admitted {@code dup2} shape. */
  static boolean isW258Dup2Op(OpE op, Function<Arg, Rep> lanes) {
    return isW258ForeignShape(op, "dup2", lanes, 2, List.of(Rep.INT32));
  }

  /** W258-05: whether {@code op} is the admitted {@code isatty} shape. */
  static boolean isW258IsattyOp(OpE op, Function<Arg, Rep> lanes) {
    return isW258ForeignShape(op, "isatty", lanes, 1, List.of(Rep.INT32));
  }

  /** W258-05: whether {@code op} is the admitted {@code lseek64} shape. */
  static boolean isW258Lseek64Op(OpE op, Function<Arg, Rep> lanes) {
    return isW258ForeignShape(op, "lseek64", lanes, 3, List.of(Rep.INT64));
  }

  /**
   * W258-05: whether {@code op} is the admitted {@code
   * __hscore_get_errno} shape ({@code foreign ccall unsafe static}
   * function of {@code (void#)} to {@code [INT32]}).
   */
  static boolean isW258GetErrnoOp(OpE op) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    if (!"__hscore_get_errno".equals(op.op().name())
        || !"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 1
        || !isW257VoidToken(op.args().get(0))) {
      return false;
    }
    return op.resultReps() != null && op.resultReps().equals(List.of(Rep.INT32));
  }

  /**
   * W258-05: whether {@code op} is the admitted {@code
   * __hscore_set_errno} shape ({@code foreign ccall unsafe static}
   * function of {@code (int32, void#)} with no results, sequenced
   * through a void {@code multi} case).
   */
  static boolean isW258SetErrnoOp(OpE op, Function<Arg, Rep> lanes) {
    return isW258ForeignShape(
        op, "__hscore_set_errno", lanes, 1, List.of());
  }

  /**
   * W259: whether a lane is a 64-bit size lane ({@code word64} or {@code
   * int64}, mirroring {@link Admission}'s {@code isWord64orInt64}: both
   * ride the long lane; negative int64 sizes refuse at runtime in the
   * leg, never in the gate).
   */
  static boolean isW259SizeLane(Rep r) {
    return Rep.WORD64.equals(r) || Rep.INT64.equals(r);
  }

  /** W259: whether a lane is the reference {@code ADDR} carrier lane. */
  static boolean isW259AddrLane(Rep r) {
    return Rep.ADDR.equals(r);
  }

  /** W259: whether a lane is the {@code INT32} C-int lane. */
  static boolean isW259Int32Lane(Rep r) {
    return Rep.INT32.equals(r);
  }

  /**
   * W259: shared shape check for the pinned alloc/event/fd foreign rows
   * below: {@code foreign ccall unsafe static} under one exact label
   * with the function flag set. The arity, lanes, and results stay with
   * the per-label gate so each refusal names its own row.
   */
  private static boolean isW259CcallUnsafeStatic(OpE op, String label) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    return label.equals(op.op().name())
        && "ccall".equals(op.op().conv())
        && "unsafe".equals(op.op().safety())
        && "static".equals(op.op().target())
        && Boolean.TRUE.equals(op.op().isFunction());
  }

  /**
   * W259: whether {@code op} is the admitted {@code calloc} shape
   * ({@code foreign ccall unsafe static} {@code (word64|int64,
   * word64|int64, void#) -> addr}, mirroring {@link Admission#callocForeign}).
   * Lowers inline to {@code MallocOps.calloc} (owner-rooted zeroed
   * storage; the leg refuses negative/overflowing sizes loudly).
   */
  static boolean isW259CallocOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.CALLOC_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 3
        || !ONE_ADDR_EQUALS(op.resultReps())) {
      return false;
    }
    if (lanes == null
        || !isW259SizeLane(lanes.apply(op.args().get(0)))
        || !isW259SizeLane(lanes.apply(op.args().get(1)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(2));
  }

  /**
   * W259: whether {@code op} is the admitted {@code realloc} shape
   * ({@code foreign ccall unsafe static} {@code (addr, word64|int64,
   * void#) -> addr}, mirroring {@link Admission#reallocForeign}).
   * Lowers inline to {@code MallocOps.realloc} (C realloc semantics;
   * the leg refuses negative sizes, interior pointers, and closed
   * segments loudly). Replay-divergent (the worker may close the
   * caller's segment), so this is a firewall-tracked dirty op.
   */
  static boolean isW259ReallocOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.REALLOC_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 3
        || !ONE_ADDR_EQUALS(op.resultReps())) {
      return false;
    }
    if (lanes == null
        || !isW259AddrLane(lanes.apply(op.args().get(0)))
        || !isW259SizeLane(lanes.apply(op.args().get(1)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(2));
  }

  /**
   * W259: whether {@code op} is the admitted {@code
   * freeHaskellFunctionPtr} shape ({@code foreign ccall unsafe static}
   * {@code (addr, void#) -> []}, mirroring {@link
   * Admission#freeHaskellFunPtrForeign}). Sequences through a void
   * {@code multi} case into {@code MallocOps.freeHaskellFunPtr} (null
   * is a silent no-op; unknown handles refuse loudly). Replay-divergent
   * (a replay after abort refuses the released handle), so this is a
   * firewall-tracked dirty op.
   */
  static boolean isW259FreeHaskellFunPtrOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.FREE_HASKELL_FUN_PTR_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2
        || op.resultReps() == null || !op.resultReps().isEmpty()) {
      return false;
    }
    if (lanes == null || !isW259AddrLane(lanes.apply(op.args().get(0)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(1));
  }

  /**
   * W259: whether an {@code OpE} result list is exactly one {@code
   * ADDR} (the shared result shape of the pinned single-result
   * reference legs below).
   */
  private static boolean ONE_ADDR_EQUALS(List<Rep> reps) {
    return reps != null && reps.equals(List.of(Rep.ADDR));
  }

  /**
   * W259: whether {@code op} is the admitted 5-argument {@code lockFile}
   * shape ({@code foreign ccall unsafe static} {@code (word64, word64,
   * word64, int32, void#) -> int32}, mirroring {@link Admission#fdLock}).
   * Lowers inline to {@code PosixFdTable.lockFile(int, long, long, int)}
   * (in-process reader/writer tracking; -1 on conflict). Replay-divergent
   * (a replay after abort re-reports the held lock), so this is a
   * firewall-tracked dirty op.
   */
  static boolean isW259LockFileOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.FD_LOCK_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 5
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (lanes == null
        || !Rep.WORD64.equals(lanes.apply(op.args().get(0)))
        || !Rep.WORD64.equals(lanes.apply(op.args().get(1)))
        || !Rep.WORD64.equals(lanes.apply(op.args().get(2)))
        || !isW259Int32Lane(lanes.apply(op.args().get(3)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(4));
  }

  /**
   * W259: whether {@code op} is the admitted {@code unlockFile} shape
   * ({@code foreign ccall unsafe static} {@code (word64, void#) ->
   * int32}, mirroring {@link Admission#fdUnlock}). Lowers inline to
   * {@code PosixFdTable.unlockFile(long)} (0 on release, 1 when the fd
   * was not locked). Replay-divergent (a replay after abort re-reports
   * the released hold), so this is a firewall-tracked dirty op.
   */
  static boolean isW259UnlockFileOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.FD_UNLOCK_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (lanes == null || !Rep.WORD64.equals(lanes.apply(op.args().get(0)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(1));
  }

  /**
   * W259: shared shape check for the pinned fcntl wrapper rows below:
   * {@code foreign capi static} under one exact wrapper label with the
   * function flag set and one exact safety. Arity, lanes, and results
   * stay with the per-label gate.
   */
  private static boolean isW259FcntlWrapper(OpE op, String label, String safety) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    return label.equals(op.op().name())
        && "capi".equals(op.op().conv())
        && safety.equals(op.op().safety())
        && "static".equals(op.op().target())
        && Boolean.TRUE.equals(op.op().isFunction());
  }

  /**
   * W259: whether {@code op} is the admitted fcntl-read wrapper shape
   * (the ZC17 {@code foreign capi unsafe static} {@code (int32, int32,
   * void#) -> int32}, mirroring {@link Admission#fcntlRead}). Lowers
   * inline to {@code PosixFdOps.fcntlRead} (two-arg commands; errno on
   * -1). Pure query: replay repeats the same read.
   */
  static boolean isW259FcntlReadOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259FcntlWrapper(op, Admission.FCNTL_READ_LABEL, "unsafe")) {
      return false;
    }
    if (op.args() == null || op.args().size() != 3
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (lanes == null
        || !isW259Int32Lane(lanes.apply(op.args().get(0)))
        || !isW259Int32Lane(lanes.apply(op.args().get(1)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(2));
  }

  /**
   * W259: whether {@code op} is the admitted fcntl-write wrapper shape
   * (the ZC16 {@code foreign capi unsafe static} {@code (int32, int32,
   * int64, void#) -> int32}, mirroring {@link Admission#fcntlWrite}).
   * Lowers inline to {@code PosixFdOps.fcntlWrite} (three-arg commands;
   * errno on -1). Flag stores replay to the same state.
   */
  static boolean isW259FcntlWriteOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259FcntlWrapper(op, Admission.FCNTL_WRITE_LABEL, "unsafe")) {
      return false;
    }
    if (op.args() == null || op.args().size() != 4
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (lanes == null
        || !isW259Int32Lane(lanes.apply(op.args().get(0)))
        || !isW259Int32Lane(lanes.apply(op.args().get(1)))
        || !Rep.INT64.equals(lanes.apply(op.args().get(2)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(3));
  }

  /**
   * W259: whether {@code op} is the admitted OFD-lock wrapper shape
   * (the ZC0 {@code foreign capi interruptible static} {@code (int32,
   * int32, addr, void#) -> int32}, mirroring {@link
   * Admission#fcntlOfdLock}). The blocking {@code F_OFD_SETLKW} wait
   * must stay killable on the eager machine, so workers never execute
   * it inline: this is a deopt edge (the emitter aborts before the
   * site and the eager machine runs {@code PosixFdOps.fcntlOfdLock}
   * exactly once).
   */
  static boolean isW259FcntlOfdLockOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259FcntlWrapper(op, Admission.FCNTL_OFD_LOCK_LABEL, "interruptible")) {
      return false;
    }
    if (op.args() == null || op.args().size() != 4
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (lanes == null
        || !isW259Int32Lane(lanes.apply(op.args().get(0)))
        || !isW259Int32Lane(lanes.apply(op.args().get(1)))
        || !isW259AddrLane(lanes.apply(op.args().get(2)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(3));
  }

  /**
   * W259: whether {@code op} is one of the admitted event/timer manager
   * store shapes ({@code foreign ccall unsafe static} {@code (addr,
   * void#) -> addr} under the three pinned store labels, mirroring
   * {@link Admission#eventManagerStore}). Lowers inline to the matching
   * {@code EventManagerStore} first-winner leg. First-winner replay is
   * idempotent (a replay observes the same winner), so these stay out
   * of the sequencing firewall.
   */
  static boolean isW259EventManagerStoreOp(OpE op, Function<Arg, Rep> lanes) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    String label = op.op().name();
    if (!Admission.EVENT_MANAGER_STORE_LABEL.equals(label)
        && !Admission.TIMER_MANAGER_STORE_LABEL.equals(label)
        && !Admission.SIGNAL_HANDLER_STORE_LABEL.equals(label)) {
      return false;
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2
        || !ONE_ADDR_EQUALS(op.resultReps())) {
      return false;
    }
    if (lanes == null || !isW259AddrLane(lanes.apply(op.args().get(0)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(1));
  }

  /**
   * W259: whether {@code op} is one of the admitted IO-manager-thread
   * store shapes ({@code foreign ccall unsafe static} {@code (addr,
   * void#) -> addr} under the two pinned IO-thread labels, mirroring
   * {@link Admission#ioManagerThreadStore}). Lowers inline to the
   * matching {@code IOManagerThreadStore} first-winner leg (same
   * replay-idempotent contract as the event-manager stores above).
   */
  static boolean isW259IOManagerThreadStoreOp(OpE op, Function<Arg, Rep> lanes) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    String label = op.op().name();
    if (!Admission.EVENT_IO_MANAGER_THREAD_STORE_LABEL.equals(label)
        && !Admission.TIMER_IO_MANAGER_THREAD_STORE_LABEL.equals(label)) {
      return false;
    }
    if (!"ccall".equals(op.op().conv())
        || !"unsafe".equals(op.op().safety())
        || !"static".equals(op.op().target())
        || !Boolean.TRUE.equals(op.op().isFunction())) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2
        || !ONE_ADDR_EQUALS(op.resultReps())) {
      return false;
    }
    if (lanes == null || !isW259AddrLane(lanes.apply(op.args().get(0)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(1));
  }

  /**
   * W259: whether {@code op} is the admitted timer-manager control-fd
   * shape ({@code foreign ccall unsafe static} {@code (int32, void#) ->
   * []} under {@code setTimerManagerControlFd}, mirroring {@link
   * Admission#timerManagerControlFd}). Sequences through a void {@code
   * multi} case into {@code PosixFdOps.setTimerManagerControlFd}
   * (record-only publish; replay publishes the same value).
   */
  static boolean isW259TimerControlFdOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.TIMER_MANAGER_CONTROL_FD_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2
        || op.resultReps() == null || !op.resultReps().isEmpty()) {
      return false;
    }
    if (lanes == null || !isW259Int32Lane(lanes.apply(op.args().get(0)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(1));
  }

  /**
   * W259: whether {@code op} is the admitted IO-manager wakeup-fd shape
   * ({@code foreign ccall unsafe static} {@code (int32, void#) -> []}
   * under {@code setIOManagerWakeupFd}, mirroring {@link
   * Admission#ioManagerWakeupFd}). Sequences through a void {@code
   * multi} case into {@code PosixFdOps.setIOManagerWakeupFd} (same
   * record-only, replay-idempotent contract as the timer control fd).
   */
  static boolean isW259IoWakeupFdOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.IO_MANAGER_WAKEUP_FD_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2
        || op.resultReps() == null || !op.resultReps().isEmpty()) {
      return false;
    }
    if (lanes == null || !isW259Int32Lane(lanes.apply(op.args().get(0)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(1));
  }

  /**
   * W261: whether {@code op} is the admitted {@code setenv} shape
   * ({@code foreign ccall unsafe static} {@code (addr, addr, int32,
   * void#) -> int32}, mirroring {@link Admission#setenvForeign}: the
   * overwrite lane is INT32 (CInt), never WORD64). Lowers inline to
   * {@code EnvOps.setenv} (guest overlay; 0 on success, -1 on an empty
   * or {@code '='}-bearing name). Replay is idempotent (a replayed
   * zero-overwrite store observes the existing guest value and leaves
   * it), so this stays out of the sequencing firewall.
   */
  static boolean isW261SetenvOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.SETENV_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 4
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (lanes == null
        || !isW259AddrLane(lanes.apply(op.args().get(0)))
        || !isW259AddrLane(lanes.apply(op.args().get(1)))
        || !isW259Int32Lane(lanes.apply(op.args().get(2)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(3));
  }

  /**
   * W261: whether {@code op} is the admitted {@code __hsbase_unsetenv}
   * shape ({@code foreign ccall unsafe static} {@code (addr, void#) ->
   * int32}, mirroring {@link Admission#unsetenvForeign}; the plain
   * {@code unsetenv} label stays refused). Lowers inline to {@code
   * EnvOps.unsetenv} (guest tombstone; replay re-tombstones idempotently).
   */
  static boolean isW261UnsetenvOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.UNSETENV_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (lanes == null || !isW259AddrLane(lanes.apply(op.args().get(0)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(1));
  }

  /**
   * W261: whether {@code op} is the admitted IO-manager control-fd shape
   * ({@code foreign ccall unsafe static} {@code (int32, void#) -> []}
   * under {@code setIOManagerControlFd}, mirroring {@link
   * Admission#ioManagerControlFd}). Sequences through a void {@code
   * multi} case into {@code EventManagerStore.setIOManagerControlFd}
   * (record-only publish; replay publishes the same value).
   */
  static boolean isW261IoControlFdOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.IO_MANAGER_CONTROL_FD_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 2
        || op.resultReps() == null || !op.resultReps().isEmpty()) {
      return false;
    }
    if (lanes == null || !isW259Int32Lane(lanes.apply(op.args().get(0)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(1));
  }

  /**
   * W261: whether {@code op} is the admitted {@code createAdjustor}
   * shape ({@code foreign ccall unsafe static} {@code (addr, addr, addr,
   * void#) -> addr}: stable-pointer handle, function label, C
   * type-string, token; the exact pinned fixture shape Admission admits
   * through the generic user-FFI row). Lowers inline through {@code
   * MallocOps.invokeForeign} into the private {@code
   * MallocOps.createAdjustorStub} leg (shared-arena upcall stub).
   * Replay-divergent (each execution mints a fresh stub segment), so
   * this is a firewall-tracked dirty op.
   */
  static boolean isW261CreateAdjustorOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, CREATE_ADJUSTOR_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 4
        || !ONE_ADDR_EQUALS(op.resultReps())) {
      return false;
    }
    if (lanes == null
        || !isW259AddrLane(lanes.apply(op.args().get(0)))
        || !isW259AddrLane(lanes.apply(op.args().get(1)))
        || !isW259AddrLane(lanes.apply(op.args().get(2)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(3));
  }

  /** w264: nfds/nchanges count lane (word32|int32, mirroring Admission). */
  static boolean isW264CountLane(Rep r) {
    return Rep.WORD32.equals(r) || Rep.INT32.equals(r);
  }

  /**
   * w264: whether {@code op} is the admitted {@code poll} shape
   * ({@code foreign ccall unsafe static} {@code (addr, word32|int32,
   * int32, void#) -> int32}, mirroring {@link Admission#pollFdWait}).
   * Lowers inline to {@code FdWaitOps.nativePoll}; the safe twin stays
   * on the eager machine (scan refuses it here). Dirty-tracked: a
   * replayed poll re-blocks, so sequencing never re-executes it.
   */
  static boolean isW264PollOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.POLL_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 4
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (lanes == null || !isW259AddrLane(lanes.apply(op.args().get(0)))
        || !isW264CountLane(lanes.apply(op.args().get(1)))
        || !isW259Int32Lane(lanes.apply(op.args().get(2)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(3));
  }

  /** w264: admitted {@code kqueue} shape ({@code (void#) -> int32} or {@code () -> int32}). */
  static boolean isW264KqueueOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.KQUEUE_LABEL)) {
      return false;
    }
    if (op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (op.args() == null || op.args().isEmpty()) {
      return true;
    }
    return op.args().size() == 1 && isW257VoidToken(op.args().get(0));
  }

  /** w264: admitted {@code kevent} shape ({@code (int32, addr, word32|int32, addr, addr, void#) -> int32}). */
  static boolean isW264KeventOp(OpE op, Function<Arg, Rep> lanes) {
    if (!isW259CcallUnsafeStatic(op, Admission.KEVENT_LABEL)) {
      return false;
    }
    if (op.args() == null || op.args().size() != 6
        || op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT32))) {
      return false;
    }
    if (lanes == null || !isW259Int32Lane(lanes.apply(op.args().get(0)))
        || !isW259AddrLane(lanes.apply(op.args().get(1)))
        || !isW264CountLane(lanes.apply(op.args().get(2)))
        || !isW259AddrLane(lanes.apply(op.args().get(3)))
        || !isW259AddrLane(lanes.apply(op.args().get(4)))) {
      return false;
    }
    return isW257VoidToken(op.args().get(5));
  }

  /** w264: single-result poll/kqueue/kevent legs (value + multi). */
  static boolean isW264ValueMultiOp(OpE op, Function<Arg, Rep> lanes) {
    return isW264PollOp(op, lanes) || isW264KqueueOp(op, lanes) || isW264KeventOp(op, lanes);
  }

  /**
   * W261: whether {@code op} is a W261 single-result leg sequencing
   * through a {@code MkSolo#} multi case or evaluating in value position
   * (the environment-write and adjustor rows above).
   */
  static boolean isW261ValueMultiOp(OpE op, Function<Arg, Rep> lanes) {
    return isW261SetenvOp(op, lanes)
        || isW261UnsetenvOp(op, lanes)
        || isW261CreateAdjustorOp(op, lanes);
  }

  /**
   * W259: whether {@code op} is a firewall-tracked dirty foreign op
   * (an inline leg whose eager re-execution after an abort would
   * diverge: {@code realloc} may close the caller's segment, {@code
   * freeHaskellFunPtr} releases its handle, {@code lockFile}/{@code
   * unlockFile} re-report the held lock, and {@code calloc} hands out
   * a fresh segment per execution). Callers stay admitted; the
   * sequencing walk marks the pass dirty exactly like an unsafe C
   * downcall, so a later bounce refuses the worker and the eager
   * machine executes the effect exactly once.
   */
  static boolean isW259DirtyForeignOp(OpE op) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    String label = op.op().name();
    return Admission.CALLOC_LABEL.equals(label)
        || Admission.REALLOC_LABEL.equals(label)
        || Admission.FREE_HASKELL_FUN_PTR_LABEL.equals(label)
        || Admission.FD_LOCK_LABEL.equals(label)
        || Admission.FD_UNLOCK_LABEL.equals(label)
        || CREATE_ADJUSTOR_LABEL.equals(label)
        || Admission.POLL_LABEL.equals(label)
        || Admission.KQUEUE_LABEL.equals(label)
        || Admission.KEVENT_LABEL.equals(label);
  }

  /**
   * W259: whether {@code lit} is the pinned {@code &free} function
   * label ({@code foreign import ccall unsafe "&free" finalizerFree},
   * mirroring {@link Admission#FINALIZER_FREE_LABEL} and {@link
   * Codegen#loadLabelLiteral}). Lowers to {@code
   * MallocOps.finalizerFreeAddress} with the {@code ADDR} lane.
   */
  static boolean isFinalizerFreeLit(Lit lit) {
    return lit != null
        && "label".equals(lit.kind())
        && Admission.FINALIZER_FREE_LABEL.equals(lit.labelName())
        && "function".equals(lit.labelWhat());
  }

  /**
   * W259: whether {@code op} is a W259 void leg sequencing through a
   * void {@code multi} case (the release/publish rows: {@code
   * freeHaskellFunctionPtr}, the timer control fd, the IO wakeup fd).
   */
  static boolean isW259VoidMultiOp(OpE op, Function<Arg, Rep> lanes) {
    return isW259FreeHaskellFunPtrOp(op, lanes)
        || isW259TimerControlFdOp(op, lanes)
        || isW259IoWakeupFdOp(op, lanes)
        || isW261IoControlFdOp(op, lanes);
  }

  /**
   * W259: whether {@code op} is a W259 single-result leg sequencing
   * through a {@code MkSolo#} multi case or evaluating in value
   * position (the allocate/query/store rows below).
   */
  static boolean isW259ValueMultiOp(OpE op, Function<Arg, Rep> lanes) {
    return isW259CallocOp(op, lanes)
        || isW259ReallocOp(op, lanes)
        || isW259LockFileOp(op, lanes)
        || isW259UnlockFileOp(op, lanes)
        || isW259FcntlReadOp(op, lanes)
        || isW259FcntlWriteOp(op, lanes)
        || isW259EventManagerStoreOp(op, lanes)
        || isW259IOManagerThreadStoreOp(op, lanes)
        || isW261ValueMultiOp(op, lanes)
        || isW264ValueMultiOp(op, lanes);
  }

  /**
   * W259: label-only routing for W259 single-result multi arms (used
   * by the scope-free {@link Scan#bindMulti} path: admission proved
   * the full shape, so the label routes the binder here and the
   * declared result reps supply the lane).
   */
  static boolean isW259ValueMultiLabel(OpE op) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    String label = op.op().name();
    return Admission.CALLOC_LABEL.equals(label)
        || Admission.REALLOC_LABEL.equals(label)
        || Admission.FD_LOCK_LABEL.equals(label)
        || Admission.FD_UNLOCK_LABEL.equals(label)
        || Admission.FCNTL_READ_LABEL.equals(label)
        || Admission.FCNTL_WRITE_LABEL.equals(label)
        || Admission.EVENT_MANAGER_STORE_LABEL.equals(label)
        || Admission.TIMER_MANAGER_STORE_LABEL.equals(label)
        || Admission.SIGNAL_HANDLER_STORE_LABEL.equals(label)
        || Admission.EVENT_IO_MANAGER_THREAD_STORE_LABEL.equals(label)
        || Admission.TIMER_IO_MANAGER_THREAD_STORE_LABEL.equals(label)
        || Admission.SETENV_LABEL.equals(label)
        || Admission.UNSETENV_LABEL.equals(label)
        || CREATE_ADJUSTOR_LABEL.equals(label)
        || Admission.POLL_LABEL.equals(label)
        || Admission.KQUEUE_LABEL.equals(label)
        || Admission.KEVENT_LABEL.equals(label);
  }

  /**
   * W257-01: whether {@code fun} is the absent-sum-field panic. The
   * match is name-only (every GHC profile defines exactly one such
   * binding): the edge only ever deoptimizes to the eager path, so a
   * wider match can only decline speculation, never miscompile.
   */
  static boolean isAbsentSumCall(Ident fun) {
    return fun != null && "absentSumFieldError".equals(fun.name());
  }

  /**
   * W276-s1c: whether {@code fun} is a synthetic-only Control.Monad
   * helper -- the exact {@code ghc-internal}/{@code GHC.Internal.Control.Monad}
   * identities {@code unless}/{@code when} (Admission's applicative-
   * conditional row) plus {@code forever}/{@code replicateM_} under the
   * same identity shape (ImportDirectLowering's synthetic-only set).
   * Their defining module may be absent from a partial boot package,
   * so a $jvmDirect worker must never resolve them to a fellow worker:
   * the call deoptimizes to the eager path, which owns the synthetic
   * legs exactly like the absent-sum panic above. Same-named user
   * callees (other module/unit) are unaffected.
   */
  static boolean isMonadSyntheticCall(Ident fun) {
    if (Admission.isApplicativeConditional(fun)) {
      return true;
    }
    return fun != null
        && "binding".equals(fun.entity())
        && Admission.APPLICATIVE_COND_UNIT.equals(fun.unit())
        && Admission.APPLICATIVE_COND_MODULE.equals(fun.module())
        && "v".equals(fun.ns())
        && fun.ord() < 0
        && ("forever".equals(fun.name()) || "replicateM_".equals(fun.name()));
  }

  /** W276-s1c: synthetic-only callees (absent-sum panic or Control.Monad helpers). */
  static boolean isSyntheticOnlyCall(Ident fun) {
    return isAbsentSumCall(fun) || isMonadSyntheticCall(fun);
  }

  /**
   * W276-s1c: saturated synthetic-monad call shape: {@code unless}/
   * {@code when} take (dict, cond, action), {@code forever} takes
   * (dict, action), {@code replicateM_} takes (dict, count, action).
   * Every shape answers the monadic action type, a lifted reference.
   */
  static boolean isSyntheticMonadApp(App app) {
    if (app == null || app.fun() == null || app.args() == null) {
      return false;
    }
    String name = app.fun().name();
    int want = ("forever".equals(name) ? 2 : 3);
    return isMonadSyntheticCall(app.fun()) && app.args().size() == want;
  }

  /**
   * W29V: atomic state primops also admitted through {@code (#,#)} pair
   * {@code multi} cases (the real frontend shape for stateful primops:
   * {@code case casIntArray# ... of (# s', x #)}). Single-result
   * prim-value cases and {@code (##)} void multis reuse the {@link
   * #STATE_OPS} admission directly; only these names take the pair path.
   */
  static final Set<String> ATOMIC_PAIR_OPS = Set.of(
      "atomicReadIntArray#", "casIntArray#", "casInt32Array#", "casInt64Array#",
      "casInt8Array#", "casInt16Array#", "fetchAddIntArray#", "fetchSubIntArray#",
      "fetchAndIntArray#", "fetchOrIntArray#", "fetchXorIntArray#");

  /**
   * W29V: the {@code STATE_OPS} atomic {@code MutableByteArray#} rows are
   * switch). Committed on (W29V graduate); every other state op is
   * untouched.
   */
  static final Set<String> ATOMIC_STATE_OPS = Set.of(
      "atomicReadIntArray#", "atomicWriteIntArray#",
      "casIntArray#", "casInt32Array#", "casInt64Array#",
      "casInt8Array#", "casInt16Array#",
      "fetchAddIntArray#", "fetchSubIntArray#",
      "fetchAndIntArray#", "fetchOrIntArray#", "fetchXorIntArray#");

  /** W29V: atomic state-primop admission (committed on). */
  static boolean isDirectAtomicStateOp(String name) {
    return ATOMIC_STATE_OPS.contains(name);
  }

  /** W29V: atomic pair-case admission (committed on). */
  static boolean isDirectAtomicPairOp(OpE op) {
    return op != null && op.op() != null && "primop".equals(op.op().k())
        && ATOMIC_PAIR_OPS.contains(op.op().name());
  }

  /**
   * W29V: unconditionally mutating atomic ops (writes and read-modify-write
   * fetches; a losing CAS is handled separately below). Atomic reads are
   * replay-safe and stay out.
   */
  static boolean isDirectMutatingAtomicOp(OpE op) {
    if (op == null || op.op() == null || !"primop".equals(op.op().k())) {
      return false;
    }
    String name = op.op().name();
    return !"atomicReadIntArray#".equals(name) && isDirectAtomicStateOp(name);
  }

  /**
   * W29V: CAS ops with win/loss semantics (the swap took effect iff the
   * returned previous value equals the expected old value). A losing CAS
   * mutates nothing, so the mismatch arm of an {@code ==#} test over the
   * bound result replays safely from the pre-CAS state.
   */
  static final Set<String> CAS_WIN_LOSS_OPS = Set.of(
      "casIntArray#", "casInt32Array#", "casInt64Array#",
      "casInt8Array#", "casInt16Array#");

  /** W29V: win/loss CAS admission (committed on). */
  static boolean isDirectCasWinLossOp(OpE op) {
    return op != null && op.op() != null && "primop".equals(op.op().k())
        && CAS_WIN_LOSS_OPS.contains(op.op().name());
  }

  /**
   * W29V: whether an {@code OpE} is a {@code $jvmDirect} unsafe-scalar
   * downcall candidate: {@code foreign} {@code ccall} {@code unsafe}
   * {@code static} with {@code 0..6} scalar arguments, an erased trailing
   * state token, and a {@code void} or single scalar-indy result. Mirrors
   * the {@code indy} gate in {@code Codegen.emitUserForeign} exactly
   * (label checks, arities, {@code isIndyWordRep} lanes); dedicated
   * boot-archive RTS labels keep their dedicated emitters via {@link
   * #DEDICATED_FOREIGN_LABELS} (plus the libm C symbols via {@code
   * Admission.isLibmLabel}). Argument-lane resolution needs scope and
   * runs in {@code Scan.userUnsafeForeignOp}; the trailing token and
   * result shapes are scope-free and checked here so the emitter can
   * reuse the same predicate.
   */
  static boolean isDirectUserUnsafeForeignOp(OpE op) {
    if (op == null || op.op() == null || !"foreign".equals(op.op().k())) {
      return false;
    }
    Jstg.Op o = op.op();
    if (!"ccall".equals(o.conv()) || !"unsafe".equals(o.safety())
        || !"static".equals(o.target())) {
      return false;
    }
    String label = o.name();
    if (label == null || label.isEmpty()
        || "wrapper".equals(label) || "<wrapper>".equals(label)
        || label.startsWith("&") || label.startsWith("<")) {
      return false;
    }
    if (DEDICATED_FOREIGN_LABELS.contains(label) || Admission.isLibmLabel(label)) {
      return false;
    }
    if (op.args() == null || op.args().size() < 1 || op.args().size() > 7) {
      return false;
    }
    if (op.resultReps() == null || op.resultReps().size() > 1) {
      return false;
    }
    if (op.resultReps().size() == 1) {
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || res.isRef()
          || !Codegen.isIndyWordRep(Admission.userFfiRepName(res))) {
        return false;
      }
    }
    return true;
  }

  /**
   * Wave 31 (M4a): replay-safe primops: the exact pure read/arithmetic
   * vocabulary a bounce-then-replay can re-execute from untouched entry
   * arguments with identical Haskell semantics. Derived from the same
   * tables the purity fixpoint uses ({@link #SCALAR_OPS} total arithmetic,
   * {@link #ARRAY_READ_RESULT} read-only array lanes) plus the pure
   * state-threaded reads ({@code compareByteArrays#}, {@code
   * sizeofMutableByteArray#}) and the pure tag primops, so the gate can
   * never drift to admit an op the purity check refuses. Every other
   * primop (all writes, freezes, copies, allocation, CAS/fetch, FFI) and
   * every non-primop op is a replay barrier (fail-closed). Textually after
   * the op tables so class initialization sees them initialized.
   */
  static final Set<String> HO_REPLAY_SAFE_PRIMOPS = buildHoReplaySafePrimops();

  private static Set<String> buildHoReplaySafePrimops() {
    Set<String> s = new HashSet<>(SCALAR_OPS.keySet());
    s.addAll(ARRAY_READ_RESULT.keySet());
    s.addAll(Set.of("compareByteArrays#", "sizeofMutableByteArray#", "tagToEnum#",
        "dataToTagSmall#", "reallyUnsafePtrEquality#"));
    // Wave 34A: the two-result carry/overflow primops replay exactly
    // (pure inline arithmetic, no mutation or allocation), so they bar
    // no higher-order replay unit.
    s.addAll(Set.of("addIntC#", "subIntC#", "plusWord2#", "subWordC#", "timesWord2#"));
    return Set.copyOf(s);
  }

  /**
   * W24: the declared lane of a case alternative type. Real frontend JSTG
   * carries {@code rep: null} for {@code alg} cases (see {@code Reader}:
   * only {@code prim} rows carry a rep), so an {@code alg} row means a
   * lifted scrutinee by construction (algebraic alternatives scrutinize
   * pointers); {@code poly}/{@code multi} rows stay refused.
   */
  static Rep altRep(CaseE c) {
    if (c.altType() == null) {
      return null;
    }
    if (c.altType().rep() != null) {
      return c.altType().rep();
    }
    if ("alg".equals(c.altType().t())) {
      return Rep.LIFTED;
    }
    return null;
  }

  /** One body scan: purity under the W24/W24b rules. */
  private static final class Scan {
    final Map<String, Closure> all;
    final Map<String, Lifted> lifted;
    final Map<String, String> alias;
    final Map<String, Boolean> pureNow;
    final Function<String, List<Rep>> conFields;
    final Predicate<String> isTupleCon;
    /**
     * W24d: lanes of same-module top-level data values usable as call
     * arguments (static constructors and nullary closures with a lifted
     * result lane, precomputed by the caller from the module document).
     * Kept separate from {@link #all} so static references never become
     * call targets.
     */
    final Map<String, Rep> staticRefs;

    /** W24e: top owner of the node under scan (for scoped alias lookup). */
    String topOwner;

    /**
     * WO-NOFIB-JVMDIRECT-UNLOCK: first-failure refusal label for the current
     * top-level scan (diagnostic only; read by the refusal histogram). {@link
     * #deny} records the first label and returns false, so the innermost
     * specific reason wins and every fail-closed exit maps to exactly one
     * general structural label. Never influences the verdict.
     */
    String refusal;

    /** Record the first refusal label for this scan and return false. */
    boolean deny(String reason) {
      if (refusal == null) {
        refusal = reason;
      }
      return false;
    }

    /**
     * W31: per-node higher-order site sets (identity over the node's own
     * body objects): dynamic calls in tail position, dynamic calls in
     * case-scrutinee position, whether the replay unit is free of replay
     * barriers, and the node's declared result lane (the lane a tail
     * higher-order call carries). Populated by {@link #initHo} once per
     * scanned node.
     */
    Set<App> tailHo = Set.of();
    Set<App> scrutHo = Set.of();
    boolean hoClean = true;
    Rep hoResult;
    /**
     * W31: cached admission flag for this scan (set by the caller, exactly
     * one {@code System.getProperty} per analysis instead of one per call
     * site). The runtime honors the same flag independently.
     */
    boolean hoOn = true;
    /**
     * W31 (M2): expected direction of the innermost case scrutinee under
     * examination (null outside scrutinee examination). Lets the
     * position-blind purity walk admit exactly the scrutinee sites whose
     * lanes match the enclosing case; the case admission re-checks exactly.
     */
    Boolean scrutDir = null;
    /**
     * W31 (M4b): replay-unit barrier per node key (set by the caller from
     * {@link #computeReplayBarriers}): true when any member of the node's
     * replay unit holds a replay-barrier op. Absent keys fail closed.
     */
    Map<String, Boolean> unitBarriers = Map.of();

    /**
     * W34B: {@code LIFTED} formal parameter keys of the closure under scan
     * (set once per node by {@link #initSubterms}). A zero-argument
     * application of such a formal is a subterm projection root.
     */
    Set<String> formalRefKeys = Set.of();

    /**
     * W34B: {@code LIFTED} case-binder keys dominating the current program
     * point (arms of a multi-binder algebraic case over a subterm root
     * extend it; restored on arm exit). A speculative thunk is admitted
     * only when it consumes one subterm while a sibling call consumes a
     * distinct one, which rules out linear spines and scalar generators.
     */
    Set<String> subterms = new HashSet<>();

    /**
     * W34B: per-node subterm entry state: the closure's {@code LIFTED}
     * formals become projection roots and the dominated-subterm set
     * starts empty. Called once per node before {@link #expr}.
     */
    void initSubterms(Closure cl) {
      Set<String> formals = new HashSet<>();
      if (cl.args() != null) {
        for (Binder a : cl.args()) {
          if (a.reps() != null && a.reps().equals(List.of(Rep.LIFTED))) {
            formals.add(a.id().key());
          }
        }
      }
      formalRefKeys = formals;
      subterms = new HashSet<>();
    }

    /**
     * W31: index one node body for higher-order admission. Tail sites
     * replay from the entry arguments; scrutinee sites additionally need
     * a barrier-free replay unit (see {@link #HO_REPLAY_SAFE_PRIMOPS}).
     */
    void initHo(String nodeKey, Closure cl) {
      hoResult = resultRep(cl);
      Set<App> tail = Collections.newSetFromMap(new IdentityHashMap<>());
      collectTailApps(cl.body(), true, tail);
      tailHo = tail;
      Set<App> scrut = Collections.newSetFromMap(new IdentityHashMap<>());
      collectScrutineeApps(cl.body(), scrut);
      scrutHo = scrut;
      hoClean = !unitBarriers.getOrDefault(nodeKey, true);
    }

    /**
     * W31 (M2): whether a higher-order shape agrees with the expected
     * result direction: all word lanes for a word result, all reference
     * lanes for a reference result. Any mix would pick the wrong {@code
     * hoCall*} helper and fail bytecode verification at load, so the
     * mismatch refuses (fail-closed) instead of bouncing at runtime.
     */
    static boolean hoDirectionOk(HoShape sh, boolean wordResult) {
      return wordResult ? sh.nRefs() == 0 : sh.nWords() == 0;
    }

    /** W31 (M2): the node's declared result direction for tail calls. */
    boolean hoResultWord() {
      return hoResult != null && !hoResult.isVoid() && !hoResult.isRef();
    }

    /**
     * W31: the higher-order shape of a dynamic call site, or null when
     * the site is not a devirtualizable call: the function is not a
     * scope-local reference (unknown globals stay
     * refused, exactly like W24), it resolves to a known static target
     * (handled by the fellow-worker path instead, mirroring the emitter's
     * {@code recTarget}/{@code isKnownFunction} exclusion), or any
     * argument lane is void, unadmitted, or outside the helper-backed
     * shapes. This is the one shared shape gate: the commit walk
     * (precomputed {@code hoCommit} sets), the case admission, and the
     * emitter's shape check all agree through it.
     */
    HoShape hoSiteScan(App app, Map<String, Rep> scope) {
      if (!hoOn || app.args() == null || app.args().isEmpty()) {
        return null;
      }
      if (isBignumDirectCall(app.fun()) || isBignumToIntCall(app.fun())
          || isPowImplCall(app.fun()) || isDivZeroCall(app.fun())
          || isOverflowCall(app.fun())
          || isBignumUnaryCall(app.fun()) || isBignumFromWordCall(app.fun())
          || isBignumToWordCall(app.fun()) || isBignumCmpCall(app.fun())
          || isBignumPairCall(app.fun()) || isListIndexCall(app.fun())
          || isSyntheticOnlyCall(app.fun())) {
        return null;
      }
      Rep funRep = scope.get(app.fun().key());
      if (funRep == null || !isAdmittedLane(funRep) || !funRep.isRef()) {
        return null;
      }
      if (all.containsKey(resolve(app.fun().key()))) {
        return null;
      }
      List<Rep> lanes = new ArrayList<>();
      for (Arg a : app.args()) {
        if (isStateToken(a) || argIsVoid(a, scope)) {
          return null;
        }
        Rep r = argRep(a, scope);
        if (r == null) {
          return null;
        }
        lanes.add(r);
      }
      return hoArgShape(lanes);
    }

    /**
     * W31: whether a dynamic call site is admitted as a devirtualized
     * higher-order edge for the given expected result direction: a
     * supported shape whose lanes all match the direction (M2), in tail
     * position carrying the node's declared result lane, or in scrutinee
     * position of a barrier-free replay unit (M4b/V2: the barrier gates
     * tail sites too, since a bounce replays the whole unit). Every other
     * dynamic call refuses the caller, exactly like W24.
     */
    boolean hoAdmitted(App app, Map<String, Rep> scope, boolean wordResult) {
      HoShape sh = hoSiteScan(app, scope);
      if (sh == null || !hoDirectionOk(sh, wordResult)) {
        return false;
      }
      if (tailHo.contains(app)) {
        return hoResult != null && !hoResult.isVoid() && wordResult == !hoResult.isRef();
      }
      return hoClean && scrutHo.contains(app);
    }

    /**
     * W31: position-sensitive admission for the purity walk (which carries
     * no direction): tail sites take the node's declared result lane,
     * scrutinee sites take the enclosing case's lane ({@link #scrutDir},
     * set by {@link #kase} around the scrutinee examination). The case
     * admission re-checks every scrutinee site exactly.
     */
    boolean hoAdmittedRef(App app, Map<String, Rep> scope) {
      if (tailHo.contains(app)) {
        return hoAdmitted(app, scope, hoResultWord());
      }
      if (hoClean && scrutHo.contains(app)) {
        return scrutDir != null && hoAdmitted(app, scope, scrutDir);
      }
      return false;
    }

    /**
     * W28F: whether a top-level candidate can serve as a dynamic
     * higher-order callee: a {@link
     * ghcjvm.rts.JvmDirectSupport#resolveHo} target shape with one to four
     * value lanes (zero to two prefix captures plus one to two remaining
     * call lanes, e.g. {@code f a b x} with arity 3 over {@code W2} plus
     * one word call arg). The remaining call shape is gated at the call
     * site (helper-backed {@code hoCallW}/{@code hoCallWW}/{@code hoCallR}/
     * {@code hoCallRR}); the callee itself may mix word/ref lanes.
     */
    static boolean hoCalleeShape(Closure cl) {
      if (cl == null || cl.args() == null) {
        return false;
      }
      Rep result = resultRep(cl);
      if (result == null || result.isVoid() || !isAdmittedLane(result)) {
        return false;
      }
      int words = 0;
      int refs = 0;
      for (Binder b : cl.args()) {
        if (b.reps() == null || b.reps().size() != 1) {
          return false;
        }
        Rep r = b.reps().get(0);
        if (r == null || r.isVoid() || !isAdmittedLane(r)) {
          return false;
        }
        if (r.isRef()) {
          refs++;
        } else {
          words++;
        }
      }
      int total = words + refs;
      if (total < 1 || total > 4) {
        return false;
      }
      return true;
    }

    Scan(Map<String, Closure> all, Map<String, Lifted> lifted, Map<String, String> alias,
        Map<String, Boolean> pureNow, Function<String, List<Rep>> conFields,
        Predicate<String> isTupleCon, Map<String, Rep> staticRefs) {
      this.all = all;
      this.lifted = lifted;
      this.alias = alias;
      this.pureNow = pureNow;
      this.conFields = conFields;
      this.isTupleCon = isTupleCon;
      this.staticRefs = staticRefs;
    }

    int traceDepth = 0;
    static String traceTarget = System.getProperty("jvmDirect.trace");
    static boolean traceArmed = false;
    String traceNode = "?";

    void trace(Expr e, Map<String, Rep> scope) {
      if (!traceArmed) {
        return;
      }
      StringBuilder sb = new StringBuilder();
      for (int i = 0; i < traceDepth; i++) {
        sb.append("  ");
      }
      if (traceDepth == 0) {
        sb.append("[").append(traceNode).append("] ");
      }
      sb.append(e == null ? "null" : e.getClass().getSimpleName());
      if (e instanceof OpE op && op.op() != null) {
        sb.append(" ").append(op.op().name());
      } else if (e instanceof App app && app.fun() != null) {
        sb.append(" ").append(app.fun().key()).append("/").append(app.args().size());
      } else if (e instanceof LetE l) {
        sb.append(l.rec() ? " rec" : "").append(" n=").append(l.binds().size());
      } else if (e instanceof CaseE c) {
        sb.append(" scrut=")
            .append(c.scrut() == null ? "null" : c.scrut().getClass().getSimpleName());
      }
      System.err.println("W24TRACE " + sb);
    }

    /**
     * W24b: resolve a callee name to its worker node: calls through a
     * lambda-lifted local's binding-site name mean the synthetic worker.
     * W24e: scoped by the scanned node's top owner.
     */
    String resolve(String key) {
      if (topOwner != null) {
        return alias.getOrDefault(scopedLocalKey(topOwner, key), key);
      }
      return alias.getOrDefault(key, key);
    }

    Map<String, Rep> scopeFor(Closure cl) {
      Map<String, Rep> scope = new LinkedHashMap<>();
      for (Binder a : cl.args()) {
        if (isVoidFormal(a)) {
          scope.put(a.id().key(), Rep.VOID);
        } else if (a.reps() != null && a.reps().size() == 1 && isAdmittedLane(a.reps().get(0))) {
          scope.put(a.id().key(), a.reps().get(0));
        }
      }
      return scope;
    }

    Long litWord(Lit l) {
      if (l == null) {
        return null;
      }
      if ("char".equals(l.kind())) {
        try {
          return Long.parseLong(l.value());
        } catch (NumberFormatException e) {
          return null;
        }
      }
      if (!"number".equals(l.kind())) {
        return null;
      }
      try {
        if ("int".equals(l.type()) || "int8".equals(l.type()) || "int16".equals(l.type())
            || "int32".equals(l.type()) || "int64".equals(l.type())) {
          return Long.parseLong(l.value());
        }
        if ("word".equals(l.type()) || "word8".equals(l.type()) || "word16".equals(l.type())
            || "word32".equals(l.type()) || "word64".equals(l.type())) {
          return Long.parseUnsignedLong(l.value());
        }
      } catch (NumberFormatException e) {
        return null;
      }
      return null;
    }

    Rep nullaryOrStaticRefLane(Ident id) {
      List<Rep> fields = conFields.apply(id.key());
      String conKey = conKeyOrNull(id);
      if (fields == null && conKey != null) {
        fields = conFields.apply(conKey);
      }
      if (fields != null && fields.isEmpty() && !isTupleCon.test(id.key())
          && (conKey == null || !isTupleCon.test(conKey))) {
        return Rep.LIFTED;
      }
      return topDataLane(resolve(id.key()));
    }

    Rep argRep(Arg a, Map<String, Rep> scope) {
      if (a instanceof VarArg va) {
        Rep s = scope.get(va.id().key());
        if (s != null) {
          return s;
        }
        // W277-s1b: the exact synthetic absent-sum bottom in value
        // position (an unused unboxed-sum slot) rides the lifted
        // lane as a null reference, mirroring Codegen.staticVal;
        // same-named user bindings keep the fail-closed null lane.
        if (Admission.isAbsentSumBottom(va.id())) {
          return Rep.LIFTED;
        }
        return nullaryOrStaticRefLane(va.id());
      }
      if (a instanceof LitArg la) {
        // W259: the pinned &free function label carries the ADDR lane
        // (a reference field may hold it; word lanes refuse it since
        // ADDR isRef).
        if (isFinalizerFreeLit(la.lit())) {
          return Rep.ADDR;
        }
        return litLane(la.lit());
      }
      return null;
    }

    /**
     * W24d: lane of a same-module top-level nullary data closure passed as
     * a value (a floated literal or CAF such as {@code lvl13 = I# 1#}): its
     * declared result lane when that lane is a reference (the slot holds
     * the object identity either way; the callee peeks and deoptimizes
     * when the cell is not yet WHNF, exactly like a thunk parameter), and
     * null otherwise. Functions (non-empty formals), lifted locals (no
     * closure object exists), unknown keys, and unboxed lanes refuse
     * fail-closed: the emitter can only load object references from the
     * module statics slot.
     */
    Rep topDataLane(String key) {
      if (lifted.containsKey(key)) {
        return null;
      }
      return staticRefs.get(key);
    }

    boolean evalOf(Expr e, Map<String, Rep> scope, Set<String> eval) {
      if (e instanceof LitE || e instanceof OpE || e instanceof ConE) {
        return true;
      }
      if (e instanceof TickE t) {
        return evalOf(t.body(), scope, eval);
      }
      if (e instanceof LetE l) {
        return !l.rec() && evalOf(l.body(), scope, eval);
      }
      if (e instanceof App app && app.args().isEmpty()) {
        String k = app.fun().key();
        if (!scope.containsKey(k)) {
          return false;
        }
        Rep r = scope.get(k);
        return r == null || !r.isRef() || eval.contains(k);
      }
      if (e instanceof App app && all.containsKey(app.fun().key())) {
        Rep r = resultRep(all.get(app.fun().key()));
        if (r == null) {
          return false;
        }
        if (!r.isRef()) {
          return true;
        }
        Closure tc = all.get(app.fun().key());
        return Boolean.TRUE.equals(pureNow.get(app.fun().key())) && rootConE(tc.body());
      }
      return false;
    }

    /**
     * W24b: whether an argument carries the erased state token: a void
     * scope rep or the global {@code void#} (which is never bound).
     */
    boolean argIsVoid(Arg a, Map<String, Rep> scope) {
      if (isStateToken(a)) {
        return true;
      }
      if (a instanceof VarArg va
          && ("(##)".equals(va.id().name()) || "MkSolo#".equals(va.id().name()))) {
        // W24d: the wired unboxed unit as a value reference (GHC passes
        // `(##)` for erased void formals, e.g. a join's state edge). The
        // emitter loads no value for void positions, so nothing is
        // materialized and semantics are unchanged.
        return true;
      }
      if (a instanceof VarArg va) {
        Rep r = scope.get(va.id().key());
        return r != null && r.isVoid();
      }
      return false;
    }

    /**
     * W24b: whether a constructor application is the erased state
     * identity ({@code (##)} or argument-free {@code MkSolo#}): the
     * state value GHC threads implicitly. Carries no JVM value.
     */
    boolean isStateIdentity(ConE c, Map<String, Rep> scope) {
      String n = c.con().name();
      if (!"(##)".equals(n) && !"MkSolo#".equals(n)) {
        return false;
      }
      for (Arg a : c.args()) {
        if (!argIsVoid(a, scope)) {
          return false;
        }
      }
      return true;
    }

    Rep laneOf(Expr e, Map<String, Rep> scope) {
      if (e instanceof LitE le) {
        // W259: the pinned &free function label carries the ADDR lane.
        if (isFinalizerFreeLit(le.lit())) {
          return Rep.ADDR;
        }
        return litLane(le.lit());
      }
      if (e instanceof OpE op) {
        if (op.resultReps() == null || op.resultReps().size() != 1) {
          return null;
        }
        return op.resultReps().get(0);
      }
      if (e instanceof ConE c) {
        if (isStateIdentity(c, scope)) {
          return Rep.VOID;
        }
        return Rep.LIFTED;
      }
      if (e instanceof TickE t) {
        return laneOf(t.body(), scope);
      }
      if (e instanceof LetE l) {
        // W24: thread let-bound lanes into the body (GHC floats strict
        // constructor and primop bindings out of case arms; without this
        // the value lane of `let t = Node ... in case t of ...` is lost
        // and the SCC is wrongly refused).
        // W24b: a let-bound closure that resolved to a lifted worker
        // contributes no lane (its calls resolve through the worker);
        // any other closure RHS refuses the lane.
        Map<String, Rep> inner = new LinkedHashMap<>(scope);
        for (var b : l.binds()) {
          if (b.rhs() instanceof ConRhs) {
            if (b.binder().reps() == null || b.binder().reps().size() != 1
                || b.binder().reps().get(0).isVoid()) {
              return null;
            }
            inner.put(b.binder().id().key(), b.binder().reps().get(0));
          } else if (b.rhs() instanceof Closure
              && topOwner != null
              && alias.containsKey(scopedLocalKey(topOwner, b.binder().id().key()))) {
            continue;
          } else if (!l.rec() && b.rhs() instanceof Closure tc
              && (tc.args() == null || tc.args().isEmpty())
              && "updatable".equals(tc.update())
              && b.binder().reps() != null
              && b.binder().reps().equals(List.of(Rep.LIFTED))
              && Rep.LIFTED.equals(laneOf(tc.body(), inner))) {
            // W34B: a speculative subterm thunk (admission is decided by
            // the purity walk; the lane walk only threads the settled
            // WHNF lane so fellow locals see the bound reference).
            inner.put(b.binder().id().key(), Rep.LIFTED);
          } else {
            return null;
          }
        }
        return laneOf(l.body(), inner);
      }
      if (e instanceof App app && app.args().isEmpty()) {
        if (scope.containsKey(app.fun().key())) {
          return scope.get(app.fun().key());
        }
        Rep sr = nullaryOrStaticRefLane(app.fun());
        if (sr != null) {
          return sr;
        }
      }
      // W31: an admitted higher-order site carries the node's declared
      // result lane (M2: the claimed lane is direction-checked against the
      // node's own result lane, so a site scrutinized under a different
      // case direction carries no lane here; the case admission checks it
      // exactly). Unadmitted dynamic calls have no lane and refuse.
      if (e instanceof App app && hoAdmitted(app, scope, hoResultWord())) {
        return hoResult;
      }
      if (e instanceof App app && all.containsKey(resolve(app.fun().key()))) {
        Rep r = resultRep(all.get(resolve(app.fun().key())));
        // W278-s2c: a multi-lane sibling call carries its carrier
        // reference on the worker stack, so it walks as the lifted
        // lane (joining tuple-ConE tails, which also walk LIFTED).
        if (r == null && isMultiLanes(multiResultLanes(all.get(resolve(app.fun().key()))))) {
          return Rep.LIFTED;
        }
        return r;
      }
      // W28F-2: declared lanes of the admitted external Integer workers
      // (mirrors the register-helper contract in appRef above).
      // Wave 34A: the unary/from-word workers answer lifted Integers,
      // integerToWord# answers a WORD, the comparison workers answer an
      // INT, and $w!! answers the lifted element.
      if (e instanceof App app2) {
        if (isBignumDirectCall(app2.fun()) || isPowImplCall(app2.fun())
            || isBignumUnaryCall(app2.fun()) || isBignumFromWordCall(app2.fun())
            || isListIndexCall(app2.fun())) {
          return Rep.LIFTED;
        }
        if (isBignumToIntCall(app2.fun()) || isBignumCmpCall(app2.fun())) {
          return Rep.INT;
        }
        if (isBignumToWordCall(app2.fun())) {
          return Rep.WORD;
        }
        if ((isDivZeroCall(app2.fun()) || isOverflowCall(app2.fun()))
            && app2.args().isEmpty()) {
          return Rep.LIFTED;
        }
        // W257-01: the absent-sum panic answers whatever the context
        // demands (it never returns); LIFTED agrees with every arm,
        // mirroring the divZeroError bottom edge.
        if (isAbsentSumCall(app2.fun()) && app2.args().isEmpty()) {
          return Rep.LIFTED;
        }
        // W276-s1c: a saturated synthetic-monad call answers the lifted
        // monadic action type (deopt edge; see isSyntheticMonadApp).
        if (isSyntheticMonadApp(app2)) {
          return Rep.LIFTED;
        }
      }
      if (e instanceof CaseE c) {
        if (c.altType() != null && "multi".equals(c.altType().t())) {
          return multiLane(c, scope);
        }
        Rep scrutLane = laneOf(c.scrut(), scope);
        Rep lane = null;
        for (Alt a : c.alts()) {
          // See Note [Guard-absorbed division] (p0-direct-loop-fold): a
          // bottom deopt arm never returns, so it agrees with every lane.
          if (isBottomArm(a)) {
            continue;
          }
          Map<String, Rep> inner = new LinkedHashMap<>(scope);
          // W24: the case binder names the peeked WHNF scrutinee (the
          // emitter guarantees WHNF), so arms returning it keep a lane.
          if (c.binder() != null && c.binder().reps() != null
              && c.binder().reps().size() == 1
              && !c.binder().reps().get(0).isVoid() && scrutLane != null) {
            inner.put(c.binder().id().key(), c.binder().reps().get(0));
          }
          bindAlt(inner, c, a);
          Rep r = laneOf(a.rhs(), inner);
          if (r == null) {
            return null;
          }
          if (lane == null) {
            lane = r;
          } else if (!lane.equals(r)) {
            // W276-s1c: unboxed-sum tags cross INT/WORD on the one long
            // lane (Admission.sameWordLane); sized/reference mismatches
            // still refuse the join.
            if (!Admission.sameWordLane(lane, r)) {
              return null;
            }
          }
        }
        return lane;
      }
      return null;
    }

    private void bindAlt(Map<String, Rep> inner, CaseE c, Alt a) {
      if ("data".equals(a.c()) && a.con() != null && c.scrut() instanceof ConE sc
          && a.con().key().equals(sc.con().key())) {
        for (int i = 0; i < a.binders().size() && i < sc.args().size(); i++) {
          Arg carg = sc.args().get(i);
          Rep cargRep = argRep(carg, inner);
          if (cargRep != null) {
            inner.put(a.binders().get(i).id().key(), cargRep);
          }
        }
        return;
      }
      if (a.binders() != null) {
        List<Rep> fields = null;
        if ("data".equals(a.c()) && a.con() != null) {
          fields = conFields.apply(a.con().key());
        }
        for (int i = 0; i < a.binders().size(); i++) {
          Rep f = (fields != null && i < fields.size()) ? fields.get(i) : null;
          List<Rep> breps = a.binders().get(i).reps();
          if (breps == null || breps.size() != 1 || breps.get(0).isVoid()) {
            continue;
          }
          if (f != null && !f.isVoid() && breps.get(0).isRef() == f.isRef()) {
            inner.put(a.binders().get(i).id().key(), breps.get(0));
          } else if (f == null) {
            inner.put(a.binders().get(i).id().key(), breps.get(0));
          }
        }
      }
    }

    boolean expr(Expr e, Map<String, Rep> scope, Set<String> eval) {
      if (!traceArmed) {
        return exprInner(e, scope, eval);
      }
      trace(e, scope);
      traceDepth++;
      try {
        return exprInner(e, scope, eval);
      } finally {
        traceDepth--;
      }
    }

    boolean exprInner(Expr e, Map<String, Rep> scope, Set<String> eval) {
      if (e instanceof LitE l) {
        // W259: the pinned &free function label rides the ADDR lane
        // (MallocOps.finalizerFreeAddress); every other non-word
        // literal stays refused.
        if (isFinalizerFreeLit(l.lit())) {
          return true;
        }
        if (litWord(l.lit()) == null) {
          return deny("LIT");
        }
        return true;
      }
      if (e instanceof TickE t) {
        return expr(t.body(), scope, eval);
      }
      if (e instanceof ConE c) {
        if (isStateIdentity(c, scope)) {
          return true;
        }
        if (!conApp(c.con().key(), c.args(), scope)) {
          return deny("CON");
        }
        return true;
      }
      if (e instanceof OpE op) {
        if (!primOp(op, scope)) {
          return deny("PRIMOP:" + op.op().name());
        }
        return true;
      }
      if (e instanceof App app) {
        if (!appRef(app, scope, eval)) {
          return deny("APP:" + app.fun().key());
        }
        return true;
      }
      if (e instanceof LetE l) {
        if (!let(l, scope, eval)) {
          return deny("LET");
        }
        return true;
      }
      if (e instanceof CaseE c) {
        if (!kase(c, scope, eval)) {
          return deny("CASE");
        }
        return true;
      }
      return deny("EXPR_KIND");
    }

    boolean conApp(String key, List<Arg> args, Map<String, Rep> scope) {
      List<Rep> fields = conFields.apply(key);
      if (fields == null) {
        // W24b: transparent wired unboxed tuple (Solo#/(##)/(#,#)):
        // no runtime object exists, so the single non-void component
        // rides its own lane; anything else stays refused.
        if (!isTupleCon.test(key)) {
          return deny("CON_FIELDS_UNKNOWN");
        }
        // W278-s2c: a 2-3 component all-word tuple is the scalarized
        // strict-product tail (the emitter packs it into the carrier
        // exactly when the enclosing worker declares multi-lane
        // results, and refuses it otherwise), so the scan admits the
        // shape here and lets the result-lane gates decide.
        int seen = 0;
        boolean allWord = true;
        for (Arg a : args) {
          Rep ar = argRep(a, scope);
          if (ar == null) {
            return deny("CON_TUPLE_ARG");
          }
          if (ar.isVoid()) {
            continue;
          }
          if (!isAdmittedLane(ar)) {
            return deny("CON_TUPLE_SHAPE");
          }
          if (!isWordKind(ar.kind())) {
            allWord = false;
          }
          seen++;
        }
        if (seen == 1) {
          return true;
        }
        return seen >= 2 && seen <= 3 && allWord;
      }
      if (args.size() != fields.size()) {
        return deny("CON_ARITY");
      }
      int words = 0;
      int refs = 0;
      for (int i = 0; i < fields.size(); i++) {
        Rep f = fields.get(i);
        if (f == null || f.isVoid()) {
          return deny("CON_FIELD_VOID");
        }
        // W24b lanes: constructor fields must be admitted value lanes
        // (long-carried words including 64-bit/sub-word, or references).
        if (!isAdmittedLane(f)) {
          return deny("CON_FIELD_LANE");
        }
        Rep a = argRep(args.get(i), scope);
        if (a == null || a.isRef() != f.isRef()) {
          return deny("CON_ARG_LANE");
        }
        if (f.isRef()) {
          refs++;
        } else {
          words++;
        }
      }
      if (!fixedShape(words, refs)) {
        return deny("CON_SHAPE");
      }
      return true;
    }

    private Rep.Kind argKind(Arg a, Map<String, Rep> scope) {
      Rep r = argRep(a, scope);
      return r == null || r.isVoid() ? null : r.kind();
    }

    boolean primOp(OpE op, Map<String, Rep> scope) {
      if (isThreadForeignOp(op)) {
        return threadOp(op, scope);
      }
      // W29V: unsafe-scalar C downcalls sequence by value (and as
      // prim-case scrutinees, which evaluate through the same path).
      if (isDirectUserUnsafeForeignOp(op)) {
        return userUnsafeForeignOp(op, scope);
      }
      if (op.op() == null || !"primop".equals(op.op().k())) {
        // W257-01: Pixel value legs (open-flag consts, stat-mode
        // predicates, fcntl shapes) evaluate inline; deopt labels
        // admit with an abort edge (single-result sites only; void
        // and multi-result sequencing uses the multi-case path).
        // W258-05: the fd/errno value legs (dup/dup2/isatty/lseek64
        // into PosixFdOps, get_errno into RtsErrorAndMonadOps)
        // evaluate inline alongside them; set_errno sequences through
        // the void multi-case path below.
        Function<Arg, Rep> lanes = a -> w257ArgLane(a, scope);
        // W259: the pinned alloc/event/fd value legs (calloc/realloc
        // into MallocOps, lockFile/unlockFile into PosixFdTable, the
        // ZC17/ZC16 fcntl wrappers into PosixFdOps, the event/timer
        // manager and IO-thread stores, and the OFD-lock deopt edge)
        // evaluate inline alongside them; void legs sequence through
        // the multi-case path below.
        return isW257PixelConstOp(op)
            || isW262GetpidOp(op)
            || isW257PixelPredOp(op, lanes)
            || isW257FcntlReadOp(op, lanes)
            || isW257FcntlWriteOp(op, lanes)
            || isW258DupOp(op, lanes)
            || isW258Dup2Op(op, lanes)
            || isW258IsattyOp(op, lanes)
            || isW258Lseek64Op(op, lanes)
            || isW258GetErrnoOp(op)
            || isW259CallocOp(op, lanes)
            || isW259ReallocOp(op, lanes)
            || isW259LockFileOp(op, lanes)
            || isW259UnlockFileOp(op, lanes)
            || isW259FcntlReadOp(op, lanes)
            || isW259FcntlWriteOp(op, lanes)
            || isW259EventManagerStoreOp(op, lanes)
            || isW259IOManagerThreadStoreOp(op, lanes)
            || isW261SetenvOp(op, lanes)
            || isW261UnsetenvOp(op, lanes)
            || isW261CreateAdjustorOp(op, lanes)
            || isW264PollOp(op, lanes)
            || isW264KqueueOp(op, lanes)
            || isW264KeventOp(op, lanes)
            || (isW257DeoptForeignOp(op)
                && op.resultReps() != null && op.resultReps().size() == 1)
            || isW259FcntlOfdLockOp(op, lanes);
      }
      String name = op.op().name();
      if (ARRAY_READ_RESULT.containsKey(name)) {
        return arrayOp(op, scope, name);
      }
      if (STATE_OPS.containsKey(name)) {
        return stateOp(op, scope, name);
      }
      if (ADDR_PURE_OPS.containsKey(name)) {
        return addrPureOp(op, scope, name);
      }
      if (isTouchOp(name)) {
        return touchOp(op, scope);
      }
      if (isMbaContentsOp(name)) {
        return mbaContentsOp(op, scope);
      }
      if ("reallyUnsafePtrEquality#".equals(name)
          || "reallyUnsafePtrEqualityUpToTag#".equals(name)) {
        // W258-05: the tag-ignoring twin shares the ptrEq gate exactly
        // (the JVM has no GC tag bits, so masking is the identity; the
        // emitter routes it through ClosurePtrOps).
        return ptrEqOp(op, scope);
      }
      if ("aToWord#".equals(name)) {
        return ptrWordOp(op, scope);
      }
      if ("addrToWord#".equals(name)) {
        return addrWordOp(op, scope);
      }
      if ("wordToAddr#".equals(name)) {
        return wordAddrOp(op, scope);
      }
      if ("tagToEnum#".equals(name) || "dataToTagSmall#".equals(name)) {
        return tagOp(op, scope, name);
      }
      SDef def = SCALAR_OPS.get(name);
      if (def == null) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || res.kind() != def.out()) {
        return false;
      }
      if (op.args() == null) {
        return false;
      }
      return switch (def.cat()) {
        case BINARY, CMP, UCMP, DIV -> op.args().size() == 2
            && argKind(op.args().get(0), scope) == def.in0()
            && argKind(op.args().get(1), scope) == def.in1();
        case SHIFT -> op.args().size() == 2
            && argKind(op.args().get(0), scope) == def.in0()
            && argKind(op.args().get(1), scope) == Rep.Kind.INT;
        case CONV, NEGNOT, BITOP -> op.args().size() == 1
            && argKind(op.args().get(0), scope) == def.in0();
      };
    }

    /**
     * W28E: admit {@code reallyUnsafePtrEquality#}: two reference arguments
     * ({@code LIFTED} or {@code UNLIFTED} lanes; raw closure identity, so
     * thunks compare by reference and are never entered or unwrapped) with
     * a single {@code INT} result ({@code 1} for identical references,
     * {@code 0} otherwise). GHC STG tests raw pointer identity without
     * evaluating or peeking indirections and falls through to normal
     * evaluation and structural comparison on {@code 0}, so the raw {@code
     * if_acmpeq} emission below is exactly the STG meaning. Pure reference
     * comparison (zero mutation, deterministic), hence also a member of
     * {@link #HO_REPLAY_SAFE_PRIMOPS}.
     */
    boolean ptrEqOp(OpE op, Map<String, Rep> scope) {
      if (op.args() == null || op.args().size() != 2) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || res.kind() != Rep.Kind.INT) {
        return false;
      }
      for (Arg a : op.args()) {
        Rep r = argRep(a, scope);
        if (r == null || !r.isRef()
            || (r.kind() != Rep.Kind.LIFTED && r.kind() != Rep.Kind.UNLIFTED)) {
          return false;
        }
      }
      return true;
    }

    /**
     * W258-05: admit {@code aToWord#}: one lifted/unlifted reference
     * argument (never entered or unwrapped; the identity word is a
     * property of the closure reference) with a single {@code WORD}
     * result. Synchronous, non-suspending, errno-free; the RTS
     * handle-table traffic is administrative (weak keys, bounded by
     * the live set, INV-HEAP-005). Non-closure carriers throw the RTS
     * {@code REFUSED} loudly (fail-closed).
     */
    boolean ptrWordOp(OpE op, Map<String, Rep> scope) {
      if (op.args() == null || op.args().size() != 1) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || res.kind() != Rep.Kind.WORD) {
        return false;
      }
      Rep r = argRep(op.args().get(0), scope);
      if (r == null || !r.isRef()
          || (r.kind() != Rep.Kind.LIFTED && r.kind() != Rep.Kind.UNLIFTED)) {
        return false;
      }
      return true;
    }

    /**
     * W258-05: admit {@code addrToWord#}: one {@code ADDR} reference
     * argument with a single {@code WORD} result. The emitter
     * checkcasts to {@code Addr} and routes through {@code
     * ClosurePtrOps.addrToWord}: PURE answers its token, NATIVE its
     * absolute address; MANAGED/STATIC carriers refuse loudly (no
     * fabricated machine bits), fail-closed.
     */
    boolean addrWordOp(OpE op, Map<String, Rep> scope) {
      if (op.args() == null || op.args().size() != 1) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || res.kind() != Rep.Kind.WORD) {
        return false;
      }
      return argKind(op.args().get(0), scope) == Rep.Kind.ADDR;
    }

    /**
     * W258-05: admit {@code wordToAddr#}: one long-carried word
     * argument with a single {@code ADDR} result. Total: every word
     * mints a PURE token address (never native, never managed), so the
     * leg never faults and never conjures memory.
     */
    boolean wordAddrOp(OpE op, Map<String, Rep> scope) {
      if (op.args() == null || op.args().size() != 1) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || res.kind() != Rep.Kind.ADDR) {
        return false;
      }
      Rep r = argRep(op.args().get(0), scope);
      return r != null && !r.isVoid() && !r.isRef();
    }

    /**
     * W24: admit a read-only array primop: the array argument must be a
     * reference lane (peeked at runtime), the index (when present) an
     * {@code INT} lane, and the declared result exactly the tabled kind.
     * Writes, freezes, copies, and CAS have state operands or multiple
     * results and never reach this table (fail-closed).
     */
    boolean arrayOp(OpE op, Map<String, Rep> scope, String name) {
      Rep want = ARRAY_READ_RESULT.get(name);
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || !res.equals(want)) {
        return false;
      }
      if (op.args() == null) {
        return false;
      }
      boolean sized = name.startsWith("sizeof");
      if (sized) {
        if (op.args().size() != 1) {
          return false;
        }
      } else {
        if (op.args().size() != 2) {
          return false;
        }
        if (argKind(op.args().get(1), scope) != Rep.Kind.INT) {
          return false;
        }
      }
      Rep arr = argRep(op.args().get(0), scope);
      return arr != null && arr.isRef();
    }

    /**
     * W24b: admit a state-threaded primop: every non-state argument must
     * match its tabled lane exactly (reference lanes are peeked at
     * runtime; state positions accept the erased token only), and the
     * declared results must equal the tabled non-state components.
     * Sequencing happens through a {@code multi} case, never by value.
     */
    boolean stateOp(OpE op, Map<String, Rep> scope, String name) {
      StateDef def = STATE_OPS.get(name);
      if (def == null || op.args() == null) {
        return false;
      }
      // W29V: the atomic MutableByteArray# rows are W29V additions
      // (committed on).
      if (op.resultReps() == null || !op.resultReps().equals(def.results())) {
        return false;
      }
      if (op.args().size() != def.args().size()) {
        return false;
      }
      for (int i = 0; i < def.args().size(); i++) {
        Rep want = def.args().get(i);
        if (want.isVoid()) {
          if (!argIsVoid(op.args().get(i), scope)) {
            return false;
          }
          continue;
        }
        Rep got = argRep(op.args().get(i), scope);
        if (got == null || !got.equals(want)) {
          return false;
        }
      }
      return true;
    }

    /**
     * W28G: admit a pure {@code Addr#} primop: both operands match their
     * tabled lanes exactly (reference lanes are peeked at runtime; the
     * {@code Addr} object itself is never a thunk, so the peek is a
     * no-op that aborts only on a missing local), and the declared
     * result equals the tabled kind.
     */
    boolean addrPureOp(OpE op, Map<String, Rep> scope, String name) {
      ADef def = ADDR_PURE_OPS.get(name);
      if (def == null || op.args() == null || op.args().size() != 2) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || res.kind() != def.out()) {
        return false;
      }
      return argKind(op.args().get(0), scope) == def.in0()
          && argKind(op.args().get(1), scope) == def.in1();
    }

    /**
     * W28G: admit {@code touch#}: the first argument is any non-void
     * reference lane (the keep-alive is rep-polymorphic in the
     * frontend), the second the erased state token; no results. The RTS
     * fence helper never runs user code and never throws, so the edge
     * is total exactly like the eager lowering.
     */
    boolean touchOp(OpE op, Map<String, Rep> scope) {
      if (op.args() == null || op.args().size() != 2) {
        return false;
      }
      if (op.resultReps() == null || !op.resultReps().isEmpty()) {
        return false;
      }
      Rep got = argRep(op.args().get(0), scope);
      if (got == null || got.isVoid() || !got.isRef()) {
        return false;
      }
      return argIsVoid(op.args().get(1), scope);
    }

    /**
     * W28G: admit {@code mutableByteArrayContents#}: one reference-lane
     * array argument to one {@code ADDR} lane, no state positions. The
     * RTS helper owns pinned/mutable validation exactly like the eager
     * family, so the edge is pure with identical refusal behavior.
     */
    boolean mbaContentsOp(OpE op, Map<String, Rep> scope) {
      if (op.args() == null || op.args().size() != 1) {
        return false;
      }
      if (op.resultReps() == null || !op.resultReps().equals(List.of(Rep.ADDR))) {
        return false;
      }
      Rep arr = argRep(op.args().get(0), scope);
      return arr != null && arr.isRef();
    }

    /**
     * W29G: admit a pure RTS {@code ThreadId#} foreign op: every reference
     * argument is an {@code UNLIFTED} lane (peeked at runtime; the second
     * peek runs on an empty operand stack, see the emitter), an optional
     * trailing argument is the erased state token only, and the declared
     * result is exactly one scalar word/int lane. Sequencing happens
     * through a {@code multi} case over {@code MkSolo#}, never by value.
     */
    boolean threadOp(OpE op, Map<String, Rep> scope) {
      if (!isThreadForeignOp(op)) {
        return false;
      }
      boolean two = !"rts_getThreadId".equals(op.op().name());
      int refs = two ? 2 : 1;
      for (int i = 0; i < refs; i++) {
        Rep got = argRep(op.args().get(i), scope);
        if (got == null || got.kind() != Rep.Kind.UNLIFTED) {
          return false;
        }
      }
      for (int i = refs; i < op.args().size(); i++) {
        if (!argIsVoid(op.args().get(i), scope)) {
          return false;
        }
      }
      return true;
    }

    /**
     * W29V: admit a {@code $jvmDirect} unsafe-scalar downcall: the static
     * {@link #isDirectUserUnsafeForeignOp} shape plus scope-resolved
     * argument lanes. Every leading argument is an unboxed scalar lane
     * whose {@code Admission.userFfiRepName} passes {@code
     * Codegen.isIndyWordRep} (no {@code addr}/{@code ref}/{@code
     * float}/{@code double}); the trailing argument is the erased state
     * token (a scope-void formal, the global {@code void#}, or the global
     * {@code realWorld#}, all of which carry no value and which the
     * emitter skips). Value positions require the single scalar result;
     * {@code void} results sequence through {@code multi} only (see {@link
     * #userForeignVoidCase}).
     */
    boolean userUnsafeForeignOp(OpE op, Map<String, Rep> scope) {
      if (!isDirectUserUnsafeForeignOp(op)) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      return userUnsafeForeignLanes(op, scope);
    }

    /**
     * W29V: scope-resolved argument lanes of an unsafe-scalar downcall
     * (shared by the value and both {@code multi} shapes): every leading
     * argument an unboxed scalar-indy lane, the trailing argument the
     * erased state token.
     */
    boolean userUnsafeForeignLanes(OpE op, Map<String, Rep> scope) {
      int n = op.args().size() - 1;
      if (!isErasedStateArg(op.args().get(n), scope)) {
        return false;
      }
      for (int i = 0; i < n; i++) {
        Rep got = argRep(op.args().get(i), scope);
        if (got == null || got.isVoid() || got.isRef()
            || !Codegen.isIndyWordRep(Admission.userFfiRepName(got))) {
          return false;
        }
      }
      return true;
    }

    /**
     * W29V: whether an argument is the erased state token: the scope-void
     * and global {@code void#} forms (see {@link #argIsVoid} and {@link
     * #isStateToken}), plus the global {@code realWorld#} the real
     * frontend threads as the trailing foreign-call token (same module
     * check, carries no value, skipped by the emitter exactly like
     * {@code void#}).
     */
    boolean isErasedStateArg(Arg a, Map<String, Rep> scope) {
      if (argIsVoid(a, scope) || isStateToken(a)) {
        return true;
      }
      if (a instanceof VarArg va) {
        var id = va.id();
        if ("realWorld#".equals(id.name())
            && ("GHC.Internal.Prim".equals(id.module()) || "GHC.Prim".equals(id.module()))) {
          return true;
        }
      }
      return false;
    }

    /**
     * W24b: admit enumeration tag primops. {@code tagToEnum#} lowers one
     * {@code INT} tag to the lifted enum constructor named by the op's
     * result tycon (the emitter tableswitches over the densified tags and
     * aborts out of range, so the eager machine raises exactly).
     * {@code dataToTagSmall#} reads one reference scrutinee's inline tag
     * (the emitter peeks and aborts on unevaluated thunks).
     */
    boolean tagOp(OpE op, Map<String, Rep> scope, String name) {
      if (op.args() == null || op.args().size() != 1) {
        return false;
      }
      if ("tagToEnum#".equals(name)) {
        if (op.resultReps() == null || !op.resultReps().equals(List.of(Rep.LIFTED))) {
          return false;
        }
        if (op.resultTycon() == null) {
          return false;
        }
        return argKind(op.args().get(0), scope) == Rep.Kind.INT;
      }
      if (op.resultReps() == null || !op.resultReps().equals(List.of(Rep.INT))) {
        return false;
      }
      Rep got = argRep(op.args().get(0), scope);
      return got != null && got.isRef();
    }

    /**
     * W28F-2: argument lanes of an admitted external Integer worker: every
     * argument is an atomic lifted {@code Integer} reference (exactly the
     * shape the register helpers peek). Anything else refuses fail-closed.
     */
    boolean bignumDirectArgs(App app, Map<String, Rep> scope) {
      if (isBignumToIntCall(app.fun())) {
        return bignumUnaryRefArgs(app, scope);
      }
      return bignumBinaryRefArgs(app, scope);
    }

    /**
     * Wave 34A: argument lanes of an admitted binary lifted worker (two
     * lifted {@code Integer} references, exactly the shape the register
     * helpers peek). Anything else refuses fail-closed.
     */
    boolean bignumBinaryRefArgs(App app, Map<String, Rep> scope) {
      if (app.args() == null || app.args().size() != 2) {
        if (traceArmed) {
          System.err.println("W24WHY bignum " + app.fun().name() + " arity got="
              + (app.args() == null ? -1 : app.args().size()) + " want=2");
        }
        return false;
      }
      for (int i = 0; i < 2; i++) {
        Arg a = app.args().get(i);
        if (!(a instanceof VarArg)) {
          if (traceArmed) {
            System.err.println("W24WHY bignum " + app.fun().name() + " arg" + i + " non-var");
          }
          return false;
        }
        Rep r = argRep(a, scope);
        if (r == null || r.kind() != Rep.Kind.LIFTED) {
          if (traceArmed) {
            System.err.println("W24WHY bignum " + app.fun().name() + " arg" + i + " lane=" + r);
          }
          return false;
        }
      }
      return true;
    }

    /**
     * Wave 34A: argument lanes of an admitted unary lifted worker (one
     * lifted {@code Integer} reference). Anything else refuses
     * fail-closed.
     */
    boolean bignumUnaryRefArgs(App app, Map<String, Rep> scope) {
      if (app.args() == null || app.args().size() != 1) {
        if (traceArmed) {
          System.err.println("W24WHY bignum " + app.fun().name() + " arity got="
              + (app.args() == null ? -1 : app.args().size()) + " want=1");
        }
        return false;
      }
      Arg a = app.args().get(0);
      if (!(a instanceof VarArg)) {
        if (traceArmed) {
          System.err.println("W24WHY bignum " + app.fun().name() + " arg0 non-var");
        }
        return false;
      }
      Rep r = argRep(a, scope);
      if (r == null || r.kind() != Rep.Kind.LIFTED) {
        if (traceArmed) {
          System.err.println("W24WHY bignum " + app.fun().name() + " arg0 lane=" + r);
        }
        return false;
      }
      return true;
    }

    /**
     * Wave 34A: argument lanes of an admitted {@code integerFromWord#}
     * worker: one non-ref word/int argument (an already-bound formal or
     * a numeric literal; {@code Word#} is unsigned, so this lane is
     * deliberately distinct from the signed {@code IS} word environment).
     * Anything else refuses fail-closed.
     */
    boolean bignumFromWordArgs(App app, Map<String, Rep> scope) {
      if (app.args() == null || app.args().size() != 1) {
        return false;
      }
      Arg a = app.args().get(0);
      if (a instanceof LitArg lit && lit.lit() != null
          && "number".equals(lit.lit().kind())) {
        return true;
      }
      if (!(a instanceof VarArg)) {
        return false;
      }
      Rep r = argRep(a, scope);
      return r != null && !r.isRef() && !r.isVoid();
    }

    /**
     * Wave 34A: argument lanes of an admitted {@code GHC.Internal.List.$w!!}
     * worker: the error thunk (a lifted reference, or a lifted
     * nullary/static reference such as a top-level error CAF), the spine
     * (a lifted reference), and the index (a numeric literal or a
     * non-ref, non-void word/int lane). The result lane is lifted.
     * Anything else refuses fail-closed.
     */
    boolean listIndexArgs(App app, Map<String, Rep> scope) {
      if (app.args() == null || app.args().size() != 3) {
        return false;
      }
      Arg a0 = app.args().get(0);
      if (!(a0 instanceof VarArg va0)) {
        return false;
      }
      Rep r0 = argRep(a0, scope);
      boolean ok0 = r0 != null && r0.kind() == Rep.Kind.LIFTED;
      if (!ok0) {
        Rep sr = nullaryOrStaticRefLane(va0.id());
        ok0 = sr != null && sr.kind() == Rep.Kind.LIFTED;
      }
      if (!ok0) {
        return false;
      }
      Arg a1 = app.args().get(1);
      if (!(a1 instanceof VarArg)) {
        return false;
      }
      Rep r1 = argRep(a1, scope);
      if (r1 == null || r1.kind() != Rep.Kind.LIFTED) {
        return false;
      }
      Arg a2 = app.args().get(2);
      if (a2 instanceof LitArg lit && lit.lit() != null
          && "number".equals(lit.lit().kind())) {
        return true;
      }
      if (!(a2 instanceof VarArg)) {
        return false;
      }
      Rep r2 = argRep(a2, scope);
      return r2 != null && !r2.isRef() && !r2.isVoid();
    }

    /**
     * W28F: argument lanes of an admitted {@code $w$spowImpl1}/
     * {@code $w$spowImpl} worker: a lifted {@code Integer} base plus a
     * word-lane {@code Int#} exponent (already-bound formal or literal).
     * Anything else refuses fail-closed.
     *
     * <p>W34AZ: the lifted-exponent {@code powImpl_$spowImpl2}
     * ({@code (Integer, Integer) -> Integer}) takes two lifted
     * {@code Integer} references instead; that shape is accepted only for
     * exactly that worker (fail-closed otherwise).
     */
    boolean powImplArgs(App app, Map<String, Rep> scope) {
      if (app.args() == null || app.args().size() != 2) {
        return false;
      }
      Arg base = app.args().get(0);
      if (!(base instanceof VarArg)) {
        return false;
      }
      Rep rb = argRep(base, scope);
      if (rb == null || rb.kind() != Rep.Kind.LIFTED) {
        return false;
      }
      Arg exp = app.args().get(1);
      if (app.fun() != null && "powImpl_$spowImpl2".equals(app.fun().name())) {
        if (!(exp instanceof VarArg)) {
          return false;
        }
        Rep re = argRep(exp, scope);
        return re != null && re.kind() == Rep.Kind.LIFTED;
      }
      if (exp instanceof LitArg lit && lit.lit() != null
          && "number".equals(lit.lit().kind())) {
        return true;
      }
      if (!(exp instanceof VarArg)) {
        return false;
      }
      Rep re = argRep(exp, scope);
      return re != null && !re.isRef() && !re.isVoid();
    }

    boolean appRef(App app, Map<String, Rep> scope, Set<String> eval) {
      // W28F-2: admitted external Integer workers (pure by the register
      // helper contract) and the divZeroError deopt edge.
      if (isBignumDirectCall(app.fun()) || isBignumToIntCall(app.fun())) {
        return bignumDirectArgs(app, scope);
      }
      // Wave 34A: the unary, from-word, to-word, comparison, and list
      // indexing workers (pure by the register-helper contract). The
      // two-result pair workers never reach here: they appear only as
      // multi-case scrutinees.
      if (isBignumUnaryCall(app.fun()) || isBignumToWordCall(app.fun())) {
        return bignumUnaryRefArgs(app, scope);
      }
      if (isBignumFromWordCall(app.fun())) {
        return bignumFromWordArgs(app, scope);
      }
      if (isBignumCmpCall(app.fun())) {
        return bignumBinaryRefArgs(app, scope);
      }
      if (isListIndexCall(app.fun())) {
        return listIndexArgs(app, scope);
      }
      if (isPowImplCall(app.fun())) {
        return powImplArgs(app, scope);
      }
      if (isDivZeroCall(app.fun()) || isOverflowCall(app.fun())) {
        return app.args().isEmpty();
      }
      // W257-01: the absent-sum-field panic is a deopt edge with a
      // lifted lane (a cold raise the emitter aborts before, so the
      // eager machine raises exactly, mirroring divZeroError).
      if (isAbsentSumCall(app.fun())) {
        return app.args().isEmpty();
      }
      // W276-s1c: a saturated synthetic-monad call is a deopt edge
      // (abort before the site; the eager path owns the synthetic leg).
      // Under-saturated or lane-less shapes stay refused as before.
      if (isSyntheticMonadApp(app)) {
        for (Arg a : app.args()) {
          Rep r = argRep(a, scope);
          if (r == null || !isAdmittedLane(r)) {
            return deny("APP_SYNTH_MONAD_ARG");
          }
        }
        return true;
      }
      // W31: dynamic higher-order calls admitted as bounce edges (the
      // emitter resolves the target before the loop head for invariant
      // formals, at the site otherwise; a miss or abort replays from the
      // entry arguments through the explicit-stack fallback). Unknown
      // globals, unsupported shapes, lane/direction mismatches (M2), and
      // replay-unit barriers (M4b, tail sites included per V2) still
      // refuse, exactly like W24.
      if (hoAdmittedRef(app, scope)) {
        return true;
      }
      String key = resolve(app.fun().key());
      if (scope.containsKey(key)) {
        if (traceArmed) {
          System.err.println("W24WHY app " + key + " scope-hit empty=" + app.args().isEmpty());
        }
        return app.args().isEmpty();
      }
      if (app.args().isEmpty() && nullaryOrStaticRefLane(app.fun()) != null) {
        return true;
      }
      Closure tc = all.get(key);
      if (tc == null) {
        if (traceArmed) {
          System.err.println("W24WHY app " + key + " unknown-callee");
        }
        return deny("APP_UNKNOWN_TARGET");
      }
      List<Binder> formals = tc.args();
      if (app.args().size() != formals.size()) {
        if (traceArmed) {
          System.err.println("W24WHY app " + key + " arity got=" + app.args().size()
              + " want=" + formals.size());
        }
        return deny("APP_ARITY");
      }
      for (int i = 0; i < formals.size(); i++) {
        Binder f = formals.get(i);
        if (isVoidFormal(f)) {
          if (!argIsVoid(app.args().get(i), scope)) {
            if (traceArmed) {
              System.err.println("W24WHY app " + key + " arg" + i + " non-void-for-void");
            }
            return deny("APP_VOID_MISMATCH");
          }
          continue;
        }
        if (f.reps() == null || f.reps().size() != 1 || !isAdmittedLane(f.reps().get(0))) {
          if (traceArmed) {
            System.err.println("W24WHY app " + key + " formal" + i + " bad-reps=" + f.reps());
          }
          return deny("APP_FORMAL_LANE");
        }
        Rep want = f.reps().get(0);
        Rep got = argRep(app.args().get(i), scope);
        // W281-s1b: unboxed-sum tag/slot args cross INT/WORD between a
        // fellow (nested) worker's call site and its formals (Int# tag
        // lit/binder into a Word# tag formal, Word# payload into an Int#
        // slot); both ride the one long lane at emission (loadArg), so
        // Admission.sameWordLane is the exact agreement test here, as
        // at the declared-lane gate above. Sized/reference crossings
        // still refuse APP_ARG_LANE.
        if (got == null || !Admission.sameWordLane(got, want)) {
          if (traceArmed) {
            System.err.println("W24WHY app " + key + " arg" + i + " got=" + got + " want=" + want);
          }
          return deny("APP_ARG_LANE");
        }
      }
      boolean ok = Boolean.TRUE.equals(pureNow.get(key));
      if (!ok && lifted.containsKey(key)) {
        // W24d: a fellow lifted worker that stays unadmitted (a join
        // holding a lazy thunk, an over-wide join, ...) is a deopt edge,
        // not poison. Argument lanes above are already proved, and the
        // emitter bounces calls without a worker target to the eager
        // machine (deoptCall via isKnownFunction), so the caller still
        // runs direct and only that edge re-executes eagerly. This keeps
        // shape-clean loops (bytearray fill/checksum $wgo1) admitted
        // while their thunk-holding dispatch joins stay eager.
        if (traceArmed) {
          System.err.println("W24WHY app " + key + " fellow-deopt-edge");
        }
        return true;
      }
      if (!ok) {
        if (traceArmed) {
          System.err.println("W24WHY app " + key + " callee-impure");
        }
        return deny("APP_CALLEE_IMPURE");
      }
      return true;
    }

    /**
     * W34B: whether an expression tree contains a nested {@code Closure}
     * right-hand side. Speculative thunks must be first-order bodies (a
     * single application spine over constructors, primops, and fellow
     * calls); anything closing over a nested function stays eager.
     */
    static boolean hasNestedClosure(Expr e) {
      if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure) {
            return true;
          }
        }
        return hasNestedClosure(l.body());
      }
      if (e instanceof CaseE c) {
        if (hasNestedClosure(c.scrut())) {
          return true;
        }
        for (Alt a : c.alts()) {
          if (hasNestedClosure(a.rhs())) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof TickE t) {
        return hasNestedClosure(t.body());
      }
      return false;
    }

    /**
     * W34B: every application in an expression tree, without descending
     * into nested {@code Closure} right-hand sides (those are separate
     * scopes; their calls belong to their own node, never to the thunk
     * or sibling under examination).
     */
    static void collectThunkApps(Expr e, List<App> out) {
      if (e instanceof App app) {
        out.add(app);
        return;
      }
      if (e instanceof TickE t) {
        collectThunkApps(t.body(), out);
        return;
      }
      if (e instanceof LetE l) {
        collectThunkApps(l.body(), out);
        return;
      }
      if (e instanceof CaseE c) {
        collectThunkApps(c.scrut(), out);
        for (Alt a : c.alts()) {
          collectThunkApps(a.rhs(), out);
        }
      }
    }

    /**
     * W34B: extend the dominated-subterm set for one algebraic arm: when
     * the case scrutinizes a reference by projecting a subterm root (a
     * zero-argument application of a {@code LIFTED} formal or of an
     * already-dominated subterm), every {@code LIFTED} binder of a
     * multi-binder data alternative is itself a subterm on that arm path.
     * Single-binder wrappers (unboxings, newtypes) project nothing, so
     * they extend nothing.
     */
    void trackSubtermBinders(CaseE c, Rep scrutRep, Alt a) {
      if (scrutRep == null || !scrutRep.isRef()) {
        return;
      }
      if (!(c.scrut() instanceof App sapp) || sapp.args() == null
          || !sapp.args().isEmpty()) {
        return;
      }
      String scrutKey = sapp.fun().key();
      if (!formalRefKeys.contains(scrutKey) && !subterms.contains(scrutKey)) {
        return;
      }
      if (!"data".equals(a.c()) || a.binders() == null) {
        return;
      }
      int lifted = 0;
      for (Binder b : a.binders()) {
        if (b.reps() != null && b.reps().equals(List.of(Rep.LIFTED))) {
          lifted++;
        }
      }
      if (lifted < 2) {
        return;
      }
      for (Binder b : a.binders()) {
        if (b.reps() != null && b.reps().equals(List.of(Rep.LIFTED))) {
          subterms.add(b.id().key());
        }
      }
    }

    /**
     * W34B: the multi-branch structural-subterm gate. A binding in a
     * non-recursive {@code LetE} whose right-hand side is a zero-argument
     * {@code updatable} closure over a single {@code LIFTED} result is
     * admitted as an inline speculative subterm thunk iff every clause
     * holds: first-order body, pure with a {@code LIFTED} lane, at least
     * one fellow call consuming a dominated subterm, a sibling call in
     * the let body consuming a <em>distinct</em> dominated subterm, and
     * no dynamic higher-order call (those have no value-position emitter
     * path). The distinct-sibling rule admits binary/multi-way folds
     * (each branch consumes its own subterm) while refusing linear
     * spines ({@code ++}, {@code map}) and scalar generators.
     */
    boolean isAdmittedSubtermThunk(LetE l, Bind b, Closure tc, Map<String, Rep> scope,
        Set<String> eval) {
      if (l.rec()) {
        return false;
      }
      if (tc.args() != null && !tc.args().isEmpty()) {
        return false;
      }
      if (!"updatable".equals(tc.update())) {
        return false;
      }
      if (b.binder().reps() == null || !b.binder().reps().equals(List.of(Rep.LIFTED))) {
        return false;
      }
      if (tc.typeReps() != null && !tc.typeReps().isEmpty()
          && !tc.typeReps().equals(List.of(Rep.LIFTED))) {
        return false;
      }
      if (hasNestedClosure(tc.body())) {
        return false;
      }
      Map<String, Rep> checkScope = new LinkedHashMap<>(scope);
      Set<String> checkEval = new HashSet<>(eval);
      if (!expr(tc.body(), checkScope, checkEval)) {
        return false;
      }
      if (!Rep.LIFTED.equals(laneOf(tc.body(), scope))) {
        return false;
      }
      List<App> tcApps = new ArrayList<>();
      collectThunkApps(tc.body(), tcApps);
      List<App> fellow = new ArrayList<>();
      for (App app : tcApps) {
        String rk = resolve(app.fun().key());
        if (!all.containsKey(rk)) {
          continue;
        }
        fellow.add(app);
      }
      if (fellow.isEmpty()) {
        return false;
      }
      Set<String> usedSubterms = new HashSet<>();
      for (App app : fellow) {
        boolean consumes = false;
        if (app.args() != null) {
          for (Arg a : app.args()) {
            if (a instanceof VarArg va && subterms.contains(va.id().key())) {
              consumes = true;
              usedSubterms.add(va.id().key());
            }
          }
        }
        if (!consumes) {
          return false;
        }
        if (app.args() != null && !app.args().isEmpty() && hoAdmittedRef(app, checkScope)) {
          return false;
        }
      }
      List<App> sibApps = new ArrayList<>();
      collectThunkApps(l.body(), sibApps);
      for (App app : sibApps) {
        if (app.args() == null || app.args().isEmpty()) {
          continue;
        }
        if (!all.containsKey(resolve(app.fun().key()))) {
          continue;
        }
        for (Arg a : app.args()) {
          if (a instanceof VarArg va && subterms.contains(va.id().key())
              && !usedSubterms.contains(va.id().key())) {
            return true;
          }
        }
      }
      return false;
    }

    boolean let(LetE l, Map<String, Rep> scope, Set<String> eval) {
      // W275 knot-tying: a recursive group scopes every constructor
      // binder before any member RHS is checked, so a self/back-edge
      // argument (repeat's xs = x : xs, cycle's mutual Cons cells)
      // resolves its lane instead of denying LET_CON. The emitter
      // pre-registers a link holder per binder and publishes each Con
      // into it, so the back-edge field never loads an absent local.
      // Non-recursive groups keep the sequential scope exactly.
      if (l.rec()) {
        for (var b : l.binds()) {
          if (b.rhs() instanceof ConRhs) {
            if (b.binder().reps() == null || b.binder().reps().size() != 1
                || b.binder().reps().get(0).isVoid()
                || !b.binder().reps().get(0).isRef()) {
              return deny("LET_BINDER");
            }
            scope.put(b.binder().id().key(), b.binder().reps().get(0));
          }
        }
      }
      for (var b : l.binds()) {
        // W24: JSTG let bindings are constructors or closures ({@code Rhs
        // = Closure | ConRhs}); strict primop results float as
        // single-use case scrutinees instead, which the worker covers.
        if (b.rhs() instanceof ConRhs cr) {
          if (!conApp(cr.con().key(), cr.args(), scope)) {
            return deny("LET_CON");
          }
          if (b.binder().reps() == null || b.binder().reps().size() != 1
              || b.binder().reps().get(0).isVoid()
              || !b.binder().reps().get(0).isRef()) {
            return deny("LET_BINDER");
          }
          scope.put(b.binder().id().key(), b.binder().reps().get(0));
          eval.add(b.binder().id().key());
        } else if (b.rhs() instanceof Closure
            && topOwner != null
            && alias.containsKey(scopedLocalKey(topOwner, b.binder().id().key()))) {
          // W24b: a lambda-lifted loop/helper. Its body is checked as its
          // own node; calls resolve through the worker, so the name takes
          // no scope slot here.
          continue;
        } else if (b.rhs() instanceof Closure tc
            && isAdmittedSubtermThunk(l, b, tc, scope, eval)) {
          // W34B: an admitted speculative subterm thunk. The emitter
          // evaluates the body inline and settles WHNF (unwrap plus a
          // peek-abort for an unevaluated indirection), so the local is
          // guaranteed evaluated exactly like a constructor binding.
          scope.put(b.binder().id().key(), Rep.LIFTED);
          eval.add(b.binder().id().key());
        } else {
          return deny("LET_CLOSURE");
        }
      }
      return expr(l.body(), scope, eval);
    }

    /**
     * W24b: value lane of a {@code multi} case (state sequencing): the
     * single data arm's RHS lane. The scrutinee is a stateful primop, so
     * no scrutinee lane is consulted.
     */
    Rep multiLane(CaseE c, Map<String, Rep> scope) {
      Alt data = multiArm(c);
      if (data == null) {
        return pairMultiLane(c, scope);
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      bindMulti(inner, c, data);
      return laneOf(data.rhs(), inner);
    }

    /**
     * Wave 34A: the single sequencing arm of a two-result {@code (#,#)}
     * {@code multi} case: exactly one {@code data} alternative over the
     * {@code GHC.Internal.Types.(#,#)} constructor with two binders, and
     * no default. The existing {@link #multiArm} keeps serving the
     * state/thread sequencing shapes ({@code (##)} / {@code MkSolo#}).
     */
    Alt pairMultiArm(CaseE c) {
      if (c.alts() == null || c.alts().size() != 1) {
        return null;
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if (!"(#,#)".equals(a.con().name())) {
        return null;
      }
      if (a.binders() == null || a.binders().size() != 2) {
        return null;
      }
      return a;
    }

    /**
     * Wave 34A: validate a two-result {@code (#,#)} {@code multi} pair
     * scrutinee and bind its two result components into {@code inner}.
     * A primop scrutinee must be an admitted {@link #MULTI_OPS} op with
     * two arguments and two results whose lanes match the table, and
     * both binders carry the matching single non-ref reps. An {@code
     * App} scrutinee must be an admitted {@link #isBignumPairCall} with
     * two lifted arguments, and both binders are lifted (the {@code
     * RetRR} fields are guaranteed WHNF {@code Con}s). The case binder
     * itself names the unboxed pair (two reps) and takes no scope slot.
     * Returns false on any shape mismatch (fail-closed).
     */
    boolean bindPairMulti(Map<String, Rep> inner, CaseE c, Alt a, Map<String, Rep> scope) {
      if (c.scrut() instanceof OpE op && "primop".equals(op.op().k())
          && MULTI_OPS.containsKey(op.op().name())) {
        MultiDef md = MULTI_OPS.get(op.op().name());
        if (op.args() == null || op.args().size() != 2) {
          return false;
        }
        if (op.resultReps() == null || op.resultReps().size() != 2) {
          return false;
        }
        if (argKind(op.args().get(0), scope) != md.in0()
            || argKind(op.args().get(1), scope) != md.in1()) {
          return false;
        }
        for (int i = 0; i < 2; i++) {
          List<Rep> breps = a.binders().get(i).reps();
          Rep.Kind want = i == 0 ? md.out0() : md.out1();
          if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
              || breps.get(0).isRef() || breps.get(0).kind() != want) {
            return false;
          }
          inner.put(a.binders().get(i).id().key(), breps.get(0));
        }
        return true;
      }
      if (c.scrut() instanceof App app && isBignumPairCall(app.fun())) {
        if (!bignumBinaryRefArgs(app, scope)) {
          return false;
        }
        for (int i = 0; i < 2; i++) {
          List<Rep> breps = a.binders().get(i).reps();
          if (breps == null || !breps.equals(List.of(Rep.LIFTED))) {
            return false;
          }
          inner.put(a.binders().get(i).id().key(), Rep.LIFTED);
        }
        return true;
      }
      // W278-s2c: a sibling $jvmDirect multi-lane worker scrutinee binds
      // its declared word lanes into the arm (the emitter invokes the
      // worker and extracts the carrier fields; see multiWorkerApp).
      if (c.scrut() instanceof App app) {
        return bindWorkerMultiLanes(inner, a, multiLanesOfApp(app));
      }
      // W278-s2c: a literal unboxed-tuple scrutinee binds its argument
      // lanes directly (the emitter loads the arguments, no carrier).
      if (c.scrut() instanceof ConE sc && isTupleCon.test(sc.con().key())) {
        return bindWorkerMultiLanes(inner, a, tupleArgLanes(sc));
      }
      return false;
    }

    /** W278-s2c: declared multi-lane result of a sibling worker call. */
    List<Rep> multiLanesOfApp(App app) {
      Closure tc = app == null ? null : all.get(resolve(app.fun().key()));
      return tc == null ? List.of() : multiResultLanes(tc);
    }

    /** W278-s2c: non-void argument lanes of a tuple constructor application. */
    List<Rep> tupleArgLanes(ConE sc) {
      List<Rep> out = new ArrayList<>();
      if (sc.argReps() == null) {
        return out;
      }
      for (List<Rep> r : sc.argReps()) {
        if (r == null || r.size() != 1 || r.get(0).isVoid()) {
          continue;
        }
        out.add(r.get(0));
      }
      return out;
    }

    /**
     * W278-s2c: bind arm binders to declared word lanes when the counts
     * and lane kinds agree (word lanes cross INT/WORD widths on the one
     * long lane). Returns false on any mismatch (fail-closed).
     */
    boolean bindWorkerMultiLanes(Map<String, Rep> inner, Alt a, List<Rep> lanes) {
      if (!isMultiLanes(lanes) || a.binders() == null || a.binders().size() != lanes.size()) {
        return false;
      }
      for (int i = 0; i < lanes.size(); i++) {
        if (lanes.get(i).isRef() || !isWordKind(lanes.get(i).kind())) {
          return false;
        }
        List<Rep> breps = a.binders().get(i).reps();
        if (breps == null || breps.size() != 1 || breps.get(0).isVoid() || breps.get(0).isRef()
            || (!breps.get(0).equals(lanes.get(i))
                && !Admission.sameWordLane(breps.get(0), lanes.get(i)))) {
          return false;
        }
        inner.put(a.binders().get(i).id().key(), breps.get(0));
      }
      return true;
    }

    /**
     * W278-s2c: value lane of a 2-3 lane {@code multi} case over a
     * sibling multi-lane worker call or a literal tuple scrutinee (the
     * three-binder shapes the two-result pair arm does not cover).
     */
    Rep multiWorkerLane(CaseE c, Map<String, Rep> scope) {
      if (c.alts() == null || c.alts().size() != 1) {
        return null;
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null || a.binders() == null
          || a.binders().size() < 2 || a.binders().size() > 3) {
        return null;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      boolean bound = false;
      if (c.scrut() instanceof App app) {
        bound = bindWorkerMultiLanes(inner, a, multiLanesOfApp(app));
      } else if (c.scrut() instanceof ConE sc && isTupleCon.test(sc.con().key())) {
        bound = bindWorkerMultiLanes(inner, a, tupleArgLanes(sc));
      }
      return bound ? laneOf(a.rhs(), inner) : null;
    }

    /** Wave 34A: value lane of a two-result {@code (#,#)} multi case. */
    Rep pairMultiLane(CaseE c, Map<String, Rep> scope) {
      Alt a = pairMultiArm(c);
      if (a == null) {
        return multiWorkerLane(c, scope);
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      // W29V: atomic state pairs bind through the atomic path.
      if (c.scrut() instanceof OpE op && isDirectAtomicPairOp(op)) {
        if (!bindAtomicPairMulti(inner, c, a, op, scope)) {
          return null;
        }
      } else if (!bindPairMulti(inner, c, a, scope)) {
        return null;
      }
      return laneOf(a.rhs(), inner);
    }

    /**
     * W24b: the single sequencing arm of a {@code multi} case: exactly one
     * {@code data} alternative over {@code (##)} (pure effect) or {@code
     * MkSolo#} (state plus non-void results), with no default.
     */
    Alt multiArm(CaseE c) {
      if (c.alts() == null || c.alts().size() != 1) {
        return null;
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      String n = a.con().name();
      return ("(##)".equals(n) || "MkSolo#".equals(n)) ? a : null;
    }

    /** W24b: bind a multi-case arm's result components into scope. */
    void bindMulti(Map<String, Rep> inner, CaseE c, Alt a) {
      if (!(c.scrut() instanceof OpE op)) {
        return;
      }
      if (isThreadForeignOp(op)) {
        bindThreadMulti(inner, c, a, op);
        return;
      }
      // W29V: unsafe-scalar downcalls sequence like thread reads.
      if (isDirectUserUnsafeForeignOp(op)) {
        bindUserForeignMulti(inner, c, a, op);
        return;
      }
      // W259: pinned single-result alloc/event/fd multis bind like
      // user-foreign multis (admission proved the full shape; the
      // label routes the binder and the declared reps supply the
      // lane). Void and deopt multis bind nothing.
      if (isW259ValueMultiLabel(op)) {
        bindW259ValueMulti(inner, c, a, op);
        return;
      }
      if (!"primop".equals(op.op().k())) {
        return;
      }
      StateDef def = STATE_OPS.get(op.op().name());
      if (def == null) {
        return;
      }
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid() && !def.results().isEmpty()) {
        inner.put(c.binder().id().key(), def.results().get(0));
      }
      if (a.binders() != null) {
        for (int i = 0; i < a.binders().size() && i < def.results().size(); i++) {
          List<Rep> breps = a.binders().get(i).reps();
          if (breps != null && breps.size() == 1 && breps.get(0).equals(def.results().get(i))) {
            inner.put(a.binders().get(i).id().key(), breps.get(0));
          }
        }
      }
    }

    /**
     * W29G: bind a {@code multi}-case arm over a pure RTS {@code ThreadId#}
     * foreign op: the single arm binder carries the declared scalar result
     * lane, and the case binder (when it names the same lane) aliases it.
     */
    void bindThreadMulti(Map<String, Rep> inner, CaseE c, Alt a, OpE op) {
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return;
      }
      Rep res = op.resultReps().get(0);
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && c.binder().reps().get(0).equals(res)) {
        inner.put(c.binder().id().key(), res);
      }
      if (a.binders() != null && a.binders().size() == 1) {
        List<Rep> breps = a.binders().get(0).reps();
        if (breps != null && breps.size() == 1 && breps.get(0).equals(res)) {
          inner.put(a.binders().get(0).id().key(), res);
        }
      }
    }

    /**
     * W29G: admit a {@code multi} case sequencing a pure RTS {@code
     * ThreadId#} foreign op. The single arm binds exactly the scalar
     * result lane (matching the declared result), and the arm body
     * carries the case value.
     */
    boolean threadCase(CaseE c, Alt a, OpE op, Map<String, Rep> scope,
        Set<String> eval) {
      if (!threadOp(op, scope)) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (a.binders() == null || a.binders().size() != 1) {
        return false;
      }
      List<Rep> breps = a.binders().get(0).reps();
      if (breps == null || breps.size() != 1 || !breps.get(0).equals(res)) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      bindThreadMulti(inner, c, a, op);
      for (String k : inner.keySet()) {
        if (!scope.containsKey(k)) {
          innerEval.add(k);
        }
      }
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W29V: bind a {@code multi}-case arm over an unsafe-scalar downcall:
     * the single arm binder carries the declared scalar result lane (and
     * the case binder aliases it when it names the same lane), exactly
     * like {@link #bindThreadMulti}. A {@code void} downcall binds
     * nothing.
     */
    void bindUserForeignMulti(Map<String, Rep> inner, CaseE c, Alt a, OpE op) {
      if (op.resultReps() == null || op.resultReps().size() > 1) {
        return;
      }
      if (op.resultReps().isEmpty()) {
        return;
      }
      Rep res = op.resultReps().get(0);
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && c.binder().reps().get(0).equals(res)) {
        inner.put(c.binder().id().key(), res);
      }
      if (a.binders() != null && a.binders().size() == 1) {
        List<Rep> breps = a.binders().get(0).reps();
        if (breps != null && breps.size() == 1 && breps.get(0).equals(res)) {
          inner.put(a.binders().get(0).id().key(), res);
        }
      }
    }

    /**
     * W29V: admit a {@code multi} case sequencing an unsafe-scalar
     * downcall with a scalar result (the real frontend shape for pure
     * foreign calls: {@code case f x of wild { MkSolo# r -> ... }}). The
     * single arm binds exactly the scalar result lane (matching the
     * declared result), and the arm body carries the case value.
     */
    boolean userForeignCase(CaseE c, Alt a, OpE op, Map<String, Rep> scope,
        Set<String> eval) {
      if (!userUnsafeForeignOp(op, scope)) {
        return false;
      }
      if (!"MkSolo#".equals(a.con().name())) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (a.binders() == null || a.binders().size() != 1) {
        return false;
      }
      List<Rep> breps = a.binders().get(0).reps();
      if (breps == null || breps.size() != 1 || !breps.get(0).equals(res)) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      bindUserForeignMulti(inner, c, a, op);
      for (String k : inner.keySet()) {
        if (!scope.containsKey(k)) {
          innerEval.add(k);
        }
      }
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W29V: admit a {@code multi} case sequencing a {@code void}
     * unsafe-scalar downcall (the statement shape: {@code case f x of s
     * { (##) -> ... }}). The single arm binds nothing; the arm body
     * carries the case value.
     */
    boolean userForeignVoidCase(CaseE c, Alt a, OpE op, Map<String, Rep> scope,
        Set<String> eval) {
      if (!isDirectUserUnsafeForeignOp(op)) {
        return false;
      }
      if (op.resultReps() == null || !op.resultReps().isEmpty()) {
        return false;
      }
      if (!userUnsafeForeignLanes(op, scope)) {
        return false;
      }
      if (!"(##)".equals(a.con().name())) {
        return false;
      }
      if (a.binders() != null && !a.binders().isEmpty()) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W257-01: admit a {@code multi} case sequencing an advisory GC
     * hook. The single arm is the void tuple ({@code (##)}) binding
     * nothing; the arm body carries the case value. The hook itself
     * is advisory (never throws, never parks), so sequencing it here
     * is total exactly like {@link #userForeignVoidCase}.
     */
    boolean pixelGcCase(CaseE c, Alt a, OpE op, Map<String, Rep> scope,
        Set<String> eval) {
      if (!isW257GcOp(op)) {
        return false;
      }
      if (!"(##)".equals(a.con().name())) {
        return false;
      }
      if (a.binders() != null && !a.binders().isEmpty()) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W258-05: admit a {@code multi} case sequencing {@code
     * __hscore_set_errno}. The single arm is the void tuple ({@code
     * (##)}) binding nothing; the arm body carries the case value.
     * The setter writes the fiber/host errno cell and never throws on
     * in-lane input, so sequencing it here is total exactly like
     * {@link #pixelGcCase}; an abort followed by eager re-execution
     * repeats the same idempotent cell write.
     */
    boolean pixelSetErrnoCase(CaseE c, Alt a, OpE op, Map<String, Rep> scope,
        Set<String> eval) {
      if (!isW258SetErrnoOp(op, a2 -> w257ArgLane(a2, scope))) {
        return false;
      }
      if (!"(##)".equals(a.con().name())) {
        return false;
      }
      if (a.binders() != null && !a.binders().isEmpty()) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W259: bind a W259 single-result {@code MkSolo#} arm: the arm
     * binder carries the declared result lane (ADDR for the
     * allocate/store rows, INT32 for the lock/fcntl rows), and the
     * case binder aliases it when it names the same lane. Mirrors
     * {@link #bindUserForeignMulti}; used by both the admission walk
     * and the scope-free {@link #bindMulti} path.
     */
    void bindW259ValueMulti(Map<String, Rep> inner, CaseE c, Alt a, OpE op) {
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return;
      }
      Rep res = op.resultReps().get(0);
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && c.binder().reps().get(0).equals(res)) {
        inner.put(c.binder().id().key(), res);
      }
      if (a.binders() != null && a.binders().size() == 1) {
        List<Rep> breps = a.binders().get(0).reps();
        if (breps != null && breps.size() == 1 && breps.get(0).equals(res)) {
          inner.put(a.binders().get(0).id().key(), res);
        }
      }
    }

    /**
     * W259: admit a {@code multi} case sequencing a W259 void leg (the
     * release/publish rows: {@code freeHaskellFunctionPtr}, the timer
     * control fd, the IO wakeup fd). The single arm is the void tuple
     * ({@code (##)}) binding nothing; the arm body carries the case
     * value. Mirrors {@link #pixelSetErrnoCase}.
     */
    boolean pixelW259VoidCase(CaseE c, Alt a, OpE op, Map<String, Rep> scope,
        Set<String> eval) {
      if (!isW259VoidMultiOp(op, a2 -> w257ArgLane(a2, scope))) {
        return false;
      }
      if (!"(##)".equals(a.con().name())) {
        return false;
      }
      if (a.binders() != null && !a.binders().isEmpty()) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W259: admit a {@code multi} case sequencing a W259 single-result
     * leg (the allocate/query/store rows). The single arm is {@code
     * MkSolo#} binding exactly the declared result lane (ADDR or
     * INT32); the arm body carries the case value. Mirrors {@link
     * #userForeignCase}.
     */
    boolean pixelW259ValueCase(CaseE c, Alt a, OpE op, Map<String, Rep> scope,
        Set<String> eval) {
      if (!isW259ValueMultiOp(op, a2 -> w257ArgLane(a2, scope))) {
        return false;
      }
      if (!"MkSolo#".equals(a.con().name())) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (a.binders() == null || a.binders().size() != 1) {
        return false;
      }
      List<Rep> breps = a.binders().get(0).reps();
      if (breps == null || breps.size() != 1 || !breps.get(0).equals(res)) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      bindW259ValueMulti(inner, c, a, op);
      for (String k : inner.keySet()) {
        if (!scope.containsKey(k)) {
          innerEval.add(k);
        }
      }
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W259: admit a {@code multi} case over the OFD-lock deopt edge.
     * The single-result scrutinee sequences through {@code MkSolo#}
     * binding exactly the declared INT32 lane (mirroring {@link
     * #pixelDeoptCase}). The emitter aborts before the site, so the
     * eager machine runs {@code PosixFdOps.fcntlOfdLock} exactly once.
     */
    boolean pixelW259OfdCase(CaseE c, Alt a, OpE op, Map<String, Rep> scope,
        Set<String> eval) {
      if (!isW259FcntlOfdLockOp(op, a2 -> w257ArgLane(a2, scope))) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      if (!"MkSolo#".equals(a.con().name())) {
        return false;
      }
      if (a.binders() == null || a.binders().size() != 1) {
        return false;
      }
      List<Rep> breps = a.binders().get(0).reps();
      Rep res = op.resultReps().get(0);
      if (breps == null || breps.size() != 1 || !breps.get(0).equals(res)) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      bindUserForeignMulti(inner, c, a, op);
      for (String k : inner.keySet()) {
        if (!scope.containsKey(k)) {
          innerEval.add(k);
        }
      }
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W257-01: admit a {@code multi} case over a Pixel deopt edge. A
     * void scrutinee sequences through {@code (##)} binding nothing;
     * a single-result scrutinee sequences through {@code MkSolo#}
     * binding exactly the declared result lane (mirroring {@link
     * #bindUserForeignMulti}). The arm body carries the case value.
     * The emitter aborts before the site, so the admitted binder
     * shapes only need to agree statically; they never execute.
     */
    boolean pixelDeoptCase(CaseE c, Alt a, OpE op, Map<String, Rep> scope,
        Set<String> eval) {
      if (!isW257DeoptForeignOp(op)) {
        return false;
      }
      if (op.resultReps() == null) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      if (op.resultReps().isEmpty()) {
        if (!"(##)".equals(a.con().name())) {
          return false;
        }
        if (a.binders() != null && !a.binders().isEmpty()) {
          return false;
        }
      } else if (op.resultReps().size() == 1) {
        if (!"MkSolo#".equals(a.con().name())) {
          return false;
        }
        if (a.binders() == null || a.binders().size() != 1) {
          return false;
        }
        List<Rep> breps = a.binders().get(0).reps();
        Rep res = op.resultReps().get(0);
        if (breps == null || breps.size() != 1 || !breps.get(0).equals(res)) {
          return false;
        }
        bindUserForeignMulti(inner, c, a, op);
        for (String k : inner.keySet()) {
          if (!scope.containsKey(k)) {
            innerEval.add(k);
          }
        }
      } else {
        return false;
      }
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W24b: admit a {@code multi} case sequencing one stateful primop.
     * The scrutinee must be an admitted state op; the single arm binds
     * exactly the non-state results (in order, lanes matching) and the
     * arm body carries the case value. The state token itself is erased
     * (no binding, no value).
     */
    boolean multiCase(CaseE c, Map<String, Rep> scope, Set<String> eval) {
      Alt a = multiArm(c);
      if (a == null) {
        return pairMultiCase(c, scope, eval);
      }
      if (!(c.scrut() instanceof OpE op)) {
        return false;
      }
      // W29G: pure ThreadId# foreign reads sequence through a multi case
      // over MkSolo# with the scalar result lane bound to the single arm.
      if (isThreadForeignOp(op)) {
        return threadCase(c, a, op, scope, eval);
      }
      // W29V: unsafe-scalar C downcalls sequence through a multi case
      // over MkSolo# (scalar result) or (##) (void result).
      if (isDirectUserUnsafeForeignOp(op)) {
        if (op.resultReps() != null && !op.resultReps().isEmpty()) {
          return userForeignCase(c, a, op, scope, eval);
        }
        return userForeignVoidCase(c, a, op, scope, eval);
      }
      // W257-01: advisory GC hooks sequence through a void multi
      // case; Pixel deopt labels admit with an abort edge.
      // W258-05: __hscore_set_errno sequences through a void multi
      // case into the RtsErrorAndMonadOps leg.
      if (op.op() != null && "foreign".equals(op.op().k())) {
        if (isW257GcOp(op)) {
          return pixelGcCase(c, a, op, scope, eval);
        }
        if (isW258SetErrnoOp(op, a2 -> w257ArgLane(a2, scope))) {
          return pixelSetErrnoCase(c, a, op, scope, eval);
        }
        // W259: pinned alloc/event/fd legs sequence through multi
        // cases (void legs through (##), single-result legs through
        // MkSolo# binding the declared lane); the OFD-lock wrapper is
        // a deopt edge aborting before the site.
        if (isW259VoidMultiOp(op, a2 -> w257ArgLane(a2, scope))) {
          return pixelW259VoidCase(c, a, op, scope, eval);
        }
        if (isW259ValueMultiOp(op, a2 -> w257ArgLane(a2, scope))) {
          return pixelW259ValueCase(c, a, op, scope, eval);
        }
        if (isW259FcntlOfdLockOp(op, a2 -> w257ArgLane(a2, scope))) {
          return pixelW259OfdCase(c, a, op, scope, eval);
        }
        if (isW257DeoptForeignOp(op)) {
          return pixelDeoptCase(c, a, op, scope, eval);
        }
        return false;
      }
      if (!"primop".equals(op.op().k())) {
        return false;
      }
      // W28G: touch# sequences through a multi case with no results.
      if (isTouchOp(op.op().name())) {
        return touchCase(c, a, op, scope, eval);
      }
      StateDef def = STATE_OPS.get(op.op().name());
      if (def == null || !stateOp(op, scope, op.op().name())) {
        return false;
      }
      if (a.binders() == null || a.binders().size() != def.results().size()) {
        return false;
      }
      for (int i = 0; i < def.results().size(); i++) {
        List<Rep> breps = a.binders().get(i).reps();
        if (breps == null || breps.size() != 1 || !breps.get(0).equals(def.results().get(i))) {
          return false;
        }
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      bindMulti(inner, c, a);
      for (String k : inner.keySet()) {
        if (!scope.containsKey(k)) {
          innerEval.add(k);
        }
      }
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W29V: validate an atomic state-pair scrutinee and bind its
     * components: the scrutinee is an admitted {@link #ATOMIC_PAIR_OPS}
     * primop with the tabled {@link #STATE_OPS} lanes, the case binder
     * (when present) names only the erased state, the first arm binder
     * is the erased state token (empty or {@code [void]} reps, bound as
     * {@code VOID} so downstream state positions resolve), and the
     * second arm binder carries the single non-state result lane. The
     * arm body carries the case value.
     */
    boolean bindAtomicPairMulti(Map<String, Rep> inner, CaseE c, Alt a, OpE op,
        Map<String, Rep> scope) {
      StateDef def = STATE_OPS.get(op.op().name());
      if (def == null || def.results().size() != 1) {
        return false;
      }
      if (!stateOp(op, scope, op.op().name())) {
        return false;
      }
      Rep res = def.results().get(0);
      if (c.binder() != null && c.binder().reps() != null && !c.binder().reps().isEmpty()
          && !(c.binder().reps().size() == 1 && c.binder().reps().get(0).isVoid())) {
        return false;
      }
      if (a.binders() == null || a.binders().size() != 2) {
        return false;
      }
      List<Rep> s0 = a.binders().get(0).reps();
      if (s0 != null && !s0.isEmpty() && !(s0.size() == 1 && s0.get(0).isVoid())) {
        return false;
      }
      List<Rep> s1 = a.binders().get(1).reps();
      if (s1 == null || s1.size() != 1 || !s1.get(0).equals(res)) {
        return false;
      }
      inner.put(a.binders().get(0).id().key(), Rep.VOID);
      inner.put(a.binders().get(1).id().key(), res);
      return true;
    }

    /**
     * Wave 34A: admit a two-result {@code (#,#)} {@code multi} case over
     * an admitted carry/overflow primop or a {@code BigNatOps} pair
     * worker. Both result components bind into the inner scope (and the
     * evaluated set: {@code RetRR} fields are guaranteed WHNF {@code
     * Con}s), and the arm body carries the case value.
     */
    boolean pairMultiCase(CaseE c, Map<String, Rep> scope, Set<String> eval) {
      Alt a = pairMultiArm(c);
      if (a == null) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      if (c.scrut() instanceof OpE op && isDirectAtomicPairOp(op)) {
        if (!bindAtomicPairMulti(inner, c, a, op, scope)) {
          return false;
        }
      } else if (!bindPairMulti(inner, c, a, scope)) {
        return false;
      }
      for (String k : inner.keySet()) {
        if (!scope.containsKey(k)) {
          innerEval.add(k);
        }
      }
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    /**
     * W28G: admit a {@code multi} case sequencing {@code touch#}. The
     * single arm binds nothing (pure effect, no results); the arm body
     * carries the case value. The case binder names the erased state
     * sequencing point and takes no scope slot.
     */
    boolean touchCase(CaseE c, Alt a, OpE op, Map<String, Rep> scope,
        Set<String> eval) {
      if (!touchOp(op, scope)) {
        return false;
      }
      if (a.binders() == null || !a.binders().isEmpty()) {
        return false;
      }
      Map<String, Rep> inner = new LinkedHashMap<>(scope);
      Set<String> innerEval = new HashSet<>(eval);
      if (!expr(a.rhs(), inner, innerEval)) {
        return false;
      }
      return laneOf(a.rhs(), inner) != null;
    }

    boolean kase(CaseE c, Map<String, Rep> scope, Set<String> eval) {
      if (c.alts() == null || c.alts().isEmpty()) {
        return deny("CASE_EMPTY");
      }
      if (c.altType() != null && "multi".equals(c.altType().t())) {
        if (!multiCase(c, scope, eval)) {
          return deny("CASE_MULTI");
        }
        return true;
      }
      if (isFusibleScalarPlusCase(c, scope)) {
        // Codegen's scalar/lane plusAddr# fusion eliminates the boxed Addr
        // transient on this shape; $jvmDirect emits unfused Addr.plus, so
        // decline here and let Codegen keep the loop allocation-free.
        return deny("CASE_FUSIBLE_PLUS_ADDR");
      }
      Rep scrutRep = altRep(c);
      if (scrutRep == null || scrutRep.isVoid()) {
        return deny("CASE_SCRUT_REP");
      }
      // W31 (M2): examine the scrutinee under the case's own expected
      // direction, so the purity walk admits exactly the scrutinee sites
      // whose lanes match (nested cases save and restore the context).
      Boolean savedDir = scrutDir;
      scrutDir = !scrutRep.isRef();
      boolean scrutOk;
      try {
        scrutOk = expr(c.scrut(), scope, eval);
      } finally {
        scrutDir = savedDir;
      }
      if (!scrutOk) {
        return false;
      }
      // W31: an admitted higher-order scrutinee takes the case's own
      // lane (M2: lanes must all match the case direction, checked
      // exactly here; the emitter re-checks and the runtime resolve gate
      // bounces residual mismatches with exact semantics).
      Rep scrutLane;
      if (c.scrut() instanceof App sapp && hoAdmitted(sapp, scope, !scrutRep.isRef())) {
        scrutLane = scrutRep;
      } else {
        scrutLane = laneOf(c.scrut(), scope);
        if (scrutLane == null || scrutLane.isRef() != scrutRep.isRef()) {
          return deny("CASE_SCRUT_LANE");
        }
      }
      if (scrutLane.isVoid()) {
        // W24b: the erased state token is never scrutinized by a value
        // case (state sequencing uses multi cases); a void call here
        // would leave the dummy as the scrutinee value.
        return deny("CASE_SCRUT_VOID");
      }
      // W24: unlike $pureRec, a lifted scrutinee need NOT be provably
      // evaluated here: the emitter peeks with Thunk.unwrapWhnf and bails
      // out on an unevaluated thunk (the eager re-execution forces it
      // through the UpdateFrame machine; INV-RTS-002/004).
      boolean hasDefault = false;
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          hasDefault = true;
        } else if ("data".equals(a.c())) {
          // Counted implicitly by the per-alternative checks below.
        } else if ("lit".equals(a.c())) {
          if (scrutRep.isRef()) {
            return deny("CASE_LIT_ON_REF");
          }
          if (a.lit() == null || litWord(a.lit()) == null) {
            return deny("CASE_LIT_NONWORD");
          }
        } else {
          return deny("CASE_ALT_KIND");
        }
      }
      if (!scrutRep.isRef() && !hasDefault) {
        return deny("CASE_WORD_NO_DEFAULT");
      }
      if (scrutRep.isRef()) {
        for (Alt a : c.alts()) {
          if ("default".equals(a.c())) {
            continue;
          }
          if (!"data".equals(a.c())) {
            return deny("CASE_DATA_ALT");
          }
          List<Rep> fields = conFields.apply(a.con().key());
          if (fields == null || a.binders() == null || a.binders().size() != fields.size()) {
            return deny("CASE_DATA_ARITY");
          }
          for (int i = 0; i < fields.size(); i++) {
            Rep f = fields.get(i);
            List<Rep> breps = a.binders().get(i).reps();
            if (f == null || f.isVoid() || breps == null || breps.size() != 1
                || breps.get(0).isVoid() || breps.get(0).isRef() != f.isRef()) {
              return deny("CASE_DATA_BINDER");
            }
            if (!isAdmittedLane(f) || !breps.get(0).equals(f)) {
              return deny("CASE_FIELD_LANE");
            }
          }
        }
        // W24: unlike $pureRec, a missing default over several data
        // alternatives is admitted: the emitter routes the statically
        // unreachable fallthrough to the shared abort block, so the eager
        // machine (which owns the tag's meaning) runs instead. No
        // exhaustiveness proof is assumed.
      }
      // W24: the emitter peeks every reference scrutinee with
      // Thunk.unwrapWhnf and bails out on an unevaluated thunk, so the
      // case binder is WHNF on every path that reaches an arm; bind it
      // (and mark it evaluated) unconditionally.
      Rep lane = null;
      for (Alt a : c.alts()) {
        // See Note [Guard-absorbed division] (p0-direct-loop-fold): a
        // bottom deopt arm never returns, so it agrees with every lane.
        if (isBottomArm(a)) {
          continue;
        }
        Map<String, Rep> inner = new LinkedHashMap<>(scope);
        Set<String> innerEval = new HashSet<>(eval);
        if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
            && !c.binder().reps().get(0).isVoid()) {
          inner.put(c.binder().id().key(), c.binder().reps().get(0));
          innerEval.add(c.binder().id().key());
        }
        bindAlt(inner, c, a);
        // W34B: subterm binders dominate only their own arm (sibling
        // arms project disjoint subterms, and shadowing binds hide
        // correctly on restore).
        Set<String> savedSubterms = new HashSet<>(subterms);
        trackSubtermBinders(c, scrutRep, a);
        try {
          if (!expr(a.rhs(), inner, innerEval)) {
            return deny("CASE_ARM");
          }
          Rep r = laneOf(a.rhs(), inner);
          if (r == null) {
            return deny("CASE_ARM_LANE");
          }
          if (lane == null) {
            lane = r;
          } else if (!lane.equals(r) && !Admission.sameWordLane(lane, r)) {
            // W281-s1b: mirror laneOf's arm join (W276-s1c): unboxed-sum
            // arms cross INT/WORD on the one long lane (Int# lit arm vs
            // Word# payload/default arm); sized/reference joins refuse.
            return deny("CASE_ARM_LANE");
          }
        } finally {
          subterms.clear();
          subterms.addAll(savedSubterms);
        }
      }
      return true;
    }

    private boolean isFusibleScalarPlusCase(CaseE c, Map<String, Rep> scope) {
      if (!(c.scrut() instanceof OpE sop)
          || !"primop".equals(sop.op().k())
          || !"plusAddr#".equals(sop.op().name())
          || sop.args().size() != 2
          || c.alts().size() != 1) {
        return false;
      }
      Alt alt = c.alts().get(0);
      if (!"default".equals(alt.c()) || (alt.binders() != null && !alt.binders().isEmpty())) {
        return false;
      }
      if (c.binder() == null || c.binder().reps() == null
          || c.binder().reps().size() != 1 || c.binder().reps().get(0) != Rep.ADDR) {
        return false;
      }
      if (!(sop.args().get(0) instanceof VarArg base)) {
        return false;
      }
      Rep baseRep = scope.get(base.id().key());
      if (baseRep != Rep.ADDR) {
        return false;
      }
      Arg delta = sop.args().get(1);
      if (delta instanceof VarArg dv) {
        Rep dRep = scope.get(dv.id().key());
        if (dRep == null || dRep.isRef() || dRep.isVoid()) {
          return false;
        }
      } else if (!(delta instanceof LitArg)) {
        return false;
      }
      String rKey = c.binder().id().key();
      if (scope.containsKey(rKey)) {
        return false;
      }
      Set<String> fused = new HashSet<>();
      fused.add(rKey);
      boolean[] sawUse = {false};
      return plusScalarUsesOnly(alt.rhs(), fused, sawUse) && sawUse[0];
    }

    private static boolean argsMentionAny(List<Arg> args, Set<String> keys) {
      if (args == null) {
        return false;
      }
      for (Arg a : args) {
        if (a instanceof VarArg va && keys.contains(va.id().key())) {
          return true;
        }
      }
      return false;
    }

    private static boolean opArgsCleanScalarPlus(
        OpE op, Set<String> fused, boolean[] sawUse) {
      int[] positions = Codegen.SCALAR_PLUS_ADDR.get(op.op().name());
      if (positions == null) {
        return !argsMentionAny(op.args(), fused);
      }
      Set<Integer> allowed = new HashSet<>();
      for (int p : positions) {
        allowed.add(p);
      }
      int used = 0;
      for (int i = 0; i < op.args().size(); i++) {
        Arg a = op.args().get(i);
        if (a instanceof VarArg va && fused.contains(va.id().key())) {
          if (!allowed.contains(i)) {
            return false;
          }
          used++;
        }
      }
      if (used > 1) {
        return false;
      }
      if (used == 1) {
        sawUse[0] = true;
      }
      return true;
    }

    private static boolean plusScalarUsesOnly(
        Expr e, Set<String> fused, boolean[] sawUse) {
      return switch (e) {
        case LitE ignored -> true;
        case App a -> !fused.contains(a.fun().key()) && !argsMentionAny(a.args(), fused);
        case ConE c -> !argsMentionAny(c.args(), fused);
        case TickE t -> plusScalarUsesOnly(t.body(), fused, sawUse);
        case OpE op -> "primop".equals(op.op().k())
            && opArgsCleanScalarPlus(op, fused, sawUse);
        case CaseE inner -> {
          String bKey = inner.binder() != null ? inner.binder().id().key() : null;
          if (bKey != null && fused.contains(bKey)) {
            yield false;
          }
          if (inner.scrut() instanceof OpE sop
              && "primop".equals(sop.op().k())
              && "plusAddr#".equals(sop.op().name())
              && sop.args().size() == 2
              && sop.args().get(0) instanceof VarArg vb
              && fused.contains(vb.id().key())) {
            if (inner.alts().size() != 1
                || !"default".equals(inner.alts().get(0).c())
                || (inner.alts().get(0).binders() != null
                    && !inner.alts().get(0).binders().isEmpty())
                || bKey == null) {
              yield false;
            }
            if (sop.args().get(1) instanceof VarArg dv && fused.contains(dv.id().key())) {
              yield false;
            }
            Set<String> next = new HashSet<>(fused);
            next.add(bKey);
            yield plusScalarUsesOnly(inner.alts().get(0).rhs(), next, sawUse);
          }
          if (inner.scrut() instanceof OpE sop2) {
            if (!"primop".equals(sop2.op().k())
                || !opArgsCleanScalarPlus(sop2, fused, sawUse)) {
              yield false;
            }
          } else if (!(inner.scrut() instanceof LitE) && !(inner.scrut() instanceof ConE)) {
            yield false;
          }
          if (argsMentionAny(null, fused) || inner.alts().size() != 1
              || !"default".equals(inner.alts().get(0).c())) {
            // Multi-arm dispatch with fused locals inside arms stays safe if scrut doesn't outline,
            // but restricting to single default mirrors Codegen.plusUsesFusible.
            for (Alt a : inner.alts()) {
              if (!plusScalarUsesOnly(a.rhs(), fused, sawUse)) {
                yield false;
              }
            }
            yield !fusedInExpr(inner.scrut(), fused);
          }
          yield plusScalarUsesOnly(inner.alts().get(0).rhs(), fused, sawUse);
        }
        case LetE l -> {
          for (Bind b : l.binds()) {
            if (fused.contains(b.binder().id().key())) {
              yield false;
            }
            if (b.rhs() instanceof ConRhs con && argsMentionAny(con.args(), fused)) {
              yield false;
            }
            if (b.rhs() instanceof Closure cl) {
              for (Ident f : cl.free()) {
                if (fused.contains(f.key())) {
                  yield false;
                }
              }
              if (fusedInExpr(cl.body(), fused)) {
                yield false;
              }
            }
          }
          yield plusScalarUsesOnly(l.body(), fused, sawUse);
        }
      };
    }

    private static boolean fusedInExpr(Expr e, Set<String> fused) {
      return switch (e) {
        case LitE ignored -> false;
        case TickE t -> fusedInExpr(t.body(), fused);
        case App a -> fused.contains(a.fun().key()) || argsMentionAny(a.args(), fused);
        case ConE c -> argsMentionAny(c.args(), fused);
        case OpE op -> argsMentionAny(op.args(), fused);
        case CaseE c -> {
          if (fusedInExpr(c.scrut(), fused)) {
            yield true;
          }
          for (Alt a : c.alts()) {
            if (fusedInExpr(a.rhs(), fused)) {
              yield true;
            }
          }
          yield false;
        }
        case LetE l -> {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof ConRhs con && argsMentionAny(con.args(), fused)) {
              yield true;
            }
            if (b.rhs() instanceof Closure cl && fusedInExpr(cl.body(), fused)) {
              yield true;
            }
          }
          yield fusedInExpr(l.body(), fused);
        }
      };
    }
  }

  // ------------------------------------------------------- $jvmDirect emission

  /**
   * W24b: how a {@code $jvmDirect} worker reaches one same-module callee.
   *
   * @param method the callee worker method name ({@code b<N>$jvmDirect}
   *     for top-level members, the assigned synthetic name for lifted
   *     loops/helpers)
   * @param formalReps the callee's full formal reps in order, with {@code
   *     VOID} entries for erased state formals (call sites pass the token
   *     positionally but load nothing for it)
   * @param resultRep the callee's declared result lane (void for
   *     state-threaded loops, delivered as a dummy long)
   * @param recursive true for a {@code $jvmDirect} worker ({@code depth -
   *     1}), false for a total {@code $pure} leaf (plain {@code $pure}
   *     invoke, no depth or abort channel)
   * @param freeKeys lambda-lifted free variables to load before the formal
   *     arguments (empty for top-level members)
   */
  record JRecTarget(String method, List<Rep> formalReps, Rep resultRep, boolean recursive,
      List<String> freeKeys, List<Rep> freeReps, List<Rep> pureParams,
      List<Rep> resultLanes) {
    /** Legacy single-lane target (no explicit multi-lane result). */
    JRecTarget(String method, List<Rep> formalReps, Rep resultRep, boolean recursive,
        List<String> freeKeys, List<Rep> freeReps, List<Rep> pureParams) {
      this(method, formalReps, resultRep, recursive, freeKeys, freeReps, pureParams, List.of());
    }
    /**
     * Descriptor params for a {@code $jvmDirect} invoke (voids erased):
     * lambda-lifted free variables first, then the formal arguments —
     * exactly the worker method's positional convention.
     */
    List<Rep> callParams() {
      // B3: size for the no-void case; erasure only shrinks.
      List<Rep> out = new ArrayList<>(freeReps.size() + formalReps.size());
      for (Rep r : freeReps) {
        if (!r.isVoid()) {
          out.add(r);
        }
      }
      for (Rep r : formalReps) {
        if (!r.isVoid()) {
          out.add(r);
        }
      }
      return List.copyOf(out);
    }
  }

  /**
   * W24: linkage of one {@code $jvmDirect} worker: its own identity key,
   * formals (mutable locals for self-tail loop-back; null for erased
   * state formals), the depth countdown local, and whether the result is
   * a word. {@code formalReps} parallels {@code formals} with {@code
   * VOID} entries for erased positions.
   */
  record RecInfo(String selfKey, List<Rep> formalReps, List<Codegen.Local> formals,
      Codegen.Local depth, boolean wordResult, Rep resultRep, int freeCount,
      List<Rep> resultLanes) {
    /** Legacy single-lane worker (no scalarized multi-lane result). */
    RecInfo(String selfKey, List<Rep> formalReps, List<Codegen.Local> formals,
        Codegen.Local depth, boolean wordResult, Rep resultRep, int freeCount) {
      this(selfKey, formalReps, formals, depth, wordResult, resultRep, freeCount, List.of());
    }

    /** W278-s2c: whether this worker returns a scalarized multi-lane product. */
    boolean multiResult() {
      return isMultiLanes(resultLanes);
    }
  }

  /**
   * Codegen-provided construction context: constructor metadata plus index
   * allocation in the module's {@code cons} table, plus {@code $jvmDirect}
   * call-target resolution.
   */
  interface Ctx {
    ClassDesc thisClass();

    int consIndex(String key);

    int conTag(String key) throws Codegen.Failure;

    List<Rep> conFields(String key) throws Codegen.Failure;

    /**
     * W24b: whether {@code key} names a wired unboxed tuple constructor
     * ({@code Solo#}, {@code (##)}, {@code (#,#)}, ...). Tuple
     * applications carry no runtime object: the single non-void
     * component rides its own lane, all-void tuples erase to the dummy.
     */
    default boolean isTupleCon(String key) {
      return false;
    }

    /**
     * W24: resolve a same-module call target inside a {@code $jvmDirect}
     * worker: the fellow member's worker method, formal lanes, and result
     * lane. Null when the target has no worker (the analysis guarantees
     * every admitted worker's admitted targets resolve; known-but-
     * unadmitted targets deoptimize at the call site instead).
     */
    default JRecTarget recTarget(String key) {
      return null;
    }

    /**
     * W24b: whether {@code key} names a known same-module function
     * (top-level or lifted), even when it has no worker. Call sites to
     * known-but-unadmitted targets abort before the call so the eager
     * re-execution runs them exactly; unknown targets fail loudly.
     */
    default boolean isKnownFunction(String key) {
      return false;
    }

    /**
     * W24b: resolve a binding-site call name to its worker node key:
     * calls through a lambda-lifted local's name mean the synthetic
     * worker. The default is the identity (no lifted locals).
     */
    default String resolveKey(String key) {
      return key;
    }

    /**
     * W24b: static slot of a shared nullary constructor (Goal 0024
     * static reuse: the linker canonical slot, no allocation and no
     * charge), or null when the constructor allocates fresh. Mirrors the
     * eager {@code allocate} fast path exactly.
     */
    default Integer sharedNullaryIndex(String key) {
      return null;
    }

    /**
     * W24d: module statics slot of a same-module top-level data closure
     * referenced as a value argument (a floated literal or CAF). The
     * slot holds the object reference; the callee peeks and deoptimizes
     * when the cell is not yet WHNF. Null when the key is not such a
     * closure (fail-closed): the default admits nothing, so emission
     * stays on locals and literals exactly as before.
     */
    default Integer staticClosureIndex(String key) {
      return null;
    }

    /**
     * W24b: ordered constructor keys for a {@code tagToEnum#} result
     * tycon (entry {@code t} is the constructor with JSTG tag {@code t+1}),
     * or null when the tycon cannot be resolved (fail-closed).
     */
    default List<String> tagToEnumKeys(String tyconKey) {
      return null;
    }
  }

  /**
   * B3: memoized worker-descriptor cache. The same worker signature is
   * requested once per worker definition and again at every call site, so
   * the miss path builds the descriptor array directly (no growth rounds
   * or copy) and every repeat call pays one memo probe instead of a fresh
   * descriptor parse. Keys are immutable snapshots (free when callers pass
   * immutable lists); distinct worker signatures are bounded by the lane
   * combinations, so the memo stays tiny even in a long-lived daemon.
   */
  private record JvmDirectMtKey(List<Rep> params, Rep result, List<Rep> lanes) {}

  private static final ConcurrentHashMap<JvmDirectMtKey, MethodTypeDesc> JVM_DIRECT_MT_CACHE =
      new ConcurrentHashMap<>();

  /**
   * W24b: method type of a {@code $jvmDirect} worker entry: {@code
   * (Fiber, formals in order, int depth) -> long} for word results
   * (including the void dummy), {@code -> Object} for reference results.
   * Lanes ride {@link FloatLaneLowering#laneDesc} exactly like the
   * {@code $pure} family; erased state formals take no parameter. No
   * abort cell travels with the call: bailouts set {@code
   * f.jvmDirectAbort} directly (plus the anti-retry cooldown), which the
   * entry bridge observes.
   */
  static MethodTypeDesc jvmDirectMt(List<Rep> params, Rep result) {
    return jvmDirectMt(params, result, List.of());
  }

  /**
   * W278-s2c: like {@link #jvmDirectMt(List, Rep)} but a 2-3 word-lane
   * strict-product result returns the scalarized {@code UnboxedRet}
   * carrier ({@code RetWW}/{@code RetWWW}) instead of one lane: callers
   * extract the {@code w0..} fields into locals at the call site, so the
   * carrier is escape-analysis scalarized and no boxed {@code Con}
   * product crosses the call. Empty lanes keep the legacy descriptor
   * byte-identically (same cache key shape as before this overload).
   */
  static MethodTypeDesc jvmDirectMt(List<Rep> params, Rep result, List<Rep> lanes) {
    // B3: the snapshot is free for immutable lane lists and keeps the key
    // safe when a caller passes a mutable list.
    List<Rep> laneCopy = lanes == null ? List.of() : List.copyOf(lanes);
    JvmDirectMtKey key = new JvmDirectMtKey(List.copyOf(params), result, laneCopy);
    MethodTypeDesc hit = JVM_DIRECT_MT_CACHE.get(key);
    if (hit != null) {
      return hit;
    }
    ClassDesc[] ps = new ClassDesc[params.size() + 2];
    ps[0] = Codegen.CD_FIBER;
    for (int i = 0; i < params.size(); i++) {
      ps[i + 1] = FloatLaneLowering.laneDesc(params.get(i));
    }
    ps[params.size() + 1] = CD_int;
    ClassDesc carrier = isMultiLanes(laneCopy) ? carrierClass(laneCopy) : null;
    MethodTypeDesc mt = MethodTypeDesc.of(
        carrier != null ? carrier : FloatLaneLowering.laneDesc(result), ps);
    JVM_DIRECT_MT_CACHE.put(key, mt);
    return mt;
  }

  /** W278-s2c: {@code UnboxedRet} carrier class of a multi-lane result. */
  static ClassDesc carrierClass(List<Rep> lanes) {
    return PureWorkerLowering.carrierClassFor(lanes);
  }

  /**
   * W278-s2c: carrier constructor descriptor for all-word lanes:
   * {@code (long, ...)} with one long per lane, in lane order (the
   * {@code w0, w1, w2} field order of {@code RetWW}/{@code RetWWW}).
   */
  static MethodTypeDesc carrierCtorMt(List<Rep> lanes) {
    ClassDesc[] ps = new ClassDesc[lanes.size()];
    java.util.Arrays.fill(ps, CD_long);
    return MethodTypeDesc.of(CD_void, ps);
  }

  /**
   * W24b: non-void formal reps of a closure in order (the worker method
   * parameters; erased state formals take no slot).
   */
  static List<Rep> methodParams(Closure cl) {
    // B3: size for the no-void case; erasure only shrinks.
    List<Rep> ps = new ArrayList<>(cl.args().size());
    for (Binder a : cl.args()) {
      if (!isVoidFormal(a)) {
        ps.add(a.reps().get(0));
      }
    }
    return List.copyOf(ps);
  }

  /**
   * W24: emit the body of a {@code b<N>$jvmDirect} worker. The method
   * signature is {@code (Fiber, formals.., int depth) -> long/Object}.
   * The entry bridges own the {@code shouldEnter} gate, so the worker
   * emits no probe at offset 0. The body runs in tail position from a
   * loop header: tail calls within the SCC either loop back (self) or
   * invoke the sibling worker with {@code depth - 1} (mutual); non-tail
   * calls pass {@code depth - 1} and propagate the abort flag. Failed
   * speculation (depth exhaustion, total-step exhaustion, multi-fiber
   * quantum expiry, shape deopts) jumps to the shared abort block at
   * the end, which sets {@code
   * f.jvmDirectAbort} plus the cooldown; transient scheduler preemption
   * (polls, checking/async/limit gates) jumps to the yield block, which
   * sets the flag with zero cooldown. Both return a dummy value, so the
   * entry bridge can run the explicit-stack fallback.
   */
  // ---------------- Note [Compact $jvmDirect backedge guards] ----------------
  // Every recursive backedge (non-tail value call, mutual-tail call,
  // self-tail loop-back) carries the same three bounded-accelerator
  // guards: the per-backedge async poll, the sliding-window fuel
  // countdown, and the depth countdown (INV-STACK-001..005 /
  // INV-RTS-002: the worker stays a bounded accelerator that bounces on
  // fuel exhaustion, async interrupt, or overflow instead of growing the
  // Java stack). The guards below keep every one of those observations
  // with identical order and identical abort/yield targets, but emit
  // less bytecode per site so small scalar workers (multi-argument
  // unboxed self-recursion, two-branch exponential recursion,
  // single-accumulator loops) stay well under the C2/Graal inline
  // budgets while larger workers shrink proportionally:
  //   (a) single fast poll: the async poll runs once up front instead
  //       of once on the mid-quantum and once on the boundary path;
  //       both successors already polled, so every lane still polls
  //       exactly once per backedge.
  //   (b) int quantum countdown: JVM_DIRECT_QUANTUM (4096) fits the int
  //       lane, so the per-backedge decrement drops the long compare
  //       pair (lconst_0/lcmp) for a direct ifle. The accumulator stays
  //       long (quantumSlowPath contract); only the thread-local window
  //       narrows, and it never leaves [0, QUANTUM].
  //   (c) store-then-classify slow dispatch: the quantumSlowPath answer
  //       parks in the steps local and classifies against shared
  //       yield/abort blocks with an empty stack, instead of a
  //       dup2-kept copy with per-site pop2 unwinds.
  //   (d) shared non-tail unwind: after a non-tail call the abort flag
  //       set by the callee unwinds through one method-shared
  //       dummy-return block (no flag, no cooldown: the callee already
  //       decided) instead of one inlined return per site.
  //   (e) staged parallel copies: a self-tail/inline-join backedge
  //       stages only the actuals whose source local the same copy
  //       overwrites; literals, statics slots, and disjoint temps move
  //       directly. Staged sources are immune (they ride temporaries)
  //       and direct sources are disjoint from every store, so the
  //       parallel-copy semantics are unchanged.
  // All five apply uniformly to every admitted worker (no names,
  // symbols, arities, or constants are tested); misses simply keep the
  // previous, equally correct shape.
  // ---------------- Note [Tight scalar worker materialization] ----------------
  // P0 B3 tightens the last redundant materialization left in scalar
  // worker emission so small direct loops (multi-argument arithmetic
  // loops, unsigned-guarded Word/Word64 loop exits, variable-headed
  // case dispatch over ByteArray/Addr primop values) stay well under
  // the C2/Graal inline budgets. The change is shape-keyed only (a
  // bare through-ticks variable in an agreeing-lane local; zero
  // benchmark, symbol, arity, or constant special-casing), and every
  // miss keeps the previous equally correct shape:
  //   (c) scrutinee-local reuse in word cases: a case over a bare
  //       variable already resident in a word-lane local dispatches from
  //       that local (see Emitter#scrutineeLocal) instead of spilling a
  //       fresh copy, saving one store plus one local per such case.
  //       The dispatch reads the local exactly as the spill would; arms
  //       address the value through the case binder (which aliases or
  //       copies through its own discipline); binder slots are
  //       write-once and loop-back write-backs target entry formals only
  //       (distinct monotone-allocated slots), so no later store
  //       clobbers the reused local. A dynamic higher-order scrutinee
  //       always carries call arguments, so it never matches the
  //       bare-variable shape and still devirtualizes as before. Fuel,
  //       depth, async/yield, and abort-gate emission is untouched on
  //       every path (INV-STACK-001..005, INV-RTS-001..004), and any lane
  //       or shape surprise fails closed to the legacy spill.
  static void emitJvmDirect(Codegen.Method m, Closure cl, Ctx ctx, RecInfo info)
      throws Codegen.Failure {
    Map<String, Codegen.Local> env = new LinkedHashMap<>(m.locals);
    Emitter emitter = new Emitter(m, ctx, env);
    emitter.rec = info;
    emitter.invariants = PureWorkerLowering.loopInvariantRefParams(cl, info.selfKey());
    emitter.loopHead = m.cb.newLabel();
    emitter.abortLab = m.cb.newLabel();
    emitter.depthAbortLab = m.cb.newLabel();
    emitter.thunkAbortLab = m.cb.newLabel();
    emitter.yieldAbortLab = m.cb.newLabel();
    // See Note [Compact $jvmDirect backedge guards] (shared unwind).
    emitter.unwindLab = m.cb.newLabel();
    emitter.entryGates(cl);
    emitter.steps = m.alloc(false);
    m.cb.lconst_0();
    emitter.storeLocal(emitter.steps);
    emitter.qFuel = m.alloc(false);
    // See Note [Compact $jvmDirect backedge guards] (int countdown): the
    // wide local's first slot carries the int window.
    m.cb.ldc(JvmDirectSupport.JVM_DIRECT_QUANTUM);
    m.cb.istore(emitter.qFuel.slot());
    // W28F-3F: counted Integer recurrence loops lower to one pre-trained
    // RTS loop runner (zero per-round allocation). Anything the planner
    // refuses falls through to the normal worker below, so a planner
    // miss is a missed optimization, never a miscompile.
    if (!info.wordResult()) {
      CountedIntegerLoopPlan counted = CountedIntegerLoopPlan.tryPlanQuiet(cl, ctx, info, emitter.env);
      if (counted != null) {
        counted.emit(emitter);
        emitEpilogue(emitter);
        return;
      }
    }
    // W31: hoist loop-invariant higher-order resolutions before the
    // loop header (outside the fuel-counted loop): one resolve per
    // entry, so the hot loop carries only the monomorphic handle load.
    // A site the hoist skips (non-invariant function, unknowable lane)
    // resolves inline at the site instead; both paths share the miss
    // bounce below, so skipping is a missed optimization, never a
    // miscompile (committed on: W31 graduate, no kill switch).
    emitter.hoistInvariantHo(cl);
    emitter.emitBignumEntryRefWhnf(cl);
    // W24c: the header is fallthrough-live from the entry gates.
    emitter.live = true;
    m.cb.labelBinding(emitter.loopHead);
    try {
      emitter.tail(cl.body());
    } catch (DeadCode d) {
      // W24c: the body ended terminally on every path (a whole-body
      // deopt, or returns/loop-backs throughout): the live prefix plus
      // any deopt jump already emitted stay; fall through to the abort
      // block with no dead bytecode between.
    }
    // W24c: every bound label carries an incoming edge, and every wholly
    // unreferenced label stays unbound. The classfile backend replaces a
    // dead bound-label region with nop/athrow filler plus Throwable
    // StackMapTable frames (which the Loader allowlist refuses), so the
    // tail position — never fallthrough-live — hosts a block exactly
    // when referenced. Deferred labels (dead-only references) alias the
    // abort offset when the abort block carries a live edge, else the
    // first live block head; the abort block is emitted at the end
    // exactly when referenced. Case-join labels bound dead are
    // provably unreferenced (arm-end transfers emit only on live
    // fallthrough, and tail joins never transfer), so {@link #bindJoin}
    // drops them instead of deferring.
    emitEpilogue(emitter);
  }

  /**
   * W28F-3F: shared worker-method tail (abort-block binding discipline,
   * see the {@code emitJvmDirect} tail note). Extracted so the counted
   * {@code Integer} loop path commits through the identical epilogue.
   */
  static void emitEpilogue(Emitter emitter) {
    if (!emitter.thunkAbortEdgeLive && emitter.thunkRefd) {
      emitter.deferred.add(emitter.thunkAbortLab);
    }
    if (!emitter.yieldAbortEdgeLive && emitter.yieldRefd) {
      emitter.deferred.add(emitter.yieldAbortLab);
    }
    if (!emitter.depthAbortEdgeLive && emitter.depthRefd) {
      emitter.deferred.add(emitter.depthAbortLab);
    }
    // See Note [Compact $jvmDirect backedge guards] (shared unwind).
    if (!emitter.unwindEdgeLive && emitter.unwindRefd) {
      emitter.deferred.add(emitter.unwindLab);
    }
    // W24d: the abort block is emitted exactly when a live edge reaches
    // it. A merely referenced abort label (every reference from dead
    // code) must never host emitted instructions: unreachable bytes are
    // replaced with nop/athrow plus Throwable StackMapTable frames the
    // Loader refuses. Such dead-only leftovers bind trailing with
    // nothing after them (a zero-length dead region needs no patching
    // and carries no frame), never as a dead block.
    boolean abortHere = emitter.abortEdgeLive;
    boolean depthHere = emitter.depthAbortEdgeLive;
    // See Note [Compact $jvmDirect backedge guards] (shared unwind).
    boolean unwindHere = emitter.unwindEdgeLive;
    if (emitter.thunkAbortEdgeLive) {
      emitter.live = true;
      emitter.m.cb.labelBinding(emitter.thunkAbortLab);
      if (!abortHere && !depthHere && !unwindHere) {
        for (Label d : emitter.deferred) {
          emitter.m.cb.labelBinding(d);
        }
        emitter.deferred.clear();
      }
      emitter.emitAbortThunkPeek();
    }
    if (emitter.yieldAbortEdgeLive) {
      emitter.live = true;
      emitter.m.cb.labelBinding(emitter.yieldAbortLab);
      if (!abortHere && !depthHere && !unwindHere && !emitter.deferred.isEmpty()) {
        for (Label d : emitter.deferred) {
          emitter.m.cb.labelBinding(d);
        }
        emitter.deferred.clear();
      }
      emitter.emitAbortYield();
    }
    if (depthHere) {
      emitter.live = true;
      emitter.m.cb.labelBinding(emitter.depthAbortLab);
      if (!abortHere && !unwindHere && !emitter.deferred.isEmpty()) {
        for (Label d : emitter.deferred) {
          emitter.m.cb.labelBinding(d);
        }
        emitter.deferred.clear();
      }
      emitter.emitAbortDepth();
    }
    if (unwindHere) {
      emitter.live = true;
      emitter.m.cb.labelBinding(emitter.unwindLab);
      if (!abortHere && !emitter.deferred.isEmpty()) {
        for (Label d : emitter.deferred) {
          emitter.m.cb.labelBinding(d);
        }
        emitter.deferred.clear();
      }
      emitter.returnDummy();
    }
    if (abortHere) {
      emitter.live = true;
      emitter.m.cb.labelBinding(emitter.abortLab);
      for (Label d : emitter.deferred) {
        emitter.m.cb.labelBinding(d);
      }
      emitter.emitAbort();
    } else {
      // W24d: no live abort edge, so every remaining reference is from
      // dead code. Bind the leftovers trailing with no instructions
      // after them (see the abortHere note); leaving a referenced label
      // unbound fails the build even when the reference is dead.
      if (emitter.abortRefd) {
        emitter.m.cb.labelBinding(emitter.abortLab);
      }
      for (Label d : emitter.deferred) {
        emitter.m.cb.labelBinding(d);
      }
      emitter.deferred.clear();
    }
  }

  /**
   * W28F-3F: lowering plan for one general self-recursive counted {@code
   * Integer} recurrence loop to {@link BigNatOps#runCountedIntegerLoop}.
   *
   * <p>Shape (fail-closed {@code null} on anything else): {@code cl} takes
   * an accumulator ({@code LIFTED}) and a counter ({@code INT}/{@code WORD}
   * lane) in either order with optional extra formals passed unchanged at
   * the self-tail call; an optional leading {@code case acc of acc1
   * { default -> ... }} WHNF unwrap; a header {@code case r `cmp` limit}
   * with one exit arm (no self call) and one step arm; a step body of
   * nested ticks, {@code IS} {@code ConRhs} lets, single-default word
   * and lifted cases, two-arm scalar conditional selects, and {@code
   * integerAdd/Sub/Mul/Mod/Quot/Rem} applications ending at the unique
   * self-tail call.
   *
   * <p>Word and int instructions partition into a hoisted pre-round
   * program and the per-round program by a taint analysis: counter
   * register 0 and accumulator register 0 start tainted, invariant
   * inputs start clean, and every fresh register defaults tainted. An
   * instruction whose destinations and sources are all clean and which
   * cannot fault ({@code MOD}/{@code QUOT}/{@code REM} always stay in
   * the per-round program) is appended to the pre-round program;
   * everything else goes per-round and taints its destination. Fresh
   * registers are allocated monotonically (at most one write each), so
   * an untainted register provably carries a loop-invariant value.
   *
   * <p>W34AV: admitted graphs additionally lower directly to typed JVM
   * bytecode (See Note [Counted-Arith Direct Lowering]): word registers
   * ride {@code long} locals, int registers ride {@code Con} locals, and
   * every quad emits its operation inline. The hot path allocates no
   * entry arrays and runs no prelude interpreter; the legacy runner
   * stays as the fail-closed slow path for helper faults.
   */
  static final class CountedIntegerLoopPlan {
    /** One {@code long[]} initializer: a literal or a word local. */
    record WordInit(boolean isLit, long lit, Ident var) {}

    /** Fail-closed planner refusal (caught in {@link #tryPlanQuiet}). */
    static final class PlanFail extends RuntimeException {
      @java.io.Serial
      private static final long serialVersionUID = 1L;
    }

    int cmpOp;
    Expr exitRhs;
    boolean exitUsesR;
    Ident accIdent;
    String accKey;
    String accAliasKey;
    Ident rIdent;
    String rKey;
    /**
     * W34AP: boxed-{@code Int} limit support. When the header compares the
     * counter against a variable unboxed from a loop-invariant box by one
     * strict single-arm {@code I#} case (the shape GHC leaves for a boxed
     * trip count, e.g. arithKernel's {@code rounds}), {@code limitWordKey}
     * is the unboxed word and {@code limitBoxedKey} its boxed source;
     * {@code limitIsBoxed} commits the header to that unboxed word. All
     * three stay null/false for literal and word-local limits.
     */
    String limitBoxedKey;
    String limitWordKey;
    boolean limitIsBoxed;
    final List<Ident> invRefIdents = new ArrayList<>();
    final List<WordInit> wordInits = new ArrayList<>();
    String preProg = "";
    String bodyProg = "";

    private Ctx ctx;
    private RecInfo info;
    private Map<String, Codegen.Local> env;
    private Closure cl;
    private final Map<String, Integer> wordEnv = new HashMap<>();
    private final Map<String, Integer> intEnv = new HashMap<>();
    private final Map<String, Integer> invWordVarRegs = new HashMap<>();
    private final Map<Long, Integer> invWordLitRegs = new HashMap<>();
    private final Map<String, Integer> invRefRegs = new HashMap<>();
    private final List<int[]> pre = new ArrayList<>();
    private final List<int[]> body = new ArrayList<>();
    private final boolean[] wTainted = new boolean[64];
    private final boolean[] iTainted = new boolean[64];
    // [0..31] hold loop-carried reg 0 + loop-invariant init slots (1-to-1
    // with wordInits / invRefIdents); [32..63] hold temporaries.
    private int wInvNext = 2;
    private int wTmpNext = 32;
    private int iInvNext = 1;
    private int iTmpNext = 32;

    /** Fail-closed entry: any refusal or error means the normal worker. */
    static CountedIntegerLoopPlan tryPlanQuiet(Closure cl, Ctx ctx, RecInfo info,
        Map<String, Codegen.Local> env) {
      try {
        return tryPlan(cl, ctx, info, env);
      } catch (PlanFail e) {
        return null;
      } catch (RuntimeException e) {
        if (System.getProperty("jvmDirect.debug") != null) {
          System.err.println("W28F-3F counted-loop miss " + info.selfKey() + ": " + e);
        }
        return null;
      }
    }

    static CountedIntegerLoopPlan tryPlan(Closure cl, Ctx ctx, RecInfo info,
        Map<String, Codegen.Local> env) {
      CountedIntegerLoopPlan p = new CountedIntegerLoopPlan();
      p.ctx = ctx;
      p.info = info;
      p.env = env;
      p.cl = cl;
      List<Binder> nonVoid = new ArrayList<>();
      for (Binder b : cl.args()) {
        if (!isVoidFormal(b)) {
          nonVoid.add(b);
        }
      }
      Binder accB = null;
      Binder rB = null;
      for (Binder b : nonVoid) {
        Rep rep = singleRep(b);
        if (rep == null || rep.isVoid()) {
          throw new PlanFail();
        }
        if (rep.isRef() && accB == null) {
          accB = b;
        } else if (isWordKind(rep.kind()) && rB == null) {
          rB = b;
        }
      }
      if (accB == null || rB == null || accB == rB) {
        throw new PlanFail();
      }
      if (accB.reps().get(0).kind() != Rep.Kind.LIFTED) {
        throw new PlanFail();
      }
      p.accIdent = accB.id();
      p.accKey = p.accIdent.key();
      p.rIdent = rB.id();
      p.rKey = p.rIdent.key();
      Expr body = skipTicks(cl.body());
      if (body instanceof CaseE cu
          && cu.scrut() instanceof App au
          && au.args().isEmpty()
          && au.fun().key().equals(p.accKey)
          && cu.alts() != null
          && cu.alts().size() == 1
          && "default".equals(cu.alts().get(0).c())) {
        Rep abr = singleRep(cu.binder());
        if (abr != null && !abr.isVoid() && !abr.isRef()) {
          throw new PlanFail();
        }
        if (abr != null && !abr.isVoid()) {
          p.accAliasKey = cu.binder().id().key();
        }
        body = skipTicks(cu.alts().get(0).rhs());
      }
      body = peelBoxedLimit(p, body, env);
      if (!(body instanceof CaseE hc)) {
        throw new PlanFail();
      }
      if (!(hc.scrut() instanceof OpE cmp) || cmp.op() == null
          || !"primop".equals(cmp.op().k())) {
        throw new PlanFail();
      }
      int base = baseCmp(cmp.op().name());
      if (cmp.args() == null || cmp.args().size() != 2) {
        throw new PlanFail();
      }
      Arg a0 = cmp.args().get(0);
      Arg a1 = cmp.args().get(1);
      boolean rOnLeft;
      Arg limitArg;
      if (isVarKey(a0, p.rKey)) {
        rOnLeft = true;
        limitArg = a1;
      } else if (isVarKey(a1, p.rKey)) {
        rOnLeft = false;
        limitArg = a0;
      } else {
        throw new PlanFail();
      }
      Long limitLit = litArgValue(limitArg);
      Ident limitIdent = null;
      if (limitLit == null) {
        if (!(limitArg instanceof VarArg va)) {
          throw new PlanFail();
        }
        String k = va.id().key();
        if (k.equals(p.rKey) || k.equals(p.accKey)
            || (p.accAliasKey != null && k.equals(p.accAliasKey))) {
          throw new PlanFail();
        }
        if (p.limitWordKey != null && k.equals(p.limitWordKey)) {
          p.limitIsBoxed = true;
          limitIdent = va.id();
        } else {
          if (p.limitWordKey != null) {
            throw new PlanFail();
          }
          Codegen.Local l = env.get(k);
          if (l == null || l.ref()) {
            throw new PlanFail();
          }
          limitIdent = va.id();
        }
      }
      if (hc.alts() == null || hc.alts().size() != 2) {
        throw new PlanFail();
      }
      Alt dAlt = null;
      Alt lAlt = null;
      for (Alt a : hc.alts()) {
        if ("default".equals(a.c())) {
          if (dAlt != null) {
            throw new PlanFail();
          }
          dAlt = a;
        } else if ("lit".equals(a.c()) && a.lit() != null) {
          if (lAlt != null) {
            throw new PlanFail();
          }
          lAlt = a;
        } else {
          throw new PlanFail();
        }
      }
      if (dAlt == null || lAlt == null) {
        throw new PlanFail();
      }
      long litVal;
      try {
        litVal = Emitter.litWord(lAlt.lit());
      } catch (Codegen.Failure e) {
        throw new PlanFail();
      }
      if (litVal != 0L && litVal != 1L) {
        throw new PlanFail();
      }
      String selfKey = info.selfKey();
      boolean dSelf = containsSelfCall(dAlt.rhs(), ctx, selfKey);
      boolean lSelf = containsSelfCall(lAlt.rhs(), ctx, selfKey);
      Expr stepRhs;
      boolean exitIsLit;
      if (dSelf && !lSelf) {
        stepRhs = dAlt.rhs();
        p.exitRhs = lAlt.rhs();
        exitIsLit = true;
      } else if (lSelf && !dSelf) {
        stepRhs = lAlt.rhs();
        p.exitRhs = dAlt.rhs();
        exitIsLit = false;
      } else {
        throw new PlanFail();
      }
      boolean needTrue = exitIsLit ? litVal == 1L : litVal != 1L;
      int dir = rOnLeft ? base : flipCmp(base);
      p.cmpOp = needTrue ? dir : negCmp(dir);
      if (p.limitWordKey != null && !p.limitIsBoxed) {
        throw new PlanFail();
      }
      p.exitUsesR = containsVarRef(p.exitRhs, p.rKey);
      if (p.limitIsBoxed && containsVarRef(p.exitRhs, p.limitWordKey)) {
        throw new PlanFail();
      }
      p.wordEnv.put(p.rKey, 0);
      p.intEnv.put(p.accKey, 0);
      if (p.accAliasKey != null) {
        p.intEnv.put(p.accAliasKey, 0);
      }
      p.wTainted[0] = true;
      p.iTainted[0] = true;
      p.wordInits.add(new WordInit(false, 0L, p.rIdent));
      if (limitLit != null) {
        p.wordInits.add(new WordInit(true, limitLit, null));
      } else {
        p.wordInits.add(new WordInit(false, 0L, limitIdent));
      }
      p.compileStep(skipTicks(stepRhs), nonVoid);
      p.preProg = encodeQuads(p.pre);
      p.bodyProg = encodeQuads(p.body);
      return p;
    }

    /**
     * W34AP: peel one strict single-arm {@code I#} unbox of a loop-
     * invariant boxed limit. GHC leaves {@code case rounds of _ { I# y
     * -> ... }} around the header when the trip count is a boxed {@code
     * Int} (e.g. arithKernel's {@code rounds}); the unbox runs once per
     * worker entry, so the unboxed word is loop-invariant and the emit
     * prologue materializes it (forcing the box or bailing to the eager
     * path, exactly as the original case would). Records the boxed source
     * in {@code limitBoxedKey} and the unboxed word in {@code
     * limitWordKey}; returns the input unchanged when the body is not
     * exactly one conforming unbox (the header check below then fails
     * closed as before).
     */
    static Expr peelBoxedLimit(CountedIntegerLoopPlan p, Expr body,
        Map<String, Codegen.Local> env) {
      if (!(body instanceof CaseE ub) || ub.alts() == null || ub.alts().size() != 1) {
        return body;
      }
      Alt ua = ub.alts().get(0);
      if (!"data".equals(ua.c()) || ua.con() == null
          || !"I#".equals(ua.con().name())
          || !"GHC.Internal.Types".equals(ua.con().module())
          || ua.binders() == null || ua.binders().size() != 1) {
        return body;
      }
      if (!(ub.scrut() instanceof App su) || su.args() == null || !su.args().isEmpty()
          || su.fun() == null) {
        return body;
      }
      String boxKey = su.fun().key();
      if (boxKey.equals(p.rKey) || boxKey.equals(p.accKey)
          || (p.accAliasKey != null && boxKey.equals(p.accAliasKey))) {
        return body;
      }
      Codegen.Local boxLocal = env.get(boxKey);
      if (boxLocal == null || !boxLocal.ref()) {
        return body;
      }
      Rep wordRep = singleRep(ua.binders().get(0));
      if (wordRep == null || !isWordKind(wordRep.kind())) {
        return body;
      }
      String wordKey = ua.binders().get(0).id().key();
      if (wordKey.equals(p.rKey) || wordKey.equals(p.accKey)
          || (p.accAliasKey != null && wordKey.equals(p.accAliasKey))) {
        return body;
      }
      if (ub.binder() != null && containsVarRef(ua.rhs(), ub.binder().id().key())) {
        return body;
      }
      p.limitBoxedKey = boxKey;
      p.limitWordKey = wordKey;
      return skipTicks(ua.rhs());
    }

    // W28F-3F: step compilers (ticks, IS lets, single-default cases,
    // two-arm scalar selects, bignum applications, self-tail calls).

    void compileStep(Expr e, List<Binder> nonVoid) {
      if (e instanceof TickE t) {
        compileStep(t.body(), nonVoid);
        return;
      }
      if (e instanceof LetE l) {
        if (l.rec() || l.noEscape()) {
          throw new PlanFail();
        }
        if (l.binds() == null) {
          throw new PlanFail();
        }
        for (Bind b : l.binds()) {
          if (!(b.rhs() instanceof ConRhs cr)) {
            throw new PlanFail();
          }
          int wsrc = isWordConRhs(cr);
          int dst = freshI();
          emitIFromW(dst, wsrc);
          intEnv.put(b.binder().id().key(), dst);
        }
        compileStep(l.body(), nonVoid);
        return;
      }
      if (e instanceof CaseE c) {
        if (containsSelfCall(c.scrut(), ctx, info.selfKey())) {
          throw new PlanFail();
        }
        if (c.alts() == null || c.alts().size() != 1
            || !"default".equals(c.alts().get(0).c())) {
          throw new PlanFail();
        }
        Binder b = c.binder();
        Rep br = singleRep(b);
        if (br == null || br.isVoid()) {
          compileStep(c.alts().get(0).rhs(), nonVoid);
          return;
        }
        if (isWordKind(br.kind())) {
          wordEnv.put(b.id().key(), compileWordExpr(c.scrut()));
          compileStep(c.alts().get(0).rhs(), nonVoid);
          return;
        }
        if (br.isRef()) {
          intEnv.put(b.id().key(), compileIntExpr(c.scrut()));
          compileStep(c.alts().get(0).rhs(), nonVoid);
          return;
        }
        throw new PlanFail();
      }
      if (e instanceof App app) {
        compileSelfTail(app, nonVoid);
        return;
      }
      throw new PlanFail();
    }

    void compileSelfTail(App app, List<Binder> nonVoid) {
      if (!ctx.resolveKey(app.fun().key()).equals(info.selfKey())) {
        throw new PlanFail();
      }
      if (app.args() == null
          || app.args().size() + info.freeCount() != info.formalReps().size()) {
        throw new PlanFail();
      }
      int ai = 0;
      int nextAcc = -1;
      int nextR = -1;
      for (Binder fb : cl.args()) {
        if (isVoidFormal(fb)) {
          continue;
        }
        if (ai >= app.args().size()) {
          throw new PlanFail();
        }
        Arg actual = app.args().get(ai++);
        String fk = fb.id().key();
        if (fk.equals(accKey)) {
          nextAcc = resolveIntArg(actual);
        } else if (fk.equals(rKey)) {
          nextR = resolveWordArg(actual);
        } else if (!(actual instanceof VarArg va) || !va.id().key().equals(fk)) {
          throw new PlanFail();
        }
      }
      if (ai != app.args().size() || nextAcc < 0 || nextR < 0) {
        throw new PlanFail();
      }
      if (nextAcc != 0) {
        emitIntMov(0, nextAcc);
      }
      if (nextR != 0) {
        emitWMov(0, nextR);
      }
    }

    int compileWordExpr(Expr e) {
      if (e instanceof TickE t) {
        return compileWordExpr(t.body());
      }
      if (e instanceof LitE le) {
        long v;
        try {
          v = Emitter.litWord(le.lit());
        } catch (Codegen.Failure ex) {
          throw new PlanFail();
        }
        return internWordLit(v);
      }
      if (e instanceof App app && app.args() != null && app.args().isEmpty()) {
        Integer r = wordEnv.get(app.fun().key());
        if (r != null) {
          return r;
        }
        Codegen.Local l = env.get(app.fun().key());
        if (l != null && !l.ref()) {
          return internWordVar(app.fun());
        }
        throw new PlanFail();
      }
      if (e instanceof OpE op && op.op() != null && "primop".equals(op.op().k())) {
        if (op.args() == null) {
          throw new PlanFail();
        }
        String n = op.op().name();
        if ("+#".equals(n) || "-#".equals(n) || "*#".equals(n)) {
          if (op.args().size() != 2) {
            throw new PlanFail();
          }
          int a = resolveWordArg(op.args().get(0));
          int b = resolveWordArg(op.args().get(1));
          int dst = freshW();
          int wop = "+#".equals(n) ? BigNatOps.COUNTED_OP_W_ADD
              : "-#".equals(n) ? BigNatOps.COUNTED_OP_W_SUB : BigNatOps.COUNTED_OP_W_MUL;
          emitW2(wop, dst, a, b);
          return dst;
        }
        if ("negateInt#".equals(n)) {
          if (op.args().size() != 1) {
            throw new PlanFail();
          }
          int a = resolveWordArg(op.args().get(0));
          int dst = freshW();
          emitW1(BigNatOps.COUNTED_OP_W_NEG, dst, a);
          return dst;
        }
        int wop = cmpWordOp(n);
        if (wop < 0 || op.args().size() != 2) {
          throw new PlanFail();
        }
        int a = resolveWordArg(op.args().get(0));
        int b = resolveWordArg(op.args().get(1));
        int dst = freshW();
        emitW2(wop, dst, a, b);
        return dst;
      }
      if (e instanceof CaseE c) {
        if (containsSelfCall(c.scrut(), ctx, info.selfKey())) {
          throw new PlanFail();
        }
        if (c.alts() != null && c.alts().size() == 1
            && "default".equals(c.alts().get(0).c())) {
          Binder b = c.binder();
          Rep br = singleRep(b);
          if (br != null && !br.isVoid() && !isWordKind(br.kind())) {
            throw new PlanFail();
          }
          int r = compileWordExpr(c.scrut());
          if (br != null && !br.isVoid()) {
            wordEnv.put(b.id().key(), r);
          }
          return compileWordExpr(c.alts().get(0).rhs());
        }
        return compileWordSel(c);
      }
      throw new PlanFail();
    }

    int compileWordSel(CaseE c) {
      if (!(c.scrut() instanceof OpE op) || op.op() == null
          || !"primop".equals(op.op().k())) {
        throw new PlanFail();
      }
      int wop = cmpWordOp(op.op().name());
      if (wop < 0 || op.args() == null || op.args().size() != 2) {
        throw new PlanFail();
      }
      if (c.alts() == null || c.alts().size() != 2) {
        throw new PlanFail();
      }
      Alt dAlt = null;
      Alt lAlt = null;
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          if (dAlt != null) {
            throw new PlanFail();
          }
          dAlt = a;
        } else if ("lit".equals(a.c()) && a.lit() != null) {
          if (lAlt != null) {
            throw new PlanFail();
          }
          lAlt = a;
        } else {
          throw new PlanFail();
        }
      }
      if (dAlt == null || lAlt == null) {
        throw new PlanFail();
      }
      long litVal;
      try {
        litVal = Emitter.litWord(lAlt.lit());
      } catch (Codegen.Failure e) {
        throw new PlanFail();
      }
      if (litVal != 0L && litVal != 1L) {
        throw new PlanFail();
      }
      int ca = resolveWordArg(op.args().get(0));
      int cb = resolveWordArg(op.args().get(1));
      int cond = freshW();
      emitW2(wop, cond, ca, cb);
      Rep br = singleRep(c.binder());
      if (br != null && !br.isVoid()) {
        if (!isWordKind(br.kind())) {
          throw new PlanFail();
        }
        wordEnv.put(c.binder().id().key(), cond);
      }
      int tReg = compileWordExpr(litVal == 1L ? lAlt.rhs() : dAlt.rhs());
      int fReg = compileWordExpr(litVal == 1L ? dAlt.rhs() : lAlt.rhs());
      int dst = freshW();
      emitWSel(dst, cond, tReg, fReg);
      return dst;
    }

    int compileIntExpr(Expr e) {
      if (e instanceof TickE t) {
        return compileIntExpr(t.body());
      }
      if (e instanceof LetE l) {
        if (l.rec() || l.noEscape()) {
          throw new PlanFail();
        }
        if (l.binds() == null) {
          throw new PlanFail();
        }
        for (Bind b : l.binds()) {
          if (!(b.rhs() instanceof ConRhs cr)) {
            throw new PlanFail();
          }
          int wsrc = isWordConRhs(cr);
          int dst = freshI();
          emitIFromW(dst, wsrc);
          intEnv.put(b.binder().id().key(), dst);
        }
        return compileIntExpr(l.body());
      }
      if (e instanceof CaseE c) {
        if (containsSelfCall(c.scrut(), ctx, info.selfKey())) {
          throw new PlanFail();
        }
        if (c.alts() == null || c.alts().size() != 1
            || !"default".equals(c.alts().get(0).c())) {
          throw new PlanFail();
        }
        Binder b = c.binder();
        Rep br = singleRep(b);
        if (br == null || br.isVoid()) {
          return compileIntExpr(c.alts().get(0).rhs());
        }
        if (isWordKind(br.kind())) {
          wordEnv.put(b.id().key(), compileWordExpr(c.scrut()));
          return compileIntExpr(c.alts().get(0).rhs());
        }
        if (br.isRef()) {
          intEnv.put(b.id().key(), compileIntExpr(c.scrut()));
          return compileIntExpr(c.alts().get(0).rhs());
        }
        throw new PlanFail();
      }
      if (e instanceof ConE ce) {
        int wsrc = isWordConE(ce);
        int dst = freshI();
        emitIFromW(dst, wsrc);
        return dst;
      }
      if (e instanceof App app) {
        if (app.args() == null) {
          throw new PlanFail();
        }
        if (app.args().isEmpty()) {
          Integer r = intEnv.get(app.fun().key());
          if (r != null) {
            return r;
          }
          if (isInvariantRef(app.fun())) {
            return internRefVar(app.fun());
          }
          throw new PlanFail();
        }
        if (isBignumDirectCall(app.fun()) && app.args().size() == 2) {
          int ra = resolveIntArg(app.args().get(0));
          int rb = resolveIntArg(app.args().get(1));
          int dst = freshI();
          emitIBin(bignumIntOp(app.fun().name()), dst, ra, rb);
          return dst;
        }
        throw new PlanFail();
      }
      throw new PlanFail();
    }

    int resolveWordArg(Arg a) {
      if (a instanceof VarArg va) {
        Integer r = wordEnv.get(va.id().key());
        if (r != null) {
          return r;
        }
        Codegen.Local l = env.get(va.id().key());
        if (l != null && !l.ref()) {
          return internWordVar(va.id());
        }
        throw new PlanFail();
      }
      if (a instanceof LitArg la) {
        long v;
        try {
          v = Emitter.litWord(la.lit());
        } catch (Codegen.Failure e) {
          throw new PlanFail();
        }
        return internWordLit(v);
      }
      throw new PlanFail();
    }

    int resolveIntArg(Arg a) {
      if (a instanceof VarArg va) {
        Integer r = intEnv.get(va.id().key());
        if (r != null) {
          return r;
        }
        if (isInvariantRef(va.id())) {
          return internRefVar(va.id());
        }
        throw new PlanFail();
      }
      if (a instanceof LitArg la) {
        long v;
        try {
          v = Emitter.litWord(la.lit());
        } catch (Codegen.Failure e) {
          throw new PlanFail();
        }
        int w = internWordLit(v);
        int dst = freshI();
        emitIFromW(dst, w);
        return dst;
      }
      throw new PlanFail();
    }

    boolean isInvariantRef(Ident id) {
      Codegen.Local l = env.get(id.key());
      if (l != null) {
        return l.ref();
      }
      String key = ctx.resolveKey(id.key());
      if (ctx.sharedNullaryIndex(key) != null) {
        return true;
      }
      if (ctx.staticClosureIndex(key) != null) {
        return true;
      }
      String conKey = conKeyOrNull(id);
      return conKey != null && ctx.sharedNullaryIndex(conKey) != null;
    }

    int internWordVar(Ident id) {
      Integer prev = invWordVarRegs.get(id.key());
      if (prev != null) {
        return prev;
      }
      if (wInvNext >= 32) {
        throw new PlanFail();
      }
      int reg = wInvNext++;
      wTainted[reg] = false;
      wordInits.add(new WordInit(false, 0L, id));
      invWordVarRegs.put(id.key(), reg);
      return reg;
    }

    int internWordLit(long v) {
      Integer prev = invWordLitRegs.get(v);
      if (prev != null) {
        return prev;
      }
      if (wInvNext >= 32) {
        throw new PlanFail();
      }
      int reg = wInvNext++;
      wTainted[reg] = false;
      wordInits.add(new WordInit(true, v, null));
      invWordLitRegs.put(v, reg);
      return reg;
    }

    int internRefVar(Ident id) {
      Integer prev = invRefRegs.get(id.key());
      if (prev != null) {
        return prev;
      }
      if (iInvNext >= 32) {
        throw new PlanFail();
      }
      int reg = iInvNext++;
      iTainted[reg] = false;
      invRefIdents.add(id);
      invRefRegs.put(id.key(), reg);
      return reg;
    }

    int freshW() {
      if (wTmpNext >= 64) {
        throw new PlanFail();
      }
      int r = wTmpNext++;
      wTainted[r] = true;
      return r;
    }

    int freshI() {
      if (iTmpNext >= 64) {
        throw new PlanFail();
      }
      int r = iTmpNext++;
      iTainted[r] = true;
      return r;
    }

    static int[] quad(int op, int dst, int a, int b) {
      return new int[] {op, dst, a, b};
    }

    void emitWMov(int dst, int src) {
      emitW1(BigNatOps.COUNTED_OP_W_MOV, dst, src);
    }

    void emitW1(int op, int dst, int a) {
      if (dst != 0 && !wTainted[a]) {
        pre.add(quad(op, dst, a, 0));
        wTainted[dst] = false;
      } else {
        body.add(quad(op, dst, a, 0));
        wTainted[dst] = true;
      }
    }

    void emitW2(int op, int dst, int a, int b) {
      if (dst != 0 && !wTainted[a] && !wTainted[b]) {
        pre.add(quad(op, dst, a, b));
        wTainted[dst] = false;
      } else {
        body.add(quad(op, dst, a, b));
        wTainted[dst] = true;
      }
    }

    void emitWSel(int dst, int cond, int t, int f) {
      if (((t << 6) | f) > 0xFFF) {
        throw new PlanFail();
      }
      if (dst != 0 && !wTainted[cond] && !wTainted[t] && !wTainted[f]) {
        pre.add(quad(BigNatOps.COUNTED_OP_W_SEL, dst, cond, (t << 6) | f));
        wTainted[dst] = false;
      } else {
        body.add(quad(BigNatOps.COUNTED_OP_W_SEL, dst, cond, (t << 6) | f));
        wTainted[dst] = true;
      }
    }

    void emitIntMov(int dst, int src) {
      if (dst != 0 && !iTainted[src]) {
        pre.add(quad(BigNatOps.COUNTED_OP_INT_MOV, dst, src, 0));
        iTainted[dst] = false;
      } else {
        body.add(quad(BigNatOps.COUNTED_OP_INT_MOV, dst, src, 0));
        iTainted[dst] = true;
      }
    }

    void emitIFromW(int dst, int wsrc) {
      if (dst != 0 && !wTainted[wsrc]) {
        pre.add(quad(BigNatOps.COUNTED_OP_INT_FROM_W, dst, wsrc, 0));
        iTainted[dst] = false;
      } else {
        body.add(quad(BigNatOps.COUNTED_OP_INT_FROM_W, dst, wsrc, 0));
        iTainted[dst] = true;
      }
    }

    void emitIBin(int op, int dst, int a, int b) {
      boolean faults = op == BigNatOps.COUNTED_OP_INT_MOD
          || op == BigNatOps.COUNTED_OP_INT_QUOT
          || op == BigNatOps.COUNTED_OP_INT_REM;
      if (!faults && dst != 0 && !iTainted[a] && !iTainted[b]) {
        pre.add(quad(op, dst, a, b));
        iTainted[dst] = false;
      } else {
        body.add(quad(op, dst, a, b));
        iTainted[dst] = true;
      }
    }

    // W28F-3F: bytecode emission (invRefs/invWords arrays, runner call,
    // null check, carrier stores, exit tail).

    /**
     * W34AP: materialize a boxed-{@code Int} loop limit peeled by {@link
     * #peelBoxedLimit}. Forces the box to WHNF (an unevaluated box bails
     * to the thunk-peek path exactly as the original {@code case} would)
     * and unboxes the {@code I#} payload, leaving the limit {@code long}
     * on the stack. Runs once per worker entry, like the case it
     * replaces, so the limit stays loop-invariant.
     */
    void emitBoxedLimitUnbox(Emitter e) throws Codegen.Failure {
      Codegen.Local boxLocal = e.env.get(limitBoxedKey);
      if (boxLocal == null || !boxLocal.ref()) {
        throw new Codegen.Failure("counted-loop: boxed limit not in scope");
      }
      Codegen.Method m = e.m;
      e.loadLocal(boxLocal);
      m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
      e.peekOrAbort();
      m.cb.checkcast(BigNatIntrinsic.CD_CON_W1);
      m.cb.getfield(BigNatIntrinsic.CD_CON_W1, "w0", CD_long);
    }

    void emit(Emitter e) throws Codegen.Failure {
      // See Note [Counted-Arith Direct Lowering]: the hot path lowers
      // the admitted graph straight to typed bytecode; anything the
      // direct validator refuses keeps the legacy runner call, so a
      // direct miss stays a missed optimization, never a miscompile.
      if (tryEmitDirect(e)) {
        return;
      }
      emitLegacy(e);
    }

    void emitLegacy(Emitter e) throws Codegen.Failure {
      Codegen.Method m = e.m;
      Codegen.Local accLocal = e.env.get(accKey);
      Codegen.Local rLocal = e.env.get(rKey);
      if (accLocal == null || rLocal == null || !accLocal.ref() || rLocal.ref()) {
        throw new Codegen.Failure("counted-loop: loop carriers not in scope");
      }
      Codegen.Local unboxedLimitTmp = null;
      if (limitIsBoxed) {
        unboxedLimitTmp = e.tmp(Rep.INT);
        emitBoxedLimitUnbox(e);
        e.storeLocal(unboxedLimitTmp);
      }
      Codegen.Local wordsTmp = exitUsesR ? e.tmp(Rep.LIFTED) : null;
      emitLegacyRunnerCall(e, unboxedLimitTmp, wordsTmp);
      boolean branchLive = e.live;
      m.cb.dup();
      Label ok = m.cb.newLabel();
      m.cb.ifnonnull(ok);
      m.cb.pop();
      m.cb.aconst_null();
      m.cb.areturn();
      e.terminal();
      e.bind("counted-loop", ok, branchLive);
      storeCountedExit(e, accLocal, rLocal, wordsTmp);
      try {
        e.tail(exitRhs);
      } catch (DeadCode d) {
        // The exit RHS ended terminally on every path (a whole-body
        // deopt or return): the live prefix plus any deopt jump already
        // emitted stay; the shared epilogue binds the abort labels.
      }
    }

    /**
     * Shared legacy runner invocation: builds the entry {@code Object[]}
     * / {@code long[]} from the worker formals, keeps the words array in
     * {@code wordsTmp} when non-null, and calls {@code
     * runCountedIntegerLoop}, leaving the answered {@code Con} (or {@code
     * null} on deopt) on the stack. Both the legacy entry path and the
     * direct slow path funnel through here, so fallback behavior is
     * bit-identical to the historical emission.
     */
    void emitLegacyRunnerCall(Emitter e, Codegen.Local unboxedLimitTmp, Codegen.Local wordsTmp)
        throws Codegen.Failure {
      Codegen.Method m = e.m;
      m.cb.aload(1);
      EmitterSupport.pushInt(m.cb, cmpOp);
      e.loadArg(new VarArg(accIdent));
      EmitterSupport.pushInt(m.cb, invRefIdents.size());
      m.cb.anewarray(CD_Object);
      for (int i = 0; i < invRefIdents.size(); i++) {
        m.cb.dup();
        EmitterSupport.pushInt(m.cb, i);
        e.loadArg(new VarArg(invRefIdents.get(i)));
        m.cb.aastore();
      }
      EmitterSupport.pushInt(m.cb, wordInits.size());
      m.cb.newarray(java.lang.classfile.TypeKind.LONG);
      for (int i = 0; i < wordInits.size(); i++) {
        WordInit wi = wordInits.get(i);
        m.cb.dup();
        EmitterSupport.pushInt(m.cb, i);
        if (wi.isLit()) {
          EmitterSupport.pushLong(m.cb, wi.lit());
        } else if (limitIsBoxed && i == 1) {
          e.loadLocal(unboxedLimitTmp);
        } else {
          e.loadArg(new VarArg(wi.var()));
        }
        m.cb.lastore();
      }
      if (wordsTmp != null) {
        m.cb.dup();
        e.storeLocal(wordsTmp);
      }
      m.cb.ldc(preProg);
      m.cb.ldc(bodyProg);
      m.cb.invokestatic(CD_BIGNATOPS, "runCountedIntegerLoop", MT_COUNTED_LOOP);
    }

    /**
     * Shared counted-loop exit stores: the answered accumulator to its
     * home (plus the alias when the entry unwrap bound one) and the
     * final counter word from the words array. The stack holds the
     * answered {@code Con} on entry and is empty on exit.
     */
    void storeCountedExit(Emitter e, Codegen.Local accLocal, Codegen.Local rLocal,
        Codegen.Local wordsTmp) {
      Codegen.Method m = e.m;
      e.storeLocal(accLocal);
      if (accAliasKey != null) {
        e.env.put(accAliasKey, accLocal);
      }
      if (exitUsesR && wordsTmp != null) {
        e.loadLocal(wordsTmp);
        EmitterSupport.pushInt(m.cb, 0);
        m.cb.laload();
        e.storeLocal(rLocal);
      }
    }

    // ---------------- Note [Counted-Arith Direct Lowering] ----------------
    // W34AV: direct typed bytecode for admitted counted-arithmetic
    // graphs. The historical emission packs every entry into an {@code
    // Object[]} of invariant Integer references plus a {@code long[]}
    // of counter/limit/invariant words, then interprets two quad
    // programs (the once-per-entry prelude plus the per-round body) in
    // the RTS runner. Small-limb counted loops (bignum-arith-show:arith
    // and its kin) therefore pay per-entry array allocation plus a
    // preparation {@code Con[]} and prelude interpretation on every
    // worker entry.
    //
    // The direct path removes all three for structurally admitted
    // graphs, generically over every quad opcode the planner admits
    // (never by recognizing more benchmark shapes):
    //
    // <ul>
    // <li>Word registers ride dedicated {@code long} locals, int
    // registers ride dedicated {@code Con} locals. The accumulator and
    // the counter keep their worker homes (the env slots the exit RHS
    // reads), so at every poll/bounce safe point the live Haskell state
    // is already materialized in its home slots (INV-STACK-003); on a
    // yield/deopt abort the eager path re-runs from the entry formals,
    // exactly like the interpreter discarding its scratch.</li>
    // <li>Entry validation mirrors {@code prepareCountedLoop}: the
    // accumulator and every invariant reference are unwrapped, peeked,
    // and shape-checked (an invalid peek or a malformed Integer con
    // bails to the eager path, including on the zero-trip exit, exactly
    // like the runner's entry gates).</li>
    // <li>Each prelude quad emits once on the entry spine; each body
    // quad emits inline in the loop. Word operations are {@code long}
    // bytecode with the runner's signed comparison semantics;
    // {@code INT_FROM_W} keeps the runner's signed conversion
    // (non-negative words convert directly, negative words convert via
    // negate, and {@code Long.MIN_VALUE} lands on the canonical {@code
    // IS} through the negate helper's small-value leg); {@code Integer}
    // operations call the existing {@code *Direct} register helpers,
    // which charge and fail closed exactly like the fellow-worker
    // sites.</li>
    // <li>The loop head tests the exit comparison first (so the
    // zero-trip entry exits with the initial accumulator, as the
    // runner's entry gate does), and every backedge runs the shared
    // fuel/quantum poll before looping.</li>
    // <li>Any {@code *Direct} helper {@code null} (zero divisor,
    // missing link info) jumps to a slow path that rebuilds the entry
    // arrays and runs the legacy runner from the entry formals, then
    // rejoins the shared exit. Deterministic re-execution reaches the
    // identical value or the identical abort, so the fallback keeps the
    // runner's exact fault discipline (including the div-zero
    // cooldown).</li>
    // </ul>
    //
    // Fail-closed throughout: the pre-emission validator refuses any
    // quad opcode, register index, or limit shape outside the admitted
    // vocabulary, and the emitter falls back to the legacy call, which
    // keeps emitting the {@code runCountedIntegerLoop} reference the
    // Wave34AP gate pins.
    //
    // <p>Profitability: every Integer quad lowers to a {@code *Direct}
    // helper invocation plus a null-gate and a fallback edge, while the
    // legacy runner steps the same quad from scratch limb banks with no
    // call and no edge (and additionally shape-matches multi-call
    // bodies once per entry). The validator therefore admits the direct
    // path only while the per-round body carries at most a small handful
    // of helper-call quads (single-step recurrences: one or two); any
    // larger body keeps the legacy call, which stays bit-identical on
    // values, charges, and faults. Pure word quads stay unbounded: they
    // lower to straight-line {@code long} bytecode the runner can only
    // interpret, so the direct path strictly wins them at any count.

    /**
     * Direct-lowering register homes: {@code wRegs[r]} is the {@code
     * long} local for word register {@code r}, {@code iRegs[r]} the
     * {@code Con} local for int register {@code r}. Register 0 of each
     * lane aliases the worker homes (no copy, always materialized).
     */
    final Codegen.Local[] directWRegs = new Codegen.Local[64];
    final Codegen.Local[] directIRegs = new Codegen.Local[64];
    /** Scratch {@code long} local for the signed from-word negative leg. */
    Codegen.Local directScratch;
    /** {@code long[]} temp holding the words array for the slow path. */
    Codegen.Local directWordsTmp;
    /** Slow-path label, bound live only when a helper null-check targets it. */
    Label directFallback;
    /** True once a live helper null-check jumps to the slow path. */
    boolean directFallbackRefd;

    /**
     * Emit the direct typed lowering when the admitted graph is fully
     * within the direct vocabulary; return {@code false} without
     * emitting anything otherwise (the caller keeps the legacy call).
     */
    boolean tryEmitDirect(Emitter e) throws Codegen.Failure {
      Codegen.Method m = e.m;
      boolean entryLive = e.live;
      Codegen.Local accLocal = e.env.get(accKey);
      Codegen.Local rLocal = e.env.get(rKey);
      if (accLocal == null || rLocal == null || !accLocal.ref() || rLocal.ref()) {
        return false;
      }
      if (!validateDirectQuads()) {
        return false;
      }
      Codegen.Local unboxedLimitTmp = null;
      if (limitIsBoxed) {
        if (limitBoxedKey == null || e.env.get(limitBoxedKey) == null) {
          return false;
        }
        unboxedLimitTmp = e.tmp(Rep.INT);
      }
      for (int r = 0; r < 64; r++) {
        directWRegs[r] = null;
        directIRegs[r] = null;
      }
      directWRegs[0] = rLocal;
      directIRegs[0] = accLocal;
      // Prove the register files and allocate every temporary before
      // the first instruction (see collectDirectRegs).
      if (!collectDirectRegs(e)) {
        return false;
      }
      directScratch = e.tmp(Rep.INT);
      directWordsTmp = e.tmp(Rep.LIFTED);
      directFallback = m.cb.newLabel();
      directFallbackRefd = false;
      if (limitIsBoxed) {
        emitBoxedLimitUnbox(e);
        e.storeLocal(unboxedLimitTmp);
      }
      // Entry validation (mirrors prepareCountedLoop): force and
      // shape-check the accumulator plus every invariant reference up
      // front, so even a zero-trip exit observes the runner's entry
      // gates instead of returning an unchecked box.
      emitDirectPeekCon(e, accLocal);
      for (int i = 0; i < invRefIdents.size(); i++) {
        Codegen.Local home = e.tmp(Rep.LIFTED);
        e.loadArg(new VarArg(invRefIdents.get(i)));
        m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
        e.peekOrAbort();
        e.storeLocal(home);
        emitDirectCheckCon(e, home);
        directIRegs[i + 1] = home;
      }
      // Word invariants: literals and worker-formal words materialize
      // into dedicated long locals (register 1 is the interpreter's
      // limit slot and is never referenced by any quad).
      for (int i = 2; i < wordInits.size(); i++) {
        WordInit wi = wordInits.get(i);
        Codegen.Local home = e.tmp(Rep.INT);
        if (wi.isLit()) {
          EmitterSupport.pushLong(m.cb, wi.lit());
        } else {
          e.loadArg(new VarArg(wi.var()));
        }
        e.storeLocal(home);
        directWRegs[i] = home;
      }
      emitDirectQuads(e, pre);
      Label loopHead = m.cb.newLabel();
      m.cb.labelBinding(loopHead);
      Label exitLab = m.cb.newLabel();
      emitDirectExitTest(e, unboxedLimitTmp, exitLab);
      emitDirectQuads(e, body);
      e.fuelQuantum();
      m.cb.goto_(loopHead);
      e.terminal();
      e.bind("counted-direct-fallback", directFallback, directFallbackRefd);
      emitLegacyRunnerCall(e, unboxedLimitTmp, directWordsTmp);
      boolean slowLive = e.live;
      m.cb.dup();
      Label slowOk = m.cb.newLabel();
      m.cb.ifnonnull(slowOk);
      m.cb.pop();
      m.cb.aconst_null();
      m.cb.areturn();
      e.terminal();
      e.bind("counted-direct-slow-ok", slowOk, slowLive);
      storeCountedExit(e, accLocal, rLocal, directWordsTmp);
      m.cb.goto_(exitLab);
      e.terminal();
      // The loop-head exit edge carries the entry liveness (nothing on
      // the entry spine can terminate it), so the exit binds exactly
      // then; the slow path rejoins live or dead alongside it.
      e.bind("counted-direct-exit", exitLab, entryLive);
      try {
        e.tail(exitRhs);
      } catch (DeadCode d) {
        // Same convention as the legacy path: a terminal exit RHS
        // leaves the live prefix plus the abort jumps in place.
      }
      return true;
    }

    /**
     * Literal loop limit, or {@code null} for variable/boxed limits.
     * The planner records a literal limit as a lit {@code wordInits}
     * slot 1; a boxed limit is a word variable in the same slot with
     * {@code limitIsBoxed} set.
     */
    Long directLimitLit() {
      if (limitIsBoxed || wordInits.size() <= 1 || !wordInits.get(1).isLit()) {
        return null;
      }
      return wordInits.get(1).lit();
    }

    /**
     * Refuse anything outside the direct vocabulary before emitting a
     * single instruction: unknown quad opcodes, out-of-range registers,
     * a referenced word limit slot (register 1 carries the interpreter's
     * limit, never a quad operand), or an unsupported limit shape. Int
     * register 1 stays admitted: it is the first invariant reference.
     */
    boolean validateDirectQuads() {
      if (directLimitLit() == null && !limitIsBoxed) {
        // A word-variable limit must sit in the limit slot with a bound
        // variable; anything else has no direct materialization.
        if (wordInits.size() <= 1
            || wordInits.get(1).isLit()
            || wordInits.get(1).var() == null) {
          return false;
        }
      }
      for (List<int[]> prog : List.of(pre, body)) {
        for (int[] q : prog) {
          if (q == null || q.length != 4) {
            return false;
          }
          int op = q[0];
          int dst = q[1];
          int ra = q[2];
          int rb = q[3];
          if (!isDirectOp(op)) {
            return false;
          }
          if (dst < 0 || dst >= 64 || ra < 0 || ra >= 64 || rb < 0) {
            return false;
          }
          if (op == BigNatOps.COUNTED_OP_W_SEL) {
            if (rb > 0xFFF) {
              return false;
            }
            if (dst == 1 || ra == 1 || ((rb >>> 6) & 63) == 1 || (rb & 63) == 1) {
              return false;
            }
          } else if (op == BigNatOps.COUNTED_OP_INT_FROM_W) {
            if (rb >= 64 || ra == 1) {
              return false;
            }
          } else if (op <= BigNatOps.COUNTED_OP_W_SEL) {
            if (rb >= 64 || dst == 1 || ra == 1 || rb == 1) {
              return false;
            }
          } else {
            if (rb >= 64) {
              return false;
            }
          }
        }
      }
      // See Note [Counted-Arith Direct Lowering] (profitability): the
      // per-round body pays one helper invocation plus a null-gate and a
      // fallback edge per Integer quad, so beyond a small handful of
      // such quads the legacy runner wins and the direct path is
      // unprofitable. Refusing here (before any emission) keeps the
      // legacy call with identical values, charges, and faults.
      if (countDirectHelperCalls(body) > MAX_DIRECT_BODY_HELPER_CALLS) {
        return false;
      }
      return true;
    }

    /**
     * Pre-emission register proof and temp allocation: walk both quad
     * programs in emission order over the planner's two register files
     * (word and int lanes are disjoint). Every source must be the
     * carrier (register 0), a loop-invariant init slot, or a register
     * an earlier quad defined; every non-carrier destination must be a
     * fresh temporary (no invariant clobber, no redefinition). Temps
     * are allocated here, before the first instruction, so emission
     * itself cannot fail on an unbound register.
     */
    boolean collectDirectRegs(Emitter e) {
      boolean[] defW = new boolean[64];
      boolean[] defI = new boolean[64];
      defW[0] = true;
      defI[0] = true;
      for (List<int[]> prog : List.of(pre, body)) {
        for (int[] q : prog) {
          int op = q[0];
          int dst = q[1];
          int ra = q[2];
          int rb = q[3];
          if (op == BigNatOps.COUNTED_OP_W_SEL) {
            int t = (rb >>> 6) & 63;
            int f = rb & 63;
            if (!useWordReg(ra, defW) || !useWordReg(t, defW) || !useWordReg(f, defW)) {
              return false;
            }
            if (!defWordReg(e, dst, defW)) {
              return false;
            }
          } else if (op == BigNatOps.COUNTED_OP_INT_FROM_W) {
            if (!useWordReg(ra, defW)) {
              return false;
            }
            if (!defIntReg(e, dst, defI)) {
              return false;
            }
          } else if (op <= BigNatOps.COUNTED_OP_W_SEL) {
            if (!useWordReg(ra, defW) || !useWordReg(rb, defW)) {
              return false;
            }
            if (!defWordReg(e, dst, defW)) {
              return false;
            }
          } else {
            if (op == BigNatOps.COUNTED_OP_INT_MOV) {
              if (!useIntReg(ra, defI)) {
                return false;
              }
            } else if (!useIntReg(ra, defI) || !useIntReg(rb, defI)) {
              return false;
            }
            if (!defIntReg(e, dst, defI)) {
              return false;
            }
          }
        }
      }
      return true;
    }

    /** Word-lane source gate: carrier, invariant init, or defined temp. */
    boolean useWordReg(int r, boolean[] defW) {
      if (r == 0 || defW[r]) {
        return true;
      }
      return r >= 2 && r < wordInits.size();
    }

    /** Int-lane source gate: carrier, invariant init, or defined temp. */
    boolean useIntReg(int r, boolean[] defI) {
      if (r == 0 || defI[r]) {
        return true;
      }
      return r >= 1 && r <= invRefIdents.size();
    }

    /**
     * Word-lane destination gate: the carrier redefines in place, an
     * invariant init slot never takes a write, and any other register
     * is a fresh temp allocated once here.
     */
    boolean defWordReg(Emitter e, int dst, boolean[] defW) {
      if (dst == 0) {
        return true;
      }
      if (dst >= 2 && dst < wordInits.size()) {
        return false;
      }
      if (defW[dst]) {
        return false;
      }
      defW[dst] = true;
      directWRegs[dst] = e.tmp(Rep.INT);
      return true;
    }

    /**
     * Int-lane destination gate (same discipline as the word lane; the
     * invariant range starts at 1, the first invariant reference).
     */
    boolean defIntReg(Emitter e, int dst, boolean[] defI) {
      if (dst == 0) {
        return true;
      }
      if (dst >= 1 && dst <= invRefIdents.size()) {
        return false;
      }
      if (defI[dst]) {
        return false;
      }
      defI[dst] = true;
      directIRegs[dst] = e.tmp(Rep.LIFTED);
      return true;
    }

    /**
     * Per-round helper-call budget for the direct path (see the
     * profitability gate in {@link #validateDirectQuads} and Note
     * [Counted-Arith Direct Lowering]). At most this many Integer quads
     * per round lower direct; any larger body keeps the legacy runner.
     * Admitted single-step recurrences carry one or two helper calls per
     * round, while multi-step arithmetic bodies carry an order of
     * magnitude more, so the budget separates them structurally with
     * headroom on both sides.
     */
    static final int MAX_DIRECT_BODY_HELPER_CALLS = 4;

    /**
     * True for quads the direct emitter lowers to a {@code *Direct}
     * helper invocation (an accumulator or conversion step with a
     * fail-closed {@code null} gate). Word and move quads lower to
     * straight-line bytecode with no call.
     */
    static boolean isDirectHelperCall(int op) {
      return op == BigNatOps.COUNTED_OP_INT_ADD
          || op == BigNatOps.COUNTED_OP_INT_SUB
          || op == BigNatOps.COUNTED_OP_INT_MUL
          || op == BigNatOps.COUNTED_OP_INT_MOD
          || op == BigNatOps.COUNTED_OP_INT_QUOT
          || op == BigNatOps.COUNTED_OP_INT_REM
          || op == BigNatOps.COUNTED_OP_INT_FROM_W;
    }

    /**
     * Helper-call quads in one quad program (see {@link
     * #isDirectHelperCall}).
     */
    static int countDirectHelperCalls(List<int[]> prog) {
      int n = 0;
      for (int[] q : prog) {
        if (isDirectHelperCall(q[0])) {
          n++;
        }
      }
      return n;
    }

    /** True for every quad opcode the direct emitter lowers. */
    static boolean isDirectOp(int op) {
      return op == BigNatOps.COUNTED_OP_W_MOV
          || op == BigNatOps.COUNTED_OP_W_ADD
          || op == BigNatOps.COUNTED_OP_W_SUB
          || op == BigNatOps.COUNTED_OP_W_MUL
          || op == BigNatOps.COUNTED_OP_W_NEG
          || op == BigNatOps.COUNTED_OP_W_CMP_GE
          || op == BigNatOps.COUNTED_OP_W_CMP_GT
          || op == BigNatOps.COUNTED_OP_W_CMP_LE
          || op == BigNatOps.COUNTED_OP_W_CMP_LT
          || op == BigNatOps.COUNTED_OP_W_CMP_EQ
          || op == BigNatOps.COUNTED_OP_W_CMP_NE
          || op == BigNatOps.COUNTED_OP_W_SEL
          || op == BigNatOps.COUNTED_OP_INT_MOV
          || op == BigNatOps.COUNTED_OP_INT_FROM_W
          || op == BigNatOps.COUNTED_OP_INT_ADD
          || op == BigNatOps.COUNTED_OP_INT_SUB
          || op == BigNatOps.COUNTED_OP_INT_MUL
          || op == BigNatOps.COUNTED_OP_INT_MOD
          || op == BigNatOps.COUNTED_OP_INT_QUOT
          || op == BigNatOps.COUNTED_OP_INT_REM;
    }

    /**
     * Loop-head exit test: when the header comparison holds, control
     * leaves for the shared exit with the carriers already in their
     * homes. Signed semantics match {@code evalCountedExit} exactly.
     */
    void emitDirectExitTest(Emitter e, Codegen.Local unboxedLimitTmp, Label exitLab)
        throws Codegen.Failure {
      Codegen.Method m = e.m;
      e.loadLocal(directWRegs[0]);
      Long limitLit = directLimitLit();
      if (limitLit != null) {
        EmitterSupport.pushLong(m.cb, limitLit);
      } else if (limitIsBoxed) {
        e.loadLocal(unboxedLimitTmp);
      } else if (wordInits.size() > 1 && !wordInits.get(1).isLit()) {
        e.loadArg(new VarArg(wordInits.get(1).var()));
      } else {
        throw new Codegen.Failure("counted-loop: direct limit not materialized");
      }
      m.cb.lcmp();
      if (cmpOp == BigNatOps.COUNTED_CMP_GE) {
        m.cb.ifge(exitLab);
      } else if (cmpOp == BigNatOps.COUNTED_CMP_GT) {
        m.cb.ifgt(exitLab);
      } else if (cmpOp == BigNatOps.COUNTED_CMP_LE) {
        m.cb.ifle(exitLab);
      } else if (cmpOp == BigNatOps.COUNTED_CMP_LT) {
        m.cb.iflt(exitLab);
      } else if (cmpOp == BigNatOps.COUNTED_CMP_EQ) {
        m.cb.ifeq(exitLab);
      } else if (cmpOp == BigNatOps.COUNTED_CMP_NE) {
        m.cb.ifne(exitLab);
      } else {
        throw new Codegen.Failure("counted-loop: direct exit comparison unknown");
      }
    }

    /** Emit one quad program straight-line (prelude once, body per round). */
    void emitDirectQuads(Emitter e, List<int[]> prog) throws Codegen.Failure {
      for (int[] q : prog) {
        emitDirectQuad(e, q[0], q[1], q[2], q[3]);
      }
    }

    /** Lower a single admitted quad to typed JVM bytecode. */
    void emitDirectQuad(Emitter e, int op, int dst, int ra, int rb) throws Codegen.Failure {
      Codegen.Method m = e.m;
      if (op == BigNatOps.COUNTED_OP_W_MOV) {
        if (directWRegs[dst] == directWRegs[ra]) {
          return;
        }
        e.loadLocal(directWRegs[ra]);
        e.storeLocal(directWRegs[dst]);
        return;
      }
      if (op == BigNatOps.COUNTED_OP_W_ADD
          || op == BigNatOps.COUNTED_OP_W_SUB
          || op == BigNatOps.COUNTED_OP_W_MUL) {
        e.loadLocal(directWRegs[ra]);
        e.loadLocal(directWRegs[rb]);
        if (op == BigNatOps.COUNTED_OP_W_ADD) {
          m.cb.ladd();
        } else if (op == BigNatOps.COUNTED_OP_W_SUB) {
          m.cb.lsub();
        } else {
          m.cb.lmul();
        }
        e.storeLocal(directWRegs[dst]);
        return;
      }
      if (op == BigNatOps.COUNTED_OP_W_NEG) {
        e.loadLocal(directWRegs[ra]);
        m.cb.lneg();
        e.storeLocal(directWRegs[dst]);
        return;
      }
      if (op >= BigNatOps.COUNTED_OP_W_CMP_GE && op <= BigNatOps.COUNTED_OP_W_CMP_NE) {
        e.loadLocal(directWRegs[ra]);
        e.loadLocal(directWRegs[rb]);
        m.cb.lcmp();
        Label isTrue = m.cb.newLabel();
        Label done = m.cb.newLabel();
        if (op == BigNatOps.COUNTED_OP_W_CMP_GE) {
          m.cb.ifge(isTrue);
        } else if (op == BigNatOps.COUNTED_OP_W_CMP_GT) {
          m.cb.ifgt(isTrue);
        } else if (op == BigNatOps.COUNTED_OP_W_CMP_LE) {
          m.cb.ifle(isTrue);
        } else if (op == BigNatOps.COUNTED_OP_W_CMP_LT) {
          m.cb.iflt(isTrue);
        } else if (op == BigNatOps.COUNTED_OP_W_CMP_EQ) {
          m.cb.ifeq(isTrue);
        } else {
          m.cb.ifne(isTrue);
        }
        m.cb.lconst_0();
        m.cb.goto_(done);
        m.cb.labelBinding(isTrue);
        m.cb.lconst_1();
        m.cb.labelBinding(done);
        e.storeLocal(directWRegs[dst]);
        return;
      }
      if (op == BigNatOps.COUNTED_OP_W_SEL) {
        int t = (rb >>> 6) & 63;
        int f = rb & 63;
        // The condition rides the long lane (category-2): branching on it
        // with ifeq would pop a single slot and leave a residue word on
        // both successors, desynchronizing every downstream join (the
        // b32$jvmDirect offset-385 stack mismatch). Compare against zero
        // first so the branch consumes the int comparison result.
        e.loadLocal(directWRegs[ra]);
        m.cb.lconst_0();
        m.cb.lcmp();
        Label useFalse = m.cb.newLabel();
        Label done = m.cb.newLabel();
        m.cb.ifeq(useFalse);
        e.loadLocal(directWRegs[t]);
        m.cb.goto_(done);
        m.cb.labelBinding(useFalse);
        e.loadLocal(directWRegs[f]);
        m.cb.labelBinding(done);
        e.storeLocal(directWRegs[dst]);
        return;
      }
      if (op == BigNatOps.COUNTED_OP_INT_MOV) {
        if (directIRegs[dst] == directIRegs[ra]) {
          return;
        }
        e.loadLocal(directIRegs[ra]);
        e.storeLocal(directIRegs[dst]);
        return;
      }
      if (op == BigNatOps.COUNTED_OP_INT_FROM_W) {
        emitDirectFromWord(e, dst, ra);
        return;
      }
      String helper;
      if (op == BigNatOps.COUNTED_OP_INT_ADD) {
        helper = "integerAddDirect";
      } else if (op == BigNatOps.COUNTED_OP_INT_SUB) {
        helper = "integerSubDirect";
      } else if (op == BigNatOps.COUNTED_OP_INT_MUL) {
        helper = "integerMulDirect";
      } else if (op == BigNatOps.COUNTED_OP_INT_MOD) {
        helper = "integerModDirect";
      } else if (op == BigNatOps.COUNTED_OP_INT_QUOT) {
        helper = "integerQuotDirect";
      } else if (op == BigNatOps.COUNTED_OP_INT_REM) {
        helper = "integerRemDirect";
      } else {
        throw new Codegen.Failure("counted-loop: direct quad opcode unknown");
      }
      m.cb.aload(1);
      e.loadLocal(directIRegs[ra]);
      e.loadLocal(directIRegs[rb]);
      m.cb.invokestatic(CD_BIGNATOPS, helper, MT_BIGNUM_DIRECT);
      emitDirectNullToSlow(e);
      e.storeLocal(directIRegs[dst]);
    }

    /**
     * Signed word-to-Integer conversion matching {@code
     * countedFromSigned}: non-negative words convert directly, negative
     * words convert by negating the converted magnitude (the negate
     * helper canonicalizes {@code Long.MIN_VALUE} to {@code IS}, exactly
     * like the runner's scratch register).
     */
    void emitDirectFromWord(Emitter e, int dst, int wsrc) {
      Codegen.Method m = e.m;
      e.loadLocal(directWRegs[wsrc]);
      m.cb.dup2();
      m.cb.lconst_0();
      m.cb.lcmp();
      Label nonNeg = m.cb.newLabel();
      Label done = m.cb.newLabel();
      m.cb.ifge(nonNeg);
      m.cb.lneg();
      e.storeLocal(directScratch);
      m.cb.aload(1);
      e.loadLocal(directScratch);
      m.cb.invokestatic(CD_BIGNATOPS, "integerFromWordDirect", MT_BIGNUM_FROMWORD);
      emitDirectNullToSlow(e);
      m.cb.aload(1);
      m.cb.swap();
      m.cb.invokestatic(CD_BIGNATOPS, "integerNegateDirect", MT_BIGNUM_UNARY);
      emitDirectNullToSlow(e);
      e.storeLocal(directIRegs[dst]);
      m.cb.goto_(done);
      m.cb.labelBinding(nonNeg);
      e.storeLocal(directScratch);
      m.cb.aload(1);
      e.loadLocal(directScratch);
      m.cb.invokestatic(CD_BIGNATOPS, "integerFromWordDirect", MT_BIGNUM_FROMWORD);
      emitDirectNullToSlow(e);
      e.storeLocal(directIRegs[dst]);
      m.cb.labelBinding(done);
    }

    /**
     * Helper-null gate: a {@code null} answer leaves the slow path to
     * re-run the entry from the formals (identical value or identical
     * abort). The stack holds the helper answer on entry and is empty
     * on every exit.
     */
    void emitDirectNullToSlow(Emitter e) {
      Codegen.Method m = e.m;
      boolean branchLive = e.live;
      m.cb.dup();
      Label ok = m.cb.newLabel();
      m.cb.ifnonnull(ok);
      m.cb.pop();
      directFallbackRefd |= e.live;
      m.cb.goto_(directFallback);
      e.terminal();
      e.bind("counted-direct-ok", ok, branchLive);
    }

    /**
     * Entry peek plus shape gate for one {@code Con} home: unwrap to
     * WHNF (thunk bails like the runner's entry), then run the value
     * through the word reader, which fails closed on any malformed
     * Integer exactly like {@code prepareCountedLoop}. The checked
     * value stays in its home; the reader's word is discarded.
     */
    void emitDirectPeekCon(Emitter e, Codegen.Local home) {
      Codegen.Method m = e.m;
      e.loadLocal(home);
      m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
      e.peekOrAbort();
      e.storeLocal(home);
      emitDirectCheckCon(e, home);
    }

    /** Shape-check the {@code Con} in {@code home} (see above). */
    void emitDirectCheckCon(Emitter e, Codegen.Local home) {
      Codegen.Method m = e.m;
      m.cb.aload(1);
      e.loadLocal(home);
      m.cb.invokestatic(CD_BIGNATOPS, "integerToWordDirect", MT_BIGNUM_TOINT);
      e.flagPropagate(Rep.WORD);
      // The surviving reader word is discarded; the checked value
      // already sits in its home.
      m.cb.pop2();
    }

    static Expr skipTicks(Expr e) {
      while (e instanceof TickE t) {
        e = t.body();
      }
      return e;
    }

    static boolean isVarKey(Arg a, String key) {
      return a instanceof VarArg va && va.id().key().equals(key);
    }

    static Rep singleRep(Binder b) {
      if (b.reps() == null || b.reps().isEmpty()) {
        return null;
      }
      if (b.reps().size() != 1) {
        throw new PlanFail();
      }
      return b.reps().get(0);
    }

    static Long litArgValue(Arg a) {
      if (!(a instanceof LitArg la)) {
        return null;
      }
      try {
        return Emitter.litWord(la.lit());
      } catch (Codegen.Failure e) {
        throw new PlanFail();
      }
    }

    static int baseCmp(String name) {
      if (">=#".equals(name)) {
        return BigNatOps.COUNTED_CMP_GE;
      }
      if (">#".equals(name)) {
        return BigNatOps.COUNTED_CMP_GT;
      }
      if ("<=#".equals(name)) {
        return BigNatOps.COUNTED_CMP_LE;
      }
      if ("<#".equals(name)) {
        return BigNatOps.COUNTED_CMP_LT;
      }
      if ("==#".equals(name)) {
        return BigNatOps.COUNTED_CMP_EQ;
      }
      if ("/=#".equals(name)) {
        return BigNatOps.COUNTED_CMP_NE;
      }
      throw new PlanFail();
    }

    static int flipCmp(int c) {
      if (c == BigNatOps.COUNTED_CMP_GE) {
        return BigNatOps.COUNTED_CMP_LE;
      }
      if (c == BigNatOps.COUNTED_CMP_LE) {
        return BigNatOps.COUNTED_CMP_GE;
      }
      if (c == BigNatOps.COUNTED_CMP_GT) {
        return BigNatOps.COUNTED_CMP_LT;
      }
      if (c == BigNatOps.COUNTED_CMP_LT) {
        return BigNatOps.COUNTED_CMP_GT;
      }
      return c;
    }

    static int negCmp(int c) {
      if (c == BigNatOps.COUNTED_CMP_GE) {
        return BigNatOps.COUNTED_CMP_LT;
      }
      if (c == BigNatOps.COUNTED_CMP_LT) {
        return BigNatOps.COUNTED_CMP_GE;
      }
      if (c == BigNatOps.COUNTED_CMP_GT) {
        return BigNatOps.COUNTED_CMP_LE;
      }
      if (c == BigNatOps.COUNTED_CMP_LE) {
        return BigNatOps.COUNTED_CMP_GT;
      }
      if (c == BigNatOps.COUNTED_CMP_EQ) {
        return BigNatOps.COUNTED_CMP_NE;
      }
      if (c == BigNatOps.COUNTED_CMP_NE) {
        return BigNatOps.COUNTED_CMP_EQ;
      }
      throw new PlanFail();
    }

    static int cmpWordOp(String name) {
      if (">=#".equals(name)) {
        return BigNatOps.COUNTED_OP_W_CMP_GE;
      }
      if (">#".equals(name)) {
        return BigNatOps.COUNTED_OP_W_CMP_GT;
      }
      if ("<=#".equals(name)) {
        return BigNatOps.COUNTED_OP_W_CMP_LE;
      }
      if ("<#".equals(name)) {
        return BigNatOps.COUNTED_OP_W_CMP_LT;
      }
      if ("==#".equals(name)) {
        return BigNatOps.COUNTED_OP_W_CMP_EQ;
      }
      if ("/=#".equals(name)) {
        return BigNatOps.COUNTED_OP_W_CMP_NE;
      }
      return -1;
    }

    static int bignumIntOp(String name) {
      if ("integerAdd".equals(name)) {
        return BigNatOps.COUNTED_OP_INT_ADD;
      }
      if ("integerSub".equals(name)) {
        return BigNatOps.COUNTED_OP_INT_SUB;
      }
      if ("integerMul".equals(name)) {
        return BigNatOps.COUNTED_OP_INT_MUL;
      }
      if ("integerMod".equals(name)) {
        return BigNatOps.COUNTED_OP_INT_MOD;
      }
      if ("integerQuot".equals(name)) {
        return BigNatOps.COUNTED_OP_INT_QUOT;
      }
      if ("integerRem".equals(name)) {
        return BigNatOps.COUNTED_OP_INT_REM;
      }
      throw new PlanFail();
    }

    static boolean isIntegerIsCon(Ident con) {
      if (con == null || con.name() == null) {
        return false;
      }
      String nm = con.name();
      if ("IS".equals(nm)) {
        String mod = con.module();
        return mod != null && mod.endsWith("Bignum.Integer");
      }
      return nm.endsWith(".IS") || nm.endsWith(":GHC.Internal.Bignum.Integer.IS");
    }

    int isWordConRhs(ConRhs cr) {
      if (!isIntegerIsCon(cr.con()) || cr.args() == null || cr.args().size() != 1) {
        throw new PlanFail();
      }
      return resolveWordArg(cr.args().get(0));
    }

    int isWordConE(ConE ce) {
      if (!isIntegerIsCon(ce.con()) || ce.args() == null || ce.args().size() != 1) {
        throw new PlanFail();
      }
      return resolveWordArg(ce.args().get(0));
    }

    static boolean containsSelfCall(Expr e, Ctx ctx, String selfKey) {
      if (e instanceof App app) {
        return ctx.resolveKey(app.fun().key()).equals(selfKey);
      }
      if (e instanceof CaseE c) {
        if (c.scrut() != null && containsSelfCall(c.scrut(), ctx, selfKey)) {
          return true;
        }
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            if (a.rhs() != null && containsSelfCall(a.rhs(), ctx, selfKey)) {
              return true;
            }
          }
        }
        return false;
      }
      if (e instanceof LetE l) {
        if (l.binds() != null) {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure cc && containsSelfCall(cc.body(), ctx, selfKey)) {
              return true;
            }
          }
        }
        return l.body() != null && containsSelfCall(l.body(), ctx, selfKey);
      }
      if (e instanceof TickE t) {
        return t.body() != null && containsSelfCall(t.body(), ctx, selfKey);
      }
      return false;
    }

    static boolean containsVarRef(Expr e, String key) {
      if (e instanceof App app) {
        if (app.fun() != null && app.fun().key().equals(key)) {
          return true;
        }
        if (app.args() != null) {
          for (Arg a : app.args()) {
            if (a instanceof VarArg va && va.id().key().equals(key)) {
              return true;
            }
          }
        }
        return false;
      }
      if (e instanceof CaseE c) {
        if (c.scrut() != null && containsVarRef(c.scrut(), key)) {
          return true;
        }
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            if (a.rhs() != null && containsVarRef(a.rhs(), key)) {
              return true;
            }
          }
        }
        return false;
      }
      if (e instanceof LetE l) {
        if (l.binds() != null) {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure cc) {
              if (containsVarRef(cc.body(), key)) {
                return true;
              }
            } else if (b.rhs() instanceof ConRhs cr && cr.args() != null) {
              for (Arg a : cr.args()) {
                if (a instanceof VarArg va && va.id().key().equals(key)) {
                  return true;
                }
              }
            }
          }
        }
        return l.body() != null && containsVarRef(l.body(), key);
      }
      if (e instanceof TickE t) {
        return t.body() != null && containsVarRef(t.body(), key);
      }
      if (e instanceof ConE ce && ce.args() != null) {
        for (Arg a : ce.args()) {
          if (a instanceof VarArg va && va.id().key().equals(key)) {
            return true;
          }
        }
      }
      if (e instanceof OpE op && op.args() != null) {
        for (Arg a : op.args()) {
          if (a instanceof VarArg va && va.id().key().equals(key)) {
            return true;
          }
        }
      }
      return false;
    }

    static String encodeQuads(List<int[]> quads) {
      StringBuilder sb = new StringBuilder(quads.size() * 4);
      for (int[] q : quads) {
        for (int v : q) {
          if (v < 0 || v > 0xFFF) {
            throw new PlanFail();
          }
          sb.append((char) (0x100 + v));
        }
      }
      return sb.toString();
    }
  }

  private static String conKeyOrNull(Ident id) {
    if (id == null || id.unit() == null || id.module() == null || id.name() == null) {
      return null;
    }
    return Admission.conKeyOfWorker(id);
  }

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_JVM_DIRECT = ClassDesc.of("ghcjvm.rts.JvmDirectSupport");
  private static final MethodTypeDesc MT_FIBER_BOOLEAN =
      MethodTypeDesc.of(CD_boolean, CD_FIBER);
  private static final MethodTypeDesc MT_FIBER_V =
      MethodTypeDesc.of(CD_void, CD_FIBER);
  private static final MethodTypeDesc MT_FIBER_J_J =
      MethodTypeDesc.of(CD_long, CD_FIBER, CD_long);
  private static final ClassDesc CD_THUNK = ClassDesc.of("ghcjvm.rts.Thunk");
  /** W28F-2: {@code $jvmDirect} Integer register helpers (see section contract). */
  private static final ClassDesc CD_BIGNATOPS = ClassDesc.of("ghcjvm.rts.BigNatOps");
  private static final MethodTypeDesc MT_BIGNUM_DIRECT =
      MethodTypeDesc.of(Codegen.CD_CON, CD_FIBER, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_BIGNUM_TOINT =
      MethodTypeDesc.of(CD_long, CD_FIBER, CD_Object);
  /**
   * W28F: {@code integerPowIntDirect} register helper (see section contract).
   * W34AZ: the {@code $w$spowImpl1}/{@code $w$spowImpl} emitter now calls
   * {@code integerPow} (same descriptor); {@code integerPowIntDirect}
   * delegates to it, so boot-archive linkage is unchanged.
   */
  private static final MethodTypeDesc MT_BIGNUM_POW =
      MethodTypeDesc.of(Codegen.CD_CON, CD_FIBER, CD_Object, CD_long);
  /** W34AZ: {@code integerPowInteger} register helper (see section contract). */
  private static final MethodTypeDesc MT_BIGNUM_POW_INT =
      MethodTypeDesc.of(Codegen.CD_CON, CD_FIBER, CD_Object, CD_Object);
  /** Wave 34A: {@code ThreadObserveOps} handle for the {@code $w!!} fast path. */
  private static final ClassDesc CD_THREAD_OBS =
      ClassDesc.of("ghcjvm.rts.ThreadObserveOps");
  /**
   * W257-01: Pixel runtime linkage reachable from generated {@code
   * $jvmDirect} bodies. {@code PosixOpenFlags} and {@code
   * RtsErrorAndMonadOps} are pure-Java (no fiber, no park); {@code
   * PosixFdOps} carries the synchronous fcntl legs (referenced
   * read-only; the sibling lane owns that file).
   */
  private static final ClassDesc CD_PIXEL_POSIX =
      ClassDesc.of("ghcjvm.rts.PosixOpenFlags");
  /** W262-01: {@code PosixPidOps} for the pinned getpid leg in {@code $jvmDirect} bodies. */
  private static final ClassDesc CD_PIXEL_PID =
      ClassDesc.of("ghcjvm.rts.PosixPidOps");
  /** W262-01: {@code int getpid()} descriptor. */
  private static final MethodTypeDesc MT_PIXEL_GETPID =
      MethodTypeDesc.of(CD_int);
  private static final ClassDesc CD_PIXEL_RTSERR =
      ClassDesc.of("ghcjvm.rts.RtsErrorAndMonadOps");
  private static final ClassDesc CD_PIXEL_FDOPS =
      ClassDesc.of("ghcjvm.rts.PosixFdOps");
  /** W257-01: {@code s_isreg(int)}/{@code s_isdir(int)} descriptor. */
  private static final MethodTypeDesc MT_PIXEL_PRED =
      MethodTypeDesc.of(CD_boolean, CD_int);
  /** W257-01: {@code fcntlRead(long, long)} descriptor. */
  private static final MethodTypeDesc MT_PIXEL_FCNTL_READ =
      MethodTypeDesc.of(CD_int, CD_long, CD_long);
  /** W257-01: {@code fcntlWrite(long, long, long)} descriptor. */
  private static final MethodTypeDesc MT_PIXEL_FCNTL_WRITE =
      MethodTypeDesc.of(CD_int, CD_long, CD_long, CD_long);
  /** W257-01: advisory GC hook descriptor. */
  private static final MethodTypeDesc MT_PIXEL_GC =
      MethodTypeDesc.of(CD_void);
  /**
   * W258-05: pointer-identity legs reachable from generated {@code
   * $jvmDirect} bodies. {@code ClosurePtrOps} is a pure-Java RTS class
   * (no fiber, no park).
   */
  private static final ClassDesc CD_CLOSUREPTR =
      ClassDesc.of("ghcjvm.rts.ClosurePtrOps");
  /** W258-05: {@code aToWord(Object)} descriptor. */
  private static final MethodTypeDesc MT_PTR_WORD =
      MethodTypeDesc.of(CD_long, CD_Object);
  /** W258-05: {@code reallyUnsafePtrEqualityUpToTag(Object, Object)} descriptor. */
  private static final MethodTypeDesc MT_PTR_EQ_UPTOTAG =
      MethodTypeDesc.of(CD_int, CD_Object, CD_Object);
  /**
   * W258-05: local {@code Addr} descriptor. The Emitter's {@code
   * CD_ADDR} lives below this block, so the outer-class descriptors
   * cannot reference it by simple name (JLS 8.3.3 forward reference);
   * this names the same runtime class for the two Addr descriptors.
   */
  private static final ClassDesc CD_W258_ADDR =
      ClassDesc.of("ghcjvm.rts.Addr");
  /** W258-05: {@code addrToWord(Addr)} descriptor. */
  private static final MethodTypeDesc MT_PTR_ADDR_WORD =
      MethodTypeDesc.of(CD_long, CD_W258_ADDR);
  /** W258-05: {@code wordToAddr(long)} descriptor. */
  private static final MethodTypeDesc MT_PTR_WORD_ADDR =
      MethodTypeDesc.of(CD_W258_ADDR, CD_long);
  /** W258-05: {@code dup(long)}/{@code isatty(long)} descriptor (INT32 rides the long lane). */
  private static final MethodTypeDesc MT_PIXEL_FD_1 =
      MethodTypeDesc.of(CD_int, CD_long);
  /** W258-05: {@code dup2(long, long)} descriptor. */
  private static final MethodTypeDesc MT_PIXEL_FD_2 =
      MethodTypeDesc.of(CD_int, CD_long, CD_long);
  /** W258-05: {@code lseek64(long, long, long)} descriptor. */
  private static final MethodTypeDesc MT_PIXEL_LSEEK64 =
      MethodTypeDesc.of(CD_long, CD_long, CD_long, CD_long);
  /** W258-05: {@code __hscore_get_errno()} descriptor. */
  private static final MethodTypeDesc MT_PIXEL_GET_ERRNO =
      MethodTypeDesc.of(CD_int);
  /** W258-05: {@code __hscore_set_errno(long)} descriptor. */
  private static final MethodTypeDesc MT_PIXEL_SET_ERRNO =
      MethodTypeDesc.of(CD_void, CD_long);
  /**
   * W259: pinned alloc/event/fd legs reachable from generated {@code
   * $jvmDirect} bodies. All are synchronous RTS legs (no fiber, no
   * park, errno only where the eager row sets it). The class
   * descriptors are local (same JLS 8.3.3 forward-reference reason as
   * {@code CD_W258_ADDR}, and {@code CD_MALLOCOPS}/{@code CD_ADDR}
   * live below this block); {@code CD_W258_ADDR} names the same
   * runtime class for the Addr-typed descriptors, and the fcntl and
   * fd-publish descriptors reuse the identical W257/W258 shapes.
   */
  private static final ClassDesc CD_W259_MALLOC =
      ClassDesc.of("ghcjvm.rts.MallocOps");
  private static final ClassDesc CD_W259_FDTABLE =
      ClassDesc.of("ghcjvm.rts.PosixFdTable");
  private static final ClassDesc CD_W259_EVTSTORE =
      ClassDesc.of("ghcjvm.rts.EventManagerStore");
  private static final ClassDesc CD_W259_IOSTORE =
      ClassDesc.of("ghcjvm.rts.IOManagerThreadStore");
  /** W259: {@code calloc(long, long)} descriptor. */
  private static final MethodTypeDesc MT_W259_CALLOC =
      MethodTypeDesc.of(CD_W258_ADDR, CD_long, CD_long);
  /** W259: {@code realloc(Addr, long)} descriptor. */
  private static final MethodTypeDesc MT_W259_REALLOC =
      MethodTypeDesc.of(CD_W258_ADDR, CD_W258_ADDR, CD_long);
  /** W259: {@code freeHaskellFunPtr(Addr)} descriptor. */
  private static final MethodTypeDesc MT_W259_FREE_HP =
      MethodTypeDesc.of(CD_void, CD_W258_ADDR);
  /** W259: {@code finalizerFreeAddress()} descriptor. */
  private static final MethodTypeDesc MT_W259_FINALIZER_FREE =
      MethodTypeDesc.of(CD_W258_ADDR);
  /** W259: {@code lockFile(int, long, long, int)} descriptor. */
  private static final MethodTypeDesc MT_W259_LOCK =
      MethodTypeDesc.of(CD_int, CD_int, CD_long, CD_long, CD_int);
  /** W259: {@code unlockFile(long)} descriptor. */
  private static final MethodTypeDesc MT_W259_UNLOCK =
      MethodTypeDesc.of(CD_int, CD_long);
  /** W259: {@code getOrSet*(Object)} descriptor (both manager stores). */
  private static final MethodTypeDesc MT_W259_GETORSET =
      MethodTypeDesc.of(CD_Object, CD_Object);
  /**
   * W261: {@code EnvOps} legs reachable from generated {@code $jvmDirect}
   * bodies (mirrors {@code Codegen}'s W260 pinned emitters).
   */
  private static final ClassDesc CD_W261_ENVOPS =
      ClassDesc.of("ghcjvm.rts.EnvOps");
  /** W261: {@code EnvOps.setenv(Addr, Addr, long)} descriptor. */
  private static final MethodTypeDesc MT_W261_SETENV =
      MethodTypeDesc.of(CD_int, CD_W258_ADDR, CD_W258_ADDR, CD_long);
  /** W261: {@code EnvOps.unsetenv(Addr)} descriptor. */
  private static final MethodTypeDesc MT_W261_UNSETENV =
      MethodTypeDesc.of(CD_int, CD_W258_ADDR);
  /** W261: {@code setIOManagerControlFd(int)} descriptor. */
  private static final MethodTypeDesc MT_W261_SET_IO_CONTROL_FD =
      MethodTypeDesc.of(CD_void, CD_int);
  /** W261: {@code MallocOps.invokeForeign(String, String, Object[])} descriptor. */
  private static final MethodTypeDesc MT_W261_INVOKE_FOREIGN = MethodTypeDesc.of(CD_Object,
      CD_String, CD_String, ClassDesc.ofDescriptor("[Ljava/lang/Object;"));
  /** w264: {@code FdWaitOps} poll/kqueue/kevent descriptors. */
  private static final ClassDesc CD_W264_FDWAITOPS =
      ClassDesc.of("ghcjvm.rts.FdWaitOps");
  private static final MethodTypeDesc MT_W264_NATIVEPOLL =
      MethodTypeDesc.of(CD_int, CD_W258_ADDR, CD_long, CD_long);
  private static final MethodTypeDesc MT_W264_NATIVEKQUEUE = MethodTypeDesc.of(CD_int);
  private static final MethodTypeDesc MT_W264_NATIVEKEVENT =
      MethodTypeDesc.of(CD_int, CD_long, CD_W258_ADDR, CD_long, CD_W258_ADDR, CD_W258_ADDR);
  /** W261: {@code MallocOps.resolveLabel(String)} descriptor. */
  private static final MethodTypeDesc MT_W261_RESOLVE_LABEL =
      MethodTypeDesc.of(CD_W258_ADDR, CD_String);
  /** Wave 34A: the ephemeral unboxed pair carrier. */
  private static final ClassDesc CD_UNBOXED_RR =
      ClassDesc.of("ghcjvm.rts.UnboxedRet$RetRR");
  /** Wave 34A: {@code (Fiber, Object) -> Con} (unary Integer workers). */
  private static final MethodTypeDesc MT_BIGNUM_UNARY =
      MethodTypeDesc.of(Codegen.CD_CON, CD_FIBER, CD_Object);
  /** Wave 34A: {@code (Fiber, long) -> Con} ({@code integerFromWord#}). */
  private static final MethodTypeDesc MT_BIGNUM_FROMWORD =
      MethodTypeDesc.of(Codegen.CD_CON, CD_FIBER, CD_long);
  /** Wave 34A: {@code (Fiber, Object, Object, int) -> long} (comparisons). */
  private static final MethodTypeDesc MT_BIGNUM_CMP =
      MethodTypeDesc.of(CD_long, CD_FIBER, CD_Object, CD_Object, CD_int);
  /** Wave 34A: {@code (Fiber, Object, Object) -> RetRR} (pair workers). */
  private static final MethodTypeDesc MT_BIGNUM_PAIR_DIRECT =
      MethodTypeDesc.of(CD_UNBOXED_RR, CD_FIBER, CD_Object, CD_Object);
  /** Wave 34A: {@code (Fiber, Object, long) -> Object} ({@code $w!!}). */
  private static final MethodTypeDesc MT_LIST_INDEX =
      MethodTypeDesc.of(CD_Object, CD_FIBER, CD_Object, CD_long);
  /**
   * W28F-3E: fused word-lane {@code BigNatOps} register helpers (see the
   * section contract): {@code integerMulWordDirect}/{@code
   * integerAddWordDirect} take one unboxed word plus one {@code Integer}
   * reference, the {@code 2Words} pair takes two unboxed words, and the
   * {@code MulAdd} pair fuses the product with the addend.
   */
  private static final MethodTypeDesc MT_BIGNUM_WORD_DIRECT =
      MethodTypeDesc.of(Codegen.CD_CON, CD_FIBER, CD_long, CD_Object);
  private static final MethodTypeDesc MT_BIGNUM_2WORDS_DIRECT =
      MethodTypeDesc.of(Codegen.CD_CON, CD_FIBER, CD_long, CD_long);
  private static final MethodTypeDesc MT_BIGNUM_MULWORDADD =
      MethodTypeDesc.of(Codegen.CD_CON, CD_FIBER, CD_long, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_BIGNUM_MULADD =
      MethodTypeDesc.of(Codegen.CD_CON, CD_FIBER, CD_Object, CD_Object, CD_Object);
  /**
   * W28F-3F: counted {@code Integer} recurrence loop runner ({@code
   * BigNatOps.runCountedIntegerLoop}): {@code
   * (Fiber, int, Object, Object[], long[], String, String) -> Con}.
   * Every descriptor rides the Loader allowlist ({@code Object},
   * {@code String}, {@code BigNatOps}, {@code Con}, {@code Fiber},
   * {@code [Ljava/lang/Object;}, {@code [J}); the two programs travel as
   * biased-char {@code ldc} {@code String} constants with zero
   * {@code <clinit>} and zero per-call allocation.
   */
  private static final MethodTypeDesc MT_COUNTED_LOOP =
      MethodTypeDesc.of(Codegen.CD_CON, CD_FIBER, CD_int, CD_Object,
          Codegen.CD_OBJECT_ARR, CD_long.arrayType(), CD_String, CD_String);

  private static final ClassDesc CD_BA = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final ClassDesc CD_BA_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  /** W29G: pure RTS {@code ThreadId#} foreign helpers (see section contract). */
  private static final ClassDesc CD_MALLOCOPS = ClassDesc.of("ghcjvm.rts.MallocOps");
  private static final MethodTypeDesc MT_THREAD_OO_J =
      MethodTypeDesc.of(CD_long, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_THREAD_O_J =
      MethodTypeDesc.of(CD_long, CD_Object);
  /** W28G: {@code Addr} carrier for OffAddr emitters (see section contract). */
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_ADDR_PLUS =
      MethodTypeDesc.of(CD_ADDR, CD_long);
  private static final MethodTypeDesc MT_ADDR_MINUS_CARRIER =
      MethodTypeDesc.of(CD_long, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_ADDR_CARRIER_CMP =
      MethodTypeDesc.of(CD_boolean, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_ADDR_READ_INT8 =
      MethodTypeDesc.of(CD_byte, CD_long);
  private static final MethodTypeDesc MT_ADDR_READ_CHAR =
      MethodTypeDesc.of(CD_char, CD_long);
  private static final MethodTypeDesc MT_ADDR_WRITE_INT8 =
      MethodTypeDesc.of(CD_void, CD_long, CD_byte);
  /**
   * W34X: multi-byte Word8As Addr# load/store descriptors. The helpers
   * are the exact instance methods the eager OffAddr16/OffAddr32Byte/
   * OffAddr64 families call ({@code long readInt16OffAt(long)}, {@code
   * void writeInt16OffAt(long, long)}, and the 32/64-bit siblings), so
   * the receiver plus offset (plus value for stores) shapes match
   * bit-for-bit including the unaligned little-endian layout.
   */
  private static final MethodTypeDesc MT_ADDR_READ_OFF_AT =
      MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_ADDR_WRITE_OFF_AT =
      MethodTypeDesc.of(CD_void, CD_long, CD_long);
  private static final MethodTypeDesc MT_BA_ADDR =
      MethodTypeDesc.of(CD_ADDR, CD_Object);
  private static final MethodTypeDesc MT_TOUCH =
      MethodTypeDesc.of(CD_void, CD_Object);
  private static final ClassDesc CD_CHARGE = ClassDesc.of("ghcjvm.rts.AllocationCharge");
  private static final MethodTypeDesc MT_J_J = MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_J_BA = MethodTypeDesc.of(CD_BA, CD_long);
  private static final MethodTypeDesc MT_BA_BA = MethodTypeDesc.of(CD_BA, CD_BA);
  private static final MethodTypeDesc MT_BAJJ_V =
      MethodTypeDesc.of(CD_void, CD_BA, CD_long, CD_long);
  /** W29Z-P3-T1: MutVar RTS entry points (mirror MutVarFamily shapes). */
  private static final ClassDesc CD_MUTVAR = ClassDesc.of("ghcjvm.rts.MutVar");
  private static final MethodTypeDesc MT_MUTVAR_READ = MethodTypeDesc.of(CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_WRITE =
      MethodTypeDesc.of(CD_void, CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_SWAP =
      MethodTypeDesc.of(CD_Object, CD_Object);
  private static final MethodTypeDesc MT_BAJBAJJ_V =
      MethodTypeDesc.of(CD_void, CD_BA, CD_long, CD_BA, CD_long, CD_long);
  private static final MethodTypeDesc MT_BAJBAJJ_J =
      MethodTypeDesc.of(CD_long, CD_BA, CD_long, CD_BA, CD_long, CD_long);
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final MethodTypeDesc MT_INFO_Z = MethodTypeDesc.of(CD_boolean);
  private static final ClassDesc CD_HS_ARRAY = ClassDesc.of("ghcjvm.rts.HsArray");
  private static final ClassDesc CD_MATH = ClassDesc.of("java.lang.Math");
  private static final ClassDesc CD_JLONG = ClassDesc.of("java.lang.Long");
  private static final MethodTypeDesc MT_J_LONG_INT = MethodTypeDesc.of(CD_int, CD_long);
  private static final MethodTypeDesc MT_J_LONG_LONG = MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_THUNK_UNWRAP =
      MethodTypeDesc.of(CD_Object, CD_Object);
  /** W275 knot-tying: {@code Thunk.linkHolder() -> Thunk} pre-registration. */
  private static final MethodTypeDesc MT_THUNK_LINK_HOLDER =
      MethodTypeDesc.of(CD_THUNK);
  /** W275 knot-tying: {@code Thunk.publish(Object) -> void} back-edge seal. */
  private static final MethodTypeDesc MT_THUNK_PUBLISH =
      MethodTypeDesc.of(CD_void, CD_Object);
  /**
   * W31: higher-order devirtualization call shapes (see {@link
   * JvmDirectSupport#resolveHo}): {@code resolveHo(Object, int, int,
   * boolean) -> Object} plus one {@code hoCall*} helper per backed lane
   * shape ({@code W}, {@code WW}, {@code R}, {@code RR}), each taking the
   * fiber, the call arguments, and {@code depth - 1}.
   */
  private static final MethodTypeDesc MT_RESOLVE_HO =
      MethodTypeDesc.of(CD_Object, CD_Object, CD_int, CD_int, CD_boolean);
  private static final MethodTypeDesc MT_HO_W =
      MethodTypeDesc.of(CD_long, CD_Object, CD_FIBER, CD_long, CD_int);
  private static final MethodTypeDesc MT_HO_WW =
      MethodTypeDesc.of(CD_long, CD_Object, CD_FIBER, CD_long, CD_long, CD_int);
  private static final MethodTypeDesc MT_HO_R =
      MethodTypeDesc.of(CD_Object, CD_Object, CD_FIBER, CD_Object, CD_int);
  private static final MethodTypeDesc MT_HO_RR =
      MethodTypeDesc.of(CD_Object, CD_Object, CD_FIBER, CD_Object, CD_Object, CD_int);
  private static final MethodTypeDesc MT_HO_ISWHNF =
      MethodTypeDesc.of(CD_boolean, CD_Object);
  private static final MethodTypeDesc MT_CON_TAG = MethodTypeDesc.of(CD_int);
  private static final MethodTypeDesc MT_BA_J = MethodTypeDesc.of(CD_long, CD_BA);
  private static final MethodTypeDesc MT_BAJ_J = MethodTypeDesc.of(CD_long, CD_BA, CD_long);
  /** W29V: {@code (ByteArray, long, long, long) -> long} (word/cas atomics). */
  private static final MethodTypeDesc MT_BAJJJJ_J =
      MethodTypeDesc.of(CD_long, CD_BA, CD_long, CD_long, CD_long);
  /** W29V: {@code (ByteArray, long, long) -> long} (fetch-* atomics). */
  private static final MethodTypeDesc MT_BAJJJ_J =
      MethodTypeDesc.of(CD_long, CD_BA, CD_long, CD_long);
  /** W29V: narrow-CAS RTS entry points (element-indexed, like the word family). */
  private static final ClassDesc CD_NARROW_BA_CAS = ClassDesc.of("ghcjvm.rts.NarrowByteArrayCasOps");
  /** W29V: {@code (Object, long, long, long) -> long} (narrow CAS). */
  private static final MethodTypeDesc MT_OJJJ_J =
      MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long);
  /** W29V: {@code (Fiber) -> int} ({@code MallocOps.checkPostCall} pre/post gates). */
  private static final MethodTypeDesc MT_FIBER_I =
      MethodTypeDesc.of(CD_int, CD_FIBER);
  private static final MethodTypeDesc MT_HS_READ = MethodTypeDesc.of(CD_Object, CD_int);
  private static final MethodTypeDesc MT_HS_LENGTH = MethodTypeDesc.of(CD_int);

  /** Value evaluator: leaves exactly one word/ref value on the stack. */
  private static final class Emitter {
    final Codegen.Method m;
    final Ctx ctx;
    final Map<String, Codegen.Local> env;
    /**
     * W29V: lanes of body-bound scalar temps (case/alt binders, multi
     * results, join formals, let temporaries). Method params (worker
     * formals plus lifted frees) resolve through {@code m.repEnv}; a
     * strict-let temp such as {@code case $sat = primop(...) of ...}
     * lives only in {@code env}, so {@link #foreignArgRep} would refuse
     * it even though Scan admitted the identical lane through its
     * scope. Every site that binds a non-void temp records its true
     * lane here with save/restore discipline; misses stay fail-closed.
     */
    final Map<String, Rep> laneEnv = new HashMap<>();
    /**
     * W31: cached admission flag for this emission (one {@code
     * System.getProperty} per worker instead of one per call site). The
     * runtime honors the same flag independently.
     */
    final boolean hoOn;
    /** W24: non-null while emitting a {@code $jvmDirect} worker body. */
    RecInfo rec;
    /** W24: loop header for self-tail backedges. */
    Label loopHead;
    /** W24: shared abort block (sets the flag, returns a dummy value). */
    Label abortLab;
    /**
     * W24: thunk-peek abort block (sets the flag via
     * {@code abortThunkPeek} with no cooldown until the 8-strike
     * limit, then returns a dummy value). All {@link #peekOrAbort}
     * sites target this label; every other deopt targets
     * {@link #abortLab}.
     */
    Label thunkAbortLab;
    /**
     * W24: true once a live {@link #peekOrAbort} site targets {@link
     * #thunkAbortLab}. When false the label is deferred to the abort
     * offset (never bound live), so peek-free workers emit no dead
     * block with a bound label.
     */
    boolean thunkAbortEdgeLive;
    /**
     * W24: true once any {@link #peekOrAbort} site (live or dead)
     * targets {@link #thunkAbortLab}. A wholly unreferenced label is
     * never bound: the classfile backend fills dead bound-label regions
     * with nop/athrow plus Throwable StackMapTable frames, which the
     * Loader allowlist refuses.
     */
    boolean thunkRefd;
    /**
     * W24: transient-scheduler yield block (sets the abort flag with
     * zero cooldown, then returns a dummy value). All {@link #checkPoll}
     * sites and the fuel-quantum transient-refusal branch target this
     * label; only depth exhaustion, total-step exhaustion, genuine
     * multi-fiber quantum expiry, and genuine shape deopts target {@link
     * #abortLab}.
     */
    Label yieldAbortLab;
    /**
     * W24: true once a live yield site targets {@link #yieldAbortLab}.
     * When false the label is deferred to the abort offset (never bound
     * live), so yield-free workers emit no dead block with a bound
     * label.
     */
    boolean yieldAbortEdgeLive;
    /**
     * W24: true once any yield site (live or dead) targets {@link
     * #yieldAbortLab}. A wholly unreferenced label is never bound (see
     * {@link #thunkRefd}).
     */
    boolean yieldRefd;
    /**
     * W24: true once a live site targets the shared {@link #abortLab}
     * (depth exhaustion, total-step exhaustion, multi-fiber quantum
     * expiry, shape deopts). The abort
     * block is emitted at method end exactly then, so it always carries
     * a live incoming edge.
     */
    boolean abortEdgeLive;
    /**
     * W24: true once any site (live or dead) targets the shared {@link
     * #abortLab}. A wholly unreferenced abort label is never bound (see
     * {@link #thunkRefd}).
     */
    boolean abortRefd;
    /**
     * Wave 33Q: dedicated depth-exhaustion abort block ({@code depth <= 0}
     * ONLY), separated from {@link #abortLab} so general/bignum-null bailouts
     * (e.g. warmup round 0 unevaluated {@code modulus} in {@code
     * bignum-arith-show:arith}) keep {@link JvmDirectSupport#ABORT_COOLDOWN}
     * ({@code 64}) instead of locking out short loops under {@code maxDepth * 2}.
     */
    Label depthAbortLab;
    boolean depthAbortEdgeLive;
    boolean depthRefd;
    /**
     * See Note [Compact $jvmDirect backedge guards] (shared unwind): one
     * method-shared dummy-return block for non-tail calls whose callee
     * already set {@code f.jvmDirectAbort}. Unlike {@link #abortLab} it
     * arms no cooldown and sets no flag: the pending result is popped and
     * a lone dummy value returns, so every {@code flagPropagate}
     * predecessor stays empty-stack with one shared return per lane.
     */
    Label unwindLab;
    boolean unwindEdgeLive;
    boolean unwindRefd;
    /** W24: fuel/step accumulator for the quantum path. */
    Codegen.Local steps;
    /**
     * W24x: local quantum countdown for the single-fiber fast lane. Counts
     * down from {@link JvmDirectSupport#JVM_DIRECT_QUANTUM} to zero on
     * backedges while the unbounded guard holds (zero Fiber heap traffic);
     * reset to the full quantum by the shared slow tail after every
     * successful refill. Stale once the heap lane takes over (the guard
     * never flips back except under test reset).
     */
    Codegen.Local qFuel;
    /** W24: loop-invariant ref formals of the worker (elide shuffle). */
    Set<String> invariants = Set.of();
    /**
     * w289-e01: parallel-copy staging temporaries pooled by target
     * formal slot. Distinct backedge/jump sites in one arm segment are
     * mutually exclusive, so they reuse one slot per target instead of
     * extending {@code maxLocals} by the sum over sites. Arm rewinds
     * lower {@code m.next} below pooled slots; {@link #stagingTmp}
     * revalidates {@code slot < m.next} before every reuse, so a pooled
     * slot the rewind has since handed to another temp is never reused.
     */
    final Map<Integer, Codegen.Local> stagingPool = new HashMap<>();
    /**
     * W31: hoisted higher-order targets, keyed by function plus call
     * shape and expected result direction. Entries are resolved once
     * before {@link #loopHead} (outside the fuel-counted loop, so
     * HotSpot C2 profiles one monomorphic receiver per call site);
     * dynamic sites whose shape misses the cache resolve inline at the
     * site (correct, one extra resolve per call).
     */
    record HoKey(String fun, int nWords, int nRefs, boolean wordResult) {}
    final Map<HoKey, Codegen.Local> hoCaches = new HashMap<>();
    /**
     * W28F-3E: single-use unboxed {@code IS(w#)} word locals. When a {@code
     * let}-bound {@code Con.W1(IS, w)} is consumed only as a word argument
     * of admitted {@code integerAdd}/{@code integerMul} calls, the emitter
     * skips the {@code Con.W1} allocation and binds the unboxed word here;
     * {@link #bignumDirect} routes those sites to the fused word-lane
     * helpers. Restored on {@code let} exit.
     */
    final Map<String, Codegen.Local> isWordEnv = new HashMap<>();
    /**
     * Wave 34A: one tail-only non-recursive {@code let-no-escape} {@code
     * jumped-to} join lowered as an in-method {@link Label} basic block
     * (see {@link #canInlineTailJoin}): jumps copy the actuals into the
     * join formals in parallel and {@code goto} the label, so a chain of
     * sequential-guard joins costs zero Java stack frames and zero {@code
     * depth} instead of one out-of-line {@code jd*$jvmDirect} call per
     * join per loop iteration. Keyed lexically by binder key with
     * save/restore discipline, so shadowing binds hide correctly.
     */
    static final class InlineJoin {
      final Label label;
      final List<Rep> reps;
      final List<Codegen.Local> formals;
      boolean jumped = false;
      boolean allDepthProven = true;
      InlineJoin(Label label, List<Rep> reps, List<Codegen.Local> formals) {
        this.label = label;
        this.reps = reps;
        this.formals = formals;
      }
      List<Rep> formalReps() {
        return reps;
      }
      List<Codegen.Local> formals() {
        return formals;
      }
    }
    final Map<String, InlineJoin> inlineJoins = new HashMap<>();
    /**
     * W24: whether {@code depth > 0} is proven on the current
     * straight-line spine (same discipline as {@code $pureRec}: the depth
     * local is loop-invariant within one activation and every abort
     * unwinds at once).
     */
    boolean depthProven;
    /**
     * W24c: whether the current program point is reachable from the
     * method entry. A deopt {@code goto abortLab}, a return, or a {@code
     * goto loopHead} ends the live spine; the next binding of an
     * edge-live label restores it (see {@link #bind} and {@link
     * #dispatchLive}). Labels bound while {@code live} is false carry no
     * live incoming edge, so they are deferred to the abort offset
     * instead: java.lang.classfile replaces dead blocks that carry bound
     * labels with nop/athrow plus Throwable StackMapTable frames, which
     * the Loader allowlist rightly refuses.
     */
    boolean live = true;
    /**
     * W24c: liveness captured at the enclosing case dispatch. Arm and
     * default labels are targeted from that dispatch, so they are live
     * exactly when the dispatch was. Saved and restored across nested
     * cases (see {@link #kase}).
     */
    boolean dispatchLive = true;
    /**
     * W24c: labels bound only from dead code (or never targeted). Aliased
     * to the abort offset at method end: their dead branches stay dead,
     * live code is untouched, and no dead block carries a bound label.
     */
    final List<Label> deferred = new ArrayList<>();

    /**
     * W24c: bind a label that is edge-live exactly when {@code edgeLive}
     * holds (targeted from live code, or fallthrough-live). Otherwise
     * defer it to the abort offset (see {@link #deferred}). Every created
     * label is therefore bound exactly once, and no dead block carries a
     * bound label. The current point takes the label's liveness: a live
     * label restores the spine, a deferred one keeps it dead.
     */
    void bind(String site, Label l, boolean edgeLive) {
      if (System.getProperty("jvmDirect.debug") != null && rec != null
          && rec.selfKey().contains("\"Main\"")) {
        System.err.println("W24CBIND rec=" + rec.selfKey() + " site=" + site + " live=" + live
            + " edgeLive=" + edgeLive + " ndeferred=" + deferred.size());
      }
      if (edgeLive) {
        m.cb.labelBinding(l);
      } else {
        deferred.add(l);
      }
      live = edgeLive;
    }

    /**
     * W24c: bind a case-join label ({@code done}/{@code end}). Arm-end
     * transfers to a join emit only on live fallthrough (and tail joins
     * never transfer at all), so a dead join is provably unreferenced:
     * drop it instead of deferring, keeping the method end free of dead
     * bound labels (see the {@code emitJvmDirect} tail note). A dead join
     * means the enclosing expression is unreachable on every path (every
     * arm deoptimized or returned), so unwind with {@link DeadCode} at
     * once: returning normally would let the caller keep emitting dead
     * bytecode after the abort jump, which the classfile backend fills
     * with nop/athrow plus Throwable StackMapTable frames the Loader
     * refuses. Arm boundaries and the method level catch the unwind.
     */
    void bindJoin(String site, Label l, boolean edgeLive) {
      if (edgeLive) {
        m.cb.labelBinding(l);
      }
      live = edgeLive;
      if (!edgeLive) {
        throw new DeadCode();
      }
    }

    /** W24c: mark the current point dead after an unconditional transfer. */
    void terminal() {
      live = false;
    }

    /**
     * W24: record a transfer to the shared abort block. Must be called
     * while {@link #live} still reflects the transfer's own liveness
     * (before any {@link #terminal} that follows it).
     */
    void refAbort() {
      abortRefd = true;
      abortEdgeLive |= live;
    }

    void refDepthAbort() {
      depthRefd = true;
      depthAbortEdgeLive |= live;
    }

    /**
     * See Note [Compact $jvmDirect backedge guards] (shared unwind):
     * record a transfer to the shared unwind block (same calling
     * convention as {@link #refAbort}, but with the caller's own
     * liveness: the unwind block carries no cooldown).
     */
    void refUnwind(boolean edgeLive) {
      unwindRefd = true;
      unwindEdgeLive |= edgeLive;
    }

    /**
     * W24: record a transfer to the thunk-peek abort block (see {@link
     * #refAbort} for the calling convention).
     */
    void refThunk() {
      thunkRefd = true;
      thunkAbortEdgeLive |= live;
    }

    /**
     * W24: record a transfer to the transient yield block (see {@link
     * #refAbort} for the calling convention).
     */
    void refYield() {
      yieldRefd = true;
      yieldAbortEdgeLive |= live;
    }

    Emitter(Codegen.Method m, Ctx ctx, Map<String, Codegen.Local> env) {
      this.m = m;
      this.ctx = ctx;
      this.env = env;
      this.hoOn = hoDevirtEnabled();
    }

    void loadLocal(Codegen.Local l) {
      if (l.ref()) {
        m.cb.aload(l.slot());
      } else {
        m.cb.lload(l.slot());
      }
    }

    void storeLocal(Codegen.Local l) {
      if (l.ref()) {
        m.cb.astore(l.slot());
      } else {
        m.cb.lstore(l.slot());
      }
    }

    /** Allocate a temp of an explicit lane (Method.alloc sizes slots). */
    Codegen.Local tmp(Rep rep) {
      return m.alloc(rep.isRef());
    }

    /**
     * w289-e01: pooled staging temp for target slot {@code targetSlot}
     * (see {@link #stagingPool}). Fail-closed on rewind staleness: a
     * cached slot at or above the live watermark was rewound and may
     * have been reallocated, so allocate fresh and re-pool it.
     */
    Codegen.Local stagingTmp(int targetSlot, Rep rep) {
      Codegen.Local t = stagingPool.get(targetSlot);
      if (t == null || t.slot() >= m.next) {
        t = tmp(rep);
        stagingPool.put(targetSlot, t);
      }
      return t;
    }

    /**
     * w289-e01: second phase of a staged parallel copy, shared by the
     * self-tail backedge ({@code base = freeCount}) and inline-join jumps
     * ({@code base = 0}): staged sources load from their pooled temp,
     * disjoint sources move directly (see {@link #needsStagingTmp}).
     */
    void emitParallelWriteback(
        List<Arg> actuals,
        List<Codegen.Local> targets,
        List<Codegen.Local> tmps,
        List<Boolean> skip,
        int base)
        throws Codegen.Failure {
      for (int i = 0; i < tmps.size(); i++) {
        if (skip.get(i)) {
          continue;
        }
        if (tmps.get(i) != null) {
          loadLocal(tmps.get(i));
        } else {
          loadArg(actuals.get(i - base));
        }
        storeLocal(targets.get(i));
      }
    }

    /*
     * Note [Worker Sibling-Arm Slot Rewind]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * (w287-e03, mirroring Codegen's Note [Sibling-Arm Slot Rewind]) A
     * $jvmDirect worker loop emits mutually exclusive case arms into one
     * method, but {@code tmp} allocated monotonically, so a loop with N
     * arms each allocating k temps carried maxLocals at the SUM of arm
     * temps though one arm runs per iteration, and sequential
     * {@code multi}-case lane temps in one loop body accumulated the same
     * way. Every StackMap frame then listed dead locals, pushing hot
     * workers past the C2/Graal inline budgets that keep multi-return
     * loops allocation-free.
     *
     * <p>{@link #armCheckpoint} is taken after every local live across arms
     * is bound (the scrutinee temp, the fused-compare binder), and
     * {@link #rewindArm} restores it before each sibling arm and before
     * the arm join: each arm writes any fallthrough value on the operand
     * stack (non-tail) or transfers terminally (tail), and the merge reads
     * only pre-checkpoint slots, so slots at/above the checkpoint are dead
     * between arms. Sequential multi-case bodies rewind to their lane-temp
     * floor in their {@code finally} after env/laneEnv restoration. The
     * rewind never crosses a case boundary with a live binding: hoisted
     * HO caches, formals, depth, steps, and qFuel all sit below every
     * checkpoint, arm-scoped env entries are restored before the rewind,
     * and reused slot numbers always ride fresh {@code Local} objects, so
     * no stale slot identity survives. An out-of-range checkpoint fails
     * closed in {@code Method.rewindSlots}.
     */
    /** w287-e03: current slot watermark for sibling-arm reuse (see Note above). */
    int armCheckpoint() {
      return m.slotCheckpoint();
    }

    /** w287-e03: reuse slots at/above {@code cp} (see Note [Worker Sibling-Arm Slot Rewind]). */
    void rewindArm(int cp) throws Codegen.Failure {
      m.rewindSlots(cp);
    }

    /**
     * w287-e03: rewind to the lowest slot in {@code tmps} after their
     * scoped body restored every binding (sequential multi-case reuse; see
     * Note [Worker Sibling-Arm Slot Rewind]). An empty list is a no-op.
     */
    void rewindAfterTemps(List<Codegen.Local> tmps) throws Codegen.Failure {
      if (tmps == null || tmps.isEmpty()) {
        return;
      }
      int floor = Integer.MAX_VALUE;
      for (Codegen.Local t : tmps) {
        floor = Math.min(floor, t.slot());
      }
      rewindArm(floor);
    }

    boolean tryLoadStaticOrNullaryRef(Ident id) {
      Integer idx = ctx.sharedNullaryIndex(ctx.resolveKey(id.key()));
      String conKey = conKeyOrNull(id);
      if (idx == null && conKey != null) {
        idx = ctx.sharedNullaryIndex(conKey);
      }
      if (idx == null) {
        idx = ctx.staticClosureIndex(ctx.resolveKey(id.key()));
      }
      if (idx == null) {
        return false;
      }
      m.cb.aload(0);
      m.cb.getfield(ctx.thisClass(), "statics", Codegen.CD_OBJECT_ARR);
      EmitterSupport.pushInt(m.cb, idx);
      m.cb.aaload();
      return true;
    }

    void loadArg(Arg a) throws Codegen.Failure {
      if (a instanceof VarArg va) {
        // W277-s1b: exact synthetic absent-sum bottom (Scan admitted
        // the lifted lane above): push the null reference lane value,
        // mirroring Codegen.staticVal. The slot is lazy; a strict
        // projection that enters it faults in the dispatcher, and
        // the abort edge replays through the eager machine.
        if (Admission.isAbsentSumBottom(va.id())) {
          m.cb.aconst_null();
          return;
        }
        Codegen.Local l = env.get(va.id().key());
        if (l == null) {
          if (!tryLoadStaticOrNullaryRef(va.id())) {
            throw refuseNotInScope("local", va.id());
          }
          return;
        }
        loadLocal(l);
      } else if (a instanceof LitArg la) {
        // W259: the pinned &free label may ride a reference field or
        // carrier (Scan proved the ADDR lane above).
        if (isFinalizerFreeLit(la.lit())) {
          m.cb.invokestatic(CD_W259_MALLOC, "finalizerFreeAddress",
              MT_W259_FINALIZER_FREE);
        } else {
          EmitterSupport.pushLong(m.cb, litWord(la.lit()));
        }
      } else {
        throw new Codegen.Failure("jvmDirect: bad argument");
      }
    }

    static long litWord(Lit l) throws Codegen.Failure {
      if ("char".equals(l.kind())) {
        try {
          return Long.parseLong(l.value());
        } catch (NumberFormatException e) {
          throw refuseDetail("bad char literal", l.value());
        }
      }
      if (!"number".equals(l.kind())) {
        throw refuseDetail("literal kind", l.kind());
      }
      try {
        if ("int".equals(l.type()) || "int8".equals(l.type()) || "int16".equals(l.type())
            || "int32".equals(l.type()) || "int64".equals(l.type())) {
          return Long.parseLong(l.value());
        }
        if ("word".equals(l.type()) || "word8".equals(l.type()) || "word16".equals(l.type())
            || "word32".equals(l.type()) || "word64".equals(l.type())) {
          return Long.parseUnsignedLong(l.value());
        }
      } catch (NumberFormatException e) {
        throw refuseDetail("bad literal", l.value());
      }
      throw refuseDetail("literal type", l.type());
    }

    /**
     * W24b: entry gates. The entry bridges ({@code $direct} prologue,
     * call-site bridges, self-tail backedges) already own the {@link
     * JvmDirectSupport#shouldEnter} gate, so the worker emits no probe
     * at offset 0: a worker-entry refusal used to jump to the
     * cooldown-arming abort block, which re-armed the cooldown on every
     * call while a bridge skipped the gate and locked speculation out
     * for the life of the process. Nested worker-to-worker calls run
     * mid-speculation under the root call's gate, so no gate is needed
     * there either.
     *
     * <p>W29V: pre-iteration fuel gate for workers that may execute an
     * irreversible op (unsafe-scalar C downcall or mutating {@code
     * MutableByteArray#} atomic). Once such an op has executed, a
     * mid-loop quantum abort would unwind to the entry bridge and
     * replay the side effect, so a worker entering in multi-fiber mode
     * with low fiber fuel refuses entry cleanly — nothing has executed
     * yet, so the eager fallback runs exactly once — and a bounded tile
     * entering with ample fuel finishes without a mid-tile abort.
     * Single-fiber keeps the zero-cost fast lane (the static guard
     * folds); the check is one guard plus two field reads.
     *
     * <p>W29V [P1]: workers that may execute an unsafe C downcall take
     * the strict lane — multi-fiber entry refuses with no fuel bypass.
     * A self-tail {@code DIRTY_FOREIGN} loop of more than 4,096
     * iterations would otherwise hit the round-robin quantum abort
     * ({@link JvmDirectSupport#quantumSlowPath}) mid-loop and replay
     * already-executed C side effects. Atomic-only workers keep the
     * fuel bypass: {@code DIRTY_ATOMIC} forbids self-tail transfers,
     * so the bounded tile finishes without a mid-tile abort.
     */
    void entryGates(Closure cl) {
      if (cl == null || cl.body() == null || !mentionsIrreversibleOp(cl.body())) {
        return;
      }
      live = true;
      refAbort();
      m.cb.invokestatic(CD_INFO, "isSingleFiberUnbounded", MT_INFO_Z);
      Label ok = m.cb.newLabel();
      m.cb.ifne(ok);
      if (!mentionsUserForeignOp(cl.body())) {
        m.cb.aload(1);
        m.cb.getfield(CD_FIBER, "fuel", CD_long);
        m.cb.ldc(512L);
        m.cb.lcmp();
        m.cb.ifge(ok);
      }
      m.cb.goto_(abortLab);
      terminal();
      bind("entry-fuel-guard", ok, true);
      if (mentionsGatedUserForeignOp(cl.body())) {
        refYield();
        m.cb.aload(1);
        m.cb.invokestatic(CD_MALLOCOPS, "checkPostCall", MT_FIBER_I);
        m.cb.ifne(yieldAbortLab);
      }
    }

    /**
     * Wave 33Q: pre-peek lifted entry parameters for non-tail-recursive bignum
     * workers. Pure self-tail loops skip this completely (avoiding false aborts
     * on lazy pair/accumulator thunks across cooperative quantum yields, e.g.
     * {@code integer-divmod}), while deep non-tail workers (including static-arg
     * inner workers called at {@code depth - 1}, e.g. {@code Rsa.power n m
     * (code chunk)}) abort in 0 steps before recursing 750+ frames to {@code
     * n == 0} and hitting {@code abortThunkPeek} on the unwind.
     */
    void emitBignumEntryRefWhnf(Closure cl) {
      if (rec == null || !hasNonTailRecursiveCall(cl.body(), true)) {
        return;
      }
      Set<String> entryRefs = new LinkedHashSet<>();
      for (Map.Entry<String, Codegen.Local> e : env.entrySet()) {
        if (e.getValue() != null && e.getValue().ref()) {
          entryRefs.add(e.getKey());
        }
      }
      if (entryRefs.isEmpty()) {
        return;
      }
      Set<String> hit = new HashSet<>();
      collectBignumEntryRefs(cl.body(), entryRefs, Set.of(), hit);
      if (hit.isEmpty()) {
        return;
      }
      if (rec.freeCount() > 0) {
        int idx = 0;
        for (Map.Entry<String, Codegen.Local> e : env.entrySet()) {
          if (idx >= rec.freeCount()) {
            break;
          }
          if (e.getValue() != null && e.getValue().ref()
              && idx < rec.formalReps().size()
              && rec.formalReps().get(idx).kind() == Rep.Kind.LIFTED) {
            hit.add(e.getKey());
          }
          idx++;
        }
      }
      for (Map.Entry<String, Codegen.Local> e : env.entrySet()) {
        if (!hit.contains(e.getKey())) {
          continue;
        }
        Codegen.Local l = e.getValue();
        loadLocal(l);
        m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
        m.cb.dup();
        Label ok = m.cb.newLabel();
        m.cb.ifnonnull(ok);
        m.cb.pop();
        refThunk();
        m.cb.goto_(thunkAbortLab);
        terminal();
        bind("entry-bignum-whnf", ok, true);
        storeLocal(l);
      }
    }

    boolean hasNonTailRecursiveCall(Expr e, boolean inTail) {
      if (e == null) {
        return false;
      }
      if (e instanceof TickE t) {
        return hasNonTailRecursiveCall(t.body(), inTail);
      }
      if (e instanceof App app) {
        if (app.fun() == null) {
          return false;
        }
        if (!inTail && isHoCallSite(app)) {
          return true;
        }
        String callee = ctx.resolveKey(app.fun().key());
        JRecTarget t = ctx.recTarget(callee);
        if (t == null || !t.recursive()) {
          return false;
        }
        // Any non-tail recursive call, or a mutual-tail call to a fellow worker
        // (which also consumes depth - 1 rather than looping to loopHead).
        return !inTail || !callee.equals(rec.selfKey());
      }
      if (e instanceof LetE l) {
        if (l.binds() != null) {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure tc) {
              boolean joinBody = l.noEscape() && tc.args() != null && !tc.args().isEmpty();
              if (hasNonTailRecursiveCall(tc.body(), joinBody ? inTail : false)) {
                return true;
              }
            }
          }
        }
        return hasNonTailRecursiveCall(l.body(), inTail);
      }
      if (e instanceof CaseE c) {
        if (hasNonTailRecursiveCall(c.scrut(), false)) {
          return true;
        }
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            if (hasNonTailRecursiveCall(a.rhs(), inTail)) {
              return true;
            }
          }
        }
      }
      return false;
    }

    static void collectBignumEntryRefs(
        Expr e, Set<String> entryRefs, Set<String> shadowed, Set<String> hit) {
      if (e == null) {
        return;
      }
      if (e instanceof TickE t) {
        collectBignumEntryRefs(t.body(), entryRefs, shadowed, hit);
        return;
      }
      if (e instanceof App app) {
        if (isAnyBignumRefOp(app.fun()) && app.args() != null) {
          for (Arg a : app.args()) {
            if (a instanceof VarArg va) {
              String k = va.id().key();
              if (entryRefs.contains(k) && !shadowed.contains(k)) {
                hit.add(k);
              }
            }
          }
        }
        return;
      }
      if (e instanceof LetE l) {
        Set<String> nextShadow = new HashSet<>(shadowed);
        if (l.binds() != null) {
          for (Bind b : l.binds()) {
            if (b.binder() != null && b.binder().id() != null) {
              nextShadow.add(b.binder().id().key());
            }
          }
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure tc) {
              Set<String> rhsShadow = new HashSet<>(l.rec() ? nextShadow : shadowed);
              if (tc.args() != null) {
                for (Binder p : tc.args()) {
                  if (p.id() != null) {
                    rhsShadow.add(p.id().key());
                  }
                }
              }
              collectBignumEntryRefs(tc.body(), entryRefs, rhsShadow, hit);
            }
          }
        }
        collectBignumEntryRefs(l.body(), entryRefs, nextShadow, hit);
        return;
      }
      if (e instanceof CaseE c) {
        collectBignumEntryRefs(c.scrut(), entryRefs, shadowed, hit);
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            Set<String> altShadow = new HashSet<>(shadowed);
            if (c.binder() != null && c.binder().id() != null) {
              altShadow.add(c.binder().id().key());
            }
            if (a.binders() != null) {
              for (Binder b : a.binders()) {
                if (b.id() != null) {
                  altShadow.add(b.id().key());
                }
              }
            }
            collectBignumEntryRefs(a.rhs(), entryRefs, altShadow, hit);
          }
        }
      }
    }

    /** W24b: whether an argument is the erased state token in emission. */
    boolean argIsVoidE(Arg a) {
      if (isStateToken(a)) {
        return true;
      }
      if (a instanceof VarArg va) {
        if (env.get(va.id().key()) != null) {
          return false;
        }
        // W24d: a statics-slot data closure — or a canonical nullary
        // constructor — is a real reference, not the erased state dummy.
        // Erased state formals take no local; anything else missing here
        // fails loudly in loadArg instead.
        String key = ctx.resolveKey(va.id().key());
        String conKey = conKeyOrNull(va.id());
        return ctx.staticClosureIndex(key) == null
            && ctx.sharedNullaryIndex(key) == null
            && (conKey == null || ctx.sharedNullaryIndex(conKey) == null);
      }
      return false;
    }

    /** Evaluate {@code e} to one stack value of the lane the gate proved. */
    void value(Expr e) throws Codegen.Failure {
      if (e instanceof LitE l) {
        // W259: the pinned &free function label lowers to the
        // MallocOps.finalizerFreeAddress leg (the libc free address
        // the C-finalizer leg routes to free), mirroring Codegen.
        if (isFinalizerFreeLit(l.lit())) {
          m.cb.invokestatic(CD_W259_MALLOC, "finalizerFreeAddress",
              MT_W259_FINALIZER_FREE);
          return;
        }
        EmitterSupport.pushLong(m.cb, litWord(l.lit()));
        return;
      }
      if (e instanceof TickE t) {
        value(t.body());
        return;
      }
      if (e instanceof App app && app.args().isEmpty()) {
        Codegen.Local l = env.get(app.fun().key());
        if (l != null) {
          loadLocal(l);
          if (l.ref()) {
            m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
            peekOrAbort();
          }
          return;
        }
        if (tryLoadStaticOrNullaryRef(app.fun())) {
          m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
          peekOrAbort();
          return;
        }
        callValue(app);
        return;
      }
      if (e instanceof ConE c) {
        if (ctx.isTupleCon(c.con().key())) {
          // Wired unboxed tuple: no object exists; deliver the single
          // non-void component (or the dummy for all-void tuples).
          con(c.con().key(), c.args());
          return;
        }
        if (isStateCon(c.con().name())) {
          for (Arg a : c.args()) {
            if (!argIsVoidE(a)) {
              throw new Codegen.Failure("jvmDirect: state con carries a value");
            }
          }
          // The erased state identity: a dummy long for stack uniformity.
          m.cb.lconst_0();
          return;
        }
        con(c.con().key(), c.args());
        return;
      }
      if (e instanceof OpE op) {
        primOp(op);
        return;
      }
      if (e instanceof App app) {
        callValue(app);
        return;
      }
      if (e instanceof LetE l) {
        let(l, false);
        return;
      }
      if (e instanceof CaseE c) {
        kase(c, false);
        return;
      }
      throw new Codegen.Failure("jvmDirect: unsupported expression");
    }

    /**
     * W24: evaluate {@code e} in tail position: the value produced
     * becomes the method result. Tail calls to the worker itself loop
     * back to the method header in constant Java stack; every other
     * shape evaluates and returns.
     */
    void tail(Expr e) throws Codegen.Failure {
      if (e instanceof App app && app.args().isEmpty()) {
        Codegen.Local l = env.get(app.fun().key());
        if (l != null) {
          loadLocal(l);
          returnResult();
          return;
        }
        if (!rec.wordResult() && tryLoadStaticOrNullaryRef(app.fun())) {
          returnResult();
          return;
        }
        callTail(app);
        return;
      }
      if (e instanceof App app) {
        callTail(app);
        return;
      }
      if (e instanceof TickE t) {
        tail(t.body());
        return;
      }
      if (e instanceof LetE l) {
        let(l, true);
        return;
      }
      if (e instanceof CaseE c) {
        kase(c, true);
        return;
      }
      value(e);
      returnResult();
      // W24c: tail position never falls through (every path above ends
      // in a return, a loop-back jump, a deopt jump, or a propagated
      // DeadCode). Reaching here would emit dead bytecode after a
      // terminal transfer, which the classfile backend fills with
      // nop/athrow plus Throwable frames; end the region instead. The
      // arm-boundary and method-level catches land this on a join.
      throw new DeadCode();
    }

    /**
     * W24: return the stack top as the {@code $jvmDirect} method result,
     * enforcing that any non-aborted reference result is settled WHNF.
     */
    void returnResult() {
      if (rec.multiResult()) {
        // W278-s2c: the stack already holds the scalarized carrier
        // (built by con() or returned by a sibling multi-lane call);
        // its word lanes are strict values, so no WHNF peek applies.
        m.cb.areturn();
      } else if (rec.wordResult()) {
        m.cb.lreturn();
      } else {
        m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
        peekOrAbort();
        m.cb.areturn();
      }
      terminal();
    }

    void returnRaw() {
      if (rec.multiResult()) {
        // W278-s2c: sibling multi-lane call result already on the stack.
        m.cb.areturn();
      } else if (rec.wordResult()) {
        m.cb.lreturn();
      } else {
        m.cb.areturn();
      }
      terminal();
    }

    boolean isSelfLocal(Arg a, Codegen.Local formal) {
      if (!(a instanceof VarArg va)) {
        return false;
      }
      Codegen.Local bound = env.get(va.id().key());
      return bound != null && bound.slot() == formal.slot() && bound.ref() == formal.ref();
    }

    /**
     * See Note [Compact $jvmDirect backedge guards] (staged parallel
     * copies) and Note [Prefix-ordered parallel copy] (w290-e01,
     * mirroring {@code PureWorkerLowering}): write-backs emit in index
     * order, so actual {@code a} needs a staging temporary exactly when
     * an EARLIER write-back already stored over its source slot (its
     * slot lies in {@code storedEarlierSlots}, the targets of earlier
     * non-skip moves) — a strict subset of the old full-target-set
     * rule. Literals never stage (no local to clobber); a statics-slot
     * or nullary-constructor reference has no env local and is never a
     * copy target, so it moves directly. Staged sources are snapshotted
     * before any store and direct sources are read before their slot is
     * stored, so parallel-copy semantics are unchanged.
     */
    boolean needsStagingTmp(Arg a, Set<Integer> storedEarlierSlots) {
      if (!(a instanceof VarArg va)) {
        return false;
      }
      Codegen.Local src = env.get(va.id().key());
      return src != null && storedEarlierSlots.contains(src.slot());
    }

    /**
     * P0 B3 (See Note [Tight scalar worker materialization]): the JVM
     * local already holding a word-case scrutinee, or null when the
     * scrutinee must materialize. A bare variable (through ticks) that
     * resolves to an in-scope word-lane local dispatches directly: the
     * dispatch reads the local exactly as the spilled copy would, and
     * arm bodies address the value through the case binder (which
     * aliases or copies through its own discipline), so no arm observes
     * a difference. Binder slots are write-once and loop-back
     * write-backs target entry formals only (distinct monotone-allocated
     * slots), so no later store clobbers the reused local. Dynamic
     * scrutinees, calls, primops, literals, and any ref-lane surprise
     * return null and keep the legacy devirtualize-or-spill path (a
     * dynamic higher-order scrutinee always carries call arguments, so
     * it never matches the bare-variable shape above).
     */
    Codegen.Local scrutineeLocal(Expr scrut) {
      Expr e = scrut;
      while (e instanceof TickE t) {
        e = t.body();
      }
      if (!(e instanceof App app) || app.args() == null || !app.args().isEmpty()) {
        return null;
      }
      Codegen.Local l = env.get(app.fun().key());
      if (l == null || l.ref()) {
        return null;
      }
      return l;
    }

    /** W24: return a dummy value on an abort unwind (flag already set). */
    void returnDummy() {
      if (rec.multiResult()) {
        // W278-s2c: the null carrier is the multi-lane bounce sentinel;
        // every consumer checks the abort flag before extracting fields.
        m.cb.aconst_null();
        m.cb.areturn();
      } else if (rec.wordResult()) {
        m.cb.lconst_0();
        m.cb.lreturn();
      } else {
        m.cb.aconst_null();
        m.cb.areturn();
      }
      terminal();
    }

    /**
     * W24: transient yield block: set {@code f.jvmDirectAbort} with zero
     * cooldown and return a dummy value, so the entry bridge runs the
     * explicit-stack fallback with identical Haskell semantics. Used for
     * cooperative preemption ({@code pollFlags != 0}),
     * checking/frame-counting mode, delivering async exceptions, and
     * armed allocation limits: normal scheduling, not failed
     * speculation, so the next bridge call re-enters at once.
     */
    void emitAbortYield() {
      m.cb.aload(1);
      EmitterSupport.pushInt(m.cb, 1);
      m.cb.putfield(CD_FIBER, "jvmDirectAbort", CD_boolean);
      returnDummy();
    }

    /**
     * W24: shared abort block: set {@code f.jvmDirectAbort}, arm the
     * anti-retry cooldown, and return a dummy value, so the entry bridge
     * runs the explicit-stack fallback with identical Haskell semantics.
     * Reserved strictly for failed speculation: depth exhaustion,
     * total-step exhaustion, genuine multi-fiber quantum expiry, and
     * genuine shape deopts.
     */
    void emitAbort() {
      m.cb.aload(1);
      EmitterSupport.pushInt(m.cb, 1);
      m.cb.putfield(CD_FIBER, "jvmDirectAbort", CD_boolean);
      m.cb.aload(1);
      // B3: bipush is the same two bytes as ldc with one fewer pool entry.
      EmitterSupport.pushInt(m.cb, JvmDirectSupport.ABORT_COOLDOWN);
      m.cb.putfield(CD_FIBER, "jvmDirectCooldown", CD_int);
      returnDummy();
    }

    /** Wave 33Q: depth-exhaustion abort block ({@code depth <= 0} only). */
    void emitAbortDepth() {
      m.cb.aload(1);
      EmitterSupport.pushInt(m.cb, 1);
      m.cb.putfield(CD_FIBER, "jvmDirectAbort", CD_boolean);
      m.cb.aload(1);
      m.cb.ldc(Math.max(JvmDirectSupport.ABORT_COOLDOWN, maxDepth() * 2));
      m.cb.putfield(CD_FIBER, "jvmDirectCooldown", CD_int);
      returnDummy();
    }

    /**
     * W24: thunk-peek abort block: set {@code f.jvmDirectAbort} via
     * {@code abortThunkPeek} (no cooldown until 8 straight thunk
     * bailouts with no commit or refill) and return a dummy value,
     * so the entry bridge runs the explicit-stack fallback which
     * forces the thunk exactly once.
     */
    void emitAbortThunkPeek() {
      m.cb.aload(1);
      m.cb.invokestatic(CD_JVM_DIRECT, "abortThunkPeek", MT_FIBER_V);
      returnDummy();
    }

    /**
     * W24b: load a call's arguments: lambda-lifted free variables first
     * (loop-invariant locals already in scope), then the formal arguments
     * in order, skipping erased state positions (which take no JVM
     * value). Arity was proved by the analysis; a mismatch here fails
     * loudly instead of emitting a misaligned call.
     */
    void loadCallArgs(JRecTarget t, App app) throws Codegen.Failure {
      for (String fk : t.freeKeys()) {
        Codegen.Local l = env.get(fk);
        if (l == null) {
          throw refuseNotInScope("free var", fk);
        }
        loadLocal(l);
      }
      List<Arg> args = app.args();
      List<Rep> formals = t.formalReps();
      if (args.size() != formals.size()) {
        throw refuseDetail("arity mismatch calling", app.fun());
      }
      for (int i = 0; i < formals.size(); i++) {
        if (formals.get(i).isVoid()) {
          continue;
        }
        loadArg(args.get(i));
      }
    }

    /**
     * W24b: call a known-but-unadmitted same-module function. The worker
     * cannot execute it (no worker method exists), so abort before the
     * call with an empty stack: the entry bridge clears the flag and runs
     * the normal explicit-stack path, which executes the callee exactly.
     * Cold error/update paths deoptimize this way without refusing the
     * hot caller.
     */
    void deoptCall(App app) {
      refAbort();
      m.cb.goto_(abortLab);
      terminal();
      throw new DeadCode();
    }

    /**
     * W31: whether an application is an admitted dynamic higher-order
     * site from the emitter's point of view: a scope-local reference
     * function with no static worker target (fellow workers, lifted
     * loops, and known functions keep their existing paths) and a
     * helper-backed argument shape. Admission (see {@link #hoAdmitted})
     * additionally enforced tail/scrutinee position plus the replay
     * gate; the emitter only runs for admitted workers, so a site
     * passing this check is reachable exactly where the emitter
     * handles it (tail or case scrutinee).
     */
    boolean isHoCallSite(App app) {
      if (!hoOn || app.args() == null || app.args().isEmpty()) {
        return false;
      }
      if (isBignumDirectCall(app.fun()) || isBignumToIntCall(app.fun())
          || isPowImplCall(app.fun()) || isDivZeroCall(app.fun())
          || isOverflowCall(app.fun())
          || isBignumUnaryCall(app.fun()) || isBignumFromWordCall(app.fun())
          || isBignumToWordCall(app.fun()) || isBignumCmpCall(app.fun())
          || isBignumPairCall(app.fun()) || isListIndexCall(app.fun())
          || isSyntheticOnlyCall(app.fun())) {
        return false;
      }
      Codegen.Local f = env.get(app.fun().key());
      if (f == null || !f.ref()) {
        return false;
      }
      String callee = ctx.resolveKey(app.fun().key());
      if (ctx.recTarget(callee) != null || ctx.isKnownFunction(callee)) {
        return false;
      }
      return hoShapeEmit(app) != null;
    }

    /**
     * W31: argument shape of a call site from emitter locals (word lane
     * for long-carried locals and literals, reference lane for object
     * locals and module-statics slots). Mirrors {@link #hoSiteScan};
     * null on any internal inconsistency (the caller then throws, as
     * for any unanalyzable site).
     */
    HoShape hoShapeEmit(App app) {
      int words = 0;
      int refs = 0;
      for (Arg a : app.args()) {
        if (isStateToken(a)) {
          return null;
        }
        if (a instanceof LitArg la) {
          try {
            litWord(la.lit());
          } catch (Codegen.Failure f) {
            return null;
          }
          words++;
        } else if (a instanceof VarArg va) {
          Codegen.Local l = env.get(va.id().key());
          if (l == null) {
            // Module-statics / nullary-constructor slot (see loadArg):
            // a reference lane.
            refs++;
          } else if (l.ref()) {
            refs++;
          } else {
            words++;
          }
        } else {
          return null;
        }
      }
      return hoShape(words, refs);
    }

    /** W31: load a dynamic function value (always a reference local). */
    void loadHoFun(App app) throws Codegen.Failure {
      Codegen.Local f = env.get(app.fun().key());
      if (f == null || !f.ref()) {
        throw refuseDetail("higher-order function is not in scope:", app.fun());
      }
      loadLocal(f);
    }

    /**
     * W31: resolve one higher-order target: a hoisted loop-invariant
     * handle when the (function, shape, direction) matches the
     * pre-header cache, an inline {@code resolveHo} otherwise. The
     * runtime caches resolutions process-wide, so the inline path
     * costs one map probe per call.
     */
    Codegen.Local hoTarget(App app, HoShape sh, boolean wordResult) throws Codegen.Failure {
      HoKey key = new HoKey(app.fun().key(), sh.nWords(), sh.nRefs(), wordResult);
      Codegen.Local hit = hoCaches.get(key);
      if (hit != null) {
        return hit;
      }
      Codegen.Local t = m.alloc(true);
      loadHoFun(app);
      EmitterSupport.pushInt(m.cb, sh.nWords());
      EmitterSupport.pushInt(m.cb, sh.nRefs());
      EmitterSupport.pushInt(m.cb, wordResult ? 1 : 0);
      m.cb.invokestatic(CD_JVM_DIRECT, "resolveHo", MT_RESOLVE_HO);
      storeLocal(t);
      return t;
    }

    /**
     * W31: devirtualized higher-order invocation. Loads the resolved
     * target (hoisted or inline), splits a miss into the transient
     * thunk-peek lane (re-enter immediately; the eager fallback forces
     * the thunk) and the permanent lane (unknown callee; cooldown-armed
     * abort), then runs the fuel/depth gates and the lane-exact {@code
     * hoCall*} helper with {@code depth - 1}. A callee abort propagates
     * through the already-set flag. Tail sites return the value;
     * scrutinee sites leave it on the stack.
     */
    void hoInvoke(App app, HoShape sh, boolean wordResult, boolean tail)
        throws Codegen.Failure {
      // W31 (M2): the lanes must agree with the result direction before
      // any helper is selected: a mix would pick a descriptor whose slot
      // count the verifier rejects (or underflows the stack at emit
      // time). Analysis refuses such sites first (see {@link #hoAdmitted}),
      // so reaching here is an internal inconsistency and fails loudly
      // instead of emitting bad bytecode.
      if (!Scan.hoDirectionOk(sh, wordResult)) {
        throw refuseDetail("higher-order lane/direction mismatch at", app.fun());
      }
      Codegen.Local tgt = hoTarget(app, sh, wordResult);
      boolean branchLive = live;
      loadLocal(tgt);
      Label ok = m.cb.newLabel();
      m.cb.ifnonnull(ok);
      loadHoFun(app);
      m.cb.invokestatic(CD_JVM_DIRECT, "isWhnf", MT_HO_ISWHNF);
      Label perm = m.cb.newLabel();
      m.cb.ifne(perm);
      refThunk();
      m.cb.goto_(thunkAbortLab);
      terminal();
      bind("ho-thunk", perm, branchLive);
      refAbort();
      m.cb.goto_(abortLab);
      terminal();
      bind("ho-ok", ok, branchLive);
      fuelQuantum();
      depthCheck();
      loadLocal(tgt);
      m.cb.aload(1);
      for (Arg a : app.args()) {
        loadArg(a);
      }
      m.cb.iload(rec.depth().slot());
      EmitterSupport.pushInt(m.cb, 1);
      m.cb.isub();
      String helper;
      MethodTypeDesc mt;
      if (wordResult && sh.nWords() == 1) {
        helper = "hoCallW";
        mt = MT_HO_W;
      } else if (wordResult) {
        helper = "hoCallWW";
        mt = MT_HO_WW;
      } else if (sh.nRefs() == 1) {
        helper = "hoCallR";
        mt = MT_HO_R;
      } else {
        helper = "hoCallRR";
        mt = MT_HO_RR;
      }
      m.cb.invokestatic(CD_JVM_DIRECT, helper, mt);
      flagPropagate(wordResult ? Rep.INT : Rep.LIFTED);
      if (tail) {
        returnRaw();
      }
    }

    /** W31: admitted dynamic call in tail position (see {@link #hoAdmitted}). */
    void hoTail(App app) throws Codegen.Failure {
      HoShape sh = hoShapeEmit(app);
      if (sh == null) {
        throw refuseDetail("higher-order shape mismatch at", app.fun());
      }
      hoInvoke(app, sh, rec.wordResult(), true);
    }

    /**
     * W31: admitted dynamic call in scrutinee position (see {@link
     * #hoAdmitted}): the case owns the expected direction, so a
     * direction mismatch misses at resolve time and bounces to the
     * eager path with exact semantics.
     */
    void hoScrutinee(App app, boolean wordResult) throws Codegen.Failure {
      HoShape sh = hoShapeEmit(app);
      if (sh == null) {
        throw refuseDetail("higher-order shape mismatch at", app.fun());
      }
      hoInvoke(app, sh, wordResult, false);
    }

    /**
     * W31: resolve loop-invariant higher-order targets before {@link
     * #loopHead} (outside the fuel-counted loop): one resolve per
     * worker entry per (function, shape, direction), so the hot loop
     * carries only the handle load and HotSpot C2 profiles one
     * monomorphic receiver per call site. Skips (inline resolve at the
     * site) are a missed optimization, never a miscompile.
     */
    void hoistInvariantHo(Closure cl) {
      if (invariants.isEmpty()) {
        return;
      }
      Map<String, Boolean> scope = new HashMap<>();
      for (Binder b : cl.args()) {
        if (!isVoidFormal(b) && b.reps() != null && b.reps().size() == 1
            && !b.reps().get(0).isVoid()) {
          scope.put(b.id().key(), b.reps().get(0).isRef());
        }
      }
      hoistWalk(cl.body(), true, null, scope);
    }

    /** W31: scoped walk feeding {@link #hoistInvariantHo}. */
    void hoistWalk(Expr e, boolean inTail, Boolean scrutWord, Map<String, Boolean> scope) {
      if (e instanceof App app && app.args() != null && !app.args().isEmpty()
          && invariants.contains(app.fun().key())) {
        HoShape sh = hoShapeWalkArgs(app, scope);
        Boolean dir = inTail ? rec.wordResult() : scrutWord;
        // W31 (M2): only hoist direction-matching resolves; a mismatched
        // site resolves inline at most (its miss bounces), never through a
        // wrongly-directed hoisted handle.
        if (sh != null && dir != null && Scan.hoDirectionOk(sh, dir)) {
          HoKey key = new HoKey(app.fun().key(), sh.nWords(), sh.nRefs(), dir);
          if (!hoCaches.containsKey(key)) {
            Codegen.Local f = env.get(app.fun().key());
            if (f != null && f.ref()) {
              Codegen.Local t = m.alloc(true);
              m.cb.aload(f.slot());
              EmitterSupport.pushInt(m.cb, sh.nWords());
              EmitterSupport.pushInt(m.cb, sh.nRefs());
              EmitterSupport.pushInt(m.cb, dir ? 1 : 0);
              m.cb.invokestatic(CD_JVM_DIRECT, "resolveHo", MT_RESOLVE_HO);
              storeLocal(t);
              hoCaches.put(key, t);
            }
          }
        }
        return;
      }
      if (e instanceof TickE t) {
        hoistWalk(t.body(), inTail, scrutWord, scope);
        return;
      }
      if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs
              && b.binder().reps() != null && b.binder().reps().size() == 1
              && !b.binder().reps().get(0).isVoid()) {
            scope.put(b.binder().id().key(), b.binder().reps().get(0).isRef());
          } else if (!l.rec() && b.rhs() instanceof Closure tc
              && (tc.args() == null || tc.args().isEmpty())
              && "updatable".equals(tc.update())
              && b.binder().reps() != null
              && b.binder().reps().equals(List.of(Rep.LIFTED))) {
            // W34B: a speculative subterm thunk binds a settled reference;
            // inner bindings stay inside the thunk body (walked with the
            // body scope when the thunk is emitted inline).
            scope.put(b.binder().id().key(), true);
          }
        }
        hoistWalk(l.body(), inTail, scrutWord, scope);
        return;
      }
      if (e instanceof CaseE c) {
        if (c.altType() != null && "multi".equals(c.altType().t())) {
          // State sequencing: dynamic calls in multi arms have no
          // emitter path (admission refuses them); never hoist here.
          return;
        }
        Rep sr = altRep(c);
        Boolean dir = (sr == null || sr.isVoid()) ? null : !sr.isRef();
        hoistWalk(c.scrut(), false, dir, scope);
        for (Alt a : c.alts()) {
          Map<String, Boolean> inner = new HashMap<>(scope);
          if (c.binder() != null && c.binder().id() != null
              && c.binder().reps() != null && c.binder().reps().size() == 1
              && !c.binder().reps().get(0).isVoid()) {
            inner.put(c.binder().id().key(), c.binder().reps().get(0).isRef());
          }
          if (a.binders() != null) {
            for (Binder b : a.binders()) {
              if (b.reps() != null && b.reps().size() == 1 && !b.reps().get(0).isVoid()) {
                inner.put(b.id().key(), b.reps().get(0).isRef());
              }
            }
          }
          hoistWalk(a.rhs(), inTail, null, inner);
        }
      }
    }

    /** W31: call-argument shape from a hoist-walk scope (null if unknowable). */
    HoShape hoShapeWalkArgs(App app, Map<String, Boolean> scope) {
      int words = 0;
      int refs = 0;
      for (Arg a : app.args()) {
        if (a instanceof LitArg) {
          words++;
        } else if (a instanceof VarArg va) {
          Boolean r = scope.get(va.id().key());
          if (r == null) {
            return null;
          }
          if (r) {
            refs++;
          } else {
            words++;
          }
        } else {
          return null;
        }
      }
      return hoShape(words, refs);
    }

    /**
     * W28F-2: call an admitted external Integer worker through its
     * {@code BigNatOps} register helper. The helper answers a fresh
     * canonical {@code Con} (or {@code null} on unevaluated/invalid input
     * or a zero divisor); a null answer aborts to the shared block so the
     * eager path forces and raises exactly. The helper accumulates its
     * own commit charge, so the worker writes zero fiber registers here.
     * In tail position the answered value is the worker result.
     */
    void bignumDirect(App app, boolean tail) throws Codegen.Failure {
      String name = app.fun().name();
      boolean isAdd = "integerAdd".equals(name);
      boolean isMul = "integerMul".equals(name);
      // W28F-3E: unboxed word lanes (see isWordEnv): + and * are
      // commutative, so the word rides first and the reference second.
      if ((isAdd || isMul) && app.args() != null && app.args().size() == 2) {
        Codegen.Local w0 = isWordEnv.get(varKeyOrNull(app.args().get(0)));
        Codegen.Local w1 = isWordEnv.get(varKeyOrNull(app.args().get(1)));
        if (w0 != null && w1 != null) {
          m.cb.aload(1);
          loadLocal(w0);
          loadLocal(w1);
          m.cb.invokestatic(CD_BIGNATOPS,
              isMul ? "integerMul2WordsDirect" : "integerAdd2WordsDirect",
              MT_BIGNUM_2WORDS_DIRECT);
          bignumNullCheck(tail);
          return;
        }
        if (w0 != null || w1 != null) {
          Codegen.Local w = w0 != null ? w0 : w1;
          Arg other = w0 != null ? app.args().get(1) : app.args().get(0);
          m.cb.aload(1);
          loadLocal(w);
          loadArg(other);
          m.cb.invokestatic(CD_BIGNATOPS,
              isMul ? "integerMulWordDirect" : "integerAddWordDirect",
              MT_BIGNUM_WORD_DIRECT);
          bignumNullCheck(tail);
          return;
        }
      }
      String method = switch (name) {
        case "integerAdd" -> "integerAddDirect";
        case "integerSub" -> "integerSubDirect";
        case "integerMul" -> "integerMulDirect";
        case "integerMod" -> "integerModDirect";
        case "integerQuot" -> "integerQuotDirect";
        case "integerRem" -> "integerRemDirect";
        case "integerDiv" -> "integerDivDirect";
        case "integerGcd" -> "integerGcdDirect";
        default -> throw refuseDetail("bad bignum call", app.fun());
      };
      if (app.args() == null || app.args().size() != 2) {
        throw refuseDetail("bignum arity mismatch calling", app.fun());
      }
      m.cb.aload(1);
      loadArg(app.args().get(0));
      loadArg(app.args().get(1));
      m.cb.invokestatic(CD_BIGNATOPS, method, MT_BIGNUM_DIRECT);
      bignumNullCheck(tail);
    }

    /**
     * W28F-3E: shared post-call null check for {@code BigNatOps} register
     * helpers (a null answer aborts to the shared block so the eager path
     * forces and raises exactly). In tail position the helper already
     * answered a non-null {@code Con}, so the value returns directly
     * ({@link #returnRaw}) instead of re-peeking it.
     */
    void bignumNullCheck(boolean tail) {
      // W24c: the null check continues emission (binds the ok label for
      // the fall-through), exactly like the fellow-worker flag check, so
      // scrutinee-spine calls keep every dispatch label live.
      boolean branchLive = live;
      m.cb.dup();
      Label ok = m.cb.newLabel();
      m.cb.ifnonnull(ok);
      m.cb.pop();
      refThunk();
      m.cb.goto_(thunkAbortLab);
      terminal();
      bind("bignum-direct", ok, branchLive);
      if (tail) {
        returnRaw();
      }
    }

    /**
     * Wave 34A: call an {@code Integer} unary worker ({@code integerAbs},
     * {@code integerNegate}, {@code integerSignum}) through its {@code
     * BigNatOps} register helper. The helper already answered a non-null
     * {@code Con} on success, so the shared post-call null check applies.
     */
    void bignumUnary(App app, boolean tail) throws Codegen.Failure {
      String method = switch (app.fun().name()) {
        case "integerAbs" -> "integerAbsDirect";
        case "integerNegate" -> "integerNegateDirect";
        case "integerSignum" -> "integerSignumDirect";
        default -> throw refuseDetail("bad bignum unary call", app.fun());
      };
      if (app.args() == null || app.args().size() != 1) {
        throw refuseDetail("bignum unary arity mismatch calling", app.fun());
      }
      m.cb.aload(1);
      loadArg(app.args().get(0));
      m.cb.invokestatic(CD_BIGNATOPS, method, MT_BIGNUM_UNARY);
      bignumNullCheck(tail);
    }

    /**
     * Wave 34A: call {@code integerFromWord#} through its register
     * helper. The unsigned word lane rides a long local (never the
     * signed {@code IS} word environment). The shared post-call null
     * check applies (null only when the link lacks the descriptors).
     */
    void bignumFromWord(App app, boolean tail) throws Codegen.Failure {
      if (app.args() == null || app.args().size() != 1) {
        throw refuseDetail("fromWord arity mismatch calling", app.fun());
      }
      m.cb.aload(1);
      loadArg(app.args().get(0));
      m.cb.invokestatic(CD_BIGNATOPS, "integerFromWordDirect", MT_BIGNUM_FROMWORD);
      bignumNullCheck(tail);
    }

    /**
     * Wave 34A: call {@code integerToWord#} through its register helper.
     * An invalid peek aborts inside the helper (flag set, {@code 0L}
     * answer, dead on the abort path), so the flag propagates exactly
     * like {@code integerToInt#}.
     */
    void bignumToWord(App app, boolean tail) throws Codegen.Failure {
      if (app.args() == null || app.args().size() != 1) {
        throw refuseDetail("toWord arity mismatch calling", app.fun());
      }
      m.cb.aload(1);
      loadArg(app.args().get(0));
      m.cb.invokestatic(CD_BIGNATOPS, "integerToWordDirect", MT_BIGNUM_TOINT);
      flagPropagate(Rep.WORD);
      if (tail) {
        returnResult();
      }
    }

    /**
     * Wave 34A: call an {@code Integer} comparison worker through {@code
     * BigNatOps.integerCmpDirect} with the matching {@code CMP_*}
     * selector. An invalid peek aborts inside the helper (flag set,
     * {@code 0L} answer, dead on the abort path), so the flag propagates
     * exactly like the other word-lane helpers.
     */
    void bignumCmp(App app, boolean tail) throws Codegen.Failure {
      int cmpOp = switch (app.fun().name()) {
        case "integerEq#" -> BigNatOps.CMP_EQ;
        case "integerNe#" -> BigNatOps.CMP_NE;
        case "integerLt#" -> BigNatOps.CMP_LT;
        case "integerLe#" -> BigNatOps.CMP_LE;
        case "integerGt#" -> BigNatOps.CMP_GT;
        case "integerGe#" -> BigNatOps.CMP_GE;
        default -> throw refuseDetail("bad bignum cmp call", app.fun());
      };
      if (app.args() == null || app.args().size() != 2) {
        throw refuseDetail("bignum cmp arity mismatch calling", app.fun());
      }
      m.cb.aload(1);
      loadArg(app.args().get(0));
      loadArg(app.args().get(1));
      EmitterSupport.pushInt(m.cb, cmpOp);
      m.cb.invokestatic(CD_BIGNATOPS, "integerCmpDirect", MT_BIGNUM_CMP);
      flagPropagate(Rep.INT);
      if (tail) {
        returnResult();
      }
    }

    /**
     * Wave 34A: call {@code GHC.Internal.List.$w!!} through {@code
     * ThreadObserveOps.listIndexDirect} (the error thunk is verified by
     * admission but never loaded: the helper raises through the eager
     * path on out-of-bounds). The helper sets the abort flag itself on
     * every refusal (thunk peek, anti-retry cooldown, or cooperative
     * yield), so the null check returns the worker dummy directly
     * without touching the cooldown. On success the helper already
     * answered the element in WHNF; tail position returns it raw.
     */
    void listIndexDirect(App app, boolean tail) throws Codegen.Failure {
      if (app.args() == null || app.args().size() != 3) {
        throw refuseDetail("listIndex arity mismatch calling", app.fun());
      }
      m.cb.aload(1);
      loadArg(app.args().get(1));
      loadArg(app.args().get(2));
      m.cb.invokestatic(CD_THREAD_OBS, "listIndexDirect", MT_LIST_INDEX);
      boolean branchLive = live;
      m.cb.dup();
      Label ok = m.cb.newLabel();
      m.cb.ifnonnull(ok);
      m.cb.pop();
      returnDummy();
      bind("list-index", ok, branchLive);
      if (tail) {
        returnRaw();
      }
    }

    /** W28F-3E: the variable key of an argument, or null for literals. */
    static String varKeyOrNull(Arg a) {
      return a instanceof VarArg va ? va.id().key() : null;
    }

    /**
     * W28F-2: call {@code integerToInt#} through its register helper. An
     * invalid peek aborts inside the helper (flag set, {@code 0L}
     * answered); the flag propagation below unwinds exactly like a
     * post-call abort check, so the eager path forces exactly.
     */
    void bignumToInt(App app, boolean tail) throws Codegen.Failure {
      if (app.args() == null || app.args().size() != 1) {
        throw new Codegen.Failure("jvmDirect: integerToInt# arity mismatch");
      }
      m.cb.aload(1);
      loadArg(app.args().get(0));
      m.cb.invokestatic(CD_BIGNATOPS, "integerToIntDirect", MT_BIGNUM_TOINT);
      flagPropagate(Rep.INT);
      if (tail) {
        returnResult();
      }
    }

    /**
     * W28F: call {@code $w$spowImpl1}/{@code $w$spowImpl} through the
     * {@code integerPow} register helper. A {@code null} answer
     * (negative exponent, unevaluated/invalid base) aborts to the shared
     * block so the eager path (exact GHC error/force semantics) runs.
     * In tail position the answered value is the worker result.
     *
     * <p>W34AZ: the lifted-exponent {@code powImpl_$spowImpl2} routes to
     * {@link #bignumPowInteger} instead (same abort discipline, two lifted
     * references).
     */
    void bignumPow(App app, boolean tail) throws Codegen.Failure {
      if (app.fun() != null && "powImpl_$spowImpl2".equals(app.fun().name())) {
        bignumPowInteger(app, tail);
        return;
      }
      if (app.args() == null || app.args().size() != 2) {
        throw refuseDetail("powImpl arity mismatch calling", app.fun());
      }
      m.cb.aload(1);
      loadArg(app.args().get(0));
      loadArg(app.args().get(1));
      m.cb.invokestatic(CD_BIGNATOPS, "integerPow", MT_BIGNUM_POW);
      boolean branchLive = live;
      m.cb.dup();
      Label ok = m.cb.newLabel();
      m.cb.ifnonnull(ok);
      m.cb.pop();
      refThunk();
      m.cb.goto_(thunkAbortLab);
      terminal();
      bind("bignum-pow", ok, branchLive);
      if (tail) {
        returnResult();
      }
    }

    /**
     * W34AZ: call the lifted-exponent {@code powImpl_$spowImpl2}
     * ({@code (Integer, Integer) -> Integer}) through the
     * {@code integerPowInteger} register helper. A {@code null} answer
     * (astronomical or negative exponent, unevaluated/invalid operands)
     * aborts to the shared block so the eager path (exact GHC error/force
     * semantics) runs. In tail position the answered value is the worker
     * result.
     */
    void bignumPowInteger(App app, boolean tail) throws Codegen.Failure {
      if (app.args() == null || app.args().size() != 2) {
        throw refuseDetail("powImpl arity mismatch calling", app.fun());
      }
      m.cb.aload(1);
      loadArg(app.args().get(0));
      loadArg(app.args().get(1));
      m.cb.invokestatic(CD_BIGNATOPS, "integerPowInteger", MT_BIGNUM_POW_INT);
      boolean branchLive = live;
      m.cb.dup();
      Label ok = m.cb.newLabel();
      m.cb.ifnonnull(ok);
      m.cb.pop();
      refThunk();
      m.cb.goto_(thunkAbortLab);
      terminal();
      bind("bignum-pow-int", ok, branchLive);
      if (tail) {
        returnResult();
      }
    }

    /**
     * W24b: non-tail call to a same-module worker ({@code $jvmDirect}
     * with {@code depth - 1}, or plain {@code $pure} for total leaves).
     * Known-but-unadmitted targets deoptimize before the call.
     */
    void callValue(App app) throws Codegen.Failure {
      if (isBignumDirectCall(app.fun())) {
        bignumDirect(app, false);
        return;
      }
      if (isBignumToIntCall(app.fun())) {
        bignumToInt(app, false);
        return;
      }
      // Wave 34A: the unary, from-word, to-word, comparison, and list
      // indexing workers (the two-result pair workers never reach value
      // position: they appear only as multi-case scrutinees).
      if (isBignumUnaryCall(app.fun())) {
        bignumUnary(app, false);
        return;
      }
      if (isBignumFromWordCall(app.fun())) {
        bignumFromWord(app, false);
        return;
      }
      if (isBignumToWordCall(app.fun())) {
        bignumToWord(app, false);
        return;
      }
      if (isBignumCmpCall(app.fun())) {
        bignumCmp(app, false);
        return;
      }
      if (isListIndexCall(app.fun())) {
        listIndexDirect(app, false);
        return;
      }
      if (isPowImplCall(app.fun())) {
        bignumPow(app, false);
        return;
      }
      if ((isDivZeroCall(app.fun()) || isOverflowCall(app.fun()))
          && app.args().isEmpty()) {
        deoptCall(app);
        return;
      }
      // W257-01: the absent-sum panic deoptimizes exactly like the
      // divZeroError edge (Scan admitted it with a lifted lane, so
      // the eager machine raises here).
      if (isAbsentSumCall(app.fun()) && app.args().isEmpty()) {
        deoptCall(app);
        return;
      }
      // W276-s1c: saturated synthetic-monad calls deoptimize likewise
      // (Scan admitted the shape with a lifted lane above).
      if (isSyntheticMonadApp(app)) {
        deoptCall(app);
        return;
      }
      // W31: dynamic higher-order calls never reach value position
      // except through an admitted case scrutinee (handled in
      // wordCase/refCase): anything else here is an internal
      // inconsistency and fails loudly, as before.
      if (isHoCallSite(app)) {
        throw refuseDetail("higher-order call outside scrutinee:", app.fun());
      }
      String callee = ctx.resolveKey(app.fun().key());
      JRecTarget t = ctx.recTarget(callee);
      if (t == null) {
        if (ctx.isKnownFunction(callee)) {
          deoptCall(app);
          return;
        }
        throw refuseDetail("callee has no worker:", app.fun());
      }
      if (!t.recursive()) {
        m.cb.aload(0);
        m.cb.aload(1);
        loadCallArgs(t, app);
        m.cb.invokevirtual(ctx.thisClass(), t.method(),
            Codegen.pureMt(t.pureParams(), t.resultRep(), false));
        return;
      }
      // W278-s2c: a multi-lane sibling call only type-checks against a
      // multi-lane caller (the carrier rides the stack); any other
      // direction is a shape surprise and deoptimizes before the call.
      if (isMultiLanes(t.resultLanes()) && !rec.multiResult()) {
        deoptCall(app);
        return;
      }
      // W24x: fuelQuantum already polls once per backedge on every lane.
      fuelQuantum();
      depthCheck();
      m.cb.aload(0);
      m.cb.aload(1);
      loadCallArgs(t, app);
      m.cb.iload(rec.depth().slot());
      EmitterSupport.pushInt(m.cb, 1);
      m.cb.isub();
      m.cb.invokevirtual(ctx.thisClass(), t.method(),
          jvmDirectMt(t.callParams(), t.resultRep(), t.resultLanes()));
      // W278-s2c: the carrier is one reference slot on abort-unwind.
      flagPropagate(isMultiLanes(t.resultLanes()) ? Rep.LIFTED : t.resultRep());
    }

    /**
     * W24: tail call to a same-module worker. A self-tail call copies the
     * actuals into the formals in parallel and jumps back to the loop
     * header (constant Java stack, no depth consumed); a mutual-tail call
     * invokes the sibling with {@code depth - 1} and returns its value;
     * a leaf call evaluates and returns. A sibling abort propagates
     * through the already-set flag.
     */
    void callTail(App app) throws Codegen.Failure {
      InlineJoin ij = inlineJoins.get(app.fun().key());
      if (ij != null) {
        jumpInlineJoin(ij, app);
        return;
      }
      if (isBignumDirectCall(app.fun())) {
        bignumDirect(app, true);
        return;
      }
      if (isBignumToIntCall(app.fun())) {
        bignumToInt(app, true);
        return;
      }
      // Wave 34A: tail calls to the unary, from-word, to-word,
      // comparison, and list indexing workers.
      if (isBignumUnaryCall(app.fun())) {
        bignumUnary(app, true);
        return;
      }
      if (isBignumFromWordCall(app.fun())) {
        bignumFromWord(app, true);
        return;
      }
      if (isBignumToWordCall(app.fun())) {
        bignumToWord(app, true);
        return;
      }
      if (isBignumCmpCall(app.fun())) {
        bignumCmp(app, true);
        return;
      }
      if (isListIndexCall(app.fun())) {
        listIndexDirect(app, true);
        return;
      }
      if (isPowImplCall(app.fun())) {
        bignumPow(app, true);
        return;
      }
      if ((isDivZeroCall(app.fun()) || isOverflowCall(app.fun()))
          && app.args().isEmpty()) {
        deoptCall(app);
        return;
      }
      // W257-01: absent-sum panic in tail position (see the value
      // path above).
      if (isAbsentSumCall(app.fun()) && app.args().isEmpty()) {
        deoptCall(app);
        return;
      }
      // W276-s1c: saturated synthetic-monad call in tail position.
      if (isSyntheticMonadApp(app)) {
        deoptCall(app);
        return;
      }
      // W31: admitted dynamic higher-order tail call (see hoAdmitted):
      // resolve and devirtualize, bouncing to the eager path on miss.
      if (isHoCallSite(app)) {
        hoTail(app);
        return;
      }
      String callee = ctx.resolveKey(app.fun().key());
      JRecTarget t = ctx.recTarget(callee);
      if (t == null) {
        if (ctx.isKnownFunction(callee)) {
          deoptCall(app);
          return;
        }
        throw refuseDetail("callee has no worker:", app.fun());
      }
      if (!t.recursive()) {
        m.cb.aload(0);
        m.cb.aload(1);
        loadCallArgs(t, app);
        m.cb.invokevirtual(ctx.thisClass(), t.method(),
            Codegen.pureMt(t.pureParams(), t.resultRep(), false));
        returnResult();
        return;
      }
      if (callee.equals(rec.selfKey())) {
        // W24b: self-tail loop-back (through the local-name alias for
        // lifted loops). Lifted loops prepend their free
        // variables as loop-invariant leading formals, so the actuals
        // align at offset freeCount (void positions carry no local and
        // need no move; free-var formals elide through isSelfLocal).
        // See Note [Compact $jvmDirect backedge guards] (staged parallel
        // copies): only clobbered sources ride temporaries; the rest move
        // directly in the second phase (disjoint from every store).
        int base = rec.freeCount();
        if (app.args().size() + base != rec.formalReps().size()) {
          throw new Codegen.Failure("jvmDirect: self-tail arity mismatch");
        }
        // w290-e01: prefix rule (See Note [Prefix-ordered parallel
        // copy]): only sources clobbered by an EARLIER write-back ride
        // staging temporaries, so tight backedges stage strictly fewer
        // temps than the old full-target-set rule.
        Set<Integer> storedEarlier = new HashSet<>();
        List<Codegen.Local> tmps = new ArrayList<>();
        List<Boolean> skip = new ArrayList<>();
        for (int i = 0; i < rec.formalReps().size(); i++) {
          if (i < base || rec.formalReps().get(i).isVoid() || rec.formals().get(i) == null) {
            tmps.add(null);
            skip.add(true);
            continue;
          }
          if (isSelfLocal(app.args().get(i - base), rec.formals().get(i))) {
            tmps.add(null);
            skip.add(true);
            continue;
          }
          skip.add(false);
          boolean staged = needsStagingTmp(app.args().get(i - base), storedEarlier);
          storedEarlier.add(rec.formals().get(i).slot());
          if (!staged) {
            tmps.add(null);
            continue;
          }
          Codegen.Local tmp =
              stagingTmp(rec.formals().get(i).slot(), rec.formalReps().get(i));
          loadArg(app.args().get(i - base));
          storeLocal(tmp);
          tmps.add(tmp);
        }
        // W24x: fuelQuantum already polls once per backedge on every lane.
        fuelQuantum();
        emitParallelWriteback(app.args(), rec.formals(), tmps, skip, base);
        m.cb.goto_(loopHead);
        terminal();
        return;
      }
      // W278-s2c: multi-lane sibling tails only against a multi-lane
      // caller (returnRaw then returns the carrier unchanged).
      if (isMultiLanes(t.resultLanes()) != rec.multiResult()) {
        deoptCall(app);
        return;
      }
      // W24x: fuelQuantum already polls once per backedge on every lane.
      fuelQuantum();
      depthCheck();
      m.cb.aload(0);
      m.cb.aload(1);
      loadCallArgs(t, app);
      m.cb.iload(rec.depth().slot());
      EmitterSupport.pushInt(m.cb, 1);
      m.cb.isub();
      m.cb.invokevirtual(ctx.thisClass(), t.method(),
          jvmDirectMt(t.callParams(), t.resultRep(), t.resultLanes()));
      returnRaw();
    }

    /**
     * W24: bound one speculation window and total speculation while polling
     * the prompt-async quantum gates. While the single-fiber unbounded
     * guard holds (the only state real single-capability, single-fiber
     * programs ever observe), the per-backedge cost is one static {@code
     * Info} guard plus local countdowns with zero Fiber heap traffic;
     * once the guard falls, the legacy per-fiber fuel RMW takes over
     * (multi-fiber / timer / async programs keep exact round-robin
     * quanta). Generated code routes the guard through {@code Info}
     * (Loader-allowlisted); it never names the switchpoint class. A
     * pending {@code throwTo}/yield is delivered at the next dispatcher
     * safe point once speculation ends (INV-RTS-002). A transient
     * slow-path refusal ({@code -1}: checking/async/limit gates) takes
     * the yield block with zero cooldown; total-step exhaustion and
     * genuine multi-fiber round-robin expiry ({@code -2}) arm the
     * anti-retry cooldown.
     */
    void fuelQuantum() {
      // W24x: fast lane while the single-fiber unbounded guard holds: the
      // per-backedge cost is one static guard plus a local countdown and
      // one async poll, with zero Fiber heap traffic. Every falsifying
      // transition (second spawn, timer attach, throwTo, shutdown)
      // invalidates the guard
      // BEFORE delivery, so the next backedge takes the heap lane and
      // observes the new state promptly (INV-RTS-002). The local quantum
      // bounds one speculation window at JVM_DIRECT_QUANTUM backedges;
      // the shared slow tail accumulates total steps and bounds divergence
      // at JVM_DIRECT_MAX_STEPS. pollFlags is checked exactly once per
      // backedge on every lane (callers no longer poll separately).
      // See Note [Compact $jvmDirect backedge guards]: one upfront poll
      // covers both the mid-quantum and the boundary successor (both
      // already polled), the window counts down in the int lane, and the
      // slow answer classifies on the operand stack via dup2 (w290-e01:
      // no steps spill/reload round-trip). The heap lane keeps the exact
      // legacy per-fiber fuel RMW
      // (multi-fiber round-robin quanta are bit-identical: quantumSlowPath
      // refills unconditionally, so it cannot replace the decrement).
      // W24c: every join below is targeted from live-or-dead branches of
      // this point, so all take the branch point's liveness.
      boolean branchLive = live;
      Label cont = m.cb.newLabel();
      Label slowCall = m.cb.newLabel();
      m.cb.invokestatic(CD_INFO, "isSingleFiberUnbounded", MT_INFO_Z);
      Label heapLane = m.cb.newLabel();
      m.cb.ifeq(heapLane);
      // Single fast poll: the mid-quantum successor falls through polled
      // and the boundary successor jumps to the slow tail polled.
      checkPoll();
      m.cb.iload(qFuel.slot());
      m.cb.iconst_1();
      m.cb.isub();
      m.cb.dup();
      m.cb.istore(qFuel.slot());
      m.cb.ifle(slowCall);
      m.cb.goto_(cont);
      terminal();
      bind("fuel-heap", heapLane, branchLive);
      m.cb.aload(1);
      m.cb.dup();
      m.cb.getfield(CD_FIBER, "fuel", CD_long);
      m.cb.lconst_1();
      m.cb.lsub();
      m.cb.putfield(CD_FIBER, "fuel", CD_long);
      checkPoll();
      m.cb.aload(1);
      m.cb.getfield(CD_FIBER, "fuel", CD_long);
      m.cb.lconst_0();
      m.cb.lcmp();
      m.cb.ifgt(cont);
      bind("fuel-slow", slowCall, branchLive);
      // W24b: cold replenish path outlined into one static probe (fuel
      // refill, quantum accumulation, total-step bound, and the
      // checking/async/limit gates). The sentinels are never valid
      // accumulated step counts: {@code -1} is a transient gate refusal
      // (yield block, zero cooldown); {@code -2} is total-step
      // exhaustion or genuine multi-fiber round-robin expiry (abort
      // block, cooldown armed). w290-e01: classify the answer on the
      // stack with dup2 instead of parking it in steps and reloading it
      // twice: the >= 0 edge carries one copy to the ok label (the only
      // edge that stores steps, keeping the accumulator for the next
      // quantum), the -1 edge consumes the last copy before the yield
      // jump, and every other negative falls into the abort jump with
      // an empty stack and no dead store (storing a sentinel that then
      // unwinds was unobservable, and the reloads were pure spills).
      m.cb.aload(1);
      m.cb.lload(steps.slot());
      m.cb.invokestatic(CD_JVM_DIRECT, "quantumSlowPath", MT_FIBER_J_J);
      m.cb.dup2();
      m.cb.lconst_0();
      m.cb.lcmp();
      Label ok = m.cb.newLabel();
      m.cb.ifge(ok);
      m.cb.ldc(-1L);
      m.cb.lcmp();
      Label slowYield = m.cb.newLabel();
      m.cb.ifeq(slowYield);
      abortRefd = true;
      abortEdgeLive |= branchLive;
      m.cb.goto_(abortLab);
      terminal();
      bind("fuel-yield", slowYield, branchLive);
      yieldRefd = true;
      yieldAbortEdgeLive |= branchLive;
      m.cb.goto_(yieldAbortLab);
      terminal();
      bind("fuel-ok", ok, branchLive);
      // The ok edge owns the surviving answer copy: keep the accumulator
      // for the next quantum (the only steps store on this path).
      m.cb.lstore(steps.slot());
      // A successful refill opens a fresh local quantum window.
      m.cb.ldc(JvmDirectSupport.JVM_DIRECT_QUANTUM);
      m.cb.istore(qFuel.slot());
      bind("fuel-cont", cont, branchLive);
    }

    /** W24: bail out to the shared abort block when a fiber flag is set. */
    void abortIfSet(String field) {
      refAbort();
      m.cb.aload(1);
      m.cb.getfield(CD_FIBER, field, CD_boolean);
      m.cb.ifne(abortLab);
    }

    /**
     * W24: bail out when the async/yield poll word is non-zero. A pending
     * {@code throwTo}/yield is normal scheduling, not failed speculation,
     * so the yield block (zero cooldown) takes it: the next bridge call
     * re-enters at once.
     */
    void checkPoll() {
      refYield();
      m.cb.aload(1);
      m.cb.getfield(CD_FIBER, "pollFlags", CD_int);
      m.cb.ifne(yieldAbortLab);
    }

    /**
     * W24: bail out when the depth countdown is exhausted (same
     * straight-line amortization discipline as {@code $pureRec}: the
     * first check on a spine proves {@code depth > 0} for every
     * dominated later call).
     */
    void depthCheck() {
      if (depthProven) {
        return;
      }
      refDepthAbort();
      m.cb.iload(rec.depth().slot());
      m.cb.ifle(depthAbortLab);
      depthProven = true;
    }

    /**
     * W24: after a non-tail recursive call, unwind at once if it bailed
     * out. The pending call result is popped first (word results take
     * two slots), so the unwind arrives with an empty stack.
     * See Note [Compact $jvmDirect backedge guards] (shared unwind): the
     * dummy return lives in one method-shared block (the callee already
     * set the flag and the cooldown decision), not inlined per site.
     */
    void flagPropagate(Rep callResult) {
      // W24c: `ok` is targeted from the branch above, so it takes the
      // branch point's liveness even though the unwind ends the spine.
      boolean branchLive = live;
      Label ok = m.cb.newLabel();
      m.cb.aload(1);
      m.cb.getfield(CD_FIBER, "jvmDirectAbort", CD_boolean);
      m.cb.ifeq(ok);
      if (callResult.isRef()) {
        m.cb.pop();
      } else {
        m.cb.pop2();
      }
      refUnwind(branchLive);
      m.cb.goto_(unwindLab);
      terminal();
      bind("flag-ok", ok, branchLive);
    }

    void con(String key, List<Arg> args) throws Codegen.Failure {
      if (ctx.isTupleCon(key)) {
        if (rec.multiResult()) {
          // W278-s2c: strict-product tail: pack the 2-3 word lanes into
          // the scalarized carrier instead of allocating a boxed Con
          // product. Arguments stage through temporaries in lane order
          // (evaluation order preserved), then one pure-<init> carrier
          // construction; no allocation charge (tuples own no heap
          // object on the eager path either).
          carrierCon(args);
          return;
        }
        // W24b: transparent wired unboxed tuple: no object exists, so
        // deliver the single non-void component directly (all-void
        // tuples erase to the dummy, mirroring the eager conApp rule).
        Arg single = null;
        for (Arg a : args) {
          if (argIsVoidE(a)) {
            continue;
          }
          if (single != null) {
            throw new Codegen.Failure("jvmDirect: multi-value tuple");
          }
          single = a;
        }
        if (single == null) {
          m.cb.lconst_0();
          return;
        }
        loadArg(single);
        return;
      }
      Integer shared = ctx.sharedNullaryIndex(key);
      if (shared != null) {
        // W24b: Goal 0024 static reuse: an admitted boxed nullary reuses
        // the linker's canonical constructor slot (no allocation, no
        // charge), exactly like the eager allocate fast path.
        if (!args.isEmpty()) {
          throw new Codegen.Failure("jvmDirect: shared con takes no args");
        }
        m.cb.aload(0);
        m.cb.getfield(ctx.thisClass(), "statics", Codegen.CD_OBJECT_ARR);
        EmitterSupport.pushInt(m.cb, shared);
        m.cb.aaload();
        return;
      }
      List<Rep> fields = ctx.conFields(key);
      if (fields == null || args.size() != fields.size()) {
        throw new Codegen.Failure("jvmDirect: bad constructor application");
      }
      List<Codegen.Local> words = new ArrayList<>();
      List<Codegen.Local> refs = new ArrayList<>();
      for (int i = 0; i < args.size(); i++) {
        if (fields.get(i).isRef()) {
          Codegen.Local t = tmp(fields.get(i));
          loadArg(args.get(i));
          storeLocal(t);
          refs.add(t);
        } else {
          Codegen.Local t = tmp(Rep.INT);
          loadArg(args.get(i));
          storeLocal(t);
          words.add(t);
        }
      }
      int ci = ctx.consIndex(key);
      int nw = words.size();
      int nr = refs.size();
      Con.Shape shape = Con.shape(nw, nr);
      ClassDesc cls = Codegen.shapeClass(shape);
      m.cb.new_(cls);
      m.cb.dup();
      m.cb.aload(0);
      m.cb.getfield(ctx.thisClass(), "cons", Codegen.CD_INFO_ARR);
      EmitterSupport.pushInt(m.cb, ci);
      m.cb.aaload();
      // B3: size the descriptor array directly; the descriptor is identical
      // to the old ArrayList shape with no growth rounds or copy.
      ClassDesc[] params = new ClassDesc[1 + words.size() + refs.size()];
      params[0] = Codegen.CD_INFO;
      int pi = 1;
      for (Codegen.Local w : words) {
        loadLocal(w);
        params[pi++] = CD_long;
      }
      for (Codegen.Local r : refs) {
        loadLocal(r);
        params[pi++] = CD_Object;
      }
      m.cb.invokespecial(cls, "<init>", MethodTypeDesc.of(CD_void, params));
      charge(fields);
    }

    /**
     * W278-s2c: build the scalarized multi-lane carrier for a tuple
     * application in a multi-lane worker (see {@link #con}). Non-void
     * arguments must number exactly the declared lanes; each stages
     * through a word temporary so argument evaluation order is kept.
     */
    void carrierCon(List<Arg> args) throws Codegen.Failure {
      List<Codegen.Local> lanes = new ArrayList<>();
      for (Arg a : args) {
        if (argIsVoidE(a)) {
          continue;
        }
        Codegen.Local t = tmp(Rep.INT);
        loadArg(a);
        storeLocal(t);
        lanes.add(t);
      }
      if (lanes.size() != rec.resultLanes().size()) {
        throw new Codegen.Failure("jvmDirect: multi tuple arity mismatch");
      }
      ClassDesc carrier = carrierClass(rec.resultLanes());
      if (carrier == null) {
        throw new Codegen.Failure("jvmDirect: no carrier for multi lanes");
      }
      m.cb.new_(carrier);
      m.cb.dup();
      for (Codegen.Local t : lanes) {
        loadLocal(t);
      }
      m.cb.invokespecial(carrier, "<init>", carrierCtorMt(rec.resultLanes()));
    }

    /**
     * W24: accumulate the constructor charge into {@code
     * f.jvmDirectCharge} ("charge only on commit"): the entry bridge
     * flushes the accumulator through {@code
     * AllocationCharge.chargeAfterSuccess} exactly once when the root
     * speculation commits, and discards it on abort (the eager
     * re-execution charges exactly). Aborts therefore never double-count,
     * and committed paths account exactly like the eager path.
     */
    void charge(List<Rep> fields) throws Codegen.Failure {
      long bytes = Codegen.constructorChargeBytes(fields);
      m.cb.aload(1);
      m.cb.dup();
      m.cb.getfield(CD_FIBER, "jvmDirectCharge", CD_long);
      EmitterSupport.pushLong(m.cb, bytes);
      m.cb.ladd();
      m.cb.putfield(CD_FIBER, "jvmDirectCharge", CD_long);
    }

    void primOp(OpE op) throws Codegen.Failure {
      // W29V/W29G: foreign ops evaluate through their dedicated emitters
      // (pure ThreadId# reads stay replay-safe; admitted unsafe-scalar C
      // downcalls execute inline with pre/post async gates).
      if (op.op() != null && "foreign".equals(op.op().k())) {
        // W257-01: Pixel legs route before the generic user-foreign
        // path (their labels never overlap the dedicated set, so order
        // is documentation, not disambiguation).
        if (isW257PixelConstOp(op)
            || isW262GetpidOp(op)
            || isW257PixelPredOp(op, this::foreignArgRep)
            || isW257FcntlReadOp(op, this::foreignArgRep)
            || isW257FcntlWriteOp(op, this::foreignArgRep)
            || isW257DeoptForeignOp(op)) {
          pixelValueForeign(op);
          return;
        }
        // W258-05: fd/errno value legs (dup/dup2/isatty/lseek64 into
        // PosixFdOps, get_errno into RtsErrorAndMonadOps) evaluate
        // through the dedicated fd emitter below; set_errno sequences
        // through the void multi-case path. Scan admitted exactly
        // these shapes, re-validated fail-closed at the site.
        if (isW258DupOp(op, this::foreignArgRep)
            || isW258Dup2Op(op, this::foreignArgRep)
            || isW258IsattyOp(op, this::foreignArgRep)
            || isW258Lseek64Op(op, this::foreignArgRep)
            || isW258GetErrnoOp(op)) {
          fdValueForeign(op);
          return;
        }
        // W259: pinned single-result alloc/event/fd legs (plus the
        // OFD-lock deopt edge) evaluate through the dedicated W259
        // emitter below; void legs sequence through the void
        // multi-case path. Scan admitted exactly these shapes,
        // re-validated fail-closed at the site.
        if (isW259ValueMultiOp(op, this::foreignArgRep)
            || isW259FcntlOfdLockOp(op, this::foreignArgRep)) {
          w259ValueForeign(op);
          return;
        }
        if (isThreadForeignOp(op)) {
          threadForeignOp(op);
        } else {
          userForeignOp(op);
        }
        return;
      }
      String name = op.op().name();
      if (ARRAY_READ_RESULT.containsKey(name)) {
        arrayOp(op);
        return;
      }
      if (STATE_OPS.containsKey(name)) {
        stateOp(op);
        return;
      }
      if (ADDR_PURE_OPS.containsKey(name)) {
        addrPureOp(op);
        return;
      }
      if (isMbaContentsOp(name)) {
        mbaContentsOp(op);
        return;
      }
      if ("reallyUnsafePtrEquality#".equals(name)) {
        ptrEqOp(op);
        return;
      }
      // W258-05: pointer-identity legs evaluate through the dedicated
      // ClosurePtrOps emitter below (Scan admitted exactly these
      // shapes, re-validated fail-closed at the site).
      if ("reallyUnsafePtrEqualityUpToTag#".equals(name)) {
        ptrEqUpToTagOp(op);
        return;
      }
      if ("aToWord#".equals(name)) {
        ptrWordOp(op);
        return;
      }
      if ("addrToWord#".equals(name)) {
        addrWordOp(op);
        return;
      }
      if ("wordToAddr#".equals(name)) {
        wordAddrOp(op);
        return;
      }
      if ("tagToEnum#".equals(name)) {
        tagToEnum(op);
        return;
      }
      if ("dataToTagSmall#".equals(name)) {
        loadArg(op.args().get(0));
        m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
        peekOrAbort();
        peekCon();
        m.cb.invokevirtual(Codegen.CD_CON, "tag", MT_CON_TAG);
        // W24b: Con.tag() answers int; the INT lane rides the JVM long.
        m.cb.i2l();
        return;
      }
      SDef def = SCALAR_OPS.get(name);
      if (def == null) {
        throw refuseBadPrimop(name);
      }
      switch (def.cat()) {
        case BINARY -> {
          // Wave 43 slice 26: scalar identity peephole, mirroring the
          // PureWorkerLowering fold. A site whose literal operand is the
          // operation's identity forwards the surviving operand alone.
          // The helper names exactly the primops the switch below emits
          // (note: no or64# here, matching the switch), so unlisted
          // names still refuse via the default arm and DIV sites are
          // untouched (exact division-by-zero checks preserved).
          Arg survivor = binaryIdentitySurvivor(name, op.args());
          if (survivor != null) {
            loadArg(survivor);
          } else {
            loadArg(op.args().get(0));
            loadArg(op.args().get(1));
            switch (name) {
              // W24b: 64-bit lanes ride the JVM long, so their arithmetic
              // is bitwise-identical to the 32-bit entries.
              // W28E: total modular Word#/Int64#/Word64# arithmetic likewise.
              case "+#", "plusInt64#", "plusWord#", "plusWord64#" -> m.cb.ladd();
              case "-#", "subInt64#", "minusWord#", "subWord64#" -> m.cb.lsub();
              case "*#", "timesInt64#", "timesWord#", "timesWord64#" -> m.cb.lmul();
              case "andI#", "and#", "and64#" -> m.cb.land();
              case "orI#", "or#" -> m.cb.lor();
              case "xorI#", "xor#", "xor64#" -> m.cb.lxor();
              default -> throw refuseBadPrimop(name);
            }
          }
        }
        case SHIFT -> {
          // Wave 43 slice 26: a shift by the literal count 0 is the
          // identity on every lane (JVM masks the distance, 0 & 63 == 0).
          // Only admitted shift names fold (the set below); anything else
          // keeps the reference path including the default refusal.
          if (isAdmittedShiftByZero(name, op.args())) {
            loadArg(op.args().get(0));
          } else {
            loadArg(op.args().get(0));
            loadArg(op.args().get(1));
            m.cb.l2i();
            switch (name) {
              case "uncheckedIShiftL#", "uncheckedShiftL#" -> m.cb.lshl();
              case "uncheckedIShiftRA#" -> m.cb.lshr();
              case "uncheckedIShiftRL#", "uncheckedShiftRL#" -> m.cb.lushr();
              default -> throw refuseBadPrimop(name);
            }
          }
        }
        case CONV -> {
          // Conversions between word lanes are bitwise identities, except
          // into sub-word lanes which re-establish the canonical mask/sign
          // extension exactly like the eager narrowValue paths.
          loadArg(op.args().get(0));
          switch (name) {
            case "wordToWord8#" -> {
              m.cb.ldc(0xffL);
              m.cb.land();
            }
            // W29V: remaining sub-word conversions (narrow edge lanes).
            case "int8ToInt#" -> {
              m.cb.l2i();
              m.cb.i2b();
              m.cb.i2l();
            }
            case "intToInt8#" -> {
              m.cb.l2i();
              m.cb.i2b();
              m.cb.i2l();
            }
            case "int16ToInt#" -> {
              m.cb.l2i();
              m.cb.i2s();
              m.cb.i2l();
            }
            case "intToInt16#" -> {
              m.cb.l2i();
              m.cb.i2s();
              m.cb.i2l();
            }
            case "word16ToWord#", "wordToWord16#" -> {
              m.cb.ldc(0xffffL);
              m.cb.land();
            }
            case "wordToWord32#", "word32ToWord#" -> {
              m.cb.ldc(0xffff_ffffL);
              m.cb.land();
            }
            case "intToInt32#", "int32ToInt#" -> {
              m.cb.l2i();
              m.cb.i2l();
            }
            default -> {
            }
          }
        }
        case NEGNOT -> {
          loadArg(op.args().get(0));
          if (name.equals("notI#") || name.equals("not#")) {
            m.cb.ldc(-1L);
            m.cb.lxor();
          } else if (name.equals("negateInt#")) {
            m.cb.lneg();
          } else {
            throw refuseBadPrimop(name);
          }
        }
        case DIV ->
          divOp(op);
        case CMP -> {
          loadArg(op.args().get(0));
          loadArg(op.args().get(1));
          m.cb.lcmp();
          cmpBranch(name);
        }
        case UCMP -> {
          // W28E: Long.compareUnsigned returns int exactly like lcmp, so
          // cmpBranch applies unchanged; matches EmitterSupport
          // unsignedCompare bit-for-bit.
          loadArg(op.args().get(0));
          loadArg(op.args().get(1));
          m.cb.invokestatic(CD_JLONG, "compareUnsigned", EmitterSupport.JJ_I);
          cmpBranch(name);
        }
        case BITOP ->
          bitOp(op, def);
      }
    }

    /**
     * W24: guarded division. The divisor is materialized once, compared
     * against zero, and a zero divisor bails out to the shared abort
     * block (the entry bridge then runs the normal explicit-stack path,
     * so the standard RTS division-by-zero path executes with exact
     * Haskell frames). Signed lanes use raw {@code ldiv}/{@code lrem}
     * exactly like the eager emitters.
     *
     * <p>w296-e01 (parity with $pureRec): unsigned lanes take the
     * signed fast path when both canonical operands are non-negative
     * (signed == unsigned there, so {@code ldiv}/{@code lrem} is
     * exact); a top-bit-set operand takes the slow label with the
     * unsigned library call unchanged. The zero-divisor bail fires
     * before either path, so div0 semantics are untouched.
     */
    void divOp(OpE op) throws Codegen.Failure {
      String name = op.op().name();
      boolean unsigned = DIV_UNSIGNED.contains(name);
      if (!unsigned && !name.equals("quotInt#") && !name.equals("remInt#")) {
        throw refuseBadDivision(name);
      }
      Codegen.Local divisor = m.alloc(false);
      loadArg(op.args().get(1));
      storeLocal(divisor);
      loadLocal(divisor);
      m.cb.lconst_0();
      m.cb.lcmp();
      refAbort();
      m.cb.ifeq(abortLab);
      if (!unsigned) {
        loadArg(op.args().get(0));
        loadLocal(divisor);
        switch (name) {
          case "quotInt#" -> m.cb.ldiv();
          case "remInt#" -> m.cb.lrem();
          default -> throw refuseBadDivision(name);
        }
        return;
      }
      Codegen.Local dividend = m.alloc(false);
      loadArg(op.args().get(0));
      storeLocal(dividend);
      Label slow = m.cb.newLabel();
      Label done = m.cb.newLabel();
      loadLocal(divisor);
      m.cb.lconst_0();
      m.cb.lcmp();
      m.cb.iflt(slow);
      loadLocal(dividend);
      m.cb.lconst_0();
      m.cb.lcmp();
      m.cb.iflt(slow);
      loadLocal(dividend);
      loadLocal(divisor);
      switch (name) {
        case "quotWord#" -> m.cb.ldiv();
        case "remWord#" -> m.cb.lrem();
        default -> throw refuseBadDivision(name);
      }
      m.cb.goto_(done);
      m.cb.labelBinding(slow);
      loadLocal(dividend);
      loadLocal(divisor);
      switch (name) {
        case "quotWord#" ->
          m.cb.invokestatic(CD_JLONG, "divideUnsigned", EmitterSupport.JJ_J);
        case "remWord#" ->
          m.cb.invokestatic(CD_JLONG, "remainderUnsigned", EmitterSupport.JJ_J);
        default -> throw refuseBadDivision(name);
      }
      m.cb.labelBinding(done);
    }

    /**
     * W24: read-only array primops. The array argument is peeked with
     * {@code Thunk.unwrapWhnf} (an unevaluated array bails out); the
     * payload then reads through the exact RTS entry points the eager
     * emitters use ({@code ByteArrayOps.index*} bit-for-bit, {@code
     * HsArray.read} on the frozen plain-load path), so committed results
     * are identical and bounds behavior matches the eager path exactly.
     */
    void arrayOp(OpE op) throws Codegen.Failure {
      String name = op.op().name();
      if (name.startsWith("sizeof")) {
        loadArrayArg(op.args().get(0));
        switch (name) {
          case "sizeofByteArray#" -> {
            m.cb.checkcast(CD_BA);
            m.cb.invokestatic(CD_BA_OPS, "sizeof", MT_BA_J);
          }
          case "sizeofArray#", "sizeofSmallArray#" -> {
            m.cb.checkcast(CD_HS_ARRAY);
            m.cb.invokevirtual(CD_HS_ARRAY, "length", MT_HS_LENGTH);
            m.cb.i2l();
          }
          default -> throw refuseBadPrimop(name);
        }
        return;
      }
      if (name.equals("indexArray#") || name.equals("indexSmallArray#")) {
        loadArrayArg(op.args().get(0));
        m.cb.checkcast(CD_HS_ARRAY);
        loadArg(op.args().get(1));
        m.cb.invokestatic(CD_MATH, "toIntExact", EmitterSupport.MT_TO_INT_EXACT);
        m.cb.invokevirtual(CD_HS_ARRAY, "read", MT_HS_READ);
        return;
      }
      loadArrayArg(op.args().get(0));
      m.cb.checkcast(CD_BA);
      loadArg(op.args().get(1));
      String target = switch (name) {
        case "indexIntArray#" -> "indexInt";
        case "indexWordArray#" -> "indexWord";
        case "indexInt8Array#" -> "indexInt8";
        case "indexWord8Array#" -> "indexWord8";
        case "indexInt16Array#" -> "indexInt16";
        case "indexWord16Array#" -> "indexWord16";
        case "indexInt32Array#" -> "indexInt32";
        case "indexWord32Array#" -> "indexWord32";
        case "indexInt64Array#" -> "indexInt64";
        case "indexWord64Array#" -> "indexWord64";
        default -> throw refuseBadPrimop(name);
      };
      m.cb.invokestatic(CD_BA_OPS, target, MT_BAJ_J);
    }

    /**
     * W28G: pure {@code Addr#} primop emission. Reference operands ride
     * {@code Object} locals; every effect and refusal lives inside the
     * same RTS entry point the eager families call, so committed
     * behavior is identical (pure/static refusals, cross-profile minus,
     * FFM span faults all raise in the helper, never in the worker).
     */
    void addrPureOp(OpE op) throws Codegen.Failure {
      String name = op.op().name();
      switch (name) {
        case "plusAddr#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "plus", MT_ADDR_PLUS);
        }
        case "minusAddr#" -> {
          // Stash the first peeked Addr in a local so the second peekOrAbort()
          // runs on an empty operand stack (matching thunkAbortLab's stack map).
          loadAddrArg(op.args().get(0));
          Codegen.Local a0 = tmp(Rep.ADDR);
          storeLocal(a0);
          loadAddrArg(op.args().get(1));
          Codegen.Local a1 = tmp(Rep.ADDR);
          storeLocal(a1);
          loadLocal(a0);
          loadLocal(a1);
          m.cb.invokestatic(CD_ADDR, "minusCarrier", MT_ADDR_MINUS_CARRIER);
        }
        case "eqAddr#" -> {
          loadAddrArg(op.args().get(0));
          Codegen.Local a0 = tmp(Rep.ADDR);
          storeLocal(a0);
          loadAddrArg(op.args().get(1));
          Codegen.Local a1 = tmp(Rep.ADDR);
          storeLocal(a1);
          loadLocal(a0);
          loadLocal(a1);
          m.cb.invokestatic(CD_ADDR, "eqCarrier", MT_ADDR_CARRIER_CMP);
          // A boolean 0/1 widens into the INT lane exactly like the
          // eager compare-bit (see EqAddrFamily).
          m.cb.i2l();
        }
        case "indexWord8OffAddr#", "indexWord8OffAddrAsChar#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt8Off", MT_ADDR_READ_INT8);
          m.cb.sipush(0xFF);
          m.cb.iand();
          m.cb.i2l();
        }
        case "indexInt8OffAddr#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt8Off", MT_ADDR_READ_INT8);
          m.cb.i2l();
        }
        case "indexCharOffAddr#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readCharOff", MT_ADDR_READ_CHAR);
          m.cb.i2l();
        }
        // W34X: pure multi-byte Word8As indexing. Each arm issues the
        // same load as its eager OffAddr16/OffAddr32Byte/OffAddr64 index
        // sibling (same helper, same canonicalization: sign-extended
        // Int16/Int32 via the helper/l2i-i2l, zero-extended Word16 via
        // 0xffff and Word32 via 0xFFFFFFFF, full 64-bit passthrough).
        case "indexWord8OffAddrAsInt16#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt16OffAt", MT_ADDR_READ_OFF_AT);
        }
        case "indexWord8OffAddrAsWord16#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt16OffAt", MT_ADDR_READ_OFF_AT);
          m.cb.ldc(0xffffL);
          m.cb.land();
        }
        case "indexWord8OffAddrAsInt32#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt32OffAt", MT_ADDR_READ_OFF_AT);
          m.cb.l2i();
          m.cb.i2l();
        }
        case "indexWord8OffAddrAsWord32#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt32OffAt", MT_ADDR_READ_OFF_AT);
          m.cb.ldc(0xFFFF_FFFFL);
          m.cb.land();
        }
        case "indexWord8OffAddrAsInt64#", "indexWord8OffAddrAsWord64#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt64OffAt", MT_ADDR_READ_OFF_AT);
        }
        default -> throw refuseDetail("bad addr primop", name);
      }
    }

    /**
     * W28G: {@code mutableByteArrayContents#} emission. The RTS helper
     * owns pinned/mutable validation exactly like the eager
     * {@code MutableByteArrayContentsFamily}, so behavior (including
     * refusal) is identical.
     */
    void mbaContentsOp(OpE op) throws Codegen.Failure {
      loadArrayArg(op.args().get(0));
      m.cb.invokestatic(CD_BA_OPS, "mutableByteArrayContents", MT_BA_ADDR);
    }

    /**
     * W28E: {@code reallyUnsafePtrEquality#} emission. Both operands ride
     * {@code Object} locals and load raw (no WHNF peek, no unwrap: STG
     * tests raw closure identity, so thunks compare by reference and are
     * never entered). {@code if_acmpeq} pushes {@code 1L} for identical
     * references and {@code 0L} otherwise, joining exactly like the
     * {@code CMP} {@code cmpBranch} (edge-liveness bound the same way).
     */
    void ptrEqOp(OpE op) throws Codegen.Failure {
      loadArg(op.args().get(0));
      loadArg(op.args().get(1));
      // W24c: both joins are targeted from the branch below, so they take
      // the branch point's liveness (exactly like cmpBranch).
      boolean branchLive = live;
      Label isTrue = m.cb.newLabel();
      Label end = m.cb.newLabel();
      m.cb.if_acmpeq(isTrue);
      m.cb.lconst_0();
      m.cb.goto_(end);
      terminal();
      bind("ptrEq-true", isTrue, branchLive);
      m.cb.lconst_1();
      bind("ptrEq-end", end, branchLive);
    }

    /**
     * W258-05: {@code reallyUnsafePtrEqualityUpToTag#} emission.
     * Routes through {@link ClosurePtrOps#reallyUnsafePtrEqualityUpToTag}
     * (the same reference-identity verdict {@link #ptrEqOp} inlines:
     * the JVM has no GC tag bits, so masking is the identity). Both
     * operands ride {@code Object} locals and load raw (never entered,
     * never forced); the int answer widens to the long lane. Scan
     * proved two reference args and one {@code INT} result; the guards
     * below stay as backstops.
     */
    void ptrEqUpToTagOp(OpE op) throws Codegen.Failure {
      if (op.args() == null || op.args().size() != 2
          || op.resultReps() == null || op.resultReps().size() != 1) {
        throw refuseDetail("bad ptr equality", "reallyUnsafePtrEqualityUpToTag#");
      }
      loadArg(op.args().get(0));
      loadArg(op.args().get(1));
      m.cb.invokestatic(
          CD_CLOSUREPTR, "reallyUnsafePtrEqualityUpToTag", MT_PTR_EQ_UPTOTAG);
      m.cb.i2l();
    }

    /**
     * W258-05: {@code aToWord#} emission. Routes through {@link
     * ClosurePtrOps#aToWord} (deterministic process-stable identity
     * word, never {@code 0}; the input is never entered). The gate
     * proved one reference arg and one {@code WORD} result, so the
     * long answer rides the lane directly. A non-closure carrier
     * throws the RTS {@code REFUSED} loudly (fail-closed).
     */
    void ptrWordOp(OpE op) throws Codegen.Failure {
      if (op.args() == null || op.args().size() != 1
          || op.resultReps() == null || op.resultReps().size() != 1) {
        throw refuseDetail("bad ptr word", "aToWord#");
      }
      loadArg(op.args().get(0));
      m.cb.invokestatic(CD_CLOSUREPTR, "aToWord", MT_PTR_WORD);
    }

    /**
     * W258-05: {@code addrToWord#} emission. The operand rides an
     * {@code Object} local holding an {@code Addr}; the checkcast
     * refuses a non-Addr carrier loudly at the site, then {@link
     * ClosurePtrOps#addrToWord} answers the machine word (PURE token,
     * live NATIVE address) or throws its {@code REFUSED} on
     * wordless profiles (MANAGED identity, STATIC literal, closed
     * native) instead of fabricating native bits. The gate proved one
     * {@code ADDR} arg and one {@code WORD} result.
     */
    void addrWordOp(OpE op) throws Codegen.Failure {
      if (op.args() == null || op.args().size() != 1
          || op.resultReps() == null || op.resultReps().size() != 1) {
        throw refuseDetail("bad addr word", "addrToWord#");
      }
      loadArg(op.args().get(0));
      m.cb.checkcast(CD_ADDR);
      m.cb.invokestatic(CD_CLOSUREPTR, "addrToWord", MT_PTR_ADDR_WORD);
    }

    /**
     * W258-05: {@code wordToAddr#} emission. Routes through {@link
     * ClosurePtrOps#wordToAddr}: every word mints a PURE token address
     * (never native, never managed), so the leg is total and never
     * faults. The gate proved one word arg and one {@code ADDR}
     * result; the address rides an {@code Object} local downstream.
     */
    void wordAddrOp(OpE op) throws Codegen.Failure {
      if (op.args() == null || op.args().size() != 1
          || op.resultReps() == null || op.resultReps().size() != 1) {
        throw refuseDetail("bad word addr", "wordToAddr#");
      }
      loadArg(op.args().get(0));
      m.cb.invokestatic(CD_CLOSUREPTR, "wordToAddr", MT_PTR_WORD_ADDR);
    }

    /**
     * W24: evaluate an array-typed argument to the stack and normalize it
     * through the WHNF peek: a {@code null} peek (unevaluated thunk)
     * bails out to the eager machine, which forces the array first.
     */
    void loadArrayArg(Arg a) throws Codegen.Failure {
      loadArg(a);
      m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
      peekOrAbort();
    }

    /**
     * W28G: evaluate an {@code Addr#}-typed argument. The {@code Addr}
     * object itself is never a thunk, so the shared peek is a no-op that
     * aborts only on a missing local (exactly like the array path).
     */
    void loadAddrArg(Arg a) throws Codegen.Failure {
      loadArrayArg(a);
    }

    /**
     * W29G: evaluate a {@code ThreadId#}-typed argument. The carrier object
     * itself is a plain reference; the shared WHNF peek aborts (to the
     * thunk-peek block, with no cooldown) on an unevaluated thunk, exactly
     * like the array path.
     */
    void loadThreadArg(Arg a) throws Codegen.Failure {
      loadArg(a);
      m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
      peekOrAbort();
    }

    /**
     * W28G: {@code touch#} multi-case emission. Loads the kept-alive
     * reference and runs the RTS reachability fence (which never runs
     * user code and never throws); no value is delivered and no local
     * is bound.
     */
    void touchMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: touch# needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !isStateCon(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad touch# alternative");
      }
      if (a.binders() == null || !a.binders().isEmpty()) {
        throw new Codegen.Failure("jvmDirect: bad touch# binders");
      }
      loadArg(op.args().get(0));
      m.cb.invokestatic(CD_THUNK, "touch", MT_TOUCH);
      if (tail) {
        tail(a.rhs());
      } else {
        value(a.rhs());
      }
    }

    /**
     * W29G: sequence a pure RTS {@code ThreadId#} foreign op through its
     * {@code multi} case over {@code MkSolo#}. Both reference arguments are
     * peeked into local temporaries before either is pushed for the call,
     * so a second-peek bailout to {@code thunkAbortLab} always runs on an
     * empty operand stack. Narrow result lanes are masked to canonical
     * form exactly like the eager narrow paths. The arm then runs
     * straight-line with no dispatch.
     */
    void threadMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: thread foreign needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"MkSolo#".equals(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad thread foreign alternative");
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        throw new Codegen.Failure("jvmDirect: bad thread foreign results");
      }
      Rep res = op.resultReps().get(0);
      if (a.binders() == null || a.binders().size() != 1) {
        throw new Codegen.Failure("jvmDirect: bad thread foreign binders");
      }
      threadForeignOp(op);
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      // W29V: the arm/case result lanes ride laneEnv for later downcalls.
      List<String> laneAdded = new ArrayList<>();
      List<Rep> lanePrevs = new ArrayList<>();
      Codegen.Local resultTmp = tmp(res);
      storeLocal(resultTmp);
      added.add(a.binders().get(0).id().key());
      prevs.add(env.put(a.binders().get(0).id().key(), resultTmp));
      putLane(a.binders().get(0).id().key(), res, laneAdded, lanePrevs);
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid() && c.binder().reps().get(0).equals(res)) {
        Codegen.Local t = tmp(res);
        loadLocal(resultTmp);
        storeLocal(t);
        added.add(c.binder().id().key());
        prevs.add(env.put(c.binder().id().key(), t));
        putLane(c.binder().id().key(), res, laneAdded, lanePrevs);
      }
      try {
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        restoreLanes(laneAdded, lanePrevs);
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
      }
    }

    /**
     * W29G: call a pure RTS {@code ThreadId#} foreign helper. Reference
     * operands ride {@code Object} locals; every refusal lives in the
     * helper exactly like the eager fast path ({@code Codegen} routes the
     * same labels to the same helpers), so committed behavior is
     * identical. Narrow lanes are masked to canonical form.
     */
    void threadForeignOp(OpE op) throws Codegen.Failure {
      String name = op.op().name();
      boolean two = !"rts_getThreadId".equals(name);
      int refs = two ? 2 : 1;
      if (op.args() == null || (op.args().size() != refs && op.args().size() != refs + 1)) {
        throw refuseDetail("thread foreign arity mismatch for", name);
      }
      // Peek both references into temporaries first: every peekOrAbort
      // runs on an empty operand stack, so a second-peek bailout to
      // thunkAbortLab never carries a stale value (the StackMapTable
      // invariant for the shared abort block).
      Codegen.Local t0 = tmp(Rep.UNLIFTED);
      loadThreadArg(op.args().get(0));
      storeLocal(t0);
      Codegen.Local t1 = null;
      if (two) {
        t1 = tmp(Rep.UNLIFTED);
        loadThreadArg(op.args().get(1));
        storeLocal(t1);
      }
      loadLocal(t0);
      if (two) {
        loadLocal(t1);
      }
      switch (name) {
        case "eq_thread" -> m.cb.invokestatic(CD_MALLOCOPS, "eqThreadFast", MT_THREAD_OO_J);
        case "cmp_thread" -> m.cb.invokestatic(CD_MALLOCOPS, "cmpThreadFast", MT_THREAD_OO_J);
        case "rts_getThreadId" ->
          m.cb.invokestatic(CD_MALLOCOPS, "rtsGetThreadIdFast", MT_THREAD_O_J);
        default -> throw refuseDetail("bad thread foreign", name);
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        throw new Codegen.Failure("jvmDirect: bad thread foreign results");
      }
      Rep.Kind k = op.resultReps().get(0).kind();
      switch (k) {
        case WORD8 -> {
          m.cb.ldc(0xFFL);
          m.cb.land();
        }
        case INT32 -> {
          m.cb.l2i();
          m.cb.i2l();
        }
        case WORD32 -> {
          m.cb.ldc(0xFFFF_FFFFL);
          m.cb.land();
        }
        default -> {
        }
      }
    }

    /**
     * W29V: execute an admitted unsafe-scalar C downcall inline through
     * the same {@code invokedynamic FfiDowncallBootstrap} site the eager
     * {@code emitUserForeign} indy path links (same label, same
     * {@code (long, ...)->long} shape, same cached {@code DowncallPlan}),
     * so committed answers are identical. A pending async
     * exception/exit ({@code checkPostCall(f) != 0}) yields to the eager
     * machine BEFORE the C function executes; the post-call gate mirrors
     * the eager check. Narrow result lanes are masked to canonical form
     * exactly like the thread-foreign paths (identity on the canonical
     * values the adapters produce). Leaves the answer on the stack, or
     * nothing for a {@code void} downcall.
     */
    void userForeignCall(OpE op) throws Codegen.Failure {
      String label = op.op() == null ? null : op.op().name();
      if (label == null || label.isEmpty() || !isDirectUserUnsafeForeignOp(op)) {
        throw new Codegen.Failure("jvmDirect: bad user foreign op");
      }
      if (op.args() == null || op.args().size() < 1 || op.args().size() > 7) {
        throw refuseDetail("bad user foreign arity", label);
      }
      int n = op.args().size() - 1;
      List<String> laneNames = new ArrayList<>(n);
      for (int i = 0; i < n; i++) {
        Rep r = foreignArgRep(op.args().get(i));
        if (r == null || r.isVoid() || r.isRef()
            || !Codegen.isIndyWordRep(Admission.userFfiRepName(r))) {
          throw refuseDetail("bad user foreign lane", label);
        }
        laneNames.add(Admission.userFfiRepName(r));
      }
      boolean hasResult = op.resultReps() != null && !op.resultReps().isEmpty();
      Rep res = null;
      String resName = "void";
      if (hasResult) {
        if (op.resultReps().size() != 1) {
          throw refuseDetail("bad user foreign results", label);
        }
        res = op.resultReps().get(0);
        if (res == null || res.isVoid() || res.isRef()
            || !Codegen.isIndyWordRep(Admission.userFfiRepName(res))) {
          throw refuseDetail("bad user foreign results", label);
        }
        resName = Admission.userFfiRepName(res);
      }
      StringBuilder sig = new StringBuilder();
      for (int i = 0; i < n; i++) {
        if (i > 0) {
          sig.append(',');
        }
        sig.append(laneNames.get(i));
      }
      sig.append("->").append(resName);
      // Pre-call gate: a pending async exception or scheduler exit takes
      // the zero-cooldown yield block, so the C function never executes
      // under a doomed speculation; the eager machine delivers it.
      // W34AD-P2: elided for statically known pure leaves (the same
      // condition as the post-call elision below): an O(1) pure leaf
      // performs no safepoint transition, never blocks, never upcalls,
      // and never touches errno, so executing it under a pending raise is
      // unobservable and delivery defers boundedly to the next poll.
      // With both gates elided no edge reaches the abort block, so the
      // yield is not referenced either (binding the block edgeless would
      // emit a dead block the Loader refuses). Every other label keeps
      // the eager-identical pre-call gate.
      boolean pureLeaf = isKnownPureLeafLabel(label);
      // W29AL: entryGates emits one unconditional checkPostCall(f) ahead of
      // the loop (satisfying w29v-precall-before-c and delivering any
      // pre-existing raise before C ever executes), so both in-loop pre-call
      // and post-call gates can be guarded by the link-time ConstantCallSite
      // bootstrapIsVerifiedLeaf: C2 constant-folds both in-loop gates away
      // for verified machine-code leaves while keeping both eager-identical
      // per-iteration gates for unverified labels.
      if (!pureLeaf) {
        refYield();
        Label skipPre = m.cb.newLabel();
        m.cb.invokedynamic(DynamicCallSiteDesc.of(
            Codegen.bsmIsVerifiedLeaf(), label, MethodTypeDesc.of(CD_boolean), sig.toString()));
        m.cb.ifne(skipPre);
        m.cb.aload(1);
        m.cb.invokestatic(CD_MALLOCOPS, "checkPostCall", MT_FIBER_I);
        m.cb.ifne(yieldAbortLab);
        m.cb.labelBinding(skipPre);
      }
      for (int i = 0; i < n; i++) {
        loadArg(op.args().get(i));
      }
      ClassDesc[] indyParams = new ClassDesc[n];
      java.util.Arrays.fill(indyParams, CD_long);
      MethodTypeDesc indyMt = MethodTypeDesc.of(CD_long, indyParams);
      m.cb.invokedynamic(java.lang.constant.DynamicCallSiteDesc.of(
          Codegen.bsmForFfiArity(n), label, indyMt, sig.toString()));
      Codegen.Local out = tmp(Rep.INT);
      m.cb.lstore(out.slot());
      // Post-call gate mirrors the eager check: a nonzero status yields
      // so the eager machine delivers the pending exception or exit at
      // this exact downcall point. W29W: elided for statically known
      // pure leaves (isKnownPureLeafLabel, mirroring MallocOps critical
      // leaves without touching MallocOps): the worker entry gates
      // established status == 0, and a pure O(1) leaf performs no
      // safepoint transition, never blocks, never upcalls, and never
      // touches errno, so no new status can arise inside it; delivery of
      // a concurrently-raised async defers (boundedly, by the leaf's
      // straight-line bound plus one loop trip) to the next poll. Every
      // other label keeps the eager-identical post-call gate.
      // W29AL: link-time verified-leaf guard on the post-call gate (the
      // sole elision site: the pre-call gate above stays unconditional so
      // w29v-precall-before-c keeps holding). The bootstrapIsVerifiedLeaf
      // site links ONCE per worker into a ConstantCallSite over
      // MethodHandles.constant(boolean) — no ConcurrentHashMap probe, no
      // extra locals — so C2 folds the constant and eliminates this
      // post-call gate for verified leaves; unverified labels keep the
      // exact gate.
      if (!pureLeaf) {
        Label skipPost = m.cb.newLabel();
        m.cb.invokedynamic(DynamicCallSiteDesc.of(
            Codegen.bsmIsVerifiedLeaf(), label, MethodTypeDesc.of(CD_boolean), sig.toString()));
        m.cb.ifne(skipPost);
        m.cb.aload(1);
        m.cb.invokestatic(CD_MALLOCOPS, "checkPostCall", MT_FIBER_I);
        m.cb.ifne(yieldAbortLab);
        m.cb.labelBinding(skipPost);
      }
      if (!hasResult) {
        return;
      }
      loadLocal(out);
      canonicalizeForeignResult(res);
    }

    /**
     * W257-01: abort before a Pixel deopt site (the eager machine
     * executes the effect or raise exactly once). Mirrors {@link
     * #deoptCall} for foreign ops: no argument is evaluated, so the
     * abort carries an empty operand stack like every other {@code
     * abortLab} predecessor.
     */
    void pixelDeopt() {
      refAbort();
      m.cb.goto_(abortLab);
      terminal();
      throw new DeadCode();
    }

    /**
     * W257-01: evaluate an admitted Pixel value leg inline, leaving
     * the canonical answer on the stack. Nullary consts read the
     * matching {@code PosixOpenFlags} static field; stat-mode
     * predicates narrow the long-lane mode and call the matching
     * helper; fcntl shapes call the synchronous {@code PosixFdOps}
     * legs; deopt labels abort before the site. INT32 results ride
     * the long lane ({@code i2l} convention). Scan admitted exactly
     * these shapes; every guard below stays as a backstop.
     */
    void pixelValueForeign(OpE op) throws Codegen.Failure {
      String label = op.op() == null ? null : op.op().name();
      if (label == null) {
        throw refuseDetail("bad pixel foreign", "<null>");
      }
      String field = w257PixelConstField(label);
      if (field != null) {
        if (!isW257PixelConstOp(op)) {
          throw refuseDetail("bad pixel const", label);
        }
        m.cb.getstatic(CD_PIXEL_POSIX, field, CD_int);
        m.cb.i2l();
        return;
      }
      if (Admission.GETPID_LABEL.equals(label)) {
        if (!isW262GetpidOp(op)) {
          throw refuseDetail("bad pixel getpid", label);
        }
        m.cb.invokestatic(CD_PIXEL_PID, "getpid", MT_PIXEL_GETPID);
        m.cb.i2l();
        return;
      }
      String pred = w257PixelPredMethod(label);
      if (pred != null) {
        if (!isW257PixelPredOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad pixel predicate", label);
        }
        loadArg(op.args().get(0));
        m.cb.l2i();
        m.cb.invokestatic(CD_PIXEL_POSIX, pred, MT_PIXEL_PRED);
        m.cb.i2l();
        return;
      }
      if ("c_fcntl".equals(label)) {
        if (isW257FcntlReadOp(op, this::foreignArgRep)) {
          loadArg(op.args().get(0));
          loadArg(op.args().get(1));
          m.cb.invokestatic(CD_PIXEL_FDOPS, "fcntlRead", MT_PIXEL_FCNTL_READ);
          m.cb.i2l();
          return;
        }
        if (isW257FcntlWriteOp(op, this::foreignArgRep)) {
          loadArg(op.args().get(0));
          loadArg(op.args().get(1));
          loadArg(op.args().get(2));
          m.cb.invokestatic(CD_PIXEL_FDOPS, "fcntlWrite", MT_PIXEL_FCNTL_WRITE);
          m.cb.i2l();
          return;
        }
        throw refuseDetail("bad pixel fcntl", label);
      }
      if (isW257DeoptForeignOp(op)) {
        pixelDeopt();
        return;
      }
      throw refuseDetail("bad pixel foreign", label);
    }

    /**
     * W258-05: evaluate an admitted fd/errno value leg inline, leaving
     * the canonical answer on the stack. {@code dup}/{@code dup2} run
     * the {@code PosixFdOps} alias legs (fd-table commit under the
     * owned lifecycle lock, errno on {@code -1}); {@code isatty} runs
     * the direct libc probe over every fd ({@code 1} preserves errno,
     * {@code 0} publishes the kernel errno); {@code lseek64} rides the
     * 64-bit {@code lseek} handle (the offset answers the long lane
     * directly); {@code __hscore_get_errno} reads the fiber/host errno
     * cell. INT32 results ride the long lane ({@code i2l} convention).
     * Scan admitted exactly these shapes; every guard below stays as a
     * backstop, so anything else fails loudly instead of mislinking.
     */
    void fdValueForeign(OpE op) throws Codegen.Failure {
      String label = op.op() == null ? null : op.op().name();
      if (label == null) {
        throw refuseDetail("bad pixel fd foreign", "<null>");
      }
      if ("dup".equals(label)) {
        if (!isW258DupOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad pixel dup", label);
        }
        loadArg(op.args().get(0));
        m.cb.invokestatic(CD_PIXEL_FDOPS, "dup", MT_PIXEL_FD_1);
        m.cb.i2l();
        return;
      }
      if ("dup2".equals(label)) {
        if (!isW258Dup2Op(op, this::foreignArgRep)) {
          throw refuseDetail("bad pixel dup2", label);
        }
        loadArg(op.args().get(0));
        loadArg(op.args().get(1));
        m.cb.invokestatic(CD_PIXEL_FDOPS, "dup2", MT_PIXEL_FD_2);
        m.cb.i2l();
        return;
      }
      if ("isatty".equals(label)) {
        if (!isW258IsattyOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad pixel isatty", label);
        }
        loadArg(op.args().get(0));
        m.cb.invokestatic(CD_PIXEL_FDOPS, "isatty", MT_PIXEL_FD_1);
        m.cb.i2l();
        return;
      }
      if ("lseek64".equals(label)) {
        if (!isW258Lseek64Op(op, this::foreignArgRep)) {
          throw refuseDetail("bad pixel lseek64", label);
        }
        loadArg(op.args().get(0));
        loadArg(op.args().get(1));
        loadArg(op.args().get(2));
        m.cb.invokestatic(CD_PIXEL_FDOPS, "lseek64", MT_PIXEL_LSEEK64);
        return;
      }
      if ("__hscore_get_errno".equals(label)) {
        if (!isW258GetErrnoOp(op)) {
          throw refuseDetail("bad pixel get_errno", label);
        }
        m.cb.invokestatic(CD_PIXEL_RTSERR, "__hscore_get_errno", MT_PIXEL_GET_ERRNO);
        m.cb.i2l();
        return;
      }
      throw refuseDetail("bad pixel fd foreign", label);
    }

    /**
     * W261: load the middle {@code createAdjustor} lane (the function-label
     * argument the stub ignores): a scope-bound reference local via
     * {@link #loadArg}, or a function/data label literal resolved through
     * {@code MallocOps.resolveLabel} (the generic eager loading). Anything
     * else fails loudly.
     */
    void w261AdjustorMiddle(Arg a) throws Codegen.Failure {
      if (a instanceof VarArg va) {
        Codegen.Local l = env.get(va.id().key());
        if (l == null || !l.ref()) {
          if (!tryLoadStaticOrNullaryRef(va.id())) {
            throw refuseDetail("bad w261 createAdjustor middle",
                va.id() == null ? "<null>" : va.id().name());
          }
          return;
        }
        loadLocal(l);
        return;
      }
      if (a instanceof LitArg la && la.lit() != null
          && "label".equals(la.lit().kind())
          && la.lit().labelName() != null && !la.lit().labelName().isEmpty()
          && ("function".equals(la.lit().labelWhat())
              || "data".equals(la.lit().labelWhat()))) {
        m.cb.ldc(la.lit().labelName());
        m.cb.invokestatic(CD_W259_MALLOC, "resolveLabel", MT_W261_RESOLVE_LABEL);
        return;
      }
      throw refuseDetail("bad w261 createAdjustor middle", CREATE_ADJUSTOR_LABEL);
    }

    /**
     * W259: evaluate an admitted pinned single-result alloc/event/fd
     * leg inline, leaving the canonical answer on the stack. {@code
     * calloc}/{@code realloc} run the {@code MallocOps} owner-rooted
     * legs; {@code lockFile}/{@code unlockFile} run the {@code
     * PosixFdTable} registry legs (fd narrowing with {@code l2i},
     * matching the native wraparound); the ZC17/ZC16 wrappers run the
     * synchronous {@code PosixFdOps.fcntlRead}/{@code .fcntlWrite}
     * legs; the manager stores run the first-winner {@code
     * EventManagerStore}/{@code IOManagerThreadStore} legs. ADDR
     * results ride the reference lane; INT32 results ride the long
     * lane ({@code i2l} convention). The OFD-lock wrapper is a deopt
     * edge (the blocking wait stays on the eager machine). Scan
     * admitted exactly these shapes; every guard below stays as a
     * backstop, so anything else fails loudly instead of mislinking.
     */
    void w259ValueForeign(OpE op) throws Codegen.Failure {
      String label = op.op() == null ? null : op.op().name();
      if (label == null) {
        throw refuseDetail("bad w259 foreign", "<null>");
      }
      if (Admission.CALLOC_LABEL.equals(label)) {
        if (!isW259CallocOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 calloc", label);
        }
        loadArg(op.args().get(0));
        loadArg(op.args().get(1));
        m.cb.invokestatic(CD_W259_MALLOC, "calloc", MT_W259_CALLOC);
        return;
      }
      if (Admission.REALLOC_LABEL.equals(label)) {
        if (!isW259ReallocOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 realloc", label);
        }
        loadArg(op.args().get(0));
        m.cb.checkcast(CD_W258_ADDR);
        loadArg(op.args().get(1));
        m.cb.invokestatic(CD_W259_MALLOC, "realloc", MT_W259_REALLOC);
        return;
      }
      if (Admission.FD_LOCK_LABEL.equals(label)) {
        if (!isW259LockFileOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 lockFile", label);
        }
        loadArg(op.args().get(0));
        m.cb.l2i();
        loadArg(op.args().get(1));
        loadArg(op.args().get(2));
        loadArg(op.args().get(3));
        m.cb.l2i();
        m.cb.invokestatic(CD_W259_FDTABLE, "lockFile", MT_W259_LOCK);
        m.cb.i2l();
        return;
      }
      if (Admission.FD_UNLOCK_LABEL.equals(label)) {
        if (!isW259UnlockFileOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 unlockFile", label);
        }
        loadArg(op.args().get(0));
        m.cb.invokestatic(CD_W259_FDTABLE, "unlockFile", MT_W259_UNLOCK);
        m.cb.i2l();
        return;
      }
      if (Admission.FCNTL_READ_LABEL.equals(label)) {
        if (!isW259FcntlReadOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 fcntl wrapper", label);
        }
        loadArg(op.args().get(0));
        loadArg(op.args().get(1));
        m.cb.invokestatic(CD_PIXEL_FDOPS, "fcntlRead", MT_PIXEL_FCNTL_READ);
        m.cb.i2l();
        return;
      }
      if (Admission.FCNTL_WRITE_LABEL.equals(label)) {
        if (!isW259FcntlWriteOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 fcntl wrapper", label);
        }
        loadArg(op.args().get(0));
        loadArg(op.args().get(1));
        loadArg(op.args().get(2));
        m.cb.invokestatic(CD_PIXEL_FDOPS, "fcntlWrite", MT_PIXEL_FCNTL_WRITE);
        m.cb.i2l();
        return;
      }
      if (Admission.EVENT_MANAGER_STORE_LABEL.equals(label)
          || Admission.TIMER_MANAGER_STORE_LABEL.equals(label)
          || Admission.SIGNAL_HANDLER_STORE_LABEL.equals(label)) {
        if (!isW259EventManagerStoreOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 event store", label);
        }
        String method;
        if (Admission.EVENT_MANAGER_STORE_LABEL.equals(label)) {
          method = "getOrSetSystemEventThread";
        } else if (Admission.TIMER_MANAGER_STORE_LABEL.equals(label)) {
          method = "getOrSetSystemTimerThread";
        } else {
          method = "getOrSetGHCConcSignalSignalHandlerStore";
        }
        loadArg(op.args().get(0));
        m.cb.checkcast(CD_Object);
        m.cb.invokestatic(CD_W259_EVTSTORE, method, MT_W259_GETORSET);
        return;
      }
      if (Admission.EVENT_IO_MANAGER_THREAD_STORE_LABEL.equals(label)
          || Admission.TIMER_IO_MANAGER_THREAD_STORE_LABEL.equals(label)) {
        if (!isW259IOManagerThreadStoreOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 io thread store", label);
        }
        String method;
        if (Admission.EVENT_IO_MANAGER_THREAD_STORE_LABEL.equals(label)) {
          method = "getOrSetSystemEventThreadIOManagerThreadStore";
        } else {
          method = "getOrSetSystemTimerThreadIOManagerThreadStore";
        }
        loadArg(op.args().get(0));
        m.cb.checkcast(CD_Object);
        m.cb.invokestatic(CD_W259_IOSTORE, method, MT_W259_GETORSET);
        return;
      }
      if (Admission.SETENV_LABEL.equals(label)) {
        if (!isW261SetenvOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w261 setenv", label);
        }
        loadArg(op.args().get(0));
        m.cb.checkcast(CD_W258_ADDR);
        loadArg(op.args().get(1));
        m.cb.checkcast(CD_W258_ADDR);
        loadArg(op.args().get(2));
        m.cb.invokestatic(CD_W261_ENVOPS, "setenv", MT_W261_SETENV);
        m.cb.i2l();
        return;
      }
      if (Admission.UNSETENV_LABEL.equals(label)) {
        if (!isW261UnsetenvOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w261 unsetenv", label);
        }
        loadArg(op.args().get(0));
        m.cb.checkcast(CD_W258_ADDR);
        m.cb.invokestatic(CD_W261_ENVOPS, "unsetenv", MT_W261_UNSETENV);
        m.cb.i2l();
        return;
      }
      if (CREATE_ADJUSTOR_LABEL.equals(label)) {
        if (!isW261CreateAdjustorOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w261 createAdjustor", label);
        }
        m.cb.ldc(CREATE_ADJUSTOR_LABEL);
        m.cb.ldc("addr,addr,addr->addr");
        m.cb.iconst_3();
        m.cb.anewarray(CD_Object);
        m.cb.dup();
        m.cb.iconst_0();
        loadArg(op.args().get(0));
        m.cb.aastore();
        m.cb.dup();
        m.cb.iconst_1();
        w261AdjustorMiddle(op.args().get(1));
        m.cb.aastore();
        m.cb.dup();
        m.cb.iconst_2();
        loadArg(op.args().get(2));
        m.cb.aastore();
        m.cb.invokestatic(CD_W259_MALLOC, "invokeForeign", MT_W261_INVOKE_FOREIGN);
        m.cb.checkcast(CD_W258_ADDR);
        return;
      }
      if (Admission.POLL_LABEL.equals(label)) {
        if (!isW264PollOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w264 poll", label);
        }
        loadArg(op.args().get(0));
        m.cb.checkcast(CD_W258_ADDR);
        loadArg(op.args().get(1));
        loadArg(op.args().get(2));
        m.cb.invokestatic(CD_W264_FDWAITOPS, "nativePoll", MT_W264_NATIVEPOLL);
        m.cb.i2l();
        return;
      }
      if (Admission.KQUEUE_LABEL.equals(label)) {
        if (!isW264KqueueOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w264 kqueue", label);
        }
        m.cb.invokestatic(CD_W264_FDWAITOPS, "nativeKqueue", MT_W264_NATIVEKQUEUE);
        m.cb.i2l();
        return;
      }
      if (Admission.KEVENT_LABEL.equals(label)) {
        if (!isW264KeventOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w264 kevent", label);
        }
        loadArg(op.args().get(0));
        loadArg(op.args().get(1));
        m.cb.checkcast(CD_W258_ADDR);
        loadArg(op.args().get(2));
        loadArg(op.args().get(3));
        m.cb.checkcast(CD_W258_ADDR);
        loadArg(op.args().get(4));
        m.cb.checkcast(CD_W258_ADDR);
        m.cb.invokestatic(CD_W264_FDWAITOPS, "nativeKevent", MT_W264_NATIVEKEVENT);
        m.cb.i2l();
        return;
      }
      if (Admission.FCNTL_OFD_LOCK_LABEL.equals(label)) {
        if (!isW259FcntlOfdLockOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 ofd lock", label);
        }
        pixelDeopt();
        return;
      }
      throw refuseDetail("bad w259 foreign", label);
    }

    /**
     * W257-01: sequence an admitted Pixel void {@code multi} case
     * through its {@code (##)} arm. Advisory GC hooks execute inline
     * via the matching {@code RtsErrorAndMonadOps} leg; deopt labels
     * abort before the site. The arm then lowers in value or tail
     * position exactly like {@link #userForeignVoidMulti}.
     */
    void pixelVoidMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: pixel void needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"(##)".equals(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad pixel void alternative");
      }
      if (a.binders() != null && !a.binders().isEmpty()) {
        throw new Codegen.Failure("jvmDirect: bad pixel void binders");
      }
      if (op.resultReps() == null || !op.resultReps().isEmpty()) {
        throw new Codegen.Failure("jvmDirect: bad pixel void results");
      }
      String label = op.op() == null ? null : op.op().name();
      if (isW257GcOp(op)) {
        if (!("performGC".equals(label) || "performMajorGC".equals(label))) {
          throw refuseDetail("bad pixel gc", label);
        }
        m.cb.invokestatic(CD_PIXEL_RTSERR, label, MT_PIXEL_GC);
      } else if (isW257DeoptForeignOp(op)) {
        pixelDeopt();
      } else {
        throw refuseDetail("bad pixel void", label);
      }
      if (tail) {
        tail(a.rhs());
      } else {
        value(a.rhs());
      }
    }

    /**
     * W258-05: sequence an admitted {@code __hscore_set_errno} void
     * {@code multi} case through its {@code (##)} arm. The setter
     * executes inline via the matching {@code RtsErrorAndMonadOps}
     * leg (int32 lane narrowed by the callee with an out-of-lane
     * refusal backstop; the write itself is the errno effect: no
     * park, no downcall, no capture). The arm then lowers in value or
     * tail position exactly like {@link #pixelVoidMulti}.
     */
    void pixelSetErrnoMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: set_errno needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"(##)".equals(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad set_errno alternative");
      }
      if (a.binders() != null && !a.binders().isEmpty()) {
        throw new Codegen.Failure("jvmDirect: bad set_errno binders");
      }
      if (!isW258SetErrnoOp(op, this::foreignArgRep)) {
        throw refuseDetail("bad set_errno", op.op() == null ? "<null>" : op.op().name());
      }
      loadArg(op.args().get(0));
      m.cb.invokestatic(CD_PIXEL_RTSERR, "__hscore_set_errno", MT_PIXEL_SET_ERRNO);
      if (tail) {
        tail(a.rhs());
      } else {
        value(a.rhs());
      }
    }

    /**
     * W257-01: sequence an admitted single-result Pixel deopt {@code
     * multi} case through its {@code MkSolo#} arm. The emitter aborts
     * before the site; the arm binders were proved by {@link
     * #pixelDeoptCase} so the arm lowers directly in value or tail
     * position.
     */
    void pixelDeoptMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: pixel deopt needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"MkSolo#".equals(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad pixel deopt alternative");
      }
      if (!isW257DeoptForeignOp(op)
          || op.resultReps() == null || op.resultReps().size() != 1) {
        throw refuseDetail("bad pixel deopt", op.op() == null ? "<null>" : op.op().name());
      }
      pixelDeopt();
      if (tail) {
        tail(a.rhs());
      } else {
        value(a.rhs());
      }
    }

    /**
     * W259: sequence an admitted W259 void leg through its {@code
     * multi} case over {@code (##)}. {@code freeHaskellFunPtr} runs
     * the {@code MallocOps} release leg (the carrier rides the
     * reference lane as a plain {@code Object} cast to {@code Addr});
     * the timer control fd and IO wakeup fd run the {@code
     * PosixFdOps} publish legs. The arm then lowers in value or tail
     * position exactly like {@link #pixelSetErrnoMulti}.
     */
    void w259VoidMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: w259 void needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"(##)".equals(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad w259 void alternative");
      }
      if (a.binders() != null && !a.binders().isEmpty()) {
        throw new Codegen.Failure("jvmDirect: bad w259 void binders");
      }
      if (op.resultReps() == null || !op.resultReps().isEmpty()) {
        throw new Codegen.Failure("jvmDirect: bad w259 void results");
      }
      String label = op.op() == null ? null : op.op().name();
      if (Admission.FREE_HASKELL_FUN_PTR_LABEL.equals(label)) {
        if (!isW259FreeHaskellFunPtrOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 freeHaskellFunPtr", label);
        }
        loadArg(op.args().get(0));
        m.cb.checkcast(CD_W258_ADDR);
        m.cb.invokestatic(CD_W259_MALLOC, "freeHaskellFunPtr", MT_W259_FREE_HP);
      } else if (Admission.TIMER_MANAGER_CONTROL_FD_LABEL.equals(label)) {
        if (!isW259TimerControlFdOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 timer control fd", label);
        }
        loadArg(op.args().get(0));
        m.cb.invokestatic(CD_PIXEL_FDOPS, "setTimerManagerControlFd", MT_PIXEL_SET_ERRNO);
      } else if (Admission.IO_MANAGER_WAKEUP_FD_LABEL.equals(label)) {
        if (!isW259IoWakeupFdOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w259 io wakeup fd", label);
        }
        loadArg(op.args().get(0));
        m.cb.invokestatic(CD_PIXEL_FDOPS, "setIOManagerWakeupFd", MT_PIXEL_SET_ERRNO);
      } else if (Admission.IO_MANAGER_CONTROL_FD_LABEL.equals(label)) {
        if (!isW261IoControlFdOp(op, this::foreignArgRep)) {
          throw refuseDetail("bad w261 io control fd", label);
        }
        loadArg(op.args().get(0));
        m.cb.l2i();
        m.cb.invokestatic(CD_W259_EVTSTORE, "setIOManagerControlFd",
            MT_W261_SET_IO_CONTROL_FD);
      } else {
        throw refuseDetail("bad w259 void", label);
      }
      if (tail) {
        tail(a.rhs());
      } else {
        value(a.rhs());
      }
    }

    /**
     * W259: sequence an admitted W259 single-result leg through its
     * {@code multi} case over {@code MkSolo#}. The leg evaluates via
     * {@link #w259ValueForeign} (leaving the canonical answer on the
     * stack), binds to the single arm binder plus the case binder when
     * it names the same lane, and the arm lowers in value or tail
     * position exactly like {@link #userForeignMulti}.
     */
    void w259ValueMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: w259 value needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"MkSolo#".equals(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad w259 value alternative");
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        throw new Codegen.Failure("jvmDirect: bad w259 value results");
      }
      Rep res = op.resultReps().get(0);
      if (a.binders() == null || a.binders().size() != 1) {
        throw new Codegen.Failure("jvmDirect: bad w259 value binders");
      }
      List<Rep> breps = a.binders().get(0).reps();
      if (breps == null || breps.size() != 1 || !breps.get(0).equals(res)) {
        throw new Codegen.Failure("jvmDirect: bad w259 value binders");
      }
      if (!isW259ValueMultiOp(op, this::foreignArgRep)) {
        throw refuseDetail("bad w259 value", op.op() == null ? "<null>" : op.op().name());
      }
      w259ValueForeign(op);
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      // W259: the arm/case result lanes ride laneEnv for later downcalls.
      List<String> laneAdded = new ArrayList<>();
      List<Rep> lanePrevs = new ArrayList<>();
      Codegen.Local resultTmp = tmp(res);
      storeLocal(resultTmp);
      added.add(a.binders().get(0).id().key());
      prevs.add(env.put(a.binders().get(0).id().key(), resultTmp));
      putLane(a.binders().get(0).id().key(), res, laneAdded, lanePrevs);
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid() && c.binder().reps().get(0).equals(res)) {
        Codegen.Local t = tmp(res);
        loadLocal(resultTmp);
        storeLocal(t);
        added.add(c.binder().id().key());
        prevs.add(env.put(c.binder().id().key(), t));
        putLane(c.binder().id().key(), res, laneAdded, lanePrevs);
      }
      try {
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        restoreLanes(laneAdded, lanePrevs);
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
      }
    }

    /**
     * W259: sequence the OFD-lock deopt edge through its {@code
     * multi} case over {@code MkSolo#}. The emitter aborts before the
     * site (the arm binder shape only needs to agree statically, like
     * {@link #pixelDeoptMulti}); the eager machine runs {@code
     * PosixFdOps.fcntlOfdLock} exactly once.
     */
    void w259OfdMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: w259 ofd needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"MkSolo#".equals(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad w259 ofd alternative");
      }
      if (!isW259FcntlOfdLockOp(op, this::foreignArgRep)
          || op.resultReps() == null || op.resultReps().size() != 1) {
        throw refuseDetail("bad w259 ofd", op.op() == null ? "<null>" : op.op().name());
      }
      Rep res = op.resultReps().get(0);
      if (a.binders() == null || a.binders().size() != 1) {
        throw new Codegen.Failure("jvmDirect: bad w259 ofd binders");
      }
      List<Rep> breps = a.binders().get(0).reps();
      if (breps == null || breps.size() != 1 || !breps.get(0).equals(res)) {
        throw new Codegen.Failure("jvmDirect: bad w259 ofd binders");
      }
      pixelDeopt();
      if (tail) {
        tail(a.rhs());
      } else {
        value(a.rhs());
      }
    }

    /**
     * W29V: mask a downcall answer to its canonical narrow lane (identity
     * on the canonical values the adapters produce), mirroring the
     * thread-foreign narrow paths. Wide lanes ride the JVM long
     * untouched.
     */
    void canonicalizeForeignResult(Rep res) throws Codegen.Failure {
      if (res == null) {
        throw new Codegen.Failure("jvmDirect: missing foreign result lane");
      }
      switch (res.kind()) {
        case INT8 -> {
          m.cb.l2i();
          m.cb.i2b();
          m.cb.i2l();
        }
        case WORD8 -> {
          m.cb.ldc(0xFFL);
          m.cb.land();
        }
        case INT16 -> {
          m.cb.l2i();
          m.cb.i2s();
          m.cb.i2l();
        }
        case WORD16 -> {
          m.cb.ldc(0xFFFFL);
          m.cb.land();
        }
        case INT32 -> {
          m.cb.l2i();
          m.cb.i2l();
        }
        case WORD32 -> {
          m.cb.ldc(0xFFFF_FFFFL);
          m.cb.land();
        }
        default -> {
        }
      }
    }

    /**
     * W29V: lane of a downcall argument: worker formals and lifted free
     * variables via the method rep environment, body-bound scalar temps
     * (case/alt binders, multi results, join formals, let temporaries)
     * via {@link #laneEnv}, literals via their declared lane. Anything
     * else (globals, untracked names) refuses fail-closed so the eager
     * machine executes the call; admission already proved the lane
     * scalar-indy, so refusal is a missed optimization, never a
     * miscompile.
     */
    Rep foreignArgRep(Arg a) {
      if (a instanceof LitArg la) {
        return litLane(la.lit());
      }
      if (a instanceof VarArg va && va.id().isLocal()) {
        Rep r = m.repEnv.get(va.id().key());
        if (r == null) {
          r = laneEnv.get(va.id().key());
        }
        return r;
      }
      return null;
    }

    /**
     * W29V: sequence an unsafe-scalar downcall with a scalar result
     * through its {@code multi} case over {@code MkSolo#} (the real
     * frontend shape for pure foreign calls). The single arm binder
     * carries the declared scalar result lane, and the case binder
     * aliases it when it names the same lane, exactly like {@link
     * #threadMulti}. The arm body carries the case value.
     */
    void userForeignMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: user foreign needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"MkSolo#".equals(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad user foreign alternative");
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        throw new Codegen.Failure("jvmDirect: bad user foreign results");
      }
      Rep res = op.resultReps().get(0);
      if (a.binders() == null || a.binders().size() != 1) {
        throw new Codegen.Failure("jvmDirect: bad user foreign binders");
      }
      List<Rep> breps = a.binders().get(0).reps();
      if (breps == null || breps.size() != 1 || !breps.get(0).equals(res)) {
        throw new Codegen.Failure("jvmDirect: bad user foreign binders");
      }
      userForeignCall(op);
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      // W29V: the arm/case result lanes ride laneEnv for later downcalls.
      List<String> laneAdded = new ArrayList<>();
      List<Rep> lanePrevs = new ArrayList<>();
      Codegen.Local resultTmp = tmp(res);
      storeLocal(resultTmp);
      added.add(a.binders().get(0).id().key());
      prevs.add(env.put(a.binders().get(0).id().key(), resultTmp));
      putLane(a.binders().get(0).id().key(), res, laneAdded, lanePrevs);
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid() && c.binder().reps().get(0).equals(res)) {
        Codegen.Local t = tmp(res);
        loadLocal(resultTmp);
        storeLocal(t);
        added.add(c.binder().id().key());
        prevs.add(env.put(c.binder().id().key(), t));
        putLane(c.binder().id().key(), res, laneAdded, lanePrevs);
      }
      try {
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        restoreLanes(laneAdded, lanePrevs);
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
      }
    }

    /**
     * W29V: sequence a {@code void} unsafe-scalar downcall through its
     * {@code multi} statement case over {@code (##)}. The single arm
     * binds nothing; the arm body carries the case value.
     */
    void userForeignVoidMulti(CaseE c, OpE op, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: user foreign void needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !"(##)".equals(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad user foreign void alternative");
      }
      if (a.binders() != null && !a.binders().isEmpty()) {
        throw new Codegen.Failure("jvmDirect: bad user foreign void binders");
      }
      if (op.resultReps() != null && !op.resultReps().isEmpty()) {
        throw new Codegen.Failure("jvmDirect: bad user foreign void results");
      }
      userForeignCall(op);
      if (tail) {
        tail(a.rhs());
      } else {
        value(a.rhs());
      }
    }

    /**
     * W29V: evaluate an unsafe-scalar downcall with a scalar result in
     * value position (for example a prim-case scrutinee over the
     * answer). Leaves the canonical answer on the stack.
     */
    void userForeignOp(OpE op) throws Codegen.Failure {
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        throw new Codegen.Failure("jvmDirect: bad user foreign value results");
      }
      userForeignCall(op);
    }

    /**
     * W24: resolve a WHNF peek on the stack top. A {@code null} peek (an
     * unevaluated thunk) pops the peek and bails out; otherwise the
     * payload stays. Every {@code abortLab} predecessor therefore
     * arrives with an empty stack, keeping the shared abort block
     * well-formed on all paths.
     */
    void peekOrAbort() {
      // W24c: `hasValue` is targeted from the branch above.
      boolean branchLive = live;
      refThunk();
      m.cb.dup();
      Label hasValue = m.cb.newLabel();
      m.cb.ifnonnull(hasValue);
      m.cb.pop();
      m.cb.goto_(thunkAbortLab);
      terminal();
      bind("peek-value", hasValue, branchLive);
    }

    /**
     * W24b: resolve a WHNF peek known non-null into a {@code Con}: the
     * stack top holds the peeked value; anything that is not already a
     * {@code Con} bails out (a well-typed scrutinee of algebraic type
     * evaluates to a constructor; anything else fails identically on the
     * eager path). Leaves the checked {@code Con} on the stack.
     */
    void peekCon() {
      // W24c: `isCon` is targeted from the branch above.
      boolean branchLive = live;
      m.cb.dup();
      m.cb.instanceOf(Codegen.CD_CON);
      Label isCon = m.cb.newLabel();
      m.cb.ifne(isCon);
      m.cb.pop();
      refAbort();
      m.cb.goto_(abortLab);
      terminal();
      bind("peek-con", isCon, branchLive);
      m.cb.checkcast(Codegen.CD_CON);
    }

    /**
     * W24b: state-threaded primop emission. Reference array operands are
     * peeked (unevaluated arrays abort to the forcing machine); every
     * out-of-range index or length is pre-checked into the shared abort
     * (so the eager re-execution raises through the exact RTS bounds
     * path), and allocation charges accumulate for commit exactly like
     * constructor allocation. Leaves the declared non-state results on
     * the stack in order (nothing for pure effects).
     */
    void stateOp(OpE op) throws Codegen.Failure {
      String name = op.op().name();
      StateDef def = STATE_OPS.get(name);
      if (def == null) {
        throw refuseDetail("bad state primop", name);
      }
      switch (name) {
        case "newByteArray#" -> {
          Codegen.Local n = tmp(Rep.INT);
          loadArg(op.args().get(0));
          storeLocal(n);
          loadLocal(n);
          m.cb.invokestatic(CD_BA_OPS, "newByteArray", MT_J_BA);
          loadLocal(n);
          m.cb.invokestatic(CD_CHARGE, "newByteArrayBytes", MT_J_J);
          Codegen.Local bytes = tmp(Rep.INT);
          storeLocal(bytes);
          chargeDynamic(bytes);
        }
        case "unsafeFreezeByteArray#" -> {
          loadArrayArg(op.args().get(0));
          m.cb.checkcast(CD_BA);
          m.cb.invokestatic(CD_BA_OPS, "freeze", MT_BA_BA);
        }
        case "sizeofMutableByteArray#" -> {
          loadArrayArg(op.args().get(0));
          m.cb.checkcast(CD_BA);
          m.cb.invokestatic(CD_BA_OPS, "sizeof", MT_BA_J);
        }
        case "writeWord8Array#", "writeInt8Array#" -> {
          Codegen.Local arr = tmp(Rep.UNLIFTED);
          loadArrayArg(op.args().get(0));
          m.cb.checkcast(CD_BA);
          storeLocal(arr);
          Codegen.Local idx = tmp(Rep.INT);
          loadArg(op.args().get(1));
          storeLocal(idx);
          boundsCheck(arr, idx, 1);
          loadLocal(arr);
          loadLocal(idx);
          loadArg(op.args().get(2));
          m.cb.invokestatic(CD_BA_OPS,
              name.equals("writeWord8Array#") ? "writeWord8" : "writeInt8", MT_BAJJ_V);
        }
        case "compareByteArrays#" -> {
          Codegen.Local a = checkedBA(op.args().get(0));
          Codegen.Local ao = intTmp(op.args().get(1));
          Codegen.Local b = checkedBA(op.args().get(2));
          Codegen.Local bo = intTmp(op.args().get(3));
          Codegen.Local n = intTmp(op.args().get(4));
          boundsCheck(a, ao, n);
          boundsCheck(b, bo, n);
          loadLocal(a);
          loadLocal(ao);
          loadLocal(b);
          loadLocal(bo);
          loadLocal(n);
          m.cb.invokestatic(CD_BA_OPS, "compare", MT_BAJBAJJ_J);
        }
        case "copyByteArray#", "copyMutableByteArray#" -> {
          Codegen.Local src = checkedBA(op.args().get(0));
          Codegen.Local so = intTmp(op.args().get(1));
          Codegen.Local dst = checkedBA(op.args().get(2));
          Codegen.Local doff = intTmp(op.args().get(3));
          Codegen.Local n = intTmp(op.args().get(4));
          boundsCheck(src, so, n);
          boundsCheck(dst, doff, n);
          loadLocal(src);
          loadLocal(so);
          loadLocal(dst);
          loadLocal(doff);
          loadLocal(n);
          m.cb.invokestatic(CD_BA_OPS, "copy", MT_BAJBAJJ_V);
        }
        // W28G: state-threaded Addr# byte load/store. No bounds
        // pre-check here: the RTS entry points own the exact eager
        // bounds/refusal behavior (FFM span faults, pure/static
        // refusals raise in the helper, never in the worker), and the
        // byte store/load shapes mirror ReadWord8Family/WriteWord8Family.
        case "readWord8OffAddr#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt8Off", MT_ADDR_READ_INT8);
          m.cb.sipush(0xFF);
          m.cb.iand();
          m.cb.i2l();
        }
        // W34X: state-threaded multi-byte Word8As loads. Same helper
        // and canonicalization as the pure index arms above (sequencing
        // through the multi case is the only difference, F-P1), so the
        // delivered lane is bit-identical to the eager read sibling.
        case "readWord8OffAddrAsInt16#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt16OffAt", MT_ADDR_READ_OFF_AT);
        }
        case "readWord8OffAddrAsWord16#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt16OffAt", MT_ADDR_READ_OFF_AT);
          m.cb.ldc(0xffffL);
          m.cb.land();
        }
        case "readWord8OffAddrAsInt32#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt32OffAt", MT_ADDR_READ_OFF_AT);
          m.cb.l2i();
          m.cb.i2l();
        }
        case "readWord8OffAddrAsWord32#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt32OffAt", MT_ADDR_READ_OFF_AT);
          m.cb.ldc(0xFFFF_FFFFL);
          m.cb.land();
        }
        case "readWord8OffAddrAsInt64#", "readWord8OffAddrAsWord64#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_ADDR, "readInt64OffAt", MT_ADDR_READ_OFF_AT);
        }
        case "writeWord8OffAddr#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          loadArg(op.args().get(2));
          m.cb.l2i();
          m.cb.i2b();
          m.cb.invokevirtual(CD_ADDR, "writeInt8Off", MT_ADDR_WRITE_INT8);
        }
        // W34X: state-threaded multi-byte Word8As stores. Each arm
        // issues the same store as its eager OffAddr16/OffAddr32Byte/
        // OffAddr64 write sibling (same helper, same truncation: 16-bit
        // stores narrow via l2i/i2s/i2l exactly like addWrites; 32/64-bit
        // stores pass the lane through, storing the low bits).
        case "writeWord8OffAddrAsInt16#", "writeWord8OffAddrAsWord16#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          loadArg(op.args().get(2));
          m.cb.l2i();
          m.cb.i2s();
          m.cb.i2l();
          m.cb.invokevirtual(CD_ADDR, "writeInt16OffAt", MT_ADDR_WRITE_OFF_AT);
        }
        case "writeWord8OffAddrAsInt32#", "writeWord8OffAddrAsWord32#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          loadArg(op.args().get(2));
          m.cb.invokevirtual(CD_ADDR, "writeInt32OffAt", MT_ADDR_WRITE_OFF_AT);
        }
        case "writeWord8OffAddrAsInt64#", "writeWord8OffAddrAsWord64#" -> {
          loadAddrArg(op.args().get(0));
          m.cb.checkcast(CD_ADDR);
          loadArg(op.args().get(1));
          loadArg(op.args().get(2));
          m.cb.invokevirtual(CD_ADDR, "writeInt64OffAt", MT_ADDR_WRITE_OFF_AT);
        }
        // W34D: 8-byte Int# element load/store. The idx lane is an
        // element index while boundsCheck works on byte offsets, so
        // guard element overflow/out-of-bounds first (idx < 0 or
        // idx > Long.MAX_VALUE >>> 3 aborts to the eager machine),
        // then check the byte window [idx << 3, +8) before calling
        // ByteArrayOps.indexInt/writeInt with the element index.
        case "readIntArray#", "writeIntArray#" -> {
          Codegen.Local arr = checkedBA(op.args().get(0));
          Codegen.Local idx = intTmp(op.args().get(1));
          refAbort();
          loadLocal(idx);
          m.cb.lconst_0();
          m.cb.lcmp();
          m.cb.iflt(abortLab);
          loadLocal(idx);
          m.cb.ldc(Long.MAX_VALUE >>> 3);
          m.cb.lcmp();
          m.cb.ifgt(abortLab);
          Codegen.Local byteOff = tmp(Rep.INT);
          loadLocal(idx);
          EmitterSupport.pushInt(m.cb, 3);
          m.cb.lshl();
          storeLocal(byteOff);
          boundsCheck(arr, byteOff, 8);
          loadLocal(arr);
          loadLocal(idx);
          if (name.equals("readIntArray#")) {
            m.cb.invokestatic(CD_BA_OPS, "indexInt", MT_BAJ_J);
          } else {
            loadArg(op.args().get(2));
            m.cb.invokestatic(CD_BA_OPS, "writeInt", MT_BAJJ_V);
          }
        }
        // W29Z-P3-T1: MutVar state ops. Call shapes mirror the MutVarFamily
        // eager emitters exactly (checkcast + invokevirtual read/write/
        // getAndSet), so committed values are identical. Unlike the W29V
        // atomics there are no bounds checks anywhere on these paths, so
        // no abort point follows any mutation and no DIRTY_ATOMIC
        // sequencing is needed (strictly replay-safer than the
        // bounds-checked writeIntArray# above, which takes the same
        // clean-pass path through identical admission/emission channels).
        case "readMutVar#" -> {
          loadArg(op.args().get(0));
          m.cb.checkcast(CD_MUTVAR);
          m.cb.invokevirtual(CD_MUTVAR, "read", MT_MUTVAR_READ);
        }
        case "writeMutVar#" -> {
          loadArg(op.args().get(0));
          m.cb.checkcast(CD_MUTVAR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_MUTVAR, "write", MT_MUTVAR_WRITE);
        }
        case "atomicSwapMutVar#" -> {
          loadArg(op.args().get(0));
          m.cb.checkcast(CD_MUTVAR);
          loadArg(op.args().get(1));
          m.cb.invokevirtual(CD_MUTVAR, "getAndSet", MT_MUTVAR_SWAP);
        }
        // W29V: sequentially consistent MutableByteArray# atomics. The
        // op name selects the exact RTS entry point the eager
        // ByteArrayAtomicFamily/NarrowByteArrayCasFamily emitters call
        // (same element-indexed lanes, same sign-extended witness), so
        // committed results are identical. Bounds behave like the W34D
        // element ops: the element index is pre-checked for negativity
        // and byte-offset overflow, the byte window is pre-checked
        // against sizeof, and violations abort to the eager machine,
        // which raises through the exact RTS bounds path. Narrow
        // results ride the long lane already canonical (helpers return
        // sign-extended witnesses), exactly like the eager paths.
        case "atomicReadIntArray#", "atomicWriteIntArray#",
            "casIntArray#", "casInt64Array#",
            "fetchAddIntArray#", "fetchSubIntArray#",
            "fetchAndIntArray#", "fetchOrIntArray#", "fetchXorIntArray#" ->
          atomicOp(op, 3, 8);
        case "casInt32Array#" -> atomicOp(op, 2, 4);
        case "casInt8Array#" -> atomicOp(op, 0, 1);
        case "casInt16Array#" -> atomicOp(op, 1, 2);
        default -> throw refuseDetail("bad state primop", name);
      }
    }

    /**
     * W29V: emit one {@code MutableByteArray#} atomic through the exact
     * RTS entry point the eager families call. {@code shift} is the
     * base-2 log of the element size and {@code size} the byte window
     * (8/4/2/1 for word/32/16/8 lanes). Value arguments are the op
     * arguments between the element index and the trailing erased
     * state token. Leaves the helper answer (word lane) on the stack;
     * nothing for the pure-effect write.
     */
    void atomicOp(OpE op, int shift, long size) throws Codegen.Failure {
      String name = op.op().name();
      Codegen.Local arr = checkedBA(op.args().get(0));
      Codegen.Local idx = intTmp(op.args().get(1));
      elemBoundsCheck(arr, idx, shift, size);
      // Value arguments sit between the element index and the trailing
      // erased state token (which is skipped: it carries no value).
      int values = op.args().size() - 3;
      if (values < 0 || values > 2) {
        throw refuseDetail("bad atomic arity", name);
      }
      String target;
      ClassDesc owner;
      MethodTypeDesc mt;
      switch (name) {
        case "atomicReadIntArray#" -> {
          if (values != 0) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "atomicReadWord";
          owner = CD_BA_OPS;
          mt = MT_BAJ_J;
        }
        case "atomicWriteIntArray#" -> {
          if (values != 1) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "atomicWriteWord";
          owner = CD_BA_OPS;
          mt = MT_BAJJ_V;
        }
        case "casIntArray#" -> {
          if (values != 2) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "casWord";
          owner = CD_BA_OPS;
          mt = MT_BAJJJJ_J;
        }
        case "casInt64Array#" -> {
          if (values != 2) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "casInt64";
          owner = CD_BA_OPS;
          mt = MT_BAJJJJ_J;
        }
        case "casInt32Array#" -> {
          if (values != 2) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "casInt32";
          owner = CD_BA_OPS;
          mt = MT_BAJJJJ_J;
        }
        case "casInt8Array#" -> {
          if (values != 2) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "casInt8";
          owner = CD_NARROW_BA_CAS;
          mt = MT_OJJJ_J;
        }
        case "casInt16Array#" -> {
          if (values != 2) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "casInt16";
          owner = CD_NARROW_BA_CAS;
          mt = MT_OJJJ_J;
        }
        case "fetchAddIntArray#" -> {
          if (values != 1) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "fetchAddWord";
          owner = CD_BA_OPS;
          mt = MT_BAJJJ_J;
        }
        case "fetchSubIntArray#" -> {
          if (values != 1) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "fetchSubWord";
          owner = CD_BA_OPS;
          mt = MT_BAJJJ_J;
        }
        case "fetchAndIntArray#" -> {
          if (values != 1) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "fetchAndWord";
          owner = CD_BA_OPS;
          mt = MT_BAJJJ_J;
        }
        case "fetchOrIntArray#" -> {
          if (values != 1) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "fetchOrWord";
          owner = CD_BA_OPS;
          mt = MT_BAJJJ_J;
        }
        case "fetchXorIntArray#" -> {
          if (values != 1) {
            throw refuseDetail("bad atomic arity", name);
          }
          target = "fetchXorWord";
          owner = CD_BA_OPS;
          mt = MT_BAJJJ_J;
        }
        default -> throw refuseDetail("bad atomic", name);
      }
      loadLocal(arr);
      loadLocal(idx);
      for (int i = 0; i < values; i++) {
        loadArg(op.args().get(2 + i));
      }
      m.cb.invokestatic(owner, target, mt);
    }

    /**
     * W29V: pre-check an element-indexed window {@code [idx << shift, +size)}
     * against negativity, byte-offset overflow, and {@code sizeof}, exactly
     * like the W34D element ops. Violations abort to the eager machine,
     * which raises through the exact RTS bounds path.
     */
    void elemBoundsCheck(Codegen.Local arr, Codegen.Local idx, int shift, long size) {
      refAbort();
      loadLocal(idx);
      m.cb.lconst_0();
      m.cb.lcmp();
      m.cb.iflt(abortLab);
      loadLocal(idx);
      EmitterSupport.pushLong(m.cb, Long.MAX_VALUE >>> shift);
      m.cb.lcmp();
      m.cb.ifgt(abortLab);
      Codegen.Local byteOff = tmp(Rep.INT);
      loadLocal(idx);
      if (shift > 0) {
        EmitterSupport.pushInt(m.cb, shift);
        m.cb.lshl();
      }
      storeLocal(byteOff);
      boundsCheck(arr, byteOff, size);
    }

    /** W24b: evaluate an int argument into a fresh temp. */
    Codegen.Local intTmp(Arg a) throws Codegen.Failure {
      Codegen.Local t = tmp(Rep.INT);
      loadArg(a);
      storeLocal(t);
      return t;
    }

    /** W24b: peek and checkcast an array argument into a fresh temp. */
    Codegen.Local checkedBA(Arg a) throws Codegen.Failure {
      Codegen.Local t = tmp(Rep.UNLIFTED);
      loadArrayArg(a);
      m.cb.checkcast(CD_BA);
      storeLocal(t);
      return t;
    }

    /**
     * W24b: pre-check {@code 0 <= off} and {@code off + n <= sizeof(arr)}
     * (all long arithmetic), aborting to the eager machine on violation.
     * The eager re-execution then raises through the exact RTS bounds
     * path ({@code checkSize} plus the payload range check). The checks
     * are branch-predictable and vanish when HotSpot proves them.
     */
    void boundsCheck(Codegen.Local arr, Codegen.Local off, long n) {
      refAbort();
      loadLocal(off);
      m.cb.lconst_0();
      m.cb.lcmp();
      m.cb.iflt(abortLab);
      rangeCheck(arr, off, () -> EmitterSupport.pushLong(m.cb, n));
    }

    /** W24b: pre-check a dynamic {@code [off, off+n)} range against sizeof. */
    void boundsCheck(Codegen.Local arr, Codegen.Local off, Codegen.Local n) {
      refAbort();
      loadLocal(off);
      m.cb.lconst_0();
      m.cb.lcmp();
      m.cb.iflt(abortLab);
      loadLocal(n);
      m.cb.lconst_0();
      m.cb.lcmp();
      m.cb.iflt(abortLab);
      rangeCheck(arr, off, () -> loadLocal(n));
    }

    private void rangeCheck(Codegen.Local arr, Codegen.Local off, Runnable pushN) {
      refAbort();
      loadLocal(arr);
      m.cb.invokestatic(CD_BA_OPS, "sizeof", MT_BA_J);
      loadLocal(off);
      m.cb.lsub();
      pushN.run();
      m.cb.lcmp();
      m.cb.iflt(abortLab);
    }

    /** W24b: accumulate a dynamic byte count for commit charging. */
    void chargeDynamic(Codegen.Local bytes) {
      m.cb.aload(1);
      m.cb.dup();
      m.cb.getfield(CD_FIBER, "jvmDirectCharge", CD_long);
      loadLocal(bytes);
      m.cb.ladd();
      m.cb.putfield(CD_FIBER, "jvmDirectCharge", CD_long);
    }

    /**
     * W24b: {@code tagToEnum#} over the op's result tycon: bounds-check
     * the tag into the shared abort (the eager re-execution raises the
     * exact out-of-range error), then tableswitch over the densified tags
     * loading the canonical constructor value per arm exactly like a
     * constructor occurrence (shared nullary reuse included).
     */
    void tagToEnum(OpE op) throws Codegen.Failure {
      List<String> cons = ctx.tagToEnumKeys(
          op.resultTycon() == null ? null : op.resultTycon().key());
      if (cons == null || cons.isEmpty()) {
        throw new Codegen.Failure("jvmDirect: tagToEnum# cannot resolve its tycon");
      }
      Codegen.Local tag = tmp(Rep.INT);
      loadArg(op.args().get(0));
      storeLocal(tag);
      Label oor = m.cb.newLabel();
      Label done = m.cb.newLabel();
      loadLocal(tag);
      m.cb.lconst_0();
      m.cb.lcmp();
      m.cb.iflt(oor);
      loadLocal(tag);
      EmitterSupport.pushLong(m.cb, (long) cons.size());
      m.cb.lcmp();
      m.cb.ifge(oor);
      loadLocal(tag);
      m.cb.l2i();
      List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
      List<Label> targets = new ArrayList<>();
      for (int t = 0; t < cons.size(); t++) {
        Label l = m.cb.newLabel();
        targets.add(l);
        cases.add(java.lang.classfile.instruction.SwitchCase.of(t, l));
      }
      // W24c: arms and `oor` are switch targets (live exactly when the
      // dispatch is); `done` is joined from the arm tails.
      boolean outerDispatch = dispatchLive;
      dispatchLive = live;
      try {
        m.cb.tableswitch(0, cons.size() - 1, oor, cases);
        boolean doneLive = false;
        for (int t = 0; t < cons.size(); t++) {
          bind("tag-arm", targets.get(t), dispatchLive);
          con(cons.get(t), List.of());
          // W24c: `con` cannot deoptimize, so the arm tail is live exactly
          // when the dispatch was; record before the transfer ends it.
          doneLive |= live;
          if (live) {
            m.cb.goto_(done);
            terminal();
          }
        }
        bind("tag-oor", oor, dispatchLive);
        refAbort();
        m.cb.goto_(abortLab);
        terminal();
        bindJoin("tag-done", done, doneLive);
      } finally {
        dispatchLive = outerDispatch;
      }
    }

    /**
     * Wave 34A: the single sequencing arm of a two-result {@code (#,#)}
     * {@code multi} case (emitter side): exactly one {@code data}
     * alternative over the {@code GHC.Internal.Types.(#,#)} constructor
     * with two binders, and no default. Admission already proved the
     * scrutinee and binder lanes in the analysis pass; this only
     * re-checks the sequencing shape fail-closed.
     */
    Alt pairMultiArm(CaseE c) {
      if (c.alts() == null || c.alts().size() != 1) {
        return null;
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null) {
        return null;
      }
      if (!"(#,#)".equals(a.con().name())) {
        return null;
      }
      if (a.binders() == null || a.binders().size() != 2) {
        return null;
      }
      return a;
    }

    /**
     * Wave 34A: lower a two-result {@code (#,#)} {@code multi} case:
     * exact inline arithmetic for an admitted carry/overflow primop, or
     * a {@code BigNatOps} pair-helper call for {@code integerQuotRem#} /
     * {@code integerDivMod#}. Both components bind into scope for the
     * arm body (restored in {@code finally} so dead/live tracking stays
     * exact), and the arm lowers in tail or value position.
     */
    void multiPair(CaseE c, Alt a, boolean tail) throws Codegen.Failure {
      if (c.scrut() instanceof OpE op && "primop".equals(op.op().k())
          && MULTI_OPS.containsKey(op.op().name())) {
        multiPairPrim(c, a, op, tail);
        return;
      }
      // W29V: single-result atomic state pairs (the real frontend shape
      // for stateful primops) bind the state token to nothing and the
      // single non-state result into scope, then lower the arm.
      if (c.scrut() instanceof OpE op && isDirectAtomicPairOp(op)) {
        multiAtomicPair(c, a, op, tail);
        return;
      }
      if (c.scrut() instanceof App app && isBignumPairCall(app.fun())) {
        multiPairApp(c, a, app, tail);
        return;
      }
      throw new Codegen.Failure("jvmDirect: bad multi pair scrutinee");
    }

    /**
     * W29V: sequence one atomic state primop through its {@code (#,#)}
     * pair case. The scrutinee is an admitted {@link #ATOMIC_PAIR_OPS}
     * primop; the arm binds the erased state token (empty or
     * {@code [void]} reps, bound to nothing since downstream state
     * positions resolve without a value) and the single non-state
     * result lane. The atomic executes inline and the arm lowers in
     * tail or value position.
     */
    void multiAtomicPair(CaseE c, Alt a, OpE op, boolean tail) throws Codegen.Failure {
      StateDef def = STATE_OPS.get(op.op().name());
      if (def == null || def.results().size() != 1) {
        throw refuseDetail("bad atomic pair", op.op().name());
      }
      Rep res = def.results().get(0);
      if (a.binders() == null || a.binders().size() != 2) {
        throw new Codegen.Failure("jvmDirect: bad atomic pair binders");
      }
      List<Rep> s0 = a.binders().get(0).reps();
      if (s0 != null && !s0.isEmpty() && !(s0.size() == 1 && s0.get(0).isVoid())) {
        throw new Codegen.Failure("jvmDirect: bad atomic pair state binder");
      }
      List<Rep> s1 = a.binders().get(1).reps();
      if (s1 == null || s1.size() != 1 || !s1.get(0).equals(res)) {
        throw new Codegen.Failure("jvmDirect: bad atomic pair result binder");
      }
      stateOp(op);
      Codegen.Local resultTmp = tmp(res);
      storeLocal(resultTmp);
      String k1 = a.binders().get(1).id().key();
      Codegen.Local p1 = env.put(k1, resultTmp);
      // W29V: the atomic result lane rides laneEnv for later downcalls.
      boolean hadLane = laneEnv.containsKey(k1);
      Rep prevLane = laneEnv.put(k1, res);
      try {
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        if (hadLane) {
          laneEnv.put(k1, prevLane);
        } else {
          laneEnv.remove(k1);
        }
        if (p1 == null) {
          env.remove(k1);
        } else {
          env.put(k1, p1);
        }
      }
    }

    /**
     * w293-e05: narrow simultaneous quotRem pair, mirroring {@code
     * SizedFamily} bit-for-bit (parity with {@code $pureRec}): one signed
     * {@code ldiv} on the canonical lanes (word lanes zero-extended, so
     * the signed divide is exact), quotient narrowed to width, then
     * {@code r = x - q*y} narrowed; the narrowed quotient is congruent to
     * the true quotient mod 2^bits, so the remainder identity stays exact
     * after narrowing. The wide signed {@code MIN/-1} overflow bail does
     * not apply: the narrow eager emitter wraps that quotient through the
     * same narrowing instead of raising. The zero divisor bails to the
     * shared abort block exactly like {@code divOp}, so the eager path
     * raises and no Java {@code ArithmeticException} escapes the worker.
     */
    void narrowQuotRemPair(int bits, boolean signed, Codegen.Local x, Codegen.Local y,
        Codegen.Local r0, Codegen.Local r1) {
      loadLocal(y);
      m.cb.lconst_0();
      m.cb.lcmp();
      refAbort();
      m.cb.ifeq(abortLab);
      loadLocal(x);
      loadLocal(y);
      m.cb.ldiv();
      EmitterSupport.narrow(m.cb, bits, signed);
      storeLocal(r0);
      loadLocal(x);
      loadLocal(r0);
      loadLocal(y);
      m.cb.lmul();
      m.cb.lsub();
      EmitterSupport.narrow(m.cb, bits, signed);
      storeLocal(r1);
    }

    /**
     * Wave 34A: exact inline arithmetic for an admitted two-result
     * carry/overflow primop, mirroring the eager family emitters
     * bit-for-bit (signed overflow via the double-xor test, unsigned
     * carry/borrow via {@code Long.compareUnsigned}, the wide multiply
     * via {@code Math.unsignedMultiplyHigh} plus the truncated product;
     * {@code plusWord2#} binds the carry first and the sum second).
     */
    void multiPairPrim(CaseE c, Alt a, OpE op, boolean tail)
        throws Codegen.Failure {
      if (op.args() == null || op.args().size() != 2
          || op.resultReps() == null || op.resultReps().size() != 2) {
        throw refuseDetail("bad multi pair primop", op.op().name());
      }
      List<Rep> rep0 = a.binders().get(0).reps();
      List<Rep> rep1 = a.binders().get(1).reps();
      if (rep0 == null || rep0.size() != 1 || rep0.get(0).isVoid() || rep0.get(0).isRef()
          || rep1 == null || rep1.size() != 1 || rep1.get(0).isVoid() || rep1.get(0).isRef()) {
        throw refuseDetail("bad multi pair binders", op.op().name());
      }
      Codegen.Local x = tmp(Rep.INT);
      Codegen.Local y = tmp(Rep.INT);
      loadArg(op.args().get(0));
      storeLocal(x);
      loadArg(op.args().get(1));
      storeLocal(y);
      Codegen.Local r0 = tmp(rep0.get(0));
      Codegen.Local r1 = tmp(rep1.get(0));
      String name = op.op().name();
      switch (name) {
        case "addIntC#" -> {
          loadLocal(x);
          loadLocal(y);
          m.cb.ladd();
          storeLocal(r0);
          loadLocal(x);
          loadLocal(y);
          m.cb.lxor();
          m.cb.ldc(-1L);
          m.cb.lxor();
          loadLocal(x);
          loadLocal(r0);
          m.cb.lxor();
          m.cb.land();
          m.cb.bipush(63);
          m.cb.lushr();
          storeLocal(r1);
        }
        case "subIntC#" -> {
          loadLocal(x);
          loadLocal(y);
          m.cb.lsub();
          storeLocal(r0);
          loadLocal(x);
          loadLocal(y);
          m.cb.lxor();
          loadLocal(x);
          loadLocal(r0);
          m.cb.lxor();
          m.cb.land();
          m.cb.bipush(63);
          m.cb.lushr();
          storeLocal(r1);
        }
        case "plusWord2#" -> {
          loadLocal(x);
          loadLocal(y);
          m.cb.ladd();
          storeLocal(r1);
          loadLocal(r1);
          loadLocal(x);
          m.cb.invokestatic(CD_JLONG, "compareUnsigned", EmitterSupport.JJ_I);
          Label one = m.cb.newLabel();
          Label done = m.cb.newLabel();
          m.cb.iflt(one);
          m.cb.lconst_0();
          m.cb.goto_(done);
          m.cb.labelBinding(one);
          m.cb.lconst_1();
          m.cb.labelBinding(done);
          storeLocal(r0);
        }
        case "subWordC#" -> {
          loadLocal(x);
          loadLocal(y);
          m.cb.lsub();
          storeLocal(r0);
          loadLocal(x);
          loadLocal(y);
          m.cb.invokestatic(CD_JLONG, "compareUnsigned", EmitterSupport.JJ_I);
          Label one = m.cb.newLabel();
          Label done = m.cb.newLabel();
          m.cb.iflt(one);
          m.cb.lconst_0();
          m.cb.goto_(done);
          m.cb.labelBinding(one);
          m.cb.lconst_1();
          m.cb.labelBinding(done);
          storeLocal(r1);
        }
        case "timesWord2#" -> {
          loadLocal(x);
          loadLocal(y);
          m.cb.invokestatic(CD_MATH, "unsignedMultiplyHigh", EmitterSupport.JJ_J);
          storeLocal(r0);
          loadLocal(x);
          loadLocal(y);
          m.cb.lmul();
          storeLocal(r1);
        }
        case "addWordC#" -> {
          // w291-e08: parity with $pureRec (# low sum, carry-out #); carry
          // iff the truncated sum wrapped below its first addend.
          loadLocal(x);
          loadLocal(y);
          m.cb.ladd();
          storeLocal(r0);
          loadLocal(r0);
          loadLocal(x);
          m.cb.invokestatic(CD_JLONG, "compareUnsigned", EmitterSupport.JJ_I);
          Label one = m.cb.newLabel();
          Label done = m.cb.newLabel();
          m.cb.iflt(one);
          m.cb.lconst_0();
          m.cb.goto_(done);
          m.cb.labelBinding(one);
          m.cb.lconst_1();
          m.cb.labelBinding(done);
          storeLocal(r1);
        }
        case "quotRemInt#" -> {
          // w291-e08: one signed division plus r = x - q*y into two long
          // locals (no boxed pair). Zero divisor and MIN_VALUE/-1 bail to
          // the shared abort block (refAbort + abortLab, exactly like
          // divOp), so the eager path raises exactly.
          // w296-e01 (parity with $pureRec): y*(y+1) == 0 iff y is 0
          // or -1 (one factor is odd, so only 0/-1 vanish mod 2^64);
          // the common path pays one lcmp and the rare branch below
          // re-checks the exact zero and MIN_VALUE/-1 rows.
          loadLocal(y);
          loadLocal(y);
          m.cb.lconst_1();
          m.cb.ladd();
          m.cb.lmul();
          m.cb.lconst_0();
          m.cb.lcmp();
          Label ok = m.cb.newLabel();
          m.cb.ifne(ok);
          refAbort();
          loadLocal(y);
          m.cb.lconst_0();
          m.cb.lcmp();
          m.cb.ifeq(abortLab);
          loadLocal(x);
          m.cb.ldc(Long.MIN_VALUE);
          m.cb.lcmp();
          m.cb.ifne(ok);
          m.cb.goto_(abortLab);
          m.cb.labelBinding(ok);
          loadLocal(x);
          loadLocal(y);
          m.cb.ldiv();
          storeLocal(r0);
          loadLocal(x);
          loadLocal(r0);
          loadLocal(y);
          m.cb.lmul();
          m.cb.lsub();
          storeLocal(r1);
        }
        case "quotRemWord#" -> {
          // w291-e08: one unsigned division plus r = x - q*y (q*y <= x
          // unsigned, so the truncated product is exact). Zero divisor
          // bails to the shared abort block like divOp.
          loadLocal(y);
          m.cb.lconst_0();
          m.cb.lcmp();
          refAbort();
          m.cb.ifeq(abortLab);
          // w296-e01 (parity with $pureRec): signed fast path for
          // canonical non-negative pairs; unsigned call on slow label.
          Label slow = m.cb.newLabel();
          Label haveQ = m.cb.newLabel();
          loadLocal(y);
          m.cb.lconst_0();
          m.cb.lcmp();
          m.cb.iflt(slow);
          loadLocal(x);
          m.cb.lconst_0();
          m.cb.lcmp();
          m.cb.iflt(slow);
          loadLocal(x);
          loadLocal(y);
          m.cb.ldiv();
          m.cb.goto_(haveQ);
          m.cb.labelBinding(slow);
          loadLocal(x);
          loadLocal(y);
          m.cb.invokestatic(CD_JLONG, "divideUnsigned", EmitterSupport.JJ_J);
          m.cb.labelBinding(haveQ);
          storeLocal(r0);
          loadLocal(x);
          loadLocal(r0);
          loadLocal(y);
          m.cb.lmul();
          m.cb.lsub();
          storeLocal(r1);
        }
        // w293-e05: narrow quotRem pairs share one emission helper.
        case "quotRemInt8#" -> narrowQuotRemPair(8, true, x, y, r0, r1);
        case "quotRemInt16#" -> narrowQuotRemPair(16, true, x, y, r0, r1);
        case "quotRemInt32#" -> narrowQuotRemPair(32, true, x, y, r0, r1);
        case "quotRemWord8#" -> narrowQuotRemPair(8, false, x, y, r0, r1);
        case "quotRemWord16#" -> narrowQuotRemPair(16, false, x, y, r0, r1);
        case "quotRemWord32#" -> narrowQuotRemPair(32, false, x, y, r0, r1);
        default -> throw refuseDetail("bad multi pair primop", name);
      }
      String k0 = a.binders().get(0).id().key();
      String k1 = a.binders().get(1).id().key();
      Codegen.Local p0 = env.put(k0, r0);
      Codegen.Local p1 = env.put(k1, r1);
      // W29V: pair component lanes ride laneEnv for later downcalls.
      boolean hadLane0 = laneEnv.containsKey(k0);
      Rep prevLane0 = laneEnv.put(k0, rep0.get(0));
      boolean hadLane1 = laneEnv.containsKey(k1);
      Rep prevLane1 = laneEnv.put(k1, rep1.get(0));
      try {
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        if (hadLane0) {
          laneEnv.put(k0, prevLane0);
        } else {
          laneEnv.remove(k0);
        }
        if (hadLane1) {
          laneEnv.put(k1, prevLane1);
        } else {
          laneEnv.remove(k1);
        }
        if (p0 == null) {
          env.remove(k0);
        } else {
          env.put(k0, p0);
        }
        if (p1 == null) {
          env.remove(k1);
        } else {
          env.put(k1, p1);
        }
      }
    }

    /**
     * Wave 34A: lower a {@code (#,#)} {@code multi} case over {@code
     * integerQuotRem#} / {@code integerDivMod#} through the matching
     * {@code BigNatOps} pair helper. The helper sets the abort flag
     * itself on every refusal, so the null check returns the worker
     * dummy directly without touching the cooldown. On success the
     * {@code RetRR} fields bind into scope for the arm body.
     */
    void multiPairApp(CaseE c, Alt a, App app, boolean tail) throws Codegen.Failure {
      if (app.args() == null || app.args().size() != 2) {
        throw refuseDetail("bad multi pair call", app.fun());
      }
      for (int i = 0; i < 2; i++) {
        List<Rep> breps = a.binders().get(i).reps();
        if (breps == null || !breps.equals(List.of(Rep.LIFTED))) {
          throw refuseDetail("bad multi pair binders", app.fun());
        }
      }
      m.cb.aload(1);
      loadArg(app.args().get(0));
      loadArg(app.args().get(1));
      if ("integerQuotRem#".equals(app.fun().name())) {
        m.cb.invokestatic(CD_BIGNATOPS, "integerQuotRemDirect", MT_BIGNUM_PAIR_DIRECT);
      } else if ("integerDivMod#".equals(app.fun().name())) {
        m.cb.invokestatic(CD_BIGNATOPS, "integerDivModDirect", MT_BIGNUM_PAIR_DIRECT);
      } else {
        throw refuseDetail("bad multi pair call", app.fun());
      }
      boolean branchLive = live;
      m.cb.dup();
      Label ok = m.cb.newLabel();
      m.cb.ifnonnull(ok);
      m.cb.pop();
      returnDummy();
      bind("bignum-pair", ok, branchLive);
      m.cb.dup();
      m.cb.getfield(CD_UNBOXED_RR, "r0", CD_Object);
      Codegen.Local qLoc = tmp(Rep.LIFTED);
      storeLocal(qLoc);
      m.cb.getfield(CD_UNBOXED_RR, "r1", CD_Object);
      Codegen.Local rLoc = tmp(Rep.LIFTED);
      storeLocal(rLoc);
      String k0 = a.binders().get(0).id().key();
      String k1 = a.binders().get(1).id().key();
      Codegen.Local p0 = env.put(k0, qLoc);
      Codegen.Local p1 = env.put(k1, rLoc);
      try {
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        if (p0 == null) {
          env.remove(k0);
        } else {
          env.put(k0, p0);
        }
        if (p1 == null) {
          env.remove(k1);
        } else {
          env.put(k1, p1);
        }
      }
    }

    /**
     * W278-s2c: the single sequencing arm of a 2-3 lane unboxed-tuple
     * {@code multi} case (one {@code data} alternative over a
     * {@code (#...#)} constructor with 2-3 binders, no default), or null.
     */
    Alt multiTupleArm(CaseE c) {
      if (c.alts() == null || c.alts().size() != 1) {
        return null;
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null || a.con().name() == null
          || !a.con().name().startsWith("(#") || !a.con().name().endsWith("#)")
          || a.binders() == null || a.binders().size() < 2 || a.binders().size() > 3) {
        return null;
      }
      return a;
    }

    /**
     * W278-s2c: bind decoded word lanes into scope for a multi arm body
     * (tail or value position), restoring the previous bindings after.
     * Mirrors the multiPairPrim bind/restore discipline generalized to
     * 2-3 lanes.
     */
    void bindMultiLanesBody(Alt a, List<Rep> lanes, List<Codegen.Local> tmps, boolean tail)
        throws Codegen.Failure {
      List<String> keys = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      List<Boolean> hadLane = new ArrayList<>();
      List<Rep> prevLane = new ArrayList<>();
      try {
        for (int i = 0; i < lanes.size(); i++) {
          String k = a.binders().get(i).id().key();
          keys.add(k);
          prevs.add(env.put(k, tmps.get(i)));
          hadLane.add(laneEnv.containsKey(k));
          prevLane.add(laneEnv.put(k, lanes.get(i)));
        }
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        for (int i = keys.size() - 1; i >= 0; i--) {
          String k = keys.get(i);
          if (hadLane.get(i)) {
            laneEnv.put(k, prevLane.get(i));
          } else {
            laneEnv.remove(k);
          }
          if (prevs.get(i) == null) {
            env.remove(k);
          } else {
            env.put(k, prevs.get(i));
          }
        }
        // w287-e03: lane temps and body temps die with the arm (value on
        // the stack or a terminal transfer); sequential multi-cases in
        // one loop body reuse their slots (see Note [Worker Sibling-Arm
        // Slot Rewind]).
        rewindAfterTemps(tmps);
      }
    }

    /** W278-s2c: validate one arm binder against its declared word lane. */
    Rep multiBinderRep(Alt a, int i, Rep lane) throws Codegen.Failure {
      List<Rep> breps = a.binders().get(i).reps();
      if (breps == null || breps.size() != 1 || breps.get(0).isVoid() || breps.get(0).isRef()
          || (!breps.get(0).equals(lane) && !Admission.sameWordLane(breps.get(0), lane))) {
        throw refuseDetail("bad multi worker binder", a.binders().get(i).id());
      }
      return breps.get(0);
    }

    /**
     * W278-s2c: lower a {@code multi} case over a sibling multi-lane
     * {@code $jvmDirect} worker call: invoke the worker with the usual
     * fuel/depth guards, propagate its abort flag, then extract the
     * carrier {@code w0..} fields into locals and bind the arm binders.
     * On abort the carrier is null and {@code flagPropagate} has already
     * unwound, so field extraction never touches it.
     */
    void multiWorkerApp(CaseE c, Alt a, JRecTarget t, App app, boolean tail)
        throws Codegen.Failure {
      List<Rep> lanes = t.resultLanes();
      if (!t.recursive() || a.binders().size() != lanes.size()) {
        throw refuseDetail("bad multi worker call", app.fun());
      }
      List<Rep> binderReps = new ArrayList<>();
      for (int i = 0; i < lanes.size(); i++) {
        binderReps.add(multiBinderRep(a, i, lanes.get(i)));
      }
      fuelQuantum();
      depthCheck();
      m.cb.aload(0);
      m.cb.aload(1);
      loadCallArgs(t, app);
      m.cb.iload(rec.depth().slot());
      EmitterSupport.pushInt(m.cb, 1);
      m.cb.isub();
      m.cb.invokevirtual(ctx.thisClass(), t.method(),
          jvmDirectMt(t.callParams(), t.resultRep(), lanes));
      flagPropagate(Rep.LIFTED);
      Codegen.Local carrier = tmp(Rep.LIFTED);
      storeLocal(carrier);
      ClassDesc carrierClass = carrierClass(lanes);
      if (carrierClass == null) {
        throw refuseDetail("bad multi worker carrier", app.fun());
      }
      List<Codegen.Local> tmps = new ArrayList<>();
      for (int i = 0; i < lanes.size(); i++) {
        loadLocal(carrier);
        m.cb.getfield(carrierClass, "w" + i, CD_long);
        Codegen.Local tmp = tmp(binderReps.get(i));
        storeLocal(tmp);
        tmps.add(tmp);
      }
      bindMultiLanesBody(a, binderReps, tmps, tail);
    }

    /**
     * W278-s2c: lower a {@code multi} case over a literal unboxed-tuple
     * scrutinee: load each non-void argument into a word temporary and
     * bind the arm binders. No carrier and no constructor allocation.
     */
    void multiConTuple(CaseE c, Alt a, ConE sc, boolean tail) throws Codegen.Failure {
      List<Arg> vals = new ArrayList<>();
      for (Arg arg : sc.args()) {
        if (!argIsVoidE(arg)) {
          vals.add(arg);
        }
      }
      if (vals.size() != a.binders().size() || vals.size() < 2 || vals.size() > 3) {
        throw refuseDetail("bad multi tuple scrutinee", sc.con());
      }
      List<Rep> binderReps = new ArrayList<>();
      List<Codegen.Local> tmps = new ArrayList<>();
      for (int i = 0; i < vals.size(); i++) {
        List<Rep> breps = a.binders().get(i).reps();
        if (breps == null || breps.size() != 1 || breps.get(0).isVoid() || breps.get(0).isRef()) {
          throw refuseDetail("bad multi tuple binder", a.binders().get(i).id());
        }
        binderReps.add(breps.get(0));
        Codegen.Local tmp = tmp(breps.get(0));
        loadArg(vals.get(i));
        storeLocal(tmp);
        tmps.add(tmp);
      }
      bindMultiLanesBody(a, binderReps, tmps, tail);
    }

    /**
     * W24b: sequence one stateful primop through its {@code multi} case.
     * The primop executes inline (statement or single value); result
     * components bind to fresh temps (plus the case binder for
     * single-result ops) and the arm runs straight-line with no dispatch.
     * The emitter guarantees the single-arm shape; anything else fails
     * loudly instead of mis-sequencing state.
     */
    void multi(CaseE c, boolean tail) throws Codegen.Failure {
      // W278-s2c: scalarized strict-product consumption: a multi case
      // over a sibling multi-lane worker call extracts the carrier
      // fields into locals (no boxed Con product crosses the call), and
      // a multi case over a literal tuple scrutinee loads its arguments
      // directly (no carrier at all).
      Alt tupleArm = multiTupleArm(c);
      if (tupleArm != null && c.scrut() instanceof ConE sc && ctx.isTupleCon(sc.con().key())) {
        multiConTuple(c, tupleArm, sc, tail);
        return;
      }
      if (tupleArm != null && c.scrut() instanceof App app && !isBignumPairCall(app.fun())) {
        String callee = ctx.resolveKey(app.fun().key());
        JRecTarget t = ctx.recTarget(callee);
        if (t != null && isMultiLanes(t.resultLanes())) {
          multiWorkerApp(c, tupleArm, t, app, tail);
          return;
        }
        if (ctx.isKnownFunction(callee)) {
          deoptCall(app);
          return;
        }
      }
      // Wave 34A: two-result (#,#) multi cases (carry/overflow primops and
      // BigNatOps pair workers) bind both components and lower the arm.
      Alt pair = pairMultiArm(c);
      if (pair != null) {
        multiPair(c, pair, tail);
        return;
      }
      if (!(c.scrut() instanceof OpE op)) {
        throw new Codegen.Failure("jvmDirect: multi case needs an op scrutinee");
      }
      // W29G: pure ThreadId# foreign reads sequence through a multi case
      // over MkSolo# with the scalar result lane bound to the single arm.
      if (isThreadForeignOp(op)) {
        threadMulti(c, op, tail);
        return;
      }
      // W29V: admitted unsafe-scalar C downcalls sequence through a
      // multi case over MkSolo# (scalar result) or (##) (void result).
      if (isDirectUserUnsafeForeignOp(op)) {
        if (op.resultReps() != null && !op.resultReps().isEmpty()) {
          userForeignMulti(c, op, tail);
        } else {
          userForeignVoidMulti(c, op, tail);
        }
        return;
      }
      // W257-01: advisory GC hooks and void Pixel deopt edges
      // sequence through (##); single-result deopt edges through
      // MkSolo# (the emitter aborts before the site in both).
      if (op.op() != null && "foreign".equals(op.op().k())) {
        if (isW257GcOp(op)
            || (isW257DeoptForeignOp(op)
                && op.resultReps() != null && op.resultReps().isEmpty())) {
          pixelVoidMulti(c, op, tail);
          return;
        }
        // W258-05: __hscore_set_errno sequences through (##) into the
        // RtsErrorAndMonadOps leg (Scan admitted the shape above).
        if (isW258SetErrnoOp(op, this::foreignArgRep)) {
          pixelSetErrnoMulti(c, op, tail);
          return;
        }
        // W259: pinned void legs sequence through (##) into the
        // MallocOps/PosixFdOps legs; single-result legs through
        // MkSolo#; the OFD-lock deopt edge aborts before the site
        // (Scan admitted every shape above).
        if (isW259VoidMultiOp(op, this::foreignArgRep)) {
          w259VoidMulti(c, op, tail);
          return;
        }
        if (isW259ValueMultiOp(op, this::foreignArgRep)) {
          w259ValueMulti(c, op, tail);
          return;
        }
        if (isW259FcntlOfdLockOp(op, this::foreignArgRep)) {
          w259OfdMulti(c, op, tail);
          return;
        }
        if (isW257DeoptForeignOp(op)) {
          pixelDeoptMulti(c, op, tail);
          return;
        }
        throw refuseDetail("multi case over", op.op().name());
      }
      if (!"primop".equals(op.op().k())) {
        throw new Codegen.Failure("jvmDirect: multi case needs a primop scrutinee");
      }
      // W28G: touch# sequences through a multi case with no results.
      if (isTouchOp(op.op().name())) {
        touchMulti(c, op, tail);
        return;
      }
      StateDef def = STATE_OPS.get(op.op().name());
      if (def == null) {
        throw refuseDetail("multi case over", op.op().name());
      }
      if (c.alts() == null || c.alts().size() != 1) {
        throw new Codegen.Failure("jvmDirect: multi case needs one arm");
      }
      Alt a = c.alts().get(0);
      if (!"data".equals(a.c()) || a.con() == null
          || !isStateCon(a.con().name())) {
        throw new Codegen.Failure("jvmDirect: bad multi alternative");
      }
      if (a.binders() == null || a.binders().size() != def.results().size()) {
        throw new Codegen.Failure("jvmDirect: bad multi binders");
      }
      stateOp(op);
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      // W29V: arm/case result lanes ride laneEnv for later downcalls.
      List<String> laneAdded = new ArrayList<>();
      List<Rep> lanePrevs = new ArrayList<>();
      List<Codegen.Local> resultTmps = new ArrayList<>();
      for (int i = 0; i < def.results().size(); i++) {
        Codegen.Local t = tmp(def.results().get(i));
        storeLocal(t);
        resultTmps.add(t);
        added.add(a.binders().get(i).id().key());
        prevs.add(env.put(a.binders().get(i).id().key(), t));
        putLane(a.binders().get(i).id().key(), def.results().get(i), laneAdded, lanePrevs);
      }
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid() && !def.results().isEmpty()) {
        Codegen.Local t = tmp(def.results().get(0));
        loadLocal(resultTmps.get(0));
        storeLocal(t);
        added.add(c.binder().id().key());
        prevs.add(env.put(c.binder().id().key(), t));
        putLane(c.binder().id().key(), def.results().get(0), laneAdded, lanePrevs);
      }
      try {
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        restoreLanes(laneAdded, lanePrevs);
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
        // w287-e03: result temps (plus the case-binder copy above) and
        // body temps die with the arm; the next sequential multi-case in
        // the loop body reuses their slots (see Note [Worker Sibling-Arm
        // Slot Rewind]).
        rewindAfterTemps(resultTmps);
      }
    }

    /** W24: bit-manipulation primops, mirroring WordFamily bit-for-bit. */
    void bitOp(OpE op, SDef def) throws Codegen.Failure {
      String name = op.op().name();
      int bits = switch (name) {
        case "popCnt#", "clz#", "ctz#", "byteSwap#", "bitReverse#" -> 64;
        case "popCnt8#", "clz8#", "ctz8#", "byteSwap16#", "bitReverse8#" -> 8;
        case "popCnt16#", "clz16#", "ctz16#", "bitReverse16#" -> 16;
        case "popCnt32#", "clz32#", "ctz32#", "byteSwap32#", "bitReverse32#" -> 32;
        default -> throw refuseBadPrimop(name);
      };
      loadArg(op.args().get(0));
      if (name.startsWith("popCnt")) {
        narrow(bits);
        m.cb.invokestatic(CD_JLONG, "bitCount", MT_J_LONG_INT);
        m.cb.i2l();
      } else if (name.startsWith("clz") || name.startsWith("ctz")) {
        boolean leading = name.startsWith("clz");
        if (bits == 64) {
          m.cb.invokestatic(CD_JLONG,
              leading ? "numberOfLeadingZeros" : "numberOfTrailingZeros", MT_J_LONG_INT);
          m.cb.i2l();
        } else {
          narrow(bits);
          if (!leading) {
            EmitterSupport.pushLong(m.cb, 1L << bits);
            m.cb.lor();
          }
          m.cb.invokestatic(CD_JLONG,
              leading ? "numberOfLeadingZeros" : "numberOfTrailingZeros", MT_J_LONG_INT);
          if (leading) {
            m.cb.bipush(64 - bits);
            m.cb.isub();
          }
          m.cb.i2l();
        }
      } else if (name.startsWith("byteSwap")) {
        m.cb.invokestatic(CD_JLONG, "reverseBytes", MT_J_LONG_LONG);
        if (bits < 64) {
          m.cb.bipush(64 - bits);
          m.cb.lushr();
        }
      } else if (name.startsWith("bitReverse")) {
        m.cb.invokestatic(CD_JLONG, "reverse", MT_J_LONG_LONG);
        if (bits < 64) {
          m.cb.bipush(64 - bits);
          m.cb.lushr();
        }
      } else {
        throw refuseBadPrimop(name);
      }
    }

    /** W24: re-establish the canonical form of a narrow word-lane value. */
    void narrow(int bits) {
      if (bits == 64) {
        return;
      }
      EmitterSupport.pushLong(m.cb, (1L << bits) - 1);
      m.cb.land();
    }

    void cmpBranch(String name) throws Codegen.Failure {
      // W24c: both joins are targeted from the live-or-dead branch
      // above, so they take the branch point's liveness.
      boolean branchLive = live;
      Label isTrue = m.cb.newLabel();
      Label end = m.cb.newLabel();
      switch (name) {
        // W28E: equality is sign-insensitive, so Char#/Word#/Word64#
        // equality reuses the signed lcmp path; ordering on unsigned lanes
        // arrives via Long.compareUnsigned (UCMP arm above) and branches
        // identically. Int64# ordering is signed (lcmp).
        case "==#", "eqChar#", "eqWord#", "eqInt64#", "eqWord64#" -> m.cb.ifeq(isTrue);
        case "=#", "/=#", "neChar#", "neWord#", "neInt64#", "neWord64#" -> m.cb.ifne(isTrue);
        case "<#", "ltInt64#", "ltChar#", "ltWord#", "ltWord64#" -> m.cb.iflt(isTrue);
        case "<=#", "leInt64#", "leChar#", "leWord#", "leWord64#" -> m.cb.ifle(isTrue);
        // W24b: the caller emits lcmp for every signed comparison, so the
        // 64-bit signed lane branches identically to the 32-bit one.
        case ">#", "gtInt64#", "gtChar#", "gtWord#", "gtWord64#" -> m.cb.ifgt(isTrue);
        case ">=#", "geInt64#", "geChar#", "geWord#", "geWord64#" -> m.cb.ifge(isTrue);
        default -> throw refuseDetail("bad comparison", name);
      }
      // Canonical comparison-tail constants (Wave 43 slice 22): the
      // single-byte lconst_0/lconst_1 push the identical 0L/1L with no
      // constant-pool entry, matching the reference EmitterSupport.compare
      // tail bit-for-bit on every comparison lane (no lane, name, or
      // workload constant participates).
      m.cb.lconst_0();
      m.cb.goto_(end);
      terminal();
      bind("cmp-true", isTrue, branchLive);
      m.cb.lconst_1();
      bind("cmp-end", end, branchLive);
    }

    /** Bind {@code key}, run the body, and restore any shadowed binding. */
    void scoped(String key, Codegen.Local l, Body body) throws Codegen.Failure {
      Codegen.Local prev = env.put(key, l);
      try {
        body.run();
      } finally {
        if (prev == null) {
          env.remove(key);
        } else {
          env.put(key, prev);
        }
      }
    }

    /**
     * W29V: record a body-bound temp's true lane for {@link #foreignArgRep}
     * (which Scan already admitted through its scope). The lane lists
     * parallel the {@code added}/{@code prevs} env lists; callers restore
     * with {@link #restoreLanes} in the same {@code finally} that
     * restores {@code env}. Void lanes are never recorded; misses stay
     * fail-closed.
     */
    void putLane(String key, Rep rep, List<String> laneAdded, List<Rep> lanePrevs) {
      if (rep == null || rep.isVoid()) {
        return;
      }
      laneAdded.add(key);
      lanePrevs.add(laneEnv.put(key, rep));
    }

    /** W29V: restore {@link #laneEnv} entries saved by {@link #putLane}. */
    void restoreLanes(List<String> laneAdded, List<Rep> lanePrevs) {
      for (int i = 0; i < laneAdded.size(); i++) {
        if (lanePrevs.get(i) == null) {
          laneEnv.remove(laneAdded.get(i));
        } else {
          laneEnv.put(laneAdded.get(i), lanePrevs.get(i));
        }
      }
    }

    /**
     * W29V: {@link #scoped} plus the temp's true lane, for case binders
     * whose value can flow into a later downcall argument in the same
     * body (e.g. {@code case $sat = primop(...) of ...; ... f($sat)}).
     */
    void scopedLane(String key, Codegen.Local l, Rep rep, Body body)
        throws Codegen.Failure {
      Codegen.Local prev = env.put(key, l);
      boolean record = rep != null && !rep.isVoid();
      boolean hadLane = record && laneEnv.containsKey(key);
      Rep prevLane = record ? laneEnv.put(key, rep) : null;
      try {
        body.run();
      } finally {
        if (prev == null) {
          env.remove(key);
        } else {
          env.put(key, prev);
        }
        if (record) {
          if (hadLane) {
            laneEnv.put(key, prevLane);
          } else {
            laneEnv.remove(key);
          }
        }
      }
    }

    interface Body {
      void run() throws Codegen.Failure;
    }

    /**
     * Wave 34A: whether {@code l} is a tail-only non-recursive {@code
     * let-no-escape} {@code jumped-to} join that can be lowered as an
     * in-method {@link Label} basic block (see {@link #emitInlineJoinLet})
     * instead of an out-of-line {@code jd*$jvmDirect} worker call. Every
     * free occurrence of the join name inside {@code l.body()} must be a
     * saturated tail-position call (see {@link #isTailOnlyJoinIn}); the
     * join result lane must match the enclosing worker result lane
     * exactly, and every formal must ride an admitted lane. Anything else
     * stays out-of-line (a missed optimization, never a miscompile).
     */
    boolean canInlineTailJoin(LetE l, Bind jb, Closure jc) {
      if (l.rec() || !l.noEscape() || l.binds() == null || l.binds().size() != 1) {
        return false;
      }
      if (!"jumped-to".equals(jc.update())) {
        return false;
      }
      String liftedKey = ctx.resolveKey(jb.binder().id().key());
      JRecTarget t = ctx.recTarget(liftedKey);
      if (t == null || t.resultRep() == null || t.resultRep().isVoid()) {
        return false;
      }
      // W278-s2c: inline joins keep the legacy single-lane jump; a
      // multi-lane join target stays a real worker call.
      if (isMultiLanes(t.resultLanes())) {
        return false;
      }
      if (t.resultRep().isRef() == rec.wordResult()) {
        return false;
      }
      if (jc.args() != null) {
        for (Binder fb : jc.args()) {
          if (isVoidFormal(fb)) {
            continue;
          }
          if (fb.reps() == null || fb.reps().size() != 1
              || !isAdmittedLane(fb.reps().get(0))) {
            return false;
          }
        }
      }
      int arity = jc.args() == null ? 0 : jc.args().size();
      return isTailOnlyJoinIn(l.body(), jb.binder().id().key(), arity, true);
    }

    /**
     * Wave 34A: cheap shape pre-check for a nested join closure (see the
     * {@code LetE} branch of {@link #isTailOnlyJoinIn}): whether {@code
     * inner} could itself lower inline. The caller additionally runs the
     * full {@link #canInlineTailJoin} to decide the branch exactly.
     */
    boolean canInlineTailJoinClosureOnly(LetE inner, Bind ib, Closure ic) {
      return !inner.rec() && inner.noEscape() && inner.binds() != null
          && inner.binds().size() == 1 && "jumped-to".equals(ic.update());
    }

    /**
     * Wave 34A: whether every free occurrence of {@code jKey} inside
     * {@code e} is a saturated tail-position call {@code App(j, args)}
     * with {@code args.size() == arity}. Value occurrences (constructor
     * and primop arguments, scrutinees, out-of-line closure bodies)
     * refuse, so the join can only ever be entered by an in-method jump.
     */
    boolean isTailOnlyJoinIn(Expr e, String jKey, int arity, boolean inTail) {
      if (e instanceof App a) {
        if (argsMentionKey(a.args(), jKey)) {
          return false;
        }
        if (a.fun() != null && a.fun().key().equals(jKey)) {
          return inTail && a.args() != null && a.args().size() == arity;
        }
        return true;
      }
      if (e instanceof ConE ce) {
        return !argsMentionKey(ce.args(), jKey);
      }
      if (e instanceof OpE o) {
        return !argsMentionKey(o.args(), jKey);
      }
      if (e instanceof LitE) {
        return true;
      }
      if (e instanceof TickE t) {
        return isTailOnlyJoinIn(t.body(), jKey, arity, inTail);
      }
      if (e instanceof CaseE c) {
        if (exprMentionsKey(c.scrut(), jKey)) {
          return false;
        }
        if (c.altType() != null && "multi".equals(c.altType().t())) {
          if (c.alts() == null) {
            return true;
          }
          for (Alt a : c.alts()) {
            if (binderShadows(c.binder(), jKey) || bindersShadow(a.binders(), jKey)) {
              continue;
            }
            if (!isTailOnlyJoinIn(a.rhs(), jKey, arity, inTail)) {
              return false;
            }
          }
          return true;
        }
        if (binderShadows(c.binder(), jKey)) {
          return true;
        }
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            if (bindersShadow(a.binders(), jKey)) {
              continue;
            }
            if (!isTailOnlyJoinIn(a.rhs(), jKey, arity, inTail)) {
              return false;
            }
          }
        }
        return true;
      }
      if (e instanceof LetE inner) {
        if (inner.binds() == null) {
          return isTailOnlyJoinIn(inner.body(), jKey, arity, inTail);
        }
        if (inner.rec() && bindsShadow(inner.binds(), jKey)) {
          return true;
        }
        for (Bind ib : inner.binds()) {
          if (ib.rhs() instanceof ConRhs cr) {
            if (argsMentionKey(cr.args(), jKey)) {
              return false;
            }
          } else if (ib.rhs() instanceof Closure ic) {
            if (inTail && canInlineTailJoinClosureOnly(inner, ib, ic)
                && canInlineTailJoin(inner, ib, ic)) {
              if (!bindersShadow(ic.args(), jKey)
                  && !isTailOnlyJoinIn(ic.body(), jKey, arity, true)) {
                return false;
              }
            } else if (occursFreeInClosure(ic, jKey)) {
              return false;
            }
          }
        }
        if (!inner.rec() && bindsShadow(inner.binds(), jKey)) {
          return true;
        }
        return isTailOnlyJoinIn(inner.body(), jKey, arity, inTail);
      }
      return false;
    }

    /** Wave 34A: whether any argument names {@code key}. */
    static boolean argsMentionKey(List<Arg> args, String key) {
      if (args == null || key == null) {
        return false;
      }
      for (Arg a : args) {
        if (a instanceof VarArg va && va.id() != null && key.equals(va.id().key())) {
          return true;
        }
      }
      return false;
    }

    /** Wave 34A: whether {@code key} occurs free anywhere inside {@code e}. */
    boolean exprMentionsKey(Expr e, String key) {
      if (e == null || key == null) {
        return false;
      }
      return mentionsKey(e, key, new HashSet<>());
    }

    /**
     * Wave 34A: scope-aware free-occurrence check covering every JSTG
     * form, including constructor RHS arguments and closure free lists
     * (which the W28F-3E probe does not scan).
     */
    boolean mentionsKey(Expr e, String key, Set<String> bound) {
      if (e == null) {
        return false;
      }
      if (e instanceof App a) {
        if (a.fun() != null && !bound.contains(a.fun().key())
            && a.fun().key().equals(key)) {
          return true;
        }
        if (a.args() != null) {
          for (Arg x : a.args()) {
            if (x instanceof VarArg v && v.id() != null && !bound.contains(v.id().key())
                && v.id().key().equals(key)) {
              return true;
            }
          }
        }
        return false;
      }
      if (e instanceof ConE ce) {
        if (ce.args() != null) {
          for (Arg x : ce.args()) {
            if (x instanceof VarArg v && v.id() != null && !bound.contains(v.id().key())
                && v.id().key().equals(key)) {
              return true;
            }
          }
        }
        return false;
      }
      if (e instanceof OpE o) {
        if (o.args() != null) {
          for (Arg x : o.args()) {
            if (x instanceof VarArg v && v.id() != null && !bound.contains(v.id().key())
                && v.id().key().equals(key)) {
              return true;
            }
          }
        }
        return false;
      }
      if (e instanceof LitE) {
        return false;
      }
      if (e instanceof TickE t) {
        return mentionsKey(t.body(), key, bound);
      }
      if (e instanceof CaseE c) {
        if (mentionsKey(c.scrut(), key, bound)) {
          return true;
        }
        Set<String> inner = new HashSet<>(bound);
        if (c.binder() != null && c.binder().id() != null) {
          inner.add(c.binder().id().key());
        }
        if (c.alts() != null) {
          for (Alt al : c.alts()) {
            Set<String> alt = new HashSet<>(inner);
            if (al.binders() != null) {
              for (Binder b : al.binders()) {
                if (b != null && b.id() != null) {
                  alt.add(b.id().key());
                }
              }
            }
            if (mentionsKey(al.rhs(), key, alt)) {
              return true;
            }
          }
        }
        return false;
      }
      if (e instanceof LetE le) {
        Set<String> rhsScope = new HashSet<>(bound);
        if (le.rec() && le.binds() != null) {
          for (Bind b : le.binds()) {
            if (b != null && b.binder() != null && b.binder().id() != null) {
              rhsScope.add(b.binder().id().key());
            }
          }
        }
        if (le.binds() != null) {
          for (Bind b : le.binds()) {
            if (b == null || b.rhs() == null) {
              continue;
            }
            if (b.rhs() instanceof ConRhs cr) {
              if (cr.args() != null) {
                for (Arg x : cr.args()) {
                  if (x instanceof VarArg v && v.id() != null
                      && !rhsScope.contains(v.id().key())
                      && v.id().key().equals(key)) {
                    return true;
                  }
                }
              }
            } else if (b.rhs() instanceof Closure cl) {
              if (cl.free() != null) {
                for (Ident fi : cl.free()) {
                  if (fi != null && !rhsScope.contains(fi.key())
                      && fi.key().equals(key)) {
                    return true;
                  }
                }
              }
              Set<String> inner = new HashSet<>(rhsScope);
              if (cl.args() != null) {
                for (Binder a : cl.args()) {
                  if (a != null && a.id() != null) {
                    inner.add(a.id().key());
                  }
                }
              }
              if (mentionsKey(cl.body(), key, inner)) {
                return true;
              }
            }
          }
        }
        Set<String> bodyScope = new HashSet<>(bound);
        if (le.binds() != null) {
          for (Bind b : le.binds()) {
            if (b != null && b.binder() != null && b.binder().id() != null) {
              bodyScope.add(b.binder().id().key());
            }
          }
        }
        return mentionsKey(le.body(), key, bodyScope);
      }
      return false;
    }

    /** Wave 34A: whether binder {@code b} shadows {@code key}. */
    static boolean binderShadows(Binder b, String key) {
      return b != null && b.id() != null && key != null && key.equals(b.id().key());
    }

    /** Wave 34A: whether any binder in {@code binders} shadows {@code key}. */
    static boolean bindersShadow(List<Binder> binders, String key) {
      if (binders == null || key == null) {
        return false;
      }
      for (Binder b : binders) {
        if (binderShadows(b, key)) {
          return true;
        }
      }
      return false;
    }

    /** Wave 34A: whether any bind in {@code binds} shadows {@code key}. */
    static boolean bindsShadow(List<Bind> binds, String key) {
      if (binds == null || key == null) {
        return false;
      }
      for (Bind b : binds) {
        if (b != null && binderShadows(b.binder(), key)) {
          return true;
        }
      }
      return false;
    }

    /** Wave 34A: whether {@code key} occurs free inside closure {@code ic}. */
    boolean occursFreeInClosure(Closure ic, String key) {
      if (ic == null || key == null) {
        return false;
      }
      if (ic.free() != null) {
        for (Ident fi : ic.free()) {
          if (fi != null && key.equals(fi.key())) {
            return true;
          }
        }
      }
      Set<String> bound = new HashSet<>();
      if (ic.args() != null) {
        for (Binder a : ic.args()) {
          if (a != null && a.id() != null) {
            bound.add(a.id().key());
          }
        }
      }
      return mentionsKey(ic.body(), key, bound);
    }

    /**
     * Wave 34A: lower a tail-only join (see {@link #canInlineTailJoin}) as
     * an in-method label basic block. The join formals ride fresh locals
     * initialized before branching (so the verifier sees them initialized
     * on every {@code StackMapTable} path); {@code l.body()} emits in
     * tail position with jumps routed to the label; then the label binds
     * and the join body emits in tail position with the formals in scope.
     * When no live path jumps, the label stays unbound and the region
     * unwinds with {@link DeadCode} (W24c dead-label cleanliness).
     */
    void emitInlineJoinLet(LetE l, Bind jb, Closure jc) throws Codegen.Failure {
      List<Rep> jReps = new ArrayList<>();
      List<Codegen.Local> jFormals = new ArrayList<>();
      if (jc.args() != null) {
        for (Binder fb : jc.args()) {
          if (isVoidFormal(fb)) {
            jReps.add(Rep.VOID);
            jFormals.add(null);
            continue;
          }
          Rep r = fb.reps().get(0);
          Codegen.Local loc = tmp(r);
          if (r.isRef()) {
            m.cb.aconst_null();
            m.cb.astore(loc.slot());
          } else if (r.kind() == Rep.Kind.DOUBLE) {
            m.cb.dconst_0();
            m.cb.dstore(loc.slot());
          } else if (r.kind() == Rep.Kind.FLOAT) {
            m.cb.fconst_0();
            m.cb.fstore(loc.slot());
          } else {
            m.cb.lconst_0();
            m.cb.lstore(loc.slot());
          }
          jReps.add(r);
          jFormals.add(loc);
        }
      }
      InlineJoin ij = new InlineJoin(m.cb.newLabel(), List.copyOf(jReps), jFormals);
      String jKey = jb.binder().id().key();
      InlineJoin prevJoin = inlineJoins.put(jKey, ij);
      try {
        try {
          tail(l.body());
        } catch (DeadCode d) {
          // Expected: tail(l.body()) terminates on every path.
        }
      } finally {
        if (prevJoin == null) {
          inlineJoins.remove(jKey);
        } else {
          inlineJoins.put(jKey, prevJoin);
        }
      }
      if (!ij.jumped) {
        throw new DeadCode();
      }
      bindJoin("inline-join", ij.label, true);
      depthProven = ij.allDepthProven;
      List<String> keys = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      List<Codegen.Local> wordPrevs = new ArrayList<>();
      // W29V: join-formal lanes ride laneEnv for later downcalls.
      List<String> laneAdded = new ArrayList<>();
      List<Rep> lanePrevs = new ArrayList<>();
      if (jc.args() != null) {
        for (int i = 0; i < jc.args().size(); i++) {
          Binder fb = jc.args().get(i);
          if (isVoidFormal(fb)) {
            continue;
          }
          String key = fb.id().key();
          keys.add(key);
          prevs.add(env.put(key, ij.formals().get(i)));
          wordPrevs.add(isWordEnv.remove(key));
          putLane(key, fb.reps().get(0), laneAdded, lanePrevs);
        }
      }
      try {
        tail(jc.body());
      } finally {
        restoreLanes(laneAdded, lanePrevs);
        for (int i = 0; i < keys.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(keys.get(i));
          } else {
            env.put(keys.get(i), prevs.get(i));
          }
          Codegen.Local wp = wordPrevs.get(i);
          if (wp == null) {
            isWordEnv.remove(keys.get(i));
          } else {
            isWordEnv.put(keys.get(i), wp);
          }
        }
      }
    }

    /**
     * Wave 34A: forward jump to an in-method join (see {@link
     * #emitInlineJoinLet}). Actuals copy into the join formals in
     * parallel (self-moves elide exactly like self-tail backedges; only
     * clobbered sources ride staging temporaries, see Note [Compact
     * $jvmDirect backedge guards]). No {@code fuelQuantum()} or {@code
     * depthCheck()}: the jump is an acyclic forward edge inside one
     * activation, and the enclosing loop's self-tail backedge already
     * polls once per iteration.
     */
    void jumpInlineJoin(InlineJoin ij, App app) throws Codegen.Failure {
      if (app.args() == null || app.args().size() != ij.formalReps().size()) {
        throw refuseDetail("inline join arity mismatch calling", app.fun());
      }
      // w290-e01: prefix rule (See Note [Prefix-ordered parallel
      // copy]): only sources clobbered by an EARLIER write-back ride
      // staging temporaries at this jump site as well.
      Set<Integer> storedEarlier = new HashSet<>();
      List<Codegen.Local> tmps = new ArrayList<>();
      List<Boolean> skip = new ArrayList<>();
      for (int i = 0; i < ij.formalReps().size(); i++) {
        Rep r = ij.formalReps().get(i);
        if (r.isVoid() || ij.formals().get(i) == null) {
          tmps.add(null);
          skip.add(true);
          continue;
        }
        if (isSelfLocal(app.args().get(i), ij.formals().get(i))) {
          tmps.add(null);
          skip.add(true);
          continue;
        }
        skip.add(false);
        boolean staged = needsStagingTmp(app.args().get(i), storedEarlier);
        storedEarlier.add(ij.formals().get(i).slot());
        if (!staged) {
          tmps.add(null);
          continue;
        }
        Codegen.Local tmp = stagingTmp(ij.formals().get(i).slot(), r);
        loadArg(app.args().get(i));
        storeLocal(tmp);
        tmps.add(tmp);
      }
      if (live) {
        ij.jumped = true;
        ij.allDepthProven &= depthProven;
        emitParallelWriteback(app.args(), ij.formals(), tmps, skip, 0);
        m.cb.goto_(ij.label);
        terminal();
      }
      throw new DeadCode();
    }

    /**
     * W34B: whether a let-bound closure is an admitted speculative
     * subterm thunk rather than a lambda-lifted worker: a zero-argument
     * {@code updatable} closure over a single {@code LIFTED} result whose
     * binding-site name resolves to itself (lifted workers resolve to
     * their synthetic worker key through the target map). The analysis
     * ({@code Scan}) admits exactly these bindings, so emission sees
     * them only in admitted workers.
     */
    boolean isSpeculativeThunkBind(Bind b, Closure tc) {
      if (tc.args() != null && !tc.args().isEmpty()) {
        return false;
      }
      if (!"updatable".equals(tc.update())) {
        return false;
      }
      if (b.binder().reps() == null || !b.binder().reps().equals(List.of(Rep.LIFTED))) {
        return false;
      }
      return ctx.resolveKey(b.binder().id().key()).equals(b.binder().id().key());
    }

    void let(LetE l, boolean tail) throws Codegen.Failure {
      if (tail && !l.rec() && l.noEscape() && l.binds() != null && l.binds().size() == 1
          && l.binds().get(0).rhs() instanceof Closure jc
          && canInlineTailJoin(l, l.binds().get(0), jc)) {
        emitInlineJoinLet(l, l.binds().get(0), jc);
        return;
      }
      List<String> keys = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      List<Codegen.Local> wordPrevs = new ArrayList<>();
      // W29V: let-temp lanes ride laneEnv for later downcalls.
      List<String> laneAdded = new ArrayList<>();
      List<Rep> lanePrevs = new ArrayList<>();
      // W275 knot-tying: in a recursive group, pre-register one
      // Thunk.linkHolder() per constructor binder before emitting any
      // member, mirroring Codegen's phased letrec allocation. A
      // self/back-edge argument then loads the live holder (never an
      // absent local / null static); each Con publishes into its
      // holder below, sealing the back-edge as an indirection the
      // forcing machine (and peek-abort fallback) resolves safely.
      Map<String, Codegen.Local> knotHolders = new HashMap<>();
      if (l.rec()) {
        for (var b : l.binds()) {
          if (b.rhs() instanceof ConRhs
              && b.binder().reps() != null && b.binder().reps().size() == 1
              && !b.binder().reps().get(0).isVoid()
              && b.binder().reps().get(0).isRef()) {
            Codegen.Local holder = tmp(Rep.LIFTED);
            m.cb.invokestatic(CD_THUNK, "linkHolder", MT_THUNK_LINK_HOLDER);
            storeLocal(holder);
            String key = b.binder().id().key();
            knotHolders.put(key, holder);
            keys.add(key);
            prevs.add(env.put(key, holder));
            wordPrevs.add(isWordEnv.put(key, null));
            putLane(key, b.binder().reps().get(0), laneAdded, lanePrevs);
          }
        }
      }
      for (var b : l.binds()) {
        if (b.rhs() instanceof ConRhs cr) {
          Codegen.Local knotHolder = knotHolders.get(b.binder().id().key());
          if (knotHolder != null) {
            con(cr.con().key(), cr.args());
            Codegen.Local t = tmp(b.binder().reps().get(0));
            storeLocal(t);
            loadLocal(knotHolder);
            loadLocal(t);
            m.cb.invokevirtual(CD_THUNK, "publish", MT_THUNK_PUBLISH);
            env.put(b.binder().id().key(), t);
            continue;
          }
          // W28F-3E: single-use IS(w#) unboxing (see isWordEnv): a Con.W1
          // that is only consumed as a word argument of admitted bignum
          // calls never materializes; its payload rides an unboxed local.
          Codegen.Local unboxed = tryUnboxIsWord(b, cr, l);
          if (unboxed != null) {
            keys.add(b.binder().id().key());
            prevs.add(env.put(b.binder().id().key(), unboxed));
            wordPrevs.add(isWordEnv.put(b.binder().id().key(), unboxed));
            continue;
          }
          con(cr.con().key(), cr.args());
        } else if (b.rhs() instanceof Closure tc) {
          if (isSpeculativeThunkBind(b, tc)) {
            // W34B: an admitted speculative subterm thunk. Evaluate the
            // body inline (any recursive call inside is a non-tail
            // value call, so it consumes depth and propagates the abort
            // flag exactly like a strict binding), settle WHNF in case
            // the body answered an evaluated indirection, and bind the
            // settled reference. An unevaluated thunk peeks null and
            // aborts to the unchanged lazy STG body, preserving exact
            // non-strictness.
            value(tc.body());
            m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
            peekOrAbort();
            Codegen.Local t = tmp(Rep.LIFTED);
            storeLocal(t);
            keys.add(b.binder().id().key());
            prevs.add(env.put(b.binder().id().key(), t));
            wordPrevs.add(null);
            continue;
          }
          // W24b: a lambda-lifted loop/helper. Its worker method is
          // emitted separately; calls resolve through the target map, so
          // the binding takes no local here (rec groups of workers are
          // the norm, not an error).
          if (env.containsKey(b.binder().id().key())) {
            throw refuseDetail("lifted worker shadows a local:", b.binder().id());
          }
          keys.add(b.binder().id().key());
          prevs.add(null);
          wordPrevs.add(null);
          continue;
        } else {
          throw new Codegen.Failure("jvmDirect: non-value let");
        }
        if (b.binder().reps() == null || b.binder().reps().size() != 1
            || b.binder().reps().get(0).isVoid()) {
          throw new Codegen.Failure("jvmDirect: bad let binder");
        }
        Codegen.Local t = tmp(b.binder().reps().get(0));
        storeLocal(t);
        keys.add(b.binder().id().key());
        prevs.add(env.put(b.binder().id().key(), t));
        wordPrevs.add(null);
        // W29V: the let temp's lane rides laneEnv for later downcalls.
        putLane(b.binder().id().key(), b.binder().reps().get(0), laneAdded, lanePrevs);
      }
      // Wave 34A: an inner bind shadows any in-method join of the same
      // name inside this body (the analysis treats such occurrences as
      // the inner binding, never the outer join), so hide shadowed joins
      // while the body emits; tail calls then resolve to the inner worker
      // through the normal path instead of jumping to the outer label.
      Map<String, InlineJoin> hiddenJoins = null;
      for (String key : keys) {
        InlineJoin hidden = inlineJoins.remove(key);
        if (hidden != null) {
          if (hiddenJoins == null) {
            hiddenJoins = new HashMap<>();
          }
          hiddenJoins.put(key, hidden);
        }
      }
      try {
        if (tail) {
          tail(l.body());
        } else {
          value(l.body());
        }
      } finally {
        if (hiddenJoins != null) {
          inlineJoins.putAll(hiddenJoins);
        }
        restoreLanes(laneAdded, lanePrevs);
        for (int i = 0; i < keys.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(keys.get(i));
          } else {
            env.put(keys.get(i), prevs.get(i));
          }
          Codegen.Local wp = wordPrevs.get(i);
          if (wp == null) {
            isWordEnv.remove(keys.get(i));
          } else {
            isWordEnv.put(keys.get(i), wp);
          }
        }
      }
    }

    /**
     * W28F-3E: unbox a single-use {@code IS(w#)} word binding. Returns the
     * unboxed word local when {@code b} binds {@code ConRhs(IS, [w])} with
     * a word-lane payload whose every use is a word argument of an
     * admitted {@code integerAdd}/{@code integerMul} call, else null (the
     * caller emits the normal constructor). The payload evaluates exactly
     * once here; every consumer reads the local.
     */
    Codegen.Local tryUnboxIsWord(Bind b, ConRhs cr, LetE l) throws Codegen.Failure {
      if (!isIsWordCon(cr)) {
        return null;
      }
      if (b.binder().reps() == null || b.binder().reps().size() != 1
          || b.binder().reps().get(0).isVoid()) {
        return null;
      }
      String key = b.binder().id().key();
      if (!isOnlyBignumWordArg(key, l.binds(), b, l.body())) {
        return null;
      }
      Arg w = cr.args().get(0);
      Codegen.Local wLocal = tmp(Rep.INT);
      if (w instanceof LitArg la) {
        EmitterSupport.pushLong(m.cb, litWord(la.lit()));
      } else {
        loadArg(w);
      }
      storeLocal(wLocal);
      return wLocal;
    }

    /** W28F-3E: whether a {@code ConRhs} is the single-word {@code IS} box. */
    boolean isIsWordCon(ConRhs cr) {
      if (cr.args() == null || cr.args().size() != 1) {
        return false;
      }
      boolean isName = "GHC.Internal.Bignum.Integer.IS".equals(cr.con().name())
          || (cr.con().key() != null && cr.con().key().contains("\"name\":\"IS\""));
      if (!isName) {
        return false;
      }
      Arg w = cr.args().get(0);
      if (w instanceof LitArg) {
        return true;
      }
      if (w instanceof VarArg va) {
        Codegen.Local loc = env.get(va.id().key());
        return loc != null && !loc.ref();
      }
      return false;
    }

    /**
     * W28F-3E: whether {@code key} (bound by {@code self} in this let)
     * occurs at least once, is never shadowed, and every occurrence is a
     * word-lane argument of an admitted {@code integerAdd}/{@code
     * integerMul} call: never in a constructor, primop, scrutinee,
     * function position, or nested closure.
     */
    boolean isOnlyBignumWordArg(String key, List<Bind> binds, Bind self, Expr body) {
      int[] state = {0, 0};
      for (Bind b : binds) {
        if (b == self) {
          continue;
        }
        if (!scanWordUses(b.binder().id().key(), key, state)) {
          return false;
        }
        if (b.rhs() instanceof ConRhs cr) {
          if (!scanWordArgs(cr.args(), false, key, state)) {
            return false;
          }
        } else if (b.rhs() instanceof Closure cl) {
          if (!scanWordClosure(cl, key, state)) {
            return false;
          }
        }
      }
      if (!scanWordExpr(body, false, key, state)) {
        return false;
      }
      return state[0] >= 1 && state[1] == 0;
    }

    /**
     * W28F-3E: scan one argument list. Word-lane {@code integerAdd}/
     * {@code integerMul} arguments count as uses ({@code state[0]}); any
     * other occurrence poisons ({@code state[1]}). Nested closures always
     * poison (the unboxed local has no {@code Con} there).
     */
    boolean scanWordArgs(List<Arg> args, boolean inAdmitted, String key, int[] state) {
      if (args == null) {
        return true;
      }
      for (Arg a : args) {
        if (a instanceof VarArg v && v.id().key().equals(key)) {
          if (inAdmitted) {
            state[0]++;
          } else {
            state[1]++;
            return false;
          }
        }
      }
      return true;
    }

    /** W28F-3E: scan a binder definition for shadowing of {@code key}. */
    boolean scanWordUses(String binderKey, String key, int[] state) {
      if (binderKey != null && binderKey.equals(key)) {
        state[1]++;
        return false;
      }
      return true;
    }

    /** W28F-3E: scan a nested closure (any reference poisons). */
    boolean scanWordClosure(Closure cl, String key, int[] state) {
      for (Binder a : cl.args()) {
        if (!scanWordUses(a.id().key(), key, state)) {
          return false;
        }
      }
      for (Ident fi : cl.free()) {
        if (fi.key().equals(key)) {
          state[1]++;
          return false;
        }
      }
      return scanWordExpr(cl.body(), true, key, state);
    }

    /** W28F-3E: scope-aware use scan; {@code inClosure} poisons any hit. */
    boolean scanWordExpr(Expr e, boolean inClosure, String key, int[] state) {
      if (e instanceof App a) {
        if (a.fun().key().equals(key)) {
          state[1]++;
          return false;
        }
        boolean admitted = !inClosure && isBignumWordCall(a);
        return scanWordArgs(a.args(), admitted, key, state);
      }
      if (e instanceof ConE ce) {
        return scanWordArgs(ce.args(), false, key, state);
      }
      if (e instanceof OpE o) {
        return scanWordArgs(o.args(), false, key, state);
      }
      if (e instanceof CaseE ce) {
        if (!scanWordExpr(ce.scrut(), inClosure, key, state)) {
          return false;
        }
        if (!scanWordUses(ce.binder().id().key(), key, state)) {
          return false;
        }
        for (Alt al : ce.alts()) {
          for (Binder bd : al.binders()) {
            if (!scanWordUses(bd.id().key(), key, state)) {
              return false;
            }
          }
          if (!scanWordExpr(al.rhs(), inClosure, key, state)) {
            return false;
          }
        }
        return true;
      }
      if (e instanceof LetE le) {
        for (Bind b : le.binds()) {
          if (!scanWordUses(b.binder().id().key(), key, state)) {
            return false;
          }
        }
        for (Bind b : le.binds()) {
          if (b.rhs() instanceof ConRhs cr) {
            if (!scanWordArgs(cr.args(), false, key, state)) {
              return false;
            }
          } else if (b.rhs() instanceof Closure cl) {
            if (!scanWordClosure(cl, key, state)) {
              return false;
            }
          }
        }
        return scanWordExpr(le.body(), inClosure, key, state);
      }
      if (e instanceof TickE te) {
        return scanWordExpr(te.body(), inClosure, key, state);
      }
      return true;
    }

    /** W28F-3E: admitted word-fusion call shape (binary add/mul). */
    boolean isBignumWordCall(App a) {
      if (a.fun() == null || a.args() == null || a.args().size() != 2) {
        return false;
      }
      if (!isBignumDirectCall(a.fun())) {
        return false;
      }
      return "integerAdd".equals(a.fun().name()) || "integerMul".equals(a.fun().name());
    }

    void kase(CaseE c, boolean tail) throws Codegen.Failure {
      if (c.altType() != null && "multi".equals(c.altType().t())) {
        multi(c, tail);
        return;
      }
      Rep scrutRep = altRep(c);
      if (scrutRep == null || scrutRep.isVoid()) {
        throw new Codegen.Failure("jvmDirect: bad case scrutinee type");
      }
      if (!scrutRep.isRef()) {
        wordCase(c, tail);
        return;
      }
      refCase(c, tail);
    }

    /**
     * Note [Fused compare-then-branch]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * (p0-direct-loop-fold) A two-arm word case over a comparison
     * primop, {@code case cmp#(a, b) of g { lit:L -> X; default -> Y }}
     * with an absent, void, or word-lane case binder, needs no boolean
     * materialization: the operands compare once and a single
     * conditional branch selects the arm. The fused shape covers every
     * signed and unsigned comparison lane in the scalar table
     * (equality and ordering, 32- and 64-bit, character and word lanes
     * share the signed or unsigned branch exactly like the
     * materializing path), both arm orders, and both taken values
     * ({@code 1#} selects on truth, {@code 0#} on falsity); the arm
     * taken on truth is the branch target, so no negated branch table
     * is needed. A live binder is bound from a duplicate of the
     * materialized {@code 0L}/{@code 1L} boolean (see {@link #cmpBranch}):
     * the raw {@code lcmp} int is neither the value (it is {@code -1} /
     * {@code 0} / {@code 1}, not {@code 0} / {@code 1}) nor the width the
     * legacy dispatch observes, so the branch then selects on the copy.
     * A dead binder costs nothing, and the arm join follows the same
     * liveness discipline as the legacy dispatch.
     * Anything else (more arms, other literals, bound arm binders, a
     * live non-word binder, a non-comparison scrutinee) keeps the
     * legacy dispatch.
     */
    boolean tryFusedCmpCase(CaseE c, boolean tail) throws Codegen.Failure {
      if (!(c.scrut() instanceof OpE op) || op.op() == null || op.args() == null
          || op.args().size() != 2) {
        return false;
      }
      SDef def = SCALAR_OPS.get(op.op().name());
      if (def == null || (def.cat() != SOp.CMP && def.cat() != SOp.UCMP)) {
        return false;
      }
      if (c.alts() == null || c.alts().size() != 2) {
        return false;
      }
      Alt litArm = null;
      Alt dflt = null;
      long litVal = -1;
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          if (dflt != null || (a.binders() != null && !a.binders().isEmpty())) {
            return false;
          }
          dflt = a;
        } else if ("lit".equals(a.c()) && a.binders() != null && a.binders().isEmpty()
            && a.lit() != null && "number".equals(a.lit().kind())
            && ("int".equals(a.lit().type()) || "word".equals(a.lit().type()))
            && ("0".equals(a.lit().value()) || "1".equals(a.lit().value()))) {
          if (litArm != null) {
            return false;
          }
          litArm = a;
          litVal = "1".equals(a.lit().value()) ? 1 : 0;
        } else {
          return false;
        }
      }
      if (litArm == null || dflt == null) {
        return false;
      }
      String bKey = null;
      Rep bRep = null;
      if (c.binder() != null && c.binder().id() != null && c.binder().reps() != null
          && c.binder().reps().size() == 1 && c.binder().reps().get(0) != null
          && !c.binder().reps().get(0).isVoid()) {
        if (c.binder().reps().get(0).isRef()) {
          return false;
        }
        bKey = c.binder().id().key();
        bRep = c.binder().reps().get(0);
      }
      final String bindKey = bKey;
      final Rep bindRep = bRep;
      boolean binderLive = false;
      if (bindKey != null) {
        Set<String> bound = new HashSet<>();
        if (occursFreeExpr(litArm.rhs(), bindKey, bound)
            || occursFreeExpr(dflt.rhs(), bindKey, bound)) {
          binderLive = true;
        }
      }
      // The arm taken when the comparison holds is the branch target;
      // the other arm falls through from the dispatch.
      final Alt trueArm = litVal == 1 ? litArm : dflt;
      final Alt fallArm = litVal == 1 ? dflt : litArm;
      final boolean fallIsDefault = fallArm == dflt;
      loadArg(op.args().get(0));
      loadArg(op.args().get(1));
      if (def.cat() == SOp.CMP) {
        m.cb.lcmp();
      } else {
        m.cb.invokestatic(CD_JLONG, "compareUnsigned", EmitterSupport.JJ_I);
      }
      Codegen.Local b = null;
      boolean branchOnMaterialized = false;
      if (bindKey != null && binderLive) {
        // See Note [Fused compare-then-branch] (p0-direct-loop-fold): the
        // binder observes the materialized 0L/1L boolean exactly as the
        // legacy dispatch would (see cmpBranch); the copy left on the
        // stack is 1 exactly when the comparison holds.
        cmpBranch(op.op().name());
        b = tmp(bindRep);
        m.cb.dup2();
        storeLocal(b);
        branchOnMaterialized = true;
      }
      final Codegen.Local binderLocal = b;
      final Rep binderRep = bindRep;
      Label trueLab = m.cb.newLabel();
      Label fallLab = m.cb.newLabel();
      Label end = m.cb.newLabel();
      boolean outerDispatch = dispatchLive;
      dispatchLive = live;
      if (branchOnMaterialized) {
        m.cb.lconst_0();
        m.cb.lcmp();
        m.cb.ifne(trueLab);
      } else {
        fusedCmpBranch(op.op().name(), trueLab);
      }
      m.cb.goto_(fallLab);
      terminal();
      // w287-e03: the materialized binder b (when live) is read by both
      // arms; arm temps above this checkpoint are not (see Note
      // [Worker Sibling-Arm Slot Rewind]).
      int armCp = armCheckpoint();
      try {
        boolean afterScrut = depthProven;
        boolean joinProven = true;
        boolean joinLive = false;
        rewindArm(armCp);
        bind("fused-cmp-fall", fallLab, dispatchLive);
        depthProven = afterScrut;
        boolean fallOk = false;
        try {
          emitFusedArmBody(fallArm, bindKey, binderLocal, binderRep, tail);
          fallOk = true;
        } catch (DeadCode d) {
          if (fallIsDefault) {
            depthProven = false;
          }
        }
        if (fallOk) {
          joinProven &= depthProven;
          joinLive |= live;
          if (!tail && live) {
            m.cb.goto_(end);
            terminal();
          }
        }
        rewindArm(armCp);
        bind("fused-cmp-true", trueLab, dispatchLive);
        depthProven = afterScrut;
        boolean trueOk = false;
        try {
          emitFusedArmBody(trueArm, bindKey, binderLocal, binderRep, tail);
          trueOk = true;
        } catch (DeadCode d) {
          if (!fallIsDefault) {
            depthProven = false;
          }
        }
        if (trueOk) {
          joinProven &= depthProven;
          joinLive |= live;
          if (!tail && live) {
            m.cb.goto_(end);
            terminal();
          }
        }
        depthProven = afterScrut && joinProven;
        joinLive |= live;
        rewindArm(armCp);
        bindJoin("fused-cmp-end", end, joinLive);
      } finally {
        dispatchLive = outerDispatch;
      }
      return true;
    }

    /** See Note [Fused compare-then-branch] (p0-direct-loop-fold). */
    void emitFusedArmBody(Alt a, String bKey, Codegen.Local b, Rep bRep, boolean tail)
        throws Codegen.Failure {
      if (bKey != null && b != null && bRep != null) {
        scopedLane(bKey, b, bRep, () -> {
          if (tail) {
            tail(a.rhs());
          } else {
            value(a.rhs());
          }
        });
      } else {
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      }
    }

    /** See Note [Fused compare-then-branch] (p0-direct-loop-fold). */
    void fusedCmpBranch(String name, Label target) throws Codegen.Failure {
      switch (name) {
        case "==#", "eqChar#", "eqWord#", "eqInt64#", "eqWord64#" -> m.cb.ifeq(target);
        case "/=#", "neChar#", "neWord#", "neInt64#", "neWord64#" -> m.cb.ifne(target);
        case "<#", "ltInt64#", "ltChar#", "ltWord#", "ltWord64#" -> m.cb.iflt(target);
        case "<=#", "leInt64#", "leChar#", "leWord#", "leWord64#" -> m.cb.ifle(target);
        case ">#", "gtInt64#", "gtChar#", "gtWord#", "gtWord64#" -> m.cb.ifgt(target);
        case ">=#", "geInt64#", "geChar#", "geWord#", "geWord64#" -> m.cb.ifge(target);
        default -> throw refuseDetail("bad fused comparison", name);
      }
    }

    /**
     * See Note [Guard-absorbed division] (p0-direct-loop-fold): drop a
     * divisor guard whose zero arm is a recognized bottom and whose
     * default arm divides the same value on its strict spine. The
     * guarded division aborts to the eager path on zero exactly as the
     * zero arm would, so the dispatch is redundant inside a worker.
     */
    boolean tryGuardAbsorbedDiv(CaseE c, boolean tail) throws Codegen.Failure {
      if (c.alts() == null || c.alts().size() != 2) {
        return false;
      }
      Alt zeroArm = null;
      Alt dflt = null;
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          if (dflt != null || (a.binders() != null && !a.binders().isEmpty())) {
            return false;
          }
          dflt = a;
        } else if ("lit".equals(a.c()) && a.binders() != null && a.binders().isEmpty()
            && isZeroIntLit(a.lit())) {
          if (zeroArm != null) {
            return false;
          }
          zeroArm = a;
        } else {
          return false;
        }
      }
      if (zeroArm == null || dflt == null || !isBottomArm(zeroArm)) {
        return false;
      }
      if (!(c.scrut() instanceof App sapp) || sapp.args() == null || !sapp.args().isEmpty()
          || sapp.fun() == null || isHoCallSite(sapp)) {
        return false;
      }
      String scrutKey = sapp.fun().key();
      Codegen.Local scrutLocal = scrutKey == null ? null : env.get(scrutKey);
      if (scrutKey == null || scrutLocal == null || scrutLocal.ref()) {
        return false;
      }
      String bindKey = null;
      Rep bindRep = null;
      if (c.binder() != null && c.binder().id() != null && c.binder().reps() != null
          && c.binder().reps().size() == 1 && c.binder().reps().get(0) != null
          && !c.binder().reps().get(0).isVoid()) {
        if (c.binder().reps().get(0).isRef()) {
          return false;
        }
        bindKey = c.binder().id().key();
        bindRep = c.binder().reps().get(0);
      }
      Set<String> keys = new HashSet<>();
      keys.add(scrutKey);
      if (bindKey != null) {
        keys.add(bindKey);
      }
      if (!divOnSpine(dflt.rhs(), keys, new HashSet<>())) {
        return false;
      }
      value(c.scrut());
      Codegen.Local t = tmp(bindRep == null ? Rep.INT : bindRep);
      storeLocal(t);
      if (bindKey != null) {
        final String bk = bindKey;
        final Rep br = bindRep;
        final Alt body = dflt;
        final boolean isTail = tail;
        scopedLane(bk, t, br, () -> {
          if (isTail) {
            tail(body.rhs());
          } else {
            value(body.rhs());
          }
        });
      } else {
        if (tail) {
          tail(dflt.rhs());
        } else {
          value(dflt.rhs());
        }
      }
      return true;
    }

    void wordCase(CaseE c, boolean tail) throws Codegen.Failure {
      // See Note [Guard-absorbed division] (p0-direct-loop-fold): a
      // divisor guard whose zero arm is a bottom deopt and whose default
      // arm divides the same value needs no dispatch in a worker.
      if (tryGuardAbsorbedDiv(c, tail)) {
        return;
      }
      // See Note [Fused compare-then-branch] (p0-direct-loop-fold): a
      // two-arm case over a comparison primop branches directly.
      if (tryFusedCmpCase(c, tail)) {
        return;
      }
      // W31: an admitted dynamic scrutinee devirtualizes here (the case
      // owns the expected word lane; the runtime resolve gate bounces
      // on direction mismatch). Static scrutinees evaluate as before.
      // P0 B3 (See Note [Tight scalar worker materialization]): a
      // scrutinee already resident in a word-lane JVM local dispatches
      // straight from that local (no value spill, no fresh slot); a
      // dynamic scrutinee still devirtualizes and anything else
      // materializes exactly as before.
      Codegen.Local t = scrutineeLocal(c.scrut());
      if (t == null) {
        if (c.scrut() instanceof App sapp && isHoCallSite(sapp)) {
          hoScrutinee(sapp, true);
        } else {
          value(c.scrut());
        }
        t = tmp(Rep.INT);
        storeLocal(t);
      }
      Label end = m.cb.newLabel();
      Label dflt = null;
      List<Label> arms = new ArrayList<>();
      List<Alt> lits = new ArrayList<>();
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          dflt = m.cb.newLabel();
        } else if ("lit".equals(a.c())) {
          lits.add(a);
          arms.add(m.cb.newLabel());
        } else {
          throw new Codegen.Failure("jvmDirect: bad prim alternative");
        }
      }
      if (dflt == null) {
        throw new Codegen.Failure("jvmDirect: prim case needs a default");
      }
      for (int i = 0; i < lits.size(); i++) {
        loadLocal(t);
        EmitterSupport.pushLong(m.cb, litWord(lits.get(i).lit()));
        m.cb.lcmp();
        m.cb.ifeq(arms.get(i));
      }
      // W24c: arms and the default are dispatch targets (live exactly
      // when the dispatch was); `end` joins the arm tails. An arm that
      // deoptimized contributes no live edge; when every arm deoptimizes
      // the dead join unwinds with DeadCode instead of letting the caller
      // emit dead bytecode after the abort jump (unreachable bytes become
      // nop/athrow plus Throwable frames the Loader refuses). Capture
      // the dispatch liveness before the transfer to the default ends
      // the spine.
      boolean outerDispatch = dispatchLive;
      dispatchLive = live;
      // w287-e03: scrutinee temp t is live across arms; arm temps are not
      // (see Note [Worker Sibling-Arm Slot Rewind]).
      int armCp = armCheckpoint();
      try {
        m.cb.goto_(dflt);
        terminal();
        boolean afterScrut = depthProven;
        boolean joinProven = true;
        boolean joinLive = false;
        for (int i = 0; i < lits.size(); i++) {
          rewindArm(armCp);
          bind("word-arm", arms.get(i), dispatchLive);
          depthProven = afterScrut;
          try {
            altBody(c, lits.get(i), t, tail);
          } catch (DeadCode d) {
            // W24c: this arm ends terminally on every path (it deopts or
            // returns): skip its dead remainder and continue with the
            // live siblings. The arm contributes no join edge.
            continue;
          }
          joinProven &= depthProven;
          joinLive |= live;
          if (!tail && live) {
            m.cb.goto_(end);
            terminal();
          }
        }
        rewindArm(armCp);
        bind("word-dflt", dflt, dispatchLive);
        // W281-s1b: Codegen's prim partition keeps the LAST default arm
        // (deflt overwritten per alt, duplicates dropped first-match)
        // and refCase above mirrors it; emit that same last default
        // here instead of the first, so shadowed defaults stay dead
        // in workers exactly as on the eager path.
        for (int ai = c.alts().size() - 1; ai >= 0; ai--) {
          Alt a = c.alts().get(ai);
          if ("default".equals(a.c())) {
            depthProven = afterScrut;
            try {
              altBody(c, a, t, tail);
            } catch (DeadCode d) {
              depthProven = false;
            }
            joinProven &= depthProven;
            break;
          }
        }
        depthProven = afterScrut && joinProven;
        joinLive |= live;
        // W24c: in tail position every arm is terminal, so joinLive is
        // false and `end` (never targeted there) is dropped, never bound;
        // in non-tail it binds exactly when a live edge reaches it.
        // w287-e03: the join reads only pre-checkpoint slots; reuse the
        // arm slots for whatever follows the case in the loop body.
        rewindArm(armCp);
        bindJoin("word-end", end, joinLive);
      } finally {
        dispatchLive = outerDispatch;
      }
    }

    void altBody(CaseE c, Alt a, Codegen.Local scrut, boolean tail) throws Codegen.Failure {
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        // W29V: the case binder's lane rides laneEnv so a later downcall
        // in the arm (e.g. bench_transform($sat)) resolves the lane Scan
        // admitted through its scope.
        Rep caseRep = c.binder().reps().get(0);
        // P2 self-recursion remediation (Batch 36 Slot 1A): when the binder lane agrees with
        // the scrutinee slot (same reference lane, hence identical
        // load/store instructions), bind the case binder straight to the
        // already materialized scrutinee slot instead of copying through a
        // fresh temp. The scrutinee slot is dead during arm bodies
        // (literal/tag dispatch reads all precede the arms; bodies address
        // the value through the binder), binder slots are write-once
        // (loop-back write-backs target entry formals only, which occupy
        // distinct monotone-allocated slots), and sibling arms restore
        // their own bindings via scopedLane, so aliasing changes no live
        // state on any path. Saves one load plus one store plus one local
        // slot per case level in every $jvmDirect worker (general: no
        // benchmark, symbol, or constant special-casing). A lane surprise
        // keeps the legacy copy.
        if (caseRep.isRef() == scrut.ref()) {
          if (tail) {
            scopedLane(c.binder().id().key(), scrut, caseRep, () -> tail(a.rhs()));
          } else {
            scopedLane(c.binder().id().key(), scrut, caseRep, () -> value(a.rhs()));
          }
          return;
        }
        Codegen.Local t = tmp(c.binder().reps().get(0));
        loadLocal(scrut);
        storeLocal(t);
        if (tail) {
          scopedLane(c.binder().id().key(), t, caseRep, () -> tail(a.rhs()));
        } else {
          scopedLane(c.binder().id().key(), t, caseRep, () -> value(a.rhs()));
        }
        return;
      }
      if (tail) {
        tail(a.rhs());
      } else {
        value(a.rhs());
      }
    }

    /**
     * W28F-3E: whether a lifted scrutinee expression is a guaranteed
     * non-null {@code Con}: an admitted {@code BigNatOps} bignum-direct
     * call (its own null check settled it) or a manifest non-state,
     * non-tuple constructor. Such scrutinees skip the redundant {@code
     * Thunk.unwrapWhnf} plus peek in default-only cases.
     */
    boolean isSettledConScrut(Expr scrut) {
      if (scrut instanceof App app) {
        return isBignumDirectCall(app.fun());
      }
      if (scrut instanceof ConE c) {
        if (ctx.isTupleCon(c.con().key())) {
          return false;
        }
        return !isStateCon(c.con().name());
      }
      return false;
    }

    /** W28F-3E: whether an application is an admitted 2-arg bignum call. */
    boolean isAdmittedBignumApp(App app, String name) {
      if (app == null || app.fun() == null || !name.equals(app.fun().name())) {
        return false;
      }
      if (!isBignumDirectCall(app.fun())) {
        return false;
      }
      return app.args() != null && app.args().size() == 2;
    }

    /**
     * W28F-3E: fused {@code (a * b) + addend} over a default-only case.
     * The scrutinee must be an admitted {@code integerMul} call binding
     * {@code p}, and the default arm must add {@code p} once (directly in
     * tail position, or as the scrutinee of a single-default lifted case
     * whose body does not otherwise use {@code p}). The word lane fuses
     * through {@code integerMulWordAddDirect} when exactly one product
     * operand is unboxed (commutative, word first), else the reference
     * lane uses {@code integerMulAddDirect}. Emits the call, its null
     * check, and the arm continuation, returning true. The {@code aload},
     * {@code loadLocal}, and {@code loadArg} prefix emits no branches or
     * labels, and the null check pops before jumping to {@code
     * thunkAbortLab}, so the abort stack stays empty like every other
     * {@code bignumDirect} site.
     */
    boolean tryFusedMulAdd(CaseE c, boolean tail, Alt dflt) throws Codegen.Failure {
      if (dflt.binders() != null && !dflt.binders().isEmpty()) {
        return false;
      }
      if (!(c.scrut() instanceof App mulApp) || !isAdmittedBignumApp(mulApp, "integerMul")) {
        return false;
      }
      String pKey = c.binder().id().key();
      App addApp = null;
      CaseE inner = null;
      if (dflt.rhs() instanceof App add && isAdmittedBignumApp(add, "integerAdd")) {
        addApp = add;
      } else if (dflt.rhs() instanceof CaseE ic
          && ic.alts() != null && ic.alts().size() == 1
          && "default".equals(ic.alts().get(0).c())
          && ic.alts().get(0).binders() != null
          && ic.alts().get(0).binders().isEmpty()
          && ic.scrut() instanceof App add && isAdmittedBignumApp(add, "integerAdd")) {
        Rep innerRep = altRep(ic);
        if (innerRep == null || !innerRep.isRef()) {
          return false;
        }
        addApp = add;
        inner = ic;
      } else {
        return false;
      }
      String a0 = varKeyOrNull(addApp.args().get(0));
      String a1 = varKeyOrNull(addApp.args().get(1));
      boolean lhsIsP = pKey.equals(a0);
      boolean rhsIsP = pKey.equals(a1);
      if (lhsIsP == rhsIsP) {
        return false;
      }
      String addendKey = lhsIsP ? a1 : a0;
      Arg addend = lhsIsP ? addApp.args().get(1) : addApp.args().get(0);
      if (pKey.equals(addendKey) || isWordEnv.containsKey(addendKey)) {
        return false;
      }
      if (inner != null) {
        String innerBinder =
            inner.binder() == null ? null : inner.binder().id().key();
        if (innerBinder != null && !innerBinder.equals(pKey)
            && occursFreeIn(inner.alts().get(0).rhs(), pKey, innerBinder)) {
          return false;
        }
      }
      String m0 = varKeyOrNull(mulApp.args().get(0));
      String m1 = varKeyOrNull(mulApp.args().get(1));
      Codegen.Local w0 = m0 == null ? null : isWordEnv.get(m0);
      Codegen.Local w1 = m1 == null ? null : isWordEnv.get(m1);
      if (w0 != null && w1 != null) {
        return false;
      }
      m.cb.aload(1);
      if (w0 == null && w1 == null) {
        loadArg(mulApp.args().get(0));
        loadArg(mulApp.args().get(1));
        loadArg(addend);
        m.cb.invokestatic(CD_BIGNATOPS, "integerMulAddDirect", MT_BIGNUM_MULADD);
      } else if (w0 != null) {
        loadLocal(w0);
        loadArg(mulApp.args().get(1));
        loadArg(addend);
        m.cb.invokestatic(CD_BIGNATOPS, "integerMulWordAddDirect", MT_BIGNUM_MULWORDADD);
      } else {
        loadLocal(w1);
        loadArg(mulApp.args().get(0));
        loadArg(addend);
        m.cb.invokestatic(CD_BIGNATOPS, "integerMulWordAddDirect", MT_BIGNUM_MULWORDADD);
      }
      boolean branchLive = live;
      m.cb.dup();
      Label ok = m.cb.newLabel();
      m.cb.ifnonnull(ok);
      m.cb.pop();
      refThunk();
      m.cb.goto_(thunkAbortLab);
      terminal();
      bind("bignum-muladd", ok, branchLive);
      if (inner == null) {
        if (tail) {
          returnRaw();
        }
        return true;
      }
      Codegen.Local t = tmp(Rep.LIFTED);
      storeLocal(t);
      Label end = m.cb.newLabel();
      final CaseE innerFin = inner;
      final boolean tailFin = tail;
      try {
        Codegen.Local fin = t;
        scoped(innerFin.binder().id().key(), fin, () -> {
          if (tailFin) {
            tail(innerFin.alts().get(0).rhs());
          } else {
            value(innerFin.alts().get(0).rhs());
          }
        });
      } catch (DeadCode d) {
        depthProven = false;
      }
      boolean joinLive = live;
      if (!tail && live) {
        m.cb.goto_(end);
        terminal();
      }
      bindJoin("ref-end-muladd", end, joinLive);
      return true;
    }

    /**
     * W28F-3E: whether {@code key} occurs free in {@code e} outside the
     * shadow of {@code shadow} (a single shadowing binder key).
     */
    boolean occursFreeIn(Expr e, String key, String shadow) {
      Set<String> bound = new HashSet<>();
      if (shadow != null) {
        bound.add(shadow);
      }
      return occursFreeExpr(e, key, bound);
    }

    /** W28F-3E: scope-aware free occurrence check for one key. */
    boolean occursFreeExpr(Expr e, String key, Set<String> bound) {
      if (e instanceof App a) {
        if (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) {
          return true;
        }
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v && !bound.contains(v.id().key())
              && v.id().key().equals(key)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof ConE ce) {
        for (Arg arg : ce.args()) {
          if (arg instanceof VarArg v && !bound.contains(v.id().key())
              && v.id().key().equals(key)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof OpE o) {
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg v && !bound.contains(v.id().key())
              && v.id().key().equals(key)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof CaseE ce) {
        if (occursFreeExpr(ce.scrut(), key, bound)) {
          return true;
        }
        Set<String> inner = new HashSet<>(bound);
        inner.add(ce.binder().id().key());
        for (Alt al : ce.alts()) {
          Set<String> alt = new HashSet<>(inner);
          for (Binder b : al.binders()) {
            alt.add(b.id().key());
          }
          if (occursFreeExpr(al.rhs(), key, alt)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof LetE le) {
        Set<String> rhsScope = new HashSet<>(bound);
        if (le.rec()) {
          for (Bind b : le.binds()) {
            rhsScope.add(b.binder().id().key());
          }
        }
        for (Bind b : le.binds()) {
          if (b.rhs() instanceof Closure cl) {
            Set<String> inner = new HashSet<>(rhsScope);
            for (Binder a : cl.args()) {
              inner.add(a.id().key());
            }
            for (Ident fi : cl.free()) {
              if (!inner.contains(fi.key()) && fi.key().equals(key)) {
                return true;
              }
            }
            if (occursFreeExpr(cl.body(), key, inner)) {
              return true;
            }
          }
        }
        Set<String> bodyScope = new HashSet<>(bound);
        for (Bind b : le.binds()) {
          bodyScope.add(b.binder().id().key());
        }
        return occursFreeExpr(le.body(), key, bodyScope);
      }
      if (e instanceof TickE te) {
        return occursFreeExpr(te.body(), key, bound);
      }
      if (e instanceof LitE) {
        return false;
      }
      return false;
    }

    /**
     * W24: case over a lifted scrutinee. The scrutinee is peeked with
     * {@code Thunk.unwrapWhnf} (single acquire): an unevaluated thunk
     * bails out to the eager machine (which forces it through the update
     * frame), and anything that is not already a {@code Con} bails out
     * too (a well-typed scrutinee of algebraic type evaluates to a
     * constructor; anything else fails identically on the eager path).
     * Dispatch reads the inline {@code con.tag()} (W19-3) and extracts
     * typed shape fields.
     */
    void refCase(CaseE c, boolean tail) throws Codegen.Failure {
      List<Alt> datas = new ArrayList<>();
      Alt dflt = null;
      for (Alt a : c.alts()) {
        if ("data".equals(a.c())) {
          datas.add(a);
        } else if ("default".equals(a.c())) {
          dflt = a;
        } else {
          throw new Codegen.Failure("jvmDirect: bad data alternative");
        }
      }
      // W28F-3E: fused (a * b) + addend over a default-only case whose
      // scrutinee is an admitted integerMul call and whose arm adds the
      // bound product once. Zero intermediate ByteArray/Con for the
      // product on the common paths (see BigNatOps MulAdd helpers).
      if (datas.isEmpty() && dflt != null && tryFusedMulAdd(c, tail, dflt)) {
        return;
      }
      // W24x: a bare loop-local scrutinee ({@code case xs of} over a
      // reference formal or field) loads directly so the single peek below
      // settles it. Routing through value() would peek twice: value() emits
      // its own unwrapWhnf+ifnonnull on the same reference, then the peek
      // below would repeat both back-to-back on every backedge. Every other
      // scrutinee shape still evaluates through value() exactly once.
      if (c.scrut() instanceof App app && app.args().isEmpty()
          && env.get(app.fun().key()) instanceof Codegen.Local l && l.ref()) {
        loadLocal(l);
      } else if (c.scrut() instanceof App sapp && isHoCallSite(sapp)) {
        // W31: admitted dynamic scrutinee (see wordCase): the case owns
        // the expected reference lane.
        hoScrutinee(sapp, false);
      } else {
        value(c.scrut());
      }
      // W28F-3E: a guaranteed non-null Con scrutinee (an admitted
      // bignum-direct call, which null-checks itself, or a manifest
      // non-state, non-tuple constructor) skips the redundant unwrapWhnf
      // plus peek: the value on the stack is already settled WHNF.
      if (datas.isEmpty() && isSettledConScrut(c.scrut())) {
        // Skip the peek; fall through to the t binding below.
      } else {
        m.cb.invokestatic(CD_THUNK, "unwrapWhnf", MT_THUNK_UNWRAP);
        peekOrAbort();
      }
      // W24c: capture dispatch liveness after the scrutinee (the analysis
      // refuses scrutinee deopts, so the dispatch below is live exactly
      // when the scrutinee point was).
      boolean outerDispatch = dispatchLive;
      dispatchLive = live;
      try {
        if (!datas.isEmpty()) {
          m.cb.dup();
          m.cb.instanceOf(Codegen.CD_CON);
          Label isCon = m.cb.newLabel();
          // W24c: `isCon` is targeted from the branch above.
          boolean conLive = live;
          m.cb.ifne(isCon);
          m.cb.pop();
          refAbort();
          m.cb.goto_(abortLab);
          terminal();
          bind("ref-isCon", isCon, conLive);
          m.cb.checkcast(Codegen.CD_CON);
        }
        Codegen.Local t = tmp(Rep.LIFTED);
        storeLocal(t);
        // w287-e03: peeked-constructor temp t is live across arms; field
        // and body temps are not (see Note [Worker Sibling-Arm Slot
        // Rewind]). dataArm restores its env bindings on exit, so no
        // arm-scoped Local survives into a sibling.
        int armCp = armCheckpoint();
        Label end = m.cb.newLabel();
        if (datas.isEmpty()) {
          // W24: default-only over a reference binds the already-evaluated
          // and peeked scrutinee value in `t` — it must never re-evaluate
          // the scrutinee expression here. Re-running it would recompute
          // the whole callee subtree at every level (exponential retry);
          // the peeked WHNF value is already the exact Haskell value (an
          // evaluated thunk's payload is indistinguishable from the value).
          if (dflt == null) {
            throw new Codegen.Failure("jvmDirect: data case needs an alternative");
          }
          try {
            altBody(c, dflt, t, tail);
          } catch (DeadCode d) {
            depthProven = false;
          }
          // W24c: the join is live exactly when the body fell through; a
          // dead join unwinds with DeadCode (see bindJoin) instead of
          // letting the caller emit dead bytecode after the abort jump.
          boolean joinLive = live;
          if (!tail && live) {
            m.cb.goto_(end);
            terminal();
          }
          rewindArm(armCp);
          bindJoin("ref-end0", end, joinLive);
          return;
        }
        if (datas.size() == 1 && dflt == null) {
          try {
            dataArm(c, t, datas.get(0), tail);
          } catch (DeadCode d) {
            depthProven = false;
          }
          // W24c: the join is live exactly when the arm fell through (a
          // deoptimized arm contributes no live edge; in tail position the
          // arm is always terminal so `end`, never targeted, is dropped).
          rewindArm(armCp);
          bindJoin("ref-end1", end, live);
          return;
        }
        List<Label> arms = new ArrayList<>();
        for (int i = 0; i < datas.size(); i++) {
          arms.add(m.cb.newLabel());
        }
        Label dfltLabel = m.cb.newLabel();
        for (int i = 0; i < datas.size(); i++) {
          Alt a = datas.get(i);
          loadLocal(t);
          // Wave 28A: monomorphic Con.info + Info.tag two-load chase (mirrors
          // PureWorkerLowering). Never a virtual Con.tag() call, so a CaseE
          // over >= 3 Con subclasses (C0/R1/R2/...) cannot trigger HotSpot
          // C2 TypeProfileWidth=2 megamorphism at this dispatch.
          m.cb.getfield(Codegen.CD_CON, "info", Codegen.CD_INFO);
          m.cb.getfield(CD_INFO, "tag", CD_int);
          EmitterSupport.pushInt(m.cb, ctx.conTag(a.con().key()));
          if (i + 1 < datas.size()) {
            // W24: non-last alternatives fall through to the next probe.
            // The last alternative branches straight to the default label
            // (bound exactly once below); aliasing it through a shared
            // `next` label would bind it twice.
            Label next = m.cb.newLabel();
            m.cb.if_icmpne(next);
            m.cb.goto_(arms.get(i));
            terminal();
            // W24c: `next` is targeted from the probe above.
            bind("ref-next", next, dispatchLive);
          } else {
            m.cb.if_icmpne(dfltLabel);
            m.cb.goto_(arms.get(i));
            terminal();
          }
        }
        boolean afterScrutData = depthProven;
        boolean joinProvenData = true;
        // W24c: `end` joins the arm tails; an arm that deoptimized
        // contributes no live edge (a dead join unwinds, see bindJoin).
        boolean joinLiveData = false;
        for (int i = 0; i < datas.size(); i++) {
          rewindArm(armCp);
          bind("ref-arm", arms.get(i), dispatchLive);
          depthProven = afterScrutData;
          try {
            dataArm(c, t, datas.get(i), tail);
          } catch (DeadCode d) {
            // W24c: terminal arm (deopts or returns on every path):
            // skip its dead remainder, keep the live siblings joining.
            continue;
          }
          joinProvenData &= depthProven;
          joinLiveData |= live;
          if (!tail && live) {
            m.cb.goto_(end);
            terminal();
          }
        }
        rewindArm(armCp);
        bind("ref-dflt", dfltLabel, dispatchLive);
        if (dflt != null) {
          depthProven = afterScrutData;
          try {
            altBody(c, dflt, t, tail);
          } catch (DeadCode d) {
            depthProven = false;
          }
          joinProvenData &= depthProven;
        } else {
          // W24: statically unreachable for well-typed exhaustive cases
          // (GHC inserts a default/error branch whenever a match is
          // incomplete); bailing out preserves the eager machine's exact
          // tag semantics without assuming exhaustiveness.
          refAbort();
          m.cb.goto_(abortLab);
          terminal();
        }
        depthProven = afterScrutData && joinProvenData;
        joinLiveData |= live;
        rewindArm(armCp);
        bindJoin("ref-end", end, joinLiveData);
      } finally {
        dispatchLive = outerDispatch;
      }
    }

    void dataArm(CaseE c, Codegen.Local scrut, Alt a, boolean tail) throws Codegen.Failure {
      List<Rep> fields = ctx.conFields(a.con().key());
      if (fields == null || a.binders() == null || a.binders().size() != fields.size()) {
        throw new Codegen.Failure("jvmDirect: bad data alternative");
      }
      int nw = 0;
      int nr = 0;
      for (Rep f : fields) {
        if (f.isRef()) {
          nr++;
        } else {
          nw++;
        }
      }
      Con.Shape shape = Con.shape(nw, nr);
      ClassDesc cls = Codegen.shapeClass(shape);
      // Wave 21 TMC transparency (mirrors Codegen.readFields): TMC
      // destination-passing builds 2-ref constructors as Con.TmcR2 twins
      // (same Info, so tag dispatch accepts them), which a shape checkcast
      // to Con.R2 would reject with a ClassCastException. Non-R2 shapes
      // keep the exact legacy emission.
      boolean twin = shape == Con.Shape.R2;
      int wi = 0;
      int ri = 0;
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      // W29V: field/case lanes ride laneEnv for later downcalls.
      List<String> laneAdded = new ArrayList<>();
      List<Rep> lanePrevs = new ArrayList<>();
      // Validate binders and allocate field locals before emitting any
      // read, so the fast path and the twin slow path below store into the
      // same locals in the same order.
      List<Codegen.Local> fieldLocals = new ArrayList<>(fields.size());
      List<Integer> fieldIndex = new ArrayList<>(fields.size());
      for (int i = 0; i < fields.size(); i++) {
        boolean ref = fields.get(i).isRef();
        fieldIndex.add(ref ? ri++ : wi++);
        List<Rep> breps = a.binders().get(i).reps();
        if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
            || breps.get(0).isRef() != ref) {
          throw new Codegen.Failure("jvmDirect: bad field binder");
        }
        Codegen.Local l = tmp(breps.get(0));
        fieldLocals.add(l);
        added.add(a.binders().get(i).id().key());
        prevs.add(env.put(a.binders().get(i).id().key(), l));
        putLane(a.binders().get(i).id().key(), breps.get(0), laneAdded, lanePrevs);
      }
      Label twinSlow = null;
      Label twinDone = null;
      if (twin && !fieldLocals.isEmpty()) {
        twinSlow = m.cb.newLabel();
        twinDone = m.cb.newLabel();
        m.cb.aload(scrut.slot());
        m.cb.instanceOf(Codegen.CD_CON_TMCR2);
        m.cb.ifne(twinSlow);
      }
      for (int i = 0; i < fields.size(); i++) {
        boolean ref = fields.get(i).isRef();
        int index = fieldIndex.get(i);
        m.cb.aload(scrut.slot());
        m.cb.checkcast(cls);
        m.cb.getfield(cls, (ref ? "r" : "w") + index, ref ? CD_Object : CD_long);
        storeLocal(fieldLocals.get(i));
      }
      if (twin && !fieldLocals.isEmpty()) {
        // TMC twin slow path: a Con.TmcR2 scrutinee reads through the
        // Con.ref(int) virtual into the same field locals (the twin tail
        // slot is package-private: no direct getfield from guest code).
        // R2 shapes carry two references and no words, so field i is ref i.
        m.cb.goto_(twinDone);
        m.cb.labelBinding(twinSlow);
        for (int i = 0; i < fields.size(); i++) {
          m.cb.aload(scrut.slot());
          m.cb.checkcast(Codegen.CD_CON);
          EmitterSupport.pushInt(m.cb, i);
          m.cb.invokevirtual(Codegen.CD_CON, "ref",
              MethodTypeDesc.of(CD_Object, CD_int));
          storeLocal(fieldLocals.get(i));
        }
        m.cb.labelBinding(twinDone);
      }
      // W24: the case binder names the peeked WHNF constructor (not the
      // raw scrutinee, which may have been an evaluated-thunk wrapper).
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        // P2 self-recursion remediation (Batch 36 Slot 1A): same binder-slot aliasing as
        // altBody above. The binder names the already materialized
        // peeked-constructor slot (dataCase dispatches on it before the
        // arms run, and the slot is dead during arm bodies), so no copy is
        // needed when the lanes agree. A lane surprise keeps the legacy
        // copy. The laneEnv entry is keyed by binder name either way, so
        // later downcall lane resolution is unchanged.
        Rep caseRep = c.binder().reps().get(0);
        if (caseRep.isRef() == scrut.ref()) {
          added.add(c.binder().id().key());
          prevs.add(env.put(c.binder().id().key(), scrut));
          putLane(c.binder().id().key(), caseRep, laneAdded, lanePrevs);
        } else {
          Codegen.Local t = tmp(c.binder().reps().get(0));
          loadLocal(scrut);
          storeLocal(t);
          added.add(c.binder().id().key());
          prevs.add(env.put(c.binder().id().key(), t));
          putLane(c.binder().id().key(), c.binder().reps().get(0), laneAdded, lanePrevs);
        }
      }
      try {
        if (tail) {
          tail(a.rhs());
        } else {
          value(a.rhs());
        }
      } finally {
        restoreLanes(laneAdded, lanePrevs);
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
      }
    }
  }
}
