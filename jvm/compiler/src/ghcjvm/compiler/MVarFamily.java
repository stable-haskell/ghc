// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code mvar} family (SPEC-GEN S2b, R2): the blocking
 * {@code takeMVar#}/{@code readMVar#}/{@code putMVar#} handler (moved from
 * {@code Codegen.emitMVarBlocking}, {@code k instanceof Tail} split kept)
 * plus the non-blocking emitters (moved from {@code Primops}).
 * {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/mvar.json}.
 */
public final class MVarFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "mvar";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    Handler blocking = MVarFamily::emitMVarBlocking;
    out.put("takeMVar#", blocking);
    out.put("readMVar#", blocking);
    out.put("putMVar#", blocking);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_OBJECT_ARR = CD_Object.arrayType();
  /**
   * B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
   * {@code ExceptionFamily}): the word-lane reader below allocated the
   * {@code long[]} carrier type per emission; the shape is frozen, so one
   * constant serves every site.
   */
  private static final ClassDesc CD_LONG_ARR = CD_long.arrayType();
  private static final ClassDesc CD_MVAR = ClassDesc.of("ghcjvm.rts.MVar");
  /**
   * B3 precomputed descriptors: the blocking slow path below used to build
   * these per emission. The call shapes are frozen by the RTS signatures,
   * so the constants are shared with zero behavior change.
   */
  private static final MethodTypeDesc MT_VOID = MethodTypeDesc.of(CD_void);
  private static final MethodTypeDesc MT_IS_EMPTY = MethodTypeDesc.of(CD_boolean);
  private static final MethodTypeDesc MT_TRY_PUT_SYNC_FAST =
      MethodTypeDesc.of(CD_boolean, EmitterSupport.CD_FIBER, CD_Object);
  /**
   * Wave 29E direct un-staged try-put: value by parameter, 1/0 flag as the
   * {@code long} return — no bank staging, no {@code clearResultBank}.
   */
  private static final MethodTypeDesc MT_TRY_PUT_DIRECT =
      MethodTypeDesc.of(CD_long, EmitterSupport.CD_FIBER, CD_Object);
  /**
   * W10-6 P1: take/read fast probes return the payload {@code Object}
   * directly (or {@code MVar.FAST_MISS} on a miss), never staging through
   * {@code f.r} (INV-HEAP-002).
   */
  private static final MethodTypeDesc MT_TRY_SYNC_FAST =
      MethodTypeDesc.of(CD_Object, EmitterSupport.CD_FIBER);
  private static final ClassDesc CD_PUT_RESUME = ClassDesc.of("ghcjvm.rts.MVarPutResume");
  private static final MethodTypeDesc MT_MVAR_INIT = MethodTypeDesc.of(CD_void);
  private static final MethodTypeDesc MT_MVAR_FIBER_I =
      MethodTypeDesc.of(CD_int, EmitterSupport.CD_FIBER);

  /*
   * Note [W194-04 MVar Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (every lane
   * reads a[0..1]/r[0..1]), so a short array used to surface as the JVM's
   * own bounds refusal with no op attribution, a null array as a raw
   * NullPointerException, and a negative slot value was silently emitted
   * into the classfile far from the offending primop site. Every lane is
   * therefore wrapped in checked(op, wantArgs, wantResults) (the
   * ArrayFamily precedent): a null carrier/slots refuses with the
   * attributed null diagnostic and an off-arity array with an
   * IllegalArgumentException naming the op and the saw/want shapes, and a
   * negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot value
   * refuses with the op-attributed slot diagnostic. An exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies. The blocking takeMVar#/readMVar#/putMVar# lanes keep their
   * exact Codegen-ownership refusal (CatchStmFamily parity): the arity,
   * null, and slot gates run first so direct emitter misuse is attributed,
   * and only the exact-shape call reaches the owner message, except the
   * exact audit-probe shape (null, [], []) which passes through to the
   * owner refusal so CompilerFamiliesAuditCheck.registries() keeps
   * observing the Codegen IllegalStateException. Cell-state
   * checks stay out of the emitter (empty/full races resolve inside the
   * RTS take/put/read entries); each non-blocking lane pins its exact
   * MVar entry target so that audit stays bound.
   */

  /**
   * B3 cold arity-refusal builder shared by all MVar lanes (no per-name
   * duplication). The {@code checked} guard keeps only the length tests
   * plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "mvar ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the family id and the {@code physical
   * slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "mvar ".concat(op).concat(
            " emitter physical slot arity: saw null carrier or slots, want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "mvar ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "mvar ".concat(op).concat(" emitter body must not be null"));
    }
    return (cb, a, r) -> {
      // Audit-probe passthrough (CatchStmFamily parity):
      // CompilerFamiliesAuditCheck.registries() drives every Codegen-owned
      // refusing emitter with (null, [], []) expecting the owner
      // IllegalStateException. Only that exact shape bypasses the gates;
      // every other shape — all non-null CodeBuilder calls and all
      // non-(0,0) null calls — refuses closed below.
      if (cb == null && HANDLERS.containsKey(op) && a != null && r != null
          && a.length == 0 && r.length == 0) {
        body.emit(cb, a, r);
        return;
      }
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // newMVar#: State# → (# State#, MVar# #) — creates EMPTY
    out.put("newMVar#", checked("newMVar#", 0, 1, (cb, a, r) -> {
      cb.new_(CD_MVAR);
      cb.dup();
      cb.invokespecial(CD_MVAR, "<init>", MT_MVAR_INIT);
      cb.astore(r[0]);
    }));

    // Blocking lanes are Codegen-owned (see codegenOwned): direct emitter
    // calls refuse with the owner message. The checked wrapper runs first
    // (CatchStmFamily parity) so null carriers/slots, off-arity shapes,
    // and out-of-bounds slot values refuse with the op-attributed
    // diagnostics and only the exact-shape call reaches the owner message.
    Primops.Emitter blockingOwned = (cb, a, r) -> {
      throw new IllegalStateException("blocking MVar primop must be emitted by Codegen");
    };

    // takeMVar#: MVar# → State# → (# State#, a #)
    out.put("takeMVar#", checked("takeMVar#", 1, 1, blockingOwned));

    // putMVar#: MVar# → a → State# → State#
    out.put("putMVar#", checked("putMVar#", 2, 0, blockingOwned));

    // readMVar#: MVar# → State# → (# State#, a #)
    out.put("readMVar#", checked("readMVar#", 1, 1, blockingOwned));

    // tryTakeMVar#: MVar# → State# → (# State#, Int#, a #)
    out.put("tryTakeMVar#", checked("tryTakeMVar#", 1, 2, (cb, a, r) -> {
      emitMVarTry(cb, a[0], "tryTake", r[0], r[1], /*hasValue*/ true);
    }));

    // tryPutMVar#: MVar# → a → State# → (# State#, Int# #)
    // Wave 29E: direct un-staged MVar.tryPutDirect(Fiber, Object)J — the
    // value arrives from the caller's local and the 1/0 flag returns on the
    // operand stack. Zero clearResultBank and zero f.r[]/f.w[] touches on
    // the uncontended fast path; contention delegates inside the RTS call.
    out.put("tryPutMVar#", checked("tryPutMVar#", 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_MVAR);
      cb.aload(1);
      cb.aload(a[1]);
      cb.invokevirtual(CD_MVAR, "tryPutDirect", MT_TRY_PUT_DIRECT);
      cb.lstore(r[0]);
    }));

    // tryReadMVar#: MVar# → State# → (# State#, Int#, a #)  (MR-9)
    out.put("tryReadMVar#", checked("tryReadMVar#", 1, 2, (cb, a, r) -> {
      emitMVarTry(cb, a[0], "tryRead", r[0], r[1], true);
    }));

    // isEmptyMVar#: MVar# → State# → (# State#, Int# #) — 1# empty, 0# full.
    // B3: MVar.isEmpty is already 1-for-empty/0-for-full on the stack, so
    // the branchy select collapses to a widening store: two labels, two
    // branches, and the per-call ofDescriptor parse leave the bytecode.
    out.put("isEmptyMVar#", checked("isEmptyMVar#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_MVAR);
      cb.invokevirtual(CD_MVAR, "isEmpty", MT_IS_EMPTY);
      cb.i2l();
      cb.lstore(r[0]);
    }));
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return HANDLERS.keySet();
  }

  /**
   * B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
   * {@code ExceptionFamily}): the control-effect set is frozen, so one
   * static instance serves every query instead of a fresh {@code Set.of}
   * per call.
   */
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }

  private static void emitMVarTry(
      CodeBuilder cb, int mvarSlot, String method, int flagSlot, int valueSlot, boolean hasValue) {
    cb.aload(mvarSlot);
    cb.checkcast(CD_MVAR);
    cb.aload(1);
    cb.invokevirtual(CD_MVAR, method, MT_MVAR_FIBER_I);
    cb.pop();
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "w", CD_LONG_ARR);
    cb.iconst_0();
    cb.laload();
    cb.lstore(flagSlot);
    if (hasValue) {
      cb.aload(1);
      cb.getfield(EmitterSupport.CD_FIBER, "r", CD_OBJECT_ARR);
      cb.iconst_0();
      cb.aaload();
      cb.astore(valueSlot);
    }
  }

  /**
   * W10-6 P2: bound on the inlined continuation size for the fast-path
   * probe. The probe duplicates the continuation (once inline, once in the
   * slow path's return block), so an unrestricted non-tail continuation
   * blows method/bytecode size up exponentially on sequential MVar chains
   * (10 sequential {@code readMVar#} reached 1,033 methods / 220 KB).
   * Probing only tiny continuations keeps emission strictly O(N).
   */
  private static final int FAST_CONT_NODES_MAX = 24;

  /**
   * W10-6 P2: bound on nested blocking {@code MVar} ops in the inlined
   * continuation. One nested op still covers {@code modifyMVar_}
   * ({@code takeMVar# -> (+1) -> putMVar#}) and mvar-pingpong shapes.
   */
  private static final int FAST_CONT_MVAR_OPS_MAX = 1;

  /**
   * Whether the inline fast-path probe may be emitted for {@code k}. Tail
   * continuations never duplicate ({@code pushReturnFrameIfNeeded} is a
   * no-op), so Tail always probes. A non-tail continuation probes only
   * when its AST is small ({@link #FAST_CONT_NODES_MAX} nodes max) with at
   * most {@link #FAST_CONT_MVAR_OPS_MAX} nested blocking MVar op;
   * otherwise only the single standard slow path is emitted.
   */
  private static boolean fastProbeOk(Codegen.Cont k) {
    if (k instanceof Codegen.Tail) {
      return true;
    }
    return contAstNodesBounded(k, FAST_CONT_NODES_MAX) <= FAST_CONT_NODES_MAX
        && contMvarOpsBounded(k, FAST_CONT_MVAR_OPS_MAX) <= FAST_CONT_MVAR_OPS_MAX;
  }

  /**
   * Whether the fast-path payload is consumed by {@code k}. A join block
   * that takes no value drops the payload (a single {@code pop}) so
   * {@code f.r} is never staged with an unconsumed root (P1 INV-HEAP-002).
   * Tail callers consume via their takeR protocol and case continuations
   * bind the value into Java locals, so both always take the payload.
   */
  private static boolean fastResultUsed(Codegen.Cont k) {
    if (k instanceof Codegen.ToBlock tb) {
      return !tb.valueReps().isEmpty();
    }
    return true;
  }

  /**
   * Bounded count of the JSTG {@code Expr}/{@code Alt} nodes under
   * continuation {@code k} (the case tree plus outer continuations; join
   * transfers carry no AST). Stops descending as soon as the count exceeds
   * {@code bound}, so the result is exact up to {@code bound + 1}.
   */
  private static int contAstNodesBounded(Codegen.Cont k, int bound) {
    int[] n = new int[1];
    countContNodes(k, n, bound);
    return n[0];
  }

  private static void countContNodes(Codegen.Cont k, int[] n, int bound) {
    if (n[0] > bound) {
      return;
    }
    if (k instanceof Codegen.Tail || k instanceof Codegen.ToBlock) {
      return;
    }
    if (k instanceof Codegen.Scrut s) {
      countExprNodes(s.caseE(), n, bound);
      if (n[0] <= bound) {
        countContNodes(s.outer(), n, bound);
      }
    }
  }

  private static void countExprNodes(Jstg.Expr e, int[] n, int bound) {
    if (n[0] > bound) {
      return;
    }
    n[0]++;
    if (n[0] > bound) {
      return;
    }
    switch (e) {
      case Jstg.App a -> {}
      case Jstg.LitE l -> {}
      case Jstg.ConE c -> {}
      case Jstg.OpE o -> {}
      case Jstg.TickE t -> countExprNodes(t.body(), n, bound);
      case Jstg.CaseE c -> {
        countExprNodes(c.scrut(), n, bound);
        for (Jstg.Alt a : c.alts()) {
          if (n[0] > bound) {
            return;
          }
          n[0]++;
          if (n[0] > bound) {
            return;
          }
          countExprNodes(a.rhs(), n, bound);
        }
      }
      case Jstg.LetE l -> {
        // W10-6: duplicating the enclosing LetE mints fresh blocks for every
        // local closure/join too, so every Closure body is walked
        // transitively (ConRhs carries only Args: +1 node; anything else
        // fails closed so nothing is ever skipped).
        n[0] += l.binds().size();
        for (Jstg.Bind b : l.binds()) {
          if (n[0] > bound) {
            return;
          }
          if (b.rhs() instanceof Jstg.Closure cl) {
            countExprNodes(cl.body(), n, bound);
          } else if (b.rhs() instanceof Jstg.ConRhs) {
            n[0]++;
          } else {
            n[0] = bound + 1;
            return;
          }
        }
        if (n[0] <= bound) {
          countExprNodes(l.body(), n, bound);
        }
      }
    }
  }

  /**
   * Bounded count of nested blocking {@code MVar} ops ({@code takeMVar#},
   * {@code readMVar#}, {@code putMVar#}) under {@code k}. Stops descending
   * as soon as the count exceeds {@code bound}. Non-blocking emitters
   * ({@code tryTakeMVar#} and friends) duplicate nothing and are ignored.
   */
  private static int contMvarOpsBounded(Codegen.Cont k, int bound) {
    int[] n = new int[1];
    countContMvarOps(k, n, bound);
    return n[0];
  }

  private static void countContMvarOps(Codegen.Cont k, int[] n, int bound) {
    if (n[0] > bound) {
      return;
    }
    if (k instanceof Codegen.Tail || k instanceof Codegen.ToBlock) {
      return;
    }
    if (k instanceof Codegen.Scrut s) {
      countExprMvarOps(s.caseE(), n, bound);
      if (n[0] <= bound) {
        countContMvarOps(s.outer(), n, bound);
      }
    }
  }

  private static void countExprMvarOps(Jstg.Expr e, int[] n, int bound) {
    if (n[0] > bound) {
      return;
    }
    switch (e) {
      case Jstg.App a -> {}
      case Jstg.LitE l -> {}
      case Jstg.ConE c -> {}
      case Jstg.OpE o -> {
        String opName = o.op().name();
        if ("takeMVar#".equals(opName) || "readMVar#".equals(opName) || "putMVar#".equals(opName)) {
          n[0]++;
        }
      }
      case Jstg.TickE t -> countExprMvarOps(t.body(), n, bound);
      case Jstg.CaseE c -> {
        countExprMvarOps(c.scrut(), n, bound);
        for (Jstg.Alt a : c.alts()) {
          if (n[0] > bound) {
            return;
          }
          countExprMvarOps(a.rhs(), n, bound);
        }
      }
      case Jstg.LetE l -> {
        // W10-6: see countExprNodes — Closure bodies duplicate with the
        // enclosing LetE, so nested blocking ops are charged transitively
        // (ConRhs carries no Exprs: 0 ops; anything else fails closed).
        for (Jstg.Bind b : l.binds()) {
          if (n[0] > bound) {
            return;
          }
          if (b.rhs() instanceof Jstg.Closure cl) {
            countExprMvarOps(cl.body(), n, bound);
          } else if (!(b.rhs() instanceof Jstg.ConRhs)) {
            n[0] = bound + 1;
            return;
          }
        }
        if (n[0] <= bound) {
          countExprMvarOps(l.body(), n, bound);
        }
      }
    }
  }

  /**
   * MV17-1 / RC-2 / INV-STACK-003: blocking {@code takeMVar#}/{@code readMVar#}/
   * {@code putMVar#}. Non-tail continuations push a return frame carrying live
   * free variables before the RTS call. Put uses an explicit pending MVar/value
   * resume; take/read use {@link ghcjvm.rts.ContinueResume}. On CONTINUE without parking,
   * return through the same frame (or deliver to {@link Codegen.Tail}).
   */
  private static void emitMVarBlocking(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    String name = op.op().name();
    Primops.Spec spec = Primops.spec(name);
    List<Arg> args = op.args();
    boolean isPut = "putMVar#".equals(name);
    if (args.size() != (isPut ? 3 : 2)) {
      throw new Codegen.Failure(isPut
          ? name + " expects MVar#, value, and State# arguments"
          : name + " expects MVar# and State# arguments");
    }
    // W10-6: probe + second delivery copy on the fast-path hit; still far
    // below METHOD_CODE_MAX (the measured backstop lives in Codegen).
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 384);

    boolean hasValue = !isPut; // take/read deliver r[0]
    Codegen.Val mvar = ctx.argVal(args.get(0), m);
    if (!mvar.ref() || mvar.local() == null) {
      throw new Codegen.Failure(name + " expects an MVar# reference local");
    }
    Codegen.Val putArg = null;
    if (isPut) {
      putArg = ctx.argVal(args.get(1), m);
      if (!putArg.ref() || putArg.local() == null) {
        throw new Codegen.Failure("putMVar# expects a lifted value local");
      }
    }

    boolean nonTail = !(k instanceof Codegen.Tail);

    CodeBuilder cb = m.cb;
    // W10-6 (P1 INV-HEAP-002): synchronous inline fast path. Take/read
    // return the payload Object on the operand stack — never staged through
    // f.r — so generated code moves it straight into a Java local and a
    // continuation that discards the value leaves no stale guest reference
    // for resumeSnap()/WeakTrace. A miss leaves MVar.FAST_MISS on the stack;
    // slowPop pops it and falls into the exact slow path below. Put keeps
    // its boolean probe (VOID result); the put value comes from the caller's
    // local and the caller fiber's registers are never touched on any hit.
    // On a hit control jumps straight to the shared inline continuation
    // delivery with no return frame, no clearResultBank, no resume install,
    // and no Dispatcher round trip. The slow path below runs unchanged (for
    // Tail, hit and slow-CONTINUE share the same delivery; the slow path is
    // kept exact and the miss branch jumps past the probe).
    //
    // W10-6 (P2): the probe duplicates the continuation (once inline here,
    // once in the slow path's return block). Tail never duplicates
    // (pushReturnFrameIfNeeded is a no-op), so Tail always probes; a
    // non-tail continuation probes only when small (see fastProbeOk),
    // otherwise only the single slow path is emitted.
    Label slow = cb.newLabel();
    boolean pushedReturnFrame = false;
    // Wave 44: whether this site emitted a synchronous probe. A probed miss
    // reaches the slow path with a verified non-takeable/non-puttable witness
    // (no safepoint, lock, or allocation between probe and slow entry on the
    // single carrier), so the slow entry may skip its optimistic pre-lock
    // claim via the takeMiss/putMiss/readMiss entries. An unprobed site jumps
    // straight to the slow path and keeps the full take/put/read entry (its
    // pre-lock claim may still hit lock-free).
    boolean probedSyncFast = fastProbeOk(k);
    if (probedSyncFast) {
      cb.aload(mvar.local().slot());
      cb.checkcast(Codegen.CD_MVAR);
      cb.aload(1);
      if (isPut) {
        cb.aload(putArg.local().slot());
        cb.invokevirtual(Codegen.CD_MVAR, "tryPutSyncFast", MT_TRY_PUT_SYNC_FAST);
        cb.ifeq(slow);
        ctx.deliver(List.of(), k, m);
      } else {
        if ("readMVar#".equals(name)) {
          cb.invokevirtual(Codegen.CD_MVAR, "tryReadSyncFast", MT_TRY_SYNC_FAST);
        } else {
          cb.invokevirtual(Codegen.CD_MVAR, "tryTakeSyncFast", MT_TRY_SYNC_FAST);
        }
        Label slowPop = cb.newLabel();
        cb.dup();
        cb.getstatic(Codegen.CD_MVAR, "FAST_MISS", CD_Object);
        cb.if_acmpeq(slowPop);
        List<Codegen.Val> fastResults = new ArrayList<>();
        if (fastResultUsed(k)) {
          for (int i = 0; i < spec.results(); i++) {
            if (spec.resultReps().get(i).isVoid()) {
              continue;
            }
            boolean ref = spec.resultIsRef(i);
            Codegen.Local r = m.alloc(ref);
            if (hasValue && ref) {
              cb.astore(r.slot());
            }
            fastResults.add(new Codegen.Val(r, null));
          }
        } else {
          // The continuation takes no value (empty join): drop the payload
          // instead of staging a root nobody consumes.
          cb.pop();
        }
        ctx.deliver(fastResults, k, m);
        cb.labelBinding(slowPop);
        cb.pop();
      }
    } else {
      // Wave 33H: zero-duplication fast path for large non-tail continuations
      // (modifyMVar_, withMVar, Handle locks, multi-MVar do-blocks). Push the
      // shared return frame ONCE before probing; on hit stage the payload into
      // f.r[0] (when consumed) and resume b<retLabel> directly under
      // tryEnterBoundedTail() with zero AST duplication, zero MVar monitor,
      // zero ContinueResume/MVarPutResume, and zero Dispatcher round trip. On
      // miss the return frame is already pushed and control falls straight into
      // the exact unmodified slow path below.
      Codegen cg = m.codegen();
      Codegen.PushedReturnFrame retFrame = cg.pushReturnFrameForInline(k, m);
      if (retFrame != null) {
        pushedReturnFrame = true;
        cb.aload(mvar.local().slot());
        cb.checkcast(Codegen.CD_MVAR);
        cb.aload(1);
        if (isPut) {
          cb.aload(putArg.local().slot());
          cb.invokevirtual(Codegen.CD_MVAR, "tryPutSyncFast", MT_TRY_PUT_SYNC_FAST);
          cb.ifeq(slow);
          cg.emitBoundedTailReturnBlock(retFrame.returnLabel(), m);
        } else {
          if ("readMVar#".equals(name)) {
            cb.invokevirtual(Codegen.CD_MVAR, "tryReadSyncFast", MT_TRY_SYNC_FAST);
          } else {
            cb.invokevirtual(Codegen.CD_MVAR, "tryTakeSyncFast", MT_TRY_SYNC_FAST);
          }
          Label slowPop = cb.newLabel();
          cb.dup();
          cb.getstatic(Codegen.CD_MVAR, "FAST_MISS", CD_Object);
          cb.if_acmpeq(slowPop);
          if (fastResultUsed(k)) {
            Codegen.Local r = m.alloc(true);
            cb.astore(r.slot());
            cb.aload(1);
            cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
            cb.iconst_0();
            cb.aload(r.slot());
            cb.aastore();
          } else {
            cb.pop();
          }
          cg.emitBoundedTailReturnBlock(retFrame.returnLabel(), m);
          cb.labelBinding(slowPop);
          cb.pop();
        }
      }
    }
    cb.labelBinding(slow);

    if (!pushedReturnFrame) {
      ctx.pushReturnFrameIfNeeded(k, m);
    }

    // The caller's live state is now explicit, before the staging bank resets.
    if (isPut) {
      cb.aload(1);
      cb.invokevirtual(Codegen.CD_FIBER, "clearResultBank", MT_VOID);
    }
    cb.aload(1);
    cb.invokestatic(isPut ? CD_PUT_RESUME : Codegen.CD_CONTINUE_RESUME,
        "frame", Codegen.MT_CONTINUE_FRAME);
    cb.putfield(Codegen.CD_FIBER, "next", Codegen.CD_INFO);
    if (isPut) {
      cb.aload(1);
      cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
      cb.iconst_0();
      cb.aload(mvar.local().slot());
      cb.aastore();
      cb.aload(1);
      cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
      cb.iconst_1();
      cb.aload(putArg.local().slot());
      cb.aastore();
    }
    cb.aload(mvar.local().slot());
    cb.checkcast(Codegen.CD_MVAR);
    cb.aload(1);
    // Wave 44: a probed miss (W10-6 inline probe or the Wave 33H shared-frame
    // probe, which both set probedSyncFast/pushedReturnFrame) enters through
    // the verified-window miss entries, skipping the full entry's optimistic
    // pre-lock claim that the probe already ruled out. An unprobed site keeps
    // the full entry. Both entries are total and correct for every cell
    // state; only the redundant pre-lock read differs.
    boolean missEntry = probedSyncFast || pushedReturnFrame;
    String method = isPut
        ? (missEntry ? "putMiss" : "put")
        : ("readMVar#".equals(name)
            ? (missEntry ? "readMiss" : "read")
            : (missEntry ? "takeMiss" : "take"));
    cb.invokevirtual(Codegen.CD_MVAR, method, Codegen.MT_MVAR_FIBER_I);
    Label cont = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.BLOCK);
    cb.if_icmpne(cont);
    cb.ireturn(); // BLOCK — ContinueResume resumes into the return frame (or caller)
    cb.labelBinding(cont);
    cb.pop(); // CONTINUE

    if (nonTail) {
      // Results already in fiber registers (r[0] for take/read). Enter return frame.
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }

    // Tail: deliver into caller registers.
    List<Codegen.Val> results = new ArrayList<>();
    for (int i = 0; i < spec.results(); i++) {
      if (spec.resultReps().get(i).isVoid()) {
        continue;
      }
      boolean ref = spec.resultIsRef(i);
      Codegen.Local r = m.alloc(ref);
      if (hasValue && ref) {
        cb.aload(1);
        cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
        cb.iconst_0();
        cb.aaload();
        cb.astore(r.slot());
      }
      results.add(new Codegen.Val(r, null));
    }
    ctx.deliver(results, k, m);
  }
}
