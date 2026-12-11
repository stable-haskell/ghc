// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import java.lang.classfile.CodeBuilder;
import java.util.List;
import java.util.Set;
import java.util.function.Consumer;

/**
 * Frozen private-helper surface for {@link Handler} lowerings (SPEC-GEN S2a,
 * SG2-2; SG3-6 decision: family classes live in {@code ghcjvm.compiler}).
 *
 * <p>SG3-6 record: the review offered two readings — (a) keep family classes
 * in {@code ghcjvm.compiler}, or (b) a {@code ghcjvm.compiler.primops}
 * subpackage with {@code Cont}/{@code Method} opaque behind this context.
 * S2a takes (a): {@code Cont} (sealed), {@code Tail}, {@code Method} (a
 * non-static inner class), {@code Val} and {@code Local} are package-private,
 * so only the same package expresses today's
 * {@code Handler.lower(OpE, Cont, Method, CodegenCtx)} shape — including the
 * MVar handler's {@code k instanceof Tail} split — with zero visibility
 * widening and zero {@code Codegen} edits. Reading (b) would trade that for
 * opaque tokens plus a proxy layer inside {@code Codegen}, against the S2b
 * move-only spirit. Cost accepted: the 12 S2b family classes share the
 * compiler root package, and S4's {@code --java-dir} points at the compiler
 * source dir (see the A1-4 retarget).
 *
 * <p>The members below are exactly the {@code Codegen}-private helpers
 * the seven handlers use (traced per member): eight for the six handlers at
 * base {@code 540ee06b} (line numbers there), plus four for the in-flight
 * seventh handler {@code emitDataToTag} ({@code dataToTagSmall#}/
 * {@code dataToTagLarge#}, read at HELLO-DATATAG tip {@code ca724883},
 * which integrates before S2b). Everything else stays
 * {@code Codegen}-private. S2b provides this interface from {@code Codegen}
 * through a private inner adapter object delegating to the existing private
 * methods (S2-3: {@code Codegen} itself cannot implement it — the
 * same-named private helpers would have to widen to public). Handler bodies
 * move verbatim and keep using the following
 * directly (no context member needed): same-package types ({@code Cont},
 * {@code Tail}, {@code Method}, {@code Val}, {@code Local}, {@code Jstg.*}),
 * the package-visible {@code CD_*}/{@code MT_*} constants,
 * {@code Primops.spec} (MVar shapes), public
 * {@code ClassLimits.requireMethodCode}, {@code ghcjvm.rts.Abi}, and
 * {@code java.lang.constant.ConstantDescs.CD_boolean} (the value of
 * {@code Codegen}'s private {@code ghcjvm_boolean()} shorthand).
 *
 * <p>Frozen: signature changes need an ADR or operator decision (R6 contract
 * discipline).
 */
public interface CodegenCtx {
  /*
   * Note [B3 misc-b3 deferred owner pretty]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * (Operator decision for the P0 misc-b3 slice; the frozen S2a surface
   * above is unchanged.) Every blocking handler budgets its emission with
   * `ClassLimits.requireMethodCode(ctx.ownerPretty(name), N)` for a small
   * constant `N`, but `ownerPretty` renders the owner name eagerly even
   * though the budget check only reads it on the failure path. The
   * additive default below keeps the exact refusal (same exception, same
   * owner-attributed message via `ClassLimits.requireMethodCode`) while
   * building the name string only when the budget is actually exceeded;
   * the hot path pays one constant int compare. It is a `default` method
   * so `Codegen`'s private `CtxAdapter` needs no change. Handlers adopt it
   * one by one (misc-b3: `ConcurrencyFamily.emitYieldBlocking`); behavior
   * is pinned by `PerfCodegenMiscB3Check` (`positive-ctx-deferred-budget`
   * and `negative-ctx-budget-message`).
   *
   * <p>w293-e04: `UnpackClosureFamily.emitUnpackClosure` adopts this
   * deferred budget (replacing its eager
   * `ClassLimits.requireMethodCode(ctx.ownerPretty(name), 192)`), joining
   * the outlined cold shape guards in that family (see Note [W293 Unpack
   * Hot Emit Trim] there) and the 35 B hot helpers in `Codegen.Method`
   * (see Note [W293 Hot Allocator Inline Fit] in Codegen). The method
   * body stays a single constant compare plus a cold outlined refusal
   * (13 B), so Graal's 35 B MaxInlineSize and C2's frequent-inline budget
   * both admit it at every `unpackClosure#` emission site; the owner
   * string is rendered only when the 65535 budget is actually exceeded,
   * with the identical attributed refusal text.
   */
  /**
   * Budget {@code codeBytes} against {@link ClassLimits#METHOD_CODE_MAX},
   * attributing a refusal to {@code op}'s owner exactly as
   * {@code ClassLimits.requireMethodCode(ownerPretty(op), codeBytes)}
   * would. The owner string is rendered only on the failure path.
   */
  default void requireMethodCode(String op, int codeBytes) throws Codegen.Failure {
    if (codeBytes > ClassLimits.METHOD_CODE_MAX) {
      // B3: the refusal (owner rendering plus exception build) is outlined
      // (see Note [B3 Outlined Context Refusal]) so the hot path keeps one
      // constant int compare for C2 FreqInlineSize inlining.
      refuseOverBudget(this, op, codeBytes);
    }
  }

  /*
   * Note [B3 Outlined Context Refusal]
   *
   * <p>The over-budget refusal renders the owner name and builds the
   * attributed {@link Codegen.Failure} exactly as the pre-slice inline
   * {@code ClassLimits.requireMethodCode(ownerPretty(op), codeBytes)} call
   * did (same exception, same message). Living in a cold private helper,
   * only the failure path pays for the rendering; the hot path keeps one
   * constant int compare. No flag, no benchmark, symbol, or constant
   * recognition.
   */
  /** B3: cold over-budget refusal (see Note [B3 Outlined Context Refusal]). */
  private static void refuseOverBudget(CodegenCtx ctx, String op, int codeBytes)
      throws Codegen.Failure {
    ClassLimits.requireMethodCode(ctx.ownerPretty(op), codeBytes);
  }

  /*
   * Note [Sibling-Arm Slot Rewind Ctx Surface]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * (w284-s3c) Additive defaults over `Codegen.Method.slotCheckpoint` /
   * `rewindSlots` (see Note [Sibling-Arm Slot Rewind] in Codegen): the
   * frozen surface above is unchanged, `Codegen`'s private `CtxAdapter`
   * needs no override, and the eager tight-worker arms in `Codegen` itself
   * call these through its `ctx` field so the surface is exercised, not
   * dead. Handler families may adopt the same checkpoint discipline at
   * mutually exclusive arm sites one by one. An out-of-range checkpoint
   * fails closed with `Codegen.Failure`, exactly as an oversized budget.
   */
  /** w284-s3c: slot watermark for sibling-arm reuse (see Note above). */
  default int slotCheckpoint(Codegen.Method m) {
    return m.slotCheckpoint();
  }

  /** w284-s3c: rewind {@code m}'s next slot to {@code cp}; refuses cp outside [2, next]. */
  default void rewindSlots(Codegen.Method m, int cp) throws Codegen.Failure {
    m.rewindSlots(cp);
  }

  /**
   * Today's {@code Codegen.argVal} (Codegen.java:2687). Used by every handler
   * except {@code retry#}.
   */
  Codegen.Val argVal(Arg arg, Codegen.Method m) throws Codegen.Failure;

  /**
   * Today's {@code Codegen.pushReturnFrameIfNeeded} (Codegen.java:1846):
   * a no-op for a tail continuation, else pushes the {@code RETURN_POINT}
   * frame carrying live free variables (MV17-1/RC-2/INV-STACK-003). Used by
   * every handler except {@code retry#}.
   */
  void pushReturnFrameIfNeeded(Codegen.Cont k, Codegen.Method m) throws Codegen.Failure;

  /**
   * Today's {@code Codegen.enterNullary} (Codegen.java:1887). Used by every
   * handler except {@code retry#} and the MVar blocking handler
   * ({@code emitMVarBlocking} never calls it).
   */
  void enterNullary(int targetSlot, Codegen.Method m);

  /**
   * Today's {@code Codegen.infoLoad} (Codegen.java:2639). Used by the
   * {@code catch#} handler (trampoline + pop-catch return point).
   */
  Consumer<CodeBuilder> infoLoad(int label);

  /**
   * Today's {@code Codegen.catchHandlerTrampoline} (Codegen.java:1984). Used
   * by the {@code catch#} handler.
   */
  int catchHandlerTrampoline();

  /**
   * Compiled-frame {@code catch#} success path: the pop-catch
   * {@code RETURN_POINT} declares {@code incoming} (the actual
   * {@code op.resultReps()} lanes) and discards popFrameInfo,
   * compiledCatchInfo, trampoline, handler, then savedMask, preserving
   * the result registers. Used by the {@code catch#} handler with the
   * compiled {@code CatchFrame.pushCompiled} layout.
   */
  int catchPopFrame(List<Rep> incoming);

  /**
   * Today's {@code Codegen.deliver} (Codegen.java:2011). Used by the MVar
   * blocking handler's tail path.
   */
  void deliver(List<Codegen.Val> vals, Codegen.Cont k, Codegen.Method m) throws Codegen.Failure;

  /**
   * The current method owner's pretty name for budget errors:
   * {@code owner == null ? fallback : owner.pretty()} (today inlined at each
   * handler's {@code ClassLimits.requireMethodCode} call site; all seven
   * handlers). Handlers keep calling public
   * {@code ClassLimits.requireMethodCode} directly.
   */
  String ownerPretty(String fallback);

  /**
   * Today's {@code Codegen.freeCont} (Codegen.java:2413). Used by the
   * {@code dataToTag#} handler: the continuation's free variables saved
   * across the ENTER.
   */
  Set<Ident> freeCont(Codegen.Cont k, Codegen.Method m) throws Codegen.Failure;

  /**
   * Today's {@code Codegen.laneCountsOfIdents} (Codegen.java:2984). Used by
   * the {@code dataToTag#} handler: word/ref lane counts of the saved
   * variables for the frame reserve.
   */
  int[] laneCountsOfIdents(List<Ident> ids, Codegen.Method m) throws Codegen.Failure;

  /**
   * Today's {@code Codegen.load} (Codegen.java:2669). Used by the
   * {@code dataToTag#} handler: pushes the ENTER target.
   */
  void load(Codegen.Val v, CodeBuilder cb);

  /**
   * HELLO-DATATAG's {@code Codegen.dataToTagReturnBlock} (Codegen.java:1914
   * at tip {@code ca724883}, integrating before S2b). Used by the
   * {@code dataToTag#} handler: builds the {@code RETURN_POINT} block that
   * restores the saved locals, reads the zero-indexed tag, and delivers to
   * the outer continuation. Its body keeps using block-building internals
   * ({@code newBlock}, {@code guarded}, {@code loadParam}) that stay
   * {@code Codegen}-private, so the whole builder sits behind this one
   * member; S2b's adapter delegates to it once HELLO-DATATAG lands.
   */
  int dataToTagReturnBlock(String name, Codegen.Cont k, List<Ident> saved, Codegen.Method m)
      throws Codegen.Failure;

  /**
   * TAGTOENUM's {@code Codegen.emitTagToEnum} (TAGTOENUM-FIX TC-R1, post-S2b
   * cut). Used by the {@code tagToEnum#} handler: the lowering resolves the
   * op's {@code result_tycon} through the {@code tycons}/{@code constructors}
   * tables, bounds-checks the tag, and jump-tables to the constructor with
   * {@code tag == t+1} (out-of-range raises through the {@code raise#}
   * protocol). Its body keeps using table/allocate/owner internals that stay
   * {@code Codegen}-private, so the whole lowering sits behind this one
   * member (the {@code dataToTagReturnBlock} precedent above).
   */
  void emitTagToEnum(OpE op, Codegen.Cont k, Codegen.Method m) throws Codegen.Failure;
}
