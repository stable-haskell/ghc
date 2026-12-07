// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Source-prepared tag allocation and fixed lifted-result prompt# delimiter.
 * Shared Spec, registration, Loader and exact semantic-LEAF hooks remain Main's;
 * control0# and continuation capture are deliberately absent.
 */
public final class PromptTagFamily implements PrimopFamilySpi {
  // Self-contained descriptors: never read Codegen's static constants here.
  // The tag and op-facade classes named here must stay on the Loader's
  // runtime allowlist (See Note [Continuation classes on the Loader
  // allowlist] in Loader).
  private static final ClassDesc CD_PROMPT_TAG = ClassDesc.of("ghcjvm.rts.PromptTag");
  private static final MethodTypeDesc MT_FRESH = MethodTypeDesc.of(CD_PROMPT_TAG);
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_PROMPT_OPS = ClassDesc.of("ghcjvm.rts.PromptTagOps");
  private static final MethodTypeDesc MT_PROMPT =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_PROMPT_TAG, CD_Object);
  /**
   * B3 shared ownership set: {@code controlEffects()} returned a fresh
   * {@code Set.of("prompt#")} per query; one static serves every call.
   */
  private static final Set<String> CONTROL_FX = Set.of("prompt#");
  /**
   * B3 hoisted result shape: the handler below rebuilt this single-element
   * list on every {@code prompt#} emission; the shape is frozen.
   */
  private static final List<Rep> LIFTED_RESULTS = List.of(Rep.LIFTED);
  private static final Map<String, Handler> HANDLERS =
      Map.of("prompt#", PromptTagFamily::emitPrompt);

  /*
   * Note [W194-05 PromptTag Handler Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The newPromptTag# emitter indexes the physical slot arrays directly
   * and the prompt# handler resolves JVM locals, so a null carrier
   * used to surface as the JVM's own NullPointerException with no op
   * attribution, and a negative or past-limit slot value was silently
   * emitted into the classfile far from the offending primop site. The
   * emitter therefore pins the carrier first (a null builder or slot
   * array refuses with the attributed text), then the exact (0, 1)
   * shape and the u2 result bound; the handler pins the carrier, then
   * the exact (3, [LIFTED]) shape, then the zero-width State# pin, then
   * the tag/action lane check, and only then the u2 slot bounds. The
   * State#-before-lanes order is deliberate and pinned: prompt#'s
   * state token is operand-final, so the token check reads before the
   * lane resolution. The PromptTagOps.prompt call is the delimiter
   * sequence point; the return-frame push precedes the call and the
   * call dominates the token return.
   */

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "newPromptTag#", (cb, args, results) -> {
        // The carrier gate keeps the pinned refusal text: a null builder
        // or slot array is the same malformed invocation as a bad shape.
        if (cb == null || args == null || results == null) {
          throw new IllegalArgumentException(
              "newPromptTag#: need zero normalized args and one reference result local");
        }
        if (args.length != 0 || results.length != 1
            || results[0] < 0 || results[0] > 65534) {
          throw new IllegalArgumentException(
              "newPromptTag#: need zero normalized args and one reference result local");
        }
        cb.invokestatic(CD_PROMPT_TAG, "fresh", MT_FRESH);
        cb.astore(results[0]);
      },
      "prompt#", (cb, args, results) -> {
        throw new IllegalStateException("prompt# must be emitted by Codegen");
      });

  @Override public String id() {
    return "prompttag";
  }

  @Override public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  @Override public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override public Set<String> codegenOwned() {
    return HANDLERS.keySet();
  }

  @Override public Set<String> controlEffects() {
    return CONTROL_FX;
  }

  /** B3 cold arm: shape refusal construction lives off the hot path. */
  private static Codegen.Failure failPromptArity() {
    return new Codegen.Failure("prompt# expects three arguments and one lifted result");
  }

  /** B3 cold arm: state refusal construction lives off the hot path. */
  private static Codegen.Failure failPromptState() {
    return new Codegen.Failure("prompt# expects a zero-width State# argument");
  }

  /** B3 cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failPromptLane() {
    return new Codegen.Failure("prompt# expects reference-lane tag and action locals");
  }

  /** B3 cold arm: slot-bound refusal construction lives off the hot path. */
  private static Codegen.Failure failPromptSlot(String lane, int slot) {
    return new Codegen.Failure("prompt# slot index out of bounds: " + lane
        + " saw " + slot + ", want [0, 65535]");
  }

  /**
   * B3 cold carrier gate: a null carrier (op, continuation, method, or
   * context) is a malformed lowering. Outlined so the hot entry keeps
   * its C2 {@code FreqInlineSize} (325 B) budget.
   */
  private static boolean isPromptMalformed(OpE op, Codegen.Cont k, Codegen.Method m,
      CodegenCtx ctx) {
    return op == null || k == null || m == null || ctx == null
        || op.op() == null || op.args() == null || op.resultReps() == null;
  }

  /**
   * B3 cold State# gate: the operand-final token check, outlined so the
   * hot entry keeps its inline budget. Gate order is unchanged
   * (State#-before-lanes).
   */
  private static void requirePromptState(OpE op, Codegen.Method m) throws Codegen.Failure {
    Arg state = op.args().get(2);
    if (!(state instanceof VarArg va) || m.locals.containsKey(va.id().key())
        || (va.id().isLocal() && !m.zeroWidth.contains(va.id().key()))) {
      throw failPromptState();
    }
  }

  /**
   * B3 cold u2 slot gate: the tag/action bounds check, outlined so the
   * hot entry keeps its inline budget. Runs after the lane check, so
   * refused lanes keep their lane diagnostic.
   */
  private static void requirePromptSlots(int tagSlot, int actionSlot) throws Codegen.Failure {
    if (tagSlot < 0 || tagSlot > MAX_LOCAL) {
      throw failPromptSlot("tag", tagSlot);
    }
    if (actionSlot < 0 || actionSlot > MAX_LOCAL) {
      throw failPromptSlot("action", actionSlot);
    }
  }

  private static void emitPrompt(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    // Normalized OpE resultReps excludes the logical State# result. PromptOp
    // has exactly one LIFTED result, unlike control0#'s held result bundle.
    if (isPromptMalformed(op, k, m, ctx)) {
      throw failPromptArity();
    }
    if (!op.op().name().equals("prompt#") || op.args().size() != 3
        || !op.resultReps().equals(LIFTED_RESULTS)) {
      throw failPromptArity();
    }
    requirePromptState(op, m);
    Codegen.Val tag = ctx.argVal(op.args().get(0), m);
    Codegen.Val action = ctx.argVal(op.args().get(1), m);
    if (!tag.ref() || tag.local() == null || !action.ref() || action.local() == null) {
      throw failPromptLane();
    }
    requirePromptSlots(tag.local().slot(), action.local().slot());
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode("prompt#", 256);
    // Save the enclosing continuation before the helper installs its delimiter.
    ctx.pushReturnFrameIfNeeded(k, m);
    m.cb.aload(1);
    m.cb.aload(tag.local().slot());
    m.cb.checkcast(CD_PROMPT_TAG);
    m.cb.aload(action.local().slot());
    m.cb.invokestatic(CD_PROMPT_OPS, "prompt", MT_PROMPT);
    m.cb.ireturn();
  }
}
