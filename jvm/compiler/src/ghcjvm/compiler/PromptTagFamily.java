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

  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "newPromptTag#", (cb, args, results) -> {
        if (args == null || args.length != 0 || results == null || results.length != 1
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

  private static void emitPrompt(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    // Normalized OpE resultReps excludes the logical State# result. PromptOp
    // has exactly one LIFTED result, unlike control0#'s held result bundle.
    if (!op.op().name().equals("prompt#") || op.args().size() != 3
        || !op.resultReps().equals(LIFTED_RESULTS)) {
      throw failPromptArity();
    }
    Arg state = op.args().get(2);
    if (!(state instanceof VarArg va) || m.locals.containsKey(va.id().key())
        || (va.id().isLocal() && !m.zeroWidth.contains(va.id().key()))) {
      throw failPromptState();
    }
    Codegen.Val tag = ctx.argVal(op.args().get(0), m);
    Codegen.Val action = ctx.argVal(op.args().get(1), m);
    if (!tag.ref() || tag.local() == null || !action.ref() || action.local() == null) {
      throw failPromptLane();
    }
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
