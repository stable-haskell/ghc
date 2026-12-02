// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;

import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code annotatestack} family (Goal 0028 writer slice 0028-annotstack,
 * corrected by 0028-annotcorr): {@code annotateStack#} (primops row 713, vendor
 * {@code primops.txt.pp AnnotateStackOp}, out_of_line=True). Pinned shape
 * {@code b -> (State# s -> (# State# s, a_reppoly #)) -> State# s -> (#
 * State# s, a_reppoly #)}: push an {@link ghcjvm.rts.AnnotateStackFrame}
 * carrying the annotation, enter the inner action; the frame pops itself on
 * return and on unwind and forwards the {@code a_reppoly} result registers
 * untouched.
 *
 * <p>Emission mirrors {@code mask#} (push frame, enter nullary action; the
 * {@code State#} positions are zero-width and take no slots) with no mask
 * transition: the fiber travels at local 1 by the block-method convention.
 * Out-of-line by contract: the handler performs the frame-install primcall and
 * never inline-expands the action.
 *
 * <p>Result-shape handling is exact per-site geometry (0028-annotcorr). The
 * frame is result-transparent, so the dispatcher admits the site's live result
 * registers only when the pushed descriptor declares them. The handler counts
 * the operation's physical result lanes ({@code op.resultReps()}: one word
 * register per non-void non-reference lane, one reference register per
 * non-void reference lane, zero width per void lane) and emits those counts as
 * the {@code push} geometry constants; no blanket extent is ever declared.
 *
 * <p>Registration ({@code Spec}, {@code Primops}, admission, dispatch) stays
 * integrator-owned: this class is driven directly until then.
 */
public final class AnnotateStackFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "annotatestack";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("annotateStack#", AnnotateStackFamily::emitAnnotate);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_ANNOTATE_STACK_FRAME =
      ClassDesc.of("ghcjvm.rts.AnnotateStackFrame");

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    Primops.Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("annotateStack# must be emitted by Codegen");
    };
    out.put("annotateStack#", codegenOwned);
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

  @Override
  public Set<String> controlEffects() {
    return Set.of("annotateStack#");
  }

  /**
   * {@code annotateStack# annotation action s}: push the per-site {@link
   * ghcjvm.rts.AnnotateStackFrame} carrying {@code annotation}, enter {@code
   * action}. The frame pops itself on return and on unwind and forwards the
   * {@code a_reppoly} result untouched.
   */
  private static void emitAnnotate(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    if (op.args().size() != 3) {
      throw new Codegen.Failure("annotateStack# expects annotation, action, and State# arguments");
    }
    Codegen.Val annotation = ctx.argVal(op.args().get(0), m);
    Codegen.Val action = ctx.argVal(op.args().get(1), m);
    if (!annotation.ref() || annotation.local() == null
        || !action.ref() || action.local() == null) {
      throw new Codegen.Failure("annotateStack# expects reference-lane annotation and action locals");
    }
    List<Rep> results = op.resultReps();
    if (results == null) {
      throw new Codegen.Failure("annotateStack# needs result representations for its site geometry");
    }
    int words = 0;
    int refs = 0;
    for (Rep rep : results) {
      if (rep.isVoid()) {
        continue;
      }
      if (rep.isRef()) {
        refs++;
      } else {
        words++;
      }
    }
    if (words > Abi.REGISTER_CAPACITY || refs > Abi.REGISTER_CAPACITY) {
      throw new Codegen.Failure(
          "annotateStack# result geometry out of range: " + words + "W/" + refs + "R");
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty("annotateStack#"), 192);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(annotation.local().slot());
    cb.ldc(words);
    cb.ldc(refs);
    cb.invokestatic(CD_ANNOTATE_STACK_FRAME, "push",
        MethodTypeDesc.of(CD_boolean, EmitterSupport.CD_FIBER, CD_Object, CD_int, CD_int));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    ctx.enterNullary(action.local().slot(), m);
  }
}
