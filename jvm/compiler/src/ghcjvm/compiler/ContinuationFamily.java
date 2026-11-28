// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Unregistered control0# lowering with the actual normalized result bundle.
 * Shared result-bundle admission, registration and capture tracing are separate
 * adoption requirements; this family deliberately supplies no fixed Spec.
 */
public final class ContinuationFamily implements PrimopFamilySpi {
  // Independent descriptors avoid a Codegen/family class-initialization cycle.
  // The tag and op-facade classes named here must stay on the Loader's
  // runtime allowlist (See Note [Continuation classes on the Loader
  // allowlist] in Loader).
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_TAG = ClassDesc.of("ghcjvm.rts.PromptTag");
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.ContinuationOps");
  private static final MethodTypeDesc MT_CONTROL =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_TAG, CD_Object);
  private static final Map<String, Handler> HANDLERS =
      Map.of("control0#", ContinuationFamily::emitControl);
  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "control0#", (cb, args, results) -> {
        throw new IllegalStateException("control0# must be emitted by Codegen");
      });

  @Override public String id() { return "continuation"; }
  @Override public Map<String, Handler> handlers() { return HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return HANDLERS.keySet(); }
  @Override public Set<String> controlEffects() { return Set.of("control0#"); }

  /** Same receiver-shape derivation as Codegen's frozen valueReps contract. */
  private static List<Rep> receiver(Codegen.Cont k) throws Codegen.Failure {
    return switch (k) {
      case Codegen.Tail t -> throw new Codegen.Failure("tail has no fixed result bundle");
      case Codegen.ToBlock tb -> tb.valueReps();
      case Codegen.Scrut s -> {
        CaseE c = s.caseE();
        if (c.alts().isEmpty() || !c.altType().t().equals("multi")) {
          yield c.binder().reps();
        }
        Alt alt = c.alts().getLast();
        if (!alt.c().equals("data")) {
          throw new Codegen.Failure("control0#: multi-value case without a data alternative");
        }
        List<Rep> reps = new ArrayList<>();
        for (Binder b : alt.binders()) {
          reps.addAll(b.reps());
        }
        yield reps;
      }
    };
  }

  private static void emitControl(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    if (!op.op().k().equals("primop") || !op.op().name().equals("control0#")
        || op.args().size() != 3) {
      throw new Codegen.Failure("control0# expects three logical arguments");
    }
    // Normalized results omit State#/VOID; [] is a real zero-lane result.
    // BOXED is the Spec levity placeholder, not a concrete producer result.
    int words = 0;
    int refs = 0;
    for (Rep rep : op.resultReps()) {
      if (rep.isVoid() || rep.equals(Rep.BOXED)) {
        throw new Codegen.Failure("control0# expects concrete normalized result lanes");
      }
      if (rep.isRef()) {
        refs++;
      } else {
        words++;
      }
    }
    if (words > Abi.REGISTER_CAPACITY || refs > Abi.REGISTER_CAPACITY) {
      throw new Codegen.Failure("control0# result bundle exceeds registers per bank");
    }
    if (!(k instanceof Codegen.Tail) && !op.resultReps().equals(receiver(k))) {
      throw new Codegen.Failure("control0# result bundle differs from its continuation");
    }
    Arg state = op.args().get(2);
    // Prior Reader/Admission checks own exact logical types, including an
    // external zero-width declaration. The frozen SPI exposes local VOID proof
    // and physical lane kinds, not the external declaration table.
    if (!(state instanceof VarArg va) || m.locals.containsKey(va.id().key())
        || (va.id().isLocal() && !m.zeroWidth.contains(va.id().key()))) {
      throw new Codegen.Failure("control0# expects a zero-width State# argument");
    }
    Codegen.Val tag = ctx.argVal(op.args().get(0), m);
    Codegen.Val handler = ctx.argVal(op.args().get(1), m);
    if (!tag.ref() || tag.local() == null || !handler.ref() || handler.local() == null) {
      throw new Codegen.Failure("control0# expects reference-lane tag and handler locals");
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty("control0#"), 256);
    // Capture must see the entire enclosing receiver and its saved live banks.
    // Tail calls retain their caller's existing frame; no fixed receiver is
    // invented. Non-tail frames use the exact bundle checked above.
    ctx.pushReturnFrameIfNeeded(k, m);
    m.cb.aload(1);
    m.cb.aload(tag.local().slot());
    m.cb.checkcast(CD_TAG);
    m.cb.aload(handler.local().slot());
    m.cb.invokestatic(CD_OPS, "control0", MT_CONTROL);
    m.cb.ireturn();
  }
}
