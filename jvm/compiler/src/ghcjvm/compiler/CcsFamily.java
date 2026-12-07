// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code ccs} family (PRIMOP-FAM-CCS, post-S2b): {@code getCurrentCCS#},
 * {@code getCCSOf#}, and {@code clearCCS#} in the supported nonprofiling
 * profile. Pinned semantics (primops.txt.pp, {@code StgToCmm/Prim.hs},
 * {@code rts/PrimOps.cmm}): without profiling the CCS queries return NULL
 * and {@code clearCCS# m} is a transparent apply of {@code m}.
 *
 * <p>{@code getCurrentCCS#} and {@code getCCSOf#} share the shape
 * ({@code a -> State# s -> (# State# s, Addr# #)}, saturated (2, 2)): the
 * dummy/object argument prevents floating and must not be forced. The bare
 * {@code a} is kind {@code Type} (exact {@link Jstg.Rep#LIFTED}, not
 * {@code a_levpoly}: {@code touch#} is the levpoly mirror, CCS is not), so
 * admission accepts the lifted lane only; the emitter never reads the
 * argument slot, so no lane assumption and no ENTER can occur. The lowering materializes
 * {@link ghcjvm.rts.Addr#nullAddr()} (the pure zero token) without running
 * user code. No profiling stack is fabricated and none is claimed.
 *
 * <p>{@code clearCCS#} ({@code (State# s -> (# State# s, a #)) -> State# s ->
 * (# State# s, a #)}, saturated (2, 2), {@code a} lifted) is a Codegen-owned
 * control-effect handler: push the return frame if needed, then enter the
 * nullary-after-erasure action via the frozen {@code CodegenCtx} pair
 * (the {@code emitMask} tail minus the {@code MaskFrame}). No CCS state is
 * read or written (none exists); profiling JSTG never reaches this handler
 * (closures carrying {@code ccs "singleton"} refuse upstream). The primop
 * itself never parks; any park status is the action's own, propagated via
 * the {@code ireturn} status like {@code catch#}/{@code mask*}.
 * {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/ccs.json}.
 */
public final class CcsFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "ccs";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("clearCCS#", CcsFamily::emitClearCCS);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_NULLADDR = MethodTypeDesc.of(CD_ADDR);

  /**
   * B3-CODEGEN-STACK: the two null-token emitters share one frozen body (the
   * nullAddr call plus the result store), so one static body plus one frozen
   * per-row guard serves both rows instead of two identical per-row lambdas.
   */
  private static final Primops.Emitter EMIT_NULL_ADDR = (cb, a, r) -> {
    cb.invokestatic(CD_ADDR, "nullAddr", MT_NULLADDR);
    cb.astore(r[0]);
  };

  /**
   * B3-CODEGEN-STACK cold arm: slot-arity refusal construction lives off the
   * hot path (the word-emitter discipline). A short result array previously
   * surfaced as the JVM's own {@code ArrayIndexOutOfBoundsException}, while a
   * short argument array emitted silently (the dummy slot is never read).
   */
  private static IllegalArgumentException refuseCcsArity(String op, int args, int results) {
    return new IllegalArgumentException(
        "ccs " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (1,1)");
  }

  /**
   * Arity guard: fail closed on malformed slots, delegate unchanged
   * otherwise. Both null-token rows carry 1 physical arg slot (the unread
   * dummy reference) and 1 physical result slot (the Addr token).
   */
  private static Primops.Emitter checked(String op, Primops.Emitter body) {
    return (cb, a, r) -> {
      if (a.length != 1 || r.length != 1) {
        throw refuseCcsArity(op, a.length, r.length);
      }
      body.emit(cb, a, r);
    };
  }

  /**
   * B3-CODEGEN-STACK: the control-effect set is frozen, so one static
   * instance serves every query instead of a fresh {@code Set.of} per call.
   * The codegen-owned set is likewise one shared instance instead of a
   * fresh {@code keySet} view per query (See Note [B3 Misc Families Perf]
   * on {@link PrimopFamilySpi}).
   */
  private static final Set<String> CONTROL_EFFECTS = Set.of("clearCCS#");
  private static final Set<String> OWNED = Set.copyOf(HANDLERS.keySet());

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // getCurrentCCS#: a -> State# -> (# State#, Addr#) — the State#
    // positions are zero-width, so the slot arrays carry the dummy
    // reference (never read: nonforcing by construction) and the Addr
    // result. Nonprofiling profile: always the null token.
    out.put("getCurrentCCS#", checked("getCurrentCCS#", EMIT_NULL_ADDR));
    // getCCSOf#: a -> State# -> (# State#, Addr#) — ordinary emitter
    // mirroring getCurrentCCS# (nullAddr, unread slot, nonforcing).
    // 1 physical arg slot (unread object ref), 1 physical result slot.
    out.put("getCCSOf#", checked("getCCSOf#", EMIT_NULL_ADDR));
    // clearCCS#: Codegen owns transparent-apply emission.
    out.put("clearCCS#", (cb, a, r) -> {
      throw new IllegalStateException("clearCCS# must be emitted by Codegen");
    });
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return CONTROL_EFFECTS;
  }

  /** B3-CODEGEN-STACK cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failClearCcsArity() {
    return new Codegen.Failure("clearCCS# expects two arguments and one non-void result");
  }

  /** B3-CODEGEN-STACK cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failClearCcsLane() {
    return new Codegen.Failure("clearCCS# expects a reference-lane action local");
  }

  /** B3-CODEGEN-STACK cold arm: state-token refusal construction lives off the hot path. */
  private static Codegen.Failure failClearCcsState() {
    return new Codegen.Failure("clearCCS# expects a State# token");
  }

  /**
   * A trailing {@code State#} token the pinned JSTG threads explicitly: a
   * zero-width local, or the unslotted {@code void#}/{@code realWorld#}
   * globals from {@code GHC.Internal.Prim}. Anything else at the token
   * position refuses (the state would otherwise be silently ignored by the
   * transparent apply).
   */
  private static boolean trailingStateToken(Arg arg, Codegen.Method m) {
    if (!(arg instanceof VarArg va)) {
      return false;
    }
    if (va.id().isLocal()) {
      return m.zeroWidth.contains(va.id().key());
    }
    if (m.locals.containsKey(va.id().key())) {
      return false;
    }
    String name = va.id().name();
    return ("void#".equals(name) || "realWorld#".equals(name))
        && "GHC.Internal.Prim".equals(va.id().module())
        && "ghc-internal".equals(va.id().unit());
  }

  /**
   * {@code clearCCS# action s}: transparent apply. Push the continuation
   * return frame if needed, then enter the nullary-after-erasure action.
   * The trailing {@code State#} token carries no value but is validated
   * (anything else at the token position refuses). Tail/non-tail,
   * block/yield/raise propagation, and async behavior are the existing
   * call machinery's, unchanged.
   */
  private static void emitClearCCS(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    // Result `a` is result-poly (bare-var rule, catch# precedent): accept any
    // single non-void declared result; arity/void/count still refuse.
    if (op.args().size() != 2 || op.resultReps().size() != 1
        || op.resultReps().get(0) == Rep.VOID) {
      throw failClearCcsArity();
    }
    Codegen.Val action = ctx.argVal(op.args().get(0), m);
    if (!action.ref() || action.local() == null) {
      throw failClearCcsLane();
    }
    if (!trailingStateToken(op.args().get(1), m)) {
      throw failClearCcsState();
    }
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode("clearCCS#", 192);
    ctx.pushReturnFrameIfNeeded(k, m);
    ctx.enterNullary(action.local().slot(), m);
  }
}
