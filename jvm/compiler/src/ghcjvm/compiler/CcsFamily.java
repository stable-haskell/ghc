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
import java.util.Objects;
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

  /*
   * Note [W207-01 Ccs Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The null-token emitters below index the physical slot arrays directly
   * (a[0], r[0]), so a short array used to surface as the JVM's own
   * bounds refusal with no op attribution, a null carrier or slot array
   * as a raw NullPointerException, a negative slot value was silently
   * emitted into the classfile far from the offending primop site, and a
   * long array was silently admitted. Both rows are therefore wrapped in
   * checked(op, body) (the AddrPointerAtomicFamily precedent) with
   * precedence null, arity, slot values, emit: a null carrier/slots
   * refuses with the attributed null diagnostic, an off-arity array with
   * an IllegalArgumentException naming the op and the saw/want shapes (a
   * null side saws -1 via slotCount, never 0, so it cannot alias a valid
   * zero-slot shape), and a negative or past-limit (> 0xFFFF, JVMS
   * max_locals is u2) slot value with the op-attributed slot diagnostic;
   * an exact-arity, in-bounds call delegates unchanged. Valid arities
   * emit byte-identical bodies (the dummy slot stays unread: nonforcing
   * by construction). The (null, [], []) audit probe refuses fail-closed
   * here like every other hardened family.
   */
  /*
   * B3 cold null-slot refusal: a null carrier or slot array refuses with
   * the attributed family text. The message keeps the op name and the
   * arity shape but deliberately avoids the {@code physical slot arity}
   * marker, which stays owned by the single cold arity builder above
   * (the w189 AllocCcsFiles one-builder pin).
   */
  private static IllegalArgumentException refuseNullSlots(String op) {
    return new IllegalArgumentException(
        "ccs ".concat(op).concat(
            " emitter null slot arity: saw null carrier or slots, want (1,1)"));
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
        "ccs ".concat(op).concat(" emitter slot index out of bounds: ")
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

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /**
   * Null/arity/slot-index guard: fail closed on malformed slots, delegate
   * unchanged otherwise. Both null-token rows carry 1 physical arg slot
   * (the unread dummy reference) and 1 physical result slot (the Addr
   * token).
   */
  private static Primops.Emitter checked(String op, Primops.Emitter body) {
    Objects.requireNonNull(op, "ccs op must not be null");
    Objects.requireNonNull(body,
        "ccs ".concat(op).concat(" emitter body must not be null"));
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op);
      }
      if (a.length != 1 || r.length != 1) {
        throw refuseCcsArity(op, slotCount(a), slotCount(r));
      }
      checkSlots(op, a, r);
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

  /** Null-list normalization: a null arg list normalizes to empty (arity refuses below). */
  private static List<Arg> handlerArgs(OpE op) {
    List<Arg> args = op.args();
    return args == null ? List.of() : args;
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
    // W207 fail-closed entry: a null carrier refuses with the attributed
    // op text instead of the JVM's own NullPointerException, and a null
    // arg/result list normalizes to empty (the arity gate below then
    // refuses) instead of aliasing any valid shape.
    Objects.requireNonNull(op, "clearCCS# op must not be null");
    Objects.requireNonNull(k, "clearCCS# continuation must not be null");
    Objects.requireNonNull(m, "clearCCS# method must not be null");
    Objects.requireNonNull(ctx, "clearCCS# context must not be null");
    List<Arg> args = handlerArgs(op);
    List<Rep> resultReps = op.resultReps() == null ? List.of() : op.resultReps();
    // Result `a` is result-poly (bare-var rule, catch# precedent): accept any
    // single non-void declared result; arity/void/count still refuse.
    if (args.size() != 2 || resultReps.size() != 1 || resultReps.get(0) == Rep.VOID) {
      throw failClearCcsArity();
    }
    Codegen.Val action = ctx.argVal(args.get(0), m);
    if (!action.ref() || action.local() == null) {
      throw failClearCcsLane();
    }
    if (action.local().slot() < 0 || action.local().slot() > MAX_LOCAL) {
      throw refuseSlot("clearCCS#", "arg", 0, action.local().slot());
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
