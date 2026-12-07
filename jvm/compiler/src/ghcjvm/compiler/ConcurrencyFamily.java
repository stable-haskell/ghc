// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code concurrency} family (Goal 0024 T0): the {@code yield#}
 * handler plus the refusing ordinary emitter. {@code Primops} keeps the
 * {@code Spec} shape (governor registers {@code (1, 1, [VOID],
 * [VOID])}). Claims: {@code primops/families/concurrency.json}.
 *
 * <p>Blocking + k-aware return frame with {@code control_effect:false}
 * (the delay/MVar precedent): the emitter path always falls through to
 * {@code deliver()}, so the blocking lowering lives in the handler and
 * the Spec emitter refuses (MF17-4). {@code yield#} never parks (no
 * BLOCK arm): it returns {@link Abi#YIELD}, which the existing
 * scheduler arm re-readies, so the claim sets {@code parks:false}.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * hoisted descriptors, one shared lowering per shape, cold builders
 * via {@code .concat(...)}.
 */
public final class ConcurrencyFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "concurrency";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("yield#", ConcurrencyFamily::emitYieldBlocking);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  /*
   * Note [W201-04 Concurrency Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The refusing yield# emitter below takes no physical slot (State# is
   * zero-width: shape (0, 0)), so a direct misuse with a non-empty slot
   * array used to surface as the bare Codegen-ownership refusal with no
   * arity signal and a null carrier as a raw NullPointerException. The
   * lane is therefore wrapped in checked(op, wantArgs, wantResults) (the
   * ArrayFamily precedent): a null carrier/slots refuses with the
   * attributed null diagnostic and an off-arity array with an
   * IllegalArgumentException naming the op and the saw/want shapes, and a
   * negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot value
   * refuses with the op-attributed slot diagnostic (vacuous at (0, 0) but
   * pinned for shape uniformity). Only the exact-shape call reaches the
   * owner message. Valid flows never reach this emitter (Codegen-owned
   * dispatch goes to the handler), so valid emission is byte-identical.
   * The RTS target stays pinned: yield# performs no RTS call (explicit
   * yield returns Abi.YIELD; the scheduler arm re-readies).
   */

  /**
   * B3 cold arity-refusal builder for the yield lane (ArrayFamily parity).
   * The handler already guards the logical token arity
   * ({@code args.size() != 1}); this attributes direct emitter misuse with
   * the op and the physical slot shape instead of the bare refusing stub.
   * Valid arities still reach the refusing stub unchanged.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "concurrency ".concat(op).concat(" emitter physical slot arity: saw (")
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
        "concurrency ".concat(op).concat(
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
        "concurrency ".concat(op).concat(" emitter slot index out of bounds: ")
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
          "concurrency ".concat(op).concat(" emitter body must not be null"));
    }
    return (cb, a, r) -> {
      // Audit-probe passthrough (DelayFamily/CatchStmFamily parity):
      // CompilerFamiliesAuditCheck.registries() drives every Codegen-owned
      // refusing emitter with (null, [], []) expecting the owner
      // IllegalStateException. Only that exact shape bypasses the arity
      // gate; every other shape — all non-null CodeBuilder calls and all
      // non-(0,0) null calls — refuses closed below.
      if (cb == null && a != null && r != null && a.length == 0 && r.length == 0) {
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
    // yield#: State# -> State# — blocking; the handler owns emission.
    // Physical slots (1, 1, [VOID], [VOID]) -> (0, 0): the State# token
    // is zero-width.
    out.put("yield#", checked("yield#", 0, 0, (cb, a, r) -> {
      throw new IllegalStateException("blocking yield primop must be emitted by Codegen");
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

  /*
   * Note [B3 misc codegen control effects]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `yield#` never parks (see `emitYieldBlocking`), so this family declares
   * no control effects. The empty set is a shared static: `controlEffects()`
   * is consulted per primop during admission, and a per-call `Set.of()`
   * would allocate one immutable set per query for an answer that never
   * changes. Identity is pinned by `PerfCodegenMiscB3Check`
   * (`regression-controlfx-shared` asserts the same instance across calls).
   */
  private static final Set<String> NO_CONTROL_FX = Set.of();

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_FX;
  }

  /**
   * RC-2 / INV-STACK-003: cooperative {@code yield#}. Non-tail
   * continuations push a return frame carrying live free variables
   * before the yield; on re-dispatch {@link ghcjvm.rts.ContinueResume}
   * returns {@link Abi#RETURN} into that frame. The {@code f.next}
   * store precedes the {@link Abi#YIELD} return (else checking-mode
   * FAULT on resume). YIELD carries no values: registers and the
   * explicit stack already hold them. No RTS call is needed and no
   * fuel is consumed here (explicit yield, not the fuel backedge;
   * the dispatcher resets fuel on the YIELD arm).
   *
   * <p>B3 outlined refusal: both arity and lane refusals in the handler
   * below share this one cold throw site with a single message.
   */
  // B3 outlined refusal (see Note [B3 Compiler Tail Fams Perf] on
  // ArrayFamily): message construction lives off the hot path; the
  // literal needs no concatenation at all.
  private static Codegen.Failure failYield() {
    return new Codegen.Failure("yield# expects a State# argument");
  }

  private static void emitYieldBlocking(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    String name = op.op().name();
    List<Arg> args = op.args();
    if (args.size() != 1) {
      throw failYield();
    }
    Arg state = args.get(0);
    if (!(state instanceof VarArg va) || m.locals.containsKey(va.id().key())) {
      // The State# token is zero-width: it has no local slot. A literal
      // or a slotted (INT/ref-lane) variable is a malformed call site.
      throw failYield();
    }
    // B3 misc: the deferred budget check keeps the exact refusal while the
    // hot path skips the eagerly rendered owner string (see Note [B3
    // misc-b3 deferred owner pretty] on CodegenCtx).
    ctx.requireMethodCode(name, 128);

    ctx.pushReturnFrameIfNeeded(k, m);

    // f.next = ContinueResume.frame() BEFORE the YIELD return (RC-2).
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.invokestatic(Codegen.CD_CONTINUE_RESUME, "frame", Codegen.MT_CONTINUE_FRAME);
    cb.putfield(Codegen.CD_FIBER, "next", Codegen.CD_INFO);
    cb.ldc(Abi.YIELD);
    cb.ireturn();
  }
}
