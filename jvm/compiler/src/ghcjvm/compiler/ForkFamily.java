// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Set;

/** Ordinary emitter lowerings for the two fork primops. */
public final class ForkFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_FORK_OPS = ClassDesc.of("ghcjvm.rts.ForkOps");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_THREAD_ID = ClassDesc.of("ghcjvm.rts.ThreadId");
  private static final MethodTypeDesc MT_FORK = MethodTypeDesc.of(
      CD_THREAD_ID, CD_FIBER, ClassDesc.of("java.lang.Object"));
  private static final MethodTypeDesc MT_FORK_ON = MethodTypeDesc.of(
      CD_THREAD_ID, CD_FIBER, java.lang.constant.ConstantDescs.CD_long,
      ClassDesc.of("java.lang.Object"));

  @Override
  public String id() {
    return "forktwo";
  }

  // B3 bridge slice: static registries (no per-call Map.of/Set.of allocs).
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /*
   * Note [W194-04 Fork Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (fork#
   * reads a[0]/r[0], forkOn# reads a[0..1]/r[0]), so a short array used
   * to surface as the JVM's own bounds refusal with no op attribution, a
   * null array as a raw NullPointerException, and a negative slot value
   * was silently emitted into the classfile far from the offending
   * primop site. Both lanes are therefore wrapped in checked(op,
   * wantArgs, wantResults) (the ArrayFamily precedent): a null
   * carrier/slots refuses with the attributed null diagnostic and an
   * off-arity array with an IllegalArgumentException naming the op and
   * the saw/want shapes, and a negative or past-limit (> 0xFFFF, JVMS
   * max_locals is u2) slot value refuses with the op-attributed slot
   * diagnostic. An exact-arity, in-bounds call delegates unchanged.
   * Valid arities emit byte-identical bodies. Capability routing stays
   * inside the RTS (forkOn# reduces the Int# CPU lane unsigned in
   * ForkOps); each lane pins its exact ForkOps entry target so that
   * audit stays bound.
   */

  /**
   * B3 cold arity-refusal builder shared by both fork lanes (ArrayFamily
   * parity). The {@code checked} guard keeps only the length tests plus
   * the throw on the hot path; the message assembly and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the C2 {@code FreqInlineSize} budget. Previously a
   * short slot array surfaced as the JVM's own bounds refusal and a long
   * one was silently accepted; valid arities emit byte-identical bodies.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "fork ".concat(op).concat(" emitter physical slot arity: saw (")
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
        "fork ".concat(op).concat(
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
        "fork ".concat(op).concat(" emitter slot index out of bounds: ")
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
          "fork ".concat(op).concat(" emitter body must not be null"));
    }
    return (cb, a, r) -> {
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

  // Physical slot shapes (State# is zero-width and absent from both
  // arrays): fork# (2, 2, [LIFTED, VOID], [VOID, UNLIFTED]) takes the
  // action closure and returns the ThreadId# holder; forkOn#
  // (3, 2, [INT, LIFTED, VOID], [VOID, UNLIFTED]) adds the Int# CPU lane.
  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "fork#", checked("fork#", 1, 1, ForkFamily::emitFork),
      "forkOn#", checked("forkOn#", 2, 1, ForkFamily::emitForkOn));

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }

  private static void emitFork(CodeBuilder cb, int[] args, int[] results) {
    cb.aload(1); // current Fiber
    cb.aload(args[0]); // action closure
    cb.invokestatic(CD_FORK_OPS, "fork", MT_FORK);
    cb.astore(results[0]);
  }

  private static void emitForkOn(CodeBuilder cb, int[] args, int[] results) {
    cb.aload(1); // current Fiber
    cb.lload(args[0]); // Int# CPU; unsigned reduction occurs in ForkOps
    cb.aload(args[1]); // action closure
    cb.invokestatic(CD_FORK_OPS, "forkOn", MT_FORK_ON);
    cb.astore(results[0]);
  }
}
