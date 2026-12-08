// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Emitters for makeStablePtr#, deRefStablePtr#, and eqStablePtr#.
 *
 * <p>GHC shapes (pinned {@code primops.txt.pp}): {@code makeStablePtr#
 * :: a_levpoly -> State# RealWorld -> (# State# RealWorld, StablePtr#
 * a_levpoly #)} and {@code deRefStablePtr# :: StablePtr# a_levpoly ->
 * State# RealWorld -> (# State# RealWorld, a_levpoly #)} saturate at
 * (2, 2); {@code eqStablePtr# :: StablePtr# a_levpoly -> StablePtr#
 * a_levpoly -> Int#} saturates at (2, 1). The state positions are
 * zero-width, so the physical emitter slots carry only the reference
 * (and, for equality, both references) plus the single result: (1, 1),
 * (1, 1), (2, 1).
 *
 * <p>Arity refusal is emitter-owned ({@link #checked}): a malformed call
 * site fails closed with the codebase-standard physical-slot message,
 * never a bare {@code ArrayIndexOutOfBoundsException}. Carrier-type
 * refusal stays RTS-owned ({@code StablePtrOps} refuses corrupt, null,
 * foreign, stale, and freed carriers loudly); the emitted bytecode keeps
 * its exact one-call shape.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * hoisted descriptors, one shared emitter per shape, cold builders via
 * {@code .concat(...)}.
 */
public final class StablePtrFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "stableptr";
  }

  /**
   * B3 shared registries: the empty handler/ownership/effect queries each
   * built a fresh immutable per call; one static each serves every call.
   */
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> NO_OWNED = Set.of();
  private static final Set<String> NO_FX = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return EMPTY_HANDLERS;
  }

  private static final ClassDesc CD_STABLE_PTR_OPS = ClassDesc.of("ghcjvm.rts.StablePtrOps");
  private static final MethodTypeDesc MT_MAKE = MethodTypeDesc.of(CD_Object, CD_Object);
  // B3 shape table (see Note [B3 Compiler Tail Fams Perf]): deRef carries
  // the exact frozen (Object)->Object shape, so it shares the one make
  // instance (byte-identical emission).
  private static final MethodTypeDesc MT_DEREF = MT_MAKE;
  private static final MethodTypeDesc MT_EQUAL = MethodTypeDesc.of(CD_long, CD_Object, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /** Fail closed on malformed physical slots, mirroring sibling families. */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "stableptr ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /**
   * B3 cold null-builder refusal: a null {@code CodeBuilder} refuses with
   * an attributed {@code IllegalArgumentException} naming the op instead of
   * escaping as a raw {@code NullPointerException} inside the classfile
   * API. Outlined so hot entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseBuilder(String op) {
    return new IllegalArgumentException(
        "stableptr ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-bounds refusal: a negative or past-limit physical slot
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile (or a
   * verifier refusal far from this site). Outlined so hot entries carry
   * no error-string materialization.
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "stableptr ".concat(op).concat(" emitter bad physical slot: saw ")
            .concat(Integer.toString(slot)).concat(" at ").concat(lane)
            .concat(" ").concat(Integer.toString(position))
            .concat(", want [0, 65535]"));
  }

  /** Slot-bounds guard: every physical slot must name an allocated local. */
  private static void requireSlots(String op, int[] args, int[] results) {
    for (int i = 0; i < args.length; i++) {
      if (args[i] < 0 || args[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, args[i]);
      }
    }
    for (int i = 0; i < results.length; i++) {
      if (results[i] < 0 || results[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, results[i]);
      }
    }
  }

  /**
   * Arity guard: fail closed on malformed slots, delegate unchanged otherwise.
   * A null builder or null slot array refuses with an op-naming
   * {@code IllegalArgumentException} (a null side saws -1, never 0, so it
   * cannot alias a valid zero-slot shape); negative slots refuse via the
   * cold slot arm. An exact-arity, non-negative shape delegates unchanged,
   * so valid arities emit byte-identical bodies.
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "stableptr emitter op must not be null");
    Objects.requireNonNull(body,
        "stableptr ".concat(op).concat(" emitter body must not be null"));
    return (cb, a, r) -> {
      if (cb == null) {
        throw refuseBuilder(op);
      }
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      requireSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("makeStablePtr#", checked("makeStablePtr#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_STABLE_PTR_OPS, "make", MT_MAKE);
      cb.astore(r[0]);
    }));
    out.put("deRefStablePtr#", checked("deRefStablePtr#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_STABLE_PTR_OPS, "deRef", MT_DEREF);
      cb.astore(r[0]);
    }));
    out.put("eqStablePtr#", checked("eqStablePtr#", 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.invokestatic(CD_STABLE_PTR_OPS, "equal", MT_EQUAL);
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
    return NO_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_FX;
  }
}
