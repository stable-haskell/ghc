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
 * The {@code stablename} family (HELLO-STABLENAME, Goal 0025 AC8):
 * {@code makeStableName#} names a heap object (IND-chasing in
 * {@link ghcjvm.rts.StableTable#mkName}) and {@code stableNameToInt#}
 * projects the unique live-entry id. Neither parks nor needs Codegen-owned
 * dispatch; both fit the ordinary Spec-lane ABI. {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/stablename.json}.
 *
 * <p>GHC shapes (pinned {@code primops.txt.pp}): {@code makeStableName#
 * :: a_levpoly -> State# RealWorld -> (# State# RealWorld, StableName#
 * a_levpoly #)} saturates at (2, 2) and {@code stableNameToInt# ::
 * StableName# a_levpoly -> Int#} at (1, 1). The state positions are
 * zero-width, so the physical emitter slots are (1, 1) and (1, 1),
 * guarded by {@link #checked}.
 *
 * <p>{@code eqStableName# :: StableName# a -> StableName# b -> Int#} is
 * intentionally NOT a family row: it is not a GenPrimOp (no Spec row is
 * valid for it). The boot archive pins it as a library binding in
 * {@code GHC.Internal.Prim.PtrEq} whose body is a
 * {@code reallyUnsafePtrEquality#} primop application, so its lowering
 * flows through that guarded path instead of this family.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * hoisted descriptors, one shared emitter per shape, cold builders via
 * {@code .concat(...)}.
 *
 * <p>W208 hardening: the {@code checked} prologue additionally fails fast
 * with {@code Objects.requireNonNull} naming the op when the emitter body
 * (a wiring-time programming error) is absent, and the slot gate now
 * refuses past-limit values ({@code > 0xFFFF}, JVMS max_locals is u2) as
 * well as negatives. The {@code (null, [], [])} audit probe refuses
 * closed through the null-builder gate on both rows.
 */
public final class StableNameFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "stablename";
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

  private static final ClassDesc CD_STABLE_TABLE = ClassDesc.of("ghcjvm.rts.StableTable");
  private static final MethodTypeDesc MT_MAKE =
      MethodTypeDesc.of(CD_Object, CD_Object);
  private static final MethodTypeDesc MT_TO_INT =
      MethodTypeDesc.of(CD_long, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /** Fail closed on malformed physical slots, mirroring sibling families. */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "stablename ".concat(op).concat(" emitter physical slot arity: saw (")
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
        "stablename ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /**
   * B3 cold slot-bounds refusal: a negative or past-limit physical slot
   * would otherwise emit a corrupt classfile (or a verifier refusal far
   * from this site) instead of a fail-closed diagnostic at the offending
   * primop. Outlined so hot entries carry no error-string materialization.
   * The upper bound is JVMS max_locals (u2); the method frame itself stays
   * the verifier's domain.
   */
  private static IllegalArgumentException refuseSlot(String op, int slot) {
    return new IllegalArgumentException(
        "stablename ".concat(op).concat(" emitter bad physical slot: saw ")
            .concat(Integer.toString(slot)).concat(", want [0, 65535]"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * Slot-bounds guard: every physical slot must name a plausible method
   * local. Runs after the arity gate, so refused shapes keep their arity
   * diagnostic and only exact-arity calls reach the value scan.
   */
  private static void requireSlots(String op, int[] args, int[] results) {
    for (int s : args) {
      if (s < 0 || s > MAX_LOCAL) {
        throw refuseSlot(op, s);
      }
    }
    for (int s : results) {
      if (s < 0 || s > MAX_LOCAL) {
        throw refuseSlot(op, s);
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
    Objects.requireNonNull(op, "stablename emitter op must not be null");
    Objects.requireNonNull(body,
        "stablename ".concat(op).concat(" emitter body must not be null"));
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
    // makeStableName#: a -> State# -> (# State#, StableName# #)
    out.put("makeStableName#", checked("makeStableName#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_STABLE_TABLE, "makeStableName", MT_MAKE);
      cb.astore(r[0]);
    }));

    // stableNameToInt#: StableName# -> Int#
    out.put("stableNameToInt#", checked("stableNameToInt#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_STABLE_TABLE, "stableNameToInt", MT_TO_INT);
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
