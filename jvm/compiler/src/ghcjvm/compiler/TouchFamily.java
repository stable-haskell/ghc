// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code touch} family (PRIMOP-FAM-TOUCH, post-S2b): {@code touch#}
 * ({@code a_levpoly -> State# s -> State# s}, saturated shape (2, 1)) keeps
 * the object alive across the state token. The representative Spec argument
 * is {@link Jstg.Rep#LIFTED} and the position is rep-polymorphic
 * ({@link Primops#argRepPoly}), so admission accepts any non-void document
 * lane; Codegen fails closed on a word lane in this reference position
 * (never silently miscompiled). The lowering is the RTS fence helper
 * {@link ghcjvm.rts.Thunk#touch(Object)}: the object reference is passed
 * to the helper, which runs {@link java.lang.ref.Reference#reachabilityFence(Object)}
 * inside the RTS package (generated code cannot name {@code
 * java.lang.ref.Reference} directly under the Loader allowlist), so the
 * object stays strongly reachable at least until the call executes, in
 * program order — the specified JVM counterpart of native {@code touch#}
 * (which emits no code but is {@code ReadWriteEffect} so the call is kept
 * and ordered). The helper never runs user code and never throws.
 * {@code Primops} keeps the {@code Spec} shape. Claims:
 * {@code primops/families/touch.json}.
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so the hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class TouchFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "touch";
  }

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_THUNK = ClassDesc.of("ghcjvm.rts.Thunk");
  private static final MethodTypeDesc MT_TOUCH =
      MethodTypeDesc.of(CD_void, CD_Object);

  /*
   * Note [W194-05 Touch Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitter below indexes the physical slot arrays directly, so a
   * short array used to surface as the JVM's own bounds refusal with no
   * op attribution, a null carrier or array as a raw
   * NullPointerException, and a negative or past-limit (> 0xFFFF, JVMS
   * max_locals is u2) slot value was silently emitted into the classfile
   * far from the offending primop site. Every row is therefore wrapped
   * in checked(op, wantArgs, wantResults) (the ArrayFamily/CharFamily
   * precedent): a null carrier/slots refuses with the attributed null
   * diagnostic, an off-arity array with an IllegalArgumentException
   * naming the op and the saw/want shapes, and a negative or
   * past-limit slot value with the op-attributed slot diagnostic. An
   * exact-arity, in-bounds call delegates unchanged. Valid arities
   * emit byte-identical code. The fence call below is the keep-alive
   * sequence point: the object reference is passed to the RTS helper
   * (which runs Reference.reachabilityFence in program order) before
   * the void return delivers the State# token, so the fence dominates
   * delivery and no reordering can strand the object.
   */

  /**
   * B3 cold arity-refusal builder. The {@code checked} guard keeps only the
   * length tests plus the throw on the hot path; the message concat and the
   * {@code IllegalArgumentException} construction live here so the hot
   * entry stays well under the 325 B C2 inline budget. Previously a short
   * slot array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "touch " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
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
        "touch " + op + " emitter physical slot arity: saw null carrier or slots, want ("
            + wantArgs + "," + wantResults + ")");
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder. A negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the arg
   * position, and the saw value instead of emitting a corrupt classfile
   * far from the offending primop site. The upper method-frame bound
   * stays the verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(String op, int position, int slot) {
    return new IllegalArgumentException(
        "touch " + op + " emitter physical slot: saw index "
            + slot + " at arg " + position + ", want a non-negative arg slot within [0, 65535]");
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, i, r[i]);
      }
    }
  }

  /** Guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "touch " + op + " emitter body must not be null");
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

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // touch#: a -> State# -> State# — the State# positions are zero-width,
    // so the slot arrays carry only the object reference. The fence-helper
    // call is the keep-alive sequence point; it returns void, so there is
    // no value to deliver. Corrupt slot values refuse in checkSlots above
    // with op attribution instead of the classfile API's own
    // un-attributed refusal; unboxed/State# lane mismatches stay owned by
    // Admission plus the generic primop lane check (representative LIFTED
    // is a reference lane, VOID positions are skipped).
    out.put("touch#", checked("touch#", 1, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_THUNK, "touch", MT_TOUCH);
    }));
    return Map.copyOf(out);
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
}
