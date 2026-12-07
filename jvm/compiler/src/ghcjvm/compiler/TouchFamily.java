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
   * B3 cold slot-refusal builder. A right-sized array can still carry a
   * corrupt (negative) local index, which the classfile {@code aload}
   * would refuse without op attribution; the attributed refusal lives
   * here so the hot entry keeps its inline budget. Valid slots emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseSlot(String op, int slot) {
    return new IllegalArgumentException(
        "touch " + op + " emitter physical slot: saw index "
            + slot + ", want a non-negative arg slot");
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // touch#: a -> State# -> State# — the State# positions are zero-width,
    // so the slot arrays carry only the object reference. The fence-helper
    // call is the keep-alive sequence point; it returns void, so there is
    // no value to deliver. The index pin below fails a corrupt (negative)
    // local closed with op attribution instead of the classfile API's own
    // un-attributed refusal; unboxed/State# lane mismatches stay owned by
    // Admission plus the generic primop lane check (representative LIFTED
    // is a reference lane, VOID positions are skipped).
    out.put("touch#", checked("touch#", 1, 0, (cb, a, r) -> {
      if (a[0] < 0) {
        throw refuseSlot("touch#", a[0]);
      }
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
