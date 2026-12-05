// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Set;

/**
 * The {@code showbytes} fusion family: {@code integerToStringBytes#} lowers
 * one lifted {@code Integer} reference to one {@code ByteArray#} reference
 * holding the exact ASCII show bytes (or an empty array for invalid inputs),
 * and {@code foldByteArrayLinear#} lowers one {@code ByteArray#} plus four
 * {@code Int#} coefficients to one {@code Int#} affine byte-fold. Both have
 * no State# position, control effect or park. Claims:
 * {@code primops/families/showbytes.json}.
 *
 * <p>The RTS helpers own rendering, canonical validation and the empty-on-
 * invalid contract; they never force their arguments. The emitters forward
 * the supplied slots; the integration owner registers each Spec shape in
 * Primops.
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class ShowBytesFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_BIGNATOPS = ClassDesc.of("ghcjvm.rts.BigNatOps");
  private static final ClassDesc CD_BA = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final MethodTypeDesc MT_BOXED = MethodTypeDesc.of(CD_BA, CD_Object);
  private static final MethodTypeDesc MT_FOLD_LINEAR = MethodTypeDesc.of(
      CD_long, CD_Object, CD_long, CD_long, CD_long, CD_long);

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /**
   * B3 cold arity-refusal builder shared by both showbytes lanes (no
   * per-name duplication). The {@code checked} guard keeps only the length
   * tests plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "showbytes " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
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

  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "integerToStringBytes#", checked("integerToStringBytes#", 1, 1, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.invokestatic(CD_BIGNATOPS, "integerToStringBytesBoxed", MT_BOXED);
        cb.astore(r[0]);
      }),
      "foldByteArrayLinear#", checked("foldByteArrayLinear#", 5, 1, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.lload(a[1]);
        cb.lload(a[2]);
        cb.lload(a[3]);
        cb.lload(a[4]);
        cb.invokestatic(CD_BIGNATOPS, "foldByteArrayLinear", MT_FOLD_LINEAR);
        cb.lstore(r[0]);
      }));

  @Override
  public String id() {
    return "showbytes";
  }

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
}
