// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Set;

/**
 * The {@code bytecontents} memory family: {@code byteArrayContents#} lowers
 * one ByteArray# reference to one Addr# reference. It has no State# position,
 * word lane, control effect or park. Claims:
 * {@code primops/families/bytecontents.json}.
 *
 * <p>The frozen RTS helper owns frozen/pinned validation, canonical storage
 * and owner lifetime. The emitter forwards the supplied slots; the integration
 * owner registers its Spec shape in Primops.
 *
 * <p>B3 intword slice: the descriptor stays {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so the hot entry stays well under the C2 {@code FreqInlineSize} (325 B)
 * budget.
 */
public final class ByteArrayContentsFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_BYTEARRAY_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_CONTENTS = MethodTypeDesc.of(CD_ADDR, CD_Object);

  // B3 intword static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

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
        "bytecontents ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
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
      "byteArrayContents#", checked("byteArrayContents#", 1, 1, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.invokestatic(CD_BYTEARRAY_OPS, "byteArrayContents", MT_CONTENTS);
        cb.astore(r[0]);
      }));

  @Override
  public String id() {
    return "bytecontents";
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
