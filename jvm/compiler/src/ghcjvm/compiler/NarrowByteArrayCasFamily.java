// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Emitters for the 8/16-bit {@code MutableByteArray#} CAS operations.
 *
 * <p>Canonical location: {@code jvm/compiler/src/ghcjvm/compiler/}, with claims in
 * {@code primops/families/narrowbacas.json}. Pre-registration: the {@code Primops},
 * {@code Admission}, and {@code Loader} rows plus table implemented-flags are
 * coordinator-owned and land at integration.
 *
 * <p>B3 misc slice (See Note [B3 Misc Families Perf] on {@link
 * PrimopFamilySpi}): the descriptors and the row table stay {@code static
 * final}; the registries are static instances (no per-call {@code
 * Map.of}/{@code Set.of}); and the arity guard is the shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class NarrowByteArrayCasFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.NarrowByteArrayCasOps");
  private static final MethodTypeDesc MT_CAS =
      MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long);

  private record CasRow(String primop, String method) {}

  private static final List<CasRow> CAS_ROWS = List.of(
      new CasRow("casInt8Array#", "casInt8"),
      new CasRow("casInt16Array#", "casInt16"));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  // B3 misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (CasRow row : CAS_ROWS) {
      // B3: the arity guard is the shared SPI cold builder (previously a
      // short slot array surfaced as the JVM's own bounds refusal).
      out.put(row.primop(),
          PrimopFamilySpi.checked("narrowbacas", row.primop(), 4, 1, emitter(row.method())));
    }
    return Map.copyOf(out);
  }

  private static Primops.Emitter emitter(String method) {
    return (cb, args, results) -> {
      cb.aload(args[0]);
      cb.lload(args[1]);
      cb.lload(args[2]);
      cb.lload(args[3]);
      cb.invokestatic(CD_OPS, method, MT_CAS);
      cb.lstore(results[0]);
    };
  }

  @Override public String id() { return "narrowbacas"; }
  @Override public Map<String, Handler> handlers() { return NO_HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return NO_CODEGEN_OWNED; }
  @Override public Set<String> controlEffects() { return NO_CONTROL_EFFECTS; }
}
