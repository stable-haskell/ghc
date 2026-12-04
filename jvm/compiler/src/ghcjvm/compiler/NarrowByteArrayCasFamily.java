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

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (CasRow row : CAS_ROWS) {
      out.put(row.primop(), emitter(row.method()));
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
  @Override public Map<String, Handler> handlers() { return Map.of(); }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return Set.of(); }
  @Override public Set<String> controlEffects() { return Set.of(); }
}
