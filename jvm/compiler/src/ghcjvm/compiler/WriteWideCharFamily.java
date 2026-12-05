// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Ordinary emitter for the mutable {@code writeWideCharOffAddr#} operation.
 * Formal State# positions remain in the Spec, but occupy no JVM slots.
 * The Addr helper scales the element index by four and stores the low
 * 32 bits of the Char# word lane. No parking or control dispatch is needed.
 */
public final class WriteWideCharFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_WRITE =
      MethodTypeDesc.of(CD_void, CD_long, CD_long);

  /**
   * B3 prim-misc slice: the row table stays {@code static final}; the
   * registries are static instances (no per-call {@code Map.of}/{@code
   * Set.of}); and the physical-slot arity refusal is a shared cold builder
   * so the hot entry stays well under the C2 {@code FreqInlineSize}
   * (325 B) budget.
   */

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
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
        "writewidechar " + op + " emitter physical slot arity: saw ("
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

  /**
   * B3 spec table: the write-wide-char rows (today one) share the single
   * reference-plus-index-plus-value store shape (the low 32 bits ride the
   * Char# word lane).
   */
  private record WideCharWriteSpec(String op, String method, MethodTypeDesc desc) {}

  private static final List<WideCharWriteSpec> WRITEWIDECHAR_SPECS = List.of(
      new WideCharWriteSpec("writeWideCharOffAddr#", "writeWideCharOff", MT_WRITE));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (WideCharWriteSpec spec : WRITEWIDECHAR_SPECS) {
      out.put(spec.op(), checked(spec.op(), 3, 0, (cb, args, results) -> {
        cb.aload(args[0]);
        cb.checkcast(CD_ADDR);
        cb.lload(args[1]);
        cb.lload(args[2]);
        cb.invokevirtual(CD_ADDR, spec.method(), spec.desc());
      }));
    }
    return Map.copyOf(out);
  }

  @Override
  public String id() {
    return "writewidechar";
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
