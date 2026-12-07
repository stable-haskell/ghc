// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Emitters for the 8/16-bit native address CAS operations.
 *
 * <p>Canonical location: {@code jvm/compiler/src/ghcjvm/compiler/}, with claims in
 * {@code primops/families/subwordaddrcas.json}. Pre-registration: the {@code Primops},
 * {@code Admission}, and {@code Loader} rows plus table implemented-flags are
 * coordinator-owned and land at integration.
 *
 * <p>B3 prim-misc slice: the row table and descriptor stay {@code static
 * final}; the registries are static instances (no per-call {@code
 * Map.of}/{@code Set.of}); and the physical-slot arity refusal is a
 * shared cold builder so every hot entry stays well under the C2 {@code
 * FreqInlineSize} (325 B) budget.
 */
public final class SubwordAddrCasFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.SubwordAddrCasOps");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_CAS =
      MethodTypeDesc.of(CD_long, CD_ADDR, CD_long, CD_long);

  /**
   * One row per width: the logical WORD8/WORD16 lanes ride 64-bit long
   * slots, so the mask is the width contract (low 8/16 bits). The
   * emitter truncates both CAS inputs to the mask before the call and
   * zero-extends the returned prior word with the same mask, so the
   * witness is the WORD8/WORD16-canonical old value however the RTS
   * entry widens its lane (return-old, never sign-extended).
   */
  private record CasRow(String primop, String method, long mask) {}

  private static final List<CasRow> CAS_ROWS = List.of(
      new CasRow("atomicCasWord8Addr#", "casWord8", 0xFFL),
      new CasRow("atomicCasWord16Addr#", "casWord16", 0xFFFFL));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /**
   * B3 cold arity-refusal builder shared by both CAS lanes (no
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
        "subwordaddrcas ".concat(op).concat(" emitter physical slot arity: saw (")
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

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (CasRow row : CAS_ROWS) {
      out.put(row.primop(), checked(row.primop(), 3, 1, emitter(row.method(), row.mask())));
    }
    return Map.copyOf(out);
  }

  /**
   * Width-guarded CAS lowering: both long-lane inputs are truncated to
   * the row mask before the call (low 8/16 bits, the WORD8/WORD16
   * contract), and the returned prior word is masked again so the
   * witness slot carries the zero-extended old value (return-old,
   * never sign-extended). Well-formed lanes (already in range) emit
   * identical behavior; stray high bits can no longer leak into the
   * comparison, the store, or the witness.
   */
  private static Primops.Emitter emitter(String method, long mask) {
    return (cb, args, results) -> {
      cb.aload(args[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(args[1]);
      cb.ldc(mask);
      cb.land();
      cb.lload(args[2]);
      cb.ldc(mask);
      cb.land();
      cb.invokestatic(CD_OPS, method, MT_CAS);
      cb.ldc(mask);
      cb.land();
      cb.lstore(results[0]);
    };
  }

  @Override public String id() { return "subwordaddrcas"; }
  @Override public Map<String, Handler> handlers() { return NO_HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return NO_CODEGEN_OWNED; }
  @Override public Set<String> controlEffects() { return NO_CONTROL_EFFECTS; }
}
