// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code prefetch} family (Goal 0024 Q-SCALAR-VEC prefetch arm): the 16
 * cache-hint primops {@code prefetchByteArray{N}#}, {@code
 * prefetchMutableByteArray{N}#}, {@code prefetchAddr{N}#}, {@code
 * prefetchValue{N}#} (N in 0..3) lower to pure erasure. Pinned semantics
 * (primops.txt.pp): on the PPC native backend prefetch*N is a no-op, and the
 * operations never change the answer to a pure computation; the only
 * specified effects are cache residency and timing, which stay outside
 * differential-conformance scope. {@code ReadWriteEffect} is an ordering
 * barrier, and the barrier is the ordered application itself (precedent:
 * {@code NoDuplicateFamily}; unread levpoly slot precedent: {@code
 * CcsFamily}; native-no-code precedent: {@code TouchFamily} minus the fence,
 * since no keep-alive is specified).
 *
 * <p>Every emitter below has an empty body: it never reads argument slots
 * (no ENTER, no bounds/null/pin checks, no RTS call), touches nothing on the
 * JVM operand stack, and delivers the zero-width state result exactly as
 * {@code noDuplicate#} does. Locality levels 0-3 lower identically. {@code
 * Primops} keeps the {@code Spec} shapes. Claims: {@code
 * primops/families/prefetch.json}.
 *
 * <p>B3 prim-misc slice: the sixteen erasure rows are a {@code static
 * final} name table lowered by one shared no-op body (zero per-emit
 * allocation); the registries are static instances (no per-call {@code
 * Map.of}/{@code Set.of}); and the physical-slot arity refusal is a
 * shared cold builder so every hot entry stays well under the C2 {@code
 * FreqInlineSize} (325 B) budget.
 */
public final class PrefetchFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "prefetch";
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

  /**
   * B3 cold arity-refusal builder shared by all sixteen erasure lanes (no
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
        "prefetch " + op + " emitter physical slot arity: saw ("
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

  /** B3 erasure row table: {primop, wantArgs}; every row takes zero results. */
  private static final String[][] PREFETCH_ROWS = {
    // ByteArray# -> Int# -> State# s -> State# s: hint erased. The array
    // reference and the byte offset (any Int64, however out-of-bounds)
    // stay unread in their slots; nothing is dereferenced or checked.
    {"prefetchByteArray0#", "2"},
    {"prefetchByteArray1#", "2"},
    {"prefetchByteArray2#", "2"},
    {"prefetchByteArray3#", "2"},
    // MutableByteArray# s -> Int# -> State# s -> State# s: same erasure on
    // the same UNLIFTED carrier lane; frozen/mutable/pinned/aliased states
    // are all equally unread.
    {"prefetchMutableByteArray0#", "2"},
    {"prefetchMutableByteArray1#", "2"},
    {"prefetchMutableByteArray2#", "2"},
    {"prefetchMutableByteArray3#", "2"},
    // Addr# -> Int# -> State# s -> State# s: hint erased. The address token
    // (null, pure, static, or native) is never materialized, so no profile
    // can refuse and no offset can fault.
    {"prefetchAddr0#", "2"},
    {"prefetchAddr1#", "2"},
    {"prefetchAddr2#", "2"},
    {"prefetchAddr3#", "2"},
    // a -> State# s -> State# s: hint erased. The levpoly value (WHNF,
    // thunk, bottom, unlifted payload, or function closure) is never read
    // and never ENTERed, so evaluation is never forced; nonforcing by
    // construction exactly as the getCurrentCCS# dummy.
    {"prefetchValue0#", "1"},
    {"prefetchValue1#", "1"},
    {"prefetchValue2#", "1"},
    {"prefetchValue3#", "1"},
  };

  /** B3 shared erasure body: one instance serves all sixteen rows. */
  private static final Primops.Emitter ERASE = (cb, a, r) -> {};

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // B3: one shared erasure shape over the PREFETCH_ROWS table; exact
    // per-row arities kept (locality levels 0-3 lower identically).
    for (String[] row : PREFETCH_ROWS) {
      String name = row[0];
      int wantArgs = Integer.parseInt(row[1]);
      out.put(name, checked(name, wantArgs, 0, ERASE));
    }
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
