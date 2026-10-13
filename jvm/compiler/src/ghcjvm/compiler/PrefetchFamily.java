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
 */
public final class PrefetchFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "prefetch";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // ByteArray# -> Int# -> State# s -> State# s: hint erased. The array
    // reference and the byte offset (any Int64, however out-of-bounds)
    // stay unread in their slots; nothing is dereferenced or checked.
    out.put("prefetchByteArray0#", (cb, a, r) -> {});
    out.put("prefetchByteArray1#", (cb, a, r) -> {});
    out.put("prefetchByteArray2#", (cb, a, r) -> {});
    out.put("prefetchByteArray3#", (cb, a, r) -> {});
    // MutableByteArray# s -> Int# -> State# s -> State# s: same erasure on
    // the same UNLIFTED carrier lane; frozen/mutable/pinned/aliased states
    // are all equally unread.
    out.put("prefetchMutableByteArray0#", (cb, a, r) -> {});
    out.put("prefetchMutableByteArray1#", (cb, a, r) -> {});
    out.put("prefetchMutableByteArray2#", (cb, a, r) -> {});
    out.put("prefetchMutableByteArray3#", (cb, a, r) -> {});
    // Addr# -> Int# -> State# s -> State# s: hint erased. The address token
    // (null, pure, static, or native) is never materialized, so no profile
    // can refuse and no offset can fault.
    out.put("prefetchAddr0#", (cb, a, r) -> {});
    out.put("prefetchAddr1#", (cb, a, r) -> {});
    out.put("prefetchAddr2#", (cb, a, r) -> {});
    out.put("prefetchAddr3#", (cb, a, r) -> {});
    // a -> State# s -> State# s: hint erased. The levpoly value (WHNF,
    // thunk, bottom, unlifted payload, or function closure) is never read
    // and never ENTERed, so evaluation is never forced; nonforcing by
    // construction exactly as the getCurrentCCS# dummy.
    out.put("prefetchValue0#", (cb, a, r) -> {});
    out.put("prefetchValue1#", (cb, a, r) -> {});
    out.put("prefetchValue2#", (cb, a, r) -> {});
    out.put("prefetchValue3#", (cb, a, r) -> {});
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return Set.of();
  }

  @Override
  public Set<String> controlEffects() {
    return Set.of();
  }
}
