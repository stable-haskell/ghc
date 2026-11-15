// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 28: runtime-internal fast-apply receiver for unknown higher-order call
 * sites (TODO.md Wave 28; {@code ISO-05}/{@code ISO-08} guardrails in
 * {@code POST-W21-SENIOR-PERF-AND-ARCH-REVIEW.md} §2.4).
 *
 * <p>A {@link Closure} is a callable Haskell value reached through an opaque
 * (unknown-target) call site: the {@code 11.6%–15.5%} of higher-order sites
 * ({@code higher-order-pap:opaque-pap}, {@code parsec}, {@code real/eff/*})
 * whose target class the JIT cannot predict from the caller's bytecode. Guest
 * (generated-module) code references this type only through RTS-verified
 * module code: it is admitted by {@link Loader#RTS_ALLOWLIST} for that
 * purpose, and is <em>not</em> a public interop surface for arbitrary Java
 * callers ({@code INV-COMP-005}: raw Haskell closure references never escape
 * into arbitrary Java code; INV-FFI-001/002 still govern the native
 * boundary).
 *
 * <p>C2 {@code TypeProfileWidth = 2} discipline: at most two receiver classes
 * may flow through one typed fast-apply site. Today {@link Pap} is the single
 * (final) implementor, so every {@code apply1*}/{@code apply2*} site is
 * monomorphic and C2 inlines the receiver directly in registers, with one
 * bimorphic slot in reserve. A second implementor may be added only if no
 * site observes three or more receiver classes; polymorphic (3+) shapes are
 * never fanned out across virtual subclasses — they route through the single
 * flat {@code tableswitch} on {@link #shapeTag} inside {@link Pap} (the
 * ISO-05 lesson: {@link PapSpecializer} hidden classes stay for
 * monomorphic/bimorphic hot shapes only).
 *
 * <p>Method contract (mirrors {@link Apply} exactly): under-application
 * returns a larger {@link Pap} in {@code f.r[0]} with {@link Abi#RETURN};
 * exact-arity saturation installs lanes, sets {@code f.next} and returns
 * {@link Abi#CONTINUE} (or {@link Abi#YIELD} on fuel exhaustion); the
 * two-argument forms with one argument outstanding push the remaining apply
 * continuation and enter with the head argument. No method touches the
 * {@link Fiber} register banks to <em>dispatch</em>: the receiver is already
 * in a JVM register (the interface call), captured lanes install straight
 * from fields, and no {@code EvalBootstrap} PIC traffic is consulted.
 */
public interface Closure {
  /**
   * Small shape tag of this closure for the single flat polymorphic
   * dispatcher (a {@code tableswitch} on this value, never a virtual
   * fan-out). For {@link Pap}: flat captures {@code (nw, nr)} with {@code
   * nw <= 2 && nr <= 2} map to {@code nw * 3 + nr} ({@code 0..8});
   * array-backed captures map to {@code 9}.
   */
  int shapeTag();

  /** Apply one word-lane argument (typed fast path for {@code Apply.applyWord}). */
  int apply1W(Fiber f, long w);

  /** Apply one reference-lane argument (typed fast path for {@code Apply.applyRef}). */
  int apply1R(Fiber f, Object r);

  /** Apply two word-lane arguments (typed fast path for {@code Apply.applyWW}). */
  int apply2WW(Fiber f, long w0, long w1);

  /** Apply two reference-lane arguments (typed fast path for {@code Apply.applyRR}). */
  int apply2RR(Fiber f, Object r0, Object r1);

  /** Apply a word then a reference (typed fast path for {@code Apply.applyWR}). */
  int apply2WR(Fiber f, long w0, Object r1);

  /** Apply a reference then a word (typed fast path for {@code Apply.applyRW}). */
  int apply2RW(Fiber f, Object r0, long w1);
}
