// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.Map;
import java.util.Set;

/**
 * Per-family lowering registry: the frozen family contract (SPEC-GEN R2 plus
 * Round 3 (b) SG2-2). S2b adds one implementing class per family — in this
 * package per the SG3-6 decision recorded on {@link CodegenCtx} — and fills
 * {@code Codegen}'s dispatch map from {@link #handlers}. Nothing here moves
 * behavior, so this interface compiles with {@code Codegen} untouched.
 *
 * <p>All maps and sets are keyed by external primop name. The S3 gates check
 * the bijection {@code codegenOwned() == handlers().keySet()} against the
 * family JSONs' {@code codegen_owned} flags (A1-2 now proves the JSON side
 * against the live Spec/Codegen dispatch it replaces), and the R8 AR-6 name
 * arm compares family-file claims against emitter keys plus codegen-owned
 * sets. The sets stay explicit members (rather than defaults derived from
 * the maps) so the AR-6 inputs keep R8's two-source independence.
 * {@code parks} stays a JSON-declared Codegen obligation with no Java set:
 * return-frame behavior lives in handler code, and S2b's SG3-7 golden covers
 * per-handler reachability (tail and non-tail positions) instead.
 *
 * <p>Naming (S2-2): this interface deliberately does not end in
 * {@code Family}. The SG16-6 reverse arm globs {@code *Family.java} in this
 * package, so a {@code *Family} SPI name would read as an undeclared S2b
 * family class once the check runs against the live tree.
 *
 * <p>Frozen: signature changes need an ADR or operator decision (R6 contract
 * discipline).
 *
 * <p>Note [B3 Misc Families Perf]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The B3 misc-families perf slice keeps every remaining primop-lowering
 * family allocation-free on the hot path without touching
 * {@code Codegen} or {@code PureWorkerLowering}:
 *
 * <ul>
 *   <li>{@code ClassDesc}, {@code MethodTypeDesc}, row tables, and empty
 *   registries are class-load {@code static final} constants, so the
 *   dispatch fill and the S3 gates query shared instances instead of
 *   allocating per instantiation or per emission.
 *   <li>Duplicated emit shapes live in exactly one shared emitter
 *   instance per shape (twins share identity, not just shape); row loops
 *   bind the row's op name, RTS entry, and descriptor to captured finals
 *   so the hot body carries no per-emission record dereference.
 *   <li>Every physical-slot arity refusal is outlined: hot entries carry
 *   only the length tests plus the throw ({@link #checked}), while
 *   message formatting plus exception construction sit in the shared cold
 *   builder ({@link #refuseArity}) so every hot entry stays well under
 *   the C2 {@code FreqInlineSize} (325 B) budget. Previously a short
 *   slot array surfaced as the JVM's own bounds refusal; valid arities
 *   emit byte-identical code.
 * </ul>
 *
 * <p>100% general-purpose: keyed only on lane shapes and slot identity;
 * zero workload, symbol, module, or constant recognition; zero new flags
 * (INV-QUAL-006).
 */
public interface PrimopFamilySpi {
  /** Family id, matching the family JSON's {@code family} key. */
  String id();

  /**
   * Codegen-owned lowerings by external primop name: the handler registry
   * (SG2-2). S2b fills {@code Codegen}'s dispatch map from these.
   */
  Map<String, Handler> handlers();

  /**
   * Plain-emitter lowerings by external primop name (R2). S2b moves the
   * {@code Primops} emitter lambdas here; {@code Primops} keeps the
   * {@code Spec} record, the lookup API and the digest.
   */
  Map<String, Primops.Emitter> emitters();

  /**
   * Codegen-owned names (R2): the Java side of the SG2-2 bijection. Must
   * equal {@link #handlers}' key set; S2b keeps both from one source.
   */
  Set<String> codegenOwned();

  /** Control-effect names (today's {@code Primops.isControlEffect} set). */
  Set<String> controlEffects();

  /**
   * B3 cold arity-refusal builder shared by every guarded misc family (no
   * per-name duplication). See Note [B3 Misc Families Perf].
   */
  static IllegalArgumentException refuseArity(
      String family, String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        family + " " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  static Primops.Emitter checked(String family, String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(family, op, a.length, r.length, wantArgs, wantResults);
      }
      body.emit(cb, a, r);
    };
  }
}
