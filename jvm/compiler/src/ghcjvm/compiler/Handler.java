// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.OpE;

/**
 * A Codegen-owned primop lowering: the S2 handler SPI (SPEC-GEN Round 3 (b),
 * SG2-2; package per the SG3-6 decision recorded on {@link CodegenCtx}).
 *
 * <p>S2b moves each private {@code Codegen.emit*} handler body onto the
 * {@code Handler} registered for its primop name(s) — a move-only step proven
 * by the S2 class-bytes golden — and the dispatch chain in
 * {@code Codegen.primop} becomes a {@code Map<String, Handler>} lookup filled
 * from {@link PrimopFamilySpi#handlers}.
 *
 * <p>Keying (external primop names): {@code catch#} takes the exception
 * family's catch handler; each {@code mask*} name takes its own handler
 * closing over its mask constant (today's {@code newMask} argument);
 * {@code takeMVar#}/{@code readMVar#}/{@code putMVar#} take the MVar blocking
 * handler, which keeps its {@code k instanceof Tail} split; and
 * {@code atomically#}/{@code retry#}/{@code catchRetry#} take the STM
 * handlers ({@code retry#} ignores {@code op} and {@code k}, as today).
 *
 * <p>Frozen: signature changes need an ADR or operator decision (R6 contract
 * discipline).
 */
/*
 * Note [B3 Compiler Support Perf]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Hot-path allocation discipline for the compiler support lane
 * (FrameBridge / PlanBridge / PlanCollectionBridge / Primops /
 * LocalFunctions / Wave9Region / Main driver helpers /
 * SourceDriver / SelfHostedBootstrapDriver / RefusalHistogram):
 * this SPI is already allocation-free by shape (a single-method
 * interface over a shared registry map built once per family, so
 * dispatch pays one hash lookup and no per-primop scan or wrapper).
 * No signature or dispatch change in this lane.
 */
@FunctionalInterface
public interface Handler {
  /**
   * Lower one codegen-owned primop application, emitting into {@code m}
   * exactly as the moved {@code Codegen.emit*} body does today.
   */
  void lower(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure;
}
