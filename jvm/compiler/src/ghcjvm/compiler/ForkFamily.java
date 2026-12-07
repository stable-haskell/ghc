// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Set;

/** Ordinary emitter lowerings for the two fork primops. */
public final class ForkFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_FORK_OPS = ClassDesc.of("ghcjvm.rts.ForkOps");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_THREAD_ID = ClassDesc.of("ghcjvm.rts.ThreadId");
  private static final MethodTypeDesc MT_FORK = MethodTypeDesc.of(
      CD_THREAD_ID, CD_FIBER, ClassDesc.of("java.lang.Object"));
  private static final MethodTypeDesc MT_FORK_ON = MethodTypeDesc.of(
      CD_THREAD_ID, CD_FIBER, java.lang.constant.ConstantDescs.CD_long,
      ClassDesc.of("java.lang.Object"));

  @Override
  public String id() {
    return "forktwo";
  }

  // B3 bridge slice: static registries (no per-call Map.of/Set.of allocs).
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /**
   * B3 cold arity-refusal builder shared by both fork lanes (ArrayFamily
   * parity). The {@code checked} guard keeps only the length tests plus
   * the throw on the hot path; the message assembly and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the C2 {@code FreqInlineSize} budget. Previously a
   * short slot array surfaced as the JVM's own bounds refusal and a long
   * one was silently accepted; valid arities emit byte-identical bodies.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "fork ".concat(op).concat(" emitter physical slot arity: saw (")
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

  // Physical slot shapes (State# is zero-width and absent from both
  // arrays): fork# (2, 2, [LIFTED, VOID], [VOID, UNLIFTED]) takes the
  // action closure and returns the ThreadId# holder; forkOn#
  // (3, 2, [INT, LIFTED, VOID], [VOID, UNLIFTED]) adds the Int# CPU lane.
  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "fork#", checked("fork#", 1, 1, ForkFamily::emitFork),
      "forkOn#", checked("forkOn#", 2, 1, ForkFamily::emitForkOn));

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

  private static void emitFork(CodeBuilder cb, int[] args, int[] results) {
    cb.aload(1); // current Fiber
    cb.aload(args[0]); // action closure
    cb.invokestatic(CD_FORK_OPS, "fork", MT_FORK);
    cb.astore(results[0]);
  }

  private static void emitForkOn(CodeBuilder cb, int[] args, int[] results) {
    cb.aload(1); // current Fiber
    cb.lload(args[0]); // Int# CPU; unsigned reduction occurs in ForkOps
    cb.aload(args[1]); // action closure
    cb.invokestatic(CD_FORK_OPS, "forkOn", MT_FORK_ON);
    cb.astore(results[0]);
  }
}
