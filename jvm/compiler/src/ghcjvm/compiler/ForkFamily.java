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

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return Map.of(
        "fork#", ForkFamily::emitFork,
        "forkOn#", ForkFamily::emitForkOn);
  }

  @Override
  public Set<String> codegenOwned() {
    return Set.of();
  }

  @Override
  public Set<String> controlEffects() {
    return Set.of();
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
