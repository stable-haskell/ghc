// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code thread} family (Goal 0024 fork slice, first residents): {@code
 * myThreadId#} and {@code threadStatus#} over the ADR 0023 holder seam.
 * {@code Primops} keeps the {@code Spec} shapes. Claims: {@code
 * primops/families/thread.json}.
 */
public final class ThreadFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "thread";
  }

  private static final ClassDesc CD_THREADID = ClassDesc.of("ghcjvm.rts.ThreadId");
  private static final ClassDesc CD_THREADOPS = ClassDesc.of("ghcjvm.rts.ThreadOps");
  private static final MethodTypeDesc MT_FOR_FIBER = MethodTypeDesc.ofDescriptor(
      "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/ThreadId;");
  private static final MethodTypeDesc MT_STATUS = MethodTypeDesc.ofDescriptor(
      "(Lghcjvm/rts/ThreadId;)[I");

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // myThreadId#: State# RealWorld -> (# State# RealWorld, ThreadId# #)
    // (1, 2, [VOID], [VOID, UNLIFTED]). The state arg is zero-width (no
    // lane read); the running fiber is local slot 1 (getMaskingState#
    // precedent); ThreadId.forFiber is the H4 sole creation site + memo.
    // Bounded implementation choice vs ADR 0023 decision 3: the emitter
    // unconditionally invokes forFiber; the helper's fast path is the
    // volatile memo field load (no lock/allocation after memo), preserving
    // sole-site identity. The ADR's "no RTS call" refers to post-memo RTS
    // work, not call shape. Not a measured performance claim.
    out.put("myThreadId#", (cb, a, r) -> {
      cb.aload(1);
      cb.invokestatic(CD_THREADID, "forFiber", MT_FOR_FIBER);
      cb.astore(r[0]);
    });
    // threadStatus#: ThreadId# -> State# s -> (# State# s, Int#, Int#, Int# #)
    // (2, 4, [UNLIFTED, VOID], [VOID, INT, INT, INT]). Single ThreadOps.status
    // snapshot call; the triple unpacks to the three int lanes in order.
    out.put("threadStatus#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_THREADID);
      cb.invokestatic(CD_THREADOPS, "status", MT_STATUS);
      unpack(cb, r[0], 0, true);
      unpack(cb, r[1], 1, true);
      unpack(cb, r[2], 2, false);
    });
    return Map.copyOf(out);
  }

  private static void unpack(CodeBuilder cb, int slot, int index, boolean dup) {
    if (dup) {
      cb.dup();
    }
    cb.bipush(index);
    cb.iaload();
    cb.i2l();
    cb.lstore(slot);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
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
