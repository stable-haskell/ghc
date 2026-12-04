// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * Sequentially consistent word/32/64 ByteArray atomics. Each emitter is a
 * single direct {@code invokestatic} into the {@code ByteArrayOps} lane with
 * no boxing and no heap allocation per call.
 * See Note [Atomic seqlock fast lane] in {@code ghcjvm.rts.ByteArray}.
 */
public final class ByteArrayAtomicFamily implements PrimopFamilySpi {
  private static final ClassDesc OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  private static final MethodTypeDesc OJ_J = MethodTypeDesc.of(CD_long, CD_Object, CD_long);
  private static final MethodTypeDesc OJJ_V = MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_long);
  private static final MethodTypeDesc OJJJ_J = MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long);
  private static final MethodTypeDesc OJJ_J = MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long);
  private static final Map<String, Primops.Emitter> EMITTERS = makeEmitters();

  private static Map<String, Primops.Emitter> makeEmitters() {
    Map<String, Primops.Emitter> e = new LinkedHashMap<>();
    e.put("atomicReadIntArray#", loadEmitter("atomicReadWord", OJ_J));
    e.put("atomicWriteIntArray#", storeEmitter("atomicWriteWord", OJJ_V));
    e.put("casIntArray#", (cb, a, r) -> cas(cb, a, r, "casWord", OJJJ_J));
    e.put("casInt32Array#", (cb, a, r) -> cas(cb, a, r, "casInt32", OJJJ_J));
    e.put("casInt64Array#", (cb, a, r) -> cas(cb, a, r, "casInt64", OJJJ_J));
    e.put("fetchAddIntArray#", (cb, a, r) -> fetch(cb, a, r, "fetchAddWord"));
    e.put("fetchSubIntArray#", (cb, a, r) -> fetch(cb, a, r, "fetchSubWord"));
    e.put("fetchAndIntArray#", (cb, a, r) -> fetch(cb, a, r, "fetchAndWord"));
    e.put("fetchOrIntArray#", (cb, a, r) -> fetch(cb, a, r, "fetchOrWord"));
    e.put("fetchXorIntArray#", (cb, a, r) -> fetch(cb, a, r, "fetchXorWord"));
    return Map.copyOf(e);
  }

  private static void cas(java.lang.classfile.CodeBuilder cb, int[] a, int[] r,
      String method, MethodTypeDesc type) {
    cb.aload(a[0]); cb.lload(a[1]); cb.lload(a[2]); cb.lload(a[3]);
    cb.invokestatic(OPS, method, type); cb.lstore(r[0]);
  }

  /**
   * Shared (carrier, index) load lowering. B3 table-driven shape joining
   * the read row to the cas/fetch shapes; exact RTS targets kept.
   */
  private static Primops.Emitter loadEmitter(String method, MethodTypeDesc type) {
    return (cb, a, r) -> {
      cb.aload(a[0]); cb.lload(a[1]);
      cb.invokestatic(OPS, method, type); cb.lstore(r[0]);
    };
  }

  /**
   * Shared (carrier, index, value) store lowering. B3 table-driven shape
   * joining the write row to the cas/fetch shapes; exact RTS targets kept.
   */
  private static Primops.Emitter storeEmitter(String method, MethodTypeDesc type) {
    return (cb, a, r) -> {
      cb.aload(a[0]); cb.lload(a[1]); cb.lload(a[2]);
      cb.invokestatic(OPS, method, type);
    };
  }

  private static void fetch(java.lang.classfile.CodeBuilder cb, int[] a, int[] r, String method) {
    cb.aload(a[0]); cb.lload(a[1]); cb.lload(a[2]);
    cb.invokestatic(OPS, method, OJJ_J); cb.lstore(r[0]);
  }

  @Override public String id() { return "bytearrayatomic"; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Map<String, Handler> handlers() { return Map.of(); }
  @Override public Set<String> codegenOwned() { return Set.of(); }
  @Override public Set<String> controlEffects() { return Set.of(); }
}
