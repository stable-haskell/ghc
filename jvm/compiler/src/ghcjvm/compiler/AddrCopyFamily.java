// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code addrcopy} family (Goal 0024 W5, S2): Addr-to-Addr copies over
 * the frozen S2/S3 copy-profile binding.
 *
 * <p>TWO rows: {@code copyAddrToAddr#} ({@code CopyAddrToAddrOp}) and {@code
 * copyAddrToAddrNonOverlapping#} ({@code CopyAddrToAddrNonOverlappingOp},
 * pinned {@code primops/vendor/primops.txt.pp}:2200-2234): {@code Addr# ->
 * Addr# -> Int# -> State# RealWorld -> State# RealWorld}, Spec {@code (4,1,
 * [ADDR,ADDR,INT,VOID],[VOID])}, no poly, no control effect, parks false.
 * The emitters load the two reference lanes plus the length word and invoke
 * the frozen entries {@code ghcjvm/rts/AddrCopyOps.copy} /
 * {@code copyNonOverlapping} with JVM descriptor {@code
 * (Ljava/lang/Object;Ljava/lang/Object;J)V} (native destinations; STATIC
 * source incl NUL lawful; PURE refused; closed/bounds refused; zero-len
 * end-exact OK and past-end refused; cross-owner lawful; both rows
 * overlap-correct). Reference lanes pass as {@code Object} locals with no
 * {@code checkcast} (the {@code ByteArrayFamily} copy precedent: the callee
 * takes {@code Object}).
 *
 * <p>Claims: {@code primops/families/addrcopy.json}. {@code Primops} keeps
 * the Spec shapes (coordinator wires at READY).
 */
public final class AddrCopyFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "addrcopy";
  }

  /**
   * B3 hoisted empty registries: the no-handler / no-owned / no-effect
   * answers are single shared instances, so repeated registry queries
   * allocate nothing per call.
   */
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_NAMES = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.AddrCopyOps");
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final MethodTypeDesc MT_COPY =
      MethodTypeDesc.of(CD_void, CD_OBJECT, CD_OBJECT, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // copyAddrToAddr#: Addr# -> Addr# -> Int# -> State# RealWorld -> State# RealWorld
    out.put("copyAddrToAddr#", copyEmitter("copy"));
    // copyAddrToAddrNonOverlapping#: same shape, disjoint-spans promise (unchecked).
    out.put("copyAddrToAddrNonOverlapping#", copyEmitter("copyNonOverlapping"));
    return Map.copyOf(out);
  }

  /**
   * Shared (ADDR, ADDR, INT) copy lowering over the frozen copy-profile
   * entries. B3 table-driven shape; exact RTS targets kept.
   */
  private static Primops.Emitter copyEmitter(String method) {
    return (cb, a, r) -> {
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.lload(a[2]);
      cb.invokestatic(CD_OPS, method, MT_COPY);
    };
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_NAMES;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_NAMES;
  }
}
