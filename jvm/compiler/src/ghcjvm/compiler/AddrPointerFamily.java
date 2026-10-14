// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Set;

/**
 * The {@code addrpointer} family (F-A2 bounded bridge): the single
 * {@code readAddrOffAddr#} plain emitter ({@code Addr# -> Int# -> State# s
 * -> (# State# s, Addr# #)}, saturated shape (3, 2), emitted slots
 * {@code [a0, a1] -> [r0]}) via {@link ghcjvm.rts.Addr#readAddrOff(long)}.
 * {@code Primops} keeps the {@code Spec} shape (coordinator wires at
 * READY). Claims: {@code primops/families/addrpointer.json}.
 *
 * <p>Pure emitter path (no Codegen-owned dispatch, no control effect, no
 * park): the reference-lane operand is the {@code Addr} source object,
 * the word lane the element index (scaled x8 inside the helper, checked
 * arithmetic plus an explicit full-8-byte span check); the loaded
 * address rides the reference lane. NATIVE source required; pure, static,
 * and closed profiles refuse inside {@code Addr}, as do unknown,
 * changed, or unregistered nonzero words — only trusted-registered
 * cells with exact loaded bits reconstruct, and only the zero word maps
 * to {@code nullAddr#} (after the span checks).
 */
public final class AddrPointerFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "addrpointer";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_READ_ADDR_OFF =
      MethodTypeDesc.of(CD_ADDR, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    // readAddrOffAddr#: (ADDR, INT) -> ADDR via Addr.readAddrOff.
    // (3, 2); the VOID state lanes are omitted from the slot arrays by
    // the generic caller, so the emitter moves only a0/a1 into r0.
    Primops.Emitter readAddr = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "readAddrOff", MT_READ_ADDR_OFF);
      cb.astore(r[0]);
    };
    return Map.of("readAddrOffAddr#", readAddr);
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
