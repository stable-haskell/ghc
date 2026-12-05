// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code addradd} family (HELLO-PLUSADDR-RECUT, post-S2b, extended by
 * the AddrArith slice): the {@code plusAddr#} plain emitter ({@code Addr#
 * -> Int# -> Addr#}, saturated shape (2, 1)) via {@link
 * ghcjvm.rts.Addr#plus(long)}, plus the {@code minusAddr#} ({@code Addr#
 * -> Addr# -> Int#}, shape (2, 1)) and {@code remAddr#} ({@code Addr# ->
 * Int# -> Int#}, shape (2, 1)) plain emitters via {@link
 * ghcjvm.rts.Addr#minus(ghcjvm.rts.Addr)} and {@link
 * ghcjvm.rts.Addr#rem(long)}. {@code Primops} keeps the {@code Spec}
 * shapes. Claims: {@code primops/families/addradd.json}.
 *
 * <p>Pure, no park, no control effect: the ordinary emitter path applies
 * (no Codegen-owned dispatch). The reference-lane operand is the
 * {@code Addr} object, the word lane the signed byte offset (plus), the
 * second address (minus), or the modulus (rem); both new results ride the
 * word lane. Pure/native profiles compute with wraparound {@code long}
 * arithmetic (minus) and unsigned remainder (rem), matching native
 * address arithmetic bit for bit; static-profile operands stay REFUSED
 * inside {@code Addr} (target-defined, pre-existing {@code Addr}
 * contract), as do cross-profile/cross-owner minus and rem by zero.
 */
public final class AddrAddFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "addradd";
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

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");
  private static final MethodTypeDesc MT_ADDR_PLUS =
      MethodTypeDesc.of(CD_ADDR, CD_long);
  private static final MethodTypeDesc MT_ADDR_MINUS_CARRIER =
      MethodTypeDesc.of(CD_long, CD_OBJECT, CD_OBJECT);
  private static final MethodTypeDesc MT_ADDR_REM =
      MethodTypeDesc.of(CD_long, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // plusAddr#: (ADDR, INT) -> ADDR via Addr.plus.
    out.put("plusAddr#", addrVirtual("plus", MT_ADDR_PLUS, true));
    // minusAddr#: (ADDR, ADDR) -> INT via Addr.minusCarrier.
    out.put("minusAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.invokestatic(CD_ADDR, "minusCarrier", MT_ADDR_MINUS_CARRIER);
      cb.lstore(r[0]);
    });
    // remAddr#: (ADDR, INT) -> INT via Addr.rem. Same call shape as
    // plusAddr# (reference receiver plus word lane, invokevirtual); the
    // unsigned remainder rides the word lane.
    out.put("remAddr#", addrVirtual("rem", MT_ADDR_REM, false));
    return Map.copyOf(out);
  }

  /**
   * Shared (ADDR, INT) virtual-call lowering: checked receiver plus word
   * lane, one {@code invokevirtual}, result on the address lane (plus) or
   * the word lane (rem). B3 table-driven shape; exact RTS targets kept.
   */
  private static Primops.Emitter addrVirtual(
      String method, MethodTypeDesc type, boolean resultAddr) {
    return (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, method, type);
      if (resultAddr) {
        cb.astore(r[0]);
      } else {
        cb.lstore(r[0]);
      }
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
