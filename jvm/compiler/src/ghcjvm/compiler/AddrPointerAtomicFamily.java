// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Set;

/**
 * The {@code addrpointeratomic} family: the 2 pointer-cell-aware OffAddr
 * pointer atomic emitters over {@link ghcjvm.rts.AddrPointerAtomicOps}.
 *
 * <p>Both delegate to {@code static} helpers taking and returning the
 * {@code Addr} reference lane ({@code casAddr} / {@code exchangeAddr}):
 * the base lane address, the expected/update pointer values, and the
 * decoded prior pointer all ride {@code Object} slots. Lane guards
 * (NATIVE-only 8-aligned in-span lane, writable storage), lifted-cell
 * intersection, and witness decoding (zero to {@code nullAddr#},
 * registered cells reconstruct, anything else refuses) fail closed inside
 * the RTS entries; unaligned lanes and short spans report {@link
 * IndexOutOfBoundsException}, and pure/static/closed owners, read-only
 * storage, lifted intersections, and unregistered/stale witnesses report
 * {@link IllegalStateException} REFUSED.
 *
 * <p>Shapes (from {@code primops/vendor/primops.txt.pp}): {@code
 * atomicExchangeAddrAddr#: Addr# -> Addr# -> State# s -> (# State# s,
 * Addr# #)} (3, 2); {@code atomicCasAddrAddr#: Addr# -> Addr# -> Addr# ->
 * State# s -> (# State# s, Addr# #)} (4, 2). Claims: {@code
 * primops/families/addrpointeratomic.json}. {@code Primops} keeps the
 * {@code Spec} shapes (coordinator wires at READY).
 */
public final class AddrPointerAtomicFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "addrpointeratomic";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.AddrPointerAtomicOps");
  private static final MethodTypeDesc MT_XCHG =
      MethodTypeDesc.of(CD_ADDR, CD_ADDR, CD_ADDR);
  private static final MethodTypeDesc MT_CAS =
      MethodTypeDesc.of(CD_ADDR, CD_ADDR, CD_ADDR, CD_ADDR);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    // atomicExchangeAddrAddr#: (ADDR, ADDR) -> ADDR via
    // AddrPointerAtomicOps.exchangeAddr. (3, 2); the VOID state lanes are
    // omitted from the slot arrays by the generic caller.
    Primops.Emitter xchg = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_OPS, "exchangeAddr", MT_XCHG);
      cb.astore(r[0]);
    };
    // atomicCasAddrAddr#: (ADDR, ADDR, ADDR) -> ADDR via
    // AddrPointerAtomicOps.casAddr. (4, 2).
    Primops.Emitter cas = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[1]);
      cb.checkcast(CD_ADDR);
      cb.aload(a[2]);
      cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_OPS, "casAddr", MT_CAS);
      cb.astore(r[0]);
    };
    return Map.of("atomicExchangeAddrAddr#", xchg, "atomicCasAddrAddr#", cas);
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
