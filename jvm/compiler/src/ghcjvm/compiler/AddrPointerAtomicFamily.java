// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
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

  private record Row(String primop, String method, int operands) {}

  private static final List<Row> ROWS = List.of(
      // atomicExchangeAddrAddr#: (ADDR, ADDR) -> ADDR via
      // AddrPointerAtomicOps.exchangeAddr. (3, 2); the VOID state lanes are
      // omitted from the slot arrays by the generic caller.
      new Row("atomicExchangeAddrAddr#", "exchangeAddr", 2),
      // atomicCasAddrAddr#: (ADDR, ADDR, ADDR) -> ADDR via
      // AddrPointerAtomicOps.casAddr. (4, 2).
      new Row("atomicCasAddrAddr#", "casAddr", 3));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (Row row : ROWS) {
      out.put(row.primop(), atomicEmitter(row));
    }
    return Map.copyOf(out);
  }

  /**
   * Shared pointer-cell atomic lowering: checked address operands, one
   * {@code invokestatic}, witness on the reference lane. B3 table-driven
   * shape; exact RTS targets kept.
   */
  private static Primops.Emitter atomicEmitter(Row row) {
    MethodTypeDesc type = row.operands() == 2 ? MT_XCHG : MT_CAS;
    return (cb, a, r) -> {
      for (int i = 0; i < row.operands(); i++) {
        loadAddrOperand(cb, a[i]);
      }
      cb.invokestatic(CD_OPS, row.method(), type);
      cb.astore(r[0]);
    };
  }

  /** Outlined shared operand load: one checked address lane. */
  private static void loadAddrOperand(java.lang.classfile.CodeBuilder cb, int slot) {
    cb.aload(slot);
    cb.checkcast(CD_ADDR);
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
