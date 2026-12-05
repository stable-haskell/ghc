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
 * The {@code offaddratomic} family (Goal 0024 W6): 9 word-sized OffAddr
 * atomic emitters over the frozen {@code Addr} word-atomic entries.
 *
 * <p>All delegate to {@code ghcjvm.rts.Addr} instance methods on the
 * address lane ({@code this} token, 8-byte aligned, NATIVE-only):
 * {@code atomicReadWord}, {@code atomicWriteWord}, {@code casWord},
 * {@code exchangeWord}, {@code fetchAddWord}, {@code fetchSubWord},
 * {@code fetchAndWord}, {@code fetchOrWord}, {@code fetchXorWord}.
 * Alignment/span/profile guards fail closed inside {@code Addr}
 * (unaligned lane and short span: {@link IndexOutOfBoundsException};
 * pure/static/closed: {@link IllegalStateException} REFUSED).
 *
 * <p>Shapes (from {@code primops/vendor/primops.txt.pp}): {@code
 * atomicReadWordAddr#: Addr# -> State# s -> (# State# s, Word# #)}
 * (2, 2); {@code atomicWriteWordAddr#: Addr# -> Word# -> State# s ->
 * State# s} (3, 1); {@code atomicCasWordAddr#: Addr# -> Word# -> Word#
 * -> State# s -> (# State# s, Word# #)} (4, 2); {@code
 * atomicExchangeWordAddr#} and the five {@code fetch*WordAddr#} ({@code
 * Addr# -> Word# -> State# s -> (# State# s, Word# #)}) (3, 2).
 *
 * <p>Excluded by batch scope (not emitted here): narrow CAS
 * (Word8/16/32/64), {@code fetchNandWordAddr#} (ADR 0022 D5 refused),
 * {@code atomicCasAddrAddr#}/{@code atomicExchangeAddrAddr#} (not in
 * batch), {@code addr2Int#}/{@code int2Addr#} (refused). Claims: {@code
 * primops/families/offaddratomic.json}. {@code Primops} keeps the Spec
 * shapes (coordinator wires at READY).
 */
public final class OffAddrAtomicFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "offaddratomic";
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
  private static final MethodTypeDesc MT_READ =
      MethodTypeDesc.of(CD_long);
  private static final MethodTypeDesc MT_WRITE =
      MethodTypeDesc.of(CD_void, CD_long);
  private static final MethodTypeDesc MT_RMW =
      MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_CAS =
      MethodTypeDesc.of(CD_long, CD_long, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // atomicReadWordAddr#: Addr# -> State# s -> (# State# s, Word# #)
    // (2, 2); volatile 64-bit load at the address lane.
    out.put("atomicReadWordAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "atomicReadWord", MT_READ);
      cb.lstore(r[0]);
    });
    // atomicWriteWordAddr#: Addr# -> Word# -> State# s -> State# s
    // (3, 1); volatile 64-bit store at the address lane.
    out.put("atomicWriteWordAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "atomicWriteWord", MT_WRITE);
    });
    // atomicCasWordAddr#: Addr# -> Word# -> Word# -> State# s ->
    // (# State# s, Word# #) (4, 2); single-witness CAS, returns the
    // observed prior word. Operand order is expect then update.
    out.put("atomicCasWordAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.invokevirtual(CD_ADDR, "casWord", MT_CAS);
      cb.lstore(r[0]);
    });
    // atomicExchangeWordAddr#: Addr# -> Word# -> State# s ->
    // (# State# s, Word# #) (3, 2); swap, returns the prior word.
    out.put("atomicExchangeWordAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "exchangeWord", MT_RMW);
      cb.lstore(r[0]);
    });
    // fetchAddWordAddr#: (3, 2); add, returns prior word (wraps mod 2^64).
    out.put("fetchAddWordAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "fetchAddWord", MT_RMW);
      cb.lstore(r[0]);
    });
    // fetchSubWordAddr#: (3, 2); subtract, returns prior word (wraps).
    out.put("fetchSubWordAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "fetchSubWord", MT_RMW);
      cb.lstore(r[0]);
    });
    // fetchAndWordAddr#: (3, 2); bitwise AND, returns the prior word.
    out.put("fetchAndWordAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "fetchAndWord", MT_RMW);
      cb.lstore(r[0]);
    });
    // fetchOrWordAddr#: (3, 2); bitwise OR, returns the prior word.
    out.put("fetchOrWordAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "fetchOrWord", MT_RMW);
      cb.lstore(r[0]);
    });
    // fetchXorWordAddr#: (3, 2); bitwise XOR, returns the prior word.
    out.put("fetchXorWordAddr#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "fetchXorWord", MT_RMW);
      cb.lstore(r[0]);
    });
    return Map.copyOf(out);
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
