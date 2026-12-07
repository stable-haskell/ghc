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

  /**
   * B3 cold arity-refusal builder shared by all offaddratomic lanes (see
   * Note [B3 Mem Families Perf] in {@code OffAddrFamily}). The {@code
   * checked} guard keeps only the length tests plus the throw on the hot
   * path; the message concat and the {@code IllegalArgumentException}
   * construction live here so every hot entry stays well under the 325 B
   * C2 inline budget. Previously a short slot array surfaced as the
   * JVM's own bounds refusal; valid arities emit byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "offaddratomic ".concat(op).concat(" emitter physical slot arity: saw (")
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

  // B3 fused RMW rows (see Note [B3 Mem Families Perf] in {@code
  // OffAddrFamily}): the exchange/fetch lanes share one read-modify-write
  // shape apart from the RTS entry name, so they are enumerated in the
  // table below and lowered by the single shared helper. Emission is
  // byte-identical to the pre-slice per-row lambdas.
  /** B3 RMW row table: {primop, Addr word-atomic entry}. */
  private static final String[][] RMW_ROWS = {
    {"atomicExchangeWordAddr#", "exchangeWord"},
    {"fetchAddWordAddr#", "fetchAddWord"},
    {"fetchSubWordAddr#", "fetchSubWord"},
    {"fetchAndWordAddr#", "fetchAndWord"},
    {"fetchOrWordAddr#", "fetchOrWord"},
    {"fetchXorWordAddr#", "fetchXorWord"},
  };

  /**
   * Shared (address, word) read-modify-write lowering: checked address
   * lane plus word lane, one {@code invokevirtual}, prior word on the
   * word lane. B3 table-driven shape; exact RTS targets kept.
   */
  private static Primops.Emitter rmwEmitter(String method) {
    return checked("rmw:" + method, 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, method, MT_RMW);
      cb.lstore(r[0]);
    });
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // atomicReadWordAddr#: Addr# -> State# s -> (# State# s, Word# #)
    // (2, 2); volatile 64-bit load at the address lane.
    out.put("atomicReadWordAddr#", checked("read:atomic", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.invokevirtual(CD_ADDR, "atomicReadWord", MT_READ);
      cb.lstore(r[0]);
    }));
    // atomicWriteWordAddr#: Addr# -> Word# -> State# s -> State# s
    // (3, 1); volatile 64-bit store at the address lane.
    out.put("atomicWriteWordAddr#", checked("write:atomic", 2, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, "atomicWriteWord", MT_WRITE);
    }));
    // atomicCasWordAddr#: Addr# -> Word# -> Word# -> State# s ->
    // (# State# s, Word# #) (4, 2); single-witness CAS, returns the
    // observed prior word. Operand order is expect then update.
    out.put("atomicCasWordAddr#", checked("cas:atomic", 3, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.invokevirtual(CD_ADDR, "casWord", MT_CAS);
      cb.lstore(r[0]);
    }));
    // B3: the exchange/fetch lanes share one RMW shape (see RMW_ROWS).
    for (String[] row : RMW_ROWS) {
      out.put(row[0], rmwEmitter(row[1]));
    }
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
