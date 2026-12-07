// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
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

  /**
   * B3 hoisted empty registries: the no-handler / no-owned / no-effect
   * answers are single shared instances, so repeated registry queries
   * allocate nothing per call.
   */
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_NAMES = Set.of();

  /**
   * B3 cold arity-refusal builder: the {@code checked} guard keeps only
   * the length tests plus the throw on the hot path; the message concat
   * and the {@code IllegalArgumentException} construction live here so
   * every hot entry stays well under the C2 {@code FreqInlineSize}
   * (325 B) budget. Previously a short slot array surfaced as the JVM's
   * own bounds refusal; valid arities emit byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "addrpointeratomic ".concat(op).concat(" emitter physical slot arity: saw (")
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

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.AddrPointerAtomicOps");
  private static final MethodTypeDesc MT_XCHG =
      MethodTypeDesc.of(CD_ADDR, CD_ADDR, CD_ADDR);
  private static final MethodTypeDesc MT_CAS =
      MethodTypeDesc.of(CD_ADDR, CD_ADDR, CD_ADDR, CD_ADDR);

  /**
   * B3 pinned primop/method table: parallel static-final columns replace
   * the boxed row records, so emitter construction (and every emit) pays
   * no per-row allocation and no per-emit virtual dispatch on the shape.
   */
  private static final String[] PRIMOPS =
      {"atomicExchangeAddrAddr#", "atomicCasAddrAddr#"};
  private static final String[] METHODS = {"exchangeAddr", "casAddr"};
  private static final MethodTypeDesc[] TYPES = {MT_XCHG, MT_CAS};
  private static final int[] OPERANDS = {2, 3};
  private static final int[] RESULTS = {1, 1};

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (int i = 0; i < PRIMOPS.length; i++) {
      out.put(PRIMOPS[i], checked(PRIMOPS[i], OPERANDS[i], RESULTS[i],
          atomicEmitter(METHODS[i], TYPES[i], OPERANDS[i])));
    }
    return Map.copyOf(out);
  }

  /**
   * Shared pointer-cell atomic lowering: checked address operands, one
   * {@code invokestatic}, witness on the reference lane. B3 table-driven
   * shape with the row flattened to final captures (no per-emit virtual
   * dispatch); exact RTS targets kept. The hot lambda stays a straight
   * line of loads plus one call, well under the C2 325 B inline budget;
   * the operand load itself is outlined below.
   */
  private static Primops.Emitter atomicEmitter(String method, MethodTypeDesc type, int operands) {
    if (operands == 2) {
      // atomicExchangeAddrAddr#: (ADDR, ADDR) -> ADDR via
      // AddrPointerAtomicOps.exchangeAddr. (3, 2); the VOID state lanes are
      // omitted from the slot arrays by the generic caller.
      return (cb, a, r) -> {
        loadAddrOperand(cb, a[0]);
        loadAddrOperand(cb, a[1]);
        cb.invokestatic(CD_OPS, method, type);
        cb.astore(r[0]);
      };
    }
    // atomicCasAddrAddr#: (ADDR, ADDR, ADDR) -> ADDR via
    // AddrPointerAtomicOps.casAddr. (4, 2).
    return (cb, a, r) -> {
      loadAddrOperand(cb, a[0]);
      loadAddrOperand(cb, a[1]);
      loadAddrOperand(cb, a[2]);
      cb.invokestatic(CD_OPS, method, type);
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
    return NO_NAMES;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_NAMES;
  }
}
