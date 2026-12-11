// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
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

  /*
   * Note [W194-03 OffAddrAtomic Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (a[0..2],
   * r[0]), so a short array used to surface as the JVM's own bounds
   * refusal with no op attribution, a null array as a raw
   * NullPointerException, a negative slot value was silently emitted into
   * the classfile far from the offending primop site, and a long array
   * was silently admitted. Every row is therefore wrapped in
   * checked(op, wantArgs, wantResults) (the ArrayFamily precedent) with
   * precedence null, arity, slot values, emit: a null builder or slot
   * array refuses with the attributed null diagnostic, an off-arity array
   * with an IllegalArgumentException naming the op and the saw/want
   * shapes, and a negative or past-limit (> 0xFFFF, JVMS max_locals is
   * u2) slot value with the op-attributed slot diagnostic; an
   * exact-arity, in-bounds call delegates unchanged. Valid arities with
   * in-bounds slots emit byte-identical bodies. The 8-byte lane
   * alignment, the native-span gate, and the pure/static/closed ownership
   * refusals stay inside the {@code Addr} word-atomic entries (each row
   * pins its exact entry target so the audit stays bound).
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget (see Note [B3 Mem
   * Families Perf] in {@code OffAddrFamily}).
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

  /**
   * B3 cold null-slot refusal: a null builder or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the family id and the {@code physical
   * slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "offaddratomic ".concat(op).concat(
            " emitter physical slot arity: saw null carrier or slots, want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "offaddratomic ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /**
   * Null/arity/slot-index guard: fail closed on malformed slots, delegate
   * unchanged otherwise. The audit probe ({@code null}, {@code []}, {@code
   * []}) refuses closed here via the null arm (fail-closed parity with the
   * ArrayFamily precedent: no emission, an attributed diagnostic).
   *
   * <p>Note [W288-05 OffAddrAtomic branchless slot scan]: the hot path
   * OR-accumulates every physical slot into one word and tests it once,
   * {@code (slotOr >>> 16) != 0}. That single unsigned test subsumes both
   * old per-slot compares: a negative slot sets high bits, and any slot
   * past {@code 0xFFFF} (JVMS max_locals is u2) sets a bit at or above
   * 16, so the accumulated word's high half is nonzero iff some slot is
   * bad (OR is monotone: no bad slot can be masked by a good one). The
   * observable verdict is unchanged -- only a bad word cold-delegates to
   * {@link #checkSlots}, which attributes lane, position, and value
   * exactly as before. Valid shapes fall through with zero per-slot
   * branches and no helper call, which is the CAS/RMW emit hot path.
   * Emission itself is untouched: the generated sequence stays the same
   * single {@code invokevirtual} into the RTS VarHandle lane, so the
   * seq-cst ordering owned by the RTS (INV-RTS-004) cannot drift here.
   *
   * <p>Note [W291-07 OffAddrAtomic unrolled slot scan]: the OR word is
   * now accumulated straight-line by the verified arity (switch on
   * {@code wantArgs}/{@code wantResults}, whose equality with the array
   * lengths was just checked) instead of two counted loops, so a CAS emit
   * pays no loop control and the lambda stays a single straight-line
   * sequence the JIT can inline whole. The {@code default} arms keep the
   * loop for any future row shape, so the accumulation remains total,
   * and a bad word still cold-delegates to {@link #checkSlots}, which
   * attributes lane, position, and value exactly as before. The now
   * unused {@code slotCount} helper is gone: the null arm above has
   * already refused a null carrier, so the arity diagnostic reads the
   * lengths directly.
   */
  // Note [W295-01 OffAddrAtomic arity-specialized guard]: the W291-07
  // unrolled scan still paid two tableswitches on the captured shape
  // fields per emit. The guard is now selected once at
  // construction-time by arg arity, so every hot lambda is a
  // straight-line null/arity/OR-test/emit sequence with zero dispatch
  // on shape fields (the `default` arm keeps a total loop lane for any
  // future row shape). Verdicts, refusal texts, the
  // `(slotOr >>> 16) != 0` test, and emitted bytecode are unchanged;
  // the RTS VarHandle lane still owns seq-cst ordering (INV-RTS-004).
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(body,
        () -> "offaddratomic ".concat(op).concat(" emitter body must not be null"));
    return switch (wantArgs) {
      case 1 -> (cb, a, r) -> {
        if (cb == null || a == null || r == null) {
          throw refuseNullSlots(op, wantArgs, wantResults);
        }
        if (a.length != wantArgs || r.length != wantResults) {
          throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
        }
        int slotOr = a[0];
        if (wantResults == 1) {
          slotOr |= r[0];
        } else if (wantResults == 2) {
          slotOr |= r[0] | r[1];
        } else if (wantResults != 0) {
          for (int s : r) { slotOr |= s; }
        }
        if ((slotOr >>> 16) != 0) {
          checkSlots(op, a, r);
        }
        body.emit(cb, a, r);
      };
      case 2 -> (cb, a, r) -> {
        if (cb == null || a == null || r == null) {
          throw refuseNullSlots(op, wantArgs, wantResults);
        }
        if (a.length != wantArgs || r.length != wantResults) {
          throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
        }
        int slotOr = a[0] | a[1];
        if (wantResults == 1) {
          slotOr |= r[0];
        } else if (wantResults == 2) {
          slotOr |= r[0] | r[1];
        } else if (wantResults != 0) {
          for (int s : r) { slotOr |= s; }
        }
        if ((slotOr >>> 16) != 0) {
          checkSlots(op, a, r);
        }
        body.emit(cb, a, r);
      };
      case 3 -> (cb, a, r) -> {
        if (cb == null || a == null || r == null) {
          throw refuseNullSlots(op, wantArgs, wantResults);
        }
        if (a.length != wantArgs || r.length != wantResults) {
          throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
        }
        int slotOr = a[0] | a[1] | a[2];
        if (wantResults == 1) {
          slotOr |= r[0];
        } else if (wantResults == 2) {
          slotOr |= r[0] | r[1];
        } else if (wantResults != 0) {
          for (int s : r) { slotOr |= s; }
        }
        if ((slotOr >>> 16) != 0) {
          checkSlots(op, a, r);
        }
        body.emit(cb, a, r);
      };
      default -> (cb, a, r) -> {
        if (cb == null || a == null || r == null) {
          throw refuseNullSlots(op, wantArgs, wantResults);
        }
        if (a.length != wantArgs || r.length != wantResults) {
          throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
        }
        int slotOr = 0;
        for (int s : a) { slotOr |= s; }
        for (int s : r) { slotOr |= s; }
        if ((slotOr >>> 16) != 0) {
          checkSlots(op, a, r);
        }
        body.emit(cb, a, r);
      };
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
