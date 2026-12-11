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

  /*
   * Note [W200-05 AddrPointerAtomic Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (a[0..2],
   * r[0]), so a short array used to surface as the JVM's own bounds
   * refusal with no op attribution, a null carrier or slot array as a raw
   * NullPointerException, a negative slot value was silently emitted into
   * the classfile far from the offending primop site, and a long array
   * was silently admitted. Every row is therefore wrapped in
   * checked(op, wantArgs, wantResults) (the ArrayFamily precedent) with
   * precedence null, arity, slot values, emit: a null carrier/slots
   * refuses with the attributed null diagnostic, an off-arity array with
   * an IllegalArgumentException naming the op and the saw/want shapes,
   * and a negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot
   * value with the op-attributed slot diagnostic; an exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies. Lane/ownership/witness refusals stay inside the {@code
   * AddrPointerAtomicOps} entries (each row pins its exact entry target
   * so the audit stays bound). All operand and result lanes are
   * pointer-width {@code Addr} references: there is no sub-word width
   * selector in this family, so no width guard applies.
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget.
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

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. Previously a null array escaped as the raw NPE and a null
   * builder reached the classfile API unchecked. The message keeps the
   * family id and the {@code physical slot arity} marker so the
   * arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "addrpointeratomic ".concat(op).concat(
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
   * the offending primop site. Previously a negative slot was silently
   * emitted. The upper method-frame bound stays the verifier's domain
   * (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "addrpointeratomic ".concat(op).concat(" emitter slot index out of bounds: ")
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
   * Null/arity/slot-index guard: fail closed on malformed slots, delegate unchanged otherwise.
   *
   * <p>Note [W288-05 AddrPointerAtomic branchless slot scan]: the hot path
   * OR-accumulates every physical slot into one word and tests it once,
   * {@code (slotOr >>> 16) != 0}. That single unsigned test subsumes both
   * old per-slot compares: a negative slot sets high bits, and any slot
   * past {@code 0xFFFF} (JVMS max_locals is u2) sets a bit at or above
   * 16, so the accumulated word's high half is nonzero iff some slot is
   * bad (OR is monotone: no bad slot can be masked by a good one). The
   * observable verdict is unchanged -- only a bad word cold-delegates to
   * {@link #checkSlots}, which attributes lane, position, and value
   * exactly as before. Valid shapes fall through with zero per-slot
   * branches and no helper call, which is the CAS/XCHG emit hot path.
   * Emission itself is untouched: the generated sequence stays the same
   * single {@code invokestatic} into the RTS VarHandle lane, so the
   * seq-cst ordering owned by the RTS (INV-RTS-004) cannot drift here.
   *
   * <p>Note [W291-07 AddrPointerAtomic unrolled slot scan]: the OR word
   * is now accumulated straight-line by the verified arity (switch on
   * {@code wantArgs}/{@code wantResults}, whose equality with the array
   * lengths was just checked) instead of two counted loops, so a CAS emit
   * pays no loop control and the lambda stays a single straight-line
   * sequence the JIT can inline whole. The {@code default} arms keep the
   * loop for any future row shape, so the accumulation remains total,
   * and a bad word still cold-delegates to {@link #checkSlots}, which
   * attributes lane, position, and value exactly as before.
   */
  // Note [W295-01 AddrPointerAtomic arity-specialized guard]: the
  // W291-07 unrolled scan still paid two tableswitches on the captured
  // shape fields per emit. The guard is now selected once at
  // construction-time by arg arity, so every hot lambda is a
  // straight-line null/arity/OR-test/emit sequence with zero dispatch
  // on shape fields (the `default` arm keeps a total loop lane for any
  // future row shape). Verdicts, refusal texts, the
  // `(slotOr >>> 16) != 0` test, and emitted bytecode are unchanged;
  // the RTS VarHandle lane still owns seq-cst ordering (INV-RTS-004).
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "addrpointeratomic ".concat(op).concat(" emitter body must not be null"));
    }
    return switch (wantArgs) {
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
   * line of loads plus one call, well under the C2 325 B inline budget.
   * W288-05: each operand load is inlined here (one {@code aload} plus
   * one {@code checkcast} to the Addr lane) instead of funneling through
   * a per-operand helper call, so a CAS emit is a single straight-line
   * sequence with no emitter-side call layer between the guard and the
   * {@code invokestatic}. The emitted bytecode is unchanged.
   */
  private static Primops.Emitter atomicEmitter(String method, MethodTypeDesc type, int operands) {
    if (operands == 2) {
      // atomicExchangeAddrAddr#: (ADDR, ADDR) -> ADDR via
      // AddrPointerAtomicOps.exchangeAddr. (3, 2); the VOID state lanes are
      // omitted from the slot arrays by the generic caller.
      return (cb, a, r) -> {
        cb.aload(a[0]); cb.checkcast(CD_ADDR);
        cb.aload(a[1]); cb.checkcast(CD_ADDR);
        cb.invokestatic(CD_OPS, method, type);
        cb.astore(r[0]);
      };
    }
    // atomicCasAddrAddr#: (ADDR, ADDR, ADDR) -> ADDR via
    // AddrPointerAtomicOps.casAddr. (4, 2).
    return (cb, a, r) -> {
      cb.aload(a[0]); cb.checkcast(CD_ADDR);
      cb.aload(a[1]); cb.checkcast(CD_ADDR);
      cb.aload(a[2]); cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_OPS, method, type);
      cb.astore(r[0]);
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
