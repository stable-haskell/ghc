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
 * Sequentially consistent word/32/64 ByteArray atomics. Each emitter is a
 * single direct {@code invokestatic} into the {@code ByteArrayOps} lane with
 * no boxing and no heap allocation per call.
 * See Note [Atomic seqlock fast lane] in {@code ghcjvm.rts.ByteArray}.
 *
 * <p>B3 intword slice: the load/store descriptors and the cas/fetch method
 * tables below are {@code static final} (zero per-emit descriptor or
 * collection allocation); the registries are static instances; and the
 * physical-slot arity refusal is a shared cold builder so every hot entry
 * stays well under the C2 {@code FreqInlineSize} (325 B) budget.
 *
 * <p>W208 hardening: the {@code checked} prologue additionally fails fast
 * with {@code Objects.requireNonNull} naming the op when the emitter body
 * (a wiring-time programming error) is absent, and the slot gate now
 * refuses past-limit values ({@code > 0xFFFF}, JVMS max_locals is u2) as
 * well as negatives. The {@code (null, [], [])} audit probe refuses
 * closed through the null-builder gate on every row.
 */
public final class ByteArrayAtomicFamily implements PrimopFamilySpi {
  private static final ClassDesc OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  // W291-07 typed VarHandle lane: carriers are ByteArray objects by the
  // Mstg ByteArray# contract, so the emitted checkcast + typed overload
  // descriptors below drop the per-CAS asBA instanceof/call frame the
  // Object overloads paid before reaching ByteArray.casWord. The RTS
  // entries keep their exact names, elem() index guards, seqlock entry,
  // and VH_WORDS_ATOMIC seq-cst exchange ordering, so
  // INV-RTS-004 cannot drift; a non-ByteArray carrier now fails closed
  // with ClassCastException at the checkcast instead of the asBA
  // IllegalArgumentException, with no wrong-lane access either way.
  private static final ClassDesc CD_BYTEARRAY = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final MethodTypeDesc OJ_J = MethodTypeDesc.of(CD_long, CD_BYTEARRAY, CD_long);
  private static final MethodTypeDesc OJJ_V = MethodTypeDesc.of(CD_void, CD_BYTEARRAY, CD_long, CD_long);
  private static final MethodTypeDesc OJJJ_J = MethodTypeDesc.of(CD_long, CD_BYTEARRAY, CD_long, CD_long, CD_long);
  private static final MethodTypeDesc OJJ_J = MethodTypeDesc.of(CD_long, CD_BYTEARRAY, CD_long, CD_long);

  // B3 intword static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /** B3 atomic row tables: {primop, ByteArrayOps entry} per lane shape. */
  private static final String[][] CAS_ROWS = {
    {"casIntArray#", "casWord"},
    {"casInt32Array#", "casInt32"},
    {"casInt64Array#", "casInt64"},
  };

  /** B3 atomic row tables: {primop, ByteArrayOps entry} fetch lanes. */
  private static final String[][] FETCH_ROWS = {
    {"fetchAddIntArray#", "fetchAddWord"},
    {"fetchSubIntArray#", "fetchSubWord"},
    {"fetchAndIntArray#", "fetchAndWord"},
    {"fetchOrIntArray#", "fetchOrWord"},
    {"fetchXorIntArray#", "fetchXorWord"},
  };

  /**
   * B3 cold arity-refusal builder shared by all atomic lanes (no per-name
   * duplication). The {@code checked} guard keeps only the length tests
   * plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal and a null array or
   * null builder as a raw {@code NullPointerException}; a null side now
   * saws -1 (never 0, so it cannot alias a valid zero-slot shape). Valid
   * arities emit byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "bytearrayatomic ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /**
   * B3 cold null-builder refusal builder: a null {@code CodeBuilder} refuses
   * with an attributed {@code IllegalArgumentException} naming the op instead
   * of escaping as a raw {@code NullPointerException} inside the classfile
   * API. Outlined so hot entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseBuilder(String op) {
    return new IllegalArgumentException(
        "bytearrayatomic ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /**
   * B3 cold slot-bounds refusal builder: a negative or past-limit slot
   * value would otherwise emit a corrupt classfile (or a verifier refusal
   * far from this site) instead of a fail-closed diagnostic at the
   * offending primop. Outlined so hot entries carry no error-string
   * materialization. The upper bound is JVMS max_locals (u2); the method
   * frame itself stays the verifier's domain.
   */
  private static IllegalArgumentException refuseSlot(String op, int slot) {
    return new IllegalArgumentException(
        "bytearrayatomic ".concat(op).concat(" emitter bad physical slot: saw ")
            .concat(Integer.toString(slot)).concat(", want [0, 65535]"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * Slot-bounds guard: every physical slot must name a plausible method
   * local. Runs after the arity gate, so refused shapes keep their arity
   * diagnostic and only exact-arity calls reach the value scan.
   */
  private static void requireSlots(String op, int[] args, int[] results) {
    for (int s : args) {
      if (s < 0 || s > MAX_LOCAL) {
        throw refuseSlot(op, s);
      }
    }
    for (int s : results) {
      if (s < 0 || s > MAX_LOCAL) {
        throw refuseSlot(op, s);
      }
    }
  }

  /**
   * Arity guard: fail closed on malformed slots, delegate unchanged otherwise.
   * A null builder or null slot array refuses with an op-naming
   * {@code IllegalArgumentException} (a null side saws -1, never 0, so it
   * cannot alias a valid zero-slot shape); negative slots refuse via the
   * cold slot arm. An exact-arity, non-negative shape delegates unchanged,
   * so valid arities emit byte-identical bodies.
   *
   * <p>Note [W288-05 ByteArrayAtomic branchless slot scan]: the hot path
   * OR-accumulates every physical slot into one word and tests it once,
   * {@code (slotOr >>> 16) != 0}. That single unsigned test subsumes both
   * old per-slot compares: a negative slot sets high bits, and any slot
   * past {@code 0xFFFF} (JVMS max_locals is u2) sets a bit at or above
   * 16, so the accumulated word's high half is nonzero iff some slot is
   * bad (OR is monotone: no bad slot can be masked by a good one). The
   * observable verdict is unchanged -- only a bad word cold-delegates to
   * {@link #requireSlots}, which attributes the first offending slot
   * exactly as before. Valid shapes fall through with zero per-slot
   * branches and no helper call, which is the CAS/fetch emit hot path.
   * Emission itself is untouched: the generated sequence stays the same
   * single {@code invokestatic} into the RTS VarHandle lane, so the
   * seq-cst ordering owned by the RTS (INV-RTS-004) cannot drift here.
   *
   * <p>Note [W291-07 ByteArrayAtomic unrolled slot scan]: the OR word is
   * now accumulated straight-line by the verified arity (switch on
   * {@code wantArgs}/{@code wantResults}, whose equality with the array
   * lengths was just checked) instead of two counted loops, so a CAS emit
   * pays no loop control and the lambda stays a single straight-line
   * sequence the JIT can inline whole. The {@code default} arms keep the
   * loop for any future row shape, so the accumulation remains total,
   * and a bad word still cold-delegates to {@link #requireSlots}.
   */
  // Note [W295-01 ByteArrayAtomic arity-specialized guard]: the W291-07
  // unrolled scan still paid two tableswitches on the captured
  // `wantArgs`/`wantResults` fields per emit. The guard is now selected
  // once at construction-time (outside any emit) by arg arity, so every
  // hot lambda is a straight-line null/arity/OR-test/emit sequence with
  // zero dispatch on shape fields. The `default` arm keeps a total loop
  // lane for any future row shape. Verdicts, refusal texts, the
  // `(slotOr >>> 16) != 0` test, and the emitted bytecode are unchanged:
  // only the dispatch location moved (INV-RTS-004 untouched -- the RTS
  // VarHandle lane still owns seq-cst ordering).
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "bytearrayatomic emitter op must not be null");
    Objects.requireNonNull(body,
        () -> "bytearrayatomic ".concat(op).concat(" emitter body must not be null"));
    return switch (wantArgs) {
      case 2 -> (cb, a, r) -> {
        if (cb == null) {
          throw refuseBuilder(op);
        }
        int sawArgs = slotCount(a);
        int sawResults = slotCount(r);
        if (sawArgs != wantArgs || sawResults != wantResults) {
          throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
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
          requireSlots(op, a, r);
        }
        body.emit(cb, a, r);
      };
      case 3 -> (cb, a, r) -> {
        if (cb == null) {
          throw refuseBuilder(op);
        }
        int sawArgs = slotCount(a);
        int sawResults = slotCount(r);
        if (sawArgs != wantArgs || sawResults != wantResults) {
          throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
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
          requireSlots(op, a, r);
        }
        body.emit(cb, a, r);
      };
      case 4 -> (cb, a, r) -> {
        if (cb == null) {
          throw refuseBuilder(op);
        }
        int sawArgs = slotCount(a);
        int sawResults = slotCount(r);
        if (sawArgs != wantArgs || sawResults != wantResults) {
          throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
        }
        int slotOr = a[0] | a[1] | a[2] | a[3];
        if (wantResults == 1) {
          slotOr |= r[0];
        } else if (wantResults == 2) {
          slotOr |= r[0] | r[1];
        } else if (wantResults != 0) {
          for (int s : r) { slotOr |= s; }
        }
        if ((slotOr >>> 16) != 0) {
          requireSlots(op, a, r);
        }
        body.emit(cb, a, r);
      };
      default -> (cb, a, r) -> {
        if (cb == null) {
          throw refuseBuilder(op);
        }
        int sawArgs = slotCount(a);
        int sawResults = slotCount(r);
        if (sawArgs != wantArgs || sawResults != wantResults) {
          throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
        }
        int slotOr = 0;
        for (int s : a) { slotOr |= s; }
        for (int s : r) { slotOr |= s; }
        if ((slotOr >>> 16) != 0) {
          requireSlots(op, a, r);
        }
        body.emit(cb, a, r);
      };
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = makeEmitters();

  private static Map<String, Primops.Emitter> makeEmitters() {
    Map<String, Primops.Emitter> e = new LinkedHashMap<>();
    e.put("atomicReadIntArray#", checked("atomicReadIntArray#", 2, 1,
        loadEmitter("atomicReadWord", OJ_J)));
    e.put("atomicWriteIntArray#", checked("atomicWriteIntArray#", 3, 0,
        storeEmitter("atomicWriteWord", OJJ_V)));
    // B3: one shared cas shape over the CAS_ROWS table; exact RTS targets kept.
    for (String[] row : CAS_ROWS) {
      String name = row[0];
      String entry = row[1];
      e.put(name, checked(name, 4, 1, (cb, a, r) -> cas(cb, a, r, entry, OJJJ_J)));
    }
    // B3: one shared fetch shape over the FETCH_ROWS table; exact RTS targets kept.
    for (String[] row : FETCH_ROWS) {
      String name = row[0];
      String entry = row[1];
      e.put(name, checked(name, 3, 1, (cb, a, r) -> fetch(cb, a, r, entry)));
    }
    return Map.copyOf(e);
  }

  private static void cas(java.lang.classfile.CodeBuilder cb, int[] a, int[] r,
      String method, MethodTypeDesc type) {
    cb.aload(a[0]); cb.checkcast(CD_BYTEARRAY);
    cb.lload(a[1]); cb.lload(a[2]); cb.lload(a[3]);
    cb.invokestatic(OPS, method, type); cb.lstore(r[0]);
  }

  /**
   * Shared (carrier, index) load lowering. B3 table-driven shape joining
   * the read row to the cas/fetch shapes; exact RTS targets kept.
   */
  private static Primops.Emitter loadEmitter(String method, MethodTypeDesc type) {
    return (cb, a, r) -> {
      cb.aload(a[0]); cb.checkcast(CD_BYTEARRAY); cb.lload(a[1]);
      cb.invokestatic(OPS, method, type); cb.lstore(r[0]);
    };
  }

  /**
   * Shared (carrier, index, value) store lowering. B3 table-driven shape
   * joining the write row to the cas/fetch shapes; exact RTS targets kept.
   */
  private static Primops.Emitter storeEmitter(String method, MethodTypeDesc type) {
    return (cb, a, r) -> {
      cb.aload(a[0]); cb.checkcast(CD_BYTEARRAY); cb.lload(a[1]); cb.lload(a[2]);
      cb.invokestatic(OPS, method, type);
    };
  }

  private static void fetch(java.lang.classfile.CodeBuilder cb, int[] a, int[] r, String method) {
    cb.aload(a[0]); cb.checkcast(CD_BYTEARRAY); cb.lload(a[1]); cb.lload(a[2]);
    cb.invokestatic(OPS, method, OJJ_J); cb.lstore(r[0]);
  }

  @Override public String id() { return "bytearrayatomic"; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Map<String, Handler> handlers() { return NO_HANDLERS; }
  @Override public Set<String> codegenOwned() { return NO_CODEGEN_OWNED; }
  @Override public Set<String> controlEffects() { return NO_CONTROL_EFFECTS; }
}
