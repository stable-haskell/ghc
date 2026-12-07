// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Emitters for the 8/16-bit {@code MutableByteArray#} CAS operations.
 *
 * <p>Narrow sign-masking contract (pinned by the {@code runtime} legs of
 * {@code NarrowByteArrayCasFamilyCheck}): the emitter forwards the raw
 * 64-bit expected/desired lanes and stores the raw 64-bit witness. The
 * callee ({@code ghcjvm.rts.NarrowByteArrayCasOps}) truncates both inputs
 * to the low 8/16 bits and sign-extends the witness to the canonical
 * {@code Int8#}/{@code Int16#} form, so non-canonical high bits never
 * reach the cover compare and a stored lane always reads back
 * sign-extended.
 *
 * <p>Canonical location: {@code jvm/compiler/src/ghcjvm/compiler/}, with claims in
 * {@code primops/families/narrowbacas.json}. Registration has landed:
 * {@code Primops.registerNarrowByteArrayCasFamily} wires both Spec rows
 * (verified by the {@code registered} legs of
 * {@code NarrowByteArrayCasFamilyCheck}); {@code Admission} covers them
 * through the generic Spec path, and this family keeps the two-row
 * emitter inventory only.
 *
 * <p>B3 misc slice (See Note [B3 Misc Families Perf] on {@link
 * PrimopFamilySpi}): the descriptors and the row table stay {@code static
 * final}; the registries are static instances (no per-call {@code
 * Map.of}/{@code Set.of}); and the arity guard is the family cold builder
 * (null builders/slot arrays saw -1, negative slots refused) so every hot
 * entry stays well under the C2 {@code FreqInlineSize} (325 B) budget.
 * Subword index/shift/width validation lives in {@code
 * ghcjvm.rts.NarrowByteArrayCasOps} (cover shifts, truncation, logical
 * bounds); the emitter forwards the raw 64-bit lanes and stores the raw
 * witness, so a refused site never reaches emission.
 */
public final class NarrowByteArrayCasFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.NarrowByteArrayCasOps");
  private static final MethodTypeDesc MT_CAS =
      MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long);

  private record CasRow(String primop, String method) {}

  private static final List<CasRow> CAS_ROWS = List.of(
      new CasRow("casInt8Array#", "casInt8"),
      new CasRow("casInt16Array#", "casInt16"));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  // B3 misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /**
   * B3 cold arity-refusal builder: message construction lives here so every
   * hot entry stays well under the 325 B C2 inline budget. Previously a
   * short slot array surfaced as the JVM's own bounds refusal and a null
   * array or null builder as a raw {@code NullPointerException}; a null
   * side now saws -1 (never 0). Text matches the shared {@link
   * PrimopFamilySpi} refusal shape so valid arities emit byte-identical
   * bodies.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "narrowbacas ".concat(op).concat(" emitter physical slot arity: saw (")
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
        "narrowbacas ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /**
   * B3 cold slot-bounds refusal builder: a negative physical slot would
   * otherwise emit a corrupt classfile (or a verifier refusal far from this
   * site) instead of a fail-closed diagnostic at the offending primop.
   * Outlined so hot entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseSlot(String op, int slot) {
    return new IllegalArgumentException(
        "narrowbacas ".concat(op).concat(" emitter bad physical slot: saw ")
            .concat(Integer.toString(slot)));
  }

  /** Slot-bounds guard: every physical slot must name an allocated local. */
  private static void requireSlots(String op, int[] args, int[] results) {
    for (int s : args) {
      if (s < 0) {
        throw refuseSlot(op, s);
      }
    }
    for (int s : results) {
      if (s < 0) {
        throw refuseSlot(op, s);
      }
    }
  }

  /**
   * Arity guard: fail closed on malformed slots, delegate unchanged otherwise.
   * A null builder or null slot array refuses with an op-naming {@code
   * IllegalArgumentException}; negative slots refuse via the cold slot arm.
   * An exact-arity, non-negative shape delegates unchanged, so valid arities
   * emit byte-identical bodies. The witness store ({@code lstore
   * results[0]}) is unreachable on any refusal, so a failed CAS site can
   * never drop or forge the VarHandle old-value witness.
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (cb == null) {
        throw refuseBuilder(op);
      }
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      requireSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (CasRow row : CAS_ROWS) {
      // B3: the arity guard is the family cold builder (previously a
      // short slot array surfaced as the JVM's own bounds refusal and a
      // null array or builder as a raw NullPointerException).
      out.put(row.primop(), checked(row.primop(), 4, 1, emitter(row.method())));
    }
    return Map.copyOf(out);
  }

  private static Primops.Emitter emitter(String method) {
    return (cb, args, results) -> {
      cb.aload(args[0]);
      cb.lload(args[1]);
      cb.lload(args[2]);
      cb.lload(args[3]);
      cb.invokestatic(CD_OPS, method, MT_CAS);
      cb.lstore(results[0]);
    };
  }

  @Override public String id() { return "narrowbacas"; }
  @Override public Map<String, Handler> handlers() { return NO_HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return NO_CODEGEN_OWNED; }
  @Override public Set<String> controlEffects() { return NO_CONTROL_EFFECTS; }
}
