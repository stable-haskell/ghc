// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_void;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code mutvar} family (SPEC-GEN S2b, R2): MutVar plus pointer identity under {@code stg_call_arity}. Emitters moved from
 * {@code Primops}; {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/mutvar.json}.
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class MutVarFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "mutvar";
  }

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_MUTVAR = ClassDesc.of("ghcjvm.rts.MutVar");
  private static final MethodTypeDesc MT_MUTVAR_INIT =
      MethodTypeDesc.of(CD_void, CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_READ =
      MethodTypeDesc.of(CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_WRITE =
      MethodTypeDesc.of(CD_void, CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_CAX =
      MethodTypeDesc.of(CD_Object, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_XCHG =
      MethodTypeDesc.of(CD_Object, CD_Object);
  private static final MethodTypeDesc MT_MUTVAR_MODIFY = MethodTypeDesc.ofDescriptor(
      "(Lghcjvm/rts/MutVar;Ljava/lang/Object;)[Ljava/lang/Object;");
  private static final ClassDesc CD_THUNK = ClassDesc.of("ghcjvm.rts.Thunk");
  private static final MethodTypeDesc O_O = MethodTypeDesc.of(CD_Object, CD_Object);

  /*
   * Note [W194-04 MutVar Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (every lane
   * reads a[0..2]/r[0..1]), so a short array used to surface as the JVM's
   * own bounds refusal with no op attribution, a null array as a raw
   * NullPointerException, and a negative slot value was silently emitted
   * into the classfile far from the offending primop site. Every lane is
   * therefore wrapped in checked(op, wantArgs, wantResults) (the
   * ArrayFamily precedent): a null carrier/slots refuses with the
   * attributed null diagnostic and an off-arity array with an
   * IllegalArgumentException naming the op and the saw/want shapes, and a
   * negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot value
   * refuses with the op-attributed slot diagnostic. An exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies. Cell-value checks stay out of the emitter (MutVar compares by
   * holder-transparent identity in the RTS); the casMutVar# lane pins its
   * exact MutVar.compareAndExchange entry target so that audit stays bound.
   */

  /**
   * B3 cold arity-refusal builder shared by all eight mutvar lanes (no
   * per-name duplication). The {@code checked} guard keeps only the length
   * tests plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "mutvar ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the family id and the {@code physical
   * slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "mutvar ".concat(op).concat(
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
        "mutvar ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Deterministic slot guard (w285-s6a): the single predicate behind
   * {@link #checkSlots} for the casMutVar#/atomicModify lanes, mirrored by
   * the w285-s6a triad so compiler-side refusal and test oracle cannot
   * drift apart.
   */
  static boolean slotRefused(int slot) {
    return slot < 0 || slot > MAX_LOCAL;
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (slotRefused(a[i])) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (slotRefused(r[i])) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "mutvar ".concat(op).concat(" emitter body must not be null"));
    }
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // newMutVar#: a → State# → (# State#, MutVar# #)
    out.put("newMutVar#", checked("newMutVar#", 1, 1, (cb, a, r) -> {
      cb.new_(CD_MUTVAR);
      cb.dup();
      cb.aload(a[0]);
      cb.invokespecial(CD_MUTVAR, "<init>", MT_MUTVAR_INIT);
      cb.astore(r[0]);
    }));

    // readMutVar#: MutVar# → State# → (# State#, a #)
    out.put("readMutVar#", checked("readMutVar#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_MUTVAR);
      cb.invokevirtual(CD_MUTVAR, "read", MT_MUTVAR_READ);
      cb.astore(r[0]);
    }));

    // writeMutVar#: MutVar# → a → State# → State#
    out.put("writeMutVar#", checked("writeMutVar#", 2, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_MUTVAR);
      cb.aload(a[1]);
      cb.invokevirtual(CD_MUTVAR, "write", MT_MUTVAR_WRITE);
    }));

    // casMutVar#: mv → old → new → State# → (# State#, Int#, a #)
    // GHC: 0# = swapped, 1# = no swap; result a is final cell value.
    // XS-OD-4: the success check resolves published link holders on both
    // sides first (the shared Thunk.derefLinkHolder helper), matching the
    // holder-transparent swap in MutVar.compareAndExchange.
    out.put("casMutVar#", checked("casMutVar#", 3, 2, (cb, a, r) -> {
      Label ok = cb.newLabel();
      Label done = cb.newLabel();
      cb.aload(a[0]);
      cb.checkcast(CD_MUTVAR);
      cb.aload(a[1]);
      cb.aload(a[2]);
      cb.invokevirtual(CD_MUTVAR, "compareAndExchange", MT_MUTVAR_CAX);
      // stack: prev
      // Wave 29AE: raw-identity fast path. derefLinkHolder is a pure
      // function of its input, so a raw prev == expect hit proves the
      // holder-transparent match with zero static calls; only a raw miss
      // pays the two derefLinkHolder resolves. Same verdict either way, no
      // new slots, no stack-tax change.
      cb.dup(); // prev, prev
      cb.aload(a[1]); // prev, prev, expect
      cb.if_acmpeq(ok); // raw hit -> success (stack: prev)
      cb.dup(); // prev, prev
      cb.invokestatic(CD_THUNK, "derefLinkHolder", O_O);
      cb.aload(a[1]); // prev, deref(prev), expect
      cb.invokestatic(CD_THUNK, "derefLinkHolder", O_O);
      cb.if_acmpeq(ok);
      // fail: flag=1, result=prev
      cb.lconst_1();
      cb.lstore(r[0]);
      cb.astore(r[1]);
      cb.goto_(done);
      cb.labelBinding(ok);
      // success: flag=0, result=update (final cell value)
      cb.pop(); // drop prev
      cb.lconst_0();
      cb.lstore(r[0]);
      cb.aload(a[2]);
      cb.astore(r[1]);
      cb.labelBinding(done);
    }));

    // reallyUnsafePtrEquality#: a → b → Int#  (sameMutVar# desugars here).
    // XS-OD-3: both sides resolve published link holders first, so identity
    // through a linked constructor cycle matches native. Ordinary thunks
    // pass through untouched (derefLinkHolder never enters).
    out.put("reallyUnsafePtrEquality#", checked("reallyUnsafePtrEquality#", 2, 1, (cb, a, r) -> {
      Label yes = cb.newLabel();
      Label done = cb.newLabel();
      cb.aload(a[0]);
      cb.invokestatic(CD_THUNK, "derefLinkHolder", O_O);
      cb.aload(a[1]);
      cb.invokestatic(CD_THUNK, "derefLinkHolder", O_O);
      cb.if_acmpeq(yes);
      cb.lconst_0();
      cb.goto_(done);
      cb.labelBinding(yes);
      cb.lconst_1();
      cb.labelBinding(done);
      cb.lstore(r[0]);
    }));

    // atomicSwapMutVar#: mv → new → State# → (# State#, a #). Plain volatile
    // exchange; never enters old or new. The value travels the reference
    // lane as a raw Object (levpoly: LIFTED or UNLIFTED carriers alike).
    out.put("atomicSwapMutVar#", checked("atomicSwapMutVar#", 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_MUTVAR);
      cb.aload(a[1]);
      cb.invokevirtual(CD_MUTVAR, "getAndSet", MT_MUTVAR_XCHG);
      cb.astore(r[0]);
    }));

    // atomicModifyMutVar2#: mv → (a → c) → State# → (# State#, a, c #).
    // Calls MutVar.modify2 (allocate/install only, raw CAS, never evaluates
    // the function) and stores the two reference results: raw old, shared z.
    // Non-parking, non-control-effect: a plain emitter, no handler frame.
    // B3: both modify rows share emitModifyCall (identical bodies apart from
    // the callee name), so the lambdas stay one call each.
    out.put("atomicModifyMutVar2#",
        checked("atomicModifyMutVar2#", 2, 2, (cb, a, r) -> emitModifyCall(cb, a, r, "modify2")));

    // atomicModifyMutVar_#: mv → (a → a) → State# → (# State#, a, a #).
    // Same call shape via MutVar.modify, which installs z itself.
    out.put("atomicModifyMutVar_#",
        checked("atomicModifyMutVar_#", 2, 2, (cb, a, r) -> emitModifyCall(cb, a, r, "modify")));
    return Map.copyOf(out);
  }

  /**
   * B3 shared modify-call shape: {@code mv, function} in, {@code {old, z}}
   * out, unpacked to the two reference results immediately with no
   * intervening safe point. Identical for {@code modify2} and
   * {@code modify}; only the callee name differs.
   */
  private static void emitModifyCall(
      java.lang.classfile.CodeBuilder cb, int[] a, int[] r, String name) {
    cb.aload(a[0]);
    cb.checkcast(CD_MUTVAR);
    cb.aload(a[1]);
    cb.invokestatic(CD_MUTVAR, name, MT_MUTVAR_MODIFY);
    cb.dup();
    cb.iconst_0();
    cb.aaload();
    cb.astore(r[0]);
    cb.iconst_1();
    cb.aaload();
    cb.astore(r[1]);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
