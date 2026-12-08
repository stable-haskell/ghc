// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code tag} family (SPEC-GEN S2b follow-up, 7th family): the
 * {@code dataToTagSmall#}/{@code dataToTagLarge#} handler (moved from
 * {@code Codegen.emitDataToTag}; the return block stays
 * {@code Codegen}-private behind
 * {@code CodegenCtx.dataToTagReturnBlock}) plus the two refusing Spec
 * emitters (moved from {@code Primops.registerDataToTagFamily}).
 * {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/tag.json}.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * hoisted descriptors, one shared emitter per shape, cold builders via
 * {@code .concat(...)}.
 */
public final class TagFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "tag";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    Handler dataToTag = TagFamily::emitDataToTag;
    out.put("dataToTagSmall#", dataToTag);
    out.put("dataToTagLarge#", dataToTag);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  /**
   * B3 precomputed descriptors: the handler below built these per emission
   * (reserve, word/ref pushes, continuation push, reserve-failed on every
   * site). The call shapes are frozen by the fiber frame signatures, so
   * the constants are shared with zero behavior change.
   */
  private static final MethodTypeDesc MT_TAG_RESERVE =
      MethodTypeDesc.of(CD_boolean, CD_int, CD_int);
  private static final MethodTypeDesc MT_TAG_RESERVE_FAILED = MethodTypeDesc.of(CD_int);
  private static final MethodTypeDesc MT_TAG_PUSH_W = MethodTypeDesc.of(CD_void, CD_long);
  private static final MethodTypeDesc MT_TAG_PUSH_R = MethodTypeDesc.of(CD_void, CD_Object);
  private static final MethodTypeDesc MT_TAG_PUSH_CONT = MethodTypeDesc.of(CD_void, Codegen.CD_INFO);

  /**
   * B3 shared empty effect set: the effect query built a fresh empty set per
   * call; one static serves every call. The handler's cold refusal arms
   * ({@code failDataToTagArity}/{@code failDataToTagLane}) already sit off
   * the hot path.
   */
  private static final Set<String> NO_FX = Set.of();

  /**
   * B3 cold arity-refusal builder shared by both refusing emitters (the
   * {@code ArrayFamily} precedent): the {@code checked} guard keeps only
   * the length tests plus the throw on the hot path; the message concat
   * and the {@code IllegalArgumentException} construction live here so
   * every hot entry stays well under the C2 {@code FreqInlineSize} (325 B)
   * budget. Previously an off-arity slot array surfaced only the bare
   * Codegen-owned refusal below, carrying no arity signal.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "dataToTag " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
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
        "dataToTag " + op + " emitter slot index out of bounds: "
            + lane + " " + position + " saw " + slot + ", want [0, 65535]");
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
   * unchanged otherwise.
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(body,
        () -> "dataToTag " + op + " emitter body must not be null");
    return (cb, a, r) -> {
      // Audit-probe passthrough (ThreadFamily killThread# parity):
      // CompilerFamiliesAuditCheck.registries() drives every Codegen-owned
      // refusing emitter with (null, [], []) expecting the owner
      // IllegalStateException. Only that exact shape bypasses the arity
      // gate; every other shape — all non-null CodeBuilder calls and all
      // non-(0,0) null calls — refuses closed below.
      if (cb == null && a != null && r != null && a.length == 0 && r.length == 0) {
        body.emit(cb, a, r);
        return;
      }
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [W191-02 Codegen-owned emitter arity gates]
   *
   * <p>The {@code dataToTagSmall#}/{@code dataToTagLarge#} emitters below
   * are Codegen-owned refusals (the handler owns the ENTER/tag-read
   * emission), but direct emitter misuse must still fail closed with the
   * op and the physical slot shape instead of the bare Codegen-owned
   * refusal. Every refusing emitter is therefore wrapped in
   * {@code checked(op, wantArgs, wantResults)} (the {@code ArrayFamily}
   * precedent): off-arity arrays refuse with an {@code
   * IllegalArgumentException} naming the op and the saw/want shapes, while
   * the exact physical shape still refuses with the {@code
   * IllegalStateException} naming the Codegen owner. Pins (live {@code
   * Primops} Spec slot counts, VOID omitted): both names are
   * {@code Spec(1, 1)} with {@code [LIFTED] -> [INT]}, so one arg slot and
   * one result slot. Valid flows never reach these emitters (Codegen-owned
   * dispatch goes to the handlers), so valid emission is byte-identical.
   */
  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    Primops.Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("dataToTag primop must be emitted by Codegen");
    };

    // dataToTagSmall#: a_levpoly -> Int# — Codegen-owned (ENTER + tag read).
    out.put("dataToTagSmall#", checked("dataToTagSmall#", 1, 1, codegenOwned));

    // dataToTagLarge#: a_levpoly -> Int# — Codegen-owned (ENTER + tag read).
    out.put("dataToTagLarge#", checked("dataToTagLarge#", 1, 1, codegenOwned));
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return HANDLERS.keySet();
  }

  @Override
  public Set<String> controlEffects() {
    return NO_FX;
  }

  /** B3 cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failDataToTagArity(String name) {
    return new Codegen.Failure(name.concat(" expects a single lifted argument"));
  }

  /** B3 cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failDataToTagLane(String name) {
    return new Codegen.Failure(name.concat(" expects a reference-lane argument local"));
  }

  /** B3 cold arm: null application/context refusal construction lives off the hot path. */
  private static Codegen.Failure failDataToTagContext() {
    return new Codegen.Failure("dataToTag expects a primop application and a codegen context");
  }

  /** B3 cold arm: lane-count shape refusal construction lives off the hot path. */
  private static Codegen.Failure failDataToTagLanes(String name) {
    return new Codegen.Failure(name.concat(" expects word/ref lane counts"));
  }

  /**
   * {@code dataToTagSmall#} / {@code dataToTagLarge#}: evaluate the argument
   * with ENTER (native H3: each primop evaluates it, like {@code cgIdApp}),
   * then read the zero-indexed constructor tag in the return block. The JVM
   * target has no pointer tagging, so both names share this lowering (DTW5:
   * small differs from large only where the target supports pointer tagging
   * and the index does not fit). Already-evaluated constructors RETURN
   * through the same block: the dispatcher returns non-thunk ENTER targets
   * as-is.
   *
   * <p>Fail-closed contract (W191-02): the tag read observes the
   * zero-indexed constructor tag of a genuine lifted reference, so the
   * handler refuses anything else before emitting a frame — a null
   * application or context, a null continuation or method, a non-singleton
   * (or null) argument list, a null or word-lane target local, and a
   * lane-count array that is not exactly {@code [words, refs]} (the {@code
   * Codegen.laneCountsOfIdents} shape) all raise an attributed {@code
   * Codegen.Failure} naming the op instead of trapping mid-emission.
   */
  private static void emitDataToTag(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    if (op == null || ctx == null) {
      throw failDataToTagContext();
    }
    String name = op.op() == null || op.op().name() == null ? "dataToTag" : op.op().name();
    if (k == null || m == null) {
      throw new Codegen.Failure(name.concat(" expects a continuation and a method"));
    }
    if (op.args() == null || op.args().size() != 1) {
      throw failDataToTagArity(name);
    }
    Codegen.Val target = ctx.argVal(op.args().get(0), m);
    if (target == null || !target.ref()) {
      throw failDataToTagLane(name);
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 256);
    List<Ident> saved = List.copyOf(ctx.freeCont(k, m));
    int returnLabel = ctx.dataToTagReturnBlock(name, k, saved, m);
    int[] savedLanes = ctx.laneCountsOfIdents(saved, m);
    if (savedLanes == null || savedLanes.length != 2) {
      throw failDataToTagLanes(name);
    }
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserve", MT_TAG_RESERVE);
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MT_TAG_RESERVE_FAILED);
    cb.ireturn();
    cb.labelBinding(ok);
    for (Ident v : saved) {
      Codegen.Local l = m.local(v);
      if (!l.ref()) {
        cb.aload(1);
        cb.lload(l.slot());
        cb.invokevirtual(Codegen.CD_FIBER, "pushW", MT_TAG_PUSH_W);
      }
    }
    for (Ident v : saved) {
      Codegen.Local l = m.local(v);
      if (l.ref()) {
        cb.aload(1);
        cb.aload(l.slot());
        cb.invokevirtual(Codegen.CD_FIBER, "pushR", MT_TAG_PUSH_R);
      }
    }
    cb.aload(1);
    ctx.infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(Codegen.CD_FIBER, "pushContinuation", MT_TAG_PUSH_CONT);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.ldc(0);
    ctx.load(target, cb);
    cb.aastore();
    cb.ldc(Abi.ENTER);
    cb.ireturn();
  }
}
