// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.classfile.TypeKind;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Ordinary emitter lowerings for the four spark primops ({@code par#},
 * {@code spark#}, {@code getSpark#}, {@code numSparks#}) over the staged
 * {@link ghcjvm.rts.SparkPrimopOps} seam.
 *
 * <p>Pinned source types (stable-ghc-9.14 {@code primops.txt.pp} section
 * "Parallelism"): {@code par# :: a -> Int#} (always 1, lazy in its
 * argument), {@code spark# :: a -> State# s -> (# State# s, a #)} (sparks
 * like {@code par#} and returns its argument), {@code getSpark# :: State#
 * s -> (# State# s, Int#, a #)} ({@code (1, spark)} or {@code (0, False)},
 * never blocks), {@code numSparks# :: State# s -> (# State# s, Int# #)}
 * (local pool element count). The staged lineage ({@code
 * tests/primops/fixtures/spark-primop/SparkPrimopEntry.hs}) pins the same
 * shapes, including {@code spark#} returning its argument.
 *
 * <p>Frozen emitter contract (from the {@code SparkPrimopOps} docs, not
 * reinterpreted here): every site uses the calling fiber's shared
 * scheduler pool and capability ({@code f.scheduler.sparks}, {@code
 * f.capId}); {@code getSpark#} calls {@code getSpark} exactly once and
 * returns {@code .thunk} (never the administrative {@code Spark}), with a
 * canonical {@code False} payload on empty; {@code par#} never forces its
 * argument (the reference is passed through, never entered).
 *
 * <p>Per-name lanes (zero-width {@code State#} positions carry no slot):
 * <ul>
 * <li>{@code par#}: args {@code [thunk(ref)]} lands {@code
 *     (pool, cap, thunk)} on {@code SparkPrimopOps.par}; results {@code
 *     [Int# word]}.
 * <li>{@code spark#}: args {@code [thunk(ref)]} lands {@code
 *     (pool, cap, thunk)} on {@code SparkPrimopOps.spark}; results {@code
 *     [payload(ref)]} — the argument itself.
 * <li>{@code getSpark#}: no arg lanes; lands {@code (pool, cap)} on {@code
 *     SparkPrimopOps.getSpark} once; results {@code [flag word, payload
 *     ref]}. Null maps to flag 0 with a {@code False} payload, non-null
 *     maps to flag 1 with {@code .thunk} (branch shape mirrors {@code
 *     threadLabel#}).
 * <li>{@code numSparks#}: no arg lanes; lands {@code (pool, cap)} on
 *     {@code SparkPrimopOps.numSparks}; results {@code [Int# word]}.
 * </ul>
 *
 * <p>Empty-payload {@code False}: a plain emitter has no document access,
 * so it cannot allocate the program's own {@code False} constructor. It
 * fabricates one inline instead ({@code new Con.C0(Info.constructor(
 * "GHC.Types.False", 1, new byte[0]))}). This is sound because compiled
 * {@code case} scrutiny matches constructors by one-based {@code info.tag}
 * ({@code False} is tag 1), and a fieldless {@code C0} exposes nothing
 * else. Each empty call allocates a fresh instance (a plain emitter cannot
 * name a shared static); {@code reallyUnsafePtrEquality#} between two
 * empty results therefore disagrees with GHC's shared {@code
 * False_closure} — recorded target-profile limit, not a parity claim.
 *
 * <p>A fiber without a scheduler fails loudly with a {@code
 * NullPointerException} from the {@code scheduler}/{@code sparks} field
 * chain (all production allocators attach one; the {@code ThreadId.forFiber}
 * precedent likewise refuses scheduler-less fibers, just with a named
 * exception the emitter cannot afford).
 *
 * <p>Prep, not wired: this class is new and touches no shared file. The
 * integrator adds the four {@code Spec}s, the {@code spark.json} family
 * claims, and the family-list entry; see {@code SparkEmitCheck} registered
 * mode for the executable wiring pins.
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class SparkFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_SCHEDULER = ClassDesc.of("ghcjvm.rts.Scheduler");
  private static final ClassDesc CD_POOL = ClassDesc.of("ghcjvm.rts.SparkPool");
  private static final ClassDesc CD_SPARK = ClassDesc.of("ghcjvm.rts.SparkPool$Spark");
  private static final ClassDesc CD_SPARK_OPS = ClassDesc.of("ghcjvm.rts.SparkPrimopOps");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_CON_C0 = ClassDesc.of("ghcjvm.rts.Con$C0");

  // Assembled via of(), not parsed (the ThreadFamily MT_KILLTHREAD precedent).
  private static final MethodTypeDesc MT_PAR = MethodTypeDesc.of(
      ConstantDescs.CD_long, CD_POOL, ConstantDescs.CD_int, ConstantDescs.CD_Object);
  private static final MethodTypeDesc MT_SPARK = MethodTypeDesc.of(
      ConstantDescs.CD_Object, CD_POOL, ConstantDescs.CD_int, ConstantDescs.CD_Object);
  private static final MethodTypeDesc MT_GET_SPARK = MethodTypeDesc.of(
      CD_SPARK, CD_POOL, ConstantDescs.CD_int);
  private static final MethodTypeDesc MT_NUM_SPARKS = MethodTypeDesc.of(
      ConstantDescs.CD_long, CD_POOL, ConstantDescs.CD_int);
  private static final MethodTypeDesc MT_INFO_CONSTRUCTOR = MethodTypeDesc.of(
      CD_INFO, ConstantDescs.CD_String, ConstantDescs.CD_int,
      ConstantDescs.CD_byte.arrayType());
  private static final MethodTypeDesc MT_C0_INIT = MethodTypeDesc.of(
      ConstantDescs.CD_void, CD_INFO);

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /*
   * Note [W194-04 Spark Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (par# and
   * spark# read a[0]/r[0], getSpark# reads r[0..1], numSparks# reads
   * r[0]), so a short array used to surface as the JVM's own bounds
   * refusal with no op attribution, a null array as a raw
   * NullPointerException, and a negative slot value was silently emitted
   * into the classfile far from the offending primop site. Every lane is
   * therefore wrapped in checked(op, wantArgs, wantResults) (the
   * ArrayFamily precedent): a null carrier/slots refuses with the
   * attributed null diagnostic and an off-arity array with an
   * IllegalArgumentException naming the op and the saw/want shapes, and a
   * negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot value
   * refuses with the op-attributed slot diagnostic. A null op or body
   * refuses at registration time via {@code Objects.requireNonNull}
   * naming the op/family. An exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies. Pool/capability selection stays inside the RTS seam (every
   * site uses the calling fiber's shared pool and capId); each lane pins
   * its exact SparkPrimopOps entry target so that audit stays bound.
   */

  /**
   * B3 cold arity-refusal builder shared by all four spark lanes (no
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
        "spark ".concat(op).concat(" emitter physical slot arity: saw (")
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
        "spark ".concat(op).concat(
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
        "spark ".concat(op).concat(" emitter slot index out of bounds: ")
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

  /** Null/arity/slot-index guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "spark emitter op must not be null");
    Objects.requireNonNull(body,
        "spark ".concat(op).concat(" emitter body must not be null"));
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

  // B3: one static emitter table (no per-call Map.of); each lane keeps its
  // exact physical slot arity behind the shared guard.
  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "par#", checked("par#", 1, 1, SparkFamily::emitPar),
      "spark#", checked("spark#", 1, 1, SparkFamily::emitSpark),
      "getSpark#", checked("getSpark#", 0, 2, SparkFamily::emitGetSpark),
      "numSparks#", checked("numSparks#", 0, 1, SparkFamily::emitNumSparks));

  @Override
  public String id() {
    return "spark";
  }

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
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

  /** Pushes the calling fiber's shared pool; scheduler-less fibers NPE loudly. */
  private static void loadPool(CodeBuilder cb) {
    cb.aload(1); // current Fiber
    cb.getfield(CD_FIBER, "scheduler", CD_SCHEDULER);
    cb.getfield(CD_SCHEDULER, "sparks", CD_POOL);
  }

  /** Pushes the calling fiber's capability. */
  private static void loadCap(CodeBuilder cb) {
    cb.aload(1); // current Fiber
    cb.getfield(CD_FIBER, "capId", ConstantDescs.CD_int);
  }

  private static void emitPar(CodeBuilder cb, int[] args, int[] results) {
    loadPool(cb);
    loadCap(cb);
    cb.aload(args[0]); // thunk reference: passed through, never entered (pinned Par laziness)
    cb.invokestatic(CD_SPARK_OPS, "par", MT_PAR);
    cb.lstore(results[0]);
  }

  private static void emitSpark(CodeBuilder cb, int[] args, int[] results) {
    loadPool(cb);
    loadCap(cb);
    cb.aload(args[0]); // returned as-is by the seam, alongside the push
    cb.invokestatic(CD_SPARK_OPS, "spark", MT_SPARK);
    cb.astore(results[0]);
  }

  private static void emitGetSpark(CodeBuilder cb, int[] args, int[] results) {
    loadPool(cb);
    loadCap(cb);
    cb.invokestatic(CD_SPARK_OPS, "getSpark", MT_GET_SPARK);
    Label live = cb.newLabel();
    Label done = cb.newLabel();
    cb.dup();
    cb.ifnonnull(live);
    cb.pop();
    cb.lconst_0();
    cb.lstore(results[0]);
    emitFalse(cb);
    cb.astore(results[1]);
    cb.goto_(done);
    cb.labelBinding(live);
    cb.getfield(CD_SPARK, "thunk", ConstantDescs.CD_Object);
    cb.astore(results[1]);
    cb.lconst_1();
    cb.lstore(results[0]);
    cb.labelBinding(done);
  }

  /** A fieldless tag-1 {@code False}: case scrutiny matches by tag, needing nothing else. */
  private static void emitFalse(CodeBuilder cb) {
    cb.new_(CD_CON_C0);
    cb.dup();
    cb.ldc("GHC.Types.False");
    cb.iconst_1(); // one-based dataConTag: False is 1
    cb.iconst_0();
    cb.newarray(TypeKind.BYTE);
    cb.invokestatic(CD_INFO, "constructor", MT_INFO_CONSTRUCTOR);
    cb.invokespecial(CD_CON_C0, "<init>", MT_C0_INIT);
  }

  private static void emitNumSparks(CodeBuilder cb, int[] args, int[] results) {
    loadPool(cb);
    loadCap(cb);
    cb.invokestatic(CD_SPARK_OPS, "numSparks", MT_NUM_SPARKS);
    cb.lstore(results[0]);
  }
}
