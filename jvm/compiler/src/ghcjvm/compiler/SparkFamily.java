// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.classfile.TypeKind;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.Map;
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

  @Override
  public String id() {
    return "spark";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return Map.of(
        "par#", SparkFamily::emitPar,
        "spark#", SparkFamily::emitSpark,
        "getSpark#", SparkFamily::emitGetSpark,
        "numSparks#", SparkFamily::emitNumSparks);
  }

  @Override
  public Set<String> codegenOwned() {
    return Set.of();
  }

  @Override
  public Set<String> controlEffects() {
    return Set.of();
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
