// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MutVar;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.SparkPool;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.TraceSink;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.TypeKind;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.function.Consumer;

/**
 * B3 (perf-codegen-prim-misc-b3): JVM compiler-emission overhead slice over
 * the eqaddr, etctrace, wait, keepalive, minmax, mutvar, nand, noduplicate,
 * prefetch, readword8, showbytes, sized, spark, subwordaddrcas, touch,
 * unpackclosure, wherefrom, widechar, writewidechar, and writeword8 lanes.
 *
 * <p>Three emission cleanups, all 100% general-purpose (keyed only on lane
 * shapes and slot identity; zero benchmark, symbol, module, or constant
 * recognition; zero new flags):
 *
 * <ul>
 *   <li>Hoisted descriptor/method-type/row tables: the sized width table,
 *   the prefetch/minmax/subword/widechar row tables, and the shared
 *   min/max, erasure, and modify-call shapes are {@code static final};
 *   every family registry ({@code handlers}, {@code codegenOwned}, {@code
 *   controlEffects}, {@code emitters}) is a static instance.
 *   <li>No per-emit boxed/collection allocation: emitters carry only slot
 *   loads and the single entry call (no {@code valueOf}, no {@code
 *   Map/Set/List.of}, no fresh descriptor per emission); the emitted
 *   static probes carry exactly one RTS entry invoke and zero
 *   boxing/collection invokes; the fiber-convention stubs verify through
 *   {@link ClassFile} plus HotSpot define (the {@code EtcTraceCheck}
 *   instance-method precedent: {@link Loader#check} requires a {@code
 *   Code} superclass).
 *   <li>Outlined cold refusals: every executing family shares one cold
 *   {@code refuseArity} builder (message concat plus exception
 *   construction live off the hot path; the guard keeps only the length
 *   tests plus the throw); every touched probe stays under C2 {@code
 *   FreqInlineSize} (325 B).
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the static registries are call-stable, the descriptors
 *   equal fresh constructions (pinned as entry edges in the emitted
 *   bytes), the row tables are static, every touched emitter keeps its
 *   exact entry descriptor in the emitted bytes with zero boxing invokes,
 *   every static probe passes {@link Loader#check} plus HotSpot
 *   define-time verification, and every emitted method stays under 325 B.
 *   <li>Positive ({@code +}): every touched executing emitter runs
 *   against independent oracles (pure/native/static address comparison
 *   grids, sink event/marker/binary posts, Java double/float arithmetic,
 *   MutVar CAS/swap/modify lifecycles, native byte/char round-trips,
 *   show-bytes rendering plus the affine fold, sized wrap/divide/shift
 *   vectors, spark pool accounting, subword CAS); the codegen-owned lanes
 *   pin their registered Spec wiring plus handler identity.
 *   <li>Negative ({@code -}): short/long slot arrays refuse with the exact
 *   new arity message, handler-owned emitters keep their exact
 *   codegen-owned refusals, zero divisors raise the exact {@code
 *   ArithmeticException} messages, and phantom primops resolve to {@code
 *   null}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, sizes, messages), not wall-clock ratios. No
 * workload, module, or benchmark recognition participates.
 */
public final class PerfCodegenPrimMiscB3Check {
  private PerfCodegenPrimMiscB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok primmisc-b3-" : "FAIL primmisc-b3-") + name + (ok ? "" : ": " + detail));
    if (ok) {
      cases++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      regressionRegistries();
    } catch (Throwable t) {
      check("regression-registries runs", false, String.valueOf(t));
    }
    try {
      regressionDescriptors();
    } catch (Throwable t) {
      check("regression-descriptors runs", false, String.valueOf(t));
    }
    try {
      regressionSharing();
    } catch (Throwable t) {
      check("regression-sharing runs", false, String.valueOf(t));
    }
    try {
      regressionNoAllocShapes();
    } catch (Throwable t) {
      check("regression-noalloc runs", false, String.valueOf(t));
    }
    try {
      positiveEqAddr();
    } catch (Throwable t) {
      check("positive-eqaddr runs", false, String.valueOf(t));
    }
    try {
      positiveEtcTrace();
    } catch (Throwable t) {
      check("positive-etctrace runs", false, String.valueOf(t));
    }
    try {
      positiveMinMax();
    } catch (Throwable t) {
      check("positive-minmax runs", false, String.valueOf(t));
    }
    try {
      positiveMutVar();
    } catch (Throwable t) {
      check("positive-mutvar runs", false, String.valueOf(t));
    }
    try {
      positiveNoopTouchPrefetch();
    } catch (Throwable t) {
      check("positive-noop runs", false, String.valueOf(t));
    }
    try {
      positiveReadWriteAddr();
    } catch (Throwable t) {
      check("positive-readwrite runs", false, String.valueOf(t));
    }
    try {
      positiveShowBytes();
    } catch (Throwable t) {
      check("positive-showbytes runs", false, String.valueOf(t));
    }
    try {
      positiveSized();
    } catch (Throwable t) {
      check("positive-sized runs", false, String.valueOf(t));
    }
    try {
      positiveSpark();
    } catch (Throwable t) {
      check("positive-spark runs", false, String.valueOf(t));
    }
    try {
      positiveHandlerWiring();
    } catch (Throwable t) {
      check("positive-wiring runs", false, String.valueOf(t));
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("negative-refusals runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-codegen-prim-misc-b3-cases " + cases);
  }

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  /** Emits {@code emitter} as a static {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, Consumer<CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.PrimmiscB3Probe" + (probeCounter++);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> {
          clb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
          clb.withMethodBody("op", descriptor,
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cb -> {
                emitter.emit(cb, args, results);
                tail.accept(cb);
              });
        });
    List<?> errors = ClassFile.of().verify(bytes);
    require(errors.isEmpty(), "classfile verification failed: " + tag + ": " + errors);
    try {
      Loader.check(cls.replace('.', '/'), cls.replace('.', '/'), bytes);
    } catch (Loader.Rejected rej) {
      throw new AssertionError("Loader.check rejected " + tag + ": " + rej.getMessage(), rej);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return new Probe(bytes, lookup.findStatic(lookup.lookupClass(), "op", type));
  }

  /** Fiber-convention stub: instance method with the fiber at slot 1. */
  private record FiberStub(byte[] bytes, MethodHandle bound) {}

  /**
   * Emits {@code emitter} as an instance-method {@code op} with the fiber
   * at slot 1 (the block-method layout fiber emitters assume). Verifies
   * through {@link ClassFile} plus HotSpot define (the {@code
   * EtcTraceCheck} precedent; {@link Loader#check} requires a {@code
   * Code} superclass, which these stubs do not have).
   */
  private static FiberStub emitFiberStub(String tag, Primops.Emitter emitter, int[] args,
      int[] results, MethodTypeDesc descriptor, MethodType type, Consumer<CodeBuilder> tail)
      throws Throwable {
    String cls = "ghcjvm.compiler.PrimmiscB3Fiber" + (probeCounter++);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> {
          clb.withMethodBody("<init>", MethodTypeDesc.of(ConstantDescs.CD_void),
              ClassFile.ACC_PUBLIC,
              cb -> {
                cb.aload(0);
                cb.invokespecial(ConstantDescs.CD_Object, "<init>",
                    MethodTypeDesc.of(ConstantDescs.CD_void));
                cb.return_();
              });
          clb.withMethodBody("op", descriptor, ClassFile.ACC_PUBLIC,
              cb -> {
                emitter.emit(cb, args, results);
                tail.accept(cb);
              });
        });
    List<?> errors = ClassFile.of().verify(bytes);
    require(errors.isEmpty(), "classfile verification failed: " + tag + ": " + errors);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    Object recv = lookup.lookupClass().getConstructor().newInstance();
    return new FiberStub(bytes, lookup.findVirtual(lookup.lookupClass(), "op", type).bindTo(recv));
  }

  /** Two reference-lane operands, one word-lane result. */
  private static Probe emitObjObjLong(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, Object.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
  }

  /** One reference-lane operand, one reference-lane result. */
  private static Probe emitObjObj(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
  }

  /** Two reference-lane operands, no results. */
  private static Probe emitObjObjVoid(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(void.class, Object.class, Object.class), CodeBuilder::return_);
  }

  /** One reference-lane operand, no results. */
  private static Probe emitObjVoid(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object),
        MethodType.methodType(void.class, Object.class), CodeBuilder::return_);
  }

  /** No operands, no results. */
  private static Probe emitVoidVoid(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[0], new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void),
        MethodType.methodType(void.class), CodeBuilder::return_);
  }

  /** One reference plus one word operand, one word-lane result. */
  private static Probe emitObjLongLong(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
  }

  /** One reference plus two word operands, no results. */
  private static Probe emitObjLongLongVoid(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, long.class),
        CodeBuilder::return_);
  }

  /** One reference plus two word operands, one word-lane result. */
  private static Probe emitObjLongLongLong(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3}, new int[] {5},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, long.class),
        cb -> {
          cb.lload(5);
          cb.lreturn();
        });
  }

  /** Three reference-lane operands; returns the word-lane result (cas flag). */
  private static Probe emitCasFlag(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 2}, new int[] {3, 5},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, Object.class, Object.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
  }

  /** Three reference-lane operands; returns the reference-lane result (cas value). */
  private static Probe emitCasValue(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 2}, new int[] {3, 5},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class, Object.class, Object.class),
        cb -> {
          cb.aload(5);
          cb.areturn();
        });
  }

  /** Two reference-lane operands, one reference-lane result. */
  private static Probe emitObjObjObj(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class, Object.class),
        cb -> {
          cb.aload(2);
          cb.areturn();
        });
  }

  /** Two reference-lane operands, two reference-lane results; returns one lane. */
  private static Probe emitModifyLane(String name, Primops.Emitter emitter, boolean old)
      throws Throwable {
    return emitProbe(name + (old ? "-old" : "-z"), emitter, new int[] {0, 1}, new int[] {2, 3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class, Object.class),
        cb -> {
          cb.aload(old ? 2 : 3);
          cb.areturn();
        });
  }

  /** Two word-lane operands, one word-lane result. */
  private static Probe emitWord2(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 2}, new int[] {4},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class, long.class),
        cb -> {
          cb.lload(4);
          cb.lreturn();
        });
  }

  /** One word-lane operand, one word-lane result. */
  private static Probe emitWord1(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
  }

  /** Two word-lane operands, two word-lane results packed as {@code long[2]}. */
  private static Probe emitWordPair(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 2}, new int[] {4, 6},
        MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"), ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(long[].class, long.class, long.class),
        cb -> {
          cb.bipush(2);
          cb.newarray(TypeKind.LONG);
          cb.dup();
          cb.iconst_0();
          cb.lload(4);
          cb.lastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(6);
          cb.lastore();
          cb.areturn();
        });
  }

  /** One reference plus four word operands, one word-lane result (the affine fold). */
  private static Probe emitFold(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3, 5, 7}, new int[] {9},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, long.class, long.class,
            long.class),
        cb -> {
          cb.lload(9);
          cb.lreturn();
        });
  }

  /** Fiber at slot 1 plus one reference operand, no results. */
  private static FiberStub emitFiberObjVoid(String name, Primops.Emitter emitter) throws Throwable {
    return emitFiberStub(name, emitter, new int[] {2}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, EmitterSupport.CD_FIBER,
            ConstantDescs.CD_Object),
        MethodType.methodType(void.class, Fiber.class, Object.class), CodeBuilder::return_);
  }

  /** Fiber at slot 1 plus reference and word operands, no results. */
  private static FiberStub emitFiberObjLongVoid(String name, Primops.Emitter emitter)
      throws Throwable {
    return emitFiberStub(name, emitter, new int[] {2, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, EmitterSupport.CD_FIBER, ConstantDescs.CD_Object,
            ConstantDescs.CD_long),
        MethodType.methodType(void.class, Fiber.class, Object.class, long.class),
        CodeBuilder::return_);
  }

  /** Fiber at slot 1 plus one reference operand, one word-lane result. */
  private static FiberStub emitFiberObjLong(String name, Primops.Emitter emitter) throws Throwable {
    return emitFiberStub(name, emitter, new int[] {2}, new int[] {4},
        MethodTypeDesc.of(ConstantDescs.CD_long, EmitterSupport.CD_FIBER,
            ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Fiber.class, Object.class),
        cb -> {
          cb.lload(4);
          cb.lreturn();
        });
  }

  /** Fiber at slot 1 plus one reference operand, one reference-lane result. */
  private static FiberStub emitFiberObjObj(String name, Primops.Emitter emitter) throws Throwable {
    return emitFiberStub(name, emitter, new int[] {2}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, EmitterSupport.CD_FIBER,
            ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Fiber.class, Object.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
  }

  /** Fiber at slot 1, no operands, one word-lane result. */
  private static FiberStub emitFiberLong(String name, Primops.Emitter emitter) throws Throwable {
    return emitFiberStub(name, emitter, new int[0], new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, EmitterSupport.CD_FIBER),
        MethodType.methodType(long.class, Fiber.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
  }

  /** Fiber at slot 1, no operands; returns one getSpark result lane. */
  private static FiberStub emitGetSparkLane(String name, Primops.Emitter emitter, boolean flag)
      throws Throwable {
    return emitFiberStub(name + (flag ? "-flag" : "-payload"), emitter, new int[0],
        new int[] {2, 4},
        flag
            ? MethodTypeDesc.of(ConstantDescs.CD_long, EmitterSupport.CD_FIBER)
            : MethodTypeDesc.of(ConstantDescs.CD_Object, EmitterSupport.CD_FIBER),
        flag
            ? MethodType.methodType(long.class, Fiber.class)
            : MethodType.methodType(Object.class, Fiber.class),
        cb -> {
          if (flag) {
            cb.lload(2);
            cb.lreturn();
          } else {
            cb.aload(4);
            cb.areturn();
          }
        });
  }

  // ---------------------------------------------------------- bytecode scans

  private static List<CodeElement> elements(byte[] bytes, String method) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().equalsString(method) && m.code().isPresent()) {
        return new ArrayList<>(m.code().get().elementList());
      }
    }
    throw new AssertionError("no code: " + method);
  }

  private static int countInvoke(byte[] bytes, String method, String owner, String call) {
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof InvokeInstruction invoke
          && invoke.method().owner().asInternalName().equals(owner)
          && invoke.method().name().stringValue().equals(call)) {
        n++;
      }
    }
    return n;
  }

  private static int countInvokeDesc(byte[] bytes, String method, String owner, String call,
      String desc) {
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof InvokeInstruction invoke
          && invoke.method().owner().asInternalName().equals(owner)
          && invoke.method().name().stringValue().equals(call)
          && invoke.method().type().toString().equals(desc)) {
        n++;
      }
    }
    return n;
  }

  private static int countBoxing(byte[] bytes, String method) {
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof InvokeInstruction invoke) {
        String owner = invoke.method().owner().asInternalName();
        String call = invoke.method().name().stringValue();
        if ((owner.equals("java/lang/Integer") || owner.equals("java/lang/Long")
                || owner.equals("java/lang/Boolean") || owner.equals("java/lang/Byte"))
            && call.equals("valueOf")) {
          n++;
        }
        if ((owner.equals("java/util/Map") || owner.equals("java/util/Set")
                || owner.equals("java/util/List"))
            && call.equals("of")) {
          n++;
        }
      }
    }
    return n;
  }

  private static void pinBudget(String tag, byte[] bytes, String method) {
    int size = HotMethodOutliner.codeBytes(bytes, method);
    System.out.println("primmisc-b3-bytecode " + tag + "." + method + "=" + size + "B");
    check("budget-" + tag + "-under-325", size < HotMethodOutliner.FREQ_INLINE_SIZE,
        size + "B >= 325");
  }

  private static Primops.Emitter emitterOf(String name) {
    for (PrimopFamilySpi fam : ALL_FAMS) {
      Primops.Emitter e = fam.emitters().get(name);
      if (e != null) {
        return e;
      }
    }
    throw new AssertionError("missing family emitter: " + name);
  }

  // ---------------------------------------------------------- families

  private static final List<PrimopFamilySpi> ALL_FAMS = List.of(new EqAddrFamily(),
      new EtcTraceFamily(), new FdWaitFamily(), new KeepAliveFamily(), new MinMaxFamily(),
      new MutVarFamily(), new NandFamily(), new NoDuplicateFamily(), new PrefetchFamily(),
      new ReadWord8Family(), new ShowBytesFamily(), new SizedFamily(), new SparkFamily(),
      new SubwordAddrCasFamily(), new TouchFamily(), new UnpackClosureFamily(),
      new WhereFromFamily(), new WideCharFamily(), new WriteWideCharFamily(),
      new WriteWord8Family());

  // ---------------------------------------------------------- regression

  /** The B3 static registries are call-stable (fails on fresh-per-call shapes). */
  private static void regressionRegistries() {
    for (PrimopFamilySpi fam : ALL_FAMS) {
      String id = fam.id();
      check("regression-registry-handlers-" + id, fam.handlers() == fam.handlers(),
          "handlers() allocates per call in " + id);
      check("regression-registry-owned-" + id, fam.codegenOwned() == fam.codegenOwned(),
          "codegenOwned() allocates per call in " + id);
      check("regression-registry-effects-" + id, fam.controlEffects() == fam.controlEffects(),
          "controlEffects() allocates per call in " + id);
      check("regression-registry-emitters-" + id, fam.emitters() == fam.emitters(),
          "emitters() rebuilds per call in " + id);
    }
    check("regression-owned-wait",
        new FdWaitFamily().codegenOwned().equals(
            java.util.Set.of("waitRead#", "waitWrite#")),
        "wait codegenOwned drift");
    check("regression-owned-keepalive",
        new KeepAliveFamily().codegenOwned().equals(java.util.Set.of("keepAlive#")),
        "keepalive codegenOwned drift");
    check("regression-owned-nand",
        new NandFamily().codegenOwned().equals(
            java.util.Set.of("fetchNandWordAddr#", "fetchNandIntArray#")),
        "nand codegenOwned drift");
    check("regression-owned-unpackclosure",
        new UnpackClosureFamily().codegenOwned().equals(java.util.Set.of("unpackClosure#")),
        "unpackclosure codegenOwned drift");
    check("regression-owned-wherefrom",
        new WhereFromFamily().codegenOwned().equals(java.util.Set.of("whereFrom#")),
        "wherefrom codegenOwned drift");
    check("regression-effects-keepalive",
        new KeepAliveFamily().controlEffects().equals(java.util.Set.of("keepAlive#")),
        "keepalive controlEffects drift");
    for (PrimopFamilySpi fam : ALL_FAMS) {
      if (fam.id().equals("keepalive")) {
        continue;
      }
      check("regression-effects-empty-" + fam.id(), fam.controlEffects().isEmpty(),
          fam.id() + " effects drift");
    }
    for (PrimopFamilySpi fam : ALL_FAMS) {
      String id = fam.id();
      boolean handlerOwned =
          id.equals("wait") || id.equals("keepalive") || id.equals("nand")
              || id.equals("unpackclosure") || id.equals("wherefrom");
      check("regression-handlers-" + (handlerOwned ? "owned-" : "empty-") + id,
          handlerOwned == !fam.handlers().isEmpty(),
          id + " handlers drift: " + fam.handlers().keySet());
    }
  }

  private static void expectStaticFinal(Class<?> cls, String field) {
    try {
      Field f = cls.getDeclaredField(field);
      int mods = f.getModifiers();
      check("regression-static-" + cls.getSimpleName() + "-" + field,
          Modifier.isStatic(mods) && Modifier.isFinal(mods), field + " is not static final");
    } catch (NoSuchFieldException e) {
      check("regression-static-" + cls.getSimpleName() + "-" + field, false, "missing: " + field);
    }
  }

  /** Descriptors, row tables, and refusal builders are hoisted statics. */
  private static void regressionDescriptors() {
    for (String cls : new String[] {"ghcjvm.compiler.EqAddrFamily",
        "ghcjvm.compiler.EtcTraceFamily", "ghcjvm.compiler.MinMaxFamily",
        "ghcjvm.compiler.MutVarFamily", "ghcjvm.compiler.NoDuplicateFamily",
        "ghcjvm.compiler.PrefetchFamily", "ghcjvm.compiler.ReadWord8Family",
        "ghcjvm.compiler.ShowBytesFamily", "ghcjvm.compiler.SizedFamily",
        "ghcjvm.compiler.SparkFamily", "ghcjvm.compiler.SubwordAddrCasFamily",
        "ghcjvm.compiler.TouchFamily", "ghcjvm.compiler.WideCharFamily",
        "ghcjvm.compiler.WriteWideCharFamily", "ghcjvm.compiler.WriteWord8Family"}) {
      try {
        Class<?> c = Class.forName(cls);
        expectStaticFinal(c, "NO_HANDLERS");
        expectStaticFinal(c, "NO_CODEGEN_OWNED");
        expectStaticFinal(c, "NO_CONTROL_EFFECTS");
      } catch (ClassNotFoundException e) {
        check("regression-static-" + cls, false, "missing class");
      }
    }
    for (String cls : new String[] {"ghcjvm.compiler.FdWaitFamily",
        "ghcjvm.compiler.KeepAliveFamily", "ghcjvm.compiler.NandFamily",
        "ghcjvm.compiler.UnpackClosureFamily", "ghcjvm.compiler.WhereFromFamily"}) {
      try {
        Class<?> c = Class.forName(cls);
        expectStaticFinal(c, "CODEGEN_OWNED");
      } catch (ClassNotFoundException e) {
        check("regression-static-" + cls, false, "missing class");
      }
    }
    try {
      expectStaticFinal(Class.forName("ghcjvm.compiler.KeepAliveFamily"), "CONTROL_EFFECTS");
      expectStaticFinal(Class.forName("ghcjvm.compiler.NandFamily"), "WORD_RESULTS");
      expectStaticFinal(Class.forName("ghcjvm.compiler.NandFamily"), "INT_RESULTS");
      expectStaticFinal(Class.forName("ghcjvm.compiler.PrefetchFamily"), "PREFETCH_ROWS");
      expectStaticFinal(Class.forName("ghcjvm.compiler.PrefetchFamily"), "ERASE");
      expectStaticFinal(Class.forName("ghcjvm.compiler.MinMaxFamily"), "MINMAX_ROWS");
      expectStaticFinal(Class.forName("ghcjvm.compiler.SubwordAddrCasFamily"), "CAS_ROWS");
      expectStaticFinal(Class.forName("ghcjvm.compiler.WideCharFamily"), "WIDECHAR_SPECS");
      expectStaticFinal(Class.forName("ghcjvm.compiler.WriteWideCharFamily"),
          "WRITEWIDECHAR_SPECS");
      expectStaticFinal(Class.forName("ghcjvm.compiler.WriteWord8Family"), "WRITEWORD8_SPECS");
      expectStaticFinal(Class.forName("ghcjvm.compiler.SizedFamily"), "WIDTHS");
    } catch (ClassNotFoundException e) {
      check("regression-static-rowtables", false, "missing class");
    }
    check("regression-census-prefetch",
        new PrefetchFamily().emitters().size() == 16, "prefetch row count drift");
    check("regression-census-sized",
        new SizedFamily().emitters().size() == 164, "sized lane count drift");
    check("regression-census-spark",
        new SparkFamily().emitters().keySet().equals(
            java.util.Set.of("par#", "spark#", "getSpark#", "numSparks#")),
        "spark census drift");
    for (String cls : new String[] {"ghcjvm.compiler.EqAddrFamily",
        "ghcjvm.compiler.EtcTraceFamily", "ghcjvm.compiler.MinMaxFamily",
        "ghcjvm.compiler.MutVarFamily", "ghcjvm.compiler.NoDuplicateFamily",
        "ghcjvm.compiler.PrefetchFamily", "ghcjvm.compiler.ReadWord8Family",
        "ghcjvm.compiler.ShowBytesFamily", "ghcjvm.compiler.SizedFamily",
        "ghcjvm.compiler.SparkFamily", "ghcjvm.compiler.SubwordAddrCasFamily",
        "ghcjvm.compiler.TouchFamily", "ghcjvm.compiler.WideCharFamily",
        "ghcjvm.compiler.WriteWideCharFamily", "ghcjvm.compiler.WriteWord8Family"}) {
      boolean one = false;
      try {
        one = Class.forName(cls).getDeclaredMethod("refuseArity", String.class, int.class,
            int.class, int.class, int.class) != null;
      } catch (NoSuchMethodException | ClassNotFoundException e) {
        one = false;
      }
      check("regression-refuse-" + cls.substring(cls.lastIndexOf('.') + 1), one,
          "shared refuseArity missing in " + cls);
    }
  }

  /** Spec wiring serves the family instances (fails when the Spec drifts). */
  private static void regressionSharing() {
    for (String name : new String[] {"eqAddr#", "ltAddr#", "leAddr#", "gtAddr#", "geAddr#",
        "neAddr#", "traceEvent#", "traceBinaryEvent#", "traceMarker#", "waitRead#", "waitWrite#",
        "keepAlive#", "minDouble#", "maxDouble#", "minFloat#", "maxFloat#", "newMutVar#",
        "readMutVar#", "writeMutVar#", "casMutVar#", "reallyUnsafePtrEquality#",
        "atomicSwapMutVar#", "atomicModifyMutVar2#", "atomicModifyMutVar_#",
        "fetchNandWordAddr#", "fetchNandIntArray#", "noDuplicate#", "prefetchByteArray0#",
        "prefetchMutableByteArray3#", "prefetchAddr2#", "prefetchValue1#", "readWord8OffAddr#",
        "integerToStringBytes#", "foldByteArrayLinear#", "plusInt8#", "quotRemInt8#",
        "quotWord64#", "and64#", "uncheckedShiftL64#", "eqInt8#", "ltWord64#", "int8ToWord8#",
        "word8ToInt8#", "narrow8Int#", "negateInt8#", "par#", "spark#", "getSpark#",
        "numSparks#", "atomicCasWord8Addr#", "atomicCasWord16Addr#", "touch#", "unpackClosure#",
        "whereFrom#", "readWideCharOffAddr#", "writeWideCharOffAddr#", "writeWord8OffAddr#"}) {
      Primops.Spec spec = Primops.specOrNull(name);
      String shortName = name.replace("#", "").replace("+", "plus");
      check("regression-dispatch-" + shortName, spec != null && spec.emitter() == emitterOf(name),
          "Spec does not serve the family instance: " + name);
    }
  }

  /** One probe-shape case: expected entry-edge count, boxing scan, and budget. */
  private record ShapeCase(String tag, String owner, String call, String desc, Probe probe,
      int expected) {}

  /** Total invoke count in {@code method} (any owner, any call). */
  private static int countInvokeTotal(byte[] bytes, String method) {
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof InvokeInstruction) {
        n++;
      }
    }
    return n;
  }

  /** Emitted probes carry exactly one entry invoke and zero boxing/collection invokes. */
  private static void regressionNoAllocShapes() throws Throwable {
    List<ShapeCase> shapes = List.of(
        new ShapeCase("eqAddr", "ghcjvm/rts/Addr", "eqCarrier",
            "(Ljava/lang/Object;Ljava/lang/Object;)Z",
            emitObjObjLong("eqAddr#", emitterOf("eqAddr#")), 1),
        new ShapeCase("ltAddr", "ghcjvm/rts/Addr", "lt", "(Lghcjvm/rts/Addr;)Z",
            emitObjObjLong("ltAddr#", emitterOf("ltAddr#")), 1),
        new ShapeCase("neAddr", "ghcjvm/rts/Addr", "eqCarrier",
            "(Ljava/lang/Object;Ljava/lang/Object;)Z",
            emitObjObjLong("neAddr#", emitterOf("neAddr#")), 1),
        new ShapeCase("minDouble", "java/lang/Math", "min", "(DD)D",
            emitWord2("minDouble#", emitterOf("minDouble#")), 1),
        new ShapeCase("maxFloat", "java/lang/Math", "max", "(FF)F",
            emitWord2("maxFloat#", emitterOf("maxFloat#")), 1),
        new ShapeCase("newMutVar", "ghcjvm/rts/MutVar", "<init>", "(Ljava/lang/Object;)V",
            emitObjObj("newMutVar#", emitterOf("newMutVar#")), 1),
        new ShapeCase("readMutVar", "ghcjvm/rts/MutVar", "read", "()Ljava/lang/Object;",
            emitObjObj("readMutVar#", emitterOf("readMutVar#")), 1),
        new ShapeCase("writeMutVar", "ghcjvm/rts/MutVar", "write", "(Ljava/lang/Object;)V",
            emitObjObjVoid("writeMutVar#", emitterOf("writeMutVar#")), 1),
        new ShapeCase("casMutVar", "ghcjvm/rts/MutVar", "compareAndExchange",
            "(Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;",
            emitCasFlag("casMutVar#", emitterOf("casMutVar#")), 1),
        new ShapeCase("ptrEq", "ghcjvm/rts/Thunk", "derefLinkHolder",
            "(Ljava/lang/Object;)Ljava/lang/Object;",
            emitObjObjLong("reallyUnsafePtrEquality#",
                emitterOf("reallyUnsafePtrEquality#")),
            2),
        new ShapeCase("swapMutVar", "ghcjvm/rts/MutVar", "getAndSet",
            "(Ljava/lang/Object;)Ljava/lang/Object;",
            emitObjObjObj("atomicSwapMutVar#", emitterOf("atomicSwapMutVar#")), 1),
        new ShapeCase("modifyMutVar2", "ghcjvm/rts/MutVar", "modify2",
            "(Lghcjvm/rts/MutVar;Ljava/lang/Object;)[Ljava/lang/Object;",
            emitModifyLane("atomicModifyMutVar2#", emitterOf("atomicModifyMutVar2#"), true),
            1),
        new ShapeCase("noDuplicate", "", "", "",
            emitVoidVoid("noDuplicate#", emitterOf("noDuplicate#")), 0),
        new ShapeCase("prefetchByteArray", "", "", "",
            emitProbe("prefetchByteArray0#", emitterOf("prefetchByteArray0#"),
                new int[] {0, 1}, new int[0],
                MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
                    ConstantDescs.CD_long),
                MethodType.methodType(void.class, Object.class, long.class),
                CodeBuilder::return_),
            0),
        new ShapeCase("prefetchValue", "", "", "",
            emitObjVoid("prefetchValue0#", emitterOf("prefetchValue0#")), 0),
        new ShapeCase("readWord8", "ghcjvm/rts/Addr", "readInt8Off", "(J)B",
            emitObjLongLong("readWord8OffAddr#", emitterOf("readWord8OffAddr#")), 1),
        new ShapeCase("writeWord8", "ghcjvm/rts/Addr", "writeInt8Off", "(JB)V",
            emitObjLongLongVoid("writeWord8OffAddr#", emitterOf("writeWord8OffAddr#")), 1),
        new ShapeCase("readWideChar", "ghcjvm/rts/Addr", "readWideCharOff", "(J)J",
            emitObjLongLong("readWideCharOffAddr#", emitterOf("readWideCharOffAddr#")), 1),
        new ShapeCase("writeWideChar", "ghcjvm/rts/Addr", "writeWideCharOff", "(JJ)V",
            emitObjLongLongVoid("writeWideCharOffAddr#", emitterOf("writeWideCharOffAddr#")),
            1),
        new ShapeCase("casWord8", "ghcjvm/rts/SubwordAddrCasOps", "casWord8",
            "(Lghcjvm/rts/Addr;JJ)J",
            emitObjLongLongLong("atomicCasWord8Addr#", emitterOf("atomicCasWord8Addr#")), 1),
        new ShapeCase("casWord16", "ghcjvm/rts/SubwordAddrCasOps", "casWord16",
            "(Lghcjvm/rts/Addr;JJ)J",
            emitObjLongLongLong("atomicCasWord16Addr#", emitterOf("atomicCasWord16Addr#")),
            1),
        new ShapeCase("touch", "ghcjvm/rts/Thunk", "touch", "(Ljava/lang/Object;)V",
            emitObjVoid("touch#", emitterOf("touch#")), 1),
        new ShapeCase("showBytes", "ghcjvm/rts/BigNatOps", "integerToStringBytesBoxed",
            "(Ljava/lang/Object;)Lghcjvm/rts/ByteArray;",
            emitObjObj("integerToStringBytes#", emitterOf("integerToStringBytes#")), 1),
        new ShapeCase("foldLinear", "ghcjvm/rts/BigNatOps", "foldByteArrayLinear",
            "(Ljava/lang/Object;JJJJ)J",
            emitFold("foldByteArrayLinear#", emitterOf("foldByteArrayLinear#")), 1),
        new ShapeCase("plusInt8", "", "", "",
            emitWord2("plusInt8#", emitterOf("plusInt8#")), 0),
        new ShapeCase("quotWord64", "java/lang/Long", "divideUnsigned", "(JJ)J",
            emitWord2("quotWord64#", emitterOf("quotWord64#")), 1),
        new ShapeCase("traceEvent", "ghcjvm/rts/TraceSink", "traceEvent",
            "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)V",
            new Probe(emitFiberObjVoid("traceEvent#", emitterOf("traceEvent#")).bytes(), null),
            1),
        new ShapeCase("traceBinary", "ghcjvm/rts/TraceSink", "traceBinaryEvent",
            "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;J)V",
            new Probe(emitFiberObjLongVoid("traceBinaryEvent#",
                emitterOf("traceBinaryEvent#")).bytes(), null),
            1),
        new ShapeCase("sparkPar", "ghcjvm/rts/SparkPrimopOps", "par",
            "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)J",
            new Probe(emitFiberObjLong("par#", emitterOf("par#")).bytes(), null), 1),
        new ShapeCase("sparkGet", "ghcjvm/rts/SparkPrimopOps", "getSpark",
            "(Lghcjvm/rts/SparkPool;I)Lghcjvm/rts/SparkPool$Spark;",
            new Probe(emitGetSparkLane("getSpark#", emitterOf("getSpark#"), true).bytes(), null),
            1));
    for (ShapeCase s : shapes) {
      if (s.owner().isEmpty()) {
        check("regression-entry-" + s.tag(),
            countInvokeTotal(s.probe().bytes(), "op") == 0, "unexpected invoke in " + s.tag());
      } else {
        check("regression-entry-" + s.tag(),
            countInvokeDesc(s.probe().bytes(), "op", s.owner(), s.call(), s.desc())
                == s.expected(),
            s.owner() + "." + s.call() + s.desc() + " edge drift");
      }
      check("regression-no-boxing-" + s.tag(), countBoxing(s.probe().bytes(), "op") == 0,
          "boxing/collection invoke in " + s.tag());
      pinBudget(s.tag(), s.probe().bytes(), "op");
    }
  }

  // ---------------------------------------------------------- positive (+)

  private static void positiveEqAddr() throws Throwable {
    Probe hEq = emitObjObjLong("eqAddr#", emitterOf("eqAddr#"));
    Probe hNe = emitObjObjLong("neAddr#", emitterOf("neAddr#"));
    Probe hLt = emitObjObjLong("ltAddr#", emitterOf("ltAddr#"));
    Probe hLe = emitObjObjLong("leAddr#", emitterOf("leAddr#"));
    Probe hGt = emitObjObjLong("gtAddr#", emitterOf("gtAddr#"));
    Probe hGe = emitObjObjLong("geAddr#", emitterOf("geAddr#"));
    pinBudget("eqAddr-exec", hEq.bytes(), "op");
    Addr p5 = Addr.pure(5);
    Addr p5b = Addr.pure(5);
    Addr p7 = Addr.pure(7);
    Addr staticA = Addr.staticBytes(new byte[] {0x41});
    check("positive-eqaddr-eq", (long) hEq.handle().invoke((Object) p5, (Object) p5b) == 1L,
        "pure eq drift");
    check("positive-eqaddr-ne", (long) hNe.handle().invoke((Object) p5, (Object) p5b) == 0L,
        "pure ne drift");
    check("positive-eqaddr-neq",
        (long) hEq.handle().invoke((Object) p5, (Object) p7) == 0L
            && (long) hNe.handle().invoke((Object) p5, (Object) p7) == 1L,
        "pure neq drift");
    check("positive-eqaddr-cross",
        (long) hEq.handle().invoke((Object) p5, (Object) staticA) == 0L
            && (long) hNe.handle().invoke((Object) p5, (Object) staticA) == 1L,
        "cross-profile eq drift");
    check("positive-eqaddr-order",
        (long) hLt.handle().invoke((Object) p5, (Object) p7) == 1L
            && (long) hLe.handle().invoke((Object) p5, (Object) p5b) == 1L
            && (long) hGt.handle().invoke((Object) p7, (Object) p5) == 1L
            && (long) hGe.handle().invoke((Object) p5, (Object) p5b) == 1L,
        "pure order drift");
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr n0 = seg.addr(0);
      Addr n8 = seg.addr(8);
      check("positive-eqaddr-native",
          (long) hEq.handle().invoke((Object) n0, (Object) seg.addr(0)) == 1L
              && (long) hLt.handle().invoke((Object) n0, (Object) n8) == 1L
              && (long) hGt.handle().invoke((Object) n8, (Object) n0) == 1L,
          "native eq/order drift");
    }
  }

  private static Fiber fiber(int cap) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.capId = cap;
    return f;
  }

  private static Method sinkMethod(String name, Class<?>... params) {
    try {
      Method m = TraceSink.class.getDeclaredMethod(name, params);
      m.setAccessible(true);
      return m;
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("sink control missing: " + name, e);
    }
  }

  private static final Method SINK_SET_ENABLED = sinkMethod("setEnabled", boolean.class);
  private static final Method SINK_DRAIN = sinkMethod("drain");

  @SuppressWarnings("unchecked")
  private static List<TraceSink.Event> sinkDrain() {
    try {
      return (List<TraceSink.Event>) SINK_DRAIN.invoke(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static void sinkSetEnabled(boolean on) {
    try {
      SINK_SET_ENABLED.invoke(null, on);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static Addr lit(String text) {
    return Addr.staticBytes(text.getBytes(StandardCharsets.UTF_8));
  }

  private static void positiveEtcTrace() throws Throwable {
    FiberStub hEvent = emitFiberObjVoid("traceEvent#", emitterOf("traceEvent#"));
    FiberStub hMarker = emitFiberObjVoid("traceMarker#", emitterOf("traceMarker#"));
    FiberStub hBinary = emitFiberObjLongVoid("traceBinaryEvent#",
        emitterOf("traceBinaryEvent#"));
    pinBudget("traceEvent", hEvent.bytes(), "op");
    pinBudget("traceMarker", hMarker.bytes(), "op");
    pinBudget("traceBinaryEvent", hBinary.bytes(), "op");
    check("positive-etctrace-event-entry",
        countInvokeDesc(hEvent.bytes(), "op", "ghcjvm/rts/TraceSink", "traceEvent",
            "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)V") == 1,
        "traceEvent entry drift");
    check("positive-etctrace-binary-entry",
        countInvokeDesc(hBinary.bytes(), "op", "ghcjvm/rts/TraceSink", "traceBinaryEvent",
            "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;J)V") == 1,
        "traceBinaryEvent entry drift");
    check("positive-etctrace-no-boxing",
        countBoxing(hEvent.bytes(), "op") == 0
            && countBoxing(hMarker.bytes(), "op") == 0
            && countBoxing(hBinary.bytes(), "op") == 0,
        "boxing invoke in trace stubs");
    sinkSetEnabled(false);
    sinkDrain();
    sinkSetEnabled(true);
    try {
      hEvent.bound().invoke(fiber(7), (Object) lit("hello-trace"));
      hMarker.bound().invoke(fiber(7), (Object) lit("mark-trace"));
      List<TraceSink.Event> got = sinkDrain();
      check("positive-etctrace-drains-2", got.size() == 2, "drained " + got.size());
      if (got.size() == 2) {
        check("positive-etctrace-kinds",
            got.get(0).kind() == TraceSink.Kind.EVENT
                && got.get(1).kind() == TraceSink.Kind.MARKER,
            "kinds drift: " + got);
        check("positive-etctrace-bytes",
            Arrays.equals(got.get(0).bytes(),
                "hello-trace".getBytes(StandardCharsets.UTF_8))
                && Arrays.equals(got.get(1).bytes(),
                    "mark-trace".getBytes(StandardCharsets.UTF_8)),
            "bytes drift");
        check("positive-etctrace-caps", got.get(0).cap() == 7 && got.get(1).cap() == 7,
            "caps drift: " + got);
      }
      try (NativeSegment seg = new NativeSegment(16)) {
        Addr base = seg.addr(0);
        byte[] hello = {'h', 'e', 'l', 'l', 'o', 0};
        for (int i = 0; i < hello.length; i++) {
          base.writeInt8Off(i, hello[i]);
        }
        hBinary.bound().invoke(fiber(1), (Object) base, 5L);
        List<TraceSink.Event> bin = sinkDrain();
        check("positive-etctrace-binary",
            bin.size() == 1 && bin.get(0).kind() == TraceSink.Kind.BINARY
                && Arrays.equals(bin.get(0).bytes(),
                    new byte[] {'h', 'e', 'l', 'l', 'o'}),
            "binary drift: " + bin);
      }
    } finally {
      sinkSetEnabled(false);
      sinkDrain();
    }
  }

  private static void positiveMinMax() throws Throwable {
    Probe hMinD = emitWord2("minDouble#", emitterOf("minDouble#"));
    Probe hMaxD = emitWord2("maxDouble#", emitterOf("maxDouble#"));
    Probe hMinF = emitWord2("minFloat#", emitterOf("minFloat#"));
    Probe hMaxF = emitWord2("maxFloat#", emitterOf("maxFloat#"));
    pinBudget("minDouble", hMinD.bytes(), "op");
    pinBudget("maxDouble", hMaxD.bytes(), "op");
    pinBudget("minFloat", hMinF.bytes(), "op");
    pinBudget("maxFloat", hMaxF.bytes(), "op");
    double[] doubles = {0.0, 1.0, -1.0, 3.25, 1e300, 5e-324, -0.0};
    boolean minOk = true;
    boolean maxOk = true;
    for (double a : doubles) {
      for (double b : new double[] {1.0, -2.5, 0.0}) {
        long gotMin =
            (long) hMinD.handle().invoke(Double.doubleToRawLongBits(a),
                Double.doubleToRawLongBits(b));
        double wantMin = Math.min(a, b);
        minOk &= Double.doubleToRawLongBits(wantMin) == gotMin
            || (Double.isNaN(wantMin) && Double.isNaN(Double.longBitsToDouble(gotMin)));
        long gotMax =
            (long) hMaxD.handle().invoke(Double.doubleToRawLongBits(a),
                Double.doubleToRawLongBits(b));
        double wantMax = Math.max(a, b);
        maxOk &= Double.doubleToRawLongBits(wantMax) == gotMax
            || (Double.isNaN(wantMax) && Double.isNaN(Double.longBitsToDouble(gotMax)));
      }
    }
    check("positive-minmax-double-min", minOk, "minDouble# oracle drift");
    check("positive-minmax-double-max", maxOk, "maxDouble# oracle drift");
    check("positive-minmax-double-nan",
        Double.isNaN(Double.longBitsToDouble((long) hMinD.handle().invoke(
                Double.doubleToRawLongBits(Double.NaN), Double.doubleToRawLongBits(1.0))))
            && Double.isNaN(Double.longBitsToDouble((long) hMaxD.handle().invoke(
                Double.doubleToRawLongBits(Double.NaN), Double.doubleToRawLongBits(1.0)))),
        "NaN min/max drift");
    check("positive-minmax-double-zeros",
        (long) hMinD.handle().invoke(Double.doubleToRawLongBits(0.0),
                Double.doubleToRawLongBits(-0.0))
            == Double.doubleToRawLongBits(-0.0)
            && (long) hMaxD.handle().invoke(Double.doubleToRawLongBits(0.0),
                    Double.doubleToRawLongBits(-0.0))
                == Double.doubleToRawLongBits(0.0),
        "signed-zero min/max drift");
    float[] floats = {0.0f, 1.0f, -2.5f, 3.25f};
    boolean fMinOk = true;
    boolean fMaxOk = true;
    for (float a : floats) {
      for (float b : new float[] {1.0f, 0.5f}) {
        long gotMin = (long) hMinF.handle().invoke(
            Integer.toUnsignedLong(Float.floatToRawIntBits(a)),
            Integer.toUnsignedLong(Float.floatToRawIntBits(b)));
        float wantMin = Math.min(a, b);
        fMinOk &= (int) gotMin == Float.floatToRawIntBits(wantMin);
        long gotMax = (long) hMaxF.handle().invoke(
            Integer.toUnsignedLong(Float.floatToRawIntBits(a)),
            Integer.toUnsignedLong(Float.floatToRawIntBits(b)));
        float wantMax = Math.max(a, b);
        fMaxOk &= (int) gotMax == Float.floatToRawIntBits(wantMax);
      }
    }
    check("positive-minmax-float-min", fMinOk, "minFloat# oracle drift");
    check("positive-minmax-float-max", fMaxOk, "maxFloat# oracle drift");
  }

  private static void positiveMutVar() throws Throwable {
    Probe hNew = emitObjObj("newMutVar#", emitterOf("newMutVar#"));
    Probe hRead = emitObjObj("readMutVar#", emitterOf("readMutVar#"));
    Probe hWrite = emitObjObjVoid("writeMutVar#", emitterOf("writeMutVar#"));
    Probe hCasFlag = emitCasFlag("casMutVar#", emitterOf("casMutVar#"));
    Probe hCasValue = emitCasValue("casMutVar#", emitterOf("casMutVar#"));
    Probe hPtrEq = emitObjObjLong("reallyUnsafePtrEquality#",
        emitterOf("reallyUnsafePtrEquality#"));
    Probe hSwap = emitObjObjObj("atomicSwapMutVar#", emitterOf("atomicSwapMutVar#"));
    Probe hMod2Old = emitModifyLane("atomicModifyMutVar2#", emitterOf("atomicModifyMutVar2#"),
        true);
    Probe hMod2New = emitModifyLane("atomicModifyMutVar2#", emitterOf("atomicModifyMutVar2#"),
        false);
    Probe hModOld = emitModifyLane("atomicModifyMutVar_#", emitterOf("atomicModifyMutVar_#"),
        true);
    Probe hModNew = emitModifyLane("atomicModifyMutVar_#", emitterOf("atomicModifyMutVar_#"),
        false);
    pinBudget("newMutVar", hNew.bytes(), "op");
    pinBudget("readMutVar", hRead.bytes(), "op");
    pinBudget("writeMutVar", hWrite.bytes(), "op");
    pinBudget("casMutVar", hCasFlag.bytes(), "op");
    pinBudget("ptrEq", hPtrEq.bytes(), "op");
    pinBudget("swapMutVar", hSwap.bytes(), "op");
    pinBudget("modifyMutVar2", hMod2Old.bytes(), "op");
    pinBudget("modifyMutVar", hModOld.bytes(), "op");
    Object cell = new Object();
    Object update = new Object();
    MutVar mv = (MutVar) hNew.handle().invoke(cell);
    check("positive-mutvar-new-read",
        hRead.handle().invoke((Object) mv) == cell, "new/read drift");
    Object other = new Object();
    hWrite.handle().invoke((Object) mv, other);
    check("positive-mutvar-write", hRead.handle().invoke((Object) mv) == other,
        "write drift");
    check("positive-mutvar-cas-hit",
        (long) hCasFlag.handle().invoke((Object) mv, other, update) == 0L
            && hCasValue.handle().invoke((Object) mv, other, cell)
                == update,
        "cas hit drift");
    check("positive-mutvar-cas-miss",
        (long) hCasFlag.handle().invoke((Object) mv, other, cell) == 1L
            && hCasValue.handle().invoke((Object) mv, cell, other)
                == update,
        "cas miss drift");
    check("positive-mutvar-ptreq",
        (long) hPtrEq.handle().invoke(cell, cell) == 1L
            && (long) hPtrEq.handle().invoke(cell, other) == 0L,
        "ptrEq drift");
    check("positive-mutvar-swap",
        hSwap.handle().invoke((Object) mv, cell) == update
            && hRead.handle().invoke((Object) mv) == cell,
        "swap drift");
    Object fn = new Object();
    check("positive-mutvar-modify2",
        hMod2Old.handle().invoke((Object) mv, fn) == cell
            && hMod2New.handle().invoke((Object) mv, fn) != null,
        "modify2 drift");
    check("positive-mutvar-modify",
        hModOld.handle().invoke((Object) mv, fn) != null
            && hModNew.handle().invoke((Object) mv, fn) != null,
        "modify drift");
  }

  private static void positiveNoopTouchPrefetch() throws Throwable {
    Probe hNoDup = emitVoidVoid("noDuplicate#", emitterOf("noDuplicate#"));
    Probe hTouch = emitObjVoid("touch#", emitterOf("touch#"));
    Probe hPrefetchBA = emitProbe("prefetchByteArray0#", emitterOf("prefetchByteArray0#"),
        new int[] {0, 1}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class), CodeBuilder::return_);
    Probe hPrefetchVal = emitObjVoid("prefetchValue0#", emitterOf("prefetchValue0#"));
    pinBudget("noDuplicate-exec", hNoDup.bytes(), "op");
    pinBudget("touch-exec", hTouch.bytes(), "op");
    check("positive-noop-touch-prefetch-entries",
        countInvokeTotal(hNoDup.bytes(), "op") == 0
            && countInvokeTotal(hTouch.bytes(), "op") == 1
            && countInvokeTotal(hPrefetchBA.bytes(), "op") == 0
            && countInvokeTotal(hPrefetchVal.bytes(), "op") == 0,
        "erasure/touch shape drift");
    Object live = new Object();
    hNoDup.handle().invoke();
    hTouch.handle().invoke(live);
    hPrefetchBA.handle().invoke(live, 0xFFFF_FFFFL);
    hPrefetchVal.handle().invoke(live);
    for (String name : new String[] {"prefetchByteArray1#", "prefetchByteArray2#",
        "prefetchByteArray3#", "prefetchMutableByteArray0#", "prefetchMutableByteArray1#",
        "prefetchMutableByteArray2#", "prefetchMutableByteArray3#", "prefetchAddr0#",
        "prefetchAddr1#", "prefetchAddr2#", "prefetchAddr3#", "prefetchValue1#",
        "prefetchValue2#", "prefetchValue3#"}) {
      check("positive-noop-prefetch-present-" + name.replace("#", ""),
          emitterOf(name) != null, "missing erasure lane: " + name);
    }
  }

  private static void positiveReadWriteAddr() throws Throwable {
    Probe hRead8 = emitObjLongLong("readWord8OffAddr#", emitterOf("readWord8OffAddr#"));
    Probe hWrite8 = emitObjLongLongVoid("writeWord8OffAddr#", emitterOf("writeWord8OffAddr#"));
    Probe hReadW = emitObjLongLong("readWideCharOffAddr#", emitterOf("readWideCharOffAddr#"));
    Probe hWriteW = emitObjLongLongVoid("writeWideCharOffAddr#",
        emitterOf("writeWideCharOffAddr#"));
    Probe hCas8 = emitObjLongLongLong("atomicCasWord8Addr#", emitterOf("atomicCasWord8Addr#"));
    Probe hCas16 = emitObjLongLongLong("atomicCasWord16Addr#",
        emitterOf("atomicCasWord16Addr#"));
    pinBudget("readWord8-exec", hRead8.bytes(), "op");
    pinBudget("writeWord8-exec", hWrite8.bytes(), "op");
    pinBudget("readWideChar-exec", hReadW.bytes(), "op");
    pinBudget("writeWideChar-exec", hWriteW.bytes(), "op");
    pinBudget("casWord8-exec", hCas8.bytes(), "op");
    pinBudget("casWord16-exec", hCas16.bytes(), "op");
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr base = seg.addr(0);
      hWrite8.handle().invoke((Object) base, 0L, 0xABL);
      hWrite8.handle().invoke((Object) base, 1L, 0x1FFL);
      check("positive-readwrite-word8",
          (long) hRead8.handle().invoke((Object) base, 0L) == 0xABL
              && (long) hRead8.handle().invoke((Object) base, 1L) == 0xFFL,
          "word8 round-trip drift");
      hWriteW.handle().invoke((Object) base, 2L, 0x1234_5678L);
      hWriteW.handle().invoke((Object) base, 3L, 0x1_2345_6789L);
      check("positive-readwrite-widechar",
          (long) hReadW.handle().invoke((Object) base, 2L) == 0x1234_5678L
              && (long) hReadW.handle().invoke((Object) base, 3L) == 0x2345_6789L,
          "widechar round-trip drift");
      check("positive-readwrite-cas8",
          (long) hCas8.handle().invoke((Object) base, 0xABL, 0x42L) == 0xABL
              && (long) hRead8.handle().invoke((Object) base, 0L) == 0x42L
              && (long) hCas8.handle().invoke((Object) base, 0xABL, 0x43L) == 0x42L,
          "casWord8 drift");
      hWrite8.handle().invoke((Object) base, 4L, 0x11L);
      hWrite8.handle().invoke((Object) base, 5L, 0x22L);
      Addr w16 = seg.addr(4);
      check("positive-readwrite-cas16",
          (long) hCas16.handle().invoke((Object) w16, 0x2211L, 0x3344L) == 0x2211L
              && (long) hCas16.handle().invoke((Object) w16, 0x2211L, 0x5566L) == 0x3344L,
          "casWord16 drift");
    }
  }

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT});

  private static Object conInteger(long v) {
    return new Con.W1(INFO_IS, v);
  }

  private static void positiveShowBytes() throws Throwable {
    Probe hShow = emitObjObj("integerToStringBytes#", emitterOf("integerToStringBytes#"));
    Probe hFold = emitFold("foldByteArrayLinear#", emitterOf("foldByteArrayLinear#"));
    pinBudget("showBytes-exec", hShow.bytes(), "op");
    pinBudget("foldLinear-exec", hFold.bytes(), "op");
    ByteArray rendered = (ByteArray) hShow.handle().invoke(conInteger(12345L));
    byte[] digits = new byte[rendered.length()];
    for (int i = 0; i < digits.length; i++) {
      digits[i] = rendered.readInt8(i);
    }
    check("positive-showbytes-render",
        Arrays.equals(digits, new byte[] {'1', '2', '3', '4', '5'}), "show bytes drift");
    ByteArray negative = (ByteArray) hShow.handle().invoke(conInteger(-7L));
    byte[] negDigits = new byte[negative.length()];
    for (int i = 0; i < negDigits.length; i++) {
      negDigits[i] = negative.readInt8(i);
    }
    check("positive-showbytes-negative",
        Arrays.equals(negDigits, new byte[] {'-', '7'}), "negative show drift");
    ByteArray empty = (ByteArray) hShow.handle().invoke(new Object());
    check("positive-showbytes-invalid-empty", empty.length() == 0,
        "invalid input did not render empty");
    long folded = (long) hFold.handle().invoke((Object) rendered, 0L, 10L, 1L, -48L);
    check("positive-showbytes-fold", folded == 12345L, "affine fold drift: " + folded);
    long foldedEmpty = (long) hFold.handle().invoke((Object) empty, 7L, 10L, 1L, -48L);
    check("positive-showbytes-fold-empty", foldedEmpty == 7L, "empty fold drift");
  }

  private static void positiveSized() throws Throwable {
    Probe hPlus8 = emitWord2("plusInt8#", emitterOf("plusInt8#"));
    Probe hQuotRem8 = emitWordPair("quotRemInt8#", emitterOf("quotRemInt8#"));
    Probe hQuotW64 = emitWord2("quotWord64#", emitterOf("quotWord64#"));
    Probe hAnd64 = emitWord2("and64#", emitterOf("and64#"));
    Probe hNot64 = emitWord1("not64#", emitterOf("not64#"));
    Probe hShift = emitWord2("uncheckedShiftL64#", emitterOf("uncheckedShiftL64#"));
    Probe hEq8 = emitWord2("eqInt8#", emitterOf("eqInt8#"));
    Probe hLtW64 = emitWord2("ltWord64#", emitterOf("ltWord64#"));
    Probe hI8ToW8 = emitWord1("int8ToWord8#", emitterOf("int8ToWord8#"));
    Probe hW8ToI8 = emitWord1("word8ToInt8#", emitterOf("word8ToInt8#"));
    Probe hNarrow8 = emitWord1("narrow8Int#", emitterOf("narrow8Int#"));
    Probe hNeg8 = emitWord1("negateInt8#", emitterOf("negateInt8#"));
    pinBudget("plusInt8-exec", hPlus8.bytes(), "op");
    pinBudget("quotRemInt8-exec", hQuotRem8.bytes(), "op");
    pinBudget("quotWord64-exec", hQuotW64.bytes(), "op");
    pinBudget("and64-exec", hAnd64.bytes(), "op");
    pinBudget("not64-exec", hNot64.bytes(), "op");
    pinBudget("shiftL64-exec", hShift.bytes(), "op");
    check("positive-sized-plus-wrap",
        (long) hPlus8.handle().invoke(200L, 100L) == 44L
            && (long) hPlus8.handle().invoke(-100L, -28L) == -128L,
        "plusInt8# wrap drift");
    long[] qr = (long[]) hQuotRem8.handle().invoke(100L, 7L);
    long[] qrNeg = (long[]) hQuotRem8.handle().invoke(-100L, 7L);
    long[] qrMin = (long[]) hQuotRem8.handle().invoke(-128L, -1L);
    check("positive-sized-quotrem",
        qr.length == 2 && qr[0] == 14L && qr[1] == 2L && qrNeg[0] == -14L && qrNeg[1] == -2L
            && qrMin[0] == -128L && qrMin[1] == 0L,
        "quotRemInt8# drift");
    check("positive-sized-quotword64",
        (long) hQuotW64.handle().invoke(-1L, 10L) == Long.divideUnsigned(-1L, 10L),
        "quotWord64# drift");
    check("positive-sized-bitops",
        (long) hAnd64.handle().invoke(0xF0L, 0x3CL) == 0x30L
            && (long) hNot64.handle().invoke(0L) == -1L,
        "and/not64 drift");
    check("positive-sized-shift",
        (long) hShift.handle().invoke(1L, 65L) == 2L
            && (long) hShift.handle().invoke(1L, 63L) == Long.MIN_VALUE,
        "shiftL64 drift");
    check("positive-sized-compare",
        (long) hEq8.handle().invoke(5L, 5L) == 1L
            && (long) hEq8.handle().invoke(5L, 6L) == 0L
            && (long) hLtW64.handle().invoke(-1L, 1L) == 0L
            && (long) hLtW64.handle().invoke(1L, -1L) == 1L,
        "sized compare drift");
    check("positive-sized-convert",
        (long) hI8ToW8.handle().invoke(-1L) == 255L
            && (long) hW8ToI8.handle().invoke(255L) == -1L
            && (long) hNarrow8.handle().invoke(0x1FFL) == -1L
            && (long) hNeg8.handle().invoke(-128L) == -128L,
        "sized convert drift");
  }

  /** Never-entered body for sparked thunks (the {@code SparkEmitCheck} precedent). */
  private static final class NeverEnter extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during primmisc-b3");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Thunk liveThunk(String name) {
    return new Thunk(Info.thunk(new NeverEnter(), 0, name));
  }

  private static void positiveSpark() throws Throwable {
    FiberStub hPar = emitFiberObjLong("par#", emitterOf("par#"));
    FiberStub hSpark = emitFiberObjObj("spark#", emitterOf("spark#"));
    FiberStub hNum = emitFiberLong("numSparks#", emitterOf("numSparks#"));
    FiberStub hGetFlag = emitGetSparkLane("getSpark#", emitterOf("getSpark#"), true);
    FiberStub hGetPayload = emitGetSparkLane("getSpark#", emitterOf("getSpark#"), false);
    pinBudget("par", hPar.bytes(), "op");
    pinBudget("spark", hSpark.bytes(), "op");
    pinBudget("numSparks", hNum.bytes(), "op");
    pinBudget("getSpark", hGetFlag.bytes(), "op");
    check("positive-spark-no-boxing",
        countBoxing(hPar.bytes(), "op") == 0 && countBoxing(hSpark.bytes(), "op") == 0
            && countBoxing(hNum.bytes(), "op") == 0
            && countBoxing(hGetFlag.bytes(), "op") == 0
            && countBoxing(hGetPayload.bytes(), "op") == 0,
        "boxing invoke in spark stubs");
    Thunk thunk = liveThunk("primmisc-par");
    Scheduler one = new Scheduler(1);
    try {
      Fiber fiber = fiber(0);
      fiber.scheduler = one;
      fiber.asyncHarness = one.caps.get(0).async;
      check("positive-spark-par",
          (long) hPar.bound().invoke((Object) fiber, thunk) == 1L
              && one.sparks.pending(0) == 1,
          "par drift");
      check("positive-spark-spark",
          hSpark.bound().invoke((Object) fiber, thunk) == thunk
              && one.sparks.pending(0) == 2,
          "spark drift");
      check("positive-spark-numsparks",
          (long) hNum.bound().invoke((Object) fiber) == 2L, "numSparks drift");
      long gotFlag = (long) hGetFlag.bound().invoke((Object) fiber);
      Object gotPayload = hGetPayload.bound().invoke((Object) fiber);
      check("positive-spark-get-live",
          gotFlag == 1L && gotPayload == thunk && !(gotPayload instanceof SparkPool.Spark),
          "getSpark live drift");
      check("positive-spark-drained",
          (long) hNum.bound().invoke((Object) fiber) == 0L, "numSparks drain drift");
    } finally {
      one.shutdown();
    }
    Scheduler empty = new Scheduler(1);
    try {
      Fiber fiber = fiber(0);
      fiber.scheduler = empty;
      fiber.asyncHarness = empty.caps.get(0).async;
      check("positive-spark-get-empty-flag",
          (long) hGetFlag.bound().invoke((Object) fiber) == 0L, "empty flag drift");
      Object payload = hGetPayload.bound().invoke((Object) fiber);
      check("positive-spark-get-empty-payload",
          payload instanceof Con con && con.tag() == 1, "empty payload drift");
    } finally {
      empty.shutdown();
    }
  }

  /** Codegen-owned lanes keep their registered Spec wiring plus handler identity. */
  private static void positiveHandlerWiring() {
    for (String name : new String[] {"waitRead#", "waitWrite#", "keepAlive#",
        "fetchNandWordAddr#", "fetchNandIntArray#", "unpackClosure#", "whereFrom#"}) {
      check("positive-wiring-" + name.replace("#", ""),
          Primops.specOrNull(name) != null, "handler-owned primop unregistered: " + name);
    }
    check("positive-wiring-nand-handlers",
        new NandFamily().handlers().size() == 2
            && new NandFamily().emitters().size() == 2,
        "nand handler/emitter census drift");
  }

  // ---------------------------------------------------------- negative (-)

  private static void expectArity(String tag, Primops.Emitter emitter, int args, int results) {
    try {
      emitter.emit(null, new int[args], new int[results]);
      check(tag, false, "no refusal for (" + args + "," + results + ")");
    } catch (IllegalArgumentException e) {
      check(tag, e.getMessage() != null && e.getMessage().contains("physical slot arity"),
          "wrong message: " + e.getMessage());
    } catch (Throwable t) {
      check(tag, false, "wrong refusal: " + t);
    }
  }

  private static void negativeRefusals() throws Throwable {
    expectArity("negative-arity-eqaddr", emitterOf("eqAddr#"), 1, 1);
    expectArity("negative-arity-ltaddr", emitterOf("ltAddr#"), 2, 2);
    expectArity("negative-arity-traceevent", emitterOf("traceEvent#"), 0, 0);
    expectArity("negative-arity-tracebinary", emitterOf("traceBinaryEvent#"), 1, 0);
    expectArity("negative-arity-minmax", emitterOf("minDouble#"), 1, 1);
    expectArity("negative-arity-newmutvar", emitterOf("newMutVar#"), 0, 1);
    expectArity("negative-arity-writemutvar", emitterOf("writeMutVar#"), 2, 1);
    expectArity("negative-arity-casmutvar", emitterOf("casMutVar#"), 2, 2);
    expectArity("negative-arity-ptreq", emitterOf("reallyUnsafePtrEquality#"), 3, 1);
    expectArity("negative-arity-swapmutvar", emitterOf("atomicSwapMutVar#"), 1, 1);
    expectArity("negative-arity-modify2", emitterOf("atomicModifyMutVar2#"), 1, 2);
    expectArity("negative-arity-nodup", emitterOf("noDuplicate#"), 1, 0);
    expectArity("negative-arity-prefetch", emitterOf("prefetchByteArray0#"), 1, 0);
    expectArity("negative-arity-prefetchvalue", emitterOf("prefetchValue0#"), 0, 1);
    expectArity("negative-arity-readword8", emitterOf("readWord8OffAddr#"), 1, 1);
    expectArity("negative-arity-showbytes", emitterOf("integerToStringBytes#"), 0, 1);
    expectArity("negative-arity-fold", emitterOf("foldByteArrayLinear#"), 4, 1);
    expectArity("negative-arity-plus8", emitterOf("plusInt8#"), 1, 1);
    expectArity("negative-arity-quotrem8", emitterOf("quotRemInt8#"), 1, 2);
    expectArity("negative-arity-quotword64", emitterOf("quotWord64#"), 3, 1);
    expectArity("negative-arity-shift64", emitterOf("uncheckedShiftL64#"), 1, 1);
    expectArity("negative-arity-eq8", emitterOf("eqInt8#"), 2, 0);
    expectArity("negative-arity-narrow8", emitterOf("narrow8Int#"), 2, 1);
    expectArity("negative-arity-par", emitterOf("par#"), 0, 1);
    expectArity("negative-arity-getspark", emitterOf("getSpark#"), 1, 2);
    expectArity("negative-arity-numsparks", emitterOf("numSparks#"), 0, 0);
    expectArity("negative-arity-casword8", emitterOf("atomicCasWord8Addr#"), 2, 1);
    expectArity("negative-arity-touch", emitterOf("touch#"), 0, 0);
    expectArity("negative-arity-widechar", emitterOf("readWideCharOffAddr#"), 3, 1);
    expectArity("negative-arity-writewidechar", emitterOf("writeWideCharOffAddr#"), 2, 0);
    expectArity("negative-arity-writeword8", emitterOf("writeWord8OffAddr#"), 4, 0);
    // Handler-owned emitters refuse with their exact codegen-owned message.
    for (String[] row : new String[][] {
        {"waitRead#", "blocking wait primop must be emitted by Codegen"},
        {"waitWrite#", "blocking wait primop must be emitted by Codegen"},
        {"keepAlive#", "keepAlive# must be emitted by Codegen"},
        {"fetchNandWordAddr#", "fetchNandWordAddr# must be emitted by Codegen"},
        {"fetchNandIntArray#", "fetchNandIntArray# must be emitted by Codegen"},
        {"unpackClosure#",
            "unpackclosure unpackClosure# must be emitted by Codegen"},
        {"whereFrom#", "wherefrom whereFrom# must be emitted by Codegen"}}) {
      try {
        emitterOf(row[0]).emit(null, new int[0], new int[0]);
        check("negative-owned-" + row[0].replace("#", ""), false, "refusing emitter computed");
      } catch (IllegalStateException e) {
        check("negative-owned-" + row[0].replace("#", ""), row[1].equals(e.getMessage()),
            "wrong message: " + e.getMessage());
      } catch (Throwable t) {
        check("negative-owned-" + row[0].replace("#", ""), false, "wrong refusal: " + t);
      }
    }
    // Zero divisors raise the exact ArithmeticException from the JVM divide.
    Probe hQuot8 = emitWord2("quotInt8#", emitterOf("quotInt8#"));
    try {
      hQuot8.handle().invoke(10L, 0L);
      check("negative-sized-zerodiv", false, "zero divisor computed");
    } catch (ArithmeticException e) {
      check("negative-sized-zerodiv", "/ by zero".equals(e.getMessage()),
          "wrong message: " + e.getMessage());
    }
    Probe hRemW64 = emitWord2("remWord64#", emitterOf("remWord64#"));
    try {
      hRemW64.handle().invoke(10L, 0L);
      check("negative-sized-zerodiv-word64", false, "zero divisor computed");
    } catch (ArithmeticException e) {
      check("negative-sized-zerodiv-word64", "/ by zero".equals(e.getMessage()),
          "wrong message: " + e.getMessage());
    }
    check("negative-phantom", Primops.specOrNull("bogusPrimmiscPrimop#") == null,
        "phantom primop resolves");
  }
}
