// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * B3 (perf-codegen-intword-b3): JVM compiler-emission overhead slice over the
 * bytearray, pointer, float, double, nativemath, and wide-word lanes.
 *
 * <p>Three emission cleanups, all 100% general-purpose (keyed only on lane
 * shapes and slot identity; zero benchmark, symbol, module, or constant
 * recognition; zero new flags):
 *
 * <ul>
 *   <li>Hoisted descriptor/method-type tables: the one inline {@code
 *   MethodTypeDesc.of} on the {@code quotRemWord2#} hot path is the shared
 *   {@link EmitterSupport#JJ_J}/{@link EmitterSupport#JJ_I} static; the
 *   atomic cas/fetch rows and the pointer read/write rows are {@code static
 *   final} {@code String[][]} tables lowered by shared shapes; every family
 *   registry ({@code handlers}, {@code codegenOwned}, {@code
 *   controlEffects}, {@code emitters}) is a static instance.
 *   <li>No per-emit boxed/collection allocation: emitters carry only slot
 *   loads and the single entry call (no {@code valueOf}, no {@code
 *   Map/Set/List.of}, no fresh descriptor per emission); the emitted probes
 *   carry exactly one RTS entry invoke and zero boxing/collection invokes.
 *   <li>Outlined cold refusals: every family shares one cold {@code
 *   refuseArity} builder (message concat plus exception construction live
 *   off the hot path; the guard keeps only the length tests plus the
 *   throw), and the two {@code quotRemWord2#} divide refusals are cold
 *   blocks after {@code done}; every touched probe stays under C2 {@code
 *   FreqInlineSize} (325 B).
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the static registries are call-stable, the descriptors
 *   equal fresh constructions, the row tables are static, the twin/group
 *   sharing identities hold, every touched emitter keeps its exact entry
 *   descriptor in the emitted bytes with zero boxing invokes, every probe
 *   passes {@link Loader#check} plus HotSpot define-time verification, and
 *   every emitted method stays under 325 B except the intentionally
 *   unrolled 64-step {@code quotRemWord2#} loop (pre-slice shape; its two
 *   divide refusals are outlined cold blocks pinned exactly once each).
 *   <li>Positive ({@code +}): every touched emitter executes against
 *   independent oracles (bytearray round-trips through {@code ByteArrayOps},
 *   atomic read/write/cas/fetch grids, addrcopy bytes through a native
 *   segment, contents identity, Java double/float arithmetic,
 *   hand-computed FP-decode tuples, {@link BigInteger} 128-by-64 divide
 *   references); the nativemath lanes pin the exact entry edge
 *   (owner/name/descriptor) since live libm execution stays owned by
 *   RTS-side tests (the pure profile refuses by design).
 *   <li>Negative ({@code -}): short/long slot arrays refuse with the exact
 *   new arity message, zero-divisor and high-word overflow raise the exact
 *   {@code ArithmeticException} messages, out-of-bounds copies refuse, and
 *   phantom primops resolve to {@code null}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, size budgets), not wall-clock ratios. No workload,
 * module, or benchmark recognition participates.
 */
public final class PerfCodegenIntwordB3Check {
  private PerfCodegenIntwordB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok intword-b3-" : "FAIL intword-b3-") + name + (ok ? "" : ": " + detail));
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
      positiveByteArray();
    } catch (Throwable t) {
      check("positive-bytearray runs", false, String.valueOf(t));
    }
    try {
      positiveAtomicAddrCopyContents();
    } catch (Throwable t) {
      check("positive-atomic-addrcopy runs", false, String.valueOf(t));
    }
    try {
      positiveDoubleFloat();
    } catch (Throwable t) {
      check("positive-doublefloat runs", false, String.valueOf(t));
    }
    try {
      positiveNativeMathQuotRem();
    } catch (Throwable t) {
      check("positive-nativemath-quotrem runs", false, String.valueOf(t));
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
    System.out.println("perf-codegen-intword-b3-cases " + cases);
  }

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  /** Emits {@code emitter} as {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, Consumer<CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.IntwordB3Probe" + (probeCounter++);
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

  /** One word-lane operand, two word-lane results packed as {@code long[2]}. */
  private static Probe emitWordPair1(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {2, 4},
        MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"), ConstantDescs.CD_long),
        MethodType.methodType(long[].class, long.class),
        cb -> {
          cb.bipush(2);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup();
          cb.iconst_0();
          cb.lload(2);
          cb.lastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(4);
          cb.lastore();
          cb.areturn();
        });
  }

  /** One word-lane operand, four word-lane results packed as {@code long[4]}. */
  private static Probe emitWordQuad(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {2, 4, 6, 8},
        MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"), ConstantDescs.CD_long),
        MethodType.methodType(long[].class, long.class),
        cb -> {
          cb.bipush(4);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          for (int i = 0; i < 4; i++) {
            cb.dup();
            EmitterSupport.pushInt(cb, i);
            cb.lload(2 + 2 * i);
            cb.lastore();
          }
          cb.areturn();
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
    System.out.println("intword-b3-bytecode " + tag + "." + method + "=" + size + "B");
    check("budget-" + tag + "-under-325", size < HotMethodOutliner.FREQ_INLINE_SIZE,
        size + "B >= 325");
  }

  private static Primops.Emitter emitterOf(String name) {
    for (PrimopFamilySpi fam : List.of(new ByteArrayFamily(), new ByteArrayAddrCopyFamily(),
        new ByteArrayAtomicFamily(), new ByteArrayContentsFamily(), new ByteArrayPointerFamily(),
        new DoubleFamily(), new FloatFamily(), new NativeMathFamily(), new WordQuotRem2Family())) {
      Primops.Emitter e = fam.emitters().get(name);
      if (e != null) {
        return e;
      }
    }
    throw new AssertionError("missing family emitter: " + name);
  }

  // ---------------------------------------------------------- regression

  private static final List<PrimopFamilySpi> ALL_FAMS = List.of(new ByteArrayFamily(),
      new ByteArrayAddrCopyFamily(), new ByteArrayAtomicFamily(), new ByteArrayContentsFamily(),
      new ByteArrayPointerFamily(), new DoubleFamily(), new FloatFamily(), new NativeMathFamily(),
      new WordQuotRem2Family());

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
      check("regression-effects-empty-" + id, fam.controlEffects().isEmpty(),
          id + " effects drift");
      check("regression-no-handlers-" + id, fam.handlers().isEmpty(), id + " handlers drift");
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

  /** Descriptors/tables are hoisted statics equal to fresh constructions. */
  private static void regressionDescriptors() throws Throwable {
    check("regression-desc-jj-j",
        EmitterSupport.JJ_J.equals(
            MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long)),
        "JJ_J drift");
    check("regression-desc-jj-i",
        EmitterSupport.JJ_I.equals(
            MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_long, ConstantDescs.CD_long)),
        "JJ_I drift");
    for (String cls : new String[] {"ghcjvm.compiler.ByteArrayFamily",
        "ghcjvm.compiler.ByteArrayAddrCopyFamily", "ghcjvm.compiler.ByteArrayAtomicFamily",
        "ghcjvm.compiler.ByteArrayContentsFamily", "ghcjvm.compiler.ByteArrayPointerFamily",
        "ghcjvm.compiler.WordQuotRem2Family"}) {
      Class<?> c = Class.forName(cls);
      expectStaticFinal(c, "NO_HANDLERS");
      expectStaticFinal(c, "NO_CODEGEN_OWNED");
      expectStaticFinal(c, "NO_CONTROL_EFFECTS");
    }
    expectStaticFinal(Class.forName("ghcjvm.compiler.ByteArrayAtomicFamily"), "CAS_ROWS");
    expectStaticFinal(Class.forName("ghcjvm.compiler.ByteArrayAtomicFamily"), "FETCH_ROWS");
    expectStaticFinal(Class.forName("ghcjvm.compiler.ByteArrayPointerFamily"), "READ_ROWS");
    expectStaticFinal(Class.forName("ghcjvm.compiler.ByteArrayPointerFamily"), "WRITE_ROWS");
    expectStaticFinal(Class.forName("ghcjvm.compiler.ByteArrayFamily"), "INDEX_PAIRS");
    expectStaticFinal(Class.forName("ghcjvm.compiler.ByteArrayFamily"), "WRITE_ROWS");
    expectStaticFinal(Class.forName("ghcjvm.compiler.ByteArrayFamily"), "FLAG_GROUPS");
    // The quotRem hot path names the shared statics, not fresh constructions:
    // same instances the families hold, and the probe below carries exactly
    // one divideUnsigned edge with the JJ_J descriptor shape. The two
    // divide refusals are outlined cold blocks after done (exactly two
    // ArithmeticException construction sites); the unrolled 64-step loop
    // itself is intentionally over the 325 B budget (pre-slice shape, so
    // no budget pin applies to this probe).
    Probe qr = emitQuotRem();
    check("regression-desc-quotrem-divide",
        countInvoke(qr.bytes(), "op", "java/lang/Long", "divideUnsigned") == 1,
        "divideUnsigned edge drift");
    check("regression-quotrem-cold-arms",
        countInvoke(qr.bytes(), "op", "java/lang/ArithmeticException", "<init>") == 2,
        "quotRem cold refusal arms are not outlined exactly once each");
    // Cold-refusal builders exist once per family (no per-name duplication).
    for (String cls : new String[] {"ghcjvm.compiler.ByteArrayFamily",
        "ghcjvm.compiler.ByteArrayAddrCopyFamily", "ghcjvm.compiler.ByteArrayAtomicFamily",
        "ghcjvm.compiler.ByteArrayContentsFamily", "ghcjvm.compiler.ByteArrayPointerFamily",
        "ghcjvm.compiler.DoubleFamily", "ghcjvm.compiler.FloatFamily",
        "ghcjvm.compiler.NativeMathFamily", "ghcjvm.compiler.WordQuotRem2Family"}) {
      boolean one = false;
      try {
        one = Class.forName(cls).getDeclaredMethod("refuseArity", String.class, int.class,
            int.class, int.class, int.class) != null;
      } catch (NoSuchMethodException e) {
        one = false;
      }
      check("regression-refuse-" + cls.substring(cls.lastIndexOf('.') + 1), one,
          "shared refuseArity missing in " + cls);
    }
  }

  /** Twin/group rows stay instance-shared (no re-lowering into duplicate lambdas). */
  private static void regressionSharing() {
    Map<String, Primops.Emitter> ba = new ByteArrayFamily().emitters();
    check("regression-share-index-twin",
        ba.get("indexCharArray#") == ba.get("readCharArray#")
            && ba.get("indexIntArray#") == ba.get("readIntArray#")
            && ba.get("indexWord8ArrayAsChar#") == ba.get("readWord8ArrayAsChar#"),
        "bytearray index/read twins no longer share one emitter");
    check("regression-share-copy-triple",
        ba.get("copyByteArray#") == ba.get("copyMutableByteArray#")
            && ba.get("copyByteArray#") == ba.get("copyMutableByteArrayNonOverlapping#"),
        "bytearray copy triple no longer shares one emitter");
    check("regression-share-sizeof-group",
        ba.get("sizeofByteArray#") == ba.get("sizeofMutableByteArray#")
            && ba.get("sizeofByteArray#") == ba.get("getSizeofMutableByteArray#"),
        "bytearray sizeof group no longer shares one emitter");
    check("regression-share-pinned-group",
        ba.get("isMutableByteArrayPinned#") == ba.get("isByteArrayPinned#")
            && ba.get("isByteArrayWeaklyPinned#") == ba.get("isMutableByteArrayWeaklyPinned#"),
        "bytearray pinned groups no longer share one emitter");
    Map<String, Primops.Emitter> ac = new ByteArrayAddrCopyFamily().emitters();
    check("regression-share-toaddr",
        ac.get("copyByteArrayToAddr#") == ac.get("copyMutableByteArrayToAddr#"),
        "toAddr twins no longer share one emitter");
    for (String name : new String[] {"indexIntArray#", "writeIntArray#", "sizeofByteArray#",
        "compareByteArrays#", "copyByteArray#", "copyByteArrayToAddr#", "copyAddrToByteArray#",
        "atomicReadIntArray#", "casIntArray#", "fetchAddIntArray#", "byteArrayContents#",
        "indexAddrArray#", "writeAddrArray#", "+##", "plusFloat#", "expDouble#", "**##",
        "quotRemWord2#"}) {
      check("regression-dispatch-" + name.replace("#", "").replace("+", "plus"),
          Primops.spec(name).emitter() == emitterOf(name),
          "Spec serves a different instance: " + name);
    }
  }

  /** Emitted probes carry exactly one entry invoke and zero boxing/collection invokes. */
  private static void regressionNoAllocShapes() throws Throwable {
    record ShapeCase(String tag, String owner, String call, Probe probe) {}
    List<ShapeCase> shapes = List.of(
        new ShapeCase("indexIntArray", "ghcjvm/rts/ByteArrayOps", "indexInt",
            emitProbe("indexIntArray#", emitterOf("indexIntArray#"), new int[] {0, 1},
                new int[] {3},
                MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
                    ConstantDescs.CD_long),
                MethodType.methodType(long.class, Object.class, long.class),
                cb -> {
                  cb.lload(3);
                  cb.lreturn();
                })),
        new ShapeCase("casIntArray", "ghcjvm/rts/ByteArrayOps", "casWord",
            emitProbe("casIntArray#", emitterOf("casIntArray#"), new int[] {0, 1, 3, 5},
                new int[] {7},
                MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
                    ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
                MethodType.methodType(long.class, Object.class, long.class, long.class, long.class),
                cb -> {
                  cb.lload(7);
                  cb.lreturn();
                })),
        new ShapeCase("copyByteArrayToAddr", "ghcjvm/rts/ByteArrayAddrCopyOps", "toAddr",
            emitProbe("copyByteArrayToAddr#", emitterOf("copyByteArrayToAddr#"),
                new int[] {0, 1, 3, 4}, new int[0],
                MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
                    ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
                MethodType.methodType(void.class, Object.class, long.class, Object.class,
                    long.class),
                CodeBuilder::return_)),
        new ShapeCase("byteArrayContents", "ghcjvm/rts/ByteArrayOps", "byteArrayContents",
            emitProbe("byteArrayContents#", emitterOf("byteArrayContents#"), new int[] {0},
                new int[] {1},
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Addr"), ConstantDescs.CD_Object),
                MethodType.methodType(Addr.class, Object.class),
                cb -> {
                  cb.aload(1);
                  cb.areturn();
                })),
        new ShapeCase("indexAddrArray", "ghcjvm/rts/ByteArrayPointerOps", "indexAddrArray",
            emitProbe("indexAddrArray#", emitterOf("indexAddrArray#"), new int[] {0, 1},
                new int[] {3},
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Addr"), ConstantDescs.CD_Object,
                    ConstantDescs.CD_long),
                MethodType.methodType(Addr.class, Object.class, long.class),
                cb -> {
                  cb.aload(3);
                  cb.areturn();
                })),
        new ShapeCase("plusDouble", "java/lang/Double", "doubleToRawLongBits",
            emitWord2("+##", emitterOf("+##"))),
        new ShapeCase("expDouble", "ghcjvm/rts/NativeMath", "expDouble",
            emitWord1("expDouble#", emitterOf("expDouble#"))),
        new ShapeCase("powerDouble", "ghcjvm/rts/NativeMath", "powerDouble",
            emitWord2("**##", emitterOf("**##"))));
    for (ShapeCase s : shapes) {
      check("regression-one-entry-" + s.tag(),
          countInvoke(s.probe().bytes(), "op", s.owner(), s.call()) == 1,
          s.owner() + "." + s.call() + " edge drift");
      check("regression-no-boxing-" + s.tag(), countBoxing(s.probe().bytes(), "op") == 0,
          "boxing/collection invoke on " + s.tag());
      pinBudget(s.tag(), s.probe().bytes(), "op");
    }
  }

  // ---------------------------------------------------------- positive (+)

  private static void positiveByteArray() throws Throwable {
    Probe hWrite8 = emitProbe("writeWord8Array#", emitterOf("writeWord8Array#"),
        new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, long.class),
        CodeBuilder::return_);
    Probe hIndex8 = emitProbe("indexWord8Array#", emitterOf("indexWord8Array#"),
        new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
    Probe hRead8 = emitProbe("readWord8Array#", emitterOf("readWord8Array#"),
        new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
    Probe hSize = emitProbe("sizeofByteArray#", emitterOf("sizeofByteArray#"), new int[] {0},
        new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    Probe hPinned = emitProbe("isByteArrayPinned#", emitterOf("isByteArrayPinned#"), new int[] {0},
        new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    pinBudget("writeWord8Array", hWrite8.bytes(), "op");
    pinBudget("indexWord8Array", hIndex8.bytes(), "op");
    pinBudget("sizeofByteArray", hSize.bytes(), "op");
    pinBudget("isByteArrayPinned", hPinned.bytes(), "op");
    ByteArray heap = ByteArrayOps.newByteArray(16);
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(16);
    for (long i = 0; i < 4; i++) {
      hWrite8.handle().invoke((Object) heap, i, 0x10L + i);
    }
    boolean roundtrip = true;
    for (long i = 0; i < 4; i++) {
      roundtrip &= (long) hIndex8.handle().invoke((Object) heap, i) == 0x10L + i;
      roundtrip &= (long) hRead8.handle().invoke((Object) heap, i) == 0x10L + i;
    }
    check("positive-bytearray-word8-roundtrip", roundtrip, "word8 round-trip drift");
    check("positive-bytearray-sizeof", (long) hSize.handle().invoke((Object) heap) == 16L,
        "sizeof drift");
    check("positive-bytearray-pinned-heap",
        (long) hPinned.handle().invoke((Object) heap) == 0L, "heap reports pinned");
    check("positive-bytearray-pinned-pinned",
        (long) hPinned.handle().invoke((Object) pinned) == 1L, "pinned reports unpinned");
  }

  private static Probe emitQuotRem() throws Throwable {
    return emitProbe("quotRemWord2#", emitterOf("quotRemWord2#"), new int[] {0, 2, 4},
        new int[] {6, 8},
        MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"), ConstantDescs.CD_long,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long[].class, long.class, long.class, long.class),
        cb -> {
          cb.bipush(2);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup();
          cb.iconst_0();
          cb.lload(6);
          cb.lastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(8);
          cb.lastore();
          cb.areturn();
        });
  }

  private static void positiveAtomicAddrCopyContents() throws Throwable {
    Probe hRead = emitProbe("atomicReadIntArray#", emitterOf("atomicReadIntArray#"),
        new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
    Probe hWrite = emitProbe("atomicWriteIntArray#", emitterOf("atomicWriteIntArray#"),
        new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, long.class),
        CodeBuilder::return_);
    Probe hCas = emitProbe("casIntArray#", emitterOf("casIntArray#"), new int[] {0, 1, 3, 5},
        new int[] {7},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, long.class, long.class),
        cb -> {
          cb.lload(7);
          cb.lreturn();
        });
    Probe hFetch = emitProbe("fetchAddIntArray#", emitterOf("fetchAddIntArray#"),
        new int[] {0, 1, 3}, new int[] {5},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, long.class),
        cb -> {
          cb.lload(5);
          cb.lreturn();
        });
    pinBudget("atomicRead", hRead.bytes(), "op");
    pinBudget("atomicWrite", hWrite.bytes(), "op");
    pinBudget("casIntArray", hCas.bytes(), "op");
    pinBudget("fetchAddIntArray", hFetch.bytes(), "op");
    ByteArray ba = ByteArrayOps.newByteArray(16);
    hWrite.handle().invoke((Object) ba, 0L, 42L);
    check("positive-atomic-read",
        (long) hRead.handle().invoke((Object) ba, 0L) == 42L, "atomic read drift");
    check("positive-atomic-cas-hit",
        (long) hCas.handle().invoke((Object) ba, 0L, 42L, 7L) == 42L, "cas hit drift");
    check("positive-atomic-cas-hit-value",
        (long) hRead.handle().invoke((Object) ba, 0L) == 7L, "cas hit did not store");
    check("positive-atomic-cas-miss",
        (long) hCas.handle().invoke((Object) ba, 0L, 42L, 9L) == 7L, "cas miss drift");
    check("positive-atomic-fetchadd",
        (long) hFetch.handle().invoke((Object) ba, 0L, 5L) == 7L
            && (long) hRead.handle().invoke((Object) ba, 0L) == 12L,
        "fetchAdd drift");
    Probe hToAddr = emitProbe("copyByteArrayToAddr#", emitterOf("copyByteArrayToAddr#"),
        new int[] {0, 1, 3, 4}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, Object.class, long.class),
        CodeBuilder::return_);
    Probe hFromAddr = emitProbe("copyAddrToByteArray#", emitterOf("copyAddrToByteArray#"),
        new int[] {0, 1, 2, 4}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, Object.class, long.class, long.class),
        CodeBuilder::return_);
    pinBudget("copyByteArrayToAddr", hToAddr.bytes(), "op");
    pinBudget("copyAddrToByteArray", hFromAddr.bytes(), "op");
    Probe hContents = emitProbe("byteArrayContents#", emitterOf("byteArrayContents#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Addr"), ConstantDescs.CD_Object),
        MethodType.methodType(Addr.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
    pinBudget("byteArrayContents", hContents.bytes(), "op");
    ByteArray src = ByteArrayOps.newPinnedByteArray(8);
    for (long i = 0; i < 8; i++) {
      ByteArrayOps.writeInt8(src, i, 0x30L + i);
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr dst = seg.addr(0);
      hToAddr.handle().invoke((Object) src, 0L, (Object) dst, 8L);
      boolean segOk = true;
      for (long i = 0; i < 8; i++) {
        segOk &= seg.getByte(i) == (byte) (0x30 + i);
      }
      check("positive-addrcopy-toaddr", segOk, "toAddr bytes drift");
      ByteArray back = ByteArrayOps.newPinnedByteArray(8);
      hFromAddr.handle().invoke((Object) dst, (Object) back, 0L, 8L);
      boolean backOk = true;
      for (long i = 0; i < 8; i++) {
        backOk &= ByteArrayOps.indexInt8(back, i) == 0x30L + i;
      }
      check("positive-addrcopy-fromaddr", backOk, "fromAddr bytes drift");
    }
    // Contents requires a frozen pinned carrier: freeze the written array
    // (the mutable pinned source above already served the addrcopy legs).
    ByteArray frozen = ByteArrayOps.freeze(src);
    Addr contents = (Addr) hContents.handle().invoke((Object) frozen);
    check("positive-contents-pinned", contents != null, "contents null on frozen pinned carrier");
  }

  private static void positiveDoubleFloat() throws Throwable {
    Probe hAdd = emitWord2("+##", emitterOf("+##"));
    Probe hSqrt = emitWord1("sqrtDouble#", emitterOf("sqrtDouble#"));
    Probe hNeg = emitWord1("negateDouble#", emitterOf("negateDouble#"));
    Probe hFAdd = emitProbe("plusFloat#", emitterOf("plusFloat#"), new int[] {0, 2},
        new int[] {4},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class, long.class),
        cb -> {
          cb.lload(4);
          cb.lreturn();
        });
    Probe hFSqrt = emitWord1("sqrtFloat#", emitterOf("sqrtFloat#"));
    pinBudget("plusDouble", hAdd.bytes(), "op");
    pinBudget("sqrtDouble", hSqrt.bytes(), "op");
    pinBudget("negateDouble", hNeg.bytes(), "op");
    pinBudget("plusFloat", hFAdd.bytes(), "op");
    pinBudget("sqrtFloat", hFSqrt.bytes(), "op");
    double[] doubles = {0.0, 1.0, -1.0, 3.25, 1e300, 5e-324, 2.5, -0.0};
    boolean addOk = true;
    for (double a : doubles) {
      for (double b : new double[] {1.0, -2.5, 0.0}) {
        long got = (long) hAdd.handle().invoke(Double.doubleToRawLongBits(a),
            Double.doubleToRawLongBits(b));
        double want = a + b;
        addOk &= Double.doubleToRawLongBits(want) == got
            || (Double.isNaN(want) && Double.isNaN(Double.longBitsToDouble(got)));
      }
    }
    check("positive-darith-plus", addOk, "+## oracle drift");
    boolean sqrtOk = true;
    for (double a : new double[] {0.0, 1.0, 2.0, 4.0, 0.25, 1e200}) {
      long got = (long) hSqrt.handle().invoke(Double.doubleToRawLongBits(a));
      sqrtOk &= got == Double.doubleToRawLongBits(Math.sqrt(a));
    }
    check("positive-darith-sqrt", sqrtOk, "sqrtDouble# oracle drift");
    boolean negOk = true;
    for (double a : doubles) {
      long got = (long) hNeg.handle().invoke(Double.doubleToRawLongBits(a));
      negOk &= got == (Double.doubleToRawLongBits(a) ^ Long.MIN_VALUE);
    }
    check("positive-darith-negate", negOk, "negateDouble# bit drift");
    boolean fAddOk = true;
    for (float a : new float[] {0.0f, 1.0f, -2.5f, 3.25f}) {
      for (float b : new float[] {1.0f, 0.5f}) {
        long got = (long) hFAdd.handle().invoke(Integer.toUnsignedLong(Float.floatToRawIntBits(a)),
            Integer.toUnsignedLong(Float.floatToRawIntBits(b)));
        float want = a + b;
        fAddOk &= (int) got == Float.floatToRawIntBits(want)
            || (Float.isNaN(want) && Float.isNaN(Float.intBitsToFloat((int) got)));
      }
    }
    check("positive-farith-plus", fAddOk, "plusFloat# oracle drift");
    boolean fSqrtOk = true;
    for (float a : new float[] {0.0f, 1.0f, 4.0f, 2.0f}) {
      long got = (long) hFSqrt.handle().invoke(Integer.toUnsignedLong(Float.floatToRawIntBits(a)));
      float want = (float) Math.sqrt((double) a);
      fSqrtOk &= (int) got == Float.floatToRawIntBits(want);
    }
    check("positive-farith-sqrt", fSqrtOk, "sqrtFloat# oracle drift");
    Probe decD = emitWordQuad("decodeDouble_2Int#", emitterOf("decodeDouble_2Int#"));
    Probe decF = emitWordPair1("decodeFloat_Int#", emitterOf("decodeFloat_Int#"));
    pinBudget("decodeDouble_2Int", decD.bytes(), "op");
    pinBudget("decodeFloat_Int", decF.bytes(), "op");
    // Result order is [sign, hi, lo, exp]: stores pop the top first, so
    // r[0] is the sign pushed last; the zero arms push (1,0,0,0) /
    // (-1,0,0,0) for +0.0 / -0.0 (FPEXACT-001 raw sign).
    long[][] doubleTuples = {
      {0x3FF0000000000000L, 1L, 1048576L, 0L, -52L},
      {0xBFF0000000000000L, -1L, 1048576L, 0L, -52L},
      {0x4000000000000000L, 1L, 1048576L, 0L, -51L},
      {0x0000000000000000L, 1L, 0L, 0L, 0L},
      {0x8000000000000000L, -1L, 0L, 0L, 0L},
    };
    boolean decDOk = true;
    for (long[] row : doubleTuples) {
      long[] got = (long[]) decD.handle().invoke(row[0]);
      decDOk &= got.length == 4 && got[0] == row[1] && got[1] == row[2] && got[2] == row[3]
          && got[3] == row[4];
    }
    check("positive-fpdecode-double", decDOk, "decodeDouble_2Int# tuple drift");
    long[][] floatTuples = {
      {0x3F800000L, 8388608L, -23L},
      {0xBF800000L, -8388608L, -23L},
      {0x00000000L, 0L, 0L},
    };
    boolean decFOk = true;
    for (long[] row : floatTuples) {
      long[] got = (long[]) decF.handle().invoke(row[0]);
      decFOk &= got.length == 2 && got[0] == row[1] && got[1] == row[2];
    }
    check("positive-fpdecode-float", decFOk, "decodeFloat_Int# tuple drift");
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

  private static void positiveNativeMathQuotRem() throws Throwable {
    // Live libm execution stays owned by RTS-side tests: the default pure
    // profile refuses every facade by design, and profile selection is a
    // package-private trusted-caller operation. These legs pin the exact
    // entry edge (owner, name, and descriptor) in the emitted bytes plus
    // Loader.check and the HotSpot define already performed by emitProbe.
    Probe hExp = emitWord1("expDouble#", emitterOf("expDouble#"));
    Probe hPow = emitWord2("**##", emitterOf("**##"));
    Probe hExpF = emitWord1("expFloat#", emitterOf("expFloat#"));
    pinBudget("expDouble", hExp.bytes(), "op");
    pinBudget("powerDouble", hPow.bytes(), "op");
    pinBudget("expFloat", hExpF.bytes(), "op");
    check("positive-nativemath-exp",
        countInvokeDesc(hExp.bytes(), "op", "ghcjvm/rts/NativeMath", "expDouble", "(J)J") == 1,
        "expDouble (J)J edge drift");
    check("positive-nativemath-power",
        countInvokeDesc(hPow.bytes(), "op", "ghcjvm/rts/NativeMath", "powerDouble", "(JJ)J")
            == 1,
        "powerDouble (JJ)J edge drift");
    check("positive-nativemath-expfloat",
        countInvokeDesc(hExpF.bytes(), "op", "ghcjvm/rts/NativeMath", "expFloat", "(J)J") == 1,
        "expFloat (J)J edge drift");
    Probe qr = emitQuotRem();
    long[][] vectors = {
      {0L, 0L, 1L}, {0L, 10L, 3L}, {0L, Long.MAX_VALUE, 7L}, {1L, 0L, Long.MAX_VALUE},
      {0L, 0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFL}, {5L, 0L, 6L}, {0L, 1L, 1L},
    };
    boolean qrOk = true;
    for (long[] v : vectors) {
      long[] got = (long[]) qr.handle().invoke(v[0], v[1], v[2]);
      BigInteger hi = BigInteger.valueOf(v[0]).and(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
      BigInteger dividend = hi.shiftLeft(64)
          .or(BigInteger.valueOf(v[1]).and(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
      BigInteger divisor = BigInteger.valueOf(v[2])
          .and(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
      BigInteger[] dq = dividend.divideAndRemainder(divisor);
      qrOk &= got.length == 2 && got[0] == dq[0].longValue() && got[1] == dq[1].longValue();
    }
    check("positive-quotrem-vectors", qrOk, "quotRemWord2# oracle drift");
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
    expectArity("negative-arity-indexInt", emitterOf("indexIntArray#"), 1, 1);
    expectArity("negative-arity-writeInt", emitterOf("writeIntArray#"), 2, 0);
    expectArity("negative-arity-sizeof", emitterOf("sizeofByteArray#"), 2, 1);
    expectArity("negative-arity-toaddr", emitterOf("copyByteArrayToAddr#"), 3, 0);
    expectArity("negative-arity-fromaddr", emitterOf("copyAddrToByteArray#"), 4, 1);
    expectArity("negative-arity-cas", emitterOf("casIntArray#"), 3, 1);
    expectArity("negative-arity-fetch", emitterOf("fetchAddIntArray#"), 4, 1);
    expectArity("negative-arity-contents", emitterOf("byteArrayContents#"), 0, 1);
    expectArity("negative-arity-indexaddr", emitterOf("indexAddrArray#"), 1, 1);
    expectArity("negative-arity-writeaddr", emitterOf("writeAddrArray#"), 2, 0);
    expectArity("negative-arity-plusdouble", emitterOf("+##"), 1, 1);
    expectArity("negative-arity-plusfloat", emitterOf("plusFloat#"), 3, 1);
    expectArity("negative-arity-exp", emitterOf("expDouble#"), 1, 2);
    expectArity("negative-arity-power", emitterOf("**##"), 1, 1);
    expectArity("negative-arity-quotrem", emitterOf("quotRemWord2#"), 2, 2);
    Probe qr = emitQuotRem();
    try {
      qr.handle().invoke(0L, 1L, 0L);
      check("negative-quotrem-zero", false, "zero divisor computed");
    } catch (ArithmeticException e) {
      check("negative-quotrem-zero", "/ by zero".equals(e.getMessage()),
          "wrong message: " + e.getMessage());
    }
    try {
      qr.handle().invoke(6L, 0L, 6L);
      check("negative-quotrem-high", false, "high >= divisor computed");
    } catch (ArithmeticException e) {
      check("negative-quotrem-high",
          "quotRemWord2#: high word >= divisor".equals(e.getMessage()),
          "wrong message: " + e.getMessage());
    }
    try {
      Probe hCopy = emitProbe("copyByteArray#", emitterOf("copyByteArray#"),
          new int[] {0, 1, 3, 4, 6}, new int[0],
          MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
              ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long),
          MethodType.methodType(void.class, Object.class, long.class, Object.class, long.class,
              long.class),
          CodeBuilder::return_);
      ByteArray small = ByteArrayOps.newByteArray(4);
      ByteArray dst = ByteArrayOps.newByteArray(4);
      hCopy.handle().invoke((Object) small, 0L, (Object) dst, 0L, 8L);
      check("negative-copy-oob", false, "overrun copy computed");
    } catch (IndexOutOfBoundsException e) {
      check("negative-copy-oob", true, "");
    }
    check("negative-phantom", Primops.specOrNull("bogusIntwordPrimop#") == null,
        "phantom primop resolves");
  }
}
