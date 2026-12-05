// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * B3 (perf-codegen-alloc-b3): JVM compiler-emission allocation slice over the
 * array, bytearray, bulk, compare, delay, and char primop lanes.
 *
 * <p>Emission cleanups, all 100% general-purpose (keyed only on slot identity
 * and row facts bound at family registration; zero benchmark, symbol, module,
 * or constant recognition; zero new flags):
 *
 * <ul>
 *   <li>Shared empty registries: every {@code handlers()} / {@code
 *   codegenOwned()} / {@code controlEffects()} that returned a fresh {@code
 *   Map.of()} / {@code Set.of()} per call now returns one static instance
 *   per family ({@code DelayFamily.codegenOwned()} likewise returns one
 *   static copy instead of a fresh {@code keySet()} view per call). The
 *   dispatch fill and the S3 gates query these on every family
 *   instantiation, so each query previously allocated with zero
 *   information.
 *   <li>Bulk per-emission bind: the {@code setAddrRange#} emitter captured
 *   the whole row record and re-dereferenced {@code method()} / {@code
 *   desc()} on every emission; the entry name and descriptor are now bound
 *   to captured finals once per row, so the hot path carries only slot
 *   loads and the call.
 *   <li>Audited no-change lanes (pinned, not touched): the array index/read
 *   and thaw/clone aliasing, the bytearray index/read twins plus copy
 *   triple / sizeof group / flag groups, the compare row table, the char
 *   signed/unsigned folds, and the delay cold refusal arms already carry
 *   zero per-emission allocation; this check freezes them with
 *   instance-sharing pins.
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the static registries are call-stable (the same
 *   instance on repeated calls, which fails on the pre-slice fresh-per-call
 *   shapes), the aliasing/sharing pins hold the exact pre-slice instance
 *   identities, every touched emitter keeps its exact entry descriptor in
 *   the emitted bytes, every probe passes {@link Loader#check} plus HotSpot
 *   define-time verification, and every emitted method stays under C2
 *   {@code FreqInlineSize} (325 B).
 *   <li>Positive ({@code +}): every touched emitter executes against
 *   independent oracles (literal round-trips through {@code HsArray} /
 *   {@code ByteArrayOps}, Java {@code Long.compare} /
 *   {@code Long.compareUnsigned} grids over edge values, the
 *   branch-free-ness scan of the zero/nonzero select), plus a real compiled
 *   JSTG module exercising the compare/char lanes through {@link
 *   Loader#check} and the dispatcher to exact values.
 *   <li>Negative ({@code -}): the blocking {@code delay#} emitter refuses
 *   with its exact pre-slice message, phantom primops resolve to {@code
 *   null}, and null / wrong-carrier / out-of-bounds carriers fail closed
 *   through the emitted checks with the pre-slice JVM/RTS exceptions.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, size budgets), not wall-clock ratios. No workload,
 * module, or benchmark recognition participates.
 */
public final class PerfCodegenAllocB3Check {
  private PerfCodegenAllocB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok alloc-b3-" : "FAIL alloc-b3-") + name + (ok ? "" : ": " + detail));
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
      regressionSharing();
    } catch (Throwable t) {
      check("regression-sharing runs", false, String.valueOf(t));
    }
    try {
      regressionDescriptors();
    } catch (Throwable t) {
      check("regression-descriptors runs", false, String.valueOf(t));
    }
    try {
      positiveArray();
    } catch (Throwable t) {
      check("positive-array runs", false, String.valueOf(t));
    }
    try {
      positiveByteArray();
    } catch (Throwable t) {
      check("positive-bytearray runs", false, String.valueOf(t));
    }
    try {
      positiveCompareChar();
    } catch (Throwable t) {
      check("positive-comparechar runs", false, String.valueOf(t));
    }
    try {
      positiveBulkDelay();
    } catch (Throwable t) {
      check("positive-bulkdelay runs", false, String.valueOf(t));
    }
    try {
      positiveModule();
    } catch (Throwable t) {
      check("positive-module runs", false, String.valueOf(t));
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
    System.out.println("perf-codegen-alloc-b3-cases " + cases);
  }

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  /** Emits {@code emitter} as {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, Consumer<CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.AllocB3Probe" + (probeCounter++);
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

  /** Pass-through emitter used when the tail carries the whole probe body. */
  private static final Primops.Emitter NOOP = (cb, a, r) -> {};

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

  // ---------------------------------------------------------- bytecode scans

  private static List<CodeElement> elements(byte[] bytes, String method) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().equalsString(method) && m.code().isPresent()) {
        return new ArrayList<>(m.code().get().elementList());
      }
    }
    throw new AssertionError("no code for " + method);
  }

  private static long countInvoke(byte[] bytes, String method, Opcode opcode, String owner,
      String name) {
    long hits = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof InvokeInstruction invoke && invoke.opcode() == opcode
          && invoke.method().owner().asInternalName().equals(owner)
          && invoke.method().name().stringValue().equals(name)) {
        hits++;
      }
    }
    return hits;
  }

  private static long countBranch(byte[] bytes, String method) {
    long hits = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof BranchInstruction) {
        hits++;
      }
    }
    return hits;
  }

  private static void pinBudget(String tag, byte[] bytes, String method) {
    int size = HotMethodOutliner.codeBytes(bytes, method);
    System.out.println("alloc-b3-bytecode " + tag + "." + method + "=" + size + "B");
    check("budget-" + tag + "-under-325", size < FREQ_INLINE_SIZE, size + "B >= 325");
  }

  private static final int FREQ_INLINE_SIZE = 325;

  private static Primops.Emitter emitterOf(String name) {
    for (PrimopFamilySpi fam : List.of(new ArrayFamily(), new ByteArrayFamily(), new BulkFamily(),
        new CompareFamily(), new DelayFamily(), new CharFamily())) {
      Primops.Emitter e = fam.emitters().get(name);
      if (e != null) {
        return e;
      }
    }
    throw new AssertionError("missing family emitter: " + name);
  }

  // ---------------------------------------------------------- regression

  /** The B3 static registries are call-stable (fails on fresh-per-call shapes). */
  private static void regressionRegistries() {
    List<PrimopFamilySpi> fams = List.of(new ArrayFamily(), new ByteArrayFamily(), new BulkFamily(),
        new CompareFamily(), new DelayFamily(), new CharFamily());
    for (PrimopFamilySpi fam : fams) {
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
    // DelayFamily owns delay# through the handler registry; the owned set is
    // the same single source, and the family carries no control effects.
    DelayFamily delay = new DelayFamily();
    check("regression-delay-owned-keyset",
        delay.codegenOwned().equals(delay.handlers().keySet())
            && delay.codegenOwned().equals(java.util.Set.of("delay#")),
        "delay owned set drift: " + delay.codegenOwned());
    check("regression-delay-no-effects", delay.controlEffects().isEmpty(), "delay effects drift");
    check("regression-delay-emitter-present", delay.emitters().containsKey("delay#"),
        "delay# emitter missing");
    for (PrimopFamilySpi fam : fams) {
      if (!fam.id().equals("delay")) {
        check("regression-no-handlers-" + fam.id(), fam.handlers().isEmpty(),
            fam.id() + " handlers drift");
      }
      check("regression-effects-empty-" + fam.id(), fam.controlEffects().isEmpty(),
          fam.id() + " effects drift");
    }
    // The served emitters are the exact family instances (no fork or re-wrap).
    for (String name : new String[] {"newArray#", "readArray#", "sizeofArray#", "casArray#",
        "indexIntArray#", "writeIntArray#", "sizeofByteArray#", "compareByteArrays#",
        "copyByteArray#", "setAddrRange#", "==#", "ord#", "eqChar#", "delay#"}) {
      check("regression-dispatch-" + name, Primops.spec(name).emitter() == emitterOf(name),
          "Spec serves a different instance for " + name);
    }
  }

  /**
   * The constant-folded aliasing is instance sharing, not re-emission:
   * byte-identical rows are the one closure (fails if a row is re-lowered
   * into a duplicate lambda).
   */
  private static void regressionSharing() {
    Map<String, Primops.Emitter> array = new ArrayFamily().emitters();
    check("regression-share-index-read",
        array.get("indexArray#") == array.get("readArray#")
            && array.get("indexSmallArray#") == array.get("readSmallArray#"),
        "index/read rows no longer share one emitter");
    check("regression-share-thaw-clone",
        array.get("thawArray#") == array.get("cloneMutableArray#")
            && array.get("thawSmallArray#") == array.get("cloneSmallMutableArray#"),
        "thaw/clone rows no longer share one emitter");
    check("regression-share-copy",
        array.get("copyArray#") == array.get("copyMutableArray#")
            && array.get("copySmallArray#") == array.get("copySmallMutableArray#"),
        "frozen/mutable copy rows no longer share one emitter");
    check("regression-share-sizeof",
        array.get("sizeofArray#") == array.get("sizeofMutableArray#")
            && array.get("sizeofArray#") == array.get("sizeofSmallArray#")
            && array.get("sizeofArray#") == array.get("sizeofSmallMutableArray#")
            && array.get("sizeofArray#") == array.get("getSizeofSmallMutableArray#"),
        "array sizeof rows no longer share one emitter");
    check("regression-share-new-write-read",
        array.get("newSmallArray#") == array.get("newArray#")
            && array.get("writeSmallArray#") == array.get("writeArray#")
            && array.get("readSmallArray#") == array.get("readArray#"),
        "small/mutable rows no longer share one emitter");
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
    check("regression-share-self",
        ba.get("unsafeFreezeByteArray#") != null && ba.get("unsafeThawByteArray#") != null,
        "bytearray freeze/thaw rows missing");
    // Compare rows are one shared shape each; distinct relations stay distinct.
    Map<String, Primops.Emitter> cmp = new CompareFamily().emitters();
    check("regression-compare-six",
        cmp.size() == 6 && cmp.containsKey("==#") && cmp.containsKey("<#")
            && cmp.containsKey(">=#"),
        "compare rows drift: " + cmp.keySet());
    // Char rows fold signed/unsigned at registration: six relations plus ord#.
    Map<String, Primops.Emitter> ch = new CharFamily().emitters();
    check("regression-char-seven",
        ch.size() == 7 && ch.containsKey("ord#") && ch.containsKey("eqChar#")
            && ch.containsKey("geChar#"),
        "char rows drift: " + ch.keySet());
  }

  /** Every touched emitter keeps its exact entry descriptor in the emitted bytes. */
  private static void regressionDescriptors() throws Throwable {
    // newArray#: HsArray.newFilled(int, Object).
    Probe pNew = emitProbe("newArray#", emitterOf("newArray#"), new int[] {0, 2}, new int[] {3},
        MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.HsArray"), ConstantDescs.CD_long,
            ConstantDescs.CD_Object),
        MethodType.methodType(HsArray.class, long.class, Object.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
    check("regression-desc-new-filled",
        countInvoke(pNew.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/HsArray", "newFilled")
            == 1,
        "newFilled call drift");
    // readArray#: HsArray.read(int).
    Probe pRead = emitProbe("readArray#", emitterOf("readArray#"), new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(Object.class, Object.class, long.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
    check("regression-desc-read",
        countInvoke(pRead.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "read") == 1,
        "HsArray.read call drift");
    // indexIntArray#: ByteArrayOps.indexInt(ByteArray, long).
    Probe pIndex = emitProbe("indexIntArray#", emitterOf("indexIntArray#"), new int[] {0, 1},
        new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
    check("regression-desc-index-int",
        countInvoke(pIndex.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/ByteArrayOps",
            "indexInt")
            == 1,
        "ByteArrayOps.indexInt call drift");
    // compareByteArrays#: ByteArrayOps.compare exactly once.
    Probe pCmp = emitProbe("compareByteArrays#", emitterOf("compareByteArrays#"),
        new int[] {0, 1, 3, 4, 6}, new int[] {8},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, Object.class, long.class,
            long.class),
        cb -> {
          cb.lload(8);
          cb.lreturn();
        });
    check("regression-desc-compare",
        countInvoke(pCmp.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/ByteArrayOps", "compare")
            == 1,
        "ByteArrayOps.compare call drift");
    // setAddrRange#: exactly one Addr.setRange(JJ)V (bound once per row).
    Probe pBulk = emitProbe("setAddrRange#", emitterOf("setAddrRange#"), new int[] {0, 1, 3},
        new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, long.class),
        CodeBuilder::return_);
    check("regression-desc-set-range",
        countInvoke(pBulk.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/Addr", "setRange") == 1,
        "Addr.setRange call drift");
    // Char lanes keep their signed/unsigned folds: eqChar# orders by lcmp,
    // ltChar# by Long.compareUnsigned.
    Probe pEq = emitWord2("eqChar#", emitterOf("eqChar#"));
    Probe pLt = emitWord2("ltChar#", emitterOf("ltChar#"));
    check("regression-desc-eq-signed-lcmp",
        countInvoke(pEq.bytes(), "op", Opcode.INVOKESTATIC, "java/lang/Long", "compareUnsigned")
            == 0,
        "eqChar# must stay the signed lcmp fold");
    check("regression-desc-lt-unsigned",
        countInvoke(pLt.bytes(), "op", Opcode.INVOKESTATIC, "java/lang/Long", "compareUnsigned")
            == 1,
        "ltChar# must stay the unsigned fold");
  }

  // ---------------------------------------------------------- positive (+)

  private static Probe emitArrayNew() throws Throwable {
    return emitProbe("newArray#", emitterOf("newArray#"), new int[] {0, 2}, new int[] {3},
        MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.HsArray"), ConstantDescs.CD_long,
            ConstantDescs.CD_Object),
        MethodType.methodType(HsArray.class, long.class, Object.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
  }

  private static Probe emitArrayWrite() throws Throwable {
    return emitProbe("writeArray#", emitterOf("writeArray#"), new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object),
        MethodType.methodType(void.class, Object.class, long.class, Object.class),
        CodeBuilder::return_);
  }

  private static Probe emitArrayRead() throws Throwable {
    return emitProbe("readArray#", emitterOf("readArray#"), new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(Object.class, Object.class, long.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
  }

  private static Probe emitArraySize() throws Throwable {
    return emitProbe("sizeofArray#", emitterOf("sizeofArray#"), new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
  }

  private static Probe emitArrayCas() throws Throwable {
    return emitProbe("casArray#", emitterOf("casArray#"), new int[] {0, 1, 3, 4}, new int[] {5, 7},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, long.class, Object.class, Object.class),
        cb -> {
          cb.lload(5);
          cb.lreturn();
        });
  }

  private static void positiveArray() throws Throwable {
    Probe hNew = emitArrayNew();
    Probe hWrite = emitArrayWrite();
    Probe hRead = emitArrayRead();
    Probe hSize = emitArraySize();
    Probe hCas = emitArrayCas();
    pinBudget("newArray", hNew.bytes(), "op");
    pinBudget("writeArray", hWrite.bytes(), "op");
    pinBudget("readArray", hRead.bytes(), "op");
    pinBudget("sizeofArray", hSize.bytes(), "op");
    pinBudget("casArray", hCas.bytes(), "op");
    // Round-trip through the emitted carriers: new, write, read, sizeof.
    HsArray arr = (HsArray) hNew.handle().invoke(5L, (Object) "q");
    check("positive-array-new-length", arr.length() == 5, "length=" + arr.length());
    boolean filled = true;
    for (int i = 0; i < 5; i++) {
      filled &= "q".equals(arr.read(i));
    }
    check("positive-array-new-filled", filled, "newFilled contents drift");
    hWrite.handle().invoke((Object) arr, 2L, (Object) "w");
    check("positive-array-write-read", "w".equals(hRead.handle().invoke((Object) arr, 2L)),
        "write/read round-trip drift");
    check("positive-array-neighbor-intact", "q".equals(hRead.handle().invoke((Object) arr, 0L))
        && "q".equals(hRead.handle().invoke((Object) arr, 4L)), "neighbor clobbered");
    check("positive-array-sizeof", (long) hSize.handle().invoke((Object) arr) == 5L,
        "sizeof drift");
    // CAS: raw hit stores the update with status 0; raw miss keeps the
    // previous value with status 1.
    check("positive-array-cas-hit",
        (long) hCas.handle().invoke((Object) arr, 0L, (Object) "q", (Object) "n") == 0L,
        "cas hit status drift");
    check("positive-array-cas-hit-value", "n".equals(hRead.handle().invoke((Object) arr, 0L)),
        "cas hit did not store");
    check("positive-array-cas-miss",
        (long) hCas.handle().invoke((Object) arr, 0L, (Object) "zzz", (Object) "m") == 1L,
        "cas miss status drift");
    check("positive-array-cas-miss-value", "n".equals(hRead.handle().invoke((Object) arr, 0L)),
        "cas miss clobbered");
  }

  private static Probe emitBaWrite8() throws Throwable {
    return emitProbe("writeWord8Array#", emitterOf("writeWord8Array#"), new int[] {0, 1, 3},
        new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, long.class),
        CodeBuilder::return_);
  }

  private static Probe emitBaIndex(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
  }

  private static void positiveByteArray() throws Throwable {
    Probe hWrite8 = emitBaWrite8();
    Probe hIndex8 = emitBaIndex("indexWord8Array#", emitterOf("indexWord8Array#"));
    Probe hRead8 = emitBaIndex("readWord8Array#", emitterOf("readWord8Array#"));
    Probe hIndexInt = emitBaIndex("indexIntArray#", emitterOf("indexIntArray#"));
    Probe hWriteInt = emitProbe("writeIntArray#", emitterOf("writeIntArray#"),
        new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, long.class),
        CodeBuilder::return_);
    Probe hSize = emitProbe("sizeofByteArray#", emitterOf("sizeofByteArray#"), new int[] {0},
        new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    Probe hCompare = emitProbe("compareByteArrays#", emitterOf("compareByteArrays#"),
        new int[] {0, 1, 3, 4, 6}, new int[] {8},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, Object.class, long.class,
            long.class),
        cb -> {
          cb.lload(8);
          cb.lreturn();
        });
    Probe hCopy = emitProbe("copyByteArray#", emitterOf("copyByteArray#"),
        new int[] {0, 1, 3, 4, 6}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, Object.class, long.class,
            long.class),
        CodeBuilder::return_);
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
    pinBudget("indexIntArray", hIndexInt.bytes(), "op");
    pinBudget("sizeofByteArray", hSize.bytes(), "op");
    pinBudget("compareByteArrays", hCompare.bytes(), "op");
    pinBudget("copyByteArray", hCopy.bytes(), "op");
    pinBudget("isByteArrayPinned", hPinned.bytes(), "op");
    ByteArray heap = ByteArrayOps.newByteArray(16);
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(16);
    // Single-byte lane round-trip; the read twin serves the same instance.
    for (long i = 0; i < 4; i++) {
      hWrite8.handle().invoke((Object) heap, i, 0x10L + i);
    }
    boolean roundtrip = true;
    for (long i = 0; i < 4; i++) {
      roundtrip &= (long) hIndex8.handle().invoke((Object) heap, i) == 0x10L + i;
      roundtrip &= (long) hRead8.handle().invoke((Object) heap, i) == 0x10L + i;
    }
    check("positive-bytearray-word8-roundtrip", roundtrip, "word8 round-trip drift");
    // Eight-byte lane round-trip (index is the int64 element index: element
    // 1 is bytes 8..15, so the full 16-byte carrier holds elements 0..1).
    hWriteInt.handle().invoke((Object) heap, 1L, 0x0102030405060708L);
    check("positive-bytearray-int-roundtrip",
        (long) hIndexInt.handle().invoke((Object) heap, 1L) == 0x0102030405060708L,
        "int64 round-trip drift");
    check("positive-bytearray-sizeof", (long) hSize.handle().invoke((Object) heap) == 16L,
        "sizeof drift");
    check("positive-bytearray-pinned-heap",
        (long) hPinned.handle().invoke((Object) heap) == 0L, "heap reports pinned");
    check("positive-bytearray-pinned-pinned",
        (long) hPinned.handle().invoke((Object) pinned) == 1L, "pinned reports unpinned");
    // Compare: equal, less, greater (sign contract only).
    ByteArray other = ByteArrayOps.newByteArray(16);
    hCopy.handle().invoke((Object) heap, 0L, (Object) other, 0L, 16L);
    check("positive-bytearray-copy",
        (long) hIndexInt.handle().invoke((Object) other, 1L) == 0x0102030405060708L,
        "copy drift");
    check("positive-bytearray-compare-equal",
        (long) hCompare.handle().invoke((Object) heap, 0L, (Object) other, 0L, 16L) == 0L,
        "compare equal drift");
    hWrite8.handle().invoke((Object) other, 0L, 0xFFL);
    check("positive-bytearray-compare-order",
        (long) hCompare.handle().invoke((Object) heap, 0L, (Object) other, 0L, 16L) < 0L
            && (long) hCompare.handle().invoke((Object) other, 0L, (Object) heap, 0L, 16L) > 0L,
        "compare order drift");
  }

  private static void positiveCompareChar() throws Throwable {
    // Signed Int# relations over the overflow edges (lcmp order, never lsub).
    long[] edges = {Long.MIN_VALUE, -1L, 0L, 1L, Long.MAX_VALUE};
    String[] rels = {"==#", "/=#", "<#", "<=#", ">#", ">=#"};
    for (String rel : rels) {
      Probe p = emitWord2(rel, emitterOf(rel));
      pinBudget(rel.replace("#", "").replace("=", "eq").replace("/", "ne"), p.bytes(), "op");
      boolean ok = true;
      for (long a : edges) {
        for (long b : edges) {
          int c = Long.compare(a, b);
          boolean want =
              switch (rel) {
                case "==#" -> c == 0;
                case "/=#" -> c != 0;
                case "<#" -> c < 0;
                case "<=#" -> c <= 0;
                case ">#" -> c > 0;
                case ">=#" -> c >= 0;
                default -> throw new AssertionError(rel);
              };
          ok &= (long) p.handle().invoke(a, b) == (want ? 1L : 0L);
        }
      }
      check("positive-compare-" + rel.replace("#", "").replace("=", "e").replace("/", "n"), ok,
          rel + " grid drift");
    }
    // Branch-free zero/nonzero select over lcmp results.
    Probe sel = emitProbe("selectNonzero", NOOP, new int[0], new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class, long.class),
        cb -> {
          cb.lload(0);
          cb.lload(2);
          cb.lcmp();
          CompareFamily.selectNonzero(cb);
          cb.lreturn();
        });
    check("positive-select-nonzero-branchfree", countBranch(sel.bytes(), "op") == 0,
        "selectNonzero carries a branch");
    boolean selOk = true;
    for (long[] pair : new long[][] {{3L, 3L}, {3L, 4L}, {Long.MIN_VALUE, Long.MAX_VALUE},
        {0L, 0L}, {-1L, 1L}}) {
      selOk &= (long) sel.handle().invoke(pair[0], pair[1]) == (pair[0] == pair[1] ? 0L : 1L);
    }
    check("positive-select-nonzero-values", selOk, "selectNonzero value drift");
    pinBudget("selectNonzero", sel.bytes(), "op");
    // Unsigned Char# relations plus ord# identity.
    long[] chars = {0L, 1L, 0x41L, 0xFFL, 0x100L, 0xFFFFL, 0x10FFFFL, 0xFFFFFFFFL};
    String[] crels = {"eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#"};
    for (String rel : crels) {
      Probe p = emitWord2(rel, emitterOf(rel));
      pinBudget("char-" + rel.replace("#", ""), p.bytes(), "op");
      boolean ok = true;
      for (long a : chars) {
        for (long b : chars) {
          int c = Long.compareUnsigned(a, b);
          boolean want =
              switch (rel) {
                case "eqChar#" -> c == 0;
                case "neChar#" -> c != 0;
                case "ltChar#" -> c < 0;
                case "leChar#" -> c <= 0;
                case "gtChar#" -> c > 0;
                case "geChar#" -> c >= 0;
                default -> throw new AssertionError(rel);
              };
          ok &= (long) p.handle().invoke(a, b) == (want ? 1L : 0L);
        }
      }
      check("positive-" + rel.replace("#", ""), ok, rel + " grid drift");
    }
    // Unsigned order pin: 0xFFFFFFFFL sorts above 0x41L (a signed Java
    // comparison would invert this pair).
    check("positive-char-unsigned-order",
        (long) emitWord2("ltChar#", emitterOf("ltChar#")).handle().invoke(0x41L, 0xFFFFFFFFL)
            == 1L,
        "char lane is not unsigned order");
    Probe ord = emitWord1("ord#", emitterOf("ord#"));
    pinBudget("ord", ord.bytes(), "op");
    boolean ordOk = true;
    for (long c : chars) {
      ordOk &= (long) ord.handle().invoke(c) == c;
    }
    check("positive-ord-identity", ordOk, "ord# identity drift");
  }

  private static void positiveBulkDelay() throws Throwable {
    // Bulk: relocated-slot fill stub through the integrated RTS entry
    // (BulkFillCheck owns the shape pins; this leg executes the B3 emitter).
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.AllocB3BulkStub"),
        clb -> {
          clb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
          clb.withMethodBody("fill",
              MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
                  ConstantDescs.CD_long, ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.lload(1);
                cb.lstore(9);
                cb.lload(3);
                cb.lstore(13);
                emitterOf("setAddrRange#").emit(cb, new int[] {7, 9, 13}, new int[0]);
                cb.return_();
              });
        });
    require(ClassFile.of().verify(bytes).isEmpty(), "bulk stub classfile verification failed");
    try {
      Loader.check("ghcjvm/compiler/AllocB3BulkStub", "ghcjvm/compiler/AllocB3BulkStub", bytes);
      check("positive-bulk-loader-check", true, "");
    } catch (Loader.Rejected rej) {
      check("positive-bulk-loader-check", false, String.valueOf(rej));
    }
    check("positive-bulk-one-set-range",
        countInvoke(bytes, "fill", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/Addr", "setRange") == 1,
        "bulk stub call drift");
    pinBudget("bulk-fill", bytes, "fill");
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle fill = lookup.findStatic(lookup.lookupClass(), "fill",
        MethodType.methodType(void.class, Object.class, long.class, long.class));
    try (ghcjvm.rts.NativeSegment seg = new ghcjvm.rts.NativeSegment(16)) {
      fill.invokeExact((Object) seg.addr(0), 16L, 0x41L);
      boolean all = true;
      for (int i = 0; i < 16; i++) {
        all &= seg.getByte(i) == (byte) 0x41;
      }
      check("positive-bulk-fills-range", all, "bulk fill drift");
      fill.invokeExact((Object) seg.addr(4), 4L, 0x1ABL);
      check("positive-bulk-low8",
          seg.getByte(4) == (byte) 0xAB && seg.getByte(3) == (byte) 0x41, "low-8 drift");
      fill.invokeExact((Object) seg.addr(16), 0L, 0xFFL);
      check("positive-bulk-zero-len-noop", seg.getByte(15) == (byte) 0x41, "zero-len wrote");
    }
    // Delay: the blocking lowering lives in the handler; the Spec emitter
    // owns refusal (MF17-4 precedent), pinned exactly here.
    check("positive-delay-handlers-delay",
        new DelayFamily().handlers().containsKey("delay#"), "delay# handler missing");
  }

  // ---------------------------------------------------------- JSTG builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ordinal) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ordinal);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);

  private static Bind intBinop(String name, String op) {
    Binder a = new Binder(lid("a", 0), List.of(Rep.INT), false);
    Binder b = new Binder(lid("b", 1), List.of(Rep.INT), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        List.of(new VarArg(a.id()), new VarArg(b.id())), Primops.spec(op).resultReps(), null);
    return new Bind(new Binder(gid("u", "AllocB3", name), List.of(Rep.INT, Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.of(a, b), body,
            Primops.spec(op).resultReps(), false));
  }

  private static Bind charBinop(String name, String op) {
    Binder a = new Binder(lid("a", 0), List.of(Rep.WORD), false);
    Binder b = new Binder(lid("b", 1), List.of(Rep.WORD), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        List.of(new VarArg(a.id()), new VarArg(b.id())), Primops.spec(op).resultReps(), null);
    return new Bind(new Binder(gid("u", "AllocB3", name), List.of(Rep.WORD, Rep.WORD), true),
        new Closure("reentrant", "none", List.of(), List.of(a, b), body,
            Primops.spec(op).resultReps(), false));
  }

  private static Bind charUnop(String name, String op) {
    Binder a = new Binder(lid("a", 0), List.of(Rep.WORD), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        List.of(new VarArg(a.id())), Primops.spec(op).resultReps(), null);
    return new Bind(new Binder(gid("u", "AllocB3", name), List.of(Rep.WORD), true),
        new Closure("reentrant", "none", List.of(), List.of(a), body,
            Primops.spec(op).resultReps(), false));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(String module, List<Bind> binds) throws Exception {
    Doc doc = new Doc("u", module, List.of(), new ArrayList<Item>(List.of(new BindGroup(false, binds))),
        Map.of(), Map.of(), Map.of(), new Interface("00".repeat(32), Map.of()));
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static Fiber runWith(Info info, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    int refResults = 0;
    for (String rep : resultReps) {
      if (!rep.equals("int")) {
        refResults++;
      }
    }
    f.pushInfo(refResults == 0
        ? ghcjvm.rts.Stop.frame(1, 0)
        : ghcjvm.rts.Stop.frame(0, refResults));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault="
          + f.faultMessage() + " next=" + f.next + " depth=" + f.directDepth);
    }
    return f;
  }

  private static Info[] linkTwo(Compiled c, String mod, String n1, int a1, List<String> ar1,
      List<String> rr1, String mod2, String n2, int a2, List<String> ar2, List<String> rr2)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    Linker linker = new Linker(files);
    return linker.linkUnion(mod, n1, a1, ar1, rr1, mod2, n2, a2, ar2, rr2);
  }

  private static void positiveModule() throws Exception {
    List<Bind> binds =
        List.of(intBinop("eq2", "==#"), intBinop("ne2", "/=#"), charBinop("charEq", "eqChar#"),
            charUnop("ordId", "ord#"));
    Compiled c = compileDoc("AllocB3", binds);
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("positive-module-loader-check", true, "");
    } catch (Loader.Rejected rej) {
      check("positive-module-loader-check", false, String.valueOf(rej));
    }
    boolean budgetOk = true;
    for (MethodModel m : ClassFile.of().parse(c.bytes()).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      int size = HotMethodOutliner.codeBytes(c.bytes(), m.methodName().stringValue());
      System.out.println("alloc-b3-bytecode module." + m.methodName().stringValue() + "=" + size
          + "B");
      if (size > FREQ_INLINE_SIZE) {
        budgetOk = false;
      }
    }
    check("positive-module-budget", budgetOk, "generated method over FreqInlineSize");
    Info[] intFns = linkTwo(c, "AllocB3", "eq2", 2, List.of("int", "int"), List.of("int"),
        "AllocB3", "ne2", 2, List.of("int", "int"), List.of("int"));
    Fiber e1 = runWith(intFns[0], List.of("int"), new long[] {3L, 3L}, new Object[0], 1 << 16, 512);
    check("positive-module-eq-true", e1.w[0] == 1L, "eq2(3,3)=" + e1.w[0]);
    Fiber e2 = runWith(intFns[0], List.of("int"), new long[] {3L, 4L}, new Object[0], 1 << 16, 512);
    check("positive-module-eq-false", e2.w[0] == 0L, "eq2(3,4)=" + e2.w[0]);
    Fiber n1 = runWith(intFns[1], List.of("int"), new long[] {Long.MIN_VALUE, Long.MAX_VALUE},
        new Object[0], 1 << 16, 512);
    check("positive-module-ne-edges", n1.w[0] == 1L, "ne2(MIN,MAX)=" + n1.w[0]);
    Info[] charFns = linkTwo(c, "AllocB3", "charEq", 2, List.of("word", "word"), List.of("int"),
        "AllocB3", "ordId", 1, List.of("word"), List.of("int"));
    Fiber ce = runWith(charFns[0], List.of("int"), new long[] {0x41L, 0x41L}, new Object[0],
        1 << 16, 512);
    check("positive-module-chareq-true", ce.w[0] == 1L, "charEq(A,A)=" + ce.w[0]);
    Fiber ce2 = runWith(charFns[0], List.of("int"), new long[] {0x41L, 0xFFFFFFFFL}, new Object[0],
        1 << 16, 512);
    check("positive-module-chareq-unsigned", ce2.w[0] == 0L, "charEq(A,0xFFFFFFFF)=" + ce2.w[0]);
    Fiber oi = runWith(charFns[1], List.of("int"), new long[] {0x10FFFFL}, new Object[0], 1 << 16,
        512);
    check("positive-module-ord", oi.w[0] == 0x10FFFFL, "ordId=" + oi.w[0]);
  }

  // ---------------------------------------------------------- negative (-)

  private static void negativeRefusals() throws Throwable {
    // The blocking delay# emitter refuses; the handler owns emission.
    boolean delayRefused = false;
    try {
      emitterOf("delay#").emit(null, new int[0], new int[0]);
    } catch (IllegalStateException expected) {
      delayRefused = "blocking delay primop must be emitted by Codegen"
          .equals(expected.getMessage());
    }
    check("negative-delay-refuses", delayRefused, "delay# emitter did not refuse exactly");
    // Phantom primops resolve to null.
    check("negative-phantom", Primops.specOrNull("noSuchAllocPrimop#") == null,
        "phantom primop resolved");
    // Null carrier fails closed through the emitted checkcast/call.
    Probe hRead = emitArrayRead();
    boolean nullRefused = false;
    try {
      hRead.handle().invoke((Object) null, 0L);
    } catch (NullPointerException expected) {
      nullRefused = true;
    }
    check("negative-array-null-carrier", nullRefused, "null carrier admitted");
    // Wrong carrier fails closed at the emitted checkcast.
    boolean carrierRefused = false;
    try {
      hRead.handle().invoke((Object) Integer.valueOf(7), 0L);
    } catch (ClassCastException expected) {
      carrierRefused = true;
    }
    check("negative-array-wrong-carrier", carrierRefused, "wrong carrier admitted");
    Probe hIndex = emitBaIndex("indexIntArray#", emitterOf("indexIntArray#"));
    boolean baCarrierRefused = false;
    try {
      hIndex.handle().invoke((Object) Integer.valueOf(7), 0L);
    } catch (ClassCastException expected) {
      baCarrierRefused = true;
    }
    check("negative-bytearray-wrong-carrier", baCarrierRefused, "wrong carrier admitted");
    // Out-of-bounds index fails closed via the RTS bounds check.
    Probe hNew = emitArrayNew();
    HsArray arr = (HsArray) hNew.handle().invoke(2L, (Object) "q");
    boolean oobRefused = false;
    try {
      hRead.handle().invoke((Object) arr, 99L);
    } catch (IndexOutOfBoundsException expected) {
      oobRefused = true;
    }
    check("negative-array-oob", oobRefused, "out-of-bounds read admitted");
  }
}
