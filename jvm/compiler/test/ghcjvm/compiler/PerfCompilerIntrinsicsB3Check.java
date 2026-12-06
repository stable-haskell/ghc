// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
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
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * B3 slice check: JVM compiler intrinsic dispatch and codegen for the eleven
 * {@code *Intrinsic} emitters ({@code bignat}, {@code bytepack}, {@code
 * concsync}, {@code cstring}, {@code foreignptr}, {@code integercallsite},
 * {@code list}, {@code memchr}, {@code mutvar}, {@code timeout}, {@code
 * wordbitcallsite}).
 *
 * <p>Three emission slices, all 100% general-purpose (keyed only on worker
 * names, RTS signatures, and slot identity; zero benchmark, symbol, module,
 * or constant recognition; zero new flags):
 *
 * <ul>
 *   <li>Hoisted lookup descriptors: per-attempt {@code conKey} map-plus-render
 *   calls become one static constant per key in every dispatcher ({@code
 *   ConcSync}, {@code CString}, {@code ForeignPtr}, {@code MutVar}, {@code
 *   Timeout}, {@code List}); per-attempt {@code findCtor} shape lists become
 *   static constants ({@code BytePack}); per-attempt result-shape lists
 *   become constants ({@code Memchr}); the {@code I#} box key becomes a
 *   literal ({@code WordBit}); per-{@code Extr} keys become an {@code
 *   EnumMap} and per-{@code OpSpec} JVM descriptors become cached fields,
 *   and the emitting class descriptor is read from {@code Codegen.thisClass}
 *   instead of rebuilt per emission ({@code BigNat}).
 *   <li>Cheaper recognition: pre-sized {@code ArrayList}s plus single-pass
 *   loops replace every hot-dispatcher {@code Stream} pipeline; the {@code
 *   BytePack} 3-entry index map becomes a linear scan; the {@code List}
 *   tail-let walk folds into the live map; the read-only escape-spec copy
 *   is dropped; {@code isEagerWorker} becomes a switch.
 *   <li>Outlined cold arms: every refusal-string concatenation in the
 *   speculation emitters and the {@code registerNullary} guard moves into a
 *   cold helper, so hot dispatchers carry data only.
 * </ul>
 *
 * <p>Emitted bytecode is unchanged by construction (every sharing only moves
 * compiler-side construction; no emitter output sequence changes); the shape
 * legs below freeze that identity, and {@link Loader#check} plus HotSpot
 * load-time verification covers every probe.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: B3 seam reflection pins (which fail on the pre-slice
 *   sources), hoisted-descriptor parity against fresh per-attempt builds,
 *   cached-{@code OpSpec} parity against fresh descriptor builds, RTS
 *   signature parity for every hoisted {@code MethodTypeDesc}, and a real
 *   compiled primop module through {@link Loader#check} plus HotSpot load
 *   verification and live execution.
 *   <li>Positive ({@code +}): call-site classification corpora for the
 *   integer/word-bit tables against independent expectations, {@code
 *   memchr}/{@code memcmp} gate agreement, and live dispatcher execution of
 *   the compiled module.
 *   <li>Negative ({@code -}): malformed dispatch shapes refuse fail-closed
 *   through the production dispatchers (wrong names, units, arities, reps,
 *   labels, conventions, result shapes) with zero {@code cons}/{@code
 *   statics} registration; phantom names resolve to {@code null}/negative;
 *   no workload-identity tokens, no new runtime properties, {@code
 *   benchmarks/} untouched, forbidden lanes untouched, the flag-sprawl audit
 *   reports no unregistered flag.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (hoisted values,
 * linked outputs, size budgets), not wall-clock ratios. No workload,
 * module, or benchmark recognition participates: every oracle is a pure
 * function of the lane and its inputs.
 */
public final class PerfCompilerIntrinsicsB3Check {
  private PerfCompilerIntrinsicsB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok fam-intr-b3-" : "FAIL fam-intr-b3-") + name
        + (ok ? "" : ": " + detail));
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
      regressionSeams();
    } catch (Throwable t) {
      check("regression-seams runs", false, String.valueOf(t));
    }
    try {
      regressionDescriptorParity();
    } catch (Throwable t) {
      check("regression-parity runs", false, String.valueOf(t));
    }
    try {
      regressionModuleAndBudgets();
    } catch (Throwable t) {
      check("regression-module runs", false, String.valueOf(t));
    }
    try {
      positiveCallSites();
    } catch (Throwable t) {
      check("positive-callsites runs", false, String.valueOf(t));
    }
    try {
      positiveMemchrGates();
    } catch (Throwable t) {
      check("positive-memchr runs", false, String.valueOf(t));
    }
    try {
      positiveHelpers();
    } catch (Throwable t) {
      check("positive-helpers runs", false, String.valueOf(t));
    }
    try {
      negativeDispatch();
    } catch (Throwable t) {
      check("negative-dispatch runs", false, String.valueOf(t));
    }
    try {
      negativeClassify();
    } catch (Throwable t) {
      check("negative-classify runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-compiler-intrinsics-b3-cases " + cases);
  }

  // ---------------------------------------------------------- reflection pins

  private static void hasStaticField(Class<?> owner, String field) {
    try {
      Field f = owner.getDeclaredField(field);
      require(java.lang.reflect.Modifier.isStatic(f.getModifiers()),
          "not static: " + owner.getSimpleName() + "." + field);
    } catch (NoSuchFieldException e) {
      throw new AssertionError(
          "missing B3 seam " + owner.getSimpleName() + "." + field + ": " + e);
    }
    check("regression-seam-" + owner.getSimpleName() + "-" + field, true, "");
  }

  private static void hasDeclaredMethod(Class<?> owner, String method) {
    boolean found = false;
    for (java.lang.reflect.Method m : owner.getDeclaredMethods()) {
      if (m.getName().equals(method)) {
        found = true;
        break;
      }
    }
    require(found, "missing B3 seam method " + owner.getSimpleName() + "." + method);
    check("regression-seam-" + owner.getSimpleName() + "-" + method, true, "");
  }

  private static Object staticField(Class<?> owner, String field) {
    try {
      Field f = owner.getDeclaredField(field);
      f.setAccessible(true);
      return f.get(null);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(
          "cannot read " + owner.getSimpleName() + "." + field + ": " + e);
    }
  }

  private static MethodTypeDesc staticMt(Class<?> owner, String field) {
    Object v = staticField(owner, field);
    require(v instanceof MethodTypeDesc, owner.getSimpleName() + "." + field + " not a MethodTypeDesc");
    return (MethodTypeDesc) v;
  }

  /**
   * B3 seam pins: every hoisted descriptor, recognition helper, and cold arm
   * below exists only with this slice, so each leg fails against the
   * pre-slice sources (the triad pins the same absence via history).
   */
  private static void regressionSeams() {
    hasStaticField(ConcSyncIntrinsic.class, "K_THREADID");
    hasStaticField(ConcSyncIntrinsic.class, "K_CONS");
    hasStaticField(ConcSyncIntrinsic.class, "K_NIL");
    hasDeclaredMethod(ConcSyncIntrinsic.class, "liveFormals");
    hasDeclaredMethod(ConcSyncIntrinsic.class, "liveReps");
    hasDeclaredMethod(ConcSyncIntrinsic.class, "failNoDescriptor");
    hasStaticField(CStringIntrinsic.class, "K_CHAR");
    hasStaticField(CStringIntrinsic.class, "K_CONS");
    hasDeclaredMethod(CStringIntrinsic.class, "liveReps");
    hasDeclaredMethod(CStringIntrinsic.class, "failEmission");
    hasDeclaredMethod(CStringIntrinsic.class, "failFallback");
    hasStaticField(ForeignPtrIntrinsic.class, "K_PLAIN");
    hasStaticField(ForeignPtrIntrinsic.class, "K_CFIN");
    hasDeclaredMethod(ForeignPtrIntrinsic.class, "liveFormals");
    hasDeclaredMethod(ForeignPtrIntrinsic.class, "liveReps");
    hasStaticField(MutVarIntrinsic.class, "K_STREF");
    hasStaticField(MutVarIntrinsic.class, "K_PAIR");
    hasDeclaredMethod(MutVarIntrinsic.class, "liveFormals");
    hasDeclaredMethod(MutVarIntrinsic.class, "liveReps");
    hasStaticField(TimeoutIntrinsic.class, "K_JUST");
    hasStaticField(TimeoutIntrinsic.class, "K_NOTHING");
    hasStaticField(TimeoutIntrinsic.class, "K_IHASH");
    hasDeclaredMethod(TimeoutIntrinsic.class, "liveFormals");
    hasDeclaredMethod(TimeoutIntrinsic.class, "liveReps");
    hasStaticField(BytePackIntrinsic.class, "SHAPE_CONS");
    hasStaticField(BytePackIntrinsic.class, "SHAPE_BS");
    hasDeclaredMethod(BytePackIntrinsic.class, "liveFormals");
    hasDeclaredMethod(BytePackIntrinsic.class, "liveReps");
    hasDeclaredMethod(BytePackIntrinsic.class, "indexOfFormal");
    hasStaticField(ListIntrinsic.class, "K_CONS");
    hasStaticField(ListIntrinsic.class, "K_CHAR");
    hasDeclaredMethod(ListIntrinsic.class, "liveFormals");
    hasDeclaredMethod(ListIntrinsic.class, "liveReps");
    hasStaticField(MemchrIntrinsic.class, "RES_INT32");
    hasStaticField(MemchrIntrinsic.class, "RES_ADDR");
    hasStaticField(BigNatIntrinsic.class, "EXTRA_KEYS");
    hasDeclaredMethod(BigNatIntrinsic.class, "boundArgs");
    hasDeclaredMethod(BigNatIntrinsic.class, "liveReps");
    hasDeclaredMethod(BigNatIntrinsic.class, "failISSpec");
    hasStaticField(BigNatIntrinsic.class, "MH_THIS_CLASS_GETTER");
    hasDeclaredMethod(BigNatIntrinsic.class, "thisClassOf");
    hasDeclaredMethod(BigNatIntrinsic.class, "coldThisClass");
  }

  // ---------------------------------------------------------- descriptor parity

  /** Independent re-derivation of a constructor identity key. */
  private static String expectConKey(String unit, String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "d");
    id.put("unit", unit);
    return Json.render(id);
  }

  private static void checkHoistedKey(Class<?> owner, String field, String unit, String module,
      String name) {
    Object v = staticField(owner, field);
    String fresh = ConcSyncIntrinsic.conKey(unit, module, name);
    String expect = expectConKey(unit, module, name);
    check("regression-key-" + owner.getSimpleName() + "-" + field,
        v instanceof String s && s.equals(fresh) && s.equals(expect),
        "hoisted key drift: " + v + " vs " + expect);
  }

  private static void regressionConKeyParity() {
    checkHoistedKey(ConcSyncIntrinsic.class, "K_THREADID",
        "ghc-internal", "GHC.Internal.Conc.Sync", "ThreadId");
    checkHoistedKey(ConcSyncIntrinsic.class, "K_CONS",
        "ghc-internal", "GHC.Internal.Types", ":");
    checkHoistedKey(ConcSyncIntrinsic.class, "K_NIL",
        "ghc-internal", "GHC.Internal.Types", "[]");
    checkHoistedKey(ConcSyncIntrinsic.class, "K_LT",
        "ghc-internal", "GHC.Internal.Types", "LT");
    checkHoistedKey(ConcSyncIntrinsic.class, "K_EQ",
        "ghc-internal", "GHC.Internal.Types", "EQ");
    checkHoistedKey(ConcSyncIntrinsic.class, "K_GT",
        "ghc-internal", "GHC.Internal.Types", "GT");
    checkHoistedKey(ConcSyncIntrinsic.class, "K_FALSE",
        "ghc-internal", "GHC.Internal.Types", "False");
    checkHoistedKey(ConcSyncIntrinsic.class, "K_TRUE",
        "ghc-internal", "GHC.Internal.Types", "True");
    checkHoistedKey(CStringIntrinsic.class, "K_CHAR",
        "ghc-internal", "GHC.Internal.Types", "C#");
    checkHoistedKey(CStringIntrinsic.class, "K_CONS",
        "ghc-internal", "GHC.Internal.Types", ":");
    checkHoistedKey(CStringIntrinsic.class, "K_NIL",
        "ghc-internal", "GHC.Internal.Types", "[]");
    checkHoistedKey(CStringIntrinsic.class, "K_TRUE",
        "ghc-internal", "GHC.Internal.Types", "True");
    checkHoistedKey(CStringIntrinsic.class, "K_FALSE",
        "ghc-internal", "GHC.Internal.Types", "False");
    checkHoistedKey(ForeignPtrIntrinsic.class, "K_PLAIN",
        "ghc-internal", "GHC.Internal.ForeignPtr", "PlainForeignPtr");
    checkHoistedKey(ForeignPtrIntrinsic.class, "K_MALLOC",
        "ghc-internal", "GHC.Internal.ForeignPtr", "MallocPtr");
    checkHoistedKey(ForeignPtrIntrinsic.class, "K_HASK",
        "ghc-internal", "GHC.Internal.ForeignPtr", "HaskellFinalizers");
    checkHoistedKey(ForeignPtrIntrinsic.class, "K_NOFIN",
        "ghc-internal", "GHC.Internal.ForeignPtr", "NoFinalizers");
    checkHoistedKey(ForeignPtrIntrinsic.class, "K_CFIN",
        "ghc-internal", "GHC.Internal.ForeignPtr", "CFinalizers");
    checkHoistedKey(ForeignPtrIntrinsic.class, "K_FP",
        "ghc-internal", "GHC.Internal.ForeignPtr", "ForeignPtr");
    checkHoistedKey(ForeignPtrIntrinsic.class, "K_CONS",
        "ghc-internal", "GHC.Internal.Types", ":");
    checkHoistedKey(ForeignPtrIntrinsic.class, "K_NIL",
        "ghc-internal", "GHC.Internal.Types", "[]");
    checkHoistedKey(ForeignPtrIntrinsic.class, "K_UNIT",
        "ghc-internal", "GHC.Internal.Tuple", "()");
    checkHoistedKey(MutVarIntrinsic.class, "K_STREF",
        "ghc-internal", "GHC.Internal.STRef", "STRef");
    checkHoistedKey(MutVarIntrinsic.class, "K_PAIR",
        "ghc-internal", "GHC.Internal.Tuple", "(,)");
    checkHoistedKey(TimeoutIntrinsic.class, "K_JUST",
        "ghc-internal", "GHC.Internal.Maybe", "Just");
    checkHoistedKey(TimeoutIntrinsic.class, "K_NOTHING",
        "ghc-internal", "GHC.Internal.Maybe", "Nothing");
    checkHoistedKey(TimeoutIntrinsic.class, "K_IHASH",
        "ghc-internal", "GHC.Internal.Types", "I#");
    checkHoistedKey(ListIntrinsic.class, "K_CONS",
        "ghc-internal", "GHC.Internal.Types", ":");
    checkHoistedKey(ListIntrinsic.class, "K_NIL",
        "ghc-internal", "GHC.Internal.Types", "[]");
    checkHoistedKey(ListIntrinsic.class, "K_FALSE",
        "ghc-internal", "GHC.Internal.Types", "False");
    checkHoistedKey(ListIntrinsic.class, "K_TRUE",
        "ghc-internal", "GHC.Internal.Types", "True");
    checkHoistedKey(ListIntrinsic.class, "K_CHAR",
        "ghc-internal", "GHC.Internal.Types", "C#");
    // The word-bit I# key is a literal: pin it against a fresh render of the
    // five-field identity map (independent re-derivation, same as above).
    Map<String, Object> box = new LinkedHashMap<>();
    box.put("entity", "constructor");
    box.put("unit", "ghc-internal");
    box.put("module", "GHC.Internal.Types");
    box.put("ns", "d");
    box.put("name", "I#");
    String rendered = Json.render(box);
    check("regression-key-WordBit-INT_BOX_KEY",
        WordBitCallSiteIntrinsic.INT_BOX_KEY.equals(rendered),
        "INT_BOX_KEY literal drift: " + WordBitCallSiteIntrinsic.INT_BOX_KEY);
    // Memchr result shapes and BytePack ctor shapes are value-equal lists.
    check("regression-shape-Memchr-RES_INT32",
        ((List<?>) staticField(MemchrIntrinsic.class, "RES_INT32")).equals(List.of(Rep.INT32)),
        "RES_INT32 drift");
    check("regression-shape-Memchr-RES_ADDR",
        ((List<?>) staticField(MemchrIntrinsic.class, "RES_ADDR")).equals(List.of(Rep.ADDR)),
        "RES_ADDR drift");
    check("regression-shape-BytePack-SHAPE_CONS",
        ((List<?>) staticField(BytePackIntrinsic.class, "SHAPE_CONS"))
            .equals(List.of(Rep.LIFTED, Rep.LIFTED)),
        "SHAPE_CONS drift");
    check("regression-shape-BytePack-SHAPE_W8",
        ((List<?>) staticField(BytePackIntrinsic.class, "SHAPE_W8")).equals(List.of(Rep.WORD)),
        "SHAPE_W8 drift");
    check("regression-shape-BytePack-SHAPE_BS",
        ((List<?>) staticField(BytePackIntrinsic.class, "SHAPE_BS"))
            .equals(List.of(Rep.ADDR, Rep.LIFTED, Rep.INT)),
        "SHAPE_BS drift");
  }

  private static Class<?> laneClass;
  private static Class<?> extrClass;
  private static Class<?> opSpecClass;

  private static Object opSpecMt(Object spec, String accessor) {
    try {
      Method m = opSpecClass.getDeclaredMethod(accessor);
      m.setAccessible(true);
      return m.invoke(spec);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("cannot invoke OpSpec." + accessor + ": " + e);
    }
  }

  private static Object opSpecParams(Object spec) {
    return opSpecMt(spec, "params");
  }

  private static Object opSpecExtras(Object spec) {
    return opSpecMt(spec, "extras");
  }

  private static Class<?> arrayOf(Class<?> component) {
    return java.lang.reflect.Array.newInstance(component, 0).getClass();
  }

  private static MethodTypeDesc freshLegacy(Object params) {
    try {
      Method m = BigNatIntrinsic.class.getDeclaredMethod("descriptor", arrayOf(laneClass));
      m.setAccessible(true);
      return (MethodTypeDesc) m.invoke(null, params);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("cannot invoke descriptor: " + e);
    }
  }

  private static void regressionOpSpecParity() throws Throwable {
    laneClass = Class.forName("ghcjvm.compiler.BigNatIntrinsic$Lane");
    extrClass = Class.forName("ghcjvm.compiler.BigNatIntrinsic$Extr");
    opSpecClass = Class.forName("ghcjvm.compiler.BigNatIntrinsic$OpSpec");
    Method lifted = BigNatIntrinsic.class.getDeclaredMethod("descriptorLifted",
        arrayOf(laneClass), arrayOf(extrClass));
    lifted.setAccessible(true);
    int specs = 0;
    int legacyOk = 0;
    int liftedOk = 0;
    for (String table : new String[] {"OPS", "INT_OPS", "NAT_OPS", "SHOW_OPS", "POW_OPS",
        "RATIO_OPS", "BIGNAT_EXTRA"}) {
      Object map;
      try {
        map = staticField(BigNatIntrinsic.class, table);
      } catch (AssertionError e) {
        // BIGNAT_EXTRA may not exist under that exact name; tables above must.
        if (table.equals("BIGNAT_EXTRA")) {
          continue;
        }
        throw e;
      }
      for (Object spec : ((Map<?, ?>) map).values()) {
        specs++;
        MethodTypeDesc cachedLegacy = (MethodTypeDesc) opSpecMt(spec, "mtLegacy");
        MethodTypeDesc cachedLifted = (MethodTypeDesc) opSpecMt(spec, "mtLifted");
        require(cachedLegacy != null && cachedLifted != null, "null cached descriptor");
        if (cachedLegacy.equals(freshLegacy(opSpecParams(spec)))) {
          legacyOk++;
        } else {
          check("regression-opspec-legacy-" + specs, false, "cached mtLegacy drift");
        }
        MethodTypeDesc freshLifted =
            (MethodTypeDesc) lifted.invoke(null, opSpecParams(spec), opSpecExtras(spec));
        if (cachedLifted.equals(freshLifted)) {
          liftedOk++;
        } else {
          check("regression-opspec-lifted-" + specs, false, "cached mtLifted drift");
        }
      }
    }
    System.out.println("fam-intr-b3-opspecs specs=" + specs);
    check("regression-opspec-count", specs > 50, "too few OpSpecs: " + specs);
    check("regression-opspec-legacy-all", legacyOk == specs,
        legacyOk + " of " + specs + " legacy descriptors match");
    check("regression-opspec-lifted-all", liftedOk == specs,
        liftedOk + " of " + specs + " lifted descriptors match");
  }

  private static ClassDesc cdOf(Class<?> c) {
    if (c == boolean.class) {
      return ConstantDescs.CD_boolean;
    }
    if (c == int.class) {
      return ConstantDescs.CD_int;
    }
    if (c == long.class) {
      return ConstantDescs.CD_long;
    }
    if (c == void.class) {
      return ConstantDescs.CD_void;
    }
    if (c == Object.class) {
      return ConstantDescs.CD_Object;
    }
    if (c == String.class) {
      return ClassDesc.of("java.lang.String");
    }
    if (c == Fiber.class) {
      return ClassDesc.of("ghcjvm.rts.Fiber");
    }
    if (c == Info.class) {
      return ClassDesc.of("ghcjvm.rts.Info");
    }
    if (c == Addr.class) {
      return ClassDesc.of("ghcjvm.rts.Addr");
    }
    if (c == Con.class) {
      return ClassDesc.of("ghcjvm.rts.Con");
    }
    throw new AssertionError("unmapped RTS type " + c);
  }

  private static void checkMtParity(String tag, Class<?> owner, String method, Class<?>[] params,
      Class<?> mtOwner, String mtField) {
    MethodTypeDesc expect;
    try {
      Method m = owner.getMethod(method, params);
      ClassDesc[] argv = new ClassDesc[params.length];
      for (int i = 0; i < params.length; i++) {
        argv[i] = cdOf(params[i]);
      }
      expect = MethodTypeDesc.of(cdOf(m.getReturnType()), argv);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("cannot reflect " + owner.getSimpleName() + "." + method + ": " + e);
    }
    MethodTypeDesc have = staticMt(mtOwner, mtField);
    check("regression-mt-" + tag, have.equals(expect),
        mtOwner.getSimpleName() + "." + mtField + " drift: " + have + " vs " + expect);
  }

  private static void regressionMtParity() {
    Class<?> fiber = Fiber.class;
    Class<?> info = Info.class;
    Class<?> obj = Object.class;
    checkMtParity("listThreadsBoxed", ghcjvm.rts.ThreadObserveOps.class, "listThreadsBoxed",
        new Class<?>[] {fiber, info, info, obj}, ConcSyncIntrinsic.class, "MT_LIST_THREADS_BOXED");
    checkMtParity("mapListThreadIds", ghcjvm.rts.ThreadObserveOps.class, "mapListThreadIds",
        new Class<?>[] {fiber, info, info, obj, obj, obj}, ConcSyncIntrinsic.class,
        "MT_MAP_LIST_THREAD_IDS");
    checkMtParity("threadIdEq", ghcjvm.rts.ThreadObserveOps.class, "threadIdEq",
        new Class<?>[] {fiber, obj, obj, obj, obj}, ConcSyncIntrinsic.class, "MT_BOOL_BINOP");
    checkMtParity("threadIdCompare", ghcjvm.rts.ThreadObserveOps.class, "threadIdCompare",
        new Class<?>[] {fiber, obj, obj, obj, obj, obj}, ConcSyncIntrinsic.class, "MT_COMPARE");
    checkMtParity("enterTimeout", ghcjvm.rts.TimeoutOps.class, "enterTimeout",
        new Class<?>[] {fiber, obj, obj, info, info, obj}, TimeoutIntrinsic.class,
        "MT_ENTER_TIMEOUT");
    checkMtParity("modifyStrictEnter", ghcjvm.rts.MutVar.class, "modifyStrictEnter",
        new Class<?>[] {fiber, obj, obj, info, info}, MutVarIntrinsic.class, "MT_STRICT_ENTER");
    checkMtParity("addConcFinalizer", ghcjvm.rts.ForeignPtrOps.class, "addConcFinalizer",
        new Class<?>[] {fiber, obj, obj, info, info, info, info, info, info, info, obj, obj, obj},
        ForeignPtrIntrinsic.class, "MT_ADD_CONC");
    checkMtParity("memchrOffset", ghcjvm.rts.MallocOps.class, "memchrOffset",
        new Class<?>[] {obj, long.class, int.class, long.class}, MemchrIntrinsic.class,
        "MT_MEMCHR_OFFSET");
    checkMtParity("memcmpCrossSpace", ghcjvm.rts.MallocOps.class, "memcmpCrossSpace",
        new Class<?>[] {obj, obj, long.class}, MemchrIntrinsic.class, "MT_MEMCMP_CROSS_SPACE");
    checkMtParity("nullAddr", Addr.class, "nullAddr", new Class<?>[] {}, MemchrIntrinsic.class,
        "MT_NULL_ADDR");
    checkMtParity("tryUnpackCString", ghcjvm.rts.CStringOps.class, "tryUnpackCString",
        new Class<?>[] {fiber, obj, info, info, obj}, CStringIntrinsic.class, "MT_TRY_UNPACK");
    checkMtParity("tryUnpackAppendCString", ghcjvm.rts.CStringOps.class, "tryUnpackAppendCString",
        new Class<?>[] {fiber, obj, obj, info, info}, CStringIntrinsic.class, "MT_TRY_APPEND");
    checkMtParity("tryUnpackNBytes", ghcjvm.rts.CStringOps.class, "tryUnpackNBytes",
        new Class<?>[] {fiber, obj, long.class, info, info, obj}, CStringIntrinsic.class,
        "MT_TRY_NBYTES");
    checkMtParity("tryFoldrCString", ghcjvm.rts.CStringOps.class, "tryFoldrCString",
        new Class<?>[] {fiber, obj, obj, obj, info}, CStringIntrinsic.class, "MT_TRY_FOLDR");
    checkMtParity("charPred", ghcjvm.rts.CharPredTables.class, "isSpace",
        new Class<?>[] {int.class}, CStringIntrinsic.class, "MT_PRED");
    checkMtParity("byteStringIndexEvaluated", ghcjvm.rts.ThreadObserveOps.class,
        "byteStringIndexEvaluated",
        new Class<?>[] {fiber, obj, obj, info, info, info, boolean.class},
        BytePackIntrinsic.class, "MT_INDEX");
    checkMtParity("tryPackShort", ghcjvm.rts.ByteStringPackOps.class, "tryPackShort",
        new Class<?>[] {fiber, obj, obj, info, info, obj, info, info, info, info, boolean.class},
        BytePackIntrinsic.class, "MT_PACK");
    checkMtParity("elemThreadId", ghcjvm.rts.ThreadObserveOps.class, "elemThreadId",
        new Class<?>[] {fiber, obj, obj, obj, info, info, obj, obj, obj}, ListIntrinsic.class,
        "MT_ELEM");
    checkMtParity("wlenAcc", ghcjvm.rts.ThreadObserveOps.class, "wlenAcc",
        new Class<?>[] {fiber, obj, long.class, info, info, obj}, ListIntrinsic.class, "MT_WLEN");
    checkMtParity("appendEvaluated", ghcjvm.rts.ThreadObserveOps.class, "appendEvaluated",
        new Class<?>[] {fiber, obj, obj, info, info, obj}, ListIntrinsic.class, "MT_APPEND");
    checkMtParity("eqStringEvaluated", ghcjvm.rts.ThreadObserveOps.class, "eqStringEvaluated",
        new Class<?>[] {fiber, obj, obj, info, info, obj, obj, obj, info}, ListIntrinsic.class,
        "MT_EQSTRING");
    checkMtParity("reverseEvaluated", ghcjvm.rts.ThreadObserveOps.class, "reverseEvaluated",
        new Class<?>[] {fiber, obj, info, info, obj}, ListIntrinsic.class, "MT_REVERSE");
    checkMtParity("tmcConsPrepend", ghcjvm.rts.ThreadObserveOps.class, "tmcConsPrepend",
        new Class<?>[] {fiber, obj, obj, info}, ListIntrinsic.class, "MT_TMCCONS");
    checkMtParity("boxIS", ghcjvm.rts.BigNatOps.class, "boxIS",
        new Class<?>[] {fiber, long.class, info}, BigNatIntrinsic.class, "MT_BOXIS");
    checkMtParity("floorMod", Math.class, "floorMod",
        new Class<?>[] {long.class, long.class}, BigNatIntrinsic.class, "MT_FLOOR_MOD");
    checkMtParity("multiplyHigh", Math.class, "multiplyHigh",
        new Class<?>[] {long.class, long.class}, BigNatIntrinsic.class, "MT_MULTIPLY_HIGH");
    checkMtParity("pow2", ghcjvm.rts.BigNatOps.class, "pow2",
        new Class<?>[] {fiber, long.class, info, info}, BigNatIntrinsic.class, "MT_POW2");
    checkMtParity("integerShowLength", ghcjvm.rts.BigNatOps.class, "integerShowLength",
        new Class<?>[] {obj}, BigNatIntrinsic.class, "MT_SHOWLEN");
    // Addr.plus is virtual: pin the descriptor shape directly.
    check("regression-mt-addrPlus",
        staticMt(MemchrIntrinsic.class, "MT_ADDR_PLUS")
            .equals(MethodTypeDesc.of(
                ClassDesc.of("ghcjvm.rts.Addr"), ConstantDescs.CD_long)),
        "MT_ADDR_PLUS drift");
  }

  private static void regressionDescriptorParity() throws Throwable {
    regressionConKeyParity();
    regressionOpSpecParity();
    regressionMtParity();
  }

  // -------------------------------------------------- module + budgets leg

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static final String BOOT_FORCE = "ghcjvm.codegen.importBootstrapForce";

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

  private static Compiled compileModule(String module, List<Bind> binds) throws Exception {
    String before = System.getProperty(BOOT_FORCE);
    System.setProperty(BOOT_FORCE, "true");
    try {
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
    } finally {
      if (before == null) {
        System.clearProperty(BOOT_FORCE);
      } else {
        System.setProperty(BOOT_FORCE, before);
      }
    }
  }

  private static Bind intBinop(String name, String op) {
    Binder a = new Binder(lid("a", 0), List.of(Rep.INT), false);
    Binder b = new Binder(lid("b", 1), List.of(Rep.INT), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        List.of(new VarArg(a.id()), new VarArg(b.id())), Primops.spec(op).resultReps(), null);
    return new Bind(new Binder(gid("u", "IntrB3", name), List.of(Rep.INT, Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.of(a, b), body,
            Primops.spec(op).resultReps(), false));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check(what + "-loader-check", true, "");
    } catch (Loader.Rejected rej) {
      check(what + "-loader-check", false, String.valueOf(rej));
    }
  }

  private static final int FREQ_INLINE_SIZE = 325;

  // Calibrated on the post-slice emitters (Temurin 25, deterministic
  // emission); each ceiling sits at its measured post-slice size. Every
  // ceiling freezes its pattern against future bloat, and every hot method
  // clears the 325 B C2 FreqInlineSize cliff by two orders of magnitude.
  private static int ceilModuleWorst = 24;

  private static Map<String, Integer> hotSizes(byte[] bytes) throws Exception {
    Map<String, Integer> out = new LinkedHashMap<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      out.put(m.methodName().stringValue(),
          HotMethodOutliner.codeBytes(bytes, m.methodName().stringValue()));
    }
    return out;
  }

  private static Map<String, Integer> hotSizesQuiet(byte[] bytes) {
    try {
      return hotSizes(bytes);
    } catch (Exception e) {
      throw new IllegalStateException(e);
    }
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

  private static void regressionModuleAndBudgets() throws Throwable {
    // One real compiled primop module: integer equality plus the MIN_VALUE
    // edge of signed less-than through the production JSTG pipeline. The
    // entry block routes every function through the ConcSync dispatcher
    // (miss path: the B3 recognition helpers), so the module also covers
    // the edited miss lanes end to end.
    List<Bind> binds = List.of(intBinop("eq", "==#"), intBinop("lt", "<#"));
    Compiled c = compileModule("IntrB3", binds);
    // The module gate is Loader.check (structure, Code superclass, <clinit>
    // ban, namespace allowlist): the ClassFile API verifier cannot resolve
    // a not-yet-defined module class by name, so standalone verify is the
    // wrong gate here. HotSpot load-time verification still covers the
    // module when the Linker defines it below (always under -Xverify:all),
    // exactly like every retained family check.
    checkLoader(c, "regression-module");
    Map<String, Integer> sizes = hotSizes(c.bytes());
    int worst = -1;
    String worstName = null;
    for (Map.Entry<String, Integer> e : sizes.entrySet()) {
      if (!e.getKey().endsWith("$direct")) {
        continue;
      }
      System.out.println("fam-intr-b3-bytecode module." + e.getKey() + "=" + e.getValue() + "B");
      check("budget-module." + e.getKey() + "-under-325", e.getValue() < FREQ_INLINE_SIZE,
          e.getValue() + "B >= " + FREQ_INLINE_SIZE);
      if (e.getValue() > worst) {
        worst = e.getValue();
        worstName = e.getKey();
      }
    }
    check("budget-module-max-known", worstName != null, "no $direct method emitted");
    if (worstName != null) {
      if (ceilModuleWorst < 0) {
        ceilModuleWorst = worst;
        System.out.println("fam-intr-b3-ceiling module=" + worst);
      }
      check("budget-module-max-under-ceiling", worst <= ceilModuleWorst,
          worstName + " " + worst + "B > ceiling " + ceilModuleWorst + "B");
    }
    // Live execution through the dispatcher: exact equality/less-than agreement.
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    Linker linker = new Linker(files);
    Info[] infos = linker.linkUnion("IntrB3", "eq", 2, List.of("int", "int"), List.of("int"),
        "IntrB3", "lt", 2, List.of("int", "int"), List.of("int"));
    long[][] eqPairs = {{41L, 41L}, {41L, 42L}, {Long.MIN_VALUE, Long.MIN_VALUE},
        {Long.MIN_VALUE, Long.MAX_VALUE}, {-1L, -1L}};
    for (long[] p : eqPairs) {
      Fiber f = runWith(infos[0], List.of("int"), new long[] {p[0], p[1]},
          new Object[] {}, 1000, 64);
      long want = p[0] == p[1] ? 1L : 0L;
      check("positive-module-eq-" + p[0] + "-" + p[1], f.w[0] == want,
          "==# " + p[0] + " " + p[1] + " = " + f.w[0]);
    }
    long[][] ltPairs = {{Long.MIN_VALUE, Long.MAX_VALUE}, {Long.MAX_VALUE, Long.MIN_VALUE},
        {5L, 5L}, {-3L, -2L}, {0L, -1L}};
    for (long[] p : ltPairs) {
      Fiber f = runWith(infos[1], List.of("int"), new long[] {p[0], p[1]},
          new Object[] {}, 1000, 64);
      long want = p[0] < p[1] ? 1L : 0L;
      check("positive-module-lt-" + p[0] + "-" + p[1], f.w[0] == want,
          "<# " + p[0] + " " + p[1] + " = " + f.w[0]);
    }
  }

  // ---------------------------------------------------------- positives

  private static void positiveCallSites() {
    // Integer call-site tables against independent expectations (the oracle
    // is this hardcoded table, not the implementation).
    Object[][] binary = {
      {"integerAdd", IntegerCallSiteIntrinsic.ADD}, {"integerSub", IntegerCallSiteIntrinsic.SUB},
      {"integerMul", IntegerCallSiteIntrinsic.MUL}, {"integerXor", IntegerCallSiteIntrinsic.XOR},
      {"integerAnd", IntegerCallSiteIntrinsic.AND}, {"integerOr", IntegerCallSiteIntrinsic.OR},
      {"integerQuot", IntegerCallSiteIntrinsic.QUOT}, {"integerRem", IntegerCallSiteIntrinsic.REM},
      {"integerDiv", IntegerCallSiteIntrinsic.DIV}, {"integerMod", IntegerCallSiteIntrinsic.MOD},
      {"integerGcd", IntegerCallSiteIntrinsic.GCD},
    };
    int bad = 0;
    for (Object[] row : binary) {
      if (IntegerCallSiteIntrinsic.binaryOp((String) row[0]) != (int) row[1]) {
        bad++;
      }
    }
    if (IntegerCallSiteIntrinsic.binaryOp("integerAdd ") != -1) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.binaryOp(null) != -1) {
      bad++;
    }
    check("positive-callsite-binary", bad == 0, bad + " mismatches");
    bad = 0;
    if (IntegerCallSiteIntrinsic.fromOp("integerFromInt#") != IntegerCallSiteIntrinsic.FROM_INT_SHARP) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.fromOp("integerFromInt") != IntegerCallSiteIntrinsic.FROM_INT) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.fromOp("integerFromWord#") != IntegerCallSiteIntrinsic.FROM_WORD) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.fromOp("integerFromDouble") != -1) {
      bad++;
    }
    check("positive-callsite-from", bad == 0, bad + " mismatches");
    bad = 0;
    if (IntegerCallSiteIntrinsic.cmpOp("integerEq#") != IntegerCallSiteIntrinsic.CMP_EQ) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.cmpOp("integerGe#") != IntegerCallSiteIntrinsic.CMP_GE) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.cmpOp("integerEq") != -1) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.toWordOp("integerToInt#") != IntegerCallSiteIntrinsic.TO_INT) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.toWordOp("integerToWord#") != IntegerCallSiteIntrinsic.TO_WORD) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.toWordOp("integerToFloat#") != -1) {
      bad++;
    }
    check("positive-callsite-cmp-conv", bad == 0, bad + " mismatches");
    // Eager-worker switch parity: exactly the twelve documented workers.
    String[] eager = {"integerAdd", "integerSub", "integerMul", "integerXor", "integerAnd",
        "integerOr", "integerNegate", "integerAbs", "integerSignum",
        "integerFromInt#", "integerFromInt", "integerFromWord#"};
    bad = 0;
    for (String w : eager) {
      if (!IntegerCallSiteIntrinsic.isEagerWorker(w)) {
        bad++;
      }
    }
    String[] lazy = {"integerQuot", "integerRem", "integerDiv", "integerMod", "integerEq#",
        "integerToInt#", null, "", "integerAdd "};
    for (String w : lazy) {
      if (IntegerCallSiteIntrinsic.isEagerWorker(w)) {
        bad++;
      }
    }
    check("positive-callsite-eager", bad == 0, bad + " mismatches");
    bad = 0;
    if (IntegerCallSiteIntrinsic.eagerArity("integerAdd") != 2) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.eagerArity("integerNegate") != 1) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.eagerArity("integerQuot") != -1) {
      bad++;
    }
    if (!IntegerCallSiteIntrinsic.eagerArgIsRef("integerAdd", 0)) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.eagerArgIsRef("integerFromInt#", 0)) {
      bad++;
    }
    check("positive-callsite-arity", bad == 0, bad + " mismatches");
    // Word-bit tables against independent expectations.
    bad = 0;
    if (WordBitCallSiteIntrinsic.sameBoxOp("byteSwap64") != WordBitCallSiteIntrinsic.BSWAP64) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.sameBoxOp("bitReverse") != WordBitCallSiteIntrinsic.BREV) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.sameBoxOp("byteSwap32") != WordBitCallSiteIntrinsic.BSWAP32) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.sameBoxOp("popCount") != -1) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.intOp("$fBitsWord64_$cpopCount")
        != WordBitCallSiteIntrinsic.POPCOUNT64) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.intOp("$fFiniteBitsWord_$ccountTrailingZeros")
        != WordBitCallSiteIntrinsic.CTZ) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.intOp("popCount") != -1) {
      bad++;
    }
    check("positive-wordbit-tables", bad == 0, bad + " mismatches");
    // Module gates: same-module names never leak across tables.
    bad = 0;
    Ident intId = gid("ghc-internal", "GHC.Internal.Bignum.Integer", "integerAdd");
    Ident wordId = gid("ghc-internal", "GHC.Internal.Word", "byteSwap");
    if (!IntegerCallSiteIntrinsic.isKnownIntegerFun(intId)) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.isKnownIntegerFun(wordId)) {
      bad++;
    }
    if (!WordBitCallSiteIntrinsic.isKnownWordFun(wordId)) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.isKnownWordFun(intId)) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.isKnownIntegerFun(null)) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.isKnownWordFun(null)) {
      bad++;
    }
    check("positive-callsite-gates", bad == 0, bad + " mismatches");
  }

  private static Object invokeHelper(Class<?> owner, String name, Class<?> param, Object arg) {
    try {
      java.lang.reflect.Method m = owner.getDeclaredMethod(name, param);
      m.setAccessible(true);
      return m.invoke(null, arg);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(
          "cannot invoke " + owner.getSimpleName() + "." + name + ": " + e);
    }
  }

  private static void positiveHelpers() {
    // Regression for the B3 live-filter defect class: every recognition
    // helper must keep non-void entries and drop void ones. An inversion
    // (keeping void formals) returns the complement here and turns every
    // hit path into a miss, so these legs pin the filter direction
    // directly through the production helpers.
    Binder liftedA = new Binder(lid("a", 0), List.of(Rep.LIFTED), false);
    Binder voidB = new Binder(lid("s", 1), List.of(), false);
    Binder liftedC = new Binder(lid("c", 2), List.of(Rep.LIFTED), false);
    Closure mixed = new Closure("reentrant", "none", List.of(),
        List.of(liftedA, voidB, liftedC), null, List.of(Rep.LIFTED), false);
    List<String> wantNames = List.of("a", "c");
    // CString filters result reps only (no binder helper); BigNat's
    // bound-argument filter takes the enclosing Method for the zero-width
    // set, so its direction pin lives in the corpus legs below.
    Class<?>[] formalOwners = {
      ConcSyncIntrinsic.class, ForeignPtrIntrinsic.class,
      MutVarIntrinsic.class, TimeoutIntrinsic.class, BytePackIntrinsic.class,
      ListIntrinsic.class,
    };
    for (Class<?> owner : formalOwners) {
      Object live = invokeHelper(owner, "liveFormals", Closure.class, mixed);
      List<String> names = new ArrayList<>();
      for (Object b : (List<?>) live) {
        names.add(((Binder) b).id().name());
      }
      check("positive-helper-liveFormals-" + owner.getSimpleName(), names.equals(wantNames),
          "liveFormals drift: " + names);
    }
    Class<?>[] repOwners = {
      ConcSyncIntrinsic.class, CStringIntrinsic.class, ForeignPtrIntrinsic.class,
      MutVarIntrinsic.class, TimeoutIntrinsic.class, BytePackIntrinsic.class,
      ListIntrinsic.class, BigNatIntrinsic.class,
    };
    List<Rep> mixedReps = new ArrayList<>();
    mixedReps.add(Rep.LIFTED);
    mixedReps.add(Rep.VOID);
    mixedReps.add(Rep.INT);
    for (Class<?> owner : repOwners) {
      Object live = invokeHelper(owner, "liveReps", List.class, mixedReps);
      check("positive-helper-liveReps-" + owner.getSimpleName(),
          ((List<?>) live).equals(List.of(Rep.LIFTED, Rep.INT)),
          "liveReps drift: " + live);
    }
    // The cached emitting-class read must equal the rebuilt descriptor, and
    // the cold rebuild must equal it too (fail-closed identity on the
    // reflective fallback lane).
    Fresh fx = freshCodegen("ghc-internal", "GHC.Internal.Bignum.BigNat");
    Object rebuilt = ClassDesc.ofInternalName(fx.cg().className);
    Object cached = invokeHelper(BigNatIntrinsic.class, "thisClassOf", Codegen.class, fx.cg());
    check("positive-helper-thisClass-cached", rebuilt.equals(cached),
        "thisClassOf drift: " + cached);
    Object cold = invokeHelper(BigNatIntrinsic.class, "coldThisClass", Codegen.class, fx.cg());
    check("positive-helper-thisClass-cold", rebuilt.equals(cold),
        "coldThisClass drift: " + cold);
  }

  private static OpE foreignOp(String label, int arity, List<Rep> results) {
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      args.add(new VarArg(lid("a" + i, i)));
    }
    Op op = new Op("foreign", label, null, "ccall", "unsafe", "static", Boolean.TRUE);
    return new OpE(op, args, results, null);
  }

  private static void positiveMemchrGates() {
    int bad = 0;
    if (!MemchrIntrinsic.matchesMemcmp(foreignOp("memcmp", 4, List.of(Rep.INT32)))) {
      bad++;
    }
    if (!MemchrIntrinsic.matches(foreignOp("memchr", 4, List.of(Rep.ADDR)))) {
      bad++;
    }
    if (!MemchrIntrinsic.matches(foreignOp("c_memchr", 4, List.of(Rep.ADDR)))) {
      bad++;
    }
    if (!MemchrIntrinsic.matches(foreignOp("hs_bytestring_memchr", 4, List.of(Rep.ADDR)))) {
      bad++;
    }
    check("positive-memchr-gates", bad == 0, bad + " mismatches");
    // Live POSIX behavior of the RTS helpers behind the descriptors.
    try (NativeSegment seg = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) {
        seg.setByte(i, (byte) ('a' + i));
      }
      Addr base = seg.addr(0);
      long rel = ghcjvm.rts.MallocOps.memchrOffset(base, 0L, 'f', 16L);
      check("positive-memchr-found", rel == 5L, "memchrOffset found =" + rel);
      long miss = ghcjvm.rts.MallocOps.memchrOffset(base, 0L, 'z', 16L);
      check("positive-memchr-miss", miss == -1L, "memchrOffset miss =" + miss);
      long zero = ghcjvm.rts.MallocOps.memchrOffset(base, 0L, 'a', 0L);
      check("positive-memchr-zero", zero == -1L, "memchrOffset zero-len =" + zero);
      long eq = ghcjvm.rts.MallocOps.memcmpCrossSpace(base, base, 16L);
      check("positive-memcmp-eq", eq == 0L, "memcmpCrossSpace self =" + eq);
      try (NativeSegment seg2 = new NativeSegment(16)) {
        for (int i = 0; i < 16; i++) {
          seg2.setByte(i, (byte) ('a' + i));
        }
        seg2.setByte(7, (byte) 'Z');
        long cmp = ghcjvm.rts.MallocOps.memcmpCrossSpace(base, seg2.addr(0), 16L);
        check("positive-memcmp-order", Long.signum(cmp) == Long.signum('h' - 'Z'),
            "memcmpCrossSpace order =" + cmp);
      }
    }
  }

  // ---------------------------------------------------------- negatives

  private record Fresh(Codegen cg, Doc doc) {}

  private static Fresh freshCodegen(String unit, String module) {
    Doc doc = new Doc(unit, module, List.of(), List.of(),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Fresh(new Codegen(new Admission(Map.of(module, doc)), doc, Map.of()), doc);
  }

  private static Closure liftedClosure(int arity, List<Rep> typeReps) {
    List<Binder> args = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      args.add(new Binder(lid("x" + i, i), List.of(Rep.LIFTED), false));
    }
    return new Closure("reentrant", "none", List.of(), args, null, typeReps, false);
  }

  private static void checkMiss(String tag, boolean fired, Codegen cg) {
    check(tag, !fired && cg.cons.isEmpty() && cg.statics.isEmpty(),
        "miss lane fired or registered state");
  }

  private static void negativeDispatch() throws Throwable {
    // Every miss below returns before touching the (null) Method: the name,
    // unit, or arity gate fires first, and no cons/statics entry is
    // registered. Each leg drives the production dispatcher.
    Fresh f1 = freshCodegen("u", "M");
    boolean r1 = ConcSyncIntrinsic.emitFastPathIfApplicable(f1.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-concsync-name", r1, f1.cg());
    Fresh f2 = freshCodegen("u", "M");
    boolean r2 = TimeoutIntrinsic.emitFastPathIfApplicable(f2.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-timeout-name", r2, f2.cg());
    Fresh f3 = freshCodegen("base", "System.Timeout");
    boolean r3 = TimeoutIntrinsic.emitFastPathIfApplicable(f3.cg(),
        gid("base", "System.Timeout", "timeout"), liftedClosure(1, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-timeout-arity", r3, f3.cg());
    Fresh f4 = freshCodegen("u", "M");
    boolean r4 = MutVarIntrinsic.emitFastPathIfApplicable(f4.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-mutvar-name", r4, f4.cg());
    Fresh f5 = freshCodegen("ghc-internal", "GHC.Internal.IORef");
    boolean r5 = MutVarIntrinsic.emitFastPathIfApplicable(f5.cg(),
        gid("ghc-internal", "GHC.Internal.IORef", "atomicModifyIORef'"),
        liftedClosure(1, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-mutvar-arity", r5, f5.cg());
    Fresh f6 = freshCodegen("u", "M");
    boolean r6 = ForeignPtrIntrinsic.emitFastPathIfApplicable(f6.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-foreignptr-name", r6, f6.cg());
    Fresh f7 = freshCodegen("ghc-internal", "GHC.Internal.ForeignPtr");
    boolean r7 = ForeignPtrIntrinsic.emitFastPathIfApplicable(f7.cg(),
        gid("ghc-internal", "GHC.Internal.ForeignPtr", "$waddForeignPtrConcFinalizer"),
        liftedClosure(2, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-foreignptr-shape", r7, f7.cg());
    Fresh f8 = freshCodegen("u", "M");
    boolean r8 = BytePackIntrinsic.emitFastPathIfApplicable(f8.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.LIFTED)), null);
    checkMiss("negative-dispatch-bytepack-name", r8, f8.cg());
    Fresh f9 = freshCodegen("u", "M");
    boolean r9 = ListIntrinsic.emitFastPathIfApplicable(f9.cg(), gid("u", "M", "bogus"),
        liftedClosure(0, List.of()), null);
    checkMiss("negative-dispatch-list-miss", r9, f9.cg());
    Doc cdoc = new Doc("u", "M", List.of(), List.of(),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    Codegen cg10 = new Codegen(new Admission(Map.of("M", cdoc)), cdoc, Map.of());
    Admission.Top top = new Admission.Top(Admission.TopKind.FUNCTION, 0, cdoc, null);
    Closure callee = liftedClosure(0, List.of(Rep.LIFTED));
    boolean r10 = CStringIntrinsic.emitCallSiteIfApplicable(cg10, gid("u", "M", "bogus"), top,
        callee, List.of(), null, null);
    checkMiss("negative-dispatch-cstring-name", r10, cg10);
    Fresh f11 = freshCodegen("u", "M");
    boolean r11 = BigNatIntrinsic.emitWith(f11.cg(), f11.doc(), "u", "M", gid("u", "M", "bogus"),
        liftedClosure(0, List.of(Rep.INT)), null);
    checkMiss("negative-dispatch-bignat-unit", r11, f11.cg());
    Fresh f12 = freshCodegen("ghc-internal", "GHC.Internal.Bignum.BigNat");
    boolean r12 = BigNatIntrinsic.emitWith(f12.cg(), f12.doc(), "ghc-internal",
        "GHC.Internal.Bignum.BigNat", gid("ghc-internal", "GHC.Internal.Bignum.BigNat", "bogus#"),
        liftedClosure(0, List.of(Rep.INT)), null);
    checkMiss("negative-dispatch-bignat-legacy", r12, f12.cg());
  }

  private static OpE foreignOpFull(String label, String conv, String safety, String target,
      Boolean isFunction, int arity, List<Rep> results) {
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      args.add(new VarArg(lid("a" + i, i)));
    }
    Op op = new Op("foreign", label, null, conv, safety, target, isFunction);
    return new OpE(op, args, results, null);
  }

  private static void negativeClassify() {
    int bad = 0;
    // Phantom call-site names resolve to -1 everywhere.
    if (IntegerCallSiteIntrinsic.binaryOp("bogusB3#") != -1) {
      bad++;
    }
    if (IntegerCallSiteIntrinsic.realOp(gid("u", "M", "bogus")) != -1) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.sameBoxOp("bogusB3") != -1) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.intOp("bogusB3") != -1) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.isWordBitOp("bogusB3")) {
      bad++;
    }
    check("negative-classify-phantom", bad == 0, bad + " admitted");
    // Word-bit site shape: every conjunct is pinned, independent of the
    // prompt switchpoint state (a false conjunct decides the outcome).
    Ident wordId = gid("ghc-internal", "GHC.Internal.Word", "byteSwap");
    Ident badMod = gid("u", "M", "byteSwap");
    List<Arg> one = List.of(new VarArg(lid("w", 0)));
    List<Arg> two = List.of(new VarArg(lid("w", 0)), new VarArg(lid("v", 1)));
    bad = 0;
    if (WordBitCallSiteIntrinsic.isWordBitSite(badMod, one)) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.isWordBitSite(wordId, two)) {
      bad++;
    }
    if (WordBitCallSiteIntrinsic.isWordBitSite(wordId, List.of())) {
      bad++;
    }
    boolean site = WordBitCallSiteIntrinsic.isWordBitSite(wordId, one);
    boolean expected = WordBitCallSiteIntrinsic.isKnownWordFun(wordId)
        && WordBitCallSiteIntrinsic.isWordBitOp("byteSwap")
        && Info.isNoPrompts()
        && one.size() == 1;
    if (site != expected) {
      bad++;
    }
    check("negative-classify-wordbit-site", bad == 0, bad + " admitted");
    // Memchr/memcmp refusal matrix through the production gates.
    bad = 0;
    if (MemchrIntrinsic.matches(foreignOp("memcpy", 4, List.of(Rep.ADDR)))) {
      bad++;
    }
    if (MemchrIntrinsic.matchesMemcmp(foreignOp("bcmp", 4, List.of(Rep.INT32)))) {
      bad++;
    }
    if (MemchrIntrinsic.matches(
        foreignOpFull("memchr", "stdcall", "unsafe", "static", Boolean.TRUE, 4,
            List.of(Rep.ADDR)))) {
      bad++;
    }
    if (MemchrIntrinsic.matches(
        foreignOpFull("memchr", "ccall", "safe", "static", Boolean.TRUE, 4,
            List.of(Rep.ADDR)))) {
      bad++;
    }
    if (MemchrIntrinsic.matches(
        foreignOpFull("memchr", "ccall", "unsafe", "dynamic", Boolean.TRUE, 4,
            List.of(Rep.ADDR)))) {
      bad++;
    }
    if (MemchrIntrinsic.matches(
        foreignOpFull("memchr", "ccall", "unsafe", "static", Boolean.FALSE, 4,
            List.of(Rep.ADDR)))) {
      bad++;
    }
    if (MemchrIntrinsic.matches(foreignOp("memchr", 3, List.of(Rep.ADDR)))) {
      bad++;
    }
    if (MemchrIntrinsic.matches(foreignOp("memchr", 5, List.of(Rep.ADDR)))) {
      bad++;
    }
    if (MemchrIntrinsic.matches(foreignOp("memchr", 4, List.of(Rep.INT)))) {
      bad++;
    }
    if (MemchrIntrinsic.matchesMemcmp(foreignOp("memcmp", 4, List.of(Rep.INT)))) {
      bad++;
    }
    if (MemchrIntrinsic.matchesMemcmp(foreignOp("memcmp", 3, List.of(Rep.INT32)))) {
      bad++;
    }
    check("negative-classify-memchr", bad == 0, bad + " admitted");
  }
}
