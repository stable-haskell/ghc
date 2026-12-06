// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;

import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * JVM-native fast path for {@code ghc-internal:GHC.Internal.Conc.Sync}
 * workers (PERF-WAVE W6-3): the boxed {@code [ThreadId]} build behind {@code
 * listThreads1} (replacing the {@code listThreads#} plus lazy {@code
 * mapListArrayUnlifted} chain), the eager {@code mapListArrayUnlifted} lane
 * for the GHC {@code -O1} inlined shape (where {@code listThreads1} is inlined
 * into the caller and only {@code mapListArrayUnlifted listThreads2} remains),
 * and the direct {@code ThreadId} comparisons
 * behind {@code $fEqThreadId} / {@code $fOrdThreadId} (replacing the foreign
 * {@code rts_getThreadId} + {@code cmp_thread} roundtrip with a {@code
 * Long.compare} over the scheduler id).
 *
 * <p>The integration owner wires one call into {@code Codegen.entryBlock}
 * right after parameter intake ({@code ConcSyncIntrinsic.emitFastPathIfApplicable(this,
 * fn, cl, m)}): when this method returns {@code true} it has emitted the
 * {@code ThreadObserveOps} call plus {@code ifeq fallback; ldc RETURN;
 * ireturn; fallback;}, and the caller still unconditionally emits the normal
 * STG body right after so a {@code false} return from the RTS op itself
 * (unevaluated or foreign-shaped arguments, unmeasurable charge) falls
 * through {@code fallback} into that normal body.
 *
 * <p>The {@code Codegen} travels explicitly (not via {@code
 * Codegen.Method.this$0}): {@code javac} elides the synthetic outer reference
 * of an inner class that never touches its enclosing instance, and {@code
 * Codegen.Method} never does, so no back-reference exists to read.
 */
public final class ConcSyncIntrinsic {
  private ConcSyncIntrinsic() {}

  static final ClassDesc CD_OBSERVE_OPS = ClassDesc.of("ghcjvm.rts.ThreadObserveOps");
  static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  static final ClassDesc CD_INFO_ARR = CD_INFO.arrayType();
  static final ClassDesc CD_OBJECT_ARR = CD_Object.arrayType();

  private static final MethodTypeDesc MT_LIST_THREADS_BOXED = MethodTypeDesc.of(
      CD_boolean, CD_FIBER, CD_INFO, CD_INFO, CD_Object);
  private static final MethodTypeDesc MT_MAP_LIST_THREAD_IDS = MethodTypeDesc.of(
      CD_boolean, CD_FIBER, CD_INFO, CD_INFO, CD_Object, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_BOOL_BINOP = MethodTypeDesc.of(
      CD_boolean, CD_FIBER, CD_Object, CD_Object, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_COMPARE = MethodTypeDesc.of(
      CD_boolean, CD_FIBER, CD_Object, CD_Object, CD_Object, CD_Object, CD_Object);

  private static final String UNIT = "ghc-internal";
  private static final String MODULE = "GHC.Internal.Conc.Sync";
  private static final String TYPES_MODULE = "GHC.Internal.Types";

  /**
   * B3: hoisted constructor identity keys. {@link #conKey} renders a fresh
   * {@link LinkedHashMap} through {@link Json#render} per call; every key
   * below is a pure function of constants, so interning them once per
   * class-load removes that map plus render from every recognition attempt.
   * Values are byte-identical to per-attempt {@code conKey} results.
   */
  private static final String K_THREADID = conKey(UNIT, MODULE, "ThreadId");
  private static final String K_CONS = conKey(UNIT, TYPES_MODULE, ":");
  private static final String K_NIL = conKey(UNIT, TYPES_MODULE, "[]");
  private static final String K_LT = conKey(UNIT, TYPES_MODULE, "LT");
  private static final String K_EQ = conKey(UNIT, TYPES_MODULE, "EQ");
  private static final String K_GT = conKey(UNIT, TYPES_MODULE, "GT");
  private static final String K_FALSE = conKey(UNIT, TYPES_MODULE, "False");
  private static final String K_TRUE = conKey(UNIT, TYPES_MODULE, "True");

  /**
   * B3: live (non-void) formals without per-attempt stream or regrow garbage:
   * one pre-sized list plus a single pass.
   *
   * <p>B3-2: indexed loop — the enhanced-for allocated an {@code Iterator}
   * on every recognition attempt.
   */
  private static List<Binder> liveFormals(Closure cl) {
    List<Binder> args = cl.args();
    List<Binder> live = new ArrayList<>(args.size());
    for (int i = 0, n = args.size(); i < n; i++) {
      Binder b = args.get(i);
      if (!Codegen.isVoidFormal(b)) {
        live.add(b);
      }
    }
    return live;
  }

  /**
   * B3: live (non-void) result reps without the per-attempt {@code Stream}
   * pipeline ({@code Spliterator} plus {@code toList} copy) the hot
   * dispatcher used to allocate on every miss.
   *
   * <p>B3-2: indexed loop — the enhanced-for allocated an {@code Iterator}
   * on every recognition attempt.
   */
  private static List<Rep> liveReps(List<Rep> res) {
    if (res == null) {
      return List.of();
    }
    List<Rep> out = new ArrayList<>(res.size());
    for (int i = 0, n = res.size(); i < n; i++) {
      Rep r = res.get(i);
      if (!r.isVoid()) {
        out.add(r);
      }
    }
    return out;
  }

  /** B3: cold refusal construction, out of the hot dispatcher. */
  private static IllegalStateException failNoDescriptor(String key) {
    return new IllegalStateException("constructor " + key + " has no descriptor");
  }

  /**
   * Readers for the private {@code Codegen.doc} and {@code Codegen.thisClass}
   * fields via {@link MethodHandles#privateLookupIn}: getters (not {@code
   * VarHandle}s) because both fields are final.
   */
  private static final MethodHandle DOC;
  /** Reads {@code Codegen.thisClass}. */
  private static final MethodHandle THIS_CLASS;

  static {
    try {
      MethodHandles.Lookup priv =
          MethodHandles.privateLookupIn(Codegen.class, MethodHandles.lookup());
      DOC = priv.findGetter(Codegen.class, "doc", Jstg.Doc.class);
      THIS_CLASS = priv.findGetter(Codegen.class, "thisClass", ClassDesc.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private enum Kind {
    LIST_THREADS,
    MAP_LIST_ARRAY_UNLIFTED,
    EQ,
    NE,
    COMPARE,
    LT,
    LE,
    GT,
    GE
  }

  private static Kind match(String name) {
    return switch (name) {
      case "listThreads1" -> Kind.LIST_THREADS;
      case "mapListArrayUnlifted" -> Kind.MAP_LIST_ARRAY_UNLIFTED;
      case "$fEqThreadId_$c==" -> Kind.EQ;
      case "$fEqThreadId_$c/=" -> Kind.NE;
      case "$fOrdThreadId_$ccompare" -> Kind.COMPARE;
      case "$fOrdThreadId_$c<" -> Kind.LT;
      case "$fOrdThreadId_$c<=" -> Kind.LE;
      case "$fOrdThreadId_$c>" -> Kind.GT;
      case "$fOrdThreadId_$c>=" -> Kind.GE;
      default -> null;
    };
  }

  /**
   * Canonical constructor identity key, byte-identical to {@link
   * Admission#conKeyOfWorker} (exact 5-field identity, canonical {@link
   * Json#render}).
   */
  static String conKey(String unit, String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "d");
    id.put("unit", unit);
    return Json.render(id);
  }

  /**
   * Emit the native fast path when {@code fn} is a supported {@code
   * GHC.Internal.Conc.Sync} worker.
   *
   * @return {@code true} when the fast-path preamble was emitted (caller still
   *     emits the normal STG body right after as the {@code fallback} target);
   *     {@code false} otherwise
   */
  public static boolean emitFastPathIfApplicable(
      Codegen cg, Ident fn, Closure cl, Codegen.Method m) throws Codegen.Failure {
    // PERF-WAVE W9-2: the GHC.Internal.List lanes live behind their own
    // intrinsic but share this single Codegen call site (Codegen itself is
    // untouched); ListIntrinsic gates on its own module first.
    if (ListIntrinsic.emitFastPathIfApplicable(cg, fn, cl, m)) {
      return true;
    }
    // W20-5: the bytestring short-list pack intrinsic shares the same
    // single call site and gates on its own modules/shapes.
    if (BytePackIntrinsic.emitFastPathIfApplicable(cg, fn, cl, m)) {
      return true;
    }
    // Wave 29AZ: the System.Timeout.timeout fast path shares the same single
    // call site and gates on its own module/shapes (the named
    // KnownCallSpecializer/KnownBodySpecializer files do not exist in this
    // tree; this aggregator is their established equivalent).
    if (TimeoutIntrinsic.emitFastPathIfApplicable(cg, fn, cl, m)) {
      return true;
    }
    // Wave 34AX: the ForeignPtr concurrent-finalizer install and the IORef
    // strict-modify lanes share the same single call site and gate on their
    // own modules/shapes.
    if (ForeignPtrIntrinsic.emitFastPathIfApplicable(cg, fn, cl, m)) {
      return true;
    }
    if (MutVarIntrinsic.emitFastPathIfApplicable(cg, fn, cl, m)) {
      return true;
    }
    final Jstg.Doc doc;
    final ClassDesc thisClass;
    try {
      doc = (Jstg.Doc) DOC.invoke(cg);
      thisClass = (ClassDesc) THIS_CLASS.invoke(cg);
    } catch (Throwable t) {
      return false;
    }
    String unit = doc.unit();
    String module = doc.module();
    if (!UNIT.equals(unit) || !MODULE.equals(module)) {
      return false;
    }
    Kind kind = match(fn.name());
    if (kind == null || !cl.free().isEmpty()) {
      return false;
    }
    // Non-void formals only (void/State# formals take no lane, like the intake).
    List<Binder> live = liveFormals(cl);
    List<Rep> liveRes = liveReps(cl.typeReps());
    if (liveRes.size() != 1 || liveRes.get(0).kind() != Rep.Kind.LIFTED) {
      return false;
    }
    if (kind == Kind.LIST_THREADS) {
      if (!live.isEmpty()) {
        return false;
      }
    } else if (kind == Kind.MAP_LIST_ARRAY_UNLIFTED) {
      // Pinned JSTG shape: mapper {@code f} lifted, census array {@code arr}
      // unlifted (both reference lanes, like the STG caller passes them).
      if (live.size() != 2) {
        return false;
      }
      Binder mapper = live.get(0);
      Binder arr = live.get(1);
      if (mapper.reps().size() != 1 || mapper.reps().get(0).kind() != Rep.Kind.LIFTED) {
        return false;
      }
      if (arr.reps().size() != 1 || arr.reps().get(0).kind() != Rep.Kind.UNLIFTED) {
        return false;
      }
    } else {
      if (live.size() != 2) {
        return false;
      }
      // B3-2: indexed loop — two entries, no iterator garbage on the miss path.
      for (int i = 0; i < 2; i++) {
        Binder b = live.get(i);
        if (b.reps().size() != 1 || b.reps().get(0).kind() != Rep.Kind.LIFTED) {
          return false;
        }
      }
    }
    // Every constructor the preamble loads must exist in the document; the
    // linker resolves the registered slots through the cons table. Keys are
    // the B3 hoisted constants (byte-identical to per-attempt conKey calls).
    String kThreadId = K_THREADID;
    String kCons = K_CONS;
    String kNil = K_NIL;
    String kLt = K_LT;
    String kEq = K_EQ;
    String kGt = K_GT;
    String kFalse = K_FALSE;
    String kTrue = K_TRUE;
    Map<String, Jstg.Constructor> ctors = doc.constructors();
    int ciCons = -1;
    int ciThreadId = -1;
    int siNil = -1;
    int siLt = -1;
    int siEq = -1;
    int siGt = -1;
    int siFalse = -1;
    int siTrue = -1;
    switch (kind) {
      case LIST_THREADS, MAP_LIST_ARRAY_UNLIFTED -> {
        if (!ctors.containsKey(kThreadId) || !ctors.containsKey(kCons)
            || !ctors.containsKey(kNil)) {
          return false;
        }
        ciCons = cg.cons.computeIfAbsent(kCons, x -> cg.cons.size());
        ciThreadId = cg.cons.computeIfAbsent(kThreadId, x -> cg.cons.size());
        siNil = registerNullary(cg, kNil, ctors);
      }
      case COMPARE -> {
        if (!ctors.containsKey(kLt) || !ctors.containsKey(kEq) || !ctors.containsKey(kGt)) {
          return false;
        }
        siLt = registerNullary(cg, kLt, ctors);
        siEq = registerNullary(cg, kEq, ctors);
        siGt = registerNullary(cg, kGt, ctors);
      }
      default -> {
        if (!ctors.containsKey(kFalse) || !ctors.containsKey(kTrue)) {
          return false;
        }
        siFalse = registerNullary(cg, kFalse, ctors);
        siTrue = registerNullary(cg, kTrue, ctors);
      }
    }
    CodeBuilder cb = m.cb;
    cb.aload(1);
    switch (kind) {
      case LIST_THREADS -> {
        loadConsInfo(cb, thisClass, ciCons);
        loadConsInfo(cb, thisClass, ciThreadId);
        loadStatic(cb, thisClass, siNil);
        cb.invokestatic(CD_OBSERVE_OPS, "listThreadsBoxed", MT_LIST_THREADS_BOXED);
      }
      case MAP_LIST_ARRAY_UNLIFTED -> {
        loadConsInfo(cb, thisClass, ciCons);
        loadConsInfo(cb, thisClass, ciThreadId);
        loadStatic(cb, thisClass, siNil);
        Codegen.Local l0 = m.local(live.get(0).id());
        Codegen.Local l1 = m.local(live.get(1).id());
        cb.aload(l0.slot());
        cb.aload(l1.slot());
        cb.invokestatic(CD_OBSERVE_OPS, "mapListThreadIds", MT_MAP_LIST_THREAD_IDS);
      }
      case EQ, NE, LT, LE, GT, GE -> {
        Codegen.Local l0 = m.local(live.get(0).id());
        Codegen.Local l1 = m.local(live.get(1).id());
        cb.aload(l0.slot());
        cb.aload(l1.slot());
        // False first, True second: matches (falseCon, trueCon) order.
        loadStatic(cb, thisClass, siFalse);
        loadStatic(cb, thisClass, siTrue);
        cb.invokestatic(CD_OBSERVE_OPS, switch (kind) {
          case EQ -> "threadIdEq";
          case NE -> "threadIdNe";
          case LT -> "threadIdLt";
          case LE -> "threadIdLe";
          case GT -> "threadIdGt";
          default -> "threadIdGe";
        }, MT_BOOL_BINOP);
      }
      case COMPARE -> {
        Codegen.Local l0 = m.local(live.get(0).id());
        Codegen.Local l1 = m.local(live.get(1).id());
        cb.aload(l0.slot());
        cb.aload(l1.slot());
        loadStatic(cb, thisClass, siLt);
        loadStatic(cb, thisClass, siEq);
        loadStatic(cb, thisClass, siGt);
        cb.invokestatic(CD_OBSERVE_OPS, "threadIdCompare", MT_COMPARE);
      }
    }
    Label fallback = cb.newLabel();
    cb.ifeq(fallback);
    cb.ldc(Abi.RETURN);
    cb.ireturn();
    cb.labelBinding(fallback);
    return true;
  }

  /**
   * Register a shared nullary constructor use: the statics slot reuses the
   * linker's canonical constructor (no allocation, no charge), and the cons
   * entry lets the linker resolve the slot. Mirrors {@code Codegen.allocate}.
   */
  static int registerNullary(
      Codegen cg, String key, Map<String, Jstg.Constructor> ctors) {
    if (!ctors.containsKey(key)) {
      throw failNoDescriptor(key);
    }
    int si = cg.statics.computeIfAbsent(key, x -> cg.statics.size());
    cg.staticKinds.put(key, "constructor");
    cg.cons.computeIfAbsent(key, x -> cg.cons.size());
    return si;
  }

  /** Load one canonical constructor {@code Info} from {@code this.cons[ci]}. */
  static void loadConsInfo(CodeBuilder cb, ClassDesc thisClass, int ci) {
    cb.aload(0);
    cb.getfield(thisClass, "cons", CD_INFO_ARR);
    cb.ldc(ci);
    cb.aaload();
  }

  /** Load one shared constructor value from {@code this.statics[si]}. */
  static void loadStatic(CodeBuilder cb, ClassDesc thisClass, int si) {
    cb.aload(0);
    cb.getfield(thisClass, "statics", CD_OBJECT_ARR);
    cb.ldc(si);
    cb.aaload();
  }
}
