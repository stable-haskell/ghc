// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;

import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * JVM-native fast path for the {@code ghc-internal:GHC.Internal.ForeignPtr} concurrent-finalizer
 * install worker {@code $waddForeignPtrConcFinalizer} (plus its {@code addForeignPtrConcFinalizer}
 * / {@code addForeignPtrConcFinalizer1} wrappers for unoptimized bodies) (WO-W34AX).
 *
 * <p>The worker installs the finalizer list through a lazy {@code atomicModifyMutVar2#} even
 * though the update function is total on the shapes that reach it; this lane performs the same
 * prepend with one raw CAS (no selector thunk, no result pair) and the same {@code mkWeak#}
 * drain claim through {@code ghcjvm.rts.ForeignPtrOps#addConcFinalizer}. Representation ({@code
 * PlainForeignPtr}/{@code MallocPtr} contents, LIFO cons order), the {@code CFinalizers} mixing
 * refusal (via fallback, so the worker raises the exact {@code noMixingError}), and drain-once
 * idempotence are preserved exactly.
 *
 * <p>Wired through {@link ConcSyncIntrinsic#emitFastPathIfApplicable} like the timeout lane
 * (the single entry-block call site is untouched). Shapes are gated defensively: any future
 * library reshaping simply misses and runs the library body, and any runtime shape doubt
 * answers {@code FALLBACK} with registers untouched.
 */
public final class ForeignPtrIntrinsic {
  private ForeignPtrIntrinsic() {}

  static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.ForeignPtrOps");
  static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");

  private static final MethodTypeDesc MT_ADD_CONC =
      MethodTypeDesc.of(
          ConstantDescs.CD_int,
          CD_FIBER,
          CD_Object,
          CD_Object,
          CD_INFO,
          CD_INFO,
          CD_INFO,
          CD_INFO,
          CD_INFO,
          CD_INFO,
          CD_INFO,
          CD_Object,
          CD_Object,
          CD_Object);

  private static final String UNIT = "ghc-internal";
  private static final String MODULE = "GHC.Internal.ForeignPtr";
  private static final String TYPES_MODULE = "GHC.Internal.Types";
  private static final String TUPLE_MODULE = "GHC.Internal.Tuple";

  private static final MethodHandle DOC;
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
    WORKER,
    WRAPPER
  }

  private static Kind match(String name) {
    if ("$waddForeignPtrConcFinalizer".equals(name)) {
      return Kind.WORKER;
    }
    if ("addForeignPtrConcFinalizer".equals(name)
        || "addForeignPtrConcFinalizer1".equals(name)) {
      return Kind.WRAPPER;
    }
    return null;
  }

  private static boolean isLiftedFormal(Binder b) {
    return b.reps().size() == 1 && b.reps().get(0).kind() == Rep.Kind.LIFTED;
  }

  /**
   * Emit the add-finalizer preamble when {@code fn} is a gated worker.
   *
   * @return {@code true} when the preamble was emitted (the caller still emits the normal STG
   *     body right after as the {@code fallback} target); {@code false} otherwise
   */
  public static boolean emitFastPathIfApplicable(
      Codegen cg, Ident fn, Closure cl, Codegen.Method m) throws Codegen.Failure {
    Kind kind = match(fn.name());
    if (kind == null) {
      return false;
    }
    if (!cl.free().isEmpty()) {
      return false;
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
    if (unit == null || (!unit.equals(UNIT) && !unit.startsWith(UNIT + "-"))) {
      return false;
    }
    if (!MODULE.equals(doc.module())) {
      return false;
    }
    // (contents-or-fp, finalizer, void#): exactly two lifted formals. The worker itself
    // returns unlifted void; the wrappers return the lifted IO () value.
    List<Binder> live = new ArrayList<>();
    for (Binder b : cl.args()) {
      if (Codegen.isVoidFormal(b)) {
        continue;
      }
      live.add(b);
    }
    if (live.size() != 2 || !isLiftedFormal(live.get(0)) || !isLiftedFormal(live.get(1))) {
      return false;
    }
    List<Rep> res = cl.typeReps();
    List<Rep> liveRes =
        res == null ? List.of() : res.stream().filter(r -> !r.isVoid()).toList();
    if (kind == Kind.WORKER) {
      if (!liveRes.isEmpty()) {
        return false;
      }
    } else if (liveRes.size() != 1 || liveRes.get(0).kind() != Rep.Kind.LIFTED) {
      return false;
    }
    Map<String, Jstg.Constructor> ctors = doc.constructors();
    if (ctors == null) {
      return false;
    }
    String kPlain = ConcSyncIntrinsic.conKey(UNIT, MODULE, "PlainForeignPtr");
    String kMalloc = ConcSyncIntrinsic.conKey(UNIT, MODULE, "MallocPtr");
    String kHask = ConcSyncIntrinsic.conKey(UNIT, MODULE, "HaskellFinalizers");
    String kNoFin = ConcSyncIntrinsic.conKey(UNIT, MODULE, "NoFinalizers");
    String kCFin = ConcSyncIntrinsic.conKey(UNIT, MODULE, "CFinalizers");
    String kFp = ConcSyncIntrinsic.conKey(UNIT, MODULE, "ForeignPtr");
    String kCons = ConcSyncIntrinsic.conKey(UNIT, TYPES_MODULE, ":");
    String kNil = ConcSyncIntrinsic.conKey(UNIT, TYPES_MODULE, "[]");
    String kUnit = ConcSyncIntrinsic.conKey(UNIT, TUPLE_MODULE, "()");
    for (String k : new String[] {
      kPlain, kMalloc, kHask, kNoFin, kCFin, kFp, kCons, kNil, kUnit
    }) {
      if (!ctors.containsKey(k)) {
        return false;
      }
    }
    int ciPlain = cg.cons.computeIfAbsent(kPlain, x -> cg.cons.size());
    int ciMalloc = cg.cons.computeIfAbsent(kMalloc, x -> cg.cons.size());
    int ciHask = cg.cons.computeIfAbsent(kHask, x -> cg.cons.size());
    int ciNoFin = cg.cons.computeIfAbsent(kNoFin, x -> cg.cons.size());
    int ciCFin = cg.cons.computeIfAbsent(kCFin, x -> cg.cons.size());
    int ciFp = cg.cons.computeIfAbsent(kFp, x -> cg.cons.size());
    int ciCons = cg.cons.computeIfAbsent(kCons, x -> cg.cons.size());
    int siNil = ConcSyncIntrinsic.registerNullary(cg, kNil, ctors);
    int siUnit = ConcSyncIntrinsic.registerNullary(cg, kUnit, ctors);
    int siNoFin = ConcSyncIntrinsic.registerNullary(cg, kNoFin, ctors);

    Codegen.Local lContents = m.local(live.get(0).id());
    Codegen.Local lFin = m.local(live.get(1).id());
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(lContents.slot());
    cb.aload(lFin.slot());
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciFp);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciPlain);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciMalloc);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciHask);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciNoFin);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciCFin);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciCons);
    ConcSyncIntrinsic.loadStatic(cb, thisClass, siNil);
    ConcSyncIntrinsic.loadStatic(cb, thisClass, siUnit);
    ConcSyncIntrinsic.loadStatic(cb, thisClass, siNoFin);
    cb.invokestatic(CD_OPS, "addConcFinalizer", MT_ADD_CONC);
    // FALLBACK (-1) runs the unmodified worker body with registers untouched;
    // RETURN stages the () value for the wrappers. Every other dispatcher
    // status (a triggered weak-pass YIELD, a mkWeak# FAULT, ...) returns
    // verbatim: the CAS above already committed, so falling through to the
    // body would install the finalizer twice, and staging () would drop the
    // fault the reference body raises. The worker path (void result) always
    // returns verbatim; the wrapper path converts only RETURN.
    Label fallback = cb.newLabel();
    cb.dup();
    cb.ldc(ghcjvm.rts.ForeignPtrOps.FALLBACK);
    cb.if_icmpeq(fallback);
    if (kind == Kind.WRAPPER) {
      Label direct = cb.newLabel();
      cb.dup();
      cb.ldc(Abi.RETURN);
      cb.if_icmpne(direct);
      cb.pop();
      cb.aload(1);
      cb.getfield(CD_FIBER, "r", CD_Object.arrayType());
      cb.ldc(0);
      ConcSyncIntrinsic.loadStatic(cb, thisClass, siUnit);
      cb.aastore();
      cb.ldc(Abi.RETURN);
      cb.labelBinding(direct);
    }
    cb.ireturn();
    cb.labelBinding(fallback);
    cb.pop();
    return true;
  }
}
