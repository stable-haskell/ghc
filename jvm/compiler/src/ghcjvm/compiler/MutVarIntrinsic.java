// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;

import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Rep;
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
 * JVM-native strict-modify fast path for the {@code GHC.Internal.IORef} strict workers
 * {@code atomicModifyIORef'} and {@code atomicModifyIORef'1} (WO-W34AX).
 *
 * <p>The lazy {@code atomicModifyIORef} shape is deliberately <em>not</em> gated: its contract
 * leaves the installed application thunk and the selector unevaluated, which the strict lane
 * does not preserve. The primed workers force both pair fields, so routing them through {@link
 * ghcjvm.rts.MutVar#modifyStrictEnter} (selector-free install plus the shared resume chain
 * that forces both fields and CAS-writebacks the new value) is exactly equivalent while
 * skipping the selector thunk, the result pair, and the selector entry.
 *
 * <p>Wired through {@link ConcSyncIntrinsic#emitFastPathIfApplicable} like the timeout lane
 * (the single entry-block call site is untouched). Shapes are gated defensively (unit, module,
 * names, arity, reps, constructor presence): any future base reshaping simply misses and runs
 * the base body, and any runtime shape doubt (non-STRef reference, lost CAS race, short
 * reserves) answers {@code FALLBACK} inside the op with registers untouched.
 */
public final class MutVarIntrinsic {
  private MutVarIntrinsic() {}

  static final ClassDesc CD_MUTVAR = ClassDesc.of("ghcjvm.rts.MutVar");
  static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");

  private static final MethodTypeDesc MT_STRICT_ENTER =
      MethodTypeDesc.of(
          ConstantDescs.CD_int,
          CD_FIBER,
          CD_Object,
          CD_Object,
          CD_INFO,
          CD_INFO);

  private static final String UNIT = "ghc-internal";
  private static final String MODULE = "GHC.Internal.IORef";
  private static final String STREF_MODULE = "GHC.Internal.STRef";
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

  private static boolean match(String name) {
    return "atomicModifyIORef'".equals(name) || "atomicModifyIORef'1".equals(name);
  }

  private static boolean isLiftedFormal(Binder b) {
    return b.reps().size() == 1 && b.reps().get(0).kind() == Rep.Kind.LIFTED;
  }

  /**
   * Emit the strict-modify preamble when {@code fn} is a gated strict IORef worker.
   *
   * @return {@code true} when the preamble was emitted (the caller still emits the normal STG
   *     body right after as the {@code fallback} target); {@code false} otherwise
   */
  public static boolean emitFastPathIfApplicable(
      Codegen cg, Ident fn, Closure cl, Codegen.Method m) throws Codegen.Failure {
    if (!match(fn.name())) {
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
    List<Binder> live = new ArrayList<>();
    for (Binder b : cl.args()) {
      if (Codegen.isVoidFormal(b)) {
        continue;
      }
      live.add(b);
    }
    // (ref, function, void#): exactly two lifted formals, one lifted result.
    if (live.size() != 2 || !isLiftedFormal(live.get(0)) || !isLiftedFormal(live.get(1))) {
      return false;
    }
    List<Rep> res = cl.typeReps();
    List<Rep> liveRes =
        res == null ? List.of() : res.stream().filter(r -> !r.isVoid()).toList();
    if (liveRes.size() != 1 || liveRes.get(0).kind() != Rep.Kind.LIFTED) {
      return false;
    }
    Map<String, Jstg.Constructor> ctors = doc.constructors();
    if (ctors == null) {
      return false;
    }
    String kStRef = ConcSyncIntrinsic.conKey(UNIT, STREF_MODULE, "STRef");
    String kPair = ConcSyncIntrinsic.conKey(UNIT, TUPLE_MODULE, "(,)");
    if (!ctors.containsKey(kStRef) || !ctors.containsKey(kPair)) {
      return false;
    }
    int ciStRef = cg.cons.computeIfAbsent(kStRef, x -> cg.cons.size());
    int ciPair = cg.cons.computeIfAbsent(kPair, x -> cg.cons.size());

    Codegen.Local lRef = m.local(live.get(0).id());
    Codegen.Local lFn = m.local(live.get(1).id());
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(lRef.slot());
    cb.aload(lFn.slot());
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciStRef);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciPair);
    cb.invokestatic(CD_MUTVAR, "modifyStrictEnter", MT_STRICT_ENTER);
    // FALLBACK (-1) runs the unmodified worker body; any dispatcher status (ENTER while the
    // installed thunk evaluates, RETURN once the resume chain stages the forced result)
    // returns verbatim.
    Label fallback = cb.newLabel();
    cb.dup();
    cb.ldc(ghcjvm.rts.MutVar.STRICT_FALLBACK);
    cb.if_icmpeq(fallback);
    cb.ireturn();
    cb.labelBinding(fallback);
    cb.pop();
    return true;
  }
}
