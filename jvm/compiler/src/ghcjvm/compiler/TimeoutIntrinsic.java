// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * JVM-native fast path for {@code base:System.Timeout.timeout} (WO-W29AZ
 * Deliverable 1).
 *
 * <p>Even when the timed action finishes immediately, base's non-threaded
 * fallback lowers {@code timeout micros act} to a watchdog {@code forkIO}
 * plus an {@code uninterruptibleMask_ (killThread watchdog)} on every call.
 * When the {@code timeout1} worker (or its {@code timeout} wrapper) is
 * entered with a boxed {@code Int} micros and the action closure, this
 * preamble routes through {@code ghcjvm.rts.TimeoutOps.enterTimeout}, which
 * arms a lightweight scheduler timer entry (zero watchdog fibers, zero
 * {@code killThread#} on the fast path) and invokes the action under a
 * token-scoped catch. Any decline ({@code micros < 0}, unboxed shapes the
 * runtime cannot prove, fibers without a scheduler) falls through to the
 * unmodified base body, so semantics stay exact.
 *
 * <p>Wired through {@link ConcSyncIntrinsic#emitFastPathIfApplicable} like
 * the list/bytestring lanes (the single entry-block call site is untouched).
 * Shapes are gated defensively (module, names, arity, reps, constructor
 * presence): any future base reshaping simply misses and runs the base body.
 */
public final class TimeoutIntrinsic {
  private TimeoutIntrinsic() {}

  static final ClassDesc CD_TIMEOUT_OPS = ClassDesc.of("ghcjvm.rts.TimeoutOps");
  static final ClassDesc CD_APPLY = ClassDesc.of("ghcjvm.rts.Apply");
  static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");

  private static final MethodTypeDesc MT_ENTER_TIMEOUT = MethodTypeDesc.of(
      java.lang.constant.ConstantDescs.CD_int,
      CD_FIBER,
      java.lang.constant.ConstantDescs.CD_Object,
      java.lang.constant.ConstantDescs.CD_Object,
      CD_INFO,
      CD_INFO,
      java.lang.constant.ConstantDescs.CD_Object);

  static final String BASE_UNIT_PREFIX = "base";
  static final String MODULE = "System.Timeout";

  static final String UNIT_GHC_INTERNAL = "ghc-internal";
  static final String MODULE_MAYBE = "GHC.Internal.Maybe";
  static final String MODULE_TYPES = "GHC.Internal.Types";

  /**
   * B3: hoisted constructor identity keys. Each is a pure function of
   * constants, so interning them once per class-load removes the per-attempt
   * {@link LinkedHashMap} plus {@code Json.render} inside {@link
   * ConcSyncIntrinsic#conKey}. Values are byte-identical to per-attempt calls.
   */
  private static final String K_JUST =
      ConcSyncIntrinsic.conKey(UNIT_GHC_INTERNAL, MODULE_MAYBE, "Just");
  private static final String K_NOTHING =
      ConcSyncIntrinsic.conKey(UNIT_GHC_INTERNAL, MODULE_MAYBE, "Nothing");
  private static final String K_IHASH =
      ConcSyncIntrinsic.conKey(UNIT_GHC_INTERNAL, MODULE_TYPES, "I#");

  /**
   * B3: live (non-void) formals without per-attempt stream or regrow garbage:
   * one pre-sized list plus a single pass.
   *
   * <p>B3-2: indexed loop — the enhanced-for allocated an {@code Iterator}
   * on every recognition attempt.
   */
  private static List<Jstg.Binder> liveFormals(Jstg.Closure cl) {
    List<Jstg.Binder> args = cl.args();
    List<Jstg.Binder> live = new ArrayList<>(args.size());
    for (int i = 0, n = args.size(); i < n; i++) {
      Jstg.Binder b = args.get(i);
      if (!Codegen.isVoidFormal(b)) {
        live.add(b);
      }
    }
    return live;
  }

  /**
   * B3: live (non-void) result reps without the per-attempt {@code Stream}
   * pipeline the hot dispatcher used to allocate on every miss.
   *
   * <p>B3-2: indexed loop — the enhanced-for allocated an {@code Iterator}
   * on every recognition attempt.
   */
  private static List<Jstg.Rep> liveReps(List<Jstg.Rep> res) {
    if (res == null) {
      return List.of();
    }
    List<Jstg.Rep> out = new ArrayList<>(res.size());
    for (int i = 0, n = res.size(); i < n; i++) {
      Jstg.Rep r = res.get(i);
      if (!r.isVoid()) {
        out.add(r);
      }
    }
    return out;
  }

  static final MethodHandle DOC;
  static final MethodHandle THIS_CLASS;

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

  private static boolean isLiftedFormal(Jstg.Binder b) {
    return b.reps().size() == 1 && b.reps().get(0).kind() == Jstg.Rep.Kind.LIFTED;
  }

  /**
   * Emit the timeout fast-path preamble when {@code fn} is the
   * {@code System.Timeout} {@code timeout}/{@code timeout1} entry.
   *
   * @return {@code true} when the preamble was emitted (the caller still
   *     emits the normal STG body right after as the fallback target);
   *     {@code false} otherwise
   */
  public static boolean emitFastPathIfApplicable(
      Codegen cg, Jstg.Ident fn, Jstg.Closure cl, Codegen.Method m) throws Codegen.Failure {
    String name = fn.name();
    if (!"timeout".equals(name) && !"timeout1".equals(name)) {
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
    if (unit == null || (!unit.equals("base") && !unit.startsWith("base-"))) {
      return false;
    }
    if (!MODULE.equals(doc.module())) {
      return false;
    }
    // Non-void formals only (void/State# formals take no lane, like the intake).
    List<Jstg.Binder> live = liveFormals(cl);
    // timeout1 n f + void#: exactly two lifted formals, one lifted result.
    if (live.size() != 2 || !isLiftedFormal(live.get(0)) || !isLiftedFormal(live.get(1))) {
      return false;
    }
    List<Jstg.Rep> liveRes = liveReps(cl.typeReps());
    if (liveRes.size() != 1 || liveRes.get(0).kind() != Jstg.Rep.Kind.LIFTED) {
      return false;
    }
    Map<String, Jstg.Constructor> ctors = doc.constructors();
    if (ctors == null) {
      return false;
    }
    // B3 hoisted keys (byte-identical to per-attempt conKey calls).
    String kJust = K_JUST;
    String kNothing = K_NOTHING;
    String kIHash = K_IHASH;
    if (!ctors.containsKey(kJust) || !ctors.containsKey(kNothing)
        || !ctors.containsKey(kIHash)) {
      return false;
    }
    int ciJust = cg.cons.computeIfAbsent(kJust, x -> cg.cons.size());
    int ciIHash = cg.cons.computeIfAbsent(kIHash, x -> cg.cons.size());
    int siNothing = ConcSyncIntrinsic.registerNullary(cg, kNothing, ctors);

    Codegen.Local lN = m.local(live.get(0).id());
    Codegen.Local lF = m.local(live.get(1).id());
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(lN.slot());
    cb.aload(lF.slot());
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciIHash);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciJust);
    ConcSyncIntrinsic.loadStatic(cb, thisClass, siNothing);
    cb.invokestatic(CD_TIMEOUT_OPS, "enterTimeout", MT_ENTER_TIMEOUT);
    // FALLBACK (-1) runs the unmodified base body; any dispatcher status
    // returns verbatim (RETURN carries Nothing for micros == 0, otherwise
    // the invoked action's status with catch frames installed).
    Label fallback = cb.newLabel();
    cb.dup();
    cb.ldc(ghcjvm.rts.TimeoutOps.FALLBACK);
    cb.if_icmpeq(fallback);
    cb.ireturn();
    cb.labelBinding(fallback);
    cb.pop();
    return true;
  }
}
