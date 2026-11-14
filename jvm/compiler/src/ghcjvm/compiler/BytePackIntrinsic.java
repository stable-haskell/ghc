package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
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

/**
 * W20-5 short-list {@code ByteString.pack} intrinsic (codegen half).
 *
 * <p>Wired through {@link ConcSyncIntrinsic#emitFastPathIfApplicable} right
 * after parameter intake, like {@link ListIntrinsic}. Matches the pinned
 * bytestring workers that pack a {@code [Word8]} spine — {@code pack} in
 * {@code Data.ByteString} and {@code packBytes}/
 * {@code unsafePackLenBytes} in {@code Data.ByteString.Internal.Type} —
 * and emits a preamble calling {@link ghcjvm.rts.ByteStringPackOps#tryPackShort}
 * over the already-evaluated spine. DONE (status 2) returns with the packed
 * value in the fiber out-lane; NO_PROGRESS (status 0) falls through to the
 * ordinary STG body, which evaluates any thunks through ordinary
 * evaluation. Every gate is fail-closed: unknown modules, arities, result
 * shapes, or constructor shapes simply skip the preamble.
 */
public final class BytePackIntrinsic {
  private BytePackIntrinsic() {}

  private static final ClassDesc CD_PACK_OPS = ClassDesc.of("ghcjvm.rts.ByteStringPackOps");
  private static final ClassDesc CD_RTS_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_OBJECT = ConstantDescs.CD_Object;
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_OBJECT_ARR =
      ClassDesc.ofDescriptor("[Ljava/lang/Object;");

  private static final MethodTypeDesc MT_PACK =
      MethodTypeDesc.of(
          ConstantDescs.CD_int,
          CD_FIBER,
          CD_OBJECT,
          CD_OBJECT,
          CD_RTS_INFO,
          CD_RTS_INFO,
          CD_OBJECT,
          CD_RTS_INFO,
          CD_RTS_INFO,
          CD_RTS_INFO,
          CD_RTS_INFO,
          ConstantDescs.CD_boolean);

  private static final MethodHandle DOC;
  private static final MethodHandle THIS_CLASS;

  static {
    try {
      MethodHandles.Lookup lookup =
          MethodHandles.privateLookupIn(Codegen.class, MethodHandles.lookup());
      DOC = lookup.findGetter(Codegen.class, "doc", Jstg.Doc.class);
      THIS_CLASS = lookup.findGetter(Codegen.class, "thisClass", ClassDesc.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private enum Kind {
    PACK_SPINE,
    PACK_LEN_SPINE
  }

  /**
   * Emit the pack fast-path preamble when {@code fn} is a supported
   * bytestring pack worker.
   *
   * @return {@code true} when the preamble was emitted (caller still emits
   *     the normal STG body right after as the fallback target);
   *     {@code false} otherwise
   */
  public static boolean emitFastPathIfApplicable(
      Codegen cg, Ident fn, Closure cl, Codegen.Method m) throws Codegen.Failure {
    final Jstg.Doc doc;
    final ClassDesc thisClass;
    try {
      doc = (Jstg.Doc) DOC.invoke(cg);
      thisClass = (ClassDesc) THIS_CLASS.invoke(cg);
    } catch (Throwable t) {
      return false;
    }
    Kind kind = match(doc.module(), fn.name());
    if (kind == null || !cl.free().isEmpty()) {
      return false;
    }
    List<Binder> live = new ArrayList<>();
    for (Binder b : cl.args()) {
      if (Codegen.isVoidFormal(b)) {
        continue;
      }
      live.add(b);
    }
    List<Rep> res = cl.typeReps();
    List<Rep> liveRes =
        res == null ? List.of() : res.stream().filter(r -> !r.isVoid()).toList();
    if (liveRes.size() != 1 || liveRes.get(0) != Rep.LIFTED) {
      return false;
    }
    if (kind == Kind.PACK_SPINE) {
      if (live.size() != 1 || !isLiftedFormal(live.get(0))) {
        return false;
      }
    } else {
      if (live.size() != 2 || !isLiftedFormal(live.get(0)) || !isLiftedFormal(live.get(1))) {
        return false;
      }
    }
    // Resolve every constructor the helper needs, verifying exact field
    // shapes. Units are matched preferentially (same-package first) but
    // never required: the shapes plus module/name gates identify the
    // descriptors, and the helper only builds values of the resolved
    // descriptors.
    Jstg.Constructor cons = findCtor(doc, ":", List.of(Rep.LIFTED, Rep.LIFTED));
    Jstg.Constructor nil = findCtor(doc, "[]", List.of());
    Jstg.Constructor w8 = findCtor(doc, "W8#", List.of(Rep.WORD));
    Jstg.Constructor fptr = findCtor(doc, "ForeignPtr", List.of(Rep.ADDR, Rep.LIFTED));
    Jstg.Constructor plain = findCtor(doc, "PlainPtr", List.of(Rep.LIFTED));
    Jstg.Constructor bsBoxed = findCtor(doc, "BS", List.of(Rep.LIFTED, Rep.INT));
    boolean unpacked = false;
    Jstg.Constructor bs = bsBoxed;
    if (bs == null) {
      bs = findCtor(doc, "BS", List.of(Rep.ADDR, Rep.LIFTED, Rep.INT));
      unpacked = bs != null;
    }
    if (cons == null || nil == null || w8 == null || fptr == null || plain == null || bs == null) {
      return false;
    }
    String kCons = keyOf(doc, cons);
    String kNil = keyOf(doc, nil);
    String kW8 = keyOf(doc, w8);
    String kBs = keyOf(doc, bs);
    String kFptr = keyOf(doc, fptr);
    String kPlain = keyOf(doc, plain);
    if (kCons == null || kNil == null || kW8 == null || kBs == null
        || kFptr == null || kPlain == null) {
      return false;
    }
    int ciCons = cg.cons.computeIfAbsent(kCons, x -> cg.cons.size());
    int ciNil = cg.cons.computeIfAbsent(kNil, x -> cg.cons.size());
    int ciW8 = cg.cons.computeIfAbsent(kW8, x -> cg.cons.size());
    int ciBs = cg.cons.computeIfAbsent(kBs, x -> cg.cons.size());
    int ciFptr = cg.cons.computeIfAbsent(kFptr, x -> cg.cons.size());
    int ciPlain = cg.cons.computeIfAbsent(kPlain, x -> cg.cons.size());
    int siNil = ConcSyncIntrinsic.registerNullary(cg, kNil, doc.constructors());
    CodeBuilder cb = m.cb;
    cb.aload(1);
    if (kind == Kind.PACK_SPINE) {
      Codegen.Local lSpine = m.local(live.get(0).id());
      cb.aload(lSpine.slot());
      cb.aconst_null();
    } else {
      Codegen.Local lLen = m.local(live.get(0).id());
      Codegen.Local lSpine = m.local(live.get(1).id());
      cb.aload(lSpine.slot());
      cb.aload(lLen.slot());
    }
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciCons);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciNil);
    ConcSyncIntrinsic.loadStatic(cb, thisClass, siNil);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciW8);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciBs);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciFptr);
    ConcSyncIntrinsic.loadConsInfo(cb, thisClass, ciPlain);
    if (unpacked) {
      cb.iconst_1();
    } else {
      cb.iconst_0();
    }
    cb.invokestatic(CD_PACK_OPS, "tryPackShort", MT_PACK);
    Label fallback = cb.newLabel();
    cb.dup();
    cb.ifeq(fallback);
    cb.pop();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
    cb.labelBinding(fallback);
    cb.pop();
    return true;
  }

  private static Kind match(String module, String name) {
    if ("Data.ByteString".equals(module) && "pack".equals(name)) {
      return Kind.PACK_SPINE;
    }
    if ("Data.ByteString.Internal.Type".equals(module)) {
      if ("packBytes".equals(name)) {
        return Kind.PACK_SPINE;
      }
      if ("unsafePackLenBytes".equals(name)) {
        return Kind.PACK_LEN_SPINE;
      }
    }
    return null;
  }

  private static boolean isLiftedFormal(Binder b) {
    return b.reps().size() == 1 && b.reps().get(0) == Rep.LIFTED;
  }

  /**
   * Find a constructor by (name, exact field shapes), preferring a
   * same-document-unit entry but accepting any unit (the shape gate, not
   * the unit string, carries the soundness).
   */
  private static Jstg.Constructor findCtor(Jstg.Doc doc, String name, List<Rep> fields) {
    Jstg.Constructor any = null;
    for (Jstg.Constructor c : doc.constructors().values()) {
      if (!name.equals(c.id().name()) || !fields.equals(c.fieldReps())) {
        continue;
      }
      if (doc.unit() != null && doc.unit().equals(c.id().unit())) {
        return c;
      }
      if (any == null) {
        any = c;
      }
    }
    return any;
  }

  /** Constructor-table key for a resolved descriptor (null when unregistered). */
  private static String keyOf(Jstg.Doc doc, Jstg.Constructor c) {
    for (var e : doc.constructors().entrySet()) {
      if (e.getValue() == c) {
        return e.getKey();
      }
    }
    return null;
  }
}
