// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_String;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/**
 * Whole-module emitter for the finished-method carrier (slice 2): joins
 * five decoded finished methods plus their module envelope into one
 * {@code Code} subclass, mirroring the exact shapes the current
 * {@code Codegen} emits.
 *
 * <p>The writer owns no STG and performs no Java-side semantic inference:
 * every label, index, owner, name, descriptor, and table position travels
 * from the supplied {@link ModuleSpec}; anything unlisted refuses with
 * {@link FinishedModuleReplay.FinishedRefused}. Per-method bytecode is
 * replayed mechanically through {@link FinishedModuleReplay#replay} with
 * the five methods as their own module context, exactly as the scaffold
 * join reuses {@code validateFinishedMethod} with the methods as their own
 * context.
 *
 * <p>Codegen-mirrored shapes (all line numbers are the base-tree
 * {@code jvm/compiler/src/ghcjvm/compiler/Codegen.java}):
 *
 * <ul>
 *   <li>Class flags {@code PUBLIC|FINAL|SUPER} with superclass
 *       {@code ghcjvm.rts.Code}: {@code buildClass}, lines 711-713.</li>
 *   <li>Fields {@code infos}, {@code imports}, {@code statics},
 *       {@code cons} ({@code Info[]}, {@code Info[]},
 *       {@code Object[]}, {@code Info[]}, all private final): lines
 *       714-717.</li>
 *   <li>One private {@code (Fiber)I} method per method, named from the
 *       recorded method name: the per-block loop, line 726. The method
 *       descriptor travels verbatim from the recorded
 *       {@code (Lghcjvm/rts/Fiber;)I}.</li>
 *   <li>Constructor {@code (Info[],Object[],Info[])V} storing
 *       imports/statics/cons, building the {@code infos} array, and
 *       registering the CAF cell through
 *       {@code CafRegistry.RUNTIME.putIfAbsent}: {@code constructorSingle},
 *       lines 760-801.</li>
 *   <li>{@code run(int,Fiber)I} dispatch with a tableswitch over the
 *       recorded info labels and the bad-label tail calling
 *       {@code Fiber.fault("no block with this label")}: {@code runSingle},
 *       lines 973-1003. The single-module slice never shards, so the
 *       sharded range helpers ({@code runSharded}, lines 1014-1029) are
 *       out of scope; no string-keyed dispatch exists at runtime.</li>
 *   <li>{@code info(int)Info} lookup reading {@code infos} by direct
 *       index: lines 743-748. No bounds check is emitted there, so none
 *       is emitted here; a bad label faults in {@code aaload}.</li>
 *   <li>Per-entry {@code Info} construction ({@code blockWithFormal},
 *       {@code block}, {@code thunkBlock} operand order):
 *       {@code emitBlockInfo}, lines 862-887, and
 *       {@code emitThunkBlockInfo}, lines 895-907.</li>
 * </ul>
 *
 * <p>Read-but-unverifiable substitutions, flagged for the later slice that
 * owns the real RTS sources (the {@code Info} factory signatures below
 * are taken from the call sites alone; the kind constants are verified
 * against {@code rts/Abi.java}):
 *
 * <ul>
 *   <li>The {@code Abi} kind integer passed to {@code block}/{@code
 *       blockWithFormal} is the {@code rts/Abi.java} constant for the
 *       recorded kind (FUNCTION 1, RETURN_POINT 2). The THUNK path is
 *       exact: there the kind constant is replaced by the capture proof
 *       bit (line 895 comment), which travels from the record.</li>
 *   <li>The four lane counts map incoming-to-args and saved-to-slots
 *       ({@code wordArgs=incomingW}, {@code refArgs=incomingR},
 *       {@code wordSlots=savedW}, {@code refSlots=savedR}). Every count is
 *       pinned to zero for this slice, so the choice is unobservable in
 *       the emitted bytes.</li>
 *   <li>The CAF registry key prefix is the recorded binding module
 *       ({@code binding.module + "." + key}); {@code Codegen} line 791
 *       uses {@code doc.module()}, whose value for this slice is the same
 *       recorded {@code Main}.</li>
 * </ul>
 */
public final class ModuleCodeWriter {
  private ModuleCodeWriter() {}

  /** Binary name of {@code ghcjvm.rts.Code}, the module superclass. */
  private static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");

  /** Binary name of {@code ghcjvm.rts.Info}. */
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");

  /** Binary name of {@code ghcjvm.rts.Fiber}. */
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  /** Binary name of {@code ghcjvm.rts.Thunk}. */
  private static final ClassDesc CD_THUNK = ClassDesc.of("ghcjvm.rts.Thunk");

  /** Binary name of {@code ghcjvm.rts.CafRegistry}. */
  private static final ClassDesc CD_CAF_REGISTRY = ClassDesc.of("ghcjvm.rts.CafRegistry");

  /** {@code Info[]} field type (Codegen line 291). */
  private static final ClassDesc CD_INFO_ARR = CD_INFO.arrayType();

  /** {@code Object[]} field type (Codegen line 292). */
  private static final ClassDesc CD_OBJECT_ARR = CD_Object.arrayType();

  /** {@code Thunk.cafThunk} type (Codegen line 306). */
  private static final MethodTypeDesc MT_THUNK_CAF = MethodTypeDesc.of(CD_THUNK, CD_INFO);

  /** {@code CafRegistry.putIfAbsent} type (Codegen lines 334-335). */
  private static final MethodTypeDesc MT_CAF_PUT =
      MethodTypeDesc.of(CD_Object, CD_String, CD_Object);

  /** Public entry dispatcher type {@code (int,Fiber)I} (Codegen line 974). */
  private static final MethodTypeDesc MT_RUN =
      MethodTypeDesc.of(CD_int, CD_int, CD_FIBER);

  /** Public info lookup type {@code (int)Info} (Codegen line 743). */
  private static final MethodTypeDesc MT_INFO_LOOKUP =
      MethodTypeDesc.of(CD_INFO, CD_int);

  /** {@code Info.blockWithFormal} type (Codegen lines 299-301). */
  private static final MethodTypeDesc MT_INFO_BLOCK_WITH_FORMAL =
      MethodTypeDesc.of(
          CD_INFO, CD_CODE, CD_int, CD_int, CD_String, CD_int, CD_int, CD_int, CD_int,
          CD_int);

  /** {@code Info.block} type (Codegen lines 297-298). */
  private static final MethodTypeDesc MT_INFO_BLOCK =
      MethodTypeDesc.of(
          CD_INFO, CD_CODE, CD_int, CD_int, CD_String, CD_int, CD_int, CD_int, CD_int);

  /** {@code Info.thunkBlock} type (Codegen lines 303-305). */
  private static final MethodTypeDesc MT_INFO_THUNK_BLOCK =
      MethodTypeDesc.of(
          CD_INFO, CD_CODE, CD_int, CD_String, CD_int, CD_int, CD_int, CD_int,
          CD_boolean);

  /**
   * The small explicit module record the writer consumes: the owner binary
   * name, the five decoded finished methods with their infos, the three
   * resolved import identities, the four resolved static identities in
   * first-use order, the six data-binding identities in document order,
   * and the integer entry label the runtime {@code run(int,Fiber)}
   * dispatcher switches on. No string dispatch keys exist at runtime.
   */
  public record ModuleSpec(
      String ownerBinaryName,
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<FinishedModuleReplay.Binding> imports,
      List<FinishedModuleReplay.Binding> statics,
      List<FinishedModuleReplay.Binding> dataBindings,
      int entryLabel) {
    /** Compact constructor canonicalizing null rejection and copies. */
    public ModuleSpec {
      Objects.requireNonNull(ownerBinaryName, "spec.ownerBinaryName");
      Objects.requireNonNull(methods, "spec.methods");
      Objects.requireNonNull(imports, "spec.imports");
      Objects.requireNonNull(statics, "spec.statics");
      Objects.requireNonNull(dataBindings, "spec.dataBindings");
      methods = List.copyOf(methods);
      imports = List.copyOf(imports);
      statics = List.copyOf(statics);
      dataBindings = List.copyOf(dataBindings);
    }
  }

  /** Makes one pinned seven-field binding identity. */
  private static FinishedModuleReplay.Binding id(String unit, String module, String name) {
    return new FinishedModuleReplay.Binding(
        "binding", unit, module, name, "v", null, null);
  }

  /**
   * The pinned callable-import triple in document order, mirroring
   * {@code ModuleScaffold.expectedImports}.
   */
  private static final List<FinishedModuleReplay.Binding> EXPECTED_IMPORTS = List.of(
      id("ghc-internal", "GHC.Internal.CString", "unpackCString#"),
      id("ghc-internal", "GHC.Internal.IO.Handle.Text", "hPutStr2"),
      id("ghc-internal", "GHC.Internal.TopHandler", "runMainIO1"));

  /**
   * The pinned statics in first-use order, mirroring
   * {@code ModuleScaffold.expectedStatics}.
   */
  private static final List<FinishedModuleReplay.Binding> EXPECTED_STATICS = List.of(
      id("main", "Main", "main3"),
      id("ghc-internal", "GHC.Internal.IO.Handle.FD", "stdout"),
      id("main", "Main", "main2"),
      id("ghc-internal", "GHC.Internal.Types", "True"));

  /** The erased external: {@code void#} has no physical value in either table. */
  private static final FinishedModuleReplay.Binding VOID_ERASED =
      id("ghc-internal", "GHC.Internal.Prim", "void#");

  /** One joined CAF registration: registry key, statics slot, info slot. */
  private record CafSlot(String key, int staticsIndex, int infoIndex) {}

  /** Validated emission inputs: internal owner, class, methods, CAF slot. */
  private record Parts(
      ClassDesc thisClass,
      List<FinishedModuleReplay.FinishedMethod> methods,
      CafSlot caf) {}

  /**
   * Builds the module {@code ClassFile} bytes for the given spec.
   *
   * @param spec the explicit module record; every label, index, owner,
   *     and descriptor travels from it
   * @return the class bytes, parseable by {@code ClassFile.of().parse}
   */
  public static byte[] build(ModuleSpec spec) {
    if (spec == null) {
      throw new FinishedModuleReplay.FinishedRefused("module needs a spec");
    }
    Parts parts = join(spec);
    try {
      return ClassFile.of().build(parts.thisClass(), clb -> buildClass(clb, parts));
    } catch (FinishedModuleReplay.FinishedRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module emission failed: " + e.getMessage());
    }
  }

  /**
   * Joins the spec into validated emission inputs. Mirrors the
   * {@code ModuleScaffold.assembleModule} gates: owner agreement, method
   * count and document order, dispatch-key uniqueness, entry resolution,
   * hash agreement, table layout, per-method verification with the five
   * as their own module context, per-position info agreement, and the
   * single CAF join.
   */
  private static Parts join(ModuleSpec spec) {
    if (spec.ownerBinaryName().isBlank()
        || spec.ownerBinaryName().contains("/")
        || spec.ownerBinaryName().contains(";")
        || spec.ownerBinaryName().contains("[")) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module owner is not a binary name: " + spec.ownerBinaryName());
    }
    // Inverse of Codegen.classNameOf (line 478-480) for this slice:
    // "hs.main.Main" to the internal "hs/main/Main".
    String internalOwner = spec.ownerBinaryName().replace('.', '/');
    List<FinishedModuleReplay.FinishedMethod> methods = spec.methods();
    if (methods.size() != 5) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module needs exactly the five tail methods b0..b4, got " + methods.size());
    }
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      if (!internalOwner.equals(m.owner())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "foreign method owner: " + m.owner() + "." + m.name());
      }
    }
    for (int n = 0; n < 5; n++) {
      if (!methods.get(n).name().equals("b" + n)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "module methods are not b0..b4 in document order at position " + n);
      }
    }
    Set<String> keys = new LinkedHashSet<>();
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      keys.add(dispatchKey(m));
    }
    if (keys.size() != 5) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module dispatch keys are not unique");
    }
    if (spec.entryLabel() < 0 || spec.entryLabel() >= methods.size()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "unknown entry label: " + spec.entryLabel());
    }
    String docHash = methods.get(0).docHash();
    String srcHash = methods.get(0).srcHash();
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      if (!docHash.equals(m.docHash()) || !srcHash.equals(m.srcHash())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "module method provenance disagrees at " + m.owner() + "." + m.name());
      }
    }
    if (!spec.imports().equals(EXPECTED_IMPORTS)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module imports table is not the callable triple in document order");
    }
    if (spec.statics().size() != 4
        || new LinkedHashSet<>(spec.statics()).size() != 4) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module statics table is not four distinct identities");
    }
    if (spec.statics().contains(VOID_ERASED)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module statics table carries the erased void#");
    }
    if (!spec.statics().equals(EXPECTED_STATICS)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module statics layout disagrees with first-use order");
    }
    if (spec.dataBindings().size() != 6
        || new LinkedHashSet<>(spec.dataBindings()).size() != 6) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module needs exactly six distinct data bindings");
    }
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      FinishedModuleReplay.verify(m, methods);
    }
    for (int n = 0; n < 5; n++) {
      checkScaffoldAgreement(methods.get(n), n);
    }
    return new Parts(ClassDesc.of(spec.ownerBinaryName()), methods, joinCaf(spec, methods));
  }

  /**
   * Per-position info agreement, mirroring
   * {@code ModuleScaffold.checkMethod}: exactly one owned info whose
   * index is the position, {@code b0} the THUNK of formal 0 and the rest
   * FUNCTIONs of formal 1, with no incoming or saved words and no full
   * capture.
   */
  private static void checkScaffoldAgreement(
      FinishedModuleReplay.FinishedMethod method, int position) {
    String ctx = "module." + method.name();
    if (method.infos().size() != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "method does not declare exactly one info at " + ctx);
    }
    FinishedModuleReplay.MethodInfo info = method.infos().get(0);
    if (info.index() != position) {
      throw new FinishedModuleReplay.FinishedRefused(
          "info index disagrees at " + ctx);
    }
    FinishedModuleReplay.InfoKind wantKind =
        position == 0
            ? FinishedModuleReplay.InfoKind.THUNK
            : FinishedModuleReplay.InfoKind.FUNCTION;
    if (!info.kind().equals(wantKind)) {
      throw new FinishedModuleReplay.FinishedRefused("info kind disagrees at " + ctx);
    }
    int wantFormal = position == 0 ? 0 : 1;
    if (info.formalArity() != wantFormal) {
      throw new FinishedModuleReplay.FinishedRefused(
          "info arity disagrees at " + ctx);
    }
    if (info.incomingW() != 0 || info.incomingR() != 0 || info.savedW() != 0
        || info.savedR() != 0 || info.captureWordsFullWidth()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "info word counts disagree at " + ctx);
    }
  }

  /**
   * The single CAF join: exactly one method binding lives in the statics
   * table. The registry key is the recorded binding module plus the
   * binder key, the statics slot is the identity position, and the info
   * slot is the method's recorded info index.
   */
  private static CafSlot joinCaf(
      ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods) {
    List<FinishedModuleReplay.FinishedMethod> owners = new ArrayList<>();
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      if (spec.statics().contains(m.binding())) {
        owners.add(m);
      }
    }
    if (owners.size() != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module CAF join is not exactly one static-bound method, got " + owners.size());
    }
    FinishedModuleReplay.FinishedMethod cafMethod = owners.get(0);
    return new CafSlot(
        cafMethod.binding().module() + "." + cafMethod.binding().name(),
        spec.statics().indexOf(cafMethod.binding()),
        cafMethod.infos().get(0).index());
  }

  /**
   * The recorded dispatch key of one method: its binding module plus its
   * binding name (for example {@code Main.main}). Keys only prove the
   * five methods are distinct bindings; runtime dispatch switches on the
   * integer info labels, never on these strings.
   */
  private static String dispatchKey(FinishedModuleReplay.FinishedMethod method) {
    String module = method.binding().module();
    String name = method.binding().name();
    if (module.isEmpty() || name.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "method binding has an empty dispatch key at "
              + method.owner() + "." + method.name());
    }
    return module + "." + name;
  }

  /**
   * Maps the recorded info kind to the integer {@code Abi} kind constant
   * the {@code block}/{@code blockWithFormal} factories take at Codegen
   * lines 869 and 870: {@code rts/Abi.java} lines 39-44 pin
   * {@code FUNCTION = 1} and {@code RETURN_POINT = 2} (THUNK is 6, but
   * the THUNK factory path never calls this: there the kind is replaced
   * by the proof bit). Anything else refuses instead of emitting a
   * guessed constant.
   */
  private static int kindCode(FinishedModuleReplay.InfoKind kind) {
    if (kind.equals(FinishedModuleReplay.InfoKind.FUNCTION)) {
      return 1; // Abi.FUNCTION.
    }
    if (kind.equals(FinishedModuleReplay.InfoKind.RETURN_POINT)) {
      return 2; // Abi.RETURN_POINT.
    }
    throw new FinishedModuleReplay.FinishedRefused(
        "unsupported info kind for block: " + kind);
  }

  /** Emits the class flags, superclass, fields, methods, and dispatch. */
  private static void buildClass(ClassBuilder clb, Parts parts) {
    ClassDesc thisClass = parts.thisClass();
    List<FinishedModuleReplay.FinishedMethod> methods = parts.methods();
    // Codegen.buildClass lines 712-713.
    clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
    clb.withSuperclass(CD_CODE);
    // Codegen.buildClass lines 714-717.
    clb.withField("infos", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    clb.withField("imports", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    clb.withField("statics", CD_OBJECT_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    clb.withField("cons", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    // One private method per finished method (Codegen line 726): the
    // descriptor travels verbatim from the recorded method, and the body
    // replays through FinishedModuleReplay with the five as module
    // context.
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      MethodTypeDesc mt = MethodTypeDesc.ofDescriptor(m.descriptor());
      clb.withMethodBody(m.name(), mt, ClassFile.ACC_PRIVATE,
          cb -> FinishedModuleReplay.replay(cb, m, methods));
    }
    emitConstructor(clb, parts);
    emitRun(clb, parts);
    emitInfoLookup(clb, parts);
  }

  /**
   * Emits the public {@code (Info[],Object[],Info[])V} constructor. This
   * mirrors {@code Codegen.constructorSingle} (lines 760-801) step for
   * step: superclass call, imports/statics/cons stores, the
   * {@code infos} array fill, and the single joined CAF registration
   * through {@code CafRegistry.RUNTIME.putIfAbsent}. No null-skip: an
   * unresolvable CAF slot refuses at the join, never at emission.
   */
  private static void emitConstructor(ClassBuilder clb, Parts parts) {
    ClassDesc thisClass = parts.thisClass();
    CafSlot caf = parts.caf();
    // Codegen line 761.
    MethodTypeDesc mt =
        MethodTypeDesc.of(CD_void, CD_INFO_ARR, CD_OBJECT_ARR, CD_INFO_ARR);
    clb.withMethodBody("<init>", mt, ClassFile.ACC_PUBLIC, cb -> {
      cb.aload(0); // Codegen line 763.
      cb.invokespecial(CD_CODE, "<init>", MethodTypeDesc.of(CD_void)); // Line 764.
      cb.aload(0); // Line 765.
      cb.aload(1); // Line 766.
      cb.putfield(thisClass, "imports", CD_INFO_ARR); // Line 767.
      cb.aload(0); // Line 768.
      cb.aload(2); // Line 769.
      cb.putfield(thisClass, "statics", CD_OBJECT_ARR); // Line 770.
      cb.aload(0); // Line 771.
      cb.aload(3); // Line 772.
      cb.putfield(thisClass, "cons", CD_INFO_ARR); // Line 773.
      cb.aload(0); // Line 774.
      cb.ldc(parts.methods().size()); // Line 775.
      cb.anewarray(CD_INFO); // Line 776.
      for (FinishedModuleReplay.FinishedMethod m : parts.methods()) {
        cb.dup(); // Line 778.
        emitMethodInfo(cb, thisClass, m); // Line 779.
      }
      cb.putfield(thisClass, "infos", CD_INFO_ARR); // Line 781.
      // CAF statics (Codegen line 782): the joined slot. Operand order
      // mirrors lines 788-798 exactly.
      cb.aload(2); // Line 788: the statics parameter.
      cb.ldc(caf.staticsIndex()); // Line 789.
      cb.getstatic(CD_CAF_REGISTRY, "RUNTIME", CD_CAF_REGISTRY); // Line 790.
      cb.ldc(caf.key()); // Line 791: recorded binding module plus key.
      cb.aload(0); // Line 792.
      cb.getfield(thisClass, "infos", CD_INFO_ARR); // Line 793.
      cb.ldc(caf.infoIndex()); // Line 794.
      cb.aaload(); // Line 795.
      cb.invokestatic(CD_THUNK, "cafThunk", MT_THUNK_CAF); // Line 796.
      cb.invokevirtual(CD_CAF_REGISTRY, "putIfAbsent", MT_CAF_PUT); // Line 797.
      cb.aastore(); // Line 798.
      cb.return_(); // Line 800.
    });
  }

  /**
   * Emits one {@code infos} array entry. The operand order mirrors
   * {@code Codegen.emitBlockInfo} (lines 862-887) and
   * {@code emitThunkBlockInfo} (lines 895-907); every operand travels
   * from the recorded {@code MethodInfo}.
   */
  private static void emitMethodInfo(
      CodeBuilder cb, ClassDesc thisClass, FinishedModuleReplay.FinishedMethod method) {
    FinishedModuleReplay.MethodInfo info = method.infos().get(0);
    int label = info.index();
    if (info.kind().equals(FinishedModuleReplay.InfoKind.THUNK)) {
      // Lines 896-906. The factory carries no formal slot; a nonzero
      // formal refuses at the join instead of being silently dropped.
      cb.ldc(label); // Line 896: array slot.
      cb.aload(0); // Line 897.
      cb.ldc(label); // Line 898.
      cb.ldc(info.name()); // Line 899.
      cb.ldc(info.incomingW()); // Line 900.
      cb.ldc(info.incomingR()); // Line 901.
      cb.ldc(info.savedW()); // Line 902.
      cb.ldc(info.savedR()); // Line 903.
      cb.ldc(info.captureWordsFullWidth() ? 1 : 0); // Line 904: proof bit.
      cb.invokestatic(CD_INFO, "thunkBlock", MT_INFO_THUNK_BLOCK); // Line 905.
      cb.aastore(); // Line 906.
      return;
    }
    cb.ldc(label); // Line 867: array slot.
    cb.aload(0); // Line 868.
    cb.ldc(label); // Line 869.
    cb.ldc(kindCode(info.kind())); // Line 870.
    cb.ldc(info.name()); // Line 871.
    cb.ldc(info.incomingW()); // Line 872.
    cb.ldc(info.incomingR()); // Line 873.
    if (info.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION)) {
      cb.ldc(info.formalArity()); // Line 877.
      cb.ldc(info.savedW()); // Line 878.
      cb.ldc(info.savedR()); // Line 879.
      cb.invokestatic(CD_INFO, "blockWithFormal", MT_INFO_BLOCK_WITH_FORMAL); // 880.
    } else {
      cb.ldc(info.savedW()); // Line 882.
      cb.ldc(info.savedR()); // Line 883.
      cb.invokestatic(CD_INFO, "block", MT_INFO_BLOCK); // Line 884.
    }
    cb.aastore(); // Line 886.
  }

  /**
   * Emits the public {@code run(int,Fiber)I} dispatcher. One tableswitch
   * arm per recorded info label invokes the matching private method
   * (Codegen {@code runSingle} lines 984-997 shape); the bad-label tail
   * mirrors lines 998-1002 exactly. Case values and targets both travel
   * from the recorded methods.
   */
  private static void emitRun(ClassBuilder clb, Parts parts) {
    ClassDesc thisClass = parts.thisClass();
    clb.withMethodBody("run", MT_RUN, ClassFile.ACC_PUBLIC, cb -> {
      Label bad = cb.newLabel();
      List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
      List<Label> targets = new ArrayList<>();
      for (FinishedModuleReplay.FinishedMethod m : parts.methods()) {
        Label arm = cb.newLabel();
        targets.add(arm);
        cases.add(java.lang.classfile.instruction.SwitchCase.of(
            m.infos().get(0).index(), arm));
      }
      cb.iload(1); // Line 984.
      cb.tableswitch(0, parts.methods().size() - 1, bad, cases); // Line 989.
      for (int i = 0; i < parts.methods().size(); i++) {
        FinishedModuleReplay.FinishedMethod m = parts.methods().get(i);
        cb.labelBinding(targets.get(i)); // Line 992.
        cb.aload(0); // Line 993.
        cb.aload(2); // Line 994.
        cb.invokevirtual(
            thisClass, m.name(), MethodTypeDesc.ofDescriptor(m.descriptor())); // 995.
        cb.ireturn(); // Line 996.
      }
      cb.labelBinding(bad); // Line 998.
      cb.aload(2); // Line 999.
      cb.ldc("no block with this label"); // Line 1000.
      cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String)); // 1001.
      cb.ireturn(); // Line 1002.
    });
  }

  /**
   * Emits the public {@code info(int)Info} lookup: the direct indexed
   * read of {@code infos} (Codegen lines 743-748 shape). No bounds check
   * is emitted there, so none is emitted here.
   */
  private static void emitInfoLookup(ClassBuilder clb, Parts parts) {
    ClassDesc thisClass = parts.thisClass();
    clb.withMethodBody("info", MT_INFO_LOOKUP, ClassFile.ACC_PUBLIC, cb -> {
      cb.aload(0); // Line 744.
      cb.getfield(thisClass, "infos", CD_INFO_ARR); // Line 745.
      cb.iload(1); // Line 746.
      cb.aaload(); // Line 747.
      cb.areturn(); // Line 748.
    });
  }
}
