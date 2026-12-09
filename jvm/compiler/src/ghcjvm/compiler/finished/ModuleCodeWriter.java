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
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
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
 *       {@code emitThunkBlockInfo}, lines 895-907. The resume half
 *       of an admitted entry/resume pair takes {@code blockWithFormal}
 *       with its recorded formal (0 for the legacy generic profile, 1
 *       for the frozen pair profile) for the single incoming result
 *       word.</li>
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
 *   <li>The CAF registry key is the recorded binding module plus the
 *       canonical full-identity render ({@code binding.module + "." +
 *       key}); {@code Codegen} line 791 uses {@code doc.module()}, whose
 *       value for this slice is the same recorded {@code Main}, and the
 *       Linker resolves the resident under {@code cafKey(module, key) =
 *       module + "." + key} where {@code key} is the {@code Json.render}
 *       of the full identity map. The old {@code module + "." + name}
 *       resident never matches that lookup.</li>
 * </ul>
 *
 * <p>Scope: these joins are dispatch-shape controls only — they pin
 * which labels dispatch to which roles with which recorded geometry,
 * not frame execution.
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
   * name, the five decoded finished methods with their infos, the five
   * expected full method bindings in b0..b4 order, resolved import
   * identities, static identities in first-use order, data-binding
   * identities in document order, constructor identities in manifest
   * order, and the
   * integer entry label the runtime {@code run(int,Fiber)} dispatcher
   * switches on. No string dispatch keys exist at runtime.
   */
  public record ModuleSpec(
      String ownerBinaryName,
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<FinishedModuleReplay.Binding> methodBindings,
      List<FinishedModuleReplay.Binding> imports,
      List<FinishedModuleReplay.Binding> statics,
      List<FinishedModuleReplay.Binding> dataBindings,
      int entryLabel,
      String ownerModule,
      List<FinishedModuleReplay.Binding> constructorBindings,
      List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos,
      List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos,
      List<FinishedModuleReplay.SpineMethodScope> spineScopes,
      List<CapturedThunkInfoContext> capturedThunkInfos,
      List<MainGroupInfoContext> mainGroupInfos) {
    /** Existing internal callers have no private-info context. */
    public ModuleSpec(String ownerBinaryName,
        List<FinishedModuleReplay.FinishedMethod> methods,
        List<FinishedModuleReplay.Binding> methodBindings,
        List<FinishedModuleReplay.Binding> imports,
        List<FinishedModuleReplay.Binding> statics,
        List<FinishedModuleReplay.Binding> dataBindings, int entryLabel,
        String ownerModule, List<FinishedModuleReplay.Binding> constructorBindings) {
      this(ownerBinaryName, methods, methodBindings, imports, statics, dataBindings,
          entryLabel, ownerModule, constructorBindings, List.of(), List.of(), List.of(), List.of(), List.of(), List.of(), List.of(), List.of(), List.of());
    }

    /** Existing typed-context callers without constructor-layout consumers. */
    public ModuleSpec(String ownerBinaryName,
        List<FinishedModuleReplay.FinishedMethod> methods,
        List<FinishedModuleReplay.Binding> methodBindings,
        List<FinishedModuleReplay.Binding> imports,
        List<FinishedModuleReplay.Binding> statics,
        List<FinishedModuleReplay.Binding> dataBindings, int entryLabel,
        String ownerModule, List<FinishedModuleReplay.Binding> constructorBindings,
        List<PrivateInfoContext> privateInfos, List<LexicalInfoContext> lexicalInfos,
        List<BodyLiteralContext> bodyLiterals) {
      this(ownerBinaryName, methods, methodBindings, imports, statics, dataBindings,
          entryLabel, ownerModule, constructorBindings, privateInfos, lexicalInfos,
          bodyLiterals, List.of(), List.of(), List.of(), List.of(), List.of(), List.of());
    }

    public ModuleSpec(String ownerBinaryName,
        List<FinishedModuleReplay.FinishedMethod> methods,
        List<FinishedModuleReplay.Binding> methodBindings,
        List<FinishedModuleReplay.Binding> imports,
        List<FinishedModuleReplay.Binding> statics,
        List<FinishedModuleReplay.Binding> dataBindings, int entryLabel,
        String ownerModule, List<FinishedModuleReplay.Binding> constructorBindings,
        List<PrivateInfoContext> privateInfos, List<LexicalInfoContext> lexicalInfos,
        List<BodyLiteralContext> bodyLiterals, List<ConstructorLayoutContext> constructorLayouts) {
      this(ownerBinaryName, methods, methodBindings, imports, statics, dataBindings,
          entryLabel, ownerModule, constructorBindings, privateInfos, lexicalInfos,
          bodyLiterals, constructorLayouts, List.of(), List.of(), List.of(), List.of(), List.of());
    }

    /** Existing algebraic-context callers carry no local Function rows. */
    public ModuleSpec(String ownerBinaryName,
        List<FinishedModuleReplay.FinishedMethod> methods,
        List<FinishedModuleReplay.Binding> methodBindings,
        List<FinishedModuleReplay.Binding> imports,
        List<FinishedModuleReplay.Binding> statics,
        List<FinishedModuleReplay.Binding> dataBindings, int entryLabel,
        String ownerModule, List<FinishedModuleReplay.Binding> constructorBindings,
        List<PrivateInfoContext> privateInfos, List<LexicalInfoContext> lexicalInfos,
        List<BodyLiteralContext> bodyLiterals, List<ConstructorLayoutContext> constructorLayouts,
        List<AlgebraicInfoContext> algebraicInfos) {
      this(ownerBinaryName, methods, methodBindings, imports, statics, dataBindings,
          entryLabel, ownerModule, constructorBindings, privateInfos, lexicalInfos,
          bodyLiterals, constructorLayouts, algebraicInfos, List.of(), List.of(), List.of(), List.of());
    }

    /** Existing local-function callers carry no spine scopes. */
    public ModuleSpec(String ownerBinaryName,
        List<FinishedModuleReplay.FinishedMethod> methods,
        List<FinishedModuleReplay.Binding> methodBindings,
        List<FinishedModuleReplay.Binding> imports,
        List<FinishedModuleReplay.Binding> statics,
        List<FinishedModuleReplay.Binding> dataBindings, int entryLabel,
        String ownerModule, List<FinishedModuleReplay.Binding> constructorBindings,
        List<PrivateInfoContext> privateInfos, List<LexicalInfoContext> lexicalInfos,
        List<BodyLiteralContext> bodyLiterals, List<ConstructorLayoutContext> constructorLayouts,
        List<AlgebraicInfoContext> algebraicInfos,
        List<LocalFunctionInfoContext> localFunctionInfos) {
      this(ownerBinaryName, methods, methodBindings, imports, statics, dataBindings,
          entryLabel, ownerModule, constructorBindings, privateInfos, lexicalInfos,
          bodyLiterals, constructorLayouts, algebraicInfos, localFunctionInfos, List.of(), List.of(), List.of());
    }

    /** Existing callers carrying closed thunk contexts have no lexical metadata. */
    public ModuleSpec(String ownerBinaryName,
        List<FinishedModuleReplay.FinishedMethod> methods,
        List<FinishedModuleReplay.Binding> methodBindings,
        List<FinishedModuleReplay.Binding> imports,
        List<FinishedModuleReplay.Binding> statics,
        List<FinishedModuleReplay.Binding> dataBindings, int entryLabel,
        String ownerModule, List<FinishedModuleReplay.Binding> constructorBindings,
        List<PrivateInfoContext> privateInfos) {
      this(ownerBinaryName, methods, methodBindings, imports, statics, dataBindings,
          entryLabel, ownerModule, constructorBindings, privateInfos, List.of(), List.of(), List.of(), List.of(), List.of());
    }

    /** Existing internal callers have no constructor-read context. */
    public ModuleSpec(String ownerBinaryName,
        List<FinishedModuleReplay.FinishedMethod> methods,
        List<FinishedModuleReplay.Binding> methodBindings,
        List<FinishedModuleReplay.Binding> imports,
        List<FinishedModuleReplay.Binding> statics,
        List<FinishedModuleReplay.Binding> dataBindings, int entryLabel,
        String ownerModule) {
      this(ownerBinaryName, methods, methodBindings, imports, statics, dataBindings,
          entryLabel, ownerModule, List.of(), List.of(), List.of(), List.of(), List.of());
    }

    /** Legacy exact-profile API retains its historical CAF key bytes. */
    public ModuleSpec(String ownerBinaryName,
        List<FinishedModuleReplay.FinishedMethod> methods,
        List<FinishedModuleReplay.Binding> methodBindings,
        List<FinishedModuleReplay.Binding> imports,
        List<FinishedModuleReplay.Binding> statics,
        List<FinishedModuleReplay.Binding> dataBindings, int entryLabel) {
      this(ownerBinaryName, methods, methodBindings, imports, statics, dataBindings, entryLabel, null);
    }

    /** Compact constructor canonicalizing null rejection and copies. */
    public ModuleSpec {
      Objects.requireNonNull(ownerBinaryName, "spec.ownerBinaryName");
      if (ownerModule != null && ownerModule.isBlank()) {
        throw new FinishedModuleReplay.FinishedRefused("explicit owner module is empty");
      }
      Objects.requireNonNull(methods, "spec.methods");
      Objects.requireNonNull(methodBindings, "spec.methodBindings");
      Objects.requireNonNull(imports, "spec.imports");
      Objects.requireNonNull(statics, "spec.statics");
      Objects.requireNonNull(dataBindings, "spec.dataBindings");
      Objects.requireNonNull(constructorBindings, "spec.constructorBindings");
      Objects.requireNonNull(privateInfos, "spec.privateInfos");
      Objects.requireNonNull(lexicalInfos, "spec.lexicalInfos");
      Objects.requireNonNull(bodyLiterals, "spec.bodyLiterals");
      Objects.requireNonNull(constructorLayouts, "spec.constructorLayouts");
      Objects.requireNonNull(algebraicInfos, "spec.algebraicInfos");
      Objects.requireNonNull(localFunctionInfos, "spec.localFunctionInfos");
      Objects.requireNonNull(spineScopes, "spec.spineScopes");
      Objects.requireNonNull(capturedThunkInfos, "spec.capturedThunkInfos");
      Objects.requireNonNull(mainGroupInfos, "spec.mainGroupInfos");
      methods = List.copyOf(methods);
      methodBindings = List.copyOf(methodBindings);
      imports = List.copyOf(imports);
      statics = List.copyOf(statics);
      dataBindings = List.copyOf(dataBindings);
      constructorBindings = List.copyOf(constructorBindings);
      privateInfos = List.copyOf(privateInfos);
      lexicalInfos = List.copyOf(lexicalInfos);
      bodyLiterals = List.copyOf(bodyLiterals);
      constructorLayouts = List.copyOf(constructorLayouts);
      algebraicInfos = List.copyOf(algebraicInfos);
      localFunctionInfos = List.copyOf(localFunctionInfos);
      spineScopes = List.copyOf(spineScopes);
      capturedThunkInfos = List.copyOf(capturedThunkInfos);
      mainGroupInfos = List.copyOf(mainGroupInfos);
      int contextModes = (privateInfos.isEmpty() ? 0 : 1) + (lexicalInfos.isEmpty() ? 0 : 1)
          + (algebraicInfos.isEmpty() ? 0 : 1);
      if (contextModes > 1) {
        throw new FinishedModuleReplay.FinishedRefused(
            "private, lexical, and algebraic info contexts are mutually exclusive");
      }
      if (!localFunctionInfos.isEmpty() && (!privateInfos.isEmpty() || !algebraicInfos.isEmpty())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "local function infos may coexist with lexical infos only");
      }
      if (!capturedThunkInfos.isEmpty()
          && (!lexicalInfos.isEmpty() || !algebraicInfos.isEmpty())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "captured-thunk infos may coexist with private infos only");
      }
      if (lexicalInfos.isEmpty() && !bodyLiterals.isEmpty()) {
        throw new FinishedModuleReplay.FinishedRefused(
            "body literal pool requires lexical-info contexts");
      }
      Set<FinishedModuleReplay.Binding> distinctConstructors =
          new LinkedHashSet<>(constructorBindings);
      if (distinctConstructors.size() != constructorBindings.size()) {
        throw new FinishedModuleReplay.FinishedRefused(
            "constructor bindings are not distinct full identities");
      }
      if (!constructorLayouts.isEmpty()) {
        if (constructorLayouts.size() != constructorBindings.size()) {
          throw new FinishedModuleReplay.FinishedRefused(
              "constructor layout rows do not match constructor table size");
        }
        for (int i = 0; i < constructorLayouts.size(); i++) {
          if (!constructorLayouts.get(i).identity().equals(constructorBindings.get(i))) {
            throw new FinishedModuleReplay.FinishedRefused(
                "constructor layout row disagrees with constructor table order at " + i);
          }
        }
      }
      for (FinishedModuleReplay.Binding constructor : constructorBindings) {
        if (!constructor.entity().equals("constructor")
            || !constructor.ns().equals("d")) {
          throw new FinishedModuleReplay.FinishedRefused(
              "constructor binding is not a data-constructor identity: "
                  + constructor.name());
        }
      }
      // Note [Single-pass owner index]: the spec carries method bindings
      // as a positional list, but this gate only needs membership. The
      // set is built once here so the per-context lookup below is O(1)
      // instead of O(bindings); duplicate bindings (if any) still refuse
      // at the collection join, whose positional checks are untouched.
      Set<FinishedModuleReplay.Binding> methodBindingSet = new LinkedHashSet<>(methodBindings);
      // Note [Single-pass owner index]: the duplicate-path gate used to
      // render `owner + ":" + path` per context (one string concat plus a
      // string hash per row). The record key below compares the same two
      // fields by value with no rendering; collisions coincide exactly
      // with the old string collisions because both sides derive from
      // the same record and list equality.
      Set<OwnerPathKey> privatePaths = new LinkedHashSet<>();
      Set<Integer> privateLabels = new LinkedHashSet<>();
      for (PrivateInfoContext context : privateInfos) {
        if (!privatePaths.add(new OwnerPathKey(context.owner(), context.path()))
            || !privateLabels.add(context.label())
            || !methodBindingSet.contains(context.owner())) {
          throw new FinishedModuleReplay.FinishedRefused(
              "private-info context is duplicated or has no public owner method");
        }
      }
      if (!algebraicInfos.isEmpty()) {
        AlgebraicInfoContext.validatePlacement(algebraicInfos,
            AlgebraicInfoContext.publicEntryIndices(algebraicInfos, methods));
      }
      if (!localFunctionInfos.isEmpty()) {
        LocalFunctionFinishedChecks.validate(methods, localFunctionInfos, lexicalInfos);
      }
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

  /**
   * One (owner, path) duplicate key for the spec-constructor private gate.
   * See Note [Single-pass owner index].
   */
  private record OwnerPathKey(
      FinishedModuleReplay.Binding owner, List<Integer> path) {}

  /**
   * One lexical method identity for the single-pass method index below:
   * the owner binding, the {@code b<label>} method name, and the sole
   * info index. Only single-info methods are indexed, matching the scan
   * this replaces (which skipped multi-info methods outright).
   */
  private record LexicalMethodKey(
      FinishedModuleReplay.Binding owner, String name, int infoIndex) {}

  /** Validated emission inputs: internal owner, class, methods, and joined CAF slots. */
  private record Parts(
      ClassDesc thisClass,
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<CafSlot> cafs, String ownerModule,
      List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos,
      List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos,
      List<FinishedModuleReplay.SpineMethodScope> spineScopes,
      List<CapturedThunkInfoContext> capturedThunkInfos,
      Map<Integer, String> publicInfoNames) {}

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
   * count, ordered full-binding agreement, entry resolution, hash
   * agreement, table layout, the single CAF join (declared-THUNK), the
   * operand-bounds gate, per-method verification with the five as their
   * own module context, and per-position info agreement.
   */
  private static Parts join(ModuleSpec spec) {
    if (!spec.privateInfos().isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "private-info contexts require the collection writer");
    }
    // The exact five-method path carries no source contexts: any
    // non-empty list would be silently dropped below, so every list
    // refuses here the same way private infos do.
    if (!spec.lexicalInfos().isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "lexical-info contexts require the collection writer");
    }
    if (!spec.bodyLiterals().isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "body-literal contexts require the collection writer");
    }
    if (!spec.constructorLayouts().isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "constructor-layout contexts require the collection writer");
    }
    if (!spec.algebraicInfos().isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "algebraic-info contexts require the collection writer");
    }
    if (!spec.localFunctionInfos().isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "local-function contexts require the collection writer");
    }
    if (!spec.spineScopes().isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "spine-scope contexts require the collection writer");
    }
    if (!spec.capturedThunkInfos().isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "captured-thunk contexts require the collection writer");
    }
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
    if (spec.methodBindings().size() != 5) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module needs exactly five method bindings, got "
              + spec.methodBindings().size());
    }
    for (int n = 0; n < 5; n++) {
      if (!methods.get(n).name().equals("b" + n)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "module methods are not b0..b4 in document order at position " + n);
      }
      if (!methods.get(n).binding().equals(spec.methodBindings().get(n))) {
        throw new FinishedModuleReplay.FinishedRefused(
            "module method binding disagrees at position " + n);
      }
    }
    Set<FinishedModuleReplay.Binding> distinct = new LinkedHashSet<>(spec.methodBindings());
    if (distinct.size() != 5) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module method bindings are not five distinct full identities");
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
    Optional<CafSlot> caf = joinCaf(spec, methods);
    checkOperandBounds(spec, methods);
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      FinishedModuleReplay.verify(m, methods);
    }
    for (int n = 0; n < 5; n++) {
      checkScaffoldAgreement(methods.get(n), n);
    }
    return new Parts(ClassDesc.of(spec.ownerBinaryName()), methods,
        caf.map(List::of).orElseGet(List::of), spec.ownerModule(), List.of(),
        List.of(), List.of(), List.of(), List.of(), List.of(), List.of(), List.of(),
        publicInfoNames(methods, Set.of()));
  }

  /**
   * Builds the module {@code ClassFile} bytes for a generic collection:
   * any entry-method count, any bank geometry the recorded infos
   * declare, general imports/statics/data tables, and any placed entry
   * label. The exact-Hello {@link #build} path is untouched; this
   * profile only opens the method count, the info geometry and the
   * table layout, sharing every emission helper below.
   *
   * @param spec the explicit module record; every label, index, owner,
   *     and descriptor travels from it
   * @return the class bytes, parseable by {@code ClassFile.of().parse}
   */
  public static byte[] buildCollection(ModuleSpec spec) {
    if (spec == null) {
      throw new FinishedModuleReplay.FinishedRefused("module needs a spec");
    }
    Parts parts = joinCollection(spec);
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
   * Joins the spec into validated emission inputs for a generic
   * collection, mirroring the Haskell
   * {@code ModuleScaffold.assembleCollection} gates: owner agreement,
   * one info per method with the method name agreeing with its own
   * info index (module-global placement, self-describing), ordered
   * full-binding agreement with distinct identities and indices, entry
   * resolution to a declared index, hash agreement, distinct tables
   * with {@code void#} refused from imports and statics, the owned CAF
   * joins (each declared-THUNK), the operand-bounds gate, per-method
   * verification with the joined methods as their own module context,
   * and per-method collection agreement. Bindings may repeat as a
   * source-owned REF case group, pairwise for one genuine legacy
   * entry/resume pair, or as the closed three-method boxed-W1 CAF case
   * group. Legacy pairs have distinct labels, an entry FUNCTION and a resume
   * RETURN_POINT roles, one info each with the resume geometry); each
   * resume is checked against its own pair's entry only. A pair-less
   * frame resume still refuses with the v1.11 seam named.
   * Saved counts and captures ride the recorded infos untouched, owned
   * by the reserve/resume frame seam.
   */
  private static Parts joinCollection(ModuleSpec spec) {
    if (spec.ownerBinaryName().isBlank()
        || spec.ownerBinaryName().contains("/")
        || spec.ownerBinaryName().contains(";")
        || spec.ownerBinaryName().contains("[")) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module owner is not a binary name: " + spec.ownerBinaryName());
    }
    // Inverse of Codegen.classNameOf (line 478-480): "hs.main.Main" to
    // the internal "hs/main/Main".
    String internalOwner = spec.ownerBinaryName().replace('.', '/');
    List<FinishedModuleReplay.FinishedMethod> methods = spec.methods();
    if (methods.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "collection needs at least one entry method");
    }
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      if (!internalOwner.equals(m.owner())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "foreign method owner: " + m.owner() + "." + m.name());
      }
      if (m.infos().size() != 1) {
        throw new FinishedModuleReplay.FinishedRefused(
            "collection method does not declare exactly one info at module." + m.name());
      }
    }
    if (spec.methodBindings().size() != methods.size()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "collection needs one method binding per entry method, got "
              + spec.methodBindings().size() + " bindings for " + methods.size() + " methods");
    }
    for (int n = 0; n < methods.size(); n++) {
      FinishedModuleReplay.FinishedMethod m = methods.get(n);
      if (!m.name().equals("b" + m.infos().get(0).index())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "collection method name disagrees with its info index at position " + n);
      }
      if (!m.binding().equals(spec.methodBindings().get(n))) {
        throw new FinishedModuleReplay.FinishedRefused(
            "collection method binding disagrees at position " + n);
      }
    }
    Set<Integer> localFunctionPositions = LocalFunctionFinishedChecks.validate(
        methods, spec.localFunctionInfos(), spec.lexicalInfos());
    Set<Integer> lexicalPositions = validateLexicalContexts(spec, methods, localFunctionPositions);
    Set<Integer> privatePositions = checkPrivateInfoContexts(spec, methods);
    Set<Integer> capturedPositions = checkCapturedThunkInfoContexts(spec, methods);
    Set<Integer> satPositions = checkMainGroupSatPositions(spec, methods);
    Set<Integer> algebraicPositions = validateAlgebraicContexts(spec, methods);
    Set<Integer> nonPublicPositions = new LinkedHashSet<>(privatePositions);
    nonPublicPositions.addAll(capturedPositions);
    nonPublicPositions.addAll(satPositions);
    nonPublicPositions.addAll(lexicalPositions);
    nonPublicPositions.addAll(algebraicPositions);
    nonPublicPositions.addAll(localFunctionPositions);
    nonPublicPositions.addAll(FinishedModuleReplay.spinePrivatePositions(spec.spineScopes(), methods));
    Set<FinishedModuleReplay.Binding> algebraicOwners = spec.algebraicInfos().stream()
        .map(AlgebraicInfoContext::owner).collect(java.util.stream.Collectors.toSet());
    if (!spec.spineScopes().isEmpty()) {
      FinishedModuleReplay.checkSchedulingScopesJoined(methods, spec.spineScopes());
    }
    BindingGroups groups = checkBindingIdentities(
        methods, spec.methodBindings(), nonPublicPositions, algebraicOwners, spec.spineScopes(),
        spec.mainGroupInfos(), spec.capturedThunkInfos());
    Set<Integer> indices = new LinkedHashSet<>();
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      indices.add(m.infos().get(0).index());
    }
    if (indices.size() != methods.size()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "collection info indices are not distinct");
    }
    if (!indices.contains(spec.entryLabel())) {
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
    if (new LinkedHashSet<>(spec.imports()).size() != spec.imports().size()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "collection imports table is not distinct full identities");
    }
    if (spec.imports().contains(VOID_ERASED)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "collection imports table carries the erased void#");
    }
    if (new LinkedHashSet<>(spec.statics()).size() != spec.statics().size()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "collection statics table is not distinct full identities");
    }
    if (spec.statics().contains(VOID_ERASED)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "collection statics table carries the erased void#");
    }
    if (new LinkedHashSet<>(spec.dataBindings()).size() != spec.dataBindings().size()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "collection data bindings are not distinct full identities");
    }
    List<CafSlot> cafs = joinCafs(spec, methods, groups.wordCases(), groups.doubleCases(),
        groups.wordResultCases(), nonPublicPositions);
    checkOperandBounds(spec, methods);
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      FinishedModuleReplay.verifyWithSpineScopes(m, methods, spec.privateInfos(), spec.lexicalInfos(),
          spec.bodyLiterals(), spec.constructorLayouts(), spec.algebraicInfos(),
          spec.localFunctionInfos(), spec.spineScopes(), spec.capturedThunkInfos());
    }
    // Note [Shared binding index]: the old per-method loop ran a
    // nested linear scan over every group list plus the statics list
    // for every method. Each group flattens to one
    // membership set and the statics list to one set, so the loop body
    // is O(1) per method; `groups.all()` still travels to
    // `pairEntryInfo` untouched because that join is positional.
    Set<FinishedModuleReplay.Binding> staticSet = new LinkedHashSet<>(spec.statics());
    Set<Integer> refCaseSet = flattenToSet(groups.refCases());
    Set<Integer> wordCaseSet = flattenToSet(groups.wordCases());
    Set<Integer> doubleCaseSet = flattenToSet(groups.doubleCases());
    Set<Integer> wordResultCaseSet = flattenToSet(groups.wordResultCases());
    Set<Integer> schedulingSet = flattenToSet(groups.schedulingGroups());
    Set<Integer> mainGroupSet = flattenToSet(groups.mainGroups());
    for (int n = 0; n < methods.size(); n++) {
      FinishedModuleReplay.FinishedMethod m = methods.get(n);
      if (nonPublicPositions.contains(n)) continue;
      boolean wordCase = wordCaseSet.contains(n);
      boolean doubleCase = doubleCaseSet.contains(n);
      boolean wordResultCase = wordResultCaseSet.contains(n);
      boolean scheduling = schedulingSet.contains(n);
      boolean mainGroup = mainGroupSet.contains(n);
      checkCollectionAgreement(
          m, staticSet.contains(m.binding())
              && !((wordCase || doubleCase || wordResultCase)
                  && m.infos().get(0).kind() == FinishedModuleReplay.InfoKind.RETURN_POINT),
          pairEntryInfo(methods, groups.all(), n),
          refCaseSet.contains(n), wordCase, doubleCase, wordResultCase, scheduling,
          mainGroup);
    }
    return new Parts(ClassDesc.of(spec.ownerBinaryName()), methods, cafs, spec.ownerModule(),
        spec.privateInfos(), spec.lexicalInfos(), spec.bodyLiterals(), spec.constructorLayouts(),
        spec.algebraicInfos(), spec.localFunctionInfos(), spec.spineScopes(),
        spec.capturedThunkInfos(),
        publicInfoNames(methods, nonPublicPositions));
  }

  /** Joins every algebraic source row to its physical singleton-Info method. */
  private static Set<Integer> validateAlgebraicContexts(
      ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods) {
    if (spec.algebraicInfos().isEmpty()) return Set.of();
    AlgebraicInfoContext.validatePlacement(spec.algebraicInfos(),
        AlgebraicInfoContext.publicEntryIndices(spec.algebraicInfos(), methods));
    return AlgebraicInfoContext.methodPositions(spec.algebraicInfos(), methods);
  }

  /** Recheck lexical placement and physical body-literal reader labels at the writer boundary. */
  private static Set<Integer> validateLexicalContexts(
      ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods,
      Set<Integer> localFunctionPositions) {
    if (spec.lexicalInfos().isEmpty()) {
      if (!spec.bodyLiterals().isEmpty()) {
        throw new FinishedModuleReplay.FinishedRefused(
            "body literal pool requires lexical-info contexts");
      }
      return Set.of();
    }
    Map<FinishedModuleReplay.Binding, Set<Integer>> physicalLabels =
        new LinkedHashMap<>(methods.size() * 2 + 1);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      for (FinishedModuleReplay.MethodInfo info : method.infos()) {
        physicalLabels.computeIfAbsent(method.binding(), ignored -> new LinkedHashSet<>(2))
            .add(info.index());
      }
    }
    List<FinishedModuleReplay.FinishedMethod> publicCandidates = new ArrayList<>(methods.size());
    for (int i = 0; i < methods.size(); i++) {
      if (!localFunctionPositions.contains(i)) publicCandidates.add(methods.get(i));
    }
    Map<FinishedModuleReplay.Binding, Set<Integer>> localLabels =
        new LinkedHashMap<>(spec.localFunctionInfos().size() * 2 + 1);
    for (LocalFunctionInfoContext context : spec.localFunctionInfos()) {
      localLabels.computeIfAbsent(context.owner(), ignored -> new LinkedHashSet<>(4))
          .add(context.label());
    }
    LexicalInfoContext.validatePlacement(spec.lexicalInfos(),
        LexicalInfoContext.publicEntryIndices(spec.lexicalInfos(), publicCandidates),
        Map.copyOf(localLabels));
    BodyLiteralContext.validatePhysicalMethods(spec.bodyLiterals(), physicalLabels);
    // Note [Shared binding index]: the old per-context scan walked every
    // method (rendering `b<label>` per candidate) for an O(lexical x
    // methods) join. One pass below indexes single-info methods by their
    // (owner, name, index) identity; rows then resolve O(1). Refusal
    // order is preserved exactly: geometry is checked on the first
    // match before ambiguity fires, and the missing/duplicated gate
    // still runs last, so every input refuses with its old message.
    Map<LexicalMethodKey, Integer> firstByMethod = new LinkedHashMap<>(methods.size() * 2 + 1);
    Set<LexicalMethodKey> ambiguousMethods = new LinkedHashSet<>();
    for (int position = 0; position < methods.size(); position++) {
      FinishedModuleReplay.FinishedMethod method = methods.get(position);
      if (method.infos().size() != 1) continue;
      LexicalMethodKey key = new LexicalMethodKey(method.binding(), method.name(),
          method.infos().get(0).index());
      if (firstByMethod.putIfAbsent(key, position) != null) {
        ambiguousMethods.add(key);
      }
    }
    Set<Integer> lexicalPositions = new LinkedHashSet<>();
    for (LexicalInfoContext context : spec.lexicalInfos()) {
      // One render per row; the scan used to render per candidate.
      LexicalMethodKey key = new LexicalMethodKey(context.owner(), "b" + context.label(),
          context.infoIndex());
      Integer found = firstByMethod.get(key);
      if (found == null) {
        throw new FinishedModuleReplay.FinishedRefused(
            "lexical info method is missing or duplicated at label " + context.label());
      }
      validateLexicalMethodGeometry(context, methods.get(found).infos().get(0));
      if (ambiguousMethods.contains(key)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "lexical info method is ambiguous at label " + context.label());
      }
      if (!lexicalPositions.add(found)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "lexical info method is missing or duplicated at label " + context.label());
      }
    }
    return Set.copyOf(lexicalPositions);
  }

  /**
   * Single-pass (word, ref) bank counts over lexical slots. The old
   * geometry gates streamed the slot list once per bank query (up to six
   * passes per thunk); one loop below counts both banks together.
   */
  private static int[] slotBanks(List<LexicalInfoContext.Slot> slots) {
    int words = 0;
    int refs = 0;
    for (LexicalInfoContext.Slot slot : slots) {
      if (slot.rep() == LexicalInfoContext.Rep.INT) words++;
      else refs++;
    }
    return new int[] {words, refs};
  }

  /** Checks source capture/saved bank counts against the physical Info ABI fields. */
  static void validateLexicalMethodGeometry(
      LexicalInfoContext context, FinishedModuleReplay.MethodInfo info) {
    boolean agrees;
    if (context.role() instanceof LexicalInfoContext.Thunk thunk) {
      // See slotBanks: one pass replaces six per-bank streams.
      int[] banks = slotBanks(thunk.captures());
      agrees = info.kind() == FinishedModuleReplay.InfoKind.THUNK
          && info.formalArity() == thunk.factoryFormalArity()
          && info.incomingW() == banks[0]
          && info.incomingR() == banks[1]
          && info.savedW() == banks[0]
          && info.savedR() == banks[1]
          && info.captureWordsFullWidth() == (banks[0] > 0);
    } else if (context.role() instanceof LexicalInfoContext.Resume resume) {
      // See slotBanks: one pass replaces two per-bank streams.
      int[] banks = slotBanks(resume.saved());
      agrees = info.kind() == FinishedModuleReplay.InfoKind.RETURN_POINT
          && info.formalArity() == 1
          && info.incomingW() == resume.incomingWords()
          && info.incomingR() == resume.incomingRefs()
          && info.savedW() == banks[0]
          && info.savedR() == banks[1]
          && !info.captureWordsFullWidth();
    } else {
      agrees = false;
    }
    if (!agrees) {
      throw new FinishedModuleReplay.FinishedRefused(
          "lexical source role and physical Info geometry disagree at label " + context.label());
    }
  }

  /**
   * Note [Shared binding index]: the private, captured-thunk, sat, and
   * main-group joins each scanned the full method list to regroup
   * positions by owner (four O(methods) passes plus per-row scans). This
   * single O(methods) pass builds the shared owner-to-positions index;
   * every join below reuses it, so the grouping work happens once per
   * {@code joinCollection} instead of once per join. Bucket lists are
   * pre-sized to two because owners almost always place one or two
   * methods; larger owners simply grow their bucket.
   */
  private static Map<FinishedModuleReplay.Binding, List<Integer>> indexPositionsByBinding(
      List<FinishedModuleReplay.FinishedMethod> methods) {
    Map<FinishedModuleReplay.Binding, List<Integer>> positionsByBinding =
        new LinkedHashMap<>(methods.size() * 2 + 1);
    for (int i = 0; i < methods.size(); i++) {
      positionsByBinding.computeIfAbsent(methods.get(i).binding(), ignored -> new ArrayList<>(2))
          .add(i);
    }
    return positionsByBinding;
  }

  /** Flattens grouped method positions into one O(1) membership set. */
  private static Set<Integer> flattenToSet(List<List<Integer>> groups) {
    int size = 0;
    for (List<Integer> group : groups) size += group.size();
    Set<Integer> flat = new LinkedHashSet<>(size * 2 + 1);
    for (List<Integer> group : groups) flat.addAll(group);
    return flat;
  }

  private static Set<Integer> checkPrivateInfoContexts(
      ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods) {
    if (spec.privateInfos().isEmpty()) return Set.of();
    // See Note [Shared binding index].
    Map<FinishedModuleReplay.Binding, List<Integer>> positionsByBinding =
        indexPositionsByBinding(methods);
    Map<FinishedModuleReplay.Binding, Set<Integer>> privateLabelsByOwner =
        new LinkedHashMap<>(spec.privateInfos().size() * 2 + 1);
    for (PrivateInfoContext context : spec.privateInfos()) {
      if (!privateLabelsByOwner.computeIfAbsent(context.owner(), ignored -> new LinkedHashSet<>(4))
          .add(context.label())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "private-info label is duplicated for its owner");
      }
    }
    Set<Integer> privatePositions = new LinkedHashSet<>();
    Map<FinishedModuleReplay.Binding, List<Integer>> positionsByPrivateOwner =
        new LinkedHashMap<>(privateLabelsByOwner.size() * 2 + 1);
    int previousPosition = -1;
    for (PrivateInfoContext context : spec.privateInfos()) {
      List<Integer> ownerPositions = positionsByBinding.get(context.owner());
      if (ownerPositions == null) {
        throw new FinishedModuleReplay.FinishedRefused("private-info owner method is missing");
      }
      // Hoisted: one render per row instead of one per same-owner candidate.
      String want = "b" + context.label();
      int privatePosition = -1;
      for (int position : ownerPositions) {
        FinishedModuleReplay.FinishedMethod candidate = methods.get(position);
        if (candidate.name().equals(want)
            && candidate.infos().size() == 1
            && candidate.infos().get(0).index() == context.infoIndex()) {
          if (privatePosition >= 0) {
            throw new FinishedModuleReplay.FinishedRefused(
                "private-info local method is ambiguous");
          }
          privatePosition = position;
        }
      }
      if (privatePosition < 0) {
        throw new FinishedModuleReplay.FinishedRefused(
            "private-info local method is missing");
      }
      FinishedModuleReplay.FinishedMethod method = methods.get(privatePosition);
      FinishedModuleReplay.MethodInfo info = method.infos().get(0);
      if (privatePosition <= previousPosition || !privatePositions.add(privatePosition)
          || info.kind() != FinishedModuleReplay.InfoKind.THUNK
          || info.formalArity() != 0 || info.incomingW() != 0 || info.incomingR() != 0
          || info.savedW() != 0 || info.savedR() != 0 || info.captureWordsFullWidth()) {
        throw new FinishedModuleReplay.FinishedRefused(
            "private-info method placement or THUNK0 metadata disagrees at label "
                + context.label());
      }
      previousPosition = privatePosition;
      positionsByPrivateOwner.computeIfAbsent(context.owner(), ignored -> new ArrayList<>(2))
          .add(privatePosition);
    }
    for (Map.Entry<FinishedModuleReplay.Binding, List<Integer>> entry
        : positionsByPrivateOwner.entrySet()) {
      FinishedModuleReplay.Binding owner = entry.getKey();
      List<Integer> ownerPositions = positionsByBinding.get(owner);
      Set<Integer> privateLabels = privateLabelsByOwner.get(owner);
      int ownerPosition = -1;
      for (int position : ownerPositions) {
        FinishedModuleReplay.FinishedMethod method = methods.get(position);
        int index = method.infos().size() == 1 ? method.infos().get(0).index() : -1;
        if (!privateLabels.contains(index)) {
          if (ownerPosition >= 0) {
            throw new FinishedModuleReplay.FinishedRefused(
                "private-info public owner method is ambiguous");
          }
          ownerPosition = position;
        }
      }
      if (ownerPosition < 0) {
        throw new FinishedModuleReplay.FinishedRefused(
            "private-info public owner method is missing");
      }
      List<Integer> privateOwnerPositions = entry.getValue();
      if (ownerPosition >= privateOwnerPositions.get(0)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "private-info methods precede their public owner");
      }
      for (int n = 0; n < privateOwnerPositions.size(); n++) {
        if (privateOwnerPositions.get(n) != ownerPosition + n + 1) {
          throw new FinishedModuleReplay.FinishedRefused(
              "private-info methods are not contiguous after their owner " + owner.name());
        }
      }
    }
    return Set.copyOf(privatePositions);
  }

  /**
   * Joins every source-proven captured-THUNK row to its physical
   * single-info method. Captured rows coexist with closed private rows
   * only (the spec constructor owns that gate); each pair resolves to
   * exactly one same-owner {@code b<label>} method with one same-index
   * info past its public primary, carrying the capture geometry. The
   * returned positions join the non-public grouping so binding
   * coordination, CAF joins, and collection agreement skip them exactly
   * like private positions.
   */
  private static Set<Integer> checkCapturedThunkInfoContexts(
      ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods) {
    if (spec.capturedThunkInfos().isEmpty()) return Set.of();
    // See Note [Shared binding index].
    Map<FinishedModuleReplay.Binding, List<Integer>> positionsByBinding =
        indexPositionsByBinding(methods);
    Map<FinishedModuleReplay.Binding, Set<Integer>> capturedLabelsByOwner = new LinkedHashMap<>();
    for (CapturedThunkInfoContext pair : spec.capturedThunkInfos()) {
      if (!capturedLabelsByOwner.computeIfAbsent(pair.owner(), ignored -> new LinkedHashSet<>())
          .add(pair.label())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "captured-thunk label is duplicated for its owner");
      }
    }
    // Note [Shared binding index]: the old per-row
    // `ownerPositions.stream().flatMap(...).min()` rescanned every owner
    // info for every captured row. This one pass records each owner's
    // primary (minimum placed info index); rows below read it O(1).
    // Absent owners stay absent so the missing-owner refusal below fires
    // exactly as before, and owners with no infos fall back to the row
    // label, matching the old `orElse(pair.label())`.
    Map<FinishedModuleReplay.Binding, Integer> primaryByOwner =
        new LinkedHashMap<>(positionsByBinding.size() * 2 + 1);
    for (Map.Entry<FinishedModuleReplay.Binding, List<Integer>> entry
        : positionsByBinding.entrySet()) {
      int min = Integer.MAX_VALUE;
      for (int position : entry.getValue()) {
        for (FinishedModuleReplay.MethodInfo info : methods.get(position).infos()) {
          if (info.index() < min) min = info.index();
        }
      }
      if (min != Integer.MAX_VALUE) primaryByOwner.put(entry.getKey(), min);
    }
    Set<Integer> capturedPositions = new LinkedHashSet<>();
    for (CapturedThunkInfoContext pair : spec.capturedThunkInfos()) {
      List<Integer> ownerPositions = positionsByBinding.get(pair.owner());
      if (ownerPositions == null) {
        throw new FinishedModuleReplay.FinishedRefused("captured-thunk owner method is missing");
      }
      // Hoisted out of the candidate scan: one `b<label>` render per row
      // instead of one per same-owner candidate method.
      String want = "b" + pair.label();
      int capturedPosition = -1;
      for (int position : ownerPositions) {
        FinishedModuleReplay.FinishedMethod candidate = methods.get(position);
        if (candidate.name().equals(want)
            && candidate.infos().size() == 1
            && candidate.infos().get(0).index() == pair.label()) {
          if (capturedPosition >= 0) {
            throw new FinishedModuleReplay.FinishedRefused(
                "captured-thunk local method is ambiguous");
          }
          capturedPosition = position;
        }
      }
      if (capturedPosition < 0 || !capturedPositions.add(capturedPosition)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "captured-thunk local method is missing or duplicated");
      }
      int primary = primaryByOwner.getOrDefault(pair.owner(), pair.label());
      if (pair.label() <= primary) {
        throw new FinishedModuleReplay.FinishedRefused(
            "captured-thunk label aliases its public primary");
      }
      // Normative rule: FinishedModuleReplay.isCaptureGeometry (THUNK,
      // formal arity 1, incoming 1W0R, saved 1W0R, full-width true).
      // That predicate is private to the replay file, so this gate
      // restates its exact field list until the replay exposes a
      // callable check; the two must agree field for field.
      FinishedModuleReplay.MethodInfo info = methods.get(capturedPosition).infos().get(0);
      if (info.kind() != FinishedModuleReplay.InfoKind.THUNK || info.formalArity() != 1
          || info.incomingW() != 1 || info.incomingR() != 0
          || info.savedW() != 1 || info.savedR() != 0 || !info.captureWordsFullWidth()) {
        throw new FinishedModuleReplay.FinishedRefused(
            "captured-thunk method placement or capture geometry disagrees at label "
                + pair.label());
      }
    }
    return Set.copyOf(capturedPositions);
  }

  /**
   * Joins every source-proven sat-action row to its physical
   * single-info FUNCTION method. Each sat label resolves to exactly
   * one same-owner {@code b<label>} method with one same-index info
   * past the group's entry (never the entry label itself), carrying
   * the sat-action geometry backstop. The returned positions join the
   * non-public grouping so binding coordination, CAF joins, and
   * collection agreement skip them exactly like private positions,
   * while their recorded {@code <owner>_sat} runtime Info names are
   * kept through {@code publicInfoNames}.
   */
  private static Set<Integer> checkMainGroupSatPositions(
      ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods) {
    if (spec.mainGroupInfos().isEmpty()) return Set.of();
    // See Note [Shared binding index].
    Map<FinishedModuleReplay.Binding, List<Integer>> positionsByBinding =
        indexPositionsByBinding(methods);
    Set<Integer> satPositions = new LinkedHashSet<>();
    for (int i = 0; i < spec.mainGroupInfos().size(); i++) {
      MainGroupInfoContext row = spec.mainGroupInfos().get(i);
      String where = "envelope.main_group_infos[" + i + "]";
      List<Integer> ownerPositions = positionsByBinding.get(row.owner());
      if (ownerPositions == null) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " sat owner method is missing");
      }
      // Hoisted: one render per entry/sat label instead of one per
      // same-owner candidate method.
      String entryWant = "b" + row.labels().get(0);
      int entryPosition = -1;
      for (int position : ownerPositions) {
        FinishedModuleReplay.FinishedMethod candidate = methods.get(position);
        if (candidate.name().equals(entryWant)
            && candidate.infos().size() == 1
            && candidate.infos().get(0).index() == row.labels().get(0)) {
          entryPosition = position;
          break;
        }
      }
      for (int sat : row.satLabels()) {
        String want = "b" + sat;
        int satPosition = -1;
        for (int position : ownerPositions) {
          FinishedModuleReplay.FinishedMethod candidate = methods.get(position);
          if (candidate.name().equals(want)
              && candidate.infos().size() == 1
              && candidate.infos().get(0).index() == sat) {
            if (satPosition >= 0) {
              throw new FinishedModuleReplay.FinishedRefused(
                  where + " sat label " + sat + " is ambiguous");
            }
            satPosition = position;
          }
        }
        if (satPosition < 0 || !satPositions.add(satPosition)) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " sat label " + sat + " is missing or duplicated");
        }
        if (entryPosition < 0 || satPosition <= entryPosition) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " sat label " + sat + " is not past the entry label");
        }
        if (!isSatActionGeometry(row, methods.get(satPosition).infos().get(0))) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " sat label " + sat + " is not a sat FUNCTION method");
        }
      }
    }
    return Set.copyOf(satPositions);
  }

  /**
   * Source-proven private sat-action FUNCTION backstop: a FUNCTION
   * named {@code <owner>_sat} taking its reference payload as incoming
   * refs only (formal arity 1|2, no incoming words, no saved banks,
   * no full-width capture).
   */
  private static boolean isSatActionGeometry(
      MainGroupInfoContext row, FinishedModuleReplay.MethodInfo info) {
    return info.kind() == FinishedModuleReplay.InfoKind.FUNCTION
        && info.name().equals(row.owner().name() + "_sat")
        && (info.formalArity() == 1 || info.formalArity() == 2)
        && info.incomingW() == 0
        && info.incomingR() == info.formalArity()
        && info.savedW() == 0
        && info.savedR() == 0
        && !info.captureWordsFullWidth();
  }

  /**
   * Listed-group resume equation backstop: formal arity covers exactly
   * the incoming payload banks.
   */
  private static boolean isMainResumeGeometry(
      FinishedModuleReplay.MethodInfo info) {
    return info.formalArity() == info.incomingW() + info.incomingR();
  }

  /**
   * Nullary-terminal resume backstop (observed: {@code main1} resume
   * {@code b38}, the sole native-proven profile of its kind among the
   * Main groups): formal arity 1 with no incoming or saved banks. The
   * resume pops and discards its fiber-stack value and returns a
   * constant; its frame still carries the slot ({@code max_locals}
   * covers it) with the same descriptor and code pattern as the
   * equation-holding resumes, and the full native join admits it, so
   * the equation alone would refuse a proven shape. Any other count
   * combination still refuses, so forged mismatches keep failing.
   */
  private static boolean isNullaryTerminalResume(
      FinishedModuleReplay.MethodInfo info) {
    return info.formalArity() == 1
        && info.incomingW() == 0
        && info.incomingR() == 0
        && info.savedW() == 0
        && info.savedR() == 0;
  }

  /**
   * Collection binding coordination, mirroring the Haskell
   * {@code ModuleScaffold.groupPlacementMethods} split: one entry
   * method per placed binding, plus one resume method per continuation.
   * Source REF case groups use one first entry plus their complete
   * owned frame-edge label set. Boxed W1 and boxed Double CAF cases are
   * separate exact chains; the legacy pair contract remains separate.
   * Every other binding occurs once, except for two closed shapes: a
   * pair of distinct FUNCTION/RETURN_POINT labels with one info per
   * method, a three-method boxed-W1 chain, or a two-method boxed-Double
   * chain.
   * Any other duplication shape (shared info, repeated label, extra
   * occurrence or multiple entry roles) refuses.
   *
   * @return the admitted duplicate groups as method-order lists, in
   *     first-occurrence order
   */
  private static BindingGroups checkBindingIdentities(
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<FinishedModuleReplay.Binding> bindings,
      Set<Integer> privatePositions,
      Set<FinishedModuleReplay.Binding> algebraicOwners,
      List<FinishedModuleReplay.SpineMethodScope> spineScopes,
      List<MainGroupInfoContext> mainGroupInfos,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    Map<FinishedModuleReplay.Binding, List<Integer>> byBinding = new LinkedHashMap<>();
    for (int n = 0; n < bindings.size(); n++) {
      if (privatePositions.contains(n)) continue;
      byBinding.computeIfAbsent(bindings.get(n), k -> new ArrayList<>()).add(n);
    }
    List<List<Integer>> pairs = new ArrayList<>();
    List<List<Integer>> refCases = new ArrayList<>();
    List<List<Integer>> wordCases = new ArrayList<>();
    List<List<Integer>> doubleCases = new ArrayList<>();
    List<List<Integer>> wordResultCases = new ArrayList<>();
    List<List<Integer>> schedulingGroups = new ArrayList<>();
    List<List<Integer>> mainGroups = checkMainGroupInfoContexts(methods,
        privatePositions, mainGroupInfos, capturedThunkInfos);
    // Note [Shared binding index]: the old per-binding
    // `mainGroups.stream().anyMatch(positions::equals)` rescanned every
    // resolved row; one set makes the admission test O(1) with the same
    // list-equality semantics.
    Set<List<Integer>> mainGroupSet = new LinkedHashSet<>(mainGroups);
    List<List<Integer>> admittedMainGroups = new ArrayList<>();
    for (List<Integer> positions : byBinding.values()) {
      boolean algebraicOwner = algebraicOwners.contains(bindings.get(positions.getFirst()));
      if (!algebraicOwner && mainGroupSet.contains(positions)) {
        pairs.add(List.copyOf(positions));
        admittedMainGroups.add(List.copyOf(positions));
        continue;
      }
      if (!algebraicOwner && isDoubleCaseCandidate(methods, positions)) {
        checkDoubleCaseGroup(methods, positions);
        pairs.add(List.copyOf(positions));
        doubleCases.add(List.copyOf(positions));
        continue;
      }
      if (!algebraicOwner && isWordResultCaseCandidate(methods, positions)) {
        checkWordResultCaseGroup(methods, positions);
        pairs.add(List.copyOf(positions));
        wordResultCases.add(List.copyOf(positions));
        continue;
      }
      // The imported word-call profile is disjoint from every lane above
      // (generic word apply, no staged banks, no owned next worker, no
      // entry unboxing, exactly two methods) and must be tested before
      // the loose word-case fallback, which would otherwise misroute the
      // pair into the three-method gate. Accepted groups reuse the
      // wordResultCases W1-info plumbing, whose agreement and CAF-join
      // pins match this resume exactly.
      if (!algebraicOwner && isBoxedWordCallCandidate(methods, positions)) {
        checkBoxedWordCallGroup(methods, positions);
        pairs.add(List.copyOf(positions));
        wordResultCases.add(List.copyOf(positions));
        continue;
      }
      if (!algebraicOwner && isWordCaseCandidate(methods, positions)) {
        checkWordCaseGroup(methods, positions);
        pairs.add(List.copyOf(positions));
        wordCases.add(List.copyOf(positions));
        continue;
      }
      if (!algebraicOwner && isSchedulingGroupCandidate(methods, positions, spineScopes)) {
        checkSchedulingGroup(methods, positions, bindings, privatePositions, spineScopes);
        pairs.add(List.copyOf(positions));
        schedulingGroups.add(List.copyOf(positions));
        continue;
      }
      if (!algebraicOwner && isRefCaseCandidate(methods, positions)) {
        checkRefCaseGroup(methods, positions);
        pairs.add(List.copyOf(positions));
        refCases.add(List.copyOf(positions));
        continue;
      }
      if (positions.size() == 1) {
        continue;
      }
      if (positions.size() != 2) {
        throw new FinishedModuleReplay.FinishedRefused(
            "collection method bindings are not distinct full identities");
      }
      int first = positions.get(0);
      int second = positions.get(1);
      checkEntryResumePair(methods.get(first), methods.get(second));
      pairs.add(List.of(first, second));
    }
    if (admittedMainGroups.size() != mainGroups.size()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope.main_group_infos rows are unmatched or unplaced");
    }
    return new BindingGroups(
        List.copyOf(pairs), List.copyOf(refCases), List.copyOf(wordCases),
        List.copyOf(doubleCases), List.copyOf(wordResultCases), List.copyOf(schedulingGroups),
        List.copyOf(admittedMainGroups));
  }

  private record BindingGroups(
      List<List<Integer>> all, List<List<Integer>> refCases, List<List<Integer>> wordCases,
      List<List<Integer>> doubleCases, List<List<Integer>> wordResultCases,
      List<List<Integer>> schedulingGroups, List<List<Integer>> mainGroups) {}

  /**
   * Resolves every source-proven Main-group row to its public method
   * positions in envelope order. Captured-listed and sat-listed
   * members stay on the private path (their joins own them), so the
   * grouping compares the remaining public positions; the envelope
   * gate owns the full order, kind, and frame-edge validation, and
   * this gate re-pins the 1:1 resolution, the FUNCTION entry, and
   * the sat-aware tail (RETURN_POINT with resume geometry, THUNK in
   * captured labels, or FUNCTION in sat labels with the backstop)
   * before classification.
   */
  private static List<List<Integer>> checkMainGroupInfoContexts(
      List<FinishedModuleReplay.FinishedMethod> methods,
      Set<Integer> privatePositions,
      List<MainGroupInfoContext> mainGroupInfos,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    if (mainGroupInfos.isEmpty()) return List.of();
    // See Note [Shared binding index]: the old per-row scan walked every
    // method, rescanned the captured list per row, and ran a linear
    // `labels.contains` per candidate. Owner positions, per-owner
    // captured labels, and per-row label sets are each built once, so a
    // row touches only its owner's methods with O(1) membership tests.
    // `full` keeps envelope position order because owner buckets are
    // built in ascending position order, and every refusal below fires
    // on the same inputs as before.
    Map<FinishedModuleReplay.Binding, List<Integer>> positionsByBinding =
        indexPositionsByBinding(methods);
    Map<FinishedModuleReplay.Binding, Set<Integer>> capturedLabelsByOwner =
        new LinkedHashMap<>(capturedThunkInfos.size() * 2 + 1);
    for (CapturedThunkInfoContext pair : capturedThunkInfos) {
      capturedLabelsByOwner.computeIfAbsent(pair.owner(), ignored -> new LinkedHashSet<>(4))
          .add(pair.label());
    }
    List<List<Integer>> groups = new ArrayList<>();
    Set<FinishedModuleReplay.Binding> seenOwners = new LinkedHashSet<>();
    for (int i = 0; i < mainGroupInfos.size(); i++) {
      MainGroupInfoContext row = mainGroupInfos.get(i);
      String where = "envelope.main_group_infos[" + i + "]";
      if (!seenOwners.add(row.owner())) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " duplicates a main-group owner");
      }
      Set<Integer> capturedLabels =
          capturedLabelsByOwner.getOrDefault(row.owner(), Set.of());
      Set<Integer> labelSet = new LinkedHashSet<>(row.labels());
      List<Integer> full = new ArrayList<>(row.labels().size());
      for (int n : positionsByBinding.getOrDefault(row.owner(), List.of())) {
        FinishedModuleReplay.FinishedMethod candidate = methods.get(n);
        if (candidate.infos().size() != 1) {
          continue;
        }
        int index = candidate.infos().get(0).index();
        if (!labelSet.contains(index)) {
          continue;
        }
        if (!candidate.name().equals("b" + index)) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " label does not name a same-owner b<label> method");
        }
        full.add(n);
      }
      List<Integer> sequence = new ArrayList<>(full.size());
      for (int n : full) {
        sequence.add(methods.get(n).infos().get(0).index());
      }
      if (!sequence.equals(row.labels())) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " labels do not resolve 1:1 to same-owner b<label> methods");
      }
      FinishedModuleReplay.MethodInfo entry = methods.get(full.get(0)).infos().get(0);
      if (entry.kind() != FinishedModuleReplay.InfoKind.FUNCTION) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " entry is not a FUNCTION method");
      }
      if (!methods.get(full.get(0)).name().equals("b" + row.labels().get(0))) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " label does not name a same-owner b<label> method");
      }
      Set<Integer> satSet = new LinkedHashSet<>(row.satLabels());
      for (int k = 1; k < full.size(); k++) {
        int label = row.labels().get(k);
        FinishedModuleReplay.MethodInfo info = methods.get(full.get(k)).infos().get(0);
        if (satSet.contains(label)) {
          if (!isSatActionGeometry(row, info)) {
            throw new FinishedModuleReplay.FinishedRefused(
                where + " label " + label + " is not a sat FUNCTION method");
          }
        } else if (capturedLabels.contains(label)) {
          if (info.kind() != FinishedModuleReplay.InfoKind.THUNK) {
            throw new FinishedModuleReplay.FinishedRefused(
                where + " label " + label + " is not a captured THUNK method");
          }
        } else {
          if (info.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT) {
            throw new FinishedModuleReplay.FinishedRefused(
                where + " label " + label + " is not a RETURN_POINT resume method");
          }
          if ((!isMainResumeGeometry(info) && !isNullaryTerminalResume(info))
              || info.incomingW() < 0 || info.incomingR() < 0
              || info.savedW() < 0 || info.savedR() < 0
              || info.captureWordsFullWidth()) {
            throw new FinishedModuleReplay.FinishedRefused(
                where + " label " + label + " resume geometry disagrees");
          }
        }
      }
      List<Integer> pub = new ArrayList<>(full.size());
      for (int n : full) {
        if (!privatePositions.contains(n)) {
          pub.add(n);
        }
      }
      if (pub.isEmpty()) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " group has no public member method");
      }
      groups.add(List.copyOf(pub));
    }
    return List.copyOf(groups);
  }

  /**
   * Scheduling-spine collection group, selected only through source-owned
   * spine scopes (never by name or label shape). The native envelope proves
   * one entry FUNCTION plus resume RETURN_POINTs sharing one full binding;
   * sat-action and catch rows are already excluded as spine-private
   * positions, so this gate sees only the public entry and resumes.
   * Lifetime: grouping only decides which positions share one manifest key;
   * per-method scope verification still runs later and owns geometry.
   */
  private static boolean isSchedulingGroupCandidate(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions,
      List<FinishedModuleReplay.SpineMethodScope> spineScopes) {
    if (spineScopes == null || spineScopes.isEmpty()) {
      return false;
    }
    if (positions.size() == 2) {
      // A one-resume spine is still a scheduling group when the scopes
      // name that entry (the shared owner binding) and that one resume
      // (its info descriptor). Anything without such scopes keeps the
      // legacy entry/resume pair lane.
      return isTwoPositionSchedulingGroup(methods, positions, spineScopes);
    }
    if (positions.size() <= 2) {
      return false;
    }
    java.util.Set<String> scopedOwners = new java.util.HashSet<>();
    for (FinishedModuleReplay.SpineMethodScope scope : spineScopes) {
      scopedOwners.add(scope.owner());
    }
    int functions = 0;
    for (int n : positions) {
      var info = methods.get(n).infos().get(0);
      if (methods.get(n).infos().size() != 1) {
        return false;
      }
      if (info.kind() == FinishedModuleReplay.InfoKind.FUNCTION) {
        functions++;
      } else if (info.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT) {
        return false;
      }
      if (!scopedOwners.contains(FinishedModuleReplay.bindingId(methods.get(n).binding()))) {
        return false;
      }
    }
    return functions == 1;
  }

  /**
   * One-entry plus one-resume scheduling selection: exactly one FUNCTION
   * and one RETURN_POINT with one info each, and the scopes name both the
   * shared owner binding (the entry) and the resume info descriptor. The
   * group check downstream still pins entry order, scope coverage, and
   * frame edges; this gate only decides the lane.
   */
  private static boolean isTwoPositionSchedulingGroup(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions,
      List<FinishedModuleReplay.SpineMethodScope> spineScopes) {
    FinishedModuleReplay.FinishedMethod first = methods.get(positions.get(0));
    FinishedModuleReplay.FinishedMethod second = methods.get(positions.get(1));
    if (first.infos().size() != 1 || second.infos().size() != 1) {
      return false;
    }
    FinishedModuleReplay.MethodInfo entry = first.infos().get(0);
    FinishedModuleReplay.MethodInfo resume = second.infos().get(0);
    if (entry.kind() != FinishedModuleReplay.InfoKind.FUNCTION
        || resume.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT) {
      return false;
    }
    String ownerId = FinishedModuleReplay.bindingId(first.binding());
    String resumeInfo = FinishedModuleReplay.infoDescriptor(resume);
    boolean namesEntry = false;
    boolean namesResume = false;
    for (FinishedModuleReplay.SpineMethodScope scope : spineScopes) {
      if (scope.owner().equals(ownerId)) {
        namesEntry = true;
        if (scope.entryInfo().equals(resumeInfo)) {
          namesResume = true;
        }
      }
    }
    return namesEntry && namesResume;
  }

  private static void checkSchedulingGroup(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions,
      List<FinishedModuleReplay.Binding> bindings, Set<Integer> privatePositions,
      List<FinishedModuleReplay.SpineMethodScope> spineScopes) {
    String ctx = "collection scheduling " + methods.get(positions.get(0)).name();
    var binding = bindings.get(positions.get(0));
    var entry = methods.get(positions.get(0)).infos().get(0);
    if (entry.kind() != FinishedModuleReplay.InfoKind.FUNCTION) {
      throw new FinishedModuleReplay.FinishedRefused("scheduling entry is not FUNCTION at " + ctx);
    }
    List<Integer> full = new ArrayList<>();
    for (int n = 0; n < methods.size(); n++) {
      if (bindings.get(n).equals(binding)) {
        full.add(n);
      }
    }
    java.util.Set<Integer> seenIndex = new java.util.HashSet<>();
    for (int n : full) {
      var info = methods.get(n).infos().get(0);
      if (methods.get(n).infos().size() != 1
          || !seenIndex.add(info.index())) {
        throw new FinishedModuleReplay.FinishedRefused("scheduling labels repeat at " + ctx);
      }
    }
    for (int k = 0; k < positions.size(); k++) {
      int position = positions.get(k);
      var info = methods.get(position).infos().get(0);
      if (position != positions.get(0) + k || info.index() != entry.index() + k) {
        throw new FinishedModuleReplay.FinishedRefused("scheduling labels are not one ordered group at " + ctx);
      }
      if (k == 0) {
        continue;
      }
      if (info.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT) {
        throw new FinishedModuleReplay.FinishedRefused("scheduling resume is not RETURN_POINT at " + ctx);
      }
    }
    String ownerId = FinishedModuleReplay.bindingId(binding);
    List<FinishedModuleReplay.SpineMethodScope> owned = new ArrayList<>();
    for (FinishedModuleReplay.SpineMethodScope scope : spineScopes) {
      if (scope.owner().equals(ownerId)) {
        owned.add(scope);
      }
    }
    if (owned.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused("scheduling group has no source scopes at " + ctx);
    }
    java.util.Set<String> matchedScope = new java.util.HashSet<>();
    for (int n : positions) {
      var method = methods.get(n);
      var info = method.infos().get(0);
      if (n == positions.get(0)) {
        continue;
      }
      var scope = FinishedModuleReplay.resolveSchedulingScope(method, spineScopes);
      if (scope == null) {
        throw new FinishedModuleReplay.FinishedRefused("scheduling resume has no source scope at " + ctx);
      }
      if (!matchedScope.add(scope.owner() + ";" + scope.entryInfo())) {
        throw new FinishedModuleReplay.FinishedRefused("scheduling scope is not unique at " + ctx);
      }
      if (!scope.entryInfo().equals(FinishedModuleReplay.infoDescriptor(info))) {
        throw new FinishedModuleReplay.FinishedRefused("scheduling scope disagrees with its method at " + ctx);
      }
    }
    java.util.Set<String> ownerKeys = new java.util.HashSet<>();
    for (FinishedModuleReplay.SpineMethodScope scope : owned) {
      ownerKeys.add(scope.owner() + ";" + scope.entryInfo());
    }
    if (!matchedScope.equals(ownerKeys)) {
      throw new FinishedModuleReplay.FinishedRefused("scheduling scopes do not cover the group at " + ctx);
    }
    List<Integer> labels = new ArrayList<>();
    for (int n : full) {
      var info = methods.get(n).infos().get(0);
      if (info.kind() == FinishedModuleReplay.InfoKind.RETURN_POINT) {
        labels.add(info.index());
      }
    }
    List<Integer> references = new ArrayList<>();
    for (int n : full) {
      references.addAll(ownedResumeReferences(methods.get(n)));
    }
    for (int n = 0; n < methods.size(); n++) {
      if (full.contains(n)) {
        continue;
      }
      var refs = ownedResumeReferences(methods.get(n));
      for (int label : labels) {
        if (refs.contains(label)) {
          throw new FinishedModuleReplay.FinishedRefused("scheduling resume has a foreign frame owner at " + ctx);
        }
      }
    }
    if (references.size() != labels.size()
        || new LinkedHashSet<>(references).size() != references.size()
        || !new LinkedHashSet<>(references).equals(new LinkedHashSet<>(labels))) {
      throw new FinishedModuleReplay.FinishedRefused("scheduling resume frame edges are not the complete owned label set at " + ctx);
    }
  }

  /** Additive REF case profile. The owned-info push distinguishes it from
   * legacy word pairs, including malformed REF geometry. Source semantics remain owned by the native
   * join; these are closed physical geometry and complete frame-edge gates.
   * See Note [REF case word-frame boundary] below for which word ops the
   * group gate admits.
   *
   * <p>Note [REF case word-frame boundary]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A REF case group declares no word frame anywhere: the entry and every
   * resume pin {@code incomingW == 0} and {@code savedW == 0}, so code that
   * consumes word-frame state can only be a mixed-profile corruption. The
   * producer never emits such a consumer here: every {@code popW} in
   * generated code sits in a resume whose own block declares the matching
   * saved or incoming words, and the shared {@code Fiber.w} bank only
   * carries declared frame words. This gate therefore refuses {@code
   * popW} and {@code Fiber.w} traffic in the group while admitting plain
   * long locals. Unboxing a boxed scrutinee ({@code checkcast Con$W1} +
   * {@code getfield w0} + {@code lstore}, admitted per method by
   * {@code checkW1ReadWindows}), dispatching on the unboxed value
   * ({@code lload} + compare/switch), and unboxed arm arithmetic all run
   * in method-private long locals without touching the frame, so valid
   * boxed-REF cases with unboxed arms (notably the literal-Int
   * {@code T12433} shape) carry them and must verify. */
  private static boolean isRefCaseCandidate(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions) {
    var first = methods.get(positions.get(0)).infos().get(0);
    return first.kind() == FinishedModuleReplay.InfoKind.FUNCTION
        && first.incomingW() == 0 && first.incomingR() <= 1
        && positions.stream().anyMatch(n -> !ownedResumeReferences(methods.get(n)).isEmpty());
  }

  private static void checkRefCaseGroup(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions) {
    var entry = methods.get(positions.get(0)).infos().get(0);
    String ctx = "collection REF case " + methods.get(positions.get(0)).name();
    if (entry.incomingR() < 0 || entry.formalArity() < 1 || entry.formalArity() > 2
        || entry.formalArity() < entry.incomingR()
        || entry.formalArity() > entry.incomingR() + 1 || entry.savedW() != 0
        || entry.savedR() != 0 || entry.captureWordsFullWidth()) {
      throw new FinishedModuleReplay.FinishedRefused("REF case entry geometry disagrees at " + ctx);
    }
    List<Integer> labels = new ArrayList<>();
    List<Integer> references = new ArrayList<>();
    for (int k = 0; k < positions.size(); k++) {
      int position = positions.get(k);
      var method = methods.get(position);
      var info = method.infos().get(0);
      if (position != positions.get(0) + k || info.index() != entry.index() + k) {
        throw new FinishedModuleReplay.FinishedRefused("REF case labels are not one ordered group at " + ctx);
      }
      if (k > 0) {
        checkRefCaseResumeGeometry(info, ctx);
        labels.add(info.index());
      }
      // See Note [REF case word-frame boundary]: long locals are
      // method-private arm arithmetic, not frame state; only word-frame
      // consumers (popW, Fiber.w bank traffic) mix the REF profile.
      List<FinishedModuleReplay.Op> code = method.code();
      for (int i = 0; i < code.size(); i++) {
        var op = code.get(i);
        if ((op instanceof FinishedModuleReplay.FieldOp field
                && field.owner().equals("ghcjvm.rts.Fiber") && field.name().equals("w"))
            || (op instanceof FinishedModuleReplay.InvokeOp call
                && call.owner().equals("ghcjvm.rts.Fiber") && call.name().equals("popW"))) {
          throw new FinishedModuleReplay.FinishedRefused("REF case mixes a word-frame profile at " + ctx);
        }
      }
      references.addAll(ownedResumeReferences(method));
    }
    for (int n = 0; n < methods.size(); n++) {
      if (!positions.contains(n)
          && ownedResumeReferences(methods.get(n)).stream().anyMatch(labels::contains)) {
        throw new FinishedModuleReplay.FinishedRefused("REF case resume has a foreign frame owner at " + ctx);
      }
    }
    if (references.size() != labels.size()
        || new LinkedHashSet<>(references).size() != references.size()
        || !new LinkedHashSet<>(references).equals(new LinkedHashSet<>(labels))) {
      throw new FinishedModuleReplay.FinishedRefused("REF case resume frame edges are not the complete owned label set at " + ctx);
    }
  }

  /** A THUNK-headed duplicate identity is reserved for the boxed-W1 CAF case profile. */
  private static boolean isWordCaseCandidate(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions) {
    if (positions.size() < 2) return false;
    var entry = methods.get(positions.get(0)).infos().get(0);
    return entry.kind() == FinishedModuleReplay.InfoKind.THUNK
        && entry.formalArity() == 0 && entry.incomingW() == 0 && entry.incomingR() == 0
        && entry.savedW() == 0 && entry.savedR() == 0 && !entry.captureWordsFullWidth()
        && positions.subList(1, positions.size()).stream().anyMatch(n ->
            methods.get(n).infos().get(0).kind() == FinishedModuleReplay.InfoKind.RETURN_POINT);
  }

  /** The one-result-word continuation has a THUNK entry and one RETURN_POINT. */
  private static boolean isWordResultCaseCandidate(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions) {
    if (positions.size() < 2
        || methods.get(positions.get(0)).infos().get(0).kind()
            != FinishedModuleReplay.InfoKind.THUNK
        || positions.subList(1, positions.size()).stream().noneMatch(n ->
            methods.get(n).infos().get(0).kind() == FinishedModuleReplay.InfoKind.RETURN_POINT)) {
      return false;
    }
    FinishedModuleReplay.FinishedMethod entry = methods.get(positions.get(0));
    List<FinishedModuleReplay.Op> code = entry.code();
    int literalWordStores = 0;
    int nextStores = 0;
    for (int i = 0; i + 4 < code.size(); i++) {
      if (code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(new FinishedModuleReplay.FieldOp(
              "getfield", "ghcjvm.rts.Fiber", "w", "[J"))
          && code.get(i + 2) instanceof FinishedModuleReplay.LdcIntOp slot
          && slot.value() >= 0 && slot.value() < 3
          && code.get(i + 3) instanceof FinishedModuleReplay.LdcLongOp
          && code.get(i + 4).equals(new FinishedModuleReplay.ArrayOp("lastore"))) {
        literalWordStores++;
      }
    }
    for (FinishedModuleReplay.Op op : code) {
      if (op.equals(new FinishedModuleReplay.FieldOp(
          "putfield", "ghcjvm.rts.Fiber", "next", "Lghcjvm/rts/Info;"))) nextStores++;
    }
    // Activate this additive profile only when its physical entry and stable-resume
    // markers are present; other THUNK/RETURN_POINT pairs retain the legacy route.
    boolean stableResume = positions.subList(1, positions.size()).stream().anyMatch(n ->
        methods.get(n).infos().get(0).kind() == FinishedModuleReplay.InfoKind.RETURN_POINT
            && methods.get(n).code().stream().anyMatch(op ->
                op instanceof FinishedModuleReplay.InvokeOp call
                    && call.owner().equals("ghcjvm.rts.Fiber")
                    && call.name().equals("reserveCurrentSegment")
                    && call.descriptor().equals("(II)Z")));
    return literalWordStores == 3 && nextStores == 1 && stableResume;
  }

  /** Exact THUNK0 -> one incoming W1/R0 return point for the source-bound word result. */
  private static void checkWordResultCaseGroup(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions) {
    FinishedModuleReplay.FinishedMethod entryMethod = methods.get(positions.get(0));
    String ctx = "collection word-result CAF " + entryMethod.name();
    var entry = entryMethod.infos().get(0);
    if (positions.size() != 2 || entry.kind() != FinishedModuleReplay.InfoKind.THUNK
        || entry.formalArity() != 0 || entry.incomingW() != 0 || entry.incomingR() != 0
        || entry.savedW() != 0 || entry.savedR() != 0 || entry.captureWordsFullWidth()
        || entryMethod.maxLocals() != 2) {
      throw new FinishedModuleReplay.FinishedRefused(
          "word-result CAF entry geometry disagrees at " + ctx);
    }
    int resumePosition = positions.get(1);
    FinishedModuleReplay.FinishedMethod resumeMethod = methods.get(resumePosition);
    var resume = resumeMethod.infos().get(0);
    if (resumePosition != positions.get(0) + 1 || resume.index() != entry.index() + 1
        || resume.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT
        || resume.formalArity() != 1 || resume.incomingW() != 1 || resume.incomingR() != 0
        || resume.savedW() != 0 || resume.savedR() != 0 || resume.captureWordsFullWidth()
        || resumeMethod.maxLocals() != 4) {
      throw new FinishedModuleReplay.FinishedRefused(
          "word-result CAF resume geometry disagrees at " + ctx);
    }
    int workerLabel = checkWordResultEntryWindow(entryMethod, ctx);
    boolean workerFound = false;
    long resultMask = 0;
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      for (var info : method.infos()) {
        if (info.index() == workerLabel) {
          if (info.kind() != FinishedModuleReplay.InfoKind.FUNCTION
              || info.formalArity() != 3 || info.incomingW() != 3 || info.incomingR() != 0
              || info.savedW() != 0 || info.savedR() != 0
              || info.captureWordsFullWidth() || method.binding().equals(entryMethod.binding())) {
            throw new FinishedModuleReplay.FinishedRefused(
                "word-result CAF next target is not the owned W3 worker at " + ctx);
          }
          resultMask = wordResultMaskForWorker(method, ctx);
          workerFound = true;
        }
      }
    }
    if (!workerFound) {
      throw new FinishedModuleReplay.FinishedRefused(
          "word-result CAF next target is missing at " + ctx);
    }
    checkWordResultResumeWindow(resumeMethod, resultMask, ctx);
    List<Integer> entryEdges = ownedResumeReferences(entryMethod);
    List<Integer> resumeEdges = ownedResumeReferences(resumeMethod);
    if (!entryEdges.equals(List.of(resume.index())) || !resumeEdges.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "word-result CAF edges are not one entry-to-resume edge at " + ctx);
    }
    for (int n = 0; n < methods.size(); n++) {
      if (!positions.contains(n)
          && ownedResumeReferences(methods.get(n)).contains(resume.index())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "word-result CAF resume has a foreign owner at " + ctx);
      }
    }
  }

  private static int checkWordResultEntryWindow(
      FinishedModuleReplay.FinishedMethod method, String ctx) {
    List<FinishedModuleReplay.Op> code = method.code();
    int reserve = findInvoke(code, "ghcjvm.rts.Fiber", "reserve");
    int stableReserves = 0;
    int ordinaryReserves = 0;
    int wordStoreCount = 0;
    int pushInfo = findInvoke(code, "ghcjvm.rts.Fiber", "pushInfo");
    int nextStore = findField(code, "putfield", "ghcjvm.rts.Fiber", "next");
    int nextStoreCount = countField(code, "putfield", "ghcjvm.rts.Fiber", "next");
    int[] wordStores = new int[3];
    int[] workerTargets = {-1};
    int workerTargetStore = -1;
    java.util.Arrays.fill(wordStores, -1);
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.Fiber")) {
        if (call.name().equals("reserveCurrentSegment")) stableReserves++;
        if (call.name().equals("reserve")) ordinaryReserves++;
      }
      if (i + 4 < code.size()
          && code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(new FinishedModuleReplay.FieldOp(
              "getfield", "ghcjvm.rts.Fiber", "w", "[J"))
          && code.get(i + 2) instanceof FinishedModuleReplay.LdcIntOp slot
          && slot.value() >= 0 && slot.value() < 3
          && code.get(i + 3) instanceof FinishedModuleReplay.LdcLongOp
          && code.get(i + 4).equals(new FinishedModuleReplay.ArrayOp("lastore"))) {
        wordStores[slot.value()] = i;
        wordStoreCount++;
      }
      if (i + 5 < code.size()
          && code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(new FinishedModuleReplay.LoadOp("aload", 0))
          && code.get(i + 2) instanceof FinishedModuleReplay.FieldOp ownerInfos
          && ownerInfos.op().equals("getfield") && ownerInfos.owner().equals(method.owner())
          && ownerInfos.name().equals("infos")
          && ownerInfos.descriptor().equals("[Lghcjvm/rts/Info;")
          && code.get(i + 3) instanceof FinishedModuleReplay.LdcIntOp target
          && code.get(i + 4).equals(new FinishedModuleReplay.ArrayOp("aaload"))
          && code.get(i + 5).equals(new FinishedModuleReplay.FieldOp(
              "putfield", "ghcjvm.rts.Fiber", "next", "Lghcjvm/rts/Info;"))) {
        workerTargets[0] = target.value();
        workerTargetStore = i + 5;
      }
    }
    if (ordinaryReserves != 1 || stableReserves != 0
        || !hasReserveWindow(code, "reserve", 0, 1)
        || reserve < 0 || !ordinaryReserveFailureWindow(code, reserve, ctx)
        || wordStoreCount != 3 || wordStores[0] < 0 || wordStores[1] < 0 || wordStores[2] < 0
        || !(reserve < pushInfo && pushInfo < wordStores[0] && wordStores[0] < wordStores[1]
            && wordStores[1] < wordStores[2] && wordStores[2] < nextStore
            && nextStore == workerTargetStore && nextStoreCount == 1)
        || workerTargets[0] < 0 || ownedResumeReferences(method).size() != 1
        || countInvoke(code, "ghcjvm.rts.Fiber", "pushInfo") != 1
        || countInvoke(code, "ghcjvm.rts.Fiber", "pushW") != 0
        || countInvoke(code, "ghcjvm.rts.Fiber", "popR") != 0
        || countInvoke(code, "ghcjvm.rts.Fiber", "popW") != 0
        || !(code.get(code.size() - 2) instanceof FinishedModuleReplay.LdcIntOp done)
        || done.value() != 0
        || !(code.get(code.size() - 1) instanceof FinishedModuleReplay.IReturnOp)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "word-result CAF entry does not reserve, stage three words, set next, and continue at " + ctx);
    }
    return workerTargets[0];
  }

  private static boolean ordinaryReserveFailureWindow(
      List<FinishedModuleReplay.Op> code, int reserve, String ctx) {
    if (reserve + 5 >= code.size()
        || !(code.get(reserve + 1) instanceof FinishedModuleReplay.IfNeOp branch)
        || !code.get(reserve + 2).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !code.get(reserve + 3).equals(new FinishedModuleReplay.InvokeOp(
            "invokevirtual", "ghcjvm.rts.Fiber", "reserveFailed", "()I"))
        || !(code.get(reserve + 4) instanceof FinishedModuleReplay.IReturnOp)
        || !(code.get(reserve + 5) instanceof FinishedModuleReplay.LabelOp label)
        || !branch.target().equals(label.name())) {
      throw new FinishedModuleReplay.FinishedRefused(
          "word-result CAF ordinary reserve failure branch is not untouched at " + ctx);
    }
    return true;
  }

  /**
   * Distinct closed profile: one THUNK0 entry plus one W1 word-result
   * resume through the generic word apply (imported callee value,
   * source literal, constructor boxing in the resume). It is disjoint
   * from the W3-worker word-result lane (no staged bank stores, no
   * owned next worker), the boxed-Double lane (no W1 unboxing in the
   * entry) and the three-method boxed-W1 chain (exactly two methods).
   * Source semantics stay owned by the native join; this gate pins
   * dispatch geometry, frame edges, bounded table windows and local
   * counts.
   */
  private static boolean isBoxedWordCallCandidate(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions) {
    if (positions.size() != 2) {
      return false;
    }
    FinishedModuleReplay.FinishedMethod entry = methods.get(positions.get(0));
    FinishedModuleReplay.FinishedMethod resume = methods.get(positions.get(1));
    var entryInfo = entry.infos().get(0);
    var resumeInfo = resume.infos().get(0);
    if (entryInfo.kind() != FinishedModuleReplay.InfoKind.THUNK
        || entryInfo.formalArity() != 0 || entryInfo.incomingW() != 0 || entryInfo.incomingR() != 0
        || entryInfo.savedW() != 0 || entryInfo.savedR() != 0 || entryInfo.captureWordsFullWidth()
        || resumeInfo.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT
        || resumeInfo.formalArity() != 1 || resumeInfo.incomingW() != 1 || resumeInfo.incomingR() != 0
        || resumeInfo.savedW() != 0 || resumeInfo.savedR() != 0
        || resumeInfo.captureWordsFullWidth()) {
      return false;
    }
    boolean apply = false;
    boolean unbox = false;
    boolean staged = false;
    for (FinishedModuleReplay.Op op : entry.code()) {
      if (op instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.Apply") && call.name().equals("applyWord")
          && call.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")) {
        apply = true;
      }
      if (op instanceof FinishedModuleReplay.CheckCastOp cast
          && cast.cls().equals("ghcjvm.rts.Con$W1")) {
        unbox = true;
      }
      if (op instanceof FinishedModuleReplay.ArrayOp array && array.op().equals("lastore")) {
        staged = true;
      }
    }
    boolean stable =
        findInvoke(resume.code(), "ghcjvm.rts.Fiber", "reserveCurrentSegment") >= 0;
    return apply && !unbox && !staged && stable;
  }

  /** Exact THUNK0 plus one W1 word-result resume for the source-bound word apply. */
  private static void checkBoxedWordCallGroup(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions) {
    FinishedModuleReplay.FinishedMethod entryMethod = methods.get(positions.get(0));
    FinishedModuleReplay.FinishedMethod resumeMethod = methods.get(positions.get(1));
    String ctx = "collection boxed-word-call " + entryMethod.name();
    var entry = entryMethod.infos().get(0);
    var resume = resumeMethod.infos().get(0);
    if (positions.get(1) != positions.get(0) + 1 || resume.index() != entry.index() + 1
        || entry.kind() != FinishedModuleReplay.InfoKind.THUNK
        || entry.formalArity() != 0 || entry.incomingW() != 0 || entry.incomingR() != 0
        || entry.savedW() != 0 || entry.savedR() != 0 || entry.captureWordsFullWidth()
        || entryMethod.maxLocals() != 2 || resumeMethod.maxLocals() != 5) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word-call entry/resume placement disagrees at " + ctx);
    }
    if (resume.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT
        || resume.formalArity() != 1 || resume.incomingW() != 1 || resume.incomingR() != 0
        || resume.savedW() != 0 || resume.savedR() != 0 || resume.captureWordsFullWidth()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word-call resume geometry disagrees at " + ctx);
    }
    checkBoxedWordCallEntryWindow(entryMethod, ctx);
    checkBoxedWordCallResumeWindow(resumeMethod, ctx);
    List<Integer> entryEdges = ownedResumeReferences(entryMethod);
    List<Integer> resumeEdges = ownedResumeReferences(resumeMethod);
    if (!entryEdges.equals(List.of(resume.index())) || !resumeEdges.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word-call edges are not one entry-to-resume edge at " + ctx);
    }
    for (int n = 0; n < methods.size(); n++) {
      if (!positions.contains(n)
          && ownedResumeReferences(methods.get(n)).contains(resume.index())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "boxed-word-call resume has a foreign frame owner at " + ctx);
      }
    }
  }

  /**
   * The entry reserves exactly one REF frame with the untouched failure
   * branch, publishes its own resume edge, loads the callee value from
   * the proven statics row, applies the source literal through the
   * generic word transfer, and returns the transfer status at once: no
   * bank staging, no owned next worker, no continuation pops.
   */
  private static void checkBoxedWordCallEntryWindow(
      FinishedModuleReplay.FinishedMethod method, String ctx) {
    List<FinishedModuleReplay.Op> code = method.code();
    int reserve = findInvoke(code, "ghcjvm.rts.Fiber", "reserve");
    int stable = findInvoke(code, "ghcjvm.rts.Fiber", "reserveCurrentSegment");
    int apply = -1;
    int staged = 0;
    int statics = 0;
    int staticsEnd = -1;
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.Apply") && call.name().equals("applyWord")
          && call.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")) {
        apply = i;
      }
      if (code.get(i) instanceof FinishedModuleReplay.ArrayOp array
          && array.op().equals("lastore")) {
        staged++;
      }
      if (i + 4 < code.size()
          && code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(new FinishedModuleReplay.LoadOp("aload", 0))
          && code.get(i + 2) instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals("getfield") && field.owner().equals(method.owner())
          && field.name().equals("statics")
          && field.descriptor().equals("[Ljava/lang/Object;")
          && code.get(i + 3) instanceof FinishedModuleReplay.LdcIntOp
          && code.get(i + 4).equals(new FinishedModuleReplay.ArrayOp("aaload"))) {
        statics++;
        staticsEnd = i + 4;
      }
    }
    // The operand window and the failure branch both pin the one and
    // only reserve: a first (9, 9) reserve with a later (0, 1) reserve
    // must not satisfy the entry through the later window.
    if (reserve < 0 || stable >= 0
        || countInvoke(code, "ghcjvm.rts.Fiber", "reserve") != 1
        || !hasReserveWindow(code, "reserve", 0, 1)
        || !boxedWordCallFailureWindow(code, reserve, ctx)
        || countInvoke(code, "ghcjvm.rts.Fiber", "pushInfo") != 1
        || countInvoke(code, "ghcjvm.rts.Fiber", "pushW") != 0
        || countInvoke(code, "ghcjvm.rts.Fiber", "popR") != 0
        || countInvoke(code, "ghcjvm.rts.Fiber", "popW") != 0
        || countField(code, "putfield", "ghcjvm.rts.Fiber", "next") != 0
        || apply < 0 || staged != 0 || statics != 1 || staticsEnd != apply - 2
        || !(code.get(apply - 1) instanceof FinishedModuleReplay.LdcLongOp)
        || code.size() < 2
        || !(code.get(code.size() - 1) instanceof FinishedModuleReplay.IReturnOp)
        || ownedResumeReferences(method).size() != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word-call entry does not reserve, publish, load the callee value,"
              + " apply the literal and return at " + ctx);
    }
  }

  private static boolean boxedWordCallFailureWindow(
      List<FinishedModuleReplay.Op> code, int reserve, String ctx) {
    if (reserve + 5 >= code.size()
        || !(code.get(reserve + 1) instanceof FinishedModuleReplay.IfNeOp branch)
        || !code.get(reserve + 2).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !code.get(reserve + 3).equals(new FinishedModuleReplay.InvokeOp(
            "invokevirtual", "ghcjvm.rts.Fiber", "reserveFailed", "()I"))
        || !(code.get(reserve + 4) instanceof FinishedModuleReplay.IReturnOp)
        || !(code.get(reserve + 5) instanceof FinishedModuleReplay.LabelOp label)
        || !branch.target().equals(label.name())) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word-call reserve failure branch is not untouched at " + ctx);
    }
    return true;
  }

  /**
   * The resume holds the stable segment without growth, pops its own
   * return Info first, reads the single result word, allocates the
   * source-cons cell with the exact charge, roots it once, and returns
   * status 1 through the CAF update.
   */
  private static void checkBoxedWordCallResumeWindow(
      FinishedModuleReplay.FinishedMethod method, String ctx) {
    List<FinishedModuleReplay.Op> code = method.code();
    int reserve = findInvoke(code, "ghcjvm.rts.Fiber", "reserveCurrentSegment");
    int ordinary = findInvoke(code, "ghcjvm.rts.Fiber", "reserve");
    if (reserve < 0 || ordinary >= 0 || !hasReserveWindow(code, "reserveCurrentSegment", 0, 0)
        || !boxedWordCallStableFailureWindow(code, reserve, ctx)
        || countInvoke(code, "ghcjvm.rts.Fiber", "pushInfo") != 0
        || countInvoke(code, "ghcjvm.rts.Fiber", "pushW") != 0
        || countInvoke(code, "ghcjvm.rts.Fiber", "popW") != 0) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word-call resume does not hold its frame and pop its own return at " + ctx);
    }
    int pop = -1;
    int reads = 0;
    int boxes = 0;
    int boxAt = -1;
    int charges = 0;
    int chargeAt = -1;
    int roots = 0;
    int rootAt = -1;
    int storeAt = -1;
    int cons = 0;
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.Fiber") && call.name().equals("popR")
          && call.descriptor().equals("()Ljava/lang/Object;")) {
        pop = i;
      }
      if (i + 4 < code.size()
          && code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1) instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals("getfield") && field.owner().equals("ghcjvm.rts.Fiber")
          && field.name().equals("w") && field.descriptor().equals("[J")
          && code.get(i + 2) instanceof FinishedModuleReplay.LdcIntOp slot
          && slot.value() == 0
          && code.get(i + 3).equals(new FinishedModuleReplay.ArrayOp("laload"))
          && code.get(i + 4) instanceof FinishedModuleReplay.StoreOp store
          && store.op().equals("lstore") && store.slot() == 2) {
        reads++;
      }
      if (code.get(i) instanceof FinishedModuleReplay.NewOp box
          && box.cls().equals("ghcjvm.rts.Con$W1")) {
        boxes++;
        boxAt = i;
      }
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.AllocationCharge")
          && call.name().equals("chargeAfterSuccess")
          && call.descriptor().equals("(Lghcjvm/rts/Fiber;J)V")) {
        charges++;
        chargeAt = i;
      }
      if (i + 4 < code.size()
          && code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1) instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals("getfield") && field.owner().equals("ghcjvm.rts.Fiber")
          && field.name().equals("r") && field.descriptor().equals("[Ljava/lang/Object;")
          && code.get(i + 2) instanceof FinishedModuleReplay.LdcIntOp bank
          && bank.value() == 0
          && code.get(i + 3).equals(new FinishedModuleReplay.LoadOp("aload", 4))
          && code.get(i + 4).equals(new FinishedModuleReplay.ArrayOp("aastore"))) {
        roots++;
        rootAt = i;
      }
      if (code.get(i) instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals("getfield") && field.owner().equals(method.owner())
          && field.name().equals("cons") && field.descriptor().equals("[Lghcjvm/rts/Info;")) {
        cons++;
      }
      if (code.get(i) instanceof FinishedModuleReplay.StoreOp store
          && store.op().equals("astore") && store.slot() == 4) {
        storeAt = i;
      }
    }
    // The charge runs exactly after the successful constructor init
    // (new, dup, receiver, cons window, field load, init, receiver,
    // charge literal, charge: ten ops), and the box store plus the
    // bank root stay ordered after the charge: charging before the
    // allocation, or rooting before the charge, refuses here rather
    // than merely counting the operations.
    if (pop < 0 || reads != 1 || boxes != 1 || charges != 1 || roots != 1 || cons != 1
        || chargeAt != boxAt + 10 || storeAt < chargeAt || rootAt < storeAt
        || !boxedWordCallPopWindow(code, pop)
        || !boxedWordCallBoxWindow(method, code, boxAt)
        || !boxedWordCallChargeWindow(code, chargeAt)
        || !(code.get(code.size() - 2) instanceof FinishedModuleReplay.LdcIntOp done)
        || done.value() != 1
        || !(code.get(code.size() - 1) instanceof FinishedModuleReplay.IReturnOp)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word-call resume does not read, box, charge, root and return at " + ctx);
    }
  }

  private static boolean boxedWordCallStableFailureWindow(
      List<FinishedModuleReplay.Op> code, int reserve, String ctx) {
    if (reserve + 5 >= code.size()
        || !(code.get(reserve + 1) instanceof FinishedModuleReplay.IfNeOp branch)
        || !code.get(reserve + 2).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !code.get(reserve + 3).equals(new FinishedModuleReplay.InvokeOp(
            "invokevirtual", "ghcjvm.rts.Fiber", "reserveFailed", "()I"))
        || !(code.get(reserve + 4) instanceof FinishedModuleReplay.IReturnOp)
        || !(code.get(reserve + 5) instanceof FinishedModuleReplay.LabelOp label)
        || !branch.target().equals(label.name())) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word-call stable reserve failure branch is not untouched at " + ctx);
    }
    int pop = -1;
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.Fiber") && call.name().equals("popR")
          && call.descriptor().equals("()Ljava/lang/Object;")) {
        pop = i;
      }
    }
    if (pop != reserve + 7
        || !code.get(pop - 1).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !(code.get(pop + 1) instanceof FinishedModuleReplay.PopOp)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word-call resume does not pop its own return first at " + ctx);
    }
    return true;
  }

  private static boolean boxedWordCallPopWindow(
      List<FinishedModuleReplay.Op> code, int pop) {
    return pop + 1 < code.size()
        && code.get(pop - 1).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        && code.get(pop + 1) instanceof FinishedModuleReplay.PopOp;
  }

  private static boolean boxedWordCallBoxWindow(
      FinishedModuleReplay.FinishedMethod method,
      List<FinishedModuleReplay.Op> code, int boxAt) {
    return boxAt >= 0
        && boxAt + 8 < code.size()
        && code.get(boxAt + 1) instanceof FinishedModuleReplay.DupOp
        && code.get(boxAt + 2).equals(new FinishedModuleReplay.LoadOp("aload", 0))
        && code.get(boxAt + 3) instanceof FinishedModuleReplay.FieldOp field
        && field.op().equals("getfield") && field.owner().equals(method.owner())
        && field.name().equals("cons") && field.descriptor().equals("[Lghcjvm/rts/Info;")
        && code.get(boxAt + 4) instanceof FinishedModuleReplay.LdcIntOp
        && code.get(boxAt + 5).equals(new FinishedModuleReplay.ArrayOp("aaload"))
        && code.get(boxAt + 6).equals(new FinishedModuleReplay.LoadOp("lload", 2))
        && code.get(boxAt + 7) instanceof FinishedModuleReplay.InvokeOp init
        && init.op().equals("invokespecial") && init.owner().equals("ghcjvm.rts.Con$W1")
        && init.name().equals("<init>") && init.descriptor().equals("(Lghcjvm/rts/Info;J)V");
  }

  private static boolean boxedWordCallChargeWindow(
      List<FinishedModuleReplay.Op> code, int chargeAt) {
    return chargeAt >= 2
        && code.get(chargeAt - 1) instanceof FinishedModuleReplay.LdcLongOp charge
        && charge.value() == 16L
        && code.get(chargeAt - 2).equals(new FinishedModuleReplay.LoadOp("aload", 1));
  }

  private static int countInvoke(
      List<FinishedModuleReplay.Op> code, String owner, String name) {
    int count = 0;
    for (FinishedModuleReplay.Op op : code) {
      if (op instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals(owner) && call.name().equals(name)) count++;
    }
    return count;
  }

  private static int findField(
      List<FinishedModuleReplay.Op> code, String op, String owner, String name) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals(op) && field.owner().equals(owner) && field.name().equals(name)) {
        return i;
      }
    }
    return -1;
  }

  private static int countField(
      List<FinishedModuleReplay.Op> code, String op, String owner, String name) {
    int count = 0;
    for (FinishedModuleReplay.Op element : code) {
      if (element instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals(op) && field.owner().equals(owner) && field.name().equals(name)) {
        count++;
      }
    }
    return count;
  }

  /** The source-bound observer preserves the exact width of its owned FMA worker. */
  private static long wordResultMaskForWorker(
      FinishedModuleReplay.FinishedMethod method, String ctx) {
    List<FinishedModuleReplay.InvokeOp> calls = method.code().stream()
        .filter(op -> op instanceof FinishedModuleReplay.InvokeOp)
        .map(op -> (FinishedModuleReplay.InvokeOp) op)
        .filter(call -> call.owner().equals("java.lang.Math") && call.name().equals("fma"))
        .toList();
    if (calls.size() == 1 && calls.get(0).op().equals("invokestatic")) {
      if (calls.get(0).descriptor().equals("(FFF)F")) return 0xffff_ffffL;
      if (calls.get(0).descriptor().equals("(DDD)D")) return -1L;
    }
    throw new FinishedModuleReplay.FinishedRefused(
        "word-result CAF target lacks one typed FMA result at " + ctx);
  }

  private static void checkWordResultResumeWindow(
      FinishedModuleReplay.FinishedMethod method, long resultMask, String ctx) {
    List<FinishedModuleReplay.Op> code = method.code();
    int stableReserve = findInvoke(code, "ghcjvm.rts.Fiber", "reserveCurrentSegment");
    int infoPop = findInvoke(code, "ghcjvm.rts.Fiber", "popR");
    int wordRead = -1;
    int mask = -1;
    int applyFrame = findInvoke(code, "ghcjvm.rts.ApplyFrame", "ref");
    int applyWord = findInvoke(code, "ghcjvm.rts.Apply", "applyWord");
    if (countInvoke(code, "ghcjvm.rts.Fiber", "reserve") != 0
        || countInvoke(code, "ghcjvm.rts.Fiber", "reserveCurrentSegment") != 1
        || stableReserve < 0 || !hasReserveWindow(code, "reserveCurrentSegment", 0, 2)
        || !checkStableReserveFailureWindowForWordResult(code, stableReserve, ctx)
        || infoPop < 0 || infoPop <= stableReserve || infoPop + 1 >= code.size()
        || !code.get(infoPop - 1).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !(code.get(infoPop + 1) instanceof FinishedModuleReplay.PopOp)
        || countInvoke(code, "ghcjvm.rts.Fiber", "popR") != 1
        || countInvoke(code, "ghcjvm.rts.Fiber", "popW") != 0
        || applyFrame < 0 || applyWord < 0 || applyFrame <= infoPop || applyWord <= applyFrame
        || countInvoke(code, "ghcjvm.rts.ApplyFrame", "ref") != 1
        || countInvoke(code, "ghcjvm.rts.Apply", "applyWord") != 1
        || countInvoke(code, "ghcjvm.rts.Fiber", "pushR") != 1
        || countInvoke(code, "ghcjvm.rts.Fiber", "pushInfo") != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "word-result CAF resume does not use one stable reserved word transfer at " + ctx);
    }
    for (int i = infoPop + 2; i + 3 < code.size(); i++) {
      if (code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(new FinishedModuleReplay.FieldOp(
              "getfield", "ghcjvm.rts.Fiber", "w", "[J"))
          && code.get(i + 2).equals(new FinishedModuleReplay.LdcIntOp(0))
          && code.get(i + 3).equals(new FinishedModuleReplay.ArrayOp("laload"))
          && i + 4 < code.size() && code.get(i + 4) instanceof FinishedModuleReplay.StoreOp store
          && store.op().equals("lstore") && store.slot() == 2) wordRead = i;
    }
    for (int i = 0; i + 3 < code.size(); i++) {
      if (code.get(i).equals(new FinishedModuleReplay.LoadOp("lload", 2))
          && code.get(i + 1).equals(new FinishedModuleReplay.LdcLongOp(resultMask))
          && code.get(i + 2).equals(new FinishedModuleReplay.LAndOp())
          && code.get(i + 3).equals(new FinishedModuleReplay.StoreOp("lstore", 2))) mask = i;
    }
    if (wordRead <= infoPop + 1 || mask != wordRead + 5 || mask >= applyFrame) {
      throw new FinishedModuleReplay.FinishedRefused(
          "word-result CAF resume lacks the bounded word0 read and matching result-width mask at " + ctx);
    }
    int pushR = findInvoke(code, "ghcjvm.rts.Fiber", "pushR");
    int pushInfo = findInvoke(code, "ghcjvm.rts.Fiber", "pushInfo");
    if (pushR <= mask || applyFrame <= pushR || pushInfo <= applyFrame
        || applyWord <= pushInfo
        || !(code.get(code.size() - 1) instanceof FinishedModuleReplay.IReturnOp)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "word-result CAF resume does not build the REF frame before itos at " + ctx);
    }
    if (pushR < 5 || pushR + 3 >= code.size()
        || !code.get(pushR - 5).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !code.get(pushR - 4).equals(new FinishedModuleReplay.LoadOp("aload", 0))
        || !code.get(pushR - 3).equals(new FinishedModuleReplay.FieldOp(
            "getfield", method.owner(), "statics", "[Ljava/lang/Object;"))
        || !(code.get(pushR - 2) instanceof FinishedModuleReplay.LdcIntOp)
        || !code.get(pushR - 1).equals(new FinishedModuleReplay.ArrayOp("aaload"))
        || !code.get(pushR + 1).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !code.get(pushR + 2).equals(new FinishedModuleReplay.InvokeOp(
            "invokestatic", "ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;"))
        || !code.get(pushR + 3).equals(new FinishedModuleReplay.InvokeOp(
            "invokevirtual", "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"))
        || applyWord < 6
        || !code.get(applyWord - 6).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !code.get(applyWord - 5).equals(new FinishedModuleReplay.LoadOp("aload", 0))
        || !code.get(applyWord - 4).equals(new FinishedModuleReplay.FieldOp(
            "getfield", method.owner(), "statics", "[Ljava/lang/Object;"))
        || !(code.get(applyWord - 3) instanceof FinishedModuleReplay.LdcIntOp)
        || !code.get(applyWord - 2).equals(new FinishedModuleReplay.ArrayOp("aaload"))
        || !code.get(applyWord - 1).equals(new FinishedModuleReplay.LoadOp("lload", 2))
        || !code.get(applyWord).equals(new FinishedModuleReplay.InvokeOp(
            "invokestatic", "ghcjvm.rts.Apply", "applyWord",
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"))) {
      throw new FinishedModuleReplay.FinishedRefused(
          "word-result CAF resume uses a wrong table or runtime receiver at " + ctx);
    }
  }

  private static boolean checkStableReserveFailureWindowForWordResult(
      List<FinishedModuleReplay.Op> code, int reserve, String ctx) {
    checkStableReserveFailureWindow(code, reserve, ctx);
    return true;
  }

  /** Exact two-method boxed-Double CAF shape; other THUNK groups stay closed. */
  private static boolean isDoubleCaseCandidate(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions) {
    if (positions.size() != 2) return false;
    FinishedModuleReplay.FinishedMethod entry = methods.get(positions.get(0));
    FinishedModuleReplay.FinishedMethod resume = methods.get(positions.get(1));
    boolean entrySpine = entry.code().stream().anyMatch(op -> op instanceof FinishedModuleReplay.InvokeOp call
        && call.owner().equals("ghcjvm.rts.Apply") && call.name().equals("applyWord")
        && call.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"))
        && entry.code().stream().anyMatch(op -> op instanceof FinishedModuleReplay.CheckCastOp cast
            && cast.cls().equals("ghcjvm.rts.Con$W1"));
    boolean resumeFrame = resume.code().stream().anyMatch(op -> op instanceof FinishedModuleReplay.InvokeOp call
        && call.owner().equals("ghcjvm.rts.Fiber")
        && call.name().equals("reserveCurrentSegment") && call.descriptor().equals("(II)Z"));
    return entrySpine && resumeFrame
        && entry.infos().get(0).kind()
            == FinishedModuleReplay.InfoKind.THUNK
        && resume.infos().get(0).kind()
            == FinishedModuleReplay.InfoKind.RETURN_POINT;
  }

  /** Narrow D# CAF → one R1 continuation for integerFromWord64# formatting. */
  private static void checkDoubleCaseGroup(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions) {
    var entry = methods.get(positions.get(0)).infos().get(0);
    var resume = methods.get(positions.get(1)).infos().get(0);
    String ctx = "collection boxed-Double case " + methods.get(positions.get(0)).name();
    if (entry.kind() != FinishedModuleReplay.InfoKind.THUNK
        || entry.formalArity() != 0 || entry.incomingW() != 0 || entry.incomingR() != 0
        || entry.savedW() != 0 || entry.savedR() != 0 || entry.captureWordsFullWidth()
        || positions.get(1) != positions.get(0) + 1
        || resume.index() != entry.index() + 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-Double case entry/resume placement disagrees at " + ctx);
    }
    checkDoubleCaseResumeGeometry(resume, ctx);
    FinishedModuleReplay.FinishedMethod entryMethod = methods.get(positions.get(0));
    FinishedModuleReplay.FinishedMethod resumeMethod = methods.get(positions.get(1));
    if (entryMethod.code().stream().anyMatch(op -> op instanceof FinishedModuleReplay.InvokeOp call
        && call.owner().equals("ghcjvm.rts.Fiber")
        && (call.name().equals("popR") || call.name().equals("popW")))) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-Double case entry pops a continuation value at " + ctx);
    }
    checkDoubleCaseEntryWindow(entryMethod, ctx);
    checkDoubleCaseResumeWindow(resumeMethod, ctx);
    List<Integer> entryEdges = ownedResumeReferences(entryMethod);
    List<Integer> resumeEdges = ownedResumeReferences(resumeMethod);
    if (!entryEdges.equals(List.of(resume.index())) || !resumeEdges.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-Double case edges are not one entry-to-resume edge at " + ctx
              + ": entry=" + entryEdges + " resume=" + resumeEdges);
    }
    for (int n = 0; n < methods.size(); n++) {
      if (!positions.contains(n)
          && ownedResumeReferences(methods.get(n)).contains(resume.index())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "boxed-Double resume has a foreign frame owner at " + ctx);
      }
    }
  }

  private static void checkDoubleCaseResumeGeometry(
      FinishedModuleReplay.MethodInfo info, String ctx) {
    if (info.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT
        || info.formalArity() != 1 || info.incomingW() != 0 || info.incomingR() != 1
        || info.savedW() != 0 || info.savedR() != 0 || info.captureWordsFullWidth()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-Double resume geometry disagrees at " + ctx);
    }
  }

  private static void checkDoubleCaseEntryWindow(
      FinishedModuleReplay.FinishedMethod method, String ctx) {
    List<FinishedModuleReplay.Op> code = method.code();
    int w1Reads = 0;
    int reserves = 0;
    int stableReserves = 0;
    int applyWords = 0;
    int ownEdges = ownedResumeReferences(method).size();
    for (int i = 0; i + 6 < code.size(); i++) {
      if (code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(new FinishedModuleReplay.FieldOp(
              "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
          && code.get(i + 2).equals(new FinishedModuleReplay.LdcIntOp(0))
          && code.get(i + 3).equals(new FinishedModuleReplay.ArrayOp("aaload"))
          && code.get(i + 4).equals(new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con$W1"))
          && code.get(i + 5).equals(new FinishedModuleReplay.FieldOp(
              "getfield", "ghcjvm.rts.Con$W1", "w0", "J"))
          && code.get(i + 6) instanceof FinishedModuleReplay.StoreOp store
          && store.op().equals("lstore") && store.slot() >= 2
          && store.slot() < method.maxLocals() - 1) {
        w1Reads++;
      }
    }
    for (FinishedModuleReplay.Op op : code) {
      if (op instanceof FinishedModuleReplay.InvokeOp call) {
        if (call.owner().equals("ghcjvm.rts.Fiber") && call.name().equals("reserve")) reserves++;
        if (call.owner().equals("ghcjvm.rts.Fiber")
            && call.name().equals("reserveCurrentSegment")) stableReserves++;
        if (call.owner().equals("ghcjvm.rts.Apply") && call.name().equals("applyWord")
            && call.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")) applyWords++;
      }
    }
    if (w1Reads != 1 || reserves != 1 || stableReserves != 0
        || !hasReserveWindow(code, "reserve", 0, 1)
        || applyWords != 1 || ownEdges != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-Double entry lacks one D# word read, reserve, continuation edge, or word apply at " + ctx);
    }
    // The single reserve carries the same untouched failure window the
    // boxed-word entry requires: the popped-boolean shape never emits.
    boxedWordCallFailureWindow(code, findInvoke(code, "ghcjvm.rts.Fiber", "reserve"), ctx);
  }

  private static void checkDoubleCaseResumeWindow(
      FinishedModuleReplay.FinishedMethod method, String ctx) {
    List<FinishedModuleReplay.Op> code = method.code();
    var infoPop = new FinishedModuleReplay.InvokeOp(
        "invokevirtual", "ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;");
    List<Integer> infoPops = new ArrayList<>();
    int ordinaryReserves = 0;
    int stableReserves = 0;
    int applyFrames = 0;
    int pushRefs = 0;
    int applyWords = 0;
    int wordPops = 0;
    boolean pushIncomingR0 = false;
    for (int i = 0; i < code.size(); i++) {
      FinishedModuleReplay.Op op = code.get(i);
      if (op.equals(infoPop)) infoPops.add(i);
      if (op instanceof FinishedModuleReplay.InvokeOp call) {
        if (call.owner().equals("ghcjvm.rts.Fiber") && call.name().equals("reserve")) ordinaryReserves++;
        if (call.owner().equals("ghcjvm.rts.Fiber") && call.name().equals("reserveCurrentSegment")) stableReserves++;
        if (call.owner().equals("ghcjvm.rts.Fiber") && call.name().equals("popW")) wordPops++;
        if (call.owner().equals("ghcjvm.rts.Fiber") && call.name().equals("pushR")
            && call.descriptor().equals("(Ljava/lang/Object;)V")) pushRefs++;
        if (call.owner().equals("ghcjvm.rts.ApplyFrame") && call.name().equals("ref")
            && call.descriptor().equals("()Lghcjvm/rts/Info;")) applyFrames++;
        if (call.owner().equals("ghcjvm.rts.Apply") && call.name().equals("applyWord")
            && call.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")) applyWords++;
      }
      if (i + 5 < code.size()
          && code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 2).equals(new FinishedModuleReplay.FieldOp(
              "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
          && code.get(i + 3).equals(new FinishedModuleReplay.LdcIntOp(0))
          && code.get(i + 4).equals(new FinishedModuleReplay.ArrayOp("aaload"))
          && code.get(i + 5).equals(new FinishedModuleReplay.InvokeOp(
              "invokevirtual", "ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"))) {
        pushIncomingR0 = true;
      }
    }
    if (infoPops.size() != 1 || infoPops.get(0) < 1
        || !code.get(infoPops.get(0) - 1).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || infoPops.get(0) + 1 >= code.size()
        || !(code.get(infoPops.get(0) + 1) instanceof FinishedModuleReplay.PopOp)
        || ordinaryReserves != 0 || stableReserves != 1 || wordPops != 0
        || !hasReserveWindow(code, "reserveCurrentSegment", 0, 4)
        || applyFrames != 2 || pushRefs != 2 || applyWords != 1 || !pushIncomingR0
        || stableReservesBefore(code, infoPops.get(0)) != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-Double resume does not preserve its stable reserved R1 transfer at " + ctx);
    }
    int reserve = findInvoke(code, "ghcjvm.rts.Fiber", "reserveCurrentSegment");
    checkStableReserveFailureWindow(code, reserve, ctx);
  }

  private static int stableReservesBefore(List<FinishedModuleReplay.Op> code, int before) {
    int count = 0;
    for (int i = 0; i < before; i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.Fiber")
          && call.name().equals("reserveCurrentSegment")) count++;
    }
    return count;
  }

  private static int findInvoke(
      List<FinishedModuleReplay.Op> code, String owner, String name) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals(owner) && call.name().equals(name)) return i;
    }
    return -1;
  }

  private static boolean hasReserveWindow(
      List<FinishedModuleReplay.Op> code, String name, int words, int refs) {
    for (int i = 3; i < code.size(); i++) {
      if (code.get(i).equals(new FinishedModuleReplay.InvokeOp(
              "invokevirtual", "ghcjvm.rts.Fiber", name, "(II)Z"))
          && code.get(i - 3).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i - 2).equals(new FinishedModuleReplay.LdcIntOp(words))
          && code.get(i - 1).equals(new FinishedModuleReplay.LdcIntOp(refs))) {
        return true;
      }
    }
    return false;
  }

  /**
   * Closed CAF case group for a boxed one-word constructor. Source replay
   * owns the constructor/tag meaning and complete method body; this gate
   * pins the Java dispatch geometry, CAF ownership, bounded W1 field read,
   * and (when present) the stable saved-word pop/root restore window.
   */
  private static void checkWordCaseGroup(
      List<FinishedModuleReplay.FinishedMethod> methods, List<Integer> positions) {
    var entry = methods.get(positions.get(0)).infos().get(0);
    String ctx = "collection boxed-word case " + methods.get(positions.get(0)).name();
    if (positions.size() != 3 || entry.kind() != FinishedModuleReplay.InfoKind.THUNK
        || entry.formalArity() != 0 || entry.incomingW() != 0 || entry.incomingR() != 0
        || entry.savedW() != 0 || entry.savedR() != 0 || entry.captureWordsFullWidth()) {
      throw new FinishedModuleReplay.FinishedRefused("boxed-word case entry geometry disagrees at " + ctx);
    }
    List<Integer> labels = new ArrayList<>();
    for (int k = 0; k < positions.size(); k++) {
      int position = positions.get(k);
      var method = methods.get(position);
      var info = method.infos().get(0);
      if (position != positions.get(0) + k || info.index() != entry.index() + k) {
        throw new FinishedModuleReplay.FinishedRefused("boxed-word case labels are not one ordered group at " + ctx);
      }
      if (k > 0) {
        checkWordCaseResumeGeometry(info, ctx);
        labels.add(info.index());
        checkWordCaseResumeWindows(method, ctx);
        int wantSavedW = k == 1 ? 0 : 1;
        if (info.savedW() != wantSavedW) {
          throw new FinishedModuleReplay.FinishedRefused(
              "boxed-word case resume saved-word role disagrees at " + ctx);
        }
      } else if (method.code().stream().anyMatch(op -> op instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.Fiber")
          && (call.name().equals("popR") || call.name().equals("popW")))) {
        throw new FinishedModuleReplay.FinishedRefused("boxed-word case entry pops a saved frame value at " + ctx);
      }
    }
    List<Integer> entryEdges = ownedResumeReferences(methods.get(positions.get(0)));
    List<Integer> firstResumeEdges = ownedResumeReferences(methods.get(positions.get(1)));
    List<Integer> terminalEdges = ownedResumeReferences(methods.get(positions.get(2)));
    if (!entryEdges.equals(List.of(labels.get(0)))
        || !firstResumeEdges.equals(List.of(labels.get(1)))
        || !terminalEdges.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word case edges are not the closed entry-to-terminal chain at " + ctx
              + ": entry=" + entryEdges + " first=" + firstResumeEdges
              + " terminal=" + terminalEdges);
    }
    for (int n = 0; n < methods.size(); n++) {
      if (!positions.contains(n)
          && ownedResumeReferences(methods.get(n)).stream().anyMatch(labels::contains)) {
        throw new FinishedModuleReplay.FinishedRefused("boxed-word case resume has a foreign frame owner at " + ctx);
      }
    }
  }

  private static void checkWordCaseResumeGeometry(
      FinishedModuleReplay.MethodInfo info, String ctx) {
    if (info.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT
        || info.formalArity() != 1 || info.incomingW() != 0 || info.incomingR() != 1
        || (info.savedW() != 0 && info.savedW() != 1) || info.savedR() != 0
        || info.captureWordsFullWidth()) {
      throw new FinishedModuleReplay.FinishedRefused("boxed-word case resume geometry disagrees at " + ctx);
    }
  }

  private static void checkWordCaseResumeWindows(
      FinishedModuleReplay.FinishedMethod method, String ctx) {
    List<FinishedModuleReplay.Op> code = method.code();
    var infoPop = new FinishedModuleReplay.InvokeOp(
        "invokevirtual", "ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;");
    var wordPop = new FinishedModuleReplay.InvokeOp(
        "invokevirtual", "ghcjvm.rts.Fiber", "popW", "()J");
    var rBank = new FinishedModuleReplay.FieldOp(
        "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;");
    var wBank = new FinishedModuleReplay.FieldOp("getfield", "ghcjvm.rts.Fiber", "w", "[J");
    List<Integer> infoPops = new ArrayList<>();
    List<Integer> wordPops = new ArrayList<>();
    List<Integer> stableReserves = new ArrayList<>();
    List<Integer> ordinaryReserves = new ArrayList<>();
    List<Integer> w1Reads = new ArrayList<>();
    boolean outgoingFrame = false;
    for (int i = 0; i < code.size(); i++) {
      FinishedModuleReplay.Op op = code.get(i);
      if (op.equals(infoPop)) infoPops.add(i);
      if (op.equals(wordPop)) wordPops.add(i);
      if (op instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.Fiber") && call.descriptor().equals("(II)Z")) {
        if (call.name().equals("reserveCurrentSegment")) stableReserves.add(i);
        if (call.name().equals("reserve")) ordinaryReserves.add(i);
      }
      if (op instanceof FinishedModuleReplay.InvokeOp call
          && ((call.owner().equals("ghcjvm.rts.Fiber")
                  && (call.name().equals("pushInfo") || call.name().equals("pushW")
                      || call.name().equals("pushR")))
              || call.owner().equals("ghcjvm.rts.ApplyFrame"))) {
        outgoingFrame = true;
      }
      if (i + 6 < code.size()
          && code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(rBank)
          && code.get(i + 2).equals(new FinishedModuleReplay.LdcIntOp(0))
          && code.get(i + 3).equals(new FinishedModuleReplay.ArrayOp("aaload"))
          && code.get(i + 4).equals(new FinishedModuleReplay.CheckCastOp("ghcjvm.rts.Con$W1"))
          && code.get(i + 5).equals(new FinishedModuleReplay.FieldOp(
              "getfield", "ghcjvm.rts.Con$W1", "w0", "J"))
          && code.get(i + 6) instanceof FinishedModuleReplay.StoreOp store
          && store.op().equals("lstore") && store.slot() >= 2
          // A long occupies two local slots, mirroring the saved-word
          // restore bound below: slot 0, slot 1, or a slot at or past
          // the frame end never counts as the W1 read.
          && store.slot() + 1 < method.maxLocals()) {
        w1Reads.add(i);
      }
    }
    if (infoPops.size() != 1 || infoPops.get(0) < 1
        || !code.get(infoPops.get(0) - 1).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || infoPops.get(0) + 1 >= code.size()
        || !(code.get(infoPops.get(0) + 1) instanceof FinishedModuleReplay.PopOp)) {
      throw new FinishedModuleReplay.FinishedRefused("boxed-word case resume does not pop its own Info first at " + ctx);
    }
    if (w1Reads.size() != 1) {
      throw new FinishedModuleReplay.FinishedRefused("boxed-word case resume lacks the exact incoming W1 read at " + ctx);
    }
    var info = method.infos().get(0);
    if (!ordinaryReserves.isEmpty() || stableReserves.size() > 1
        || (outgoingFrame && stableReserves.size() != 1)
        || (!stableReserves.isEmpty() && stableReserves.get(0) >= infoPops.get(0) - 1)) {
      throw new FinishedModuleReplay.FinishedRefused("boxed-word case resume does not use a pre-pop stable reserve at " + ctx);
    }
    if (!stableReserves.isEmpty()) {
      checkStableReserveFailureWindow(code, stableReserves.get(0), ctx);
    }
    if (info.savedW() == 0) {
      if (!wordPops.isEmpty()) {
        throw new FinishedModuleReplay.FinishedRefused("boxed-word case savedW=0 resume pops a word at " + ctx);
      }
      if (w1Reads.get(0) <= infoPops.get(0) + 1) {
        throw new FinishedModuleReplay.FinishedRefused("boxed-word case reads W1 before restoring its continuation at " + ctx);
      }
    } else {
      if (wordPops.size() != 1 || wordPops.get(0) != infoPops.get(0) + 3) {
        throw new FinishedModuleReplay.FinishedRefused("boxed-word case saved word is not popped after its Info at " + ctx);
      }
      int pop = wordPops.get(0);
      if (pop + 6 >= code.size()
          || !code.get(pop - 1).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          || !(code.get(pop + 1) instanceof FinishedModuleReplay.StoreOp local)
          || !local.op().equals("lstore") || local.slot() < 2 || local.slot() >= method.maxLocals() - 1
          || !code.get(pop + 2).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          || !code.get(pop + 3).equals(wBank)
          || !code.get(pop + 4).equals(new FinishedModuleReplay.LdcIntOp(0))
          || !(code.get(pop + 5) instanceof FinishedModuleReplay.LoadOp load)
          || !load.op().equals("lload") || load.slot() != local.slot()
          || !code.get(pop + 6).equals(new FinishedModuleReplay.ArrayOp("lastore"))) {
        throw new FinishedModuleReplay.FinishedRefused("boxed-word saved payload is not immediately restored to Fiber.w[0] at " + ctx);
      }
      if (w1Reads.get(0) <= pop + 6) {
        throw new FinishedModuleReplay.FinishedRefused("boxed-word case reads W1 before restoring its saved word at " + ctx);
      }
    }
  }

  private static void checkStableReserveFailureWindow(
      List<FinishedModuleReplay.Op> code, int reserve, String ctx) {
    if (reserve < 3 || reserve + 5 >= code.size()
        || !code.get(reserve - 3).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !(code.get(reserve - 2) instanceof FinishedModuleReplay.LdcIntOp)
        || !(code.get(reserve - 1) instanceof FinishedModuleReplay.LdcIntOp)
        || !(code.get(reserve + 1) instanceof FinishedModuleReplay.IfNeOp branch)
        || !code.get(reserve + 2).equals(new FinishedModuleReplay.LoadOp("aload", 1))
        || !code.get(reserve + 3).equals(new FinishedModuleReplay.InvokeOp(
            "invokevirtual", "ghcjvm.rts.Fiber", "reserveFailed", "()I"))
        || !(code.get(reserve + 4) instanceof FinishedModuleReplay.IReturnOp)
        || !(code.get(reserve + 5) instanceof FinishedModuleReplay.LabelOp label)
        || !branch.target().equals(label.name())) {
      throw new FinishedModuleReplay.FinishedRefused(
          "boxed-word case stable reserve failure branch is not untouched at " + ctx);
    }
  }

  static List<Integer> ownedResumeReferences(FinishedModuleReplay.FinishedMethod method) {
    List<Integer> references = new ArrayList<>();
    List<FinishedModuleReplay.Op> code = method.code();
    for (int i = 0; i + 5 < code.size(); i++) {
      if (code.get(i).equals(new FinishedModuleReplay.LoadOp("aload", 1))
          && code.get(i + 1).equals(new FinishedModuleReplay.LoadOp("aload", 0))
            && code.get(i + 2) instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals("getfield") && field.owner().equals(method.owner())
          && field.name().equals("infos") && field.descriptor().equals("[Lghcjvm/rts/Info;")
          && code.get(i + 3) instanceof FinishedModuleReplay.LdcIntOp label
          && code.get(i + 4).equals(new FinishedModuleReplay.ArrayOp("aaload"))
          && code.get(i + 5) instanceof FinishedModuleReplay.InvokeOp call
          && call.op().equals("invokevirtual") && call.owner().equals("ghcjvm.rts.Fiber")
          && call.name().equals("pushInfo") && call.descriptor().equals("(Lghcjvm/rts/Info;)V")) {
        references.add(label.value());
      }
    }
    return references;
  }

  /**
   * Note [Multi-save nested case resumes]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A nested strict/join/worker ({@code $wgo}-style) case resume may keep
   * any number of saved references live across an inner case, and an arm
   * that only threads saved state may deliver no fresh value at all, so
   * this lane admits incoming/saved reference counts {@code 0..63} with
   * exact formal/incoming agreement and no word banks or full-width
   * capture. This mirrors the Haskell producer contract (see Note
   * [Nested data dispatch with multi-save resumes] in
   * {@code ModuleRefCaseLower} and the {@code 0..63} resume-lane bounds
   * in {@code ModuleRequest}): the single-save cap was a validation
   * convenience, never a soundness bound. Saved-vs-emitted-code
   * agreement stays owned by the per-method saved-pop gate (see Note
   * [Multi-save nested case resumes] in {@code FinishedModuleReplay}),
   * and duplicate, out-of-order, word-bank, formal-mismatch, or
   * out-of-range resume placements still refuse deterministically at
   * this gate or the group gate above.
   */
  private static void checkRefCaseResumeGeometry(
      FinishedModuleReplay.MethodInfo info, String ctx) {
    if (info.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT
        || info.incomingW() != 0 || info.incomingR() < 0 || info.incomingR() > 63
        || info.formalArity() != info.incomingR() || info.savedW() != 0
        || info.savedR() < 0 || info.savedR() > 63
        || info.captureWordsFullWidth()) {
      throw new FinishedModuleReplay.FinishedRefused("REF case resume geometry disagrees at " + ctx);
    }
  }

  /**
   * Genuine entry/resume pair agreement for two methods sharing one
   * placed binding, mirroring the Haskell
   * {@code ModuleScaffold.checkContinuationPair} shape the
   * {@code lowerContinue} guard emits: the pair dispatches as two
   * DISTINCT methods — distinct module-global labels (info indices,
   * hence distinct {@code b<label>} names, which the join pins before
   * this gate runs), distinct roles (exactly one entry FUNCTION and
   * one resume RETURN_POINT, in either method position), and one info
   * per method (pinned by the join before this gate runs; restated
   * here so the gate reads self-contained). A shared info record, a
   * repeated label, or any role shape but entry-plus-resume (two
   * FUNCTIONs, two resumes, any THUNK involvement) refuses naming the
   * pair term, exactly as the uniqueness gate refused it before. Every
   * duplicated group passes this gate independently. The resume half
   * carries one of the two closed pair formals: the legacy generic
   * profile formal 0, or the frozen pair formal 1 (the closed pair
   * factory operand). Any other formal refuses at admission, before
   * geometry; the record's own formal selects the profile, and each
   * profile's full geometry runs below.
   */
  private static void checkEntryResumePair(
      FinishedModuleReplay.FinishedMethod first,
      FinishedModuleReplay.FinishedMethod second) {
    String ctx = "collection." + first.name() + "+" + second.name();
    if (first.infos().size() != 1 || second.infos().size() != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "entry/resume pair does not declare one info per method at " + ctx);
    }
    FinishedModuleReplay.MethodInfo a = first.infos().get(0);
    FinishedModuleReplay.MethodInfo b = second.infos().get(0);
    if (a.equals(b)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "entry/resume pair shares one info at " + ctx);
    }
    if (a.index() == b.index()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "entry/resume pair repeats one dispatch label at " + ctx);
    }
    boolean entryResume =
        a.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION)
            && b.kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT);
    boolean resumeEntry =
        a.kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT)
            && b.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION);
    if (!entryResume && !resumeEntry) {
      throw new FinishedModuleReplay.FinishedRefused(
          "entry/resume pair roles are not entry FUNCTION plus resume RETURN_POINT at " + ctx);
    }
    FinishedModuleReplay.MethodInfo resumeHalf = entryResume ? b : a;
    if (resumeHalf.formalArity() != 0 && resumeHalf.formalArity() != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "entry/resume pair resume formal arity is not a closed profile formal at " + ctx);
    }
  }

  /**
   * Returns the unique entry info when method {@code n} is a resume
   * in an admitted legacy pair or source REF case group (pair member
   * whose own info is the RETURN_POINT), else null. Boxed-W1 CAF case
   * resumes have a THUNK owner instead and are checked by their own
   * group gate. Each legacy resume resolves against its own
   * pair's entry only — never a neighbouring pair's — so a cross-pair
   * entry reuse refuses at the geometry gate below. A lone
   * RETURN_POINT — pair-less, or the FUNCTION half — carries no entry
   * context, so the agreement below keeps refusing it exactly as
   * before.
   */
  private static FinishedModuleReplay.MethodInfo pairEntryInfo(
      List<FinishedModuleReplay.FinishedMethod> methods, List<List<Integer>> pairs, int n) {
    for (List<Integer> pair : pairs) {
      if (!pair.contains(n)) {
        continue;
      }
      if (!methods.get(n).infos().get(0).kind()
          .equals(FinishedModuleReplay.InfoKind.RETURN_POINT)) {
        return null;
      }
      for (int other : pair) {
        var info = methods.get(other).infos().get(0);
        if (info.kind() == FinishedModuleReplay.InfoKind.FUNCTION) {
          return info;
        }
      }
      return null;
    }
    return null;
  }

  /**
   * Per-method collection agreement, mirroring the Haskell
   * {@code ModuleScaffold.checkSinglePlacedMethod}: a lone single info
   * is no frame resume (a pair-less RETURN_POINT still refuses with
   * the v1.11 seam named, except for the closed boxed-W1 group), a
   * THUNK sits exactly on the static cell join,
   * and every lane count is a carried value, never negative. The
   * resume half of an admitted entry/resume pair or bounded boxed-W1
   * case carries the allocated RETURN_POINT resume with its geometry
   * below.
   * Saved counts and captures replay verbatim from the record; the
   * Haskell join binds them to the seam-pinned bank geometry.
   *
   * @param entryInfo the checked owning entry for this resume, else null
   * @param refCase whether the method belongs to the closed REF case profile
   * @param wordCase whether the method belongs to the closed boxed-W1 CAF case
   * @param mainGroup whether the method belongs to a source-proven Main group
   */
  private static void checkCollectionAgreement(
      FinishedModuleReplay.FinishedMethod method, boolean isCafStatic,
      FinishedModuleReplay.MethodInfo entryInfo, boolean refCase, boolean wordCase,
      boolean doubleCase, boolean wordResultCase, boolean scheduling, boolean mainGroup) {
    String ctx = "collection." + method.name();
    FinishedModuleReplay.MethodInfo info = method.infos().get(0);
    if (info.kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT)) {
      if (entryInfo == null && !wordCase && !doubleCase && !wordResultCase && !scheduling
          && !mainGroup) {
        throw new FinishedModuleReplay.FinishedRefused(
            "info kind is a frame resume at " + ctx
                + ": v1.11 reserve/resume frames join on a later seam");
      }
      if (refCase) {
        checkRefCaseResumeGeometry(info, ctx);
      } else if (wordCase) {
        checkWordCaseResumeGeometry(info, ctx);
      } else if (doubleCase) {
        checkDoubleCaseResumeGeometry(info, ctx);
      } else if (wordResultCase) {
        if (info.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT
            || info.formalArity() != 1 || info.incomingW() != 1 || info.incomingR() != 0
            || info.savedW() != 0 || info.savedR() != 0 || info.captureWordsFullWidth()) {
          throw new FinishedModuleReplay.FinishedRefused(
              "word-result CAF resume geometry disagrees at " + ctx);
        }
      } else if (scheduling) {
        // Scheduling resume geometry is owned by the source-bound spine
        // scope verification that runs per method below; the collection
        // gate only pins placement, entry linkage and non-negativity here.
      } else if (mainGroup) {
        // Main-group resume geometry is source-proven by the envelope
        // main_group_infos gate; the collection gate only pins placement,
        // entry linkage and non-negativity here, never legacy
        // checkResumeGeometry.
      } else {
        checkResumeGeometry(info, entryInfo, ctx);
      }
    }
    boolean isThunk = info.kind().equals(FinishedModuleReplay.InfoKind.THUNK);
    if (isThunk != isCafStatic) {
      throw new FinishedModuleReplay.FinishedRefused(
          "thunk placement disagrees with the static cell join at " + ctx);
    }
    if (info.index() < 0
        || info.formalArity() < 0
        || info.incomingW() < 0
        || info.incomingR() < 0
        || info.savedW() < 0
        || info.savedR() < 0) {
      throw new FinishedModuleReplay.FinishedRefused(
          "info counts disagree at " + ctx);
    }
  }

  /**
   * Resume geometry for the resume half of an admitted entry/resume
   * pair, mirroring the record-carried pins of the Haskell
   * {@code ModuleScaffold.checkResumeInfo}: the kind is already the
   * RETURN_POINT role, the symbolic resume name is non-empty (pinned
   * for every info by the carrier decoder before this gate runs),
   * formal arity is one of the two closed pair formals: the legacy
   * generic profile formal 0, or the frozen pair formal 1 (the closed
   * pair factory receives the recorded formal for the single incoming
   * result word). A lone RETURN_POINT still refuses at the collection
   * agreement above, so no pair-less record ever reaches this gate.
   * The formal-1 profile additionally pins the exact frozen
   * descriptor pair ({@code checkFrozenPairGeometry} below); the
   * shared tail pins one incoming result word, no incoming refs, no
   * saved refs, and the matched entry capture for both profiles. The
   * saved-word COUNT rides the entry's own pushes on the Haskell side
   * and does not travel in this record, so only its non-negativity is
   * pinned (shared tail above); the exact count stays owned by the
   * Haskell byte-equality backstop.
   */
  private static void checkResumeGeometry(
      FinishedModuleReplay.MethodInfo info,
      FinishedModuleReplay.MethodInfo entryInfo,
      String ctx) {
    if (info.formalArity() != 0 && info.formalArity() != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "resume info arity disagrees at " + ctx);
    }
    if (info.formalArity() == 1) {
      checkFrozenPairGeometry(entryInfo, info, ctx);
    }
    if (info.incomingW() != 1 || info.incomingR() != 0) {
      throw new FinishedModuleReplay.FinishedRefused(
          "resume info incoming counts disagree at " + ctx);
    }
    if (info.savedR() != 0) {
      throw new FinishedModuleReplay.FinishedRefused(
          "resume info saved counts disagree at " + ctx);
    }
    if (info.captureWordsFullWidth() != entryInfo.captureWordsFullWidth()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "resume info capture disagrees at " + ctx);
    }
  }

  /**
   * Frozen pair geometry, mirroring the exact frozen descriptors in
   * {@code native-hs/plan-int-nontail-frame/IntNonTailCallFrame.hs}:
   * entry {@code InfoDescriptor "FUNCTION" 2 2 0 0 0} and resume
   * {@code InfoDescriptor "RETURN_POINT" 1 1 0 1 0}, field order
   * kind/formal/incomingW/incomingR/savedW/savedR, with the capture
   * retaining the matched entry agreement (checked by the shared tail
   * above). The legacy generic profile (formal 0) keeps its existing
   * flexibility and never reaches this gate.
   */
  private static void checkFrozenPairGeometry(
      FinishedModuleReplay.MethodInfo entryInfo,
      FinishedModuleReplay.MethodInfo info,
      String ctx) {
    if (!entryInfo.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION)
        || entryInfo.formalArity() != 2
        || entryInfo.incomingW() != 2
        || entryInfo.incomingR() != 0) {
      throw new FinishedModuleReplay.FinishedRefused(
          "frozen pair entry incoming geometry disagrees at " + ctx);
    }
    if (entryInfo.savedW() != 0 || entryInfo.savedR() != 0) {
      throw new FinishedModuleReplay.FinishedRefused(
          "frozen pair entry saved geometry disagrees at " + ctx);
    }
    if (info.savedW() != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "frozen pair resume saved geometry disagrees at " + ctx);
    }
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
   * The canonical CAF key of one binding: the recorded binding module
   * plus the canonical render of the present binding fields, exactly the
   * bytes the Linker resolves the resident under ({@code cafKey(module,
   * key) = module + "." + key} with {@code key} the {@code Json.render}
   * of the full identity map; {@code Codegen} line 791 and Linker line
   * 1491). The present fields are {@code entity}, {@code unit}, {@code
   * module}, {@code name}, {@code ns} always, plus {@code ord} as an int
   * and {@code parent} as a string only when set; keys sort by Unicode
   * code point and strings escape exactly as {@code rts/Json.java} lines
   * 87-142 render them.
   */
  static String canonicalKey(FinishedModuleReplay.Binding binding) {
    return canonicalKey(binding.module(), binding);
  }

  private static String registrationKey(ModuleSpec spec, FinishedModuleReplay.Binding binding) {
    return canonicalKey(spec.ownerModule() == null ? binding.module() : spec.ownerModule(), binding);
  }

  /** Explicit manifest owner plus unchanged full defining identity. */
  static String canonicalKey(String ownerModule, FinishedModuleReplay.Binding binding) {
    List<String[]> fields = new ArrayList<>();
    fields.add(new String[] {"entity", quote(binding.entity())});
    fields.add(new String[] {"unit", quote(binding.unit())});
    fields.add(new String[] {"module", quote(binding.module())});
    fields.add(new String[] {"name", quote(binding.name())});
    fields.add(new String[] {"ns", quote(binding.ns())});
    if (binding.ord() != null) {
      fields.add(new String[] {"ord", Integer.toString(binding.ord())});
    }
    if (binding.parent() != null) {
      fields.add(new String[] {"parent", quote(binding.parent())});
    }
    fields.sort((a, b) -> compareCodePoints(a[0], b[0]));
    StringBuilder sb = new StringBuilder();
    sb.append(ownerModule).append('.').append('{');
    for (int i = 0; i < fields.size(); i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(quote(fields.get(i)[0])).append(':').append(fields.get(i)[1]);
    }
    return sb.append('}').toString();
  }

  /** Quotes one string exactly as {@code rts/Json.java} renders it. */
  private static String quote(String s) {
    StringBuilder sb = new StringBuilder();
    sb.append('"');
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      if (c == '"') {
        sb.append("\\\"");
      } else if (c == '\\') {
        sb.append("\\\\");
      } else if (c < 0x20) {
        sb.append("\\u00")
            .append(Character.forDigit(c >> 4, 16))
            .append(Character.forDigit(c & 0xF, 16));
      } else {
        sb.append(c);
      }
    }
    return sb.append('"').toString();
  }

  /** Orders strings by Unicode code point, mirroring {@code Json.compareCodePoints}. */
  private static int compareCodePoints(String a, String b) {
    int i = 0;
    int j = 0;
    while (i < a.length() && j < b.length()) {
      int ca = a.codePointAt(i);
      int cb = b.codePointAt(j);
      if (ca != cb) {
        return Integer.compare(ca, cb);
      }
      i += Character.charCount(ca);
      j += Character.charCount(cb);
    }
    return Integer.compare(a.length() - i, b.length() - j);
  }

  /**
   * The zero-or-one own-CAF join. A collection with no static-bound
   * method is valid only when no method declares a THUNK: a missing
   * CAF cell must refuse. For one owner the registry key is the canonical
   * CAF key, the statics slot is
   * the identity position, and the info slot is the method's recorded
   * info index. The static-bound method must declare a THUNK info: the
   * Linker only cells THUNK infos, so anything else refuses here naming
   * the declared-THUNK requirement instead of emitting a bad resident.
   */
  private static Optional<CafSlot> joinCaf(
      ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods) {
    List<FinishedModuleReplay.FinishedMethod> owners = new ArrayList<>();
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      if (spec.statics().contains(m.binding())) {
        owners.add(m);
      }
    }
    if (owners.isEmpty()) {
      for (FinishedModuleReplay.FinishedMethod method : methods) {
        for (FinishedModuleReplay.MethodInfo info : method.infos()) {
          if (info.kind().equals(FinishedModuleReplay.InfoKind.THUNK)) {
            throw new FinishedModuleReplay.FinishedRefused(
                "module THUNK method is missing its static CAF cell");
          }
        }
      }
      return Optional.empty();
    }
    if (owners.size() != 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module CAF join is not exactly one static-bound method, got " + owners.size());
    }
    FinishedModuleReplay.FinishedMethod cafMethod = owners.get(0);
    if (cafMethod.infos().isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module CAF method declares no info, want the declared THUNK at "
              + cafMethod.owner() + "." + cafMethod.name());
    }
    FinishedModuleReplay.MethodInfo info = cafMethod.infos().get(0);
    if (!info.kind().equals(FinishedModuleReplay.InfoKind.THUNK)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "module CAF method does not declare a THUNK info (declared-THUNK"
              + " requirement), got " + info.kind() + " at "
              + cafMethod.owner() + "." + cafMethod.name());
    }
    return Optional.of(new CafSlot(
        registrationKey(spec, cafMethod.binding()),
        spec.statics().indexOf(cafMethod.binding()),
        info.index()));
  }

  /**
   * Joins every collection-owned CAF independently. Each static-bound
   * THUNK is one CAF owner; only the checked boxed-W1 group may share
   * that binding with static-bound RETURN_POINT methods. Every THUNK
   * method still needs its own distinct static identity. The method and
   * info cardinalities were already checked by {@link #joinCollection}.
   */
  private static List<CafSlot> joinCafs(
      ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods,
      List<List<Integer>> wordCases, List<List<Integer>> doubleCases,
      List<List<Integer>> wordResultCases, Set<Integer> privatePositions) {
    // Note [Shared binding index]: the old loop ran `statics.contains`
    // (O(statics)) plus up to three nested group scans per method, and
    // `statics.indexOf` per CAF. The set and index map below are built
    // once; membership and slot lookups are O(1) with identical
    // results (the statics table is already proven distinct above, so
    // the first-occurrence `indexOf` agrees with the map exactly).
    Set<FinishedModuleReplay.Binding> staticSet = new LinkedHashSet<>(spec.statics());
    Map<FinishedModuleReplay.Binding, Integer> staticIndex = new LinkedHashMap<>();
    for (int s = 0; s < spec.statics().size(); s++) {
      staticIndex.putIfAbsent(spec.statics().get(s), s);
    }
    Set<Integer> caseResumePositions = new LinkedHashSet<>();
    caseResumePositions.addAll(flattenToSet(wordCases));
    caseResumePositions.addAll(flattenToSet(doubleCases));
    caseResumePositions.addAll(flattenToSet(wordResultCases));
    List<CafSlot> cafs = new ArrayList<>();
    Set<FinishedModuleReplay.Binding> owners = new LinkedHashSet<>();
    for (int position = 0; position < methods.size(); position++) {
      if (privatePositions.contains(position)) continue;
      FinishedModuleReplay.FinishedMethod method = methods.get(position);
      boolean isStatic = staticSet.contains(method.binding());
      FinishedModuleReplay.MethodInfo info = method.infos().get(0);
      boolean isThunk = info.kind().equals(FinishedModuleReplay.InfoKind.THUNK);
      if (isThunk && !isStatic) {
        throw new FinishedModuleReplay.FinishedRefused(
            "module THUNK method is missing its static CAF cell (static cell owner required)");
      }
      if (!isStatic) {
        continue;
      }
      boolean caseResume = caseResumePositions.contains(position)
          && info.kind() == FinishedModuleReplay.InfoKind.RETURN_POINT;
      if (!isThunk && caseResume) {
        continue;
      }
      if (!owners.add(method.binding())) {
        throw new FinishedModuleReplay.FinishedRefused(
            "collection CAF binding is duplicated: " + method.binding().name());
      }
      if (!isThunk) {
        throw new FinishedModuleReplay.FinishedRefused(
            "module CAF static-bound method does not declare a THUNK info (declared-THUNK"
                + " requirement), got " + info.kind() + " at "
                + method.owner() + "." + method.name());
      }
      cafs.add(new CafSlot(
          registrationKey(spec, method.binding()),
          staticIndex.get(method.binding()),
          info.index()));
    }
    return List.copyOf(cafs);
  }

  /**
   * Operand-bounds gate, running in {@code build}/{@code buildCollection}
   * before any replay emission: every module-table read window ({@code
   * getfield} on the owned {@code infos}/{@code imports}/{@code statics}/{@code cons}
   * array followed by {@code ldc} and {@code aaload}, exactly the shape
   * {@code FinishedModuleReplay.checkTableWindows} admits) must address a
   * declared slot. The {@code infos} array is module-wide at runtime (one
   * entry per placed method label; Pap operands load other methods'
   * infos, resolved by {@code checkPapOperand} against the module
   * context), so its allocated index space is the highest placed info
   * index plus one — the exact size the constructor emits — and the read
   * must name a placed label within it (a gapped placement such as
   * labels {0,2,5} allocates six slots: a read of {@code infos[5]} is
   * in-bounds, while the unplaced holes and any index past the allocation
   * refuse); {@code imports} and {@code statics} are bounded by their
   * spec tables. Negative indices are barred by the carrier decoder, and
   * the explicit lower-bound check below restates that bar so the gate
   * reads self-contained. Oversize or unplaced indices refuse with {@code
   * FinishedRefused}.
   */
  static void checkOperandBounds(
      ModuleSpec spec, List<FinishedModuleReplay.FinishedMethod> methods) {
    Set<Integer> placed = new LinkedHashSet<>();
    int infoSlots = 0;
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      for (FinishedModuleReplay.MethodInfo info : m.infos()) {
        placed.add(info.index());
        int want = info.index() + 1;
        if (want > infoSlots) {
          infoSlots = want;
        }
      }
    }
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      List<FinishedModuleReplay.Op> code = m.code();
      for (int i = 0; i + 2 < code.size(); i++) {
        if (!(code.get(i) instanceof FinishedModuleReplay.FieldOp field)
            || !field.op().equals("getfield")
            || !field.owner().equals(m.owner())) {
          continue;
        }
        boolean infosTable = field.name().equals("infos")
            && field.descriptor().equals("[Lghcjvm/rts/Info;");
        int bound;
        if (infosTable) {
          bound = infoSlots;
        } else if (field.name().equals("imports")
            && field.descriptor().equals("[Lghcjvm/rts/Info;")) {
          bound = spec.imports().size();
        } else if (field.name().equals("statics")
            && field.descriptor().equals("[Ljava/lang/Object;")) {
          bound = spec.statics().size();
        } else if (field.name().equals("cons")
            && field.descriptor().equals("[Lghcjvm/rts/Info;")) {
          bound = spec.constructorBindings().size();
        } else {
          continue;
        }
        if (!(code.get(i + 1) instanceof FinishedModuleReplay.LdcIntOp ldc)
            || !(code.get(i + 2) instanceof FinishedModuleReplay.ArrayOp array)
            || !array.op().equals("aaload")) {
          continue;
        }
        if (ldc.value() < 0 || ldc.value() >= bound) {
          throw new FinishedModuleReplay.FinishedRefused(
              "table index out of bounds at method(" + m.owner() + "." + m.name() + "): "
                  + field.name() + "[" + ldc.value() + "] with " + bound + " slots");
        }
        if (infosTable && !placed.contains(ldc.value())) {
          throw new FinishedModuleReplay.FinishedRefused(
              "table index is not a placed info index at method("
                  + m.owner() + "." + m.name() + "): infos[" + ldc.value()
                  + "] with placed indices " + placed);
        }
      }
    }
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
    if (!parts.bodyLiterals().isEmpty()) {
      clb.withField("bodyLiterals", CD_OBJECT_ARR,
          ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
    }
    // One private method per finished method (Codegen line 726): the
    // descriptor travels verbatim from the recorded method, and the body
    // replays through FinishedModuleReplay with the joined methods as
    // their own module context.
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      MethodTypeDesc mt = MethodTypeDesc.ofDescriptor(m.descriptor());
      clb.withMethodBody(m.name(), mt, ClassFile.ACC_PRIVATE,
          cb -> FinishedModuleReplay.replayWithSpineScopes(
              cb, m, methods, parts.privateInfos(), parts.lexicalInfos(), parts.bodyLiterals(),
              parts.constructorLayouts(), parts.algebraicInfos(), parts.localFunctionInfos(),
              parts.spineScopes(), parts.capturedThunkInfos()));
    }
    emitConstructor(clb, parts);
    emitRun(clb, parts);
    emitInfoLookup(clb, parts);
  }

  /**
   * Maps each public entry info index to its source-owned public
   * runtime name. The runtime linker resolves closure slots by
   * comparing that name against the canonical {@code module.name[#ord]}
   * rendering of the slot binding, while dispatch, imports, tables
   * and the CAF registry stay label-keyed; a physical JVM method keeps
   * its {@code bN} name either way. A method is a public entry exactly
   * when its position carries no validated private context (private,
   * lexical, algebraic and local-function positions stay on their
   * recorded names) and its info is not a return point (continuations
   * stay addressable by label). Not every method sharing a top binding
   * is public: resumes keep their recorded names under this rule.
   */
  private static Map<Integer, String> publicInfoNames(
      List<FinishedModuleReplay.FinishedMethod> methods, Set<Integer> nonPublic) {
    Map<Integer, String> names = new LinkedHashMap<>();
    for (int n = 0; n < methods.size(); n++) {
      if (nonPublic.contains(n)) {
        continue;
      }
      var info = methods.get(n).infos().get(0);
      if (info.kind() == FinishedModuleReplay.InfoKind.RETURN_POINT) {
        continue;
      }
      var binding = methods.get(n).binding();
      names.put(info.index(),
          binding.module() + "." + binding.name()
              + (binding.ord() != null ? "#" + binding.ord() : ""));
    }
    return Map.copyOf(names);
  }

  /**
   * Emits the public {@code (Info[],Object[],Info[])V} constructor. This
   * mirrors {@code Codegen.constructorSingle} (lines 760-801) step for
   * step: superclass call, imports/statics/cons stores, the
   * {@code infos} array fill, and any joined CAF registration through
   * {@code CafRegistry.RUNTIME.putIfAbsent}. Absence is proven at the
   * join; an unresolvable CAF slot still refuses before emission.
   */
  private static void emitConstructor(ClassBuilder clb, Parts parts) {
    ClassDesc thisClass = parts.thisClass();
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
      if (!parts.bodyLiterals().isEmpty()) {
        BodyLiteralPoolEmitter.emit(cb, thisClass, parts.bodyLiterals());
      }
      cb.aload(0); // Line 774.
      // One array slot per declared info index: the exact-Hello join
      // pins indices 0..4 so this equals the method count there, while
      // a generic collection sizes to its highest placed index.
      int infoSlots = 0;
      for (FinishedModuleReplay.FinishedMethod m : parts.methods()) {
        int want = m.infos().get(0).index() + 1;
        if (want > infoSlots) {
          infoSlots = want;
        }
      }
      cb.ldc(infoSlots); // Line 775.
      cb.anewarray(CD_INFO); // Line 776.
      for (FinishedModuleReplay.FinishedMethod m : parts.methods()) {
        cb.dup(); // Line 778.
        emitMethodInfo(cb, thisClass, m, parts.publicInfoNames()); // Line 779.
      }
      cb.putfield(thisClass, "infos", CD_INFO_ARR); // Line 781.
      // CAF statics (Codegen line 782): one registration per joined slot.
      // Each registration preserves the exact operand order from lines 788-798.
      for (CafSlot caf : parts.cafs()) {
        cb.aload(2); // Line 788: the statics parameter.
        cb.ldc(caf.staticsIndex()); // Line 789.
        cb.getstatic(CD_CAF_REGISTRY, "RUNTIME", CD_CAF_REGISTRY); // Line 790.
        cb.ldc(caf.key()); // Line 791: module plus the canonical full-identity key.
        cb.aload(0); // Line 792.
        cb.getfield(thisClass, "infos", CD_INFO_ARR); // Line 793.
        cb.ldc(caf.infoIndex()); // Line 794.
        cb.aaload(); // Line 795.
        cb.invokestatic(CD_THUNK, "cafThunk", MT_THUNK_CAF); // Line 796.
        cb.invokevirtual(CD_CAF_REGISTRY, "putIfAbsent", MT_CAF_PUT); // Line 797.
        cb.aastore(); // Line 798.
      }
      cb.return_(); // Line 800.
    });
  }

  /**
   * Emits one {@code infos} array entry. The operand order mirrors
   * {@code Codegen.emitBlockInfo} (lines 862-887) and
   * {@code emitThunkBlockInfo} (lines 895-907); every operand travels
   * from the recorded {@code MethodInfo}. The resume half of an
   * admitted pair takes the explicit-formal factory with its recorded
   * closed-profile formal (0 legacy generic, 1 frozen pair) for the
   * single incoming result word, matching the frozen Codegen block
   * shape for the frozen profile.
   */
  private static void emitMethodInfo(
      CodeBuilder cb, ClassDesc thisClass, FinishedModuleReplay.FinishedMethod method,
      Map<Integer, String> publicInfoNames) {
    FinishedModuleReplay.MethodInfo info = method.infos().get(0);
    int label = info.index();
    // The runtime Info carries the source-owned public identity for a
    // public entry so closure slots resolve by canonical name; every
    // other position keeps its recorded label name. The physical JVM
    // method name is untouched by this choice.
    String runtimeName = publicInfoNames.getOrDefault(label, info.name());
    if (info.kind().equals(FinishedModuleReplay.InfoKind.THUNK)) {
      // Lines 896-906. The factory carries no formal slot; a nonzero
      // formal refuses at the join instead of being silently dropped.
      cb.ldc(label); // Line 896: array slot.
      cb.aload(0); // Line 897.
      cb.ldc(label); // Line 898.
      cb.ldc(runtimeName); // Line 899.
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
    cb.ldc(runtimeName); // Line 871.
    cb.ldc(info.incomingW()); // Line 872.
    cb.ldc(info.incomingR()); // Line 873.
    if (info.kind().equals(FinishedModuleReplay.InfoKind.FUNCTION)
        || info.kind().equals(FinishedModuleReplay.InfoKind.RETURN_POINT)) {
      // Explicit formal arity (Codegen lines 874-880 for FUNCTION; the
      // resume half carries its recorded closed-profile formal here
      // (0 legacy generic, 1 frozen pair) for the single incoming
      // result word).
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
   * from the recorded methods. The switch spans the lowest to the
   * highest placed index: the exact-Hello join pins 0..4 so this equals
   * the method count there, while a generic collection with a placement
   * gap faults the unplaced label through the bad-label tail.
   */
  private static void emitRun(ClassBuilder clb, Parts parts) {
    ClassDesc thisClass = parts.thisClass();
    clb.withMethodBody("run", MT_RUN, ClassFile.ACC_PUBLIC, cb -> {
      Label bad = cb.newLabel();
      List<java.lang.classfile.instruction.SwitchCase> cases = new ArrayList<>();
      List<Label> targets = new ArrayList<>();
      int low = Integer.MAX_VALUE;
      int high = Integer.MIN_VALUE;
      for (FinishedModuleReplay.FinishedMethod replayed : parts.methods()) {
        Label arm = cb.newLabel();
        targets.add(arm);
        int index = replayed.infos().get(0).index();
        if (index < low) {
          low = index;
        }
        if (index > high) {
          high = index;
        }
        cases.add(java.lang.classfile.instruction.SwitchCase.of(index, arm));
      }
      cb.iload(1); // Line 984.
      cb.tableswitch(low, high, bad, cases); // Line 989.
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
