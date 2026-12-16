// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Wave 33D cold lazy-link check: sound demand-driven module
 * instantiation for {@code linkRootFast}.
 *
 * <p>Legs: (1) a validating {@code linkRoot} over Main/Dep plus an
 * out-of-closure packaged auxiliary (an {@code underflowException} CAF
 * root, no flag) links and records a fast plan with no foreign exports;
 * (1b) an unplanned-home static USE (an orphan singleton whose declaring
 * module is never planned) builds on both the validating and the fast
 * link;
 * (2) the fast relink verifies every row upfront (the deferred
 * auxiliary's bytes included) yet defines only the entry closure —
 * {@code Main, Dep} — leaving the auxiliary planned-but-undefined with
 * zero new flags read; (3) tampering the deferred auxiliary's class
 * bytes refuses before any {@code defineClass}; (4) a {@link
 * LinkerCondyBootstrap} miss for the deferred module's singleton
 * demand-materializes it and resolves; (5) a {@link CafBootstrap} cell
 * miss does the same through the slow path; (5b) an {@link
 * ImportBootstrap} {@code $direct} miss for a deferred module
 * demand-materializes its wave on first touch (the Cold Gate-2
 * TopHandler-into-deferred-wave fault) and a real packaged
 * {@code program.jar} engages {@code linkRootFast} with the auxiliary
 * deferred; (6) after the demand wave
 * the fast link matches the validating link (defined, verified,
 * constructors, statics, SCC order, slot shape, static snapshot) and a
 * second wave is a no-op; (7) misses for unknown cells/symbols/exports
 * in the settled universe still refuse loudly.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave33DColdLazyLinkCheck}. Exits nonzero on any failure.
 */
public final class Wave33DColdLazyLinkCheck {
  private Wave33DColdLazyLinkCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static Path scratch;

  /** Auxiliary module carrying the packaged exception CAF root. */
  private static final String AUX_MODULE = "GHC.Internal.Exception.Type";
  private static final String AUX_KLASS = "hs/main/GHC/Internal/Exception/Type";
  private static final String AUX_CAF = "underflowException";

  /**
   * Orphan singleton module: declared (its manifest is packaged) but never
   * imported, so no plan ever contains it. Mirrors real cold-fork orphan
   * singletons (e.g. {@code GHC.Internal.Foreign.C.Types $fEqCInt}) whose
   * static is built from another module's static USE while the declaring
   * module stays unplanned (recorded as home {@code -1}).
   */
  private static final String ORPHAN_MODULE = "Orphan";
  private static final String ORPHAN_DICT = "$orphDict";
  private static final String ORPHAN_CON = "OrphCon";

  public static void main(String[] args) throws Exception {
    scratch = Files.createTempDirectory("wave33d-cold-lazylink-");
    String savedFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      lazyLinkDefersAux();
      unplannedHomeBuilds();
      tamperedDeferredRefuses();
      condyMissDemandMaterializes();
      cafMissDemandMaterializes();
      importMissDemandMaterializes();
      packagedJarFastLinkEngages();
      settledUniverseRefuses();
    } finally {
      if (savedFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", savedFfi);
      }
      Linker.bootParentForTests = null;
      CafRegistry.RUNTIME.resetForTest();
      LinkerCondyBootstrap.resetForTest();
      ImportBootstrap.resetForTests();
      CafBootstrap.resetForTest();
      deleteTree(scratch);
    }
    System.out.println(
        "Wave33DColdLazyLinkCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  // ---- fixture builders (mirrors Wave35CColdWiredImageCheck) ----

  private static Map<String, Object> bindingId(String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v",
        "unit", "main");
  }

  private static Map<String, Object> fnBinding(String module, String name, int label) {
    return Map.of("id", bindingId(module, name), "refs", List.of(), "kind", "function",
        "label", label, "arity", 1, "arg_reps", List.of(), "result_reps", List.of("lifted"));
  }

  private static Map<String, Object> cafBinding(String module, String name, int label) {
    return Map.of("id", bindingId(module, name), "refs", List.of(), "kind", "caf",
        "label", label);
  }

  private static byte[] manifest(String module, String klass, List<Map<String, Object>> bindings,
      List<Map<String, Object>> imports) {
    return manifestFull(module, klass, bindings, imports, List.of(), List.of(), List.of());
  }

  private static byte[] manifestFull(String module, String klass,
      List<Map<String, Object>> bindings, List<Map<String, Object>> imports,
      List<Map<String, Object>> statics, List<Map<String, Object>> constructors,
      List<Map<String, Object>> staticDefs) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"),
        Map.entry("module", module), Map.entry("class", klass),
        Map.entry("bindings", bindings), Map.entry("imports", imports),
        Map.entry("statics", statics), Map.entry("constructors", constructors),
        Map.entry("static_defs", staticDefs)))
        .getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> staticSlot(Map<String, Object> id, String kind) {
    return Map.of("id", id, "kind", kind);
  }

  /** Packaged root identity matching the packager's fixed root identity. */
  private static Map<String, Object> packagedRootId() {
    return Map.of("entity", "binding", "module", ":Main", "name", "main",
        "ns", "v", "unit", "main");
  }

  /** Minimal linkable module class: no clinit, no foreign refs, DONE run. */
  private static byte[] moduleClass(String internal) {
    ClassDesc self = ClassDesc.ofInternalName(internal);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(internal.replace('/', '.'));
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"),
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
                    ConstantDescs.CD_int, ConstantDescs.CD_int));
            cb.areturn();
          });
    });
  }

  /**
   * Linkable module class with per-label descriptors. Labels absent from
   * {@code kinds} answer a default arity-1 {@code FUNCTION}. When {@code
   * ownCafKey} is non-null, the constructor writes the canonical own-CAF
   * resident into {@code statics[ownCafSlot]}, exactly like the compiler
   * emits.
   */
  private static byte[] moduleClassEx(String internal, Map<Integer, Integer> kinds,
      Map<Integer, String> names, String ownCafKey, int ownCafSlot) {
    ClassDesc self = ClassDesc.ofInternalName(internal);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc thunk = ClassDesc.of("ghcjvm.rts.Thunk");
    ClassDesc registry = ClassDesc.of("ghcjvm.rts.CafRegistry");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, info.arrayType(),
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc thunkInfo =
        MethodTypeDesc.of(info, code, ConstantDescs.CD_int, ConstantDescs.CD_String);
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      if (ownCafKey != null) {
        clb.withField("statics", ConstantDescs.CD_Object.arrayType(),
            ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      }
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        if (ownCafKey != null) {
          cb.aload(0);
          cb.aload(2);
          cb.putfield(self, "statics", ConstantDescs.CD_Object.arrayType());
          cb.aload(2);
          cb.ldc(ownCafSlot);
          cb.getstatic(registry, "RUNTIME", registry);
          cb.ldc(ownCafKey);
          cb.new_(thunk);
          cb.dup();
          cb.aload(0);
          cb.ldc(0);
          cb.ldc("caf");
          cb.invokestatic(info, "thunk", thunkInfo);
          cb.invokespecial(thunk, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void, info));
          cb.invokevirtual(registry, "putIfAbsent",
              MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_String,
                  ConstantDescs.CD_Object));
          cb.aastore();
        }
        cb.return_();
      });
      clb.withMethodBody("run",
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(info, ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            List<Integer> labels = new ArrayList<>(kinds.keySet());
            labels.sort(null);
            List<java.lang.classfile.Label> nexts = new ArrayList<>();
            for (int i = 0; i < labels.size(); i++) {
              nexts.add(cb.newLabel());
            }
            java.lang.classfile.Label dflt = cb.newLabel();
            for (int i = 0; i < labels.size(); i++) {
              cb.iload(1);
              cb.ldc(labels.get(i));
              cb.if_icmpne(nexts.get(i));
              if (kinds.get(labels.get(i)) == Abi.THUNK) {
                cb.aload(0);
                cb.iload(1);
                cb.ldc(names.getOrDefault(labels.get(i), "caf"));
                cb.invokestatic(info, "thunk", thunkInfo);
              } else {
                cb.aload(0);
                cb.iload(1);
                cb.ldc(Abi.FUNCTION);
                cb.ldc(names.getOrDefault(labels.get(i), internal.replace('/', '.')));
                cb.iconst_0();
                cb.iconst_0();
                cb.iconst_1();
                cb.iconst_0();
                cb.iconst_0();
                cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                    MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"),
                        ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int, ConstantDescs.CD_int,
                        ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int,
                        ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int));
              }
              cb.areturn();
              cb.labelBinding(nexts.get(i));
            }
            cb.labelBinding(dflt);
            cb.aload(0);
            cb.iload(1);
            cb.ldc(Abi.FUNCTION);
            cb.ldc(internal.replace('/', '.'));
            cb.iconst_0();
            cb.iconst_0();
            cb.iconst_1();
            cb.iconst_0();
            cb.iconst_0();
            cb.invokestatic(ClassDesc.of("ghcjvm.rts.Info"), "blockWithFormal",
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ClassDesc.of("ghcjvm.rts.Code"),
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_String,
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int,
                    ConstantDescs.CD_int, ConstantDescs.CD_int));
            cb.areturn();
          });
    });
  }

  // ---- program assembly ----

  private static Map<String, Object> auxId() {
    return bindingId(AUX_MODULE, AUX_CAF);
  }

  private static Map<String, Object> orphanId() {
    return bindingId(ORPHAN_MODULE, ORPHAN_DICT);
  }

  private static Map<String, Object> orphanConId() {
    return Map.of("entity", "constructor", "module", ORPHAN_MODULE, "name", ORPHAN_CON,
        "ns", "d", "unit", "main");
  }

  /**
   * Two-module program (Main imports Dep) plus one packaged auxiliary
   * module carrying the {@code underflowException} CAF root. The entry
   * closure is {@code {Main, Dep}}; the auxiliary is planned (packaged
   * exception root) but unreachable from the entry.
   */
  private static Map<String, byte[]> programFiles() {
    Map<String, byte[]> files = new HashMap<>();
    files.put("hs/main/Dep.class", moduleClass("hs/main/Dep"));
    files.put("hs/main/Dep.link.json",
        manifest("Dep", "hs/main/Dep", List.of(fnBinding("Dep", "dep", 0)), List.of()));
    Map<String, Object> depRef = Map.of("id", bindingId("Dep", "dep"), "arity", 1,
        "arg_reps", List.of(), "result_reps", List.of("lifted"));
    // The orphan is referenced from the entry so the reachability walk
    // marks it reachable (exactly like real orphan singletons referenced
    // from live dictionaries); its declaring module stays unplanned.
    Map<String, Object> rootFn =
        Map.of("id", bindingId(":Main", "main"),
            "refs", List.of(bindingId("Dep", "dep"), orphanId()),
            "kind", "function", "label", 0, "arity", 1, "arg_reps", List.of(),
            "result_reps", List.of("lifted"));
    files.put("hs/main/Main.class", moduleClass("hs/main/Main"));
    files.put("hs/main/Main.link.json",
        manifestFull("Main", "hs/main/Main", List.of(rootFn), List.of(depRef),
            List.of(staticSlot(orphanId(), "static")), List.of(), List.of()));
    // Orphan singleton: packaged but never imported. Main's static USE
    // (above) is the only edge to it; no plan ever contains Orphan.
    files.put("hs/main/Orphan.class", moduleClass("hs/main/Orphan"));
    files.put("hs/main/Orphan.link.json",
        manifestFull(ORPHAN_MODULE, "hs/main/Orphan",
            List.of(Map.of("id", orphanId(), "refs", List.of(orphanConId()), "kind", "static")),
            List.of(), List.of(),
            List.of(Map.of("id", orphanConId(), "tag", 1, "field_reps", List.of())),
            List.of(Map.of("id", orphanId(), "con", orphanConId(), "args", List.of()))));
    String auxKey = AUX_MODULE + "." + Json.render(auxId());
    files.put(AUX_KLASS + ".class",
        moduleClassEx(AUX_KLASS, Map.of(0, Abi.THUNK),
            Map.of(0, AUX_MODULE + "." + AUX_CAF), auxKey, 0));
    files.put(AUX_KLASS + ".link.json",
        manifestFull(AUX_MODULE, AUX_KLASS, List.of(cafBinding(AUX_MODULE, AUX_CAF, 0)),
            List.of(), List.of(staticSlot(auxId(), "caf")), List.of(), List.of()));
    return files;
  }

  /** Validating link over eager bytes (registry isolated). */
  private static Info[] validatingLink(Map<String, byte[]> files, Linker[] out) throws Exception {
    Linker linker = new Linker(files);
    CafRegistry.RUNTIME.resetForTest();
    ImportBootstrap.resetForTests();
    LinkerCondyBootstrap.resetForTest();
    try {
      Info[] roots = linker.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
      out[0] = linker;
      return roots;
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
  }

  /** Fast relink of a wired image (registry and condy tables isolated). */
  private static Info[] fastLink(Map<String, byte[]> wiredFiles, Linker[] out) throws Exception {
    Linker linker = new Linker(wiredFiles);
    CafRegistry.RUNTIME.resetForTest();
    ImportBootstrap.resetForTests();
    LinkerCondyBootstrap.resetForTest();
    try {
      Info[] roots = linker.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
      out[0] = linker;
      return roots;
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
  }

  /** Structural projection of a link's static snapshot (identity-free). */
  private static List<String> snapshotProjection(Linker linker) {
    List<String> out = new ArrayList<>();
    for (Object o : linker.staticsSnapshot()) {
      if (o instanceof Con c) {
        out.add("Con:" + c.info.name + "#" + c.tag());
      } else if (o instanceof Addr) {
        out.add("Addr");
      } else if (o instanceof Pap) {
        out.add("Pap");
      } else {
        out.add(o == null ? "null" : o.getClass().getSimpleName());
      }
    }
    out.sort(null);
    return out;
  }

  /** White-box read of one linked module's statics slot array. */
  private static Object[] fastSlotArray(Linker linker, String module) throws Exception {
    java.lang.reflect.Field plansF = Linker.class.getDeclaredField("plans");
    plansF.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Object> plans = (Map<String, Object>) plansF.get(linker);
    Object plan = plans.get(module);
      if (plan == null) {
        for (Map.Entry<String, Object> e : plans.entrySet()) {
          if (e.getKey().startsWith(module + "\u0000")) { plan = e.getValue(); break; }
        }
      }
    if (plan == null) {
      throw new AssertionError("no plan for " + module);
    }
    java.lang.reflect.Method staticsM = plan.getClass().getDeclaredMethod("statics");
    staticsM.setAccessible(true);
    return (Object[]) staticsM.invoke(plan);
  }

  private static void deleteTree(Path root) {
    if (root == null) {
      return;
    }
    try (var walk = Files.walk(root)) {
      List<Path> paths = walk.sorted(Comparator.reverseOrder()).toList();
      for (Path p : paths) {
        try {
          Files.deleteIfExists(p);
        } catch (Exception ignored) {
          // Best effort.
        }
      }
    } catch (Exception ignored) {
      // Best effort.
    }
  }

  // ---- legs ----

  /**
   * The fast link verifies every row upfront yet defines only the entry
   * closure; an explicit wave settles the rest and matches the
   * validating link exactly.
   */
  private static void lazyLinkDefersAux() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    Info[] legacyRoots = validatingLink(files, legacyBox);
    Linker legacy = legacyBox[0];
    check("aux.validating-links",
        legacyRoots[0] != null && legacyRoots[0].kind == Abi.FUNCTION
            && legacyRoots[0].formalArity == 1,
        "roots=" + Arrays.toString(legacyRoots));
    byte[] image = legacy.emitWiredImage();
    WiredImage.Image parsed = WiredImage.parse(image);
    check("aux.plan-recorded", parsed.hasFastPlan() && !parsed.hasForeignExports(),
        "plan=" + parsed.hasFastPlan() + " foreign=" + parsed.hasForeignExports());
    check("aux.plan-covers",
        parsed.modules().size() == 3
            && parsed.modules().containsAll(List.of("Main", "Dep", AUX_MODULE)),
        "modules=" + parsed.modules());
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker[] fastBox = new Linker[1];
    Info[] fastRoots = fastLink(wiredFiles, fastBox);
    Linker fast = fastBox[0];
    check("fast.engaged", fast.fastPathEngagedForTest(), "fell back to validating link");
    check("fast.entry",
        fastRoots[0] != null && fastRoots[0].kind == Abi.FUNCTION
            && fastRoots[0].formalArity == 1,
        "roots=" + Arrays.toString(fastRoots));
    // Wave 33E-P2: only the entry SCC is eager now; extra-SCC imports
    // (here Main -> Dep) resolve through exact lazy proxies instead of
    // pulling the whole import closure eager.
    check("fast.defers-aux", fast.definedShards().equals(java.util.Set.of("Main")),
        "defined=" + fast.definedShards());
    check("fast.deferred-is-aux",
        fast.deferredShards().equals(java.util.Set.of("Dep", AUX_MODULE)),
        "deferred=" + fast.deferredShards());
    check("fast.proxy-installed", fast.debugLazyProxyCount() == 1,
        "proxies=" + fast.debugLazyProxyCount());
    check("fast.no-flag", !Linker.isLazyShards() && fast.deferredShards().size() == 2,
        "lazyShards=" + Linker.isLazyShards());
    // Wave 33E-P2: the installed proxy carries the exact recorded
    // shape (kind, descriptor, lanes) of the real Dep entry.
    Info proxy = fast.debugImportInfo("Main", 0);
    WiredImage.Row mainRow = WiredImage.parse(image).row("Main");
    WiredImage.ImportShape recorded =
        mainRow == null || mainRow.importShapes == null ? null : mainRow.importShapes.get(0);
    check("fast.proxy-shape-exact",
        proxy != null && proxy.kind == Abi.FUNCTION && recorded != null
            && proxy.formalArity == 1 && proxy.formalArity == recorded.formalArity
            && proxy.wordArgs == recorded.wordArgs && proxy.refArgs == recorded.refArgs
            && proxy.wordSlots == recorded.wordSlots && proxy.refSlots == recorded.refSlots
            && recorded.name.equals(proxy.name),
        "proxy=" + (proxy == null ? "null"
            : proxy.kind + "/" + proxy.formalArity + "/" + proxy.name));
    // Wave 33E-P2: entering the proxy end-to-end materializes exactly
    // the Dep wave (the stub body answers DONE), patches the import
    // slot, and leaves no proxy behind.
    Fiber entryFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    int entered = proxy == null ? -1 : proxy.code.run(proxy.label, entryFiber);
    check("fast.proxy-entry-materializes",
        entered == Abi.DONE && fast.definedShards().contains("Dep")
            && fast.debugLazyProxyCount() == 0
            && fast.debugImportInfo("Main", 0) != proxy
            && fast.debugImportInfo("Main", 0).kind == Abi.FUNCTION,
        "status=" + entered + " defined=" + fast.definedShards()
            + " proxies=" + fast.debugLazyProxyCount());
    check("fast.verifies-upfront",
        fast.verifiedShardCount() == 3
            && fast.verifiedShards().containsAll(List.of("Main", "Dep", AUX_MODULE)),
        "verified=" + fast.verifiedShards());
    check("fast.constructors",
        fast.debugConstructors().equals(legacy.debugConstructors()), "constructors differ");
    check("fast.scc", fast.debugSccOrder().equals(legacy.debugSccOrder()),
        "got=" + fast.debugSccOrder());
    // Wave 33E-P2: the proxy entry above already waved Dep, so an
    // explicit wave is an idempotent no-op; the full settle still
    // defines whatever is left.
    int waved = fast.materializeWave("Dep");
    check("fast.wave-defines-one", waved == 0, "waved=" + waved);
    check("fast.wave-leaves-aux",
        fast.deferredShards().equals(java.util.Set.of(AUX_MODULE))
            && fast.debugLazyProxyCount() == 0,
        "deferred=" + fast.deferredShards()
            + " proxies=" + fast.debugLazyProxyCount());
    int done = fast.materializeAuxiliary();
    check("fast.settle-defines-aux", done == 1, "done=" + done);
    check("fast.wave-settles",
        fast.deferredShards().isEmpty() && fast.materializeAuxiliary() == 0,
        "deferred=" + fast.deferredShards());
    check("fast.settled-defined", fast.definedShards().equals(legacy.definedShards()),
        "got=" + fast.definedShards() + " expect=" + legacy.definedShards());
    check("fast.snapshot",
        snapshotProjection(fast).equals(snapshotProjection(legacy)), "snapshots differ");
    Object[] expectMain = fastSlotArray(legacy, "Main");
    Object[] gotMain = fastSlotArray(fast, "Main");
    boolean slotsSame = gotMain.length == expectMain.length;
    if (slotsSame) {
      for (int i = 0; i < gotMain.length; i++) {
        Object g = gotMain[i];
        Object e = expectMain[i];
        slotsSame &= (g == null) == (e == null)
            && (g == null || g.getClass() == e.getClass());
      }
    }
    check("fast.slots-shape", slotsSame, "slot classes differ");
  }

  /**
   * An unplanned-home static USE builds on both links. The orphan's
   * declaring module is never planned (home {@code -1}), yet its static
   * is reachable from Main's static USE: the eager validating link builds
   * it from the group table, and the fast fill builds the home-less group
   * unconditionally — never leaving a null import/static slot behind.
   */
  private static void unplannedHomeBuilds() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    validatingLink(files, legacyBox);
    Linker legacy = legacyBox[0];
    Object[] expectMain = fastSlotArray(legacy, "Main");
    check("home.legacy-builds",
        expectMain.length == 1 && expectMain[0] instanceof Con,
        "main=" + Arrays.toString(expectMain));
    byte[] image = legacy.emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker[] fastBox = new Linker[1];
    fastLink(wiredFiles, fastBox);
    Linker fast = fastBox[0];
    Object[] gotMain = fastSlotArray(fast, "Main");
    check("home.fast-builds",
        gotMain.length == expectMain.length && gotMain[0] != null
            && gotMain[0].getClass() == expectMain[0].getClass(),
        "main=" + Arrays.toString(gotMain));
  }

  /** A tampered deferred row refuses before any class is defined. */
  private static void tamperedDeferredRefuses() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    validatingLink(files, legacyBox);
    byte[] image = legacyBox[0].emitWiredImage();
    Map<String, byte[]> tampered = new HashMap<>(files);
    byte[] auxClass = tampered.get(AUX_KLASS + ".class").clone();
    auxClass[auxClass.length - 1] = (byte) (auxClass[auxClass.length - 1] ^ 0xFF);
    tampered.put(AUX_KLASS + ".class", auxClass);
    tampered.put(WiredImage.ENTRY, image);
    Linker linker = new Linker(tampered);
    try {
      CafRegistry.RUNTIME.resetForTest();
      try {
        linker.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
      check("fast.tamper-aux-refuses", false, "linked a tampered deferred row");
    } catch (Loader.Rejected e) {
      check("fast.tamper-aux-refuses", true, e.getMessage());
    }
    check("fast.tamper-before-define", linker.definedShards().isEmpty(),
        "defined=" + linker.definedShards());
  }

  /** A condy miss for a deferred module demand-materializes it. */
  private static void condyMissDemandMaterializes() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    validatingLink(files, legacyBox);
    byte[] image = legacyBox[0].emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    LinkerCondyBootstrap.resetForTest();
    Linker[] fastBox = new Linker[1];
    fastLink(wiredFiles, fastBox);
    Linker fast = fastBox[0];
    String singleton = AUX_KLASS + "#$code";
    check("fast.condy-miss-before",
        LinkerCondyBootstrap.publishedValueForTest(singleton) == null, "already published");
    Object resolved = LinkerCondyBootstrap.bootstrap(
        MethodHandles.lookup(), "singleton", Object.class, "main", AUX_MODULE, singleton);
    check("fast.condy-demand-resolves", resolved instanceof Code,
        "resolved=" + (resolved == null ? "null" : resolved.getClass().getName()));
    check("fast.condy-demand-defined", fast.definedShards().contains(AUX_MODULE),
        "defined=" + fast.definedShards());
    // Wave 33E-P2: the condy demand wave scopes to the AUX closure;
    // Dep stays deferred until the explicit settle.
    check("fast.condy-wave-leaves-dep",
        fast.deferredShards().equals(java.util.Set.of("Dep")),
        "deferred=" + fast.deferredShards());
    check("fast.condy-wave-settled",
        fast.materializeAuxiliary() == 1 && fast.deferredShards().isEmpty(),
        "deferred=" + fast.deferredShards());
  }

  /** A CAF-cell miss for a deferred module demand-materializes it. */
  private static void cafMissDemandMaterializes() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    validatingLink(files, legacyBox);
    byte[] image = legacyBox[0].emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    CafBootstrap.resetForTest();
    Linker[] fastBox = new Linker[1];
    fastLink(wiredFiles, fastBox);
    Linker fast = fastBox[0];
    String symbol = Json.render(auxId());
    CafBootstrap.CafSite site = (CafBootstrap.CafSite) CafBootstrap.bootstrap(
        MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "main", AUX_MODULE, symbol);
    Object cell = CafBootstrap.slowGet(site, "main", AUX_MODULE, symbol);
    check("fast.caf-demand-cell", cell != null, "no cell");
    check("fast.caf-demand-defined", fast.definedShards().contains(AUX_MODULE),
        "defined=" + fast.definedShards());
    // Wave 33E-P2: same wave scoping as the condy leg above.
    check("fast.caf-wave-leaves-dep",
        fast.deferredShards().equals(java.util.Set.of("Dep")),
        "deferred=" + fast.deferredShards());
    check("fast.caf-wave-settled",
        fast.materializeAuxiliary() == 1 && fast.deferredShards().isEmpty(),
        "deferred=" + fast.deferredShards());
  }

  /**
   * Wave 33E-P2 fix (Cold Gate-2): a cross-module {@code $direct} miss
   * for a deferred module demand-materializes its wave on first touch.
   * Mirrors the failed run, where eager TopHandler's
   * {@code invokedynamic} into deferred
   * {@code GHC.Internal.Conc.Signal.setHandler1} refused with
   * {@code ImportBootstrap ... is not registered}: here Main's caller
   * links while {@code Dep} is deferred, and the first call through the
   * fallback site waves {@code Dep} in and runs it.
   */
  private static void importMissDemandMaterializes() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    validatingLink(files, legacyBox);
    byte[] image = legacyBox[0].emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker[] fastBox = new Linker[1];
    fastLink(wiredFiles, fastBox);
    Linker fast = fastBox[0];
    check("fast.import-miss-before",
        ImportBootstrap.lookup("main", "Dep", "dep") == null, "already registered");
    // Dep is deferred, so the link-time bootstrap stays mutable (its
    // fallback retries the registry on every call until Dep registers).
    CallSite site = ImportBootstrap.bootstrap(MethodHandles.lookup(), "dep",
        MethodType.methodType(int.class, Fiber.class), "main", "Dep", "dep", 1);
    check("fast.import-miss-mutable", site instanceof java.lang.invoke.MutableCallSite,
        "site=" + site.getClass().getSimpleName());
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    int st = invokeDirect(site, f);
    check("fast.import-demand-runs", st == Abi.DONE, "status=" + st);
    check("fast.import-demand-registered",
        ImportBootstrap.lookup("main", "Dep", "dep") != null, "still missing");
    check("fast.import-demand-defined", fast.definedShards().contains("Dep"),
        "defined=" + fast.definedShards());
    // Wave-scoped like the condy/CAF legs: only Dep's wave lands; the
    // auxiliary stays deferred until the explicit settle.
    check("fast.import-wave-leaves-aux",
        fast.deferredShards().equals(java.util.Set.of(AUX_MODULE)),
        "deferred=" + fast.deferredShards());
    check("fast.import-wave-settled",
        fast.materializeAuxiliary() == 1 && fast.deferredShards().isEmpty(),
        "deferred=" + fast.deferredShards());
  }

  /** Invoke a linked scalar {@code $direct} site, unwrapping checked throwables. */
  private static int invokeDirect(CallSite site, Fiber f) throws Exception {
    try {
      return (int) site.getTarget().invoke(f);
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      throw new Exception(t);
    }
  }

  /** Write an in-memory program image to a real packaged jar file. */
  private static Path writeJar(Map<String, byte[]> files) throws Exception {
    Path jar = scratch.resolve("wave33d-" + System.nanoTime() + ".jar");
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        out.putNextEntry(new JarEntry(e.getKey()));
        out.write(e.getValue());
        out.closeEntry();
      }
    }
    return jar;
  }

  /**
   * A real packaged {@code program.jar} (wired-image.bin plus
   * {@code hs/**} entries, read through {@link Main.LazyJar}) engages
   * {@code linkRootFast}, leaves the auxiliary deferred, and waves the
   * deferred module in on the first {@code $direct} touch.
   */
  private static void packagedJarFastLinkEngages() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    validatingLink(files, legacyBox);
    byte[] image = legacyBox[0].emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Path jar = writeJar(wiredFiles);
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      Linker linker = new Linker(lazy);
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
      Info[] roots;
      try {
        roots = linker.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
      check("jar.engaged", linker.fastPathEngagedForTest(), "fell back to validating link");
      check("jar.entry",
          roots[0] != null && roots[0].kind == Abi.FUNCTION && roots[0].formalArity == 1,
          "roots=" + Arrays.toString(roots));
      check("jar.defers-aux",
          linker.deferredShards().equals(java.util.Set.of("Dep", AUX_MODULE)),
          "deferred=" + linker.deferredShards());
      check("jar.verified-upfront",
          linker.verifiedShardCount() == 3
              && linker.verifiedShards().containsAll(List.of("Main", "Dep", AUX_MODULE)),
          "verified=" + linker.verifiedShards());
      CallSite site = ImportBootstrap.bootstrap(MethodHandles.lookup(), "dep",
          MethodType.methodType(int.class, Fiber.class), "main", "Dep", "dep", 1);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      int st = invokeDirect(site, f);
      check("jar.import-demand-runs", st == Abi.DONE, "status=" + st);
      check("jar.import-demand-defined", linker.definedShards().contains("Dep"),
          "defined=" + linker.definedShards());
      check("jar.import-wave-leaves-aux",
          linker.deferredShards().equals(java.util.Set.of(AUX_MODULE)),
          "deferred=" + linker.deferredShards());
    }
  }

  /** Misses in the settled universe still refuse loudly. */
  private static void settledUniverseRefuses() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    validatingLink(files, legacyBox);
    byte[] image = legacyBox[0].emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker[] fastBox = new Linker[1];
    fastLink(wiredFiles, fastBox);
    Linker fast = fastBox[0];
    int done = fast.materializeAuxiliary();
    check("settled.settle-defines-two", done == 2, "done=" + done);
    CafBootstrap.CafSite site = (CafBootstrap.CafSite) CafBootstrap.bootstrap(
        MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "main", "Nope", "nope");
    try {
      CafBootstrap.slowGet(site, "main", "Nope", "nope");
      check("settled.unknown-caf-refuses", false, "resolved an unknown cell");
    } catch (IllegalStateException e) {
      check("settled.unknown-caf-refuses", true, e.getMessage());
    }
    try {
      LinkerCondyBootstrap.bootstrap(
          MethodHandles.lookup(), "s", Object.class, "main", "Nope", "nope");
      check("settled.unknown-condy-refuses", false, "resolved an unknown symbol");
    } catch (BootstrapMethodError e) {
      check("settled.unknown-condy-refuses", true, String.valueOf(e.getMessage()));
    }
    // The demand hook disarms once settled: an unknown export still
    // refuses fail-closed instead of materializing anything.
    CallSite unknown = ImportBootstrap.bootstrap(MethodHandles.lookup(), "nope",
        MethodType.methodType(int.class, Fiber.class), "main", "Nope", "nope", 0);
    try {
      Object resolved = invokeDirect(unknown, new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false));
      check("settled.unknown-import-refuses", false, "resolved to " + resolved);
    } catch (IllegalStateException e) {
      check("settled.unknown-import-refuses", true, e.getMessage());
    }
  }
}
