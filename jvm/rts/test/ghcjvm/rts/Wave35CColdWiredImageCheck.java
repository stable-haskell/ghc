// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Wave 35C cold-e2e plateau breaker: build-time pre-linked
 * {@code wired-image.bin}, lazy on-demand jar reading, pre-verified
 * boot-module resolution, and the content-addressed native-asset cache
 * counters.
 *
 * <p>Legs: (1) lazy linking inflates nothing at construction and only
 * the reachable set at link time (declaring manifest first, imports on
 * demand: 2 manifests + 2 classes on the 2-module + 8-decoy shape) and
 * links the same entry as the eager path; unreachable duplicate
 * manifests are skipped until reached, and a reached duplicate still
 * refuses; (2) a wired image emitted from a legacy link round-trips
 * (parse + relink, eager and lazy) with identical entry identity, and
 * the {@code WiredImage} pre-link emitter tool emits a covering image
 * from a packaged-shaped jar; (3) a single tampered class byte vs the
 * wired digest refuses with {@link Loader.Rejected} before any {@code
 * defineClass} (no new
 * defined shards); (4) structurally corrupt wired images (bad magic,
 * version, truncation, trailing bytes) refuse with {@link Linker.Refused};
 * (5) a module missing from the image refuses instead of silently
 * downgrading; (6) absent image keeps the legacy path byte-identical; (7)
 * the pre-verified boot path resolves a shared-loader module with zero
 * program-byte inflation and refuses receipt skew; (8) lazy refusals
 * (duplicate scan, filtered/absent fetch) match the eager reader; (9)
 * native-asset cache hits, tamper recovery, permission pins, and the new
 * bind counters.
 *
 * <p>Wave 35D v2 legs: (10) fast-plan round-trip parity on functions,
 * CAFs, constructors, imports, and statics (eager and lazy fast-plan
 * relinks reproduce the validating link exactly, with five inflations);
 * (11) trusted shared-boot modules verify with zero {@code .link.json}
 * inflation; (12) tampered user manifests/classes refuse before
 * {@code defineClass}, and a skewed digest table degrades to
 * fetch-and-verify; (13) a mismatched call shape falls back to the
 * validating legacy path and refuses.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave35CColdWiredImageCheck}. Exits nonzero on any failure.
 * All fixtures are owned temp dirs; {@code CafRegistry.RUNTIME}, the boot
 * parent seam, the native cache root, and the signal-lib property are
 * restored on every path.
 */
public final class Wave35CColdWiredImageCheck {
  private Wave35CColdWiredImageCheck() {}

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
  private static int jarSeq;

  public static void main(String[] args) throws Exception {
    scratch = Files.createTempDirectory("wave35c-cold-check-");
    String savedPosi = System.getProperty("ghcjvm.posi.lib");
    String savedCacheRoot = System.getProperty(NativeAssets.CACHE_ROOT_PROPERTY);
    Path cacheScope =
        Files.createTempDirectory(
            Path.of(System.getProperty("java.io.tmpdir", "")), "wave35c-cache-scope-");
    System.setProperty(NativeAssets.CACHE_ROOT_PROPERTY, cacheScope.toAbsolutePath().toString());
    try {
      lazyInflatesOnlyReachable();
      lazyUnreachedManifestsSkipped();
      wiredRoundTrip();
      emitPrelinkTool();
      wiredTamperRefuses();
      wiredCorruptRefuses();
      wiredMissingRowRefuses();
      wiredAbsentLegacy();
      ffiDiscoveryBounded();
      bootParentPath();
      fastPlanParity();
      fastSharedBootZeroJson();
      fastTamperRefuses();
      fastShapeFallsBack();
      lazyRefusals();
      nativeCacheLegs();
    } finally {
      Linker.bootParentForTests = null;
      CafRegistry.RUNTIME.resetForTest();
      if (savedPosi == null) {
        System.clearProperty("ghcjvm.posi.lib");
      } else {
        System.setProperty("ghcjvm.posi.lib", savedPosi);
      }
      if (savedCacheRoot == null) {
        System.clearProperty(NativeAssets.CACHE_ROOT_PROPERTY);
      } else {
        System.setProperty(NativeAssets.CACHE_ROOT_PROPERTY, savedCacheRoot);
      }
      deleteTree(cacheScope);
      deleteTree(scratch);
    }
    System.out.println(
        "Wave35CColdWiredImageCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  // ---- fixture builders ----

  private static Map<String, Object> bindingId(String module, String name) {
    return Map.of(
        "entity", "binding", "module", module, "name", name, "ns", "v", "unit", "main");
  }

  private static Map<String, Object> fnBinding(String module, String name, int label) {
    return Map.of("id", bindingId(module, name), "refs", List.of(), "kind", "function",
        "label", label, "arity", 1, "arg_reps", List.of(), "result_reps", List.of("lifted"));
  }

  private static byte[] manifest(String module, String klass, List<Map<String, Object>> bindings,
      List<Map<String, Object>> imports) {
    return manifestFull(module, klass, bindings, imports, List.of(), List.of(), List.of());
  }

  private static byte[] manifestFull(String module, String klass, List<Map<String, Object>> bindings,
      List<Map<String, Object>> imports, List<Map<String, Object>> statics,
      List<Map<String, Object>> constructors, List<Map<String, Object>> staticDefs) {
    return Json.render(Map.ofEntries(Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"),
        Map.entry("module", module), Map.entry("class", klass),
        Map.entry("bindings", bindings), Map.entry("imports", imports),
        Map.entry("statics", statics), Map.entry("constructors", constructors),
        Map.entry("static_defs", staticDefs)))
        .getBytes(StandardCharsets.UTF_8);
  }

  private static Map<String, Object> conId(String module, String name) {
    return Map.of("entity", "constructor", "module", module, "name", name, "ns", "d",
        "unit", "main");
  }

  private static Map<String, Object> staticBinding(String module, String name, int label) {
    return Map.of("id", bindingId(module, name), "refs", List.of(), "kind", "static",
        "label", label);
  }

  private static Map<String, Object> cafBinding(String module, String name, int label) {
    return Map.of("id", bindingId(module, name), "refs", List.of(), "kind", "caf",
        "label", label);
  }

  private static Map<String, Object> addrBinding(String module, String name, int label,
      String hex) {
    return Map.of("id", bindingId(module, name), "refs", List.of(), "kind", "addr",
        "label", label, "bytes", hex);
  }

  private static Map<String, Object> constructor(String module, String name, int tag,
      List<String> reps) {
    return Map.of("id", conId(module, name), "tag", tag, "field_reps", reps);
  }

  private static Map<String, Object> staticDef(Map<String, Object> id, Map<String, Object> con,
      List<Map<String, Object>> args) {
    return Map.of("id", id, "con", con, "args", args);
  }

  private static Map<String, Object> staticSlot(Map<String, Object> id, String kind) {
    return Map.of("id", id, "kind", kind);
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
   * Linkable module class with per-label descriptors. {@code kinds} maps
   * label to {@link Abi} kind ({@code FUNCTION} answered with arity 1 and
   * {@code names} entry, {@code THUNK} answered with its name); labels
   * absent from the map answer a default arity-1 {@code FUNCTION}. When
   * {@code ownCafKey} is non-null, the constructor writes the canonical
   * own-CAF resident ({@code CafRegistry.RUNTIME.putIfAbsent}) into
   * {@code statics[ownCafSlot]}, exactly like the compiler emits.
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

  /**
   * Two-module program (Main imports Dep.main) plus {@code decoys}
   * unreachable modules with valid manifests. Decoy class bytes are
   * unreachable filler the lazy path must never inflate or verify.
   */
  private static Map<String, byte[]> programFiles(int decoys, byte[] decoyBytes) {
    Map<String, byte[]> files = new HashMap<>();
    files.put("hs/main/Dep.class", moduleClass("hs/main/Dep"));
    files.put("hs/main/Dep.link.json",
        manifest("Dep", "hs/main/Dep", List.of(fnBinding("Dep", "dep", 0)), List.of()));
    Map<String, Object> depRef = Map.of("id", bindingId("Dep", "dep"), "arity", 1,
        "arg_reps", List.of(), "result_reps", List.of("lifted"));
    Map<String, Object> mainFn =
        Map.of("id", bindingId("Main", "main"), "refs", List.of(bindingId("Dep", "dep")),
            "kind", "function", "label", 0, "arity", 1, "arg_reps", List.of(), "result_reps",
            List.of("lifted"));
    files.put("hs/main/Main.class", moduleClass("hs/main/Main"));
    files.put("hs/main/Main.link.json",
        manifest("Main", "hs/main/Main", List.of(mainFn), List.of(depRef)));
    for (int i = 0; i < decoys; i++) {
      String mod = "Decoy" + i;
      files.put("hs/main/" + mod + ".class", decoyBytes);
      files.put("hs/main/" + mod + ".link.json",
          manifest(mod, "hs/main/" + mod, List.of(fnBinding(mod, "f", 0)), List.of()));
    }
    return files;
  }

  /**
   * Wave 35D fast-plan fixture: {@code Main} imports {@code Dep.dep} and
   * fills CAF, address, constructor, and static slots across the link,
   * exercising every static-argument flavor (word, nullary, address,
   * function, CAF, static, label, null address) plus a cross-module static
   * chain ({@code depStat3} builds on {@code depStat}).
   */
  private static Map<String, byte[]> fastFiles() {
    Map<String, Object> depDepId = bindingId("Dep", "dep");
    List<Map<String, Object>> depBindings = List.of(
        fnBinding("Dep", "dep", 0),
        cafBinding("Dep", "depCaf", 1),
        addrBinding("Dep", "depAddr", 2, "6869"),
        staticBinding("Dep", "depStat", 3),
        staticBinding("Dep", "depWord", 4),
        staticBinding("Dep", "depMix", 5),
        staticBinding("Dep", "depStat2", 6),
        staticBinding("Dep", "depStat3", 7),
        staticBinding("Dep", "depLbl", 8),
        staticBinding("Dep", "depNull", 9),
        staticBinding("Dep", "depWrap", 10));
    List<Map<String, Object>> depStatics =
        List.of(staticSlot(bindingId("Dep", "depCaf"), "caf"));
    List<Map<String, Object>> depCons = List.of(
        constructor("Dep", "MkDep", 1, List.of("lifted")),
        constructor("Dep", "MkUnit", 2, List.of()),
        constructor("Dep", "MkWord", 3, List.of("int")),
        constructor("Dep", "MkMix", 4, List.of("double", "word")),
        constructor("Dep", "MkCafRef", 5, List.of("lifted")),
        constructor("Dep", "MkWrap", 6, List.of("lifted")),
        constructor("Dep", "MkLbl", 7, List.of("lifted")),
        constructor("Dep", "MkAddr", 8, List.of("addr")));
    List<Map<String, Object>> depDefs = List.of(
        staticDef(bindingId("Dep", "depStat"), conId("Dep", "MkDep"),
            List.of(Map.of("kind", "function", "static", depDepId))),
        staticDef(bindingId("Dep", "depWord"), conId("Dep", "MkWord"),
            List.of(Map.of("word", "7"))),
        staticDef(bindingId("Dep", "depMix"), conId("Dep", "MkMix"),
            List.of(Map.of("word", "4607182418800017408"), Map.of("word", "42"))),
        staticDef(bindingId("Dep", "depStat2"), conId("Dep", "MkCafRef"),
            List.of(Map.of("kind", "caf", "static", bindingId("Dep", "depCaf")))),
        staticDef(bindingId("Dep", "depStat3"), conId("Dep", "MkWrap"),
            List.of(Map.of("kind", "static", "static", bindingId("Dep", "depStat")))),
        staticDef(bindingId("Dep", "depLbl"), conId("Dep", "MkLbl"),
            List.of(Map.of("label", "libdwPoolRelease"))),
        staticDef(bindingId("Dep", "depNull"), conId("Dep", "MkAddr"),
            List.of(Map.of("null_addr", Boolean.TRUE))),
        staticDef(bindingId("Dep", "depWrap"), conId("Dep", "MkWrap"),
            List.of(Map.of("kind", "constructor", "static", conId("Dep", "MkUnit")))));
    Map<String, byte[]> files = new HashMap<>();
    String depCafKey = "Dep." + Json.render(bindingId("Dep", "depCaf"));
    files.put("hs/main/Dep.class",
        moduleClassEx("hs/main/Dep", Map.of(0, Abi.FUNCTION, 1, Abi.THUNK),
            Map.of(0, "Dep.dep", 1, "Dep.depCaf"), depCafKey, 0));
    files.put("hs/main/Dep.link.json", manifestFull("Dep", "hs/main/Dep", depBindings,
        List.of(), depStatics, depCons, depDefs));
    Map<String, Object> depRef = Map.of("id", depDepId, "arity", 1,
        "arg_reps", List.of(), "result_reps", List.of("lifted"));
    List<Object> mainRefs = new ArrayList<>(List.of(
        depDepId, bindingId("Dep", "depCaf"), bindingId("Dep", "depAddr"),
        bindingId("Dep", "depStat"), bindingId("Dep", "depWord"), bindingId("Dep", "depMix"),
        bindingId("Dep", "depStat2"), bindingId("Dep", "depStat3"), bindingId("Dep", "depLbl"),
        bindingId("Dep", "depNull"), bindingId("Dep", "depWrap"), conId("Dep", "MkUnit")));
    Map<String, Object> rootFn =
        Map.of("id", bindingId(":Main", "main"), "refs", mainRefs,
            "kind", "function", "label", 0, "arity", 1, "arg_reps", List.of(),
            "result_reps", List.of("lifted"));
    List<Map<String, Object>> mainStatics = List.of(
        staticSlot(bindingId("Dep", "depCaf"), "caf"),
        staticSlot(bindingId("Dep", "depAddr"), "addr"),
        staticSlot(conId("Dep", "MkUnit"), "constructor"),
        staticSlot(bindingId("Dep", "depStat"), "binding"),
        staticSlot(bindingId("Dep", "depWord"), "binding"),
        staticSlot(bindingId("Dep", "depMix"), "binding"),
        staticSlot(bindingId("Dep", "depStat2"), "binding"),
        staticSlot(bindingId("Dep", "depStat3"), "binding"),
        staticSlot(bindingId("Dep", "depLbl"), "binding"),
        staticSlot(bindingId("Dep", "depNull"), "binding"),
        staticSlot(bindingId("Dep", "depWrap"), "binding"));
    files.put("hs/main/Main.class",
        moduleClassEx("hs/main/Main", Map.of(0, Abi.FUNCTION), Map.of(0, ":Main.main"),
            null, 0));
    files.put("hs/main/Main.link.json", manifestFull("Main", "hs/main/Main",
        List.of(rootFn), List.of(depRef), mainStatics, List.of(), List.of()));
    return files;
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

  private static void checkSameFastLink(String tag, Linker expect, Linker got,
      Info[] expectRoots, Info[] gotRoots) {
    check(tag + ".entry-kind", gotRoots[0] != null && gotRoots[0].kind == expectRoots[0].kind,
        "got=" + (gotRoots[0] == null ? "null" : gotRoots[0].kind));
    check(tag + ".entry-arity",
        gotRoots[0] != null && gotRoots[0].formalArity == expectRoots[0].formalArity,
        "got=" + (gotRoots[0] == null ? "null" : gotRoots[0].formalArity));
    check(tag + ".entry-name",
        gotRoots[0] != null && gotRoots[0].name.equals(expectRoots[0].name),
        "got=" + (gotRoots[0] == null ? "null" : gotRoots[0].name));
    check(tag + ".defined", got.definedShards().equals(expect.definedShards()),
        "got=" + got.definedShards() + " expect=" + expect.definedShards());
    check(tag + ".verified",
        new java.util.HashSet<>(got.verifiedShards())
            .equals(new java.util.HashSet<>(expect.verifiedShards())),
        "got=" + got.verifiedShards() + " expect=" + expect.verifiedShards());
    check(tag + ".constructors", got.debugConstructors().equals(expect.debugConstructors()),
        "got=" + got.debugConstructors());
    check(tag + ".statics", got.debugStaticPlans().equals(expect.debugStaticPlans()),
        "got=" + got.debugStaticPlans());
    check(tag + ".scc", got.debugSccOrder().equals(expect.debugSccOrder()),
        "got=" + got.debugSccOrder() + " expect=" + expect.debugSccOrder());
    check(tag + ".snapshot", snapshotProjection(got).equals(snapshotProjection(expect)),
        "got=" + snapshotProjection(got) + " expect=" + snapshotProjection(expect));
  }

  private static Path writeJar(Map<String, byte[]> files) throws Exception {
    Path jar = scratch.resolve("fixture-" + (jarSeq++) + ".jar");
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        out.putNextEntry(new JarEntry(e.getKey()));
        out.write(e.getValue());
        out.closeEntry();
      }
    }
    return jar;
  }

  private static Info linkMain(Linker linker) throws Exception {
    CafRegistry.RUNTIME.resetForTest();
    try {
      return linker.link("Main", "main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
  }

  private static void deleteTree(Path root) {
    if (root == null) {
      return;
    }
    try (var walk = Files.walk(root)) {
      List<Path> paths = walk.sorted(java.util.Comparator.reverseOrder()).toList();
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

  private static void lazyInflatesOnlyReachable() throws Exception {
    byte[] filler = new byte[4096];
    Arrays.fill(filler, (byte) 0xA5);
    Map<String, byte[]> files = programFiles(8, filler);
    Path jar = writeJar(files);
    Info eagerInfo;
    Linker eager = new Linker(files);
    eagerInfo = linkMain(eager);
    int eagerDefined = eager.definedShards().size();
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      Linker linker = new Linker(lazy);
      check("lazy.constructor-inflates-nothing", lazy.inflatedEntries() == 0,
          "inflated=" + lazy.inflatedEntries());
      Info lazyInfo = linkMain(linker);
      check("lazy.same-entry",
          lazyInfo.kind == eagerInfo.kind && lazyInfo.formalArity == eagerInfo.formalArity,
          "eager=" + eagerInfo.kind + "/" + eagerInfo.formalArity + " lazy=" + lazyInfo.kind + "/"
              + lazyInfo.formalArity);
      check("lazy.defined-reachable-only",
          linker.definedShards().size() == 2
              && linker.definedShards().contains("Main")
              && linker.definedShards().contains("Dep"),
          "defined=" + linker.definedShards());
      check("lazy.eager-defined-superset",
          eagerDefined == 2, "eager defined=" + eager.definedShards());
      int inflated = lazy.inflatedEntries();
      // Wave 35D: the declaring module's manifest parses first, the
      // reachability walk adds Dep's manifest on demand, then the two
      // class bytes. Decoy manifests are never inflated or parsed.
      check("lazy.inflates-fraction",
          inflated < files.size() && inflated == 4,
          "inflated=" + inflated + " total=" + files.size());
      check("lazy.never-inflates-decoys",
          lazy.inflatedBytes() < files.values().stream().mapToLong(b -> b.length).sum() / 2,
          "inflatedBytes=" + lazy.inflatedBytes());
    }
  }

  /**
   * Wave 35D: manifests of unreachable modules are never inflated or
   * parsed — an unreachable duplicate manifest no longer refuses the
   * link (the eager reader still refuses at construction), while
   * reaching the duplicated module still refuses loudly.
   */
  private static void lazyUnreachedManifestsSkipped() throws Exception {
    Map<String, byte[]> files = programFiles(0, new byte[0]);
    files.put("hs/other/Dup.link.json",
        manifest("Dup", "hs/other/Dup", List.of(fnBinding("Dup", "f", 0)), List.of()));
    files.put("hs/main/Dup.link.json",
        manifest("Dup", "hs/main/Dup", List.of(fnBinding("Dup", "f", 0)), List.of()));
    Path jar = writeJar(files);
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      Linker linker = new Linker(lazy);
      Info info = linkMain(linker);
      check("lazy.unreached-dup-links", info.kind == Abi.FUNCTION, "kind=" + info.kind);
      check("lazy.unreached-dup-uninflated", lazy.inflatedEntries() == 4,
          "inflated=" + lazy.inflatedEntries());
    }
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      Linker linker = new Linker(lazy);
      CafRegistry.RUNTIME.resetForTest();
      try {
        linker.link("Dup", "f", 1, List.of(), List.of("lifted"));
        check("lazy.reached-dup-refuses", false, "linked duplicated module");
      } catch (Linker.Refused e) {
        check("lazy.reached-dup-refuses", true, e.getMessage());
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
    }
  }

  /** Packaged entry record mirroring the packager's fixed root identity. */
  private static byte[] packagedEntryJson() {
    return ("{\"declaring_module\":\"Main\",\"entry\":{\"entity\":\"binding\","
        + "\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},"
        + "\"io\":true,\"schema\":1}\n").getBytes(StandardCharsets.UTF_8);
  }

  /** Packaged root identity matching {@link #packagedEntryJson()}. */
  private static Map<String, Object> packagedRootId() {
    return Map.of("entity", "binding", "module", ":Main", "name", "main",
        "ns", "v", "unit", "main");
  }

  /**
   * Wave 35D: the {@code WiredImage} pre-link emitter tool links the
   * recorded root of a packaged-shaped jar (the packager's exact call)
   * and emits a covering, deterministic image the runtime relinks.
   */
  private static void emitPrelinkTool() throws Exception {
    Map<String, Object> depRef = Map.of("id", bindingId("Dep", "dep"), "arity", 1,
        "arg_reps", List.of(), "result_reps", List.of("lifted"));
    Map<String, Object> rootFn =
        Map.of("id", bindingId(":Main", "main"), "refs", List.of(bindingId("Dep", "dep")),
            "kind", "function", "label", 1, "arity", 1, "arg_reps", List.of(),
            "result_reps", List.of("lifted"));
    Map<String, byte[]> files = new HashMap<>();
    files.put("hs/main/Dep.class", moduleClass("hs/main/Dep"));
    files.put("hs/main/Dep.link.json",
        manifest("Dep", "hs/main/Dep", List.of(fnBinding("Dep", "dep", 0)), List.of()));
    files.put("hs/main/Main.class", moduleClass("hs/main/Main"));
    files.put("hs/main/Main.link.json",
        manifest("Main", "hs/main/Main",
            List.of(fnBinding("Main", "main", 0), rootFn), List.of(depRef)));
    files.put("META-INF/ghcjvm/entry.json", packagedEntryJson());
    Path jar = writeJar(files);
    Path out = scratch.resolve("wired-" + (jarSeq++) + ".bin");
    String savedFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.clearProperty("ghcjvm.allowUserFfi");
    int status;
    try {
      status = WiredImage.emit(jar.toString(), out.toString());
    } finally {
      if (savedFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", savedFfi);
      }
    }
    check("emit.prelink-ok", status == 0, "status=" + status);
    byte[] image = Files.readAllBytes(out);
    WiredImage.Image parsed = WiredImage.parse(image);
    check("emit.prelink-covers",
        parsed.modules().equals(List.of("Dep", "Main")), "modules=" + parsed.modules());
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker relinked = new Linker(wiredFiles);
    CafRegistry.RUNTIME.resetForTest();
    try {
      Info[] roots = relinked.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
      check("emit.prelink-relinks",
          roots[0] != null && roots[0].kind == Abi.FUNCTION, "roots=" + Arrays.toString(roots));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
  }

  private static void wiredRoundTrip() throws Exception {
    Map<String, byte[]> files = programFiles(2, new byte[] {1, 2, 3});
    Linker legacy = new Linker(files);
    Info legacyInfo = linkMain(legacy);
    byte[] image = legacy.emitWiredImage();
    check("wired.emitted", image != null && image.length > 64, "len=" + image.length);
    byte[] image2 = legacy.emitWiredImage();
    check("wired.deterministic", Arrays.equals(image, image2), "emit differs");
    WiredImage.Image parsed = WiredImage.parse(image);
    check("wired.covers-planned",
        parsed.modules().containsAll(legacy.definedShards()), "modules=" + parsed.modules());
    // Eager map + wired entry.
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker relinked = new Linker(wiredFiles);
    check("wired.eager-sees-image", relinked.hasWiredImage(), "no image");
    Info relinkedInfo = linkMain(relinked);
    check("wired.eager-same-entry",
        relinkedInfo.kind == legacyInfo.kind
            && relinkedInfo.formalArity == legacyInfo.formalArity,
        "legacy=" + legacyInfo.kind + " relinked=" + relinkedInfo.kind);
    // Lazy jar + wired entry.
    Path jar = writeJar(wiredFiles);
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      Linker lazyLinker = new Linker(lazy);
      check("wired.lazy-sees-image", lazyLinker.hasWiredImage(), "no image");
      Info lazyInfo = linkMain(lazyLinker);
      check("wired.lazy-same-entry",
          lazyInfo.kind == legacyInfo.kind, "lazy=" + lazyInfo.kind);
    }
  }

  private static void wiredTamperRefuses() throws Exception {
    Map<String, byte[]> files = programFiles(0, new byte[0]);
    Linker legacy = new Linker(files);
    linkMain(legacy);
    byte[] image = legacy.emitWiredImage();
    Map<String, byte[]> tampered = new HashMap<>(files);
    byte[] dep = tampered.get("hs/main/Dep.class").clone();
    dep[dep.length - 1] = (byte) (dep[dep.length - 1] ^ 0xFF);
    tampered.put("hs/main/Dep.class", dep);
    tampered.put(WiredImage.ENTRY, image);
    Linker linker = new Linker(tampered);
    int definedBefore = linker.definedShards().size();
    try {
      linkMain(linker);
      check("wired.tamper-refuses", false, "linked tampered class");
    } catch (Loader.Rejected e) {
      check("wired.tamper-refuses", true, e.getMessage());
    }
    check("wired.tamper-before-define",
        linker.definedShards().size() == definedBefore
            && !linker.definedShards().contains("Dep"),
        "defined=" + linker.definedShards());
    // Tampered manifest bytes refuse as well.
    Map<String, byte[]> tamperedJson = new HashMap<>(files);
    byte[] mj = tamperedJson.get("hs/main/Dep.link.json").clone();
    mj[mj.length - 2] = (byte) (mj[mj.length - 2] ^ 0xFF);
    tamperedJson.put("hs/main/Dep.link.json", mj);
    tamperedJson.put(WiredImage.ENTRY, image);
    try {
      linkMain(new Linker(tamperedJson));
      check("wired.manifest-tamper-refuses", false, "linked tampered manifest");
    } catch (Loader.Rejected | Json.Refused | Linker.Refused e) {
      check("wired.manifest-tamper-refuses", true, e.getMessage());
    }
  }

  private static void wiredCorruptRefuses() throws Exception {
    Map<String, byte[]> files = programFiles(0, new byte[0]);
    Linker legacy = new Linker(files);
    linkMain(legacy);
    byte[] image = legacy.emitWiredImage();
    byte[] badMagic = image.clone();
    badMagic[0] = (byte) (badMagic[0] ^ 0xFF);
    corruptCase(files, badMagic, "magic");
    byte[] badVersion = image.clone();
    badVersion[9] = (byte) (badVersion[9] + 1);
    corruptCase(files, badVersion, "version");
    corruptCase(files, Arrays.copyOf(image, image.length / 2), "truncated");
    byte[] trailing = Arrays.copyOf(image, image.length + 1);
    corruptCase(files, trailing, "trailing");
  }

  private static void corruptCase(Map<String, byte[]> files, byte[] image, String what)
      throws Exception {
    Map<String, byte[]> bad = new HashMap<>(files);
    bad.put(WiredImage.ENTRY, image);
    try {
      new Linker(bad);
      check("wired.corrupt-" + what + "-refuses", false, "parsed corrupt image");
    } catch (Linker.Refused e) {
      check("wired.corrupt-" + what + "-refuses", true, e.getMessage());
    }
  }

  private static void wiredMissingRowRefuses() throws Exception {
    Map<String, byte[]> files = programFiles(0, new byte[0]);
    Linker legacy = new Linker(files);
    linkMain(legacy);
    byte[] image = legacy.emitWiredImage();
    // Extra module present in jar but absent from the image: fail closed.
    Map<String, byte[]> extended = new HashMap<>(files);
    extended.put("hs/main/Extra.class", moduleClass("hs/main/Extra"));
    extended.put("hs/main/Extra.link.json",
        manifest("Extra", "hs/main/Extra", List.of(fnBinding("Extra", "e", 0)), List.of()));
    extended.put(WiredImage.ENTRY, image);
    try {
      Linker linker = new Linker(extended);
      // Force the extra module into the plan by linking it directly.
      CafRegistry.RUNTIME.resetForTest();
      try {
        linker.link("Extra", "e", 1, List.of(), List.of("lifted"));
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
      check("wired.missing-row-refuses", false, "linked module absent from image");
    } catch (Linker.Refused | Loader.Rejected e) {
      check("wired.missing-row-refuses", true, e.getMessage());
    }
  }

  private static void wiredAbsentLegacy() throws Exception {
    Map<String, byte[]> files = programFiles(3, new byte[] {7, 7, 7});
    Path jar = writeJar(files);
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      Linker linker = new Linker(lazy);
      check("wired.absent-no-image", !linker.hasWiredImage(), "unexpected image");
      Info info = linkMain(linker);
      check("wired.absent-links", info.kind == Abi.FUNCTION, "kind=" + info.kind);
    }
    Linker eager = new Linker(files);
    check("wired.absent-eager-no-image", !eager.hasWiredImage(), "unexpected image");
    linkMain(eager);
    check("wired.absent-eager-links", true, "");
  }

  /**
   * Wave 35D: the FFI foreign-export discovery scan stays bounded by the
   * wired table when one is present (reachable manifests only) and keeps
   * the legacy full parse without one (same refusal universe).
   */
  private static void ffiDiscoveryBounded() throws Exception {
    Map<String, byte[]> files = programFiles(2, new byte[] {1, 2, 3});
    Linker legacy = new Linker(files);
    linkMain(legacy);
    byte[] image = legacy.emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    String savedFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Path wiredJar = writeJar(wiredFiles);
      try (Main.LazyJar lazy = Main.LazyJar.scan(wiredJar.toString())) {
        Linker linker = new Linker(lazy);
        CafRegistry.RUNTIME.resetForTest();
        Info[] roots;
        try {
          roots = linker.linkUnion("Main", "main", 1, List.of(), List.of("lifted"),
              "GHC.Internal.TopHandler", "flushStdHandles", 1, List.of(), List.of("lifted"));
        } finally {
          CafRegistry.RUNTIME.resetForTest();
        }
        check("ffi.wired-links", roots[0] != null && roots[0].kind == Abi.FUNCTION,
            "roots=" + Arrays.toString(roots));
        // Wired image + 2 reachable manifests + 2 reachable classes.
        check("ffi.wired-bounded", lazy.inflatedEntries() == 5,
            "inflated=" + lazy.inflatedEntries());
      }
      Path plainJar = writeJar(files);
      try (Main.LazyJar lazy = Main.LazyJar.scan(plainJar.toString())) {
        Linker linker = new Linker(lazy);
        CafRegistry.RUNTIME.resetForTest();
        Info[] roots;
        try {
          roots = linker.linkUnion("Main", "main", 1, List.of(), List.of("lifted"),
              "GHC.Internal.TopHandler", "flushStdHandles", 1, List.of(), List.of("lifted"));
        } finally {
          CafRegistry.RUNTIME.resetForTest();
        }
        check("ffi.unwired-links", roots[0] != null && roots[0].kind == Abi.FUNCTION,
            "roots=" + Arrays.toString(roots));
        // No image: legacy full parse (4 manifests) + 2 classes.
        check("ffi.unwired-full", lazy.inflatedEntries() == 6,
            "inflated=" + lazy.inflatedEntries());
      }
    } finally {
      if (savedFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", savedFfi);
      }
    }
  }

  private static void bootParentPath() throws Exception {
    // Shared-cache shape: the program jar carries the manifest + wired
    // image but NOT the class bytes; the shared parent loader does.
    byte[] bootClass = moduleClass("hs/main/Boot");
    byte[] bootManifest =
        manifest("Boot", "hs/main/Boot", List.of(fnBinding("Boot", "main", 0)), List.of());
    Map<String, byte[]> full = new HashMap<>();
    full.put("hs/main/Boot.class", bootClass);
    full.put("hs/main/Boot.link.json", bootManifest);
    Linker probe = new Linker(full);
    CafRegistry.RUNTIME.resetForTest();
    Info probeInfo;
    try {
      probeInfo = probe.link("Boot", "main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
    byte[] image = probe.emitWiredImage();
    check("boot.probe-linked", probeInfo.kind == Abi.FUNCTION, "kind=" + probeInfo.kind);

    Path bootDir = Files.createTempDirectory(scratch, "boot-parent-");
    Path bootClassFile = bootDir.resolve("hs/main/Boot.class");
    Files.createDirectories(bootClassFile.getParent());
    Files.write(bootClassFile, bootClass);
    Map<String, byte[]> programOnly = new HashMap<>();
    programOnly.put("hs/main/Boot.link.json", bootManifest);
    programOnly.put(WiredImage.ENTRY, image);
    Path programJar = writeJar(programOnly);

    URLClassLoader parent =
        new URLClassLoader(new URL[] {bootDir.toUri().toURL()},
            JarMain.class.getClassLoader());
    Linker.bootParentForTests = parent;
    try (Main.LazyJar lazy = Main.LazyJar.scan(programJar.toString())) {
      Linker linker = new Linker(lazy);
      check("boot.sees-image", linker.hasWiredImage(), "no image");
      Info info;
      CafRegistry.RUNTIME.resetForTest();
      try {
        info = linker.link("Boot", "main", 1, List.of(), List.of("lifted"));
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
      check("boot.parent-links", info.kind == Abi.FUNCTION, "kind=" + info.kind);
      check("boot.parent-verified",
          linker.bootVerifiedModules().contains("Boot"),
          "bootVerified=" + linker.bootVerifiedModules());
      check("boot.no-program-inflation", lazy.inflatedEntries() == 2,
          "inflated=" + lazy.inflatedEntries());
      check("boot.defined", linker.definedShards().contains("Boot"),
          "defined=" + linker.definedShards());
    } finally {
      Linker.bootParentForTests = null;
      parent.close();
    }

    // Receipt skew: shared bytes differ from the recorded digest -> refuse.
    byte[] skewed = bootClass.clone();
    skewed[skewed.length - 1] = (byte) (skewed[skewed.length - 1] ^ 0xFF);
    Path skewDir = Files.createTempDirectory(scratch, "boot-skew-");
    Path skewFile = skewDir.resolve("hs/main/Boot.class");
    Files.createDirectories(skewFile.getParent());
    Files.write(skewFile, skewed);
    URLClassLoader skewParent =
        new URLClassLoader(new URL[] {skewDir.toUri().toURL()},
            JarMain.class.getClassLoader());
    Linker.bootParentForTests = skewParent;
    try (Main.LazyJar lazy = Main.LazyJar.scan(programJar.toString())) {
      Linker linker = new Linker(lazy);
      try {
        CafRegistry.RUNTIME.resetForTest();
        try {
          linker.link("Boot", "main", 1, List.of(), List.of("lifted"));
        } finally {
          CafRegistry.RUNTIME.resetForTest();
        }
        check("boot.skew-refuses", false, "linked skewed shared bytes");
      } catch (Loader.Rejected e) {
        check("boot.skew-refuses", true, e.getMessage());
      }
      check("boot.skew-before-define", !linker.definedShards().contains("Boot"),
          "defined=" + linker.definedShards());
    } finally {
      Linker.bootParentForTests = null;
      skewParent.close();
    }
  }

  /**
   * Minimal STORED-only zip writer that permits duplicate entry names
   * ({@link JarOutputStream} refuses them at write time, but real-world
   * zippers can emit them, and the scan must refuse them exactly like the
   * eager reader). Little-endian headers per APPNOTE.TXT.
   */
  private static void writeRawZip(Path jar, List<Map.Entry<String, byte[]>> entries)
      throws Exception {
    List<Integer> crcs = new ArrayList<>();
    for (Map.Entry<String, byte[]> e : entries) {
      java.util.zip.CRC32 crc = new java.util.zip.CRC32();
      crc.update(e.getValue());
      crcs.add((int) crc.getValue());
    }
    try (java.io.ByteArrayOutputStream all = new java.io.ByteArrayOutputStream()) {
      List<Long> at = new ArrayList<>();
      for (int i = 0; i < entries.size(); i++) {
        at.add((long) all.size());
        byte[] name = entries.get(i).getKey().getBytes(StandardCharsets.UTF_8);
        byte[] data = entries.get(i).getValue();
        java.nio.ByteBuffer h = java.nio.ByteBuffer.allocate(30 + name.length);
        h.order(java.nio.ByteOrder.LITTLE_ENDIAN);
        h.putInt(0x04034b50);
        h.putShort((short) 20);
        h.putShort((short) 0);
        h.putShort((short) 0);
        h.putShort((short) 0);
        h.putShort((short) 0);
        h.putInt(crcs.get(i));
        h.putInt(data.length);
        h.putInt(data.length);
        h.putShort((short) name.length);
        h.putShort((short) 0);
        h.put(name);
        all.write(h.array(), 0, h.position());
        all.write(data);
      }
      long cdStart = all.size();
      for (int i = 0; i < entries.size(); i++) {
        byte[] name = entries.get(i).getKey().getBytes(StandardCharsets.UTF_8);
        byte[] data = entries.get(i).getValue();
        java.nio.ByteBuffer h = java.nio.ByteBuffer.allocate(46 + name.length);
        h.order(java.nio.ByteOrder.LITTLE_ENDIAN);
        h.putInt(0x02014b50);
        h.putShort((short) 20);
        h.putShort((short) 20);
        h.putShort((short) 0);
        h.putShort((short) 0);
        h.putShort((short) 0);
        h.putShort((short) 0);
        h.putInt(crcs.get(i));
        h.putInt(data.length);
        h.putInt(data.length);
        h.putShort((short) name.length);
        h.putShort((short) 0);
        h.putShort((short) 0);
        h.putShort((short) 0);
        h.putShort((short) 0);
        h.putInt(0);
        h.putInt(at.get(i).intValue());
        h.put(name);
        all.write(h.array(), 0, h.position());
      }
      long cdSize = all.size() - cdStart;
      java.nio.ByteBuffer end = java.nio.ByteBuffer.allocate(22);
      end.order(java.nio.ByteOrder.LITTLE_ENDIAN);
      end.putInt(0x06054b50);
      end.putShort((short) 0);
      end.putShort((short) 0);
      end.putShort((short) entries.size());
      end.putShort((short) entries.size());
      end.putInt((int) cdSize);
      end.putInt((int) cdStart);
      end.putShort((short) 0);
      all.write(end.array(), 0, end.position());
      Files.write(jar, all.toByteArray());
    }
  }

  /**
   * Wave 35D v2 fast-plan parity: a validating {@code linkRoot} emits a
   * plan-carrying image (deterministic bytes), and both the eager and the
   * lazy fast relinks reproduce the validating link exactly — entry,
   * defined/verified shards, constructors, static defs, SCC order, and the
   * static snapshot — while the lazy relink reads only the image and
   * the two reachable classes and their paired manifests.
   */
  private static void fastPlanParity() throws Exception {
    Map<String, byte[]> files = fastFiles();
    Map<String, Object> rootId = packagedRootId();
    Linker legacy = new Linker(files);
    Info[] legacyRoots;
    CafRegistry.RUNTIME.resetForTest();
    try {
      legacyRoots = legacy.linkRoot(rootId, "Main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
    check("fast.legacy-links",
        legacyRoots[0] != null && legacyRoots[0].kind == Abi.FUNCTION, "roots");
    byte[] image = legacy.emitWiredImage();
    byte[] image2 = legacy.emitWiredImage();
    check("fast.deterministic", Arrays.equals(image, image2), "emit differs");
    WiredImage.Image parsed = WiredImage.parse(image);
    check("fast.has-plan", parsed.hasFastPlan() && !parsed.hasForeignExports(),
        "plan=" + parsed.hasFastPlan() + " foreign=" + parsed.hasForeignExports());
    // Fast relink over the eager map.
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker fast = new Linker(wiredFiles);
    Info[] fastRoots;
    CafRegistry.RUNTIME.resetForTest();
    try {
      fastRoots = fast.linkRoot(rootId, "Main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
    checkSameFastLink("fast.eager", legacy, fast, legacyRoots, fastRoots);
    // The validating link and the fast link fill identical slot arrays.
    Object[] expectMain = fastSlotArray(legacy, "Main");
    Object[] gotMain = fastSlotArray(fast, "Main");
    check("fast.slots-length", gotMain.length == expectMain.length,
        "got=" + gotMain.length + " expect=" + expectMain.length);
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
    // Forwarding evidence binds the entire manifest to its class.
    // Both unshared modules need validation even on a wired plan.
    // The image and those two pairs account for all five inflations.
    Path jar = writeJar(wiredFiles);
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      Linker lazyLinker = new Linker(lazy);
      Info[] lazyRoots;
      CafRegistry.RUNTIME.resetForTest();
      try {
        lazyRoots = lazyLinker.linkRoot(rootId, "Main", 1, List.of(), List.of("lifted"));
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
      checkSameFastLink("fast.lazy", legacy, lazyLinker, legacyRoots, lazyRoots);
      check("fast.lazy-validates-nonshared",
          lazyLinker.parsedManifestModules().equals(java.util.Set.of("Main", "Dep")),
          "parsed=" + lazyLinker.parsedManifestModules());
      check("fast.lazy-linkjson-fetched",
          lazyLinker.linkJsonFetchedModules().equals(java.util.Set.of("Main", "Dep")),
          "fetched=" + lazyLinker.linkJsonFetchedModules());
      check("fast.lazy-inflated-five", lazy.inflatedEntries() == 5,
          "inflated=" + lazy.inflatedEntries());
    }
  }

  /**
   * Wave 35D trusted shared-boot path: with the Leyden digest table
   * covering the boot module, the fast relink verifies it with zero
   * {@code .link.json} inflation (the program jar does not even carry the
   * boot manifest) and still refuses nothing it should not.
   */
  private static void fastSharedBootZeroJson() throws Exception {
    Map<String, byte[]> files = fastFiles();
    Map<String, Object> rootId = packagedRootId();
    Linker legacy = new Linker(files);
    Info[] legacyRoots;
    CafRegistry.RUNTIME.resetForTest();
    try {
      legacyRoots = legacy.linkRoot(rootId, "Main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
    byte[] image = legacy.emitWiredImage();
    // Shared-cache program shape: user modules plus the image, no boot
    // manifest and no boot class bytes needed for verification.
    Map<String, byte[]> program = new HashMap<>();
    program.put("hs/main/Main.class", files.get("hs/main/Main.class"));
    program.put("hs/main/Main.link.json", files.get("hs/main/Main.link.json"));
    program.put("hs/main/Dep.class", files.get("hs/main/Dep.class"));
    program.put(WiredImage.ENTRY, image);
    Map<String, byte[]> table = Map.of(
        "hs/main/Dep.class", WiredImage.sha256(files.get("hs/main/Dep.class")),
        "hs/main/Dep.link.json", WiredImage.sha256(files.get("hs/main/Dep.link.json")));
    WiredImage.sharedBootDigestsForTests = table;
    try {
      Path jar = writeJar(program);
      try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
        Linker linker = new Linker(lazy);
        Info[] roots;
        CafRegistry.RUNTIME.resetForTest();
        try {
          roots = linker.linkRoot(rootId, "Main", 1, List.of(), List.of("lifted"));
        } finally {
          CafRegistry.RUNTIME.resetForTest();
        }
        check("fast.trusted-links", roots[0] != null && roots[0].kind == Abi.FUNCTION,
            "roots");
        check("fast.trusted-boot-verified", linker.bootVerifiedModules().contains("Dep"),
            "bootVerified=" + linker.bootVerifiedModules());
        check("fast.trusted-validates-user-only",
            linker.parsedManifestModules().equals(java.util.Set.of("Main")),
            "parsed=" + linker.parsedManifestModules());
        check("fast.trusted-no-boot-linkjson",
            linker.linkJsonFetchedModules().equals(java.util.Set.of("Main")),
            "fetched=" + linker.linkJsonFetchedModules());
        check("fast.trusted-inflated-four", lazy.inflatedEntries() == 4,
            "inflated=" + lazy.inflatedEntries());
        checkSameFastLink("fast.trusted", legacy, linker, legacyRoots, roots);
      }
    } finally {
      WiredImage.sharedBootDigestsForTests = null;
      CafRegistry.RUNTIME.resetForTest();
    }
  }

  /**
   * Wave 35D fast-plan refusals: a tampered user manifest or class refuses
   * before any {@code defineClass}, and a skewed digest table degrades to
   * fetch-and-verify (still linking the digest-verified bytes) instead of
   * trusting blindly.
   */
  private static void fastTamperRefuses() throws Exception {
    Map<String, byte[]> files = fastFiles();
    Map<String, Object> rootId = packagedRootId();
    Linker legacy = new Linker(files);
    CafRegistry.RUNTIME.resetForTest();
    try {
      legacy.linkRoot(rootId, "Main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
    byte[] image = legacy.emitWiredImage();
    // Tampered user manifest.
    Map<String, byte[]> tamperedJson = new HashMap<>(files);
    tamperedJson.put(WiredImage.ENTRY, image);
    byte[] mj = tamperedJson.get("hs/main/Main.link.json").clone();
    mj[mj.length - 2] = (byte) (mj[mj.length - 2] ^ 0xFF);
    tamperedJson.put("hs/main/Main.link.json", mj);
    Path jarJson = writeJar(tamperedJson);
    try (Main.LazyJar lazy = Main.LazyJar.scan(jarJson.toString())) {
      Linker linker = new Linker(lazy);
      int definedBefore = linker.definedShards().size();
      CafRegistry.RUNTIME.resetForTest();
      try {
        linker.linkRoot(rootId, "Main", 1, List.of(), List.of("lifted"));
        check("fast.json-tamper-refuses", false, "linked tampered manifest");
      } catch (Loader.Rejected | Linker.Refused e) {
        check("fast.json-tamper-refuses", true, e.getMessage());
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
      check("fast.json-tamper-before-define",
          linker.definedShards().size() == definedBefore
              && !linker.definedShards().contains("Main"),
          "defined=" + linker.definedShards());
    }
    // Tampered user class bytes.
    Map<String, byte[]> tamperedClass = new HashMap<>(files);
    tamperedClass.put(WiredImage.ENTRY, image);
    byte[] cl = tamperedClass.get("hs/main/Main.class").clone();
    cl[cl.length - 1] = (byte) (cl[cl.length - 1] ^ 0xFF);
    tamperedClass.put("hs/main/Main.class", cl);
    Path jarClass = writeJar(tamperedClass);
    try (Main.LazyJar lazy = Main.LazyJar.scan(jarClass.toString())) {
      Linker linker = new Linker(lazy);
      CafRegistry.RUNTIME.resetForTest();
      try {
        linker.linkRoot(rootId, "Main", 1, List.of(), List.of("lifted"));
        check("fast.class-tamper-refuses", false, "linked tampered class");
      } catch (Loader.Rejected | Linker.Refused e) {
        check("fast.class-tamper-refuses", true, e.getMessage());
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
      check("fast.class-tamper-before-define", !linker.definedShards().contains("Main"),
          "defined=" + linker.definedShards());
    }
    // Skewed digest table: the boot row no longer matches, so the link
    // falls back to fetch-and-verify and still links verified bytes.
    Map<String, byte[]> program = new HashMap<>(files);
    program.put(WiredImage.ENTRY, image);
    byte[] wrong = WiredImage.sha256(files.get("hs/main/Dep.class")).clone();
    wrong[0] = (byte) (wrong[0] ^ 0xFF);
    Map<String, byte[]> skewed = Map.of(
        "hs/main/Dep.class", wrong,
        "hs/main/Dep.link.json", WiredImage.sha256(files.get("hs/main/Dep.link.json")));
    WiredImage.sharedBootDigestsForTests = skewed;
    try {
      Path jar = writeJar(program);
      try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
        Linker linker = new Linker(lazy);
        Info[] roots;
        CafRegistry.RUNTIME.resetForTest();
        try {
          roots = linker.linkRoot(rootId, "Main", 1, List.of(), List.of("lifted"));
        } finally {
          CafRegistry.RUNTIME.resetForTest();
        }
        check("fast.skew-falls-back", roots[0] != null && roots[0].kind == Abi.FUNCTION,
            "roots");
        // A mismatched digest removes the exemption for Dep.
        check("fast.skew-validates-both",
            linker.parsedManifestModules().equals(java.util.Set.of("Main", "Dep")),
            "parsed=" + linker.parsedManifestModules());
        check("fast.skew-fetched",
            linker.linkJsonFetchedModules().contains("Dep")
                && !linker.bootVerifiedModules().contains("Dep"),
            "fetched=" + linker.linkJsonFetchedModules() + " boot="
                + linker.bootVerifiedModules());
      }
    } finally {
      WiredImage.sharedBootDigestsForTests = null;
      CafRegistry.RUNTIME.resetForTest();
    }
  }

  /**
   * Wave 35D: a {@code linkRoot} call whose shape does not match the
   * recorded plan (wrong arity here) takes the validating legacy path and
   * refuses exactly as before — never a fast mis-link.
   */
  private static void fastShapeFallsBack() throws Exception {
    Map<String, byte[]> files = fastFiles();
    Linker legacy = new Linker(files);
    CafRegistry.RUNTIME.resetForTest();
    try {
      legacy.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
    }
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, legacy.emitWiredImage());
    Path jar = writeJar(wiredFiles);
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      Linker linker = new Linker(lazy);
      CafRegistry.RUNTIME.resetForTest();
      try {
        linker.linkRoot(packagedRootId(), "Main", 2, List.of(), List.of("lifted"));
        check("fast.shape-falls-back", false, "linked mismatched shape");
      } catch (Linker.Refused e) {
        check("fast.shape-falls-back", true, e.getMessage());
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
    }
  }

  private static void lazyRefusals() throws Exception {
    // Duplicate entries refuse at scan, exactly like the eager reader.
    Path dupJar = scratch.resolve("dup-" + (jarSeq++) + ".jar");
    byte[] dupManifest =
        manifest("A", "hs/main/A", List.of(fnBinding("A", "a", 0)), List.of());
    writeRawZip(dupJar, List.of(
        Map.entry("hs/main/A.link.json", dupManifest),
        Map.entry("hs/main/A.link.json", dupManifest)));
    Main.LazyJar dupView = null;
    try {
      dupView = Main.LazyJar.scan(dupJar.toString());
      check("lazy.dup-scan-refuses", false, "scanned duplicate jar");
      dupView.close();
    } catch (java.io.IOException e) {
      check("lazy.dup-scan-refuses", e.getMessage().contains("duplicate"),
          e.getMessage());
    } finally {
      if (dupView != null) {
        dupView.close();
      }
    }
    // Filtered prefixes and absent names refuse on fetch, never synthesize.
    Map<String, byte[]> files = programFiles(0, new byte[0]);
    files.put("ghcjvm/rts/Skipped.class", new byte[] {1, 2});
    Path jar = writeJar(files);
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      try {
        lazy.fetch("ghcjvm/rts/Skipped.class");
        check("lazy.filtered-fetch-refuses", false, "fetched filtered entry");
      } catch (java.io.IOException e) {
        check("lazy.filtered-fetch-refuses", true, e.getMessage());
      }
      try {
        lazy.fetch("hs/main/Missing.class");
        check("lazy.absent-fetch-refuses", false, "fetched absent entry");
      } catch (java.io.IOException e) {
        check("lazy.absent-fetch-refuses", true, e.getMessage());
      }
    }
    // Embedded user FFI dylibs (META-INF/native/lib*) must be inflated and
    // registered during scan() itself (nobody calls fetch on them directly).
    String savedAllow = System.getProperty("ghcjvm.allowUserFfi");
    System.clearProperty("ghcjvm.allowUserFfi");
    try {
      Map<String, byte[]> ffiFiles = programFiles(0, new byte[0]);
      ffiFiles.put("META-INF/native/libwave35c_invalid.dylib", new byte[] {4, 5, 6, 7});
      Path ffiJar = writeJar(ffiFiles);
      try (Main.LazyJar ffiView = Main.LazyJar.scan(ffiJar.toString())) {
        check("lazy.scan-registers-native-lib", false,
            "invalid embedded dylib was ignored: " + ffiView.inflatedEntries());
      } catch (RuntimeException expectedFromDlopen) {
        check("lazy.scan-registers-native-lib",
            "true".equals(System.getProperty("ghcjvm.allowUserFfi")),
            "allowUserFfi=" + System.getProperty("ghcjvm.allowUserFfi"));
      }
    } finally {
      if (savedAllow == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", savedAllow);
      }
    }
  }

  private static void nativeCacheLegs() throws Exception {
    String layout = PosixTermOps.layoutName();
    byte[] synth = "wave35c-native-synth".getBytes(StandardCharsets.UTF_8);
    byte[] padded = Arrays.copyOf(synth, 4096);
    String sha = NativeAssets.sha256Hex(padded);
    String assetPath = "native/" + layout + "/libcachecheck.dylib";
    String index =
        "{\"schema\":1,\"assets\":[{\"path\":\"" + assetPath + "\",\"sha256\":\"" + sha
            + "\",\"role\":\"signal\"}]}";
    Path jar = scratch.resolve("native-" + (jarSeq++) + ".jar");
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      out.putNextEntry(new JarEntry("META-INF/ghcjvm/native.json"));
      out.write(index.getBytes(StandardCharsets.UTF_8));
      out.closeEntry();
      out.putNextEntry(new JarEntry("NATIVE/" + assetPath));
      out.write(padded);
      out.closeEntry();
    }
    long hits0 = NativeAssets.cacheHitCount.get();
    long fallbacks0 = NativeAssets.cacheFallbackCount.get();
    long binds0 = NativeAssets.bindCount.get();
    String saved = System.getProperty("ghcjvm.posi.lib");
    System.clearProperty("ghcjvm.posi.lib");
    Path dir1 = null;
    Path dir2 = null;
    try {
      dir1 = NativeAssets.bindPackagedAssets(jar);
      dir2 = NativeAssets.bindPackagedAssets(jar);
      check("native.second-bind-hits",
          NativeAssets.cacheHitCount.get() > hits0, NativeAssets.cacheStats());
      check("native.binds-counted",
          NativeAssets.bindCount.get() == binds0 + 2, NativeAssets.cacheStats());
      check("native.fresh-dirs-differ", !dir2.equals(dir1), String.valueOf(dir1));
      Path bound = dir2.resolve("libcachecheck.dylib");
      check("native.bytes-identical",
          Arrays.equals(padded, Files.readAllBytes(bound)), "drift");
      assertMode0600("native.file-0600", bound);
      assertMode0700("native.dir-0700", dir2);
      // Poison the cache entry: the bind still succeeds via the fresh-dir
      // fallback with pinned bytes, the entry is gone, fallback counted.
      Path cached = NativeAssets.locateCachedFile(sha, "libcachecheck.dylib");
      if (cached != null && Files.isRegularFile(cached, LinkOption.NOFOLLOW_LINKS)) {
        Files.write(cached, "poison".getBytes(StandardCharsets.UTF_8));
        NativeAssets.releasePackagedAssets(dir2);
        dir2 = null;
        long fb = NativeAssets.cacheFallbackCount.get();
        Path dir3 = null;
        try {
          dir3 = NativeAssets.bindPackagedAssets(jar);
          check("native.tamper-falls-back",
              Arrays.equals(padded,
                  Files.readAllBytes(dir3.resolve("libcachecheck.dylib"))),
              "wrong bytes");
          check("native.tamper-counted",
              NativeAssets.cacheFallbackCount.get() > fb, NativeAssets.cacheStats());
          check("native.poison-removed",
              !Files.isRegularFile(cached, LinkOption.NOFOLLOW_LINKS)
                  || !Arrays.equals("poison".getBytes(StandardCharsets.UTF_8),
                      Files.readAllBytes(cached)),
              String.valueOf(cached));
        } finally {
          if (dir3 != null) {
            NativeAssets.releasePackagedAssets(dir3);
          }
        }
      } else {
        check("native.tamper-falls-back", true, "cache unavailable on this host");
        check("native.tamper-counted", true, "cache unavailable on this host");
        check("native.poison-removed", true, "cache unavailable on this host");
      }
      check("native.fallback-baseline",
          NativeAssets.cacheFallbackCount.get() >= fallbacks0, NativeAssets.cacheStats());
    } finally {
      if (dir2 != null) {
        NativeAssets.releasePackagedAssets(dir2);
      }
      if (dir1 != null) {
        NativeAssets.releasePackagedAssets(dir1);
      }
      if (saved == null) {
        System.clearProperty("ghcjvm.posi.lib");
      } else {
        System.setProperty("ghcjvm.posi.lib", saved);
      }
    }
  }

  private static void assertMode0600(String name, Path file) throws Exception {
    try {
      var perms = Files.getPosixFilePermissions(file, LinkOption.NOFOLLOW_LINKS);
      check(name,
          perms.equals(java.nio.file.attribute.PosixFilePermissions.fromString("rw-------")),
          String.valueOf(perms));
    } catch (UnsupportedOperationException e) {
      check(name, true, "non-POSIX host");
    }
  }

  private static void assertMode0700(String name, Path dir) throws Exception {
    try {
      var perms = Files.getPosixFilePermissions(dir, LinkOption.NOFOLLOW_LINKS);
      check(name,
          perms.equals(java.nio.file.attribute.PosixFilePermissions.fromString("rwx------")),
          String.valueOf(perms));
    } catch (UnsupportedOperationException e) {
      check(name, true, "non-POSIX host");
    }
  }
}
