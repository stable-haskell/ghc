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
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Wave 33G cold lazy-link check: module-granular waves inside one giant
 * intra-SCC import closure.
 *
 * <p>A 20-module mutual-import SCC ({@code M0 <-> M1 <-> ... <-> M19},
 * every module importing both neighbours) plus an entry {@code Main}
 * importing {@code M0} and using a static constructor value homed in
 * {@code M0}. The validating link records a v4 wired image; the fast
 * relink must NOT drag the whole SCC into Wave 0.
 *
 * <p>Legs: (1) the fast link defines only {@code {Main, M0}} in Wave 0
 * (the static-USE home edge is the one kept synchronous edge) with exact
 * intra-SCC lazy proxies for {@code M0}'s deferred imports; (2) entering
 * {@code Main} crosses the proxy into {@code M1} (materializing only
 * {@code {M1}}), re-enters {@code M0} directly with zero new proxy, and
 * returns the exact result; (3) an intra-SCC deferred CAF keeps one
 * shared canonical cell ({@code INV-RTS-003}) that evaluates once and
 * back-fills the owner's own slot on materialization; (4) an {@link
 * ImportBootstrap} {@code $direct} target in the same SCC but deferred
 * demand-materializes exactly its own wave; (5) a real packaged jar
 * measurement ({@code /tmp/w34w-prog-json.jar} when present) printing
 * planned modules vs Wave-0 defined modules.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave33GIntraSccModuleWaveCheck}. Exits nonzero on any failure.
 */
public final class Wave33GIntraSccModuleWaveCheck {
  private Wave33GIntraSccModuleWaveCheck() {}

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

  /** Modules of the mutual-import SCC. */
  private static final int SCC_SIZE = 20;

  private static String mod(int i) {
    return "M" + i;
  }

  /** Value returned by every fn1 and by the M0.fn0/M1.fn0/M0.fn1 hop. */
  private static final int CONST_FN = 0xC0FFEE;
  /** Value returned by M6.exportedFn through the $direct demand wave. */
  private static final int EXPORT_CONST = 6037;

  private static final int FN0 = 0;
  private static final int FN1 = 1;
  private static final int CAF_LABEL = 2;
  private static final int EXPORTED_LABEL = 3;

  private static Map<String, Object> bindingId(String module, String name) {
    return Map.of("entity", "binding", "module", module, "name", name, "ns", "v",
        "unit", "main");
  }

  private static Map<String, Object> fnBinding(String module, String name, int label,
      List<Map<String, Object>> refs) {
    return Map.of("id", bindingId(module, name), "refs", refs, "kind", "function",
        "label", label, "arity", 1, "arg_reps", List.of(), "result_reps", List.of("lifted"));
  }

  private static Map<String, Object> cafBinding(String module, String name, int label) {
    return Map.of("id", bindingId(module, name), "refs", List.of(), "kind", "caf",
        "label", label);
  }

  private static Map<String, Object> staticBinding(String module, String name,
      Map<String, Object> conId) {
    return Map.of("id", bindingId(module, name), "refs", List.of(conId), "kind", "static");
  }

  private static Map<String, Object> conId(String module, String name) {
    return Map.of("entity", "constructor", "module", module, "name", name,
        "ns", "d", "unit", "main");
  }

  private static Map<String, Object> depRef(Map<String, Object> id) {
    return Map.of("id", id, "arity", 1, "arg_reps", List.of(),
        "result_reps", List.of("lifted"));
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

  /**
   * Linkable module class whose label 0 delegates through one import slot
   * (or answers a constant), label 1 answers a constant, and the optional
   * CAF/exported labels answer their own values. The CAF label counts
   * evaluations in a per-class {@code EVALS} counter. The optional own-CAF
   * write mirrors the compiler: the constructor registers the canonical
   * cell with {@code putIfAbsent} and stores the resident.
   */
  private static byte[] moduleClassChain(String internal, int delegateSlot, int constValue,
      Map<Integer, Integer> kinds, Map<Integer, String> names,
      String ownCafKey, int ownCafSlot, int cafLabel,
      int exportedLabel, int exportedValue) {
    ClassDesc self = ClassDesc.ofInternalName(internal);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc thunk = ClassDesc.of("ghcjvm.rts.Thunk");
    ClassDesc registry = ClassDesc.of("ghcjvm.rts.CafRegistry");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc infoArr = ClassDesc.of("ghcjvm.rts.Info").arrayType();
    MethodTypeDesc init = MethodTypeDesc.of(ConstantDescs.CD_void, infoArr,
        ConstantDescs.CD_Object.arrayType(), info.arrayType());
    MethodTypeDesc thunkInfo =
        MethodTypeDesc.of(info, code, ConstantDescs.CD_int, ConstantDescs.CD_String);
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withField("imports", infoArr, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      if (ownCafKey != null) {
        clb.withField("statics", ConstantDescs.CD_Object.arrayType(),
            ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
      }
      clb.withField("EVALS", ConstantDescs.CD_int,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC);
      clb.withMethodBody("<init>", init, ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.aload(0);
        cb.aload(1);
        cb.putfield(self, "imports", infoArr);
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
          cb.ldc(cafLabel);
          cb.ldc(names.getOrDefault(cafLabel, "caf"));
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
            java.lang.classfile.Label notFn0 = cb.newLabel();
            cb.iload(1);
            cb.ldc(FN0);
            cb.if_icmpne(notFn0);
            if (delegateSlot >= 0) {
              cb.aload(0);
              cb.getfield(self, "imports", infoArr);
              cb.ldc(delegateSlot);
              cb.aaload();
              cb.astore(3);
              cb.aload(3);
              cb.getfield(info, "code", code);
              cb.aload(3);
              cb.getfield(info, "label", ConstantDescs.CD_int);
              cb.aload(2);
              cb.invokevirtual(code, "run",
                  MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, fiber));
              cb.ireturn();
            } else {
              cb.ldc(constValue);
              cb.ireturn();
            }
            cb.labelBinding(notFn0);
            java.lang.classfile.Label notFn1 = cb.newLabel();
            cb.iload(1);
            cb.ldc(FN1);
            cb.if_icmpne(notFn1);
            cb.ldc(constValue);
            cb.ireturn();
            cb.labelBinding(notFn1);
            if (cafLabel >= 0) {
              java.lang.classfile.Label notCaf = cb.newLabel();
              cb.iload(1);
              cb.ldc(cafLabel);
              cb.if_icmpne(notCaf);
              cb.getstatic(self, "EVALS", ConstantDescs.CD_int);
              cb.iconst_1();
              cb.iadd();
              cb.putstatic(self, "EVALS", ConstantDescs.CD_int);
              cb.ldc(Abi.DONE);
              cb.ireturn();
              cb.labelBinding(notCaf);
            }
            if (exportedLabel >= 0) {
              java.lang.classfile.Label notExp = cb.newLabel();
              cb.iload(1);
              cb.ldc(exportedLabel);
              cb.if_icmpne(notExp);
              cb.ldc(exportedValue);
              cb.ireturn();
              cb.labelBinding(notExp);
            }
            cb.ldc(constValue);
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
                MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"),
                    ClassDesc.of("ghcjvm.rts.Code"), ConstantDescs.CD_int, ConstantDescs.CD_int,
                    ConstantDescs.CD_String, ConstantDescs.CD_int, ConstantDescs.CD_int,
                    ConstantDescs.CD_int, ConstantDescs.CD_int, ConstantDescs.CD_int));
            cb.areturn();
          });
    });
  }

  // ---- program assembly: Main + M0..M19 mutual-import SCC ----

  /** Static constructor value homed in M0 and used by Main (the kept USE edge). */
  private static Map<String, Object> sharedConId() {
    return conId("M0", "SharedCon");
  }

  private static Map<String, Object> sharedStaticId() {
    return bindingId("M0", "$sharedStatic");
  }

  private static Map<String, Object> m5CafId() {
    return bindingId("M5", "sharedCaf");
  }

  private static Map<String, Object> m6ExportedId() {
    return bindingId("M6", "exportedFn");
  }

  private static int prev(int i) {
    return (i + SCC_SIZE - 1) % SCC_SIZE;
  }

  private static int next(int i) {
    return (i + 1) % SCC_SIZE;
  }

  /**
   * Mutual-import SCC plus entry: every {@code M_i} imports both
   * neighbours' {@code fn0} (label 0); {@code M1} imports {@code M0.fn1}
   * instead of {@code M0.fn0} so the demand hop terminates. {@code Main}
   * imports {@code M0.fn0} and uses the {@code M0}-homed shared static.
   * {@code M0} references (but never eagerly needs) {@code M5.sharedCaf}
   * and {@code M6.exportedFn}, which stay deferred in their own waves.
   */
  private static Map<String, byte[]> programFiles() {
    Map<String, byte[]> files = new HashMap<>();
    List<Map<String, Object>> mainRefs = new ArrayList<>();
    mainRefs.add(bindingId("M0", "fn0"));
    mainRefs.add(sharedStaticId());
    Map<String, Object> rootFn =
        Map.of("id", bindingId(":Main", "main"),
            "refs", mainRefs,
            "kind", "function", "label", FN0, "arity", 1, "arg_reps", List.of(),
            "result_reps", List.of("lifted"));
    files.put("hs/main/Main.class",
        moduleClassChain("hs/main/Main", 0, CONST_FN,
            Map.of(FN0, Abi.FUNCTION), Map.of(FN0, ":Main.main"),
            null, -1, -1, -1, 0));
    files.put("hs/main/Main.link.json",
        manifestFull("Main", "hs/main/Main", List.of(rootFn),
            List.of(depRef(bindingId("M0", "fn0"))),
            List.of(staticSlot(sharedStaticId(), "static")), List.of(), List.of()));
    for (int i = 0; i < SCC_SIZE; i++) {
      String m = mod(i);
      String klass = "hs/main/" + m;
      List<Map<String, Object>> refs = new ArrayList<>();
      List<Map<String, Object>> imports = new ArrayList<>();
      int delegateSlot;
      if (i == 0) {
        refs.add(bindingId(mod(1), "fn0"));
        refs.add(bindingId(mod(19), "fn0"));
        refs.add(m5CafId());
        refs.add(m6ExportedId());
        refs.add(sharedStaticId());
        imports.add(depRef(bindingId(mod(1), "fn0")));
        imports.add(depRef(bindingId(mod(19), "fn0")));
        delegateSlot = 0;
      } else if (i == 1) {
        refs.add(bindingId(mod(0), "fn1"));
        refs.add(bindingId(mod(2), "fn0"));
        imports.add(depRef(bindingId(mod(0), "fn1")));
        imports.add(depRef(bindingId(mod(2), "fn0")));
        delegateSlot = 0;
      } else {
        refs.add(bindingId(mod(prev(i)), "fn0"));
        refs.add(bindingId(mod(next(i)), "fn0"));
        imports.add(depRef(bindingId(mod(prev(i)), "fn0")));
        imports.add(depRef(bindingId(mod(next(i)), "fn0")));
        delegateSlot = 1;
      }
      List<Map<String, Object>> bindings = new ArrayList<>();
      bindings.add(fnBinding(m, "fn0", FN0, refs));
      bindings.add(fnBinding(m, "fn1", FN1, List.of()));
      Map<Integer, Integer> kinds = new HashMap<>(Map.of(FN0, Abi.FUNCTION, FN1, Abi.FUNCTION));
      Map<Integer, String> names = new HashMap<>(Map.of(FN0, m + ".fn0", FN1, m + ".fn1"));
      int cafLabel = -1;
      String ownCafKey = null;
      int exportedLabel = -1;
      int exportedValue = 0;
      List<Map<String, Object>> statics = new ArrayList<>();
      List<Map<String, Object>> constructors = new ArrayList<>();
      List<Map<String, Object>> staticDefs = new ArrayList<>();
      if (i == 0) {
        statics.add(staticSlot(sharedStaticId(), "static"));
        statics.add(staticSlot(m5CafId(), "caf"));
        bindings.add(staticBinding("M0", "$sharedStatic", sharedConId()));
        constructors.add(
            Map.of("id", sharedConId(), "tag", 1, "field_reps", List.of()));
        staticDefs.add(Map.of("id", sharedStaticId(), "con", sharedConId(), "args", List.of()));
      }
      if (i == 5) {
        cafLabel = CAF_LABEL;
        bindings.add(cafBinding(m, "sharedCaf", CAF_LABEL));
        kinds.put(CAF_LABEL, Abi.THUNK);
        names.put(CAF_LABEL, m + ".sharedCaf");
        ownCafKey = m + "." + Json.render(m5CafId());
        statics.add(staticSlot(m5CafId(), "caf"));
      }
      if (i == 6) {
        exportedLabel = EXPORTED_LABEL;
        exportedValue = EXPORT_CONST;
        bindings.add(fnBinding(m, "exportedFn", EXPORTED_LABEL, List.of()));
        kinds.put(EXPORTED_LABEL, Abi.FUNCTION);
        names.put(EXPORTED_LABEL, m + ".exportedFn");
      }
      files.put(klass + ".class",
          moduleClassChain(klass, delegateSlot, CONST_FN, kinds, names,
              ownCafKey, 0, cafLabel, exportedLabel, exportedValue));
      files.put(klass + ".link.json",
          manifestFull(m, klass, bindings, imports, statics, constructors, staticDefs));
    }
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

  /** White-box read of one linked module's defined Code instance. */
  private static Code moduleCode(Linker linker, String module) throws Exception {
    java.lang.reflect.Field codeF = Linker.class.getDeclaredField("fastCode");
    codeF.setAccessible(true);
    Code[] codes = (Code[]) codeF.get(linker);
    java.lang.reflect.Field indexF = Linker.class.getDeclaredField("fastIndexOf");
    indexF.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Integer> index = (Map<String, Integer>) indexF.get(linker);
    Integer at = index.get(module);
    if (at == null || at >= codes.length || codes[at] == null) {
      throw new AssertionError("no code for " + module);
    }
    return codes[at];
  }

  /** White-box read of the fast fill-once bitset. */
  private static boolean[] fastFilledBits(Linker linker) throws Exception {
    java.lang.reflect.Field filledF = Linker.class.getDeclaredField("fastFilled");
    filledF.setAccessible(true);
    return (boolean[]) filledF.get(linker);
  }

  private static int filledIndex(Linker linker, String module) throws Exception {
    java.lang.reflect.Field indexF = Linker.class.getDeclaredField("fastIndexOf");
    indexF.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Integer> index = (Map<String, Integer>) indexF.get(linker);
    Integer at = index.get(module);
    if (at == null) {
      throw new AssertionError("no index for " + module);
    }
    return at;
  }

  private static Set<String> allModules() {
    Set<String> modules = new HashSet<>();
    modules.add("Main");
    for (int i = 0; i < SCC_SIZE; i++) {
      modules.add(mod(i));
    }
    return modules;
  }

  private static Set<String> without(String... drop) {
    Set<String> rest = allModules();
    rest.removeAll(Arrays.asList(drop));
    return rest;
  }

  // ---- legs ----

  /**
   * Wave 0 is module-granular: only {@code {Main, M0}} defines (the
   * {@code M0}-homed shared static is the one kept synchronous edge),
   * while {@code M0}'s intra-SCC imports install exact lazy proxies.
   * The registry is left intact so the CAF cell identity reads below
   * observe the live wave-0 state (reset at the end).
   */
  private static void waveZeroIsModuleGranular() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    Info[] legacyRoots = validatingLink(files, legacyBox);
    Linker legacy = legacyBox[0];
    check("granular.validating-links",
        legacyRoots[0] != null && legacyRoots[0].kind == Abi.FUNCTION
            && legacyRoots[0].formalArity == 1,
        "roots=" + Arrays.toString(legacyRoots));
    byte[] image = legacy.emitWiredImage();
    WiredImage.Image parsed = WiredImage.parse(image);
    check("granular.plan-recorded", parsed.hasFastPlan(), "no fast plan");
    check("granular.plan-covers",
        parsed.modules().size() == 21 && parsed.modules().containsAll(allModules()),
        "modules=" + parsed.modules());
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker linker = new Linker(wiredFiles);
    CafRegistry.RUNTIME.resetForTest();
    ImportBootstrap.resetForTests();
    LinkerCondyBootstrap.resetForTest();
    try {
      Info[] roots = linker.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
      check("granular.fast-engaged", linker.fastPathEngagedForTest(),
          "fell back to validating link");
      check("granular.entry",
          roots[0] != null && roots[0].kind == Abi.FUNCTION
              && roots[0].formalArity == 1,
          "roots=" + Arrays.toString(roots));
      check("granular.wave0-defines-two",
          linker.definedShards().equals(Set.of("Main", "M0")),
          "defined=" + linker.definedShards());
      check("granular.wave0-defers-rest",
          linker.deferredShards().equals(without("Main", "M0")),
          "deferred=" + linker.deferredShards());
      // Both of M0's intra-SCC imports are deferred: two exact proxies.
      check("granular.wave0-proxies-two", linker.debugLazyProxyCount() == 2,
          "proxies=" + linker.debugLazyProxyCount());
      Info proxy = linker.debugImportInfo("M0", 0);
      WiredImage.Row m0Row = WiredImage.parse(image).row("M0");
      WiredImage.ImportShape recorded =
          m0Row == null || m0Row.importShapes == null ? null : m0Row.importShapes.get(0);
      check("granular.proxy-shape-exact",
          proxy != null && proxy.kind == Abi.FUNCTION && recorded != null
              && proxy.formalArity == 1 && proxy.formalArity == recorded.formalArity
              && proxy.wordArgs == recorded.wordArgs && proxy.refArgs == recorded.refArgs
              && proxy.wordSlots == recorded.wordSlots && proxy.refSlots == recorded.refSlots
              && recorded.name.equals(proxy.name),
          "proxy=" + (proxy == null ? "null"
              : proxy.kind + "/" + proxy.formalArity + "/" + proxy.name));
      // Main -> M0 is direct (defined in the same wave): zero proxy.
      // With exactly two installed proxies (both M0's deferred imports),
      // Main's slot holds the real entry, not a proxy.
      Info mainSlot = linker.debugImportInfo("Main", 0);
      check("granular.main-import-direct",
          mainSlot != null && mainSlot.kind == Abi.FUNCTION
              && mainSlot.formalArity == 1 && "M0.fn0".equals(mainSlot.name),
          "mainSlot=" + (mainSlot == null ? "null" : mainSlot.kind + "/" + mainSlot.name));
      // The kept USE edge filled synchronously: Main's slot holds the
      // built constructor, shared by identity with M0's own slot.
      Object[] mainSlots = fastSlotArray(linker, "Main");
      Object[] m0Slots = fastSlotArray(linker, "M0");
      check("granular.use-fills-sync",
          mainSlots.length == 1 && mainSlots[0] instanceof Con,
          "main=" + Arrays.toString(mainSlots));
      check("granular.use-shares-identity",
          mainSlots.length == 1 && m0Slots.length == 2 && mainSlots[0] == m0Slots[0],
          "main=" + Arrays.toString(mainSlots) + " m0=" + Arrays.toString(m0Slots));
      // M0's cross-module CAF slot already holds the canonical demand
      // cell while M5 stays deferred.
      Object cafSlot = m0Slots.length == 2 ? m0Slots[1] : null;
      String rk = Linker.cafKey("M5", Json.render(m5CafId()));
      check("granular.caf-is-canonical-cell",
          cafSlot instanceof Thunk && CafRegistry.lookup(rk) == cafSlot,
          "slot=" + (cafSlot == null ? "null" : cafSlot.getClass().getSimpleName()));
    } finally {
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
      CafBootstrap.resetForTest();
    }
  }

  /**
   * Demand hop: entering {@code Main} runs {@code M0.fn0}, crosses the
   * intra-SCC proxy into {@code M1} (materializing only {@code {M1}}),
   * re-enters {@code M0.fn1} directly with zero new proxy, and returns
   * the exact constant. The fill-once bitset keeps earlier waves filled.
   */
  private static void demandHopIsModuleGranular() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    validatingLink(files, legacyBox);
    byte[] image = legacyBox[0].emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker[] fastBox = new Linker[1];
    fastLink(wiredFiles, fastBox);
    Linker fast = fastBox[0];
    Info m0Proxy = fast.debugImportInfo("M0", 0);
    Info mainEntry = fast.debugImportInfo("Main", 0);
    check("hop.main-direct", mainEntry != null && mainEntry.kind == Abi.FUNCTION,
        "mainEntry=" + (mainEntry == null ? "null" : mainEntry.kind + "/" + mainEntry.name));
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    int status = mainEntry == null ? -1 : mainEntry.code.run(mainEntry.label, fiber);
    check("hop.returns-exact", status == CONST_FN, "status=" + status);
    check("hop.defines-only-m1",
        fast.definedShards().equals(Set.of("Main", "M0", "M1")),
        "defined=" + fast.definedShards());
    check("hop.leaves-rest-deferred",
        fast.deferredShards().equals(without("Main", "M0", "M1")),
        "deferred=" + fast.deferredShards());
    Info patched = fast.debugImportInfo("M0", 0);
    check("hop.patches-intra-scc-proxy",
        patched != m0Proxy && patched != null && patched.kind == Abi.FUNCTION,
        "patched=" + (patched == null ? "null" : patched.kind + "/" + patched.name));
    // M1's re-entry into M0 resolved directly (M0 was already defined):
    // no proxy was ever allocated for that slot.
    Info m1Back = fast.debugImportInfo("M1", 0);
    check("hop.back-edge-direct",
        m1Back != null && m1Back.kind == Abi.FUNCTION,
        "m1Back=" + (m1Back == null ? "null" : m1Back.kind + "/" + m1Back.name));
    // One proxy patched away, one installed (M1 -> M2): still two.
    check("hop.proxy-count-stable", fast.debugLazyProxyCount() == 2,
        "proxies=" + fast.debugLazyProxyCount());
    // Wave 1 did not refill Wave 0's modules, and M1 is now filled too.
    boolean[] filled = fastFilledBits(fast);
    check("hop.fill-once",
        filled[filledIndex(fast, "Main")] && filled[filledIndex(fast, "M0")]
            && filled[filledIndex(fast, "M1")] && !filled[filledIndex(fast, "M2")],
        "filled=" + Arrays.toString(filled));
    // The same-SCC deferred-then-materialized M0.fn0 is now a published
    // $direct: the demand hook back-filled it when M1's wave committed.
    check("hop.direct-published",
        ImportBootstrap.lookup("main", "M0", "fn0") != null, "M0.fn0 still missing");
  }

  /**
   * Intra-SCC deferred CAF identity ({@code INV-RTS-003}): forcing
   * {@code M5.sharedCaf} through {@code M0}'s slot materializes only
   * {@code M5}, evaluates the body once, and the owner's own-CAF slot is
   * the identical cell.
   */
  private static void intraSccDeferredCafIdentity() throws Exception {
    Map<String, byte[]> files = programFiles();
    Linker[] legacyBox = new Linker[1];
    validatingLink(files, legacyBox);
    byte[] image = legacyBox[0].emitWiredImage();
    Map<String, byte[]> wiredFiles = new HashMap<>(files);
    wiredFiles.put(WiredImage.ENTRY, image);
    Linker linker = new Linker(wiredFiles);
    CafRegistry.RUNTIME.resetForTest();
    ImportBootstrap.resetForTests();
    LinkerCondyBootstrap.resetForTest();
    try {
      linker.linkRoot(packagedRootId(), "Main", 1, List.of(), List.of("lifted"));
      Object[] m0Slots = fastSlotArray(linker, "M0");
      Object cafSlot = m0Slots.length == 2 ? m0Slots[1] : null;
      check("caf.slot-is-thunk", cafSlot instanceof Thunk,
          "slot=" + (cafSlot == null ? "null" : cafSlot.getClass().getSimpleName()));
      check("caf.m5-deferred",
          linker.deferredShards().equals(without("Main", "M0")),
          "deferred=" + linker.deferredShards());
      Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      Thunk cell = (Thunk) cafSlot;
      int status = cell.info.code.run(cell.info.label, fiber);
      check("caf.force-runs", status == Abi.DONE, "status=" + status);
      check("caf.materializes-only-m5",
          linker.definedShards().equals(Set.of("Main", "M0", "M5")),
          "defined=" + linker.definedShards());
      Object[] m5Slots = fastSlotArray(linker, "M5");
      check("caf.shares-identity",
          m5Slots.length == 1 && m5Slots[0] == cafSlot,
          "m5=" + Arrays.toString(m5Slots));
      int evals = moduleCode(linker, "M5").getClass().getField("EVALS").getInt(null);
      check("caf.evaluates-once", evals == 1, "evals=" + evals);
    } finally {
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
      CafBootstrap.resetForTest();
    }
  }

  /**
   * An {@link ImportBootstrap} target in the same SCC as a Wave-0 module
   * but deferred out of Wave 0 demand-materializes exactly its own wave
   * on the first {@code $direct} touch.
   */
  private static void intraSccDeferredDirectCall() throws Exception {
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
    check("direct.wave0-defers-m6",
        fast.deferredShards().equals(without("Main", "M0")),
        "deferred=" + fast.deferredShards());
    check("direct.miss-before",
        ImportBootstrap.lookup("main", "M6", "exportedFn") == null, "already registered");
    CallSite site = ImportBootstrap.bootstrap(MethodHandles.lookup(), "exportedFn",
        MethodType.methodType(int.class, Fiber.class), "main", "M6", "exportedFn", 1);
    check("direct.miss-mutable", site instanceof java.lang.invoke.MutableCallSite,
        "site=" + site.getClass().getSimpleName());
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    int status;
    try {
      status = (int) site.getTarget().invoke(fiber);
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      throw new Exception(t);
    }
    check("direct.demand-runs", status == EXPORT_CONST, "status=" + status);
    check("direct.demand-registers",
        ImportBootstrap.lookup("main", "M6", "exportedFn") != null, "still missing");
    check("direct.defines-only-m6",
        fast.definedShards().equals(Set.of("Main", "M0", "M6")),
        "defined=" + fast.definedShards());
    check("direct.leaves-rest-deferred",
        fast.deferredShards().equals(without("Main", "M0", "M6")),
        "deferred=" + fast.deferredShards());
  }

  /**
   * Real packaged jar measurement: validating-link the packaged program,
   * emit the v4 wired image, fast-relink it, and print planned modules
   * vs Wave-0 defined modules. Skips cleanly when the jar is absent.
   */
  private static void packagedJarMeasurement() throws Exception {
    java.nio.file.Path jar = java.nio.file.Path.of("/tmp/w34w-prog-json.jar");
    if (!java.nio.file.Files.isRegularFile(jar)) {
      System.out.println("skip jar.measurement: /tmp/w34w-prog-json.jar absent");
      return;
    }
    byte[] entryBytes;
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      java.util.jar.JarEntry e = jf.getJarEntry("META-INF/ghcjvm/entry.json");
      if (e == null) {
        check("jar.measurement", false, "no META-INF/ghcjvm/entry.json");
        return;
      }
      try (java.io.InputStream in = jf.getInputStream(e)) {
        entryBytes = in.readAllBytes();
      }
    }
    // Reader tolerance (mirrors JarMain): the frozen fixture form is
    // canonical bytes plus a trailing LF; strip trailing ASCII whitespace
    // before the strict parse.
    int end = entryBytes.length;
    while (end > 0
        && (entryBytes[end - 1] == ' ' || entryBytes[end - 1] == '\t'
            || entryBytes[end - 1] == '\n' || entryBytes[end - 1] == '\r')) {
      end--;
    }
    Object parsedEntry =
        Json.parse(java.util.Arrays.copyOf(entryBytes, end), Json.MAX_MANIFEST_DEPTH);
    String declaringModule =
        (String) Json.obj(parsedEntry, "entry file").get("declaring_module");
    @SuppressWarnings("unchecked")
    Map<String, Object> rootId =
        new java.util.LinkedHashMap<>((Map<String, Object>) Json.obj(parsedEntry, "entry file")
            .get("entry"));
    int planned;
    int wave0;
    try (Main.LazyJar lazy = Main.LazyJar.scan(jar.toString())) {
      Linker validating = new Linker(lazy);
      CafRegistry.RUNTIME.resetForTest();
      ImportBootstrap.resetForTests();
      LinkerCondyBootstrap.resetForTest();
      try {
        validating.linkRoot(rootId, declaringModule, 1, List.of(), List.of("lifted"));
      } finally {
        CafRegistry.RUNTIME.resetForTest();
      }
      byte[] image = validating.emitWiredImage();
      WiredImage.Image parsed = WiredImage.parse(image);
      planned = parsed.modules().size();
      // Stage a fast-link jar: the original plus the freshly emitted
      // wired image, so the fast link reads everything (17 MB manifests
      // included) through the lazy jar path instead of slurping rows
      // into one heap map.
      java.nio.file.Path staged = stageWiredJar(jar, image);
      try (Main.LazyJar lazyFast = Main.LazyJar.scan(staged.toString())) {
        Linker fast = new Linker(lazyFast);
        CafRegistry.RUNTIME.resetForTest();
        ImportBootstrap.resetForTests();
        LinkerCondyBootstrap.resetForTest();
        try {
          fast.linkRoot(rootId, declaringModule, 1, List.of(), List.of("lifted"));
        } finally {
          CafRegistry.RUNTIME.resetForTest();
        }
        check("jar.fast-engaged", fast.fastPathEngagedForTest(),
            "fell back to validating link");
        wave0 = fast.definedShards().size();
        System.out.println(
            "jar.measurement: plannedModules=" + planned + " wave0DefinedModules=" + wave0);
        java.nio.file.Files.deleteIfExists(staged);
      }
    }
    check("jar.measured", planned > 0 && wave0 > 0 && wave0 <= planned,
        "planned=" + planned + " wave0=" + wave0);
  }

  /**
   * Copy a packaged jar to a temp file with the wired image added, so a
   * fast relink can read through the lazy jar path. Streams entry by
   * entry; the caller deletes the staged file.
   */
  private static java.nio.file.Path stageWiredJar(java.nio.file.Path source, byte[] image)
      throws Exception {
    java.nio.file.Path staged =
        java.nio.file.Files.createTempFile("wave33g-wired-", ".jar");
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(source.toFile());
        JarOutputStream out =
            new JarOutputStream(java.nio.file.Files.newOutputStream(staged))) {
      var entries = jf.entries();
      byte[] buf = new byte[1 << 16];
      while (entries.hasMoreElements()) {
        var e = entries.nextElement();
        if (e.isDirectory()) {
          continue;
        }
        out.putNextEntry(new JarEntry(e.getName()));
        try (java.io.InputStream in = jf.getInputStream(e)) {
          int n;
          while ((n = in.read(buf)) >= 0) {
            out.write(buf, 0, n);
          }
        }
        out.closeEntry();
      }
      out.putNextEntry(new JarEntry(WiredImage.ENTRY));
      out.write(image);
      out.closeEntry();
    }
    return staged;
  }

  public static void main(String[] args) throws Exception {
    String savedFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      waveZeroIsModuleGranular();
      demandHopIsModuleGranular();
      intraSccDeferredCafIdentity();
      intraSccDeferredDirectCall();
      packagedJarMeasurement();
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
    }
    System.out.println(
        "Wave33GIntraSccModuleWaveCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
