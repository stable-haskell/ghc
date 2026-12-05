// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.net.URL;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS linker and loader
 * (link, load, verify) plus the import/condy bootstrap, IPE, keep-alive,
 * and kill-thread seams inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface ({@code Linker}, {@code Loader},
 * {@code LinkerCondyBootstrap}, {@code ImportBootstrap}, {@code IpeOps},
 * {@code IpeRegistry}, {@code KeepAlive}, {@code KillThreadOps}):
 * every cold refusal/diagnostic string concatenation moves out of the
 * per-touch entries into small cold builders (messages byte-identical),
 * the scalar and unboxed fallback {@code MethodType}s build
 * programmatically from the lane counts (same nine shapes, same names),
 * the {@code invokeDirect*} names resolve from constants, the {@code
 * resLanesOf} result-bank triples are shared constants, the per-fallback
 * {@code List} temporaries are gone, the IPE hit leg splits into a
 * gates-only entry plus the image writer and cell installer, the
 * verified-set key builds once, the companion index drops its lambda,
 * and the per-class namespace gate compares without allocating.
 * VarHandle/JMM ordering (F-A2 install order, IPE-D1 carry), the exact
 * {@link Loader#check} accept/refuse behavior, {@code KeepAlive} and
 * {@code KillThread} semantics, and INV-STACK-001..005 are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every hot
 *   per-touch entry in the owned classes is {@code <= 325} bytes of
 *   bytecode with zero {@code invokedynamic} string concats), the
 *   source-shape pins in the triad (cold builders present, no concat in
 *   hot entries, allocation cuts present, scope frozen to the owned
 *   files, zero new flags, no benchmark literals);</li>
 *   <li>positive (+): condy value-hit and demand-hook materialization,
 *   import registry miss, mutable-site linkage for all ten scalar lane
 *   shapes, fallback resolve refusal, unboxed fallback shape linkage,
 *   IPE miss legs (buffer untouched), planted-class verify/load through
 *   the rewritten entries;</li>
 *   <li>negative (-): null/malformed/unregistered/arity/shape/carrier
 *   sites, condy miss/wrong-type/bad-type, IPE null key, loader
 *   no-class/foreign-namespace/{@code <clinit>} bytes, and kill-thread
 *   null-sender refusals fail closed with the exact pre-B3 refusal
 *   classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose: synthetic units, modules, symbols, and descriptors
 * only, no workload identity. No leg reads flags or measures allocation,
 * so every verdict is identical in every ambient mode (default, {@code
 * -Xint}, compact headers, {@code -Dghcjvm.allowUserFfi=true}).
 * Harness protocol: {@code ok b3-<name>} per leg; any failure prints
 * {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx1g -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsLinkerLoaderB3Check}. Exit nonzero
 * on failure.
 */
public final class PerfRtsLinkerLoaderB3Check {
  private PerfRtsLinkerLoaderB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure), "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesMsg(
      String name, Class<? extends Throwable> type, String cause, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure)
          && failure.getMessage() != null && failure.getMessage().contains(cause),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesExact(
      String name, Class<? extends Throwable> type, String message, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure) && message.equals(failure.getMessage()),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  // --- Regression: real-.class C2 budget oracle. ---

  /**
   * Hot per-touch entries: gates, link, resolve, verify, and fill paths
   * that must stay on the C2 {@code FreqInlineSize} fast path ({@code <=
   * 325} bytes, zero {@code invokedynamic}). Keyed {@code
   * Simple#name/arity} (overloads differ by arity everywhere they share
   * a name). Cold refusal builders, registry-key materialization ({@code
   * key}, {@code verifiedKey}, {@code cafKey}, {@code
   * codeSingletonSymbol}), class-load initializers, lambdas, and the
   * link-time planners/verifiers/descriptor tables are not hot entries:
   * they still satisfy no-new-shape discipline via the triad's scope
   * pins, and their behavior is pinned by the retained checks.
   */
  private static final Set<String> HOT_ZERO = Set.of(
      "IpeOps#lookup/2",
      "IpeOps#writeHitImage/5",
      "IpeOps#installCells/10",
      "IpeOps#carriedCells/3",
      "IpeOps#absoluteAddress/1",
      "IpeOps#publishThunkPapIpe/4",
      "IpeRegistry#lookup/1",
      "IpeRegistry#publish/9",
      "ImportBootstrap#bootstrap/7",
      "ImportBootstrap#bootstrapUnboxed/7",
      "ImportBootstrap#resolve/5",
      "ImportBootstrap#resolveUnboxedDirect/7",
      "ImportBootstrap#lanesOf/1",
      "ImportBootstrap#siteLanes/1",
      "ImportBootstrap#invokeDirectName/2",
      "ImportBootstrap#fallbackHandle/6",
      "ImportBootstrap#fallbackShapeIndex/2",
      "ImportBootstrap#fallbackUnboxedHandle/9",
      "ImportBootstrap#boundUnboxedTrampoline/5",
      "ImportBootstrap#lookup/3",
      "ImportBootstrap#lookupWithDemand/3",
      "ImportBootstrap#relinked/6",
      "ImportBootstrap#checkSiteType/1",
      "ImportBootstrap#checkSiteTypeUnboxed/1",
      "ImportBootstrap#trampoline/4",
      "ImportBootstrap#bindFallback/7",
      "ImportBootstrap#freeze/2",
      "ImportBootstrap#register/4",
      "ImportBootstrap#resetForTests/0",
      "ImportBootstrap#setDemandMaterializer/1",
      "ImportBootstrap#clearDemandMaterializer/0",
      "LinkerCondyBootstrap#bootstrap/6",
      "LinkerCondyBootstrap#publish/2",
      "LinkerCondyBootstrap#publishInfo/2",
      "LinkerCondyBootstrap#runDemandHook/1",
      "LinkerCondyBootstrap#setDemandMaterializer/1",
      "LinkerCondyBootstrap#clearDemandMaterializer/0",
      "LinkerCondyBootstrap#isEnabled/0",
      "Loader#verify/2",
      "Loader#load/2",
      "Loader#underPrefix/2",
      "Loader#allowed/3",
      "Loader#hostAllowed/2",
      "Loader#hostDescriptor/2",
      "Loader#hostClassDesc/2",
      "Loader#descriptor/3",
      "Loader#descriptorCached/4",
      "Loader#companionsOf/1",
      "Loader#loadCompanions/1",
      "Loader#findClass/1",
      "Loader#resetCheckCallsForTests/0",
      "Loader#checkCallsForTests/0",
      "Linker#parseWord/1",
      "Linker#resolveUserLabel/2",
      "Linker#checkFastSlot/4",
      "Linker#requireTableIndex/3",
      "Linker#fastInfoAt/3",
      "Linker#functionValue/4",
      "Linker#materializeWaveByIndex/1",
      "Linker#cafCell/4",
      "Linker#cafCell/5",
      "Linker#enterLazyImport/4",
      "Linker#lazyImportProxy/4",
      "Linker#lazyCafCell/6",
      "Linker#enterLazyCaf/5",
      "Linker#lazyFuncProxy/5",
      "Linker#findEntry/2",
      "Linker#ownerInfo/4",
      "Linker#closureFunctionValue/3",
      "Linker#closureCafResident/5",
      "Linker#labelValue/3",
      "Linker#checkEntryShape/6",
      "Linker#patchLazyProxies/1",
      "Linker#link/5",
      "Linker#resolvedImportTarget/1",
      "Linker#loadModuleClass/2",
      "Linker#linkTrainTopHandlerRoot/0",
      "Linker#verifyWiredRow/3",
      "Linker#cafSlot/5",
      "Linker#addrValue/1",
      "Linker#ingestManifest/2",
      "Linker#fetchManifest/1",
      "Linker#emitFastStaticDefs/1",
      "Linker#fastStaticArg/2",
      "KeepAlive#apply/3",
      "KeepAlive#run/2",
      "KeepAlive#info/1",
      "KillThreadOps#killThread/3",
      "KillThreadOps#canResumeInline/1",
      "KillThreadOps#canonicalTarget/1",
      "KillThreadOps#killCrossScheduler/4");

  private static final List<String> OWNED_CLASSES = List.of(
      "Linker",
      "Loader",
      "LinkerCondyBootstrap",
      "ImportBootstrap",
      "IpeOps",
      "IpeRegistry",
      "KeepAlive",
      "KillThreadOps",
      "Linker$LazyImportCode",
      "Linker$LazyCafCode");

  /** Hot per-touch entries of the two lazy proxy codes (same budget). */
  private static final Set<String> HOT_ZERO_NESTED = Set.of(
      "Linker$LazyImportCode#run/2",
      "Linker$LazyImportCode#info/1",
      "Linker$LazyImportCode#bind/1",
      "Linker$LazyImportCode#noteResolved/2",
      "Linker$LazyImportCode#resolvedInfo/0",
      "Linker$LazyCafCode#run/2",
      "Linker$LazyCafCode#info/1",
      "Linker$LazyCafCode#bind/1");

  private static Path classFile(String simple) throws Exception {
    URL base = PerfRtsLinkerLoaderB3Check.class.getResource("KeepAlive.class");
    if (base == null || !"file".equals(base.getProtocol())) {
      throw new AssertionError("cannot locate real .class files (need file: cp, got " + base + ")");
    }
    Path dir = Path.of(base.toURI()).getParent();
    return dir.resolve(simple + ".class");
  }

  private static void sizeOracle() throws Exception {
    Map<String, List<String>> over = new HashMap<>();
    Map<String, List<String>> hotIndy = new HashMap<>();
    Set<String> observed = new HashSet<>();
    for (String simple : OWNED_CLASSES) {
      Set<String> hot = simple.contains("$") ? HOT_ZERO_NESTED : HOT_ZERO;
      String owner = simple.contains("$") ? simple.substring(0, simple.indexOf('$')) : simple;
      ClassModel cm = ClassFile.of().parse(classFile(simple));
      for (MethodModel mm : cm.methods()) {
        if (mm.code().isEmpty()) {
          continue;
        }
        String name = mm.methodName().stringValue();
        if (name.equals("<clinit>") || name.equals("<init>")) {
          continue;
        }
        final int[] size = {0};
        final int[] indy = {0};
        mm.code().ifPresent((CodeModel code) -> {
          for (CodeElement e : code.elementList()) {
            if (e instanceof Instruction ic) {
              size[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                indy[0]++;
              }
            }
          }
        });
        int arity = mm.methodTypeSymbol().parameterCount();
        String key = simple + "#" + name + "/" + arity;
        if (!hot.contains(key)) {
          continue;
        }
        observed.add(key);
        if (size[0] > 325) {
          over.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + "=" + size[0]);
        }
        if (indy[0] != 0) {
          hotIndy.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + " indy=" + indy[0]);
        }
      }
    }
    Set<String> missing = new HashSet<>(HOT_ZERO);
    missing.addAll(HOT_ZERO_NESTED);
    missing.removeAll(observed);
    check("budget-hot-coverage", missing.isEmpty(), missing.toString());
    check("budget-hot-within-325B", over.isEmpty(), over.toString());
    check("budget-hot-zero-indy", hotIndy.isEmpty(), hotIndy.toString());
  }

  // --- Positive (+): condy legs. ---

  private static void condyValueHit() {
    LinkerCondyBootstrap.resetForTest();
    try {
      Object value = new Object();
      LinkerCondyBootstrap.publish("b3sym", value);
      Object got;
      try {
        got = LinkerCondyBootstrap.bootstrap(
            MethodHandles.lookup(), "b3n", Object.class, "b3u", "b3m", "b3sym");
      } catch (BootstrapMethodError e) {
        check("condy-value-hit", false, "threw " + e);
        return;
      }
      check("condy-value-hit", got == value, "identity changed");
      check("condy-value-published", LinkerCondyBootstrap.publishedValueForTest("b3sym") == value,
          "seam changed");
    } finally {
      LinkerCondyBootstrap.resetForTest();
    }
  }

  private static void condyDemandHook() {
    LinkerCondyBootstrap.resetForTest();
    Object value = new Object();
    LinkerCondyBootstrap.setDemandMaterializer(owner -> {
      LinkerCondyBootstrap.publish("b3dem", value);
      return true;
    });
    try {
      Object got;
      try {
        got = LinkerCondyBootstrap.bootstrap(
            MethodHandles.lookup(), "b3n", Object.class, "b3u", "b3m", "b3dem");
      } catch (BootstrapMethodError e) {
        check("condy-demand-hook", false, "threw " + e);
        return;
      }
      check("condy-demand-hook", got == value, "hook materialization missed");
    } finally {
      LinkerCondyBootstrap.clearDemandMaterializer();
      LinkerCondyBootstrap.resetForTest();
    }
  }

  // --- Positive (+): import legs. ---

  private static MethodType scalarType(int words, int refs) {
    Class<?>[] params = new Class<?>[1 + words + refs];
    params[0] = Fiber.class;
    java.util.Arrays.fill(params, 1, 1 + words, long.class);
    java.util.Arrays.fill(params, 1 + words, params.length, Object.class);
    return MethodType.methodType(int.class, params);
  }

  private static void importLookupMiss() {
    ImportBootstrap.resetForTests();
    try {
      check("import-lookup-miss",
          ImportBootstrap.lookup("b3u", "b3m", "b3nosuch") == null, "unexpected registration");
    } finally {
      ImportBootstrap.resetForTests();
    }
  }

  private static void importBootstrapMutable() {
    ImportBootstrap.resetForTests();
    try {
      java.lang.invoke.CallSite site;
      try {
        site = ImportBootstrap.bootstrap(
            MethodHandles.lookup(), "b3n", scalarType(1, 1), "b3u", "b3m", "b3s11", 2);
      } catch (Throwable t) {
        check("import-bootstrap-mutable", false, "threw " + t);
        return;
      }
      check("import-bootstrap-mutable",
          site instanceof java.lang.invoke.MutableCallSite, "expected mutable, got " + site);
    } finally {
      ImportBootstrap.resetForTests();
    }
  }

  /** All ten scalar lane shapes link a mutable site (pins the name table). */
  private static void importFallbackShapes() {
    ImportBootstrap.resetForTests();
    int[][] shapes = {{0, 0}, {1, 0}, {2, 0}, {3, 0}, {0, 1}, {0, 2}, {0, 3},
        {1, 1}, {2, 1}, {1, 2}};
    try {
      for (int[] shape : shapes) {
        int words = shape[0];
        int refs = shape[1];
        java.lang.invoke.CallSite site;
        try {
          site = ImportBootstrap.bootstrap(MethodHandles.lookup(), "b3n",
              scalarType(words, refs), "b3u", "b3m", "b3s" + words + refs, words + refs);
        } catch (Throwable t) {
          check("import-fallback-shapes", false,
              "shape " + words + "/" + refs + " threw " + t);
          return;
        }
        if (!(site instanceof java.lang.invoke.MutableCallSite)) {
          check("import-fallback-shapes", false,
              "shape " + words + "/" + refs + " not mutable: " + site);
          return;
        }
      }
      check("import-fallback-shapes", true);
    } finally {
      ImportBootstrap.resetForTests();
    }
  }

  private static void importResolveUnregistered() {
    ImportBootstrap.resetForTests();
    try {
      java.lang.invoke.CallSite site = ImportBootstrap.bootstrap(
          MethodHandles.lookup(), "b3n", scalarType(0, 0), "b3u", "b3m", "b3never", 0);
      try {
        site.getTarget().invoke((Fiber) null);
        check("import-resolve-unregistered", false, "admitted");
      } catch (IllegalStateException expected) {
        check("import-resolve-unregistered",
            expected.getMessage() != null && expected.getMessage().contains("is not registered"),
            "threw " + expected);
      }
    } catch (Throwable t) {
      check("import-resolve-unregistered", false, "link threw " + t);
    } finally {
      ImportBootstrap.resetForTests();
    }
  }

  private static void importUnboxedFallbackShape() {
    ImportBootstrap.resetForTests();
    try {
      MethodType type = MethodType.methodType(UnboxedRet.RetWW.class, Fiber.class, long.class);
      java.lang.invoke.CallSite site;
      try {
        site = ImportBootstrap.bootstrapUnboxed(
            MethodHandles.lookup(), "b3n", type, "b3u", "b3m", "b3uw10", 1);
      } catch (Throwable t) {
        check("import-unboxed-fallback-shape", false, "threw " + t);
        return;
      }
      check("import-unboxed-fallback-shape",
          site instanceof java.lang.invoke.MutableCallSite, "expected mutable, got " + site);
    } finally {
      ImportBootstrap.resetForTests();
    }
  }

  // --- Positive (+): IPE legs. ---

  private static void ipeMissFalse() {
    // A pure-profile key resolves to no image: miss before any buffer use.
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      boolean hit = IpeOps.lookup(Addr.pure(16), outBuf);
      check("ipe-miss-false", !hit, "unexpected hit");
    }
  }

  private static void ipeMissUntouched() {
    // A miss leaves the out buffer byte-identical (no validation either).
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      for (int i = 0; i < IpeOps.ENT_BYTES; i++) {
        out.setByte(i, (byte) (0xA0 + i));
      }
      byte[] before = new byte[IpeOps.ENT_BYTES];
      for (int i = 0; i < IpeOps.ENT_BYTES; i++) {
        before[i] = out.getByte(i);
      }
      Addr outBuf = out.addr(0);
      boolean hit = IpeOps.lookup(Addr.pure(16), outBuf);
      boolean same = !hit;
      for (int i = 0; i < IpeOps.ENT_BYTES && same; i++) {
        same = out.getByte(i) == before[i];
      }
      check("ipe-miss-untouched", same, "buffer changed on miss");
    }
  }

  // --- Positive (+): loader legs. ---

  /** Minimal generated module: abstract, extends Code, no members. */
  private static byte[] minimalModule(String internal) {
    ClassDesc self = ClassDesc.of(internal.replace('/', '.'));
    return ClassFile.of().build(self, cb -> {
      cb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
      cb.withFlags(ClassFile.ACC_ABSTRACT);
    });
  }

  /** Minimal generated module carrying a {@code <clinit>} (must refuse). */
  private static byte[] clinitModule(String internal) {
    ClassDesc self = ClassDesc.of(internal.replace('/', '.'));
    return ClassFile.of().build(self, cb -> {
      cb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
      cb.withFlags(ClassFile.ACC_ABSTRACT);
      cb.withMethod("<clinit>", MethodTypeDesc.ofDescriptor("()V"),
          ClassFile.ACC_STATIC,
          mb -> mb.withCode(cob -> cob.return_()));
    });
  }

  private static void loaderPlantedVerify() {
    byte[] bytes = minimalModule("hs/b3/M");
    Loader loader = new Loader(Map.of("hs/b3/M", bytes));
    try {
      loader.verify("hs/b3/M", "hs/b3/M");
    } catch (Loader.Rejected r) {
      check("loader-planted-verify", false, "refused: " + r.getMessage());
      return;
    }
    check("loader-planted-verify", true);
  }

  private static void loaderPlantedLoad() {
    byte[] bytes = minimalModule("hs/b3/M");
    Loader loader = new Loader(Map.of("hs/b3/M", bytes));
    Class<?> defined;
    try {
      defined = loader.load("hs/b3/M", "hs/b3/M");
    } catch (Loader.Rejected r) {
      check("loader-planted-load", false, "refused: " + r.getMessage());
      return;
    }
    check("loader-planted-load", defined != null && defined.getName().equals("hs.b3.M"),
        "defined " + defined);
  }

  // --- Negative (-): condy refusals. ---

  private static void negativeCondy() {
    LinkerCondyBootstrap.resetForTest();
    try {
      refusesExact("neg-condy-miss", BootstrapMethodError.class,
          "LinkerCondyBootstrap: no settled immutable for b3u.b3m.b3miss",
          () -> LinkerCondyBootstrap.bootstrap(
              MethodHandles.lookup(), "b3n", Object.class, "b3u", "b3m", "b3miss"));
      LinkerCondyBootstrap.publish("b3wt", "b3value");
      refusesExact("neg-condy-wrong-type", BootstrapMethodError.class,
          "LinkerCondyBootstrap: settled immutable for b3u.b3m.b3wt is not a ghcjvm.rts.Con",
          () -> LinkerCondyBootstrap.bootstrap(
              MethodHandles.lookup(), "b3n", Con.class, "b3u", "b3m", "b3wt"));
      refusesMsg("neg-condy-bad-type", BootstrapMethodError.class,
          "condy type must be one of",
          () -> LinkerCondyBootstrap.bootstrap(
              MethodHandles.lookup(), "b3n", String.class, "b3u", "b3m", "b3wt"));
    } finally {
      LinkerCondyBootstrap.resetForTest();
    }
  }

  // --- Negative (-): import refusals. ---

  private static void negativeImport() {
    ImportBootstrap.resetForTests();
    try {
      refusesExact("neg-import-malformed-null-unit", IllegalArgumentException.class,
          "REFUSED: malformed ImportBootstrap site",
          () -> ImportBootstrap.bootstrap(
              MethodHandles.lookup(), "b3n", scalarType(0, 0), null, "b3m", "b3s", 0));
      refusesExact("neg-import-malformed-lead-fiber", IllegalArgumentException.class,
          "REFUSED: ImportBootstrap site must lead with Fiber",
          () -> ImportBootstrap.bootstrap(MethodHandles.lookup(), "b3n",
              MethodType.methodType(int.class, Object.class), "b3u", "b3m", "b3s", 1));
      refusesExact("neg-import-arity", LinkageError.class,
          "REFUSED: ImportBootstrap $unboxed arity mismatch for b3u.b3m.b3s: expected 1 but got 5",
          () -> ImportBootstrap.bootstrapUnboxed(MethodHandles.lookup(), "b3n",
              MethodType.methodType(UnboxedRet.RetWW.class, Fiber.class, long.class),
              "b3u", "b3m", "b3s", 5));
      refusesExact("neg-import-noshape", LinkageError.class,
          "REFUSED: ImportBootstrap site has no scalar shape for 4 words, 0 refs",
          () -> ImportBootstrap.bootstrap(MethodHandles.lookup(), "b3n",
              scalarType(4, 0), "b3u", "b3m", "b3s", 4));
      refusesExact("neg-import-nocarrier", IllegalArgumentException.class,
          "REFUSED: ImportBootstrap $unboxed site needs an UnboxedRet carrier return",
          () -> ImportBootstrap.bootstrapUnboxed(MethodHandles.lookup(), "b3n",
              MethodType.methodType(Object.class, Fiber.class), "b3u", "b3m", "b3s", 0));
      refusesExact("neg-import-unboxed-noshape", LinkageError.class,
          "REFUSED: ImportBootstrap has no $unboxed shape for b3u.b3m.b3s (4 words, 0 refs)",
          () -> ImportBootstrap.bootstrapUnboxed(MethodHandles.lookup(), "b3n",
              MethodType.methodType(UnboxedRet.RetWWWW.class, Fiber.class,
                  long.class, long.class, long.class, long.class),
              "b3u", "b3m", "b3s", 4));
      try {
        java.lang.invoke.CallSite site = ImportBootstrap.bootstrap(
            MethodHandles.lookup(), "b3n", scalarType(0, 0), "b3u", "b3m", "b3gone", 0);
        refusesExact("neg-import-unregistered", IllegalStateException.class,
            "REFUSED: ImportBootstrap b3u.b3m.b3gone is not registered"
                + " (target module links after the caller, or never)",
            () -> {
              try {
                site.getTarget().invoke((Fiber) null);
              } catch (RuntimeException | Error e) {
                throw e;
              } catch (Throwable t) {
                throw new AssertionError(t);
              }
            });
      } catch (Throwable t) {
        check("neg-import-unregistered", false, "link threw " + t);
      }
    } finally {
      ImportBootstrap.resetForTests();
    }
  }

  // --- Negative (-): IPE, loader, and kill-thread refusals. ---

  private static void negativeIpe() {
    refusesExact("neg-ipe-null-key", NullPointerException.class, "null IPE key",
        () -> IpeOps.lookup(null, null));
  }

  private static void negativeLoader() {
    Loader empty = new Loader(Map.of());
    refusesExact("neg-loader-noclass", Loader.Rejected.class, "no class no/such",
        () -> empty.verify("no/such", "no/such"));
    byte[] bytes = minimalModule("hs/b3/M");
    Loader loader = new Loader(Map.of("hs/b3/M", bytes));
    refusesExact("neg-loader-namespace", Loader.Rejected.class,
        "hs/b3/M: outside unit/module namespace hs/other",
        () -> loader.verify("hs/b3/M", "hs/other"));
    byte[] clinit = clinitModule("hs/b3/C");
    refusesExact("neg-loader-clinit", Loader.Rejected.class, "hs/b3/C: has a <clinit>",
        () -> Loader.check("hs/b3/C", "hs/b3/C", clinit));
  }

  private static void negativeKillThread() {
    refusesExact("neg-killthread-null-sender", NullPointerException.class,
        "killThread#: sender fiber",
        () -> KillThreadOps.killThread(null, new Object(), new Object()));
  }

  // --- Harness entry. ---

  private static void runPinned() throws Exception {
    sizeOracle();
    condyValueHit();
    condyDemandHook();
    importLookupMiss();
    importBootstrapMutable();
    importFallbackShapes();
    importResolveUnregistered();
    importUnboxedFallbackShape();
    ipeMissFalse();
    ipeMissUntouched();
    loaderPlantedVerify();
    loaderPlantedLoad();
    negativeCondy();
    negativeImport();
    negativeIpe();
    negativeLoader();
    negativeKillThread();
  }

  static int run() throws Exception {
    runPinned();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("b3-linkerloader checks " + passed);
  }
}
