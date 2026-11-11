// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HeapClosureOps;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.MallocOps;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.ThreadId;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.FieldModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Wave 7-1 checks: full boot-module refresh plus {@code ThreadId}
 * inlined/lazy fast paths.
 *
 * <ol>
 *   <li>Boot refresh: resolves the install {@code baseDocs}, parses and
 *       agrees them, and runs the driver's own refresh path ({@link
 *       UpstreamTestsuiteBatchDriver#compileIntoCacheParallel} over every
 *       module outside {@link UpstreamTestsuiteBatchDriver#DO_NOT_REFRESH_BOOT_MODULES})
 *       timed, then recompiles a program using {@code Base}, {@code Classes},
 *       {@code Enum}, {@code Word}, {@code Data.Foldable} and {@code Conc.Sync}
 *       and asserts the emitted {@code Base}/{@code Classes} classes carry
 *       modern Wave 1-6 sharded {@code runRange$} methods and flat-thunk
 *       lanes (absent from the stale Oct-28 bytecode) and the emitted
 *       {@code Conc.Sync} class carries the direct {@code ThreadObserveOps}
 *       calls.
 *   <li>{@code ThreadObserveOps.unwrapEvaluatedThreadId} unwraps evaluated
 *       {@code Thunk} indirections (1-hop and multi-hop) so thunk-wrapped
 *       {@code ThreadId}s still hit the fast path; {@code rtsGetThreadId}
 *       and {@code cmpThread} match the {@code MallocOps}
 *       {@code rts_getThreadId} / {@code cmp_thread} contract; and the new
 *       {@code mapListThreadIds} eager lane (emission plus execution)
 *       fast-paths the GHC {@code -O1} inlined shape.
 * </ol>
 *
 * <p>Run: {@code java -Xmx2g -Xverify:all [-Dghcjvm.bootDocsDir=<docs|archive>] -cp
 * <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave7BootAndConcSyncCheck} (or set
 * {@code GHC_JVM_BOOT_DOCS}; with neither set the check prefers
 * {@code .build/boot-archive} and {@code ../.build/boot-archive} under the
 * working directory, then the repo root, then the standard checkout path).
 */
public final class Wave7BootAndConcSyncCheck {
  private Wave7BootAndConcSyncCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ------------------------------------------------------------- docs root

  private static boolean hasJstgJson(Path dir) {
    try (var stream = Files.list(dir)) {
      return stream.anyMatch(p -> p.getFileName().toString().endsWith(".jstg.json"));
    } catch (Exception e) {
      return false;
    }
  }

  /**
   * Accepts either the docs directory itself or the boot-archive directory
   * carrying a {@code docs} subdirectory; {@code null} when unusable.
   */
  private static Path asDocsDir(Path candidate) {
    if (candidate == null || !Files.isDirectory(candidate)) {
      return null;
    }
    if (hasJstgJson(candidate)) {
      return candidate;
    }
    Path docs = candidate.resolve("docs");
    if (Files.isDirectory(docs) && hasJstgJson(docs)) {
      return docs;
    }
    return null;
  }

  static Path bootDocsDir() {
    String prop = System.getProperty("ghcjvm.bootDocsDir");
    if (prop != null && !prop.isBlank()) {
      Path viaProp = asDocsDir(Path.of(prop));
      // Fail loud on an explicit but unusable path, as before.
      return viaProp != null ? viaProp : Path.of(prop);
    }
    String env = System.getenv("GHC_JVM_BOOT_DOCS");
    if (env != null && !env.isBlank()) {
      Path viaEnv = asDocsDir(Path.of(env));
      return viaEnv != null ? viaEnv : Path.of(env);
    }
    // Working-directory discovery first: covers harness runs (e.g. from
    // CompilerAbiCheck.run()) with no property set.
    Path rel = asDocsDir(Path.of(".build/boot-archive"));
    if (rel != null) {
      return rel;
    }
    Path relUp = asDocsDir(Path.of("../.build/boot-archive"));
    if (relUp != null) {
      return relUp;
    }
    Path root = UpstreamTestsuiteBatchDriver.repoRoot();
    if (root != null) {
      Path viaRoot = asDocsDir(root.resolve(".build/boot-archive"));
      if (viaRoot != null) {
        return viaRoot;
      }
    }
    // Last-resort absolute fallback for local checkouts without a relative
    // .build/boot-archive.
    return asDocsDir(Path.of("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive"));
  }

  // ------------------------------------------------- part 1: boot refresh

  /** Modules the task requires to be covered by the refresh (representative Data.* etc.). */
  static final List<String> MUST_REFRESH = List.of(
      "GHC.Internal.Base",
      "GHC.Internal.Classes",
      "GHC.Internal.Enum",
      "GHC.Internal.Word",
      "GHC.Internal.Int",
      "GHC.Internal.Num",
      "GHC.Internal.Maybe",
      "GHC.Internal.ST",
      "GHC.Internal.Arr",
      "GHC.Internal.Bits",
      "GHC.Internal.Tuple",
      "GHC.Internal.Data.Foldable",
      "GHC.Internal.Data.Traversable",
      "GHC.Internal.Data.OldList",
      "GHC.Internal.Exception.Type",
      "GHC.Internal.Conc.Sync",
      "GHC.Internal.Bignum.BigNat",
      "GHC.Internal.Bignum.Integer",
      "GHC.Internal.Bignum.Natural",
      "GHC.Internal.Bignum.WordArray",
      "GHC.Internal.Show",
      "GHC.Internal.List",
      "GHC.Internal.Real",
      "GHC.Internal.Foreign.Ptr",
      "GHC.Internal.Foreign.Marshal.Alloc",
      "GHC.Internal.Foreign.C.String",
      "GHC.Internal.IO.Exception",
      "GHC.Internal.IO.FD",
      "GHC.Internal.System.IO",
      "GHC.Internal.Types");

  private static final List<String> REFRESH_PROGRAM =
      List.of("GHC.Internal.Base", "GHC.Internal.Classes", "GHC.Internal.Enum",
          "GHC.Internal.Word", "GHC.Internal.Data.Foldable", "GHC.Internal.Conc.Sync");

  static final class BootProgram {
    final Path docsDir;
    final List<Path> baseDocs;
    final Map<String, Doc> frozen;
    final Map<Path, Doc> docByPath;
    final Map<Path, byte[]> bytesByPath;
    final Admission admission;

    BootProgram(Path docsDir, List<Path> baseDocs, Map<String, Doc> frozen,
        Map<Path, Doc> docByPath, Map<Path, byte[]> bytesByPath, Admission admission) {
      this.docsDir = docsDir;
      this.baseDocs = baseDocs;
      this.frozen = frozen;
      this.docByPath = docByPath;
      this.bytesByPath = bytesByPath;
      this.admission = admission;
    }
  }

  static BootProgram loadBootProgram() throws Exception {
    Path docsDir = bootDocsDir();
    check("boot-docs-present", docsDir != null && Files.isDirectory(docsDir),
        "ghcjvm.bootDocsDir=" + System.getProperty("ghcjvm.bootDocsDir")
            + " GHC_JVM_BOOT_DOCS=" + System.getenv("GHC_JVM_BOOT_DOCS")
            + " repoRoot=" + UpstreamTestsuiteBatchDriver.repoRoot());
    if (docsDir == null || !Files.isDirectory(docsDir)) {
      return null;
    }
    List<Path> baseDocs;
    try (var stream = Files.list(docsDir)) {
      baseDocs = stream.filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
          .sorted().toList();
    }
    check("boot-docs-count", baseDocs.size() >= 200, "count=" + baseDocs.size());
    Map<String, Doc> frozen = new LinkedHashMap<>();
    Map<Path, Doc> docByPath = new LinkedHashMap<>();
    Map<Path, byte[]> bytesByPath = new LinkedHashMap<>();
    boolean parsed = true;
    for (Path p : baseDocs) {
      byte[] bytes = Files.readAllBytes(p);
      Doc d;
      try {
        d = Reader.read(bytes);
      } catch (Json.Refused e) {
        check("boot-parse-" + p.getFileName(), false, e.getMessage());
        parsed = false;
        continue;
      }
      if (frozen.put(d.module(), d) != null) {
        check("boot-duplicate-" + d.module(), false, "duplicate module");
        parsed = false;
      }
      docByPath.put(p, d);
      bytesByPath.put(p, bytes);
    }
    if (!parsed) {
      return null;
    }
    try {
      Main.agree(frozen);
      check("boot-agree", true);
    } catch (Admission.Inconsistent e) {
      check("boot-agree", false, String.valueOf(e.getMessage()));
      return null;
    }
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Admission admission = Admission.forFrozenProgram(frozen);
    return new BootProgram(docsDir, baseDocs, frozen, docByPath, bytesByPath, admission);
  }

  static void bootRefresh(BootProgram boot) throws Exception {
    check("boot-exclusion-minimal",
        UpstreamTestsuiteBatchDriver.DO_NOT_REFRESH_BOOT_MODULES.isEmpty(),
        "excluded=" + UpstreamTestsuiteBatchDriver.DO_NOT_REFRESH_BOOT_MODULES);
    List<Path> refreshPaths = new ArrayList<>();
    for (Path p : boot.baseDocs) {
      Doc d = boot.docByPath.get(p);
      if (d != null
          && !UpstreamTestsuiteBatchDriver.DO_NOT_REFRESH_BOOT_MODULES.contains(d.module())) {
        refreshPaths.add(p);
      }
    }
    check("boot-refresh-covers-all",
        refreshPaths.size() + UpstreamTestsuiteBatchDriver.DO_NOT_REFRESH_BOOT_MODULES.size()
            == boot.baseDocs.size(),
        "refresh=" + refreshPaths.size() + " baseDocs=" + boot.baseDocs.size());
    for (String module : MUST_REFRESH) {
      boolean covered = false;
      for (Path p : refreshPaths) {
        if (module.equals(boot.docByPath.get(p).module())) {
          covered = true;
          break;
        }
      }
      check("boot-refresh-covers-" + module, covered);
    }
    long start = System.nanoTime();
    UpstreamTestsuiteBatchDriver.compileIntoCacheParallel(
        boot.admission, refreshPaths, boot.docByPath, boot.bytesByPath);
    long ms = (System.nanoTime() - start) / 1_000_000;
    System.out.println("note boot-refresh-parallel ms=" + ms + " modules=" + refreshPaths.size());
    check("boot-refresh-parallel-fast", ms < 120_000, "ms=" + ms);
  }

  static long countMethods(ClassModel cm, String prefix) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().startsWith(prefix)) {
        n++;
      }
    }
    return n;
  }

  static boolean hasField(ClassModel cm, String name) {
    for (FieldModel f : cm.fields()) {
      if (f.fieldName().stringValue().equals(name)) {
        return true;
      }
    }
    return false;
  }

  static long countInvokes(ClassModel cm, String ownerInternal, String method) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      CodeModel code = m.code().get();
      for (CodeElement el : code.elementList()) {
        if (el instanceof InvokeInstruction inv
            && (inv.opcode() == Opcode.INVOKESTATIC || inv.opcode() == Opcode.INVOKEVIRTUAL)
            && inv.method().owner().asInternalName().equals(ownerInternal)
            && inv.method().name().stringValue().equals(method)) {
          n++;
        }
      }
    }
    return n;
  }

  static void emittedBytecode(BootProgram boot) throws Exception {
    Map<String, byte[]> emittedByModule = new LinkedHashMap<>();
    Map<String, Map<String, byte[]>> emittedFull = new LinkedHashMap<>();
    for (String module : REFRESH_PROGRAM) {
      Path path = null;
      for (Map.Entry<Path, Doc> e : boot.docByPath.entrySet()) {
        if (module.equals(e.getValue().module())) {
          path = e.getKey();
          break;
        }
      }
      check("boot-program-found-" + module, path != null);
      if (path == null) {
        continue;
      }
      Doc d = boot.docByPath.get(path);
      Map<String, byte[]> emitted =
          Main.compileModule(boot.admission, d, null, path, boot.bytesByPath.get(path), null);
      emittedFull.put(module, emitted);
      emittedByModule.put(module, emitted.get("hs/ghc-internal/" + module.replace('.', '/') + ".class"));
      check("boot-program-emitted-" + module, emittedByModule.get(module) != null,
          "keys=" + emitted.keySet());
    }
    byte[] baseBytes = emittedByModule.get("GHC.Internal.Base");
    byte[] classesBytes = emittedByModule.get("GHC.Internal.Classes");
    byte[] syncBytes = emittedByModule.get("GHC.Internal.Conc.Sync");
    if (baseBytes != null) {
      ClassModel base = ClassFile.of().parse(baseBytes);
      // Stale Oct-28 Base has zero runRange$ shards and no flat-thunk lanes.
      check("boot-base-sharded", countMethods(base, "runRange$") >= 1,
          "runRange$=" + countMethods(base, "runRange$"));
      check("boot-base-flat-thunks", hasField(base, "emptyWords")
          && hasField(base, "emptyRefs") && hasField(base, "emptyReps"));
    }
    if (classesBytes != null) {
      ClassModel classes = ClassFile.of().parse(classesBytes);
      // Stale Oct-28 Classes has 4 shards and no flat-thunk lanes; fresh has 26.
      check("boot-classes-sharded", countMethods(classes, "runRange$") >= 6,
          "runRange$=" + countMethods(classes, "runRange$"));
      check("boot-classes-flat-thunks", hasField(classes, "emptyWords")
          && hasField(classes, "emptyRefs") && hasField(classes, "emptyReps"));
    }
    if (syncBytes != null) {
      ClassModel sync = ClassFile.of().parse(syncBytes);
      // Stale Oct-28 Sync only calls the listThreads# primop home; the fresh
      // class carries the W6-3 direct calls plus the new W7-1 mapList lane.
      check("boot-sync-listThreadsBoxed",
          countInvokes(sync, "ghcjvm/rts/ThreadObserveOps", "listThreadsBoxed") >= 1);
      check("boot-sync-threadIdEq",
          countInvokes(sync, "ghcjvm/rts/ThreadObserveOps", "threadIdEq") >= 1);
      check("boot-sync-mapListThreadIds",
          countInvokes(sync, "ghcjvm/rts/ThreadObserveOps", "mapListThreadIds") >= 1);
    }
    // Direct emitted-feature inspection on the refreshed classes: valid
    // Codegen structure (internal name, entry methods) plus flat-Con
    // references. Independent of whatever the live boot archive carries.
    if (baseBytes != null) {
      ClassModel base = ClassFile.of().parse(baseBytes);
      check("boot-base-structure",
          "hs/ghc-internal/GHC/Internal/Base".equals(base.thisClass().asInternalName())
              && hasMethod(base, "run") && hasMethod(base, "info"),
          "this=" + base.thisClass().asInternalName());
      check("boot-base-flat-con", countConRefs(base) >= 1, "conRefs=" + countConRefs(base));
    }
    if (classesBytes != null) {
      ClassModel classes = ClassFile.of().parse(classesBytes);
      check("boot-classes-structure",
          "hs/ghc-internal/GHC/Internal/Classes".equals(classes.thisClass().asInternalName())
              && hasMethod(classes, "run") && hasMethod(classes, "info"),
          "this=" + classes.thisClass().asInternalName());
      check("boot-classes-flat-con",
          countConRefs(classes) >= 1, "conRefs=" + countConRefs(classes));
    }
    staleJarReplacement(emittedFull);
  }

  static boolean hasMethod(ClassModel cm, String name) {
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().equals(name)) {
        return true;
      }
    }
    return false;
  }

  /** Counts invoke/field references owned by {@code ghcjvm/rts/Con} (flat-Con lowering). */
  static long countConRefs(ClassModel cm) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().startsWith("ghcjvm/rts/Con")) {
          n++;
        } else if (el instanceof FieldInstruction fi
            && fi.field().owner().asInternalName().startsWith("ghcjvm/rts/Con")) {
          n++;
        }
      }
    }
    return n;
  }

  /** A valid but tiny synthetic classfile standing in for stale archive bytes. */
  static byte[] sentinelClassBytes() {
    ClassDesc self = ClassDesc.ofInternalName("hs/sentinel/StaleSentinel");
    return ClassFile.of()
        .build(
            self,
            clb -> {
              clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
              clb.withMethodBody(
                  "<init>",
                  MethodTypeDesc.of(ConstantDescs.CD_void),
                  ClassFile.ACC_PUBLIC,
                  cb -> {
                    cb.aload(0);
                    cb.invokespecial(
                        ConstantDescs.CD_Object,
                        "<init>",
                        MethodTypeDesc.of(ConstantDescs.CD_void));
                    cb.return_();
                  });
            });
  }

  /**
   * Synthetic stale-JAR replacement: builds a temporary boot-runtime JAR
   * whose {@code Base}/{@code Classes} entries carry sentinel bytes, runs
   * the refresh/overlay step (fresh emission wins, mirroring
   * {@code UpstreamTestsuiteBatchDriver}), and asserts the output JAR
   * carries the freshly compiled {@code Codegen} bytes.
   */
  static void staleJarReplacement(Map<String, Map<String, byte[]>> emittedFull)
      throws Exception {
    Map<String, byte[]> baseFull = emittedFull.get("GHC.Internal.Base");
    Map<String, byte[]> classesFull = emittedFull.get("GHC.Internal.Classes");
    check("boot-overlay-inputs-present", baseFull != null && classesFull != null);
    if (baseFull == null || classesFull == null) {
      return;
    }
    String baseEntry = "hs/ghc-internal/GHC/Internal/Base.class";
    String classesEntry = "hs/ghc-internal/GHC/Internal/Classes.class";
    byte[] freshBase = baseFull.get(baseEntry);
    byte[] freshClasses = classesFull.get(classesEntry);
    check("boot-overlay-inputs-carry-entries", freshBase != null && freshClasses != null);
    if (freshBase == null || freshClasses == null) {
      return;
    }
    byte[] sentinel = sentinelClassBytes();
    check("boot-overlay-sentinel-differs",
        !Arrays.equals(sentinel, freshBase) && !Arrays.equals(sentinel, freshClasses));
    String unrelatedEntry = "unrelated/keep.txt";
    byte[] unrelatedBytes = "wave7-synthetic-jar-probe".getBytes(StandardCharsets.UTF_8);
    Path inputJar = Files.createTempFile("w7-boot-stale-input", ".jar");
    Path outputJar = Files.createTempFile("w7-boot-refreshed-output", ".jar");
    try {
      try (var out = new JarOutputStream(Files.newOutputStream(inputJar))) {
        out.putNextEntry(new JarEntry(baseEntry));
        out.write(sentinel);
        out.closeEntry();
        out.putNextEntry(new JarEntry(classesEntry));
        out.write(sentinel);
        out.closeEntry();
        out.putNextEntry(new JarEntry(unrelatedEntry));
        out.write(unrelatedBytes);
        out.closeEntry();
      }
      Map<String, byte[]> stale = UpstreamTestsuiteBatchDriver.readJar(inputJar);
      check("boot-overlay-input-carries-sentinel",
          Arrays.equals(stale.get(baseEntry), sentinel)
              && Arrays.equals(stale.get(classesEntry), sentinel));
      Map<String, byte[]> refreshed = new LinkedHashMap<>(stale);
      refreshed.putAll(baseFull);
      refreshed.putAll(classesFull);
      try (var out = new JarOutputStream(Files.newOutputStream(outputJar))) {
        for (Map.Entry<String, byte[]> e : refreshed.entrySet()) {
          out.putNextEntry(new JarEntry(e.getKey()));
          out.write(e.getValue());
          out.closeEntry();
        }
      }
      Map<String, byte[]> output = UpstreamTestsuiteBatchDriver.readJar(outputJar);
      check("boot-overlay-replaces-stale-base", Arrays.equals(output.get(baseEntry), freshBase));
      check("boot-overlay-replaces-stale-classes",
          Arrays.equals(output.get(classesEntry), freshClasses));
      check("boot-overlay-keeps-unrelated",
          Arrays.equals(output.get(unrelatedEntry), unrelatedBytes));
      check("boot-overlay-no-sentinel-left",
          !Arrays.equals(output.get(baseEntry), sentinel)
              && !Arrays.equals(output.get(classesEntry), sentinel));
    } finally {
      Files.deleteIfExists(inputJar);
      Files.deleteIfExists(outputJar);
    }
  }

  // --------------------------------------- part 2a: unwrap + direct helpers

  private static final String CONC_UNIT = "ghc-internal";
  private static final String CONC_MODULE = "GHC.Internal.Conc.Sync";
  private static final String TYPES_MODULE = "GHC.Internal.Types";

  private static Info conInfo(String module, String name, int tag, byte[] reps, String[] sem) {
    return Info.constructor(module + "." + name, tag, reps, sem);
  }

  private static Info threadIdInfo() {
    return conInfo(
        CONC_MODULE, "ThreadId", 1, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  }

  private static Info consInfo() {
    return conInfo(
        TYPES_MODULE,
        ":",
        2,
        new byte[] {Abi.REP_REF, Abi.REP_REF},
        new String[] {"lifted", "lifted"});
  }

  private static Info nullaryInfo(String name, int tag) {
    return conInfo(TYPES_MODULE, name, tag, new byte[0], new String[0]);
  }

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("wave7-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk freshThunk() {
    return new Thunk(new ConstBody("w7-thunk").self);
  }

  private static Scheduler scheduler() {
    return new Scheduler(1);
  }

  static void unwrapEvaluated() {
    Info tidInfo = threadIdInfo();
    Scheduler s = scheduler();
    Fiber f0 = s.newFiber(0);
    Fiber f1 = s.newFiber(0);
    ThreadId t0 = ThreadId.forFiber(f0);
    ThreadId t1 = ThreadId.forFiber(f1);
    Con.R1 boxed0 = new Con.R1(tidInfo, t0);
    Con.R1 boxed1 = new Con.R1(tidInfo, t1);

    // Direct constructor: unwraps.
    check("unwrap-direct",
        ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(boxed0) == t0);
    // 1-hop evaluated indirection: unwraps (elem passes 2..2000 fast path).
    Thunk hop1 = freshThunk();
    hop1.publish(boxed0);
    check("unwrap-hop1-state", hop1.stateAcquire() == Thunk.INDIRECTION);
    check("unwrap-hop1", ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(hop1) == t0);
    // Multi-hop evaluated indirections: unwraps.
    Thunk hop2 = freshThunk();
    hop2.publish(hop1);
    Thunk hop3 = freshThunk();
    hop3.publish(hop2);
    check("unwrap-hop3", ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(hop3) == t0);
    // Mixed chain ending at a ThreadId: unwraps.
    check("unwrap-other-side", ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(boxed1) == t1);

    // Fast-path comparisons hit on evaluated-thunk-wrapped ThreadIds.
    Info falseInfo = nullaryInfo("False", 1);
    Info trueInfo = nullaryInfo("True", 2);
    Con.C0 falseCon = new Con.C0(falseInfo);
    Con.C0 trueCon = new Con.C0(trueInfo);
    Fiber f = s.newFiber(0);
    f.r[0] = "sentinel";
    check("eq-thunk-hit",
        ghcjvm.rts.ThreadObserveOps.threadIdEq(f, hop3, hop1, falseCon, trueCon)
            && f.r[0] == trueCon,
        "r0=" + f.r[0]);
    Info ltInfo = nullaryInfo("LT", 1);
    Info eqInfo = nullaryInfo("EQ", 2);
    Info gtInfo = nullaryInfo("GT", 3);
    Con.C0 ltCon = new Con.C0(ltInfo);
    Con.C0 eqCon = new Con.C0(eqInfo);
    Con.C0 gtCon = new Con.C0(gtInfo);
    f.r[0] = "sentinel";
    check("compare-thunk-hit",
        ghcjvm.rts.ThreadObserveOps.threadIdCompare(f, hop1,
            thunkOf(tidInfo, t1), ltCon, eqCon, gtCon)
            && f.r[0] == ltCon,
        "r0=" + f.r[0]);
    f.r[0] = "sentinel";
    check("lt-thunk-hit",
        ghcjvm.rts.ThreadObserveOps.threadIdLt(f, hop1, thunkOf(tidInfo, t1), falseCon, trueCon)
            && f.r[0] == trueCon);
    f.r[0] = "sentinel";
    check("le-thunk-hit",
        ghcjvm.rts.ThreadObserveOps.threadIdLe(f, hop1, hop1, falseCon, trueCon)
            && f.r[0] == trueCon);
    f.r[0] = "sentinel";
    check("gt-thunk-hit",
        ghcjvm.rts.ThreadObserveOps.threadIdGt(f, thunkOf(tidInfo, t1), hop1, falseCon, trueCon)
            && f.r[0] == trueCon);
    f.r[0] = "sentinel";
    check("ge-thunk-hit",
        ghcjvm.rts.ThreadObserveOps.threadIdGe(f, hop1, hop1, falseCon, trueCon)
            && f.r[0] == trueCon);
  }

  private static Thunk thunkOf(Info tidInfo, ThreadId tid) {
    Thunk t = freshThunk();
    t.publish(new Con.R1(tidInfo, tid));
    return t;
  }

  static void unwrapRefusals() {
    Info tidInfo = threadIdInfo();
    Scheduler s = scheduler();
    Fiber f0 = s.newFiber(0);
    ThreadId t0 = ThreadId.forFiber(f0);
    Info falseInfo = nullaryInfo("False", 1);
    Info trueInfo = nullaryInfo("True", 2);
    Con.C0 falseCon = new Con.C0(falseInfo);
    Con.C0 trueCon = new Con.C0(trueInfo);

    // Unevaluated thunk: null, and threadIdEq refuses without forcing
    // (preserves INV-STACK-001: STG forces it on the explicit Haskell stack).
    Thunk stuck = freshThunk();
    check("unwrap-unevaluated",
        ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(stuck) == null);
    Fiber f = s.newFiber(0);
    f.r[0] = "sentinel";
    check("eq-unevaluated-fallback",
        !ghcjvm.rts.ThreadObserveOps.threadIdEq(
            f, new Con.R1(tidInfo, t0), stuck, falseCon, trueCon)
            && f.r[0] == "sentinel"
            && stuck.stateAcquire() == Thunk.UNEVALUATED);
    // Indirection to a non-ThreadId value: null.
    Thunk foreign = freshThunk();
    foreign.publish("not-a-thread-id");
    check("unwrap-foreign-payload",
        ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(foreign) == null);
    // Wrong constructor tag: null.
    Info tag2 = conInfo(
        CONC_MODULE, "ThreadId", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    check("unwrap-wrong-tag",
        ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(new Con.R1(tag2, t0)) == null);
    // Right tag, non-ThreadId payload: null.
    check("unwrap-wrong-payload",
        ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(new Con.R1(tidInfo, f0)) == null);
    // Non-thunk, non-constructor: null.
    check("unwrap-plain",
        ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId("x") == null
            && ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(null) == null);
    // Cyclic indirections terminate instead of looping forever.
    Thunk self = freshThunk();
    self.publish(self);
    check("unwrap-self-cycle",
        ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(self) == null);
    Thunk a = freshThunk();
    Thunk b = freshThunk();
    a.publish(b);
    b.publish(a);
    check("unwrap-two-cycle",
        ghcjvm.rts.ThreadObserveOps.unwrapEvaluatedThreadId(a) == null);
  }

  static void directHelpers() {
    Scheduler s = scheduler();
    Fiber f0 = s.newFiber(0);
    Fiber f1 = s.newFiber(0);
    Fiber f2 = s.newFiber(0);
    ThreadId t0 = ThreadId.forFiber(f0);
    ThreadId t1 = ThreadId.forFiber(f1);
    ThreadId t2 = ThreadId.forFiber(f2);

    // rtsGetThreadId agrees with the MallocOps foreign path on valid holders
    // and distinguishes fibers (the id itself is runtime-private).
    Object foreign0 = MallocOps.invokeForeignPlan(
        null, "rts_getThreadId", "threadid->word", new Object[] {t0});
    check("rtsGetThreadId-foreign-agree",
        foreign0 instanceof Long l && ghcjvm.rts.ThreadObserveOps.rtsGetThreadId(t0) == l,
        "" + foreign0);
    check("rtsGetThreadId-distinct",
        ghcjvm.rts.ThreadObserveOps.rtsGetThreadId(t0)
            != ghcjvm.rts.ThreadObserveOps.rtsGetThreadId(t1));
    // Null and non-ThreadId refuse loudly (fail-closed direct helper).
    boolean nullRefused = false;
    try {
      ghcjvm.rts.ThreadObserveOps.rtsGetThreadId(null);
    } catch (IllegalArgumentException expected) {
      nullRefused = true;
    }
    check("rtsGetThreadId-null-refused", nullRefused);
    boolean fiberRefused = false;
    try {
      ghcjvm.rts.ThreadObserveOps.rtsGetThreadId(f0);
    } catch (IllegalArgumentException expected) {
      fiberRefused = true;
    }
    check("rtsGetThreadId-fiber-refused", fiberRefused);
    boolean stringRefused = false;
    try {
      ghcjvm.rts.ThreadObserveOps.rtsGetThreadId("ThreadId 1");
    } catch (IllegalArgumentException expected) {
      stringRefused = true;
    }
    check("rtsGetThreadId-string-refused", stringRefused);

    // cmpThread: ordering plus byte-for-byte agreement with MallocOps
    // cmp_thread (signed Long.compare, normalized to -1/0/1).
    check("cmpThread-lt", ghcjvm.rts.ThreadObserveOps.cmpThread(t0, t1) == -1L);
    check("cmpThread-gt", ghcjvm.rts.ThreadObserveOps.cmpThread(t1, t0) == 1L);
    check("cmpThread-eq", ghcjvm.rts.ThreadObserveOps.cmpThread(t1, t1) == 0L);
    ThreadId[][] pairs = {{t0, t1}, {t1, t0}, {t0, t0}, {t2, t0}, {t1, t2}, {t2, t2}};
    for (int k = 0; k < pairs.length; k++) {
      ThreadId[] pair = pairs[k];
      Object foreign = MallocOps.invokeForeignPlan(
          null, "cmp_thread", "threadid,threadid->int", new Object[] {pair[0], pair[1]});
      long want = foreign instanceof Long l ? l : 0x42424242L;
      long got = ghcjvm.rts.ThreadObserveOps.cmpThread(pair[0], pair[1]);
      check("cmpThread-foreign-agree-" + k, got == want,
          "got=" + got + " foreign=" + foreign);
    }
    // Null and non-ThreadId sides refuse loudly.
    boolean leftRefused = false;
    try {
      ghcjvm.rts.ThreadObserveOps.cmpThread(null, t0);
    } catch (IllegalArgumentException expected) {
      leftRefused = true;
    }
    check("cmpThread-null-left-refused", leftRefused);
    boolean rightRefused = false;
    try {
      ghcjvm.rts.ThreadObserveOps.cmpThread(t0, 42L);
    } catch (IllegalArgumentException expected) {
      rightRefused = true;
    }
    check("cmpThread-long-right-refused", rightRefused);
  }

  // --------------------------------- part 2b: mapListArrayUnlifted lane

  private static Info listThreads2FunInfo() {
    return Info.blockWithFormal(new ConstBody("w7-fun"), 0,
        Abi.FUNCTION, "GHC.Internal.Conc.Sync.listThreads2", 0, 1, 1, 0, 0);
  }

  static void mapListThreadIdsDirect() {
    Info infoTid = threadIdInfo();
    Info infoCons = consInfo();
    Info nilInfo = nullaryInfo("[]", 1);
    Object nilCon = new Con.C0(nilInfo);
    Scheduler s = scheduler();
    Fiber f0 = s.newFiber(0);
    Fiber f1 = s.newFiber(0);
    Fiber f2 = s.newFiber(0);
    Object mapper = Pap.ofFunction(listThreads2FunInfo());

    HsArray census = HsArray.newFilled(3, null);
    census.write(0, ThreadId.forFiber(f0));
    census.write(1, ThreadId.forFiber(f1));
    census.write(2, ThreadId.forFiber(f2));
    census.unsafeFreeze();

    long wordsPerElem =
        (long) HeapClosureOps.constructorSizeWords(infoCons)
            + (long) HeapClosureOps.constructorSizeWords(infoTid);
    long before = f0.allocCounter.get();
    boolean hit = ghcjvm.rts.ThreadObserveOps.mapListThreadIds(
        f0, infoCons, infoTid, nilCon, mapper, census);
    check("maplist-hit", hit);
    check("maplist-charge",
        before - f0.allocCounter.get() == 8L * wordsPerElem * 3,
        "delta=" + (before - f0.allocCounter.get()));
    Object cur = f0.r[0];
    Fiber[] want = {f0, f1, f2};
    int i = 0;
    boolean shape = true;
    while (cur instanceof Con.R2 n) {
      shape &= n.info == infoCons;
      if (n.r0 instanceof Con.R1 h
          && h.info == infoTid
          && h.r0 == ThreadId.forFiber(want[i])) {
        i++;
        cur = n.r1;
      } else {
        shape = false;
        break;
      }
    }
    check("maplist-shape", shape && i == 3 && cur == nilCon);

    // Empty census: true with nilCon, no guest charge.
    HsArray empty = HsArray.newFilled(0, null);
    empty.unsafeFreeze();
    long beforeEmpty = f0.allocCounter.get();
    f0.r[0] = "sentinel";
    check("maplist-empty",
        ghcjvm.rts.ThreadObserveOps.mapListThreadIds(
            f0, infoCons, infoTid, nilCon, mapper, empty)
            && f0.r[0] == nilCon
            && beforeEmpty == f0.allocCounter.get());
  }

  static void mapListThreadIdsRefusals() {
    Info infoTid = threadIdInfo();
    Info infoCons = consInfo();
    Info nilInfo = nullaryInfo("[]", 1);
    Object nilCon = new Con.C0(nilInfo);
    Scheduler s = scheduler();
    Fiber f0 = s.newFiber(0);
    Fiber f1 = s.newFiber(0);
    Object mapper = Pap.ofFunction(listThreads2FunInfo());
    HsArray census = HsArray.newFilled(2, null);
    census.write(0, ThreadId.forFiber(f0));
    census.write(1, ThreadId.forFiber(f1));
    census.unsafeFreeze();

    // Every refusal leaves f.r[0] untouched and charges nothing.
    record Refusal(String name, Object[] args) {}
    List<Refusal> cases = new ArrayList<>();
    cases.add(new Refusal("null-fiber", new Object[] {null, infoCons, infoTid, nilCon, mapper, census}));
    cases.add(new Refusal("null-cons", new Object[] {f0, null, infoTid, nilCon, mapper, census}));
    cases.add(new Refusal("null-tid", new Object[] {f0, infoCons, null, nilCon, mapper, census}));
    cases.add(new Refusal("null-nil", new Object[] {f0, infoCons, infoTid, null, mapper, census}));
    cases.add(new Refusal("null-mapper", new Object[] {f0, infoCons, infoTid, nilCon, null, census}));
    cases.add(new Refusal("null-arr", new Object[] {f0, infoCons, infoTid, nilCon, mapper, null}));
    cases.add(new Refusal("non-pap-mapper",
        new Object[] {f0, infoCons, infoTid, nilCon, new Con.R1(infoTid, ThreadId.forFiber(f0)), census}));
    cases.add(new Refusal("thunk-mapper",
        new Object[] {f0, infoCons, infoTid, nilCon, freshThunk(), census}));
    cases.add(new Refusal("wrong-name-mapper",
        new Object[] {
          f0, infoCons, infoTid, nilCon,
          Pap.ofFunction(Info.blockWithFormal(new ConstBody("w7-fun2"), 0,
              Abi.FUNCTION, "GHC.Internal.Conc.Sync.listThreads2X", 0, 1, 1, 0, 0)),
          census}));
    cases.add(new Refusal("wrong-arity-mapper",
        new Object[] {
          f0, infoCons, infoTid, nilCon,
          Pap.ofFunction(Info.blockWithFormal(new ConstBody("w7-fun3"), 0,
              Abi.FUNCTION, "GHC.Internal.Conc.Sync.listThreads2", 0, 1, 2, 0, 0)),
          census}));
    cases.add(new Refusal("non-array",
        new Object[] {f0, infoCons, infoTid, nilCon, mapper, new Con.C0(nilInfo)}));
    HsArray foreignElem = HsArray.newFilled(2, null);
    foreignElem.write(0, ThreadId.forFiber(f0));
    foreignElem.write(1, "not-a-holder");
    foreignElem.unsafeFreeze();
    cases.add(new Refusal("foreign-element",
        new Object[] {f0, infoCons, infoTid, nilCon, mapper, foreignElem}));
    HsArray thunkElem = HsArray.newFilled(1, null);
    thunkElem.write(0, thunkOf(infoTid, ThreadId.forFiber(f0)));
    thunkElem.unsafeFreeze();
    cases.add(new Refusal("thunk-element",
        new Object[] {f0, infoCons, infoTid, nilCon, mapper, thunkElem}));
    // Unmeasurable guest charge (non-CONSTRUCTOR descriptor) refuses even
    // with an otherwise valid mapper and array.
    Info funInfo = Info.blockWithFormal(new ConstBody("w7-fun4"), 0,
        Abi.FUNCTION, "nope", 0, 0, 0, 0, 0);
    cases.add(new Refusal("unmeasurable-charge",
        new Object[] {f0, funInfo, infoTid, nilCon, mapper, census}));
    for (Refusal c : cases) {
      Object[] a = c.args();
      // Assert on the target fiber itself: a buggy fallback could mutate
      // f0.r[0] or charge f0.allocCounter while a fresh fiber stays clean.
      Fiber target = a[0] instanceof Fiber f ? f : null;
      Fiber probe = target != null ? target : s.newFiber(0);
      Object sentinel = new Object();
      probe.r[0] = sentinel;
      long before = probe.allocCounter.get();
      boolean hit = ghcjvm.rts.ThreadObserveOps.mapListThreadIds(
          (Fiber) a[0], (Info) a[1], (Info) a[2], a[3], a[4], a[5]);
      check("maplist-refuse-" + c.name(),
          !hit && probe.r[0] == sentinel && probe.allocCounter.get() == before);
    }
  }

  // --------------------------------- part 2c: mapList emission + execution

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_INFO_ARR = CD_INFO.arrayType();
  private static final ClassDesc CD_OBJECT_ARR = ConstantDescs.CD_Object.arrayType();
  private static final int FALLBACK_RET = 12345;

  private static final Class<?> CODEGEN_C;
  private static final Class<?> METHOD_C;
  private static final Class<?> LOCALFUNCTIONS_C;
  private static final Constructor<?> CODEGEN_CTOR;
  private static final Constructor<?> METHOD_CTOR;
  private static final Method BIND_M;
  private static final Method EMIT_M;
  private static final Object LOCALFUNCTIONS_NONE;
  private static final Field CONS_F;
  private static final Field STATICS_F;
  private static final Field CLASSNAME_F;

  static {
    try {
      CODEGEN_C = Class.forName("ghcjvm.compiler.Codegen");
      METHOD_C = Class.forName("ghcjvm.compiler.Codegen$Method");
      LOCALFUNCTIONS_C = Class.forName("ghcjvm.compiler.LocalFunctions");
      CODEGEN_CTOR =
          CODEGEN_C.getDeclaredConstructor(Admission.class, Doc.class, Map.class);
      CODEGEN_CTOR.setAccessible(true);
      METHOD_CTOR =
          METHOD_C.getDeclaredConstructor(
              CODEGEN_C, CodeBuilder.class, Map.class, Map.class, LOCALFUNCTIONS_C);
      METHOD_CTOR.setAccessible(true);
      BIND_M = METHOD_C.getDeclaredMethod("bind", Binder.class);
      BIND_M.setAccessible(true);
      Field noneF = LOCALFUNCTIONS_C.getDeclaredField("NONE");
      noneF.setAccessible(true);
      LOCALFUNCTIONS_NONE = noneF.get(null);
      CONS_F = CODEGEN_C.getDeclaredField("cons");
      CONS_F.setAccessible(true);
      STATICS_F = CODEGEN_C.getDeclaredField("statics");
      STATICS_F.setAccessible(true);
      CLASSNAME_F = CODEGEN_C.getDeclaredField("className");
      CLASSNAME_F.setAccessible(true);
      EMIT_M =
          Class.forName("ghcjvm.compiler.ConcSyncIntrinsic")
              .getMethod(
                  "emitFastPathIfApplicable",
                  CODEGEN_C,
                  Ident.class,
                  Closure.class,
                  METHOD_C);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private static String ctorKey(String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "d");
    id.put("unit", CONC_UNIT);
    return Json.render(id);
  }

  private static Ident ctorIdent(String module, String name) {
    return new Ident(ctorKey(module, name), "constructor", CONC_UNIT, module, "d", name, null, -1);
  }

  private static Ident bindKey(String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "binding");
    id.put("module", CONC_MODULE);
    id.put("name", name);
    id.put("ns", "v");
    id.put("unit", CONC_UNIT);
    return new Ident(
        Json.render(id), "binding", CONC_UNIT, CONC_MODULE, "v", name, null, -1);
  }

  private static Ident localIdent(String name, int ord) {
    return new Ident("w7-" + name, "value", null, null, "v", name, null, ord);
  }

  private static void putCtor(
      Map<String, ghcjvm.compiler.Jstg.Constructor> ctors,
      String module,
      String name,
      int tag,
      int repArity,
      List<Rep> fieldReps) {
    ctors.put(
        ctorKey(module, name),
        new ghcjvm.compiler.Jstg.Constructor(
            ctorIdent(module, name), ctorIdent(module, name + "#ty"), tag, repArity, fieldReps,
            null));
  }

  private static Doc concSyncDoc(String unit, String module, boolean withoutCons) {
    Map<String, ghcjvm.compiler.Jstg.Constructor> ctors = new LinkedHashMap<>();
    putCtor(ctors, CONC_MODULE, "ThreadId", 1, 1, List.of(Rep.UNLIFTED));
    if (!withoutCons) {
      putCtor(ctors, TYPES_MODULE, ":", 2, 2, List.of(Rep.LIFTED, Rep.LIFTED));
    }
    putCtor(ctors, TYPES_MODULE, "[]", 1, 0, List.of());
    putCtor(ctors, TYPES_MODULE, "LT", 1, 0, List.of());
    putCtor(ctors, TYPES_MODULE, "EQ", 2, 0, List.of());
    putCtor(ctors, TYPES_MODULE, "GT", 3, 0, List.of());
    putCtor(ctors, TYPES_MODULE, "False", 1, 0, List.of());
    putCtor(ctors, TYPES_MODULE, "True", 2, 0, List.of());
    return new Doc(
        unit,
        module,
        List.of(),
        List.of(),
        ctors,
        Map.of(),
        Map.of(),
        new Interface("0", Map.of()));
  }

  private static Closure workerClosure(String jstgName, List<List<Rep>> argRepLists) {
    return workerClosureFree(jstgName, argRepLists, List.of());
  }

  private static Closure workerClosureFree(String jstgName, List<List<Rep>> argRepLists,
      List<Ident> free) {
    List<Binder> formals = new ArrayList<>();
    for (int i = 0; i < argRepLists.size(); i++) {
      formals.add(new Binder(localIdent("a" + i, i), argRepLists.get(i), false));
    }
    Lit lit = new Lit("number", "word", "0", null, null, null, null, null);
    return new Closure("reentrant", "none", free, formals, new LitE(lit),
        List.of(Rep.LIFTED), false);
  }

  private static Object newCodegen(Doc doc) {
    try {
      return CODEGEN_CTOR.newInstance(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("newCodegen", e);
    }
  }

  private static Object newMethod(Object cg, CodeBuilder cb) {
    try {
      return METHOD_CTOR.newInstance(cg, cb, Map.of(), Map.of(), LOCALFUNCTIONS_NONE);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("newMethod", e);
    }
  }

  private static void bindFormal(Object m, Binder b) {
    try {
      BIND_M.invoke(m, b);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("bind " + b.id(), e);
    }
  }

  private static boolean emit(Object cg, Ident fn, Closure cl, Object m) {
    try {
      return (Boolean) EMIT_M.invoke(null, cg, fn, cl, m);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("emit " + fn.name(), e);
    }
  }

  private static final class Probe {
    final String method;
    final String jstg;
    final Closure closure;
    final boolean expect;

    Probe(String method, String jstg, Closure closure, boolean expect) {
      this.method = method;
      this.jstg = jstg;
      this.closure = closure;
      this.expect = expect;
    }

    Ident fn() {
      return bindKey(jstg);
    }
  }

  private static List<Probe> mapListProbes() {
    List<List<Rep>> mapListArgs = List.of(List.of(Rep.LIFTED), List.of(Rep.UNLIFTED));
    List<Probe> out = new ArrayList<>();
    out.add(new Probe("probeMapList", "mapListArrayUnlifted",
        workerClosure("mapListArrayUnlifted", mapListArgs), true));
    // Negatives: each must refuse without emitting.
    out.add(new Probe("negMapListLiftedArr", "mapListArrayUnlifted",
        workerClosure("mapListArrayUnlifted",
            List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED))), false));
    out.add(new Probe("negMapListArity", "mapListArrayUnlifted",
        workerClosure("mapListArrayUnlifted", List.of(List.of(Rep.LIFTED))), false));
    out.add(new Probe("negMapListVoid", "mapListArrayUnlifted",
        workerClosure("mapListArrayUnlifted",
            List.of(List.of(Rep.LIFTED), List.of(Rep.VOID))), false));
    out.add(new Probe("negMapListFree", "mapListArrayUnlifted",
        workerClosureFree("mapListArrayUnlifted", mapListArgs,
            List.of(localIdent("cap", 9))), false));
    out.add(new Probe("negMapListWrapper", "listThreads2",
        workerClosure("listThreads2", List.of(List.of(Rep.UNLIFTED))), false));
    out.add(new Probe("negMapListUnknown", "mapListArrayUnlifted2",
        workerClosure("mapListArrayUnlifted2", mapListArgs), false));
    return out;
  }

  private static final class Built {
    final Object cg;
    final String internalName;
    final byte[] bytes;
    final Map<String, Boolean> outcomes;

    Built(Object cg, String internalName, byte[] bytes, Map<String, Boolean> outcomes) {
      this.cg = cg;
      this.internalName = internalName;
      this.bytes = bytes;
      this.outcomes = outcomes;
    }
  }

  private static Built buildProbes(Doc doc, List<Probe> probes) {
    Object cg = newCodegen(doc);
    String internalName;
    try {
      internalName = (String) CLASSNAME_F.get(cg);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("className", e);
    }
    ClassDesc thisClass = ClassDesc.ofInternalName(internalName);
    Map<String, Boolean> outcomes = new LinkedHashMap<>();
    byte[] bytes =
        ClassFile.of()
            .build(
                thisClass,
                clb -> {
                  clb.withFlags(
                      ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
                  clb.withField(
                      "cons", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
                  clb.withField(
                      "statics", CD_OBJECT_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
                  clb.withMethodBody(
                      "<init>",
                      MethodTypeDesc.of(
                          ConstantDescs.CD_void, CD_INFO_ARR, CD_OBJECT_ARR),
                      ClassFile.ACC_PUBLIC,
                      cb -> {
                        cb.aload(0);
                        cb.invokespecial(
                            ConstantDescs.CD_Object,
                            "<init>",
                            MethodTypeDesc.of(ConstantDescs.CD_void));
                        cb.aload(0);
                        cb.aload(1);
                        cb.putfield(thisClass, "cons", CD_INFO_ARR);
                        cb.aload(0);
                        cb.aload(2);
                        cb.putfield(thisClass, "statics", CD_OBJECT_ARR);
                        cb.return_();
                      });
                  for (Probe p : probes) {
                    MethodTypeDesc desc = MethodTypeDesc.of(
                        ConstantDescs.CD_int,
                        CD_FIBER,
                        ConstantDescs.CD_Object,
                        ConstantDescs.CD_Object);
                    clb.withMethodBody(p.method, desc, ClassFile.ACC_PUBLIC, cb -> {
                      Object m = newMethod(cg, cb);
                      for (Binder formal : p.closure.args()) {
                        bindFormal(m, formal);
                      }
                      boolean ok = emit(cg, p.fn(), p.closure, m);
                      outcomes.put(p.method, ok);
                      cb.ldc(FALLBACK_RET);
                      cb.ireturn();
                    });
                  }
                });
    return new Built(cg, internalName, bytes, outcomes);
  }

  private static long countMapListInvokes(ClassModel cm, String methodName) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/ThreadObserveOps")
            && inv.method().name().stringValue().equals("mapListThreadIds")) {
          n++;
        }
      }
    }
    return n;
  }

  private static long countAllObserveInvokes(ClassModel cm, String methodName) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/ThreadObserveOps")) {
          n++;
        }
      }
    }
    return n;
  }

  static void mapListEmission() {
    List<Probe> probes = mapListProbes();
    Built full = buildProbes(concSyncDoc(CONC_UNIT, CONC_MODULE, false), probes);
    for (Probe p : probes) {
      Boolean got = full.outcomes.get(p.method);
      check("emit-maplist-" + p.method, got != null && got == p.expect,
          "got=" + got + " want=" + p.expect);
    }
    ClassModel cm = ClassFile.of().parse(full.bytes);
    check("bytecode-maplist-hit", countMapListInvokes(cm, "probeMapList") == 1,
        "invokes=" + countMapListInvokes(cm, "probeMapList"));
    for (Probe p : probes) {
      if (!p.expect) {
        check("bytecode-maplist-silent-" + p.method,
            countAllObserveInvokes(cm, p.method) == 0,
            "emitted=" + countAllObserveInvokes(cm, p.method));
      }
    }
    // A document without the (:) entry refuses the lane cleanly.
    List<Probe> noCons = List.of(new Probe("negNoCons", "mapListArrayUnlifted",
        workerClosure("mapListArrayUnlifted",
            List.of(List.of(Rep.LIFTED), List.of(Rep.UNLIFTED))), false));
    Built reduced = buildProbes(concSyncDoc(CONC_UNIT, CONC_MODULE, true), noCons);
    check("emit-maplist-no-cons", Boolean.FALSE.equals(reduced.outcomes.get("negNoCons")));
    check("bytecode-maplist-no-cons-silent",
        countAllObserveInvokes(ClassFile.of().parse(reduced.bytes), "negNoCons") == 0);
    // A wrong unit or module refuses before touching constructors.
    List<Probe> baseUnit = List.of(new Probe("negUnit", "mapListArrayUnlifted",
        workerClosure("mapListArrayUnlifted",
            List.of(List.of(Rep.LIFTED), List.of(Rep.UNLIFTED))), false));
    Built base = buildProbes(concSyncDoc("base", CONC_MODULE, false), baseUnit);
    check("emit-maplist-wrong-unit", Boolean.FALSE.equals(base.outcomes.get("negUnit")));
    List<Probe> ioModule = List.of(new Probe("negModule", "mapListArrayUnlifted",
        workerClosure("mapListArrayUnlifted",
            List.of(List.of(Rep.LIFTED), List.of(Rep.UNLIFTED))), false));
    Built io = buildProbes(concSyncDoc(CONC_UNIT, "GHC.Internal.Conc.IO", false), ioModule);
    check("emit-maplist-wrong-module", Boolean.FALSE.equals(io.outcomes.get("negModule")));
  }

  private static final class DefLoader extends ClassLoader {
    DefLoader() {
      super(Wave7BootAndConcSyncCheck.class.getClassLoader());
    }

    Class<?> define(String binaryName, byte[] bytes) {
      return super.defineClass(binaryName, bytes, 0, bytes.length);
    }
  }

  @SuppressWarnings("unchecked")
  static void mapListExecution() {
    List<Probe> probes = List.of(new Probe("probeMapList", "mapListArrayUnlifted",
        workerClosure("mapListArrayUnlifted",
            List.of(List.of(Rep.LIFTED), List.of(Rep.UNLIFTED))), true));
    Built full = buildProbes(concSyncDoc(CONC_UNIT, CONC_MODULE, false), probes);
    Map<String, Integer> cons;
    Map<String, Integer> statics;
    try {
      cons = (Map<String, Integer>) CONS_F.get(full.cg);
      statics = (Map<String, Integer>) STATICS_F.get(full.cg);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("tables", e);
    }
    check("maplist-cons-registered", cons.size() == 3, "cons=" + cons.keySet());
    check("maplist-statics-registered", statics.size() == 1, "statics=" + statics.keySet());
    Info infoTid = threadIdInfo();
    Info infoCons = consInfo();
    Info infoNil = nullaryInfo("[]", 1);
    Object nilCon = new Con.C0(infoNil);
    Map<String, Info> consByKey = Map.of(
        ctorKey(CONC_MODULE, "ThreadId"), infoTid,
        ctorKey(TYPES_MODULE, ":"), infoCons,
        ctorKey(TYPES_MODULE, "[]"), infoNil);
    Map<String, Object> staticsByKey = Map.of(ctorKey(TYPES_MODULE, "[]"), nilCon);
    Info[] consArr = new Info[cons.size()];
    for (Map.Entry<String, Integer> e : cons.entrySet()) {
      consArr[e.getValue()] = consByKey.get(e.getKey());
      check("maplist-cons-known-" + e.getKey(), consArr[e.getValue()] != null);
    }
    Object[] staticsArr = new Object[statics.size()];
    for (Map.Entry<String, Integer> e : statics.entrySet()) {
      staticsArr[e.getValue()] = staticsByKey.get(e.getKey());
      check("maplist-statics-known-" + e.getKey(), staticsArr[e.getValue()] != null);
    }
    try {
      Class<?> cls =
          new DefLoader().define(full.internalName.replace('/', '.'), full.bytes);
      java.lang.reflect.Constructor<?> ctor =
          cls.getDeclaredConstructor(Info[].class, Object[].class);
      Object inst = ctor.newInstance((Object) consArr, (Object) staticsArr);
      Scheduler s = scheduler();
      Fiber f0 = s.newFiber(0);
      Fiber f1 = s.newFiber(0);
      Object mapper = Pap.ofFunction(listThreads2FunInfo());
      HsArray census = HsArray.newFilled(2, null);
      census.write(0, ThreadId.forFiber(f0));
      census.write(1, ThreadId.forFiber(f1));
      census.unsafeFreeze();
      long wordsPerElem =
          (long) HeapClosureOps.constructorSizeWords(infoCons)
              + (long) HeapClosureOps.constructorSizeWords(infoTid);
      long before = f0.allocCounter.get();
      Object ret = cls.getMethod("probeMapList", Fiber.class, Object.class, Object.class)
          .invoke(inst, f0, mapper, census);
      check("maplist-exec-return", Integer.valueOf(Abi.RETURN).equals(ret), "" + ret);
      check("maplist-exec-charge",
          before - f0.allocCounter.get() == 8L * wordsPerElem * 2,
          "delta=" + (before - f0.allocCounter.get()));
      Object cur = f0.r[0];
      boolean shape = cur instanceof Con.R2 n
          && n.info == infoCons
          && n.r0 instanceof Con.R1 h0
          && h0.info == infoTid
          && h0.r0 == ThreadId.forFiber(f0)
          && n.r1 instanceof Con.R2 n2
          && n2.info == infoCons
          && n2.r0 instanceof Con.R1 h1
          && h1.info == infoTid
          && h1.r0 == ThreadId.forFiber(f1)
          && n2.r1 == nilCon;
      check("maplist-exec-shape", shape);
      // Fallback execution: a non-wrapper mapper refuses into the marker.
      f0.r[0] = "sentinel";
      Object fb = cls.getMethod("probeMapList", Fiber.class, Object.class, Object.class)
          .invoke(inst, f0, "not-a-mapper", census);
      check("maplist-exec-fallback-return", Integer.valueOf(FALLBACK_RET).equals(fb), "" + fb);
      check("maplist-exec-fallback-untouched", "sentinel".equals(f0.r[0]));
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("maplist-execute", e);
    }
  }

  @SuppressWarnings("unchecked")
  static void mapListJstgCrossCheck(BootProgram boot) {
    Path syncPath = null;
    for (Map.Entry<Path, Doc> e : boot.docByPath.entrySet()) {
      if (CONC_MODULE.equals(e.getValue().module())) {
        syncPath = e.getKey();
        break;
      }
    }
    check("jstg-sync-present", syncPath != null);
    if (syncPath == null) {
      return;
    }
    try {
      Object root = Json.parse(boot.bytesByPath.get(syncPath));
      Map<String, Object> doc = (Map<String, Object>) root;
      Map<String, Object> module = (Map<String, Object>) doc.get("module");
      check("jstg-unit", "ghc-internal".equals(module.get("unit")), "" + module);
      check("jstg-module", CONC_MODULE.equals(module.get("name")), "" + module);
      java.util.Set<String> workers =
          java.util.Set.of("listThreads", "listThreads1", "listThreads2", "mapListArrayUnlifted");
      java.util.Set<String> seen = new java.util.HashSet<>();
      for (Object grp : (List<Object>) doc.get("bindings")) {
        Map<String, Object> g = (Map<String, Object>) grp;
        if (!"bind".equals(g.get("kind"))) {
          continue;
        }
        for (Object b : (List<Object>) g.get("binds")) {
          Map<String, Object> bind = (Map<String, Object>) b;
          Map<String, Object> binder = (Map<String, Object>) bind.get("binder");
          Map<String, Object> id = (Map<String, Object>) binder.get("id");
          String name = (String) id.get("name");
          if (!workers.contains(name)) {
            continue;
          }
          Map<String, Object> rhs = (Map<String, Object>) bind.get("rhs");
          if (rhs == null || !"closure".equals(rhs.get("kind"))) {
            check("jstg-closure-" + name, false, "not a closure");
            continue;
          }
          List<Object> args = (List<Object>) rhs.get("args");
          List<Object> free = (List<Object>) rhs.get("free");
          List<Object> typeReps = (List<Object>) rhs.get("type_reps");
          List<String> argReps = new ArrayList<>();
          for (Object a : args) {
            List<Object> reps = (List<Object>) ((Map<String, Object>) a).get("reps");
            argReps.add(reps.isEmpty() ? "void" : (String) reps.get(0));
          }
          String res = typeReps == null || typeReps.isEmpty()
              ? "none" : (String) typeReps.get(0);
          seen.add(name);
          check("jstg-free-" + name, free.isEmpty(), "free=" + free);
          switch (name) {
            case "listThreads" -> {
              check("jstg-args-listThreads", argReps.equals(List.of("void")), "" + argReps);
              check("jstg-res-listThreads", "lifted".equals(res), "" + res);
            }
            case "listThreads1" -> {
              check("jstg-args-listThreads1", argReps.equals(List.of("void")), "" + argReps);
              check("jstg-res-listThreads1", "lifted".equals(res), "" + res);
            }
            case "listThreads2" -> {
              check("jstg-args-listThreads2", argReps.equals(List.of("unlifted")), "" + argReps);
              check("jstg-res-listThreads2", "lifted".equals(res), "" + res);
            }
            case "mapListArrayUnlifted" -> {
              check("jstg-args-mapListArrayUnlifted",
                  argReps.equals(List.of("lifted", "unlifted")), "" + argReps);
              check("jstg-res-mapListArrayUnlifted", "lifted".equals(res), "" + res);
            }
            default -> {}
          }
        }
      }
      for (String w : workers) {
        check("jstg-present-" + w, seen.contains(w));
      }
    } catch (Exception e) {
      check("jstg-sync-parse", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------------------ main

  public static int run() throws Exception {
    FAILURES.clear();
    checks = 0;
    BootProgram boot = loadBootProgram();
    if (boot != null) {
      bootRefresh(boot);
      emittedBytecode(boot);
      mapListJstgCrossCheck(boot);
    }
    unwrapEvaluated();
    unwrapRefusals();
    directHelpers();
    mapListThreadIdsDirect();
    mapListThreadIdsRefusals();
    mapListEmission();
    mapListExecution();
    System.out.println("wave7bootandconcsynccheck-checks " + checks);
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int failures;
    try {
      failures = run();
    } catch (Exception e) {
      System.out.println("FAIL wave7-harness: " + e);
      System.exit(1);
      return;
    }
    if (failures != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
