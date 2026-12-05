// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.prune.CanonicalJson;
import ghcjvm.compiler.prune.PruneError;
import ghcjvm.rts.Abi;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.ClassTransform;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.MethodModel;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.math.BigInteger;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.attribute.PosixFilePermissions;
import java.security.MessageDigest;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.stream.Stream;
import java.util.zip.CRC32;

/**
 * Self-hosted Stage 2 compiler bootstrap driver (Goal 0033): compiles
 * {@code native-hs/driver/SelfHostedCompilerMain.hs} and its pure-Haskell
 * compiler module closure ({@code Jstg.Json}, {@code Jstg.Ast},
 * {@code PlanModel}, {@code FinishedMethod}, {@code ModuleTailLower},
 * {@code LinkMetadata}, {@code ClassFileWriter}, {@code JarWriter},
 * {@code MetadataReachability}, {@code MetadataPrunePlan},
 * {@code EnvelopePackager}, and the {@code base}-only container/ByteString
 * shims) through the pinned frontend ({@code ghc-jvm-frontend}) and the JVM
 * compiler ({@link Admission} + {@link Main#compileModule}) into the
 * standalone self-hosted compiler executable JAR
 * ({@code .build/deliverables/ghc-on-jvm.jar}) with zero Python involvement
 * ({@code INV-COMP-006}).
 */
public final class SelfHostedBootstrapDriver {
  private SelfHostedBootstrapDriver() {}

  /*
   * Note [B3 Compiler Support Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot-path allocation discipline for the compiler support lane
   * (FrameBridge / PlanBridge / PlanCollectionBridge / Primops /
   * LocalFunctions / Wave9Region / Main driver helpers /
   * SourceDriver / SelfHostedBootstrapDriver / RefusalHistogram):
   * the entry-record key set and the digest codec are shared
   * statics (no per-entry throwaway set or HexFormat), the
   * signature-suffix check compares in place (no per-entry
   * uppercase copy), and staging cleanup gathers with an indexed
   * loop (no sorted-stream pipeline). Diagnostics and verdicts
   * are unchanged.
   */
  private static final Set<String> ENTRY_RECORD_KEYS =
      Set.of("declaring_module", "entry", "io", "schema");
  private static final HexFormat HEX = HexFormat.of();

  /** Expected 19-module closure for the self-hosted Stage 2 compiler. */
  public static final Set<String> EXPECTED_SELF_HOSTED_MODULES = Set.of(
      "ClassFileWriter",
      "Data.ByteString",
      "Data.ByteString.Builder",
      "Data.IntMap.Strict",
      "Data.IntSet",
      "Data.Map.Strict",
      "Data.Set",
      "EnvelopePackager",
      "FinishedMethod",
      "JarWriter",
      "Jstg.Ast",
      "Jstg.Json",
      "Jstg.SrcLocRewrite",
      "LinkMetadata",
      "Main",
      "MetadataPrunePlan",
      "MetadataReachability",
      "ModuleTailLower",
      "PlanModel");

  private static final String HOST_IO_INTERNAL = "hs/main/Data/ByteString$HostIo";
  private static final ClassDesc CD_HOST_IO = ClassDesc.ofInternalName(HOST_IO_INTERNAL);
  private static final ClassDesc CD_RUNTIME_HOST_IO =
      ClassDesc.ofInternalName("ghcjvm/compiler/SelfHostedBootstrapDriver$RuntimeHostIo");
  private static final ClassDesc CD_FIBER = ClassDesc.ofInternalName("ghcjvm/rts/Fiber");

  private static final MethodTypeDesc MTD_READ_FILE =
      MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_long);
  private static final MethodTypeDesc MTD_WRITE_FILE =
      MethodTypeDesc.of(
          ConstantDescs.CD_long,
          ConstantDescs.CD_Object,
          ConstantDescs.CD_long,
          ConstantDescs.CD_Object,
          ConstantDescs.CD_long,
          ConstantDescs.CD_long);
  private static final MethodTypeDesc MTD_GET_CONTENTS =
      MethodTypeDesc.of(ConstantDescs.CD_Object);
  private static final MethodTypeDesc MTD_PUT_STR =
      MethodTypeDesc.of(
          ConstantDescs.CD_long,
          ConstantDescs.CD_Object,
          ConstantDescs.CD_long,
          ConstantDescs.CD_long);
  private static final MethodTypeDesc MTD_PRUNE_LINKS =
      MethodTypeDesc.of(
          ConstantDescs.CD_Object,
          ConstantDescs.CD_Object,
          ConstantDescs.CD_long,
          ConstantDescs.CD_long,
          ConstantDescs.CD_Object,
          ConstantDescs.CD_long,
          ConstantDescs.CD_Object,
          ConstantDescs.CD_long,
          ConstantDescs.CD_long);

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  public static int run(String[] argv) {
    Path repoRoot = Path.of(".");
    Path outJar = null;
    boolean verifyStage2 = false;
    try {
      for (int i = 0; i < argv.length; i++) {
        switch (argv[i]) {
          case "--repo-root" -> repoRoot = Path.of(argv[++i]);
          case "--out" -> outJar = Path.of(argv[++i]);
          case "--verify-stage2" -> verifyStage2 = true;
          default -> {
            System.err.println("self-hosted-bootstrap: unknown option " + argv[i]);
            return 2;
          }
        }
      }
    } catch (ArrayIndexOutOfBoundsException e) {
      System.err.println("self-hosted-bootstrap: missing option value");
      return 2;
    }
    repoRoot = repoRoot.toAbsolutePath().normalize();
    if (outJar == null) {
      outJar = repoRoot.resolve(".build/deliverables/ghc-on-jvm.jar");
    } else {
      outJar = outJar.toAbsolutePath().normalize();
    }
    try {
      BootstrapOutcome outcome = buildSelfHostedJar(repoRoot, outJar);
      System.out.println(
          "OUT " + outJar + " SHA256 " + outcome.jarSha256()
              + " MODULES " + outcome.compiledModules().size()
              + " REFUSED " + outcome.refusedCount());
      if (verifyStage2) {
        VerificationOutcome v = verifyStage1Stage2Parity(repoRoot, outJar);
        System.out.println(
            "STAGE1_SHA256 " + v.stage1Sha256()
                + " STAGE2_SHA256 " + v.stage2Sha256()
                + " STAGE1_PRUNED_SHA256 " + v.stage1PrunedSha256()
                + " STAGE2_PRUNED_SHA256 " + v.stage2PrunedSha256());
      }
      return 0;
    } catch (Exception e) {
      System.err.println("self-hosted-bootstrap: " + e.getMessage());
      return 1;
    }
  }

  /** Summary of a completed Stage 2 bootstrap build. */
  public record BootstrapOutcome(
      Path jarPath, String jarSha256, Set<String> compiledModules, int refusedCount) {}

  /** Summary of Stage 1 vs Stage 2 byte-identity verification. */
  public record VerificationOutcome(
      String stage1Sha256,
      String stage2Sha256,
      String stage1PrunedSha256,
      String stage2PrunedSha256) {}

  /**
   * Build {@code ghc-on-jvm.jar} from {@code SelfHostedCompilerMain.hs} with
   * zero Python involvement.
   */
  public static BootstrapOutcome buildSelfHostedJar(Path repoRoot, Path outJar) throws Exception {
    Path parent = outJar.toAbsolutePath().getParent();
    if (parent == null) {
      throw new IOException("output jar has no parent directory: " + outJar);
    }
    Files.createDirectories(parent);
    Path stage = Files.createTempDirectory(parent, "ghc-on-jvm-bootstrap-");
    try {
      Path jstgDir = stage.resolve("jstg");
      Path objDir = stage.resolve("obj");
      Path pyShimDir = stage.resolve("py-shims");
      Files.createDirectories(jstgDir);
      Files.createDirectories(objDir);
      createFailingPythonShims(pyShimDir);

      emitSelfHostedJstg(repoRoot, jstgDir, objDir, pyShimDir);

      List<Path> selfDocs;
      try (Stream<Path> s = Files.list(jstgDir)) {
        selfDocs = s.filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
            .sorted()
            .toList();
      }
      Set<String> emittedNames = new HashSet<>();
      for (Path p : selfDocs) {
        String fn = p.getFileName().toString();
        emittedNames.add(fn.substring(0, fn.length() - ".jstg.json".length()));
      }
      if (!emittedNames.equals(EXPECTED_SELF_HOSTED_MODULES)) {
        throw new IllegalStateException(
            "expected 19 self-hosted modules " + EXPECTED_SELF_HOSTED_MODULES
                + ", got " + emittedNames);
      }

      Path bootDocsDir = repoRoot.resolve(".build/boot-archive/docs");
      List<Path> bootDocs;
      try (Stream<Path> s = Files.list(bootDocsDir)) {
        bootDocs = s.filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
            .sorted()
            .toList();
      }
      if (bootDocs.isEmpty()) {
        throw new IllegalStateException("no boot .jstg.json documents in " + bootDocsDir);
      }

      Map<String, Doc> program = new LinkedHashMap<>();
      Map<String, Path> docPaths = new LinkedHashMap<>();
      Map<String, byte[]> docBytes = new LinkedHashMap<>();
      List<Path> allDocs = new ArrayList<>(bootDocs.size() + selfDocs.size());
      allDocs.addAll(bootDocs);
      allDocs.addAll(selfDocs);
      Main.OptSettings bootOpt = Main.OptSettings.current();
      boolean bootLint = "true".equalsIgnoreCase(System.getProperty("ghcjvm.opt.lint"));
      java.util.Set<Path> selfSet = new java.util.HashSet<>(selfDocs);
      for (Path p : allDocs) {
        byte[] bytes = Files.readAllBytes(p);
        Doc d = Reader.read(bytes);
        d = JstgOpt.run(d, bootOpt.spec,
            selfSet.contains(p) ? bootOpt.newCtx() : new OptCtx(bootLint, 4));
        if (program.put(d.module(), d) != null) {
          throw new IllegalStateException("duplicate module in bootstrap program: " + d.module());
        }
        docPaths.put(d.module(), p);
        docBytes.put(d.module(), bytes);
      }

      Admission admission = Admission.forFrozenProgram(program);
      Main.agree(program);

      Map<String, byte[]> userEntries = new TreeMap<>();
      int refusedCount = 0;
      for (Path p : selfDocs) {
        String fn = p.getFileName().toString();
        String modName = fn.substring(0, fn.length() - ".jstg.json".length());
        Doc d = program.get(modName);
        if (d == null) {
          throw new IllegalStateException("missing parsed Doc for " + modName);
        }
        for (Item item : d.bindings()) {
          switch (item) {
            case BindGroup g -> {
              for (Bind b : g.binds()) {
                Verdict v = admission.admitBind(d, b);
                if (v.refusal() != null) {
                  refusedCount++;
                  throw new IllegalStateException(
                      modName + ": refused binding " + v.id().pretty() + ": " + v.refusal());
                }
              }
            }
            case StringItem s -> {
              Verdict v = admission.admit(d, s);
              if (v.refusal() != null) {
                refusedCount++;
                throw new IllegalStateException(
                    modName + ": refused string binding " + v.id().pretty() + ": " + v.refusal());
              }
            }
          }
        }
        Map<String, byte[]> modEntries =
            Main.compileModule(admission, d, null, docPaths.get(modName), docBytes.get(modName), null);
        // D-091: codegen refusals are recorded as refused verdicts in the
        // emitted .link.json; count them so they are never silently
        // packaged as REFUSED 0.
        for (Map.Entry<String, byte[]> me : modEntries.entrySet()) {
          if (!me.getKey().endsWith(".link.json")) {
            continue;
          }
          Map<String, Object> manifest;
          try {
            Object parsed = CanonicalJson.parseCanonical(me.getValue(), me.getKey());
            if (!(parsed instanceof Map<?, ?> mm)) {
              continue;
            }
            @SuppressWarnings("unchecked")
            Map<String, Object> cast = (Map<String, Object>) mm;
            manifest = cast;
          } catch (PruneError e) {
            continue;
          }
          Object bindingsRaw = manifest.get("bindings");
          if (bindingsRaw instanceof List<?> rows) {
            for (Object row : rows) {
              if (row instanceof Map<?, ?> rm && "refused".equals(rm.get("kind"))) {
                refusedCount++;
              }
            }
          }
        }
        userEntries.putAll(modEntries);
      }

      byte[] bsClassBytes = userEntries.get("hs/main/Data/ByteString.class");
      byte[] bsLinkBytes = userEntries.get("hs/main/Data/ByteString.link.json");
      if (bsClassBytes == null || bsLinkBytes == null) {
        throw new IllegalStateException("missing hs/main/Data/ByteString emitted entries");
      }
      byte[] wiredBsClass = wireByteStringHostIo(bsClassBytes, bsLinkBytes);
      userEntries.put("hs/main/Data/ByteString.class", wiredBsClass);

      for (Map.Entry<String, byte[]> e : userEntries.entrySet()) {
        String name = e.getKey();
        if (name.startsWith("hs/") && name.endsWith(".class")) {
          String internalName = name.substring(0, name.length() - ".class".length());
          Loader.check(internalName, internalName, e.getValue());
        }
      }

      userEntries.put(HOST_IO_INTERNAL + ".class", buildHostIoForwarderClass());

      EntryRecord entryRecord = EntryRecord.forMain("Main", true);
      userEntries.put(EntryRecord.ENTRY_PATH, entryRecord.toJsonBytes());

      assembleSelfHostedExecutableJar(repoRoot, userEntries, outJar);
      String sha = sha256Hex(Files.readAllBytes(outJar));
      return new BootstrapOutcome(outJar, sha, Set.copyOf(emittedNames), refusedCount);
    } finally {
      deleteTree(stage);
    }
  }

  /**
   * Verify Stage 1 ({@code jvm-unknown-java25-ghc}) and Stage 2
   * ({@code ghc-on-jvm.jar}) produce byte-identical standalone JARs (both
   * unpruned and {@code --prune}) under a failing {@code python}/{@code python3}
   * PATH shim ({@code INV-COMP-006}).
   */
  public static VerificationOutcome verifyStage1Stage2Parity(Path repoRoot, Path ghcOnJvmJar)
      throws Exception {
    Path stage = Files.createTempDirectory(
        ghcOnJvmJar.toAbsolutePath().getParent(), "ghc-on-jvm-verify-");
    try {
      Path pyShimDir = stage.resolve("py-shims");
      createFailingPythonShims(pyShimDir);

      Path versionOut = stage.resolve("version.txt");
      runProcessWithFailingPython(
          repoRoot,
          pyShimDir,
          List.of(
              javaBin(),
              "--enable-native-access=ALL-UNNAMED",
              "-jar",
              ghcOnJvmJar.toString(),
              "--version"),
          versionOut);
      String banner = Files.readString(versionOut, StandardCharsets.UTF_8).trim();
      if (!banner.contains("ghc-on-jvm")) {
        throw new IllegalStateException("unexpected --version banner: " + banner);
      }

      Path sampleJstg = repoRoot.resolve("tests/e2e/fixtures-finished-method/hello-main.jstg.json");
      Path stage1Cli = repoRoot.resolve(".build/native-cli/bin/jvm-unknown-java25-ghc");
      Path stage1Jar = stage.resolve("Stage1.jar");
      Path stage2Jar = stage.resolve("Stage2.jar");
      Path stage1PrunedJar = stage.resolve("Stage1Pruned.jar");
      Path stage2PrunedJar = stage.resolve("Stage2Pruned.jar");

      runProcessWithFailingPython(
          repoRoot,
          pyShimDir,
          List.of(stage1Cli.toString(), "-o", stage1Jar.toString(), sampleJstg.toString()),
          stage.resolve("s1.log"));
      runProcessWithFailingPython(
          repoRoot,
          pyShimDir,
          List.of(
              javaBin(),
              "--enable-native-access=ALL-UNNAMED",
              "-jar",
              ghcOnJvmJar.toString(),
              "--repo-root",
              repoRoot.toString(),
              "-o",
              stage2Jar.toString(),
              sampleJstg.toString()),
          stage.resolve("s2.log"));

      String s1Sha = sha256Hex(Files.readAllBytes(stage1Jar));
      String s2Sha = sha256Hex(Files.readAllBytes(stage2Jar));
      if (!s1Sha.equals(s2Sha)) {
        throw new IllegalStateException(
            "Stage 1 vs Stage 2 unpruned SHA-256 mismatch: " + s1Sha + " != " + s2Sha);
      }

      runProcessWithFailingPython(
          repoRoot,
          pyShimDir,
          List.of(
              stage1Cli.toString(), "--prune", "-o", stage1PrunedJar.toString(), sampleJstg.toString()),
          stage.resolve("s1p.log"));
      runProcessWithFailingPython(
          repoRoot,
          pyShimDir,
          List.of(
              javaBin(),
              "--enable-native-access=ALL-UNNAMED",
              "-jar",
              ghcOnJvmJar.toString(),
              "--repo-root",
              repoRoot.toString(),
              "--prune",
              "-o",
              stage2PrunedJar.toString(),
              sampleJstg.toString()),
          stage.resolve("s2p.log"));

      String s1pSha = sha256Hex(Files.readAllBytes(stage1PrunedJar));
      String s2pSha = sha256Hex(Files.readAllBytes(stage2PrunedJar));
      if (!s1pSha.equals(s2pSha)) {
        throw new IllegalStateException(
            "Stage 1 vs Stage 2 pruned SHA-256 mismatch: " + s1pSha + " != " + s2pSha);
      }

      Path runOut1 = stage.resolve("run-s2.txt");
      runProcessWithFailingPython(
          repoRoot,
          pyShimDir,
          List.of(javaBin(), "--enable-native-access=ALL-UNNAMED", "-jar", stage2Jar.toString()),
          runOut1);
      if (!"Hello JVM!\n".equals(Files.readString(runOut1, StandardCharsets.UTF_8))) {
        throw new IllegalStateException("unexpected Stage2.jar output");
      }

      Path runOut2 = stage.resolve("run-s2p.txt");
      runProcessWithFailingPython(
          repoRoot,
          pyShimDir,
          List.of(
              javaBin(), "--enable-native-access=ALL-UNNAMED", "-jar", stage2PrunedJar.toString()),
          runOut2);
      if (!"Hello JVM!\n".equals(Files.readString(runOut2, StandardCharsets.UTF_8))) {
        throw new IllegalStateException("unexpected Stage2Pruned.jar output");
      }

      return new VerificationOutcome(s1Sha, s2Sha, s1pSha, s2pSha);
    } finally {
      deleteTree(stage);
    }
  }

  private static String javaBin() {
    String javaHome = System.getProperty("java.home");
    if (javaHome != null && !javaHome.isEmpty()) {
      Path candidate = Path.of(javaHome, "bin", "java");
      if (Files.isExecutable(candidate)) {
        return candidate.toString();
      }
    }
    return "java";
  }

  private static void createFailingPythonShims(Path shimDir) throws IOException {
    Files.createDirectories(shimDir);
    String script = "#!/bin/sh\necho \"INV-COMP-006 violation: python invoked\" >&2\nexit 99\n";
    for (String name : PYTHON_SHIM_NAMES) {
      Path p = shimDir.resolve(name);
      Files.writeString(p, script, StandardCharsets.UTF_8);
      Files.setPosixFilePermissions(p, PosixFilePermissions.fromString("rwxr-xr-x"));
    }
  }

  private static void emitSelfHostedJstg(
      Path repoRoot, Path jstgDir, Path objDir, Path pyShimDir)
      throws IOException, InterruptedException {
    Path frontendExe = repoRoot.resolve(".build/boot-archive/frontend/bin/ghc-jvm-frontend");
    Path toolsPathFile = repoRoot.resolve(".build/boot-archive/frontend-tools-path.txt");
    String toolsDir = Files.readString(toolsPathFile, StandardCharsets.UTF_8).trim();
    List<String> cmd = List.of(
        frontendExe.toString(),
        "--jstg-out",
        jstgDir.toString(),
        "-O1",
        "-Wall",
        "-Werror",
        "-no-link",
        "-hide-all-packages",
        "-package",
        "base",
        "-i" + repoRoot.resolve("native-hs/driver/stage2-shims"),
        "-i" + repoRoot.resolve("native-hs/codegen"),
        "-i" + repoRoot.resolve("native-hs/plan"),
        "-i" + repoRoot.resolve("native-hs/jstg"),
        "-i" + repoRoot.resolve("native-hs/metadata"),
        "-i" + repoRoot.resolve("native-hs/metadata"),
        "-main-is",
        "Main",
        "-outputdir",
        objDir.toString(),
        repoRoot.resolve("native-hs/driver/SelfHostedCompilerMain.hs").toString());
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(repoRoot.toFile());
    pb.environment().clear();
    // D-096: failing Python shims precede toolsDir, matching
    // runProcessWithFailingPython.
    pb.environment().put("PATH", pyShimDir + java.io.File.pathSeparator + toolsDir);
    Path log = objDir.resolve("frontend.log");
    pb.redirectErrorStream(true);
    pb.redirectOutput(log.toFile());
    Process proc = pb.start();
    int code = proc.waitFor();
    if (code != 0) {
      throw new IOException(
          "ghc-jvm-frontend failed (exit " + code + "):\n"
              + Files.readString(log, StandardCharsets.UTF_8));
    }
  }

  private static void runProcessWithFailingPython(
      Path cwd, Path pyShimDir, List<String> cmd, Path outLog)
      throws IOException, InterruptedException {
    Path toolsPathFile = cwd.resolve(".build/boot-archive/frontend-tools-path.txt");
    String toolsDir = Files.exists(toolsPathFile)
        ? Files.readString(toolsPathFile, StandardCharsets.UTF_8).trim()
        : "/usr/bin:/bin";
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.directory(cwd.toFile());
    pb.environment().clear();
    pb.environment().put("PATH", pyShimDir + java.io.File.pathSeparator + toolsDir);
    pb.redirectErrorStream(true);
    pb.redirectOutput(outLog.toFile());
    Process proc = pb.start();
    int code = proc.waitFor();
    if (code != 0) {
      throw new IOException(
          "command failed (exit " + code + "): " + cmd + "\n"
              + Files.readString(outLog, StandardCharsets.UTF_8));
    }
  }

  /*
   * Note [B3 bridge admission allocation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The host-hook allowlist, the fiber lane array descriptors, and the
   * shim names are static constants shared by every bootstrap build;
   * the boot-link filter walks indexed loops instead of streams. Hook
   * wiring and refusal identities are unchanged.
   */
  private static final Set<String> TARGET_HOOKS = Set.of(
      "hostReadFileBa#",
      "hostWriteFileBa#",
      "hostGetContentsBa#",
      "hostPutStrBa#",
      "hostReadDirZipBa#",
      "hostPruneLinksBa#");
  private static final ClassDesc CD_OBJ_ARRAY = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_LONG_ARRAY = ConstantDescs.CD_long.arrayType();
  private static final List<String> PYTHON_SHIM_NAMES = List.of("python", "python3");

  /** Cold hook refusal: keeps message concat off the hot wire path. */
  private static IllegalStateException refuseUnknownHook(String hook) {
    return new IllegalStateException("unknown hook " + hook);
  }

  private static byte[] wireByteStringHostIo(byte[] bsClassBytes, byte[] bsLinkBytes)
      throws Json.Refused {
    Map<String, Object> manifest =
        Json.obj(Json.parse(bsLinkBytes, Json.MAX_MANIFEST_DEPTH), "Data.ByteString.link.json");
    List<Object> bindings = Json.arr(manifest.get("bindings"), "Data.ByteString.bindings");
    Map<String, String> methodToHook = new HashMap<>();
    Set<String> targetHooks = TARGET_HOOKS;
    for (Object rowObj : bindings) {
      Map<String, Object> row = Json.obj(rowObj, "binding");
      Map<String, Object> id = Json.obj(row.get("id"), "binding.id");
      String name = Json.str(id.get("name"), "binding.id.name");
      if (targetHooks.contains(name)) {
        long label = Json.num(row.get("label"), "binding.label");
        methodToHook.put("b" + label, name);
      }
    }
    if (methodToHook.size() != targetHooks.size()) {
      throw new IllegalStateException(
          "expected all 6 host*Ba# hooks in Data.ByteString.link.json, found " + methodToHook);
    }

    ClassFile cf = ClassFile.of();
    ClassModel model = cf.parse(bsClassBytes);
    ClassTransform transform = (builder, element) -> {
      if (element instanceof MethodModel mm
          && methodToHook.containsKey(mm.methodName().stringValue())) {
        String hook = methodToHook.get(mm.methodName().stringValue());
        builder.withMethodBody(
            mm.methodName(),
            mm.methodType(),
            mm.flags().flagsMask(),
            cb -> emitHookCall(cb, hook));
      } else {
        builder.with(element);
      }
    };
    return cf.transformClass(model, transform);
  }

  private static void emitHookCall(CodeBuilder cb, String hook) {
    switch (hook) {
      case "hostReadFileBa#" -> {
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_0();
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_0();
        cb.aaload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_0();
        cb.laload();
        cb.invokestatic(CD_HOST_IO, "readFileBa", MTD_READ_FILE);
        cb.aastore();
        cb.iconst_2();
        cb.ireturn();
      }
      case "hostReadDirZipBa#" -> {
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_0();
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_0();
        cb.aaload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_0();
        cb.laload();
        cb.invokestatic(CD_HOST_IO, "readDirZipBa", MTD_READ_FILE);
        cb.aastore();
        cb.iconst_2();
        cb.ireturn();
      }
      case "hostWriteFileBa#" -> {
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_0();
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_0();
        cb.aaload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_0();
        cb.laload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_1();
        cb.aaload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_1();
        cb.laload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_2();
        cb.laload();
        cb.invokestatic(CD_HOST_IO, "writeFileBa", MTD_WRITE_FILE);
        cb.lastore();
        cb.iconst_2();
        cb.ireturn();
      }
      case "hostGetContentsBa#" -> {
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_0();
        cb.invokestatic(CD_HOST_IO, "getContentsBa", MTD_GET_CONTENTS);
        cb.aastore();
        cb.iconst_2();
        cb.ireturn();
      }
      case "hostPutStrBa#" -> {
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_0();
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_0();
        cb.aaload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_0();
        cb.laload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_1();
        cb.laload();
        cb.invokestatic(CD_HOST_IO, "putStrBa", MTD_PUT_STR);
        cb.lastore();
        cb.iconst_2();
        cb.ireturn();
      }
      case "hostPruneLinksBa#" -> {
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_0();
        // b1, o1, l1
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_0();
        cb.aaload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_0();
        cb.laload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_1();
        cb.laload();
        // p2, l2
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_1();
        cb.aaload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_2();
        cb.laload();
        // b3, o3, l3
        cb.aload(1);
        cb.getfield(CD_FIBER, "r", CD_OBJ_ARRAY);
        cb.iconst_2();
        cb.aaload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_3();
        cb.laload();
        cb.aload(1);
        cb.getfield(CD_FIBER, "w", CD_LONG_ARRAY);
        cb.iconst_4();
        cb.laload();
        cb.invokestatic(CD_HOST_IO, "pruneLinksBa", MTD_PRUNE_LINKS);
        cb.aastore();
        cb.iconst_2();
        cb.ireturn();
      }
      default -> throw refuseUnknownHook(hook);
    }
  }

  private static byte[] buildHostIoForwarderClass() {
    int pubStatic = ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC;
    return ClassFile.of().build(
        CD_HOST_IO,
        clb -> {
          clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
          clb.withMethodBody("readFileBa", MTD_READ_FILE, pubStatic, cb -> {
            cb.aload(0);
            cb.lload(1);
            cb.invokestatic(CD_RUNTIME_HOST_IO, "hostReadFileBa", MTD_READ_FILE);
            cb.areturn();
          });
          clb.withMethodBody("readDirZipBa", MTD_READ_FILE, pubStatic, cb -> {
            cb.aload(0);
            cb.lload(1);
            cb.invokestatic(CD_RUNTIME_HOST_IO, "hostReadDirZipBa", MTD_READ_FILE);
            cb.areturn();
          });
          clb.withMethodBody("writeFileBa", MTD_WRITE_FILE, pubStatic, cb -> {
            cb.aload(0);
            cb.lload(1);
            cb.aload(3);
            cb.lload(4);
            cb.lload(6);
            cb.invokestatic(CD_RUNTIME_HOST_IO, "hostWriteFileBa", MTD_WRITE_FILE);
            cb.lreturn();
          });
          clb.withMethodBody("getContentsBa", MTD_GET_CONTENTS, pubStatic, cb -> {
            cb.invokestatic(CD_RUNTIME_HOST_IO, "hostGetContentsBa", MTD_GET_CONTENTS);
            cb.areturn();
          });
          clb.withMethodBody("putStrBa", MTD_PUT_STR, pubStatic, cb -> {
            cb.aload(0);
            cb.lload(1);
            cb.lload(3);
            cb.invokestatic(CD_RUNTIME_HOST_IO, "hostPutStrBa", MTD_PUT_STR);
            cb.lreturn();
          });
          clb.withMethodBody("pruneLinksBa", MTD_PRUNE_LINKS, pubStatic, cb -> {
            cb.aload(0);
            cb.lload(1);
            cb.lload(3);
            cb.aload(5);
            cb.lload(6);
            cb.aload(8);
            cb.lload(9);
            cb.lload(11);
            cb.invokestatic(CD_RUNTIME_HOST_IO, "hostPruneLinksBa", MTD_PRUNE_LINKS);
            cb.areturn();
          });
        });
  }

  // ------------------------------------------------------------------ Runtime HostIo implementations

  /**
   * Standalone runtime helper class packaged inside {@code ghc-on-jvm.jar}.
   * Isolated from the outer bootstrap driver so its constant pool references
   * only {@code java.*}, {@link ByteArray}, {@link CanonicalJson}, and
   * {@link PruneError}.
   */
  public static final class RuntimeHostIo {
    private RuntimeHostIo() {}

    private static String decodePath(Object pathBaObj, long pathLen) {
      byte[] raw = ((ByteArray) pathBaObj).payload();
      return new String(raw, 0, (int) pathLen, StandardCharsets.UTF_8);
    }

    private static ByteArray okStatus(byte[] payload) {
      ByteArray out = new ByteArray(payload.length + 1);
      out.writeInt8(0, (byte) 1);
      for (int i = 0; i < payload.length; i++) {
        out.writeInt8(i + 1, payload[i]);
      }
      return out.freeze();
    }

    private static ByteArray errStatus(String msg) {
      byte[] raw = msg.getBytes(StandardCharsets.UTF_8);
      ByteArray out = new ByteArray(raw.length + 1);
      out.writeInt8(0, (byte) 0);
      for (int i = 0; i < raw.length; i++) {
        out.writeInt8(i + 1, raw[i]);
      }
      return out.freeze();
    }

    private static byte[] slice(Object baObj, long off, long len) {
      byte[] raw = ((ByteArray) baObj).payload();
      int o = (int) off;
      int l = (int) len;
      if (o == 0 && l == raw.length) {
        return raw;
      }
      byte[] copy = new byte[l];
      System.arraycopy(raw, o, copy, 0, l);
      return copy;
    }

    /** Runtime hook for {@code Data.ByteString.hostReadFileBa#}. */
    public static Object hostReadFileBa(Object pathBaObj, long pathLen) {
      String path = decodePath(pathBaObj, pathLen);
      try {
        return okStatus(Files.readAllBytes(Path.of(path)));
      } catch (Exception e) {
        return errStatus(path + ": " + e.getMessage());
      }
    }

    /** Runtime hook for {@code Data.ByteString.hostWriteFileBa#}. */
    public static long hostWriteFileBa(
        Object pathBaObj, long pathLen, Object contentBaObj, long contentOff, long contentLen) {
      String path = decodePath(pathBaObj, pathLen);
      try {
        Path target = Path.of(path).toAbsolutePath();
        if (target.getParent() != null) {
          Files.createDirectories(target.getParent());
        }
        Files.write(target, slice(contentBaObj, contentOff, contentLen));
        return 0L;
      } catch (Exception e) {
        return 1L;
      }
    }

    /** Runtime hook for {@code Data.ByteString.hostGetContentsBa#}. */
    public static Object hostGetContentsBa() {
      try {
        return okStatus(System.in.readAllBytes());
      } catch (Exception e) {
        return errStatus("<stdin>: " + e.getMessage());
      }
    }

    /** Runtime hook for {@code Data.ByteString.hostPutStrBa#}. */
    public static long hostPutStrBa(Object contentBaObj, long contentOff, long contentLen) {
      byte[] raw = ((ByteArray) contentBaObj).payload();
      System.out.write(raw, (int) contentOff, (int) contentLen);
      System.out.flush();
      return 0L;
    }

    /** Runtime hook for {@code Data.ByteString.hostReadDirZipBa#}. */
    public static Object hostReadDirZipBa(Object pathBaObj, long pathLen) {
      String dirStr = decodePath(pathBaObj, pathLen);
      Path root = Path.of(dirStr);
      if (!Files.isDirectory(root)) {
        return errStatus("directory is missing: " + dirStr);
      }
      try {
        Path realRoot = root.toRealPath();
        Map<String, byte[]> files = new TreeMap<>();
        try (Stream<Path> s = Files.walk(realRoot)) {
          var it = s.filter(Files::isRegularFile).iterator();
          while (it.hasNext()) {
            Path p = it.next();
            String rel = realRoot.relativize(p).toString().replace('\\', '/');
            files.put(rel, Files.readAllBytes(p));
          }
        }
        List<RawZipEntry> entries = new ArrayList<>(files.size());
        for (Map.Entry<String, byte[]> e : files.entrySet()) {
          entries.add(RawZipEntry.stored(e.getKey(), e.getValue()));
        }
        return okStatus(writeRawZip(entries));
      } catch (Exception e) {
        return errStatus(dirStr + ": " + e.getMessage());
      }
    }

    /** Runtime hook for {@code Data.ByteString.hostPruneLinksBa#}. */
    public static Object hostPruneLinksBa(
        Object b1, long o1, long l1,
        Object p2, long l2,
        Object b3, long o3, long l3) {
      try {
        String storedJarPath = decodePath(p2, l2);
        List<RawZipEntry> bootEntries = readRawZip(slice(b1, o1, l1));
        List<RawZipEntry> storedEntries = readRawZip(Files.readAllBytes(Path.of(storedJarPath)));
        List<RawZipEntry> userEntries = readRawZip(slice(b3, o3, l3));

        List<RawZipEntry> bootLinks = new ArrayList<>();
        for (int bi = 0, bn = bootEntries.size(); bi < bn; bi++) {
          RawZipEntry be = bootEntries.get(bi);
          if (be.name().endsWith(".link.json")) {
            bootLinks.add(be);
          }
        }
        if (bootLinks.size() != storedEntries.size()) {
          return errStatus("stored boot links count disagrees with boot archive");
        }
        for (int i = 0; i < bootLinks.size(); i++) {
          RawZipEntry be = bootLinks.get(i);
          RawZipEntry se = storedEntries.get(i);
          if (se.method() != 0 || !se.name().endsWith(".link.json")) {
            return errStatus("stored boot link is not a STORED .link.json: " + se.name());
          }
          long crc = crc32Value(se.payload());
          if (!be.name().equals(se.name())
              || be.crc32() != crc
              || be.uncompSize() != se.payload().length) {
            return errStatus(
                "stored boot links disagree with boot archive .link.json entries (path, CRC32 or uncompressed size)");
          }
        }

        byte[] entryPayload = null;
        List<RawZipEntry> allLinks = new ArrayList<>(storedEntries);
        for (RawZipEntry ue : userEntries) {
          if (ue.name().equals("META-INF/ghcjvm/entry.json")) {
            entryPayload = ue.payload();
          } else if (ue.name().endsWith(".link.json")) {
            allLinks.add(ue);
          }
        }
        if (entryPayload == null) {
          return errStatus("pruned assembly needs META-INF/ghcjvm/entry.json");
        }

        List<RawZipEntry> pruned = pruneLinkEntries(entryPayload, allLinks);
        return okStatus(writeRawZip(pruned));
      } catch (Exception e) {
        return errStatus(e.getMessage() != null ? e.getMessage() : e.toString());
      }
    }

    @SuppressWarnings("unchecked")
    static List<RawZipEntry> pruneLinkEntries(
        byte[] entryBytes, List<RawZipEntry> linkEntries) throws PruneError {
      Map<String, Object> entryDoc =
          (Map<String, Object>) CanonicalJson.parseCanonical(entryBytes, "META-INF/ghcjvm/entry.json");
      // Same fixed-entry refusals as prune.Pruner.entryRoot: exact
      // record keys, schema 1, IO, and the recorded unnumbered
      // :Main.main root identity.
      String entryPath = "META-INF/ghcjvm/entry.json";
      if (!entryDoc.keySet().equals(ENTRY_RECORD_KEYS)) {
        throw new PruneError(entryPath + ": unsupported executable-entry record");
      }
      if (!BigInteger.valueOf(1).equals(entryDoc.get("schema"))
          || !Boolean.TRUE.equals(entryDoc.get("io"))) {
        throw new PruneError(entryPath + ": expected schema 1 IO executable entry");
      }
      Object declaringRaw = entryDoc.get("declaring_module");
      Object entryIdent = entryDoc.get("entry");
      if (!(declaringRaw instanceof String declaring) || declaring.isEmpty()
          || !(entryIdent instanceof Map<?, ?>)) {
        throw new PruneError(entryPath + ": missing declaring module or root identity");
      }
      Map<?, ?> ident = (Map<?, ?>) entryIdent;
      if (ident.size() != 5
          || !"binding".equals(ident.get("entity"))
          || !":Main".equals(ident.get("module"))
          || !"main".equals(ident.get("name"))
          || !"v".equals(ident.get("ns"))
          || !"main".equals(ident.get("unit"))) {
        throw new PruneError(entryPath + ": only the recorded unnumbered :Main.main root is supported");
      }
      String rootKey = CanonicalJson.identityKey(entryIdent, "entry root");

      // Pass 1: Build compact reachability graph one manifest at a time so
      // huge parsed JSON trees (e.g. GHC.Internal.Types) are never retained simultaneously.
      Set<String> seenModules = new HashSet<>();
      Map<String, String> ownerByBinding = new HashMap<>();
      Map<String, String[]> bindingEdges = new HashMap<>();
      Map<String, String[]> ctorChecks = new HashMap<>();
      Set<String> constructors = new HashSet<>();
      Set<String> roots = new HashSet<>();
      roots.add(rootKey);
      List<String> flushMatches = new ArrayList<>();

      Map<String, String> bindingKind = new HashMap<>();
      Map<String, Object> bindingRefsRaw = new HashMap<>();
      // D-093: raw static args indexed per declaring module (Pruner.reachable
      // precedent); a foreign module's static_defs row never satisfies a binding.
      Map<String, Map<String, Object>> staticArgsRawByMod = new HashMap<>();
      for (RawZipEntry le : linkEntries) {
        String path = le.name();
        Map<String, Object> doc =
            (Map<String, Object>) CanonicalJson.parseCanonical(le.payload(), path);
        // D-097: same preamble as prune.Pruner.readArchive.
        Object modRaw = doc.get("module");
        if (!(modRaw instanceof String mod) || mod.isEmpty()) {
          throw new PruneError(path + ": missing module name");
        }
        if (!seenModules.add(mod)) {
          throw new PruneError("duplicate manifest for module " + mod);
        }
        if (!"ghc-jvm-link".equals(doc.get("format"))
            || !BigInteger.valueOf(2).equals(doc.get("version"))) {
          throw new PruneError(path + ": expected ghc-jvm-link version 2");
        }
        Object abiRaw = doc.get("rts_abi");
        if (!(abiRaw instanceof String abi) || abi.isEmpty()) {
          throw new PruneError(path + ": missing RTS ABI");
        }
        if (!Abi.RTS_ABI.equals(abi)) {
          throw new PruneError(path + ": RTS ABI mismatch");
        }
        Object consRaw = doc.get("constructors");
        if (!(consRaw instanceof List<?> consList)) {
          throw new PruneError(path + ": constructors must be an array");
        }
        List<Object> cons = (List<Object>) consRaw;
        for (Object c : cons) {
          if (!(c instanceof Map<?, ?> cm)) {
            throw new PruneError(path + ": constructor must be an object");
          }
          Map<String, Object> cmm = (Map<String, Object>) c;
          constructors.add(CanonicalJson.identityKey(cmm.get("id"), path));
        }

        Object rawDefs = doc.get("static_defs");
        if (rawDefs instanceof List<?> rows) {
          for (Object r : rows) {
            if (r instanceof Map<?, ?> rm) {
              try {
                String k = CanonicalJson.identityKey(rm.get("id"), mod);
                // D-093: record raw args under the manifest's own module;
                // shape refused only when reached.
                staticArgsRawByMod.computeIfAbsent(mod, m -> new HashMap<>())
                    .put(k, rm.get("args"));
              } catch (PruneError ignored) {
                // Opaque unkeyable static row.
              }
            }
          }
        }

        Object bindsRaw = doc.get("bindings");
        if (!(bindsRaw instanceof List<?> bindsList)) {
          throw new PruneError(path + ": bindings must be an array");
        }
        List<Object> binds = (List<Object>) bindsRaw;
        for (Object b : binds) {
          if (!(b instanceof Map<?, ?> bmm)) {
            throw new PruneError(path + ": binding must be an object");
          }
          Map<String, Object> bm = (Map<String, Object>) b;
          Object idRaw = bm.get("id");
          if (!(idRaw instanceof Map<?, ?> idm)) {
            throw new PruneError(path + ": binding must have an object id");
          }
          Map<String, Object> id = (Map<String, Object>) idm;
          String key = CanonicalJson.identityKey(id, path);
          if (ownerByBinding.put(key, mod) != null) {
            throw new PruneError(mod + ": duplicate binding identity " + key);
          }
          if ("GHC.Internal.TopHandler".equals(mod)
              && "GHC.Internal.TopHandler".equals(id.get("module"))
              && "flushStdHandles".equals(id.get("name"))
              && !id.containsKey("ord")) {
            flushMatches.add(key);
          }
          Object kindRaw = bm.get("kind");
          bindingKind.put(key, kindRaw instanceof String s ? s : null);
          // D-092: record refs raw; missing/non-list refs refused only when
          // the binding is reached during the worklist walk below.
          bindingRefsRaw.put(key, bm.get("refs"));
        }
      }

      // Same ambiguity refusal as prune.Pruner.roots.
      if (flushMatches.size() > 1) {
        throw new IllegalArgumentException("ambiguous GHC.Internal.TopHandler.flushStdHandles root");
      }
      roots.addAll(flushMatches);

      if (!declaring.equals(ownerByBinding.get(rootKey))) {
        throw new PruneError("entry root missing or not declared by " + declaring);
      }

      Set<String> reached = new HashSet<>();
      Deque<String> work = new ArrayDeque<>(roots);
      while (!work.isEmpty()) {
        String key = work.removeFirst();
        if (!reached.add(key)) {
          continue;
        }
        if (!bindingKind.containsKey(key)) {
          throw new PruneError("reachable binding is missing: " + key);
        }
        String kind = bindingKind.get(key);
        boolean isAddr = "addr".equals(kind);
        Object refsRaw = bindingRefsRaw.get(key);
        List<String> bdeps = new ArrayList<>();
        List<String> cdeps = new ArrayList<>();
        if (isAddr) {
          if (refsRaw instanceof List<?> refs) {
            for (Object refObj : refs) {
              if (!(refObj instanceof Map<?, ?> ref)) {
                throw new PruneError("binding " + key + " has a non-object reference");
              }
              Object entity = ref.get("entity");
              if ("binding".equals(entity)) {
                bdeps.add(CanonicalJson.identityKey(ref, key));
              } else if ("constructor".equals(entity)) {
                cdeps.add(CanonicalJson.identityKey(ref, key));
              } else {
                throw new PruneError("binding " + key + " has an unsupported reference identity");
              }
            }
          }
        } else {
          // D-092: missing refs refused only when reached.
          if (!(refsRaw instanceof List<?> refs)) {
            throw new PruneError("reachable binding " + key + " has no refs array");
          }
          for (Object refObj : refs) {
            if (!(refObj instanceof Map<?, ?> ref)) {
              throw new PruneError("binding " + key + " has a non-object reference");
            }
            Object entity = ref.get("entity");
            if ("binding".equals(entity)) {
              bdeps.add(CanonicalJson.identityKey(ref, key));
            } else if ("constructor".equals(entity)) {
              cdeps.add(CanonicalJson.identityKey(ref, key));
            } else {
              throw new PruneError("binding " + key + " has an unsupported reference identity");
            }
          }
        }
        if ("static".equals(kind)) {
          // D-093: resolve the static definition strictly within the
          // binding's declaring module (ownerByBinding is the bindingOwnerMod
          // map); a static_defs row from another module neither satisfies
          // nor overwrites it.
          String ownerMod = ownerByBinding.get(key);
          Map<String, Object> ownDefs =
              ownerMod == null ? Map.of() : staticArgsRawByMod.getOrDefault(ownerMod, Map.of());
          if (!ownDefs.containsKey(key)) {
            throw new PruneError("missing static definition for " + key);
          }
          Object argsRaw = ownDefs.get(key);
          // D-093: missing/non-list args refused only when reached.
          if (!(argsRaw instanceof List<?> argList)) {
            throw new PruneError("static definition " + key + " has no args array");
          }
          for (Object argObj : argList) {
            if (argObj instanceof Map<?, ?> am) {
              Object st = am.get("static");
              if (st instanceof Map<?, ?> stm
                  && "binding".equals(stm.get("entity"))
                  && !"constructor".equals(am.get("kind"))) {
                bdeps.add(CanonicalJson.identityKey(stm, key));
              }
            }
          }
        }
        for (String ck : cdeps) {
          if (!constructors.contains(ck)) {
            throw new PruneError("missing constructor " + ck);
          }
        }
        bindingEdges.put(key, bdeps.toArray(String[]::new));
        if (!cdeps.isEmpty()) {
          ctorChecks.put(key, cdeps.toArray(String[]::new));
        }
        work.addAll(bdeps);
      }

      // Free temporary graph structures before Pass 2.
      bindingEdges.clear();
      ctorChecks.clear();
      constructors.clear();
      ownerByBinding.clear();

      // Pass 2: Filter and render one manifest at a time.
      List<RawZipEntry> out = new ArrayList<>(linkEntries.size());
      for (RawZipEntry le : linkEntries) {
        String path = le.name();
        Map<String, Object> doc =
            (Map<String, Object>) CanonicalJson.parseCanonical(le.payload(), path);
        List<Object> binds = (List<Object>) doc.get("bindings");
        List<Object> keptBinds = new ArrayList<>(binds.size());
        for (Object b : binds) {
          Map<String, Object> bm = (Map<String, Object>) b;
          if (reached.contains(CanonicalJson.identityKey(bm.get("id"), path))) {
            keptBinds.add(b);
          }
        }
        doc.put("bindings", keptBinds);
        Object rawDefs = doc.get("static_defs");
        if (rawDefs instanceof List<?> rows) {
          List<Object> keptDefs = new ArrayList<>(rows.size());
          for (Object r : rows) {
            if (!(r instanceof Map<?, ?> rm)) {
              keptDefs.add(r);
              continue;
            }
            try {
              String k = CanonicalJson.identityKey(rm.get("id"), path);
              if (reached.contains(k)) {
                keptDefs.add(r);
              }
            } catch (PruneError e) {
              keptDefs.add(r);
            }
          }
          doc.put("static_defs", keptDefs);
        }
        byte[] rendered = CanonicalJson.render(doc).getBytes(StandardCharsets.UTF_8);
        out.add(RawZipEntry.stored(path, rendered));
      }
      return out;
    }

    static record RawZipEntry(
        String name, int method, long crc32, long uncompSize, byte[] payload) {
      static RawZipEntry stored(String name, byte[] payload) {
        return new RawZipEntry(name, 0, crc32Value(payload), payload.length, payload);
      }
    }

    static long crc32Value(byte[] bytes) {
      CRC32 c = new CRC32();
      c.update(bytes);
      return c.getValue();
    }

    static List<RawZipEntry> readRawZip(byte[] bytes) throws IOException {
      ByteBuffer buf = ByteBuffer.wrap(bytes).order(ByteOrder.LITTLE_ENDIAN);
      int eocdPos = -1;
      int minPos = Math.max(0, bytes.length - 65557);
      for (int pos = bytes.length - 22; pos >= minPos; pos--) {
        if (buf.getInt(pos) == 0x06054b50) {
          int commentLen = buf.getShort(pos + 20) & 0xffff;
          if (pos + 22 + commentLen == bytes.length) {
            eocdPos = pos;
            break;
          }
        }
      }
      if (eocdPos < 0) {
        throw new IOException("EOCD signature not found");
      }
      int count = buf.getShort(eocdPos + 10) & 0xffff;
      int cdSize = buf.getInt(eocdPos + 12);
      int cdOffset = buf.getInt(eocdPos + 16);
      List<RawZipEntry> out = new ArrayList<>(count);
      int cur = cdOffset;
      for (int i = 0; i < count; i++) {
        if (buf.getInt(cur) != 0x02014b50) {
          throw new IOException("bad central directory signature");
        }
        int method = buf.getShort(cur + 10) & 0xffff;
        long crc = buf.getInt(cur + 16) & 0xffffffffL;
        int compSize = buf.getInt(cur + 20);
        long uncompSize = buf.getInt(cur + 24) & 0xffffffffL;
        int nameLen = buf.getShort(cur + 28) & 0xffff;
        int extraLen = buf.getShort(cur + 30) & 0xffff;
        int commentLen = buf.getShort(cur + 32) & 0xffff;
        int lfhOffset = buf.getInt(cur + 42);
        String name = new String(bytes, cur + 46, nameLen, StandardCharsets.UTF_8);
        cur += 46 + nameLen + extraLen + commentLen;

        if (buf.getInt(lfhOffset) != 0x04034b50) {
          throw new IOException("bad local file header signature for " + name);
        }
        int lfhNameLen = buf.getShort(lfhOffset + 26) & 0xffff;
        int lfhExtraLen = buf.getShort(lfhOffset + 28) & 0xffff;
        int dataStart = lfhOffset + 30 + lfhNameLen + lfhExtraLen;
        byte[] payload = new byte[compSize];
        System.arraycopy(bytes, dataStart, payload, 0, compSize);
        out.add(new RawZipEntry(name, method, crc, uncompSize, payload));
      }
      if (cur != cdOffset + cdSize) {
        throw new IOException("central directory size mismatch");
      }
      return out;
    }

    static byte[] writeRawZip(List<RawZipEntry> entries) throws IOException {
      ByteArrayOutputStream localOut = new ByteArrayOutputStream();
      ByteArrayOutputStream cdOut = new ByteArrayOutputStream();
      for (RawZipEntry e : entries) {
        int offset = localOut.size();
        byte[] nameBytes = e.name().getBytes(StandardCharsets.UTF_8);
        int compSize = e.payload().length;

        ByteBuffer lfh = ByteBuffer.allocate(30).order(ByteOrder.LITTLE_ENDIAN);
        lfh.putInt(0x04034b50);
        lfh.putShort((short) 20);
        lfh.putShort((short) 0);
        lfh.putShort((short) e.method());
        lfh.putShort((short) 0x0000);
        lfh.putShort((short) 0x2821);
        lfh.putInt((int) e.crc32());
        lfh.putInt(compSize);
        lfh.putInt((int) e.uncompSize());
        lfh.putShort((short) nameBytes.length);
        lfh.putShort((short) 0);
        localOut.write(lfh.array());
        localOut.write(nameBytes);
        localOut.write(e.payload());

        ByteBuffer cdfh = ByteBuffer.allocate(46).order(ByteOrder.LITTLE_ENDIAN);
        cdfh.putInt(0x02014b50);
        cdfh.putShort((short) 20);
        cdfh.putShort((short) 20);
        cdfh.putShort((short) 0);
        cdfh.putShort((short) e.method());
        cdfh.putShort((short) 0x0000);
        cdfh.putShort((short) 0x2821);
        cdfh.putInt((int) e.crc32());
        cdfh.putInt(compSize);
        cdfh.putInt((int) e.uncompSize());
        cdfh.putShort((short) nameBytes.length);
        cdfh.putShort((short) 0);
        cdfh.putShort((short) 0);
        cdfh.putShort((short) 0);
        cdfh.putShort((short) 0);
        cdfh.putInt(0);
        cdfh.putInt(offset);
        cdOut.write(cdfh.array());
        cdOut.write(nameBytes);
      }

      int cdOffset = localOut.size();
      int cdSize = cdOut.size();
      ByteBuffer eocd = ByteBuffer.allocate(22).order(ByteOrder.LITTLE_ENDIAN);
      eocd.putInt(0x06054b50);
      eocd.putShort((short) 0);
      eocd.putShort((short) 0);
      eocd.putShort((short) entries.size());
      eocd.putShort((short) entries.size());
      eocd.putInt(cdSize);
      eocd.putInt(cdOffset);
      eocd.putShort((short) 0);

      ByteArrayOutputStream full =
          new ByteArrayOutputStream(localOut.size() + cdOut.size() + 22);
      localOut.writeTo(full);
      cdOut.writeTo(full);
      full.write(eocd.array());
      return full.toByteArray();
    }
  }

  private static void assembleSelfHostedExecutableJar(
      Path repoRoot, Map<String, byte[]> userMap, Path outJar) throws IOException {
    List<RuntimeHostIo.RawZipEntry> all = new ArrayList<>();
    for (Map.Entry<String, byte[]> e : userMap.entrySet()) {
      all.add(RuntimeHostIo.RawZipEntry.stored(e.getKey(), e.getValue()));
    }

    // Include RuntimeHostIo, CanonicalJson, and PruneError from .build/jvm/compiler
    Path compilerClassesDir = repoRoot.resolve(".build/jvm/compiler");
    for (String helperClass : List.of(
        "ghcjvm/compiler/SelfHostedBootstrapDriver$RuntimeHostIo.class",
        "ghcjvm/compiler/SelfHostedBootstrapDriver$RuntimeHostIo$RawZipEntry.class",
        "ghcjvm/compiler/prune/CanonicalJson.class",
        "ghcjvm/compiler/prune/CanonicalJson$Parser.class",
        "ghcjvm/compiler/prune/PruneError.class")) {
      Path p = compilerClassesDir.resolve(helperClass);
      if (Files.isRegularFile(p)) {
        all.add(RuntimeHostIo.RawZipEntry.stored(helperClass, Files.readAllBytes(p)));
      }
    }

    // Boot archive entries (excluding META-INF/MANIFEST.MF)
    List<RuntimeHostIo.RawZipEntry> boot =
        RuntimeHostIo.readRawZip(
            Files.readAllBytes(repoRoot.resolve(".build/boot-archive/boot-archive.jar")));
    for (RuntimeHostIo.RawZipEntry e : boot) {
      if (!"META-INF/MANIFEST.MF".equals(e.name())) {
        all.add(e);
      }
    }

    // RTS classes
    Path rtsDir = repoRoot.resolve(".build/jvm/rts").toRealPath();
    try (Stream<Path> s = Files.walk(rtsDir)) {
      for (Path p : s.filter(Files::isRegularFile).sorted().toList()) {
        String rel = rtsDir.relativize(p).toString().replace('\\', '/');
        all.add(RuntimeHostIo.RawZipEntry.stored(rel, Files.readAllBytes(p)));
      }
    }

    // BouncyCastle dependency entries
    List<RuntimeHostIo.RawZipEntry> dep =
        RuntimeHostIo.readRawZip(
            Files.readAllBytes(repoRoot.resolve(".build/deps/bcprov-jdk18on-1.83.jar")));
    for (RuntimeHostIo.RawZipEntry e : dep) {
      String path = e.name();
      if (!path.equals("module-info.class")
          && !path.endsWith("/module-info.class")
          && !path.equals("META-INF/MANIFEST.MF")
          && !isSignatureFile(path)
          && (path.startsWith("org/bouncycastle/")
              || path.startsWith("META-INF/versions/")
              || path.startsWith("META-INF/services/"))) {
        all.add(e);
      }
    }

    // Native assets
    Path nativeDir = repoRoot.resolve(".build/boot-archive/native").toRealPath();
    try (Stream<Path> s = Files.walk(nativeDir)) {
      for (Path p : s.filter(Files::isRegularFile).sorted().toList()) {
        String rel = nativeDir.relativize(p).toString().replace('\\', '/');
        String mapped = rel.equals("native.json") ? "META-INF/ghcjvm/native.json" : "NATIVE/" + rel;
        all.add(RuntimeHostIo.RawZipEntry.stored(mapped, Files.readAllBytes(p)));
      }
    }

    // Licenses
    Path licensesDir = repoRoot.resolve(".build/boot-archive/licenses").toRealPath();
    try (Stream<Path> s = Files.walk(licensesDir)) {
      for (Path p : s.filter(Files::isRegularFile).sorted().toList()) {
        String rel = licensesDir.relativize(p).toString().replace('\\', '/');
        all.add(RuntimeHostIo.RawZipEntry.stored(
            "META-INF/ghcjvm/licenses/" + rel, Files.readAllBytes(p)));
      }
    }

    all.sort(Comparator.comparing(RuntimeHostIo.RawZipEntry::name));
    String manifestText =
        "Manifest-Version: 1.0\r\n"
            + "Main-Class: ghcjvm.rts.JarMain\r\n"
            + "Enable-Native-Access: ALL-UNNAMED\r\n"
            + "Multi-Release: true\r\n"
            + "\r\n";
    List<RuntimeHostIo.RawZipEntry> withManifest = new ArrayList<>(all.size() + 1);
    withManifest.add(RuntimeHostIo.RawZipEntry.stored(
        "META-INF/MANIFEST.MF", manifestText.getBytes(StandardCharsets.UTF_8)));
    withManifest.addAll(all);

    byte[] jarBytes = RuntimeHostIo.writeRawZip(withManifest);
    Path tmp = Files.createTempFile(outJar.getParent(), outJar.getFileName() + ".", ".tmp");
    try {
      Files.write(tmp, jarBytes);
      Files.move(tmp, outJar, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
    } finally {
      Files.deleteIfExists(tmp);
    }
  }

  private static boolean isSignatureFile(String path) {
    if (!path.startsWith("META-INF/")) {
      return false;
    }
    if (path.startsWith("META-INF/SIG-")) {
      return true;
    }
    int dot = path.lastIndexOf('.');
    if (dot < 0) {
      return false;
    }
    // B3 Compiler Support Perf: case-insensitive in-place suffix match,
    // no per-entry substring plus uppercase copy (same accepted set).
    int extStart = dot + 1;
    return path.regionMatches(true, extStart, "SF", 0, 2) && path.length() == extStart + 2
        || path.regionMatches(true, extStart, "DSA", 0, 3) && path.length() == extStart + 3
        || path.regionMatches(true, extStart, "RSA", 0, 3) && path.length() == extStart + 3
        || path.regionMatches(true, extStart, "EC", 0, 2) && path.length() == extStart + 2;
  }

  private static String sha256Hex(byte[] bytes) throws Exception {
    return HEX.formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static void deleteTree(Path root) {
    if (root == null || !Files.exists(root)) {
      return;
    }
    try (Stream<Path> s = Files.walk(root)) {
      // B3 Compiler Support Perf: indexed gather plus one reverse sort,
      // no sorted-stream pipeline on this cleanup path.
      List<Path> paths = new ArrayList<>();
      for (Path p : (Iterable<Path>) s::iterator) {
        paths.add(p);
      }
      paths.sort(Comparator.reverseOrder());
      for (int i = 0, n = paths.size(); i < n; i++) {
        Files.deleteIfExists(paths.get(i));
      }
    } catch (IOException ignored) {
      // Best-effort cleanup of owned staging tree.
    }
  }
}
