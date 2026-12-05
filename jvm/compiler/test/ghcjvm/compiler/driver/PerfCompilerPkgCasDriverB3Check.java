// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.io.IOException;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Optional;

/**
 * Focused discriminators for the perf lane
 * {@code perf-compiler-pkgcas-driver-b3}: compiler BootArchive,
 * DriverPipeline, PkgCas cache, and resident source worker optimization.
 *
 * <ul>
 *   <li>regression: the B3 seams exist only with the slice (single-read
 *       plan path, shared sorted args core, direct snapshot install,
 *       formatter-free escaper, manual CLI spellings, locale-free hex
 *       compare, presized argv builders), and the prior
 *       streaming-digest pins still hold. The introducing commit's
 *       parent has no slice marker.</li>
 *   <li>positive (+): quote/hex/opt/cli spellings are byte-identical to
 *       hardcoded expectations; single-read plans derive keys identical
 *       to the per-probe reference; snapshot reads, argv shapes, and
 *       bound-archive discovery observe identical outcomes; every hot
 *       helper stays under the 325 B C2 cliff.</li>
 *   <li>negative (-): corrupt/truncated/missing entries, malformed or
 *       duplicate documents, self imports, tampered archives, and bad
 *       CLI spellings refuse fail-closed with the exact legacy
 *       messages; benchmarks and forbidden lanes stay untouched.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 300 java -Xverify:all -cp
 * <rts>:<compiler>:<compiler-test> ghcjvm.compiler.driver.
 * PerfCompilerPkgCasDriverB3Check}. Every leg is bounded; any hang
 * fails via the outer timeout.
 *
 * <p>See Note [Driver boot publish throughput] in {@code Resources}.
 */
public final class PerfCompilerPkgCasDriverB3Check {
  private static int cases = 0;

  private PerfCompilerPkgCasDriverB3Check() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("perf-pkgcas-driver-b3-");
    try {
      regressionSeams();
      regressionStreamingPins();
      positiveQuote();
      positiveAsciiHex();
      positiveOptAndCli(scratch);
      positivePlanSingleRead(scratch);
      positiveModuleKeysAndCompile(scratch);
      positiveSnapshotAndArgv(scratch);
      positiveBootDiscover(scratch);
      negativePlanRefusals(scratch);
      negativeEntryRefusals(scratch);
      negativeBootArchiveRefusals(scratch);
      negativeWorkerAndCliRefusals();
      budgetHotHelpers();
      System.out.println("perf-compiler-pkgcas-driver-b3-cases " + cases);
    } finally {
      deleteTree(scratch);
    }
  }

  // -- regression: slice-only seams -------------------------------------

  /** Every B3 seam exists only with the slice. */
  private static void regressionSeams() throws Exception {
    Path dir = repoRoot().resolve("jvm/compiler/src/ghcjvm/compiler/driver");
    seam(dir, "PkgCasDriverCache.java", "readDocView");
    seam(dir, "PkgCasDriverCache.java", "parseBytes");
    seam(dir, "PkgCasModuleCache.java", "sortedValidatedArgs");
    seam(dir, "PkgCasModuleCache.java", "cacheKeySortedArgs");
    seam(dir, "PkgCasIncCache.java", "one clone out");
    seam(dir, "PkgCasIncCache.java", "one pass");
    seam(dir, "DriverPipeline.java", "Exact capacity");
    seam(dir, "SourceCompile.java", "exactly presized");
    seam(dir, "ResidentSourceWorker.java", "QUOTE_HEX");
    seam(dir, "BootArchive.java", "asciiHexEqualsIgnoreCase");
    Path src = repoRoot().resolve("jvm/compiler/src/ghcjvm/compiler");
    seam(src, "SourceDriver.java", "isVerboseLevel");
    seam(src, "SourceDriver.java", "stemJarName");
    System.out.println("regression seams: 12/12 present");
  }

  private static void seam(Path dir, String file, String marker) throws Exception {
    String text = Files.readString(dir.resolve(file), StandardCharsets.UTF_8);
    check("regression-seam-" + file + "-" + marker.replace(' ', '-'),
        text.contains(marker), "seam missing: " + marker + " in " + file);
  }

  /**
   * The prior streaming-digest pins still hold: hot hash paths stream
   * (no heap-copy digests), so this lane never reintroduces a
   * full-buffer copy.
   */
  private static void regressionStreamingPins() throws Exception {
    Path dir = repoRoot().resolve("jvm/compiler/src/ghcjvm/compiler/driver");
    String resources = Files.readString(
        dir.resolve("Resources.java"), StandardCharsets.UTF_8);
    check("regression-pin-resources-streams", resources.contains("newInputStream"),
        "Resources file hasher must stream");
    check("regression-pin-resources-no-copy",
        !resources.contains("Files.readAllBytes(file)"),
        "Resources file hasher must not materialize");
    String boot = Files.readString(
        dir.resolve("BootArchive.java"), StandardCharsets.UTF_8);
    check("regression-pin-boot-jar-streams", boot.contains("Resources.sha256Hex(jar)"),
        "BootArchive must stream the jar digest");
    check("regression-pin-boot-index-streams",
        boot.contains("Resources.sha256Hex(resources.bootlibIndex())"),
        "BootArchive must stream the index digest");
    check("regression-pin-boot-no-copy", !boot.contains("sha256Hex(jarBytes)")
        && !boot.contains("sha256Hex(indexBytes)"),
        "BootArchive must not digest a materialized copy");
    String pipeline = Files.readString(
        dir.resolve("DriverPipeline.java"), StandardCharsets.UTF_8);
    check("regression-pin-pipeline-streams",
        pipeline.contains("Resources.sha256Hex(documents.get(i))"),
        "DriverPipeline must hash documents through the streaming hasher");
  }

  // -- positive: byte-identical spellings --------------------------------

  /** The escaper output is byte-identical over a fixed corpus. */
  private static void positiveQuote() {
    check("positive-quote-empty", ResidentSourceWorker.quote("").equals("\"\""), "empty");
    check("positive-quote-plain",
        ResidentSourceWorker.quote("abc").equals("\"abc\""), "plain");
    check("positive-quote-escapes",
        ResidentSourceWorker.quote("a\"b\\c").equals("\"a\\\"b\\\\c\""), "quotes");
    check("positive-quote-controls",
        ResidentSourceWorker.quote("x\ny\tz\b\f\r").equals("\"x\\ny\\tz\\b\\f\\r\""),
        "named controls");
    check("positive-quote-nul-us",
        ResidentSourceWorker.quote("\u0000\u001f").equals("\"\\u0000\\u001f\""), "nul/us");
    check("positive-quote-bell",
        ResidentSourceWorker.quote("\u0007").equals("\"\\u0007\""), "bell");
    check("positive-quote-del-raw",
        ResidentSourceWorker.quote("\u007f").equals("\"\u007f\""), "del stays raw");
    check("positive-quote-unicode",
        ResidentSourceWorker.quote("h\u00e9llo").equals("\"h\u00e9llo\""), "unicode raw");
    // Independent cross-check: every C0 control escapes as \\u00xx with
    // lowercase hex, every other char rides through the named arms.
    for (int c = 0; c < 0x20; c++) {
      String got = ResidentSourceWorker.quote(String.valueOf((char) c));
      String want;
      switch (c) {
        case '\n': want = "\"\\n\""; break;
        case '\t': want = "\"\\t\""; break;
        case '\b': want = "\"\\b\""; break;
        case '\f': want = "\"\\f\""; break;
        case '\r': want = "\"\\r\""; break;
        default:
          want = "\"\\u00" + Character.forDigit(c >> 4, 16)
              + Character.forDigit(c & 0xF, 16) + "\"";
          break;
      }
      if (!got.equals(want)) {
        throw new IllegalStateException(
            "FAILED positive-quote-c0-" + c + ": got " + got + ", want " + want);
      }
    }
    check("positive-quote-c0-corpus", true, "all C0 controls escape");
  }

  /** The sidecar compare agrees with case-insensitive equality on hex. */
  private static void positiveAsciiHex() {
    check("positive-hex-equal-lower",
        BootArchive.asciiHexEqualsIgnoreCase("abcdef0123456789", "abcdef0123456789"), "lower");
    check("positive-hex-equal-upper",
        BootArchive.asciiHexEqualsIgnoreCase("abcdef0123456789", "ABCDEF0123456789"), "upper");
    check("positive-hex-equal-mixed",
        BootArchive.asciiHexEqualsIgnoreCase("aBcDeF0123456789", "AbCdEf0123456789"), "mixed");
    check("positive-hex-empty",
        BootArchive.asciiHexEqualsIgnoreCase("", ""), "empty equals empty");
    check("positive-hex-differs",
        !BootArchive.asciiHexEqualsIgnoreCase("abcdef0123456789", "abcdef0123456780"),
        "digit skew");
    check("positive-hex-length",
        !BootArchive.asciiHexEqualsIgnoreCase("abc", "abcd"), "length skew");
    check("positive-hex-nondigit",
        !BootArchive.asciiHexEqualsIgnoreCase("abcdef0123456789", "abcdef012345678g"),
        "non-hex digit");
    check("positive-hex-nonascii",
        !BootArchive.asciiHexEqualsIgnoreCase("abcdef0123456789", "abcdef01234567\u00e9"),
        "non-ascii digit");
  }

  /** CLI spellings normalize exactly like the regex forms they replace. */
  private static void positiveOptAndCli(Path scratch) throws Exception {
    check("positive-opt-o0", "-O0".equals(SourceDriver.normalizeOptLevel("-O0")), "-O0");
    check("positive-opt-onot", "-O0".equals(SourceDriver.normalizeOptLevel("-Onot")), "-Onot");
    check("positive-opt-o", "-O1".equals(SourceDriver.normalizeOptLevel("-O")), "-O");
    check("positive-opt-o1", "-O1".equals(SourceDriver.normalizeOptLevel("-O1")), "-O1");
    check("positive-opt-o2", "-O2".equals(SourceDriver.normalizeOptLevel("-O2")), "-O2");
    check("positive-opt-o3", "-O2".equals(SourceDriver.normalizeOptLevel("-O3")), "-O3 clamps");
    check("positive-opt-o007", "-O2".equals(SourceDriver.normalizeOptLevel("-O007")), "-O007");
    check("positive-opt-o000", "-O0".equals(SourceDriver.normalizeOptLevel("-O000")), "-O000");
    check("positive-opt-o01", "-O1".equals(SourceDriver.normalizeOptLevel("-O01")), "-O01");
    check("positive-opt-o10", "-O2".equals(SourceDriver.normalizeOptLevel("-O10")), "-O10");
    check("positive-opt-ofoo", SourceDriver.normalizeOptLevel("-Ofoo") == null, "-Ofoo null");
    check("positive-opt-oneg", SourceDriver.normalizeOptLevel("-O-1") == null, "-O-1 null");
    check("positive-opt-malformed",
        SourceDriver.checkMalformedOpt("-Ofoo") != null
            && SourceDriver.checkMalformedOpt("-O2") == null,
        "malformed gate");
    check("positive-verbose-v1", SourceDriver.isVerboseLevel("-v1"), "-v1");
    check("positive-verbose-v0", SourceDriver.isVerboseLevel("-v0"), "-v0");
    check("positive-verbose-bare", !SourceDriver.isVerboseLevel("-v"), "bare -v");
    check("positive-verbose-alpha", !SourceDriver.isVerboseLevel("-vx"), "-vx");
    check("positive-verbose-trail", !SourceDriver.isVerboseLevel("-v12a"), "-v12a");
    check("positive-verbose-case", !SourceDriver.isVerboseLevel("-V1"), "-V1");
    check("positive-stem-hs",
        "Main.jar".equals(SourceDriver.stemJarName("Main.hs")), "Main.hs");
    check("positive-stem-lhs",
        "A.lhs.jar".equals(SourceDriver.stemJarName("A.lhs")), "A.lhs keeps suffix");
    check("positive-stem-dotonly",
        ".jar".equals(SourceDriver.stemJarName(".hs")), "bare .hs");
    check("positive-resolve-direct",
        resolveProbe(scratch, "Main.hs", "Main.hs"), "direct file");
    check("positive-resolve-guess", resolveProbe(scratch, "Top", "Top.hs"), "suffix guess");
    check("positive-resolve-miss", SourceDriver.resolveSourceOperand(
        scratchCwd(scratch), "NoSuchModuleB3") == null, "miss is null");
    check("positive-run-help", SourceDriver.run(new String[] {"--help"}) == 0, "--help rc 0");
    check("positive-run-noargs", SourceDriver.run(new String[] {}) == 2, "no args rc 2");
  }

  /** Probe sources live under the check scratch, so cleanup removes them. */
  private static Path scratchCwd(Path scratch) throws Exception {
    Path cwd = scratch.resolve("cwd");
    Files.createDirectories(cwd);
    Files.write(cwd.resolve("Main.hs"),
        "main = return ()\n".getBytes(StandardCharsets.UTF_8));
    Files.write(cwd.resolve("Top.hs"),
        "module Top where\n".getBytes(StandardCharsets.UTF_8));
    return cwd;
  }

  private static boolean resolveProbe(Path scratch, String spelling, String wantFile)
      throws Exception {
    Path got = SourceDriver.resolveSourceOperand(scratchCwd(scratch), spelling);
    return got != null && got.getFileName().toString().equals(wantFile);
  }

  // -- positive: single-read plans and shared-key passes -------------------

  /**
   * The single-read plan derives keys identical to the per-probe
   * reference composition, deterministically.
   */
  private static void positivePlanSingleRead(Path scratch) throws Exception {
    Path docs = scratch.resolve("plan-docs");
    Files.createDirectories(docs);
    Path docA = writeDoc(docs, "A",
        "{\"module\":{\"name\":\"A\"},\"interface\":{\"imports\":[]}}");
    String hash32 = "0123456789abcdef0123456789abcdef";
    Path docB = writeDoc(docs, "B",
        "{\"module\":{\"name\":\"B\"},\"interface\":{\"imports\":["
            + "{\"module\":\"A\",\"hash\":\"" + hash32 + "\"}]}}");
    List<String> boots = List.of(
        "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa");
    PkgCasDriverCache.ProgramPlan plan = PkgCasDriverCache.planForDocuments(
        List.of(docA, docB), PkgCasModuleCache.JSTG_ABI_CURRENT,
        "-O1", List.of("-Wall"), boots);
    check("positive-plan-specs", plan.specs().size() == 2, "two specs");
    check("positive-plan-order",
        plan.specs().get(0).name().equals("A") && plan.specs().get(1).name().equals("B"),
        "name-sorted specs");
    String digestA = PkgCasModuleCache.sha256Hex(Files.readAllBytes(docA));
    String digestB = PkgCasModuleCache.sha256Hex(Files.readAllBytes(docB));
    check("positive-plan-digests",
        plan.moduleDigests().get("A").equals(digestA)
            && plan.moduleDigests().get("B").equals(digestB),
        "digests match reread");
    // Reference composition through the public per-probe path.
    String keyA = PkgCasModuleCache.cacheKey("A", digestA,
        PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of("-Wall"), Map.of());
    String keyB = PkgCasModuleCache.cacheKey("B", digestB,
        PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of("-Wall"),
        Map.of("A", digestA));
    check("positive-plan-keys",
        plan.moduleKeys().get("A").equals(keyA)
            && plan.moduleKeys().get("B").equals(keyB),
        "keys match reference");
    check("positive-plan-probes",
        PkgCasDriverCache.moduleNameOf(docA).equals("A")
            && PkgCasDriverCache.importsOf(docB).get("A").equals(hash32)
            && PkgCasDriverCache.importsOf(docA).isEmpty(),
        "public probes agree");
    check("positive-plan-material",
        plan.program().material().length > 0
            && plan.program().keyHex().length() == 64,
        "program entry well-formed");
    PkgCasDriverCache.ProgramPlan again = PkgCasDriverCache.planForDocuments(
        List.of(docA, docB), PkgCasModuleCache.JSTG_ABI_CURRENT,
        "-O1", List.of("-Wall"), boots);
    check("positive-plan-deterministic",
        again.program().keyHex().equals(plan.program().keyHex()), "repeat plan stable");
  }

  /**
   * The shared-copy pass compiles, hits without codegen, and derives
   * keys identical to direct references.
   */
  private static void positiveModuleKeysAndCompile(Path scratch) throws Exception {
    Path cache = scratch.resolve("mod-cache");
    String digestA = PkgCasModuleCache.sha256Hex("digest-a".getBytes(StandardCharsets.UTF_8));
    String digestB = PkgCasModuleCache.sha256Hex("digest-b".getBytes(StandardCharsets.UTF_8));
    List<PkgCasModuleCache.ModuleSpec> modules = List.of(
        new PkgCasModuleCache.ModuleSpec("A", digestA, List.of()),
        new PkgCasModuleCache.ModuleSpec("B", digestB, List.of("A")));
    int[] calls = {0};
    PkgCasModuleCache.ModuleCodegen codegen = spec -> {
      calls[0]++;
      return ("class-bytes-for-" + spec.name()).getBytes(StandardCharsets.UTF_8);
    };
    PkgCasModuleCache.CompileResult first = PkgCasModuleCache.compileModules(
        cache, PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of("-Wall"), modules, codegen);
    check("positive-compile-misses",
        first.misses() == 2 && first.hits() == 0 && calls[0] == 2, "two misses");
    check("positive-compile-artifacts",
        new String(first.artifacts().get("A"), StandardCharsets.UTF_8).equals("class-bytes-for-A")
            && new String(first.artifacts().get("B"), StandardCharsets.UTF_8)
                .equals("class-bytes-for-B"),
        "artifacts carried");
    String refA = PkgCasModuleCache.cacheKey("A", digestA,
        PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of("-Wall"), Map.of());
    String refB = PkgCasModuleCache.cacheKey("B", digestB,
        PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of("-Wall"),
        Map.of("A", refA));
    check("positive-compile-keys",
        first.keys().get("A").equals(refA) && first.keys().get("B").equals(refB),
        "keys match direct reference");
    PkgCasModuleCache.CompileResult second = PkgCasModuleCache.compileModules(
        cache, PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of("-Wall"), modules,
        spec -> {
          throw new IOException("codegen must not run on a hit");
        });
    check("positive-compile-hits",
        second.hits() == 2 && second.misses() == 0 && calls[0] == 2, "two hits, no codegen");
    check("positive-compile-hit-identical",
        java.util.Arrays.equals(second.artifacts().get("A"), first.artifacts().get("A"))
            && java.util.Arrays.equals(second.artifacts().get("B"), first.artifacts().get("B")),
        "hit bytes identical");
  }

  /**
   * Snapshot reads publish verified bytes, argv builders keep their
   * exact shapes, and the frontend argv stays byte-identical.
   */
  private static void positiveSnapshotAndArgv(Path scratch) throws Exception {
    Path cache = scratch.resolve("snap-cache");
    String digest = PkgCasModuleCache.sha256Hex("snap-mod".getBytes(StandardCharsets.UTF_8));
    String key = PkgCasModuleCache.cacheKey("S",
        digest, PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), Map.of());
    byte[] material = PkgCasModuleCache.renderMaterial("S",
        digest, PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), Map.of());
    byte[] artifact = "snap-artifact-bytes".getBytes(StandardCharsets.UTF_8);
    PkgCasModuleCache.store(cache, key, material, artifact);
    PkgCasIncCache.SnapshotCache snaps = new PkgCasIncCache.SnapshotCache();
    Optional<byte[]> first = snaps.lookup(cache, key);
    Optional<byte[]> second = snaps.lookup(cache, key);
    check("positive-snapshot-hit",
        first.isPresent() && second.isPresent()
            && java.util.Arrays.equals(first.get(), artifact)
            && java.util.Arrays.equals(second.get(), artifact),
        "disk then snapshot");
    first.get()[0] = (byte) (first.get()[0] ^ 0xFF);
    Optional<byte[]> third = snaps.lookup(cache, key);
    check("positive-snapshot-isolated",
        java.util.Arrays.equals(third.get(), artifact), "caller cannot mutate snapshot");
    snaps.invalidate(key);
    Optional<byte[]> fourth = snaps.lookup(cache, key);
    check("positive-snapshot-reread",
        fourth.isPresent() && java.util.Arrays.equals(fourth.get(), artifact), "reread clean");
    check("positive-snapshot-missing",
        snaps.lookup(cache,
            "0000000000000000000000000000000000000000000000000000000000000000")
            .isEmpty(),
        "absent key is a miss");
    // Argv shapes: exact flags in exact order, exact sizes.
    Path jar = scratch.resolve("p.jar");
    Path doc = writeDoc(scratch, "Solo",
        "{\"module\":{\"name\":\"Solo\"},\"interface\":{\"imports\":[]}}");
    Path staged = scratch.resolve("staged.jar");
    List<String> toolArgv = DriverPipeline.compileToolArgv(staged, List.of(doc), List.of(), true);
    check("positive-argv-compile",
        toolArgv.size() == 4 && toolArgv.get(0).equals("--require-entry")
            && toolArgv.get(1).equals("--jar")
            && toolArgv.get(2).endsWith("staged.jar")
            && toolArgv.get(3).endsWith("Solo.jstg.json"),
        "compile tool argv shape");
    List<String> asmArgv = DriverPipeline.assembleToolArgv(
        fakeResources(scratch), jar, staged, List.of());
    check("positive-argv-assemble",
        asmArgv.size() == 12 && asmArgv.get(0).equals("--program")
            && asmArgv.get(1).endsWith("p.jar")
            && asmArgv.get(asmArgv.size() - 2).equals("--out"),
        "assembly tool argv shape");
    SourceDriver.Request request = fakeRequest(scratch);
    List<String> frontendArgv = SourceCompile.frontendArgv(
        fakeResources(scratch), SourceCompile.identify("Main.hs", scratchCwd(scratch)),
        "-O1", false, true, List.of(), scratch.resolve("jstg"), scratch.resolve("ghc"));
    check("positive-argv-frontend",
        frontendArgv.size() == 9 && frontendArgv.get(0).endsWith("frontend")
            && frontendArgv.contains("-no-link")
            && frontendArgv.get(frontendArgv.size() - 1).equals("Main.hs")
            && !frontendArgv.contains("-v0"),
        "frontend argv shape");
    List<String> quietArgv = SourceCompile.frontendArgv(
        fakeResources(scratch), SourceCompile.identify("Main.hs", scratchCwd(scratch)),
        "-O1", false, false, List.of(), scratch.resolve("jstg"), scratch.resolve("ghc"));
    check("positive-argv-quiet",
        quietArgv.size() == 10 && quietArgv.get(quietArgv.size() - 1).equals("-v0"),
        "quiet argv carries -v0");
    if (request == null) {
      throw new IllegalStateException("FAILED positive-argv-request: null request");
    }
    cases++;
    System.out.println("ok perf-pkgcas-driver-b3-positive-argv-request-built");
  }

  /** A bound archive discovers; every mismatch resolves to absent. */
  private static void positiveBootDiscover(Path scratch) throws Exception {
    FakeTree tree = FakeTree.create(scratch, Map.of());
    check("positive-boot-present",
        BootArchive.discover(tree.resources).orElse(null) != null
            && BootArchive.discover(tree.resources).get().equals(tree.jar.toAbsolutePath()),
        "valid archive discovers");
  }

  // -- negative: fail-closed refusals --------------------------------------

  /** Malformed plans refuse with the exact legacy messages. */
  private static void negativePlanRefusals(Path scratch) throws Exception {
    Path docs = scratch.resolve("neg-docs");
    Files.createDirectories(docs);
    try {
      PkgCasDriverCache.planForDocuments(List.of(),
          PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), List.of());
      throw new IllegalStateException("FAILED negative-plan-empty: empty docs planned");
    } catch (IllegalArgumentException expected) {
      check("negative-plan-empty",
          expected.getMessage().contains("must not be empty"), "empty refuses");
    }
    Path notJson = writeDoc(docs, "Bad", "this is not json{{{");
    try {
      PkgCasDriverCache.planForDocuments(List.of(notJson),
          PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), List.of());
      throw new IllegalStateException("FAILED negative-plan-json: malformed doc planned");
    } catch (IOException expected) {
      check("negative-plan-json",
          expected.getMessage().contains("is not JSON"), "malformed refuses");
    }
    Path noName = writeDoc(docs, "NoName", "{\"interface\":{\"imports\":[]}}");
    try {
      PkgCasDriverCache.planForDocuments(List.of(noName),
          PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), List.of());
      throw new IllegalStateException("FAILED negative-plan-noname: nameless doc planned");
    } catch (IOException expected) {
      check("negative-plan-noname",
          expected.getMessage().contains("no module"), "nameless refuses");
    }
    Path dup1 = writeDoc(docs, "DupA", "{\"module\":{\"name\":\"D\"},\"interface\":{}}");
    Path dup2 = writeDoc(docs, "DupB", "{\"module\":{\"name\":\"D\"},\"interface\":{}}");
    try {
      PkgCasDriverCache.planForDocuments(List.of(dup1, dup2),
          PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), List.of());
      throw new IllegalStateException("FAILED negative-plan-dup: duplicate planned");
    } catch (IOException expected) {
      check("negative-plan-dup",
          expected.getMessage().contains("duplicate module"), "duplicate refuses");
    }
    Path self = writeDoc(docs, "Self",
        "{\"module\":{\"name\":\"S\"},\"interface\":{\"imports\":[{\"module\":\"S\",\"hash\":\""
            + "0123456789abcdef0123456789abcdef" + "\"}]}}");
    try {
      PkgCasDriverCache.planForDocuments(List.of(self),
          PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), List.of());
      throw new IllegalStateException("FAILED negative-plan-self: self import planned");
    } catch (IOException expected) {
      check("negative-plan-self",
          expected.getMessage().contains("imports itself"), "self import refuses");
    }
    Path badRow = writeDoc(docs, "BadRow",
        "{\"module\":{\"name\":\"R\"},\"interface\":{\"imports\":[{\"module\":\"Q\"}]}}");
    try {
      PkgCasDriverCache.planForDocuments(List.of(badRow),
          PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), List.of());
      throw new IllegalStateException("FAILED negative-plan-row: bad row planned");
    } catch (IOException expected) {
      check("negative-plan-row",
          expected.getMessage().contains("lacks module/hash"), "bad row refuses");
    }
  }

  /** Corrupt entries refuse; missing entries miss; bad inputs throw. */
  private static void negativeEntryRefusals(Path scratch) throws Exception {
    Path cache = scratch.resolve("neg-cache");
    String digest = PkgCasModuleCache.sha256Hex("neg-mod".getBytes(StandardCharsets.UTF_8));
    String key = PkgCasModuleCache.cacheKey("N",
        digest, PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), Map.of());
    byte[] material = PkgCasModuleCache.renderMaterial("N",
        digest, PkgCasModuleCache.JSTG_ABI_CURRENT, "-O1", List.of(), Map.of());
    byte[] artifact = "neg-artifact".getBytes(StandardCharsets.UTF_8);
    PkgCasModuleCache.store(cache, key, material, artifact);
    Path entry = cache.resolve(key + ".pkgmod");
    byte[] raw = Files.readAllBytes(entry);
    byte[] flipped = raw.clone();
    flipped[flipped.length - 1] = (byte) (flipped[flipped.length - 1] ^ 0xFF);
    Files.write(entry, flipped);
    try {
      PkgCasModuleCache.lookup(cache, key);
      throw new IllegalStateException("FAILED negative-entry-flip: bit-flip admitted");
    } catch (PkgCasModuleCache.CacheCorruptException expected) {
      check("negative-entry-flip",
          expected.stage().equals(PkgCasModuleCache.STAGE_DIGEST), "flip refuses at digest");
    }
    Files.write(entry, raw);
    Files.write(entry, java.util.Arrays.copyOf(raw, 10));
    try {
      PkgCasModuleCache.lookup(cache, key);
      throw new IllegalStateException("FAILED negative-entry-trunc: truncation admitted");
    } catch (PkgCasModuleCache.CacheCorruptException expected) {
      check("negative-entry-trunc",
          expected.stage().equals(PkgCasModuleCache.STAGE_BOUNDS), "truncation refuses");
    }
    Files.write(entry, raw);
    check("negative-entry-missing",
        PkgCasModuleCache.lookup(cache,
            "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff")
            .isEmpty(),
        "absent key misses");
    try {
      PkgCasModuleCache.lookup(cache, "not-hex");
      throw new IllegalStateException("FAILED negative-entry-key: bad key admitted");
    } catch (IllegalArgumentException expected) {
      check("negative-entry-key", true, "bad key throws");
    }
    try {
      PkgCasModuleCache.compileModules(cache, PkgCasModuleCache.JSTG_ABI_CURRENT,
          "-O1", List.of(),
          List.of(new PkgCasModuleCache.ModuleSpec("Z", digest, List.of("Ghost"))),
          spec -> new byte[] {1});
      throw new IllegalStateException("FAILED negative-entry-unknowndep: unknown dep admitted");
    } catch (IllegalArgumentException expected) {
      check("negative-entry-unknowndep",
          expected.getMessage().contains("unknown dependency"), "unknown dep throws");
    }
    try {
      new PkgCasIncCache.SnapshotCache().lookup(cache, "nope");
      throw new IllegalStateException("FAILED negative-entry-snapkey: bad key admitted");
    } catch (IllegalArgumentException expected) {
      check("negative-entry-snapkey", true, "snapshot bad key throws");
    }
  }

  /** Every archive mismatch resolves to absent, never an exception. */
  private static void negativeBootArchiveRefusals(Path scratch) throws Exception {
    FakeTree tree = FakeTree.create(scratch, Map.of());
    check("negative-boot-baseline",
        BootArchive.discover(tree.resources).isPresent(), "baseline present");
    Files.write(tree.jar, new byte[] {1, 2, 3, 4},
        java.nio.file.StandardOpenOption.APPEND);
    check("negative-boot-tampered",
        BootArchive.discover(tree.resources).isEmpty(), "tampered jar absent");
    Files.write(tree.jar, tree.jarBytes);
    tree.writeManifest("boot-archive-manifest/1", tree.jarSha, tree.indexSha, Map.of());
    check("negative-boot-version",
        BootArchive.discover(tree.resources).isEmpty(), "wrong version absent");
    tree.writeManifest("boot-archive-manifest/2", tree.jarSha, tree.indexSha, Map.of());
    Files.delete(tree.shaFile);
    check("negative-boot-sidecar",
        BootArchive.discover(tree.resources).isEmpty(), "missing sidecar absent");
    Files.writeString(tree.shaFile, tree.jarSha + "\n", StandardCharsets.UTF_8);
    Files.write(tree.resources.bootlibIndex(), new byte[] {9},
        java.nio.file.StandardOpenOption.APPEND);
    check("negative-boot-drift",
        BootArchive.discover(tree.resources).isEmpty(), "drifted index absent");
    Files.write(tree.resources.bootlibIndex(), tree.indexBytes);
    FakeTree skew = FakeTree.create(scratch, Map.of("compiler.jar",
        "0000000000000000000000000000000000000000000000000000000000000000"));
    skew.writeManifest("boot-archive-manifest/2", skew.jarSha, skew.indexSha,
        Map.of("compiler.jar",
            "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff"));
    check("negative-boot-skew",
        BootArchive.discover(skew.resources).isEmpty(), "producer skew absent");
    Files.write(tree.manifestFile, new byte[] {0, 1, 2, 3});
    check("negative-boot-nonjson",
        BootArchive.discover(tree.resources).isEmpty(), "non-JSON manifest absent");
  }

  /** Worker and CLI surfaces refuse bad inputs without side effects. */
  private static void negativeWorkerAndCliRefusals() throws Exception {
    try {
      ResidentSourceWorker.quote(null);
      throw new IllegalStateException("FAILED negative-worker-null: null quoted");
    } catch (NullPointerException expected) {
      check("negative-worker-null", true, "null quote NPEs");
    }
    try {
      SourceDriver.isVerboseLevel(null);
      throw new IllegalStateException("FAILED negative-cli-null: null matched");
    } catch (NullPointerException expected) {
      check("negative-cli-null", true, "null verbose NPEs");
    }
    check("negative-cli-unknown",
        SourceDriver.run(new String[] {"--bogus-b3-flag"}) == 2, "unknown flag rc 2");
    check("negative-cli-output-is-source",
        SourceDriver.run(new String[] {"-o", "Main.hs", "Main.hs"}) == 2
            || SourceDriver.run(new String[] {"Main.hs", "-o", "Main.hs"}) == 2,
        "output==source refused");
  }

  // -- budget: hot helpers under the C2 cliff -------------------------------

  /**
   * Every hot helper stays under {@code FreqInlineSize} (325 B): the
   * escaper, the hex compare, the key sort core, the snapshot install,
   * the argv builders, and the CLI spellings. Sizes print for the
   * record; only the cliff is asserted.
   */
  private static void budgetHotHelpers() throws Exception {
    budget("ghcjvm.compiler.driver.ResidentSourceWorker", "quote");
    budget("ghcjvm.compiler.driver.ResidentSourceWorker", "jsonOf");
    budget("ghcjvm.compiler.driver.ResidentSourceWorker", "idField");
    budget("ghcjvm.compiler.driver.BootArchive", "asciiHexEqualsIgnoreCase");
    budget("ghcjvm.compiler.driver.BootArchive", "sha256Hex");
    budget("ghcjvm.compiler.driver.PkgCasModuleCache", "isDigest");
    budget("ghcjvm.compiler.driver.PkgCasModuleCache", "cacheKey");
    budget("ghcjvm.compiler.driver.PkgCasModuleCache", "cacheKeySortedArgs");
    budget("ghcjvm.compiler.driver.PkgCasModuleCache", "sortedValidatedArgs");
    budget("ghcjvm.compiler.driver.PkgCasModuleCache", "parseEntry");
    budget("ghcjvm.compiler.driver.PkgCasDriverCache", "isDigest");
    budget("ghcjvm.compiler.driver.PkgCasDriverCache", "moduleNameOf");
    budget("ghcjvm.compiler.driver.PkgCasDriverCache", "importsOf");
    budget("ghcjvm.compiler.driver.PkgCasDriverCache", "parseBytes");
    budget("ghcjvm.compiler.driver.PkgCasDriverCache", "programDigestHex");
    budget("ghcjvm.compiler.driver.PkgCasIncCache", "requireDigest");
    budget("ghcjvm.compiler.driver.PkgCasIncCache", "incKey");
    budget("ghcjvm.compiler.driver.PkgCasIncCache", "flagFingerprint");
    budget("ghcjvm.compiler.driver.PkgCasIncCache", "bootClosureKey");
    budget("ghcjvm.compiler.driver.PkgCasIncCache$SnapshotCache", "lookup");
    budget("ghcjvm.compiler.driver.PkgCasIncCache", "quarantineNames");
    budget("ghcjvm.compiler.driver.DriverPipeline", "combinedExtraFrontendArgs");
    budget("ghcjvm.compiler.driver.DriverPipeline", "compileToolArgv");
    budget("ghcjvm.compiler.driver.DriverPipeline", "assembleToolArgv");
    budget("ghcjvm.compiler.driver.DriverPipeline", "compileJvmArgs");
    budget("ghcjvm.compiler.SourceDriver", "normalizeOptLevel");
    budget("ghcjvm.compiler.SourceDriver", "isVerboseLevel");
    budget("ghcjvm.compiler.SourceDriver", "stemJarName");
    budget("ghcjvm.compiler.SourceDriver", "checkMalformedOpt");
  }

  private static void budget(String className, String method) throws Exception {
    int size = maxCodeBytes(classBytes(className), method);
    System.out.println(
        "perf-pkgcas-driver-b3-bytecode " + className + "." + method + "=" + size + "B");
    check("budget-" + method + "-under-325", size < 325,
        className + "." + method + " " + size + "B >= 325B");
  }

  // -- helpers ---------------------------------------------------------------

  private static void check(String name, boolean cond, String detail) {
    cases++;
    if (!cond) {
      throw new IllegalStateException("FAILED " + name + ": " + detail);
    }
    System.out.println("ok perf-pkgcas-driver-b3-" + name);
  }

  private static byte[] classBytes(String className) throws Exception {
    String resource = "/" + className.replace('.', '/') + ".class";
    try (InputStream in =
        PerfCompilerPkgCasDriverB3Check.class.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("FAILED class bytes missing: " + resource);
      }
      return in.readAllBytes();
    }
  }

  /** Worst code size across same-named overloads (deterministic). */
  private static int maxCodeBytes(byte[] classBytes, String method) throws Exception {
    int worst = -1;
    for (MethodModel m : ClassFile.of().parse(classBytes).methods()) {
      if (!m.methodName().stringValue().equals(method) || m.code().isEmpty()) {
        continue;
      }
      CodeAttribute attr = (CodeAttribute) m.code().get();
      worst = Math.max(worst, attr.codeLength());
    }
    if (worst < 0) {
      throw new IllegalStateException("FAILED no measurable method: " + method);
    }
    return worst;
  }

  private static Path writeDoc(Path dir, String name, String json) throws Exception {
    Path doc = dir.resolve(name + ".jstg.json");
    Files.write(doc, json.getBytes(StandardCharsets.UTF_8));
    return doc;
  }

  private static Resources fakeResources(Path scratch, Map<String, String> tools)
      throws Exception {
    Path home = scratch.resolve("fakehome-" + System.nanoTime());
    Files.createDirectories(home.resolve("share").resolve("ghc-jvm"));
    Path frontend = home.resolve("frontend");
    Path javaExe = home.resolve("java");
    Path index = home.resolve("share").resolve("ghc-jvm").resolve("bootlib.index.json");
    byte[] indexBytes = "{}".getBytes(StandardCharsets.UTF_8);
    Files.write(frontend, "fe".getBytes(StandardCharsets.UTF_8));
    Files.write(index, indexBytes);
    String indexSha = BootArchive.sha256Hex(indexBytes);
    Path absFrontend = frontend.toAbsolutePath();
    Path absJava = javaExe.toAbsolutePath();
    Path absIndex = index.toAbsolutePath();
    Path absHome = home.toAbsolutePath();
    return new Resources(absHome, absFrontend, absJava, absFrontend, absFrontend,
        absFrontend, absHome, absHome, absHome, absFrontend, List.of("/tmp"), absIndex,
        List.of(new Resources.BootDoc(absIndex, indexSha)), tools);
  }

  private static Resources fakeResources(Path scratch) throws Exception {
    return fakeResources(scratch, Map.of());
  }

  private static SourceDriver.Request fakeRequest(Path scratch) {
    return new SourceDriver.Request("Main.hs", scratch.toAbsolutePath(),
        scratch.resolve("out.jar").toAbsolutePath(), "-O1",
        java.time.Duration.ofMinutes(1), false, false, false, false, true, true,
        List.of(), List.of());
  }

  /** Minimal fake install tree exercising the real discovery entry point. */
  private static final class FakeTree {
    final Path jar;
    final byte[] jarBytes;
    final Path shaFile;
    final Path manifestFile;
    final String jarSha;
    final String indexSha;
    final byte[] indexBytes;
    final Resources resources;

    private FakeTree(Path jar, byte[] jarBytes, Path shaFile, Path manifestFile,
        String jarSha, String indexSha, byte[] indexBytes, Resources resources) {
      this.jar = jar;
      this.jarBytes = jarBytes;
      this.shaFile = shaFile;
      this.manifestFile = manifestFile;
      this.jarSha = jarSha;
      this.indexSha = indexSha;
      this.indexBytes = indexBytes;
      this.resources = resources;
    }

    static FakeTree create(Path scratch, Map<String, String> tools) throws Exception {
      Path home = scratch.resolve("faketree-" + System.nanoTime());
      Path share = home.resolve("share").resolve("ghc-jvm");
      Files.createDirectories(share);
      Path indexFile = share.resolve("bootlib.index.json");
      byte[] indexBytes = "{\"docs\":[]}".getBytes(StandardCharsets.UTF_8);
      Files.write(indexFile, indexBytes);
      Path frontend = home.resolve("frontend");
      Files.write(frontend, "fe".getBytes(StandardCharsets.UTF_8));
      Path homeAbs = home.toAbsolutePath();
      Path indexAbs = indexFile.toAbsolutePath();
      String indexSha = BootArchive.sha256Hex(indexBytes);
      Resources resources = new Resources(homeAbs, frontend.toAbsolutePath(),
          homeAbs.resolve("java"), frontend.toAbsolutePath(), frontend.toAbsolutePath(),
          frontend.toAbsolutePath(), homeAbs, homeAbs, homeAbs, frontend.toAbsolutePath(),
          List.of("/tmp"), indexAbs,
          List.of(new Resources.BootDoc(indexAbs, indexSha)), tools);
      Path jar = share.resolve("boot-archive.jar");
      byte[] jarBytes = new byte[4096];
      for (int i = 0; i < jarBytes.length; i++) {
        jarBytes[i] = (byte) (i * 31 + 7);
      }
      Files.write(jar, jarBytes);
      String jarSha = BootArchive.sha256Hex(jarBytes);
      Path shaFile = share.resolve("boot-archive.jar.sha256");
      Path manifestFile = share.resolve("boot-archive-manifest.json");
      FakeTree tree = new FakeTree(jar, jarBytes.clone(), shaFile, manifestFile,
          jarSha, indexSha, indexBytes.clone(), resources);
      tree.writeManifest("boot-archive-manifest/2", jarSha, indexSha, tools);
      return tree;
    }

    void writeManifest(String version, String jarSha, String indexSha,
        Map<String, String> producerInputs) throws Exception {
      StringBuilder inputs = new StringBuilder("[");
      boolean first = true;
      for (Map.Entry<String, String> entry : producerInputs.entrySet()) {
        if (!first) {
          inputs.append(',');
        }
        first = false;
        inputs.append("{\"name\":\"").append(entry.getKey())
            .append("\",\"sha256\":\"").append(entry.getValue()).append("\"}");
      }
      inputs.append(']');
      String manifest = "{\"archive\":{\"sha256\":\"" + jarSha
          + "\"},\"index\":{\"sha256\":\"" + indexSha + "\"},\"manifest\":\""
          + version + "\",\"producer_inputs\":" + inputs + "}";
      Files.write(manifestFile, manifest.getBytes(StandardCharsets.UTF_8));
      Files.writeString(shaFile, jarSha + "\n", StandardCharsets.UTF_8);
    }
  }

  /** Repo root resolved upward from the working directory. */
  private static Path repoRoot() {
    Path dir = Path.of("").toAbsolutePath();
    for (int i = 0; i < 8 && dir != null; i++) {
      if (Files.isRegularFile(
          dir.resolve("jvm/compiler/src/ghcjvm/compiler/driver/Resources.java"))) {
        return dir;
      }
      dir = dir.getParent();
    }
    throw new IllegalStateException(
        "cannot locate repo root from " + Path.of("").toAbsolutePath());
  }

  private static void deleteTree(Path tree) {
    if (tree == null) {
      return;
    }
    try (java.util.stream.Stream<Path> walk = Files.walk(tree)) {
      for (Path path : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
        try {
          Files.deleteIfExists(path);
        } catch (IOException ignored) {
          // Best effort only.
        }
      }
    } catch (IOException ignored) {
      // Best effort only.
    }
  }
}
