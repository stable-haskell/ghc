// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 28G verification: {@code bytestring-builder-binary} counted
 * {@code [Word8]} -&gt; {@code BS.pack} deforestation
 * ({@code bytestring-pack-counted}) and {@code $jvmDirect} {@code Rep.ADDR} /
 * {@code touch#} / {@code overflowError} lowering.
 *
 * <p>Link discipline: variants are compiled, linked, measured, and released
 * strictly sequentially through {@link #linkFresh}, which clears the RTS
 * static registries before every link. Holding several program images (or
 * re-linking the same module names without resets) exhausts a 1g heap and
 * risks stale cross-jar resolution.
 */
public final class Wave28GByteStringBuilderCheck {
  private Wave28GByteStringBuilderCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  private static final List<Rep> INT1 = List.of(Rep.INT);
  private static final List<Rep> WORD8_1 = List.of(Rep.WORD8);
  private static final List<Rep> LIFTED1 = List.of(Rep.LIFTED);
  private static final List<Rep> UNLIFTED1 = List.of(Rep.UNLIFTED);
  private static final List<Rep> ADDR1 = List.of(Rep.ADDR);

  private static final List<String> FIXTURE_CANDIDATES = List.of(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json");

  private static final List<String> BOOT_DOCS_CANDIDATES = List.of(
      ".build/boot-archive/docs",
      "../../.build/boot-archive/docs");

  private static final List<String> CLOSURE_DOCS_CANDIDATES = List.of(
      ".build/testsuite-closure",
      "../../.build/testsuite-closure");

  private static final List<String> BOOT_JAR_CANDIDATES = List.of(
      ".build/boot-archive/boot-archive.jar",
      "../../.build/boot-archive/boot-archive.jar");

  private static Path fixturePath;
  private static Path bootDocsDir;
  private static Path closureDocsDir;
  private static Path bootJarPath;
  private static Doc realFixtureDoc;
  private static Map<String, byte[]> cachedBootEntries;

  public static void main(String[] args) throws Exception {
    try {
      resolveInputs();
      gate1RealFixture();
      gate2PackCountedDifferentialAndAlloc();
      gate3AddrAndTouchJvmDirect();
      gate4AddrReadPlusUint8Off();
      gate5PackCountedRefusals();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("Wave28GByteStringBuilderCheck: " + passed + "/" + total
          + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
    }
  }

  private static void ok(String name) {
    total++;
    passed++;
    System.out.println("ok " + name);
  }

  private static void check(boolean cond, String name) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void fail(String name, String detail) {
    total++;
    failures.add(name + ": " + detail);
    System.out.println("FAIL " + name + ": " + detail);
  }

  private static Path firstExisting(List<String> candidates) {
    for (String c : candidates) {
      Path p = Paths.get(c);
      if (Files.exists(p)) {
        return p;
      }
    }
    return null;
  }

  private static void resolveInputs() {
    fixturePath = firstExisting(FIXTURE_CANDIDATES);
    check(fixturePath != null && Files.isRegularFile(fixturePath), "w28g.fixture-present");
    bootDocsDir = firstExisting(BOOT_DOCS_CANDIDATES);
    check(bootDocsDir != null && Files.isDirectory(bootDocsDir), "w28g.boot-docs-present");
    closureDocsDir = firstExisting(CLOSURE_DOCS_CANDIDATES);
    check(closureDocsDir != null && Files.isDirectory(closureDocsDir), "w28g.closure-docs-present");
    bootJarPath = firstExisting(BOOT_JAR_CANDIDATES);
    check(bootJarPath != null && Files.isRegularFile(bootJarPath), "w28g.boot-archive-present");
    if (fixturePath == null || bootDocsDir == null || closureDocsDir == null || bootJarPath == null) {
      throw new IllegalStateException("missing w28g test inputs");
    }
  }

  // ------------------------------------------------ Gate 1: real workload
  private static void gate1RealFixture() throws Exception {
    Doc raw = Reader.read(Files.readAllBytes(fixturePath));
    realFixtureDoc = raw;
    JstgVerify.verify(raw);
    ok("w28g.real-verify-pre");
    String preText = Writer.write(raw);
    check(preText.contains("\"$wlenAcc\""), "w28g.real-pre-has-wlenAcc");
    check(preText.contains("\"$wunsafePackLenBytes\""), "w28g.real-pre-has-pack");

    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(raw, "default", ctx);
    JstgVerify.verify(opt);
    ok("w28g.real-verify-post");

    String postText = Writer.write(opt);
    Doc reparsed = Reader.read(postText.getBytes(StandardCharsets.UTF_8));
    JstgVerify.verify(reparsed);
    check(Writer.write(reparsed).equals(postText), "w28g.real-writer-roundtrip");

    Map<String, Long> counters = ctx.statsFor("stream-fold").counters();
    long matched = counters.getOrDefault("matched/bytestring-pack-candidate", 0L);
    long rewrote = counters.getOrDefault("rewrote/bytestring-pack-counted", 0L);
    System.out.println("info w28g.real-stream-fold matched=" + matched + " rewrote=" + rewrote);
    check(matched == 2L, "w28g.real-matched-2");
    check(rewrote == 2L, "w28g.real-rewrote-2");
    check(postText.contains("\"sff_pack_loop\""), "w28g.real-sff-pack-loop-emitted");
    check(postText.contains("\"sff_pack_loop_1\""), "w28g.real-sff-pack-loop-1-emitted");

    // Compile Main + BenchmarkHarness against boot-docs + testsuite-closure and
    // verify Loader + $jvmDirect emission on both fused pack workers.
    Path work = Files.createTempDirectory("w28g-real-");
    Path jar = work.resolve("real.jar");
    Path harnessPath = fixturePath.resolveSibling("BenchmarkHarness.jstg.json");
    List<String> argv = new ArrayList<>(List.of(
        "--opt-jstg=default",
        "--jar", jar.toString(),
        "--boot-docs", bootDocsDir.toString(),
        "--boot-docs", closureDocsDir.toString(),
        fixturePath.toString(),
        harnessPath.toString()));
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "w28g.real-main-compile");
    if (status != 0) {
      return;
    }
    Map<String, byte[]> entries = jarEntries(jar);
    int verified = 0;
    int jvmDirect = 0;
    boolean hasLoop0 = false;
    boolean hasLoop1 = false;
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (!e.getKey().endsWith(".class") || !e.getKey().contains("Main")) {
        continue;
      }
      String cls = e.getKey().substring(0, e.getKey().length() - ".class".length());
      new Loader(Map.of(cls, e.getValue())).verify(cls, cls);
      verified++;
      jvmDirect += countOccurrences(e.getValue(), "$jvmDirect");
      String latin = new String(e.getValue(), StandardCharsets.ISO_8859_1);
      hasLoop0 |= latin.contains("sff_pack_loop") && latin.contains("$jvmDirect");
      hasLoop1 |= latin.contains("sff_pack_loop_1") && latin.contains("$jvmDirect");
    }
    check(verified >= 1, "w28g.real-loader-verify");
    check(jvmDirect >= 2, "w28g.real-jvmDirect-ge2");
    check(hasLoop0 && hasLoop1, "w28g.real-both-pack-loops-jvmDirect");
  }

  // ------------------------- Gate 2: pack-counted differential + 0-spine alloc
  private static void gate2PackCountedDifferentialAndAlloc() throws Exception {
    Doc preDoc = buildPackCountedSynthDoc(0L, 31L, false, false);
    Doc preShiftedDoc = buildPackCountedSynthDoc(5L, 20L, false, false);
    JstgVerify.verify(preDoc);
    JstgVerify.verify(preShiftedDoc);
    ok("w28g.synth-pack-verify-pre");

    OptCtx ctx0 = new OptCtx(true, 4);
    Doc optDoc = JstgOpt.run(preDoc, "default", ctx0);
    JstgVerify.verify(optDoc);
    check(ctx0.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/bytestring-pack-counted", 0L) == 1L,
        "w28g.synth-pack-0-31-rewrote");

    OptCtx ctx1 = new OptCtx(true, 4);
    Doc optShiftedDoc = JstgOpt.run(preShiftedDoc, "default", ctx1);
    JstgVerify.verify(optShiftedDoc);
    check(ctx1.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/bytestring-pack-counted", 0L) == 1L,
        "w28g.synth-pack-5-20-rewrote");

    Path work = Files.createTempDirectory("w28g-pack-");
    com.sun.management.ThreadMXBean beans =
        (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();
    // Sequential variants (compile, link, measure, release) so at most one
    // program image plus the shared boot cache is live: holding all four
    // maps and linkers at once exhausts a 1g heap in manifest ingest, and
    // re-linking the same module names without registry resets resolves
    // against the previous jar's classes (stale results or "no exported
    // binding" refusals). See linkFresh.
    long[] seeds0 = {0L, 1L, 42L, -17L, 99991L};
    long[] preVals = new long[seeds0.length];
    long preAlloc;
    {
      Map<String, byte[]> preMap = compileWithBoot(work, "pre", preDoc, "--opt-jstg=none");
      Linker preLinker = linkFresh(preMap);
      Info preInfo = preLinker.link("W28GPack", "runPackMany", 2, List.of("int", "int"), List.of("int"));
      for (int i = 0; i < seeds0.length; i++) {
        preVals[i] = execInt2(preInfo, 4L, seeds0[i]);
      }
      execInt2(preInfo, 50L, 42L);
      System.gc();
      long b0 = beans.getCurrentThreadAllocatedBytes();
      execInt2(preInfo, 300L, 42L);
      preAlloc = beans.getCurrentThreadAllocatedBytes() - b0;
      preMap = null;
      preLinker = null;
      preInfo = null;
    }
    System.gc();

    long[] postVals = new long[seeds0.length];
    long postAlloc;
    {
      Map<String, byte[]> postMap = compileWithBoot(work, "post", preDoc, "--opt-jstg=default");
      Linker postLinker = linkFresh(postMap);
      Info postInfo = postLinker.link("W28GPack", "runPackMany", 2, List.of("int", "int"), List.of("int"));
      for (int i = 0; i < seeds0.length; i++) {
        postVals[i] = execInt2(postInfo, 4L, seeds0[i]);
      }
      execInt2(postInfo, 50L, 42L);
      System.gc();
      long b1 = beans.getCurrentThreadAllocatedBytes();
      execInt2(postInfo, 300L, 42L);
      postAlloc = beans.getCurrentThreadAllocatedBytes() - b1;
      postMap = null;
      postLinker = null;
      postInfo = null;
    }
    System.gc();

    for (int i = 0; i < seeds0.length; i++) {
      long a = preVals[i];
      long b = postVals[i];
      long oracle = javaPackManyOracle(0, 31, 4, seeds0[i]);
      check(a == b && b == oracle,
          "w28g.pack-0-31-parity-seed-" + seeds0[i] + " (pre=" + a + " post=" + b + " oracle=" + oracle + ")");
    }
    double cut = 1.0 - ((double) postAlloc / (double) Math.max(1L, preAlloc));
    System.out.println("info w28g.pack-alloc pre=" + preAlloc + " post=" + postAlloc + " cut=" + cut);
    check(cut >= 0.70, "w28g.pack-alloc-cut-ge70");

    long[] seedsS = {0L, 7L, 12345L};
    long[] preSVals = new long[seedsS.length];
    {
      Map<String, byte[]> preShiftMap = compileWithBoot(work, "preS", preShiftedDoc, "--opt-jstg=none");
      Linker preShiftLinker = linkFresh(preShiftMap);
      Info preShiftInfo = preShiftLinker.link("W28GPack", "runPackMany", 2, List.of("int", "int"), List.of("int"));
      for (int i = 0; i < seedsS.length; i++) {
        preSVals[i] = execInt2(preShiftInfo, 3L, seedsS[i]);
      }
      preShiftMap = null;
      preShiftLinker = null;
      preShiftInfo = null;
    }
    System.gc();

    {
      Map<String, byte[]> postShiftMap = compileWithBoot(work, "postS", preShiftedDoc, "--opt-jstg=default");
      Linker postShiftLinker = linkFresh(postShiftMap);
      Info postShiftInfo = postShiftLinker.link("W28GPack", "runPackMany", 2, List.of("int", "int"), List.of("int"));
      for (int i = 0; i < seedsS.length; i++) {
        long a = preSVals[i];
        long b = execInt2(postShiftInfo, 3L, seedsS[i]);
        long oracle = javaPackManyOracle(5, 20, 3, seedsS[i]);
        check(a == b && b == oracle,
            "w28g.pack-5-20-parity-seed-" + seedsS[i] + " (pre=" + a + " post=" + b + " oracle=" + oracle + ")");
      }
      postShiftMap = null;
      postShiftLinker = null;
      postShiftInfo = null;
    }
    System.gc();
  }

  private static long javaPackManyOracle(int start, int stop, int rounds, long seed) {
    long acc = 0L;
    for (int r = 0; r < rounds; r++) {
      long s = seed + r;
      for (int idx = start; idx <= stop; idx++) {
        long v = (idx * 7L) ^ s;
        long b = (idx == start) ? 0L : (v & 0xFFL);
        acc += b;
      }
    }
    return acc;
  }

  // ------------------------- Gate 3: $jvmDirect Rep.ADDR + touch# + overflowError
  private static void gate3AddrAndTouchJvmDirect() throws Exception {
    Doc addrDoc = buildAddrDirectDoc();
    JstgVerify.verify(addrDoc);
    ok("w28g.addr-doc-verify");

    Path work = Files.createTempDirectory("w28g-addr-");
    Map<String, byte[]> directMap;
    Map<String, byte[]> eagerMap;
    String prevProp = System.getProperty("ghcjvm.codegen.jvmDirect");
    try {
      System.setProperty("ghcjvm.codegen.jvmDirect", "true");
      directMap = compileWithBoot(work, "addrDirect", addrDoc, "--opt-jstg=default");
      System.setProperty("ghcjvm.codegen.jvmDirect", "false");
      eagerMap = compileWithBoot(work, "addrEager", addrDoc, "--opt-jstg=default");
    } finally {
      if (prevProp == null) {
        System.clearProperty("ghcjvm.codegen.jvmDirect");
      } else {
        System.setProperty("ghcjvm.codegen.jvmDirect", prevProp);
      }
    }

    int addrDirectMethods = 0;
    for (Map.Entry<String, byte[]> e : directMap.entrySet()) {
      if (e.getKey().endsWith(".class") && e.getKey().contains("W28GAddr")) {
        String cls = e.getKey().substring(0, e.getKey().length() - ".class".length());
        new Loader(Map.of(cls, e.getValue())).verify(cls, cls);
        addrDirectMethods += countOccurrences(e.getValue(), "$jvmDirect");
      }
    }
    System.out.println("info w28g.addr-jvmDirect-methods=" + addrDirectMethods);
    check(addrDirectMethods >= 2, "w28g.addr-workers-emitted-jvmDirect");

    long[] ns = {1L, 16L, 64L};
    long[] dVals = new long[ns.length];
    boolean dRaised;
    {
      // Same sequential discipline as gate 2 (see linkFresh): the eager
      // link must not resolve against the direct jar's classes.
      Linker dLinker = linkFresh(directMap);
      Info dRun = dLinker.link("W28GAddr", "runAddrKernel", 2, List.of("int", "int"), List.of("int"));
      for (int i = 0; i < ns.length; i++) {
        dVals[i] = execInt2(dRun, ns[i], 19L);
      }
      dRaised = didRaiseOrFault(dRun, -1L, 0L);
      dLinker = null;
      dRun = null;
    }
    directMap = null;
    System.gc();

    long[] eVals = new long[ns.length];
    boolean eRaised;
    {
      Linker eLinker = linkFresh(eagerMap);
      Info eRun = eLinker.link("W28GAddr", "runAddrKernel", 2, List.of("int", "int"), List.of("int"));
      for (int i = 0; i < ns.length; i++) {
        eVals[i] = execInt2(eRun, ns[i], 19L);
      }
      eRaised = didRaiseOrFault(eRun, -1L, 0L);
      eLinker = null;
      eRun = null;
    }
    eagerMap = null;
    System.gc();

    for (int i = 0; i < ns.length; i++) {
      long n = ns[i];
      long dv = dVals[i];
      long ev = eVals[i];
      long expected = 0L;
      for (int j = 0; j < n; j++) {
        expected += ((j * 5L + 19L) & 0xFFL);
      }
      expected += n;
      check(dv == ev && dv == expected,
          "w28g.addr-direct-vs-eager-n" + n + " (direct=" + dv + " eager=" + ev + ")");
    }

    // Cold overflowError guard (n == -1): $jvmDirect worker deoptimizes cleanly
    // to the eager path, which faults/raises identically without corrupting JVM stack.
    check(dRaised && eRaised, "w28g.addr-overflowError-deopt-parity");
  }

  private static boolean didRaiseOrFault(Info info, long a0, long a1) {
    try {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        return true;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = a0;
      f.w[1] = a1;
      f.next = info;
      int status = Dispatcher.run(f);
      while (status == Abi.YIELD) {
        status = Dispatcher.run(f);
      }
      return status != Abi.DONE;
    } catch (Throwable t) {
      return true;
    }
  }

  // ------------------------- Gate 4: Addr.readPlusUint8Off direct unit check
  private static void gate4AddrReadPlusUint8Off() {
    Object mba = ByteArrayOps.newPinnedByteArray(8L);
    Addr base = ByteArrayOps.mutableByteArrayContents(mba);
    base.writeInt8Off(0L, (byte) 0x80);
    base.writeInt8Off(3L, (byte) 0xFE);
    base.writeInt8Off(7L, (byte) 0x2A);
    check(Addr.readPlusUint8Off(base, 0L, 0L) == 0x80L, "w28g.addr-plus-u8-native-0");
    check(Addr.readPlusUint8Off(base, 1L, 2L) == 0xFEL, "w28g.addr-plus-u8-native-3");
    check(Addr.readPlusUint8Off(base, 5L, 2L) == 0x2AL, "w28g.addr-plus-u8-native-7");

    Addr stat = Addr.staticBytes(new byte[]{(byte) 0x41, (byte) 0xFF});
    check(Addr.readPlusUint8Off(stat, 0L, 1L) == 0xFFL, "w28g.addr-plus-u8-static-1");
    check(Addr.readPlusUint8Off(stat, 1L, 1L) == 0L, "w28g.addr-plus-u8-static-nul");
  }

  // ------------------------- Gate 5: fail-closed refusals
  private static void gate5PackCountedRefusals() throws Exception {
    // 1. Escaping ws (ws referenced a 3rd time outside lenAcc/unsafePackLenBytes) -> 0 rewrites.
    Doc escDoc = buildPackCountedSynthDoc(0L, 15L, true, false);
    JstgVerify.verify(escDoc);
    OptCtx escCtx = new OptCtx(true, 4);
    Doc escOut = JstgOpt.run(escDoc, "default", escCtx);
    JstgVerify.verify(escOut);
    check(escCtx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/bytestring-pack-counted", 0L) == 0L,
        "w28g.refuse-escaping-ws");

    // 2. Reversed bounds (start=10 > stop=5) -> 0 rewrites.
    Doc revDoc = buildPackCountedSynthDoc(10L, 5L, false, false);
    JstgVerify.verify(revDoc);
    OptCtx revCtx = new OptCtx(true, 4);
    Doc revOut = JstgOpt.run(revDoc, "default", revCtx);
    JstgVerify.verify(revOut);
    check(revCtx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/bytestring-pack-counted", 0L) == 0L,
        "w28g.refuse-reversed-bounds");

    // 3. Impure/unlisted op in head thunk (quotInt# by variable rather than non-zero constant) -> 0 rewrites.
    Doc varDivDoc = buildPackCountedSynthDoc(0L, 15L, false, true);
    JstgVerify.verify(varDivDoc);
    OptCtx varDivCtx = new OptCtx(true, 4);
    Doc varDivOut = JstgOpt.run(varDivDoc, "default", varDivCtx);
    JstgVerify.verify(varDivOut);
    check(varDivCtx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/bytestring-pack-counted", 0L) == 0L,
        "w28g.refuse-nonconstant-quotInt");
  }

  // ------------------------------------------------ Synthetic Doc builders

  /**
   * Self-contained {@code W28GPack} module calling real {@code GHC.Internal.List.$wlenAcc}
   * and {@code Data.ByteString.Internal.Type.$wunsafePackLenBytes}? Note: to link cleanly
   * against {@code boot-archive.jar} alone (without needing {@code bytestring} classes in
   * {@code boot-archive.jar}), we check whether {@code bytestring} is in {@code boot-archive};
   * we supply a tiny companion {@code Data.ByteString.Internal.Type} doc defining
   * {@code $wunsafePackLenBytes} with the exact 3-field {@code (# Addr#, MutableByteArray#, Int# #)}
   * contract!
   */
  private static Doc buildPackCountedSynthDoc(long start, long stop, boolean escapeWs,
      boolean badHeadDiv) {
    String u = "main";
    String m = "W28GPack";
    Ident listTy = tyId("ghc-internal", "GHC.Internal.Types", "List");

    Ident nilCon = conId("ghc-internal", "GHC.Internal.Types", "[]");
    Ident colonCon = conId("ghc-internal", "GHC.Internal.Types", ":");
    Ident w8Con = conId("ghc-internal", "GHC.Internal.Word", "W8#");
    Ident unitCon = conId("ghc-internal", "GHC.Internal.Types", "(##)");
    Ident tup3Con = conId("ghc-internal", "GHC.Internal.Types", "(#,,#)");

    Map<String, Constructor> ctors = new LinkedHashMap<>(realFixtureDoc.constructors());
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(realFixtureDoc.tycons());

    Ident voidId = extId("ghc-internal", "GHC.Internal.Prim", "void#");
    Ident wlenAccId = extId("ghc-internal", "GHC.Internal.List", "$wlenAcc");
    Ident packId = extId("bytestring-0.12.2.0", "Data.ByteString.Internal.Type", "$wunsafePackLenBytes");

    Map<String, External> exts = new LinkedHashMap<>(realFixtureDoc.externals());

    // Static CSE-floated zero byte: lvlZero = W8# 0##
    Ident lvlZero = topId(u, m, "lvlZero");
    Bind lvlZeroB = new Bind(new Binder(lvlZero, LIFTED1, false),
        new ConRhs("none", w8Con, List.of(new LitArg(numLit("word8", "0"))), List.of()));

    // Counted producer: prod(idx :: Int#, seed :: Int#) :: [Word8]
    Ident prod = topId(u, m, "prod");
    Ident idx = lid("pIdx", 1);
    Ident seed = lid("pSeed", 2);
    Ident hdTh = lid("pHd", 3);
    Ident tlTh = lid("pTl", 4);
    Ident sub = lid("pSub", 5);
    Ident mul = lid("pMul", 6);
    Ident xored = lid("pXor", 7);
    Ident wd = lid("pWd", 8);
    Ident w8v = lid("pW8", 9);
    Ident tWild = lid("pTw", 10);
    Ident nextIdx = lid("pNext", 11);
    Ident divBad = lid("pDivBad", 12);

    // Head thunk: case idx -# start of { 0 -> lvlZero; default -> W8# (wordToWord8# (int2Word# ((idx *# 7#) `xorI#` seed))) }
    Expr byteExpr = new CaseE(
        new OpE(primop("*#"), List.of(new VarArg(idx), new LitArg(intLit(7))), INT1, null),
        new Binder(mul, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop(badHeadDiv ? "quotInt#" : "xorI#"),
                    List.of(new VarArg(mul), new VarArg(seed)), INT1, null),
                new Binder(badHeadDiv ? divBad : xored, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("int2Word#"),
                            List.of(new VarArg(badHeadDiv ? divBad : xored)),
                            List.of(Rep.WORD), null),
                        new Binder(wd, List.of(Rep.WORD), false), primAlt(Rep.WORD),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(primop("wordToWord8#"),
                                    List.of(new VarArg(wd)), WORD8_1, null),
                                new Binder(w8v, WORD8_1, false), primAlt(Rep.WORD8),
                                List.of(new Alt("default", null, null, List.of(),
                                    new ConE(w8Con, List.of(new VarArg(w8v)), List.of())))))))))))));
    Expr headBody = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(idx), new LitArg(intLit(start))), INT1, null),
        new Binder(sub, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(0), List.of(), new App(lvlZero, List.of())),
            new Alt("default", null, null, List.of(), byteExpr)));

    Expr tailBody = new CaseE(
        new App(idx, List.of()), new Binder(tWild, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(stop), List.of(), new ConE(nilCon, List.of(), List.of())),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("+#"),
                        List.of(new VarArg(tWild), new LitArg(intLit(1))), INT1, null),
                    new Binder(nextIdx, INT1, false), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(prod, List.of(new VarArg(nextIdx), new VarArg(seed)))))))));

    Bind hdB = new Bind(new Binder(hdTh, LIFTED1, false),
        new Closure("updatable", "none", List.of(idx, seed), List.of(), headBody, LIFTED1, false));
    Bind tlB = new Bind(new Binder(tlTh, LIFTED1, false),
        new Closure("updatable", "none", List.of(idx, seed), List.of(), tailBody, LIFTED1, false));
    Expr prodBody = new LetE(false, false, List.of(hdB),
        new LetE(false, false, List.of(tlB),
            new ConE(colonCon, List.of(new VarArg(hdTh), new VarArg(tlTh)), List.of())));
    Bind prodB = new Bind(new Binder(prod, LIFTED1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(idx, INT1, false), new Binder(seed, INT1, false)),
            prodBody, LIFTED1, false));

    // Consumer helper: sumAddrBytes(addr :: Addr#, n :: Int#, i :: Int#, acc :: Int#) :: Int#
    Ident sumBytes = topId(u, m, "sumAddrBytes");
    Ident sAddr = lid("sAddr", 20);
    Ident sLen = lid("sLen", 21);
    Ident sI = lid("sI", 22);
    Ident sAcc = lid("sAcc", 23);
    Ident sCmp = lid("sCmp", 24);
    Ident sB = lid("sB", 25);
    Ident sW = lid("sW", 26);
    Ident sBi = lid("sBi", 27);
    Ident sAcc1 = lid("sAcc1", 28);
    Ident sI1 = lid("sI1", 29);

    Expr sumStep = new CaseE(
        new OpE(primop("indexWord8OffAddr#"),
            List.of(new VarArg(sAddr), new VarArg(sI)), WORD8_1, null),
        new Binder(sB, WORD8_1, false), primAlt(Rep.WORD8),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("word8ToWord#"), List.of(new VarArg(sB)), List.of(Rep.WORD), null),
                new Binder(sW, List.of(Rep.WORD), false), primAlt(Rep.WORD),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("word2Int#"), List.of(new VarArg(sW)), INT1, null),
                        new Binder(sBi, INT1, false), primAlt(Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(primop("+#"), List.of(new VarArg(sAcc), new VarArg(sBi)), INT1, null),
                                new Binder(sAcc1, INT1, false), primAlt(Rep.INT),
                                List.of(new Alt("default", null, null, List.of(),
                                    new CaseE(
                                        new OpE(primop("+#"), List.of(new VarArg(sI), new LitArg(intLit(1))), INT1, null),
                                        new Binder(sI1, INT1, false), primAlt(Rep.INT),
                                        List.of(new Alt("default", null, null, List.of(),
                                            new App(sumBytes, List.of(
                                                new VarArg(sAddr), new VarArg(sLen),
                                                new VarArg(sI1), new VarArg(sAcc1))))))))))))))))));

    Expr sumBody = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(sI), new VarArg(sLen)), INT1, null),
        new Binder(sCmp, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), new App(sAcc, List.of())),
            new Alt("default", null, null, List.of(), sumStep)));
    Bind sumBytesB = new Bind(new Binder(sumBytes, INT1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(sAddr, ADDR1, false), new Binder(sLen, INT1, false),
                new Binder(sI, INT1, false), new Binder(sAcc, INT1, false)),
            sumBody, INT1, false));

    // packOne(seed :: Int#) :: Int#
    Ident packOne = topId(u, m, "packOne");
    Ident oSeed = lid("oSeed", 40);
    Ident ws = lid("oWs", 41);
    Ident wwLen = lid("oLen", 42);
    Ident pTup = lid("oTup", 43);
    Ident rAddr = lid("oAddr", 44);
    Ident rMba = lid("oMba", 45);
    Ident rN = lid("oN", 46);
    Ident rSum = lid("oSum", 47);
    Ident tState = lid("oTouch", 48);
    Ident escLen = lid("oEscLen", 49);

    Expr afterSum = new CaseE(
        new OpE(primop("touch#"), List.of(new VarArg(rMba), new VarArg(voidId)), List.of(), null),
        new Binder(tState, List.of(), false), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(), new App(rSum, List.of()))));
    Expr sumCall = new CaseE(
        new App(sumBytes, List.of(new VarArg(rAddr), new VarArg(rN),
            new LitArg(intLit(0)), new LitArg(intLit(0)))),
        new Binder(rSum, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            escapeWs
                ? new CaseE(new App(wlenAccId, List.of(new VarArg(ws), new LitArg(intLit(0)))),
                    new Binder(escLen, INT1, false), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(), afterSum)))
                : afterSum)));

    Expr c3 = new CaseE(
        new App(packId, List.of(new VarArg(wwLen), new VarArg(ws))),
        new Binder(pTup, List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT), false),
        new AltType("multi", 3, null, null),
        List.of(new Alt("data", tup3Con, null,
            List.of(new Binder(rAddr, ADDR1, false),
                new Binder(rMba, UNLIFTED1, false),
                new Binder(rN, INT1, false)),
            sumCall)));
    Expr c2 = new CaseE(
        new App(wlenAccId, List.of(new VarArg(ws), new LitArg(intLit(0)))),
        new Binder(wwLen, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), c3)));
    Expr c1 = new CaseE(
        new App(prod, List.of(new LitArg(intLit(start)), new VarArg(oSeed))),
        new Binder(ws, LIFTED1, false), new AltType("alg", 0, listTy, null),
        List.of(new Alt("default", null, null, List.of(), c2)));
    Bind packOneB = new Bind(new Binder(packOne, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(oSeed, INT1, false)), c1, INT1, false));

    // runPackMany(rounds :: Int#, seed :: Int#) :: Int#
    Ident runMany = topId(u, m, "runPackMany");
    Ident loopMany = topId(u, m, "loopPackMany");
    Ident mR = lid("mR", 60);
    Ident mI = lid("mI", 61);
    Ident mSeed = lid("mSeed", 62);
    Ident mAcc = lid("mAcc", 63);
    Ident mCmp = lid("mCmp", 64);
    Ident mS1 = lid("mS1", 65);
    Ident mOne = lid("mOne", 66);
    Ident mAcc1 = lid("mAcc1", 67);
    Ident mI1 = lid("mI1", 68);

    Expr manyStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(mSeed), new VarArg(mI)), INT1, null),
        new Binder(mS1, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(packOne, List.of(new VarArg(mS1))),
                new Binder(mOne, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("+#"), List.of(new VarArg(mAcc), new VarArg(mOne)), INT1, null),
                        new Binder(mAcc1, INT1, false), primAlt(Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(primop("+#"), List.of(new VarArg(mI), new LitArg(intLit(1))), INT1, null),
                                new Binder(mI1, INT1, false), primAlt(Rep.INT),
                                List.of(new Alt("default", null, null, List.of(),
                                    new App(loopMany, List.of(
                                        new VarArg(mR), new VarArg(mI1),
                                        new VarArg(mSeed), new VarArg(mAcc1)))))))))))))));
    Expr manyBody = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(mI), new VarArg(mR)), INT1, null),
        new Binder(mCmp, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), new App(mAcc, List.of())),
            new Alt("default", null, null, List.of(), manyStep)));
    Bind loopManyB = new Bind(new Binder(loopMany, INT1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(mR, INT1, false), new Binder(mI, INT1, false),
                new Binder(mSeed, INT1, false), new Binder(mAcc, INT1, false)),
            manyBody, INT1, false));

    Ident topR = lid("topR", 70);
    Ident topS = lid("topS", 71);
    Bind runManyB = new Bind(new Binder(runMany, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(topR, INT1, false), new Binder(topS, INT1, false)),
            new App(loopMany, List.of(new VarArg(topR), new LitArg(intLit(0)),
                new VarArg(topS), new LitArg(intLit(0)))),
            INT1, false));

    return new Doc(u, m, List.of(),
        List.of(new BindGroup(false, List.of(lvlZeroB)),
            new BindGroup(true, List.of(prodB, sumBytesB, packOneB, loopManyB, runManyB))),
        ctors, tycons, exts, new Interface("11111111111111111111111111111111", Map.of()));
  }

  /**
   * Companion minimal {@code Data.ByteString.Internal.Type} doc providing
   * {@code $wunsafePackLenBytes :: Int# -> [Word8] -> (# Addr#, MutableByteArray#, Int# #)}
   * for the unoptimized control JAR (the optimized JAR fuses it away completely).
   */
  private static Doc buildByteStringPackCompanionDoc() {
    String u = "bytestring-0.12.2.0";
    String m = "Data.ByteString.Internal.Type";
    Ident listTy = tyId("ghc-internal", "GHC.Internal.Types", "List");
    Ident w8Ty = tyId("ghc-internal", "GHC.Internal.Word", "Word8");

    Ident nilCon = conId("ghc-internal", "GHC.Internal.Types", "[]");
    Ident colonCon = conId("ghc-internal", "GHC.Internal.Types", ":");
    Ident w8Con = conId("ghc-internal", "GHC.Internal.Word", "W8#");
    Ident mkSoloCon = conId("ghc-internal", "GHC.Internal.Types", "MkSolo#");
    Ident unitCon = conId("ghc-internal", "GHC.Internal.Types", "(##)");
    Ident tup3Con = conId("ghc-internal", "GHC.Internal.Types", "(#,,#)");

    Map<String, Constructor> ctors = new LinkedHashMap<>(realFixtureDoc.constructors());
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(realFixtureDoc.tycons());

    Ident realWorldId = extId("ghc-internal", "GHC.Internal.Prim", "realWorld#");
    Ident voidId = extId("ghc-internal", "GHC.Internal.Prim", "void#");
    Map<String, External> exts = new LinkedHashMap<>();
    exts.put(realWorldId.key(), realFixtureDoc.externals().get(realWorldId.key()));
    exts.put(voidId.key(), realFixtureDoc.externals().get(voidId.key()));

    // fillLoop(mba :: MutableByteArray#, i :: Int#, xs :: [Word8]) :: MutableByteArray#
    Ident fillLoop = topId(u, m, "fillLoop");
    Ident fMba = lid("fMba", 1);
    Ident fI = lid("fI", 2);
    Ident fXs = lid("fXs", 3);
    Ident fW = lid("fW", 4);
    Ident fHd = lid("fHd", 5);
    Ident fTl = lid("fTl", 6);
    Ident fHw = lid("fHw", 7);
    Ident fB = lid("fB", 8);
    Ident fSt = lid("fSt", 9);
    Ident fI1 = lid("fI1", 10);

    Expr writeAndRec = new CaseE(
        new OpE(primop("writeWord8Array#"),
            List.of(new VarArg(fMba), new VarArg(fI), new VarArg(fB), new VarArg(voidId)),
            List.of(), null),
        new Binder(fSt, List.of(), false), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(fI), new LitArg(intLit(1))), INT1, null),
                new Binder(fI1, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(fillLoop, List.of(
                        new VarArg(fMba), new VarArg(fI1), new VarArg(fTl)))))))));
    Expr unboxHd = new CaseE(
        new App(fHd, List.of()), new Binder(fHw, LIFTED1, false),
        new AltType("alg", 0, w8Ty, null),
        List.of(new Alt("data", w8Con, null, List.of(new Binder(fB, WORD8_1, false)), writeAndRec)));
    Expr fillBody = new CaseE(
        new App(fXs, List.of()), new Binder(fW, LIFTED1, false),
        new AltType("alg", 0, listTy, null),
        List.of(
            new Alt("data", nilCon, null, List.of(), new App(fMba, List.of())),
            new Alt("data", colonCon, null,
                List.of(new Binder(fHd, LIFTED1, false), new Binder(fTl, LIFTED1, false)),
                unboxHd)));
    Bind fillB = new Bind(new Binder(fillLoop, UNLIFTED1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(fMba, UNLIFTED1, false), new Binder(fI, INT1, false),
                new Binder(fXs, LIFTED1, false)),
            fillBody, UNLIFTED1, false));

    Ident packFn = topId(u, m, "$wunsafePackLenBytes");
    Ident pLen = lid("pLen", 20);
    Ident pXs = lid("pXs", 21);
    Ident pDummy = lid("pDummy", 22);
    Ident pMba = lid("pMba", 23);
    Ident pDone = lid("pDone", 24);
    Ident pAddr = lid("pAddr", 25);

    Expr retTup = new ConE(tup3Con,
        List.of(new VarArg(pAddr), new VarArg(pDone), new VarArg(pLen)),
        List.of());
    Expr contents = new CaseE(
        new OpE(primop("mutableByteArrayContents#"), List.of(new VarArg(pDone)), ADDR1, null),
        new Binder(pAddr, ADDR1, false), primAlt(Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(), retTup)));
    Expr runFill = new CaseE(
        new App(fillLoop, List.of(new VarArg(pMba), new LitArg(intLit(0)), new VarArg(pXs))),
        new Binder(pDone, UNLIFTED1, false), new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), contents)));
    Expr alloc = new CaseE(
        new OpE(primop("newPinnedByteArray#"),
            List.of(new VarArg(pLen), new VarArg(realWorldId)), UNLIFTED1, null),
        new Binder(pDummy, UNLIFTED1, false), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon, null, List.of(new Binder(pMba, UNLIFTED1, false)), runFill)));
    Bind packB = new Bind(new Binder(packFn, List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(pLen, INT1, false), new Binder(pXs, LIFTED1, false)),
            alloc, List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT), false));

    return new Doc(u, m, List.of(),
        List.of(new BindGroup(true, List.of(fillB, packB))),
        ctors, tycons, exts, new Interface("22222222222222222222222222222222", Map.of()));
  }

  /**
   * Self-contained {@code W28GAddr} module exercising {@code Rep.ADDR} lanes
   * inside {@code $jvmDirect}: {@code mutableByteArrayContents#},
   * {@code plusAddr#}, {@code minusAddr#}, {@code eqAddr#},
   * {@code writeWord8OffAddr#}, {@code readWord8OffAddr#}, {@code touch#},
   * and {@code GHC.Internal.Real.overflowError} cold-guard deoptimization.
   */
  private static Doc buildAddrDirectDoc() {
    String u = "main";
    String m = "W28GAddr";
    Ident intTy = tyId("ghc-internal", "GHC.Internal.Types", "Int");

    Ident iCon = conId("ghc-internal", "GHC.Internal.Types", "I#");
    Ident mkSoloCon = conId("ghc-internal", "GHC.Internal.Types", "MkSolo#");
    Ident unitCon = conId("ghc-internal", "GHC.Internal.Types", "(##)");

    Map<String, Constructor> ctors = new LinkedHashMap<>(realFixtureDoc.constructors());
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(realFixtureDoc.tycons());

    Ident realWorldId = extId("ghc-internal", "GHC.Internal.Prim", "realWorld#");
    Ident voidId = extId("ghc-internal", "GHC.Internal.Prim", "void#");
    Ident overflowId = extId("ghc-internal", "GHC.Internal.Real", "overflowError");

    Map<String, External> exts = new LinkedHashMap<>(realFixtureDoc.externals());

    // writeAddrLoop(cur :: Addr#, end :: Addr#, i :: Int#, seed :: Int#) :: Addr#
    Ident writeLoop = topId(u, m, "writeAddrLoop");
    Ident wCur = lid("wCur", 1);
    Ident wEnd = lid("wEnd", 2);
    Ident wI = lid("wI", 3);
    Ident wSeed = lid("wSeed", 4);
    Ident wEq = lid("wEq", 5);
    Ident wMul = lid("wMul", 6);
    Ident wAdd = lid("wAdd", 7);
    Ident wWd = lid("wWd", 8);
    Ident wB = lid("wB", 9);
    Ident wSt = lid("wSt", 10);
    Ident wNext = lid("wNext", 11);
    Ident wI1 = lid("wI1", 12);

    Expr wRec = new CaseE(
        new OpE(primop("plusAddr#"), List.of(new VarArg(wCur), new LitArg(intLit(1))), ADDR1, null),
        new Binder(wNext, ADDR1, false), primAlt(Rep.ADDR),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(wI), new LitArg(intLit(1))), INT1, null),
                new Binder(wI1, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new App(writeLoop, List.of(
                        new VarArg(wNext), new VarArg(wEnd),
                        new VarArg(wI1), new VarArg(wSeed)))))))));
    Expr wStore = new CaseE(
        new OpE(primop("*#"), List.of(new VarArg(wI), new LitArg(intLit(5))), INT1, null),
        new Binder(wMul, INT1, false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(wMul), new VarArg(wSeed)), INT1, null),
                new Binder(wAdd, INT1, false), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("int2Word#"), List.of(new VarArg(wAdd)), List.of(Rep.WORD), null),
                        new Binder(wWd, List.of(Rep.WORD), false), primAlt(Rep.WORD),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(primop("wordToWord8#"), List.of(new VarArg(wWd)), WORD8_1, null),
                                new Binder(wB, WORD8_1, false), primAlt(Rep.WORD8),
                                List.of(new Alt("default", null, null, List.of(),
                                    new CaseE(
                                        new OpE(primop("writeWord8OffAddr#"),
                                            List.of(new VarArg(wCur), new LitArg(intLit(0)),
                                                new VarArg(wB), new VarArg(voidId)),
                                            List.of(), null),
                                        new Binder(wSt, List.of(), false), new AltType("multi", 0, null, null),
                                        List.of(new Alt("data", unitCon, null, List.of(), wRec)))))))))))))));
    Expr wBody = new CaseE(
        new OpE(primop("eqAddr#"), List.of(new VarArg(wCur), new VarArg(wEnd)), INT1, null),
        new Binder(wEq, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), new App(wCur, List.of())),
            new Alt("default", null, null, List.of(), wStore)));
    Bind writeLoopB = new Bind(new Binder(writeLoop, ADDR1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(wCur, ADDR1, false), new Binder(wEnd, ADDR1, false),
                new Binder(wI, INT1, false), new Binder(wSeed, INT1, false)),
            wBody, ADDR1, false));

    // readAddrLoop(mba :: MutableByteArray#, cur :: Addr#, end :: Addr#, guard :: Int#, acc :: Int#) :: Int#
    // Includes touch# on mba AND cold overflowError arm when guard <# 0#.
    Ident readLoop = topId(u, m, "readAddrLoop");
    Ident rMba = lid("rMba", 30);
    Ident rCur = lid("rCur", 31);
    Ident rEnd = lid("rEnd", 32);
    Ident rGuard = lid("rGuard", 33);
    Ident rAcc = lid("rAcc", 34);
    Ident rNeg = lid("rNeg", 35);
    Ident rOvBox = lid("rOvBox", 36);
    Ident rOvVal = lid("rOvVal", 37);
    Ident rEq = lid("rEq", 38);
    Ident rTSt = lid("rTSt", 39);
    Ident rRdD = lid("rRdD", 40);
    Ident rB = lid("rB", 41);
    Ident rW = lid("rW", 42);
    Ident rBi = lid("rBi", 43);
    Ident rAcc1 = lid("rAcc1", 44);
    Ident rNext = lid("rNext", 45);

    Expr coldOverflow = new CaseE(
        new App(overflowId, List.of()), new Binder(rOvBox, LIFTED1, false),
        new AltType("alg", 0, intTy, null),
        List.of(new Alt("data", iCon, null, List.of(new Binder(rOvVal, INT1, false)),
            new App(rOvVal, List.of()))));
    Expr rDone = new CaseE(
        new OpE(primop("touch#"), List.of(new VarArg(rMba), new VarArg(voidId)), List.of(), null),
        new Binder(rTSt, List.of(), false), new AltType("multi", 0, null, null),
        List.of(new Alt("data", unitCon, null, List.of(), new App(rAcc, List.of()))));
    Expr rStep = new CaseE(
        new OpE(primop("readWord8OffAddr#"),
            List.of(new VarArg(rCur), new LitArg(intLit(0)), new VarArg(voidId)), WORD8_1, null),
        new Binder(rRdD, WORD8_1, false), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon, null, List.of(new Binder(rB, WORD8_1, false)),
            new CaseE(
                new OpE(primop("word8ToWord#"), List.of(new VarArg(rB)), List.of(Rep.WORD), null),
                new Binder(rW, List.of(Rep.WORD), false), primAlt(Rep.WORD),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("word2Int#"), List.of(new VarArg(rW)), INT1, null),
                        new Binder(rBi, INT1, false), primAlt(Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new OpE(primop("+#"), List.of(new VarArg(rAcc), new VarArg(rBi)), INT1, null),
                                new Binder(rAcc1, INT1, false), primAlt(Rep.INT),
                                List.of(new Alt("default", null, null, List.of(),
                                    new CaseE(
                                        new OpE(primop("plusAddr#"), List.of(new VarArg(rCur), new LitArg(intLit(1))), ADDR1, null),
                                        new Binder(rNext, ADDR1, false), primAlt(Rep.ADDR),
                                        List.of(new Alt("default", null, null, List.of(),
                                            new App(readLoop, List.of(
                                                new VarArg(rMba), new VarArg(rNext), new VarArg(rEnd),
                                                new VarArg(rGuard), new VarArg(rAcc1))))))))))))))))));
    Expr rMain = new CaseE(
        new OpE(primop("eqAddr#"), List.of(new VarArg(rCur), new VarArg(rEnd)), INT1, null),
        new Binder(rEq, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), rDone),
            new Alt("default", null, null, List.of(), rStep)));
    Expr rBody = new CaseE(
        new OpE(primop("<#"), List.of(new VarArg(rGuard), new LitArg(intLit(0))), INT1, null),
        new Binder(rNeg, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(), coldOverflow),
            new Alt("default", null, null, List.of(), rMain)));
    Bind readLoopB = new Bind(new Binder(readLoop, INT1, false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(rMba, UNLIFTED1, false), new Binder(rCur, ADDR1, false),
                new Binder(rEnd, ADDR1, false), new Binder(rGuard, INT1, false),
                new Binder(rAcc, INT1, false)),
            rBody, INT1, false));

    // runAddrKernel(n :: Int#, seed :: Int#) :: Int#
    Ident runK = topId(u, m, "runAddrKernel");
    Ident kN = lid("kN", 60);
    Ident kSeed = lid("kSeed", 61);
    Ident kNeg = lid("kNeg", 62);
    Ident kAllocSz = lid("kSz", 63);
    Ident kDummy = lid("kDm", 64);
    Ident kMba = lid("kMba", 65);
    Ident kBase = lid("kBase", 66);
    Ident kSpan = lid("kSpan", 67);
    Ident kEnd = lid("kEnd", 68);
    Ident kWEnd = lid("kWEnd", 69);
    Ident kDiff = lid("kDiff", 70);
    Ident kSum = lid("kSum", 71);

    Expr runWithSz = new CaseE(
        new OpE(primop("newPinnedByteArray#"),
            List.of(new VarArg(kAllocSz), new VarArg(realWorldId)), UNLIFTED1, null),
        new Binder(kDummy, UNLIFTED1, false), new AltType("multi", 1, null, null),
        List.of(new Alt("data", mkSoloCon, null, List.of(new Binder(kMba, UNLIFTED1, false)),
            new CaseE(
                new OpE(primop("mutableByteArrayContents#"), List.of(new VarArg(kMba)), ADDR1, null),
                new Binder(kBase, ADDR1, false), primAlt(Rep.ADDR),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("plusAddr#"), List.of(new VarArg(kBase), new VarArg(kSpan)), ADDR1, null),
                        new Binder(kEnd, ADDR1, false), primAlt(Rep.ADDR),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(
                                new App(writeLoop, List.of(new VarArg(kBase), new VarArg(kEnd),
                                    new LitArg(intLit(0)), new VarArg(kSeed))),
                                new Binder(kWEnd, ADDR1, false), primAlt(Rep.ADDR),
                                List.of(new Alt("default", null, null, List.of(),
                                    new CaseE(
                                        new OpE(primop("minusAddr#"), List.of(new VarArg(kWEnd), new VarArg(kBase)), INT1, null),
                                        new Binder(kDiff, INT1, false), primAlt(Rep.INT),
                                        List.of(new Alt("default", null, null, List.of(),
                                            new CaseE(
                                                new App(readLoop, List.of(
                                                    new VarArg(kMba), new VarArg(kBase), new VarArg(kEnd),
                                                    new VarArg(kN), new LitArg(intLit(0)))),
                                                new Binder(kSum, INT1, false), primAlt(Rep.INT),
                                                List.of(new Alt("default", null, null, List.of(),
                                                    new OpE(primop("+#"),
                                                        List.of(new VarArg(kSum), new VarArg(kDiff)),
                                                        INT1, null)))))))))))))))))));

    Expr clamp = new CaseE(
        new OpE(primop("<#"), List.of(new VarArg(kN), new LitArg(intLit(0))), INT1, null),
        new Binder(kNeg, INT1, false), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit(1), List.of(),
                new CaseE(new LitE(intLit(1)), new Binder(kAllocSz, INT1, false), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(new LitE(intLit(0)), new Binder(kSpan, INT1, false), primAlt(Rep.INT),
                            List.of(new Alt("default", null, null, List.of(), runWithSz))))))),
            new Alt("default", null, null, List.of(),
                new CaseE(new App(kN, List.of()), new Binder(kAllocSz, INT1, false), primAlt(Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(new App(kN, List.of()), new Binder(kSpan, INT1, false), primAlt(Rep.INT),
                            List.of(new Alt("default", null, null, List.of(), runWithSz)))))))));

    Bind runKB = new Bind(new Binder(runK, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(kN, INT1, false), new Binder(kSeed, INT1, false)),
            clamp, INT1, false));

    return new Doc(u, m, List.of(),
        List.of(new BindGroup(true, List.of(writeLoopB, readLoopB, runKB))),
        ctors, tycons, exts, new Interface("33333333333333333333333333333333", Map.of()));
  }

  // ------------------------------------------------ Helpers

  /**
   * Fresh {@link Linker} over {@code files} with cleared RTS static
   * registries. Every gate links the same module names from successive
   * jars (unoptimized/optimized, shifted, direct/eager): without the
   * resets the static registries keep the previous jar's classes, so a
   * later link resolves stale {@code Info}s (wrong values or "no exported
   * binding" refusals) and accumulates every linked image until a 1g heap
   * fails in manifest ingest. Mirrors Wave28E's {@code prepareBench}
   * hygiene; callers link, measure, and release before the next variant.
   */
  private static Linker linkFresh(Map<String, byte[]> files) throws Exception {
    ghcjvm.rts.ImportBootstrap.resetForTests();
    ghcjvm.rts.CafRegistry.resetForTests();
    ghcjvm.rts.PapSpecializer.resetForTests();
    ghcjvm.rts.CombinatorSpecializer.resetForTests();
    return new Linker(files);
  }

  private static Map<String, byte[]> compileWithBoot(Path work, String tag, Doc mainDoc,
      String optFlag) throws Exception {
    Path docPath = work.resolve(tag + ".jstg.json");
    Files.writeString(docPath, Writer.write(mainDoc));
    Path rawJar = work.resolve(tag + ".raw.jar");
    List<String> argv = new ArrayList<>(List.of(
        optFlag,
        "--jar", rawJar.toString(),
        "--boot-docs", bootDocsDir.toString(),
        docPath.toString()));
    if ("W28GPack".equals(mainDoc.module())) {
      Doc bsCompanion = buildByteStringPackCompanionDoc();
      JstgVerify.verify(bsCompanion);
      Path bsPath = work.resolve(tag + ".bs.jstg.json");
      Files.writeString(bsPath, Writer.write(bsCompanion));
      argv.add(bsPath.toString());
    }
    int rc = Main.run(argv.toArray(new String[0]));
    check(rc == 0, "w28g.compile-" + tag);
    if (cachedBootEntries == null) {
      cachedBootEntries = jarEntries(bootJarPath);
    }
    Map<String, byte[]> entries = new LinkedHashMap<>(cachedBootEntries);
    entries.putAll(jarEntries(rawJar));
    return entries;
  }

  private static long execInt2(Info info, long a0, long a1) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve");
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = a0;
    f.w[1] = a1;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static Map<String, byte[]> jarEntries(Path jar) throws Exception {
    Map<String, byte[]> out = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (e.isDirectory()) {
          continue;
        }
        String n = e.getName();
        if (n.endsWith(".class") || n.endsWith(".link.json")) {
          try (var in = jf.getInputStream(e)) {
            out.put(n, in.readAllBytes());
          }
        }
      }
    }
    return out;
  }

  private static int countOccurrences(byte[] haystack, String needle) {
    String s = new String(haystack, StandardCharsets.ISO_8859_1);
    int count = 0;
    int idx = 0;
    while ((idx = s.indexOf(needle, idx)) >= 0) {
      count++;
      idx += needle.length();
    }
    return count;
  }

  private static Ident topId(String unit, String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, mod, "v", name, null, -1);
  }

  private static Ident extId(String unit, String mod, String name) {
    return topId(unit, mod, name);
  }

  private static Ident conId(String unit, String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, mod, "d", name, null, -1);
  }

  private static Ident tyId(String unit, String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, mod, "t", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(long v) {
    return new Lit("number", "int", Long.toString(v), null, null, null, null, null);
  }

  private static Lit numLit(String type, String val) {
    return new Lit("number", type, val, null, null, null, null, null);
  }

  private static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }
}
