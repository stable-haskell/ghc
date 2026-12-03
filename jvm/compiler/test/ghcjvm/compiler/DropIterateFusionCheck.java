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
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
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
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Drop/iterate fusion triad companion: general {@code drop k} producer
 * semantics through the real pipeline, plus the word-bitops defect
 * signature.
 *
 * <p>Background. {@code 332b6fdb6} replaced {@code tail (iterate nextWord
 * ...)} with {@code drop 1 (iterate nextWord ...)} in the canonical
 * tier-2 word-bitops kernel. GHC {@code -O1} no longer emits the
 * case-peel ({@code case iterate f x of [] -> err; (:) ds xs -> ...
 * $wunsafeTake ww xs}) that {@code stream-fold} recognizes; it emits
 * {@code case iterate f x of { default -> case $wunsafeDrop[Main] 1#
 * scrut of { default -> $wunsafeTake ww scrut } } } with the take
 * count-case floated outside the iterate case. {@code
 * StreamFoldFusionPass.matchTakeTailIterate} refuses that shape, so the
 * kernel falls back to boxed lazy list allocation (direct {@code ~1.0x}
 * to {@code 11.70x}).
 *
 * <p>This check pins the defect signature and the general {@code drop}
 * contract WITHOUT changing any expectation of the existing
 * {@code Wave28DStreamFoldFusionCheck} gate (which stays red until the
 * owning lane teaches {@code stream-fold} the drop shape):
 *
 * <ul>
 *   <li>regression: the canonical kernel JSTG carries the {@code
 *       $wunsafeDrop} interposition and {@code stream-fold} now fuses it
 *       into direct + wrapper loops with a shared skip loop ({@code >= 2}
 *       fused loops, {@code >= 1} skip loop; the pre-fix tree produced
 *       zero fused loops, pinned by the parent-commit triad leg);</li>
 *   <li>positive (+): synthetic {@code sum (take n (drop k (iterate
 *       (+1) seed)))} programs evaluate to closed-form sums pre/post
 *       {@code JstgOpt} for {@code k = 0, -3, 1, 5}, runtime {@code k},
 *       {@code n = 0}, finite-list short-stop {@code drop 10 [1,2,3]},
 *       and lazy-error skip {@code take 1 (drop 1 (loop : 42 : []))};
 *       the real kernel agrees pre/post on small configs through
 *       program JARs on the real RTS;</li>
 *   <li>negative (-): drop without a bounding take refuses {@code
 *       stream-fold} with zero rewrites (fail-closed, no hang); every
 *       synthetic doc verifies pre/post and every compiled class
 *       passes the HotSpot verifier via {@link Loader#check}.</li>
 * </ul>
 *
 * <p>HANDOFF (owning lane: stream-fold): RESOLVED by generalizing
 * {@code matchTakeTailIterate} to the drop shape in
 * {@code StreamFoldFusionPass.matchTakeDropIterate} (literal AND runtime
 * {@code k}, inverted count-case nesting, default-only iterate alt,
 * worker-understanding for the recursive drop with exact
 * force-exactly-k-cons-cells strictness via a shared skip loop). The
 * Codegen-time {@code FoldShowLowering}/{@code ListIntrinsic} lanes are
 * untouched: no new RTS evaluator op exists, and {@code jvm/rts/} stays
 * out of bounds. This check now asserts {@code
 * drop.fused-direct-and-wrapper-present} ({@code >= 2} fused loops plus
 * the shared skip loop, as on the tail kernel); the allocation-cut
 * assertions live in {@code Wave28DStreamFoldFusionCheck}, green on the
 * same kernel.
 */
public final class DropIterateFusionCheck {
  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      realKernelShape();
      syntheticUnits();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("DropIterateFusionCheck: " + passed + "/" + total + " assertions passed");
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

  // ------------------------------------------------------- real kernel
  private static Path resolveRepoBuildPath(String envName, String relPath) {
    if (envName != null) {
      String override = System.getenv(envName);
      if (override != null && !override.isBlank()) {
        return Paths.get(override);
      }
    }
    return Paths.get(relPath);
  }

  private static void realKernelShape() throws Exception {
    Path frontend = resolveRepoBuildPath(
        "GHC_JVM_FRONTEND", ".build/frontend/bin/ghc-jvm-frontend");
    check(Files.isRegularFile(frontend) && Files.isExecutable(frontend), "drop.frontend-present");
    if (!Files.isRegularFile(frontend) || !Files.isExecutable(frontend)) {
      throw new IllegalStateException("ghc-jvm-frontend absent at " + frontend);
    }
    Path work = Files.createTempDirectory("drop-iter-fusion-");
    Path harnessSrc = Paths.get("benchmarks/harness/BenchmarkHarness.hs");
    Path mainSrc = Paths.get("benchmarks/suite/tier2/word-bitops/Main.hs");
    check(Files.isRegularFile(harnessSrc), "drop.harness-src-present");
    check(Files.isRegularFile(mainSrc), "drop.main-src-present");
    Files.copy(harnessSrc, work.resolve("BenchmarkHarness.hs"));
    Files.copy(mainSrc, work.resolve("Main.hs"));
    List<String> cmd = List.of(frontend.toString(), "--jstg-out", work.toString(),
        "-O1", "-fdicts-strict", "-fspec-constr", "-flate-dmd-anal",
        "-funbox-small-strict-fields",
        work.resolve("Main.hs").toString(), work.resolve("BenchmarkHarness.hs").toString());
    ProcessBuilder pb = new ProcessBuilder(cmd);
    pb.redirectErrorStream(true);
    Process proc = pb.start();
    String out = new String(proc.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    int exit = proc.waitFor();
    check(exit == 0, "drop.frontend-exit-0");
    if (exit != 0) {
      System.out.println("info drop.frontend-log=" + out);
      throw new IllegalStateException("frontend failed");
    }
    Path mainJson = work.resolve("Main.jstg.json");
    Path harnessJson = work.resolve("BenchmarkHarness.jstg.json");
    check(Files.isRegularFile(mainJson), "drop.main-jstg-emitted");
    check(Files.isRegularFile(harnessJson), "drop.harness-jstg-emitted");
    String raw = Files.readString(mainJson);
    check(raw.contains("\"name\":\"$wunsafeDrop\""), "drop.regression-drop-interposition-present");
    check(raw.contains("\"name\":\"$wunsafeTake\""), "drop.take-worker-present");
    check(raw.contains("\"name\":\"iterate\""), "drop.iterate-present");
    Doc doc = Reader.read(Files.readAllBytes(mainJson));
    check(doc != null && doc.bindings() != null && !doc.bindings().isEmpty(), "drop.main-jstg-parse");
    OptCtx ctx = new OptCtx(true, 4);
    Doc optDoc = JstgOpt.run(doc, "default", ctx);
    try {
      JstgVerify.verify(optDoc);
      ok("drop.verify-post-opt");
    } catch (Exception e) {
      String msg = String.valueOf(e.getMessage());
      failures.add("drop.verify-post-opt: " + msg.substring(0, Math.min(300, msg.length())));
      System.out.println("FAIL drop.verify-post-opt");
      total++;
    }
    try {
      String text = Writer.write(optDoc);
      Doc back = Reader.read(text.getBytes(StandardCharsets.UTF_8));
      JstgVerify.verify(back);
      ok("drop.writer-roundtrip-verify");
    } catch (Exception e) {
      failures.add("drop.writer-roundtrip: " + e);
      System.out.println("FAIL drop.writer-roundtrip");
      total++;
    }
    int fused = countFusedLoops(optDoc);
    System.out.println("info drop.fused-loops=" + fused);
    int skips = countSkipLoops(optDoc);
    System.out.println("info drop.skip-loops=" + skips);
    // FIXED (see class HANDOFF): matchTakeDropIterate fuses the drop
    // interposition into direct + wrapper loops with a shared skip loop.
    check(fused >= 2, "drop.fused-direct-and-wrapper-present");
    check(skips >= 1, "drop.skip-loop-present");
    check(fusedLoopStructure(optDoc), "drop.fused-loop-structure");
    check(passHasDropMatcher(), "drop.fix-marker-present");
    Path bootDocs = resolveRepoBuildPath(null, ".build/boot-archive/docs");
    Path closureDocs = resolveRepoBuildPath(null, ".build/testsuite-closure");
    Path bootArchive = resolveRepoBuildPath(null, ".build/boot-archive/boot-archive.jar");
    check(Files.isDirectory(bootDocs), "drop.boot-docs-present");
    check(Files.isDirectory(closureDocs), "drop.closure-docs-present");
    check(Files.isRegularFile(bootArchive), "drop.boot-archive-present");
    Path closureJar = work.resolve("drop-closure.jar");
    compileWithMain(closureJar, List.of(bootDocs), closureUserDocs(closureDocs));
    dropJarExec(work, mainJson, harnessJson, optDoc, bootDocs, closureDocs, bootArchive, closureJar);
    dropVariantLegs(work, mainJson, harnessJson, bootDocs, closureDocs, bootArchive, closureJar);
  }

  /**
   * Pre/post program-JAR execution of the real drop kernel on the real
   * RTS. IO-free bench entries call the real {@code main2} chain with
   * literal useWrapper/count, so no harness IO (unlinkable under the
   * admission allowlist) is involved. Small configs keep the committed
   * check fast; the release timing comparison rides on the same
   * entries manually.
   */
  private static void dropJarExec(Path work, Path mainJson, Path harnessJson, Doc optDoc,
      Path bootDocs, Path closureDocs, Path bootArchive, Path closureJar) throws Exception {
    // Canonical exec configs cover every NativeParityWordBitops config
    // (both entries run each pair): (20000,42), (20000,7), (1,7), (100,42).
    dropVariantJarExec(work, harnessJson, bootDocs, closureDocs, bootArchive, closureJar,
        Reader.read(Files.readAllBytes(mainJson)), optDoc, "canonical",
        new long[][]{{20000, 42}, {20000, 7}, {1, 7}, {100, 42}});
  }

  /**
   * Pre/post program-JAR A/B for one producer doc pair. Both docs share the
   * same (possibly rewritten) drop count so every config must agree
   * exactly; values print as {@code info} lines for the independent
   * oracle cross-check.
   */
  private static void dropVariantJarExec(Path work, Path harnessJson,
      Path bootDocs, Path closureDocs, Path bootArchive, Path closureJar,
      Doc preMainDoc, Doc postMainDoc, String tag, long[][] execConfigs) throws Exception {
    Doc benchPreDoc = withDropBenchBinds(preMainDoc);
    JstgVerify.verify(benchPreDoc);
    ok("drop.bench-pre-verify-" + tag);
    Path benchPreJson = work.resolve("Main.dropbench.pre." + tag + ".jstg.json");
    Files.writeString(benchPreJson, Writer.write(benchPreDoc));
    Doc benchPostDoc = withDropBenchBinds(postMainDoc);
    JstgVerify.verify(benchPostDoc);
    ok("drop.bench-post-verify-" + tag);
    Path benchPostJson = work.resolve("Main.dropbench.post." + tag + ".jstg.json");
    Files.writeString(benchPostJson, Writer.write(benchPostDoc));
    Path preJar = work.resolve("drop-pre." + tag + ".jar");
    Path postJar = work.resolve("drop-post." + tag + ".jar");
    Path preRaw = work.resolve("drop-pre." + tag + ".raw.jar");
    Path postRaw = work.resolve("drop-post." + tag + ".raw.jar");
    compileWithMain(preRaw, List.of(bootDocs, closureDocs), List.of(benchPreJson, harnessJson));
    compileWithMain(postRaw, List.of(bootDocs, closureDocs), List.of(benchPostJson, harnessJson));
    mergeProgramJar(preJar, preRaw, closureJar, bootArchive);
    mergeProgramJar(postJar, postRaw, closureJar, bootArchive);
    check(Files.isRegularFile(preJar) && Files.size(preJar) > 0, "drop.pre-jar-built-" + tag);
    check(Files.isRegularFile(postJar) && Files.size(postJar) > 0, "drop.post-jar-built-" + tag);
    byte[] preBytes = Files.readAllBytes(preJar);
    byte[] postBytes = Files.readAllBytes(postJar);
    for (String variant : List.of("direct", "wrapper")) {
      String entry = "benchDrop" + Character.toUpperCase(variant.charAt(0)) + variant.substring(1);
      BenchHandle hPre = prepareBench(preBytes, entry);
      BenchHandle hPost = prepareBench(postBytes, entry);
      for (long[] cfg : execConfigs) {
        long preOut = runBench(hPre, cfg[0], cfg[1]);
        long postOut = runBench(hPost, cfg[0], cfg[1]);
        check(preOut == postOut, "drop.exec-identical-" + tag + "-" + variant
            + "-words" + cfg[0] + "-seed" + cfg[1]);
        System.out.println("info drop.exec-" + tag + "-" + variant + "-words" + cfg[0]
            + "-seed" + cfg[1] + "=" + postOut);
      }
    }
  }

  /**
   * Fused coverage of the repaired drop path beyond the canonical
   * {@code drop 1}: literal {@code 5} (multi-step skip), {@code 0} and
   * {@code -3} (no-skip edge), a large literal (runtime skip loop, no
   * unrolling), the take-count-reuse {@code drop n} shape, and the
   * floated {@code case} count shape of a runtime {@code drop k}. Each
   * variant is rewritten from the real kernel doc, fused by the real
   * pipeline, and executed pre/post on the real RTS.
   */
  private static void dropVariantLegs(Path work, Path mainJson, Path harnessJson,
      Path bootDocs, Path closureDocs, Path bootArchive, Path closureJar) throws Exception {
    Doc canonical = Reader.read(Files.readAllBytes(mainJson));
    dropLitVariant(work, harnessJson, bootDocs, closureDocs, bootArchive, closureJar,
        canonical, 5L, "lit5", new long[][]{{2000, 42}, {0, 7}});
    dropLitVariant(work, harnessJson, bootDocs, closureDocs, bootArchive, closureJar,
        canonical, 0L, "lit0", new long[][]{{2000, 42}, {5, 7}});
    dropLitVariant(work, harnessJson, bootDocs, closureDocs, bootArchive, closureJar,
        canonical, -3L, "litneg3", new long[][]{{2000, 42}, {5, 7}});
    dropLitVariant(work, harnessJson, bootDocs, closureDocs, bootArchive, closureJar,
        canonical, 100000L, "litbig", new long[][]{{5, 42}});
    dropReuseWwVariant(work, harnessJson, bootDocs, closureDocs, bootArchive, closureJar,
        canonical);
    dropFloatedVariant(work, harnessJson, bootDocs, closureDocs, bootArchive, closureJar,
        canonical);
  }

  private static void dropLitVariant(Path work, Path harnessJson,
      Path bootDocs, Path closureDocs, Path bootArchive, Path closureJar,
      Doc canonical, long lit, String tag, long[][] configs) throws Exception {
    Doc pre = rewriteDropLit(cloneDoc(canonical), lit);
    check(pre != null, "drop.variant-" + tag + "-rewritten");
    Doc post = runOpt(pre);
    int fused = countFusedLoops(post);
    System.out.println("info drop.variant-" + tag + "-fused-loops=" + fused);
    check(fused >= 2, "drop.variant-" + tag + "-fused");
    check(countSkipLoops(post) >= 1, "drop.variant-" + tag + "-skip");
    JstgVerify.verify(pre);
    ok("drop.variant-" + tag + "-pre-verify");
    // The Main-local $wunsafeDrop worker is specialized for the literal-1
    // call site (base case `1#`, default arm decrements): a non-positive
    // count never reaches the base case and diverges on the infinite
    // stream, so the unfused worker cannot serve as the execution
    // reference for lit0/litneg3. For k <= 0, `drop k` is the identity
    // (Haskell Report), so the reference elides the drop call while the
    // fused program under test keeps it; agreement still pins the fused
    // loop, and the independent integer oracle pins the absolute values.
    Doc preRef = pre;
    if (lit <= 0) {
      preRef = elideNonPositiveDrop(pre);
      check(preRef != null, "drop.variant-" + tag + "-nonpositive-drop-elided");
      JstgVerify.verify(preRef);
      ok("drop.variant-" + tag + "-ref-verify");
    }
    dropVariantJarExec(work, harnessJson, bootDocs, closureDocs, bootArchive, closureJar,
        preRef, post, tag, configs);
    ok("drop.variant-" + tag + "-done");
  }

  private static void dropReuseWwVariant(Path work, Path harnessJson,
      Path bootDocs, Path closureDocs, Path bootArchive, Path closureJar,
      Doc canonical) throws Exception {
    Doc pre = rewriteDropReuseWw(cloneDoc(canonical));
    check(pre != null, "drop.variant-reuseww-rewritten");
    Doc post = runOpt(pre);
    int fused = countFusedLoops(post);
    System.out.println("info drop.variant-reuseww-fused-loops=" + fused);
    check(fused >= 2, "drop.variant-reuseww-fused");
    check(countSkipLoops(post) >= 1, "drop.variant-reuseww-skip");
    JstgVerify.verify(pre);
    ok("drop.variant-reuseww-pre-verify");
    dropVariantJarExec(work, harnessJson, bootDocs, closureDocs, bootArchive, closureJar,
        pre, post, "reuseww", new long[][]{{2000, 42}, {5, 7}});
    ok("drop.variant-reuseww-done");
  }

  private static void dropFloatedVariant(Path work, Path harnessJson,
      Path bootDocs, Path closureDocs, Path bootArchive, Path closureJar,
      Doc canonical) throws Exception {
    Doc pre = rewriteDropFloated(cloneDoc(canonical));
    check(pre != null, "drop.variant-floated-rewritten");
    Doc post = runOpt(pre);
    int fused = countFusedLoops(post);
    System.out.println("info drop.variant-floated-fused-loops=" + fused);
    check(fused >= 2, "drop.variant-floated-fused");
    check(countSkipLoops(post) >= 1, "drop.variant-floated-skip");
    JstgVerify.verify(pre);
    ok("drop.variant-floated-pre-verify");
    dropVariantJarExec(work, harnessJson, bootDocs, closureDocs, bootArchive, closureJar,
        pre, post, "floated", new long[][]{{2000, 42}, {5, 7}});
    ok("drop.variant-floated-done");
  }

  private static Doc cloneDoc(Doc doc) throws Exception {
    return Reader.read(Writer.write(doc).getBytes(StandardCharsets.UTF_8));
  }

  private static Doc runOpt(Doc doc) {
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.run(doc, "default", ctx);
    JstgVerify.verify(out);
    ok("drop.variant-opt-verify");
    return out;
  }

  /**
   * Replace the {@code $wunsafeDrop} literal count with {@code lit}.
   * Returns a new doc, or null when the shape is absent (fail-closed).
   */
  private static Doc rewriteDropLit(Doc doc, long lit) {
    boolean[] done = new boolean[]{false};
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), rewriteDropLitExpr(c.body(), lit, done),
                c.typeReps(), c.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        items.add(new BindGroup(g.rec(), binds));
      } else {
        items.add(item);
      }
    }
    if (!done[0]) {
      return null;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  private static Expr rewriteDropLitExpr(Expr e, long lit, boolean[] done) {
    if (e instanceof App a && !done[0] && isDropApp(a) && a.args().size() == 2
        && a.args().get(0) instanceof LitArg la && la.lit() != null
        && "int".equals(la.lit().type())) {
      done[0] = true;
      List<Arg> args = new ArrayList<>(a.args());
      Lit old = la.lit();
      args.set(0, new LitArg(new Lit(old.kind(), old.type(), Long.toString(lit),
          old.bits(), old.bytes(), old.rubbishReps(), old.labelName(), old.labelWhat())));
      return new App(a.fun(), List.copyOf(args));
    }
    return rewriteDropKids(e, x -> rewriteDropLitExpr(x, lit, done));
  }

  private static boolean isDropApp(App a) {
    String n = a.fun().name();
    return "$wunsafeDrop".equals(n) || "unsafeDrop".equals(n) || "$wdrop".equals(n)
        || "drop".equals(n);
  }

  /**
   * Elide a non-positive literal {@code drop} call, replacing the case
   * scrutinee {@code drop k scrut} (integer literal {@code k <= 0}) with
   * the scrutinee itself. Denotationally the identity for {@code k <= 0}
   * (Haskell Report), used only for the execution reference of the
   * lit0/litneg3 variants whose unfused specialized worker cannot run.
   * Returns a new doc, or null when the shape is absent (fail-closed).
   */
  private static Doc elideNonPositiveDrop(Doc doc) {
    boolean[] done = new boolean[]{false};
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), elideNonPositiveDropExpr(c.body(), done),
                c.typeReps(), c.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        items.add(new BindGroup(g.rec(), binds));
      } else {
        items.add(item);
      }
    }
    if (!done[0]) {
      return null;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  private static Expr elideNonPositiveDropExpr(Expr e, boolean[] done) {
    if (!done[0] && e instanceof CaseE c && c.scrut() instanceof App sa
        && isDropApp(sa) && sa.args().size() == 2
        && sa.args().get(0) instanceof LitArg la && la.lit() != null
        && "int".equals(la.lit().type()) && isNonPositiveIntLit(la.lit())
        && sa.args().get(1) instanceof VarArg v) {
      done[0] = true;
      return new CaseE(new App(v.id(), List.of()), c.binder(), c.altType(), c.alts());
    }
    return rewriteDropKids(e, x -> elideNonPositiveDropExpr(x, done));
  }

  private static boolean isNonPositiveIntLit(Lit lit) {
    if (lit.value() == null) {
      return false;
    }
    try {
      return Long.parseLong(lit.value().trim()) <= 0;
    } catch (NumberFormatException nfe) {
      return false;
    }
  }

  private static boolean isTakeApp(App a) {
    String n = a.fun().name();
    return "$wunsafeTake".equals(n) || "unsafeTake".equals(n) || "$wtake".equals(n)
        || "take".equals(n);
  }

  /**
   * Rewrite {@code drop 1} to {@code drop ww} sharing the take count.
   * Returns a new doc, or null when the shape is absent (fail-closed).
   */
  private static Doc rewriteDropReuseWw(Doc doc) {
    boolean[] done = new boolean[]{false};
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), rewriteReuseWwExpr(c.body(), done),
                c.typeReps(), c.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        items.add(new BindGroup(g.rec(), binds));
      } else {
        items.add(item);
      }
    }
    if (!done[0]) {
      return null;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  private static Expr rewriteReuseWwExpr(Expr e, boolean[] done) {
    if (!done[0] && e instanceof CaseE c && c.scrut() instanceof App sa
        && isDropApp(sa) && sa.args().size() == 2 && c.alts().size() == 1) {
      Alt a = c.alts().get(0);
      if ("default".equals(a.c()) && a.con() == null && a.rhs() instanceof App ta
          && isTakeApp(ta) && ta.args().size() == 2
          && ta.args().get(0) instanceof VarArg ww) {
        done[0] = true;
        List<Arg> args = new ArrayList<>(sa.args());
        args.set(0, new VarArg(ww.id()));
        App drop2 = new App(sa.fun(), List.copyOf(args));
        return new CaseE(drop2, c.binder(), c.altType(), List.of(a));
      }
    }
    return rewriteDropKids(e, x -> rewriteReuseWwExpr(x, done));
  }

  /**
   * Rewrite {@code drop 1} to a runtime count cased on {@code count} (the
   * lifted take count in scope): {@code case count of I# x -> case
   * iterate ... of { default -> case $wunsafeDrop x ... }}. Mirrors the
   * runtime-{@code k} worker shape GHC emits for {@code drop k}.
   * Returns a new doc, or null when the shape is absent (fail-closed).
   */
  private static Doc rewriteDropFloated(Doc doc) {
    Ident countId = findCountScrut(doc);
    Ident iCon = findCon(doc, "I#");
    if (countId == null || iCon == null) {
      return null;
    }
    Constructor ic = doc.constructors().get(iCon.key());
    if (ic == null) {
      return null;
    }
    boolean[] done = new boolean[]{false};
    Set<String> taken = collectKeys(doc);
    int[] seed = new int[]{900000};
    Ident intTy = ic.tycon();
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), rewriteFloatedExpr(c.body(), countId, iCon, intTy,
                    taken, seed, done),
                c.typeReps(), c.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        items.add(new BindGroup(g.rec(), binds));
      } else {
        items.add(item);
      }
    }
    if (!done[0]) {
      return null;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  private static Ident findCon(Doc doc, String name) {
    for (Constructor c : doc.constructors().values()) {
      if (name.equals(c.id().name())) {
        return c.id();
      }
    }
    return null;
  }

  private static Ident findCountScrut(Doc doc) {
    ArrayDeque<Expr> work = new ArrayDeque<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
      }
    }
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof CaseE c && c.scrut() instanceof App sa && sa.args().isEmpty()
          && c.alts().size() == 1) {
        Alt a = c.alts().get(0);
        if ("data".equals(a.c()) && a.con() != null && "I#".equals(a.con().name())
            && a.binders().size() == 1) {
          return sa.fun();
        }
      }
      dropKidsInto(e, work);
    }
    return null;
  }

  private static Expr rewriteFloatedExpr(Expr e, Ident countId, Ident iCon,
      Ident intTy, Set<String> taken, int[] seed,
      boolean[] done) {
    if (!done[0] && e instanceof CaseE c && c.scrut() instanceof App sa
        && "iterate".equals(sa.fun().name()) && sa.args().size() == 2
        && c.alts().size() == 1) {
      Alt a = c.alts().get(0);
      if ("default".equals(a.c()) && a.con() == null) {
        Ident xId = freshBenchLocal(taken, "dropFloatedK", seed);
        boolean[] changed = new boolean[]{false};
        Expr withVar = substDropVar(a.rhs(), xId, changed);
        if (withVar != null && changed[0]) {
          done[0] = true;
          Alt kAlt = new Alt("data", iCon, null,
              List.of(new Binder(xId, List.of(Rep.INT), false)), new CaseE(sa,
                  c.binder(), c.altType(), List.of(new Alt(a.c(), a.con(), a.lit(),
                      a.binders(), withVar))));
          return new CaseE(new App(countId, List.of()),
              new Binder(freshBenchLocal(taken, "dropFloatedKB", seed),
                  List.of(Rep.LIFTED), false),
              new AltType("alg", 0, intTy, null), List.of(kAlt));
        }
      }
    }
    return rewriteDropKids(e, x -> rewriteFloatedExpr(x, countId, iCon,
        intTy, taken, seed, done));
  }

  /** Substitute the first {@code $wunsafeDrop} literal count with {@code xId}. */
  private static Expr substDropVar(Expr e, Ident xId, boolean[] changed) {
    if (e instanceof App a && isDropApp(a) && a.args().size() == 2
        && a.args().get(0) instanceof LitArg) {
      changed[0] = true;
      List<Arg> args = new ArrayList<>(a.args());
      args.set(0, new VarArg(xId));
      return new App(a.fun(), List.copyOf(args));
    }
    if (!changed[0] && e instanceof CaseE c) {
      // The real kernel nests the drop call as the scrutinee of the case
      // inside the iterate default-alt (case $wunsafeDrop 1 scrut of ...),
      // so the scrutinee must be searched too, not just the alt bodies.
      Expr scrut = substDropVar(c.scrut(), xId, changed);
      if (scrut == null) {
        return null;
      }
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Expr r = substDropVar(a.rhs(), xId, changed);
        if (r == null) {
          return null;
        }
        alts.add(r == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
      }
      boolean same = scrut == c.scrut();
      for (int i = 0; same && i < alts.size(); i++) {
        if (alts.get(i) != c.alts().get(i)) {
          same = false;
        }
      }
      if (same) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (!changed[0] && e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          Expr body = substDropVar(cc.body(), xId, changed);
          if (body == null) {
            return null;
          }
          binds.add(body == cc.body() ? b
              : new Bind(b.binder(), new Closure(cc.update(), cc.ccs(), cc.free(),
                  cc.args(), body, cc.typeReps(), cc.deadEnd())));
        } else {
          binds.add(b);
        }
      }
      Expr body = substDropVar(l.body(), xId, changed);
      if (body == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (!changed[0] && e instanceof TickE t) {
      Expr body = substDropVar(t.body(), xId, changed);
      return body == null ? null : body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private static void dropKidsInto(Expr e, ArrayDeque<Expr> work) {
    if (e instanceof CaseE c) {
      work.add(c.scrut());
      for (Alt a : c.alts()) {
        work.add(a.rhs());
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          work.add(cc.body());
        }
      }
      work.add(l.body());
    } else if (e instanceof TickE t) {
      work.add(t.body());
    }
  }

  /** Map {@code f} over the immediate expression children, rebuilding. */
  private static Expr rewriteDropKids(Expr e, java.util.function.Function<Expr, Expr> f) {
    if (e instanceof CaseE c) {
      Expr scrut = f.apply(c.scrut());
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Expr r = f.apply(a.rhs());
        alts.add(r == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
      }
      if (scrut == c.scrut()) {
        boolean same = true;
        for (int i = 0; i < alts.size(); i++) {
          if (alts.get(i) != c.alts().get(i)) {
            same = false;
            break;
          }
        }
        if (same) {
          return c;
        }
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cc) {
          Expr body = f.apply(cc.body());
          binds.add(body == cc.body() ? b
              : new Bind(b.binder(), new Closure(cc.update(), cc.ccs(), cc.free(),
                  cc.args(), body, cc.typeReps(), cc.deadEnd())));
        } else {
          binds.add(b);
        }
      }
      Expr body = f.apply(l.body());
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = f.apply(t.body());
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    if (e instanceof App a) {
      return e;
    }
    return e;
  }

  private static final class BenchHandle {
    final Linker linker;
    final Info info;

    BenchHandle(Linker linker, Info info) {
      this.linker = linker;
      this.info = info;
    }
  }

  private static BenchHandle prepareBench(byte[] jarBytes, String entry) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    try (var zin = new java.util.zip.ZipInputStream(new java.io.ByteArrayInputStream(jarBytes))) {
      java.util.zip.ZipEntry e;
      while ((e = zin.getNextEntry()) != null) {
        if (!e.isDirectory()
            && (e.getName().endsWith(".class") || e.getName().endsWith(".link.json"))) {
          files.put(e.getName(), zin.readAllBytes());
        }
      }
    }
    Linker linker = new Linker(files);
    Info info = linker.link("Main", entry, 2, List.of("int", "int"), List.of("int"));
    return new BenchHandle(linker, info);
  }

  private static long runBench(BenchHandle h, long count, long seed) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve");
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = count;
    f.w[1] = seed;
    f.next = h.info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("bench run status: " + status);
    }
    return f.w[0];
  }

  /** Closure user documents: every testsuite-closure doc plus the three
   * committed closure docs (disjoint module sets). */
  private static List<Path> closureUserDocs(Path closureDocs) throws Exception {
    List<Path> docs = new ArrayList<>();
    try (var stream = Files.list(closureDocs)) {
      stream.filter(p -> p.getFileName().toString().endsWith(".jstg.json")).sorted().forEach(docs::add);
    }
    docs.add(Paths.get("tests/boot-closure-services/closure/GHC.Internal.Prim.Panic.jstg.json"));
    docs.add(Paths.get("tests/weak-qual-src/closure/GHC.Internal.System.Mem.jstg.json"));
    docs.add(Paths.get("s0-prep/managed-span/closure/GHC.Internal.Control.Monad.jstg.json"));
    for (Path d : docs) {
      check(Files.isRegularFile(d), "drop.closure-doc-present");
    }
    return docs;
  }

  /** Merge boot entries, compiled closure entries, and raw app entries
   * (later wins) into one self-contained program JAR. */
  private static void mergeProgramJar(Path out, Path raw, Path closure, Path boot) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    for (Path jar : List.of(boot, closure, raw)) {
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          if (e.isDirectory()) {
            continue;
          }
          if (e.getName().equalsIgnoreCase("META-INF/MANIFEST.MF")) {
            continue;
          }
          try (var in = jf.getInputStream(e)) {
            entries.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    try (var outStream = new java.util.jar.JarOutputStream(Files.newOutputStream(out))) {
      for (Map.Entry<String, byte[]> e : entries.entrySet()) {
        outStream.putNextEntry(new java.util.zip.ZipEntry(e.getKey()));
        outStream.write(e.getValue());
        outStream.closeEntry();
      }
    }
    check(Files.isRegularFile(out) && Files.size(out) > 0, "drop.program-jar-merged");
  }

  /**
   * IO-free bench entries over the real drop kernel. Unlike the tail
   * kernel (chain-level {@code sc} consumed directly), the drop
   * kernel keeps the take pipeline inside the {@code main2_sat}
   * worker, and the entry dispatch applies that worker per branch.
   * Each entry therefore clones the {@code main2} let chain with
   * literal {@code useWrapper}/{@code count}, rewrites every
   * {@code main2_sat} application to the entry seed/void, keeps the
   * selected dispatch arm verbatim, and unboxes the result. Throws
   * (fail-closed) on any shape drift.
   */
  private static Doc withDropBenchBinds(Doc mainDoc) {
    Bind main2Bind = null;
    Closure main2Cl = null;
    for (Item item : mainDoc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals("main2")
              && b.rhs() instanceof Closure c
              && c.args().size() == 2
              && "reentrant".equals(c.update())) {
            main2Bind = b;
            main2Cl = c;
          }
        }
      }
    }
    if (main2Bind == null) {
      throw new IllegalStateException("drop.bench-no-main2");
    }
    List<Bind> chain = new ArrayList<>();
    List<LetE> groups = new ArrayList<>();
    Expr cur = main2Cl.body();
    while (cur instanceof LetE l && l.binds().size() == 1) {
      chain.add(l.binds().get(0));
      groups.add(l);
      cur = l.body();
    }
    // The fused doc prunes the dead count>0 guard let (lvl7) with the dead
    // sc, so the post-opt chain is [useWrapper, count, main2_sat]; the
    // pre-opt chain keeps the guard let. Both end in MkSolo#[main2_sat].
    if (chain.size() < 3) {
      throw new IllegalStateException("drop.bench-short-chain");
    }
    Bind uwBind = chain.get(0);
    Bind cntBind = chain.get(1);
    if (!uwBind.binder().id().name().equals("useWrapper")) {
      throw new IllegalStateException("drop.bench-l0");
    }
    if (!cntBind.binder().id().name().equals("count")) {
      throw new IllegalStateException("drop.bench-l1");
    }
    if (!(cur instanceof ConE tailCon) || !"MkSolo#".equals(tailCon.con().name())
        || tailCon.args().size() != 1 || !(tailCon.args().get(0) instanceof VarArg tailV)) {
      throw new IllegalStateException("drop.bench-no-tailbox");
    }
    String satKey = tailV.id().key();
    Bind satBind = null;
    for (Bind b : chain) {
      if (b.binder().id().key().equals(satKey)) {
        satBind = b;
        break;
      }
    }
    if (satBind == null || !(satBind.rhs() instanceof Closure satCl)
        || satCl.args().size() != 2) {
      throw new IllegalStateException("drop.bench-no-satfun");
    }
    Ident satFun = satBind.binder().id();
    Ident falseCon = null;
    Ident trueCon = null;
    for (Constructor c : mainDoc.constructors().values()) {
      if ("False".equals(c.id().name())) {
        falseCon = c.id();
      } else if ("True".equals(c.id().name())) {
        trueCon = c.id();
      }
    }
    if (falseCon == null || trueCon == null) {
      throw new IllegalStateException("drop.bench-no-boolcons");
    }
    Ident iCon = null;
    AltType intAlt = null;
    String conCcs = null;
    ArrayDeque<Expr> work = new ArrayDeque<>();
    work.add(main2Cl.body());
    while (!work.isEmpty() && (iCon == null || conCcs == null)) {
      Expr e = work.removeFirst();
      if (e instanceof CaseE c) {
        for (Alt a : c.alts()) {
          if (a.con() != null && "I#".equals(a.con().name()) && iCon == null) {
            iCon = a.con();
            intAlt = c.altType();
          }
          work.add(a.rhs());
        }
        work.add(c.scrut());
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cc) {
            work.add(cc.body());
          } else if (b.rhs() instanceof ConRhs cr) {
            if (conCcs == null) {
              conCcs = cr.ccs();
            }
          }
        }
        work.add(l.body());
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
    if (conCcs == null) {
      throw new IllegalStateException("drop.bench-no-conrhs");
    }
    if (iCon == null) {
      for (Constructor c : mainDoc.constructors().values()) {
        if ("I#".equals(c.id().name())) {
          iCon = c.id();
        }
      }
    }
    if (iCon == null) {
      throw new IllegalStateException("drop.bench-no-icon");
    }
    if (intAlt == null) {
      Constructor ic = mainDoc.constructors().get(iCon.key());
      if (ic == null) {
        throw new IllegalStateException("drop.bench-no-itycon");
      }
      intAlt = new AltType("alg", 0, ic.tycon(), null);
    }
    Ident voidTop = null;
    ArrayDeque<Expr> work2 = new ArrayDeque<>();
    for (Item item : mainDoc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            work2.add(c.body());
          }
        }
      }
    }
    while (!work2.isEmpty() && voidTop == null) {
      Expr e = work2.removeFirst();
      if (e instanceof App a) {
        if ("void#".equals(a.fun().name()) && a.fun().module() != null) {
          voidTop = a.fun();
        }
        for (Arg x : a.args()) {
          if (x instanceof VarArg v && "void#".equals(v.id().name()) && v.id().module() != null) {
            voidTop = v.id();
          }
        }
      } else if (e instanceof CaseE c) {
        for (Alt a : c.alts()) {
          work2.add(a.rhs());
        }
        work2.add(c.scrut());
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cc) {
            work2.add(cc.body());
          }
        }
        work2.add(l.body());
      } else if (e instanceof TickE t) {
        work2.add(t.body());
      }
    }
    if (voidTop == null) {
      throw new IllegalStateException("drop.bench-no-void");
    }
    Set<String> taken = collectKeys(mainDoc);
    List<Bind> benches = new ArrayList<>();
    benches.add(dropBenchBind(mainDoc, taken, chain, groups, uwBind, cntBind, satFun,
        falseCon, iCon, intAlt, conCcs, voidTop, false));
    benches.add(dropBenchBind(mainDoc, taken, chain, groups, uwBind, cntBind, satFun,
        trueCon, iCon, intAlt, conCcs, voidTop, true));
    List<Item> items = new ArrayList<>(mainDoc.bindings());
    items.add(new BindGroup(false, benches));
    return new Doc(mainDoc.unit(), mainDoc.module(), mainDoc.requires(), items,
        mainDoc.constructors(), mainDoc.tycons(), mainDoc.externals(), mainDoc.iface());
  }

  /** True when the subtree applies iterate/drop/take producers. */
  private static Bind dropBenchBind(Doc mainDoc, Set<String> taken, List<Bind> chain,
      List<LetE> groups, Bind uwBind, Bind cntBind, Ident satFun,
      Ident boolCon, Ident iCon, AltType intAlt,
      String conCcs, Ident voidTop, boolean useWrapper) {
    int[] seed = new int[]{500000};
    Ident cArg = freshBenchLocal(taken, "dropBenchC", seed);
    Ident sArg = freshBenchLocal(taken, "dropBenchS", seed);
    Ident seedBox = freshBenchLocal(taken, "dropBenchSeed", seed);
    Ident rInt = freshBenchLocal(taken, "dropBenchR", seed);
    Ident cb1 = freshBenchLocal(taken, "dropBenchCb1", seed);
    Bind uw2 = new Bind(uwBind.binder(),
        new ConRhs(conCcs, boolCon, List.of(), List.of()));
    Bind cnt2 = new Bind(cntBind.binder(),
        new ConRhs(conCcs, iCon, List.of(new VarArg(cArg)), List.of()));
    Bind seedBind = new Bind(new Binder(seedBox, List.of(Rep.LIFTED), false),
        new ConRhs(conCcs, iCon, List.of(new VarArg(sArg)), List.of()));
    // main2's tail boxes the worker in MkSolo#, which is a transparent
    // unboxed tuple: the worker application below unboxes I# directly,
    // mirroring the seed conversion.
    Expr callSat = new App(satFun,
        List.of(new VarArg(seedBox), new VarArg(voidTop)));
    Expr tail = new CaseE(callSat,
        new Binder(cb1, List.of(Rep.LIFTED), false), intAlt,
        List.of(new Alt("data", iCon, null,
            List.of(new Binder(rInt, List.of(Rep.INT), false)), new App(rInt, List.of()))));
    Expr body = tail;
    body = new LetE(false, false, List.of(seedBind), body);
    for (int i = chain.size() - 1; i >= 2; i--) {
      LetE g = groups.get(i);
      body = new LetE(g.noEscape(), g.rec(), List.of(chain.get(i)), body);
    }
    body = new LetE(false, false, List.of(cnt2), body);
    body = new LetE(false, false, List.of(uw2), body);
    // main2's (params, void) args and the top params CAF must be gone.
    assertNoLocal(body, "params");
    assertNoLocal(body, "void");
    String name = useWrapper ? "benchDropWrapper" : "benchDropDirect";
    Ident self = topBench(mainDoc, taken, name);
    Closure cl = new Closure("reentrant", main2Ccs(mainDoc), List.of(),
        List.of(new Binder(cArg, List.of(Rep.INT), false),
            new Binder(sArg, List.of(Rep.INT), false)),
        body, List.of(Rep.INT), false);
    return new Bind(new Binder(self, List.of(Rep.LIFTED), false), cl);
  }

  // ------------------------------------------------- synthetic drop units
  private static void syntheticUnits() throws Exception {
    Doc lit1 = dropDocLit(1L);
    OptCtx c1 = new OptCtx(true, 4);
    Doc lit1Opt = JstgOpt.run(lit1, "default", c1);
    JstgVerify.verify(lit1);
    ok("drop.synth-verify-pre");
    JstgVerify.verify(lit1Opt);
    ok("drop.synth-verify-post");
    check(execInt(lit1, 5, 10) == 65, "drop.synth-k1-value");
    check(execInt(lit1Opt, 5, 10) == 65, "drop.synth-k1-opt-value");
    check(execInt(lit1Opt, 1, 7) == 8, "drop.synth-k1-count1");
    check(execInt(lit1Opt, 3, -2) == 0, "drop.synth-k1-neg-seed");
    Doc lit5 = dropDocLit(5L);
    OptCtx c5 = new OptCtx(true, 4);
    Doc lit5Opt = JstgOpt.run(lit5, "default", c5);
    JstgVerify.verify(lit5Opt);
    ok("drop.synth-k5-verify");
    check(execInt(lit5, 5, 10) == 85, "drop.synth-k5-value");
    check(execInt(lit5Opt, 5, 10) == 85, "drop.synth-k5-opt-value");
    Doc lit0 = dropDocLit(0L);
    OptCtx c0 = new OptCtx(true, 4);
    Doc lit0Opt = JstgOpt.run(lit0, "default", c0);
    JstgVerify.verify(lit0Opt);
    ok("drop.synth-k0-verify");
    check(execInt(lit0, 5, 10) == 60, "drop.synth-k0-keeps-all");
    check(execInt(lit0Opt, 5, 10) == 60, "drop.synth-k0-opt-keeps-all");
    check(execInt(lit0Opt, 0, 0) == 0, "drop.synth-k0-n0");
    Doc litNeg = dropDocNeg();
    OptCtx cNeg = new OptCtx(true, 4);
    Doc litNegOpt = JstgOpt.run(litNeg, "default", cNeg);
    JstgVerify.verify(litNegOpt);
    ok("drop.synth-kneg-verify");
    check(execInt(litNeg, 5, 10) == 60, "drop.synth-kneg-keeps-all");
    check(execInt(litNegOpt, 5, 10) == 60, "drop.synth-kneg-opt-keeps-all");
    Doc rt = dropDocRuntime();
    OptCtx cRt = new OptCtx(true, 4);
    Doc rtOpt = JstgOpt.run(rt, "default", cRt);
    JstgVerify.verify(rtOpt);
    ok("drop.synth-runtime-verify");
    check(execInt(rt, 5, 10) == 80, "drop.synth-runtime-k-value");
    check(execInt(rtOpt, 5, 10) == 80, "drop.synth-runtime-k-opt-value");
    check(execInt(rtOpt, 0, 10) == 0, "drop.synth-runtime-k-n0");
    check(execInt(rt, 5, 10) == execInt(rtOpt, 5, 10), "drop.synth-runtime-exec-agree");
    Doc fin = dropDocFinite(10L);
    OptCtx cFin = new OptCtx(true, 4);
    Doc finOpt = JstgOpt.run(fin, "default", cFin);
    JstgVerify.verify(finOpt);
    ok("drop.synth-finite-verify");
    check(execInt(fin, 5, 10) == 0, "drop.synth-shortstop-empty");
    check(execInt(finOpt, 5, 10) == 0, "drop.synth-shortstop-opt-empty");
    Doc fin2 = dropDocFinite(2L);
    OptCtx cFin2 = new OptCtx(true, 4);
    Doc fin2Opt = JstgOpt.run(fin2, "default", cFin2);
    JstgVerify.verify(fin2Opt);
    ok("drop.synth-finite-partial-verify");
    check(execInt(fin2, 5, 10) == 3, "drop.synth-shortstop-partial");
    check(execInt(fin2Opt, 5, 10) == 3, "drop.synth-shortstop-opt-partial");
    Doc loop = dropDocLoop();
    OptCtx cLoop = new OptCtx(true, 4);
    Doc loopOpt = JstgOpt.run(loop, "default", cLoop);
    JstgVerify.verify(loopOpt);
    ok("drop.synth-loop-verify");
    check(execInt(loop, 1, 0) == 42, "drop.synth-lazyskip-value");
    check(execInt(loopOpt, 1, 0) == 42, "drop.synth-lazyskip-opt-value");
    Doc tz = dropDocTakeZero();
    OptCtx cTz = new OptCtx(true, 4);
    Doc tzOpt = JstgOpt.run(tz, "default", cTz);
    JstgVerify.verify(tzOpt);
    ok("drop.synth-takezero-verify");
    check(execInt(tz, 5, 99) == 0, "drop.synth-takezero-value");
    check(execInt(tzOpt, 5, 99) == 0, "drop.synth-takezero-opt-value");
    Doc noTake = dropDocNoTake();
    OptCtx cNt = new OptCtx(true, 4);
    JstgOpt.run(noTake, "default", cNt);
    check(cNt.statsFor("stream-fold").rewrittenSites() == 0, "drop.refuse-infinite-drop-no-take");
  }

  private static final List<Rep> INT1 = List.of(Rep.INT);
  private static final List<Rep> LIFTED1 = List.of(Rep.LIFTED);

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Binder topB(String unit, String module, String name, List<Rep> reps) {
    return new Binder(gid(unit, module, name), reps, true);
  }

  private static Ident conId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal", "GHC.Internal.Types", "d", name, null, -1);
  }

  private static Ident tyId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "tycon", "ghc-internal", "GHC.Internal.Types", "t", name, null, -1);
  }

  private static Map<String, Constructor> synthCtors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    Ident nilI = conId("[]");
    Ident consI = conId(":");
    Ident iI = conId("I#");
    m.put(nilI.key(), new Constructor(nilI, tyId("List"), 0, 0, List.of(), null));
    m.put(consI.key(), new Constructor(consI, tyId("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put(iI.key(), new Constructor(iI, tyId("Int"), 0, 1, List.of(Rep.INT), null));
    return m;
  }

  private static Map<String, TyConEntry> synthTycons() {
    Ident nilI = conId("[]");
    Ident consI = conId(":");
    Ident iI = conId("I#");
    Map<String, TyConEntry> m = new LinkedHashMap<>();
    m.put(tyId("List").key(), new TyConEntry(tyId("List"), List.of(nilI, consI), List.of(0, 1)));
    m.put(tyId("Int").key(), new TyConEntry(tyId("Int"), List.of(iI), List.of(0)));
    return m;
  }

  private static Interface synthIface() {
    return new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of());
  }

  private static Doc docOfSynth(List<Bind> tops) {
    return new Doc("dropcheck", "DropSynth", List.of(), List.of(new BindGroup(false, tops)),
        synthCtors(), synthTycons(), Map.of(), synthIface());
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intL(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algList() {
    return new AltType("alg", 0, tyId("List"), null);
  }

  private static AltType algInt() {
    return new AltType("alg", 0, tyId("Int"), null);
  }

  /** step s = s +# 1 (top-level, known stepper for iterate). */
  private static Bind stepBind() {
    Ident s0 = lid("s0", 31);
    Ident s1 = lid("s1", 32);
    Expr body = new CaseE(new OpE(primop("+#"), List.of(new VarArg(s0), new LitArg(intL("1"))), INT1, null),
        new Binder(s1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(s1, List.of()))));
    return new Bind(topB("dropcheck", "DropSynth", "step", INT1),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(s0, INT1, false)), body, INT1, false));
  }

  /** Consumer go(acc, xs): [] -> acc; (:) h t -> case h of I# v -> go(acc+#v, t). */
  private static Bind goBind() {
    Ident go = lid("go", 0);
    Ident acc = lid("acc", 1);
    Ident xs = lid("xs", 2);
    Ident h = lid("h", 3);
    Ident t = lid("t", 4);
    Ident v = lid("v", 5);
    Ident acc1 = lid("acc1", 6);
    Ident xsw = lid("xsw", 7);
    Expr recCall = new App(go, List.of(new VarArg(acc1), new VarArg(t)));
    Expr upd = new CaseE(new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(v)), INT1, null),
        new Binder(acc1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), recCall)));
    Expr consArm = new CaseE(new App(h, List.of()), new Binder(xsw, LIFTED1, false), algInt(),
        List.of(new Alt("data", conId("I#"), null, List.of(new Binder(v, INT1, false)), upd)));
    Expr body = new CaseE(new App(xs, List.of()), new Binder(xsw, LIFTED1, false), algList(),
        List.of(new Alt("data", conId("[]"), null, List.of(), new App(acc, List.of())),
            new Alt("data", conId(":"), null,
                List.of(new Binder(h, LIFTED1, false), new Binder(t, LIFTED1, false)), consArm)));
    return new Bind(new Binder(go, INT1, false),
        new Closure("reentrant", "none", List.of(go),
            List.of(new Binder(acc, INT1, false), new Binder(xs, LIFTED1, false)), body, INT1, false));
  }

  /** Producer iter(s) = (:) (I# s) (iter (step s)). Nested rec closure. */
  private static Bind iterBind() {
    Ident iter = lid("iter", 20);
    Ident s = lid("s", 21);
    Ident s1 = lid("s1", 22);
    Ident e = lid("e", 23);
    Ident t = lid("t", 24);
    Ident c = lid("c", 25);
    Ident step = gid("dropcheck", "DropSynth", "step");
    Expr inner = new LetE(false, false,
        List.of(new Bind(new Binder(e, LIFTED1, false),
            new ConRhs("none", conId("I#"), List.of(new VarArg(s)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(new Binder(t, LIFTED1, false),
                new Closure("updatable", "none", List.of(iter, s1), List.of(),
                    new App(iter, List.of(new VarArg(s1))), LIFTED1, false))),
            new LetE(false, false,
                List.of(new Bind(new Binder(c, LIFTED1, false),
                    new ConRhs("none", conId(":"), List.of(new VarArg(e), new VarArg(t)), List.of()))),
                new App(c, List.of()))));
    Expr body = new CaseE(new App(step, List.of(new VarArg(s))), new Binder(s1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), inner)));
    return new Bind(new Binder(iter, LIFTED1, false),
        new Closure("reentrant", "none", List.of(iter), List.of(new Binder(s, INT1, false)), body, LIFTED1, false));
  }

  /** Producer take(m, xs): m<=#0 -> []; [] -> []; (:) y ys -> (:) y (take (m-#1) ys). */
  private static Bind takeBind() {
    Ident take = lid("take", 10);
    Ident m = lid("m", 11);
    Ident xs = lid("xs2", 12);
    Ident wt = lid("wt", 13);
    Ident y = lid("y", 14);
    Ident ys = lid("ys", 15);
    Ident m1 = lid("m1", 16);
    Ident r = lid("r", 17);
    Ident c = lid("c", 18);
    Ident xsw = lid("xsw2", 19);
    Expr tail = new LetE(false, false,
        List.of(new Bind(new Binder(r, LIFTED1, false),
            new Closure("updatable", "none", List.of(take, m1, ys), List.of(),
                new App(take, List.of(new VarArg(m1), new VarArg(ys))), LIFTED1, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(c, LIFTED1, false),
                new ConRhs("none", conId(":"), List.of(new VarArg(y), new VarArg(r)), List.of()))),
            new App(c, List.of())));
    Expr stepM = new CaseE(new OpE(primop("-#"), List.of(new VarArg(m), new LitArg(intL("1"))), INT1, null),
        new Binder(m1, INT1, false), primAlt(), List.of(new Alt("default", null, null, List.of(), tail)));
    Expr spine = new CaseE(new App(xs, List.of()), new Binder(xsw, LIFTED1, false), algList(),
        List.of(new Alt("data", conId("[]"), null, List.of(), new ConE(conId("[]"), List.of(), List.of())),
            new Alt("data", conId(":"), null,
                List.of(new Binder(y, LIFTED1, false), new Binder(ys, LIFTED1, false)), stepM)));
    Expr body = new CaseE(new OpE(primop("<=#"), List.of(new VarArg(m), new LitArg(intL("0"))), INT1, null),
        new Binder(wt, INT1, false), primAlt(),
        List.of(new Alt("lit", null, intL("1"), List.of(), new ConE(conId("[]"), List.of(), List.of())),
            new Alt("default", null, null, List.of(), spine)));
    return new Bind(new Binder(take, LIFTED1, false),
        new Closure("reentrant", "none", List.of(take),
            List.of(new Binder(m, INT1, false), new Binder(xs, LIFTED1, false)), body, LIFTED1, false));
  }

  /** Producer drop(m, xs): m<=#0 -> xs; [] -> []; (:) y ys -> drop (m-#1) ys. */
  private static Bind dropBind() {
    Ident drop = lid("drop", 90);
    Ident m = lid("mD", 91);
    Ident xs = lid("xsD", 92);
    Ident wt = lid("wtD", 93);
    Ident y = lid("yD", 94);
    Ident ys = lid("ysD", 95);
    Ident m1 = lid("m1D", 96);
    Ident r = lid("rD", 97);
    Ident xsw = lid("xswD", 98);
    Expr tail = new App(r, List.of());
    Expr stepM = new CaseE(new OpE(primop("-#"), List.of(new VarArg(m), new LitArg(intL("1"))), INT1, null),
        new Binder(m1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false,
                List.of(new Bind(new Binder(r, LIFTED1, false),
                    new Closure("updatable", "none", List.of(drop, m1, ys), List.of(),
                        new App(drop, List.of(new VarArg(m1), new VarArg(ys))), LIFTED1, false))),
                tail))));
    Expr spine = new CaseE(new App(xs, List.of()), new Binder(xsw, LIFTED1, false), algList(),
        List.of(new Alt("data", conId("[]"), null, List.of(), new ConE(conId("[]"), List.of(), List.of())),
            new Alt("data", conId(":"), null,
                List.of(new Binder(y, LIFTED1, false), new Binder(ys, LIFTED1, false)), stepM)));
    Expr body = new CaseE(new OpE(primop("<=#"), List.of(new VarArg(m), new LitArg(intL("0"))), INT1, null),
        new Binder(wt, INT1, false), primAlt(),
        List.of(new Alt("lit", null, intL("1"), List.of(), new App(xs, List.of())),
            new Alt("default", null, null, List.of(), spine)));
    return new Bind(new Binder(drop, LIFTED1, false),
        new Closure("reentrant", "none", List.of(drop),
            List.of(new Binder(m, INT1, false), new Binder(xs, LIFTED1, false)), body, LIFTED1, false));
  }

  // ------------------------------------------------- drop pipeline documents
  /** Entry main(n, seed) = go 0 (take n (drop k (iter seed))), literal k >= 0. */
  private static Bind dropLitMainBind(long k) {
    Ident n = lid("n", 40);
    Ident seed = lid("seed", 41);
    Ident it = lid("it", 42);
    Ident dp = lid("dp", 43);
    Ident ls = lid("ls", 44);
    Ident iter = lid("iter", 20);
    Ident take = lid("take", 10);
    Ident drop = lid("drop", 90);
    Ident go = lid("go", 0);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(it, LIFTED1, false),
            new Closure("updatable", "none", List.of(iter, seed), List.of(),
                new App(iter, List.of(new VarArg(seed))), LIFTED1, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(dp, LIFTED1, false),
                new Closure("updatable", "none", List.of(drop, it), List.of(),
                    new App(drop, List.of(new LitArg(intL(Long.toString(k))), new VarArg(it))),
                    LIFTED1, false))),
            new LetE(false, false,
                List.of(new Bind(new Binder(ls, LIFTED1, false),
                    new Closure("updatable", "none", List.of(take, n, dp), List.of(),
                        new App(take, List.of(new VarArg(n), new VarArg(dp))), LIFTED1, false))),
                new App(go, List.of(new LitArg(intL("0")), new VarArg(ls))))));
    return new Bind(topB("dropcheck", "DropSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(seed, INT1, false)), body, INT1, false));
  }

  private static Doc dropDocLit(long k) {
    return docOfSynth(List.of(stepBind(),
        wrapMain(dropLitMainBind(k), List.of(iterBind(), takeBind(), dropBind(), goBind()))));
  }

  /** Entry main(n, seed) = go 0 (take n (drop -3 (iter seed))), via 0 -# 3. */
  private static Bind dropNegMainBind() {
    Ident n = lid("n", 40);
    Ident seed = lid("seed", 41);
    Ident it = lid("it", 42);
    Ident dp = lid("dp", 43);
    Ident ls = lid("ls", 44);
    Ident kk = lid("kk", 45);
    Ident iter = lid("iter", 20);
    Ident take = lid("take", 10);
    Ident drop = lid("drop", 90);
    Ident go = lid("go", 0);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(it, LIFTED1, false),
            new Closure("updatable", "none", List.of(iter, seed), List.of(),
                new App(iter, List.of(new VarArg(seed))), LIFTED1, false))),
        new CaseE(new OpE(primop("-#"), List.of(new LitArg(intL("0")), new LitArg(intL("3"))), INT1, null),
            new Binder(kk, INT1, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new LetE(false, false,
                    List.of(new Bind(new Binder(dp, LIFTED1, false),
                        new Closure("updatable", "none", List.of(drop, kk, it), List.of(),
                            new App(drop, List.of(new VarArg(kk), new VarArg(it))), LIFTED1, false))),
                    new LetE(false, false,
                        List.of(new Bind(new Binder(ls, LIFTED1, false),
                            new Closure("updatable", "none", List.of(take, n, dp), List.of(),
                                new App(take, List.of(new VarArg(n), new VarArg(dp))), LIFTED1, false))),
                        new App(go, List.of(new LitArg(intL("0")), new VarArg(ls)))))))));
    return new Bind(topB("dropcheck", "DropSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(seed, INT1, false)), body, INT1, false));
  }

  private static Doc dropDocNeg() {
    return docOfSynth(List.of(stepBind(),
        wrapMain(dropNegMainBind(), List.of(iterBind(), takeBind(), dropBind(), goBind()))));
  }

  /** Entry main(n, seed) = go 0 (take n (drop (n-#1) (iter seed))). */
  private static Doc dropDocRuntime() {
    Ident n = lid("n", 40);
    Ident seed = lid("seed", 41);
    Ident it = lid("it", 42);
    Ident dp = lid("dp", 43);
    Ident ls = lid("ls", 44);
    Ident kk = lid("kk", 45);
    Ident iter = lid("iter", 20);
    Ident take = lid("take", 10);
    Ident drop = lid("drop", 90);
    Ident go = lid("go", 0);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(it, LIFTED1, false),
            new Closure("updatable", "none", List.of(iter, seed), List.of(),
                new App(iter, List.of(new VarArg(seed))), LIFTED1, false))),
        new CaseE(new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intL("1"))), INT1, null),
            new Binder(kk, INT1, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new LetE(false, false,
                    List.of(new Bind(new Binder(dp, LIFTED1, false),
                        new Closure("updatable", "none", List.of(drop, kk, it), List.of(),
                            new App(drop, List.of(new VarArg(kk), new VarArg(it))), LIFTED1, false))),
                    new LetE(false, false,
                        List.of(new Bind(new Binder(ls, LIFTED1, false),
                            new Closure("updatable", "none", List.of(take, n, dp), List.of(),
                                new App(take, List.of(new VarArg(n), new VarArg(dp))), LIFTED1, false))),
                        new App(go, List.of(new LitArg(intL("0")), new VarArg(ls)))))))));
    Bind main = new Bind(topB("dropcheck", "DropSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(seed, INT1, false)), body, INT1, false));
    return docOfSynth(List.of(stepBind(),
        wrapMain(main, List.of(iterBind(), takeBind(), dropBind(), goBind()))));
  }

  /** Finite spine fin = 1 : 2 : 3 : [] built from nested strict lets. */
  private static Bind finBind() {
    Ident fin = lid("fin", 120);
    Ident v1 = lid("v1", 121);
    Ident e1 = lid("e1", 122);
    Ident v2 = lid("v2", 123);
    Ident e2 = lid("e2", 124);
    Ident v3 = lid("v3", 125);
    Ident e3 = lid("e3", 126);
    Ident nil = lid("nilF", 127);
    Ident c3 = lid("c3F", 128);
    Ident c2 = lid("c2F", 129);
    Ident c1 = lid("c1F", 130);
    Expr body = new CaseE(new OpE(primop("+#"),
            List.of(new LitArg(intL("0")), new LitArg(intL("1"))), INT1, null),
        new Binder(v1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false,
                List.of(new Bind(new Binder(e1, LIFTED1, false),
                    new ConRhs("none", conId("I#"), List.of(new VarArg(v1)), List.of()))),
                new CaseE(new OpE(primop("+#"),
                        List.of(new LitArg(intL("1")), new LitArg(intL("1"))), INT1, null),
                    new Binder(v2, INT1, false), primAlt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new LetE(false, false,
                            List.of(new Bind(new Binder(e2, LIFTED1, false),
                                new ConRhs("none", conId("I#"), List.of(new VarArg(v2)), List.of()))),
                            new CaseE(new OpE(primop("+#"),
                                    List.of(new LitArg(intL("2")), new LitArg(intL("1"))), INT1, null),
                                new Binder(v3, INT1, false), primAlt(),
                                List.of(new Alt("default", null, null, List.of(),
                                    new LetE(false, false,
                                        List.of(new Bind(new Binder(e3, LIFTED1, false),
                                            new ConRhs("none", conId("I#"), List.of(new VarArg(v3)),
                                                List.of()))),
                                        new LetE(false, false,
                                            List.of(new Bind(new Binder(nil, LIFTED1, false),
                                                new ConRhs("none", conId("[]"), List.of(), List.of()))),
                                            new LetE(false, false,
                                                List.of(new Bind(new Binder(c3, LIFTED1, false),
                                                    new ConRhs("none", conId(":"),
                                                        List.of(new VarArg(e3), new VarArg(nil)),
                                                        List.of()))),
                                                new LetE(false, false,
                                                    List.of(new Bind(new Binder(c2, LIFTED1, false),
                                                        new ConRhs("none", conId(":"),
                                                            List.of(new VarArg(e2), new VarArg(c3)),
                                                            List.of()))),
                                                    new LetE(false, false,
                                                        List.of(new Bind(new Binder(c1, LIFTED1, false),
                                                            new ConRhs("none", conId(":"),
                                                                List.of(new VarArg(e1), new VarArg(c2)),
                                                                List.of()))),
                                                        new App(c1, List.of())))))))))))))))));
    return new Bind(new Binder(fin, LIFTED1, false),
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED1, false));
  }

  /** Entry main(n, seed) = go 0 (take n (drop k fin)); seed is unused. */
  private static Doc dropDocFinite(long k) {
    Ident n = lid("n", 40);
    Ident seed = lid("seed", 41);
    Ident dp = lid("dp", 43);
    Ident ls = lid("ls", 44);
    Ident take = lid("take", 10);
    Ident drop = lid("drop", 90);
    Ident go = lid("go", 0);
    Ident fin = lid("fin", 120);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(dp, LIFTED1, false),
            new Closure("updatable", "none", List.of(drop, fin), List.of(),
                new App(drop, List.of(new LitArg(intL(Long.toString(k))), new VarArg(fin))),
                LIFTED1, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(ls, LIFTED1, false),
                new Closure("updatable", "none", List.of(take, n, dp), List.of(),
                    new App(take, List.of(new VarArg(n), new VarArg(dp))), LIFTED1, false))),
            new App(go, List.of(new LitArg(intL("0")), new VarArg(ls)))));
    Bind main = new Bind(topB("dropcheck", "DropSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(seed, INT1, false)), body, INT1, false));
    return docOfSynth(List.of(wrapMain(main, List.of(finBind(), takeBind(), dropBind(), goBind()))));
  }

  /** Spine s0 = loop : 42 : [] where loop is a self-loop thunk (never forced). */
  private static Bind loopSpineBind() {
    Ident s0 = lid("s0", 140);
    Ident v42 = lid("v42", 141);
    Ident e42 = lid("e42", 142);
    Ident nil = lid("nilL", 143);
    Ident c2 = lid("c2L", 144);
    Ident loop = lid("loop", 145);
    Ident c1 = lid("c1L", 146);
    Expr body = new CaseE(new OpE(primop("+#"),
            List.of(new LitArg(intL("41")), new LitArg(intL("1"))), INT1, null),
        new Binder(v42, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false,
                List.of(new Bind(new Binder(e42, LIFTED1, false),
                    new ConRhs("none", conId("I#"), List.of(new VarArg(v42)), List.of()))),
                new LetE(false, false,
                    List.of(new Bind(new Binder(nil, LIFTED1, false),
                        new ConRhs("none", conId("[]"), List.of(), List.of()))),
                    new LetE(false, false,
                        List.of(new Bind(new Binder(c2, LIFTED1, false),
                            new ConRhs("none", conId(":"),
                                List.of(new VarArg(e42), new VarArg(nil)), List.of()))),
                        new LetE(true, true,
                            List.of(new Bind(new Binder(loop, LIFTED1, false),
                                new Closure("updatable", "none", List.of(loop), List.of(),
                                    new App(loop, List.of()), LIFTED1, false))),
                            new LetE(false, false,
                                List.of(new Bind(new Binder(c1, LIFTED1, false),
                                    new ConRhs("none", conId(":"),
                                        List.of(new VarArg(loop), new VarArg(c2)), List.of()))),
                                new App(c1, List.of())))))))));
    return new Bind(new Binder(s0, LIFTED1, false),
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED1, false));
  }

  /** Entry main(n, seed) = go 0 (take n (drop 1 s0)); the loop head is skipped. */
  private static Doc dropDocLoop() {
    Ident n = lid("n", 40);
    Ident seed = lid("seed", 41);
    Ident dp = lid("dp", 43);
    Ident ls = lid("ls", 44);
    Ident take = lid("take", 10);
    Ident drop = lid("drop", 90);
    Ident go = lid("go", 0);
    Ident s0 = lid("s0", 140);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(dp, LIFTED1, false),
            new Closure("updatable", "none", List.of(drop, s0), List.of(),
                new App(drop, List.of(new LitArg(intL("1")), new VarArg(s0))), LIFTED1, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(ls, LIFTED1, false),
                new Closure("updatable", "none", List.of(take, n, dp), List.of(),
                    new App(take, List.of(new VarArg(n), new VarArg(dp))), LIFTED1, false))),
            new App(go, List.of(new LitArg(intL("0")), new VarArg(ls)))));
    Bind main = new Bind(topB("dropcheck", "DropSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(seed, INT1, false)), body, INT1, false));
    return docOfSynth(List.of(wrapMain(main, List.of(loopSpineBind(), takeBind(), dropBind(), goBind()))));
  }

  /** Entry main(n, seed) = go 0 (drop n (iter seed)); infinite without take. */
  private static Doc dropDocNoTake() {
    Ident n = lid("n", 40);
    Ident seed = lid("seed", 41);
    Ident it = lid("it", 42);
    Ident dp = lid("dp", 43);
    Ident iter = lid("iter", 20);
    Ident drop = lid("drop", 90);
    Ident go = lid("go", 0);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(it, LIFTED1, false),
            new Closure("updatable", "none", List.of(iter, seed), List.of(),
                new App(iter, List.of(new VarArg(seed))), LIFTED1, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(dp, LIFTED1, false),
                new Closure("updatable", "none", List.of(drop, n, it), List.of(),
                    new App(drop, List.of(new VarArg(n), new VarArg(it))), LIFTED1, false))),
            new App(go, List.of(new LitArg(intL("0")), new VarArg(dp)))));
    Bind main = new Bind(topB("dropcheck", "DropSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(seed, INT1, false)), body, INT1, false));
    return docOfSynth(List.of(stepBind(),
        wrapMain(main, List.of(iterBind(), dropBind(), goBind()))));
  }

  /** Entry main(n, seed) = go 0 (take 0 (drop 5 (iter seed))). */
  private static Doc dropDocTakeZero() {
    Ident n = lid("n", 40);
    Ident seed = lid("seed", 41);
    Ident it = lid("it", 42);
    Ident dp = lid("dp", 43);
    Ident ls = lid("ls", 44);
    Ident iter = lid("iter", 20);
    Ident take = lid("take", 10);
    Ident drop = lid("drop", 90);
    Ident go = lid("go", 0);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(it, LIFTED1, false),
            new Closure("updatable", "none", List.of(iter, seed), List.of(),
                new App(iter, List.of(new VarArg(seed))), LIFTED1, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(dp, LIFTED1, false),
                new Closure("updatable", "none", List.of(drop, it), List.of(),
                    new App(drop, List.of(new LitArg(intL("5")), new VarArg(it))), LIFTED1, false))),
            new LetE(false, false,
                List.of(new Bind(new Binder(ls, LIFTED1, false),
                    new Closure("updatable", "none", List.of(take, n, dp), List.of(),
                        new App(take, List.of(new LitArg(intL("0")), new VarArg(dp))), LIFTED1, false))),
                new App(go, List.of(new LitArg(intL("0")), new VarArg(ls))))));
    Bind main = new Bind(topB("dropcheck", "DropSynth", "main", INT1),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(n, INT1, false), new Binder(seed, INT1, false)), body, INT1, false));
    return docOfSynth(List.of(stepBind(),
        wrapMain(main, List.of(iterBind(), takeBind(), dropBind(), goBind()))));
  }

  /** Wrap main body with nested rec lets for the given local binds (outermost first). */
  private static Bind wrapMain(Bind main, List<Bind> nest) {
    Closure c = (Closure) main.rhs();
    Expr body = c.body();
    for (int i = nest.size() - 1; i >= 0; i--) {
      body = new LetE(false, true, List.of(nest.get(i)), body);
    }
    return new Bind(main.binder(),
        new Closure(c.update(), c.ccs(), c.free(), c.args(), body, c.typeReps(), c.deadEnd()));
  }

  /** Compile JSTG documents to a program JAR in-process via {@link Main}. */
  private static void compileWithMain(Path outJar, List<Path> bootDirs, List<Path> docs) throws Exception {
    List<String> argv = new ArrayList<>();
    argv.add("--opt-jstg=none");
    argv.add("--jar");
    argv.add(outJar.toString());
    for (Path dir : bootDirs) {
      argv.add("--boot-docs");
      argv.add(dir.toString());
    }
    for (Path d : docs) {
      argv.add(d.toString());
    }
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "drop.main-compile-" + outJar.getFileName());
  }

  /** Link {@code main(n, seed)} from a synthetic doc and run it on the real RTS. */
  private static long execInt(Doc doc, long n, long s) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> vs = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException("refused");
          }
          vs.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, vs);
    byte[] bytes = cg.compile();
    Loader.check(cg.className, cg.className, bytes);
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(cg.className + ".class", bytes);
    files.put(cg.className + ".link.json", cg.manifest(new ArrayList<>(vs.values())).getBytes(StandardCharsets.UTF_8));
    var info = new Linker(files).link(doc.module(), "main", 2, List.of("int", "int"), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve");
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.w[1] = s;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("done");
    }
    return f.w[0];
  }

  /** Collect every ident key in the doc (for collision-free fresh idents). */
  private static Set<String> collectKeys(Doc doc) {
    Set<String> keys = new LinkedHashSet<>();
    ArrayDeque<Expr> work = new ArrayDeque<>();
    ArrayDeque<Ident> ids = new ArrayDeque<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          ids.add(b.binder().id());
          if (b.rhs() instanceof Closure c) {
            for (Binder a : c.args()) {
              ids.add(a.id());
            }
            for (Ident f2 : c.free()) {
              ids.add(f2);
            }
            work.add(c.body());
          }
        }
      }
    }
    for (Ident id : ids) {
      keys.add(id.key());
    }
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof CaseE c) {
        if (c.scrut() instanceof App s) {
          ids.add(s.fun());
        }
        for (Alt a : c.alts()) {
          for (Binder x : a.binders()) {
            ids.add(x.id());
          }
          if (a.con() != null) {
            ids.add(a.con());
          }
          work.add(a.rhs());
        }
        work.add(c.scrut());
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          ids.add(b.binder().id());
          if (b.rhs() instanceof Closure cc) {
            for (Binder a : cc.args()) {
              ids.add(a.id());
            }
            for (Ident f2 : cc.free()) {
              ids.add(f2);
            }
            work.add(cc.body());
          }
        }
        work.add(l.body());
      } else if (e instanceof App a) {
        ids.add(a.fun());
        for (Arg x : a.args()) {
          if (x instanceof VarArg v) {
            ids.add(v.id());
          }
        }
      } else if (e instanceof ConE ce) {
        ids.add(ce.con());
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
    for (Ident id : ids) {
      keys.add(id.key());
    }
    return keys;
  }

  /** Fresh local ident whose key occurs nowhere in the doc. */
  private static Ident freshBenchLocal(Set<String> taken, String name, int[] seed) {
    while (true) {
      seed[0]++;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", seed[0]);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, seed[0]);
      if (taken.add(id.key())) {
        return id;
      }
    }
  }

  private static Ident topBench(Doc mainDoc, Set<String> taken, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mainDoc.module());
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", mainDoc.unit());
    Ident id = new Ident(Json.render(m), "binding", mainDoc.unit(), mainDoc.module(), "v", name, null, -1);
    if (!taken.add(id.key())) {
      throw new IllegalStateException("drop.bench-name-taken");
    }
    return id;
  }

  private static String main2Ccs(Doc mainDoc) {
    for (Item item : mainDoc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals("main2") && b.rhs() instanceof Closure c) {
            return c.ccs();
          }
        }
      }
    }
    return "current";
  }

  private static void assertNoLocal(Expr root, String name) {
    ArrayDeque<Expr> work = new ArrayDeque<>();
    work.add(root);
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof App a) {
        if (a.fun().module() == null && a.fun().name().equals(name)) {
          throw new IllegalStateException("drop.bench-leak-" + name);
        }
        for (Arg x : a.args()) {
          if (x instanceof VarArg v && v.id().module() == null && v.id().name().equals(name)) {
            throw new IllegalStateException("drop.bench-leak-" + name);
          }
        }
      } else if (e instanceof CaseE c) {
        work.add(c.scrut());
        for (Alt a : c.alts()) {
          work.add(a.rhs());
        }
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cc) {
            work.add(cc.body());
          }
        }
        work.add(l.body());
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
  }

  /** Shared drop skip loops in an opted doc. */
  private static int countSkipLoops(Doc doc) {
    int n = 0;
    ArrayDeque<Expr> work = new ArrayDeque<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String nm = String.valueOf(b.binder().id().name());
          if (nm.startsWith("skp_go_")) {
            n++;
          }
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
      }
    }
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          String nm = String.valueOf(b.binder().id().name());
          if (nm.startsWith("skp_go_")) {
            n++;
          }
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
        work.add(l.body());
      } else if (e instanceof CaseE c) {
        work.add(c.scrut());
        for (Alt a : c.alts()) {
          work.add(a.rhs());
        }
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
    return n;
  }

  /** Structural proof of the fused direct + wrapper loops in an opted doc. */
  private static boolean fusedLoopStructure(Doc doc) {
    List<Closure> fused = new ArrayList<>();
    List<String> names = new ArrayList<>();
    ArrayDeque<Expr> work = new ArrayDeque<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String n = b.binder().id().name();
          if (n.startsWith("sfd_go_") || n.startsWith("sfw_go_")) {
            if (b.rhs() instanceof Closure c) {
              fused.add(c);
              names.add(n);
            }
          }
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
      }
    }
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          String n = b.binder().id().name();
          if (n.startsWith("sfd_go_") || n.startsWith("sfw_go_")) {
            if (b.rhs() instanceof Closure c) {
              fused.add(c);
              names.add(n);
            }
          }
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
        work.add(l.body());
      } else if (e instanceof CaseE c) {
        work.add(c.scrut());
        for (Alt a : c.alts()) {
          work.add(a.rhs());
        }
      }
    }
    if (fused.size() < 2) {
      return false;
    }
    boolean sawDirect = names.stream().anyMatch(s -> s.startsWith("sfd_go_"));
    boolean sawWrapper = names.stream().anyMatch(s -> s.startsWith("sfw_go_"));
    if (!sawDirect || !sawWrapper) {
      return false;
    }
    for (int i = 0; i < fused.size(); i++) {
      Closure c = fused.get(i);
      if (c.args().size() != 3) {
        return false;
      }
      boolean self = false;
      ArrayDeque<Expr> w2 = new ArrayDeque<>();
      w2.add(c.body());
      while (!w2.isEmpty()) {
        Expr x = w2.removeFirst();
        if (x instanceof App a && a.fun().name().equals(names.get(i))) {
          self = true;
          break;
        }
        if (x instanceof LetE l) {
          for (Bind b : l.binds()) {
            if (b.rhs() instanceof Closure cc) {
              w2.add(cc.body());
            }
          }
          w2.add(l.body());
        } else if (x instanceof CaseE ce) {
          w2.add(ce.scrut());
          for (Alt a : ce.alts()) {
            w2.add(a.rhs());
          }
        } else if (x instanceof TickE t) {
          w2.add(t.body());
        }
      }
      if (!self) {
        return false;
      }
    }
    return true;
  }

  /** The owning lane's fix is present when the matcher names exist. */
  private static boolean passHasDropMatcher() {
    try {
      Path pass = Paths.get(
          "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java");
      String text = Files.readString(pass);
      return text.contains("matchTakeDropIterate") && text.contains("buildDropSkipLoop")
          && text.contains("isDropFun") && text.contains("Note [Drop over iterate]");
    } catch (Exception e) {
      return false;
    }
  }

  /** Top-level and nested stream-fold fused loops in an opted doc. */
  private static int countFusedLoops(Doc doc) {
    int n = 0;
    ArrayDeque<Expr> work = new ArrayDeque<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String nm = String.valueOf(b.binder().id().name());
          if (nm.startsWith("sfd_go_") || nm.startsWith("sfw_go_")) {
            n++;
          }
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
      }
    }
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          String nm = String.valueOf(b.binder().id().name());
          if (nm.startsWith("sfd_go_") || nm.startsWith("sfw_go_")) {
            n++;
          }
          if (b.rhs() instanceof Closure c) {
            work.add(c.body());
          }
        }
        work.add(l.body());
      } else if (e instanceof CaseE c) {
        work.add(c.scrut());
        for (Alt a : c.alts()) {
          work.add(a.rhs());
        }
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
    return n;
  }

}
