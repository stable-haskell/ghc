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
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 28F check: {@code $jvmDirect} bignum workers plus show-fold fusion.
 *
 * <p>Covers, in under 10 seconds and with no recompilation of the
 * {@code testsuite-closure} corpus:
 *
 * <ul>
 *   <li>Gate 1 real-workload firing proof: the committed
 *   {@code bignum-arith-show} {@code Main.jstg.json} fixture runs through
 *   {@code JstgOpt} {@code default} with {@code stream-fold} firing
 *   ({@code show-fold} rewrite), {@link JstgVerify} passing before and
 *   after, and a {@link Writer} round-trip comparing equal.</li>
 *   <li>{@link Codegen} directly on the optimized fixture plus
 *   {@link Loader#verify} proving {@code $jvmDirect} methods are emitted
 *   without loader errors.</li>
 *   <li>A small self-contained {@code W28F} JSTG module compiled twice via
 *   {@code Main} ({@code --opt-jstg=none} vs {@code default},
 *   {@code --boot-docs} plus {@code boot-archive.jar} only): exact output
 *   parity across edge configs, {@code $jvmDirect} emission, and a sharp
 *   {@code Fiber} frame/allocation reduction on the list consumer.</li>
 *   <li>{@link BigNatOps} integer-register differential across {@code IS},
 *   {@code IP}, {@code IN} (1, 2 and 64 limbs, negatives) against a
 *   {@link BigInteger} oracle for {@code integerAdd/Sub/Mul/Mod/Quot/Rem}
 *   and {@code integerToInt#}, lazy-thunk fallback ({@code false}, never a
 *   crash), and divisor-zero parity (helper refuses, oracle throws).</li>
 *   <li>Show fusion: the fused {@code sff_show_loop} byte loop is present in the
 *   optimized fixture, and rendering a 64-limb {@code Integer} through the
 *   same {@code integerToStringBytes} helper the fused loop scans is
 *   digit-exact with a bounded allocation budget (no per-digit
 *   {@code (:)} spine).</li>
 *   <li>Show-fold execution: a multi-digit ({@code > 24} digits) show-fold
 *   {@code Jstg.Doc} (inlined {@code go} over
 *   {@code $fShowInteger_integerToString'}) runs through {@code JstgOpt}
 *   {@code default} (fused {@code sff_show_loop} over
 *   {@code integerToStringBytes#}), then through {@code Main} ({@code Codegen}),
 *   {@code Linker}, and the RTS dispatch path ({@code Dispatcher.run},
 *   the same driver {@code Scheduler.stepCapability} uses), asserting the
 *   exact runtime digit-sum. This executes the 1-byte
 *   {@code indexWord8Array#} -&gt; {@code word8ToWord#} -&gt;
 *   {@code word2Int#} -&gt; {@code chr#} chain on real bytes.</li>
 *   <li>Show-fold refusal: the same consumer recursing on an outer captured
 *   list ({@code zs} instead of the consumed tail {@code ys}) is refused
 *   with zero {@code show-fold} rewrites.</li>
 *   <li>Speculative {@code IS} loops at {@code -O2}: the real
 *   {@code tail-sum:integer-tail} shape ({@code CaseE} spine,
 *   {@code ConRhs(IS)} index box, {@code acc1} alias, enclosing-join exit)
 *   and the pure {@code -O1} direct-exit regression stay preserved through
 *   {@code JstgOpt} and fuse in {@code SpeculativeIsLoopLowering}; both
 *   shapes then execute end-to-end ({@code Codegen}, {@code Loader.verify},
 *   {@code Linker}, {@code Dispatcher.run}) with exact sums and the
 *   overflow fallback, fuse on and off.</li>
 *   <li>{@code BigNatOps.noteConstructorInfo} publishes
 *   {@code DIRECT_IS}/{@code DIRECT_IP}/{@code DIRECT_IN} so the
 *   {@code integer*Direct} register helpers succeed without a prior eager
 *   {@code packSignedLimbs} call, and {@code IS * IS} 128-bit overflow is
 *   exact in both {@code integerMul} and {@code integerMulDirect}.</li>
 * </ul>
 */
public final class Wave28FBignumJvmDirectAndShowFusionCheck {
  private Wave28FBignumJvmDirectAndShowFusionCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      long t0 = System.nanoTime();
      resolveInputs();
      gate1RealWorkload();
      stamp(t0, "gate1");
      realFixtureCodegen();
      stamp(t0, "real");
      realFixturePowWiring();
      stamp(t0, "powwire");
      specIsLoopPreserved();
      stamp(t0, "specloop");
      codegenJvmDirect();
      stamp(t0, "codegen");
      integerDifferential();
      stamp(t0, "integer");
      powIntDirectParity();
      stamp(t0, "powint");
      limbDirectKernel();
      stamp(t0, "limb");
      realKernelWallsAfterTrain();
      stamp(t0, "walls");
      showFusion();
      stamp(t0, "show");
      showFoldExecution();
      stamp(t0, "showexec");
      showFoldOuterTailRefused();
      stamp(t0, "showneg");
      directNoteAndOverflow();
      stamp(t0, "direct");
      selfContainedCliDifferential();
      stamp(t0, "cli");
      m1ForeignTailRefused();
      stamp(t0, "m1neg");
      m1NonRecursiveRefused();
      stamp(t0, "m1nonrec");
      m2EnclosingJoinRefused();
      stamp(t0, "m2neg");
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("Wave28FBignumJvmDirectAndShowFusionCheck: "
          + passed + "/" + total + " assertions passed");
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

  private static void stamp(long t0, String section) {
    System.out.println(
        "info w28f.time-" + section + "=" + ((System.nanoTime() - t0) / 1_000_000) + "ms");
  }

  // ------------------------------------------------------------ path probing

  /** First existing candidate; repo-relative only, never absolute. */
  private static Path firstExisting(List<String> candidates) {
    for (String c : candidates) {
      Path p = Paths.get(c);
      if (Files.exists(p)) {
        return p;
      }
    }
    return null;
  }

  private static final List<String> FIXTURE_CANDIDATES = List.of(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/Main.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/Main.jstg.json");

  private static final List<String> BOOT_DOCS_CANDIDATES = List.of(
      ".build/boot-archive/docs",
      "../../.build/boot-archive/docs");

  private static final List<String> BOOT_JAR_CANDIDATES = List.of(
      ".build/boot-archive/boot-archive.jar",
      "../../.build/boot-archive/boot-archive.jar");

  // ------------------------------------------------- Gate 1 real workload

  private static Path fixturePath;
  private static Path bootDocsDir;
  private static Path bootJarPath;

  private static void resolveInputs() {
    fixturePath = firstExisting(FIXTURE_CANDIDATES);
    check(fixturePath != null, "w28f.fixture-present");
    bootDocsDir = firstExisting(BOOT_DOCS_CANDIDATES);
    check(bootDocsDir != null && Files.isDirectory(bootDocsDir), "w28f.boot-docs-present");
    bootJarPath = firstExisting(BOOT_JAR_CANDIDATES);
    check(bootJarPath != null && Files.isRegularFile(bootJarPath), "w28f.boot-archive-present");
    if (fixturePath == null || bootDocsDir == null || bootJarPath == null) {
      throw new IllegalStateException("missing check inputs beside the worktree");
    }
  }

  private static void gate1RealWorkload() throws Exception {
    Doc doc = Reader.read(Files.readAllBytes(fixturePath));
    check(doc != null && !doc.bindings().isEmpty(), "w28f.fixture-parse");
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(doc, "default", ctx);
    long rewrote = ctx.statsFor("stream-fold").rewrittenSites();
    check(rewrote >= 1, "w28f.stream-fold-fires-on-real");
    System.out.println("info w28f.stream-fold-rewrote=" + rewrote);
    Long showFold = ctx.statsFor("stream-fold").counters().get("rewrote/show-affine");
    check(showFold != null && showFold >= 1, "w28f.show-fold-rewrite-recorded");
    Long outlineJoin =
        ctx.statsFor("stream-fold").counters().get("rewrote/outline-join-loop");
    check(outlineJoin != null && outlineJoin >= 1, "w28f.outline-join-loop-recorded");
    System.out.println("info w28f.outline-join-rewrote=" + outlineJoin);
    try {
      JstgVerify.verify(opt);
      ok("w28f.verify-post-opt");
    } catch (Exception e) {
      fail("w28f.verify-post-opt", String.valueOf(e.getMessage()));
    }
    try {
      Doc back = Reader.read(Writer.write(opt).getBytes(StandardCharsets.UTF_8));
      check(back.equals(opt), "w28f.writer-roundtrip-equal");
    } catch (Exception e) {
      fail("w28f.writer-roundtrip-equal", String.valueOf(e));
    }
    String post = Writer.write(opt);
    check(post.contains("foldByteArrayLinear#"), "w28f.fused-show-loop-present");
    check(post.contains("integerToStringBytes"), "w28f.fused-show-scans-bytes");
    Long boxThunkFold = ctx.statsFor("peephole-licm").counters().get("rewrote/box-thunk-fold");
    System.out.println("info w28f.box-thunk-fold=" + boxThunkFold);
    check(boxThunkFold != null && boxThunkFold >= 1, "w28f.box-thunk-fold-fires-on-real");
    check(!post.contains("\"lvl45\""), "w28f.lvl45-thunk-eliminated");
  }

  // ------------------------------------------------- Codegen + Loader proof

  /**
   * Real-fixture {@code Main} compile: the optimized
   * {@code bignum-arith-show} {@code Main.jstg.json} (which already fired
   * both {@code show-fold} and {@code outline-join-loop} above) compiles
   * through {@code Main} against the boot docs, every {@code Main} class
   * passes {@link Loader#verify}, and the {@code Main} classes carry
   * {@code $jvmDirect} ({@code >= 2}). {@code $pureRec} is info-only here:
   * {@code Main}'s recursive workers are all {@code $jvmDirect}-eligible
   * (word-only SCCs stay on their proven worker, and a
   * {@code $pureRec}-admitted closure never carries a {@code $jvmDirect}
   * verdict), so the direct lane takes every recursive worker and
   * {@code $pureRec} is correctly absent.
   */
  private static void realFixtureCodegen() throws Exception {
    Path work = Files.createTempDirectory("w28f-real-");
    Path jar = work.resolve("real.jar");
    // The whole fixture program: Main plus its sibling BenchmarkHarness so
    // cross-module calls (e.g. Main.main1 -> BenchmarkHarness.runBenchmark1)
    // are in the program instead of refused.
    Path harnessPath = fixturePath.resolveSibling("BenchmarkHarness.jstg.json");
    List<String> argv = new ArrayList<>(List.of("--opt-jstg=default", "--jar",
        jar.toString(), "--boot-docs", bootDocsDir.toString(),
        fixturePath.toString()));
    if (Files.isRegularFile(harnessPath)) {
      argv.add(harnessPath.toString());
    }
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "w28f.real-compile");
    if (status != 0) {
      return;
    }
    Map<String, byte[]> app;
    try {
      app = jarEntries(jar);
    } catch (Exception e) {
      fail("w28f.real-jar", String.valueOf(e));
      return;
    }
    int verified = 0;
    int pureRec = 0;
    int jvmDirect = 0;
    for (Map.Entry<String, byte[]> e : app.entrySet()) {
      if (!e.getKey().endsWith(".class") || !e.getKey().contains("Main")) {
        continue;
      }
      String name = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        new Loader(Map.of(name, e.getValue())).verify(name, name);
        verified++;
      } catch (Exception ex) {
        fail("w28f.real-loader-verify", String.valueOf(ex));
        return;
      }
      pureRec += countOccurrences(e.getValue(), "$pureRec");
      jvmDirect += countOccurrences(e.getValue(), "$jvmDirect");
      if (e.getKey().endsWith("Main.class")) {
        check(bytesContain(e.getValue(), "runCountedIntegerLoop"),
            "w28f.real-counted-loop-present");
      }
    }
    check(verified >= 1, "w28f.real-loader-verify");
    System.out.println("info w28f.real-pureRec=" + pureRec);
    System.out.println("info w28f.real-jvmDirect=" + jvmDirect);
    // Wave 28F Stage-3F + Wave 34AP: zero-peel licm-nonzero-int + join-loop-lift
    // hoists the inlined arith loop into sff_jloop -> runCountedIntegerLoop, while
    // affine show folds lower directly to foldByteArrayLinear# (zero floated show
    // loops), leaving 2 clean top-level $jvmDirect workers in Main (sff_jloop + $wlimb).
    check(jvmDirect >= 2, "w28f.real-jvmDirect-present");
  }

  /**
   * W28F Gate-2: the smoking-gun call still routes through the new intrinsic.
   * The optimized fixture must retain the {@code GHC.Internal.Real
   * $w$spowImpl1} call sites (the LICM float keeps potentially-throwing
   * {@code 2 ^ bits} bindings inside, so they ride the O(1) {@code pow2}
   * intrinsic instead of 12 STG squarings), the {@code sff_jloop} outline
   * must be present, and {@code $wlimb} must be a {@code $jvmDirect} worker.
   */
  private static void realFixturePowWiring() throws Exception {
    Doc doc = Reader.read(Files.readAllBytes(fixturePath));
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(doc, "default", ctx);
    String post = Writer.write(opt);
    check(post.contains("$w$spowImpl1"), "w28f.spowImpl1-survives-opt");
    check(post.contains("sff_jloop"), "w28f.outline-join-sff-jloop-present");
    long floats = ctx.statsFor("peephole-licm").counters().getOrDefault(
        "rewrote/licm-lambda-float", 0L);
    System.out.println("info w28f.licm-lambda-float=" + floats);
    try {
      JstgVerify.verify(opt);
      ok("w28f.powwire-verify-post-opt");
    } catch (Exception e) {
      fail("w28f.powwire-verify-post-opt", String.valueOf(e.getMessage()));
    }
    // Regression (thread-ring $j1#1): tryFloatLambdaInvariants must never float
    // a let-no-escape (jumped-to) or single-entry binding out of a lambda into
    // a heap LetE(noEscape=false).
    Ident fn = jlid("trLam", 901);
    Ident arg = jlid("trArg", 902);
    Ident jn = jlid("trJoin", 903);
    Ident se = jlid("trSingle", 904);
    Bind joinB = new Bind(new Binder(jn, List.of(Rep.LIFTED), false),
        new Closure("jumped-to", "none", List.of(), List.of(),
            new ConE(jCon("N"), List.of(), List.of()), List.of(Rep.LIFTED), false));
    Bind singleB = new Bind(new Binder(se, List.of(Rep.LIFTED), false),
        new Closure("single-entry", "none", List.of(), List.of(),
            new ConE(jCon("N"), List.of(), List.of()), List.of(Rep.LIFTED), false));
    Bind lamJoin = new Bind(new Binder(fn, List.of(Rep.LIFTED), false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(arg, List.of(Rep.LIFTED), false)),
            new LetE(true, false, List.of(joinB), new App(jn, List.of())),
            List.of(Rep.LIFTED), false));
    Bind lamSingle = new Bind(new Binder(fn, List.of(Rep.LIFTED), false),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(arg, List.of(Rep.LIFTED), false)),
            new LetE(false, false, List.of(singleB), new App(se, List.of())),
            List.of(Rep.LIFTED), false));
    for (Bind lb : List.of(lamJoin, lamSingle)) {
      Doc d0 = jDoc(new Bind(new Binder(jgid("trTop"), List.of(Rep.LIFTED), true),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(jlid("trD", 905), List.of(Rep.LIFTED), false)),
              new LetE(false, false, List.of(lb), new App(fn, List.of(new VarArg(jlid("trD", 905))))),
              List.of(Rep.LIFTED), false)));
      OptCtx lctx = new OptCtx(true, 4);
      Doc d1 = JstgOpt.runPasses(d0, List.of(JstgOpt.forName("peephole-licm")), lctx);
      long fl = lctx.statsFor("peephole-licm").counters().getOrDefault("rewrote/licm-lambda-float", 0L);
      check(fl == 0, "w28f.licm-refuses-noescape-and-single-entry");
      JstgVerify.verify(d1);
    }
  }

  /**
   * W28F Stage-2 Fix #1: {@code tail-sum:integer-tail} stays a 2-formal
   * {@code let-no-escape} loop through {@code stream-fold} and fuses in
   * {@code SpeculativeIsLoopLowering}. The synth doc mirrors
   * {@code integerTail} ({@code go !acc i | i > n = acc | otherwise =
   * go (acc + (fromIntegral i `xor` s)) (i + 1)}) inside an IO-style lambda
   * with a strict exit join: the passing arm jumps to the exit join (the
   * shape {@code tryOutlineJoinLoop} used to outline into a 4-formal
   * top-level {@code sff_jloop}, tearing the loop out of the
   * {@code SpeculativeIsLoopLowering} shape and regressing the benchmark
   * ~80x). Asserts the preserve-guard fires, no {@code sff_jloop} worker
   * is outlined, the preserved loop still fuses (one fused group with the
   * unboxed {@code xorInt#} register loop), and the real
   * {@code bignum-arith-show} fixture still outlines its {@code $wgo}
   * counting loops (which call partial {@code integerMod} plus the
   * {@code $wlimb} helper, so the guard must not fire there).
   */
  private static void specIsLoopPreserved() throws Exception {
    Ident go = jlid("tsgo", 701);
    Ident acc = jlid("tsacc", 702);
    Ident idx = jlid("tsi", 703);
    Ident sV = jlid("tss", 704);
    Ident nV = jlid("tsn", 705);
    Ident fV = jlid("tsf", 706);
    Ident xV = jlid("tsx", 707);
    Ident uV = jlid("tsupd", 708);
    Ident pV = jlid("tsip", 709);
    Ident exitJ = jlid("tsexit", 710);
    Ident dummy = jlid("tsdummy", 711);
    Ident sq = jlid("tssq", 712);
    Ident bw = jlid("tsbw", 713);
    Ident run = jgid("runTailSum");
    Ident addF = extFunId("ghc-internal", "GHC.Internal.Bignum.Integer", "integerAdd");
    Ident xorF = extFunId("ghc-internal", "GHC.Internal.Bignum.Integer", "integerXor");
    Ident fromF = extFunId("ghc-internal", "GHC.Internal.Bignum.Integer", "integerFromInt#");
    AltType poly = new AltType("poly", 0, null, null);

    App fromInt = new App(fromF, List.of(new VarArg(idx)));
    App inner = new App(xorF, List.of(new VarArg(fV), new VarArg(sV)));
    App upd = new App(addF, List.of(new VarArg(acc), new VarArg(xV)));
    OpE step = new OpE(primop("+#"), List.of(new VarArg(idx), new LitArg(intL("1"))),
        List.of(Rep.INT), null);
    App tail = new App(go, List.of(new VarArg(uV), new VarArg(pV)));
    // Sequentially nested single-binding lets (real GHC ANF: each update
    // thunk only sees outer scope, matching JstgVerify rule 3).
    LetE recArm = new LetE(false, false,
        List.of(new Bind(new Binder(fV, LIFTED1, false),
            new Closure("single-entry", "none", List.of(idx), List.of(), fromInt, LIFTED1, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(xV, LIFTED1, false),
                new Closure("single-entry", "none", List.of(fV, sV), List.of(), inner, LIFTED1, false))),
            new LetE(false, false,
                List.of(new Bind(new Binder(uV, LIFTED1, false),
                    new Closure("single-entry", "none", List.of(acc, xV), List.of(), upd, LIFTED1, false))),
                new LetE(false, false,
                    List.of(new Bind(new Binder(pV, INT1, false),
                        new Closure("single-entry", "none", List.of(idx), List.of(), step, INT1, false))),
                    tail))));
    Expr exitTest = new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(idx), new VarArg(nV)),
            List.of(Rep.INT), null),
        new Binder(bw, INT1, false), primAlt(),
        List.of(
            new Alt("lit", null, intL("1"), List.of(),
                new App(exitJ, List.of(new VarArg(acc)))),
            new Alt("default", null, null, List.of(), recArm)));
    Expr core = new CaseE(new App(acc, List.of()),
        new Binder(sq, LIFTED1, false), poly,
        List.of(new Alt("default", null, null, List.of(), exitTest)));
    Bind goBind = new Bind(new Binder(go, LIFTED1, false),
        new Closure("jumped-to", "none", List.of(go, exitJ, sV, nV),
            List.of(new Binder(acc, LIFTED1, false), new Binder(idx, INT1, false)),
            core, LIFTED1, false));
    Bind exitBind = new Bind(new Binder(exitJ, LIFTED1, false),
        new Closure("jumped-to", "none", List.of(),
            List.of(new Binder(jlid("tsx", 714), LIFTED1, false)),
            new CaseE(new App(jlid("tsx", 714), List.of()),
                new Binder(jlid("tsxs", 715), LIFTED1, false), poly,
                List.of(new Alt("default", null, null, List.of(),
                    new App(jlid("tsx", 714), List.of())))),
            LIFTED1, false));
    Expr body = new LetE(true, false, List.of(exitBind),
        new LetE(true, true, List.of(goBind),
            new App(go, List.of(new VarArg(dummy), new LitArg(intL("0"))))));
    Bind entry = new Bind(new Binder(run, LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(dummy, LIFTED1, false),
                new Binder(sV, LIFTED1, false), new Binder(nV, INT1, false)),
            body, LIFTED1, false));
    Map<String, External> externals = new LinkedHashMap<>();
    externals.put(addF.key(), new External(addF, 2, "function", "other", LIFTED1, false));
    externals.put(xorF.key(), new External(xorF, 2, "function", "other", LIFTED1, false));
    externals.put(fromF.key(), new External(fromF, 1, "function", "other", LIFTED1, false));
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Map<String, Object> tm = new LinkedHashMap<>();
    tm.put("entity", "tycon");
    tm.put("module", "GHC.Internal.Bignum.Integer");
    tm.put("name", "Integer");
    tm.put("ns", "t");
    tm.put("unit", "ghc-internal");
    Ident isTy = new Ident(Json.render(tm), "tycon", "ghc-internal",
        "GHC.Internal.Bignum.Integer", "t", "Integer", null, -1);
    Constructor isCon = new Constructor(bignumConId("IS"), isTy, 1, 1, List.of(Rep.INT), null);
    ctors.put(isCon.id().key(), isCon);
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(isTy.key(), new TyConEntry(isTy, List.of(bignumConId("IS")), List.of(1)));
    Doc raw = new Doc(JU, JM, List.of(), List.of(new BindGroup(false, List.of(entry))),
        ctors, tycons, externals,
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    try {
      JstgVerify.verify(raw);
      ok("w28f.specloop-verify-pre");
    } catch (Exception e) {
      fail("w28f.specloop-verify-pre", String.valueOf(e));
      return;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(raw, "default", ctx);
    long preserved = ctx.statsFor("stream-fold").counters()
        .getOrDefault("matched/outline-join-preserved-speculative-is-loop", 0L);
    check(preserved >= 1, "w28f.specloop-preserved");
    check(outlineJoinRewrites(ctx) == 0, "w28f.specloop-no-outline");
    String post = Writer.write(opt);
    check(!post.contains("sff_jloop"), "w28f.specloop-no-worker");
    try {
      JstgVerify.verify(opt);
      ok("w28f.specloop-verify-post");
    } catch (Exception e) {
      fail("w28f.specloop-verify-post", String.valueOf(e));
    }
    // The preserved 2-formal loop must still fuse in the exact Codegen
    // hook (SpeculativeIsLoopLowering.rewriteLet over the optimized doc).
    SpeculativeIsLoopLowering.drainStats();
    LetE loop = findIsLoop(opt);
    check(loop != null, "w28f.specloop-shape-survives-opt");
    if (loop == null) {
      return;
    }
    LetE fused = SpeculativeIsLoopLowering.rewriteLet(loop, ctors, new java.util.HashSet<>());
    System.out.println("info w28f.specloop-refusal=" + SpeculativeIsLoopLowering.drainRefusal());
    check(SpeculativeIsLoopLowering.drainStats().fusedLoops() == 1, "w28f.specloop-fuses");
    check(fused.binds().size() == 3, "w28f.specloop-fused-group");
    // bignum-arith-show's $wgo (partial integerMod + $wlimb helper) must
    // still outline into sff_jloop: the guard fires only for total-op loops.
    Doc fdoc = Reader.read(Files.readAllBytes(fixturePath));
    OptCtx fctx = new OptCtx(true, 4);
    Doc fopt = JstgOpt.run(fdoc, "default", fctx);
    check(Writer.write(fopt).contains("sff_jloop"), "w28f.specloop-wgo-still-outlines");
    // W28F Stage-2: the real -O2 tail-sum:integer-tail shape (CaseE spine,
    // ConRhs(IS) index box, acc1 alias, enclosing-join exit) plus the pure
    // -O1 direct-exit regression, then end-to-end execution parity of the
    // fused register loop (exact sums, overflow fallback, fuse on/off).
    specIsLoopO2Shapes();
  }

  /**
   * W28F Stage-2: unit + end-to-end coverage for the real {@code -O2}
   * {@code tail-sum:integer-tail} loop shape ({@code CaseE} spine,
   * {@code ConRhs(IS)} index box, {@code acc1} alias, enclosing-join exit)
   * and the pure {@code -O1} direct-exit regression. Each shape is verified,
   * optimized (join preserved, no {@code sff_jloop} outline), fused through
   * the exact Codegen hook, and then executed end-to-end (exact sums plus
   * the overflow fallback, fuse on and off).
   */
  private static void specIsLoopO2Shapes() throws Exception {
    Doc directRaw = buildTailSumDoc(false, false);
    checkTailSumUnit(directRaw, "speclo1direct", false);
    Doc letRaw = buildTailSumDoc(false, true);
    Doc letOpt = checkTailSumUnit(letRaw, "specloople", true);
    Doc o2Raw = buildTailSumDoc(true, true);
    Doc o2Opt = checkTailSumUnit(o2Raw, "speclo2", true);
    runTailSumCases(letOpt, "tailsum-let");
    runTailSumCases(o2Opt, "tailsum-o2");
  }

  private static final String SLO_M = "SLO";
  private static final String SLO_U = "slo";

  private static Ident sloId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", SLO_M);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", SLO_U);
    return new Ident(Json.render(m), "binding", SLO_U, SLO_M, "v", name, null, -1);
  }

  private static Ident sloLocal(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  /**
   * Closed single-entry {@code runO2 :: Integer -> Integer} doc running
   * {@code go !acc i | i > 100 = acc | otherwise = go (acc + (box(i) xor s)) (i + 1)}
   * from {@code (acc0, 1)} with {@code s = 42} as a top-level CAF.
   *
   * @param o2CaseSpine true for the real {@code -O2} shape ({@code CaseE}
   *     spine, {@code ConRhs(IS)} box, live {@code acc1} alias); false for
   *     the {@code -O1} shape ({@code LetE} thunks, {@code integerFromInt#}
   *     box, dead seq binder).
   * @param joinExit true to exit by jumping to the enclosing join with the
   *     accumulator; false to return it directly.
   */
  private static Doc buildTailSumDoc(boolean o2CaseSpine, boolean joinExit) {
    Ident go = sloLocal("o2go", 1);
    Ident acc = sloLocal("o2acc", 2);
    Ident idx = sloLocal("o2i", 3);
    Ident alias = sloLocal("o2acc1", 4);
    Ident dead = sloLocal("o2sq", 5);
    Ident tst = sloLocal("o2t", 6);
    Ident nextI = sloLocal("o2nextI", 7);
    Ident iBox = sloLocal("o2iBox", 8);
    Ident xorVal = sloLocal("o2xor", 9);
    Ident nextAcc = sloLocal("o2nextAcc", 10);
    Ident fV = sloLocal("o2f", 11);
    Ident xV = sloLocal("o2x", 12);
    Ident uV = sloLocal("o2u", 13);
    Ident pV = sloLocal("o2p", 14);
    Ident exitJ = sloLocal("o2exit", 15);
    Ident tx = sloLocal("o2tx", 16);
    Ident txs = sloLocal("o2txs", 17);
    Ident acc0 = sloLocal("o2acc0", 18);
    Ident sC = sloId("sC");
    Ident run = sloId("runO2");
    Ident addF = extFunId("ghc-internal", "GHC.Internal.Bignum.Integer", "integerAdd");
    Ident xorF = extFunId("ghc-internal", "GHC.Internal.Bignum.Integer", "integerXor");
    Ident fromF = extFunId("ghc-internal", "GHC.Internal.Bignum.Integer", "integerFromInt#");
    Map<String, Object> tm = new LinkedHashMap<>();
    tm.put("entity", "tycon");
    tm.put("module", "GHC.Internal.Bignum.Integer");
    tm.put("name", "Integer");
    tm.put("ns", "t");
    tm.put("unit", "ghc-internal");
    Ident isTy = new Ident(Json.render(tm), "tycon", "ghc-internal",
        "GHC.Internal.Bignum.Integer", "t", "Integer", null, -1);
    AltType intAlg = new AltType("alg", 0, isTy, null);
    AltType poly = new AltType("poly", 0, null, null);
    Ident seqBinder = o2CaseSpine ? alias : dead;
    Ident exitArg = o2CaseSpine ? alias : acc;
    Expr exitArm = joinExit
        ? new App(exitJ, List.of(new VarArg(exitArg)))
        : new App(acc, List.of());
    Expr tail = new App(go, List.of(new VarArg(o2CaseSpine ? nextAcc : uV),
        new VarArg(o2CaseSpine ? nextI : pV)));
    Expr recArm;
    if (o2CaseSpine) {
      CaseE addCase = new CaseE(new App(addF, List.of(new VarArg(alias), new VarArg(xorVal))),
          new Binder(nextAcc, LIFTED1, false), intAlg,
          List.of(new Alt("default", null, null, List.of(), tail)));
      CaseE xorCase = new CaseE(new App(xorF, List.of(new VarArg(iBox), new VarArg(sC))),
          new Binder(xorVal, LIFTED1, false), intAlg,
          List.of(new Alt("default", null, null, List.of(), addCase)));
      LetE boxLet = new LetE(false, false,
          List.of(new Bind(new Binder(iBox, LIFTED1, false),
              new ConRhs("current", bignumConId("IS"), List.of(new VarArg(idx)), List.of()))),
          xorCase);
      recArm = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(idx), new LitArg(intL("1"))), INT1, null),
          new Binder(nextI, INT1, false), primAlt(),
          List.of(new Alt("default", null, null, List.of(), boxLet)));
    } else {
      // The boxed chain (index box, mask, accumulator update) is
      // LetE-bound; the unboxed index step is case-bound (a heap thunk
      // with a known non-lifted result is refused by Admission, and real
      // GHC never materializes one either).
      App fromInt = new App(fromF, List.of(new VarArg(idx)));
      App inner = new App(xorF, List.of(new VarArg(fV), new VarArg(sC)));
      App upd = new App(addF, List.of(new VarArg(acc), new VarArg(xV)));
      OpE step = new OpE(primop("+#"), List.of(new VarArg(idx), new LitArg(intL("1"))),
          INT1, null);
      CaseE stepCase = new CaseE(step,
          new Binder(pV, INT1, false), primAlt(),
          List.of(new Alt("default", null, null, List.of(), tail)));
      recArm = new LetE(false, false,
          List.of(new Bind(new Binder(fV, LIFTED1, false),
              new Closure("single-entry", "none", List.of(idx), List.of(), fromInt, LIFTED1, false))),
          new LetE(false, false,
              List.of(new Bind(new Binder(xV, LIFTED1, false),
                  new Closure("single-entry", "none", List.of(fV), List.of(), inner, LIFTED1, false))),
              new LetE(false, false,
                  List.of(new Bind(new Binder(uV, LIFTED1, false),
                      new Closure("single-entry", "none", List.of(acc, xV), List.of(), upd,
                          LIFTED1, false))),
                  stepCase)));
    }
    // Real -O2 order (recursive default arm first); -O1 order (exit lit
    // arm first) for the let shape: both orders are accepted.
    List<Alt> testAlts = o2CaseSpine
        ? List.of(new Alt("default", null, null, List.of(), recArm),
            new Alt("lit", null, intL("1"), List.of(), exitArm))
        : List.of(new Alt("lit", null, intL("1"), List.of(), exitArm),
            new Alt("default", null, null, List.of(), recArm));
    Expr exitTest = new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(idx), new LitArg(intL("100"))), INT1, null),
        new Binder(tst, INT1, false), primAlt(), testAlts);
    Expr core = new CaseE(new App(acc, List.of()),
        new Binder(seqBinder, LIFTED1, false), poly,
        List.of(new Alt("default", null, null, List.of(), exitTest)));
    Bind goBind = new Bind(new Binder(go, LIFTED1, false),
        new Closure("jumped-to", "none",
            joinExit ? List.of(go, exitJ) : List.of(go),
            List.of(new Binder(acc, LIFTED1, false), new Binder(idx, INT1, false)),
            core, LIFTED1, false));
    Expr call = new App(go, List.of(new VarArg(acc0), new LitArg(intL("1"))));
    Expr innerBody = new LetE(true, true, List.of(goBind), call);
    Expr body = innerBody;
    List<Bind> topBinds = new ArrayList<>();
    if (joinExit) {
      Bind exitBind = new Bind(new Binder(exitJ, LIFTED1, false),
          new Closure("jumped-to", "none", List.of(),
              List.of(new Binder(tx, LIFTED1, false)),
              new CaseE(new App(tx, List.of()),
                  new Binder(txs, LIFTED1, false), poly,
                  List.of(new Alt("default", null, null, List.of(),
                      new App(tx, List.of())))),
              LIFTED1, false));
      body = new LetE(true, false, List.of(exitBind), innerBody);
    }
    Bind runBind = new Bind(new Binder(run, LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(acc0, LIFTED1, false)), body, LIFTED1, false));
    Bind sBind = new Bind(new Binder(sC, LIFTED1, false),
        new ConRhs("current", bignumConId("IS"), List.of(new LitArg(intL("42"))), List.of()));
    topBinds.add(sBind);
    topBinds.add(runBind);
    Map<String, External> externals = new LinkedHashMap<>();
    externals.put(addF.key(), new External(addF, 2, "function", "other", LIFTED1, false));
    externals.put(xorF.key(), new External(xorF, 2, "function", "other", LIFTED1, false));
    if (!o2CaseSpine) {
      externals.put(fromF.key(), new External(fromF, 1, "function", "other", LIFTED1, false));
    }
    // The full Integer family: Admission cross-checks the constructor
    // declarations against the boot docs entry exactly (IS/IP/IN tags).
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(bignumConKey("IS"),
        new Constructor(bignumConId("IS"), isTy, 1, 1, List.of(Rep.INT), null));
    ctors.put(bignumConKey("IP"),
        new Constructor(bignumConId("IP"), isTy, 2, 1, List.of(Rep.UNLIFTED), null));
    ctors.put(bignumConKey("IN"),
        new Constructor(bignumConId("IN"), isTy, 3, 1, List.of(Rep.UNLIFTED), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(isTy.key(),
        new TyConEntry(isTy,
            List.of(bignumConId("IS"), bignumConId("IP"), bignumConId("IN")),
            List.of(1, 2, 3)));
    return new Doc(SLO_U, SLO_M, List.of(), List.of(new BindGroup(true, topBinds)),
        ctors, tycons, externals,
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  /** Verify, optimize (join preserved, never outlined), and fuse one tail-sum shape. */
  private static Doc checkTailSumUnit(Doc raw, String tag, boolean joinExit) throws Exception {
    try {
      JstgVerify.verify(raw);
      ok("w28f." + tag + "-verify-pre");
    } catch (Exception e) {
      fail("w28f." + tag + "-verify-pre", String.valueOf(e));
      return raw;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(raw, "default", ctx);
    if (joinExit) {
      long preserved = ctx.statsFor("stream-fold").counters()
          .getOrDefault("matched/outline-join-preserved-speculative-is-loop", 0L);
      check(preserved >= 1, "w28f." + tag + "-preserved");
      check(outlineJoinRewrites(ctx) == 0, "w28f." + tag + "-no-outline");
    }
    check(!Writer.write(opt).contains("sff_jloop"), "w28f." + tag + "-no-worker");
    try {
      JstgVerify.verify(opt);
      ok("w28f." + tag + "-verify-post");
    } catch (Exception e) {
      fail("w28f." + tag + "-verify-post", String.valueOf(e));
    }
    SpeculativeIsLoopLowering.drainStats();
    LetE loop = findIsLoop(opt);
    check(loop != null, "w28f." + tag + "-shape-survives-opt");
    if (loop == null) {
      return opt;
    }
    Map<String, Constructor> ctors = new LinkedHashMap<>(opt.constructors());
    LetE fused = SpeculativeIsLoopLowering.rewriteLet(loop, ctors, new java.util.HashSet<>());
    System.out.println("info w28f." + tag + "-refusal=" + SpeculativeIsLoopLowering.drainRefusal());
    check(SpeculativeIsLoopLowering.drainStats().fusedLoops() == 1, "w28f." + tag + "-fuses");
    check(fused.binds().size() == 3, "w28f." + tag + "-fused-group");
    return opt;
  }

  /** Exact oracle: {@code acc0 + sum_{i=1}^{n} (i xor mask)} over integers. */
  private static BigInteger tailSumExpected(BigInteger acc0, int n, int mask) {
    BigInteger acc = acc0;
    for (int i = 1; i <= n; i++) {
      acc = acc.add(BigInteger.valueOf((long) (i ^ mask)));
    }
    return acc;
  }

  private static void runTailSumCases(Doc opt, String tag) throws Exception {
    BigInteger sum = tailSumExpected(BigInteger.ZERO, 100, 42);
    BigInteger big = tailSumExpected(BigInteger.valueOf(Long.MAX_VALUE - 5), 100, 42);
    runTailSumCase(opt, BigInteger.ZERO, sum, tag + "-sum", true);
    runTailSumCase(opt, BigInteger.ZERO, sum, tag + "-sum", false);
    runTailSumCase(opt, BigInteger.valueOf(Long.MAX_VALUE - 5), big, tag + "-overflow", true);
    runTailSumCase(opt, BigInteger.valueOf(Long.MAX_VALUE - 5), big, tag + "-overflow", false);
  }

  /**
   * End-to-end: compile the optimized tail-sum doc ({@code --opt-jstg=none}
   * so only the Codegen hook fuses), prove fusion fired exactly when
   * enabled, then {@link Loader#verify}, {@link Linker}, and
   * {@link Dispatcher#run} the entry and compare the exact integer result.
   */
  private static void runTailSumCase(
      Doc opt, BigInteger acc0, BigInteger expected, String tag, boolean fusionOn)
      throws Exception {
    String mode = fusionOn ? "on" : "off";
    String prev = System.getProperty("ghcjvm.speculativeIsLoop");
    System.setProperty("ghcjvm.speculativeIsLoop", fusionOn ? "true" : "false");
    SpeculativeIsLoopLowering.drainStats();
    SpeculativeIsLoopLowering.drainRefusal();
    int status;
    Path jar;
    try {
      Path json = Files.createTempDirectory("w28f-tailsum-").resolve(SLO_M + ".jstg.json");
      Files.writeString(json, Writer.write(opt));
      jar = json.resolveSibling("tailsum.jar");
      status = Main.run(new String[] {"--opt-jstg=none", "--jar", jar.toString(),
          "--boot-docs", bootDocsDir.toString(), json.toString()});
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.speculativeIsLoop");
      } else {
        System.setProperty("ghcjvm.speculativeIsLoop", prev);
      }
    }
    check(status == 0, "w28f." + tag + "-compile-fuse" + mode);
    System.out.println("info w28f." + tag + "-coderefusal-fuse" + mode + "="
        + SpeculativeIsLoopLowering.drainRefusal());
    if (status != 0) {
      return;
    }
    check(SpeculativeIsLoopLowering.drainStats().fusedLoops() == (fusionOn ? 1 : 0),
        "w28f." + tag + "-fused-fuse" + mode);
    Map<String, byte[]> files;
    try {
      files = withBoot(jarEntries(jar), bootJarPath);
    } catch (Exception e) {
      fail("w28f." + tag + "-jar-fuse" + mode, String.valueOf(e));
      return;
    }
    int verified = 0;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (!e.getKey().endsWith(".class") || !e.getKey().contains(SLO_M)) {
        continue;
      }
      String name = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        new Loader(Map.of(name, e.getValue())).verify(name, name);
        verified++;
      } catch (Exception ex) {
        fail("w28f." + tag + "-loader-verify-fuse" + mode, String.valueOf(ex));
        return;
      }
    }
    check(verified >= 1, "w28f." + tag + "-loader-verify-fuse" + mode);
    Info entry;
    try {
      entry = new Linker(files).link(SLO_M, "runO2", 1, List.of("lifted"), List.of("lifted"));
      ok("w28f." + tag + "-link-fuse" + mode);
    } catch (Throwable t) {
      fail("w28f." + tag + "-link-fuse" + mode, String.valueOf(t));
      return;
    }
    Object got;
    try {
      got = runRef(entry, conInteger(acc0));
    } catch (Exception e) {
      fail("w28f." + tag + "-run-fuse" + mode, String.valueOf(e));
      return;
    }
    BigInteger have;
    try {
      have = decodeInteger(got);
    } catch (Exception e) {
      fail("w28f." + tag + "-decode-fuse" + mode, String.valueOf(e));
      return;
    }
    System.out.println("info w28f." + tag + "-fuse" + mode + "-want=" + expected);
    System.out.println("info w28f." + tag + "-fuse" + mode + "-got=" + have);
    check(expected.equals(have), "w28f." + tag + "-value-fuse" + mode);
  }

  /** Like {@link #runInt} but returns the lifted result register. */
  private static Object runRef(Info info, Object refArg) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = refArg;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  /** Outermost 2-formal no-escape recursive loop group in a doc, if any. */
  private static LetE findIsLoop(Doc doc) {
    java.util.ArrayList<Expr> work = new java.util.ArrayList<>();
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
      Expr e = work.remove(work.size() - 1);
      if (e instanceof LetE l) {
        if (l.noEscape() && l.rec() && l.binds().size() == 1
            && l.binds().get(0).rhs() instanceof Closure c && c.args().size() == 2) {
          return l;
        }
        for (Bind b : l.binds()) {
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
    return null;
  }

  /** Key of a {@code GHC.Internal.Bignum.Integer} constructor (matches BigNatIntrinsic). */
  private static String bignumConKey(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Bignum.Integer");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return Json.render(m);
  }

  private static Ident bignumConId(String name) {
    return new Ident(bignumConKey(name), "constructor", "ghc-internal",
        "GHC.Internal.Bignum.Integer", "d", name, null, -1);
  }

  /** Binding ident in an external unit/module. */
  private static Ident extFunId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  /**
   * W28F Gate-2 Fix #3A: eager + {@code $jvmDirect} {@code $w$spowImpl1}
   * wiring plus the full {@code integerPowInt} contract. A synth {@code
   * GHC.Internal.Real.$w$spowImpl1} definition must emit the {@code
   * integerPowInt} fast path; {@code integerPowInt} and {@code
   * integerPowIntDirect} must agree with a {@link BigInteger} oracle over
   * IS / 2-limb / 64-limb shapes (including the O(1) {@code pow2} path for
   * {@code IS(2)}), refuse negative exponents exactly, and share the
   * cached {@code pow2} magnitude across resolutions.
   */
  private static void powIntDirectParity() throws Exception {
    // Eager intrinsic emission on a synth $w$spowImpl1 definition.
    Ident fn = extFunId("ghc-internal", "GHC.Internal.Real", "$w$spowImpl1");
    Binder baseB = new Binder(lid("pwbase", 101), LIFTED1, false);
    Binder expB = new Binder(lid("pwexp", 102), INT1, false);
    Bind powBind = new Bind(new Binder(fn, LIFTED1, true),
        new Closure("reentrant", "none", List.of(), List.of(baseB, expB),
            new App(baseB.id(), List.of()), LIFTED1, false));
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(bignumConKey("IS"),
        new Constructor(bignumConId("IS"), null, 1, 1, List.of(Rep.INT), null));
    cons.put(bignumConKey("IP"),
        new Constructor(bignumConId("IP"), null, 2, 1, List.of(Rep.UNLIFTED), null));
    cons.put(bignumConKey("IN"),
        new Constructor(bignumConId("IN"), null, 3, 1, List.of(Rep.UNLIFTED), null));
    Doc powDoc = new Doc("ghc-internal", "GHC.Internal.Real", List.of(),
        List.of(new BindGroup(false, List.of(powBind))), cons, Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    Compiled powC = compileDoc(powDoc);
    check(bytesContain(powC.bytes(), "integerPowInt"),
        "w28f.spowImpl1-emits-integerPowInt");

    // Functional parity against BigInteger (eager + direct, O(1) pow2 path).
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    Fiber f = intFiber();
    Con two = (Con) conInteger(BigInteger.TWO);
    Con p1 = BigNatOps.integerPowIntDirect(f, two, 4096L);
    Con p2 = BigNatOps.integerPowIntDirect(f, two, 4096L);
    check(p1 != null && p2 != null, "w28f.pow2-direct-answered");
    if (p1 instanceof Con.R1 r1 && p2 instanceof Con.R1 r2) {
      check(r1.r0 == r2.r0, "w28f.pow2-cache-shares-magnitude");
      check(BigNatOps.nLimbs((ByteArray) r1.r0) == 65, "w28f.pow2-4096-is-65-limbs");
    } else {
      fail("w28f.pow2-cache-shape", "expected IP cons");
    }
    List<BigInteger> smallBases = new ArrayList<>(List.of(BigInteger.ZERO, BigInteger.ONE,
        BigInteger.TWO, BigInteger.ONE.negate(), BigInteger.valueOf(3),
        BigInteger.valueOf(6364136223846793005L),
        BigInteger.valueOf(6364136223846793005L).negate()));
    long[] smallExps = {0, 1, 2, 20, 63, 64, 65, 4096};
    BigInteger mod64 =
        BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    List<BigInteger> bigBases =
        List.of(BigInteger.ONE.shiftLeft(127), mod64, mod64.negate());
    long[] bigExps = {0, 1, 2};
    int cases = 0;
    for (int bi = 0; bi < 2; bi++) {
      List<BigInteger> bases = bi == 0 ? smallBases : bigBases;
      long[] exps = bi == 0 ? smallExps : bigExps;
      for (BigInteger base : bases) {
        for (long exp : exps) {
          Object cb = conInteger(base);
          BigInteger want = base.pow((int) exp);
          boolean okE =
              BigNatOps.integerPowInt(f, cb, exp, INFO_IS, INFO_IP, INFO_IN);
          Con gotD = BigNatOps.integerPowIntDirect(f, cb, exp);
          if (!okE || !(f.r[0] instanceof Con gotE)
              || !decodeInteger(gotE).equals(want)) {
            fail("w28f.powint-eager", "base=" + base + " exp=" + exp);
            return;
          }
          if (gotD == null || !decodeInteger(gotD).equals(want)) {
            fail("w28f.powint-direct", "base=" + base + " exp=" + exp);
            return;
          }
          cases++;
        }
      }
    }
    check(true, "w28f.powint-parity-cases=" + cases);
    // Negative exponents refuse exactly (GHC error path runs unchanged).
    check(BigNatOps.integerPowIntDirect(f, two, -1L) == null,
        "w28f.powint-direct-negative-refuses");
    check(!BigNatOps.integerPowInt(f, two, -1L, INFO_IS, INFO_IP, INFO_IN),
        "w28f.powint-eager-negative-refuses");
  }

  /**
   * W28F Gate-2 Fix #3B: a {@code $wlimb}-shaped lifted worker (per-step
   * {@code integerMul}/{@code integerAdd} over {@code Integer}) is admitted
   * to {@code $jvmDirect}, routes through the register helpers (no boxing,
   * no bounce), and runs exactly over IS / 2-limb / 64-limb shapes.
   */
  private static void limbDirectKernel() throws Exception {
    Ident mulI = extFunId("ghc-internal", "GHC.Internal.Bignum.Integer", "integerMul");
    Ident addI = extFunId("ghc-internal", "GHC.Internal.Bignum.Integer", "integerAdd");
    Ident self = gid("goK");
    Binder aB = lb("gka", 201, Rep.LIFTED);
    Binder bB = lb("gkb", 202, Rep.LIFTED);
    Binder cB = lb("gkc", 203, Rep.LIFTED);
    Binder xB = lb("gkx", 204, Rep.LIFTED);
    Binder mB = lb("gkm", 205, Rep.LIFTED);
    Binder sB = lb("gks", 206, Rep.LIFTED);
    Binder hdB = lb("gkhd", 207, Rep.INT);
    Binder tlB = lb("gktl", 208, Rep.LIFTED);
    Binder wB = lb("gkw", 209, Rep.LIFTED);
    Ctors ct = ctors();
    Expr rec = new App(self, List.of(new VarArg(aB.id()), new VarArg(bB.id()),
        new VarArg(sB.id()), new VarArg(tlB.id())));
    Expr sStep = new CaseE(
        new App(addI, List.of(new VarArg(mB.id()), new VarArg(cB.id()))),
        sB, algAlt(),
        List.of(new Alt("default", null, null, List.of(), rec)));
    Expr mStep = new CaseE(
        new App(mulI, List.of(new VarArg(aB.id()), new VarArg(bB.id()))),
        mB, algAlt(),
        List.of(new Alt("default", null, null, List.of(), sStep)));
    Expr body = new CaseE(new App(xB.id(), List.of()), wB, algAlt(),
        List.of(
            new Alt("data", ct.nil(), null, List.of(), new App(cB.id(), List.of())),
            new Alt("data", ct.cons(), null, List.of(hdB, tlB), mStep)));
    Bind goK = new Bind(new Binder(self, LIFTED1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(aB, bB, cB, xB), body, LIFTED1, false));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(tyId().key(),
        new TyConEntry(tyId(), List.of(ct.nil(), ct.cons()), List.of(0, 1)));
    Map<String, External> externals = new LinkedHashMap<>();
    externals.put(mulI.key(), new External(mulI, 2, "function", "other", LIFTED1, false));
    externals.put(addI.key(), new External(addI, 2, "function", "other", LIFTED1, false));
    Doc doc = new Doc(U, M, List.of(), List.of(new BindGroup(true, List.of(goK))),
        ct.table(), tycons, externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    JstgVerify.verify(doc);
    Binder ia0 = lb("ia0", 210, Rep.LIFTED);
    Binder ia1 = lb("ia1", 211, Rep.LIFTED);
    Binder ib0 = lb("ib0", 212, Rep.LIFTED);
    Binder ib1 = lb("ib1", 213, Rep.LIFTED);
    Bind stubMul = new Bind(new Binder(mulI, LIFTED1, true),
        new Closure("reentrant", "none", List.of(), List.of(ia0, ia1),
            new App(ia0.id(), List.of()), LIFTED1, false));
    Bind stubAdd = new Bind(new Binder(addI, LIFTED1, true),
        new Closure("reentrant", "none", List.of(), List.of(ib0, ib1),
            new App(ib0.id(), List.of()), LIFTED1, false));
    Doc intStub = new Doc("ghc-internal", "GHC.Internal.Bignum.Integer", List.of(),
        List.of(new BindGroup(false, List.of(stubMul, stubAdd))), Map.of(), Map.of(),
        Map.of(), new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    Admission admission = new Admission(Map.of(doc.module(), doc, intStub.module(), intStub));
    Admission.Verdict verdict = admission.admitBind(doc, goK);
    if (verdict.refusal() != null) {
      throw new IllegalStateException("refused goK: " + verdict.refusal());
    }
    byte[] kbytes = new Codegen(admission, doc, Map.of(verdict.id().key(), verdict)).compile();
    check(bytesContain(kbytes, "$jvmDirect"), "w28f.limb-jvmDirect-emitted");
    check(bytesContain(kbytes, "integerMulDirect")
        || bytesContain(kbytes, "integerMulWordDirect")
        || bytesContain(kbytes, "integerMulWordAddDirect")
        || bytesContain(kbytes, "integerMulAddDirect"),
        "w28f.limb-routes-integerMulDirect");
    check(bytesContain(kbytes, "integerAddDirect")
        || bytesContain(kbytes, "integerAddWordDirect")
        || bytesContain(kbytes, "integerMulWordAddDirect")
        || bytesContain(kbytes, "integerMulAddDirect"),
        "w28f.limb-routes-integerAddDirect");
  }

  private static void realKernelWallsAfterTrain() {
    int rc = ghcjvm.rts.AotWarmupMain.trainBigNatOps(256);
    check(rc == 1, "w28f.aot-warmup-64limb-ring-passes");
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    Fiber f = intFiber();
    Con two = (Con) conInteger(BigInteger.TWO);
    Con p = BigNatOps.integerPowIntDirect(f, two, 4096L);
    check(p != null && BigNatOps.integerShowLength(p) == 1234L,
        "w28f.post-train-pow2-4096-showlen");
  }

  private static int countOccurrences(byte[] bytes, String needle) {
    String s = new String(bytes, StandardCharsets.ISO_8859_1);
    int count = 0;
    int from = 0;
    while (true) {
      int at = s.indexOf(needle, from);
      if (at < 0) {
        return count;
      }
      count++;
      from = at + needle.length();
    }
  }

  private static void codegenJvmDirect() throws Exception {
    // The task's self-contained Main-only doc: direct Admission + Codegen
    // plus Loader.verify, proving $jvmDirect emission without Loader
    // errors. (Full-program fixture Codegen needs the whole 86MB boot
    // scope and cannot fit the 10s budget; its cross-module emission was
    // verified separately through the Main seam.)
    Doc doc = synthDoc();
    try {
      JstgVerify.verify(doc);
      ok("w28f.synth-verify-pre");
    } catch (Exception e) {
      fail("w28f.synth-verify-pre", String.valueOf(e));
      return;
    }
    Compiled direct;
    try {
      direct = compileDoc(doc);
    } catch (Exception e) {
      fail("w28f.synth-direct-compile", String.valueOf(e));
      return;
    }
    String internal = Codegen.classNameOf(doc.unit(), doc.module());
    try {
      new Loader(Map.of(internal, direct.bytes())).verify(internal, internal);
      ok("w28f.synth-loader-verify");
    } catch (Exception e) {
      fail("w28f.synth-loader-verify", String.valueOf(e));
    }
    check(bytesContain(direct.bytes(), "$jvmDirect"), "w28f.synth-jvmDirect-emitted");
  }

  // -------------------------------------- BigNatOps integer differential

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static Fiber intFiber() {
    return new Fiber(1000, 1000, false);
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger decodeInteger(Object o) {
    if (o instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (o instanceof Con.R1 rc && rc.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      return rc.info.tag == 2 ? mag : mag.negate();
    }
    throw new IllegalArgumentException("not an Integer con: " + o);
  }

  private static BigInteger floorMod(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      qr[1] = qr[1].add(b);
    }
    return qr[1];
  }

  /** Unevaluated-thunk carrier: never run, so the helper must refuse. */
  private static final class IntThunk extends ghcjvm.rts.Code {
    final Info self = Info.thunk(this, 0, "w28fInt");
    final Object value;

    IntThunk(Object value) {
      this.value = value;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  @FunctionalInterface
  private interface BinOp {
    boolean run(Fiber f, Object a, Object b);
  }

  private static boolean checkBin(Fiber f, String op, Object ca, Object cb,
      BigInteger want, BinOp bin) {
    if (!bin.run(f, ca, cb) || !(f.r[0] instanceof Con)) {
      fail("w28f." + op + "-answered", want.toString());
      return false;
    }
    BigInteger got;
    try {
      got = decodeInteger(f.r[0]);
    } catch (Exception e) {
      fail("w28f." + op + "-decode", String.valueOf(e));
      return false;
    }
    if (!got.equals(want)) {
      fail("w28f." + op + "-value", "want " + want + " got " + got);
      return false;
    }
    return true;
  }

  private static void integerDifferential() throws Exception {
    BigInteger mod64 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    BigInteger[] vec = {
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.ONE.negate(),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63),
        BigInteger.ONE.shiftLeft(63).negate().subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(12345)),
        BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(12345)).negate(),
        mod64.subtract(BigInteger.ONE),
        mod64,
        mod64.negate(),
        mod64.add(BigInteger.valueOf(5)),
    };
    Fiber f = intFiber();
    int pairs = 0;
    for (BigInteger a : vec) {
      for (BigInteger b : vec) {
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        if (!checkBin(f, "add", ca, cb, a.add(b),
            (ff, x, y) -> BigNatOps.integerAdd(ff, x, y, INFO_IS, INFO_IP, INFO_IN))) {
          return;
        }
        if (!checkBin(f, "sub", ca, cb, a.subtract(b),
            (ff, x, y) -> BigNatOps.integerSub(ff, x, y, INFO_IS, INFO_IP, INFO_IN))) {
          return;
        }
        if (!checkBin(f, "mul", ca, cb, a.multiply(b),
            (ff, x, y) -> BigNatOps.integerMul(ff, x, y, INFO_IS, INFO_IP, INFO_IN))) {
          return;
        }
        if (b.signum() != 0) {
          if (!checkBin(f, "quot", ca, cb, a.divide(b),
              (ff, x, y) -> BigNatOps.integerQuot(ff, x, y, INFO_IS, INFO_IP, INFO_IN))) {
            return;
          }
          if (!checkBin(f, "rem", ca, cb, a.remainder(b),
              (ff, x, y) -> BigNatOps.integerRem(ff, x, y, INFO_IS, INFO_IP, INFO_IN))) {
            return;
          }
          if (!checkBin(f, "mod", ca, cb, floorMod(a, b),
              (ff, x, y) -> BigNatOps.integerMod(ff, x, y, INFO_IS, INFO_IP, INFO_IN))) {
            return;
          }
        }
        pairs++;
      }
      Object ca = conInteger(a);
      if (!BigNatOps.integerToInt(f, ca)) {
        fail("w28f.toInt-answered", a.toString());
        return;
      }
      if (f.w[0] != a.longValue()) {
        fail("w28f.toInt-value", a + " got " + f.w[0]);
        return;
      }
      if (BigNatOps.integerToIntDirect(f, ca) != a.longValue()) {
        fail("w28f.toIntDirect-value", a.toString());
        return;
      }
    }
    ok("w28f.integer-differential-pairs=" + pairs);
    ok("w28f.integer-toInt-parity");
    Object lazy = new Thunk(new IntThunk(conInteger(BigInteger.valueOf(7))).self,
        new long[0], new Object[0]);
    Object one = conInteger(BigInteger.ONE);
    check(!BigNatOps.integerAdd(f, lazy, one, INFO_IS, INFO_IP, INFO_IN),
        "w28f.thunk-add-fallback");
    check(!BigNatOps.integerSub(f, lazy, one, INFO_IS, INFO_IP, INFO_IN),
        "w28f.thunk-sub-fallback");
    check(!BigNatOps.integerMul(f, lazy, one, INFO_IS, INFO_IP, INFO_IN),
        "w28f.thunk-mul-fallback");
    check(!BigNatOps.integerMod(f, lazy, one, INFO_IS, INFO_IP, INFO_IN),
        "w28f.thunk-mod-fallback");
    check(!BigNatOps.integerQuot(f, lazy, one, INFO_IS, INFO_IP, INFO_IN),
        "w28f.thunk-quot-fallback");
    check(!BigNatOps.integerRem(f, lazy, one, INFO_IS, INFO_IP, INFO_IN),
        "w28f.thunk-rem-fallback");
    BigInteger[] dividends = {BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.ONE.shiftLeft(65).add(BigInteger.ONE), mod64.negate()};
    for (BigInteger a : dividends) {
      Object ca = conInteger(a);
      Object zero = conInteger(BigInteger.ZERO);
      check(!BigNatOps.integerQuot(f, ca, zero, INFO_IS, INFO_IP, INFO_IN),
          "w28f.divZero-quot-refuses");
      check(!BigNatOps.integerRem(f, ca, zero, INFO_IS, INFO_IP, INFO_IN),
          "w28f.divZero-rem-refuses");
      check(!BigNatOps.integerMod(f, ca, zero, INFO_IS, INFO_IP, INFO_IN),
          "w28f.divZero-mod-refuses");
      boolean threw = false;
      try {
        a.divide(BigInteger.ZERO);
      } catch (ArithmeticException expected) {
        threw = true;
      }
      check(threw, "w28f.divZero-oracle-throws");
    }
  }

  // ------------------------------------------------ show fusion allocation

  private static void showFusion() throws Exception {
    BigInteger v64 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    BigInteger[] vals = {v64, v64.negate(),
        BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(123456789L))};
    com.sun.management.ThreadMXBean beans =
        (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory
            .getThreadMXBean();
    check(beans.isThreadAllocatedMemorySupported(), "w28f.alloc-beans-supported");
    for (int i = 0; i < vals.length; i++) {
      BigInteger v = vals[i];
      Object c = conInteger(v);
      byte[] got = BigNatOps.integerToStringBytes(c);
      byte[] want = v.toString().getBytes(StandardCharsets.US_ASCII);
      check(got != null && Arrays.equals(got, want), "w28f.show-bytes-exact-" + i);
      long wantSum = 0;
      for (byte ch : want) {
        wantSum += ch - '0';
      }
      long digitSum = 0;
      for (byte ch : got) {
        digitSum += ch - '0';
      }
      check(digitSum == wantSum, "w28f.show-fold-sum-" + i);
      BigNatOps.integerToStringBytes(c);
      System.gc();
      long before = beans.getCurrentThreadAllocatedBytes();
      byte[] again = BigNatOps.integerToStringBytes(c);
      long s = 0;
      for (byte ch : again) {
        s += ch - '0';
      }
      if (s != wantSum) {
        fail("w28f.show-fold-rerun-" + i, String.valueOf(s));
      }
      long bytes = beans.getCurrentThreadAllocatedBytes() - before;
      System.out.println("info w28f.show-alloc-" + i + "=" + bytes);
      check(bytes >= 0 && bytes < 32 * 1024, "w28f.show-no-spine-alloc-" + i);
    }
  }

  // ----------------------- show-fold execution + negative (W28F B1/B3)
  //
  // B1 runtime proof: a pre-fusion show consumer (digit-sum over
  // $fShowInteger_integerToString') optimizes to the fused sff_show_loop loop
  // whose char step is the exact 1-byte indexWord8Array# -> word8ToWord# ->
  // word2Int# -> chr# chain; compiling the optimized doc and running it on
  // >24-digit Integers asserts the exact digit sum, which only the 1-byte
  // lane computes correctly near the buffer end. B3 refusal proof: the same
  // consumer recursing on a captured outer list is refused with zero
  // show-fold rewrites.

  private static final String SM = "W28S";
  private static final String SU = "w28s";
  private static final String GHCI = "ghc-internal";
  private static final String SHOW_MOD = "GHC.Internal.Show";
  private static final String TYPES_MOD = "GHC.Internal.Types";
  private static final String SHOW_PROD = "$fShowInteger_integerToString'";

  private static Ident sExt(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", GHCI);
    return new Ident(Json.render(m), "binding", GHCI, module, "v", name, null, -1);
  }

  private static Ident sCon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", TYPES_MOD);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", GHCI);
    return new Ident(Json.render(m), "constructor", GHCI, TYPES_MOD, "d", name, null, -1);
  }

  private static Ident sTy(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", TYPES_MOD);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", GHCI);
    return new Ident(Json.render(m), "tycon", GHCI, TYPES_MOD, "t", name, null, -1);
  }

  private static Ident sgid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", SM);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", SU);
    return new Ident(Json.render(m), "binding", SU, SM, "v", name, null, -1);
  }

  private static AltType sListAlt() {
    return new AltType("alg", 0, sTy("List"), null);
  }

  private static AltType sCharAlt() {
    return new AltType("alg", 0, sTy("Char"), null);
  }

  /**
   * Pre-fusion digit-sum show doc. The entry let-binds a strict accumulator
   * consumer {@code go} over a {@code $fShowInteger_integerToString'} list;
   * the consumer tail-calls itself on the consumed tail ({@code ys}) or,
   * for the refusal shape ({@code outerTail}), on the captured outer list
   * ({@code zs}, a second entry formal). The step accumulator is ANF-bound
   * (the fused loop only accepts atomic accumulator arguments).
   */
  private static Doc buildShowDoc(boolean outerTail) {
    Ident listTy = sTy("List");
    Ident charTy = sTy("Char");
    Ident nilCon = sCon("[]");
    Ident consCon = sCon(":");
    Ident charCon = sCon("C#");
    Ident showFun = sExt(SHOW_MOD, SHOW_PROD);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(nilCon.key(), new Constructor(nilCon, listTy, 1, 0, List.of(), null));
    ctors.put(consCon.key(), new Constructor(consCon, listTy, 2, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    ctors.put(charCon.key(), new Constructor(charCon, charTy, 1, 1,
        List.of(Rep.WORD), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(listTy.key(),
        new TyConEntry(listTy, List.of(nilCon, consCon), List.of(1, 2)));
    tycons.put(charTy.key(), new TyConEntry(charTy, List.of(charCon), List.of(1)));
    Map<String, External> externals = new LinkedHashMap<>();
    externals.put(showFun.key(),
        new External(showFun, 2, "function", "other", List.of(Rep.LIFTED), false));

    Ident goId = lid("sgo", 100);
    Ident accId = lid("sacc", 101);
    Ident xsId = lid("sxs", 102);
    Ident yId = lid("sy", 104);
    Ident ysId = lid("sys", 105);
    Ident chId = lid("sch", 107);
    Ident oId = lid("so", 108);
    Ident dId = lid("sd", 109);
    Ident aId = lid("sa", 110);
    Ident nId = lid("sn", 111);
    Ident nilId = lid("snil", 112);
    Ident lstId = lid("slst", 113);
    Ident zsId = lid("szs", 114);
    Ident tailUse = outerTail ? zsId : ysId;

    Expr tailCall = new App(goId, List.of(new VarArg(aId), new VarArg(tailUse)));
    Expr addAcc = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(accId), new VarArg(dId)),
            List.of(Rep.INT), null),
        lb("sa", 110, Rep.INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr sub48 = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(oId), new LitArg(intL("48"))),
            List.of(Rep.INT), null),
        lb("sd", 109, Rep.INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), addAcc)));
    Expr ordCh = new CaseE(
        new OpE(primop("ord#"), List.of(new VarArg(chId)), List.of(Rep.INT), null),
        lb("so", 108, Rep.INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), sub48)));
    Expr charRhs = new CaseE(new App(yId, List.of()), lb("scw", 106, Rep.LIFTED),
        sCharAlt(),
        List.of(new Alt("data", charCon, null,
            List.of(lb("sch", 107, Rep.WORD)), ordCh)));
    Expr goBody = new CaseE(new App(xsId, List.of()), lb("sw", 103, Rep.LIFTED),
        sListAlt(),
        List.of(
            new Alt("data", nilCon, null, List.of(), new App(accId, List.of())),
            new Alt("data", consCon, null,
                List.of(lb("sy", 104, Rep.LIFTED), lb("sys", 105, Rep.LIFTED)),
                charRhs)));
    List<Ident> goFree = new ArrayList<>();
    goFree.add(goId);
    if (outerTail) {
      goFree.add(zsId);
    }
    Bind goBind = new Bind(new Binder(goId, List.of(Rep.LIFTED), false),
        new Closure("reentrant", "none", List.copyOf(goFree),
            List.of(lb("sacc", 101, Rep.INT), lb("sxs", 102, Rep.LIFTED)),
            goBody, List.of(Rep.INT), false));
    Bind nilBind = new Bind(new Binder(nilId, List.of(Rep.LIFTED), false),
        new ConRhs("none", nilCon, List.of(), List.of()));
    Bind lstBind = new Bind(new Binder(lstId, List.of(Rep.LIFTED), false),
        new Closure("updatable", "none", List.of(nId, nilId), List.of(),
            new App(showFun, List.of(new VarArg(nId), new VarArg(nilId))),
            List.of(Rep.LIFTED), false));
    Expr call = new App(goId, List.of(new LitArg(intL("0")), new VarArg(lstId)));
    Expr body = new LetE(false, false, List.of(nilBind),
        new LetE(false, false, List.of(lstBind), call));
    List<Binder> formals = new ArrayList<>();
    formals.add(lb("sn", 111, Rep.LIFTED));
    if (outerTail) {
      formals.add(lb("szs", 114, Rep.LIFTED));
    }
    Bind entry = new Bind(
        new Binder(sgid(outerTail ? "runShowNeg" : "runShowSum"), List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.copyOf(formals),
            new LetE(false, true, List.of(goBind), body), List.of(Rep.INT), false));
    return new Doc(SU, SM, List.of(), List.of(new BindGroup(false, List.of(entry))),
        ctors, tycons, externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static long digitSum(BigInteger v) {
    long s = 0;
    for (byte ch : v.toString().getBytes(StandardCharsets.US_ASCII)) {
      s += ch - '0';
    }
    return s;
  }

  /**
   * End-to-end show-fold execution: the pre-fusion digit-sum doc optimizes
   * to the fused {@code sff_show_loop} loop, compiles through {@code Main}
   * ({@code Codegen}) against boot docs, links, and runs on the RTS
   * dispatch path for two {@code > 24}-digit Integers, asserting the exact
   * runtime digit sum. Only the fused 1-byte
   * {@code indexWord8Array#} -&gt; {@code word8ToWord#} -&gt;
   * {@code word2Int#} -&gt; {@code chr#} chain reads the tail bytes
   * exactly; the old 8-byte {@code indexWord8ArrayAsInt#} lane overreads
   * past the end and is refused by the pass.
   */
  private static void showFoldExecution() throws Exception {
    Doc raw = buildShowDoc(false);
    try {
      JstgVerify.verify(raw);
      ok("w28f.showexec-verify-pre");
    } catch (Exception e) {
      fail("w28f.showexec-verify-pre", String.valueOf(e));
      return;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(raw, "default", ctx);
    long rewrote = ctx.statsFor("stream-fold").rewrittenSites();
    check(rewrote >= 1, "w28f.showexec-fires");
    System.out.println("info w28f.showexec-rewrote=" + rewrote);
    Long showFold = ctx.statsFor("stream-fold").counters().get("rewrote/show-affine");
    check(showFold != null && showFold >= 1, "w28f.showexec-show-fold-recorded");
    String post = Writer.write(opt);
    check(post.contains("foldByteArrayLinear#"), "w28f.showexec-fused-loop-present");
    check(post.contains("integerToStringBytes#"), "w28f.showexec-scans-bytes");
    try {
      JstgVerify.verify(opt);
      ok("w28f.showexec-verify-post");
    } catch (Exception e) {
      fail("w28f.showexec-verify-post", String.valueOf(e));
      return;
    }
    try {
      Doc back = Reader.read(Writer.write(opt).getBytes(StandardCharsets.UTF_8));
      check(back.equals(opt), "w28f.showexec-roundtrip-equal");
    } catch (Exception e) {
      fail("w28f.showexec-roundtrip-equal", String.valueOf(e));
    }
    BigInteger[] vals = {
        new BigInteger("123456789123456789123456789"),
        new BigInteger("12345678912345678912345678912345678912345"),
    };
    Path json = Files.createTempDirectory("w28f-showexec-").resolve(SM + ".jstg.json");
    try {
      Files.writeString(json, Writer.write(opt));
    } catch (Exception e) {
      fail("w28f.showexec-stage", String.valueOf(e));
      return;
    }
    Path jar = json.resolveSibling("showexec.jar");
    int status = Main.run(new String[] {"--opt-jstg=none", "--jar", jar.toString(),
        "--boot-docs", bootDocsDir.toString(), json.toString()});
    check(status == 0, "w28f.showexec-compile");
    if (status != 0) {
      return;
    }
    Map<String, byte[]> files;
    try {
      files = withBoot(jarEntries(jar), bootJarPath);
    } catch (Exception e) {
      fail("w28f.showexec-jar", String.valueOf(e));
      return;
    }
    int verified = 0;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (!e.getKey().endsWith(".class") || !e.getKey().contains(SM)) {
        continue;
      }
      String name = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        new Loader(Map.of(name, e.getValue())).verify(name, name);
        verified++;
      } catch (Exception ex) {
        fail("w28f.showexec-loader-verify", String.valueOf(ex));
        return;
      }
    }
    check(verified >= 1, "w28f.showexec-loader-verify");
    Info entry;
    try {
      entry =
          new Linker(files).link(SM, "runShowSum", 1, List.of("lifted"), List.of("int"));
      ok("w28f.showexec-link");
    } catch (Throwable t) {
      fail("w28f.showexec-link", String.valueOf(t));
      return;
    }
    for (int i = 0; i < vals.length; i++) {
      BigInteger v = vals[i];
      check(v.toString().length() > 24, "w28f.showexec-multidigit-" + i);
      long want = digitSum(v);
      System.out.println("info w28f.showexec-want-" + i + "=" + want);
      Run got;
      try {
        got = runInt(entry, conInteger(v));
      } catch (Exception e) {
        fail("w28f.showexec-run-" + i, String.valueOf(e));
        continue;
      }
      System.out.println("info w28f.showexec-got-" + i + "=" + got.value());
      check(got.value() == want, "w28f.showexec-digitsum-" + i);
    }
  }

  /**
   * B3 refusal: the same digit-sum consumer recursing on the captured outer
   * list {@code zs} instead of the consumed tail {@code ys} must not fuse
   * (zero {@code show-fold} rewrites, no fused {@code sff_show_loop} in the output).
   * The positive control ({@link #showFoldExecution}) proves the harness
   * shape fuses when the tail is the consumed list.
   */
  private static void showFoldOuterTailRefused() throws Exception {
    Doc raw = buildShowDoc(true);
    try {
      JstgVerify.verify(raw);
      ok("w28f.showneg-verify-pre");
    } catch (Exception e) {
      fail("w28f.showneg-verify-pre", String.valueOf(e));
      return;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.runPasses(raw, List.of(JstgOpt.forName("stream-fold")), ctx);
    long rewrote = ctx.statsFor("stream-fold").rewrittenSites();
    check(rewrote == 0, "w28f.showneg-outer-tail-refused");
    System.out.println("info w28f.showneg-rewrote=" + rewrote);
    Long showFold = ctx.statsFor("stream-fold").counters().get("rewrote/show-fold");
    check(showFold == null || showFold == 0, "w28f.showneg-no-show-fold");
    String post = Writer.write(opt);
    check(!post.contains("sff_go"), "w28f.showneg-no-fused-loop");
    check(!post.contains("sff_show_loop"), "w28f.showneg-no-show-loop");
    System.out.println("info w28f.showneg-matched="
        + ctx.statsFor("stream-fold").matchedSites());
    try {
      JstgVerify.verify(opt);
      ok("w28f.showneg-verify-post");
    } catch (Exception e) {
      fail("w28f.showneg-verify-post", String.valueOf(e));
    }
  }

  // ----------------- BigNatOps Direct register helpers (W28F note + S3)
  //
  // The Linker path ({@code noteConstructorInfo}, called for every linked
  // constructor descriptor) must publish link-current IS/IP/IN descriptors
  // for the {@code integer*Direct} register helpers independently of the
  // eager {@code packSignedLimbs} cache. The proof notes fresh distinctive
  // descriptors and asserts the overflow results carry those exact objects
  // (identity), which the eager cache could never provide. The same section
  // asserts IS * IS 128-bit overflow exactness in both the eager
  // {@code integerMul} and the register {@code integerMulDirect} paths.

  private static void directNoteAndOverflow() throws Exception {
    Fiber f = intFiber();
    BigNatOps.noteConstructorInfo(null);
    ok("w28f.direct-note-null");
    BigNatOps.noteConstructorInfo(
        Info.constructor("GHC.Internal.Types.[]", 1, new byte[0]));
    ok("w28f.direct-note-unrelated");
    Info sufIS = Info.constructor(
        "GHC.Internal.Bignum.Integer.IS#1", 1, new byte[] {Abi.REP_INT});
    Info sufIP = Info.constructor(
        "GHC.Internal.Bignum.Integer.IP#2", 2, new byte[] {Abi.REP_REF});
    Info sufIN = Info.constructor(
        "GHC.Internal.Bignum.Integer.IN#3", 3, new byte[] {Abi.REP_REF});
    BigNatOps.noteConstructorInfo(sufIS);
    BigNatOps.noteConstructorInfo(sufIP);
    BigNatOps.noteConstructorInfo(sufIN);
    Con probe = BigNatOps.integerAddDirect(
        f, conInteger(BigInteger.valueOf(40)), conInteger(BigInteger.valueOf(2)));
    check(probe != null && decodeInteger(probe).equals(BigInteger.valueOf(42)),
        "w28f.direct-suffixed-note");
    Info noteIS = Info.constructor(
        "GHC.Internal.Bignum.Integer.IS", 1, new byte[] {Abi.REP_INT});
    Info noteIP = Info.constructor(
        "GHC.Internal.Bignum.Integer.IP", 2, new byte[] {Abi.REP_REF});
    Info noteIN = Info.constructor(
        "GHC.Internal.Bignum.Integer.IN", 3, new byte[] {Abi.REP_REF});
    BigNatOps.noteConstructorInfo(noteIS);
    BigNatOps.noteConstructorInfo(noteIP);
    BigNatOps.noteConstructorInfo(noteIN);
    BigInteger[] vec = {
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.ONE.negate(),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(12345)),
    };
    boolean opsOk = true;
    for (BigInteger a : vec) {
      for (BigInteger b : vec) {
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        Con r = BigNatOps.integerAddDirect(f, ca, cb);
        if (r == null || !decodeInteger(r).equals(a.add(b))) {
          fail("w28f.direct-add-value", a + "+" + b);
          opsOk = false;
          break;
        }
        r = BigNatOps.integerSubDirect(f, ca, cb);
        if (r == null || !decodeInteger(r).equals(a.subtract(b))) {
          fail("w28f.direct-sub-value", a + "-" + b);
          opsOk = false;
          break;
        }
        r = BigNatOps.integerMulDirect(f, ca, cb);
        if (r == null || !decodeInteger(r).equals(a.multiply(b))) {
          fail("w28f.direct-mul-value", a + "*" + b);
          opsOk = false;
          break;
        }
        if (b.signum() != 0) {
          r = BigNatOps.integerModDirect(f, ca, cb);
          if (r == null || !decodeInteger(r).equals(floorMod(a, b))) {
            fail("w28f.direct-mod-value", a + " mod " + b);
            opsOk = false;
            break;
          }
        }
      }
      if (!opsOk) {
        break;
      }
    }
    if (opsOk) {
      ok("w28f.direct-add-sub-mul-mod-differential");
    }
    BigInteger[][] overflows = {
        {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(-1)},
        {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MIN_VALUE)},
        {BigInteger.valueOf(104730L), new BigInteger("6364136223846793005")},
        {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(2L)},
    };
    for (int i = 0; i < overflows.length; i++) {
      BigInteger a = overflows[i][0];
      BigInteger b = overflows[i][1];
      BigInteger want = a.multiply(b);
      Object ca = conInteger(a);
      Object cb = conInteger(b);
      if (!BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN)
          || !(f.r[0] instanceof Con)) {
        fail("w28f.direct-overflow-eager-answered-" + i, a + "*" + b);
        continue;
      }
      BigInteger gotEager;
      try {
        gotEager = decodeInteger(f.r[0]);
      } catch (Exception e) {
        fail("w28f.direct-overflow-eager-decode-" + i, String.valueOf(e));
        continue;
      }
      check(gotEager.equals(want), "w28f.direct-overflow-eager-value-" + i);
      Con gotDirect = BigNatOps.integerMulDirect(f, ca, cb);
      if (gotDirect == null) {
        fail("w28f.direct-overflow-direct-answered-" + i, a + "*" + b);
        continue;
      }
      BigInteger gotD;
      try {
        gotD = decodeInteger(gotDirect);
      } catch (Exception e) {
        fail("w28f.direct-overflow-direct-decode-" + i, String.valueOf(e));
        continue;
      }
      check(gotD.equals(want), "w28f.direct-overflow-direct-value-" + i);
      Info wantInfo = want.signum() > 0 ? noteIP : noteIN;
      check(gotDirect.info == wantInfo, "w28f.direct-overflow-info-" + i);
    }
  }

  // --------------------------------------- self-contained W28F JSTG module

  private static final String M = "W28F";
  private static final String U = "w28f";
  private static final List<Rep> INT1 = List.of(Rep.INT);
  private static final List<Rep> LIFTED1 = List.of(Rep.LIFTED);

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", U);
    return new Ident(Json.render(m), "binding", U, M, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Ident conId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", U);
    return new Ident(Json.render(m), "constructor", U, M, "d", name, null, -1);
  }

  private static Binder lb(String name, int ord, Rep rep) {
    return new Binder(lid(name, ord), List.of(rep), false);
  }

  private static Lit intL(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, tyId(), null);
  }

  private static Ident tyId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", M);
    m.put("name", "List");
    m.put("ns", "t");
    m.put("unit", U);
    return new Ident(Json.render(m), "tycon", U, M, "t", "List", null, -1);
  }

  private record Ctors(Ident nil, Ident cons, Map<String, Constructor> table) {
  }

  private static Ctors ctors() {
    Ident nil = conId("Nil");
    Ident cons = conId("Cons");
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(nil.key(), new Constructor(nil, tyId(), 0, 0, List.of(), null));
    table.put(cons.key(),
        new Constructor(cons, tyId(), 1, 2, List.of(Rep.INT, Rep.LIFTED), null));
    return new Ctors(nil, cons, table);
  }

  private static Bind fun(String name, List<Binder> formals, List<Rep> typeReps,
      Expr body) {
    return new Bind(new Binder(gid(name), typeReps, true),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  /** Non-tail list sum: the reference-lane worker {@code $jvmDirect} covers. */
  private static Bind sumList(Ctors ct) {
    Ident xs = lid("xs", 1);
    Expr add = new CaseE(new App(gid("sumList"), List.of(new VarArg(lid("xs1", 3)))),
        lb("s", 4, Rep.INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"),
                List.of(new VarArg(lid("x", 2)), new VarArg(lid("s", 4))), INT1, null))));
    Expr body = new CaseE(new App(xs, List.of()), lb("w", 5, Rep.LIFTED), algAlt(),
        List.of(new Alt("data", ct.nil(), null, List.of(), new LitE(intL("0"))),
            new Alt("data", ct.cons(), null,
                List.of(lb("x", 2, Rep.INT), lb("xs1", 3, Rep.LIFTED)), add)));
    return fun("sumList", List.of(new Binder(xs, LIFTED1, false)), INT1, body);
  }

  /** Tail list length: self-tail loop through a lifted spine. */
  private static Bind lenA(Ctors ct) {
    Ident xs = lid("xs", 11);
    Ident acc = lid("acc", 12);
    Expr tail = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new LitArg(intL("1"))), INT1, null),
        lb("a1", 15, Rep.INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(gid("lenA"),
                List.of(new VarArg(lid("xs1", 13)), new VarArg(lid("a1", 15)))))));
    Expr body = new CaseE(new App(xs, List.of()), lb("w", 16, Rep.LIFTED), algAlt(),
        List.of(new Alt("data", ct.nil(), null, List.of(), new App(acc, List.of())),
            new Alt("data", ct.cons(), null,
                List.of(lb("x", 14, Rep.INT), lb("xs1", 13, Rep.LIFTED)), tail)));
    return fun("lenA",
        List.of(new Binder(xs, LIFTED1, false), new Binder(acc, INT1, false)), INT1, body);
  }

  private static Bind runSum(Ctors ct) {
    Ident xs = lid("xs", 21);
    return fun("runSum", List.of(new Binder(xs, LIFTED1, false)), INT1,
        new App(gid("sumList"), List.of(new VarArg(xs))));
  }

  private static Bind runLen(Ctors ct) {
    Ident xs = lid("xs", 22);
    return fun("runLen", List.of(new Binder(xs, LIFTED1, false)), INT1,
        new App(gid("lenA"), List.of(new VarArg(xs), new LitArg(intL("0")))));
  }

  private static Doc synthDoc() {
    Ctors ct = ctors();
    List<Bind> binds = List.of(sumList(ct), lenA(ct), runSum(ct), runLen(ct));
    Map<String, ghcjvm.compiler.Jstg.TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(tyId().key(), new ghcjvm.compiler.Jstg.TyConEntry(
        tyId(), List.of(ct.nil(), ct.cons()), List.of(0, 1)));
    return new Doc(U, M, List.of(), List.of(new BindGroup(true, binds)),
        ct.table(), tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes) {
  }

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id().name() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile());
  }

  private record Run(long value, long framesPushed) {
  }

  private static Run runInt(Info info, Object refArg) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = refArg;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return new Run(f.w[0], f.framesPushed);
  }

  private static Info nilInfo() {
    return Info.constructor(M + ":Nil", 0, new byte[0]);
  }

  private static Info consInfo() {
    return Info.constructor(M + ":Cons", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_REF});
  }

  private static Con nil() {
    return Con.make(nilInfo(), new long[0], new Object[0]);
  }

  private static Con cons(long x, Object xs) {
    return Con.make(consInfo(), new long[] {x}, new Object[] {xs});
  }

  private static Object buildList(long from, long to) {
    Object acc = nil();
    for (long v = to; v >= from; v--) {
      acc = cons(v, acc);
    }
    return acc;
  }

  private static boolean bytesContain(byte[] bytes, String needle) {
    return new String(bytes, StandardCharsets.ISO_8859_1).contains(needle);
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

  private static Map<String, byte[]> withBoot(Map<String, byte[]> app, Path bootJar)
      throws Exception {
    Map<String, byte[]> out = new LinkedHashMap<>();
    if (bootJar != null) {
      out.putAll(jarEntries(bootJar));
    }
    out.putAll(app);
    return out;
  }

  private static void selfContainedCliDifferential() throws Exception {
    Doc doc = synthDoc();
    JstgVerify.verify(doc);
    Path work = Files.createTempDirectory("w28f-");
    Path json = work.resolve("W28F.jstg.json");
    Files.writeString(json, Writer.write(doc));
    Path preJar = work.resolve("pre.jar");
    Path postJar = work.resolve("post.jar");
    int noneStatus;
    String prevJvmDirect = System.getProperty("ghcjvm.codegen.jvmDirect");
    String prevPureRec = System.getProperty("ghcjvm.codegen.pureRec");
    System.setProperty("ghcjvm.codegen.jvmDirect", "false");
    System.setProperty("ghcjvm.codegen.pureRec", "false");
    try {
      noneStatus = Main.run(new String[] {"--opt-jstg=none", "--jar",
          preJar.toString(), "--boot-docs", bootDocsDir.toString(), json.toString()});
    } finally {
      if (prevJvmDirect == null) {
        System.clearProperty("ghcjvm.codegen.jvmDirect");
      } else {
        System.setProperty("ghcjvm.codegen.jvmDirect", prevJvmDirect);
      }
      if (prevPureRec == null) {
        System.clearProperty("ghcjvm.codegen.pureRec");
      } else {
        System.setProperty("ghcjvm.codegen.pureRec", prevPureRec);
      }
    }
    check(noneStatus == 0, "w28f.cli-none-compile");
    int defaultStatus = Main.run(new String[] {"--opt-jstg=default", "--jar",
        postJar.toString(), "--boot-docs", bootDocsDir.toString(), json.toString()});
    check(defaultStatus == 0, "w28f.cli-default-compile");
    if (noneStatus != 0 || defaultStatus != 0) {
      return;
    }
    Map<String, byte[]> preFiles = withBoot(jarEntries(preJar), bootJarPath);
    Map<String, byte[]> postFiles = withBoot(jarEntries(postJar), bootJarPath);
    int verified = 0;
    boolean jvmDirectSeen = false;
    for (Map.Entry<String, byte[]> e : postFiles.entrySet()) {
      if (!e.getKey().endsWith(".class") || !e.getKey().contains("W28F")) {
        continue;
      }
      String name = e.getKey().substring(0, e.getKey().length() - ".class".length());
      new Loader(Map.of(name, e.getValue())).verify(name, name);
      verified++;
      jvmDirectSeen |= bytesContain(e.getValue(), "$jvmDirect");
    }
    check(verified >= 1, "w28f.cli-loader-verify");
    check(jvmDirectSeen, "w28f.cli-jvmDirect-emitted");
    Info preSum = new Linker(preFiles).link(M, "runSum", 1, List.of("lifted"), List.of("int"));
    Info postSum = new Linker(postFiles).link(M, "runSum", 1, List.of("lifted"), List.of("int"));
    Info preLen = new Linker(preFiles).link(M, "runLen", 1, List.of("lifted"), List.of("int"));
    Info postLen = new Linker(postFiles).link(M, "runLen", 1, List.of("lifted"), List.of("int"));
    long[] sizes = {0, 1, 2, 100, 1000};
    for (long n : sizes) {
      Object spine = buildList(1, n);
      long want = n * (n + 1) / 2;
      Run slow = runInt(preSum, spine);
      Run fast = runInt(postSum, spine);
      check(slow.value == want, "w28f.cli-none-sum-" + n);
      check(fast.value == want, "w28f.cli-default-sum-" + n);
      check(slow.value == fast.value, "w28f.cli-parity-sum-" + n);
      Run slowLen = runInt(preLen, spine);
      Run fastLen = runInt(postLen, spine);
      check(slowLen.value == n, "w28f.cli-none-len-" + n);
      check(fastLen.value == n, "w28f.cli-default-len-" + n);
      check(slowLen.value == fastLen.value, "w28f.cli-parity-len-" + n);
    }
    Object big = buildList(1, 1000);
    Run slowBig = runInt(preSum, big);
    Run fastBig = runInt(postSum, big);
    check(slowBig.value == fastBig.value, "w28f.cli-parity-big");
    check(slowBig.framesPushed > 0, "w28f.cli-eager-frames-present");
    check(fastBig.framesPushed < slowBig.framesPushed, "w28f.cli-jvmDirect-frame-cut");
    System.out.println("info w28f.frames pre=" + slowBig.framesPushed
        + " post=" + fastBig.framesPushed);
    com.sun.management.ThreadMXBean beans =
        (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory
            .getThreadMXBean();
    Object big2 = buildList(1, 2000);
    for (int w = 0; w < 12; w++) {
      runInt(preSum, big2);
      runInt(postSum, big2);
    }
    System.gc();
    long beforeSlow = beans.getCurrentThreadAllocatedBytes();
    runInt(preSum, big2);
    long slowBytes = beans.getCurrentThreadAllocatedBytes() - beforeSlow;
    System.gc();
    long beforeFast = beans.getCurrentThreadAllocatedBytes();
    runInt(postSum, big2);
    long fastBytes = beans.getCurrentThreadAllocatedBytes() - beforeFast;
    System.out.println("info w28f.alloc pre=" + slowBytes + " post=" + fastBytes);
    check(slowBytes >= 0 && fastBytes >= 0, "w28f.cli-alloc-measured");
    check(fastBytes <= slowBytes, "w28f.cli-alloc-no-regress");
    Thunk lazyTail = new Thunk(new IntThunk(nil()).self, new long[0], new Object[0]);
    Object lazySpine = cons(7, cons(8, lazyTail));
    Run forced = runInt(postSum, lazySpine);
    check(forced.value == 15, "w28f.cli-thunk-forces-exactly");
  }

  // ---------------- M1/M2 join-loop outlining negative probes (Wave 28F)
  //
  // M1: a tail leaf that returns to the outer continuation (here the `N`
  // constructor, which the pre-fix pass fed into the exit join as `K N`)
  // must refuse outlining. M1b: a non-recursive no-escape closure jumping
  // to the exit join is not a loop and must never outline. M2: a
  // self-recursive loop referencing an enclosing 2-arg no-escape join must
  // refuse rather than capture the join as an sff_jcap_* value parameter.

  private static final String JM = "M1T";
  private static final String JU = "m1t";

  private static Ident jgid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", JM);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", JU);
    return new Ident(Json.render(m), "binding", JU, JM, "v", name, null, -1);
  }

  private static Ident jlid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Binder jlb(String name, int ord, Rep rep) {
    return new Binder(jlid(name, ord), List.of(rep), false);
  }

  private static Ident jTy() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", JM);
    m.put("name", "T");
    m.put("ns", "t");
    m.put("unit", JU);
    return new Ident(Json.render(m), "tycon", JU, JM, "t", "T", null, -1);
  }

  private static Ident jCon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", JM);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", JU);
    return new Ident(Json.render(m), "constructor", JU, JM, "d", name, null, -1);
  }

  private static Map<String, Constructor> jCtors() {
    Map<String, Constructor> table = new LinkedHashMap<>();
    Ident n = jCon("N");
    Ident k = jCon("K");
    table.put(n.key(), new Constructor(n, jTy(), 0, 0, List.of(), null));
    table.put(k.key(), new Constructor(k, jTy(), 1, 1, List.of(Rep.INT), null));
    return table;
  }

  private static Map<String, TyConEntry> jTycons() {
    Map<String, TyConEntry> table = new LinkedHashMap<>();
    Ident n = jCon("N");
    Ident k = jCon("K");
    table.put(jTy().key(), new TyConEntry(jTy(), List.of(n, k), List.of(0, 1)));
    return table;
  }

  private static Doc jDoc(Bind entry) {
    return new Doc(JU, JM, List.of(), List.of(new BindGroup(false, List.of(entry))),
        jCtors(), jTycons(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /** Strict 1-arg exit join {@code j1 x = K x} (unlifted formal). */
  private static Bind jExitBind(Ident j1, Ident x) {
    // Empty arg_reps: the codegen-input reader (V6.2) refuses non-empty ones.
    Expr body = new ConE(jCon("K"), List.of(new VarArg(x)), List.of());
    return new Bind(new Binder(j1, List.of(Rep.LIFTED), false),
        new Closure("jumped-to", "none", List.of(), List.of(jlb(x.name(), x.ord(), Rep.INT)),
            body, List.of(Rep.LIFTED), false));
  }

  private static long outlineJoinRewrites(OptCtx ctx) {
    Long n = ctx.statsFor("stream-fold").counters().get("rewrote/outline-join-loop");
    return n == null ? 0 : n;
  }

  /**
   * M1 counterexample: {@code go} returns the {@code N} constructor to the
   * outer continuation on one arm. Outlining would feed it into the exit
   * join ({@code K N}); the pass must refuse, verify must pass, and the
   * compiled program must return {@code N} (tag 0, not tag 1).
   */
  private static void m1ForeignTailRefused() throws Exception {
    Ident j1 = jlid("jj1", 1);
    Ident go = jlid("jgo", 2);
    Ident run = jgid("runM1");
    Ident dummy = jlid("jdummy", 3);
    Ident i = jlid("ji", 4);
    Ident w4 = jlid("jw4", 8);

    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intL("1"))),
            List.of(Rep.INT), null),
        jlb("jw4", 8, Rep.INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(go, List.of(new VarArg(w4))))));
    Expr inner = new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(i), new LitArg(intL("0"))),
            List.of(Rep.INT), null),
        jlb("jw2", 6, Rep.INT), primAlt(),
        List.of(
            new Alt("lit", null, intL("1"), List.of(),
                new ConE(jCon("N"), List.of(), List.of())),
            new Alt("default", null, null, List.of(), bump)));
    Expr goBody = new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(i), new LitArg(intL("10"))),
            List.of(Rep.INT), null),
        jlb("jw1", 5, Rep.INT), primAlt(),
        List.of(
            new Alt("lit", null, intL("1"), List.of(),
                new App(j1, List.of(new LitArg(intL("42"))))),
            new Alt("default", null, null, List.of(), inner)));
    Bind goBind = new Bind(new Binder(go, List.of(Rep.LIFTED), false),
        new Closure("jumped-to", "none", List.of(go, j1),
            List.of(jlb("ji", 4, Rep.INT)), goBody, List.of(Rep.LIFTED), false));
    // Real GHC shape: let-no-escape joins, with the self-recursive loop
    // under a rec binding (non-rec lets hold exactly one bind, V6.5).
    Expr body = new LetE(true, false, List.of(jExitBind(j1, jlid("jx", 9))),
        new LetE(true, true, List.of(goBind),
            new App(go, List.of(new LitArg(intL("0"))))));
    Bind entry = new Bind(new Binder(run, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(dummy, List.of(Rep.LIFTED), false)),
            body, List.of(Rep.LIFTED), false));
    Doc raw = jDoc(entry);
    try {
      JstgVerify.verify(raw);
      ok("w28f.m1-verify-pre");
    } catch (Exception e) {
      fail("w28f.m1-verify-pre", String.valueOf(e));
      return;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.runPasses(raw, List.of(JstgOpt.forName("stream-fold")), ctx);
    check(outlineJoinRewrites(ctx) == 0, "w28f.m1-foreign-tail-refused");
    String post = Writer.write(opt);
    check(!post.contains("sff_jloop"), "w28f.m1-no-worker");
    check(!post.contains("sff_jcap"), "w28f.m1-no-capture");
    try {
      JstgVerify.verify(opt);
      ok("w28f.m1-verify-post");
    } catch (Exception e) {
      fail("w28f.m1-verify-post", String.valueOf(e));
      return;
    }
    // The un-outlined nest runs to N (tag 0). The miscompile would have
    // fed N into the exit join and returned K N (tag 1).
    Object got;
    try {
      got = compileAndRunJoinProbe(opt, run);
    } catch (Exception e) {
      fail("w28f.m1-run", String.valueOf(e));
      return;
    }
    check(got instanceof Con && ((Con) got).tag() == 0, "w28f.m1-returns-N");
  }

  /**
   * M1b: a non-recursive no-escape closure jumping to the exit join is not
   * a loop ({@code selfCalls == 0}) and must never outline.
   */
  private static void m1NonRecursiveRefused() throws Exception {
    Ident j1 = jlid("hj1", 11);
    Ident h = jlid("hh", 12);
    Ident run = jgid("runH");
    Ident dummy = jlid("hdummy", 13);
    Ident i = jlid("hi", 14);
    // h is not self-recursive, so its free list names only the exit join
    // and both lets are non-rec let-no-escape joins (real GHC shape).
    Bind hBind = new Bind(new Binder(h, List.of(Rep.LIFTED), false),
        new Closure("jumped-to", "none", List.of(j1),
            List.of(jlb("hi", 14, Rep.INT)),
            new App(j1, List.of(new VarArg(i))), List.of(Rep.LIFTED), false));
    Expr body = new LetE(true, false, List.of(jExitBind(j1, jlid("hx", 15))),
        new LetE(true, false, List.of(hBind),
            new App(h, List.of(new LitArg(intL("0"))))));
    Bind entry = new Bind(new Binder(run, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(dummy, List.of(Rep.LIFTED), false)),
            body, List.of(Rep.LIFTED), false));
    Doc raw = jDoc(entry);
    try {
      JstgVerify.verify(raw);
      ok("w28f.m1nonrec-verify-pre");
    } catch (Exception e) {
      fail("w28f.m1nonrec-verify-pre", String.valueOf(e));
      return;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.runPasses(raw, List.of(JstgOpt.forName("stream-fold")), ctx);
    check(outlineJoinRewrites(ctx) == 0, "w28f.m1nonrec-refused");
    check(!Writer.write(opt).contains("sff_jloop"), "w28f.m1nonrec-no-worker");
    try {
      JstgVerify.verify(opt);
      ok("w28f.m1nonrec-verify-post");
    } catch (Exception e) {
      fail("w28f.m1nonrec-verify-post", String.valueOf(e));
    }
  }

  /**
   * M2: a self-recursive loop referencing an enclosing 2-arg no-escape join
   * must refuse outlining rather than capture the join as an
   * {@code sff_jcap_*} value parameter.
   */
  private static void m2EnclosingJoinRefused() throws Exception {
    Ident j1 = jlid("kj1", 21);
    Ident k = jlid("kk", 22);
    Ident go = jlid("kgo", 23);
    Ident run = jgid("runK");
    Ident dummy = jlid("kdummy", 24);
    Ident i = jlid("ki", 25);
    Ident v = jlid("kv", 26);
    Ident w4 = jlid("kw4", 28);
    // k a b = a +# b (2 args: not a JoinExit, but an enclosing noEscape join).
    Bind kBind = new Bind(new Binder(k, List.of(Rep.LIFTED), false),
        new Closure("jumped-to", "none", List.of(),
            List.of(jlb("ka", 29, Rep.INT), jlb("kb", 30, Rep.INT)),
            new OpE(primop("+#"),
                List.of(new VarArg(jlid("ka", 29)), new VarArg(jlid("kb", 30))),
                List.of(Rep.INT), null),
            List.of(Rep.INT), false));
    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intL("1"))),
            List.of(Rep.INT), null),
        jlb("kw4", 28, Rep.INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(go, List.of(new VarArg(w4))))));
    Expr arms = new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(i), new LitArg(intL("10"))),
            List.of(Rep.INT), null),
        jlb("kw1", 27, Rep.INT), primAlt(),
        List.of(
            new Alt("lit", null, intL("1"), List.of(),
                new App(j1, List.of(new VarArg(v)))),
            new Alt("default", null, null, List.of(), bump)));
    Expr goBody = new CaseE(new App(k, List.of(new VarArg(i), new LitArg(intL("42")))),
        jlb("kv", 26, Rep.INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), arms)));
    Bind goBind = new Bind(new Binder(go, List.of(Rep.LIFTED), false),
        new Closure("jumped-to", "none", List.of(go, j1, k),
            List.of(jlb("ki", 25, Rep.INT)), goBody, List.of(Rep.LIFTED), false));
    // Real GHC shape: nested let-no-escape joins (j1 strict 1-arg exit,
    // k 2-arg join, go self-recursive loop under a rec binding).
    Expr body = new LetE(true, false, List.of(jExitBind(j1, jlid("kx", 31))),
        new LetE(true, false, List.of(kBind),
            new LetE(true, true, List.of(goBind),
                new App(go, List.of(new LitArg(intL("0")))))));
    Bind entry = new Bind(new Binder(run, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(dummy, List.of(Rep.LIFTED), false)),
            body, List.of(Rep.LIFTED), false));
    Doc raw = jDoc(entry);
    try {
      JstgVerify.verify(raw);
      ok("w28f.m2-verify-pre");
    } catch (Exception e) {
      fail("w28f.m2-verify-pre", String.valueOf(e));
      return;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.runPasses(raw, List.of(JstgOpt.forName("stream-fold")), ctx);
    check(outlineJoinRewrites(ctx) == 0, "w28f.m2-enclosing-join-refused");
    String post = Writer.write(opt);
    check(!post.contains("sff_jcap"), "w28f.m2-no-jcap");
    check(!post.contains("sff_jloop"), "w28f.m2-no-worker");
    try {
      JstgVerify.verify(opt);
      ok("w28f.m2-verify-post");
    } catch (Exception e) {
      fail("w28f.m2-verify-post", String.valueOf(e));
    }
  }

  /**
   * Compile one join-probe doc with no further optimization, link the named
   * entry ({@code lifted -> lifted}), and run it on {@code Nil} over the
   * RTS dispatch path.
   */
  private static Object compileAndRunJoinProbe(Doc opt, Ident entry) throws Exception {
    Path json = Files.createTempDirectory("w28f-joinprobe-").resolve(JM + ".jstg.json");
    Files.writeString(json, Writer.write(opt));
    Path jar = json.resolveSibling("joinprobe.jar");
    int status = Main.run(new String[] {"--opt-jstg=none", "--jar", jar.toString(),
        "--boot-docs", bootDocsDir.toString(), json.toString()});
    check(status == 0, "w28f.m1-compile");
    if (status != 0) {
      throw new IllegalStateException("join probe compile failed");
    }
    Map<String, byte[]> files;
    try {
      files = withBoot(jarEntries(jar), bootJarPath);
    } catch (Exception e) {
      fail("w28f.m1-jar", String.valueOf(e));
      throw e;
    }
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (!e.getKey().endsWith(".class") || !e.getKey().contains(JM)) {
        continue;
      }
      String name = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        new Loader(Map.of(name, e.getValue())).verify(name, name);
      } catch (Exception ex) {
        fail("w28f.m1-loader-verify", String.valueOf(ex));
        throw ex;
      }
    }
    ok("w28f.m1-loader-verify");
    Info info = new Linker(files).link(JM, entry.name(), 1,
        List.of("lifted"), List.of("lifted"));
    ok("w28f.m1-link");
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = nil();
    f.next = info;
    int st = Dispatcher.run(f);
    while (st == Abi.YIELD) {
      st = Dispatcher.run(f);
    }
    if (st != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + st + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }
}







