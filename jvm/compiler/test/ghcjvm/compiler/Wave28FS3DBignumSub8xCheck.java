// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AotWarmupMain;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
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
import java.util.Random;

/**
 * Wave 28F Stage-3D integration: sub-8x bignum show/add/mul/div shapes.
 *
 * <p>Covers the three retained Stage-3D slices (boxed show bytes, tiny-limb
 * direct helpers, guarded-loop unswitching) in one focused Gate-1 check:
 *
 * <ul>
 *   <li>Test 1: {@link BigNatOps#integerToStringBytesBoxed} / {@link ByteArray}
 *   parity over {@code 0}, negatives, every ASCII length {@code 1..33}
 *   (all {@code len & 7} alignments {@code 0..7}), {@code 2^4096 + seed}
 *   (1,234 digits), and an unevaluated {@link Thunk} (length-0 result without
 *   forcing).</li>
 *   <li>Test 2: randomized differential fuzzing (2,000+ cases) of
 *   {@code integerAdd/Sub/Mul/ModDirect} against {@link BigInteger} across
 *   {@code IS(0)}, {@code IS(Long.MIN_VALUE)}, {@code IS(Long.MAX_VALUE)},
 *   1-limb unsigned {@code IP}/{@code IN}, 2-limb {@code IP}/{@code IN}
 *   (including {@code 0xFFFF_FFFF_FFFF_FFFF^2}), 4-limb {@code IP}/{@code IN}
 *   (including carry-out to a 5th limb and borrow), and the 64-limb
 *   modulus.</li>
 *   <li>Test 3: {@link AotWarmupMain#trainBigNatOps} passes cleanly.</li>
 *   <li>Test 4: the opt pipeline ({@link JstgOpt}, the repository's
 *   {@code OptPipeline}) plus the verify lint ({@link JstgVerify}, the
 *   repository's {@code MstgLint}) plus {@code Codegen} (through the
 *   {@link Main} seam) plus {@link Loader#check} on the real
 *   {@code bignum-arith-show} fixture, asserting the
 *   {@code nonzero-int-guard-fold}, {@code lne-single-inline} and
 *   {@code licm-nonzero-int} rewrites all fire, and runtime execution parity
 *   of {@code arithKernel} against the {@link BigInteger} reference for
 *   {@code rounds = 0, 1, 5, 32} (with the {@code rounds = 0} /
 *   {@code modulus = IS 0} case returning {@code 0} without raising, and
 *   {@code rounds = 1} / {@code modulus = IS 0} refusing so STG raises
 *   {@code divZeroError}).</li>
 * </ul>
 */
public final class Wave28FS3DBignumSub8xCheck {
  private Wave28FS3DBignumSub8xCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      long t0 = System.nanoTime();
      resolveInputs();
      showBoxedParity();
      stamp(t0, "show");
      directDifferentialFuzz();
      stamp(t0, "fuzz");
      warmupTrain();
      stamp(t0, "warmup");
      optLintStats();
      stamp(t0, "optlint");
      cliCodegenLoader();
      stamp(t0, "codegen");
      arithKernelParity();
      stamp(t0, "kernel");
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("Wave28FS3DBignumSub8xCheck: "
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
        "info w28f-s3d.time-" + section + "=" + ((System.nanoTime() - t0) / 1_000_000) + "ms");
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

  private static final List<String> HARNESS_CANDIDATES = List.of(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/BenchmarkHarness.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bignum-arith-show/BenchmarkHarness.jstg.json");

  private static final List<String> BOOT_DOCS_CANDIDATES = List.of(
      ".build/boot-archive/docs",
      "../../.build/boot-archive/docs");

  private static final List<String> BOOT_JAR_CANDIDATES = List.of(
      ".build/boot-archive/boot-archive.jar",
      "../../.build/boot-archive/boot-archive.jar");

  private static Path fixturePath;
  private static Path harnessPath;
  private static Path bootDocsDir;
  private static Path bootJarPath;

  private static void resolveInputs() {
    fixturePath = firstExisting(FIXTURE_CANDIDATES);
    check(fixturePath != null, "w28f-s3d.fixture-present");
    harnessPath = firstExisting(HARNESS_CANDIDATES);
    check(harnessPath != null, "w28f-s3d.harness-present");
    bootDocsDir = firstExisting(BOOT_DOCS_CANDIDATES);
    check(bootDocsDir != null && Files.isDirectory(bootDocsDir), "w28f-s3d.boot-docs-present");
    bootJarPath = firstExisting(BOOT_JAR_CANDIDATES);
    check(bootJarPath != null && Files.isRegularFile(bootJarPath), "w28f-s3d.boot-archive-present");
    if (fixturePath == null || bootDocsDir == null || bootJarPath == null) {
      throw new IllegalStateException("missing check inputs beside the worktree");
    }
  }

  // ------------------------------------------------- Integer carrier helpers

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

  /** Unevaluated-thunk carrier: records whether STG ever forced it. */
  private static final class ProbeThunk extends Code {
    final Info self = Info.thunk(this, 0, "w28fS3dProbe");
    boolean evaluated;

    @Override
    public int run(int label, Fiber f) {
      evaluated = true;
      f.r[0] = conInteger(BigInteger.valueOf(7));
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------------- Test 1: show box

  private static void showBoxedParity() {
    List<BigInteger> values = new ArrayList<>(List.of(
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.ONE.negate(),
        BigInteger.valueOf(9),
        BigInteger.valueOf(-9),
        BigInteger.valueOf(10),
        BigInteger.valueOf(-42),
        BigInteger.valueOf(127),
        BigInteger.valueOf(-128),
        BigInteger.valueOf(255),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63),
        BigInteger.ONE.shiftLeft(63).negate(),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
    // Every ASCII length 1..33 (all len & 7 alignments 0..7), plus sign.
    for (int len = 1; len <= 33; len++) {
      BigInteger pow10 = BigInteger.TEN.pow(len - 1);
      BigInteger nines = BigInteger.TEN.pow(len).subtract(BigInteger.ONE);
      values.add(pow10);
      values.add(nines);
      values.add(pow10.negate());
      values.add(nines.negate());
    }
    // 2^4096 + seed renders exactly 1,234 digits.
    for (long seed : new long[] {0L, 1L, 42L}) {
      values.add(BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(seed)));
    }
    int done = 0;
    for (BigInteger v : values) {
      byte[] want = v.toString().getBytes(StandardCharsets.US_ASCII);
      Object con = conInteger(v);
      byte[] flat = BigNatOps.integerToStringBytes(con);
      if (flat == null || !Arrays.equals(flat, want)) {
        fail("w28f-s3d.show-flat-value", v.toString());
        return;
      }
      ByteArray boxed = BigNatOps.integerToStringBytesBoxed(con);
      if (boxed == null) {
        fail("w28f-s3d.show-boxed-null", v.toString());
        return;
      }
      if (boxed.length() != want.length) {
        fail("w28f-s3d.show-boxed-length",
            v + " boxed=" + boxed.length() + " want=" + want.length);
        return;
      }
      for (int j = 0; j < want.length; j++) {
        long got = ByteArrayOps.indexWord8(boxed, (long) j) & 0xFFL;
        if (got != (want[j] & 0xFFL)) {
          fail("w28f-s3d.show-boxed-byte", v + "[" + j + "] got=" + got);
          return;
        }
      }
      done++;
    }
    ok("w28f-s3d.show-boxed-parity-values=" + done);
    ByteArray big = BigNatOps.integerToStringBytesBoxed(
        conInteger(BigInteger.ONE.shiftLeft(4096)));
    check(big != null && big.length() == 1234, "w28f-s3d.show-boxed-1234-digits");
    // Unevaluated thunk: length-0 ByteArray, never forced.
    ProbeThunk probe = new ProbeThunk();
    Object lazy = new Thunk(probe.self, new long[0], new Object[0]);
    ByteArray lazyBoxed = BigNatOps.integerToStringBytesBoxed(lazy);
    check(lazyBoxed != null && lazyBoxed.length() == 0, "w28f-s3d.show-boxed-thunk-empty");
    check(!probe.evaluated, "w28f-s3d.show-boxed-thunk-unforced");
  }

  // --------------------------------------------- Test 2: direct-helper fuzz

  private static List<BigInteger> fuzzShapes() {
    BigInteger mod64 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159));
    BigInteger u64max = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    BigInteger u128max = BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE);
    BigInteger u256max = BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE);
    List<BigInteger> shapes = new ArrayList<>(List.of(
        BigInteger.ZERO,
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.ONE,
        BigInteger.ONE.negate(),
        BigInteger.valueOf(42),
        BigInteger.valueOf(-42),
        // 1-limb unsigned magnitudes (bitLength 64).
        BigInteger.ONE.shiftLeft(63),
        BigInteger.ONE.shiftLeft(63).negate(),
        u64max,
        u64max.negate(),
        // 2-limb magnitudes (bitLength 65..128).
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(987654321L)),
        BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(987654321L)).negate(),
        BigInteger.ONE.shiftLeft(127).subtract(BigInteger.ONE),
        u128max,
        u128max.negate(),
        // 4-limb magnitudes (bitLength 193..256).
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(123456789L)),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(123456789L)).negate(),
        BigInteger.ONE.shiftLeft(255).subtract(BigInteger.ONE),
        u256max,
        u256max.negate(),
        // Carry-out to a 5th limb / borrow operands.
        BigInteger.ONE,
        // 64-limb modulus and its neighborhood (bignum-arith-show shapes).
        mod64,
        mod64.negate(),
        mod64.subtract(BigInteger.ONE),
        mod64.add(BigInteger.valueOf(5)),
        BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(104729))));
    return shapes;
  }

  private static void checkDirectCase(
      String op, BigInteger a, BigInteger b, BigInteger want, Con got) {
    if (got == null) {
      fail("w28f-s3d.fuzz-" + op + "-answered", a + " " + op + " " + b);
      return;
    }
    BigInteger decoded;
    try {
      decoded = decodeInteger(got);
    } catch (Exception e) {
      fail("w28f-s3d.fuzz-" + op + "-decode", String.valueOf(e));
      return;
    }
    if (!decoded.equals(want)) {
      fail("w28f-s3d.fuzz-" + op + "-value",
          a + " " + op + " " + b + " want " + want + " got " + decoded);
    }
  }

  private static void directDifferentialFuzz() {
    // Prime the register-helper Integer descriptors exactly as production
    // does (Linker notes / eager packInteger caches them; without them the
    // helpers take their designed null fallback for wider operands).
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    List<BigInteger> shapes = fuzzShapes();
    // Targeted kernel shapes: 1-limb-max square, 4-limb carry-out to a 5th
    // limb, 4-limb borrow, and exact-zero subtractions.
    BigInteger u64max = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    BigInteger u256max = BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE);
    BigInteger[][] targeted = {
        {u64max, u64max},
        {u256max, BigInteger.ONE},
        {u256max, u256max.subtract(BigInteger.ONE)},
        {u256max, u256max},
        {BigInteger.ZERO, BigInteger.ZERO},
        {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(-1)},
        {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MIN_VALUE)},
    };
    Fiber f = intFiber();
    int cases = 0;
    for (BigInteger[] pair : targeted) {
      BigInteger a = pair[0];
      BigInteger b = pair[1];
      Object ca = conInteger(a);
      Object cb = conInteger(b);
      checkDirectCase("add", a, b, a.add(b), BigNatOps.integerAddDirect(f, ca, cb));
      cases++;
      checkDirectCase("sub", a, b, a.subtract(b), BigNatOps.integerSubDirect(f, ca, cb));
      cases++;
      checkDirectCase("mul", a, b, a.multiply(b), BigNatOps.integerMulDirect(f, ca, cb));
      cases++;
      if (b.signum() != 0) {
        checkDirectCase("mod", a, b, floorMod(a, b), BigNatOps.integerModDirect(f, ca, cb));
        cases++;
      }
      if (!failures.isEmpty()) {
        return;
      }
    }
    Random rng = new Random(0x28F3DL);
    while (cases < 2000) {
      BigInteger a = shapes.get(rng.nextInt(shapes.size()));
      BigInteger b = shapes.get(rng.nextInt(shapes.size()));
      Object ca = conInteger(a);
      Object cb = conInteger(b);
      checkDirectCase("add", a, b, a.add(b), BigNatOps.integerAddDirect(f, ca, cb));
      cases++;
      checkDirectCase("sub", a, b, a.subtract(b), BigNatOps.integerSubDirect(f, ca, cb));
      cases++;
      checkDirectCase("mul", a, b, a.multiply(b), BigNatOps.integerMulDirect(f, ca, cb));
      cases++;
      if (b.signum() != 0) {
        checkDirectCase("mod", a, b, floorMod(a, b), BigNatOps.integerModDirect(f, ca, cb));
        cases++;
      } else {
        check(BigNatOps.integerModDirect(f, ca, cb) == null, "w28f-s3d.fuzz-mod-zero-refuses");
        cases++;
      }
      if (!failures.isEmpty()) {
        return;
      }
    }
    System.out.println("info w28f-s3d.fuzz-cases=" + cases);
    check(failures.isEmpty(), "w28f-s3d.direct-differential-fuzz");
  }

  // -------------------------------------------------------- Test 3: warmup

  private static void warmupTrain() {
    int rc = AotWarmupMain.trainBigNatOps(200);
    check(rc == 1, "w28f-s3d.aot-warmup-train-passes");
  }

  // --------------------------------- Test 4: opt pipeline, lint, codegen

  private static long rewriteCount(OptCtx ctx, String rule) {
    return ctx.statsFor(PeepholeLicmPass.NAME).counters().getOrDefault("rewrote/" + rule, 0L);
  }

  private static void optLintStats() throws Exception {
    Doc doc = Reader.read(Files.readAllBytes(fixturePath));
    check(doc != null && !doc.bindings().isEmpty(), "w28f-s3d.fixture-parse");
    try {
      JstgVerify.verify(doc);
      ok("w28f-s3d.verify-pre-opt");
    } catch (Exception e) {
      fail("w28f-s3d.verify-pre-opt", String.valueOf(e));
      return;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(doc, "default", ctx);
    try {
      JstgVerify.verify(opt);
      ok("w28f-s3d.verify-post-opt");
    } catch (Exception e) {
      fail("w28f-s3d.verify-post-opt", String.valueOf(e));
      return;
    }
    try {
      Doc back = Reader.read(Writer.write(opt).getBytes(StandardCharsets.UTF_8));
      check(back.equals(opt), "w28f-s3d.writer-roundtrip-equal");
    } catch (Exception e) {
      fail("w28f-s3d.writer-roundtrip-equal", String.valueOf(e));
    }
    long fold = rewriteCount(ctx, "nonzero-int-guard-fold");
    long inl = rewriteCount(ctx, "lne-single-inline");
    long unsw = rewriteCount(ctx, "licm-nonzero-int");
    System.out.println(
        "info w28f-s3d.rewrites fold=" + fold + " inline=" + inl + " unswitch=" + unsw);
    check(fold > 0, "w28f-s3d.nonzero-int-guard-fold-fires");
    check(inl > 0, "w28f-s3d.lne-single-inline-fires");
    check(unsw > 0, "w28f-s3d.licm-nonzero-int-fires");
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

  private static long statsJsonCounter(Object root, String pass, String counter) throws Exception {
    Map<String, Object> top = Json.obj(root, "stats");
    Map<String, Object> agg = Json.obj(top.get("aggregate"), "stats.aggregate");
    Map<String, Object> passes = Json.obj(agg.get("passes"), "stats.passes");
    Object p = passes.get(pass);
    if (p == null) {
      return 0L;
    }
    Map<String, Object> pm = Json.obj(p, "stats.pass");
    Object counters = pm.get("counters");
    if (counters == null) {
      return 0L;
    }
    Object v = Json.obj(counters, "stats.counters").get(counter);
    if (v instanceof Number n) {
      return n.longValue();
    }
    return 0L;
  }

  private static void cliCodegenLoader() throws Exception {
    Path work = Files.createTempDirectory("w28f-s3d-");
    Path jar = work.resolve("s3d.jar");
    Path statsJson = work.resolve("stats.json");
    List<String> argv = new ArrayList<>(List.of("--opt-jstg=default", "--jar",
        jar.toString(), "--boot-docs", bootDocsDir.toString(),
        "--stats-json", statsJson.toString(),
        fixturePath.toString()));
    if (harnessPath != null && Files.isRegularFile(harnessPath)) {
      argv.add(harnessPath.toString());
    }
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "w28f-s3d.real-compile");
    if (status != 0) {
      return;
    }
    Map<String, byte[]> app;
    try {
      app = jarEntries(jar);
    } catch (Exception e) {
      fail("w28f-s3d.real-jar", String.valueOf(e));
      return;
    }
    int verified = 0;
    for (Map.Entry<String, byte[]> e : app.entrySet()) {
      if (!e.getKey().endsWith(".class") || !e.getKey().contains("Main")) {
        continue;
      }
      String name = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        Loader.check(name, name, e.getValue());
        verified++;
      } catch (Loader.Rejected ex) {
        fail("w28f-s3d.loader-check", name + ": " + ex.getMessage());
        return;
      }
    }
    check(verified >= 1, "w28f-s3d.loader-check-main");
    Object root;
    try {
      root = Json.parse(Files.readAllBytes(statsJson));
    } catch (Exception e) {
      fail("w28f-s3d.stats-json", String.valueOf(e));
      return;
    }
    long fold = statsJsonCounter(root, PeepholeLicmPass.NAME, "rewrote/nonzero-int-guard-fold");
    long inl = statsJsonCounter(root, PeepholeLicmPass.NAME, "rewrote/lne-single-inline");
    long unsw = statsJsonCounter(root, PeepholeLicmPass.NAME, "rewrote/licm-nonzero-int");
    System.out.println(
        "info w28f-s3d.cli-rewrites fold=" + fold + " inline=" + inl + " unswitch=" + unsw);
    check(fold > 0, "w28f-s3d.cli-guard-fold-fires");
    check(inl > 0, "w28f-s3d.cli-inline-fires");
    check(unsw > 0, "w28f-s3d.cli-unswitch-fires");
  }

  // -------------------------------- Test 4: arithKernel execution parity

  /** {@code limb} from {@code benchmarks/suite/tier2/bignum-arith-show/Main.hs}. */
  private static BigInteger limbValue(int seed, int r) {
    return BigInteger.valueOf(Math.abs((long) seed) + 1)
        .multiply(BigInteger.valueOf(6364136223846793005L))
        .add(BigInteger.valueOf(r).multiply(BigInteger.valueOf(1442695040888963407L)))
        .add(new BigInteger("9E3779B97F4A7C15", 16));
  }

  /** Reference {@code arithKernel} (floor {@code mod}, matching GHC). */
  private static BigInteger arithKernelRef(int bits, int rounds, int seed) {
    BigInteger modulus = BigInteger.TWO.pow(bits).subtract(BigInteger.valueOf(159));
    BigInteger acc = BigInteger.ZERO;
    for (int r = 0; r < rounds; r++) {
      BigInteger x = limbValue(seed, r).mod(modulus);
      BigInteger y = limbValue(seed + 104729, r + 1).mod(modulus);
      acc = acc.add(x.multiply(y)).mod(modulus);
    }
    return acc;
  }

  /**
   * Replay of {@code arithKernel} through the eager {@link BigNatOps} API
   * (one add/mul/mod chain per round, exactly like the STG loop body).
   * Returns {@code null} when a divisor refuses (STG takes the
   * {@code divZeroError} arm), so the caller observes laziness directly:
   * zero rounds never touch the guard.
   */
  private static BigInteger arithKernelRun(int bits, int rounds, int seed, BigInteger modulus) {
    Object m = conInteger(modulus);
    Object acc = conInteger(BigInteger.ZERO);
    for (int r = 0; r < rounds; r++) {
      Object x = conInteger(limbValue(seed, r));
      Object y = conInteger(limbValue(seed + 104729, r + 1));
      Fiber f = intFiber();
      if (!BigNatOps.integerMod(f, x, m, INFO_IS, INFO_IP, INFO_IN)) {
        return null;
      }
      Object xm = f.r[0];
      f = intFiber();
      if (!BigNatOps.integerMod(f, y, m, INFO_IS, INFO_IP, INFO_IN)) {
        return null;
      }
      Object ym = f.r[0];
      f = intFiber();
      if (!BigNatOps.integerMul(f, xm, ym, INFO_IS, INFO_IP, INFO_IN)) {
        return null;
      }
      Object prod = f.r[0];
      f = intFiber();
      if (!BigNatOps.integerAdd(f, acc, prod, INFO_IS, INFO_IP, INFO_IN)) {
        return null;
      }
      Object sum = f.r[0];
      f = intFiber();
      if (!BigNatOps.integerMod(f, sum, m, INFO_IS, INFO_IP, INFO_IN)) {
        return null;
      }
      acc = f.r[0];
    }
    return decodeInteger(acc);
  }

  private static void arithKernelParity() {
    int bits = 4096;
    BigInteger modulus = BigInteger.TWO.pow(bits).subtract(BigInteger.valueOf(159));
    for (int rounds : new int[] {0, 1, 5, 32}) {
      for (int seed : new int[] {0, 1, 42}) {
        BigInteger want = arithKernelRef(bits, rounds, seed);
        BigInteger got = arithKernelRun(bits, rounds, seed, modulus);
        if (got == null) {
          fail("w28f-s3d.kernel-answered", "rounds=" + rounds + " seed=" + seed);
          return;
        }
        if (!got.equals(want)) {
          fail("w28f-s3d.kernel-value",
              "rounds=" + rounds + " seed=" + seed + " want=" + want + " got=" + got);
          return;
        }
      }
    }
    ok("w28f-s3d.kernel-rounds-parity");
    // 0-iteration laziness: rounds = 0 with a zero modulus never evaluates
    // the mod guard, so the kernel answers 0 without raising.
    Object zeroMod = conInteger(BigInteger.ZERO);
    BigInteger gotZero = arithKernelRun(bits, 0, 7, BigInteger.ZERO);
    check(gotZero != null && gotZero.equals(BigInteger.ZERO),
        "w28f-s3d.kernel-zero-rounds-zero-modulus");
    // One iteration with a zero modulus refuses in the mod guard, which is
    // exactly the STG arm that raises divZeroError.
    Fiber f = intFiber();
    Object x = conInteger(limbValue(7, 0));
    check(!BigNatOps.integerMod(f, x, zeroMod, INFO_IS, INFO_IP, INFO_IN),
        "w28f-s3d.kernel-divZero-mod-refuses");
    check(BigNatOps.integerModDirect(intFiber(), x, zeroMod) == null,
        "w28f-s3d.kernel-divZero-direct-refuses");
    check(arithKernelRun(bits, 1, 7, BigInteger.ZERO) == null,
        "w28f-s3d.kernel-one-round-zero-modulus-refuses");
  }
}

