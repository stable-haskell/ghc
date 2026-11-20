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
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 34F Gate-1: {@code integer-mod-pow2-ring} in
 * {@link PeepholeLicmPass}.
 *
 * <p>Two composable bottom-up rules, exact on the ring homomorphism
 * {@code Z -> Z/2^64Z -> Z/2^kZ} for a positive power-of-two {@code IS}
 * modulus: Rule A folds {@code case integerMod(x, 2^k) of s} (direct
 * {@code integerToInt#} consumer, or a live {@code IS} rebuild) into
 * {@code projectLow64(x, v -> case andI#(v, 2^k - 1) of ...)}; Rule B pushes
 * {@code integerToInt#} through {@code integerAdd}/{@code integerSub}/
 * {@code integerMul}/{@code integerNegate} so Rule A sees the projection.
 * {@code integerRem} never matches.
 *
 * <p>Standalone: {@code main} throws {@link AssertionError} on any failure.
 */
public final class Wave34FIntegerModPow2RingCheck {
  private Wave34FIntegerModPow2RingCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  /** Ring factor the synthetic programs multiply the {@code i} word by. */
  private static final long RING_C = 1013904223L;

  private static int passed = 0;

  private static void check(String name, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + name + ": " + detail);
    }
    passed++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Exception {
    realRbTreeMapFixture();
    differentialRuntime();
    negativeGuards();
    System.out.println("Wave34FIntegerModPow2RingCheck PASSED (" + passed + " checks)");
  }

  private static long rewrites(OptCtx ctx, String rule) {
    return ctx.statsFor(PeepholeLicmPass.NAME).counters().getOrDefault("rewrote/" + rule, 0L);
  }

  private static void restoreProp(String key, String prev) {
    if (prev == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, prev);
    }
  }

  private static Path firstExisting(String... names) {
    for (String n : names) {
      Path p = Paths.get(n);
      if (Files.exists(p)) {
        return p;
      }
    }
    return null;
  }

  // ---------------------------------------------------------- Check 1: real
  // -O2 rb-tree-map fixture

  /**
   * Real {@code -O2} {@code rb-tree-map} fixture: {@code go1} computes
   * {@code integerMod(integerAdd(lvl34, _), IS(2^31))} under
   * {@code integerToInt#}. Under the default pipeline the ring rule fires,
   * the {@code integerMod} call site is gone, and the mask materializes as
   * {@code andI#} with {@code 2147483647}. With the gate off the call site
   * remains. The optimized {@code Main + BenchmarkHarness} program then
   * compiles through {@code Main.run} (boot archive plus the testsuite
   * closure when present) with every class {@link Loader}-clean.
   */
  private static void realRbTreeMapFixture() throws Exception {
    Path fixtureMain = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/rb-tree-map/Main.jstg.json");
    Path harnessPath = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/rb-tree-map/BenchmarkHarness.jstg.json");
    check("w34f-rbtree.fixture-present", fixtureMain != null && harnessPath != null,
        "Main=" + fixtureMain + " Harness=" + harnessPath);
    Doc doc = Reader.read(Files.readAllBytes(fixtureMain));
    check("w34f-rbtree.pre-has-integerMod-use", countIntegerModUses(doc) == 1,
        "expected 1 integerMod call site, got " + countIntegerModUses(doc));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(doc, "default", ctx);
    JstgVerify.verify(post);
    check("w34f-rbtree.opt-verify-post", true, "");
    long fire = rewrites(ctx, "integer-mod-pow2-ring");
    check("w34f-rbtree.ring-fires", fire >= 1, "rewrites=" + fire);
    check("w34f-rbtree.go1-no-integerMod", countIntegerModUses(post) == 0,
        "integerMod call site survives in go1 region");
    String text = Writer.write(post);
    check("w34f-rbtree.go1-and-mask",
        text.contains("andI#") && text.contains("2147483647"),
        "expected andI# with 2147483647 mask in rewritten text");
    // Gate-off leg: the same document keeps its integerMod call site and the
    // rule records no rewrite.
    String prevGate = System.getProperty("ghcjvm.opt.integerModPow2Ring");
    System.setProperty("ghcjvm.opt.integerModPow2Ring", "false");
    try {
      OptCtx offCtx = new OptCtx(true, 4);
      Doc offPost = JstgOpt.run(doc, "default", offCtx);
      JstgVerify.verify(offPost);
      int offUses = countIntegerModUses(offPost);
      System.out.println("info w34f-rbtree.gate-off-integerMod-uses=" + offUses);
      check("w34f-rbtree.gate-off-keeps-integerMod", offUses >= 1, "got " + offUses);
      check("w34f-rbtree.gate-off-no-ring-rewrite", rewrites(offCtx, "integer-mod-pow2-ring") == 0,
          "rule fired while gated off");
    } finally {
      restoreProp("ghcjvm.opt.integerModPow2Ring", prevGate);
    }
    // Full-program leg: optimized Main + BenchmarkHarness compile through
    // Main.run against the boot archive (plus the testsuite closure when the
    // build tree carries it) with every emitted class Loader-clean, and the
    // Main class additionally Loader-verified.
    Path bootDocs = firstExisting(".build/boot-archive/docs",
        "../../.build/boot-archive/docs");
    check("w34f-rbtree.boot-docs-present", bootDocs != null && Files.isDirectory(bootDocs),
        "no boot-archive docs at " + bootDocs);
    Path tsClosure = firstExisting(".build/testsuite-closure",
        "../../.build/testsuite-closure");
    System.out.println("info w34f-rbtree.testsuite-closure="
        + (tsClosure != null && Files.isDirectory(tsClosure) ? tsClosure : "absent-boot-only"));
    Path work = Files.createTempDirectory("w34f-rb-tree-map-");
    Path jar = work.resolve("rb-tree-map.jar");
    List<String> argv = new ArrayList<>(List.of("--opt-jstg=default", "--jar",
        jar.toString(), "--boot-docs", bootDocs.toString()));
    if (tsClosure != null && Files.isDirectory(tsClosure)) {
      argv.add("--boot-docs");
      argv.add(tsClosure.toString());
    }
    argv.add(fixtureMain.toString());
    argv.add(harnessPath.toString());
    int status = Main.run(argv.toArray(new String[0]));
    check("w34f-rbtree.real-compile", status == 0, "status=" + status);
    Map<String, byte[]> byInternal = new LinkedHashMap<>();
    try (var jf = new java.util.jar.JarFile(jar.toFile())) {
      var entries = jf.entries();
      while (entries.hasMoreElements()) {
        var e = entries.nextElement();
        if (!e.getName().endsWith(".class")) {
          continue;
        }
        String internal = e.getName().substring(0, e.getName().length() - ".class".length());
        byInternal.put(internal, jf.getInputStream(e).readAllBytes());
      }
    }
    check("w34f-rbtree.jar-nonempty", !byInternal.isEmpty(), "no classes emitted");
    List<String> failures = new ArrayList<>();
    for (Map.Entry<String, byte[]> e : byInternal.entrySet()) {
      try {
        Loader.check(e.getKey(), e.getKey(), e.getValue());
      } catch (Loader.Rejected rej) {
        if (failures.size() < 10) {
          failures.add(e.getKey() + ": " + rej);
        }
      }
    }
    check("w34f-rbtree.loader-check-clean", failures.isEmpty(),
        byInternal.size() + " classes, " + String.join(" || ", failures));
    String mainInternal = null;
    for (String internal : byInternal.keySet()) {
      if (internal.endsWith("Main")) {
        mainInternal = internal;
      }
    }
    check("w34f-rbtree.main-class-present", mainInternal != null, "no *Main class");
    try {
      new Loader(byInternal).verify(mainInternal, mainInternal);
      check("w34f-rbtree.loader-verify-main", true, "");
    } catch (Loader.Rejected rej) {
      check("w34f-rbtree.loader-verify-main", false, String.valueOf(rej));
    }
    int direct = 0;
    for (var m : ClassFile.of().parse(byInternal.get(mainInternal)).methods()) {
      String name = m.methodName().stringValue();
      if (name.contains("$jvmDirect")) {
        direct++;
      }
    }
    System.out.println("info w34f-rbtree.main-jvmDirect=" + direct);
    check("w34f-rbtree.main-has-code", direct >= 1, "no $jvmDirect worker in Main");
  }

  /** Count {@code integerMod} call sites ({@code App} nodes), ignoring externals. */
  private static int countIntegerModUses(Doc doc) {
    return countIntegerFunUses(doc, "integerMod");
  }

  /** Count call sites of one Integer operation ({@code App} nodes), ignoring externals. */
  private static int countIntegerFunUses(Doc doc, String name) {
    int[] n = new int[1];
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          countModInRhs(b.rhs(), name, n);
        }
      }
    }
    return n[0];
  }

  private static void countModInRhs(Jstg.Rhs rhs, String name, int[] n) {
    if (rhs instanceof Closure c) {
      countModInExpr(c.body(), name, n);
    }
  }

  private static void countModInExpr(Expr e, String name, int[] n) {
    if (e instanceof App app) {
      if (isIntegerFun(app.fun(), name)) {
        n[0]++;
      }
    } else if (e instanceof LitE || e instanceof ConE) {
      return;
    } else if (e instanceof OpE) {
      return;
    } else if (e instanceof CaseE c) {
      countModInExpr(c.scrut(), name, n);
      for (Alt a : c.alts()) {
        countModInExpr(a.rhs(), name, n);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        countModInRhs(b.rhs(), name, n);
      }
      countModInExpr(l.body(), name, n);
    } else if (e instanceof TickE t) {
      countModInExpr(t.body(), name, n);
    }
  }

  private static boolean isIntegerFun(Ident fun, String name) {
    return "GHC.Internal.Bignum.Integer".equals(fun.module()) && name.equals(fun.name());
  }

  // --------------------------------------- Check 2: differential runtime
  // exactness

  /**
   * Synthetic {@code W34F} programs spelling the exact fixture shape
   * ({@code integerAdd} under {@code integerMod} under
   * {@code integerToInt#}) for single-limb ({@code IS}) dividends with
   * {@code k in {0, 1, 31, 62}} and multi-limb ({@code IP}/{@code IN},
   * {@code |lvl34| > 2^64}) dividends with {@code k = 31}. Each program is
   * compiled through {@code Main.compile} (Admission + Codegen,
   * Loader-checked) with the ring gate on and off, linked against the
   * precompiled boot archive, executed through {@code Linker + Dispatcher},
   * and compared word-for-word against a {@link BigInteger} oracle with
   * GHC {@code integerMod} (floor) semantics.
   */
  private static void differentialRuntime() throws Exception {
    Doc doc = synthRingDoc();
    JstgVerify.verify(doc);
    check("w34f-diff.verify-pre", true, "");
    OptCtx onCtx = new OptCtx(true, 4);
    Doc onPost = JstgOpt.run(doc, "default", onCtx);
    JstgVerify.verify(onPost);
    check("w34f-diff.verify-post", true, "");
    long fire = rewrites(onCtx, "integer-mod-pow2-ring");
    check("w34f-diff.ring-fires", fire >= 6,
        "expected >= 6 rewrites (4 IS + IP + IN), got " + fire);
    String offPrev = System.getProperty("ghcjvm.opt.integerModPow2Ring");
    System.setProperty("ghcjvm.opt.integerModPow2Ring", "false");
    OptCtx offCtx;
    try {
      offCtx = new OptCtx(true, 4);
      Doc offPost = JstgOpt.run(doc, "default", offCtx);
      JstgVerify.verify(offPost);
      check("w34f-diff.gate-off-no-ring-rewrite",
          rewrites(offCtx, "integer-mod-pow2-ring") == 0, "rule fired while gated off");
    } finally {
      restoreProp("ghcjvm.opt.integerModPow2Ring", offPrev);
    }
    Map<String, byte[]> onFiles = compileSynth(doc, true);
    Map<String, byte[]> offFiles = compileSynth(doc, false);
    // Positive, zero, negative, and 64-bit-overflowing (s, i) inputs.
    long[][] pairs = {
        {-1L, 0L}, {-1_000_000_000L, -999_999L}, {Long.MIN_VALUE, Long.MAX_VALUE},
        {0L, 0L}, {Long.MAX_VALUE, Long.MIN_VALUE}, {123456789L, -987654321L},
    };
    int[] ks = {0, 1, 31, 62};
    int n = 0;
    for (int k : ks) {
      String entry = "goIs" + k;
      BigInteger mod = BigInteger.ONE.shiftLeft(k);
      for (long[] p : pairs) {
        BigInteger expect = ghcMod(ringX(p[0], p[1]), mod);
        long gotOn = runIntEntry(onFiles, entry, new long[] {p[0], p[1]});
        long gotOff = runIntEntry(offFiles, entry, new long[] {p[0], p[1]});
        if (!expect.equals(BigInteger.valueOf(gotOn)) || !expect.equals(BigInteger.valueOf(gotOff))) {
          throw new AssertionError("FAIL w34f-diff-is-k" + k + ": s=" + p[0] + " i=" + p[1]
              + " expect=" + expect + " on=" + gotOn + " off=" + gotOff);
        }
        n++;
      }
    }
    check("w34f-diff-is-exact", true, n + " (s, i, k) triples agree on+off+oracle");
    // Multi-limb IP (> 2^64) and IN (< -2^64) lvl34 values into
    // integerMod(integerAdd(lvl34, integerMul(IS(i), IS(C))), IS(2^31)).
    BigInteger two66 = BigInteger.ONE.shiftLeft(66);
    BigInteger mod31 = BigInteger.ONE.shiftLeft(31);
    long[] is = {0L, 1L, -1L, 999999L, Long.MAX_VALUE, Long.MIN_VALUE};
    int m = 0;
    for (long i : is) {
      BigInteger x = two66.add(BigInteger.valueOf(i).multiply(BigInteger.valueOf(RING_C)));
      BigInteger expect = ghcMod(x, mod31);
      long gotOn = runIntEntry(onFiles, "goIp", new long[] {i});
      long gotOff = runIntEntry(offFiles, "goIp", new long[] {i});
      if (!expect.equals(BigInteger.valueOf(gotOn)) || !expect.equals(BigInteger.valueOf(gotOff))) {
        throw new AssertionError("FAIL w34f-diff-ip: i=" + i
            + " expect=" + expect + " on=" + gotOn + " off=" + gotOff);
      }
      BigInteger xn = two66.negate().add(BigInteger.valueOf(i).multiply(BigInteger.valueOf(RING_C)));
      BigInteger expectN = ghcMod(xn, mod31);
      long gotOnN = runIntEntry(onFiles, "goIn", new long[] {i});
      long gotOffN = runIntEntry(offFiles, "goIn", new long[] {i});
      if (!expectN.equals(BigInteger.valueOf(gotOnN))
          || !expectN.equals(BigInteger.valueOf(gotOffN))) {
        throw new AssertionError("FAIL w34f-diff-in: i=" + i
            + " expect=" + expectN + " on=" + gotOnN + " off=" + gotOffN);
      }
      m += 2;
    }
    check("w34f-diff-multilimb-exact", true, m + " IP/IN runs agree on+off+oracle");
    // Non-power-of-two modulus still executes exactly (but never folds).
    BigInteger bad = BigInteger.valueOf(2147483647L);
    for (long[] p : pairs) {
      BigInteger expect = ghcMod(ringX(p[0], p[1]), bad);
      long gotOn = runIntEntry(onFiles, "goModBad", new long[] {p[0], p[1]});
      long gotOff = runIntEntry(offFiles, "goModBad", new long[] {p[0], p[1]});
      if (!expect.equals(BigInteger.valueOf(gotOn)) || !expect.equals(BigInteger.valueOf(gotOff))) {
        throw new AssertionError("FAIL w34f-diff-badmod: s=" + p[0] + " i=" + p[1]
            + " expect=" + expect + " on=" + gotOn + " off=" + gotOff);
      }
    }
    check("w34f-diff-badmod-exact", true, pairs.length + " runs agree on+off+oracle");
    // Negative modulus executes exactly (floor semantics, sign of divisor).
    BigInteger neg8 = BigInteger.valueOf(-8L);
    for (long[] p : pairs) {
      BigInteger expect = ghcMod(ringX(p[0], p[1]), neg8);
      long gotOn = runIntEntry(onFiles, "goModNeg8", new long[] {p[0], p[1]});
      if (!expect.equals(BigInteger.valueOf(gotOn))) {
        throw new AssertionError("FAIL w34f-diff-negmod: s=" + p[0] + " i=" + p[1]
            + " expect=" + expect + " on=" + gotOn);
      }
    }
    check("w34f-diff-negmod-exact", true, pairs.length + " runs agree on+oracle");
    // integerRem(-5, 8) stays -5 (never 3): execution proof of no-fold.
    check("w34f-diff-rem-exact", runIntEntry(onFiles, "goRem", new long[] {0L}) == -5L
        && runIntEntry(offFiles, "goRem", new long[] {0L}) == -5L, "integerRem(-5, 8) != -5");
  }

  /** GHC {@code integerMod} (floor) semantics, independent of the implementation. */
  private static BigInteger ghcMod(BigInteger x, BigInteger d) {
    BigInteger[] qr = x.divideAndRemainder(d);
    if (!qr[1].equals(BigInteger.ZERO) && (qr[1].signum() < 0) != (d.signum() < 0)) {
      return qr[1].add(d);
    }
    return qr[1];
  }

  /** Synthetic dividend: {@code s + i * RING_C}, unbounded. */
  private static BigInteger ringX(long s, long i) {
    return BigInteger.valueOf(s)
        .add(BigInteger.valueOf(i).multiply(BigInteger.valueOf(RING_C)));
  }

  /**
   * Compile the synthetic doc through {@code Main.compile} (Admission +
   * Codegen over the default pipeline) with the ring gate forced
   * {@code gateOn}, Loader-check every emitted class, and link against the
   * precompiled boot archive so cross-module Integer imports resolve.
   */
  private static Map<String, byte[]> compileSynth(Doc doc, boolean gateOn) throws Exception {
    Path work = Files.createTempDirectory("w34f-synth-");
    Path src = work.resolve(doc.module() + ".jstg.json");
    Files.write(src, Writer.write(doc).getBytes(StandardCharsets.UTF_8));
    String prevGate = System.getProperty("ghcjvm.opt.integerModPow2Ring");
    System.setProperty("ghcjvm.opt.integerModPow2Ring", gateOn ? "true" : "false");
    Map<String, byte[]> entries;
    Path jarPath = work.resolve("w34f-synth.jar");
    Path bootDocs = firstExisting(".build/boot-archive/docs", "../../.build/boot-archive/docs");
    int rc;
    try {
      rc = Main.run(new String[] {
          "--opt-jstg=default",
          "--jar", jarPath.toString(),
          "--boot-docs", bootDocs.toString(),
          src.toString()
      });
    } finally {
      restoreProp("ghcjvm.opt.integerModPow2Ring", prevGate);
    }
    check("w34f-diff.compile-" + (gateOn ? "on" : "off"), rc == 0, "rc=" + rc);
    entries = new LinkedHashMap<>();
    try (var jf = new java.util.jar.JarFile(jarPath.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (!e.isDirectory() && (e.getName().endsWith(".class") || e.getName().endsWith(".link.json"))) {
          entries.put(e.getName(), jf.getInputStream(e).readAllBytes());
        }
      }
    }
    for (Map.Entry<String, byte[]> e : entries.entrySet()) {
      if (!e.getKey().endsWith(".class")) {
        continue;
      }
      String internal = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        Loader.check(internal, internal, e.getValue());
      } catch (Loader.Rejected rej) {
        throw new AssertionError("FAIL w34f-diff.loader-check " + internal + ": " + rej);
      }
    }
    check("w34f-diff.loader-check-" + (gateOn ? "on" : "off"), true, "");
    Map<String, byte[]> files = new LinkedHashMap<>(readBootArchiveJar());
    files.putAll(entries);
    return files;
  }

  private static Map<String, byte[]> bootJarCache;

  private static synchronized Map<String, byte[]> readBootArchiveJar() throws Exception {
    if (bootJarCache != null) {
      return new LinkedHashMap<>(bootJarCache);
    }
    Path jar = firstExisting(".build/boot-archive/boot-archive.jar",
        "../../.build/boot-archive/boot-archive.jar");
    check("w34f-diff.boot-jar-present", jar != null, "no boot-archive.jar");
    Map<String, byte[]> out = new LinkedHashMap<>();
    try (var jf = new java.util.jar.JarFile(jar.toFile())) {
      var entries = jf.entries();
      while (entries.hasMoreElements()) {
        var e = entries.nextElement();
        if (e.isDirectory()) {
          continue;
        }
        out.put(e.getName(), jf.getInputStream(e).readAllBytes());
      }
    }
    check("w34f-diff.boot-jar-nonempty", out.size() > 400, "entries=" + out.size());
    bootJarCache = out;
    return new LinkedHashMap<>(bootJarCache);
  }

  /** Link {@code W34F.entry} at the unboxed-int shape and run it to DONE. */
  private static long runIntEntry(Map<String, byte[]> files, String entry, long[] words)
      throws Exception {
    List<String> argReps = words.length == 0 ? List.of() : words.length == 1
        ? List.of("int") : List.of("int", "int");
    Info info = new Linker(files).link("W34F", entry, words.length, argReps, List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  // ------------------------------------------------- synthetic W34F programs

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", 0);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Bignum.Integer");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Bignum.Integer", "d", name, null, -1);
  }

  private static Ident integerFun(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Bignum.Integer");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal",
        "GHC.Internal.Bignum.Integer", "v", name, null, -1);
  }

  private static Constructor integerISConstructor() {
    return new Constructor(conIdent("IS"), integerTycon(), 1, 1, List.of(Rep.INT), null);
  }

  private static Ident integerTycon() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "GHC.Internal.Bignum.Integer");
    m.put("name", "Integer");
    m.put("ns", "t");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "tycon", "ghc-internal",
        "GHC.Internal.Bignum.Integer", "t", "Integer", null, -1);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, integerTycon(), null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, Expr body) {
    return new Bind(new Binder(id, INT, true),
        new Closure("reentrant", "none", List.of(), formals, body, INT, false));
  }

  private static Bind conBox(String name, String value) {
    return new Bind(new Binder(gid("u", "W34F", name), LIFTED, true),
        new ConRhs("", conIdent("IS"), List.of(new LitArg(intLit(value))), List.of()));
  }

  private static Bind thunk(String name, List<Ident> free, Expr body) {
    return new Bind(new Binder(lid(name), LIFTED, false),
        new Closure("updatable", "none", free, List.of(), body, LIFTED, false));
  }

  private static Binder intFormal(String name) {
    return new Binder(lid(name), INT, false);
  }

  private static Bind isBox(String name, Arg payload) {
    return new Bind(new Binder(lid(name), LIFTED, false),
        new ConRhs("", conIdent("IS"), List.of(payload), List.of()));
  }

  /** {@code boxI = IS(i), prod = mul(boxI, C)} shared by every ring entry. */
  private static List<Bind> isBoxIProdLets(String tag) {
    Ident boxI = lid(tag + "-boxI");
    List<Bind> lets = new ArrayList<>();
    lets.add(isBox(tag + "-boxI", new VarArg(lid(tag + "-i"))));
    lets.add(thunk(tag + "-prod", List.of(boxI),
        new App(integerFun("integerMul"),
            List.of(new VarArg(boxI), new VarArg(gid("u", "W34F", "w34fC"))))));
    return lets;
  }

  /** {@code boxS = IS(s)} plus {@link #isBoxIProdLets} for two-word entries. */
  private static List<Bind> isPairLets(String tag) {
    List<Bind> lets = new ArrayList<>();
    lets.add(isBox(tag + "-boxS", new VarArg(lid(tag + "-s"))));
    lets.addAll(isBoxIProdLets(tag));
    return lets;
  }

  private static Bind goRemEntry(String tag) {
    Ident m = lid(tag + "-m");
    Ident d = lid(tag + "-d");
    Expr tail = new OpE(primop("+#"),
        List.of(new VarArg(d), new LitArg(intLit("0"))), INT, null);
    CaseE toInt = new CaseE(
        new App(integerFun("integerToInt#"), List.of(new VarArg(m))),
        new Binder(d, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), tail)));
    CaseE rem = new CaseE(
        new App(integerFun("integerRem"), List.of(new VarArg(gid("u", "W34F", "w34fNeg5")),
            new VarArg(gid("u", "W34F", "w34f8")))),
        new Binder(m, LIFTED, false), algAlt(),
        List.of(new Alt("default", null, null, List.of(), toInt)));
    return fun(gid("u", "W34F", tag), List.of(intFormal(tag + "-dummy")), rem);
  }

  private static void addIntegerExternal(Map<String, External> externals, String name, int arity) {
    Ident id = integerFun(name);
    List<Rep> reps =
        arity == 1 ? List.of(Rep.LIFTED) : List.of(Rep.LIFTED, Rep.LIFTED);
    externals.put(id.key(), new External(id, arity, "function", "", reps, false));
  }

  private static Doc synthDoc(List<Bind> tops) {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Constructor is = integerISConstructor();
    ctors.put(is.id().key(), is);
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    Ident intTc = integerTycon();
    tycons.put(intTc.key(), new TyConEntry(
        intTc,
        List.of(conIdent("IS"), conIdent("IP"), conIdent("IN")),
        List.of(1, 2, 3)));
    Map<String, External> externals = new LinkedHashMap<>();
    addIntegerExternal(externals, "integerAdd", 2);
    addIntegerExternal(externals, "integerMul", 2);
    addIntegerExternal(externals, "integerNegate", 1);
    addIntegerExternal(externals, "integerMod", 2);
    addIntegerExternal(externals, "integerRem", 2);
    addIntegerExternal(externals, "integerToInt#", 1);
    return new Doc("u", "W34F", List.of(), new ArrayList<Item>(List.of(new BindGroup(false, tops))),
        ctors, tycons, externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /** Full differential module: IS (k = 0, 1, 31, 62), IP, IN, rem, bad, neg8. */
  private static Doc synthRingDoc() {
    List<Bind> tops = new ArrayList<>();
    tops.add(conBox("w34fC", "1013904223"));
    tops.add(conBox("w34fHi", "17179869184"));
    tops.add(conBox("w34fLo", "4294967296"));
    tops.add(conBox("w34fMod0", "1"));
    tops.add(conBox("w34fMod1", "2"));
    tops.add(conBox("w34fMod31", "2147483648"));
    tops.add(conBox("w34fMod62", "4611686018427387904"));
    tops.add(conBox("w34fModBad", "2147483647"));
    tops.add(conBox("w34fModNeg8", "-8"));
    tops.add(conBox("w34fNeg5", "-5"));
    tops.add(conBox("w34f8", "8"));
    tops.add(goEntry("goIs0", "integerMod", "w34fMod0",
        List.of(intFormal("goIs0-s"), intFormal("goIs0-i")), isPairLets("goIs0"),
        "goIs0-boxS", "goIs0-prod"));
    tops.add(goEntry("goIs1", "integerMod", "w34fMod1",
        List.of(intFormal("goIs1-s"), intFormal("goIs1-i")), isPairLets("goIs1"),
        "goIs1-boxS", "goIs1-prod"));
    tops.add(goEntry("goIs31", "integerMod", "w34fMod31",
        List.of(intFormal("goIs31-s"), intFormal("goIs31-i")), isPairLets("goIs31"),
        "goIs31-boxS", "goIs31-prod"));
    tops.add(goEntry("goIs62", "integerMod", "w34fMod62",
        List.of(intFormal("goIs62-s"), intFormal("goIs62-i")), isPairLets("goIs62"),
        "goIs62-boxS", "goIs62-prod"));
    List<Bind> ipLets = new ArrayList<>(isBoxIProdLets("goIp"));
    ipLets.add(thunk("goIp-lvl", List.of(),
        new App(integerFun("integerMul"), List.of(new VarArg(gid("u", "W34F", "w34fHi")),
            new VarArg(gid("u", "W34F", "w34fLo"))))));
    tops.add(goEntry("goIp", "integerMod", "w34fMod31", List.of(intFormal("goIp-i")), ipLets,
        "goIp-lvl", "goIp-prod"));
    Ident lvlN = lid("goIn-lvl");
    List<Bind> inLets = new ArrayList<>(isBoxIProdLets("goIn"));
    inLets.add(thunk("goIn-lvl", List.of(),
        new App(integerFun("integerMul"), List.of(new VarArg(gid("u", "W34F", "w34fHi")),
            new VarArg(gid("u", "W34F", "w34fLo"))))));
    inLets.add(thunk("goIn-neg", List.of(lvlN),
        new App(integerFun("integerNegate"), List.of(new VarArg(lvlN)))));
    tops.add(goEntry("goIn", "integerMod", "w34fMod31", List.of(intFormal("goIn-i")), inLets,
        "goIn-neg", "goIn-prod"));
    tops.add(goRemEntry("goRem"));
    tops.add(goEntry("goModBad", "integerMod", "w34fModBad",
        List.of(intFormal("goModBad-s"), intFormal("goModBad-i")), isPairLets("goModBad"),
        "goModBad-boxS", "goModBad-prod"));
    tops.add(goEntry("goModNeg8", "integerMod", "w34fModNeg8",
        List.of(intFormal("goModNeg8-s"), intFormal("goModNeg8-i")), isPairLets("goModNeg8"),
        "goModNeg8-boxS", "goModNeg8-prod"));
    return synthDoc(tops);
  }

  // -------------------------------------------- Check 3: negative guards

  /**
   * Shapes the ring rule must refuse: {@code integerRem} (truncated, not
   * floor) and {@code integerMod} with a non-power-of-two ({@code IS
   * 2147483647}), zero ({@code IS 0}), or negative ({@code IS -8}) modulus.
   * Each runs through the single {@code peephole-licm} pass: no ring
   * rewrite and the call site intact.
   */
  private static void negativeGuards() throws Exception {
    singlePassNoFold(
        synthDoc(List.of(conBox("w34fNeg5", "-5"), conBox("w34f8", "8"), goRemEntry("goNegRem"))),
        "integerRem", "w34f-neg-rem");
    singlePassNoFold(
        synthDoc(List.of(conBox("w34fC", "1013904223"), conBox("w34fModBad", "2147483647"),
            goEntry("goNegBad", "integerMod", "w34fModBad",
                List.of(intFormal("goNegBad-s"), intFormal("goNegBad-i")),
                isPairLets("goNegBad"), "goNegBad-boxS", "goNegBad-prod"))),
        "integerMod", "w34f-neg-badmod");
    singlePassNoFold(
        synthDoc(List.of(conBox("w34fC", "1013904223"), conBox("w34fModNeg8", "-8"),
            goEntry("goNegNeg8", "integerMod", "w34fModNeg8",
                List.of(intFormal("goNegNeg8-s"), intFormal("goNegNeg8-i")),
                isPairLets("goNegNeg8"), "goNegNeg8-boxS", "goNegNeg8-prod"))),
        "integerMod", "w34f-neg-neg8");
    singlePassNoFold(
        synthDoc(List.of(conBox("w34fC", "1013904223"), conBox("w34fModZero", "0"),
            goEntry("goNegZero", "integerMod", "w34fModZero",
                List.of(intFormal("goNegZero-s"), intFormal("goNegZero-i")),
                isPairLets("goNegZero"), "goNegZero-boxS", "goNegZero-prod"))),
        "integerMod", "w34f-neg-zeromod");
  }

  private static void singlePassNoFold(Doc doc, String fun, String tag) throws Exception {
    JstgVerify.verify(doc);
    check(tag + "-verify-pre", true, "");
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(doc, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check(tag + "-verify-post", true, "");
    check(tag + "-no-ring-rewrite", rewrites(ctx, "integer-mod-pow2-ring") == 0,
        "rule fired on " + fun);
    check(tag + "-call-site-intact", countIntegerFunUses(post, fun) == 1,
        "lost " + fun + " call site");
  }

  /**
   * Entry {@code tag(s#, i#)} computing the fixture shape over the ring:
   * {@code toInt#(mod(add(big, mul(IS(i), IS(C))), MOD))} with the result
   * forced through {@code +# 0#}. {@code bigName} and {@code prodName} are
   * let-bound (or top-level) Integer thunks/boxes in the entry scope.
   */
  private static Bind goEntry(String tag, String modFun, String modBox,
      List<Binder> formals, List<Bind> lets, String bigName, String prodName) {
    Ident t = lid(tag + "-t");
    Ident m = lid(tag + "-m");
    Ident d = lid(tag + "-d");
    Expr tail = new OpE(primop("+#"),
        List.of(new VarArg(d), new LitArg(intLit("0"))), INT, null);
    CaseE toInt = new CaseE(
        new App(integerFun("integerToInt#"), List.of(new VarArg(m))),
        new Binder(d, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), tail)));
    CaseE mod = new CaseE(
        new App(integerFun(modFun),
            List.of(new VarArg(t), new VarArg(gid("u", "W34F", modBox)))),
        new Binder(m, LIFTED, false), algAlt(),
        List.of(new Alt("default", null, null, List.of(), toInt)));
    CaseE add = new CaseE(
        new App(integerFun("integerAdd"),
            List.of(new VarArg(lid(bigName)), new VarArg(lid(prodName)))),
        new Binder(t, LIFTED, false), algAlt(),
        List.of(new Alt("default", null, null, List.of(), mod)));
    Expr body = add;
    for (int i = lets.size() - 1; i >= 0; i--) {
      body = new LetE(false, false, List.of(lets.get(i)), body);
    }
    return fun(gid("u", "W34F", tag), formals, body);
  }
}
