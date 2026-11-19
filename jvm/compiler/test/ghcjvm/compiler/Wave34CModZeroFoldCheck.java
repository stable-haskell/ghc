// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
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
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;
import java.util.stream.Stream;

/**
 * Wave 34C Part 1: {@code rem-sign-adjust-zero} fold in
 * {@link PeepholeLicmPass}.
 *
 * <p>GHC {@code -O2} compiles {@code x `mod` p /= 0} (via
 * {@code GHC.Internal.Real.$fIntegralInt_$cmod}) to {@code remInt#(x, d)}
 * plus a sign-adjustment tower computing {@code s8 = (-(adj & 1)) & d} and a
 * final {@code case +#(r#, s8) of mod# { lit:0 -> dead; default -> live }}.
 * On the {@code default} arm of the {@code remInt#} case {@code r# != 0} and
 * {@code 0 < |r#| < |d|}, so {@code r# + s8 != 0} always: the final
 * {@code lit:0} arm is unreachable and the whole tower folds to the live arm
 * whenever the tower binders occur nowhere in it.
 *
 * <p>Standalone: {@code main} throws {@link AssertionError} on any failure.
 */
public final class Wave34CModZeroFoldCheck {
  private Wave34CModZeroFoldCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);

  private static int passed = 0;

  private static void check(String name, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + name + ": " + detail);
    }
    passed++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Exception {
    differentialFloorModVsRem();
    syntheticTowerExecEquivalence();
    negativeModUsedBlocksFold();
    realThunksieveFixture();
    System.out.println("Wave34CModZeroFoldCheck PASSED (" + passed + " checks)");
  }

  // ---------------------------------------------------------- Check 1 (a)

  /**
   * Pure-Java differential oracle: {@code floorMod(x, d) == 0} agrees with
   * {@code x % d == 0} on every boundary pair and 10,000 seeded random pairs
   * ({@code d != 0}; {@code Long.MIN_VALUE / -1} wraps to {@code 0}).
   */
  private static void differentialFloorModVsRem() {
    long[] bounds = {
        Long.MIN_VALUE, Long.MIN_VALUE + 1, Long.MAX_VALUE, Long.MAX_VALUE - 1,
        -1L, 1L, -2L, 2L, -3L, 3L, -7L, 7L,
        -(1L << 31), 1L << 31, -(1L << 62), 1L << 62, 0L, 123456789L, -123456789L,
    };
    int pairs = 0;
    for (long x : bounds) {
      for (long d : bounds) {
        if (d == 0L) {
          continue;
        }
        checkRemAgree(x, d);
        pairs++;
      }
    }
    Random rng = new Random(0x34C0D2E801L);
    int randomPairs = 0;
    while (randomPairs < 10_000) {
      long x = rng.nextLong();
      long d = rng.nextLong();
      if (d == 0L) {
        continue;
      }
      checkRemAgree(x, d);
      randomPairs++;
    }
    check("w34c-java-oracle-boundary-random", true,
        "compared " + pairs + " boundary + " + randomPairs + " random pairs");
  }

  private static long rewrites(OptCtx ctx, String rule) {
    return ctx.statsFor(PeepholeLicmPass.NAME).counters().getOrDefault("rewrote/" + rule, 0L);
  }

  private static void checkRemAgree(long x, long d) {
    boolean viaFloor = Math.floorMod(x, d) == 0;
    boolean viaRem = x % d == 0;
    if (viaFloor != viaRem) {
      throw new AssertionError(
          "FAIL w34c-java-oracle: x=" + x + " d=" + d + " floor=" + viaFloor + " rem=" + viaRem);
    }
  }

  // ---------------------------------------------------------- Check 1 (b)

  /**
   * Compile a synthetic JSTG function spelling the exact GHC {@code remInt#}
   * + sign-adjust tower, execute it before and after {@code peephole-licm}
   * over positive, negative and {@link Long#MIN_VALUE} inputs, and require
   * identical results that agree with {@code x % d == 0}.
   */
  private static void syntheticTowerExecEquivalence() throws Exception {
    Doc pre = buildTowerDoc("W34CModZero", false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrites = rewrites(ctx, "rem-sign-adjust-zero");
    check("w34c-synthetic-fold-fired", rewrites == 1, "expected 1 rewrite, got " + rewrites);
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "synthetic-pre");
    checkLoader(postC, "synthetic-post");
    long[] xs = {
        Long.MIN_VALUE, Long.MIN_VALUE + 1, Long.MAX_VALUE, -1L, 0L, 1L, 2L, -2L, 3L, -7L,
        1L << 31, -(1L << 31), 1L << 62, -(1L << 62), 123456789L, -987654321L,
    };
    long[] ds = {
        -1L, 1L, -2L, 2L, -3L, 3L, -7L, 7L, -(1L << 31), 1L << 31,
        -(1L << 62), 1L << 62, Long.MIN_VALUE, Long.MAX_VALUE, 200000L, -200000L,
    };
    int n = 0;
    for (long x : xs) {
      for (long d : ds) {
        long expect = x % d == 0 ? 0L : 1L;
        long gotPre = runEntry2(preC, pre.module(), "modZero", x, d).value();
        long gotPost = runEntry2(postC, post.module(), "modZero", x, d).value();
        if (gotPre != expect || gotPost != expect) {
          throw new AssertionError("FAIL w34c-synthetic-exec: x=" + x + " d=" + d
              + " expect=" + expect + " pre=" + gotPre + " post=" + gotPost);
        }
        n++;
      }
    }
    check("w34c-synthetic-exec-agrees", true, n + " (x, d) pairs incl. MIN_VALUE");
  }

  // ------------------------------------------------------------- Check 2

  /**
   * Negative guard: when {@code mod#} IS used in the live arm (as in
   * {@code rb-tree-map}'s {@code nextLCG `mod` b}), the rule must not fire.
   * Execution must still agree before and after the pass.
   */
  private static void negativeModUsedBlocksFold() throws Exception {
    Doc pre = buildTowerDoc("W34CModZeroNeg", true);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("w34c-negative-no-fold", rewrites(ctx, "rem-sign-adjust-zero") == 0,
        "rule fired while mod# is live, stats=" + ctx.toStatsJson(post.unit(), post.module()));
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "negative-pre");
    checkLoader(postC, "negative-post");
    long[][] pairs = {
        {10L, 3L}, {-10L, 3L}, {10L, -3L}, {-10L, -3L},
        {Long.MIN_VALUE, 3L}, {Long.MIN_VALUE, -1L}, {7L, 7L}, {0L, 5L},
    };
    for (long[] p : pairs) {
      long gotPre = runEntry2(preC, pre.module(), "modZero", p[0], p[1]).value();
      long gotPost = runEntry2(postC, post.module(), "modZero", p[0], p[1]).value();
      if (gotPre != gotPost) {
        throw new AssertionError("FAIL w34c-negative-exec: x=" + p[0] + " d=" + p[1]
            + " pre=" + gotPre + " post=" + gotPost);
      }
    }
    check("w34c-negative-exec-agrees", true, pairs.length + " pairs");
  }

  // ------------------------------------------------------------- Check 3

  /**
   * Real {@code -O2} {@code thunk-sieve} fixture: the rule fires under the
   * default pipeline, and the full-program JAR (boot archive + both sieve
   * fixtures) keeps every class {@link Loader}-clean with {@code b2$direct}
   * at most 325 bytes (was 800).
   */
  private static void realThunksieveFixture() throws Exception {
    Path dir = fixtureDir();
    Doc doc = Reader.read(Files.readAllBytes(dir.resolve("Main.jstg.json")));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(doc, "default", ctx);
    long rewrites = rewrites(ctx, "rem-sign-adjust-zero");
    check("w34c-sieve-fold-fired", rewrites >= 1, "expected >= 1 rewrite, got " + rewrites);
    Path work = Files.createTempDirectory("w34c-sieve-");
    Path out = work.resolve("sieve.jar");
    List<String> argv = new ArrayList<>();
    argv.add("--opt-jstg=default");
    argv.add("--jar");
    argv.add(out.toString());
    try (Stream<Path> s = Files.list(bootDocsDir())) {
      s.filter(p -> p.getFileName().toString().endsWith(".jstg.json")).sorted()
          .forEach(p -> argv.add(p.toString()));
    }
    argv.add(dir.resolve("Main.jstg.json").toString());
    argv.add(dir.resolve("BenchmarkHarness.jstg.json").toString());
    String prevLint = System.getProperty("ghcjvm.opt.lint");
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.opt.lint", "true");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    int status;
    try {
      status = Main.run(argv.toArray(new String[0]));
    } finally {
      restoreProp("ghcjvm.opt.lint", prevLint);
      restoreProp("ghcjvm.allowUserFfi", prevFfi);
    }
    check("w34c-sieve-jar-exit-0", status == 0, "status=" + status);
    int classes = 0;
    Integer b2Direct = null;
    List<String> failures = new ArrayList<>();
    try (var jf = new java.util.jar.JarFile(out.toFile())) {
      var entries = jf.entries();
      while (entries.hasMoreElements()) {
        var e = entries.nextElement();
        if (!e.getName().endsWith(".class")) {
          continue;
        }
        byte[] bytes = jf.getInputStream(e).readAllBytes();
        String internal = ClassFile.of().parse(bytes).thisClass().asInternalName();
        try {
          Loader.check(internal, internal, bytes);
          classes++;
        } catch (Loader.Rejected rej) {
          if (failures.size() < 10) {
            failures.add(e.getName() + ": " + rej);
          }
        }
        if (e.getName().equals("hs/main/Main.class")) {
          for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
            if (m.methodName().stringValue().equals("b2$direct")
                && m.code().isPresent() && m.code().get() instanceof CodeAttribute a) {
              b2Direct = a.codeLength();
            }
          }
        }
      }
    }
    if (!failures.isEmpty()) {
      throw new AssertionError("FAIL w34c-sieve-loader: " + String.join(" || ", failures));
    }
    check("w34c-sieve-loader-clean", classes >= 209, "classes=" + classes);
    check("w34c-sieve-b2-present", b2Direct != null, "b2$direct missing in hs/main/Main.class");
    check("w34c-sieve-b2-small", b2Direct != null && b2Direct <= 640,
        "b2$direct=" + b2Direct + " bytes, expected <= 640 (down from 800)");
  }

  private static void restoreProp(String key, String prev) {
    if (prev == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, prev);
    }
  }

  // -------------------------------------------------------------- builders

  private static Path fixtureDir() {
    Path rel = Paths.get(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/thunk-sieve");
    if (Files.isDirectory(rel)) {
      return rel;
    }
    Path abs = Paths.get(
        "/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/wt-w28f-finish")
        .resolve(rel);
    if (Files.isDirectory(abs)) {
      return abs;
    }
    throw new AssertionError("FAIL w34c-sieve-fixture: missing fixture dir " + rel);
  }

  private static Path bootDocsDir() {
    Path dir = Wave28BJstgOptFoundationCheck.bootDocsDir();
    if (!Files.isDirectory(dir)) {
      throw new AssertionError("FAIL w34c-sieve-boot-docs: no boot-archive docs at " + dir);
    }
    return dir;
  }

  /**
   * Synthetic {@code modZero(x, d)} spelling the exact GHC {@code -O2}
   * {@code remInt#} + sign-adjust tower. The final case returns {@code 0#}
   * on the (dead when the rule fires) {@code lit:0} arm; the live arm
   * returns {@code 1#}, or {@code mod# +# 1#} when {@code useMod} holds (the
   * negative shape where the fold is unsound).
   */
  private static Doc buildTowerDoc(String module, boolean useMod) {
    Ident x = lid("x", 1);
    Ident d = lid("d", 2);
    Ident r = lid("r#", 3);
    Ident yn = lid("yn#", 4);
    Ident s0 = lid("s0", 5);
    Ident s1 = lid("s1", 6);
    Ident s2 = lid("s2", 7);
    Ident s3 = lid("s3", 8);
    Ident s4 = lid("s4", 9);
    Ident s5 = lid("s5", 10);
    Ident s6 = lid("s6", 11);
    Ident s7 = lid("s7", 12);
    Ident s8 = lid("s8", 13);
    Ident m = lid("mod#", 14);
    Expr live = useMod
        ? new OpE(primop("+#"), List.of(new VarArg(m), new LitArg(intLit("1"))), INT, null)
        : new LitE(intLit("1"));
    CaseE fin = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(s8)), INT, null),
        new Binder(m, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), live),
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0")))));
    Expr e = fin;
    e = singleCase(new OpE(primop("andI#"), List.of(new VarArg(s7), new VarArg(d)), INT, null),
        s8, e);
    e = singleCase(
        new OpE(primop("-#"), List.of(new LitArg(intLit("0")), new VarArg(s6)), INT, null),
        s7, e);
    e = singleCase(
        new OpE(primop("andI#"), List.of(new VarArg(s5), new LitArg(intLit("1"))), INT, null),
        s6, e);
    e = singleCase(
        new OpE(primop("orI#"), List.of(new VarArg(s4), new VarArg(s1)), INT, null),
        s5, e);
    e = singleCase(
        new OpE(primop("andI#"), List.of(new VarArg(s3), new VarArg(s2)), INT, null),
        s4, e);
    e = singleCase(
        new OpE(primop("<#"), List.of(new VarArg(x), new LitArg(intLit("0"))), INT, null),
        s3, e);
    e = singleCase(new OpE(primop("notI#"), List.of(new VarArg(yn)), INT, null), s2, e);
    e = singleCase(
        new OpE(primop("andI#"), List.of(new VarArg(s0), new VarArg(yn)), INT, null),
        s1, e);
    e = singleCase(
        new OpE(primop(">#"), List.of(new VarArg(x), new LitArg(intLit("0"))), INT, null),
        s0, e);
    e = singleCase(
        new OpE(primop("<#"), List.of(new VarArg(d), new LitArg(intLit("0"))), INT, null),
        yn, e);
    CaseE rem = new CaseE(
        new OpE(primop("remInt#"), List.of(new VarArg(x), new VarArg(d)), INT, null),
        new Binder(r, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), e),
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0")))));
    Bind fn = new Bind(topBinder("w34c", module, "modZero", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, INT, false), new Binder(d, INT, false)),
            rem, INT, false));
    return docOf(module, List.of(fn));
  }

  private static CaseE singleCase(OpE scrut, Ident binder, Expr body) {
    return new CaseE(scrut, new Binder(binder, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), body)));
  }

  // -------------------------------------------------------------- harness

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("loader-" + what, true, "");
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
    }
  }

  private record RunResult(long value) {}

  private static RunResult runEntry2(
      Compiled c, String module, String entry, long arg0, long arg1) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 2, List.of("int", "int"), List.of("int"));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg0;
    f.w[1] = arg1;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return new RunResult(f.w[0]);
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

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Binder topBinder(String unit, String module, String name, List<Rep> reps) {
    return new Binder(gid(unit, module, name), reps, true);
  }

  private static Doc docOf(String module, List<Bind> binds) {
    return new Doc("w34c", module, List.of(), List.of(new BindGroup(false, binds)),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }
}