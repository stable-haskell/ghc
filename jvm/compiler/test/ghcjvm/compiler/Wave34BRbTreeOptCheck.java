// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;

/**
 * Wave 34B Gate-1: {@code rb-tree-map} JSTG optimizations.
 *
 * <p>Check 1 runs the real {@code -O2} {@code rb-tree-map} fixture through
 * {@code JstgOpt} (lint on) and asserts both W34B rewrites fire on
 * {@code Main} ({@code sink-base-case-thunk} on {@code peephole-licm},
 * {@code strict-consumed-map} on {@code stream-fold}), then compiles
 * {@code Main + BenchmarkHarness} to a temp JAR, {@link Loader#check}s every
 * class, and asserts {@code Main} carries {@code >= 11} {@code $jvmDirect}
 * worker methods.
 *
 * <p>Check 2 guards soundness (fail-closed): a two-branch recursion that
 * calls itself twice on one path must refuse {@code sink-base-case-thunk},
 * and a {@code head}-only consumer of a local {@code map} must refuse
 * {@code strict-consumed-map}.
 */
public final class Wave34BRbTreeOptCheck {
  private Wave34BRbTreeOptCheck() {}

  private static int checks = 0;
  private static final List<String> failures = new ArrayList<>();

  private static void check(boolean cond, String name) {
    checks++;
    if (!cond) {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void ok(String name) {
    checks++;
  }

  private static void fail(String name, String detail) {
    checks++;
    failures.add(name + " :: " + detail);
    System.out.println("FAIL " + name + " :: " + detail);
  }

  public static void main(String[] args) throws Exception {
    realRbTreeMapFixture();
    if (!failures.isEmpty()) {
      throw report();
    }
    negativeGuards();
    if (!failures.isEmpty()) {
      throw report();
    }
    System.out.println("ok wave34b-rbtree-checks=" + checks);
  }

  private static AssertionError report() {
    return new AssertionError("wave34b-rbtree failures=" + failures.size()
        + " checks=" + checks + " :: " + String.join("; ", failures));
  }

  // ------------------------------------------------------------ JSTG harness

  private static final String M = "NegW34B";
  private static final String U = "u";

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", U);
    return new Ident(Json.render(m), "binding", U, M, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", U);
    return new Ident(Json.render(m), "binding", U, null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", U);
    return new Ident(Json.render(m), "constructor", U, M, "d", name, null, -1);
  }

  private static Ident intTycon() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "GHC.Types");
    m.put("name", "Int");
    m.put("ns", "t");
    m.put("unit", "ghc-prim");
    return new Ident(Json.render(m), "tycon", "ghc-prim", "GHC.Types", "t",
        "Int", null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static AltType alg() {
    return new AltType("alg", 0, null, null);
  }

  private record Ctors(Ident e, Ident t, Ident nil, Ident cons, Ident ihash,
      Map<String, Constructor> table) {}

  private static Ctors ctors() {
    Ident e = conIdent("E");
    Ident t = conIdent("T");
    Ident nil = conIdent("[]");
    Ident cons = conIdent(":");
    Ident ihash = conIdent("I#");
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(e.key(), new Constructor(e, null, 0, 0, List.of(), null));
    table.put(t.key(),
        new Constructor(t, null, 1, 3, List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), null));
    table.put(nil.key(), new Constructor(nil, null, 0, 0, List.of(), null));
    table.put(cons.key(), new Constructor(cons, null, 1, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    table.put(ihash.key(), new Constructor(ihash, null, 1, 1,
        List.of(Rep.INT), null));
    return new Ctors(e, t, nil, cons, ihash, table);
  }

  private static Doc docOf(List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc(U, M, List.of(), List.of(new BindGroup(false, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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

  // -------------------------------- Check 1: real -O2 rb-tree-map fixture

  private static void realRbTreeMapFixture() throws Exception {
    Path bootDocsDir = firstExisting(".build/boot-archive/docs",
        "../../.build/boot-archive/docs");
    check(bootDocsDir != null && Files.isDirectory(bootDocsDir),
        "w34b-rbtree.boot-docs-present");
    Path fixtureMain = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/rb-tree-map/Main.jstg.json",
        "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/rb-tree-map"
            + "/Main.jstg.json");
    Path harnessPath = firstExisting(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/rb-tree-map/BenchmarkHarness.jstg.json",
        "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/rb-tree-map"
            + "/BenchmarkHarness.jstg.json");
    check(fixtureMain != null, "w34b-rbtree.fixture-present");
    check(harnessPath != null, "w34b-rbtree.harness-present");
    if (fixtureMain == null || harnessPath == null || bootDocsDir == null) {
      return;
    }
    Doc mainDoc = Reader.read(Files.readAllBytes(fixtureMain));
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt;
    try {
      opt = JstgOpt.run(mainDoc, "default", ctx);
      ok("w34b-rbtree.opt-runs-lint-clean");
    } catch (Exception e) {
      fail("w34b-rbtree.opt-runs-lint-clean", String.valueOf(e));
      return;
    }
    try {
      JstgVerify.verify(opt);
      ok("w34b-rbtree.opt-verify-post");
    } catch (Exception e) {
      fail("w34b-rbtree.opt-verify-post", String.valueOf(e));
      return;
    }
    long sink = ctx.statsFor("peephole-licm").counters()
        .getOrDefault("rewrote/sink-base-case-thunk", 0L);
    long strict = ctx.statsFor("stream-fold").counters()
        .getOrDefault("rewrote/strict-consumed-map", 0L);
    System.out.println("info w34b-rbtree.main sink-base-case-thunk=" + sink
        + " strict-consumed-map=" + strict);
    check(sink >= 1, "w34b-rbtree.main-sink-fires");
    check(strict >= 1, "w34b-rbtree.main-strict-fires");

    Path work = Files.createTempDirectory("w34b-rb-tree-map-");
    Path jar = work.resolve("rb-tree-map.jar");
    List<String> argv = new ArrayList<>(List.of("--opt-jstg=default", "--jar",
        jar.toString(), "--boot-docs", bootDocsDir.toString(), fixtureMain.toString()));
    argv.add(harnessPath.toString());
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "w34b-rbtree.real-compile");
    if (status != 0) {
      return;
    }
    Map<String, byte[]> app = new LinkedHashMap<>();
    try (JarFile jf = new JarFile(jar.toFile())) {
      java.util.Enumeration<JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        JarEntry je = en.nextElement();
        if (je.getName().endsWith(".class")) {
          app.put(je.getName(), jf.getInputStream(je).readAllBytes());
        }
      }
    } catch (Exception e) {
      fail("w34b-rbtree.real-jar", String.valueOf(e));
      return;
    }
    byte[] mainClass = null;
    for (Map.Entry<String, byte[]> e : app.entrySet()) {
      String className = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        Loader.check(className, className, e.getValue());
      } catch (Loader.Rejected ex) {
        fail("w34b-rbtree.loader-check", className + ": " + ex.getMessage());
        return;
      }
      if (e.getKey().endsWith("Main.class") && mainClass == null) {
        mainClass = e.getValue();
      }
    }
    ok("w34b-rbtree.loader-check");
    check(mainClass != null, "w34b-rbtree.main-class-present");
    if (mainClass == null) {
      return;
    }
    int direct = 0;
    for (MethodModel m : ClassFile.of().parse(mainClass).methods()) {
      String name = m.methodName().stringValue();
      if (name.matches("b\\d+\\$jvmDirect") || name.matches("jd\\d+\\$jvmDirect")) {
        direct++;
      }
    }
    System.out.println("info w34b-rbtree.main-jvmDirect=" + direct);
    check(direct >= 11, "w34b-rbtree.main-jvmDirect-ge-11");
  }

  // -------------------------------- Check 2: fail-closed refusal guards

  private static void negativeGuards() {
    negSinkTwoBranch();
    negHeadConsumer();
  }

  /**
   * (2a) Two-branch recursion: {@code ins} calls itself on both subtrees on
   * one path ({@code case (ins l k) of _ -> ins r k}), so the floated base
   * thunk must NOT sink.
   */
  private static void negSinkTwoBranch() {
    try {
      Ctors ct = ctors();
      Ident ins = lid("insA");
      Ident t = lid("tA");
      Ident x = lid("xA");
      Ident k = lid("kA");
      Ident t2 = lid("t2A");
      Ident k2 = lid("k2A");
      Ident l = lid("lA");
      Ident xf = lid("xfA");
      Ident r = lid("rA");
      Ident w = lid("wA");
      Ident wild = lid("wildA");
      Closure thunkCl = new Closure("updatable", "current", List.of(), List.of(),
          new LitE(intLit("0")), List.of(Rep.INT), false);
      Expr tArm = new CaseE(new App(ins, List.of(new VarArg(l), new VarArg(k2))),
          localBinder(w, INT), alg(),
          List.of(new Alt("default", null, null, List.of(),
              new App(ins, List.of(new VarArg(r), new VarArg(k2))))));
      Expr insBody = new CaseE(new App(t2, List.of()), localBinder(wild, LIFTED),
          alg(),
          List.of(
              new Alt("data", ct.e(), null, List.of(), new App(t, List.of())),
              new Alt("data", ct.t(), null,
                  List.of(localBinder(l, LIFTED), localBinder(xf, LIFTED),
                      localBinder(r, LIFTED)),
                  tArm)));
      Closure insCl = new Closure("reentrant", "current", List.of(t, ins),
          List.of(localBinder(t2, LIFTED), localBinder(k2, LIFTED)),
          insBody, List.of(Rep.INT), false);
      Expr entryBody = new LetE(false, false,
          List.of(new Bind(localBinder(t, INT), thunkCl)),
          new LetE(false, true,
              List.of(new Bind(localBinder(ins, LIFTED), insCl)),
              new App(ins, List.of(new VarArg(x), new VarArg(k)))));
      Bind entry = new Bind(topBinder(gid("entryA"), List.of(Rep.INT)),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(x, LIFTED), localBinder(k, LIFTED)),
              entryBody, List.of(Rep.INT), false));
      Doc doc = docOf(List.of(entry), ct.table());
      try {
        JstgVerify.verify(doc);
        ok("w34b-rbtree.neg-sink-verify-pre");
      } catch (Exception e) {
        fail("w34b-rbtree.neg-sink-verify-pre", String.valueOf(e));
        return;
      }
      OptCtx ctx = new OptCtx(true, 4);
      JstgOpt.run(doc, "peephole-licm", ctx);
      long rewrote = ctx.statsFor("peephole-licm").counters()
          .getOrDefault("rewrote/sink-base-case-thunk", 0L);
      System.out.println("info w34b-rbtree.neg-sink rewrote=" + rewrote);
      check(rewrote == 0, "w34b-rbtree.neg-sink-two-branch-refused");
    } catch (Throwable th) {
      fail("w34b-rbtree.neg-sink-two-branch-refused", String.valueOf(th));
    }
  }

  /**
   * (2b) Non-strict {@code head} consumer of a local {@code map}: the map
   * definition matches, but the consumer only inspects the first cell and
   * never traverses {@code t}, so {@code strict-consumed-map} must NOT fire.
   */
  private static void negHeadConsumer() {
    try {
      Ctors ct = ctors();
      Ident map = lid("go1map");
      Ident ds = lid("dsB");
      Ident src = lid("srcB");
      Ident keys = lid("keysB");
      Ident y = lid("yB");
      Ident ys = lid("ysB");
      Ident hs = lid("hsB");
      Ident ts = lid("tsB");
      Ident loop = lid("go2");
      Ident ks = lid("ksB");
      Ident wmap = lid("wmapB");
      Ident wloop = lid("wloopB");
      Ident h = lid("hB");
      Ident t = lid("tB");
      Ident hb = lid("hbB");
      Ident yb = lid("ybB");
      Ident v = lid("vB");
      Expr headBody = new CaseE(new App(y, List.of()), localBinder(yb, LIFTED),
          new AltType("alg", 1, intTycon(), null),
          List.of(new Alt("data", ct.ihash(), null, List.of(localBinder(v, INT)),
              new ConE(ct.ihash(), List.of(new VarArg(v)),
                  List.of(List.of(Rep.INT))))));
      Closure headCl = new Closure("updatable", "current", List.of(y), List.of(),
          headBody, List.of(Rep.LIFTED), false);
      Closure tailCl = new Closure("updatable", "current", List.of(map, ys),
          List.of(), new App(map, List.of(new VarArg(ys))),
          List.of(Rep.LIFTED), false);
      Expr consTail = new ConE(ct.cons(),
          List.of(new VarArg(hs), new VarArg(ts)),
          List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)));
      LetE l2 = new LetE(false, false,
          List.of(new Bind(localBinder(ts, LIFTED), tailCl)), consTail);
      LetE l1 = new LetE(false, false,
          List.of(new Bind(localBinder(hs, LIFTED), headCl)), l2);
      CaseE mapCase = new CaseE(new App(ds, List.of()), localBinder(wmap, LIFTED),
          alg(),
          List.of(
              new Alt("data", ct.nil(), null, List.of(),
                  new ConE(ct.nil(), List.of(), List.of())),
              new Alt("data", ct.cons(), null,
                  List.of(localBinder(y, LIFTED), localBinder(ys, LIFTED)), l1)));
      Closure mapCl = new Closure("reentrant", "current", List.of(map),
          List.of(localBinder(ds, LIFTED)), mapCase, List.of(Rep.LIFTED), false);
      Expr consArm = new CaseE(new App(h, List.of()), localBinder(hb, LIFTED),
          alg(),
          List.of(new Alt("default", null, null, List.of(),
              new App(hb, List.of()))));
      CaseE loopCase = new CaseE(new App(ks, List.of()), localBinder(wloop, LIFTED),
          alg(),
          List.of(
              new Alt("data", ct.nil(), null, List.of(), new LitE(intLit("0"))),
              new Alt("data", ct.cons(), null,
                  List.of(localBinder(h, LIFTED), localBinder(t, LIFTED)), consArm)));
      Closure loopCl = new Closure("reentrant", "current", List.of(),
          List.of(localBinder(ks, LIFTED)), loopCase, List.of(Rep.INT), false);
      Expr consumer = new LetE(true, false,
          List.of(new Bind(localBinder(loop, LIFTED), loopCl)),
          new App(loop, List.of(new VarArg(keys))));
      CaseE callCase = new CaseE(new App(map, List.of(new VarArg(src))),
          localBinder(keys, LIFTED), alg(),
          List.of(new Alt("default", null, null, List.of(), consumer)));
      Expr entryBody = new LetE(false, true,
          List.of(new Bind(localBinder(map, LIFTED), mapCl)), callCase);
      Bind entry = new Bind(topBinder(gid("entryB"), List.of(Rep.INT)),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(src, LIFTED)), entryBody, List.of(Rep.INT), false));
      Doc doc = docOf(List.of(entry), ct.table());
      try {
        JstgVerify.verify(doc);
        ok("w34b-rbtree.neg-head-verify-pre");
      } catch (Exception e) {
        fail("w34b-rbtree.neg-head-verify-pre", String.valueOf(e));
        return;
      }
      OptCtx ctx = new OptCtx(true, 4);
      JstgOpt.run(doc, "stream-fold", ctx);
      long matched = ctx.statsFor("stream-fold").counters()
          .getOrDefault("matched/strict-consumed-map", 0L);
      long rewrote = ctx.statsFor("stream-fold").counters()
          .getOrDefault("rewrote/strict-consumed-map", 0L);
      System.out.println("info w34b-rbtree.neg-head matched=" + matched
          + " rewrote=" + rewrote);
      check(matched >= 1, "w34b-rbtree.neg-head-map-def-matches");
      check(rewrote == 0, "w34b-rbtree.neg-head-consumer-refused");
    } catch (Throwable th) {
      fail("w34b-rbtree.neg-head-consumer-refused", String.valueOf(th));
    }
  }
}
