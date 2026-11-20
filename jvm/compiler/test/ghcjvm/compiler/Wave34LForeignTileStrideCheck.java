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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.StreamFoldFusionPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.reflect.Field;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 34L: foreign tile stride ({@code sff_jtile}) acceptance.
 *
 * <p>Covers the {@code FOREIGN_TILE_STRIDE} / {@code FOREIGN_TILE_MAX_SAFE}
 * emission contract in {@link StreamFoldFusionPass#tryOutlineForeignTile} and
 * end-to-end execution of tiled foreign counted loops across edge trip
 * counts, matching the untiled ({@code --opt-jstg=none}) oracle bit-for-bit:
 * empty/singleton spans, {@code STRIDE - 1}, {@code STRIDE},
 * {@code STRIDE + 1}, {@code 2 * STRIDE + 7}, negative-to-positive spans, and
 * the {@code Long.MAX_VALUE - STRIDE - 1 .. Long.MAX_VALUE} overflow-free
 * boundary (no wraparound; the dispatch guard keeps {@code idx +# STRIDE}
 * exact).
 *
 * <p>Standalone: {@code main} throws {@link AssertionError} on any failure.
 */
public final class Wave34LForeignTileStrideCheck {
  private Wave34LForeignTileStrideCheck() {}

  private static int passed;
  private static int total;

  private static void ok(String name) {
    total++;
    passed++;
    System.out.println("ok - " + name);
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (!cond) {
      throw new AssertionError("FAILED: " + name + " :: " + detail);
    }
    passed++;
    System.out.println("ok - " + name);
  }

  private static String firstExisting(String... candidates) {
    for (String c : candidates) {
      Path p = Paths.get(c);
      if (Files.exists(p)) {
        return p.toString();
      }
    }
    throw new AssertionError(
        "FAILED: inputs :: missing candidate " + String.join(" / ", candidates));
  }

  private static Path workDir(String tag) throws Exception {
    Path w = Files.createTempDirectory(tag);
    w.toFile().deleteOnExit();
    return w;
  }

  private static String bootDocs() {
    return firstExisting(".build/boot-archive/docs", "../../.build/boot-archive/docs");
  }

  private static String closureDocs() {
    return firstExisting(".build/testsuite-closure", "../../.build/testsuite-closure");
  }

  private static String bootJar() {
    return firstExisting(
        ".build/boot-archive/boot-archive.jar", "../../.build/boot-archive.jar");
  }

  // ------------------------------------------------------------ stride veil

  /** Reflective read so the test tracks the tuned constant without drift. */
  private static long foreignTileStride() throws Exception {
    Field f = StreamFoldFusionPass.class.getDeclaredField("FOREIGN_TILE_STRIDE");
    f.setAccessible(true);
    return f.getLong(null);
  }

  private static long foreignTileMaxSafe() throws Exception {
    Field f = StreamFoldFusionPass.class.getDeclaredField("FOREIGN_TILE_MAX_SAFE");
    f.setAccessible(true);
    return f.getLong(null);
  }

  // ------------------------------------------------------- synthetic kernel

  private static int ordSeq;

  private static Ident locId(String name) {
    int o = ordSeq++;
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", o);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, o);
  }

  private static Ident sloId(String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "w34l");
    return new Ident(Json.render(m), "binding", "w34l", mod, "v", name, null, -1);
  }

  private static Ident wCon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", name, null, -1);
  }

  private static Ident wTy(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "t");
    m.put("ty", "tycon");
    return new Ident(Json.render(m), "tycon", "ghc-internal",
        "GHC.Internal.Types", "t", name, null, -1);
  }

  private static Lit intL(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt(Rep rep) {
    return new AltType("prim", 0, null, rep);
  }

  private static Ident mksoloId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", "MkSolo#");
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", "MkSolo#", null, -1);
  }

  private static Ident voidTokId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "void#");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Prim",
        "v", "void#", null, -1);
  }

  /**
   * Synthetic counted loop in the exact frontend join shape: a
   * {@code let-no-escape} join exit plus a self-recursive counter worker
   * whose step sequences one {@code getNumberOfProcessors} foreign call
   * (pure Java intercept, no native library) through a {@code multi} case
   * over {@code MkSolo#}. Entry {@code (lo, bound)} covers arbitrary
   * counter spans, including negative and near-{@code MAX} ranges.
   */
  private static Doc buildSpanLoopDoc(String entry) {
    ordSeq = 0;
    String sm = "W34L";
    String su = "w34l";
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(mksoloId().key(),
        new Constructor(mksoloId(), wTy("Solo#"), 1, 1, null, "tuple"));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(wTy("Solo#").key(),
        new TyConEntry(wTy("Solo#"), List.of(mksoloId()), List.of(1)));
    Map<String, External> exts = new LinkedHashMap<>();
    Ident voidTok = voidTokId();
    exts.put(voidTok.key(),
        new External(voidTok, 0, "absent", "other", List.of(), false));
    Ident jId = locId("j");
    Ident goId = locId("go");
    Ident pId = locId("r");
    Ident idxId = locId("idx");
    Ident accId = locId("acc");
    Ident bndId = locId("bound");
    Ident loId = locId("lo");
    Ident hiId = locId("hi");
    Ident wH = locId("wh");
    Ident wF = locId("wf");
    Ident w32 = locId("w32");
    Ident wW = locId("w1");
    Ident vV = locId("v");
    Ident accP = locId("accp");
    Ident idxP = locId("idxp");
    Expr stepTail = new App(goId,
        List.of(new VarArg(idxP), new VarArg(accP), new VarArg(bndId)));
    Expr bumpIdx = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(idxId), new LitArg(intL("1"))),
            List.of(Rep.INT), null),
        new Binder(idxP, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), stepTail)));
    Expr bumpAcc = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(accId), new VarArg(vV)),
            List.of(Rep.INT), null),
        new Binder(accP, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), bumpIdx)));
    Expr getV = new CaseE(
        new OpE(primop("word2Int#"), List.of(new VarArg(wW)),
            List.of(Rep.INT), null),
        new Binder(vV, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), bumpAcc)));
    Expr getW = new CaseE(
        new OpE(primop("word32ToWord#"), List.of(new VarArg(w32)),
            List.of(Rep.WORD), null),
        new Binder(wW, List.of(Rep.WORD), false), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), getV)));
    Op gnp = new Op("foreign", "getNumberOfProcessors", null,
        "ccall", "unsafe", "static", true);
    Expr stepInner = new CaseE(
        new OpE(gnp, List.of(new VarArg(voidTok)), List.of(Rep.WORD32), null),
        new Binder(wF, List.of(Rep.WORD32), false),
        new AltType("multi", 1, null, null),
        List.of(new Alt("data", mksoloId(), null,
            List.of(new Binder(w32, List.of(Rep.WORD32), false)), getW)));
    Expr header = new CaseE(
        new OpE(primop(">=#"),
            List.of(new VarArg(idxId), new VarArg(bndId)),
            List.of(Rep.INT), null),
        new Binder(wH, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(
            new Alt("default", null, null, List.of(), stepInner),
            new Alt("lit", null, intL("1"), List.of(),
                new App(jId, List.of(new VarArg(accId))))));
    Closure jCl = new Closure("jumped-to", "none", List.of(),
        List.of(new Binder(pId, List.of(Rep.INT), false)),
        new App(pId, List.of()), List.of(Rep.INT), false);
    Closure goCl = new Closure("jumped-to", "none", List.of(goId, jId),
        List.of(new Binder(idxId, List.of(Rep.INT), false),
            new Binder(accId, List.of(Rep.INT), false),
            new Binder(bndId, List.of(Rep.INT), false)),
        header, List.of(Rep.INT), false);
    Expr callGo = new App(goId, List.of(new VarArg(loId),
        new LitArg(intL("0")), new VarArg(hiId)));
    Expr runBody = new LetE(true, false,
        List.of(new Bind(new Binder(jId, List.of(Rep.LIFTED), false), jCl)),
        new LetE(true, true,
            List.of(new Bind(new Binder(goId, List.of(Rep.LIFTED), false), goCl)),
            callGo));
    Bind runBind = new Bind(
        new Binder(sloId(sm, entry), List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(loId, List.of(Rep.INT), false),
                new Binder(hiId, List.of(Rep.INT), false)),
            runBody, List.of(Rep.INT), false));
    return new Doc(su, sm, List.of(), List.of(new BindGroup(false, List.of(runBind))),
        ctors, tycons, exts,
        new Interface("34a70000000000000000000000000034", Map.of()));
  }

  // ---------------------------------------------------------------- harness

  private interface RunnableWithException {
    void run() throws Exception;
  }

  private static void withProperty(String key, String value, RunnableWithException body)
      throws Exception {
    String prev = System.getProperty(key);
    if (value == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, value);
    }
    try {
      body.run();
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
    }
  }

  private static Map<String, byte[]> jarEntries(Path jar) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (!e.isDirectory()
            && (e.getName().endsWith(".class") || e.getName().endsWith(".link.json"))) {
          try (var in = jf.getInputStream(e)) {
            entries.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return entries;
  }

  private static Map<String, byte[]> cachedBootEntries;

  private static Map<String, byte[]> withBoot(Map<String, byte[]> app, String bootJar)
      throws Exception {
    if (cachedBootEntries == null) {
      Map<String, byte[]> boot = new LinkedHashMap<>();
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(Path.of(bootJar).toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          if (!e.isDirectory() && !e.getName().startsWith("META-INF/")) {
            try (var in = jf.getInputStream(e)) {
              boot.putIfAbsent(e.getName(), in.readAllBytes());
            }
          }
        }
      }
      cachedBootEntries = boot;
    }
    Map<String, byte[]> merged = new LinkedHashMap<>(cachedBootEntries);
    merged.putAll(app);
    return merged;
  }

  private static Path compileDoc(Doc doc, String opt, Path work, String tag) throws Exception {
    Path json = work.resolve(tag + ".jstg.json");
    Files.writeString(json, Writer.write(doc));
    Path jar = work.resolve(tag + ".jar");
    List<String> argv = new ArrayList<>(List.of(
        "--opt-jstg=" + opt,
        "--jar", jar.toString(),
        "--boot-docs", bootDocs(),
        "--boot-docs", closureDocs(),
        json.toString()));
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, tag + "-compile", "status=" + status);
    return jar;
  }

  private static long execSpan(Linker linker, String module, String entry,
      long lo, long bound) throws Exception {
    Info info = linker.link(module, entry, 2, List.of("int", "int"), List.of("int"));
    Fiber f = new Fiber(1000, 1000, false);
    if (!f.reserve(64, 64)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = lo;
    f.w[1] = bound;
    f.next = info;
    int status = Abi.YIELD;
    int guard = 0;
    while (status == Abi.YIELD && guard++ < 1000000) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "span lo=" + lo + " bound=" + bound + ": status=" + status
              + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  // ----------------------------------------------------------------- checks

  private static void strideConstantsInEmission(long stride) throws Exception {
    long maxSafe = foreignTileMaxSafe();
    check(maxSafe == Long.MAX_VALUE - stride, "w34l-guard-exact",
        "MAX_SAFE=" + maxSafe + " expected=" + (Long.MAX_VALUE - stride));
    check(stride > 1, "w34l-stride-sane", "stride=" + stride);
    Doc doc = buildSpanLoopDoc("runTileSpan");
    JstgVerify.verify(doc);
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(doc, "default", ctx);
    JstgVerify.verify(opt);
    check(ctx.statsFor(StreamFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/outline-join-foreign-tile", 0L) >= 1L,
        "w34l-tile-fired", "no outline-join-foreign-tile rewrite");
    String text = Writer.write(opt);
    check(text.contains("sff_jloop") && text.contains("sff_jtile"),
        "w34l-tile-emitted", "missing sff_jloop/sff_jtile");
    check(text.contains("\"" + stride + "\""), "w34l-stride-literal",
        "stride " + stride + " missing from optimized JSTG");
    check(text.contains("\"" + maxSafe + "\""), "w34l-guard-literal",
        "guard " + maxSafe + " missing from optimized JSTG");
    OptCtx noneCtx = new OptCtx(true, 4);
    Doc none = JstgOpt.run(doc, "none", noneCtx);
    JstgVerify.verify(none);
    check(!Writer.write(none).contains("sff_jtile"), "w34l-untiled-oracle-shape",
        "untiled oracle must not contain sff_jtile");
    ok("w34l-stride-constants");
  }

  private static void spanExecutionParity(long stride) throws Exception {
    Doc doc = buildSpanLoopDoc("runTileSpan");
    JstgVerify.verify(doc);
    Path work = workDir("w34l-span-");
    final Path[] postJar = new Path[1];
    final Path[] preJar = new Path[1];
    withProperty("ghcjvm.allowUserFfi", "true", () -> {
      postJar[0] = compileDoc(doc, "default", work, "spanpost");
      withProperty("ghcjvm.codegen.jvmDirect", "false",
          () -> preJar[0] = compileDoc(doc, "none", work, "spanpre"));
    });
    Map<String, byte[]> postGen = jarEntries(postJar[0]);
    Map<String, byte[]> post = withBoot(postGen, bootJar());
    Map<String, byte[]> pre = withBoot(jarEntries(preJar[0]), bootJar());
    String postEntry = postGen.keySet().stream()
        .filter(k -> k.endsWith("W34L.class")).findFirst().orElseThrow();
    List<String> failures = new ArrayList<>();
    for (Map.Entry<String, byte[]> e : postGen.entrySet()) {
      if (!e.getKey().endsWith(".class")) {
        continue;
      }
      String internal = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        Loader.check(internal, internal, e.getValue());
      } catch (Loader.Rejected rej) {
        failures.add(e.getKey() + ": " + rej);
      }
    }
    if (!failures.isEmpty()) {
      throw new AssertionError(
          "FAILED: w34l-loader-check :: " + String.join(" || ", failures));
    }
    total++;
    passed++;
    System.out.println("ok - w34l-loader-check");
    ClassFile.of().parse(postGen.get(postEntry));
    ok("w34l-classfile-parse");
    Linker postLinker = new Linker(post);
    Linker preLinker = new Linker(pre);
    long[][] spans = {
        {0L, 0L}, {0L, 1L},
        {0L, stride - 1}, {0L, stride}, {0L, stride + 1},
        {0L, 2 * stride + 7},
        {-3L, 4L}, {-stride - 2, stride + 3},
        {Long.MAX_VALUE - stride - 1, Long.MAX_VALUE},
        {Long.MAX_VALUE - stride, Long.MAX_VALUE},
        {Long.MAX_VALUE - 1, Long.MAX_VALUE},
        {Long.MAX_VALUE, Long.MAX_VALUE},
        {Long.MIN_VALUE, Long.MIN_VALUE + 2},
    };
    for (long[] span : spans) {
      long want = execSpan(preLinker, "W34L", "runTileSpan", span[0], span[1]);
      long got = execSpan(postLinker, "W34L", "runTileSpan", span[0], span[1]);
      check(got == want, "w34l-span-" + span[0] + "-" + span[1],
          "post=" + got + " pre=" + want);
      if (span[1] <= span[0]) {
        check(got == 0, "w34l-empty-" + span[0] + "-" + span[1], "got=" + got);
      }
    }
    System.gc();
    ok("w34l-span-parity");
  }

  public static void main(String[] args) throws Exception {
    long stride = foreignTileStride();
    System.out.println("w34l stride=" + stride
        + " maxSafe=" + foreignTileMaxSafe());
    strideConstantsInEmission(stride);
    spanExecutionParity(stride);
    System.out.println("wave34l: " + passed + "/" + total + " checks passed");
    if (passed != total) {
      throw new AssertionError("wave34l: " + passed + "/" + total);
    }
  }
}
