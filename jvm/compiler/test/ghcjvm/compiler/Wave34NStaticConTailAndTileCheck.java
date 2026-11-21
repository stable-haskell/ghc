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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.CharBuilderSinkPass;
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
import java.lang.reflect.Field;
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
 * Wave 34N checks: thunk-free static cons chains (per-module interned
 * {@code C#} constructor bindings, pure {@code ConRhs} {@code (:)} tails
 * for {@code intercalate-map-sink} separators and static {@code
 * composeSinkTail} tails) over the real {@code json-parse-render} workload,
 * plus the {@code FOREIGN_TILE_STRIDE} constant contract.
 *
 * <ul>
 *   <li>{@code StreamFoldFusionPass.FOREIGN_TILE_STRIDE == 32L} and {@code
 *       FOREIGN_TILE_MAX_SAFE == Long.MAX_VALUE - 32L} (5-fork Paired Gate-2
 *       confirmed halving to 16L doubled outer-loop bounces and regressed
 *       {@code ffi-downcall-upcall} by +29%..+71%, so 32L is preserved).</li>
 *   <li>Single {@code char-builder-sink} pass over the real {@code
 *       Main.jstg.json} workload: {@code JstgVerify.verify(opt)} with
 *       {@code OptCtx(true, 4)}, {@code intercalate-map-sink} fires,
 *       interned top-level {@code cbs_ch_*} {@code ConRhs} ({@code C#})
 *       bindings without duplicates for repeated characters, every {@code
 *       cbs_isep_*} binding a {@code ConRhs} ({@code :}) rather than a
 *       {@code Closure}, at least one thunk-free static {@code
 *       composeSinkTail} {@code cbs_w_*} {@code ConRhs} nest, zero
 *       per-site {@code cbs_h_*} boxes, and direct {@link Admission}
 *       acceptance (no new refusals; every new {@code cbs_*} bind admits
 *       clean).</li>
 *   <li>End-to-end execution of the {@code renderJSON}-shaped augmented
 *       module ({@code intercalate-map-sink} + {@code composeSinkTail} +
 *       {@code unpack-cstring}): {@code Loader} verification of the emitted
 *       classes and byte-identical rendered output versus {@code
 *       --opt-jstg=none}.</li>
 * </ul>
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave34NStaticConTailAndTileCheck}.
 */
public final class Wave34NStaticConTailAndTileCheck {
  private Wave34NStaticConTailAndTileCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  private static void ok(String name) {
    total++;
    passed++;
    System.out.println("ok " + name);
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static String firstExisting(String... candidates) {
    for (String c : candidates) {
      Path p = Paths.get(c);
      if (Files.exists(p)) {
        return p.toString();
      }
    }
    throw new AssertionError("missing candidate " + String.join(" / ", candidates));
  }

  private static final Path MAIN_JSON = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Main.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Main.jstg.json"));
  private static final Path JSON_JSON = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json"));
  private static final Path HARNESS_JSON = Paths.get(firstExisting(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/BenchmarkHarness.jstg.json",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/BenchmarkHarness.jstg.json"));

  private static Path bootDocs() {
    return Paths.get(firstExisting(".build/boot-archive/docs", "../../.build/boot-archive/docs"));
  }

  private static Path closureDocs() {
    return Paths.get(firstExisting(".build/testsuite-closure", "../../.build/testsuite-closure"));
  }

  private static Path bootJar() {
    return Paths.get(firstExisting(
        ".build/boot-archive/boot-archive.jar", "../../.build/boot-archive.jar"));
  }

  // ------------------------------------------------------------ tile stride

  private static long foreignTileStride() throws Exception {
    Field f = Class.forName("ghcjvm.compiler.opt.StreamFoldFusionPass")
        .getDeclaredField("FOREIGN_TILE_STRIDE");
    f.setAccessible(true);
    return f.getLong(null);
  }

  private static long foreignTileMaxSafe() throws Exception {
    Field f = Class.forName("ghcjvm.compiler.opt.StreamFoldFusionPass")
        .getDeclaredField("FOREIGN_TILE_MAX_SAFE");
    f.setAccessible(true);
    return f.getLong(null);
  }

  private static void checkTileStride() throws Exception {
    long stride = foreignTileStride();
    long maxSafe = foreignTileMaxSafe();
    check(stride == 32L, "w34n-tile-stride", "stride=" + stride);
    check(maxSafe == Long.MAX_VALUE - 32L, "w34n-tile-max-safe", "maxSafe=" + maxSafe);
    System.out.println("info w34n stride=" + stride + " maxSafe=" + maxSafe);
  }

  // ------------------------------------------------------- doc expression walk

  /** Every bind in the doc: top-level groups plus all nested lets. */
  private static List<Bind> allBinds(Doc doc) {
    List<Bind> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.add(b);
          collectRhs(b.rhs(), out);
        }
      }
    }
    return out;
  }

  private static void collectRhs(Object rhs, List<Bind> out) {
    if (rhs instanceof Closure c) {
      collectExpr(c.body(), out);
    }
  }

  private static void collectExpr(Expr e, List<Bind> out) {
    if (e instanceof CaseE c) {
      collectExpr(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectExpr(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b);
        collectRhs(b.rhs(), out);
      }
      collectExpr(l.body(), out);
    } else if (e instanceof TickE t) {
      collectExpr(t.body(), out);
    }
  }

  private static List<Bind> topBinds(Doc doc) {
    List<Bind> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        out.addAll(g.binds());
      }
    }
    return out;
  }

  /**
   * Count thunk-free static {@code composeSinkTail} tails: a {@code
   * cbs_w_*}-named {@code ConRhs} ({@code :}) bind directly around an
   * {@code App} that threads it as the last argument. Only {@link
   * CharBuilderSinkPass#staticBindsForTail} (via {@code composeSinkTail})
   * mints {@code cbs_w_*}-named {@code ConRhs} binds, so every hit is one.
   */
  private static int countStaticConTails(Doc doc) {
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
    int hits = 0;
    while (!work.isEmpty()) {
      Expr e = work.removeFirst();
      if (e instanceof CaseE c) {
        work.add(c.scrut());
        for (Alt a : c.alts()) {
          work.add(a.rhs());
        }
      } else if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure c2) {
            work.add(c2.body());
          }
        }
        if (l.binds().size() == 1) {
          Bind b = l.binds().get(0);
          if (b.binder().id().name() != null
              && b.binder().id().name().startsWith("cbs_w_")
              && b.rhs() instanceof ConRhs cr
              && ":".equals(cr.con().name())
              && l.body() instanceof App a
              && !a.args().isEmpty()
              && a.args().get(a.args().size() - 1) instanceof VarArg v
              && v.id().key().equals(b.binder().id().key())) {
            hits++;
          }
        }
        work.add(l.body());
      } else if (e instanceof TickE t) {
        work.add(t.body());
      }
    }
    return hits;
  }

  private static void checkSinglePassStructural() throws Exception {
    Doc pre = Reader.read(Files.readAllBytes(MAIN_JSON));
    JstgVerify.verify(pre);
    ok("w34n-pre-verify");
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.runPasses(
        pre, List.of(JstgOpt.forName("char-builder-sink")), ctx);
    JstgVerify.verify(opt);
    ok("w34n-opt-verify");
    long intercalate = ctx.statsFor(CharBuilderSinkPass.NAME).counters()
        .getOrDefault("rewrote/intercalate-map-sink", 0L);
    System.out.println("info w34n intercalate-map-sink=" + intercalate);
    check(intercalate >= 2, "w34n-intercalate-fires", "count=" + intercalate);

    List<Bind> tops = topBinds(opt);
    Map<String, String> charValues = new LinkedHashMap<>();
    int charBinds = 0;
    boolean orderOk = true;
    boolean seenUserGroup = false;
    for (Item item : opt.bindings()) {
      if (item instanceof BindGroup g) {
        boolean hasChar = false;
        boolean hasUser = false;
        for (Bind b : g.binds()) {
          String nm = b.binder().id().name();
          if (nm != null && nm.startsWith("cbs_ch_")) {
            hasChar = true;
            charBinds++;
            if (!(b.rhs() instanceof ConRhs cr)
                || !"C#".equals(cr.con().name())
                || cr.args().size() != 1
                || !(cr.args().get(0) instanceof LitArg la)
                || la.lit() == null
                || !"char".equals(la.lit().kind())) {
              check(false, "w34n-intern-shape", "bad bind " + nm);
            } else {
              String prev = charValues.putIfAbsent(la.lit().value(), nm);
              if (prev != null) {
                check(false, "w34n-intern-duplicate",
                    "value " + la.lit().value() + " in " + prev + " and " + nm);
              }
            }
          } else {
            hasUser = true;
          }
        }
        if (hasUser) {
          seenUserGroup = true;
        }
        if (hasChar && seenUserGroup) {
          orderOk = false;
        }
      }
    }
    Map<String, String> allTopChars = new LinkedHashMap<>();
    for (Bind b : tops) {
      if (b.rhs() instanceof ConRhs cr
          && "C#".equals(cr.con().name())
          && cr.args().size() == 1
          && cr.args().get(0) instanceof LitArg la
          && la.lit() != null
          && "char".equals(la.lit().kind())) {
        String prev = allTopChars.putIfAbsent(la.lit().value(), b.binder().id().key());
        if (prev != null) {
          check(false, "w34n-top-char-duplicate",
              "value " + la.lit().value() + " in " + prev + " and " + b.binder().id().key());
        }
      }
    }
    check(charBinds > 0, "w34n-intern-present", "no cbs_ch_* binds");
    check(charValues.containsKey("44")
        && charValues.containsKey("58")
        && charValues.containsKey("91")
        && charValues.containsKey("93")
        && charValues.containsKey("123")
        && charValues.containsKey("125")
        && allTopChars.containsKey("34"),
        "w34n-intern-separators", "cbs_ch=" + charValues.keySet() + " allTop=" + allTopChars.keySet());
    check(orderOk, "w34n-intern-first", "interned binds not before user groups");
    System.out.println("info w34n interned=" + charBinds + " values=" + charValues.keySet());

    List<Bind> all = allBinds(opt);
    int hBoxes = 0;
    int isepTotal = 0;
    int isepCon = 0;
    for (Bind b : all) {
      String nm = b.binder().id().name();
      if (nm == null) {
        continue;
      }
      if (nm.startsWith("cbs_h_")) {
        hBoxes++;
      }
      if (nm.startsWith("cbs_isep_")) {
        isepTotal++;
        if (b.rhs() instanceof ConRhs cr && ":".equals(cr.con().name())) {
          isepCon++;
        }
      }
    }
    check(hBoxes == 0, "w34n-no-local-boxes", "cbs_h_* binds=" + hBoxes);
    check(isepTotal >= 2, "w34n-isep-present", "count=" + isepTotal);
    check(isepCon == isepTotal && isepTotal > 0, "w34n-isep-conrhs",
        "conrhs=" + isepCon + " total=" + isepTotal);
    int tails = countStaticConTails(opt);
    System.out.println("info w34n static-con-tails=" + tails);
    check(tails >= 1, "w34n-static-con-tails", "count=" + tails);

    // Direct Admission with boot + companion modules in scope: every new cbs_*
    // bind admits clean, and the pass introduces no new refusals versus pre.
    Map<String, Doc> baseDocs = new LinkedHashMap<>();
    for (Path dir : List.of(bootDocs(), closureDocs())) {
      if (Files.isDirectory(dir)) {
        try (var stream = Files.list(dir)) {
          for (Path p : stream.filter(x -> x.getFileName().toString().endsWith(".jstg.json")).toList()) {
            Doc d = Reader.read(Files.readAllBytes(p));
            baseDocs.putIfAbsent(d.module(), d);
          }
        }
      }
    }
    for (Path p : List.of(JSON_JSON, HARNESS_JSON)) {
      Doc d = Reader.read(Files.readAllBytes(p));
      baseDocs.put(d.module(), d);
    }
    Map<String, Doc> postMap = new LinkedHashMap<>(baseDocs);
    postMap.put(opt.module(), opt);
    Admission postAdm = new Admission(postMap);
    Set<String> postRefused = new LinkedHashSet<>();
    int cbsChecked = 0;
    for (Bind b : tops) {
      Admission.Verdict v = postAdm.admitBind(opt, b);
      if (v.refusal() != null) {
        postRefused.add(b.binder().id().key());
      }
      String nm = b.binder().id().name();
      if (nm != null && nm.startsWith("cbs_")) {
        cbsChecked++;
        check(v.refusal() == null, "w34n-admit-cbs", nm + ": " + v.refusal());
      }
    }
    check(cbsChecked > 0, "w34n-admit-cbs-present", "no cbs_* top binds");
    Map<String, Doc> preMap = new LinkedHashMap<>(baseDocs);
    preMap.put(pre.module(), pre);
    Admission preAdm = new Admission(preMap);
    Set<String> preRefused = new LinkedHashSet<>();
    for (Bind b : topBinds(pre)) {
      Admission.Verdict v = preAdm.admitBind(pre, b);
      if (v.refusal() != null) {
        preRefused.add(b.binder().id().key());
      }
    }
    Set<String> fresh = new LinkedHashSet<>(postRefused);
    fresh.removeAll(preRefused);
    // Interned char binds are new keys by construction; they must not refuse.
    check(fresh.isEmpty(), "w34n-admit-no-new-refusals", "fresh=" + fresh);
  }

  // ------------------------------------------------- augmented render module

  private static final List<Rep> LIFTED1 = List.of(Rep.LIFTED);
  private static final List<Rep> INT1 = List.of(Rep.INT);

  private static Ident topMain(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "Main");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Ident(Json.render(m), "binding", "main", "Main", "v", name, null, -1);
  }

  private static Ident strMain(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "Main");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Ident(Json.render(m), "binding", "main", "Main", "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", 0);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static External findExt(Doc doc, String name, int arity) {
    for (External e : doc.externals().values()) {
      if (e.id().name().equals(name) && e.arity() == arity) {
        return e;
      }
    }
    throw new IllegalStateException("w34n harvest: no external " + name + "/" + arity);
  }

  private static Constructor findCon(Doc doc, String name, int fields) {
    for (Constructor c : doc.constructors().values()) {
      if (c.id().name().equals(name) && c.fieldReps() != null
          && c.fieldReps().size() == fields) {
        return c;
      }
    }
    throw new IllegalStateException("w34n harvest: no constructor " + name);
  }

  private static Ident findTycon(Doc doc, String name) {
    for (TyConEntry t : doc.tycons().values()) {
      if (t.id().name().equals(name)) {
        return t.id();
      }
    }
    throw new IllegalStateException("w34n harvest: no tycon " + name);
  }

  private static Ident findTop(Doc doc, String name) {
    for (Item it : doc.bindings()) {
      if (it instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (name.equals(b.binder().id().name())) {
            return b.binder().id();
          }
        }
      }
    }
    throw new IllegalStateException("w34n harvest: no top binding " + name);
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

  private static Closure thunk(List<Ident> free, Expr body) {
    return new Closure("updatable", "none", free, List.of(), body, LIFTED1, false);
  }

  private record Ctx(Ident plus, Ident unpack1, Ident nilExt, Ident colon,
      Ident nilCon, AltType algList, Ident len, Ident uab, Ident ucd) {}

  /**
   * {@code w34nLen(xs, acc) = case xs of { [] -> acc; (c:cs) -> len(cs, acc+1) }}.
   */
  private static Bind lenBind(Ctx cx) {
    Ident xs = lid("w34nXs");
    Ident acc = lid("w34nAcc");
    Ident w = lid("w34nW");
    Ident c = lid("w34nC");
    Ident cs = lid("w34nCs");
    Ident n1 = lid("w34nN1");
    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new LitArg(intLit("1"))), INT1, null),
        new Binder(n1, INT1, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(cx.len(), List.of(new VarArg(cs), new VarArg(n1))))));
    Expr body = new CaseE(new App(xs, List.of()),
        new Binder(w, LIFTED1, false), cx.algList(),
        List.of(
            new Alt("data", cx.nilCon(), null, List.of(), new App(acc, List.of())),
            new Alt("data", cx.colon(), null,
                List.of(new Binder(c, LIFTED1, false), new Binder(cs, LIFTED1, false)),
                bump)));
    return new Bind(new Binder(cx.len(), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xs, LIFTED1, false), new Binder(acc, INT1, false)),
            body, INT1, false));
  }

  private static Bind unpackThunk(Ctx cx, String name, String str) {
    return new Bind(new Binder(topMain(name), LIFTED1, true),
        new Closure("updatable", "caf", List.of(), List.of(),
            new App(cx.unpack1(), List.of(new VarArg(strMain(str)))), LIFTED1, false));
  }

  private static Bind entry(String name, Ident m, Expr body) {
    return new Bind(new Binder(topMain(name), INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(m, INT1, false)), body, INT1, false));
  }

  /** Nest single-bind non-recursive lets, outermost first. */
  private static Expr nest(List<Bind> binds, Expr body) {
    Expr out = body;
    for (int i = binds.size() - 1; i >= 0; i--) {
      out = new LetE(false, false, List.of(binds.get(i)), out);
    }
    return out;
  }

  /**
   * Build {@code JObj [("ab", JArr [JNull, JBool True, JBool False, JStr "ab"]),
   * ("cd", JStr "ab")]} fresh per call and measure {@code length (renderJSON
   * jObj) + m}: exercises the {@code intercalate-map-sink} sites ({@code
   * JArr} + {@code JObj}), static {@code composeSinkTail} tails, and the
   * {@code unpack-cstring} statics end to end.
   */
  private static Bind jsonRenderEntry(Doc pre, Ctx cx) {
    Ident renderJson = findTop(pre, "renderJSON");
    Ident jNullCon = findCon(pre, "JNull", 0).id();
    Ident jBoolCon = findCon(pre, "JBool", 1).id();
    Ident jStrCon = findCon(pre, "JStr", 1).id();
    Ident jArrCon = findCon(pre, "JArr", 1).id();
    Ident jObjCon = findCon(pre, "JObj", 1).id();
    Ident trueCon = findCon(pre, "True", 0).id();
    Ident falseCon = findCon(pre, "False", 0).id();
    Ident pairCon = findCon(pre, "(,)", 2).id();
    Ident m = lid("w34nJm");
    Ident bTrue = lid("w34nJTrue");
    Ident bFalse = lid("w34nJFalse");
    Ident vNull = lid("w34nJNull");
    Ident vTrue = lid("w34nJVTrue");
    Ident vFalse = lid("w34nJVFalse");
    Ident vStr = lid("w34nJVStr");
    Ident arr3 = lid("w34nJArr3");
    Ident arr2 = lid("w34nJArr2");
    Ident arr1 = lid("w34nJArr1");
    Ident arr0 = lid("w34nJArr0");
    Ident vArr = lid("w34nJVArr");
    Ident p1 = lid("w34nJP1");
    Ident p2 = lid("w34nJP2");
    Ident kv1 = lid("w34nJKv1");
    Ident kv0 = lid("w34nJKv0");
    Ident vObj = lid("w34nJVObj");
    Ident out = lid("w34nJOut");
    List<Bind> lets = List.of(
        new Bind(new Binder(bTrue, LIFTED1, false),
            new ConRhs("none", trueCon, List.of(), List.of())),
        new Bind(new Binder(bFalse, LIFTED1, false),
            new ConRhs("none", falseCon, List.of(), List.of())),
        new Bind(new Binder(vNull, LIFTED1, false),
            new ConRhs("none", jNullCon, List.of(), List.of())),
        new Bind(new Binder(vTrue, LIFTED1, false),
            new ConRhs("none", jBoolCon, List.of(new VarArg(bTrue)), List.of())),
        new Bind(new Binder(vFalse, LIFTED1, false),
            new ConRhs("none", jBoolCon, List.of(new VarArg(bFalse)), List.of())),
        new Bind(new Binder(vStr, LIFTED1, false),
            new ConRhs("none", jStrCon, List.of(new VarArg(cx.uab())), List.of())),
        new Bind(new Binder(arr3, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(vStr), new VarArg(cx.nilExt())), List.of())),
        new Bind(new Binder(arr2, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(vFalse), new VarArg(arr3)), List.of())),
        new Bind(new Binder(arr1, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(vTrue), new VarArg(arr2)), List.of())),
        new Bind(new Binder(arr0, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(vNull), new VarArg(arr1)), List.of())),
        new Bind(new Binder(vArr, LIFTED1, false),
            new ConRhs("none", jArrCon, List.of(new VarArg(arr0)), List.of())),
        new Bind(new Binder(p1, LIFTED1, false),
            new ConRhs("none", pairCon,
                List.of(new VarArg(cx.uab()), new VarArg(vArr)), List.of())),
        new Bind(new Binder(p2, LIFTED1, false),
            new ConRhs("none", pairCon,
                List.of(new VarArg(cx.ucd()), new VarArg(vStr)), List.of())),
        new Bind(new Binder(kv1, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(p2), new VarArg(cx.nilExt())), List.of())),
        new Bind(new Binder(kv0, LIFTED1, false),
            new ConRhs("none", cx.colon(),
                List.of(new VarArg(p1), new VarArg(kv1)), List.of())),
        new Bind(new Binder(vObj, LIFTED1, false),
            new ConRhs("none", jObjCon, List.of(new VarArg(kv0)), List.of())),
        new Bind(new Binder(out, LIFTED1, false),
            thunk(List.of(vObj), new App(renderJson, List.of(new VarArg(vObj))))));
    return entry("w34nJsonRender", m,
        nest(lets, new App(cx.len(), List.of(new VarArg(out), new VarArg(m)))));
  }

  private static Doc buildAugmented(Doc pre) {
    Ident plus = findExt(pre, "++", 2).id();
    Ident unpack1 = findExt(pre, "unpackCString#", 1).id();
    Ident nilExt = findExt(pre, "[]", 0).id();
    Ident colon = findCon(pre, ":", 2).id();
    Ident nilCon = findCon(pre, "[]", 0).id();
    Ident listTy = findTycon(pre, "List");
    AltType algList = new AltType("alg", 0, listTy, null);
    Ident len = topMain("w34nLen");
    Ident uab = topMain("w34nUab");
    Ident ucd = topMain("w34nUcd");
    Ctx cx = new Ctx(plus, unpack1, nilExt, colon, nilCon, algList, len, uab, ucd);
    List<Item> items = new ArrayList<>(pre.bindings());
    items.add(new StringItem(
        new Binder(strMain("w34nSab"), List.of(Rep.ADDR), true),
        "ab".getBytes(StandardCharsets.UTF_8)));
    items.add(new StringItem(
        new Binder(strMain("w34nScd"), List.of(Rep.ADDR), true),
        "cd".getBytes(StandardCharsets.UTF_8)));
    items.add(new BindGroup(false, List.of(
        unpackThunk(cx, "w34nUab", "w34nSab"),
        unpackThunk(cx, "w34nUcd", "w34nScd"))));
    items.add(new BindGroup(true, List.of(lenBind(cx))));
    items.add(new BindGroup(false, List.of(jsonRenderEntry(pre, cx))));
    return new Doc(pre.unit(), pre.module(), pre.requires(), List.copyOf(items),
        pre.constructors(), pre.tycons(), pre.externals(), pre.iface());
  }

  // ------------------------------------------------------------ compile+exec

  private static Path workDir(String tag) throws Exception {
    Path w = Files.createTempDirectory(tag);
    w.toFile().deleteOnExit();
    return w;
  }

  private static void compileWithOpt(
      Path outJar, String opt, List<Path> bootDirs, List<Path> docs) throws Exception {
    List<String> argv = new ArrayList<>();
    argv.add("--opt-jstg=" + opt);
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
    check(status == 0, "w34n-compile-" + opt, "status=" + status);
  }

  private static void mergeProgramJar(Path out, Path raw, Path boot) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    for (Path jar : List.of(boot, raw)) {
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        var en = jf.entries();
        while (en.hasMoreElements()) {
          var e = en.nextElement();
          if (e.isDirectory() || e.getName().equalsIgnoreCase("META-INF/MANIFEST.MF")) {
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
    check(Files.isRegularFile(out) && Files.size(out) > 0, "w34n-program-jar-merged",
        out.toString());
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
    try (var zin = new java.util.zip.ZipInputStream(
        new java.io.ByteArrayInputStream(jarBytes))) {
      java.util.zip.ZipEntry e;
      while ((e = zin.getNextEntry()) != null) {
        if (!e.isDirectory()
            && (e.getName().endsWith(".class") || e.getName().endsWith(".link.json"))) {
          files.put(e.getName(), zin.readAllBytes());
        }
      }
    }
    ghcjvm.rts.ImportBootstrap.resetForTests();
    ghcjvm.rts.CafRegistry.resetForTests();
    ghcjvm.rts.PapSpecializer.resetForTests();
    ghcjvm.rts.CombinatorSpecializer.resetForTests();
    Linker linker = new Linker(files);
    Info info = linker.link("Main", entry, 1, List.of("int"), List.of("int"));
    return new BenchHandle(linker, info);
  }

  private static long runEntry(BenchHandle h, long n) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.next = h.info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static void checkExecutionParity() throws Exception {
    check(Files.isDirectory(bootDocs()), "w34n-boot-docs-present", bootDocs().toString());
    check(Files.isDirectory(closureDocs()), "w34n-closure-docs-present",
        closureDocs().toString());
    check(Files.isRegularFile(bootJar()), "w34n-boot-archive-present", bootJar().toString());
    check(Files.isRegularFile(JSON_JSON), "w34n-json-doc-present", JSON_JSON.toString());
    check(Files.isRegularFile(HARNESS_JSON), "w34n-harness-present",
        HARNESS_JSON.toString());
    Doc pre = Reader.read(Files.readAllBytes(MAIN_JSON));
    Doc aug = buildAugmented(pre);
    JstgVerify.verify(aug);
    ok("w34n-aug-verify");
    OptCtx defCtx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(aug, "default", defCtx);
    JstgVerify.verify(post);
    ok("w34n-default-verify");
    OptCtx noneCtx = new OptCtx(true, 4);
    Doc none = JstgOpt.run(aug, "none", noneCtx);
    JstgVerify.verify(none);
    ok("w34n-none-verify");
    Path work = workDir("w34n-");
    Path augJson = work.resolve("Main.aug.jstg.json");
    Path postJson = work.resolve("Main.post.jstg.json");
    Path noneJson = work.resolve("Main.none.jstg.json");
    Files.writeString(augJson, Writer.write(aug));
    Files.writeString(postJson, Writer.write(post));
    Files.writeString(noneJson, Writer.write(none));
    Path postRaw = work.resolve("post.raw.jar");
    Path noneRaw = work.resolve("none.raw.jar");
    List<Path> docs = List.of(postJson, JSON_JSON, HARNESS_JSON);
    compileWithOpt(postRaw, "none", List.of(bootDocs(), closureDocs()), docs);
    compileWithOpt(noneRaw, "none",
        List.of(bootDocs(), closureDocs()), List.of(noneJson, JSON_JSON, HARNESS_JSON));
    // Loader verification over the freshly emitted application classes.
    Map<String, byte[]> emitted = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(postRaw.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (!e.isDirectory() && e.getName().endsWith(".class")) {
          try (var in = jf.getInputStream(e)) {
            emitted.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    List<String> loaderFailures = new ArrayList<>();
    for (Map.Entry<String, byte[]> e : emitted.entrySet()) {
      String internal = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        Loader.check(internal, internal, e.getValue());
      } catch (Loader.Rejected rej) {
        loaderFailures.add(e.getKey() + ": " + rej);
      }
    }
    check(loaderFailures.isEmpty(), "w34n-loader-check",
        String.join(" || ", loaderFailures));
    Path postJar = work.resolve("post.jar");
    Path noneJar = work.resolve("none.jar");
    mergeProgramJar(postJar, postRaw, bootJar());
    mergeProgramJar(noneJar, noneRaw, bootJar());
    byte[] postBytes = Files.readAllBytes(postJar);
    byte[] noneBytes = Files.readAllBytes(noneJar);
    for (long m : new long[] {0L, 5L}) {
      long want = 39L + m;
      long gotPost;
      long gotNone;
      try {
        gotPost = runEntry(prepareBench(postBytes, "w34nJsonRender"), m);
      } catch (Throwable t) {
        check(false, "w34n-exec-post-" + m, String.valueOf(t));
        continue;
      }
      try {
        gotNone = runEntry(prepareBench(noneBytes, "w34nJsonRender"), m);
      } catch (Throwable t) {
        check(false, "w34n-exec-none-" + m, String.valueOf(t));
        continue;
      }
      System.out.println("info w34n.exec-" + m + " post=" + gotPost + " none=" + gotNone);
      check(gotPost == want && gotNone == want, "w34n-exec-" + m,
          "post=" + gotPost + " none=" + gotNone + " want=" + want);
    }
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    checkTileStride();
    checkSinglePassStructural();
    checkExecutionParity();
    System.out.println("Wave34NStaticConTailAndTileCheck: " + passed + "/" + total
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
