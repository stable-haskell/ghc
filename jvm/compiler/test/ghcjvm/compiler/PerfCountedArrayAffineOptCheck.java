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
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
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
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Lane {@code perf(counted-array-affine-opt)} acceptance check.
 *
 * <p>Follow-up to the {@code f5128b9ea} probe ({@code bytestring-builder-binary}
 * 2.01x, {@code json-parse-render} 1.97x): the hot {@code Addr#} gather loops
 * step an affine-derived index ({@code base +# raw}) under a double bound
 * ({@code 0 <= d < len}), which the old loop-head parser did not cover, and
 * the join-counted-unroll rule never fired on its own documented shape.
 *
 * <p>Gate 1 (regression, real {@code -O1} document): the
 * {@code bytestring-builder-binary} {@code Main} document must now fire
 * {@code counted-array-loop} on the three affine double-bound loops
 * (matched and rewritten strictly above zero, rewritten == matched), while
 * the JSON document still records zero matches. This gate fails on the
 * pre-fix pass (zero matches) and passes after it.
 *
 * <p>Gate 2 (positive, synthetic loops): a self-contained module with an
 * affine-headed {@code MutableByteArray#} fill, an affine-headed
 * {@code ByteArray#} checksum (linear bodies, direct indexing), and a
 * plain-headed fill feeding a switched checksum (join-counted-unroll shape)
 * must rewrite exactly four times, verify before and after, round-trip
 * identically, and execute with bit-for-bit parity ({@code none} vs
 * {@code default} vs a Java reference) across lengths, bases, and seeds.
 *
 * <p>Gate 3 (negative, refusals): scaled preludes, wrong-direction bounds,
 * negative steps, raw-counter-valued fills, double-upper bounds,
 * non-invariant store buffers, and formal tail-return exits must all refuse
 * (zero rewrites for the offending loop), proving the fail-open behavior on
 * non-affine, aliasing, or non-join exit shapes.
 */
public final class PerfCountedArrayAffineOptCheck {
  private PerfCountedArrayAffineOptCheck() {}

  private static final Path REAL_BS_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json");
  private static final Path REAL_BS_HARNESS = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/BenchmarkHarness.jstg.json");
  private static final Path REAL_JSON_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Main.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1RealAffineFiring();
      gate2SyntheticAffineParity();
      gate3Refusals();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "PerfCountedArrayAffineOptCheck: " + passed + "/" + total + " assertions passed");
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

  // ------------------------------------------------------------ scaffold

  private static final String UNIT = "paao";
  private static final String MODULE = "PaaoCheck";

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> WORD8 = List.of(Rep.WORD8);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> EMPTY_REPS = List.of();

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", 0);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static Ident gid(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, module, "v", name, null, -1);
  }

  private static Ident voidIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MODULE);
    m.put("name", "st");
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, MODULE, "v", "st", null, -1);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", name, null, -1);
  }

  private static Ident tyconIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "tycon", "ghc-internal",
        "GHC.Internal.Types", "t", name, null, -1);
  }

  private static Binder topBinder(String name, List<Rep> reps) {
    return new Binder(gid(MODULE, name), reps, true);
  }

  private static Binder localBinder(String name, List<Rep> reps) {
    return new Binder(lid(name), reps, false);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static OpE op(String name, List<Arg> args, List<Rep> reps) {
    return new OpE(primop(name), List.copyOf(args), List.copyOf(reps), null);
  }

  private static VarArg var(Ident id) {
    return new VarArg(id);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType primAltRep(Rep rep) {
    return new AltType("prim", 0, null, rep);
  }

  private static Alt defaultAlt(Expr rhs) {
    return new Alt("default", null, null, List.of(), rhs);
  }

  private static Alt litAlt(String value, Expr rhs) {
    return new Alt("lit", null, intLit(value), List.of(), rhs);
  }

  private static AltType multiAlt(int arity) {
    return new AltType("multi", arity, null, null);
  }

  private static final Ident SOLO_CON = conIdent("MkSolo#");
  private static final Ident SOLO_TY = tyconIdent("Tuple");

  private static Alt soloAlt(List<Binder> binders, Expr rhs) {
    return new Alt("data", SOLO_CON, null, List.copyOf(binders), rhs);
  }

  private static Expr primCase(Binder binder, Rep rep, OpE scrut, Expr rhs) {
    return new CaseE(scrut, binder, primAltRep(rep), List.of(defaultAlt(rhs)));
  }

  /** Binder reusing an existing ident. */
  private static Binder binderOf(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  /** Globally unique local ident (single-doc scope, deterministic order). */
  private static int uqSeq = 0;

  private static Ident uq(String base) {
    return lid(base + "_" + (uqSeq++));
  }

  private static Doc freshDoc(List<Bind> entries) {
    Ident st = voidIdent();
    Map<String, Constructor> cons = Map.of(SOLO_CON.key(),
        new Constructor(SOLO_CON, SOLO_TY, 1, 1, List.of(), "tuple"));
    return new Doc(UNIT, MODULE, List.of(), List.of(new BindGroup(false, entries)),
        cons, Map.of(), Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  // ------------------------------------------------------------ Gate 1
  // Real -O1 bytestring document: the three affine double-bound gather
  // loops must fire join-counted-unroll (matched and rewritten strictly
  // above zero, rewritten == matched). The JSON document has no byte loops
  // and must still record zero matches.

  private static void gate1RealAffineFiring() throws Exception {
    Doc main = Reader.read(Files.readAllBytes(REAL_BS_MAIN));
    OptCtx ctx = new OptCtx(true, 4);
    Doc def = JstgOpt.run(main, "default", ctx);
    long rewritten = ctx.statsFor("counted-array-loop").rewrittenSites();
    long matched = ctx.statsFor("counted-array-loop").matchedSites();
    Map<String, Long> counters = ctx.statsFor("counted-array-loop").counters();
    System.out.println("info paao.bytestring-builder-binary matched=" + matched
        + " rewritten=" + rewritten + " counters=" + counters);
    check(matched >= 3, "paao.bs-affine-fires", "matched=" + matched);
    check(rewritten == matched && rewritten >= 3, "paao.bs-affine-rewrites",
        "rewritten=" + rewritten + " matched=" + matched);
    check(counters.getOrDefault("rewrote/join-counted-unroll", 0L) >= 3,
        "paao.bs-join-unroll-fires", String.valueOf(counters));
    try {
      JstgVerify.verify(def);
      ok("paao.bs-verify-post-opt");
    } catch (Exception e) {
      check(false, "paao.bs-verify-post-opt", String.valueOf(e.getMessage()));
    }
    try {
      String text = Writer.write(def);
      Doc back = Reader.read(text.getBytes(StandardCharsets.UTF_8));
      check(Writer.write(back).equals(text), "paao.bs-roundtrip-idempotent");
    } catch (Exception e) {
      check(false, "paao.bs-roundtrip-idempotent", String.valueOf(e));
    }
    compileRealThroughMain(REAL_BS_MAIN, REAL_BS_HARNESS, def,
        "bytestring-builder-binary");

    Doc json = Reader.read(Files.readAllBytes(REAL_JSON_MAIN));
    OptCtx jctx = new OptCtx(true, 4);
    JstgOpt.run(json, "default", jctx);
    check(jctx.statsFor("counted-array-loop").matchedSites() == 0,
        "paao.json-still-zero",
        "matched=" + jctx.statsFor("counted-array-loop").matchedSites());
  }

  private static Path firstPresent(Path... paths) {
    for (Path p : paths) {
      if (Files.isDirectory(p)) {
        return p;
      }
    }
    return null;
  }

  private static void compileRealThroughMain(
      Path mainPath, Path harnessPath, Doc optMain, String tag) throws Exception {
    Path bootDocs = firstPresent(
        Paths.get(".build/boot-archive/docs"),
        Paths.get("../../.build/boot-archive/docs"),
        Paths.get("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/docs"));
    Path closureDocs = firstPresent(
        Paths.get(".build/testsuite-closure"),
        Paths.get("../../.build/testsuite-closure"),
        Paths.get("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/testsuite-closure"));
    check(bootDocs != null, "paao.boot-docs-present-" + tag);
    check(closureDocs != null, "paao.closure-docs-present-" + tag);
    if (bootDocs == null || closureDocs == null) {
      return;
    }
    Doc harnessDoc =
        Reader.read(Files.readAllBytes(harnessPath));
    Path work = Files.createTempDirectory("paao-real-");
    Path optMainPath = work.resolve("Main.jstg.json");
    Path harnessOutPath = work.resolve("BenchmarkHarness.jstg.json");
    Files.writeString(optMainPath, Writer.write(optMain), StandardCharsets.UTF_8);
    Files.writeString(harnessOutPath, Writer.write(harnessDoc), StandardCharsets.UTF_8);
    Path jar = work.resolve(tag + ".jar");
    List<String> argv = new ArrayList<>();
    argv.add("--jar");
    argv.add(jar.toString());
    argv.add("--boot-docs");
    argv.add(bootDocs.toString());
    argv.add("--boot-docs");
    argv.add(closureDocs.toString());
    argv.add(optMainPath.toString());
    argv.add(harnessOutPath.toString());
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "paao.main-compile-" + tag, "status=" + status);
    if (status != 0 || !Files.isRegularFile(jar)) {
      return;
    }
    Map<String, byte[]> entries = new LinkedHashMap<>();
    String linkJson = null;
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      var en = jf.entries();
      while (en.hasMoreElements()) {
        var e = en.nextElement();
        if (e.isDirectory()) {
          continue;
        }
        try (var in = jf.getInputStream(e)) {
          byte[] bytes = in.readAllBytes();
          entries.put(e.getName(), bytes);
          if (e.getName().equals("hs/main/Main.link.json")) {
            linkJson = new String(bytes, StandardCharsets.UTF_8);
          }
        }
      }
    }
    check(linkJson != null, "paao.link-present-" + tag);
    if (linkJson != null) {
      String[] segments = linkJson.split("\"kind\":\"refused\"");
      check(segments.length == 1, "paao.zero-refused-" + tag,
          "refused=" + (segments.length - 1)
              + (segments.length > 1
                  ? " ctx=" + segments[1].substring(0, Math.min(200, segments[1].length()))
                  : ""));
    }
    try {
      Map<String, byte[]> byInternal = new LinkedHashMap<>();
      for (Map.Entry<String, byte[]> e : entries.entrySet()) {
        if (e.getKey().endsWith(".class")) {
          byInternal.put(
              e.getKey().substring(0, e.getKey().length() - ".class".length()),
              e.getValue());
        }
      }
      new Loader(byInternal).verify("hs/main/Main", "hs/main/Main");
      ok("paao.loader-verify-" + tag);
    } catch (Throwable t) {
      check(false, "paao.loader-verify-" + tag, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Gate 2
  // Synthetic loops: an affine-headed MutableByteArray# fill and an
  // affine-headed ByteArray# checksum (linear direct-index bodies over a
  // derived index d = base +# raw under a double bound), plus a
  // plain-headed fill feeding a switched checksum (counter switch with a
  // literal entry, the join-counted-unroll shape). Must rewrite exactly
  // four times (affine fill + affine reduce + plain fill + unroll), verify
  // before and after, round-trip identically, and execute with bit-for-bit
  // parity (none vs default vs a Java reference) across lengths, bases,
  // and seeds.

  private static Expr modValueTree(Ident idx, Ident seed, Ident join, String tag) {
    Expr useFixed = new App(join, List.of(new VarArg(lid(tag + "V"))));
    Expr useZero = new App(join, List.of(new LitArg(intLit("0"))));
    Expr v = primCase(binderOf(lid(tag + "V"), INT), Rep.INT,
        op("+#", List.of(var(lid(tag + "R")), var(lid(tag + "C3"))), INT), useFixed);
    Expr c3 = primCase(binderOf(lid(tag + "C3"), INT), Rep.INT,
        op("andI#", List.of(var(lid(tag + "C2")), new LitArg(intLit("251"))), INT), v);
    Expr c2 = primCase(binderOf(lid(tag + "C2"), INT), Rep.INT,
        op("-#", List.of(new LitArg(intLit("0")), var(lid(tag + "C1"))), INT), c3);
    Expr c1 = primCase(binderOf(lid(tag + "C1"), INT), Rep.INT,
        op("andI#", List.of(var(lid(tag + "C")), new LitArg(intLit("1"))), INT), c2);
    Expr c = new CaseE(op("<#", List.of(var(lid(tag + "X")), new LitArg(intLit("0"))), INT),
        binderOf(lid(tag + "C"), INT), primAlt(), List.of(defaultAlt(c1)));
    Expr rem = new CaseE(op("remInt#", List.of(var(lid(tag + "X")), new LitArg(intLit("251"))), INT),
        binderOf(lid(tag + "R"), INT), primAlt(),
        List.of(defaultAlt(c), litAlt("0", useZero)));
    return primCase(binderOf(lid(tag + "X"), INT), Rep.INT,
        op("+#", List.of(var(idx), var(seed)), INT), rem);
  }

  /** Shape knob for the affine reduce builder (negatives vary one knob). */
  private record AffLoopShape(String preludeOp, String lowerOp, Arg lowerArg,
      String upperOp, String stepOp, boolean threadBuf) {}

  private static AffLoopShape cleanAffineShape() {
    return new AffLoopShape("+#", "<#", new LitArg(intLit("0")), ">=#", "+#", false);
  }

  /** Affine reduce over a direct ByteArray#: sum of zero-extended bytes. */
  private static LetE affineReduceLoop(Ident buf, Ident len, Ident base, String tag,
      AffLoopShape shape) {
    Ident raw = uq(tag + "raw");
    Ident acc = uq(tag + "acc");
    Ident buft = uq(tag + "buft");
    Ident goR = uq(tag + "goR");
    Ident d = uq(tag + "d");
    Ident lw = uq(tag + "lw");
    Ident lw2 = uq(tag + "lw2");
    Ident b = uq(tag + "b");
    Ident w8 = uq(tag + "w8");
    Ident wi = uq(tag + "wi");
    Ident na = uq(tag + "na");
    Ident nr = uq(tag + "nr");
    Ident loadBuf = shape.threadBuf() ? buft : buf;
    Expr tail = shape.threadBuf()
        ? new App(goR, List.of(var(nr), var(na), var(buft)))
        : new App(goR, List.of(var(nr), var(na)));
    Expr fold = primCase(binderOf(na, INT), Rep.INT,
        op("+#", List.of(var(acc), var(wi)), INT), tail);
    Expr step = primCase(binderOf(nr, INT), Rep.INT,
        op(shape.stepOp(), List.of(var(raw), new LitArg(intLit("1"))), INT), fold);
    Expr zextInt = primCase(binderOf(wi, INT), Rep.INT,
        op("word2Int#", List.of(var(w8)), INT), step);
    Expr zextWord = primCase(binderOf(w8, WORD), Rep.WORD,
        op("word8ToWord#", List.of(var(b)), WORD), zextInt);
    Expr load = primCase(binderOf(b, WORD8), Rep.WORD8,
        op("indexWord8Array#", List.of(var(loadBuf), var(d)), WORD8), zextWord);
    Expr exit = new App(acc, List.of());
    Expr upper = new CaseE(op(shape.upperOp(), List.of(var(d), var(len)), INT),
        binderOf(lw2, INT), primAlt(), List.of(defaultAlt(load), litAlt("1", exit)));
    Arg lowerBound = shape.lowerArg() != null ? shape.lowerArg() : var(len);
    Expr lower = new CaseE(op(shape.lowerOp(), List.of(var(d), lowerBound), INT),
        binderOf(lw, INT), primAlt(), List.of(defaultAlt(upper), litAlt("1", exit)));
    Expr head = primCase(binderOf(d, INT), Rep.INT,
        op(shape.preludeOp(), List.of(var(base), var(raw)), INT), lower);
    List<Binder> goArgs = new ArrayList<>(List.of(binderOf(raw, INT), binderOf(acc, INT)));
    if (shape.threadBuf()) {
      goArgs.add(binderOf(buft, UNLIFTED));
    }
    Closure goCl = new Closure("reentrant", "none",
        List.of(goR, buf, len, base), goArgs, head, INT, false);
    List<Arg> entryArgs = new ArrayList<>(
        List.of(new LitArg(intLit("0")), new LitArg(intLit("0"))));
    if (shape.threadBuf()) {
      entryArgs.add(var(buf));
    }
    return new LetE(false, true, List.of(new Bind(binderOf(goR, LIFTED), goCl)),
        new App(goR, entryArgs));
  }

  /**
   * Affine fill of a MutableByteArray# via a nested store join.
   * {@code rawValue} builds the refusal shape whose stored value is the raw
   * counter itself (never a pure function of the derived index).
   * {@code exitArm} is the shared continuation both bound-test exits call
   * (mirroring real exit joins); names it references beyond the loop
   * arguments arrive via {@code extraFree}.
   */
  private static LetE affineFillLoop(Ident buf, Ident len, Ident base, Ident seed,
      Ident st, Expr exitArm, String tag, boolean rawValue, List<Ident> extraFree) {
    Ident raw = uq(tag + "raw");
    Ident goF = uq(tag + "goF");
    Ident fj = uq(tag + "fj");
    Ident v = uq(tag + "v");
    Ident w = uq(tag + "w");
    Ident w8 = uq(tag + "w8");
    Ident ni = uq(tag + "ni");
    Ident sW = uq(tag + "sW");
    Ident d = uq(tag + "d");
    Ident lw = uq(tag + "lw");
    Ident lw2 = uq(tag + "lw2");
    Expr stepTail = new App(goF, List.of(var(ni)));
    Expr step = primCase(binderOf(ni, INT), Rep.INT,
        op("+#", List.of(var(raw), new LitArg(intLit("1"))), INT), stepTail);
    Expr write = new CaseE(
        op("writeWord8Array#", List.of(var(buf), var(d), var(w8), var(st)), EMPTY_REPS),
        binderOf(sW, EMPTY_REPS), multiAlt(0), List.of(soloAlt(List.of(), step)));
    Expr narrowWord8 = primCase(binderOf(w8, WORD8), Rep.WORD8,
        op("wordToWord8#", List.of(var(w)), WORD8), write);
    Expr narrowWord = primCase(binderOf(w, WORD), Rep.WORD,
        op("int2Word#", List.of(var(v)), WORD), narrowWord8);
    Closure fjCl = new Closure("reentrant", "none",
        List.of(buf, d, raw, goF), List.of(binderOf(v, INT)), narrowWord, INT, false);
    Expr value = rawValue
        ? new App(fj, List.of(var(raw)))
        : modValueTree(d, seed, fj, tag);
    Expr bodyArm = new LetE(false, false,
        List.of(new Bind(binderOf(fj, LIFTED), fjCl)), value);
    Expr upper = new CaseE(op(">=#", List.of(var(d), var(len)), INT),
        binderOf(lw2, INT), primAlt(), List.of(defaultAlt(bodyArm), litAlt("1", exitArm)));
    Expr lower = new CaseE(op("<#", List.of(var(d), new LitArg(intLit("0"))), INT),
        binderOf(lw, INT), primAlt(), List.of(defaultAlt(upper), litAlt("1", exitArm)));
    Expr head = primCase(binderOf(d, INT), Rep.INT,
        op("+#", List.of(var(base), var(raw)), INT), lower);
    List<Ident> goFree = new ArrayList<>(List.of(goF, buf, len, base));
    if (!seed.key().equals(base.key())) {
      goFree.add(seed);
    }
    for (Ident x : extraFree) {
      if (goFree.stream().noneMatch(y -> y.key().equals(x.key()))) {
        goFree.add(x);
      }
    }
    Closure goFCl = new Closure("reentrant", "none",
        goFree, List.of(binderOf(raw, INT)), head, INT,
        false);
    return new LetE(false, true, List.of(new Bind(binderOf(goF, LIFTED), goFCl)),
        new App(goF, List.of(new LitArg(intLit("0")))));
  }

  /**
   * One entry {@code affCk(len, base)}: allocate, affine-fill with
   * {@code (d + base) mod 251} at {@code d = base + raw}, freeze, affine
   * checksum the whole buffer, return the sum.
   */
  private static Bind affCkEntry() {
    return affCkEntry(cleanAffineShape(), false);
  }

  private static Bind affCkEntry(AffLoopShape reduceShape, boolean rawFill) {
    Ident len = uq("len");
    Ident base = uq("base");
    Ident st = voidIdent();
    Ident mba = uq("mba");
    Ident ba = uq("ba");
    Ident kwA = uq("kwA");
    Ident kwF = uq("kwF");
    LetE red = affineReduceLoop(ba, len, base, "r", reduceShape);
    Expr runR = red.body();
    Expr frozen = new CaseE(
        op("unsafeFreezeByteArray#", List.of(var(mba), var(st)), UNLIFTED),
        binderOf(kwF, UNLIFTED), multiAlt(1),
        List.of(soloAlt(List.of(binderOf(ba, UNLIFTED)),
            new LetE(red.noEscape(), true, red.binds(), runR))));
    // Shared exit continuation (mirroring real exit joins): both bound-test
    // exits call done(0) instead of duplicating freeze+checksum. The dummy
    // argument keeps the linker from classifying the closure as a thunk.
    Ident done = uq("done");
    Ident doneV = uq("doneV");
    Closure doneCl = new Closure("reentrant", "none",
        List.of(mba, len, base), List.of(binderOf(doneV, INT)), frozen, INT, false);
    LetE fill = affineFillLoop(mba, len, base, base, st,
        new App(done, List.of(new LitArg(intLit("0")))),
        "f", rawFill, List.of(done));
    Expr body = new CaseE(op("newByteArray#", List.of(var(len), var(st)), UNLIFTED),
        binderOf(kwA, UNLIFTED), multiAlt(1),
        List.of(soloAlt(List.of(binderOf(mba, UNLIFTED)),
            new LetE(false, false, List.of(new Bind(binderOf(done, LIFTED), doneCl)),
                fill))));
    Closure entry = new Closure("reentrant", "none", List.of(),
        List.of(binderOf(len, INT), binderOf(base, INT)), body, INT, false);
    return new Bind(topBinder("affCk", LIFTED), entry);
  }

  private static final long[] PAAO_LENGTHS = {0, 1, 7, 8, 9, 16, 65, 1024};
  private static final long[] PAAO_BASES = {-42, 0, 7};

  private static long mod251(long x) {
    long r = x % 251;
    return r < 0 ? r + 251 : r;
  }

  /**
   * Switched reduce over a direct ByteArray#: plain counted head, body ends
   * in a counter switch {@code case i of { L -> exit(acc); _ -> fold+tail }}
   * with a literal entry index. This is the join-counted-unroll shape: the
   * last iteration peels into the exit arm instead of the tail.
   */
  private static final long SW_LAST = 43;

  private static LetE switchReduceLoop(Ident buf, Ident len, String tag) {
    return switchReduceLoop(buf, len, tag, false);
  }

  /**
   * Switched reduce with a {@code formalExit} knob: {@code true} restores the
   * pre-fix tail- {@code App(acc, [])} "return" in the exit arms (no outer
   * exit join), which the join-counted-unroll rule must fail closed on.
   */
  private static LetE switchReduceLoop(Ident buf, Ident len, String tag,
      boolean formalExit) {
    Ident i = uq(tag + "i");
    Ident acc = uq(tag + "acc");
    Ident goS = uq(tag + "goS");
    Ident eX = uq(tag + "eX");
    Ident eA = uq(tag + "eA");
    Ident lw = uq(tag + "lw");
    Ident w = uq(tag + "w");
    Ident b = uq(tag + "b");
    Ident w8 = uq(tag + "w8");
    Ident wi = uq(tag + "wi");
    Ident na = uq(tag + "na");
    Ident ni = uq(tag + "ni");
    Expr tail = new App(goS, List.of(var(ni), var(na)));
    Expr fold = primCase(binderOf(na, INT), Rep.INT,
        op("+#", List.of(var(acc), var(wi)), INT), tail);
    Expr step = primCase(binderOf(ni, INT), Rep.INT,
        op("+#", List.of(var(w), new LitArg(intLit("1"))), INT), fold);
    Expr zextInt = primCase(binderOf(wi, INT), Rep.INT,
        op("word2Int#", List.of(var(w8)), INT), step);
    Expr zextWord = primCase(binderOf(w8, WORD), Rep.WORD,
        op("word8ToWord#", List.of(var(b)), WORD), zextInt);
    Expr load = primCase(binderOf(b, WORD8), Rep.WORD8,
        op("indexWord8Array#", List.of(var(buf), var(i)), WORD8), zextWord);
    // Genuine exit join bound outside the worker nest (the exitification
    // shape the join-counted-unroll rule recognizes): a tail App(acc, [])
    // "return" in fun position is refused by the pass, so the exit arms call
    // the join with the final accumulator instead.
    Expr exit;
    List<Ident> goFree;
    Closure eXCl = null;
    if (formalExit) {
      exit = new App(acc, List.of());
      goFree = new ArrayList<>(List.of(goS, buf, len));
    } else {
      eXCl = new Closure("reentrant", "none", List.of(),
          List.of(binderOf(eA, INT)), new App(eA, List.of()), INT, false);
      exit = new App(eX, List.of(var(acc)));
      goFree = new ArrayList<>(List.of(goS, buf, len, eX));
    }
    Expr dispatch = new CaseE(new App(i, List.of()), binderOf(w, INT), primAlt(),
        List.of(defaultAlt(load), litAlt(String.valueOf(SW_LAST), exit)));
    Expr head = new CaseE(op(">=#", List.of(var(i), var(len)), INT),
        binderOf(lw, INT), primAlt(), List.of(defaultAlt(dispatch), litAlt("1", exit)));
    Closure goCl = new Closure("reentrant", "none", goFree,
        List.of(binderOf(i, INT), binderOf(acc, INT)), head, INT, false);
    LetE nest = new LetE(false, true, List.of(new Bind(binderOf(goS, LIFTED), goCl)),
        new App(goS, List.of(new LitArg(intLit("0")), new LitArg(intLit("0")))));
    if (formalExit) {
      return nest;
    }
    return new LetE(false, false, List.of(new Bind(binderOf(eX, LIFTED), eXCl)), nest);
  }

  /** Plain-headed fill of a MutableByteArray# via a nested store join. */
  private static LetE plainFillLoop(Ident buf, Ident len, Ident seed,
      Ident st, Expr exitArm, String tag, List<Ident> extraFree) {
    Ident raw = uq(tag + "raw");
    Ident goF = uq(tag + "goF");
    Ident fj = uq(tag + "fj");
    Ident v = uq(tag + "v");
    Ident w = uq(tag + "w");
    Ident w8 = uq(tag + "w8");
    Ident ni = uq(tag + "ni");
    Ident sW = uq(tag + "sW");
    Ident lw = uq(tag + "lw");
    Expr stepTail = new App(goF, List.of(var(ni)));
    Expr step = primCase(binderOf(ni, INT), Rep.INT,
        op("+#", List.of(var(raw), new LitArg(intLit("1"))), INT), stepTail);
    Expr write = new CaseE(
        op("writeWord8Array#", List.of(var(buf), var(raw), var(w8), var(st)), EMPTY_REPS),
        binderOf(sW, EMPTY_REPS), multiAlt(0), List.of(soloAlt(List.of(), step)));
    Expr narrowWord8 = primCase(binderOf(w8, WORD8), Rep.WORD8,
        op("wordToWord8#", List.of(var(w)), WORD8), write);
    Expr narrowWord = primCase(binderOf(w, WORD), Rep.WORD,
        op("int2Word#", List.of(var(v)), WORD), narrowWord8);
    Closure fjCl = new Closure("reentrant", "none",
        List.of(buf, raw, goF), List.of(binderOf(v, INT)), narrowWord, INT, false);
    Expr value = modValueTree(raw, seed, fj, tag);
    Expr bodyArm = new LetE(false, false,
        List.of(new Bind(binderOf(fj, LIFTED), fjCl)), value);
    Expr head = new CaseE(op(">=#", List.of(var(raw), var(len)), INT),
        binderOf(lw, INT), primAlt(), List.of(defaultAlt(bodyArm), litAlt("1", exitArm)));
    List<Ident> goFree = new ArrayList<>(List.of(goF, buf, len, seed));
    for (Ident x : extraFree) {
      if (goFree.stream().noneMatch(y -> y.key().equals(x.key()))) {
        goFree.add(x);
      }
    }
    Closure goFCl = new Closure("reentrant", "none",
        goFree, List.of(binderOf(raw, INT)), head, INT, false);
    return new LetE(false, true, List.of(new Bind(binderOf(goF, LIFTED), goFCl)),
        new App(goF, List.of(new LitArg(intLit("0")))));
  }

  /**
   * One entry {@code swCk(len, seed)}: allocate, plain-fill with
   * {@code (i + seed) mod 251}, freeze, switched checksum (peels iteration
   * {@code SW_LAST} into the exit arm), return the sum.
   */
  private static Bind swCkEntry() {
    return swCkEntry(false);
  }

  /** {@code formalExit} restores the tail-return exit the unroll must refuse. */
  private static Bind swCkEntry(boolean formalExit) {
    Ident len = uq("len");
    Ident seed = uq("seed");
    Ident st = voidIdent();
    Ident mba = uq("mba");
    Ident ba = uq("ba");
    Ident kwA = uq("kwA");
    Ident kwF = uq("kwF");
    Ident done = uq("done");
    Ident doneV = uq("doneV");
    LetE red = switchReduceLoop(ba, len, "s", formalExit);
    Expr runR = red.body();
    Expr frozen = new CaseE(
        op("unsafeFreezeByteArray#", List.of(var(mba), var(st)), UNLIFTED),
        binderOf(kwF, UNLIFTED), multiAlt(1),
        List.of(soloAlt(List.of(binderOf(ba, UNLIFTED)),
            new LetE(red.noEscape(), true, red.binds(), runR))));
    Closure doneCl = new Closure("reentrant", "none",
        List.of(mba, len, seed), List.of(binderOf(doneV, INT)), frozen, INT, false);
    LetE fill = plainFillLoop(mba, len, seed, st, new App(done, List.of(new LitArg(intLit("0")))), "p",
        List.of(done));
    Expr body = new CaseE(op("newByteArray#", List.of(var(len), var(st)), UNLIFTED),
        binderOf(kwA, UNLIFTED), multiAlt(1),
        List.of(soloAlt(List.of(binderOf(mba, UNLIFTED)),
            new LetE(false, false, List.of(new Bind(binderOf(done, LIFTED), doneCl)),
                fill))));
    Closure entry = new Closure("reentrant", "none", List.of(),
        List.of(binderOf(len, INT), binderOf(seed, INT)), body, INT, false);
    return new Bind(topBinder("swCk", LIFTED), entry);
  }

  /** Java reference: fill d in [base, len) with (d + base) mod 251, sum all. */
  private static long javaRef(long len, long base) {
    byte[] buf = new byte[(int) len];
    for (long raw = 0;; raw++) {
      long d = base + raw;
      if (d < 0 || d >= len) {
        break;
      }
      buf[(int) d] = (byte) (mod251(d + base) & 0xFF);
    }
    long sum = 0;
    for (byte x : buf) {
      sum += x & 0xFF;
    }
    return sum;
  }

  /** Java reference for {@code swCk}: plain fill, switch-peeled checksum. */
  private static long swRef(long len, long seed) {
    byte[] buf = new byte[(int) len];
    for (long i = 0; i < len; i++) {
      buf[(int) i] = (byte) (mod251(i + seed) & 0xFF);
    }
    long sum = 0;
    for (long i = 0; i < len; i++) {
      if (i == SW_LAST) {
        break;
      }
      sum += buf[(int) i] & 0xFF;
    }
    return sum;
  }

  private static final long[] PAAO_SW_LENGTHS = {0, 1, 7, 8, 9, 16, 43, 44, 65};

  private static void gate2SyntheticAffineParity() throws Exception {
    uqSeq = 0;
    Doc raw = freshDoc(List.of(affCkEntry(), swCkEntry()));
    try {
      JstgVerify.verify(raw);
      ok("paao.affine-verify");
    } catch (Exception e) {
      check(false, "paao.affine-verify", String.valueOf(e.getMessage()));
      return;
    }
    OptCtx defCtx = new OptCtx(true, 4);
    Doc def = JstgOpt.run(raw, "default", defCtx);
    long calRewrites = defCtx.statsFor("counted-array-loop").rewrittenSites();
    long calMatched = defCtx.statsFor("counted-array-loop").matchedSites();
    Map<String, Long> counters = defCtx.statsFor("counted-array-loop").counters();
    System.out.println("info paao.synthetic matched=" + calMatched
        + " rewritten=" + calRewrites + " counters=" + counters
        + " recloops=" + recLoopKeys(raw));
    check(calMatched == 4, "paao.affine-head-matches", "matched=" + calMatched);
    check(calRewrites == 4, "paao.affine-rewrites", "rewritten=" + calRewrites);
    check(counters.getOrDefault("matched/loop-head-affine", 0L) == 2
        && counters.getOrDefault("matched/loop-head", 0L) == 1,
        "paao.affine-head-rule", String.valueOf(counters));
    check(counters.getOrDefault("rewrote/fill", 0L) == 2
        && counters.getOrDefault("rewrote/reduce", 0L) == 1
        && counters.getOrDefault("rewrote/join-counted-unroll", 0L) == 1,
        "paao.affine-fill-reduce-unroll", String.valueOf(counters));
    try {
      JstgVerify.verify(def);
      ok("paao.affine-verify-post-opt");
    } catch (Exception e) {
      check(false, "paao.affine-verify-post-opt", String.valueOf(e.getMessage()));
    }
    try {
      String text = Writer.write(def);
      Doc back = Reader.read(text.getBytes(StandardCharsets.UTF_8));
      check(Writer.write(back).equals(text), "paao.affine-roundtrip-idempotent");
    } catch (Exception e) {
      check(false, "paao.affine-roundtrip-idempotent", String.valueOf(e));
    }
    OptCtx noneCtx = new OptCtx(true, 4);
    Doc none = JstgOpt.run(raw, "none", noneCtx);
    Map<String, byte[]> noneEntries = compileDoc(none, "none", "--opt-jstg=none");
    Map<String, byte[]> defEntries = compileDoc(def, "def", "--opt-jstg=none");
    if (noneEntries == null || defEntries == null) {
      return;
    }
    Map<String, Info> noneInfos = linkAll(noneEntries, "none");
    Map<String, Info> defInfos = linkAll(defEntries, "def");
    if (noneInfos == null || defInfos == null) {
      return;
    }
    for (long len : PAAO_LENGTHS) {
      for (long base : PAAO_BASES) {
        long expect = javaRef(len, base);
        long pre;
        long post;
        try {
          pre = runEntry(noneInfos.get("affCk"), len, base);
          post = runEntry(defInfos.get("affCk"), len, base);
        } catch (Exception e) {
          check(false, "paao.parity-affCk-len" + len + "-base" + base, String.valueOf(e));
          continue;
        }
        check(pre == expect && post == expect,
            "paao.parity-affCk-len" + len + "-base" + base,
            "none=" + pre + " def=" + post + " ref=" + expect);
      }
    }
    for (long len : PAAO_SW_LENGTHS) {
      for (long seed : PAAO_BASES) {
        long expect = swRef(len, seed);
        long pre;
        long post;
        try {
          pre = runEntry(noneInfos.get("swCk"), len, seed);
          post = runEntry(defInfos.get("swCk"), len, seed);
        } catch (Exception e) {
          check(false, "paao.parity-swCk-len" + len + "-seed" + seed, String.valueOf(e));
          continue;
        }
        check(pre == expect && post == expect,
            "paao.parity-swCk-len" + len + "-seed" + seed,
            "none=" + pre + " def=" + post + " ref=" + expect);
      }
    }
  }

  private static Map<String, byte[]> compileDoc(Doc doc, String tag, String optFlag) {
    String spec = "none";
    if (optFlag != null && optFlag.startsWith("--opt-jstg=")) {
      spec = optFlag.substring("--opt-jstg=".length());
    }
    String prev = System.getProperty("ghcjvm.opt.jstg");
    System.setProperty("ghcjvm.opt.jstg", spec);
    try {
      Path work = Files.createTempDirectory("paao-diff-");
      Path json = work.resolve(MODULE + ".jstg.json");
      Files.writeString(json, Writer.write(doc), StandardCharsets.UTF_8);
      return Main.compile(List.of(json));
    } catch (Exception e) {
      check(false, "paao.compile-" + tag, String.valueOf(e));
      return null;
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.opt.jstg");
      } else {
        System.setProperty("ghcjvm.opt.jstg", prev);
      }
    }
  }

  private static Map<String, Info> linkAll(
      Map<String, byte[]> entries, String tag) {
    try {
      String internal = "hs/" + UNIT + "/" + MODULE;
      Map<String, byte[]> byInternal = new LinkedHashMap<>();
      for (Map.Entry<String, byte[]> e : entries.entrySet()) {
        if (e.getKey().endsWith(".class")) {
          String key = e.getKey().substring(0, e.getKey().length() - ".class".length());
          byInternal.put(key, e.getValue());
        }
      }
      new Loader(byInternal).verify(internal, internal);
      ok("paao.loader-" + tag);
      Map<String, Info> out = new LinkedHashMap<>();
      Linker linker = new Linker(entries);
      out.put("affCk", linker.link(MODULE, "affCk", 2,
          List.of("int", "int"), List.of("int")));
      out.put("swCk", linker.link(MODULE, "swCk", 2,
          List.of("int", "int"), List.of("int")));
      ok("paao.link-" + tag);
      return out;
    } catch (Throwable t) {
      check(false, "paao.link-" + tag, String.valueOf(t));
      return null;
    }
  }

  private static long runEntry(Info info, long len, long base) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = len;
    f.w[1] = base;
    f.next = info;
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

  // ------------------------------------------------------------ Gate 3
  // Refusals: shapes outside the affine counted-loop contract must fail
  // open with zero rewrites for the offending loop. Each document holds the
  // clean affine fill plus one mutated affine reduce (or a mutated fill),
  // so the surviving loop pins the harness valid while the mutant refuses.

  private static long[] runCountedArrayLoopAlone(Doc doc, String tag) {
    try {
      JstgVerify.verify(doc);
      ok("paao." + tag + "-verify");
    } catch (Exception e) {
      check(false, "paao." + tag + "-verify", String.valueOf(e.getMessage()));
      return new long[] {-1, -1};
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc out;
    try {
      out = JstgOpt.runPasses(doc, List.of(JstgOpt.forName("counted-array-loop")), ctx);
    } catch (Exception e) {
      check(false, "paao." + tag + "-opt", String.valueOf(e));
      return new long[] {-1, -1};
    }
    try {
      JstgVerify.verify(out);
      ok("paao." + tag + "-post-verify");
    } catch (Exception e) {
      check(false, "paao." + tag + "-post-verify", String.valueOf(e.getMessage()));
    }
    long m = ctx.statsFor("counted-array-loop").matchedSites();
    long r = ctx.statsFor("counted-array-loop").rewrittenSites();
    System.out.println("info paao." + tag + " matched=" + m + " rewritten=" + r
        + " recloops=" + recLoopKeys(doc));
    return new long[] {m, r};
  }

  /** Binder keys of every recursive single-bind loop in the document. */
  private static java.util.List<String> recLoopKeys(Doc doc) {
    java.util.List<String> out = new java.util.ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          collectRecLoops(b.rhs(), out);
        }
      }
    }
    return out;
  }

  private static void collectRecLoops(Rhs rhs, java.util.List<String> out) {
    if (rhs instanceof Closure cl) {
      collectRecLoopsE(cl.body(), out);
    }
  }

  private static void collectRecLoopsE(Expr e, java.util.List<String> out) {
    if (e instanceof CaseE c) {
      collectRecLoopsE(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectRecLoopsE(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      if (l.rec() && l.binds().size() == 1) {
        out.add(l.binds().get(0).binder().id().key());
      }
      for (Bind b : l.binds()) {
        collectRecLoops(b.rhs(), out);
      }
      collectRecLoopsE(l.body(), out);
    }
  }

  private static void gate3Refusals() throws Exception {
    // Positive control: the clean pair rewrites twice through the lone pass.
    uqSeq = 0;
    long[] pos = runCountedArrayLoopAlone(
        freshDoc(List.of(affCkEntry(cleanAffineShape(), false))), "pos-clean");
    check(pos[0] == 2 && pos[1] == 2, "paao.pos-clean-fires",
        "matched=" + pos[0] + " rewritten=" + pos[1]);
    // Scaled prelude (*#): not an affine head at all.
    uqSeq = 0;
    AffLoopShape scaled = new AffLoopShape("*#", "<#", new LitArg(intLit("0")),
        ">=#", "+#", false);
    long[] n1 = runCountedArrayLoopAlone(
        freshDoc(List.of(affCkEntry(scaled, false))), "neg-scaled-prelude");
    check(n1[0] == 1 && n1[1] == 1, "neg-scaled-prelude-refused",
        "matched=" + n1[0] + " rewritten=" + n1[1]);
    // Wrong-direction upper bound (<=#): the bound test never splits.
    uqSeq = 0;
    AffLoopShape leBound = new AffLoopShape("+#", "<#", new LitArg(intLit("0")),
        "<=#", "+#", false);
    long[] n2 = runCountedArrayLoopAlone(
        freshDoc(List.of(affCkEntry(leBound, false))), "neg-le-bound");
    check(n2[0] == 1 && n2[1] == 1, "neg-le-bound-refused",
        "matched=" + n2[0] + " rewritten=" + n2[1]);
    // Negative step (-#): the head parses, the body refuses.
    uqSeq = 0;
    AffLoopShape negStep = new AffLoopShape("+#", "<#", new LitArg(intLit("0")),
        ">=#", "-#", false);
    long[] n3 = runCountedArrayLoopAlone(
        freshDoc(List.of(affCkEntry(negStep, false))), "neg-neg-step");
    check(n3[0] == 2 && n3[1] == 1, "neg-neg-step-refused",
        "matched=" + n3[0] + " rewritten=" + n3[1]);
    // Double upper bound: no lower test, the head refuses (null reuses len).
    uqSeq = 0;
    AffLoopShape dblUpper = new AffLoopShape("+#", ">=#", null,
        ">=#", "+#", false);
    long[] n5 = runCountedArrayLoopAlone(
        freshDoc(List.of(affCkEntry(dblUpper, false))), "neg-double-upper");
    check(n5[0] == 1 && n5[1] == 1, "neg-double-upper-refused",
        "matched=" + n5[0] + " rewritten=" + n5[1]);
    // Loop-carried buffer: the load buffer is a loop argument (aliasing).
    uqSeq = 0;
    AffLoopShape thrBuf = new AffLoopShape("+#", "<#", new LitArg(intLit("0")),
        ">=#", "+#", true);
    long[] n6 = runCountedArrayLoopAlone(
        freshDoc(List.of(affCkEntry(thrBuf, false))), "neg-threaded-buffer");
    check(n6[0] == 2 && n6[1] == 1, "neg-threaded-buffer-refused",
        "matched=" + n6[0] + " rewritten=" + n6[1]);
    // Raw-counter-valued fill: the value is never pure in the derived index.
    uqSeq = 0;
    long[] n4 = runCountedArrayLoopAlone(
        freshDoc(List.of(affCkEntry(cleanAffineShape(), true))), "neg-raw-value");
    check(n4[0] == 2 && n4[1] == 1, "neg-raw-value-refused",
        "matched=" + n4[0] + " rewritten=" + n4[1]);
    // Formal exit in fun position: the switched exit is a tail App(acc, [])
    // "return", not an exit-join call, so the unroll must fail closed (the
    // plain fill still rewrites).
    uqSeq = 0;
    long[] n7 = runCountedArrayLoopAlone(
        freshDoc(List.of(swCkEntry(true))), "neg-formal-exit");
    check(n7[0] == 2 && n7[1] == 1, "neg-formal-exit-refused",
        "matched=" + n7[0] + " rewritten=" + n7[1]);
  }
}
