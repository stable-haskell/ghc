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
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28C verification: general counted byte-loop 8-byte vectorization
 * ({@code counted-array-loop}).
 *
 * <p>Gate 1 (real-workload firing proof): load the real {@code -O1}
 * {@code Main.jstg.json} workloads ({@code bytearray-compare-copy} and
 * {@code addr-scan-copy}), run the {@code default} pipeline with lint, and
 * require {@code counted-array-loop} to fire on at least two sites each
 * (fill + checksum loops), with post-opt {@link JstgVerify} and a
 * {@link Writer} round-trip holding bit-for-bit.
 *
 * <p>Gate 2 (differential + speedup): self-contained JSTG modules exercising
 * {@code MutableByteArray#} fill + {@code ByteArray#} checksum and
 * {@code Addr#} fill + {@code Addr#} checksum — the exact
 * {@code (i + seed) mod 251} and {@code (i * 31 + seed) mod 251} value shapes
 * plus constant-fill and XOR reductions — run under {@code "none"} and
 * {@code "default"} across lengths and seeds, asserting bit-for-bit parity,
 * printing the {@code ns/op} speedup (paired interleaved median-of-ratios),
 * and asserting the {@code ByteArray#} regression floor ({@code Addr#} is
 * report-only: the JIT already auto-vectorizes the scalar raw-address loop).
 */
public final class Wave28CCountedArrayLoopCheck {
  private Wave28CCountedArrayLoopCheck() {}

  private static final Path REAL_BA_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytearray-compare-copy/Main.jstg.json");
  private static final Path REAL_BA_HARNESS = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytearray-compare-copy/BenchmarkHarness.jstg.json");
  private static final Path REAL_ADDR_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/addr-scan-copy/Main.jstg.json");
  private static final Path REAL_ADDR_HARNESS = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/addr-scan-copy/BenchmarkHarness.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1RealWorkloads();
      gate2Differential();
      gate3Refusals();
      gate4NegShiftFold();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "Wave28CCountedArrayLoopCheck: " + passed + "/" + total + " assertions passed");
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

  /**
   * Structural document equality. Plain {@code Doc.equals} can never hold
   * across a {@link Writer}/{@link Reader} round trip: {@code StringItem}
   * carries a raw {@code byte[]}, whose {@code equals} is reference identity,
   * so every document with string items compares unequal after a read even
   * when the serialization is bit-for-bit identical. This compares by value,
   * treating {@code byte[]} with content equality; anything else that differs
   * still fails.
   */
  private static boolean docsEqual(Doc a, Doc b) {
    return deepEqual(a, b);
  }

  private static boolean deepEqual(Object a, Object b) {
    if (a == b) {
      return true;
    }
    if (a == null || b == null) {
      return false;
    }
    if (a instanceof byte[] xa && b instanceof byte[] yb) {
      return Arrays.equals(xa, yb);
    }
    if (a instanceof List<?> xl && b instanceof List<?> yl) {
      if (xl.size() != yl.size()) {
        return false;
      }
      for (int i = 0; i < xl.size(); i++) {
        if (!deepEqual(xl.get(i), yl.get(i))) {
          return false;
        }
      }
      return true;
    }
    if (a instanceof Set<?> xs && b instanceof Set<?> ys) {
      if (xs.size() != ys.size() || !xs.containsAll(ys)) {
        return false;
      }
      return true;
    }
    if (a instanceof Map<?, ?> xm && b instanceof Map<?, ?> ym) {
      if (!xm.keySet().equals(ym.keySet())) {
        return false;
      }
      for (Object k : xm.keySet()) {
        if (!deepEqual(xm.get(k), ym.get(k))) {
          return false;
        }
      }
      return true;
    }
    Class<?> ca = a.getClass();
    if (!ca.equals(b.getClass())) {
      return false;
    }
    if (ca.isRecord()) {
      for (var comp : ca.getRecordComponents()) {
        try {
          if (!deepEqual(comp.getAccessor().invoke(a), comp.getAccessor().invoke(b))) {
            return false;
          }
        } catch (ReflectiveOperationException e) {
          throw new IllegalStateException(e);
        }
      }
      return true;
    }
    return a.equals(b);
  }

  // ------------------------------------------------------------ Gate 1

  private static void gate1RealWorkloads() throws Exception {
    gate1File(REAL_BA_MAIN, REAL_BA_HARNESS, "bytearray-compare-copy");
    gate1File(REAL_ADDR_MAIN, REAL_ADDR_HARNESS, "addr-scan-copy");
  }

  private static void gate1File(Path mainPath, Path harnessPath, String tag) throws Exception {
    check(Files.isRegularFile(mainPath), "w28c.real-present-" + tag + "-Main",
        String.valueOf(mainPath));
    check(Files.isRegularFile(harnessPath), "w28c.real-present-" + tag + "-Harness",
        String.valueOf(harnessPath));
    Doc doc = Reader.read(Files.readAllBytes(mainPath));
    check(doc.bindings() != null && !doc.bindings().isEmpty(),
        "w28c.real-parse-" + tag);
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.run(doc, "default", ctx);
    long rewritten = ctx.statsFor("counted-array-loop").rewrittenSites();
    long matched = ctx.statsFor("counted-array-loop").matchedSites();
    System.out.println(
        "info w28c." + tag + " matched=" + matched + " rewritten=" + rewritten);
    check(rewritten >= 2 && rewritten == matched, "w28c.fires-real-" + tag,
        "rewrittenSites=" + rewritten + " matched=" + matched + " need all matched sites rewritten");
    try {
      JstgVerify.verify(out);
      ok("w28c.verify-post-opt-" + tag);
    } catch (Exception e) {
      check(false, "w28c.verify-post-opt-" + tag, String.valueOf(e.getMessage()));
    }
    try {
      String text = Writer.write(out);
      Doc back = Reader.read(text.getBytes(StandardCharsets.UTF_8));
      check(docsEqual(back, out), "w28c.roundtrip-" + tag);
      check(Writer.write(back).equals(text), "w28c.roundtrip-idempotent-" + tag);
    } catch (Exception e) {
      check(false, "w28c.roundtrip-" + tag, String.valueOf(e));
    }
    // The word loop is an in-method let-no-escape join loop (zero heap
    // allocation), not a heap closure floated to top level: no
    // lift-floats assertion. Instead compile the real -O1 Main+Harness
    // through Main with boot-docs and require zero refused bindings.
    compileRealThroughMain(mainPath, harnessPath, out, tag);
  }

  private static Path firstPresent(Path... candidates) {
    for (Path p : candidates) {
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
    check(bootDocs != null, "w28c.boot-docs-present-" + tag,
        "need .build/boot-archive/docs");
    check(closureDocs != null, "w28c.closure-docs-present-" + tag,
        "need .build/testsuite-closure");
    if (bootDocs == null || closureDocs == null) {
      return;
    }
    Doc harnessDoc = Reader.read(Files.readAllBytes(harnessPath));
    Path work = Files.createTempDirectory("w28c-real-");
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
    check(status == 0, "w28c.main-compile-" + tag, "status=" + status);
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
    check(linkJson != null, "w28c.link-present-" + tag);
    if (linkJson != null) {
      String[] segments = linkJson.split("\"kind\":\"refused\"");
      check(segments.length == 1, "w28c.zero-refused-" + tag,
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
      ok("w28c.loader-verify-" + tag);
    } catch (Throwable t) {
      check(false, "w28c.loader-verify-" + tag, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Gate 2
  // Synthetic modules. Entries take unboxed (len, seed) and return the
  // checksum as Int#:
  //   fill bytes with v(i) then sum all bytes.
  // Value modes mirror the real -O1 shapes: ADD is (i + seed) mod 251 with
  // the remInt#/negativity-fixup tree, MUL is (i * 31 + seed) mod 251,
  // CONST stores the loop-invariant seed every lane, XOR folds with xorI#.

  private enum ValueMode { ADD, MUL, CONST, XOR }

  private static final String UNIT = "w28c";
  private static final String MODULE = "W28CCheck";

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> WORD8 = List.of(Rep.WORD8);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);
  private static final List<Rep> ADDR = List.of(Rep.ADDR);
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

  private static Ident voidIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MODULE);
    m.put("name", "st");
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, MODULE, "v", "st", null, -1);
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

  /** {@code case +#(a, b) of r -> rhs} etc. single-default prim case. */
  private static Expr arithCase(String op, Arg a, Arg b, String binder, Expr rhs) {
    return primCase(localBinder(binder, INT), Rep.INT,
        op(op, List.of(a, b), INT), rhs);
  }

  /**
   * Value tree for one fill lane: Haskell {@code mod} via
   * {@code remInt#} plus the negativity fixup, ending in {@code APP j(v)}.
   * Mirrors the real -O1 shape: {@code remInt#} has {@code default}/{@code lit 0}
   * arms, the negative branch adds 251.
   */
  private static Expr modValueTree(Ident idx, Ident seed, boolean mul, Ident join, String tag) {
    // x = mul ? i *# 31 +# seed : i +# seed; all binders tagged (doc-unique).
    Expr useFixed = new App(join, List.of(new VarArg(lid(tag + "V"))));
    Expr useZero = new App(join, List.of(new LitArg(intLit("0"))));
    // fixup: c = x <# 0; c1 = c `andI#` 1; c2 = 0 -# c1; c3 = c2 `andI#` 251;
    // v = r +# c3 where r = remInt#(x, 251).
    Expr v = arithCase(tag, "+#", new VarArg(lid(tag + "R")), new VarArg(lid(tag + "C3")), "V", useFixed);
    Expr c3 = arithCase(tag, "andI#", new VarArg(lid(tag + "C2")), new LitArg(intLit("251")), "C3", v);
    Expr c2 = arithCase(tag, "-#", new LitArg(intLit("0")), new VarArg(lid(tag + "C1")), "C2", c3);
    Expr c1 = arithCase(tag, "andI#", new VarArg(lid(tag + "C")), new LitArg(intLit("1")), "C1", c2);
    Expr c = new CaseE(op("<#", List.of(new VarArg(lid(tag + "X")), new LitArg(intLit("0"))), INT),
        localBinder(tag + "C", INT), primAlt(), List.of(defaultAlt(c1)));
    Expr rem = new CaseE(op("remInt#", List.of(new VarArg(lid(tag + "X")), new LitArg(intLit("251"))), INT),
        localBinder(tag + "R", INT), primAlt(),
        List.of(defaultAlt(c), litAlt("0", useZero)));
    Expr x;
    if (mul) {
      x = arithCase(tag, "*#", var(idx), new LitArg(intLit("31")), "T",
          arithCase(tag, "+#", new VarArg(lid(tag + "T")), var(seed), "X", rem));
    } else {
      x = arithCase(tag, "+#", var(idx), var(seed), "X", rem);
    }
    return x;
  }

  /** Tagged {@code case op(a, b) of tag+S -> rhs} single-default prim case. */
  private static Expr arithCase(String tag, String op, Arg a, Arg b, String suffix, Expr rhs) {
    return primCase(new Binder(lid(tag + suffix), INT, false), Rep.INT,
        op(op, List.of(a, b), INT), rhs);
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

  /**
   * Fill loop {@code let rec goF i = case >=# i len of { default -> LET fj
   * IN value; lit 1 -> exit } in goF 0}. The store uses the true byte-lane
   * {@code writeWord8Array#}/{@code writeWord8OffAddr#} (single byte per
   * element, mirroring real -O1); the int value narrows through
   * {@code int2Word#}/{@code wordToWord8#}, which the pass matches as its
   * narrowing provenance.
   */
  private static Expr fillLoop(Ident buf, boolean addr, Ident len, Ident seed,
      ValueMode mode, Ident st, Expr exitArm, List<Ident> extraFree, String tag,
      boolean join) {
    Ident i = uq(tag + "i");
    Ident goF = uq(tag + "goF");
    Ident fj = uq(tag + "fj");
    Ident v = uq(tag + "v");
    Ident w = uq(tag + "w");
    Ident w8 = uq(tag + "w8");
    Ident ni = uq(tag + "ni");
    Ident sW = uq(tag + "sW");
    String writeOp = addr ? "writeWord8OffAddr#" : "writeWord8Array#";
    Expr stepTail = new App(goF, List.of(var(ni)));
    Expr step = primCase(binderOf(ni, INT), Rep.INT,
        op("+#", List.of(var(i), new LitArg(intLit("1"))), INT), stepTail);
    Expr write = new CaseE(
        op(writeOp, List.of(var(buf), var(i), var(w8), var(st)), EMPTY_REPS),
        binderOf(sW, EMPTY_REPS), multiAlt(0), List.of(soloAlt(List.of(), step)));
    Expr narrowWord8 = primCase(binderOf(w8, WORD8), Rep.WORD8,
        op("wordToWord8#", List.of(var(w)), WORD8), write);
    Expr narrowWord = primCase(binderOf(w, WORD), Rep.WORD,
        op("int2Word#", List.of(var(v)), WORD), narrowWord8);
    String fjUpdate = join ? "jumped-to" : "reentrant";
    Closure fjCl = new Closure(fjUpdate, "none",
        List.of(buf, i, goF), List.of(binderOf(v, INT)), narrowWord, INT, false);
    Expr value = mode == ValueMode.CONST
        ? new App(fj, List.of(var(seed)))
        : modValueTree(i, seed, mode == ValueMode.MUL, fj, tag);
    Expr bodyArm = new LetE(join, false,
        List.of(new Bind(binderOf(fj, LIFTED), fjCl)), value);
    Expr head = new CaseE(op(">=#", List.of(var(i), var(len)), INT),
        binderOf(uq(tag + "lw"), INT), primAlt(),
        List.of(defaultAlt(bodyArm), litAlt("1", exitArm)));
    List<Ident> free = new ArrayList<>();
    free.add(goF);
    free.add(len);
    free.add(seed);
    free.add(buf);
    // st is external: excluded from free (Wave10 precedent).
    free.addAll(extraFree);
    String goUpdate = join ? "jumped-to" : "reentrant";
    Closure goFCl = new Closure(goUpdate, "none", List.copyOf(free),
        List.of(binderOf(i, INT)), head, INT, false);
    return new LetE(join, true, List.of(new Bind(binderOf(goF, LIFTED), goFCl)),
        new App(goF, List.of(new LitArg(intLit("0")))));
  }

  /**
   * Checksum loop {@code let rec goC j acc = case >=# j len of
   * { default -> load; step; fold; rec; lit 1 -> acc }}. Array checksums use
   * the pure {@code indexWord8Array#}; Addr checksums use the stateful
   * {@code readWord8OffAddr#}. Both are true byte lanes (mirroring real -O1)
   * zero-extended to the int fold operand.
   */
  private static final int AD_ROUNDS = 16;

  private static Expr checksumLoop(Ident buf, boolean addr, Ident len, Ident st,
      boolean xor, String tag, boolean join) {
    return checksumLoop(buf, addr, len, st, xor, tag, join,
        new LitArg(intLit("0")), null, null);
  }

  private static Expr checksumLoop(Ident buf, boolean addr, Ident len, Ident st,
      boolean xor, String tag, boolean join, Arg initAcc, Ident nextRoundJoin,
      Ident roundIdx) {
    Ident j = uq(tag + "j");
    Ident acc = uq(tag + "acc");
    Ident goC = uq(tag + "goC");
    Expr loadTail;
    Expr load;
    if (!addr) {
      Ident b = uq(tag + "b");
      Ident w8 = uq(tag + "w8");
      Ident wi = uq(tag + "wi");
      Ident nj = uq(tag + "nj");
      Ident na = uq(tag + "na");
      Expr tail = new App(goC, List.of(var(nj), var(na)));
      String foldOp = xor ? "xorI#" : "+#";
      Expr fold = primCase(binderOf(na, INT), Rep.INT,
          op(foldOp, List.of(var(acc), var(wi)), INT), tail);
      Expr step = primCase(binderOf(nj, INT), Rep.INT,
          op("+#", List.of(var(j), new LitArg(intLit("1"))), INT), fold);
      // True byte lane (mirroring real -O1): zero-extend to the fold operand.
      Expr zextInt = primCase(binderOf(wi, INT), Rep.INT,
          op("word2Int#", List.of(var(w8)), INT), step);
      Expr zextWord = primCase(binderOf(w8, WORD), Rep.WORD,
          op("word8ToWord#", List.of(var(b)), WORD), zextInt);
      load = primCase(binderOf(b, WORD8), Rep.WORD8,
          op("indexWord8Array#", List.of(var(buf), var(j)), WORD8), zextWord);
      loadTail = load;
    } else {
      Ident b = uq(tag + "b");
      Ident w8 = uq(tag + "w8");
      Ident wi = uq(tag + "wi");
      Ident nj = uq(tag + "nj");
      Ident na = uq(tag + "na");
      Ident sR = uq(tag + "sR");
      Expr tail = new App(goC, List.of(var(nj), var(na)));
      String foldOp = xor ? "xorI#" : "+#";
      Expr fold = primCase(binderOf(na, INT), Rep.INT,
          op(foldOp, List.of(var(acc), var(wi)), INT), tail);
      Expr step = primCase(binderOf(nj, INT), Rep.INT,
          op("+#", List.of(var(j), new LitArg(intLit("1"))), INT), fold);
      // True byte lane (mirroring real -O1): the stateful read carries the
      // value lane only, zero-extended to the fold operand.
      Expr zextInt = primCase(binderOf(wi, INT), Rep.INT,
          op("word2Int#", List.of(var(w8)), INT), step);
      Expr zextWord = primCase(binderOf(w8, WORD), Rep.WORD,
          op("word8ToWord#", List.of(var(b)), WORD), zextInt);
      load = new CaseE(
          op("readWord8OffAddr#", List.of(var(buf), var(j), var(st)), WORD8),
          binderOf(sR, EMPTY_REPS), multiAlt(1),
          List.of(soloAlt(List.of(binderOf(b, WORD8)), zextWord)));
      loadTail = load;
    }
    Expr exitExpr;
    if (nextRoundJoin != null && roundIdx != null) {
      Ident nr = uq(tag + "nr");
      exitExpr = primCase(binderOf(nr, INT), Rep.INT,
          op("+#", List.of(var(roundIdx), new LitArg(intLit("1"))), INT),
          new App(nextRoundJoin, List.of(var(nr), var(acc))));
    } else {
      exitExpr = new App(acc, List.of());
    }
    Expr head = new CaseE(op(">=#", List.of(var(j), var(len)), INT),
        binderOf(uq(tag + "lw"), INT), primAlt(),
        List.of(defaultAlt(loadTail), litAlt("1", exitExpr)));
    List<Ident> free = new ArrayList<>();
    free.add(goC);
    free.add(buf);
    free.add(len);
    if (nextRoundJoin != null && roundIdx != null) {
      free.add(nextRoundJoin);
      free.add(roundIdx);
    }
    // st is external (addr reads): excluded from free.
    String goUpdate = join ? "jumped-to" : "reentrant";
    Closure goCCl = new Closure(goUpdate, "none", List.copyOf(free),
        List.of(binderOf(j, INT), binderOf(acc, INT)), head, INT, false);
    return new LetE(join, true, List.of(new Bind(binderOf(goC, LIFTED), goCCl)),
        new App(goC, List.of(new LitArg(intLit("0")), initAcc)));
  }

  /**
   * One entry {@code name(len, seed)}: allocate, fill, freeze (array) or reuse
   * across {@link #AD_ROUNDS} rounds (addr, mirroring real {@code addr-scan-copy}
   * so {@code ByteBuffer.allocateDirect} setup does not mask loop throughput),
   * checksum, return the sum.
   */
  private static Bind fillChecksumEntry(String name, ValueMode mode, boolean addr) {
    Ident len = uq("len");
    Ident seed = uq("seed");
    Ident st = voidIdent();
    Ident mba = uq("mba");
    String tag = (addr ? "ad" : "ba") + mode.name().toLowerCase() + "_";
    boolean xor = mode == ValueMode.XOR;
    ValueMode fillMode = xor ? ValueMode.ADD : mode;
    // Addr entries use true let-no-escape recursive joins ("jumped-to"),
    // mirroring real -O1; array entries use escaping reentrant loops.
    boolean join = addr;
    if (!addr) {
      // Freeze, then checksum the frozen ByteArray# with a nested loop.
      Ident ba = uq("ba");
      Expr checksum = checksumLoop(ba, false, len, st, xor, tag + "c", join);
      Expr runC = ((LetE) checksum).body();
      Expr frozen = new CaseE(op("unsafeFreezeByteArray#", List.of(var(mba), var(st)), UNLIFTED),
          binderOf(uq("kwF"), UNLIFTED), multiAlt(1),
          List.of(soloAlt(List.of(binderOf(ba, UNLIFTED)),
              new LetE(((LetE) checksum).noEscape(), true, ((LetE) checksum).binds(), runC))));
      // goC is bound inside goF's own exit arm (frozen), so it must not
      // appear in goF's free list.
      Expr fill = fillLoop(mba, false, len, seed, fillMode, st, frozen,
          List.of(), tag + "f", join);
      Expr body = new CaseE(op("newByteArray#", List.of(var(len), var(st)), UNLIFTED),
          binderOf(uq("kwA"), UNLIFTED), multiAlt(1),
          List.of(soloAlt(List.of(binderOf(mba, UNLIFTED)), fill)));
      Closure entry = new Closure("reentrant", "none", List.of(),
          List.of(binderOf(len, INT), binderOf(seed, INT)), body, INT, false);
      return new Bind(topBinder(name, LIFTED), entry);
    }
    Ident abuf = uq("contents");
    Ident goR = uq(tag + "goR");
    Ident rIdx = uq(tag + "r");
    Ident rAcc = uq(tag + "rAcc");
    Ident rSeed = uq(tag + "rSeed");
    Expr goCk = checksumLoop(abuf, true, len, st, xor, tag + "c", join,
        var(rAcc), goR, rIdx);
    Expr nestedCk = new LetE(((LetE) goCk).noEscape(), true, ((LetE) goCk).binds(), ((LetE) goCk).body());
    Expr fill = fillLoop(abuf, true, len, rSeed, fillMode, st,
        nestedCk, List.of(goR, rIdx, rAcc), tag + "f", join);
    Expr afterRSeed = new LetE(((LetE) fill).noEscape(), true, ((LetE) fill).binds(), ((LetE) fill).body());
    Expr roundStep = primCase(binderOf(rSeed, INT), Rep.INT,
        op("+#", List.of(var(seed), var(rIdx)), INT), afterRSeed);
    Expr roundHead = new CaseE(
        op(">=#", List.of(var(rIdx), new LitArg(intLit(String.valueOf(AD_ROUNDS)))), INT),
        binderOf(uq(tag + "rlw"), INT), primAlt(),
        List.of(defaultAlt(roundStep), litAlt("1", new App(rAcc, List.of()))));
    Closure goRCl = new Closure("jumped-to", "none",
        List.of(goR, len, seed, abuf),
        List.of(binderOf(rIdx, INT), binderOf(rAcc, INT)), roundHead, INT, false);
    Expr runRounds = new LetE(true, true, List.of(new Bind(binderOf(goR, LIFTED), goRCl)),
        new App(goR, List.of(new LitArg(intLit("0")), new LitArg(intLit("0")))));
    Expr contentsCase = new CaseE(op("mutableByteArrayContents#", List.of(var(mba)), ADDR),
        binderOf(abuf, ADDR), primAltRep(Rep.ADDR), List.of(defaultAlt(runRounds)));
    // Pinned: mutableByteArrayContents# refuses unpinned arrays at runtime.
    Expr body = new CaseE(op("newPinnedByteArray#", List.of(var(len), var(st)), UNLIFTED),
        binderOf(uq("kwA"), UNLIFTED), multiAlt(1),
        List.of(soloAlt(List.of(binderOf(mba, UNLIFTED)), contentsCase)));
    Closure entry = new Closure("reentrant", "none", List.of(),
        List.of(binderOf(len, INT), binderOf(seed, INT)), body, INT, false);
    return new Bind(topBinder(name, LIFTED), entry);
  }

  /** Whole synthetic module with all eight entries. */
  private static Doc syntheticDoc() {
    uqSeq = 0;
    List<Bind> binds = new ArrayList<>();
    binds.add(fillChecksumEntry("baAdd", ValueMode.ADD, false));
    binds.add(fillChecksumEntry("baMul", ValueMode.MUL, false));
    binds.add(fillChecksumEntry("baConst", ValueMode.CONST, false));
    binds.add(fillChecksumEntry("baXor", ValueMode.XOR, false));
    binds.add(fillChecksumEntry("adAdd", ValueMode.ADD, true));
    binds.add(fillChecksumEntry("adMul", ValueMode.MUL, true));
    binds.add(fillChecksumEntry("adConst", ValueMode.CONST, true));
    binds.add(fillChecksumEntry("adXor", ValueMode.XOR, true));
    Ident st = voidIdent();
    Map<String, Constructor> cons = Map.of(SOLO_CON.key(),
        new Constructor(SOLO_CON, SOLO_TY, 1, 1, List.of(), "tuple"));
    return new Doc(UNIT, MODULE, List.of(), List.of(new BindGroup(false, binds)),
        cons, Map.of(), Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // ------------------------------------------------------- differential run

  private static final String[] ENTRIES =
      {"baAdd", "baMul", "baConst", "baXor", "adAdd", "adMul", "adConst", "adXor"};

  private static final long[] LENGTHS =
      {0, 1, 7, 8, 9, 15, 16, 63, 64, 65, 4099, 262144};

  private static final long[] SEEDS = {-42, 0, 7, 1000};

  /** Haskell {@code mod} against 251 (non-negative for a positive divisor). */
  private static long mod251(long x) {
    long r = x % 251;
    return r < 0 ? r + 251 : r;
  }

  /** Stored byte for lane {@code i}: low 8 bits of the fill value. */
  private static long fillByte(long i, long seed, ValueMode fillMode) {
    return switch (fillMode) {
      case ADD -> mod251(i + seed);
      case MUL -> mod251(i * 31 + seed);
      case CONST -> seed & 0xFF;
      case XOR -> mod251(i + seed);
    };
  }

  /** Reference checksum: byte sum, or XOR reduction for the xor entries. */
  private static long refChecksum(long len, long seed, ValueMode fillMode,
      boolean xor, boolean addr) {
    int rounds = addr ? AD_ROUNDS : 1;
    long acc = 0;
    for (int r = 0; r < rounds; r++) {
      long rs = seed + r;
      for (long i = 0; i < len; i++) {
        long b = fillByte(i, rs, fillMode);
        acc = xor ? (acc ^ b) : (acc + b);
      }
    }
    return acc;
  }

  private static ValueMode fillModeFor(String entry) {
    return switch (entry) {
      case "baMul", "adMul" -> ValueMode.MUL;
      case "baConst", "adConst" -> ValueMode.CONST;
      default -> ValueMode.ADD;
    };
  }

  private static boolean xorFor(String entry) {
    return entry.equals("baXor") || entry.equals("adXor");
  }

  private static void gate2Differential() throws Exception {
    Doc doc = syntheticDoc();
    try {
      JstgVerify.verify(doc);
      ok("w28c.synthetic-verify");
    } catch (Exception e) {
      check(false, "w28c.synthetic-verify", String.valueOf(e.getMessage()));
      return;
    }
    String text = Writer.write(doc);
    Doc back = Reader.read(text.getBytes(StandardCharsets.UTF_8));
    check(docsEqual(back, doc), "w28c.synthetic-roundtrip");
    OptCtx noneCtx = new OptCtx(true, 4);
    Doc noneDoc = JstgOpt.run(doc, "none", noneCtx);
    check(noneDoc == doc, "w28c.none-identity");
    OptCtx defCtx = new OptCtx(true, 4);
    Doc defDoc = JstgOpt.run(doc, "default", defCtx);
    long calRewrites = defCtx.statsFor("counted-array-loop").rewrittenSites();
    long calMatched = defCtx.statsFor("counted-array-loop").matchedSites();
    System.out.println(
        "info w28c.synthetic matched=" + calMatched + " rewritten=" + calRewrites);
    // 8 fills (add/mul/const value trees, xor entries use the add fill) plus
    // 6 sum-checksums (xor folds stay scalar by design) = 14 sites.
    check(calRewrites == 14, "w28c.synthetic-fires",
        "rewrittenSites=" + calRewrites + " matched=" + calMatched + " want 14");
    try {
      JstgVerify.verify(defDoc);
      ok("w28c.synthetic-def-verify");
    } catch (Exception e) {
      check(false, "w28c.synthetic-def-verify", String.valueOf(e.getMessage()));
      return;
    }
    Doc defBack = Reader.read(Writer.write(defDoc).getBytes(StandardCharsets.UTF_8));
    check(docsEqual(defBack, defDoc), "w28c.synthetic-def-roundtrip");

    Map<String, byte[]> noneEntries = compileDoc(noneDoc, "none", "--opt-jstg=none");
    Map<String, byte[]> defEntries = compileDoc(defDoc, "def", "--opt-jstg=none");
    if (noneEntries == null || defEntries == null) {
      return;
    }
    Map<String, Info> noneInfos = linkAll(noneEntries, "none");
    Map<String, Info> defInfos = linkAll(defEntries, "def");
    if (noneInfos == null || defInfos == null) {
      return;
    }
    // Parity across every length and seed, bit-for-bit.
    for (String e : ENTRIES) {
      ValueMode fm = fillModeFor(e);
      boolean xor = xorFor(e);
      boolean addr = e.startsWith("ad");
      for (long len : LENGTHS) {
        for (long seed : SEEDS) {
          long want = refChecksum(len, seed, fm, xor, addr);
          long pre;
          long post;
          try {
            pre = runEntry(noneInfos.get(e), len, seed);
            post = runEntry(defInfos.get(e), len, seed);
          } catch (Exception ex) {
            check(false, "w28c.parity-" + e + "-len" + len + "-seed" + seed,
                String.valueOf(ex));
            continue;
          }
          check(pre == want && post == want,
              "w28c.parity-" + e + "-len" + len + "-seed" + seed,
              "want=" + want + " none=" + pre + " def=" + post);
        }
      }
    }
    // Speedup: paired interleaved steady-state rounds per (entry, length).
    // Both docs compile with --opt-jstg=none forced through the property
    // seam, so "none" stays scalar and "def" (pre-optimized with "default")
    // is 8-byte SWAR. Each round times none then def back-to-back so host
    // load drift and JIT transients hit both arms alike; early rounds are
    // discarded as warmup and the reported speedup is the median of the
    // per-round ratios (robust to the outliers best-of-sequential amplifies).
    System.out.println("info w28c.speedup ns/op per full entry run (seed=7):");
    Map<String, Double> speedupAt262k = new LinkedHashMap<>();
    for (String e : ENTRIES) {
      for (long len : LENGTHS) {
        long seed = 7;
        Ratio timed;
        try {
          timed = ratioRuns(noneInfos.get(e), defInfos.get(e), len, seed);
        } catch (Exception ex) {
          check(false, "w28c.timing-" + e + "-len" + len, String.valueOf(ex));
          continue;
        }
        double perByte =
            len == 0 ? (double) timed.defNs() : (double) timed.defNs() / (double) len;
        System.out.printf("perf w28c.%s len=%d noneNs=%d defNs=%d defNsPerByte=%.1f speedup=%.2f%n",
            e, len, timed.noneNs(), timed.defNs(), perByte, timed.speedup());
        if (len == 262144) {
          speedupAt262k.put(e, timed.speedup());
        }
      }
    }
    for (String e : List.of("baAdd", "baConst", "adAdd", "adConst")) {
      Double s = speedupAt262k.get(e);
      check(s != null && !s.isNaN() && s >= 2.5, "w28c.speedup-" + e + "-len262144",
          "speedup=" + s + " need >= 2.5");
    }
    ok("w28c.speedup-printed");
  }

  /** Median arm times with the median per-round speedup ratio. */
  private record Ratio(long noneNs, long defNs, double speedup) {}

  /**
   * Paired steady-state timing: {@code rounds} back-to-back (none, def) pairs
   * after {@code discard} warmup pairs. Returns the median arm times with the
   * median per-round speedup ratio. Pairing rejects host load drift between
   * sequential blocks; medians reject JIT-transient outliers that best-of
   * amplifies into multi-x swings.
   */
  private static Ratio ratioRuns(Info noneInfo, Info defInfo, long len, long seed)
      throws Exception {
    int rounds;
    int discard;
    if (len >= 4099) {
      rounds = 9;
      discard = 5;
    } else {
      rounds = 15;
      discard = 5;
    }
    long[] noneS = new long[rounds];
    long[] defS = new long[rounds];
    double[] ratios = new double[rounds];
    for (int r = 0; r < rounds + discard; r++) {
      long t0 = System.nanoTime();
      runEntry(noneInfo, len, seed);
      long n = System.nanoTime() - t0;
      t0 = System.nanoTime();
      runEntry(defInfo, len, seed);
      long d = System.nanoTime() - t0;
      if (r >= discard) {
        noneS[r - discard] = n;
        defS[r - discard] = d;
        ratios[r - discard] = d == 0 ? Double.NaN : (double) n / (double) d;
      }
    }
    Arrays.sort(noneS);
    Arrays.sort(defS);
    Arrays.sort(ratios);
    return new Ratio(noneS[rounds / 2], defS[rounds / 2], ratios[rounds / 2]);
  }

  /**
   * Compile one synthetic doc via {@link Main#compile} with the given
   * {@code --opt-jstg=<spec>} flag forced through the
   * {@code ghcjvm.opt.jstg} property seam. Both docs compile with
   * {@code --opt-jstg=none}: the {@code "none"} baseline stays scalar and
   * the {@code "def"} doc is already optimized via
   * {@code JstgOpt.run(rawDoc, "default")}, so the speedup measures real
   * scalar vs 8-byte SWAR.
   */
  private static Map<String, byte[]> compileDoc(Doc doc, String tag, String optFlag) {
    String spec = "none";
    if (optFlag != null && optFlag.startsWith("--opt-jstg=")) {
      spec = optFlag.substring("--opt-jstg=".length());
    }
    String prev = System.getProperty("ghcjvm.opt.jstg");
    System.setProperty("ghcjvm.opt.jstg", spec);
    try {
      Path work = Files.createTempDirectory("w28c-diff-");
      Path json = work.resolve(MODULE + ".jstg.json");
      Files.writeString(json, Writer.write(doc), StandardCharsets.UTF_8);
      return Main.compile(List.of(json));
    } catch (Exception e) {
      check(false, "w28c.compile-" + tag, String.valueOf(e));
      return null;
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.opt.jstg");
      } else {
        System.setProperty("ghcjvm.opt.jstg", prev);
      }
    }
  }

  private static Map<String, Info> linkAll(Map<String, byte[]> entries, String tag) {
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
      ok("w28c.loader-" + tag);
      Map<String, Info> out = new LinkedHashMap<>();
      for (String e : ENTRIES) {
        out.put(e, new Linker(entries).link(MODULE, e, 2,
            List.of("int", "int"), List.of("int")));
      }
      ok("w28c.link-" + tag);
      return out;
    } catch (Throwable t) {
      check(false, "w28c.link-" + tag, String.valueOf(t));
      return null;
    }
  }

  private static long runEntry(Info info, long len, long seed) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = len;
    f.w[1] = seed;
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

  // ------------------------------------------------------- Gate 3: refusals
  //
  // B2 (AsInt lanes are 8-byte reads/writes, never single-byte loop shapes)
  // and B4 (every non-index/non-accumulator tail argument must be
  // loop-invariant) refusal proofs. Each doc holds exactly one loop; the
  // counted-array-loop pass runs alone with lint, and the assertion is on
  // its rewrite count. A loop-invariant extra-argument positive control
  // fires, proving the harness shape is otherwise valid.

  private enum ExtraKind { PASS, LIT, SWAP }

  private static Doc refusalDoc(List<Bind> entries) {
    Ident st = voidIdent();
    Map<String, Constructor> cons = Map.of(SOLO_CON.key(),
        new Constructor(SOLO_CON, SOLO_TY, 1, 1, List.of(), "tuple"));
    return new Doc(UNIT, MODULE, List.of(), List.of(new BindGroup(false, entries)),
        cons, Map.of(), Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Checksum reduce {@code go(j, acc[, x[, y]])} with an extra threaded
   * argument: {@code PASS} threads {@code x} through (must fire),
   * {@code LIT} passes literal {@code 1#} for {@code x} (B4 refuses), and
   * {@code SWAP} swaps the two extras (B4 refuses). {@code asIntLoad} swaps
   * the honest 1-byte {@code indexWord8Array#} lane for the 8-byte
   * {@code indexWord8ArrayAsInt#} lane (B2 refuses).
   */
  private static Bind extraArgReduceEntry(String name, ExtraKind kind, boolean asIntLoad) {
    Ident buf = uq("rbuf");
    Ident len = uq("rlen");
    Ident j = uq("rj");
    Ident acc = uq("racc");
    Ident x = uq("rx");
    Ident y = uq("ry");
    Ident go = uq("rgo");
    Ident b = uq("rb");
    Ident w8 = uq("rw8");
    Ident wi = uq("rwi");
    Ident nj = uq("rnj");
    Ident na = uq("rna");
    boolean fourArgs = kind == ExtraKind.SWAP;
    List<Arg> tailArgs = new ArrayList<>();
    tailArgs.add(var(nj));
    tailArgs.add(var(na));
    if (fourArgs) {
      tailArgs.add(var(y));
      tailArgs.add(var(x));
    } else if (kind == ExtraKind.LIT) {
      tailArgs.add(new LitArg(intLit("1")));
    } else {
      tailArgs.add(var(x));
    }
    Expr tail = new App(go, List.copyOf(tailArgs));
    // Honest AsInt frontend shape: the 8-byte lane value (Int) feeds the
    // fold directly, with no zero-extension step.
    VarArg operand = asIntLoad ? var(b) : var(wi);
    Expr fold = primCase(binderOf(na, INT), Rep.INT,
        op("+#", List.of(var(acc), operand), INT), tail);
    Expr step = primCase(binderOf(nj, INT), Rep.INT,
        op("+#", List.of(var(j), new LitArg(intLit("1"))), INT), fold);
    Expr load;
    if (asIntLoad) {
      load = primCase(binderOf(b, INT), Rep.INT,
          op("indexWord8ArrayAsInt#", List.of(var(buf), var(j)), INT), step);
    } else {
      Expr zextInt = primCase(binderOf(wi, INT), Rep.INT,
          op("word2Int#", List.of(var(w8)), INT), step);
      Expr zextWord = primCase(binderOf(w8, WORD), Rep.WORD,
          op("word8ToWord#", List.of(var(b)), WORD), zextInt);
      load = primCase(binderOf(b, WORD8), Rep.WORD8,
          op("indexWord8Array#", List.of(var(buf), var(j)), WORD8), zextWord);
    }
    Expr exitExpr = new App(acc, List.of());
    Expr head = new CaseE(op(">=#", List.of(var(j), var(len)), INT),
        binderOf(uq("rlw"), INT), primAlt(),
        List.of(defaultAlt(load), litAlt("1", exitExpr)));
    List<Binder> params = new ArrayList<>();
    params.add(binderOf(j, INT));
    params.add(binderOf(acc, INT));
    params.add(binderOf(x, INT));
    if (fourArgs) {
      params.add(binderOf(y, INT));
    }
    Closure goCl = new Closure("reentrant", "none", List.of(go, buf, len),
        List.copyOf(params), head, INT, false);
    List<Arg> initArgs = new ArrayList<>();
    initArgs.add(new LitArg(intLit("0")));
    initArgs.add(new LitArg(intLit("0")));
    initArgs.add(new LitArg(intLit("5")));
    if (fourArgs) {
      initArgs.add(new LitArg(intLit("7")));
    }
    Expr body = new LetE(false, true, List.of(new Bind(binderOf(go, LIFTED), goCl)),
        new App(go, List.copyOf(initArgs)));
    Closure entry = new Closure("reentrant", "none", List.of(),
        List.of(binderOf(buf, UNLIFTED), binderOf(len, INT)), body, INT, false);
    return new Bind(topBinder(name, LIFTED), entry);
  }

  /**
   * Join fill {@code goF(i)} with a parameterized store op: the honest
   * 1-byte {@code writeWord8Array#} control (must fire) versus the 8-byte
   * {@code writeWord8ArrayAsInt#} lane (B2 refuses; stored straight from
   * the int value, as a frontend would emit it).
   */
  private static Bind joinStoreEntry(String name, boolean asIntStore) {
    String storeOp = asIntStore ? "writeWord8ArrayAsInt#" : "writeWord8Array#";
    Ident buf = uq("sbuf");
    Ident len = uq("slen");
    Ident seed = uq("sseed");
    Ident st = voidIdent();
    Ident i = uq("si");
    Ident goF = uq("sgoF");
    Ident fj = uq("sfj");
    Ident v = uq("sv");
    Ident w = uq("sw");
    Ident w8 = uq("sw8");
    Ident ni = uq("sni");
    Ident sW = uq("ssW");
    Expr stepTail = new App(goF, List.of(var(ni)));
    Expr step = primCase(binderOf(ni, INT), Rep.INT,
        op("+#", List.of(var(i), new LitArg(intLit("1"))), INT), stepTail);
    Arg stored = asIntStore ? var(v) : var(w8);
    Expr write = new CaseE(
        op(storeOp, List.of(var(buf), var(i), stored, var(st)), EMPTY_REPS),
        binderOf(sW, EMPTY_REPS), multiAlt(0), List.of(soloAlt(List.of(), step)));
    Expr narrow = write;
    if (!asIntStore) {
      Expr narrowWord8 = primCase(binderOf(w8, WORD8), Rep.WORD8,
          op("wordToWord8#", List.of(var(w)), WORD8), write);
      narrow = primCase(binderOf(w, WORD), Rep.WORD,
          op("int2Word#", List.of(var(v)), WORD), narrowWord8);
    }
    Closure fjCl = new Closure("jumped-to", "none",
        List.of(buf, i, goF), List.of(binderOf(v, INT)), narrow, INT, false);
    Expr value = new App(fj, List.of(var(seed)));
    Expr bodyArm = new LetE(true, false,
        List.of(new Bind(binderOf(fj, LIFTED), fjCl)), value);
    Expr exitArm = new App(seed, List.of());
    Expr head = new CaseE(op(">=#", List.of(var(i), var(len)), INT),
        binderOf(uq("slw"), INT), primAlt(),
        List.of(defaultAlt(bodyArm), litAlt("1", exitArm)));
    Closure goFCl = new Closure("jumped-to", "none",
        List.of(goF, len, seed, buf), List.of(binderOf(i, INT)), head, INT, false);
    Expr body = new LetE(true, true, List.of(new Bind(binderOf(goF, LIFTED), goFCl)),
        new App(goF, List.of(new LitArg(intLit("0")))));
    Closure entry = new Closure("reentrant", "none", List.of(),
        List.of(binderOf(buf, UNLIFTED), binderOf(len, INT), binderOf(seed, INT)),
        body, INT, false);
    return new Bind(topBinder(name, LIFTED), entry);
  }

  private static long runCountedArrayLoopAlone(Doc doc, String tag) {
    try {
      JstgVerify.verify(doc);
      ok("w28c." + tag + "-verify");
    } catch (Exception e) {
      check(false, "w28c." + tag + "-verify", String.valueOf(e.getMessage()));
      return -1;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc out;
    try {
      out = JstgOpt.runPasses(doc, List.of(JstgOpt.forName("counted-array-loop")), ctx);
    } catch (Exception e) {
      check(false, "w28c." + tag + "-opt", String.valueOf(e));
      return -1;
    }
    try {
      JstgVerify.verify(out);
      ok("w28c." + tag + "-post-verify");
    } catch (Exception e) {
      check(false, "w28c." + tag + "-post-verify", String.valueOf(e.getMessage()));
    }
    long n = ctx.statsFor("counted-array-loop").rewrittenSites();
    System.out.println("info w28c." + tag + " rewrittenSites=" + n);
    return n;
  }

  private static void gate3Refusals() throws Exception {
    uqSeq = 0;
    check(runCountedArrayLoopAlone(
        refusalDoc(List.of(extraArgReduceEntry("rPass", ExtraKind.PASS, false))),
        "extra-pass") >= 1, "w28c.extra-pass-fires");
    uqSeq = 0;
    check(runCountedArrayLoopAlone(
        refusalDoc(List.of(extraArgReduceEntry("rLit", ExtraKind.LIT, false))),
        "extra-lit") == 0, "w28c.extra-lit-refused");
    uqSeq = 0;
    check(runCountedArrayLoopAlone(
        refusalDoc(List.of(extraArgReduceEntry("rSwap", ExtraKind.SWAP, false))),
        "extra-swap") == 0, "w28c.extra-swap-refused");
    uqSeq = 0;
    check(runCountedArrayLoopAlone(
        refusalDoc(List.of(extraArgReduceEntry("rAsInt", ExtraKind.PASS, true))),
        "asint-load") == 0, "w28c.asint-load-refused");
    uqSeq = 0;
    check(runCountedArrayLoopAlone(
        refusalDoc(List.of(joinStoreEntry("sPass", false))), "store-pass") >= 1,
        "w28c.store-pass-fires");
    uqSeq = 0;
    check(runCountedArrayLoopAlone(
        refusalDoc(List.of(joinStoreEntry("sAsInt", true))), "asint-store") == 0,
        "w28c.asint-store-refused");
  }

  // ------------------------------------------------- Gate 4: W34Q fold
  //
  // WO-W34Q regression: PeepholeLicmPass.tryFoldNegSignShift folds the
  // positive-divisor `mod` sign-negation triple
  // (c0 = x <# 0; c1 = c0 & 1; c2 = 0 -# c1) into a single
  // uncheckedIShiftRA#(x, 63), which matchAffineMod must still recognize.
  // Runs the two passes in pipeline order over (i * 31 + seed) `mod` 251
  // fills into both MutableByteArray# and Addr# and asserts the fold fires,
  // the strength-reduced AffineMod fill still fires (one preheader remInt#
  // per site, none replicated into the 8-byte word loop body), and scalar
  // vs optimized execution agrees across zero/positive/negative seeds.

  private static final long[] W34Q_SEEDS = {-1000, -251, -1, 0, 1, 42, 251, 999};

  private static final long[] W34Q_LENGTHS = {0, 1, 7, 8, 9, 16, 65, 4099};

  /** True when the expression subtree applies the named primop. */
  private static boolean subtreeHasOp(Expr e, String op) {
    if (e instanceof OpE o) {
      return o.op().name().equals(op);
    }
    if (e instanceof CaseE ce) {
      if (subtreeHasOp(ce.scrut(), op)) {
        return true;
      }
      for (Alt a : ce.alts()) {
        if (subtreeHasOp(a.rhs(), op)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && subtreeHasOp(cl.body(), op)) {
          return true;
        }
      }
      return subtreeHasOp(l.body(), op);
    }
    return false;
  }

  /**
   * Bodies of the 8-byte word-loop joins: closures whose body performs a
   * whole-word store ({@code writeWordArray#}/{@code writeWordOffAddr#}).
   * Scalar byte loops store through {@code writeWord8Array#} instead.
   */
  private static List<Expr> wordLoopBodies(Doc doc) {
    List<Expr> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          collectWordLoops(b.rhs(), out);
        }
      }
    }
    return out;
  }

  private static void collectWordLoops(Rhs rhs, List<Expr> out) {
    if (!(rhs instanceof Closure cl)) {
      return;
    }
    collectWordLoopsIn(cl.body(), out);
  }

  private static void collectWordLoopsIn(Expr e, List<Expr> out) {
    collectWordLoopsFound(e, out);
  }

  /**
   * Collect innermost closures performing a whole-word store. Returns true
   * when a word loop was collected in this subtree, so an outer closure that
   * merely contains the word-loop join (e.g. the rebuilt scalar loop holding
   * the dispatch nest) is never mistaken for the word loop itself.
   */
  private static boolean collectWordLoopsFound(Expr e, List<Expr> out) {
    if (e instanceof CaseE ce) {
      boolean found = false;
      for (Alt a : ce.alts()) {
        found |= collectWordLoopsFound(a.rhs(), out);
      }
      return found;
    } else if (e instanceof LetE l) {
      boolean found = false;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          int before = out.size();
          collectWordLoopsFound(cl.body(), out);
          if (out.size() == before
              && (subtreeHasOp(cl.body(), "writeWordArray#")
                  || subtreeHasOp(cl.body(), "writeWordOffAddr#"))) {
            out.add(cl.body());
            found = true;
          } else {
            found |= out.size() > before;
          }
        }
      }
      return collectWordLoopsFound(l.body(), out) || found;
    }
    return false;
  }

  private static Map<String, Info> linkGate4(Map<String, byte[]> entries, String tag) {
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
      ok("w34q.loader-" + tag);
      Map<String, Info> out = new LinkedHashMap<>();
      for (String e : List.of("w34qBa", "w34qAd")) {
        out.put(e, new Linker(entries).link(MODULE, e, 2,
            List.of("int", "int"), List.of("int")));
      }
      ok("w34q.link-" + tag);
      return out;
    } catch (Throwable t) {
      check(false, "w34q.link-" + tag, String.valueOf(t));
      return null;
    }
  }

  private static void gate4NegShiftFold() throws Exception {
    uqSeq = 0;
    Doc raw = refusalDoc(List.of(
        fillChecksumEntry("w34qBa", ValueMode.MUL, false),
        fillChecksumEntry("w34qAd", ValueMode.MUL, true)));
    try {
      JstgVerify.verify(raw);
      ok("w34q.raw-verify");
    } catch (Exception e) {
      check(false, "w34q.raw-verify", String.valueOf(e.getMessage()));
      return;
    }
    // Stage 1: peephole-licm alone folds both sign-mask triples.
    OptCtx licmCtx = new OptCtx(true, 4);
    Doc folded;
    try {
      folded = JstgOpt.runPasses(raw, List.of(JstgOpt.forName("peephole-licm")), licmCtx);
    } catch (Exception e) {
      check(false, "w34q.fold-opt", String.valueOf(e));
      return;
    }
    try {
      JstgVerify.verify(folded);
      ok("w34q.folded-verify");
    } catch (Exception e) {
      check(false, "w34q.folded-verify", String.valueOf(e.getMessage()));
      return;
    }
    long folds = licmCtx.statsFor("peephole-licm").counters()
        .getOrDefault("rewrote/neg-sign-shift-fold", 0L);
    check(folds == 2, "w34q.neg-fold-fires",
        "rewrote/neg-sign-shift-fold=" + folds + " want 2");
    check(Writer.write(folded).contains("uncheckedIShiftRA#"),
        "w34q.folded-shift-present");
    // Stage 2: counted-array-loop on the folded doc still strength-reduces
    // both fills: exactly one remInt# per site (the preheader division),
    // none replicated into the inner 8-byte word loop body.
    OptCtx calCtx = new OptCtx(true, 4);
    Doc opt;
    try {
      opt = JstgOpt.runPasses(
          folded, List.of(JstgOpt.forName("counted-array-loop")), calCtx);
    } catch (Exception e) {
      check(false, "w34q.cal-opt", String.valueOf(e));
      return;
    }
    try {
      JstgVerify.verify(opt);
      ok("w34q.opt-verify");
    } catch (Exception e) {
      check(false, "w34q.opt-verify", String.valueOf(e.getMessage()));
      return;
    }
    long fills = calCtx.statsFor("counted-array-loop").counters()
        .getOrDefault("rewrote/fill", 0L);
    check(fills == 2, "w34q.fill-fires-folded", "rewrote/fill=" + fills + " want 2");
    List<Expr> wordLoops = wordLoopBodies(opt);
    check(wordLoops.size() == 2, "w34q.word-loops-present",
        "word-loop joins=" + wordLoops.size() + " want 2");
    boolean wordClean = true;
    for (Expr w : wordLoops) {
      wordClean &= !subtreeHasOp(w, "remInt#");
    }
    check(wordClean, "w34q.no-rem-in-word-loop",
        "each 8-byte word-loop body must use modular addition, not remInt#");
    // Stage 3: scalar vs optimized execution parity across seeds.
    Map<String, byte[]> noneEntries = compileDoc(raw, "w34q-none", "--opt-jstg=none");
    Map<String, byte[]> optEntries = compileDoc(opt, "w34q-opt", "--opt-jstg=none");
    if (noneEntries == null || optEntries == null) {
      return;
    }
    Map<String, Info> noneInfos = linkGate4(noneEntries, "none");
    Map<String, Info> optInfos = linkGate4(optEntries, "opt");
    if (noneInfos == null || optInfos == null) {
      return;
    }
    for (String e : List.of("w34qBa", "w34qAd")) {
      boolean addr = e.equals("w34qAd");
      for (long len : W34Q_LENGTHS) {
        for (long seed : W34Q_SEEDS) {
          long want = refChecksum(len, seed, ValueMode.MUL, false, addr);
          long pre;
          long post;
          try {
            pre = runEntry(noneInfos.get(e), len, seed);
            post = runEntry(optInfos.get(e), len, seed);
          } catch (Exception ex) {
            check(false, "w34q.parity-" + e + "-len" + len + "-seed" + seed,
                String.valueOf(ex));
            continue;
          }
          check(pre == want && post == want,
              "w34q.parity-" + e + "-len" + len + "-seed" + seed,
              "want=" + want + " none=" + pre + " opt=" + post);
        }
      }
    }
  }
}
