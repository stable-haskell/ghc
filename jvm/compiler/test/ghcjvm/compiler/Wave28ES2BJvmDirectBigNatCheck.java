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
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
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
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;

/**
 * Wave 28E S2B check: {@code reallyUnsafePtrEquality#} in {@code $jvmDirect}
 * workers plus the {@code BigNatOps} {@code DEC_PAIRS} show path and the
 * zero-copy {@code IP - IS} subtraction fast path.
 *
 * <ul>
 *   <li>{@code reallyUnsafePtrEquality#} inside a {@code $jvmDirect} loop:
 *   a recursive counter over a lifted spine compares each element with
 *   the needle by raw reference identity (never entering thunks):
 *   an identical {@code Con} counts {@code 1}, a distinct equal-value
 *   {@code Con} counts {@code 0}, an identical unevaluated bottom thunk
 *   ({@code 1 / 0}) counts {@code 1} without raising, and a comparison
 *   against a different bottom thunk counts {@code 0} without raising.</li>
 *   <li>The real {@code json-parse-render} frontend output compiles through
 *   {@code Main} against the boot docs, and
 *   {@code Jstg.Json.$fEqJVal_$c==} is {@code $jvmDirect}-admitted with a
 *   {@code $jvmDirect} worker present in {@code hs/main/Jstg/Json.class}.</li>
 *   <li>{@link BigNatOps#integerToStringBytes} differential against
 *   {@link BigInteger#toString} across {@code 0}, {@code 1..999},
 *   {@code 10^18 +- 1}, {@code 10^19 +- 1}, {@code 2^64 +- 1},
 *   {@code 2^4096 + seed}, negatives, random {@code 1..128}-limb values,
 *   and {@code > 256}-limb crossover shapes (proving the {@code DEC_PAIRS}
 *   two-digits-per-division writers byte-identical on fixed-width
 *   19-digit chunks and variable-width leading chunks alike).</li>
 *   <li>{@code integerSub}/{@code integerSubDirect} differential against
 *   {@link BigInteger#subtract} on {@code 2^64 - 1}, {@code 2^128 - 1},
 *   {@code 2^4096 - 1}, {@code 2^4096 - 159} (verifying the 65-limb
 *   {@code 2^4096} trims cleanly to 64 limbs), mixed signs, and wide
 *   {@code IP - IS} shapes with long borrow chains.</li>
 * </ul>
 */
public final class Wave28ES2BJvmDirectBigNatCheck {
  private Wave28ES2BJvmDirectBigNatCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      long t0 = System.nanoTime();
      resolveInputs();
      ptrEqSynthLoop();
      stamp(t0, "ptreq");
      ptrEqRealFixture();
      stamp(t0, "fixture");
      bigNatDecimalDifferential();
      stamp(t0, "decimal");
      bigNatSubDifferential();
      stamp(t0, "sub");
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("Wave28ES2BJvmDirectBigNatCheck: "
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
        "info w28e2b.time-" + section + "=" + ((System.nanoTime() - t0) / 1_000_000) + "ms");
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

  private static final List<String> BOOT_DOCS_CANDIDATES = List.of(
      ".build/boot-archive/docs",
      "../../.build/boot-archive/docs");

  private static final List<String> BOOT_JAR_CANDIDATES = List.of(
      ".build/boot-archive/boot-archive.jar",
      "../../.build/boot-archive/boot-archive.jar");

  private static final List<String> JSON_DIR_CANDIDATES = List.of(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render",
      "../../jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render");

  private static Path bootDocsDir;
  private static Path bootJarPath;
  private static Path jsonDir;

  private static void resolveInputs() {
    bootDocsDir = firstExisting(BOOT_DOCS_CANDIDATES);
    check(bootDocsDir != null && Files.isDirectory(bootDocsDir), "w28e2b.boot-docs-present");
    bootJarPath = firstExisting(BOOT_JAR_CANDIDATES);
    check(bootJarPath != null && Files.isRegularFile(bootJarPath), "w28e2b.boot-archive-present");
    jsonDir = firstExisting(JSON_DIR_CANDIDATES);
    check(jsonDir != null && Files.isDirectory(jsonDir), "w28e2b.json-fixture-present");
    check(jsonDir == null || Files.isRegularFile(jsonDir.resolve("Jstg.Json.jstg.json")),
        "w28e2b.json-doc-present");
    if (bootDocsDir == null || bootJarPath == null || jsonDir == null) {
      throw new IllegalStateException("missing check inputs beside the worktree");
    }
  }

  // ------------------------------------------- reallyUnsafePtrEquality# loop

  private static final String M = "W28E2B";
  private static final String U = "w28e2b";
  private static final List<Rep> INT1 = List.of(Rep.INT);
  private static final List<Rep> LIFTED1 = List.of(Rep.LIFTED);

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", U);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", U, M, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Ident conId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", U);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", U, M, "d", name, null, -1);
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

  private static Ident listTyId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", M);
    m.put("name", "List");
    m.put("ns", "t");
    m.put("unit", U);
    return new Ident(ghcjvm.rts.Json.render(m), "tycon", U, M, "t", "List", null, -1);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, listTyId(), null);
  }

  private record Ctors(Ident nil, Ident cons, Map<String, Constructor> table) {
  }

  private static Ctors ctors() {
    Ident nil = conId("Nil");
    Ident cons = conId("Cons");
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(nil.key(), new Constructor(nil, listTyId(), 0, 0, List.of(), null));
    table.put(cons.key(),
        new Constructor(cons, listTyId(), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    return new Ctors(nil, cons, table);
  }

  /**
   * {@code go acc needle xs}: reference-identity count of spine elements
   * identical to the needle. The inner primop case scrutinizes
   * {@code reallyUnsafePtrEquality# needle y} (raw {@code if_acmpeq}, no
   * peek, no entry) and adds the {@code 0/1} result into the accumulator.
   */
  private static Bind countSame(Ctors ct, Ident goId) {
    Binder accB = lb("acc", 1, Rep.INT);
    Binder needleB = lb("needle", 2, Rep.LIFTED);
    Binder xsB = lb("xs", 3, Rep.LIFTED);
    Binder wB = lb("w", 4, Rep.LIFTED);
    Binder yB = lb("y", 5, Rep.LIFTED);
    Binder ysB = lb("ys", 6, Rep.LIFTED);
    Binder rB = lb("r", 7, Rep.INT);
    Binder a1B = lb("a1", 8, Rep.INT);
    Expr rec = new App(goId, List.of(new VarArg(a1B.id()), new VarArg(needleB.id()),
        new VarArg(ysB.id())));
    Expr add = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(accB.id()), new VarArg(rB.id())), INT1, null),
        a1B, primAlt(),
        List.of(new Alt("default", null, null, List.of(), rec)));
    Expr cmp = new CaseE(
        new OpE(primop("reallyUnsafePtrEquality#"),
            List.of(new VarArg(needleB.id()), new VarArg(yB.id())), INT1, null),
        rB, primAlt(),
        List.of(new Alt("default", null, null, List.of(), add)));
    Expr body = new CaseE(new App(xsB.id(), List.of()), wB, algAlt(),
        List.of(
            new Alt("data", ct.nil(), null, List.of(), new App(accB.id(), List.of())),
            new Alt("data", ct.cons(), null, List.of(yB, ysB), cmp)));
    return new Bind(new Binder(goId, INT1, true),
        new Closure("reentrant", "none", List.of(),
            List.of(accB, needleB, xsB), body, INT1, false));
  }

  private static Bind runCount(Ident goId) {
    Binder nB = lb("needle", 11, Rep.LIFTED);
    Binder xB = lb("xs", 12, Rep.LIFTED);
    return new Bind(new Binder(gid("runCount"), INT1, true),
        new Closure("reentrant", "none", List.of(), List.of(nB, xB),
            new App(goId, List.of(new LitArg(intL("0")),
                new VarArg(nB.id()), new VarArg(xB.id()))),
            INT1, false));
  }

  private static Doc synthDoc(Ctors ct, Ident goId) {
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(listTyId().key(),
        new TyConEntry(listTyId(), List.of(ct.nil(), ct.cons()), List.of(0, 1)));
    return new Doc(U, M, List.of(),
        List.of(new BindGroup(true, List.of(countSame(ct, goId), runCount(goId)))),
        ct.table(), tycons, Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  /** A bottom thunk: entering it throws, so any force fails the check. */
  private static final class BottomCode extends ghcjvm.rts.Code {
    final Info self;

    BottomCode(String name) {
      self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("w28e2b: bottom thunk forced");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info boxInfo() {
    return Info.constructor(M + ":MkBox", 0, new byte[0]);
  }

  private static Info nilInfo() {
    return Info.constructor(M + ":Nil", 0, new byte[0]);
  }

  private static Info consInfo() {
    return Info.constructor(M + ":Cons", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Con mkBox() {
    return Con.make(boxInfo(), new long[0], new Object[0]);
  }

  private static Object nil() {
    return Con.make(nilInfo(), new long[0], new Object[0]);
  }

  private static Object cons(Object head, Object tail) {
    return Con.make(consInfo(), new long[0], new Object[] {head, tail});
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

  private static long runRef2(Info info, Object a0, Object a1) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = a0;
    f.r[1] = a1;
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

  private static void ptrEqSynthLoop() throws Exception {
    Ctors ct = ctors();
    Ident goId = gid("go");
    Doc doc = synthDoc(ct, goId);
    try {
      JstgVerify.verify(doc);
      ok("w28e2b.ptreq-verify");
    } catch (Exception e) {
      fail("w28e2b.ptreq-verify", String.valueOf(e.getMessage()));
      return;
    }
    Path work = Files.createTempDirectory("w28e2b-ptreq-");
    Path json = work.resolve("W28E2B.jstg.json");
    Files.writeString(json, Writer.write(doc));
    Path jar = work.resolve("ptreq.jar");
    int status = Main.run(new String[] {"--opt-jstg=none", "--jar", jar.toString(),
        "--boot-docs", bootDocsDir.toString(), json.toString()});
    check(status == 0, "w28e2b.ptreq-compile");
    if (status != 0) {
      return;
    }
    Map<String, byte[]> files;
    try {
      files = withBoot(jarEntries(jar), bootJarPath);
    } catch (Exception e) {
      fail("w28e2b.ptreq-jar", String.valueOf(e));
      return;
    }
    int verified = 0;
    boolean jvmDirectSeen = false;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (!e.getKey().endsWith(".class") || !e.getKey().contains(M)) {
        continue;
      }
      String name = e.getKey().substring(0, e.getKey().length() - ".class".length());
      try {
        new Loader(Map.of(name, e.getValue())).verify(name, name);
        verified++;
      } catch (Exception ex) {
        fail("w28e2b.ptreq-loader-verify", String.valueOf(ex));
        return;
      }
      jvmDirectSeen |= bytesContain(e.getValue(), "$jvmDirect");
    }
    check(verified >= 1, "w28e2b.ptreq-loader-verify");
    check(jvmDirectSeen, "w28e2b.ptreq-jvmDirect-emitted");
    Info entry;
    try {
      entry = new Linker(files).link(M, "runCount", 2,
          List.of("lifted", "lifted"), List.of("int"));
      ok("w28e2b.ptreq-link");
    } catch (Throwable t) {
      fail("w28e2b.ptreq-link", String.valueOf(t));
      return;
    }
    Con boxA = mkBox();
    Con boxB = mkBox();
    check(boxA != boxB, "w28e2b.ptreq-distinct-boxes");
    try {
      long gotIdent = runRef2(entry, boxA, cons(boxA, nil()));
      System.out.println("info w28e2b.ptreq-got-ident-con=" + gotIdent);
      check(gotIdent == 1L, "w28e2b.ptreq-ident-con");
      long gotDistinct = runRef2(entry, boxA, cons(boxB, nil()));
      System.out.println("info w28e2b.ptreq-got-distinct-con=" + gotDistinct);
      check(gotDistinct == 0L, "w28e2b.ptreq-distinct-con");
      long gotMixed = runRef2(entry, boxA, cons(boxA, cons(boxB, cons(boxA, nil()))));
      System.out.println("info w28e2b.ptreq-got-mixed=" + gotMixed);
      check(gotMixed == 2L, "w28e2b.ptreq-mixed-count");
      check(runRef2(entry, boxA, nil()) == 0L, "w28e2b.ptreq-empty");
    } catch (Exception e) {
      fail("w28e2b.ptreq-run-con", String.valueOf(e));
    }
    Thunk bottom1 = new Thunk(new BottomCode("w28e2bBottom1").self);
    Thunk bottom2 = new Thunk(new BottomCode("w28e2bBottom2").self);
    try {
      check(runRef2(entry, bottom1, cons(bottom1, nil())) == 1L,
          "w28e2b.ptreq-ident-thunk-noforce");
      check(runRef2(entry, bottom1, cons(bottom2, nil())) == 0L,
          "w28e2b.ptreq-distinct-thunk-noforce");
      check(runRef2(entry, bottom1, cons(bottom1, cons(bottom2, nil()))) == 1L,
          "w28e2b.ptreq-thunk-mixed-noforce");
    } catch (Throwable t) {
      fail("w28e2b.ptreq-run-thunk", String.valueOf(t));
    }
  }

  // -------------------------------------------- real json-parse-render proof

  private static void ptrEqRealFixture() throws Exception {
    Path mainJson = jsonDir.resolve("Main.jstg.json");
    Path jsonJson = jsonDir.resolve("Jstg.Json.jstg.json");
    Path harnessJson = jsonDir.resolve("BenchmarkHarness.jstg.json");
    check(Files.isRegularFile(mainJson), "w28e2b.fixture-main-present");
    check(Files.isRegularFile(harnessJson), "w28e2b.fixture-harness-present");
    Doc raw;
    try {
      raw = Reader.read(Files.readAllBytes(jsonJson));
      check(raw != null && !raw.bindings().isEmpty(), "w28e2b.fixture-json-parse");
    } catch (Exception e) {
      fail("w28e2b.fixture-json-parse", String.valueOf(e));
      return;
    }
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(raw, "default", ctx);
    try {
      JstgVerify.verify(opt);
      ok("w28e2b.fixture-json-verify-post-opt");
    } catch (Exception e) {
      fail("w28e2b.fixture-json-verify-post-opt", String.valueOf(e.getMessage()));
      return;
    }
    Bind target = null;
    for (var item : opt.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if ("$fEqJVal_$c==".equals(b.binder().id().name())) {
            target = b;
          }
        }
      }
    }
    check(target != null, "w28e2b.fixture-cEq-found");
    if (target != null) {
      Map<String, Doc> program = programForAdmission(opt);
      if (program != null) {
        Admission admission = new Admission(program);
        Admission.Verdict v = admission.admitBind(opt, target);
        if (v.refusal() != null) {
          fail("w28e2b.fixture-cEq-jvmDirect-admitted", v.refusal());
        } else {
          ok("w28e2b.fixture-cEq-jvmDirect-admitted");
        }
      }
    }
    Path work = Files.createTempDirectory("w28e2b-json-");
    Path jar = work.resolve("json.jar");
    List<String> argv = new ArrayList<>(List.of("--opt-jstg=default", "--jar",
        jar.toString(), "--boot-docs", bootDocsDir.toString(),
        mainJson.toString(), jsonJson.toString()));
    if (Files.isRegularFile(harnessJson)) {
      argv.add(harnessJson.toString());
    }
    int status = Main.run(argv.toArray(new String[0]));
    check(status == 0, "w28e2b.fixture-compile");
    if (status != 0) {
      return;
    }
    Map<String, byte[]> app;
    try {
      app = jarEntries(jar);
    } catch (Exception e) {
      fail("w28e2b.fixture-jar", String.valueOf(e));
      return;
    }
    byte[] jsonClass = app.get("hs/main/Jstg/Json.class");
    check(jsonClass != null, "w28e2b.fixture-json-class-present");
    if (jsonClass == null) {
      return;
    }
    try {
      new Loader(Map.of("hs/main/Jstg/Json", jsonClass))
          .verify("hs/main/Jstg/Json", "hs/main/Jstg/Json");
      ok("w28e2b.fixture-json-loader-verify");
    } catch (Exception ex) {
      fail("w28e2b.fixture-json-loader-verify", String.valueOf(ex));
      return;
    }
    check(bytesContain(jsonClass, "$fEqJVal_$c=="), "w28e2b.fixture-cEq-present");
    int direct = countOccurrences(jsonClass, "$jvmDirect");
    System.out.println("info w28e2b.fixture-json-jvmDirect=" + direct);
    check(direct >= 1, "w28e2b.fixture-json-jvmDirect-present");
  }

  /**
   * Admission program in the same scope {@code Main} compiles (the fixture
   * doc plus every boot doc), so cross-module callees such as
   * {@code GHC.Internal.Base.eqString} resolve exactly like production.
   * Returns null (after failing) when the scope cannot be built.
   */
  private static Map<String, Doc> programForAdmission(Doc opt) {
    Map<String, Doc> program = new LinkedHashMap<>();
    program.put(opt.module(), opt);
    try (var stream = Files.list(bootDocsDir)) {
      List<Path> bootFiles = stream
          .filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
          .sorted()
          .toList();
      check(!bootFiles.isEmpty(), "w28e2b.fixture-boot-docs-listed");
      for (Path p : bootFiles) {
        Doc b = Reader.read(Files.readAllBytes(p));
        program.putIfAbsent(b.module(), b);
      }
      return program;
    } catch (Exception e) {
      fail("w28e2b.fixture-boot-docs-read", String.valueOf(e));
      return null;
    }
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

  /**
   * {@code DEC_PAIRS} show differential: every value renders through
   * {@link BigNatOps#integerToStringBytes} (fixed-width 19-digit middle/low
   * chunks plus the variable-width leading chunk, on both the limb-direct
   * leg and the {@code > 256}-limb {@code BigInteger} crossover leg) and
   * must match {@link BigInteger#toString} byte for byte.
   */
  private static void bigNatDecimalDifferential() {
    List<BigInteger> vec = new ArrayList<>();
    vec.add(BigInteger.ZERO);
    for (int i = 1; i <= 999; i++) {
      vec.add(BigInteger.valueOf(i));
    }
    BigInteger p18 = BigInteger.TEN.pow(18);
    BigInteger p19 = BigInteger.TEN.pow(19);
    BigInteger two64 = BigInteger.ONE.shiftLeft(64);
    BigInteger two4096 = BigInteger.ONE.shiftLeft(4096);
    for (BigInteger b : List.of(p18, p19, two64)) {
      vec.add(b.subtract(BigInteger.ONE));
      vec.add(b);
      vec.add(b.add(BigInteger.ONE));
    }
    for (long seed : new long[] {0L, 1L, 159L, 12345L}) {
      vec.add(two4096.add(BigInteger.valueOf(seed)));
    }
    int base = vec.size();
    for (int i = 0; i < base; i++) {
      BigInteger v = vec.get(i);
      if (v.signum() != 0) {
        vec.add(v.negate());
      }
    }
    Random rnd = new Random(0x28E2BL);
    for (int k = 1; k <= 128; k++) {
      BigInteger v = new BigInteger(64 * k, rnd).setBit(64 * k - 1);
      vec.add(rnd.nextBoolean() ? v : v.negate());
      vec.add(new BigInteger(rnd.nextInt(8192) + 1, rnd));
    }
    vec.add(BigInteger.ONE.shiftLeft(64 * 257 - 1).add(BigInteger.valueOf(7)));
    vec.add(BigInteger.ONE.shiftLeft(64 * 300).subtract(BigInteger.valueOf(159)));
    boolean allOk = true;
    for (BigInteger v : vec) {
      String want = v.toString();
      byte[] got;
      try {
        // Values past the default show cap ride the explicit-cap overload
        // (its documented purpose: knowingly wide magnitudes).
        got = want.length() > 2000
            ? BigNatOps.integerToStringBytes(conInteger(v), Integer.MAX_VALUE)
            : BigNatOps.integerToStringBytes(conInteger(v));
      } catch (Exception e) {
        fail("w28e2b.decimal-threw", v.bitLength() + "bits:" + e);
        allOk = false;
        continue;
      }
      if (got == null) {
        fail("w28e2b.decimal-null", v.toString());
        allOk = false;
        continue;
      }
      String gotS = new String(got, StandardCharsets.ISO_8859_1);
      if (!gotS.equals(want)) {
        int at = 0;
        int n = Math.min(gotS.length(), want.length());
        while (at < n && gotS.charAt(at) == want.charAt(at)) {
          at++;
        }
        fail("w28e2b.decimal-value",
            "bits=" + v.bitLength() + " len want=" + want.length()
                + " got=" + gotS.length() + " firstDiff=" + at);
        allOk = false;
      }
    }
    if (allOk) {
      ok("w28e2b.decimal-differential-" + vec.size());
    }
    System.out.println("info w28e2b.decimal-vectors=" + vec.size());
  }

  /**
   * {@code IP - IS} subtraction differential: the eager
   * {@link BigNatOps#integerSub} and the register
   * {@link BigNatOps#integerSubDirect} (which carries the zero-copy
   * single-pass {@code IP - IS} fast path) must both match
   * {@link BigInteger#subtract} everywhere, including the 65-limb
   * {@code 2^4096} trimming cleanly to 64 limbs.
   */
  private static void bigNatSubDifferential() {
    BigNatOps.noteConstructorInfo(INFO_IS);
    BigNatOps.noteConstructorInfo(INFO_IP);
    BigNatOps.noteConstructorInfo(INFO_IN);
    BigInteger two64m1 = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    BigInteger two128m1 = BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE);
    BigInteger two4096 = BigInteger.ONE.shiftLeft(4096);
    BigInteger two4096m1 = two4096.subtract(BigInteger.ONE);
    BigInteger mod = two4096.subtract(BigInteger.valueOf(159));
    BigInteger two512p = BigInteger.ONE.shiftLeft(512).add(BigInteger.valueOf(12345));
    List<BigInteger> vals = List.of(
        BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(159),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        two64m1, two128m1, two4096, two4096m1, mod, two512p,
        BigInteger.ONE.negate(), two64m1.negate(), mod.negate());
    Fiber f = intFiber();
    boolean allOk = true;
    for (BigInteger a : vals) {
      for (BigInteger b : vals) {
        BigInteger want = a.subtract(b);
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        if (!BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN)
            || !(f.r[0] instanceof Con)) {
          fail("w28e2b.sub-eager-answered", a + "-" + b);
          allOk = false;
          continue;
        }
        BigInteger gotEager;
        try {
          gotEager = decodeInteger(f.r[0]);
        } catch (Exception e) {
          fail("w28e2b.sub-eager-decode", a + "-" + b + ":" + e);
          allOk = false;
          continue;
        }
        if (!gotEager.equals(want)) {
          fail("w28e2b.sub-eager-value", a + "-" + b);
          allOk = false;
        }
        Con gotDirect = BigNatOps.integerSubDirect(f, ca, cb);
        if (gotDirect == null) {
          fail("w28e2b.sub-direct-answered", a + "-" + b);
          allOk = false;
          continue;
        }
        BigInteger gotD;
        try {
          gotD = decodeInteger(gotDirect);
        } catch (Exception e) {
          fail("w28e2b.sub-direct-decode", a + "-" + b + ":" + e);
          allOk = false;
          continue;
        }
        if (!gotD.equals(want)) {
          fail("w28e2b.sub-direct-value", a + "-" + b);
          allOk = false;
        }
      }
    }
    if (allOk) {
      ok("w28e2b.sub-differential-" + (vals.size() * vals.size()));
    }
    Con trim = BigNatOps.integerSubDirect(f,
        conInteger(two4096), conInteger(BigInteger.ONE));
    if (trim == null) {
      fail("w28e2b.sub-trim-answered", "2^4096-1");
    } else {
      check(decodeInteger(trim).equals(two4096m1), "w28e2b.sub-trim-value");
      if (trim instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
        check(r.info.tag == 2, "w28e2b.sub-trim-positive");
        check(ba.length() == 512, "w28e2b.sub-trim-64limbs");
      } else {
        fail("w28e2b.sub-trim-shape", String.valueOf(trim));
      }
    }
    Con modSub = BigNatOps.integerSubDirect(f,
        conInteger(mod), conInteger(BigInteger.valueOf(159)));
    if (modSub == null) {
      fail("w28e2b.sub-mod-answered", "2^4096-159-159");
    } else {
      check(decodeInteger(modSub).equals(two4096.subtract(BigInteger.valueOf(318))),
          "w28e2b.sub-mod-value");
    }
  }
}
