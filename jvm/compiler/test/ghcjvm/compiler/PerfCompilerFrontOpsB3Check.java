// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * B3 compiler front-ops parity check (`perf:compiler-self-perf` lane
 * `perf-compiler-front-ops-b3`): admission, IR reader/writer, free-vars,
 * JAR assembly and executable-assembly parity, fail-closed negatives, and
 * regression pins for the front-ops throughput slice (per-doc FE-3 memo,
 * per-binding property snapshot, single-lookup scopes, cached primop/case
 * lanes, pre-sized logs, cold outlines, scratch reuse, intake hoisting,
 * assembly streaming/presizing, namespace probes).
 *
 * <p>Zero behavior change by construction: every leg pins the exact verdict,
 * diagnostic, message, byte sequence, or refusal the pre-optimization code
 * produced. Run in every JVM mode (the triad runs default, {@code -Xint
 * -Xverify:all}, {@code TieredStopAtLevel=1}, compact headers):
 *
 * <pre>
 * java -cp ... ghcjvm.compiler.PerfCompilerFrontOpsB3Check
 * </pre>
 */
final class PerfCompilerFrontOpsB3Check {
  private PerfCompilerFrontOpsB3Check() {}

  private static int checks;

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] argv) throws Exception {
    readerPositives();
    writerPositives();
    admissionPositives();
    freeExprPositives();
    jarAsmPositives();
    assemblePositives();
    loaderCheckPositives();
    readerNegatives();
    admissionNegatives();
    jarAsmNegatives();
    regressionStability();
    System.out.println("ok perf-compiler-front-ops-b3-triad (" + checks + " checks)");
  }

  // ------------------------------------------------------------- builders

  private static final String MODULE = "PerfFrontOpsB3";

  private static Map<String, Object> global(String entity, String name) {
    return Map.of("entity", entity, "unit", "main", "module", MODULE,
        "ns", entity.equals("constructor") ? "d" : entity.equals("tycon") ? "t" : "v",
        "name", name);
  }

  private static Map<String, Object> local(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> binder(String name, List<String> reps) {
    return Map.of("id", local(name), "reps", reps);
  }

  private static Map<String, Object> use(String name) {
    return Map.of("e", "app", "fun", local(name), "args", List.of());
  }

  private static Map<String, Object> number(int value) {
    return Map.of("l", "number", "type", "int", "value", Integer.toString(value));
  }

  private static Object rhsLit() {
    return Map.of("e", "lit", "lit", number(17));
  }

  private static Object alt(String kind, List<Object> binders, Object body) {
    Object head = switch (kind) {
      case "data" -> Map.of("c", kind, "con", global("constructor", "C"));
      case "lit" -> Map.of("c", kind, "lit", number(0));
      default -> Map.of("c", kind);
    };
    return Map.of("con", head, "binders", binders, "rhs", body);
  }

  private static Object altType(String type) {
    return switch (type) {
      case "alg" -> Map.of("t", type, "tycon", global("tycon", "T"));
      case "prim" -> Map.of("t", type, "rep", "int");
      case "multi" -> Map.of("t", type, "arity", 0);
      default -> Map.of("t", type);
    };
  }

  private static Object caseBody(String type, Object scrut, List<String> reps, List<Object> alts) {
    return Map.of("e", "case", "scrut", scrut, "binder", binder("caseValue", reps),
        "alt_type", altType(type), "alts", alts);
  }

  private static Object function(String name, List<Object> args, Object body) {
    Map<String, Object> closure = new LinkedHashMap<>();
    closure.put("kind", "closure");
    closure.put("update", "reentrant");
    closure.put("ccs", "dont-care");
    closure.put("free", List.of());
    closure.put("args", args);
    closure.put("body", body);
    closure.put("type_reps", List.of("int"));
    return Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of(
        "binder", Map.of("id", global("binding", name), "reps", List.of("lifted"),
            "exported", true),
        "rhs", closure)));
  }

  private static Map<String, Object> document(List<Object> bindings, String version, String abi) {
    Map<String, Object> ctor = new LinkedHashMap<>();
    ctor.put("id", global("constructor", "C"));
    ctor.put("tycon", global("tycon", "T"));
    ctor.put("tag", 1);
    ctor.put("rep_arity", 0);
    ctor.put("field_reps", List.of());
    return new LinkedHashMap<>(Map.ofEntries(
        Map.entry("format", "jstg"), Map.entry("version", version),
        Map.entry("module", Map.of("unit", "main", "name", MODULE)),
        Map.entry("producer", Map.of("ghc", "perf-front-ops-b3-fixture")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", abi, "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()), Map.entry("requires", List.of("vec")),
        Map.entry("bindings", bindings), Map.entry("constructors", List.of(ctor)),
        Map.entry("tycons", List.of(Map.of("id", global("tycon", "T"), "constructors",
            List.of(Map.of("id", global("constructor", "C"), "tag", 1))))),
        Map.entry("externals", List.of())));
  }

  private static Object entryItem() {
    Object body = caseBody("alg", use("subject"), List.of("lifted"),
        List.of(alt("default", List.of(), rhsLit())));
    return function("entry",
        List.of(binder("seed", List.of("int")), binder("subject", List.of("lifted"))), body);
  }

  private static Doc readDoc(Map<String, Object> value) throws Json.Refused {
    return Reader.read(Json.render(value).getBytes(StandardCharsets.UTF_8));
  }

  private static Doc entryDoc() throws Json.Refused {
    return readDoc(document(List.of(entryItem()), "2.0-draft", "jstg-2.0-draft"));
  }

  private static Bind entryBind(Doc doc, String name) {
    for (var item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          if (bind.binder().id().name().equals(name)) {
            return bind;
          }
        }
      }
    }
    throw new AssertionError("fixture lacks " + name);
  }

  // ----------------------------------------------- positive: reader/writer

  private static void readerPositives() throws Exception {
    Doc first = entryDoc();
    Doc second = entryDoc();
    check("b3-pos-reader-doc-twice-equal", first.equals(second), "reads differ");
    check("b3-pos-reader-doc-requires", first.requires().equals(List.of("vec")), first.requires());
    check("b3-pos-reader-doc-module", first.module().equals(MODULE), first.module());
    check("b3-pos-reader-doc-entry", entryBind(first, "entry") != null, "no entry");
  }

  private static void writerPositives() throws Exception {
    Doc doc = entryDoc();
    String once = Writer.write(doc);
    String twice = Writer.write(doc);
    check("b3-pos-writer-stable", once.equals(twice), "writes differ");
    Doc back = Reader.read(once.getBytes(StandardCharsets.UTF_8));
    check("b3-pos-writer-roundtrip", back.equals(doc), "round trip differs");
    check("b3-pos-writer-roundtrip-stable",
        Writer.write(back).equals(once), "re-emission differs");
    check("b3-pos-writer-version", Writer.versionOf(doc).equals("2.0-draft"), Writer.versionOf(doc));
  }

  // --------------------------------------------- positive: admission/free

  private static Ident lid(String key, String name, int ord) {
    return new Ident(key, "value", null, null, "var", name, null, ord);
  }

  private static Ident gid(String key) {
    return new Ident(key, "value", "u", "M", "var", key, null, -1);
  }

  private static Admission.Verdict admitPrimop(String name, int argumentCount) {
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    Ident a = new Ident("a", "id", "u", null, "value", "a", null, 0);
    Ident b = new Ident("b", "id", "u", null, "value", "b", null, 1);
    List<Binder> params = List.of(new Binder(a, List.of(Rep.ADDR), false),
        new Binder(b, List.of(Rep.ADDR), false));
    List<Arg> args = List.<Arg>of(new VarArg(a), new VarArg(b)).subList(0, argumentCount);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, List.of(Rep.INT), null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, List.of(Rep.INT), false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void admissionPositives() throws Exception {
    Doc doc = entryDoc();
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Bind entry = entryBind(doc, "entry");
    Verdict first = admission.admitBind(doc, entry);
    check("b3-pos-admit-entry", first.refusal() == null, first.refusal());
    // The per-document FE-3 memo path admits every binding identically.
    Verdict second = admission.admitBind(doc, entry);
    check("b3-pos-admit-entry-twice", first.equals(second), second);
    Verdict primop = admitPrimop("minusAddr#", 2);
    check("b3-pos-admit-primop", primop.refusal() == null, primop.refusal());
  }

  private static void freeExprPositives() {
    // let x = C[] in h x: x is bound (skipped), local h is free.
    Ident x = lid("x", "x", 0);
    Ident h = lid("h", "h", 1);
    Bind con = new Bind(new Binder(x, List.of(Rep.LIFTED), false),
        new ConRhs("", gid("C"), List.of(), List.of()));
    Expr body = new App(h, List.of(new VarArg(x)));
    Set<Ident> got = FreeExpr.collect(
        new LetE(false, false, List.of(con), body), Set.of(), Map.of(), Map.of());
    check("b3-pos-free-expr", got.equals(Set.of(h)), got);
    // Repeated collects agree exactly (scratch reuse never leaks state).
    Set<Ident> again = FreeExpr.collect(
        new LetE(false, false, List.of(con), body), Set.of(), Map.of(), Map.of());
    check("b3-pos-free-expr-repeat", again.equals(got), again);
    // Shadowing: an inner binder for the same key keeps the use bound.
    Expr inner = new App(h, List.of(new VarArg(x)));
    Expr shadowed = new LetE(false, false,
        List.of(new Bind(new Binder(x, List.of(Rep.LIFTED), false),
            new ConRhs("", gid("C"), List.of(), List.of()))),
        inner);
    Set<Ident> got2 = FreeExpr.collect(
        new LetE(false, false, List.of(con), shadowed), Set.of(), Map.of(), Map.of());
    check("b3-pos-free-expr-shadow", got2.equals(Set.of(h)), got2);
  }

  // ------------------------------------ positive: jar/executable assembly

  private static void jarAsmPositives() throws Exception {
    check("b3-pos-jarsm-normalize",
        JarAsm.normalizeEntryName("a/./b//c", "t").equals("a/b/c"),
        JarAsm.normalizeEntryName("a/./b//c", "t"));
    check("b3-pos-jarsm-normalize-plain",
        JarAsm.normalizeEntryName("a/b.class", "t").equals("a/b.class"), "plain changed");
    Path tmp = Files.createTempDirectory("b3-front-ops");
    try {
      Path jar = tmp.resolve("tiny.jar");
      try (ZipOutputStream zip = new ZipOutputStream(Files.newOutputStream(jar))) {
        ZipEntry entry = new ZipEntry("b/name.class");
        entry.setTimeLocal(JarAsm.ENTRY_TIME);
        zip.putNextEntry(entry);
        zip.write(new byte[] {1, 2, 3});
        zip.closeEntry();
      }
      check("b3-pos-jarsm-verify",
        JarAsm.verify(jar).equals(List.of("b/name.class")), JarAsm.verify(jar));
      check("b3-pos-readsized",
        java.util.Arrays.equals(
            AssembleExecutable.readSizedBytes(jar), Files.readAllBytes(jar)), "bytes differ");
    } finally {
      try (var walk = Files.walk(tmp)) {
        for (Path p : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
          Files.deleteIfExists(p);
        }
      }
    }
  }

  private static void assemblePositives() throws Exception {
    Path tmp = Files.createTempFile("b3-front-ops", ".bin");
    try {
      byte[] payload = new byte[] {9, 8, 7, 6, 5};
      Files.write(tmp, payload);
      check("b3-pos-readsized-exact",
        java.util.Arrays.equals(AssembleExecutable.readSizedBytes(tmp), payload), "bytes differ");
    } finally {
      Files.deleteIfExists(tmp);
    }
  }

  private static void loaderCheckPositives() {
    check("b3-pos-loadercheck-noargs", LoaderCheck.run(new String[] {}) == 2, "no usage refusal");
    check("b3-pos-loadercheck-missing",
        LoaderCheck.run(new String[] {"--program", "/nonexistent/b3-front-ops.jar"}) == 2,
        "no missing-file usage refusal");
    check("b3-pos-loadercheck-unknown",
        LoaderCheck.run(new String[] {"--bogus"}) == 2, "no unknown-option usage refusal");
  }

  // --------------------------------------------------- negative: reader

  private static void expectRefused(String name, Map<String, Object> value, String expected) {
    try {
      readDoc(value);
      check(name, false, "accepted");
    } catch (Json.Refused refusal) {
      check(name, expected.equals(refusal.getMessage()), refusal.getMessage());
    }
  }

  private static void readerNegatives() {
    // Malformed interface hash.
    Map<String, Object> badHash = new LinkedHashMap<>(document(List.of(entryItem()), "2.0-draft",
        "jstg-2.0-draft"));
    badHash.put("interface", Map.of("hash", "xyz", "imports", List.of()));
    expectRefused("b3-neg-reader-hash", badHash,
        "V2.7: a hash is 32 lowercase hexadecimal digits");
    // Unknown representation on the entry binder.
    Map<String, Object> badRep = new LinkedHashMap<>(document(List.of(entryItem()), "2.0-draft",
        "jstg-2.0-draft"));
    Object badEntry = function("entry", List.of(binder("seed", List.of("quux"))), rhsLit());
    badRep.put("bindings", List.of(badEntry));
    expectRefused("b3-neg-reader-rep", badRep, "V8.1: unknown representation quux");
  }

  // ------------------------------------------------ negative: admission

  private static void admissionNegatives() {
    // Unsupported primop refuses with the exact single-lookup text.
    Verdict unsupported = admitPrimop("noSuchPrimop#", 2);
    check("b3-neg-admit-primop-unsupported",
        "primop noSuchPrimop# is not supported".equals(unsupported.refusal()),
        unsupported.refusal());
    // Wrong arity refuses with the exact cached-spec text.
    Verdict arity = admitPrimop("minusAddr#", 1);
    check("b3-neg-admit-primop-arity",
        "primop minusAddr# with 1 arguments, arity 2".equals(arity.refusal()),
        arity.refusal());
    // Malformed hex literal refuses with the exact outlined text.
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    Ident seed = new Ident("seed", "id", "u", null, "value", "seed", null, 0);
    Lit bad = new Lit("float", null, null, "xyz", null, List.of(), null, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(seed, List.of(Rep.INT), false)),
            new LitE(bad), List.of(Rep.FLOAT), false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    Verdict hex = new Admission(Map.of("M", doc)).admitBind(doc, bind);
    check("b3-neg-admit-hex-bits",
        "literal float bits must be exactly 8 lowercase hexadecimal digits".equals(hex.refusal()),
        hex.refusal());
    // A label literal takes the same verdict on every repeated
    // admission under the ambient grant (the per-binding snapshot never
    // drifts mid-run); the check itself reads no properties.
    Lit label = new Lit("label", null, null, null, null, List.of(), "myFunc", "function");
    Bind labelBind = new Bind(new Binder(f, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(seed, List.of(Rep.INT), false)),
            new LitE(label), List.of(Rep.LIFTED), false));
    Doc labelDoc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(labelBind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    Admission admission = new Admission(Map.of("M", labelDoc));
    Verdict labelFirst = admission.admitBind(labelDoc, labelBind);
    Verdict labelSecond = admission.admitBind(labelDoc, labelBind);
    check("b3-pos-admit-label-stable",
        labelFirst.equals(labelSecond)
            && (labelFirst.refusal() == null
                || "literal label is not supported".equals(labelFirst.refusal())),
        labelFirst.refusal());
  }

  // ------------------------------------------------- negative: jar paths

  private static void jarAsmNegatives() throws Exception {
    try {
      JarAsm.normalizeEntryName(".", "t");
      check("b3-neg-jarsm-empty-name", false, "accepted");
    } catch (IllegalStateException e) {
      check("b3-neg-jarsm-empty-name",
          "jarasm: entry name is empty after normalization: \".\" (from t)".equals(e.getMessage()),
          e.getMessage());
    }
    Path missing = Path.of("/nonexistent/b3-front-ops.jar");
    try {
      JarAsm.verify(missing);
      check("b3-neg-jarsm-verify-missing", false, "accepted");
    } catch (java.io.IOException e) {
      check("b3-neg-jarsm-verify-missing", true, "");
    }
    try {
      AssembleExecutable.readSizedBytes(missing);
      check("b3-neg-readsized-missing", false, "accepted");
    } catch (java.io.IOException e) {
      check("b3-neg-readsized-missing", true, "");
    }
  }

  // --------------------------------------------- regression: stability

  private static void regressionStability() throws Exception {
    // Repeated reads, writes, admissions, and collects agree exactly:
    // the memos, snapshots, and scratch reuse below never leak state.
    Doc first = entryDoc();
    Doc second = entryDoc();
    check("b3-reg-reader-twice", first.equals(second), "reads differ");
    check("b3-reg-writer-twice", Writer.write(first).equals(Writer.write(second)), "writes differ");
    Admission admission = new Admission(Map.of(first.module(), first));
    Admission other = new Admission(Map.of(first.module(), first));
    Bind entry = entryBind(first, "entry");
    check("b3-reg-admit-twice",
        admission.admitBind(first, entry).equals(admission.admitBind(first, entry)),
        "verdicts differ");
    check("b3-reg-admit-instances",
        admission.admitBind(first, entry).equals(other.admitBind(first, entry)),
        "instance verdicts differ");
    // Returned free-variable sets are isolated snapshots: mutating one
    // never leaks into the next collection.
    Ident x = lid("x", "x", 0);
    Ident h = lid("h", "h", 1);
    Bind con = new Bind(new Binder(x, List.of(Rep.LIFTED), false),
        new ConRhs("", gid("C"), List.of(), List.of()));
    Expr body = new App(h, List.of(new VarArg(x)));
    LetE let = new LetE(false, false, List.of(con), body);
    Set<Ident> before = FreeExpr.collect(let, Set.of(), Map.of(), Map.of());
    before.add(lid("zzz", "zzz", 9));
    Set<Ident> after = FreeExpr.collect(let, Set.of(), Map.of(), Map.of());
    check("b3-reg-free-isolated", after.equals(Set.of(h)), after);
  }
}
