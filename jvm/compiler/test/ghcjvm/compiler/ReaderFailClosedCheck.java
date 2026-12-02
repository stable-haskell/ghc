// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.rts.Json;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Fail-closed JSTG front-door audit (INV-QUAL-003): corrupt, truncated,
 * negative-arity, bad-magic, and unknown-tag JSTG JSON inputs must refuse
 * with a clear typed diagnostic, never an uncaught
 * {@code NullPointerException}/{@code ClassCastException}/
 * {@code IndexOutOfBoundsException}.
 *
 * <p>Two genuine Reader gaps are pinned here. Before the fix the
 * {@code unknown-alt-con} and {@code literal-extra-keys} cases below were
 * silently accepted: an unknown alternative tag ({@code "c":"bogus"}) parsed
 * into an {@link Alt} with null payloads, and contradictory literal payloads
 * (a {@code number} carrying {@code bits}, ...) were ignored instead of
 * refused. Both now refuse ({@code V6.4} / {@code V7.2}) at the Reader layer
 * with the exact canonical-shape diagnostic.
 *
 * <p>Run alone under the existing bounded compiler-check controller:
 * {@code java -Xmx256m -XX:ActiveProcessorCount=4 -cp
 * $BUILD_ROOT/jvm/rts:$BUILD_ROOT/jvm/compiler:$BUILD_ROOT/jvm/compiler-test
 * ghcjvm.compiler.ReaderFailClosedCheck}.
 */
@SuppressWarnings("unchecked")
public final class ReaderFailClosedCheck {
  private ReaderFailClosedCheck() {}

  private static final String MODULE = "ReaderFailClosed";
  private static int checks;

  private record Result(int status, byte[] out, byte[] err) {}

  private static void check(String label, boolean condition, Object detail) {
    if (!condition) {
      throw new AssertionError(label + ": " + detail);
    }
    checks++;
    System.out.println("PASS reader-fail-closed: " + label);
  }

  // ------------------------------------------------------------ documents

  private static Map<String, Object> global(String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "binding");
    id.put("module", MODULE);
    id.put("name", name);
    id.put("ns", "v");
    id.put("unit", "main");
    return id;
  }

  private static Map<String, Object> local(String name, int ord) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "binding");
    id.put("name", name);
    id.put("ns", "v");
    id.put("ord", ord);
    return id;
  }

  private static Map<String, Object> binder(Map<String, Object> id, List<String> reps, boolean exported) {
    Map<String, Object> b = new LinkedHashMap<>();
    b.put("exported", exported);
    b.put("id", id);
    b.put("reps", new ArrayList<>(reps));
    return b;
  }

  private static Map<String, Object> numberLit(String value) {
    Map<String, Object> lit = new LinkedHashMap<>();
    lit.put("l", "number");
    lit.put("type", "int");
    lit.put("value", value);
    return lit;
  }

  /** The single-alt poly/default case body shared by every document. */
  private static Map<String, Object> caseBody(Map<String, Object> altType, Map<String, Object> altCon) {
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("e", "lit");
    rhs.put("lit", numberLit("1"));
    Map<String, Object> alt = new LinkedHashMap<>();
    alt.put("binders", new ArrayList<>());
    alt.put("con", altCon);
    alt.put("rhs", rhs);
    Map<String, Object> scrut = new LinkedHashMap<>();
    scrut.put("e", "lit");
    scrut.put("lit", numberLit("42"));
    Map<String, Object> body = new LinkedHashMap<>();
    body.put("alt_type", altType);
    body.put("alts", new ArrayList<>(List.of(alt)));
    body.put("binder", binder(local("scrut", 0), List.of("lifted"), false));
    body.put("e", "case");
    body.put("scrut", scrut);
    return body;
  }

  private static Map<String, Object> polyDefaultBody() {
    Map<String, Object> altType = new LinkedHashMap<>();
    altType.put("t", "poly");
    Map<String, Object> altCon = new LinkedHashMap<>();
    altCon.put("c", "default");
    return caseBody(altType, altCon);
  }

  /** Fresh mutable base document; every case mutates its own copy. */
  private static Map<String, Object> baseDoc(String version) {
    Map<String, Object> closure = new LinkedHashMap<>();
    closure.put("args", new ArrayList<>(List.of(binder(local("seed", 1), List.of("int"), false))));
    closure.put("body", polyDefaultBody());
    closure.put("ccs", "dont-care");
    closure.put("free", new ArrayList<>());
    closure.put("kind", "closure");
    closure.put("type_reps", new ArrayList<>(List.of("int")));
    closure.put("update", "reentrant");
    Map<String, Object> bind = new LinkedHashMap<>();
    bind.put("binder", binder(global("entry"), List.of("lifted"), true));
    bind.put("rhs", closure);
    Map<String, Object> group = new LinkedHashMap<>();
    group.put("binds", new ArrayList<>(List.of(bind)));
    group.put("kind", "bind");
    group.put("rec", false);
    Map<String, Object> profile = new LinkedHashMap<>();
    profile.put("jstg_abi", "jstg-" + version);
    profile.put("machine_model", "jvm64");
    profile.put("profile_id", "stable-ghc-9.14");
    profile.put("source_profile", "stable-ghc-9.14");
    profile.put("word_bits", 64);
    Map<String, Object> module = new LinkedHashMap<>();
    module.put("name", MODULE);
    module.put("unit", "main");
    Map<String, Object> iface = new LinkedHashMap<>();
    iface.put("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa");
    iface.put("imports", new ArrayList<>());
    Map<String, Object> doc = new LinkedHashMap<>();
    doc.put("bindings", new ArrayList<>(List.of(group)));
    doc.put("constructors", new ArrayList<>());
    doc.put("externals", new ArrayList<>());
    doc.put("format", "jstg");
    doc.put("interface", iface);
    doc.put("module", module);
    doc.put("opt", "-O0");
    doc.put("opt_flags", new ArrayList<>());
    doc.put("producer", Map.of("frontend", "fail-closed-check", "ghc", "probe"));
    doc.put("profile", profile);
    doc.put("requires", new ArrayList<>());
    doc.put("tycons", new ArrayList<>());
    doc.put("version", version);
    return doc;
  }

  private static Map<String, Object> closureOf(Map<String, Object> doc) {
    Map<String, Object> group = (Map<String, Object>) ((List<Object>) doc.get("bindings")).get(0);
    Map<String, Object> bind = (Map<String, Object>) ((List<Object>) group.get("binds")).get(0);
    return (Map<String, Object>) bind.get("rhs");
  }

  private static Map<String, Object> caseOf(Map<String, Object> doc) {
    return (Map<String, Object>) closureOf(doc).get("body");
  }

  private static Map<String, Object> altConOf(Map<String, Object> doc) {
    Map<String, Object> alt =
        (Map<String, Object>) ((List<Object>) caseOf(doc).get("alts")).get(0);
    return (Map<String, Object>) alt.get("con");
  }

  private static Map<String, Object> scrutLitOf(Map<String, Object> doc) {
    Map<String, Object> scrut = (Map<String, Object>) caseOf(doc).get("scrut");
    return (Map<String, Object>) scrut.get("lit");
  }

  private static byte[] json(Map<String, Object> doc) {
    return Json.render(doc).getBytes(StandardCharsets.UTF_8);
  }

  // ------------------------------------------------------------ assertions

  private static Doc accept(String label, byte[] input) throws Exception {
    Doc doc;
    try {
      doc = Reader.read(input);
    } catch (Throwable t) {
      throw new AssertionError(label + ": valid input threw " + t, t);
    }
    check(label + " accepted", true, "");
    return doc;
  }

  private static String refuse(String label, byte[] input) {
    try {
      Reader.read(input);
    } catch (Json.Refused refusal) {
      check(label + " refused: " + refusal.getMessage(), true, "");
      return refusal.getMessage();
    } catch (Throwable t) {
      throw new AssertionError(label + ": uncaught " + t.getClass().getName() + ": " + t.getMessage(), t);
    }
    throw new AssertionError(label + ": corrupt input was accepted");
  }

  private static void refusePrefix(String label, byte[] input, String prefix) {
    String diagnostic = refuse(label, input);
    check(label + " diagnostic names the fault",
        diagnostic.startsWith(prefix), diagnostic);
  }

  // ------------------------------------------------------------ reader legs

  private static void positiveLeg() throws Exception {
    Doc doc = accept("valid poly/default control", json(baseDoc("2.0-draft")));
    BindGroup group = (BindGroup) doc.bindings().get(0);
    Closure closure = (Closure) group.binds().get(0).rhs();
    CaseE body = (CaseE) closure.body();
    check("control parses to one default alt",
        body.alts().size() == 1 && body.alts().get(0).c().equals("default"), body.alts());
    check("control scrut is a number literal",
        ((LitE) body.scrut()).lit().value().equals("42"), body.scrut());

    // Boundary (+): every alternative tag and alt-type the Reader accepts.
    Map<String, Object> data = baseDoc("2.0-draft");
    Map<String, Object> dataCon = altConOf(data);
    dataCon.put("c", "data");
    dataCon.put("con", global("Mk"));
    accept("data alt accepted", json(data));

    Map<String, Object> litAlt = baseDoc("2.0-draft");
    Map<String, Object> litCon = altConOf(litAlt);
    litCon.put("c", "lit");
    litCon.put("lit", numberLit("7"));
    accept("lit alt accepted", json(litAlt));

    Map<String, Object> multi = baseDoc("2.0-draft");
    Map<String, Object> multiType = new LinkedHashMap<>();
    multiType.put("arity", 2);
    multiType.put("t", "multi");
    caseOf(multi).put("alt_type", multiType);
    accept("multi alt-type accepted", json(multi));

    Map<String, Object> alg = baseDoc("2.0-draft");
    Map<String, Object> algType = new LinkedHashMap<>();
    algType.put("t", "alg");
    algType.put("tycon", global("T"));
    caseOf(alg).put("alt_type", algType);
    accept("alg alt-type accepted", json(alg));

    Map<String, Object> prim = baseDoc("2.0-draft");
    Map<String, Object> primType = new LinkedHashMap<>();
    primType.put("rep", "int");
    primType.put("t", "prim");
    caseOf(prim).put("alt_type", primType);
    accept("prim alt-type accepted", json(prim));

    // Boundary (+): every literal payload shape.
    String[][] lits = {
      {"char", "value", "x"},
      {"float", "bits", "3ff0000000000000"},
      {"double", "bits", "4000000000000000"},
      {"string", "bytes", "00ff"},
      {"label", "name", "sym"},
    };
    for (String[] kind : lits) {
      Map<String, Object> d = baseDoc("2.0-draft");
      Map<String, Object> lit = new LinkedHashMap<>();
      lit.put("l", kind[0]);
      lit.put(kind[1], kind[2]);
      if (kind[0].equals("label")) {
        lit.put("what", "function");
      }
      scrutLitOf(d).clear();
      scrutLitOf(d).putAll(lit);
      accept(kind[0] + " literal accepted", json(d));
    }
    Map<String, Object> rubbish = baseDoc("2.0-draft");
    scrutLitOf(rubbish).clear();
    scrutLitOf(rubbish).put("l", "rubbish");
    scrutLitOf(rubbish).put("reps", new ArrayList<>(List.of("int")));
    accept("rubbish literal accepted", json(rubbish));
    Map<String, Object> nullAddr = baseDoc("2.0-draft");
    scrutLitOf(nullAddr).clear();
    scrutLitOf(nullAddr).put("l", "null-addr");
    accept("null-addr literal accepted", json(nullAddr));

    // Boundary (+): vec representation and version-gated shapes.
    Map<String, Object> vec = baseDoc("2.0-draft");
    @SuppressWarnings("unchecked")
    Map<String, Object> seedBinder =
        (Map<String, Object>) ((List<Object>) closureOf(vec).get("args")).get(0);
    seedBinder.put("reps", new ArrayList<>(List.of("vec:4:float")));
    accept("vec rep accepted", json(vec));

    Map<String, Object> deadEnd = baseDoc("2.2-draft");
    closureOf(deadEnd).put("dead_end", true);
    accept("dead_end on 2.2 accepted", json(deadEnd));

    Map<String, Object> emptyAlts = baseDoc("2.2-draft");
    caseOf(emptyAlts).put("alts", new ArrayList<>());
    accept("empty alts on 2.2 accepted", json(emptyAlts));

    Map<String, Object> facts = baseDoc("2.3-draft");
    @SuppressWarnings("unchecked")
    Map<String, Object> bind0 = (Map<String, Object>) ((List<Object>)
        ((Map<String, Object>) ((List<Object>) facts.get("bindings")).get(0)).get("binds")).get(0);
    bind0.put("cpr", "flat_con");
    bind0.put("one_shot", new ArrayList<>(List.of(true)));
    bind0.put("strictness", new ArrayList<>(List.of("S")));
    bind0.put("tag_sig", "whnf");
    accept("2.3 opt facts accepted", json(facts));
  }

  private static void negativeLeg() {
    // Regression (-): the unknown alternative tag was silently accepted
    // (an Alt with null payloads) instead of refused.
    Map<String, Object> bogus = baseDoc("2.0-draft");
    altConOf(bogus).put("c", "bogus-tag");
    String bogusDiagnostic = refuse("unknown alt con", json(bogus));
    check("unknown alt con names the tag",
        bogusDiagnostic.equals("V6.4: unknown alt con bogus-tag"), bogusDiagnostic);

    // Regression (-): contradictory literal payloads were silently
    // ignored; the canonical per-kind shape is exact.
    Map<String, Object> extraBits = baseDoc("2.0-draft");
    scrutLitOf(extraBits).put("bits", "00");
    refusePrefix("number literal with bits", json(extraBits), "V7.2 literal: keys ");

    Map<String, Object> extraValue = baseDoc("2.0-draft");
    scrutLitOf(extraValue).clear();
    scrutLitOf(extraValue).put("l", "string");
    scrutLitOf(extraValue).put("bytes", "00");
    scrutLitOf(extraValue).put("value", "x");
    refusePrefix("string literal with value", json(extraValue), "V7.2 literal: keys ");

    Map<String, Object> extraArity = baseDoc("2.0-draft");
    @SuppressWarnings("unchecked")
    Map<String, Object> polyType = (Map<String, Object>) caseOf(extraArity).get("alt_type");
    polyType.put("arity", 1);
    refusePrefix("poly alt-type with arity", json(extraArity), "V6.4 alt type: keys ");

    Map<String, Object> extraConKey = baseDoc("2.0-draft");
    altConOf(extraConKey).put("lit", numberLit("9"));
    refusePrefix("default alt with lit key", json(extraConKey), "V6.4 alt con: keys ");

    // Negative (-): unknown tags at every neighbouring dispatch.
    Map<String, Object> badExpr = baseDoc("2.0-draft");
    caseOf(badExpr).put("e", "frobnicate-apply");
    refusePrefix("unknown expression", json(badExpr), "V6.1: unknown expression ");

    Map<String, Object> badRhs = baseDoc("2.0-draft");
    closureOf(badRhs).put("kind", "frobnicate-rhs");
    refusePrefix("unknown rhs kind", json(badRhs), "V5.3: unknown rhs kind ");

    Map<String, Object> badLit = baseDoc("2.0-draft");
    scrutLitOf(badLit).clear();
    scrutLitOf(badLit).put("l", "frobnicate-lit");
    refusePrefix("unknown literal kind", json(badLit), "V7.2: unknown literal kind ");

    Map<String, Object> badAltType = baseDoc("2.0-draft");
    @SuppressWarnings("unchecked")
    Map<String, Object> altType = (Map<String, Object>) caseOf(badAltType).get("alt_type");
    altType.clear();
    altType.put("t", "frobnicate-alt");
    refusePrefix("unknown alt type", json(badAltType), "V6.4: unknown alt type ");

    // Negative (-): version gates stay closed.
    Map<String, Object> emptyAlts20 = baseDoc("2.0-draft");
    caseOf(emptyAlts20).put("alts", new ArrayList<>());
    refusePrefix("empty alts on 2.0", json(emptyAlts20), "V6.4: alts is empty ");

    Map<String, Object> deadEnd20 = baseDoc("2.0-draft");
    closureOf(deadEnd20).put("dead_end", true);
    refusePrefix("dead_end on 2.0", json(deadEnd20), "V6.4: dead_end is present ");

    // Negative (-): corrupt, truncated, negative-arity, and bad-magic
    // bytes fail closed. Canonical JSON has no negative numbers, so a
    // negative arity refuses at the JSON layer, never as a bare
    // NumberFormatException or a silently accepted count.
    Map<String, Object> multiDoc = baseDoc("2.0-draft");
    Map<String, Object> negType = new LinkedHashMap<>();
    negType.put("arity", 2);
    negType.put("t", "multi");
    caseOf(multiDoc).put("alt_type", negType);
    byte[] rendered = json(multiDoc);
    String text = new String(rendered, StandardCharsets.UTF_8);
    byte[] negative = text.replace("\"arity\":2", "\"arity\":-1").getBytes(StandardCharsets.UTF_8);
    check("negative-arity probe differs", !Arrays.equals(rendered, negative), text);
    refusePrefix("negative arity", negative, "V1.1: ");

    byte[] truncated = Arrays.copyOf(rendered, rendered.length / 2);
    refuse("truncated document", truncated);

    byte[] badMagic = new byte[64];
    badMagic[0] = (byte) 0xca;
    badMagic[1] = (byte) 0xfe;
    badMagic[2] = (byte) 0xba;
    badMagic[3] = (byte) 0xbe;
    refuse("bad-magic binary input", badMagic);

    refuse("empty input", new byte[0]);
  }

  // ------------------------------------------------------------ main leg

  /** Synchronous only: process-global streams restore even on failure. */
  private static Result compile(Path source, Path output) {
    ByteArrayOutputStream outBytes = new ByteArrayOutputStream();
    ByteArrayOutputStream errBytes = new ByteArrayOutputStream();
    PrintStream savedOut = System.out;
    PrintStream savedErr = System.err;
    int status;
    try (PrintStream out = new PrintStream(outBytes, true, StandardCharsets.UTF_8);
        PrintStream err = new PrintStream(errBytes, true, StandardCharsets.UTF_8)) {
      System.setOut(out);
      System.setErr(err);
      status = Main.run(new String[] {"--jar", output.toString(), source.toString()});
    } finally {
      System.setOut(savedOut);
      System.setErr(savedErr);
    }
    return new Result(status, outBytes.toByteArray(), errBytes.toByteArray());
  }

  private static byte[] realCompilerJar(Path jar) throws Exception {
    long size = Files.size(jar);
    check("positive compiler output is a bounded regular JAR",
        Files.isRegularFile(jar) && !Files.isSymbolicLink(jar) && size > 0 && size <= 1_048_576, size);
    try (JarFile archive = new JarFile(jar.toFile())) {
      var code = archive.getJarEntry("hs/main/" + MODULE + ".class");
      check("positive JAR contains the real compiler class",
          code != null, "missing hs/main/" + MODULE + ".class");
      try (var input = archive.getInputStream(code)) {
        check("positive class has classfile magic", Arrays.equals(input.readNBytes(4),
            new byte[] {(byte) 0xca, (byte) 0xfe, (byte) 0xba, (byte) 0xbe}), "bad classfile");
      }
    }
    return Files.readAllBytes(jar);
  }

  private static void compilerRefusal(String badName, Path source, Path output, String diagnostic) {
    Result result = compile(source, output);
    String expected = "ghc-jvm-compiler: " + source.getFileName() + ": " + diagnostic
        + System.lineSeparator();
    check(badName + " Main status3/empty stdout/field diagnostic",
        result.status() == 3 && result.out().length == 0
            && Arrays.equals(result.err(), expected.getBytes(StandardCharsets.UTF_8)),
        "status=" + result.status() + " stderr=" + new String(result.err(), StandardCharsets.UTF_8));
  }

  private static void compilerLeg(Path owned) throws Exception {
    Path goodSource = owned.resolve("fail-closed-good.jstg.json");
    byte[] goodInput = json(baseDoc("2.0-draft"));
    Files.write(goodSource, goodInput);
    Path existing = owned.resolve("existing.jar");
    Result good = compile(goodSource, existing);
    check("real successful compile is quiet", good.status() == 0
        && good.out().length == 0 && good.err().length == 0, good.status());
    byte[] preserved = realCompilerJar(existing);

    Map<String, Object> bogusDoc = baseDoc("2.0-draft");
    altConOf(bogusDoc).put("c", "bogus-tag");
    byte[] bogusInput = json(bogusDoc);
    String bogusDiagnostic;
    try {
      Reader.read(bogusInput);
      throw new AssertionError("unknown alt con accepted at Main leg");
    } catch (Json.Refused refusal) {
      bogusDiagnostic = refusal.getMessage();
      check("Main-leg refusal matches the Reader diagnostic",
          bogusDiagnostic.equals("V6.4: unknown alt con bogus-tag"), bogusDiagnostic);
    }
    String[] badNames = {"unknown-alt-con", "number-extra-bits"};
    byte[][] badInputs = {bogusInput, json(extraBitsDoc())};
    for (int i = 0; i < badInputs.length; i++) {
      Path source = owned.resolve("fail-closed-" + badNames[i] + ".jstg.json");
      Files.write(source, badInputs[i]);
      String diagnostic = i == 0 ? bogusDiagnostic : litDiagnostic(badInputs[i]);
      Path absentParent = owned.resolve("fail-closed-" + badNames[i] + "-fresh");
      Path fresh = absentParent.resolve("program.jar");
      check("fresh output parent initially absent", Files.notExists(absentParent), absentParent);
      compilerRefusal(badNames[i], source, fresh, diagnostic);
      check("fresh refusal creates no output/staging parent", Files.notExists(absentParent), absentParent);
      compilerRefusal(badNames[i], source, existing, diagnostic);
      check("failed rebuild preserves the real successful JAR bytes",
          Arrays.equals(preserved, Files.readAllBytes(existing)), existing);
      check("failed rebuild leaves no staging JAR", Files.notExists(
          existing.resolveSibling(existing.getFileName() + ".tmp")), existing);
      check("bad input remains unchanged", Arrays.equals(badInputs[i], Files.readAllBytes(source)), source);
    }
    check("positive source remains unchanged", Arrays.equals(goodInput, Files.readAllBytes(goodSource)), goodSource);
  }

  private static Map<String, Object> extraBitsDoc() {
    Map<String, Object> doc = baseDoc("2.0-draft");
    scrutLitOf(doc).put("bits", "00");
    return doc;
  }

  private static String litDiagnostic(byte[] input) throws Exception {
    try {
      Reader.read(input);
    } catch (Json.Refused refusal) {
      return refusal.getMessage();
    }
    throw new AssertionError("literal-extra-keys input was accepted");
  }

  private static void removeOwned(Path owned) throws IOException {
    try (var paths = Files.walk(owned)) {
      for (Path path : paths.sorted(Comparator.reverseOrder()).toList()) {
        Files.delete(path);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    positiveLeg();
    negativeLeg();
    Path owned = Files.createTempDirectory("reader-fail-closed-");
    Throwable primary = null;
    try {
      compilerLeg(owned);
    } catch (Exception | Error problem) {
      primary = problem;
      throw problem;
    } finally {
      try {
        removeOwned(owned);
      } catch (IOException cleanup) {
        if (primary != null) {
          primary.addSuppressed(cleanup);
        } else {
          throw cleanup;
        }
      }
    }
    System.out.println("ReaderFailClosedCheck: " + checks + " checks passed");
  }
}
