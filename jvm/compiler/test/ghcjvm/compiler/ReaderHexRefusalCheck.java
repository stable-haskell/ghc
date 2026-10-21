// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.rts.Json;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Strict consumer hex decoding at both real Reader sites (D-027, Goal 0029).
 *
 * <p>Fixtures are canonical JSON, including escaped LF: the JSON parser must
 * first recover the exact bytes-field string. No schema/validator refusal is
 * asserted for the protected final-LF regex edge. Reader's stricter consumer
 * decision is tested separately. Only typed, field-attributed Json.Refused
 * counts as an expected refusal; unchecked exceptions propagate as failures.
 *
 * <p>Main.run is invoked in-process, with its real parser/emitter/JAR writer.
 * A previous output is produced by a successful compiler invocation, not a
 * canary standing in for a JAR. Bad inputs must return 3 with one useful
 * document/field diagnostic, publish no fresh output, and preserve that real
 * successful artifact byte-for-byte. Streams restore in finally; all files
 * live under one owned java.io.tmpdir child and cleanup retains primary errors.
 * Run alone under the existing bounded compiler-check controller.
 *
 * <p>Source-only delivery: all Reader/Main calls, compilation, JAR inspection,
 * parent RED/corrected GREEN and native/JVM qualification remain UNRUN.
 */
public final class ReaderHexRefusalCheck {
  private ReaderHexRefusalCheck() {}

  private static final String MODULE = "ReaderHex";
  private static int checks;

  private enum Site {
    TOP_STRING("V5.1: string item bytes must be even-length lowercase hexadecimal"),
    LITERAL("V7.2: string literal bytes must be even-length lowercase hexadecimal");

    final String diagnostic;
    Site(String diagnostic) { this.diagnostic = diagnostic; }
  }

  private record Good(String hex, byte[] bytes) {}
  private record Bad(String name, String hex) {}
  private record Result(int status, byte[] out, byte[] err) {}

  private static final List<Good> GOOD = List.of(
      new Good("", new byte[] {}),
      new Good("10af", new byte[] {0x10, (byte) 0xaf}),
      new Good("00", new byte[] {0}),
      new Good("007f80ff", new byte[] {0, 0x7f, (byte) 0x80, (byte) 0xff}));
  private static final List<Bad> BAD = List.of(
      new Bad("odd", "0"),
      new Bad("nonhex", "0g"),
      new Bad("uppercase", "Af"),
      new Bad("escaped-final-lf", "00\n"),
      new Bad("nonascii-digit", "\uff100"));

  public static void main(String[] args) throws Exception {
    readerControls();
    Path owned = Files.createTempDirectory("reader-hex-refusal-");
    Throwable primary = null;
    try {
      compilerControls(owned);
    } catch (Exception | Error problem) {
      primary = problem;
      throw problem;
    } finally {
      try {
        removeOwned(owned);
      } catch (IOException cleanup) {
        if (primary != null) primary.addSuppressed(cleanup);
        else throw cleanup;
      }
    }
    System.out.println("ReaderHexRefusalCheck: " + checks + " checks passed");
  }

  private static void check(String label, boolean condition, Object detail) {
    if (!condition) throw new AssertionError(label + ": " + detail);
    checks++;
    System.out.println("PASS reader hex: " + label);
  }

  private static Map<String, Object> global(String name) {
    return Map.of("entity", "binding", "unit", "main", "module", MODULE, "ns", "v", "name", name);
  }

  private static Map<String, Object> document(Site site, String hex) {
    Object body = site == Site.LITERAL
        ? Map.of("e", "lit", "lit", Map.of("l", "string", "bytes", hex))
        : Map.of("e", "lit", "lit", Map.of("l", "number", "type", "int", "value", "42"));
    Object entry = Map.of("kind", "bind", "rec", false, "binds", List.of(Map.of(
        "binder", Map.of("id", global("entry"), "reps", List.of("lifted"), "exported", true),
        "rhs", Map.of("kind", "closure", "update", "reentrant", "ccs", "dont-care",
            "free", List.of(), "args", List.of(Map.of("id",
                Map.of("entity", "binding", "ns", "v", "name", "seed", "ord", 0),
                "reps", List.of("int"))), "body", body,
            "type_reps", List.of(site == Site.LITERAL ? "addr" : "int")))));
    List<Object> bindings = site == Site.TOP_STRING
        ? List.of(Map.of("kind", "string", "binder", Map.of("id", global("bytes"),
            "reps", List.of("addr"), "exported", true), "bytes", hex), entry)
        : List.of(entry);
    return Map.ofEntries(
        Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", MODULE)),
        Map.entry("producer", Map.of("ghc", "hand-shaped-fixture", "frontend", "reader-hex-check")),
        Map.entry("profile", Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
            "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface", Map.of("hash", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()), Map.entry("requires", List.of()),
        Map.entry("bindings", bindings), Map.entry("constructors", List.of()),
        Map.entry("tycons", List.of()), Map.entry("externals", List.of()));
  }

  private static byte[] json(Site site, String hex) {
    return Json.render(document(site, hex)).getBytes(StandardCharsets.UTF_8);
  }

  /** Independent JSON layer proof: a control escape is not a malformed JSON witness. */
  private static void exactField(Site site, String expected, byte[] input) throws Json.Refused {
    Map<String, Object> root = Json.obj(Json.parse(input), "fixture");
    Map<String, Object> item = Json.obj(Json.arr(root.get("bindings"), "bindings").getFirst(), "item");
    Object field;
    if (site == Site.TOP_STRING) {
      field = item.get("bytes");
    } else {
      Map<String, Object> bind = Json.obj(Json.arr(item.get("binds"), "binds").getFirst(), "bind");
      Map<String, Object> rhs = Json.obj(bind.get("rhs"), "rhs");
      Map<String, Object> body = Json.obj(rhs.get("body"), "body");
      field = Json.obj(body.get("lit"), "literal").get("bytes");
    }
    check(site + " JSON preserves exact field", expected.equals(field), field);
  }

  private static byte[] decoded(Site site, Doc doc) {
    if (site == Site.TOP_STRING) return ((StringItem) doc.bindings().getFirst()).bytes();
    BindGroup group = (BindGroup) doc.bindings().getFirst();
    Closure closure = (Closure) group.binds().getFirst().rhs();
    return ((LitE) closure.body()).lit().bytes();
  }

  private static String readerRefusal(Site site, Bad bad, byte[] input) throws Exception {
    exactField(site, bad.hex(), input);
    try {
      Reader.read(input);
    } catch (Json.Refused refusal) {
      String diagnostic = refusal.getMessage();
      check(site + " " + bad.name() + " typed field refusal",
          site.diagnostic.equals(diagnostic), diagnostic);
      return diagnostic;
    }
    throw new AssertionError(site + " " + bad.name() + ": invalid bytes were accepted");
  }

  private static void readerControls() throws Exception {
    for (Site site : Site.values()) {
      for (Good good : GOOD) {
        byte[] input = json(site, good.hex());
        exactField(site, good.hex(), input);
        check(site + " valid bytes are exact: " + good.hex(),
            Arrays.equals(good.bytes(), decoded(site, Reader.read(input))), "decoded bytes changed");
      }
      for (Bad bad : BAD) readerRefusal(site, bad, json(site, bad.hex()));
    }
  }

  /** Synchronous only: process-global streams restore even if the old Reader throws unchecked. */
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
      check("positive JAR contains real compiler class and link metadata",
          code != null && archive.getJarEntry("hs/main/" + MODULE + ".link.json") != null,
          "missing class or metadata");
      try (var input = archive.getInputStream(code)) {
        check("positive class has classfile magic", Arrays.equals(input.readNBytes(4),
            new byte[] {(byte) 0xca, (byte) 0xfe, (byte) 0xba, (byte) 0xbe}), "bad classfile");
      }
    }
    return Files.readAllBytes(jar);
  }

  private static void compilerRefusal(Site site, Bad bad, Path source, Path output,
      String readerDiagnostic) {
    Result result = compile(source, output);
    String expected = "ghc-jvm-compiler: " + source.getFileName() + ": " + readerDiagnostic
        + System.lineSeparator();
    check(site + " " + bad.name() + " Main status3/empty stdout/field diagnostic",
        result.status() == 3 && result.out().length == 0
            && Arrays.equals(result.err(), expected.getBytes(StandardCharsets.UTF_8)),
        "status=" + result.status() + " stderr=" + new String(result.err(), StandardCharsets.UTF_8));
  }

  private static void compilerControls(Path owned) throws Exception {
    for (Site site : Site.values()) {
      String stem = site.name().toLowerCase(java.util.Locale.ROOT);
      Path goodSource = owned.resolve(stem + "-good.jstg.json");
      byte[] goodInput = json(site, "007f80ff");
      Files.write(goodSource, goodInput);
      Path existing = owned.resolve(stem + "-existing.jar");
      Result good = compile(goodSource, existing);
      check(site + " real successful compile is quiet", good.status() == 0
          && good.out().length == 0 && good.err().length == 0, good.status());
      byte[] preserved = realCompilerJar(existing);
      for (Bad bad : BAD) {
        byte[] input = json(site, bad.hex());
        String diagnostic = readerRefusal(site, bad, input);
        Path source = owned.resolve(stem + "-" + bad.name() + ".jstg.json");
        Files.write(source, input);
        Path absentParent = owned.resolve(stem + "-" + bad.name() + "-fresh");
        Path fresh = absentParent.resolve("program.jar");
        check("fresh output parent initially absent", Files.notExists(absentParent), absentParent);
        compilerRefusal(site, bad, source, fresh, diagnostic);
        check("fresh refusal creates no output/staging parent", Files.notExists(absentParent), absentParent);
        compilerRefusal(site, bad, source, existing, diagnostic);
        check("failed rebuild preserves real successful JAR bytes",
            Arrays.equals(preserved, Files.readAllBytes(existing)), existing);
        check("failed rebuild leaves no staging JAR", Files.notExists(
            existing.resolveSibling(existing.getFileName() + ".tmp")), existing);
        check("bad input remains unchanged", Arrays.equals(input, Files.readAllBytes(source)), source);
      }
      check("positive source remains unchanged", Arrays.equals(goodInput, Files.readAllBytes(goodSource)), goodSource);
    }
  }

  private static void removeOwned(Path owned) throws IOException {
    try (var paths = Files.walk(owned)) {
      for (Path path : paths.sorted(Comparator.reverseOrder()).toList()) Files.delete(path);
    }
  }
}
