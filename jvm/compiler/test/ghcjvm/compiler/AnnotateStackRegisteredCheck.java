// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Linker;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * annotateStack# registration pins (integrator-owned row 713 wiring).
 *
 * <p>Frozen registration contract: SPECS holds {@code annotateStack#} as
 * {@code (3, 2, [LIFTED, LIFTED, VOID], [VOID, LIFTED])} (representative
 * lanes; value position is {@code a_reppoly} via {@link
 * Primops#resultRepPoly}); the family handler routes emission through
 * Codegen (the SPECS emitter is the throwing codegen-owned stub); the
 * Loader allowlist admits the emitted {@code AnnotateStackFrame}
 * reference. Admission of the Ok fixture, handler-routed emission, and
 * a successful link prove the wiring; name/arity mutations must refuse
 * at compile AND link.
 */
public final class AnnotateStackRegisteredCheck {
  private AnnotateStackRegisteredCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static int passed;

  static final String NAME = "annotateStack#";

  static final String MODULE = "AnnotateRegOk";

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok annotatereg: " + name);
      passed++;
    } else {
      System.out.println("FAIL annotatereg: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static Path fixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/annotatereg/" + name);
  }

  static Map<String, byte[]> compileJar(Path src, String prefix) throws Exception {
    Path dir = Files.createTempDirectory(prefix);
    Path jstg = dir.resolve(src.getFileName());
    Files.copy(src, jstg);
    Map<String, byte[]> entries = Main.compile(List.of(jstg));
    Path jar = dir.resolve("out.jar");
    Main.writeJar(jar, entries);
    Map<String, byte[]> jarFiles = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        java.util.jar.JarEntry e = en.nextElement();
        if (!e.isDirectory()) {
          try (InputStream in = jf.getInputStream(e)) {
            jarFiles.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return jarFiles;
  }

  static String manifestOf(Map<String, byte[]> jar, String module) {
    byte[] raw = jar.get("hs/main/" + module + ".link.json");
    if (raw == null) {
      return null;
    }
    return new String(raw, StandardCharsets.UTF_8);
  }

  static void spec() {
    Primops.Spec spec;
    try {
      spec = Primops.spec(NAME);
    } catch (IllegalArgumentException missing) {
      check("spec present", false, String.valueOf(missing.getMessage()));
      return;
    }
    check("spec present", true, "");
    check(
        "spec shape",
        spec.arity() == 3
            && spec.results() == 2
            && spec.argReps().equals(List.of(Rep.LIFTED, Rep.LIFTED, Rep.VOID))
            && spec.resultReps().equals(List.of(Rep.VOID, Rep.LIFTED)),
        String.valueOf(spec));
    check(
        "poly positions",
        Primops.resultRepPoly(NAME, 1)
            && !Primops.resultRepPoly(NAME, 0)
            && !Primops.argRepPoly(NAME, 0)
            && !Primops.argRepPoly(NAME, 1)
            && !Primops.argRepPoly(NAME, 2),
        "poly table mismatch");
    AnnotateStackFamily family = new AnnotateStackFamily();
    check(
        "family handler + codegenOwned",
        family.handlers().containsKey(NAME) && family.codegenOwned().contains(NAME),
        "handlers=" + family.handlers().keySet());
  }

  static void ok() throws Exception {
    Map<String, byte[]> jar = compileJar(fixture("AnnotateRegOk.jstg.json"), "annotatereg-ok-");
    String manifest = manifestOf(jar, MODULE);
    check(
        "ok admits",
        manifest != null
            && !manifest.contains("is not supported")
            && !manifest.contains("\"refusal\""),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/" + MODULE + ".class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "ok lowers via handler frame",
        blob.contains("ghcjvm/rts/AnnotateStackFrame"),
        "missing AnnotateStackFrame reference");
    Object entry;
    try {
      entry = new Linker(jar)
          .link(MODULE, "entry", 2, List.of("lifted", "lifted"), List.of("lifted"));
    } catch (Linker.Refused bad) {
      entry = null;
      check("ok links", false, String.valueOf(bad.getMessage()));
      return;
    }
    check("ok links", entry != null, "entry is null");
  }

  static String mutate(String base, String needle, String replacement, String what) {
    if (!base.contains(needle)) {
      FAILURES.add("annotatereg fixture drift: " + what);
      return base;
    }
    return base.replace(needle, replacement);
  }

  static void refuseMutated(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("annotatereg-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "annotatereg-mut-");
    String manifest = manifestOf(jar, MODULE);
    check(
        label + " refusal is recorded",
        manifest != null && manifest.contains(needle),
        String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link(MODULE, "entry", 2, List.of("lifted", "lifted"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(
        label + " link is refused",
        rejected != null && rejected.contains(needle),
        String.valueOf(rejected));
  }

  static void negatives() throws Exception {
    String base =
        Files.readString(fixture("AnnotateRegOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutated(
        mutate(base, "\"name\":\"annotateStack#\"", "\"name\":\"annotateStackBogus#\"", "name"),
        "is not supported",
        "bogus name");
  }

  /** Runs the Spec, Ok, and negative sections. Returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      spec();
    } catch (Exception e) {
      check("spec section runs", false, String.valueOf(e));
    }
    try {
      ok();
    } catch (Exception e) {
      check("ok section runs", false, String.valueOf(e));
    }
    try {
      negatives();
    } catch (Exception e) {
      check("negatives section runs", false, String.valueOf(e));
    }
    System.out.println(
        "annotatereg-cases passed=" + passed + " failed=" + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    System.exit(run() == 0 ? 0 : 1);
  }
}
