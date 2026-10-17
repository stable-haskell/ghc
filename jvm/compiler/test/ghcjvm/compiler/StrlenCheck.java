// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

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
 * STRLEN foreign-row admit/lower/link probes.
 *
 * <p>Frozen seam (asserted exactly): foreign op label {@code strlen},
 * conv ccall, safety unsafe, target static, is_function true, JSTG args
 * {@code (addr p, void#)} (C order: pointer first, then the state
 * token), result_reps exactly {@code ["int"]}. This is the exact row
 * observed in the pinned O1 export of the cstring-length fixture (the
 * INLINE[0] unfolding of {@code GHC.Internal.CString.cstringLength#}
 * exposes the boot body's {@code c_strlen} foreign call) and in the
 * boot {@code GHC.Internal.CString} {@code c_strlen} body itself, so
 * the one row covers O0 (normal call through the linked boot body)
 * and O1 (inlined foreign op). No primop is registered for this lane:
 * the pinned {@code primops.txt.pp} has no cstringLength row.
 *
 * <p>Lowering keeps C order into {@code
 * ghcjvm.rts.CStringOps.strlen(Addr)} (descriptor {@code
 * (Lghcjvm/rts/Addr;)J}): the leased bounded NUL scan with original
 * semantics (STATIC virtual terminator, NATIVE in-span NUL required).
 * The long result rides the INT lane directly (words ride long).
 *
 * <p>Self-contained gate entry with {@code main}: the Ok fixture must
 * admit, lower to the exact runtime target, and link; safe-safety,
 * non-function target, {@code memcpy} label, dropped token arity, and
 * addr result mutations must refuse with the attributed {@code
 * foreign operation} kind. Nonzero exit on any failure.
 */
public final class StrlenCheck {
  private StrlenCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok strlen-admission: " + name);
    } else {
      System.out.println("FAIL strlen-admission: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static Path strlenFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/strlen-cstring/" + name);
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

  static void refuseMutated(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("strlen-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "strlen-mutated-");
    String manifest = manifestOf(jar, "StrlenOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("StrlenOk", "entry", 1, List.of("addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static String mutate(String base, String needle, String replacement, String what) {
    if (!base.contains(needle)) {
      FAILURES.add("strlen-admission fixture drift: " + what);
      return base;
    }
    return base.replace(needle, replacement);
  }

  static void strlenCString() throws Exception {
    Map<String, byte[]> jar =
        compileJar(strlenFixture("StrlenOk.jstg.json"), "strlen-ok-");
    String manifest = manifestOf(jar, "StrlenOk");
    check(
        "strlen ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/StrlenOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "strlen ok lowers to CStringOps.strlen",
        blob.contains("ghcjvm/rts/CStringOps")
            && blob.contains("strlen")
            && blob.contains("(Lghcjvm/rts/Addr;)J"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("StrlenOk", "entry", 1, List.of("addr"), List.of("int"));
    check("strlen ok links", entry != null, "entry is null");

    String base =
        Files.readString(strlenFixture("StrlenOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutated(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation strlen",
        "strlen safe safety");
    refuseMutated(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation strlen",
        "strlen non-function");
    refuseMutated(
        mutate(base, "\"label\":\"strlen\"", "\"label\":\"memcpy\"", "label"),
        "foreign operation memcpy",
        "strlen memcpy label");
    refuseMutated(
        mutate(
            base,
            "\"result_reps\":[\"int\"]",
            "\"result_reps\":[\"addr\"]",
            "result reps"),
        "foreign operation strlen",
        "strlen addr result");
    refuseMutated(
        mutate(
            base,
            ",{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"realWorld#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}",
            "",
            "token arity"),
        "foreign operation strlen",
        "strlen dropped token arity");
  }

  /** Runs the strlen section. Exits nonzero on any failure. */
  public static void main(String[] args) {
    try {
      strlenCString();
    } catch (Exception e) {
      check("strlen section runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("StrlenCheck: all checks passed");
    } else {
      System.out.println("StrlenCheck: " + FAILURES.size() + " failures: " + FAILURES);
      System.exit(1);
    }
  }
}
