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
 * HELLO-FFI foreign-row verdict pins, driven by {@link CompilerAbiCheck}.
 *
 * <p>One section per wired label row: the staged Ok fixture must admit,
 * lower to its exact runtime target, and link; every other conv, safety,
 * target, label, arity, and rep must refuse. Staged Ok fixtures for rows
 * that are not wired yet stay refused and are pinned as cross-label
 * negatives until their row lands.
 *
 * <p>No {@code main}: this class is not a gate entry. It runs inside the
 * already-gated {@code CompilerAbiCheck} recipe.
 */
public final class FFIAdmissionCheck {
  private FFIAdmissionCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok ffi-admission: " + name);
    } else {
      System.out.println("FAIL ffi-admission: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static Path iconvFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/iconv/" + name);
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

  static void refuseLink(
      String fixture, String module, int arity, List<String> argReps, String needle, String label)
      throws Exception {
    Map<String, byte[]> jar = compileJar(iconvFixture(fixture), "ffi-refuse-");
    String manifest = manifestOf(jar, module);
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link(module, "entry", arity, argReps, List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutated(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "IconvLocaleEncodingOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("IconvLocaleEncodingOk", "entry", 1, List.of("int"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static String mutate(String base, String needle, String replacement, String what) {
    if (!base.contains(needle)) {
      FAILURES.add("ffi-admission fixture drift: " + what);
      return base;
    }
    return base.replace(needle, replacement);
  }

  static void iconvLocaleEncoding() throws Exception {
    Map<String, byte[]> jar =
        compileJar(iconvFixture("IconvLocaleEncodingOk.jstg.json"), "ffi-locale-ok-");
    String manifest = manifestOf(jar, "IconvLocaleEncodingOk");
    check(
        "iconv-locale ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/IconvLocaleEncodingOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "iconv-locale ok lowers to LocaleIconvOwner",
        blob.contains("ghcjvm/rts/LocaleIconvOwner")
            && blob.contains("localeEncodingAddr")
            && blob.contains("()Lghcjvm/rts/Addr;"),
        "missing runtime target/descriptor");
    Object entry =
        new Linker(jar).link("IconvLocaleEncodingOk", "entry", 1, List.of("int"), List.of("lifted"));
    check("iconv-locale ok links", entry != null, "entry is null");

    refuseLink("IconvOpenOk.jstg.json", "IconvOpenOk", 2, List.of("addr", "addr"), "foreign operation hs_iconv_open", "iconv-open unwired");
    refuseLink("IconvConvertOk.jstg.json", "IconvConvertOk", 5, List.of("int64", "addr", "addr", "addr", "addr"), "foreign operation hs_iconv", "iconv-convert unwired");
    refuseLink("IconvCloseOk.jstg.json", "IconvCloseOk", 1, List.of("int64"), "foreign operation hs_iconv_close", "iconv-close unwired");
    refuseLink("IconvOpenArity.jstg.json", "IconvOpenArity", 1, List.of("addr"), "foreign operation hs_iconv_open", "iconv-open-arity");
    refuseLink("IconvConvertResult.jstg.json", "IconvConvertResult", 5, List.of("int64", "addr", "addr", "addr", "addr"), "foreign operation hs_iconv", "iconv-convert-result");

    String base =
        Files.readString(iconvFixture("IconvLocaleEncodingOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutated(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation localeEncoding",
        "iconv-locale capi conv");
    refuseMutated(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation localeEncoding",
        "iconv-locale safe safety");
    refuseMutated(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation localeEncoding",
        "iconv-locale non-function");
    refuseMutated(
        mutate(base, "\"label\":\"localeEncoding\"", "\"label\":\"localeEncodingBogus\"", "label"),
        "foreign operation localeEncodingBogus",
        "iconv-locale bogus label");
    refuseMutated(
        mutate(base, "\"result_reps\":[\"addr\"]", "\"result_reps\":[\"int32\"]", "result rep"),
        "foreign operation localeEncoding",
        "iconv-locale int32 result");
    refuseMutated(
        mutate(
            base,
            "\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}]",
            "\"args\":[]",
            "arity"),
        "foreign operation localeEncoding",
        "iconv-locale empty arity");
  }

  /** Runs every wired-row section. Returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      iconvLocaleEncoding();
    } catch (Exception e) {
      check("iconv-locale section runs", false, String.valueOf(e));
    }
    long failed = FAILURES.size();
    System.out.println("FFIAdmissionCheck: " + (failed == 0 ? "all ok" : failed + " failed"));
    return (int) failed;
  }
}
