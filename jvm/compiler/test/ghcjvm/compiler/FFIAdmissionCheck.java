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
 * <p>The thin {@code main} below reuses {@link #run()} for a focused FFI
 * regression leaf. The class still runs inside the already-gated
 * {@code CompilerAbiCheck} recipe unchanged.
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

  static Path posixFdFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/posix-fd/" + name);
  }

  static Path posixTermFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/posix-term/" + name);
  }

  static Path stdioFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/stdio-putchar/" + name);
  }

  static Path posixSignalFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/posix-signal/" + name);
  }

  static Path overflowFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/overflow/" + name);
  }

  static Path stableFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/stable/" + name);
  }

  static Path storeFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/store/" + name);
  }

  static Path termFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/term/" + name);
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

  static void iconvOpen() throws Exception {
    Map<String, byte[]> jar = compileJar(iconvFixture("IconvOpenOk.jstg.json"), "ffi-open-ok-");
    String manifest = manifestOf(jar, "IconvOpenOk");
    check(
        "iconv-open ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/IconvOpenOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "iconv-open ok lowers to IconvOps.open",
        blob.contains("ghcjvm/rts/IconvOps")
            && blob.contains("open")
            && blob.contains("(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)J"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link("IconvOpenOk", "entry", 2, List.of("addr", "addr"), List.of("lifted"));
    check("iconv-open ok links", entry != null, "entry is null");

    refuseLink("IconvOpenArity.jstg.json", "IconvOpenArity", 1, List.of("addr"), "foreign operation hs_iconv_open", "iconv-open-arity");

    String base = Files.readString(iconvFixture("IconvOpenOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutatedOpen(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation hs_iconv_open",
        "iconv-open capi conv");
    refuseMutatedOpen(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation hs_iconv_open",
        "iconv-open safe safety");
    refuseMutatedOpen(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation hs_iconv_open",
        "iconv-open non-function");
    refuseMutatedOpen(
        mutate(base, "\"label\":\"hs_iconv_open\"", "\"label\":\"hs_iconv_openBogus\"", "label"),
        "foreign operation hs_iconv_openBogus",
        "iconv-open bogus label");
    refuseMutatedOpen(
        mutate(base, "\"result_reps\":[\"int64\"]", "\"result_reps\":[\"int32\"]", "result rep"),
        "foreign operation hs_iconv_open",
        "iconv-open int32 result");
    refuseMutatedOpen(
        mutate(
            base,
            "\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"tocode\",\"ns\":\"v\",\"ord\":0}},",
            "\"args\":[",
            "arity"),
        "foreign operation hs_iconv_open",
        "iconv-open dropped tocode");
    refuseMutatedOpen(
        mutate(
            base,
            "\"name\":\"tocode\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"addr\"]",
            "\"name\":\"tocode\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int64\"]",
            "tocode lane"),
        "foreign operation hs_iconv_open",
        "iconv-open int64 tocode lane");
  }

  static void refuseMutatedOpen(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "IconvOpenOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("IconvOpenOk", "entry", 2, List.of("addr", "addr"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void iconvClose() throws Exception {
    Map<String, byte[]> jar = compileJar(iconvFixture("IconvCloseOk.jstg.json"), "ffi-close-ok-");
    String manifest = manifestOf(jar, "IconvCloseOk");
    check(
        "iconv-close ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/IconvCloseOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "iconv-close ok lowers to IconvOps.close",
        blob.contains("ghcjvm/rts/IconvOps")
            && blob.contains("close")
            && blob.contains("(J)I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link("IconvCloseOk", "entry", 1, List.of("int64"), List.of("lifted"));
    check("iconv-close ok links", entry != null, "entry is null");

    String base = Files.readString(iconvFixture("IconvCloseOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutatedClose(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation hs_iconv_close",
        "iconv-close capi conv");
    refuseMutatedClose(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation hs_iconv_close",
        "iconv-close safe safety");
    refuseMutatedClose(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation hs_iconv_close",
        "iconv-close non-function");
    refuseMutatedClose(
        mutate(base, "\"label\":\"hs_iconv_close\"", "\"label\":\"hs_iconv_closeBogus\"", "label"),
        "foreign operation hs_iconv_closeBogus",
        "iconv-close bogus label");
    refuseMutatedClose(
        mutate(base, "\"result_reps\":[\"int32\"]", "\"result_reps\":[\"int64\"]", "result rep"),
        "foreign operation hs_iconv_close",
        "iconv-close int64 result");
    refuseMutatedClose(
        mutate(
            base,
            "\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"cd\",\"ns\":\"v\",\"ord\":0}},",
            "\"args\":[",
            "arity"),
        "foreign operation hs_iconv_close",
        "iconv-close dropped cd");
    refuseMutatedClose(
        mutate(
            base,
            "\"name\":\"cd\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int64\"]",
            "\"name\":\"cd\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"addr\"]",
            "cd lane"),
        "foreign operation hs_iconv_close",
        "iconv-close addr cd lane");
  }

  static void iconvConvert() throws Exception {
    Map<String, byte[]> jar = compileJar(iconvFixture("IconvConvertOk.jstg.json"), "ffi-convert-ok-");
    String manifest = manifestOf(jar, "IconvConvertOk");
    check(
        "iconv-convert ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/IconvConvertOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "iconv-convert ok lowers to IconvOps.convert",
        blob.contains("ghcjvm/rts/IconvOps")
            && blob.contains("convert")
            && blob.contains("(JLghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)J"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link("IconvConvertOk", "entry", 5, List.of("int64", "addr", "addr", "addr", "addr"), List.of("lifted"));
    check("iconv-convert ok links", entry != null, "entry is null");

    refuseLink("IconvConvertResult.jstg.json", "IconvConvertResult", 5, List.of("int64", "addr", "addr", "addr", "addr"), "foreign operation hs_iconv", "iconv-convert-result");

    String base = Files.readString(iconvFixture("IconvConvertOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutatedConvert(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation hs_iconv",
        "iconv-convert capi conv");
    refuseMutatedConvert(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation hs_iconv",
        "iconv-convert safe safety");
    refuseMutatedConvert(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation hs_iconv",
        "iconv-convert non-function");
    refuseMutatedConvert(
        mutate(base, "\"label\":\"hs_iconv\"", "\"label\":\"hs_iconvBogus\"", "label"),
        "foreign operation hs_iconvBogus",
        "iconv-convert bogus label");
    refuseMutatedConvert(
        mutate(base, "\"result_reps\":[\"word64\"]", "\"result_reps\":[\"int32\"]", "result rep"),
        "foreign operation hs_iconv",
        "iconv-convert int32 result");
    refuseMutatedConvert(
        mutate(
            base,
            "\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"cd\",\"ns\":\"v\",\"ord\":0}},",
            "\"args\":[",
            "arity"),
        "foreign operation hs_iconv",
        "iconv-convert dropped cd");
    refuseMutatedConvert(
        mutate(
            base,
            "\"name\":\"inbuf\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"addr\"]",
            "\"name\":\"inbuf\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int64\"]",
            "inbuf lane"),
        "foreign operation hs_iconv",
        "iconv-convert int64 inbuf lane");
  }

  static void refuseMutatedConvert(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "IconvConvertOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("IconvConvertOk", "entry", 5, List.of("int64", "addr", "addr", "addr", "addr"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutatedClose(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "IconvCloseOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("IconvCloseOk", "entry", 1, List.of("int64"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void fdGetErrno() throws Exception {
    Map<String, byte[]> jar = compileJar(posixFdFixture("FdGetErrnoOk.jstg.json"), "ffi-errno-ok-");
    String manifest = manifestOf(jar, "FdGetErrnoOk");
    check(
        "fd-errno ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/FdGetErrnoOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "fd-errno ok lowers to DeviceErrno.get",
        blob.contains("ghcjvm/rts/DeviceErrno")
            && blob.contains("get")
            && blob.contains("()I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link("FdGetErrnoOk", "entry", 1, List.of("int"), List.of("lifted"));
    check("fd-errno ok links", entry != null, "entry is null");

    String base = Files.readString(posixFdFixture("FdGetErrnoOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutatedErrno(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation __hscore_get_errno",
        "fd-errno capi conv");
    refuseMutatedErrno(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation __hscore_get_errno",
        "fd-errno safe safety");
    refuseMutatedErrno(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation __hscore_get_errno",
        "fd-errno non-function");
    refuseMutatedErrno(
        mutate(base, "\"label\":\"__hscore_get_errno\"", "\"label\":\"__hscore_get_errnoBogus\"", "label"),
        "foreign operation __hscore_get_errnoBogus",
        "fd-errno bogus label");
    refuseMutatedErrno(
        mutate(base, "\"result_reps\":[\"int32\"]", "\"result_reps\":[\"int64\"]", "result rep"),
        "foreign operation __hscore_get_errno",
        "fd-errno int64 result");
    refuseMutatedErrno(
        mutate(
            base,
            "\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}]",
            "\"args\":[]",
            "arity"),
        "foreign operation __hscore_get_errno",
        "fd-errno empty arity");
  }

  static void refuseMutatedErrno(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "FdGetErrnoOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("FdGetErrnoOk", "entry", 1, List.of("int"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void fdBoundThreads() throws Exception {
    Map<String, byte[]> jar = compileJar(posixFdFixture("FdBoundThreadsOk.jstg.json"), "ffi-bound-ok-");
    String manifest = manifestOf(jar, "FdBoundThreadsOk");
    check(
        "fd-bound ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/FdBoundThreadsOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "fd-bound ok lowers to ThreadLabelOps.rtsSupportsBoundThreads",
        blob.contains("ghcjvm/rts/ThreadLabelOps")
            && blob.contains("rtsSupportsBoundThreads")
            && blob.contains("()J"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link("FdBoundThreadsOk", "entry", 1, List.of("int"), List.of("lifted"));
    check("fd-bound ok links", entry != null, "entry is null");

    Map<String, byte[]> negJar = compileJar(posixFdFixture("FdBoundThreadsResult.jstg.json"), "ffi-bound-neg-");
    String negManifest = manifestOf(negJar, "FdBoundThreadsResult");
    check(
        "fd-bound-result refusal is recorded",
        negManifest != null && negManifest.contains("foreign operation rtsSupportsBoundThreads"),
        String.valueOf(negManifest));
    String negRejected;
    try {
      new Linker(negJar).link("FdBoundThreadsResult", "entry", 1, List.of("int"), List.of("lifted"));
      negRejected = null;
    } catch (Linker.Refused bad) {
      negRejected = bad.getMessage();
    }
    check(
        "fd-bound-result link is refused",
        negRejected != null && negRejected.contains("foreign operation rtsSupportsBoundThreads"),
        String.valueOf(negRejected));

    String base = Files.readString(posixFdFixture("FdBoundThreadsOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutatedBound(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation rtsSupportsBoundThreads",
        "fd-bound capi conv");
    refuseMutatedBound(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation rtsSupportsBoundThreads",
        "fd-bound safe safety");
    refuseMutatedBound(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation rtsSupportsBoundThreads",
        "fd-bound non-function");
    refuseMutatedBound(
        mutate(base, "\"label\":\"rtsSupportsBoundThreads\"", "\"label\":\"rtsSupportsBoundThreadsBogus\"", "label"),
        "foreign operation rtsSupportsBoundThreadsBogus",
        "fd-bound bogus label");
    refuseMutatedBound(
        mutate(base, "\"result_reps\":[\"int\"]", "\"result_reps\":[\"int64\"]", "result rep"),
        "foreign operation rtsSupportsBoundThreads",
        "fd-bound int64 result");
    refuseMutatedBound(
        mutate(
            base,
            "\"scrut\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"realWorld#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}]",
            "\"scrut\":{\"args\":[]",
            "arity"),
        "foreign operation rtsSupportsBoundThreads",
        "fd-bound dropped token");
  }

  static void stdioPutchar() throws Exception {
    Map<String, byte[]> jar = compileJar(stdioFixture("PutcharStdioOk.jstg.json"), "ffi-putchar-ok-");
    String manifest = manifestOf(jar, "PutcharStdioOk");
    check(
        "stdio-putchar ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/PutcharStdioOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "stdio-putchar ok lowers to LibcStdioOps.putchar",
        blob.contains("ghcjvm/rts/LibcStdioOps")
            && blob.contains("putchar")
            && blob.contains("(J)I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link("PutcharStdioOk", "entry", 1, List.of("int8"), List.of("lifted"));
    check("stdio-putchar ok links", entry != null, "entry is null");

    Map<String, byte[]> negJar = compileJar(stdioFixture("PutcharStdioResult.jstg.json"), "ffi-putchar-neg-");
    String negManifest = manifestOf(negJar, "PutcharStdioResult");
    check(
        "stdio-putchar-result refusal is recorded",
        negManifest != null && negManifest.contains("foreign operation putchar"),
        String.valueOf(negManifest));
    String negRejected;
    try {
      new Linker(negJar).link("PutcharStdioResult", "entry", 1, List.of("int8"), List.of("lifted"));
      negRejected = null;
    } catch (Linker.Refused bad) {
      negRejected = bad.getMessage();
    }
    check(
        "stdio-putchar-result link is refused",
        negRejected != null && negRejected.contains("foreign operation putchar"),
        String.valueOf(negRejected));

    String base = Files.readString(stdioFixture("PutcharStdioOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutatedStdio(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation putchar",
        "stdio-putchar capi conv");
    refuseMutatedStdio(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation putchar",
        "stdio-putchar safe safety");
    refuseMutatedStdio(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation putchar",
        "stdio-putchar non-function");
    refuseMutatedStdio(
        mutate(base, "\"label\":\"putchar\"", "\"label\":\"putcharBogus\"", "label"),
        "foreign operation putcharBogus",
        "stdio-putchar bogus label");
    refuseMutatedStdio(
        mutate(
            base,
            "\"op\":{\"conv\":\"ccall\",\"is_function\":true,\"k\":\"foreign\",\"label\":\"putchar\",\"safety\":\"unsafe\",\"target\":\"static\"}",
            "\"op\":{\"conv\":\"ccall\",\"k\":\"foreign\",\"safety\":\"unsafe\",\"target\":\"dynamic\"}",
            "dynamic reshape"),
        "foreign operation <dynamic>",
        "stdio-putchar dynamic target");
    refuseMutatedStdio(
        mutate(base, "\"result_reps\":[\"int32\"]", "\"result_reps\":[\"int64\"]", "result rep"),
        "foreign operation putchar",
        "stdio-putchar int64 result");
    refuseMutatedStdio(
        mutate(base, "\"reps\":[\"int8\"]", "\"reps\":[\"int32\"]", "arg rep"),
        "foreign operation putchar",
        "stdio-putchar int32 arg");
    refuseMutatedStdio(
        mutate(
            base,
            "\"scrut\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"ch\",\"ns\":\"v\",\"ord\":0}},{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}]",
            "\"scrut\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}]",
            "arity"),
        "foreign operation putchar",
        "stdio-putchar dropped char");
  }

  static void refuseMutatedStdio(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "PutcharStdioOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("PutcharStdioOk", "entry", 1, List.of("int8"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void fdReadUnsafe() throws Exception {
    Map<String, byte[]> jar = compileJar(posixFdFixture("FdReadUnsafeOk.jstg.json"), "ffi-read-ok-");
    String manifest = manifestOf(jar, "FdReadUnsafeOk");
    check(
        "fd-read ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/FdReadUnsafeOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "fd-read ok lowers to PosixFdOps.read",
        blob.contains("ghcjvm/rts/PosixFdOps")
            && blob.contains("read")
            && blob.contains("(JLghcjvm/rts/Addr;J)J"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("FdReadUnsafeOk", "entry", 3, List.of("int32", "addr", "word64"), List.of("lifted"));
    check("fd-read ok links", entry != null, "entry is null");

    Map<String, byte[]> arityJar = compileJar(posixFdFixture("FdReadArity.jstg.json"), "ffi-read-arity-");
    String arityManifest = manifestOf(arityJar, "FdReadArity");
    check(
        "fd-read-arity refusal is recorded",
        arityManifest != null && arityManifest.contains("foreign operation"),
        String.valueOf(arityManifest));

    // The safe wrapper22 shape is a DISTINCT admitted row (fdReadSafe).

    String base = Files.readString(posixFdFixture("FdReadUnsafeOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "ghczuwrapperZC23ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCread";
    refuseMutatedRead(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "fd-read safe safety");
    refuseMutatedRead(
        mutate(base, "\"conv\":\"capi\"", "\"conv\":\"ccall\"", "conv"),
        "foreign operation " + label,
        "fd-read ccall conv");
    refuseMutatedRead(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "fd-read non-function");
    refuseMutatedRead(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "fd-read bogus label");
    refuseMutatedRead(
        mutate(base, "\"result_reps\":[\"int64\"]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "fd-read int result");
  }

  static void refuseMutatedSigInstall(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "SigInstallOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("SigInstallOk", "entry", 2, List.of("int32", "int32"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void sigInstall() throws Exception {
    Map<String, byte[]> jar = compileJar(posixSignalFixture("SigInstallOk.jstg.json"), "ffi-siginstall-ok-");
    String manifest = manifestOf(jar, "SigInstallOk");
    check(
        "sig-install ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/SigInstallOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "sig-install ok lowers to SignalInstallOps.installNullMask",
        blob.contains("ghcjvm/rts/SignalInstallOps")
            && blob.contains("installNullMask")
            && blob.contains("(JJLjava/lang/Object;)J")
            && !blob.contains("ghcjvm/rts/PosixSignalOps"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("SigInstallOk", "entry", 2, List.of("int32", "int32"), List.of("lifted"));
    check("sig-install ok links", entry != null, "entry is null");

    Map<String, byte[]> maskJar = compileJar(posixSignalFixture("SigInstallMask.jstg.json"), "ffi-siginstall-mask-");
    String maskManifest = manifestOf(maskJar, "SigInstallMask");
    check(
        "sig-install-mask refusal is recorded",
        maskManifest != null && maskManifest.contains("foreign operation"),
        String.valueOf(maskManifest));

    String base = Files.readString(posixSignalFixture("SigInstallOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "stg_sig_install";
    refuseMutatedSigInstall(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "sig-install safe safety");
    refuseMutatedSigInstall(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation " + label,
        "sig-install capi conv");
    refuseMutatedSigInstall(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "sig-install non-function");
    refuseMutatedSigInstall(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "sig-install bogus label");
    refuseMutatedSigInstall(
        mutate(base, "\"result_reps\":[\"int32\"]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "sig-install int result");
  }

  static void refuseMutatedReportOverflow(String mutated, String needle, String label)
      throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "ReportOverflowOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("ReportOverflowOk", "entry", 1, List.of("unlifted"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void reportOverflow() throws Exception {
    Map<String, byte[]> jar = compileJar(overflowFixture("ReportOverflowOk.jstg.json"), "ffi-overflow-ok-");
    String manifest = manifestOf(jar, "ReportOverflowOk");
    check(
        "report-overflow ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/ReportOverflowOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "report-overflow ok lowers to StackOverflowReportOps.reportOverflow",
        blob.contains("ghcjvm/rts/StackOverflowReportOps")
            && blob.contains("reportOverflow")
            && blob.contains("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)V"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("ReportOverflowOk", "entry", 1, List.of("unlifted"), List.of("int"));
    check("report-overflow ok links", entry != null, "entry is null");

    String base = Files.readString(overflowFixture("ReportOverflowOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "reportStackOverflow";
    refuseMutatedReportOverflow(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "report-overflow safe safety");
    refuseMutatedReportOverflow(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation " + label,
        "report-overflow capi conv");
    refuseMutatedReportOverflow(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "report-overflow non-function");
    refuseMutatedReportOverflow(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "report-overflow bogus label");
    refuseMutatedReportOverflow(
        mutate(base, "\"result_reps\":[]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "report-overflow int result");
  }

  static void refuseMutatedErrorBelch(String mutated, String needle, String label)
      throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "ErrorBelchOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("ErrorBelchOk", "entry", 2, List.of("addr", "addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void errorBelch() throws Exception {
    Map<String, byte[]> jar = compileJar(overflowFixture("ErrorBelchOk.jstg.json"), "ffi-belch-ok-");
    String manifest = manifestOf(jar, "ErrorBelchOk");
    check(
        "error-belch ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/ErrorBelchOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "error-belch ok lowers to ErrorBelchOps.errorBelch2",
        blob.contains("ghcjvm/rts/ErrorBelchOps")
            && blob.contains("errorBelch2")
            && blob.contains("(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("ErrorBelchOk", "entry", 2, List.of("addr", "addr"), List.of("int"));
    check("error-belch ok links", entry != null, "entry is null");

    String base = Files.readString(overflowFixture("ErrorBelchOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "errorBelch2";
    refuseMutatedErrorBelch(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "error-belch safe safety");
    refuseMutatedErrorBelch(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation " + label,
        "error-belch capi conv");
    refuseMutatedErrorBelch(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "error-belch non-function");
    refuseMutatedErrorBelch(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "error-belch bogus label");
    refuseMutatedErrorBelch(
        mutate(base, "\"result_reps\":[]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "error-belch int result");
  }

  static void refuseMutatedDebugBelch(String mutated, String needle, String label)
      throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "DebugBelchOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("DebugBelchOk", "entry", 2, List.of("addr", "addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  /**
   * INV-QUAL-007 triad for the {@code debugBelch2} trace leg (the
   * {@code OrPatStrictness} / {@code putTraceMsg} blocker): the exact
   * observed shape admits, lowers to {@code ErrorBelchOps.debugBelch2},
   * and links (regression + positive); every mutated conv, safety,
   * function-flag, label, and rep refuses at admission and at link
   * (negative, fail-closed per INV-FFI-001..003).
   */
  static void debugBelch() throws Exception {
    Map<String, byte[]> jar = compileJar(overflowFixture("DebugBelchOk.jstg.json"), "ffi-dbg-ok-");
    String manifest = manifestOf(jar, "DebugBelchOk");
    check(
        "debug-belch ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/DebugBelchOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "debug-belch ok lowers to ErrorBelchOps.debugBelch2",
        blob.contains("ghcjvm/rts/ErrorBelchOps")
            && blob.contains("debugBelch2")
            && blob.contains("(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("DebugBelchOk", "entry", 2, List.of("addr", "addr"), List.of("int"));
    check("debug-belch ok links", entry != null, "entry is null");

    String base = Files.readString(overflowFixture("DebugBelchOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "debugBelch2";
    refuseMutatedDebugBelch(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "debug-belch safe safety");
    refuseMutatedDebugBelch(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation " + label,
        "debug-belch capi conv");
    refuseMutatedDebugBelch(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "debug-belch non-function");
    refuseMutatedDebugBelch(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "debug-belch bogus label");
    refuseMutatedDebugBelch(
        mutate(base, "\"result_reps\":[]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "debug-belch int result");
  }

  static void refuseMutatedHeapOverflow(String mutated, String needle, String label)
      throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "HeapOverflowOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("HeapOverflowOk", "entry", 1, List.of("int"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void heapOverflow() throws Exception {
    Map<String, byte[]> jar = compileJar(overflowFixture("HeapOverflowOk.jstg.json"), "ffi-heap-ok-");
    String manifest = manifestOf(jar, "HeapOverflowOk");
    check(
        "heap-overflow ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/HeapOverflowOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "heap-overflow ok lowers to HeapOverflowReportOps.reportOverflow",
        blob.contains("ghcjvm/rts/HeapOverflowReportOps")
            && blob.contains("reportOverflow")
            && blob.contains("(Lghcjvm/rts/Fiber;)V"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("HeapOverflowOk", "entry", 1, List.of("int"), List.of("int"));
    check("heap-overflow ok links", entry != null, "entry is null");

    String base = Files.readString(overflowFixture("HeapOverflowOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "reportHeapOverflow";
    refuseMutatedHeapOverflow(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "heap-overflow safe safety");
    refuseMutatedHeapOverflow(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation " + label,
        "heap-overflow capi conv");
    refuseMutatedHeapOverflow(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "heap-overflow non-function");
    refuseMutatedHeapOverflow(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "heap-overflow bogus label");
    refuseMutatedHeapOverflow(
        mutate(base, "\"result_reps\":[]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "heap-overflow int result");
  }

  static void refuseMutatedShutdown(
      String module, String fixture, String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, module);
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link(module, "entry", 2, List.of("int32", "int32"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void shutdownExit() throws Exception {
    Map<String, byte[]> jar = compileJar(overflowFixture("ShutdownExitOk.jstg.json"), "ffi-exit-ok-");
    String manifest = manifestOf(jar, "ShutdownExitOk");
    check(
        "shutdown-exit ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/ShutdownExitOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "shutdown-exit ok lowers to RuntimeExitOps.shutdownAndExit",
        blob.contains("ghcjvm/rts/RuntimeExitOps")
            && blob.contains("shutdownAndExit")
            && blob.contains("(Lghcjvm/rts/Fiber;JJ)I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("ShutdownExitOk", "entry", 2, List.of("int32", "int32"), List.of("int"));
    check("shutdown-exit ok links", entry != null, "entry is null");

    String base = Files.readString(overflowFixture("ShutdownExitOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "shutdownHaskellAndExit";
    refuseMutatedShutdown("ShutdownExitOk", "ShutdownExitOk.jstg.json",
        mutate(base, "\"safety\":\"safe\"", "\"safety\":\"unsafe\"", "safety"),
        "foreign operation " + label,
        "shutdown-exit unsafe safety");
    refuseMutatedShutdown("ShutdownExitOk", "ShutdownExitOk.jstg.json",
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation " + label,
        "shutdown-exit capi conv");
    refuseMutatedShutdown("ShutdownExitOk", "ShutdownExitOk.jstg.json",
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "shutdown-exit non-function");
    refuseMutatedShutdown("ShutdownExitOk", "ShutdownExitOk.jstg.json",
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "shutdown-exit bogus label");
    refuseMutatedShutdown("ShutdownExitOk", "ShutdownExitOk.jstg.json",
        mutate(base, "\"result_reps\":[]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "shutdown-exit int result");
  }

  static void shutdownSignal() throws Exception {
    Map<String, byte[]> jar = compileJar(overflowFixture("ShutdownSignalOk.jstg.json"), "ffi-signal-ok-");
    String manifest = manifestOf(jar, "ShutdownSignalOk");
    check(
        "shutdown-signal ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/ShutdownSignalOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "shutdown-signal ok lowers to RuntimeExitOps.shutdownAndSignal",
        blob.contains("ghcjvm/rts/RuntimeExitOps")
            && blob.contains("shutdownAndSignal")
            && blob.contains("(Lghcjvm/rts/Fiber;JJ)I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("ShutdownSignalOk", "entry", 2, List.of("int32", "int32"), List.of("int"));
    check("shutdown-signal ok links", entry != null, "entry is null");

    String base = Files.readString(overflowFixture("ShutdownSignalOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "shutdownHaskellAndSignal";
    refuseMutatedShutdown("ShutdownSignalOk", "ShutdownSignalOk.jstg.json",
        mutate(base, "\"safety\":\"safe\"", "\"safety\":\"unsafe\"", "safety"),
        "foreign operation " + label,
        "shutdown-signal unsafe safety");
    refuseMutatedShutdown("ShutdownSignalOk", "ShutdownSignalOk.jstg.json",
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation " + label,
        "shutdown-signal capi conv");
    refuseMutatedShutdown("ShutdownSignalOk", "ShutdownSignalOk.jstg.json",
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "shutdown-signal non-function");
    refuseMutatedShutdown("ShutdownSignalOk", "ShutdownSignalOk.jstg.json",
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "shutdown-signal bogus label");
    refuseMutatedShutdown("ShutdownSignalOk", "ShutdownSignalOk.jstg.json",
        mutate(base, "\"result_reps\":[]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "shutdown-signal int result");
  }

  static void fdWriteUnsafe() throws Exception {
    Map<String, byte[]> jar = compileJar(posixFdFixture("FdWriteUnsafeOk.jstg.json"), "ffi-write-ok-");
    String manifest = manifestOf(jar, "FdWriteUnsafeOk");
    check(
        "fd-write ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/FdWriteUnsafeOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "fd-write ok lowers to PosixFdOps.write",
        blob.contains("ghcjvm/rts/PosixFdOps")
            && blob.contains("write"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("FdWriteUnsafeOk", "entry", 3, List.of("int32", "addr", "word64"), List.of("lifted"));
    check("fd-write ok links", entry != null, "entry is null");

    Map<String, byte[]> arityJar = compileJar(posixFdFixture("FdWriteArity.jstg.json"), "ffi-write-arity-");
    String arityManifest = manifestOf(arityJar, "FdWriteArity");
    check(
        "fd-write-arity refusal is recorded",
        arityManifest != null && arityManifest.contains("foreign operation"),
        String.valueOf(arityManifest));

    // The safe wrapper20 shape is a DISTINCT admitted row (fdWriteSafe).

    String base = Files.readString(posixFdFixture("FdWriteUnsafeOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "ghczuwrapperZC21ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite";
    refuseMutatedWrite(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "fd-write safe safety");
    refuseMutatedWrite(
        mutate(base, "\"conv\":\"capi\"", "\"conv\":\"ccall\"", "conv"),
        "foreign operation " + label,
        "fd-write ccall conv");
    refuseMutatedWrite(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "fd-write non-function");
    refuseMutatedWrite(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "fd-write bogus label");
    refuseMutatedWrite(
        mutate(base, "\"result_reps\":[\"int64\"]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "fd-write int result");
  }

  static void refuseMutatedWrite(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "FdWriteUnsafeOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("FdWriteUnsafeOk", "entry", 3, List.of("int32", "addr", "word64"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutatedRead(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "FdReadUnsafeOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("FdReadUnsafeOk", "entry", 3, List.of("int32", "addr", "word64"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void termiosFieldRows() throws Exception {
    Map<String, byte[]> jar = compileJar(termFixture("TermLflagOk.jstg.json"), "ffi-termlflag-ok-");
    String manifest = manifestOf(jar, "TermLflagOk");
    check(
        "termlflag ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/TermLflagOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "termlflag ok lowers to PosixTermOps.lflag",
        blob.contains("ghcjvm/rts/PosixTermOps")
            && blob.contains("lflag")
            && blob.contains("(Lghcjvm/rts/Addr;)J"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("TermLflagOk", "entry", 1, List.of("addr"), List.of("int"));
    check("termlflag ok links", entry != null, "entry is null");

    String base = Files.readString(termFixture("TermLflagOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "__hscore_lflag";
    refuseMutatedTermLflag(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "termlflag safe safety");
    refuseMutatedTermLflag(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation " + label,
        "termlflag capi conv");
    refuseMutatedTermLflag(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "termlflag non-function");
    refuseMutatedTermLflag(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "termlflag bogus label");
    refuseMutatedTermLflag(
        mutate(base, "\"result_reps\":[\"word64\"]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "termlflag int result");

    Map<String, byte[]> pjar = compileJar(termFixture("TermPokeLflagOk.jstg.json"), "ffi-termpoke-ok-");
    String pmanifest = manifestOf(pjar, "TermPokeLflagOk");
    check(
        "termpoke ok admits",
        pmanifest != null && !pmanifest.contains("foreign operation"),
        String.valueOf(pmanifest));
    byte[] pcode = pjar.get("hs/main/TermPokeLflagOk.class");
    String pblob = pcode == null ? "" : new String(pcode, StandardCharsets.ISO_8859_1);
    check(
        "termpoke ok lowers to PosixTermOps.pokeLflag",
        pblob.contains("ghcjvm/rts/PosixTermOps")
            && pblob.contains("pokeLflag")
            && pblob.contains("(Lghcjvm/rts/Addr;J)V"),
        "missing runtime target/descriptor");
    Object pentry = new Linker(pjar)
        .link("TermPokeLflagOk", "entry", 2, List.of("addr", "word64"), List.of("int"));
    check("termpoke ok links", pentry != null, "pentry is null");

    String pbase = Files.readString(termFixture("TermPokeLflagOk.jstg.json"), StandardCharsets.UTF_8);
    String plabel = "__hscore_poke_lflag";
    refuseMutatedTermPoke(
        mutate(pbase, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + plabel,
        "termpoke safe safety");
    refuseMutatedTermPoke(
        mutate(pbase, "\"label\":\"" + plabel + "\"", "\"label\":\"" + plabel + "Bogus\"", "label"),
        "foreign operation " + plabel + "Bogus",
        "termpoke bogus label");

    Map<String, byte[]> cjar = compileJar(termFixture("TermCcAddrOk.jstg.json"), "ffi-termcc-ok-");
    String cmanifest = manifestOf(cjar, "TermCcAddrOk");
    check(
        "termcc ok admits",
        cmanifest != null && !cmanifest.contains("foreign operation"),
        String.valueOf(cmanifest));
    byte[] ccode = cjar.get("hs/main/TermCcAddrOk.class");
    String cblob = ccode == null ? "" : new String(ccode, StandardCharsets.ISO_8859_1);
    check(
        "termcc ok lowers to PosixTermOps.ccAddr",
        cblob.contains("ghcjvm/rts/PosixTermOps")
            && cblob.contains("ccAddr")
            && cblob.contains("(Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;"),
        "missing runtime target/descriptor");
    Object centry = new Linker(cjar)
        .link("TermCcAddrOk", "entry", 1, List.of("addr"), List.of("int"));
    check("termcc ok links", centry != null, "centry is null");

    String cbase = Files.readString(termFixture("TermCcAddrOk.jstg.json"), StandardCharsets.UTF_8);
    String clabel = "__hscore_ptr_c_cc";
    refuseMutatedTermCc(
        mutate(cbase, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + clabel,
        "termcc safe safety");
    refuseMutatedTermCc(
        mutate(cbase, "\"label\":\"" + clabel + "\"", "\"label\":\"" + clabel + "Bogus\"", "label"),
        "foreign operation " + clabel + "Bogus",
        "termcc bogus label");
  }

  static void termiosConstRows() throws Exception {
    termiosConstOk("TermIcanonOk", "icanon");
    termiosConstOk("TermEchoOk", "echo");
    termiosConstOk("TermVminOk", "vmin");
    termiosConstOk("TermVtimeOk", "vtime");
    termiosConstOk("TermTcsanowOk", "tcsanow");

    String base = Files.readString(termFixture("TermIcanonOk.jstg.json"), StandardCharsets.UTF_8);
    String clabel = "__hscore_icanon";
    refuseMutatedTermConst(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + clabel,
        "termconst safe safety");
    refuseMutatedTermConst(
        mutate(base, "\"result_reps\":[\"int32\"]", "\"result_reps\":[\"int64\"]", "result rep"),
        "foreign operation " + clabel,
        "termconst int64 result");
    refuseMutatedTermConst(
        mutate(base, "\"label\":\"" + clabel + "\"", "\"label\":\"" + clabel + "Bogus\"", "label"),
        "foreign operation " + clabel + "Bogus",
        "termconst bogus label");
  }

  static void termiosConstOk(String module, String leg) throws Exception {
    Map<String, byte[]> jar = compileJar(termFixture(module + ".jstg.json"), "ffi-termconst-ok-");
    String manifest = manifestOf(jar, module);
    check(
        leg + " ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/" + module + ".class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        leg + " ok lowers to PosixTermOps." + leg,
        blob.contains("ghcjvm/rts/PosixTermOps")
            && blob.contains(leg)
            && blob.contains("()I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link(module, "entry", 1, List.of("int"), List.of("lifted"));
    check(leg + " ok links", entry != null, "entry is null");
  }

  static void refuseMutatedTermConst(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "TermIcanonOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("TermIcanonOk", "entry", 1, List.of("int"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void termiosSizeRows() throws Exception {
    termiosSizeOk("TermSizeofTermiosOk", "sizeofTermios");
    termiosSizeOk("TermSizeofStatOk", "sizeofStat");
    termiosSizeOk("TermSizeofSigsetOk", "sizeofSigset");
    termiosSizeOk("TermBufsizOk", "bufsiz");

    String base = Files.readString(termFixture("TermSizeofTermiosOk.jstg.json"), StandardCharsets.UTF_8);
    String clabel = "__hscore_sizeof_termios";
    refuseMutatedTermSize(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + clabel,
        "termsize safe safety");
    refuseMutatedTermSize(
        mutate(base, "\"label\":\"" + clabel + "\"", "\"label\":\"" + clabel + "Bogus\"", "label"),
        "foreign operation " + clabel + "Bogus",
        "termsize bogus label");
  }

  static void termiosSizeOk(String module, String leg) throws Exception {
    Map<String, byte[]> jar = compileJar(termFixture(module + ".jstg.json"), "ffi-termsize-ok-");
    String manifest = manifestOf(jar, module);
    check(
        leg + " ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/" + module + ".class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        leg + " ok lowers to PosixTermOps." + leg,
        blob.contains("ghcjvm/rts/PosixTermOps")
            && blob.contains(leg)
            && blob.contains("()J"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link(module, "entry", 1, List.of("int"), List.of("lifted"));
    check(leg + " ok links", entry != null, "entry is null");
  }

  static void refuseMutatedTermSize(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "TermSizeofTermiosOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("TermSizeofTermiosOk", "entry", 1, List.of("int"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutatedTermLflag(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "TermLflagOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("TermLflagOk", "entry", 1, List.of("addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutatedTermPoke(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "TermPokeLflagOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("TermPokeLflagOk", "entry", 2, List.of("addr", "word64"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutatedTermCc(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "TermCcAddrOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("TermCcAddrOk", "entry", 1, List.of("addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void eventManagerStore() throws Exception {
    Map<String, byte[]> jar = compileJar(storeFixture("StoreEventOk.jstg.json"), "ffi-storeevent-ok-");
    String manifest = manifestOf(jar, "StoreEventOk");
    check(
        "storeevent ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/StoreEventOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "storeevent ok lowers to EventManagerStore.getOrSetSystemEventThread",
        blob.contains("ghcjvm/rts/EventManagerStore")
            && blob.contains("getOrSetSystemEventThread")
            && blob.contains("(Ljava/lang/Object;)Ljava/lang/Object;"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("StoreEventOk", "entry", 1, List.of("addr"), List.of("int"));
    check("storeevent ok links", entry != null, "entry is null");

    String base = Files.readString(storeFixture("StoreEventOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "getOrSetSystemEventThreadEventManagerStore";
    refuseMutatedStoreEvent(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "storeevent safe safety");
    refuseMutatedStoreEvent(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation " + label,
        "storeevent capi conv");
    refuseMutatedStoreEvent(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "storeevent non-function");
    refuseMutatedStoreEvent(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "storeevent bogus label");
    refuseMutatedStoreEvent(
        mutate(base, "\"result_reps\":[\"addr\"]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "storeevent int result");

    Map<String, byte[]> tjar = compileJar(storeFixture("StoreTimerOk.jstg.json"), "ffi-storetimer-ok-");
    String tmanifest = manifestOf(tjar, "StoreTimerOk");
    check(
        "storetimer ok admits",
        tmanifest != null && !tmanifest.contains("foreign operation"),
        String.valueOf(tmanifest));
    byte[] tcode = tjar.get("hs/main/StoreTimerOk.class");
    String tblob = tcode == null ? "" : new String(tcode, StandardCharsets.ISO_8859_1);
    check(
        "storetimer ok lowers to EventManagerStore.getOrSetSystemTimerThread",
        tblob.contains("ghcjvm/rts/EventManagerStore")
            && tblob.contains("getOrSetSystemTimerThread")
            && tblob.contains("(Ljava/lang/Object;)Ljava/lang/Object;"),
        "missing runtime target/descriptor");
    Object tentry = new Linker(tjar)
        .link("StoreTimerOk", "entry", 1, List.of("addr"), List.of("int"));
    check("storetimer ok links", tentry != null, "tentry is null");

    String tbase = Files.readString(storeFixture("StoreTimerOk.jstg.json"), StandardCharsets.UTF_8);
    String tlabel = "getOrSetSystemTimerThreadEventManagerStore";
    refuseMutatedStoreTimer(
        mutate(tbase, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + tlabel,
        "storetimer safe safety");
    refuseMutatedStoreTimer(
        mutate(tbase, "\"label\":\"" + tlabel + "\"", "\"label\":\"" + tlabel + "Bogus\"", "label"),
        "foreign operation " + tlabel + "Bogus",
        "storetimer bogus label");

    Map<String, byte[]> sjar = compileJar(storeFixture("StoreSignalOk.jstg.json"), "ffi-storesignal-ok-");
    String smanifest = manifestOf(sjar, "StoreSignalOk");
    check(
        "storesignal ok admits",
        smanifest != null && !smanifest.contains("foreign operation"),
        String.valueOf(smanifest));
    byte[] scode = sjar.get("hs/main/StoreSignalOk.class");
    String sblob = scode == null ? "" : new String(scode, StandardCharsets.ISO_8859_1);
    check(
        "storesignal ok lowers to EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore",
        sblob.contains("ghcjvm/rts/EventManagerStore")
            && sblob.contains("getOrSetGHCConcSignalSignalHandlerStore")
            && sblob.contains("(Ljava/lang/Object;)Ljava/lang/Object;"),
        "missing runtime target/descriptor");
    Object sentry = new Linker(sjar)
        .link("StoreSignalOk", "entry", 1, List.of("addr"), List.of("int"));
    check("storesignal ok links", sentry != null, "sentry is null");

    String sbase = Files.readString(storeFixture("StoreSignalOk.jstg.json"), StandardCharsets.UTF_8);
    String slabel = "getOrSetGHCConcSignalSignalHandlerStore";
    refuseMutatedStoreSignal(
        mutate(sbase, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + slabel,
        "storesignal safe safety");
    refuseMutatedStoreSignal(
        mutate(sbase, "\"label\":\"" + slabel + "\"", "\"label\":\"" + slabel + "Bogus\"", "label"),
        "foreign operation " + slabel + "Bogus",
        "storesignal bogus label");
  }

  static void ioManagerThreadStore() throws Exception {
    Map<String, byte[]> jar = compileJar(storeFixture("StoreEventIoOk.jstg.json"), "ffi-storeeventio-ok-");
    String manifest = manifestOf(jar, "StoreEventIoOk");
    check(
        "storeeventio ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/StoreEventIoOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "storeeventio ok lowers to IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore",
        blob.contains("ghcjvm/rts/IOManagerThreadStore")
            && blob.contains("getOrSetSystemEventThreadIOManagerThreadStore")
            && blob.contains("(Ljava/lang/Object;)Ljava/lang/Object;"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("StoreEventIoOk", "entry", 1, List.of("addr"), List.of("int"));
    check("storeeventio ok links", entry != null, "entry is null");

    String base = Files.readString(storeFixture("StoreEventIoOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "getOrSetSystemEventThreadIOManagerThreadStore";
    refuseMutatedStoreEventIo(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "storeeventio safe safety");
    refuseMutatedStoreEventIo(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "storeeventio bogus label");

    Map<String, byte[]> tjar = compileJar(storeFixture("StoreTimerIoOk.jstg.json"), "ffi-storetimerio-ok-");
    String tmanifest = manifestOf(tjar, "StoreTimerIoOk");
    check(
        "storetimerio ok admits",
        tmanifest != null && !tmanifest.contains("foreign operation"),
        String.valueOf(tmanifest));
    byte[] tcode = tjar.get("hs/main/StoreTimerIoOk.class");
    String tblob = tcode == null ? "" : new String(tcode, StandardCharsets.ISO_8859_1);
    check(
        "storetimerio ok lowers to IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore",
        tblob.contains("ghcjvm/rts/IOManagerThreadStore")
            && tblob.contains("getOrSetSystemTimerThreadIOManagerThreadStore")
            && tblob.contains("(Ljava/lang/Object;)Ljava/lang/Object;"),
        "missing runtime target/descriptor");
    Object tentry = new Linker(tjar)
        .link("StoreTimerIoOk", "entry", 1, List.of("addr"), List.of("int"));
    check("storetimerio ok links", tentry != null, "tentry is null");

    String tbase = Files.readString(storeFixture("StoreTimerIoOk.jstg.json"), StandardCharsets.UTF_8);
    String tlabel = "getOrSetSystemTimerThreadIOManagerThreadStore";
    refuseMutatedStoreTimerIo(
        mutate(tbase, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + tlabel,
        "storetimerio safe safety");
    refuseMutatedStoreTimerIo(
        mutate(tbase, "\"label\":\"" + tlabel + "\"", "\"label\":\"" + tlabel + "Bogus\"", "label"),
        "foreign operation " + tlabel + "Bogus",
        "storetimerio bogus label");
  }

  static void refuseMutatedStoreEvent(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "StoreEventOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("StoreEventOk", "entry", 1, List.of("addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutatedStoreTimer(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "StoreTimerOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("StoreTimerOk", "entry", 1, List.of("addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutatedStoreSignal(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "StoreSignalOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("StoreSignalOk", "entry", 1, List.of("addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutatedStoreEventIo(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "StoreEventIoOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("StoreEventIoOk", "entry", 1, List.of("addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutatedStoreTimerIo(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "StoreTimerIoOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("StoreTimerIoOk", "entry", 1, List.of("addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void hsFreeStablePtr() throws Exception {
    Map<String, byte[]> jar = compileJar(stableFixture("StableFreeOk.jstg.json"), "ffi-stablefree-ok-");
    String manifest = manifestOf(jar, "StableFreeOk");
    check(
        "stablefree ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/StableFreeOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "stablefree ok lowers to StablePtrOps.free",
        blob.contains("ghcjvm/rts/StablePtrOps")
            && blob.contains("free")
            && blob.contains("(Ljava/lang/Object;)V"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("StableFreeOk", "entry", 1, List.of("addr"), List.of("int"));
    check("stablefree ok links", entry != null, "entry is null");

    String base = Files.readString(stableFixture("StableFreeOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "hs_free_stable_ptr";
    refuseMutatedStableFree(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation " + label,
        "stablefree safe safety");
    refuseMutatedStableFree(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation " + label,
        "stablefree capi conv");
    refuseMutatedStableFree(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "stablefree non-function");
    refuseMutatedStableFree(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "stablefree bogus label");
    refuseMutatedStableFree(
        mutate(base, "\"result_reps\":[]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "stablefree int result");
  }

  static void refuseMutatedStableFree(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "StableFreeOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("StableFreeOk", "entry", 1, List.of("addr"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void fdReadSafe() throws Exception {
    Map<String, byte[]> jar = compileJar(posixFdFixture("FdReadSafeOk.jstg.json"), "ffi-read-safe-");
    String manifest = manifestOf(jar, "FdReadSafeOk");
    check(
        "fd-read-safe ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/FdReadSafeOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "fd-read-safe ok lowers to SafeIoOps.readSafe",
        blob.contains("ghcjvm/rts/SafeIoOps")
            && blob.contains("readSafe")
            && blob.contains("(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;J)I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("FdReadSafeOk", "entry", 3, List.of("int32", "addr", "word64"), List.of("lifted"));
    check("fd-read-safe ok links", entry != null, "entry is null");

    String base = Files.readString(posixFdFixture("FdReadSafeOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "ghczuwrapperZC22ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCread";
    refuseMutatedReadSafe(
        mutate(base, "\"safety\":\"safe\"", "\"safety\":\"unsafe\"", "safety"),
        "foreign operation " + label,
        "fd-read-safe unsafe safety");
    refuseMutatedReadSafe(
        mutate(base, "\"conv\":\"capi\"", "\"conv\":\"ccall\"", "conv"),
        "foreign operation " + label,
        "fd-read-safe ccall conv");
    refuseMutatedReadSafe(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "fd-read-safe non-function");
    refuseMutatedReadSafe(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "fd-read-safe bogus label");
    refuseMutatedReadSafe(
        mutate(base, "\"result_reps\":[\"int64\"]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "fd-read-safe int result");
  }

  static void refuseMutatedReadSafe(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "FdReadSafeOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("FdReadSafeOk", "entry", 3, List.of("int32", "addr", "word64"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void fdWriteSafe() throws Exception {
    Map<String, byte[]> jar = compileJar(posixFdFixture("FdWriteSafeOk.jstg.json"), "ffi-write-safe-");
    String manifest = manifestOf(jar, "FdWriteSafeOk");
    check(
        "fd-write-safe ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/FdWriteSafeOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "fd-write-safe ok lowers to SafeIoOps.writeSafe",
        blob.contains("ghcjvm/rts/SafeIoOps")
            && blob.contains("writeSafe")
            && blob.contains("(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;J)I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("FdWriteSafeOk", "entry", 3, List.of("int32", "addr", "word64"), List.of("lifted"));
    check("fd-write-safe ok links", entry != null, "entry is null");

    String base = Files.readString(posixFdFixture("FdWriteSafeOk.jstg.json"), StandardCharsets.UTF_8);
    String label = "ghczuwrapperZC20ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite";
    refuseMutatedWriteSafe(
        mutate(base, "\"safety\":\"safe\"", "\"safety\":\"unsafe\"", "safety"),
        "foreign operation " + label,
        "fd-write-safe unsafe safety");
    refuseMutatedWriteSafe(
        mutate(base, "\"conv\":\"capi\"", "\"conv\":\"ccall\"", "conv"),
        "foreign operation " + label,
        "fd-write-safe ccall conv");
    refuseMutatedWriteSafe(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation " + label,
        "fd-write-safe non-function");
    refuseMutatedWriteSafe(
        mutate(base, "\"label\":\"" + label + "\"", "\"label\":\"" + label + "Bogus\"", "label"),
        "foreign operation " + label + "Bogus",
        "fd-write-safe bogus label");
    refuseMutatedWriteSafe(
        mutate(base, "\"result_reps\":[\"int64\"]", "\"result_reps\":[\"int\"]", "result rep"),
        "foreign operation " + label,
        "fd-write-safe int result");
  }

  static void refuseMutatedWriteSafe(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "FdWriteSafeOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("FdWriteSafeOk", "entry", 3, List.of("int32", "addr", "word64"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void fdReadyUnsafe() throws Exception {
    Map<String, byte[]> jar = compileJar(posixFdFixture("FdReadyUnsafeOk.jstg.json"), "ffi-ready-ok-");
    String manifest = manifestOf(jar, "FdReadyUnsafeOk");
    check(
        "fd-ready-unsafe ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/FdReadyUnsafeOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "fd-ready-unsafe ok lowers to FdWaitOps.pollReady",
        blob.contains("ghcjvm/rts/FdWaitOps")
            && blob.contains("pollReady")
            && blob.contains("(JJJ)I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link("FdReadyUnsafeOk", "entry", 4,
        List.of("int32", "word8", "int64", "word8"), List.of("lifted"));
    check("fd-ready-unsafe ok links", entry != null, "entry is null");

    String base = Files.readString(posixFdFixture("FdReadyUnsafeOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutatedReady(
        mutate(base, "\"result_reps\":[\"int32\"]", "\"result_reps\":[\"int64\"]", "result rep"),
        "foreign operation fdReady",
        "fd-ready-unsafe int64 result");
    refuseMutatedReady(
        mutate(base, "\"label\":\"fdReady\"", "\"label\":\"fdReadyBogus\"", "label"),
        "foreign operation fdReadyBogus",
        "fd-ready-unsafe bogus label");
    refuseMutatedReady(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation fdReady",
        "fd-ready-unsafe non-function");
    refuseMutatedReady(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation fdReady",
        "fd-ready-unsafe capi conv");
  }

  static void fdReadySafe() throws Exception {
    Map<String, byte[]> jar = compileJar(posixFdFixture("FdReadySafeOk.jstg.json"), "ffi-ready-safe-");
    String manifest = manifestOf(jar, "FdReadySafeOk");
    check(
        "fd-ready-safe ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/FdReadySafeOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "fd-ready-safe ok lowers to FdWaitOps.fdReadySafe",
        blob.contains("ghcjvm/rts/FdWaitOps")
            && blob.contains("fdReadySafe")
            && blob.contains("(Lghcjvm/rts/Fiber;JJJ)I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link("FdReadySafeOk", "entry", 4,
        List.of("int32", "word8", "int64", "word8"), List.of("lifted"));
    check("fd-ready-safe ok links", entry != null, "entry is null");

    String base = Files.readString(posixFdFixture("FdReadySafeOk.jstg.json"), StandardCharsets.UTF_8);
    // Safety flip on the safe shape yields the unsafe shape, which
    // the unsafe leg legitimately admits: assert admission WITHOUT
    // refusal (documents no silent substitution in either direction).
    String flipped = mutate(base, "\"safety\":\"safe\"", "\"safety\":\"unsafe\"", "safety");
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, flipped, StandardCharsets.UTF_8);
    Map<String, byte[]> flipJar = compileJar(tmp, "ffi-mutated-");
    String flipManifest = manifestOf(flipJar, "FdReadySafeOk");
    check(
        "fd-ready safe-to-unsafe flip routes to unsafe leg",
        flipManifest != null && !flipManifest.contains("foreign operation"),
        String.valueOf(flipManifest));
    refuseMutatedReady(
        mutate(base, "\"result_reps\":[\"int32\"]", "\"result_reps\":[\"word32\"]", "result rep"),
        "foreign operation fdReady",
        "fd-ready-safe word32 result");
    refuseMutatedReady(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation fdReady",
        "fd-ready-safe capi conv");
  }

  static void refuseMutatedReady(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String module = mutated.contains("FdReadySafeOk") ? "FdReadySafeOk" : "FdReadyUnsafeOk";
    String manifest = manifestOf(jar, module);
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link(module, "entry", 4,
          List.of("int32", "word8", "int64", "word8"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void refuseMutatedBound(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "FdBoundThreadsOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("FdBoundThreadsOk", "entry", 1, List.of("int"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void fdStrerror() throws Exception {
    Map<String, byte[]> jar = compileJar(posixFdFixture("FdStrerrorOk.jstg.json"), "ffi-strerror-ok-");
    String manifest = manifestOf(jar, "FdStrerrorOk");
    check(
        "fd-strerror ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/FdStrerrorOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "fd-strerror ok lowers to StrerrorOps.request",
        blob.contains("ghcjvm/rts/StrerrorOps")
            && blob.contains("request")
            && blob.contains("(Lghcjvm/rts/Fiber;ILghcjvm/rts/Addr;J)I"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link("FdStrerrorOk", "entry", 2, List.of("int32", "addr"), List.of("lifted"));
    check("fd-strerror ok links", entry != null, "entry is null");

    String base = Files.readString(posixFdFixture("FdStrerrorOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutatedStrerror(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation base_strerror_r",
        "fd-strerror capi conv");
    refuseMutatedStrerror(
        mutate(base, "\"safety\":\"safe\"", "\"safety\":\"unsafe\"", "safety"),
        "foreign operation base_strerror_r",
        "fd-strerror unsafe safety");
    refuseMutatedStrerror(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation base_strerror_r",
        "fd-strerror non-function");
    refuseMutatedStrerror(
        mutate(base, "\"label\":\"base_strerror_r\"", "\"label\":\"base_strerror_rBogus\"", "label"),
        "foreign operation base_strerror_rBogus",
        "fd-strerror bogus label");
    refuseMutatedStrerror(
        mutate(base, "\"result_reps\":[\"int32\"]", "\"result_reps\":[\"int64\"]", "result rep"),
        "foreign operation base_strerror_r",
        "fd-strerror int64 result");
    refuseMutatedStrerror(
        mutate(
            base,
            ",{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}",
            "",
            "arity"),
        "foreign operation base_strerror_r",
        "fd-strerror missing token");
    refuseMutatedStrerror(
        mutate(base, "\"value\":\"512\"", "\"value\":\"511\"", "literal"),
        "foreign operation base_strerror_r",
        "fd-strerror 511 literal");
    refuseMutatedStrerror(
        mutate(
            base,
            "\"name\":\"err\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int32\"]",
            "\"name\":\"err\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int64\"]",
            "errno rep"),
        "foreign operation base_strerror_r",
        "fd-strerror int64 errno");
  }

  static void refuseMutatedStrerror(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("ffi-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "ffi-mutated-");
    String manifest = manifestOf(jar, "FdStrerrorOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("FdStrerrorOk", "entry", 2, List.of("int32", "addr"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static Map<String, byte[]> compileDocText(String content, String prefix) throws Exception {
    Path tmp = Files.createTempFile(prefix, ".jstg.json");
    Files.writeString(tmp, content, StandardCharsets.UTF_8);
    return compileJar(tmp, prefix);
  }

  /**
   * Normalizes the 12 {@code ffi-a-fixture} documents in {@code fixtures/posix-fd/} in memory while
   * keeping their on-disk bytes untouched (their raw on-disk state is pinned in {@code
   * tests/primops/s2b_golden.json}). Every replacement routes through {@link #mutate} so fixture
   * drift is recorded in {@link #FAILURES}.
   */
  static String posixFdNormalized(String file) throws Exception {
    String raw = Files.readString(posixFdFixture(file), StandardCharsets.UTF_8).stripTrailing();
    String argRepNeedle =
        raw.contains("\"arg_reps\":[\"int64\"]")
            ? "\"arg_reps\":[\"int64\"]"
            : "\"arg_reps\":[\"int32\"]";
    String norm = mutate(raw, argRepNeedle, "\"arg_reps\":[]", file + " MkSolo# arg_reps");
    norm =
        mutate(
            norm,
            "\"constructors\":[]",
            "\"constructors\":[{\"id\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\","
                + "\"name\":\"MkSolo#\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"rep_arity\":1,"
                + "\"tag\":1,\"tycon\":{\"entity\":\"tycon\",\"module\":\"GHC.Internal.Types\","
                + "\"name\":\"Solo#\",\"ns\":\"t\",\"unit\":\"ghc-internal\"},\"unboxed\":\"tuple\"}]",
            file + " MkSolo# constructor");
    if (file.startsWith("FdSeek")) {
      norm =
          mutate(
              norm,
              "\"rhs\":{\"args\":[],\"body\"",
              "\"rhs\":{\"args\":[{\"id\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0},"
                  + "\"reps\":[\"int\"]}],\"body\"",
              file + " seek entry arg");
    }
    return norm;
  }

  static void posixFdOk(
      String file, String module, String tag, String owner, String method, String descriptor,
      int arity, List<String> argReps) {
    try {
      Map<String, byte[]> jar = compileDocText(posixFdNormalized(file), "ffi-fdok-");
      String manifest = manifestOf(jar, module);
      check(
          tag + " ok admits",
          manifest != null && !manifest.contains("foreign operation"),
          String.valueOf(manifest));
      byte[] code = jar.get("hs/main/" + module + ".class");
      String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
      check(
          tag + " ok lowers to " + method,
          blob.contains(owner) && blob.contains(method) && blob.contains(descriptor),
          "missing runtime target/method/descriptor");
      Object entry = new Linker(jar).link(module, "entry", arity, argReps, List.of("lifted"));
      check(tag + " ok links", entry != null, "entry is null");
    } catch (Exception e) {
      check(tag + " ok leg runs", false, String.valueOf(e));
    }
  }

  static void posixFdRefused(
      String file, String module, String tag, String needle, int arity, List<String> argReps) {
    try {
      Map<String, byte[]> jar = compileDocText(posixFdNormalized(file), "ffi-fdneg-");
      String manifest = manifestOf(jar, module);
      check(
          tag + " refusal is recorded",
          manifest != null && manifest.contains(needle),
          String.valueOf(manifest));
      String rejected;
      try {
        new Linker(jar).link(module, "entry", arity, argReps, List.of("lifted"));
        rejected = null;
      } catch (Linker.Refused bad) {
        rejected = bad.getMessage();
      }
      check(
          tag + " link is refused",
          rejected != null && rejected.contains(needle),
          String.valueOf(rejected));
    } catch (Exception e) {
      check(tag + " refusal leg runs", false, String.valueOf(e));
    }
  }

  static String posixTermBase(String file) throws Exception {
    return Files.readString(posixTermFixture(file), StandardCharsets.UTF_8);
  }

  static void posixTermJarOk(
      Map<String, byte[]> jar, String module, String tag,
      String owner, String method, String descriptor) {
    try {
      String manifest = manifestOf(jar, module);
      check(
          tag + " ok admits",
          manifest != null && !manifest.contains("foreign operation"),
          String.valueOf(manifest));
      byte[] code = jar.get("hs/main/" + module + ".class");
      String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
      check(
          tag + " ok lowers to " + method,
          blob.contains(owner) && blob.contains(method) && blob.contains(descriptor),
          "missing runtime target/method/descriptor");
      Object entry = new Linker(jar).link(module, "entry", 1, List.of("int"), List.of("int"));
      check(tag + " ok links", entry != null, "entry is null");
    } catch (Exception e) {
      check(tag + " ok leg runs", false, String.valueOf(e));
    }
  }

  static void posixTermOk(
      String file, String module, String tag, String owner, String method, String descriptor) {
    try {
      posixTermJarOk(
          compileJar(posixTermFixture(file), "ffi-termok-"), module, tag, owner, method, descriptor);
    } catch (Exception e) {
      check(tag + " ok leg runs", false, String.valueOf(e));
    }
  }

  static void posixTermRefused(String file, String module, String tag, String needle) {
    try {
      Map<String, byte[]> jar = compileJar(posixTermFixture(file), "ffi-termneg-");
      String manifest = manifestOf(jar, module);
      check(
          tag + " refusal is recorded",
          manifest != null && manifest.contains(needle),
          String.valueOf(manifest));
      String rejected;
      try {
        new Linker(jar).link(module, "entry", 1, List.of("int"), List.of("int"));
        rejected = null;
      } catch (Linker.Refused bad) {
        rejected = bad.getMessage();
      }
      check(
          tag + " link is refused",
          rejected != null && rejected.contains(needle),
          String.valueOf(rejected));
    } catch (Exception e) {
      check(tag + " refusal leg runs", false, String.valueOf(e));
    }
  }

  static void posixTermSynthOk(
      String docText, String module, String tag, String owner, String method, String descriptor) {
    try {
      posixTermJarOk(
          compileDocText(docText, "ffi-synth-ok-"), module, tag, owner, method, descriptor);
    } catch (Exception e) {
      check(tag + " synth ok leg runs", false, String.valueOf(e));
    }
  }

  static void posixTermSynthRefused(String docText, String module, String tag, String needle) {
    try {
      Map<String, byte[]> jar = compileDocText(docText, "ffi-synth-neg-");
      String manifest = manifestOf(jar, module);
      check(
          tag + " refusal is recorded",
          manifest != null && manifest.contains(needle),
          String.valueOf(manifest));
      String rejected;
      try {
        new Linker(jar).link(module, "entry", 1, List.of("int"), List.of("int"));
        rejected = null;
      } catch (Linker.Refused bad) {
        rejected = bad.getMessage();
      }
      check(
          tag + " link is refused",
          rejected != null && rejected.contains(needle),
          String.valueOf(rejected));
    } catch (Exception e) {
      check(tag + " synth refusal leg runs", false, String.valueOf(e));
    }
  }

  static final String SIGPROCMASK_LABEL =
      "ghczuwrapperZC11ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCsigprocmask";
  static final String TCSETATTR_LABEL =
      "ghczuwrapperZC9ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcsetattr";
  static final String S_ISREG_LABEL =
      "ghczuwrapperZC8ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISREG";
  static final String S_ISDIR_LABEL =
      "ghczuwrapperZC5ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISDIR";
  static final String S_ISCHR_LABEL =
      "ghczuwrapperZC7ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISCHR";
  static final String S_ISBLK_LABEL =
      "ghczuwrapperZC6ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISBLK";
  static final String S_ISFIFO_LABEL =
      "ghczuwrapperZC4ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISFIFO";
  static final String S_ISSOCK_LABEL =
      "ghczuwrapperZC3ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISSOCK";

  static void posixTermSection() throws Exception {
    posixTermOk(
        "TermFstatOk.jstg.json", "TermFstatOk", "term-fstat",
        "ghcjvm/rts/PosixTermOps", "fstat", "(JLghcjvm/rts/Addr;)I");
    posixTermOk(
        "TermStModeOk.jstg.json", "TermStModeOk", "term-stmode",
        "ghcjvm/rts/PosixTermOps", "statMode", "(Lghcjvm/rts/Addr;)I");
    posixTermOk(
        "TermStSizeOk.jstg.json", "TermStSizeOk", "term-stsize",
        "ghcjvm/rts/PosixTermOps", "statSize", "(Lghcjvm/rts/Addr;)J");
    posixTermOk(
        "TermLflagOk.jstg.json", "TermLflagOk", "term-lflag",
        "ghcjvm/rts/PosixTermOps", "lflag", "(Lghcjvm/rts/Addr;)J");
    posixTermOk(
        "TermPokeLflagOk.jstg.json", "TermPokeLflagOk", "term-pokelflag",
        "ghcjvm/rts/PosixTermOps", "pokeLflag", "(Lghcjvm/rts/Addr;J)V");
    posixTermOk(
        "TermPtrCCOk.jstg.json", "TermPtrCCOk", "term-ptrcc",
        "ghcjvm/rts/PosixTermOps", "ccAddr", "(Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;");
    posixTermOk(
        "TermTcgetattrOk.jstg.json", "TermTcgetattrOk", "term-tcgetattr",
        "ghcjvm/rts/PosixTermOps", "tcgetattr", "(JLghcjvm/rts/Addr;)I");
    posixTermOk(
        "TermSigemptysetOk.jstg.json", "TermSigemptysetOk", "term-sigemptyset",
        "ghcjvm/rts/PosixTermOps", "sigemptyset", "(Lghcjvm/rts/Addr;)I");
    posixTermOk(
        "TermSigaddsetOk.jstg.json", "TermSigaddsetOk", "term-sigaddset",
        "ghcjvm/rts/PosixTermOps", "sigaddset", "(Lghcjvm/rts/Addr;J)I");
    posixTermOk(
        "TermSigprocmaskOk.jstg.json", "TermSigprocmaskOk", "term-sigprocmask",
        "ghcjvm/rts/PosixTermOps", "sigprocmask", "(JLghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I");
    posixTermOk(
        "TermSigprocmaskNullOk.jstg.json", "TermSigprocmaskNullOk", "term-sigprocmask-null",
        "ghcjvm/rts/PosixTermOps", "sigprocmask", "(JLghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I");
    // The SigBlock/Sigttou/SizeofStat/SizeofTermios/SIsreg shape fixtures
    // carry exactly the admitted const/size/mode-test shapes, so they wire
    // as positive legs for those remaining admitted rows.
    posixTermOk(
        "TermSigBlockShape.jstg.json", "TermSigBlockShape", "term-sigblock",
        "ghcjvm/rts/PosixTermOps", "sigBlock", "()I");
    posixTermOk(
        "TermSigttouShape.jstg.json", "TermSigttouShape", "term-sigttou",
        "ghcjvm/rts/PosixTermOps", "sigttou", "()I");
    posixTermOk(
        "TermSizeofStatShape.jstg.json", "TermSizeofStatShape", "term-sizeofstat",
        "ghcjvm/rts/PosixTermOps", "sizeofStat", "()J");
    posixTermOk(
        "TermSizeofTermiosShape.jstg.json", "TermSizeofTermiosShape", "term-sizeoftermios",
        "ghcjvm/rts/PosixTermOps", "sizeofTermios", "()J");
    posixTermOk(
        "TermSIsregShape.jstg.json", "TermSIsregShape", "term-sisreg",
        "ghcjvm/rts/PosixStatFieldsOps", "sIsReg", "(J)I");

    posixTermRefused(
        "TermBogusLabel.jstg.json", "TermBogusLabel", "term-bogus",
        "foreign operation __hscore_no_such_posix");
    posixTermRefused(
        "TermFstatArity.jstg.json", "TermFstatArity", "term-fstat-arity",
        "foreign operation __hscore_fstat");
    posixTermRefused(
        "TermFstatResult.jstg.json", "TermFstatResult", "term-fstat-result",
        "foreign operation __hscore_fstat");
    posixTermRefused(
        "TermStModeRep.jstg.json", "TermStModeRep", "term-stmode-rep",
        "foreign operation __hscore_st_mode");
    posixTermRefused(
        "TermLflagCapi.jstg.json", "TermLflagCapi", "term-lflag-capi",
        "foreign operation __hscore_lflag");
    posixTermRefused(
        "TermLflagSafe.jstg.json", "TermLflagSafe", "term-lflag-safe",
        "foreign operation __hscore_lflag");
    posixTermRefused(
        "TermTcgetattrCcall.jstg.json", "TermTcgetattrCcall", "term-tcgetattr-ccall",
        "foreign operation "
            + "ghczuwrapperZC10ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcgetattr");
    posixTermRefused(
        "TermSigaddsetDynamic.jstg.json", "TermSigaddsetDynamic", "term-sigaddset-dynamic",
        "foreign operation <dynamic>");
    posixTermRefused(
        "TermSigprocmaskSafe.jstg.json", "TermSigprocmaskSafe", "term-sigprocmask-safe",
        "foreign operation " + SIGPROCMASK_LABEL);

    posixTermRemainingRows();
  }

  static void posixTermRemainingRows() throws Exception {
    // __hscore_sig_setmask: same nullary const shape as the sig_block fixture.
    String sigsetmask = mutate(
        posixTermBase("TermSigBlockShape.jstg.json"),
        "\"label\":\"__hscore_sig_block\"", "\"label\":\"__hscore_sig_setmask\"", "sigsetmask label");
    posixTermSynthOk(
        sigsetmask, "TermSigBlockShape", "term-sigsetmask",
        "ghcjvm/rts/PosixTermOps", "sigSetmask", "()I");
    posixTermSynthRefused(
        mutate(sigsetmask, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "sigsetmask safety"),
        "TermSigBlockShape", "term-sigsetmask safe safety",
        "foreign operation __hscore_sig_setmask");

    // __hscore_st_dev: same struct shape as st_size, int32 result.
    String stdev = mutate(
        posixTermBase("TermStSizeOk.jstg.json"),
        "\"label\":\"__hscore_st_size\"", "\"label\":\"__hscore_st_dev\"", "stdev label");
    stdev = mutate(stdev, "\"int64\"", "\"int32\"", "stdev rep");
    posixTermSynthOk(
        stdev, "TermStSizeOk", "term-stdev",
        "ghcjvm/rts/PosixStatFieldsOps", "statDevice", "(Lghcjvm/rts/Addr;)J");
    posixTermSynthRefused(
        mutate(stdev, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "stdev safety"),
        "TermStSizeOk", "term-stdev safe safety", "foreign operation __hscore_st_dev");

    // __hscore_st_ino: same struct shape as st_size, word64 result.
    String stino = mutate(
        posixTermBase("TermStSizeOk.jstg.json"),
        "\"label\":\"__hscore_st_size\"", "\"label\":\"__hscore_st_ino\"", "stino label");
    stino = mutate(stino, "\"int64\"", "\"word64\"", "stino rep");
    posixTermSynthOk(
        stino, "TermStSizeOk", "term-stino",
        "ghcjvm/rts/PosixStatFieldsOps", "statInode", "(Lghcjvm/rts/Addr;)J");
    posixTermSynthRefused(
        mutate(stino, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "stino safety"),
        "TermStSizeOk", "term-stino safe safety", "foreign operation __hscore_st_ino");

    // S_ISDIR / S_ISCHR / S_ISBLK / S_ISFIFO / S_ISSOCK: same
    // literal-mode shape as the S_ISREG fixture.
    String sisregBase = posixTermBase("TermSIsregShape.jstg.json");
    posixTermModeTest(sisregBase, S_ISREG_LABEL, S_ISDIR_LABEL, "term-sisdir", "sIsDir");
    posixTermModeTest(sisregBase, S_ISREG_LABEL, S_ISCHR_LABEL, "term-sischr", "sIsChr");
    posixTermModeTest(sisregBase, S_ISREG_LABEL, S_ISBLK_LABEL, "term-sisblk", "sIsBlk");
    posixTermModeTest(sisregBase, S_ISREG_LABEL, S_ISFIFO_LABEL, "term-sisfifo", "sIsFifo");
    posixTermModeTest(sisregBase, S_ISREG_LABEL, S_ISSOCK_LABEL, "term-sissock", "sIsSock");

    // tcsetattr wrapper: same shape as sigprocmask with a literal action lane.
    String tcsetattr = mutate(
        posixTermBase("TermSigprocmaskOk.jstg.json"),
        "\"label\":\"" + SIGPROCMASK_LABEL + "\"", "\"label\":\"" + TCSETATTR_LABEL + "\"",
        "tcsetattr label");
    tcsetattr = mutate(
        tcsetattr,
        "{\"var\":{\"entity\":\"binding\",\"name\":\"g\",\"ns\":\"v\",\"ord\":0}}",
        "{\"lit\":{\"l\":\"number\",\"type\":\"int32\",\"value\":\"0\"}}",
        "tcsetattr action");
    posixTermSynthOk(
        tcsetattr, "TermSigprocmaskOk", "term-tcsetattr",
        "ghcjvm/rts/PosixTermOps", "tcsetattr", "(JJLghcjvm/rts/Addr;)I");
    posixTermSynthRefused(
        mutate(tcsetattr, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "tcsetattr safety"),
        "TermSigprocmaskOk", "term-tcsetattr safe safety", "foreign operation " + TCSETATTR_LABEL);

    // __hscore_get_saved_termios / __hscore_set_saved_termios.
    String savedGet = mutate(
        posixTermBase("TermPtrCCOk.jstg.json"),
        "\"label\":\"__hscore_ptr_c_cc\"", "\"label\":\"__hscore_get_saved_termios\"",
        "savedget label");
    savedGet = mutate(
        savedGet,
        "{\"var\":{\"entity\":\"binding\",\"name\":\"t\",\"ns\":\"v\",\"ord\":0}}",
        "{\"lit\":{\"l\":\"number\",\"type\":\"int32\",\"value\":\"0\"}}",
        "savedget fd");
    posixTermSynthOk(
        savedGet, "TermPtrCCOk", "term-savedget",
        "ghcjvm/rts/SavedTermiosStore", "getSavedTermios", "(J)Lghcjvm/rts/Addr;");
    posixTermSynthRefused(
        mutate(savedGet, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "savedget safety"),
        "TermPtrCCOk", "term-savedget safe safety",
        "foreign operation __hscore_get_saved_termios");
    String savedSet = mutate(
        posixTermBase("TermPokeLflagOk.jstg.json"),
        "\"label\":\"__hscore_poke_lflag\"", "\"label\":\"__hscore_set_saved_termios\"",
        "savedset label");
    savedSet = mutate(
        savedSet,
        "{\"var\":{\"entity\":\"binding\",\"name\":\"t\",\"ns\":\"v\",\"ord\":0}},"
            + "{\"lit\":{\"l\":\"number\",\"type\":\"word64\",\"value\":\"7\"}}",
        "{\"lit\":{\"l\":\"number\",\"type\":\"int32\",\"value\":\"0\"}},"
            + "{\"var\":{\"entity\":\"binding\",\"name\":\"t\",\"ns\":\"v\",\"ord\":0}}",
        "savedset lanes");
    posixTermSynthOk(
        savedSet, "TermPokeLflagOk", "term-savedset",
        "ghcjvm/rts/SavedTermiosStore", "setSavedTermios", "(JLghcjvm/rts/Addr;)V");
    posixTermSynthRefused(
        mutate(savedSet, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "savedset safety"),
        "TermPokeLflagOk", "term-savedset safe safety",
        "foreign operation __hscore_set_saved_termios");

    // malloc / free.
    String malloc = mutate(
        posixTermBase("TermPtrCCOk.jstg.json"),
        "\"label\":\"__hscore_ptr_c_cc\"", "\"label\":\"malloc\"", "malloc label");
    malloc = mutate(
        malloc,
        "{\"var\":{\"entity\":\"binding\",\"name\":\"t\",\"ns\":\"v\",\"ord\":0}}",
        "{\"lit\":{\"l\":\"number\",\"type\":\"word64\",\"value\":\"16\"}}",
        "malloc size");
    posixTermSynthOk(
        malloc, "TermPtrCCOk", "term-malloc",
        "ghcjvm/rts/MallocOps", "malloc", "(J)Lghcjvm/rts/Addr;");
    posixTermSynthRefused(
        mutate(malloc, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "malloc safety"),
        "TermPtrCCOk", "term-malloc safe safety", "foreign operation malloc");
    String free = mutate(
        posixTermBase("TermPokeLflagOk.jstg.json"),
        "\"label\":\"__hscore_poke_lflag\"", "\"label\":\"free\"", "free label");
    free = mutate(
        free, ",{\"lit\":{\"l\":\"number\",\"type\":\"word64\",\"value\":\"7\"}}", "", "free arity");
    posixTermSynthOk(
        free, "TermPokeLflagOk", "term-free",
        "ghcjvm/rts/MallocOps", "free", "(Lghcjvm/rts/Addr;)V");
    posixTermSynthRefused(
        mutate(free, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "free safety"),
        "TermPokeLflagOk", "term-free safe safety", "foreign operation free");

    // getProgArgv / getFullProgArgv: same void shape as the poke fixture
    // with both lanes carrying the outer addr.
    String progBase = posixTermBase("TermPokeLflagOk.jstg.json");
    String progLanes = mutate(
        progBase,
        "{\"lit\":{\"l\":\"number\",\"type\":\"word64\",\"value\":\"7\"}}",
        "{\"var\":{\"entity\":\"binding\",\"name\":\"t\",\"ns\":\"v\",\"ord\":0}}",
        "progargv lanes");
    String progArgv = mutate(
        progLanes, "\"label\":\"__hscore_poke_lflag\"", "\"label\":\"getProgArgv\"",
        "progargv label");
    posixTermSynthOk(
        progArgv, "TermPokeLflagOk", "term-progargv",
        "ghcjvm/rts/ProgramArgv", "fillArgv", "(ILghcjvm/rts/Fiber;");
    posixTermSynthRefused(
        mutate(progArgv, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "progargv safety"),
        "TermPokeLflagOk", "term-progargv safe safety", "foreign operation getProgArgv");
    String fullProgArgv = mutate(
        progLanes, "\"label\":\"__hscore_poke_lflag\"", "\"label\":\"getFullProgArgv\"",
        "fullprogargv label");
    posixTermSynthOk(
        fullProgArgv, "TermPokeLflagOk", "term-fullprogargv",
        "ghcjvm/rts/ProgramArgv", "fillArgv", "(ILghcjvm/rts/Fiber;");
    posixTermSynthRefused(
        mutate(fullProgArgv, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "fullprogargv safety"),
        "TermPokeLflagOk", "term-fullprogargv safe safety",
        "foreign operation getFullProgArgv");
  }

  static void posixTermModeTest(
      String base, String fromLabel, String toLabel, String tag, String method) throws Exception {
    String doc = mutate(base, "\"label\":\"" + fromLabel + "\"", "\"label\":\"" + toLabel + "\"",
        tag + " label");
    posixTermSynthOk(
        doc, "TermSIsregShape", tag,
        "ghcjvm/rts/PosixStatFieldsOps", method, "(J)I");
    posixTermSynthRefused(
        mutate(doc, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", tag + " safety"),
        "TermSIsregShape", tag + " safe safety", "foreign operation " + toLabel);
  }

  static void posixFdSection() throws Exception {
    posixFdOk(
        "FdDupOk.jstg.json", "FdDupOk", "fd-dup",
        "ghcjvm/rts/PosixFdOps", "dup", "(J)I", 1, List.of("int32"));
    posixFdOk(
        "FdDup2Ok.jstg.json", "FdDup2Ok", "fd-dup2",
        "ghcjvm/rts/PosixFdOps", "dup2", "(JJ)I", 2, List.of("int32", "int32"));
    posixFdOk(
        "FdCloseOk.jstg.json", "FdCloseOk", "fd-close",
        "ghcjvm/rts/PosixFdOps", "close", "(J)I", 1, List.of("int32"));
    posixFdOk(
        "FdUnlockOk.jstg.json", "FdUnlockOk", "fd-unlock",
        "ghcjvm/rts/PosixFdTable", "unlockFile", "(J)I", 1, List.of("word64"));
    posixFdOk(
        "FdIsattyOk.jstg.json", "FdIsattyOk", "fd-isatty",
        "ghcjvm/rts/DeviceTty", "isatty", "(J)J", 1, List.of("int32"));
    posixFdOk(
        "FdLseekOk.jstg.json", "FdLseekOk", "fd-lseek",
        "ghcjvm/rts/PosixFdOps", "lseek", "(JJJ)J", 3, List.of("int32", "int64", "int32"));
    posixFdOk(
        "FdSeekSetOk.jstg.json", "FdSeekSetOk", "fd-seekset",
        "ghcjvm/rts/PosixFdOps", "seekSet", "()I", 1, List.of("int"));
    posixFdOk(
        "FdSeekCurOk.jstg.json", "FdSeekCurOk", "fd-seekcur",
        "ghcjvm/rts/PosixFdOps", "seekCur", "()I", 1, List.of("int"));
    posixFdOk(
        "FdSeekEndOk.jstg.json", "FdSeekEndOk", "fd-seekend",
        "ghcjvm/rts/PosixFdOps", "seekEnd", "()I", 1, List.of("int"));
    posixFdOk(
        "FdFtruncateOk.jstg.json", "FdFtruncateOk", "fd-ftruncate",
        "ghcjvm/rts/PosixFdOps", "ftruncate", "(JJ)I", 2, List.of("int32", "int64"));
    posixFdRefused(
        "FdCloseCapi.jstg.json", "FdCloseCapi", "fd-close-capi",
        "foreign operation close", 1, List.of("int32"));
    posixFdRefused(
        "FdUnlockResult.jstg.json", "FdUnlockResult", "fd-unlock-result",
        "foreign operation unlockFile", 1, List.of("word64"));
  }

  /** Runs every wired-row section. Returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      iconvLocaleEncoding();
    } catch (Exception e) {
      check("iconv-locale section runs", false, String.valueOf(e));
    }
    try {
      iconvOpen();
    } catch (Exception e) {
      check("iconv-open section runs", false, String.valueOf(e));
    }
    try {
      iconvClose();
    } catch (Exception e) {
      check("iconv-close section runs", false, String.valueOf(e));
    }
    try {
      iconvConvert();
    } catch (Exception e) {
      check("iconv-convert section runs", false, String.valueOf(e));
    }
    try {
      fdGetErrno();
    } catch (Exception e) {
      check("fd-errno section runs", false, String.valueOf(e));
    }
    try {
      fdStrerror();
    } catch (Exception e) {
      check("fd-strerror section runs", false, String.valueOf(e));
    }
    try {
      fdBoundThreads();
    } catch (Exception e) {
      check("fd-bound section runs", false, String.valueOf(e));
    }
    try {
      stdioPutchar();
    } catch (Exception e) {
      check("stdio-putchar section runs", false, String.valueOf(e));
    }
    try {
      fdReadUnsafe();
    } catch (Exception e) {
      check("fd-read section runs", false, String.valueOf(e));
    }
    try {
      termiosFieldRows();
    } catch (Exception e) {
      check("termios section runs", false, String.valueOf(e));
    }
    try {
      termiosConstRows();
    } catch (Exception e) {
      check("termiosconst section runs", false, String.valueOf(e));
    }
    try {
      termiosSizeRows();
    } catch (Exception e) {
      check("termsize section runs", false, String.valueOf(e));
    }
    try {
      eventManagerStore();
    } catch (Exception e) {
      check("storemanager section runs", false, String.valueOf(e));
    }
    try {
      ioManagerThreadStore();
    } catch (Exception e) {
      check("iomanagerthreadstore section runs", false, String.valueOf(e));
    }
    try {
      hsFreeStablePtr();
    } catch (Exception e) {
      check("stablefree section runs", false, String.valueOf(e));
    }
    try {
      fdReadSafe();
    } catch (Exception e) {
      check("fd-read-safe section runs", false, String.valueOf(e));
    }
    try {
      fdWriteUnsafe();
    } catch (Exception e) {
      check("fd-write section runs", false, String.valueOf(e));
    }
    try {
      fdWriteSafe();
    } catch (Exception e) {
      check("fd-write-safe section runs", false, String.valueOf(e));
    }
    try {
      sigInstall();
    } catch (Exception e) {
      check("sig-install section runs", false, String.valueOf(e));
    }
    try {
      reportOverflow();
    } catch (Exception e) {
      check("report-overflow section runs", false, String.valueOf(e));
    }
    try {
      errorBelch();
    } catch (Exception e) {
      check("error-belch section runs", false, String.valueOf(e));
    }
    try {
      debugBelch();
    } catch (Exception e) {
      check("debug-belch section runs", false, String.valueOf(e));
    }
    try {
      heapOverflow();
    } catch (Exception e) {
      check("heap-overflow section runs", false, String.valueOf(e));
    }
    try {
      shutdownExit();
    } catch (Exception e) {
      check("shutdown-exit section runs", false, String.valueOf(e));
    }
    try {
      shutdownSignal();
    } catch (Exception e) {
      check("shutdown-signal section runs", false, String.valueOf(e));
    }
    try {
      fdReadyUnsafe();
    } catch (Exception e) {
      check("fd-ready-unsafe section runs", false, String.valueOf(e));
    }
    try {
      fdReadySafe();
    } catch (Exception e) {
      check("fd-ready-safe section runs", false, String.valueOf(e));
    }
    try {
      posixFdSection();
    } catch (Exception e) {
      check("posix-fd section runs", false, String.valueOf(e));
    }
    try {
      posixTermSection();
    } catch (Exception e) {
      check("posix-term section runs", false, String.valueOf(e));
    }
    try {
      int pf = PrimFloatEncodeEmitCheck.run();
      check("primfloat-emit section", pf == 0, "PrimFloatEncodeEmitCheck failed: " + pf);
    } catch (Exception e) {
      check("primfloat-emit section runs", false, String.valueOf(e));
    }
    try {
      int w182 = W182LibmMemcpyGetenvCheck.run();
      check("w182-libm-memcpy-getenv section", w182 == 0, "W182LibmMemcpyGetenvCheck failed: " + w182);
    } catch (Exception e) {
      check("w182-libm-memcpy-getenv section runs", false, String.valueOf(e));
    }
    long failed = FAILURES.size();
    System.out.println("FFIAdmissionCheck: " + (failed == 0 ? "all ok" : failed + " failed"));
    return (int) failed;
  }

  /** Focused leaf entry: runs {@link #run()} and exits nonzero on any failure. */
  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
