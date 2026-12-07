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
 * W182 foreign-row admit/lower/link probes: the three live
 * {@code testsuite-pixel} refusals ({@code cgrun035: foreign operation
 * cos}, {@code foreign operation memcpy}, {@code
 * GHC.Internal.System.Environment.getEnv14: foreign operation getenv}).
 *
 * <p>Frozen seams (asserted exactly):
 *
 * <ul>
 *   <li>libm: {@code foreign ccall unsafe static} {@code cos} with JSTG
 *   args {@code (double x, void#)} and result {@code [double]} (plus the
 *   {@code cosf} float lane and the binary {@code pow} lane as carrier
 *   witnesses). Lowering is the raw bit-transparent {@code
 *   ghcjvm.rts.NativeMath.cosDouble(long) -> long} edge (descriptor
 *   {@code (J)J}; {@code pow} binds {@code powerDouble} with {@code
 *   (JJ)J}), so the pure profile refuses in the RTS while the native
 *   profile executes real {@code libm} with no {@code Math} fallback.
 *   <li>memcpy: {@code foreign ccall unsafe static} {@code memcpy} with
 *   JSTG args {@code (addr dst, addr src, word64|int64 len, void#)}
 *   (C order: destination first) and result {@code [addr]}. Lowering
 *   keeps C order into {@code ghcjvm.rts.MemMoveOps.move} (descriptor
 *   {@code
 *   (Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;}): {@code
 *   memmove} semantics are a sound superset of the non-overlapping
 *   {@code memcpy} precondition, so bounds and lifetime checks match
 *   the {@code memmove} row exactly.
 *   <li>getenv: {@code foreign ccall unsafe static} {@code getenv}
 *   with JSTG args {@code (addr name, void#)} and result {@code
 *   [addr]}. Lowering is the synchronous {@code
 *   ghcjvm.rts.EnvOps.getenv} edge (descriptor {@code
 *   (Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;}): {@code nullAddr#} when
 *   unset, fresh owned NUL-terminated read-only C string when
 *   present. Arbitrary {@code setenv}/{@code putenv} stay refused.
 * </ul>
 *
 * <p>Self-contained gate entry with {@link #run} (for {@code
 * FFIAdmissionCheck}) and {@link #main} (standalone). Nonzero on any
 * failure.
 */
public final class W182LibmMemcpyGetenvCheck {
  private W182LibmMemcpyGetenvCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok w182-ffi: " + name);
    } else {
      System.out.println("FAIL w182-ffi: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static Path fixture(String name) {
    return Paths.get(
        "jvm/compiler/test/ghcjvm/compiler/fixtures/w182-libm-memcpy-getenv/" + name);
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
    return raw == null ? null : new String(raw, StandardCharsets.UTF_8);
  }

  static String blobOf(Map<String, byte[]> jar, String module) {
    byte[] code = jar.get("hs/main/" + module + ".class");
    return code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
  }

  static void refuseMutated(
      String module, String base, String needle, String replacement,
      String what, String wantRefusal) throws Exception {
    if (!base.contains(needle)) {
      FAILURES.add("w182-ffi fixture drift: " + what);
      return;
    }
    Path tmp = Files.createTempFile("w182-mutated-", ".jstg.json");
    Files.writeString(tmp, base.replace(needle, replacement), StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "w182-mutated-");
    String manifest = manifestOf(jar, module);
    check(
        what + " refusal is recorded",
        manifest != null && manifest.contains(wantRefusal),
        String.valueOf(manifest));
  }

  static void libmSection() throws Exception {
    Map<String, byte[]> jar =
        compileJar(fixture("LibmCosOk.jstg.json"), "w182-libm-ok-");
    String manifest = manifestOf(jar, "LibmCosOk");
    check(
        "cos ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    String blob = blobOf(jar, "LibmCosOk");
    check(
        "cos ok lowers to NativeMath.cosDouble",
        blob.contains("ghcjvm/rts/NativeMath")
            && blob.contains("cosDouble")
            && blob.contains("(J)J"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("LibmCosOk", "entry", 1, List.of("double"), List.of("double"));
    check("cos ok links", entry != null, "entry is null");

    Map<String, byte[]> jarF =
        compileJar(fixture("LibmCosfOk.jstg.json"), "w182-libmf-ok-");
    String manifestF = manifestOf(jarF, "LibmCosfOk");
    String blobF = blobOf(jarF, "LibmCosfOk");
    check(
        "cosf ok admits and lowers to NativeMath.cosFloat",
        manifestF != null
            && !manifestF.contains("foreign operation")
            && blobF.contains("ghcjvm/rts/NativeMath")
            && blobF.contains("cosFloat"),
        String.valueOf(manifestF));

    Map<String, byte[]> jarP =
        compileJar(fixture("LibmPowOk.jstg.json"), "w182-libmp-ok-");
    String manifestP = manifestOf(jarP, "LibmPowOk");
    String blobP = blobOf(jarP, "LibmPowOk");
    check(
        "pow ok admits and lowers to NativeMath.powerDouble",
        manifestP != null
            && !manifestP.contains("foreign operation")
            && blobP.contains("ghcjvm/rts/NativeMath")
            && blobP.contains("powerDouble")
            && blobP.contains("(JJ)J"),
        String.valueOf(manifestP));

    String base =
        Files.readString(fixture("LibmCosOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutated(
        "LibmCosOk", base,
        "\"safety\":\"unsafe\"", "\"safety\":\"safe\"",
        "cos safe safety", "foreign operation cos");
    refuseMutated(
        "LibmCosOk", base,
        "\"label\":\"cos\"", "\"label\":\"cosine\"",
        "cos unknown label", "foreign operation cosine");
    refuseMutated(
        "LibmCosOk", base,
        "\"conv\":\"ccall\"", "\"conv\":\"capi\"",
        "cos capi conv", "foreign operation cos");
    String powBase =
        Files.readString(fixture("LibmPowOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutated(
        "LibmPowOk", powBase,
        "\"is_function\":true", "\"is_function\":false",
        "pow non-function", "foreign operation pow");
  }

  static void memcpySection() throws Exception {
    Map<String, byte[]> jar =
        compileJar(fixture("MemcpyOk.jstg.json"), "w182-memcpy-ok-");
    String manifest = manifestOf(jar, "MemcpyOk");
    check(
        "memcpy ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    String blob = blobOf(jar, "MemcpyOk");
    check(
        "memcpy ok lowers to MemMoveOps.move",
        blob.contains("ghcjvm/rts/MemMoveOps")
            && blob.contains("move")
            && blob.contains("(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("MemcpyOk", "entry", 3, List.of("addr", "addr", "word64"), List.of("int"));
    check("memcpy ok links", entry != null, "entry is null");

    Map<String, byte[]> jar64 =
        compileJar(fixture("MemcpyInt64Ok.jstg.json"), "w182-memcpy64-ok-");
    String manifest64 = manifestOf(jar64, "MemcpyInt64Ok");
    String blob64 = blobOf(jar64, "MemcpyInt64Ok");
    check(
        "memcpy int64 ok admits and lowers to MemMoveOps.move",
        manifest64 != null
            && !manifest64.contains("foreign operation")
            && blob64.contains("ghcjvm/rts/MemMoveOps"),
        String.valueOf(manifest64));
    Object entry64 = new Linker(jar64)
        .link("MemcpyInt64Ok", "entry", 3, List.of("addr", "addr", "int64"), List.of("int"));
    check("memcpy int64 ok links", entry64 != null, "entry is null");

    String base =
        Files.readString(fixture("MemcpyOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutated(
        "MemcpyOk", base,
        "\"safety\":\"unsafe\"", "\"safety\":\"safe\"",
        "memcpy safe safety", "foreign operation memcpy");
    refuseMutated(
        "MemcpyOk", base,
        "\"is_function\":true", "\"is_function\":false",
        "memcpy non-function", "foreign operation memcpy");
    refuseMutated(
        "MemcpyOk", base,
        "\"conv\":\"ccall\"", "\"conv\":\"capi\"",
        "memcpy capi conv", "foreign operation memcpy");
    refuseMutated(
        "MemcpyOk", base,
        "\"label\":\"memcpy\"", "\"label\":\"memcpy2\"",
        "memcpy unknown label", "foreign operation memcpy2");
  }

  static void getenvSection() throws Exception {
    Map<String, byte[]> jar =
        compileJar(fixture("GetenvOk.jstg.json"), "w182-getenv-ok-");
    String manifest = manifestOf(jar, "GetenvOk");
    check(
        "getenv ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    String blob = blobOf(jar, "GetenvOk");
    check(
        "getenv ok lowers to EnvOps.getenv",
        blob.contains("ghcjvm/rts/EnvOps")
            && blob.contains("getenv")
            && blob.contains("(Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("GetenvOk", "entry", 1, List.of("addr"), List.of("int"));
    check("getenv ok links", entry != null, "entry is null");

    String base =
        Files.readString(fixture("GetenvOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutated(
        "GetenvOk", base,
        "\"safety\":\"unsafe\"", "\"safety\":\"safe\"",
        "getenv safe safety", "foreign operation getenv");
    refuseMutated(
        "GetenvOk", base,
        "\"label\":\"getenv\"", "\"label\":\"putenv\"",
        "putenv write path", "foreign operation putenv");
    refuseMutated(
        "GetenvOk", base,
        "\"label\":\"getenv\"", "\"label\":\"setenv\"",
        "setenv write path", "foreign operation setenv");
  }

  /** Runs the w182 sections. Returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      libmSection();
    } catch (Exception e) {
      check("libm section runs", false, String.valueOf(e));
    }
    try {
      memcpySection();
    } catch (Exception e) {
      check("memcpy section runs", false, String.valueOf(e));
    }
    try {
      getenvSection();
    } catch (Exception e) {
      check("getenv section runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("W182LibmMemcpyGetenvCheck: all checks passed");
    } else {
      System.out.println(
          "W182LibmMemcpyGetenvCheck: " + FAILURES.size() + " failures: " + FAILURES);
    }
    return FAILURES.size();
  }

  /** Standalone entry: exits nonzero on any failure. */
  public static void main(String[] args) {
    if (run() != 0) {
      System.exit(1);
    }
  }
}
