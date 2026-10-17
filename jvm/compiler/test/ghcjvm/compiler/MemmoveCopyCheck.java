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
 * MEMMOVE foreign-row admit/lower/link probes.
 *
 * <p>Frozen seam (asserted exactly): foreign op label {@code memmove},
 * conv ccall, safety unsafe, target static, is_function true, JSTG args
 * {@code (addr dst, addr src, word64 len, void#)} (C order: destination
 * first), result_reps exactly {@code ["addr"]}. This is the exact row
 * observed at all three UTF8-closure use sites ({@code
 * GHC.Internal.IO.Handle.Internals.$wreadTextDevice'},
 * {@code GHC.Internal.IO.Buffer.slideContents1},
 * {@code GHC.Internal.Event.Array.removeAt}): same C {@code
 * memmove(dst, src, n)} declaration, {@code (dst, src, len)} positional
 * order confirmed by tracing {@code removeAt} ({@code sat10 = base +
 * i*size} is the destination, {@code sat8 = base + (i+1)*size} the source).
 *
 * <p>Lowering keeps C order into {@code
 * ghcjvm.rts.MemMoveOps.move(Addr dst, Addr src, long size)}
 * (descriptor {@code
 * (Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;}: leased
 * native spans, oversized-unsigned refusal, overlap copy) and delivers
 * the returned ORIGINAL destination reference (C returns {@code dst};
 * calling the void copy without carrying dst is insufficient).
 *
 * <p>Self-contained gate entry with {@code main}: the Ok fixture must
 * admit, lower to the exact runtime target, and link; safe-safety, wrong
 * arity, {@code memcpy} label, and non-function target mutations must
 * refuse with the attributed {@code foreign operation} kind. Nonzero exit
 * on any failure.
 */
public final class MemmoveCopyCheck {
  private MemmoveCopyCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok memmove-admission: " + name);
    } else {
      System.out.println("FAIL memmove-admission: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static Path memmoveFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/memmove-copy/" + name);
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
    Path tmp = Files.createTempFile("memmove-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "memmove-mutated-");
    String manifest = manifestOf(jar, "MemmoveCopyOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("MemmoveCopyOk", "entry", 3, List.of("addr", "addr", "word64"), List.of("int"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static String mutate(String base, String needle, String replacement, String what) {
    if (!base.contains(needle)) {
      FAILURES.add("memmove-admission fixture drift: " + what);
      return base;
    }
    return base.replace(needle, replacement);
  }

  static void memmoveCopy() throws Exception {
    Map<String, byte[]> jar =
        compileJar(memmoveFixture("MemmoveCopyOk.jstg.json"), "memmove-ok-");
    String manifest = manifestOf(jar, "MemmoveCopyOk");
    check(
        "memmove ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/MemmoveCopyOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "memmove ok lowers to MemMoveOps.move",
        blob.contains("ghcjvm/rts/MemMoveOps")
            && blob.contains("move")
            && blob.contains("(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar)
        .link("MemmoveCopyOk", "entry", 3, List.of("addr", "addr", "word64"), List.of("int"));
    check("memmove ok links", entry != null, "entry is null");

    String base =
        Files.readString(memmoveFixture("MemmoveCopyOk.jstg.json"), StandardCharsets.UTF_8);
    refuseMutated(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation memmove",
        "memmove safe safety");
    refuseMutated(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation memmove",
        "memmove non-function");
    refuseMutated(
        mutate(base, "\"label\":\"memmove\"", "\"label\":\"memcpy\"", "label"),
        "foreign operation memcpy",
        "memmove memcpy label");
    refuseMutated(
        mutate(
            base,
            "\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"dst\",\"ns\":\"v\",\"ord\":0}},{\"var\":{\"entity\":\"binding\",\"name\":\"src\",\"ns\":\"v\",\"ord\":1}},",
            "\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"dst\",\"ns\":\"v\",\"ord\":0}},",
            "arity"),
        "foreign operation memmove",
        "memmove dropped src arity");
  }

  /** Runs the memmove section. Exits nonzero on any failure. */
  public static void main(String[] args) {
    try {
      memmoveCopy();
    } catch (Exception e) {
      check("memmove section runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("MemmoveCopyCheck: all checks passed");
    } else {
      System.out.println("MemmoveCopyCheck: " + FAILURES.size() + " failures: " + FAILURES);
      System.exit(1);
    }
  }
}
