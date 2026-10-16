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
 * CLOCK-ABI admit/lower/link probes for the FROZEN clock row.
 *
 * <p>Frozen seam (asserted exactly): foreign op label {@code
 * getMonotonicNSec}, conv ccall, safety unsafe, target static,
 * is_function true, ONE JSTG arg {@code
 * ghc-internal:GHC.Internal.Prim.void#} (0 physical args),
 * result_reps exactly {@code ["word64"]}, lowering to {@code
 * ghcjvm.rts.MonotonicClock.nowNanos} descriptor {@code ()J} (raw
 * 64 bits, one word lane).
 *
 * <p>Self-contained gate entry with {@code main}: the Ok fixture
 * must admit, lower to the exact runtime target, and link; the
 * Result fixture and every conv/safety/target/label/arity/rep
 * mutation must refuse with its pinned needle. Mirrors the {@code
 * fdBoundThreads} + {@code refuseMutatedBound} shape of {@link
 * FFIAdmissionCheck}. Nonzero exit on any failure.
 */
public final class ClockAdmissionCheck {
  private ClockAdmissionCheck() {}

  static final List<String> FAILURES = new ArrayList<>();

  static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok clock-admission: " + name);
    } else {
      System.out.println("FAIL clock-admission: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static Path clockFixture(String name) {
    return Paths.get("jvm/compiler/test/ghcjvm/compiler/fixtures/clock-monotonic/" + name);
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

  static String mutate(String base, String needle, String replacement, String what) {
    if (!base.contains(needle)) {
      FAILURES.add("clock-admission fixture drift: " + what);
      return base;
    }
    return base.replace(needle, replacement);
  }

  static void refuseMutated(String mutated, String needle, String label) throws Exception {
    Path tmp = Files.createTempFile("clock-mutated-", ".jstg.json");
    Files.writeString(tmp, mutated, StandardCharsets.UTF_8);
    Map<String, byte[]> jar = compileJar(tmp, "clock-mutated-");
    String manifest = manifestOf(jar, "ClockMonotonicOk");
    check(label + " refusal is recorded", manifest != null && manifest.contains(needle), String.valueOf(manifest));
    String rejected;
    try {
      new Linker(jar).link("ClockMonotonicOk", "entry", 1, List.of("int"), List.of("lifted"));
      rejected = null;
    } catch (Linker.Refused bad) {
      rejected = bad.getMessage();
    }
    check(label + " link is refused", rejected != null && rejected.contains(needle), String.valueOf(rejected));
  }

  static void clockMonotonic() throws Exception {
    Map<String, byte[]> jar = compileJar(clockFixture("ClockMonotonicOk.jstg.json"), "clock-ok-");
    String manifest = manifestOf(jar, "ClockMonotonicOk");
    check(
        "clock ok admits",
        manifest != null && !manifest.contains("foreign operation"),
        String.valueOf(manifest));
    byte[] code = jar.get("hs/main/ClockMonotonicOk.class");
    String blob = code == null ? "" : new String(code, StandardCharsets.ISO_8859_1);
    check(
        "clock ok lowers to MonotonicClock.nowNanos",
        blob.contains("ghcjvm/rts/MonotonicClock")
            && blob.contains("nowNanos")
            && blob.contains("()J"),
        "missing runtime target/descriptor");
    Object entry = new Linker(jar).link("ClockMonotonicOk", "entry", 1, List.of("int"), List.of("lifted"));
    check("clock ok links", entry != null, "entry is null");

    Map<String, byte[]> negJar = compileJar(clockFixture("ClockMonotonicResult.jstg.json"), "clock-neg-");
    String negManifest = manifestOf(negJar, "ClockMonotonicResult");
    check(
        "clock-result refusal is recorded",
        negManifest != null && negManifest.contains("foreign operation getMonotonicNSec"),
        String.valueOf(negManifest));
    String negRejected;
    try {
      new Linker(negJar).link("ClockMonotonicResult", "entry", 1, List.of("int"), List.of("lifted"));
      negRejected = null;
    } catch (Linker.Refused bad) {
      negRejected = bad.getMessage();
    }
    check(
        "clock-result link is refused",
        negRejected != null && negRejected.contains("foreign operation getMonotonicNSec"),
        String.valueOf(negRejected));

    // The clock call stays valid; the outer case scrutinizes a forbidden
    // DATA label independently, so the refusal must name the label gate.
    Map<String, byte[]> labelJar =
        compileJar(clockFixture("ClockMonotonicDataLabel.jstg.json"), "clock-label-");
    String labelManifest = manifestOf(labelJar, "ClockMonotonicDataLabel");
    check(
        "clock data label refusal is recorded",
        labelManifest != null && labelManifest.contains("literal label is not supported"),
        String.valueOf(labelManifest));
    String labelRejected;
    try {
      new Linker(labelJar).link("ClockMonotonicDataLabel", "entry", 1, List.of("int"), List.of("lifted"));
      labelRejected = null;
    } catch (Linker.Refused bad) {
      labelRejected = bad.getMessage();
    }
    check(
        "clock data label link is refused",
        labelRejected != null && labelRejected.contains("literal label is not supported"),
        String.valueOf(labelRejected));

    String base = Files.readString(clockFixture("ClockMonotonicOk.jstg.json"), StandardCharsets.UTF_8);
    String voidVar =
        "{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}";
    refuseMutated(
        mutate(base, "\"conv\":\"ccall\"", "\"conv\":\"capi\"", "conv"),
        "foreign operation getMonotonicNSec",
        "clock capi conv");
    refuseMutated(
        mutate(base, "\"safety\":\"unsafe\"", "\"safety\":\"safe\"", "safety"),
        "foreign operation getMonotonicNSec",
        "clock safe safety");
    refuseMutated(
        mutate(base, "\"is_function\":true", "\"is_function\":false", "function flag"),
        "foreign operation getMonotonicNSec",
        "clock non-function");
    refuseMutated(
        mutate(base, "\"label\":\"getMonotonicNSec\"", "\"label\":\"getMonotonicNSecBogus\"", "label"),
        "foreign operation getMonotonicNSecBogus",
        "clock bogus label");
    refuseMutated(
        mutate(
            mutate(base, "\"result_reps\":[\"word64\"]", "\"result_reps\":[\"int\"]", "result rep"),
            "\"reps\":[\"word64\"]",
            "\"reps\":[\"int\"]",
            "binder reps"),
        "foreign operation getMonotonicNSec",
        "clock int result");
    refuseMutated(
        mutate(
            base,
            "\"scrut\":{\"args\":[" + voidVar + "]",
            "\"scrut\":{\"args\":[]",
            "arity"),
        "foreign operation getMonotonicNSec",
        "clock dropped token");
    refuseMutated(
        mutate(base, voidVar, "{\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"0\"}}", "state arg"),
        "foreign operation getMonotonicNSec",
        "clock literal state arg");
    refuseMutated(
        mutate(
            base,
            "\"op\":{\"conv\":\"ccall\",\"is_function\":true,\"k\":\"foreign\",\"label\":\"getMonotonicNSec\",\"safety\":\"unsafe\",\"target\":\"static\"}",
            "\"op\":{\"conv\":\"ccall\",\"k\":\"foreign\",\"safety\":\"unsafe\",\"target\":\"dynamic\"}",
            "dynamic reshape"),
        "foreign operation <dynamic>",
        "clock dynamic target");
    // Prepending a data label makes arity 2: the clock arity guard
    // refuses before literal validation, so the foreign-arity message is
    // the correct explicit expectation (the label gate itself is covered
    // by the ClockMonotonicDataLabel fixture above).
    refuseMutated(
        mutate(
            base,
            "\"args\":[" + voidVar + "]",
            "\"args\":[{\"lit\":{\"l\":\"label\",\"name\":\"libdwPoolRelease\",\"what\":\"data\"}},"
                + voidVar
                + "]",
            "data label arity"),
        "foreign operation getMonotonicNSec",
        "clock data label arity");
  }

  /** Runs the clock section. Exits nonzero on any failure. */
  public static void main(String[] args) {
    try {
      clockMonotonic();
    } catch (Exception e) {
      check("clock section runs", false, String.valueOf(e));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("ClockAdmissionCheck: all checks passed");
    } else {
      System.out.println("ClockAdmissionCheck: " + FAILURES.size() + " failures: " + FAILURES);
      System.exit(1);
    }
  }
}
