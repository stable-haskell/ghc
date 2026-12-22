// SPDX-License-Identifier: Apache-2.0
// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;
import java.util.zip.CRC32;

/** The packaged launcher must account for the scan separately from linking. */
public final class ColdZipManifestSplitCheck {
  private ColdZipManifestSplitCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) throw new AssertionError(name);
    checks++;
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) throw new AssertionError(name + ": " + detail);
    checks++;
  }

  public static void main(String[] args) throws Exception {
    Path trace = Files.createTempFile("ghcjvm-coldzip-split-", ".jsonl");
    Files.delete(trace);
    System.setProperty(StartupTimings.TRACE_PROPERTY, trace.toString());
    Path scratch = Files.createTempDirectory("coldzip-split-");
    try {
      regressionTracedJarReadIsScanOnly(scratch, trace);
      positiveSyntheticScans(scratch);
      negativeRefusals(scratch);
      System.out.println("ok cold zip/manifest split triad (" + checks + " checks)");
    } finally {
      try (var walk = Files.walk(scratch)) {
        walk.sorted(java.util.Comparator.reverseOrder())
            .forEach(p -> {
              try { Files.deleteIfExists(p); } catch (IOException ignored) {}
            });
      }
      Files.deleteIfExists(trace);
    }
  }

  // ---------------- regression: jar_read spans the scan only ----------------

  private static void regressionTracedJarReadIsScanOnly(Path scratch, Path trace)
      throws Exception {
    // A manifest outside hs/<unit>/... forces parsing in the Linker
    // constructor. Stop before class loading so the nested metadata
    // phase is the only work that can be misattributed to jar_read.
    Path jar = writeJar(scratch, "regression.jar", List.of(
        Map.entry("x.link.json", "not-json".getBytes(StandardCharsets.UTF_8))), false);
    Map<String, Object> rootId = bindingId("Main", "main");
    StartupTimings.startImage();
    int status = Main.runPackaged(jar.toString(), rootId, "Main", "pure", new String[0]);
    StartupTimings.finish(status);
    check("regression.refused-invalid-manifest", status == Abi.EXIT_LOAD, "status=" + status);
    String record = Files.readString(trace);
    long jarReadInclusive = phaseField(record, "jar_read", "inclusive_ns");
    long jarReadExclusive = phaseField(record, "jar_read", "exclusive_ns");
    long jarReadCount = phaseField(record, "jar_read", "count");
    long metadataInclusive = phaseField(record, "metadata_parse", "inclusive_ns");
    long metadataCount = phaseField(record, "metadata_parse", "count");
    check("regression.jar-read-present", jarReadInclusive >= 0 && jarReadExclusive >= 0, record);
    check("regression.jar-read-single-scope", jarReadCount == 1,
        "jar_read count=" + jarReadCount + " record=" + record);
    // The scan opens no StartupTimings subphase, so if jar_read closed
    // when the scan returned it has no children: inclusive == exclusive
    // by construction at any host load. Before the repair the positive
    // metadata_parse child duration made exclusive strictly smaller.
    check("regression.jar-read-inclusive-equals-exclusive",
        jarReadInclusive == jarReadExclusive,
        "jar_read inclusive=" + jarReadInclusive + " exclusive=" + jarReadExclusive);
    check("regression.metadata-present-positive", metadataInclusive > 0,
        "metadata_parse inclusive=" + metadataInclusive);
    check("regression.metadata-single-scope", metadataCount == 1,
        "metadata_parse count=" + metadataCount + " record=" + record);
  }

  // Read one numeric field from the phase object StartupTimings emits as
  // {"name":"<phase>","count":N,"inclusive_ns":X,"exclusive_ns":Y}. The
  // search is bounded by that object's closing brace, so a field can
  // never be borrowed from a neighbouring phase if a shape changes.
  private static long phaseField(String record, String phase, String field) {
    String marker = "\"name\":\"" + phase + "\"";
    int at = record.indexOf(marker);
    if (at < 0) return -1;
    int objectEnd = record.indexOf('}', at);
    if (objectEnd < 0) return -1;
    String fieldMarker = "\"" + field + "\":";
    int start = record.indexOf(fieldMarker, at);
    if (start < 0 || start > objectEnd) return -1;
    start += fieldMarker.length();
    int end = start;
    while (end < objectEnd
        && (record.charAt(end) == '-' || Character.isDigit(record.charAt(end)))) {
      end++;
    }
    if (end == start) return -1;
    return Long.parseLong(record.substring(start, end));
  }

  // ---------------- positive: synthetic guest+boot scans ----------------

  private static void positiveSyntheticScans(Path scratch) throws Exception {
    byte[] bootManifest = manifest("Boot", "hs/main/Boot");
    Path boot = writeJar(scratch, "boot.jar", List.of(
        Map.entry("hs/main/Boot.class", new byte[] {(byte) 0xCA, (byte) 0xFE, 0x00, 0x34}),
        Map.entry("hs/main/Boot.link.json", bootManifest)), true);
    Path guest = writeJar(scratch, "guest.jar", List.of(
        Map.entry("hs/main/Main.link.json", manifest("Main", "hs/main/Main"))), false);
    try (Main.LazyJar lazy = Main.LazyJar.scan(guest.toString(), boot.toString())) {
      check("positive.scan-inflates-nothing",
          lazy.inflatedEntries() == 0 && lazy.inflatedBytes() == 0);
      check("positive.boot-entries-visible",
          lazy.contains("hs/main/Boot.class") && lazy.contains("hs/main/Boot.link.json"));
      check("positive.guest-entries-visible", lazy.contains("hs/main/Main.link.json"));
      check("positive.entry-count", lazy.entryNames().size() == 3,
          "size=" + lazy.entryNames().size());
    }
    try (Main.LazyJar lazy = Main.LazyJar.scan(guest.toString())) {
      check("positive.guest-only-count", lazy.entryNames().size() == 1,
          "size=" + lazy.entryNames().size());
    }
  }

  // ---------------- negative: refusals stay refusals ----------------

  private static void negativeRefusals(Path scratch) throws Exception {
    Path guest = writeJar(scratch, "neg-guest.jar", List.of(
        Map.entry("hs/main/Main.link.json", manifest("Main", "hs/main/Main"))), false);
    boolean refused = false;
    try {
      Main.LazyJar.scan(scratch.resolve("missing.jar").toString()).close();
    } catch (IOException e) {
      refused = true;
    }
    check("negative.missing-jar-refused", refused);

    Path brokenBoot = writeJar(scratch, "broken-boot.jar", List.of(
        Map.entry("hs/main/Boot.class", new byte[] {1, 2, 3, 4})), true);
    refused = false;
    try {
      Main.LazyJar.scan(guest.toString(), brokenBoot.toString()).close();
    } catch (IOException e) {
      refused = e.getMessage() != null && e.getMessage().contains("missing boot entry");
    }
    check("negative.boot-sibling-refused", refused);

    Path corrupt = writeJar(scratch, "corrupt.jar", List.of(
        Map.entry("x0.link.json", "not json".getBytes(StandardCharsets.UTF_8))), false);
    refused = false;
    try (Main.LazyJar lazy = Main.LazyJar.scan(corrupt.toString())) {
      new Linker(lazy);
    } catch (Linker.Refused | Json.Refused e) {
      refused = true;
    }
    check("negative.invalid-atypical-manifest-refused", refused);
  }

  // ---------------- fixtures ----------------

  private static Map<String, Object> bindingId(String module, String name) {
    return Map.of(
        "entity", "binding", "module", module, "name", name, "ns", "v", "unit", "main");
  }

  private static byte[] manifest(String module, String klass) {
    Map<String, Object> binding = Map.of(
        "id", bindingId(module, "main"), "refs", List.of(), "kind", "function",
        "label", 0, "arity", 1, "arg_reps", List.of(), "result_reps", List.of("lifted"));
    return Json.render(Map.ofEntries(
        Map.entry("format", "ghc-jvm-link"), Map.entry("version", 3),
        Map.entry("rts_abi", Abi.RTS_ABI), Map.entry("unit", "main"),
        Map.entry("module", module), Map.entry("class", klass),
        Map.entry("bindings", List.of(binding)), Map.entry("imports", List.of()),
        Map.entry("statics", List.of()), Map.entry("constructors", List.of()),
        Map.entry("static_defs", List.of()))).getBytes(StandardCharsets.UTF_8);
  }

  private static Path writeJar(Path dir, String name, List<Map.Entry<String, byte[]>> entries,
      boolean stored) throws IOException {
    Path jar = dir.resolve(name);
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      for (Map.Entry<String, byte[]> e : entries) {
        JarEntry entry = new JarEntry(e.getKey());
        if (stored) {
          CRC32 crc = new CRC32();
          crc.update(e.getValue());
          entry.setMethod(JarEntry.STORED);
          entry.setSize(e.getValue().length);
          entry.setCompressedSize(e.getValue().length);
          entry.setCrc(crc.getValue());
        }
        out.putNextEntry(entry);
        out.write(e.getValue());
        out.closeEntry();
      }
    }
    return jar;
  }
}
