// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.zip.CRC32;

/** D-034 real readJar ingress regression; parent RED and corrected GREEN are UNRUN. */
public final class JarDuplicateCheck {
  private JarDuplicateCheck() {}
  private static int checks;
  private record Entry(String name, byte[] payload) {}

  private static void check(String name, boolean ok) {
    if (!ok) { throw new AssertionError(name); }
    checks++;
  }

  private static Entry entry(String name, String payload) {
    return new Entry(name, payload.getBytes(StandardCharsets.UTF_8));
  }

  /** Setup validation is deliberately outside the expected-refusal catch. */
  private static void duplicateVisible(Path jar, String name, int expectedEntries) throws IOException {
    int matchingFiles = 0;
    int total = 0;
    try (JarFile file = new JarFile(jar.toFile())) {
      var records = file.entries();
      while (records.hasMoreElements()) {
        JarEntry record = records.nextElement();
        total++;
        if (!record.isDirectory() && record.getName().equals(name)) {
          matchingFiles++;
        }
      }
    }
    check("truthful duplicate fixture " + name,
        matchingFiles == 2 && total == expectedEntries);
  }

  private static void duplicate(Path work, String name, boolean equal, int index) throws IOException {
    Path jar = work.resolve("duplicate-" + index + ".jar");
    String second = equal ? "first payload" : "distinct second payload";
    Entry[] records = {
      entry("before.bin", "before"), entry(name, "first payload"),
      entry(name, second), entry("after.bin", "after")
    };
    writeZip(jar, records);
    duplicateVisible(jar, name, records.length);
    try {
      Main.readJar(jar.toString());
      throw new AssertionError("readJar accepted duplicate " + name + " equal=" + equal);
    } catch (IOException refused) {
      check("exact duplicate refusal " + name + " equal=" + equal,
          ("program jar has duplicate entry " + name).equals(refused.getMessage()));
    }
  }

  private static void contents(String name, Map<String, byte[]> actual, Entry... expected) {
    check(name + " file count", actual.size() == expected.length);
    for (Entry record : expected) {
      check(name + " preserves " + record.name(),
          Arrays.equals(actual.get(record.name()), record.payload()));
    }
  }

  private static void positives(Path work) throws IOException {
    Entry[] unique = {
      entry("hs/main/Unique.class", "opaque class bytes"),
      entry("hs/main/Unique.link.json", "opaque link metadata"),
      entry("META-INF/ghc-jvm/entry.json", "opaque entry metadata"),
      entry("META-INF/NOTES.txt", "RTS readJar preserves even assembler-ignored metadata"),
      entry("native/resource.bin", "resource"), entry("empty.bin", "")
    };
    Path uniqueJar = work.resolve("unique.jar");
    writeZip(uniqueJar, unique);
    contents("unique", Main.readJar(uniqueJar.toString()), unique);

    Entry[] neighbors = {
      entry("hs/main/Case.class", "upper class"), entry("hs/main/case.class", "lower class"),
      entry("hs/main/Case.link.json", "upper link"), entry("hs/main/case.link.json", "lower link"),
      entry("META-INF/ghc-jvm/Entry.json", "upper entry"),
      entry("META-INF/ghc-jvm/entry.json", "lower entry"),
      entry("META-INF/Notes.txt", "upper notes"), entry("META-INF/notes.txt", "lower notes")
    };
    Path caseJar = work.resolve("case-neighbors.jar");
    writeZip(caseJar, neighbors);
    contents("case-sensitive", Main.readJar(caseJar.toString()), neighbors);

    Path directoryJar = work.resolve("directories.jar");
    Entry file = entry("directory", "regular file without trailing slash");
    Entry child = entry("directory/child.bin", "child");
    writeZip(directoryJar, new Entry[] {entry("directory/", ""), file,
        entry("directory/", ""), child});
    int directories = 0;
    try (JarFile jar = new JarFile(directoryJar.toFile())) {
      var records = jar.entries();
      while (records.hasMoreElements()) {
        if (records.nextElement().isDirectory()) { directories++; }
      }
    }
    check("fixture contains both directory records", directories == 2);
    contents("directories ignored", Main.readJar(directoryJar.toString()), file, child);
  }

  /**
   * Tiny test-local STORED ZIP writer: one local and central record per entry,
   * including duplicates. JarOutputStream rejects duplicate names during setup.
   * CRCs use the standard CRC32 implementation, matching the existing compiler
   * AssembleFrameEvidenceCheck fixture. This writer handles only these tiny
   * ASCII-named fixtures; it is not product archive code.
   */
  private static void writeZip(Path jar, Entry[] records) throws IOException {
    ByteArrayOutputStream zip = new ByteArrayOutputStream();
    int[] offsets = new int[records.length];
    long[] crcs = new long[records.length];
    byte[][] names = new byte[records.length][];
    for (int i = 0; i < records.length; i++) {
      Entry record = records[i];
      names[i] = record.name().getBytes(StandardCharsets.UTF_8);
      CRC32 crc = new CRC32();
      crc.update(record.payload());
      crcs[i] = crc.getValue();
      offsets[i] = zip.size();
      u32(zip, 0x04034b50L); // local header
      u16(zip, 20); u16(zip, 0); u16(zip, 0); // version, flags, STORED
      u16(zip, 0); u16(zip, 0x21); // 1980-01-01
      u32(zip, crcs[i]);
      u32(zip, record.payload().length); u32(zip, record.payload().length);
      u16(zip, names[i].length); u16(zip, 0); // name, no extra
      zip.writeBytes(names[i]);
      zip.writeBytes(record.payload());
    }
    int centralStart = zip.size();
    for (int i = 0; i < records.length; i++) {
      u32(zip, 0x02014b50L); // central record
      u16(zip, 20); u16(zip, 20); // made by, needed
      u16(zip, 0); u16(zip, 0); // flags, STORED
      u16(zip, 0); u16(zip, 0x21);
      u32(zip, crcs[i]);
      u32(zip, records[i].payload().length); u32(zip, records[i].payload().length);
      u16(zip, names[i].length); u16(zip, 0); u16(zip, 0); // name, extra, comment
      u16(zip, 0); u16(zip, 0); u32(zip, 0); // disk, attributes
      u32(zip, offsets[i]);
      zip.writeBytes(names[i]);
    }
    int centralSize = zip.size() - centralStart;
    u32(zip, 0x06054b50L); // end of central directory
    u16(zip, 0); u16(zip, 0);
    u16(zip, records.length); u16(zip, records.length);
    u32(zip, centralSize); u32(zip, centralStart); u16(zip, 0);
    Files.write(jar, zip.toByteArray());
  }

  private static void u16(ByteArrayOutputStream out, int value) {
    out.write(value & 0xff); out.write((value >>> 8) & 0xff);
  }

  private static void u32(ByteArrayOutputStream out, long value) {
    for (int shift = 0; shift < 32; shift += 8) {
      out.write((int) (value >>> shift) & 0xff);
    }
  }

  private static void deleteTree(Path work) throws IOException {
    try (var walk = Files.walk(work)) {
      for (Path path : walk.sorted(Comparator.reverseOrder()).toList()) {
        Files.delete(path);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) { throw new IllegalArgumentException("no args"); }
    Path work = Files.createTempDirectory("jar-duplicate-check-");
    Throwable failure = null;
    try {
      positives(work);
      int index = 0;
      for (String name : List.of("hs/main/Duplicate.class", "hs/main/Duplicate.link.json",
          "META-INF/ghc-jvm/entry.json", "META-INF/NOTES.txt")) {
        duplicate(work, name, true, index++);
        duplicate(work, name, false, index++);
      }
      System.out.println("JarDuplicateCheck PASS " + checks);
    } catch (Exception | Error thrown) {
      failure = thrown;
      throw thrown;
    } finally {
      try {
        deleteTree(work);
      } catch (IOException cleanup) {
        if (failure == null) { throw cleanup; }
        failure.addSuppressed(cleanup);
      }
    }
  }
}
