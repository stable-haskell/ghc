// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.jar.JarOutputStream;
import java.util.zip.CRC32;

/**
 * Contract checks for {@link AssembleExecutable} frame-evidence extraction:
 * the additive frame's two exact resources ({@link FrameBridge#FRAME_PATH}
 * and {@link FrameBridge#FRAME_RECEIPT_PATH}) are admitted to the stage
 * byte-identical, unrelated {@code META-INF/} entries stay out, unsafe
 * entries are still refused, and repeated non-directory names are refused
 * before staging the second entry, including filtered metadata.
 *
 * <p>Drives the REAL extraction path (private
 * {@code AssembleExecutable.extractProgram} via reflection):
 * {@code run()} would require a full entry record, RTS tree, and assembly,
 * while the whitelist, unsafe-entry, and stage-escape guards all live in
 * {@code extractProgram}.
 *
 * <pre>
 * java -cp ... ghcjvm.compiler.AssembleFrameEvidenceCheck
 * </pre>
 */
final class AssembleFrameEvidenceCheck {
  private static int checks;

  private AssembleFrameEvidenceCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  public static void main(String[] argv) throws Exception {
    Path work = Files.createTempDirectory("assemble-frame-evidence-check");
    try {
      byte[] frameBytes = "{\"frame\":\"plan-v1\"}".getBytes(StandardCharsets.UTF_8);
      byte[] receiptBytes = "{\"frame\":\"receipt-v1\"}".getBytes(StandardCharsets.UTF_8);
      byte[] classBytes =
          new byte[] {(byte) 0xCA, (byte) 0xFE, (byte) 0xBA, (byte) 0xBE, 0, 0, 0, 1};
      byte[] decoyBytes = "unrelated notes".getBytes(StandardCharsets.UTF_8);

      // (1)+(2): exact 2 frame resources admitted byte-identical; decoy kept out.
      Path program = work.resolve("program.jar");
      try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(program))) {
        writeEntry(out, "com/example/Foo.class", classBytes);
        writeEntry(out, FrameBridge.FRAME_PATH, frameBytes);
        writeEntry(out, FrameBridge.FRAME_RECEIPT_PATH, receiptBytes);
        writeEntry(out, "META-INF/NOTES.txt", decoyBytes);
      }
      Path stage = work.resolve("stage");
      Files.createDirectories(stage);
      extract(program, stage);
      check("frame-plan-byte-identical",
          Arrays.equals(Files.readAllBytes(stage.resolve(FrameBridge.FRAME_PATH)), frameBytes));
      check("frame-receipt-byte-identical",
          Arrays.equals(
              Files.readAllBytes(stage.resolve(FrameBridge.FRAME_RECEIPT_PATH)), receiptBytes));
      check("unrelated-meta-inf-not-admitted",
          !Files.exists(stage.resolve("META-INF/NOTES.txt")));

      // (3): unsafe entries (.. or leading /) still refused with IOException.
      Path unsafeDotdot = work.resolve("unsafe-dotdot.jar");
      try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(unsafeDotdot))) {
        writeEntry(out, "com/example/Foo.class", classBytes);
        writeEntry(out, "../evil.txt", "evil".getBytes(StandardCharsets.UTF_8));
      }
      Path unsafeStage = work.resolve("stage-unsafe-dotdot");
      Files.createDirectories(unsafeStage);
      boolean dotdotRefused = false;
      try {
        extract(unsafeDotdot, unsafeStage);
      } catch (IOException expected) {
        dotdotRefused = true;
      }
      Path unsafeSlash = work.resolve("unsafe-slash.jar");
      try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(unsafeSlash))) {
        writeEntry(out, "com/example/Foo.class", classBytes);
        writeEntry(out, "/abs.txt", "evil".getBytes(StandardCharsets.UTF_8));
      }
      Path unsafeStageSlash = work.resolve("stage-unsafe-slash");
      Files.createDirectories(unsafeStageSlash);
      boolean slashRefused = false;
      try {
        extract(unsafeSlash, unsafeStageSlash);
      } catch (IOException expected) {
        slashRefused = true;
      }
      check("unsafe-entries-refused", dotdotRefused && slashRefused);

      // (4): keep the original truthful duplicate fixture, now requiring
      // refusal rather than accepting either intact payload.
      byte[] first = "frame-first".getBytes(StandardCharsets.UTF_8);
      byte[] second = "frame-second".getBytes(StandardCharsets.UTF_8);
      Path dup = work.resolve("dup.jar");
      // Truthful duplicate-name ZIP: JarOutputStream.putNextEntry rejects a
      // second entry with the same name (ZipException) during fixture setup,
      // before the real extraction path runs. The raw STORED writer below
      // emits both same-name locals plus central-directory records instead,
      // so extraction actually observes the duplicate.
      writeRawZip(
          dup,
          new String[] {
            "com/example/Foo.class",
            FrameBridge.FRAME_PATH,
            FrameBridge.FRAME_PATH,
            FrameBridge.FRAME_RECEIPT_PATH
          },
          new byte[][] {classBytes, first, second, receiptBytes});
      Path dupStage = work.resolve("stage-dup");
      Files.createDirectories(dupStage);
      requireDuplicateRefusal(dup, dupStage, FrameBridge.FRAME_PATH);

      String[] duplicateNames = {
        "com/example/Foo.class", "com/example/Foo.link.json", EntryRecord.ENTRY_PATH,
        FrameBridge.FRAME_RECEIPT_PATH, "META-INF/NOTES.txt"
      };
      for (int i = 0; i < duplicateNames.length; i++) {
        for (boolean equal : new boolean[] {false, true}) {
          Path input = work.resolve("duplicate-" + i + "-" + equal + ".jar");
          writeRawZip(input, new String[] {duplicateNames[i], duplicateNames[i]},
              new byte[][] {first, equal ? first : second});
          Path duplicateStage = Files.createDirectory(
              work.resolve("duplicate-stage-" + i + "-" + equal));
          requireDuplicateRefusal(input, duplicateStage, duplicateNames[i]);
        }
      }

      // D-051: two spellings of one program path refuse as duplicates on
      // the normalized identity instead of silently overwriting each
      // other during extraction.
      Path alias = work.resolve("alias.jar");
      writeRawZip(alias,
          new String[] {"com/example/Foo.class", "com/example/./Foo.class"},
          new byte[][] {first, second});
      Path aliasStage = Files.createDirectory(work.resolve("stage-alias"));
      try {
        extract(alias, aliasStage);
        throw new AssertionError("alias accepted: com/example/Foo.class");
      } catch (IOException expected) {
        check("alias-normalized-refusal",
            "program jar has duplicate entry com/example/Foo.class".equals(expected.getMessage()));
      }

      // Repeated directories stay ignored and unique payloads stay intact.
      // Use filtered metadata for case-neighbor acceptance: on a case-folding
      // host filesystem, case-neighbor extracted paths would alias. This
      // duplicate-name slice does not change that separate path policy.
      Path unique = work.resolve("unique.jar");
      writeRawZip(unique,
          new String[] {"com/", "com/", "com/Foo.class", "com/Other.class",
            "META-INF/NOTES.txt", "META-INF/notes.txt"},
          new byte[][] {new byte[0], new byte[0], first, second, decoyBytes, decoyBytes});
      Path uniqueStage = Files.createDirectory(work.resolve("unique-stage"));
      extract(unique, uniqueStage);
      check("unique-payloads", Arrays.equals(
          Files.readAllBytes(uniqueStage.resolve("com/Foo.class")), first)
          && Arrays.equals(Files.readAllBytes(uniqueStage.resolve("com/Other.class")), second));
      check("unique-filtered-meta-stays-out",
          !Files.exists(uniqueStage.resolve("META-INF/NOTES.txt"))
          && !Files.exists(uniqueStage.resolve("META-INF/notes.txt")));

      assemblyFailurePreservesOutput(work, first, second);

      System.out.println("AssembleFrameEvidenceCheck: " + checks + " checks passed");
    } finally {
      deleteTree(work);
    }
  }

  private static void requireDuplicateRefusal(Path jar, Path stage, String name)
      throws Exception {
    try (JarFile input = new JarFile(jar.toFile())) {
      long count = input.stream().filter(e -> !e.isDirectory() && e.getName().equals(name)).count();
      check("truthful-duplicate-fixture:" + name, count == 2);
    }
    try {
      extract(jar, stage);
      throw new AssertionError("duplicate accepted: " + name);
    } catch (IOException expected) {
      check("duplicate-exact-refusal:" + name,
          ("program jar has duplicate entry " + name).equals(expected.getMessage()));
    }
  }

  private static void assemblyFailurePreservesOutput(Path work, byte[] first, byte[] second)
      throws Exception {
    Path program = work.resolve("assembly-duplicate.jar");
    String name = "com/example/Foo.class";
    writeRawZip(program, new String[] {EntryRecord.ENTRY_PATH, name, name},
        new byte[][] {EntryRecord.forMain("Main", true).toJson().getBytes(StandardCharsets.UTF_8),
          first, second});
    Path rts = Files.createDirectory(work.resolve("unused-rts"));
    Path out = work.resolve("output.jar");
    for (boolean previous : new boolean[] {false, true}) {
      if (previous) {
        Files.write(out, first); // Existing-artifact sentinel; no fake compiled-program claim.
      }
      ByteArrayOutputStream errors = new ByteArrayOutputStream();
      PrintStream oldErr = System.err;
      int status;
      try (PrintStream captured = new PrintStream(errors, true, StandardCharsets.UTF_8)) {
        System.setErr(captured);
        status = AssembleExecutable.run(new String[] {"--program", program.toString(),
            "--rts", rts.toString(), "--out", out.toString()});
      } finally {
        System.setErr(oldErr);
      }
      check("assembly-duplicate-status", status == 1);
      check("assembly-duplicate-reason", errors.toString(StandardCharsets.UTF_8).equals(
          "ghcjvm-assemble: program extract failed: program jar has duplicate entry "
          + name + System.lineSeparator()));
      check("assembly-output-preserved", previous
          ? Arrays.equals(Files.readAllBytes(out), first) : !Files.exists(out));
      try (var children = Files.list(work)) {
        check("assembly-stage-cleaned",
            children.noneMatch(p -> p.getFileName().toString().startsWith("ghcjvm-assemble")));
      }
    }
  }

  /**
   * Invokes the real {@code AssembleExecutable.extractProgram(Path, Path,
   * Set, boolean)} via reflection (it is private). Unwraps {@link
   * InvocationTargetException} so the {@link IOException} guards (unsafe
   * entry, stage escape) surface directly to the checks above. The
   * single-jar shape passes a fresh set as the first (entry-owning)
   * program, preserving the exact legacy extraction contract.
   */
  private static void extract(Path program, Path stage) throws Exception {
    Method m = AssembleExecutable.class.getDeclaredMethod("extractProgram", Path.class,
        Path.class, java.util.Set.class, boolean.class);
    m.setAccessible(true);
    try {
      m.invoke(null, program, stage, new java.util.HashSet<String>(), true);
    } catch (InvocationTargetException e) {
      Throwable cause = e.getCause();
      if (cause instanceof Exception) {
        throw (Exception) cause;
      }
      throw e;
    }
  }

  private static void writeEntry(JarOutputStream out, String name, byte[] bytes)
      throws IOException {
    out.putNextEntry(new JarEntry(name));
    out.write(bytes);
    out.closeEntry();
  }

  /**
   * Test-only raw ZIP writer (STORED, no compression) that permits the same
   * entry name twice: hand-rolled local headers plus one central-directory
   * record per payload. Fixture construction must not reject the duplicate
   * before the real ingress runs; requireDuplicateRefusal checks enumeration.
   */
  private static void writeRawZip(Path jar, String[] names, byte[][] payloads)
      throws IOException {
    if (names.length != payloads.length) {
      throw new IllegalArgumentException("names/payloads length mismatch");
    }
    ByteArrayOutputStream zip = new ByteArrayOutputStream();
    long[] offset = new long[names.length];
    long[] crc = new long[names.length];
    byte[][] nameBytes = new byte[names.length][];
    for (int i = 0; i < names.length; i++) {
      nameBytes[i] = names[i].getBytes(StandardCharsets.UTF_8);
      CRC32 c = new CRC32();
      c.update(payloads[i]);
      crc[i] = c.getValue();
      offset[i] = zip.size();
      leInt(zip, 0x04034b50L); // local file header signature
      leShort(zip, 20); // version needed
      leShort(zip, 0); // flags
      leShort(zip, 0); // method STORED
      leShort(zip, 0); // mod time
      leShort(zip, 0x21); // mod date (1980-01-01)
      leInt(zip, crc[i]);
      leInt(zip, payloads[i].length);
      leInt(zip, payloads[i].length);
      leShort(zip, nameBytes[i].length);
      leShort(zip, 0); // extra length
      zip.write(nameBytes[i], 0, nameBytes[i].length);
      zip.write(payloads[i], 0, payloads[i].length);
    }
    long centralStart = zip.size();
    for (int i = 0; i < names.length; i++) {
      leInt(zip, 0x02014b50L); // central directory signature
      leShort(zip, 20); // version made by
      leShort(zip, 20); // version needed
      leShort(zip, 0); // flags
      leShort(zip, 0); // method STORED
      leShort(zip, 0); // mod time
      leShort(zip, 0x21); // mod date
      leInt(zip, crc[i]);
      leInt(zip, payloads[i].length);
      leInt(zip, payloads[i].length);
      leShort(zip, nameBytes[i].length);
      leShort(zip, 0); // extra length
      leShort(zip, 0); // comment length
      leShort(zip, 0); // disk number
      leShort(zip, 0); // internal attributes
      leInt(zip, 0); // external attributes
      leInt(zip, offset[i]);
      zip.write(nameBytes[i], 0, nameBytes[i].length);
    }
    long centralSize = zip.size() - centralStart;
    leInt(zip, 0x06054b50L); // end of central directory
    leShort(zip, 0); // disk number
    leShort(zip, 0); // central-directory start disk
    leShort(zip, names.length); // entries on this disk
    leShort(zip, names.length); // total entries
    leInt(zip, centralSize);
    leInt(zip, centralStart);
    leShort(zip, 0); // comment length
    Files.write(jar, zip.toByteArray());
  }

  private static void leInt(ByteArrayOutputStream out, long v) {
    out.write((int) (v & 0xFF));
    out.write((int) ((v >>> 8) & 0xFF));
    out.write((int) ((v >>> 16) & 0xFF));
    out.write((int) ((v >>> 24) & 0xFF));
  }

  private static void leShort(ByteArrayOutputStream out, int v) {
    out.write(v & 0xFF);
    out.write((v >>> 8) & 0xFF);
  }

  private static void deleteTree(Path root) throws Exception {
    try (var walk = Files.walk(root)) {
      for (Path p : walk.sorted(java.util.Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(p);
      }
    }
  }
}
