// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.zip.CRC32;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/** Exercise the real paired reader before parsing any guest code. */
public final class BootCompanionCheck {
  private static final String A = "hs/boot/A.class", L = "hs/boot/A.link.json";
  private static final String M = "hs/app/Main.class", ML = "hs/app/Main.link.json";
  private static void require(boolean ok, String label) {
    if (!ok) throw new AssertionError(label);
  }
  private static Path archive(boolean stored, String... names) throws IOException {
    Path file = Files.createTempFile("companion", ".jar");
    file.toFile().deleteOnExit();
    try (var stream = new ZipOutputStream(Files.newOutputStream(file))) {
      for (String name : names) {
        byte[] data = name.equals("hs/Big.class") ? new byte[Main.MAX_JAR_ENTRY_BYTES + 1]
            : name.getBytes(java.nio.charset.StandardCharsets.UTF_8);
        ZipEntry entry = new ZipEntry(name);
        if (stored) {
          CRC32 crc = new CRC32();
          crc.update(data);
          entry.setMethod(ZipEntry.STORED);
          entry.setSize(data.length);
          entry.setCompressedSize(data.length);
          entry.setCrc(crc.getValue());
        }
        stream.putNextEntry(entry);
        stream.write(data);
        stream.closeEntry();
      }
    }
    return file;
  }
  private static void reject(Path app, Path boot, String expected) throws IOException {
    try (var lazy = Main.LazyJar.scan(app.toString(), boot.toString())) {
      throw new AssertionError("unexpected scan success " + lazy.entryNames());
    } catch (IOException problem) {
      require(problem.getMessage().contains(expected), problem.toString());
    }
  }
  public static void main(String[] args) throws IOException {
    Path app = archive(true, M, ML);
    Path boot = archive(true, A, L);
    try (var lazy = Main.LazyJar.scan(app.toString(), boot.toString())) {
      require(lazy.entryNames().size() == 4 && lazy.inflatedEntries() == 0, "lazy scan");
      for (String name : new String[]{A, L, M}) {
        require(lazy.entryNames().contains(name)
            && Arrays.equals(name.getBytes(java.nio.charset.StandardCharsets.UTF_8), lazy.fetch(name)), name);
      }
      require(lazy.inflatedEntries() == 3, "joint fetch count");
    }
    try (var alone = Main.LazyJar.scan(app.toString());
         var single = Main.LazyJar.scan(app.toString(), null)) {
      require(!alone.contains(A) && !single.contains(A), "one archive leaked the other");
      try {
        alone.fetch(A);
        throw new AssertionError("missing class fetched");
      } catch (IOException expected) {
        require(expected.getMessage().contains(A), "missing entry diagnostic");
      }
    }
    reject(app, app, "duplicate");
    reject(archive(true, M, ML, A), boot, "duplicate");
    // ZipOutputStream refuses duplicate entry names. Rename the second
    // class in its local and central headers without changing payloads.
    Path duplicate = archive(true, A, L, "hs/boot/B.class");
    byte[] zip = Files.readAllBytes(duplicate);
    byte[] old = "hs/boot/B.class".getBytes(java.nio.charset.StandardCharsets.UTF_8);
    for (int i = 0; i <= zip.length - old.length; i++) {
      if (Arrays.equals(zip, i, i + old.length, old, 0, old.length)
          && (i < 30 || zip[i - 30] == 0x50 || (i >= 46 && zip[i - 46] == 0x50))) zip[i + 8] = 'A';
    }
    Files.write(duplicate, zip);
    reject(app, duplicate, "duplicate");
    reject(app, archive(true), "empty production boot archive");
    reject(app, archive(true, A), "missing boot entry");
    reject(app, archive(true, L), "missing boot entry");
    for (String name : new String[]{"META-INF/ghcjvm/entry.json", "META-INF/native/libx",
        "hs/boot/../evil.class", "hs//broken.class", "hs/boot/A.txt"}) {
      reject(app, archive(true, name), "unexpected production boot entry");
    }
    reject(app, archive(false, A, L), "unexpected production boot entry");
    Path oversized = archive(true, "hs/Big.class", "hs/Big.link.json");
    try (var lazy = Main.LazyJar.scan(app.toString(), oversized.toString())) {
      require(lazy.contains("hs/Big.class") && lazy.inflatedEntries() == 0, "eager inflation");
      try {
        lazy.fetch("hs/Big.class");
        throw new AssertionError("oversize entry accepted");
      } catch (IOException expected) {
        require(expected.getMessage().contains("too large") && lazy.inflatedEntries() == 0,
            expected.toString());
      }
    }
    System.out.println("boot companion checks passed");
  }
}
