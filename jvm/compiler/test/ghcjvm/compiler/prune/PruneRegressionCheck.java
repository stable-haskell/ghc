// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.prune;

import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Enumeration;
import java.util.List;
import java.util.Map;
import java.util.zip.CRC32;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/**
 * Focused regression checks for the executable metadata pruner.
 *
 * <p>Tests only: exercises {@link Pruner#pruneProgramJar} directly against
 * small fixture JARs staged under {@code /tmp}. No network, no repository
 * suites, no installs. Covers the frozen-seam contract: bad-CRC unused
 * payloads (STORED and DEFLATED) refuse with attribution and emit no output,
 * source/parent-dir symlink aliases refuse with the original left
 * byte-identical, and a valid prune keeps roots while dropping dead bindings.
 */
public final class PruneRegressionCheck {
  private PruneRegressionCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static final String ROOT_ID =
      "{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String LEAF_ID =
      "{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"leaf\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String STATIC_ID =
      "{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"static\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String DEAD_ID =
      "{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"dead\",\"ns\":\"v\",\"unit\":\"main\"}";
  private static final String CTOR_ID =
      "{\"entity\":\"constructor\",\"module\":\"Main\",\"name\":\"Pair\",\"ns\":\"d\",\"unit\":\"main\"}";

  private static final String ENTRY_JSON =
      "{\"declaring_module\":\"Main\",\"entry\":" + ROOT_ID + ",\"io\":true,\"schema\":1}";

  private static final String MAIN_LINK_JSON =
      "{\"bindings\":["
          + "{\"id\":" + ROOT_ID + ",\"kind\":\"function\",\"refs\":[" + STATIC_ID + ","
          + LEAF_ID + "," + CTOR_ID + "]},"
          + "{\"id\":" + LEAF_ID + ",\"kind\":\"function\",\"refs\":[]},"
          + "{\"id\":" + STATIC_ID + ",\"kind\":\"static\",\"refs\":[]},"
          + "{\"id\":" + DEAD_ID + ",\"kind\":\"function\",\"refs\":[]}],"
          + "\"class\":\"hs/main/Main\","
          + "\"constructors\":[{\"field_reps\":[\"lifted\"],\"id\":" + CTOR_ID + ",\"tag\":1}],"
          + "\"format\":\"ghc-jvm-link\","
          + "\"imports\":[{\"arg_reps\":[\"lifted\"],\"arity\":1,\"id\":"
          + "{\"entity\":\"binding\",\"module\":\"Unused\",\"name\":\"slot\",\"ns\":\"v\","
          + "\"unit\":\"main\"},\"result_reps\":[\"lifted\"]}],"
          + "\"module\":\"Main\","
          + "\"rts_abi\":\"ghc-jvm-rts-0.4-draft\","
          + "\"static_defs\":["
          + "{\"args\":[{\"kind\":\"binding\",\"static\":" + LEAF_ID + "}],\"con\":" + CTOR_ID
          + ",\"id\":" + STATIC_ID + "},"
          + "{\"args\":[{\"word\":\"7\"}],\"con\":" + CTOR_ID + ",\"id\":" + DEAD_ID + "}],"
          + "\"statics\":[{\"id\":" + STATIC_ID + ",\"kind\":\"static\"}],"
          + "\"unit\":\"main\",\"version\":2}";

  private static final String MAIN_CLASS_PAYLOAD = "unchanged-main-class-payload";
  private static final String NATIVE_PAYLOAD = "unchanged-native-payload";
  private static final String LICENSE_PAYLOAD = "license payload";
  private static final String UNUSED_STORED_PAYLOAD = "unused-stored-payload-0123456789abcdef";
  private static final String UNUSED_DEFLATED_PAYLOAD =
      "unused-deflated-payload-0123456789abcdef-".repeat(8);

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      validPruneKeepsRootsAndDropsDead();
    } catch (Exception e) {
      check("valid prune keeps roots", false, e.toString());
    }
    try {
      badCrcStoredUnusedPayloadRefuses();
    } catch (Exception e) {
      check("bad-CRC STORED refuses", false, e.toString());
    }
    try {
      badCrcDeflatedUnusedPayloadRefuses();
    } catch (Exception e) {
      check("bad-CRC DEFLATED refuses", false, e.toString());
    }
    try {
      sourceSymlinkAliasRefuses();
    } catch (Exception e) {
      check("source symlink alias refuses", false, e.toString());
    }
    try {
      parentDirAliasRefuses();
    } catch (Exception e) {
      check("parent-dir alias refuses", false, e.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static Path scratch(String prefix) throws Exception {
    return Files.createTempDirectory(prefix);
  }

  private static void writeEntry(
      ZipOutputStream out, String name, byte[] payload, int method) throws Exception {
    ZipEntry entry = new ZipEntry(name);
    entry.setMethod(method);
    if (method == ZipEntry.STORED) {
      entry.setSize(payload.length);
      CRC32 crc = new CRC32();
      crc.update(payload);
      entry.setCrc(crc.getValue());
    }
    out.putNextEntry(entry);
    out.write(payload);
    out.closeEntry();
  }

  /** Minimal valid executable fixture with one dead binding and one dead static row. */
  private static Path writeFixture(Path dir, String fileName) throws Exception {
    Path jar = dir.resolve(fileName);
    try (ZipOutputStream out =
        new ZipOutputStream(Files.newOutputStream(jar))) {
      writeEntry(out, Pruner.ENTRY_PATH,
          ENTRY_JSON.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
      writeEntry(out, "hs/main/Main.class",
          MAIN_CLASS_PAYLOAD.getBytes(StandardCharsets.UTF_8), ZipEntry.STORED);
      writeEntry(out, "hs/main/Main.link.json",
          MAIN_LINK_JSON.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
      writeEntry(out, "NATIVE/native.json",
          NATIVE_PAYLOAD.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
      writeEntry(out, "NATIVE/unused-stored.bin",
          UNUSED_STORED_PAYLOAD.getBytes(StandardCharsets.UTF_8), ZipEntry.STORED);
      writeEntry(out, "NATIVE/unused-deflated.bin",
          UNUSED_DEFLATED_PAYLOAD.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
      writeEntry(out, "META-INF/ghcjvm/licenses/README.md",
          LICENSE_PAYLOAD.getBytes(StandardCharsets.UTF_8), ZipEntry.DEFLATED);
    }
    return jar;
  }

  private static String sha256Hex(byte[] bytes) throws Exception {
    byte[] digest = MessageDigest.getInstance("SHA-256").digest(bytes);
    StringBuilder sb = new StringBuilder(64);
    for (byte b : digest) {
      sb.append(Character.forDigit((b >> 4) & 0xF, 16));
      sb.append(Character.forDigit(b & 0xF, 16));
    }
    return sb.toString();
  }

  private static byte[] readAll(Path path) throws Exception {
    return Files.readAllBytes(path);
  }

  private static Map<String, Object> parseDoc(byte[] raw, String what) {
    Object value = CanonicalJson.parseCanonical(raw, what);
    if (!(value instanceof Map<?, ?> map)) {
      throw new PruneError(what + ": expected object");
    }
    @SuppressWarnings("unchecked")
    Map<String, Object> doc = (Map<String, Object>) map;
    return doc;
  }

  private static byte[] readEntry(Path jar, String name) throws Exception {
    try (ZipFile archive = new ZipFile(jar.toFile())) {
      Enumeration<? extends ZipEntry> entries = archive.entries();
      while (entries.hasMoreElements()) {
        ZipEntry info = entries.nextElement();
        if (info.getName().equals(name) && !info.isDirectory()) {
          try (InputStream in = archive.getInputStream(info)) {
            ByteArrayOutputStream out = new ByteArrayOutputStream();
            byte[] buffer = new byte[8192];
            int n;
            while ((n = in.read(buffer)) >= 0) {
              out.write(buffer, 0, n);
            }
            return out.toByteArray();
          }
        }
      }
    }
    throw new PruneError("missing entry " + name);
  }

  private static List<String> entryNames(Path jar) throws Exception {
    List<String> names = new ArrayList<>();
    try (ZipFile archive = new ZipFile(jar.toFile())) {
      Enumeration<? extends ZipEntry> entries = archive.entries();
      while (entries.hasMoreElements()) {
        names.add(entries.nextElement().getName());
      }
    }
    return names;
  }

  private static void validPruneKeepsRootsAndDropsDead() throws Exception {
    Path dir = scratch("ghcjvm-prune-regression-");
    Path source = writeFixture(dir, "program.jar");
    Path dest = dir.resolve("pruned.jar");
    String sha = sha256Hex(readAll(source));
    Map<String, Object> stats = Pruner.pruneProgramJar(source, dest, sha);

    byte[] linkRaw = readEntry(dest, "hs/main/Main.link.json");
    Map<String, Object> doc = parseDoc(linkRaw, "pruned link");
    Object bindingsRaw = doc.get("bindings");
    List<String> names = new ArrayList<>();
    if (bindingsRaw instanceof List<?> bindings) {
      for (Object binding : bindings) {
        if (binding instanceof Map<?, ?> bm && bm.get("id") instanceof Map<?, ?> id) {
          names.add(String.valueOf(id.get("name")));
        }
      }
    }
    check("valid prune keeps entry/leaf/static roots",
        names.contains("main") && names.contains("leaf") && names.contains("static"),
        String.valueOf(names));
    check("valid prune drops dead binding", !names.contains("dead"), String.valueOf(names));
    Object defsRaw = doc.get("static_defs");
    int defs = defsRaw instanceof List<?> list ? list.size() : -1;
    check("valid prune drops dead static row", defs == 1, "static_defs=" + defs);
    check("valid prune keeps imports", doc.get("imports") != null, "imports missing");
    check("valid prune keeps statics plan", doc.get("statics") != null, "statics missing");
    check("valid prune keeps constructors",
        doc.get("constructors") instanceof List<?> ctors && ctors.size() == 1,
        String.valueOf(doc.get("constructors")));

    check("valid prune preserves class payload",
        MAIN_CLASS_PAYLOAD.equals(new String(
            readEntry(dest, "hs/main/Main.class"), StandardCharsets.UTF_8)),
        "class payload changed");
    check("valid prune preserves native payload",
        NATIVE_PAYLOAD.equals(new String(
            readEntry(dest, "NATIVE/native.json"), StandardCharsets.UTF_8)),
        "native payload changed");
    check("valid prune preserves entry order",
        entryNames(source).equals(entryNames(dest)),
        entryNames(dest).toString());
    check("valid prune reports kept bindings",
        stats.get("kept_bindings").toString().equals("3"),
        String.valueOf(stats.get("kept_bindings")));
  }

  private static int localDataOffset(byte[] zip, String name) {
    byte[] target = name.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i + 30 < zip.length; i++) {
      if (zip[i] == 0x50 && zip[i + 1] == 0x4b && zip[i + 2] == 0x03 && zip[i + 3] == 0x04) {
        int fileNameLength = (zip[i + 26] & 0xFF) | ((zip[i + 27] & 0xFF) << 8);
        int extraLength = (zip[i + 28] & 0xFF) | ((zip[i + 29] & 0xFF) << 8);
        int base = i + 30;
        if (base + fileNameLength > zip.length) {
          continue;
        }
        boolean match = fileNameLength == target.length;
        for (int k = 0; match && k < target.length; k++) {
          if (zip[base + k] != target[k]) {
            match = false;
          }
        }
        if (match) {
          return base + fileNameLength + extraLength;
        }
      }
    }
    throw new PruneError("local header not found for " + name);
  }

  /** Flip one payload byte of {@code entryName} inside the raw archive bytes. */
  private static void corruptPayloadByte(Path jar, String entryName) throws Exception {
    byte[] raw = readAll(jar);
    int offset = localDataOffset(raw, entryName);
    raw[offset] = (byte) (raw[offset] ^ 0xFF);
    Files.write(jar, raw);
  }

  private static void badCrcStoredUnusedPayloadRefuses() throws Exception {
    Path dir = scratch("ghcjvm-prune-badcrc-stored-");
    Path source = writeFixture(dir, "program.jar");
    corruptPayloadByte(source, "NATIVE/unused-stored.bin");
    byte[] corrupted = readAll(source);
    String sha = sha256Hex(corrupted);
    Path dest = dir.resolve("pruned.jar");
    String message = null;
    try {
      Pruner.pruneProgramJar(source, dest, sha);
    } catch (PruneError e) {
      message = e.getMessage();
    }
    check("bad-CRC STORED refuses", message != null, "pruned without refusal");
    check("bad-CRC STORED attributes entry",
        message != null && message.contains("NATIVE/unused-stored.bin"),
        String.valueOf(message));
    check("bad-CRC STORED emits no output", !Files.exists(dest),
        "output exists: " + dest);
    check("bad-CRC STORED leaves refused input in place",
        java.util.Arrays.equals(corrupted, readAll(source)), "source changed");
  }

  private static void badCrcDeflatedUnusedPayloadRefuses() throws Exception {
    Path dir = scratch("ghcjvm-prune-badcrc-deflated-");
    Path source = writeFixture(dir, "program.jar");
    corruptPayloadByte(source, "NATIVE/unused-deflated.bin");
    String sha = sha256Hex(readAll(source));
    Path dest = dir.resolve("pruned.jar");
    String message = null;
    try {
      Pruner.pruneProgramJar(source, dest, sha);
    } catch (PruneError e) {
      message = e.getMessage();
    }
    check("bad-CRC DEFLATED refuses", message != null, "pruned without refusal");
    check("bad-CRC DEFLATED attributes entry",
        message != null && message.contains("NATIVE/unused-deflated.bin"),
        String.valueOf(message));
    check("bad-CRC DEFLATED emits no output", !Files.exists(dest),
        "output exists: " + dest);
  }

  private static void sourceSymlinkAliasRefuses() throws Exception {
    Path dir = scratch("ghcjvm-prune-alias-");
    Path original = writeFixture(dir, "original.jar");
    byte[] before = readAll(original);
    String sha = sha256Hex(before);
    Path alias = dir.resolve("alias.jar");
    try {
      Files.createSymbolicLink(alias, original.getFileName());
    } catch (UnsupportedOperationException e) {
      check("source symlink alias refuses", true, "symlinks unsupported, skipped");
      return;
    }
    String message = null;
    try {
      Pruner.pruneProgramJar(alias, original, sha);
    } catch (PruneError | java.io.IOException e) {
      message = e.getMessage();
    }
    check("source symlink alias refuses", message != null, "pruned without refusal");
    check("source symlink alias names identity",
        message != null && message.contains("different paths"),
        String.valueOf(message));
    check("source symlink alias leaves original byte-identical",
        java.util.Arrays.equals(before, readAll(original)), "original changed");
  }

  private static void parentDirAliasRefuses() throws Exception {
    Path dir = scratch("ghcjvm-prune-parent-alias-");
    Path realDir = dir.resolve("real");
    Files.createDirectories(realDir);
    Path original = writeFixture(realDir, "original.jar");
    byte[] before = readAll(original);
    String sha = sha256Hex(before);
    Path aliasDir = dir.resolve("aliasdir");
    try {
      Files.createSymbolicLink(aliasDir, realDir.getFileName());
    } catch (UnsupportedOperationException e) {
      check("parent-dir alias refuses", true, "symlinks unsupported, skipped");
      return;
    }
    Path dest = aliasDir.resolve("original.jar");
    String message = null;
    try {
      Pruner.pruneProgramJar(original, dest, sha);
    } catch (PruneError | java.io.IOException e) {
      message = e.getMessage();
    }
    check("parent-dir alias refuses", message != null, "pruned without refusal");
    check("parent-dir alias names identity",
        message != null && message.contains("different paths"),
        String.valueOf(message));
    check("parent-dir alias leaves original byte-identical",
        java.util.Arrays.equals(before, readAll(original)), "original changed");
  }
}
