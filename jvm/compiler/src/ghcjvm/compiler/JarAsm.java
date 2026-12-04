// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.io.BufferedOutputStream;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.stream.Stream;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/**
 * Executable-JAR assembly for Goal 0028 packaging queue 1.
 *
 * <p>Layout assembled by {@link #assemble}:
 *
 * <ul>
 *   <li>generated classes and per-module {@code .link.json} files from the
 *       classes dir, under their produced relative paths;
 *   <li>RTS classes from the RTS dir, under their own paths;
 *   <li>dependency jars merged under their own paths (no shading or
 *       relocation), subject to the dependency rules below;
 *   <li>{@code META-INF/ghcjvm/entry.json} from the given
 *       {@link EntryRecord};
 *   <li>the prim-bounds marker ({@link Main#CHECK_PRIM_BOUNDS_MARKER}) as
 *       staged bytes when the program stage carries it (only present when
 *       the compile carried {@code --check-prim-bounds});
 *   <li>{@code META-INF/ghcjvm/native.json} as opaque passthrough bytes when
 *       the native dir supplies a top-level {@code native.json} file;
 *   <li>every other native-dir file as opaque passthrough bytes under
 *       {@code NATIVE/};
 *   <li>a fixed manifest (see {@link #manifestBytes}) as the first entry.
 * </ul>
 *
 * <p>Rebuilds are byte-identical: entries after the manifest are sorted by
 * name, every entry carries the fixed DOS timestamp {@value #ENTRY_TIME}
 * (set without timezone conversion, so bytes agree across timezones), and
 * no build-varying bytes (such as a JDK release in {@code Created-By}) are
 * emitted.
 *
 * <p>Dependency rules (foreign jars are merged, not trusted blindly):
 *
 * <ul>
 *   <li>the dependency manifest is skipped: ours replaces it;
 *   <li>jar signing material ({@code META-INF/*.SF}, {@code *.DSA},
 *       {@code *.RSA}, {@code *.EC}, any case) is stripped, because it
 *       signs the replaced manifest and would fail verification as stale
 *       metadata;
 *   <li>{@code module-info.class} (root or versioned) is stripped: the
 *       executable launches via {@code Main-Class} on the classpath, and a
 *       dependency module descriptor would corrupt the launch module graph
 *       once multi-release resolution applies;
 *   <li>multi-release versioned content ({@code META-INF/versions/<n>/},
 *       {@code n >= 9}) is admitted under its own path, and the manifest
 *       sets {@code Multi-Release: true} so versioned classes activate;
 *   <li>every other entry (library classes, {@code META-INF/services/},
 *       license and notice resources) is preserved byte-exactly under its
 *       own path, so provenance travels with the bytes.
 * </ul>
 *
 * <p>Placement rules, refused loudly: no duplicate zip entries across any
 * sources; every entry name is a rooted relative path (no absolute path, no
 * {@code ..}, no backslash); no {@code .class} entry under {@code NATIVE/};
 * a {@code .class} entry under {@code META-INF/} is admitted only for
 * multi-release versioned classes ({@code META-INF/versions/<n>/} with
 * numeric {@code n >= 9}).
 *
 * <p>This differs deliberately from the Goal 0024 beside-layout recorded in
 * {@code nix/bcprov-1.83.nix} ("upstream JAR used intact beside the RTS"):
 * the executable jar merges dependency classes into one signed-by-nobody
 * artifact (manifest replaced, signing and module metadata stripped,
 * multi-release preserved) instead of placing the signed jar intact
 * beside it.
 */
public final class JarAsm {
  private JarAsm() {}

  /** The integrator-wired launcher class pinned as {@code Main-Class}. */
  public static final String MAIN_CLASS = "ghcjvm.rts.JarMain";

  /** Fixed {@code Created-By} value: no build-varying bytes. */
  public static final String CREATED_BY = "ghcjvm JarAsm";

  /** Fixed manifest {@code Specification-Version}. */
  public static final String SPEC_VERSION = "0.1";

  /** Manifest native access so JDK 25 FFM needs no re-exec for native access. */
  public static final String ENABLE_NATIVE_ACCESS = "ALL-UNNAMED";

  /** The manifest activates multi-release versioned classes. */
  public static final String MULTI_RELEASE = "true";

  /** Fixed jar entry DOS time: 2000-01-01T00:00, no timezone conversion. */
  public static final LocalDateTime ENTRY_TIME = LocalDateTime.of(2000, 1, 1, 0, 0);

  /** Manifest entry path, always written first. */
  public static final String MANIFEST_PATH = "META-INF/MANIFEST.MF";

  /** Native-manifest entry path (opaque passthrough when supplied). */
  public static final String NATIVE_JSON_PATH = "META-INF/ghcjvm/native.json";

  /** Native-asset entry prefix (opaque passthrough when supplied). */
  public static final String NATIVE_PREFIX = "NATIVE/";

  /** The native dir file that maps to {@value #NATIVE_JSON_PATH}. */
  public static final String NATIVE_JSON_FILE = "native.json";

  /**
   * License-text entry prefix (readable declared license resources),
   * alongside the other {@code META-INF/ghcjvm/} launcher metadata.
   */
  public static final String LICENSES_PREFIX = "META-INF/ghcjvm/licenses/";

  /** Exact manifest bytes: fixed order, CRLF, trailing blank line. */
  public static byte[] manifestBytes() {
    String text = "Manifest-Version: 1.0\r\n"
        + "Main-Class: " + MAIN_CLASS + "\r\n"
        + "Created-By: " + CREATED_BY + "\r\n"
        + "Specification-Version: " + SPEC_VERSION + "\r\n"
        + "Multi-Release: " + MULTI_RELEASE + "\r\n"
        + "Enable-Native-Access: " + ENABLE_NATIVE_ACCESS + "\r\n"
        + "\r\n";
    return text.getBytes(StandardCharsets.UTF_8);
  }

  /**
   * Assemble an executable jar.
   *
   * @param classesDir generated classes and per-module {@code .link.json}
   *     files (must exist and contribute at least one {@code .class})
   * @param rtsDir RTS classes (must exist and contribute at least one
   *     {@code .class})
   * @param depJars dependency jars merged under their own paths (null is
   *     empty)
   * @param entry the validated program-entry record
   * @param nativeDirOrNull native inputs (null is absent): a top-level
   *     {@code native.json} maps to {@value #NATIVE_JSON_PATH} and every
   *     other file maps under {@code NATIVE/}; a present-but-empty dir is
   *     refused
   * @param outJar output jar path (parent directories are created; written
   *     via a sibling temp file and an atomic move)
   * @throws IOException if an input file cannot be read or the output cannot
   *     be written
   * @throws IllegalStateException naming the gap if an input is missing,
   *     empty where content is required, duplicated, unreadable as a jar, or
   *     placed outside the rooted trees
   */
  public static void assemble(
      Path classesDir,
      Path rtsDir,
      List<Path> depJars,
      EntryRecord entry,
      Path nativeDirOrNull,
      Path outJar)
      throws IOException {
    assemble(classesDir, rtsDir, depJars, entry, nativeDirOrNull, null, outJar);
  }

  /**
   * Assemble an executable jar, additionally merging readable license texts.
   *
   * @param licensesDirOrNull license inputs (null is absent): every file
   *     maps under {@value #LICENSES_PREFIX} preserving its relative path;
   *     a present-but-empty dir is refused
   */
  public static void assemble(
      Path classesDir,
      Path rtsDir,
      List<Path> depJars,
      EntryRecord entry,
      Path nativeDirOrNull,
      Path licensesDirOrNull,
      Path outJar)
      throws IOException {
    if (entry == null) {
      throw new IllegalStateException(
          "jarasm: entry is missing (an EntryRecord for the GHC main identity is required)");
    }
    if (outJar == null) {
      throw new IllegalStateException("jarasm: output jar path is missing");
    }
    Map<String, byte[]> entries = new TreeMap<>();
    Map<String, String> sources = new LinkedHashMap<>();
    List<Path> deps = depJars == null ? List.of() : depJars;

    Map<String, byte[]> generated = readTree(requireDir(classesDir, "classes dir"), "classes dir");
    if (generated.keySet().stream().noneMatch(name -> name.endsWith(".class"))) {
      throw new IllegalStateException(
          "jarasm: empty class set (no .class files under " + classesDir + ")");
    }
    putAll(entries, sources, generated, "classes dir " + classesDir);

    Map<String, byte[]> rts = readTree(requireDir(rtsDir, "rts dir"), "rts dir");
    if (rts.keySet().stream().noneMatch(name -> name.endsWith(".class"))) {
      throw new IllegalStateException(
          "jarasm: rts dir contributes no classes (no .class files under " + rtsDir + ")");
    }
    putAll(entries, sources, rts, "rts dir " + rtsDir);

    for (Path dep : deps) {
      if (dep == null) {
        throw new IllegalStateException("jarasm: dep jar list contains a missing path");
      }
      putAll(entries, sources, readDepJar(dep), "dep jar " + dep);
    }

    if (nativeDirOrNull != null) {
      Path nativeDir = requireDir(nativeDirOrNull, "native dir");
      Map<String, byte[]> mapped = mapNativeTree(readTree(nativeDir, "native dir"));
      if (mapped.isEmpty()) {
        throw new IllegalStateException(
            "jarasm: native dir is present but empty: " + nativeDirOrNull);
      }
      putAll(entries, sources, mapped, "native dir " + nativeDirOrNull);
    }

    if (licensesDirOrNull != null) {
      Path licensesDir = requireDir(licensesDirOrNull, "licenses dir");
      Map<String, byte[]> files = readTree(licensesDir, "licenses dir");
      if (files.isEmpty()) {
        throw new IllegalStateException(
            "jarasm: licenses dir is present but empty: " + licensesDirOrNull);
      }
      Map<String, byte[]> mapped = new TreeMap<>();
      for (Map.Entry<String, byte[]> e : files.entrySet()) {
        mapped.put(LICENSES_PREFIX + e.getKey(), e.getValue());
      }
      putAll(entries, sources, mapped, "licenses dir " + licensesDirOrNull);
    }

    putOne(entries, sources, EntryRecord.ENTRY_PATH, entry.toJsonBytes(), "entry record");
    if (entries.containsKey(MANIFEST_PATH)) {
      throw new IllegalStateException("jarasm: duplicate zip entry \"" + MANIFEST_PATH + "\" (from "
          + sources.get(MANIFEST_PATH) + " and from the assembled manifest)");
    }

    for (String name : entries.keySet()) {
      checkClassPlacement(name);
    }

    Path parent = outJar.toAbsolutePath().getParent();
    if (parent == null) {
      throw new IllegalStateException("jarasm: output jar has no parent directory: " + outJar);
    }
    Files.createDirectories(parent);
    // Unique owned temp beside the destination: a fixed ".tmp" sibling
    // collides across concurrent builds and can resurrect a stale
    // partial jar on retry. createTempFile fails closed when the
    // directory is missing or unwritable, before any byte is written.
    Path tmp =
        Files.createTempFile(parent, outJar.getFileName() + ".", ".tmp");
    try {
      // Buffered file sink for the zip stream: a real assembly merges
      // thousands of entries (RTS classes plus dependency jars), and an
      // unbuffered file channel pays a sub-kilobyte write syscall per
      // deflate flush -- ~20s wall on a real RTS+bcprov install against
      // a 30s per-test compile deadline. Buffering changes only write
      // chunking, never entry bytes, order, times, or level, so the
      // artifact stays byte-identical while every lane (cold child and
      // resident in-process) drops the stall.
      try (OutputStream os = Files.newOutputStream(tmp);
          OutputStream buffered = new BufferedOutputStream(os, 1 << 20);
          ZipOutputStream zip = new ZipOutputStream(buffered)) {
        writeEntry(zip, MANIFEST_PATH, manifestBytes());
        for (Map.Entry<String, byte[]> e : entries.entrySet()) {
          writeEntry(zip, e.getKey(), e.getValue());
        }
      }
      Files.move(tmp, outJar, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
    } catch (IOException | RuntimeException e) {
      try {
        Files.deleteIfExists(tmp);
      } catch (IOException suppressed) {
        e.addSuppressed(suppressed);
      }
      throw e;
    }
  }

  /**
   * List every entry name stored in {@code jar}, sorted. Duplicates, if a
   * foreign jar holds any, are listed once per occurrence.
   */
  public static List<String> verify(Path jar) throws IOException {
    if (jar == null) {
      throw new IOException("jarasm: missing jar path");
    }
    List<String> names = new ArrayList<>();
    try (ZipFile zip = new ZipFile(jar.toFile())) {
      var entries = zip.entries();
      while (entries.hasMoreElements()) {
        names.add(entries.nextElement().getName());
      }
    }
    names.sort(Comparator.naturalOrder());
    return names;
  }

  private static void writeEntry(ZipOutputStream zip, String name, byte[] bytes) throws IOException {
    ZipEntry entry = new ZipEntry(name);
    entry.setTimeLocal(ENTRY_TIME);
    zip.putNextEntry(entry);
    zip.write(bytes);
    zip.closeEntry();
  }

  private static Path requireDir(Path dir, String what) {
    if (dir == null) {
      throw new IllegalStateException("jarasm: " + what + " is missing (no path given)");
    }
    if (!Files.exists(dir)) {
      throw new IllegalStateException("jarasm: " + what + " is missing: " + dir);
    }
    if (!Files.isDirectory(dir)) {
      throw new IllegalStateException("jarasm: " + what + " is not a directory: " + dir);
    }
    return dir;
  }

  /** Read a stage dir as entry name to bytes, keyed by unix relative path. */
  private static Map<String, byte[]> readTree(Path dir, String what) throws IOException {
    Map<String, byte[]> out = new TreeMap<>();
    try (Stream<Path> walk = Files.walk(dir)) {
      for (Path file : walk.sorted().toList()) {
        if (!Files.isRegularFile(file)) {
          continue;
        }
        String name = unixRelativized(dir, file);
        checkRooted(name, what + " " + dir);
        if (out.put(name, Files.readAllBytes(file)) != null) {
          throw new IllegalStateException(
              "jarasm: duplicate zip entry \"" + name + "\" (twice from " + what + " " + dir + ")");
        }
      }
    }
    return out;
  }

  /** Map native-dir files: top-level {@code native.json} aside, the rest under {@code NATIVE/}. */
  private static Map<String, byte[]> mapNativeTree(Map<String, byte[]> files) {
    Map<String, byte[]> out = new TreeMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      String name = e.getKey();
      if (name.equals(NATIVE_JSON_FILE)) {
        out.put(NATIVE_JSON_PATH, e.getValue());
      } else {
        out.put(NATIVE_PREFIX + name, e.getValue());
      }
    }
    return out;
  }

  /**
   * Read a dependency jar as entry name to bytes: dirs, the dependency
   * manifest, stale signing material, and dependency module descriptors
   * are skipped; everything else merges under its own path.
   */
  private static Map<String, byte[]> readDepJar(Path dep) {
    if (!Files.isRegularFile(dep)) {
      throw new IllegalStateException("jarasm: unreadable dep jar: " + dep + " (missing file)");
    }
    Map<String, byte[]> out = new TreeMap<>();
    try (ZipFile jar = new ZipFile(dep.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        ZipEntry entry = entries.nextElement();
        String name = entry.getName();
        if (entry.isDirectory()) {
          continue;
        }
        checkRooted(name, "dep jar " + dep);
        String canonical = normalizeEntryName(name, "dep jar " + dep);
        if (canonical.equals(MANIFEST_PATH) || isStaleSignature(canonical) || isModuleInfo(canonical)) {
          continue;
        }
        if (out.containsKey(canonical)) {
          throw new IllegalStateException("jarasm: duplicate zip entry \"" + canonical
              + "\" (twice from dep jar " + dep + ")");
        }
        try (var in = jar.getInputStream(entry)) {
          out.put(canonical, in.readAllBytes());
        }
      }
    } catch (IllegalStateException e) {
      throw e;
    } catch (IOException e) {
      throw new IllegalStateException("jarasm: unreadable dep jar: " + dep + " (" + e + ")");
    }
    return out;
  }

  private static void putAll(
      Map<String, byte[]> entries, Map<String, String> sources, Map<String, byte[]> more,
      String source) {
    for (Map.Entry<String, byte[]> e : more.entrySet()) {
      putOne(entries, sources, e.getKey(), e.getValue(), source);
    }
  }

  private static void putOne(
      Map<String, byte[]> entries, Map<String, String> sources, String name, byte[] bytes,
      String source) {
    String first = sources.putIfAbsent(name, source);
    if (first != null) {
      throw new IllegalStateException("jarasm: duplicate zip entry \"" + name + "\" (from " + first
          + " and from " + source + ")");
    }
    entries.put(name, bytes);
  }

  private static String unixRelativized(Path root, Path file) {
    String rel = root.relativize(file).toString().replace(java.io.File.separatorChar, '/');
    return rel;
  }

  /**
   * Normalize an external zip entry name: resolve {@code .} segments and
   * redundant separators so aliases share one canonical identity.
   * Absolute paths, backslashes, and {@code ..} segments are refused
   * upstream by {@link #checkRooted}; an entry that normalizes to
   * nothing (for example {@code "."}) is refused here. Callers must
   * normalize before any duplicate tracking, so two spellings of one
   * path refuse as duplicates instead of silently aliasing.
   */
  static String normalizeEntryName(String name, String source) {
    String[] parts = name.split("/", -1);
    ArrayList<String> kept = new ArrayList<>(parts.length);
    for (String part : parts) {
      if (part.isEmpty() || part.equals(".")) {
        continue;
      }
      kept.add(part);
    }
    if (kept.isEmpty()) {
      throw new IllegalStateException("jarasm: entry name is empty after normalization: \"" + name
          + "\" (from " + source + ")");
    }
    return String.join("/", kept);
  }

  /** Jar signing material under {@code META-INF/}: stale once our manifest replaces the signed one. */
  private static boolean isStaleSignature(String name) {
    if (!name.startsWith("META-INF/")) {
      return false;
    }
    int dot = name.lastIndexOf('.');
    if (dot < 0) {
      return false;
    }
    return switch (name.substring(dot + 1).toUpperCase(java.util.Locale.ROOT)) {
      case "SF", "DSA", "RSA", "EC" -> true;
      default -> false;
    };
  }

  /** A dependency module descriptor: root or multi-release versioned. */
  private static boolean isModuleInfo(String name) {
    return name.equals("module-info.class") || name.endsWith("/module-info.class");
  }

  /**
   * Refuse a {@code .class} entry outside the rooted class tree or the
   * multi-release versioned tree.
   */
  private static void checkClassPlacement(String name) {
    if (!name.endsWith(".class")) {
      return;
    }
    if (name.startsWith(NATIVE_PREFIX)) {
      throw new IllegalStateException(
          "jarasm: .class outside the rooted class tree: \"" + name + "\"");
    }
    if (name.startsWith("META-INF/") && !isVersionedClass(name)) {
      throw new IllegalStateException("jarasm: .class outside the rooted class tree: \"" + name
          + "\" (META-INF .class is admitted only under META-INF/versions/<n>/, n >= 9)");
    }
  }

  /** A multi-release versioned class: {@code META-INF/versions/<n>/...} with numeric {@code n >= 9}. */
  private static boolean isVersionedClass(String name) {
    String[] parts = name.split("/", -1);
    if (parts.length < 4 || !parts[0].equals("META-INF") || !parts[1].equals("versions")) {
      return false;
    }
    try {
      return Integer.parseInt(parts[2]) >= 9;
    } catch (NumberFormatException e) {
      return false;
    }
  }

  /** Refuse an entry name that is not a rooted relative path. */
  private static void checkRooted(String name, String source) {
    boolean escapes = name.isEmpty()
        || name.startsWith("/")
        || name.contains("\\")
        || List.of(name.split("/", -1)).contains("..");
    if (escapes) {
      throw new IllegalStateException(
          "jarasm: entry name escapes the jar root: \"" + name + "\" (from " + source + ")");
    }
  }
}
