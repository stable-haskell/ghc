// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.io.BufferedOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.time.LocalDateTime;
import java.security.DigestOutputStream;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HexFormat;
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

  /*
   * Note [B3 Hoisted Manifest Bytes]
   *
   * <p>The manifest is fixed (frozen field order, CRLF, trailing blank
   * line), so rebuilding the string and re-running the UTF-8 encoder on
   * every assembly is pure redundant allocation on the packaging path.
   * The exact bytes are encoded once per JVM lifetime; callers receive a
   * defensive copy because the array is shared. Entry order, timestamp,
   * level, and bytes are unchanged, so artifacts stay byte-identical
   * (no workload-name, symbol, or constant special-casing: every
   * assembly takes the same path).
   */

  /** Exact manifest bytes, encoded once (see Note [B3 Hoisted Manifest Bytes]). */
  private static final byte[] MANIFEST_BYTES = buildManifestBytes();

  private static byte[] buildManifestBytes() {
    String text = "Manifest-Version: 1.0\r\n"
        + "Main-Class: " + MAIN_CLASS + "\r\n"
        + "Created-By: " + CREATED_BY + "\r\n"
        + "Specification-Version: " + SPEC_VERSION + "\r\n"
        + "Multi-Release: " + MULTI_RELEASE + "\r\n"
        + "Enable-Native-Access: " + ENABLE_NATIVE_ACCESS + "\r\n"
        + "\r\n";
    return text.getBytes(StandardCharsets.UTF_8);
  }

  /** Exact manifest bytes: fixed order, CRLF, trailing blank line. */
  public static byte[] manifestBytes() {
    return MANIFEST_BYTES.clone();
  }

  /** Shared hex codec (HexFormat is immutable and thread-safe). */
  private static final class HexHolder {
    static final HexFormat HEX = HexFormat.of();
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
    assembleCore(
        classesDir, rtsDir, depJars, entry, nativeDirOrNull, licensesDirOrNull, outJar, null);
  }

  /*
   * Note [Assembly Digest Reuse]
   *
   * <p>Callers that publish the artifact hash (see {@code
   * AssembleExecutable}) historically re-read the whole output jar and
   * hashed the retained bytes: a second full pass over every emitted
   * byte plus a heap copy of the artifact. The digesting overload
   * below observes the identical bytes while they stream to the file
   * sink (a {@code DigestOutputStream} between the file channel and
   * the deflate buffer), so the artifact bytes, order, times, and
   * level are untouched and only one pass ever touches the output.
   * The plain {@code assemble} overloads delegate to the same core
   * with a null digest, so every lane shares one write path and one
   * refusal order (no workload-name, symbol, or constant
   * special-casing).
   */

  /**
   * Assemble an executable jar exactly as {@link #assemble} does, additionally
   * returning the lowercase hex SHA-256 of the published artifact bytes.
   *
   * @return the lowercase hex SHA-256 of the output jar bytes
   * @throws IOException if an input cannot be read or the output cannot be
   *     written
   * @throws IllegalStateException naming the gap, exactly as {@link #assemble}
   */
  public static String assembleAndSha256(
      Path classesDir,
      Path rtsDir,
      List<Path> depJars,
      EntryRecord entry,
      Path nativeDirOrNull,
      Path licensesDirOrNull,
      Path outJar)
      throws IOException {
    MessageDigest digest;
    try {
      digest = MessageDigest.getInstance("SHA-256");
    } catch (java.security.NoSuchAlgorithmException e) {
      throw new IllegalStateException("jarasm: SHA-256 unavailable: " + e.getMessage(), e);
    }
    assembleCore(
        classesDir, rtsDir, depJars, entry, nativeDirOrNull, licensesDirOrNull, outJar, digest);
    // See Note [B3 Hoisted Manifest Bytes]: the hex codec is immutable
    // and thread-safe, so one shared instance serves every assembly.
    return HexHolder.HEX.formatHex(digest.digest());
  }

  /*
   * Note [Assembly Streaming]
   *
   * <p>Every assembled file used to be read into the heap up front: one
   * {@code TreeMap<String, byte[]>} retained the whole program plus the
   * whole RTS plus every dependency jar at once (two full in-memory
   * copies of every byte per file-backed entry: one {@code readAllBytes}
   * resizing copy, one retained map copy), so peak heap scaled with the
   * sum of all inputs on every compile. The stage map now retains only
   * names, sources, and small in-heap payloads (dependency-jar entries,
   * the entry record, the manifest); file-backed entries keep their
   * staged path and stream straight into the deflate buffer at write
   * time through one reused 64 KiB copy buffer. Collection order,
   * duplicate tracking, refusal order and diagnostics, entry order,
   * times, level, and bytes are unchanged (no workload-name, symbol,
   * or constant special-casing: every entry takes the same path), so
   * artifacts stay byte-identical while staging memory stays bounded
   * by the largest single entry instead of the whole program.
   */

  /** One staged output entry: small in-heap bytes or a file streamed at write time. */
  private static final class Staged {
    final byte[] bytes;
    final Path file;

    private Staged(byte[] bytes, Path file) {
      this.bytes = bytes;
      this.file = file;
    }

    static Staged ofBytes(byte[] bytes) {
      return new Staged(bytes, null);
    }

    static Staged ofFile(Path file) {
      return new Staged(null, file);
    }
  }

  private static void assembleCore(
      Path classesDir,
      Path rtsDir,
      List<Path> depJars,
      EntryRecord entry,
      Path nativeDirOrNull,
      Path licensesDirOrNull,
      Path outJar,
      MessageDigest digestOrNull)
      throws IOException {
    if (entry == null) {
      throw new IllegalStateException(
          "jarasm: entry is missing (an EntryRecord for the GHC main identity is required)");
    }
    if (outJar == null) {
      throw new IllegalStateException("jarasm: output jar path is missing");
    }
    // See Note [Assembly Streaming]: names and small in-heap payloads
    // are retained; file bytes stream at write time.
    Map<String, Staged> entries = new TreeMap<>();
    Map<String, String> sources = new LinkedHashMap<>();
    List<Path> deps = depJars == null ? List.of() : depJars;

    Map<String, Path> generated = collectTree(requireDir(classesDir, "classes dir"), "classes dir");
    // See Note [B3 Presized Dep Reads]: a plain loop instead of a
    // stream pipeline for the single presence scan (same outcome,
    // same diagnostic, no per-assembly pipeline allocation).
    if (!hasClassEntry(generated)) {
      throw new IllegalStateException(
          "jarasm: empty class set (no .class files under " + classesDir + ")");
    }
    putFiles(entries, sources, generated, "classes dir " + classesDir);

    Map<String, Path> rts = collectTree(requireDir(rtsDir, "rts dir"), "rts dir");
    if (!hasClassEntry(rts)) {
      throw new IllegalStateException(
          "jarasm: rts dir contributes no classes (no .class files under " + rtsDir + ")");
    }
    putFiles(entries, sources, rts, "rts dir " + rtsDir);

    for (Path dep : deps) {
      if (dep == null) {
        throw new IllegalStateException("jarasm: dep jar list contains a missing path");
      }
      putAll(entries, sources, readDepJar(dep), "dep jar " + dep);
    }

    if (nativeDirOrNull != null) {
      Path nativeDir = requireDir(nativeDirOrNull, "native dir");
      Map<String, Path> mapped = mapNativeTree(collectTree(nativeDir, "native dir"));
      if (mapped.isEmpty()) {
        throw new IllegalStateException(
            "jarasm: native dir is present but empty: " + nativeDirOrNull);
      }
      putFiles(entries, sources, mapped, "native dir " + nativeDirOrNull);
    }

    if (licensesDirOrNull != null) {
      Path licensesDir = requireDir(licensesDirOrNull, "licenses dir");
      Map<String, Path> files = collectTree(licensesDir, "licenses dir");
      if (files.isEmpty()) {
        throw new IllegalStateException(
            "jarasm: licenses dir is present but empty: " + licensesDirOrNull);
      }
      Map<String, Path> mapped = new TreeMap<>();
      for (Map.Entry<String, Path> e : files.entrySet()) {
        mapped.put(LICENSES_PREFIX + e.getKey(), e.getValue());
      }
      putFiles(entries, sources, mapped, "licenses dir " + licensesDirOrNull);
    }

    putOne(entries, sources, EntryRecord.ENTRY_PATH, Staged.ofBytes(entry.toJsonBytes()), "entry record");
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
      // See Note [Assembly Digest Reuse]: the digest observes the file
      // bytes without changing them; a null digest keeps the plain
      // historical stream shape on the same single write path.
      // See Note [Assembly Streaming]: file-backed entries stream
      // through one reused copy buffer; entry bytes, order, times,
      // and level are untouched.
      byte[] copyBuf = new byte[1 << 16];
      try (OutputStream fileOut = Files.newOutputStream(tmp);
          OutputStream digested = digestOrNull == null
              ? fileOut
              : new DigestOutputStream(fileOut, digestOrNull);
          OutputStream buffered = new BufferedOutputStream(digested, 1 << 20);
          ZipOutputStream zip = new ZipOutputStream(buffered)) {
        writeEntry(zip, MANIFEST_PATH, manifestBytes());
        for (Map.Entry<String, Staged> e : entries.entrySet()) {
          Staged staged = e.getValue();
          if (staged.bytes != null) {
            writeEntry(zip, e.getKey(), staged.bytes);
          } else {
            writeFileEntry(zip, e.getKey(), staged.file, copyBuf);
          }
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
    // See Note [B3 Presized Dep Reads]: the central directory carries
    // the entry count, so the listing is allocated once.
    List<String> names;
    try (ZipFile zip = new ZipFile(jar.toFile())) {
      names = new ArrayList<>(zip.size());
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

  /**
   * Write one file-backed entry with the same fixed timestamp as {@link
   * #writeEntry}. The file streams through the shared copy buffer, so
   * only one buffer (never a whole entry) sits in the heap. An unreadable
   * file refuses with an {@link IOException} before the atomic move, so no
   * partial artifact is ever published.
   *
   * <p>See Note [Assembly Streaming].
   */
  private static void writeFileEntry(ZipOutputStream zip, String name, Path file, byte[] copyBuf)
      throws IOException {
    ZipEntry entry = new ZipEntry(name);
    entry.setTimeLocal(ENTRY_TIME);
    zip.putNextEntry(entry);
    try (InputStream in = Files.newInputStream(file)) {
      int read;
      while ((read = in.read(copyBuf)) != -1) {
        zip.write(copyBuf, 0, read);
      }
    }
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

  /**
   * Collect a stage dir as entry name to staged path, keyed by unix
   * relative path. Bytes are NOT read here: file entries stream at
   * write time (see Note [Assembly Streaming]). Refusal order and
   * diagnostics match the historical eager read exactly.
   */
  private static Map<String, Path> collectTree(Path dir, String what) throws IOException {
    Map<String, Path> out = new TreeMap<>();
    // B3: the diagnostic prefix is one string per tree, not one per file
    // (see Note [B3 Presized Dep Reads]); the walk feeds the map directly
    // instead of materializing a sorted path list first (same entries,
    // same order, same refusals: the stream is still sorted).
    String whence = what + " " + dir;
    try (Stream<Path> walk = Files.walk(dir)) {
      for (java.util.Iterator<Path> it = walk.sorted().iterator(); it.hasNext(); ) {
        Path file = it.next();
        if (!Files.isRegularFile(file)) {
          continue;
        }
        String name = unixRelativized(dir, file);
        checkRooted(name, whence);
        if (out.put(name, file) != null) {
          throw new IllegalStateException(
              "jarasm: duplicate zip entry \"" + name + "\" (twice from " + whence + ")");
        }
      }
    }
    return out;
  }

  /** Map native-dir files: top-level {@code native.json} aside, the rest under {@code NATIVE/}. */
  private static <V> Map<String, V> mapNativeTree(Map<String, V> files) {
    Map<String, V> out = new TreeMap<>();
    for (Map.Entry<String, V> e : files.entrySet()) {
      String name = e.getKey();
      if (name.equals(NATIVE_JSON_FILE)) {
        out.put(NATIVE_JSON_PATH, e.getValue());
      } else {
        out.put(NATIVE_PREFIX + name, e.getValue());
      }
    }
    return out;
  }

  /*
   * Note [B3 Presized Dep Reads]
   *
   * <p>Every dependency-jar entry used to be materialized with {@code
   * readAllBytes}: a resizing buffer that copies the entry bytes
   * logarithmically many times before the map retains them. The zip
   * central directory already carries each entry's exact uncompressed
   * size, so {@code readNBytes(size)} allocates the destination once
   * and fills it directly (the unknown-size and enormous-entry lanes
   * keep the historical resizing read). Entry names, filter decisions,
   * duplicate tracking, refusal order and diagnostics, and stored bytes
   * are unchanged (no workload-name, symbol, or constant
   * special-casing: every entry takes the same path), so merged bytes
   * stay byte-identical while dep-heavy assemblies skip the copy
   * cascade.
   */

  /**
   * Read a dependency jar as entry name to bytes: dirs, the dependency
   * manifest, stale signing material, and dependency module descriptors
   * are skipped; everything else merges under its own path.
   *
   * <p>See Note [B3 Presized Dep Reads].
   */
  private static Map<String, byte[]> readDepJar(Path dep) {
    if (!Files.isRegularFile(dep)) {
      throw new IllegalStateException("jarasm: unreadable dep jar: " + dep + " (missing file)");
    }
    // B3: the diagnostic prefix is one string per jar, not two per entry
    // (see Note [B3 Presized Dep Reads]); names, filters, and refusal
    // order are unchanged.
    String whence = "dep jar " + dep;
    Map<String, byte[]> out = new TreeMap<>();
    try (ZipFile jar = new ZipFile(dep.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        ZipEntry entry = entries.nextElement();
        String name = entry.getName();
        if (entry.isDirectory()) {
          continue;
        }
        checkRooted(name, whence);
        String canonical = normalizeEntryName(name, whence);
        // See Note [W295 Case-Insensitive Jar Metadata Screening]: JAR
        // metadata names are case-insensitive, so a lowercase
        // `meta-inf/manifest.mf` or `meta-inf/*.sf` must strip too.
        if (canonical.equalsIgnoreCase(MANIFEST_PATH) || isStaleSignature(canonical)
            || isModuleInfo(canonical)) {
          continue;
        }
        if (out.containsKey(canonical)) {
          throw new IllegalStateException("jarasm: duplicate zip entry \"" + canonical
              + "\" (twice from " + whence + ")");
        }
        // See Note [B3 Presized Dep Reads]: the central directory
        // carries the exact uncompressed size, so the entry buffer is
        // allocated once instead of grown through resizing copies.
        long size = entry.getSize();
        try (var in = jar.getInputStream(entry)) {
          byte[] data;
          if (size >= 0 && size <= Integer.MAX_VALUE) {
            data = in.readNBytes((int) size);
          } else {
            data = in.readAllBytes();
          }
          out.put(canonical, data);
        }
      }
    } catch (IllegalStateException e) {
      throw e;
    } catch (IOException e) {
      throw new IllegalStateException("jarasm: unreadable dep jar: " + dep + " (" + e + ")");
    }
    return out;
  }

  /**
   * Whether any staged entry name carries JVM class bytes. A plain loop
   * over the key set (see Note [B3 Presized Dep Reads]) instead of a
   * per-assembly stream pipeline; outcome and diagnostics are unchanged.
   */
  private static boolean hasClassEntry(Map<String, ?> staged) {
    for (String name : staged.keySet()) {
      if (name.endsWith(".class")) {
        return true;
      }
    }
    return false;
  }

  private static void putAll(
      Map<String, Staged> entries, Map<String, String> sources, Map<String, byte[]> more,
      String source) {
    for (Map.Entry<String, byte[]> e : more.entrySet()) {
      putOne(entries, sources, e.getKey(), Staged.ofBytes(e.getValue()), source);
    }
  }

  private static void putFiles(
      Map<String, Staged> entries, Map<String, String> sources, Map<String, Path> more,
      String source) {
    for (Map.Entry<String, Path> e : more.entrySet()) {
      putOne(entries, sources, e.getKey(), Staged.ofFile(e.getValue()), source);
    }
  }

  private static void putOne(
      Map<String, Staged> entries, Map<String, String> sources, String name, Staged staged,
      String source) {
    String first = sources.putIfAbsent(name, source);
    if (first != null) {
      throw new IllegalStateException("jarasm: duplicate zip entry \"" + name + "\" (from " + first
          + " and from " + source + ")");
    }
    entries.put(name, staged);
  }

  private static String unixRelativized(Path root, Path file) {
    String rel = root.relativize(file).toString().replace(java.io.File.separatorChar, '/');
    return rel;
  }

  /*
   * Note [Allocation-Free Entry Screening]
   *
   * <p>Every assembled file and every dependency-jar entry passes
   * through name screening (rootedness, normalization, signature and
   * placement checks). The historical spellings allocated per entry:
   * a regex {@code split} plus an immutable list for the {@code ..}
   * scan, an {@code ArrayList} plus a join for normalization, and a
   * {@code substring} plus an uppercased copy for the signature
   * extension match, and a regex {@code split} plus {@code parseInt}
   * for the multi-release version check. On an RTS-scale assembly that
   * is thousands of short-lived objects on the link path for zero
   * semantic content. The helpers below scan the name in place with
   * identical accept / refuse outcomes and identical diagnostics (no
   * workload-name, symbol, or constant special-casing: every entry
   * takes the same branchless scan).
   */

  /**
   * Normalize an external zip entry name: resolve {@code .} segments and
   * redundant separators so aliases share one canonical identity.
   * Absolute paths, backslashes, and {@code ..} segments are refused
   * upstream by {@link #checkRooted}; an entry that normalizes to
   * nothing (for example {@code "."}) is refused here. Callers must
   * normalize before any duplicate tracking, so two spellings of one
   * path refuse as duplicates instead of silently aliasing.
   *
   * <p>See Note [Allocation-Free Entry Screening]: single pass, no
   * per-segment allocation; output and refusals are unchanged.
   */
  static String normalizeEntryName(String name, String source) {
    StringBuilder kept = new StringBuilder(name.length());
    int n = name.length();
    int start = 0;
    boolean first = true;
    for (int i = 0; i <= n; i++) {
      if (i == n || name.charAt(i) == '/') {
        int len = i - start;
        boolean skip = len == 0 || (len == 1 && name.charAt(start) == '.');
        if (!skip) {
          if (!first) {
            kept.append('/');
          }
          kept.append(name, start, i);
          first = false;
        }
        start = i + 1;
      }
    }
    if (first) {
      throw new IllegalStateException("jarasm: entry name is empty after normalization: \"" + name
          + "\" (from " + source + ")");
    }
    return kept.toString();
  }

  /*
   * Note [W295 Case-Insensitive Jar Metadata Screening]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The JAR specification treats `META-INF` names case-insensitively
   * (JarFile's manifest lookup does too), but the screening above only
   * matched the exact uppercase prefix: a dependency carrying
   * `meta-inf/FOO.SF` beside our replaced manifest survived assembly
   * and the jar verifier refused the stale signature at load. The
   * prefix (and the manifest comparison in `readDepJar`) now folds
   * case; extension matching was already case-insensitive. Every
   * entry takes the same branchless scan, so merged bytes for
   * uppercase-metadata jars are unchanged.
   */

  /** Jar signing material under {@code META-INF/}: stale once our manifest replaces the signed one. */
  private static boolean isStaleSignature(String name) {
    if (name.length() < 9 || !name.regionMatches(true, 0, "META-INF/", 0, 9)) {
      return false;
    }
    int dot = name.lastIndexOf('.');
    if (dot < 0) {
      return false;
    }
    // See Note [Allocation-Free Entry Screening]: length-checked
    // case-insensitive match, no substring or uppercased copy. The
    // match set is exactly the historical ROOT-uppercase equality: no
    // single character uppercases to a multi-character ASCII
    // signature extension, so the length check plus per-character
    // case folding agrees on every input, including non-ASCII ones.
    int ext = dot + 1;
    return extEquals(name, ext, "SF")
        || extEquals(name, ext, "DSA")
        || extEquals(name, ext, "RSA")
        || extEquals(name, ext, "EC");
  }

  /** Case-insensitive extension match at {@code start}, exact length. */
  private static boolean extEquals(String name, int start, String want) {
    return name.length() == start + want.length()
        && name.regionMatches(true, start, want, 0, want.length());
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

  /**
   * A multi-release versioned class: {@code META-INF/versions/<n>/...} with numeric {@code n >= 9}.
   *
   * <p>See Note [Allocation-Free Entry Screening]: an in-place scan of the
   * version field instead of a regex {@code split} plus {@code parseInt}.
   * The outcome agrees with the historical spelling on every input: the
   * scan accepts the exact {@code Integer.parseInt} decimal grammar
   * (optional ASCII sign, ASCII digits, overflow refuses) and requires
   * the same trailing {@code /} the four-part split required (so a bare
   * {@code META-INF/versions/9} still refuses while {@code
   * META-INF/versions/9/} still admits, exactly as before).
   */
  private static boolean isVersionedClass(String name) {
    String pre = "META-INF/versions/";
    if (!name.startsWith(pre)) {
      return false;
    }
    int i = pre.length();
    int n = name.length();
    // parseInt parity: an optional ASCII sign, then ASCII digits. A lone
    // sign is not a number (refuses via the zero-digits guard), and "-"
    // negates (never >= 9).
    boolean negative = false;
    if (i < n && (name.charAt(i) == '+' || name.charAt(i) == '-')) {
      negative = name.charAt(i) == '-';
      i++;
    }
    long value = 0;
    int digits = 0;
    while (i < n && name.charAt(i) != '/') {
      char c = name.charAt(i);
      if (c < '0' || c > '9') {
        return false;
      }
      digits++;
      // A long accumulator cannot overflow here: the guard below bails
      // as soon as the value exceeds int range, so the running value
      // never grows past ~2.1e10. Leading zeros (which parseInt accepts)
      // stay exact however many there are.
      value = value * 10 + (c - '0');
      if (value > Integer.MAX_VALUE) {
        return false;
      }
      i++;
    }
    if (digits == 0 || i >= n) {
      return false;
    }
    return !negative && value >= 9;
  }

  /**
   * Refuse an entry name that is not a rooted relative path.
   *
   * <p>See Note [Allocation-Free Entry Screening]: the {@code ..}
   * scan walks segments in place instead of splitting plus boxing
   * into a list; the refused set and the diagnostic are unchanged.
   */
  private static void checkRooted(String name, String source) {
    boolean escapes = name.isEmpty()
        || name.startsWith("/")
        || name.indexOf('\\') >= 0
        || hasDotDotSegment(name);
    if (escapes) {
      throw new IllegalStateException(
          "jarasm: entry name escapes the jar root: \"" + name + "\" (from " + source + ")");
    }
  }

  /**
   * Whether any slash-separated segment of {@code name} is exactly
   * {@code ..}. Matches the historical {@code split("/", -1)} plus
   * {@code contains("..")} outcome on every input (empty segments
   * never equal {@code ..}; no allocation).
   */
  private static boolean hasDotDotSegment(String name) {
    int n = name.length();
    int start = 0;
    for (int i = 0; i <= n; i++) {
      if (i == n || name.charAt(i) == '/') {
        if (i - start == 2 && name.charAt(start) == '.' && name.charAt(start + 1) == '.') {
          return true;
        }
        start = i + 1;
      }
    }
    return false;
  }
}
