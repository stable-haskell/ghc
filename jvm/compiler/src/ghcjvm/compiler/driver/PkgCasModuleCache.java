// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.TreeMap;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * Content-addressed per-module artifact cache for multi-module source builds
 * (Track #1, Slice 3).
 *
 * <p>A module's cache key is the SHA-256 of canonical key material covering
 * the normalized MSTG digest, the JSTG ABI, the compiler options, and the
 * transitive dependency {@code pkg-cas} hashes (each dependency contributes
 * its own cache key, which already covers its own dependencies, so
 * transitivity is structural). The same inputs always yield the same key;
 * any input change yields a deterministic miss, never a false hit.
 *
 * <p>Each entry is a self-verifying file: {@code magic + version +
 * key + material + artifact + trailer}, where the trailer is the SHA-256
 * of every preceding byte. Lookup re-verifies the magic, the version, the
 * embedded key, and the trailer digest before returning a single byte, and
 * re-derives the key from the embedded material as a final binding check.
 * Any bit-flip, truncation, magic/version skew, or out-of-range length
 * throws {@link CacheCorruptException} fail-closed: no partial or
 * substituted bytes are ever returned, and the cache directory stays
 * usable for every other module. Stores land via an atomic rename plus a
 * read-your-write re-verification.
 *
 * <p>The class is immutable and thread-safe: all state lives in the
 * caller's maps and the filesystem, concurrent lookups share nothing, and
 * {@link #compileModules} publishes through the returned maps only.
 *
 * <p>Key throughput: the caller-supplied extra args validate and sort
 * once per pass, not once per module; per-module derivation reuses the
 * shared sorted copy. See Note [Driver boot publish throughput] in
 * {@code Resources}: keys, materials, and every refusal are unchanged,
 * only the repeated sort passes are gone.
 *
 * <p>Note [PkgCas Module Cache]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The Slice 3 cache fires in a fixed canonical order, and the first
 * anomaly short-circuits fail-closed:
 *
 * <ol>
 *   <li>Key derivation ({@link #cacheKey}): canonical material
 *       ({@code pkg-cas-module-cache/v1} domain tag, module name,
 *       normalized MSTG digest, JSTG ABI, opt level, sorted extra args,
 *       name-sorted {@code dep=key} lines) hashed with SHA-256. Illegal
 *       inputs (null, blank, non-SHA-256 digests, newline-bearing names)
 *       throw loudly; they never yield a key.</li>
 *   <li>Dependency binding: {@link #compileModules} resolves every
 *       dependency to the cache key computed for the exact upstream
 *       bytes just built, in caller-supplied topological order. An
 *       unknown dependency (out-of-order or cyclic schedule) throws
 *       before any key is derived.</li>
 *   <li>Entry verification ({@link #lookup}): magic, version, embedded
 *       key, length bounds, trailer digest, then key re-derivation from
 *       the embedded material. Any failure throws
 *       {@link CacheCorruptException}; a missing file is the only clean
 *       miss.</li>
 *   <li>Deterministic assembly ({@link #assembleJar}): sorted
 *       {@code <module>.class} entries with zeroed timestamps, so a
 *       cache-hit rebuild is byte-identical to the codegen build.</li>
 * </ol>
 */
public final class PkgCasModuleCache {
  /** Domain tag heading every canonical key-material document. */
  public static final String KEY_DOMAIN = "pkg-cas-module-cache/v1";

  /** The current frontend JSTG ABI (see {@code profileJ} in the frontend). */
  public static final String JSTG_ABI_CURRENT = "jstg-2.3-draft";

  /** Entry magic: {@code GHCPKGM1}. */
  public static final String ENTRY_MAGIC = "GHCPKGM1";

  /** The only entry version this cache reads. */
  public static final int ENTRY_VERSION = 1;

  /** Stage attribution for magic failures. */
  public static final String STAGE_MAGIC = "pkgCasCacheMagic";

  /** Stage attribution for version failures. */
  public static final String STAGE_VERSION = "pkgCasCacheVersion";

  /** Stage attribution for embedded-key failures. */
  public static final String STAGE_KEY = "pkgCasCacheKey";

  /** Stage attribution for trailer-digest failures. */
  public static final String STAGE_DIGEST = "pkgCasCacheDigest";

  /** Stage attribution for length/bound failures. */
  public static final String STAGE_BOUNDS = "pkgCasCacheBounds";

  /** Largest entry file ever read: bounds memory before slicing. */
  public static final long MAX_ENTRY_BYTES = 64L * 1024L * 1024L;

  /** Largest key-material document ever accepted. */
  public static final int MAX_MATERIAL_BYTES = 1024 * 1024;

  /** Entry file suffix under the cache directory. */
  static final String ENTRY_SUFFIX = ".pkgmod";

  private PkgCasModuleCache() {}

  /**
   * A deterministic, fail-closed cache integrity failure. The stage names
   * the verification step that refused; the reason carries the file and
   * the exact anomaly. Thrown, never returned as data: callers cannot
   * mistake a corrupt entry for a miss.
   */
  public static final class CacheCorruptException extends Exception {
    private static final long serialVersionUID = 1L;
    private final String stage;

    /** Records the refusing stage and the attributed reason. */
    public CacheCorruptException(String stage, String reason) {
      super("[" + Objects.requireNonNull(stage, "stage") + "] "
          + Objects.requireNonNull(reason, "reason"));
      if (stage.isEmpty()) {
        throw new IllegalArgumentException("stage must not be empty");
      }
      if (reason.isEmpty()) {
        throw new IllegalArgumentException("reason must not be empty");
      }
      this.stage = stage;
    }

    /** The verification step that refused. */
    public String stage() {
      return stage;
    }
  }

  /** One module build input: name, normalized digest, upstream names. */
  public record ModuleSpec(
      String name, String normalizedDigestHex, List<String> deps) {
    /** Copies the dependency list; rejects nulls, blanks, and bad digests. */
    public ModuleSpec {
      Objects.requireNonNull(name, "name");
      Objects.requireNonNull(normalizedDigestHex, "normalizedDigestHex");
      Objects.requireNonNull(deps, "deps");
      requireToken("name", name);
      requireDigest("normalizedDigestHex", normalizedDigestHex);
      deps = List.copyOf(deps);
      for (String dep : deps) {
        Objects.requireNonNull(dep, "deps element");
        requireToken("deps element", dep);
      }
      if (deps.stream().anyMatch(d -> d.equals(name))) {
        throw new IllegalArgumentException("module must not depend on itself: " + name);
      }
    }
  }

  /** Backend codegen: pure bytes-in/bytes-out over one module spec. */
  public interface ModuleCodegen {
    /**
     * Generates the module artifact (class bytes). Must be deterministic:
     * the same spec always yields identical bytes. Null or empty results
     * fail the build loudly; the cache never stores them.
     */
    byte[] generate(ModuleSpec spec) throws IOException;
  }

  /** The outcome of one {@link #compileModules} pass. */
  public record CompileResult(
      Map<String, byte[]> artifacts, Map<String, String> keys, int hits, int misses) {
    /** Copies both maps; rejects nulls and negative counters. */
    public CompileResult {
      Objects.requireNonNull(artifacts, "artifacts");
      Objects.requireNonNull(keys, "keys");
      artifacts = copyBytes(artifacts);
      keys = Map.copyOf(keys);
      if (hits < 0 || misses < 0) {
        throw new IllegalArgumentException(
            "counters must not be negative: hits=" + hits + " misses=" + misses);
      }
    }
  }

  /**
   * Derives the deterministic cache key for one module: the lowercase
   * hex SHA-256 of the canonical material (domain tag, module name,
   * normalized MSTG digest, JSTG ABI, opt level, sorted extra args,
   * name-sorted {@code dep=key} lines, each {@code \n}-terminated).
   * Dependency values are the upstream modules' own cache keys, so the
   * transitive closure is bound structurally.
   */
  public static String cacheKey(
      String moduleName,
      String normalizedDigestHex,
      String jstgAbi,
      String opt,
      List<String> extraArgs,
      Map<String, String> depKeys) {
    Objects.requireNonNull(moduleName, "moduleName");
    Objects.requireNonNull(normalizedDigestHex, "normalizedDigestHex");
    Objects.requireNonNull(jstgAbi, "jstgAbi");
    Objects.requireNonNull(opt, "opt");
    Objects.requireNonNull(extraArgs, "extraArgs");
    Objects.requireNonNull(depKeys, "depKeys");
    requireToken("moduleName", moduleName);
    requireDigest("normalizedDigestHex", normalizedDigestHex);
    requireToken("jstgAbi", jstgAbi);
    requireToken("opt", opt);
    return cacheKeySortedArgs(
        moduleName, normalizedDigestHex, jstgAbi, opt,
        sortedValidatedArgs(extraArgs), depKeys);
  }

  /**
   * Validates the caller-supplied extra args in order and returns the
   * sorted copy every key-material render consumes. Sorting is
   * idempotent, so sharing one copy across a whole pass derives
   * byte-identical materials; validation still observes the original
   * order, so the first refusal never moves.
   */
  static List<String> sortedValidatedArgs(List<String> extraArgs) {
    List<String> args = new ArrayList<>(extraArgs);
    for (String arg : args) {
      Objects.requireNonNull(arg, "extraArgs element");
      requireArg("extraArgs element", arg);
    }
    Collections.sort(args);
    return args;
  }

  /**
   * Derives the deterministic cache key over an already validated and
   * sorted args copy. Dependency binding, material rendering, and
   * hashing match {@link #cacheKey} field for field: the only skipped
   * work is the per-module re-validation and re-sort of identical
   * args. Callers must pass the {@link #sortedValidatedArgs} copy, so
   * a direct call with unsorted args still refuses nothing new but
   * would derive a different key — hence package-private, used only
   * by the pass loops that own the shared copy.
   */
  static String cacheKeySortedArgs(
      String moduleName,
      String normalizedDigestHex,
      String jstgAbi,
      String opt,
      List<String> sortedArgs,
      Map<String, String> depKeys) {
    Objects.requireNonNull(moduleName, "moduleName");
    Objects.requireNonNull(normalizedDigestHex, "normalizedDigestHex");
    Objects.requireNonNull(jstgAbi, "jstgAbi");
    Objects.requireNonNull(opt, "opt");
    Objects.requireNonNull(sortedArgs, "sortedArgs");
    Objects.requireNonNull(depKeys, "depKeys");
    requireToken("moduleName", moduleName);
    requireDigest("normalizedDigestHex", normalizedDigestHex);
    requireToken("jstgAbi", jstgAbi);
    requireToken("opt", opt);
    TreeMap<String, String> deps = new TreeMap<>();
    for (Map.Entry<String, String> entry : depKeys.entrySet()) {
      Objects.requireNonNull(entry.getKey(), "depKeys key");
      Objects.requireNonNull(entry.getValue(), "depKeys value");
      requireToken("depKeys key", entry.getKey());
      requireDigest("depKeys value", entry.getValue());
      deps.put(entry.getKey(), entry.getValue());
    }
    byte[] material = renderMaterial(
        moduleName, normalizedDigestHex, jstgAbi, opt, sortedArgs, deps);
    return sha256Hex(material);
  }

  /**
   * Renders the canonical key-material document (the exact bytes hashed
   * by {@link #cacheKey} and embedded in every entry for re-derivation).
   */
  public static byte[] renderMaterial(
      String moduleName,
      String normalizedDigestHex,
      String jstgAbi,
      String opt,
      List<String> sortedArgs,
      Map<String, String> sortedDepKeys) {
    StringBuilder out = new StringBuilder();
    out.append(KEY_DOMAIN).append('\n');
    out.append("module=").append(moduleName).append('\n');
    out.append("mstg=").append(normalizedDigestHex).append('\n');
    out.append("jstg-abi=").append(jstgAbi).append('\n');
    out.append("opt=").append(opt).append('\n');
    for (String arg : sortedArgs) {
      out.append("arg=").append(arg).append('\n');
    }
    for (Map.Entry<String, String> entry : sortedDepKeys.entrySet()) {
      out.append("dep=").append(entry.getKey()).append('=').append(entry.getValue()).append('\n');
    }
    return out.toString().getBytes(StandardCharsets.UTF_8);
  }

  /** Lowercase hex SHA-256 of the given bytes. */
  public static String sha256Hex(byte[] bytes) {
    Objects.requireNonNull(bytes, "bytes");
    try {
      return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
    } catch (NoSuchAlgorithmException impossible) {
      throw new IllegalStateException("JDK must provide SHA-256", impossible);
    }
  }

  /**
   * Looks up one key: hit with verified bytes, clean miss when the file
   * is absent, or {@link CacheCorruptException} fail-closed on any
   * integrity anomaly. Never returns partial or substituted bytes.
   */
  public static Optional<byte[]> lookup(Path cacheDir, String keyHex)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(keyHex, "keyHex");
    requireDigest("keyHex", keyHex);
    Path entry = cacheDir.resolve(keyHex + ENTRY_SUFFIX);
    if (!Files.exists(entry)) {
      return Optional.empty();
    }
    long size = Files.size(entry);
    if (size > MAX_ENTRY_BYTES) {
      throw new CacheCorruptException(STAGE_BOUNDS,
          "entry oversize (" + size + " bytes): " + entry.getFileName());
    }
    if (size < minEntryBytes()) {
      throw new CacheCorruptException(STAGE_BOUNDS,
          "entry truncated (" + size + " bytes): " + entry.getFileName());
    }
    byte[] raw = Files.readAllBytes(entry);
    return Optional.of(parseEntry(raw, entry.getFileName().toString(), keyHex));
  }

  /**
   * Stores one artifact under its key atomically (temp file plus atomic
   * rename), then re-reads and re-verifies the entry read-your-write:
   * a store that cannot round-trip throws instead of leaving a corrupt
   * file behind.
   */
  public static void store(
      Path cacheDir, String keyHex, byte[] material, byte[] artifact)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(keyHex, "keyHex");
    Objects.requireNonNull(material, "material");
    Objects.requireNonNull(artifact, "artifact");
    requireDigest("keyHex", keyHex);
    if (material.length == 0 || material.length > MAX_MATERIAL_BYTES) {
      throw new IllegalArgumentException(
          "material out of bounds: " + material.length + " bytes");
    }
    if (artifact.length == 0 || artifact.length > MAX_ENTRY_BYTES) {
      throw new IllegalArgumentException(
          "artifact out of bounds: " + artifact.length + " bytes");
    }
    if (!sha256Hex(material).equals(keyHex)) {
      throw new IllegalArgumentException(
          "material re-derives another key (dependency digest skew): refusing store");
    }
    Files.createDirectories(cacheDir);
    byte[] raw = renderEntry(keyHex, material, artifact);
    Path target = cacheDir.resolve(keyHex + ENTRY_SUFFIX);
    Path staging = Files.createTempFile(cacheDir, keyHex, ".staging");
    try {
      Files.write(staging, raw, StandardOpenOption.WRITE, StandardOpenOption.TRUNCATE_EXISTING);
      try {
        Files.move(staging, target,
            StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
      } catch (AtomicMoveNotSupportedException e) {
        Files.move(staging, target, StandardCopyOption.REPLACE_EXISTING);
      }
    } finally {
      Files.deleteIfExists(staging);
    }
    Optional<byte[]> roundTrip = lookup(cacheDir, keyHex);
    if (roundTrip.isEmpty() || !Arrays.equals(roundTrip.get(), artifact)) {
      throw new CacheCorruptException(STAGE_DIGEST,
          "store round-trip mismatch for key " + keyHex);
    }
  }

  /**
   * Builds every module in caller-supplied topological order through the
   * cache: hits reuse verified bytes with no codegen call, misses run
   * {@code codegen} exactly once and store the result. An unknown
   * dependency (out-of-order or cyclic schedule) or a corrupt entry
   * fails the whole pass closed with nothing partially published.
   */
  public static CompileResult compileModules(
      Path cacheDir,
      String jstgAbi,
      String opt,
      List<String> extraArgs,
      List<ModuleSpec> modules,
      ModuleCodegen codegen) throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(jstgAbi, "jstgAbi");
    Objects.requireNonNull(opt, "opt");
    Objects.requireNonNull(extraArgs, "extraArgs");
    Objects.requireNonNull(modules, "modules");
    Objects.requireNonNull(codegen, "codegen");
    // One validation plus one sort for the whole pass: the first
    // module builds the shared copy and every later module reuses it
    // (see the class note). Lazily built so an empty pass (or a first
    // module refused on its own digest or dependencies) observes the
    // exact legacy order of refusals.
    List<String> sortedArgs = null;
    Map<String, String> depKeys = new LinkedHashMap<>();
    Map<String, byte[]> artifacts = new LinkedHashMap<>();
    Map<String, String> keys = new LinkedHashMap<>();
    int hits = 0;
    int misses = 0;
    for (ModuleSpec spec : modules) {
      Objects.requireNonNull(spec, "modules element");
      Map<String, String> bound = new LinkedHashMap<>();
      for (String dep : spec.deps()) {
        String depKey = depKeys.get(dep);
        if (depKey == null) {
          throw new IllegalArgumentException(
              "unknown dependency " + dep + " for module " + spec.name()
                  + " (modules must arrive in topological order)");
        }
        bound.put(dep, depKey);
      }
      if (sortedArgs == null) {
        sortedArgs = sortedValidatedArgs(extraArgs);
      }
      String key = cacheKeySortedArgs(
          spec.name(), spec.normalizedDigestHex(), jstgAbi, opt, sortedArgs, bound);
      Optional<byte[]> cached = lookup(cacheDir, key);
      if (cached.isPresent()) {
        artifacts.put(spec.name(), cached.get());
        keys.put(spec.name(), key);
        hits++;
      } else {
        byte[] fresh = codegen.generate(spec);
        if (fresh == null || fresh.length == 0) {
          throw new IOException("codegen produced no bytes for module " + spec.name());
        }
        byte[] material = renderMaterial(spec.name(), spec.normalizedDigestHex(),
            jstgAbi, opt, sortedArgs,
            Collections.unmodifiableMap(new TreeMap<>(bound)));
        store(cacheDir, key, material, fresh);
        artifacts.put(spec.name(), fresh.clone());
        keys.put(spec.name(), key);
        misses++;
      }
      depKeys.put(spec.name(), keys.get(spec.name()));
    }
    return new CompileResult(artifacts, keys, hits, misses);
  }

  /**
   * Assembles per-module class bytes into one deterministic program jar:
   * {@code <module>.class} entries in sorted order with zeroed
   * timestamps, so a cache-hit rebuild is byte-identical to the codegen
   * build on the same toolchain.
   */
  public static byte[] assembleJar(Map<String, byte[]> artifacts) throws IOException {
    Objects.requireNonNull(artifacts, "artifacts");
    if (artifacts.isEmpty()) {
      throw new IllegalArgumentException("artifacts must not be empty");
    }
    List<String> names = new ArrayList<>(artifacts.keySet());
    for (String name : names) {
      Objects.requireNonNull(name, "artifacts key");
      requireToken("artifacts key", name);
      if (artifacts.get(name) == null || artifacts.get(name).length == 0) {
        throw new IllegalArgumentException("empty artifact for module " + name);
      }
    }
    Collections.sort(names);
    java.io.ByteArrayOutputStream buffer = new java.io.ByteArrayOutputStream();
    try (ZipOutputStream zip = new ZipOutputStream(buffer)) {
      for (String name : names) {
        ZipEntry entry = new ZipEntry(name + ".class");
        entry.setTime(0L);
        zip.putNextEntry(entry);
        zip.write(artifacts.get(name));
        zip.closeEntry();
      }
    }
    return buffer.toByteArray();
  }

  /** Minimum well-formed entry size: fixed header plus empty sections plus trailer. */
  static long minEntryBytes() {
    return 8L + 2L + 2L + 4L + 64L + 4L + 0L + 8L + 0L + 32L;
  }

  /** Renders one entry file: header, key, material, artifact, trailer digest. */
  static byte[] renderEntry(String keyHex, byte[] material, byte[] artifact) {
    byte[] magic = ENTRY_MAGIC.getBytes(StandardCharsets.US_ASCII);
    byte[] keyAscii = keyHex.getBytes(StandardCharsets.US_ASCII);
    int total = 8 + 2 + 2 + 4 + keyAscii.length + 4 + material.length + 8 + artifact.length + 32;
    byte[] raw = new byte[total];
    int at = 0;
    System.arraycopy(magic, 0, raw, at, 8);
    at += 8;
    putU16le(raw, at, ENTRY_VERSION);
    at += 2;
    putU16le(raw, at, 0);
    at += 2;
    putU32le(raw, at, keyAscii.length);
    at += 4;
    System.arraycopy(keyAscii, 0, raw, at, keyAscii.length);
    at += keyAscii.length;
    putU32le(raw, at, material.length);
    at += 4;
    System.arraycopy(material, 0, raw, at, material.length);
    at += material.length;
    putU64le(raw, at, artifact.length);
    at += 8;
    System.arraycopy(artifact, 0, raw, at, artifact.length);
    at += artifact.length;
    byte[] digest;
    try {
      digest = MessageDigest.getInstance("SHA-256").digest(Arrays.copyOf(raw, at));
    } catch (NoSuchAlgorithmException impossible) {
      throw new IllegalStateException("JDK must provide SHA-256", impossible);
    }
    System.arraycopy(digest, 0, raw, at, 32);
    return raw;
  }

  /**
   * Reads back one entry's verified key material: the same magic,
   * version, bounds, embedded-key, trailer-digest, and re-derivation
   * gates as {@link #parseEntry}, but returning a copy of the material
   * instead of the artifact. The garbage collector walks these
   * materials to recover the reachable transitive closure; a missing
   * file is an {@link IOException} (a root that was never stored fails
   * the collection closed), and any integrity anomaly throws {@link
   * CacheCorruptException} before a single orphan is deleted.
   */
  static byte[] materialOf(Path cacheDir, String keyHex)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(keyHex, "keyHex");
    requireDigest("keyHex", keyHex);
    Path entry = cacheDir.resolve(keyHex + ENTRY_SUFFIX);
    if (!Files.exists(entry)) {
      throw new IOException("pkg-cas entry missing: " + entry.getFileName());
    }
    long size = Files.size(entry);
    if (size > MAX_ENTRY_BYTES) {
      throw new CacheCorruptException(STAGE_BOUNDS,
          "entry oversize (" + size + " bytes): " + entry.getFileName());
    }
    if (size < minEntryBytes()) {
      throw new CacheCorruptException(STAGE_BOUNDS,
          "entry truncated (" + size + " bytes): " + entry.getFileName());
    }
    byte[] raw = Files.readAllBytes(entry);
    return verified(raw, entry.getFileName().toString(), keyHex).material();
  }

  /**
   * Parses and verifies one entry file: magic, version, bounds, embedded
   * key, trailer digest, then key re-derivation from the embedded
   * material. The first anomaly throws; nothing partial is returned.
   */
  static byte[] parseEntry(byte[] raw, String fileName, String wantKeyHex)
      throws CacheCorruptException {
    return verified(raw, fileName, wantKeyHex).artifact();
  }

  /** One verified entry, split into its material and artifact copies. */
  private record Verified(byte[] material, byte[] artifact) {}

  /**
   * The shared entry verifier behind {@link #parseEntry} and {@link
   * #materialOf}: every gate fires in the same fixed order for both
   * readers, so reachability and lookup can never disagree about which
   * entries are live.
   */
  private static Verified verified(byte[] raw, String fileName, String wantKeyHex)
      throws CacheCorruptException {
    if (raw.length < minEntryBytes()) {
      throw new CacheCorruptException(STAGE_BOUNDS,
          "entry truncated (" + raw.length + " bytes): " + fileName);
    }
    String magic = new String(raw, 0, 8, StandardCharsets.US_ASCII);
    if (!ENTRY_MAGIC.equals(magic)) {
      throw new CacheCorruptException(STAGE_MAGIC,
          "bad entry magic " + printable(magic) + ": " + fileName);
    }
    int version = getU16le(raw, 8);
    if (version != ENTRY_VERSION) {
      throw new CacheCorruptException(STAGE_VERSION,
          "entry version " + version + ", want " + ENTRY_VERSION + ": " + fileName);
    }
    long keyLen = getU32le(raw, 12);
    if (keyLen != 64) {
      throw new CacheCorruptException(STAGE_BOUNDS,
          "entry key length " + keyLen + ": " + fileName);
    }
    long cursor = 16;
    if (cursor + keyLen > raw.length - 32) {
      throw new CacheCorruptException(STAGE_BOUNDS, "entry key past end: " + fileName);
    }
    String embeddedKey = new String(raw, (int) cursor, (int) keyLen, StandardCharsets.US_ASCII);
    cursor += keyLen;
    if (!embeddedKey.equals(wantKeyHex)) {
      throw new CacheCorruptException(STAGE_KEY,
          "entry key skew (file " + fileName + " holds another module)");
    }
    long materialLen = getU32le(raw, (int) cursor);
    cursor += 4;
    if (materialLen > MAX_MATERIAL_BYTES || cursor + materialLen > raw.length - 32 - 8) {
      throw new CacheCorruptException(STAGE_BOUNDS,
          "entry material length " + materialLen + ": " + fileName);
    }
    byte[] material = Arrays.copyOfRange(raw, (int) cursor, (int) (cursor + materialLen));
    cursor += materialLen;
    long artifactLen = getU64le(raw, (int) cursor);
    cursor += 8;
    if (artifactLen <= 0 || artifactLen > MAX_ENTRY_BYTES
        || cursor + artifactLen > raw.length - 32) {
      throw new CacheCorruptException(STAGE_BOUNDS,
          "entry artifact length " + artifactLen + ": " + fileName);
    }
    if (cursor + artifactLen + 32 != raw.length) {
      throw new CacheCorruptException(STAGE_BOUNDS,
          "entry has trailing bytes (" + raw.length + " total): " + fileName);
    }
    byte[] computed;
    try {
      computed = MessageDigest.getInstance("SHA-256")
          .digest(Arrays.copyOf(raw, (int) (cursor + artifactLen)));
    } catch (NoSuchAlgorithmException impossible) {
      throw new IllegalStateException("JDK must provide SHA-256", impossible);
    }
    byte[] trailer = Arrays.copyOfRange(raw, (int) (cursor + artifactLen), raw.length);
    if (!Arrays.equals(computed, trailer)) {
      throw new CacheCorruptException(STAGE_DIGEST,
          "entry trailer digest mismatch (bit-flip or corruption): " + fileName);
    }
    String rederived = sha256Hex(material);
    if (!rederived.equals(wantKeyHex)) {
      throw new CacheCorruptException(STAGE_KEY,
          "entry material re-derives another key (dependency digest skew): " + fileName);
    }
    return new Verified(
        material, Arrays.copyOfRange(raw, (int) cursor, (int) (cursor + artifactLen)));
  }

  private static Map<String, byte[]> copyBytes(Map<String, byte[]> source) {
    Map<String, byte[]> copy = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> entry : source.entrySet()) {
      copy.put(entry.getKey(), entry.getValue().clone());
    }
    return copy;
  }

  private static void requireToken(String field, String value) {
    if (value.isEmpty() || value.indexOf('\n') >= 0 || value.indexOf('=') >= 0) {
      throw new IllegalArgumentException(
          field + " must be a non-empty =/newline-free token, got: " + printable(value));
    }
  }

  /**
   * Extra frontend args ride verbatim (GHC spellings such as
   * {@code -DNAME=1} carry {@code =}), so only emptiness and embedded
   * newlines are rejected: the material stays line-structured.
   */
  private static void requireArg(String field, String value) {
    if (value.isEmpty() || value.indexOf('\n') >= 0 || value.indexOf('\r') >= 0) {
      throw new IllegalArgumentException(
          field + " must be a non-empty newline-free flag, got: " + printable(value));
    }
  }

  private static void requireDigest(String field, String value) {
    if (!isDigest(value)) {
      throw new IllegalArgumentException(
          field + " must be lowercase 64-hex SHA-256, got: " + printable(value));
    }
  }

  static boolean isDigest(String value) {
    if (value == null || value.length() != 64) {
      return false;
    }
    for (int i = 0; i < 64; i++) {
      char c = value.charAt(i);
      boolean hex = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f');
      if (!hex) {
        return false;
      }
    }
    return true;
  }

  private static String printable(String value) {
    if (value == null) {
      return "null";
    }
    StringBuilder out = new StringBuilder();
    for (int i = 0; i < Math.min(value.length(), 48); i++) {
      char c = value.charAt(i);
      out.append(c >= 0x20 && c < 0x7F ? c : '?');
    }
    if (value.length() > 48) {
      out.append("...");
    }
    return out.toString();
  }

  private static void putU16le(byte[] raw, int at, int value) {
    raw[at] = (byte) value;
    raw[at + 1] = (byte) (value >>> 8);
  }

  private static void putU32le(byte[] raw, int at, long value) {
    raw[at] = (byte) value;
    raw[at + 1] = (byte) (value >>> 8);
    raw[at + 2] = (byte) (value >>> 16);
    raw[at + 3] = (byte) (value >>> 24);
  }

  private static void putU64le(byte[] raw, int at, long value) {
    putU32le(raw, at, value);
    putU32le(raw, at + 4, value >>> 32);
  }

  private static int getU16le(byte[] raw, int at) {
    return (raw[at] & 0xFF) | ((raw[at + 1] & 0xFF) << 8);
  }

  private static long getU32le(byte[] raw, int at) {
    return (raw[at] & 0xFFL)
        | ((raw[at + 1] & 0xFFL) << 8)
        | ((raw[at + 2] & 0xFFL) << 16)
        | ((raw[at + 3] & 0xFFL) << 24);
  }

  private static long getU64le(byte[] raw, int at) {
    return getU32le(raw, at) | (getU32le(raw, at + 4) << 32);
  }
}
