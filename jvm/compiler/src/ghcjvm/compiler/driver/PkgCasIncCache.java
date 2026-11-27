// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.driver.PkgCasModuleCache.CacheCorruptException;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Stream;

/**
 * Incremental transitive-dependency cache reads over the {@code .pkg-cas}
 * store (Track #1, Slice 7).
 *
 * <p>Slice 3 proved per-module content-addressed entries, Slice 4 bound the
 * whole program, and Slice 6 pruned orphans deterministically. This slice
 * makes rebuilds incremental and reads lock-free, and lets a corrupt entry
 * heal without endangering concurrent readers. The entry format is
 * unchanged ({@link PkgCasModuleCache}); this class only derives richer
 * keys, accelerates verified reads through atomic in-memory snapshots, and
 * quarantines corruption before repairing it.
 *
 * <p>Note [PkgCas Incremental Cache]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The slice fires in a fixed canonical order, and the first anomaly fails
 * closed before anything publishes:
 *
 * <ol>
 *   <li>Keying: {@link #incKey} binds the module name, its normalized
 *       MSTG digest, the JSTG ABI, the opt level, the sorted
 *       {@code dep=name=key} lines (each value the upstream module's own
 *       incremental key, so transitivity is structural), the
 *       {@link #flagFingerprint} of the effective frontend flags, and
 *       the {@link #bootClosureKey} of the boot snapshot. Any byte edit
 *       anywhere in the transitive closure, any flag flip, or any boot
 *       change yields a deterministic miss, never a false hit.</li>
 *   <li>Snapshot reads: {@link SnapshotCache#lookup} serves verified
 *       artifact bytes through {@link AtomicReference} compare-and-set
 *       publication over a {@link ConcurrentHashMap}; there is no lock,
 *       no mutation of live entries, and no torn read — a reader
 *       observes verified bytes, a clean miss, or a {@link
 *       CacheCorruptException}, never a mixture.</li>
 *   <li>Recovery: {@link #recover} consults the disk (never a stale
 *       snapshot, so on-disk corruption is always observed). A hit
 *       returns verified bytes with no codegen; a clean miss runs
 *       codegen once and stores atomically; a corrupt entry whose key
 *       is absent from the caller's live-root set (the program keys a
 *       fresh plan still looks up) is moved to {@code quarantine/} and
 *       recomputed, then repaired with the same atomic store plus
 *       read-your-write gate. A corrupt entry whose key is listed live
 *       fails closed and is never moved, deleted, or overwritten,
 *       mirroring the {@code PkgCasGc} rule that a corrupt live root
 *       aborts before anything is touched.</li>
 * </ol>
 *
 * <p>The class is immutable and thread-safe: all shared state is the
 * filesystem plus the caller's {@link SnapshotCache}, concurrent
 * snapshots share nothing mutable, and recovery of disjoint keys
 * proceeds independently. Quarantine specimens ({@code quarantine/} plus
 * a {@code .bad} suffix) are never entry candidates: the collector only
 * scans top-level digest-named entry files.
 */
public final class PkgCasIncCache {
  /** Domain tag heading every canonical incremental key-material document. */
  public static final String INC_DOMAIN = "pkg-cas-inc-cache/v1";

  /** Domain tag heading every canonical flag-fingerprint document. */
  public static final String FLAG_DOMAIN = "pkg-cas-flag-fingerprint/v1";

  /** Domain tag heading every canonical boot-closure document. */
  public static final String BOOT_DOMAIN = "pkg-cas-boot-closure/v1";

  /** Quarantine subdirectory holding corrupt-entry specimens. */
  public static final String QUARANTINE_DIR = "quarantine";

  /** Suffix marking a quarantined corrupt-entry specimen. */
  public static final String QUARANTINE_SUFFIX = ".bad";

  private PkgCasIncCache() {}

  /** Backend codegen: pure bytes-in/bytes-out over one entry key. */
  public interface Codegen {
    /**
     * Regenerates the artifact for the given entry key. Must be
     * deterministic: the same key always yields identical bytes, so
     * concurrent repairs converge instead of diverging. Null or empty
     * results fail the repair loudly; the cache never stores them.
     */
    byte[] generate(String keyHex) throws IOException;
  }

  /** The outcome of one {@link #recover} call. */
  public enum Outcome {
    /** The disk entry verified: no codegen ran. */
    HIT,
    /** The disk held no entry: codegen ran once and stored atomically. */
    MISS_STORED,
    /** The disk entry was corrupt and non-live: quarantined and repaired. */
    REPAIRED,
  }

  /**
   * One recovery outcome: what happened, the verified bytes (a copy),
   * and — for {@link Outcome#REPAIRED} only — the quarantine specimen
   * path this call moved (null when a concurrent repairer won the
   * quarantine move and this call repaired around it).
   */
  public record Recovery(Outcome outcome, byte[] bytes, Path quarantined) {
    /** Copies the bytes; rejects nulls except the conditional specimen. */
    public Recovery {
      Objects.requireNonNull(outcome, "outcome");
      Objects.requireNonNull(bytes, "bytes");
      bytes = bytes.clone();
      if (bytes.length == 0) {
        throw new IllegalArgumentException("bytes must not be empty");
      }
      if (outcome != Outcome.REPAIRED && quarantined != null) {
        throw new IllegalArgumentException(
            "only a repair names a quarantine specimen");
      }
    }
  }

  /**
   * Which modules moved between two incremental builds: the sorted
   * names whose key is new or changed, plus the sorted names that
   * vanished. Unchanged modules need no codegen; the caller rebuilds
   * exactly the changed set in topological order.
   */
  public record IncDiff(List<String> changed, List<String> removed) {
    /** Copies both lists; rejects nulls. */
    public IncDiff {
      Objects.requireNonNull(changed, "changed");
      Objects.requireNonNull(removed, "removed");
      changed = List.copyOf(changed);
      removed = List.copyOf(removed);
    }
  }

  /**
   * A lock-free verified-read cache over one {@code .pkg-cas} directory.
   * Snapshots publish through {@link AtomicReference#compareAndSet}
   * over a {@link ConcurrentHashMap}: readers never block, writers
   * never mutate a published array, and every served copy is bytes that
   * already passed the full entry verification. Corruption observed on
   * the disk path is never installed: the failed read throws instead.
   */
  public static final class SnapshotCache {
    private final ConcurrentHashMap<String, AtomicReference<byte[]>> snapshots =
        new ConcurrentHashMap<>();

    /** An empty snapshot cache: every key starts unverified. */
    public SnapshotCache() {}

    /**
     * Returns verified bytes for one key: the in-memory snapshot when
     * present (a copy, so callers can never mutate the published
     * array), else a verified disk read that installs the snapshot on
     * success. A missing file is a clean miss; any integrity anomaly
     * throws fail-closed and installs nothing.
     */
    public Optional<byte[]> lookup(Path cacheDir, String keyHex)
        throws IOException, CacheCorruptException {
      Objects.requireNonNull(cacheDir, "cacheDir");
      Objects.requireNonNull(keyHex, "keyHex");
      requireDigest("keyHex", keyHex);
      AtomicReference<byte[]> ref = snapshots.get(keyHex);
      byte[] cached = ref == null ? null : ref.get();
      if (cached != null) {
        return Optional.of(cached.clone());
      }
      Optional<byte[]> hit = PkgCasModuleCache.lookup(cacheDir, keyHex);
      if (hit.isEmpty()) {
        return Optional.empty();
      }
      byte[] fresh = hit.get().clone();
      AtomicReference<byte[]> mine = new AtomicReference<>(fresh.clone());
      AtomicReference<byte[]> winner = snapshots.putIfAbsent(keyHex, mine);
      byte[] installed = winner == null ? fresh : winner.get();
      return Optional.of(installed.clone());
    }

    /**
     * Publishes freshly stored bytes: the store already re-verified
     * them read-your-write, so they install atomically for every later
     * reader. Concurrent readers observe the old or the new verified
     * bytes, never a mixture.
     */
    public void noteStored(String keyHex, byte[] bytes) {
      Objects.requireNonNull(keyHex, "keyHex");
      Objects.requireNonNull(bytes, "bytes");
      requireDigest("keyHex", keyHex);
      if (bytes.length == 0) {
        throw new IllegalArgumentException("bytes must not be empty");
      }
      snapshots.put(keyHex, new AtomicReference<>(bytes.clone()));
    }

    /**
     * Drops one snapshot: the next lookup re-reads the disk. Used
     * after a quarantine move so a repaired entry can never hide
     * behind pre-corruption bytes.
     */
    public void invalidate(String keyHex) {
      Objects.requireNonNull(keyHex, "keyHex");
      snapshots.remove(keyHex);
    }

    /** The number of installed snapshots. */
    public int size() {
      return snapshots.size();
    }
  }

  /**
   * The flag fingerprint for one request: the lowercase hex SHA-256 of
   * the canonical flag document (the domain tag plus one {@code
   * flag=} line per effective frontend flag in sorted order, each
   * {@code \n}-terminated). Order-independent: the same flag set in
   * any order fingerprints identically, and any added, removed, or
   * flipped flag moves the fingerprint deterministically.
   */
  public static String flagFingerprint(List<String> extraArgs) {
    Objects.requireNonNull(extraArgs, "extraArgs");
    List<String> args = new ArrayList<>(extraArgs);
    for (String arg : args) {
      Objects.requireNonNull(arg, "extraArgs element");
      requireArg("extraArgs element", arg);
    }
    Collections.sort(args);
    StringBuilder out = new StringBuilder();
    out.append(FLAG_DOMAIN).append('\n');
    for (String arg : args) {
      out.append("flag=").append(arg).append('\n');
    }
    return PkgCasModuleCache.sha256Hex(
        out.toString().getBytes(StandardCharsets.UTF_8));
  }

  /**
   * The boot-closure key for one request: the lowercase hex SHA-256 of
   * the canonical boot document (the domain tag plus one {@code
   * boot=} line per boot snapshot hash in sorted order, each
   * {@code \n}-terminated). Order-independent; any boot change moves
   * the closure key.
   */
  public static String bootClosureKey(List<String> bootHashes) {
    Objects.requireNonNull(bootHashes, "bootHashes");
    List<String> boots = new ArrayList<>(bootHashes);
    for (String boot : boots) {
      Objects.requireNonNull(boot, "bootHashes element");
      requireDigest("bootHashes element", boot);
    }
    Collections.sort(boots);
    StringBuilder out = new StringBuilder();
    out.append(BOOT_DOMAIN).append('\n');
    for (String boot : boots) {
      out.append("boot=").append(boot).append('\n');
    }
    return PkgCasModuleCache.sha256Hex(
        out.toString().getBytes(StandardCharsets.UTF_8));
  }

  /**
   * Renders the canonical incremental key-material document (the exact
   * bytes hashed by {@link #incKey} and embedded in every incremental
   * entry for re-derivation): the domain tag, module, MSTG digest,
   * JSTG ABI, opt level, flag fingerprint, boot-closure key, and the
   * name-sorted {@code dep=name=key} lines, each {@code
   * \n}-terminated. The {@code dep=} lines reuse the {@code PkgCasGc}
   * spelling, so the collector walks incremental closures unchanged.
   */
  public static byte[] renderIncMaterial(
      String moduleName,
      String normalizedDigestHex,
      String jstgAbi,
      String opt,
      String flagFingerprintHex,
      String bootClosureHex,
      Map<String, String> sortedDepKeys) {
    Objects.requireNonNull(moduleName, "moduleName");
    Objects.requireNonNull(normalizedDigestHex, "normalizedDigestHex");
    Objects.requireNonNull(jstgAbi, "jstgAbi");
    Objects.requireNonNull(opt, "opt");
    Objects.requireNonNull(flagFingerprintHex, "flagFingerprintHex");
    Objects.requireNonNull(bootClosureHex, "bootClosureHex");
    Objects.requireNonNull(sortedDepKeys, "sortedDepKeys");
    requireToken("moduleName", moduleName);
    requireDigest("normalizedDigestHex", normalizedDigestHex);
    requireToken("jstgAbi", jstgAbi);
    requireToken("opt", opt);
    requireDigest("flagFingerprintHex", flagFingerprintHex);
    requireDigest("bootClosureHex", bootClosureHex);
    StringBuilder out = new StringBuilder();
    out.append(INC_DOMAIN).append('\n');
    out.append("module=").append(moduleName).append('\n');
    out.append("mstg=").append(normalizedDigestHex).append('\n');
    out.append("jstg-abi=").append(jstgAbi).append('\n');
    out.append("opt=").append(opt).append('\n');
    out.append("flagfp=").append(flagFingerprintHex).append('\n');
    out.append("bootclosure=").append(bootClosureHex).append('\n');
    for (Map.Entry<String, String> entry : sortedDepKeys.entrySet()) {
      Objects.requireNonNull(entry.getKey(), "sortedDepKeys key");
      Objects.requireNonNull(entry.getValue(), "sortedDepKeys value");
      requireToken("sortedDepKeys key", entry.getKey());
      requireDigest("sortedDepKeys value", entry.getValue());
      out.append("dep=").append(entry.getKey()).append('=')
          .append(entry.getValue()).append('\n');
    }
    return out.toString().getBytes(StandardCharsets.UTF_8);
  }

  /**
   * Derives the deterministic incremental cache key for one module:
   * the lowercase hex SHA-256 of {@link #renderIncMaterial} over the
   * module's own digest, the ABI, the opt level, the flag
   * fingerprint, the boot-closure key, and the name-sorted upstream
   * incremental keys. Dependency values are the upstream modules' own
   * incremental keys, so the transitive closure is bound structurally:
   * any byte edit, flag flip, or boot change anywhere upstream moves
   * every downstream key.
   */
  public static String incKey(
      String moduleName,
      String normalizedDigestHex,
      String jstgAbi,
      String opt,
      List<String> extraArgs,
      Map<String, String> depKeys,
      List<String> bootHashes) {
    Objects.requireNonNull(extraArgs, "extraArgs");
    Objects.requireNonNull(depKeys, "depKeys");
    Objects.requireNonNull(bootHashes, "bootHashes");
    String flags = flagFingerprint(extraArgs);
    String boots = bootClosureKey(bootHashes);
    TreeMap<String, String> deps = new TreeMap<>();
    for (Map.Entry<String, String> entry : depKeys.entrySet()) {
      Objects.requireNonNull(entry.getKey(), "depKeys key");
      Objects.requireNonNull(entry.getValue(), "depKeys value");
      requireToken("depKeys key", entry.getKey());
      requireDigest("depKeys value", entry.getValue());
      deps.put(entry.getKey(), entry.getValue());
    }
    byte[] material = renderIncMaterial(
        moduleName, normalizedDigestHex, jstgAbi, opt, flags, boots, deps);
    return PkgCasModuleCache.sha256Hex(material);
  }

  /**
   * Diffs two incremental builds by key map: the sorted names whose
   * key is new or changed (codegen must rerun, in topological order),
   * plus the sorted names that vanished (their entries are GC
   * orphans). Unchanged names need no work. Null maps are empty
   * builds, never errors.
   */
  public static IncDiff incrementalChanged(
      Map<String, String> previous, Map<String, String> current) {
    Map<String, String> before =
        previous == null ? Map.of() : new TreeMap<>(previous);
    Map<String, String> after =
        current == null ? Map.of() : new TreeMap<>(current);
    for (Map.Entry<String, String> entry : before.entrySet()) {
      requireToken("previous key", entry.getKey());
      requireDigest("previous value", entry.getValue());
    }
    for (Map.Entry<String, String> entry : after.entrySet()) {
      requireToken("current key", entry.getKey());
      requireDigest("current value", entry.getValue());
    }
    Set<String> changed = new TreeSet<>();
    for (Map.Entry<String, String> entry : after.entrySet()) {
      if (!entry.getValue().equals(before.get(entry.getKey()))) {
        changed.add(entry.getKey());
      }
    }
    Set<String> removed = new TreeSet<>(before.keySet());
    removed.removeAll(after.keySet());
    return new IncDiff(List.copyOf(changed), List.copyOf(removed));
  }

  /**
   * Reads one entry through the snapshot cache, repairing it when the
   * disk is corrupt and the key is absent from {@code liveRoots} (the
   * program keys a fresh plan still looks up): a hit returns verified
   * bytes with no codegen; a clean miss runs {@code codegen} once and
   * stores atomically; a corrupt non-live entry is moved to {@code
   * quarantine/}, recomputed, and repaired with the same atomic
   * store plus read-your-write gate. A corrupt live-listed entry
   * rethrows fail-closed and is never moved, deleted, or overwritten.
   * Concurrent readers observe verified bytes, a clean miss window, or
   * a refusal — never a torn or substituted entry.
   */
  public static Recovery recover(
      Path cacheDir,
      SnapshotCache snapshots,
      String keyHex,
      byte[] material,
      Codegen codegen,
      Collection<String> liveRoots)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(snapshots, "snapshots");
    Objects.requireNonNull(keyHex, "keyHex");
    Objects.requireNonNull(material, "material");
    Objects.requireNonNull(codegen, "codegen");
    Objects.requireNonNull(liveRoots, "liveRoots");
    requireDigest("keyHex", keyHex);
    Set<String> live = new TreeSet<>();
    for (String root : liveRoots) {
      Objects.requireNonNull(root, "liveRoots element");
      requireDigest("liveRoots element", root);
      live.add(root);
    }
    Optional<byte[]> hit;
    try {
      hit = PkgCasModuleCache.lookup(cacheDir, keyHex);
    } catch (CacheCorruptException corrupt) {
      if (live.contains(keyHex)) {
        throw new CacheCorruptException(corrupt.stage(),
            "pkg-cas incremental cache: live entry corrupt, refusing repair: "
                + corrupt.getMessage());
      }
      Path specimen = quarantine(cacheDir, keyHex);
      snapshots.invalidate(keyHex);
      if (specimen == null) {
        Optional<byte[]> again = PkgCasModuleCache.lookup(cacheDir, keyHex);
        if (again.isPresent()) {
          snapshots.noteStored(keyHex, again.get());
          return new Recovery(Outcome.HIT, again.get(), null);
        }
      }
      byte[] fresh = codegen.generate(keyHex);
      if (fresh == null || fresh.length == 0) {
        throw new IOException(
            "pkg-cas incremental cache: codegen produced no bytes for " + keyHex);
      }
      PkgCasModuleCache.store(cacheDir, keyHex, material, fresh);
      snapshots.noteStored(keyHex, fresh);
      return new Recovery(Outcome.REPAIRED, fresh, specimen);
    }
    if (hit.isPresent()) {
      snapshots.noteStored(keyHex, hit.get());
      return new Recovery(Outcome.HIT, hit.get(), null);
    }
    byte[] fresh = codegen.generate(keyHex);
    if (fresh == null || fresh.length == 0) {
      throw new IOException(
          "pkg-cas incremental cache: codegen produced no bytes for " + keyHex);
    }
    PkgCasModuleCache.store(cacheDir, keyHex, material, fresh);
    snapshots.noteStored(keyHex, fresh);
    return new Recovery(Outcome.MISS_STORED, fresh, null);
  }

  /**
   * The sorted quarantine specimen file names in one cache directory.
   * A missing quarantine directory holds no specimens.
   */
  public static List<String> quarantineNames(Path cacheDir) throws IOException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Path dir = cacheDir.resolve(QUARANTINE_DIR);
    if (!Files.isDirectory(dir)) {
      return List.of();
    }
    Set<String> names = new TreeSet<>();
    try (Stream<Path> stream = Files.list(dir)) {
      for (Path file : stream.sorted().toList()) {
        String name = file.getFileName().toString();
        if (name.endsWith(QUARANTINE_SUFFIX)) {
          names.add(name);
        }
      }
    }
    return List.copyOf(names);
  }

  /**
   * Moves one corrupt entry to {@code quarantine/} under a
   * deterministic specimen name ({@code <key>.bad}, then {@code
   * <key>.1.bad}, and so on for the lowest free slot), so the
   * evidence survives beside the repaired entry. Returns the specimen
   * path, or null when the entry already raced away (a concurrent
   * repairer quarantined it first): the caller then re-reads the disk
   * instead of failing. Never overwrites an earlier specimen.
   */
  private static Path quarantine(Path cacheDir, String keyHex) throws IOException {
    Path dir = cacheDir.resolve(QUARANTINE_DIR);
    Files.createDirectories(dir);
    Path entry = cacheDir.resolve(keyHex + PkgCasModuleCache.ENTRY_SUFFIX);
    for (int slot = 0; ; slot++) {
      String name = slot == 0
          ? keyHex + QUARANTINE_SUFFIX
          : keyHex + "." + slot + QUARANTINE_SUFFIX;
      Path target = dir.resolve(name);
      if (Files.exists(target)) {
        continue;
      }
      try {
        try {
          Files.move(entry, target, StandardCopyOption.ATOMIC_MOVE);
        } catch (AtomicMoveNotSupportedException e) {
          Files.move(entry, target);
        }
        return target;
      } catch (NoSuchFileException gone) {
        return null;
      } catch (FileAlreadyExistsException taken) {
        continue;
      }
    }
  }

  private static void requireToken(String field, String value) {
    if (value.isEmpty() || value.indexOf('\n') >= 0 || value.indexOf('=') >= 0) {
      throw new IllegalArgumentException(
          field + " must be a non-empty =/newline-free token");
    }
  }

  private static void requireArg(String field, String value) {
    if (value.isEmpty() || value.indexOf('\n') >= 0 || value.indexOf('\r') >= 0) {
      throw new IllegalArgumentException(
          field + " must be a non-empty newline-free flag");
    }
  }

  private static void requireDigest(String field, String value) {
    if (!PkgCasModuleCache.isDigest(value)) {
      throw new IllegalArgumentException(
          field + " must be lowercase 64-hex SHA-256");
    }
  }
}
