// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.driver.PkgCasModuleCache.CacheCorruptException;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.FileSystemException;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Arrays;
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
 *
 * <p>Read throughput: verified disk bytes publish into the snapshot
 * without spare copies, and the quarantine listing filters in one pass.
 * See Note [Driver boot publish throughput] in {@code Resources}:
 * verified bytes and refusal behavior are unchanged, only the redundant
 * buffer and sort copies are gone.
 *
 * <p>Note [PkgCas Slice 8 Contention]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Several compiler workers share one cache directory at once, and a
 * collector may sweep beside them
 * (See Note [PkgCas Cross-Package GC] in {@code PkgCasGc}).
 * The writer side therefore coordinates without locks:
 *
 * <ol>
 *   <li>Publication ({@link WriterGate#storeOnce}): one atomic
 *       temp-file plus rename per attempt, retried a bounded number of
 *       times on transient filesystem failures. A fast path first
 *       re-reads the entry: verified identical bytes already on disk
 *       converge to {@code HIT_IDENTICAL} with zero writes, so any
 *       number of workers storing the same deterministic key never
 *       hammer the filesystem. A present-but-corrupt entry refuses
 *       fail-closed instead of being overwritten blindly — repair
 *       stays the quarantine path of {@link #recover} — and divergent
 *       bytes under one key refuse as key skew.</li>
 *   <li>Sweeping ({@link WriterGate#sweepOrphans}): the collector's
 *       orphan list minus the live epoch roots, deleted in sorted
 *       order. A live root is never unlinked even when mislisted, and
 *       a file that raced away between planning and deletion is
 *       skipped. The sweep writes nothing and mutates no live
 *       entry.</li>
 *   <li>Schema evolution ({@link #checkSchema}): epoch-bound materials
 *       carry exactly one {@code epoch=} and one {@code unit=} line
 *       under the {@code pkg-cas-inc-cache/v1} domain. An older or
 *       unknown domain, a missing or duplicated epoch/unit line, a
 *       malformed digest, or a digest that does not match the plan's
 *       epoch/unit refuses fail-closed — a downgraded or skew worker
 *       can never slip bytes past the gate — and the gate itself never
 *       creates, moves, or deletes an entry, so a refusal leaves every
 *       live entry untouched.</li>
 * </ol>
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

  /** Domain tag heading every canonical epoch document. */
  public static final String EPOCH_DOMAIN = "pkg-cas-epoch/v1";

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
      // The lookup copy is freshly allocated and owned by this call, so
      // it publishes directly: one clone out instead of two clones plus
      // a discarded spare. Callers still receive a copy, never the
      // published array, so snapshots stay immutable to readers.
      byte[] fresh = hit.get();
      AtomicReference<byte[]> mine = new AtomicReference<>(fresh);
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
   * Bounded-retry lock-free writer coordination over one {@code
   * .pkg-cas} directory (Track #1, Slice 8). No locks, no mutation of
   * live entries: publication is an atomic temp-file plus rename per
   * attempt, and sweeping only unlinks planned orphans outside the
   * live epoch roots. See Note [PkgCas Slice 8 Contention].
   */
  public static final class WriterGate {
    /** Upper bound on publication/sweep attempts per call. */
    public static final int MAX_ATTEMPTS = 8;

    /** The outcome of one {@link #storeOnce} call. */
    public enum StoreOutcome {
      /** The entry was published atomically and re-verified. */
      STORED,
      /** Verified identical bytes were already on disk; nothing written. */
      HIT_IDENTICAL,
    }

    /**
     * One publication outcome: what happened plus the verified bytes
     * (a copy). Concurrent workers storing the same deterministic key
     * converge: exactly one logical write wins and every worker
     * observes identical bytes.
     */
    public record StoreResult(StoreOutcome outcome, byte[] bytes) {
      /** Copies the bytes; rejects nulls and empty payloads. */
      public StoreResult {
        Objects.requireNonNull(outcome, "outcome");
        Objects.requireNonNull(bytes, "bytes");
        bytes = bytes.clone();
        if (bytes.length == 0) {
          throw new IllegalArgumentException("bytes must not be empty");
        }
      }
    }

    private WriterGate() {}

    /**
     * Publishes one entry with bounded-retry contention coordination: a
     * fast path first re-reads the entry (verified identical bytes
     * already on disk converge to {@link StoreOutcome#HIT_IDENTICAL}
     * with zero writes), otherwise one atomic temp-file plus rename
     * per attempt, retried on transient filesystem failures up to
     * {@code maxAttempts} (1 to 64). A present-but-corrupt entry
     * refuses fail-closed instead of being overwritten blindly, and
     * divergent bytes under one key refuse as key skew — repair stays
     * the quarantine path of {@link PkgCasIncCache#recover}. The final
     * read-your-write verification rejects a concurrent divergent
     * write under the same key.
     */
    public static StoreResult storeOnce(
        Path cacheDir, String keyHex, byte[] material, byte[] artifact, int maxAttempts)
        throws IOException, CacheCorruptException {
      Objects.requireNonNull(cacheDir, "cacheDir");
      Objects.requireNonNull(keyHex, "keyHex");
      Objects.requireNonNull(material, "material");
      Objects.requireNonNull(artifact, "artifact");
      requireDigest("keyHex", keyHex);
      if (maxAttempts < 1 || maxAttempts > 64) {
        throw new IllegalArgumentException(
            "maxAttempts must be 1..64, got: " + maxAttempts);
      }
      byte[] materialCopy = material.clone();
      byte[] artifactCopy = artifact.clone();
      try {
        Optional<byte[]> hit = PkgCasModuleCache.lookup(cacheDir, keyHex);
        if (hit.isPresent()) {
          if (Arrays.equals(hit.get(), artifactCopy)) {
            return new StoreResult(StoreOutcome.HIT_IDENTICAL, hit.get());
          }
          throw new CacheCorruptException(PkgCasModuleCache.STAGE_KEY,
              "pkg-cas writer gate: live entry holds divergent bytes for " + keyHex);
        }
      } catch (CacheCorruptException corrupt) {
        throw new CacheCorruptException(corrupt.stage(),
            "pkg-cas writer gate: refusing to overwrite a corrupt entry: "
                + corrupt.getMessage());
      }
      FileSystemException last = null;
      for (int attempt = 1; attempt <= maxAttempts; attempt++) {
        try {
          PkgCasModuleCache.store(cacheDir, keyHex, materialCopy, artifactCopy);
          last = null;
          break;
        } catch (FileSystemException busy) {
          last = busy;
          Thread.yield();
        }
      }
      if (last != null) {
        throw new IOException("pkg-cas writer gate: publication failed after "
            + maxAttempts + " attempts: " + last.getMessage(), last);
      }
      Optional<byte[]> roundTrip = PkgCasModuleCache.lookup(cacheDir, keyHex);
      if (roundTrip.isEmpty() || !Arrays.equals(roundTrip.get(), artifactCopy)) {
        throw new CacheCorruptException(PkgCasModuleCache.STAGE_DIGEST,
            "pkg-cas writer gate: concurrent writer diverged under " + keyHex);
      }
      return new StoreResult(StoreOutcome.STORED, roundTrip.get());
    }

    /**
     * Sweeps the collector's orphan list minus the live epoch roots in
     * sorted order, with bounded retries on transient filesystem
     * failures. A live root is never unlinked even when mislisted, and
     * a file that raced away between planning and deletion is skipped.
     * Returns the swept count. Nothing is written and no live entry is
     * mutated.
     */
    public static int sweepOrphans(
        Path cacheDir, List<String> orphans, Set<String> liveEpochRoots, int maxAttempts)
        throws IOException {
      Objects.requireNonNull(cacheDir, "cacheDir");
      Objects.requireNonNull(orphans, "orphans");
      Objects.requireNonNull(liveEpochRoots, "liveEpochRoots");
      if (maxAttempts < 1 || maxAttempts > 64) {
        throw new IllegalArgumentException(
            "maxAttempts must be 1..64, got: " + maxAttempts);
      }
      Set<String> live = new TreeSet<>();
      for (String root : liveEpochRoots) {
        Objects.requireNonNull(root, "liveEpochRoots element");
        requireDigest("liveEpochRoots element", root);
        live.add(root);
      }
      Set<String> targets = new TreeSet<>();
      for (String orphan : orphans) {
        Objects.requireNonNull(orphan, "orphans element");
        requireDigest("orphans element", orphan);
        if (!live.contains(orphan)) {
          targets.add(orphan);
        }
      }
      int swept = 0;
      for (String target : targets) {
        Path file = cacheDir.resolve(target + PkgCasModuleCache.ENTRY_SUFFIX);
        for (int attempt = 1; ; attempt++) {
          try {
            if (Files.deleteIfExists(file)) {
              swept++;
            }
            break;
          } catch (FileSystemException busy) {
            if (attempt >= maxAttempts) {
              throw new IOException("pkg-cas writer gate: sweep failed after "
                  + maxAttempts + " attempts: " + file.getFileName(), busy);
            }
            Thread.yield();
          }
        }
      }
      return swept;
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
   * Renders the canonical epoch document (the exact bytes hashed into
   * an epoch digest): the epoch domain tag plus one {@code epoch=}
   * line for the epoch token, each {@code \n}-terminated. A rotated
   * epoch names another token, so every epoch-bound key moves with
   * it; replaying an older epoch document against a newer plan refuses
   * at {@link #checkSchema} as epoch skew.
   */
  public static byte[] epochDocument(String epochToken) {
    Objects.requireNonNull(epochToken, "epochToken");
    requireToken("epochToken", epochToken);
    return (EPOCH_DOMAIN + "\n" + "epoch=" + epochToken + "\n")
        .getBytes(StandardCharsets.UTF_8);
  }

  /**
   * Renders the canonical epoch-bound key material: the {@link
   * #renderIncMaterial} document plus exactly one {@code epoch=} and
   * one {@code unit=} line, each {@code \n}-terminated. Epoch-bound
   * keys still walk the {@code PkgCasGc} collector unchanged (only
   * {@code dep=} lines name the next layer); the trailing lines bind
   * the material to one compiler epoch and one unit digest, which
   * {@link #checkSchema} enforces before any trust.
   */
  public static byte[] renderEpochMaterial(
      String moduleName,
      String normalizedDigestHex,
      String jstgAbi,
      String opt,
      String flagFingerprintHex,
      String bootClosureHex,
      Map<String, String> sortedDepKeys,
      String epochHex,
      String unitHex) {
    Objects.requireNonNull(epochHex, "epochHex");
    Objects.requireNonNull(unitHex, "unitHex");
    requireDigest("epochHex", epochHex);
    requireDigest("unitHex", unitHex);
    String base = new String(renderIncMaterial(moduleName, normalizedDigestHex, jstgAbi, opt,
        flagFingerprintHex, bootClosureHex, sortedDepKeys), StandardCharsets.UTF_8);
    return (base + "epoch=" + epochHex + "\n" + "unit=" + unitHex + "\n")
        .getBytes(StandardCharsets.UTF_8);
  }

  /**
   * Enforces the strict schema gate over one epoch-bound material
   * without touching any entry: the material must open with the
   * {@code pkg-cas-inc-cache/v1} domain (an older or unknown domain is
   * a downgrade and refuses with the version stage), carry exactly one
   * {@code epoch=} and one {@code unit=} line with well-formed digest
   * values (otherwise the bounds stage), and name exactly the plan's
   * epoch/unit digests (otherwise the key stage). Any refusal throws
   * fail-closed and creates, moves, or deletes nothing, so every live
   * entry survives the gate untouched.
   */
  public static void checkSchema(byte[] material, String wantEpochHex, String wantUnitHex)
      throws CacheCorruptException {
    Objects.requireNonNull(material, "material");
    Objects.requireNonNull(wantEpochHex, "wantEpochHex");
    Objects.requireNonNull(wantUnitHex, "wantUnitHex");
    requireDigest("wantEpochHex", wantEpochHex);
    requireDigest("wantUnitHex", wantUnitHex);
    String text = new String(material, StandardCharsets.UTF_8);
    if (!text.startsWith(INC_DOMAIN + "\n")) {
      throw new CacheCorruptException(PkgCasModuleCache.STAGE_VERSION,
          "pkg-cas schema gate: want domain " + INC_DOMAIN + ", material opens with "
              + headLine(text));
    }
    String epoch = null;
    String unit = null;
    int epochs = 0;
    int units = 0;
    int start = 0;
    while (start <= text.length()) {
      int end = text.indexOf('\n', start);
      if (end < 0) {
        end = text.length();
      }
      String line = text.substring(start, end);
      if (line.startsWith("epoch=")) {
        epochs++;
        epoch = line.substring("epoch=".length());
      } else if (line.startsWith("unit=")) {
        units++;
        unit = line.substring("unit=".length());
      }
      start = end + 1;
    }
    if (epochs != 1 || units != 1) {
      throw new CacheCorruptException(PkgCasModuleCache.STAGE_BOUNDS,
          "pkg-cas schema gate: want exactly one epoch= and one unit= line, saw "
              + epochs + " and " + units);
    }
    if (!PkgCasModuleCache.isDigest(epoch) || !PkgCasModuleCache.isDigest(unit)) {
      throw new CacheCorruptException(PkgCasModuleCache.STAGE_BOUNDS,
          "pkg-cas schema gate: malformed epoch/unit digest");
    }
    if (!epoch.equals(wantEpochHex)) {
      throw new CacheCorruptException(PkgCasModuleCache.STAGE_KEY,
          "pkg-cas schema gate: epoch skew (material names another epoch)");
    }
    if (!unit.equals(wantUnitHex)) {
      throw new CacheCorruptException(PkgCasModuleCache.STAGE_KEY,
          "pkg-cas schema gate: unit skew (material names another unit)");
    }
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
    // Sorted and deduplicated by the set itself: one pass, no
    // intermediate sorted list copy beside the result.
    Set<String> names = new TreeSet<>();
    try (Stream<Path> stream = Files.list(dir)) {
      stream.forEach(file -> {
        String name = file.getFileName().toString();
        if (name.endsWith(QUARANTINE_SUFFIX)) {
          names.add(name);
        }
      });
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

  /**
   * The printable first line of a material, capped for diagnostics:
   * non-printable bytes become {@code ?} so a downgrade report can
   * never smuggle control bytes into a log.
   */
  private static String headLine(String text) {
    int end = text.indexOf('\n');
    String first = end < 0 ? text : text.substring(0, end);
    if (first.length() > 64) {
      first = first.substring(0, 64) + "...";
    }
    StringBuilder out = new StringBuilder();
    for (int i = 0; i < first.length(); i++) {
      char c = first.charAt(i);
      out.append(c >= 0x20 && c < 0x7F ? c : '?');
    }
    return out.toString();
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
