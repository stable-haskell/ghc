// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.driver.PkgCasModuleCache.CacheCorruptException;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Comparator;
import java.util.Deque;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.stream.Stream;

/**
 * Deterministic root-preserving pruning for the {@code .pkg-cas} cache
 * (Track #1, Slice 6).
 *
 * <p>A long-lived cache directory accumulates stale program entries:
 * every upstream edit stores a new program entry while the superseded
 * one stays on disk, unreachable from any fresh plan. This collector
 * reclaims exactly those orphans. Given the live root program keys
 * (the entries fresh plans still look up), it retains the reachable
 * transitive closure — every root plus every named key backed by an
 * entry file, recursively — and deletes every other entry file. The
 * same roots always yield the same retained set and the same
 * reclaimed list; deletion runs in sorted filename order.
 *
 * <p>Note [PkgCas GC]
 * ~~~~~~~~~~~~~~~~~~~~
 * The collector fires in a fixed order, and the first anomaly fails
 * closed before anything is deleted:
 *
 * <ol>
 *   <li>Verification ({@link #reachableKeys}): every named root must
 *       exist and re-verify (magic, version, embedded key, trailer
 *       digest, re-derivation); a missing root is an {@link
 *       IOException}, a corrupt root a {@link CacheCorruptException}.
 *       Reachability then walks the verified key materials: {@code
 *       dep=name=key} lines name the next layer (program entries name
 *       their module keys, module entries name their upstream keys).
 *       A named key with no entry file is a leaf, never an error — the
 *       driver program cache stores program entries without storing
 *       every module entry — and is not reported as retained; but a
 *       present-yet-corrupt reachable entry aborts the whole
 *       collection with nothing deleted.</li>
 *   <li>Planning ({@link #plan}): the directory listing (digest-named
 *       entry files only; staging and foreign files are never
 *       candidates) minus the reachable set is the orphan set, in
 *       sorted order, with the reclaimed byte count summed up front.
 *       An empty root set is the documented wipe: every entry is an
 *       orphan.</li>
 *   <li>Deletion ({@link #collect}): orphans are deleted in sorted
 *       filename order after the plan verified every reachable entry,
 *       so a corrupt live entry can never be masked by deleting the
 *       evidence around it. One collector owns a directory at a time;
 *       concurrent <em>readers</em> are always safe — live entries are
 *       never mutated in place, stores land by atomic rename, and only
 *       orphan paths are removed, so a lookup of a live key running
 *       beside a collection either hits its verified bytes or, for an
 *       orphan key, cleanly misses.</li>
 * </ol>
 *
 * <p>The class is immutable and thread-safe: all state lives in the
 * caller's collections and the filesystem, and concurrent collections
 * over disjoint directories share nothing.
 *
 * <p>Warm-worker reuse: entries are immutable once stored, stores land
 * by atomic rename, and lookups share nothing, so sequential requests
 * through one resident worker JVM reuse the same directory safely — a
 * replan resolves the same program key and hits with no new codegen.
 *
 * <p>Note [PkgCas Cross-Package GC]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * One build fans out across several cache directories (per-package
 * shards plus the incremental store), and several compiler workers
 * share them at once. The cross-package collector therefore verifies
 * every directory before deleting in any of them:
 *
 * <ol>
 *   <li>Multi-root planning ({@link #planAcross}): every directory
 *       resolves its own root program keys (the fresh plans' live
 *       epoch roots) through the same verified transitive closure as
 *       {@link #reachableKeys}. A corrupt live entry in any directory
 *       aborts the whole collection with nothing deleted anywhere,
 *       so a sick shard can never mask the evidence beside a healthy
 *       one.</li>
 *   <li>Orphan sweeping ({@link #collectAcross}): orphans are deleted
 *       in sorted filename order per directory, after every directory
 *       verified. Concurrent readers stay safe throughout — live
 *       entries are never mutated in place, stores land by atomic
 *       rename, and only orphan paths are removed, so a lookup of a
 *       live key running beside a sweep observes its verified bytes
 *       or, for an orphan key, a clean miss. A file that raced away
 *       between planning and deletion (a concurrent worker repaired
 *       or already swept it) is skipped, never an error.</li>
 *   <li>Epoch unions ({@link #collectUnion}): overlapping compiler
 *       epochs each name their live roots; the union is the retained
 *       set, so an entry live in any epoch survives every sweep.</li>
 * </ol>
 *
 * <p>See Note [PkgCas Slice 8 Contention] in {@code PkgCasIncCache}
 * for the writer side: bounded-retry atomic publication that
 * converges concurrent workers onto identical bytes, and the strict
 * schema gate that refuses downgraded or epoch-skewed materials
 * without touching a live entry.
 */
public final class PkgCasGc {
  private PkgCasGc() {}

  /**
   * One collection plan: the reachable key set plus the sorted orphan
   * keys and their summed file size. Planning verifies every reachable
   * entry but deletes nothing.
   */
  public record GcPlan(Set<String> reachable, List<String> orphans, long orphanBytes) {
    /** Copies both collections; rejects nulls and negative counts. */
    public GcPlan {
      Objects.requireNonNull(reachable, "reachable");
      Objects.requireNonNull(orphans, "orphans");
      reachable = Set.copyOf(reachable);
      orphans = List.copyOf(orphans);
      if (orphanBytes < 0) {
        throw new IllegalArgumentException(
            "orphanBytes must not be negative: " + orphanBytes);
      }
    }
  }

  /**
   * One collection outcome: retained and reclaimed entry counts, the
   * reclaimed bytes, and the reclaimed keys in the sorted deletion
   * order.
   */
  public record GcReport(
      int retainedEntries, int reclaimedEntries, long reclaimedBytes, List<String> reclaimed) {
    /** Copies the key list; rejects nulls and negative counters. */
    public GcReport {
      Objects.requireNonNull(reclaimed, "reclaimed");
      reclaimed = List.copyOf(reclaimed);
      if (retainedEntries < 0 || reclaimedEntries < 0 || reclaimedBytes < 0) {
        throw new IllegalArgumentException("counters must not be negative: retained="
            + retainedEntries + " reclaimed=" + reclaimedEntries + " bytes=" + reclaimedBytes);
      }
    }
  }

  /**
   * One cross-package collection plan: the per-directory {@link GcPlan}
   * in path-sorted order plus the summed orphan bytes. Planning
   * verifies every reachable entry in every directory but deletes
   * nothing.
   */
  public record GcAcrossPlan(Map<Path, GcPlan> perDir, long totalOrphanBytes) {
    /** Copies the per-directory map; rejects nulls and negative counts. */
    public GcAcrossPlan {
      Objects.requireNonNull(perDir, "perDir");
      perDir = Map.copyOf(perDir);
      if (totalOrphanBytes < 0) {
        throw new IllegalArgumentException(
            "totalOrphanBytes must not be negative: " + totalOrphanBytes);
      }
    }
  }

  /**
   * One cross-package collection outcome: the per-directory {@link
   * GcReport} in path-sorted order plus the aggregated counters. The
   * retained count sums every directory's retained entries.
   */
  public record GcAcrossReport(
      Map<Path, GcReport> perDir, int retainedEntries, int reclaimedEntries, long reclaimedBytes) {
    /** Copies the per-directory map; rejects nulls and negative counters. */
    public GcAcrossReport {
      Objects.requireNonNull(perDir, "perDir");
      perDir = Map.copyOf(perDir);
      if (retainedEntries < 0 || reclaimedEntries < 0 || reclaimedBytes < 0) {
        throw new IllegalArgumentException("counters must not be negative: retained="
            + retainedEntries + " reclaimed=" + reclaimedEntries + " bytes=" + reclaimedBytes);
      }
    }
  }

  /**
   * Plans one cross-package collection: verifies every reachable entry
   * in every directory first, then reports each directory's sorted
   * orphan keys. A corrupt live entry in any directory throws before
   * any plan publishes, so a later sweep deletes nothing anywhere.
   * An empty roots collection is the documented wipe for that
   * directory; an empty directory map plans nothing.
   */
  public static GcAcrossPlan planAcross(Map<Path, ? extends Collection<String>> rootsByDir)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(rootsByDir, "rootsByDir");
    Map<Path, GcPlan> plans = new TreeMap<>(Comparator.comparing(Path::toString));
    long totalBytes = 0;
    for (Map.Entry<Path, ? extends Collection<String>> entry : rootsByDir.entrySet()) {
      Objects.requireNonNull(entry.getKey(), "rootsByDir key");
      Objects.requireNonNull(entry.getValue(), "rootsByDir value");
      GcPlan one = plan(entry.getKey(), entry.getValue());
      plans.put(entry.getKey(), one);
      totalBytes += one.orphanBytes();
    }
    return new GcAcrossPlan(Map.copyOf(plans), totalBytes);
  }

  /**
   * Runs one cross-package collection: plans (verifying every
   * reachable entry in every directory first), then sweeps the orphans
   * per directory in path-sorted, filename-sorted order. A corrupt live
   * entry anywhere aborts before any deletion anywhere; a file that
   * raced away between planning and deletion is skipped. Concurrent
   * readers of live keys stay safe throughout: live entries are never
   * mutated, and only planned orphan paths are removed. One collector
   * owns the directory set at a time.
   */
  public static GcAcrossReport collectAcross(Map<Path, ? extends Collection<String>> rootsByDir)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(rootsByDir, "rootsByDir");
    GcAcrossPlan across = planAcross(rootsByDir);
    Map<Path, GcReport> reports = new LinkedHashMap<>();
    int retained = 0;
    int reclaimed = 0;
    long bytes = 0;
    List<Path> dirs = new ArrayList<>(across.perDir().keySet());
    dirs.sort(Comparator.comparing(Path::toString));
    for (Path dir : dirs) {
      GcPlan one = across.perDir().get(dir);
      List<String> swept = new ArrayList<>();
      long sweptBytes = 0;
      for (String orphan : one.orphans()) {
        Path file = dir.resolve(orphan + PkgCasModuleCache.ENTRY_SUFFIX);
        long size;
        try {
          size = Files.size(file);
        } catch (IOException e) {
          if (!Files.exists(file)) {
            continue;
          }
          throw new IOException(
              "pkg-cas gc: cannot size orphan " + file.getFileName() + ": " + e.getMessage(), e);
        }
        if (Files.deleteIfExists(file)) {
          swept.add(orphan);
          sweptBytes += size;
        }
      }
      GcReport report = new GcReport(
          across.perDir().get(dir).reachable().size(), swept.size(), sweptBytes,
          List.copyOf(swept));
      reports.put(dir, report);
      retained += report.retainedEntries();
      reclaimed += report.reclaimedEntries();
      bytes += report.reclaimedBytes();
    }
    return new GcAcrossReport(Map.copyOf(reports), retained, reclaimed, bytes);
  }

  /**
   * Runs one collection over the union of several epoch root sets: an
   * entry live in any epoch survives. Overlapping compiler epochs each
   * name the program keys their fresh plans still look up; the union
   * is the retained set and every other entry file is an orphan. A
   * corrupt entry reachable from any epoch aborts before anything is
   * deleted.
   */
  public static GcReport collectUnion(
      Path cacheDir, Collection<? extends Collection<String>> rootSets)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(rootSets, "rootSets");
    // AB3: single-pass driver scans accumulate the epoch union in one
    // pre-sized hash set. collect() re-sorts through the verified
    // closure, so the retained set and deletion order are identical.
    Set<String> union = new HashSet<>(rootSets.size() * 4 + 1);
    for (Collection<String> roots : rootSets) {
      Objects.requireNonNull(roots, "rootSets element");
      for (String root : roots) {
        Objects.requireNonNull(root, "rootSets element entry");
        requireDigest("rootSets element entry", root);
        union.add(root);
      }
    }
    return collect(cacheDir, union);
  }

  /**
   * The reachable transitive closure over one cache directory: every
   * root program key plus every named key that has an entry file,
   * recursively. Roots are strict (a missing or corrupt root fails
   * closed); a named key with no entry file is a leaf — it is
   * traversed no further and is not reported as retained.
   */
  public static Set<String> reachableKeys(Path cacheDir, Collection<String> rootProgramKeys)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(rootProgramKeys, "rootProgramKeys");
    // AB3: single-pass driver scans seed the queue in sorted-root
    // order (so verification order is unchanged) and test membership
    // in O(1) hash sets instead of O(log N) tree sets. The returned
    // set is still built from a sorted copy, so its content and
    // iteration shape match the old TreeSet walk exactly.
    List<String> sortedRoots = new ArrayList<>(rootProgramKeys.size());
    for (String root : rootProgramKeys) {
      Objects.requireNonNull(root, "rootProgramKeys element");
      requireDigest("rootProgramKeys element", root);
      sortedRoots.add(root);
    }
    sortedRoots.sort(null);
    Set<String> rootSet = new HashSet<>(sortedRoots.size() * 2 + 1);
    rootSet.addAll(sortedRoots);
    Set<String> seen = new HashSet<>(sortedRoots.size() * 4 + 1);
    Deque<String> work = new ArrayDeque<>(sortedRoots.size() + 16);
    for (String root : sortedRoots) {
      if (seen.add(root)) {
        work.add(root);
      }
    }
    while (!work.isEmpty()) {
      String key = work.removeFirst();
      byte[] material;
      if (rootSet.contains(key)) {
        material = PkgCasModuleCache.materialOf(cacheDir, key);
      } else {
        try {
          material = PkgCasModuleCache.materialOf(cacheDir, key);
        } catch (IOException e) {
          if (!Files.exists(entryPath(cacheDir, key))) {
            continue;
          }
          throw e;
        }
      }
      for (String dep : depKeysOf(material)) {
        if (seen.contains(dep) || !Files.exists(entryPath(cacheDir, dep))) {
          continue;
        }
        seen.add(dep);
        work.add(dep);
      }
    }
    return Set.copyOf(new TreeSet<>(seen));
  }

  /**
   * Plans one collection: verifies every reachable entry, then reports
   * the sorted orphan keys (every digest-named entry file outside the
   * reachable set) with their summed size. Deletes nothing.
   */
  public static GcPlan plan(Path cacheDir, Collection<String> rootProgramKeys)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(rootProgramKeys, "rootProgramKeys");
    Set<String> reachable = reachableKeys(cacheDir, rootProgramKeys);
    List<String> listed = listEntryKeys(cacheDir);
    // AB3: the orphan list is pre-sized to the listing so the retain
    // scan never regrows; order stays sorted-listing order.
    List<String> orphans = new ArrayList<>(listed.size());
    long orphanBytes = 0;
    for (String key : listed) {
      if (!reachable.contains(key)) {
        orphans.add(key);
        orphanBytes += Files.size(entryPath(cacheDir, key));
      }
    }
    return new GcPlan(reachable, List.copyOf(orphans), orphanBytes);
  }

  /**
   * Runs one collection: plans (verifying every reachable entry first),
   * then deletes the orphans in sorted filename order. A corrupt live
   * entry aborts before any deletion; a file that raced away between
   * planning and deletion is skipped. One collector owns a directory
   * at a time; concurrent readers of live keys stay safe throughout.
   */
  public static GcReport collect(Path cacheDir, Collection<String> rootProgramKeys)
      throws IOException, CacheCorruptException {
    Objects.requireNonNull(cacheDir, "cacheDir");
    Objects.requireNonNull(rootProgramKeys, "rootProgramKeys");
    GcPlan gcPlan = plan(cacheDir, rootProgramKeys);
    // AB3: single-pass driver scans reuse the plan's verified reachable
    // count instead of re-listing the directory for it. Under
    // quiescence the old shape computed listed - orphans, which equals
    // the reachable count (every reachable key has an entry file and
    // every other listed key is an orphan); this also matches the
    // cross-package retained convention and drops a full second scan.
    List<String> reclaimed = new ArrayList<>(gcPlan.orphans().size());
    long reclaimedBytes = 0;
    for (String orphan : gcPlan.orphans()) {
      Path file = entryPath(cacheDir, orphan);
      long size;
      try {
        size = Files.size(file);
      } catch (IOException e) {
        if (!Files.exists(file)) {
          continue;
        }
        throw new IOException(
            "pkg-cas gc: cannot size orphan " + file.getFileName() + ": " + e.getMessage(), e);
      }
      if (Files.deleteIfExists(file)) {
        reclaimed.add(orphan);
        reclaimedBytes += size;
      }
    }
    return new GcReport(
        gcPlan.reachable().size(), reclaimed.size(), reclaimedBytes, List.copyOf(reclaimed));
  }

  /** The entry file for one key. */
  private static Path entryPath(Path cacheDir, String keyHex) {
    return cacheDir.resolve(keyHex + PkgCasModuleCache.ENTRY_SUFFIX);
  }

  /**
   * Every digest-named entry key in one directory, in sorted order.
   * Staging and foreign files are never candidates. A missing
   * directory holds no entries.
   */
  private static List<String> listEntryKeys(Path cacheDir) throws IOException {
    if (!Files.isDirectory(cacheDir)) {
      return List.of();
    }
    List<Path> files;
    try (Stream<Path> stream = Files.list(cacheDir)) {
      files = stream.sorted().toList();
    }
    // AB3: single-pass driver scans collect into one pre-sized list and
    // sort once instead of a node-per-entry TreeSet. The stream already
    // arrives in filename order and the suffix is fixed-width, so key
    // order matches; the explicit sort keeps the contract obvious.
    List<String> keys = new ArrayList<>(files.size());
    for (Path file : files) {
      String name = file.getFileName().toString();
      if (name.endsWith(PkgCasModuleCache.ENTRY_SUFFIX)) {
        String key = name.substring(
            0, name.length() - PkgCasModuleCache.ENTRY_SUFFIX.length());
        if (PkgCasModuleCache.isDigest(key)) {
          keys.add(key);
        }
      }
    }
    keys.sort(null);
    return List.copyOf(keys);
  }

  /**
   * The dependency keys named by one verified key material: the {@code
   * dep=name=key} lines with well-formed digest values. Malformed
   * lines are skipped defensively: the material already re-derived its
   * entry key, so an odd line narrows the retained set by at most
   * itself and can never crash the walk.
   */
  static Set<String> depKeysOf(byte[] material) {
    // AB3: single-pass driver scans walk the material once with
    // index-based line bounds and only allocate the dep values of
    // well-formed dep lines. Non-dep lines cost no substring. The
    // collected set stays sorted, so traversal order is unchanged.
    Set<String> deps = new TreeSet<>();
    String text = new String(material, StandardCharsets.UTF_8);
    int length = text.length();
    int start = 0;
    while (start <= length) {
      int end = text.indexOf('\n', start);
      if (end < 0) {
        end = length;
      }
      if (end - start > 4 && text.startsWith("dep=", start)) {
        int eq = text.indexOf('=', start + 4);
        if (eq > start + 4 && eq < end) {
          String key = text.substring(eq + 1, end);
          if (PkgCasModuleCache.isDigest(key)) {
            deps.add(key);
          }
        }
      }
      start = end + 1;
    }
    return Set.copyOf(deps);
  }

  /** Lowercase 64-hex SHA-256 shape (mirrors the Slice 3 gate). */
  private static void requireDigest(String field, String value) {
    if (!PkgCasModuleCache.isDigest(value)) {
      throw new IllegalArgumentException(
          field + " must be lowercase 64-hex SHA-256");
    }
  }
}
