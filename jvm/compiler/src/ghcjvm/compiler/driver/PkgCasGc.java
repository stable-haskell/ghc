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
import java.util.Deque;
import java.util.List;
import java.util.Objects;
import java.util.Set;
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
    Set<String> roots = new TreeSet<>();
    for (String root : rootProgramKeys) {
      Objects.requireNonNull(root, "rootProgramKeys element");
      requireDigest("rootProgramKeys element", root);
      roots.add(root);
    }
    Set<String> seen = new TreeSet<>();
    Deque<String> work = new ArrayDeque<>();
    for (String root : roots) {
      if (seen.add(root)) {
        work.add(root);
      }
    }
    while (!work.isEmpty()) {
      String key = work.removeFirst();
      byte[] material;
      if (roots.contains(key)) {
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
    return Set.copyOf(seen);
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
    List<String> orphans = new ArrayList<>();
    long orphanBytes = 0;
    for (String key : listEntryKeys(cacheDir)) {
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
    int listed = listEntryKeys(cacheDir).size();
    List<String> reclaimed = new ArrayList<>();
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
        listed - gcPlan.orphans().size(), reclaimed.size(), reclaimedBytes, List.copyOf(reclaimed));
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
    Set<String> keys = new TreeSet<>();
    List<Path> files;
    try (Stream<Path> stream = Files.list(cacheDir)) {
      files = stream.sorted().toList();
    }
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
    Set<String> deps = new TreeSet<>();
    String text = new String(material, StandardCharsets.UTF_8);
    int start = 0;
    while (start <= text.length()) {
      int end = text.indexOf('\n', start);
      if (end < 0) {
        end = text.length();
      }
      String line = text.substring(start, end);
      if (line.startsWith("dep=")) {
        String rest = line.substring("dep=".length());
        int eq = rest.indexOf('=');
        if (eq > 0) {
          String key = rest.substring(eq + 1);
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
