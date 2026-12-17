// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.FileSystems;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.nio.file.attribute.PosixFilePermission;
import java.nio.file.attribute.PosixFilePermissions;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.stream.Stream;

/**
 * Launcher-internal packaged-native asset binder (Goal 0028 packaging).
 *
 * <p>Frozen asset contract (integrator-owned, implemented here, not
 * redesigned): the launcher jar carries an index at {@code
 * META-INF/ghcjvm/native.json} with schema {@code {"schema":1,"assets":
 * [{"path":string,"sha256":string,"role":string}]}}; asset jar entries live
 * at {@code native/<platform-key>/<filename>} where the platform key is
 * exactly a {@code PosixTermOps.layoutName()} value ({@code darwin64},
 * {@code linux-x86_64}, {@code linux-aarch64}); {@code sha256} is the
 * lowercase hex of the exact asset bytes; roles used are {@code "signal"}
 * (libposixsignal) and {@code "term"} if applicable.
 *
 * <p>{@link #bindPackagedAssets} reads the index, selects this platform's
 * assets, extracts each to a fresh {@code O_EXCL} file under a fresh
 * exclusive private temp dir, verifies bytes post-write, and {@link
 * System#setProperty sets} each role's binding property (currently {@code
 * signal} → {@code ghcjvm.posi.lib}) BEFORE the integrator's selection call
 * reads it. It never loads a library itself — selection stays
 * integrator-owned — and never touches repo, Nix store, or build-tree
 * paths; all paths derive from the given jar plus {@code java.io.tmpdir}.
 *
 * <p>Fresh private dirs: every bind creates a NEW randomized dir ({@code
 * ghcjvm-native-<pid>-<16 hex>} via atomic {@code mkdir} with {@code 0700}),
 * never a predictable per-PID reuse. The parent ({@code java.io.tmpdir})
 * must be an existing non-symlink directory, owner-writable, and writable
 * by NOBODY else (group/other write refuses); the target must be absent
 * (a preexisting symlink, directory, or file at the target refuses loudly,
 * distinguishing each kind). POSIX perms are verified post-create ({@code
 * 0700} dir, {@code 0600} files); anything else refuses. No
 * {@code createDirectories} fallback, no reuse, no guessing.
 *
 * <p>Call sequence (the integrator wires this order): {@code Reexec}
 * first, then this binder, then {@code NativeBootstrap} selection, then
 * {@link #releasePackagedAssets} to UNLINK after the native bind succeeds.
 * Never bind before the exec (the pre-exec image is discarded and anything
 * it extracted would leak); never select before binding (selectors read the
 * properties this sets); never unlink before the bind succeeds (the loader
 * needs the bytes present at bind time).
 *
 * <p>Lifecycle versus the process-lifetime binding: the {@code Arena.global}
 * native binding and the process-lifetime pipe are RETAINED for the life of
 * the process. {@link #releasePackagedAssets} and the JVM-shutdown hook
 * perform FILE REMOVAL ONLY — never an unload, never a close, never a
 * dispose of a live binding. After the native bind succeeds, the product
 * UNLINKS the extracted files plus the dir (via release); the loaded
 * library stays usable through the global binding (proven by continued
 * helper ops post-unlink on the qualified triple), and NOTHING remains to
 * clean — signal death leaves ZERO residue and depends on NO shutdown hook.
 * The shutdown hook covers only normal-exit cleanup of not-yet-unlinked
 * dirs (tests, pre-selection failures); it is never on the product death
 * path. There is no documented-residue waiver for product death paths.
 *
 * <p>Double-bind creates a SECOND fresh dir (no reuse): rebinding the same
 * jar extracts again to a new private dir and re-sets the properties to the
 * new bytes. Existing files are never clobbered within one extraction: a
 * same-named file with different bytes refuses loudly instead of being
 * overwritten (defense in depth; a fresh dir starts empty).
 *
 * <p>Failure semantics: every refusal is a loud {@link IllegalStateException}
 * naming the index entry, asset path, or expectation violated (missing or
 * corrupt index, unknown schema, unknown platform key, unknown role, no
 * asset for the current layout, sha mismatch, empty asset, traversal-shaped
 * path, ambiguous duplicate role, unsafe parent, preexisting target,
 * clobber attempt, IO failure). Properties are set only after ALL selected
 * assets are extracted and verified, so a failure never leaves a half-bound
 * property set. A failure AFTER the fresh dir exists deletes the incomplete
 * extraction immediately (catch/finally, best effort) before rethrowing —
 * ordinary errors never leak temp dirs. Release accepts ONLY dirs actually
 * returned by this binder in this JVM (owned-path registry); any other
 * path — including the temp root itself or lexical {@code ..} escapes —
 * refuses loudly.
 *
 * <p>Content-addressed inode cache (W21-2 cold-start floor, W33D
 * persistent root): macOS AMFI/syspolicyd re-scans every FRESH Mach-O inode
 * ({@code ~600 ms} pure, {@code ~1,200 ms} FFI per cold fork). The cache
 * keeps one verified inode per asset sha under {@code
 * ~/.cache/ghc-jvm/native-assets/<sha256>/<filename>}; each bind hard-links
 * that inode into its fresh randomized dir, so sequential cold forks
 * re-execute the SAME vnode (AMFI hit) across reboots and across
 * per-process tmpdir redirections, while every fresh-dir pin is unchanged:
 * the bound path still lives under a fresh {@code
 * ghcjvm-native-<pid>-<nonce>} dir ({@code 0700}), the bound file is still
 * owner-only ({@code 0600}, same inode as the cache entry), properties still
 * point into the fresh dir, and release/unlink/shutdown semantics are
 * identical. On ANY cache anomaly — disabled seam, missing/unusable home,
 * unsafe or non-owner-matching chain/root/sha dir, symlink, non-owner-only
 * file perms, sha mismatch, IO failure, filesystems without hardlinks — the
 * bind falls back silently to the existing fresh-dir write; refusal behavior
 * is unchanged (refusals still come only from the index/parent/target
 * checks above). A tampered entry is deleted best-effort (refused for this
 * bind via the fallback) and repopulated from pinned jar bytes on the next
 * bind.
 *
 * <p>Visibility: deliberately absent from {@link Loader#RTS_ALLOWLIST}
 * (launcher-internal; guest bytecode must not reach it), pinned by {@code
 * NativeAssetsCheck}.
 */
public final class NativeAssets {
  private NativeAssets() {}

  /** Index entry path inside the launcher jar (frozen). */
  static final String INDEX_ENTRY = "META-INF/ghcjvm/native.json";

  /** The only accepted index schema version (frozen). */
  static final int INDEX_SCHEMA = 1;

  /** Jar-entry prefix below which every asset must live. */
  static final String ASSET_PREFIX = "native/";

  /**
   * Jar-entry prefix for asset bytes (Goal 0028 integration seam):
   * {@code JarAsm} maps native-dir files under {@code NATIVE/}, so the
   * stored entry for index path {@code native/<key>/<file>} is {@code
   * NATIVE/native/<key>/<file>}.
   */
  static final String JAR_ASSET_PREFIX = "NATIVE/";

  /** Frozen platform keys: exactly the {@code PosixTermOps.layoutName()} values. */
  static final Set<String> PLATFORM_KEYS =
      Set.of("darwin64", "linux-x86_64", "linux-aarch64");

  /** Temp-dir name prefix; the full name appends PID plus 16 random hex. */
  static final String DIR_STEM = "ghcjvm-native-";

  /**
   * Role → binding property. {@code signal} binds the disposition library;
   * {@code term} has no {@code -D} seam (the term lane binds frozen libc
   * providers by absolute path), so a {@code term} asset for the current
   * platform refuses loudly rather than being silently dropped.
   */
  static final Map<String, String> ROLE_PROPERTY =
      Map.of("signal", PosixSignalOps.LIB_PROPERTY);

  /**
   * SLICE F: dirs with a shutdown hook already registered (dedupe; guarded
   * by lock), mapped to the registered hook thread so {@link
   * #releasePackagedAssets} can unregister the hook when the dir is
   * eagerly unlinked (no hook may fire at JVM exit for an already-removed
   * dir).
   */
  private static final Object HOOK_LOCK = new Object();

  private static final Map<Path, Thread> HOOKED = new HashMap<>();

  /** Dirs actually returned by this binder in this JVM (owned-only release). */
  private static final Object OWNED_LOCK = new Object();

  private static final Set<Path> OWNED = new HashSet<>();

  /**
   * Persistent cache chain below the user's home: {@code
   * .cache/ghc-jvm/native-assets}. Deliberately distinct from the fresh
   * {@code ghcjvm-native-} stem so leak probes keyed on the fresh stem never
   * observe persistent cache entries, and deliberately outside any tmpdir so
   * per-process {@code java.io.tmpdir} redirections and OS tmp purges never
   * evict validated vnodes.
   */
  static final String CACHE_HOME_DIR = ".cache";
  static final String CACHE_VENDOR_DIR = "ghc-jvm";
  static final String CACHE_ASSETS_DIR = "native-assets";

  /**
   * Test seam: {@code -Dghcjvm.nativeCache=off} (also {@code false}/{@code
   * fresh}) disables the inode cache and forces the legacy fresh-dir write.
   * Anything else (including unset) leaves the cache enabled.
   */
  static final String CACHE_MODE_PROPERTY = "ghcjvm.nativeCache";

  /**
   * Test seam: {@code -Dghcjvm.nativeCacheRoot=<abs dir>} redirects the cache
   * root (hermetic tests). The override is validated exactly like the
   * default root (safe parent, {@code 0700}, current-user owner, no symlink);
   * any deviation falls back to the fresh-dir write, never refuses.
   */
  static final String CACHE_ROOT_PROPERTY = "ghcjvm.nativeCacheRoot";

  /** Exact owner-only directory permissions required for cache levels. */
  private static final Set<PosixFilePermission> CACHE_DIR_WANT =
      Set.of(
          PosixFilePermission.OWNER_READ,
          PosixFilePermission.OWNER_WRITE,
          PosixFilePermission.OWNER_EXECUTE);

  /** Exact owner-only file permissions for cache entries (fresh-file pin). */
  private static final Set<PosixFilePermission> CACHE_FILE_WANT =
      Set.of(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE);

  /**
   * Wave 35C bind counters (observability only; never a refusal input): hard
   * inode-cache reuses, fresh-dir fallbacks (cache anomaly, tamper recovery,
   * or cache seam off), and total binds. Asserted by {@code
   * Wave35CColdWiredImageCheck}; production may log them via {@link
   * #cacheStats}.
   */
  static final java.util.concurrent.atomic.AtomicLong cacheHitCount =
      new java.util.concurrent.atomic.AtomicLong();
  static final java.util.concurrent.atomic.AtomicLong cacheFallbackCount =
      new java.util.concurrent.atomic.AtomicLong();
  static final java.util.concurrent.atomic.AtomicLong bindCount =
      new java.util.concurrent.atomic.AtomicLong();

  /** One-line {@code hits=N fallbacks=N binds=N} snapshot for stats and checks. */
  static String cacheStats() {
    return "native_cache_hits=" + cacheHitCount.get()
        + " native_cache_fallbacks=" + cacheFallbackCount.get()
        + " native_cache_binds=" + bindCount.get();
  }

  /** The current user's principal, or null when it cannot be determined. */
  private static Object currentOwnerKey() {
    try {
      String name = System.getProperty("user.name", "");
      if (name.isEmpty()) {
        return null;
      }
      return FileSystems.getDefault()
          .getUserPrincipalLookupService()
          .lookupPrincipalByName(name);
    } catch (Exception e) {
      return null;
    }
  }

  /** True only when {@code path} (never following a trailing symlink) is owned by {@code key}. */
  private static boolean ownerMatches(Path path, Object key) {
    try {
      return Files.getOwner(path, LinkOption.NOFOLLOW_LINKS).equals(key);
    } catch (Exception e) {
      return false;
    }
  }

  /** True only when {@code file} carries no group/other permission bit. */
  private static boolean ownerOnlyFile(Path file) {
    Set<PosixFilePermission> perms;
    try {
      perms = Files.getPosixFilePermissions(file);
    } catch (Exception e) {
      return false;
    }
    return !perms.contains(PosixFilePermission.GROUP_READ)
        && !perms.contains(PosixFilePermission.GROUP_WRITE)
        && !perms.contains(PosixFilePermission.GROUP_EXECUTE)
        && !perms.contains(PosixFilePermission.OTHERS_READ)
        && !perms.contains(PosixFilePermission.OTHERS_WRITE)
        && !perms.contains(PosixFilePermission.OTHERS_EXECUTE);
  }

  /**
   * Default persistent cache root: {@code ~/.cache/ghc-jvm/native-assets},
   * derived from {@code user.home} (no new flags or env reads: the JVM sets
   * that property). The chain is created level by level on the miss path,
   * each level current-user-owned and never via a symlink. Returns null when
   * the home is missing or any level cannot be secured (callers fall back to
   * the fresh-dir write).
   */
  private static Path persistentCacheRoot() {
    String home = System.getProperty("user.home", "");
    if (home == null || home.isEmpty()) {
      return null;
    }
    Path base;
    try {
      base = Path.of(home);
    } catch (Exception e) {
      return null;
    }
    if (!base.isAbsolute()) {
      return null;
    }
    Object ownerKey = currentOwnerKey();
    if (ownerKey == null) {
      return null;
    }
    Path dotCache = ensureSharedLevel(base.resolve(CACHE_HOME_DIR), ownerKey);
    if (dotCache == null) {
      return null;
    }
    Path vendor = ensureOwnedLevel(dotCache.resolve(CACHE_VENDOR_DIR), ownerKey);
    if (vendor == null) {
      return null;
    }
    return ensureOwnedLevel(vendor.resolve(CACHE_ASSETS_DIR), ownerKey);
  }

  /**
   * Ensures the shared {@code .cache} level: never a symlink, always a
   * current-user-owned directory. Missing levels are created {@code 0700};
   * preexisting levels keep their (usually {@code 0755}) mode — this shared
   * level is never chmodded — but group/other writability refuses (unsafe
   * parent). Returns null on ANY deviation (caller falls back).
   */
  private static Path ensureSharedLevel(Path dir, Object ownerKey) {
    if (Files.isSymbolicLink(dir)) {
      return null;
    }
    if (!Files.exists(dir, LinkOption.NOFOLLOW_LINKS)) {
      Path parent = dir.toAbsolutePath().getParent();
      if (parent == null
          || Files.isSymbolicLink(parent)
          || !Files.isDirectory(parent, LinkOption.NOFOLLOW_LINKS)) {
        return null;
      }
      try {
        Files.createDirectory(dir, PosixFilePermissions.asFileAttribute(CACHE_DIR_WANT));
      } catch (FileAlreadyExistsException e) {
        // Lost a creation race: fall through and validate the winner.
      } catch (Exception e) {
        return null;
      }
    }
    if (Files.isSymbolicLink(dir) || !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS)) {
      return null;
    }
    if (!ownerMatches(dir, ownerKey)) {
      return null;
    }
    try {
      Set<PosixFilePermission> perms = Files.getPosixFilePermissions(dir);
      if (perms.contains(PosixFilePermission.GROUP_WRITE)
          || perms.contains(PosixFilePermission.OTHERS_WRITE)) {
        return null;
      }
    } catch (Exception e) {
      return null;
    }
    return dir;
  }

  /**
   * Ensures an owned cache level ({@code ghc-jvm}, {@code native-assets}):
   * never a symlink, always a current-user-owned directory, exactly {@code
   * 0700}. Missing levels are created {@code 0700}; a preexisting level we
   * own is tightened to {@code 0700} (never loosened). Returns null on ANY
   * other deviation (caller falls back to the fresh-dir write).
   */
  private static Path ensureOwnedLevel(Path dir, Object ownerKey) {
    if (Files.isSymbolicLink(dir)) {
      return null;
    }
    if (!Files.exists(dir, LinkOption.NOFOLLOW_LINKS)) {
      Path parent = dir.toAbsolutePath().getParent();
      if (parent == null
          || Files.isSymbolicLink(parent)
          || !Files.isDirectory(parent, LinkOption.NOFOLLOW_LINKS)) {
        return null;
      }
      try {
        Files.createDirectory(dir, PosixFilePermissions.asFileAttribute(CACHE_DIR_WANT));
      } catch (FileAlreadyExistsException e) {
        // Lost a creation race: fall through and validate the winner.
      } catch (Exception e) {
        return null;
      }
    }
    if (Files.isSymbolicLink(dir) || !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS)) {
      return null;
    }
    if (!ownerMatches(dir, ownerKey)) {
      return null;
    }
    try {
      if (!Files.getPosixFilePermissions(dir).equals(CACHE_DIR_WANT)) {
        Files.setPosixFilePermissions(dir, CACHE_DIR_WANT);
        if (!Files.getPosixFilePermissions(dir).equals(CACHE_DIR_WANT)) {
          return null;
        }
      }
    } catch (Exception e) {
      return null;
    }
    return dir;
  }

  /**
   * Resolves the cache root: the {@code ghcjvm.nativeCacheRoot} override when
   * set, else {@code ~/.cache/ghc-jvm/native-assets}. Returns null when the
   * cache seam is off (callers fall back to the fresh-dir write).
   */
  private static Path cacheRoot() {
    String mode = System.getProperty(CACHE_MODE_PROPERTY, "");
    if (mode.equalsIgnoreCase("off")
        || mode.equalsIgnoreCase("false")
        || mode.equalsIgnoreCase("fresh")) {
      return null;
    }
    String override = System.getProperty(CACHE_ROOT_PROPERTY, "");
    if (!override.isEmpty()) {
      return Path.of(override);
    }
    return persistentCacheRoot();
  }

  /**
   * Returns the cache path for {@code (shaHex, fileName)} for tests to
   * inspect (package-private; the file may or may not exist). Returns null
   * when the cache seam is off or the root cannot be resolved.
   */
  static Path locateCachedFile(String shaHex, String fileName) {
    Path root = cacheRoot();
    if (root == null) {
      return null;
    }
    return root.resolve(shaHex).resolve(fileName);
  }

  /**
   * Ensures {@code dir} exists as an owner-only ({@code 0700}) directory
   * owned by the current user and not a symlink. Creates exactly one level
   * (the parent must already be safe per {@link #validateParent}); on ANY
   * deviation returns null (caller falls back to the fresh-dir write).
   */
  private static Path ensureCacheDir(Path dir, Object ownerKey) {
    if (Files.isSymbolicLink(dir)) {
      return null;
    }
    if (!Files.exists(dir, LinkOption.NOFOLLOW_LINKS)) {
      // Light parent gate (deliberately NOT validateParent): shared sticky
      // parents (/tmp, shell TMPDIRs) are normal for a persistent cache.
      // Confinement comes from the 0700 current-user-owned dir plus sha
      // verification below, never from parent secrecy; a hostile pre-created
      // root fails the owner check that follows. The strict validateParent
      // remains the gate for fresh extraction dirs (pinned by
      // NativeAssetsCheck).
      Path parent = dir.toAbsolutePath().getParent();
      if (parent == null
          || Files.isSymbolicLink(parent)
          || !Files.isDirectory(parent, LinkOption.NOFOLLOW_LINKS)) {
        return null;
      }
      try {
        Files.createDirectory(
            dir, PosixFilePermissions.asFileAttribute(CACHE_DIR_WANT));
      } catch (FileAlreadyExistsException e) {
        // Lost a creation race: fall through and validate the winner.
      } catch (Exception e) {
        return null;
      }
    }
    if (Files.isSymbolicLink(dir) || !Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS)) {
      return null;
    }
    if (!ownerMatches(dir, ownerKey)) {
      return null;
    }
    try {
      if (!Files.getPosixFilePermissions(dir).equals(CACHE_DIR_WANT)) {
        return null;
      }
    } catch (Exception e) {
      return null;
    }
    return dir;
  }

  /**
   * Atomically publishes {@code bytes} as {@code shaDir/fileName}: O_EXCL
   * sibling temp write, fsync, owner-only {@code 0600}, then {@code
   * ATOMIC_MOVE}. A lost move race means a concurrent writer published first
   * (true; the caller validates the winner). The temp file is always removed
   * on failure, so a failed publish never litters the cache.
   */
  private static boolean storeAtomically(Path shaDir, String fileName, byte[] bytes) {
    Path tmp = null;
    try {
      // Cold-start: the nonce only decorrelates concurrent publishers (the
      // O_EXCL create plus ATOMIC_MOVE decide the winner); a
      // ThreadLocalRandom nonce is sufficient and avoids seeding a
      // SecureRandom on every cache publish.
      long nonce = java.util.concurrent.ThreadLocalRandom.current().nextLong();
      tmp = shaDir.resolve(
          tmpName(fileName, ProcessHandle.current().pid(), Long.toHexString(nonce)));
      try {
        Files.createFile(tmp, PosixFilePermissions.asFileAttribute(CACHE_FILE_WANT));
      } catch (UnsupportedOperationException e) {
        Files.createFile(tmp);
      }
      try (FileChannel ch = FileChannel.open(tmp, StandardOpenOption.WRITE)) {
        ch.write(ByteBuffer.wrap(bytes));
        ch.force(true);
      }
      try {
        Files.setPosixFilePermissions(tmp, CACHE_FILE_WANT);
      } catch (Exception ignored) {
        // Best effort on non-POSIX filesystems; verified by the caller.
      }
      try {
        Files.move(tmp, shaDir.resolve(fileName), StandardCopyOption.ATOMIC_MOVE);
      } catch (FileAlreadyExistsException e) {
        return true;
      }
      tmp = null;
      return true;
    } catch (Exception e) {
      return false;
    } finally {
      if (tmp != null) {
        try {
          Files.deleteIfExists(tmp);
        } catch (Exception ignored) {
          // Best effort: a leftover sibling temp never blocks the fallback.
        }
      }
    }
  }

  /** Cold cache-tmp naming: the single concatenation lives off the publish path. */
  private static String tmpName(String fileName, long pid, String hex) {
    return "." + fileName + ".tmp-" + pid + "-" + hex;
  }

  /** Cold cache-entry label: the single concatenation lives off the validate path. */
  private static String cacheEntryWhat(String fileName) {
    return "cache entry " + fileName;
  }

  /**
   * Validates (populating on miss) and returns the cache file for {@code
   * (fileName, bytes)}: the entry must be a non-symlink regular file owned
   * by the current user with owner-only permissions whose bytes hash to the
   * sha of {@code bytes}. Returns null on ANY anomaly (caller falls back to
   * the fresh-dir write). A sha-mismatching entry is removed best-effort so
   * the next bind repopulates.
   */
  static Path cachedFileForBytes(String fileName, byte[] bytes) {
    if (fileName == null || bytes == null || bytes.length == 0) {
      return null;
    }
    // SLICE F single-pass SHA-256: the caller's staged bytes are hashed
    // exactly once here (the bind path passes its precomputed pin through
    // the 3-arg overload below instead of re-hashing).
    return cachedFileForBytes(fileName, bytes, sha256Hex(bytes));
  }

  /**
   * SLICE F single-pass SHA-256 overload: {@code shaHex} must be {@code
   * sha256Hex(bytes)} computed by the caller (the bind stages each asset
   * once and reuses the pin for staging, cache populate, and
   * verification). Package-private: same-package launcher wiring only.
   */
  static Path cachedFileForBytes(String fileName, byte[] bytes, String shaHex) {
    try {
      if (fileName == null || bytes == null || bytes.length == 0 || shaHex == null) {
        return null;
      }
      validateFileName(fileName, cacheEntryWhat(fileName));
      Object ownerKey = currentOwnerKey();
      if (ownerKey == null) {
        return null;
      }
      Path root = cacheRoot();
      if (root == null || ensureCacheDir(root, ownerKey) == null) {
        return null;
      }
      if (!isLowerHex64(shaHex)) {
        return null;
      }
      Path shaDir = ensureCacheDir(root.resolve(shaHex), ownerKey);
      if (shaDir == null) {
        return null;
      }
      Path cached = shaDir.resolve(fileName);
      if (Files.isSymbolicLink(cached)) {
        try {
          Files.deleteIfExists(cached);
        } catch (Exception e) {
          return null;
        }
      }
      if (!Files.exists(cached, LinkOption.NOFOLLOW_LINKS)
          && !storeAtomically(shaDir, fileName, bytes)) {
        return null;
      }
      if (Files.isSymbolicLink(cached)
          || !Files.isRegularFile(cached, LinkOption.NOFOLLOW_LINKS)
          || !ownerMatches(cached, ownerKey)
          || !ownerOnlyFile(cached)) {
        return null;
      }
      // SLICE F single-pass SHA-256: compare the reread bytes against the
      // staged bytes directly (constant-time equality, no second hash —
      // strictly stronger than re-hashing and comparing digests).
      byte[] back = Files.readAllBytes(cached);
      if (back.length == 0 || !MessageDigest.isEqual(back, bytes)) {
        try {
          Files.deleteIfExists(cached);
        } catch (Exception ignored) {
          // Best effort; the fallback below still succeeds.
        }
        return null;
      }
      return cached;
    } catch (Exception e) {
      return null;
    }
  }

  /**
   * Binds {@code target} (inside the caller's fresh owned dir) to the cached
   * inode for {@code (fileName, bytes)}: validates/populates the cache entry
   * against the pinned {@code shaHex}, hard-links it to {@code target}, and
   * normalizes the shared inode to {@code 0600} (the fresh-file pin). Returns
   * false on ANY anomaly; the caller then performs the legacy fresh-dir
   * write. Never refuses: every refusal still originates from the
   * index/parent/target checks in {@link #bindPackagedAssets}.
   */
  private static boolean linkOrStoreCached(Path target, String fileName, byte[] bytes, String shaHex) {
    // SLICE F single-pass SHA-256: forward the caller's precomputed pin
    // (no re-hash of the staged bytes); the cache entry itself was just
    // byte-verified inside cachedFileForBytes against these same bytes,
    // so no second read+hash of the cache path is needed. Any anomaly
    // still falls back (false), never refuses.
    Path cached = cachedFileForBytes(fileName, bytes, shaHex);
    if (cached == null) {
      return false;
    }
    try {
      Files.createLink(target, cached);
    } catch (Exception e) {
      try {
        Files.deleteIfExists(target);
      } catch (Exception ignored) {
        // Best effort; the caller's fresh write reports its own errors.
      }
      return false;
    }
    try {
      Files.setPosixFilePermissions(target, CACHE_FILE_WANT);
    } catch (Exception ignored) {
      if (!ownerOnlyFile(target)) {
        try {
          Files.deleteIfExists(target);
        } catch (Exception ignored2) {
          // Best effort; the caller's fresh write reports its own errors.
        }
        return false;
      }
    }
    return true;
  }

  /**
   * One index row: the jar entry, its pinned sha, and its binding role.
   */
  private static final class Asset {
    final String path;
    final String sha256;
    final String role;

    Asset(String path, String sha256, String role) {
      this.path = path;
      this.sha256 = sha256;
      this.role = role;
    }
  }

  /**
   * Binds this platform's packaged native assets: extracts each selected
   * asset to a fresh {@code O_EXCL} file under a FRESH exclusive private
   * temp dir, verifies post-write bytes against the pinned sha, sets each
   * role's binding property, registers JVM-shutdown file removal, and
   * returns the owned dir. Every call creates a NEW randomized dir; no
   * reuse across binds.
   *
   * @param jarPath the launcher jar carrying the index and assets
   * @return the owned temp dir holding the extracted assets
   * @throws NullPointerException when {@code jarPath} is null
   * @throws IllegalStateException on every refusal (missing/corrupt index,
   *     unknown schema, unknown platform key, unknown role, no asset for
   *     the current layout, sha mismatch, empty asset, traversal path,
   *     duplicate role, unsafe parent, preexisting target, clobber attempt,
   *     IO failure). A failure after the fresh dir exists deletes the
   *     incomplete extraction before rethrowing.
   */
  public static Path bindPackagedAssets(Path jarPath) {
    return bindPackagedAssetsCore(jarPath, null, true);
  }

  /**
   * SLICE F: eager-unlink bind without the JVM-shutdown hook. Identical
   * validation, staging, and refusal contract to {@link
   * #bindPackagedAssets}; skips {@code registerShutdownRemoval} because the
   * caller unlinks eagerly on every post-bind path (success and selection
   * failure alike — see {@code JarMain}), so no hook could ever observe a
   * not-yet-unlinked dir. Package-private: same-package launcher wiring
   * only (the frozen two-method public surface is pinned by {@code
   * NativeAssetsCheck}).
   */
  static Path bindPackagedAssetsNoHook(Path jarPath) {
    return bindPackagedAssetsCore(jarPath, null, false);
  }

  /**
   * SLICE F single-open bind: reuse the caller's already-open {@link
   * Main.LazyJar} scan instead of opening the same archive a second time.
   * The index and asset bytes inflate through the shared view ({@code
   * fetchAsset}, pinned-sha verified exactly like the staged path); the
   * caller must pass the archive the view scans. Package-private:
   * same-package launcher wiring only.
   */
  static Path bindPackagedAssets(Path jarPath, Main.LazyJar lazy, boolean registerHook) {
    Objects.requireNonNull(lazy, "REFUSED: NativeAssets lazy jar view must not be null");
    return bindPackagedAssetsCore(jarPath, lazy, registerHook);
  }

  /** Shared bind core behind the three entry shapes above. */
  private static Path bindPackagedAssetsCore(Path jarPath, Main.LazyJar lazy, boolean registerHook) {
    Objects.requireNonNull(jarPath, "REFUSED: NativeAssets jarPath must not be null");
    if (!Files.isRegularFile(jarPath)) {
      throw coldNotRegular(jarPath);
    }
    String layout = PosixTermOps.layoutName();
    Map<Asset, byte[]> staged = new HashMap<>();
    List<Asset> selected = lazy != null
        ? stageFromLazy(lazy, layout, jarPath, staged)
        : stageFromJar(jarPath, layout, staged);
    Path dir = createOwnedDir();
    try {
      Map<String, Path> bound = populateDir(dir, selected, staged);
      for (Map.Entry<String, Path> e : bound.entrySet()) {
        System.setProperty(
            ROLE_PROPERTY.get(e.getKey()), e.getValue().toAbsolutePath().toString());
      }
      // SLICE F: eager-unlink callers (see JarMain) skip the shutdown hook
      // — they release on every post-bind path, so no hook could ever fire
      // on a not-yet-unlinked dir. Hooked binds keep the hook for the
      // normal-exit cleanup of not-yet-unlinked dirs (tests included).
      if (registerHook) {
        registerShutdownRemoval(dir);
      }
      bindCount.incrementAndGet();
      return dir;
    } catch (IllegalStateException e) {
      deleteRecursively(dir);
      forgetOwned(dir);
      throw e;
    } catch (RuntimeException e) {
      deleteRecursively(dir);
      forgetOwned(dir);
      throw e;
    }
  }

  /**
   * Single-open product staging: index + assets inflate through the
   * caller's scan (no second JarFile open/parse). Every byte below is
   * pinned-sha verified exactly once (the single SHA-256 pass per
   * asset); absent entries refuse loudly, never synthesized.
   */
  private static List<Asset> stageFromLazy(
      Main.LazyJar lazy, String layout, Path jarPath, Map<Asset, byte[]> staged) {
    try {
      byte[] indexRaw = lazy.fetchAsset(INDEX_ENTRY);
      if (indexRaw.length == 0) {
        throw new IllegalStateException(
            "REFUSED: NativeAssets index is empty (0 bytes): " + INDEX_ENTRY);
      }
      List<Asset> assets = parseIndex(new String(indexRaw, StandardCharsets.UTF_8));
      List<Asset> selected = selectLayout(assets, layout);
      for (Asset asset : selected) {
        stageOneLazy(lazy, asset, staged);
      }
      return selected;
    } catch (IOException e) {
      throw coldCannotRead(jarPath, e);
    }
  }

  /** Staged-asset lookup key: the index-path join shared by both staging arms. */
  private static String stagePath(Asset asset) {
    return JAR_ASSET_PREFIX + asset.path;
  }

  /** Stage one lazy asset: emptiness and the pinned-sha gate, then stage. */
  private static void stageOneLazy(Main.LazyJar lazy, Asset asset, Map<Asset, byte[]> staged)
      throws IOException {
    byte[] bytes = lazy.fetchAsset(stagePath(asset));
    if (bytes.length == 0) {
      throw coldEmptyAsset(asset);
    }
    verifyStagedSha(asset, bytes);
    staged.put(asset, bytes);
  }

  /** Jar-file staging: the same gates as {@link #stageFromLazy} over a fresh open. */
  private static List<Asset> stageFromJar(
      Path jarPath, String layout, Map<Asset, byte[]> staged) {
    try (JarFile jar = new JarFile(jarPath.toFile())) {
      JarEntry indexEntry = jar.getJarEntry(INDEX_ENTRY);
      if (indexEntry == null) {
        throw coldMissingIndex(jarPath);
      }
      // W304: same loud empty-index refusal as the lazy staging arm,
      // instead of a generic parser corruption diagnostic on "".
      byte[] indexRaw = readBytes(jar, indexEntry, INDEX_ENTRY);
      if (indexRaw.length == 0) {
        throw new IllegalStateException(
            "REFUSED: NativeAssets index is empty (0 bytes): " + INDEX_ENTRY);
      }
      List<Asset> assets = parseIndex(new String(indexRaw, StandardCharsets.UTF_8));
      List<Asset> selected = selectLayout(assets, layout);
      for (Asset asset : selected) {
        stageOneJar(jar, jarPath, asset, staged);
      }
      return selected;
    } catch (IOException e) {
      throw coldCannotRead(jarPath, e);
    }
  }

  /** Stage one jar asset: lookup, emptiness, the single sha pass, then stage. */
  private static void stageOneJar(
      JarFile jar, Path jarPath, Asset asset, Map<Asset, byte[]> staged) throws IOException {
    // Integration seam: JarAsm stores native-dir files under NATIVE/
    // while index paths stay native/<key>/<file>; the lookup joins both.
    JarEntry entry = jar.getJarEntry(stagePath(asset));
    if (entry == null) {
      throw coldMissingAsset(jarPath, asset);
    }
    byte[] bytes = readBytes(jar, entry, asset.path);
    if (bytes.length == 0) {
      throw coldEmptyAsset(asset);
    }
    // SLICE F single-pass SHA-256: each staged asset is hashed exactly
    // once here; cache populate and post-write verification below reuse
    // these bytes (byte equality, no re-hash).
    verifyStagedSha(asset, bytes);
    staged.put(asset, bytes);
  }

  /**
   * SLICE F single-pass SHA-256 gate shared by both staging arms: each
   * staged asset is hashed exactly once here.
   */
  private static void verifyStagedSha(Asset asset, byte[] bytes) {
    String actual = sha256Hex(bytes);
    if (!actual.equals(asset.sha256)) {
      throw coldShaMismatch(asset, actual);
    }
  }

  /** Populate the fresh owned dir from the staged bytes; returns the role bindings. */
  private static Map<String, Path> populateDir(
      Path dir, List<Asset> selected, Map<Asset, byte[]> staged) {
    Map<String, Path> bound = new HashMap<>();
    for (Asset asset : selected) {
      populateOne(dir, asset, staged.get(asset), bound);
    }
    return bound;
  }

  /** Populate one asset: clobber-gated reuse or the cache-then-verify fresh path. */
  private static void populateOne(
      Path dir, Asset asset, byte[] bytes, Map<String, Path> bound) {
    String fileName = fileNameOf(asset.path);
    Path target = dir.resolve(fileName);
    if (Files.exists(target, LinkOption.NOFOLLOW_LINKS)) {
      verifyExisting(target, asset);
    } else {
      // W21-2: reuse the verified cache inode when possible; any cache
      // anomaly falls back to the legacy fresh-dir write below (never a
      // new refusal: the pins above still refuse exactly as before).
      // Wave 35C: count hits vs fallbacks (observability only).
      if (linkOrStoreCached(target, fileName, bytes, asset.sha256)) {
        cacheHitCount.incrementAndGet();
      } else {
        cacheFallbackCount.incrementAndGet();
        writeFresh(target, bytes, asset.path);
      }
      // SLICE F single-pass SHA-256: verify what landed on disk by
      // byte equality against the staged bytes (already hashed once
      // above) — no second hash pass over the asset.
      verifyWritten(target, bytes);
    }
    bound.put(asset.role, target);
  }

  /** Clobber gate: a preexisting target must already hash to the pinned sha. */
  private static void verifyExisting(Path target, Asset asset) {
    byte[] existing;
    try {
      existing = Files.readAllBytes(target);
    } catch (IOException e) {
      throw coldCannotReread(target, e);
    }
    if (!sha256Hex(existing).equals(asset.sha256)) {
      throw coldNoClobber(target, asset);
    }
  }

  /** Post-write gate: the bytes on disk must equal the staged bytes. */
  private static void verifyWritten(Path target, byte[] bytes) {
    byte[] reread;
    try {
      reread = Files.readAllBytes(target);
    } catch (IOException e) {
      throw coldCannotVerify(target, e);
    }
    if (reread.length == 0 || !MessageDigest.isEqual(reread, bytes)) {
      throw coldVerifyFailed(target);
    }
  }

  /** Cold not-a-file refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldNotRegular(Path jarPath) {
    return new IllegalStateException(
        "REFUSED: NativeAssets jar is not an existing regular file: " + jarPath);
  }

  /** Cold empty-asset refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldEmptyAsset(Asset asset) {
    return new IllegalStateException(
        "REFUSED: NativeAssets asset is empty (0 bytes): " + asset.path);
  }

  /** Cold sha-mismatch refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldShaMismatch(Asset asset, String actual) {
    return new IllegalStateException(
        "REFUSED: NativeAssets sha256 mismatch for "
            + asset.path
            + ": index pins "
            + asset.sha256
            + " but jar bytes hash to "
            + actual);
  }

  /** Cold unreadable-jar refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldCannotRead(Path jarPath, IOException e) {
    return new IllegalStateException(
        "REFUSED: NativeAssets cannot read jar " + jarPath + ": " + e, e);
  }

  /** Cold missing-index refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldMissingIndex(Path jarPath) {
    return new IllegalStateException(
        "REFUSED: NativeAssets index missing: jar " + jarPath + " has no " + INDEX_ENTRY);
  }

  /** Cold missing-asset refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldMissingAsset(Path jarPath, Asset asset) {
    return new IllegalStateException(
        "REFUSED: NativeAssets jar " + jarPath + " lacks indexed asset " + asset.path);
  }

  /** Cold re-read refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldCannotReread(Path target, IOException e) {
    return new IllegalStateException(
        "REFUSED: NativeAssets cannot re-read existing " + target + ": " + e, e);
  }

  /** Cold clobber refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldNoClobber(Path target, Asset asset) {
    return new IllegalStateException(
        "REFUSED: NativeAssets refuses to clobber "
            + target
            + ": existing bytes do not match the pinned sha for "
            + asset.path);
  }

  /** Cold verify-read refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldCannotVerify(Path target, IOException e) {
    return new IllegalStateException(
        "REFUSED: NativeAssets cannot verify written " + target + ": " + e, e);
  }

  /** Cold post-write refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldVerifyFailed(Path target) {
    return new IllegalStateException(
        "REFUSED: NativeAssets post-write verification failed for " + target);
  }

  /**
   * Best-effort recursive FILE REMOVAL ONLY of an owned extraction dir:
   * the product calls this to UNLINK after the native bind succeeds (the
   * loaded library stays usable through the {@code Arena.global} binding;
   * nothing remains to clean, so signal death leaves zero residue with no
   * hook dependence), and tests call it for not-yet-unlinked dirs. It never
   * unloads or closes a live binding. Deletion failures are swallowed (best
   * effort). OWNED ONLY: the dir must have been returned by {@link
   * #bindPackagedAssets} (or {@link #createExclusiveDir} in tests) in this
   * JVM; any other path — including the temp root itself, unowned siblings,
   * or lexical {@code ..} escapes — refuses loudly.
   */
  public static void releasePackagedAssets(Path dir) {
    if (dir == null) {
      return;
    }
    Path abs = dir.toAbsolutePath().normalize();
    synchronized (OWNED_LOCK) {
      if (!OWNED.contains(abs)) {
        throw coldReleaseUnowned(dir);
      }
    }
    Path tmp = Path.of(System.getProperty("java.io.tmpdir", "")).toAbsolutePath().normalize();
    if (abs.equals(tmp)) {
      throw coldReleaseRoot(dir);
    }
    if (!abs.startsWith(tmp)) {
      throw coldReleaseOutside(dir);
    }
    // W304: forget ownership on release — a second release of the same
    // path must refuse as unowned, and OWNED must not leak one entry
    // per bind for the life of the JVM.
    forgetOwned(dir);
    deleteRecursively(dir);
    // SLICE F: the dir is eagerly unlinked — unregister its shutdown hook
    // (if any) so no hook fires at JVM exit for an already-removed dir.
    // Hook-less binds are a no-op here.
    removeShutdownRemoval(abs);
  }

  /** Drops {@code dir} from the owned registry (W304; see releasePackagedAssets). */
  private static void forgetOwned(Path dir) {
    Path abs = dir.toAbsolutePath().normalize();
    synchronized (OWNED_LOCK) {
      OWNED.remove(abs);
    }
  }

  /** Best-effort recursive delete; every failure is swallowed. */
  private static void deleteRecursively(Path dir) {
    List<Path> paths = new ArrayList<>();
    try (Stream<Path> walk = Files.walk(dir)) {
      walk.forEach(paths::add);
    } catch (Exception e) {
      return;
    }
    paths.sort(Comparator.reverseOrder());
    for (Path path : paths) {
      try {
        Files.deleteIfExists(path);
      } catch (Exception ignored) {
        // Best effort: shutdown paths and test cleanup must never throw.
      }
    }
  }

  /**
   * Validates the extraction parent: must be an existing non-symlink
   * directory, owner-writable, and writable by NOBODY else (group/other
   * write refuses). Package-private: the checks probe each refusal.
   */
  static void validateParent(Path parent) {
    if (parent == null || parent.toString().isEmpty()) {
      throw coldNullParent();
    }
    if (Files.isSymbolicLink(parent)) {
      throw coldParentSymlink(parent);
    }
    if (!Files.isDirectory(parent, LinkOption.NOFOLLOW_LINKS)) {
      throw coldParentNotDir(parent);
    }
    Set<PosixFilePermission> perms;
    try {
      perms = Files.getPosixFilePermissions(parent);
    } catch (UnsupportedOperationException | IOException | SecurityException e) {
      return;
    }
    if (!perms.contains(PosixFilePermission.OWNER_WRITE)) {
      throw coldParentNotWritable(parent, perms);
    }
    if (perms.contains(PosixFilePermission.GROUP_WRITE)
        || perms.contains(PosixFilePermission.OTHERS_WRITE)) {
      throw coldParentGroupWritable(parent, perms);
    }
  }

  /** Cold unowned-release refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldReleaseUnowned(Path dir) {
    return new IllegalStateException(
        "REFUSED: NativeAssets releasePackagedAssets refuses a dir it never returned"
            + " (not an owned extraction dir): "
            + dir);
  }

  /** Cold temp-root-release refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldReleaseRoot(Path dir) {
    return new IllegalStateException(
        "REFUSED: NativeAssets releasePackagedAssets refuses the temp root itself: " + dir);
  }

  /** Cold outside-tmp-release refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldReleaseOutside(Path dir) {
    return new IllegalStateException(
        "REFUSED: NativeAssets releasePackagedAssets refuses a dir outside java.io.tmpdir: "
            + dir);
  }

  /** Cold null-parent refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldNullParent() {
    return new IllegalStateException(
        "REFUSED: NativeAssets parent is null or empty (java.io.tmpdir unset?)");
  }

  /** Cold parent-symlink refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldParentSymlink(Path parent) {
    return new IllegalStateException(
        "REFUSED: NativeAssets parent is a symlink (unsafe extraction parent): " + parent);
  }

  /** Cold parent-not-dir refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldParentNotDir(Path parent) {
    return new IllegalStateException(
        "REFUSED: NativeAssets parent is not an existing directory: " + parent);
  }

  /** Cold parent-permissions refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldParentNotWritable(
      Path parent, Set<PosixFilePermission> perms) {
    return new IllegalStateException(
        "REFUSED: NativeAssets parent is not owner-writable: " + parent + " " + perms);
  }

  /** Cold group-writable-parent refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldParentGroupWritable(
      Path parent, Set<PosixFilePermission> perms) {
    return new IllegalStateException(
        "REFUSED: NativeAssets parent is writable by non-owner"
            + " (group/other write refuses): "
            + parent
            + " "
            + perms);
  }

  /**
   * Atomically creates EXACTLY {@code target} as a fresh private dir
   * ({@code 0700}), refusing loudly when the parent is unsafe or the target
   * preexists as a symlink, directory, or file (each kind distinguished).
   * Package-private: production uses {@link #createOwnedDir} for randomized
   * names; the checks call this directly for the preexistence probes. On
   * success the dir is recorded as owned (releasable).
   */
  static Path createExclusiveDir(Path target) {
    Objects.requireNonNull(target, "REFUSED: NativeAssets target must not be null");
    Path parent = target.toAbsolutePath().getParent();
    if (parent == null) {
      throw coldNoParent(target);
    }
    validateParent(parent);
    if (Files.isSymbolicLink(target)) {
      throw coldPreSymlink(target);
    }
    if (Files.exists(target, LinkOption.NOFOLLOW_LINKS)) {
      if (Files.isDirectory(target, LinkOption.NOFOLLOW_LINKS)) {
        throw coldPreDir(target);
      }
      throw coldPreFile(target);
    }
    mkdirExclusive(target);
    try {
      if (Files.isSymbolicLink(target)) {
        throw coldCreatedSymlink(target);
      }
      assertOwnerOnlyDir(target);
    } catch (IllegalStateException e) {
      // Post-create validation failed AFTER mkdir: remove the fresh dir
      // so a refused creation never leaks (it was never registered owned).
      try {
        Files.deleteIfExists(target);
      } catch (IOException | SecurityException ignored) {
        // The refusal stands; report the validation failure, not cleanup.
      }
      throw e;
    }
    synchronized (OWNED_LOCK) {
      OWNED.add(target.toAbsolutePath().normalize());
    }
    return target;
  }

  /** The mkdir attempt with its preexisting-race decodes; throws on every failure. */
  private static void mkdirExclusive(Path target) {
    try {
      try {
        Files.createDirectory(
            target,
            PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwx------")));
      } catch (UnsupportedOperationException e) {
        Files.createDirectory(target);
        try {
          Files.setPosixFilePermissions(target, PosixFilePermissions.fromString("rwx------"));
        } catch (UnsupportedOperationException | IOException | SecurityException ignored) {
          // Best effort on non-POSIX filesystems; verified below where supported.
        }
      }
    } catch (FileAlreadyExistsException e) {
      if (Files.isSymbolicLink(target)) {
        throw coldRacedSymlink(target, e);
      }
      if (Files.isDirectory(target, LinkOption.NOFOLLOW_LINKS)) {
        throw coldRacedDir(target, e);
      }
      throw coldRacedFile(target, e);
    } catch (IOException e) {
      throw coldCannotCreate(target, e);
    }
  }

  /** Cold no-parent refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldNoParent(Path target) {
    return new IllegalStateException(
        "REFUSED: NativeAssets target has no parent: " + target);
  }

  /** Cold preexisting-symlink refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldPreSymlink(Path target) {
    return new IllegalStateException(
        "REFUSED: NativeAssets target is a preexisting symlink: " + target);
  }

  /** Cold preexisting-directory refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldPreDir(Path target) {
    return new IllegalStateException(
        "REFUSED: NativeAssets target is a preexisting directory: " + target);
  }

  /** Cold preexisting-file refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldPreFile(Path target) {
    return new IllegalStateException(
        "REFUSED: NativeAssets target is a preexisting file: " + target);
  }

  /** Cold raced-symlink refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldRacedSymlink(Path target, FileAlreadyExistsException e) {
    return new IllegalStateException(
        "REFUSED: NativeAssets raced a preexisting symlink: " + target, e);
  }

  /** Cold raced-directory refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldRacedDir(Path target, FileAlreadyExistsException e) {
    return new IllegalStateException(
        "REFUSED: NativeAssets raced a preexisting directory: " + target, e);
  }

  /** Cold raced-file refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldRacedFile(Path target, FileAlreadyExistsException e) {
    return new IllegalStateException(
        "REFUSED: NativeAssets raced a preexisting file: " + target, e);
  }

  /** Cold mkdir refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldCannotCreate(Path target, IOException e) {
    return new IllegalStateException(
        "REFUSED: NativeAssets cannot create owned dir " + target + ": " + e, e);
  }

  /** Cold created-symlink refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldCreatedSymlink(Path target) {
    return new IllegalStateException(
        "REFUSED: NativeAssets created dir is a symlink (refusing): " + target);
  }

  /** Creates a FRESH randomized private dir ({@code 0700}), never reused. */
  private static Path createOwnedDir() {
    Path parent = Path.of(System.getProperty("java.io.tmpdir", ""));
    validateParent(parent);
    // Cold-start: the nonce only avoids mkdir retries (the atomic
    // O_EXCL mkdir plus the PID decide uniqueness); a ThreadLocalRandom
    // nonce is sufficient and avoids seeding a SecureRandom on every
    // packaged launch.
    long pid = ProcessHandle.current().pid();
    for (int attempt = 0; attempt < 10; attempt++) {
      String hex = Long.toHexString(
          java.util.concurrent.ThreadLocalRandom.current().nextLong());
      Path target = parent.resolve(DIR_STEM + pid + "-" + hex);
      try {
        return createExclusiveDir(target);
      } catch (IllegalStateException e) {
        String msg = e.getMessage();
        if (msg != null && msg.contains("preexisting")) {
          continue;
        }
        throw e;
      }
    }
    throw new IllegalStateException(
        "REFUSED: NativeAssets could not create a fresh private dir after 10 attempts under "
            + parent);
  }

  /** Writes a fresh file (O_EXCL), best-effort 0600 where POSIX is supported. */
  private static void writeFresh(Path target, byte[] bytes, String assetPath) {
    try {
      try {
        Files.createFile(
            target,
            PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------")));
      } catch (UnsupportedOperationException e) {
        Files.createFile(target);
      }
      Files.write(target, bytes, java.nio.file.StandardOpenOption.WRITE);
      try {
        Files.setPosixFilePermissions(target, PosixFilePermissions.fromString("rw-------"));
      } catch (UnsupportedOperationException | IOException | SecurityException ignored) {
        // Best effort on non-POSIX filesystems.
      }
    } catch (FileAlreadyExistsException e) {
      throw new IllegalStateException(
          "REFUSED: NativeAssets raced an existing file for " + assetPath + ": " + target, e);
    } catch (IOException e) {
      throw new IllegalStateException(
          "REFUSED: NativeAssets cannot write " + target + " for " + assetPath + ": " + e, e);
    }
    assertOwnerOnly(target);
  }

  /** Refuses loudly unless the fresh dir is exactly 0700 (where POSIX applies). */
  private static void assertOwnerOnlyDir(Path target) {
    Set<PosixFilePermission> perms;
    try {
      perms = Files.getPosixFilePermissions(target);
    } catch (UnsupportedOperationException | IOException | SecurityException e) {
      return;
    }
    Set<PosixFilePermission> want =
        Set.of(
            PosixFilePermission.OWNER_READ,
            PosixFilePermission.OWNER_WRITE,
            PosixFilePermission.OWNER_EXECUTE);
    if (!perms.equals(want)) {
      throw new IllegalStateException(
          "REFUSED: NativeAssets fresh dir is not 0700: " + target + " " + perms);
    }
  }

  /** Warns loudly (refuses) when POSIX perms could not be confined. */
  private static void assertOwnerOnly(Path target) {
    Set<PosixFilePermission> perms;
    try {
      perms = Files.getPosixFilePermissions(target);
    } catch (UnsupportedOperationException | IOException | SecurityException e) {
      return;
    }
    if (perms.contains(PosixFilePermission.GROUP_READ)
        || perms.contains(PosixFilePermission.GROUP_WRITE)
        || perms.contains(PosixFilePermission.GROUP_EXECUTE)
        || perms.contains(PosixFilePermission.OTHERS_READ)
        || perms.contains(PosixFilePermission.OTHERS_WRITE)
        || perms.contains(PosixFilePermission.OTHERS_EXECUTE)) {
      throw new IllegalStateException(
          "REFUSED: NativeAssets extracted file is not owner-only: " + target + " " + perms);
    }
  }

  /**
   * Registers JVM-shutdown FILE REMOVAL ONLY for {@code dir} (deduped).
   * Covers normal-exit cleanup of not-yet-unlinked dirs only; the product
   * unlinks explicitly after the bind, so product death paths never depend
   * on this hook.
   */
  private static void registerShutdownRemoval(Path dir) {
    Path abs = dir.toAbsolutePath().normalize();
    Thread hook;
    synchronized (HOOK_LOCK) {
      if (HOOKED.containsKey(abs)) {
        return;
      }
      hook =
          new Thread(
              () -> deleteRecursively(dir), "ghcjvm-native-assets-cleanup-" + dir.getFileName());
      hook.setDaemon(true);
      HOOKED.put(abs, hook);
    }
    try {
      Runtime.getRuntime().addShutdownHook(hook);
    } catch (IllegalStateException | SecurityException ignored) {
      // JVM already shutting down: best-effort only; the product path unlinks
      // explicitly and never relies on this hook.
    }
  }

  /**
   * SLICE F: unregister the shutdown hook for an eagerly unlinked dir
   * (best effort: a hook firing later would walk an already-removed dir).
   * A JVM already in shutdown, or a denied removal, leaves the harmless
   * hook in place — the hook itself only best-effort deletes.
   */
  private static void removeShutdownRemoval(Path abs) {
    Thread hook;
    synchronized (HOOK_LOCK) {
      hook = HOOKED.remove(abs);
    }
    if (hook != null) {
      try {
        Runtime.getRuntime().removeShutdownHook(hook);
      } catch (IllegalStateException | SecurityException ignored) {
        // Best effort only; see above.
      }
    }
  }

  /** Selects and validates this layout's assets (refuses loudly). */
  private static List<Asset> selectLayout(List<Asset> assets, String layout) {
    List<Asset> selected = new ArrayList<>();
    Set<String> seenKeys = new HashSet<>();
    for (Asset asset : assets) {
      String key = platformKeyOf(asset.path);
      seenKeys.add(key);
      if (key.equals(layout)) {
        selected.add(asset);
      }
    }
    if (selected.isEmpty()) {
      throw coldNoLayout(layout, seenKeys);
    }
    Set<String> roles = new HashSet<>();
    for (Asset asset : selected) {
      if (!roles.add(asset.role)) {
        throw coldDupRole(asset.role, layout);
      }
      if (!ROLE_PROPERTY.containsKey(asset.role)) {
        throw coldNoSeam(asset.role, layout);
      }
    }
    return selected;
  }

  /** Cold no-asset-for-layout refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldNoLayout(String layout, Set<String> seenKeys) {
    return new IllegalStateException(
        "REFUSED: NativeAssets index has no asset for current layout '"
            + layout
            + "' (indexed platform keys: "
            + seenKeys
            + ")");
  }

  /** Cold duplicate-role refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldDupRole(String role, String layout) {
    return new IllegalStateException(
        "REFUSED: NativeAssets index names role '"
            + role
            + "' twice for layout '"
            + layout
            + "' (ambiguous bind)");
  }

  /** Cold unknown-role refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldNoSeam(String role, String layout) {
    return new IllegalStateException(
        "REFUSED: NativeAssets role '"
            + role
            + "' for layout '"
            + layout
            + "' has no binding property seam (known roles: "
            + ROLE_PROPERTY.keySet()
            + "); 'term' binds frozen libc providers by absolute path, nothing to extract");
  }

  /** Validates {@code native/<key>/<file>} and returns the platform key. */
  private static String platformKeyOf(String path) {
    String rest = stripPrefix(path);
    int slash = rest.indexOf('/');
    if (slash < 0) {
      throw coldBadShape(path);
    }
    String key = rest.substring(0, slash);
    String file = rest.substring(slash + 1);
    if (!PLATFORM_KEYS.contains(key)) {
      throw coldBadPlatformKey(key, path);
    }
    validateFileName(file, path);
    return key;
  }

  /** Cold malformed-shape refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldBadShape(String path) {
    return new IllegalStateException(
        "REFUSED: NativeAssets asset path must be native/<platform-key>/<filename>: " + path);
  }

  /** Cold unknown-platform-key refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldBadPlatformKey(String key, String path) {
    return new IllegalStateException(
        "REFUSED: NativeAssets asset path has unknown platform key '"
            + key
            + "' (frozen keys: "
            + PLATFORM_KEYS
            + "): "
            + path);
  }

  /** Returns the validated filename segment of an asset path. */
  private static String fileNameOf(String path) {
    String rest = stripPrefix(path);
    return rest.substring(rest.indexOf('/') + 1);
  }

  private static String stripPrefix(String path) {
    if (!path.startsWith(ASSET_PREFIX)) {
      throw coldBadPrefix(path);
    }
    return path.substring(ASSET_PREFIX.length());
  }

  /** Cold bad-prefix refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldBadPrefix(String path) {
    return new IllegalStateException(
        "REFUSED: NativeAssets asset path must start with " + ASSET_PREFIX + ": " + path);
  }

  /*
   * Note [Regex-Free Name Checks]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every packaged launch validates a handful of asset names and pins
   * (64 lowercase hex each) through these gates. The legacy `String.matches`
   * calls compiled a fresh `java.util.regex` pattern per invocation,
   * pulling the regex engine into the cold launch image for a closed
   * language (alphanumerics plus `._-`, exactly 64 hex digits). The
   * explicit scans below decide the identical languages with no regex
   * traffic; refusal behavior is unchanged.
   */

  /** Exactly 64 lowercase hex digits (a pinned SHA-256). */
  static boolean isLowerHex64(String s) {
    if (s == null || s.length() != 64) {
      return false;
    }
    for (int i = 0; i < 64; i++) {
      char c = s.charAt(i);
      if (!((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))) {
        return false;
      }
    }
    return true;
  }

  /** One plain filename character (`[A-Za-z0-9._-]`). */
  private static boolean isPlainNameChar(char c) {
    return (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || c == '.'
        || c == '_'
        || c == '-';
  }

  /** Rejects traversal-shaped or surprising filenames (no slashes, no dots-dot). */
  private static void validateFileName(String file, String path) {
    boolean plain = !file.isEmpty();
    for (int i = 0; plain && i < file.length(); i++) {
      plain = isPlainNameChar(file.charAt(i));
    }
    if (!plain || file.equals(".") || file.equals("..") || file.contains("..")) {
      throw coldBadFileName(path);
    }
  }

  /** Cold bad-filename refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldBadFileName(String path) {
    return new IllegalStateException(
        "REFUSED: NativeAssets asset filename is not a plain safe name: " + path);
  }

  /**
   * Lowercase hex digits, hoisted so {@link #sha256Hex} indexes a table
   * instead of calling {@code Character.forDigit} twice per digest byte.
   */
  private static final char[] HEX = "0123456789abcdef".toCharArray();

  /** Lowercase hex SHA-256 of {@code bytes}. */
  static String sha256Hex(byte[] bytes) {
    MessageDigest digest;
    try {
      digest = MessageDigest.getInstance("SHA-256");
    } catch (NoSuchAlgorithmException e) {
      throw coldNoSha(e);
    }
    byte[] hash = digest.digest(bytes);
    StringBuilder hex = new StringBuilder(hash.length * 2);
    for (byte b : hash) {
      hex.append(HEX[(b >> 4) & 0xF]);
      hex.append(HEX[b & 0xF]);
    }
    return hex.toString();
  }

  /** Cold SHA-256-unavailable refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldNoSha(NoSuchAlgorithmException e) {
    return new IllegalStateException("REFUSED: NativeAssets SHA-256 unavailable: " + e, e);
  }

  private static String readUtf8(JarFile jar, JarEntry entry, String what) throws IOException {
    return new String(readBytes(jar, entry, what), StandardCharsets.UTF_8);
  }

  private static byte[] readBytes(JarFile jar, JarEntry entry, String what) throws IOException {
    try (InputStream in = jar.getInputStream(entry)) {
      if (in == null) {
        throw coldNoStream(what);
      }
      return in.readAllBytes();
    }
  }

  /** Cold no-stream refusal: message byte-identical, built off the path. */
  private static IOException coldNoStream(String what) {
    return new IOException("no stream for " + what);
  }

  /** Hoisted frozen index keys: allocated once, not once per parsed index. */
  private static final Set<String> INDEX_KEYS = Set.of("schema", "assets");

  /** Hoisted frozen asset-row keys: allocated once, not once per parsed row. */
  private static final Set<String> ASSET_KEYS = Set.of("path", "sha256", "role");

  /**
   * Strict frozen-schema index parser: exactly {@code
   * {"schema":1,"assets":[{"path","sha256","role"}]}}. Unknown keys,
   * duplicate keys, wrong types, malformed JSON, and non-lowercase-hex shas
   * all refuse loudly — the index is a pinned contract, not free-form data.
   */
  static List<Asset> parseIndex(String json) {
    Parser parser = new Parser(json);
    Map<String, Object> top = parser.parseObject("index");
    parser.expectEnd();
    requireKeys(top.keySet(), INDEX_KEYS, "index");
    Object schema = top.get("schema");
    if (!(schema instanceof Long)
        || ((Long) schema).intValue() != INDEX_SCHEMA) {
      throw coldBadSchema(schema);
    }
    Object assets = top.get("assets");
    if (!(assets instanceof List)) {
      throw new IllegalStateException("REFUSED: NativeAssets index 'assets' is not an array");
    }
    List<Asset> out = new ArrayList<>();
    for (Object item : (List<?>) assets) {
      if (!(item instanceof Map)) {
        throw new IllegalStateException("REFUSED: NativeAssets index asset is not an object");
      }
      @SuppressWarnings("unchecked")
      Map<String, Object> row = (Map<String, Object>) item;
      requireKeys(row.keySet(), ASSET_KEYS, "asset");
      Object path = row.get("path");
      Object sha = row.get("sha256");
      Object role = row.get("role");
      if (!(path instanceof String) || !(sha instanceof String) || !(role instanceof String)) {
        throw coldBadFields(row);
      }
      if (!isLowerHex64((String) sha)) {
        throw coldBadSha(path, sha);
      }
      if (((String) role).isEmpty()) {
        throw coldEmptyRole(path);
      }
      out.add(new Asset((String) path, (String) sha, (String) role));
    }
    return out;
  }

  /** Cold unknown-schema refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldBadSchema(Object schema) {
    return new IllegalStateException(
        "REFUSED: NativeAssets index has unknown schema (frozen schema is "
            + INDEX_SCHEMA
            + "): "
            + schema);
  }

  /** Cold non-string-fields refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldBadFields(Map<String, Object> row) {
    return new IllegalStateException(
        "REFUSED: NativeAssets index asset fields must all be strings: " + row);
  }

  /** Cold bad-sha refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldBadSha(Object path, Object sha) {
    return new IllegalStateException(
        "REFUSED: NativeAssets index sha256 is not 64 lowercase hex for "
            + path
            + ": "
            + sha);
  }

  /** Cold empty-role refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldEmptyRole(Object path) {
    return new IllegalStateException(
        "REFUSED: NativeAssets index role is empty for " + path);
  }

  private static void requireKeys(Set<String> actual, Set<String> expected, String what) {
    for (String key : actual) {
      if (!expected.contains(key)) {
        throw coldUnknownKey(what, key);
      }
    }
    for (String key : expected) {
      if (!actual.contains(key)) {
        throw coldMissingKey(what, key);
      }
    }
  }

  /** Cold unknown-key refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldUnknownKey(String what, String key) {
    return new IllegalStateException(
        "REFUSED: NativeAssets index " + what + " has unknown key '" + key + "'");
  }

  /** Cold missing-key refusal: message byte-identical, built off the path. */
  private static IllegalStateException coldMissingKey(String what, String key) {
    return new IllegalStateException(
        "REFUSED: NativeAssets index " + what + " is missing key '" + key + "'");
  }

  /** Minimal strict JSON reader for the frozen index shapes only. */
  private static final class Parser {
    private final String text;
    private int pos;

    Parser(String text) {
      this.text = text;
    }

    void expectEnd() {
      skipWs();
      if (pos != text.length()) {
        throw coldTrailing(pos);
      }
    }

    Map<String, Object> parseObject(String what) {
      skipWs();
      expect('{', what);
      Map<String, Object> map = new HashMap<>();
      skipWs();
      if (peek() == '}') {
        pos++;
        return map;
      }
      while (true) {
        skipWs();
        String key = parseString();
        if (!map.containsKey(key)) {
          skipWs();
          expect(':', what);
          map.put(key, parseValue());
        } else {
          throw coldRepeatKey(what, key);
        }
        skipWs();
        char c = peek();
        if (c == ',') {
          pos++;
          continue;
        }
        if (c == '}') {
          pos++;
          return map;
        }
        throw coldCorruptIn(pos, what);
      }
    }

    private Object parseValue() {
      skipWs();
      char c = peek();
      if (c == '"') {
        return parseString();
      }
      if (c == '{') {
        return parseObject("value");
      }
      if (c == '[') {
        return parseArray();
      }
      if (c == '-' || (c >= '0' && c <= '9')) {
        return parseNumber();
      }
      throw coldBadValueAt(pos);
    }

    private List<Object> parseArray() {
      expect('[', "array");
      List<Object> list = new ArrayList<>();
      skipWs();
      if (peek() == ']') {
        pos++;
        return list;
      }
      while (true) {
        list.add(parseValue());
        skipWs();
        char c = peek();
        if (c == ',') {
          pos++;
          continue;
        }
        if (c == ']') {
          pos++;
          return list;
        }
        throw coldCorruptIn(pos, "array");
      }
    }

    /** Cold trailing-bytes refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldTrailing(int pos) {
      return new IllegalStateException(
          "REFUSED: NativeAssets index has trailing bytes at offset " + pos);
    }

    /** Cold repeated-key refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldRepeatKey(String what, String key) {
      return new IllegalStateException(
          "REFUSED: NativeAssets index " + what + " repeats key '" + key + "'");
    }

    /** Cold corruption refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldCorruptIn(int pos, String what) {
      return new IllegalStateException(
          "REFUSED: NativeAssets index corrupt at offset " + pos + " (in " + what + ")");
    }

    /** Cold bad-value refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldBadValueAt(int pos) {
      return new IllegalStateException(
          "REFUSED: NativeAssets index corrupt at offset " + pos + " (bad value)");
    }

    private Long parseNumber() {
      int start = pos;
      if (peek() == '-') {
        pos++;
      }
      while (pos < text.length()
          && text.charAt(pos) >= '0'
          && text.charAt(pos) <= '9') {
        pos++;
      }
      if (pos < text.length()
          && (text.charAt(pos) == '.' || text.charAt(pos) == 'e' || text.charAt(pos) == 'E')) {
        throw coldNotInteger(start);
      }
      if (start == pos || (start + 1 == pos && text.charAt(start) == '-')) {
        throw coldBadNumberAt(start);
      }
      try {
        return Long.parseLong(text.substring(start, pos));
      } catch (NumberFormatException e) {
        throw coldNumberRange(start, e);
      }
    }

    /** Cold non-integer-number refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldNotInteger(int start) {
      return new IllegalStateException(
          "REFUSED: NativeAssets index number is not an integer at offset " + start);
    }

    /** Cold bad-number refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldBadNumberAt(int start) {
      return new IllegalStateException(
          "REFUSED: NativeAssets index corrupt at offset " + start + " (bad number)");
    }

    /** Cold out-of-range refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldNumberRange(int start, NumberFormatException e) {
      return new IllegalStateException(
          "REFUSED: NativeAssets index number out of range at offset " + start, e);
    }

    private String parseString() {
      expect('"', "string");
      StringBuilder out = new StringBuilder();
      while (true) {
        if (pos >= text.length()) {
          throw coldUnterminated();
        }
        char c = text.charAt(pos++);
        if (c == '"') {
          return out.toString();
        }
        if (c != '\\') {
          if (c < 0x20) {
            throw coldRawControl();
          }
          out.append(c);
          continue;
        }
        if (pos >= text.length()) {
          throw coldDangling();
        }
        char e = text.charAt(pos++);
        switch (e) {
          case '"':
            out.append('"');
            break;
          case '\\':
            out.append('\\');
            break;
          case '/':
            out.append('/');
            break;
          case 'b':
            out.append('\b');
            break;
          case 'f':
            out.append('\f');
            break;
          case 'n':
            out.append('\n');
            break;
          case 'r':
            out.append('\r');
            break;
          case 't':
            out.append('\t');
            break;
          case 'u':
            appendUnicode(out);
            break;
          default:
            throw coldBadEscape(e);
        }
      }
    }

    /**
     * Cold U+XXXX escape tail: decodes four hex digits inline with
     * no substring allocation on the valid path. On invalid digits the
     * refusal carries a {@code NumberFormatException} whose message matches
     * {@code Integer.parseInt} exactly, so the cause chain is unchanged.
     */
    private void appendUnicode(StringBuilder out) {
      if (pos + 4 > text.length()) {
        throw coldShortUnicode();
      }
      int code = 0;
      for (int i = 0; i < 4; i++) {
        int d = hexNibble(text.charAt(pos + i));
        if (d < 0) {
          throw coldBadUnicode(text.substring(pos, pos + 4));
        }
        code = (code << 4) | d;
      }
      pos += 4;
      out.append((char) code);
    }

    /** One hex digit, or {@code -1} when the char is not hex. */
    private static int hexNibble(char c) {
      if (c >= '0' && c <= '9') {
        return c - '0';
      }
      if (c >= 'a' && c <= 'f') {
        return c - 'a' + 10;
      }
      if (c >= 'A' && c <= 'F') {
        return c - 'A' + 10;
      }
      return -1;
    }

    /** Cold unterminated-string refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldUnterminated() {
      return new IllegalStateException("REFUSED: NativeAssets index has unterminated string");
    }

    /** Cold raw-control refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldRawControl() {
      return new IllegalStateException(
          "REFUSED: NativeAssets index has raw control char in string");
    }

    /** Cold dangling-escape refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldDangling() {
      return new IllegalStateException("REFUSED: NativeAssets index has dangling escape");
    }

    /** Cold short-escape refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldShortUnicode() {
      return new IllegalStateException(
          "REFUSED: NativeAssets index has short \\u escape");
    }

    /** Cold bad-escape refusal: the cause mirrors {@code Integer.parseInt} exactly. */
    private static IllegalStateException coldBadUnicode(String frag) {
      return new IllegalStateException(
          "REFUSED: NativeAssets index has bad \\u escape",
          new NumberFormatException("For input string: \"" + frag + "\" under radix 16"));
    }

    /** Cold bad-escape refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldBadEscape(char e) {
      return new IllegalStateException(
          "REFUSED: NativeAssets index has bad escape \\" + e);
    }

    private void skipWs() {
      while (pos < text.length()) {
        char c = text.charAt(pos);
        if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
          pos++;
        } else {
          return;
        }
      }
    }

    private char peek() {
      if (pos >= text.length()) {
        throw coldUnexpectedEnd();
      }
      return text.charAt(pos);
    }

    private void expect(char want, String what) {
      skipWs();
      if (pos >= text.length() || text.charAt(pos) != want) {
        throw coldCorruptIn(pos, what);
      }
      pos++;
    }

    /** Cold unexpected-end refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldUnexpectedEnd() {
      return new IllegalStateException("REFUSED: NativeAssets index ends unexpectedly");
    }
  }
}
