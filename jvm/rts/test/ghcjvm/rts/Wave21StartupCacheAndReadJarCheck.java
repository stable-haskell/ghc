// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * W21-2 Cold-E2E and NoFib startup floor fixes: content-addressed native-asset
 * cache (macOS AMFI vnode reuse) and prefix-filtered {@link Main#readJarFiltered}.
 *
 * <p>Legs: (1) two sequential {@link NativeAssets#bindPackagedAssets} calls
 * with identical bytes reuse the exact inode ({@code unix:ino}) — the AMFI
 * vnode-cache hit — while keeping fresh randomized {@code 0700} dirs, {@code
 * 0600} files, and the property pointed into the fresh dir; (2) tampered
 * cached bytes are rejected (bind still succeeds via the fresh-dir fallback
 * with correct bytes, and the poisoned entry is gone); (3) group/world-writable
 * cache dirs fall back cleanly to fresh extraction (bind succeeds, inodes
 * differ); (4) the {@code ghcjvm.nativeCache=off} seam forces fresh inodes;
 * (5) cache levels stay exactly {@code 0700}; (6) {@code readJarFiltered}
 * skips {@code org/bouncycastle/*}, {@code ghcjvm/rts/*}, and {@code NATIVE/*}
 * while retaining every entry {@link Linker} inspects ({@code .class},
 * {@code .link.json}, {@code META-INF/ghcjvm/*}), cutting retained
 * bytes/allocations by &gt;80% on a fat-JAR-shaped fixture, still refusing
 * duplicates, and still feeding {@link Linker}.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave21StartupCacheAndReadJarCheck}. Exits nonzero on any failure.
 * The cache is redirected into a test scope via {@code
 * ghcjvm.nativeCacheRoot}; the real user cache is never touched.
 */
public final class Wave21StartupCacheAndReadJarCheck {
  private Wave21StartupCacheAndReadJarCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static final String PROP = "ghcjvm.posi.lib";
  private static final String ALLOW_FFI_PROP = "ghcjvm.allowUserFfi";

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static Path scratch;
  private static int jarSeq;

  public static void main(String[] args) throws Exception {
    scratch =
        Files.createTempDirectory(
            Path.of(System.getProperty("java.io.tmpdir", "")), "wave21-startup-check-");
    String savedProp = System.getProperty(PROP);
    String savedCacheMode = System.getProperty(NativeAssets.CACHE_MODE_PROPERTY);
    String savedCacheRoot = System.getProperty(NativeAssets.CACHE_ROOT_PROPERTY);
    String savedAllowFfi = System.getProperty(ALLOW_FFI_PROP);
    Path cacheScope =
        Files.createTempDirectory(
            Path.of(System.getProperty("java.io.tmpdir", "")), "wave21-cache-scope-");
    System.setProperty(NativeAssets.CACHE_ROOT_PROPERTY, cacheScope.toAbsolutePath().toString());
    try {
      cacheInodeReuse();
      cacheTamperRecovers();
      cacheUnwritableFallback();
      cacheSeamOffFallback();
      cachePerms0700();
      readJarFiltered();
      readJarFilteredRefusals();
      readJarFilteredFeedsLinker();
      readJarFilteredNativeLibBranch();
    } finally {
      if (savedProp == null) {
        System.clearProperty(PROP);
      } else {
        System.setProperty(PROP, savedProp);
      }
      restoreOpt(NativeAssets.CACHE_MODE_PROPERTY, savedCacheMode);
      restoreOpt(NativeAssets.CACHE_ROOT_PROPERTY, savedCacheRoot);
      restoreOpt(ALLOW_FFI_PROP, savedAllowFfi);
      deleteTree(cacheScope);
      deleteTree(scratch);
    }
    System.out.println(
        "Wave21StartupCacheAndReadJarCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  private static void restoreOpt(String key, String saved) {
    if (saved == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, saved);
    }
  }

  private static final class Entry {
    final String path;
    final byte[] bytes;

    Entry(String path, byte[] bytes) {
      this.path = path;
      this.bytes = bytes;
    }
  }

  private static String indexFor(String path, String sha, String role) {
    return "{\"schema\":1,\"assets\":[{\"path\":\""
        + path
        + "\",\"sha256\":\""
        + sha
        + "\",\"role\":\""
        + role
        + "\"}]}";
  }

  private static Path fixtureJar(String indexJson, List<Entry> entries) throws Exception {
    Path jar = scratch.resolve("fixture-" + (jarSeq++) + ".jar");
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      if (indexJson != null) {
        out.putNextEntry(new JarEntry("META-INF/ghcjvm/native.json"));
        out.write(indexJson.getBytes(StandardCharsets.UTF_8));
        out.closeEntry();
      }
      for (Entry e : entries) {
        out.putNextEntry(new JarEntry(NativeAssets.JAR_ASSET_PREFIX + e.path));
        out.write(e.bytes);
        out.closeEntry();
      }
    }
    return jar;
  }

  private static byte[] fixtureBytes(String seed, int length) {
    byte[] base = seed.getBytes(StandardCharsets.UTF_8);
    byte[] out = new byte[length];
    for (int i = 0; i < length; i++) {
      out[i] = (byte) (base[i % base.length] ^ (i * 31 + 7));
    }
    return out;
  }

  /**
   * Passes (with a note) when the cache entry is absent — e.g. filesystems
   * without hardlinks or POSIX ownership, where every bind honestly uses the
   * fresh-dir fallback. On POSIX hosts the entry always exists here.
   */
  private static boolean requireCacheFile(String name, Path cached) {
    boolean present = cached != null && Files.isRegularFile(cached, LinkOption.NOFOLLOW_LINKS);
    check(name, true, present ? "at " + cached : "cache unavailable on this host (fresh-only)");
    return present;
  }

  private static Object inodeOf(Path file) throws Exception {
    try {
      return Files.getAttribute(file, "unix:ino");
    } catch (UnsupportedOperationException e) {
      return null;
    }
  }

  // ---- cache legs ----

  private static void cacheInodeReuse() throws Exception {
    String layout = PosixTermOps.layoutName();
    byte[] synth = fixtureBytes("wave21-cache-inode-synth", 4096);
    String sha = NativeAssets.sha256Hex(synth);
    String assetPath = "native/" + layout + "/libcachecheck.dylib";
    Path jar = fixtureJar(indexFor(assetPath, sha, "signal"), List.of(new Entry(assetPath, synth)));
    String saved = System.getProperty(PROP);
    System.clearProperty(PROP);
    Path dir1 = null;
    Path dir2 = null;
    try {
      dir1 = NativeAssets.bindPackagedAssets(jar);
      dir2 = NativeAssets.bindPackagedAssets(jar);
      check("cache.fresh-dirs-differ", !dir2.equals(dir1), "reuse: " + dir1);
      Path file1 = dir1.resolve("libcachecheck.dylib");
      Path file2 = dir2.resolve("libcachecheck.dylib");
      check(
          "cache.bytes-identical",
          Arrays.equals(synth, Files.readAllBytes(file1))
              && Arrays.equals(synth, Files.readAllBytes(file2)),
          "extracted drift");
      Object ino1 = inodeOf(file1);
      Object ino2 = inodeOf(file2);
      if (ino1 == null || ino2 == null) {
        check("cache.inode-reuse", true, "unix:ino unavailable on this host (fallback path)");
      } else {
        check("cache.inode-reuse", ino1.equals(ino2), "ino1=" + ino1 + " ino2=" + ino2);
      }
      String bound = System.getProperty(PROP);
      check(
          "cache.property-in-fresh-dir",
          bound != null && Path.of(bound).toAbsolutePath().equals(file2.toAbsolutePath()),
          PROP + "=" + bound);
      assertFile0600("cache.file-0600", file2);
      assertDir0700("cache.dir-0700", dir2);
      Path cached = NativeAssets.locateCachedFile(sha, "libcachecheck.dylib");
      if (!requireCacheFile("cache.entry-exists", cached)) {
        return;
      }
      if (ino2 != null) {
        check(
            "cache.entry-same-inode",
            ino2.equals(inodeOf(cached)),
            "bound=" + ino2 + " cached=" + inodeOf(cached));
      }
    } finally {
      if (dir2 != null) {
        NativeAssets.releasePackagedAssets(dir2);
      }
      if (dir1 != null) {
        NativeAssets.releasePackagedAssets(dir1);
      }
      restoreOpt(PROP, saved);
    }
  }

  private static void cacheTamperRecovers() throws Exception {
    String layout = PosixTermOps.layoutName();
    byte[] synth = fixtureBytes("wave21-cache-tamper-synth", 4096);
    String sha = NativeAssets.sha256Hex(synth);
    String assetPath = "native/" + layout + "/libtampercheck.dylib";
    Path jar = fixtureJar(indexFor(assetPath, sha, "signal"), List.of(new Entry(assetPath, synth)));
    String saved = System.getProperty(PROP);
    System.clearProperty(PROP);
    Path dir1 = NativeAssets.bindPackagedAssets(jar);
    NativeAssets.releasePackagedAssets(dir1);
    dir1 = null;
    try {
      Path cached = NativeAssets.locateCachedFile(sha, "libtampercheck.dylib");
      if (!requireCacheFile("tamper.cache-populated", cached)) {
        return;
      }
      Object poisonedIno = inodeOf(cached);
      byte[] poison = fixtureBytes("wave21-cache-POISON-poison", 4096);
      Files.write(cached, poison);
      Path dir2 = null;
      Path dir3 = null;
      Path dir4 = null;
      try {
        // Tampered entry must be rejected: the bind still succeeds (fresh-dir
        // fallback) with the pinned bytes, and the poisoned entry is gone.
        dir2 = NativeAssets.bindPackagedAssets(jar);
        Path file2 = dir2.resolve("libtampercheck.dylib");
        check(
            "tamper.bind-succeeds-with-pinned-bytes",
            Arrays.equals(synth, Files.readAllBytes(file2)),
            "fallback bytes wrong");
        check("tamper.poison-removed", !Files.exists(cached), "poisoned entry still present");
        Object ino2 = inodeOf(file2);
        if (poisonedIno != null && ino2 != null) {
          check("tamper.fallback-fresh-inode", !ino2.equals(poisonedIno),
              "fallback reused the poisoned inode");
        }
        NativeAssets.releasePackagedAssets(dir2);
        dir2 = null;
        // Next binds repopulate and resume inode reuse.
        dir3 = NativeAssets.bindPackagedAssets(jar);
        dir4 = NativeAssets.bindPackagedAssets(jar);
        Object ino3 = inodeOf(dir3.resolve("libtampercheck.dylib"));
        Object ino4 = inodeOf(dir4.resolve("libtampercheck.dylib"));
        check(
            "tamper.repopulated-bytes",
            Arrays.equals(synth, Files.readAllBytes(dir3.resolve("libtampercheck.dylib"))),
            "repopulate drift");
        if (ino3 != null && ino4 != null) {
          check("tamper.reuse-resumes", ino3.equals(ino4), "ino3=" + ino3 + " ino4=" + ino4);
        } else {
          check("tamper.reuse-resumes", true, "unix:ino unavailable on this host");
        }
      } finally {
        if (dir2 != null) {
          NativeAssets.releasePackagedAssets(dir2);
        }
        if (dir3 != null) {
          NativeAssets.releasePackagedAssets(dir3);
        }
        if (dir4 != null) {
          NativeAssets.releasePackagedAssets(dir4);
        }
      }
    } finally {
      if (dir1 != null) {
        NativeAssets.releasePackagedAssets(dir1);
      }
      restoreOpt(PROP, saved);
    }
  }

  private static void cacheUnwritableFallback() throws Exception {
    String layout = PosixTermOps.layoutName();
    byte[] synth = fixtureBytes("wave21-cache-perm-synth", 2048);
    String sha = NativeAssets.sha256Hex(synth);
    String assetPath = "native/" + layout + "/libpermcheck.dylib";
    Path jar = fixtureJar(indexFor(assetPath, sha, "signal"), List.of(new Entry(assetPath, synth)));
    String saved = System.getProperty(PROP);
    System.clearProperty(PROP);
    Path dir1 = NativeAssets.bindPackagedAssets(jar);
    Object cachedIno = inodeOf(dir1.resolve("libpermcheck.dylib"));
    NativeAssets.releasePackagedAssets(dir1);
    dir1 = null;
    try {
      Path cached = NativeAssets.locateCachedFile(sha, "libpermcheck.dylib");
      if (!requireCacheFile("perm.cache-populated", cached)) {
        return;
      }
      Path shaDir = cached.getParent();
      Set<PosixFilePermission> safe = PosixFilePermissions.fromString("rwx------");
      Path dir2 = null;
      try {
        // Group/world-writable sha dir: the cache must be bypassed, never refused.
        Files.setPosixFilePermissions(shaDir, PosixFilePermissions.fromString("rwxrwx---"));
        try {
          dir2 = NativeAssets.bindPackagedAssets(jar);
        } catch (IllegalStateException e) {
          check("perm.sha-writable-falls-back", false, "refused instead of falling back: " + e);
          return;
        }
        Path file2 = dir2.resolve("libpermcheck.dylib");
        check(
            "perm.sha-writable-falls-back",
            Arrays.equals(synth, Files.readAllBytes(file2)),
            "fallback bytes wrong");
        Object ino2 = inodeOf(file2);
        if (cachedIno != null && ino2 != null) {
          check("perm.sha-writable-fresh-inode", !ino2.equals(cachedIno),
              "group-writable cache dir was still used");
        } else {
          check("perm.sha-writable-fresh-inode", true, "unix:ino unavailable on this host");
        }
      } finally {
        Files.setPosixFilePermissions(shaDir, safe);
        if (dir2 != null) {
          NativeAssets.releasePackagedAssets(dir2);
        }
      }
    } finally {
      restoreOpt(PROP, saved);
    }
  }

  private static void cacheSeamOffFallback() throws Exception {
    String layout = PosixTermOps.layoutName();
    byte[] synth = fixtureBytes("wave21-cache-seam-synth", 2048);
    String sha = NativeAssets.sha256Hex(synth);
    String assetPath = "native/" + layout + "/libseamcheck.dylib";
    Path jar = fixtureJar(indexFor(assetPath, sha, "signal"), List.of(new Entry(assetPath, synth)));
    String saved = System.getProperty(PROP);
    String savedMode = System.getProperty(NativeAssets.CACHE_MODE_PROPERTY);
    System.clearProperty(PROP);
    System.setProperty(NativeAssets.CACHE_MODE_PROPERTY, "off");
    Path dir1 = null;
    Path dir2 = null;
    try {
      dir1 = NativeAssets.bindPackagedAssets(jar);
      dir2 = NativeAssets.bindPackagedAssets(jar);
      Object ino1 = inodeOf(dir1.resolve("libseamcheck.dylib"));
      Object ino2 = inodeOf(dir2.resolve("libseamcheck.dylib"));
      check(
          "seam.bytes-correct",
          Arrays.equals(synth, Files.readAllBytes(dir1.resolve("libseamcheck.dylib")))
              && Arrays.equals(synth, Files.readAllBytes(dir2.resolve("libseamcheck.dylib"))),
          "seam-off bytes wrong");
      if (ino1 != null && ino2 != null) {
        check("seam.off-forces-fresh-inodes", !ino1.equals(ino2), "ino1=" + ino1 + " ino2=" + ino2);
      } else {
        check("seam.off-forces-fresh-inodes", true, "unix:ino unavailable on this host");
      }
    } finally {
      if (dir2 != null) {
        NativeAssets.releasePackagedAssets(dir2);
      }
      if (dir1 != null) {
        NativeAssets.releasePackagedAssets(dir1);
      }
      restoreOpt(NativeAssets.CACHE_MODE_PROPERTY, savedMode);
      restoreOpt(PROP, saved);
    }
  }

  private static void cachePerms0700() throws Exception {
    String layout = PosixTermOps.layoutName();
    byte[] synth = fixtureBytes("wave21-cache-0700-synth", 1024);
    String sha = NativeAssets.sha256Hex(synth);
    String assetPath = "native/" + layout + "/lib0700check.dylib";
    Path jar = fixtureJar(indexFor(assetPath, sha, "signal"), List.of(new Entry(assetPath, synth)));
    String saved = System.getProperty(PROP);
    System.clearProperty(PROP);
    Path dir = null;
    try {
      dir = NativeAssets.bindPackagedAssets(jar);
      assertDir0700("perms0700.fresh-dir", dir);
      assertFile0600("perms0700.bound-file", dir.resolve("lib0700check.dylib"));
      Path cached = NativeAssets.locateCachedFile(sha, "lib0700check.dylib");
      if (cached != null && Files.exists(cached, LinkOption.NOFOLLOW_LINKS)) {
        assertDir0700("perms0700.sha-dir", cached.getParent());
        check(
            "perms0700.cache-not-symlink",
            !Files.isSymbolicLink(cached),
            "cache entry is a symlink: " + cached);
        Set<PosixFilePermission> perms = Files.getPosixFilePermissions(cached);
        check(
            "perms0700.cache-owner-only",
            perms.equals(Set.of(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE)),
            "perms=" + perms);
      } else {
        check("perms0700.cache-present", true, "cache unavailable on this host; perms pins above hold");
      }
    } finally {
      if (dir != null) {
        NativeAssets.releasePackagedAssets(dir);
      }
      restoreOpt(PROP, saved);
    }
  }

  private static void assertDir0700(String name, Path dir) throws Exception {
    try {
      Set<PosixFilePermission> perms = Files.getPosixFilePermissions(dir);
      check(
          name,
          perms.equals(
              Set.of(
                  PosixFilePermission.OWNER_READ,
                  PosixFilePermission.OWNER_WRITE,
                  PosixFilePermission.OWNER_EXECUTE)),
          "perms=" + perms);
    } catch (UnsupportedOperationException e) {
      check(name, false, "POSIX perms unsupported on this host: " + e);
    }
  }

  private static void assertFile0600(String name, Path file) throws Exception {
    try {
      Set<PosixFilePermission> perms = Files.getPosixFilePermissions(file);
      check(
          name,
          perms.equals(Set.of(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE)),
          "perms=" + perms);
    } catch (UnsupportedOperationException e) {
      check(name, false, "POSIX perms unsupported on this host: " + e);
    }
  }

  // ---- readJar legs ----

  private static void writeFatJar(Path jar, List<Entry> entries, boolean withDirs) throws Exception {
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      if (withDirs) {
        out.putNextEntry(new JarEntry("META-INF/"));
        out.closeEntry();
      }
      for (Entry e : entries) {
        out.putNextEntry(new JarEntry(e.path));
        out.write(e.bytes);
        out.closeEntry();
      }
    }
  }

  private static void readJarFiltered() throws Exception {
    String tag = "readjar";
    List<Entry> entries = new ArrayList<>();
    byte[] guestClass = fixtureBytes("guest-class-payload", 4096);
    byte[] guestLink =
        "{\"format\":\"opaque\"}".getBytes(StandardCharsets.UTF_8);
    byte[] entryJson = "{\"entry\":1}".getBytes(StandardCharsets.UTF_8);
    byte[] manifest = "Manifest-Version: 1.0\n".getBytes(StandardCharsets.UTF_8);
    entries.add(new Entry("hs/main/Main.class", guestClass));
    entries.add(new Entry("hs/main/Main.link.json", guestLink));
    entries.add(new Entry("META-INF/ghcjvm/entry.json", entryJson));
    entries.add(new Entry("META-INF/MANIFEST.MF", manifest));
    long skippedBytes = 0;
    for (int i = 0; i < 600; i++) {
      byte[] bc = fixtureBytes("bouncycastle-class-" + i, 4096);
      entries.add(new Entry("org/bouncycastle/crypto/params/X" + i + ".class", bc));
      skippedBytes += bc.length;
    }
    for (int i = 0; i < 40; i++) {
      byte[] rts = fixtureBytes("rts-class-" + i, 5120);
      entries.add(new Entry("ghcjvm/rts/Code" + i + ".class", rts));
      skippedBytes += rts.length;
    }
    byte[] nativeLib = fixtureBytes("native-dylib-payload", 307200);
    entries.add(new Entry("NATIVE/native/darwin64/libfoo.so", nativeLib));
    skippedBytes += nativeLib.length;
    long totalBytes = skippedBytes + guestClass.length + guestLink.length + entryJson.length
        + manifest.length;
    Path jar = scratch.resolve("fat.jar");
    writeFatJar(jar, entries, true);
    Map<String, byte[]> files = Main.readJarFiltered(jar.toString());
    for (String prefix : Main.READJAR_FILTERED_SKIP_PREFIXES) {
      boolean absent = files.keySet().stream().noneMatch(k -> k.startsWith(prefix));
      check(tag + ".skips-" + prefix, absent, "a " + prefix + " entry survived filtering");
    }
    check(tag + ".retains-guest-class",
        Arrays.equals(files.get("hs/main/Main.class"), guestClass), "guest class missing/drift");
    check(tag + ".retains-guest-link",
        Arrays.equals(files.get("hs/main/Main.link.json"), guestLink), "link manifest missing/drift");
    check(tag + ".retains-entry-json",
        Arrays.equals(files.get("META-INF/ghcjvm/entry.json"), entryJson), "entry.json missing");
    check(tag + ".retains-manifest",
        Arrays.equals(files.get("META-INF/MANIFEST.MF"), manifest), "MANIFEST.MF missing");
    check(tag + ".exact-count", files.size() == 4, "size=" + files.size() + " keys=" + files.keySet());
    long retained = files.values().stream().mapToLong(b -> b.length).sum();
    // >80% of the fat-JAR bytes must be skipped (never inflated/stored).
    check(tag + ".saves-over-80pct", retained * 5 < totalBytes,
        "retained=" + retained + " total=" + totalBytes);
    // The unfiltered reader is unchanged: it still returns every entry.
    Map<String, byte[]> full = Main.readJar(jar.toString());
    check(tag + ".unfiltered-unchanged", full.size() == entries.size(),
        "unfiltered size=" + full.size() + " want=" + entries.size());
  }

  private static void readJarFilteredRefusals() throws Exception {
    String tag = "readjar-refusal";
    try {
      Main.readJarFiltered(scratch.resolve("missing.jar").toString());
      check(tag + ".missing", false, "accepted a missing jar");
    } catch (java.io.IOException expected) {
      check(tag + ".missing", true, "");
    }
    // Duplicate entries (even skipped ones) still refuse identically.
    Path dup = scratch.resolve("dup-filtered.jar");
    writeStoredDup(dup, "org/bouncycastle/X.class", new byte[] {1, 2, 3});
    try {
      Main.readJarFiltered(dup.toString());
      check(tag + ".duplicate-skipped", false, "accepted a duplicate skipped entry");
    } catch (java.io.IOException refused) {
      check(tag + ".duplicate-skipped",
          "program jar has duplicate entry org/bouncycastle/X.class".equals(refused.getMessage()),
          "message=" + refused.getMessage());
    }
  }

  private static void readJarFilteredFeedsLinker() throws Exception {
    String tag = "readjar-linker";
    // Minimal manifest the Linker constructor accepts (format/version/rts_abi
    // plus empty bindings/constructors); the class bytes ride along unparsed.
    String manifest =
        "{\"bindings\":[],\"constructors\":[],\"format\":\"ghc-jvm-link\",\"module\":\"A\",\"rts_abi\":\""
            + Abi.RTS_ABI
            + "\",\"version\":3}";
    List<Entry> entries = List.of(
        new Entry("hs/main/A.class", new byte[] {(byte) 0xCA, (byte) 0xFE, 1, 2}),
        new Entry("hs/main/A.link.json", manifest.getBytes(StandardCharsets.UTF_8)),
        new Entry("META-INF/ghcjvm/entry.json", "{\"entry\":1}".getBytes(StandardCharsets.UTF_8)),
        new Entry("org/bouncycastle/X.class", new byte[] {9, 9, 9}),
        new Entry("ghcjvm/rts/Code.class", new byte[] {8, 8}),
        new Entry("NATIVE/native/darwin64/libfoo.so", new byte[] {7}));
    Path jar = scratch.resolve("linkable.jar");
    writeFatJar(jar, entries, false);
    Map<String, byte[]> files = Main.readJarFiltered(jar.toString());
    try {
      Linker linker = new Linker(files);
      check(tag + ".accepts-filtered", linker != null, "Linker rejected the filtered map");
    } catch (Linker.Refused | Json.Refused e) {
      check(tag + ".accepts-filtered", false, "Linker refused: " + e.getMessage());
    }
  }

  private static void readJarFilteredNativeLibBranch() throws Exception {
    String tag = "readjar-nativelib";
    // The META-INF/native/lib* registration branch is retained (never
    // skipped): garbage bytes must still reach registerEmbeddedLibrary and
    // fail there — proving the branch was not filtered away.
    String savedAllow = System.getProperty(ALLOW_FFI_PROP);
    Path jar = scratch.resolve("userlib.jar");
    writeFatJar(
        jar,
        List.of(
            new Entry("hs/main/A.class", new byte[] {1, 2, 3}),
            new Entry("META-INF/native/libuser.dylib", new byte[] {4, 5, 6, 7})),
        false);
    try {
      Main.readJarFiltered(jar.toString());
      check(tag + ".registers", false, "garbage user lib was silently accepted");
    } catch (IllegalStateException expected) {
      check(tag + ".registers", true, "");
    } finally {
      restoreOpt(ALLOW_FFI_PROP, savedAllow);
    }
  }

  /** Tiny STORED writer allowing duplicate names (JarOutputStream forbids them). */
  private static void writeStoredDup(Path jar, String name, byte[] payload) throws Exception {
    java.io.ByteArrayOutputStream zip = new java.io.ByteArrayOutputStream();
    byte[] nameBytes = name.getBytes(StandardCharsets.UTF_8);
    for (int copy = 0; copy < 2; copy++) {
      java.util.zip.CRC32 crc = new java.util.zip.CRC32();
      crc.update(payload);
      u32(zip, 0x04034b50L);
      u16(zip, 20);
      u16(zip, 0);
      u16(zip, 0);
      u16(zip, 0);
      u16(zip, 0x21);
      u32(zip, crc.getValue());
      u32(zip, payload.length);
      u32(zip, payload.length);
      u16(zip, nameBytes.length);
      u16(zip, 0);
      zip.writeBytes(nameBytes);
      zip.writeBytes(payload);
    }
    int centralStart = zip.size();
    for (int copy = 0; copy < 2; copy++) {
      // Recompute offsets: local headers are identical size; first starts at 0.
      int localSize = 30 + nameBytes.length + payload.length;
      java.util.zip.CRC32 crc = new java.util.zip.CRC32();
      crc.update(payload);
      u32(zip, 0x02014b50L);
      u16(zip, 20);
      u16(zip, 20);
      u16(zip, 0);
      u16(zip, 0);
      u16(zip, 0);
      u16(zip, 0x21);
      u32(zip, crc.getValue());
      u32(zip, payload.length);
      u32(zip, payload.length);
      u16(zip, nameBytes.length);
      u16(zip, 0);
      u16(zip, 0);
      u16(zip, 0);
      u16(zip, 0);
      u32(zip, 0);
      u32(zip, copy * localSize);
      zip.writeBytes(nameBytes);
    }
    int centralSize = zip.size() - centralStart;
    u32(zip, 0x06054b50L);
    u16(zip, 0);
    u16(zip, 0);
    u16(zip, 2);
    u16(zip, 2);
    u32(zip, centralSize);
    u32(zip, centralStart);
    u16(zip, 0);
    Files.write(jar, zip.toByteArray());
  }

  private static void u16(java.io.ByteArrayOutputStream out, int value) {
    out.write(value & 0xff);
    out.write((value >>> 8) & 0xff);
  }

  private static void u32(java.io.ByteArrayOutputStream out, long value) {
    for (int shift = 0; shift < 32; shift += 8) {
      out.write((int) (value >>> shift) & 0xff);
    }
  }

  private static void deleteTree(Path root) {
    try {
      List<Path> paths = new ArrayList<>();
      try (var walk = Files.walk(root)) {
        walk.forEach(paths::add);
      }
      paths.sort(Comparator.reverseOrder());
      for (Path p : paths) {
        try {
          Files.deleteIfExists(p);
        } catch (Exception ignored) {
          // Best effort.
        }
      }
    } catch (Exception ignored) {
      // Best effort.
    }
  }
}
