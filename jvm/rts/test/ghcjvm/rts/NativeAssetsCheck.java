// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Checks for {@link NativeAssets} (Goal 0028 packaging, queue 2).
 *
 * <p>Legs, in order: (1) frozen surface pin + {@link Loader} non-listing;
 * (2) index negatives through the real {@link NativeAssets#bindPackagedAssets}
 * path (missing/corrupt index, bad schema, unknown platform key, unknown JSON
 * key, no entry for this layout, bad sha, empty asset, unknown role,
 * duplicate role, traversal path, missing jar) plus no-leak-on-refusal (a
 * refused bind leaves no fresh dir behind); (3) fresh private extraction
 * (randomized {@code 0700} dir, atomic create, parent safety, preexisting
 * symlink/dir/file refusals, owner/foreign-write parent refusals); (4)
 * synthetic happy path (extract + sha + 0600 perms + property bind +
 * content identity), fresh double-bind (SECOND dir, both verified, first
 * intact), no-clobber across fresh binds, owned-only release (unowned,
 * tmp-root, and lexical-escape refusals); (5) REAL dylib leg: the {@code
 * scripts/build_native_assets.sh} asset is packaged, extracted,
 * byte-compared, Mach-O LOAD-inspected (every {@code LC_LOAD_DYLIB} under
 * {@code /usr/lib} or {@code /System}, no {@code /nix} anywhere,
 * install-id clean), bound for real through {@link PosixSignalOps}
 * selection, then UNLINKED (files plus dir) with CONTINUED helper ops
 * post-unlink (mask snapshot, describe, loss counters, scratch install
 * round-trip) proving the {@code Arena.global} binding survives file
 * removal — no unload, no close, no hook dependence; (6) owned-child death
 * probe: a child binds, selects, unlinks, verifies ops, and dies by SIGTERM;
 * the parent asserts genuine signal death via a Python-subprocess
 * negative-signal return (plus a normal-exit-143 control proving the
 * discriminator) and ZERO residue in the parent-visible temp scope.
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED
 * -Dghcjvm.test.nativeasset=<abs built dylib> -cp <rts>:<rts-test>
 * ghcjvm.rts.NativeAssetsCheck} (or {@code GHCJVM_TEST_NATIVE_ASSET} env
 * fallback; property wins). The flag is required by the bind-for-real and
 * death legs; the seam must name the just-built asset. Missing seam or
 * missing grant refuses loudly — never a silent skip. Exits nonzero on any
 * failure.
 *
 * <p>QUALIFIED TRIPLE: Temurin JDK 25 on darwin64/aarch64 only (the platform
 * gate fails loudly elsewhere; Linux keys are branch-present but
 * unqualified). Cleanup is explicit ({@link NativeAssets#releasePackagedAssets})
 * and never depends on shutdown hooks; product death paths leave zero
 * residue with no hook.
 */
public final class NativeAssetsCheck {
  private NativeAssetsCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  /** System property naming the just-built signal asset (env fallback below). */
  static final String SEAM_PROPERTY = "ghcjvm.test.nativeasset";

  /** Environment fallback for the asset seam (property wins). */
  static final String SEAM_ENV = "GHCJVM_TEST_NATIVE_ASSET";

  private static final String PROP = "ghcjvm.posi.lib";

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length >= 1 && args[0].equals("deathProbe")) {
      deathProbe(java.util.Arrays.copyOfRange(args, 1, args.length));
      return;
    }
    if (args.length == 1 && args[0].equals("exit143Probe")) {
      System.exit(143);
      return;
    }
    String layout = PosixTermOps.layoutName();
    System.out.println(
        "info triple=jdk"
            + System.getProperty("java.version", "?")
            + "/"
            + layout
            + "/"
            + System.getProperty("os.arch", "?"));
    check("platform.qualified-darwin64", layout.equals("darwin64"), "layout=" + layout);
    if (!layout.equals("darwin64")) {
      System.out.println("REFUSED: NativeAssetsCheck qualifies darwin64 only; layout=" + layout);
      System.exit(1);
      return;
    }
    surfacePin();
    negatives();
    freshExtraction();
    syntheticHappy();
    realDylib();
    unlinkDeathLeg();
    String savedProp = System.getProperty(PROP);
    if (savedProp != null && savedProp.contains("ghcjvm-native-")) {
      System.clearProperty(PROP);
    }
    cleanScratch();
    System.out.println("NativeAssetsCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  /** Frozen surface: exactly two public methods, no public ctors/fields, Loader-unlisted. */
  private static void surfacePin() {
    Set<String> methods = new HashSet<>();
    for (Method m : NativeAssets.class.getDeclaredMethods()) {
      if (Modifier.isPublic(m.getModifiers())) {
        methods.add(m.getName());
      }
    }
    check(
        "surface.methods",
        methods.equals(Set.of("bindPackagedAssets", "releasePackagedAssets")),
        "public=" + methods);
    int publicCtors = 0;
    for (Constructor<?> c : NativeAssets.class.getConstructors()) {
      if (Modifier.isPublic(c.getModifiers())) {
        publicCtors++;
      }
    }
    check("surface.no-public-ctor", publicCtors == 0, "publicCtors=" + publicCtors);
    check(
        "surface.no-public-fields",
        NativeAssets.class.getFields().length == 0,
        "publicFields=" + List.of(NativeAssets.class.getFields()).size());
    check(
        "surface.loader-unlisted",
        !Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/NativeAssets"),
        "must stay launcher-internal");
  }

  // ---- negatives ----

  private static Path scratch;
  private static int jarSeq;

  private static Path fixtureJar(String indexJson, List<Entry> entries) throws Exception {
    if (scratch == null) {
      scratch =
          Files.createTempDirectory(
              Path.of(System.getProperty("java.io.tmpdir", "")), "native-assets-check-");
    }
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

  private static void expectRefused(String name, Path jar, String mustContain) {
    String saved = System.getProperty(PROP);
    System.clearProperty(PROP);
    try {
      Path dir = NativeAssets.bindPackagedAssets(jar);
      NativeAssets.releasePackagedAssets(dir);
      check(name, false, "expected REFUSED, bound " + dir);
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      boolean ok = msg != null && msg.startsWith("REFUSED") && msg.contains(mustContain);
      check(name, ok, "wrong refusal: " + msg);
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    } finally {
      restoreProp(saved);
    }
  }

  private static void restoreProp(String saved) {
    if (saved == null) {
      System.clearProperty(PROP);
    } else {
      System.setProperty(PROP, saved);
    }
  }

  private static void negatives() throws Exception {
    String layout = PosixTermOps.layoutName();
    byte[] synth = "synthetic-fixture-bytes-0028".getBytes(StandardCharsets.UTF_8);
    String goodSha = NativeAssets.sha256Hex(synth);
    String assetPath = "native/" + layout + "/libfixture.dylib";

    expectRefused("neg.missing-jar", scratchMissing(), "existing regular file");
    expectRefused("neg.missing-index", fixtureJar(null, List.of()), "native.json");
    expectRefused(
        "neg.corrupt-index",
        fixtureJar("{not json", List.of(new Entry(assetPath, synth))),
        "corrupt");
    expectRefused(
        "neg.bad-schema",
        fixtureJar(
            "{\"schema\":2,\"assets\":[]}", List.of(new Entry(assetPath, synth))),
        "schema");
    expectRefused(
        "neg.unknown-platform-key",
        fixtureJar(
            indexFor("native/haiku9/libx.so", goodSha, "signal"),
            List.of(new Entry("native/haiku9/libx.so", synth))),
        "unknown platform key");
    expectRefused(
        "neg.unknown-json-key",
        fixtureJar(
            "{\"schema\":1,\"assets\":[],\"size\":9}", List.of(new Entry(assetPath, synth))),
        "unknown key");
    String other = layout.equals("darwin64") ? "linux-x86_64" : "darwin64";
    expectRefused(
        "neg.no-platform-entry",
        fixtureJar(
            indexFor("native/" + other + "/libx.so", goodSha, "signal"),
            List.of(new Entry("native/" + other + "/libx.so", synth))),
        "no asset for current layout");
    expectRefused(
        "neg.bad-sha",
        fixtureJar(
            indexFor(assetPath, "0".repeat(64), "signal"), List.of(new Entry(assetPath, synth))),
        "mismatch");
    expectRefused(
        "neg.empty-asset",
        fixtureJar(
            indexFor(assetPath, NativeAssets.sha256Hex(new byte[0]), "signal"),
            List.of(new Entry(assetPath, new byte[0]))),
        "empty");
    expectRefused(
        "neg.unknown-role",
        fixtureJar(indexFor(assetPath, goodSha, "term"), List.of(new Entry(assetPath, synth))),
        "no binding property seam");
    expectRefused(
        "neg.duplicate-role",
        fixtureJar(
            "{\"schema\":1,\"assets\":["
                + "{\"path\":\""
                + assetPath
                + "\",\"sha256\":\""
                + goodSha
                + "\",\"role\":\"signal\"},"
                + "{\"path\":\"native/"
                + layout
                + "/libsecond.dylib\",\"sha256\":\""
                + goodSha
                + "\",\"role\":\"signal\"}]}",
            List.of(
                new Entry(assetPath, synth),
                new Entry("native/" + layout + "/libsecond.dylib", synth))),
        "twice");
    expectRefused(
        "neg.traversal-path",
        fixtureJar(
            indexFor("native/" + layout + "/../evil.dylib", goodSha, "signal"),
            List.of(new Entry("native/" + layout + "/../evil.dylib", synth))),
        "plain safe name");
    expectRefused(
        "neg.missing-asset-entry",
        fixtureJar(indexFor(assetPath, goodSha, "signal"), List.of()),
        "lacks indexed asset");
    noLeakOnRefusal();
  }

  /** A refused bind leaves no fresh dir behind (ordinary errors never leak). */
  private static void noLeakOnRefusal() throws Exception {
    Path tmp = Path.of(System.getProperty("java.io.tmpdir", ""));
    java.util.Set<String> before = new HashSet<>();
    try (var stream = Files.list(tmp)) {
      stream
          .filter(p -> p.getFileName().toString().startsWith("ghcjvm-native-"))
          .forEach(p -> before.add(p.getFileName().toString()));
    }
    String layout = PosixTermOps.layoutName();
    byte[] synth = "leak-probe-bytes".getBytes(StandardCharsets.UTF_8);
    String assetPath = "native/" + layout + "/libleak.dylib";
    Path badJar =
        fixtureJar(
            indexFor(assetPath, "0".repeat(64), "signal"), List.of(new Entry(assetPath, synth)));
    try {
      NativeAssets.bindPackagedAssets(badJar);
      check("neg.no-leak-on-refusal", false, "bad-sha bind unexpectedly succeeded");
      return;
    } catch (IllegalStateException expected) {
      // Expected refusal; fall through to the leak assertion.
    }
    java.util.Set<String> after = new HashSet<>();
    try (var stream = Files.list(tmp)) {
      stream
          .filter(p -> p.getFileName().toString().startsWith("ghcjvm-native-"))
          .forEach(p -> after.add(p.getFileName().toString()));
    }
    after.removeAll(before);
    check("neg.no-leak-on-refusal", after.isEmpty(), "leaked dirs: " + after);
  }

  private static Path scratchMissing() throws Exception {
    if (scratch == null) {
      scratch =
          Files.createTempDirectory(
              Path.of(System.getProperty("java.io.tmpdir", "")), "native-assets-check-");
    }
    return scratch.resolve("does-not-exist.jar");
  }

  // ---- fresh private extraction ----

  private static void freshExtraction() throws Exception {
    Path tmp = Path.of(System.getProperty("java.io.tmpdir", ""));
    try {
      NativeAssets.validateParent(tmp);
      check("fresh.parent-tmpdir-ok", true, "");
    } catch (IllegalStateException e) {
      check("fresh.parent-tmpdir-ok", false, "tmpdir refused: " + e.getMessage());
    }
    Path scope =
        Files.createTempDirectory(
            Path.of(System.getProperty("java.io.tmpdir", "")), "native-fresh-scope-");
    try {
      Files.setPosixFilePermissions(
          scope, java.nio.file.attribute.PosixFilePermissions.fromString("rwx------"));
      // Preexisting symlink at target refuses.
      Path linkTarget = scope.resolve("preexist-link");
      Path linkVictim = scope.resolve("victim.txt");
      Files.writeString(linkVictim, "victim", StandardCharsets.UTF_8);
      Files.createSymbolicLink(linkTarget, linkVictim);
      expectFreshRefused("fresh.symlink-target-refuses", linkTarget, "symlink");
      // Preexisting directory at target refuses.
      Path dirTarget = scope.resolve("preexist-dir");
      Files.createDirectory(dirTarget);
      expectFreshRefused("fresh.dir-target-refuses", dirTarget, "directory");
      // Preexisting file at target refuses.
      Path fileTarget = scope.resolve("preexist-file");
      Files.writeString(fileTarget, "x", StandardCharsets.UTF_8);
      expectFreshRefused("fresh.file-target-refuses", fileTarget, "file");
      // Parent not owner-writable refuses.
      Path noWriteParent = scope.resolve("nowrite-parent");
      Files.createDirectory(noWriteParent);
      Files.setPosixFilePermissions(
          noWriteParent, java.nio.file.attribute.PosixFilePermissions.fromString("r-x------"));
      try {
        expectFreshRefused(
            "fresh.parent-not-owner-writable-refuses",
            noWriteParent.resolve("child"),
            "owner-writable");
      } finally {
        Files.setPosixFilePermissions(
            noWriteParent, java.nio.file.attribute.PosixFilePermissions.fromString("rwx------"));
      }
      // Parent writable by non-owner refuses.
      Path worldParent = scope.resolve("world-parent");
      Files.createDirectory(worldParent);
      Files.setPosixFilePermissions(
          worldParent, java.nio.file.attribute.PosixFilePermissions.fromString("rwxrwxrwx"));
      try {
        expectFreshRefused(
            "fresh.parent-other-writable-refuses",
            worldParent.resolve("child"),
            "non-owner");
      } finally {
        Files.setPosixFilePermissions(
            worldParent, java.nio.file.attribute.PosixFilePermissions.fromString("rwx------"));
      }
      // Symlink parent refuses.
      Path realParent = scope.resolve("real-parent");
      Files.createDirectory(realParent);
      Path linkParent = scope.resolve("link-parent");
      Files.createSymbolicLink(linkParent, realParent);
      expectFreshRefused(
          "fresh.parent-symlink-refuses", linkParent.resolve("child"), "symlink");
      // Positive: exclusive creation yields a 0700 non-symlink owned dir.
      Path freshTarget = scope.resolve("fresh-ok");
      Path created = null;
      try {
        created = NativeAssets.createExclusiveDir(freshTarget);
        check("fresh.exclusive-creates", Files.isDirectory(created), "not a dir");
        check(
            "fresh.exclusive-not-symlink",
            !Files.isSymbolicLink(created),
            "created dir is a symlink");
        assertOwnerOnlyDir("fresh.exclusive-0700", created);
      } finally {
        if (created != null) {
          NativeAssets.releasePackagedAssets(created);
        }
      }
      check("fresh.exclusive-release-deletes", !Files.exists(freshTarget), "still exists");
    } finally {
      deleteTree(scope);
    }
  }

  private static void expectFreshRefused(String name, Path target, String mustContain) {
    try {
      Path created = NativeAssets.createExclusiveDir(target);
      NativeAssets.releasePackagedAssets(created);
      check(name, false, "expected REFUSED, created " + created);
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      boolean ok = msg != null && msg.startsWith("REFUSED") && msg.contains(mustContain);
      check(name, ok, "wrong refusal: " + msg);
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  // ---- synthetic happy path ----

  private static void syntheticHappy() throws Exception {
    String layout = PosixTermOps.layoutName();
    byte[] synth = "synthetic-fixture-bytes-0028-happy".getBytes(StandardCharsets.UTF_8);
    String sha = NativeAssets.sha256Hex(synth);
    String assetPath = "native/" + layout + "/libfixture.dylib";
    Path jar = fixtureJar(indexFor(assetPath, sha, "signal"), List.of(new Entry(assetPath, synth)));
    String saved = System.getProperty(PROP);
    System.clearProperty(PROP);
    Path dir = null;
    Path dir2 = null;
    Path dir3 = null;
    try {
      dir = NativeAssets.bindPackagedAssets(jar);
      long pid = ProcessHandle.current().pid();
      String name = dir.getFileName().toString();
      check(
          "happy.dir-fresh-random",
          name.startsWith("ghcjvm-native-" + pid + "-") && name.length() > ("ghcjvm-native-" + pid + "-").length(),
          "dir=" + dir);
      check(
          "happy.dir-not-predictable",
          !name.equals("ghcjvm-native-" + pid),
          "predictable per-PID reuse: " + dir);
      check("happy.dir-not-symlink", !Files.isSymbolicLink(dir), "dir is a symlink");
      Path extracted = dir.resolve("libfixture.dylib");
      byte[] back = Files.readAllBytes(extracted);
      check(
          "happy.content-identical",
          java.util.Arrays.equals(synth, back),
          "extracted differs");
      check(
          "happy.sha",
          NativeAssets.sha256Hex(back).equals(sha),
          "post-extract sha drift");
      String bound = System.getProperty(PROP);
      check(
          "happy.property-set",
          bound != null && Path.of(bound).toAbsolutePath().equals(extracted.toAbsolutePath()),
          PROP + "=" + bound);
      assertOwnerOnly("happy.file-0600", extracted);
      assertOwnerOnlyDir("happy.dir-0700", dir);
      dir2 = NativeAssets.bindPackagedAssets(jar);
      check("happy.double-bind-fresh-dir", !dir2.equals(dir), "reuse: dir2=" + dir2);
      Path extracted2 = dir2.resolve("libfixture.dylib");
      check(
          "happy.double-bind-both-verified",
          java.util.Arrays.equals(synth, Files.readAllBytes(extracted2)),
          "second extraction differs");
      check(
          "happy.double-bind-first-intact",
          java.util.Arrays.equals(synth, Files.readAllBytes(extracted)),
          "first extraction mutated");
      check(
          "happy.double-bind-prop-moved",
          System.getProperty(PROP) != null
              && Path.of(System.getProperty(PROP)).toAbsolutePath().equals(extracted2.toAbsolutePath()),
          PROP + "=" + System.getProperty(PROP));
      assertOwnerOnlyDir("happy.double-bind-dir2-0700", dir2);
      byte[] other = "different-bytes-same-name".getBytes(StandardCharsets.UTF_8);
      Path jarOther =
          fixtureJar(
              indexFor(assetPath, NativeAssets.sha256Hex(other), "signal"),
              List.of(new Entry(assetPath, other)));
      dir3 = NativeAssets.bindPackagedAssets(jarOther);
      check(
          "happy.no-clobber-fresh",
          !dir3.equals(dir) && !dir3.equals(dir2),
          "fresh bind reused a dir: " + dir3);
      check(
          "happy.no-clobber-first-intact",
          java.util.Arrays.equals(synth, Files.readAllBytes(extracted)),
          "first dir clobbered by rebinding different bytes");
      check(
          "happy.no-clobber-new-bytes",
          java.util.Arrays.equals(other, Files.readAllBytes(dir3.resolve("libfixture.dylib"))),
          "third extraction wrong bytes");
      NativeAssets.releasePackagedAssets(dir3);
      check("happy.release-deletes-3", !Files.exists(dir3), "still exists: " + dir3);
      dir3 = null;
      NativeAssets.releasePackagedAssets(dir2);
      check("happy.release-deletes-2", !Files.exists(dir2), "still exists: " + dir2);
      dir2 = null;
      NativeAssets.releasePackagedAssets(dir);
      check("happy.release-deletes", !Files.exists(dir), "dir still exists: " + dir);
      dir = null;
      try {
        NativeAssets.releasePackagedAssets(scratch.resolve("absent-dir"));
        check("happy.release-unowned-refuses", false, "released a never-owned path");
      } catch (IllegalStateException e) {
        check(
            "happy.release-unowned-refuses",
            e.getMessage() != null && e.getMessage().contains("never returned"),
            "wrong refusal: " + e.getMessage());
      }
      try {
        NativeAssets.releasePackagedAssets(Path.of(System.getProperty("java.io.tmpdir", "")));
        check("happy.release-tmp-root-refuses", false, "released the temp root");
      } catch (IllegalStateException e) {
        check("happy.release-tmp-root-refuses", true, "");
      }
      try {
        NativeAssets.releasePackagedAssets(Path.of("/"));
        check("happy.release-outside-refuses", false, "released /");
      } catch (IllegalStateException e) {
        check("happy.release-outside-refuses", true, "");
      }
      try {
        Path escape =
            Path.of(System.getProperty("java.io.tmpdir", "")).resolve("../outside-escape");
        NativeAssets.releasePackagedAssets(escape);
        check("happy.release-escape-refuses", false, "released lexical escape " + escape);
      } catch (IllegalStateException e) {
        check("happy.release-escape-refuses", true, "");
      }
    } finally {
      if (dir3 != null) {
        try {
          NativeAssets.releasePackagedAssets(dir3);
        } catch (IllegalStateException ignored) {
          // Best effort.
        }
      }
      if (dir2 != null) {
        try {
          NativeAssets.releasePackagedAssets(dir2);
        } catch (IllegalStateException ignored) {
          // Best effort.
        }
      }
      if (dir != null) {
        NativeAssets.releasePackagedAssets(dir);
      }
      restoreProp(saved);
    }
  }

  private static void assertOwnerOnly(String name, Path file) throws Exception {
    Set<PosixFilePermission> perms;
    try {
      perms = Files.getPosixFilePermissions(file);
    } catch (UnsupportedOperationException e) {
      check(name, false, "POSIX perms unsupported on this host: " + e);
      return;
    }
    boolean ok =
        perms.equals(Set.of(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE));
    check(name, ok, "perms=" + perms);
  }

  private static void assertOwnerOnlyDir(String name, Path dir) throws Exception {
    Set<PosixFilePermission> perms = Files.getPosixFilePermissions(dir);
    boolean ok =
        perms.equals(
            Set.of(
                PosixFilePermission.OWNER_READ,
                PosixFilePermission.OWNER_WRITE,
                PosixFilePermission.OWNER_EXECUTE));
    check(name, ok, "perms=" + perms);
  }

  // ---- real dylib leg ----

  private static void realDylib() throws Exception {
    String seam = System.getProperty(SEAM_PROPERTY, "");
    if (seam.isEmpty()) {
      seam = System.getenv(SEAM_ENV) == null ? "" : System.getenv(SEAM_ENV);
    }
    check("real.seam-set", !seam.isEmpty(), "set -D" + SEAM_PROPERTY + " or $" + SEAM_ENV);
    if (seam.isEmpty()) {
      return;
    }
    Path dylib = Path.of(seam);
    check("real.seam-exists", Files.isRegularFile(dylib), "seam=" + seam);
    if (!Files.isRegularFile(dylib)) {
      return;
    }
    check(
        "real.native-access",
        NativeAssetsCheck.class.getModule().isNativeAccessEnabled(),
        "run with --enable-native-access=ALL-UNNAMED for the bind-for-real leg");
    if (!NativeAssetsCheck.class.getModule().isNativeAccessEnabled()) {
      return;
    }
    byte[] bytes = Files.readAllBytes(dylib);
    check("real.nonempty", bytes.length > 0, "0 bytes");
    check("real.macho-magic", isMachO64(bytes), "not MH_MAGIC_64");
    String sha = NativeAssets.sha256Hex(bytes);
    String assetPath = "native/darwin64/" + dylib.getFileName().toString();
    Path jar =
        fixtureJar(
            indexFor(assetPath, sha, "signal"), List.of(new Entry(assetPath, bytes)));
    String saved = System.getProperty(PROP);
    System.clearProperty(PROP);
    Path dir = NativeAssets.bindPackagedAssets(jar);
    try {
      Path extracted = dir.resolve(dylib.getFileName().toString());
      byte[] back = Files.readAllBytes(extracted);
      check("real.content-identical", java.util.Arrays.equals(bytes, back), "drift");
      check(
          "real.no-nix-bytes",
          !containsBytes(back, "/nix/store".getBytes(StandardCharsets.UTF_8)),
          "extracted dylib embeds /nix/store");
      MachLoads loads = parseMachLoads(back);
      check("real.macho-parsed", loads.parsed, loads.detail);
      boolean depsClean = true;
      StringBuilder depDetail = new StringBuilder();
      for (String dep : loads.loadDylibs) {
        boolean ok =
            (dep.startsWith("/usr/lib/") || dep.startsWith("/System/")) && !dep.contains("/nix");
        if (!ok) {
          depsClean = false;
          depDetail.append(dep).append(';');
        }
      }
      check("real.load-deps-system-only", depsClean && !loads.loadDylibs.isEmpty(),
          "deps=" + loads.loadDylibs + " bad=" + depDetail);
      check(
          "real.install-id-clean",
          loads.installId != null && !loads.installId.contains("/nix"),
          "id=" + loads.installId);
      check(
          "real.expects-libsystem",
          loads.loadDylibs.contains("/usr/lib/libSystem.B.dylib"),
          "deps=" + loads.loadDylibs);
      PosixSignalOps.selectNativeProfile();
      String bound = PosixSignalOps.boundLibrary();
      check(
          "real.extracted-copy-binds",
          bound.contains(extracted.toAbsolutePath().toString()),
          "bound=" + bound);
      // Pre-unlink helper ops (baseline through the fresh global binding).
      byte[] maskBefore = PosixSignalOps.maskSnapshot();
      int[] descBefore = PosixSignalOps.describe(28);
      long eagainBefore = PosixSignalOps.lostEagain();
      long errorBefore = PosixSignalOps.lostError();
      check("real.pre-mask-sane", maskBefore.length > 28 && maskBefore[0] == 0,
          "len=" + maskBefore.length);
      check("real.pre-describe-sane", descBefore.length == 3, "desc=" + java.util.Arrays.toString(descBefore));
      check("real.pre-loss-zero", eagainBefore == 0 && errorBefore == 0,
          "eagain=" + eagainBefore + " error=" + errorBefore);
      // UNLINK after the successful native bind: files plus dir go away;
      // the Arena.global binding is NOT unloaded or closed.
      NativeAssets.releasePackagedAssets(dir);
      check("real.unlinked-dir-gone", !Files.exists(dir), "dir still exists: " + dir);
      check("real.unlinked-file-gone", !Files.exists(extracted), "file still exists");
      // CONTINUED helper operation through the global binding post-unlink.
      byte[] maskAfter = PosixSignalOps.maskSnapshot();
      int[] descAfter = PosixSignalOps.describe(28);
      long eagainAfter = PosixSignalOps.lostEagain();
      long errorAfter = PosixSignalOps.lostError();
      check(
          "real.post-mask-works",
          maskAfter.length == maskBefore.length,
          "len=" + maskAfter.length + " want=" + maskBefore.length);
      check(
          "real.post-describe-works",
          descAfter.length == 3 && descAfter[0] == descBefore[0],
          "before=" + java.util.Arrays.toString(descBefore)
              + " after=" + java.util.Arrays.toString(descAfter));
      check(
          "real.post-loss-works",
          eagainAfter == 0 && errorAfter == 0,
          "eagain=" + eagainAfter + " error=" + errorAfter);
      // Real mutating helper op post-unlink: scratch install round-trip with
      // exact save/restore (SIGWINCH=28, never SIGKILL/SIGSTOP).
      int[] savedDesc = PosixSignalOps.describe(28);
      int prior = PosixSignalOps.install(28, SignalHandlerStore.STG_SIG_IGN);
      int backPrior = PosixSignalOps.install(28, SignalHandlerStore.STG_SIG_DFL);
      PosixSignalOps.restoreDisposition(28, savedDesc[0], savedDesc[1]);
      check(
          "real.post-install-works",
          backPrior == SignalHandlerStore.STG_SIG_IGN,
          "prior=" + prior + " back=" + backPrior);
      System.out.println(
          "info unlinked after bind; continued ops prove the global binding survives"
              + " file removal (no unload, no close, no hook): "
              + dir);
    } finally {
      restoreProp(saved);
    }
  }

  private static boolean containsBytes(byte[] hay, byte[] needle) {
    outer:
    for (int i = 0; i + needle.length <= hay.length; i++) {
      for (int j = 0; j < needle.length; j++) {
        if (hay[i + j] != needle[j]) {
          continue outer;
        }
      }
      return true;
    }
    return false;
  }

  private static boolean isMachO64(byte[] b) {
    return b.length >= 4
        && (b[0] & 0xFF) == 0xCF
        && (b[1] & 0xFF) == 0xFA
        && (b[2] & 0xFF) == 0xED
        && (b[3] & 0xFF) == 0xFE;
  }

  /** Parsed Mach-O link surface: LC_LOAD_DYLIB entries + LC_ID_DYLIB. */
  private static final class MachLoads {
    boolean parsed;
    String detail = "";
    final List<String> loadDylibs = new ArrayList<>();
    String installId;
  }

  /** Minimal pure-Java Mach-O 64-bit load-command walker (no otool child). */
  private static MachLoads parseMachLoads(byte[] b) {
    MachLoads out = new MachLoads();
    try {
      if (!isMachO64(b) || b.length < 32) {
        out.detail = "not a 64-bit Mach-O";
        return out;
      }
      int ncmds = le32(b, 16);
      int off = 32;
      for (int i = 0; i < ncmds; i++) {
        if (off + 8 > b.length) {
          out.detail = "load command runs past EOF";
          return out;
        }
        int cmd = le32(b, off);
        int cmdsize = le32(b, off + 4);
        if (cmdsize < 8 || off + cmdsize > b.length) {
          out.detail = "bad cmdsize at command " + i;
          return out;
        }
        if (cmd == 0x0C || cmd == 0x0D) {
          int strOff = le32(b, off + 8);
          if (strOff < 0 || off + strOff >= off + cmdsize) {
            out.detail = "bad lc_str offset at command " + i;
            return out;
          }
          String name = cString(b, off + strOff, off + cmdsize);
          if (cmd == 0x0C) {
            out.loadDylibs.add(name);
          } else {
            out.installId = name;
          }
        }
        off += cmdsize;
      }
      out.parsed = true;
      return out;
    } catch (RuntimeException e) {
      out.detail = "parse failure: " + e;
      return out;
    }
  }

  private static int le32(byte[] b, int off) {
    return (b[off] & 0xFF)
        | ((b[off + 1] & 0xFF) << 8)
        | ((b[off + 2] & 0xFF) << 16)
        | ((b[off + 3] & 0xFF) << 24);
  }

  private static String cString(byte[] b, int start, int limit) {
    int end = start;
    while (end < limit && b[end] != 0) {
      end++;
    }
    return new String(b, start, end - start, StandardCharsets.UTF_8);
  }

  /** Best-effort scratch cleanup helper (explicit; tests never rely on hooks). */
  private static void cleanScratch() {
    if (scratch == null) {
      return;
    }
    deleteTree(scratch);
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

  // ---- owned-child death probe (bind, unlink, die by signal, zero residue) ----

  /**
   * Child entry point: binds the fixture jar, selects the native profile,
   * unlinks files plus dir, verifies CONTINUED helper ops post-unlink,
   * writes the record, then dies by SIGTERM to self. Args: {@code
   * --jar=<abs>} {@code --record=<abs>}. Exit codes: 41 internal error, 99
   * survived SIGTERM; signal death is the expected outcome (observed by the
   * parent via a Python-subprocess negative return, never via bare 143).
   */
  private static void deathProbe(String[] args) {
    String jarArg = null;
    String recordArg = null;
    for (String a : args) {
      if (a.startsWith("--jar=")) {
        jarArg = a.substring("--jar=".length());
      } else if (a.startsWith("--record=")) {
        recordArg = a.substring("--record=".length());
      } else {
        System.err.println("deathProbe: bad arg: " + a);
        Runtime.getRuntime().halt(41);
      }
    }
    if (jarArg == null || recordArg == null) {
      System.err.println("deathProbe: missing --jar/--record");
      Runtime.getRuntime().halt(41);
    }
    try {
      Path dir = NativeAssets.bindPackagedAssets(Path.of(jarArg));
      PosixSignalOps.selectNativeProfile();
      byte[] maskBefore = PosixSignalOps.maskSnapshot();
      int[] descBefore = PosixSignalOps.describe(28);
      NativeAssets.releasePackagedAssets(dir);
      boolean dirGone = !Files.exists(dir);
      byte[] maskAfter = PosixSignalOps.maskSnapshot();
      int[] descAfter = PosixSignalOps.describe(28);
      long eagain = PosixSignalOps.lostEagain();
      long error = PosixSignalOps.lostError();
      List<String> lines = new ArrayList<>();
      lines.add("dir=" + dir.toAbsolutePath());
      lines.add("dirGone=" + dirGone);
      lines.add("maskLen=" + maskAfter.length);
      lines.add("maskLenBefore=" + maskBefore.length);
      lines.add("descKind=" + descAfter[0]);
      lines.add("descKindBefore=" + descBefore[0]);
      lines.add("eagain=" + eagain);
      lines.add("error=" + error);
      lines.add("pid=" + ProcessHandle.current().pid());
      Files.write(
          Path.of(recordArg),
          String.join("\n", lines).getBytes(StandardCharsets.UTF_8));
      if (!dirGone || maskAfter.length != maskBefore.length || descAfter.length != 3) {
        System.err.println("deathProbe: post-unlink verification failed");
        Runtime.getRuntime().halt(41);
      }
      String killer =
          Files.isRegularFile(Path.of("/bin/kill")) ? "/bin/kill" : "/usr/bin/kill";
      Runtime.getRuntime()
          .exec(new String[] {killer, "-TERM", Long.toString(ProcessHandle.current().pid())});
      Thread.sleep(10000);
      System.err.println("deathProbe: STILL ALIVE after TERM");
      Runtime.getRuntime().halt(99);
    } catch (Throwable t) {
      t.printStackTrace();
      Runtime.getRuntime().halt(41);
    }
  }

  private static void unlinkDeathLeg() throws Exception {
    String seam = System.getProperty(SEAM_PROPERTY, "");
    if (seam.isEmpty()) {
      seam = System.getenv(SEAM_ENV) == null ? "" : System.getenv(SEAM_ENV);
    }
    check("death.seam-set", !seam.isEmpty(), "set -D" + SEAM_PROPERTY + " or $" + SEAM_ENV);
    if (seam.isEmpty()) {
      return;
    }
    Path dylib = Path.of(seam);
    if (!Files.isRegularFile(dylib)) {
      check("death.seam-exists", false, "seam=" + seam);
      return;
    }
    check(
        "death.native-access",
        NativeAssetsCheck.class.getModule().isNativeAccessEnabled(),
        "run with --enable-native-access=ALL-UNNAMED");
    if (!NativeAssetsCheck.class.getModule().isNativeAccessEnabled()) {
      return;
    }
    String python = pythonBinary();
    check("death.python-found", python != null, "no python3 on PATH (need signal discriminator)");
    if (python == null) {
      return;
    }
    byte[] bytes = Files.readAllBytes(dylib);
    String sha = NativeAssets.sha256Hex(bytes);
    String assetPath = "native/darwin64/" + dylib.getFileName().toString();
    Path jar =
        fixtureJar(indexFor(assetPath, sha, "signal"), List.of(new Entry(assetPath, bytes)));
    Path scope =
        Files.createTempDirectory(
            Path.of(System.getProperty("java.io.tmpdir", "")), "native-death-scope-");
    Path record = scratch.resolve("death-record.txt");
    Files.deleteIfExists(record);
    Path wrapper = scratch.resolve("signal_wait.py");
    Files.writeString(wrapper, SIGNAL_WAIT_SOURCE, StandardCharsets.UTF_8);
    try {
      Files.setPosixFilePermissions(
          scope, java.nio.file.attribute.PosixFilePermissions.fromString("rwx------"));
      String javaBin = Path.of(System.getProperty("java.home"), "bin", "java").toString();
      String classpath = System.getProperty("java.class.path", "");
      // Control first: a normal System.exit(143) must report exactly 143
      // (proving the discriminator tells normal-143 apart from signal death).
      List<String> control =
          List.of(
              python,
              wrapper.toAbsolutePath().toString(),
              "143",
              "--",
              javaBin,
              "-cp",
              classpath,
              "ghcjvm.rts.NativeAssetsCheck",
              "exit143Probe");
      Reaped controlResult = spawn(control, 60);
      check(
          "death.control-143-is-143",
          controlResult.exit == 0,
          "exit=" + controlResult.exit + " out=" + controlResult.out + " err=" + controlResult.err);
      // Death: the child binds, unlinks, verifies ops, and dies by SIGTERM.
      // The Python wrapper asserts a negative-signal return (-15), never a
      // bare 143 (which cannot distinguish signal death from exit(143)).
      List<String> death =
          List.of(
              python,
              wrapper.toAbsolutePath().toString(),
              "-15",
              "--",
              javaBin,
              "-Xrs",
              "--enable-native-access=ALL-UNNAMED",
              "-Djava.io.tmpdir=" + scope.toAbsolutePath(),
              "-cp",
              classpath,
              "ghcjvm.rts.NativeAssetsCheck",
              "deathProbe",
              "--jar=" + jar.toAbsolutePath(),
              "--record=" + record.toAbsolutePath());
      Reaped deathResult = spawn(death, 60);
      check(
          "death.signal-death-proven",
          deathResult.exit == 0,
          "exit=" + deathResult.exit + " out=" + deathResult.out + " err=" + deathResult.err);
      check("death.reaped", !deathResult.alive, "child still alive");
      check("death.record-exists", Files.isRegularFile(record), "no record at " + record);
      if (Files.isRegularFile(record)) {
        String text = Files.readString(record, StandardCharsets.UTF_8);
        check("death.record-dir-gone", text.contains("dirGone=true"), text);
        check("death.record-mask", text.contains("maskLen="), text);
        check("death.record-desc", text.contains("descKind="), text);
      }
      List<String> residue = new ArrayList<>();
      try (var walk = Files.walk(scope)) {
        for (Path p : (Iterable<Path>) walk.filter(Files::isRegularFile).toList()) {
          residue.add(scope.relativize(p).toString());
        }
        try (var dirs = Files.list(scope)) {
          for (Path p : (Iterable<Path>) dirs.toList()) {
            if (Files.isDirectory(p) && !residue.contains(p.getFileName().toString())) {
              residue.add(p.getFileName().toString() + "/");
            }
          }
        }
      }
      List<String> nativeResidue =
          residue.stream().filter(n -> n.contains("ghcjvm-native-")).toList();
      check("death.zero-native-residue", nativeResidue.isEmpty(), "residue=" + residue);
      check("death.scope-empty", residue.isEmpty(), "residue=" + residue);
    } finally {
      deleteTree(scope);
    }
  }

  private static String pythonBinary() {
    for (String name : List.of("python3", "python")) {
      for (String dir : System.getenv("PATH").split(":")) {
        Path candidate = Path.of(dir, name);
        if (Files.isRegularFile(candidate) && Files.isExecutable(candidate)) {
          return candidate.toString();
        }
      }
    }
    return null;
  }

  private static final class Reaped {
    final int exit;
    final String out;
    final String err;
    final long pid;
    final boolean alive;

    Reaped(int exit, String out, String err, long pid, boolean alive) {
      this.exit = exit;
      this.out = out;
      this.err = err;
      this.pid = pid;
      this.alive = alive;
    }
  }

  private static Reaped spawn(List<String> argv, long timeoutSeconds) throws Exception {
    ProcessBuilder pb = new ProcessBuilder(argv);
    pb.environment().keySet().removeIf(NativeAssetsCheck::isCredentialVar);
    pb.redirectOutput(ProcessBuilder.Redirect.PIPE);
    pb.redirectError(ProcessBuilder.Redirect.PIPE);
    Process p = pb.start();
    java.io.ByteArrayOutputStream outBuf = new java.io.ByteArrayOutputStream();
    java.io.ByteArrayOutputStream errBuf = new java.io.ByteArrayOutputStream();
    Thread drainOut = drainThread(p.getInputStream(), outBuf);
    Thread drainErr = drainThread(p.getErrorStream(), errBuf);
    boolean done;
    try {
      done = p.waitFor(timeoutSeconds, java.util.concurrent.TimeUnit.SECONDS);
    } catch (InterruptedException e) {
      p.destroyForcibly();
      Thread.currentThread().interrupt();
      throw new IllegalStateException("REFUSED: interrupted waiting for owned child", e);
    }
    if (!done) {
      p.destroyForcibly();
      p.waitFor(30, java.util.concurrent.TimeUnit.SECONDS);
      drainOut.join(5000);
      drainErr.join(5000);
      throw new IllegalStateException(
          "REFUSED: owned child timed out after " + timeoutSeconds + "s: " + argv.get(0));
    }
    drainOut.join(10000);
    drainErr.join(10000);
    return new Reaped(
        p.exitValue(),
        outBuf.toString(StandardCharsets.UTF_8),
        errBuf.toString(StandardCharsets.UTF_8),
        p.pid(),
        p.isAlive());
  }

  private static Thread drainThread(java.io.InputStream in, java.io.OutputStream out) {
    Thread t =
        new Thread(
            () -> {
              try (in) {
                in.transferTo(out);
              } catch (Exception ignored) {
                // Drain best effort.
              }
            });
    t.setDaemon(true);
    t.start();
    return t;
  }

  private static boolean isCredentialVar(String key) {
    String k = key.toUpperCase(java.util.Locale.ROOT);
    return k.endsWith("_TOKEN")
        || k.endsWith("_SECRET")
        || k.endsWith("_PASSWORD")
        || k.endsWith("_PASSWD")
        || k.endsWith("_PRIVATE_KEY")
        || k.endsWith("_API_KEY")
        || k.endsWith("_ACCESS_KEY")
        || k.equals("SECRET")
        || k.equals("AWS_ACCESS_KEY_ID")
        || k.equals("AWS_SECRET_ACCESS_KEY")
        || k.equals("AWS_SESSION_TOKEN")
        || k.equals("GITHUB_TOKEN")
        || k.equals("GH_TOKEN")
        || k.equals("NPM_TOKEN")
        || k.equals("CARGO_REGISTRY_TOKEN")
        || k.equals("SSH_AUTH_SOCK")
        || k.equals("SSH_AGENT_PID")
        || k.equals("GOOGLE_APPLICATION_CREDENTIALS");
  }

  /**
   * Python signal discriminator: runs the argv after {@code --} via {@code
   * subprocess} and exits 0 ONLY when the return code equals the expected
   * value ({@code -15} for SIGTERM death, {@code 143} for a normal exit).
   * A bare JVM exit value of 143 cannot distinguish the two; the negative
   * subprocess return is the proof of death by signal.
   */
  private static final String SIGNAL_WAIT_SOURCE =
      """
      import subprocess
      import sys
      if len(sys.argv) < 4 or "--" not in sys.argv:
          print("usage: signal_wait.py <expected> -- <argv...>", file=sys.stderr)
          sys.exit(2)
      expected = sys.argv[1]
      dash = sys.argv.index("--")
      child_argv = sys.argv[dash + 1:]
      if not child_argv:
          print("signal_wait: empty child argv", file=sys.stderr)
          sys.exit(2)
      # Inner bound (45s) sits strictly INSIDE the outer Java 60s guard:
      # on expiry the Java grandchild is killed AND reaped here, so the
      # outer kill of this wrapper can never orphan it.
      try:
          completed = subprocess.run(child_argv, timeout=45)
      except subprocess.TimeoutExpired:
          print(f"signal_wait: child timed out after 45s: {child_argv[0]}", file=sys.stderr)
          sys.exit(3)
      print(f"returncode={completed.returncode}")
      sys.stdout.flush()
      if str(completed.returncode) == expected:
          sys.exit(0)
      print(f"want {expected} got {completed.returncode}", file=sys.stderr)
      sys.exit(1)
      """;

}
