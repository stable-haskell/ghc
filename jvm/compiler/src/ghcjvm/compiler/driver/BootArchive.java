// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.rts.Json;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.HexFormat;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

/**
 * Bound prebuilt boot archive discovery for the link lane.
 *
 * <p>Note [Bound boot archive reuse]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The install tree may ship a bound prebuilt boot archive
 * ({@code share/ghc-jvm/boot-archive.jar} alongside {@code
 * boot-archive.jar.sha256} and {@code boot-archive-manifest.json};
 * see {@code make prepare-boot-archive-data}): the exact classes a
 * fresh full compile of the snapshotted boot documents emits, bound
 * by the manifest to the snapshot index ({@code index.sha256}) and
 * to the producing toolchain ({@code producer_inputs} for
 * {@code compiler.jar}, {@code rts.jar}, {@code bcprov.jar}). The
 * archive carries only {@code hs/**} classes plus their {@code
 * .link.json} records (no entry record, no manifest), all in
 * full emission (no per-program pruning: the snapshot is shared
 * across entries, so entry-rooted reachable pruning cannot
 * apply). Merging it with a thin user-only program jar therefore
 * yields the same entry behavior as the ordinary full compile,
 * but not byte-identical bytes wherever the legacy lane's
 * reachable emission drops unreachable modules or binders (see
 * Note [Link-lane reachable emission] in {@code Main}): the
 * merged artifact is the semantic equivalent (a superset where
 * pruning would drop dead code), with the same entry record,
 * sorted entries, and pinned times, and at {@code -O0} it pairs
 * optimized boot classes with unoptimized user classes, exactly
 * GHC's own model of linking {@code -O0} code against the
 * prebuilt optimized libraries. Reuse is never assumed: any missing, unreadable,
 * or mismatching artifact (hash, manifest version, snapshot
 * index, or toolchain binding) resolves to absent and the link
 * lane falls back to the ordinary full compile that owns the
 * boot documents itself. A stale or tampered artifact therefore
 * costs wall time, never correctness, and every mismatch is
 * fail-open to compiling from source. See Note [Bound boot
 * archive reuse] in {@code DriverPipeline}, {@code
 * AssembleExecutable}, and {@code scripts/ghc_jvm.py}.
 *
 * <p>Validation alignment: a bound archive also attests the exact
 * snapshot bytes its classes were built from (the manifest binds
 * the snapshot index sha and the producing toolchain), so the
 * link lane on a bound install validates the fresh user
 * documents only ({@code Validation.validateFresh}, which keeps
 * the before/after snapshot fingerprint drift gate) instead of
 * re-running the schema pass over the 207 immutable boot
 * documents on every executable build. An unbound install keeps
 * the legacy full validation ({@code Validation.validateAll}).
 * Fresh documents take the identical validation path on both
 * lanes, so verdicts agree; only the redundant boot
 * re-validation is skipped, never a check that could change a
 * verdict on new bytes (drift still fails closed through the
 * fingerprint).
 *
 * <p>Cache interaction: the link-lane program cache is bypassed
 * on the bound lane. The cached program jar shape differs by
 * lane (thin user-only jars here versus full snapshot jars on
 * the legacy lane) while the cache key binds fresh bytes plus
 * the snapshot only, so sharing entries across lanes would
 * restore the wrong shape. The bypass keeps both lanes
 * fail-closed at the cost of recompiling the thin user program
 * (under a second); a lane-aware cache key is future work, not
 * a silent downgrade.
 *
 * <p>Discovery throughput: the jar and index digests stream through
 * the shared file hasher (no {@code readAllBytes} heap copy of the
 * multi-megabyte archive) and every mismatch still resolves to absent,
 * never to an exception. See Note [Driver boot publish throughput] in
 * {@code Resources}.
 */
public final class BootArchive {
  private BootArchive() {}

  /** Manifest version this discovery understands; anything else is not bound. */
  static final String MANIFEST_VERSION = "boot-archive-manifest/2";

  /**
   * Discovers a usable bound boot archive for one driver run, or
   * empty when the install tree ships none or the binding does not
   * hold. Never throws for a missing or mismatching artifact: the
   * caller falls back to the ordinary full compile. Only a
   * genuinely unreadable install layout surfaces as an error via
   * the caller's own resource discovery, never here.
   */
  public static Optional<Path> discover(Resources resources) {
    Objects.requireNonNull(resources, "resources");
    Path share = resources.installHome().resolve("share").resolve("ghc-jvm");
    Path jar = share.resolve("boot-archive.jar");
    Path shaFile = share.resolve("boot-archive.jar.sha256");
    Path manifestFile = share.resolve("boot-archive-manifest.json");
    if (!Files.isRegularFile(jar) || !Files.isRegularFile(shaFile)
        || !Files.isRegularFile(manifestFile)) {
      return Optional.empty();
    }
    // Streamed digest (see Note [Driver boot publish throughput] in
    // {@code Resources}): byte-identical to hashing the full bytes, with
    // no heap copy of the multi-megabyte archive. Any unreadable byte
    // still resolves to absent, exactly as before.
    String jarSha;
    try {
      jarSha = Resources.sha256Hex(jar);
    } catch (IOException e) {
      return Optional.empty();
    }
    String recordedSha;
    try {
      recordedSha = Files.readString(shaFile).strip();
    } catch (IOException e) {
      return Optional.empty();
    }
    if (!asciiHexEqualsIgnoreCase(jarSha, recordedSha)) {
      return Optional.empty();
    }
    Map<String, Object> manifest;
    try {
      manifest = Json.obj(
          Json.parse(Files.readAllBytes(manifestFile), Json.MAX_MANIFEST_DEPTH),
          "boot-archive-manifest");
    } catch (Json.Refused | IOException e) {
      return Optional.empty();
    }
    try {
      if (!MANIFEST_VERSION.equals(Json.str(
          Json.get(manifest, "manifest", "boot-archive-manifest.manifest"),
          "boot-archive-manifest.manifest"))) {
        return Optional.empty();
      }
      Map<String, Object> archive = Json.obj(
          Json.get(manifest, "archive", "boot-archive-manifest.archive"),
          "boot-archive-manifest.archive");
      if (!jarSha.equals(Json.str(
          Json.get(archive, "sha256", "boot-archive-manifest.archive.sha256"),
          "boot-archive-manifest.archive.sha256"))) {
        return Optional.empty();
      }
      Map<String, Object> index = Json.obj(
          Json.get(manifest, "index", "boot-archive-manifest.index"),
          "boot-archive-manifest.index");
      String indexSha = Json.str(
          Json.get(index, "sha256", "boot-archive-manifest.index.sha256"),
          "boot-archive-manifest.index.sha256");
      String gotIndexSha;
      try {
        gotIndexSha = Resources.sha256Hex(resources.bootlibIndex());
      } catch (IOException e) {
        return Optional.empty();
      }
      if (!gotIndexSha.equals(indexSha)) {
        return Optional.empty();
      }
      Map<String, String> toolHashes = resources.toolHashes();
      for (Object row : Json.arr(
          Json.get(manifest, "producer_inputs", "boot-archive-manifest.producer_inputs"),
          "boot-archive-manifest.producer_inputs")) {
        Map<String, Object> entry = Json.obj(row, "boot-archive-manifest.producer_inputs[]");
        String name = Json.str(
            Json.get(entry, "name", "boot-archive-manifest.producer_inputs[].name"),
            "boot-archive-manifest.producer_inputs[].name");
        String want = Json.str(
            Json.get(entry, "sha256", "boot-archive-manifest.producer_inputs[].sha256"),
            "boot-archive-manifest.producer_inputs[].sha256");
        String have = toolHashes.get(name);
        if (have == null || !have.equalsIgnoreCase(want)) {
          return Optional.empty();
        }
      }
    } catch (Json.Refused e) {
      return Optional.empty();
    }
    return Optional.of(jar.toAbsolutePath());
  }

  /**
   * ASCII case-insensitive hex equality for the recorded sidecar: the
   * file may spell A-F in either case (the old spelling lowercased the
   * whole file first, allocating a copy under the default locale; this
   * compares in place with no allocation). Any length or digit mismatch
   * still resolves to absent, exactly as before.
   */
  static boolean asciiHexEqualsIgnoreCase(String jarSha, String recordedSha) {
    if (jarSha.length() != recordedSha.length()) {
      return false;
    }
    for (int i = 0; i < jarSha.length(); i++) {
      char x = jarSha.charAt(i);
      char y = recordedSha.charAt(i);
      if (x == y) {
        continue;
      }
      if ('A' <= x && x <= 'F' && y == (char) (x + 32)) {
        continue;
      }
      if ('A' <= y && y <= 'F' && x == (char) (y + 32)) {
        continue;
      }
      return false;
    }
    return true;
  }

  /**
   * Lowercase hex SHA-256 of bytes (matches the manifest's spelling).
   * Byte-identical to {@link Resources#sha256Hex} over the same bytes.
   * See Note [Driver boot publish throughput] in {@code Resources}.
   */
  static String sha256Hex(byte[] bytes) {
    try {
      return HexFormat.of().formatHex(
          MessageDigest.getInstance("SHA-256").digest(bytes));
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException("SHA-256 unavailable", e);
    }
  }

}
