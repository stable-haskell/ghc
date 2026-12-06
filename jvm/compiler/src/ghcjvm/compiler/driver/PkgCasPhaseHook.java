// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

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
 * Content-addressed {@code .pkg-cas} projection gate for the
 * source-build driver (WO 8-2A).
 *
 * <p>Plugs the {@code .pkg-cas} archive verification/projection hook
 * into the {@link DriverPhaseHooks} seam without touching the shared
 * chokepoint driver: the hook carries an immutable pin map from
 * document key (the JSTG file name) to the expected {@code (H_sem,
 * H_mstg)} pair plus the archive version stamp, and verifies every
 * pinned document before it is compiled.
 *
 * <p>Fail-closed rules: an archive version other than {@link
 * #ARCHIVE_VERSION} refuses in {@link #beforeFrontend} before
 * resource discovery; a pinned document whose recomputed SHA-256
 * differs from the notified {@code sccHash} or the pinned {@code
 * H_mstg}, an unreadable pinned document, or any null input refuses
 * in {@link #onMstgSccHash} and the build publishes nothing.
 * Unpinned documents pass through untouched, so the default
 * compilation path stays byte-identical. The hook never deletes,
 * renames, or publishes artifacts itself; only the driver publishes.
 *
 * <p>The hook is immutable and thread-safe: the pin map is copied on
 * construction and all gate state is effectively final, so worker
 * threads may share one instance. The same input bytes always yield
 * the same verdict.
 *
 * <p>{@code H_sem} rides in every pin as the semantic anchor bound
 * by the Haskell snapshot layer, which enforces {@code H_sem}
 * equality over the verified pack projection; this gate enforces the
 * {@code H_mstg} content address it can recompute (document bytes
 * SHA-256) plus the archive version skew the Haskell layer cannot
 * see. See Note [PkgCas PhaseHook Bridge] in {@code PkgCasPhaseHook}.
 */
public final class PkgCasPhaseHook implements DriverPhaseHooks {
  /** The only archive version this hook serves: {@code .pkg-cas} v1. */
  public static final int ARCHIVE_VERSION = 1;

  /** Stage attribution for the archive version gate. */
  public static final String VERSION_STAGE = "pkgCasVersion";

  /** Stage attribution for the document hash gate. */
  public static final String HASH_STAGE = "onMstgSccHash";

  /**
   * One pinned projection entry: the expected semantic hash and the
   * expected MSTG content address, both lowercase 64-hex SHA-256.
   * Malformed pins are rejected at construction: a corrupt pin can
   * never silently degrade the gate.
   */
  public record PinnedEntry(String hSemHex, String hMstgHex) {
    /** Rejects null, blank, or non-SHA-256-hex digests. */
    public PinnedEntry {
      Objects.requireNonNull(hSemHex, "hSemHex");
      Objects.requireNonNull(hMstgHex, "hMstgHex");
      requireDigest("hSemHex", hSemHex);
      requireDigest("hMstgHex", hMstgHex);
    }
  }

  // AB3: single-pass driver scans share one hex formatter, one
  // per-thread SHA-256 (MessageDigest is not thread-safe, so the
  // hook's thread-safety rides on isolation, never on sharing), and
  // one static hex-digit table. Digests are byte-identical.
  private static final HexFormat HEX = HexFormat.of();

  private static final ThreadLocal<MessageDigest> SHA256 =
      ThreadLocal.withInitial(() -> {
        try {
          return MessageDigest.getInstance("SHA-256");
        } catch (NoSuchAlgorithmException impossible) {
          throw new IllegalStateException("JDK 25 must provide SHA-256", impossible);
        }
      });

  private static final boolean[] HEX_DIGIT = new boolean[128];

  static {
    for (char c = '0'; c <= '9'; c++) {
      HEX_DIGIT[c] = true;
    }
    for (char c = 'a'; c <= 'f'; c++) {
      HEX_DIGIT[c] = true;
    }
  }

  private final int archiveVersion;
  private final Map<String, PinnedEntry> pinned;

  private PkgCasPhaseHook(int archiveVersion, Map<String, PinnedEntry> pinned) {
    this.archiveVersion = archiveVersion;
    this.pinned = pinned;
  }

  /**
   * Builds a hook for one archive version and pin map. The map is
   * copied: later mutation by the caller is not observed. Null
   * inputs fail closed loudly.
   */
  public static PkgCasPhaseHook of(int archiveVersion, Map<String, PinnedEntry> pinned) {
    Objects.requireNonNull(pinned, "pinned");
    return new PkgCasPhaseHook(archiveVersion, Map.copyOf(pinned));
  }

  /** The identity hook: version 1 with no pins, every gate passes. */
  public static PkgCasPhaseHook empty() {
    return new PkgCasPhaseHook(ARCHIVE_VERSION, Map.of());
  }

  /** The archive version this hook was built for. */
  public int archiveVersion() {
    return archiveVersion;
  }

  /** The pinned entries by document key; the returned map is a copy. */
  public Map<String, PinnedEntry> pinned() {
    return Map.copyOf(pinned);
  }

  /**
   * The document key for a JSTG path: its file name. A path without
   * a file name fails closed loudly.
   */
  public static String docKey(Path jstgPath) {
    Objects.requireNonNull(jstgPath, "jstgPath");
    Path fileName = jstgPath.getFileName();
    if (fileName == null) {
      throw new IllegalArgumentException("JSTG path has no file name: " + jstgPath);
    }
    return fileName.toString();
  }

  /**
   * Lowercase hex SHA-256 of the given bytes, via the platform
   * {@code SHA-256} provider every JDK 25 ships.
   */
  public static String sha256Hex(byte[] bytes) {
    Objects.requireNonNull(bytes, "bytes");
    return HEX.formatHex(SHA256.get().digest(bytes));
  }

  /**
   * The archive version gate, shared by {@link #beforeFrontend} and
   * the check harness: any version other than {@link
   * #ARCHIVE_VERSION} refuses with attribution, so a
   * version-mismatched archive fails before resource discovery.
   */
  public static Optional<HookRefusal> checkArchiveVersion(int version) {
    if (version != ARCHIVE_VERSION) {
      return Optional.of(new HookRefusal(VERSION_STAGE,
          "pkg-cas archive version mismatch: archive stamps " + version
              + ", want " + ARCHIVE_VERSION));
    }
    return Optional.empty();
  }

  /**
   * Verifies one pinned document: the recomputed SHA-256 must equal
   * both the notified {@code sccHash} (the hash channel itself is
   * tamper-evident) and the pinned {@code H_mstg} (the
   * content-addressed projection). Any mismatch, malformed hash, or
   * null input refuses fail-closed.
   */
  public static Optional<HookRefusal> verifyDocument(
      byte[] bytes, String claimedHashHex, PinnedEntry pin) {
    if (bytes == null || claimedHashHex == null || pin == null) {
      return Optional.of(new HookRefusal(HASH_STAGE, "pkg-cas: null document, hash, or pin refuses"));
    }
    // AB3: the claimed hash is validated before the SHA-256 runs, so a
    // malformed claim refuses without a wasted digest; and isDigest
    // already guarantees lowercase, so the old toLowerCase copy is gone.
    // Every refusal string and verdict is unchanged.
    if (!isDigest(claimedHashHex)) {
      return Optional.of(new HookRefusal(HASH_STAGE, "pkg-cas: malformed claimed hash refuses"));
    }
    String recomputed = sha256Hex(bytes);
    if (!recomputed.equals(claimedHashHex)) {
      return Optional.of(new HookRefusal(HASH_STAGE,
          "pkg-cas: document bytes differ from the notified sccHash (tampered document)"));
    }
    if (!recomputed.equals(pin.hMstgHex())) {
      return Optional.of(new HookRefusal(HASH_STAGE,
          "pkg-cas: H_mstg mismatch (document differs from the pinned projection)"));
    }
    return Optional.empty();
  }

  /**
   * Pre-frontend gate: refuses version-mismatched archives before
   * resource discovery. Injects no frontend flags either way.
   */
  @Override
  public Optional<HookRefusal> beforeFrontend(FrontendStageContext context) {
    Objects.requireNonNull(context, "context");
    return checkArchiveVersion(archiveVersion);
  }

  /**
   * Per-document hash gate: unpinned documents pass through;
   * pinned documents verify against the recomputed SHA-256 and the
   * pinned {@code H_mstg}. An unreadable pinned document refuses:
   * the gate never silently passes a document it could not measure.
   */
  @Override
  public Optional<HookRefusal> onMstgSccHash(String sccHash, Path jstgPath) {
    Objects.requireNonNull(sccHash, "sccHash");
    Objects.requireNonNull(jstgPath, "jstgPath");
    PinnedEntry pin = pinned.get(docKey(jstgPath));
    if (pin == null) {
      return Optional.empty();
    }
    byte[] bytes;
    try {
      bytes = Files.readAllBytes(jstgPath);
    } catch (IOException | RuntimeException e) {
      return Optional.of(new HookRefusal(HASH_STAGE,
          "pkg-cas: cannot read pinned document " + docKey(jstgPath) + " (" + e + ")"));
    }
    return verifyDocument(bytes, sccHash, pin);
  }

  private static void requireDigest(String field, String value) {
    if (!isDigest(value)) {
      throw new IllegalArgumentException(
          field + " must be lowercase 64-hex SHA-256, got: " + value);
    }
  }

  static boolean isDigest(String value) {
    if (value == null || value.length() != 64) {
      return false;
    }
    for (int i = 0; i < 64; i++) {
      char c = value.charAt(i);
      if (c >= HEX_DIGIT.length || !HEX_DIGIT[c]) {
        return false;
      }
    }
    return true;
  }
}
