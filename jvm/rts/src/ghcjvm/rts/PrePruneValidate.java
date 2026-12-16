// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;

/**
 * Build-time production validation before metadata pruning (opt-in hook).
 *
 * <p>Mirrors the packaged-launcher validation prefix EXACTLY — the same
 * entry.json read + strict {@link JarMain#checkEntryRecord} (never a
 * reimplementation), the same {@link Main#readJar} map, the same {@code
 * new Linker(files)}, the same {@code linkRoot(rootId, declaringModule,
 * 1, [], ["lifted"])} (union flush root, original ABI/class/static
 * refusals) — and no more: no native binding, no execution, no
 * pruning logic (the transform belongs to the pruning helper; this
 * entry only attests the original).
 *
 * <p>TOCTOU: the jar is read ONCE into a private in-memory snapshot;
 * validation and the attested sha both derive from those same bytes
 * (validated through a private temp file — best-effort 0600 where
 * POSIX applies — that is always deleted afterwards). The attestation
 * can never bind bytes different from those validated, no matter how
 * the source file changes mid-run.
 *
 * <p>Usage: {@code PrePruneValidate --jar FILE}. Exits 0 printing one
 * JSON line {@code {"validated":true,"jar":"<abspath>","sha256":"<hex>"}}
 * (paths with spaces round-trip; the driver parses JSON, never a
 * regex); {@link Abi#EXIT_LINK} on link/entry refusal, {@link
 * Abi#EXIT_LOAD} on load failure, 2 on usage errors. Loud reason on
 * stderr in every failure.
 */
public final class PrePruneValidate {
  private PrePruneValidate() {}

  /** Outcome of {@link #validate}: exit code plus attested sha (rc 0 only). */
  record Validation(int rc, String sha) {}

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  static int run(String[] argv) {
    // W308: a null argv (or null element/value) is a usage error, never a
    // bare NPE crash; a second --jar must not silently rebind the
    // attestation to a different jar than the first one named.
    if (argv == null) {
      return usage("argv is required");
    }
    Path jar = null;
    try {
      for (int i = 0; i < argv.length; i++) {
        switch (argv[i]) {
          case "--jar" -> {
            if (jar != null) {
              return usage("duplicate --jar");
            }
            jar = Path.of(argv[++i]);
          }
          default -> {
            return usage("unknown option " + argv[i]);
          }
        }
      }
    } catch (ArrayIndexOutOfBoundsException | NullPointerException e) {
      return usage("missing option value");
    }
    if (jar == null) {
      return usage("--jar is required");
    }
    byte[] snapshot;
    try {
      snapshot = Files.readAllBytes(jar);
    } catch (IOException e) {
      System.err.println("ghc-jvm: load failed: cannot read " + jar + ": " + e.getMessage());
      return Abi.EXIT_LOAD;
    }
    Validation v = validate(snapshot);
    if (v.rc() != Abi.EXIT_OK) {
      return v.rc();
    }
    System.out.println(attestJson(jar.toAbsolutePath().toString(), v.sha()));
    return Abi.EXIT_OK;
  }

  /**
   * Validate exactly {@code jarBytes} (the caller's private snapshot)
   * and attest their sha. The bytes travel through a private temp file
   * so the production file-based calls run unmodified; the temp file is
   * unique, best-effort 0600 on POSIX (mirroring {@code
   * NativeAssets.writeFresh}), and always deleted afterwards — including
   * when the snapshot write itself fails. Package-private for the checks.
   */
  static Validation validate(byte[] jarBytes) {
    // W308: a null snapshot is a loud load refusal, never an NPE from
    // Files.write escaping the typed exit contract.
    if (jarBytes == null) {
      System.err.println("ghc-jvm: load failed: null jar snapshot");
      return new Validation(Abi.EXIT_LOAD, null);
    }
    Path tmp = null;
    try {
      tmp = Files.createTempFile("ghcjvm-prune-validate-", ".jar");
      try {
        Files.setPosixFilePermissions(tmp, PosixFilePermissions.fromString("rw-------"));
      } catch (UnsupportedOperationException | IOException | SecurityException ignored) {
        // Best effort on non-POSIX filesystems.
      }
      Files.write(tmp, jarBytes);
      return validateSnapshotFile(tmp, jarBytes);
    } catch (IOException | SecurityException e) {
      // A denied temp dir (sandboxed TMPDIR outside the writable work
      // root, verified w264: rc5 path) must stay a loud typed load
      // refusal, never an uncaught SecurityException crashing rc1.
      System.err.println("ghc-jvm: load failed: cannot snapshot: " + e.getMessage());
      return new Validation(Abi.EXIT_LOAD, null);
    } finally {
      if (tmp != null) {
        try {
          Files.deleteIfExists(tmp);
        } catch (IOException e) {
          System.err.println("ghc-jvm: warning: cannot delete snapshot temp file: " + e.getMessage());
        }
      }
    }
  }

  /*
   * Note [Single-Pass Snapshot Read]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The snapshot used to be opened twice per validation: a JarFile pass
   * extracting entry.json, then Main.readJar re-opening the archive and
   * inflating every entry — two central-directory parses on a build-time
   * hot path. Now readJar runs ONCE (it already refuses duplicates,
   * entry caps, and truncation with IOException — the EXIT_LOAD lane)
   * and the entry record comes from that same map. Refusal parity:
   * absent entry -> EXIT_LINK; unparsable or invalid record ->
   * EXIT_LINK; bad casts in the strict walk -> EXIT_LOAD; unreadable
   * archive -> EXIT_LOAD — same messages, same codes. The only
   * reordering is on doubly-corrupt input (invalid entry record AND an
   * otherwise unreadable entry): still refused, still fail-closed, only
   * the EXIT_LOAD refusal now fires before the entry check.
   */
  private static Validation validateSnapshotFile(Path tmp, byte[] jarBytes) {
    // (1) Single-pass read of the whole snapshot (See Note above).
    Map<String, byte[]> files;
    try {
      files = Main.readJar(tmp.toAbsolutePath().toString());
    } catch (IOException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return new Validation(Abi.EXIT_LOAD, null);
    } catch (LinkageError e) {
      System.err.println("ghc-jvm: load failed: " + e);
      return new Validation(Abi.EXIT_LOAD, null);
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: load failed: " + e);
      return new Validation(Abi.EXIT_LOAD, null);
    }
    // (2) Recorded entry from the same map, exactly as JarMain reads it
    // (same resource, same trailing-whitespace tolerance, same strict
    // record check).
    byte[] raw = files.get(JarMain.ENTRY_RESOURCE);
    if (raw == null) {
      System.err.println("ghc-jvm: link refused: jar has no " + JarMain.ENTRY_RESOURCE);
      return new Validation(Abi.EXIT_LINK, null);
    }
    Map<String, Object> rootId;
    String declaringModule;
    try {
      int end = raw.length;
      while (end > 0
          && (raw[end - 1] == ' ' || raw[end - 1] == '\t'
              || raw[end - 1] == '\n' || raw[end - 1] == '\r')) {
        end--;
      }
      Map<String, Object> record =
          Json.obj(Json.parse(Arrays.copyOf(raw, end)), "entry.json");
      String entryRefusal = JarMain.checkEntryRecord(record);
      if (entryRefusal != null) {
        System.err.println("ghc-jvm: link refused: entry.json: " + entryRefusal);
        return new Validation(Abi.EXIT_LINK, null);
      }
      declaringModule = (String) record.get("declaring_module");
      rootId = Json.obj(record.get("entry"), "entry");
    } catch (Json.Refused e) {
      System.err.println("ghc-jvm: link refused: entry.json: " + e.getMessage());
      return new Validation(Abi.EXIT_LINK, null);
    } catch (RuntimeException e) {
      // Malformed entry records can surface unchecked (bad casts in the
      // strict record walk); keep the typed loud contract (exit 5)
      // instead of an uncaught crash that reads as a bare non-zero.
      System.err.println("ghc-jvm: load failed: entry.json: " + e);
      return new Validation(Abi.EXIT_LOAD, null);
    }
    // (3) Full Linker validation of the ORIGINAL archive, exactly as
    // Main.runPackaged performs it (same map, same constructor, same
    // linkRoot identity/arity/reps, union flush root included).
    try {
      Linker linker = new Linker(files);
      linker.linkRoot(rootId, declaringModule, 1, List.of(), List.of("lifted"));
    } catch (Linker.Refused e) {
      System.err.println("ghc-jvm: link refused: " + e.getMessage());
      return new Validation(Abi.EXIT_LINK, null);
    } catch (Loader.Rejected | Json.Refused e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return new Validation(Abi.EXIT_LOAD, null);
    } catch (LinkageError e) {
      System.err.println("ghc-jvm: load failed: " + e);
      return new Validation(Abi.EXIT_LOAD, null);
    } catch (StackOverflowError e) {
      System.err.println("ghc-jvm: load failed: host StackOverflowError while linking");
      return new Validation(Abi.EXIT_LOAD, null);
    } catch (RuntimeException e) {
      System.err.println("ghc-jvm: load failed: " + e);
      return new Validation(Abi.EXIT_LOAD, null);
    }
    // (4) Attest the sha of the SAME bytes that were validated.
    try {
      String sha = HexFormat.of()
          .formatHex(MessageDigest.getInstance("SHA-256").digest(jarBytes));
      return new Validation(Abi.EXIT_OK, sha);
    } catch (NoSuchAlgorithmException e) {
      System.err.println("ghc-jvm: load failed: " + e.getMessage());
      return new Validation(Abi.EXIT_LOAD, null);
    }
  }

  /**
   * One-line JSON attestation. Paths round-trip through JSON string
   * escaping (spaces included); the driver parses JSON, never a regex.
   * Package-private for the checks.
   */
  static String attestJson(String abspath, String sha) {
    // W308: a null path/sha used to forge {"sha256":"null"} (or crash
    // with NPE); an attestation must refuse to mint either.
    if (abspath == null || sha == null || sha.isEmpty()) {
      throw new IllegalArgumentException("REFUSED: attestation needs jar path and sha256");
    }
    StringBuilder sb = new StringBuilder(abspath.length() + 64);
    sb.append("{\"validated\":true,\"jar\":\"");
    for (int i = 0; i < abspath.length(); i++) {
      char c = abspath.charAt(i);
      switch (c) {
        case '"' -> sb.append("\\\"");
        case '\\' -> sb.append("\\\\");
        default -> {
          if (c < 0x20) {
            // Manual hex (c < 0x20, so the high byte is always 00):
            // String.format would load java.util.Formatter on this
            // escape lane for one four-digit escape.
            sb.append("\\u00");
            sb.append(Character.forDigit((c >> 4) & 0xF, 16));
            sb.append(Character.forDigit(c & 0xF, 16));
          } else {
            sb.append(c);
          }
        }
      }
    }
    sb.append("\",\"sha256\":\"").append(sha).append("\"}");
    return sb.toString();
  }

  private static int usage(String message) {
    System.err.println("ghcjvm-prune-validate: " + message);
    System.err.println("usage: PrePruneValidate --jar FILE");
    return Abi.EXIT_USAGE;
  }
}
