// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

/**
 * In-process checks for {@link PrePruneValidate}: the validation reads its
 * bytes from the caller's private snapshot (never the source path twice),
 * so post-snapshot mutation cannot change the verdict or the attested sha;
 * the JSON attestation round-trips paths with spaces. No fixtures, no
 * subprocesses, no network. Run on any host (no darwin qualification).
 */
public final class PrePruneValidateCheck {
  private PrePruneValidateCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] argv) throws Exception {
    // (1) Snapshot sourcing: garbage bytes refuse as LOAD (unreadable zip),
    // with no source path involved at all.
    PrePruneValidate.Validation garbage =
        PrePruneValidate.validate(new byte[] {0x00, 0x01, 0x02, 0x03});
    check("snapshot.garbage-is-load-refusal", garbage.rc() == Abi.EXIT_LOAD && garbage.sha() == null,
        "rc=" + garbage.rc());

    // (2) A valid zip WITHOUT entry.json refuses as LINK (missing entry),
    // proving the bytes (not any path) drive the verdict.
    byte[] noEntry = zipWith("other.txt", new byte[] {0x41});
    PrePruneValidate.Validation missing =
        PrePruneValidate.validate(noEntry);
    check("snapshot.no-entry-is-link-refusal", missing.rc() == Abi.EXIT_LINK && missing.sha() == null,
        "rc=" + missing.rc());

    // (3) Controlled mutation: snapshot a file, overwrite the file with
    // garbage, then validate the SNAPSHOT — the verdict must be the
    // pre-mutation one (LINK), while the post-mutation bytes refuse as
    // LOAD. This is the deterministic TOCTOU control.
    Path victim = Files.createTempFile("prune-validate-mutation-", ".jar");
    try {
      Files.write(victim, noEntry);
      byte[] snap = Files.readAllBytes(victim);
      Files.write(victim, new byte[] {0x7f, 0x45, 0x4c, 0x46});
      PrePruneValidate.Validation before = PrePruneValidate.validate(snap);
      PrePruneValidate.Validation after =
          PrePruneValidate.validate(Files.readAllBytes(victim));
      check("mutation.snapshot-immune", before.rc() == Abi.EXIT_LINK, "rc=" + before.rc());
      check("mutation.fresh-bytes-new-verdict", after.rc() == Abi.EXIT_LOAD, "rc=" + after.rc());
    } finally {
      Files.deleteIfExists(victim);
    }

    // (4) Attestation shape: JSON round-trips paths with spaces (the old
    // VALIDATED (\\S+) form rejected them); sha binds caller bytes.
    String json = PrePruneValidate.attestJson(
        "/tmp/my dir/Main.jar", "0".repeat(64));
    check("attest.spaces-round-trip",
        json.equals("{\"validated\":true,\"jar\":\"/tmp/my dir/Main.jar\","
            + "\"sha256\":\"" + "0".repeat(64) + "\"}"),
        json);
    String quoted = PrePruneValidate.attestJson("/tmp/a\"b\\c.jar", "f".repeat(64));
    check("attest.escapes", quoted.contains("/tmp/a\\\"b\\\\c.jar"), quoted);

    // (5) Usage negatives stay loud usage errors, never validation verdicts.
    check("usage.empty", PrePruneValidate.run(new String[0]) == Abi.EXIT_USAGE, "want rc 2");
    check("usage.unknown",
        PrePruneValidate.run(new String[] {"--bogus"}) == Abi.EXIT_USAGE, "want rc 2");

    // (6) Temp hygiene: validate() deletes its snapshot temp file on every
    // path (refusals included), so the tmpdir gains no residue.
    Path tmpdir = Path.of(System.getProperty("java.io.tmpdir"));
    long tmpBefore = countPrefix(tmpdir, "ghcjvm-prune-validate-");
    PrePruneValidate.validate(new byte[] {0x00});
    PrePruneValidate.validate(noEntry);
    long tmpAfter = countPrefix(tmpdir, "ghcjvm-prune-validate-");
    check("temp.no-residue", tmpAfter == tmpBefore,
        "before=" + tmpBefore + " after=" + tmpAfter);

    System.out.println(
        "PrePruneValidateCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      throw new IllegalStateException("failures: " + FAILURES);
    }
  }

  private static long countPrefix(Path dir, String prefix) throws Exception {
    try (var stream = Files.list(dir)) {
      return stream.filter(p -> p.getFileName().toString().startsWith(prefix)).count();
    }
  }

  private static byte[] zipWith(String name, byte[] content) throws Exception {
    ByteArrayOutputStream bos = new ByteArrayOutputStream();
    try (ZipOutputStream zos = new ZipOutputStream(bos)) {
      zos.putNextEntry(new ZipEntry(name));
      zos.write(content);
      zos.closeEntry();
    }
    return bos.toByteArray();
  }
}
