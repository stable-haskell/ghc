// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.reflect.Field;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Comparator;
import ghcjvm.compiler.plan.PlanFrame111;
import ghcjvm.compiler.plan.PlanFrame111BoundaryCheck;

/**
 * Focused refusal checks for the Goal29 v1.11 frame selection bridge
 * ({@link FrameBridge}), against the stable selection contract only:
 * sidecar path naming, caller-identity matching, and fail-closed
 * selection (absent sidecar takes the reference route; any present but
 * unreadable or undecodable sidecar fails the module loudly), including
 * the one-MiB byte boundary, strict UTF-8, exact document/sidecar bindings,
 * and no-follow path distinctions. The valid pair comes from the existing
 * separately verified boundary fixture so its op template is not copied.
 */
public final class FrameBridgeCheck {
  private FrameBridgeCheck() {}

  private static final String DOC_HASH_PLACEHOLDER = "d".repeat(64);
  private static final String SOURCE_HASH = "e".repeat(64);
  // JSTG v2 (D-162): bindings live under kind "bind" groups; the pre-D-162
  // group-level binder/rhs shape refuses (see legacyGroupRefuses).
  private static final byte[] CALLER_DOC = ("{\"bindings\":[{\"binds\":[{\"binder\":{\"id\":{"
      + "\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"caller\","
      + "\"ns\":\"v\",\"unit\":\"main\"}},\"rhs\":{}}],\"kind\":\"bind\"}]}")
      .getBytes(StandardCharsets.UTF_8);

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
    } else {
      System.out.println("PASS " + name);
    }
  }

  private static Jstg.Ident ident(String unit, String module, String name, String ns) {
    return new Jstg.Ident(unit + ":" + module + ":" + name + ":" + ns,
        "binding", unit, module, ns, name, null, -1);
  }

  /** Caller-identity matching: all four fields must agree. */
  private static void matchesIdentity() {
    // A caller worker assembled without a decoded pair: matching is a
    // pure identity function over the four caller fields.
    FrameBridge.Selected sel = new FrameBridge.Selected(null,
        new ghcjvm.compiler.plan.Plan.Worker("main", "Main", "caller", "v"),
        new byte[0], "d".repeat(64), "e".repeat(64), new byte[0]);
    check("matches the exact caller identity",
        FrameBridge.matches(sel, ident("main", "Main", "caller", "v")));
    check("rejects a wrong unit",
        !FrameBridge.matches(sel, ident("other", "Main", "caller", "v")));
    check("rejects a wrong module",
        !FrameBridge.matches(sel, ident("main", "Other", "caller", "v")));
    check("rejects a wrong name",
        !FrameBridge.matches(sel, ident("main", "Main", "intruder", "v")));
    check("rejects a wrong namespace",
        !FrameBridge.matches(sel, ident("main", "Main", "caller", "w")));
    check("rejects a null selection",
        !FrameBridge.matches(null, ident("main", "Main", "caller", "v")));
  }

  /** Sidecar path naming: suffix strip plus plain-append, parent kept. */
  private static void sidecarNaming() {
    check("strips a .jstg.json suffix",
        FrameBridge.sidecarFor(Path.of("/tmp/mod.jstg.json"))
            .equals(Path.of("/tmp/mod.frame.json")));
    check("appends to a plain document name",
        FrameBridge.sidecarFor(Path.of("/tmp/mod.json"))
            .equals(Path.of("/tmp/mod.json.frame.json")));
    check("keeps a nested parent",
        FrameBridge.sidecarFor(Path.of("/a/b/c.jstg.json"))
            .equals(Path.of("/a/b/c.frame.json")));
  }

  /** Absent sidecar selects the reference route (null, no failure). */
  private static void absentSidecar() throws Exception {
    Path dir = Files.createTempDirectory("framebridge-absent");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      Files.write(doc, "{}".getBytes(StandardCharsets.UTF_8));
      check("absent sidecar returns null",
          FrameBridge.select(doc, "{}".getBytes(StandardCharsets.UTF_8)) == null);
    } finally {
      deleteRecursively(dir);
    }
  }

  /** A valid pair and binding preserve their exact producer byte bindings. */
  private static void validSelection() throws Exception {
    Path dir = Files.createTempDirectory("framebridge-valid");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      Path side = FrameBridge.sidecarFor(doc);
      byte[] frameBytes = validSidecar(CALLER_DOC).getBytes(StandardCharsets.UTF_8);
      Files.write(doc, CALLER_DOC);
      Files.write(side, frameBytes);

      FrameBridge.Selected selected = FrameBridge.select(doc, CALLER_DOC);
      check("valid Haskell-equivalent frame selects its caller",
          selected != null && selected.caller().equals(
              new ghcjvm.compiler.plan.Plan.Worker("main", "Main", "caller", "v")));
      check("selection preserves exact frame sidecar bytes",
          selected != null && Arrays.equals(selected.frameBytes(), frameBytes));
      check("selection preserves exact document bytes",
          selected != null && Arrays.equals(selected.docBytes(), CALLER_DOC));
      check("selection binds the producer document hash",
          selected != null && selected.docSha256().equals(sha256(CALLER_DOC)));
      check("selection preserves the attested source hash",
          selected != null && selected.sourceSha256().equals(SOURCE_HASH));
      check("both supplied Info records remain selected",
          selected != null
              && selected.pair().entryInfo().equals(PlanFrame111.ENTRY_INFO)
              && selected.pair().resumeInfo().equals(PlanFrame111.RESUME_INFO));
    } finally {
      deleteRecursively(dir);
    }
  }

  /** The real bounded selection path accepts MAX_BYTES and refuses MAX+1. */
  private static void exactSizeBoundary() throws Exception {
    Path dir = Files.createTempDirectory("framebridge-size");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      Path side = FrameBridge.sidecarFor(doc);
      Files.write(doc, CALLER_DOC);
      byte[] valid = validSidecar(CALLER_DOC).getBytes(StandardCharsets.UTF_8);
      int max = PlanFrame111.MAX_BYTES;
      check("valid fixture fits below the frozen one-MiB cap", valid.length < max);

      byte[] exact = Arrays.copyOf(valid, max);
      Arrays.fill(exact, valid.length, exact.length, (byte) ' ');
      Files.write(side, exact);
      FrameBridge.Selected selected = FrameBridge.select(doc, CALLER_DOC);
      check("select accepts a valid sidecar of exactly MAX_BYTES",
          selected != null && Arrays.equals(selected.frameBytes(), exact));

      byte[] over = Arrays.copyOf(valid, max + 1);
      Arrays.fill(over, valid.length, over.length, (byte) ' ');
      Files.write(side, over);
      String refusal = selectRefusal(doc, CALLER_DOC);
      check("select refuses MAX_BYTES + 1 before decoding",
          refusal != null && refusal.contains("exceeds " + max + " bytes"));
    } finally {
      deleteRecursively(dir);
    }
  }

  /** The bounded reader consumes at most one byte beyond its configured cap. */
  private static void boundedReaderConsumption() throws Exception {
    int max = PlanFrame111.MAX_BYTES;
    try (CountingInputStream exact = new CountingInputStream(max)) {
      byte[] read = FrameBridge.readBounded(Path.of("exact.frame.json"), exact, max);
      check("bounded reader accepts exactly MAX_BYTES",
          read.length == max && exact.bytesRead() == max);
      check("bounded reader leaves input ownership with its caller", !exact.wasClosed());
    }

    try (CountingInputStream oversized = new CountingInputStream(max + 100)) {
      String refusal;
      try {
        FrameBridge.readBounded(Path.of("oversized.frame.json"), oversized, max);
        refusal = null;
      } catch (IOException e) {
        refusal = e.getMessage();
      }
      check("bounded reader refuses after consuming only MAX_BYTES + 1",
          refusal != null && refusal.contains("exceeds " + max + " bytes")
              && oversized.bytesRead() == max + 1);
      check("bounded reader leaves refused input ownership with its caller",
          !oversized.wasClosed());
    }
  }

  /** Generates a bounded number of bytes without retaining a large fixture. */
  private static final class CountingInputStream extends InputStream {
    private int remaining;
    private int bytesRead;
    private boolean closed;

    CountingInputStream(int length) {
      remaining = length;
    }

    @Override
    public int read() {
      if (remaining == 0) {
        return -1;
      }
      remaining--;
      bytesRead++;
      return ' ';
    }

    @Override
    public int read(byte[] buffer, int offset, int length) {
      if (length == 0) {
        return 0;
      }
      if (remaining == 0) {
        return -1;
      }
      int count = Math.min(remaining, length);
      Arrays.fill(buffer, offset, offset + count, (byte) ' ');
      remaining -= count;
      bytesRead += count;
      return count;
    }

    @Override
    public void close() {
      closed = true;
    }

    int bytesRead() {
      return bytesRead;
    }

    boolean wasClosed() {
      return closed;
    }
  }

  /** Strict UTF-8 rejects malformed payload bytes rather than replacing them. */
  private static void malformedUtf8() throws Exception {
    Path dir = Files.createTempDirectory("framebridge-utf8");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      Files.write(doc, CALLER_DOC);
      Files.write(FrameBridge.sidecarFor(doc), new byte[] {'{', (byte) 0xc3, 0x28, '}'});
      String refusal = selectRefusal(doc, CALLER_DOC);
      check("malformed UTF-8 sidecar refuses", refusal != null
          && refusal.contains("malformed UTF-8"));
    } finally {
      deleteRecursively(dir);
    }
  }

  /** The frame hash is checked against the exact admitted document bytes. */
  private static void changedDocumentRefuses() throws Exception {
    byte[] frameBytes = validSidecar(CALLER_DOC).getBytes(StandardCharsets.UTF_8);
    byte[] changed = (new String(CALLER_DOC, StandardCharsets.UTF_8) + " ")
        .getBytes(StandardCharsets.UTF_8);
    String refusal;
    try {
      FrameBridge.validateBytes(Path.of("mod.frame.json"), frameBytes, changed);
      refusal = null;
    } catch (Codegen.Failure f) {
      refusal = f.getMessage();
    }
    check("validateBytes refuses a document whose exact bytes changed",
        refusal != null && refusal.contains("doc hash mismatch"));
  }

  /** Pre-D-162 group-level binder/rhs (no kind "bind") refuses fail-closed. */
  private static void legacyGroupRefuses() throws Exception {
    byte[] legacy = ("{\"bindings\":[{\"binder\":{\"id\":{"
        + "\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"caller\","
        + "\"ns\":\"v\",\"unit\":\"main\"}},\"rhs\":{}}]}")
        .getBytes(StandardCharsets.UTF_8);
    byte[] frameBytes = validSidecar(legacy).getBytes(StandardCharsets.UTF_8);
    String refusal;
    try {
      FrameBridge.validateBytes(Path.of("mod.frame.json"), frameBytes, legacy);
      refusal = null;
    } catch (Codegen.Failure f) {
      refusal = f.getMessage();
    }
    check("legacy group-level binder/rhs without kind bind refuses",
        refusal != null && refusal.contains("no admitted binding"));
  }

  /** A symlink at the sidecar path is refused without following its target. */
  private static void symlinkSidecar() throws Exception {
    Path dir = Files.createTempDirectory("framebridge-symlink");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      Path target = dir.resolve("valid-frame.json");
      Files.write(doc, CALLER_DOC);
      Files.write(target, validSidecar(CALLER_DOC).getBytes(StandardCharsets.UTF_8));
      Files.createSymbolicLink(FrameBridge.sidecarFor(doc), target.getFileName());
      String refusal = selectRefusal(doc, CALLER_DOC);
      check("symlink sidecar refuses without following target",
          refusal != null && refusal.contains("not a regular file"));
    } finally {
      deleteRecursively(dir);
    }
  }

  /** Reuse the existing fully verified pair fixture instead of copying its ops. */
  private static String validSidecar(byte[] docBytes) throws Exception {
    Field field = PlanFrame111BoundaryCheck.class.getDeclaredField("GOOD");
    field.setAccessible(true);
    String template = (String) field.get(null);
    String bound = template.replace(DOC_HASH_PLACEHOLDER, sha256(docBytes));
    if (bound.equals(template) || bound.contains(DOC_HASH_PLACEHOLDER)) {
      throw new IllegalStateException("valid pair template document hash was not rebound");
    }
    return bound;
  }

  private static String sha256(byte[] bytes) throws Codegen.Failure {
    return WorkerBridge.sha256Hex(bytes);
  }

  /** Present-but-garbage sidecars fail closed. */
  private static void garbageSidecar() throws Exception {
    Path dir = Files.createTempDirectory("framebridge-garbage");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      byte[] docBytes = "{}".getBytes(StandardCharsets.UTF_8);
      Files.write(doc, docBytes);
      Files.write(dir.resolve("mod.frame.json"),
          "not json".getBytes(StandardCharsets.UTF_8));
      String refusal = selectRefusal(doc, docBytes);
      check("garbage sidecar refuses",
          refusal != null && refusal.contains("frame sidecar"));
    } finally {
      deleteRecursively(dir);
    }
  }

  /** A directory at the sidecar path is presence, not absence: refuse. */
  private static void directorySidecar() throws Exception {
    Path dir = Files.createTempDirectory("framebridge-dir");
    try {
      Path doc = dir.resolve("mod.jstg.json");
      byte[] docBytes = "{}".getBytes(StandardCharsets.UTF_8);
      Files.write(doc, docBytes);
      Files.createDirectory(dir.resolve("mod.frame.json"));
      String refusal = selectRefusal(doc, docBytes);
      check("directory sidecar refuses",
          refusal != null && refusal.contains("frame sidecar"));
    } finally {
      deleteRecursively(dir);
    }
  }

  private static String selectRefusal(Path doc, byte[] docBytes) {
    try {
      FrameBridge.select(doc, docBytes);
    } catch (Codegen.Failure f) {
      return f.getMessage();
    }
    return null;
  }

  private static void deleteRecursively(Path dir) throws Exception {
    try (var walk = Files.walk(dir)) {
      for (Path p : walk.sorted(Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(p);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    matchesIdentity();
    sidecarNaming();
    absentSidecar();
    validSelection();
    exactSizeBoundary();
    boundedReaderConsumption();
    malformedUtf8();
    changedDocumentRefuses();
    legacyGroupRefuses();
    symlinkSidecar();
    garbageSidecar();
    directorySidecar();

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
