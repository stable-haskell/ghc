// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.prune;

import java.io.IOException;
import java.io.InputStream;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Stage-only export/apply adapter for the metadata-prune transport
 * (Goal 0029 V1 record): move compiler-recorded link metadata out of an
 * attested program JAR into a canonical EXPORT document, and stage a new
 * program JAR from a native-Haskell PLAN document. Beside the default
 * Java Pruner, never a fallback to its graph, never a default/behavior
 * change to it.
 *
 * <p>Frozen CLI: {@code export --program JAR --validated-sha256 SHA --out
 * EXPORT} and {@code apply --program JAR --validated-sha256 SHA --plan
 * PLAN --out STAGED}. Success has empty stdout/stderr (data in owned
 * files) and exit 0; closed argv, usage 2 / refusal 1 with a useful
 * diagnostic. Existing output/alias/symlink collisions are refused; no
 * final-user publication. Each invocation reads ONE bounded immutable
 * original snapshot, hashes and compares the prevalidated SHA first, and
 * derives all checks and data from that snapshot.
 *
 * <p>Structural deletion is not semantic proof: callers must run the
 * original production PrePruneValidate before use and the production
 * Linker postvalidation on STAGED output before it is usable or
 * published. Apply success never means executable qualification.
 */
public final class MetadataArchive {
  private MetadataArchive() {}

  /** Each transport file in UTF-8 bytes. */
  static final long TRANSPORT_FILE_MAX = 64L * 1024 * 1024;
  /** Each decoded canonical document in UTF-8 bytes. */
  static final long DECODED_DOC_MAX = 32L * 1024 * 1024;
  /** Decoded entry plus decoded link metadata, overflow-safe sum. */
  static final long DECODED_SUM_MAX = 64L * 1024 * 1024;
  /** Upper bound on transported link documents. */
  static final int MAX_LINKS = 4096;
  /** JSON nesting cap: inner documents parse independently, no wrapper penalty. */
  static final int JSON_DEPTH_MAX = 128;
  /** Source program JAR file size. */
  static final long SOURCE_JAR_MAX = 128L * 1024 * 1024;
  /** Archive entry count. */
  static final int MAX_ARCHIVE_ENTRIES = 65536;
  /** Any single uncompressed payload. */
  static final long MAX_PAYLOAD_BYTES = 64L * 1024 * 1024;
  /** Actual total uncompressed bytes. */
  static final long MAX_TOTAL_BYTES = 256L * 1024 * 1024;

  static final Pruner.ArchiveCaps ARCHIVE_CAPS =
      new Pruner.ArchiveCaps(MAX_ARCHIVE_ENTRIES, MAX_PAYLOAD_BYTES, MAX_TOTAL_BYTES);

  /** Inclusive upper bound of a mechanical plan count (2^64 - 1). */
  static final BigInteger COUNT_MAX = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);

  static final Pattern COUNT_SHAPE = Pattern.compile("0|[1-9][0-9]*");
  static final Pattern SHA_SHAPE = Pattern.compile("[0-9a-f]{64}");

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  static int run(String[] argv) {
    if (argv.length == 0) {
      return usage("expected export or apply");
    }
    String command = argv[0];
    Path program = null;
    Path out = null;
    Path plan = null;
    String sha = null;
    try {
      for (int i = 1; i < argv.length; i++) {
        switch (argv[i]) {
          case "--program" -> program = Path.of(argv[++i]);
          case "--validated-sha256" -> sha = argv[++i];
          case "--out" -> out = Path.of(argv[++i]);
          case "--plan" -> plan = Path.of(argv[++i]);
          default -> {
            return usage("unknown option " + argv[i]);
          }
        }
      }
    } catch (ArrayIndexOutOfBoundsException e) {
      return usage("missing option value");
    }
    boolean isExport;
    if ("export".equals(command)) {
      isExport = true;
      if (program == null || sha == null || out == null || plan != null) {
        return usage("export --program FILE --validated-sha256 HEX --out EXPORT");
      }
    } else if ("apply".equals(command)) {
      isExport = false;
      if (program == null || sha == null || out == null || plan == null) {
        return usage("apply --program FILE --validated-sha256 HEX --plan PLAN --out STAGED");
      }
    } else {
      return usage("expected export or apply");
    }
    if (!SHA_SHAPE.matcher(sha).matches()) {
      return usage("--validated-sha256 must be 64 lowercase hexadecimal characters");
    }
    try {
      if (isExport) {
        exportProgram(program, sha, out);
      } else {
        applyPlan(program, sha, plan, out);
      }
    } catch (PruneError | IOException e) {
      System.err.println("metadata-archive: refused: " + e.getMessage());
      return 1;
    }
    return 0;
  }

  private static int usage(String message) {
    System.err.println("metadata-archive: " + message);
    System.err.println("usage: MetadataArchive export --program FILE --validated-sha256 HEX --out EXPORT");
    System.err.println("usage: MetadataArchive apply --program FILE --validated-sha256 HEX --plan PLAN --out STAGED");
    return 2;
  }

  /** One bounded immutable original snapshot: every check derives from these bytes. */
  static final class Snapshot {
    final byte[] bytes;
    final String sha256;

    Snapshot(byte[] bytes, String sha256) {
      this.bytes = bytes;
      this.sha256 = sha256;
    }
  }

  static Snapshot readSnapshot(Path program, String validatedSha256) throws IOException {
    // Same input discipline as the reference Pruner: symlinks resolve to
    // an identity (not refused); the SHA binds the bytes actually read.
    if (!Files.isRegularFile(program)) {
      throw new PruneError("program JAR does not exist: " + program);
    }
    Path srcAbs;
    try {
      srcAbs = Pruner.resolveIdentity(program);
    } catch (IOException e) {
      throw new PruneError("cannot read program JAR: " + e.getMessage(), e);
    }
    long declared = Files.size(srcAbs);
    if (declared < 0 || declared > SOURCE_JAR_MAX) {
      throw new PruneError("program JAR exceeds 128 MiB");
    }
    byte[] bytes;
    try (InputStream in = Files.newInputStream(srcAbs)) {
      bytes = Pruner.readFully(in, SOURCE_JAR_MAX + 1, "program JAR");
    }
    if (bytes.length > SOURCE_JAR_MAX) {
      throw new PruneError("program JAR exceeds 128 MiB");
    }
    String actual = Pruner.sha256Hex(bytes);
    if (!actual.equals(validatedSha256)) {
      throw new PruneError("program JAR changed after production Linker validation");
    }
    return new Snapshot(bytes, actual);
  }

  static byte[] readBoundedFile(Path path, long cap, String what) throws IOException {
    if (!Files.isRegularFile(path)) {
      throw new PruneError(what + " does not exist: " + path);
    }
    Path srcAbs;
    try {
      srcAbs = Pruner.resolveIdentity(path);
    } catch (IOException e) {
      throw new PruneError("cannot read " + what + ": " + e.getMessage(), e);
    }
    long declared = Files.size(srcAbs);
    if (declared < 0 || declared > cap) {
      throw new PruneError(what + " exceeds bounded profile");
    }
    byte[] bytes;
    try (InputStream in = Files.newInputStream(srcAbs)) {
      bytes = Pruner.readFully(in, cap + 1, what);
    }
    if (bytes.length > cap) {
      throw new PruneError(what + " exceeds bounded profile");
    }
    return bytes;
  }

  /**
   * Refuse an existing output (or anything resolving onto one) before any
   * write. Parent-directory aliases are detected through identity
   * resolution, like the oracle's {@code Path.resolve()}.
   */
  static Path freshOutput(Path out, String what) throws IOException {
    if (Files.exists(out, LinkOption.NOFOLLOW_LINKS)) {
      throw new PruneError(what + " already exists: " + out);
    }
    Path dstAbs;
    try {
      dstAbs = Pruner.resolveIdentity(out);
    } catch (IOException e) {
      throw new PruneError(what + " output path is not writable: " + e.getMessage(), e);
    }
    if (Files.exists(dstAbs, LinkOption.NOFOLLOW_LINKS)) {
      throw new PruneError(what + " already exists: " + out);
    }
    Path parent = dstAbs.getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    return dstAbs;
  }

  /**
   * Write bytes to a fresh path with no partial publication and no
   * clobber: temp file in the same directory, atomic move without
   * replace, temp deleted on any failure.
   */
  static void writeFresh(byte[] rendered, Path dstAbs, String what) throws IOException {
    Path stageDir = dstAbs.getParent() != null
        ? dstAbs.getParent()
        : dstAbs.toAbsolutePath().getParent();
    Path temporary = Files.createTempFile(
        stageDir, "." + dstAbs.getFileName() + ".", ".tmp");
    try {
      Files.write(temporary, rendered);
      try {
        Files.move(temporary, dstAbs, StandardCopyOption.ATOMIC_MOVE);
      } catch (AtomicMoveNotSupportedException e) {
        throw new PruneError(what + " output move is not atomic", e);
      } catch (FileAlreadyExistsException e) {
        throw new PruneError(what + " output already exists: " + dstAbs, e);
      }
    } catch (IOException | RuntimeException e) {
      try {
        Files.deleteIfExists(temporary);
      } catch (IOException ignored) {
        // Best effort: the refusal message below is what matters.
      }
      throw e;
    }
  }

  /**
   * Byte-exact size guard: refuses over-cap sizes, never a truncated or
   * wrapped sum.
   */
  static void requireBytes(long size, long cap, String what) {
    if (size < 0 || size > cap) {
      throw new PruneError(what + " exceeds bounded profile");
    }
  }

  /**
   * String-aware JSON nesting pre-scan over raw bytes (UTF-8 structural
   * bytes never occur inside multibyte sequences): inner documents parse
   * independently at the existing depth cap, so the wrapper adds no depth
   * penalty and no unbounded recursion ever starts.
   */
  static void requireJsonDepth(byte[] raw, int maxDepth, String what) {
    boolean inString = false;
    boolean escape = false;
    int depth = 0;
    for (byte b : raw) {
      int c = b & 0xFF;
      if (inString) {
        if (escape) {
          escape = false;
        } else if (c == '\\') {
          escape = true;
        } else if (c == '"') {
          inString = false;
        }
        continue;
      }
      if (c == '"') {
        inString = true;
      } else if (c == '{' || c == '[') {
        depth++;
        if (depth > maxDepth) {
          throw new PruneError(what + ": JSON nesting exceeds " + maxDepth);
        }
      }
    }
  }

  /** Depth-guarded canonical parse of one bounded document. */
  static Object parseBounded(byte[] raw, String what) {
    requireJsonDepth(raw, JSON_DEPTH_MAX, what);
    return CanonicalJson.parseCanonical(raw, what);
  }

  @SuppressWarnings("unchecked")
  static Map<String, Object> requireDoc(Object value, String what) {
    if (!(value instanceof Map<?, ?> map)) {
      throw new PruneError(what + " must be an object");
    }
    return (Map<String, Object>) map;
  }

  static void requireKeysExact(Map<String, Object> doc, Set<String> keys, String what) {
    if (!doc.keySet().equals(keys)) {
      throw new PruneError(what + " has unsupported keys");
    }
  }

  /**
   * Move compiler-recorded link metadata out of the snapshot into a
   * canonical EXPORT document. Entry bytes travel unchanged; link payloads
   * travel in archive order as verified-canonical strings.
   */
  static void exportProgram(Path program, String validatedSha256, Path out) throws IOException {
    Snapshot snap = readSnapshot(program, validatedSha256);
    Pruner.Program parsed = Pruner.readProgram(snap.bytes, ARCHIVE_CAPS);
    byte[] entryPayload = parsed.contents.get(Pruner.ENTRY_PATH);
    if (entryPayload == null) {
      throw new PruneError("export: program JAR has no compiler-recorded entry.json");
    }
    // Canonicality proof plus the exact existing entry shape (schema JNum1,
    // io JBoolTrue, recorded :Main.main root). A schema:true spelling dies
    // here: the historical Python bool-int equivalence is rejected on this
    // transport boundary without touching the historical port or oracle.
    Map<String, Object> entryDoc = requireDoc(
        parseBounded(entryPayload, "export entry"), "export entry");
    Pruner.entryRoot(entryDoc);
    List<Object> links = new ArrayList<>();
    for (Pruner.Entry entry : parsed.order) {
      if (entry.directory || !entry.name.endsWith(".link.json")) {
        continue;
      }
      byte[] payload = parsed.contents.get(entry.name);
      if (payload == null) {
        throw new PruneError("export: missing payload for " + entry.name);
      }
      Map<String, Object> link = new LinkedHashMap<>();
      link.put("path", entry.name);
      link.put("metadata", new String(payload, StandardCharsets.UTF_8));
      links.add(link);
    }
    Map<String, Object> doc = new LinkedHashMap<>();
    doc.put("format", "ghc-jvm-metadata-prune-export");
    doc.put("version", BigInteger.ONE);
    doc.put("program_sha256", snap.sha256);
    doc.put("entry", new String(entryPayload, StandardCharsets.UTF_8));
    doc.put("links", links);
    byte[] rendered = CanonicalJson.render(doc).getBytes(StandardCharsets.UTF_8);
    requireBytes(rendered.length, TRANSPORT_FILE_MAX, "export document");
    writeFresh(rendered, freshOutput(out, "export"), "export");
  }

  /** One validated plan link: archive-ordered path plus decoded canonical bytes. */
  static final class PlanLink {
    final String path;
    final byte[] metadata;

    PlanLink(String path, byte[] metadata) {
      this.path = path;
      this.metadata = metadata;
    }
  }

  static BigInteger requireCount(Object value, String what) {
    if (!(value instanceof String s) || !COUNT_SHAPE.matcher(s).matches()) {
      throw new PruneError(what + " must be a canonical decimal count string");
    }
    BigInteger count;
    try {
      count = new BigInteger(s);
    } catch (NumberFormatException e) {
      throw new PruneError(what + " must be a canonical decimal count string");
    }
    if (count.compareTo(COUNT_MAX) > 0) {
      throw new PruneError(what + " exceeds 2^64-1");
    }
    return count;
  }

  /**
   * Stage a new program JAR from a native-Haskell PLAN document: every
   * link payload is replaced by its filtered canonical bytes, entry and
   * all other payloads travel byte-identical, archive order/method/time/
   * comments are retained through the reused writer. Stage-only: the
   * production Linker postvalidation of STAGED output stays mandatory.
   */
  static void applyPlan(Path program, String validatedSha256, Path planPath, Path out)
      throws IOException {
    Snapshot snap = readSnapshot(program, validatedSha256);
    Pruner.Program parsed = Pruner.readProgram(snap.bytes, ARCHIVE_CAPS);
    byte[] entryPayload = parsed.contents.get(Pruner.ENTRY_PATH);
    if (entryPayload == null) {
      throw new PruneError("apply: program JAR has no compiler-recorded entry.json");
    }
    Map<String, Object> entryDoc = requireDoc(
        parseBounded(entryPayload, "apply entry"), "apply entry");
    Pruner.entryRoot(entryDoc);

    byte[] planBytes = readBoundedFile(planPath, TRANSPORT_FILE_MAX, "plan document");
    Map<String, Object> plan = requireDoc(parseBounded(planBytes, "plan document"), "plan document");
    requireKeysExact(plan, Set.of("format", "version", "program_sha256", "links", "counts"),
        "plan document");
    if (!"ghc-jvm-metadata-prune-plan".equals(plan.get("format"))) {
      throw new PruneError("plan document has unsupported format");
    }
    // Numeric 1 only: a boolean true spelling dies here (BigInteger.ONE
    // never equals Boolean.TRUE), without touching any historical port.
    if (!BigInteger.ONE.equals(plan.get("version"))) {
      throw new PruneError("plan document has unsupported version");
    }
    if (!snap.sha256.equals(plan.get("program_sha256"))) {
      throw new PruneError("plan document binds a different program SHA-256");
    }
    Map<String, Object> counts = requireDoc(plan.get("counts"), "plan counts");
    requireKeysExact(counts,
        Set.of("modules", "original_bindings", "kept_bindings",
            "original_static_defs", "kept_static_defs"),
        "plan counts");
    BigInteger wantModules = requireCount(counts.get("modules"), "plan counts.modules");
    BigInteger wantOriginalBindings = requireCount(counts.get("original_bindings"),
        "plan counts.original_bindings");
    BigInteger wantKeptBindings = requireCount(counts.get("kept_bindings"),
        "plan counts.kept_bindings");
    BigInteger wantOriginalStaticDefs = requireCount(counts.get("original_static_defs"),
        "plan counts.original_static_defs");
    BigInteger wantKeptStaticDefs = requireCount(counts.get("kept_static_defs"),
        "plan counts.kept_static_defs");

    Object linksRaw = plan.get("links");
    if (!(linksRaw instanceof List<?> linksList)) {
      throw new PruneError("plan links must be an array");
    }
    if (linksList.size() > MAX_LINKS) {
      throw new PruneError("plan document exceeds 4096 links");
    }
    List<String> actualPaths = new ArrayList<>();
    for (Pruner.Entry entry : parsed.order) {
      if (!entry.directory && entry.name.endsWith(".link.json")) {
        actualPaths.add(entry.name);
      }
    }
    List<PlanLink> links = new ArrayList<>(linksList.size());
    List<String> planPaths = new ArrayList<>(linksList.size());
    Set<String> seenPaths = new HashSet<>();
    // Decoded entry plus decoded link metadata share one overflow-safe
    // 64 MiB budget; each decoded document is capped at 32 MiB first.
    requireBytes(entryPayload.length, DECODED_DOC_MAX, "decoded entry");
    long decodedSum = entryPayload.length;
    for (int i = 0; i < linksList.size(); i++) {
      Map<String, Object> link = requireDoc(linksList.get(i), "plan link " + i);
      requireKeysExact(link, Set.of("path", "metadata"), "plan link " + i);
      Object path = link.get("path");
      Object metadata = link.get("metadata");
      if (!(path instanceof String ps) || ps.isEmpty()) {
        throw new PruneError("plan link " + i + " has no path string");
      }
      if (!(metadata instanceof String ms)) {
        throw new PruneError("plan link " + i + " has no metadata string");
      }
      if (!seenPaths.add(ps)) {
        throw new PruneError("plan links duplicate path " + ps);
      }
      byte[] decoded = ms.getBytes(StandardCharsets.UTF_8);
      requireBytes(decoded.length, DECODED_DOC_MAX, "decoded plan metadata for " + ps);
      decodedSum = Pruner.addCapped(decodedSum, decoded.length, DECODED_SUM_MAX,
          "decoded plan metadata");
      planPaths.add(ps);
      links.add(new PlanLink(ps, decoded));
    }
    // Complete ordered link-path coverage: same paths, same archive order.
    if (!planPaths.equals(actualPaths)) {
      throw new PruneError("plan links do not cover the program link paths in archive order");
    }

    Map<String, byte[]> outputs = new LinkedHashMap<>(parsed.contents);
    long originalBindings = 0;
    long keptBindings = 0;
    long originalStaticDefs = 0;
    long keptStaticDefs = 0;
    for (PlanLink link : links) {
      Map<String, Object> replacement = requireDoc(
          parseBounded(link.metadata, "plan metadata for " + link.path),
          "plan metadata for " + link.path);
      Map<String, Object> original = parsed.manifests.get(parsed.moduleByLinkPath.get(link.path));
      if (original == null) {
        throw new PruneError("plan path is not a program link manifest: " + link.path);
      }
      verifyReplacement(link.path, original, replacement);
      originalBindings += Pruner.arr(original.get("bindings"), link.path + ": bindings").size();
      keptBindings += Pruner.arr(replacement.get("bindings"), link.path + ": bindings").size();
      originalStaticDefs += staticDefRows(original.get("static_defs"));
      keptStaticDefs += staticDefRows(replacement.get("static_defs"));
      outputs.put(link.path, link.metadata);
    }
    if (!BigInteger.valueOf(actualPaths.size()).equals(wantModules)
        || !BigInteger.valueOf(originalBindings).equals(wantOriginalBindings)
        || !BigInteger.valueOf(keptBindings).equals(wantKeptBindings)
        || !BigInteger.valueOf(originalStaticDefs).equals(wantOriginalStaticDefs)
        || !BigInteger.valueOf(keptStaticDefs).equals(wantKeptStaticDefs)) {
      throw new PruneError("plan counts do not match the recomputed mechanical counts");
    }
    // Entry bytes travel unchanged; every non-link payload is untouched, so
    // only the filtered link payloads differ in the staged outputs.
    if (!java.util.Arrays.equals(outputs.get(Pruner.ENTRY_PATH), entryPayload)) {
      throw new PruneError("apply: entry payload changed");
    }
    stageJar(out, parsed, outputs);
  }

  /**
   * Mechanical static-definition tally: array rows enumerate, anything
   * else (absent or non-array) contributes 0 — rows cannot be enumerated
   * there, and the verbatim-preservation rule keeps such payloads
   * byte-identical, so the tally stays well-defined. The native planner
   * mirrors this rule.
   */
  static int staticDefRows(Object staticDefs) {
    if (staticDefs instanceof List<?> rows) {
      return rows.size();
    }
    return 0;
  }

  /**
   * Mechanical replacement check: every field except {@code bindings} and
   * {@code static_defs} is preserved byte-for-byte (opaque values
   * included); non-array {@code static_defs} is preserved verbatim; array
   * {@code bindings} and {@code static_defs} admit ONLY ordered-subsequence
   * deletion, and an unkeyable original row may never be skipped
   * (multiplicity and order included). Inserted, changed, or reordered
   * rows refuse.
   */
  static void verifyReplacement(
      String path, Map<String, Object> original, Map<String, Object> replacement) {
    for (Map.Entry<String, Object> field : original.entrySet()) {
      String key = field.getKey();
      if ("bindings".equals(key) || "static_defs".equals(key)) {
        continue;
      }
      if (!replacement.containsKey(key) || !Objects.equals(replacement.get(key), field.getValue())) {
        throw new PruneError("plan changes field " + key + " of " + path);
      }
    }
    for (String key : replacement.keySet()) {
      if (!original.containsKey(key)) {
        throw new PruneError("plan inserts field " + key + " of " + path);
      }
    }
    requireSubsequence(Pruner.arr(original.get("bindings"), path + ": bindings"),
        Pruner.arr(replacement.get("bindings"), path + ": bindings"), path, "bindings");
    Object originalDefs = original.get("static_defs");
    Object replacementDefs = replacement.get("static_defs");
    if (originalDefs instanceof List<?> && replacementDefs instanceof List<?>) {
      requireSubsequence((List<?>) originalDefs, (List<?>) replacementDefs, path, "static_defs");
    } else if (!Objects.equals(originalDefs, replacementDefs)) {
      throw new PruneError("plan changes non-array static_defs of " + path);
    }
  }

  /**
   * Ordered-subsequence deletion with multiplicity: every replacement row
   * must equal (canonical render) the next unmatched original row, and an
   * original row may be skipped only when it carries a usable identity
   * key. Unkeyable rows — no {@code id} or an unrenderable one — are
   * preserved by position, exactly like the production prepass leaves
   * malformed unreachable records alone.
   */
  static void requireSubsequence(
      List<?> original, List<?> replacement, String path, String field) {
    int cursor = 0;
    for (Object kept : replacement) {
      String want = CanonicalJson.render(kept);
      boolean matched = false;
      while (cursor < original.size()) {
        Object candidate = original.get(cursor);
        cursor++;
        if (CanonicalJson.render(candidate).equals(want)) {
          matched = true;
          break;
        }
        if (!isKeyableRow(candidate)) {
          throw new PruneError(
              "plan drops an unkeyable " + field + " row of " + path);
        }
      }
      if (!matched) {
        throw new PruneError("plan inserts or reorders " + field + " rows of " + path);
      }
    }
    while (cursor < original.size()) {
      if (!isKeyableRow(original.get(cursor))) {
        throw new PruneError("plan drops an unkeyable " + field + " row of " + path);
      }
      cursor++;
    }
  }

  static boolean isKeyableRow(Object row) {
    if (!(row instanceof Map<?, ?> map) || !map.containsKey("id")) {
      return false;
    }
    try {
      CanonicalJson.identityKey(map.get("id"), "static row");
      return true;
    } catch (PruneError e) {
      return false;
    }
  }

  /**
   * Write the staged JAR through the reused writer: original entry order,
   * per-entry method/time/comment, archive comment, and a re-read
   * verification. Temp file plus atomic no-clobber move, like any fresh
   * output of this tool.
   */
  static void stageJar(Path out, Pruner.Program parsed, Map<String, byte[]> outputs)
      throws IOException {
    Path dstAbs = freshOutput(out, "staged");
    Path stageDir = dstAbs.getParent() != null
        ? dstAbs.getParent()
        : dstAbs.toAbsolutePath().getParent();
    Path temporary = Files.createTempFile(
        stageDir, "." + dstAbs.getFileName() + ".", ".tmp");
    try {
      Pruner.writeJar(temporary, parsed.order, outputs, parsed.archiveComment);
      Pruner.verifyJar(temporary, parsed.order, outputs, parsed.archiveComment);
      try {
        Files.move(temporary, dstAbs, StandardCopyOption.ATOMIC_MOVE);
      } catch (AtomicMoveNotSupportedException e) {
        throw new PruneError("staged output move is not atomic", e);
      } catch (FileAlreadyExistsException e) {
        throw new PruneError("staged output already exists: " + dstAbs, e);
      }
    } catch (IOException | RuntimeException e) {
      try {
        Files.deleteIfExists(temporary);
      } catch (IOException ignored) {
        // Best effort: the refusal message below is what matters.
      }
      throw e;
    }
  }
}
