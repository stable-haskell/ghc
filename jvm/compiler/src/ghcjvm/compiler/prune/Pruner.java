// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.prune;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.attribute.PosixFilePermissions;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.zip.CRC32;
import java.util.zip.ZipEntry;
import java.util.zip.ZipException;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/**
 * Port of {@code scripts/prune_executable_metadata.py}: prune unreachable link
 * bindings from one fixed-entry executable program JAR.
 *
 * <p>Frozen interface (DRIVER-SCOPE-ADOPTED 2026-10-17): the Pruner consumes an
 * attested immutable original snapshot plus its SHA-256 and returns a staged
 * artifact only; atomic publish stays Driver-owned. The caller must first
 * validate the ORIGINAL, unpruned program with the production RTS Linker (see
 * {@code ghcjvm.rts.PrePruneValidate}) and pass that step's SHA-256 via
 * {@code --validated-sha256}. The bytes are read exactly once into a private
 * snapshot; the SHA check and the transform both derive from those same bytes,
 * so the attestation can never bind bytes different from those validated.
 *
 * <p>Preserved from the oracle: fixed entry/flush roots, reference-plus-static
 * closure (defining-module last-match static definitions, addr-kind bindings,
 * constructor tables retained in full), duplicate and unsafe-ZIP refusals,
 * opaque unreachable static records, and filtering of ONLY
 * {@code bindings}/{@code static_defs} payloads with every other payload kept
 * byte-identical. Full-export libraries (no compiler-recorded fixed entry) are
 * refused unchanged. The Python transform and its tests are the independent
 * parity oracle; this port must not weaken any refusal it performs.
 *
 * <p>Scope is size/startup measurement only (metadata-only repack precedent:
 * 9.27% on Hello). No startup-speedup claim, no blind dependency removal.
 *
 * <p>CLI contract mirrors the oracle: {@code --program FILE --out STAGED
 * --validated-sha256 HEX}. Exit 0 prints one sorted-key JSON stats line;
 * transform refusals print {@code metadata-prune: refused: ...} on stderr with
 * exit 1; usage errors exit 2. Point {@code --out} at a driver-owned staged
 * path, never at the final artifact.
 */
public final class Pruner {
  private Pruner() {}

  /** Compiler-recorded executable entry resource. */
  public static final String ENTRY_PATH = "META-INF/ghcjvm/entry.json";

  private static final String FLUSH_MODULE = "GHC.Internal.TopHandler";
  private static final String FLUSH_NAME = "flushStdHandles";

  /**
   * Bounded archive-allocation profile. The default prune path uses
   * {@link #UNBOUNDED} (historical behavior, bit-for-bit); new bounded
   * routes pass explicit caps. Same-class seam for the metadata-archive
   * transport (Goal 0029 V1 record).
   */
  static final class ArchiveCaps {
    final int maxEntries;
    final long maxPayloadBytes;
    final long maxTotalBytes;

    ArchiveCaps(int maxEntries, long maxPayloadBytes, long maxTotalBytes) {
      this.maxEntries = maxEntries;
      this.maxPayloadBytes = maxPayloadBytes;
      this.maxTotalBytes = maxTotalBytes;
    }
  }

  /** Unbounded profile: preserves the historical default path exactly. */
  static final ArchiveCaps UNBOUNDED =
      new ArchiveCaps(Integer.MAX_VALUE, Long.MAX_VALUE, Long.MAX_VALUE);

  /** Binding record: defining manifest module plus its parsed binding object. */
  static final class Binding {
    final String module;
    final Map<String, Object> body;

    Binding(String module, Map<String, Object> body) {
      this.module = module;
      this.body = body;
    }
  }

  /** One ZIP entry's preserved layout plus its (possibly filtered) payload. */
  static final class Entry {
    final String name;
    final int method;
    final long time;
    final String comment;
    final boolean directory;

    Entry(String name, int method, long time, String comment, boolean directory) {
      this.name = name;
      this.method = method;
      this.time = time;
      this.comment = comment;
      this.directory = directory;
    }
  }

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  static int run(String[] argv) {
    Path program = null;
    Path out = null;
    String sha = null;
    try {
      for (int i = 0; i < argv.length; i++) {
        switch (argv[i]) {
          case "--program" -> program = Path.of(argv[++i]);
          case "--out" -> out = Path.of(argv[++i]);
          case "--validated-sha256" -> sha = argv[++i];
          default -> {
            return usage("unknown option " + argv[i]);
          }
        }
      }
    } catch (ArrayIndexOutOfBoundsException e) {
      return usage("missing option value");
    }
    if (program == null || out == null || sha == null) {
      return usage("--program, --out, and --validated-sha256 are required");
    }
    if (!sha.matches("[0-9a-f]{64}")) {
      return usage("--validated-sha256 must be 64 lowercase hexadecimal characters");
    }
    if (!Files.isRegularFile(program)) {
      return usage("program JAR does not exist: " + program);
    }
    Map<String, Object> result;
    try {
      result = pruneProgramJar(program, out, sha);
    } catch (PruneError | IOException e) {
      // ZipException rides along as an IOException.
      System.err.println("metadata-prune: refused: " + e.getMessage());
      return 1;
    }
    Map<String, Object> report = new TreeMap<>(CanonicalJson.CODE_POINT_ORDER);
    report.putAll(result);
    report.put("out", out.toAbsolutePath().toString());
    System.out.println(CanonicalJson.render(report));
    return 0;
  }

  private static int usage(String message) {
    System.err.println("metadata-prune: " + message);
    System.err.println("usage: Pruner --program FILE --out STAGED --validated-sha256 HEX");
    return 2;
  }

  /**
   * Filter unreachable bindings/static definitions from {@code source} (read
   * once into a private snapshot bound to {@code validatedSha256}) and write
   * the same-payload executable JAR to the staged {@code destination}.
   */
  public static Map<String, Object> pruneProgramJar(
      Path source, Path destination, String validatedSha256) throws IOException {
    // Alias-safe identity: resolve source-file and parent-dir symlinks before
    // the same-file guard (mirrors the oracle's Path.resolve()) and use the
    // resolved identity for the whole operation, so a source-alias or
    // parent-alias destination that would overwrite the attested original is
    // refused with the original left byte-unchanged.
    Path srcAbs;
    try {
      srcAbs = resolveIdentity(source);
    } catch (IOException e) {
      throw new PruneError("cannot read program JAR: " + e.getMessage(), e);
    }
    Path dstAbs = resolveIdentity(destination);
    if (srcAbs.equals(dstAbs)) {
      throw new PruneError("source and destination must be different paths");
    }
    if (!validatedSha256.matches("[0-9a-f]{64}")) {
      throw new PruneError("validated_sha256 must be 64 lowercase hexadecimal characters");
    }
    byte[] snapshot;
    try {
      snapshot = Files.readAllBytes(srcAbs);
    } catch (IOException e) {
      throw new PruneError("cannot read program JAR: " + e.getMessage(), e);
    }
    String actualSha = sha256Hex(snapshot);
    if (!actualSha.equals(validatedSha256)) {
      throw new PruneError("program JAR changed after production Linker validation");
    }
    Program program = readProgram(snapshot);
    // D-181: the same allowUserFfi condition the production Linker uses;
    // an embedded native library forces the flag on at launch time.
    boolean includeUserFfiRoots = Boolean.getBoolean("ghcjvm.allowUserFfi")
        || hasEmbeddedNativeLibrary(program.contents);
    Set<String> roots =
        roots(program.rootKey, program.entryDoc, program.bindings, includeUserFfiRoots);
    Set<String> reached =
        reachable(roots, program.manifests, program.bindings, program.constructorKeys);

    Map<String, byte[]> outputs = new LinkedHashMap<>(program.contents);
    int originalBindings = 0;
    int keptBindings = 0;
    int originalStaticDefs = 0;
    int keptStaticDefs = 0;
    for (String name : program.contents.keySet()) {
      if (!name.endsWith(".link.json")) {
        continue;
      }
      Map<String, Object> doc = program.manifests.get(program.moduleByLinkPath.get(name));
      List<Object> bindings = arr(doc.get("bindings"), name + ": bindings");
      originalBindings += bindings.size();
      List<Object> kept = new ArrayList<>(bindings.size());
      for (Object binding : bindings) {
        if (!(binding instanceof Map<?, ?> bm)) {
          throw new PruneError(name + ": binding must be an object");
        }
        if (reached.contains(CanonicalJson.identityKey(bm.get("id"), name))) {
          kept.add(binding);
        }
      }
      doc.put("bindings", kept);
      Object staticDefs = doc.get("static_defs");
      if (staticDefs instanceof List<?> rows) {
        originalStaticDefs += rows.size();
        // Keep rows whose identity cannot be safely keyed. The production
        // Linker owns validation for unreachable definitions.
        List<Object> keptDefs = new ArrayList<>(rows.size());
        for (Object definition : rows) {
          if (!(definition instanceof Map<?, ?> dm)) {
            keptDefs.add(definition);
            continue;
          }
          String key;
          try {
            key = CanonicalJson.identityKey(dm.get("id"), name);
          } catch (PruneError e) {
            keptDefs.add(definition);
            continue;
          }
          if (reached.contains(key)) {
            keptDefs.add(definition);
          }
        }
        doc.put("static_defs", keptDefs);
      }
      keptBindings += kept.size();
      Object after = doc.get("static_defs");
      if (after instanceof List<?> rows) {
        keptStaticDefs += rows.size();
      }
      outputs.put(name, CanonicalJson.render(doc).getBytes(StandardCharsets.UTF_8));
    }

    Path parent = dstAbs.getParent();
    if (parent != null) {
      Files.createDirectories(parent);
    }
    Path stageDir = parent != null ? parent : dstAbs.toAbsolutePath().getParent();
    Path temporary = Files.createTempFile(
        stageDir, "." + dstAbs.getFileName() + ".", ".tmp");
    try {
      writeJar(temporary, program.order, outputs, program.archiveComment);
      verifyJar(temporary, program.order, outputs, program.archiveComment);
      Files.move(temporary, dstAbs, StandardCopyOption.REPLACE_EXISTING);
    } catch (IOException | RuntimeException e) {
      try {
        Files.deleteIfExists(temporary);
      } catch (IOException ignored) {
        // Best effort: the refusal message below is what matters.
      }
      throw e;
    }
    long prunedBytes = Files.size(dstAbs);

    Map<String, Object> stats = new LinkedHashMap<>();
    stats.put("modules", BigInteger.valueOf(program.manifests.size()));
    stats.put("original_bindings", BigInteger.valueOf(originalBindings));
    stats.put("kept_bindings", BigInteger.valueOf(keptBindings));
    stats.put("original_static_defs", BigInteger.valueOf(originalStaticDefs));
    stats.put("kept_static_defs", BigInteger.valueOf(keptStaticDefs));
    stats.put("program_sha256", actualSha);
    stats.put("original_bytes", BigInteger.valueOf(snapshot.length));
    stats.put("pruned_bytes", BigInteger.valueOf(prunedBytes));
    return stats;
  }

  /**
   * Resolve a path's canonical identity, following file and parent-directory
   * symlinks like the oracle's {@code Path.resolve()}. Existing paths resolve
   * fully; for not-yet-existing outputs the nearest existing ancestor is
   * resolved and the remainder is appended, so parent-dir aliases are still
   * detected before the same-file guard.
   */
  static Path resolveIdentity(Path path) throws IOException {
    try {
      return path.toRealPath();
    } catch (IOException e) {
      if (Files.exists(path, LinkOption.NOFOLLOW_LINKS)) {
        throw e;
      }
      Path abs = path.toAbsolutePath().normalize();
      Path existing = abs.getParent();
      while (existing != null && !Files.exists(existing, LinkOption.NOFOLLOW_LINKS)) {
        existing = existing.getParent();
      }
      if (existing == null) {
        return abs;
      }
      return existing.toRealPath().resolve(existing.relativize(abs)).normalize();
    }
  }

  /**
   * Read the immutable snapshot through a private temp file (best-effort 0600
   * where POSIX applies, always deleted afterwards), mirroring the
   * {@code ghcjvm.rts.PrePruneValidate} snapshot discipline: validation and
   * the attested SHA both derive from the same bytes the caller snapshotted.
   */
  static Program readProgram(byte[] snapshot) throws IOException {
    return readProgram(snapshot, UNBOUNDED);
  }

  static Program readProgram(byte[] snapshot, ArchiveCaps caps) throws IOException {
    Path tmp = null;
    try {
      tmp = Files.createTempFile("ghcjvm-prune-", ".jar");
      try {
        Files.setPosixFilePermissions(tmp, PosixFilePermissions.fromString("rw-------"));
      } catch (UnsupportedOperationException | IOException | SecurityException ignored) {
        // Best effort on non-POSIX filesystems.
      }
      Files.write(tmp, snapshot);
      return readArchive(tmp, caps);
    } finally {
      if (tmp != null) {
        try {
          Files.deleteIfExists(tmp);
        } catch (IOException e) {
          System.err.println("ghc-jvm: warning: cannot delete prune temp file: " + e.getMessage());
        }
      }
    }
  }

  private static Program readArchive(Path tmp) throws IOException {
    return readArchive(tmp, UNBOUNDED);
  }

  static Program readArchive(Path tmp, ArchiveCaps caps) throws IOException {
    List<Entry> order = new ArrayList<>();
    Map<String, byte[]> contents = new LinkedHashMap<>();
    String archiveComment;
    try (ZipFile archive = new ZipFile(tmp.toFile())) {
      List<String> names = new ArrayList<>();
      Enumeration<? extends ZipEntry> entries = archive.entries();
      while (entries.hasMoreElements()) {
        requireEntryBudget(names.size(), caps);
        names.add(entries.nextElement().getName());
      }
      if (new HashSet<>(names).size() != names.size()) {
        throw new PruneError("program JAR has duplicate ZIP entry names");
      }
      for (String name : names) {
        safeName(name);
      }
      long totalUncompressed = 0;
      entries = archive.entries();
      while (entries.hasMoreElements()) {
        ZipEntry info = entries.nextElement();
        order.add(new Entry(info.getName(), info.getMethod(), info.getTime(),
            info.getComment(), info.isDirectory()));
        // Declared sizes refuse early in the safe direction only; the
        // accounted bytes below are authoritative (declared sizes alone
        // are never trusted).
        if (!info.isDirectory() && info.getSize() != -1
            && (info.getSize() > caps.maxPayloadBytes
                || info.getSize() > caps.maxTotalBytes - totalUncompressed)) {
          throw new PruneError("program JAR payload exceeds bounded profile: " + info.getName());
        }
        // Per-entry integrity, mirroring the oracle's archive.testzip(): the
        // JDK's ZipFile does not itself verify stored CRCs, so check the CRC32
        // AND the uncompressed size of EVERY original entry — directories
        // included, STORED and DEFLATED alike — before any transform. A
        // bad-CRC unused payload refuses here, before any output is written.
        byte[] payload;
        if (info.isDirectory()) {
          payload = new byte[0];
        } else {
          // Bounded read against the tighter of the per-entry cap and the
          // remaining total budget, plus one probe byte: declared sizes are
          // never trusted, so actual bytes are metered as they stream. The
          // probe detects a spill past an exactly-consumed budget while the
          // allocation never passes budget+1. Fully unbounded profiles keep
          // the old behavior exactly.
          long remaining = caps.maxTotalBytes - totalUncompressed;
          long budget = Math.min(caps.maxPayloadBytes, remaining);
          long probe = budget == Long.MAX_VALUE ? budget : budget + 1;
          try (InputStream in = archive.getInputStream(info)) {
            payload = readFully(in, probe, info.getName());
          } catch (ZipException e) {
            throw new PruneError("corrupt ZIP payload: " + info.getName(), e);
          }
          if (payload.length > budget) {
            throw new PruneError(
                "program JAR payload exceeds bounded profile: " + info.getName());
          }
          totalUncompressed = addCapped(
              totalUncompressed, payload.length, caps.maxTotalBytes, info.getName());
        }
        CRC32 crc = new CRC32();
        crc.update(payload);
        if (info.getCrc() != -1 && crc.getValue() != info.getCrc()) {
          throw new PruneError("corrupt ZIP payload: " + info.getName());
        }
        if (info.getSize() != -1 && payload.length != info.getSize()) {
          throw new PruneError("corrupt ZIP payload: " + info.getName());
        }
        if (!info.isDirectory()) {
          contents.put(info.getName(), payload);
        }
      }
      archiveComment = archive.getComment();
    } catch (ZipException e) {
      throw new PruneError("cannot read program JAR: " + e.getMessage(), e);
    }

    if (!contents.containsKey(ENTRY_PATH)) {
      throw new PruneError("program JAR has no compiler-recorded entry.json");
    }
    Object entryRaw = CanonicalJson.parseCanonical(contents.get(ENTRY_PATH), ENTRY_PATH);
    if (!(entryRaw instanceof Map<?, ?> entryMap)) {
      throw new PruneError(ENTRY_PATH + ": unsupported executable-entry record");
    }
    @SuppressWarnings("unchecked")
    Map<String, Object> entryDoc = (Map<String, Object>) entryMap;
    String rootKey = entryRoot(entryDoc);

    Map<String, Map<String, Object>> manifests = new LinkedHashMap<>();
    Map<String, Binding> bindings = new LinkedHashMap<>();
    Map<String, String> moduleByLinkPath = new LinkedHashMap<>();
    Set<String> constructorKeys = new HashSet<>();
    for (Map.Entry<String, byte[]> payload : contents.entrySet()) {
      String name = payload.getKey();
      if (!name.endsWith(".link.json")) {
        continue;
      }
      Object docRaw = CanonicalJson.parseCanonical(payload.getValue(), name);
      if (!(docRaw instanceof Map<?, ?>)) {
        throw new PruneError(name + ": link manifest must be an object");
      }
      @SuppressWarnings("unchecked")
      Map<String, Object> doc = (Map<String, Object>) docRaw;
      Object module = doc.get("module");
      if (!(module instanceof String ms) || ms.isEmpty()) {
        throw new PruneError(name + ": missing module name");
      }
      if (manifests.containsKey(ms)) {
        throw new PruneError(name + ": duplicate manifest for module " + ms);
      }
      if (!"ghc-jvm-link".equals(doc.get("format"))
          || !BigInteger.valueOf(2).equals(doc.get("version"))) {
        throw new PruneError(name + ": expected ghc-jvm-link version 2");
      }
      if (!(doc.get("rts_abi") instanceof String abi) || abi.isEmpty()) {
        throw new PruneError(name + ": missing RTS ABI");
      }
      // Mirror only fields the Linker constructor validates globally. Class
      // bytes, import slots, and static plans are validated when reachable by
      // the production Linker; this transform must not reject additional
      // otherwise-valid unreachable records.
      Object bindingsRaw = doc.get("bindings");
      Object constructorsRaw = doc.get("constructors");
      if (!(bindingsRaw instanceof List<?>)) {
        throw new PruneError(name + ": bindings must be an array");
      }
      if (!(constructorsRaw instanceof List<?>)) {
        throw new PruneError(name + ": constructors must be an array");
      }
      List<?> constructors = (List<?>) constructorsRaw;
      for (int i = 0; i < constructors.size(); i++) {
        Object constructor = constructors.get(i);
        if (!(constructor instanceof Map<?, ?> cm)) {
          throw new PruneError(name + ": constructor " + i + " must be an object");
        }
        constructorKeys.add(
            CanonicalJson.identityKey(cm.get("id"), name + ": constructor " + i));
      }
      manifests.put(ms, doc);
      moduleByLinkPath.put(name, ms);
      List<?> bindingList = (List<?>) bindingsRaw;
      for (int i = 0; i < bindingList.size(); i++) {
        Object binding = bindingList.get(i);
        if (!(binding instanceof Map<?, ?> bm)) {
          throw new PruneError(name + ": binding " + i + " must be an object");
        }
        @SuppressWarnings("unchecked")
        Map<String, Object> body = (Map<String, Object>) bm;
        String key = CanonicalJson.identityKey(body.get("id"), name + ": binding " + i);
        if (bindings.containsKey(key)) {
          throw new PruneError(name + ": duplicate binding identity " + key);
        }
        bindings.put(key, new Binding(ms, body));
      }
    }
    if (manifests.isEmpty()) {
      throw new PruneError("program JAR contains no link manifests");
    }
    return new Program(order, contents, manifests, bindings, rootKey,
        moduleByLinkPath, constructorKeys, entryDoc, archiveComment);
  }

  private static void safeName(String name) {
    if (name.isEmpty() || name.startsWith("/") || name.contains("\\")) {
      throw new PruneError("unsafe ZIP entry name '" + name + "'");
    }
    String stripped = name;
    while (stripped.endsWith("/")) {
      stripped = stripped.substring(0, stripped.length() - 1);
    }
    for (String part : stripped.split("/", -1)) {
      if (part.isEmpty() || part.equals(".") || part.equals("..")) {
        throw new PruneError("unsafe ZIP entry name '" + name + "'");
      }
    }
  }

  private static byte[] readFully(InputStream in) throws IOException {
    return readFully(in, Long.MAX_VALUE, "payload");
  }

  static byte[] readFully(InputStream in, long budget, String what) throws IOException {
    ByteArrayOutputStream out = new ByteArrayOutputStream();
    byte[] buffer = new byte[8192];
    long total = 0;
    int n;
    while ((n = in.read(buffer)) >= 0) {
      if (n > budget - total) {
        throw new PruneError(what + " exceeds bounded allocation profile");
      }
      out.write(buffer, 0, n);
      total += n;
    }
    return out.toByteArray();
  }

  /**
   * Overflow-safe capped addition for byte accounting: refuses instead of
   * wrapping, so cap checks precede allocation and never accept a
   * truncated sum.
   */
  static long addCapped(long total, long addend, long cap, String what) {
    if (total < 0 || addend < 0 || total > cap || addend > cap || addend > cap - total) {
      throw new PruneError(what + " exceeds bounded allocation profile");
    }
    return total + addend;
  }

  /**
   * Archive-entry budget enforced DURING enumeration, before the (size+1)-th
   * name is collected: the over-cap entry is refused instead of accumulating
   * every name first. Unbounded profiles never fire (an int size is always
   * below {@code Integer.MAX_VALUE}).
   */
  static void requireEntryBudget(int size, ArchiveCaps caps) {
    if (size >= caps.maxEntries) {
      throw new PruneError(
          "program JAR exceeds " + caps.maxEntries + " archive entries");
    }
  }

  /**
   * Fixed executable entry: exact record keys, schema 1, IO, and the recorded
   * unnumbered {@code :Main.main} root identity. Anything else (including a
   * library archive) is refused, so full-export libraries pass through
   * unchanged by never entering this tool.
   */
  static String entryRoot(Map<String, Object> entryDoc) {
    Set<String> keys = entryDoc.keySet();
    if (!keys.equals(Set.of("declaring_module", "entry", "io", "schema"))) {
      throw new PruneError(ENTRY_PATH + ": unsupported executable-entry record");
    }
    if (!BigInteger.valueOf(1).equals(entryDoc.get("schema"))
        || !Boolean.TRUE.equals(entryDoc.get("io"))) {
      throw new PruneError(ENTRY_PATH + ": expected schema 1 IO executable entry");
    }
    Object declaring = entryDoc.get("declaring_module");
    Object ident = entryDoc.get("entry");
    if (!(declaring instanceof String ds) || ds.isEmpty() || !(ident instanceof Map<?, ?>)) {
      throw new PruneError(ENTRY_PATH + ": missing declaring module or root identity");
    }
    Map<String, Object> expected = new LinkedHashMap<>();
    expected.put("entity", "binding");
    expected.put("module", ":Main");
    expected.put("name", "main");
    expected.put("ns", "v");
    expected.put("unit", "main");
    if (!ident.equals(expected)) {
      throw new PruneError(
          ENTRY_PATH + ": only the recorded unnumbered :Main.main root is supported");
    }
    return CanonicalJson.identityKey(ident, "entry root");
  }

  /**
   * RTS exception CAF identities the production Linker reaches under
   * {@code ghcjvm.allowUserFfi} (D-181: mirrors
   * {@code Linker.RTS_EXCEPTION_CAFS}; a missing binding is skipped,
   * exactly like the linker's extra-root walk).
   */
  private static final String[][] RTS_EXCEPTION_CAF_IDENTITIES = {
    {"GHC.Internal.Exception.Type", "underflowException"},
    {"GHC.Internal.Exception.Type", "overflowException"},
    {"GHC.Internal.Exception.Type", "divZeroException"},
    {"GHC.Internal.Control.Exception.Base", "nonTermination"},
    {"GHC.Internal.IO.Exception", "stackOverflow"},
    {"GHC.Internal.IO.Exception", "heapOverflow"},
    {"GHC.Internal.IO.Exception", "allocationLimitExceeded"},
    {"GHC.Internal.IO.Exception", "blockedIndefinitelyOnMVar"},
    {"GHC.Internal.IO.Exception", "blockedIndefinitelyOnSTM"},
  };

  /** Foreign-export table prefix the production Linker reaches under {@code allowUserFfi}. */
  private static final String FSTABLE_EXPORT_PREFIX = "$fstableZC";

  /**
   * Fixed roots: the recorded entry, the optional flush root, and (D-181)
   * the linker's extra exception roots when user FFI is enabled: the RTS
   * exception CAF identities above plus non-{@code base} {@code
   * $fstableZC} exports, each only when present in the jar's manifests.
   */
  private static Set<String> roots(
      String entryRoot, Map<String, Object> entryDoc, Map<String, Binding> bindings,
      boolean includeUserFfiRoots) {
    Binding root = bindings.get(entryRoot);
    if (root == null) {
      throw new PruneError("recorded entry root is absent from the link manifests");
    }
    if (!root.module.equals(entryDoc.get("declaring_module"))) {
      throw new PruneError("recorded entry root is not declared by entry.json's declaring module");
    }
    Set<String> result = new HashSet<>();
    result.add(entryRoot);
    List<String> flushMatches = new ArrayList<>();
    for (Map.Entry<String, Binding> item : bindings.entrySet()) {
      Binding binding = item.getValue();
      Object id = binding.body.get("id");
      if (FLUSH_MODULE.equals(binding.module)
          && id instanceof Map<?, ?> im
          && FLUSH_MODULE.equals(im.get("module"))
          && FLUSH_NAME.equals(im.get("name"))
          && !im.containsKey("ord")) {
        flushMatches.add(item.getKey());
      }
    }
    if (flushMatches.size() > 1) {
      throw new PruneError("ambiguous GHC.Internal.TopHandler.flushStdHandles root");
    }
    result.addAll(flushMatches);
    if (includeUserFfiRoots) {
      addExtraExceptionRoots(result, bindings);
    }
    return result;
  }

  /**
   * D-181: adds the same RTS exception CAF identities and non-{@code
   * base} {@code $fstableZC} exports the production Linker's {@code
   * reachExtraExceptionRoots} reaches under {@code allowUserFfi}.
   * Bindings absent from the jar's manifests are skipped, like the
   * linker's own extra-root walk.
   */
  private static void addExtraExceptionRoots(
      Set<String> result, Map<String, Binding> bindings) {
    for (Map.Entry<String, Binding> item : bindings.entrySet()) {
      Binding binding = item.getValue();
      if (!(binding.body.get("id") instanceof Map<?, ?> id)) {
        continue;
      }
      Object kind = binding.body.get("kind");
      boolean isCaf = "caf".equals(kind);
      if (!isCaf && !"function".equals(kind)) {
        continue;
      }
      if (id.containsKey("ord")) {
        continue;
      }
      if (!(id.get("module") instanceof String module)
          || !(id.get("name") instanceof String name)) {
        continue;
      }
      if (isCaf && binding.module.equals(module) && isRtsExceptionCaf(module, name)) {
        result.add(item.getKey());
        continue;
      }
      if (name.startsWith(FSTABLE_EXPORT_PREFIX) && isNonBaseUnit(id.get("unit"))) {
        result.add(item.getKey());
      }
    }
  }

  private static boolean isRtsExceptionCaf(String module, String name) {
    for (String[] pair : RTS_EXCEPTION_CAF_IDENTITIES) {
      if (pair[0].equals(module) && pair[1].equals(name)) {
        return true;
      }
    }
    return false;
  }

  /** D-084 rule the linker uses: only the exact or versioned {@code base} unit is skipped. */
  private static boolean isNonBaseUnit(Object unit) {
    String text = String.valueOf(unit);
    return !"ghc-internal".equals(text) && !"base".equals(text) && !text.startsWith("base-");
  }

  /**
   * D-181: a jar carrying an embedded native library runs with {@code
   * ghcjvm.allowUserFfi} forced on ({@code Main.readArchive}), so the
   * production Linker will reach the extra exception roots even when
   * the pruning JVM was not started with the flag.
   */
  private static boolean hasEmbeddedNativeLibrary(Map<String, byte[]> contents) {
    for (String name : contents.keySet()) {
      if (name.startsWith("META-INF/native/lib")) {
        return true;
      }
    }
    return false;
  }

  /**
   * Reference-plus-static closure from the roots. Static definitions resolve
   * in the defining module with last-match wins (Linker.firstVisit); malformed
   * unreachable static rows are left for the production prepass. Constructor
   * tables are deliberately retained in full.
   */
  private static Set<String> reachable(
      Set<String> roots, Map<String, Map<String, Object>> manifests,
      Map<String, Binding> bindings, Set<String> constructorKeys) {
    Map<String, Map<String, Map<String, Object>>> staticDefs = new HashMap<>();
    for (Map.Entry<String, Map<String, Object>> manifest : manifests.entrySet()) {
      Map<String, Map<String, Object>> defs = new LinkedHashMap<>();
      Object rows = manifest.getValue().get("static_defs");
      if (rows instanceof List<?> list) {
        for (Object definition : list) {
          if (definition instanceof Map<?, ?> dm && dm.containsKey("id")) {
            try {
              @SuppressWarnings("unchecked")
              Map<String, Object> body = (Map<String, Object>) dm;
              defs.put(CanonicalJson.identityKey(dm.get("id"),
                  manifest.getKey() + ": static definition"), body);
            } catch (PruneError ignored) {
              // The canonical production prepass owns malformed
              // identities. Leave malformed unreachable records alone.
            }
          }
        }
      }
      staticDefs.put(manifest.getKey(), defs);
    }

    Set<String> reached = new HashSet<>();
    Deque<String> work = new ArrayDeque<>(roots);
    while (!work.isEmpty()) {
      String key = work.removeLast();
      if (reached.contains(key)) {
        continue;
      }
      Binding item = bindings.get(key);
      if (item == null) {
        throw new PruneError("reachable binding is missing: " + key);
      }
      boolean isAddr = "addr".equals(item.body.get("kind"));
      Object refs = item.body.get("refs");
      if (isAddr) {
        // A static addr argument needs the addr binding itself. It may
        // omit refs; when refs are present as a list, preserve their
        // normal Linker reachability dependencies too.
        reached.add(key);
        if (!(refs instanceof List<?>)) {
          continue;
        }
      } else if (!(refs instanceof List<?>)) {
        throw new PruneError("reachable binding " + key + " has no refs array");
      } else {
        reached.add(key);
      }
      for (Object ref : (List<?>) refs) {
        if (!(ref instanceof Map<?, ?> rm)) {
          throw new PruneError("binding " + key + " has a non-object reference");
        }
        Object entity = rm.get("entity");
        if ("binding".equals(entity)) {
          work.addLast(CanonicalJson.identityKey(ref, "reference from " + key));
        } else if ("constructor".equals(entity)) {
          String constructorKey =
              CanonicalJson.identityKey(ref, "constructor reference from " + key);
          if (!constructorKeys.contains(constructorKey)) {
            throw new PruneError(
                "reachable binding " + key + " names a missing constructor");
          }
        } else {
          throw new PruneError(
              "reachable binding " + key + " has an unsupported reference identity");
        }
      }
      if ("static".equals(item.body.get("kind"))) {
        Map<String, Map<String, Object>> defs =
            staticDefs.getOrDefault(item.module, Collections.emptyMap());
        Map<String, Object> definition = defs.get(key);
        if (definition == null) {
          throw new PruneError("reachable static binding " + key + " has no static definition");
        }
        Object args = definition.get("args");
        if (!(args instanceof List<?> argList)) {
          throw new PruneError("static definition " + key + " has no args array");
        }
        for (Object arg : argList) {
          if (arg instanceof Map<?, ?> am && am.get("static") instanceof Map<?, ?> sm) {
            if ("binding".equals(sm.get("entity")) && !"constructor".equals(am.get("kind"))) {
              work.addLast(CanonicalJson.identityKey(
                  am.get("static"), "static dependency from " + key));
            }
          }
        }
      }
    }
    return reached;
  }

  /** Parsed program: entry order, payloads, manifests, bindings, roots. */
  static final class Program {
    final List<Entry> order;
    final Map<String, byte[]> contents;
    final Map<String, Map<String, Object>> manifests;
    final Map<String, Binding> bindings;
    final String rootKey;
    final Map<String, String> moduleByLinkPath;
    final Set<String> constructorKeys;
    final Map<String, Object> entryDoc;
    final String archiveComment;

    Program(List<Entry> order, Map<String, byte[]> contents,
        Map<String, Map<String, Object>> manifests, Map<String, Binding> bindings,
        String rootKey, Map<String, String> moduleByLinkPath,
        Set<String> constructorKeys, Map<String, Object> entryDoc,
        String archiveComment) {
      this.order = order;
      this.contents = contents;
      this.manifests = manifests;
      this.bindings = bindings;
      this.rootKey = rootKey;
      this.moduleByLinkPath = moduleByLinkPath;
      this.constructorKeys = constructorKeys;
      this.entryDoc = entryDoc;
      this.archiveComment = archiveComment;
    }
  }

  @SuppressWarnings("unchecked")
  static List<Object> arr(Object value, String what) {
    if (!(value instanceof List<?> list)) {
      throw new PruneError(what + " must be an array");
    }
    return (List<Object>) list;
  }

  static String sha256Hex(byte[] bytes) {
    try {
      byte[] digest = MessageDigest.getInstance("SHA-256").digest(bytes);
      StringBuilder sb = new StringBuilder(64);
      for (byte b : digest) {
        sb.append(Character.forDigit((b >> 4) & 0xF, 16));
        sb.append(Character.forDigit(b & 0xF, 16));
      }
      return sb.toString();
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException("SHA-256 unavailable", e);
    }
  }

  /**
   * Write the staged JAR in original entry order. Non-link payloads go out
   * byte-identical; only {@code .link.json} payloads carry filtered lists.
   * Per-entry layout preserved from the original: name order, method, time,
   * and comment, plus the archive comment. Two deliberate, documented deltas
   * versus the Python oracle: {@code extra} fields are reset (the oracle also
   * writes empty extras) and Unix ownership/permission bits plus the
   * create-system/internal-attribute flags are not expressible through
   * {@code java.util.zip} and come out zeroed. Neither affects the RTS Loader,
   * which reads entries through the JAR API, and both are pinned by the parity
   * checklist in the lane README.
   */
  static void writeJar(Path temporary, List<Entry> order,
      Map<String, byte[]> outputs, String archiveComment) throws IOException {
    try (ZipOutputStream out = new ZipOutputStream(Files.newOutputStream(temporary))) {
      if (archiveComment != null) {
        out.setComment(archiveComment);
      }
      for (Entry entry : order) {
        byte[] payload = entry.directory ? new byte[0] : outputs.get(entry.name);
        if (payload == null) {
          throw new PruneError("missing payload for " + entry.name);
        }
        ZipEntry copy = new ZipEntry(entry.name);
        copy.setMethod(entry.method);
        if (entry.method == ZipEntry.STORED) {
          copy.setSize(payload.length);
          CRC32 crc = new CRC32();
          crc.update(payload);
          copy.setCrc(crc.getValue());
        }
        if (entry.time != -1) {
          copy.setTime(entry.time);
        }
        copy.setComment(entry.comment);
        copy.setExtra(null);
        out.putNextEntry(copy);
        out.write(payload);
        out.closeEntry();
      }
    }
  }

  /** Re-read the staged JAR: entry order, archive comment, and payloads verify. */
  static void verifyJar(Path temporary, List<Entry> order,
      Map<String, byte[]> outputs, String archiveComment) throws IOException {
    try (ZipFile check = new ZipFile(temporary.toFile())) {
      List<String> names = new ArrayList<>();
      Enumeration<? extends ZipEntry> entries = check.entries();
      while (entries.hasMoreElements()) {
        ZipEntry info = entries.nextElement();
        names.add(info.getName());
        if (!info.isDirectory()) {
          byte[] expected = outputs.get(info.getName());
          byte[] actual;
          try (InputStream in = check.getInputStream(info)) {
            actual = readFully(in);
          }
          if (expected == null || !java.util.Arrays.equals(expected, actual)) {
            throw new PruneError("written JAR failed entry/payload verification");
          }
        }
      }
      List<String> expected = new ArrayList<>(order.size());
      for (Entry entry : order) {
        expected.add(entry.name);
      }
      if (!names.equals(expected)) {
        throw new PruneError("written JAR failed entry/payload verification");
      }
      String comment = check.getComment();
      if (comment == null ? archiveComment != null : !comment.equals(archiveComment)) {
        throw new PruneError("written JAR failed entry/payload verification");
      }
    } catch (ZipException e) {
      throw new PruneError("written JAR failed entry/payload verification", e);
    }
  }
}
