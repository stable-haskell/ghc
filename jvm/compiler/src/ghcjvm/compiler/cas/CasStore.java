// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.util.Collections;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;

/**
 * Deterministic content-addressable store for normalized SCCs and sidecars.
 *
 * <p>SCC payloads are addressed by {@code H_mstg}: {@link
 * #putScc(Hash256, byte[], String, Map)} stores the canonical normalized SCC
 * byte stream (whose plain SHA-256 {@link Hash256#hashRaw} is
 * {@code H_mstg}), verifies it, and {@link #getScc(Hash256)} re-verifies on
 * every read, so corrupted entries fail closed.
 *
 * <p>Two backends share one layout: a bounded in-memory LRU map (relative
 * path to bytes, at most {@link #MEMORY_MAX_ENTRIES} entries so a hosting
 * daemon never grows unboundedly) and an atomic directory-backed store
 * rooted at {@code casRoot/v1/mstg/<hh>/<hex>.*}:
 * <ul>
 *   <li>{@code <hex>.scc.json} — JSON envelope
 *       {@code {"v":1,"hash":"<hex>","payloadHex":"..."}}; the decoded
 *       canonical bytes must re-hash to {@code <hex>}.</li>
 *   <li>{@code <hex>.sidecar.json} — the {@link SymbolSidecar} JSON for one
 *       contributing module.</li>
 *   <li>{@code <hex>.manifest.json} — {@code {"v":1,"scc":"<hex>",
 *       "sccBytes":N,"sidecarSha256":"<hex>","classes":{... sorted ...}}};
 *       the sidecar bytes must re-hash to {@code sidecarSha256}, and the
 *       classes table is serialized with sorted keys so manifests are
 *       byte-for-bit deterministic across JVM restarts.</li>
 *   <li>{@code <hex>.<name>.class} — optional attached class artifact,
 *       verified against {@code manifest.json}'s {@code classes} table when
 *       present.</li>
 * </ul>
 *
 * <p>Because {@code H_mstg} is many-to-one across modules (&alpha;-equivalent
 * helpers in {@code ModA} and {@code ModB} share one {@code H_mstg}),
 * per-module sidecars live under {@code casRoot/v1/sidecars/<unit>/
 * <module>.sidecar.json} instead: writing {@code ModB}'s sidecar merges into
 * (and never overwrites) {@code ModA}'s entries.
 */
public final class CasStore {
  private static final String LAYOUT_VERSION = "v1";
  private static final HexFormat HEX = HexFormat.of();

  /** Bound for the in-memory overlay so a hosting daemon stays bounded. */
  public static final int MEMORY_MAX_ENTRIES = 4096;

  private final Path root; // null for pure in-memory stores
  private final Map<String, byte[]> memory =
      Collections.synchronizedMap(
          new LinkedHashMap<>(256, 0.75f, true) {
            @java.io.Serial private static final long serialVersionUID = 1L;

            @Override
            protected boolean removeEldestEntry(Map.Entry<String, byte[]> eldest) {
              return size() > MEMORY_MAX_ENTRIES;
            }
          });

  private CasStore(Path root) {
    this.root = root;
  }

  /** Pure in-memory store (no filesystem side effects). */
  public static CasStore inMemory() {
    return new CasStore(null);
  }

  /** Directory-backed store (plus an in-memory overlay cache). */
  public static CasStore at(Path casRoot) {
    Objects.requireNonNull(casRoot, "casRoot");
    return new CasStore(casRoot);
  }

  /** Thrown when a stored entry fails cryptographic verification. */
  public static final class CorruptedException extends IOException {
    @java.io.Serial private static final long serialVersionUID = 1L;

    public CorruptedException(String message) {
      super(message);
    }
  }

  /** One verified SCC payload with its sidecar and optional class blobs. */
  public record Entry(Hash256 hash, byte[] canonicalBytes, String sidecarJson) {
    public Entry {
      Objects.requireNonNull(hash, "hash");
      canonicalBytes = Objects.requireNonNull(canonicalBytes, "canonicalBytes").clone();
      Objects.requireNonNull(sidecarJson, "sidecarJson");
    }
  }

  private static String shard(Hash256 h) {
    return h.toHex().substring(0, 2);
  }

  /**
   * Stores one SCC keyed by {@code H_mstg}: the canonical normalized SCC
   * bytes (whose plain SHA-256 must be {@code hMstg}), the sidecar JSON, and
   * optional named class artifacts.
   *
   * @param hMstg content address; must equal {@code SHA-256(canonicalBytes)}
   * @param canonicalBytes canonical SCC bytes from {@code MstgSccHasher}
   * @param sidecarJson {@link SymbolSidecar} JSON
   * @param classArtifacts name (no dots or slashes) to class bytes; may be empty
   * @return {@code hMstg}
   * @throws CorruptedException when the canonical bytes do not hash to {@code hMstg}
   */
  public Hash256 putScc(
      Hash256 hMstg, byte[] canonicalBytes, String sidecarJson, Map<String, byte[]> classArtifacts)
      throws IOException {
    Objects.requireNonNull(hMstg, "hMstg");
    Objects.requireNonNull(canonicalBytes, "canonicalBytes");
    Objects.requireNonNull(sidecarJson, "sidecarJson");
    if (!Hash256.hashRaw(canonicalBytes).equals(hMstg)) {
      throw new CorruptedException("canonical bytes do not hash to H_mstg " + hMstg.toHex());
    }
    // Sorted (TreeMap) so manifest serialization is deterministic: Map.copyOf
    // iteration order is randomized per JVM launch.
    Map<String, byte[]> classes =
        classArtifacts == null ? Map.of() : new TreeMap<>(classArtifacts);
    Hash256 sidecarHash = Hash256.hashRaw(sidecarJson.getBytes(StandardCharsets.UTF_8));
    String sccPath = sccPath(hMstg);
    String sidecarPath = sidecarPath(hMstg);
    String manifestPath = manifestPath(hMstg);
    writeFile(sccPath, sccEnvelope(hMstg, canonicalBytes).getBytes(StandardCharsets.UTF_8));
    writeFile(sidecarPath, sidecarJson.getBytes(StandardCharsets.UTF_8));
    StringBuilder manifest = new StringBuilder();
    manifest.append("{\"v\":1,\"scc\":\"").append(hMstg.toHex()).append("\",");
    manifest.append("\"sccBytes\":").append(canonicalBytes.length).append(',');
    manifest.append("\"sidecarSha256\":\"").append(sidecarHash.toHex()).append("\",");
    manifest.append("\"classes\":{");
    boolean first = true;
    for (Map.Entry<String, byte[]> e : classes.entrySet()) {
      String name = e.getKey();
      if (!name.matches("[A-Za-z0-9_$]{1,64}")) {
        throw new IllegalArgumentException("bad class artifact name: " + name);
      }
      Hash256 ch = Hash256.hashRaw(e.getValue());
      writeFile(classPath(hMstg, name), e.getValue());
      if (!first) {
        manifest.append(',');
      }
      first = false;
      manifest.append('"').append(name).append("\":\"").append(ch.toHex()).append('"');
    }
    manifest.append("}}");
    writeFile(manifestPath, manifest.toString().getBytes(StandardCharsets.UTF_8));
    return hMstg;
  }

  /** Reads and cryptographically verifies one SCC payload keyed by {@code H_mstg}. */
  public Entry getScc(Hash256 h) throws IOException {
    return readScc(h);
  }

  /** Reads and cryptographically verifies one SCC entry. */
  public Entry readScc(Hash256 h) throws IOException {
    Objects.requireNonNull(h, "h");
    byte[] envelope = readFile(sccPath(h));
    byte[] payload = decodeSccEnvelope(envelope, h);
    byte[] sidecarBytes = readFile(sidecarPath(h));
    byte[] manifestBytes = readFile(manifestPath(h));
    String manifest = new String(manifestBytes, StandardCharsets.UTF_8);
    String wantSidecar = extractJsonString(manifest, "sidecarSha256");
    Hash256 gotSidecar = Hash256.hashRaw(sidecarBytes);
    if (!gotSidecar.toHex().equals(wantSidecar)) {
      throw new CorruptedException("sidecar hash mismatch for " + h.toHex());
    }
    return new Entry(h, payload, new String(sidecarBytes, StandardCharsets.UTF_8));
  }

  /** Reads and verifies one attached class artifact ({@code <hex>.<name>.class}). */
  public byte[] readClassArtifact(Hash256 h, String name) throws IOException {
    Objects.requireNonNull(h, "h");
    Objects.requireNonNull(name, "name");
    byte[] manifestBytes = readFile(manifestPath(h));
    String manifest = new String(manifestBytes, StandardCharsets.UTF_8);
    String classes = extractJsonObject(manifest, "classes");
    String want = extractJsonString(classes, name);
    byte[] blob = readFile(classPath(h, name));
    if (!Hash256.hashRaw(blob).toHex().equals(want)) {
      throw new CorruptedException("class artifact " + name + " mismatch for " + h.toHex());
    }
    return blob;
  }

  /**
   * Stores the module-scoped sidecar for {@code (unit, module)}, merging with
   * any entries already stored for that module (incoming entries win on key
   * conflicts) so writing one module's sidecar never overwrites another
   * module's entries even when both modules share an {@code H_mstg}.
   */
  public void putModuleSidecar(String unit, String module, SymbolSidecar sidecar)
      throws IOException {
    Objects.requireNonNull(unit, "unit");
    Objects.requireNonNull(module, "module");
    Objects.requireNonNull(sidecar, "sidecar");
    String rel = moduleSidecarPath(unit, module);
    SymbolSidecar merged = new SymbolSidecar();
    byte[] existing = readFileIfPresent(rel);
    if (existing != null) {
      try {
        merged.mergeFrom(
            SymbolSidecar.fromJson(new String(existing, StandardCharsets.UTF_8)));
      } catch (ghcjvm.rts.Json.Refused e) {
        throw new CorruptedException("stored module sidecar is corrupt: " + rel);
      }
    }
    merged.mergeFrom(sidecar);
    writeFile(rel, merged.toJson().getBytes(StandardCharsets.UTF_8));
  }

  /**
   * Reads the merged module-scoped sidecar for {@code (unit, module)}.
   *
   * @throws CorruptedException when no sidecar (or only corrupt bytes) is stored
   */
  public SymbolSidecar getModuleSidecar(String unit, String module) throws IOException {
    Objects.requireNonNull(unit, "unit");
    Objects.requireNonNull(module, "module");
    byte[] raw = readFile(moduleSidecarPath(unit, module));
    try {
      return SymbolSidecar.fromJson(new String(raw, StandardCharsets.UTF_8));
    } catch (ghcjvm.rts.Json.Refused e) {
      throw new CorruptedException("stored module sidecar is corrupt for " + unit + "/" + module);
    }
  }

  /** Number of entries currently held by the in-memory overlay. */
  public int memoryEntryCount() {
    synchronized (memory) {
      return memory.size();
    }
  }

  /** True when the SCC envelope for {@code h} is present. */
  public boolean contains(Hash256 h) {
    Objects.requireNonNull(h, "h");
    String rel = sccPath(h);
    synchronized (memory) {
      if (memory.containsKey(rel)) {
        return true;
      }
    }
    return root != null && Files.isRegularFile(root.resolve(rel));
  }

  // ------------------------------------------------------------- internals

  private String sccPath(Hash256 h) {
    return LAYOUT_VERSION + "/mstg/" + shard(h) + "/" + h.toHex() + ".scc.json";
  }

  private String sidecarPath(Hash256 h) {
    return LAYOUT_VERSION + "/mstg/" + shard(h) + "/" + h.toHex() + ".sidecar.json";
  }

  private String manifestPath(Hash256 h) {
    return LAYOUT_VERSION + "/mstg/" + shard(h) + "/" + h.toHex() + ".manifest.json";
  }

  private String classPath(Hash256 h, String name) {
    return LAYOUT_VERSION + "/mstg/" + shard(h) + "/" + h.toHex() + "." + name + ".class";
  }

  private String moduleSidecarPath(String unit, String module) {
    return LAYOUT_VERSION
        + "/sidecars/"
        + sanitize(unit)
        + "/"
        + sanitize(module)
        + ".sidecar.json";
  }

  private static String sanitize(String component) {
    StringBuilder sb = new StringBuilder(component.length());
    for (int i = 0; i < component.length(); i++) {
      char c = component.charAt(i);
      boolean ok =
          (c >= 'A' && c <= 'Z')
              || (c >= 'a' && c <= 'z')
              || (c >= '0' && c <= '9')
              || c == '.'
              || c == '-'
              || c == '_'
              || c == '$';
      sb.append(ok ? c : '_');
    }
    if (sb.length() == 0) {
      return "_";
    }
    return sb.toString();
  }

  private static String sccEnvelope(Hash256 h, byte[] payload) {
    return "{\"v\":1,\"hash\":\""
        + h.toHex()
        + "\",\"payloadHex\":\""
        + HEX.formatHex(payload)
        + "\"}";
  }

  private static byte[] decodeSccEnvelope(byte[] envelope, Hash256 want) throws CorruptedException {
    String s;
    try {
      s = new String(envelope, StandardCharsets.UTF_8);
    } catch (Exception e) {
      throw new CorruptedException("scc envelope is not UTF-8 for " + want.toHex());
    }
    String hash = extractJsonString(s, "hash");
    if (!hash.equals(want.toHex())) {
      throw new CorruptedException("scc envelope names " + hash + ", wanted " + want.toHex());
    }
    String payloadHex = extractJsonString(s, "payloadHex");
    byte[] payload;
    try {
      payload = HEX.parseHex(payloadHex);
    } catch (IllegalArgumentException e) {
      throw new CorruptedException("scc payload is not hex for " + want.toHex());
    }
    if (!Hash256.hashRaw(payload).equals(want)) {
      throw new CorruptedException("scc payload hash mismatch for " + want.toHex());
    }
    return payload;
  }

  /** Minimal JSON string-field extractor for the store's own envelopes. */
  static String extractJsonString(String json, String field) throws CorruptedException {
    String key = "\"" + field + "\":\"";
    int i = json.indexOf(key);
    if (i < 0) {
      throw new CorruptedException("envelope lacks \"" + field + "\"");
    }
    int j = i + key.length();
    StringBuilder sb = new StringBuilder();
    while (true) {
      if (j >= json.length()) {
        throw new CorruptedException("envelope truncates \"" + field + "\"");
      }
      char c = json.charAt(j);
      if (c == '"') {
        return sb.toString();
      }
      if (c == '\\') {
        if (j + 1 >= json.length()) {
          throw new CorruptedException("envelope truncates escape in \"" + field + "\"");
        }
        char e = json.charAt(j + 1);
        switch (e) {
          case '"', '\\', '/' -> sb.append(e);
          case 'n' -> sb.append('\n');
          case 't' -> sb.append('\t');
          case 'r' -> sb.append('\r');
          case 'u' -> {
            if (j + 5 >= json.length()) {
              throw new CorruptedException("envelope truncates unicode escape");
            }
            try {
              sb.append((char) Integer.parseInt(json.substring(j + 2, j + 6), 16));
            } catch (NumberFormatException ex) {
              throw new CorruptedException("bad unicode escape in \"" + field + "\"");
            }
            j += 4;
          }
          default -> throw new CorruptedException("bad escape in \"" + field + "\"");
        }
        j += 2;
      } else {
        sb.append(c);
        j++;
      }
    }
  }

  static String extractJsonObject(String json, String field) throws CorruptedException {
    String key = "\"" + field + "\":{";
    int i = json.indexOf(key);
    if (i < 0) {
      throw new CorruptedException("envelope lacks \"" + field + "\"");
    }
    int j = i + key.length() - 1;
    int depth = 0;
    boolean inStr = false;
    for (int k = j; k < json.length(); k++) {
      char c = json.charAt(k);
      if (inStr) {
        if (c == '\\') {
          k++;
        } else if (c == '"') {
          inStr = false;
        }
        continue;
      }
      if (c == '"') {
        inStr = true;
      } else if (c == '{') {
        depth++;
      } else if (c == '}') {
        depth--;
        if (depth == 0) {
          return json.substring(j, k + 1);
        }
      }
    }
    throw new CorruptedException("envelope truncates \"" + field + "\"");
  }

  private void writeFile(String rel, byte[] bytes) throws IOException {
    synchronized (memory) {
      memory.put(rel, bytes.clone());
    }
    if (root == null) {
      return;
    }
    Path dest = root.resolve(rel);
    Files.createDirectories(dest.getParent());
    Path tmp = dest.getParent().resolve(dest.getFileName() + ".tmp-" + Thread.currentThread().threadId());
    Files.write(tmp, bytes, StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING);
    try {
      Files.move(tmp, dest, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
    } catch (AtomicMoveNotSupportedException e) {
      Files.move(tmp, dest, StandardCopyOption.REPLACE_EXISTING);
    }
  }

  private byte[] readFile(String rel) throws IOException {
    byte[] mem = readFileIfPresent(rel);
    if (mem != null) {
      return mem;
    }
    throw new CorruptedException("missing entry: " + rel);
  }

  /** Overlay hit, else disk bytes; null when neither has the entry. */
  private byte[] readFileIfPresent(String rel) throws IOException {
    synchronized (memory) {
      byte[] mem = memory.get(rel);
      if (mem != null) {
        return mem.clone();
      }
    }
    if (root == null) {
      return null;
    }
    Path p = root.resolve(rel);
    if (!Files.isRegularFile(p)) {
      // Fall through to disk even when the overlay missed (restarted JVM).
      return null;
    }
    return Files.readAllBytes(p);
  }
}
