// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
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
 * #putScc(Hash256, byte[], Map)} stores the canonical normalized SCC byte
 * stream (whose plain SHA-256 {@link Hash256#hashRaw} is {@code H_mstg}),
 * verifies it, and {@link #getScc(Hash256)} re-verifies on every read, so
 * corrupted entries fail closed.
 *
 * <p>Two backends share one directory layout rooted at
 * {@code casRoot/v1/mstg/<hh>/<hex>.*}:
 * <ul>
 *   <li>{@code <hex>.scc.json} — JSON envelope
 *       {@code {"v":1,"hash":"<hex>","payloadHex":"..."}}; the decoded
 *       canonical bytes must re-hash to {@code <hex>}.</li>
 *   <li>{@code <hex>.manifest.json} — {@code {"v":1,"scc":"<hex>",
 *       "sccBytes":N,"classes":{... sorted ...}}}; {@code scc} must name the
 *       envelope hash, {@code sccBytes} must equal the payload length, and
 *       the classes table is serialized with sorted keys so manifests are
 *       byte-for-bit deterministic across JVM restarts.</li>
 *   <li>{@code <hex>.<name>.class} — optional attached class artifact,
 *       verified against {@code manifest.json}'s {@code classes} table when
 *       present.</li>
 * </ul>
 *
 * <p>There are no {@code H_mstg}-keyed sidecars: because {@code H_mstg} is
 * many-to-one across modules (&alpha;-equivalent helpers in {@code ModA}
 * and {@code ModB} share one {@code H_mstg}), per-module sidecars live
 * strictly module-keyed under {@code casRoot/v1/sidecars/<unit>/
 * <module>.sidecar.json} via {@link #putModuleSidecar}, which replaces the
 * module's sidecar atomically.
 *
 * <p>See Note [B3 CAS Hash Inline Budget] in Hash256: every operation
 * renders the content-address hex once and reuses it for the shard and all
 * file names, and the JSON builders are pre-sized. Verification on every
 * read is unchanged (fail-closed).
 *
 * <p>Epoch invalidation (INV-COMP-008): every manifest and deps manifest
 * carries {@code "epoch"} = SHA-256 hex of {@code "CAS-EPOCH-v1\0" + schema}
 * for the store's schema (default {@link #DEFAULT_EPOCH_SCHEMA}). Reads
 * require an exact epoch match computed once at construction, so entries
 * written under a drifted compiler/RTS/schema epoch — including pre-epoch
 * entries with no {@code epoch} field at all — fail closed instead of
 * serving stale bytecode. Cold reads skip the redundant {@code stat}
 * pre-check and go straight to {@code readAllBytes} (one open per file).
 */
public final class CasStore {
  private static final String LAYOUT_VERSION = "v1";
  private static final HexFormat HEX = HexFormat.of();

  /** Default epoch schema for the epoch-less factories (INV-COMP-008). */
  public static final String DEFAULT_EPOCH_SCHEMA = "cas-v1";

  /** Domain prefix mixed (once, at construction) into the epoch digest. */
  private static final String EPOCH_DOMAIN = "CAS-EPOCH-v1\u0000";

  // SHA-256 epoch fingerprint for this store's schema, rendered once.
  private final String epochHex;

  private final Path root; // null for pure in-memory stores
  // Authoritative per-file map for inMemory() ONLY: entries are never
  // evicted, so a put always round-trips. at() keeps no in-memory overlay
  // at all (the disk is authoritative; an unbounded overlay would grow
  // forever in a long-lived daemon, and an overlay written before the disk
  // could disagree with the disk after a failed write). Bounded read
  // caching lives only in the paired per-SCC read cache of
  // withReadCache(), in front of disk.
  private final Map<String, byte[]> memory; // non-null only for inMemory()
  // Bounded read-through cache (withReadCache only): one entry per SCC
  // holding its envelope plus manifest together, so partial eviction is
  // impossible. Evicted entries still load from disk on the next read.
  private final Map<Hash256, SccBlobs> readCache; // null unless bounded

  /** Envelope plus manifest bytes of one SCC: always cached as a pair. */
  private static final class SccBlobs {
    final byte[] envelope;
    final byte[] manifest;

    SccBlobs(byte[] envelope, byte[] manifest) {
      this.envelope = envelope;
      this.manifest = manifest;
    }
  }

  private CasStore(Path root, Map<String, byte[]> memory, int cacheMax, String epochSchema) {
    this.root = root;
    this.memory = memory;
    // One SHA-256 over the domain + schema, rendered once per store
    // (INV-COMP-008); every manifest read compares against this string.
    this.epochHex =
        Hash256.hashRaw(
                (EPOCH_DOMAIN + Objects.requireNonNull(epochSchema, "epochSchema"))
                    .getBytes(StandardCharsets.UTF_8))
            .toHex();
    if (cacheMax > 0) {
      int bound = cacheMax;
      this.readCache =
          Collections.synchronizedMap(
              new LinkedHashMap<>(256, 0.75f, true) {
                @java.io.Serial private static final long serialVersionUID = 1L;

                @Override
                protected boolean removeEldestEntry(Map.Entry<Hash256, SccBlobs> eldest) {
                  return size() > bound;
                }
              });
    } else {
      this.readCache = null;
    }
  }

  /**
   * Pure in-memory store (no filesystem side effects). Authoritative: every
   * stored SCC round-trips; nothing is ever evicted.
   */
  public static CasStore inMemory() {
    return inMemory(DEFAULT_EPOCH_SCHEMA);
  }

  /** Pure in-memory store bound to {@code epochSchema} (INV-COMP-008). */
  public static CasStore inMemory(String epochSchema) {
    return new CasStore(
        null, Collections.synchronizedMap(new LinkedHashMap<>()), 0, epochSchema);
  }

  /** This store's SHA-256 epoch fingerprint (64 lowercase hex digits). */
  public String epochHex() {
    return epochHex;
  }

  /**
   * Directory-backed store with no in-memory overlay: the disk is
   * authoritative, so a long-lived daemon cannot accumulate unbounded memory
   * and a failed write can never leave memory disagreeing with the disk.
   * Every write lands on disk synchronously (atomic temp-file move), so every
   * stored SCC round-trips. Pair with {@link #withReadCache} when a bounded
   * read-through cache in front of disk is wanted.
   */
  public static CasStore at(Path casRoot) {
    return at(casRoot, DEFAULT_EPOCH_SCHEMA);
  }

  /**
   * Directory-backed store bound to {@code epochSchema}: entries whose
   * manifest epoch was minted under any other schema fail closed on read
   * (INV-COMP-008).
   */
  public static CasStore at(Path casRoot, String epochSchema) {
    Objects.requireNonNull(casRoot, "casRoot");
    return new CasStore(casRoot, null, 0, epochSchema);
  }

  /**
   * Directory-backed store with a bounded read-through cache of at most
   * {@code maxCachedEntries} SCCs. Only the in-memory copy in front of disk
   * is bounded: each cache entry pairs one SCC's envelope with its manifest,
   * and evicted entries reload from disk on the next read.
   */
  public static CasStore withReadCache(Path casRoot, int maxCachedEntries) {
    return withReadCache(casRoot, maxCachedEntries, DEFAULT_EPOCH_SCHEMA);
  }

  /** Bounded read-cache store bound to {@code epochSchema} (INV-COMP-008). */
  public static CasStore withReadCache(Path casRoot, int maxCachedEntries, String epochSchema) {
    Objects.requireNonNull(casRoot, "casRoot");
    if (maxCachedEntries < 1) {
      throw new IllegalArgumentException("maxCachedEntries must be >= 1");
    }
    return new CasStore(casRoot, null, maxCachedEntries, epochSchema);
  }

  /** Thrown when a stored entry fails cryptographic verification. */
  public static final class CorruptedException extends IOException {
    @java.io.Serial private static final long serialVersionUID = 1L;

    public CorruptedException(String message) {
      super(message);
    }
  }

  /** One verified SCC payload (plus class blobs loadable via {@link #readClassArtifact}). */
  public record Entry(Hash256 hash, byte[] canonicalBytes) {
    public Entry {
      Objects.requireNonNull(hash, "hash");
      canonicalBytes = Objects.requireNonNull(canonicalBytes, "canonicalBytes").clone();
    }
  }

  private static String shard(Hash256 h) {
    return h.toHex().substring(0, 2);
  }

  /**
   * Hex-taking path helpers: every store operation renders {@code h} once
   * and reuses the string for the shard and the file name (see Note [B3 CAS
   * Hash Inline Budget]). The {@code Hash256} overloads delegate for
   * external callers.
   */
  private String sccPath(String hex) {
    return LAYOUT_VERSION + "/mstg/" + hex.substring(0, 2) + "/" + hex + ".scc.json";
  }

  private String manifestPath(String hex) {
    return LAYOUT_VERSION + "/mstg/" + hex.substring(0, 2) + "/" + hex + ".manifest.json";
  }

  private String classPath(String hex, String name) {
    return LAYOUT_VERSION + "/mstg/" + hex.substring(0, 2) + "/" + hex + "." + name + ".class";
  }

  private String depsPath(String hex) {
    return LAYOUT_VERSION + "/mstg/" + hex.substring(0, 2) + "/" + hex + ".deps.json";
  }

  /**
   * Stores one SCC keyed by {@code H_mstg}: the canonical normalized SCC
   * bytes (whose plain SHA-256 must be {@code hMstg}) and optional named
   * class artifacts. There is deliberately no {@code H_mstg}-keyed sidecar:
   * sidecars are strictly module-keyed via {@link #putModuleSidecar}, since
   * one {@code H_mstg} is shared across modules.
   *
   * @param hMstg content address; must equal {@code SHA-256(canonicalBytes)}
   * @param canonicalBytes canonical SCC bytes from {@code MstgSccHasher}
   * @param classArtifacts name (no dots or slashes) to class bytes; may be empty
   * @return {@code hMstg}
   * @throws CorruptedException when the canonical bytes do not hash to {@code hMstg}
   */
  public Hash256 putScc(Hash256 hMstg, byte[] canonicalBytes, Map<String, byte[]> classArtifacts)
      throws IOException {
    Objects.requireNonNull(hMstg, "hMstg");
    Objects.requireNonNull(canonicalBytes, "canonicalBytes");
    // One hex rendering per call (See Note [B3 CAS Hash Inline Budget]).
    String hex = hMstg.toHex();
    if (!Hash256.hashRaw(canonicalBytes).equals(hMstg)) {
      throw new CorruptedException("canonical bytes do not hash to H_mstg " + hex);
    }
    // Sorted (TreeMap) so manifest serialization is deterministic: Map.copyOf
    // iteration order is randomized per JVM launch.
    Map<String, byte[]> classes =
        classArtifacts == null ? Map.of() : new TreeMap<>(classArtifacts);
    byte[] envelopeBytes = sccEnvelope(hex, canonicalBytes).getBytes(StandardCharsets.UTF_8);
    StringBuilder manifest = new StringBuilder();
    manifest.append("{\"v\":1,\"scc\":\"").append(hex).append("\",");
    manifest.append("\"sccBytes\":").append(canonicalBytes.length).append(',');
    manifest.append("\"epoch\":\"").append(epochHex).append("\",");
    manifest.append("\"classes\":{");
    boolean first = true;
    for (Map.Entry<String, byte[]> e : classes.entrySet()) {
      String name = e.getKey();
      if (!name.matches("[A-Za-z0-9_$]{1,64}")) {
        throw new IllegalArgumentException("bad class artifact name: " + name);
      }
      Hash256 ch = Hash256.hashRaw(e.getValue());
      writeFile(classPath(hex, name), e.getValue());
      if (!first) {
        manifest.append(',');
      }
      first = false;
      manifest.append('"').append(name).append("\":\"").append(ch.toHex()).append('"');
    }
    manifest.append("}}");
    byte[] manifestBytes = manifest.toString().getBytes(StandardCharsets.UTF_8);
    writeFile(sccPath(hex), envelopeBytes);
    writeFile(manifestPath(hex), manifestBytes);
    if (readCache != null) {
      // Single paired put: envelope and manifest enter the cache together.
      synchronized (readCache) {
        readCache.put(hMstg, new SccBlobs(envelopeBytes, manifestBytes));
      }
    }
    return hMstg;
  }

  /** Reads and cryptographically verifies one SCC payload keyed by {@code H_mstg}. */
  public Entry getScc(Hash256 h) throws IOException {
    return readScc(h);
  }

  /** Reads and cryptographically verifies one SCC entry. */
  public Entry readScc(Hash256 h) throws IOException {
    Objects.requireNonNull(h, "h");
    // One hex rendering per call (See Note [B3 CAS Hash Inline Budget]).
    String hex = h.toHex();
    SccBlobs blobs = blobsFor(h, hex);
    byte[] payload = decodeSccEnvelope(blobs.envelope, h, hex);
    verifyManifest(blobs.manifest, hex, payload.length);
    return new Entry(h, payload);
  }

  /**
   * Envelope plus manifest for {@code h}: from the bounded read cache when
   * one is configured (paired hit, or paired disk load on miss), otherwise
   * from the authoritative in-memory map ({@link #inMemory()}) or straight
   * from disk ({@link #at(Path)}) file by file.
   */
  private SccBlobs blobsFor(Hash256 h, String hex) throws IOException {
    if (readCache != null) {
      synchronized (readCache) {
        SccBlobs hit = readCache.get(h);
        if (hit != null) {
          return hit;
        }
      }
      // Paired disk load: envelope and manifest enter the cache in one put,
      // so partial eviction is impossible and evicted entries reload here.
      byte[] envelope = readDisk(sccPath(hex));
      byte[] manifest = readDisk(manifestPath(hex));
      SccBlobs blobs = new SccBlobs(envelope, manifest);
      synchronized (readCache) {
        readCache.put(h, blobs);
      }
      return blobs;
    }
    return new SccBlobs(readFile(sccPath(hex)), readFile(manifestPath(hex)));
  }

  /**
   * Fails closed unless the manifest names {@code hex} with its exact payload
   * length and this store's epoch (INV-COMP-008: a missing epoch field is a
   * pre-epoch/drifted entry and refuses). Field scans are substring slices,
   * never per-character builders: our own fields carry no escapes.
   */
  private void verifyManifest(byte[] manifestBytes, String hex, int payloadLength)
      throws CorruptedException {
    String manifest = new String(manifestBytes, StandardCharsets.UTF_8);
    if (!rawField(manifest, "scc").equals(hex)) {
      throw new CorruptedException("manifest scc mismatch for " + hex);
    }
    if (!rawField(manifest, "epoch").equals(epochHex)) {
      throw new CorruptedException("manifest epoch drift for " + hex);
    }
    if (!rawField(manifest, "sccBytes").equals(Integer.toString(payloadLength))) {
      throw new CorruptedException("manifest sccBytes mismatch for " + hex);
    }
  }

  /** Substring slice of a quoted/number field with no escape handling (own files only). */
  private static String rawField(String json, String field) throws CorruptedException {
    String key = "\"" + field + "\":\"";
    int i = json.indexOf(key);
    if (i >= 0) {
      int j = json.indexOf('"', i + key.length());
      if (j < 0) {
        throw new CorruptedException("envelope truncates \"" + field + "\"");
      }
      return json.substring(i + key.length(), j);
    }
    String numKey = "\"" + field + "\":";
    i = json.indexOf(numKey);
    if (i < 0) {
      throw new CorruptedException("envelope lacks \"" + field + "\"");
    }
    int j = i + numKey.length();
    int k = j;
    while (k < json.length() && (Character.isDigit(json.charAt(k)) || json.charAt(k) == '-')) {
      k++;
    }
    if (k == j) {
      throw new CorruptedException("envelope \"" + field + "\" is not a value");
    }
    return json.substring(j, k);
  }

  /** Fails closed unless {@code json} carries this store's epoch (INV-COMP-008). */
  private void verifyEpoch(String json, String hex) throws CorruptedException {
    if (!rawField(json, "epoch").equals(epochHex)) {
      throw new CorruptedException("epoch drift for " + hex);
    }
  }

  /** Reads and verifies one attached class artifact ({@code <hex>.<name>.class}). */
  public byte[] readClassArtifact(Hash256 h, String name) throws IOException {
    Objects.requireNonNull(h, "h");
    Objects.requireNonNull(name, "name");
    // One hex rendering per call (See Note [B3 CAS Hash Inline Budget]).
    String hex = h.toHex();
    // Paired read cache supplies the manifest (no second cold disk read);
    // epoch verified here too, so a drifted entry never serves its class.
    byte[] manifestBytes = null;
    if (readCache != null) {
      synchronized (readCache) {
        SccBlobs hit = readCache.get(h);
        if (hit != null) {
          manifestBytes = hit.manifest;
        }
      }
    }
    if (manifestBytes == null) {
      manifestBytes = readFile(manifestPath(hex));
    }
    String manifest = new String(manifestBytes, StandardCharsets.UTF_8);
    verifyEpoch(manifest, hex);
    String classes = extractJsonObject(manifest, "classes");
    String want = extractJsonString(classes, name);
    byte[] blob = readFile(classPath(hex, name));
    Hash256 wantHash;
    try {
      wantHash = Hash256.ofHex(want);
    } catch (IllegalArgumentException e) {
      throw new CorruptedException("class artifact " + name + " has bad digest for " + hex);
    }
    if (!Hash256.hashRaw(blob).equals(wantHash)) {
      throw new CorruptedException("class artifact " + name + " mismatch for " + hex);
    }
    return blob;
  }

  /**
   * Slice 2: one cross-SCC dependency slot of an SCC's linkage manifest:
   * {@code (H_dep, projIdx)} — the content address of the depended-upon SCC
   * plus the canonical member slot inside it. Slot order is significant: it
   * is the {@code depSlot} index {@code CasLinkBootstrap} resolves through
   * verified hidden-class {@code classData}.
   */
  public record DepSlot(Hash256 depHash, int projIdx) {
    public DepSlot {
      Objects.requireNonNull(depHash, "depHash");
      if (projIdx < 0) {
        throw new IllegalArgumentException("projIdx must be >= 0");
      }
    }
  }

  /**
   * Slice 2: stores one SCC's linkage manifest ({@code <hex>.deps.json}:
   * {@code {"v":1,"scc":"<hex>","deps":[{"h":"<hex>","proj":j}, ...]}} with
   * slot order significant). Fails closed unless every slot hashes
   * well-formed; the {@code scc} field must name {@code hMstg}.
   */
  public void putSccDeps(Hash256 hMstg, java.util.List<DepSlot> deps) throws IOException {
    Objects.requireNonNull(hMstg, "hMstg");
    Objects.requireNonNull(deps, "deps");
    // One hex rendering per call (See Note [B3 CAS Hash Inline Budget]).
    String hex = hMstg.toHex();
    StringBuilder sb = new StringBuilder(32 + deps.size() * 80);
    sb.append("{\"v\":1,\"scc\":\"").append(hex).append("\",\"epoch\":\"").append(epochHex)
        .append("\",\"deps\":[");
    boolean first = true;
    for (DepSlot d : deps) {
      if (!first) {
        sb.append(',');
      }
      first = false;
      sb.append("{\"h\":\"").append(d.depHash().toHex()).append("\",\"proj\":")
          .append(d.projIdx()).append('}');
    }
    sb.append("]}");
    writeFile(depsPath(hex), sb.toString().getBytes(StandardCharsets.UTF_8));
  }

  /**
   * Slice 2: reads and verifies one SCC's linkage manifest. Slot order is
   * preserved (it is the {@code depSlot} index).
   *
   * @throws CorruptedException when no manifest is stored or it fails verification
   */
  public java.util.List<DepSlot> getSccDeps(Hash256 hMstg) throws IOException {
    Objects.requireNonNull(hMstg, "hMstg");
    // One hex rendering per call (See Note [B3 CAS Hash Inline Budget]).
    String want = hMstg.toHex();
    String json = new String(readFile(depsPath(want)), StandardCharsets.UTF_8);
    String scc = extractJsonString(json, "scc");
    if (!scc.equals(want)) {
      throw new CorruptedException("deps manifest names " + scc + ", wanted " + want);
    }
    verifyEpoch(json, want);
    java.util.List<DepSlot> out = new java.util.ArrayList<>();
    String key = "\"deps\":[";
    int i = json.indexOf(key);
    if (i < 0) {
      throw new CorruptedException("deps manifest lacks \"deps\" for " + want);
    }
    int j = i + key.length();
    while (true) {
      int h0 = json.indexOf("{\"h\":\"", j);
      int end = json.indexOf(']', j);
      if (end < 0) {
        throw new CorruptedException("deps manifest truncates for " + want);
      }
      if (h0 < 0 || h0 > end) {
        break;
      }
      int h1 = json.indexOf('"', h0 + 6);
      String hex = json.substring(h0 + 6, h1);
      Hash256 dep;
      try {
        dep = Hash256.ofHex(hex);
      } catch (IllegalArgumentException e) {
        throw new CorruptedException("deps manifest has bad hash " + hex);
      }
      int p0 = json.indexOf("\"proj\":", h1);
      if (p0 < 0 || p0 > end) {
        throw new CorruptedException("deps manifest lacks proj for " + want);
      }
      int p1 = p0 + 7;
      int p2 = p1;
      while (p2 < json.length() && Character.isDigit(json.charAt(p2))) {
        p2++;
      }
      if (p2 == p1) {
        throw new CorruptedException("deps manifest has bad proj for " + want);
      }
      out.add(new DepSlot(dep, Integer.parseInt(json.substring(p1, p2))));
      j = p2;
    }
    return java.util.List.copyOf(out);
  }

  private String depsPath(Hash256 h) {
    return depsPath(h.toHex());
  }

  /**
   * Stores the module-scoped sidecar for {@code (unit, module)}, replacing
   * the module's previous sidecar file atomically. Sidecars are strictly
   * module-keyed (the path already separates modules), so a recompile that
   * drops a binder must not leave its stale entry behind via a merge.
   */
  public void putModuleSidecar(String unit, String module, SymbolSidecar sidecar)
      throws IOException {
    Objects.requireNonNull(unit, "unit");
    Objects.requireNonNull(module, "module");
    Objects.requireNonNull(sidecar, "sidecar");
    // Atomic temp-file move (writeFile) with full replacement: no
    // read-merge-write, so deleted binders disappear instead of lingering.
    writeFile(moduleSidecarPath(unit, module), sidecar.toJson().getBytes(StandardCharsets.UTF_8));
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

  /**
   * Number of entries currently held in memory: the authoritative map size
   * for {@link #inMemory()}, the bounded read-cache size for
   * {@link #withReadCache}, and 0 for the overlay-free {@link #at(Path)}.
   */
  public int memoryEntryCount() {
    if (readCache != null) {
      synchronized (readCache) {
        return readCache.size();
      }
    }
    if (memory == null) {
      return 0;
    }
    synchronized (memory) {
      return memory.size();
    }
  }

  /**
   * True when the SCC envelope for {@code h} is present (memory or disk).
   * One hex rendering serves the memory key and the disk probe alike.
   * Presence only: epoch/hash verification happens on the paired read,
   * which fails closed on drift (INV-COMP-008).
   */
  public boolean contains(Hash256 h) {
    Objects.requireNonNull(h, "h");
    // One hex rendering per call (See Note [B3 CAS Hash Inline Budget]).
    String hex = h.toHex();
    if (readCache != null) {
      synchronized (readCache) {
        if (readCache.containsKey(h)) {
          return true;
        }
      }
    } else if (memory != null) {
      synchronized (memory) {
        if (memory.containsKey(sccPath(hex))) {
          return true;
        }
      }
    }
    return root != null && Files.isRegularFile(root.resolve(sccPath(hex)));
  }

  // ------------------------------------------------------------- internals

  private String sccPath(Hash256 h) {
    return sccPath(h.toHex());
  }

  private String manifestPath(Hash256 h) {
    return manifestPath(h.toHex());
  }

  private String classPath(Hash256 h, String name) {
    return classPath(h.toHex(), name);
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

  private static String sccEnvelope(String hex, byte[] payload) {
    return "{\"v\":1,\"hash\":\"" + hex + "\",\"payloadHex\":\"" + HEX.formatHex(payload) + "\"}";
  }

  private static byte[] decodeSccEnvelope(byte[] envelope, Hash256 want, String hex)
      throws CorruptedException {
    String s;
    try {
      s = new String(envelope, StandardCharsets.UTF_8);
    } catch (Exception e) {
      throw new CorruptedException("scc envelope is not UTF-8 for " + hex);
    }
    String hash = extractJsonString(s, "hash");
    if (!hash.equals(hex)) {
      throw new CorruptedException("scc envelope names " + hash + ", wanted " + hex);
    }
    String payloadHex = extractJsonString(s, "payloadHex");
    byte[] payload;
    try {
      payload = HEX.parseHex(payloadHex);
    } catch (IllegalArgumentException e) {
      throw new CorruptedException("scc payload is not hex for " + hex);
    }
    if (!Hash256.hashRaw(payload).equals(want)) {
      throw new CorruptedException("scc payload hash mismatch for " + hex);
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

  /**
   * Writes one store file. The disk write (atomic temp-file move) always
   * happens BEFORE any in-memory copy is populated, so a failed write can
   * never leave memory disagreeing with the disk. Read caches are populated
   * by the caller only after every disk write for the entry succeeded (see
   * {@link #putScc}).
   */
  private void writeFile(String rel, byte[] bytes) throws IOException {
    if (root != null) {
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
    if (memory != null) {
      synchronized (memory) {
        memory.put(rel, bytes.clone());
      }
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
    if (memory != null) {
      synchronized (memory) {
        byte[] mem = memory.get(rel);
        if (mem != null) {
          return mem.clone();
        }
      }
    }
    if (root == null) {
      return null;
    }
    // One open, no stat pre-check: cold-boot reads save a syscall per file.
    try {
      return Files.readAllBytes(root.resolve(rel));
    } catch (NoSuchFileException e) {
      return null;
    }
  }

  /** Disk bytes, bypassing every in-memory map; fails closed when absent. */
  private byte[] readDisk(String rel) throws IOException {
    if (root == null) {
      throw new CorruptedException("missing entry: " + rel);
    }
    try {
      return Files.readAllBytes(root.resolve(rel));
    } catch (NoSuchFileException e) {
      throw new CorruptedException("missing entry: " + rel);
    }
  }

  /** Minimal JSON number-field extractor for the store's own manifests. */
  static String extractJsonNumber(String json, String field) throws CorruptedException {
    String key = "\"" + field + "\":";
    int i = json.indexOf(key);
    if (i < 0) {
      throw new CorruptedException("envelope lacks \"" + field + "\"");
    }
    int j = i + key.length();
    StringBuilder sb = new StringBuilder();
    while (j < json.length() && (Character.isDigit(json.charAt(j)) || json.charAt(j) == '-')) {
      sb.append(json.charAt(j));
      j++;
    }
    if (sb.length() == 0) {
      throw new CorruptedException("envelope \"" + field + "\" is not a number");
    }
    return sb.toString();
  }
}
