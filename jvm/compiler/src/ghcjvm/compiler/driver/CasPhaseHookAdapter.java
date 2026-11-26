// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.Reader;
import ghcjvm.compiler.cas.CasStore;
import ghcjvm.compiler.cas.Hash256;
import ghcjvm.compiler.cas.MstgSccHasher;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Content-addressed SCC cache gate for the source-build driver.
 *
 * <p>Plugs the CAS subsystem ({@link MstgSccHasher} partitioning plus
 * {@link CasStore} persistence) into the {@link DriverPhaseHooks} seam
 * without touching the shared chokepoint driver: {@link
 * #transformJstgJson} hashes every fresh exported document into minimal
 * SCCs and reconciles each canonical byte stream with the store, and
 * {@link #beforePublishJar} re-verifies every observed entry before the
 * driver atomically publishes.
 *
 * <p>Cache semantics are content-addressed and deterministic: the same
 * document bytes always hash to the same SCC set with the same verdict.
 * An unchanged SCC is a hit (present, verified, never recompiled by this
 * hook); a semantically edited SCC hashes differently, so it misses and
 * is stored while the stale entry stays unreferenced (selective
 * invalidation: only edited SCCs miss). A store entry that fails
 * cryptographic re-verification fails closed with an attributed {@link
 * HookRefusal}: the build publishes nothing.
 *
 * <p>The hook is opt-in: {@link #disabled()} is the pass-through
 * identity (no store touch, every gate passes), and {@link
 * #of(CasStore)} enables caching against one store. A document the
 * {@link Reader} refuses is not a cache event at all: the hook passes
 * it through untouched and the real compile refuses later with its own
 * admission diagnostics. An unreadable document refuses: the gate
 * never silently passes bytes it could not measure.
 *
 * <p>The hook is immutable except for its observation ledger and
 * counters, which are thread-safe: worker threads may share one
 * instance. One instance observes one build: the observed-document map
 * grows per document, so a long-lived daemon binds a fresh instance
 * per build.
 *
 * <p>See Note [DriverPhaseHooks Composition Order] in DriverPhaseHooks.
 *
 * <p>Note [Cas PhaseHook Wiring]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The adapter bridges two hash domains. Document identity inside the
 * driver is the SHA-256 of the exported bytes (see {@code hashDocuments}
 * in DriverPipeline); SCC identity inside the store is {@code H_mstg},
 * the plain SHA-256 of the canonical normalized SCC byte stream (see
 * {@code canonicalBytes} in MstgSccHasher.Result). The ledger keys
 * observed documents by file name and records the sorted {@code H_mstg}
 * hex set, so the publish gate re-verifies exactly the entries this
 * build stored or hit — never a stale entry from an earlier build, and
 * never a partial prefix of an SCC family.
 */
public final class CasPhaseHookAdapter implements DriverPhaseHooks {
  /** Stage attribution for the transform/hashing gate. */
  public static final String TRANSFORM_STAGE = "transformJstgJson";

  /** Stage attribution for the publish re-verification gate. */
  public static final String PUBLISH_STAGE = "beforePublishJar";

  /** One reconciled SCC: a hit reuses the verified entry, a miss stores it. */
  enum ReconcileOutcome {
    HIT,
    MISS
  }

  private final CasStore store; // null when disabled
  private final boolean enabled;
  private final ConcurrentHashMap<String, List<String>> observed = new ConcurrentHashMap<>();
  private final AtomicLong hits = new AtomicLong();
  private final AtomicLong misses = new AtomicLong();

  private CasPhaseHookAdapter(CasStore store, boolean enabled) {
    this.store = store;
    this.enabled = enabled;
  }

  /**
   * Builds the pass-through identity: every gate passes, no store is
   * touched, and no observation is recorded. The default compilation
   * path stays byte-identical.
   */
  public static CasPhaseHookAdapter disabled() {
    return new CasPhaseHookAdapter(null, false);
  }

  /**
   * Builds an enabled adapter caching against {@code store}. The store
   * is used as-is (in-memory or directory-backed); null is rejected
   * loudly so a corrupt wiring choice can never silently degrade the
   * gate to a pass-through.
   */
  public static CasPhaseHookAdapter of(CasStore store) {
    Objects.requireNonNull(store, "store");
    return new CasPhaseHookAdapter(store, true);
  }

  /** True when this adapter reconciles documents against a store. */
  public boolean enabled() {
    return enabled;
  }

  /** SCC-level cache hits observed so far. */
  public long hits() {
    return hits.get();
  }

  /** SCC-level cache misses (and stores) observed so far. */
  public long misses() {
    return misses.get();
  }

  /**
   * Observed documents by document key, each to its sorted {@code
   * H_mstg} hex set. The returned map and lists are copies: later
   * observations are not visible through them.
   */
  public Map<String, List<String>> observedDocuments() {
    Map<String, List<String>> copy = new java.util.LinkedHashMap<>();
    observed.forEach((key, hashes) -> copy.put(key, List.copyOf(hashes)));
    return Map.copyOf(copy);
  }

  /**
   * The document key for a JSTG path: its file name. A path without a
   * file name fails loudly.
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
   * Reconciles one canonical SCC byte stream with the store: a missing
   * entry is stored (miss), a present entry must re-verify byte-equal
   * (hit). Anything else — a payload that no longer hashes to its
   * address, a truncated envelope, a manifest skew — throws the
   * store's {@link CasStore.CorruptedException} so the caller fails
   * closed.
   *
   * @param hMstg content address; must equal {@code SHA-256(canonicalBytes)}
   * @param canonicalBytes canonical SCC bytes from {@link MstgSccHasher}
   * @return whether the entry was already stored and verified
   */
  static ReconcileOutcome reconcileScc(Hash256 hMstg, byte[] canonicalBytes, CasStore store)
      throws IOException {
    Objects.requireNonNull(hMstg, "hMstg");
    Objects.requireNonNull(canonicalBytes, "canonicalBytes");
    Objects.requireNonNull(store, "store");
    if (!store.contains(hMstg)) {
      store.putScc(hMstg, canonicalBytes, Map.of());
      return ReconcileOutcome.MISS;
    }
    CasStore.Entry entry = store.readScc(hMstg);
    if (!Arrays.equals(canonicalBytes, entry.canonicalBytes())) {
      throw new CasStore.CorruptedException(
          "cas entry payload mismatch for " + hMstg.toHex());
    }
    return ReconcileOutcome.HIT;
  }

  /**
   * Hash-and-reconcile gate. Runs once per fresh exported document in
   * sorted order: parses the document, partitions it into minimal
   * SCCs, and reconciles each canonical byte stream with the store.
   * Unchanged SCCs hit deterministically; edited SCCs miss and are
   * stored; corrupt entries refuse with attribution. The document
   * bytes are never rewritten, so the hash the compiler is about to
   * compile is exactly the hash the hook observed.
   */
  @Override
  public Optional<HookRefusal> transformJstgJson(Path jstgPath, JstgStageContext context) {
    Objects.requireNonNull(jstgPath, "jstgPath");
    Objects.requireNonNull(context, "context");
    if (!enabled) {
      return Optional.empty();
    }
    String key = docKey(jstgPath);
    byte[] bytes;
    try {
      bytes = Files.readAllBytes(jstgPath);
    } catch (IOException | RuntimeException e) {
      return Optional.of(new HookRefusal(TRANSFORM_STAGE,
          "cas hook cannot read document " + key + " (" + e + ")"));
    }
    Jstg.Doc document;
    try {
      document = Reader.read(bytes);
    } catch (ghcjvm.rts.Json.Refused e) {
      // Not a cache event: the document is malformed and the real
      // compile refuses later with its own admission diagnostics. The
      // cache hook neither vouches for nor blocks such bytes.
      return Optional.empty();
    }
    MstgSccHasher.Result hashed = MstgSccHasher.hashDoc(document);
    TreeSet<Hash256> ordered = new TreeSet<>(hashed.canonicalSccBytes().keySet());
    for (Hash256 hMstg : ordered) {
      byte[] canonical = hashed.canonicalBytes(hMstg);
      try {
        if (reconcileScc(hMstg, canonical, store) == ReconcileOutcome.HIT) {
          hits.incrementAndGet();
        } else {
          misses.incrementAndGet();
        }
      } catch (IOException e) {
        return Optional.of(new HookRefusal(TRANSFORM_STAGE,
            "cas entry for " + hMstg.toHex() + " failed verification (" + e.getMessage() + ")"));
      }
    }
    List<String> hexes = new ArrayList<>(ordered.size());
    for (Hash256 hMstg : ordered) {
      hexes.add(hMstg.toHex());
    }
    observed.put(key, List.copyOf(hexes));
    return Optional.empty();
  }

  /**
   * Publish gate. Re-verifies every SCC entry this build observed:
   * each stored byte stream must still re-hash to its address. Any
   * corruption observed between hashing and publishing — a flipped
   * envelope, a skewed manifest — refuses with attribution and the
   * driver publishes nothing. With no observations the gate passes.
   */
  @Override
  public Optional<HookRefusal> beforePublishJar(Path candidateJar, PublishStageContext context) {
    Objects.requireNonNull(candidateJar, "candidateJar");
    Objects.requireNonNull(context, "context");
    if (!enabled) {
      return Optional.empty();
    }
    TreeSet<String> hexes = new TreeSet<>();
    observed.forEach((key, hashes) -> hexes.addAll(hashes));
    for (String hex : hexes) {
      Hash256 hMstg;
      try {
        hMstg = Hash256.ofHex(hex);
      } catch (IllegalArgumentException e) {
        return Optional.of(new HookRefusal(PUBLISH_STAGE,
            "cas ledger holds a malformed address " + hex + " (" + e.getMessage() + ")"));
      }
      try {
        store.readScc(hMstg);
      } catch (IOException e) {
        return Optional.of(new HookRefusal(PUBLISH_STAGE,
            "cas entry for " + hex + " failed re-verification (" + e.getMessage() + ")"));
      }
    }
    return Optional.empty();
  }
}
