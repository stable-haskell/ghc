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
import java.util.HashSet;
import java.util.Objects;
import java.util.Optional;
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
 * <p>The hook has three bindings: {@link #disabled()} is the
 * pass-through identity (no store touch, every gate passes), {@link
 * #of(CasStore)} enables caching against one store, and {@link
 * #defaultOn()} is the zero-configuration default: a private
 * in-memory store with per-SCC class-hash pinning. A document the
 * {@link Reader} refuses is not a cache event at all: the hook passes
 * it through untouched and the real compile refuses later with its own
 * admission diagnostics. An unreadable document refuses: the gate
 * never silently passes bytes it could not measure.
 *
 * <p>See Note [Cas Default-On Pinning].
 *
 * <p>The hook is immutable except for its observation ledger and
 * counters, which are thread-safe: worker threads may share one
 * instance. One instance observes one build: the observed-document map
 * grows per document, so a long-lived daemon binds a fresh instance
 * per build.
 *
 * <p>The same instance also serves the intra-unit compile step through
 * {@link #classForOrEmit}: after the transform gate has observed a
 * document, each SCC's class bytes resolve by content address.
 *
 * <p>See Note [DriverPhaseHooks Composition Order] in DriverPhaseHooks.
 * See Note [Cas Driver Class Wiring].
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
 *
 * <p>Note [Cas Driver Class Wiring]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The intra-unit class cache reuses one content address per SCC for its
 * compiled class bytes. After the transform gate has observed a
 * document (every SCC's canonical bytes stored and verified), the
 * compile step resolves each SCC through {@link #classForOrEmit}: a
 * present, verified class artifact under {@link #CLASS_ARTIFACT_NAME} is
 * a hit served without invoking the emitter, while a missing artifact
 * is a miss that emits exactly once in the calling thread and stores
 * the result. The slice stores exactly one class artifact per SCC;
 * multi-class SCCs are a later slice, not a silent manifest merge here
 * ({@code putScc} replaces the manifest, so a second artifact name
 * would orphan the first file without re-listing it).
 *
 * <p>Fail-closed rules: an SCC the transform gate never observed
 * refuses loudly instead of inventing an entry outside the gate; a
 * corrupt or truncated envelope, manifest, or class blob refuses with
 * the store's {@link CasStore.CorruptedException} and the emitter is
 * never consulted, so suspect bytes are neither served nor masked by a
 * silent re-emit. The disabled adapter never touches the store: every
 * call emits directly with no counter movement, keeping default
 * compilation byte-identical.
 *
 * <p>Absence versus corruption: {@link CasStore} reports both through
 * {@code CorruptedException}, so after a successful {@code readScc}
 * (envelope plus manifest verified) only the store's own {@code
 * lacks "cls"} verdict means no class was stored yet (a miss); every
 * other read failure refuses. Concurrent misses may emit more than
 * once — at-most-once emission per miss is not guaranteed — but every
 * stored byte stream still re-verifies, so races cost work, never
 * correctness.
 *
 * <p>Note [Cas Default-On Pinning]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * {@link #defaultOn} enables the intra-unit cache with no
 * configuration: a private in-memory store serves repeats within one
 * build, so the filesystem is never touched (zero temp files — a
 * directory-backed store moves through temp files on every write). A
 * miss emits exactly once and stores, so a miss is observationally
 * identical to the disabled adapter's direct emission; a hit serves
 * byte-identical bytes with no second emission. Every served byte
 * stream — hit or freshly emitted — is SHA-256 re-hashed and compared
 * against the per-SCC pin recorded on first serve (see {@link
 * #verifyPinnedClass}): a store entry rewritten consistently enough to
 * pass the store's own manifest check after the pin still refuses
 * fail-closed here, because the bytes no longer hash to the pinned
 * SHA-256. The pin table holds hashes only (never bytecode), costs 32
 * bytes per served SCC, and dies with the per-build instance; it never
 * masks a store refusal (the store is always read and verified first)
 * and never consults the emitter on a hit. Hit/miss telemetry stays on
 * {@link #classHits} and {@link #classMisses}: a hit moves only the
 * former, a miss only the latter, and the disabled adapter moves
 * neither. A nondeterministic emitter racing two misses for one
 * address fails closed on the pin race instead of silently freezing
 * either byte stream.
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

  /**
   * The single class artifact name stored per SCC (see Note [Cas Driver
   * Class Wiring]). Fixed so the manifest names exactly one class per
   * SCC; multi-class SCCs are a later slice.
   */
  public static final String CLASS_ARTIFACT_NAME = "cls";

  /**
   * One intra-unit class emission: compiles the SCC addressed by {@code
   * H_mstg} and returns fresh class bytes. Determinism is the caller's
   * contract: the same address must emit byte-identical output, or the
   * cache would freeze the first bytes it saw.
   */
  @FunctionalInterface
  public interface ClassEmitter {
    /**
     * Emits class bytes for {@code hMstg}.
     *
     * @return fresh class bytes; null is rejected loudly, never cached
     */
    byte[] emit(Hash256 hMstg) throws IOException;
  }

  private final CasStore store; // null when disabled
  private final boolean enabled;
  private final ConcurrentHashMap<String, List<String>> observed = new ConcurrentHashMap<>();
  /**
   * Pinned SHA-256 of the class bytes first served per SCC. Hashes
   * only: no bytecode is retained, so the table costs 32 bytes per
   * served SCC and dies with the per-build instance.
   *
   * <p>See Note [Cas Default-On Pinning].
   */
  private final ConcurrentHashMap<Hash256, Hash256> pinnedClassHashes = new ConcurrentHashMap<>();
  private final AtomicLong hits = new AtomicLong();
  private final AtomicLong misses = new AtomicLong();
  private final AtomicLong classHits = new AtomicLong();
  private final AtomicLong classMisses = new AtomicLong();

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

  /**
   * Builds the default-on intra-unit cache: enabled against a private
   * in-memory store, so repeated intra-unit resolutions within one
   * build hit without re-emitting while the filesystem is never
   * touched (zero temp files). One instance observes one build,
   * exactly like {@link #of(CasStore)}.
   *
   * <p>See Note [Cas Default-On Pinning].
   */
  public static CasPhaseHookAdapter defaultOn() {
    return of(CasStore.inMemory());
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

  /** Class-level cache hits served without re-emitting, observed so far. */
  public long classHits() {
    return classHits.get();
  }

  /** Class-level cache misses (emitted once and stored), observed so far. */
  public long classMisses() {
    return classMisses.get();
  }

  /**
   * Resolves one SCC's class bytes by content address: the intra-unit
   * compile step (See Note [Cas Driver Class Wiring]).
   *
   * <p>A present, verified class artifact is a hit served without
   * invoking {@code emitter}. A missing artifact is a miss: the
   * emitter runs exactly once in the calling thread and the result is
   * stored before it is returned. The transform gate must have observed
   * the SCC first — an unobserved address refuses loudly instead of
   * inventing an entry outside the gate. Any corrupt or truncated
   * envelope, manifest, or class blob refuses with the store's {@code
   * CorruptedException} and the emitter is never consulted. Every
   * served byte stream is additionally SHA-256 pinned-and-verified
   * against its first-serve hash, so a store entry rewritten after
   * the pin still refuses fail-closed.
   *
   * <p>See Note [Cas Default-On Pinning].
   *
   * <p>The disabled adapter always emits directly: no store is touched
   * and no counter moves, so default compilation stays byte-identical.
   *
   * @param hMstg content address of the SCC to resolve
   * @param emitter the single emission consulted on a miss only
   * @return verified cached bytes on a hit, freshly emitted and stored
   *     bytes on a miss
   */
  public byte[] classForOrEmit(Hash256 hMstg, ClassEmitter emitter) throws IOException {
    Objects.requireNonNull(hMstg, "hMstg");
    Objects.requireNonNull(emitter, "emitter");
    if (!enabled) {
      byte[] fresh = emitter.emit(hMstg);
      return Objects.requireNonNull(fresh, "emitter must answer, never stay silent");
    }
    if (!store.contains(hMstg)) {
      throw new CasStore.CorruptedException(
          "class cache has no verified SCC for "
              + hMstg.toHex()
              + " (transform gate must observe the document first)");
    }
    // Corrupt or truncated envelope or manifest throws here, before the
    // emitter is ever consulted: suspect bytes are neither served nor
    // masked by a silent re-emit.
    CasStore.Entry observed = store.readScc(hMstg);
    try {
      byte[] hit = store.readClassArtifact(hMstg, CLASS_ARTIFACT_NAME);
      verifyPinnedClass(hMstg, hit);
      classHits.incrementAndGet();
      return hit;
    } catch (CasStore.CorruptedException e) {
      if (!isAbsentClass(e)) {
        throw e;
      }
      // No class stored yet: miss — emit once, store, pin, and return.
      byte[] fresh = emitter.emit(hMstg);
      Objects.requireNonNull(fresh, "emitter must answer, never stay silent");
      store.putScc(hMstg, observed.canonicalBytes(), Map.of(CLASS_ARTIFACT_NAME, fresh));
      verifyPinnedClass(hMstg, fresh);
      classMisses.incrementAndGet();
      return fresh;
    }
  }

  /**
   * Pins-and-verifies served class bytes. The first bytes served for
   * an SCC pin their SHA-256; every later serve must re-hash
   * byte-identical or the cache refuses fail-closed with the store's
   * {@link CasStore.CorruptedException}, so a store entry rewritten
   * after the pin is never served even when it still passes the
   * store's own manifest check. Null bytes are rejected loudly and
   * never pinned.
   *
   * <p>See Note [Cas Default-On Pinning].
   */
  private void verifyPinnedClass(Hash256 hMstg, byte[] classBytes) throws IOException {
    Objects.requireNonNull(hMstg, "hMstg");
    Objects.requireNonNull(classBytes, "classBytes");
    Hash256 actual = Hash256.hashRaw(classBytes);
    Hash256 pinned = pinnedClassHashes.putIfAbsent(hMstg, actual);
    if (pinned != null && !pinned.equals(actual)) {
      throw new CasStore.CorruptedException(
          "class cache pin mismatch for "
              + hMstg.toHex()
              + ": cached bytecode no longer hashes to the pinned SHA-256");
    }
  }

  /**
   * True when {@code e} is the store's own no-class-stored-yet verdict
   * (a miss), rather than a corruption verdict (fail closed). Only
   * consulted after {@code readScc} verified the envelope and manifest,
   * so a well-formed manifest that simply names no {@code "cls"} class
   * is the one benign shape.
   */
  // AB3: single-pass driver scans hoist the per-call concatenation
  // into one shared constant; the match is byte-identical.
  private static final String ABSENT_CLASS_MARKER = "lacks \"" + CLASS_ARTIFACT_NAME + "\"";

  private static boolean isAbsentClass(CasStore.CorruptedException e) {
    String message = e.getMessage();
    return message != null && message.contains(ABSENT_CLASS_MARKER);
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
    // Single-flight: the contains -> put -> re-verify sequence is atomic
    // under the store monitor, so concurrent transforms of the same
    // document record exactly one miss and the rest hits. CasStore's own
    // locks guard its internal maps (never `this`), so taking the store
    // monitor here introduces no lock-ordering hazard. Each caller still
    // moves its hit/miss counter exactly once per decision, keeping
    // telemetry exact across threads.
    synchronized (store) {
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
    // AB3: single-pass driver scans sort one pre-sized list instead of
    // building a node-per-entry TreeSet. The key set is already unique
    // and Hash256 is totally ordered, so the visit order is identical.
    List<Hash256> ordered = new ArrayList<>(hashed.canonicalSccBytes().keySet());
    ordered.sort(null);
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
    // AB3: single-pass driver scans dedup in one pre-sized hash set
    // and sort once. The re-verification order stays sorted-hex order,
    // exactly as the TreeSet walk produced.
    HashSet<String> dedup = new HashSet<>(observed.size() * 4 + 1);
    observed.forEach((key, hashes) -> dedup.addAll(hashes));
    List<String> hexes = new ArrayList<>(dedup);
    hexes.sort(null);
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
