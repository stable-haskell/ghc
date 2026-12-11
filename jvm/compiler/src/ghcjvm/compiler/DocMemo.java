// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Json;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.HashMap;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionException;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Content-keyed memo for document intake shared by every compile in this JVM.
 *
 * <p>Note [In-process document memo]
 *
 * <p>Every link build recompiles the ~207 immutable boot-library documents
 * from scratch: read, parse, and (under the default JSTG spec) the full
 * ten-pass optimizer plus its eleven per-document lint verifications, even
 * though the value is a pure function of the exact input bytes and the
 * optimization spec. A matrix campaign routes hundreds of per-test builds
 * through one resident worker JVM, so without a memo every request after
 * the first repays that boot cost (~10s of optimizer wall per O2 link
 * build) for byte-identical inputs.
 *
 * <p>The memo keys the parsed document by the SHA-256 of its exact bytes
 * and the optimized document by that hash plus the spec, lint flag, and
 * lambda-lift budget that select the {@link JstgOpt} output, together
 * with the optimizer gate fingerprint (See Note [Optimizer gate
 * fingerprint in the memo key]). Both maps are
 * bounded least-recently-used caches holding successes only. The entry
 * bound alone did not bound memory (512 whole documents of arbitrary
 * size), so the parsed map additionally tracks retained source bytes
 * against {@link #PARSED_BYTE_CAP} and evicts least-recently-used
 * entries until back under it (failures under the TIMEOUT_99/OOM
 * cluster: one long-lived resident JVM retained every distinct large
 * document it ever parsed). The optimizer map carries the mirror bound
 * ({@link #OPTIMIZED_BYTE_CAP}, charged the parsed source size of its hash;
 * an entry whose source size is no longer accounted is returned uncached
 * rather than retained uncounted). A refusal or
 * {@link StackOverflowError} propagates exactly as the direct path reports
 * it and is recomputed on the next sighting, so fail-closed behavior never
 * goes stale. Values are deterministic regardless of eviction or request
 * order; eviction only costs performance, never correctness.
 *
 * <p>Soundness rests on three facts. First, {@link Reader#read} and {@link
 * JstgOpt#run} are pure in their observable outputs: equal bytes under an
 * equal spec yield equal documents (the tree's own determinism check,
 * compiling twice yields byte-identical jars, pins this). Second, the
 * identity-keyed intake registries ({@link ImportDirectLowering}'s
 * {@code METAS} / WHNF cache) stay valid because the memo holds the very
 * instances {@link Reader} registered strongly, so a shared document keeps
 * the facts a fresh read would have filed. Third, the per-pass {@link
 * OptCtx} counters are observed only by the {@code --stats-json} collector,
 * so the memoized lane runs only when no collector is active; a live
 * collector bypasses the optimizer memo and runs the passes into its own
 * fresh context exactly as before.
 *
 * <p>The resident worker serves one request at a time and the reference
 * loader fans out over a thread pool, so every method is synchronized; the
 * expensive parse/optimize work happens outside the lock, single-flight
 * per key (See Note [Single-flight intake and optimizer byte bound]):
 * racing threads wait on the leader's future and converge on one winner
 * whose value is content-equal to any loser, instead of each paying the
 * full heavy parse/optimize cost and retaining a private copy.
 */
final class DocMemo {
  /** Bound per map: the ~207 boot documents plus headroom for user documents. */
  private static final int CAP = 256;

  /**
   * Retained parsed-source byte budget (256 MiB). Entry count alone
   * does not bound memory when individual documents are large; see
   * the class note. Guarded by the {@code PARSED} monitor together
   * with {@link #PARSED_BYTES_RETAINED} and {@link #PARSED_SIZES}.
   */
  static final long PARSED_BYTE_CAP = 256L * 1024 * 1024;

  /** Sum of source-byte lengths of the entries currently in PARSED. */
  static long PARSED_BYTES_RETAINED;

  /**
   * Per-key source-byte lengths mirroring PARSED. A
   * {@link ConcurrentHashMap} (never iterated; LRU order lives solely in
   * {@link #PARSED}) so the {@link #parsedSourceSize} read each optimize
   * pays needs no {@code PARSED} monitor: the old plain {@link HashMap}
   * forced every optimize miss to queue on the same lock the parse hits
   * hold, serializing the parallel module pipeline on a read-only probe.
   * Writes still happen under the {@code PARSED} monitor alongside the
   * map insert they mirror.
   */
  private static final Map<String, Integer> PARSED_SIZES = new ConcurrentHashMap<>();

  private static final Map<String, Doc> PARSED = new LinkedHashMap<>(64, 0.75f, true) {
    @java.io.Serial private static final long serialVersionUID = 1L;

    @Override
    protected boolean removeEldestEntry(Map.Entry<String, Doc> eldest) {
      if (size() <= CAP) {
        return false;
      }
      // Keep the byte accounting in step with the count eviction.
      Integer evicted = PARSED_SIZES.remove(eldest.getKey());
      if (evicted != null) {
        PARSED_BYTES_RETAINED -= evicted;
      }
      return true;
    }
  };

  private record OptKey(String hash, String spec, boolean lint, int maxLift, String gates) {}

  /*
   * Note [Optimizer gate fingerprint in the memo key]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The {@code "default"} pipeline's output also selects on system
   * properties read at resolve/apply time: the GRIN devirtualization
   * gate, the demand-producer cloning gate, the W34Q slab-representation
   * disable read by four passes, and the selector-thunk codegen/RTS
   * gates read by the selector peek. A resident JVM can flip any of
   * them between requests (per-request {@code -D} backend flags), so
   * the key carries their normalized values (parsed exactly as the
   * reading passes parse them) or a flipped request would be served
   * the stale entry computed under the other gate. The spec is
   * canonicalized the way {@code JstgOpt.resolve} reads it (trimmed;
   * {@code ""} is {@code "none"}; comma names trimmed, empties
   * dropped) so spellings of one pipeline share one entry while
   * distinct pipelines never alias. A null {@code OptCtx} means the
   * {@code JstgOpt} default context, exactly as the direct path runs.
   */
  // Last resolved gate properties and their fingerprint. The fingerprint
  // is recomputed only when a raw property value actually changes, so
  // the per-document key build on a resident JVM pays five property reads
  // and five compares instead of five parses plus string concatenation;
  // a flipped `-D` between requests still changes the next fingerprint
  // exactly as the uncached computation did. Benign race: concurrent
  // writers store the same fingerprint for the same raw snapshot.
  private static volatile String[] gateRawSnapshot;
  private static volatile String gateFingerprintCached;

  private static String gateFingerprint() {
    String[] raw = {
      System.getProperty("ghcjvm.codegen.grinPointsToEvalDevirt", "true"),
      System.getProperty("ghcjvm.codegen.demandProducerCloning", "false"),
      System.getProperty("ghcjvm.w34q.disable", "false"),
      System.getProperty("ghcjvm.codegen.selectorThunk", "true"),
      System.getProperty("ghcjvm.rts.selectorThunk", "true"),
    };
    String[] snapshot = gateRawSnapshot;
    String cached = gateFingerprintCached;
    if (cached != null && snapshot != null && java.util.Arrays.equals(snapshot, raw)) {
      return cached;
    }
    boolean grin = Boolean.parseBoolean(raw[0]);
    boolean demand = Boolean.parseBoolean(raw[1]);
    boolean w34q = "true".equalsIgnoreCase(raw[2]);
    boolean selCodegen = Boolean.parseBoolean(raw[3]);
    boolean selRts = Boolean.parseBoolean(raw[4]);
    String fingerprint = (grin ? "1" : "0") + (demand ? "1" : "0") + (w34q ? "1" : "0")
        + (selCodegen ? "1" : "0") + (selRts ? "1" : "0");
    gateRawSnapshot = raw;
    gateFingerprintCached = fingerprint;
    return fingerprint;
  }

  /** Spec spelled the way {@code JstgOpt.resolve} reads it (see note above). */
  private static String canonicalSpec(String spec) {
    if (spec == null) {
      return null;
    }
    // Hot fast paths (one call per optimize): the exact pipeline names
    // and any comma-free single pass name canonicalize to themselves
    // once trimmed, with no split or builder allocation.
    if (spec.equals("default") || spec.equals("none")) {
      return spec;
    }
    String trimmed = spec.trim();
    if (trimmed.isEmpty()) {
      return "none";
    }
    if (trimmed.indexOf(',') < 0) {
      return trimmed;
    }
    StringBuilder out = new StringBuilder();
    for (String name : trimmed.split(",")) {
      String n = name.trim();
      if (!n.isEmpty()) {
        if (out.length() > 0) {
          out.append(',');
        }
        out.append(n);
      }
    }
    return out.length() == 0 ? "none" : out.toString();
  }

  /**
   * Retained optimized-document budget in parsed-source bytes (256 MiB),
   * charged per entry at its hash's parsed source size. Guarded by the
   * {@code OPTIMIZED} monitor with {@link #OPTIMIZED_SIZES}.
   * See Note [Single-flight intake and optimizer byte bound].
   */
  static final long OPTIMIZED_BYTE_CAP = 256L * 1024 * 1024;

  /** Sum of charged source bytes of the entries currently in OPTIMIZED. */
  static long OPTIMIZED_BYTES_RETAINED;

  /**
   * Per-key charged source bytes mirroring OPTIMIZED (same monitor). Plain
   * {@link HashMap} for the same reason as {@link #PARSED_SIZES}: never
   * iterated, so access-order linking would be pure per-probe churn.
   */
  private static final Map<OptKey, Integer> OPTIMIZED_SIZES = new HashMap<>();

  private static final Map<OptKey, Doc> OPTIMIZED = new LinkedHashMap<>(64, 0.75f, true) {
    @java.io.Serial private static final long serialVersionUID = 1L;

    @Override
    protected boolean removeEldestEntry(Map.Entry<OptKey, Doc> eldest) {
      if (size() <= CAP) {
        return false;
      }
      Integer evicted = OPTIMIZED_SIZES.remove(eldest.getKey());
      if (evicted != null) {
        OPTIMIZED_BYTES_RETAINED -= evicted;
      }
      return true;
    }
  };

  /** In-flight parse leaders by content hash (one per key at a time). */
  private static final ConcurrentHashMap<String, CompletableFuture<Doc>> PARSE_INFLIGHT =
      new ConcurrentHashMap<>();

  /** In-flight optimize leaders by key (one per key at a time). */
  private static final ConcurrentHashMap<OptKey, CompletableFuture<Doc>> OPT_INFLIGHT =
      new ConcurrentHashMap<>();

  /*
   * Note [Single-flight intake and optimizer byte bound]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The reference loader fans module intake out over a thread pool, so
   * several threads could miss both memos for the same heavy document
   * at once: each paid a full parse (and a full ten-pass optimize) and
   * transiently retained a private copy, multiplying CPU and heap by
   * the pool width on exactly the large inputs behind the TIMEOUT_99
   * cluster. The leader/waiter futures above collapse each key to one
   * computation; waiters receive the leader's value, or its refusal
   * unwrapped to the same type the direct path throws, and failures
   * are removed uncached exactly as before. The leader re-checks the
   * memo after taking leadership, closing the race between a finishing
   * leader's cache insert and a new caller's memo miss. Likewise the
   * optimizer map's 256-entry bound alone retained unbounded bytes, so
   * entries now charge their parsed source size against
   * OPTIMIZED_BYTE_CAP and evict least-recently-used first; eviction
   * only costs recomputation.
   */

  private DocMemo() {}

  /*
   * Note [Intake Memo Hash Reuse]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every compiled document is hashed twice on the intake path: once by
   * {@link #parse} for the parse memo and once by {@link #optimize} for
   * the optimizer memo, over the very same bytes. Each hash paid one JCA
   * provider lookup ({@code MessageDigest.getInstance}) plus one digest
   * allocation plus one {@code HexFormat} allocation, so a 20-module
   * graph paid forty lookups and hashed every byte twice on a cold
   * compile. The cached per-thread digest removes the repetition for
   * arbitrary byte inputs (no workload-name, symbol, or constant
   * special-casing): {@code MessageDigest.digest(byte[])} resets the
   * digest, so reuse across sequential hashes is sound, and
   * {@code ThreadLocal} confinement keeps the non-thread-safe digest
   * correct (the parallel module pipeline hashes on several pool
   * threads at once). The shared {@code HexFormat} is stateless and
   * thread-safe. The unavailable-algorithm verdict is unchanged
   * (still {@code IllegalStateException} on first use). Callers that
   * already hold the bytes hash once via {@link #hashOf} and share the
   * hex across both memos, so each document pays exactly one pass.
   */

  /** Per-thread cached SHA-256 digest (See Note [Intake Memo Hash Reuse]). */
  private static final ThreadLocal<MessageDigest> SHA256_CACHED =
      ThreadLocal.withInitial(() -> {
        try {
          return MessageDigest.getInstance("SHA-256");
        } catch (NoSuchAlgorithmException e) {
          throw new IllegalStateException("SHA-256 unavailable", e);
        }
      });

  /** Shared hex formatter (See Note [Intake Memo Hash Reuse]). */
  private static final HexFormat HEX = HexFormat.of();

  /**
   * Hex SHA-256 of the exact input bytes (the memo key root). See Note
   * [Intake Memo Hash Reuse].
   */
  static String hashOf(byte[] bytes) {
    return HEX.formatHex(SHA256_CACHED.get().digest(bytes));
  }

  /**
   * The parsed document for these exact bytes, shared across compiles.
   * Throws exactly as {@link Reader#read} does; failures are never cached.
   * See Note [Intake Memo Hash Reuse].
   */
  static Doc parse(byte[] bytes) throws Json.Refused {
    return parse(bytes, hashOf(bytes));
  }

  /**
   * The parsed document for these exact bytes under a caller-computed
   * hash (see {@link #hashOf}); the hash must be the hex SHA-256 of
   * {@code bytes}. A caller compiling one document through both memos
   * hashes once and shares the hex, so each document pays exactly one
   * pass (See Note [Intake Memo Hash Reuse]). Miss behavior, refusal
   * propagation, and eviction are identical to {@link #parse(byte[])}.
   */
  static Doc parse(byte[] bytes, String hashHex) throws Json.Refused {
    synchronized (PARSED) {
      Doc hit = PARSED.get(hashHex);
      if (hit != null) {
        return hit;
      }
    }
    // Single-flight per hash (See Note [Single-flight intake and
    // optimizer byte bound]): concurrent waiters share one parse.
    CompletableFuture<Doc> mine = new CompletableFuture<>();
    CompletableFuture<Doc> existing = PARSE_INFLIGHT.putIfAbsent(hashHex, mine);
    if (existing != null) {
      return awaitParse(existing);
    }
    try {
      Doc result;
      synchronized (PARSED) {
        // A finishing leader may have inserted between our miss above
        // and taking leadership; re-check before paying a re-parse.
        Doc hit = PARSED.get(hashHex);
        if (hit != null) {
          mine.complete(hit);
          return hit;
        }
      }
      Doc fresh = Reader.read(bytes);
      synchronized (PARSED) {
        // `putIfAbsent` already returns the raced winner, so the second
        // lookup the old `putIfAbsent` + `get` pair paid is gone.
        Doc raced = PARSED.putIfAbsent(hashHex, fresh);
        if (raced != null) {
          result = raced;
        } else {
          PARSED_SIZES.put(hashHex, bytes.length);
          PARSED_BYTES_RETAINED += bytes.length;
          evictParsedLocked();
          result = fresh;
        }
      }
      mine.complete(result);
      return result;
    } catch (Json.Refused | RuntimeException | Error e) {
      mine.completeExceptionally(e);
      throw e;
    } finally {
      PARSE_INFLIGHT.remove(hashHex, mine);
    }
  }

  /** Leader's parse result for a waiter, refusals unwrapped unchanged. */
  private static Doc awaitParse(CompletableFuture<Doc> future) throws Json.Refused {
    try {
      return future.join();
    } catch (CompletionException e) {
      Throwable cause = e.getCause();
      if (cause instanceof Json.Refused refused) {
        throw refused;
      }
      if (cause instanceof RuntimeException runtime) {
        throw runtime;
      }
      if (cause instanceof Error error) {
        throw error;
      }
      throw e;
    }
  }

  /**
   * Evict least-recently-used parsed entries until the retained
   * source bytes fit {@link #PARSED_BYTE_CAP}. Caller holds the
   * {@code PARSED} monitor. A single document larger than the cap is
   * returned to its caller but not retained.
   */
  private static void evictParsedLocked() {
    while (PARSED_BYTES_RETAINED > PARSED_BYTE_CAP && !PARSED.isEmpty()) {
      String eldest = PARSED.keySet().iterator().next();
      PARSED.remove(eldest);
      Integer evicted = PARSED_SIZES.remove(eldest);
      if (evicted != null) {
        PARSED_BYTES_RETAINED -= evicted;
      }
    }
  }

  /**
   * The optimized document for these exact bytes under this context's
   * lint/budget settings. The caller guarantees the per-pass counters are
   * unobserved (no {@code --stats-json} collector); a live collector must
   * call {@link JstgOpt#run} directly. Optimizer failures propagate
   * exactly as the direct path reports them and are never cached.
   * See Note [Intake Memo Hash Reuse].
   */
  static Doc optimize(Doc parsed, byte[] bytes, String spec, OptCtx ctx) {
    return optimize(parsed, hashOf(bytes), spec, ctx);
  }

  /**
   * The optimized document for a caller-computed content hash (see
   * {@link #hashOf}); the hash must be the hex SHA-256 of the bytes
   * {@code parsed} was read from. A caller compiling one document
   * through both memos hashes once and shares the hex, so each
   * document pays exactly one pass (See Note [Intake Memo Hash
   * Reuse]). Hit, miss, and failure behavior are identical to
   * {@link #optimize(Doc, byte[], String, OptCtx)}.
   */
  static Doc optimize(Doc parsed, String hashHex, String spec, OptCtx ctx) {
    OptCtx effective = ctx == null ? new OptCtx() : ctx;
    OptKey key = new OptKey(hashHex, canonicalSpec(spec), effective.lintEnabled(),
        effective.maxLambdaLiftFree(), gateFingerprint());
    synchronized (OPTIMIZED) {
      Doc hit = OPTIMIZED.get(key);
      if (hit != null) {
        return hit;
      }
    }
    int accounted = parsedSourceSize(hashHex);
    // Single-flight per key (See Note [Single-flight intake and
    // optimizer byte bound]): concurrent waiters share one optimize.
    CompletableFuture<Doc> mine = new CompletableFuture<>();
    CompletableFuture<Doc> existing = OPT_INFLIGHT.putIfAbsent(key, mine);
    if (existing != null) {
      return awaitOpt(existing);
    }
    try {
      synchronized (OPTIMIZED) {
        Doc hit = OPTIMIZED.get(key);
        if (hit != null) {
          mine.complete(hit);
          return hit;
        }
      }
      Doc fresh = JstgOpt.run(parsed, spec, effective);
      Doc result = fresh;
      if (accounted > 0) {
        synchronized (OPTIMIZED) {
          Doc raced = OPTIMIZED.putIfAbsent(key, fresh);
          if (raced != null) {
            result = raced;
          } else {
            OPTIMIZED_SIZES.put(key, accounted);
            OPTIMIZED_BYTES_RETAINED += accounted;
            evictOptimizedLocked();
          }
        }
      }
      mine.complete(result);
      return result;
    } catch (RuntimeException | Error e) {
      mine.completeExceptionally(e);
      throw e;
    } finally {
      OPT_INFLIGHT.remove(key, mine);
    }
  }

  /** Charged parsed-source size for a hash, or 0 when unaccounted. */
  private static int parsedSourceSize(String hashHex) {
    // Lock-free read (see {@link #PARSED_SIZES}): a racing eviction may
    // present a just-evicted size or a miss; both only choose between
    // caching and returning the same computed document uncached, never
    // a different value, so no monitor ordering is required here.
    Integer size = PARSED_SIZES.get(hashHex);
    return size == null ? 0 : size;
  }

  /**
   * Evict least-recently-used optimized entries until charged bytes fit
   * {@link #OPTIMIZED_BYTE_CAP}. Caller holds the {@code OPTIMIZED}
   * monitor. See Note [Single-flight intake and optimizer byte bound].
   */
  private static void evictOptimizedLocked() {
    while (OPTIMIZED_BYTES_RETAINED > OPTIMIZED_BYTE_CAP && !OPTIMIZED.isEmpty()) {
      OptKey eldest = OPTIMIZED.keySet().iterator().next();
      OPTIMIZED.remove(eldest);
      Integer evicted = OPTIMIZED_SIZES.remove(eldest);
      if (evicted != null) {
        OPTIMIZED_BYTES_RETAINED -= evicted;
      }
    }
  }

  /** Leader's optimize result for a waiter, failures unwrapped unchanged. */
  private static Doc awaitOpt(CompletableFuture<Doc> future) {
    try {
      return future.join();
    } catch (CompletionException e) {
      Throwable cause = e.getCause();
      if (cause instanceof RuntimeException runtime) {
        throw runtime;
      }
      if (cause instanceof Error error) {
        throw error;
      }
      throw e;
    }
  }
}
