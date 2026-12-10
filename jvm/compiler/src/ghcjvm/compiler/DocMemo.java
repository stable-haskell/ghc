// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Json;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.Map;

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
 * lambda-lift budget that select the {@link JstgOpt} output. Both maps are
 * bounded least-recently-used caches holding successes only. The entry
 * bound alone did not bound memory (512 whole documents of arbitrary
 * size), so the parsed map additionally tracks retained source bytes
 * against {@link #PARSED_BYTE_CAP} and evicts least-recently-used
 * entries until back under it (failures under the TIMEOUT_99/OOM
 * cluster: one long-lived resident JVM retained every distinct large
 * document it ever parsed). A refusal or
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
 * expensive parse/optimize work happens outside the lock with a
 * put-if-absent re-check, and racing threads converge on one winner whose
 * value is content-equal to any loser.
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

  /** Per-key source-byte lengths mirroring PARSED (same monitor). */
  private static final Map<String, Integer> PARSED_SIZES =
      new LinkedHashMap<>(64, 0.75f, true);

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

  private record OptKey(String hash, String spec, boolean lint, int maxLift) {}

  private static final Map<OptKey, Doc> OPTIMIZED = new LinkedHashMap<>(64, 0.75f, true) {
    @java.io.Serial private static final long serialVersionUID = 1L;

    @Override
    protected boolean removeEldestEntry(Map.Entry<OptKey, Doc> eldest) {
      return size() > CAP;
    }
  };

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
    Doc fresh = Reader.read(bytes);
    synchronized (PARSED) {
      // B3 misc: `putIfAbsent` already returns the raced winner, so the
      // second lookup the old `putIfAbsent` + `get` pair paid is gone.
      // The returned instance is identical either way (content-equal).
      Doc raced = PARSED.putIfAbsent(hashHex, fresh);
      if (raced != null) {
        return raced;
      }
      PARSED_SIZES.put(hashHex, bytes.length);
      PARSED_BYTES_RETAINED += bytes.length;
      evictParsedLocked();
      return fresh;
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
    OptKey key = new OptKey(hashHex, spec, ctx.lintEnabled(), ctx.maxLambdaLiftFree());
    synchronized (OPTIMIZED) {
      Doc hit = OPTIMIZED.get(key);
      if (hit != null) {
        return hit;
      }
    }
    Doc fresh = JstgOpt.run(parsed, spec, ctx);
    synchronized (OPTIMIZED) {
      // B3 misc: same single-lookup winner take as `parse` above.
      Doc raced = OPTIMIZED.putIfAbsent(key, fresh);
      return raced != null ? raced : fresh;
    }
  }
}
