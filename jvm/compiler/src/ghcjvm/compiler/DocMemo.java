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
 * bounded least-recently-used caches holding successes only: a refusal or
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
  private static final int CAP = 512;

  private static final Map<String, Doc> PARSED = new LinkedHashMap<>(64, 0.75f, true) {
    @java.io.Serial private static final long serialVersionUID = 1L;

    @Override
    protected boolean removeEldestEntry(Map.Entry<String, Doc> eldest) {
      return size() > CAP;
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

  /** Hex SHA-256 of the exact input bytes (the memo key root). */
  private static String sha256Hex(byte[] bytes) {
    try {
      MessageDigest digest = MessageDigest.getInstance("SHA-256");
      return HexFormat.of().formatHex(digest.digest(bytes));
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException("SHA-256 unavailable", e);
    }
  }

  /**
   * The parsed document for these exact bytes, shared across compiles.
   * Throws exactly as {@link Reader#read} does; failures are never cached.
   */
  static Doc parse(byte[] bytes) throws Json.Refused {
    String key = sha256Hex(bytes);
    synchronized (PARSED) {
      Doc hit = PARSED.get(key);
      if (hit != null) {
        return hit;
      }
    }
    Doc fresh = Reader.read(bytes);
    synchronized (PARSED) {
      PARSED.putIfAbsent(key, fresh);
      return PARSED.get(key);
    }
  }

  /**
   * The optimized document for these exact bytes under this context's
   * lint/budget settings. The caller guarantees the per-pass counters are
   * unobserved (no {@code --stats-json} collector); a live collector must
   * call {@link JstgOpt#run} directly. Optimizer failures propagate
   * exactly as the direct path reports them and are never cached.
   */
  static Doc optimize(Doc parsed, byte[] bytes, String spec, OptCtx ctx) {
    OptKey key = new OptKey(
        sha256Hex(bytes), spec, ctx.lintEnabled(), ctx.maxLambdaLiftFree());
    synchronized (OPTIMIZED) {
      Doc hit = OPTIMIZED.get(key);
      if (hit != null) {
        return hit;
      }
    }
    Doc fresh = JstgOpt.run(parsed, spec, ctx);
    synchronized (OPTIMIZED) {
      OPTIMIZED.putIfAbsent(key, fresh);
      return OPTIMIZED.get(key);
    }
  }
}
