// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Independent Java validator for JSTG v2 module documents.
 *
 * <p>Ports the normative finite versioned contract of {@code jstg2/} in
 * full: canonical bytes (V1.1), the v1-bundle gate (V1.3), top-level keys
 * and versions (V1.2), structure against the shallow contract, and the
 * semantic rules of sections 2-9, with the oracle's phase, rule, and path
 * ordering. It shares no code with the compiler reader or admission pass
 * ({@code ghcjvm.compiler}) nor with {@code ghcjvm.rts.Json}: only
 * {@code java.*} is imported.
 *
 * <p>Phase order, stopping after the first phase that finds anything:
 *
 * <ol>
 *   <li>V1.3 (a JSON object, not a v1 bundle), V1.1 (canonical bytes), V1.2
 *   (top-level keys, format, version);
 *   <li>structure against the bound contract;
 *   <li>the semantic rules of sections 2-9.
 * </ol>
 *
 * <p>A document is valid when the returned findings are empty. The validator
 * never repairs a document. Fresh source is always validated: the input
 * bytes are snapshotted on entry, so a caller mutating its buffer during
 * validation cannot move the verdict target.
 *
 * <p>Depth: the canonical reader and renderer are iterative (heap-bound).
 * The recursive walks run on a dedicated thread with a bounded stack and
 * refuse past {@link Depth#MAX_DEPTH} with an attributed V1.1 finding
 * instead of crashing the driver; the Python oracle cannot produce evidence
 * past its own recursion cap either.
 */
public final class Validator {
  private Validator() {}

  /** This engine's identifier, carried in evidence strings. */
  public static final String ENGINE_ID = "ghcjvm.validator";

  /** This engine's version, carried in evidence strings. */
  public static final String ENGINE_VERSION = "1.0.0";

  /** The schema file this port tracks. */
  public static final String SCHEMA_ID = "jstg-v2.schema.json";

  /**
   * SHA-256 of the schema file this port was written against. If the schema
   * file changes, this engine no longer describes it: re-port before
   * validating, and never present old evidence as current acceptance.
   */
  public static final String SCHEMA_SHA256 =
      "840136148b7124c029c24a406103bbae27c04aa0a3d91cf5877179ddf357c2fd";

  /** Contract versions this engine reads (it writes none). */
  public static final List<String> CONTRACT_VERSIONS =
      List.of("2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft");

  private static final byte[] V1_MAGIC = "GHC-JVM-ADAPTER-BUNDLE-v0".getBytes(StandardCharsets.UTF_8);

  /** Stack reserved for the validation worker thread; bounds recursion, never the verdict. */
  private static final long VALIDATOR_STACK_BYTES = 256L * 1024L * 1024L;

  // Note [Validator content memo]: whole-document validation is a pure
  // function of the input bytes (findings plus evidence; see Validation),
  // so outcomes are memoized by the SHA-256 of the snapshot. A full
  // boot/app closure revalidates the same unchanged module documents once
  // per program (Slot 10 measured validator[full] at 122.7s, receipt-less,
  // on real testsuite closures); the memo turns every repeat into one hash
  // plus a lookup while returning the identical Validation object, so every
  // semantic and malformed-input refusal is bit-for-bit preserved. The map
  // is a bounded LRU holding findings and evidence only, never document
  // trees; results with more than MAX_MEMO_FINDINGS findings are recomputed
  // instead of retained, bounding memory on pathological inputs. All access
  // is synchronized; concurrent validation of the same bytes computes twice
  // and keeps one identical copy.
  /** Maximum memoized entries: covers a full boot closure with headroom. */
  private static final int MEMO_CAPACITY = 1024;

  /** Maximum retained findings per memoized refusal; larger refusals recompute. */
  private static final int MAX_MEMO_FINDINGS = 4096;

  private static final java.util.LinkedHashMap<String, Validation> MEMO =
      new java.util.LinkedHashMap<>() {
        @Override
        protected boolean removeEldestEntry(java.util.Map.Entry<String, Validation> eldest) {
          return size() > MEMO_CAPACITY;
        }
      };

  private static synchronized Validation memoGet(String documentSha256) {
    return MEMO.get(documentSha256);
  }

  private static synchronized void memoPut(String documentSha256, Validation validation) {
    if (validation.findings().size() <= MAX_MEMO_FINDINGS) {
      MEMO.put(documentSha256, validation);
    }
  }

  /** Reused immutable schema definitions (built once, not per Validator.run). */
  private static final Map<String, Object> DEFS = JstgSchema.definitions();

  /**
   * Validates one JSTG v2 document given as bytes.
   *
   * @param document the fresh source bytes; cloned on entry
   * @return the validation outcome: findings, plus evidence when valid
   */
  public static Validation validate(byte[] document) {
    if (document == null) {
      throw new NullPointerException("validate reads bytes");
    }
    byte[] data = document.clone();
    // See Note [Validator content memo]: identical bytes validate once.
    String key = sha256Hex(data);
    Validation memo = memoGet(key);
    if (memo != null) {
      return memo;
    }
    Validation[] box = new Validation[1];
    Throwable[] failure = new Throwable[1];
    Thread worker =
        new Thread(
            null,
            () -> {
              try {
                box[0] = run(data);
              } catch (Throwable t) {
                failure[0] = t;
              }
            },
            "ghcjvm-validator",
            VALIDATOR_STACK_BYTES);
    worker.setDaemon(true);
    worker.start();
    try {
      worker.join();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new IllegalStateException("validation interrupted", e);
    }
    if (failure[0] instanceof Depth.Exceeded exceeded) {
      // See Note [B3 Validator Perf]: concat keeps this refusal branch free
      // of string-concat bytecode; the text still tracks Depth.MAX_DEPTH.
      return new Validation(
          List.of(
              new Finding(
                  "V1.1",
                  exceeded.path,
                  "nesting exceeds the validator depth limit ("
                      .concat(Integer.toString(Depth.MAX_DEPTH))
                      .concat(")"))),
          null);
    }
    if (failure[0] instanceof StackOverflowError) {
      return new Validation(
          List.of(new Finding("V1.1", "#", "validation exceeded the engine stack; the document nests too deeply")),
          null);
    }
    if (failure[0] instanceof RuntimeException e) {
      throw e;
    }
    if (failure[0] instanceof Error e) {
      throw e;
    }
    if (failure[0] != null) {
      throw new IllegalStateException("validation failed", failure[0]);
    }
    // See Note [Validator content memo]: only the deterministic run outcome
    // is retained; resource-exhaustion refusals above stay uncached.
    memoPut(key, box[0]);
    return box[0];
  }

  private static Validation run(byte[] data) {
    int newline = data.length;
    for (int k = 0; k < data.length; k++) {
      if (data[k] == '\n') {
        newline = k;
        break;
      }
    }
    if (equalsRange(data, 0, newline, V1_MAGIC)) {
      return new Validation(
          List.of(
              new Finding(
                  "V1.3",
                  "#",
                  "a JSTG v1 bundle (first line GHC-JVM-ADAPTER-BUNDLE-v0), not a v2 document")),
          null);
    }

    Value parsed;
    try {
      parsed = Canonical.parse(data);
    } catch (Canonical.CanonicalError e) {
      if (Lenient.isJsonObject(data)) {
        return new Validation(
            List.of(new Finding("V1.1", "#", "not canonical JSON: ".concat(e.getMessage()))), null);
      }
      return new Validation(List.of(new Finding("V1.3", "#", "the input is not a JSON object")), null);
    }
    if (!(parsed instanceof Value.Obj doc)) {
      return new Validation(
          List.of(
              new Finding(
                  "V1.3", "#", "the input is a JSON ".concat(jsonKind(parsed)).concat(", not an object"))),
          null);
    }

    ArrayList<Finding> findings = new ArrayList<>();
    Header.topLevel(doc, findings);
    if (!findings.isEmpty()) {
      return new Validation(Finding.sorted(findings), null);
    }

    Depth depth = new Depth();
    Map<String, Object> defs = DEFS;
    Header.profile(doc, findings);
    Header.interfaceSection(doc, findings);
    new Structure(defs, findings, depth).document(doc);
    if (findings.isEmpty()) {
      new Semantics(doc, findings, depth).run();
    }
    if (findings.isEmpty()) {
      return new Validation(List.of(), Evidence.mint(sha256Hex(data)));
    }
    return new Validation(Finding.sorted(findings), null);
  }

  private static boolean equalsRange(byte[] data, int from, int to, byte[] want) {
    if (to - from != want.length) {
      return false;
    }
    for (int k = 0; k < want.length; k++) {
      if (data[from + k] != want[k]) {
        return false;
      }
    }
    return true;
  }

  private static String jsonKind(Value value) {
    if (value instanceof Value.Arr) {
      return "array";
    }
    if (value instanceof Value.Str) {
      return "string";
    }
    if (value instanceof Value.Bool) {
      return "boolean";
    }
    return "number";
  }

  /** Lowercase hex digits for manual digest rendering (no per-byte String.format). */
  private static final char[] HEX_DIGITS = "0123456789abcdef".toCharArray();

  static String sha256Hex(byte[] data) {
    try {
      byte[] digest = MessageDigest.getInstance("SHA-256").digest(data);
      char[] hex = new char[digest.length * 2];
      for (int k = 0; k < digest.length; k++) {
        int b = digest[k] & 0xFF;
        hex[2 * k] = HEX_DIGITS[b >>> 4];
        hex[2 * k + 1] = HEX_DIGITS[b & 0xF];
      }
      return new String(hex);
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException("SHA-256 unavailable", e);
    }
  }
}
