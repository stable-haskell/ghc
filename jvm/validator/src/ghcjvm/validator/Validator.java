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
      return new Validation(
          List.of(
              new Finding(
                  "V1.1", exceeded.path, "nesting exceeds the validator depth limit (" + Depth.MAX_DEPTH + ")")),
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
        return new Validation(List.of(new Finding("V1.1", "#", "not canonical JSON: " + e.getMessage())), null);
      }
      return new Validation(List.of(new Finding("V1.3", "#", "the input is not a JSON object")), null);
    }
    if (!(parsed instanceof Value.Obj doc)) {
      return new Validation(
          List.of(new Finding("V1.3", "#", "the input is a JSON " + jsonKind(parsed) + ", not an object")), null);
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

  static String sha256Hex(byte[] data) {
    try {
      byte[] digest = MessageDigest.getInstance("SHA-256").digest(data);
      StringBuilder out = new StringBuilder(digest.length * 2);
      for (byte b : digest) {
        out.append(String.format("%02x", b));
      }
      return out.toString();
    } catch (NoSuchAlgorithmException e) {
      throw new IllegalStateException("SHA-256 unavailable", e);
    }
  }
}
