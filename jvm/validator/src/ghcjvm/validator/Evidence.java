// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

/**
 * Versioned acceptance evidence minted after an actual full validation.
 *
 * <p>The evidence string binds the JVM engine (id and version), the schema
 * contract (file id and SHA-256), and the validated document (SHA-256). It
 * is minted only for accepted documents, by {@link Validator} after the
 * whole pipeline ran clean; refusals carry findings, never evidence. The
 * dependency binding is {@code jdk-only}: this validator imports nothing
 * outside {@code java.*} and the bound schema port, so no third-party
 * dependency version can move under an evidence string.
 */
final class Evidence {
  private Evidence() {}

  static String mint(String documentSha256) {
    // See Note [B3 Validator Perf]: concat, never string-concat bytecode, on
    // this per-accepted-document path.
    return String.join(
        " ",
        Validator.ENGINE_ID.concat("/").concat(Validator.ENGINE_VERSION),
        "accept",
        "schema=".concat(Validator.SCHEMA_ID).concat("@").concat(Validator.SCHEMA_SHA256),
        "contract=".concat(String.join(",", Validator.CONTRACT_VERSIONS)),
        "deps=jdk-only",
        "doc=sha256:".concat(documentSha256));
  }
}
