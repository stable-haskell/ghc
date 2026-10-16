// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Runtime-private brand for GHC's boxed-unlifted PromptTag#.
 *
 * <p>A native prompt tag is a header-only PRIM object. Its identity is the
 * value: no payload, continuation state, registry, counter or enter method.
 * Main must register this exact class as a semantic LEAF before integration.
 */
public final class PromptTag {
  private PromptTag() {}

  /** Allocate a distinct tag on every invocation, including consecutive calls. */
  public static PromptTag fresh() {
    return new PromptTag();
  }
}
