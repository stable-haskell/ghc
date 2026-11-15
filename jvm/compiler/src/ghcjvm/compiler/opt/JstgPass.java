// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.Jstg.Doc;

/**
 * Wave 28B: one composable {@code opt :: MSTG -> MSTG} pipeline step.
 *
 * <p>A pass maps a {@link Doc} to a rewritten {@link Doc}. When
 * {@link OptCtx#lintEnabled()} is set, {@link JstgOpt} runs
 * {@link JstgVerify} before pass 0 and after every pass, so a malformed
 * rewrite fails closed at the exact offending pass.
 */
public interface JstgPass {
  /** Stable pass name used by pass specs, stats, and lint attribution. */
  String name();

  /** Rewrite {@code doc}, recording matches/rewrites in {@code ctx}. */
  Doc apply(OptCtx ctx, Doc doc);
}
