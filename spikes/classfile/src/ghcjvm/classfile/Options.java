// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

/**
 * Defect switches for R7. Default (all false) is the correct configuration.
 */
public final class Options {
  /** JVM-001/002: do not split oversized methods. */
  public boolean noSplit;

  /** JVM-003: do not shard an oversized pool. */
  public boolean noShard;

  /** JVM-004: emit an ireturn with an empty stack. */
  public boolean badStack;

  /** JVM-005: embed the destination absolute path in the classfile. */
  public boolean embedPath;

  /** JVM-006: skip malformed rejection and emit invalid bytes. */
  public boolean skipReject;

  /** Destination directory (for embedPath defect and on-disk write). */
  public String destAbsolute;

  public static Options correct() {
    return new Options();
  }
}
