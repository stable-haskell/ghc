// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

/**
 * Frozen pins from oracle/0001/contract.json and FREEZE-CRITERIA E7.
 * Do not derive, adjust, or calibrate these after seeing a result.
 */
public final class Limits {
  /** docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md: classfile adversarial */
  public static final long SEED = 20260821L;

  /** method code max */
  public static final int METHOD_CODE_MAX = 65535;

  /** constant pool max */
  public static final int POOL_MAX = 65535;

  /** split block max bytes */
  public static final int SPLIT_BLOCK_MAX = 8000;

  /** FREEZE-CRITERIA E7 repeat count. Corroboration only; ~3/N ≈ 10%. */
  public static final int N_REPEATS = 30;

  private Limits() {}
}
