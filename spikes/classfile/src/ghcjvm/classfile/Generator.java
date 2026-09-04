// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Adversarial IR generator. The only RNG is {@code new Random(Limits.SEED)}.
 * Counts are functions of the frozen seed and frozen limits, not of a result.
 */
public final class Generator {
  private Generator() {}

  public static Random rng() {
    return new Random(Limits.SEED);
  }

  /** JVM-001: straight-line bytecode larger than SPLIT_BLOCK_MAX (2 bytes/pair). */
  public static Ir jvm001() {
    Random r = rng();
    int minPairs = (Limits.SPLIT_BLOCK_MAX / 2) + 1;
    int pairs = minPairs + r.nextInt(64);
    return Ir.straight("ghcjvm.split.J001", pairs);
  }

  /**
   * JVM-002: tableswitch whose encoding exceeds SPLIT_BLOCK_MAX.
   * Size model: 16 + 4*n bytes (see Splitter.tableswitchBytes).
   */
  public static Ir jvm002() {
    Random r = rng();
    int minCases = Splitter.maxSwitchCasesPerBlock() + 1;
    int cases = minCases + r.nextInt(32);
    return Ir.sw("ghcjvm.split.J002", cases);
  }

  /**
   * JVM-003: more field symbols than fit in one POOL_MAX class, so sharding
   * is required. Count is derived from POOL_MAX, not a retuned constant.
   */
  public static Ir jvm003() {
    Random r = rng();
    int n = Splitter.maxFieldsPerClass() + 1 + r.nextInt(8);
    List<String> symbols = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      symbols.add("s" + i);
    }
    return Ir.pool("ghcjvm.split.J003", symbols);
  }

  /** JVM-004: nested call chain (stack maps on the int-return path). */
  public static Ir jvm004() {
    Random r = rng();
    int depth = 32 + r.nextInt(8);
    return Ir.nest("ghcjvm.split.J004", depth);
  }

  /** JVM-006: malformed live metadata. */
  public static Ir jvm006() {
    return Ir.malformed("unclassified-op");
  }
}
