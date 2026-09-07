// SPDX-License-Identifier: Apache-2.0
package ghcjvm.runtime;

/**
 * Slot / result bank. Return is by index into this bank, not by JVM return
 * type (GOAL-0004-JVM-IR-AND-BLOCK-ABI.md §3). Ordinary JVM object; no
 * packed guest heap.
 */
public final class Bank {
  private final long[] longs;
  private final Object[] objs;
  private int[] results;

  public Bank(int n) {
    if (n < 0) {
      throw new IllegalArgumentException("negative bank");
    }
    this.longs = new long[n];
    this.objs = new Object[n];
    this.results = new int[0];
  }

  public int size() {
    return longs.length;
  }

  public long getLong(int i) {
    return longs[i];
  }

  public void setLong(int i, long v) {
    longs[i] = v;
  }

  public double getDouble(int i) {
    return Double.longBitsToDouble(longs[i]);
  }

  public void setDouble(int i, double v) {
    longs[i] = Double.doubleToRawLongBits(v);
  }

  public Object getObj(int i) {
    return objs[i];
  }

  public void setObj(int i, Object v) {
    objs[i] = v;
  }

  public void clearResults() {
    results = new int[0];
  }

  public void addResult(int slot) {
    int[] n = new int[results.length + 1];
    System.arraycopy(results, 0, n, 0, results.length);
    n[results.length] = slot;
    results = n;
  }

  public int[] results() {
    int[] copy = new int[results.length];
    System.arraycopy(results, 0, copy, 0, results.length);
    return copy;
  }
}
