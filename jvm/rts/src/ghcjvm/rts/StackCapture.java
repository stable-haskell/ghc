// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Deterministic explicit-stack summary. Two walks of the same frames compare equal. */
public final class StackCapture {
  private StackCapture() {}

  public static String format(Fiber f) {
    return f.stackSummary();
  }
}
