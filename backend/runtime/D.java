// SPDX-License-Identifier: Apache-2.0
package ghcjvm.runtime;

/** Boxed {@code D#}. Ordinary JVM object. */
public final class D {
  public final double payload;

  public D(double payload) {
    this.payload = payload;
  }
}
