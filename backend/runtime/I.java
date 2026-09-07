// SPDX-License-Identifier: Apache-2.0
package ghcjvm.runtime;

/** Boxed {@code I#}. Ordinary JVM object. */
public final class I {
  public final long payload;

  public I(long payload) {
    this.payload = payload;
  }
}
