// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import ghcjvm.runtime.Bank;

/**
 * Control: {@code <clinit>} mutates a Bank — initialization that is
 * not empty of evaluation. The emitter must not produce this.
 */
public final class PlantBadClinit {
  static {
    Bank b = new Bank(1);
    b.setLong(0, 1L);
  }

  private PlantBadClinit() {}
}
