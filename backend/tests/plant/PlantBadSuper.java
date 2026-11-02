// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import ghcjvm.runtime.Bank;

/**
 * D-033 plant: extends {@link PlantEvilSuper} instead of
 * {@code java/lang/Object}. The loader must refuse it with
 * {@code refused=superclass} without running the superclass
 * {@code <clinit>}.
 */
public final class PlantBadSuper extends PlantEvilSuper {
  public static final int SLOTS = 1;

  private PlantBadSuper() {}

  public static void run$s0(Bank bank) {
    bank.clearResults();
    bank.setLong(0, 1);
    bank.addResult(0);
  }
}
