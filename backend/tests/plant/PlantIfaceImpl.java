// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import ghcjvm.runtime.Bank;

/**
 * D-042 plant: implements {@link PlantEvilDefault} (default method plus
 * {@code <clinit>}) but has no {@code <clinit>} of its own. The loader
 * must refuse it with {@code refused=interfaces} without running the
 * interface {@code <clinit>}.
 */
public final class PlantIfaceImpl implements PlantEvilDefault {
  public static final int SLOTS = 1;

  private PlantIfaceImpl() {}

  public static void run$s0(Bank bank) {
    bank.clearResults();
    bank.setLong(0, 1);
    bank.addResult(0);
  }
}
