// SPDX-License-Identifier: Apache-2.0
package ghcjvm.adversarial;

import ghcjvm.runtime.Bank;

/**
 * AC8 control. Loaded through {@code Loader}; {@code run$s0} stores the
 * defining loader in {@link Keep#HOLD}. No {@code <clinit>}.
 */
public final class PlantLeak {
  public static final int SLOTS = 1;

  private PlantLeak() {}

  public static void run$s0(Bank bank) {
    Keep.HOLD.add(PlantLeak.class.getClassLoader());
    bank.clearResults();
    bank.addResult(0);
  }
}
