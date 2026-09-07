// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import ghcjvm.runtime.Bank;

/**
 * HIGH-6 control. A javac-built class whose {@code <clinit>} evaluates
 * {@code CAF = 41+1}. Loaded on the application classpath, {@code
 * Class.forName} runs it and prints {@code clinit-ran=1 CAF=42}. The
 * loader must refuse it, so that line never appears.
 */
public final class PlantClinitCaf {
  public static int CAF;
  public static final int SLOTS = 1;

  static {
    CAF = 41 + 1;
    System.out.println("clinit-ran=1 CAF=" + CAF);
  }

  private PlantClinitCaf() {}

  public static void run$s0(Bank bank) {
    bank.clearResults();
    bank.setLong(0, CAF);
    bank.addResult(0);
  }
}
