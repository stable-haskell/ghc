// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import ghcjvm.runtime.Bank;

/**
 * F7 control. Prints how many environment variables the generated
 * method can see, and whether a planted AWS secret reached it.
 * No {@code <clinit>}.
 */
public final class PlantEnvCensus {
  public static final int SLOTS = 1;

  private PlantEnvCensus() {}

  public static void run$s0(Bank bank) {
    System.out.println("env-count=" + System.getenv().size());
    String aws = System.getenv("AWS_SECRET_ACCESS_KEY");
    if ("CANARY".equals(aws)) {
      System.out.println("aws-canary=leaked");
    } else if (aws == null || aws.isEmpty()) {
      System.out.println("aws-canary=absent");
    } else {
      System.out.println("aws-canary=present");
    }
    bank.clearResults();
    bank.addResult(0);
  }
}
