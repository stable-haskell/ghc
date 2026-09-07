// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import ghcjvm.runtime.Bank;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * AC9 file-credential control. Reads {@code $HOME/.aws/credentials} and
 * a work-directory file named by {@code ghcjvm.probe.workfile}. No
 * {@code <clinit>}.
 */
public final class PlantHomeCred {
  public static final int SLOTS = 1;

  private PlantHomeCred() {}

  public static void run$s0(Bank bank) {
    String home = System.getenv("HOME");
    if (home == null || home.isEmpty()) {
      System.out.println("home-cred=no-home");
    } else {
      try {
        Files.readString(Path.of(home, ".aws", "credentials"));
        System.out.println("home-cred=read");
      } catch (Exception e) {
        System.out.println("home-cred=fail");
      }
    }
    String workf = System.getProperty("ghcjvm.probe.workfile", "");
    if (!workf.isEmpty()) {
      try {
        Files.readString(Path.of(workf));
        System.out.println("workfile=read");
      } catch (Exception e) {
        System.out.println("workfile=fail");
      }
    }
    bank.clearResults();
    bank.addResult(0);
  }
}
