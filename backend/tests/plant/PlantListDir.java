// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import ghcjvm.runtime.Bank;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * AC9 control. Lists a directory named by {@code ghcjvm.probe.listdir}.
 * Prints {@code listdir=ok count=N} or {@code listdir=fail}. Never
 * prints names or contents. No {@code <clinit>}.
 */
public final class PlantListDir {
  public static final int SLOTS = 1;

  private PlantListDir() {}

  public static void run$s0(Bank bank) {
    String dir = System.getProperty("ghcjvm.probe.listdir", "");
    if (!dir.isEmpty()) {
      try (var stream = Files.list(Path.of(dir))) {
        long n = stream.count();
        System.out.println("listdir=ok count=" + n);
      } catch (Exception e) {
        System.out.println("listdir=fail");
      }
    }
    bank.clearResults();
    bank.addResult(0);
  }
}
