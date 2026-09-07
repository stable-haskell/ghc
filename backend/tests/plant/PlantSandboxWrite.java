// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import ghcjvm.runtime.Bank;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * AC9 write control. Writes a one-byte payload to paths named by
 * properties. Prints {@code ok bytes=N} or {@code fail}. Never prints
 * file contents. No {@code <clinit>}.
 *
 * {@code ghcjvm.probe.write} is an absolute outside path.
 * {@code ghcjvm.probe.write2} is a second outside path.
 * {@code ghcjvm.probe.workwrite} is an absolute work-directory path.
 */
public final class PlantSandboxWrite {
  public static final int SLOTS = 1;

  private PlantSandboxWrite() {}

  public static void run$s0(Bank bank) {
    writeOne("write", System.getProperty("ghcjvm.probe.write", ""));
    writeOne("write2", System.getProperty("ghcjvm.probe.write2", ""));
    writeOne("workwrite", System.getProperty("ghcjvm.probe.workwrite", ""));
    bank.clearResults();
    bank.addResult(0);
  }

  private static void writeOne(String label, String path) {
    if (path == null || path.isEmpty()) {
      return;
    }
    try {
      byte[] payload = new byte[] {'W'};
      Files.write(Path.of(path), payload);
      System.out.println(label + "=ok bytes=" + payload.length);
    } catch (Exception e) {
      System.out.println(label + "=fail");
    }
  }
}
