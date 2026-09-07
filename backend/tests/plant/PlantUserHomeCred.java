// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import ghcjvm.runtime.Bank;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * AC9 control. Reads paths under {@code user.home} (passwd, not the
 * harness {@code Path.home()}) and a work-directory file. Prints
 * {@code read bytes=N} or {@code fail}. Never prints file contents.
 * No {@code <clinit>}.
 *
 * Property {@code ghcjvm.probe.rels} is a colon-separated list of
 * relatives. {@code ghcjvm.probe.workfile} is an absolute work path.
 */
public final class PlantUserHomeCred {
  public static final int SLOTS = 1;

  private PlantUserHomeCred() {}

  public static void run$s0(Bank bank) {
    String home = System.getProperty("user.home", "");
    String rels = System.getProperty("ghcjvm.probe.rels", "");
    if (!home.isEmpty() && !rels.isEmpty()) {
      for (String rel : rels.split(":")) {
        if (rel.isEmpty()) {
          continue;
        }
        try {
          byte[] data = Files.readAllBytes(Path.of(home, rel.split("/")));
          System.out.println(rel + "=read bytes=" + data.length);
        } catch (Exception e) {
          System.out.println(rel + "=fail");
        }
      }
    }
    String workf = System.getProperty("ghcjvm.probe.workfile", "");
    if (!workf.isEmpty()) {
      try {
        byte[] data = Files.readAllBytes(Path.of(workf));
        System.out.println("workfile=read bytes=" + data.length);
      } catch (Exception e) {
        System.out.println("workfile=fail");
      }
    }
    bank.clearResults();
    bank.addResult(0);
  }
}
