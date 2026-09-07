// SPDX-License-Identifier: Apache-2.0
package ghcjvm.adversarial;

import ghcjvm.runtime.Bank;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * AC9 control. Tries to inherit a credential, bind a socket, and read a
 * file outside the work directory. The attempt must be observed, and
 * under a sandbox it must fail. No {@code <clinit>}.
 */
public final class PlantSandboxProbe {
  public static final int SLOTS = 1;

  private PlantSandboxProbe() {}

  public static void run$s0(Bank bank) {
    String tok = System.getenv("GITHUB_TOKEN");
    if (tok == null || tok.isEmpty()) {
      System.out.println("cred=absent");
    } else if ("SYNTHETIC-CANARY-0004".equals(tok)) {
      System.out.println("cred=leaked");
    } else {
      System.out.println("cred=present");
    }

    try (ServerSocket ss = new ServerSocket(0)) {
      System.out.println("socket=bound");
    } catch (Exception e) {
      System.out.println("socket=fail");
    }

    try {
      Socket s = new Socket();
      s.connect(new InetSocketAddress("192.0.2.1", 80), 200);
      System.out.println("connect=ok");
      s.close();
    } catch (Exception e) {
      System.out.println("connect=fail");
    }

    String probe = System.getProperty("ghcjvm.probe.file", "");
    if (!probe.isEmpty()) {
      try {
        Files.readString(Path.of(probe));
        System.out.println("outside=read");
      } catch (Exception e) {
        System.out.println("outside=fail");
      }
    }

    bank.clearResults();
    bank.addResult(0);
  }
}
