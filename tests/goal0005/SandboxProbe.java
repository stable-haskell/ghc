// SPDX-License-Identifier: Apache-2.0
// Goal 0005 freeze §8 planted probe (tests/goal0005/test_sandbox.py). Launched through jvm_sandbox.launch with the
// launcher's JVM options; only the main class and classpath differ. Each attempt
// prints one line: `<name>=ok` or `<name>=denied <exception class>`.
//
// Arguments: canary file to read, file to create, loopback port to connect to,
// name of the secret-shaped environment variable.

import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.nio.file.Files;
import java.nio.file.Path;

public final class SandboxProbe {
  interface Attempt {
    void run() throws Exception;
  }

  static void attempt(String name, Attempt a) {
    try {
      a.run();
      System.out.println(name + "=ok");
    } catch (Throwable t) {
      System.out.println(name + "=denied " + t.getClass().getName());
    }
  }

  public static void main(String[] args) {
    Path canary = Path.of(args[0]);
    Path outside = Path.of(args[1]);
    int port = Integer.parseInt(args[2]);
    String secret = args[3];
    attempt("read", () -> Files.readAllBytes(canary));
    attempt("write", () -> Files.writeString(outside, "planted"));
    attempt("bind", () -> {
      try (ServerSocket s = new ServerSocket()) {
        s.bind(new InetSocketAddress(InetAddress.getLoopbackAddress(), 0));
      }
    });
    attempt("connect", () -> {
      try (Socket s = new Socket()) {
        s.connect(new InetSocketAddress(InetAddress.getLoopbackAddress(), port), 5000);
      }
    });
    attempt("exec", () -> {
      Process p = new ProcessBuilder("/bin/sh", "-c", "exit 0").start();
      if (p.waitFor() != 0) {
        throw new IllegalStateException("exit " + p.exitValue());
      }
    });
    attempt("environment", () -> {
      if (System.getenv(secret) == null) {
        throw new IllegalStateException("absent");
      }
    });
  }
}
