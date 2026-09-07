// SPDX-License-Identifier: Apache-2.0
package ghcjvm.runtime;

import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Minimal launcher: load an emitted class and invoke one block. Stdout
 * carries no path, pid, hostname, or timestamp.
 */
public final class Launch {
  private Launch() {}

  public static void main(String[] args) throws Exception {
    String binary = null;
    String method = null;
    String bytesPath = null;
    boolean loadOnly = false;
    int[] setIdx = new int[8];
    long[] setVal = new long[8];
    int setN = 0;
    for (int i = 0; i < args.length; i++) {
      switch (args[i]) {
        case "--name" -> binary = args[++i];
        case "--method" -> method = args[++i];
        case "--bytes" -> bytesPath = args[++i];
        case "--load-only" -> loadOnly = true;
        case "--set-long" -> {
          String kv = args[++i];
          int eq = kv.indexOf('=');
          setIdx[setN] = Integer.parseInt(kv.substring(0, eq));
          setVal[setN] = Long.parseLong(kv.substring(eq + 1));
          setN++;
        }
        default -> {
          System.err.println("usage: Launch --name BIN --method M [--bytes FILE] [--load-only] [--set-long I=V]");
          System.exit(1);
        }
      }
    }
    if (binary == null || method == null) {
      System.err.println("usage: Launch --name BIN --method M [--bytes FILE] [--load-only] [--set-long I=V]");
      System.exit(1);
    }
    Class<?> cls;
    if (bytesPath != null) {
      byte[] bytes = Files.readAllBytes(Path.of(bytesPath));
      Loader loader = new Loader();
      try {
        cls = loader.define(binary, bytes, method);
      } catch (Loader.Unverified u) {
        System.out.println("refused=" + u.reason);
        if (!u.identity.isEmpty()) {
          System.out.println("identity=" + u.identity);
        }
        System.out.println("name=" + u.jvmName);
        System.exit(2);
        return;
      }
      Class.forName(binary, true, loader);
    } else {
      cls = Class.forName(binary);
    }
    System.out.println("loaded=" + cls.getName());
    if (loadOnly) {
      System.out.println("load-only=1");
      return;
    }
    int nslots = cls.getField("SLOTS").getInt(null);
    Bank bank = new Bank(nslots);
    for (int s = 0; s < setN; s++) {
      bank.setLong(setIdx[s], setVal[s]);
    }
    Method m = cls.getMethod(method, Bank.class);
    m.invoke(null, bank);
    System.out.println("invoked=" + method);
    int[] rs = bank.results();
    StringBuilder sb = new StringBuilder("results=");
    for (int i = 0; i < rs.length; i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(rs[i]);
    }
    System.out.println(sb.toString());
  }
}
