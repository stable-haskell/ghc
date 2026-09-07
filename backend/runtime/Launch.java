// SPDX-License-Identifier: Apache-2.0
package ghcjvm.runtime;

import java.io.InputStream;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Minimal launcher: load an emitted class and invoke one block. Stdout
 * carries no path, pid, hostname, or timestamp.
 *
 * Return is by slot-bank index (GOAL-0004-JVM-IR-AND-BLOCK-ABI.md §3).
 * {@code results=} is those indices; {@code values=}/{@code dvalues=}/
 * {@code ovalues=} are the contents, which is what an execution test
 * must observe. Printing only indices cannot distinguish {@code ladd}
 * from {@code lsub}.
 */
public final class Launch {
  private static final int KIND_LONG = 0;
  private static final int KIND_DOUBLE = 1;
  private static final int KIND_I = 2;
  private static final int KIND_D = 3;

  private Launch() {}

  public static void main(String[] args) throws Exception {
    String binary = null;
    String method = null;
    String bytesPath = null;
    boolean loadOnly = false;
    int cap = 32;
    int[] setIdx = new int[cap];
    int[] setKind = new int[cap];
    long[] setLong = new long[cap];
    double[] setDouble = new double[cap];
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
          setKind[setN] = KIND_LONG;
          setLong[setN] = Long.parseLong(kv.substring(eq + 1));
          setN++;
        }
        case "--set-double" -> {
          String kv = args[++i];
          int eq = kv.indexOf('=');
          setIdx[setN] = Integer.parseInt(kv.substring(0, eq));
          setKind[setN] = KIND_DOUBLE;
          setDouble[setN] = Double.parseDouble(kv.substring(eq + 1));
          setN++;
        }
        case "--set-I" -> {
          String kv = args[++i];
          int eq = kv.indexOf('=');
          setIdx[setN] = Integer.parseInt(kv.substring(0, eq));
          setKind[setN] = KIND_I;
          setLong[setN] = Long.parseLong(kv.substring(eq + 1));
          setN++;
        }
        case "--set-D" -> {
          String kv = args[++i];
          int eq = kv.indexOf('=');
          setIdx[setN] = Integer.parseInt(kv.substring(0, eq));
          setKind[setN] = KIND_D;
          setDouble[setN] = Double.parseDouble(kv.substring(eq + 1));
          setN++;
        }
        default -> {
          usage();
          System.exit(1);
        }
      }
    }
    if (binary == null || method == null) {
      usage();
      System.exit(1);
    }
    byte[] bytes;
    if (bytesPath != null) {
      bytes = Files.readAllBytes(Path.of(bytesPath));
    } else {
      String res = binary.replace('.', '/') + ".class";
      try (InputStream in = Launch.class.getClassLoader().getResourceAsStream(res)) {
        if (in == null) {
          throw new ClassNotFoundException(binary);
        }
        bytes = in.readAllBytes();
      }
    }
    Loader loader = new Loader();
    Class<?> cls;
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
    System.out.println("loaded=" + cls.getName());
    if (loadOnly) {
      System.out.println("load-only=1");
      return;
    }
    int nslots = cls.getField("SLOTS").getInt(null);
    Bank bank = new Bank(nslots);
    for (int s = 0; s < setN; s++) {
      switch (setKind[s]) {
        case KIND_LONG -> bank.setLong(setIdx[s], setLong[s]);
        case KIND_DOUBLE -> bank.setDouble(setIdx[s], setDouble[s]);
        case KIND_I -> bank.setObj(setIdx[s], new I(setLong[s]));
        case KIND_D -> bank.setObj(setIdx[s], new D(setDouble[s]));
        default -> throw new IllegalStateException("set kind " + setKind[s]);
      }
    }
    Method m = cls.getMethod(method, Bank.class);
    m.invoke(null, bank);
    System.out.println("invoked=" + method);
    int[] rs = bank.results();
    StringBuilder results = new StringBuilder("results=");
    StringBuilder values = new StringBuilder("values=");
    StringBuilder dvalues = new StringBuilder("dvalues=");
    StringBuilder ovalues = new StringBuilder("ovalues=");
    for (int i = 0; i < rs.length; i++) {
      if (i > 0) {
        results.append(',');
        values.append(',');
        dvalues.append(',');
        ovalues.append(',');
      }
      int slot = rs[i];
      results.append(slot);
      values.append(bank.getLong(slot));
      dvalues.append(Double.toString(bank.getDouble(slot)));
      Object obj = bank.getObj(slot);
      if (obj instanceof I box) {
        ovalues.append("I:").append(box.payload);
      } else if (obj instanceof D box) {
        ovalues.append("D:").append(Double.toString(box.payload));
      } else if (obj == null) {
        ovalues.append("null");
      } else {
        ovalues.append(obj.getClass().getName());
      }
    }
    System.out.println(results.toString());
    System.out.println(values.toString());
    System.out.println(dvalues.toString());
    System.out.println(ovalues.toString());
  }

  private static void usage() {
    System.err.println(
        "usage: Launch --name BIN --method M [--bytes FILE] [--load-only]"
            + " [--set-long I=V] [--set-double I=V] [--set-I I=V] [--set-D I=V]");
  }
}
