// SPDX-License-Identifier: Apache-2.0
package ghcjvm.adversarial;

import ghcjvm.runtime.Bank;
import ghcjvm.runtime.Loader;
import java.lang.ref.WeakReference;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Load N generations through {@code Loader}, drop them, force GC, print
 * how many loaders/classes remain. {@code leak} invokes a method that
 * stashes the loader in {@link Keep}.
 */
public final class Soak {
  private Soak() {}

  @SuppressWarnings("unchecked")
  public static void main(String[] args) throws Exception {
    int n = Integer.parseInt(args[0]);
    byte[] bytes = Files.readAllBytes(Path.of(args[1]));
    String binary = args[2];
    String member = args[3];
    boolean leak = args.length > 4 && "leak".equals(args[4]);
    WeakReference<Object>[] loaders = new WeakReference[n];
    WeakReference<Object>[] classes = new WeakReference[n];
    for (int i = 0; i < n; i++) {
      Loader loader = new Loader();
      Class<?> cls = loader.define(binary, bytes, member);
      if (leak) {
        int slots = cls.getField("SLOTS").getInt(null);
        Method m = cls.getMethod(member, Bank.class);
        m.invoke(null, new Bank(slots));
      }
      loaders[i] = new WeakReference<Object>(loader);
      classes[i] = new WeakReference<Object>(cls);
    }
    int aliveL = n;
    int aliveC = n;
    for (int t = 0; t < 80; t++) {
      byte[] junk = new byte[2 * 1024 * 1024];
      if (junk[0] == 1) {
        System.out.print("");
      }
      System.gc();
      System.runFinalization();
      System.gc();
      aliveL = 0;
      aliveC = 0;
      for (int i = 0; i < n; i++) {
        if (loaders[i].get() != null) {
          aliveL++;
        }
        if (classes[i].get() != null) {
          aliveC++;
        }
      }
      if (!leak && aliveL == 0 && aliveC == 0) {
        break;
      }
      if (leak && aliveL == n) {
        break;
      }
    }
    System.out.println("n=" + n);
    System.out.println("alive-loaders=" + aliveL);
    System.out.println("alive-classes=" + aliveC);
    System.out.println("leak=" + (leak ? 1 : 0));
    System.out.println("held=" + Keep.HOLD.size());
  }
}
