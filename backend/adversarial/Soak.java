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

  static final long WITNESS_A = 7L;
  static final long WITNESS_B = 5L;

  @SuppressWarnings("unchecked")
  public static void main(String[] args) throws Exception {
    long witness = 0L;
    int invoked = 0;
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
      // Both arms EXECUTE, and the clean arm carries a WITNESS. It used
      // to define without invoking, so it measured reclamation after
      // definition only. Moving the invoke was not enough by itself:
      // with an all-zero Bank the result is 0, so nothing observed
      // whether the call happened. Non-zero inputs and an accumulated
      // sum make the execution visible, and deleting the invoke makes
      // the printed witness wrong rather than silently identical.
      int slots = cls.getField("SLOTS").getInt(null);
      Method m = cls.getMethod(member, Bank.class);
      Bank bank = new Bank(slots);
      // Only initialise slots the fixture declares. PlantLeak declares
      // SLOTS=1, so writing slot 1 unconditionally threw before the
      // invocation and destroyed the leak control.
      if (slots > 0) {
        bank.setLong(0, WITNESS_A);
      }
      if (slots > 1) {
        bank.setLong(1, WITNESS_B);
      }
      m.invoke(null, bank);
      int[] res = bank.results();
      if (res.length > 0) {
        witness += bank.getLong(res[0]);
        invoked++;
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
    System.out.println("invoked=" + invoked);
    System.out.println("witness=" + witness);
  }
}
