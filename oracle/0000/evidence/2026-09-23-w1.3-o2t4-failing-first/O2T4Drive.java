// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Failing-first / after driver for O2T-4 (evidence-only; not a jvm test entry). */
public final class O2T4Drive {
  public static void main(String[] args) {
    int n = args.length > 0 ? Integer.parseInt(args[0]) : MVarCheck.O2T4_SAMPLE;
    long t0 = System.nanoTime();
    int nulls = MVarCheck.o2t4NullTakes(n);
    long ms = (System.nanoTime() - t0) / 1_000_000L;
    System.out.println("O2T-4 nullContinues=" + nulls + "/" + n + " elapsed_ms=" + ms);
    System.out.println("O2T-4 fn-bound " + MVarCheck.O2T4_FN_BOUND);
    System.out.println("O2T-4 tip=" + System.getProperty("o2t4.tip", "unknown"));
    System.exit(nulls == 0 ? 0 : 1);
  }
}
