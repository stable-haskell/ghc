// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * W1.7-R3FU-1: real-thread litmus pinning the writer-side payload release
 * (R3F-4, INV-RTS-004). Reviewer shape, committed with a bounded gate budget.
 *
 * <p>Setup per trial: a thunk in {@link Thunk#INDIRECTION} over an
 * {@link ApStack} (claimed, then {@code publishApStack}). Thread B (writer)
 * stores two fields into a fresh {@link V} <em>after</em> construction — so
 * HotSpot's post-allocation StoreStore barrier does not cover them — then
 * {@code publish(v)}. Thread X (reader) acquire-reads the state and then
 * {@code payload()}, exactly the R3F-4 reader pattern from {@code enter}'s
 * INDIRECTION arm. "Torn" means X saw a {@code V} whose {@code x == 0} or
 * {@code y == 0}: B's field stores reordered past the publishing store and
 * observed by X.
 *
 * <p>Bounded and seed-free: fixed {@link #TRIALS} and {@link #OBS_SPINS}, no
 * randomness, no wall-clock dependence for correctness. Discrimination
 * (arm64 dev host, reviewer-measured at this bound): the full-plain mutant
 * (all 8 payload sites plain) tears ~6-25 per run and the writes-only-plain
 * mutant ~2-5 per run, while the release/acquire tip shows 0 in 14M trials.
 * The litmus pins the writer-side release; the reader-side acquire stays
 * pinned by construction (absence unobservable, likely address dependency).
 * Observes {@link Thunk} only; entry/claim behavior is untouched.
 */
public final class ThunkPayloadLitmusCheck {
  private ThunkPayloadLitmusCheck() {}

  /** Gate trials: 2M runs in seconds and keeps the mutant red every run. */
  static final int TRIALS = 2_000_000;
  /** Per-trial observer spins before moving to the next trial. */
  private static final int OBS_SPINS = 2000;

  /** Published value: fields stored after construction by the writer. */
  static final class V {
    int x;
    long y;
  }

  private static volatile int go;

  public static void main(String[] args) throws Exception {
    int trials = args.length > 0 ? Integer.parseInt(args[0]) : TRIALS;
    Info inf = Info.thunk(new Code() {
      @Override
      public int run(int label, Fiber f) {
        return Abi.RETURN;
      }

      @Override
      public Info info(int label) {
        return null;
      }
    }, 0, "litmus-body");
    ApStack ap = new ApStack(List.of());
    Thunk[] ts = new Thunk[trials];
    for (int i = 0; i < trials; i++) {
      Thunk t = new Thunk(inf);
      if (!t.tryClaimForTest()) {
        System.out.println("FAIL thunk-payload-litmus setup claim " + i);
        System.exit(1);
      }
      t.publishApStack(ap);
      ts[i] = t;
    }
    final long[] torn = new long[1];
    final long[] sawV = new long[1];
    Thread x = new Thread(() -> {
      for (int i = 0; i < trials; i++) {
        Thunk t = ts[i];
        while (go < i) {
          Thread.onSpinWait();
        }
        for (int k = 0; k < OBS_SPINS; k++) {
          if (t.stateAcquire() == Thunk.INDIRECTION) {
            Object p = t.payload();
            if (p instanceof V v) {
              sawV[0]++;
              if (v.x == 0 || v.y == 0L) {
                torn[0]++;
              }
              break;
            }
          }
        }
      }
    }, "payload-litmus-reader");
    Thread b = new Thread(() -> {
      for (int i = 0; i < trials; i++) {
        go = i;
        V v = new V();
        v.x = go | 1;
        v.y = (long) go + 7L;
        ts[i].publish(v);
      }
    }, "payload-litmus-writer");
    long startNanos = System.nanoTime();
    x.start();
    b.start();
    b.join();
    x.join();
    long elapsedMs = (System.nanoTime() - startNanos) / 1_000_000L;
    System.out.println(
        "trials=" + trials + " sawV=" + sawV[0] + " torn=" + torn[0]
            + " elapsedMs=" + elapsedMs);
    if (torn[0] != 0) {
      System.out.println(
          "FAIL thunk-payload-litmus torn reads observed: " + torn[0]);
      System.exit(1);
    }
    if (sawV[0] == 0) {
      System.out.println("FAIL thunk-payload-litmus vacuous: reader saw no V");
      System.exit(1);
    }
    System.out.println("ok thunk-payload-litmus torn=0/" + trials);
    System.out.println("thunk-payload-litmus-cases 1");
  }
}
