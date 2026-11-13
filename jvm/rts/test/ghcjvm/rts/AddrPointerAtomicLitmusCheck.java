// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Pointer-CAS contention litmus: failed pointer CAS never stores, and
 * every contended witness coheres with the live table — never a torn
 * word, never an invented carrier, never a stale straddle.
 *
 * <p>Setup per trial: a fresh source cell registered to shared target
 * {@code T0} (word {@code W0}). Thread W (writer) runs one {@code
 * exchangeAddr(cell, V1)} per trial, moving the cell {@code W0 -> W1} and
 * — under the repaired publication discipline — atomically publishing
 * the {@code V1} record on the same source monitor. Thread R (reader)
 * runs {@code OBS_SPINS} {@code casAddr(cell, nullAddr#, V1)} probes per
 * trial: the expectation (0) matches neither {@code W0} nor {@code W1},
 * so every probe loses on the raw comparison and must store nothing. A
 * probe that runs before the writer's critical section witnesses {@code
 * W0} against the {@code T0} record and decodes the registered prior; a
 * probe that runs after witnesses {@code W1} against the published
 * {@code V1} record and decodes the update. No probe can straddle the
 * RMW and the publish (both sit under the shared source monitor), so a
 * stale witness is impossible here — unlike the unrepaired bytes, where
 * every post-swap probe refused stale. "Torn" means a probe decoded a
 * different address, refused with any other message, threw any other
 * throwable, or the writer's own witness failed to decode (the writer
 * runs once per trial and the reader never stores, so the writer always
 * witnesses {@code W0}).
 *
 * <p>Bounded and seed-free: fixed {@link #TRIALS} and {@link #OBS_SPINS},
 * no randomness, no wall-clock dependence for correctness. The verdict
 * pins four properties: (a) every probe is accounted (decoded-prior +
 * decoded-updated + stale-refusal == {@code TRIALS * OBS_SPINS}),
 * proving no torn witness and no invented carrier under contention; (b)
 * the stale count is exactly zero, proving no probe ever observed a
 * table/word straddle; (c) every trial's final raw word is exactly
 * {@code W1}, proving the losers' CAS never stored; (d) the single
 * writer's witness always decodes, proving the swap itself is atomic
 * against the contending losers. The prior/updated mix is reported but
 * not pinned (schedule-dependent, honestly either way).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -Xverify:all -cp <rts-classes>:<this>
 * ghcjvm.rts.AddrPointerAtomicLitmusCheck [trials]}.
 */
public final class AddrPointerAtomicLitmusCheck {
  private AddrPointerAtomicLitmusCheck() {}

  /** Gate trials: bounded setup (one 16-byte source owner per trial). */
  static final int TRIALS = 20_000;
  /** Per-trial losing-CAS probes by the reader. */
  private static final int OBS_SPINS = 10;

  private static volatile int go;

  public static void main(String[] args) throws Exception {
    int trials = args.length > 0 ? Integer.parseInt(args[0]) : TRIALS;
    if (trials <= 0) {
      System.out.println("FAIL addrpointeratomic-litmus non-positive trials " + trials);
      System.exit(1);
    }
    NativeSegment t0 = new NativeSegment(8);
    NativeSegment t1 = new NativeSegment(8);
    long w0 = t0.baseAddress();
    long w1 = t1.baseAddress();
    Addr v1 = t1.addr(0);
    Addr expectNull = Addr.nullAddr();
    NativeSegment[] srcs = new NativeSegment[trials];
    Addr[] bases = new Addr[trials];
    try {
      for (int i = 0; i < trials; i++) {
        NativeSegment src = new NativeSegment(16);
        src.setLong(0, w0);
        Addr.installPointerCells(
            src, java.util.Map.of(0L, new Addr.PointerTarget(t0, 0)));
        srcs[i] = src;
        bases[i] = src.addr(0);
      }
      final long[] sawPrior = new long[1];
      final long[] sawUpdated = new long[1];
      final long[] sawStale = new long[1];
      final long[] torn = new long[1];
      final long[] writerAnomaly = new long[1];
      final Throwable[] failure = new Throwable[1];
      Thread r = new Thread(() -> {
        try {
          for (int i = 0; i < trials; i++) {
            Addr base = bases[i];
            while (go < i) {
              Thread.onSpinWait();
            }
            for (int k = 0; k < OBS_SPINS; k++) {
              try {
                Addr witness = AddrPointerAtomicOps.casAddr(base, expectNull, v1);
                if (witness.profile() == Addr.Profile.NATIVE && witness.token == 0) {
                  if (witness.owner == t0) {
                    sawPrior[0]++;
                  } else if (witness.owner == t1) {
                    sawUpdated[0]++;
                  } else {
                    torn[0]++;
                  }
                } else {
                  torn[0]++;
                }
              } catch (IllegalStateException stale) {
                String message = stale.getMessage();
                if (message != null && message.contains("stale or unregistered pointer word")) {
                  sawStale[0]++;
                } else {
                  torn[0]++;
                }
              }
            }
          }
        } catch (Throwable t) {
          failure[0] = t;
        }
      }, "ptrcas-litmus-reader");
      Thread w = new Thread(() -> {
        try {
          for (int i = 0; i < trials; i++) {
            go = i;
            for (int s = 0; s < 30; s++) {
              Thread.onSpinWait();
            }
            try {
              Addr witness = AddrPointerAtomicOps.exchangeAddr(bases[i], v1);
              if (!(witness.profile() == Addr.Profile.NATIVE
                  && witness.token == 0 && witness.owner == t0)) {
                writerAnomaly[0]++;
              }
            } catch (Throwable t) {
              writerAnomaly[0]++;
              if (failure[0] == null) {
                failure[0] = t;
              }
            }
          }
        } catch (Throwable t) {
          failure[0] = t;
        }
      }, "ptrcas-litmus-writer");
      long startNanos = System.nanoTime();
      r.start();
      w.start();
      w.join();
      r.join();
      long elapsedMs = (System.nanoTime() - startNanos) / 1_000_000L;
      long expected = (long) trials * OBS_SPINS;
      long observed = sawPrior[0] + sawUpdated[0] + sawStale[0];
      System.out.println("trials=" + trials + " sawPrior=" + sawPrior[0]
          + " sawUpdated=" + sawUpdated[0] + " sawStale=" + sawStale[0] + " torn=" + torn[0]
          + " writerAnomaly=" + writerAnomaly[0] + " elapsedMs=" + elapsedMs);
      if (failure[0] != null) {
        System.out.println("FAIL addrpointeratomic-litmus thread failure: " + failure[0]);
        System.exit(1);
      }
      if (observed != expected) {
        System.out.println("FAIL addrpointeratomic-litmus unaccounted probes: observed "
            + observed + " expected " + expected);
        System.exit(1);
      }
      if (torn[0] != 0) {
        System.out.println("FAIL addrpointeratomic-litmus torn/invented witnesses: " + torn[0]);
        System.exit(1);
      }
      if (sawStale[0] != 0) {
        System.out.println("FAIL addrpointeratomic-litmus stale witnesses under "
            + "monitor-serialized publication: " + sawStale[0]);
        System.exit(1);
      }
      if (writerAnomaly[0] != 0) {
        System.out.println(
            "FAIL addrpointeratomic-litmus writer witness anomaly: " + writerAnomaly[0]);
        System.exit(1);
      }
      // Every trial's final raw word is exactly W1: the losing reader
      // probes never stored under contention.
      for (int i = 0; i < trials; i++) {
        if (srcs[i].getLong(0) != w1) {
          System.out.println("FAIL addrpointeratomic-litmus final word moved at trial " + i);
          System.exit(1);
        }
      }
      System.out.println("ok addrpointeratomic-litmus torn=0/" + expected);
      System.out.println("addrpointeratomic-litmus-cases 1");
    } finally {
      for (NativeSegment src : srcs) {
        if (src != null) {
          src.close();
        }
      }
      t1.close();
      t0.close();
    }
  }
}
