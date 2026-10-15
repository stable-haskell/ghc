// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * Checks for {@link RuntimeGlobalStore} (Goal 0028 refill R4): first-wins GET-or-SET slots,
 * sharedCAF-side loser ownership, refusal of stale/foreign candidates, racy single-winner
 * installation, {@link StableTable#RUNTIME} rooting of the winner, quiescent close, and
 * event/timer lane independence.
 *
 * <p>{@link StableTable#RUNTIME} is program-global, so every test frees its non-winner
 * candidates and closes the lanes it occupied; the run ends with both lanes empty and no
 * residue in {@code RUNTIME}.
 */
public final class RuntimeGlobalStoreCheck {
  private RuntimeGlobalStoreCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static boolean refuses(Throwing t) {
    try {
      t.run();
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    }
    return false;
  }

  private interface Throwing {
    void run();
  }

  /** Frees {@code sp} from RUNTIME when still registered; never throws for test hygiene. */
  private static void freeQuiet(StableTable.StablePtr sp) {
    if (sp != null && StableTable.RUNTIME.contains(sp)) {
      StableTable.RUNTIME.free(sp.id);
    }
  }

  private static boolean liveContainsIdentity(StableTable.StablePtr sp) {
    for (StableTable.StablePtr p : StableTable.RUNTIME.livePtrs()) {
      if (p == sp) {
        return true;
      }
    }
    return false;
  }

  public static void main(String[] args) throws Exception {
    RuntimeGlobalStore event = RuntimeGlobalStore.systemEventThread();
    RuntimeGlobalStore timer = RuntimeGlobalStore.systemTimerThread();
    try {
      freshGetNull(event, timer);
      firstWinnerLoserKeptAndPureGet(event);
      staleAndForeignRefused(event);
      raceOneWinner(event);
      eventVsTimerIndependence(event, timer);
      if (!FAILURES.isEmpty()) {
        System.out.println("failed: " + FAILURES);
        System.exit(1);
      }
      System.out.println("globalstore-cases " + passed);
    } finally {
      // Program-global cleanup: lanes empty, every candidate freed.
      try {
        event.closeQuiescent();
      } catch (IllegalStateException expected) {
        // A failed assertion may leave a wedged lane; report residue below instead.
      }
      try {
        timer.closeQuiescent();
      } catch (IllegalStateException expected) {
        // Same as above.
      }
    }
    check(
        "cleanup-no-residue",
        event.getOrSet(null) == null
            && timer.getOrSet(null) == null
            && StableTable.RUNTIME.livePtrs().isEmpty(),
        "lanes occupied or RUNTIME not empty");
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("globalstore-clean " + passed);
  }

  private static void freshGetNull(RuntimeGlobalStore event, RuntimeGlobalStore timer) {
    check(
        "fresh-GET-null",
        event.getOrSet(null) == null && timer.getOrSet(null) == null,
        "fresh lane GET not null");
  }

  private static void firstWinnerLoserKeptAndPureGet(RuntimeGlobalStore event) {
    StableTable.StablePtr a = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr b = StableTable.RUNTIME.mkPtr(new Object());
    try {
      StableTable.StablePtr r1 = event.getOrSet(a);
      StableTable.StablePtr r2 = event.getOrSet(b);
      StableTable.StablePtr g = event.getOrSet(null);
      check("first-winner", r1 == a && r2 == a && g == a, "SET a, SET b, GET did not yield a");
      check(
          "loser-kept-registered",
          StableTable.RUNTIME.contains(a) && StableTable.RUNTIME.contains(b),
          "store freed or dropped the loser");
      StableTable.StablePtr g2 = event.getOrSet(null);
      check(
          "null-pure-GET-no-clear",
          g2 == a && event.getOrSet(null) == a && StableTable.RUNTIME.contains(a),
          "null GET cleared or moved the slot");
      check("root-winner-in-livePtrs", liveContainsIdentity(a), "winner not rooted in livePtrs");

      // Quiescent close frees the winner only; the loser stays the caller's to free.
      event.closeQuiescent();
      check(
          "close-frees-winner-only",
          !StableTable.RUNTIME.contains(a)
              && StableTable.RUNTIME.contains(b)
              && !liveContainsIdentity(a),
          "close freed loser or kept winner rooted");
      check(
          "post-close-GET-null",
          event.getOrSet(null) == null,
          "GET after close not null");
      event.closeQuiescent();
      check(
          "close-idempotent",
          event.getOrSet(null) == null,
          "second close not a no-op");

      // Post-close SET wins anew, then is closed again.
      StableTable.StablePtr c = StableTable.RUNTIME.mkPtr(new Object());
      try {
        check(
            "post-close-SET-wins-anew",
            event.getOrSet(c) == c && event.getOrSet(null) == c,
            "SET after close did not win");
      } finally {
        event.closeQuiescent();
        check(
            "post-close-SET-closed",
            !StableTable.RUNTIME.contains(c) && event.getOrSet(null) == null,
            "re-won slot did not close cleanly");
      }
    } finally {
      // Loser b was never owned by the store (sharedCAF side frees it); a/c are freed
      // by closeQuiescent above, but freeQuiet tolerates assertion-time residue.
      freeQuiet(a);
      freeQuiet(b);
      try {
        event.closeQuiescent();
      } catch (IllegalStateException expected) {
        // Residue reported by cleanup-no-residue.
      }
    }
  }

  private static void staleAndForeignRefused(RuntimeGlobalStore event) {
    StableTable.StablePtr stale = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.RUNTIME.free(stale.id);
    check(
        "stale-candidate-refused",
        refuses(() -> event.getOrSet(stale)) && event.getOrSet(null) == null,
        "stale candidate accepted or slot disturbed");

    StableTable foreign = new StableTable();
    StableTable.StablePtr alien = foreign.mkPtr(new Object());
    try {
      check(
          "foreign-table-refused",
          refuses(() -> event.getOrSet(alien)) && event.getOrSet(null) == null,
          "foreign-table candidate accepted or slot disturbed");
    } finally {
      foreign.free(alien.id);
    }
  }

  private static void raceOneWinner(RuntimeGlobalStore event) throws Exception {
    final int n = 8;
    List<StableTable.StablePtr> candidates = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      candidates.add(StableTable.RUNTIME.mkPtr(new Object()));
    }
    try {
      CountDownLatch ready = new CountDownLatch(n);
      CountDownLatch go = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(n);
      StableTable.StablePtr[] seen = new StableTable.StablePtr[n];
      List<Thread> threads = new ArrayList<>(n);
      for (int i = 0; i < n; i++) {
        final int at = i;
        Thread t =
            new Thread(
                () -> {
                  ready.countDown();
                  try {
                    if (!go.await(60, TimeUnit.SECONDS)) {
                      return;
                    }
                  } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                    return;
                  }
                  seen[at] = event.getOrSet(candidates.get(at));
                  done.countDown();
                });
        threads.add(t);
        t.start();
      }
      if (!ready.await(60, TimeUnit.SECONDS)) {
        check("race-one-winner", false, "racers did not start");
        return;
      }
      go.countDown();
      if (!done.await(60, TimeUnit.SECONDS)) {
        check("race-one-winner", false, "racers did not finish");
        for (Thread t : threads) {
          t.interrupt();
        }
        return;
      }
      StableTable.StablePtr w = event.getOrSet(null);
      boolean oneWinner = w != null;
      boolean allSawWinner = true;
      boolean winnerIsCandidate = false;
      boolean allRegistered = true;
      for (int i = 0; i < n; i++) {
        if (seen[i] != w) {
          allSawWinner = false;
        }
        if (candidates.get(i) == w) {
          winnerIsCandidate = true;
        }
        if (!StableTable.RUNTIME.contains(candidates.get(i))) {
          allRegistered = false;
        }
      }
      check(
          "race-one-winner",
          oneWinner && allSawWinner && winnerIsCandidate && allRegistered,
          "winners diverged or a candidate was dropped");
    } finally {
      try {
        event.closeQuiescent();
      } catch (IllegalStateException expected) {
        // Residue reported by cleanup-no-residue.
      }
      for (StableTable.StablePtr sp : candidates) {
        freeQuiet(sp);
      }
    }
  }

  private static void eventVsTimerIndependence(
      RuntimeGlobalStore event, RuntimeGlobalStore timer) {
    StableTable.StablePtr e = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr t = StableTable.RUNTIME.mkPtr(new Object());
    try {
      check(
          "event-vs-timer-independence",
          event.getOrSet(e) == e && timer.getOrSet(t) == t
              && event.getOrSet(null) == e && timer.getOrSet(null) == t,
          "lanes not independent");
      event.closeQuiescent();
      check(
          "event-close-keeps-timer",
          event.getOrSet(null) == null
              && timer.getOrSet(null) == t
              && StableTable.RUNTIME.contains(t),
          "event close disturbed the timer lane");
      timer.closeQuiescent();
      check(
          "timer-close-idempotent",
          timer.getOrSet(null) == null && !StableTable.RUNTIME.contains(t),
          "timer close left residue");
    } finally {
      freeQuiet(e);
      freeQuiet(t);
      try {
        event.closeQuiescent();
      } catch (IllegalStateException expected) {
        // Residue reported by cleanup-no-residue.
      }
      try {
        timer.closeQuiescent();
      } catch (IllegalStateException expected) {
        // Residue reported by cleanup-no-residue.
      }
    }
  }
}
