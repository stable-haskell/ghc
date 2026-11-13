// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * Focused checks for the Goal 0028 signal CAF: the third first-winner slot (the GHC.Conc.Signal
 * handler-table store behind {@code getOrSetGHCConcSignalSignalHandlerStore}), the carrier contract
 * of the FFI leg, and the {@link SignalSharedCaf} winner/loser protocol (losers freed, winner
 * {@code StablePtr} live until program quiescence).
 *
 * <p>Pure Java: no native access, no signals, no dispositions, no delivery. Runs in its own JVM
 * (the slot is program-wide and the event/timer lanes must stay empty throughout): {@code java -cp
 * <classes> ghcjvm.rts.SignalSharedCafCheck}. Exits nonzero on any failure. Leaves the signal slot
 * empty and frees every test registration.
 */
public final class SignalSharedCafCheck {
  private SignalSharedCafCheck() {}

  private static int checks;

  public static void main(String[] args) throws Exception {
    RuntimeGlobalStore signal = RuntimeGlobalStore.systemSignalHandlerStore();
    try {
      freshGet(signal);
      legFirstWinner(signal);
      legRefusals(signal);
      legCloseCycle(signal);
      helperProtocol(signal);
      helperRace(signal);
    } finally {
      try {
        signal.closeQuiescent();
      } catch (IllegalStateException expected) {
        // A failed assertion may wedge the lane; residue is reported below instead.
      }
      for (StableTable.StablePtr sp : new ArrayList<>(StableTable.RUNTIME.livePtrs())) {
        StableTable.RUNTIME.free(sp.id);
      }
    }
    check("cleanup: signal slot empty", signal.getOrSet(null) == null);
    check("cleanup: event lane untouched",
        RuntimeGlobalStore.systemEventThread().getOrSet(null) == null);
    check("cleanup: timer lane untouched",
        RuntimeGlobalStore.systemTimerThread().getOrSet(null) == null);
    check("cleanup: no RUNTIME residue", StableTable.RUNTIME.livePtrs().isEmpty());
    System.out.println("SignalSharedCafCheck: " + checks + " checks passed");
  }

  private static void freshGet(RuntimeGlobalStore signal) {
    check("fresh leg GET null-carrier yields nullAddr",
        isNullAddr(EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(null)));
    check("fresh leg GET nullAddr yields nullAddr",
        isNullAddr(EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(Addr.nullAddr())));
    check("fresh helper current is null", SignalSharedCaf.current() == null);
    check("fresh helper current is a pure GET",
        SignalSharedCaf.current() == null && StableTable.RUNTIME.livePtrs().isEmpty());
    check("fresh slot GET is null", signal.getOrSet(null) == null);
    check("event lane empty", RuntimeGlobalStore.systemEventThread().getOrSet(null) == null);
    check("timer lane empty", RuntimeGlobalStore.systemTimerThread().getOrSet(null) == null);
  }

  private static void legFirstWinner(RuntimeGlobalStore signal) {
    StableTable.StablePtr s1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr s2 = StableTable.RUNTIME.mkPtr(new Object());
    try {
      check("leg SET wins",
          EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(s1) == s1);
      check("leg GET returns winner",
          EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(null) == s1);
      check("leg GET nullAddr returns winner",
          EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(Addr.nullAddr()) == s1);
      check("leg loser keeps winner",
          EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(s2) == s1);
      check("leg loser stays registered (store never frees losers)",
          StableTable.RUNTIME.contains(s1) && StableTable.RUNTIME.contains(s2));
      check("slot GET agrees with leg", signal.getOrSet(null) == s1);
    } finally {
      // Winner s1 is freed by legCloseCycle's closeQuiescent; s2 is the caller's loser to free.
      signal.closeQuiescent();
      freeQuiet(s2);
      check("leg cycle leaves no residue", StableTable.RUNTIME.livePtrs().isEmpty());
    }
  }

  private static void legRefusals(RuntimeGlobalStore signal) {
    StableTable.StablePtr s1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr stale = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.RUNTIME.free(stale.id);
    StableTable foreign = new StableTable();
    StableTable.StablePtr alien = foreign.mkPtr(new Object());
    Addr nativeAddr = NativeSegment.readOnlyBytes(new byte[8]).addr(0);
    try {
      check("refusals SET wins",
          EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(s1) == s1);
      refuses("leg stale candidate",
          () -> EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(stale), "REFUSED");
      refuses("leg foreign-table candidate",
          () -> EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(alien), "REFUSED");
      refuses("leg nonzero pure carrier",
          () -> EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(Addr.pure(7)),
          "REFUSED");
      refuses("leg native addr carrier",
          () -> EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(nativeAddr), "REFUSED");
      refuses("leg foreign object carrier",
          () -> EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(new Object()),
          "REFUSED");
      check("winner unchanged by refusals",
          EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(null) == s1);
    } finally {
      signal.closeQuiescent();
      foreign.free(alien.id);
      check("refusals leave no residue", StableTable.RUNTIME.livePtrs().isEmpty());
    }
  }

  private static void legCloseCycle(RuntimeGlobalStore signal) {
    StableTable.StablePtr s1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr s2 = StableTable.RUNTIME.mkPtr(new Object());
    try {
      check("close-cycle SET wins",
          EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(s1) == s1);
      check("close-cycle loser observes winner",
          EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(s2) == s1);
      signal.closeQuiescent();
      check("close frees winner (GET yields nullAddr)",
          isNullAddr(EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(null)));
      check("close frees winner (helper current null)", SignalSharedCaf.current() == null);
      refuses("winner deref after close",
          () -> StableTable.RUNTIME.deRef(s1.id), "stale");
      check("close keeps loser registered", StableTable.RUNTIME.contains(s2));
      // Haskell-side loser-free analog: the caller (not the store) releases the loser.
      StableTable.RUNTIME.free(s2.id);
      check("loser-free empties RUNTIME", StableTable.RUNTIME.livePtrs().isEmpty());
      signal.closeQuiescent();
      check("close on empty is a no-op",
          isNullAddr(EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(null)));
      StableTable.StablePtr s3 = StableTable.RUNTIME.mkPtr(new Object());
      check("post-close SET wins anew",
          EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(s3) == s3);
      signal.closeQuiescent();
      check("re-won close empties",
          isNullAddr(EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(null))
              && StableTable.RUNTIME.livePtrs().isEmpty());
    } finally {
      try {
        signal.closeQuiescent();
      } catch (IllegalStateException expected) {
        // Residue reported by the final cleanup checks.
      }
      freeQuiet(s1);
      freeQuiet(s2);
    }
  }

  private static void helperProtocol(RuntimeGlobalStore signal) {
    Object vA = new Object();
    Object vB = new Object();
    refuses("helper shared null", () -> SignalSharedCaf.shared(null), "REFUSED");
    check("null shared installs nothing",
        signal.getOrSet(null) == null && StableTable.RUNTIME.livePtrs().isEmpty());

    StableTable.StablePtr w1 = SignalSharedCaf.shared(vA);
    check("helper first shared wins", SignalSharedCaf.current() == w1);
    check("helper winner holds first value", StableTable.RUNTIME.deRef(w1.id) == vA);
    check("helper winner rooted in livePtrs", liveContainsIdentity(w1));

    StableTable.StablePtr w2 = SignalSharedCaf.shared(vB);
    check("helper second shared loses to first", w2 == w1);
    check("helper loser freed (no live ptr holds vB)", !liveHoldsReferent(vB));
    check("helper exactly one live ptr (winner only)",
        StableTable.RUNTIME.livePtrs().size() == 1 && liveContainsIdentity(w1));
    check("helper winner still registered", StableTable.RUNTIME.contains(w1));
    check("helper winner value intact", StableTable.RUNTIME.deRef(w1.id) == vA);

    // Winner StablePtr lives until program quiescence: only closeQuiescent releases it.
    signal.closeQuiescent();
    check("helper winner freed at quiescence", SignalSharedCaf.current() == null);
    refuses("helper winner deref after quiescence",
        () -> StableTable.RUNTIME.deRef(w1.id), "stale");
    check("quiescence leaves no residue", StableTable.RUNTIME.livePtrs().isEmpty());

    Object vC = new Object();
    StableTable.StablePtr w3 = SignalSharedCaf.shared(vC);
    check("helper post-quiescence shared wins anew",
        w3 != w1 && SignalSharedCaf.current() == w3
            && StableTable.RUNTIME.deRef(w3.id) == vC);
    signal.closeQuiescent();
    check("helper re-won quiescence empties",
        SignalSharedCaf.current() == null && StableTable.RUNTIME.livePtrs().isEmpty());
  }

  private static void helperRace(RuntimeGlobalStore signal) throws Exception {
    final int n = 8;
    List<Object> values = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      values.add(new Object());
    }
    CountDownLatch ready = new CountDownLatch(n);
    CountDownLatch go = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(n);
    StableTable.StablePtr[] seen = new StableTable.StablePtr[n];
    List<Thread> threads = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      final int at = i;
      Thread t = new Thread(() -> {
        ready.countDown();
        try {
          if (!go.await(60, TimeUnit.SECONDS)) {
            return;
          }
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return;
        }
        seen[at] = SignalSharedCaf.shared(values.get(at));
        done.countDown();
      });
      threads.add(t);
      t.start();
    }
    try {
      check("race racers started", ready.await(60, TimeUnit.SECONDS));
      go.countDown();
      if (!done.await(60, TimeUnit.SECONDS)) {
        for (Thread t : threads) {
          t.interrupt();
        }
        throw new AssertionError("race racers did not finish");
      }
      StableTable.StablePtr w = SignalSharedCaf.current();
      boolean oneWinner = w != null;
      boolean allSawWinner = true;
      for (int i = 0; i < n; i++) {
        if (seen[i] != w) {
          allSawWinner = false;
        }
      }
      check("race single winner seen by all", oneWinner && allSawWinner);
      check("race winner is the only live ptr",
          StableTable.RUNTIME.livePtrs().size() == 1 && liveContainsIdentity(w));
      check("race winner holds a raced value", liveHoldsReferent(StableTable.RUNTIME.deRef(w.id)));
      signal.closeQuiescent();
      check("race quiescence empties",
          SignalSharedCaf.current() == null && StableTable.RUNTIME.livePtrs().isEmpty());
    } finally {
      for (Thread t : threads) {
        t.join(5000);
      }
      try {
        signal.closeQuiescent();
      } catch (IllegalStateException expected) {
        // Residue reported by the final cleanup checks.
      }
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

  private static boolean liveHoldsReferent(Object referent) {
    for (StableTable.StablePtr p : StableTable.RUNTIME.livePtrs()) {
      if (p.referent == referent) {
        return true;
      }
    }
    return false;
  }

  private static void freeQuiet(StableTable.StablePtr sp) {
    if (sp != null && StableTable.RUNTIME.contains(sp)) {
      StableTable.RUNTIME.free(sp.id);
    }
  }

  private static boolean isNullAddr(Object o) {
    return o instanceof Addr a && a.profile() == Addr.Profile.PURE && a.token == 0L;
  }

  private static void refuses(String name, Runnable action, String needle) {
    try {
      action.run();
    } catch (IllegalStateException e) {
      check(name + " (" + e.getMessage() + ")",
          String.valueOf(e.getMessage()).contains(needle));
      return;
    } catch (RuntimeException e) {
      throw new AssertionError(name + " threw " + e);
    }
    throw new AssertionError(name + " did not refuse");
  }

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("PASS " + name);
  }
}
