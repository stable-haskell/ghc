// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;

/**
 * FFI carrier translation for the pinned RTS IO-manager-thread global stores (Goal
 * 0028 sharedCAF): null/zero carriers GET, StablePtr carriers SET through first-winner
 * mechanics, every other carrier refuses WITHOUT mutating state, and a null winner
 * returns as {@code Addr.nullAddr()}. Covers all 4 global slots (2 event-manager + 2
 * IO-manager-thread) as independent and cross-talk free, concurrent-SET first-winner
 * identity with losers still registered, rejected-carrier no-mutation, and quiescent
 * close freeing only the winner. Runs in its own JVM (program-wide singletons);
 * leaves all four stores empty and frees every test registration.
 *
 * <p>Native private-protocol oracle notes (comments only; this check never loads a
 * native RTS): pinned native semantics are {@code rts/Globals.c} rev {@code 2c2ebfa8}
 * lines 75-102 — {@code getOrSet} installs the FIRST NONZERO pointer and returns the
 * WINNER identity to every caller without freeing losers; {@code exitGlobalStore}
 * (lines 61-72) frees the stored winners at program teardown. The Haskell side
 * follows the {@code sharedCAF} protocol (Conc/Sync.hs:918-927): create a {@code
 * StablePtr}, compare the returned pointer, free the loser, deref the winner. This
 * check mirrors that protocol manually (it frees losers itself) because the helper
 * under test MUST NOT free. The existing production global-store teardown stays
 * UNWIRED (stated honestly; this check drives {@code closeQuiescent} directly).
 */
public final class IOManagerThreadStoreCheck {
  private IOManagerThreadStoreCheck() {}
  private static int checks;

  public static void main(String[] args) throws Exception {
    check("io-event fresh GET null-carrier yields nullAddr",
        isNullAddr(IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(null)));
    check("io-timer fresh GET nullAddr yields nullAddr",
        isNullAddr(
            IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(Addr.nullAddr())));
    check("em-event fresh GET yields nullAddr",
        isNullAddr(EventManagerStore.getOrSetSystemEventThread(null)));
    check("em-timer fresh GET yields nullAddr",
        isNullAddr(EventManagerStore.getOrSetSystemTimerThread(null)));
    StableTable.StablePtr w1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr l1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr w2 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr e1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr t1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr stale = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.RUNTIME.free(stale.id);
    StableTable foreign = new StableTable();
    Object foreignPtr = foreign.mkPtr(new Object());
    Addr nativeAddr = NativeSegment.readOnlyBytes(new byte[8]).addr(0);
    Addr staticAddr = Addr.staticBytes(new byte[] {1, 2, 3});
    List<StableTable.StablePtr> owned =
        new ArrayList<>(List.of(w1, l1, w2, e1, t1));
    try {
      check("io-event SET wins",
          IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(w1) == w1);
      check("io-event GET returns winner",
          IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(null) == w1);
      check("io-event nullAddr GET returns winner",
          IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(Addr.nullAddr())
              == w1);
      check("io-event loser keeps winner",
          IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(l1) == w1);
      check("io-event loser stays registered", StableTable.RUNTIME.contains(l1));
      check("io-timer independent while io-event set",
          isNullAddr(
              IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(null)));
      check("em-event independent while io-event set",
          isNullAddr(EventManagerStore.getOrSetSystemEventThread(null)));
      check("em-timer independent while io-event set",
          isNullAddr(EventManagerStore.getOrSetSystemTimerThread(null)));
      check("io-timer SET wins",
          IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(w2) == w2);
      check("em-event SET wins", EventManagerStore.getOrSetSystemEventThread(e1) == e1);
      check("em-timer SET wins", EventManagerStore.getOrSetSystemTimerThread(t1) == t1);
      check("4 slots independent: io-event",
          IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(null) == w1);
      check("4 slots independent: io-timer",
          IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(null) == w2);
      check("4 slots independent: em-event",
          EventManagerStore.getOrSetSystemEventThread(null) == e1);
      check("4 slots independent: em-timer",
          EventManagerStore.getOrSetSystemTimerThread(null) == t1);
      refuses("io-event stale candidate",
          () -> IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(stale),
          "REFUSED");
      refuses("io-event foreign candidate",
          () -> IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(foreignPtr),
          "REFUSED");
      refuses("io-event nonzero pure",
          () -> IOManagerThreadStore
              .getOrSetSystemEventThreadIOManagerThreadStore(Addr.pure(7)),
          "REFUSED");
      refuses("io-event native addr",
          () -> IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(nativeAddr),
          "REFUSED");
      refuses("io-event static addr",
          () -> IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(staticAddr),
          "REFUSED");
      refuses("io-event foreign object",
          () -> IOManagerThreadStore
              .getOrSetSystemEventThreadIOManagerThreadStore(new Object()),
          "REFUSED");
      check("io-event winner unchanged after refusals",
          IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(null) == w1);
      check("io-timer winner unchanged after io-event refusals",
          IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(null) == w2);
      // Race first-winner identity on a freshly closed slot.
      RuntimeGlobalStore.systemTimerIOManagerThread().closeQuiescent();
      check("io-timer close frees winner",
          isNullAddr(
              IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(null)));
      int racers = 8;
      List<StableTable.StablePtr> racersPtrs = new ArrayList<>();
      for (int i = 0; i < racers; i++) {
        StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr(new Object());
        racersPtrs.add(sp);
        owned.add(sp);
      }
      Object[] results = raceTimerIoSlot(racersPtrs);
      Object raceWinner = results[0];
      check("race winner is a StablePtr", raceWinner instanceof StableTable.StablePtr);
      boolean allIdentical = true;
      for (Object r : results) {
        allIdentical &= r == raceWinner;
      }
      check("race first-winner identity across " + racers + " threads", allIdentical);
      check("race winner is one of the candidates",
          racersPtrs.contains(raceWinner));
      boolean losersRegistered = true;
      for (StableTable.StablePtr sp : racersPtrs) {
        losersRegistered &= StableTable.RUNTIME.contains(sp);
      }
      check("race all candidates still registered", losersRegistered);
      check("race winner visible via GET",
          IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(null)
              == raceWinner);
      // Quiescent close frees only the winner.
      RuntimeGlobalStore.systemTimerIOManagerThread().closeQuiescent();
      check("io-timer post-race close empties",
          isNullAddr(
              IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(null)));
      refuses("io-timer race winner deref after close",
          () -> StableTable.RUNTIME.deRef(((StableTable.StablePtr) raceWinner).id), "stale");
      boolean raceLosersAlive = true;
      for (StableTable.StablePtr sp : racersPtrs) {
        if (sp != raceWinner) {
          raceLosersAlive &= StableTable.RUNTIME.contains(sp);
        }
      }
      check("io-timer race losers survive close", raceLosersAlive);
      RuntimeGlobalStore.systemEventIOManagerThread().closeQuiescent();
      check("io-event close frees winner",
          isNullAddr(
              IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(null)));
      refuses("io-event winner deref after close",
          () -> StableTable.RUNTIME.deRef(w1.id), "stale");
      check("io-event loser survives close", StableTable.RUNTIME.contains(l1));
      RuntimeGlobalStore.systemEventThread().closeQuiescent();
      RuntimeGlobalStore.systemTimerThread().closeQuiescent();
      check("em-event close empties",
          isNullAddr(EventManagerStore.getOrSetSystemEventThread(null)));
      check("em-timer close empties",
          isNullAddr(EventManagerStore.getOrSetSystemTimerThread(null)));
      refuses("em-event winner deref after close",
          () -> StableTable.RUNTIME.deRef(e1.id), "stale");
      refuses("em-timer winner deref after close",
          () -> StableTable.RUNTIME.deRef(t1.id), "stale");
    } finally {
      RuntimeGlobalStore.systemEventIOManagerThread().closeQuiescent();
      RuntimeGlobalStore.systemTimerIOManagerThread().closeQuiescent();
      RuntimeGlobalStore.systemEventThread().closeQuiescent();
      RuntimeGlobalStore.systemTimerThread().closeQuiescent();
      for (StableTable.StablePtr sp : owned) {
        if (StableTable.RUNTIME.contains(sp)) {
          StableTable.RUNTIME.free(sp.id);
        }
      }
    }
    System.out.println("IOManagerThreadStoreCheck: " + checks + " checks passed");
  }

  private static Object[] raceTimerIoSlot(List<StableTable.StablePtr> candidates)
      throws InterruptedException {
    int n = candidates.size();
    Object[] results = new Object[n];
    CountDownLatch ready = new CountDownLatch(n);
    CountDownLatch go = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      final int at = i;
      Thread th = new Thread(() -> {
        ready.countDown();
        try {
          go.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return;
        }
        results[at] = IOManagerThreadStore
            .getOrSetSystemTimerThreadIOManagerThreadStore(candidates.get(at));
      });
      threads.add(th);
      th.start();
    }
    ready.await();
    go.countDown();
    for (Thread th : threads) {
      th.join();
    }
    return results;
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
