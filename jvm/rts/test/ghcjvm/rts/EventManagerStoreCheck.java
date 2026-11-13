// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * FFI carrier translation for the pinned RTS global stores (Goal 0028
 * sharedCAF): null/zero carriers GET, StablePtr carriers SET through
 * first-winner mechanics, every other carrier refuses, and a null
 * winner returns as {@code Addr.nullAddr()}. Runs in its own JVM
 * (program-wide singletons); leaves both stores empty and frees
 * every test registration.
 */
public final class EventManagerStoreCheck {
  private EventManagerStoreCheck() {}
  private static int checks;

  public static void main(String[] args) {
    check("event fresh GET null-carrier yields nullAddr",
        isNullAddr(EventManagerStore.getOrSetSystemEventThread(null)));
    check("timer fresh GET nullAddr yields nullAddr",
        isNullAddr(EventManagerStore.getOrSetSystemTimerThread(Addr.nullAddr())));
    StableTable.StablePtr s1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr s2 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr s3 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.RUNTIME.free(s3.id);
    StableTable foreign = new StableTable();
    Object foreignPtr = foreign.mkPtr(new Object());
    Addr nativeAddr = NativeSegment.readOnlyBytes(new byte[8]).addr(0);
    try {
      check("event SET wins", EventManagerStore.getOrSetSystemEventThread(s1) == s1);
      check("event GET returns winner", EventManagerStore.getOrSetSystemEventThread(null) == s1);
      check("event loser keeps winner", EventManagerStore.getOrSetSystemEventThread(s2) == s1);
      check("event loser stays registered", StableTable.RUNTIME.contains(s2));
      check("timer independent while event set",
          isNullAddr(EventManagerStore.getOrSetSystemTimerThread(null)));
      refuses("event stale candidate",
          () -> EventManagerStore.getOrSetSystemEventThread(s3), "REFUSED");
      refuses("event foreign candidate",
          () -> EventManagerStore.getOrSetSystemEventThread(foreignPtr), "REFUSED");
      refuses("event nonzero pure",
          () -> EventManagerStore.getOrSetSystemEventThread(Addr.pure(7)), "REFUSED");
      refuses("event native addr",
          () -> EventManagerStore.getOrSetSystemEventThread(nativeAddr), "REFUSED");
      refuses("event foreign object",
          () -> EventManagerStore.getOrSetSystemEventThread(new Object()), "REFUSED");
      check("timer SET wins", EventManagerStore.getOrSetSystemTimerThread(s2) == s2);
      check("event winner unchanged", EventManagerStore.getOrSetSystemEventThread(null) == s1);
      RuntimeGlobalStore.systemEventThread().closeQuiescent();
      check("event close frees winner",
          isNullAddr(EventManagerStore.getOrSetSystemEventThread(null)));
      refuses("event winner deref after close",
          () -> StableTable.RUNTIME.deRef(s1.id), "stale");
      StableTable.StablePtr s4 = StableTable.RUNTIME.mkPtr(new Object());
      check("event post-close SET wins anew",
          EventManagerStore.getOrSetSystemEventThread(s4) == s4);
      RuntimeGlobalStore.systemEventThread().closeQuiescent();
      RuntimeGlobalStore.systemTimerThread().closeQuiescent();
      check("timer close empties",
          isNullAddr(EventManagerStore.getOrSetSystemTimerThread(null)));
    } finally {
      RuntimeGlobalStore.systemEventThread().closeQuiescent();
      RuntimeGlobalStore.systemTimerThread().closeQuiescent();
      for (StableTable.StablePtr sp : new StableTable.StablePtr[] {s1, s2}) {
        if (StableTable.RUNTIME.contains(sp)) {
          StableTable.RUNTIME.free(sp.id);
        }
      }
    }
    System.out.println("EventManagerStoreCheck: " + checks + " checks passed");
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
