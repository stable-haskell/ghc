// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Safe-io wake turn triad: a validated real-token READY completion applied
 * on the owning carrier while another fiber is dispatching there bounds
 * that competitor's turn through the existing fuel mechanism (fuel spent,
 * so the dispatcher yields at its next legal safe point and the woken
 * fiber runs promptly). Stale/DONE/ownerless/foreign applications never
 * debit the competitor, and a normal completion still lands its result.
 */
public final class SafeIoWakeTurnCheck {
  private SafeIoWakeTurnCheck() {}

  private static int passed;
  private static int failed;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failed++;
      System.out.println("FAIL " + name + " :: " + detail);
    }
  }

  private record Stage(Scheduler s, Fiber competitor, Fiber target, Object token) {}

  /** Bound-carrier stage: competitor dispatching on cap 0, target BLOCKED. */
  private static Stage stage(boolean bind, boolean dispatching) {
    Scheduler s = new Scheduler(1);
    if (bind) {
      s.bindCarrier(0);
    }
    Fiber competitor = s.newFiber(0);
    competitor.fuel = 12345L;
    if (dispatching) {
      s.caps.get(0).dispatchingFiber = competitor;
    }
    Fiber target = s.newFiber(0);
    Object token = new Object();
    target.state = FiberState.BLOCKED;
    target.waitToken = token;
    target.blockedOn = null;
    target.next = ContinueResume.frame();
    target.writeHandoffWord0(0L);
    return new Stage(s, competitor, target, token);
  }

  private static void apply(Stage st, Object token, long result, String failure) {
    st.s().postToOwner(st.target(),
        new MessageSafeIoComplete(st.target(), token, result, 0, failure));
    st.s().caps.get(0).drainInbox();
  }

  private static void unbind(Stage st, boolean bind) {
    st.s().caps.get(0).dispatchingFiber = null;
    if (bind) {
      st.s().unbindCarrier(0);
    }
  }

  /** Regression + positive: competing runnable, normal completion. */
  private static void competingRunnableTurns() {
    Stage st = stage(true, true);
    try {
      Info competitorNext = st.competitor().next;
      apply(st, st.token(), 7L, null);
      check("regression.safeio-wake-bounds-competitor-fuel",
          st.competitor().fuel == 0L, "fuel=" + st.competitor().fuel);
      check("positive.safeio-wake-lands-result",
          st.target().state == FiberState.READY && st.target().readHandoffWord0() == 7L,
          "state=" + st.target().state + " w0=" + st.target().readHandoffWord0());
      check("positive.safeio-turn-no-involuntary-loss",
          st.competitor().state == FiberState.RUNNING
              && st.competitor().next == competitorNext,
          "state=" + st.competitor().state);
    } finally {
      unbind(st, true);
    }
  }

  /** Negative: stale token refuses and never debits the competitor. */
  private static void staleTokenNoTurn() {
    Stage st = stage(true, true);
    try {
      int before = st.s().staleWakeRefused;
      apply(st, new Object(), 7L, null);
      check("negative.safeio-stale-no-turn",
          st.competitor().fuel == 12345L
              && st.target().state == FiberState.BLOCKED
              && st.target().readHandoffWord0() == 0L
              && st.s().staleWakeRefused == before + 1,
          "fuel=" + st.competitor().fuel + " state=" + st.target().state
              + " stale=" + st.s().staleWakeRefused);
    } finally {
      unbind(st, true);
    }
  }

  /** Negative: DONE target refuses and never debits the competitor. */
  private static void doneTargetNoTurn() {
    Stage st = stage(true, true);
    try {
      st.target().state = FiberState.DONE;
      apply(st, st.token(), 7L, null);
      check("negative.safeio-done-no-turn",
          st.competitor().fuel == 12345L && st.target().state == FiberState.DONE,
          "fuel=" + st.competitor().fuel + " state=" + st.target().state);
    } finally {
      unbind(st, true);
    }
  }

  /** Negative: ownerless/idle cap (nobody dispatching) never debits. */
  private static void idleOwnerNoTurn() {
    Stage st = stage(true, false);
    try {
      apply(st, st.token(), 7L, null);
      check("negative.safeio-idle-owner-no-turn",
          st.competitor().fuel == 12345L
              && st.target().state == FiberState.READY
              && st.target().readHandoffWord0() == 7L,
          "fuel=" + st.competitor().fuel + " state=" + st.target().state);
    } finally {
      unbind(st, true);
    }
  }

  /** Negative: unbound cap — a foreign drain never writes the competitor. */
  private static void foreignDrainNoTurn() {
    Stage st = stage(false, true);
    try {
      apply(st, st.token(), 7L, null);
      check("negative.safeio-foreign-drain-no-turn",
          st.competitor().fuel == 12345L
              && st.target().state == FiberState.READY
              && st.target().readHandoffWord0() == 7L,
          "fuel=" + st.competitor().fuel + " state=" + st.target().state);
    } finally {
      unbind(st, false);
    }
  }

  /** Negative: worker-failure completion faults; it is not a READY wake. */
  private static void failureNoTurn() {
    Stage st = stage(true, true);
    try {
      apply(st, st.token(), -1L, "pool died");
      check("negative.safeio-failure-no-turn",
          st.competitor().fuel == 12345L,
          "fuel=" + st.competitor().fuel);
    } finally {
      unbind(st, true);
    }
  }

  public static void main(String[] args) {
    competingRunnableTurns();
    staleTokenNoTurn();
    doneTargetNoTurn();
    idleOwnerNoTurn();
    foreignDrainNoTurn();
    failureNoTurn();
    System.out.println("safeio-wake-turn passed=" + passed + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }
}
