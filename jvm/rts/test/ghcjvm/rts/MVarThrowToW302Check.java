// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Wave 302 slot 09: MVar waiter cleanup under async {@code killThread} /
 * {@code throwTo} (conc007, conc034, qsem001/qsemn001, hs_try_putmvar002 shapes).
 *
 * <p>Regression core: a taker already handed a value at put time (waiter
 * polled, wake posted, resume not yet run) whose async delivery commits in
 * that window must have the value restored to the cell -- served to the next
 * live taker or published FULL -- instead of losing it to the unwind. The
 * {@code Stm.cancel} funnel restored it, but the MVar {@link Blocker} arm of
 * {@code clearBlockForAsync} never did, so the hand-off raced the kill.
 */
public final class MVarThrowToW302Check {
  private MVarThrowToW302Check() {}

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

  private static Fiber unqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    f.next = ContinueResume.frame();
    return f;
  }

  private static Fiber parker(Scheduler s) {
    return unqueued(s, 0);
  }

  private static int tryPut(Scheduler s, MVar m, Object v) {
    Fiber f = unqueued(s, 0);
    f.r[1] = v;
    f.w[0] = -1;
    m.tryPut(f);
    return (int) f.w[0];
  }

  private static Object tryTake(Scheduler s, MVar m, int[] flag) {
    Fiber f = unqueued(s, 0);
    f.r[0] = null;
    f.w[0] = -1;
    m.tryTake(f);
    flag[0] = (int) f.w[0];
    return f.r[0];
  }

  /** Handed-off taker killed before its resume: value restored to the cell. */
  private static void handedOffKillRestoresValue() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber taker = parker(s);
    check("reg-setup: take parks", m.take(taker) == Abi.BLOCK, "not BLOCK");
    Fiber putter = unqueued(s, 0);
    putter.r[1] = "V1";
    check("reg-setup: put CONTINUE", m.put(putter) == Abi.CONTINUE, "not CONTINUE");
    // Wake posted but not applied (no drain): async commit lands here.
    CancelResult cr = taker.clearBlockForAsync();
    check("reg-handedoff-kill: cancel REMOVED", cr == CancelResult.REMOVED, "cr=" + cr);
    check("reg-handedoff-kill-restores-value: cell FULL again", m.isFull(), "cell EMPTY");
    int[] flag = new int[1];
    Object got = tryTake(s, m, flag);
    check(
        "reg-handedoff-kill-restores-value: value recoverable once",
        flag[0] == 1 && "V1".equals(got),
        "flag=" + flag[0] + " got=" + got);
    Object got2 = tryTake(s, m, flag);
    check(
        "neg-double-kill-restore-exactly-once: second take misses",
        flag[0] == 0 && got2 == null && m.isEmpty(),
        "flag=" + flag[0] + " got=" + got2);
    s.caps.get(0).drainInbox();
    check(
        "reg-handedoff-kill-restores-value: killed taker wait ended, no stale wake",
        taker.blockedOn == null && taker.waitToken == null && taker.state == FiberState.READY,
        "blockedOn=" + taker.blockedOn + " token=" + taker.waitToken + " state=" + taker.state);
    s.shutdown();
  }

  /** Restored value serves the next queued taker (QSem signal-after-kill shape). */
  private static void handedOffKillServesNextTaker() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber t1 = parker(s);
    Fiber t2 = parker(s);
    check("reg2-setup: t1 parks", m.take(t1) == Abi.BLOCK, "not BLOCK");
    check("reg2-setup: t2 parks", m.take(t2) == Abi.BLOCK, "not BLOCK");
    Fiber putter = unqueued(s, 0);
    putter.r[1] = "V2";
    m.put(putter);
    CancelResult cr = t1.clearBlockForAsync();
    check("reg-handedoff-kill-serves-next-taker: REMOVED", cr == CancelResult.REMOVED, "cr=" + cr);
    s.caps.get(0).drainInbox();
    check(
        "reg-handedoff-kill-serves-next-taker: t2 received restored value",
        "V2".equals(t2.r[0]) && t2.state == FiberState.READY && m.isEmpty(),
        "t2.r0=" + t2.r[0] + " state=" + t2.state + " full=" + m.isFull());
    s.shutdown();
  }

  /** killThread a blocked taker, then tryPutMVar must serve the next waiter. */
  private static void killBlockedTakerThenTryPutServesNext() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber t1 = parker(s);
    Fiber t2 = parker(s);
    m.take(t1);
    m.take(t2);
    CancelResult cr = t1.clearBlockForAsync();
    check(
        "pos-kill-blocked-taker: REMOVED and one waiter left",
        cr == CancelResult.REMOVED && m.waiters() == 1,
        "cr=" + cr + " waiters=" + m.waiters());
    int w = tryPut(s, m, "V3");
    s.caps.get(0).drainInbox();
    check(
        "pos-kill-blocked-taker-next-served: tryPut hands to t2",
        w == 1 && "V3".equals(t2.r[0]) && !"V3".equals(t1.r[0]),
        "w=" + w + " t2=" + t2.r[0] + " t1=" + t1.r[0]);
    s.shutdown();
  }

  /** conc007 shape: only waiter killed; a later tryPut fills instead of vanishing. */
  private static void killOnlyTakerThenTryPutFills() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber t1 = parker(s);
    m.take(t1);
    CancelResult cr = t1.clearBlockForAsync();
    int w = tryPut(s, m, "V4");
    int[] flag = new int[1];
    Object got = tryTake(s, m, flag);
    check(
        "pos-kill-only-taker-tryput-fills: value published and retaken",
        cr == CancelResult.REMOVED && w == 1 && flag[0] == 1 && "V4".equals(got),
        "cr=" + cr + " w=" + w + " flag=" + flag[0] + " got=" + got);
    s.shutdown();
  }

  /** Killed blocked putter: its staged value must never publish. */
  private static void killBlockedPutterValueNeverPublishes() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber filler = unqueued(s, 0);
    filler.r[1] = "A";
    m.put(filler);
    Fiber putter = parker(s);
    putter.r[1] = "B";
    check("neg-setup: put parks on FULL", m.put(putter) == Abi.BLOCK, "not BLOCK");
    CancelResult cr = putter.clearBlockForAsync();
    int[] flag = new int[1];
    Object first = tryTake(s, m, flag);
    Object second = tryTake(s, m, flag);
    check(
        "pos-kill-blocked-putter: resident value only, staged value dropped",
        cr == CancelResult.REMOVED && "A".equals(first) && flag[0] == 0 && second == null,
        "cr=" + cr + " first=" + first + " flag=" + flag[0] + " second=" + second);
    s.shutdown();
  }

  /** Stale-token cancel is LOST and leaves the live waiter queued. */
  private static void staleTokenCancelIsLost() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber t1 = parker(s);
    m.take(t1);
    CancelResult cr = m.cancel(t1, new Object());
    int w = tryPut(s, m, "V6");
    s.caps.get(0).drainInbox();
    check(
        "neg-stale-token-cancel-lost: waiter survives and is served",
        cr == CancelResult.LOST && w == 1 && "V6".equals(t1.r[0]),
        "cr=" + cr + " w=" + w + " t1=" + t1.r[0]);
    s.shutdown();
  }

  /** tryPut on FULL fails 0 without disturbing the queued putter. */
  private static void tryPutFullFailsWithoutWakingPutter() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber filler = unqueued(s, 0);
    filler.r[1] = "A";
    m.put(filler);
    Fiber putter = parker(s);
    putter.r[1] = "B";
    m.put(putter);
    int w = tryPut(s, m, "C");
    int[] flag = new int[1];
    Object first = tryTake(s, m, flag);
    s.caps.get(0).drainInbox();
    Object second = tryTake(s, m, flag);
    check(
        "neg-tryput-full-fails: 0, putter intact, FIFO A then B",
        w == 0 && "A".equals(first) && "B".equals(second),
        "w=" + w + " first=" + first + " second=" + second);
    s.shutdown();
  }

  /** Legitimate hand-off wake application must not restore (no double ownership). */
  private static void legitWakeDoesNotRestore() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber t1 = parker(s);
    Fiber t2 = parker(s);
    m.take(t1);
    m.take(t2);
    Fiber putter = unqueued(s, 0);
    putter.r[1] = "V7";
    m.put(putter);
    s.caps.get(0).drainInbox();
    check(
        "pos-legit-wake-no-restore: t1 owns value, cell empty, t2 still parked",
        "V7".equals(t1.r[0]) && t1.state == FiberState.READY && !m.isFull()
            && t2.state == FiberState.BLOCKED,
        "t1=" + t1.r[0] + " t1state=" + t1.state + " full=" + m.isFull() + " t2state=" + t2.state);
    s.shutdown();
  }

  public static void main(String[] args) {
    handedOffKillRestoresValue();
    legitWakeDoesNotRestore();
    handedOffKillServesNextTaker();
    killBlockedTakerThenTryPutServesNext();
    killOnlyTakerThenTryPutFills();
    killBlockedPutterValueNeverPublishes();
    staleTokenCancelIsLost();
    tryPutFullFailsWithoutWakingPutter();
    if (!FAILURES.isEmpty()) {
      System.out.println("mvar-throwto-w302 FAILURES " + FAILURES);
      System.exit(1);
    }
    System.out.println("mvar-throwto-w302-cases " + passed);
  }
}
