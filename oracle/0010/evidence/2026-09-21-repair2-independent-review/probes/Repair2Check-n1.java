// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;

/**
 * Goal 0010 repair-round-2 reproducers. Each case must fail on the parent
 * that lacks the corresponding fix (deterministic; no sleeps).
 */
public final class Repair2Check {
  private Repair2Check() {}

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

  public static void main(String[] args) throws Exception {
    String which = args.length > 0 ? args[0] : "all";
    if (which.equals("all") || which.equals("c1")) {
      throwToUnwind();
    }
    if (which.equals("all") || which.equals("h1")) {
      throwToDone();
    }
    if (which.equals("all") || which.equals("n2")) {
      parkedNotDispatched();
    }
    if (which.equals("all") || which.equals("h3")) {
      twoNioWaiters();
    }
    if (which.equals("all") || which.equals("h2")) {
      boundTimeout();
    }
    if (which.equals("all") || which.equals("n1")) {
      snapshotLitmus();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("repair2-cases " + passed);
  }

  /** STM-N1: a snapshot taken across two commits must not pair the new version with the old value. */
  private static void snapshotLitmus() {
    List<String> t = new ArrayList<>();
    TVar tv = Stm.newTVar(0, t);
    tv.beforeValueRecheck =
        () -> {
          synchronized (tv.commitLock) {
            tv.applyWriteLocked(tv.version(), 4, new ArrayList<>());
          }
        };
    tv.duringResample =
        () -> {
          synchronized (tv.commitLock) {
            tv.applyWriteLocked(tv.version(), 9, new ArrayList<>());
          }
        };
    TVar.Snapshot snap = tv.snapshot();
    check(
        "n1-snapshot-stable",
        snap.version == tv.version() && snap.value.equals(tv.readRaw()) && Integer.valueOf(9).equals(snap.value),
        "snap=" + snap.value + "@" + snap.version + " raw=" + tv.readRaw() + "@" + tv.version());
  }

  /** NEW-H2: timeout must not call setDaemon on a live thread. */
  private static void boundTimeout() throws Exception {
    List<String> t = new ArrayList<>();
    BoundThread bt = new BoundThread(t);
    bt.setDoneTimeoutMillis(80);
    CountDownLatch hold = new CountDownLatch(1);
    Throwable caught = null;
    try {
      bt.runBound(
          () -> {
            hold.await();
            return 1;
          });
    } catch (Throwable e) {
      caught = e;
    }
    boolean nonDaemon =
        Thread.getAllStackTraces().keySet().stream()
            .anyMatch(th -> "ghcjvm-bound".equals(th.getName()) && th.isAlive() && !th.isDaemon());
    hold.countDown();
    check(
        "h2-timeout-daemon",
        caught instanceof IllegalStateException
            && caught.getMessage() != null
            && caught.getMessage().contains("timed out")
            && !nonDaemon,
        "caught=" + caught + " nonDaemon=" + nonDaemon);
  }

  /** NEW-H3: N signals must wake N waiters; bytes are not collapsed to one wake. */
  private static void twoNioWaiters() throws Exception {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber a = s.newFiber(0);
    Fiber b = s.newFiber(0);
    try (NioWait nio = new NioWait(t)) {
      nio.waitReadable(a);
      nio.waitReadable(b);
      nio.signal();
      nio.signal();
      int woke = nio.poll();
      long ready = t.stream().filter(ev -> ev.equals("nio-ready")).count();
      check(
          "h3-two-wake",
          woke == 2 && ready == 2 && a.blockedOn == null && b.blockedOn == null,
          "woke=" + woke + " ready=" + ready + " a=" + a.blockedOn + " b=" + b.blockedOn);
    }
  }

  /** STM-N2: a parked STM fiber must not be dispatched until a writer wakes it. */
  private static void parkedNotDispatched() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar tv = Stm.newTVar(0, t);
    Stm.atomically(
        f,
        t,
        txn -> {
          int v = (Integer) txn.read(tv);
          if (v == 0) {
            Stm.retry();
          }
          txn.write(tv, 7);
        });
    boolean crashed = false;
    String crash = "";
    try {
      for (int i = 0; i < 5; i++) {
        s.step();
      }
    } catch (Throwable e) {
      crashed = true;
      crash = e.getClass().getSimpleName() + ":" + e.getMessage();
    }
    boolean done =
        s.trace.stream().anyMatch(ev -> ev.startsWith("done " + f.id) || ev.startsWith("fault " + f.id));
    check(
        "n2-park-no-dispatch",
        !crashed && !done && f.blockedOn == tv,
        "crash=" + crash + " done=" + done + " block=" + f.blockedOn + " trace=" + s.trace);
    Fiber w = s.newFiber(0);
    Stm.atomically(w, t, txn -> txn.write(tv, 1));
    try {
      for (int i = 0; i < 6; i++) {
        s.step();
      }
    } catch (Throwable e) {
      check("n2-one-resume", false, e.toString());
      return;
    }
    long resumes = t.stream().filter(ev -> ev.equals("stm-resume")).count();
    check(
        "n2-one-resume",
        resumes == 1 && Integer.valueOf(7).equals(tv.readRaw()),
        "resumes=" + resumes + " val=" + tv.readRaw() + " trace=" + t);
  }

  /** NEW-H1: throwTo at a cleanly finished fiber acks dead and does not requeue. */
  private static void throwToDone() {
    Scheduler s = new Scheduler(1);
    Fiber target = s.newFiber(0);
    try {
      s.step();
    } catch (Throwable e) {
      check("h1-throwto-done", false, "first step " + e);
      return;
    }
    Fiber sender = s.newFiber(0);
    String ack;
    try {
      ack = s.throwTo(sender, target, new HsException(HsException.USER, "done"));
      for (int i = 0; i < 3; i++) {
        s.step();
      }
    } catch (Throwable e) {
      check("h1-throwto-done", false, e.toString());
      return;
    }
    long reruns = s.trace.stream().filter(ev -> ev.startsWith("run " + target.id + " ")).count();
    boolean faulted = s.trace.stream().anyMatch(ev -> ev.startsWith("fault " + target.id));
    check(
        "h1-throwto-done",
        "dead".equals(ack) && reruns == 1 && !faulted,
        "ack=" + ack + " reruns=" + reruns + " faulted=" + faulted + " trace=" + s.trace);
  }

  /** NEW-C1: throwTo at a blocked fiber must unwind into the handler on step. */
  private static void throwToUnwind() throws Exception {
    throwToWhileStmBlocked();
    throwToWhileTimerBlocked();
    throwToWhileNioBlocked();
    clearTimerAndNio();
  }

  private static void throwToWhileStmBlocked() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber target = s.newFiber(0);
    TakesException handler = installHandler(target);
    TVar tv = Stm.newTVar(0, t);
    Stm.atomically(
        target,
        t,
        txn -> {
          txn.read(tv);
          Stm.retry();
        });
    Fiber sender = s.newFiber(0);
    String ack = s.throwTo(sender, target, new HsException(HsException.USER, "stm"));
    boolean crashed = false;
    String crash = "";
    try {
      for (int i = 0; i < 4; i++) {
        s.step();
      }
    } catch (Throwable e) {
      crashed = true;
      crash = e.getClass().getSimpleName();
    }
    boolean silentDone =
        s.trace.stream().anyMatch(ev -> ev.equals("done " + target.id)) && !handler.saw;
    check(
        "c1-stm-throwto-unwind",
        "delivered".equals(ack) && handler.saw && !crashed && !silentDone,
        "ack=" + ack + " saw=" + handler.saw + " crash=" + crash + " trace=" + s.trace);
  }

  private static void throwToWhileTimerBlocked() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber target = s.newFiber(0);
    TakesException handler = installHandler(target);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, t);
    ts.arm(target, 1_000);
    Fiber sender = s.newFiber(0);
    String ack = s.throwTo(sender, target, new HsException(HsException.USER, "timer"));
    try {
      for (int i = 0; i < 4; i++) {
        s.step();
      }
    } catch (Throwable e) {
      check("c1-timer-throwto-unwind", false, e.toString());
      return;
    }
    check(
        "c1-timer-throwto-unwind",
        "delivered".equals(ack) && handler.saw && target.blockedOn == null,
        "ack=" + ack + " saw=" + handler.saw + " block=" + target.blockedOn);
  }

  private static void throwToWhileNioBlocked() throws Exception {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber target = s.newFiber(0);
    TakesException handler = installHandler(target);
    try (NioWait nio = new NioWait(t)) {
      nio.waitReadable(target);
      Fiber sender = s.newFiber(0);
      String ack = s.throwTo(sender, target, new HsException(HsException.USER, "nio"));
      try {
        for (int i = 0; i < 4; i++) {
          s.step();
        }
      } catch (Throwable e) {
        check("c1-nio-throwto-unwind", false, e.toString());
        return;
      }
      check(
          "c1-nio-throwto-unwind",
          "delivered".equals(ack) && handler.saw && target.blockedOn == null,
          "ack=" + ack + " saw=" + handler.saw);
    }
  }

  /** clearBlockForAsync must settle timer and NIO waits, not only STM. */
  private static void clearTimerAndNio() throws Exception {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, t);
    TimerService.Handle h = ts.arm(f, 50);
    f.clearBlockForAsync();
    ts.advanceVirtual(50);
    check(
        "c1-clear-timer",
        f.blockedOn == null && h.edge.state() == WaitEdge.State.CANCELLED && !t.contains("timer-fire"),
        t.toString());

    Fiber g = s.newFiber(0);
    try (NioWait nio = new NioWait(t)) {
      NioWait.Registration reg = nio.waitReadable(g);
      g.clearBlockForAsync();
      nio.signal();
      nio.poll();
      check(
          "c1-clear-nio",
          g.blockedOn == null
              && reg.edge.state() == WaitEdge.State.CANCELLED
              && !t.contains("nio-ready"),
          t.toString());
    }
  }

  private static TakesException installHandler(Fiber target) {
    TakesException handler = new TakesException();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "repair2-h", 0, 0, 0, 0);
    CatchFrame.push(target, handler.self, Abi.UNMASKED);
    return handler;
  }

  private static final class TakesException extends Code {
    Info self;
    boolean saw;

    @Override
    public int run(int label, Fiber f) {
      saw = f.r[0] instanceof HsException;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
