// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * D-003 helper-path regression for retaining and re-arming a whole orElse
 * operation across real TVar wakeups. This is RTS-helper coverage only; it is
 * not compiled catchRetry# or native/JVM differential evidence.
 */
public final class StmOrElseResumeCheck {
  private static int passed;

  private StmOrElseResumeCheck() {}

  private static void check(String label, boolean holds) {
    if (!holds) {
      throw new AssertionError(label);
    }
    passed++;
  }

  private static long count(List<String> trace, String event) {
    long result = 0;
    for (String entry : trace) {
      if (event.equals(entry)) {
        result++;
      }
    }
    return result;
  }

  private static void checkParked(
      String label, Fiber fiber, TVar expected, List<String> trace) {
    check(label + " is blocked", fiber.state == FiberState.BLOCKED);
    check(label + " parks on expected TVar", fiber.blockedOn == expected);
    check(label + " retains watches", fiber.stmWatchTokens != null && !fiber.stmWatchTokens.isEmpty());
    check(label + " retains operation", fiber.stmResumeBody != null);
    check(label + " pairs the operation trace", fiber.stmResumeTrace == trace);
  }

  private static void checkWoke(String label, Fiber fiber, List<String> trace) {
    check(label + " is ready", fiber.state == FiberState.READY);
    check(label + " clears owner park", fiber.blockedOn == null);
    check(label + " clears watches", fiber.stmWatchTokens == null || fiber.stmWatchTokens.isEmpty());
    check(label + " keeps operation for resume", fiber.stmResumeBody != null);
    check(label + " keeps paired trace for resume", fiber.stmResumeTrace == trace);
  }

  private static void checkDisarmed(String label, Fiber fiber) {
    check(label + " is not parked", fiber.blockedOn == null);
    check(label + " has no watches", fiber.stmWatchTokens == null || fiber.stmWatchTokens.isEmpty());
    check(label + " disarms operation", fiber.stmResumeBody == null);
    check(label + " disarms paired trace", fiber.stmResumeTrace == null);
  }

  private static void writeAndDrain(
      String label, Scheduler scheduler, Fiber writer, Fiber waiter,
      TVar tvar, Object value, List<String> trace) {
    StmTxn.Outcome written = Stm.atomically(writer, trace, txn -> txn.write(tvar, value));
    check(label + " commits update", written == StmTxn.Outcome.COMMITTED);
    scheduler.caps.get(waiter.capId).drainInbox();
  }

  private static void orElseTwoWakeRetriesThenCommit() {
    List<String> trace = new ArrayList<>();
    Scheduler scheduler = new Scheduler(1);
    Fiber waiter = scheduler.newFiber(0);
    Fiber writer = scheduler.newFiber(0);
    TVar gate = Stm.newTVar(0, trace);
    TVar alternative = Stm.newTVar(0, trace);
    TVar published = Stm.newTVar(0, trace);
    int[] leftCalls = {0};
    int[] rightCalls = {0};

    StmTxn.Outcome initial = Stm.orElse(
        waiter,
        trace,
        txn -> {
          leftCalls[0]++;
          int value = (Integer) txn.read(gate);
          if (value < 3) {
            Stm.retry();
          }
          txn.write(published, 1);
        },
        txn -> {
          rightCalls[0]++;
          txn.read(alternative);
          Stm.retry();
        });
    check("orElse first attempt retries", initial == StmTxn.Outcome.RETRY);
    checkParked("orElse initial", waiter, gate, trace);

    for (int value = 1; value <= 3; value++) {
      writeAndDrain("orElse wake " + value, scheduler, writer, waiter, gate, value, trace);
      checkWoke("orElse wake " + value, waiter, trace);
      StmTxn.Outcome resumed = Stm.resumeIfPending(waiter);
      if (value < 3) {
        check("orElse wake " + value + " re-arms after retry", resumed == StmTxn.Outcome.RETRY);
        checkParked("orElse re-armed " + value, waiter, gate, trace);
      } else {
        check("orElse third wake commits", resumed == StmTxn.Outcome.COMMITTED);
        checkDisarmed("orElse committed", waiter);
      }
    }

    check("orElse retries twice before final branch succeeds", leftCalls[0] == 4);
    check("orElse right branch retries only on the first two attempts", rightCalls[0] == 3);
    check("orElse publishes one final write", Integer.valueOf(1).equals(published.readRaw()));
    check("orElse final gate value", Integer.valueOf(3).equals(gate.readRaw()));
    check("orElse has one arm per retry", count(trace, "stm-resume-armed") == 3);
    check("orElse resumes once for each owner wake", count(trace, "stm-resume") == 3);
    check("orElse drains three real TVar wakeups", count(trace, "stm-wake") == 3);
    check("orElse terminal operation cannot resume twice", Stm.resumeIfPending(waiter) == null);
    check("orElse terminal write remains single", Integer.valueOf(1).equals(published.readRaw()));
  }

  private static void atomicallyValueEmptyRetryDisarms() {
    List<String> trace = new ArrayList<>();
    Scheduler scheduler = new Scheduler(1);
    Fiber waiter = scheduler.newFiber(0);
    Fiber writer = scheduler.newFiber(0);
    TVar gate = Stm.newTVar(0, trace);
    int[] calls = {0};

    Stm.Result<String> initial = Stm.atomicallyValue(
        waiter,
        trace,
        txn -> {
          calls[0]++;
          if (calls[0] == 1) {
            txn.read(gate);
          }
          Stm.retry();
          return "unreachable";
        });
    check("atomicallyValue initial retry parks", initial.outcome == StmTxn.Outcome.RETRY);
    checkParked("atomicallyValue initial", waiter, gate, trace);

    writeAndDrain("atomicallyValue wake", scheduler, writer, waiter, gate, 1, trace);
    checkWoke("atomicallyValue wake", waiter, trace);
    StmTxn.Outcome terminal = Stm.resumeIfPending(waiter);
    check("atomicallyValue empty-read retry aborts", terminal == StmTxn.Outcome.ABORTED);
    check("atomicallyValue body re-ran once", calls[0] == 2);
    checkDisarmed("atomicallyValue terminal abort", waiter);
    check("atomicallyValue terminal operation cannot resume twice", Stm.resumeIfPending(waiter) == null);
  }

  private static void orElseBothEmptyRetriesDisarm() {
    List<String> trace = new ArrayList<>();
    Scheduler scheduler = new Scheduler(1);
    Fiber waiter = scheduler.newFiber(0);
    Fiber writer = scheduler.newFiber(0);
    TVar gate = Stm.newTVar(0, trace);
    int[] leftCalls = {0};
    int[] rightCalls = {0};

    StmTxn.Outcome initial = Stm.orElse(
        waiter,
        trace,
        txn -> {
          leftCalls[0]++;
          if (leftCalls[0] == 1) {
            txn.read(gate);
          }
          Stm.retry();
        },
        txn -> {
          rightCalls[0]++;
          if (rightCalls[0] == 1) {
            txn.read(gate);
          }
          Stm.retry();
        });
    check("orElse both branches initially retry", initial == StmTxn.Outcome.RETRY);
    checkParked("orElse both-retry initial", waiter, gate, trace);

    writeAndDrain("orElse both-retry wake", scheduler, writer, waiter, gate, 1, trace);
    checkWoke("orElse both-retry wake", waiter, trace);
    StmTxn.Outcome terminal = Stm.resumeIfPending(waiter);
    check("orElse both empty-read retries abort", terminal == StmTxn.Outcome.ABORTED);
    check("orElse left branch ran twice", leftCalls[0] == 2);
    check("orElse right branch ran twice", rightCalls[0] == 2);
    checkDisarmed("orElse terminal both-retry abort", waiter);
    check("orElse terminal abort cannot resume twice", Stm.resumeIfPending(waiter) == null);
  }

  private static void orElseStaleReadConflictsAndDisarms() {
    List<String> trace = new ArrayList<>();
    Scheduler scheduler = new Scheduler(1);
    Fiber waiter = scheduler.newFiber(0);
    Fiber writer = scheduler.newFiber(0);
    TVar trigger = Stm.newTVar(0, trace);
    TVar staleRead = Stm.newTVar(0, trace);
    int[] leftCalls = {0};
    int[] rightCalls = {0};

    StmTxn.Outcome initial = Stm.orElse(
        waiter,
        trace,
        txn -> {
          leftCalls[0]++;
          if (leftCalls[0] == 1) {
            txn.read(trigger);
          } else {
            txn.read(staleRead);
          }
          Stm.retry();
        },
        txn -> {
          rightCalls[0]++;
          if (rightCalls[0] == 1) {
            txn.read(trigger);
          } else {
            txn.read(staleRead);
            StmTxn.Outcome changed = Stm.atomically(
                writer, trace, independent -> independent.write(staleRead, 9));
            check("orElse right branch commits independent stale-read change",
                changed == StmTxn.Outcome.COMMITTED);
          }
          Stm.retry();
        });
    check("orElse stale-read control initially parks", initial == StmTxn.Outcome.RETRY);
    checkParked("orElse stale-read initial", waiter, trigger, trace);

    writeAndDrain("orElse stale-read trigger", scheduler, writer, waiter, trigger, 1, trace);
    checkWoke("orElse stale-read trigger", waiter, trace);
    StmTxn.Outcome terminal = Stm.resumeIfPending(waiter);
    check("orElse right-branch concurrent commit reports conflict", terminal == StmTxn.Outcome.CONFLICT);
    check("orElse left and right ran on resumed operation", leftCalls[0] == 2 && rightCalls[0] == 2);
    check("orElse independent writer published value", Integer.valueOf(9).equals(staleRead.readRaw()));
    checkDisarmed("orElse stale-read conflict", waiter);
    check("orElse conflict cannot resume stale operation", Stm.resumeIfPending(waiter) == null);
  }

  private static void cancelledOperationCannotResumeLate() {
    List<String> trace = new ArrayList<>();
    Scheduler scheduler = new Scheduler(1);
    Fiber waiter = scheduler.newFiber(0);
    Fiber writer = scheduler.newFiber(0);
    TVar gate = Stm.newTVar(0, trace);
    int[] leftCalls = {0};
    int[] rightCalls = {0};

    StmTxn.Outcome initial = Stm.orElse(
        waiter,
        trace,
        txn -> {
          leftCalls[0]++;
          txn.read(gate);
          Stm.retry();
        },
        txn -> {
          rightCalls[0]++;
          txn.read(gate);
          Stm.retry();
        });
    check("cancel control parks", initial == StmTxn.Outcome.RETRY);
    checkParked("cancel control initial", waiter, gate, trace);
    long wakesBeforeCancel = count(trace, "stm-wake");

    Stm.cancel(waiter);
    checkDisarmed("explicit cancel", waiter);
    check("explicit cancel retires actual watch edges", count(trace, "stm-cancel-watch") > 0);
    writeAndDrain("cancelled TVar update", scheduler, writer, waiter, gate, 1, trace);
    check("cancelled watch posts no late wake", count(trace, "stm-wake") == wakesBeforeCancel);
    check("cancelled operation has no late resume", Stm.resumeIfPending(waiter) == null);
    check("cancelled branches were not re-entered", leftCalls[0] == 1 && rightCalls[0] == 1);
    checkDisarmed("cancel remains terminal", waiter);
  }

  public static void main(String[] args) {
    orElseTwoWakeRetriesThenCommit();
    atomicallyValueEmptyRetryDisarms();
    orElseBothEmptyRetriesDisarm();
    orElseStaleReadConflictsAndDisarms();
    cancelledOperationCannotResumeLate();
    System.out.println("stm-orElse-resume-cases " + passed);
  }
}
