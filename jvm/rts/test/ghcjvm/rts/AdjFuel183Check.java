// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import static ghcjvm.rts.AdjWake129Support.req;
import static ghcjvm.rts.AdjWake129Support.runOne;
import static ghcjvm.rts.AdjWake129Support.summary;

import ghcjvm.rts.AdjWake129Codes.IntThunk;
import ghcjvm.rts.AdjWake129Support.Case;

/**
 * Cached-rethrow fuel triad (astra182 #2): a long finite chain of
 * ExitFailure(throw previous) layers, each field thunk already
 * updated with a cached raise, settles under the retained terminal
 * frame at fuel 1 only by yielding per re-handling (pre-fix the
 * whole chain ran in one quantum with zero yields); a self-rethrow
 * cycle yields forever without publishing and is bounded here by a
 * fixed probe count; a cached non-exit raise still fails closed.
 * Direct schedule: production terminal-fiber shape (Stop below the
 * retained frame, payload handed off in ref0) at fuel 1, driven by
 * repeated Dispatcher.run calls that stop at every YIELD.
 */
public final class AdjFuel183Check {
  private AdjFuel183Check() {}

  public static void main(String[] args) {
    String[] names = {
        "regression.long-finite-cached-chain-fuel1-yields",
        "positive.short-cached-chain-fuel1",
        "positive.direct-cached-field-fuel1",
        "negative.self-rethrow-cycle-bounded-yields",
        "negative.cached-nonexit-fails-closed-fuel1"};
    Case[] bodies = {
        AdjFuel183Check::longChain, AdjFuel183Check::shortChain,
        AdjFuel183Check::directField, AdjFuel183Check::cycle,
        AdjFuel183Check::nonexit};
    int passed = 0;
    int failed = 0;
    for (int i = 0; i < names.length; i++) {
      if (runOne(names[i], bodies[i])) {
        passed++;
      } else {
        failed++;
      }
    }
    summary("adjfuel183", passed, failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static Con exitFailure9() {
    return new Con.R1(AdjWake129Codes.FAIL_INFO, new Con.W1(AdjWake129Codes.WORD_INFO, 9L));
  }

  /** layers deep of ExitFailure(throw previous), every field cached-raised. */
  private static Con chain(int layers) {
    Con cur = exitFailure9();
    for (int i = 0; i < layers; i++) {
      Thunk t = new Thunk(new IntThunk(0L).info(0));
      Con next = new Con.R1(AdjWake129Codes.FAIL_INFO, t);
      t.publishRaise(new HsException(HsException.USER, cur));
      cur = next;
    }
    return cur;
  }

  /**
   * Drive one fuel-1 terminal fiber through at most maxSteps dispatch
   * calls; returns the last status and the YIELD count in yieldsOut[0].
   */
  private static int drive(Scheduler sch, Object payload, int maxSteps, int[] yieldsOut) {
    MallocOps.AdjustorTerminalCode code =
        MallocOps.newAdjustorTerminalCode(HsException.USER);
    Fiber term = sch.newRoot(0, 1L, Abi.DEFAULT_STACK_LIMIT, false, code.frame(), false);
    term.pushInfo(code.frame());
    term.writeHandoffRef0(payload);
    term.next = code.frame();
    int yields = 0;
    int st = Abi.YIELD;
    for (int step = 0; step < maxSteps && st == Abi.YIELD; step++) {
      st = Dispatcher.run(term);
      if (st == Abi.YIELD) {
        yields++;
      }
    }
    yieldsOut[0] = yields;
    return st;
  }

  private static void expectExit(Object payload, int expect, int minYields, String what) {
    Scheduler sch = new Scheduler(1);
    try {
      int[] yields = new int[1];
      int st = drive(sch, payload, 100000, yields);
      req(st == Abi.EXIT_REQUEST, what + " status=" + st + " yields=" + yields[0]);
      req(sch.exitRequest != null && sch.exitRequest.value() == expect
              && sch.exitRequest.kind() == RuntimeExitControl.Kind.EXIT,
          what + " exit=" + sch.exitRequest);
      req(yields[0] >= minYields, what + " yields=" + yields[0] + " want>=" + minYields);
    } finally {
      sch.exitRequest = null;
      sch.shutdown();
    }
  }

  private static void longChain() {
    expectExit(chain(48), 9, 40, "long finite cached chain");
  }

  private static void shortChain() {
    expectExit(chain(2), 9, 2, "short cached chain");
  }

  private static void directField() {
    Thunk t = new Thunk(new IntThunk(0L).info(0));
    t.publishRaise(new HsException(HsException.USER, exitFailure9()));
    expectExit(new Con.R1(AdjWake129Codes.FAIL_INFO, t), 9, 1, "direct cached field");
  }

  private static void cycle() {
    Thunk t = new Thunk(new IntThunk(0L).info(0));
    Con self = new Con.R1(AdjWake129Codes.FAIL_INFO, t);
    t.publishRaise(new HsException(HsException.USER, self));
    Scheduler sch = new Scheduler(1);
    try {
      int[] yields = new int[1];
      int st = drive(sch, self, 64, yields);
      req(st == Abi.YIELD, "cycle published status=" + st + " yields=" + yields[0]);
      req(yields[0] >= 32, "cycle yields=" + yields[0] + " want>=32");
      req(sch.exitRequest == null, "cycle published exit=" + sch.exitRequest);
    } finally {
      sch.exitRequest = null;
      sch.shutdown();
    }
  }

  private static void nonexit() {
    Thunk t = new Thunk(new IntThunk(0L).info(0));
    t.publishRaise(new HsException(HsException.USER, "adjfuel183-boom"));
    expectExit(new Con.R1(AdjWake129Codes.FAIL_INFO, t), 1, 1, "cached non-exit raise");
  }
}
