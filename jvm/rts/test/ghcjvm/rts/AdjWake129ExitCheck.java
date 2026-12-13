// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import static ghcjvm.rts.AdjWake129Support.adjustor;
import static ghcjvm.rts.AdjWake129Support.freeQuietly;
import static ghcjvm.rts.AdjWake129Support.parkable;
import static ghcjvm.rts.AdjWake129Support.pump;
import static ghcjvm.rts.AdjWake129Support.req;
import static ghcjvm.rts.AdjWake129Support.runOne;
import static ghcjvm.rts.AdjWake129Support.summary;

import ghcjvm.rts.AdjWake129Codes.IntThunk;
import ghcjvm.rts.AdjWake129Codes.RaiseFail;

/**
 * ExitFailure-field triad (fib129): a field already updated behind an
 * indirection publishes its real code silently, a field blackholed by a
 * concurrent evaluator waits for its owner then publishes, and an
 * unreadable nested field fails closed to exit 1.
 */
public final class AdjWake129ExitCheck {
  private AdjWake129ExitCheck() {}

  public static void main(String[] args) {
    int passed = 0;
    int failed = 0;
    if (runOne("regression.exitfailure-indirection-field",
        AdjWake129ExitCheck::indirectionField)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("positive.exitfailure-blackhole-field-waits", AdjWake129ExitCheck::blackholeField)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("negative.exitfailure-unreadable-field-fails-closed",
        AdjWake129ExitCheck::unreadableField)) {
      passed++;
    } else {
      failed++;
    }
    summary("adjwakeexit129", passed, failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  /** Raise {@code payload} through a real adjustor; pin the exit request. */
  private static void raisedWith(Scheduler sch, Object payload, int expect, String what) {
    RaiseFail code = new RaiseFail();
    code.payload = payload;
    Addr stub = adjustor(code);
    try {
      Fiber f = parkable(sch);
      req(MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {1L}) == Abi.BLOCK,
          "not blocked");
      pump(sch, 10000L, () -> sch.exitRequest != null);
      req(sch.exitRequest != null
              && sch.exitRequest.value() == expect
              && sch.exitRequest.kind() == RuntimeExitControl.Kind.EXIT,
          what + " exit=" + sch.exitRequest);
    } finally {
      sch.exitRequest = null;
      freeQuietly(stub);
    }
  }

  private static void indirectionField() {
    Scheduler sch = new Scheduler(1);
    try {
      Thunk t = new Thunk(new IntThunk(9L).info(0));
      t.publish(new Con.W1(AdjWake129Codes.WORD_INFO, 9L));
      raisedWith(sch, new Con.R1(AdjWake129Codes.FAIL_INFO, t), 9,
          "already-evaluated indirection field");
    } finally {
      sch.shutdown();
    }
  }

  private static void blackholeField() {
    Scheduler sch = new Scheduler(1);
    try {
      Thunk t = new Thunk(new IntThunk(9L).info(0));
      req(t.tryClaimForTest(), "blackhole claim refused");
      RaiseFail code = new RaiseFail();
      code.payload = new Con.R1(AdjWake129Codes.FAIL_INFO, t);
      Addr stub = adjustor(code);
      try {
        Fiber f = parkable(sch);
        req(MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {1L}) == Abi.BLOCK,
            "not blocked");
        pump(sch, 300L, () -> false);
        req(sch.exitRequest == null,
            "blackholed field published before owner update: " + sch.exitRequest);
        t.publish(new Con.W1(AdjWake129Codes.WORD_INFO, 9L));
        pump(sch, 10000L, () -> sch.exitRequest != null);
        req(sch.exitRequest != null && sch.exitRequest.value() == 9,
            "blackhole field never published 9, exit=" + sch.exitRequest);
      } finally {
        sch.exitRequest = null;
        freeQuietly(stub);
      }
    } finally {
      sch.shutdown();
    }
  }

  private static void unreadableField() {
    Scheduler sch = new Scheduler(1);
    try {
      Thunk t = new Thunk(new IntThunk(9L).info(0));
      t.publish(new Con.R1(AdjWake129Codes.FAIL_INFO,
          new Con.W1(AdjWake129Codes.WORD_INFO, 9L)));
      raisedWith(sch, new Con.R1(AdjWake129Codes.FAIL_INFO, t), 1,
          "unreadable nested field must fail closed to 1");
    } finally {
      sch.shutdown();
    }
  }
}
