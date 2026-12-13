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
import ghcjvm.rts.AdjWake129Support.Case;

/**
 * Cached-raise / SomeException-blackhole triad (fib129 follow-up): a lazy
 * ExitFailure field whose thunk already raised ENTERs and re-delivers the
 * cached RaiseClosure (silent 9, pre-fix silent 1); a SomeException payload
 * blackholed by another evaluator waits for its publication (pre-fix
 * premature reported 1); unevaluated and cached-raise payloads through
 * SomeException publish 9; a cached non-exit raise fails closed to 1.
 */
public final class AdjTerminal129Check {
  private static final Info SOME_INFO = Info.constructor(
      "GHC.Internal.Exception.Type.SomeException", 2,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"r", "r"});
  private AdjTerminal129Check() {}

  /** Thunk body returning ExitFailure 9. */
  static final class ExitThunk extends Code {
    private final Info self = Info.thunk(this, 0, "adjterminal129-exitthunk");
    @Override public int run(int label, Fiber f) {
      f.r[0] = exitFailure9();
      return Abi.RETURN;
    }

    @Override public Info info(int label) { return self; }
  }

  public static void main(String[] args) {
    String[] names = {
        "regression.cached-raise-exitfailure-field",
        "regression.someexception-blackhole-waits",
        "positive.someexception-unevaluated-exitfailure",
        "positive.cached-raise-through-someexception",
        "negative.cached-raise-nonexit-field-fails-closed"};
    Case[] bodies = {
        AdjTerminal129Check::cachedRaiseField, AdjTerminal129Check::someBlackhole,
        AdjTerminal129Check::someUnevaluated, AdjTerminal129Check::cachedThroughSome,
        AdjTerminal129Check::cachedNonExit};
    int passed = 0;
    int failed = 0;
    for (int i = 0; i < names.length; i++) {
      if (runOne(names[i], bodies[i])) {
        passed++;
      } else {
        failed++;
      }
    }
    summary("adjterminal129", passed, failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static Con exitFailure9() {
    return new Con.R1(AdjWake129Codes.FAIL_INFO, new Con.W1(AdjWake129Codes.WORD_INFO, 9L));
  }

  /** SomeException evidence ahead of the payload (last ref field). */
  private static Con some(Object payload) {
    return new Con.R2(SOME_INFO, new Object(), payload);
  }

  /** Raise {@code payload} through a real adjustor; pin the exit request. */
  private static void raised(Object payload, int expect, String what) {
    Scheduler sch = new Scheduler(1);
    try {
      RaiseFail code = new RaiseFail();
      code.payload = payload;
      Addr stub = adjustor(code);
      try {
        Fiber f = parkable(sch);
        req(MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {1L}) == Abi.BLOCK,
            "not blocked");
        pump(sch, 10000L, () -> sch.exitRequest != null);
        req(sch.exitRequest != null && sch.exitRequest.value() == expect
                && sch.exitRequest.kind() == RuntimeExitControl.Kind.EXIT,
            what + " exit=" + sch.exitRequest);
      } finally {
        sch.exitRequest = null;
        freeQuietly(stub);
      }
    } finally {
      sch.shutdown();
    }
  }
  private static void cachedRaiseField() {
    Thunk t = new Thunk(new IntThunk(9L).info(0));
    t.publishRaise(new HsException(HsException.USER, exitFailure9()));
    raised(new Con.R1(AdjWake129Codes.FAIL_INFO, t), 9, "cached-raise field");
    raised(new Con.R1(AdjWake129Codes.FAIL_INFO, t.payload()), 9, "direct cached field");
  }

  private static void someBlackhole() {
    Scheduler sch = new Scheduler(1);
    try {
      Thunk t = new Thunk(new ExitThunk().info(0));
      req(t.tryClaimForTest(), "blackhole claim refused");
      RaiseFail code = new RaiseFail();
      code.payload = some(t);
      Addr stub = adjustor(code);
      try {
        Fiber f = parkable(sch);
        req(MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {1L}) == Abi.BLOCK,
            "not blocked");
        pump(sch, 300L, () -> false);
        req(sch.exitRequest == null,
            "blackholed SomeException published early: " + sch.exitRequest);
        t.publish(exitFailure9());
        pump(sch, 10000L, () -> sch.exitRequest != null);
        req(sch.exitRequest != null && sch.exitRequest.value() == 9,
            "blackholed SomeException never published 9, exit=" + sch.exitRequest);
      } finally {
        sch.exitRequest = null;
        freeQuietly(stub);
      }
    } finally {
      sch.shutdown();
    }
  }

  private static void someUnevaluated() {
    raised(some(new Thunk(new ExitThunk().info(0))), 9, "unevaluated SomeException payload");
  }
  private static void cachedThroughSome() {
    Thunk t = new Thunk(new ExitThunk().info(0));
    t.publishRaise(new HsException(HsException.USER, exitFailure9()));
    raised(some(t), 9, "cached-raise through SomeException");
    raised(some(t.payload()), 9, "direct cached exception payload");
  }
  private static void cachedNonExit() {
    Thunk t = new Thunk(new IntThunk(9L).info(0));
    t.publishRaise(new HsException(HsException.USER, "adjterminal129-boom"));
    raised(new Con.R1(AdjWake129Codes.FAIL_INFO, t), 1,
        "cached non-exit raise must fail closed to 1");
    raised(t.payload(), 1, "direct cached non-exit payload");
  }
}
