// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * O0 CAF-root entry checks for {@link CafEntryOps} (Goal 0028 standalone).
 *
 * <p>Proves evaluation-once vs action-twice (the body runs on the first force
 * only; the forced IO action runs on every root run), cached eval-exception
 * vs rerun action-exception, blackhole bounce plus wake delivery, loud
 * malformed/non-action refusals (a refused function body never runs), nested
 * thunk forcing under the same guard, and tiny-stack refusal before the claim
 * CAS (no stranded BLACKHOLE; a retry with room succeeds).
 *
 * <p>Standalone harness in the style of {@code BlackholeHelloCheck}: run with
 * {@code java -cp <rts>:<rts-test> ghcjvm.rts.CafEntryCheck}.
 */
public final class CafEntryCheck {
  private CafEntryCheck() {}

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

  public static void main(String[] args) {
    evalOnceActionTwice();
    bareFunctionAction();
    cachedEvalException();
    actionExceptionNotCached();
    blackholeBounceDelivery();
    malformedRefusals();
    exactPapWithLanesAccepted();
    nestedThunkUnderGuard();
    tinyStackRefusesBeforeClaim();
    entryArgValidation();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("caf-entry-cases " + passed);
  }

  // ------------------------------------------------------------ scaffolding

  /** A THUNK body returning a fixed value and counting runs. */
  private static final class ValBody extends Code {
    private final Info self;
    private final int[] runs;
    private Object value;

    ValBody(int[] runs, Object value) {
      this.runs = runs;
      this.value = value;
      this.self = Info.thunk(this, 0, "cafentry-val-thunk");
    }

    @Override
    public int run(int label, Fiber f) {
      runs[0]++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** A THUNK body raising a USER exception and counting runs. */
  private static final class ThrowBody extends Code {
    private final Info self;
    private final int[] runs;
    private final String tag;

    ThrowBody(int[] runs, String tag) {
      this.runs = runs;
      this.tag = tag;
      this.self = Info.thunk(this, 0, "cafentry-throw-thunk");
    }

    @Override
    public int run(int label, Fiber f) {
      runs[0]++;
      return f.raise(new HsException(HsException.USER, tag));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** A FUNCTION body with configurable shape, counting runs, returning a Con. */
  private static final class FunBody extends Code {
    private final Info self;
    private final int[] runs;
    private final Con result;
    long sawW;
    Object sawR;

    FunBody(String name, int wordArgs, int refArgs, int formal, int[] runs, Con result) {
      this.runs = runs;
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, wordArgs, refArgs, formal, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs[0]++;
      sawW = f.w[0];
      sawR = f.r[0];
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** A FUNCTION formal-1/0-lane action raising USER on every run. */
  private static final class RaiseAction extends Code {
    private final Info self;
    private final int[] runs;

    RaiseAction(int[] runs) {
      this.runs = runs;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "cafentry-raise-action", 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs[0]++;
      return f.raise(new HsException(HsException.USER, "action-boom"));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private record Outcome(int status, Fiber fiber) {}

  private static Outcome runRoot(Info entry, int stackLimit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, stackLimit, false);
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int st = Dispatcher.run(f);
    return new Outcome(st, f);
  }

  private static Con con(long payload) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {payload}, new Object[0]);
  }

  private static boolean loudCafRefusal(Outcome o) {
    return o.status() == Abi.FAULT
        && o.fiber().faultMessage() != null
        && o.fiber().faultMessage().contains("CAF root");
  }

  private static String outcome(Outcome o) {
    return "st=" + o.status() + " fault=" + o.fiber().faultMessage();
  }

  // ------------------------------------------------------------------ cases

  private static void evalOnceActionTwice() {
    int[] body = {0};
    int[] action = {0};
    Con done = con(7);
    FunBody fun = new FunBody("cafentry-action", 0, 0, 1, action, done);
    Pap pap = Pap.ofFunction(fun.self);
    ValBody code = new ValBody(body, pap);
    Thunk cell = new Thunk(code.self);
    Info entry = CafEntryOps.entry(cell, "eval-once-root");

    Outcome first = runRoot(entry, 64);
    check("eval-once: first run DONE",
        first.status() == Abi.DONE && first.fiber().r[0] == done, outcome(first));
    check("eval-once: body ran once", body[0] == 1, "body=" + body[0]);
    check("eval-once: action ran once", action[0] == 1, "action=" + action[0]);
    check("eval-once: cell updated to the PAP",
        cell.stateAcquire() == Thunk.INDIRECTION && cell.payload() == pap,
        "state=" + cell.stateAcquire() + " payload=" + cell.payload());

    Outcome second = runRoot(entry, 64);
    check("action-twice: second run DONE",
        second.status() == Abi.DONE && second.fiber().r[0] == done, outcome(second));
    check("action-twice: body still once (evaluation once)", body[0] == 1, "body=" + body[0]);
    check("action-twice: action twice (action on every run)", action[0] == 2, "action=" + action[0]);
  }

  private static void bareFunctionAction() {
    int[] body = {0};
    int[] action = {0};
    Con done = con(11);
    FunBody fun = new FunBody("cafentry-bare-action", 0, 0, 1, action, done);
    ValBody code = new ValBody(body, fun.self);
    Thunk cell = new Thunk(code.self);

    Outcome o = runRoot(CafEntryOps.entry(cell, "bare-fun-root"), 64);
    check("bare-fun: accepted and DONE",
        o.status() == Abi.DONE && o.fiber().r[0] == done, outcome(o));
    check("bare-fun: body once, action once", body[0] == 1 && action[0] == 1,
        "body=" + body[0] + " action=" + action[0]);
  }

  private static void cachedEvalException() {
    int[] body = {0};
    ThrowBody code = new ThrowBody(body, "eval-boom");
    Thunk cell = new Thunk(code.self);
    Info entry = CafEntryOps.entry(cell, "eval-exc-root");

    Outcome first = runRoot(entry, 64);
    check("eval-exc: first run faults uncaught user",
        first.status() == Abi.FAULT
            && first.fiber().faultMessage() != null
            && first.fiber().faultMessage().contains("uncaught user"),
        outcome(first));
    check("eval-exc: body ran once", body[0] == 1, "body=" + body[0]);

    Outcome second = runRoot(entry, 64);
    check("eval-exc: second run re-raises without re-running",
        second.status() == Abi.FAULT
            && second.fiber().faultMessage() != null
            && second.fiber().faultMessage().contains("uncaught user")
            && body[0] == 1,
        outcome(second) + " body=" + body[0]);
  }

  private static void actionExceptionNotCached() {
    int[] body = {0};
    int[] action = {0};
    RaiseAction code = new RaiseAction(action);
    Pap pap = Pap.ofFunction(code.self);
    ValBody vcode = new ValBody(body, pap);
    Thunk cell = new Thunk(vcode.self);
    Info entry = CafEntryOps.entry(cell, "action-exc-root");

    Outcome first = runRoot(entry, 64);
    check("action-exc: first run faults uncaught user",
        first.status() == Abi.FAULT
            && first.fiber().faultMessage() != null
            && first.fiber().faultMessage().contains("uncaught user"),
        outcome(first));
    check("action-exc: body once, action once", body[0] == 1 && action[0] == 1,
        "body=" + body[0] + " action=" + action[0]);

    Outcome second = runRoot(entry, 64);
    check("action-exc: second run faults again (action re-runs)",
        second.status() == Abi.FAULT
            && second.fiber().faultMessage() != null
            && second.fiber().faultMessage().contains("uncaught user"),
        outcome(second));
    check("action-exc: body still once, action twice", body[0] == 1 && action[0] == 2,
        "body=" + body[0] + " action=" + action[0]);
  }

  private static void blackholeBounceDelivery() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      int[] body = {0};
      int[] action = {0};
      Con done = con(13);
      FunBody fun = new FunBody("cafentry-bh-action", 0, 0, 1, action, done);
      ValBody code = new ValBody(body, Pap.ofFunction(fun.self));
      Thunk cell = new Thunk(code.self);
      Fiber waiter = s.newFiber(0);
      Fiber owner = s.newFiber(0);
      if (!cell.tryClaimForTest()) {
        check("blackhole: claim", false, "claim failed");
        return;
      }
      cell.installUpdateFrameForTest(owner);
      owner.next = code.self;
      waiter.next = CafEntryOps.entry(cell, "blackhole-root");
      boolean stepped = s.stepCapability(0);
      check("blackhole: waiter bounces (parks on the cell)",
          stepped && waiter.blockedOn == cell,
          "step=" + stepped + " blockedOn=" + waiter.blockedOn);
      s.runUntilIdle();
      check("blackhole: waiter completes with the action result",
          waiter.state == FiberState.DONE && waiter.r[0] == done && waiter.blockedOn == null,
          "state=" + waiter.state + " r0=" + waiter.r[0] + " blockedOn=" + waiter.blockedOn);
      check("blackhole: body once, action once (shared evaluation)",
          body[0] == 1 && action[0] == 1 && owner.state == FiberState.DONE,
          "body=" + body[0] + " action=" + action[0] + " owner=" + owner.state);
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void malformedRefusals() {
    Con probe = con(17);
    // A bare constructor value is not an action.
    refuse("con-value", probe, null);
    // Wrong-arity / wrong-lane bare functions are not actions.
    int[] zero = {0};
    refuse("fun-formal0",
        new FunBody("cafentry-formal0", 0, 0, 0, zero, probe).self, zero);
    int[] lane = {0};
    refuse("fun-formal1-lane1",
        new FunBody("cafentry-lane1", 0, 1, 1, lane, probe).self, lane);
    int[] two = {0};
    refuse("fun-formal2",
        new FunBody("cafentry-formal2", 0, 0, 2, two, probe).self, two);
    // A short PAP (fewer captured lanes than the function's) must refuse:
    // Pap.enter would silently zero the missing lane.
    int[] shortFun = {0};
    FunBody shortCode = new FunBody("cafentry-short-fun", 1, 0, 2, shortFun, probe);
    Pap shortPap = new Pap(
        Pap.descriptor("cafentry-short/pap"), shortCode.self,
        new long[0], new Object[0], new byte[0], 1);
    refuse("pap-short-capture", shortPap, shortFun);
    // An over-captured PAP (more lanes than the function's) must refuse.
    int[] overFun = {0};
    FunBody overCode = new FunBody("cafentry-over-fun", 0, 0, 1, overFun, probe);
    Pap overPap = new Pap(
        Pap.descriptor("cafentry-over/pap"), overCode.self,
        new long[0], new Object[] {probe}, new byte[] {Abi.REP_REF}, 1);
    refuse("pap-over-capture", overPap, overFun);
    // A PAP that still needs two arguments is not a saturated action.
    int[] twoLeft = {0};
    FunBody twoCode = new FunBody("cafentry-twoleft-fun", 0, 0, 2, twoLeft, probe);
    Pap twoPap = new Pap(
        Pap.descriptor("cafentry-twoleft/pap"), twoCode.self,
        new long[0], new Object[0], new byte[0], 2);
    refuse("pap-arityleft2", twoPap, twoLeft);
    // Null is not an action.
    refuse("null-value", null, null);
  }

  /** A forced bad value must fault loudly, and the function must never run. */
  private static void refuse(String name, Object badValue, int[] funRuns) {
    int[] body = {0};
    ValBody code = new ValBody(body, badValue);
    Thunk cell = new Thunk(code.self);
    Outcome o = runRoot(CafEntryOps.entry(cell, "refuse-" + name), 64);
    check("refuse-" + name + ": loud CAF refusal", loudCafRefusal(o), outcome(o));
    if (funRuns != null) {
      check("refuse-" + name + ": refused function never entered",
          funRuns[0] == 0, "funRuns=" + funRuns[0]);
    }
  }

  private static void exactPapWithLanesAccepted() {
    int[] body = {0};
    int[] fun = {0};
    Con sentinel = con(19);
    Con done = con(23);
    FunBody code = new FunBody("cafentry-lanes-fun", 1, 1, 3, fun, done);
    Pap pap = new Pap(
        Pap.descriptor("cafentry-lanes/pap"), code.self,
        new long[] {0xC0FFEEL}, new Object[] {sentinel},
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    ValBody vcode = new ValBody(body, pap);
    Thunk cell = new Thunk(vcode.self);
    Outcome o = runRoot(CafEntryOps.entry(cell, "exact-pap-root"), 64);
    check("exact-pap: accepted and DONE",
        o.status() == Abi.DONE && o.fiber().r[0] == done, outcome(o));
    check("exact-pap: function ran once with exactly the captured lanes",
        fun[0] == 1 && code.sawW == 0xC0FFEEL && code.sawR == sentinel,
        "fun=" + fun[0] + " w=" + code.sawW + " r=" + code.sawR);
  }

  private static void nestedThunkUnderGuard() {
    // A CAF value that is itself a thunk is forced under the same guard.
    int[] body = {0};
    int[] inner = {0};
    int[] action = {0};
    Con done = con(29);
    FunBody fun = new FunBody("cafentry-nested-action", 0, 0, 1, action, done);
    ValBody innerCode = new ValBody(inner, Pap.ofFunction(fun.self));
    Thunk innerCell = new Thunk(innerCode.self);
    ValBody outerCode = new ValBody(body, innerCell);
    Thunk cell = new Thunk(outerCode.self);
    Outcome o = runRoot(CafEntryOps.entry(cell, "nested-root"), 64);
    check("nested-thunk: forced through to DONE",
        o.status() == Abi.DONE && o.fiber().r[0] == done, outcome(o));
    check("nested-thunk: each level ran once", body[0] == 1 && inner[0] == 1 && action[0] == 1,
        "body=" + body[0] + " inner=" + inner[0] + " action=" + action[0]);

    // A malformed PAP nested under a thunk is still refused, never mis-entered.
    int[] funRuns = {0};
    FunBody badFun = new FunBody("cafentry-nested-badfun", 1, 0, 2, funRuns, done);
    Pap badPap = new Pap(
        Pap.descriptor("cafentry-nested-bad/pap"), badFun.self,
        new long[0], new Object[0], new byte[0], 1);
    int[] inner2 = {0};
    ValBody innerCode2 = new ValBody(inner2, badPap);
    int[] body2 = {0};
    ValBody outerCode2 = new ValBody(body2, new Thunk(innerCode2.self));
    Thunk cell2 = new Thunk(outerCode2.self);
    Outcome o2 = runRoot(CafEntryOps.entry(cell2, "nested-bad-root"), 64);
    check("nested-bad: loud CAF refusal", loudCafRefusal(o2), outcome(o2));
    check("nested-bad: refused function never entered", funRuns[0] == 0, "funRuns=" + funRuns[0]);
  }

  private static void tinyStackRefusesBeforeClaim() {
    int[] body = {0};
    int[] action = {0};
    Con done = con(31);
    FunBody fun = new FunBody("cafentry-tiny-action", 0, 0, 1, action, done);
    ValBody code = new ValBody(body, Pap.ofFunction(fun.self));
    Thunk cell = new Thunk(code.self);
    Info entry = CafEntryOps.entry(cell, "tiny-root");

    Outcome tiny = runRoot(entry, 3);
    check("tiny-stack: loud stack refusal",
        tiny.status() == Abi.FAULT
            && tiny.fiber().faultMessage() != null
            && tiny.fiber().faultMessage().contains("stack limit exceeded"),
        outcome(tiny));
    check("tiny-stack: cell never claimed (still UNEVALUATED)",
        cell.stateAcquire() == Thunk.UNEVALUATED, "state=" + cell.stateAcquire());
    check("tiny-stack: body never ran", body[0] == 0, "body=" + body[0]);

    Outcome retry = runRoot(entry, 64);
    check("tiny-stack: retry with room evaluates once and acts",
        retry.status() == Abi.DONE && body[0] == 1 && action[0] == 1,
        outcome(retry) + " body=" + body[0] + " action=" + action[0]);
  }

  private static void entryArgValidation() {
    boolean nonThunk;
    try {
      CafEntryOps.entry(con(37), "not-a-cell");
      nonThunk = false;
    } catch (IllegalArgumentException expected) {
      nonThunk = true;
    }
    check("entry-args: non-thunk cell refused", nonThunk, "no refusal");
    boolean nullCell;
    try {
      CafEntryOps.entry(null, "null-cell");
      nullCell = false;
    } catch (IllegalArgumentException expected) {
      nullCell = true;
    }
    check("entry-args: null cell refused", nullCell, "no refusal");
  }
}
