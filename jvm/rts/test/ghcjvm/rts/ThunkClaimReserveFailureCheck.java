// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * D-013: a thunk claim must not stick when the update-frame reserve fails.
 *
 * <p>{@link Thunk#enter} CAS-claims {@code UNEVALUATED} to {@code BLACKHOLE}
 * and records the owner before {@code beginEvaluation} reserves the 2-slot
 * update frame. When that reserve fails (tight stack), the claim was left in
 * place with the owner set and no update frame pushed: the unwind had no
 * update frame to sweep, so the thunk stayed {@code BLACKHOLE} forever and
 * the body could never run again. The fix reverts the claim on the
 * reserve-false arm (existing {@code revertBlackhole}, then the unchanged
 * {@code reserveFailed}), so the fiber still catches {@code STACK_OVERFLOW}
 * while the thunk goes back to {@code UNEVALUATED} with the owner cleared
 * and the body unrun.
 *
 * <p>Gap closed: the existing {@link BlackholeStackOverflowCheck}
 * body-overflow and ApStack entry tests never fail the update-frame reserve
 * itself — their reserves succeed and the overflow lands in the body or in
 * the chunk restore. Every case here fails the +2 reserve at entry, before
 * the body runs. Red before the fix (thunk stays {@code BLACKHOLE} owned,
 * body count 0 forever, re-force parks instead of running); green after.
 */
public final class ThunkClaimReserveFailureCheck {
  private ThunkClaimReserveFailureCheck() {}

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
    entryReserveFailureRevertsClaim();
    oneUnderFailsBeforeBody();
    exactFitCompletes();
    roomyReforceRunsBodyOnce();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("thunk-claim-reserve-failure-cases " + passed);
  }

  /**
   * D-013 core: stack limit 4 with Stop + Catch (3 refs), so the +2 update
   * reserve (5 &gt; 4) fails before the body runs. The fiber catches {@code
   * STACK_OVERFLOW}; the thunk is back to {@code UNEVALUATED} with the owner
   * cleared and the body unrun. A second tight entry fails the same clean
   * way (multiple re-entry): the first failure leaves nothing behind.
   */
  private static void entryReserveFailureRevertsClaim() {
    Con val = con42();
    ValueBody body = new ValueBody(val);
    Thunk t = new Thunk(body.entry());
    for (int attempt = 1; attempt <= 2; attempt++) {
      String tag = "entry-fail attempt " + attempt;
      Fiber tight = new Fiber(Abi.DEFAULT_FUEL, 4, false);
      tight.pushInfo(Stop.frame(0, 0));
      RecordingHandler h = new RecordingHandler();
      if (!CatchFrame.push(tight, h.self(), Abi.UNMASKED)) {
        check("thunk-claim-reserve: " + tag + " catch push", false, "reserve failed");
        return;
      }
      check("thunk-claim-reserve: " + tag + " entry depth is Stop+Catch",
          tight.stackDepthRefs() == 3,
          "depth=" + tight.stackDepthRefs());
      tight.next = new EnterThunk(t).entry();
      int st = Dispatcher.run(tight);
      check("thunk-claim-reserve: " + tag + " force raises to handler",
          st == Abi.DONE && h.got == RtsExceptions.stackOverflow(),
          "st=" + st + " got=" + h.got);
      check("thunk-claim-reserve: " + tag + " thunk reverted to UNEVALUATED",
          t.stateAcquire() == Thunk.UNEVALUATED,
          "state=" + t.stateAcquire());
      check("thunk-claim-reserve: " + tag + " owner cleared",
          t.blackholeOwner() == null,
          "owner=" + t.blackholeOwner());
      check("thunk-claim-reserve: " + tag + " body never ran",
          body.count == 0,
          "count=" + body.count);
    }
  }

  /**
   * Boundary below: Stop + pad frame (3 refs, no catch), limit 4. The +2
   * reserve fails before the body runs; with no handler the overflow is
   * uncaught (FAULT), and the claim is still reverted with the owner
   * cleared. Pairs with {@link #exactFitCompletes} (limit 5).
   */
  private static void oneUnderFailsBeforeBody() {
    String tag = "one-under";
    Con val = con42();
    ValueBody body = new ValueBody(val);
    Thunk t = new Thunk(body.entry());
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4, false);
    f.pushInfo(Stop.frame(0, 0));
    Pad pad = new Pad();
    f.pushR("pad");
    f.pushInfo(pad.self());
    check("thunk-claim-reserve: " + tag + " entry depth is Stop+pad",
        f.stackDepthRefs() == 3,
        "depth=" + f.stackDepthRefs());
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("thunk-claim-reserve: " + tag + " uncaught overflow faults",
        st == Abi.FAULT,
        "st=" + st + " fault=" + f.faultMessage());
    check("thunk-claim-reserve: " + tag + " fault is the stack limit",
        f.faultMessage() != null && f.faultMessage().contains("stack limit"),
        "fault=" + f.faultMessage());
    check("thunk-claim-reserve: " + tag + " thunk reverted to UNEVALUATED",
        t.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + t.stateAcquire());
    check("thunk-claim-reserve: " + tag + " owner cleared",
        t.blackholeOwner() == null,
        "owner=" + t.blackholeOwner());
    check("thunk-claim-reserve: " + tag + " body never ran",
        body.count == 0,
        "count=" + body.count);
  }

  /**
   * Boundary at: same 3-ref entry depth, limit 5 (3 + 2). The reserve fits
   * exactly, the body runs once, and the thunk publishes the value.
   */
  private static void exactFitCompletes() {
    String tag = "exact-fit";
    Con val = con42();
    ValueBody body = new ValueBody(val);
    Thunk t = new Thunk(body.entry());
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 5, false);
    f.pushInfo(Stop.frame(0, 0));
    Pad pad = new Pad();
    f.pushR("pad");
    f.pushInfo(pad.self());
    check("thunk-claim-reserve: " + tag + " entry depth is Stop+pad",
        f.stackDepthRefs() == 3,
        "depth=" + f.stackDepthRefs());
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("thunk-claim-reserve: " + tag + " exact limit runs the body once",
        st == Abi.DONE && f.r[0] == val && body.count == 1,
        "st=" + st + " r0=" + f.r[0] + " count=" + body.count
            + " fault=" + f.faultMessage());
    check("thunk-claim-reserve: " + tag + " thunk published the value",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == val,
        "state=" + t.stateAcquire());
  }

  /**
   * Room case: after a tight entry failure, a roomy re-force runs the body
   * exactly once and yields the value — the failed claim cached neither a
   * value nor a raise (guards cache poisoning).
   */
  private static void roomyReforceRunsBodyOnce() {
    String tag = "roomy-reforce";
    Con val = con42();
    ValueBody body = new ValueBody(val);
    Thunk t = new Thunk(body.entry());
    Fiber tight = new Fiber(Abi.DEFAULT_FUEL, 4, false);
    tight.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(tight, h.self(), Abi.UNMASKED)) {
      check("thunk-claim-reserve: " + tag + " catch push", false, "reserve failed");
      return;
    }
    tight.next = new EnterThunk(t).entry();
    int st1 = Dispatcher.run(tight);
    check("thunk-claim-reserve: " + tag + " tight force raises to handler",
        st1 == Abi.DONE && h.got == RtsExceptions.stackOverflow(),
        "st=" + st1 + " got=" + h.got);
    check("thunk-claim-reserve: " + tag + " tight force left no claim",
        t.stateAcquire() == Thunk.UNEVALUATED && body.count == 0,
        "state=" + t.stateAcquire() + " count=" + body.count);

    Fiber roomy = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    roomy.pushInfo(Stop.frame(0, 0));
    roomy.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(roomy);
    check("thunk-claim-reserve: " + tag + " re-force runs the body once",
        st2 == Abi.DONE && roomy.r[0] == val && body.count == 1,
        "st=" + st2 + " r0=" + roomy.r[0] + " count=" + body.count
            + " fault=" + roomy.faultMessage());
    check("thunk-claim-reserve: " + tag + " thunk published the value, not a re-raise",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == val
            && !(t.payload() instanceof Thunk.RaiseClosure),
        "state=" + t.stateAcquire() + " payload=" + t.payload());
  }

  private static Con con42() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {42}, new Object[0]);
  }

  /** Thunk body: count evaluations, then return the value with no reserve. */
  private static final class ValueBody extends Code {
    private final Con value;
    private final Info self;
    int count;

    ValueBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "value-body");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Depth pad: one ref under its Info (2 refs); pops both and returns. */
  private static final class Pad extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "pad", 0, 0, 0, 1);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.popR();
      f.popR();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "rec-handler", 0, 0, 0, 0);
    Object got;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
