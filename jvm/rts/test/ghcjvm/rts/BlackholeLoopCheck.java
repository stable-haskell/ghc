// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W1.7-R3 LOW-1: entering a black hole owned by the entering fiber itself
 * raises {@code <<loop>>} ({@link RtsExceptions#nonTermination}) instead of
 * parking forever. RTS twin of the compiled {@code LoopSelf} probe
 * ({@code let x = case x of ...} under {@code catch#} whose handler returns
 * 7): GHC catches NonTermination.
 *
 * <p>Uses only pre-existing RTS APIs so it compiles against the base (red
 * there: the self-enter parks and the run returns BLOCK) and the tip
 * (green).
 */
public final class BlackholeLoopCheck {
  private BlackholeLoopCheck() {}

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
    selfEnterCaught();
    selfEnterUncaught();
    otherFiberStillParks();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("blackhole-loop-cases " + passed);
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static void selfEnterCaught() {
    Thunk[] box = new Thunk[1];
    SelfEnter body = new SelfEnter(box);
    Thunk t = new Thunk(body.entry());
    box[0] = t;
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("loop: catch push", false, "reserve failed");
      return;
    }
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("loop: self-entry raises NonTermination to the handler",
        st == Abi.DONE && h.got == RtsExceptions.nonTermination() && body.count == 1,
        "st=" + st + " got=" + h.got + " count=" + body.count + " fault=" + f.faultMessage());
    check("loop: updatee holds the re-raise after self-entry",
        t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());
  }

  private static void selfEnterUncaught() {
    Thunk[] box = new Thunk[1];
    SelfEnter body = new SelfEnter(box);
    Thunk t = new Thunk(body.entry());
    box[0] = t;
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("loop: uncaught self-entry faults with NonTermination raised",
        st == Abi.FAULT && f.raised != null && f.raised.payload() == RtsExceptions.nonTermination(),
        "st=" + st + " raised=" + f.raised + " fault=" + f.faultMessage());
  }

  private static void otherFiberStillParks() {
    SuspendBody body = new SuspendBody();
    Thunk t = new Thunk(body.entry());
    Fiber owner = bareFiber();
    owner.pushInfo(Stop.frame(0, 0));
    owner.next = new EnterThunk(t).entry();
    int os = Dispatcher.run(owner);
    if (!(os == Abi.BLOCK && t.stateAcquire() == Thunk.BLACKHOLE)) {
      check("loop: owner suspends mid-evaluation", false, "st=" + os + " state=" + t.stateAcquire());
      return;
    }
    check("loop: owner suspends mid-evaluation", true, "");
    Fiber waiter = bareFiber();
    waiter.pushInfo(Stop.frame(0, 0));
    waiter.next = new EnterThunk(t).entry();
    int ws = Dispatcher.run(waiter);
    check("loop: another fiber's waiter still parks (no false loop)",
        ws == Abi.BLOCK && waiter.blockedOn == t,
        "st=" + ws + " blockedOn=" + waiter.blockedOn + " fault=" + waiter.faultMessage());
  }

  /** Thunk body that enters its own thunk (a compiled self-loop). */
  private static final class SelfEnter extends Code {
    private final Thunk[] box;
    private final Info self;
    int count;

    SelfEnter(Thunk[] box) {
      this.box = box;
      this.self = Info.thunk(this, 0, "self-enter");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      f.r[0] = box[0];
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body that suspends mid-evaluation, leaving a real black hole. */
  private static final class SuspendBody extends Code {
    private final Info self;

    SuspendBody() {
      this.self = Info.thunk(this, 0, "suspend");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.BLOCK;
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
