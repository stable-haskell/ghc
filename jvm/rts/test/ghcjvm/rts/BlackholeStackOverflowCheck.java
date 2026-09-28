// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W1.7-R3 R3-2 (reviewer P2 shape): a stack overflow inside a thunk must not
 * permanently poison it. GHC delivers stack overflow asynchronously and
 * freezes updatees ({@code Threads.c:579}); here the unwind reverts the
 * black hole (base behavior), so re-forcing with more stack re-runs the
 * body and yields the value instead of re-raising {@code StackOverflow}
 * forever. Red while {@link ThunkUpdate} routes the overflow through
 * {@code publishRaise}.
 *
 * <p>The deep case pins the routing choice: a data frame sits above the
 * {@code <update>} when the overflow fires, so a ThunkUpdate-local async
 * freeze would resume without it. The revert re-runs the whole body
 * (body count 2), which is correct for every shape.
 */
public final class BlackholeStackOverflowCheck {
  private BlackholeStackOverflowCheck() {}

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
    overflowThenReforce(false);
    overflowThenReforce(true);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("blackhole-stack-overflow-cases " + passed);
  }

  private static void overflowThenReforce(boolean deep) {
    String tag = deep ? "deep" : "shallow";
    Con value = con42();
    CountingBody body = new CountingBody(value, deep);

    Fiber tight = new Fiber(Abi.DEFAULT_FUEL, 48, false);
    tight.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(tight, h.self(), Abi.UNMASKED)) {
      check("stack-overflow: " + tag + " catch push", false, "reserve failed");
      return;
    }
    Thunk t = new Thunk(body.entry());
    tight.next = new EnterThunk(t).entry();
    int st1 = Dispatcher.run(tight);
    check("stack-overflow: " + tag + " force raises to handler",
        st1 == Abi.DONE && h.got == RtsExceptions.stackOverflow(),
        "st=" + st1 + " got=" + h.got);
    check("stack-overflow: " + tag + " thunk not poisoned with re-raise",
        !(t.payload() instanceof Thunk.RaiseClosure),
        "payload=" + t.payload());
    check("stack-overflow: " + tag + " thunk reverted",
        t.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + t.stateAcquire());

    Fiber roomy = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    roomy.pushInfo(Stop.frame(0, 0));
    roomy.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(roomy);
    check("stack-overflow: " + tag + " re-force with more stack yields value",
        st2 == Abi.DONE && roomy.r[0] == value && body.count == 2,
        "st=" + st2 + " r0=" + roomy.r[0] + " count=" + body.count);
  }

  private static Con con42() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {42}, new Object[0]);
  }

  /** Thunk body: count evaluations, then demand more ref slots than fit. */
  private static final class CountingBody extends Code {
    private final Con value;
    private final boolean deep;
    private final Info self;
    private final Info dataFrame;
    int count;

    CountingBody(Con value, boolean deep) {
      this.value = value;
      this.deep = deep;
      this.self = Info.thunk(this, 0, "counting-body");
      this.dataFrame = Info.block(this, 1, Abi.FUNCTION, "data-frame", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        return f.fault("data frame must never run");
      }
      count++;
      if (deep) {
        if (!f.reserve(0, 1)) {
          return f.reserveFailed();
        }
        f.pushInfo(dataFrame);
      }
      if (!f.reserve(0, 60)) {
        return f.reserveFailed();
      }
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 1 ? dataFrame : self;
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
