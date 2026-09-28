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
 * <p>The deep case pins the routing choice: the body runs two blocks; the
 * first pushes a data frame that rewrites the result (42 to 1042) and the
 * second overflows above it. Frames above the {@code <update>} are already
 * sync-popped when {@link ThunkUpdate} sees the raise, so a ThunkUpdate-local
 * async freeze would resume the second block without its continuation and
 * yield 42. The revert re-runs the whole body (count 2) and yields 1042,
 * which is correct for every shape.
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
    Con big = con1042();
    CountingBody body = new CountingBody(value, big, deep);
    Con want = deep ? big : value;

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
        st2 == Abi.DONE && roomy.r[0] == want && body.count == 2,
        "st=" + st2 + " r0=" + roomy.r[0] + " count=" + body.count);
  }

  private static Con con42() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {42}, new Object[0]);
  }

  private static Con con1042() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {1042}, new Object[0]);
  }

  /**
   * Thunk body: count evaluations, then demand more ref slots than fit.
   * Deep shape is two blocks: block 0 pushes a data frame whose
   * continuation rewrites the result, then continues to block 2, which
   * overflows above the pushed frame.
   */
  private static final class CountingBody extends Code {
    private final Con value;
    private final Con big;
    private final boolean deep;
    private final Info self;
    private final Info dataFrame;
    private final Info second;
    int count;

    CountingBody(Con value, Con big, boolean deep) {
      this.value = value;
      this.big = big;
      this.deep = deep;
      this.self = Info.thunk(this, 0, "counting-body");
      this.dataFrame = Info.block(this, 1, Abi.FUNCTION, "data-frame", 0, 0, 0, 0);
      this.second = Info.block(this, 2, Abi.FUNCTION, "second-block", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        // Data-frame continuation: pop the frame, rewrite the result.
        f.popR();
        f.r[0] = big;
        return Abi.RETURN;
      }
      if (label == 2) {
        return runSecond(f);
      }
      count++;
      if (deep) {
        if (!f.reserve(0, 1)) {
          return f.reserveFailed();
        }
        f.pushInfo(dataFrame);
        f.next = second;
        return Abi.CONTINUE;
      }
      return runSecond(f);
    }

    private int runSecond(Fiber f) {
      if (!f.reserve(0, 60)) {
        return f.reserveFailed();
      }
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 1 ? dataFrame : label == 2 ? second : self;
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
