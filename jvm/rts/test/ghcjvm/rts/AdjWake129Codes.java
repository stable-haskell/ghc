// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Code bodies for the fib129 wake checks: a nest/continuation chain ending
 * in a delay leaf. The leaf parks through {@link Delay#delayUs} behind a
 * RETURN_POINT resume frame re-entering it at label 1 (the
 * {@link Fiber#park} ResumePoint guard fires on any other frame).
 */
final class AdjWake129Codes {
  private AdjWake129Codes() {}

  static final Info WORD_INFO =
      Info.constructor("adjwake129-word", 1, new byte[] {Abi.REP_WORD}, new String[] {"int"});
  static final Info FAIL_INFO =
      Info.constructor("GHC.Internal.IO.Exception.ExitFailure", 1,
          new byte[] {Abi.REP_REF}, new String[] {"r"});

  static long wordAt(Fiber f) {
    return f.r[0] instanceof Con.W1 w ? w.w0 : 0L;
  }

  /** Settlement sink written by the outermost continuation. */
  static final class Sink {
    volatile long outerW = -1L;
  }

  /** Continuation: reads the handoff word, records +1, returns it. */
  static final class Cont extends Code {
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "adjwake129-cont", 0, 1, 0, 0);
    volatile Sink sink;

    @Override public int run(int label, Fiber f) {
      long w = f.readHandoffWord0();
      f.popR();
      f.r[0] = new Con.W1(WORD_INFO, w + 1L);
      if (sink != null) {
        sink.outerW = w + 1L;
      }
      return Abi.RETURN;
    }

    @Override public Info info(int label) { return self; }
  }

  /** One dynamic-call level: increments the word argument, calls onward. */
  static final class Nest extends Code {
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "adjwake129-nest", 0, 1, 1, 0, 1);
    volatile Addr next;
    volatile Code cont;
    volatile Fiber seen;
    final AtomicInteger calls = new AtomicInteger();

    @Override public int run(int label, Fiber f) {
      calls.incrementAndGet();
      seen = f;
      f.pushInfo(cont.info(0));
      f.next = ContinueResume.frame();
      int rc = MallocOps.requestAdjustor(f, next, "int->int", new Object[] {wordAt(f) + 1L});
      return rc == Abi.BLOCK ? Abi.BLOCK : rc;
    }

    @Override public Info info(int label) { return self; }
  }

  /**
   * Delay leaf: label 0 parks on the timer service behind the label-1
   * RETURN_POINT resume frame; the wake re-enters at label 1 and returns
   * the boxed word 6 to the adjustor finish frame.
   */
  static final class DelayLeaf extends Code {
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "adjwake129-leaf", 0, 1, 1, 0, 1);
    private final Info resume =
        Info.block(this, 1, Abi.RETURN_POINT, "adjwake129-leaf-resume", 0, 1, 0, 0);
    final long delayUs;
    final AtomicInteger calls = new AtomicInteger();
    volatile Fiber seen;
    volatile String thread;
    volatile java.util.concurrent.CountDownLatch entered;
    volatile java.util.concurrent.CountDownLatch release;

    DelayLeaf(long delayUs) {
      this.delayUs = delayUs;
    }

    @Override public int run(int label, Fiber f) {
      calls.incrementAndGet();
      seen = f;
      thread = Thread.currentThread().getName();
      if (label == 1) {
        f.r[0] = new Con.W1(WORD_INFO, 6L);
        return Abi.RETURN;
      }
      if (label != 0) {
        return f.fault("adjwake129-leaf bad label " + label);
      }
      if (entered != null) {
        entered.countDown();
        try {
          release.await(10L, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
          throw new AssertionError(e);
        }
      }
      f.next = resume;
      return Delay.delayUs(f, delayUs);
    }

    @Override public Info info(int label) { return label == 1 ? resume : self; }
  }

  /** Raising leaf: installs the payload as a user raise. */
  static final class RaiseFail extends Code {
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "adjwake129-raise", 0, 1, 1, 0, 1);
    volatile Object payload;

    @Override public int run(int label, Fiber f) {
      f.raised = new HsException(HsException.USER, payload);
      return Abi.RAISE;
    }

    @Override public Info info(int label) { return self; }
  }

  /** Thunk body returning a boxed word value. */
  static final class IntThunk extends Code {
    private final Info self = Info.thunk(this, 0, "adjwake129-intthunk");
    private final long v;

    IntThunk(long v) {
      this.v = v;
    }

    @Override public int run(int label, Fiber f) {
      f.r[0] = new Con.W1(WORD_INFO, v);
      return Abi.RETURN;
    }

    @Override public Info info(int label) { return self; }
  }
}
