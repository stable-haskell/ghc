// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Goal 0008 state-machine corpus: at least 100 async/mask/update cases.
 * Driven by {@code tests/goal0008/test_async_cases.py}.
 */
public final class AsyncCheck {
  private AsyncCheck() {}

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
    deliveryMaskMatrix();
    competingAndDeath();
    updateApStack();
    nonAllocatingPoll();
    forbiddenJavaInterruptNotUsed();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    if (passed < 100) {
      System.out.println("failed: only " + passed + " cases (need >= 100)");
      System.exit(1);
    }
    System.out.println("async-cases " + passed);
  }

  /** Mask × site matrix: unmasked delivers; uninterruptible never; interruptible only when blocked. */
  private static void deliveryMaskMatrix() {
    String[] sites = {"block", "yield", "block-wait"};
    int[] masks = {
      Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE
    };
    for (int mask : masks) {
      for (String site : sites) {
        for (int blocked = 0; blocked <= 1; blocked++) {
          Scheduler sched = new Scheduler(1);
          Fiber f = registeredForDispatcher(sched);
          AsyncHarness h = f.asyncHarness;
          f.mask = mask;
          if (blocked == 1) {
            // TT-5b / W0.7 Rev 1: interruptible StubBlocker (not raw Object).
            f.blockedOn = new MatrixStubBlocker();
          }
          f.pushInfo(Stop.frame(0, 0));
          TakesException handler = new TakesException();
          handler.self = Info.block(handler, 0, Abi.FUNCTION, "h", 0, 0, 0, 0);
          CatchFrame.push(f, handler.self, Abi.UNMASKED);
          h.throwTo(f, new HsException(HsException.USER, null), "matrix");
          f.next = new Looper(site).self;
          int status = Dispatcher.run(f);
          boolean expectDeliver =
              mask == Abi.UNMASKED
                  || (mask == Abi.MASKED_INTERRUPTIBLE && blocked == 1);
          String name =
              "mask=" + mask + " site=" + site + " blocked=" + blocked;
          if (expectDeliver) {
            check(
                name + " delivers",
                handler.saw && status == Abi.DONE,
                "status=" + status + " saw=" + handler.saw + " events=" + h.events());
          } else {
            check(
                name + " holds",
                !handler.saw && f.hasPendingAsync(),
                "saw=" + handler.saw + " pending=" + f.pendingAsyncCount());
          }
        }
      }
    }
  }

  private static void competingAndDeath() {
    for (int n = 1; n <= 30; n++) {
      Scheduler sched = new Scheduler(1);
      Fiber f = registeredForDispatcher(sched);
      AsyncHarness h = f.asyncHarness;
      f.mask = Abi.UNMASKED;
      f.pushInfo(Stop.frame(0, 0));
      TakesException handler = new TakesException();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "h", 0, 0, 0, 0);
      CatchFrame.push(f, handler.self, Abi.UNMASKED);
      for (int i = 0; i < n; i++) {
        h.throwTo(f, new HsException(HsException.USER, "r" + i), "c" + i);
      }
      f.next = new Looper("block").self;
      Dispatcher.run(f);
      // First delivery pops one; remaining stay queued (or death).
      int remaining = f.pendingAsyncCount();
      check(
          "compete n=" + n + " one delivery",
          handler.saw && remaining == n - 1,
          "remaining=" + remaining + " events=" + h.events().size());
    }
    for (int n = 1; n <= 15; n++) {
      Scheduler sched = new Scheduler(1);
      Fiber f = registeredForDispatcher(sched);
      AsyncHarness h = f.asyncHarness;
      for (int i = 0; i < n; i++) {
        h.throwTo(f, new HsException(HsException.USER, null), "d");
      }
      h.noteDeath(f);
      if (AsyncHarness.isFastRuntime()) {
        // Fast runtime skips the event string by design (no allocation, see
        // noteDeath); the death still observes the same pending count, so
        // assert the semantic content plus the designed empty event log.
        check(
            "death n=" + n + " pending recorded",
            h.events().isEmpty() && f.pendingAsyncCount() == n,
            "events=" + h.events() + " pending=" + f.pendingAsyncCount());
      } else {
        check(
            "death n=" + n + " pending recorded",
            h.events().get(h.events().size() - 1).contains("pending=" + n),
            h.events().toString());
      }
    }
    // Mask restore frame preserves prior mask across async unwind.
    for (int prior = 0; prior <= 2; prior++) {
      for (int current = 0; current <= 2; current++) {
        Scheduler sched = new Scheduler(1);
        Fiber f = registeredForDispatcher(sched);
        AsyncHarness h = f.asyncHarness;
        f.mask = current;
        f.pushInfo(Stop.frame(0, 0));
        TakesException handler = new TakesException();
        handler.self = Info.block(handler, 0, Abi.FUNCTION, "h", 0, 0, 0, 0);
        CatchFrame.push(f, handler.self, prior);
        MaskFrame.push(f, prior);
        f.mask = current;
        h.throwTo(f, new HsException(HsException.USER, null), "mask-restore");
        // Force unmasked delivery by clearing to unmasked for the poll only when current==0
        if (current != Abi.UNMASKED) {
          f.mask = Abi.UNMASKED;
        }
        f.next = new Looper("block").self;
        Dispatcher.run(f);
        // DONE-handler mask: the handler runs under the T23513 entry rule
        // (the applied prior, lifted to interruptible when unmasked); DONE
        // never returns through the pushed restore, so the entry mask is
        // what remains. (A RETURNing handler restores to prior; covered by
        // R5CorrAsyncMaskCheck.)
        int expectHandler = prior == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : prior;
        check(
            "mask-restore prior=" + prior + " current=" + current,
            handler.saw && f.mask == expectHandler,
            "mask=" + f.mask + " saw=" + handler.saw);
      }
    }
  }

  private static void updateApStack() {
    for (int i = 0; i < 20; i++) {
      Scheduler sched = new Scheduler(1);
      Fiber f = registeredForDispatcher(sched);
      AsyncHarness h = f.asyncHarness;
      f.mask = Abi.UNMASKED;
      EffectBody body = new EffectBody();
      Thunk thunk = new Thunk(Info.thunk(body, 0, "eff"));
      if (!thunk.tryClaimForTest()) {
        check("apstack claim " + i, false, "claim failed");
        continue;
      }
      thunk.installUpdateFrameForTest(f);
      f.pushInfo(Stop.frame(0, 0));
      // Stack: stop, update. Enqueue and force delivery via raise path.
      TakesException handler = new TakesException();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "h", 0, 0, 0, 0);
      // Rebuild with catch under update: push catch then claim/update again.
      Fiber g = registeredForDispatcher(sched);
      g.asyncHarness = h;
      g.mask = Abi.UNMASKED;
      g.pushInfo(Stop.frame(0, 0));
      CatchFrame.push(g, handler.self, Abi.UNMASKED);
      Thunk t2 = new Thunk(Info.thunk(body, 0, "eff2"));
      t2.tryClaimForTest();
      t2.installUpdateFrameForTest(g);
      h.throwTo(g, new HsException(HsException.USER, null), "upd");
      g.next = new Looper("block").self;
      int st = Dispatcher.run(g);
      boolean ap =
          t2.stateAcquire() == Thunk.INDIRECTION && t2.payload() instanceof ApStack;
      check(
          "async update packages ApStack #" + i,
          ap && handler.saw && st == Abi.DONE && body.effects == 0,
          "state=" + t2.stateAcquire() + " payload=" + t2.payload() + " effects=" + body.effects);
    }
  }

  private static void nonAllocatingPoll() {
    for (int fuel = 1; fuel <= 16; fuel++) {
      Scheduler sched = new Scheduler(1);
      Fiber f = registeredForDispatcher(sched);
      f.fuel = fuel;
      AsyncHarness h = f.asyncHarness;
      f.mask = Abi.UNMASKED;
      f.pushInfo(Stop.frame(0, 0));
      TakesException handler = new TakesException();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "h", 0, 0, 0, 0);
      CatchFrame.push(f, handler.self, Abi.UNMASKED);
      h.throwTo(f, new HsException(HsException.USER, null), "poll");
      f.next = new YieldOnce().self;
      int st = Dispatcher.run(f);
      check(
          "non-alloc yield delivers fuel=" + fuel,
          handler.saw && st == Abi.DONE,
          "status=" + st + " saw=" + handler.saw);
    }
  }

  private static void forbiddenJavaInterruptNotUsed() {
    // Runtime delivery must not consult Thread.interrupted().
    check(
        "Thread.interrupted stays false across delivery",
        !Thread.interrupted(),
        "interrupted was set");
    Scheduler sched = new Scheduler(1);
    Fiber f = registeredForDispatcher(sched);
    AsyncHarness h = f.asyncHarness;
    f.mask = Abi.UNMASKED;
    f.pushInfo(Stop.frame(0, 0));
    TakesException handler = new TakesException();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "h", 0, 0, 0, 0);
    CatchFrame.push(f, handler.self, Abi.UNMASKED);
    h.throwTo(f, new HsException(HsException.USER, null), "no-java");
    f.next = new Looper("block").self;
    Dispatcher.run(f);
    check("delivery without Thread.interrupt", handler.saw && !Thread.interrupted(), "interrupted");
  }

  /**
   * RF-1 style: {@link Scheduler#newFiber} then dequeue. {@code yieldToScheduler}
   * is cleared so this Goal 0008 corpus still drives {@link Dispatcher#run}
   * (including yield-site delivery) without a scheduler bounce.
   */
  private static Fiber registeredForDispatcher(Scheduler s) {
    Fiber f = MVarCheck.newUnqueued(s, 0);
    f.yieldToScheduler = false;
    return f;
  }

  private static final class TakesException extends Code {
    Info self;
    boolean saw;

    @Override
    public int run(int label, Fiber f) {
      // USER catch# delivers payload(), not the HsException wrapper.
      saw = !(f.r[0] instanceof HsException);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Returns CONTINUE once then YIELD or DONE depending on mode. */
  private static final class Looper extends Code {
    private final String site;
    private final Info self;
    private boolean once;

    Looper(String site) {
      this.site = site;
      this.self = Info.block(this, 0, Abi.FUNCTION, "loop", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (!once) {
        once = true;
        f.next = self;
        if ("yield".equals(site)) {
          return Abi.YIELD;
        }
        if ("block-wait".equals(site)) {
          return Abi.BLOCK;
        }
        return Abi.CONTINUE;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class YieldOnce extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "y", 0, 0, 0, 0);
    private boolean once;

    @Override
    public int run(int label, Fiber f) {
      if (!once) {
        once = true;
        f.next = self;
        return Abi.YIELD;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EffectBody extends Code {
    int effects;

    @Override
    public int run(int label, Fiber f) {
      effects++;
      f.r[0] = Integer.valueOf(1);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return Info.thunk(this, 0, "eff");
    }
  }

  /** TT-5b: interruptible stand-in for the former {@code new Object()} blocked fixture. */
  private static final class MatrixStubBlocker implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.REMOVED;
    }
  }
}
