// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Test-only owned-Scheduler setup for the compiled killThread# leaf. */
public final class KillThreadHaskellBridge {
  private KillThreadHaskellBridge() {}

  private static final class Capture {
    Object ref;
    long word;
    int calls;
    CatchResult caught;
  }

  private static final class CatchResult {
    Object payload;
    int calls;
  }

  private static final class DoneCode extends Code {
    @Override public int run(int label, Fiber fiber) { return Abi.DONE; }
    @Override public Info info(int label) { return DONE; }
  }

  private static final DoneCode DONE_CODE = new DoneCode();
  private static final Info DONE = Info.block(DONE_CODE, 0, Abi.FUNCTION,
      "killthread-test-done", 0, 0, 0, 0);

  private static final class ChildBoot extends Code {
    @Override public int run(int label, Fiber fiber) {
      return Apply.applyVoid(fiber, fiber.r[0]);
    }
    @Override public Info info(int label) { return BOOT; }
  }

  private static final ChildBoot BOOT_CODE = new ChildBoot();
  private static final Info BOOT = Info.blockWithFormal(BOOT_CODE, 0, Abi.FUNCTION,
      "killthread-test-child-boot", 0, 1, 1, 0, 0);

  private static final class CatchResultCode extends Code {
    private final CatchResult result;
    private final Info self;
    CatchResultCode(CatchResult result) {
      this.result = result;
      self = Info.block(this, 0, Abi.FUNCTION, "killthread-test-catch", 0, 1, 0, 0);
    }
    @Override public int run(int label, Fiber fiber) {
      result.payload = fiber.r[0];
      result.calls++;
      return Abi.DONE;
    }
    @Override public Info info(int label) { return self; }
  }

  private static final class CaptureCode extends Code {
    private final Capture capture;
    private final boolean removeCatchOnReturn;
    private final Info self;
    CaptureCode(Capture capture, boolean removeCatchOnReturn) {
      this.capture = capture;
      this.removeCatchOnReturn = removeCatchOnReturn;
      self = Info.block(this, 0, Abi.RETURN_POINT, "killthread-test-result", 1, 1, 0, 0);
    }
    @Override public int run(int label, Fiber fiber) {
      capture.ref = fiber.r[0];
      capture.word = fiber.w[0];
      capture.calls++;
      fiber.popR();
      if (removeCatchOnReturn) {
        // A normal return exits the test catch expression; an async raise
        // instead unwinds this frame and reaches CatchFrame below it.
        fiber.popR(); // CatchFrame Info
        fiber.popR(); // handler Info
        fiber.popW(); // saved mask
      }
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }

  /** Test action entered after the fork PAP has installed the real arguments. */
  private static final class ForwardEntryCode extends Code {
    private final Info entry;
    private final Info self;
    ForwardEntryCode(Info entry) {
      this.entry = entry;
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION,
          "killthread-test-forward-entry", 1, 3, 5, 0, 0);
    }
    @Override public int run(int label, Fiber fiber) {
      // forkConfigured has installed the saturated PAP's REF3/WORD banks.
      // Leave those actual guest arguments untouched as we enter the linked
      // Haskell function; the remaining formal argument is logical VOID.
      fiber.next = entry;
      return Abi.CONTINUE;
    }
    @Override public Info info(int label) { return self; }
  }

  private static final class CaptureBootCode extends Code {
    private final Capture capture;
    private final Info self;
    CaptureBootCode(Capture capture) {
      this.capture = capture;
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION,
          "killthread-test-capture-boot", 0, 1, 1, 0, 0);
    }
    @Override public int run(int label, Fiber fiber) {
      fiber.pushInfo(new CaptureCode(capture, false).info(0));
      return Apply.applyVoid(fiber, fiber.r[0]);
    }
    @Override public Info info(int label) { return self; }
  }

  private static final class TargetGateCode extends Code {
    private final MVar gate;
    private final CatchResult caught;
    private final Info self;
    TargetGateCode(MVar gate, CatchResult caught) {
      this.gate = gate;
      this.caught = caught;
      self = actionInfo(this, "killthread-test-target-gate");
    }
    @Override public int run(int label, Fiber fiber) {
      Info handler = new CatchResultCode(caught).info(0);
      if (!CatchFrame.push(fiber, handler, Abi.UNMASKED)) {
        return fiber.reserveFailed();
      }
      fiber.pushInfo(new GateResumeCode().info(0));
      fiber.mask = Abi.MASKED_UNINTERRUPTIBLE;
      fiber.next = new GateWaitCode(gate).info(0);
      return Abi.CONTINUE;
    }
    @Override public Info info(int label) { return self; }
  }

  private static final class GateWaitCode extends Code {
    private final MVar gate;
    private final Info self;
    GateWaitCode(MVar gate) {
      this.gate = gate;
      self = Info.block(this, 0, Abi.FUNCTION, "killthread-test-gate-wait", 0, 0, 0, 0);
    }
    @Override public int run(int label, Fiber fiber) {
      fiber.next = ContinueResume.frame();
      return gate.take(fiber);
    }
    @Override public Info info(int label) { return self; }
  }

  private static final class GateResumeCode extends Code {
    private final Info self = Info.block(this, 0, Abi.RETURN_POINT,
        "killthread-test-unmask", 0, 0, 0, 0);
    @Override public int run(int label, Fiber fiber) {
      fiber.popR();
      fiber.mask = Abi.UNMASKED;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }

  private static final class GateReleaseCode extends Code {
    private final MVar gate;
    private final Object token;
    private final Info self;
    GateReleaseCode(MVar gate, Object token) {
      this.gate = gate;
      this.token = token;
      self = actionInfo(this, "killthread-test-gate-release");
    }
    @Override public int run(int label, Fiber fiber) {
      fiber.r[1] = token;
      int status = gate.put(fiber);
      return status == Abi.CONTINUE ? Abi.DONE : status;
    }
    @Override public Info info(int label) { return self; }
  }

  private static Info actionInfo(Code code, String name) {
    return Info.blockWithFormal(code, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
  }

  private static Pap action(Code code, String name) {
    return Pap.ofFunction(actionInfo(code, name));
  }

  private static Pap entryAction(Info entry, ThreadId target, Object exception,
      Object live, long value) {
    Info forward = new ForwardEntryCode(entry).info(0);
    Object partial = Pap.ofFunction(forward)
        .applyRef(target);
    partial = ((Pap) partial).applyRef(exception);
    partial = ((Pap) partial).applyRef(live);
    partial = ((Pap) partial).applyWord(value);
    if (!(partial instanceof Pap pap) || pap.arityLeft != 1
        || pap.arrayRefsOrNull().length != 3 || pap.arrayWordsOrNull().length != 1
        || pap.arrayRefsOrNull()[0] != target || pap.arrayRefsOrNull()[1] != exception || pap.arrayRefsOrNull()[2] != live
        || pap.arrayWordsOrNull()[0] != value || pap.argReps().length != 4
        || pap.argReps()[0] != Abi.REP_REF || pap.argReps()[1] != Abi.REP_REF
        || pap.argReps()[2] != Abi.REP_REF || pap.argReps()[3] != Abi.REP_INT) {
      throw new AssertionError("fork sender PAP lost REF3/WORD1 with one logical VOID left");
    }
    return pap;
  }

  private static void seedEntry(Fiber fiber, Info entry, ThreadId target,
      Object exception, Object live, long value, Capture capture, boolean catchSelf) {
    if (catchSelf) {
      Info handler = new CatchResultCode(capture.caught).info(0);
      if (!CatchFrame.push(fiber, handler, Abi.UNMASKED)) {
        throw new AssertionError("could not reserve self catch frame");
      }
    }
    fiber.pushInfo(new CaptureCode(capture, catchSelf).info(0));
    fiber.writeHandoffRef(0, target);
    fiber.writeHandoffRef(1, exception);
    fiber.writeHandoffRef(2, live);
    fiber.writeHandoffWord(0, value);
    fiber.next = entry;
  }

  private static Con value(String name, int tag) {
    Info constructor = Info.constructor(name, tag, new byte[0]);
    return Con.make(constructor, new long[0], new Object[0]);
  }

  private static boolean allDone(Scheduler scheduler) {
    List<Fiber> fibers = scheduler.fibersSnapshot();
    return !fibers.isEmpty() && fibers.stream().allMatch(f -> f.state == FiberState.DONE);
  }

  private static void drive(Scheduler scheduler) {
    for (int round = 0; round < 500; round++) {
      for (int cap = 0; cap < scheduler.caps.size(); cap++) {
        scheduler.stepCapability(cap);
      }
      if (allDone(scheduler)) return;
    }
    throw new AssertionError("killThread# Scheduler fixture exceeded 500 rounds");
  }

  private static void checkNoFaults(Scheduler scheduler) {
    for (Fiber fiber : scheduler.fibersSnapshot()) {
      if (fiber.state != FiberState.DONE || fiber.faultMessage() != null || fiber.raised != null) {
        throw new AssertionError("fiber did not finish cleanly: " + fiber.summary());
      }
    }
  }

  private static void releaseCarriersAndShutdown(Scheduler scheduler, Throwable primary) {
    for (int cap = 0; cap < scheduler.caps.size(); cap++) scheduler.unbindCarrier(cap);
    try {
      scheduler.shutdown();
    } catch (RuntimeException | Error cleanup) {
      if (primary != null) primary.addSuppressed(cleanup);
      else throw cleanup;
    }
  }

  private static List<String> dead(Info entry) {
    Scheduler scheduler = new Scheduler(2);
    Throwable primary = null;
    try {
      Fiber parent = scheduler.newRoot(0, 100_000, 1000, false, DONE, false);
      scheduler.stepCapability(0);
      Fiber target = scheduler.newRoot(0, 100_000, 1000, false, DONE, false);
      scheduler.stepCapability(0);
      ThreadId targetId = ThreadId.forFiber(target);
      Object exception = value("KillProbe", 1);
      Object live = value("LiveRef", 2);
      Capture result = new Capture();
      Fiber sender = scheduler.newRoot(0, 100_000, 1000, false, entry, false);
      seedEntry(sender, entry, targetId, exception, live, 4099, result, false);
      drive(scheduler);
      checkNoFaults(scheduler);
      if (target.threadId != targetId || sender.state != FiberState.DONE
          || result.calls != 1 || result.ref != live || result.word != 4106) {
        throw new AssertionError("dead-target compiled entry result mismatch");
      }
      return List.of("dead.ref=1", "dead.word=" + result.word);
    } catch (RuntimeException | Error failure) {
      primary = failure;
      throw failure;
    } finally {
      releaseCarriersAndShutdown(scheduler, primary);
    }
  }

  private static List<String> self(Info entry, String label, int mask) {
    Scheduler scheduler = new Scheduler(1);
    Throwable primary = null;
    try {
      Object exception = value("KillProbe", 3 + mask);
      Object live = value("LiveRef", 6 + mask);
      Capture result = new Capture();
      CatchResult caught = new CatchResult();
      result.caught = caught;
      Fiber fiber = scheduler.newRoot(0, 100_000, 1000, false, entry, false);
      fiber.mask = mask;
      seedEntry(fiber, entry, ThreadId.forFiber(fiber), exception, live, 41, result, true);
      drive(scheduler);
      checkNoFaults(scheduler);
      int caughtBit = caught.calls == 1 && caught.payload == exception ? 1 : 0;
      int post = result.calls;
      if (caughtBit != 1 || post != 0) {
        throw new AssertionError(label + " did not catch self-kill before continuation");
      }
      return List.of(label + ".caught=" + caughtBit, label + ".post=" + post);
    } catch (RuntimeException | Error failure) {
      primary = failure;
      throw failure;
    } finally {
      releaseCarriersAndShutdown(scheduler, primary);
    }
  }

  private static List<String> blocked(Info entry) {
    Scheduler scheduler = new Scheduler(2);
    Throwable primary = null;
    try {
      Fiber parent = scheduler.newRoot(0, 100_000, 1000, false, DONE, false);
      scheduler.stepCapability(0);
      MVar gate = new MVar();
      CatchResult caught = new CatchResult();
      Fiber target = scheduler.forkConfigured(parent, BOOT,
          action(new TargetGateCode(gate, caught), "killthread-test-target"), 0, false);
      if (!scheduler.stepCapability(0) || target.state != FiberState.BLOCKED
          || target.blockedOn != gate || target.waitToken == null) {
        throw new AssertionError("receiver did not block on the closed gate");
      }

      Object exception = value("KillProbe", 9);
      Object live = value("LiveRef", 10);
      Capture result = new Capture();
      Fiber sender = scheduler.forkConfigured(parent,
          new CaptureBootCode(result).info(0),
          entryAction(entry, ThreadId.forFiber(target), exception, live, -1003), 1, true);
      if (!scheduler.stepCapability(1) || sender.state != FiberState.BLOCKED
          || !(sender.blockedOn instanceof ThrowToBlocker)
          || !Dispatcher.hasResumeNext(sender.next) || result.calls != 0) {
        throw new AssertionError("compiled sender did not park with its explicit continuation");
      }
      int parked = 1;
      int early = result.calls == 0 ? 0 : 1;

      Fiber release = scheduler.forkConfigured(parent, BOOT,
          action(new GateReleaseCode(gate, value("GateToken", 11)), "killthread-test-release"),
          0, false);
      if (!scheduler.stepCapability(0)) {
        throw new AssertionError("gate release action was not scheduled");
      }
      drive(scheduler);
      checkNoFaults(scheduler);
      int caughtBit = caught.calls == 1 && caught.payload == exception ? 1 : 0;
      if (release.state != FiberState.DONE || caughtBit != 1 || result.calls != 1
          || result.ref != live || result.word != -996) {
        throw new AssertionError("delayed compiled killThread# result mismatch");
      }
      return List.of("blocked.sender-parked=" + parked,
          "blocked.early-return=" + early,
          "blocked.ref=1",
          "blocked.word=" + result.word,
          "blocked.caught=" + caughtBit,
          "blocked.post=" + result.calls);
    } catch (RuntimeException | Error failure) {
      primary = failure;
      throw failure;
    } finally {
      releaseCarriersAndShutdown(scheduler, primary);
    }
  }

  /** Run actual linked entry closures; setup and driving use production Scheduler dispatch. */
  public static List<String> run(Info killThreadEntry) {
    List<String> rows = new ArrayList<>(14);
    rows.addAll(dead(killThreadEntry));
    rows.addAll(self(killThreadEntry, "self.unmasked", Abi.UNMASKED));
    rows.addAll(self(killThreadEntry, "self.masked", Abi.MASKED_INTERRUPTIBLE));
    rows.addAll(self(killThreadEntry, "self.uninterruptible", Abi.MASKED_UNINTERRUPTIBLE));
    rows.addAll(blocked(killThreadEntry));
    return List.copyOf(rows);
  }
}
