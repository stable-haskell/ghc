// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.util.ArrayList;
import java.util.List;

/** Focused dispatcher and one-attempt tests for {@link NandResume}. */
public final class NandResumeCheck {
  private NandResumeCheck() {}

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

  private static final class Completion extends Code {
    private static final int LABEL = 0;
    private final Info info = Info.block(
        this, LABEL, Abi.RETURN_POINT, "<nand-check-completion>", 1, 0, 0, 0);
    long observed;
    int calls;

    @Override
    public int run(int label, Fiber fiber) {
      calls++;
      fiber.popR(); // This return point consumes its own Info exactly once.
      observed = fiber.w[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      if (label != LABEL) {
        throw new IllegalArgumentException("completion label " + label);
      }
      return info;
    }
  }

  private static final class Start extends Code {
    private static final int LABEL = 0;
    private final Info info = Info.block(
        this, LABEL, Abi.FUNCTION, "<nand-check-start>", 0, 0, 0, 0);
    private final Object carrier;
    private final long operand;
    private final long index;
    private final Info completion;
    private final boolean array;

    Start(Object carrier, long operand, long index, Info completion, boolean array) {
      this.carrier = carrier;
      this.operand = operand;
      this.index = index;
      this.completion = completion;
      this.array = array;
    }

    @Override
    public int run(int label, Fiber fiber) {
      if (label != LABEL) {
        return fiber.fault("nand check start label " + label);
      }
      fiber.popR(); // Replace newRoot's test Stop(0W,1R) with the word result Stop.
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.pushInfo(completion);
      fiber.r[0] = carrier;
      fiber.w[0] = operand;
      fiber.w[1] = index;
      fiber.w[2] = 0L; // The contract's permitted initial witness guess.
      fiber.next = array ? NandResume.arrayFrame() : NandResume.addrFrame();
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      if (label != LABEL) {
        throw new IllegalArgumentException("start label " + label);
      }
      return info;
    }
  }

  private static void schedulerArrayRetry() {
    ByteArray array = ByteArrayOps.newByteArray(8);
    long firstValue = 0x1020304050607080L;
    long secondValue = 0x8877665544332211L;
    long operand = 0x0F0F0F0F0F0F0F0FL;
    ByteArrayOps.atomicWriteWord(array, 0, firstValue);

    Completion completion = new Completion();
    Start start = new Start(array, operand, 0, completion.info(0), true);
    Scheduler scheduler = new Scheduler(1);
    try {
      Fiber fiber = scheduler.newRoot(0, 100, 64, true, start.info(0), false);
      check("array resume descriptors", NandResume.arrayFrame().kind == Abi.RETURN_POINT
          && NandResume.arrayFrame().wordArgs == 3 && NandResume.arrayFrame().refArgs == 1
          && NandResume.arrayFrame().wordSlots == 0 && NandResume.arrayFrame().refSlots == 0,
          NandResume.arrayFrame().toString());

      int initialWords = fiber.stackDepthWords();
      int initialRefs = fiber.stackDepthRefs();
      check("array first dispatch scheduled", scheduler.stepCapability(0), "no dispatch");
      check("array first loss yields once", scheduler.rootDispatchStatus(fiber) == Abi.YIELD
          && fiber.yields == 1, "status=" + scheduler.rootDispatchStatus(fiber)
              + " yields=" + fiber.yields);
      check("array loss retains retry state", fiber.next == NandResume.arrayFrame()
          && fiber.readHandoffRef(0) == array && fiber.readHandoffWord(0) == operand
          && fiber.readHandoffWord(1) == 0 && fiber.readHandoffWord(2) == firstValue
          && fiber.liveExtentViolation(fiber.next) == null,
          "next=" + fiber.next + " witness=" + fiber.readHandoffWord(2));
      check("array loss did not mutate", ByteArrayOps.atomicReadWord(array, 0) == firstValue,
          "value changed");
      check("array retry adds no frames", fiber.stackDepthWords() == initialWords
          && fiber.stackDepthRefs() == initialRefs + 1,
          fiber.stackDepthWords() + "W/" + fiber.stackDepthRefs() + "R");

      ByteArrayOps.atomicWriteWord(array, 0, secondValue);
      check("array second dispatch scheduled", scheduler.stepCapability(0), "no dispatch");
      check("array second loss uses new witness", scheduler.rootDispatchStatus(fiber) == Abi.YIELD
          && fiber.readHandoffWord(2) == secondValue && fiber.yields == 2,
          "status=" + scheduler.rootDispatchStatus(fiber) + " witness=" + fiber.readHandoffWord(2));
      check("array second retry adds no frames", fiber.stackDepthWords() == initialWords
          && fiber.stackDepthRefs() == initialRefs + 1,
          fiber.stackDepthWords() + "W/" + fiber.stackDepthRefs() + "R");

      check("array success dispatch scheduled", scheduler.stepCapability(0), "no dispatch");
      long wanted = ~(secondValue & operand);
      check("array success completes once", scheduler.rootDispatchStatus(fiber) == Abi.DONE
          && fiber.state == FiberState.DONE && completion.calls == 1
          && completion.observed == secondValue,
          "status=" + scheduler.rootDispatchStatus(fiber) + " calls=" + completion.calls
              + " old=" + completion.observed);
      check("array success stores NAND", ByteArrayOps.atomicReadWord(array, 0) == wanted,
          "want=" + wanted + " got=" + ByteArrayOps.atomicReadWord(array, 0));
      check("array success clears carrier", fiber.readHandoffRef(0) == null,
          "carrier remained in result bank");
      check("array caller frame popped once", fiber.stackDepthWords() == 0
          && fiber.stackDepthRefs() == 0,
          fiber.stackDepthWords() + "W/" + fiber.stackDepthRefs() + "R");
    } finally {
      scheduler.shutdown();
    }
  }

  private static void addressRetryAndFastSuccess() {
    try (NativeSegment segment = new NativeSegment(16)) {
      Addr addr = segment.addr(0);
      long initial = 0x123456789ABCDEF0L;
      long changed = 0xFEDCBA9876543210L;
      long operand = 0x00FF00FF00FF00FFL;
      segment.segment().set(ValueLayout.JAVA_LONG, 0, initial);

      Fiber fiber = new Fiber(100, 64, true);
      fiber.next = NandResume.addrFrame();
      fiber.r[0] = addr;
      fiber.r[1] = new Object(); // Stale result slot must not cross the retry safe point.
      fiber.w[0] = operand;
      fiber.w[1] = 0;
      fiber.w[2] = 0;
      int words = fiber.stackDepthWords();
      int refs = fiber.stackDepthRefs();
      int miss = NandResume.addrFrame().code.run(NandResume.addrFrame().label, fiber);
      check("addr first loss yields", miss == Abi.YIELD && fiber.w[2] == initial,
          "status=" + miss + " witness=" + fiber.w[2]);
      check("addr loss keeps carrier and clears stale refs", fiber.r[0] == addr
          && fiber.r[1] == null && fiber.liveExtentViolation(fiber.next) == null,
          "carrier=" + fiber.r[0] + " stale=" + fiber.r[1]);
      check("addr loss leaves storage and stack", addr.atomicReadWord() == initial
          && fiber.stackDepthWords() == words && fiber.stackDepthRefs() == refs,
          "storage or frame changed");

      addr.atomicWriteWord(changed);
      int secondMiss = NandResume.addrFrame().code.run(NandResume.addrFrame().label, fiber);
      check("addr second loss reseeds actual witness", secondMiss == Abi.YIELD
          && fiber.w[2] == changed && addr.atomicReadWord() == changed,
          "status=" + secondMiss + " witness=" + fiber.w[2]);
      int success = NandResume.addrFrame().code.run(NandResume.addrFrame().label, fiber);
      long wanted = ~(changed & operand);
      check("addr resumed CAS succeeds without replay", success == Abi.RETURN
          && fiber.w[0] == changed && addr.atomicReadWord() == wanted,
          "status=" + success + " old=" + fiber.w[0] + " new=" + addr.atomicReadWord());
      check("addr success clears all refs", fiber.r[0] == null && fiber.r[1] == null,
          "reference bank not clear");
    }

    try (NativeSegment segment = new NativeSegment(8)) {
      Addr addr = segment.addr(0);
      Fiber fiber = new Fiber(100, 64, true);
      fiber.next = NandResume.addrFrame();
      fiber.r[0] = addr;
      fiber.w[0] = 0x55L;
      fiber.w[2] = 0L;
      segment.segment().set(ValueLayout.JAVA_LONG, 0, 0L);
      int status = NandResume.addrFrame().code.run(NandResume.addrFrame().label, fiber);
      check("addr first-attempt success returns old zero", status == Abi.RETURN
          && fiber.w[0] == 0L && addr.atomicReadWord() == ~0L,
          "status=" + status + " old=" + fiber.w[0]);
    }
  }

  public static void main(String[] args) {
    schedulerArrayRetry();
    addressRetryAndFastSuccess();
    check("addr frame descriptors", NandResume.addrFrame().kind == Abi.RETURN_POINT
        && NandResume.addrFrame().wordArgs == 3 && NandResume.addrFrame().refArgs == 1,
        NandResume.addrFrame().toString());
    try {
      NandResume.addrFrame().code.info(2);
      check("invalid resume label refused", false, "label accepted");
    } catch (IllegalArgumentException expected) {
      check("invalid resume label refused", true, "");
    }
    System.out.println("NandResumeCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
