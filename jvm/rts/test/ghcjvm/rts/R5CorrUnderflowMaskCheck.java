// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Underflow-&gt;Mask live-extent receiver traversal (Goal 0028 R5).
 *
 * <p>Adapted from the focused JVM reproducer {@code RootUnderflowMaskProbe}:
 * a saved segment filled to a transparent mask on top, a reserve spill to a
 * fresh canonical underflow link, and a producer returning one valid
 * reference. The checking live extent must resolve the underflow through the
 * saved mask to the opaque frame below (never stop at the mask's empty
 * extent), in both single and nested alternating chains, while still
 * rejecting a stale upper lane.
 */
public final class R5CorrUnderflowMaskCheck {
  private R5CorrUnderflowMaskCheck() {}
  private static int checks;
  private static int failures;

  public static void main(String[] args) {
    singleUnderflowMask();
    nestedUnderflowMask();
    staleUpperLaneRejected();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("R5CorrUnderflowMaskCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean condition) {
    checks++;
    if (!condition) {
      failures++;
      System.err.println("FAIL " + name);
    } else {
      System.out.println("PASS " + name);
    }
  }

  private static void reserve(Fiber f, int words, int refs) {
    if (!f.reserve(words, refs)) {
      throw new AssertionError("setup reserve " + f.faultMessage());
    }
  }

  /** Saved segment filled to a transparent mask on top, then spilled. */
  private static Fiber spilledMaskFiber() {
    Fiber f = new Fiber(10000, 4096, true);
    reserve(f, 0, 1);
    f.pushInfo(Stop.frame(0, 1));
    Forward forward = new Forward();
    for (int i = 0; i < Abi.INITIAL_STACK - 2; i++) {
      reserve(f, 0, 1);
      f.pushInfo(forward.entry);
    }
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError(f.faultMessage());
    }
    reserve(f, 0, 1);
    if (f.topInfo() != UnderflowFrame.frame()) {
      throw new AssertionError("no real spill");
    }
    String summary = f.stackSummary();
    if (!summary.contains("<underflow>") || !summary.contains("<mask>")) {
      throw new AssertionError("spill lacks underflow/mask link:\n" + summary);
    }
    return f;
  }

  private static void singleUnderflowMask() {
    Fiber f = spilledMaskFiber();
    Produce producer = new Produce();
    f.next = producer.entry;
    int status = Dispatcher.run(f);
    check("single underflow->mask completes status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE);
    check("single underflow->mask preserves value", f.r[0] == producer.value);
  }

  private static void nestedUnderflowMask() {
    Fiber f = spilledMaskFiber();
    // Chain Underflow->Mask->Underflow->Mask->Forward: a mask directly above
    // the first underflow link, then a second spill saving that segment.
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError(f.faultMessage());
    }
    reserve(f, 0, Abi.INITIAL_STACK - 2);
    if (f.topInfo() != UnderflowFrame.frame()) {
      throw new AssertionError("no second spill");
    }
    Produce producer = new Produce();
    f.next = producer.entry;
    int status = Dispatcher.run(f);
    check("nested underflow->mask completes status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE);
    check("nested underflow->mask preserves value", f.r[0] == producer.value);
  }

  private static void staleUpperLaneRejected() {
    Fiber f = spilledMaskFiber();
    StaleProduce producer = new StaleProduce();
    f.next = producer.entry;
    int status = Dispatcher.run(f);
    String fault = String.valueOf(f.faultMessage());
    check("stale upper lane faults status=" + status + " fault=" + fault, status == Abi.FAULT);
    check("stale upper lane names register 1 fault=" + fault,
        fault.contains("reference register 1 is stale before <underflow>"));
  }

  private static final class Forward extends Code {
    final Info entry = Info.block(this, 0, Abi.RETURN_POINT, "root-forward", 0, 1, 0, 0);
    @Override public int run(int label, Fiber f) {
      f.popR();
      return Abi.RETURN;
    }
    @Override public Info info(int label) {
      return entry;
    }
  }

  private static final class Produce extends Code {
    final Object value = new Object();
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "root-produce", 0, 0, 0, 0);
    @Override public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }
    @Override public Info info(int label) {
      return entry;
    }
  }

  private static final class StaleProduce extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "root-stale-produce", 0, 0, 0, 0);
    @Override public int run(int label, Fiber f) {
      f.r[0] = new Object();
      f.r[1] = new Object();
      return Abi.RETURN;
    }
    @Override public Info info(int label) {
      return entry;
    }
  }
}
