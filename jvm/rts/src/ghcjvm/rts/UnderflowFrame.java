// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * UNDERFLOW frame linking stack segments (Goal 0007). The reference under
 * the Info is a {@link Fiber.SavedSegment}. {@link Fiber#reserve} spills into
 * a new segment when the current one is full; return and unwind restore it.
 */
public final class UnderflowFrame extends Code {
  private UnderflowFrame() {}

  private static final UnderflowFrame CODE = new UnderflowFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<underflow>", 0, 0, 0, 1);

  public static Info frame() {
    return FRAME;
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR();
    Object raw = f.popR();
    if (!(raw instanceof Fiber.SavedSegment prev)) {
      return f.fault("UNDERFLOW without a SavedSegment");
    }
    f.restoreSegment(prev);
    return Abi.RETURN;
  }

  @Override
  public int unwind(Fiber f) {
    f.popR();
    Object raw = f.popR();
    if (raw instanceof Fiber.SavedSegment prev) {
      f.restoreSegment(prev);
    }
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
