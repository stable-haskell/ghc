// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * UNDERFLOW frame. The reference under the Info is the previous chunk link.
 * Segment allocation is not yet performed by {@link Fiber}; this frame is
 * the shape the linker will push when a chunk fills.
 */
public final class UnderflowFrame extends Code {
  private UnderflowFrame() {}

  private static final UnderflowFrame CODE = new UnderflowFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<underflow>", 0, 0, 0, 1);

  public static Info frame() {
    return FRAME;
  }

  public static void push(Fiber f, Object previousChunk) {
    if (!f.reserve(0, 2)) {
      throw new IllegalStateException(f.faultMessage());
    }
    f.pushR(previousChunk);
    f.pushInfo(FRAME);
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR();
    f.popR();
    return Abi.RETURN;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
