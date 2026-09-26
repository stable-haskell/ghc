// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * CATCH frame (RTS-SEMANTICS §3). Slots under the Info: saved mask (word),
 * handler Info (ref). Unwind installs the handler and restores the mask.
 * A normal return into this frame is a fault.
 */
public final class CatchFrame extends Code {
  private CatchFrame() {}

  private static final CatchFrame CODE = new CatchFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<catch>", 0, 0, 1, 1);

  public static Info frame() {
    return FRAME;
  }

  /** Returns false when reserve fails (raised is set). */
  public static boolean push(Fiber f, Info handler, int savedMask) {
    if (!f.reserve(1, 2)) {
      return false;
    }
    f.pushW(savedMask);
    f.pushR(handler);
    f.pushInfo(FRAME);
    return true;
  }

  @Override
  public int run(int label, Fiber f) {
    return f.fault("RETURN into <catch>");
  }

  @Override
  public int unwind(Fiber f) {
    f.popR();
    // STM retry is not a user exception — propagate past catch# (W1.4).
    if (f.raised != null && HsException.STM_RETRY.equals(f.raised.tag())) {
      f.popR(); // handler
      f.mask = (int) f.popW();
      return Abi.RAISE;
    }
    Info handler = (Info) f.popR();
    f.mask = (int) f.popW();
    f.r[0] = f.raised;
    f.raised = null;
    f.deliveringAsync = false;
    f.skipAsyncPoll = true;
    f.next = handler;
    return Abi.CONTINUE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
