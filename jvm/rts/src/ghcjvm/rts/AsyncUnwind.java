// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Asynchronous RAISE walk (Goal 0008 raiseAsync).
 *
 * <p>Frames above each {@code <update>} are packaged into an {@link ApStack}
 * and published as the thunk's indirection so the body is not replayed.
 * Catch and mask frames behave as in the synchronous walk.
 */
public final class AsyncUnwind {
  private AsyncUnwind() {}

  public static int run(Fiber f) {
    List<ApStack.FrameSnap> accum = new ArrayList<>();
    while (f.stackDepthRefs() > 0) {
      Info top = f.peekTopInfo();
      if (top == null || top.code == null) {
        return f.fault("async unwind: non-Info stack top");
      }
      if (top == CatchFrame.frame()) {
        return top.code.unwind(f);
      }
      if (top == MaskFrame.frame()) {
        int st = top.code.unwind(f);
        if (st != Abi.RAISE) {
          return st;
        }
        continue;
      }
      if (top == ThunkUpdate.frame()) {
        f.popR(); // Info
        Object raw = f.popR();
        if (raw instanceof Thunk thunk) {
          ApStack ap = new ApStack(new ArrayList<>(accum));
          thunk.publishApStack(ap);
          accum.clear();
        }
        continue;
      }
      if (top == UnderflowFrame.frame()) {
        int st = top.code.unwind(f);
        if (st != Abi.RAISE) {
          return st;
        }
        continue;
      }
      accum.add(f.snapAndPop(top));
    }
    f.deliveringAsync = false;
    return f.uncaught();
  }
}
