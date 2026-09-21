// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

public final class Probe2 {
  public static void main(String[] a) {
    apStackTwoWaiters();
    revertTokenDead();
  }

  private static Info thunkInfo(String n) {
    Code c = new Code() {
      public int run(int label, Fiber f) { f.r[0] = "V"; return Abi.RETURN; }
      public Info info(int label) { return null; }
    };
    return Info.block(c, 0, Abi.THUNK, n, 0, 0, 0, 0);
  }

  /** RC-6 x RC-1: publishApStack readies N waiters; all enter the same one-shot ApStack. */
  private static void apStackTwoWaiters() {
    Thunk th = new Thunk(thunkInfo("<ap>"));
    Scheduler s = new Scheduler(1);
    Fiber o = s.newFiber(0);
    Fiber w1 = s.newFiber(0);
    Fiber w2 = s.newFiber(0);
    th.enter(o);
    int s1 = th.enter(w1);
    int s2 = th.enter(w2);
    th.publishApStack(new ApStack(new ArrayList<>()));
    // both waiters now re-enter (r[0] == thunk)
    int e1 = th.enter(w1);
    int r1 = e1 == Abi.CONTINUE ? w1.next.code.run(0, w1) : -99;
    int e2 = th.enter(w2);
    int r2 = e2 == Abi.CONTINUE ? w2.next.code.run(0, w2) : -99;
    System.out.println("PROBE apstack-two-waiters park=" + s1 + "," + s2
        + " enter=" + e1 + "," + e2
        + " run=" + r1 + "," + r2 + " (FAULT=" + Abi.FAULT + ")"
        + " fault1=" + w1.faultMessage() + " fault2=" + w2.faultMessage());
  }

  /** RC-7: the production caller of revertBlackhole passes no token. */
  private static void revertTokenDead() {
    Thunk th = new Thunk(thunkInfo("<rev>"));
    Fiber owner = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Fiber other = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    th.enter(owner);                 // owner claims
    // Another fiber unwinds an UPDATE frame naming this thunk (sync raise path).
    other.reserve(0, 2);
    other.pushR(th);
    other.pushInfo(ThunkUpdate.frame());
    other.raised = new HsException(HsException.USER, "boom");
    int st = ThunkUpdate.frame().code.unwind(other);
    System.out.println("PROBE revert-token st=" + st
        + " stateAfter=" + th.stateAcquire()
        + " (BLACKHOLE=" + Thunk.BLACKHOLE + " UNEVALUATED=" + Thunk.UNEVALUATED + ")"
        + " -> a non-owner unwind stole the owner's black hole: "
        + (th.stateAcquire() == Thunk.UNEVALUATED));
  }
}
