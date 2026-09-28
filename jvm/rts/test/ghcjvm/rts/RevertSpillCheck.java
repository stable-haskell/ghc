// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W1.7-R3 mutant kill {@code top-segment-only-revert}: owner-death revert
 * must walk every spilled stack segment, not just the top one.
 *
 * <p>Builds a fiber whose explicit stack spilled (700 UPDATE frames over
 * {@link Abi#INITIAL_STACK} slots), reverts, and requires every updatee to
 * be {@link Thunk#UNEVALUATED}. Green on the tip; red with the single-line
 * scratch mutant ({@code seg < 1024} to {@code seg < 1} in
 * {@code Fiber.revertOwnedBlackholes}), which leaves the spilled segment's
 * thunks black-holed.
 */
public final class RevertSpillCheck {
  private RevertSpillCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static final int THUNKS = 700;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 100000, false);
    f.disableLimitForTest();
    List<Thunk> owned = new ArrayList<>(THUNKS);
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    Con value = Con.make(ci, new long[] {7}, new Object[0]);
    for (int i = 0; i < THUNKS; i++) {
      Thunk t = new Thunk(new ConstBody(value).entry());
      if (!t.tryClaimForTest()) {
        check("revert-spill: claim " + i, false, "claim failed");
        return;
      }
      t.installUpdateFrameForTest(f);
      owned.add(t);
    }
    // 2 slots per UPDATE frame plus the single spill link (SavedSegment +
    // UnderflowFrame) once the first segment fills past INITIAL_STACK.
    check("revert-spill: depth proves spill range",
        f.stackDepthRefs() == 2 * THUNKS + 2 && f.stackDepthRefs() > Abi.INITIAL_STACK,
        "depth=" + f.stackDepthRefs() + " initial=" + Abi.INITIAL_STACK);
    f.revertOwnedBlackholes();
    int stillBlack = 0;
    for (Thunk t : owned) {
      if (t.stateAcquire() != Thunk.UNEVALUATED) {
        stillBlack++;
      }
    }
    check("revert-spill: every segment reverted",
        stillBlack == 0,
        "stillBlackhole=" + stillBlack + " of " + THUNKS);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("revert-spill-cases " + passed);
  }

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "const-thunk");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
