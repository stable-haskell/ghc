// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;

/**
 * Resume after a blocked {@code retry#} under {@link AtomicallyFrame} (ST4-1).
 *
 * <p>Stack (bottom→top) is still {@code parentTxn}, {@code action},
 * {@link AtomicallyFrame} Info. On wake, install a fresh {@link StmTxn} and
 * re-enter {@code action}; a successful return commits via the frame.
 */
public final class AtomicallyResume extends Code implements ResumePoint {
  private static final AtomicallyResume CODE = new AtomicallyResume();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<atomically-resume>", 0, 0, 0, 0);

  private AtomicallyResume() {}

  public static Info frame() {
    return FRAME;
  }

  public static boolean isAtomicallyResume(Info info) {
    return info == FRAME;
  }

  @Override
  public Info info() {
    return FRAME;
  }

  @Override
  public int run(int label, Fiber f) {
    // Peek through the AtomicallyFrame without dropping it permanently.
    f.popR(); // AtomicallyFrame Info
    Object action = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    f.currentTxn = new StmTxn(new ArrayList<>());
    if (!f.reserve(1, 3)) {
      return f.reserveFailed();
    }
    f.pushR(parent);
    f.pushR(action);
    f.pushInfo(AtomicallyFrame.frame());
    return Stm.enterNullaryAction(f, action);
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
