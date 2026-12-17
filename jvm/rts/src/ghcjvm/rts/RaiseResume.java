// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Synchronous-raise resume frame for completions that raise at the
 * wait point (Goal 0024 fd-wait row: mid-wait bad-fd invalidation).
 *
 * <p>Unlike {@link ContinueResume} (which returns {@link Abi#RETURN}
 * into the caller's frame and never inspects {@code raised}), this
 * frame returns {@link Abi#RAISE}: the dispatcher unwinds
 * synchronously through the explicit Haskell stack using the
 * already-armed {@code raised} exception. It is NOT async delivery
 * ({@code deliveringAsync} stays false), so masks are correctly
 * ignored — the raise is the synchronous outcome of the primop,
 * matching the native inline path ({@link Fiber#raise}). The return
 * frame pushed before the park is untouched, preserving live and
 * unwind state. Owners install {@link #frame()} into {@link
 * Fiber#next} before requeueing a raising completion.
 */
public final class RaiseResume extends Code implements ResumePoint {
  private static final RaiseResume CODE = new RaiseResume();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<raise-resume>", 0, 1, 0, 0);

  private RaiseResume() {}

  /** Shared raise-resume frame; install into {@link Fiber#next} before requeue. */
  public static Info frame() {
    return FRAME;
  }

  /** True when {@code info} is the raise-resume frame. */
  public static boolean isRaiseResume(Info info) {
    return info == FRAME;
  }

  @Override
  public Info info() {
    return FRAME;
  }

  @Override
  public int run(int label, Fiber f) {
    // f.raised is armed; RAISE unwinds synchronously (Dispatcher RAISE
    // arm with deliveringAsync false). Unraised resume here is a bug.
    if (f == null) {
      throw new NullPointerException("raise-resume without a fiber");
    }
    // W310: the sole stage is label 0. Any other label is a corrupt stage:
    // fail closed instead of reporting RAISE into the dispatcher, which
    // would unwind the explicit stack past a frame that never armed the
    // raise (INV-STACK-002; the ContinueResume sibling precedent).
    if (label != 0) {
      return failBadLabel(f, label);
    }
    if (f.raised == null) {
      return failUnarmed(f);
    }
    if (f.deliveringAsync) {
      // Fail closed: the scheduler arms skipAsyncPoll precisely so a
      // committed sync raise never resumes mid-async-delivery. Routing
      // here would hand the sync raise to AsyncUnwind (delivery
      // accounting corrupted, sync raise consumed as async).
      return failAsyncDelivery(f);
    }
    return Abi.RAISE;
  }

  /** Cold bad-label refusal; outlined so the hot entry stays string-free. */
  private static int failBadLabel(Fiber f, int label) {
    return f.fault("raise-resume invalid stage label " + label);
  }

  /**
   * Cold unraised-resume refusal (byte-identical diagnostic). Outlined so
   * the hot {@link #run} entry carries no error-string materialization.
   */
  private static int failUnarmed(Fiber f) {
    return f.fault("raise-resume without an armed raise");
  }

  /**
   * Cold async-delivery refusal (byte-identical diagnostic). Outlined so
   * the hot {@link #run} entry carries no error-string materialization.
   */
  private static int failAsyncDelivery(Fiber f) {
    return f.fault("raise-resume entered during async delivery");
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
