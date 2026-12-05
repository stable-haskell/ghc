// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * An explicit rooted continuation of a suspended {@link CompactCopySession}.
 *
 * <p>The resume strongly references its session, and the session strongly
 * references everything needed to continue (storage, work deque, value
 * stack, memo, staged holders): the continuation is rooted by construction,
 * and no Java locals or frames carry copy state across {@link #resume}
 * calls. Resuming never re-enters the scheduler or dispatcher; it only
 * advances the session's explicit deque.
 */
public final class CompactCopyResume {
  private final CompactCopySession session;

  CompactCopyResume(CompactCopySession session) {
    if (session == null) {
      throw faultNullSession();
    }
    this.session = session;
  }

  /**
   * Cold constructor refusal (See Note [B3 Compact-Frame Hot-Path Budget] in
   * {@link AnnotateStackFrame}): the exception construction lives out of line
   * so the resume packaging keeps one null check and no allocation on the
   * hot path.
   */
  private static NullPointerException faultNullSession() {
    return new NullPointerException("CompactCopyResume session");
  }

  /**
   * Advance the suspended session by at most {@code maxSteps} steps.
   *
   * @return the next suspension, or null when the session is terminal
   *     (inspect {@link CompactCopySession#isFault},
   *     {@link CompactCopySession#faultMessage}, and
   *     {@link CompactCopySession#result})
   */
  public CompactCopyResume resume(int maxSteps) {
    return session.advance(maxSteps);
  }

  /** The suspended session this continuation resumes. */
  public CompactCopySession session() {
    return session;
  }
}
