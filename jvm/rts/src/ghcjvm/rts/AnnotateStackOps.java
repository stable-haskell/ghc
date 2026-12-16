// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Harness-level push/pop around {@link AnnotateStackFrame} (Goal 0028 writer
 * slice 0028-annotstack, corrected by 0028-annotcorr). Compiled {@code
 * annotateStack#} code never calls here: emission pushes the per-site frame
 * and enters the inner action, and the frame pops itself on the return and
 * unwind paths. These helpers exist for checks and drivers that bracket a
 * Java-side body with an annotation.
 */
public final class AnnotateStackOps {
  private AnnotateStackOps() {}

  /**
   * Push a void-result annotation frame carrying {@code annotation}. Returns
   * false when reserve fails (raised is set); the caller must not enter an
   * action in that case.
   */
  public static boolean push(Fiber f, Object annotation) {
    return AnnotateStackFrame.push(f, annotation);
  }

  /**
   * Push a {@code words}W/{@code refs}R site annotation frame carrying {@code
   * annotation}. Returns false when reserve fails (raised is set); throws
   * {@link IllegalArgumentException} for out-of-range geometry before
   * touching the stack.
   */
  public static boolean push(Fiber f, Object annotation, int words, int refs) {
    return AnnotateStackFrame.push(f, annotation, words, refs);
  }

  /**
   * Pop the top annotation frame and return its payload. Accepts the void
   * descriptor and every per-site descriptor. Throws {@link
   * IllegalStateException} when the stack is empty or the top frame is not an
   * annotation frame; the stack is untouched in that case.
   */
  public static Object pop(Fiber f) {
    // A well-formed annotation frame occupies TWO reference slots
    // (payload + Info); a one-slot stack is corrupt even when its top
    // word happens to read as an annotation Info, and must be refused
    // untouched rather than half-popped.
    if (f.stackDepthRefs() < 2 || !AnnotateStackFrame.isFrame(f.topInfo())) {
      throw new IllegalStateException("annotateStack# pop without an annotation frame on top");
    }
    f.popR(); // Info
    return f.popR(); // annotation
  }

  /**
   * B3 cold arm of {@link #withAnnotation(Fiber, Object, int, int, Body)}: the
   * push-failed refusal (see Note [B3 Cold-Path Outlining for C2/Graal] in
   * {@link Apply}). Never returns normally; the message is byte-identical to
   * the inline throw it replaces.
   */
  private static IllegalStateException pushFailed(Fiber f) {
    return new IllegalStateException(
        "annotateStack# push failed: ".concat(String.valueOf(f.faultMessage())));
  }

  /** A Java-side body bracketed by an annotation frame. */
  @FunctionalInterface
  public interface Body<T> {
    T run() throws Exception;
  }

  /**
   * Push a void-result {@code annotation}, run {@code body}, and pop the frame
   * in a {@code finally}: the pop happens on normal return and when {@code
   * body} throws. Throws {@link IllegalStateException} when the push fails
   * (raised carries the stack-overflow exception) or when {@code body} leaves
   * a different frame on top. {@code body} must not pop the annotation frame
   * itself.
   */
  public static <T> T withAnnotation(Fiber f, Object annotation, Body<T> body) throws Exception {
    return withAnnotation(f, annotation, 0, 0, body);
  }

  /**
   * Push a {@code words}W/{@code refs}R site {@code annotation}, run {@code
   * body}, and pop the frame in a {@code finally}. Same contract as {@link
   * #withAnnotation(Fiber, Object, Body)} with the site geometry made
   * explicit for bodies that return result registers through the dispatcher.
   */
  public static <T> T withAnnotation(Fiber f, Object annotation, int words, int refs, Body<T> body)
      throws Exception {
    if (!push(f, annotation, words, refs)) {
      throw pushFailed(f);
    }
    // Note [Annotate Bracket No-Mask]: a body that unwinds through this
    // frame (the dispatcher unwind path pops it) and then fails must
    // propagate its OWN failure — the finally must not mask it with a
    // pop refusal for a frame that is already gone. On a clean return
    // the frame must still be on top; anything else is a protocol
    // violation and refuses loudly.
    boolean failed = false;
    try {
      return body.run();
    } catch (RuntimeException | Error bodyFailure) {
      failed = true;
      throw bodyFailure;
    } catch (Exception bodyFailure) {
      failed = true;
      throw bodyFailure;
    } finally {
      if (f.stackDepthRefs() > 0 && AnnotateStackFrame.isFrame(f.topInfo())) {
        pop(f);
      } else if (!failed) {
        throw new IllegalStateException(
            "annotateStack# body unbalanced: annotation frame missing on return");
      }
    }
  }
}
