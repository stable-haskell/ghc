// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Suspended computation packaged by asynchronous UPDATE unwind (raiseAsync).
 *
 * <p>Entering an {@code ApStack} restores the captured explicit frames and
 * resumes; it does not re-run the thunk body (noDuplicate / non-replay).
 */
public final class ApStack {
  /** Captured frames, bottom-first (restored in order). */
  private final List<FrameSnap> frames;
  private final Info entry;
  private boolean entered;

  public ApStack(List<FrameSnap> frames) {
    this.frames = List.copyOf(frames);
    this.entry = Info.block(new Enter(), 0, Abi.FUNCTION, "<ap_stack>", 0, 0, 0, 0);
  }

  public Info entry() {
    return entry;
  }

  public int frameCount() {
    return frames.size();
  }

  /** One explicit frame's slots under its Info. */
  public static final class FrameSnap {
    public final Info info;
    public final long[] words;
    public final Object[] refs;

    public FrameSnap(Info info, long[] words, Object[] refs) {
      this.info = info;
      this.words = words.clone();
      this.refs = refs.clone();
    }
  }

  private final class Enter extends Code {
    @Override
    public int run(int label, Fiber f) {
      if (entered) {
        return f.fault("ApStack entered twice");
      }
      entered = true;
      for (FrameSnap snap : frames) {
        if (!f.reserve(snap.words.length, snap.refs.length + 1)) {
          return f.reserveFailed();
        }
        for (long w : snap.words) {
          f.pushW(w);
        }
        for (Object r : snap.refs) {
          f.pushR(r);
        }
        f.pushInfo(snap.info);
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }
}
