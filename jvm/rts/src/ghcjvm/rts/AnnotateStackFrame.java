// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * ANNOTATE frame for {@code annotateStack#} (Goal 0028 writer slice
 * 0028-annotstack, corrected by 0028-annotcorr; pinned contract primops row
 * 713, vendor {@code primops.txt.pp AnnotateStackOp}, out_of_line=True):
 * {@code annotateStack# :: b -> (State# s -> (# State# s, a_reppoly #)) ->
 * State# s -> (# State# s, a_reppoly #)} pushes an annotation frame to the
 * stack which can be reported by backtraces.
 *
 * <p>Stack (bottom&rarr;top): annotation closure, Info. Shape mirrors
 * {@link MaskFrame} (transparent push around an inner action, popped on return
 * and on unwind) with {@link ProfileFrame}'s one-reference payload. The frame
 * is result-transparent: {@link #run} pops itself and returns {@link
 * Abi#RETURN} without touching any register, so the inner action's {@code
 * a_reppoly} result (any word/ref mix, lifted or unlifted) passes through
 * exactly.
 *
 * <p>Transparency obliges exact per-site result geometry (0028-annotcorr).
 * {@link Fiber#liveExtentViolation} admits only the reference registers below
 * the about-to-run Info's {@code refArgs}, and the dispatcher checks that rule
 * before every block when checking is on. A 0W/0R descriptor therefore rejects
 * any live result register before {@code <annotate>} runs. Every site must
 * push the descriptor whose {@code wordArgs}/{@code refArgs} equal the site's
 * physical result lanes ({@link #frameFor}, {@link #push(Fiber, Object, int,
 * int)}); the 0W/0R {@link #frame()} is the void-result site only. The
 * descriptors share one {@link Code} singleton ({@link Stop#frame} precedent:
 * the Info on the stack carries the geometry, {@link #run} and {@link #unwind}
 * pop the same 0W/1R slots for every site), so no blanket full-bank extent is
 * ever declared.
 *
 * <p>{@link #unwind} pops the payload and propagates {@link Abi#RAISE}
 * unchanged: the annotation never intercepts, alters, or retains an exception,
 * the mask, or {@code f.raised}.
 *
 * <p>Reporting needs no per-frame glue beyond the exact-type arm:
 * {@link Fiber#stackSummary}, {@link StackDecodeWalk}, and {@link ApStack}
 * suspension treat every site generically (a {@code RETURN_POINT} with
 * 0W/1R slots), while {@link StackDecodeItbl#nativeTypeFor} maps every
 * site descriptor to native {@code ANN_FRAME} (65) by exact frame
 * identity, matching GHC 9.14 {@code GHC.Internal.Stack.Decode}'s
 * dedicated {@code AnnFrame} arm (the annotation closure is the single
 * payload slot, at {@code offsetStgAnnFrameAnn} from the frame start).
 * {@link AsyncUnwind} suspends every site through the generic
 * {@code snapAndPop} path like any unknown transparent frame.
 */
public final class AnnotateStackFrame extends Code {
  private AnnotateStackFrame() {}

  private static final AnnotateStackFrame CODE = new AnnotateStackFrame();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<annotate>", 0, 0, 0, 1);

  /*
   * Note [B3 Compact-Frame Hot-Path Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Frame push/pop/unwind entries, STM retry/catch transitions, and the
   * compact graph copy/storage scans below share one budget discipline:
   * every hot entry keeps zero string concatenation and fits the 325B
   * HotSpot inline budget, while all refusal/diagnostic message builders
   * and rarely-hit geometries live in cold `fault*`/`describe*` helpers.
   * Small per-site result geometries ({@code 0..2}W x {@code 0..2}R) share
   * one precomputed descriptor table instead of allocating a fresh
   * {@link Info} per push; wider sites still allocate exactly like before.
   * No workload, account, or benchmark identity anywhere on these paths
   * (INV-QUAL-006); no new flags or system properties (INV-QUAL-006).
   */
  /** Precomputed descriptors for the small per-site geometries (see the Note above). */
  private static final Info[][] SMALL_FRAMES = smallFrames();

  private static Info[][] smallFrames() {
    Info[][] table = new Info[3][3];
    for (int words = 0; words < 3; words++) {
      for (int refs = 0; refs < 3; refs++) {
        table[words][refs] = words == 0 && refs == 0
            ? FRAME
            : Info.block(CODE, 0, Abi.RETURN_POINT, "<annotate>", words, refs, 0, 1);
      }
    }
    return table;
  }

  /**
   * The void-result site descriptor (0W/0R). Valid only when no result
   * register is live at the return into this frame; every site with a
   * non-empty result must push {@link #frameFor} instead.
   */
  public static Info frame() {
    return FRAME;
  }

  /**
   * The descriptor for a site whose physical result is {@code words}
   * word-lane registers ({@code w[0..words)}) and {@code refs} reference-lane
   * registers ({@code r[0..refs)}). Word/ref counts exclude zero-width
   * positions. The 0W/0R site returns the canonical {@link #frame()}; every
   * other site shares its {@link Code}, kind, name, and 0W/1R slots. Throws
   * {@link IllegalArgumentException} when either count is negative or above
   * {@link Abi#REGISTER_CAPACITY}.
   */
  public static Info frameFor(int words, int refs) {
    checkGeometry(words, refs);
    if (words < 3 && refs < 3) {
      return SMALL_FRAMES[words][refs];
    }
    return Info.block(CODE, 0, Abi.RETURN_POINT, "<annotate>", words, refs, 0, 1);
  }

  /** True for {@link #frame()} and every {@link #frameFor} descriptor. */
  public static boolean isFrame(Info i) {
    return i != null && i.code == CODE;
  }

  /**
   * Push the void-result frame carrying {@code annotation}. Valid only when
   * the inner action returns no result registers; use {@link #push(Fiber,
   * Object, int, int)} otherwise. Returns false when reserve fails (raised is
   * set), like every other frame push.
   */
  public static boolean push(Fiber f, Object annotation) {
    if (!f.reserve(0, 2)) {
      return false;
    }
    f.pushR(annotation);
    f.pushInfo(FRAME);
    return true;
  }

  /**
   * Push the {@code words}W/{@code refs}R site frame carrying {@code
   * annotation}. The caller enters the inner action afterward. Returns false
   * when reserve fails (raised is set); throws {@link
   * IllegalArgumentException} for out-of-range geometry before touching the
   * stack.
   */
  public static boolean push(Fiber f, Object annotation, int words, int refs) {
    checkGeometry(words, refs);
    if (!f.reserve(0, 2)) {
      return false;
    }
    f.pushR(annotation);
    f.pushInfo(frameFor(words, refs));
    return true;
  }

  private static void checkGeometry(int words, int refs) {
    if (words < 0 || refs < 0 || words > Abi.REGISTER_CAPACITY || refs > Abi.REGISTER_CAPACITY) {
      throw faultGeometry(words, refs);
    }
  }

  /**
   * Cold geometry-refusal builder (See Note [B3 Compact-Frame Hot-Path Budget]): the message concatenation lives here so {@link #frameFor} and
   * {@link #push(Fiber, Object, int, int)} pay one range check and no
   * concatenation on the hot path. Diagnostics match the pre-fix entry
   * exactly.
   */
  private static IllegalArgumentException faultGeometry(int words, int refs) {
    return new IllegalArgumentException(
        "annotateStack# result geometry out of range: " + words + "W/" + refs + "R");
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR(); // Info
    f.popR(); // annotation
    // Registers pass through untouched: the a_reppoly result is preserved
    // exactly, whatever its word/ref shape. The live-extent admission for
    // those registers comes from the pushed per-site descriptor, not from
    // this code: run itself declares nothing.
    return Abi.RETURN;
  }

  @Override
  public int unwind(Fiber f) {
    f.popR(); // Info
    f.popR(); // annotation
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
