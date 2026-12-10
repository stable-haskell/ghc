// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Compact-region graph copy entry points (Goal 0028 bounded slice).
 *
 * <p>{@link #copyInto} copies one evaluated ordinary constructor graph into
 * an attached region: sharing (flag bit 0) memoizes repeats and stages
 * cycle backedges as published link holders; without sharing, repeats are
 * recopied and a cycle diverges until {@link #MAX_TOTAL_STEPS} faults
 * naming the cycle. {@link #regionOf} is the pure membership query.
 *
 * <p>Unevaluated components evaluate in place (pinned eval loop) and
 * function closures raise the pinned cannot-compact-functions refusal; see
 * {@link CompactCopySession}.
 *
 * <p>Elision ports the pinned {@code rts/Compact.cmm:271-280} static rule:
 * only a linker static constructor with zero GC-pointer fields (counted
 * via {@link Info#fieldIsClosure} over manifest semantic tags) elides and
 * returns the original; every other value copies, including
 * pointer-bearing statics. Copies keep the SAME canonical {@link Info}.
 * Non-constructor values, legacy descriptors, and unknown lanes refuse
 * loudly with named diagnostics (unevaluated thunks evaluate first, per
 * the eval-loop note above). Block import is out of scope.
 *
 * <p>See Note [B3 Compact-Region Hot-Path Budget] in {@link CompactRegionOps}: the
 * flag-refusal message construction lives out of line in {@link #faultUnknownFlags}, so the copy
 * entry pays one mask branch and no concatenation on the hot path.
 *
 * <p>Real-seam binding: static provenance is the linker-published {@link
 * Con#isGuestStatic()} mark (a {@link Con} built by hand reads false);
 * membership is the copy-written {@link Con#compactOwner()} edge;
 * placement charges {@link HeapClosureOps#constructorSizeWords} per node
 * with exact refusal propagation; resize reaches {@link
 * CompactGraphStorage} through its one registered region listener. No shim
 * maps, no test-only markings.
 */
public final class CompactGraphOps {
  private CompactGraphOps() {}

  /** Flag bit 0: memoize shared subvalues; without it repeats are recopied. */
  public static final int FLAG_SHARING = 1;

  /** Frames per session quantum while {@link #copyInto} drives the copy. */
  public static final int STEP_QUANTUM = 1024;

  /**
   * Explicit total step cap per copy. Bounds time and deque memory; in
   * particular a no-sharing cycle faults here instead of diverging
   * forever. Sharing copies terminate in graph-size steps well under it.
   */
  public static final long MAX_TOTAL_STEPS = 1L << 18;

  /**
   * Copy {@code root} into the region {@code region} is attached to.
   *
   * <p>The driver loop below is flat, not a nested pump: it advances the
   * session's explicit deque in bounded quanta on this thread and never
   * re-enters the scheduler or dispatcher.
   *
   * @param f the running fiber; non-null
   * @param region the attached region carrier; non-null
   * @param root the value to copy
   * @param flags only {@link #FLAG_SHARING} is known; other bits refuse
   * @return {@link Abi#RETURN} with the copied root in {@code f.r[0]}, or
   *     {@link Abi#FAULT} with a named diagnostic (and {@code f.r[0]}
   *     cleared, so a fault roots no partial copy)
   */
  public static int copyInto(Fiber f, Object region, Object root, int flags) {
    if (f == null) {
      throw faultNullFiber();
    }
    if (region == null) {
      return faultNullRegion(f);
    }
    if (!(region instanceof CompactRegion)) {
      return faultNotCarrier(f, region);
    }
    if ((flags & ~FLAG_SHARING) != 0) {
      return faultUnknownFlags(f, flags);
    }
    CompactGraphStorage storage = CompactGraphStorage.forRegion(region);
    if (storage == null) {
      return faultNoStorage(f);
    }
    CompactCopySession session =
        new CompactCopySession(storage, root, (flags & FLAG_SHARING) != 0, f);
    CompactCopyResume resume = session.advance(STEP_QUANTUM);
    while (resume != null) {
      resume = resume.resume(STEP_QUANTUM);
    }
    if (session.isFault()) {
      return faultSessionFault(f, session);
    }
    f.r[0] = session.result();
    return Abi.RETURN;
  }

  /**
   * Cold fiber refusal (See Note [B3 Compact-Frame Hot-Path Budget] in
   * {@link AnnotateStackFrame}): the exception construction lives out of line
   * so the copy entry keeps one null check and no allocation on the hot path.
   */
  private static NullPointerException faultNullFiber() {
    return new NullPointerException("CompactGraphOps.copyInto fiber");
  }

  /** Cold null-region refusal: one call, no message cost on the hot path. */
  private static int faultNullRegion(Fiber f) {
    return faultNull(f, "REFUSED: compact graph copy with a null region");
  }

  /** Cold missing-storage refusal: one call, no message cost on the hot path. */
  private static int faultNoStorage(Fiber f) {
    return faultNull(f, "REFUSED: compact graph copy into a region with no CompactGraphStorage"
        + " (attach once via new CompactGraphStorage; never implicit)");
  }

  /**
   * Cold non-carrier refusal (See Note [B3 Compact-Region Hot-Path Budget] in
   * {@link CompactRegionOps}): a non-{@code CompactRegion} value is a malformed
   * region handle, so it refuses with a carrier diagnostic naming the runtime
   * class instead of the missing-storage fault (whose attach remedy only a
   * genuine carrier admits). One call, no message cost on the hot path.
   */
  private static int faultNotCarrier(Fiber f, Object region) {
    return faultNull(f, "REFUSED: compact graph copy of non-CompactRegion carrier "
        + (region == null ? "null" : region.getClass().getName())
        + " (want the opaque Compact# carrier from compactNew#)");
  }

  /**
   * Cold session-fault propagation: clears the result root, then faults.
   * The pinned function refusal and any raise propagated from thunk
   * evaluation additionally record {@code f.raised} (USER placeholder /
   * propagated exception) before faulting, so the launcher's uncaught
   * mapping renders the exact native text at exit 1 (the generated compact
   * dispatch reports only FAULT vs delivered; the raised payload is what
   * the top handler settles on). Rollback already ran in the session.
   */
  private static int faultSessionFault(Fiber f, CompactCopySession session) {
    if (session.isFunctionFault()) {
      f.raised = new HsException(HsException.USER, RtsExceptions.cannotCompactFunction());
      CostCentreStack.stampRaiseSite(f, f.raised);
      return faultNull(f, "compaction failed: cannot compact functions");
    }
    HsException evalRaised = session.evalRaised();
    if (evalRaised != null) {
      f.raised = evalRaised;
      CostCentreStack.stampRaiseSite(f, evalRaised);
      return faultNull(f, "REFUSED: compact graph copy: thunk evaluation raised");
    }
    return faultNull(f, session.faultMessage());
  }

  private static int faultNull(Fiber f, String message) {
    f.r[0] = null;
    return f.fault(message);
  }

  /**
   * Outlined flag refusal (See Note [B3 Compact-Region Hot-Path Budget] in {@link
   * CompactRegionOps}): the bit rendering and concatenation live here so {@link #copyInto} pays
   * one mask branch and no message cost on the hot path. Diagnostics match the historical entry
   * exactly.
   */
  private static int faultUnknownFlags(Fiber f, int flags) {
    return faultNull(f, "REFUSED: compact graph copy with unknown flag bits " + flags
        + " (known: FLAG_SHARING=1)");
  }

  /**
   * The pure membership query: the region carrier owning {@code value}, or
   * null for the originals, unrelated values, and non-constructors. Reads
   * the copy-written {@link Con#compactOwner()} edge: copies point at their
   * carrier, everything else reads null.
   */
  public static Object regionOf(Object value) {
    if (!(value instanceof Con con)) {
      return null;
    }
    return con.compactOwner();
  }

  /**
   * Whether {@code con} may elide copying: a linker static constructor
   * with manifest semantic tags and zero GC-pointer fields. Everything
   * else copies, including pointer-bearing statics and any static that
   * cannot prove zero pointers (legacy descriptors included: a name never
   * admits elision, mirroring the {@code closureSize#} provenance rule).
   * A static whose header disagrees with its storage, or whose descriptor
   * the {@code closureSize#} rule refuses (unknown lanes), is ineligible:
   * it falls through to the copy path, which refuses loudly with the exact
   * pinned diagnostic instead of eliding the malformation silently.
   */
  static boolean isEligibleStatic(Con con) {
    if (!isStaticLinker(con)) {
      return false;
    }
    Info info = con.info;
    if (info == null || info.kind != Abi.CONSTRUCTOR) {
      return false;
    }
    if (!info.hasSemanticFieldReps()) {
      return false;
    }
    if (!storageAgrees(con, info)) {
      return false;
    }
    if (!lanesKnown(info)) {
      return false;
    }
    return !hasClosureField(info);
  }

  /**
   * Header/storage agreement for the static-elision rule: the descriptor's
   * declared word/reference field counts must equal the constructor's
   * actual storage lanes. A mismatch is a malformed compact header, which
   * the copy path refuses loudly (descriptor disagrees with storage) — so
   * elision must not admit it first.
   */
  private static boolean storageAgrees(Con con, Info info) {
    int wantWords = 0;
    int wantRefs = 0;
    for (int i = 0; i < info.fieldCount(); i++) {
      if (Abi.isWord(info.fieldRep(i))) {
        wantWords++;
      } else {
        wantRefs++;
      }
    }
    return con.wordCount() == wantWords && con.refCount() == wantRefs;
  }

  /**
   * Pinned lane-validity gate for the static-elision rule: the descriptor
   * must pass the {@code closureSize#} rule, whose unknown-lane refusal the
   * copy path propagates with the exact pinned diagnostic. An unknown lane
   * that elided instead would silently bypass the pinned
   * {@code rts/Compact.cmm:271-280} validity precondition.
   */
  private static boolean lanesKnown(Info info) {
    try {
      HeapClosureOps.constructorSizeWords(info);
      return true;
    } catch (IllegalStateException refused) {
      return false;
    }
  }

  /**
   * Hoisted pointer-field scan (See Note [B3 Compact-Frame Hot-Path Budget]
   * in {@link AnnotateStackFrame}): the loop lives here so {@link
   * #isEligibleStatic} keeps one call and no lane iteration on the hot path.
   */
  private static boolean hasClosureField(Info info) {
    for (int i = 0; i < info.fieldCount(); i++) {
      if (info.fieldIsClosure(i)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Whether {@code candidate} is a linker-built static constructor: the
   * linker-published {@link Con#isGuestStatic()} mark, written once by the
   * linker before publication and never mutated after. A {@link Con} built
   * by hand reads false.
   */
  static boolean isStaticLinker(Con candidate) {
    return candidate != null && candidate.isGuestStatic();
  }
}
