// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.IdentityHashMap;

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
 * <p>Mutable/pinned refusal: a pre-session identity scan ({@link #refusedMutable})
 * deterministically faults before any placement when the evaluated graph reaches a
 * {@link MutVar}, {@link MVar}, {@link TVar}, or pinned {@link ByteArray} in a closure
 * slot (a {@code ByteArray} can never become a region member closure: the session
 * copies constructors only). Payload slots follow the finer rule in {@link
 * #payloadKind}: {@link MutVar}/{@link MVar}/{@link TVar} payloads refuse (the copy
 * carries payloads as-is, so mutable state would silently alias into the immutable
 * region), and an unfrozen pinned {@code ByteArray} payload refuses for the same
 * reason (a later write through a retained mutable alias would mutate region
 * contents). A frozen (immutable) {@code ByteArray} payload copies cleanly pinned
 * or not: guest writes through a frozen alias are refused by {@link ByteArray}
 * itself, so the carried bytes are immutable region data — the ghc-compact
 * {@code compact_pinned} shape ({@code compact (B.pack ...)}) is exactly this case.
 * The refusal charges no cursor words and roots no partial copy. Unevaluated thunks
 * are left to the session eval loop (a thunk forcing to a mutable value still
 * faults there as a non-constructor).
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
    String mutable = refusedMutable(root, region);
    if (mutable != null) {
      return faultMutable(f, mutable);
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

  // Note [W294 Compact Mutable/Pinned Raise Delivery]
  //
  // Pinned rts/Compact.cmm:125,148 raises HsIface_cannotCompactMutable /
  // HsIface_cannotCompactPinned (GHC.Internal.IO.Exception.CompactionFailed
  // Show text "compaction failed: cannot compact mutable|pinned objects"),
  // exactly like the function arm at :140. A bare FAULT here exits rc=3 with
  // the REFUSED text instead of the uncaught-exception rc=1 rendering, so
  // (like faultSessionFault) the refusal also records f.raised. The payload
  // is an interim CP-2 placeholder Con whose info name carries the exact
  // pinned display text that TopHandler's Con fallback renders verbatim;
  // typed CompactionFailed matching stays HELD (same posture as
  // RtsExceptions.cannotCompactFunction). The FAULT diagnostic text is
  // unchanged.

  /** Pinned display text for the mutable refusal (TopHandler Con fallback). */
  private static final Con MUTABLE_PLACEHOLDER = new Con.C0(Info.constructor(
      "ghc-internal:GHC.Internal.IO.Exception.CompactionFailed:\n\n"
          + "compaction failed: cannot compact mutable objects", 1, new byte[0]));

  /** Pinned display text for the pinned refusal (TopHandler Con fallback). */
  private static final Con PINNED_PLACEHOLDER = new Con.C0(Info.constructor(
      "ghc-internal:GHC.Internal.IO.Exception.CompactionFailed:\n\n"
          + "compaction failed: cannot compact pinned objects", 1, new byte[0]));

  /** Cold mutable/pinned refusal (message built here; {@link #copyInto} stays lean). */
  private static int faultMutable(Fiber f, String kind) {
    f.raised = new HsException(HsException.USER,
        kind.contains("pinned") ? PINNED_PLACEHOLDER : MUTABLE_PLACEHOLDER);
    CostCentreStack.stampRaiseSite(f, f.raised);
    return faultNull(f, "REFUSED: compact graph copy of a " + kind
        + " (compact regions are immutable; pinned/mutable closures cannot be members)");
  }

  // Note [W296 Compact Frozen ByteArray Payloads]
  //
  // Upstream ghc-compact compact_pinned.hs is `compact (B.pack ['a'..'c'])`:
  // the ByteString's ByteArray payload is pinned (bytestring allocates its
  // buffers pinned) and then frozen at publication, i.e. immutable. The
  // pre-W296 scan refused every pinned ByteArray in every position, so the
  // copy faulted REFUSED where native succeeds: native compaction copies an
  // unpinned frozen byte array's bytes, and pinning is only observable here
  // because this RTS allocates the bytestring buffer pinned. The payload
  // rule below therefore keys on immutability, not pinning: a frozen
  // ByteArray payload is carried as-is like every other payload (guest
  // writes through the frozen alias are refused by ByteArray itself, so
  // region contents cannot change after the copy). An unfrozen pinned
  // payload still refuses with the pinned CompactionFailed raise, because
  // a retained mutable alias could later write through it into the region.
  // Closure/root positions keep the strict rule in mutableKind: a bare or
  // closure-slot ByteArray would have to become a region member, and the
  // session copies constructors only, so the pinned/mutable raise is the
  // deterministic refusal there (frozen or not).

  /** The refusal kind naming {@code node} when it is mutable or pinned, else null. */
  private static String mutableKind(Object node) {
    if (node instanceof MutVar) {
      return "MutVar closure";
    }
    if (node instanceof MVar) {
      return "MVar closure";
    }
    if (node instanceof TVar) {
      return "TVar closure";
    }
    if (node instanceof ByteArray bytes && bytes.isPinned()) {
      return "pinned ByteArray closure";
    }
    return null;
  }

  /**
   * The refusal kind naming a payload-slot {@code ref} (See Note [W296 Compact
   * Frozen ByteArray Payloads]), else null. Mutable cells refuse; a {@link
   * ByteArray} payload refuses only when pinned and unfrozen (mutable aliasing
   * risk), while a frozen payload — pinned or not — is immutable carried data
   * and copies cleanly.
   */
  private static String payloadKind(Object ref) {
    if (ref instanceof MutVar) {
      return "MutVar payload";
    }
    if (ref instanceof MVar) {
      return "MVar payload";
    }
    if (ref instanceof TVar) {
      return "TVar payload";
    }
    if (ref instanceof ByteArray bytes && bytes.isPinned() && !bytes.isFrozen()) {
      return "pinned ByteArray payload";
    }
    return null;
  }

  /**
   * Pre-session mutable/pinned scan over the evaluated graph reachable from
   * {@code root}: explicit identity work stack (cycles and sharing terminate via the
   * visited set; no Java recursion and no session steps consumed). Closure slots
   * descend; payload slots are inspected but not descended (the copy carries them
   * as-is, so a mutable payload would silently alias). Already-owned members and
   * elision-eligible statics are not descended: members were admitted under this
   * same rule, and elided statics return the original without copying. Thunk
   * indirections follow their payload; unevaluated thunks stop the scan (the
   * session eval loop owns them). Returns the refusal kind, or null when clean.
   */
  private static String refusedMutable(Object root, Object region) {
    if (root == null) {
      return null;
    }
    ArrayDeque<Object> work = new ArrayDeque<>();
    IdentityHashMap<Object, Boolean> seen = new IdentityHashMap<>();
    work.push(root);
    long steps = 0;
    while (!work.isEmpty()) {
      if (++steps > MAX_TOTAL_STEPS) {
        return null;
      }
      Object node = work.pop();
      if (node == null) {
        continue;
      }
      String kind = mutableKind(node);
      if (kind != null) {
        return kind;
      }
      if (Thunk.isLinkHolder(node)) {
        Object resolved = Thunk.derefLinkHolder(node);
        if (resolved != node && resolved != null) {
          work.push(resolved);
        }
        continue;
      }
      if (node instanceof Thunk thunk) {
        if (thunk.stateAcquire() == Thunk.INDIRECTION && thunk.payload() != null) {
          work.push(thunk.payload());
        }
        continue;
      }
      if (!(node instanceof Con con) || seen.put(con, Boolean.TRUE) != null) {
        continue;
      }
      if (regionOf(con) == region || isEligibleStatic(con)) {
        continue;
      }
      Info info = con.info;
      if (info == null || info.kind != Abi.CONSTRUCTOR || !info.hasSemanticFieldReps()) {
        continue;
      }
      int slot = 0;
      for (int i = 0; i < info.fieldCount(); i++) {
        if (Abi.isWord(info.fieldRep(i))) {
          continue;
        }
        Object ref = slot < con.refCount() ? con.ref(slot) : null;
        slot++;
        if (info.fieldIsClosure(i)) {
          if (ref != null) {
            work.push(ref);
          }
        } else {
          String refused = payloadKind(ref);
          if (refused != null) {
            return refused;
          }
        }
      }
    }
    return null;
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
