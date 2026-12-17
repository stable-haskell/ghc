// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;

/**
 * Frozen semantic-root layout for the reachability pass ({@link WeakTrace}).
 *
 * <p>The snapshot is a fully-copied, immutable bundle of typed roots. Every
 * live fiber array is copied at capture; no live register array, stack lane,
 * or {@link Fiber} reference is retained. Coordinator-supplied lists (stable
 * pointers, CAFs, statics, RTS roots, inbox, native frames, sparks) are
 * defensively copied. Publication is by a single fully-built object; nothing
 * in the snapshot aliases mutable runtime storage.
 *
 * <p>Immutability-use contract (H6-field): all lists are immutable {@code
 * List.copyOf} views; all arrays ({@code FiberRoots.rRegs}, per-segment
 * copies, {@code FrameSnap} refs/words) are private frozen copies exposed as
 * {@code public final} fields for zero-copy reads. Holders (coordinator,
 * pass, tests) must never mutate any reachable array, list, or element: the
 * pass only reads, and a holder that writes through a snapshot array corrupts
 * liveness with undefined results. The snapshot never mutates itself after
 * {@link Builder#build} returns; safe publication rides the final fields.
 *
 * <p>Fiber coverage per fiber: the copied {@code r[]} lane with its live
 * prefix length (from the captured {@code next}'s reference arity), the
 * copied live reference slots of every segment (bottom-first; structural
 * {@code SavedSegment} links are traversed at capture and nulled in the
 * copies), the retained {@code next} descriptor (immutable administration),
 * the defensive async-resume copy, the raised exception, the deferred async
 * exception, the pending-async count, the copied STM watch list, the
 * {@code blockedOn}/{@code waitToken} references (wait-edge sources, never
 * strong roots), and the captured run state.
 *
 * <p>Structural failures block the snapshot: malformed or cyclic segment
 * links, slot/segment cap breaches, and unclassifiable {@code BLOCKED} parks
 * throw {@link SnapshotFailedException} instead of building a partial
 * bundle. Value-type classification happens in the pass, which aborts with
 * zero deaths on anything unsupported.
 *
 * <p>Park classification for {@code BLOCKED} fibers (fail-closed):
 * <ul>
 *   <li>timer/nio parks (a strictly paired {@code TIMER}/{@code NIO} edge and
 *       {@code TimerService.Handle}/{@code NioWait.Registration} blocker) are
 *       always-live: time and external input progress regardless of
 *       reachability.
 *   <li>a {@link WaitEdge} token of class {@code RESOURCE_TO_WAITER} whose
 *       waiter is the fiber contributes a conditional wait edge
 *       (resource&nbsp;&rarr;&nbsp;waiter) for the joint fixed point; STM
 *       watches contribute one edge per watched {@code TVar}.
 *   <li>anything else (missing token, foreign waiter, {@code ADMIN_ONLY}
 *       token, unpaired blocker) blocks the snapshot.
 * </ul>
 * {@code RUNNING} and {@code READY} fibers are strong roots; {@code DONE}
 * fibers contribute nothing.
 *
 * <p>Inbox (ADR 0019 §2): until the owner applies a message its target,
 * sender, exception, and payload are live. Targets/senders resolve to indices
 * the pass marks live; handoff slots resolve to in-flight roots on the frozen
 * lane. Tokens stay administrative. Uncaptured inbox fibers block the snapshot.
 *
 * <p>Known interim gaps (requested shared accessors; never added from here):
 * <ul>
 *   <li>U-FIBER-PENDING: the pending-async queue has no read accessor, so the
 *       snapshot records the count plus the deferred request and the
 *       coordinator supplies pending exceptions explicitly. Until that
 *       accessor exists the coordinator must supply the complete list, and
 *       capture fails closed when the queue depth exceeds the supplied list
 *       instead of silently under-rooting the missing requests.
 *   <li>U-STABLE-ENUM / U-CAF-ENUM: neither {@link StableTable} nor
 *       {@link CafRegistry} enumerates its entries, so the coordinator
 *       supplies those roots explicitly.
 *   <li>U-THREADID (RESOLVED by the ThreadId freeze): the {@code ThreadId}
 *       type exists and the pass carries a typed reached-holder to
 *       captured-fiber edge. {@link Builder#threadIdKeeps} remains as an
 *       explicit coordinator supply; production passes supply empty —
 *       retention flows only from reached holders, never the registry or
 *       the fiber's memo (which is never captured).
 * </ul>
 */
public final class RootSnapshot {
  /** Structural capture failure. The pass must not run on a partial bundle. */
  public static final class SnapshotFailedException extends Exception {
    private static final long serialVersionUID = 1L;

    SnapshotFailedException(String detail) {
      super(detail);
    }
  }

  /** Hard cap on captured segments; traversal always terminates. */
  static final int MAX_SEGMENTS = 1 << 20;
  /** Default cap on copied reference slots across all fibers. */
  static final int DEFAULT_MAX_SLOTS = 1 << 24;

  /** How a fiber's roots enter the pass. */
  public enum ParkClass {
    /** {@code RUNNING}/{@code READY}: stacks are strong roots. */
    STRONG,
    /** {@code BLOCKED} on a timer/nio/SAFE-foreign park: stacks are strong roots. */
    ALWAYS_LIVE,
    /** {@code BLOCKED} behind conditional wait edges. */
    CONDITIONAL,
    /** {@code DONE}: contributes nothing. */
    DONE
  }

  /** Frozen per-fiber roots. All arrays and lists are private copies. */
  public static final class FiberRoots {
    public final int fiberId;
    public final FiberState state;
    public final ParkClass park;
    /** Copy of the {@code r[]} lane (capacity length). */
    public final Object[] rRegs;
    /** Live prefix of {@link #rRegs} (captured {@code next} arity). */
    public final int liveRefArgs;
    /** Copied live reference slots per segment, bottom-first. */
    public final List<Object[]> refSegments;
    public final int totalLiveRefs;
    /** Captured entry descriptor (immutable administration). */
    public final Info next;
    /** Defensive async-resume copy (register clone plus receiver). */
    public final ApStack.FrameSnap resume;
    public final HsException raised;
    public final HsException deferredAsyncException;
    /** Pending-async depth; contents need U-FIBER-PENDING or explicit supply. */
    public final int pendingAsyncCount;
    /** Coordinator-supplied pending exceptions for this fiber. */
    public final List<HsException> pendingAsyncExceptions;
    /** Copied STM watch list ({@code TVar} references are edge sources). */
    public final List<StmTxn.StmWatch> stmWatches;
    /** Live transaction or {@code null}; non-null aborts the pass. */
    public final Object currentTxn;
    /** Harness resume body; non-null aborts the pass. */
    public final Object stmResumeBody;
    /** Harness resume trace presence; non-null aborts the pass. */
    public final Object stmResumeTrace;
    /** Wait resource reference (edge source, never a strong root). */
    public final Object blockedOn;
    /** Park token reference (edge source, never a strong root). */
    public final Object waitToken;
    /**
     * Aliased label carrier (ADR 0023 L1), captured by REFERENCE (never
     * payload-copied), null when unset. Traced exactly when the fiber is
     * marked (live contents) or retained-DONE through a reached holder: a
     * conditional edge source, never a pass root. The {@code threadId} memo
     * is deliberately NOT captured (non-root).
     */
    public final ByteArray label;

    FiberRoots(
        int fiberId,
        FiberState state,
        ParkClass park,
        Object[] rRegs,
        int liveRefArgs,
        List<Object[]> refSegments,
        int totalLiveRefs,
        Info next,
        ApStack.FrameSnap resume,
        HsException raised,
        HsException deferredAsyncException,
        int pendingAsyncCount,
        List<HsException> pendingAsyncExceptions,
        List<StmTxn.StmWatch> stmWatches,
        Object currentTxn,
        Object stmResumeBody,
        Object stmResumeTrace,
        Object blockedOn,
        Object waitToken,
        ByteArray label) {
      this.fiberId = fiberId;
      this.state = state;
      this.park = park;
      this.rRegs = rRegs;
      this.liveRefArgs = liveRefArgs;
      this.refSegments = refSegments;
      this.totalLiveRefs = totalLiveRefs;
      this.next = next;
      this.resume = resume;
      this.raised = raised;
      this.deferredAsyncException = deferredAsyncException;
      this.pendingAsyncCount = pendingAsyncCount;
      this.pendingAsyncExceptions = pendingAsyncExceptions;
      this.stmWatches = stmWatches;
      this.currentTxn = currentTxn;
      this.stmResumeBody = stmResumeBody;
      this.stmResumeTrace = stmResumeTrace;
      this.blockedOn = blockedOn;
      this.waitToken = waitToken;
      this.label = label;
    }
  }

  /**
   * One conditional wait edge for the joint fixed point: when
   * {@link #resource} is marked, the waiter fiber's roots are traced. Fiber
   * resources (a {@code throwTo} target) fire on the target fiber's liveness
   * instead of the mark set; their snapshot index is resolved at capture in
   * {@link #fiberTarget} ({@code -1} for object resources).
   */
  public static final class Wait {
    public final Object resource;
    public final int waiter;
    public final int fiberTarget;

    Wait(Object resource, int waiter, int fiberTarget) {
      this.resource = resource;
      this.waiter = waiter;
      this.fiberTarget = fiberTarget;
    }
  }

  /**
   * One in-flight handoff slot (ADR 0019 §2): {@code fiber}'s frozen
   * {@code rRegs[slot]} holds a foreign-written value until the owner applies
   * the {@code MessageHandOffComplete}. Traced as a strong root even when the
   * slot sits outside the fiber's live register prefix. Indices resolved at
   * capture; a slot outside the frozen lane blocks the snapshot.
   */
  public static final class Handoff {
    public final int fiber;
    public final int slot;

    Handoff(int fiber, int slot) {
      this.fiber = fiber;
      this.slot = slot;
    }
  }

  private final List<FiberRoots> fibers;
  private final List<Wait> waits;
  private final List<StableTable.StablePtr> stablePtrs;
  private final List<Object> cafs;
  private final List<Object> statics;
  private final List<Object> rtsRoots;
  private final List<HsException> inboxExceptions;
  /** Snapshot indices kept live by inbox target/sender edges (ADR 0019 §2). */
  private final List<Integer> inboxLiveFibers;
  /** In-flight handoff slots traced as strong roots (ADR 0019 §2). */
  private final List<Handoff> handoffs;
  /** Snapshot indices kept by reachable ThreadIds (S-6 explicit supply; production empty). */
  private final List<Integer> threadIdLiveFibers;
  /**
   * Administrative capture owners, parallel to {@link #fibers} (same order
   * and length). Identity-resolution ONLY for the pass's typed {@link
   * ThreadId} holder/key edges (D1): a holder resolves its exact captured
   * fiber by identity, never by numeric id (id domains restart per
   * scheduler). Explicitly NON-SEMANTIC (INV-HEAP-002): never traced as
   * roots, never confers liveness; a short-lived per-pass bundle reference.
   */
  private final List<Fiber> fiberOwners;
  private final List<Object> nativeFrames;
  /**
   * Recorded sparks ({@code SparkPool.Spark.thunk} payloads). Stored for
   * audit and explicitly never traced: sparks are weak (native parity).
   */
  private final List<Object> sparks;

  private RootSnapshot(
      List<FiberRoots> fibers,
      List<Wait> waits,
      List<StableTable.StablePtr> stablePtrs,
      List<Object> cafs,
      List<Object> statics,
      List<Object> rtsRoots,
      List<HsException> inboxExceptions,
      List<Integer> inboxLiveFibers,
      List<Handoff> handoffs,
      List<Integer> threadIdLiveFibers,
      List<Object> nativeFrames,
      List<Object> sparks,
      List<Fiber> fiberOwners) {
    this.fibers = fibers;
    this.waits = waits;
    this.stablePtrs = stablePtrs;
    this.cafs = cafs;
    this.statics = statics;
    this.rtsRoots = rtsRoots;
    this.inboxExceptions = inboxExceptions;
    this.inboxLiveFibers = inboxLiveFibers;
    this.handoffs = handoffs;
    this.threadIdLiveFibers = threadIdLiveFibers;
    this.nativeFrames = nativeFrames;
    this.sparks = sparks;
    this.fiberOwners = fiberOwners;
  }

  /** Frozen per-fiber roots, in capture order. */
  public List<FiberRoots> fibers() {
    return fibers;
  }

  /** Conditional wait edges for the joint fixed point. */
  List<Wait> waits() {
    return waits;
  }

  List<StableTable.StablePtr> stablePtrs() {
    return stablePtrs;
  }

  List<Object> cafs() {
    return cafs;
  }

  List<Object> statics() {
    return statics;
  }

  List<Object> rtsRoots() {
    return rtsRoots;
  }

  List<HsException> inboxExceptions() {
    return inboxExceptions;
  }

  /** Snapshot indices kept live by inbox target/sender edges. */
  List<Integer> inboxLiveFibers() {
    return inboxLiveFibers;
  }

  /** In-flight handoff slots traced as strong roots. */
  List<Handoff> handoffs() {
    return handoffs;
  }

  /** Snapshot indices kept by reachable ThreadIds (S-6 explicit supply; production empty). */
  List<Integer> threadIdLiveFibers() {
    return threadIdLiveFibers;
  }

  List<Object> nativeFrames() {
    return nativeFrames;
  }

  /** Recorded spark payloads, never traced (sparks are weak). */
  public List<Object> sparks() {
    return sparks;
  }

  /**
   * Administrative capture owners, parallel to {@link #fibers}. Pass-only
   * identity resolution for {@link ThreadId} holder/key edges; never roots.
   */
  List<Fiber> fiberOwners() {
    return fiberOwners;
  }

  /** Builder: fibers are captured, coordinator lists are copied. */
  public static final class Builder {
    private final ArrayList<Fiber> fibers = new ArrayList<>();
    private final IdentityHashMap<Fiber, List<HsException>> pending = new IdentityHashMap<>();
    private final ArrayList<StableTable.StablePtr> stablePtrs = new ArrayList<>();
    private final ArrayList<Object> cafs = new ArrayList<>();
    private final ArrayList<Object> statics = new ArrayList<>();
    private final ArrayList<Object> rtsRoots = new ArrayList<>();
    private final ArrayList<Message> inbox = new ArrayList<>();
    private final ArrayList<Fiber> threadIdKeeps = new ArrayList<>();
    private final ArrayList<Object> nativeFrames = new ArrayList<>();
    private final ArrayList<Object> sparks = new ArrayList<>();
    private int maxSlots = DEFAULT_MAX_SLOTS;

    /** Capture this fiber. Every fiber runs at a semantic safe point. */
    public Builder addFiber(Fiber f) {
      if (f == null) {
        throw new IllegalArgumentException("snapshot fiber");
      }
      fibers.add(f);
      return this;
    }

    /**
     * Pending-async exceptions for a fiber (U-FIBER-PENDING interim supply).
     * The queue itself is unreadable, so the coordinator states its contents.
     * Capture compares the live queue depth against this list and fails when
     * the supply is short; an absent or incomplete supply never silently
     * under-roots.
     */
    public Builder pendingExceptions(Fiber f, List<HsException> exns) {
      if (f == null || exns == null) {
        throw new IllegalArgumentException("pending exceptions");
      }
      pending.put(f, new ArrayList<>(exns));
      return this;
    }

    public Builder stablePtrs(List<StableTable.StablePtr> sps) {
      stablePtrs.addAll(requireList(sps));
      return this;
    }

    public Builder cafs(List<Object> cells) {
      cafs.addAll(requireList(cells));
      return this;
    }

    public Builder statics(List<Object> s) {
      statics.addAll(requireList(s));
      return this;
    }

    public Builder rtsRoots(List<Object> r) {
      rtsRoots.addAll(requireList(r));
      return this;
    }

    /**
     * Capability-inbox copy (taken under {@link RtsLock#LOCK} by the
     * coordinator). Until the owner applies a message its target, sender,
     * exception, and payload are live (ADR 0019 §2): delivery exceptions
     * become strong roots, target/sender fibers are resolved to snapshot
     * indices and marked live by the pass, and a handoff slot becomes an
     * in-flight root. A target/sender that was not captured, or a
     * non-{@code Integer} handoff slot, blocks the snapshot.
     */
    public Builder inbox(List<Message> msgs) {
      inbox.addAll(requireList(msgs));
      return this;
    }

    /**
     * Fibers kept by reachable {@code ThreadId}s (S-6 explicit supply). The
     * pass's typed holder edge now covers reached holders dynamically, so
     * production passes supply empty; this list remains for explicit
     * coordinator-stated keeps. Resolved to indices at build; an uncaptured
     * fiber blocks the snapshot. The pass marks them live (DONE fibers still
     * contribute nothing).
     */
    public Builder threadIdKeeps(List<Fiber> kept) {
      threadIdKeeps.addAll(requireList(kept));
      return this;
    }

    /** Native-frame table entries; traced as strong roots. */
    public Builder nativeFrames(List<Object> n) {
      nativeFrames.addAll(requireList(n));
      return this;
    }

    /** Spark payloads; recorded and explicitly never traced. */
    public Builder sparks(List<Object> s) {
      sparks.addAll(requireList(s));
      return this;
    }

    /**
     * B3 cold arm of {@link #maxSlots}: the negative-bound refusal (see Note
     * [B3 Cold-Path Outlining for C2/Graal] in {@link Apply}). Never returns
     * normally; the message is byte-identical to the inline throw it replaces.
     */
    private static Builder rejectMaxSlots(int max) {
      throw new IllegalArgumentException("maxSlots " + max);
    }

    /**
     * B3 cold-failure builders for the capture path.
     * See Note [B3 Vec Spec Inline Budget]: every
     * fiber-qualified refusal renders out of line with a byte-identical
     * message, so the capture/copy/classify loops carry zero
     * {@code invokedynamic} string concatenation.
     */
    private static SnapshotFailedException fiberFail(long id, String what) {
      return new SnapshotFailedException("fiber " + id + " " + what);
    }

    /** Cold fiber-resume refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException fiberResumeFail(long id, String detail) {
      return new SnapshotFailedException("fiber " + id + " resume: " + detail);
    }

    /** Cold duplicate-capture refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException fiberTwiceFail(long id) {
      return new SnapshotFailedException("fiber captured twice (id " + id + ")");
    }

    /** Cold slot-budget refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException slotBudgetFail(int max) {
      return new SnapshotFailedException("slot budget " + max + " exceeded");
    }

    /** Cold null-root refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException nullRootFail(String what) {
      return new SnapshotFailedException("null " + what + " root");
    }

    /** Cold inbox-fiber refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException inboxFiberFail(String what) {
      return new SnapshotFailedException("inbox " + what + " was not captured");
    }

    /** Cold handoff-slot refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException handoffSlotFail(Object slot) {
      return new SnapshotFailedException(
          "unclassified handoff slot " + slot.getClass().getName());
    }

    /** Cold handoff-lane refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException handoffLaneFail(int boxed, int lane) {
      return new SnapshotFailedException(
          "handoff slot " + boxed + " outside frozen lane " + lane);
    }

    /** Cold corrupt-extent refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException fiberExtentFail(long id, int rsp) {
      return new SnapshotFailedException("fiber " + id + " corrupt extent rsp=" + rsp);
    }

    /** Cold unknown-state refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException fiberStateFail(long id, Object state) {
      return new SnapshotFailedException("fiber " + id + " unknown state " + state);
    }

    /** Cold uncaptured-wait refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException uncapturedWaitFail(long id, long target) {
      return new SnapshotFailedException(
          "fiber " + id + " waits on an uncaptured fiber (id " + target + ")");
    }

    /** Cold pending-supply refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException pendingSupplyFail(long id, int depth, int supplied) {
      return new SnapshotFailedException("fiber " + id + " pending-async under-supply"
          + " (queue depth " + depth + ", supplied " + supplied + "; U-FIBER-PENDING)");
    }

    /** Cold unclassified-wait refusal (See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}). */
    private static SnapshotFailedException unclassifiedWaitFail(long id, Object blockedOn) {
      return new SnapshotFailedException(
          "fiber " + id + " BLOCKED without a classified wait (blockedOn="
              + describe(blockedOn) + ")");
    }

    /** Override the copied-slot bound (default {@link #DEFAULT_MAX_SLOTS}). */
    public Builder maxSlots(int max) {
      if (max < 0) {
        return rejectMaxSlots(max);
      }
      maxSlots = max;
      return this;
    }

    private static <T> List<T> requireList(List<T> l) {
      if (l == null) {
        throw new IllegalArgumentException("snapshot list");
      }
      return l;
    }

    /** Capture every fiber and freeze the bundle. */
    public RootSnapshot build() throws SnapshotFailedException {
      try {
        return capture();
      } catch (OutOfMemoryError oom) {
        throw new SnapshotFailedException("heap exhausted during capture");
      }
    }

    private RootSnapshot capture() throws SnapshotFailedException {
      ArrayList<FiberRoots> frozen = new ArrayList<>(fibers.size());
      ArrayList<Wait> waits = new ArrayList<>();
      IdentityHashMap<Fiber, Integer> index = new IdentityHashMap<>();
      for (int i = 0; i < fibers.size(); i++) {
        Fiber f = fibers.get(i);
        if (index.put(f, i) != null) {
          throw fiberTwiceFail(f.id);
        }
      }
      long copied = 0;
      for (int i = 0; i < fibers.size(); i++) {
        Fiber f = fibers.get(i);
        FiberRoots roots = captureFiber(f, i, index, waits);
        copied += (long) roots.totalLiveRefs + roots.rRegs.length;
        if (copied > maxSlots) {
          throw slotBudgetFail(maxSlots);
        }
        frozen.add(roots);
      }
      return finishCapture(index, frozen, waits);
    }

    /**
     * B3 outlined freeze tail of {@link #capture} (same roots, same
     * failures): inbox pass, explicit keeps, and the bundle constructor.
     */
    private RootSnapshot finishCapture(
        IdentityHashMap<Fiber, Integer> index,
        ArrayList<FiberRoots> frozen,
        ArrayList<Wait> waits)
        throws SnapshotFailedException {
      ArrayList<HsException> inboxExns = new ArrayList<>();
      ArrayList<Integer> inboxLive = new ArrayList<>();
      ArrayList<Handoff> handoffs = new ArrayList<>();
      // A clone request owns the reply MVar between stable-pointer
      // release and owner delivery. Ordinary wake tokens carry no roots.
      ArrayList<Object> strong = new ArrayList<>(rtsRoots);
      for (Message m : inbox) {
        if (m instanceof MessageWakeup wake
            && wake.token() instanceof StackClone.CloneRequest clone) {
          strong.add(clone.mvar());
          if (clone.requester() != null) {
            markTargetLive(clone.requester(), "clone requester", index, inboxLive);
          }
        }
        messageRoots(m, index, frozen, inboxExns, inboxLive, handoffs);
      }
      // W313: null stable-pointer elements fail closed like every other
      // coordinator root list, not as a bare NPE from List.copyOf.
      for (StableTable.StablePtr sp : stablePtrs) {
        if (sp == null) {
          throw nullRootFail("stable pointer");
        }
      }
      ArrayList<Integer> threadIdLive = new ArrayList<>(threadIdKeeps.size());
      for (Fiber f : threadIdKeeps) {
        Integer at = f == null ? null : index.get(f);
        if (at == null) {
          throw new SnapshotFailedException("threadId-kept fiber was not captured");
        }
        threadIdLive.add(at);
      }
      return new RootSnapshot(
          List.copyOf(frozen),
          List.copyOf(waits),
          List.copyOf(stablePtrs),
          copyObjects(cafs, "caf"),
          copyObjects(statics, "static"),
          copyObjects(strong, "rts root"),
          List.copyOf(inboxExns),
          List.copyOf(inboxLive),
          List.copyOf(handoffs),
          List.copyOf(threadIdLive),
          copyObjects(nativeFrames, "native frame"),
          copyObjects(sparks, "spark"),
          List.copyOf(fibers));
    }

    private static List<Object> copyObjects(List<Object> in, String what)
        throws SnapshotFailedException {
      for (Object o : in) {
        if (o == null) {
          throw nullRootFail(what);
        }
      }
      return List.copyOf(in);
    }

    /**
     * In-flight message roots (ADR 0019 §2): delivery exceptions are strong
     * roots; target and sender fibers resolve to snapshot indices the pass
     * marks live; a handoff slot resolves to an in-flight root on the
     * target's frozen lane. Tokens stay administrative. An uncaptured
     * target/sender, a slot outside the frozen lane, or a non-{@code Integer}
     * handoff slot blocks the snapshot. No live {@link Fiber} reference is
     * retained: only indices, exceptions, and frozen slot values leave here.
     */
    private static void messageRoots(
        Message m,
        IdentityHashMap<Fiber, Integer> index,
        List<FiberRoots> frozen,
        List<HsException> exns,
        List<Integer> liveFibers,
        List<Handoff> handoffs)
        throws SnapshotFailedException {
      if (m == null) {
        throw new SnapshotFailedException("null inbox message");
      }
      switch (m) {
        case MessageThrowTo th -> throwToRoots(th, index, exns, liveFibers);
        case MessageBlockedIndefinitely bi ->
            blockedIndefinitelyRoots(bi, index, exns, liveFibers);
        case MessageHandOffComplete ho -> {
          int at = requireFiber(ho.target(), "handoff target", index);
          liveFibers.add(at);
          handoffRoot(ho, at, frozen, handoffs);
        }
        case MessageWakeup wu -> markTargetLive(wu.target(), "wakeup target", index, liveFibers);
        case MessageFdComplete fc -> markTargetLive(fc.target(), "fdwait target", index, liveFibers);
        case MessageFdReadyComplete fr ->
            markTargetLive(fr.target(), "fdready target", index, liveFibers);
        case MessageSafeIoComplete sc ->
            markTargetLive(sc.target(), "safeio target", index, liveFibers);
        case MessageBlackHoleWake bh ->
            markTargetLive(bh.target(), "black-hole target", index, liveFibers);
        case MessageShutdown sd ->
            markTargetLive(sd.target(), "shutdown target", index, liveFibers);
      }
    }

    /**
     * B3 outlined {@code throwTo} arm of {@link #messageRoots}: the
     * delivery exception is a strong root and both endpoints resolve to
     * snapshot indices.
     */
    private static void throwToRoots(
        MessageThrowTo th,
        IdentityHashMap<Fiber, Integer> index,
        List<HsException> exns,
        List<Integer> liveFibers)
        throws SnapshotFailedException {
      if (th.exception() == null) {
        throw nullRootFail("throwTo exception");
      }
      exns.add(th.exception());
      liveFibers.add(requireFiber(th.target(), "throwTo target", index));
      liveFibers.add(requireFiber(th.sender(), "throwTo sender", index));
    }

    /**
     * B3 outlined blocked-indefinitely arm of {@link #messageRoots}: the
     * delivery exception is a strong root and the target resolves to a
     * snapshot index.
     */
    private static void blockedIndefinitelyRoots(
        MessageBlockedIndefinitely bi,
        IdentityHashMap<Fiber, Integer> index,
        List<HsException> exns,
        List<Integer> liveFibers)
        throws SnapshotFailedException {
      if (bi.exception() == null) {
        throw nullRootFail("blocked-indefinitely exception");
      }
      exns.add(bi.exception());
      liveFibers.add(requireFiber(bi.target(), "blocked-indefinitely target", index));
    }

    /**
     * B3 outlined single-target arm of {@link #messageRoots}: resolves one
     * endpoint to its snapshot index.
     */
    private static void markTargetLive(
        Fiber target,
        String what,
        IdentityHashMap<Fiber, Integer> index,
        List<Integer> liveFibers)
        throws SnapshotFailedException {
      liveFibers.add(requireFiber(target, what, index));
    }

    private static int requireFiber(Fiber f, String what, IdentityHashMap<Fiber, Integer> index)
        throws SnapshotFailedException {
      Integer at = f == null ? null : index.get(f);
      if (at == null) {
        throw inboxFiberFail(what);
      }
      return at;
    }

    /**
     * B3 outlined handoff arm of {@link #messageRoots}: resolves an
     * in-flight handoff slot to a frozen-lane root. A null slot carries no
     * root; a non-{@code Integer} slot or a slot outside the frozen lane
     * blocks the snapshot (same failures as the inline arm it replaces).
     */
    private static void handoffRoot(
        MessageHandOffComplete ho,
        int at,
        List<FiberRoots> frozen,
        List<Handoff> handoffs)
        throws SnapshotFailedException {
      Object slot = ho.payloadSlot();
      if (slot == null) {
        return;
      }
      if (!(slot instanceof Integer boxed)) {
        throw handoffSlotFail(slot);
      }
      int lane = frozen.get(at).rRegs.length;
      if (boxed < 0 || boxed >= lane) {
        throw handoffLaneFail(boxed, lane);
      }
      handoffs.add(new Handoff(at, boxed));
    }

    private FiberRoots captureFiber(
        Fiber f, int self, IdentityHashMap<Fiber, Integer> index, List<Wait> waits)
        throws SnapshotFailedException {
      // W14-2: a queued/parked scheduled fiber is unmounted (zero-length
      // lanes); reconstruct the full-capacity lane from its parked handoff
      // slots / overflow banks so no live Haskell root is missed
      // (INV-HEAP-002). Mounted fibers clone the array lane, as before.
      Object[] rCopy = f.snapshotRefBank();
      int liveRefArgs = f.next == null ? 0 : Math.min(Math.max(f.next.refArgs, 0), rCopy.length);
      List<Object[]> segments = captureSegments(f);
      int total = 0;
      for (Object[] seg : segments) {
        total += seg.length;
      }
      ApStack.FrameSnap resume;
      try {
        resume = f.resumeSnap();
      } catch (IllegalStateException e) {
        throw fiberResumeFail(f.id, e.getMessage());
      }
      HsException deferredEx = f.deferredAsync == null ? null : f.deferredAsync.exception;
      List<HsException> pend = pending.getOrDefault(f, List.of());
      int depth = f.pendingAsyncCount();
      if (depth > pend.size()) {
        throw pendingSupplyFail(f.id, depth, pend.size());
      }
      // W313: null elements must fail the capture as SnapshotFailedException,
      // never as a bare NPE from List.copyOf below.
      for (HsException pe : pend) {
        if (pe == null) {
          throw nullRootFail("pending-async exception");
        }
      }
      if (f.stmWatchTokens != null) {
        for (StmTxn.StmWatch w : f.stmWatchTokens) {
          if (w == null || w.tvar == null) {
            throw fiberFail(f.id, "malformed STM watch");
          }
        }
      }
      List<StmTxn.StmWatch> watches =
          f.stmWatchTokens == null ? List.of() : List.copyOf(f.stmWatchTokens);
      // Label by reference only (volatile read; never payload-copied). The
      // threadId memo is never read here (non-root by construction).
      // Scrub the transient raiseUser wrapper cache so a live fiber never
      // retains an already-caught exception closure past a reachability / GC
      // snapshot boundary (INV-HEAP-001/002).
      f.clearCachedUserException();
      ByteArray lab = f.label;
      ParkClass park = classify(f, self, index, waits, watches);
      return new FiberRoots(
          f.id,
          f.state,
          park,
          rCopy,
          liveRefArgs,
          List.copyOf(segments),
          total,
          f.next,
          resume,
          f.raised,
          deferredEx,
          depth,
          List.copyOf(pend),
          watches,
          f.currentTxn,
          f.stmResumeBody,
          f.stmResumeTrace,
          f.blockedOn,
          f.waitToken,
          lab);
    }

    /**
     * Copy every live reference slot across every segment. Structural links
     * are traversed, never retained: link slots are nulled in the copies.
     */
    private static List<Object[]> captureSegments(Fiber f) throws SnapshotFailedException {
      Fiber.StackView tip = f.exportForClone();
      ArrayList<Object[]> tipFirst = new ArrayList<>();
      IdentityHashMap<Object, Boolean> seenArrays = new IdentityHashMap<>();
      IdentityHashMap<Fiber.SavedSegment, Boolean> seenLinks = new IdentityHashMap<>();
      Object[] refs = tip.rs;
      int rsp = tip.rsp;
      long copied = 0;
      while (true) {
        if (tipFirst.size() >= MAX_SEGMENTS) {
          throw fiberFail(f.id, "segment cap");
        }
        if (refs == null) {
          throw fiberFail(f.id, "null reference lane");
        }
        if (rsp < 0 || rsp > refs.length) {
          throw fiberExtentFail(f.id, rsp);
        }
        if (seenArrays.put(refs, Boolean.TRUE) != null) {
          throw fiberFail(f.id, "cyclic segment chain");
        }
        copied += rsp;
        if (copied > DEFAULT_MAX_SLOTS) {
          throw fiberFail(f.id, "slot budget");
        }
        tipFirst.add(copyLaneRefs(refs, rsp));
        if (rsp >= 2
            && refs[1] == UnderflowFrame.frame()
            && refs[0] instanceof Fiber.SavedSegment prev) {
          if (seenLinks.put(prev, Boolean.TRUE) != null) {
            throw fiberFail(f.id, "revisited SavedSegment");
          }
          if (prev.rs == null) {
            throw fiberFail(f.id, "saved null lane");
          }
          refs = prev.rs;
          rsp = prev.rsp;
          continue;
        }
        break;
      }
      return reverseSegments(tipFirst);
    }

    /**
     * B3 outlined lane-copy step of {@link #captureSegments}: copies the
     * live reference prefix and nulls structural link slots in the copies
     * (links are traversed, never retained).
     */
    private static Object[] copyLaneRefs(Object[] refs, int rsp) {
      Object[] copy = new Object[rsp];
      System.arraycopy(refs, 0, copy, 0, rsp);
      for (int i = 0; i < copy.length; i++) {
        if (copy[i] instanceof Fiber.SavedSegment) {
          copy[i] = null;
        }
      }
      return copy;
    }

    /**
     * B3 outlined reversal tail of {@link #captureSegments}: the walk
     * above collects tip-first; the frozen bundle reads bottom-first.
     */
    private static List<Object[]> reverseSegments(ArrayList<Object[]> tipFirst) {
      ArrayList<Object[]> bottomFirst = new ArrayList<>(tipFirst.size());
      for (int i = tipFirst.size() - 1; i >= 0; i--) {
        bottomFirst.add(tipFirst.get(i));
      }
      return bottomFirst;
    }

    /**
     * Classify a fiber's park and record its wait edges. {@code DONE} fibers
     * contribute nothing; anything unclassifiable blocks the snapshot.
     */
    private static ParkClass classify(
        Fiber f,
        int self,
        IdentityHashMap<Fiber, Integer> index,
        List<Wait> waits,
        List<StmTxn.StmWatch> watches)
        throws SnapshotFailedException {
      if (f.state == FiberState.DONE) {
        return ParkClass.DONE;
      }
      if (f.state == FiberState.RUNNING || f.state == FiberState.READY) {
        return ParkClass.STRONG;
      }
      if (f.state != FiberState.BLOCKED) {
        throw fiberStateFail(f.id, f.state);
      }
      WaitEdge.Kind tokenKind =
          f.waitToken instanceof WaitEdge e ? e.kind : null;
      ParkClass ingress = classifyIngress(f, tokenKind);
      if (ingress != null) {
        return ingress;
      }
      if (tokenKind == WaitEdge.Kind.TIMER
          || tokenKind == WaitEdge.Kind.NIO
          || tokenKind == WaitEdge.Kind.FD_READ
          || tokenKind == WaitEdge.Kind.FD_WRITE
          || tokenKind == WaitEdge.Kind.SAFE_OPEN
          || tokenKind == WaitEdge.Kind.OFD_LOCK
          || tokenKind == WaitEdge.Kind.PROCESS_WAIT
          || tokenKind == WaitEdge.Kind.BOUND_ENTRY
          || tokenKind == WaitEdge.Kind.SIGNAL_WAIT
          || tokenKind == WaitEdge.Kind.SEMAPHORE_WAIT
          || tokenKind == WaitEdge.Kind.SAFE_ADJUSTOR
          || tokenKind == WaitEdge.Kind.SAFE_STRERROR) {
        throw fiberFail(f.id, "unpaired ingress token (blockedOn/waitToken disagree)");
      }
      return classifyEdge(f, tokenKind, self, index, waits, watches);
    }

    /**
     * B3 outlined ingress-lane dispatch of {@link #classify}: timer/nio
     * inline, then the strerror/fdwait/safeio/bound lane helpers in the
     * original order. Returns {@code null} when no ingress lane owns the
     * park.
     */
    private static ParkClass classifyIngress(Fiber f, WaitEdge.Kind tokenKind)
        throws SnapshotFailedException {
      boolean timerPark = f.blockedOn instanceof TimerService.Handle;
      boolean nioPark = f.blockedOn instanceof NioWait.Registration;
      if (timerPark || nioPark) {
        WaitEdge.Kind want = timerPark ? WaitEdge.Kind.TIMER : WaitEdge.Kind.NIO;
        if (tokenKind != want) {
          throw fiberFail(f.id, "unpaired ingress park (blockedOn/waitToken disagree)");
        }
        return ParkClass.ALWAYS_LIVE;
      }
      if (f.blockedOn instanceof OpenRequestOps.OpenLane
          || f.blockedOn instanceof OfdWaitOps.OfdLane
          || f.blockedOn instanceof ProcessWaitOps.ProcessLane
          || f.blockedOn instanceof SignalWaitOps.SignalLane
          || f.blockedOn instanceof BoundEntryOps.Lane
          || f.blockedOn instanceof SemaphoreWaitOps.SemaphoreLane) {
        if (!(f.waitToken instanceof WaitEdge edge)
            || edge.waiter != f || edge.resource != f.blockedOn) {
          throw fiberFail(f.id, "unpaired open or file-lock request");
        }
        synchronized (RtsLock.LOCK) {
          if (f.blockedOn instanceof OpenRequestOps.OpenLane open
              && tokenKind == WaitEdge.Kind.SAFE_OPEN
              && OpenRequestOps.hasRequest(open, f, edge)) {
            return ParkClass.ALWAYS_LIVE;
          }
          if (f.blockedOn instanceof OfdWaitOps.OfdLane ofd
              && tokenKind == WaitEdge.Kind.OFD_LOCK
              && OfdWaitOps.hasRequest(ofd, f, edge)) {
            return ParkClass.ALWAYS_LIVE;
          }
          if (f.blockedOn instanceof ProcessWaitOps.ProcessLane proc
              && tokenKind == WaitEdge.Kind.PROCESS_WAIT
              && ProcessWaitOps.hasRequest(proc, f, edge)) {
            return ParkClass.ALWAYS_LIVE;
          }
          if (f.blockedOn instanceof SignalWaitOps.SignalLane signal
              && tokenKind == WaitEdge.Kind.SIGNAL_WAIT
              && SignalWaitOps.hasRequest(signal, f, edge)) {
            return ParkClass.ALWAYS_LIVE;
          }
          if (f.blockedOn instanceof BoundEntryOps.Lane bound
              && tokenKind == WaitEdge.Kind.BOUND_ENTRY && bound.matches(f, edge)) {
            return ParkClass.ALWAYS_LIVE;
          }
          if (f.blockedOn instanceof SemaphoreWaitOps.SemaphoreLane semLane
              && tokenKind == WaitEdge.Kind.SEMAPHORE_WAIT
              && SemaphoreWaitOps.hasRequest(semLane, f, edge)) {
            return ParkClass.ALWAYS_LIVE;
          }
        }
        throw fiberFail(f.id, "open or file-lock park without a matching request");
      }
      ParkClass lane = classifyStrerrorPark(f, tokenKind);
      if (lane != null) {
        return lane;
      }
      lane = classifyFdWaitPark(f, tokenKind);
      if (lane != null) {
        return lane;
      }
      lane = classifySafeIoPark(f, tokenKind);
      if (lane != null) {
        return lane;
      }
      lane = classifyAdjustorPark(f, tokenKind);
      if (lane != null) {
        return lane;
      }
      return classifyBoundPark(f, tokenKind);
    }

    /**
     * B3 outlined strerror arm of {@link #classify} (same typed
     * verification, same failures). Returns {@code null} when the park is
     * not a strerror lane.
     */
    private static ParkClass classifyStrerrorPark(Fiber f, WaitEdge.Kind tokenKind)
        throws SnapshotFailedException {
      if (!(f.blockedOn instanceof StrerrorOps.StrerrorLane)) {
        return null;
      }
        // SAFE-foreign ingress: the caller's continuation stays a
        // semantic root while native work is active (never CONDITIONAL
        // on the private lane). Typed verification: the token must be
        // this fiber's SAFE_STRERROR edge on this lane with a live
        // request; anything else fails the snapshot, loudly.
        if (tokenKind != WaitEdge.Kind.SAFE_STRERROR
            || !(f.waitToken instanceof WaitEdge e)
            || e.waiter != f
            || e.resource != f.blockedOn) {
          throw fiberFail(f.id, "unpaired strerror park (blockedOn/waitToken disagree)");
        }
        StrerrorOps.StrerrorLane lane = (StrerrorOps.StrerrorLane) f.blockedOn;
        boolean active;
        synchronized (RtsLock.LOCK) {
          active = StrerrorOps.hasWaiter(lane, f, e);
        }
        if (!active) {
          throw fiberFail(f.id, "strerror park without an active request");
        }
        return ParkClass.ALWAYS_LIVE;
      }

    /**
     * B3 outlined fd-wait arm of {@link #classify} (same typed
     * verification, same failures). Returns {@code null} when the park is
     * not an fd-wait lane.
     */
    private static ParkClass classifyFdWaitPark(Fiber f, WaitEdge.Kind tokenKind)
        throws SnapshotFailedException {
      if (!(f.blockedOn instanceof FdWaitOps.FdWaitLane)) {
        return null;
      }
        // fd-wait ingress: the caller's continuation stays a semantic
        // root while the poll worker owns the wait. Typed verification
        // mirrors the strerror arm: direction edge on this fiber and
        // lane with a live waiter; anything else fails loudly.
        if ((tokenKind != WaitEdge.Kind.FD_READ && tokenKind != WaitEdge.Kind.FD_WRITE)
            || !(f.waitToken instanceof WaitEdge e)
            || e.waiter != f
            || e.resource != f.blockedOn) {
          throw fiberFail(f.id, "unpaired fdwait park (blockedOn/waitToken disagree)");
        }
        FdWaitOps.FdWaitLane lane = (FdWaitOps.FdWaitLane) f.blockedOn;
        boolean active;
        synchronized (RtsLock.LOCK) {
          active = FdWaitOps.hasWaiter(lane, f, e);
        }
        if (!active) {
          throw fiberFail(f.id, "fdwait park without an active request");
        }
        return ParkClass.ALWAYS_LIVE;
      }

    /**
     * B3 outlined safe-fd arm of {@link #classify} (same typed
     * verification, same failures). Returns {@code null} when the park is
     * not a safe-io lane.
     */
    private static ParkClass classifySafeIoPark(Fiber f, WaitEdge.Kind tokenKind)
        throws SnapshotFailedException {
      if (!(f.blockedOn instanceof SafeIoOps.SafeIoLane)) {
        return null;
      }
        // SAFE fd ingress: the caller's continuation stays a semantic
        // root while pool work is queued or in flight. Typed
        // verification mirrors the strerror/fdwait arms: exact
        // lane/fiber/direction/token plus a live linked request; the
        // continuation is ALWAYS_LIVE, with no blanket bound-root
        // shortcut. Anything else fails loudly.
        if ((tokenKind != WaitEdge.Kind.FD_READ && tokenKind != WaitEdge.Kind.FD_WRITE)
            || !(f.waitToken instanceof WaitEdge e)
            || e.waiter != f
            || e.resource != f.blockedOn) {
          throw fiberFail(f.id, "unpaired safeio park (blockedOn/waitToken disagree)");
        }
        SafeIoOps.SafeIoLane lane = (SafeIoOps.SafeIoLane) f.blockedOn;
        boolean active;
        synchronized (RtsLock.LOCK) {
          active = SafeIoOps.hasRequest(lane, f, e);
        }
        if (!active) {
          throw fiberFail(f.id, "safeio park without an active request");
        }
        return ParkClass.ALWAYS_LIVE;
      }

    /**
     * Safe-adjustor arm of {@link #classify}: the caller parked on a
     * {@code dynamic} callback child fiber. Typed verification mirrors
     * the safe-io arm: the token must be this fiber's SAFE_ADJUSTOR edge
     * on the admitted adjustor lane with a live linked settle record;
     * anything else fails the snapshot loudly.
     */
    private static ParkClass classifyAdjustorPark(Fiber f, WaitEdge.Kind tokenKind)
        throws SnapshotFailedException {
      if (!(f.blockedOn instanceof MallocOps.AdjustorLane)) {
        return null;
      }
      if (tokenKind != WaitEdge.Kind.SAFE_ADJUSTOR
          || !(f.waitToken instanceof WaitEdge e)
          || e.waiter != f
          || e.resource != f.blockedOn) {
        throw fiberFail(f.id, "unpaired adjustor park (blockedOn/waitToken disagree)");
      }
      MallocOps.AdjustorLane lane = (MallocOps.AdjustorLane) f.blockedOn;
      boolean active;
      synchronized (RtsLock.LOCK) {
        active = MallocOps.hasAdjustorWait(lane, f, e);
      }
      if (!active) {
        throw fiberFail(f.id, "adjustor park without an active request");
      }
      return ParkClass.ALWAYS_LIVE;
    }

    /**
     * B3 outlined bound-task arm of {@link #classify} (same typed
     * verification, same failures). Returns {@code null} when the park is
     * not a bound-task lane.
     */
    private static ParkClass classifyBoundPark(Fiber f, WaitEdge.Kind tokenKind)
        throws SnapshotFailedException {
      if (!(f.blockedOn instanceof BoundTask.BoundTaskLane)) {
        return null;
      }
        // BOUND-task ingress: the caller's continuation stays a semantic
        // root while its request occupies the task slot. Typed
        // verification mirrors the pool arms: the SAFE-family token must
        // be this fiber's edge on this lane with the installed slot
        // naming the same fiber and token. Slot presence (cleared only
        // at owner wake-apply) is the liveness fact: settled-ness and
        // lease liveness are never consulted here. Anything else fails
        // loudly before the generic FD rejection below.
        if ((tokenKind != WaitEdge.Kind.FD_READ
                && tokenKind != WaitEdge.Kind.FD_WRITE
                && tokenKind != WaitEdge.Kind.SAFE_STRERROR)
            || !(f.waitToken instanceof WaitEdge e)
            || e.waiter != f
            || e.resource != f.blockedOn) {
          throw fiberFail(f.id, "unpaired bound park (blockedOn/waitToken disagree)");
        }
        BoundTask.BoundTaskLane lane = (BoundTask.BoundTaskLane) f.blockedOn;
        boolean active;
        synchronized (RtsLock.LOCK) {
          BoundTask.Slot slot = lane.task().slot();
          // installSlot/link validate phase/occupancy and slot/token/fiber
          // correspondence, but NOT ownership or the task's attached fiber:
          // a POOL-owned or foreign-fiber slot can install and link. The
          // classifier requires both so only this task's own BOUND request
          // roots the fiber. Phase, generation, settled-ness, and lease
          // liveness are deliberately NOT consulted (postACK/settled/
          // lease-released-but-installed requests stay live until the
          // owner applies the wake and clears the slot).
          active = slot != null
              && slot.token() == e
              && slot.fiber() == f
              && slot.owner() == BoundTask.OwnerKind.BOUND
              && lane.task().boundFiber() == f;
        }
        if (!active) {
          throw fiberFail(f.id, "bound park without an installed request");
        }
        return ParkClass.ALWAYS_LIVE;
      }

    /**
     * B3 outlined edge/STM tail of {@link #classify}: records the
     * resource-to-waiter wait edge and STM watch edges, or fails closed
     * (same failures as the inline tail it replaces).
     */
    private static ParkClass classifyEdge(
        Fiber f,
        WaitEdge.Kind tokenKind,
        int self,
        IdentityHashMap<Fiber, Integer> index,
        List<Wait> waits,
        List<StmTxn.StmWatch> watches)
        throws SnapshotFailedException {
      boolean edged = false;
      if (f.waitToken instanceof WaitEdge e) {
        if (e.edgeClass != WaitEdge.EdgeClass.RESOURCE_TO_WAITER) {
          throw fiberFail(f.id, "administrative park token cannot gate liveness");
        }
        if (e.waiter != f) {
          throw fiberFail(f.id, "foreign park token");
        }
        if (e.resource == null) {
          throw fiberFail(f.id, "wait without a resource");
        }
        int fiberTarget = -1;
        if (e.resource instanceof Fiber target) {
          Integer resolved = index.get(target);
          if (resolved == null) {
            throw uncapturedWaitFail(f.id, target.id);
          }
          fiberTarget = resolved;
        }
        waits.add(new Wait(e.resource, self, fiberTarget));
        edged = true;
      }
      for (StmTxn.StmWatch w : watches) {
        if (w == null || w.tvar == null) {
          throw fiberFail(f.id, "malformed STM watch");
        }
        waits.add(new Wait(w.tvar, self, -1));
        edged = true;
      }
      if (!edged) {
        throw unclassifiedWaitFail(f.id, f.blockedOn);
      }
      return ParkClass.CONDITIONAL;
    }

    private static String describe(Object o) {
      return o == null ? "null" : o.getClass().getName();
    }
  }
}
