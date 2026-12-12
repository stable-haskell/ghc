// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.IdentityHashMap;

/**
 * One bounded compact-region graph copy, run on explicit deques (Goal 0028).
 *
 * <p>The session copies evaluated ordinary {@link Con} values into a {@link
 * CompactGraphStorage}. It never uses Java recursion: traversal is an
 * explicit work stack of {@code Visit}/{@code Build} frames plus a value
 * stack, so deep chains copy without {@link StackOverflowError}. {@link
 * #advance} runs at most a bounded number of frames and then suspends into
 * an explicit rooted {@link CompactCopyResume}; all copy state lives in
 * session fields, never in Java locals across calls.
 *
 * <p>Unevaluated components evaluate in place (pinned {@code rts/Compact.cmm}
 * eval loop, {@code compactAdd#} "evaluating any unevaluated components at
 * the same time"): an ordinary thunk meets the synchronous sub-fiber drive
 * below ({@link #forceThunk}, the {@code MallocOps} upcall precedent) and the
 * forced WHNF value rejoins this same Visit. Target-defined partiality: a
 * component whose evaluation blocks, yields, or faults on the sub-fiber
 * refuses the copy loudly (native would block the calling thread instead);
 * a component that raises propagates that raise to the caller. Function
 * closures ({@link Pap} / FUNCTION {@link Info}) raise the pinned
 * cannot-compact-functions fault kind ({@link #isFunctionFault}) instead of
 * the generic non-constructor refusal.
 *
 * <p>Sharing (flag bit 0): the memo maps source identity to the staged
 * {@link Thunk#linkHolder} BEFORE descending, and to the finished copy on
 * completion. A backedge therefore materializes as a published link holder
 * in the copy's reference field (the adopted holder protocol: {@link
 * Thunk#linkHolder} to allocate, {@link Thunk#publish} to publish with a
 * release store, {@link Thunk#derefLinkHolder} to resolve, {@link
 * Thunk#isLinkHolder} to test). Copies built with {@link Con#make} keep the
 * SAME canonical {@link Info}. Without sharing there is no memo: repeats
 * are recopied and a cycle diverges until the explicit {@link
 * CompactGraphOps#MAX_TOTAL_STEPS} cap faults naming the cycle — never a
 * fake {@code <<loop>>} value.
 *
 * <p>Source-graph link holders that are already published (linker-built
 * static cycles) resolve through {@link Thunk#derefLinkHolder}; an
 * unpublished source holder faults loudly. Already-published ordinary
 * {@link Thunk#INDIRECTION} values enqueue their acquired payload as one
 * further {@code Visit}: each hop consumes the existing step budget and
 * retains its payload in the explicit work stack across resumes. State and
 * payload reads are not an atomic snapshot (the existing R3F-4 publication
 * contract applies). UNEVALUATED/BLACKHOLE thunks evaluate in place via
 * {@link #forceThunk} (see the eval-loop note above). Null, AP_STACK, raise closures and other
 * non-constructor indirectees reach the ordinary validation/refusal path,
 * as does any node the {@code closureSize#} rule refuses
 * (legacy descriptors, unknown lanes — the exact refusal text propagates).
 * Elided static scalars (see {@link CompactGraphOps#isEligibleStatic})
 * return the original untouched: no charge, no membership.
 *
 * <p>Placement reserves every validated copy's {@code closureSize#}
 * words parent-first (at {@code Visit}, after validation and before any
 * child places) against the storage's per-group nursery cursors, growing
 * the region by the pinned unclamped {@code allocateForCompact} append when
 * no group admits the node: routine full capacity grows, never refuses. A
 * fault rolls the session's logical words and members back while committed
 * physical growth and consumed cursor words persist as holes (the native
 * no-copy-transaction), and roots nothing: the result stays null and no
 * unpublished holder escapes, because staged holders are reachable only
 * from the dropped session.
 *
 * <p>A session is driven by one thread; it is not thread-safe.
 */
public final class CompactCopySession {
  // See Note [B3 Compact-Comb-Continuation Hot-Path Budget] in
  // CompactBlockOps: the per-frame/session entries (advance, execute,
  // executeVisit, executeBuild, readFields, finish) stay under the 325B
  // C2 inline budget with zero hot string concatenation; every refusal
  // message builder plus the per-shape lane dispatch (extractLanes)
  // lives out of line below. The eliminated temps (per-build child
  // array, per-node closure-slot copy) change no copy or refusal
  // semantics: pops still arrive in ascending closure-slot order.
  private final CompactGraphStorage storage;
  private final Object root;
  private final boolean sharing;
  /** Calling fiber for thunk forcing, or null on the fiber-less legacy ctor. */
  private final Fiber fiber;
  /** True when the fault is the pinned cannot-compact-functions refusal. */
  private boolean functionFault;
  /** Raise propagated from a forced thunk's evaluation, or null. */
  private HsException evalRaised;
  private final ArrayDeque<Frame> work = new ArrayDeque<>();
  private final ArrayDeque<Object> values = new ArrayDeque<>();
  /** Source identity to staged holder or finished copy; null without sharing. */
  private final IdentityHashMap<Object, Object> memo;
  private final ArrayList<Thunk> holders = new ArrayList<>();
  private final ArrayList<Con> added = new ArrayList<>();
  private final long startUsed;
  private long totalSteps;
  private boolean started;
  private boolean terminal;
  private boolean faulted;
  private String faultMessage;
  private Object result;

  /**
   * @param storage the attached region state to copy into; non-null
   * @param root the value to copy; validated during {@link #advance}
   * @param sharing whether repeats share one copy (memo) or are recopied
   */
  public CompactCopySession(CompactGraphStorage storage, Object root, boolean sharing) {
    this(storage, root, sharing, null);
  }

  /**
   * @param fiber the calling fiber whose context thunk forcing observes
   *     (checking mode), or null to refuse unevaluated thunks as before
   */
  public CompactCopySession(CompactGraphStorage storage, Object root, boolean sharing, Fiber fiber) {
    if (storage == null) {
      throw new NullPointerException("CompactCopySession storage");
    }
    this.storage = storage;
    this.root = root;
    this.sharing = sharing;
    this.fiber = fiber;
    this.memo = sharing ? new IdentityHashMap<>() : null;
    this.startUsed = storage.usedWords();
  }

  /** Whether the fault is the pinned cannot-compact-functions refusal. */
  boolean isFunctionFault() {
    return functionFault;
  }

  /** Raise propagated from a forced thunk's evaluation, or null. */
  HsException evalRaised() {
    return evalRaised;
  }

  /** Whether this session memoizes shared subvalues. */
  public boolean sharing() {
    return sharing;
  }

  /** Whether the session finished (copied or faulted). */
  public boolean isTerminal() {
    return terminal;
  }

  /** Whether the session faulted (meaningful once terminal). */
  public boolean isFault() {
    return faulted;
  }

  /** The fault diagnostic, or null when the session did not fault. */
  public String faultMessage() {
    return faultMessage;
  }

  /** The copied root, or null when the session faulted. */
  public Object result() {
    return result;
  }

  /** The total number of frames executed so far. */
  public long totalSteps() {
    return totalSteps;
  }

  /**
   * Execute at most {@code maxSteps} frames.
   *
   * @return the next suspension, or null when the session is terminal
   */
  public CompactCopyResume advance(int maxSteps) {
    if (maxSteps <= 0) {
      throw new IllegalArgumentException("advance requires a positive step bound");
    }
    if (terminal) {
      return null;
    }
    if (!started) {
      started = true;
      work.push(new Visit(root));
    }
    int budget = maxSteps;
    while (budget > 0 && !work.isEmpty() && !terminal) {
      Frame frame = work.pop();
      budget--;
      totalSteps++;
      if (totalSteps > CompactGraphOps.MAX_TOTAL_STEPS) {
        fault(divergedMessage());
        break;
      }
      execute(frame);
    }
    if (terminal) {
      return null;
    }
    if (work.isEmpty()) {
      finish();
      return null;
    }
    return new CompactCopyResume(this);
  }

  private String divergedMessage() {
    if (sharing) {
      return "REFUSED: compact graph copy exceeded " + CompactGraphOps.MAX_TOTAL_STEPS
          + " total steps with sharing";
    }
    return "REFUSED: compact graph copy diverged past " + CompactGraphOps.MAX_TOTAL_STEPS
        + " steps without FLAG_SHARING (repeats are recopied, so a cycle diverges;"
        + " copy with sharing or break the cycle)";
  }

  /** A work-stack frame. */
  private interface Frame {}

  /** Copy the value at {@code node} and push exactly one value. */
  private record Visit(Object node) implements Frame {}

  /** Assemble one finished copy from the value stack. */
  private static final class Build implements Frame {
    final Con src;
    /** Staged holder to publish, or null without sharing. */
    final Thunk holder;
    final long[] words;
    /** Reference template: payload slots pre-filled, closure slots pending. */
    final Object[] refs;
    /** Source field index per reference slot. */
    final int[] refField;
    /** Whether each reference slot holds a closure to copy. */
    final boolean[] refIsClosure;
    /** Closure children to pop from the value stack, in field order. */
    final int childCount;

    Build(Con src, Thunk holder, long[] words, Object[] refs, int[] refField,
        boolean[] refIsClosure, int childCount) {
      this.src = src;
      this.holder = holder;
      this.words = words;
      this.refs = refs;
      this.refField = refField;
      this.refIsClosure = refIsClosure;
      this.childCount = childCount;
    }
  }

  /** Per-shape word/reference lanes, freshly allocated per copied node. */
  private record Lanes(long[] words, Object[] refs) {}

  /** Per-node field read: storage arrays plus descriptor classification. */
  private static final class Fields {
    final long[] words;
    final Object[] refs;
    final int[] refField;
    final boolean[] refIsClosure;
    /** Number of reference slots holding closures (popped in ascending slot order). */
    final int childCount;

    Fields(long[] words, Object[] refs, int[] refField, boolean[] refIsClosure,
        int childCount) {
      this.words = words;
      this.refs = refs;
      this.refField = refField;
      this.refIsClosure = refIsClosure;
      this.childCount = childCount;
    }
  }

  private void execute(Frame frame) {
    if (frame instanceof Visit visit) {
      executeVisit(visit);
    } else if (frame instanceof ArrayBuild arrayBuild) {
      executeBuildArray(arrayBuild);
    } else {
      executeBuild((Build) frame);
    }
  }

  /** Assemble one finished HsArray copy from the value stack (W297). */
  private static final class ArrayBuild implements Frame {
    final HsArray src;
    /** Staged holder to publish, or null without sharing. */
    final Thunk holder;
    final int childCount;

    ArrayBuild(HsArray src, Thunk holder, int childCount) {
      this.src = src;
      this.holder = holder;
      this.childCount = childCount;
    }
  }

  // Pinned CompactionFailed display payloads (same CP-2 placeholder shape
  // as CompactGraphOps): recorded via evalRaised so faultSessionFault
  // delivers the rc=1 uncaught rendering, exactly like the function arm.
  private static final Con MUTABLE_PLACEHOLDER = new Con.C0(Info.constructor(
      "ghc-internal:GHC.Internal.IO.Exception.CompactionFailed:\n\n"
          + "compaction failed: cannot compact mutable objects", 1, new byte[0]));
  private static final Con PINNED_PLACEHOLDER = new Con.C0(Info.constructor(
      "ghc-internal:GHC.Internal.IO.Exception.CompactionFailed:\n\n"
          + "compaction failed: cannot compact pinned objects", 1, new byte[0]));

  /** Copy one frozen unpinned ByteArray (ARR_WORDS); refuse pinned/mutable. */
  private void visitByteArray(ByteArray bytes) {
    if (sharing && memo.containsKey(bytes)) {
      values.push(memo.get(bytes));
      return;
    }
    if (bytes.isPinned()) {
      faultPinnedCarrier(bytes);
      return;
    }
    if (!bytes.isFrozen()) {
      faultMutableCarrier(bytes);
      return;
    }
    storage.place(2L + (bytes.length() + 7L) / 8L);
    final ByteArray copy;
    try {
      copy = bytes.freezeCopy();
    } catch (RuntimeException refused) {
      faultByteArrayCopy(bytes, refused);
      return;
    }
    if (sharing) {
      memo.put(bytes, copy);
    }
    values.push(copy);
  }

  /** Stage one frozen HsArray copy; elements rejoin as ordinary Visits. */
  private void visitArray(HsArray array) {
    if (sharing && memo.containsKey(array)) {
      values.push(memo.get(array));
      return;
    }
    if (!array.isFrozen()) {
      faultMutableCarrier(array);
      return;
    }
    int n = array.length();
    Object[] elems = new Object[n];
    for (int i = 0; i < n; i++) {
      elems[i] = array.read(i);
      if (elems[i] == null) {
        faultArrayNull(array, i);
        return;
      }
    }
    storage.place(3L + n);
    Thunk holder = null;
    if (sharing) {
      holder = Thunk.linkHolder();
      holders.add(holder);
      memo.put(array, holder);
    }
    work.push(new ArrayBuild(array, holder, n));
    for (int j = n - 1; j >= 0; j--) {
      work.push(new Visit(elems[j]));
    }
  }

  private void executeBuildArray(ArrayBuild build) {
    if (values.size() < build.childCount) {
      faultArrayBuildUnderflow(build);
      return;
    }
    Object[] copied = new Object[build.childCount];
    for (int j = build.childCount - 1; j >= 0; j--) {
      copied[j] = values.pop();
    }
    HsArray copy = new HsArray(build.childCount);
    for (int j = 0; j < copied.length; j++) {
      copy.write(j, copied[j]);
    }
    copy.unsafeFreeze();
    if (build.holder != null) {
      build.holder.publish(copy);
      memo.put(build.src, copy);
    }
    values.push(copy);
  }

  private void faultMutableCarrier(Object node) {
    evalRaised = new HsException(HsException.USER, MUTABLE_PLACEHOLDER);
    fault("REFUSED: compact graph copy of a mutable "
        + node.getClass().getSimpleName()
        + " closure (compact regions are immutable; pinned/mutable closures cannot be members)");
  }

  private void faultPinnedCarrier(ByteArray bytes) {
    evalRaised = new HsException(HsException.USER, PINNED_PLACEHOLDER);
    fault("REFUSED: compact graph copy of a pinned ByteArray closure"
        + " (compact regions are immutable; pinned/mutable closures cannot be members)");
  }

  private void faultByteArrayCopy(ByteArray bytes, RuntimeException refused) {
    fault("REFUSED: compact graph copy of ByteArray " + bytes.length()
        + " bytes: " + refused.getMessage());
  }

  private void faultArrayNull(HsArray array, int index) {
    fault("REFUSED: compact graph copy of HsArray length " + array.length()
        + ": null element at index " + index);
  }

  private void faultArrayBuildUnderflow(ArrayBuild build) {
    fault("REFUSED: compact graph copy internal error: value stack underflow at HsArray length "
        + build.src.length());
  }

  private void executeVisit(Visit visit) {
    Object node = visit.node;
    if (Thunk.isLinkHolder(node)) {
      Object resolved = Thunk.derefLinkHolder(node);
      if (resolved == node) {
        faultVisitUnpublished();
        return;
      }
      node = resolved;
    }
    if (node instanceof Thunk thunk) {
      if (thunk.stateAcquire() == Thunk.INDIRECTION) {
        Object payload = thunk.payload();
        work.push(new Visit(payload));
        return;
      }
      // Pinned eval loop: evaluate the component, then re-Visit its WHNF
      // through this same classification (memo/region/static gates included).
      Object forced = forceThunk(thunk);
      if (!faulted) {
        work.push(new Visit(forced));
      }
      return;
    }
    if (isFunctionValue(node)) {
      faultFunction();
      return;
    }
    // Note [W297 Compact Array/ByteArray Carriers]: pinned rts/Compact.cmm
    // copies ARR_WORDS (unpinned) and MUT_ARR_PTRS_FROZEN_* closures, and
    // refuses pinned ARR_WORDS / every mutable carrier (MVAR, TVAR,
    // MUT_VAR, mutable arrays, WEAK) with the pinned CompactionFailed
    // raises. Frozen ByteArray/HsArray carriers therefore copy here;
    // mutable/pinned/unsupported carriers fail closed the same way.
    if (node instanceof ByteArray bytes) {
      visitByteArray(bytes);
      return;
    }
    if (node instanceof HsArray array) {
      visitArray(array);
      return;
    }
    if (node instanceof MutVar || node instanceof MVar || node instanceof TVar
        || node instanceof Weak || node instanceof NativeSegment
        || node instanceof java.lang.foreign.MemorySegment) {
      faultMutableCarrier(node);
      return;
    }
    if (!(node instanceof Con con)) {
      faultVisitNonCon(node);
      return;
    }
    if (sharing && memo.containsKey(con)) {
      values.push(memo.get(con));
      return;
    }
    if (CompactGraphOps.regionOf(con) == storage.region()) {
      values.push(con);
      return;
    }
    if (CompactGraphOps.isEligibleStatic(con)) {
      values.push(con);
      return;
    }
    final long sizeWords;
    try {
      sizeWords = HeapClosureOps.constructorSizeWords(con.info);
    } catch (IllegalStateException refused) {
      faultVisitSize(con, refused.getMessage());
      return;
    }
    Fields fields = readFields(con);
    if (fields == null) {
      return;
    }
    stageVisit(con, sizeWords, fields);
  }

  /**
   * Outlined commit phase for {@link #executeVisit} (See Note [B3
   * Compact-Comb-Continuation Hot-Path Budget]): parent-first placement,
   * holder staging, and child-visit publishing live here, so the
   * validate/classify entry stays under the inline budget. Semantics
   * match the inline sequence exactly.
   */
  private void stageVisit(Con con, long sizeWords, Fields fields) {
    // Parent-first placement (pinned rts/Compact.cmm:242-267): a validated
    // node reserves its words BEFORE any child places, so mixed
    // fragmentation matches native. Grows the region when full; a resource
    // failure propagates with this request unpublished.
    storage.place(sizeWords);
    Thunk holder = null;
    if (sharing) {
      holder = Thunk.linkHolder();
      holders.add(holder);
      memo.put(con, holder);
    }
    work.push(new Build(con, holder, fields.words, fields.refs, fields.refField,
        fields.refIsClosure, fields.childCount));
    for (int j = fields.refs.length - 1; j >= 0; j--) {
      if (fields.refIsClosure[j]) {
        work.push(new Visit(fields.refs[j]));
      }
    }
  }

  /**
   * Read one node's storage arrays and classify reference slots. Only runs
   * after {@code closureSize#} admitted the node, so the descriptor is a
   * {@code CONSTRUCTOR} with manifest semantic tags; the size rule itself is
   * never duplicated here.
   *
   * @return the field read, or null after faulting loudly
   */
  private Fields readFields(Con con) {
    Info info = con.info;
    int fieldCount = info.fieldCount();
    int wantWords = 0;
    int wantRefs = 0;
    for (int i = 0; i < fieldCount; i++) {
      if (Abi.isWord(info.fieldRep(i))) {
        wantWords++;
      } else {
        wantRefs++;
      }
    }
    Lanes lanes = extractLanes(con, wantWords, wantRefs);
    if (lanes == null) {
      return null;
    }
    long[] words = lanes.words();
    Object[] refs = lanes.refs();
    if (words.length != wantWords || refs.length != wantRefs) {
      faultLanesDisagree(con);
      return null;
    }
    int[] refField = new int[wantRefs];
    boolean[] refIsClosure = new boolean[wantRefs];
    int slot = 0;
    for (int i = 0; i < fieldCount; i++) {
      if (!Abi.isWord(info.fieldRep(i))) {
        refField[slot] = i;
        refIsClosure[slot] = info.fieldIsClosure(i);
        slot++;
      }
    }
    int kids = 0;
    for (int j = 0; j < wantRefs; j++) {
      if (!refIsClosure[j]) {
        continue;
      }
      if (refs[j] == null) {
        faultNullClosure(con, refField[j]);
        return null;
      }
      kids++;
    }
    return new Fields(words, refs, refField, refIsClosure, kids);
  }

  private void executeBuild(Build build) {
    if (values.size() < build.childCount) {
      faultBuildUnderflow(build);
      return;
    }
    // The value stack top holds the last closure slot's copy: pops arrive
    // in descending slot order, so assigning them while scanning the slots
    // in the same direction needs no intermediate child array. The lanes
    // array is freshly built per node above and never shared, so it fills
    // in place with no defensive clone.
    Object[] refs = build.refs;
    for (int j = refs.length - 1; j >= 0; j--) {
      if (build.refIsClosure[j]) {
        refs[j] = values.pop();
      }
    }
    // Always a fresh CompactOwned carrier (never a shared INTLIKE/CHARLIKE
    // box): the published, memoized, and recorded copy is exactly the member
    // the storage owns, so compactContains#/regionOf see the same object.
    Con owned = Con.makeOwned(build.src.info, build.words, refs, storage.region());
    storage.addMember(owned);
    added.add(owned);
    if (build.holder != null) {
      build.holder.publish(owned);
      memo.put(build.src, owned);
    }
    values.push(owned);
  }

  private void finish() {
    if (values.size() != 1) {
      faultFinishValues(values.size());
      return;
    }
    for (Thunk holder : holders) {
      if (holder.stateAcquire() != Thunk.INDIRECTION || holder.payload() == null) {
        faultFinishHolder();
        return;
      }
    }
    result = values.pop();
    terminal = true;
  }

  private void fault(String message) {
    if (terminal) {
      return;
    }
    faulted = true;
    faultMessage = message;
    terminal = true;
    storage.rollbackTo(startUsed, added);
    added.clear();
    work.clear();
    values.clear();
    if (memo != null) {
      memo.clear();
    }
  }

  private static String describeCon(Con con) {
    Info info = con.info;
    return info == null ? "a constructor with no descriptor" : "constructor " + info.name;
  }

  private static String describeThunk(Thunk thunk) {
    return thunk.info == null ? "with no descriptor" : thunk.info.name;
  }

  /**
   * Cold refusal builders for the hot entries above (See Note [B3
   * Compact-Comb-Continuation Hot-Path Budget]): every string concatenation
   * site lives here, so the per-frame entries stay branch-lean with zero
   * invokedynamic string concatenation. Diagnostics match the historical
   * entries exactly.
   */
  private void faultVisitUnpublished() {
    fault("REFUSED: compact graph copy met an unpublished link holder"
        + " (linking protocol violation)");
  }

  private void faultVisitThunk(Thunk thunk) {
    fault("REFUSED: compact graph copy of unevaluated thunk " + describeThunk(thunk)
        + " (no calling fiber to evaluate under)");
  }

  /**
   * Synchronous WHNF drive for one unevaluated component (pinned
   * {@code rts/Compact.cmm} eval loop): enter {@code thunk} on a fresh
   * standalone sub-fiber under {@link Stop} + {@link ReEnter} (the
   * {@code MallocOps.forceThunk} upcall shape) and run the dispatcher to a
   * terminal status. The thunk cell itself is the shared heap object, so a
   * successful evaluation publishes exactly as a same-thread ENTER would;
   * the sub-fiber stack is discarded after. Fail-closed target-defined
   * partiality: BLOCK/YIELD/FAULT terminal statuses and Java-level failures
   * refuse the copy (native blocks the calling thread); a Haskell raise
   * from the evaluation propagates via {@link #evalRaised}. Without a
   * calling fiber the historical unevaluated-thunk refusal stands.
   *
   * @return the forced WHNF value, or null after faulting (check {@link #isFault})
   */
  private Object forceThunk(Thunk thunk) {
    if (fiber == null) {
      faultVisitThunk(thunk);
      return null;
    }
    final int rc;
    final Fiber sub;
    try {
      sub = new Fiber(Long.MAX_VALUE / 4, 1 << 26, fiber.checking);
      sub.pushInfo(Stop.frame(0, 1));
      sub.r[0] = thunk;
      sub.next = ReEnter.frame();
      rc = Dispatcher.run(sub);
    } catch (RuntimeException | AssertionError failure) {
      // Guest code escaping the drive as a Java failure (including the
      // never-entered sentinel shape) refuses the copy fail-closed; host
      // resource signals (OOM and friends) still propagate.
      faultEvalFailed(thunk, failure);
      return null;
    }
    if (sub.raised != null) {
      evalRaised = sub.raised;
      faultEvalRaised(thunk);
      return null;
    }
    if (rc != Abi.DONE) {
      faultEvalBlocked(thunk, rc);
      return null;
    }
    return sub.r[0];
  }

  /** Cold function-shape predicate: PAP closures and bare FUNCTION infos. */
  private static boolean isFunctionValue(Object node) {
    return node instanceof Pap
        || (node instanceof Info info && info.kind == Abi.FUNCTION);
  }

  /** Pinned cannot-compact-functions refusal (see {@link #isFunctionFault}). */
  private void faultFunction() {
    functionFault = true;
    fault("REFUSED: compaction failed: cannot compact functions");
  }

  private void faultEvalRaised(Thunk thunk) {
    fault("REFUSED: compact graph copy: evaluation of thunk " + describeThunk(thunk)
        + " raised " + evalRaised);
  }

  private void faultEvalBlocked(Thunk thunk, int rc) {
    fault("REFUSED: compact graph copy: evaluation of thunk " + describeThunk(thunk)
        + " did not reach WHNF (sub-fiber status " + rc
        + "; blocking components refuse: grow nothing, copy nothing)");
  }

  private void faultEvalFailed(Thunk thunk, Throwable failure) {
    fault("REFUSED: compact graph copy: evaluation of unevaluated thunk " + describeThunk(thunk)
        + " failed in the sub-fiber drive: " + failure);
  }

  private void faultVisitNonCon(Object node) {
    fault("REFUSED: compact graph copy of a non-constructor value ("
        + (node == null ? "null" : node.getClass().getName())
        + "); copies evaluated ordinary constructors only");
  }

  private void faultVisitSize(Con con, String detail) {
    fault("REFUSED: compact graph copy of " + describeCon(con) + ": " + detail);
  }

  private void faultLanesDisagree(Con con) {
    fault("REFUSED: compact graph copy of " + describeCon(con)
        + ": descriptor disagrees with storage");
  }

  private void faultNullClosure(Con con, int field) {
    fault("REFUSED: compact graph copy of " + describeCon(con)
        + ": null reference in closure field " + field);
  }

  private void faultUnknownShape(Con con) {
    fault("REFUSED: compact graph copy of " + describeCon(con)
        + ": unknown constructor shape " + con.getClass().getName());
  }

  private void faultBuildUnderflow(Build build) {
    fault("REFUSED: compact graph copy internal error: value stack underflow at "
        + describeCon(build.src));
  }

  private void faultFinishValues(int size) {
    fault("REFUSED: compact graph copy internal error: finished with " + size + " values");
  }

  private void faultFinishHolder() {
    fault("REFUSED: compact graph copy internal error: an unpublished link holder escaped");
  }

  /**
   * Outlined per-shape lane dispatch for {@link #readFields} (See Note [B3
   * Compact-Comb-Continuation Hot-Path Budget]): the whole constructor-shape
   * switch lives here, so the per-node entry keeps only the descriptor-size
   * validation and the closure-slot classification. Returns null after
   * faulting on an unknown shape or a short ConN read; every other shape
   * returns its fresh lanes.
   */
  private Lanes extractLanes(Con con, int wantWords, int wantRefs) {
    switch (con) {
      case Con.C0 _ -> {
        return new Lanes(new long[0], new Object[0]);
      }
      case Con.W1 c -> {
        return new Lanes(new long[] {c.w0}, new Object[0]);
      }
      case Con.W2 c -> {
        return new Lanes(new long[] {c.w0, c.w1}, new Object[0]);
      }
      case Con.W3 c -> {
        return new Lanes(new long[] {c.w0, c.w1, c.w2}, new Object[0]);
      }
      case Con.W4 c -> {
        return new Lanes(new long[] {c.w0, c.w1, c.w2, c.w3}, new Object[0]);
      }
      case Con.R1 c -> {
        return new Lanes(new long[0], new Object[] {c.r0});
      }
      case Con.R2 c -> {
        return new Lanes(new long[0], new Object[] {c.r0, c.r1});
      }
      case Con.TmcR2 c -> {
        // A sealed TMC spine copies exactly like R2: same Info, same two
        // fields. The region copy is a fresh CompactOwned.R2 (final
        // fields), so TMC-ness never survives into the region.
        return new Lanes(new long[0], new Object[] {c.r0, c.r1});
      }
      case Con.W1R1 c -> {
        return new Lanes(new long[] {c.w0}, new Object[] {c.r0});
      }
      case Con.R3 c -> {
        return new Lanes(new long[0], new Object[] {c.r0, c.r1, c.r2});
      }
      case Con.R4 c -> {
        return new Lanes(new long[0], new Object[] {c.r0, c.r1, c.r2, c.r3});
      }
      case Con.W1R2 c -> {
        return new Lanes(new long[] {c.w0}, new Object[] {c.r0, c.r1});
      }
      case Con.W1R3 c -> {
        return new Lanes(new long[] {c.w0}, new Object[] {c.r0, c.r1, c.r2});
      }
      case Con.W1R4 c -> {
        return new Lanes(new long[] {c.w0}, new Object[] {c.r0, c.r1, c.r2, c.r3});
      }
      case Con.W2R1 c -> {
        return new Lanes(new long[] {c.w0, c.w1}, new Object[] {c.r0});
      }
      case Con.W2R2 c -> {
        return new Lanes(new long[] {c.w0, c.w1}, new Object[] {c.r0, c.r1});
      }
      case Con.W2R3 c -> {
        return new Lanes(new long[] {c.w0, c.w1}, new Object[] {c.r0, c.r1, c.r2});
      }
      case Con.W3R1 c -> {
        return new Lanes(new long[] {c.w0, c.w1, c.w2}, new Object[] {c.r0});
      }
      case Con.R5 c -> {
        return new Lanes(new long[0], new Object[] {c.r0, c.r1, c.r2, c.r3, c.r4});
      }
      case Con.R6 c -> {
        return new Lanes(new long[0], new Object[] {c.r0, c.r1, c.r2, c.r3, c.r4, c.r5});
      }
      case Con.R7 c -> {
        return new Lanes(new long[0], new Object[] {c.r0, c.r1, c.r2, c.r3, c.r4, c.r5, c.r6});
      }
      case Con.R8 c -> {
        return new Lanes(
            new long[0], new Object[] {c.r0, c.r1, c.r2, c.r3, c.r4, c.r5, c.r6, c.r7});
      }
      case Con.ConN c -> {
        long[] words = new long[wantWords];
        Object[] refs = new Object[wantRefs];
        try {
          for (int i = 0; i < wantWords; i++) {
            words[i] = c.w(i);
          }
          for (int i = 0; i < wantRefs; i++) {
            refs[i] = c.r(i);
          }
        } catch (IndexOutOfBoundsException e) {
          faultLanesDisagree(con);
          return null;
        }
        return new Lanes(words, refs);
      }
      default -> {
        faultUnknownShape(con);
        return null;
      }
    }
  }
}
