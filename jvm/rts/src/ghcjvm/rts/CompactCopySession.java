// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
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
 * contract applies). UNEVALUATED/BLACKHOLE thunks still refuse: no ENTER or
 * reclamation is attempted. Null, AP_STACK, raise closures and other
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
  private final CompactGraphStorage storage;
  private final Object root;
  private final boolean sharing;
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
    if (storage == null) {
      throw new NullPointerException("CompactCopySession storage");
    }
    this.storage = storage;
    this.root = root;
    this.sharing = sharing;
    this.memo = sharing ? new IdentityHashMap<>() : null;
    this.startUsed = storage.usedWords();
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

  /** Per-node field read: storage arrays plus descriptor classification. */
  private static final class Fields {
    final long[] words;
    final Object[] refs;
    final int[] refField;
    final boolean[] refIsClosure;
    /** Reference slots holding closures, in field order. */
    final int[] closureSlots;

    Fields(long[] words, Object[] refs, int[] refField, boolean[] refIsClosure,
        int[] closureSlots) {
      this.words = words;
      this.refs = refs;
      this.refField = refField;
      this.refIsClosure = refIsClosure;
      this.closureSlots = closureSlots;
    }
  }

  private void execute(Frame frame) {
    if (frame instanceof Visit visit) {
      executeVisit(visit);
    } else {
      executeBuild((Build) frame);
    }
  }

  private void executeVisit(Visit visit) {
    Object node = visit.node;
    if (Thunk.isLinkHolder(node)) {
      Object resolved = Thunk.derefLinkHolder(node);
      if (resolved == node) {
        fault("REFUSED: compact graph copy met an unpublished link holder"
            + " (linking protocol violation)");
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
      fault("REFUSED: compact graph copy of unevaluated thunk " + describeThunk(thunk)
          + " (explicit partial: ordinary thunks refuse until a real ENTER continuation exists)");
      return;
    }
    if (!(node instanceof Con con)) {
      fault("REFUSED: compact graph copy of a non-constructor value ("
          + (node == null ? "null" : node.getClass().getName())
          + "); copies evaluated ordinary constructors only");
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
      fault("REFUSED: compact graph copy of " + describeCon(con) + ": " + refused.getMessage());
      return;
    }
    Fields fields = readFields(con);
    if (fields == null) {
      return;
    }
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
        fields.refIsClosure, fields.closureSlots.length));
    for (int i = fields.closureSlots.length - 1; i >= 0; i--) {
      work.push(new Visit(fields.refs[fields.closureSlots[i]]));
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
    long[] words;
    Object[] refs;
    switch (con) {
      case Con.C0 _ -> {
        words = new long[0];
        refs = new Object[0];
      }
      case Con.W1 c -> {
        words = new long[] {c.w0};
        refs = new Object[0];
      }
      case Con.W2 c -> {
        words = new long[] {c.w0, c.w1};
        refs = new Object[0];
      }
      case Con.W3 c -> {
        words = new long[] {c.w0, c.w1, c.w2};
        refs = new Object[0];
      }
      case Con.W4 c -> {
        words = new long[] {c.w0, c.w1, c.w2, c.w3};
        refs = new Object[0];
      }
      case Con.R1 c -> {
        words = new long[0];
        refs = new Object[] {c.r0};
      }
      case Con.R2 c -> {
        words = new long[0];
        refs = new Object[] {c.r0, c.r1};
      }
      case Con.TmcR2 c -> {
        // A sealed TMC spine copies exactly like R2: same Info, same two
        // fields. The region copy is a fresh CompactOwned.R2 (final
        // fields), so TMC-ness never survives into the region.
        words = new long[0];
        refs = new Object[] {c.r0, c.r1};
      }
      case Con.W1R1 c -> {
        words = new long[] {c.w0};
        refs = new Object[] {c.r0};
      }
      case Con.R3 c -> {
        words = new long[0];
        refs = new Object[] {c.r0, c.r1, c.r2};
      }
      case Con.R4 c -> {
        words = new long[0];
        refs = new Object[] {c.r0, c.r1, c.r2, c.r3};
      }
      case Con.W1R2 c -> {
        words = new long[] {c.w0};
        refs = new Object[] {c.r0, c.r1};
      }
      case Con.W1R3 c -> {
        words = new long[] {c.w0};
        refs = new Object[] {c.r0, c.r1, c.r2};
      }
      case Con.W1R4 c -> {
        words = new long[] {c.w0};
        refs = new Object[] {c.r0, c.r1, c.r2, c.r3};
      }
      case Con.W2R1 c -> {
        words = new long[] {c.w0, c.w1};
        refs = new Object[] {c.r0};
      }
      case Con.W2R2 c -> {
        words = new long[] {c.w0, c.w1};
        refs = new Object[] {c.r0, c.r1};
      }
      case Con.W2R3 c -> {
        words = new long[] {c.w0, c.w1};
        refs = new Object[] {c.r0, c.r1, c.r2};
      }
      case Con.W3R1 c -> {
        words = new long[] {c.w0, c.w1, c.w2};
        refs = new Object[] {c.r0};
      }
      case Con.R5 c -> {
        words = new long[0];
        refs = new Object[] {c.r0, c.r1, c.r2, c.r3, c.r4};
      }
      case Con.R6 c -> {
        words = new long[0];
        refs = new Object[] {c.r0, c.r1, c.r2, c.r3, c.r4, c.r5};
      }
      case Con.R7 c -> {
        words = new long[0];
        refs = new Object[] {c.r0, c.r1, c.r2, c.r3, c.r4, c.r5, c.r6};
      }
      case Con.R8 c -> {
        words = new long[0];
        refs = new Object[] {c.r0, c.r1, c.r2, c.r3, c.r4, c.r5, c.r6, c.r7};
      }
      case Con.ConN c -> {
        words = new long[wantWords];
        refs = new Object[wantRefs];
        try {
          for (int i = 0; i < wantWords; i++) {
            words[i] = c.w(i);
          }
          for (int i = 0; i < wantRefs; i++) {
            refs[i] = c.r(i);
          }
        } catch (IndexOutOfBoundsException e) {
          fault("REFUSED: compact graph copy of " + describeCon(con)
              + ": descriptor disagrees with storage");
          return null;
        }
      }
      default -> {
        fault("REFUSED: compact graph copy of " + describeCon(con)
            + ": unknown constructor shape " + con.getClass().getName());
        return null;
      }
    }
    if (words.length != wantWords || refs.length != wantRefs) {
      fault("REFUSED: compact graph copy of " + describeCon(con)
          + ": descriptor disagrees with storage");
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
    int[] closureSlots = new int[wantRefs];
    int kids = 0;
    for (int j = 0; j < wantRefs; j++) {
      if (!refIsClosure[j]) {
        continue;
      }
      if (refs[j] == null) {
        fault("REFUSED: compact graph copy of " + describeCon(con)
            + ": null reference in closure field " + refField[j]);
        return null;
      }
      closureSlots[kids++] = j;
    }
    return new Fields(words, refs, refField, refIsClosure, Arrays.copyOf(closureSlots, kids));
  }

  private void executeBuild(Build build) {
    if (values.size() < build.childCount) {
      fault("REFUSED: compact graph copy internal error: value stack underflow at "
          + describeCon(build.src));
      return;
    }
    Object[] kids = new Object[build.childCount];
    for (int i = build.childCount - 1; i >= 0; i--) {
      kids[i] = values.pop();
    }
    Object[] refs = build.refs.clone();
    int next = 0;
    for (int j = 0; j < refs.length; j++) {
      if (build.refIsClosure[j]) {
        refs[j] = kids[next++];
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
      fault("REFUSED: compact graph copy internal error: finished with " + values.size()
          + " values");
      return;
    }
    for (Thunk holder : holders) {
      if (holder.stateAcquire() != Thunk.INDIRECTION || holder.payload() == null) {
        fault("REFUSED: compact graph copy internal error: an unpublished link holder escaped");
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
}
