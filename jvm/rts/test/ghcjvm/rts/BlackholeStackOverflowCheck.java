// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W1.7-R3 R3-2 (reviewer P2 shape): a stack overflow inside a thunk must not
 * permanently poison it. GHC delivers stack overflow asynchronously and
 * freezes updatees ({@code Threads.c:579}); here the unwind reverts the
 * black hole (base behavior), so re-forcing with more stack re-runs the
 * body and yields the value instead of re-raising {@code StackOverflow}
 * forever. Red while {@link ThunkUpdate} routes the overflow through
 * {@code publishRaise}.
 *
 * <p>The deep case pins the routing choice: the body runs two blocks; the
 * first pushes a data frame that rewrites the result (42 to 1042) and the
 * second overflows above it. Frames above the {@code <update>} are already
 * sync-popped when {@link ThunkUpdate} sees the raise, so a ThunkUpdate-local
 * async freeze would resume the second block without its continuation and
 * yield 42. The revert re-runs the whole body (count 2) and yields 1042,
 * which is correct for every shape.
 */
public final class BlackholeStackOverflowCheck {
  private BlackholeStackOverflowCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    overflowThenReforce(false);
    overflowThenReforce(true);
    apChunkOverflowAtEntry();
    apChunkCompletesAfterOverflow();
    apChunkExactFitCompletes();
    apChunkOneOverRaisesAtEntry();
    apChunkSpillBoundary();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("blackhole-stack-overflow-cases " + passed);
  }

  private static void overflowThenReforce(boolean deep) {
    String tag = deep ? "deep" : "shallow";
    Con value = con42();
    Con big = con1042();
    CountingBody body = new CountingBody(value, big, deep);
    Con want = deep ? big : value;

    Fiber tight = new Fiber(Abi.DEFAULT_FUEL, 48, false);
    tight.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(tight, h.self(), Abi.UNMASKED)) {
      check("stack-overflow: " + tag + " catch push", false, "reserve failed");
      return;
    }
    Thunk t = new Thunk(body.entry());
    tight.next = new EnterThunk(t).entry();
    int st1 = Dispatcher.run(tight);
    check("stack-overflow: " + tag + " force raises to handler",
        st1 == Abi.DONE && h.got == RtsExceptions.stackOverflow(),
        "st=" + st1 + " got=" + h.got);
    check("stack-overflow: " + tag + " thunk not poisoned with re-raise",
        !(t.payload() instanceof Thunk.RaiseClosure),
        "payload=" + t.payload());
    check("stack-overflow: " + tag + " thunk reverted",
        t.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + t.stateAcquire());

    Fiber roomy = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    roomy.pushInfo(Stop.frame(0, 0));
    roomy.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(roomy);
    check("stack-overflow: " + tag + " re-force with more stack yields value",
        st2 == Abi.DONE && roomy.r[0] == want && body.count == 2,
        "st=" + st2 + " r0=" + roomy.r[0] + " count=" + body.count);
  }

  /**
   * R3F-7: a chunk that does not fit raises StackOverflow at entry with the
   * suspension intact. The ApStack holds a catch frame below a filler too big
   * for the tight fiber: the outer handler must see the overflow while the
   * restored catch stays silent. Red before the fix (mid-restore unwind lets
   * the restored catch handle it, and the thunk stays claimed).
   */
  private static void apChunkOverflowAtEntry() {
    Con val = con42();
    RecordingHandler inner = new RecordingHandler();
    ApStack.FrameSnap catchSnap = new ApStack.FrameSnap(
        CatchFrame.frame(), new long[] {Abi.UNMASKED}, new Object[] {inner.self()});
    Filler filler = new Filler();
    Object[] pads = new Object[Filler.REFS];
    java.util.Arrays.fill(pads, "pad");
    ApStack ap = new ApStack(List.of(
        catchSnap, new ApStack.FrameSnap(filler.self(), new long[0], pads)));
    Thunk t = new Thunk(new CountingBody(val, val, false).entry());
    if (!t.tryClaimForTest()) {
      check("stack-overflow: ap-chunk claim", false, "claim failed");
      return;
    }
    t.publishApStack(ap);
    Fiber tight = new Fiber(Abi.DEFAULT_FUEL, 16, false);
    tight.pushInfo(Stop.frame(0, 0));
    RecordingHandler outer = new RecordingHandler();
    if (!CatchFrame.push(tight, outer.self(), Abi.UNMASKED)) {
      check("stack-overflow: ap-chunk catch push", false, "reserve failed");
      return;
    }
    tight.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(tight);
    check("stack-overflow: ap-chunk overflow reaches the outer handler",
        st == Abi.DONE && outer.got == RtsExceptions.stackOverflow(),
        "st=" + st + " got=" + outer.got + " fault=" + tight.faultMessage());
    check("stack-overflow: ap-chunk restored catch stays silent",
        inner.got == null, "inner=" + inner.got);
    check("stack-overflow: ap-chunk suspension intact after entry overflow",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == ap,
        "state=" + t.stateAcquire());
  }

  /**
   * R3F-7: after an entry overflow the same suspension completes on a roomy
   * fiber without re-running the body. Red before the fix (mid-restore
   * overflow reverts the thunk and discards the suspension, so the body
   * re-runs and the restored continuation never does).
   */
  private static void apChunkCompletesAfterOverflow() {
    Con val = con42();
    Filler filler = new Filler();
    Object[] pads = new Object[Filler.REFS];
    java.util.Arrays.fill(pads, "pad");
    K k = new K(val);
    ApStack ap = new ApStack(List.of(
        new ApStack.FrameSnap(filler.self(), new long[0], pads),
        new ApStack.FrameSnap(k.self(), new long[0], new Object[0])));
    CountingBody body = new CountingBody(val, val, false);
    Thunk t = new Thunk(body.entry());
    if (!t.tryClaimForTest()) {
      check("stack-overflow: ap-resume claim", false, "claim failed");
      return;
    }
    t.publishApStack(ap);
    Fiber tight = new Fiber(Abi.DEFAULT_FUEL, 16, false);
    tight.pushInfo(Stop.frame(0, 0));
    RecordingHandler outer = new RecordingHandler();
    if (!CatchFrame.push(tight, outer.self(), Abi.UNMASKED)) {
      check("stack-overflow: ap-resume catch push", false, "reserve failed");
      return;
    }
    tight.next = new EnterThunk(t).entry();
    int st1 = Dispatcher.run(tight);
    check("stack-overflow: ap-resume big chunk raises at entry",
        st1 == Abi.DONE && outer.got == RtsExceptions.stackOverflow(),
        "st=" + st1 + " got=" + outer.got + " fault=" + tight.faultMessage());
    check("stack-overflow: ap-resume overflowed chunk keeps its suspension",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == ap,
        "state=" + t.stateAcquire());
    Fiber roomy = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    roomy.pushInfo(Stop.frame(0, 0));
    roomy.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(roomy);
    check("stack-overflow: ap-resume roomy fiber resumes the suspension",
        st2 == Abi.DONE && roomy.r[0] == val && k.runs == 1 && filler.runs == 1
            && body.count == 0,
        "st=" + st2 + " r0=" + roomy.r[0] + " k=" + k.runs + " filler=" + filler.runs
            + " body=" + body.count + " fault=" + roomy.faultMessage());
  }

  /**
   * R3FU-2 oracle for the restore count: expected ref slots derived from the
   * snaps the test built (refs array length plus one Info slot per frame),
   * independent of {@link ApStack#refsToRestore}. Boundary limits derive
   * from this count, so a mutant that under-counts the restore (noinfo)
   * reserves too little and goes red instead of shifting the limit along
   * with the bug.
   */
  private static int shapeRefs(ApStack.FrameSnap... snaps) {
    int total = 0;
    for (ApStack.FrameSnap snap : snaps) {
      total += snap.refs.length + 1;
    }
    return total;
  }

  private static int checkedRefs(String tag, ApStack ap, ApStack.FrameSnap... snaps) {
    int refs = shapeRefs(snaps);
    check("stack-overflow: " + tag + " refsToRestore counts the Info slots",
        ap.refsToRestore() == refs,
        "refsToRestore=" + ap.refsToRestore() + " want=" + refs);
    return refs;
  }

  /**
   * R3FU-2: the pre-claim reserve counts chunk + UPDATE + spill headroom.
   * At exactly {@code depth + shape + 2 + 2} the chunk restores and
   * completes; pins the count from above (an over-count would raise here).
   * No catch frame: normal completion RETURNs past the entry depth, and
   * RETURN into {@code <catch>} faults by design.
   */
  private static void apChunkExactFitCompletes() {
    Con val = con42();
    Filler filler = new Filler();
    Object[] pads = new Object[Filler.REFS];
    java.util.Arrays.fill(pads, "pad");
    K k = new K(val);
    ApStack.FrameSnap bottom =
        new ApStack.FrameSnap(filler.self(), new long[0], pads);
    ApStack.FrameSnap top =
        new ApStack.FrameSnap(k.self(), new long[0], new Object[0]);
    ApStack ap = new ApStack(List.of(bottom, top));
    int refs = checkedRefs("ap-fit", ap, bottom, top);
    CountingBody body = new CountingBody(val, val, false);
    Thunk t = new Thunk(body.entry());
    if (!t.tryClaimForTest()) {
      check("stack-overflow: ap-fit claim", false, "claim failed");
      return;
    }
    t.publishApStack(ap);
    int depth = measureBareDepth();
    int fit = depth + refs + 2 + 2;
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, fit, false);
    f.pushInfo(Stop.frame(0, 0));
    check("stack-overflow: ap-fit entry depth matches probe",
        f.stackDepthRefs() == depth,
        "depth=" + f.stackDepthRefs() + " want=" + depth);
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("stack-overflow: ap-fit exact limit restores and completes",
        st == Abi.DONE && f.r[0] == val && k.runs == 1 && filler.runs == 1,
        "st=" + st + " r0=" + f.r[0] + " k=" + k.runs + " filler=" + filler.runs
            + " fault=" + f.faultMessage());
    check("stack-overflow: ap-fit completion does not re-run the body",
        body.count == 0, "count=" + body.count);
  }

  /**
   * R3FU-2: one slot under the exact fit, entry raises with the suspension
   * intact and restores nothing. Red while the reserve under-counts (the
   * parent restores and completes here instead of raising).
   */
  private static void apChunkOneOverRaisesAtEntry() {
    Con val = con42();
    Filler filler = new Filler();
    Object[] pads = new Object[Filler.REFS];
    java.util.Arrays.fill(pads, "pad");
    K k = new K(val);
    ApStack.FrameSnap bottom =
        new ApStack.FrameSnap(filler.self(), new long[0], pads);
    ApStack.FrameSnap top =
        new ApStack.FrameSnap(k.self(), new long[0], new Object[0]);
    ApStack ap = new ApStack(List.of(bottom, top));
    int refs = checkedRefs("ap-one-over", ap, bottom, top);
    CountingBody body = new CountingBody(val, val, false);
    Thunk t = new Thunk(body.entry());
    if (!t.tryClaimForTest()) {
      check("stack-overflow: ap-one-over claim", false, "claim failed");
      return;
    }
    t.publishApStack(ap);
    int depth = measureEntryDepth();
    int oneOver = depth + refs + 2 + 2 - 1;
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, oneOver, false);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler outer = new RecordingHandler();
    if (!CatchFrame.push(f, outer.self(), Abi.UNMASKED)) {
      check("stack-overflow: ap-one-over catch push", false, "reserve failed");
      return;
    }
    check("stack-overflow: ap-one-over entry depth matches probe",
        f.stackDepthRefs() == depth,
        "depth=" + f.stackDepthRefs() + " want=" + depth);
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("stack-overflow: ap-one-over overflow reaches the outer handler",
        st == Abi.DONE && outer.got == RtsExceptions.stackOverflow(),
        "st=" + st + " got=" + outer.got + " fault=" + f.faultMessage());
    check("stack-overflow: ap-one-over restores nothing",
        k.runs == 0 && filler.runs == 0,
        "k=" + k.runs + " filler=" + filler.runs);
    check("stack-overflow: ap-one-over suspension intact after entry overflow",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == ap,
        "state=" + t.stateAcquire());
  }

  /**
   * R3FU-2: the reviewer spill-boundary probe, committed. The entry fiber is
   * padded near the segment end so the restore spills; at the computed
   * boundary (probe: pad 950 bad at 1055, 1056 on the parent) every limit
   * must raise at entry — the restored catch stays silent. The chunk holds
   * a catch frame, so unlike the exact-fit pair there is no completion
   * case here (RETURN into {@code <catch>} faults by design).
   */
  private static void apChunkSpillBoundary() {
    int padRefs = 950;
    int fill = 96;
    ApStack.FrameSnap probeCatch = new ApStack.FrameSnap(CatchFrame.frame(),
        new long[] {Abi.UNMASKED},
        new Object[] {new RecordingHandler().self()});
    ApStack.FrameSnap probePad = new ApStack.FrameSnap(new Pad(fill).self(),
        new long[0], new Object[fill]);
    ApStack probeAp = new ApStack(List.of(probeCatch, probePad));
    int refs = checkedRefs("ap-spill probe", probeAp, probeCatch, probePad);
    int depth = measureSpillEntryDepth(padRefs);
    int fit = depth + refs + 2 + 2;
    for (int limit = fit - 3; limit <= fit - 1; limit++) {
      spillBoundaryAt(padRefs, fill, depth, limit);
    }
  }

  private static void spillBoundaryAt(int padRefs, int fill, int depth, int limit) {
    String tag = "limit " + limit;
    RecordingHandler inner = new RecordingHandler();
    Pad filler = new Pad(fill);
    Object[] pads = new Object[fill];
    java.util.Arrays.fill(pads, "p");
    ApStack.FrameSnap catchSnap = new ApStack.FrameSnap(CatchFrame.frame(),
        new long[] {Abi.UNMASKED}, new Object[] {inner.self()});
    ApStack.FrameSnap fillSnap =
        new ApStack.FrameSnap(filler.self(), new long[0], pads);
    ApStack ap = new ApStack(List.of(catchSnap, fillSnap));
    checkedRefs("ap-spill " + tag, ap, catchSnap, fillSnap);
    Thunk t = new Thunk(new CountingBody(con42(), con42(), false).entry());
    if (!t.tryClaimForTest()) {
      check("stack-overflow: ap-spill " + tag + " claim", false, "claim failed");
      return;
    }
    t.publishApStack(ap);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, false);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler outer = new RecordingHandler();
    if (!CatchFrame.push(f, outer.self(), Abi.UNMASKED)) {
      check("stack-overflow: ap-spill " + tag + " catch push", false, "reserve failed");
      return;
    }
    Pad pad = new Pad(padRefs);
    if (!f.reserve(0, padRefs + 1)) {
      check("stack-overflow: ap-spill " + tag + " pad reserve", false, "reserve failed");
      return;
    }
    for (int i = 0; i < padRefs; i++) {
      f.pushR("q");
    }
    f.pushInfo(pad.self());
    if (f.stackDepthRefs() != depth) {
      check("stack-overflow: ap-spill " + tag + " entry depth", false,
          "depth=" + f.stackDepthRefs() + " want=" + depth);
      return;
    }
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("stack-overflow: ap-spill " + tag + " raises at entry",
        st == Abi.DONE && outer.got == RtsExceptions.stackOverflow()
            && inner.got == null && t.stateAcquire() == Thunk.INDIRECTION
            && t.payload() == ap,
        "st=" + st + " outer=" + outer.got + " inner=" + inner.got
            + " state=" + t.stateAcquire() + " fault=" + f.faultMessage());
  }

  /** Entry depth of the bare exact-fit setup: Stop only. */
  private static int measureBareDepth() {
    Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    probe.pushInfo(Stop.frame(0, 0));
    return probe.stackDepthRefs();
  }

  /** Entry depth of the one-over setup: Stop + outer catch. */
  private static int measureEntryDepth() {
    Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    probe.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(probe, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("entry-depth probe reserve failed");
    }
    return probe.stackDepthRefs();
  }

  /** Entry depth of the spill setup: Stop + outer catch + pad frame. */
  private static int measureSpillEntryDepth(int padRefs) {
    Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    probe.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(probe, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("spill-depth probe catch push failed");
    }
    Pad pad = new Pad(padRefs);
    if (!probe.reserve(0, padRefs + 1)) {
      throw new AssertionError("spill-depth probe pad reserve failed");
    }
    for (int i = 0; i < padRefs; i++) {
      probe.pushR("q");
    }
    probe.pushInfo(pad.self());
    return probe.stackDepthRefs();
  }

  private static Con con42() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {42}, new Object[0]);
  }

  private static Con con1042() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {1042}, new Object[0]);
  }

  /** Sized pad frame (reviewer probe shape): pops itself and returns. */
  private static final class Pad extends Code {
    private final int n;
    private final Info self;

    Pad(int n) {
      this.n = n;
      this.self = Info.block(this, 0, Abi.FUNCTION, "pad", 0, 0, 0, n);
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      for (int i = 0; i <= n; i++) {
        f.popR();
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Bottom filler frame: pops its slots and passes {@code r[0]} through. */
  private static final class Filler extends Code {
    static final int REFS = 40;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "filler", 0, 0, 0, REFS);
    int runs;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.popR();
      for (int i = 0; i < REFS; i++) {
        f.popR();
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Resumption continuation: pops itself and returns the value. */
  private static final class K extends Code {
    private final Con value;
    private final Info self;
    int runs;

    K(Con value) {
      this.value = value;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, "resume-k", 0, 1, 0, 0);
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.popR();
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Thunk body: count evaluations, then demand more ref slots than fit.
   * Deep shape is two blocks: block 0 pushes a data frame whose
   * continuation rewrites the result, then continues to block 2, which
   * overflows above the pushed frame.
   */
  private static final class CountingBody extends Code {
    private final Con value;
    private final Con big;
    private final boolean deep;
    private final Info self;
    private final Info dataFrame;
    private final Info second;
    int count;

    CountingBody(Con value, Con big, boolean deep) {
      this.value = value;
      this.big = big;
      this.deep = deep;
      this.self = Info.thunk(this, 0, "counting-body");
      this.dataFrame = Info.block(this, 1, Abi.FUNCTION, "data-frame", 0, 0, 0, 0);
      this.second = Info.block(this, 2, Abi.FUNCTION, "second-block", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        // Data-frame continuation: pop the frame, rewrite the result.
        f.popR();
        f.r[0] = big;
        return Abi.RETURN;
      }
      if (label == 2) {
        return runSecond(f);
      }
      count++;
      if (deep) {
        if (!f.reserve(0, 1)) {
          return f.reserveFailed();
        }
        f.pushInfo(dataFrame);
        f.next = second;
        return Abi.CONTINUE;
      }
      return runSecond(f);
    }

    private int runSecond(Fiber f) {
      if (!f.reserve(0, 60)) {
        return f.reserveFailed();
      }
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 1 ? dataFrame : label == 2 ? second : self;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "rec-handler", 0, 0, 0, 0);
    Object got;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
