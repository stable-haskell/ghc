// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Marker boundary probes for the S1-VT resume-marker replay ({@code ApStack}).
 *
 * <p>Lineage: the S1-VT fix replays a captured {@code <async-resume>} snap by
 * installing its full-bank register image directly into the banks and
 * pushing a two-slot {@code <apstack-resume>} marker (receiver plus Info)
 * instead of round-tripping the image through the slot-counted stack. The
 * baseline evidence (ThrowToDeliveryCheck 83 green, ApStackResumeBoundCheck 24
 * green) is carried unchanged; these probes cover the three marker boundaries
 * the baseline does not discriminate:
 *
 * <ol>
 *   <li>Live-prefix coverage: at the marker block ({@code f.next} is the
 *       marker, full-bank register args) the checking live extent admits the
 *       whole installed image and a {@link RootSnapshot} covers every
 *       installed root in its live prefix. Before the dispatcher's RETURN arm
 *       re-points {@code f.next} at the marker, only the small-args receiver
 *       prefix is live.
 *   <li>Clone/bitmap re-capture: a {@link StackClone} snapshot taken with the
 *       marker on top decodes it by declared slots (0W/1R, receiver identity
 *       shared), and the small-bitmap path ({@link StackDecodeSmallBitmap})
 *       reports the marker frame coherently (no word lanes, one ref slot).
 *   <li>Second async unwind: a throwTo landing at the marker block boundary
 *       re-captures the live marker by declared slots like any other frame,
 *       nests the new resume snap (whose receiver is the marker itself) above
 *       it, and the re-captured chunk replays to DONE with the receiver
 *       running exactly once.
 * </ol>
 *
 * <p>All fixtures use direct async-queue delivery on scheduler-free fibers
 * (the StackCloneCheck probe4 precedent); only explicit-stack state is read.
 */
public final class ApStackMarkerProbeCheck {
  private ApStackMarkerProbeCheck() {}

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
    livePrefixProbes();
    cloneBitmapProbes();
    secondUnwindProbes();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("marker-probe-cases " + passed);
  }

  private static Fiber fiber(boolean checking) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, checking);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static String ownerState(Fiber f) {
    return f.stackDepthWords() + "w/" + f.stackDepthRefs() + "r\n" + f.stackSummary();
  }

  private static List<String> frameNames(List<StackClone.Frame> frames) {
    ArrayList<String> names = new ArrayList<>(frames.size());
    for (StackClone.Frame fr : frames) {
      names.add(fr.info().name);
    }
    return names;
  }

  // ------------------------------------------------------- live-prefix group

  /**
   * A real unwind suspends 8 live registers under an 8-arg receiver; the
   * replay admits the image at the marker block and the receiver observes
   * every register. A 0/1-arg marker would fault the checking live extent
   * before running.
   */
  private static void livePrefixProbes() {
    Object[] live = new Object[8];
    for (int i = 0; i < live.length; i++) {
      live[i] = new Object();
    }
    Object result = new Object();
    Recv8 recv = new Recv8(live, result);
    Thunk t = new Thunk(new MkOuter(new AtomicInteger()).self);
    if (!t.tryClaimForTest()) {
      check("marker-live: claim", false, "claim failed");
      return;
    }
    // Suspend without checking: delivery into a 1-arg handler with a live
    // bank trips the pre-existing stale-bank net (Dispatcher/Fiber), which is
    // orthogonal to the marker. The replay side below runs checking.
    Fiber f = fiber(false);
    MkHandler h1 = new MkHandler();
    if (!CatchFrame.push(f, h1.self, Abi.UNMASKED)) {
      check("marker-live: catch push", false, "reserve failed");
      return;
    }
    t.installUpdateFrameForTest(f);
    System.arraycopy(live, 0, f.r, 0, live.length);
    f.next = recv.self;
    f.enqueueAsync(new AsyncReq(1L, new HsException(HsException.USER, "mk-8"), "mk-8"));
    int st = Dispatcher.run(f);
    boolean packaged = t.stateAcquire() == Thunk.INDIRECTION && t.payload() instanceof ApStack;
    check("marker-live: throwTo packages the thunk",
        packaged && h1.saw.get() && st == Abi.DONE, "st=" + st);
    if (!packaged) {
      return;
    }
    ApStack ap = (ApStack) t.payload();
    ApStack.FrameSnap snap = ap.frames().get(0);
    int reg = Abi.REGISTER_CAPACITY;
    boolean captured = snap.words.length == reg && snap.refs.length == reg + 1;
    boolean regsOk = true;
    boolean tailNull = true;
    for (int i = 0; i < reg; i++) {
      if (i < 8) {
        regsOk &= snap.refs[i] == live[i];
      } else if (snap.refs[i] != null) {
        tailNull = false;
      }
    }
    check("marker-live: real capture holds the 8 live regs, nulls beyond",
        ap.frameCount() == 1 && captured && regsOk && tailNull,
        "frames=" + ap.frameCount());

    Fiber g = fiber(true);
    g.next = new MkForce(t).self;
    int st2 = Dispatcher.run(g);
    check("marker-live: live-image replay reaches DONE",
        st2 == Abi.DONE && recv.ran.get() == 1 && recv.prefixOk.get()
            && t.payload() == result,
        "st=" + st2 + " ran=" + recv.ran.get() + " prefix=" + recv.prefixOk.get()
            + " fault=" + g.faultMessage());
    check("marker-live: replay depth stays within the lane",
        g.stackDepthRefs() <= Abi.REGISTER_CAPACITY && g.stackDepthWords() <= Abi.REGISTER_CAPACITY,
        "refs=" + g.stackDepthRefs() + " words=" + g.stackDepthWords());
  }

  // ------------------------------------------------------- clone/bitmap group

  private static void cloneBitmapProbes() {
    Object[] bank = new Object[Abi.REGISTER_CAPACITY];
    for (int i = 0; i < bank.length; i++) {
      bank[i] = new Object();
    }
    Info receiver = new MkHandler().self;
    ApStack ap = synthApStack(bank, receiver);
    Fiber f = fiber(true);
    f.next = ap.entry();
    int st = ap.entry().code.run(0, f);
    check("marker-clone: manual replay installs the marker",
        st == Abi.RETURN && "<apstack-resume>".equals(f.topInfo().name) && f.next == receiver,
        "st=" + st + " top=" + f.topInfo().name);
    boolean installed = true;
    for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
      installed &= f.r[i] == bank[i];
    }
    check("marker-clone: full bank installed by identity", installed, "bank mismatch");
    Info marker = f.topInfo();
    check("marker-clone: marker descriptor is full-bank 0W/1R return point",
        marker.refArgs == Abi.REGISTER_CAPACITY && marker.wordArgs == Abi.REGISTER_CAPACITY
            && marker.wordSlots == 0 && marker.refSlots == 1
            && marker.kind == Abi.RETURN_POINT,
        "refArgs=" + marker.refArgs + " wordArgs=" + marker.wordArgs
            + " slots=" + marker.wordSlots + "w/" + marker.refSlots + "r kind=" + marker.kind);
    try {
      RootSnapshot pre = new RootSnapshot.Builder().addFiber(f).build();
      check("marker-live: receiver prefix alone covers one root",
          pre.fibers().get(0).liveRefArgs == 1,
          "liveRefArgs=" + pre.fibers().get(0).liveRefArgs);
    } catch (RootSnapshot.SnapshotFailedException e) {
      check("marker-live: receiver prefix snapshot", false, e.getMessage());
    }
    // The dispatcher's RETURN arm re-points f.next at the marker; the live
    // prefix then comes from the marker descriptor.
    f.next = f.topInfo();
    try {
      RootSnapshot post = new RootSnapshot.Builder().addFiber(f).build();
      RootSnapshot.FiberRoots fr = post.fibers().get(0);
      int covered = 0;
      for (int i = 0; i < fr.liveRefArgs && i < fr.rRegs.length; i++) {
        if (fr.rRegs[i] == bank[i]) {
          covered++;
        }
      }
      check("marker-live: marker block covers every installed root",
          fr.liveRefArgs == Abi.REGISTER_CAPACITY && covered == Abi.REGISTER_CAPACITY
              && fr.state == FiberState.RUNNING && fr.park == RootSnapshot.ParkClass.STRONG,
          "liveRefArgs=" + fr.liveRefArgs + " covered=" + covered);
    } catch (RootSnapshot.SnapshotFailedException e) {
      check("marker-live: marker block snapshot", false, e.getMessage());
    }

    String before = ownerState(f);
    StackClone.Snapshot snap;
    try {
      snap = StackClone.snapshot(f);
    } catch (StackClone.CloneFailedException e) {
      check("marker-clone: snapshot at marker boundary", false, e.reason() + ": " + e.getMessage());
      return;
    }
    check("marker-clone: snapshot decodes stop plus marker",
        frameNames(snap.framesBottomFirst()).equals(List.of("<stop>", "<apstack-resume>")),
        frameNames(snap.framesBottomFirst()).toString());
    StackClone.Frame top = snap.framesTopFirst().get(0);
    check("marker-clone: marker re-captured 0W/1R with receiver identity",
        top.words().length == 0 && top.refs().length == 1 && top.refs()[0] == receiver,
        "words=" + top.words().length + " refs=" + top.refs().length);
    check("marker-clone: totals match live depths",
        snap.totalWords() == f.stackDepthWords() && snap.totalRefs() == f.stackDepthRefs(),
        "clone=" + snap.totalWords() + "w/" + snap.totalRefs() + "r live=" + f.stackDepthWords()
            + "w/" + f.stackDepthRefs() + "r");
    check("marker-clone: owner unchanged", before.equals(ownerState(f)), "owner mutated");
    check("marker-clone: segment storage is a copy", snap.segment(0).refs() != liveRefs(f),
        "segment aliases live lane");

    Object carrier = StackDecodeCursor.top(snap);
    try {
      StackDecodeLayout.FrameView view = StackDecodeLayout.frame(carrier, 0);
      long payload = (long) view.wordCount() + view.refCount();
      check("marker-bitmap: marker frame view is 0W/1R",
          view.wordCount() == 0 && view.refCount() == 1, "payload=" + payload);
      long[] bits = view.bitmapWords();
      check("marker-bitmap: marker bitmap has no word-lane bits",
          bits.length == 1 && bits[0] == 0L, java.util.Arrays.toString(bits));
      Fiber result = fiber(false);
      StackDecodeSmallBitmap.getSmallBitmap(result, carrier, 0);
      check("marker-bitmap: small-bitmap path reports one pointer slot",
          result.w[0] == 0L && result.w[1] == 1L, "w0=" + result.w[0] + " w1=" + result.w[1]);
      StackDecodeLayout.FrameView stop = StackDecodeLayout.frame(carrier, 2);
      check("marker-bitmap: stop frame follows the marker",
          stop.wordCount() == 0 && stop.refCount() == 0,
          "words=" + stop.wordCount() + " refs=" + stop.refCount());
    } catch (StackClone.CloneFailedException e) {
      check("marker-bitmap: decode (" + e.reason() + ")", false, e.getMessage());
    }

    // The checking net still rejects a stale full bank at a small-args
    // receiver: full-stale banks are unreachable via real unwind (the suspend
    // side carries nulls beyond the live prefix), and the marker block is the
    // only place the whole image is legitimately live.
    ApStack stale = synthApStack(bank, receiver);
    Fiber h = fiber(true);
    h.next = stale.entry();
    int hst = stale.entry().code.run(0, h);
    h.next = h.topInfo();
    int run = hst == Abi.RETURN ? Dispatcher.run(h) : hst;
    check("marker-live: stale full bank faults at the small receiver",
        hst == Abi.RETURN && run == Abi.FAULT && h.faultMessage() != null
            && h.faultMessage().contains("live extent"),
        "st=" + run + " fault=" + h.faultMessage());
  }

  private static ApStack synthApStack(Object[] bank, Info receiver) {
    long[] words = new long[Abi.REGISTER_CAPACITY];
    for (int i = 0; i < words.length; i++) {
      words[i] = 1000L + i;
    }
    Object[] refs = new Object[Abi.REGISTER_CAPACITY + 1];
    System.arraycopy(bank, 0, refs, 0, bank.length);
    refs[Abi.REGISTER_CAPACITY] = receiver;
    return new ApStack(
        List.of(new ApStack.FrameSnap(AsyncResume.frame(), words, refs)));
  }

  private static Object[] liveRefs(Fiber f) {
    try {
      var rs = Fiber.class.getDeclaredField("rs");
      rs.setAccessible(true);
      return (Object[]) rs.get(f);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  // ----------------------------------------------------- second-unwind group

  private static void secondUnwindProbes() {
    Object token = new Object();
    AtomicInteger innerRuns = new AtomicInteger();
    AtomicInteger outerRuns = new AtomicInteger();
    MkInner innerBody = new MkInner(token, innerRuns);
    Thunk inner = new Thunk(innerBody.self);
    Thunk outer = new Thunk(new MkOuter(outerRuns).self);
    if (!inner.tryClaimForTest() || !outer.tryClaimForTest()) {
      check("marker-reunwind: claim", false, "claim failed");
      return;
    }
    Fiber f = fiber(true);
    MkHandler h1 = new MkHandler();
    if (!CatchFrame.push(f, h1.self, Abi.UNMASKED)) {
      check("marker-reunwind: catch push", false, "reserve failed");
      return;
    }
    outer.installUpdateFrameForTest(f);
    if (!f.reserve(0, 1)) {
      check("marker-reunwind: void reserve", false, String.valueOf(f.faultMessage()));
      return;
    }
    f.pushInfo(ApplyFrame.voidFrame());
    inner.installUpdateFrameForTest(f);
    f.next = innerBody.self;
    f.enqueueAsync(new AsyncReq(1L, new HsException(HsException.USER, "mk-1"), "mk-1"));
    int st = Dispatcher.run(f);
    boolean packaged = inner.stateAcquire() == Thunk.INDIRECTION
        && inner.payload() instanceof ApStack
        && outer.stateAcquire() == Thunk.INDIRECTION
        && outer.payload() instanceof ApStack;
    check("marker-reunwind: first throwTo packages both thunks",
        packaged && h1.saw.get() && st == Abi.DONE, "st=" + st);
    if (!packaged) {
      return;
    }
    ApStack innerAp = (ApStack) inner.payload();
    ApStack.FrameSnap first = innerAp.frames().get(0);
    int nonNull = 0;
    for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
      if (first.refs[i] != null) {
        nonNull++;
      }
    }
    check("marker-reunwind: real resume carries the receiver, nulls beyond",
        innerAp.frameCount() == 1 && first.words.length == Abi.REGISTER_CAPACITY
            && first.refs.length == Abi.REGISTER_CAPACITY + 1
            && first.refs[Abi.REGISTER_CAPACITY] == innerBody.self && nonNull == 0,
        "frames=" + innerAp.frameCount() + " nonNull=" + nonNull);

    Thunk t3 = new Thunk(new MkOuter(outerRuns).self);
    if (!t3.tryClaimForTest()) {
      check("marker-reunwind: t3 claim", false, "claim failed");
      return;
    }
    Fiber g = fiber(true);
    MkHandler h2 = new MkHandler();
    if (!CatchFrame.push(g, h2.self, Abi.UNMASKED)) {
      check("marker-reunwind: second catch push", false, "reserve failed");
      return;
    }
    t3.installUpdateFrameForTest(g);
    g.next = innerAp.entry();
    int est = innerAp.entry().code.run(0, g);
    check("marker-reunwind: replay installs the marker above the update",
        est == Abi.RETURN && "<apstack-resume>".equals(g.topInfo().name),
        "st=" + est + " top=" + g.topInfo().name);
    // Faithful post-RETURN-arm state: the second throwTo lands at the marker
    // block boundary, before the marker runs.
    g.next = g.topInfo();
    g.enqueueAsync(new AsyncReq(2L, new HsException(HsException.USER, "mk-2"), "mk-2"));
    int st2 = Dispatcher.run(g);
    check("marker-reunwind: second unwind reaches the handler",
        st2 == Abi.DONE && h2.saw.get() && "mk-2".equals(h2.got),
        "st=" + st2 + " got=" + h2.got + " fault=" + g.faultMessage());
    boolean repackaged =
        t3.stateAcquire() == Thunk.INDIRECTION && t3.payload() instanceof ApStack;
    check("marker-reunwind: live marker re-published as an ApStack",
        repackaged, "state=" + t3.stateAcquire());
    if (!repackaged) {
      return;
    }
    ApStack t3ap = (ApStack) t3.payload();
    List<ApStack.FrameSnap> frames = t3ap.frames();
    boolean shape = frames.size() == 2
        && "<apstack-resume>".equals(frames.get(0).info.name)
        && frames.get(0).words.length == 0 && frames.get(0).refs.length == 1
        && frames.get(0).refs[0] == innerBody.self
        && frames.get(1).info == AsyncResume.frame()
        && frames.get(1).words.length == Abi.REGISTER_CAPACITY
        && frames.get(1).refs.length == Abi.REGISTER_CAPACITY + 1;
    Object recv2 =
        frames.size() == 2 ? frames.get(1).refs[Abi.REGISTER_CAPACITY] : null;
    boolean recvIsMarker = recv2 instanceof Info ri && "<apstack-resume>".equals(ri.name);
    check("marker-reunwind: chunk nests marker snap under a marker-addressed resume",
        shape && recvIsMarker, "frames=" + frames.size());
    check("marker-reunwind: restore accounting counts marker 2, resume 2",
        t3ap.wordsToRestore() == 0 && t3ap.refsToRestore() == 4,
        "words=" + t3ap.wordsToRestore() + " refs=" + t3ap.refsToRestore());

    Fiber h = fiber(true);
    h.next = new MkForce(t3).self;
    int st3 = Dispatcher.run(h);
    check("marker-reunwind: re-force replays to DONE, receiver runs once",
        st3 == Abi.DONE && innerRuns.get() == 1 && t3.payload() == token,
        "st=" + st3 + " inner=" + innerRuns.get() + " fault=" + h.faultMessage());
    check("marker-reunwind: outer bodies never ran", outerRuns.get() == 0,
        "outerRuns=" + outerRuns.get());
    check("marker-reunwind: replay depth stays within the lane",
        h.stackDepthRefs() <= Abi.REGISTER_CAPACITY
            && h.stackDepthWords() <= Abi.REGISTER_CAPACITY,
        "refs=" + h.stackDepthRefs() + " words=" + h.stackDepthWords());
  }

  /** Inner thunk body yielding the token value. */
  private static final class MkInner extends Code {
    private final Object token;
    private final AtomicInteger runs;
    private final Info self = Info.thunk(this, 0, "mk-inner");

    MkInner(Object token, AtomicInteger runs) {
      this.token = token;
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      f.r[0] = token;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body that must never run (suspend/resume, not re-run). */
  private static final class MkOuter extends Code {
    private final AtomicInteger runs;
    private final Info self = Info.thunk(this, 0, "mk-outer");

    MkOuter(AtomicInteger runs) {
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      return f.fault("marker probe: outer body re-ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** 8-arg receiver: verifies the replayed live prefix, clears dead regs. */
  private static final class Recv8 extends Code {
    private final Object[] live;
    private final Object result;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "mk-recv8", 0, 8, 0, 0);
    private final AtomicBoolean prefixOk = new AtomicBoolean();
    private final AtomicInteger ran = new AtomicInteger();

    Recv8(Object[] live, Object result) {
      this.live = live;
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      ran.incrementAndGet();
      boolean ok = true;
      for (int i = 0; i < live.length; i++) {
        ok &= f.r[i] == live[i];
      }
      for (int i = live.length; i < f.r.length; i++) {
        ok &= f.r[i] == null;
      }
      prefixOk.set(ok);
      // Dead regs are nulled like emitted code: the update frame below reads
      // exactly r[0], so r[1..7] must not stay live past this block.
      for (int i = 1; i < live.length; i++) {
        f.r[i] = null;
      }
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Catch handler taking the delivered payload in r[0]. */
  private static final class MkHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "mk-handler", 0, 1, 0, 0);
    private final AtomicBoolean saw = new AtomicBoolean();
    private Object got;

    @Override
    public int run(int label, Fiber f) {
      saw.set(true);
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** ENTER a thunk (re-force). */
  private static final class MkForce extends Code {
    private final Thunk thunk;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "mk-force", 0, 0, 0, 0);

    MkForce(Thunk thunk) {
      this.thunk = thunk;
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
}
