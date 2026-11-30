// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;
import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;

/**
 * Contract probes 1-6 for {@link StackClone} (Goal 0024 ka7 blocker seam).
 *
 * <ol>
 *   <li>Nested continuations with distinct REF+WORD payloads incl
 *       catch/UPDATE/VOID/profile frames: order plus owner unchanged.
 *   <li>Post-capture live-stack mutation leaves the clone structurally
 *       unchanged with shared payload identity, across underflow segments.
 *   <li>GC retention via snapshot-only root then release; no owner retention.
 *   <li>Generated non-tail case capture coherent at one boundary (a
 *       Java-local-only cheat must fail); yield/async boundaries.
 *   <li>Wrong label/unit, real-valued State#, wrong reps, malformed extents,
 *       cyclic links, bounded alloc failure all fail clean.
 *   <li>Heap exhaustion translates to the shared OUT_OF_MEMORY typed fault;
 *       values, typed faults, and non-OOME throwables pass through.
 * </ol>
 *
 * <p>Out of scope (not claimed): the 13-primop decode chain and Backtrace
 * rendering; other-thread messaging; JVM differential execution (follows
 * coordinator wiring).
 */
public final class StackCloneCheck {
  private StackCloneCheck() {}

  private static int checks;
  private static int failures;

  public static void main(String[] args) throws Exception {
    probe1NestedOrder();
    probe2PostCaptureMutation();
    probe3GcRetention();
    probe4GeneratedBoundary();
    probe5Negatives();
    probe6OomDiscriminator();
    boundaryCases();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("StackCloneCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void pushFrame(Fiber f, Info info, long[] words, Object[] refs) {
    if (!f.reserve(words.length, refs.length + 1)) {
      throw new AssertionError("reserve failed for " + info.name);
    }
    for (long w : words) {
      f.pushW(w);
    }
    for (Object r : refs) {
      f.pushR(r);
    }
    f.pushInfo(info);
  }

  /** Owner fingerprint: depths plus deterministic summary. */
  private static String ownerState(Fiber f) {
    return f.stackDepthWords() + "w/" + f.stackDepthRefs() + "r\n" + f.stackSummary();
  }

  private static StackClone.Snapshot needSnapshot(String name, Fiber f) {
    try {
      StackClone.Snapshot s = StackClone.snapshot(f);
      check(name, true);
      return s;
    } catch (StackClone.CloneFailedException e) {
      check(name + " (unexpected " + e.reason() + ": " + e.getMessage() + ")", false);
      return null;
    }
  }

  private static List<String> frameNames(List<StackClone.Frame> frames) {
    ArrayList<String> names = new ArrayList<>(frames.size());
    for (StackClone.Frame fr : frames) {
      names.add(fr.info().name);
    }
    return names;
  }

  // ------------------------------------------------------------- probe 1

  private static void probe1NestedOrder() {
    System.out.println("## probe1 nested order + owner unchanged");
    Fiber f = fiber(1 << 20);
    Object pApplyR = new Object();
    Info handler = Info.block(new NopCode("<handler>"), 0, Abi.FUNCTION, "<handler>", 0, 1, 0, 0);
    Object pProfile = "prof-label-A";
    Thunk pThunk = new Thunk(Info.thunk(new NopCode("<thunk>"), 0, "updatee"));
    Object pCont0 = new Object();
    Object pCont1 = new Object();
    Info genCont = Info.block(new NopCode("gen-cont"), 1, Abi.RETURN_POINT, "gen-cont", 0, 1, 2, 2);

    pushFrame(f, ApplyFrame.ref(), new long[0], new Object[] {pApplyR});
    pushFrame(f, ApplyFrame.word(), new long[] {0x1111222233334444L}, new Object[0]);
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("mask reserve");
    }
    if (!CatchFrame.push(f, handler, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("catch reserve");
    }
    if (!ProfileFrame.push(f, pProfile)) {
      throw new AssertionError("profile reserve");
    }
    pushFrame(f, ThunkUpdate.frame(), new long[0], new Object[] {pThunk});
    pushFrame(f, ApplyFrame.voidFrame(), new long[0], new Object[0]);
    pushFrame(f, genCont, new long[] {7L, 8L}, new Object[] {pCont0, pCont1});

    String before = ownerState(f);
    Info topBefore = f.topInfo();
    StackClone.Snapshot s = needSnapshot("probe1 snapshot succeeds", f);
    if (s == null) {
      return;
    }
    check("probe1 owner summary unchanged", before.equals(ownerState(f)));
    check("probe1 owner top unchanged", f.topInfo() == topBefore);
    check("probe1 single segment", s.segmentCount() == 1);
    check("probe1 totals match depths",
        s.totalWords() == f.stackDepthWords() && s.totalRefs() == f.stackDepthRefs());

    List<StackClone.Frame> frames = s.framesBottomFirst();
    check("probe1 frame order",
        frameNames(frames).equals(List.of(
            "<stop>", "<apply/r>", "<apply/w>", "<mask>", "<catch>", "<profile>", "<update>",
            "<apply/v>", "gen-cont")));
    check("probe1 top-first reverses", frameNames(s.framesTopFirst()).reversed().equals(frameNames(frames)));
    check("probe1 apply/r payload identity", frames.get(1).refs().length == 1 && frames.get(1).refs()[0] == pApplyR);
    long[] aw = frames.get(2).words();
    check("probe1 apply/w payload value", aw.length == 1 && aw[0] == 0x1111222233334444L);
    check("probe1 mask payload", frames.get(3).words()[0] == Abi.UNMASKED);
    check("probe1 catch payload",
        frames.get(4).refs()[0] == handler && frames.get(4).words()[0] == Abi.MASKED_INTERRUPTIBLE);
    check("probe1 profile payload", frames.get(5).refs()[0] == pProfile);
    check("probe1 update payload identity", frames.get(6).refs()[0] == pThunk);
    check("probe1 void frame empty",
        frames.get(7).words().length == 0 && frames.get(7).refs().length == 0);
    StackClone.Frame cont = frames.get(8);
    check("probe1 gen-cont words", cont.words()[0] == 7L && cont.words()[1] == 8L);
    check("probe1 gen-cont refs identity", cont.refs()[0] == pCont0 && cont.refs()[1] == pCont1);
    check("probe1 segment index", cont.segmentIndex() == 0);

    // Snapshot storage is a copy, not an alias of live arrays.
    Object[] liveRs = liveRefs(f);
    Object[] segRefs = s.segment(0).refs();
    check("probe1 segment array is a copy", segRefs != liveRs);
    Object[] again = s.segment(0).refs();
    check("probe1 accessor defensive copy", again != segRefs && again.length == segRefs.length);
    again[0] = null;
    check("probe1 mutation of copy is contained", s.segment(0).refs()[0] != null);

    // Immutability: every Snapshot/Segment/Frame field is final.
    check("probe1 snapshot fields final", allFieldsFinal(StackClone.Snapshot.class));
    check("probe1 segment fields final", allFieldsFinal(StackClone.Segment.class));
    check("probe1 frame fields final", allFieldsFinal(StackClone.Frame.class));
    check("probe1 no resume API", !hasMethod(StackClone.Snapshot.class, "restore")
        && !hasMethod(StackClone.Snapshot.class, "enter")
        && !hasMethod(StackClone.Snapshot.class, "resume"));
  }

  private static final class NopCode extends Code {
    private final String name;

    NopCode(String name) {
      this.name = name;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("nop " + name + " executed");
    }

    @Override
    public Info info(int label) {
      throw new IllegalStateException("nop info");
    }
  }

  private static boolean allFieldsFinal(Class<?> c) {
    for (Field fld : c.getDeclaredFields()) {
      if (!Modifier.isFinal(fld.getModifiers())) {
        return false;
      }
    }
    return true;
  }

  private static boolean hasMethod(Class<?> c, String name) {
    for (var m : c.getDeclaredMethods()) {
      if (m.getName().equals(name)) {
        return true;
      }
    }
    return false;
  }

  private static Object[] liveRefs(Fiber f) {
    try {
      Field rs = Fiber.class.getDeclaredField("rs");
      rs.setAccessible(true);
      return (Object[]) rs.get(f);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  // ------------------------------------------------------------- probe 2

  private static void probe2PostCaptureMutation() {
    System.out.println("## probe2 post-capture mutation across segments");
    Fiber f = fiber(1 << 20);
    // 800 two-ref frames force three segments (341 frames fill 1023 slots).
    ArrayList<Object> payloads = new ArrayList<>();
    Info mark = Info.block(new NopCode("mark"), 0, Abi.RETURN_POINT, "mark", 0, 0, 1, 2);
    for (int i = 0; i < 800; i++) {
      Object a = new Object();
      Object b = new Object();
      payloads.add(a);
      payloads.add(b);
      pushFrame(f, mark, new long[] {i}, new Object[] {a, b});
    }
    // Distinguishing markers on the tip segment.
    Object topPayload = new Object();
    pushFrame(f, ApplyFrame.ref(), new long[0], new Object[] {topPayload});

    StackClone.Snapshot s = needSnapshot("probe2 snapshot succeeds", f);
    if (s == null) {
      return;
    }
    check("probe2 three segments", s.segmentCount() == 3);
    List<StackClone.Frame> expect = s.framesBottomFirst();
    check("probe2 frame count", expect.size() == 1 + 800 + 1 + 2);
    check("probe2 bottom is stop", expect.get(0).info().name.equals("<stop>"));
    int underflows = 0;
    for (StackClone.Frame fr : expect) {
      if (fr.isUnderflowLink()) {
        underflows++;
      }
    }
    check("probe2 two underflow links", underflows == 2);
    // Rewire: tip segment slot 0 is the cloned child, never a live SavedSegment.
    Object linkSlot = s.segment(2).refs()[0];
    check("probe2 link rewired to clone", linkSlot == s.segment(1));
    check("probe2 no live SavedSegment retained", !(linkSlot instanceof Fiber.SavedSegment));
    Object linkSlot1 = s.segment(1).refs()[0];
    check("probe2 second link rewired", linkSlot1 == s.segment(0));
    // Expected structural image recorded before mutation.
    ArrayList<String> expectNames = new ArrayList<>(frameNames(expect));
    ArrayList<Object> expectTip = new ArrayList<>(List.of(expect.get(expect.size() - 1).refs()));
    Object mark100a = null;
    Object mark700b = null;
    for (StackClone.Frame fr : expect) {
      if (fr.info().name.equals("mark") && fr.words()[0] == 100L) {
        mark100a = fr.refs()[0];
      }
      if (fr.info().name.equals("mark") && fr.words()[0] == 700L) {
        mark700b = fr.refs()[1];
      }
    }

    // Mutate the live stack: pop the tip, overwrite with new frames.
    String liveBefore = ownerState(f);
    f.popR(); // apply/r info
    f.popR(); // topPayload
    for (int i = 0; i < 59; i++) {
      f.popR(); // mark info
      f.popR();
      f.popR(); // mark payloads
      f.popW(); // mark word
    }
    for (int i = 0; i < 10; i++) {
      pushFrame(f, ApplyFrame.word(), new long[] {0xDEADL + i}, new Object[0]);
    }
    check("probe2 live stack did change", !liveBefore.equals(ownerState(f)));

    // Clone is structurally unchanged with shared payload identity.
    List<StackClone.Frame> after = s.framesBottomFirst();
    check("probe2 names unchanged", frameNames(after).equals(expectNames));
    check("probe2 count unchanged", after.size() == expect.size());
    check("probe2 totals unchanged",
        s.totalWords() == 800 && s.totalRefs() == 1 + 800 * 3 + 2 + 2 * 2);
    check("probe2 tip payload identity shared", after.get(after.size() - 1).refs()[0] == topPayload);
    check("probe2 tip array equals pre-image", after.get(after.size() - 1).refs()[0] == expectTip.get(0));
    Object again100a = null;
    Object again700b = null;
    for (StackClone.Frame fr : after) {
      if (fr.info().name.equals("mark") && fr.words()[0] == 100L) {
        again100a = fr.refs()[0];
      }
      if (fr.info().name.equals("mark") && fr.words()[0] == 700L) {
        again700b = fr.refs()[1];
      }
    }
    check("probe2 bottom-segment payload stable", again100a == mark100a && mark100a == payloads.get(200));
    check("probe2 tip-segment payload stable", again700b == mark700b && mark700b == payloads.get(1401));
  }

  // ------------------------------------------------------------- probe 3

  private static void probe3GcRetention() {
    System.out.println("## probe3 GC retention via snapshot-only root, then release");
    Fiber f = fiber(1 << 20);
    Object payload = new Object();
    pushFrame(f, ApplyFrame.ref(), new long[0], new Object[] {payload});
    StackClone.Snapshot s = needSnapshot("probe3 snapshot succeeds", f);
    if (s == null) {
      return;
    }
    // Drop the live stack's edge: pop the frame (popR nulls the slots).
    f.popR();
    Object dropped = f.popR();
    check("probe3 live edge dropped", dropped == payload);
    check("probe3 live stack back to stop", f.stackDepthRefs() == 1);
    WeakReference<Object> payloadWeak = new WeakReference<>(payload);
    payload = null;
    dropped = null;

    // Snapshot-only root retains the payload across GC + allocation pressure.
    for (int i = 0; i < 10; i++) {
      System.gc();
      burnGarbage();
    }
    check("probe3 payload retained by live snapshot", payloadWeak.get() != null);

    // Release the snapshot; payload and snapshot both become collectable.
    WeakReference<StackClone.Snapshot> snapWeak = new WeakReference<>(s);
    s = null;
    boolean payloadGone = false;
    boolean snapGone = false;
    for (int i = 0; i < 60 && !(payloadGone && snapGone); i++) {
      System.gc();
      burnGarbage();
      payloadGone = payloadWeak.get() == null;
      snapGone = snapWeak.get() == null;
    }
    check("probe3 payload released with snapshot", payloadGone);
    check("probe3 snapshot itself collected", snapGone);

    // No owner retention: Fiber/scheduler/carrier/segment arrays unreachable.
    Fiber g = fiber(1 << 20);
    pushFrame(g, ApplyFrame.ref(), new long[0], new Object[] {new Object()});
    StackClone.Snapshot s2;
    try {
      s2 = StackClone.snapshot(g);
    } catch (StackClone.CloneFailedException e) {
      check("probe3 second snapshot (" + e.reason() + ")", false);
      return;
    }
    check("probe3 snapshot holds no owner graph", noOwnerReachable(s2));
  }

  private static void burnGarbage() {
    // Allocation pressure so young-gen roots actually get collected.
    long sink = 0;
    for (int i = 0; i < 8; i++) {
      byte[] block = new byte[1 << 20];
      sink += block.length;
    }
    if (sink == 0) {
      throw new AssertionError("unreachable");
    }
  }

  /**
   * Bounded reachability sweep from the snapshot over RTS-owned fields and
   * arrays. A live Fiber, scheduler, carrier thread, capability, or mutable
   * live SavedSegment reachable from the snapshot is a retention defect.
   */
  private static boolean noOwnerReachable(Object root) {
    IdentityHashMap<Object, Boolean> seen = new IdentityHashMap<>();
    ArrayDeque<Object> queue = new ArrayDeque<>();
    queue.add(root);
    int visited = 0;
    try {
      while (!queue.isEmpty()) {
        if (visited++ > 100000) {
          System.err.println("probe3 sweep exceeded bound");
          return false;
        }
        Object o = queue.removeFirst();
        if (o == null || seen.put(o, Boolean.TRUE) != null) {
          continue;
        }
        if (o instanceof Fiber
            || o instanceof Scheduler
            || o instanceof Capability
            || o instanceof Thread
            || o instanceof Fiber.SavedSegment) {
          System.err.println("probe3 owner reachable: " + o.getClass().getName());
          return false;
        }
        Class<?> c = o.getClass();
        if (c.isArray()) {
          if (!c.getComponentType().isPrimitive()) {
            for (Object e : (Object[]) o) {
              if (e != null) {
                queue.add(e);
              }
            }
          }
          continue;
        }
        if (!c.getName().startsWith("ghcjvm.rts.")) {
          continue; // Payloads outside the RTS are leaves (type-checked above).
        }
        for (Class<?> k = c; k != null; k = k.getSuperclass()) {
          for (Field fld : k.getDeclaredFields()) {
            if (Modifier.isStatic(fld.getModifiers()) || fld.getType().isPrimitive()) {
              continue;
            }
            fld.setAccessible(true);
            Object v = fld.get(o);
            if (v != null) {
              queue.add(v);
            }
          }
        }
      }
    } catch (ReflectiveOperationException e) {
      System.err.println("probe3 sweep reflection: " + e);
      return false;
    }
    return true;
  }

  // ------------------------------------------------------------- probe 4

  /** Generated-style non-tail case: spills its continuation, then captures. */
  private static final class GenCase extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "gen-case", 0, 0, 0, 0);
    final Info cont = Info.block(this, 1, Abi.RETURN_POINT, "gen-cont", 0, 1, 2, 2);
    final Object p0 = new Object();
    final Object p1 = new Object();
    StackClone.Snapshot captured;
    boolean contRan;

    @Override
    public int run(int label, Fiber f) {
      if (label == 0) {
        // Spill the pending return continuation BEFORE capture: the
        // materialized safe point. The native snapshot includes the
        // primcall's pending return continuation; so must this one.
        if (!f.reserve(2, 3)) {
          return f.reserveFailed();
        }
        f.pushW(11L);
        f.pushW(12L);
        f.pushR(p0);
        f.pushR(p1);
        f.pushInfo(cont);
        try {
          captured = StackClone.snapshot(f);
        } catch (StackClone.CloneFailedException e) {
          return f.fault("clone failed: " + e.reason());
        }
        f.r[0] = p0;
        return Abi.RETURN;
      }
      // Return into the spilled continuation with the result in r[0].
      f.popR();
      Object q1 = f.popR();
      Object q0 = f.popR();
      long w1 = f.popW();
      long w0 = f.popW();
      contRan = q0 == p0 && q1 == p1 && w0 == 11L && w1 == 12L && f.r[0] == p0;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? self : cont;
    }
  }

  /** Negative control: continuation stays unique in a Java local. */
  private static final class GenCheat extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "gen-cheat", 0, 0, 0, 0);
    StackClone.Snapshot captured;

    @Override
    public int run(int label, Fiber f) {
      Object javaLocalOnly = new Object(); // Never spilled: must not appear.
      try {
        captured = StackClone.snapshot(f);
      } catch (StackClone.CloneFailedException e) {
        return f.fault("clone failed: " + e.reason());
      }
      f.r[0] = javaLocalOnly;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void probe4GeneratedBoundary() {
    System.out.println("## probe4 generated non-tail capture boundary");
    // Positive: spilled continuation is captured in generated code.
    Fiber f = fiber(1 << 20);
    GenCase gen = new GenCase();
    f.next = gen.self;
    int status = Dispatcher.run(f);
    check("probe4 generated run completes", status == Abi.DONE);
    check("probe4 continuation ran with spilled payloads", gen.contRan);
    check("probe4 capture taken", gen.captured != null);
    if (gen.captured != null) {
      List<StackClone.Frame> frames = gen.captured.framesTopFirst();
      check("probe4 top frame is the spilled continuation",
          frames.size() == 2 && frames.get(0).info().name.equals("gen-cont"));
      check("probe4 spilled payloads coherent",
          frames.get(0).words()[0] == 11L
              && frames.get(0).words()[1] == 12L
              && frames.get(0).refs()[0] == gen.p0
              && frames.get(0).refs()[1] == gen.p1);
    }

    // Negative: a Java-local-only cheat captures no continuation. A snapshot
    // implementation that read only Java locals could not produce the
    // positive result above; this one never fabricates from them either.
    Fiber g = fiber(1 << 20);
    GenCheat cheat = new GenCheat();
    g.next = cheat.self;
    check("probe4 cheat run completes", Dispatcher.run(g) == Abi.DONE);
    if (cheat.captured != null) {
      List<StackClone.Frame> frames = cheat.captured.framesTopFirst();
      check("probe4 cheat captures stop only",
          frames.size() == 1 && frames.get(0).info().name.equals("<stop>"));
      boolean leaked = false;
      for (Object r : cheat.captured.segment(0).refs()) {
        if (r == g.r[0]) {
          leaked = true;
        }
      }
      check("probe4 java-local value not fabricated", !leaked);
    } else {
      check("probe4 cheat capture taken", false);
    }

    // Yield boundary under owner control: same continuation, one boundary.
    Fiber y = fiber(1 << 20);
    GenCase gen2 = new GenCase();
    y.next = gen2.self;
    y.yieldToScheduler = true;
    // Run only the spill half: install a yielding entry first.
    Yielder yielder = new Yielder(gen2);
    y.next = yielder.self;
    check("probe4 run stops at yield", Dispatcher.run(y) == Abi.YIELD);
    check("probe4 yield counted", y.yields == 1);
    StackClone.Snapshot atYield;
    try {
      atYield = StackClone.snapshot(y);
      check("probe4 capture at yield boundary", true);
    } catch (StackClone.CloneFailedException e) {
      check("probe4 capture at yield boundary (" + e.reason() + ")", false);
      return;
    }
    List<StackClone.Frame> yf = atYield.framesTopFirst();
    check("probe4 yield snapshot holds continuation",
        yf.size() == 2 && yf.get(0).info().name.equals("gen-cont"));
    check("probe4 yield payloads coherent",
        yf.get(0).refs()[0] == gen2.p0 && yf.get(0).refs()[1] == gen2.p1);
    y.yieldToScheduler = false;
    y.next = gen2.cont;
    y.r[0] = gen2.p0;
    check("probe4 resume after yield completes", Dispatcher.run(y) == Abi.DONE);
    check("probe4 resumed continuation coherent", gen2.contRan);

    // Async-delivery boundary: coherent before delivery and in the handler.
    Fiber a = fiber(1 << 20);
    CaptureHandler handler = new CaptureHandler();
    if (!CatchFrame.push(a, handler.self, Abi.UNMASKED)) {
      throw new AssertionError("catch reserve");
    }
    Object markerPayload = new Object();
    pushFrame(a, ApplyFrame.ref(), new long[0], new Object[] {markerPayload});
    StackClone.Snapshot preAsync;
    try {
      preAsync = StackClone.snapshot(a);
    } catch (StackClone.CloneFailedException e) {
      check("probe4 pre-async snapshot (" + e.reason() + ")", false);
      return;
    }
    check("probe4 pre-async holds marker and catch",
        frameNames(preAsync.framesBottomFirst()).equals(List.of("<stop>", "<catch>", "<apply/r>")));
    a.enqueueAsync(new AsyncReq(1L, new HsException(HsException.USER, "ping"), "probe4"));
    a.next = handler.self; // Handler doubles as the trivial next block.
    handler.armed = true;
    check("probe4 async run completes", Dispatcher.run(a) == Abi.DONE);
    check("probe4 handler ran via delivery", handler.ran);
    if (handler.captured != null) {
      // Async delivery installs the handler masked (native Exception.cmm
      // rule): the live boundary is the stop frame plus the pending
      // mask-restore carrying the pre-catch UNMASKED mask.
      List<StackClone.Frame> boundary = handler.captured.framesBottomFirst();
      check("probe4 handler boundary coherent",
          frameNames(boundary).equals(List.of("<stop>", "<mask>")));
      check("probe4 handler boundary restores the pre-catch mask",
          boundary.size() == 2 && boundary.get(1).words().length == 1
              && boundary.get(1).words()[0] == Abi.UNMASKED);
      check("probe4 handler runs masked (entryMask=" + handler.entryMask + ")",
          handler.entryMask == Abi.MASKED_INTERRUPTIBLE);
    } else {
      check("probe4 handler captured", false);
    }
  }

  /** Spills gen's continuation, then yields so the owner captures at the boundary. */
  private static final class Yielder extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "yielder", 0, 0, 0, 0);
    private final GenCase gen;

    Yielder(GenCase gen) {
      this.gen = gen;
    }

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(2, 3)) {
        return f.reserveFailed();
      }
      f.pushW(11L);
      f.pushW(12L);
      f.pushR(gen.p0);
      f.pushR(gen.p1);
      f.pushInfo(gen.cont);
      return Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Catch handler that captures at the async-delivery boundary. */
  private static final class CaptureHandler extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "capture-handler", 0, 1, 0, 0);
    boolean armed;
    boolean ran;
    int entryMask = -1;
    StackClone.Snapshot captured;

    @Override
    public int run(int label, Fiber f) {
      if (!armed) {
        return f.fault("handler ran unarmed");
      }
      ran = true;
      entryMask = f.mask;
      try {
        captured = StackClone.snapshot(f);
      } catch (StackClone.CloneFailedException e) {
        return f.fault("clone failed: " + e.reason());
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------------------- probe 5

  private static void probe5Negatives() {
    System.out.println("## probe5 negative matrix");
    // Exact bind succeeds.
    try {
      StackClone.checkPrimcall("stg_cloneMyStackzh", "ghc-internal", true, List.of("unlifted"));
      check("probe5 exact bind", true);
    } catch (StackClone.CloneFailedException e) {
      check("probe5 exact bind (" + e.reason() + ")", false);
    }
    // Wrong label (incl the other-thread sender and near misses).
    for (String bad : new String[] {
      "stg_cloneMyStack", "stg_sendCloneStackMessagezh", "cloneMyStack#", "", null}) {
      try {
        StackClone.checkPrimcall(bad, "ghc-internal", true, List.of("unlifted"));
        check("probe5 wrong label " + bad, false);
      } catch (StackClone.CloneFailedException e) {
        check("probe5 wrong label " + bad, e.reason() == StackClone.FailReason.WRONG_LABEL);
      }
    }
    // Wrong unit.
    for (String bad : new String[] {"ghc-prim", "base", "", null}) {
      try {
        StackClone.checkPrimcall("stg_cloneMyStackzh", bad, true, List.of("unlifted"));
        check("probe5 wrong unit " + bad, false);
      } catch (StackClone.CloneFailedException e) {
        check("probe5 wrong unit " + bad, e.reason() == StackClone.FailReason.WRONG_UNIT);
      }
    }
    // Real-valued State# actual.
    try {
      StackClone.checkPrimcall("stg_cloneMyStackzh", "ghc-internal", false, List.of("unlifted"));
      check("probe5 real State# actual rejected", false);
    } catch (StackClone.CloneFailedException e) {
      check("probe5 real State# actual rejected",
          e.reason() == StackClone.FailReason.BAD_STATE_ACTUAL);
    }
    // Wrong result reps.
    for (List<String> bad : List.of(
        List.<String>of(), List.of("lifted"), List.of("void"), List.of("addr"),
        List.of("unlifted", "unlifted"))) {
      try {
        StackClone.checkPrimcall("stg_cloneMyStackzh", "ghc-internal", true, bad);
        check("probe5 wrong reps " + bad, false);
      } catch (StackClone.CloneFailedException e) {
        check("probe5 wrong reps " + bad, e.reason() == StackClone.FailReason.BAD_RESULT_REPS);
      }
    }
    try {
      StackClone.checkPrimcall("stg_cloneMyStackzh", "ghc-internal", true, null);
      check("probe5 null reps", false);
    } catch (StackClone.CloneFailedException e) {
      check("probe5 null reps", e.reason() == StackClone.FailReason.BAD_RESULT_REPS);
    }

    // Null owner fails closed.
    try {
      StackClone.snapshot(null);
      check("probe5 null owner", false);
    } catch (StackClone.CloneFailedException e) {
      check("probe5 null owner", e.reason() == StackClone.FailReason.CORRUPT_EXTENT);
    }

    // Non-Info top: payload pushed with no frame.
    Fiber f = fiber(1 << 20);
    pushFrame(f, ApplyFrame.ref(), new long[0], new Object[] {new Object()});
    if (!f.reserve(0, 1)) {
      throw new AssertionError("reserve");
    }
    f.pushR(new Object());
    String before = ownerState(f);
    try {
      StackClone.snapshot(f);
      check("probe5 non-Info top", false);
    } catch (StackClone.CloneFailedException e) {
      check("probe5 non-Info top", e.reason() == StackClone.FailReason.CORRUPT_EXTENT);
    }
    check("probe5 owner unchanged after non-Info top", before.equals(ownerState(f)));

    // Overrun extents: descriptor claims more slots than live.
    Fiber g = fiber(1 << 20);
    Info huge = Info.block(new NopCode("huge"), 0, Abi.RETURN_POINT, "huge", 0, 0, 999, 999);
    if (!g.reserve(0, 1)) {
      throw new AssertionError("reserve");
    }
    g.pushInfo(huge);
    String gBefore = ownerState(g);
    try {
      StackClone.snapshot(g);
      check("probe5 overrun extents", false);
    } catch (StackClone.CloneFailedException e) {
      check("probe5 overrun extents", e.reason() == StackClone.FailReason.CORRUPT_EXTENT);
    }
    check("probe5 owner unchanged after overrun", gBefore.equals(ownerState(g)));

    // Dangling word slots.
    Fiber d = fiber(1 << 20);
    if (!d.reserve(1, 0)) {
      throw new AssertionError("reserve");
    }
    d.pushW(1L);
    try {
      StackClone.snapshot(d);
      check("probe5 dangling words", false);
    } catch (StackClone.CloneFailedException e) {
      check("probe5 dangling words", e.reason() == StackClone.FailReason.CORRUPT_EXTENT);
    }
    check("probe5 dangling owner intact", d.stackDepthWords() == 1 && d.stackDepthRefs() == 1);

    // Cyclic links: crafted via the package-visible SavedSegment.
    cyclicLinkCases();

    // Bounded allocation failure never mutates and never fabricates.
    Fiber b = fiber(1 << 20);
    pushFrame(b, ApplyFrame.ref(), new long[0], new Object[] {new Object()});
    String bBefore = ownerState(b);
    try {
      StackClone.snapshot(b, 2);
      check("probe5 tiny budget", false);
    } catch (StackClone.CloneFailedException e) {
      check("probe5 tiny budget", e.reason() == StackClone.FailReason.ALLOC_FAILED);
    }
    check("probe5 owner unchanged after alloc failure", bBefore.equals(ownerState(b)));
    try {
      StackClone.snapshot(b, -1);
      check("probe5 negative budget", false);
    } catch (StackClone.CloneFailedException e) {
      check("probe5 negative budget", e.reason() == StackClone.FailReason.ALLOC_FAILED);
    }
    // Exact budget succeeds (stop 1 + apply/r 2 = 3 live ref slots).
    try {
      StackClone.Snapshot exact = StackClone.snapshot(b, 3);
      check("probe5 exact budget succeeds", exact.totalRefs() == 3);
    } catch (StackClone.CloneFailedException e) {
      check("probe5 exact budget succeeds (" + e.reason() + ")", false);
    }
  }

  private static void cyclicLinkCases() {
    // Case A: saved segment revisits the live arrays (array cycle).
    Fiber f = fiber(1 << 20);
    Info mark = Info.block(new NopCode("mark"), 0, Abi.RETURN_POINT, "mark", 0, 0, 1, 2);
    for (int i = 0; i < 400; i++) {
      pushFrame(f, mark, new long[] {i}, new Object[] {new Object(), new Object()});
    }
    int wordsBefore = f.stackDepthWords();
    int refsBefore = f.stackDepthRefs();
    try {
      Field wsF = Fiber.class.getDeclaredField("ws");
      Field rsF = Fiber.class.getDeclaredField("rs");
      Field wspF = Fiber.class.getDeclaredField("wsp");
      Field rspF = Fiber.class.getDeclaredField("rsp");
      Field rhwF = Fiber.class.getDeclaredField("rhw");
      wsF.setAccessible(true);
      rsF.setAccessible(true);
      wspF.setAccessible(true);
      rspF.setAccessible(true);
      rhwF.setAccessible(true);
      long[] ws = (long[]) wsF.get(f);
      Object[] rs = (Object[]) rsF.get(f);
      int wsp = wspF.getInt(f);
      int rsp = rspF.getInt(f);
      int rhw = rhwF.getInt(f);
      // Sanity: this fiber really spilled (base link present).
      check("probe5 spill present for cycle case", rsp >= 2 && rs[1] == UnderflowFrame.frame());
      rs[0] = new Fiber.SavedSegment(ws, rs, wsp, rsp, rhw);
      try {
        StackClone.snapshot(f);
        check("probe5 array cycle", false);
      } catch (StackClone.CloneFailedException e) {
        check("probe5 array cycle", e.reason() == StackClone.FailReason.CYCLIC_LINK);
      }
      // Never call stackSummary on the cyclic fiber (unbounded walk); the
      // field-only depth fingerprint must be untouched.
      check("probe5 owner depths unchanged after cycle",
          f.stackDepthWords() == wordsBefore && f.stackDepthRefs() == refsBefore);
    } catch (ReflectiveOperationException e) {
      check("probe5 array cycle setup (" + e + ")", false);
    }

    // Case B: a saved link points at itself (link cycle).
    Fiber g = fiber(1 << 20);
    try {
      Field wsF = Fiber.class.getDeclaredField("ws");
      Field rsF = Fiber.class.getDeclaredField("rs");
      Field wspF = Fiber.class.getDeclaredField("wsp");
      Field rspF = Fiber.class.getDeclaredField("rsp");
      Field rhwF = Fiber.class.getDeclaredField("rhw");
      for (Field fld : new Field[] {wsF, rsF, wspF, rspF, rhwF}) {
        fld.setAccessible(true);
      }
      long[] linkWs = new long[Abi.INITIAL_STACK];
      Object[] linkRs = new Object[Abi.INITIAL_STACK];
      // A minimal linked segment: stop frame above a self-referential base.
      linkRs[0] = null; // Patched to the self link below.
      linkRs[1] = UnderflowFrame.frame();
      linkRs[2] = Stop.frame(0, 1);
      Fiber.SavedSegment self = new Fiber.SavedSegment(linkWs, linkRs, 0, 3, 3);
      linkRs[0] = self;
      // Live tip: canonical spill layout (link, UNDERFLOW, one stop frame).
      Object[] tipRs = (Object[]) rsF.get(g);
      tipRs[0] = self;
      tipRs[1] = UnderflowFrame.frame();
      tipRs[2] = Stop.frame(0, 1);
      rspF.setInt(g, 3);
      rhwF.setInt(g, 3);
      int wBefore = g.stackDepthWords();
      int rBefore = g.stackDepthRefs();
      try {
        StackClone.snapshot(g);
        check("probe5 link cycle", false);
      } catch (StackClone.CloneFailedException e) {
        check("probe5 link cycle", e.reason() == StackClone.FailReason.CYCLIC_LINK);
      }
      check("probe5 owner depths unchanged after link cycle",
          g.stackDepthWords() == wBefore && g.stackDepthRefs() == rBefore);
    } catch (ReflectiveOperationException e) {
      check("probe5 link cycle setup (" + e + ")", false);
    }
  }

  // ------------------------------------------------------------- probe 6

  private static void probe6OomDiscriminator() {
    System.out.println("## probe6 OOME discriminator");
    // Injected heap exhaustion translates to the shared typed fault.
    try {
      StackClone.translateOom(() -> {
        throw new OutOfMemoryError("probe");
      });
      check("probe6 injected OOM translates", false);
    } catch (StackClone.CloneFailedException e) {
      check("probe6 injected OOM translates", e.reason() == StackClone.FailReason.OUT_OF_MEMORY);
      check("probe6 OOM fault is the shared instance", e == StackClone.outOfMemoryFault());
    }
    // Values pass through untouched.
    try {
      StackClone.Snapshot none = StackClone.translateOom(() -> null);
      check("probe6 value passes through", none == null);
    } catch (StackClone.CloneFailedException e) {
      check("probe6 value passes through (" + e.reason() + ")", false);
    }
    // Already-typed faults pass through with identity and reason intact.
    StackClone.CloneFailedException typed =
        new StackClone.CloneFailedException(StackClone.FailReason.CORRUPT_EXTENT, "probe");
    try {
      StackClone.translateOom(() -> {
        throw typed;
      });
      check("probe6 typed fault passes through", false);
    } catch (StackClone.CloneFailedException e) {
      check("probe6 typed fault passes through", e == typed);
    }
    // Only OutOfMemoryError translates; other throwables propagate.
    RuntimeException boom = new RuntimeException("probe");
    try {
      StackClone.translateOom(() -> {
        throw boom;
      });
      check("probe6 non-OOME throwable propagates", false);
    } catch (RuntimeException e) {
      check("probe6 non-OOME throwable propagates", e == boom);
    } catch (StackClone.CloneFailedException e) {
      check("probe6 non-OOME throwable propagates (" + e.reason() + ")", false);
    }
  }

  // ------------------------------------------------------------- boundary

  private static void boundaryCases() {
    System.out.println("## boundary cases");
    // Stop-only fiber.
    Fiber f = fiber(1 << 20);
    try {
      StackClone.Snapshot s = StackClone.snapshot(f);
      check("boundary stop-only segments", s.segmentCount() == 1);
      check("boundary stop-only frames",
          frameNames(s.framesBottomFirst()).equals(List.of("<stop>")));
      check("boundary stop-only totals", s.totalWords() == 0 && s.totalRefs() == 1);
    } catch (StackClone.CloneFailedException e) {
      check("boundary stop-only (" + e.reason() + ")", false);
    }
    // Void-only payload.
    Fiber v = fiber(1 << 20);
    pushFrame(v, ApplyFrame.voidFrame(), new long[0], new Object[0]);
    try {
      StackClone.Snapshot s = StackClone.snapshot(v);
      check("boundary void-only frames",
          frameNames(s.framesBottomFirst()).equals(List.of("<stop>", "<apply/v>")));
    } catch (StackClone.CloneFailedException e) {
      check("boundary void-only (" + e.reason() + ")", false);
    }
    // Deep three-segment stability with mixed frame kinds per segment.
    Fiber m = fiber(1 << 20);
    Info mark = Info.block(new NopCode("mark"), 0, Abi.RETURN_POINT, "mark", 0, 0, 1, 2);
    for (int i = 0; i < 350; i++) {
      pushFrame(m, mark, new long[] {i}, new Object[] {new Object(), new Object()});
    }
    Info handler = Info.block(new NopCode("h"), 0, Abi.FUNCTION, "h", 0, 1, 0, 0);
    if (!CatchFrame.push(m, handler, Abi.UNMASKED)) {
      throw new AssertionError("catch reserve");
    }
    for (int i = 0; i < 350; i++) {
      pushFrame(m, mark, new long[] {1000L + i}, new Object[] {new Object(), new Object()});
    }
    if (!MaskFrame.push(m, Abi.MASKED_UNINTERRUPTIBLE)) {
      throw new AssertionError("mask reserve");
    }
    for (int i = 0; i < 60; i++) {
      pushFrame(m, mark, new long[] {2000L + i}, new Object[] {new Object(), new Object()});
    }
    try {
      StackClone.Snapshot s = StackClone.snapshot(m);
      check("boundary deep three segments", s.segmentCount() == 3);
      List<String> names = frameNames(s.framesBottomFirst());
      check("boundary deep catch present", names.contains("<catch>"));
      check("boundary deep mask present", names.contains("<mask>"));
      check("boundary deep bottom stop", names.get(0).equals("<stop>"));
      check("boundary deep totals match",
          s.totalWords() == m.stackDepthWords() && s.totalRefs() == m.stackDepthRefs());
    } catch (StackClone.CloneFailedException e) {
      check("boundary deep (" + e.reason() + ")", false);
    }
  }
}
