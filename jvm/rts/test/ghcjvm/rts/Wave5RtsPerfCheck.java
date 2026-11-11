// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * W5-3 slice check: thread-census index fast path plus sync/async exception
 * unwind and snapshot fast paths.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.rts.Wave5RtsPerfCheck}.
 */
public final class Wave5RtsPerfCheck {
  private Wave5RtsPerfCheck() {}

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

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t), "got " + t);
      return;
    }
    check(name, false, "no throw");
  }

  // ---------------------------------------------------------- scaffolding

  private static Linker programLinker() {
    try {
      return new Linker(Map.of());
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError(e);
    }
  }

  private static Scheduler collectingScheduler(int ncaps) {
    Scheduler s = new Scheduler(ncaps);
    s.attachProgram(programLinker());
    Weak.resetForTest();
    return s;
  }

  private static Fiber gateFiber() {
    Fiber gate = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    gate.pushInfo(Stop.frame(0, 1));
    gate.state = FiberState.BLOCKED;
    gate.next = ReEnter.frame();
    return gate;
  }

  /** Ordinary multi-slot frame (2W2R) using the base {@link Code#unwind}. */
  private static final class Wide extends Code {
    static final Wide CODE = new Wide();
    static final Info FRAME = Info.block(CODE, 0, Abi.FUNCTION, "w5-wide", 0, 0, 2, 2);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w5-wide ran");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  private static class TakesPayload extends Code {
    Info self;
    boolean saw;
    Object arg;

    @Override
    public int run(int label, Fiber f) {
      saw = true;
      arg = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Raiser extends Code {
    Info self;
    final HsException ex;

    Raiser(HsException ex) {
      this.ex = ex;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Once extends Code {
    Info self;
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return calls <= 1 ? Abi.CONTINUE : Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void pushWideFrames(Fiber f, int n) {
    if (!f.reserve(2 * n, 3 * n)) {
      throw new AssertionError("reserve failed: " + f.faultMessage());
    }
    for (int k = 0; k < n; k++) {
      f.pushW(k);
      f.pushW(-k);
      f.pushR(new Object());
      f.pushR(new Object());
      f.pushInfo(Wide.FRAME);
    }
  }

  /** Null every register; the post-unwind live-extent probe needs a clean bank. */
  private static void clearRegisters(Fiber f) {
    for (int i = 0; i < f.r.length; i++) {
      f.r[i] = null;
    }
  }

  // ---------------------------------------------------------- + census legs

  private static void spawnOrderAcrossCaps() {
    Scheduler s = new Scheduler(2);
    Fiber[] fibers = new Fiber[6];
    for (int i = 0; i < fibers.length; i++) {
      fibers[i] = s.newFiber(i % 2);
    }
    HsArray a = ThreadObserveOps.listThreads(s);
    check("census-length", a.length() == 6, "length=" + a.length());
    boolean order = true;
    boolean canonical = true;
    for (int i = 0; i < fibers.length; i++) {
      Object o = a.read(i);
      order &= o == ThreadId.forFiber(fibers[i]);
      canonical &= o == fibers[i].threadId;
    }
    check("census-spawn-order", order, "not spawn order");
    check("census-canonical", canonical, "holders not canonical");
    boolean ascending = true;
    for (int i = 0; i < fibers.length; i++) {
      ascending &= fibers[i].id == i + 1;
      ascending &= fibers[i].capId == i % 2;
    }
    check("census-ids-caps", ascending, "id/cap mismatch");
    HsArray b = ThreadObserveOps.listThreads(s);
    boolean sameContent = a != b && a.length() == b.length();
    for (int i = 0; sameContent && i < a.length(); i++) {
      sameContent &= a.read(i) == b.read(i);
    }
    check("census-fresh-snapshot", sameContent, "stale or aliased array");
  }

  private static void repeatedSnapshotStable() {
    Scheduler s = new Scheduler(2);
    for (int i = 0; i < 8; i++) {
      s.newFiber(i % 2);
    }
    HsArray first = ThreadObserveOps.listThreads(s);
    boolean stable = true;
    for (int k = 0; k < 200; k++) {
      HsArray got = ThreadObserveOps.listThreads(s);
      if (got.length() != first.length()) {
        stable = false;
        break;
      }
      for (int i = 0; i < got.length(); i++) {
        if (got.read(i) != first.read(i)) {
          stable = false;
          break;
        }
      }
      if (!stable) {
        break;
      }
    }
    check("census-repeat-stable", stable, "snapshot moved under no mutation");
    Set<ThreadId> seen = new HashSet<>();
    boolean coherent = first.length() == 8;
    for (int i = 0; coherent && i < first.length(); i++) {
      coherent &= first.read(i) instanceof ThreadId t && seen.add(t);
    }
    check("census-coherent", coherent, "non-holder or duplicate");
  }

  // ---------------------------------------------------------- + prune/timing

  private static void deadHistoryPruned() throws Exception {
    Scheduler s = collectingScheduler(1);
    int dead = 3000;
    List<Fiber> all = new ArrayList<>(dead);
    for (int i = 0; i < dead; i++) {
      all.add(s.newFiber(0));
    }
    HsArray pre = ThreadObserveOps.listThreads(s);
    check("prune-pre-listed", pre.length() == dead, "length=" + pre.length());
    long t0 = System.nanoTime();
    int reps = 500;
    for (int k = 0; k < reps; k++) {
      HsArray got = ThreadObserveOps.listThreads(s);
      if (got.length() != dead) {
        check("prune-pre-stable", false, "length=" + got.length());
        return;
      }
    }
    long beforeNs = System.nanoTime() - t0;
    System.out.println("w5-census-before-ns " + beforeNs + " (reps=" + reps + " live=" + dead + ")");
    WeakReference<Fiber> w0 = new WeakReference<>(all.get(0));
    WeakReference<Fiber> w1 = new WeakReference<>(all.get(1));
    WeakReference<Fiber> w2 = new WeakReference<>(all.get(2));
    for (Fiber f : all) {
      f.state = FiberState.DONE;
      s.block(f);
    }
    pre = null;
    all = null;
    ThreadCensus.CollectResult r = ThreadCensus.collect(s, gateFiber());
    check("prune-published", r.published() && !r.pass.aborted,
        "outcome=" + r.outcome + " reason=" + r.reason);
    HsArray post = ThreadObserveOps.listThreads(s);
    check("prune-post-empty", post.length() == 0, "length=" + post.length());
    check("prune-registry-empty", s.fibersSnapshot().isEmpty(),
        "size=" + s.fibersSnapshot().size());
    long t1 = System.nanoTime();
    for (int k = 0; k < reps; k++) {
      HsArray got = ThreadObserveOps.listThreads(s);
      if (got.length() != 0) {
        check("prune-post-stable", false, "length=" + got.length());
        return;
      }
    }
    long afterNs = System.nanoTime() - t1;
    System.out.println("w5-census-after-ns " + afterNs + " (reps=" + reps + " live=0)");
    check("prune-faster", afterNs < beforeNs, beforeNs + " -> " + afterNs);
    post = null;
    // Drop the collection evidence: the pass snapshot strongly lists every
    // captured fiber until released, which would mask a census leak.
    r = null;
    for (int i = 0; i < 100 && (w0.get() != null || w1.get() != null || w2.get() != null); i++) {
      System.gc();
      byte[] pressure = new byte[1 << 20];
      if (pressure.length == 0) {
        System.out.print("");
      }
      try {
        Thread.sleep(5);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        break;
      }
    }
    check("prune-gc-reclaimed", w0.get() == null && w1.get() == null && w2.get() == null,
        "census still retains completed fibers");
  }

  // ---------------------------------------------------------- + unwind legs

  private static void deepSyncUnwind() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 200000, false);
    f.scheduler = new Scheduler(1);
    f.capId = 0;
    f.pushInfo(Stop.frame(0, 0));
    TakesPayload handler = new TakesPayload();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "w5-handler", 0, 0, 0, 0);
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
      check("sync-push-catch", false, "reserve failed");
      return;
    }
    int frames = 1500;
    pushWideFrames(f, frames);
    Object payload = new Object();
    Raiser raiser = new Raiser(new HsException(HsException.USER, payload));
    raiser.self = Info.block(raiser, 0, Abi.FUNCTION, "w5-raiser", 0, 0, 0, 0);
    f.next = raiser.self;
    long t0 = System.nanoTime();
    int status = Dispatcher.run(f);
    long tookNs = System.nanoTime() - t0;
    System.out.println("w5-sync-unwind-ns " + tookNs + " (frames=" + frames + " 2W2R)");
    check("sync-status", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
    check("sync-handler", handler.saw && handler.arg == payload, "saw=" + handler.saw);
    check("sync-no-raise", f.raised == null && !f.deliveringAsync, "leak");
    check("sync-shallow", f.stackDepthRefs() <= 4, "depth=" + f.stackDepthRefs());
    clearRegisters(f);
    String violation = f.liveExtentViolation(Stop.frame(0, 0));
    check("sync-cleared", violation == null, violation);
  }

  private static void asyncDeepUnwind() {
    // Deep stacks need a large limit; newFiber pins 64 slots per lane, so
    // this leg wires an equivalent scheduler-bound fiber directly (same
    // harness/capability configuration a fork would install; the census is
    // irrelevant here since the fiber is never enumerated).
    Scheduler s = new Scheduler(1);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 200000, false);
    f.scheduler = s;
    f.capId = 0;
    f.asyncHarness = s.caps.get(0).async;
    f.state = FiberState.RUNNING;
    f.yieldToScheduler = false;
    f.mask = Abi.UNMASKED;
    f.pushInfo(Stop.frame(0, 0));
    TakesPayload handler = new TakesPayload();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "w5-ahandler", 0, 0, 0, 0);
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
      check("async-push-catch", false, "reserve failed");
      return;
    }
    int frames = 500;
    pushWideFrames(f, frames);
    Object payload = new Object();
    f.next = Stop.frame(0, 0);
    AsyncHarness h = f.asyncHarness;
    h.throwTo(f, new HsException(HsException.USER, payload), "w5-async");
    long t0 = System.nanoTime();
    int status = Dispatcher.run(f);
    long tookNs = System.nanoTime() - t0;
    System.out.println("w5-async-unwind-ns " + tookNs + " (frames=" + frames + " 2W2R)");
    check("async-status", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
    check("async-handler", handler.saw && handler.arg == payload, "saw=" + handler.saw);
    check("async-settled",
        !f.deliveringAsync && f.raised == null && !f.hasPendingAsync(),
        "delivering=" + f.deliveringAsync + " pending=" + f.pendingAsyncCount());
    clearRegisters(f);
    String violation = f.liveExtentViolation(Stop.frame(0, 0));
    check("async-cleared", violation == null, violation);
  }

  private static void underflowSyncUnwind() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 200000, false);
    f.scheduler = new Scheduler(1);
    f.capId = 0;
    f.pushInfo(Stop.frame(0, 0));
    TakesPayload handler = new TakesPayload();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "w5-uhandler", 0, 0, 0, 0);
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
      check("under-push-catch", false, "reserve failed");
      return;
    }
    f.pushW(7L);
    f.pushW(8L);
    f.pushR(new Object());
    f.pushR(new Object());
    f.pushInfo(Wide.FRAME);
    // Force a segment spill: one live frame plus a request past the 1024-slot
    // segment quantum (words fit the fresh segment, refs + link pair fit).
    if (!f.reserve(1024, 3)) {
      check("under-spill", false, "reserve failed: " + f.faultMessage());
      return;
    }
    check("under-spilled", f.stackDepthRefs() >= 2
        && f.topInfo() == UnderflowFrame.frame(), "no underflow link");
    pushWideFrames(f, 50);
    Object payload = new Object();
    Raiser raiser = new Raiser(new HsException(HsException.USER, payload));
    raiser.self = Info.block(raiser, 0, Abi.FUNCTION, "w5-uraiser", 0, 0, 0, 0);
    f.next = raiser.self;
    int status = Dispatcher.run(f);
    check("under-status", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
    check("under-handler", handler.saw && handler.arg == payload, "saw=" + handler.saw);
    clearRegisters(f);
    String violation = f.liveExtentViolation(Stop.frame(0, 0));
    check("under-cleared", violation == null, violation);
  }

  private static void maskRestored() {
    // Handler RETURNS into an After continuation below the catch, so the
    // MaskFrame restore runs on the normal return path (a DONE handler would
    // bypass it with the thread, whose mask dies with it).
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 200000, false);
    f.scheduler = new Scheduler(1);
    f.capId = 0;
    f.mask = Abi.UNMASKED;
    f.pushInfo(Stop.frame(0, 0));
    final int[] afterMask = {-1};
    final Object[] afterArg = {null};
    Code afterCode =
        new Code() {
          Info self = Info.block(this, 0, Abi.RETURN_POINT, "w5-after", 0, 1, 0, 1);

          @Override
          public int run(int label, Fiber g) {
            g.popR(); // Info
            afterArg[0] = g.popR();
            afterMask[0] = g.mask;
            return Abi.DONE;
          }

          @Override
          public Info info(int label) {
            return self;
          }
        };
    Object canary = new Object();
    f.pushR(canary);
    f.pushInfo(afterCode.info(0));
    final int[] seenMask = {-1};
    TakesPayload handler =
        new TakesPayload() {
          @Override
          public int run(int label, Fiber g) {
            seenMask[0] = g.mask;
            saw = true;
            arg = g.r[0];
            return Abi.RETURN;
          }
        };
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "w5-mhandler", 0, 0, 0, 0);
    if (!CatchFrame.push(f, handler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
      check("mask-push-catch", false, "reserve failed");
      return;
    }
    pushWideFrames(f, 20);
    Object payload = new Object();
    Raiser raiser = new Raiser(new HsException(HsException.USER, payload));
    raiser.self = Info.block(raiser, 0, Abi.FUNCTION, "w5-mraiser", 0, 0, 0, 0);
    f.next = raiser.self;
    int status = Dispatcher.run(f);
    check("mask-status", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
    check("mask-handler-masked",
        handler.saw && handler.arg == payload && seenMask[0] == Abi.MASKED_INTERRUPTIBLE,
        "saw=" + handler.saw + " mask=" + seenMask[0]);
    check("mask-restored",
        afterMask[0] == Abi.UNMASKED && afterArg[0] == canary && f.mask == Abi.UNMASKED,
        "after=" + afterMask[0] + " mask=" + f.mask);
    // Only the Stop bottom frame remains (its own Info slot).
    check("mask-empty", f.stackDepthWords() == 0 && f.stackDepthRefs() == 1,
        "w=" + f.stackDepthWords() + " r=" + f.stackDepthRefs());
  }

  private static void updateFrameSync() {
    Info entry = Info.block(Wide.CODE, 0, Abi.THUNK, "w5-thunk-body", 0, 0, 0, 0);
    // USER raise past an update frame publishes a re-raise indirection.
    {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 200000, false);
      f.scheduler = new Scheduler(1);
      f.capId = 0;
      f.pushInfo(Stop.frame(0, 0));
      TakesPayload handler = new TakesPayload();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "w5-uh", 0, 0, 0, 0);
      if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
        check("update-push-catch", false, "reserve failed");
        return;
      }
      Thunk t = Thunk.of0(entry);
      int entered = t.enter(f);
      check("update-claimed", entered == Abi.CONTINUE && t.stateAcquire() == Thunk.BLACKHOLE,
          "status=" + entered + " state=" + t.stateAcquire());
      pushWideFrames(f, 10);
      Object payload = new Object();
      Raiser raiser = new Raiser(new HsException(HsException.USER, payload));
      raiser.self = Info.block(raiser, 0, Abi.FUNCTION, "w5-uraiser", 0, 0, 0, 0);
      f.next = raiser.self;
      int status = Dispatcher.run(f);
      check("update-status", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
      check("update-handler", handler.saw && handler.arg == payload, "saw=" + handler.saw);
      check("update-reraise", t.stateAcquire() == Thunk.INDIRECTION,
          "state=" + t.stateAcquire());
    }
    // STACK_OVERFLOW past an update frame reverts instead of publishing.
    {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 200000, false);
      f.scheduler = new Scheduler(1);
      f.capId = 0;
      f.pushInfo(Stop.frame(0, 0));
      TakesPayload handler = new TakesPayload();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "w5-uh2", 0, 0, 0, 0);
      if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
        check("update-push-catch2", false, "reserve failed");
        return;
      }
      Thunk t = Thunk.of0(entry);
      int entered = t.enter(f);
      check("update-claimed2", entered == Abi.CONTINUE, "status=" + entered);
      pushWideFrames(f, 10);
      Raiser raiser = new Raiser(new HsException(HsException.STACK_OVERFLOW, new Object()));
      raiser.self = Info.block(raiser, 0, Abi.FUNCTION, "w5-uraiser2", 0, 0, 0, 0);
      f.next = raiser.self;
      int status = Dispatcher.run(f);
      check("update-status2", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
      check("update-reverted", t.stateAcquire() == Thunk.UNEVALUATED,
          "state=" + t.stateAcquire());
    }
  }

  // ---------------------------------------------------------- - failure legs

  private static void stmRetryBypass() {
    Info sentinel = Stop.frame(0, 0);
    // Direct geometry: retry bypasses the handler, restores the saved mask.
    {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      TakesPayload handler = new TakesPayload();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "w5-retry", 0, 0, 0, 0);
      if (!CatchFrame.push(f, handler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
        check("retry-push", false, "reserve failed");
        return;
      }
      f.mask = Abi.UNMASKED;
      f.raised = new HsException(HsException.STM_RETRY, null);
      f.next = sentinel;
      int st = f.topInfo().code.unwind(f);
      check("retry-bypass-direct",
          st == Abi.RAISE && !handler.saw && f.next == sentinel
              && f.raised != null && HsException.STM_RETRY.equals(f.raised.tag())
              && f.mask == Abi.MASKED_UNINTERRUPTIBLE,
          "st=" + st + " saw=" + handler.saw + " mask=" + f.mask);
    }
    // Compiled geometry: same bypass through the trampoline layout.
    {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      TakesPayload trampoline = new TakesPayload();
      trampoline.self = Info.block(trampoline, 0, Abi.FUNCTION, "w5-tramp", 0, 0, 0, 0);
      if (!CatchFrame.pushCompiled(f, trampoline.self, new Object(), Abi.MASKED_UNINTERRUPTIBLE)) {
        check("retry-push-compiled", false, "reserve failed");
        return;
      }
      f.mask = Abi.UNMASKED;
      f.raised = new HsException(HsException.STM_RETRY, null);
      f.next = sentinel;
      int st = f.topInfo().code.unwind(f);
      check("retry-bypass-compiled",
          st == Abi.RAISE && !handlerUsed(trampoline) && f.next == sentinel
              && f.raised != null && HsException.STM_RETRY.equals(f.raised.tag())
              && f.mask == Abi.MASKED_UNINTERRUPTIBLE,
          "st=" + st + " mask=" + f.mask);
    }
    // Positive control: a USER exception installs the direct handler.
    {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      TakesPayload handler = new TakesPayload();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "w5-user", 0, 0, 0, 0);
      if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
        check("retry-push-user", false, "reserve failed");
        return;
      }
      Object payload = new Object();
      f.mask = Abi.UNMASKED;
      f.raised = new HsException(HsException.USER, payload);
      f.next = sentinel;
      int st = f.topInfo().code.unwind(f);
      check("retry-user-installs",
          st == Abi.CONTINUE && f.next == handler.self && f.raised == null
              && f.skipAsyncPoll && f.r[0] == payload,
          "st=" + st + " next=" + f.next);
    }
  }

  private static boolean handlerUsed(TakesPayload h) {
    return h.saw;
  }

  private static void maskedAsyncStaysQueued() {
    Scheduler s = new Scheduler(1);
    Fiber f = MVarCheck.newUnqueued(s, 0);
    f.yieldToScheduler = false;
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    Once looper = new Once();
    looper.self = Info.block(looper, 0, Abi.FUNCTION, "w5-looper", 0, 0, 0, 0);
    TakesPayload handler = new TakesPayload();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "w5-masked", 0, 0, 0, 0);
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
      check("masked-push-catch", false, "reserve failed");
      return;
    }
    f.next = looper.self;
    f.asyncHarness.throwTo(f, new HsException(HsException.USER, new Object()), "w5-masked");
    int status = Dispatcher.run(f);
    check("masked-holds",
        status == Abi.DONE && !handler.saw && f.hasPendingAsync()
            && f.pendingAsyncCount() == 1 && !f.deliveringAsync,
        "status=" + status + " saw=" + handler.saw + " pending=" + f.pendingAsyncCount());
  }

  private static void underflowThrows() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    expectThrow("under-empty-unwind", IllegalStateException.class, () -> new Code() {
      @Override
      public int run(int label, Fiber g) {
        return Abi.DONE;
      }

      @Override
      public Info info(int label) {
        return null;
      }
    }.unwind(f));
    expectThrow("under-empty-popframe", IllegalStateException.class,
        () -> f.popFrame(Wide.FRAME));
    expectThrow("under-null-popframe", NullPointerException.class, () -> f.popFrame(null));
    Info bad = Info.block(Wide.CODE, 0, Abi.FUNCTION, "w5-bad", 0, 0, -1, -2);
    expectThrow("under-bad-slots", IllegalStateException.class, () -> f.popFrame(bad));
    expectThrow("under-empty-snap", IllegalStateException.class, () -> f.snapAndPop(Wide.FRAME));
    expectThrow("under-neg-words", IllegalStateException.class, () -> f.discardWords(-1));
    expectThrow("under-neg-refs", IllegalStateException.class, () -> f.discardRefs(-1));
    expectThrow("under-words-depth", IllegalStateException.class, () -> f.discardWords(1));
    expectThrow("under-refs-depth", IllegalStateException.class, () -> f.discardRefs(1));
    // Zero discards are no-ops on an empty stack.
    f.discardWords(0);
    f.discardRefs(0);
    check("under-zero-noop", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0, "moved");
    // Round-trip: bulk discard matches per-slot pops.
    if (!f.reserve(3, 3)) {
      check("under-reserve", false, "reserve failed");
      return;
    }
    Object a = new Object();
    Object b = new Object();
    f.pushW(11L);
    f.pushW(22L);
    f.pushR(a);
    f.pushR(b);
    f.pushInfo(Wide.FRAME);
    int refsBefore = f.stackDepthRefs();
    int wordsBefore = f.stackDepthWords();
    f.popFrame(Wide.FRAME);
    check("under-roundtrip",
        f.stackDepthRefs() == refsBefore - 3 && f.stackDepthWords() == wordsBefore - 2,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
  }

  // ---------------------------------------------------------- main

  public static void main(String[] args) throws Exception {
    spawnOrderAcrossCaps();
    repeatedSnapshotStable();
    deadHistoryPruned();
    deepSyncUnwind();
    asyncDeepUnwind();
    underflowSyncUnwind();
    maskRestored();
    updateFrameSync();
    stmRetryBypass();
    maskedAsyncStaysQueued();
    underflowThrows();
    System.out.println("wave5rtsperf-checks " + passed);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
