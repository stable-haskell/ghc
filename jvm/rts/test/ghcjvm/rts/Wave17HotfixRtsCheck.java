// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 17 hotfix 1 (W17-HF1) checks: precomputed {@link Info#unwindKind}
 * fast path, bounded range-unwind side stack, and the sticky {@code MVar}
 * episode with drain hysteresis.
 *
 * <p>Sections (all deterministic; every failure is collected and reported):
 * <ol>
 *   <li>{@code unwindKind} audit: every RTS {@link Code#unwind} override
 *       (all 16 sites, including the two private-nested classes and both
 *       {@code Stop} arities plus the multi-geometry {@code
 *       AnnotateStackFrame}) classifies {@code SPECIAL}/{@code CATCH},
 *       while ordinary {@code RETURN_POINT}/{@code FUNCTION}/{@code
 *       CONSTRUCTOR}/{@code THUNK} descriptors and {@code null} classify
 *       {@code NORMAL} — and {@link Fiber#isUnwindSpecial} agrees.</li>
 *   <li>1,000,000 equal-depth {@code ThunkUpdate} push/pop cycles with no
 *       enclosing {@code CatchFrame}: zero side-stack writes (arrays stay
 *       null, top stays 0).</li>
 *   <li>Same churn with an enclosing {@code CatchFrame}: bounded side
 *       stack (top &le; 2, capacity stays 16 — no {@code Arrays.copyOf}
 *       growth), then a synchronous {@code raise#} still jumps the range
 *       ({@code unwindFastJumps > 0}), catches, and updates blackholes.</li>
 *   <li>Normal return past a {@code CatchFrame} resets the lowest-catch
 *       bound, so later {@code ThunkUpdate} pushes record nothing.</li>
 *   <li>L3/L4 blackhole settlement on sync {@code raise#}: a {@code USER}
 *       raise publishes re-raise indirections, a {@code STACK_OVERFLOW}
 *       raise reverts updatees.</li>
 *   <li>Async {@code throwTo} delivery to the same stack shape still
 *       installs the handler and terminates the fiber.</li>
 *   <li>Special pushes during {@code deliveringAsync} are still recorded:
 *       the handler-install {@code MaskFrame} that {@code CatchFrame}
 *       pushes while delivery is armed stays live afterwards, so a later
 *       synchronous {@code raise#} must run its unwind instead of
 *       bulk-skipping it (INV-STACK-002).</li>
 *   <li>Alternating contended {@code MVar} ping-pong across 2 fibers for
 *       50,000 rounds uses a single sticky episode, then uninstalls to the
 *       flat lock-free word after the hysteresis bound with zero retention
 *       of previous values, and reinstalls the same episode on renewed
 *       contention.</li>
 * </ol>
 *
 * <p>Note on {@code CatchFrame}: {@code ghcjvm.allowUserFfi} is read
 * dynamically on purpose — {@code Wave8ThrowToCheck} and {@code
 * DefectsRtsIoLinkWaveCheck} mutate that system property mid-JVM and
 * expect catch behavior to follow, so a {@code static final} cache would
 * freeze the first-read value and break them. Catch handling is cold
 * (exceptions only), so the per-catch read is not a hot-path cost.
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave17HotfixRtsCheck}.
 */
public final class Wave17HotfixRtsCheck {
  private Wave17HotfixRtsCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ------------------------------------------------------------ reflection

  private static Object fiberField(Fiber f, String name) throws Exception {
    Field fd = Fiber.class.getDeclaredField(name);
    fd.setAccessible(true);
    return fd.get(f);
  }

  private static int fiberInt(Fiber f, String name) throws Exception {
    Field fd = Fiber.class.getDeclaredField(name);
    fd.setAccessible(true);
    return fd.getInt(f);
  }

  private static Object mvarField(MVar m, String name) throws Exception {
    Field fd = MVar.class.getDeclaredField(name);
    fd.setAccessible(true);
    return fd.get(m);
  }

  private static Object episodeField(Object episode, String name) throws Exception {
    Field fd = episode.getClass().getDeclaredField(name);
    fd.setAccessible(true);
    return fd.get(episode);
  }

  private static Class<?> episodeClass(MVar m) throws Exception {
    Field fd = MVar.class.getDeclaredField("contended");
    fd.setAccessible(true);
    return fd.getType();
  }

  private static boolean mvarIsContended(MVar m) throws Exception {
    return episodeClass(m).isInstance(mvarField(m, "state"));
  }

  // ------------------------------------------------------------ scaffolding

  /** Default-unwind frame shape (ordinary generated return point). */
  private static final class CaseLike extends Code {
    private static final CaseLike CODE = new CaseLike();
    private static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "hf17-case", 0, 0, 0, 0);

    static Info frame() {
      return FRAME;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("hf17-case ran");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /** Raises when run. */
  private static final class Raiser extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "hf17-raise", 0, 0, 0, 0);
    final String tag;
    final Object payload;

    Raiser(String tag, Object payload) {
      this.tag = tag;
      this.payload = payload;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(new HsException(tag, payload));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Records the handler argument and the entry mask, then ends the fiber. */
  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "hf17-handler", 0, 1, 0, 0);
    Object got;
    int maskSeen = Integer.MIN_VALUE;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      maskSeen = f.mask;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Shared counting body for updatee thunks (must never run). */
  private static final class NeverBody extends Code {
    private final Info self = Info.thunk(this, 0, "hf17-never");
    int count;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      return f.raise(new HsException(HsException.USER, new Object()));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for unclaimed dummy updatees (never entered, never claimed). */
  private static final class DummyBody extends Code {
    private final Info self = Info.thunk(this, 0, "hf17-dummy");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("hf17-dummy ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk dummyThunk() {
    return new Thunk(new DummyBody().entry());
  }

  /**
   * O2R/GC-1 triad frame: an unknown {@link Code} subclass with a custom
   * unwind that verifies its live slots and records visit order. Never part
   * of the RTS known-sites table, so it pins the generic fallback.
   */
  private static final class CustomUnwind extends Code {
    static final List<Long> order = new ArrayList<>();
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "hf17-custom", 0, 0, 1, 1);
    final long mark;

    CustomUnwind(long mark) {
      this.mark = mark;
    }

    Info frame() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("hf17-custom ran");
    }

    @Override
    public int unwind(Fiber f) {
      Object top = f.popR();
      if (top != self) {
        return f.fault("hf17-custom foreign frame");
      }
      Object ref = f.popR();
      long w = f.popW();
      if (w != mark || !("c" + mark).equals(ref)) {
        return f.fault("hf17-custom state w=" + w + " ref=" + ref);
      }
      order.add(mark);
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Handler that records its argument and returns, so a completed raise
   * unwinds all the way back through {@code Stop} with an empty stack.
   */
  private static final class RestoringHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "hf17-restore", 0, 0, 0, 0);
    Object got;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Custom unwind that faults: must fault the fiber, never skip silently. */
  private static final class FaultUnwind extends Code {
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "hf17-faultuw", 0, 0, 0, 0);

    Info frame() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("hf17-faultuw ran");
    }

    @Override
    public int unwind(Fiber f) {
      return f.fault("hf17-custom-boom");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk claimedThunk(Fiber f, NeverBody body) {
    Thunk t = new Thunk(body.entry());
    if (!t.tryClaimForTest()) {
      throw new AssertionError("claim failed");
    }
    t.installUpdateFrameForTest(f);
    return t;
  }

  private static void pushCases(Fiber f, int n) {
    for (int k = 0; k < n; k++) {
      if (!f.reserve(0, 1)) {
        throw new AssertionError("reserve failed: " + f.faultMessage());
      }
      f.pushInfo(CaseLike.frame());
    }
  }

  // ---------------------------------------------------------- unwind audit

  private static void auditUnwindKind() throws Exception {
    check(
        "kind: update",
        ThunkUpdate.frame().unwindKind == Info.UNWIND_SPECIAL,
        "kind=" + ThunkUpdate.frame().unwindKind);
    check(
        "kind: catch",
        CatchFrame.frame().unwindKind == Info.UNWIND_CATCH,
        "kind=" + CatchFrame.frame().unwindKind);
    check(
        "kind: catch-compiled",
        CatchFrame.compiledFrame().unwindKind == Info.UNWIND_CATCH,
        "kind=" + CatchFrame.compiledFrame().unwindKind);
    check("kind: mask", MaskFrame.frame().unwindKind == Info.UNWIND_SPECIAL);
    check("kind: atomically", AtomicallyFrame.frame().unwindKind == Info.UNWIND_SPECIAL);
    check(
        "kind: atomically-restart",
        AtomicallyRestartFrame.frame().unwindKind == Info.UNWIND_SPECIAL);
    check("kind: catch-retry", CatchRetryFrame.frame().unwindKind == Info.UNWIND_SPECIAL);
    check("kind: catch-stm", CatchStmFrame.frame().unwindKind == Info.UNWIND_SPECIAL);
    check("kind: underflow", UnderflowFrame.frame().unwindKind == Info.UNWIND_SPECIAL);
    check("kind: r0seed", StmCatchOps.R0Seed.frame().unwindKind == Info.UNWIND_SPECIAL);
    check(
        "kind: enter-updatee",
        Thunk.EnterUpdatee.frame().unwindKind == Info.UNWIND_SPECIAL);
    check("kind: async-resume", AsyncResume.frame().unwindKind == Info.UNWIND_SPECIAL);
    check("kind: stop-00", Stop.frame(0, 0).unwindKind == Info.UNWIND_SPECIAL);
    check("kind: stop-12", Stop.frame(1, 2).unwindKind == Info.UNWIND_SPECIAL);
    check("kind: annotate", AnnotateStackFrame.frame().unwindKind == Info.UNWIND_SPECIAL);
    check(
        "kind: annotate-geom",
        AnnotateStackFrame.frameFor(1, 1).unwindKind == Info.UNWIND_SPECIAL);
    // Private-nested unwind frames: resolved by class name, never by Info
    // identity, so they classify without naming the hidden classes.
    Class<?> resumeMarker = Class.forName("ghcjvm.rts.ApStack$ResumeMarker");
    Method resumeFrame = resumeMarker.getDeclaredMethod("frame");
    resumeFrame.setAccessible(true);
    Info resumeInfo = (Info) resumeFrame.invoke(null);
    check(
        "kind: resume-marker",
        resumeInfo.unwindKind == Info.UNWIND_SPECIAL,
        "kind=" + resumeInfo.unwindKind);
    Field finalizerReturn = Scheduler.class.getDeclaredField("FINALIZER_NORMAL_RETURN");
    finalizerReturn.setAccessible(true);
    Info finalizerInfo = (Info) finalizerReturn.get(null);
    check(
        "kind: finalizer-return",
        finalizerInfo.unwindKind == Info.UNWIND_SPECIAL,
        "kind=" + finalizerInfo.unwindKind);
    // Ordinary frames stay normal.
    check("kind: default-case", CaseLike.frame().unwindKind == Info.UNWIND_NORMAL);
    check(
        "kind: function",
        Info.block(CaseLike.frame().code, 0, Abi.FUNCTION, "hf17-fn", 1, 1, 0, 0).unwindKind
            == Info.UNWIND_NORMAL);
    check(
        "kind: constructor",
        Info.constructor("HF17.Con", 1, new byte[] {Abi.REP_REF}).unwindKind
            == Info.UNWIND_NORMAL);
    check(
        "kind: thunk",
        Info.thunk(CaseLike.frame().code, 0, "hf17-th").unwindKind == Info.UNWIND_NORMAL);
    check(
        "kind: null-code",
        Info.block(null, 0, Abi.RETURN_POINT, "hf17-null", 0, 0, 0, 0).unwindKind
            == Info.UNWIND_NORMAL);
    // The compatibility predicate agrees on every audited site.
    check("compat: update", Fiber.isUnwindSpecial(ThunkUpdate.frame()));
    check("compat: catch", Fiber.isUnwindSpecial(CatchFrame.frame()));
    check("compat: catch-compiled", Fiber.isUnwindSpecial(CatchFrame.compiledFrame()));
    check("compat: stop", Fiber.isUnwindSpecial(Stop.frame(0, 0)));
    check("compat: annotate-geom", Fiber.isUnwindSpecial(AnnotateStackFrame.frameFor(1, 1)));
    check("compat: resume-marker", Fiber.isUnwindSpecial(resumeInfo));
    check("compat: finalizer-return", Fiber.isUnwindSpecial(finalizerInfo));
    check("compat: default-case", !Fiber.isUnwindSpecial(CaseLike.frame()));
    check("compat: null", !Fiber.isUnwindSpecial(null));
  }

  // --------------------------------------------- equal-depth churn, no catch

  private static final int CHURN = 1_000_000;

  private static void churnNoCatch() throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(0, 0));
    if (!f.reserve(0, 32)) {
      throw new AssertionError("reserve failed: " + f.faultMessage());
    }
    Thunk dummy = dummyThunk();
    for (int k = 0; k < CHURN; k++) {
      f.pushR(dummy);
      f.pushInfo(ThunkUpdate.frame());
      f.popR();
      f.popR();
    }
    check(
        "nochatch: side arrays never allocated",
        fiberField(f, "specialWsp") == null,
        "allocated without any catch on the stack");
    check("nochatch: side top zero", fiberInt(f, "specialTop") == 0);
  }

  // ------------------------------------------ equal-depth churn with catch

  private static void churnWithCatch() throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    RecordingHandler h = new RecordingHandler();
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed: " + f.faultMessage());
    }
    if (!f.reserve(0, 64)) {
      throw new AssertionError("reserve failed: " + f.faultMessage());
    }
    Thunk dummy = dummyThunk();
    for (int k = 0; k < CHURN; k++) {
      f.pushR(dummy);
      f.pushInfo(ThunkUpdate.frame());
      f.popR();
      f.popR();
    }
    // One catch entry plus one live equal-depth update entry, in the initial
    // 16-slot side arrays: no duplicate growth, no Arrays.copyOf doubling.
    check("catch: side top bounded", fiberInt(f, "specialTop") <= 2);
    Object specialRsp = fiberField(f, "specialRsp");
    check(
        "catch: side arrays never grew",
        specialRsp instanceof int[] && ((int[]) specialRsp).length == 16,
        "len=" + (specialRsp instanceof int[] ? ((int[]) specialRsp).length : -1));
    // A synchronous raise still jumps the range, catches, and updates.
    NeverBody body = new NeverBody();
    List<Thunk> updatees = new ArrayList<>();
    for (int k = 0; k < 3; k++) {
      updatees.add(claimedThunk(f, body));
    }
    pushCases(f, 5);
    Object payload = new Object();
    f.next = new Raiser(HsException.USER, payload).entry();
    int st = Dispatcher.run(f);
    check("catch: raise done", st == Abi.DONE, "st=" + st + " fault=" + f.faultMessage());
    check("catch: handler caught", h.got == payload, "got=" + h.got);
    check("catch: fast jumps engaged", f.unwindFastJumps > 0, "jumps=" + f.unwindFastJumps);
    boolean allIndirect = true;
    for (Thunk t : updatees) {
      if (t.stateAcquire() != Thunk.INDIRECTION) {
        allIndirect = false;
        break;
      }
    }
    check("catch: blackholes updated", allIndirect);
    check("catch: bodies never ran", body.count == 0, "count=" + body.count);
  }

  // ----------------------------------- catch reset after a normal return

  private static void catchResetAfterNormalReturn() throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    RecordingHandler h = new RecordingHandler();
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed: " + f.faultMessage());
    }
    // Normal return past the catch: direct pops, no Fiber pop helper, so no
    // side-stack trim runs here — staleness must resolve on the next record.
    f.popR(); // catch Info
    f.popR(); // handler
    f.popW(); // saved mask
    f.popR(); // stop Info
    if (!f.reserve(0, 32)) {
      throw new AssertionError("reserve failed: " + f.faultMessage());
    }
    Thunk dummy = dummyThunk();
    int[] before = (int[]) fiberField(f, "specialRsp");
    for (int k = 0; k < CHURN; k++) {
      f.pushR(dummy);
      f.pushInfo(ThunkUpdate.frame());
      f.popR();
      f.popR();
    }
    // The first push cleared the stale entries and reset the bound; every
    // later push early-returned with zero side-stack writes.
    check("reset: side top zero", fiberInt(f, "specialTop") == 0);
    check(
        "reset: bound cleared",
        fiberInt(f, "lowestCatchRsp") == Integer.MAX_VALUE,
        "lowest=" + fiberInt(f, "lowestCatchRsp"));
    check(
        "reset: arrays not regrown",
        fiberField(f, "specialRsp") == before,
        "reallocated after the reset");
  }

  // ------------------------------------------------------- L3/L4 blackholes

  private static void raiseL3L4() {
    // L3: a USER raise publishes re-raise indirections (never re-runs).
    NeverBody body3 = new NeverBody();
    RecordingHandler h3 = new RecordingHandler();
    Fiber f3 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f3.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f3, h3.self(), Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed");
    }
    List<Thunk> updatees3 = new ArrayList<>();
    for (int k = 0; k < 3; k++) {
      updatees3.add(claimedThunk(f3, body3));
    }
    pushCases(f3, 4);
    Object payload3 = new Object();
    f3.next = new Raiser(HsException.USER, payload3).entry();
    int st3 = Dispatcher.run(f3);
    check("l3: done", st3 == Abi.DONE, "st=" + st3 + " fault=" + f3.faultMessage());
    check("l3: handler caught", h3.got == payload3, "got=" + h3.got);
    boolean allIndirect = true;
    for (Thunk t : updatees3) {
      if (t.stateAcquire() != Thunk.INDIRECTION) {
        allIndirect = false;
        break;
      }
    }
    check("l3: published indirections", allIndirect);
    // L4: a STACK_OVERFLOW raise reverts updatees instead of publishing.
    NeverBody body4 = new NeverBody();
    RecordingHandler h4 = new RecordingHandler();
    Fiber f4 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f4.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f4, h4.self(), Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed");
    }
    List<Thunk> updatees4 = new ArrayList<>();
    for (int k = 0; k < 2; k++) {
      updatees4.add(claimedThunk(f4, body4));
    }
    pushCases(f4, 4);
    f4.next = new Raiser(HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow()).entry();
    int st4 = Dispatcher.run(f4);
    check("l4: done", st4 == Abi.DONE, "st=" + st4 + " fault=" + f4.faultMessage());
    check("l4: handler caught", h4.got != null, "got=" + h4.got);
    boolean allReverted = true;
    for (Thunk t : updatees4) {
      if (t.stateAcquire() != Thunk.UNEVALUATED) {
        allReverted = false;
        break;
      }
    }
    check("l4: updatees reverted", allReverted);
  }

  // ---------------------------------------------------------------- throwTo

  private static void throwToDelivers() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      NeverBody body = new NeverBody();
      RecordingHandler h = new RecordingHandler();
      Fiber target = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      target.pushInfo(Stop.frame(0, 0));
      if (!CatchFrame.push(target, h.self(), Abi.UNMASKED)) {
        throw new AssertionError("catch reserve failed");
      }
      List<Thunk> updatees = new ArrayList<>();
      for (int k = 0; k < 2; k++) {
        updatees.add(claimedThunk(target, body));
      }
      pushCases(target, 3);
      Object payload = new Object();
      String ack = s.throwTo(target, target, new HsException(HsException.USER, payload));
      check("throwto: delivered", "delivered".equals(ack), "ack=" + ack);
      int st = Dispatcher.run(target);
      check("throwto: done", st == Abi.DONE, "st=" + st + " fault=" + target.faultMessage());
      check("throwto: handler caught", h.got == payload, "got=" + h.got);
      boolean noneBlackholed = true;
      for (Thunk t : updatees) {
        if (t.stateAcquire() == Thunk.BLACKHOLE) {
          noneBlackholed = false;
          break;
        }
      }
      check("throwto: no stranded blackhole", noneBlackholed);
    } finally {
      s.unbindCarrier(0);
    }
  }

  // ------------------------------------------- async delivery recording

  private static boolean sideStackHas(Fiber f, Info want) throws Exception {
    Info[] infos = (Info[]) fiberField(f, "specialInfo");
    int top = fiberInt(f, "specialTop");
    if (infos == null) {
      return false;
    }
    for (int i = 0; i < top; i++) {
      if (infos[i] == want) {
        return true;
      }
    }
    return false;
  }

  private static void asyncDeliveryRecords() throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f, new RecordingHandler().self(), Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed");
    }
    if (!f.reserve(0, 32)) {
      throw new AssertionError("reserve failed");
    }
    // A live special must be recorded even while async delivery is armed:
    // the handler-install MaskFrame that CatchFrame pushes runs with
    // deliveringAsync still set and stays live afterwards. The range
    // pre-pass itself still bails during delivery; only the record path
    // stays exact.
    f.deliveringAsync = true;
    f.pushW(Abi.UNMASKED);
    f.pushInfo(MaskFrame.frame());
    f.deliveringAsync = false;
    check(
        "async: delivery push is recorded",
        fiberField(f, "specialWsp") != null && sideStackHas(f, MaskFrame.frame()));
    f.popR();
    f.popW();
  }

  // ------------------------------- async-install mask survives sync raise

  private static void asyncInstallMaskSurvivesSyncRaise() throws Exception {
    RecordingHandler outer = new RecordingHandler();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f, outer.self(), Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed");
    }
    // Simulate an async delivery to an inner catch: CatchFrame.installHandler
    // pushes the restore Mask while deliveringAsync is still armed, then
    // clears it. The Mask stays live above the outer catch.
    f.mask = Abi.UNMASKED;
    f.deliveringAsync = true;
    f.pushW(f.mask);
    f.pushInfo(MaskFrame.frame());
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    f.raised = null;
    f.deliveringAsync = false;
    check("async-mask: install mask recorded", sideStackHas(f, MaskFrame.frame()));
    pushCases(f, 3);
    Object payload = new Object();
    int st = f.raise(new HsException(HsException.USER, payload));
    check("async-mask: raise arms", st == Abi.RAISE, "st=" + st);
    // The pre-pass must have run the live Mask unwind, not bulk-skipped it:
    // the install word (UNMASKED) is restored before the outer catch takes
    // over. Skipping it leaves the fiber over-masked (INTERRUPTIBLE).
    check(
        "async-mask: mask restored by pre-pass",
        f.mask == Abi.UNMASKED,
        "mask=" + f.mask);
    check("async-mask: outer catch on top", f.topInfo() == CatchFrame.frame());
    check("async-mask: pre-pass engaged", f.unwindFastJumps > 0);
    // Complete through the dispatcher the standard way: the Raiser re-arms
    // the (idempotent) raise and the armed handler installs and runs.
    f.next = new Raiser(HsException.USER, payload).entry();
    int done = Dispatcher.run(f);
    check("async-mask: done", done == Abi.DONE, "st=" + done + " fault=" + f.faultMessage());
    check("async-mask: outer handler caught", outer.got == payload);
  }

  // -------------------------------------------------------- MVar ping-pong

  private static final int PING_ROUNDS = 50_000;

  /** One strict-alternation round: taker parks on empty, putter hands off. */
  private static boolean pingRound(MVar m, Fiber taker, Fiber putter, Object payload) {
    taker.state = FiberState.RUNNING;
    if (m.take(taker) != Abi.BLOCK || taker.state != FiberState.BLOCKED) {
      return false;
    }
    putter.r[1] = payload;
    if (m.put(putter) != Abi.CONTINUE) {
      return false;
    }
    return taker.state == FiberState.READY && payload.equals(taker.r[0]);
  }

  private static void mvarPingpong() throws Exception {
    List<String> trace = new ArrayList<>();
    MVar m = new MVar(trace);
    Fiber taker = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    Fiber putter = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    taker.next = ContinueResume.frame();
    putter.next = ContinueResume.frame();
    int delivered = 0;
    int firstBad = -1;
    for (int round = 0; round < PING_ROUNDS; round++) {
      if (!pingRound(m, taker, putter, Integer.valueOf(round))) {
        firstBad = round;
        break;
      }
      delivered++;
    }
    check(
        "mvar: 50k ping-pong delivered",
        delivered == PING_ROUNDS,
        "delivered=" + delivered + " firstBad=" + firstBad);
    check("mvar: queues drained", m.waiters() == 0, "waiters=" + m.waiters());
    check("mvar: empty at end", m.isEmpty());
    Object episode = mvarField(m, "contended");
    check("mvar: single sticky episode", episode != null);
    // Flat observed pairs: no waiter ever queues, so every hand-off drains
    // through the hysteresis counter until the episode uninstalls.
    Fiber io = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    io.next = ContinueResume.frame();
    boolean ioOk = true;
    for (int k = 0; k < 40 && ioOk; k++) {
      io.r[1] = Integer.valueOf(1_000_000 + k);
      ioOk = m.put(io) == Abi.CONTINUE && m.take(io) == Abi.CONTINUE;
    }
    check("mvar: flat pairs work", ioOk);
    check("mvar: uninstalled to flat", !mvarIsContended(m), "still contended");
    check("mvar: episode scrubbed", episodeField(episode, "val") == null);
    check(
        "mvar: episode empty",
        !((Boolean) episodeField(episode, "full")) && (Integer) episodeField(episode, "emptyHandOffs") == 0);
    check("mvar: empty after drain", m.isEmpty() && m.waiters() == 0);
    // Renewed contention reinstalls the SAME episode object: still one.
    taker.state = FiberState.RUNNING;
    boolean reparked =
        m.take(taker) == Abi.BLOCK && taker.state == FiberState.BLOCKED;
    putter.r[1] = "again";
    boolean rehandoff =
        reparked && m.put(putter) == Abi.CONTINUE && "again".equals(taker.r[0]);
    check("mvar: renewed contention hands off", rehandoff);
    check(
        "mvar: same episode reused",
        mvarField(m, "contended") == episode,
        "sticky episode replaced");
    // The previous values are unreachable: a delivered probe is collectable.
    io.r[1] = null;
    io.r[0] = null;
    taker.r[0] = null;
    Object probe = new Object();
    WeakReference<Object> weak = new WeakReference<>(probe);
    io.r[1] = probe;
    boolean probeOk = m.put(io) == Abi.CONTINUE && m.take(io) == Abi.CONTINUE;
    check("mvar: probe round-trips", probeOk && io.r[0] == probe, "r0=" + io.r[0]);
    io.r[1] = null;
    io.r[0] = null;
    probe = null;
    for (int k = 0; k < 3; k++) {
      System.gc();
      @SuppressWarnings("unused")
      byte[] garbage = new byte[1 << 20];
    }
    System.gc();
    check("mvar: probe collectable (no retention)", weak.get() == null);
  }

  // ------------------------------------------------------------------ main

  /**
   * O2R/GC-1 triad (opt.deep-unwound regression): an unknown {@link Code}
   * subclass with a custom unwind must classify SPECIAL and run through the
   * range pre-pass in order with live state — never bulk-skipped — while an
   * unknown subclass without an override stays NORMAL. A faulting custom
   * unwind faults the fiber instead of installing the handler.
   */
  private static void unknownCustomUnwind() {
    // (+) classification, with cross-checks on every compatible predicate.
    CustomUnwind probe = new CustomUnwind(1);
    check(
        "custom: unknown override is special",
        probe.frame().unwindKind == Info.UNWIND_SPECIAL,
        "kind=" + probe.frame().unwindKind);
    check("custom: compat special", Fiber.isUnwindSpecial(probe.frame()));
    check(
        "custom: dispatcher agrees",
        !Dispatcher.usesDefaultUnwind(CustomUnwind.class));
    check(
        "custom: plain stays normal",
        CaseLike.frame().unwindKind == Info.UNWIND_NORMAL
            && Dispatcher.usesDefaultUnwind(CaseLike.class));

    // (+) live run: 8 custom frames interleaved with ordinary frames under
    // one catch; the raise must visit every custom unwind LIFO in order.
    CustomUnwind.order.clear();
    RestoringHandler handler = new RestoringHandler();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f, handler.self(), Abi.UNMASKED)) {
      check("custom: catch reserve", false, f.faultMessage());
      return;
    }
    int depth = 8;
    for (int i = 0; i < depth; i++) {
      if (!f.reserve(1, 2)) {
        check("custom: reserve", false, f.faultMessage());
        return;
      }
      f.pushW(i + 1);
      f.pushR("c" + (i + 1));
      f.pushInfo(new CustomUnwind(i + 1).frame());
      if (!f.reserve(0, 1)) {
        check("custom: reserve ordinary", false, f.faultMessage());
        return;
      }
      f.pushInfo(CaseLike.frame());
    }
    Object payload = new Object();
    f.next = new Raiser(HsException.USER, payload).entry();
    int st = Dispatcher.run(f);
    check("custom: done", st == Abi.DONE, "st=" + st + " fault=" + f.faultMessage());
    check("custom: handler caught", handler.got == payload, "got=" + handler.got);
    List<Long> expected = new ArrayList<>();
    for (long k = depth; k >= 1; k--) {
      expected.add(k);
    }
    check("custom: lifo order", CustomUnwind.order.equals(expected),
        "order=" + CustomUnwind.order);
    check(
        "custom: stack restored",
        f.depthWords() == 0 && f.depthRefs() == 0,
        "w=" + f.depthWords() + " r=" + f.depthRefs());

    // (-) fault-closed: a faulting custom unwind faults the fiber; the
    // handler below must never install on the skipped frame.
    RecordingHandler handler2 = new RecordingHandler();
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    g.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(g, handler2.self(), Abi.UNMASKED)) {
      check("custom: fault catch reserve", false, g.faultMessage());
      return;
    }
    if (!g.reserve(0, 1)) {
      check("custom: fault reserve", false, g.faultMessage());
      return;
    }
    g.pushInfo(new FaultUnwind().frame());
    g.next = new Raiser(HsException.USER, new Object()).entry();
    int st2 = Dispatcher.run(g);
    check("custom: fault unwind faults", st2 == Abi.FAULT, "st=" + st2);
    check("custom: handler skipped on fault", handler2.got == null,
        "got=" + handler2.got);
    check(
        "custom: fault message",
        "hf17-custom-boom".equals(g.faultMessage()),
        "fault=" + g.faultMessage());
    CustomUnwind.order.clear();
  }

  public static void main(String[] args) throws Exception {
    auditUnwindKind();
    unknownCustomUnwind();
    churnNoCatch();
    churnWithCatch();
    catchResetAfterNormalReturn();
    raiseL3L4();
    throwToDelivers();
    asyncDeliveryRecords();
    asyncInstallMaskSurvivesSyncRaise();
    mvarPingpong();
    System.out.println("wave17-hotfix: " + checks + " checks, " + failures + " failures");
    if (failures != 0) {
      System.exit(1);
    }
  }
}

