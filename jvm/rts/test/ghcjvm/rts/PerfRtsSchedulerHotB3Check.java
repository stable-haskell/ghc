// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS scheduler hot-path
 * (step/dispatch + throwTo + bind + push/pop + blackhole-park) C2
 * inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface ({@code Scheduler}, {@code
 * Capability}, {@code Fiber}, {@code Thunk}): cold refusal/diagnostic string
 * concatenations move out of the hot entries into small cold builders
 * ({@code traceStepCapabilityRefuseSlow}, {@code traceYieldRefuseSlowLocked},
 * {@code secondCarrierFaultSlow}, {@code throwPushContinuationSpecialSlow},
 * {@code throwPopFrameUnderflowSlow}), the {@code throwTo} live-target
 * selection folds into the single-lock {@code throwToLiveProbeLocked} probe
 * returning a direct ack, a masked {@code ThrowToBlocker}, or a {@code
 * ThrowToSlowSel} record consumed by the cold {@code throwToForeignSlow} /
 * {@code throwToOwnerSlow} arms, and the {@code parkWaiter} self-loop,
 * lost-install-race, and post-park-resolution arms move to {@code
 * parkWaiterSelfLoopSlow} / {@code parkWaiterRacedSlow} / {@code
 * parkWaiterResolvedSlow}. Every refusal class and message is byte-identical,
 * VarHandle/JMM ordering, masking/interruptibility, update/CAF, and
 * INV-STACK-001..005 are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (touched hot
 *   entries fit {@code FreqInlineSize}, cold helpers present, hot entries
 *   carry zero {@code invokedynamic} string concats);</li>
 *   <li>positive (+): bind/unbind idempotence, continuation push and frame
 *   pop round-trips, blackhole self-loop raise, waiter park, published-value
 *   sharing, and the dead-target {@code throwTo} ack;</li>
 *   <li>negative (-): second-carrier, special-frame push, frame underflow,
 *   and null-handshake refusals fail closed with the exact pre-B3 refusal
 *   classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic fibers, capabilities, and
 * thunks only, no workload identity, one standard {@code java.vm.info} read
 * for the interpreter skip (zero flag-sprawl surface). Harness protocol:
 * {@code ok b3-<name>} per leg; any failure prints {@code FAIL b3-<name>}
 * and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsSchedulerHotB3Check}, plus the
 * {@code -Xint}, {@code TieredStopLevel=1}, and compact-headers variants.
 */
public final class PerfRtsSchedulerHotB3Check {
  private PerfRtsSchedulerHotB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure), "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesMsg(
      String name, Class<? extends Throwable> type, String cause, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure)
          && failure.getMessage() != null && failure.getMessage().contains(cause),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  // --- Shared fixtures. ---

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static Fiber checkingFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    if (!f.reserve(0, 32)) {
      throw new AssertionError("setup reserve: " + f.faultMessage());
    }
    return f;
  }

  private static Info frame(String name, int refSlots, int wordSlots) {
    return Info.block(FrameCode.INSTANCE, 0, Abi.RETURN_POINT, name, 0, 0, wordSlots, refSlots);
  }

  /** Never-entered code for synthetic frame descriptors. */
  private static final class FrameCode extends Code {
    static final FrameCode INSTANCE = new FrameCode();

    @Override
    public int run(int label, Fiber f) {
      return f.fault("b3 frame entered");
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "b3-frame", 0, 0, 0, 0);
    }
  }

  /** Code that overrides {@code unwind}: its frames are unwind-special. */
  private static final class SpecialCode extends Code {
    static final SpecialCode INSTANCE = new SpecialCode();

    @Override
    public int run(int label, Fiber f) {
      return f.fault("b3 special entered");
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.RETURN_POINT, "b3-special", 0, 0, 0, 0);
    }

    @Override
    public int unwind(Fiber f) {
      return Abi.FAULT;
    }
  }

  private static Info specialFrame() {
    return Info.block(SpecialCode.INSTANCE, 0, Abi.RETURN_POINT, "b3-special-push", 0, 0, 0, 0);
  }

  // --- Regression: real-.class C2 budget oracle. ---

  private static Map<String, int[]> codeShapes(Class<?> cls) throws Exception {
    Map<String, int[]> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
        var code = mm.code();
        if (code.isEmpty()) {
          continue;
        }
        final int[] shape = {0, 0};
        if (code.get() instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction ic) {
              shape[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                shape[1]++;
              }
            }
          }
        }
        String key = mm.methodName().stringValue() + mm.methodType().stringValue();
        out.put(key, shape);
      }
    }
    return out;
  }

  private static Map<String, int[]> codeShapes(Class<?> cls, String inner) throws Exception {
    Map<String, int[]> out = codeShapes(cls);
    Class<?> nested = Class.forName(cls.getName() + "$" + inner);
    String resource = cls.getSimpleName() + "$" + nested.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(resource + " bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
        if (mm.code().isEmpty()) {
          continue;
        }
        final int[] shape = {1, 0};
        out.putIfAbsent(
            inner + "#" + mm.methodName().stringValue() + mm.methodType().stringValue(), shape);
      }
    }
    return out;
  }

  private static void budget(Map<String, int[]> shapes, String name, String tag, int bound) {
    boolean found = false;
    for (Map.Entry<String, int[]> e : shapes.entrySet()) {
      if (!e.getKey().startsWith(name + "(")) {
        continue;
      }
      found = true;
      check("budget-present-" + tag, true);
      check("budget-" + tag, e.getValue()[0] <= bound,
          e.getKey() + "=" + e.getValue()[0] + "B (bound " + bound + "B)");
    }
    if (!found) {
      check("budget-present-" + tag, false, "no Code for " + name);
    }
  }

  private static void inlineBudgets() throws Exception {
    Map<String, int[]> cap = codeShapes(Capability.class);
    Map<String, int[]> fib = codeShapes(Fiber.class);
    Map<String, int[]> sched = codeShapes(Scheduler.class, "ThrowToSlowSel");
    Map<String, int[]> thunk = codeShapes(Thunk.class);
    // B3 hot core: every outlined hot entry fits HotSpot C2 FreqInlineSize.
    budget(cap, "casBind", "cap-bind", 325);
    budget(cap, "casUnbind", "cap-unbind", 325);
    budget(fib, "pushContinuation", "fiber-pushcont", 325);
    budget(fib, "popFrame", "fiber-popframe", 325);
    budget(sched, "throwTo", "sched-throwto", 325);
    budget(sched, "stepCapability", "sched-stepcap", 325);
    budget(sched, "runFastDispatch", "sched-runfast", 325);
    budget(sched, "runFastDispatchBatch", "sched-runfast-batch", 300);
    budget(sched, "stepCapabilityBatch", "sched-stepbatch", 325);
    budget(sched, "throwToLiveProbeLocked", "sched-probe", 325);
    budget(thunk, "enter", "thunk-enter", 325);
    budget(thunk, "parkWaiter", "thunk-parkwaiter", 325);
    budget(thunk, "enterIndirectee", "thunk-indirectee", 325);
    // The slow-path selection record exists and stays allocation-free on
    // the hot path (allocated only when every fast arm declines).
    boolean slowSel = false;
    for (String key : sched.keySet()) {
      if (key.startsWith("ThrowToSlowSel#<init>(")) {
        slowSel = true;
        break;
      }
    }
    check("budget-present-slow-sel", slowSel, "no ThrowToSlowSel Code");
  }

  private static void hotZeroIndy() throws Exception {
    Map<String, int[]> cap = codeShapes(Capability.class);
    Map<String, int[]> fib = codeShapes(Fiber.class);
    Map<String, int[]> sched = codeShapes(Scheduler.class, "ThrowToSlowSel");
    Map<String, int[]> thunk = codeShapes(Thunk.class);
    Map<String, Map<String, int[]>> owners = Map.of(
        "Capability", cap, "Fiber", fib, "Scheduler", sched, "Thunk", thunk);
    String[] hot = {"casBind", "casUnbind", "pushContinuation", "popFrame",
        "throwTo", "stepCapability", "stepCapabilityBatch", "runFastDispatch",
        "runFastDispatchBatch", "throwToLiveProbeLocked", "enter", "parkWaiter",
        "enterIndirectee"};
    List<String> offenders = new ArrayList<>();
    for (Map.Entry<String, Map<String, int[]>> owner : owners.entrySet()) {
      for (Map.Entry<String, int[]> e : owner.getValue().entrySet()) {
        for (String name : hot) {
          if (e.getKey().startsWith(name + "(") && e.getValue()[1] != 0) {
            offenders.add(owner.getKey() + "#" + e.getKey() + " indy=" + e.getValue()[1]);
          }
        }
      }
    }
    check("hot-zero-indy", offenders.isEmpty(), offenders.toString());
  }

  private static void coldHelpersPresent() {
    String[] helpers = {"Capability#secondCarrierFaultSlow",
        "Fiber#throwPushContinuationSpecialSlow", "Fiber#throwPopFrameUnderflowSlow",
        "Scheduler#traceStepCapabilityRefuseSlow", "Scheduler#traceYieldRefuseSlowLocked",
        "Scheduler#throwToForeignSlow", "Scheduler#throwToOwnerSlow",
        "Scheduler#throwToLiveProbeLocked",
        "Thunk#parkWaiterSelfLoopSlow", "Thunk#parkWaiterResolvedSlow",
        "Thunk#parkWaiterRacedSlow"};
    List<String> missing = new ArrayList<>();
    for (String helper : helpers) {
      String cls = helper.substring(0, helper.indexOf('#'));
      String method = helper.substring(helper.indexOf('#') + 1);
      boolean found = false;
      try {
        Class<?> c = Class.forName("ghcjvm.rts." + cls);
        for (java.lang.reflect.Method m : c.getDeclaredMethods()) {
          if (m.getName().equals(method)) {
            found = true;
            break;
          }
        }
      } catch (ClassNotFoundException e) {
        found = false;
      }
      if (!found) {
        missing.add(helper);
      }
    }
    try {
      Class.forName("ghcjvm.rts.Scheduler$ThrowToSlowSel");
    } catch (ClassNotFoundException e) {
      missing.add("Scheduler$ThrowToSlowSel");
    }
    check("cold-helpers-present", missing.isEmpty(), missing.toString());
  }

  // --- Positive (+): capability bind/unbind idempotence. ---

  private static void capBindRows() {
    Capability cap = new Capability(77);
    Thread self = Thread.currentThread();
    cap.casBind(self);
    check("cap-bind-idempotent", true);
    // Second bind by the owner is a no-op, not a fault.
    cap.casBind(self);
    check("cap-bind-rebind", true);
    cap.casUnbind(self);
    check("cap-unbind", true);
    // Unbind by a non-owner is a no-op CAS miss, never a throw.
    cap.casUnbind(self);
    check("cap-unbind-idempotent", true);
    // Rebind after release works.
    cap.casBind(self);
    cap.casUnbind(self);
    check("cap-bind-after-release", true);
  }

  // --- Positive (+): continuation push and frame pop round-trips. ---

  private static void fiberPushRows() {
    Fiber f = checkingFiber();
    int depth0 = f.stackDepthRefs();
    Info normal = frame("b3-pushcont", 0, 0);
    f.pushContinuation(normal);
    check("fiber-pushcont-normal",
        f.stackDepthRefs() == depth0 + 1 && f.topInfo() == normal,
        "depth=" + f.stackDepthRefs() + "/" + depth0);
    // A non-checking fiber accepts a special frame without recording.
    Fiber lax = bareFiber();
    if (!lax.reserve(0, 32)) {
      check("fiber-pushcont-lax-reserve", false, "" + lax.faultMessage());
      return;
    }
    check("fiber-pushcont-lax-reserve", true);
    int lax0 = lax.stackDepthRefs();
    lax.pushContinuation(specialFrame());
    check("fiber-pushcont-nonchecking-special",
        lax.stackDepthRefs() == lax0 + 1, "depth=" + lax.stackDepthRefs());
  }

  private static void fiberPopRows() {
    Fiber f = checkingFiber();
    Object v0 = new Object();
    Object v1 = new Object();
    Info info = frame("b3-popframe", 2, 1);
    f.pushR(v0);
    f.pushR(v1);
    f.pushInfo(info);
    f.pushW(7L);
    int top = f.stackDepthRefs();
    f.popFrame(info);
    check("fiber-popframe-roundtrip", f.stackDepthRefs() == top - 3,
        "depth=" + f.stackDepthRefs() + " top=" + top);
    check("fiber-popframe-nulls-info", f.rs[top - 1] == null, "slot live");
    check("fiber-popframe-nulls-ref0", f.rs[top - 3] == null, "slot live");
    check("fiber-popframe-nulls-ref1", f.rs[top - 2] == null, "slot live");
    // Zero-ref frame: the Info slot alone is nulled.
    Info bare = frame("b3-popframe-bare", 0, 0);
    f.pushInfo(bare);
    int top2 = f.stackDepthRefs();
    f.popFrame(bare);
    check("fiber-popframe-bare",
        f.stackDepthRefs() == top2 - 1 && f.rs[top2 - 1] == null,
        "depth=" + f.stackDepthRefs() + " top2=" + top2);
  }

  // --- Positive (+): blackhole self-loop, park, and value sharing. ---

  /** Thunk body that enters its own thunk (a compiled self-loop). */
  private static final class SelfEnter extends Code {
    private final Thunk[] box;
    private final Info self;
    int count;

    SelfEnter(Thunk[] box) {
      this.box = box;
      this.self = Info.thunk(this, 0, "b3-self-enter");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      f.r[0] = box[0];
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body that suspends mid-evaluation, leaving a real black hole. */
  private static final class SuspendBody extends Code {
    private final Info self;

    SuspendBody() {
      this.self = Info.thunk(this, 0, "b3-suspend");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.BLOCK;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "b3-enter-thunk", 0, 0, 0, 0);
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
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "b3-rec-handler", 0, 0, 0, 0);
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

  private static void blackholeSelfLoopRows() {
    Thunk[] box = new Thunk[1];
    SelfEnter body = new SelfEnter(box);
    Thunk t = new Thunk(body.entry());
    box[0] = t;
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("bh-selfloop-catch", false, "reserve failed");
      return;
    }
    check("bh-selfloop-catch", true);
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("bh-selfloop-raises",
        st == Abi.DONE && h.got == RtsExceptions.nonTermination() && body.count == 1,
        "st=" + st + " got=" + h.got + " count=" + body.count + " fault=" + f.faultMessage());
    check("bh-selfloop-updatee",
        t.stateAcquire() == Thunk.INDIRECTION, "state=" + t.stateAcquire());
  }

  private static void blackholeParkRows() {
    SuspendBody body = new SuspendBody();
    Thunk t = new Thunk(body.entry());
    Fiber owner = bareFiber();
    owner.pushInfo(Stop.frame(0, 0));
    owner.next = new EnterThunk(t).entry();
    int os = Dispatcher.run(owner);
    if (!(os == Abi.BLOCK && t.stateAcquire() == Thunk.BLACKHOLE)) {
      check("bh-owner-suspends", false, "st=" + os + " state=" + t.stateAcquire());
      return;
    }
    check("bh-owner-suspends", true);
    Fiber waiter = bareFiber();
    waiter.pushInfo(Stop.frame(0, 0));
    waiter.next = new EnterThunk(t).entry();
    int ws = Dispatcher.run(waiter);
    check("bh-waiter-parks",
        ws == Abi.BLOCK && waiter.blockedOn == t,
        "st=" + ws + " blockedOn=" + waiter.blockedOn + " fault=" + waiter.faultMessage());
  }

  private static void blackholeShareRows() {
    SuspendBody body = new SuspendBody();
    Thunk t = new Thunk(body.entry());
    Fiber owner = bareFiber();
    owner.pushInfo(Stop.frame(0, 0));
    owner.next = new EnterThunk(t).entry();
    int os = Dispatcher.run(owner);
    if (!(os == Abi.BLOCK && t.stateAcquire() == Thunk.BLACKHOLE)) {
      check("bh-share-suspends", false, "st=" + os + " state=" + t.stateAcquire());
      return;
    }
    check("bh-share-suspends", true);
    // Publish before a fresh waiter enters: the waiter shares the value
    // through the same indirectee tail the resolved park arm uses.
    Object published = new Con.C0(Info.constructor("B3.Unit", 1, new byte[0], new String[0]));
    t.publish(published);
    check("bh-share-published",
        t.stateAcquire() == Thunk.INDIRECTION, "state=" + t.stateAcquire());
    Fiber waiter = bareFiber();
    waiter.pushInfo(Stop.frame(0, 0));
    int st = t.enter(waiter);
    check("bh-share-value",
        st == Abi.RETURN && waiter.r[0] == published,
        "st=" + st + " r0=" + waiter.r[0]);
  }

  // --- Positive (+): the dead-target throwTo ack. ---

  private static void clearRunq(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      for (Fiber f : s.caps.get(cap).runq) {
        f.runQueueCap = -1;
      }
      s.caps.get(cap).runq.clear();
    }
  }

  private static void throwToDeadRows() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.state = FiberState.DONE;
      HsException ex = new HsException(HsException.USER, "b3-dead");
      String ack = s.throwTo(sender, target, ex);
      check("throwto-dead-ack", "dead".equals(ack), "ack=" + ack);
      check("throwto-dead-sender-unparked",
          sender.blockedOn == null && sender.state != FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
    } finally {
      s.unbindCarrier(0);
    }
  }

  // --- Positive (+): zero-allocation hot paths. ---

  private static final com.sun.management.ThreadMXBean ALLOC_MX =
      (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return ALLOC_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  /**
   * True under {@code -Xint}: the interpreter allocates (no inlining,
   * temporary boxes), so the zero-allocation legs are skipped there and
   * pinned by the default-mode run instead. Reads only the standard
   * {@code java.vm.info} property (zero flag-sprawl surface).
   */
  private static boolean interpretedMode() {
    return System.getProperty("java.vm.info", "").contains("interpreted");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
  }

  private static void zeroAllocBind() {
    if (interpretedMode()) {
      skip("zero-alloc-bind", "interpreter allocates; pinned by default mode");
      return;
    }
    Capability cap = new Capability(78);
    Thread self = Thread.currentThread();
    for (int k = 0; k < 100_000; k++) {
      cap.casBind(self);
      cap.casUnbind(self);
    }
    // Up to three measured windows, stopping at the first zero: a persistent
    // per-call allocator fails every window, while an isolated one-off JVM
    // blip on the measuring thread is absorbed without weakening the pin.
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 200_000; k++) {
        cap.casBind(self);
        cap.casUnbind(self);
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-bind", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }

  private static void zeroAllocPushPop() {
    if (interpretedMode()) {
      skip("zero-alloc-pushpop", "interpreter allocates; pinned by default mode");
      return;
    }
    Fiber f = checkingFiber();
    Info info = frame("b3-zeroalloc", 1, 1);
    Object v = new Object();
    // Balanced: pushR/pushInfo/pushW then popFrame consumes the frame plus
    // its declared ref slot, so the depth returns to its start every round.
    for (int k = 0; k < 20_000; k++) {
      f.pushR(v);
      f.pushInfo(info);
      f.pushW(1L);
      f.popFrame(info);
    }
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 40_000; k++) {
        f.pushR(v);
        f.pushInfo(info);
        f.pushW(1L);
        f.popFrame(info);
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-pushpop", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }

  // --- Negative (-): fail-closed refusals. ---

  private static void negativeCap() throws Exception {
    final Capability cap = new Capability(79);
    final CountDownLatch bound = new CountDownLatch(1);
    final CountDownLatch release = new CountDownLatch(1);
    Thread holder = new Thread(() -> {
      cap.casBind(Thread.currentThread());
      bound.countDown();
      try {
        release.await(30, TimeUnit.SECONDS);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
      } finally {
        cap.casUnbind(Thread.currentThread());
      }
    });
    holder.setDaemon(true);
    holder.start();
    if (!bound.await(30, TimeUnit.SECONDS)) {
      check("neg-cap-second-carrier", false, "holder never bound");
      return;
    }
    try {
      refusesMsg("neg-cap-second-carrier", IllegalStateException.class,
          "second carrier for capability 79 (Addition A)",
          () -> cap.casBind(Thread.currentThread()));
    } finally {
      release.countDown();
      holder.join(30_000);
    }
  }

  private static void negativeFiber() {
    refusesMsg("neg-pushcont-special", IllegalStateException.class,
        "pushContinuation of special frame", () -> checkingFiber().pushContinuation(specialFrame()));
    Fiber f = checkingFiber();
    int depth = f.stackDepthRefs();
    Info info = frame("b3-underflow", 4, 0);
    try {
      f.popFrame(info);
      check("neg-popframe-underflow", false, "admitted");
    } catch (IllegalStateException expected) {
      check("neg-popframe-underflow",
          expected.getMessage() != null && expected.getMessage().contains("popFrame: underflow"),
          "threw " + expected);
    }
    check("neg-popframe-underflow-pure", f.stackDepthRefs() == depth, "depth moved");
    refuses("neg-popframe-null", NullPointerException.class, () -> checkingFiber().popFrame(null));
  }

  private static void negativeThrowTo() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      HsException ex = new HsException(HsException.USER, "b3-neg");
      refuses("neg-throwto-null-target", NullPointerException.class,
          () -> s.throwTo(sender, null, ex));
      refuses("neg-throwto-null-sender", NullPointerException.class,
          () -> s.throwTo(null, target, ex));
      refuses("neg-throwto-null-ex", NullPointerException.class,
          () -> s.throwTo(sender, target, null));
      check("neg-throwto-null-pure",
          target.pendingAsyncCount() == 0 && target.raised == null && sender.blockedOn == null,
          "pending=" + target.pendingAsyncCount());
    } finally {
      s.unbindCarrier(0);
    }
  }

  public static void main(String[] args) throws Exception {
    // Prime the per-thread allocation counter once so first-use service init
    // never lands inside a measured zero-alloc window below.
    allocatedBytes();
    inlineBudgets();
    hotZeroIndy();
    coldHelpersPresent();
    capBindRows();
    fiberPushRows();
    fiberPopRows();
    blackholeSelfLoopRows();
    blackholeParkRows();
    blackholeShareRows();
    throwToDeadRows();
    zeroAllocBind();
    zeroAllocPushPop();
    negativeCap();
    negativeFiber();
    negativeThrowTo();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("b3-schedhot checks " + passed);
  }
}
