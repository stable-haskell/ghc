// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Wave 9-5: small-frame clearing, update completion, and FAST_RUNTIME gates,
 * plus the RTS stack/thunk defect fixes D-168 (ENTER fuel check), D-178
 * (owner-death revert walks every spilled segment), and D-180 (reverting an
 * AP_STACK claim restores INDIRECTION over the intact suspension).
 *
 * <p>Run: {@code java -Xmx1g -cp <classes> ghcjvm.rts.Wave9StackUpdateCheck}.
 * Passes with and without {@code -Dghcjvm.fastRuntime=true}.
 */
public final class Wave9StackUpdateCheck {
  private Wave9StackUpdateCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    d168EnterFuel();
    d178DeepRevert();
    d180ApStackRevert();
    clearSizes();
    updateCollapseAcrossSegments();
    unwindParityAndMask();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave9-stack-update-cases " + checks);
  }

  // ---------------------------------------------------------- D-168 helpers

  /** Block that enters a fixed target: sets r[0] and returns ENTER. */
  private static final class EnterTarget extends Code {
    final Object target;
    final Info self;

    EnterTarget(Object target, String name) {
      this.target = target;
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = target;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Block that enters a fixed thunk. */
  private static final class EnterThunk extends Code {
    final Thunk thunk;
    final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w9-enter-thunk", 0, 0, 0, 0);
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

  /** Block that returns a fixed value with no stack effect. */
  private static final class ValueBlock extends Code {
    final Object value;
    final Info self;

    ValueBlock(Object value, String name) {
      this.value = value;
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Never-run code for PAP/FUNCTION descriptor slots. */
  private static final class Nop0 extends Code {
    final Info self;

    Nop0(String name, int kind) {
      this.self = Info.block(this, 0, kind, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w9-nop ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Con con(int tag) {
    return Con.of(tag, new Object[0], new long[] {7});
  }

  private static Pap pap() {
    Info fun = new Nop0("w9-fun", Abi.FUNCTION).self;
    Info info = new Nop0("w9-pap", Abi.PAP).self;
    return new Pap(info, fun, new long[0], new Object[0], new byte[0], 1);
  }

  /**
   * D-168: ENTER on a Con or Pap with spent fuel yields with a resumable
   * f.next; with fuel it completes without yielding. Covers checking and
   * non-checking fibers (+ and - fuel cases).
   */
  private static void d168EnterFuel() {
    d168Target("con", con(1), false, 0);
    d168Target("con", con(2), false, Abi.DEFAULT_FUEL);
    d168Target("con", con(3), true, 0);
    d168Target("con", con(4), true, Abi.DEFAULT_FUEL);
    d168Target("pap", pap(), false, 0);
    d168Target("pap", pap(), false, Abi.DEFAULT_FUEL);
    d168Target("pap", pap(), true, 0);
    d168Target("pap", pap(), true, Abi.DEFAULT_FUEL);
    d168Thunk(false, 0);
    d168Thunk(false, Abi.DEFAULT_FUEL);
    d168Thunk(true, 0);
    d168Thunk(true, Abi.DEFAULT_FUEL);
  }

  private static void d168Target(String name, Object target, boolean checking, long fuel) {
    String tag = "d168-" + name + "-" + (checking ? "checking" : "plain") + "-fuel" + fuel;
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 100_000, checking);
    f.fuel = fuel;
    f.yieldToScheduler = true;
    Info stop = Stop.frame(0, 1);
    f.pushInfo(stop);
    f.next = new EnterTarget(target, tag).entry();
    int st = Dispatcher.run(f);
    if (fuel <= 0) {
      check(tag + " yields", st == Abi.YIELD, "st=" + st);
      check(tag + " next resumable", f.next == stop, "next=" + f.next);
      check(tag + " yielded once", f.yields == 1, "yields=" + f.yields);
      f.fuel = Abi.DEFAULT_FUEL;
      int st2 = Dispatcher.run(f);
      check(tag + " resume completes",
          st2 == Abi.DONE, "st2=" + st2 + " fault=" + f.faultMessage());
    } else {
      check(tag + " completes without yield",
          st == Abi.DONE, "st=" + st + " fault=" + f.faultMessage());
      check(tag + " no yield", f.yields == 0, "yields=" + f.yields);
    }
  }

  /** D-168 Thunk arm: a claimed-thunk ENTER with spent fuel also yields. */
  private static void d168Thunk(boolean checking, long fuel) {
    String tag = "d168-thunk-" + (checking ? "checking" : "plain") + "-fuel" + fuel;
    Con value = con(9);
    Thunk t = new Thunk(new ConstBody(value).entry());
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 100_000, checking);
    f.fuel = fuel;
    f.yieldToScheduler = true;
    Info stop = Stop.frame(0, 1);
    f.pushInfo(stop);
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    if (fuel <= 0) {
      check(tag + " yields", st == Abi.YIELD, "st=" + st);
      check(tag + " next is the body", f.next != null && f.next != stop,
          "next=" + f.next);
      f.fuel = Abi.DEFAULT_FUEL;
      int st2 = Dispatcher.run(f);
      check(tag + " resume completes",
          st2 == Abi.DONE && f.r[0] == value,
          "st2=" + st2 + " r0=" + f.r[0] + " fault=" + f.faultMessage());
      check(tag + " published", t.payload() == value,
          "payload=" + t.payload());
    } else {
      check(tag + " completes without yield",
          st == Abi.DONE && f.r[0] == value,
          "st=" + st + " r0=" + f.r[0] + " fault=" + f.faultMessage());
      check(tag + " no yield", f.yields == 0, "yields=" + f.yields);
    }
  }

  /** Thunk body returning a fixed value. */
  private static final class ConstBody extends Code {
    final Con value;
    final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "w9-const");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------------------------- D-178

  /**
   * D-178: 1,025+ spilled segments with an UPDATE frame only on the oldest
   * segment; the owner-death sweep must still revert that thunk. A 1,024-cap
   * walk leaves it BLACKHOLE (red).
   */
  private static void d178DeepRevert() {
    d178Tiny();
    int pairs = 527_000;
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 2_000_000, false);
    Thunk oldest = new Thunk(new ConstBody(con(11)).entry());
    if (!oldest.tryClaimForTest()) {
      check("d178-deep: claim", false, "claim failed");
      return;
    }
    oldest.installUpdateFrameForTest(f);
    for (int i = 0; i < pairs; i++) {
      if (!f.reserve(0, 2)) {
        check("d178-deep: fill reserve", false, String.valueOf(f.faultMessage()));
        return;
      }
      f.pushR("x");
      f.pushR("x");
    }
    int depth = f.stackDepthRefs();
    check("d178-deep: depth proves 1025+ segments",
        depth >= 1025 * 1024, "depth=" + depth);
    check("d178-deep: oldest black-holed before sweep",
        oldest.stateAcquire() == Thunk.BLACKHOLE,
        "state=" + oldest.stateAcquire());
    f.revertOwnedBlackholes();
    check("d178-deep: oldest reverted past 1024 segments",
        oldest.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + oldest.stateAcquire());
  }

  /** D-178 minus: a shallow stack still reverts. */
  private static void d178Tiny() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 100_000, false);
    Thunk t = new Thunk(new ConstBody(con(12)).entry());
    if (!t.tryClaimForTest()) {
      check("d178-tiny: claim", false, "claim failed");
      return;
    }
    t.installUpdateFrameForTest(f);
    f.revertOwnedBlackholes();
    check("d178-tiny: shallow revert", t.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + t.stateAcquire());
  }

  // ------------------------------------------------------------------- D-180

  /** Captured-environment sentinel for the guarded body. */
  private static final Object SENTINEL = new Object();

  /**
   * Thunk body that must never run after its environment was wiped: any
   * evaluation faults, so a reverted-to-UNEVALUATED ApStack claim goes red
   * here while the INDIRECTION resume stays green with count 0.
   */
  private static final class GuardedBody extends Code {
    final Info self;
    int count;

    GuardedBody() {
      this.self = Info.thunk(this, 0, "w9-guarded-body");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      return f.fault("guarded body ran after env wipe");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Bottom filler frame: pops 40 refs plus itself, passes r[0] through. */
  private static final class Filler40 extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w9-filler", 0, 0, 0, 40);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.popR();
      for (int i = 0; i < 40; i++) {
        f.popR();
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Resumption continuation: the first run overflows (stack-limit shaped),
   * later runs return the value. Proves a mid-restore STACK_OVERFLOW keeps
   * the suspension instead of discarding it.
   */
  private static final class CountingK extends Code {
    final Con value;
    final Info self;
    int runs;

    CountingK(Con value) {
      this.value = value;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w9-k", 0, 0, 0, 0);
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      if (runs++ == 0) {
        if (!f.reserve(0, 1 << 28)) {
          return f.reserveFailed();
        }
      }
      // Restored as a real frame: pop self like any K continuation, so the
      // return unwinds to the frame below instead of re-running this one.
      f.popR();
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Resumption continuation that always completes with the value. */
  private static final class ValueK extends Code {
    final Con value;
    final Info self;
    int runs;

    ValueK(Con value) {
      this.value = value;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w9-value-k", 0, 0, 0, 0);
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      // Restored as a real frame: pop self before returning.
      f.popR();
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class RecordingHandler extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w9-handler", 0, 0, 0, 0);
    Object got;
    int entryMask = -1;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      entryMask = f.mask;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static ApStack twoFrameAp(Filler40 filler, Info kSelf) {
    Object[] pads = new Object[40];
    Arrays.fill(pads, "pad");
    return new ApStack(List.of(
        new ApStack.FrameSnap(filler.self(), new long[0], pads),
        new ApStack.FrameSnap(kSelf, new long[0], new Object[0])));
  }

  private static void d180ApStackRevert() {
    d180BodyOverflow();
    d180EntryOverflow();
    d180OwnerDeath();
    d180PlainRevertStaysUnevaluated();
  }

  /**
   * D-180 mid-restore STACK_OVERFLOW: a claimed ApStack thunk whose resumed
   * computation overflows reverts to INDIRECTION over a fresh suspension
   * (the wiped body never runs) instead of UNEVALUATED. The old ApStack
   * instance stays entered forever (single-entry invariant); the revert
   * publishes a new ApStack over the same immutable frames so a roomier
   * re-entry runs the suspension to completion. Entry overflow (reserve
   * fails before the suspension starts) is covered by
   * {@link #d180EntryOverflow}.
   */
  private static void d180BodyOverflow() {
    Con value = con(21);
    Filler40 filler = new Filler40();
    CountingK k = new CountingK(value);
    ApStack ap = twoFrameAp(filler, k.self());
    GuardedBody body = new GuardedBody();
    Thunk t = new Thunk(body.entry(), new long[0], new Object[] {SENTINEL});
    if (!t.tryClaimForTest()) {
      check("d180-overflow: claim", false, "claim failed");
      return;
    }
    t.publishApStack(ap);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("d180-overflow: catch push", false, String.valueOf(f.faultMessage()));
      return;
    }
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("d180-overflow: overflow reaches the handler",
        st == Abi.DONE && h.got == RtsExceptions.stackOverflow(),
        "st=" + st + " got=" + h.got + " fault=" + f.faultMessage());
    check("d180-overflow: old suspension stays entered",
        ap.isEntered(),
        "entered=" + ap.isEntered());
    Object reverted = t.payload();
    check("d180-overflow: ApStack claim reverts to INDIRECTION over a fresh suspension",
        t.stateAcquire() == Thunk.INDIRECTION && reverted instanceof ApStack fresh
            && fresh != ap && !fresh.isEntered() && fresh.frames().equals(ap.frames()),
        "state=" + t.stateAcquire() + " payload=" + reverted);
    check("d180-overflow: wiped body never runs", body.count == 0,
        "count=" + body.count);
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    g.pushInfo(Stop.frame(0, 0));
    g.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(g);
    check("d180-overflow: roomy re-entry runs the suspension to completion",
        st2 == Abi.DONE && g.r[0] == value,
        "st2=" + st2 + " r0=" + g.r[0] + " fault=" + g.faultMessage());
    check("d180-overflow: re-entry updates to the final value without the body",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value && body.count == 0,
        "state=" + t.stateAcquire() + " payload=" + t.payload() + " count=" + body.count);
  }

  /**
   * D-180 entry overflow: a suspension that does not fit stays INDIRECTION
   * with the captured-env body untouched; a roomy re-entry completes without
   * running the body.
   */
  private static void d180EntryOverflow() {
    Con value = con(22);
    Filler40 filler = new Filler40();
    ValueK k = new ValueK(value);
    ApStack ap = twoFrameAp(filler, k.self());
    int chunkRefs = 41 + 1;
    GuardedBody body = new GuardedBody();
    Thunk t = new Thunk(body.entry(), new long[0], new Object[] {SENTINEL});
    if (!t.tryClaimForTest()) {
      check("d180-entry: claim", false, "claim failed");
      return;
    }
    t.publishApStack(ap);
    Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    probe.pushInfo(Stop.frame(0, 0));
    RecordingHandler probeH = new RecordingHandler();
    if (!CatchFrame.push(probe, probeH.self(), Abi.UNMASKED)) {
      check("d180-entry: probe push", false, "reserve failed");
      return;
    }
    int depth = probe.stackDepthRefs();
    int limit = depth + chunkRefs + 2 + 2 - 1;
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, false);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("d180-entry: catch push", false, String.valueOf(f.faultMessage()));
      return;
    }
    check("d180-entry: entry depth matches probe", f.stackDepthRefs() == depth,
        "depth=" + f.stackDepthRefs() + " want=" + depth);
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("d180-entry: overflow reaches the outer handler",
        st == Abi.DONE && h.got == RtsExceptions.stackOverflow(),
        "st=" + st + " got=" + h.got + " fault=" + f.faultMessage());
    check("d180-entry: suspension intact after entry overflow",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == ap && k.runs == 0
            && body.count == 0,
        "state=" + t.stateAcquire() + " k=" + k.runs + " body=" + body.count);
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    g.pushInfo(Stop.frame(0, 0));
    g.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(g);
    check("d180-entry: roomy re-entry resumes without the body",
        st2 == Abi.DONE && g.r[0] == value && body.count == 0,
        "st2=" + st2 + " r0=" + g.r[0] + " body=" + body.count
            + " fault=" + g.faultMessage());
  }

  /**
   * D-180 owner death: sweeping a fiber that died while claimed over an
   * ApStack restores INDIRECTION; a fresh fiber then resumes the suspension.
   * Covers both the pre-entry sweep (suspension untouched) and the post-entry
   * sweep (old instance entered, revert publishes a fresh ApStack).
   */
  private static void d180OwnerDeath() {
    d180OwnerDeathPreEntry();
    d180OwnerDeathPostEntry();
  }

  private static void d180OwnerDeathPreEntry() {
    Con value = con(23);
    Filler40 filler = new Filler40();
    ValueK k = new ValueK(value);
    ApStack ap = twoFrameAp(filler, k.self());
    GuardedBody body = new GuardedBody();
    Thunk t = new Thunk(body.entry(), new long[0], new Object[] {SENTINEL});
    if (!t.tryClaimForTest()) {
      check("d180-death: claim", false, "claim failed");
      return;
    }
    t.publishApStack(ap);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    f.pushInfo(Stop.frame(0, 0));
    int st = t.enter(f);
    check("d180-death: enter claims over the suspension", st == Abi.CONTINUE
        && t.stateAcquire() == Thunk.BLACKHOLE,
        "st=" + st + " state=" + t.stateAcquire());
    f.revertOwnedBlackholes();
    check("d180-death: sweep restores INDIRECTION over the ApStack",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == ap,
        "state=" + t.stateAcquire() + " payload=" + t.payload());
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    g.pushInfo(Stop.frame(0, 0));
    g.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(g);
    check("d180-death: fresh fiber resumes the ApStack",
        st2 == Abi.DONE && g.r[0] == value && body.count == 0,
        "st2=" + st2 + " r0=" + g.r[0] + " body=" + body.count
            + " fault=" + g.faultMessage());
  }

  /**
   * D-180 owner death after ApStack entry: the fiber dies after the
   * suspension was entered (frames restored), so the sweep must publish a
   * fresh ApStack over the same immutable frames; a second fiber then runs
   * it to completion without the wiped body.
   */
  private static void d180OwnerDeathPostEntry() {
    Con value = con(24);
    Filler40 filler = new Filler40();
    ValueK k = new ValueK(value);
    ApStack ap = twoFrameAp(filler, k.self());
    GuardedBody body = new GuardedBody();
    Thunk t = new Thunk(body.entry(), new long[0], new Object[] {SENTINEL});
    if (!t.tryClaimForTest()) {
      check("d180-death-entered: claim", false, "claim failed");
      return;
    }
    t.publishApStack(ap);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    f.pushInfo(Stop.frame(0, 0));
    int st = t.enter(f);
    check("d180-death-entered: enter claims over the suspension", st == Abi.CONTINUE
        && t.stateAcquire() == Thunk.BLACKHOLE,
        "st=" + st + " state=" + t.stateAcquire());
    int enterSt = ap.entry().code.run(0, f);
    check("d180-death-entered: ApStack entry consumes the suspension",
        enterSt == Abi.RETURN && ap.isEntered(),
        "enterSt=" + enterSt + " entered=" + ap.isEntered() + " fault=" + f.faultMessage());
    f.revertOwnedBlackholes();
    check("d180-death-entered: old suspension stays entered",
        ap.isEntered(),
        "entered=" + ap.isEntered());
    Object reverted = t.payload();
    check("d180-death-entered: sweep restores INDIRECTION over a fresh suspension",
        t.stateAcquire() == Thunk.INDIRECTION && reverted instanceof ApStack fresh
            && fresh != ap && !fresh.isEntered() && fresh.frames().equals(ap.frames()),
        "state=" + t.stateAcquire() + " payload=" + reverted);
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    g.pushInfo(Stop.frame(0, 0));
    g.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(g);
    check("d180-death-entered: fresh fiber runs the suspension to completion",
        st2 == Abi.DONE && g.r[0] == value,
        "st2=" + st2 + " r0=" + g.r[0] + " fault=" + g.faultMessage());
    check("d180-death-entered: re-entry updates to the final value without the body",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value && body.count == 0,
        "state=" + t.stateAcquire() + " payload=" + t.payload() + " count=" + body.count);
  }

  /** D-180 minus: a plain (non-ApStack) claim still reverts to UNEVALUATED. */
  private static void d180PlainRevertStaysUnevaluated() {
    GuardedBody body = new GuardedBody();
    Thunk t = new Thunk(body.entry(), new long[0], new Object[] {SENTINEL});
    if (!t.tryClaimForTest()) {
      check("d180-plain: claim", false, "claim failed");
      return;
    }
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    f.pushInfo(Stop.frame(0, 0));
    t.installUpdateFrameForTest(f);
    t.revertBlackhole();
    check("d180-plain: plain revert stays UNEVALUATED",
        t.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + t.stateAcquire());
  }

  // ------------------------------------------------- small-frame clearing

  /** Every popped reference slot above rsp must be null (INV-HEAP-002). */
  private static boolean stackClean(Fiber f) {
    Fiber.StackView v = f.exportForClone();
    for (int i = v.rsp; i < v.rs.length; i++) {
      if (v.rs[i] != null) {
        return false;
      }
    }
    return true;
  }

  private static void clearSizes() {
    int[] sizes = {0, 1, 2, 3, 4, 5, 32};
    for (int n : sizes) {
      Object[] a = new Object[n + 4];
      Arrays.fill(a, "v");
      Fiber.clearRefs(a, 2, 2 + n);
      boolean ok = true;
      for (int i = 0; i < 2; i++) {
        ok &= "v".equals(a[i]);
      }
      for (int i = 2; i < 2 + n; i++) {
        ok &= a[i] == null;
      }
      for (int i = 2 + n; i < a.length; i++) {
        ok &= "v".equals(a[i]);
      }
      check("clear-" + n + " direct", ok, "a=" + Arrays.toString(a));
    }
    for (int n : sizes) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 100_000, false);
      f.pushInfo(Stop.frame(0, 0));
      if (n > 0) {
        if (!f.reserve(0, n)) {
          check("clear-" + n + " discard setup", false, String.valueOf(f.faultMessage()));
          continue;
        }
        for (int i = 0; i < n; i++) {
          f.pushR("p");
        }
      }
      f.discardRefs(n);
      check("clear-" + n + " discard depth", f.stackDepthRefs() == 1,
          "depth=" + f.stackDepthRefs());
      check("clear-" + n + " discard clean", stackClean(f), "stale root");
    }
    Fiber neg = new Fiber(Abi.DEFAULT_FUEL, 100_000, false);
    try {
      neg.discardRefs(-1);
      check("clear-neg discardRefs(-1) throws", false, "no throw");
    } catch (IllegalStateException expected) {
      check("clear-neg discardRefs(-1) throws", true, "");
    }
    try {
      neg.discardRefs(999);
      check("clear-neg discardRefs overflow throws", false, "no throw");
    } catch (IllegalStateException expected) {
      check("clear-neg discardRefs overflow throws", true, "");
    }
    int[] frameSizes = {1, 2, 3, 4, 5, 32};
    for (int n : frameSizes) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 100_000, false);
      f.pushInfo(Stop.frame(0, 0));
      Info info = Info.block(new Nop0("w9-pop" + n, Abi.RETURN_POINT).self.code,
          0, Abi.RETURN_POINT, "w9-pop" + n, 0, 0, 0, n);
      if (!f.reserve(0, n + 1)) {
        check("clear-pop-" + n + " setup", false, String.valueOf(f.faultMessage()));
        continue;
      }
      for (int i = 0; i < n; i++) {
        f.pushR("q" + i);
      }
      f.pushInfo(info);
      int before = f.stackDepthRefs();
      f.popFrame(info);
      check("clear-pop-" + n + " depth", f.stackDepthRefs() == before - (n + 1),
          "depth=" + f.stackDepthRefs() + " before=" + before);
      check("clear-pop-" + n + " clean", stackClean(f), "stale root");
    }
    Fiber words = new Fiber(Abi.DEFAULT_FUEL, 100_000, false);
    words.pushInfo(Stop.frame(0, 0));
    Info mixed = Info.block(new Nop0("w9-mixed", Abi.RETURN_POINT).self.code,
        0, Abi.RETURN_POINT, "w9-mixed", 0, 0, 2, 3);
    if (!words.reserve(2, 4)) {
      check("clear-pop-mixed setup", false, String.valueOf(words.faultMessage()));
    } else {
      words.pushW(1L);
      words.pushW(2L);
      words.pushR("a");
      words.pushR("b");
      words.pushR("c");
      words.pushInfo(mixed);
      int wordsBefore = words.stackDepthWords();
      words.popFrame(mixed);
      check("clear-pop-mixed depth",
          words.stackDepthRefs() == 1 && words.stackDepthWords() == wordsBefore - 2,
          "refs=" + words.stackDepthRefs() + " words=" + words.stackDepthWords());
      check("clear-pop-mixed clean", stackClean(words), "stale root");
    }
    try {
      words.popFrame(null);
      check("clear-neg popFrame(null) throws", false, "no throw");
    } catch (NullPointerException expected) {
      check("clear-neg popFrame(null) throws", true, "");
    }
  }

  // --------------------------------------- cross-segment update collapse

  /** Fixed pad frame: pops n refs plus itself, then returns. */
  private static final class PadN extends Code {
    final int n;
    final Info self;

    PadN(int n, String name) {
      this.n = n;
      this.self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, n);
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.popR();
      for (int i = 0; i < n; i++) {
        f.popR();
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Two consecutive UPDATE pairs above a spilled segment collapse through
   * the two-slot pop (one call under FAST_RUNTIME, sequential runs
   * otherwise), then the UnderflowFrame restores the saved segment. Both
   * modes must publish both updatees, drain to depth 0, and leave no stale
   * roots — including the floor case where the pair sits directly above the
   * underflow link.
   */
  private static void updateCollapseAcrossSegments() {
    Con value = con(31);
    Thunk t1 = new Thunk(new ConstBody(value).entry());
    Thunk t2 = new Thunk(new ConstBody(value).entry());
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 10_000, false);
    f.pushInfo(Stop.frame(0, 0));
    if (!pushPad(f, 600, "w9-pad-a") || !pushPad(f, 600, "w9-pad-b")) {
      return;
    }
    if (!t1.tryClaimForTest() || !t2.tryClaimForTest()) {
      check("collapse: claim", false, "claim failed");
      return;
    }
    t1.installUpdateFrameForTest(f);
    t2.installUpdateFrameForTest(f);
    check("collapse: setup spilled", f.stackDepthRefs() > 1024,
        "depth=" + f.stackDepthRefs());
    f.next = new ValueBlock(value, "w9-collapse-value").entry();
    int st = Dispatcher.run(f);
    check("collapse: completes",
        st == Abi.DONE && f.r[0] == value,
        "st=" + st + " r0=" + f.r[0] + " fault=" + f.faultMessage());
    check("collapse: both updatees published",
        t1.stateAcquire() == Thunk.INDIRECTION && t1.payload() == value
            && t2.stateAcquire() == Thunk.INDIRECTION && t2.payload() == value,
        "t1=" + t1.stateAcquire() + "/" + t1.payload()
            + " t2=" + t2.stateAcquire() + "/" + t2.payload());
    check("collapse: stack drained", f.stackDepthRefs() == 0,
        "depth=" + f.stackDepthRefs());
    check("collapse: no stale roots", stackClean(f), "stale root");
    collapseAtSegmentFloor();
    collapseFault();
  }

  private static boolean pushPad(Fiber f, int n, String name) {
    if (!f.reserve(0, n + 1)) {
      check("collapse: pad reserve " + name, false, String.valueOf(f.faultMessage()));
      return false;
    }
    for (int i = 0; i < n; i++) {
      f.pushR("q");
    }
    f.pushInfo(new PadN(n, name).self());
    return true;
  }

  /** Floor case: the pair sits directly above the underflow link. */
  private static void collapseAtSegmentFloor() {
    Con value = con(32);
    Thunk t = new Thunk(new ConstBody(value).entry());
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 10_000, false);
    f.pushInfo(Stop.frame(0, 0));
    if (!pushPad(f, 1021, "w9-pad-floor")) {
      return;
    }
    // 1 (stop) + 1022 (pad) = 1023: the pair's reserve spills, leaving the
    // link directly below the pair.
    if (!t.tryClaimForTest()) {
      check("collapse-floor: claim", false, "claim failed");
      return;
    }
    t.installUpdateFrameForTest(f);
    check("collapse-floor: link directly below pair",
        f.stackDepthRefs() == 1023 + 2 + 2,
        "depth=" + f.stackDepthRefs());
    f.next = new ValueBlock(value, "w9-floor-value").entry();
    int st = Dispatcher.run(f);
    check("collapse-floor: completes",
        st == Abi.DONE && f.r[0] == value && t.payload() == value,
        "st=" + st + " r0=" + f.r[0] + " fault=" + f.faultMessage());
    check("collapse-floor: stack drained", f.stackDepthRefs() == 0,
        "depth=" + f.stackDepthRefs());
    check("collapse-floor: no stale roots", stackClean(f), "stale root");
  }

  /** Negative: a pair whose updatee is not a Thunk faults (checked pop). */
  private static void collapseFault() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 100_000, false);
    f.pushInfo(Stop.frame(0, 0));
    if (!f.reserve(0, 2)) {
      check("collapse-fault: setup", false, String.valueOf(f.faultMessage()));
      return;
    }
    f.pushR("not-a-thunk");
    f.pushInfo(ThunkUpdate.frame());
    f.r[0] = con(33);
    f.next = ThunkUpdate.frame();
    int st = Dispatcher.run(f);
    check("collapse-fault: non-Thunk updatee faults", st == Abi.FAULT,
        "st=" + st);
  }

  // --------------------------------------- sync/async parity and masks

  /** Sync raiser: raises USER through f.raise. */
  private static final class RaiserSync extends Code {
    final Object payload;
    final Info self;

    RaiserSync(Object payload) {
      this.payload = payload;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w9-raise-sync", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(new HsException(HsException.USER, payload));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Async raiser: first run delivers asynchronously, later runs complete. */
  private static final class RaiserAsyncTwice extends Code {
    final Object payload;
    final Con second;
    final Info self;
    int runs;

    RaiserAsyncTwice(Object payload, Con second) {
      this.payload = payload;
      this.second = second;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w9-raise-async", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      if (runs++ == 0) {
        f.raised = new HsException(HsException.USER, payload);
        f.deliveringAsync = true;
        return Abi.RAISE;
      }
      f.r[0] = second;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void unwindParityAndMask() {
    unwindSync();
    unwindAsync();
    unwindThroughMask();
  }

  /**
   * Synchronous unwind parity: USER through an UPDATE publishes a re-raise
   * closure, the catch handler runs with the payload, and the mask is
   * restored through the pushed MaskFrame.
   */
  private static void unwindSync() {
    Object payload = new Object();
    Con value = con(41);
    Thunk t = new Thunk(new ConstBody(value).entry());
    if (!t.tryClaimForTest()) {
      check("parity-sync: claim", false, "claim failed");
      return;
    }
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("parity-sync: catch push", false, String.valueOf(f.faultMessage()));
      return;
    }
    t.installUpdateFrameForTest(f);
    f.next = new RaiserSync(payload).entry();
    int st = Dispatcher.run(f);
    check("parity-sync: handler runs",
        st == Abi.DONE && h.got == payload
            && h.entryMask == Abi.MASKED_INTERRUPTIBLE,
        "st=" + st + " got=" + h.got + " mask=" + h.entryMask);
    check("parity-sync: updatee holds the re-raise",
        t.stateAcquire() == Thunk.INDIRECTION
            && t.payload() instanceof Thunk.RaiseClosure,
        "state=" + t.stateAcquire() + " payload=" + t.payload());
    check("parity-sync: mask restored", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    check("parity-sync: stack drained", f.stackDepthRefs() == 0,
        "depth=" + f.stackDepthRefs());
    check("parity-sync: no stale roots", stackClean(f), "stale root");
  }

  /**
   * Asynchronous unwind parity: the same shape packages an ApStack, delivers
   * the same payload to the same handler, restores the mask, and the packaged
   * suspension resumes on re-entry.
   */
  private static void unwindAsync() {
    Object payload = new Object();
    Con second = con(42);
    RaiserAsyncTwice raiser = new RaiserAsyncTwice(payload, second);
    Con first = con(43);
    Thunk t = new Thunk(new ConstBody(first).entry());
    if (!t.tryClaimForTest()) {
      check("parity-async: claim", false, "claim failed");
      return;
    }
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("parity-async: catch push", false, String.valueOf(f.faultMessage()));
      return;
    }
    t.installUpdateFrameForTest(f);
    f.next = raiser.entry();
    int st = Dispatcher.run(f);
    check("parity-async: handler runs",
        st == Abi.DONE && h.got == payload
            && h.entryMask == Abi.MASKED_INTERRUPTIBLE,
        "st=" + st + " got=" + h.got + " mask=" + h.entryMask);
    check("parity-async: updatee holds the ApStack",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() instanceof ApStack,
        "state=" + t.stateAcquire() + " payload=" + t.payload());
    check("parity-async: mask restored", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    g.pushInfo(Stop.frame(0, 0));
    g.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(g);
    check("parity-async: suspension resumes",
        st2 == Abi.DONE && g.r[0] == second,
        "st2=" + st2 + " r0=" + g.r[0] + " fault=" + g.faultMessage());
    check("parity-async: no stale roots", stackClean(g), "stale root");
  }

  /** A MaskFrame between the catch and the raiser unwinds transparently. */
  private static void unwindThroughMask() {
    Object payload = new Object();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("parity-mask: catch push", false, String.valueOf(f.faultMessage()));
      return;
    }
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      check("parity-mask: mask push", false, String.valueOf(f.faultMessage()));
      return;
    }
    f.next = new RaiserSync(payload).entry();
    int st = Dispatcher.run(f);
    check("parity-mask: handler runs through the mask frame",
        st == Abi.DONE && h.got == payload,
        "st=" + st + " got=" + h.got + " fault=" + f.faultMessage());
    check("parity-mask: mask restored", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    check("parity-mask: no stale roots", stackClean(f), "stale root");
  }
}
