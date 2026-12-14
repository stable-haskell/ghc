// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Set;

/**
 * GC triad for terminal rendering (annotweak280): a {@code WeakTrace} pass
 * that touches a genuine {@code MallocOps.AdjustorTerminalCode} during
 * terminal settlement must not abort, and its guest captures
 * ({@code retainedOuter}, {@code pendingFailure}, {@code pendingMessageCon},
 * {@code pendingHeadCons}, {@code pendingRenderFallback}) must live only
 * through the live stack slots MallocOps pushes for every terminal ENTER.
 *
 * <p>Regression: a parked terminal fiber under its {@code messageReturn}
 * frame, with the genuine ErrorCall message and the other pending roots
 * duplicated into stack slots, passes with zero aborts and zero deaths.
 * Positive: weaks keyed on each of the five guest captures all survive.
 * Negative: the same code with field-only roots (no stack slots) reports
 * the pending-message weak dead without aborting (the Code exemption
 * confers no retention); a plain capturing {@code Code} and a same-shaped
 * impostor terminal class both refuse fail-closed (aborted, zero deaths,
 * weak still live) -- generic {@code Info} fields are never exempt.
 */
public final class TerminalTrace282Test {
  private TerminalTrace282Test() {}

  private static final Info BOX_INFO =
      Info.constructor("TerminalTrace282.Box", 1, new byte[] {Abi.REP_REF});
  private static final Info SOME_INFO =
      Info.constructor(
          "GHC.Internal.Exception.Type.SomeException",
          2,
          new byte[] {Abi.REP_REF, Abi.REP_REF},
          new String[] {"r", "r"});
  private static final Info ERRORCALL_INFO =
      Info.constructor(
          "GHC.Internal.Exception.ErrorCall", 1, new byte[] {Abi.REP_REF}, new String[] {"r"});
  private static final Info CONS_INFO =
      Info.constructor(
          "GHC.Internal.Types.:", 1, new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"r", "r"});
  private static final Info NIL_INFO =
      Info.constructor("GHC.Internal.Types.[]", 2, new byte[0]);
  private static final Info CHAR_INFO =
      Info.constructor(
          "GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during terminal-trace282 check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final FailCode ACT_BODY = new FailCode();

  private static Pap act() {
    return Pap.ofFunction(
        Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "tt282-act", 0, 0, 1, 0, 0));
  }

  /** Unknown Code capture: an own Info descriptor plus a guest field. */
  private static final class CapturingCode extends Code {
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "tt282-capture", 0, 1, 0, 0);
    Object captured;

    CapturingCode(Object captured) {
      this.captured = captured;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during terminal-trace282 check");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Same field shape as the terminal code, but not the exact class. */
  private static final class FakeTerminalCode extends Code {
    private String tag = HsException.USER;
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "tt282-fake-self", 0, 1, 0, 0);
    private final Info messageReturn =
        Info.block(this, 1, Abi.RETURN_POINT, "tt282-fake-msg", 0, 1, 0, 5);
    private boolean fallback;
    private Object pendingFailure;
    private Object retainedOuter;
    private Object pendingRenderFallback;
    private boolean pendingRenderMode;
    private boolean pendingSettlingRooted;
    private boolean renderDisabled;
    private Object pendingMessageCon;
    private StringBuilder pendingMessage;
    private Set<Object> pendingMessageSeen;
    private Con pendingHeadCons;

    FakeTerminalCode(Object guest, Con head) {
      this.pendingMessageCon = guest;
      this.pendingHeadCons = head;
      this.pendingMessage = new StringBuilder("fake");
      this.pendingMessageSeen = Collections.newSetFromMap(new IdentityHashMap<>());
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during terminal-trace282 check");
    }

    @Override
    public Info info(int label) {
      return label == 1 ? messageReturn : self;
    }
  }

  private static final class Guests {
    MallocOps.AdjustorTerminalCode code;
    Object retainedOuter;
    Object pendingFailure;
    Con pendingMessageCon;
    Con pendingHeadCons;
    Object pendingRenderFallback;
  }

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Object hsString(String s) {
    Object tail = new Con.C0(NIL_INFO);
    for (int i = s.length() - 1; i >= 0; i--) {
      tail = new Con.R2(CONS_INFO, new Con.W1(CHAR_INFO, s.charAt(i)), tail);
    }
    return tail;
  }

  private static Con errorCall(String msg) {
    return new Con.R1(ERRORCALL_INFO, hsString(msg));
  }

  private static void setField(Object target, String name, Object value) {
    try {
      Field f = MallocOps.AdjustorTerminalCode.class.getDeclaredField(name);
      f.setAccessible(true);
      f.set(target, value);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("cannot stage terminal field " + name, e);
    }
  }

  /** A genuine terminal code mid-settlement, all five guest fields set. */
  private static Guests stagedTerminal() {
    Guests g = new Guests();
    g.code = MallocOps.newAdjustorTerminalCode(HsException.USER);
    g.retainedOuter = new Con.R2(SOME_INFO, "evidence", box("outer-payload"));
    g.pendingFailure = box("failure-con");
    g.pendingMessageCon = errorCall("genuine terminal message");
    g.pendingHeadCons =
        new Con.R2(
            CONS_INFO, new Con.W1(CHAR_INFO, 'g'), new Con.C0(NIL_INFO));
    g.pendingRenderFallback = box("render-fallback");
    setField(g.code, "retainedOuter", g.retainedOuter);
    setField(g.code, "pendingFailure", g.pendingFailure);
    setField(g.code, "pendingMessageCon", g.pendingMessageCon);
    setField(g.code, "pendingHeadCons", g.pendingHeadCons);
    setField(g.code, "pendingRenderFallback", g.pendingRenderFallback);
    setField(g.code, "pendingMessage", new StringBuilder("genuine terminal message"));
    Set<Object> seen = Collections.newSetFromMap(new IdentityHashMap<>());
    seen.add(g.pendingHeadCons);
    setField(g.code, "pendingMessageSeen", seen);
    return g;
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Weak mkWeak(Fiber mut, Object key, Object val) {
    if (Weak.mk(mut, key, val, act()) != Abi.RETURN || !(mut.r[0] instanceof Weak w)) {
      throw new AssertionError("weak creation refused");
    }
    return w;
  }

  private static boolean live(Fiber probe, Weak w, Object val) {
    return Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == val;
  }

  /**
   * Park a fiber on an empty MVar, stage the given guest values as live
   * stack slots, then push the terminal messageReturn frame on top, so
   * the snapshot sees exactly a rooted terminal ENTER.
   */
  private static Fiber parkedTerminal(MallocOps.AdjustorTerminalCode code, Object... slots) {
    Fiber f = fresh();
    MVar gate = new MVar();
    f.next = ReEnter.frame();
    int st = gate.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    if (!f.reserve(0, slots.length + 1)) {
      throw new AssertionError("stack setup");
    }
    for (Object slot : slots) {
      f.pushR(slot);
    }
    f.pushInfo(code.info(1));
    return f;
  }

  private interface Case {
    void run() throws Exception;
  }

  private static void req(boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError(detail);
    }
  }

  /** Regression: touching the genuine terminal code mid-settlement never aborts. */
  private static void zeroAbortDuringSettlement() throws RootSnapshot.SnapshotFailedException {
    Weak.resetForTest();
    try {
      Guests g = stagedTerminal();
      Fiber mut = fresh();
      Object val = box("msg-v");
      Weak w = mkWeak(mut, g.pendingMessageCon, val);
      Fiber parked =
          parkedTerminal(
              g.code,
              g.retainedOuter,
              g.pendingRenderFallback,
              g.pendingMessageCon,
              g.pendingHeadCons,
              g.pendingFailure);
      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(parked).statics(List.of(g.code)).build();
      WeakTrace.PassResult r = WeakTrace.runPass(parked, snap);
      req(!r.aborted && r.deaths == 0, "aborted=" + r.aborted + " deaths=" + r.deaths);
      req(live(fresh(), w, val), "genuine terminal message weak died");
    } finally {
      Weak.resetForTest();
    }
  }

  /** Positive: every guest capture survives via its live stack slot. */
  private static void allGuestCapturesStackRooted() throws RootSnapshot.SnapshotFailedException {
    Weak.resetForTest();
    try {
      Guests g = stagedTerminal();
      Fiber mut = fresh();
      List<Object> keys =
          List.of(
              g.retainedOuter,
              g.pendingRenderFallback,
              g.pendingMessageCon,
              g.pendingHeadCons,
              g.pendingFailure);
      List<Weak> weaks = new ArrayList<>();
      List<Object> vals = new ArrayList<>();
      for (Object key : keys) {
        Object val = box("v-" + vals.size());
        vals.add(val);
        weaks.add(mkWeak(mut, key, val));
      }
      Fiber parked =
          parkedTerminal(
              g.code,
              g.retainedOuter,
              g.pendingRenderFallback,
              g.pendingMessageCon,
              g.pendingHeadCons,
              g.pendingFailure);
      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(parked).statics(List.of(g.code)).build();
      WeakTrace.PassResult r = WeakTrace.runPass(parked, snap);
      req(!r.aborted && r.deaths == 0, "aborted=" + r.aborted + " deaths=" + r.deaths);
      Fiber probe = fresh();
      for (int i = 0; i < weaks.size(); i++) {
        req(live(probe, weaks.get(i), vals.get(i)), "guest slot " + i + " died");
      }
    } finally {
      Weak.resetForTest();
    }
  }

  /** Negative: field-only roots confer nothing; the pass must not abort or mask. */
  private static void fieldOnlyRootDies() throws RootSnapshot.SnapshotFailedException {
    Weak.resetForTest();
    try {
      Guests g = stagedTerminal();
      Fiber mut = fresh();
      Object val = box("field-only-v");
      Weak w = mkWeak(mut, g.pendingMessageCon, val);
      // Frame pushed, but no guest stack slots: Code fields alone are not roots.
      Fiber parked = parkedTerminal(g.code);
      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(parked).statics(List.of(g.code)).build();
      WeakTrace.PassResult r = WeakTrace.runPass(parked, snap);
      req(!r.aborted && r.deaths == 1, "aborted=" + r.aborted + " deaths=" + r.deaths);
      Fiber probe = fresh();
      req(
          Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 0,
          "field-only weak survived (exemption masked collection)");
    } finally {
      Weak.resetForTest();
    }
  }

  private static Fiber parkedPlain() {
    Fiber f = fresh();
    MVar gate = new MVar();
    f.next = ReEnter.frame();
    req(gate.take(f) == Abi.BLOCK && f.state == FiberState.BLOCKED, "park setup");
    return f;
  }

  /** Negative: a malformed unknown Code capture refuses fail-closed. */
  private static void unknownCodeCaptureRefused() throws RootSnapshot.SnapshotFailedException {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      Object key = box("unknown-key");
      Object val = box("unknown-v");
      Weak w = mkWeak(mut, key, val);
      Fiber parked = parkedPlain();
      CapturingCode capture = new CapturingCode(key);
      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(parked).statics(List.of(capture)).build();
      WeakTrace.PassResult r = WeakTrace.runPass(parked, snap);
      req(r.aborted && r.deaths == 0, "aborted=" + r.aborted + " deaths=" + r.deaths);
      req(live(fresh(), w, val), "aborted pass must clear nothing");
    } finally {
      Weak.resetForTest();
    }
  }

  /** Negative: a same-shaped impostor is not the exact terminal class. */
  private static void impostorTerminalShapeRefused() throws RootSnapshot.SnapshotFailedException {
    Weak.resetForTest();
    try {
      Guests g = stagedTerminal();
      Fiber mut = fresh();
      Object val = box("impostor-v");
      Weak w = mkWeak(mut, g.pendingMessageCon, val);
      Fiber parked = parkedPlain();
      FakeTerminalCode fake = new FakeTerminalCode(g.pendingMessageCon, g.pendingHeadCons);
      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(parked).statics(List.of(fake)).build();
      WeakTrace.PassResult r = WeakTrace.runPass(parked, snap);
      req(r.aborted && r.deaths == 0, "aborted=" + r.aborted + " deaths=" + r.deaths);
      req(live(fresh(), w, val), "aborted pass must clear nothing");
    } finally {
      Weak.resetForTest();
    }
  }

  public static void main(String[] args) {
    String[] names = {
      "regression.zero-abort-terminal-settlement",
      "positive.genuine-terminal-message-stack-rooted",
      "negative.field-only-root-not-masked",
      "negative.unknown-code-capture-refused",
      "negative.impostor-terminal-shape-refused",
    };
    Case[] bodies = {
      TerminalTrace282Test::zeroAbortDuringSettlement,
      TerminalTrace282Test::allGuestCapturesStackRooted,
      TerminalTrace282Test::fieldOnlyRootDies,
      TerminalTrace282Test::unknownCodeCaptureRefused,
      TerminalTrace282Test::impostorTerminalShapeRefused,
    };
    int passed = 0;
    int failed = 0;
    for (int i = 0; i < names.length; i++) {
      try {
        bodies[i].run();
        System.out.println("ok " + names[i]);
        passed++;
      } catch (Throwable t) {
        System.out.println("FAIL " + names[i] + ": " + t);
        failed++;
      }
    }
    System.out.println("terminaltrace282 passed=" + passed + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }
}
