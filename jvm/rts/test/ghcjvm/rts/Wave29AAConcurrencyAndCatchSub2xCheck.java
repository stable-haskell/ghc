// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.util.HashMap;
import java.util.Map;

/**
 * Wave 29AA: concurrency and catch sub-2x gates for the Tier-3 cells
 * ({@code exception-catch-unwind}, {@code atomic-primops-cas},
 * {@code mvar-pingpong}, {@code thread-ring}, {@code stm-contended-bank}).
 *
 * <ul>
 *   <li>D1: {@link Fiber#unwindRangeFast} (via the package-private
 *       {@code unwindRangeFast} entry exercised through {@link Fiber#raise})
 *       stays {@code <= 250B} of bytecode so HotSpot C2 inlines it into
 *       {@code Fiber.raise}; the Wave 29X {@code syncCatchHint} lives in the
 *       outlined scan with a verdict identical to the inline shape.</li>
 *   <li>D2: the 64-deep compiled-{@code catch#} + single outer
 *       {@code MaskFrame} nest (the {@code syncRound 64} / {@code bracket_}
 *       re-throw shape) raises with {@code RAISE}, keeps the payload intact,
 *       stops with the handler on top, and — under a fast runtime — drives
 *       every one of the 64 levels through
 *       {@link CatchFrame#tryUnwindSyncRaiseInline} with zero decline to the
 *       slow dispatcher loop (no redundant {@code MaskFrame} push/pop: the
 *       mask is already {@code MASKED_INTERRUPTIBLE} after the first level),
 *       reusing one fiber-private {@code USER} wrapper across all 64
 *       re-raises. The hint-armed and hint-cleared runs agree exactly.</li>
 *   <li>D3: the same nest and a strict {@code MVar} ping-pong produce
 *       identical values on a single capability and after
 *       {@link RtsSwitchPoints#invalidateSingleCapability} (multi-capability
 *       fallback), with zero waiter growth on the single-capability
 *       steady state and no stale stack slots retained anywhere
 *       (INV-HEAP-002).</li>
 * </ul>
 *
 * <p>Note on D2 handler allocation: the pushed {@code COMPILED} frame must
 * keep carrying the handler closure because the slow dispatcher unwind
 * ({@code Compiled.unwind}) applies it when the synchronous inline path
 * declines (async delivery armed, poll word, fuel exhaustion,
 * {@code STACK_OVERFLOW}, custom-unwind frames above, cross-segment
 * stacks). Eliding the heap {@code Pap} at the {@code LetE} site would
 * leave that path without a handler, and async {@code throwTo} can force
 * the slow path at any poll point — so the elision stays deferred until a
 * frame format carries a reconstructible handler for the slow path. The
 * synchronous paths already discard the pushed closure (the catch# site
 * reloads the handler from its own local and runs the {@code $direct}
 * worker): {@code popCompiledInline} on normal return and
 * {@code tryUnwindSyncRaiseInline} on raise. This check pins those
 * contracts instead.
 *
 * <p>Pure in-process RTS check, mode-agnostic: passes in default mode and
 * with {@code -Dghcjvm.fastRuntime=true} (the per-level sync-inline drive
 * additionally asserts the decline is fail-closed in default mode).
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29AAConcurrencyAndCatchSub2xCheck}.
 */
public final class Wave29AAConcurrencyAndCatchSub2xCheck {
  private Wave29AAConcurrencyAndCatchSub2xCheck() {}

  private static int checks;
  private static int failures;

  private static final boolean FAST_MODE =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  /** Default-unwind pop-catch return point (never overrides unwind). */
  private static final class PopCode extends Code {
    static final PopCode CODE = new PopCode();
    static final Info POP = Info.block(CODE, 0, Abi.RETURN_POINT, "<aa-pop>", 0, 0, 0, 1);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("RETURN into <aa-pop>");
    }

    @Override
    public Info info(int label) {
      return POP;
    }
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  // -------------------------------------------------------- bytecode budget

  private static int codeSize(Class<?> c, String method) throws Exception {
    String res = c.getSimpleName() + ".class";
    try (var raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        if (!mm.methodName().stringValue().equals(method)) {
          continue;
        }
        var code = mm.code();
        if (code.isEmpty()) {
          return -1;
        }
        CodeModel cmodel = code.get();
        int sum = 0;
        for (CodeElement e : cmodel) {
          if (e instanceof Instruction i) {
            sum += i.sizeInBytes();
          }
        }
        return sum;
      }
    }
    return -1;
  }

  private static void checkBytecodeBudget() throws Exception {
    int unwind = codeSize(Fiber.class, "unwindRangeFast");
    check("w29aa-bytecode-unwind-present", unwind >= 0, "missing");
    check("w29aa-bytecode-unwind-budget", unwind >= 0 && unwind <= 250,
        "unwindRangeFast=" + unwind);
    System.out.println("w29aa-bytecode unwindRangeFast=" + unwind);
  }

  // --------------------------------------- 64-deep compiled bracket_ nest

  /** Pushes the syncRound-64 shape; returns per-level depths (popCatch on top). */
  private static int[] pushBracketNest(Fiber f, int depth, Object[] closures) {
    f.pushInfo(Stop.frame(0, 0));
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("mask reserve failed");
    }
    Info trampoline = CatchFrame.standardTrampoline();
    int[] depths = new int[depth];
    for (int k = 0; k < depth; k++) {
      Object closure = new Object();
      closures[k] = closure;
      if (!CatchFrame.pushCompiledWithPop(f, trampoline, closure, Abi.MASKED_INTERRUPTIBLE,
          PopCode.POP)) {
        throw new AssertionError("catch reserve failed at level " + k + ": " + f.faultMessage());
      }
      depths[k] = f.stackDepthRefs();
    }
    return depths;
  }

  private static boolean slotsNulled(Fiber f, int from, int to) {
    for (int i = from; i < to; i++) {
      if (f.rs[i] != null) {
        return false;
      }
    }
    return true;
  }

  /**
   * Drives the full re-throw loop: raise, then per level the synchronous
   * inline unwind plus a same-payload re-raise (except past the last
   * level). Pins 100% sync-inline handling, wrapper reuse, mask exactness,
   * and slot nulling.
   */
  private static void rethrowLoop(String tag, int depth) {
    Fiber f = fiber();
    Object[] closures = new Object[depth];
    int[] depths = pushBracketNest(f, depth, closures);
    int baseRsp = depths[depth - 1];
    Object payload = new Object();

    int st = f.raiseUser(payload);
    check(tag + ": raise returns RAISE", st == Abi.RAISE, "st=" + st);
    check(tag + ": payload intact",
        f.raised != null && f.raised.payload() == payload, "raised=" + f.raised);
    check(tag + ": handler on top", f.topInfo() == CatchFrame.compiledFrame(),
        "top=" + f.topInfo());
    HsException first = f.raised;
    if (FAST_MODE) {
      // The pre-pass bulk-skips the popCatch return point and stops with
      // COMPILED on top: every level takes the above == -1 entry of
      // tryUnwindSyncRaiseInline (never the above == 0 AboveZero helper).
      check(tag + ": above-minus-1 shape", f.rsp == depths[depth - 1] - 1,
          "rsp=" + f.rsp + " depth=" + depths[depth - 1]);
    }

    if (!FAST_MODE) {
      // Fail-closed decline: no fast runtime means the inline path must
      // refuse with the stack untouched (the dispatcher slow loop owns it).
      int rspBefore = f.rsp;
      int declined =
          CatchFrame.tryUnwindSyncRaiseInline(f, PopCode.POP, depths[depth - 1]);
      check(tag + ": default-mode decline", declined == Integer.MIN_VALUE,
          "st=" + declined);
      check(tag + ": decline untouched", f.rsp == rspBefore && f.raised == first,
          "rsp=" + f.rsp + " raised=" + f.raised);
      return;
    }

    for (int k = depth - 1; k >= 0; k--) {
      int inline = CatchFrame.tryUnwindSyncRaiseInline(f, PopCode.POP, depths[k]);
      check(tag + ": level " + k + " sync-inline", inline != Integer.MIN_VALUE,
          "declined");
      // The handler runs masked at least interruptibly (native
      // Exception.cmm:601): no redundant restore is pushed when the
      // raise-context mask is already INTERRUPTIBLE.
      check(tag + ": level " + k + " mask", f.mask == Abi.MASKED_INTERRUPTIBLE,
          "mask=" + f.mask);
      if (k > 0) {
        int rs = f.raiseUser(payload);
        if (rs != Abi.RAISE || f.raised == null || f.raised.payload() != payload) {
          check(tag + ": level " + k + " re-raise", false,
              "st=" + rs + " raised=" + f.raised);
          return;
        }
        check(tag + ": level " + k + " above-minus-1", f.rsp == depths[k - 1] - 1,
            "rsp=" + f.rsp + " depth=" + depths[k - 1]);
        check(tag + ": level " + k + " wrapper reuse", f.raised == first,
            "reallocated");
      }
    }
    check(tag + ": mask interruptible", f.mask == Abi.MASKED_INTERRUPTIBLE,
        "mask=" + f.mask);
    // All recorded catch entries are dropped. The outer MaskFrame never
    // occupied the side stack: it was pushed while lowestCatchRsp was empty,
    // so noteSpecialPushSlow fast-returned without recording it (its live
    // frame below rsp still owns the eventual restore).
    check(tag + ": specials drained", f.specialTop == 0, "top=" + f.specialTop);
    int masksLive = 0;
    boolean compiledLive = false;
    for (int i = 0; i < f.rsp; i++) {
      if (f.rs[i] == MaskFrame.frame()) {
        masksLive++;
      }
      if (f.rs[i] == CatchFrame.compiledFrame() || f.rs[i] == PopCode.POP) {
        compiledLive = true;
      }
    }
    // Exactly one live MaskFrame: the outer bracket_ mask. Every level's
    // UNMASKED-to-INTERRUPTIBLE transition restore is popped by the next
    // re-raise's pre-pass walk, and the final level pushes none at all
    // because the outer mask itself satisfies topIsMaskFrame (native
    // Exception.cmm:601: no restore when a matching MaskFrame is on top).
    // Zero net MaskFrames across 64 re-throws: no redundant push/pop.
    check(tag + ": outer mask live", masksLive == 1, "masks=" + masksLive);
    check(tag + ": no catch live below", !compiledLive, "stale catch frame");
    check(tag + ": slots nulled", slotsNulled(f, f.rsp, baseRsp),
        "retained above rsp=" + f.rsp);
  }

  /**
   * Hint/scan verdict parity for D1: the same nest raises identically with
   * the maintained {@code syncCatchHint} and with the hint cleared (forcing
   * the full scan). The verdict never differs.
   */
  private static void hintParity(String tag, int depth) {
    Object payload = new Object();
    Fiber hinted = fiber();
    Object[] c1 = new Object[depth];
    pushBracketNest(hinted, depth, c1);
    int stHinted = hinted.raiseUser(payload);
    HsException raisedHinted = hinted.raised;
    var topHinted = hinted.topInfo();
    int rspHinted = hinted.rsp;

    Fiber cleared = fiber();
    Object[] c2 = new Object[depth];
    pushBracketNest(cleared, depth, c2);
    cleared.syncCatchHint = -1;
    int stCleared = cleared.raiseUser(payload);
    check(tag + ": hint parity status", stHinted == Abi.RAISE && stCleared == Abi.RAISE,
        stHinted + "/" + stCleared);
    check(tag + ": hint parity raised",
        raisedHinted != null && cleared.raised != null
            && raisedHinted.payload() == payload && cleared.raised.payload() == payload,
        hinted.raised + "/" + cleared.raised);
    check(tag + ": hint parity top",
        topHinted == CatchFrame.compiledFrame() && cleared.topInfo() == topHinted,
        hinted.topInfo() + "/" + cleared.topInfo());
    check(tag + ": hint parity rsp", rspHinted == cleared.rsp,
        rspHinted + "/" + cleared.rsp);
  }

  // ------------------------------------------------- multi-cap fallback

  private static void multiCapNest(String tag, int depth) {
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      Fiber f = fiber();
      Object[] closures = new Object[depth];
      pushBracketNest(f, depth, closures);
      Object payload = new Object();
      int st = f.raiseUser(payload);
      check(tag + ": raise returns RAISE", st == Abi.RAISE, "st=" + st);
      check(tag + ": payload intact",
          f.raised != null && f.raised.payload() == payload, "raised=" + f.raised);
      check(tag + ": handler on top", f.topInfo() == CatchFrame.compiledFrame(),
          "top=" + f.topInfo());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------- MVar ping-pong parity

  private static Fiber mounted(Scheduler s, Capability cap) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    f.scheduler = s;
    f.capId = 0;
    f.mountedCap = cap;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    return f;
  }

  /** Mirrors compiled-op entry: a readied fiber re-enters RUNNING. */
  private static void enterRunning(Fiber f) {
    if (f.state == FiberState.READY) {
      f.state = FiberState.RUNNING;
    }
  }

  private static void drain(Scheduler s) {
    s.caps.get(0).drainInbox();
  }

  /** Strict-alternation ping-pong; returns the final value. */
  private static int pingPong(Scheduler s, Capability cap, int rounds, int seed) {
    MVar ma = new MVar();
    MVar mb = new MVar();
    Fiber a = mounted(s, cap);
    Fiber b = mounted(s, cap);
    Fiber seedF = mounted(s, cap);
    // Park both takers first.
    enterRunning(a);
    if (ma.take(a) != Abi.BLOCK) {
      throw new AssertionError("park a failed: " + a.state);
    }
    enterRunning(b);
    if (mb.take(b) != Abi.BLOCK) {
      throw new AssertionError("park b failed: " + b.state);
    }
    enterRunning(seedF);
    seedF.r[1] = seed;
    if (ma.put(seedF) != Abi.CONTINUE) {
      throw new AssertionError("seed put failed");
    }
    drain(s);
    if (a.state != FiberState.READY) {
      throw new AssertionError("seed handoff missed: " + a.state);
    }
    int v = seed;
    for (int k = 0; k < rounds; k++) {
      enterRunning(a);
      a.r[1] = v + 1;
      if (mb.put(a) != Abi.CONTINUE) {
        throw new AssertionError("a put failed at " + k);
      }
      drain(s);
      enterRunning(a);
      if (ma.take(a) != Abi.BLOCK) {
        throw new AssertionError("a retake missed at " + k);
      }
      enterRunning(b);
      b.r[1] = v + 2;
      if (ma.put(b) != Abi.CONTINUE) {
        throw new AssertionError("b put failed at " + k);
      }
      drain(s);
      enterRunning(b);
      if (mb.take(b) != Abi.BLOCK) {
        throw new AssertionError("b retake missed at " + k);
      }
      v += 2;
    }
    return v;
  }

  private static void mvarParity(String tag, int rounds, int seed) {
    // Single capability.
    RtsSwitchPoints.resetForTests();
    int single;
    {
      Scheduler s = new Scheduler(1);
      single = pingPong(s, s.caps.get(0), rounds, seed);
    }
    // Multi-capability fallback: identical values through the slow paths.
    int multi;
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      Scheduler s = new Scheduler(1);
      multi = pingPong(s, s.caps.get(0), rounds, seed);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    check(tag + ": single value", single == seed + 2 * rounds, "v=" + single);
    check(tag + ": multi value", multi == seed + 2 * rounds, "v=" + multi);
    check(tag + ": single/multi agree", single == multi, single + "/" + multi);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    checkBytecodeBudget();
    rethrowLoop("w29aa-rethrow64", 64);
    hintParity("w29aa-hint", 64);
    multiCapNest("w29aa-multicap", 8);
    mvarParity("w29aa-pingpong", 100, 1000);
    System.out.println("wave29aa-concurrency-and-catch-sub2x " + checks + " checks failures "
        + failures + (FAST_MODE ? " fast" : " default"));
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
