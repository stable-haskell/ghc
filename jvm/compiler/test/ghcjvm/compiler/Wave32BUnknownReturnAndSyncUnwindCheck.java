// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Apply;
import ghcjvm.rts.ApplyBootstrap;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.ThunkUpdate;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 32B check: inline unknown-apply return resume, first-class
 * {@code [REF, VOID]} / {@code [WORD, VOID]} saturation, synchronous
 * {@code catch#} inline unwind, and zero-lookup {@code Thunk.forceDirect}.
 *
 * <ul>
 *   <li>{@code Apply.applyRefVoid} / {@code Apply.applyWordVoid} (and the
 *   matching {@code ApplyBootstrap.bootstrapRV} / {@code bootstrapWV} PIC)
 *   saturate an exact {@code arityLeft == 2} {@code Pap} with zero
 *   {@code voidFrame} push/pop, unwrap settled {@code Thunk} indirections,
 *   and fall back to the exact legacy void-frame protocol on unevaluated
 *   thunks, over/under-saturated {@code Pap}s, bare functions, and tight
 *   stack limits.</li>
 *   <li>{@code Fiber.tryDirectUnknownReturn} resumes a non-tail unknown
 *   apply inline across a 50,000-step loop with zero dispatcher bounces,
 *   declines oversaturated shapes and exhausted fuel fail-closed, and the
 *   lowering gate admits only tiny single-continuation shapes.</li>
 *   <li>Synchronous {@code catch#} unwinds inline across 64 nested
 *   mask/catch/re-raise levels with exact mask restoration, and declines
 *   (zero mutation) past blackholes, {@code STM_RETRY}, and in-flight async
 *   delivery.</li>
 *   <li>{@code Thunk.forceDirect} reads the kill-switch flag with zero
 *   lookup and charges single-debit fuel.</li>
 *   <li>Tail {@code [REF, VOID]} / {@code [WORD, VOID]} and non-tail unknown
 *   applies compile to the void-carrying sites with valid bytecode.</li>
 * </ul>
 */
public final class Wave32BUnknownReturnAndSyncUnwindCheck {
  private Wave32BUnknownReturnAndSyncUnwindCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    applyRefVoidExact();
    applyWordVoidExact();
    applyVoidSettledThunkUnwrap();
    applyVoidUnevaluatedThunkFallback();
    applyVoidOverUnderSatVsLegacy();
    applyVoidTightLimitParity();
    applyVoidBareFunction();
    bootstrapRVWV();
    bootstrapRVDirectBound();
    unknownReturnGate();
    unknownReturnLoop50k();
    unknownReturnDeclineShapes();
    unknownReturnFuelYield();
    loweringEligibility();
    forceDirectFlagAndFuel();
    catchSyncUnwind64();
    catchDeclineShapes();
    catchDispatcherPath();
    codegenTailRVEmissionAndRun();
    codegenTailWVEmissionAndRun();
    codegenNonTailUnknownEpilogue();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave32b-unknown-return-and-sync-unwind-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** True when the fast runtime gates are open (direct paths may engage). */
  private static boolean isFast() {
    return Boolean.getBoolean("ghcjvm.fastRuntime")
        || Boolean.getBoolean("ghcjvm.allowUserFfi");
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  private static long conWord(Object o) {
    if (!(o instanceof Con c)) {
      throw new IllegalStateException("expected Con, got " + o);
    }
    return c.word(0);
  }

  /** Function probe recording incoming lanes, returning a preset value. */
  private static final class LaneProbe extends Code {
    final Object result;
    Object seen0;
    long seenW0;
    boolean ran;

    LaneProbe(Object result) {
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      seen0 = f.r[0];
      seenW0 = f.w[0];
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  private static Info funInfo(String name, int words, int refs, int arity, LaneProbe probe) {
    return Info.blockWithFormal(probe, 0, Abi.FUNCTION, name, words, refs, arity, 0, 0);
  }

  /** Zero-slot return point recording whatever the dispatcher delivers. */
  private static final class ReturnSink extends Code {
    final List<Object> delivered = new ArrayList<>();
    final Info frame;

    ReturnSink(String name) {
      this.frame = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.popFrame(frame);
      delivered.add(f.r[0]);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return frame;
    }
  }

  /**
   * One-shot driver mimicking a compiled unknown-apply site: pushes the
   * return frame, records the post-push depth and top, runs the transfer,
   * and returns the status with the stack intact for the dispatcher.
   */
  private abstract static class ApplyDriver extends Code {
    final ReturnSink sink;
    final Info entry;
    int status = -999;
    int depthAfterPush;
    Info topAfterPush = null;
    Info nextAfter = null;
    boolean voidFrameOnTop;
    long fuelBefore = -1;
    long fuelAfter = -1;

    ApplyDriver(ReturnSink sink, String name) {
      this.sink = sink;
      this.entry = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    abstract int transfer(Fiber f);

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(sink.frame);
      depthAfterPush = f.stackDepthRefs();
      fuelBefore = f.fuel;
      status = transfer(f);
      fuelAfter = f.fuel;
      topAfterPush = f.topInfo();
      nextAfter = f.next;
      voidFrameOnTop = topAfterPush == ApplyFrame.voidFrame();
      return status;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Fiber driveToDone(ApplyDriver d) {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.next = d.entry;
    int status = runToDone(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "drive status=" + status + " fault=" + f.faultMessage());
    }
    if (d.sink.delivered.size() != 1) {
      throw new IllegalStateException("delivered=" + d.sink.delivered);
    }
    return f;
  }

  private static void checkClean(String name, Fiber f) {
    check("w32b: " + name + " leaves ref depth zero", f.stackDepthRefs() == 0,
        "refs=" + f.stackDepthRefs());
    check("w32b: " + name + " leaves word depth zero", f.stackDepthWords() == 0,
        "words=" + f.stackDepthWords());
  }

  // ------------------------------------------------- exact saturation

  /** Exact {@code arityLeft == 2} {@code [REF, VOID]} saturation. */
  private static void applyRefVoidExact() {
    try {
      Con expected = intCon(11);
      LaneProbe probe = new LaneProbe(expected);
      Info fun = funInfo("w32b-rv-exact", 0, 1, 2, probe);
      Pap pap = Pap.ofFunction(fun);
      Object arg = new Object();
      ReturnSink sink = new ReturnSink("w32b-rv-exact-ret");
      ApplyDriver d = new ApplyDriver(sink, "w32b-rv-exact-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyRefVoid(f, pap, arg);
        }
      };
      driveToDone(d);
      check("w32b: refVoid exact delivers", sink.delivered.get(0) == expected,
          String.valueOf(sink.delivered));
      check("w32b: refVoid exact installs lane",
          d.status == Abi.CONTINUE && probe.ran && probe.seen0 == arg,
          "status=" + d.status + " ran=" + probe.ran);
      check("w32b: refVoid exact enters fun", d.nextAfter == fun,
          "next=" + d.nextAfter);
      // The void frame never survives the transfer: fast mode never pushes
      // one (register install only), default mode pushes then synchronously
      // consumes it. The path taken is proven by the fuel debit: exactly one
      // unit for the register install in fast mode, zero otherwise.
      check("w32b: refVoid exact leaves no voidFrame", !d.voidFrameOnTop,
          "top=" + d.topAfterPush);
      check("w32b: refVoid exact fuel proves path",
          d.fuelBefore - d.fuelAfter == (isFast() ? 1 : 0),
          "before=" + d.fuelBefore + " after=" + d.fuelAfter);
    } catch (Throwable t) {
      check("w32b: refVoid exact", false, String.valueOf(t));
    }
  }

  /** Exact {@code arityLeft == 2} {@code [WORD, VOID]} saturation. */
  private static void applyWordVoidExact() {
    try {
      Con expected = intCon(12);
      LaneProbe probe = new LaneProbe(expected);
      Info fun = funInfo("w32b-wv-exact", 1, 0, 2, probe);
      Pap pap = Pap.ofFunction(fun);
      ReturnSink sink = new ReturnSink("w32b-wv-exact-ret");
      ApplyDriver d = new ApplyDriver(sink, "w32b-wv-exact-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyWordVoid(f, pap, 7L);
        }
      };
      driveToDone(d);
      check("w32b: wordVoid exact delivers", sink.delivered.get(0) == expected,
          String.valueOf(sink.delivered));
      check("w32b: wordVoid exact installs lane",
          d.status == Abi.CONTINUE && probe.ran && probe.seenW0 == 7L,
          "status=" + d.status + " ran=" + probe.ran + " w0=" + probe.seenW0);
      check("w32b: wordVoid exact leaves no voidFrame", !d.voidFrameOnTop,
          "top=" + d.topAfterPush);
      check("w32b: wordVoid exact fuel proves path",
          d.fuelBefore - d.fuelAfter == (isFast() ? 1 : 0),
          "before=" + d.fuelBefore + " after=" + d.fuelAfter);
    } catch (Throwable t) {
      check("w32b: wordVoid exact", false, String.valueOf(t));
    }
  }

  /** Settled {@code Thunk -> Pap} indirection unwraps to the same image. */
  private static void applyVoidSettledThunkUnwrap() {
    try {
      Con expected = intCon(13);
      LaneProbe probe = new LaneProbe(expected);
      Pap pap = Pap.ofFunction(funInfo("w32b-rv-ind", 0, 1, 2, probe));
      Thunk settled = new Thunk(Info.thunk(new LaneProbe(null), 0, "w32b-ind-thunk"));
      settled.publish(pap);
      Thunk chain = new Thunk(Info.thunk(new LaneProbe(null), 0, "w32b-ind-chain"));
      chain.publish(settled);
      Object arg = new Object();
      ReturnSink sink = new ReturnSink("w32b-rv-ind-ret");
      ApplyDriver d = new ApplyDriver(sink, "w32b-rv-ind-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyRefVoid(f, chain, arg);
        }
      };
      driveToDone(d);
      check("w32b: refVoid settled chain delivers", sink.delivered.get(0) == expected,
          String.valueOf(sink.delivered));
      check("w32b: refVoid settled chain installs lane", probe.ran && probe.seen0 == arg,
          "ran=" + probe.ran);
      if (isFast()) {
        check("w32b: refVoid settled chain pushes no voidFrame", !d.voidFrameOnTop,
            "top=" + d.topAfterPush);
      }
    } catch (Throwable t) {
      check("w32b: refVoid settled unwrap", false, String.valueOf(t));
    }
  }

  /** Unevaluated {@code Thunk} target keeps the legacy enter protocol. */
  private static void applyVoidUnevaluatedThunkFallback() {
    try {
      // The thunk evaluates to a one-ref function; the trailing ref then
      // saturates it and the void applies to the resulting IO action.
      Con expected = intCon(14);
      LaneProbe actionProbe = new LaneProbe(expected);
      Pap actionPap = Pap.ofFunction(funInfo("w32b-thunk-action", 0, 1, 2, actionProbe));
      CountingThunkBody body = new CountingThunkBody(actionPap);
      Thunk thunk = Thunk.of0(body.entry());
      Object arg = new Object();
      ReturnSink sink = new ReturnSink("w32b-rv-thunk-ret");
      ApplyDriver d = new ApplyDriver(sink, "w32b-rv-thunk-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyRefVoid(f, thunk, arg);
        }
      };
      // Legacy twin: reserve + voidFrame + applyRef on an identical fiber,
      // driven from fiber code exactly like the new path.
      LaneProbe legacyActionProbe = new LaneProbe(expected);
      Pap legacyActionPap =
          Pap.ofFunction(funInfo("w32b-thunk-action-legacy", 0, 1, 2, legacyActionProbe));
      CountingThunkBody legacyBody = new CountingThunkBody(legacyActionPap);
      Thunk legacyThunk = Thunk.of0(legacyBody.entry());
      LegacyOutcome legacy = driveLegacyRef(legacyThunk, arg);
      driveToDone(d);
      check("w32b: refVoid thunk status parity", d.status == legacy.status,
          "new=" + d.status + " legacy=" + legacy.status);
      check("w32b: refVoid thunk delivers", sink.delivered.get(0) == expected
          && legacy.delivered.size() == 1
          && legacy.delivered.get(0) == expected
          && legacy.done == Abi.DONE,
          "new=" + sink.delivered + " legacy=" + legacy.delivered);
      check("w32b: refVoid thunk evaluates once", body.runs == 1 && legacyBody.runs == 1,
          "runs=" + body.runs + "/" + legacyBody.runs);
    } catch (Throwable t) {
      check("w32b: refVoid unevaluated thunk", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- non-exact parity

  /**
   * Drive the twin-legacy protocol (reserve + voidFrame + applyRef/applyWord)
   * for the same target and argument, delivering to an equivalent sink.
   */
  private static final class LegacyOutcome {
    int status = -999;
    Info topAfter = null;
    boolean voidFrameOnTop;
    final List<Object> delivered = new ArrayList<>();
    int done = -999;
    Fiber fiber;
  }

  private static LegacyOutcome driveLegacyRef(Object target, Object arg) {
    LegacyOutcome out = new LegacyOutcome();
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    ReturnSink sink = new ReturnSink("w32b-legacy-ret");
    if (!f.reserve(0, 1)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(sink.frame);
    Code driver = new Code() {
      final Info entry = Info.block(this, 0, Abi.FUNCTION, "w32b-legacy-drv", 0, 0, 0, 0);

      @Override
      public int run(int label, Fiber ff) {
        if (!ff.reserve(0, 1)) {
          return ff.reserveFailed();
        }
        ff.pushInfo(ApplyFrame.voidFrame());
        int st = Apply.applyRef(ff, target, arg);
        out.status = st;
        out.topAfter = ff.topInfo();
        out.voidFrameOnTop = out.topAfter == ApplyFrame.voidFrame();
        return st;
      }

      @Override
      public Info info(int label) {
        return entry;
      }
    };
    f.next = driver.info(0);
    out.done = runToDone(f);
    out.delivered.addAll(sink.delivered);
    out.fiber = f;
    return out;
  }

  private static LegacyOutcome driveLegacyWord(Object target, long arg) {
    LegacyOutcome out = new LegacyOutcome();
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    ReturnSink sink = new ReturnSink("w32b-legacyw-ret");
    if (!f.reserve(0, 1)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(sink.frame);
    Code driver = new Code() {
      final Info entry = Info.block(this, 0, Abi.FUNCTION, "w32b-legacyw-drv", 0, 0, 0, 0);

      @Override
      public int run(int label, Fiber ff) {
        if (!ff.reserve(0, 1)) {
          return ff.reserveFailed();
        }
        ff.pushInfo(ApplyFrame.voidFrame());
        int st = Apply.applyWord(ff, target, arg);
        out.status = st;
        out.topAfter = ff.topInfo();
        out.voidFrameOnTop = out.topAfter == ApplyFrame.voidFrame();
        return st;
      }

      @Override
      public Info info(int label) {
        return entry;
      }
    };
    f.next = driver.info(0);
    out.done = runToDone(f);
    out.delivered.addAll(sink.delivered);
    out.fiber = f;
    return out;
  }

  /** Oversaturated ({@code arityLeft == 1}) and undersaturated targets. */
  private static void applyVoidOverUnderSatVsLegacy() {
    try {
      // Oversaturated: Pap needing one more ref, applied to [ref, void].
      // The ref saturates to an IO action; the void applies to that action.
      Con ioResult = intCon(21);
      LaneProbe actionProbe = new LaneProbe(ioResult);
      Info actionFun = funInfo("w32b-over-action", 0, 1, 1, actionProbe);
      Pap actionPap = Pap.ofFunction(actionFun);
      LaneProbe overProbe = new LaneProbe(actionPap);
      Info overFun = funInfo("w32b-over", 0, 2, 3, overProbe);
      Pap overPap = new Pap.R1(overFun, new Object(), 1);
      Object overArg = new Object();
      ReturnSink overSink = new ReturnSink("w32b-over-ret");
      ApplyDriver overDriver = new ApplyDriver(overSink, "w32b-over-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyRefVoid(f, overPap, overArg);
        }
      };
      Fiber overFiber = driveToDone(overDriver);
      LegacyOutcome overLegacy = driveLegacyRef(overPap, overArg);
      check("w32b: refVoid oversat status parity", overDriver.status == overLegacy.status,
          "new=" + overDriver.status + " legacy=" + overLegacy.status);
      check("w32b: refVoid oversat delivers",
          overSink.delivered.get(0) == ioResult
              && overLegacy.delivered.size() == 1
              && overLegacy.delivered.get(0) == ioResult,
          "new=" + overSink.delivered + " legacy=" + overLegacy.delivered);
      check("w32b: refVoid oversat keeps voidFrame",
          overDriver.voidFrameOnTop && overLegacy.voidFrameOnTop,
          "new=" + overDriver.topAfterPush + " legacy=" + overLegacy.topAfter);
      checkClean("refVoid oversat", overFiber);
      // Undersaturated: full-arity Pap applied to [ref, void] extends by one.
      LaneProbe underProbe = new LaneProbe(intCon(22));
      Info underFun = funInfo("w32b-under", 0, 1, 4, underProbe);
      Pap underPap = Pap.ofFunction(underFun);
      Object underArg = new Object();
      ReturnSink underSink = new ReturnSink("w32b-under-ret");
      ApplyDriver underDriver = new ApplyDriver(underSink, "w32b-under-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyRefVoid(f, underPap, underArg);
        }
      };
      Fiber underFiber = driveToDone(underDriver);
      LegacyOutcome underLegacy = driveLegacyRef(underPap, underArg);
      check("w32b: refVoid undersat status parity", underDriver.status == underLegacy.status,
          "new=" + underDriver.status + " legacy=" + underLegacy.status);
      // Transfer-time top is mode-dependent (fast mode folds the pending
      // void synchronously, default mode leaves it for the dispatcher);
      // legacy parity above proves both are the exact protocol.
      if (isFast()) {
        check("w32b: refVoid undersat fast consumes voidFrame",
            underDriver.topAfterPush == underSink.frame,
            "new=" + underDriver.topAfterPush);
      } else {
        check("w32b: refVoid undersat default keeps voidFrame",
            underDriver.topAfterPush == ApplyFrame.voidFrame(),
            "new=" + underDriver.topAfterPush);
      }
      check("w32b: refVoid undersat delivers Pap",
          underSink.delivered.get(0) instanceof Pap
              && underLegacy.delivered.get(0) instanceof Pap,
          "new=" + underSink.delivered + " legacy=" + underLegacy.delivered);
      Pap newPap = (Pap) underSink.delivered.get(0);
      Pap legacyPap = (Pap) underLegacy.delivered.get(0);
      check("w32b: refVoid undersat extends by one",
          newPap.arityLeft == 2 && legacyPap.arityLeft == 2
              && newPap.fun == underFun && legacyPap.fun == underFun,
          "new=" + newPap.arityLeft + " legacy=" + legacyPap.arityLeft);
      checkClean("refVoid undersat", underFiber);
      // Word twin: oversaturated word Pap keeps the legacy protocol.
      LaneProbe wActionProbe = new LaneProbe(intCon(23));
      Info wActionFun = funInfo("w32b-wover-action", 1, 0, 1, wActionProbe);
      Pap wActionPap = Pap.ofFunction(wActionFun);
      LaneProbe wOverProbe = new LaneProbe(wActionPap);
      Info wOverFun = funInfo("w32b-wover", 2, 0, 3, wOverProbe);
      Pap wOverPap = new Pap.W1(wOverFun, 9L, 1);
      ReturnSink wOverSink = new ReturnSink("w32b-wover-ret");
      ApplyDriver wOverDriver = new ApplyDriver(wOverSink, "w32b-wover-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyWordVoid(f, wOverPap, 3L);
        }
      };
      Fiber wOverFiber = driveToDone(wOverDriver);
      LegacyOutcome wOverLegacy = driveLegacyWord(wOverPap, 3L);
      check("w32b: wordVoid oversat status parity", wOverDriver.status == wOverLegacy.status,
          "new=" + wOverDriver.status + " legacy=" + wOverLegacy.status);
      check("w32b: wordVoid oversat delivers",
          wOverSink.delivered.get(0) == wActionProbe.result
              && wOverLegacy.delivered.size() == 1
              && wOverLegacy.delivered.get(0) == wActionProbe.result,
          "new=" + wOverSink.delivered + " legacy=" + wOverLegacy.delivered);
      checkClean("wordVoid oversat", wOverFiber);
    } catch (Throwable t) {
      check("w32b: refVoid over/undersat parity", false, String.valueOf(t));
    }
  }

  /** Tight stack limit: exact-shape gate declines, legacy parity holds. */
  private static void applyVoidTightLimitParity() {
    try {
      Con expected = intCon(24);
      LaneProbe probe = new LaneProbe(expected);
      Pap pap = Pap.ofFunction(funInfo("w32b-tight", 0, 1, 2, probe));
      Object arg = new Object();
      // Fill the fiber so only the sink fits: the exact-shape gate
      // (depth + 1 <= limit) and the legacy reserve fail identically.
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 2, false);
      if (!f.reserve(0, 2)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      ReturnSink sink = new ReturnSink("w32b-tight-ret");
      if (!f.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(sink.frame);
      int st = Apply.applyRefVoid(f, pap, arg);
      // Legacy twin on an identical fiber.
      Fiber g = new Fiber(Abi.DEFAULT_FUEL, 2, false);
      if (!g.reserve(0, 2)) {
        throw new IllegalStateException("reserve: " + g.faultMessage());
      }
      g.pushInfo(Stop.frame(0, 1));
      ReturnSink gsink = new ReturnSink("w32b-tight-legacy-ret");
      if (!g.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + g.faultMessage());
      }
      g.pushInfo(gsink.frame);
      int gst;
      if (!g.reserve(0, 1)) {
        gst = g.reserveFailed();
      } else {
        g.pushInfo(ApplyFrame.voidFrame());
        gst = Apply.applyRef(g, pap, arg);
      }
      check("w32b: tight limit status parity", st == gst, "new=" + st + " legacy=" + gst);
      check("w32b: tight limit depth parity",
          f.stackDepthRefs() == g.stackDepthRefs()
              && f.stackDepthWords() == g.stackDepthWords(),
          "new=" + f.stackDepthRefs() + "/" + f.stackDepthWords()
              + " legacy=" + g.stackDepthRefs() + "/" + g.stackDepthWords());
    } catch (Throwable t) {
      check("w32b: tight limit parity", false, String.valueOf(t));
    }
  }

  /** Bare two-formal {@code Info} function values saturate identically. */
  private static void applyVoidBareFunction() {
    try {
      Con expected = intCon(25);
      LaneProbe probe = new LaneProbe(expected);
      Info fun = funInfo("w32b-bare", 0, 1, 2, probe);
      Object arg = new Object();
      ReturnSink sink = new ReturnSink("w32b-bare-ret");
      ApplyDriver d = new ApplyDriver(sink, "w32b-bare-drv") {
        @Override
        int transfer(Fiber f) {
          return Apply.applyRefVoid(f, fun, arg);
        }
      };
      Fiber f = driveToDone(d);
      check("w32b: bare fun delivers", sink.delivered.get(0) == expected,
          String.valueOf(sink.delivered));
      check("w32b: bare fun installs lane", probe.ran && probe.seen0 == arg,
          "ran=" + probe.ran);
      check("w32b: bare fun leaves no voidFrame", !d.voidFrameOnTop,
          "top=" + d.topAfterPush);
      check("w32b: bare fun fuel proves path",
          d.fuelBefore - d.fuelAfter == (isFast() ? 1 : 0),
          "before=" + d.fuelBefore + " after=" + d.fuelAfter);
      checkClean("bare fun", f);
    } catch (Throwable t) {
      check("w32b: bare fun saturation", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- bootstrap PIC

  /** {@code bootstrapRV} / {@code bootstrapWV} match {@code Apply} shape-for-shape. */
  private static void bootstrapRVWV() {
    try {
      check("w32b: RV bootstrap registered",
          ApplyBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrapRV"),
          String.valueOf(ApplyBootstrap.ALLOWED_BOOTSTRAPS));
      check("w32b: WV bootstrap registered",
          ApplyBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrapWV"),
          String.valueOf(ApplyBootstrap.ALLOWED_BOOTSTRAPS));
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      // Exact Pap through the RV site: PIC and Apply agree, guard installs.
      {
        LaneProbe probe = new LaneProbe(intCon(31));
        Pap pap = Pap.ofFunction(funInfo("w32b-pic-rv", 0, 1, 2, probe));
        Object arg = new Object();
        var site = ApplyBootstrap.bootstrapRV(lookup, "applyRefVoid",
            MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
        var inv = site.dynamicInvoker();
        Fiber f1 = freshFiber();
        int picSt = (int) inv.invoke(f1, (Object) pap, arg);
        Fiber f2 = freshFiber();
        int applySt = Apply.applyRefVoid(f2, pap, arg);
        check("w32b: RV exact status identical", picSt == applySt,
            "pic=" + picSt + " apply=" + applySt);
        check("w32b: RV exact stack identical",
            f1.stackDepthRefs() == f2.stackDepthRefs()
                && f1.stackDepthWords() == f2.stackDepthWords() && f1.next == f2.next,
            "pic=" + f1.stackDepthRefs() + " apply=" + f2.stackDepthRefs());
        Object before = site.getTarget();
        int bad = 0;
        for (int i = 0; i < 1_000; i++) {
          Fiber f = freshFiber();
          Object a = new Object();
          int st = (int) inv.invoke(f, (Object) pap, a);
          if (st != picSt || f.next != pap.fun || f.r[0] != a) {
            bad++;
          }
        }
        check("w32b: RV guard hit stays identical", bad == 0, "bad=" + bad);
        check("w32b: RV site target stable", site.getTarget() == before, "churned");
      }
      // Word twin through the WV site.
      {
        LaneProbe probe = new LaneProbe(intCon(32));
        Pap pap = Pap.ofFunction(funInfo("w32b-pic-wv", 1, 0, 2, probe));
        var site = ApplyBootstrap.bootstrapWV(lookup, "applyWordVoid",
            MethodType.methodType(int.class, Fiber.class, Object.class, long.class));
        var inv = site.dynamicInvoker();
        Fiber f1 = freshFiber();
        int picSt = (int) inv.invoke(f1, (Object) pap, 5L);
        Fiber f2 = freshFiber();
        int applySt = Apply.applyWordVoid(f2, pap, 5L);
        check("w32b: WV exact status identical", picSt == applySt,
            "pic=" + picSt + " apply=" + applySt);
        check("w32b: WV exact installs lane",
            f1.next == f2.next && f1.next == pap.fun && f1.w[0] == 5L && f2.w[0] == 5L,
            "pic=" + f1.next + " apply=" + f2.next);
      }
      // Settled-thunk, unevaluated-thunk, over/under-sat, bare fun: identical.
      {
        LaneProbe probe = new LaneProbe(intCon(33));
        Pap pap = Pap.ofFunction(funInfo("w32b-pic-shapes", 0, 1, 2, probe));
        var site = ApplyBootstrap.bootstrapRV(lookup, "applyRefVoid",
            MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
        var inv = site.dynamicInvoker();
        Thunk settled = new Thunk(Info.thunk(new LaneProbe(null), 0, "w32b-pic-settled"));
        settled.publish(pap);
        Object arg = new Object();
        Fiber f1 = freshFiber();
        int picSettled = (int) inv.invoke(f1, (Object) settled, arg);
        Fiber f2 = freshFiber();
        int applySettled = Apply.applyRefVoid(f2, settled, arg);
        check("w32b: RV settled status identical", picSettled == applySettled,
            "pic=" + picSettled + " apply=" + applySettled);
        Thunk fresh = Thunk.of0(new CountingThunkBody(intCon(34)).entry());
        Fiber f3 = freshFiber();
        int picFresh = (int) inv.invoke(f3, (Object) fresh, arg);
        Fiber f4 = freshFiber();
        int applyFresh = Apply.applyRefVoid(f4, fresh, arg);
        check("w32b: RV unevaluated status identical", picFresh == applyFresh,
            "pic=" + picFresh + " apply=" + applyFresh);
        check("w32b: RV unevaluated stack identical",
            f3.stackDepthRefs() == f4.stackDepthRefs(), "pic=" + f3.stackDepthRefs()
                + " apply=" + f4.stackDepthRefs());
        Pap overPap = new Pap.R1(funInfo("w32b-pic-over", 0, 2, 3, new LaneProbe(null)),
            new Object(), 1);
        Fiber f5 = freshFiber();
        int picOver = (int) inv.invoke(f5, (Object) overPap, arg);
        Fiber f6 = freshFiber();
        int applyOver = Apply.applyRefVoid(f6, overPap, arg);
        check("w32b: RV oversat status identical", picOver == applyOver,
            "pic=" + picOver + " apply=" + applyOver);
        check("w32b: RV oversat next identical", f5.next == f6.next,
            "pic=" + f5.next + " apply=" + f6.next);
        Pap underPap = Pap.ofFunction(funInfo("w32b-pic-under", 0, 1, 4, new LaneProbe(null)));
        Fiber f7 = freshFiber();
        int picUnder = (int) inv.invoke(f7, (Object) underPap, arg);
        Fiber f8 = freshFiber();
        int applyUnder = Apply.applyRefVoid(f8, underPap, arg);
        check("w32b: RV undersat status identical", picUnder == applyUnder,
            "pic=" + picUnder + " apply=" + applyUnder);
        Info bare = funInfo("w32b-pic-bare", 0, 1, 2, new LaneProbe(intCon(35)));
        Fiber f9 = freshFiber();
        int picBare = (int) inv.invoke(f9, (Object) bare, arg);
        Fiber f10 = freshFiber();
        int applyBare = Apply.applyRefVoid(f10, bare, arg);
        check("w32b: RV bare fun status identical", picBare == applyBare,
            "pic=" + picBare + " apply=" + applyBare);
        check("w32b: RV bare fun next identical", f9.next == f10.next,
            "pic=" + f9.next + " apply=" + f10.next);
      }
    } catch (Throwable t) {
      check("w32b: RV/WV bootstrap", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- bound direct entries

  /** Probe carrying an exact-typed bound {@code $direct} worker for the RV site. */
  private static final class DirectRVProbe extends Code {
    final Info self;
    final Object result;
    Object seen0;
    int boundCalls;
    int invokeDirectCalls;

    DirectRVProbe(Object result) {
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "w32b-direct-rv", 0, 1, 2, 0, 0);
    }

    /** Bound {@code $direct} worker of exact type {@code (Fiber, Object)int}. */
    public int rvDirect(Fiber f, Object r0) {
      boundCalls++;
      f.r[0] = r0;
      return run(0, f);
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      invokeDirectCalls++;
      return super.runDirectR1(label, f, r0);
    }

    @Override
    public int run(int label, Fiber f) {
      seen0 = f.r[0];
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Probe carrying an exact-typed bound {@code $direct} worker for the WV site. */
  private static final class DirectWVProbe extends Code {
    final Info self;
    final Object result;
    long seenW0;
    int boundCalls;
    int invokeDirectCalls;

    DirectWVProbe(Object result) {
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "w32b-direct-wv", 1, 0, 2, 0, 0);
    }

    /** Bound {@code $direct} worker of exact type {@code (Fiber, long)int}. */
    public int wvDirect(Fiber f, long w0) {
      boundCalls++;
      f.w[0] = w0;
      return run(0, f);
    }

    @Override
    public int runDirectW1(int label, Fiber f, long w0) {
      invokeDirectCalls++;
      return super.runDirectW1(label, f, w0);
    }

    @Override
    public int run(int label, Fiber f) {
      seenW0 = f.w[0];
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * {@code RVPic}/{@code WVPic} sites targeting a {@code directEntry}-equipped
   * {@code Info} with {@code arityLeft == 2} install the bound
   * {@code directRV}/{@code directWV} target (the {@code hasDirectTarget}
   * path) and return the exact result. In fast mode the guarded call runs the
   * bound worker exactly once and never touches the megamorphic
   * {@code Code.runDirect*} dispatch; in default mode the same installed
   * target falls back to the register path with identical result parity.
   */
  private static void bootstrapRVDirectBound() {
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      // RV: saturating (0, 1) shape with a bound (Fiber, Object)int entry.
      {
        Object expected = intCon(91);
        DirectRVProbe probe = new DirectRVProbe(expected);
        java.lang.invoke.MethodHandle entry = lookup.findVirtual(DirectRVProbe.class,
            "rvDirect", MethodType.methodType(int.class, Fiber.class, Object.class))
            .bindTo(probe);
        probe.self.attachDirectEntry(entry);
        Pap pap = Pap.ofFunction(probe.self);
        Object arg = new Object();
        var site = ApplyBootstrap.bootstrapRV(lookup, "applyRefVoid",
            MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
        var inv = site.dynamicInvoker();
        // The fallback populates the PIC; Apply parity holds on the miss path.
        Fiber f0 = freshFiber();
        int populateSt = (int) inv.invoke(f0, (Object) pap, arg);
        Fiber g0 = freshFiber();
        int applySt = Apply.applyRefVoid(g0, pap, arg);
        check("w32b: RV bound populate status identical", populateSt == applySt,
            "pic=" + populateSt + " apply=" + applySt);
        check("w32b: RV bound populate stack identical",
            f0.stackDepthRefs() == g0.stackDepthRefs()
                && f0.stackDepthWords() == g0.stackDepthWords() && f0.next == g0.next,
            "pic=" + f0.stackDepthRefs() + " apply=" + g0.stackDepthRefs());
        // Reset the path counters so the guarded call below proves which
        // target the PIC installed.
        probe.boundCalls = 0;
        probe.invokeDirectCalls = 0;
        Fiber f1 = freshFiber();
        ReturnSink sink = null;
        if (!isFast()) {
          if (!f1.reserve(4, 8)) {
            throw new IllegalStateException("reserve: " + f1.faultMessage());
          }
          f1.pushInfo(Stop.frame(0, 1));
          sink = new ReturnSink("w32b-direct-rv-ret");
          if (!f1.reserve(0, 1)) {
            throw new IllegalStateException("reserve: " + f1.faultMessage());
          }
          f1.pushInfo(sink.frame);
        }
        int picSt = (int) inv.invoke(f1, (Object) pap, arg);
        if (isFast()) {
          // Inline RETURN leaves the exact result in r0 with no dispatcher.
          check("w32b: RV bound delivers exact",
              picSt == Abi.RETURN && f1.r[0] == expected && probe.seen0 == arg,
              "st=" + picSt + " r0=" + f1.r[0]);
          check("w32b: RV bound entry runs inline", probe.boundCalls == 1,
              "bound=" + probe.boundCalls);
          check("w32b: RV skips invokeDirect dispatch", probe.invokeDirectCalls == 0,
              "invokeDirect=" + probe.invokeDirectCalls);
        } else {
          check("w32b: RV default keeps register path",
              picSt == Abi.CONTINUE && probe.boundCalls == 0
                  && f1.next == probe.self && f1.r[0] == arg,
              "st=" + picSt + " bound=" + probe.boundCalls);
          int done = runToDone(f1);
          check("w32b: RV bound delivers exact",
              done == Abi.DONE && sink.delivered.size() == 1
                  && sink.delivered.get(0) == expected && probe.seen0 == arg,
              "done=" + done + " delivered=" + sink.delivered);
        }
      }
      // WV: saturating (1, 0) shape with a bound (Fiber, long)int entry.
      {
        Object expected = intCon(92);
        DirectWVProbe probe = new DirectWVProbe(expected);
        java.lang.invoke.MethodHandle entry = lookup.findVirtual(DirectWVProbe.class,
            "wvDirect", MethodType.methodType(int.class, Fiber.class, long.class))
            .bindTo(probe);
        probe.self.attachDirectEntry(entry);
        Pap pap = Pap.ofFunction(probe.self);
        var site = ApplyBootstrap.bootstrapWV(lookup, "applyWordVoid",
            MethodType.methodType(int.class, Fiber.class, Object.class, long.class));
        var inv = site.dynamicInvoker();
        Fiber f0 = freshFiber();
        int populateSt = (int) inv.invoke(f0, (Object) pap, 5L);
        Fiber g0 = freshFiber();
        int applySt = Apply.applyWordVoid(g0, pap, 5L);
        check("w32b: WV bound populate status identical", populateSt == applySt,
            "pic=" + populateSt + " apply=" + applySt);
        check("w32b: WV bound populate stack identical",
            f0.stackDepthRefs() == g0.stackDepthRefs()
                && f0.stackDepthWords() == g0.stackDepthWords() && f0.next == g0.next,
            "pic=" + f0.stackDepthRefs() + " apply=" + g0.stackDepthRefs());
        probe.boundCalls = 0;
        probe.invokeDirectCalls = 0;
        Fiber f1 = freshFiber();
        ReturnSink sink = null;
        if (!isFast()) {
          if (!f1.reserve(4, 8)) {
            throw new IllegalStateException("reserve: " + f1.faultMessage());
          }
          f1.pushInfo(Stop.frame(0, 1));
          sink = new ReturnSink("w32b-direct-wv-ret");
          if (!f1.reserve(0, 1)) {
            throw new IllegalStateException("reserve: " + f1.faultMessage());
          }
          f1.pushInfo(sink.frame);
        }
        int picSt = (int) inv.invoke(f1, (Object) pap, 5L);
        if (isFast()) {
          // Inline RETURN leaves the exact result in r0 with no dispatcher.
          check("w32b: WV bound delivers exact",
              picSt == Abi.RETURN && f1.r[0] == expected && probe.seenW0 == 5L,
              "st=" + picSt + " r0=" + f1.r[0]);
          check("w32b: WV bound entry runs inline", probe.boundCalls == 1,
              "bound=" + probe.boundCalls);
          check("w32b: WV skips invokeDirect dispatch", probe.invokeDirectCalls == 0,
              "invokeDirect=" + probe.invokeDirectCalls);
        } else {
          check("w32b: WV default keeps register path",
              picSt == Abi.CONTINUE && probe.boundCalls == 0
                  && f1.next == probe.self && f1.w[0] == 5L,
              "st=" + picSt + " bound=" + probe.boundCalls);
          int done = runToDone(f1);
          check("w32b: WV bound delivers exact",
              done == Abi.DONE && sink.delivered.size() == 1
                  && sink.delivered.get(0) == expected && probe.seenW0 == 5L,
              "done=" + done + " delivered=" + sink.delivered);
        }
      }
    } catch (Throwable t) {
      check("w32b: RV/WV bound direct entry", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- unknown-return gate

  /** Direct unit matrix for {@code Fiber.tryDirectUnknownReturn}. */
  private static void unknownReturnGate() {
    try {
      ReturnSink sink = new ReturnSink("w32b-gate-ret");
      Fiber f = freshFiber();
      if (!f.reserve(0, 2)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      if (!f.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(sink.frame);
      int depth = f.stackDepthRefs();
      check("w32b: gate accepts clean RETURN",
          f.tryDirectUnknownReturn(depth, Abi.RETURN, sink.frame), "declined");
      check("w32b: gate refuses non-RETURN",
          !f.tryDirectUnknownReturn(depth, Abi.CONTINUE, sink.frame)
              && !f.tryDirectUnknownReturn(depth, Abi.ENTER, sink.frame)
              && !f.tryDirectUnknownReturn(depth, Abi.RAISE, sink.frame)
              && !f.tryDirectUnknownReturn(depth, Abi.BLOCK, sink.frame),
          "accepted");
      check("w32b: gate refuses depth mismatch",
          !f.tryDirectUnknownReturn(depth + 1, Abi.RETURN, sink.frame)
              && !f.tryDirectUnknownReturn(depth - 1, Abi.RETURN, sink.frame),
          "accepted");
      Info other = Info.block(new LaneProbe(null), 0, Abi.RETURN_POINT, "w32b-gate-other",
          0, 0, 0, 0);
      check("w32b: gate refuses foreign top",
          !f.tryDirectUnknownReturn(depth, Abi.RETURN, other), "accepted");
      // Surplus ApplyFrame above the return point: oversaturation declines.
      if (!f.reserve(0, 2)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      Object surplusArg = new Object();
      f.pushR(surplusArg);
      f.pushInfo(ApplyFrame.ref());
      check("w32b: gate refuses surplus frame",
          !f.tryDirectUnknownReturn(depth, Abi.RETURN, sink.frame), "accepted");
      f.popFrame(ApplyFrame.ref());
      check("w32b: gate leaves stack untouched",
          f.stackDepthRefs() == depth && f.topInfo() == sink.frame,
          "refs=" + f.stackDepthRefs());
      f.popFrame(sink.frame);
      // Checking fibers always decline.
      Fiber checking = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      if (!checking.reserve(0, 2)) {
        throw new IllegalStateException("reserve: " + checking.faultMessage());
      }
      checking.pushInfo(Stop.frame(0, 1));
      ReturnSink csink = new ReturnSink("w32b-gate-checking-ret");
      if (!checking.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + checking.faultMessage());
      }
      checking.pushInfo(csink.frame);
      int cdepth = checking.stackDepthRefs();
      check("w32b: gate refuses checking fiber",
          !checking.tryDirectUnknownReturn(cdepth, Abi.RETURN, csink.frame), "accepted");
      // Exhausted fuel zeroes and declines.
      Fiber tired = freshFiber();
      if (!tired.reserve(0, 2)) {
        throw new IllegalStateException("reserve: " + tired.faultMessage());
      }
      tired.pushInfo(Stop.frame(0, 1));
      ReturnSink tsink = new ReturnSink("w32b-gate-tired-ret");
      if (!tired.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + tired.faultMessage());
      }
      tired.pushInfo(tsink.frame);
      int tdepth = tired.stackDepthRefs();
      tired.fuel = 1;
      check("w32b: gate refuses exhausted fuel",
          !tired.tryDirectUnknownReturn(tdepth, Abi.RETURN, tsink.frame)
              && tired.fuel == 0,
          "fuel=" + tired.fuel);
    } catch (Throwable t) {
      check("w32b: unknown-return gate", false, String.valueOf(t));
    }
  }

  /** 50,000 inline resumes with zero dispatcher involvement. */
  private static void unknownReturnLoop50k() {
    try {
      ReturnSink sink = new ReturnSink("w32b-loop-ret");
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      final long[] cell = new long[1];
      Code callee = new Code() {
        @Override
        public int run(int label, Fiber ff) {
          ff.r[0] = intCon(cell[0]);
          return Abi.RETURN;
        }

        @Override
        public Info info(int label) {
          throw new UnsupportedOperationException("loop");
        }
      };
      long sum = 0;
      int inline = 0;
      for (long i = 1; i <= 50_000; i++) {
        if (!f.reserve(0, 1)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushInfo(sink.frame);
        int depth = f.stackDepthRefs();
        cell[0] = i;
        int st = callee.run(0, f);
        if (st == Abi.RETURN && f.tryDirectUnknownReturn(depth, st, sink.frame)) {
          inline++;
          f.popFrame(sink.frame);
          sum += conWord(f.r[0]);
        } else {
          throw new IllegalStateException("bounce at " + i + " st=" + st);
        }
      }
      check("w32b: 50000 resumes stayed inline", inline == 50_000, "inline=" + inline);
      check("w32b: 50000 resumes fold exactly", sum == 50_000L * 50_001L / 2, "sum=" + sum);
      check("w32b: loop leaves fiber clean",
          f.stackDepthRefs() == 1 && f.stackDepthWords() == 0 && f.directDepth == 0,
          "refs=" + f.stackDepthRefs() + " direct=" + f.directDepth);
      check("w32b: loop preserves fuel headroom", f.fuel > 1, "fuel=" + f.fuel);
    } catch (Throwable t) {
      check("w32b: unknown-return 50k loop", false, String.valueOf(t));
    }
  }

  /** Oversaturation and fuel decline paths stay fail-closed. */
  private static void unknownReturnDeclineShapes() {
    try {
      // Oversaturated unknown apply: surplus ApplyFrame above returnLabel,
      // callee RETURNS into it; the gate declines and the stack is intact.
      ReturnSink sink = new ReturnSink("w32b-decline-ret");
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      if (!f.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(sink.frame);
      int depth = f.stackDepthRefs();
      LaneProbe actionProbe = new LaneProbe(intCon(41));
      Pap action = Pap.ofFunction(funInfo("w32b-decline-action", 0, 1, 1, actionProbe));
      if (!f.reserve(0, 2)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      // Surplus oversaturation residue: the folded Pap plus its lane frame.
      f.pushR(action);
      f.pushInfo(ApplyFrame.ref());
      // Simulate the transfer returning RETURN with the surplus frame present:
      // the gate must decline because the depth no longer matches.
      check("w32b: oversat unknown apply declines inline",
          !f.tryDirectUnknownReturn(depth, Abi.RETURN, sink.frame), "accepted");
      check("w32b: oversat stack intact for dispatcher",
          f.stackDepthRefs() == depth + 2 && f.topInfo() == ApplyFrame.ref(),
          "refs=" + f.stackDepthRefs() + " top=" + f.topInfo());
    } catch (Throwable t) {
      check("w32b: unknown-return decline shapes", false, String.valueOf(t));
    }
  }

  /** Fuel exhaustion yields cleanly and resumes to the exact value. */
  private static void unknownReturnFuelYield() {
    try {
      Con expected = intCon(42);
      LaneProbe probe = new LaneProbe(expected);
      Pap pap = Pap.ofFunction(funInfo("w32b-yield", 0, 1, 2, probe));
      Object arg = new Object();
      ReturnSink sink = new ReturnSink("w32b-yield-ret");
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      if (!f.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(sink.frame);
      f.fuel = 1;
      int st = Apply.applyRefVoid(f, pap, arg);
      if (isFast()) {
        check("w32b: exhausted fuel yields", st == Abi.YIELD, "st=" + st);
      } else {
        check("w32b: default mode debits no fuel", st == Abi.CONTINUE, "st=" + st);
      }
      f.fuel = 1_000_000L;
      int done = runToDone(f);
      check("w32b: refuelled run completes", done == Abi.DONE && sink.delivered.get(0) == expected,
          "done=" + done + " delivered=" + sink.delivered);
    } catch (Throwable t) {
      check("w32b: fuel yield", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- lowering eligibility

  private static Ident lid(String name) {
    return new Ident("u." + name, "binding", "u", null, "v", name, null, 0);
  }

  private static Binder binder(String name, Rep rep) {
    return new Binder(lid(name), List.of(rep), false);
  }

  private static CaseE tinyCase(Rep result) {
    return new CaseE(new LitE(new Lit("number", "int", "1", null, null, null, null, null)),
        binder("w32b-b", Rep.INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new LitE(new Lit("number", "int", "2", null, null, null, null, null)))));
  }

  /** The inline gate admits tiny single continuations, refuses the rest. */
  private static void loweringEligibility() {
    try {
      CaseE tinyWord = tinyCase(Rep.INT);
      check("w32b: gate admits tiny word case",
          ImmediateContAndTailLowering.unknownReturnInlineEligible(tinyWord, true,
              List.of(Rep.INT)),
          "refused");
      check("w32b: gate admits single-ref case",
          ImmediateContAndTailLowering.unknownReturnInlineEligible(tinyWord, true,
              List.of(Rep.LIFTED)),
          "refused");
      check("w32b: gate refuses null", !ImmediateContAndTailLowering.unknownReturnInlineEligible(
          null, true, List.of(Rep.INT)), "accepted");
      check("w32b: gate refuses non-tail",
          !ImmediateContAndTailLowering.unknownReturnInlineEligible(tinyWord, false,
              List.of(Rep.INT)),
          "accepted");
      CaseE twoAlts = new CaseE(new LitE(new Lit("number", "int", "1", null, null, null, null,
          null)),
          binder("w32b-b2", Rep.INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("lit", null, new Lit("number", "int", "0", null, null, null, null,
          null), List.of(),
              new LitE(new Lit("number", "int", "2", null, null, null, null, null))),
              new Alt("default", null, null, List.of(),
                  new LitE(new Lit("number", "int", "3", null, null, null, null, null)))));
      check("w32b: gate refuses multi-alt",
          !ImmediateContAndTailLowering.unknownReturnInlineEligible(twoAlts, true,
              List.of(Rep.INT)),
          "accepted");
      check("w32b: gate refuses multi-ref",
          !ImmediateContAndTailLowering.unknownReturnInlineEligible(tinyWord, true,
              List.of(Rep.LIFTED, Rep.LIFTED)),
          "accepted");
      check("w32b: gate refuses mixed lanes",
          !ImmediateContAndTailLowering.unknownReturnInlineEligible(tinyWord, true,
              List.of(Rep.INT, Rep.LIFTED)),
          "accepted");
      // A 30-deep case nest exceeds the 12-node budget: premise then refusal.
      CaseE big = tinyCase(Rep.INT);
      for (int i = 0; i < 30; i++) {
        big = new CaseE(big, binder("w32b-n" + i, Rep.INT),
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), big)));
      }
      check("w32b: big tree premise", ImmediateContAndTailLowering.astNodes(big, 12) > 12,
          "nodes=" + ImmediateContAndTailLowering.astNodes(big, 12));
      check("w32b: gate refuses big tree",
          !ImmediateContAndTailLowering.unknownReturnInlineEligible(big, true,
              List.of(Rep.INT)),
          "accepted");
    } catch (Throwable t) {
      check("w32b: lowering eligibility", false, String.valueOf(t));
    }
  }

  /** Thunk body returning a preset value while counting evaluations. */
  private static final class CountingThunkBody extends Code {
    final Object value;
    int runs;
    private final Info self;

    CountingThunkBody(Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "w32b-count-thunk");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------- forceDirect flag+fuel

  /** One-shot driver mimicking the generated {@code CaseE} slow path. */
  private static final class ForceProbe extends Code {
    final Thunk scrut;
    final ReturnSink sink;
    final Info entry;
    int lastStatus = -999;
    long fuelBefore = -1;
    long fuelAfter = -1;

    ForceProbe(Thunk scrut, ReturnSink sink) {
      this.scrut = scrut;
      this.sink = sink;
      this.entry = Info.block(this, 0, Abi.FUNCTION, "w32b-force-probe", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(sink.frame);
      int depth = f.stackDepthRefs();
      fuelBefore = f.fuel;
      int st = Thunk.forceDirect(f, scrut, sink.frame, depth);
      fuelAfter = f.fuel;
      lastStatus = st;
      if (st == Integer.MIN_VALUE) {
        sink.delivered.add(f.r[0]);
        return Abi.RETURN;
      }
      return st;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Zero-lookup flag plus single-debit fuel accounting. */
  private static void forceDirectFlagAndFuel() {
    String prev = System.getProperty("ghcjvm.rts.directThunkForce");
    try {
      System.setProperty("ghcjvm.rts.directThunkForce", "true");
      Thunk.refreshDirectThunkForceFlag();
      // Updating thunk: entry grant + one body step.
      {
        Con expected = intCon(51);
        CountingThunkBody body = new CountingThunkBody(expected);
        Thunk t = Thunk.of0(body.entry());
        ReturnSink sink = new ReturnSink("w32b-force-ret");
        ForceProbe p = new ForceProbe(t, sink);
        Fiber f = freshFiber();
        if (!f.reserve(4, 8)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushInfo(Stop.frame(0, 1));
        f.next = p.entry;
        int done = runToDone(f);
        if (isFast()) {
          check("w32b: force stays inline", p.lastStatus == Integer.MIN_VALUE,
              "st=" + p.lastStatus);
          check("w32b: force costs two fuel",
              p.fuelBefore - p.fuelAfter == 2,
              "before=" + p.fuelBefore + " after=" + p.fuelAfter);
        } else {
          check("w32b: default force bounces", p.lastStatus == Abi.ENTER,
              "st=" + p.lastStatus);
          check("w32b: default force debits nothing", p.fuelBefore == p.fuelAfter,
              "before=" + p.fuelBefore + " after=" + p.fuelAfter);
        }
        check("w32b: force delivers exact",
            done == Abi.DONE && sink.delivered.size() == 1
                && sink.delivered.get(0) == expected && body.runs == 1,
            "done=" + done + " delivered=" + sink.delivered + " runs=" + body.runs);
      }
      // Settled thunk: entry grant only.
      if (isFast()) {
        Con expected = intCon(52);
        Thunk t = Thunk.of0(new CountingThunkBody(intCon(0)).entry());
        t.publish(expected);
        ReturnSink sink = new ReturnSink("w32b-force-settled-ret");
        ForceProbe p = new ForceProbe(t, sink);
        Fiber f = freshFiber();
        if (!f.reserve(4, 8)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushInfo(Stop.frame(0, 1));
        f.next = p.entry;
        int done = runToDone(f);
        check("w32b: settled force stays inline", p.lastStatus == Integer.MIN_VALUE,
            "st=" + p.lastStatus);
        check("w32b: settled force costs one fuel", p.fuelBefore - p.fuelAfter == 1,
            "before=" + p.fuelBefore + " after=" + p.fuelAfter);
        check("w32b: settled force delivers",
            done == Abi.DONE && sink.delivered.get(0) == expected,
            "done=" + done + " delivered=" + sink.delivered);
      }
      // Kill switch off: decline even in fast mode, exact via dispatcher.
      {
        System.setProperty("ghcjvm.rts.directThunkForce", "false");
        Thunk.refreshDirectThunkForceFlag();
        Con expected = intCon(53);
        CountingThunkBody body = new CountingThunkBody(expected);
        Thunk t = Thunk.of0(body.entry());
        ReturnSink sink = new ReturnSink("w32b-force-kill-ret");
        ForceProbe p = new ForceProbe(t, sink);
        Fiber f = freshFiber();
        if (!f.reserve(4, 8)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushInfo(Stop.frame(0, 1));
        f.next = p.entry;
        int done = runToDone(f);
        check("w32b: killed switch declines", p.lastStatus == Abi.ENTER,
            "st=" + p.lastStatus);
        check("w32b: killed switch delivers exact",
            done == Abi.DONE && sink.delivered.get(0) == expected && body.runs == 1,
            "done=" + done + " delivered=" + sink.delivered + " runs=" + body.runs);
      }
      // Switch back on: inline again.
      {
        System.setProperty("ghcjvm.rts.directThunkForce", "true");
        Thunk.refreshDirectThunkForceFlag();
        Con expected = intCon(54);
        CountingThunkBody body = new CountingThunkBody(expected);
        Thunk t = Thunk.of0(body.entry());
        ReturnSink sink = new ReturnSink("w32b-force-restore-ret");
        ForceProbe p = new ForceProbe(t, sink);
        Fiber f = freshFiber();
        if (!f.reserve(4, 8)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushInfo(Stop.frame(0, 1));
        f.next = p.entry;
        int done = runToDone(f);
        if (isFast()) {
          check("w32b: restored switch inlines", p.lastStatus == Integer.MIN_VALUE,
              "st=" + p.lastStatus);
        }
        check("w32b: restored switch delivers",
            done == Abi.DONE && sink.delivered.get(0) == expected && body.runs == 1,
            "done=" + done + " delivered=" + sink.delivered + " runs=" + body.runs);
      }
    } catch (Throwable t) {
      check("w32b: forceDirect flag and fuel", false, String.valueOf(t));
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.rts.directThunkForce");
      } else {
        System.setProperty("ghcjvm.rts.directThunkForce", prev);
      }
      try {
        Thunk.refreshDirectThunkForceFlag();
      } catch (Throwable t) {
        check("w32b: force flag restore", false, String.valueOf(t));
      }
    }
  }

  // ------------------------------------------------- sync catch unwind

  private static Info funInfoCode(String name, int words, int refs, int arity, Code code) {
    return Info.blockWithFormal(code, 0, Abi.FUNCTION, name, words, refs, arity, 0, 0);
  }

  /** Handler counting runs, recording the entry mask, re-raising on demand. */
  private static final class HandlerCode extends Code {
    final Object result;
    final HsException reRaise;
    final int raiseTimes;
    int runs;
    int maskSeen = -999;

    HandlerCode(Object result, HsException reRaise, int raiseTimes) {
      this.result = result;
      this.reRaise = reRaise;
      this.raiseTimes = raiseTimes;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      maskSeen = f.mask;
      if (runs <= raiseTimes) {
        f.raised = reRaise;
        return Abi.RAISE;
      }
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("handler");
    }
  }

  /** 64 nested mask/catch/re-raise levels unwind inline with exact masks. */
  private static void catchSyncUnwind64() {
    try {
      if (!isFast()) {
        // Fail-closed in default mode: decline with zero mutation.
        Fiber f = freshFiber();
        Info popCatch = Info.block(new LaneProbe(null), 0, Abi.RETURN_POINT,
            "w32b-sync-pop", 0, 0, 0, 1);
        Info tramp = Info.block(new LaneProbe(null), 0, Abi.FUNCTION, "<catch-handler>",
            0, 2, 0, 0);
        Pap handler = Pap.ofFunction(
            funInfoCode("w32b-sync-h", 0, 1, 2, new HandlerCode(intCon(61), null, 0)));
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int refsBefore = f.stackDepthRefs();
        int wordsBefore = f.stackDepthWords();
        f.raised = new HsException(HsException.USER, intCon(60));
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refsBefore);
        check("w32b: default mode declines inline unwind", sd == Integer.MIN_VALUE,
            "sd=" + sd);
        check("w32b: decline mutates nothing",
            f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore
                && f.raised != null,
            "refs=" + f.stackDepthRefs() + " raised=" + f.raised);
        return;
      }
      int depth = 64;
      Con expected = intCon(61);
      HsException ex = new HsException(HsException.USER, intCon(60));
      HandlerCode handlerCode = new HandlerCode(expected, ex, depth - 1);
      Info handlerFun = funInfoCode("w32b-sync-h", 0, 1, 2, handlerCode);
      Pap handler = Pap.ofFunction(handlerFun);
      Info popCatch = Info.block(new LaneProbe(null), 0, Abi.RETURN_POINT, "w32b-sync-pop",
          0, 0, 0, 1);
      Info tramp = Info.block(new LaneProbe(null), 0, Abi.FUNCTION, "<catch-handler>",
          0, 2, 0, 0);
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      for (int level = 0; level < depth; level++) {
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
      }
      f.raised = ex;
      int inline = 0;
      boolean first = true;
      while (true) {
        int refs = f.stackDepthRefs();
        int catchDepth = refs - (first ? 0 : 1);
        if (!first && f.topInfo() != MaskFrame.frame()) {
          throw new IllegalStateException(
              "expected live handler mask on top, got " + f.topInfo());
        }
        first = false;
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, catchDepth);
        if (sd == Integer.MIN_VALUE) {
          throw new IllegalStateException(
              "declined at run " + handlerCode.runs + " refs=" + refs);
        }
        inline++;
        Object arg = f.takeR(0);
        int st = Apply.applyRefVoid(f, handler, arg);
        if (st != Abi.CONTINUE || f.next != handlerFun) {
          throw new IllegalStateException("handler enter st=" + st + " next=" + f.next);
        }
        int hst = handlerCode.run(0, f);
        if (hst == Abi.RETURN) {
          check("w32b: handler ran under MASKED_INTERRUPTIBLE",
              handlerCode.maskSeen == Abi.MASKED_INTERRUPTIBLE,
              "mask=" + handlerCode.maskSeen);
          boolean finished = MaskFrame.finishInline(f, sd, null);
          check("w32b: final mask restore pops", finished, "sd=" + sd);
          break;
        }
        if (hst != Abi.RAISE) {
          throw new IllegalStateException("handler st=" + hst);
        }
      }
      check("w32b: 64 levels unwound inline", inline == depth, "inline=" + inline);
      check("w32b: handler ran 64 times", handlerCode.runs == depth,
          "runs=" + handlerCode.runs);
      check("w32b: handler saw interruptible mask", handlerCode.maskSeen
          == Abi.MASKED_INTERRUPTIBLE, "mask=" + handlerCode.maskSeen);
      check("w32b: final result exact", f.r[0] == expected, "r0=" + f.r[0]);
      check("w32b: mask restored to UNMASKED", f.mask == Abi.UNMASKED, "mask=" + f.mask);
      check("w32b: raise cleared", f.raised == null, "raised=" + f.raised);
      checkClean("sync unwind 64", f);
    } catch (Throwable t) {
      check("w32b: sync unwind 64", false, String.valueOf(t));
    }
  }

  /** Decline matrix: blackhole, STM, async, poll, geometry. */
  private static void catchDeclineShapes() {
    try {
      Info popCatch = Info.block(new LaneProbe(null), 0, Abi.RETURN_POINT,
          "w32b-decline-pop", 0, 0, 0, 1);
      Info tramp = Info.block(new LaneProbe(null), 0, Abi.FUNCTION, "<catch-handler>",
          0, 2, 0, 0);
      Pap handler = Pap.ofFunction(
          funInfoCode("w32b-decline-h", 0, 1, 2, new HandlerCode(intCon(62), null, 0)));
      HsException ex = new HsException(HsException.USER, intCon(60));
      // ThunkUpdate blackhole between raise and catch declines.
      {
        Fiber f = freshFiber();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int refs = f.stackDepthRefs();
        int words = f.stackDepthWords();
        Thunk blackholed = Thunk.of0(new CountingThunkBody(intCon(0)).entry());
        if (!f.reserve(0, 1)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushR(blackholed);
        f.pushInfo(ThunkUpdate.frame());
        f.raised = ex;
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refs);
        check("w32b: blackhole above declines", sd == Integer.MIN_VALUE, "sd=" + sd);
        check("w32b: blackhole decline mutates nothing",
            f.stackDepthRefs() == refs + 2 && f.stackDepthWords() == words
                && f.raised == ex,
            "refs=" + f.stackDepthRefs());
      }
      // MaskFrame above is allowed and restores the mask (fast mode only:
      // the gate declines everything otherwise).
      if (isFast()) {
        Fiber f = freshFiber();
        f.mask = Abi.MASKED_UNINTERRUPTIBLE;
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.MASKED_UNINTERRUPTIBLE,
            popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int refs = f.stackDepthRefs();
        if (!MaskFrame.push(f, Abi.UNMASKED)) {
          throw new IllegalStateException("mask push: " + f.faultMessage());
        }
        f.raised = ex;
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refs);
        check("w32b: mask above unwinds inline", sd != Integer.MIN_VALUE, "sd=" + sd);
        // Unwinding pops the above MaskFrame (restoring its saved UNMASKED),
        // then the catch installs the handler mask from there — exactly like
        // Dispatcher.unwindRaise — so the handler runs MASKED_INTERRUPTIBLE
        // with its own restore pushed (positive signed depth).
        check("w32b: mask above restores",
            f.mask == Abi.MASKED_INTERRUPTIBLE && sd > 0,
            "mask=" + f.mask + " sd=" + sd);
      }
      // STM_RETRY and STACK_OVERFLOW propagate past catch#.
      for (String tag : new String[] {HsException.STM_RETRY, HsException.STACK_OVERFLOW}) {
        Fiber f = freshFiber();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int refs = f.stackDepthRefs();
        f.raised = new HsException(tag, intCon(63));
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refs);
        check("w32b: " + tag + " declines", sd == Integer.MIN_VALUE, "sd=" + sd);
        check("w32b: " + tag + " stays raised", f.raised != null, "raised=" + f.raised);
      }
      // In-flight async delivery declines.
      {
        Fiber f = freshFiber();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int refs = f.stackDepthRefs();
        f.raised = ex;
        f.deliveringAsync = true;
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refs);
        check("w32b: deliveringAsync declines", sd == Integer.MIN_VALUE, "sd=" + sd);
        f.deliveringAsync = false;
      }
      // Armed poll word declines.
      {
        Fiber f = freshFiber();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int refs = f.stackDepthRefs();
        f.raised = ex;
        f.skipAsyncPoll = true;
        f.refreshPollFlags();
        boolean armed = f.pollFlags != 0;
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refs);
        check("w32b: armed poll declines", !armed || sd == Integer.MIN_VALUE,
            "armed=" + armed + " sd=" + sd);
        f.skipAsyncPoll = false;
        f.refreshPollFlags();
      }
      // Wrong popCatch identity and wrong depth decline.
      {
        Fiber f = freshFiber();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handler, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int refs = f.stackDepthRefs();
        f.raised = ex;
        Info foreign = Info.block(new LaneProbe(null), 0, Abi.RETURN_POINT,
            "w32b-foreign-pop", 0, 0, 0, 1);
        check("w32b: foreign popCatch declines",
            CatchFrame.tryUnwindSyncRaiseInline(f, foreign, refs) == Integer.MIN_VALUE,
            "accepted");
        check("w32b: short depth declines",
            CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refs - 4) == Integer.MIN_VALUE,
            "accepted");
        check("w32b: geometry decline mutates nothing",
            f.stackDepthRefs() == refs && f.raised == ex, "refs=" + f.stackDepthRefs());
      }
    } catch (Throwable t) {
      check("w32b: decline shapes", false, String.valueOf(t));
    }
  }

  /** End-to-end catch through the dispatcher (both modes, RAISE fast arm). */
  private static void catchDispatcherPath() {
    try {
      Con mapped = intCon(64);
      HandlerCode handlerCode = new HandlerCode(mapped, null, 0);
      Pap handler = Pap.ofFunction(funInfoCode("w32b-dispatch-h", 0, 1, 2, handlerCode));
      Info trampoline;
      {
        Code trampCode = new Code() {
          final Info self = Info.block(this, 0, Abi.FUNCTION, "<catch-handler>", 0, 2,
              0, 0);

          @Override
          public int run(int label, Fiber f) {
            Object h = f.r[1];
            Object a = f.r[0];
            return Apply.applyRefVoid(f, h, a);
          }

          @Override
          public Info info(int label) {
            return self;
          }
        };
        trampoline = trampCode.info(0);
      }
      HsException ex = new HsException(HsException.USER, intCon(60));
      Code raiser = new Code() {
        final Info self = Info.block(this, 0, Abi.FUNCTION, "w32b-raiser", 0, 0, 0, 0);

        @Override
        public int run(int label, Fiber f) {
          f.raised = ex;
          return Abi.RAISE;
        }

        @Override
        public Info info(int label) {
          return self;
        }
      };
      ReturnSink sink = new ReturnSink("w32b-dispatch-ret");
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(0, 1));
      if (!f.reserve(0, 1)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(sink.frame);
      int expectedDepth = f.stackDepthRefs() + 4;
      if (!CatchFrame.pushCompiledWithPop(f, trampoline, handler, Abi.UNMASKED,
          sink.frame)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      if (f.stackDepthRefs() != expectedDepth) {
        throw new IllegalStateException("geometry refs=" + f.stackDepthRefs());
      }
      f.next = raiser.info(0);
      int done = runToDone(f);
      check("w32b: dispatcher catch completes", done == Abi.DONE, "done=" + done);
      check("w32b: dispatcher catch delivers",
          sink.delivered.size() == 1 && sink.delivered.get(0) == mapped,
          "delivered=" + sink.delivered);
      check("w32b: dispatcher handler ran once", handlerCode.runs == 1,
          "runs=" + handlerCode.runs);
      check("w32b: dispatcher handler masked", handlerCode.maskSeen
          == Abi.MASKED_INTERRUPTIBLE, "mask=" + handlerCode.maskSeen);
      check("w32b: dispatcher mask restored", f.mask == Abi.UNMASKED, "mask=" + f.mask);
      checkClean("dispatcher catch", f);
    } catch (Throwable t) {
      check("w32b: dispatcher catch path", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- codegen emission+run

  private static Map<String, Object> jlid(String name) {
    return Map.of("entity", "binding", "ns", "v", "name", name, "ord", 0);
  }

  private static Map<String, Object> jvar(String name) {
    return Map.of("var", jlid(name));
  }

  private static Map<String, Object> japp(Object fun, List<?> args) {
    return Map.of("e", "app", "fun", fun, "args", args);
  }

  private static Map<String, Object> jformal(String name, List<String> reps) {
    return Map.of("id", jlid(name), "reps", reps);
  }

  private static Map<String, Object> jclosure(String update, List<?> formals, Object body,
      List<String> results) {
    Map<String, Object> rhs = new LinkedHashMap<>();
    rhs.put("kind", "closure");
    rhs.put("update", update);
    rhs.put("ccs", "dont-care");
    rhs.put("args", formals);
    rhs.put("free", List.of());
    rhs.put("body", body);
    rhs.put("type_reps", results);
    return rhs;
  }

  private static Map<String, Object> jtopBind(String module, String name, List<?> formals,
      Object body, List<String> results) {
    return Map.of("kind", "bind", "rec", false, "binds",
        List.of(Map.of("binder",
            Map.of("id", Map.of("entity", "binding", "unit", "main", "module", module,
                "ns", "v", "name", name), "reps", List.of("lifted"), "exported", true),
            "rhs", jclosure("reentrant", formals, body, results))));
  }

  private static Map<String, Object> jdocument(String module, List<Object> bindings) {
    return Map.ofEntries(Map.entry("format", "jstg"), Map.entry("version", "2.0-draft"),
        Map.entry("module", Map.of("unit", "main", "name", module)),
        Map.entry("producer", Map.of("ghc", "9.14", "frontend", "wave32b-check")),
        Map.entry("profile",
            Map.of("profile_id", "stable-ghc-9.14", "source_profile", "stable-ghc-9.14",
                "jstg_abi", "jstg-2.0-draft", "machine_model", "jvm64", "word_bits", 64)),
        Map.entry("interface",
            Map.of("hash", "cccccccccccccccccccccccccccccccc", "imports", List.of())),
        Map.entry("opt", "-O0"), Map.entry("opt_flags", List.of()),
        Map.entry("requires", List.of()), Map.entry("bindings", bindings),
        Map.entry("constructors", List.of()), Map.entry("tycons", List.of()),
        Map.entry("externals", List.of()));
  }

  private static Map<String, byte[]> jcompile(String module, Map<String, Object> doc)
      throws Exception {
    Path work = Files.createTempDirectory("w32b-");
    Path path = work.resolve(module + ".json");
    Files.writeString(path, Json.render(doc), StandardCharsets.UTF_8);
    return Main.compile(List.of(path));
  }

  private static byte[] classBytes(Map<String, byte[]> files, String module) {
    String prefix = "hs/main/" + module;
    byte[] bytes = files.get(prefix + ".class");
    if (bytes == null) {
      bytes = files.get(prefix);
    }
    if (bytes == null) {
      throw new IllegalStateException("no class bytes for " + module + ": " + files.keySet());
    }
    return bytes;
  }

  private static Map<String, byte[]> classesOnly(Map<String, byte[]> files) {
    Map<String, byte[]> out = new LinkedHashMap<>();
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class")) {
        out.put(e.getKey().substring(0, e.getKey().length() - ".class".length()), e.getValue());
      }
    }
    return out;
  }

  private static List<Instruction> instructions(java.lang.classfile.MethodModel method) {
    List<Instruction> out = new ArrayList<>();
    method.code().ifPresent(code -> code.elementStream()
        .filter(Instruction.class::isInstance).map(Instruction.class::cast)
        .forEach(out::add));
    return out;
  }

  private static List<String> indyApplyCalls(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (Instruction ins : instructions(m)) {
        if (ins instanceof InvokeDynamicInstruction indy) {
          java.lang.constant.DirectMethodHandleDesc bsm = indy.bootstrapMethod();
          if (bsm != null && bsm.owner().equals(ClassDesc.of("ghcjvm.rts.ApplyBootstrap"))) {
            out.add(indy.name().stringValue());
          }
        }
      }
    }
    return out;
  }

  private static List<String> indyBootstrapNames(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (Instruction ins : instructions(m)) {
        if (ins instanceof InvokeDynamicInstruction indy) {
          java.lang.constant.DirectMethodHandleDesc bsm = indy.bootstrapMethod();
          if (bsm != null && bsm.owner().equals(ClassDesc.of("ghcjvm.rts.ApplyBootstrap"))) {
            out.add(bsm.methodName());
          }
        }
      }
    }
    return out;
  }

  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (Instruction el : instructions(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static List<String> staticCalls(byte[] bytes, String owner) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (Instruction el : instructions(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)) {
          out.add(inv.method().name().stringValue());
        }
      }
    }
    return out;
  }

  private static Fiber runEntry(Info entry, Object[] refs, long[] words) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.next = entry;
    runToDone(f);
    return f;
  }

  /** Tail {@code [REF, VOID]} compiles to the void-carrying site and runs. */
  private static void codegenTailRVEmissionAndRun() {
    try {
      String module = "W32BRV";
      List<Object> formals = List.of(jformal("f", List.of("lifted")),
          jformal("x", List.of("lifted")), jformal("s", List.of()));
      Object body = japp(jlid("f"), List.of(jvar("x"), jvar("s")));
      Map<String, Object> doc = jdocument(module,
          List.of(jtopBind(module, "go", formals, body, List.of("lifted"))));
      Map<String, byte[]> files = jcompile(module, doc);
      byte[] bytes = classBytes(files, module);
      new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
      List<String> indy = indyApplyCalls(bytes);
      List<String> bsms = indyBootstrapNames(bytes);
      check("w32b: tail RV emits applyRefVoid", indy.contains("applyRefVoid"),
          "indy=" + indy);
      check("w32b: tail RV bootstraps RV", bsms.contains("bootstrapRV"), "bsm=" + bsms);
      check("w32b: tail RV pushes no voidFrame",
          !staticCalls(bytes, "ghcjvm/rts/ApplyFrame").contains("voidFrame"),
          "frames=" + staticCalls(bytes, "ghcjvm/rts/ApplyFrame"));
      Info entry = new Linker(files).link(module, "go", 3,
          List.of("lifted", "lifted"), List.of("lifted"));
      LaneProbe probe = new LaneProbe(Con.make(intBoxInfo(), new long[] {71}, new Object[0]));
      Pap pap = Pap.ofFunction(funInfo("w32b-codegen-rv", 0, 1, 2, probe));
      Object x = new Object();
      Fiber f = runEntry(entry, new Object[] {pap, x}, new long[0]);
      check("w32b: tail RV runs exact", probe.ran && probe.seen0 == x,
          "ran=" + probe.ran);
      check("w32b: tail RV delivers",
          f.r[0] instanceof Con && conWord(f.r[0]) == 71L, "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w32b: tail RV codegen", false, String.valueOf(t));
    }
  }

  /** Tail {@code [WORD, VOID]} compiles to the void-carrying site and runs. */
  private static void codegenTailWVEmissionAndRun() {
    try {
      String module = "W32BWV";
      List<Object> formals = List.of(jformal("f", List.of("lifted")),
          jformal("w", List.of("word")), jformal("s", List.of()));
      Object body = japp(jlid("f"), List.of(jvar("w"), jvar("s")));
      Map<String, Object> doc = jdocument(module,
          List.of(jtopBind(module, "go", formals, body, List.of("lifted"))));
      Map<String, byte[]> files = jcompile(module, doc);
      byte[] bytes = classBytes(files, module);
      new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
      List<String> indy = indyApplyCalls(bytes);
      List<String> bsms = indyBootstrapNames(bytes);
      check("w32b: tail WV emits applyWordVoid", indy.contains("applyWordVoid"),
          "indy=" + indy);
      check("w32b: tail WV bootstraps WV", bsms.contains("bootstrapWV"), "bsm=" + bsms);
      Info entry = new Linker(files).link(module, "go", 3,
          List.of("lifted", "word"), List.of("lifted"));
      LaneProbe probe = new LaneProbe(Con.make(intBoxInfo(), new long[] {72}, new Object[0]));
      Pap pap = Pap.ofFunction(funInfo("w32b-codegen-wv", 1, 0, 2, probe));
      Fiber f = runEntry(entry, new Object[] {pap}, new long[] {7L});
      check("w32b: tail WV runs exact", probe.ran && probe.seenW0 == 7L,
          "ran=" + probe.ran + " w0=" + probe.seenW0);
      check("w32b: tail WV delivers",
          f.r[0] instanceof Con && conWord(f.r[0]) == 72L, "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w32b: tail WV codegen", false, String.valueOf(t));
    }
  }

  /** Non-tail unknown apply emits the inline-resume epilogue and runs. */
  private static void codegenNonTailUnknownEpilogue() {
    try {
      String module = "W32BNT";
      List<Object> formals = List.of(jformal("f", List.of("lifted")),
          jformal("x", List.of("lifted")), jformal("s", List.of()));
      Object scrut = japp(jlid("f"), List.of(jvar("x"), jvar("s")));
      Object body = Map.of("e", "case", "scrut", scrut,
          "binder", Map.of("id", jlid("u"), "reps", List.of("lifted")),
          "alt_type", Map.of("t", "poly"),
          "alts", List.of(Map.of("con", Map.of("c", "default"), "binders", List.of(),
              "rhs", japp(jlid("u"), List.of()))));
      Map<String, Object> doc = jdocument(module,
          List.of(jtopBind(module, "go", formals, body, List.of("lifted"))));
      Map<String, byte[]> files = jcompile(module, doc);
      byte[] bytes = classBytes(files, module);
      new Loader(classesOnly(files)).verify("hs/main/" + module, "hs/main/" + module);
      List<String> indy = indyApplyCalls(bytes);
      check("w32b: nontail emits applyRefVoid", indy.contains("applyRefVoid"),
          "indy=" + indy);
      check("w32b: nontail emits unknown-return epilogue",
          hasInvoke(bytes, "ghcjvm/rts/Fiber", "tryDirectUnknownReturn"), "missing");
      Info entry = new Linker(files).link(module, "go", 3,
          List.of("lifted", "lifted"), List.of("lifted"));
      LaneProbe probe = new LaneProbe(Con.make(intBoxInfo(), new long[] {73}, new Object[0]));
      Pap pap = Pap.ofFunction(funInfo("w32b-codegen-nt", 0, 1, 2, probe));
      Object x = new Object();
      Fiber f = runEntry(entry, new Object[] {pap, x}, new long[0]);
      check("w32b: nontail runs exact", probe.ran && probe.seen0 == x,
          "ran=" + probe.ran);
      check("w32b: nontail delivers",
          f.r[0] instanceof Con && conWord(f.r[0]) == 73L, "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w32b: nontail codegen", false, String.valueOf(t));
    }
  }
}
