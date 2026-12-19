// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;

/**
 * F3+F4 differential: the production {@link ApplyBootstrap#bootstrapRef}
 * call site against the static {@link Apply#apply1R} control on twin fresh
 * PAPs sharing capture/argument identities.
 *
 * <p>F3: 1000 fresh same-{@link Info} PAPs with distinct capture sentinels;
 * each step must install its own capture plus its own new argument, and the
 * site must stay non-megamorphic ({@link
 * ApplyBootstrap#isMegamorphicForTests}). F4 triad at Ref sites:
 * polymorphic (bimorphic) undersaturation returning a combined PAP, a
 * chained second apply saturating it, concrete malformed shapes faulting
 * with the exact W305 text with stale registers untouched and no stack
 * leak, every malformed instance refusing (never cached), and a valid
 * apply on the same site still succeeding afterwards.
 *
 * <p>Runnable {@code main}; no production code added.
 */
public final class ApplyRefCaptureParityCheck {
  private ApplyRefCaptureParityCheck() {}

  private static int checks;
  private static final Object STALE = new Object();
  private static final long STALE_WORD = 0x5A17L;
  private static final MethodType REF_TYPE =
      MethodType.methodType(int.class, Fiber.class, Object.class, Object.class);

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("ApplyRefCaptureParityCheck: " + name);
    }
    checks++;
  }

  private static void require(String name, boolean ok) {
    check(name, ok);
  }

  public static void main(String[] args) throws Throwable {
    coreFreshCaptures1000();
    polymorphicUndersaturationAndChain();
    malformedRefusals();
    System.out.println("apply-ref-capture-parity " + checks);
  }

  // ---------------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Prime every observable register lane with stale sentinels. */
  private static void prime(Fiber f, Info staleNext) {
    f.fuel = Abi.DEFAULT_FUEL;
    f.next = staleNext;
    f.w[0] = STALE_WORD;
    f.r[0] = STALE;
    if (f.r.length > 1) {
      f.r[1] = STALE;
    }
  }

  private static CallSite refSite(String name) throws Exception {
    return ApplyBootstrap.bootstrapRef(MethodHandles.lookup(), name, REF_TYPE);
  }

  private static int invokeRef(MethodHandle inv, Fiber f, Object target, Object arg)
      throws Throwable {
    return (int) inv.invokeExact(f, target, arg);
  }

  /** Exact saturated-image equality of the two twin fibers. */
  private static void expectSaturatedTwin(
      String tag, int siteStatus, int controlStatus, Fiber site, Fiber control, Info fun,
      Object capture, Object arg) {
    require(tag + " status-equal", siteStatus == controlStatus);
    require(tag + " status-continue", siteStatus == Abi.CONTINUE);
    require(tag + " next", site.next == fun && control.next == fun);
    require(tag + " capture", site.r[0] == capture && control.r[0] == capture);
    require(tag + " arg", site.r[1] == arg && control.r[1] == arg);
    require(tag + " stack",
        site.stackDepthWords() == 0 && site.stackDepthRefs() == 0
            && control.stackDepthWords() == 0 && control.stackDepthRefs() == 0);
    require(tag + " nofault", site.faultMessage() == null && control.faultMessage() == null);
  }

  // ---------------------------------------------------------- F3 core loop

  private static void coreFreshCaptures1000() throws Throwable {
    // One Info declaring two ref lanes; each fresh PAP captures one ref
    // (arityLeft 1), so one Ref apply saturates with [capture, arg].
    Info fun = funInfo("aprefcap-f3", 0, 2, 2);
    Info staleNext = funInfo("aprefcap-stale", 0, 1, 1);
    CallSite site = refSite("aprefcap-f3");
    MethodHandle inv = site.dynamicInvoker();
    for (int i = 0; i < 1000; i++) {
      Object capture = new Object();
      Object arg = new Object();
      Pap viaSite = new Pap.R1(fun, capture, 1);
      Pap viaControl = new Pap.R1(fun, capture, 1);

      Fiber fb = fiber();
      prime(fb, staleNext);
      int sb = invokeRef(inv, fb, viaSite, arg);

      Fiber fc = fiber();
      prime(fc, staleNext);
      int sc = Apply.apply1R(fc, viaControl, arg);

      try {
        expectSaturatedTwin("f3 i=" + i, sb, sc, fb, fc, fun, capture, arg);
      } catch (AssertionError e) {
        throw new AssertionError(e.getMessage() + " capture=" + capture + " arg=" + arg);
      }
    }
    check("f3-non-megamorphic", !ApplyBootstrap.isMegamorphicForTests(site));
  }

  // --------------------------------------- polymorphic undersaturation + chain

  private static void polymorphicUndersaturationAndChain() throws Throwable {
    Info funA = funInfo("aprefcap-poly-a", 0, 2, 2);
    Info funB = funInfo("aprefcap-poly-b", 0, 2, 2);
    Info staleNext = funInfo("aprefcap-stale", 0, 1, 1);
    CallSite site = refSite("aprefcap-poly");
    MethodHandle inv = site.dynamicInvoker();

    // Shape A (saturated R1, arityLeft 1) installs the first PIC entry.
    for (int i = 0; i < 4; i++) {
      Object capture = new Object();
      Object arg = new Object();
      Fiber fb = fiber();
      prime(fb, staleNext);
      int sb = invokeRef(inv, fb, new Pap.R1(funA, capture, 1), arg);
      Fiber fc = fiber();
      prime(fc, staleNext);
      int sc = Apply.apply1R(fc, new Pap.R1(funA, capture, 1), arg);
      expectSaturatedTwin("poly-a i=" + i, sb, sc, fb, fc, funA, capture, arg);
    }

    // Shape B (C0, arityLeft 2) undersaturates through the same site: the
    // second PIC shape, still non-megamorphic, combined PAP in r[0].
    Object first = new Object();
    Fiber fb = fiber();
    prime(fb, staleNext);
    int sb = invokeRef(inv, fb, new Pap.C0(funB, 2), first);
    Fiber fc = fiber();
    prime(fc, staleNext);
    int sc = Apply.apply1R(fc, new Pap.C0(funB, 2), first);
    require("poly-under status", sb == sc && sb == Abi.RETURN);
    require("poly-under non-megamorphic", !ApplyBootstrap.isMegamorphicForTests(site));
    require("poly-under stack",
        fb.stackDepthWords() == 0 && fb.stackDepthRefs() == 0
            && fc.stackDepthWords() == 0 && fc.stackDepthRefs() == 0);
    require("poly-under combined-type",
        fb.r[0] instanceof Pap && fc.r[0] instanceof Pap);
    Pap siteUnder = (Pap) fb.r[0];
    Pap controlUnder = (Pap) fc.r[0];
    require("poly-under fun", siteUnder.fun == funB && controlUnder.fun == funB);
    require("poly-under arity", siteUnder.arityLeft == 1 && controlUnder.arityLeft == 1);
    require("poly-under capture",
        siteUnder.refCount() == 1 && controlUnder.refCount() == 1
            && siteUnder.refAt(0) == first && controlUnder.refAt(0) == first);

    // Chained second apply on each combined PAP saturates identically.
    // (This third shape may settle the site megamorphic; the captures must
    // still match the control exactly either way.)
    Object second = new Object();
    Fiber fb2 = fiber();
    prime(fb2, staleNext);
    int sb2 = invokeRef(inv, fb2, siteUnder, second);
    Fiber fc2 = fiber();
    prime(fc2, staleNext);
    int sc2 = Apply.apply1R(fc2, controlUnder, second);
    expectSaturatedTwin("poly-chain", sb2, sc2, fb2, fc2, funB, first, second);
  }

  // ---------------------------------------------------------- F4 malformed

  private static void malformedRefusals() throws Throwable {
    Info staleNext = funInfo("aprefcap-stale", 0, 1, 1);

    // Captured lanes exceed the declared lanes (2 captured > 1 declared).
    Info funBad = funInfo("aprefcap-bad", 0, 1, 1);
    String badText = "apply to malformed PAP: function aprefcap-bad declares"
        + " 0 word + 1 ref lanes, PAP captured 0 word + 2 ref with arityLeft 1";
    Object capA = new Object();
    Object capB = new Object();
    Object arg = new Object();
    expectMalformedTwin("bad-captured",
        () -> new Pap.R2(funBad, capA, capB, 1),
        () -> new Pap.R2(funBad, capA, capB, 1), badText, arg, staleNext);

    // Remaining lanes exceed arityLeft (2 declared, 0 captured, arityLeft 1).
    Info funBad2 = funInfo("aprefcap-bad2", 0, 2, 2);
    String bad2Text = "apply to malformed PAP: function aprefcap-bad2 declares"
        + " 0 word + 2 ref lanes, PAP captured 0 word + 0 ref with arityLeft 1";
    expectMalformedTwin("bad-remaining",
        () -> new Pap.C0(funBad2, 1),
        () -> new Pap.C0(funBad2, 1), bad2Text, arg, staleNext);
  }

  private interface PapMaker {
    Pap make();
  }

  /**
   * One malformed shape on a fresh Ref site and on the control: exact fault
   * text on both, stale registers and stack untouched, a second fresh
   * instance refusing identically (never cached), then a valid apply on
   * the same site succeeding with exact captures.
   */
  private static void expectMalformedTwin(
      String tag, PapMaker sitePap, PapMaker controlPap, String exactFault, Object arg,
      Info staleNext) throws Throwable {
    CallSite site = refSite("aprefcap-" + tag);
    MethodHandle inv = site.dynamicInvoker();
    for (int attempt = 0; attempt < 2; attempt++) {
      Fiber fb = fiber();
      prime(fb, staleNext);
      int sb = invokeRef(inv, fb, sitePap.make(), arg);
      Fiber fc = fiber();
      prime(fc, staleNext);
      int sc = Apply.apply1R(fc, controlPap.make(), arg);
      String at = tag + " attempt=" + attempt;
      require(at + " status", sb == Abi.FAULT && sc == Abi.FAULT);
      require(at + " exact-fault-site", exactFault.equals(fb.faultMessage()));
      require(at + " exact-fault-control", exactFault.equals(fc.faultMessage()));
      // No partial install: primed stale lanes survive on both fibers.
      require(at + " stale-next", fb.next == staleNext && fc.next == staleNext);
      require(at + " stale-refs", fb.r[0] == STALE && fb.r[1] == STALE
          && fc.r[0] == STALE && fc.r[1] == STALE);
      require(at + " stale-word", fb.w[0] == STALE_WORD && fc.w[0] == STALE_WORD);
      require(at + " stack-leak",
          fb.stackDepthWords() == 0 && fb.stackDepthRefs() == 0
              && fc.stackDepthWords() == 0 && fc.stackDepthRefs() == 0);
    }
    // The same site is not poisoned: a valid saturated apply still enters
    // with its exact argument (funBad2's twin C0/arityLeft 1 is malformed,
    // so the valid leg uses a fresh 0w+1r Info of its own).
    Info funOk = funInfo("aprefcap-ok-" + tag, 0, 1, 1);
    Fiber fb = fiber();
    prime(fb, staleNext);
    int sb = invokeRef(inv, fb, new Pap.C0(funOk, 1), arg);
    Fiber fc = fiber();
    prime(fc, staleNext);
    int sc = Apply.apply1R(fc, new Pap.C0(funOk, 1), arg);
    require(tag + " valid-after status", sb == sc && sb == Abi.CONTINUE);
    require(tag + " valid-after next", fb.next == funOk && fc.next == funOk);
    require(tag + " valid-after arg", fb.r[0] == arg && fc.r[0] == arg);
    require(tag + " valid-after stack",
        fb.stackDepthWords() == 0 && fb.stackDepthRefs() == 0
            && fc.stackDepthWords() == 0 && fc.stackDepthRefs() == 0);
  }
}
