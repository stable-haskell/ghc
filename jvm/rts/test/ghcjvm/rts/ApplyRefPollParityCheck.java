// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;
import java.util.Arrays;

/**
 * F2 pending-poll parity for a bound {@code bootstrapRef} site against the
 * static {@link Apply#apply1R} control.
 *
 * <p>Shape: a warmed saturating dictionary combinator. The callee is a
 * two-reference-argument {@code FUNCTION} with a real {@code $direct}
 * entry; the applied PAP captures a {@link Con} dictionary (holding the
 * method PAP) in reference lane 0, so one further reference argument
 * saturates it. Warming drives both the shared-class specializer and the
 * dictionary-extraction clone past {@link PapSpecializer#HOT_THRESHOLD},
 * and binds the call site through the normal gate-open direct path, so
 * the site reaches its bound entry.
 *
 * <p>Under a pending async request the drain gate is closed. The bound
 * direct arm then installs registers directly ({@code Pap.enterWithRef})
 * while the static path still probes the ungated specializer / extraction
 * clone, whose grant also refuses and falls back to the register tail.
 * This check pins the observable equivalence of the two routes: same
 * status, same {@code f.next}, same full register image (roots), same
 * fuel debit, same explicit-stack depth, the callee body never runs, and
 * the pending request is not consumed. A deferred-async arm repeats the
 * same comparison through the second gate-closing poll source. After the
 * pending request is cleared, freshly built PAPs with new dictionary and
 * argument sentinels must deliver those new captures (never the warmed
 * ones) identically on both routes. A foreign-dictionary PAP under
 * pending async is the negative arm: the extraction guard misses, both
 * routes register-install the foreign capture, and the request survives.
 *
 * <p>All legs are behavioral, through the production {@link Fiber},
 * {@link Pap}, {@link Apply}, {@link ApplyBootstrap} and specializer
 * surfaces only. Run under both JVMs and both fast-runtime modes.
 */
public final class ApplyRefPollParityCheck {
  private ApplyRefPollParityCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("ApplyRefPollParityCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  // ------------------------------------------------------------ scaffolding

  /** Combinator callee {@code comb(dict, arg)} with a real $direct entry. */
  public static final class CombCode extends Code {
    static Object seenFirst;
    static Object seenSecond;
    static int calls;

    static void reset() {
      seenFirst = null;
      seenSecond = null;
      calls = 0;
    }

    public int b30$direct(Fiber f, Object first, Object second) {
      seenFirst = first;
      seenSecond = second;
      calls++;
      return Abi.RETURN;
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      if (label == 30) {
        return b30$direct(f, r0, r1);
      }
      return super.runDirectR2(label, f, r0, r1);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Dictionary method {@code step(x)} carried inside the dictionary. */
  public static final class StepCode extends Code {
    public int b31$direct(Fiber f, Object x) {
      f.r[0] = x;
      return Abi.RETURN;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  private static final CombCode COMB = new CombCode();

  private static Info funInfo(String name, Code code, int label, int words, int refs, int formal) {
    return Info.blockWithFormal(code, label, Abi.FUNCTION, name, words, refs, formal, 0, 0);
  }

  private static Fiber fiber(long fuel) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
    f.fuel = fuel;
    return f;
  }

  private static AsyncReq req(String source) {
    return new AsyncReq(0L, new HsException(HsException.USER, source), source, null);
  }

  private static final long FUEL0 = 1000L;
  private static final Object TAIL = new Object();

  /** Seed every lane so tail-clearing divergence is observable. */
  private static void seed(Fiber f) {
    Arrays.fill(f.w, 0x5EEDL);
    Arrays.fill(f.r, TAIL);
    f.next = null;
  }

  private static void checkParity(
      String tag, Fiber siteF, Fiber statF, int stSite, int stStat, long fuel0) {
    check(tag + "-status", stSite == stStat);
    check(tag + "-next", siteF.next == statF.next);
    check(tag + "-fuel", siteF.fuel == statF.fuel && fuel0 - siteF.fuel >= 0
        && fuel0 - siteF.fuel <= 1);
    check(tag + "-stack-depth", siteF.rsp == statF.rsp);
    check(tag + "-roots-word", Arrays.equals(siteF.w, statF.w));
    check(tag + "-roots-ref", Arrays.equals(siteF.r, statF.r));
  }

  /** The saturated register image: r0 = capture, r1 = new argument. */
  private static void checkRegisterImage(String tag, Fiber f, Info fun, Object cap0, Object arg1) {
    check(tag + "-next-fun", f.next == fun);
    check(tag + "-r0", f.r[0] == cap0);
    check(tag + "-r1", f.r[1] == arg1);
  }

  // ------------------------------------------------------------ shared shape

  private static Info combFun;
  private static Info methodFun;
  private static Info dictInfo;
  private static Pap methodPap;
  private static Con dictWarm;
  private static Object markerWarm;
  private static MethodHandle siteInv;

  private static Con dict() {
    return new Con.R1(dictInfo, Pap.ofFunction(methodFun));
  }

  /** A fresh saturating PAP capturing {@code d} (arityLeft 1, cw 0, cr 1). */
  private static Pap freshUnder(Con d) {
    return (Pap) Pap.ofFunction(combFun).applyRef(d);
  }

  private static boolean hotOk(int st) {
    return st == CombinatorSpecializer.MISS
        || st == PapSpecializer.MISS
        || st == Abi.RETURN
        || st == Abi.CONTINUE;
  }

  /** The entered callee must observe exactly the captures of this call. */
  private static void checkEntered(String tag, Fiber f, int st, Object cap0, Object arg1) {
    if (CombCode.calls == 1) {
      check(tag + "-direct-status", st == Abi.RETURN);
      check(tag + "-direct-captures", CombCode.seenFirst == cap0 && CombCode.seenSecond == arg1);
    } else {
      check(tag + "-direct-absent", CombCode.calls == 0);
      check(tag + "-register-status", st == Abi.CONTINUE || st == Abi.YIELD);
      checkRegisterImage(tag, f, combFun, cap0, arg1);
    }
  }

  // ------------------------------------------------------------ legs

  /** Warm specializer + extraction clone, then bind the site gate-open. */
  private static void warm() throws Throwable {
    PapSpecializer.resetForTests();
    CombinatorSpecializer.resetForTests();
    RtsSwitchPoints.resetForTests();

    combFun = funInfo("pollref95-comb", COMB, 30, 0, 2, 2);
    methodFun = funInfo("pollref95-method", new StepCode(), 31, 0, 1, 1);
    dictInfo = Info.constructor("PollRef95Dict", 1, new byte[] {Abi.REP_REF});
    methodPap = Pap.ofFunction(methodFun);
    dictWarm = new Con.R1(dictInfo, methodPap);
    markerWarm = new Object();
    Pap under = freshUnder(dictWarm);
    check("pos-warm-shape", under.arityLeft == 1 && under.fun == combFun
        && PapSpecializer.countFor(combFun, 0, 1, dictWarm) == 0);

    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      int stExt = CombinatorSpecializer.tryExtractRef(fiber(Abi.DEFAULT_FUEL), under, markerWarm);
      int stSpec = PapSpecializer.tryEnterRef(fiber(Abi.DEFAULT_FUEL), under, markerWarm);
      if (!hotOk(stExt) || !hotOk(stSpec)) {
        throw new AssertionError("pollref95 warm i=" + i + " ext=" + stExt + " spec=" + stSpec);
      }
    }
    check("pos-warm-specialized", PapSpecializer.isSpecialized(combFun, 0, 1));
    check("pos-warm-extract-clone",
        CombinatorSpecializer.hiddenClassFor(
                CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun)
            != null);
    check("pos-warm-comb-direct-entry", combFun.directEntry() != null);

    // Normal direct path: bind and stabilize the bootstrapRef site.
    MethodType type = MethodType.methodType(int.class, Fiber.class, Object.class, Object.class);
    java.lang.invoke.CallSite site =
        ApplyBootstrap.bootstrapRef(java.lang.invoke.MethodHandles.lookup(), "pollref95", type);
    siteInv = site.dynamicInvoker();
    for (int i = 0; i < 40; i++) {
      CombCode.reset();
      Fiber f = fiber(Abi.DEFAULT_FUEL);
      seed(f);
      int st = (int) siteInv.invokeExact(f, (Object) freshUnder(dictWarm), markerWarm);
      checkEntered("pos-site-warm-" + i, f, st, dictWarm, markerWarm);
    }
    check("pos-site-bound-not-megamorphic", !ApplyBootstrap.isMegamorphicForTests(site));
    CombCode.reset();
  }

  /** Regression: queued pending async closes the gate on both routes. */
  private static void pendingQueuedLeg() throws Throwable {
    Fiber siteF = fiber(FUEL0);
    Fiber statF = fiber(FUEL0);
    seed(siteF);
    seed(statF);
    AsyncReq siteReq = req("pollref95-queued-site");
    AsyncReq statReq = req("pollref95-queued-static");
    siteF.enqueueAsync(siteReq);
    statF.enqueueAsync(statReq);
    check("reg-queued-pending-armed", siteF.hasPendingAsync() && statF.hasPendingAsync()
        && siteF.pendingAsyncCount() == 1 && statF.pendingAsyncCount() == 1);
    check("reg-queued-gate-closed", !Apply.drainGateOpen(siteF) && !Apply.drainGateOpen(statF));

    CombCode.reset();
    int stSite = (int) siteInv.invokeExact(siteF, (Object) freshUnder(dictWarm), markerWarm);
    int stStat = Apply.apply1R(statF, freshUnder(dictWarm), markerWarm);

    check("reg-queued-callee-not-run", CombCode.calls == 0);
    check("reg-queued-both-register", stSite == Abi.CONTINUE || stSite == Abi.YIELD);
    checkParity("reg-queued", siteF, statF, stSite, stStat, FUEL0);
    checkRegisterImage("reg-queued-site", siteF, combFun, dictWarm, markerWarm);
    checkRegisterImage("reg-queued-static", statF, combFun, dictWarm, markerWarm);

    // Negative: neither apply consumed its pending request.
    check("neg-queued-still-pending", siteF.hasPendingAsync() && statF.hasPendingAsync());
    check("neg-queued-site-req-intact", siteF.pollAsync() == siteReq);
    check("neg-queued-static-req-intact", statF.pollAsync() == statReq);
    check("pos-queued-cleared", !siteF.hasPendingAsync() && !statF.hasPendingAsync()
        && Apply.drainGateOpen(siteF) && Apply.drainGateOpen(statF));
  }

  /** Regression, second poll source: a deferred async closes the gate. */
  private static void pendingDeferredLeg() throws Throwable {
    Fiber siteF = fiber(FUEL0);
    Fiber statF = fiber(FUEL0);
    seed(siteF);
    seed(statF);
    AsyncReq siteReq = req("pollref95-deferred-site");
    AsyncReq statReq = req("pollref95-deferred-static");
    siteF.deferredAsync = siteReq;
    statF.deferredAsync = statReq;
    check("reg-deferred-gate-closed", !Apply.drainGateOpen(siteF) && !Apply.drainGateOpen(statF));

    CombCode.reset();
    int stSite = (int) siteInv.invokeExact(siteF, (Object) freshUnder(dictWarm), markerWarm);
    int stStat = Apply.apply1R(statF, freshUnder(dictWarm), markerWarm);

    check("reg-deferred-callee-not-run", CombCode.calls == 0);
    checkParity("reg-deferred", siteF, statF, stSite, stStat, FUEL0);
    checkRegisterImage("reg-deferred-site", siteF, combFun, dictWarm, markerWarm);
    checkRegisterImage("reg-deferred-static", statF, combFun, dictWarm, markerWarm);
    check("neg-deferred-still-deferred", siteF.deferredAsync == siteReq
        && statF.deferredAsync == statReq);

    siteF.deferredAsync = null;
    statF.deferredAsync = null;
    check("pos-deferred-cleared", Apply.drainGateOpen(siteF) && Apply.drainGateOpen(statF));
  }

  /** Negative: a foreign dictionary misses the extraction guard under pending. */
  private static void foreignDictPendingLeg() throws Throwable {
    Info otherInfo = Info.constructor("PollRef95DictOther", 1, new byte[] {Abi.REP_REF});
    Con foreign = new Con.R1(otherInfo, methodPap);
    Object marker = new Object();

    Fiber siteF = fiber(FUEL0);
    Fiber statF = fiber(FUEL0);
    seed(siteF);
    seed(statF);
    AsyncReq siteReq = req("pollref95-foreign-site");
    AsyncReq statReq = req("pollref95-foreign-static");
    siteF.enqueueAsync(siteReq);
    statF.enqueueAsync(statReq);

    CombCode.reset();
    int stSite = (int) siteInv.invokeExact(siteF, (Object) freshUnder(foreign), marker);
    int stStat = Apply.apply1R(statF, freshUnder(foreign), marker);

    check("neg-foreign-callee-not-run", CombCode.calls == 0);
    checkParity("neg-foreign", siteF, statF, stSite, stStat, FUEL0);
    checkRegisterImage("neg-foreign-site", siteF, combFun, foreign, marker);
    checkRegisterImage("neg-foreign-static", statF, combFun, foreign, marker);
    check("neg-foreign-still-pending", siteF.pollAsync() == siteReq
        && statF.pollAsync() == statReq);
  }

  /** Positive: after clear, fresh PAP captures reach the callee on both routes. */
  private static void afterClearFreshLeg() throws Throwable {
    Con fresh = dict();
    Object freshMarker = new Object();
    check("pos-fresh-distinct", fresh != dictWarm && freshMarker != markerWarm);

    Fiber siteF = fiber(FUEL0);
    Fiber statF = fiber(FUEL0);
    seed(siteF);
    seed(statF);
    check("pos-clear-gate-open", !siteF.hasPendingAsync() && !statF.hasPendingAsync()
        && Apply.drainGateOpen(siteF) && Apply.drainGateOpen(statF));

    CombCode.reset();
    int stSite = (int) siteInv.invokeExact(siteF, (Object) freshUnder(fresh), freshMarker);
    boolean siteDirect = CombCode.calls == 1;
    Object siteFirst = CombCode.seenFirst;
    Object siteSecond = CombCode.seenSecond;
    int siteCalls = CombCode.calls;

    CombCode.reset();
    int stStat = Apply.apply1R(statF, freshUnder(fresh), freshMarker);
    boolean statDirect = CombCode.calls == 1;

    checkParity("pos-clear", siteF, statF, stSite, stStat, FUEL0);
    check("pos-clear-same-channel", siteDirect == statDirect);
    if (siteDirect) {
      check("pos-clear-site-fresh-captures", siteCalls == 1
          && siteFirst == fresh && siteSecond == freshMarker);
      check("pos-clear-static-fresh-captures", CombCode.calls == 1
          && CombCode.seenFirst == fresh && CombCode.seenSecond == freshMarker);
      check("pos-clear-no-stale-captures", siteFirst != dictWarm && siteSecond != markerWarm
          && CombCode.seenFirst != dictWarm && CombCode.seenSecond != markerWarm);
    } else {
      checkRegisterImage("pos-clear-site", siteF, combFun, fresh, freshMarker);
      checkRegisterImage("pos-clear-static", statF, combFun, fresh, freshMarker);
    }
  }

  public static void main(String[] args) throws Throwable {
    warm();
    pendingQueuedLeg();
    pendingDeferredLeg();
    foreignDictPendingLeg();
    afterClearFreshLeg();
    System.out.println("apply-ref-poll-parity PASS " + checks);
  }
}
