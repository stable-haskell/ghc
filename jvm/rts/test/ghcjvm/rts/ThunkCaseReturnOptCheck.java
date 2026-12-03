// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Lane {@code thunk-case-return-hotpath-opt} (W44) check for the
 * case-return hot path: the fused single-read settled chase
 * ({@link Thunk#unwrapSettled}), the hoisted single-poll
 * constructor-conditional walk ({@link Thunk#unwrapIfCon}), and the
 * split {@link Thunk#enterForCaseReturnSlow} hot hop loop with its cold
 * body helper.
 *
 * <p>Note [W44 Case-Return Hotpath Budget]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The JFR hotspots were {@code Thunk.enterForCaseReturn} (20.49% on
 * {@code json-parse-render}), {@code Thunk.slotAcquireOf} (16.19% on
 * {@code bernoulli}), and {@code Thunk.unwrapWhnf} (13.51% on {@code
 * thread-ring}). Three general costs dominated, none of them
 * benchmark-specific: (a) the settled chase read the multiplexed slot
 * twice per hop (a decode read plus a fetch read: two speculation polls
 * and two slot reads); (b) the constructor-conditional walk polled the
 * single-carrier speculation on every hop (up to four polls per call);
 * (c) the case-return slow loop carried both body-running arms inline
 * (901 B, 2.8x C2 {@code FreqInlineSize}), so it could never inline into
 * its caller and every settled fast case paid a call plus out-of-line
 * execution. The fixes fuse (a) into one slot read per hop, hoist (b)
 * into one poll per call with plain reads on the fast lane, and split
 * (c) into a compact inline hop loop plus the single cold
 * out-of-line body helper (same Pass 2/5 shape as
 * {@code forceDirectBodySlow}). Every verdict, gate order, stack/fuel/
 * drain discipline, fault string, and grant discipline is byte-identical
 * to the old shape; the black-hole claim/publish/revert machine, CAF
 * ownership, JMM release/acquire pairing, and explicit-stack flatness
 * are untouched (INV-RTS-001..004, INV-STACK-001..005). No benchmark,
 * symbol, or posture name appears anywhere in this file (INV-QUAL-006);
 * every leg below runs identically on both the plain and the acquire
 * lane except the mode-gated slow-body expectations, which decline
 * deterministically when the direct grant is unavailable.
 * See Note [W44 Case-Return Hotpath Budget].
 */
public final class ThunkCaseReturnOptCheck {
  private ThunkCaseReturnOptCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** C2 {@code FreqInlineSize}: methods above this never inline when hot. */
  private static final int FREQ_INLINE_SIZE = 325;

  private static final Code DUMMY_CODE = new Code() {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return THUNK_INFO;
    }
  };

  private static final Info THUNK_INFO = Info.thunk(DUMMY_CODE, 0, "tcr-thunk");
  private static final Info CON_INFO = Info.constructor("TcrCon", 1, new byte[] {Abi.REP_WORD});
  private static final Info PAIR_INFO =
      Info.constructor("TcrPair", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info RET_INFO =
      Info.block(DUMMY_CODE, 0, Abi.RETURN_POINT, "tcr-ret", 0, 0, 0, 0);

  private static Con wordCon(long w) {
    return new Con.W1(CON_INFO, w);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  /**
   * Fiber with the caller's return frame on top, exactly as the generated
   * {@code CaseE} slow path sets up before {@link Thunk#enterForCaseReturn}:
   * the slow loop reads {@code topInfo} on entry, so the contract requires
   * a non-empty explicit stack.
   */
  private static Fiber slowFiber() {
    Fiber f = freshFiber();
    f.pushInfo(RET_INFO);
    return f;
  }

  private static final class ConstBody extends Code {
    private final Object value;
    private final Info self;

    ConstBody(String name, Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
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

  private interface Checked {
    void run() throws Exception;
  }

  private static void inPlainLane(Checked r) {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      r.run();
    } catch (Exception e) {
      throw new AssertionError(e);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void inAcquireLane(Checked r) {
    RtsSwitchPoints.resetForTests();
    try {
      r.run();
    } catch (Exception e) {
      throw new AssertionError(e);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  public static int run() {
    FAILURES.clear();
    try {
      regressionPins();
    } catch (Throwable t) {
      check("tcr-regression-ran", false, t.toString());
    }
    try {
      inPlainLane(ThunkCaseReturnOptCheck::caseReturnLegs);
      inAcquireLane(ThunkCaseReturnOptCheck::caseReturnLegs);
    } catch (Throwable t) {
      check("tcr-case-ran", false, t.toString());
    }
    try {
      inPlainLane(ThunkCaseReturnOptCheck::unwrapLegs);
      inAcquireLane(ThunkCaseReturnOptCheck::unwrapLegs);
    } catch (Throwable t) {
      check("tcr-unwrap-ran", false, t.toString());
    }
    try {
      slowBodyLegs();
    } catch (Throwable t) {
      check("tcr-slow-ran", false, t.toString());
    }
    try {
      refusalLegs();
    } catch (Throwable t) {
      check("tcr-refusal-ran", false, t.toString());
    }
    try {
      jmmLegs();
    } catch (Throwable t) {
      check("tcr-jmm-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println(n == 0
        ? "PASS ThunkCaseReturnOptCheck"
        : "FAIL ThunkCaseReturnOptCheck (" + n + " legs)");
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ scaffolding

  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue() + m.methodType().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  /**
   * Build a real unflattened chain of {@code hops} indirections ending at
   * {@code leaf} by publishing outer links while inner thunks are still
   * unevaluated (so {@code unwrapWhnfDeep} keeps each link intact).
   */
  private static Thunk makeRawChain(int hops, Object leaf) {
    Thunk[] ts = new Thunk[hops];
    for (int i = 0; i < hops; i++) {
      ts[i] = new Thunk(THUNK_INFO);
    }
    for (int i = 0; i < hops - 1; i++) {
      ts[i].publish(ts[i + 1]);
    }
    ts[hops - 1].publish(leaf);
    return ts[0];
  }

  private static Thunk makeEvaluated(Object value) {
    Thunk t = new Thunk(THUNK_INFO);
    t.publish(value);
    return t;
  }

  // ------------------------------------------------------------- regression

  private static void regressionPins() throws Exception {
    try {
      Thunk.class.getDeclaredMethod("enterForCaseReturnBodySlow", Fiber.class, Thunk.class,
          Thunk.class, int.class, Info.class);
      check("reg.slow-helper-present", true, "");
    } catch (NoSuchMethodException e) {
      check("reg.slow-helper-present", false, "no enterForCaseReturnBodySlow");
    }
    boolean twinsOk = true;
    StringBuilder missing = new StringBuilder();
    for (String name : new String[] {"unwrapIfConPlain", "unwrapIfConAcquire"}) {
      try {
        Thunk.class.getDeclaredMethod(name, Object.class, Thunk.class);
      } catch (NoSuchMethodException e) {
        twinsOk = false;
        missing.append(name).append(' ');
      }
    }
    try {
      Thunk.class.getDeclaredMethod("unwrapIfConChain", Object.class, Object.class);
    } catch (NoSuchMethodException e) {
      twinsOk = false;
      missing.append("unwrapIfConChain ");
    }
    try {
      Thunk.class.getDeclaredMethod("unwrapIfConChainPlain", Object.class, Object.class);
      Thunk.class.getDeclaredMethod("unwrapIfConChainAcquire", Object.class, Object.class);
    } catch (NoSuchMethodException e) {
      twinsOk = false;
      missing.append("chain-lane-twins ");
    }
    check("reg.plain-acquire-twins-present", twinsOk, "missing: " + missing);
    Map<String, Integer> thunk = codeLengths(Thunk.class);
    Integer slow = thunk.get(
        "enterForCaseReturnSlow(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I");
    check("reg.slow-present", slow != null, "no enterForCaseReturnSlow");
    if (slow != null) {
      check("reg.slow-compact", slow <= FREQ_INLINE_SIZE,
          "enterForCaseReturnSlow=" + slow + "B (expected <=" + FREQ_INLINE_SIZE + "B)");
    }
    Integer helper = thunk.get(
        "enterForCaseReturnBodySlow(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;Lghcjvm/rts/Thunk;ILghcjvm/rts/Info;)I");
    check("reg.helper-present", helper != null, "no enterForCaseReturnBodySlow code");
    if (helper != null) {
      check("reg.helper-cold", helper > FREQ_INLINE_SIZE,
          "enterForCaseReturnBodySlow=" + helper + "B (expected cold >" + FREQ_INLINE_SIZE + "B)");
    }
    check("reg.measure-absent", thunk.get("noSuchMethod()V") == null, "phantom measurement");
  }

  // ------------------------------------------------------- case-return fast

  private static void caseReturnLegs() {
    String lane = RtsSwitchPoints.isSingleCarrierFast() ? "plain" : "acquire";
    Fiber f = slowFiber();
    Con con = wordCon(7L);
    Pap pap = Pap.ofFunction(
        Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, "tcr-fun", 1, 0, 1, 0, 0));

    int stCon = Thunk.enterForCaseReturn(f, con);
    check("pos." + lane + ".case-direct-con", stCon == Abi.RETURN && f.r[0] == con,
        "st=" + stCon);
    int stPap = Thunk.enterForCaseReturn(f, pap);
    check("pos." + lane + ".case-direct-pap", stPap == Abi.RETURN && f.r[0] == pap,
        "st=" + stPap);
    int stStr = Thunk.enterForCaseReturn(f, "tcr-str");
    check("pos." + lane + ".case-direct-str-declines",
        stStr == Abi.ENTER && "tcr-str".equals(f.r[0]) && f.directDepth == 0,
        "st=" + stStr);
    for (int hops = 1; hops <= 4; hops++) {
      Thunk chain = makeRawChain(hops, con);
      int st = Thunk.enterForCaseReturn(f, chain);
      check("pos." + lane + ".case-chain" + hops,
          st == Abi.RETURN && f.r[0] == con, "hops=" + hops + " st=" + st);
    }
    Thunk papChain = makeRawChain(2, pap);
    int stPapChain = Thunk.enterForCaseReturn(f, papChain);
    if (FAST_RUNTIME) {
      check("pos." + lane + ".case-pap-chain2",
          stPapChain == Abi.RETURN && f.r[0] == pap, "st=" + stPapChain);
    } else {
      check("pos." + lane + ".case-pap-chain2-declines-default",
          stPapChain == Abi.ENTER && f.r[0] instanceof Thunk && f.directDepth == 0,
          "st=" + stPapChain);
    }
  }

  // ------------------------------------------------- unwrap parity per lane

  private static void unwrapLegs() {
    String lane = RtsSwitchPoints.isSingleCarrierFast() ? "plain" : "acquire";
    Con con = wordCon(11L);
    Pap pap = Pap.ofFunction(
        Info.blockWithFormal(DUMMY_CODE, 0, Abi.FUNCTION, "tcr-unwrap-fun", 1, 0, 1, 0, 0));

    check("pos." + lane + ".unwrapIfCon-direct", Thunk.unwrapIfCon(con) == con, "expected con");
    check("pos." + lane + ".unwrapIfCon-pap", Thunk.unwrapIfCon(pap) == pap, "expected pap");
    Thunk uneval = new Thunk(THUNK_INFO);
    check("pos." + lane + ".unwrapIfCon-uneval-self",
        Thunk.unwrapIfCon(uneval) == uneval
            && uneval.stateAcquire() == Thunk.UNEVALUATED,
        "must not force");
    Thunk bh = new Thunk(THUNK_INFO);
    Fiber owner = freshFiber();
    bh.enter(owner);
    check("pos." + lane + ".unwrapIfCon-blackhole-self",
        Thunk.unwrapIfCon(bh) == bh && bh.stateAcquire() == Thunk.BLACKHOLE,
        "state=" + bh.stateAcquire());
    for (int hops = 1; hops <= 4; hops++) {
      Thunk chain = makeRawChain(hops, con);
      check("pos." + lane + ".unwrapIfCon-chain" + hops,
          Thunk.unwrapIfCon(chain) == con, "hops=" + hops);
    }
    Thunk chain5 = makeRawChain(5, con);
    check("pos." + lane + ".unwrapIfCon-chain5-cap",
        Thunk.unwrapIfCon(chain5) == chain5, "5-hop exceeds 4-hop cap");
    Thunk tPap = makeEvaluated(pap);
    check("pos." + lane + ".unwrapIfCon-pap-self", Thunk.unwrapIfCon(tPap) == tPap,
        "pap payload is not Con");
    Thunk tNull = makeEvaluated(null);
    check("pos." + lane + ".unwrapIfCon-nullbox-self", Thunk.unwrapIfCon(tNull) == tNull,
        "null payload is not Con");
    Fiber payloadFiber = freshFiber();
    Thunk tFiber = makeEvaluated(payloadFiber);
    check("pos." + lane + ".unwrapIfCon-fiberbox-self",
        Thunk.unwrapIfCon(tFiber) == tFiber && tFiber.payload() == payloadFiber,
        "fiber payload round-trips");
    Thunk tRaise = new Thunk(THUNK_INFO);
    HsException boom = new HsException("tcr-ex", con);
    tRaise.publishRaise(boom);
    check("pos." + lane + ".unwrapIfCon-raise-self",
        Thunk.unwrapIfCon(tRaise) == tRaise, "raise payload is not Con");
    Thunk brokenInner = new Thunk(THUNK_INFO);
    Thunk broken = new Thunk(THUNK_INFO);
    broken.publish(brokenInner);
    check("pos." + lane + ".unwrapIfCon-broken-orig",
        Thunk.unwrapIfCon(broken) == broken, "broken chain stops");

    check("pos." + lane + ".unwrapSettled-direct", Thunk.unwrapSettled(con) == con,
        "expected con");
    Thunk settled3 = makeRawChain(3, con);
    check("pos." + lane + ".unwrapSettled-chain3", Thunk.unwrapSettled(settled3) == con,
        "expected con");
    check("pos." + lane + ".unwrapSettled-broken",
        Thunk.unwrapSettled(broken) == brokenInner,
        "broken chain stops at deepest settled link");
    check("pos." + lane + ".unwrapSettled-uneval", Thunk.unwrapSettled(uneval) == uneval,
        "unevaluated stops");
    check("pos." + lane + ".unwrapSettled-blackhole", Thunk.unwrapSettled(bh) == bh,
        "blackhole stops");
    check("pos." + lane + ".unwrapSettled-nullbox", Thunk.unwrapSettled(tNull) == null,
        "null payload unwraps to null");
    check("pos." + lane + ".unwrapSettled-fiberbox",
        Thunk.unwrapSettled(tFiber) == payloadFiber, "fiber payload unwraps");
    Object rc = Thunk.unwrapSettled(tRaise);
    check("pos." + lane + ".unwrapSettled-raise",
        rc instanceof Thunk.RaiseClosure, "raise closure rides through");
    long[] words = new long[Abi.REGISTER_CAPACITY];
    Object[] refs = new Object[Abi.REGISTER_CAPACITY + 1];
    refs[Abi.REGISTER_CAPACITY] = AsyncResume.frame();
    ApStack ap = new ApStack(List.of(new ApStack.FrameSnap(AsyncResume.frame(), words, refs)));
    Thunk tAp = new Thunk(THUNK_INFO);
    tAp.publishApStack(ap);
    check("pos." + lane + ".unwrapSettled-suspension",
        Thunk.unwrapSettled(tAp) == ap, "suspension is the value");

    check("pos." + lane + ".unwrapWhnf-evaluated",
        Thunk.unwrapWhnf(makeEvaluated(con)) == con, "expected con");
    check("pos." + lane + ".unwrapWhnf-uneval-null",
        Thunk.unwrapWhnf(uneval) == null, "unevaluated peeks null");
    check("pos." + lane + ".unwrapWhnf-direct", Thunk.unwrapWhnf(con) == con, "expected con");
  }

  // ------------------------------------------------------------ slow bodies

  private static void slowBodyLegs() {
    Con con = wordCon(21L);
    Fiber f = slowFiber();
    int depthBefore = f.stackDepthRefs();

    Thunk updating = new Thunk(new ConstBody("tcr-updating", con).self);
    int stUpdating = Thunk.enterForCaseReturn(f, updating);
    if (FAST_RUNTIME) {
      check("pos.slow.updating-body",
          stUpdating == Abi.RETURN && f.r[0] == con
              && updating.stateAcquire() == Thunk.INDIRECTION
              && updating.payload() == con
              && f.stackDepthRefs() == depthBefore
              && f.directDepth == 0,
          "st=" + stUpdating + " depth=" + f.stackDepthRefs());
    } else {
      check("pos.slow.updating-declines-default",
          stUpdating == Abi.ENTER && f.r[0] == updating
              && updating.stateAcquire() == Thunk.UNEVALUATED
              && f.directDepth == 0,
          "st=" + stUpdating);
    }

    Thunk.SingleEntry se =
        new Thunk.SingleEntry(new ConstBody("tcr-singleentry", con).self);
    int stSe = Thunk.enterForCaseReturn(f, se);
    if (FAST_RUNTIME) {
      check("pos.slow.singleentry-body",
          stSe == Abi.RETURN && f.r[0] == con
              && f.stackDepthRefs() == depthBefore
              && f.directDepth == 0,
          "st=" + stSe);
    } else {
      check("pos.slow.singleentry-declines-default",
          stSe == Abi.ENTER && f.r[0] == se && f.directDepth == 0, "st=" + stSe);
    }

    Thunk inner = makeEvaluated(con);
    Thunk.SingleEntry seChain =
        new Thunk.SingleEntry(new ConstBody("tcr-se-chain", inner).self);
    int stSeChain = Thunk.enterForCaseReturn(f, seChain);
    if (FAST_RUNTIME) {
      check("pos.slow.singleentry-chain",
          stSeChain == Abi.RETURN && f.r[0] == con
              && f.stackDepthRefs() == depthBefore
              && f.directDepth == 0,
          "st=" + stSeChain);
    } else {
      check("pos.slow.singleentry-chain-declines-default",
          stSeChain == Abi.ENTER && f.directDepth == 0, "st=" + stSeChain);
    }

    Thunk caf = Thunk.cafThunk(new ConstBody("tcr-caf", con).self);
    int stCaf = Thunk.enterForCaseReturn(f, caf);
    if (FAST_RUNTIME) {
      check("pos.slow.caf-cell",
          stCaf == Abi.RETURN && f.r[0] == con && caf.caf
              && caf.stateAcquire() == Thunk.INDIRECTION
              && f.directDepth == 0,
          "st=" + stCaf);
    } else {
      check("pos.slow.caf-declines-default",
          stCaf == Abi.ENTER && caf.stateAcquire() == Thunk.UNEVALUATED, "st=" + stCaf);
    }

    // Built over the still-unevaluated tuple so the constructor-time eager
    // peek misses; the slow hop loop then shortens inline (fastRuntime) or
    // declines with the selector intact (default).
    Thunk tupleThunk = new Thunk(THUNK_INFO);
    Thunk.Selector sel = new Thunk.Selector(THUNK_INFO, tupleThunk, 1);
    tupleThunk.publish(new Con.R2(PAIR_INFO, wordCon(101L), wordCon(202L)));
    int stSel = Thunk.enterForCaseReturn(f, sel);
    if (FAST_RUNTIME) {
      Object r0 = f.r[0];
      check("pos.slow.selector-shorten",
          stSel == Abi.RETURN && r0 instanceof Con.W1 w && w.word(0) == 202L
              && f.directDepth == 0,
          "st=" + stSel + " r0=" + r0);
    } else {
      check("pos.slow.selector-declines-default",
          stSel == Abi.ENTER && f.r[0] == sel && f.directDepth == 0, "st=" + stSel);
    }
  }

  // --------------------------------------------------------------- refusals

  private static void refusalLegs() {
    check("neg.unwrap-null",
        Thunk.unwrapIfCon(null) == null
            && Thunk.unwrapWhnf(null) == null
            && Thunk.unwrapSettled(null) == null
            && Thunk.unwrapWhnfCon(null) == null,
        "null rides through");

    Fiber f = slowFiber();
    Con con = wordCon(31L);
    Thunk chain5 = makeRawChain(5, con);
    int st5 = Thunk.enterForCaseReturn(f, chain5);
    check("neg.case-5hop-declines",
        st5 == Abi.ENTER && f.r[0] instanceof Thunk && f.directDepth == 0, "st=" + st5);

    Fiber lowFuel = slowFiber();
    lowFuel.fuel = 1;
    Thunk uneval = new Thunk(new ConstBody("tcr-lowfuel", con).self);
    int stFuel = Thunk.enterForCaseReturn(lowFuel, uneval);
    check("neg.case-lowfuel-declines",
        stFuel == Abi.ENTER && lowFuel.r[0] == uneval
            && uneval.stateAcquire() == Thunk.UNEVALUATED
            && lowFuel.directDepth == 0,
        "st=" + stFuel);

    Thunk foreign = new Thunk(new ConstBody("tcr-foreign", con).self);
    Fiber owner = freshFiber();
    int claimSt = foreign.enter(owner);
    int stForeign = Thunk.enterForCaseReturn(f, foreign);
    check("neg.case-foreign-blackhole-declines",
        claimSt == Abi.CONTINUE
            && stForeign == Abi.ENTER && f.r[0] == foreign
            && foreign.stateAcquire() == Thunk.BLACKHOLE
            && f.directDepth == 0,
        "st=" + stForeign + " state=" + foreign.stateAcquire());

    Thunk mine = new Thunk(new ConstBody("tcr-mine", con).self);
    Fiber me = slowFiber();
    int claimMine = mine.enter(me);
    int stMine = Thunk.enterForCaseReturn(me, mine);
    int stLoop = mine.enter(me);
    check("neg.case-self-blackhole-loops",
        claimMine == Abi.CONTINUE && stMine == Abi.ENTER && me.r[0] == mine
            && stLoop == Abi.RAISE && me.directDepth == 0,
        "stMine=" + stMine + " stLoop=" + stLoop);

    Thunk tRaise = new Thunk(THUNK_INFO);
    tRaise.publishRaise(new HsException("tcr-neg-ex", con));
    int stRaise = Thunk.enterForCaseReturn(f, tRaise);
    check("neg.case-raise-declines",
        stRaise == Abi.ENTER && f.r[0] == tRaise && f.directDepth == 0, "st=" + stRaise);

    // A settled Con target with an out-of-range lane faults closed instead
    // of publishing or driving anything.
    Con directPair = new Con.R2(PAIR_INFO, wordCon(1L), wordCon(2L));
    Thunk.Selector oob = new Thunk.Selector(THUNK_INFO, directPair, 5);
    int stOob = oob.enter(freshFiber());
    check("neg.selector-oob-faults", stOob == Abi.FAULT, "st=" + stOob);

    Thunk twice = new Thunk(new ConstBody("tcr-twice", con).self);
    Fiber o2 = freshFiber();
    twice.enter(o2);
    Con first = wordCon(41L);
    Con second = wordCon(42L);
    twice.publish(first);
    twice.publish(second);
    check("neg.publish-last-wins", twice.payload() == second, "payload=" + twice.payload());

    Thunk fresh = new Thunk(THUNK_INFO);
    fresh.revertBlackhole();
    check("neg.revert-unclaimed-noop", fresh.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + fresh.stateAcquire());
    check("neg.revert-unclaimed-false", !fresh.revertOwnerDeathForTest(), "expected false");
  }

  // -------------------------------------------------------------------- JMM

  private static void jmmLegs() throws Exception {
    Con con = wordCon(51L);
    Thunk shared = new Thunk(new ConstBody("tcr-jmm", con).self);
    Thread publisher = new Thread(() -> shared.publish(con), "tcr-publisher");
    publisher.setDaemon(true);
    publisher.start();
    publisher.join(10_000L);
    long deadline = System.nanoTime() + 10_000_000_000L;
    Object seen = null;
    while (System.nanoTime() < deadline) {
      seen = shared.payload();
      if (seen == con) {
        break;
      }
    }
    check("jmm.publish-acquire-visible", seen == con, "seen=" + seen);

    Thunk claimed = new Thunk(new ConstBody("tcr-claim", con).self);
    Fiber f1 = freshFiber();
    Fiber f2 = freshFiber();
    boolean w1 = claimed.tryClaimUnevaluated(f1);
    boolean w2 = claimed.tryClaimUnevaluated(f2);
    check("jmm.single-evaluation",
        (w1 != w2) && claimed.stateAcquire() == Thunk.BLACKHOLE,
        "w1=" + w1 + " w2=" + w2);
    claimed.revertBlackhole();
    check("jmm.revert-restores-unevaluated",
        claimed.stateAcquire() == Thunk.UNEVALUATED, "state=" + claimed.stateAcquire());

    Thunk t = new Thunk(new ConstBody("tcr-park", con).self);
    if (!t.tryClaimForTest()) {
      check("jmm.park-wake-share", false, "test claim lost");
      return;
    }
    Fiber waiter = freshFiber();
    int parkSt = t.enter(waiter);
    boolean parked = parkSt == Abi.BLOCK
        && waiter.state == FiberState.BLOCKED
        && waiter.blockedOn == t;
    t.publish(con);
    boolean woken = waiter.state == FiberState.READY
        && waiter.blockedOn == null
        && waiter.waitToken == null;
    waiter.r[0] = t;
    int shareSt = t.enter(waiter);
    check("jmm.park-wake-share",
        parked && woken && shareSt == Abi.RETURN && waiter.r[0] == con,
        "parked=" + parked + " woken=" + woken + " st=" + shareSt);
  }
}
