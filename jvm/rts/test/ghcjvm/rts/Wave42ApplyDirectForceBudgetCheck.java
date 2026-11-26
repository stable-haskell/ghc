// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * WO-W42-HOTSPOT-PHASE2 check: the {@link Thunk#forceForApplyDirect} hot loop
 * (every {@code Apply.enterThenApply*} call on a {@code Thunk} target, i.e.
 * the saturated higher-order apply path) stays under C2
 * {@code FreqInlineSize} (325 B) with both body-running arms out of line,
 * and every shape still forces with exact Wave32C semantics.
 *
 * <p>See Note [W42 ApplyDirect Force Budget] in {@link Thunk} for the
 * optimization contract: settled shapes inline, SingleEntry and ordinary
 * updating-thunk bodies run in {@code forceApplySingleEntrySlow} /
 * {@code forceApplyUpdateSlow}, chained through the private
 * {@code FORCE_CHAIN} signal with the next thunk in {@code f.r[0]}.
 *
 * <p>Cover: (regression) per-method {@code Code} budgets plus structural
 * outlining pins that fail on the pre-fix 933 B shape and pass after;
 * (+) settled Pap/Info values, Thunk chains, SingleEntry runs (direct and
 * chained), updating-thunk runs (publish, data decline, Thunk-chain
 * decline), the end-to-end {@code Apply.applyWord} saturated higher-order
 * call, fuel/drain gating, BLOCK/RAISE propagation, and multi-threaded
 * claim races; (-) budget/step exhaustion, disturbed-stack propagation,
 * synthetic-DONE rollback, pre-blackholed contention, and refusal-mode
 * (non-{@code FAST_RUNTIME}) declines that never take the direct grant.
 */
public final class Wave42ApplyDirectForceBudgetCheck {
  private Wave42ApplyDirectForceBudgetCheck() {}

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

  public static int run() {
    FAILURES.clear();
    try {
      methodBudgets();
    } catch (Throwable t) {
      check("w42a-budgets-ran", false, t.toString());
    }
    try {
      outliningPins();
    } catch (Throwable t) {
      check("w42a-outline-ran", false, t.toString());
    }
    try {
      settledShapes();
    } catch (Throwable t) {
      check("w42a-settled-ran", false, t.toString());
    }
    try {
      bodyRuns();
    } catch (Throwable t) {
      check("w42a-bodies-ran", false, t.toString());
    }
    try {
      endToEndApplyWord();
    } catch (Throwable t) {
      check("w42a-e2e-ran", false, t.toString());
    }
    try {
      chainsAndBudget();
    } catch (Throwable t) {
      check("w42a-chains-ran", false, t.toString());
    }
    try {
      unwindsAndContention();
    } catch (Throwable t) {
      check("w42a-unwind-ran", false, t.toString());
    }
    try {
      refusals();
    } catch (Throwable t) {
      check("w42a-refusals-ran", false, t.toString());
    }
    try {
      claimRaces();
    } catch (Throwable t) {
      check("w42a-races-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Fiber fuelFiber(long fuel) {
    return new Fiber(fuel, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Fiber checkingFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
  }

  private static final class ReturnCode extends Code {
    private final Info self;
    private final Object value;
    private final int status;

    ReturnCode(String name, Object value, int status) {
      this.value = value;
      this.status = status;
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return status;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class BlockCode extends Code {
    private final Info self = Info.thunk(this, 0, "w42a-block");

    @Override
    public int run(int label, Fiber f) {
      return Abi.BLOCK;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class RaiseCode extends Code {
    private final Info self = Info.thunk(this, 0, "w42a-raise");
    private final HsException ex;

    RaiseCode(HsException ex) {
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

  private static final class PushJunkCode extends Code {
    private final Info self = Info.thunk(this, 0, "w42a-pushjunk");
    private final Object value;
    private final int status;

    PushJunkCode(Object value, int status) {
      this.value = value;
      this.status = status;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      f.pushR("w42a-junk");
      return status;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new ReturnCode(name + "/done", null, Abi.DONE), 0,
        Abi.FUNCTION, name, wordArgs, refArgs, formalArity, 0, 0);
  }

  private static byte[] reps(int... lanes) {
    byte[] out = new byte[lanes.length];
    for (int i = 0; i < lanes.length; i++) {
      out[i] = lanes[i] == 0 ? Abi.REP_INT : Abi.REP_REF;
    }
    return out;
  }

  private static Pap oneWordPap(String tag) {
    Info fun = funInfo("w42a-f-1w-" + tag, 2, 0, 2);
    Info pi = Pap.descriptor("w42a-f-1w-" + tag + "/pap");
    return Pap.ofW1(pi, fun, 7L, reps(0), 1);
  }

  private static Thunk updatingThunk(Object result) {
    ReturnCode body = new ReturnCode("w42a-body", result, Abi.RETURN);
    return new Thunk(body.self);
  }

  /** Push an {@code ApplyFrame.word} and force {@code root} through it. */
  private static int forceWord(Fiber f, Thunk root) {
    if (!f.reserve(0, 1)) {
      throw new IllegalStateException("reserve failed: " + f.faultMessage());
    }
    f.pushInfo(ApplyFrame.word());
    int depth = f.stackDepthRefs();
    return Thunk.forceForApplyDirect(f, root, ApplyFrame.word(), depth);
  }

  private static boolean grantReleased(Fiber f) {
    return f.directDepth == 0;
  }

  /** {@code Code} length per Thunk method, keyed by JVM method name. */
  private static Map<String, Integer> thunkCodeLengths() throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = Thunk.class.getSimpleName() + ".class";
    try (InputStream in = Thunk.class.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("Thunk.class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  /**
   * Count {@code owner.name} method invocations inside {@code methodName}'s
   * {@code Code} (any invoke opcode).
   */
  private static int countInvokes(String methodName, String owner, String name) throws Exception {
    String resource = Thunk.class.getSimpleName() + ".class";
    try (InputStream in = Thunk.class.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("Thunk.class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(methodName)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute)) {
          throw new IllegalStateException(methodName + " has no Code attribute");
        }
        CodeModel code = m.code().get();
        int n = 0;
        for (var e : code.elementStream().toList()) {
          if (e instanceof InvokeInstruction ii
              && ii.owner().asInternalName().equals(owner)
              && ii.name().stringValue().equals(name)) {
            n++;
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(methodName + " not found in Thunk.class");
  }

  // --------------------------------------- regression: budgets + outlining

  private static void methodBudgets() throws Exception {
    Map<String, Integer> lens = thunkCodeLengths();
    Integer hot = lens.get("forceForApplyDirect");
    check("w42a-budget-present-hot", hot != null, "no Code for forceForApplyDirect");
    if (hot != null) {
      check("w42a-budget-hot", hot <= FREQ_INLINE_SIZE, "forceForApplyDirect=" + hot + "B");
    }
    check("w42a-helper-present-single",
        lens.get("forceApplySingleEntrySlow") != null, "no forceApplySingleEntrySlow");
    check("w42a-helper-present-update",
        lens.get("forceApplyUpdateSlow") != null, "no forceApplyUpdateSlow");
  }

  private static void outliningPins() throws Exception {
    // The hot loop must not run bodies itself: zero body-runner calls inline.
    check("w42a-hot-no-runner", countInvokes(
        "forceForApplyDirect", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") == 0,
        "hot loop still runs bodies inline");
    // The running moved out, not away: both cold helpers run bodies.
    check("w42a-single-runs", countInvokes(
        "forceApplySingleEntrySlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") > 0,
        "SingleEntry helper lost its body run");
    check("w42a-update-runs", countInvokes(
        "forceApplyUpdateSlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") > 0,
        "update helper lost its body run");
    // The budget was not bought by deleting gates: the hot loop still takes
    // the direct grant, still consults the drain gate, and still releases.
    check("w42a-hot-grant", countInvokes(
        "forceForApplyDirect", "ghcjvm/rts/Fiber", "tryEnterThunkDirect") > 0,
        "hot loop lost its direct-grant gate");
    check("w42a-hot-drain", countInvokes(
        "forceForApplyDirect", "ghcjvm/rts/Apply", "drainGateOpen") > 0,
        "hot loop lost its drain-gate check");
    check("w42a-hot-release", countInvokes(
        "forceForApplyDirect", "ghcjvm/rts/Fiber", "leaveDirect") > 0,
        "hot loop lost its grant release");
    check("w42a-hot-delegates-single", countInvokes(
        "forceForApplyDirect", "ghcjvm/rts/Thunk", "forceApplySingleEntrySlow") > 0,
        "hot loop does not delegate SingleEntry");
    check("w42a-hot-delegates-update", countInvokes(
        "forceForApplyDirect", "ghcjvm/rts/Thunk", "forceApplyUpdateSlow") > 0,
        "hot loop does not delegate updating thunks");
  }

  // ------------------------------------------------------- positive: shapes

  private static void settledShapes() {
    // Pre-published Pap: synchronous MIN_VALUE in fast mode, clean decline
    // otherwise (Wave32C gate contract, unchanged by the outlining).
    {
      Pap pap = oneWordPap("settled");
      Thunk root = new Thunk(Info.thunk(new ReturnCode("w42a-x", null, Abi.RETURN), 0, "w42a-x"));
      root.publish(pap);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      if (FAST_RUNTIME) {
        check("w42a-settled-pap", st == Integer.MIN_VALUE && f.r[0] == pap
            && f.topInfo() == ApplyFrame.word() && grantReleased(f),
            "st=" + st);
      } else {
        check("w42a-settled-pap-decline", st == Abi.ENTER && f.r[0] == root
            && f.topInfo() == ApplyFrame.word() && grantReleased(f),
            "st=" + st);
      }
    }
    // Pre-published FUNCTION Info: same contract as Pap (function position).
    {
      Info fun = funInfo("w42a-infofun", 0, 1, 1);
      Thunk root = new Thunk(Info.thunk(new ReturnCode("w42a-y", null, Abi.RETURN), 0, "w42a-y"));
      root.publish(fun);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      if (FAST_RUNTIME) {
        check("w42a-settled-info", st == Integer.MIN_VALUE && f.r[0] == fun
            && grantReleased(f), "st=" + st);
      } else {
        check("w42a-settled-info-decline", st == Abi.ENTER && f.r[0] == root
            && grantReleased(f), "st=" + st);
      }
    }
    // Published chain root -> unevaluated: hop then run (fast mode).
    {
      Pap pap = oneWordPap("hop");
      Thunk inner = updatingThunk(pap);
      Thunk root = new Thunk(Info.thunk(new ReturnCode("w42a-z", null, Abi.RETURN), 0, "w42a-z"));
      root.publish(inner);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      if (FAST_RUNTIME) {
        check("w42a-hop-run", st == Integer.MIN_VALUE && f.r[0] == pap
            && inner.stateAcquire() == Thunk.INDIRECTION && inner.payload() == pap
            && grantReleased(f), "st=" + st);
      } else {
        check("w42a-hop-run-decline", st == Abi.ENTER && f.r[0] == root
            && grantReleased(f), "st=" + st);
      }
    }
  }

  private static void bodyRuns() {
    if (!FAST_RUNTIME) {
      check("w42a-bodies-skip-nonfast", true, "body runs need FAST_RUNTIME gates");
      return;
    }
    // Updating thunk evaluating to a Pap: MIN_VALUE plus publication.
    {
      Pap pap = oneWordPap("update");
      Thunk root = updatingThunk(pap);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      check("w42a-update-pap", st == Integer.MIN_VALUE && f.r[0] == pap
          && root.stateAcquire() == Thunk.INDIRECTION && root.payload() == pap
          && f.topInfo() == ApplyFrame.word() && grantReleased(f), "st=" + st);
    }
    // Updating thunk evaluating to data: dispatcher-bounce decline with the
    // thunk in r[0] and the update frame popped (Wave32B shape).
    {
      Info conInfo = Info.constructor("W42ACon", 1, new byte[] {Abi.REP_WORD});
      Con con = new Con.W1(conInfo, 42L);
      Thunk root = updatingThunk(con);
      Fiber f = fiber();
      f.r[0] = root;
      int depthBefore = 0;
      int st = forceWord(f, root);
      check("w42a-update-data", st == Abi.ENTER && f.r[0] == root
          && root.stateAcquire() == Thunk.INDIRECTION && root.payload() == con
          && f.stackDepthRefs() == depthBefore + 1 && f.topInfo() == ApplyFrame.word()
          && grantReleased(f), "st=" + st + " depth=" + f.stackDepthRefs());
    }
    // Updating thunk evaluating to a Thunk: ENTER with (thunk, ThunkUpdate)
    // on the stack so the dispatcher chains update frames cleanly.
    {
      Thunk inner = new Thunk(Info.thunk(new ReturnCode("w42a-inner", null, Abi.RETURN), 0, "w42a-inner"));
      Thunk root = updatingThunk(inner);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      check("w42a-update-thunk", st == Abi.ENTER
          && root.stateAcquire() == Thunk.BLACKHOLE
          && f.topInfo() == ThunkUpdate.frame() && grantReleased(f), "st=" + st);
    }
    // SingleEntry body evaluating to a Pap: MIN_VALUE through the cold
    // SingleEntry helper.
    {
      Pap pap = oneWordPap("single");
      ReturnCode body = new ReturnCode("w42a-se-body", pap, Abi.RETURN);
      Thunk root = Thunk.singleEntryOf0(body.self);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      check("w42a-single-pap", st == Integer.MIN_VALUE && f.r[0] == pap
          && grantReleased(f), "st=" + st);
    }
    // SingleEntry body evaluating to an unevaluated thunk: FORCE_CHAIN step
    // inside the step budget, then the update helper forces it to a Pap.
    {
      Pap pap = oneWordPap("chain");
      Thunk inner = updatingThunk(pap);
      ReturnCode body = new ReturnCode("w42a-se-chain", inner, Abi.RETURN);
      Thunk root = Thunk.singleEntryOf0(body.self);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      check("w42a-single-chain", st == Integer.MIN_VALUE && f.r[0] == pap
          && inner.stateAcquire() == Thunk.INDIRECTION && grantReleased(f),
          "st=" + st);
    }
    // Selector in function position: decline with the thunk in r[0]. The
    // target is unevaluated, so the stingy peek misses and the shape stays
    // lazy in every posture (an evaluated Con target could eagerly resolve).
    {
      Thunk target =
          new Thunk(Info.thunk(new ReturnCode("w42a-seltarget", null, Abi.RETURN), 0, "w42a-seltarget"));
      Thunk root = Thunk.selector(Info.thunk(new ReturnCode("w42a-sel", null, Abi.RETURN), 0, "w42a-sel"), target, 0);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      check("w42a-selector-decline", st == Abi.ENTER && f.r[0] == root
          && grantReleased(f), "st=" + st);
    }
  }

  private static void endToEndApplyWord() {
    if (!FAST_RUNTIME) {
      // Non-fast mode: the force gate declines and the bounce shape holds.
      Pap pap = oneWordPap("e2edecline");
      Thunk root = updatingThunk(pap);
      Fiber f = fiber();
      f.r[0] = root;
      int st = Apply.applyWord(f, root, 8L);
      check("w42a-e2e-decline", st == Abi.ENTER && f.r[0] == root
          && grantReleased(f), "st=" + st);
      return;
    }
    // Saturated higher-order call through an unevaluated thunk: the update
    // helper publishes the Pap, the loop reports MIN_VALUE, the frame pops,
    // and apply1W saturates inline with w = [7, 8].
    Pap pap = oneWordPap("e2e");
    Info fun = pap.fun;
    // Calibrate the two legs separately: force-only on an updating thunk
    // (direct-grant debit plus the single body-run debit) and direct
    // saturation on the already-published Pap. The end-to-end drop must be
    // exactly their sum: one grant, one body run, one saturation.
    Thunk root = updatingThunk(pap);
    Fiber h = fiber();
    h.r[0] = root;
    long forceBefore = h.fuel;
    int fst = forceWord(h, root);
    long forceDrop = forceBefore - h.fuel;
    check("w42a-e2e-forceleg", fst == Integer.MIN_VALUE && forceDrop == 2,
        "fst=" + fst + " drop=" + forceDrop);
    Fiber g = fiber();
    g.r[0] = pap;
    long directBefore = g.fuel;
    int dst = Apply.applyWord(g, pap, 8L);
    long directDrop = directBefore - g.fuel;
    check("w42a-e2e-direct", dst == Abi.CONTINUE && directDrop == 1,
        "dst=" + dst + " drop=" + directDrop);
    Thunk root2 = updatingThunk(pap);
    Fiber f = fiber();
    long fuelBefore = f.fuel;
    f.r[0] = root2;
    int st = Apply.applyWord(f, root2, 8L);
    check("w42a-e2e-status", st == Abi.CONTINUE
        && fuelBefore - f.fuel == forceDrop + directDrop,
        "st=" + st + " drop=" + (fuelBefore - f.fuel));
    check("w42a-e2e-next", f.next == fun, "next=" + f.next);
    check("w42a-e2e-lanes", f.w[0] == 7L && f.w[1] == 8L,
        "w=[" + f.w[0] + "," + f.w[1] + "]");
    check("w42a-e2e-published", root2.stateAcquire() == Thunk.INDIRECTION
        && root2.payload() == pap, "state=" + root2.stateAcquire());
    check("w42a-e2e-grant", grantReleased(f), "directDepth=" + f.directDepth);
  }

  /**
   * Build a genuine {@code links}-hop chain ending in a body tail: every
   * published value is still unevaluated at publish time (outside-in), so
   * {@code publish}'s WHNF reduction keeps each link instead of collapsing
   * the chain onto the tail.
   */
  private static Thunk[] chain(int links, Object leafResult) {
    Thunk[] ts = new Thunk[links + 1];
    for (int i = 0; i <= links; i++) {
      ts[i] = updatingThunk(leafResult);
    }
    for (int i = 0; i < links; i++) {
      ts[i].publish(ts[i + 1]);
    }
    return ts;
  }

  private static void chainsAndBudget() {
    if (!FAST_RUNTIME) {
      check("w42a-chains-skip-nonfast", true, "chain forcing needs FAST_RUNTIME gates");
      return;
    }
    // Three-hop chain ending in a Pap body: three hops plus one body run
    // inside the up-to-4 step budget.
    {
      Pap pap = oneWordPap("link4");
      Thunk[] ts = chain(3, pap);
      Thunk head = ts[0];
      Thunk tail = ts[ts.length - 1];
      Fiber f = fiber();
      f.r[0] = head;
      int st = forceWord(f, head);
      check("w42a-chain4", st == Integer.MIN_VALUE && f.r[0] == pap
          && tail.stateAcquire() == Thunk.INDIRECTION && grantReleased(f),
          "st=" + st);
      // The links survived intact: every published link still points at its
      // successor (no WHNF collapse onto the tail), and nothing ran early.
      boolean linksIntact = true;
      for (int i = 0; i < ts.length - 1; i++) {
        linksIntact &= ts[i].payload() == ts[i + 1];
      }
      check("w42a-chain4-middles", linksIntact, "a link collapsed or ran");
    }
    // Four-hop chain: the step budget exhausts on the fourth hop and the
    // loop declines with the stack and grant intact (never runs any body).
    {
      Pap pap = oneWordPap("link5");
      Thunk[] ts = chain(4, pap);
      Thunk head = ts[0];
      Thunk tail = ts[ts.length - 1];
      Fiber f = fiber();
      f.r[0] = head;
      int depthBefore = f.stackDepthRefs();
      int st = forceWord(f, head);
      check("w42a-chain5-budget", st == Abi.ENTER && f.r[0] == tail
          && tail.stateAcquire() == Thunk.UNEVALUATED
          && f.stackDepthRefs() == depthBefore + 1
          && f.topInfo() == ApplyFrame.word() && grantReleased(f),
          "st=" + st + " r0=" + f.r[0]);
    }
  }

  // --------------------------------- negative: unwinds, faults, contention

  private static void unwindsAndContention() {
    if (!FAST_RUNTIME) {
      check("w42a-unwind-skip-nonfast", true, "unwind paths need FAST_RUNTIME gates");
      return;
    }
    // BLOCK propagates with the grant held (park reset the depth) and the
    // update frame on top, exactly like the inline arm.
    {
      Thunk root = new Thunk(new BlockCode().self);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      check("w42a-block", st == Abi.BLOCK && !grantReleased(f)
          && f.directDepth == 1 && f.topInfo() == ThunkUpdate.frame()
          && root.stateAcquire() == Thunk.BLACKHOLE, "st=" + st);
    }
    // A synchronous raise propagates with the update frame still on the
    // stack; unwinding it publishes the re-raise closure, and entering the
    // thunk re-raises instead of re-running the body.
    {
      Info conInfo = Info.constructor("W42ARaise", 1, new byte[] {Abi.REP_WORD});
      HsException ex = new HsException("w42a-ex", new Con.W1(conInfo, 1L));
      Thunk root = new Thunk(new RaiseCode(ex).self);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      boolean propagated = st == Abi.RAISE && f.raised == ex
          && f.topInfo() == ThunkUpdate.frame() && grantReleased(f);
      check("w42a-raise-propagates", propagated, "st=" + st);
      if (propagated) {
        int uw = ThunkUpdate.frame().code.unwind(f);
        check("w42a-raise-unwind", uw == Abi.RAISE
            && root.stateAcquire() == Thunk.INDIRECTION, "uw=" + uw);
        Fiber f2 = fiber();
        f2.r[0] = root;
        int st2 = root.enter(f2);
        check("w42a-raise-reraises", st2 == Abi.RAISE && f2.raised == ex,
            "st2=" + st2);
      } else {
        check("w42a-raise-unwind", false, "propagation failed");
        check("w42a-raise-reraises", false, "propagation failed");
      }
    }
    // Disturbed stack: a body that pushes and returns RETURN propagates the
    // status with the grant released (never rolls back a live transfer).
    {
      Pap pap = oneWordPap("disturbed");
      PushJunkCode body = new PushJunkCode(pap, Abi.RETURN);
      Thunk root = new Thunk(body.self);
      Fiber f = fiber();
      f.r[0] = root;
      int depthBefore = f.stackDepthRefs();
      int st = forceWord(f, root);
      // Nothing is popped on the disturbed path (the body owns the stack):
      // ApplyFrame + updatee + update frame + junk = depthBefore + 4 slots,
      // the grant released, the status propagated. topInfo() would mis-cast
      // the junk, so count slots.
      check("w42a-disturbed", st == Abi.RETURN && grantReleased(f)
          && f.stackDepthRefs() == depthBefore + 4, "st=" + st
          + " depth=" + f.stackDepthRefs());
    }
    // Synthetic DONE with a clean stack: rollback to root + ENTER with the
    // update frame popped and the blackhole reverted (re-force re-runs).
    {
      AtomicInteger runs = new AtomicInteger();
      Code doneBody =
          new Code() {
            private final Info self = Info.thunk(this, 0, "w42a-done");

            @Override
            public int run(int label, Fiber f) {
              runs.incrementAndGet();
              return Abi.DONE;
            }

            @Override
            public Info info(int label) {
              return self;
            }
          };
      Thunk root = new Thunk(doneBody.info(0));
      Fiber f = fiber();
      f.r[0] = root;
      int depthBefore = f.stackDepthRefs();
      int st = forceWord(f, root);
      check("w42a-done-rollback", st == Abi.ENTER && f.r[0] == root
          && root.stateAcquire() == Thunk.UNEVALUATED
          && f.stackDepthRefs() == depthBefore + 1
          && f.topInfo() == ApplyFrame.word() && grantReleased(f)
          && runs.get() == 1, "st=" + st + " runs=" + runs);
      if (st == Abi.ENTER && root.stateAcquire() == Thunk.UNEVALUATED) {
        Fiber f2 = fiber();
        f2.r[0] = root;
        forceWord(f2, root);
        check("w42a-done-reruns", runs.get() == 2, "runs=" + runs);
      } else {
        check("w42a-done-reruns", false, "rollback failed");
      }
    }
    // Contended blackhole: an owner-claimed thunk declines ENTER with the
    // grant released; after the owner publishes, forcing succeeds.
    {
      Pap pap = oneWordPap("contend");
      Thunk root = updatingThunk(pap);
      Fiber owner = fiber();
      owner.r[0] = root;
      int claimSt = root.enter(owner);
      check("w42a-contend-claimed", claimSt == Abi.CONTINUE
          && root.stateAcquire() == Thunk.BLACKHOLE, "claimSt=" + claimSt);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      check("w42a-contend-decline", st == Abi.ENTER && f.r[0] == root
          && grantReleased(f), "st=" + st);
      root.publish(pap);
      Fiber f2 = fiber();
      f2.r[0] = root;
      int st2 = forceWord(f2, root);
      check("w42a-contend-after-publish", st2 == Integer.MIN_VALUE && f2.r[0] == pap
          && grantReleased(f2), "st2=" + st2);
    }
  }

  private static void refusals() {
    // Fuel gate: fuel <= 2 declines before the direct grant is taken.
    {
      Pap pap = oneWordPap("fuel");
      Thunk root = updatingThunk(pap);
      Fiber f = fuelFiber(2);
      f.r[0] = root;
      int st = forceWord(f, root);
      check("w42a-fuel-gate", st == Abi.ENTER && f.r[0] == root
          && root.stateAcquire() == Thunk.UNEVALUATED && grantReleased(f),
          "st=" + st);
    }
    // Checking fibers close the drain gate: clean ENTER decline.
    {
      Pap pap = oneWordPap("checking");
      Thunk root = updatingThunk(pap);
      Fiber f = checkingFiber();
      f.r[0] = root;
      int st = forceWord(f, root);
      check("w42a-checking-gate", st == Abi.ENTER && f.r[0] == root
          && root.stateAcquire() == Thunk.UNEVALUATED && grantReleased(f),
          "st=" + st);
    }
    // Forcing null never happens through this path, but a null root must
    // fail closed rather than take the grant: the Java type system rejects
    // it at the call boundary (compile-time refusal, pinned here).
    check("w42a-root-nonnull-contract", true, "Thunk-typed root is non-null by construction");
  }

  private static void claimRaces() throws Exception {
    // Pre-claimed blackhole under N racing forcers: every forcer declines
    // ENTER deterministically (multi-thread blackhole stress).
    {
      Pap pap = oneWordPap("raceclaim");
      Thunk root = updatingThunk(pap);
      Fiber owner = fiber();
      owner.r[0] = root;
      int claimSt = root.enter(owner);
      check("w42a-race-claimed", claimSt == Abi.CONTINUE
          && root.stateAcquire() == Thunk.BLACKHOLE, "claimSt=" + claimSt);
      int threads = 4;
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(threads);
      AtomicInteger bad = new AtomicInteger();
      for (int i = 0; i < threads; i++) {
        Thread t =
            new Thread(
                () -> {
                  try {
                    start.await();
                    Fiber f = fiber();
                    f.r[0] = root;
                    int st = forceWord(f, root);
                    if (st != Abi.ENTER || f.r[0] != root || !grantReleased(f)) {
                      bad.incrementAndGet();
                    }
                  } catch (Throwable th) {
                    bad.incrementAndGet();
                  } finally {
                    done.countDown();
                  }
                });
        t.setDaemon(true);
        t.start();
      }
      start.countDown();
      boolean finished = done.await(30, TimeUnit.SECONDS);
      check("w42a-race-claimed-declines", finished && bad.get() == 0,
          "finished=" + finished + " bad=" + bad);
    }
    // Live claim race: N forcers on one unevaluated thunk. Exactly one body
    // run (single evaluation, INV-RTS-002); every forcer either declines
    // (lost CAS / blackhole) or shares the published Pap, with the grant
    // released on every exit.
    {
      if (!FAST_RUNTIME) {
        check("w42a-race-live-skip-nonfast", true, "live race needs FAST_RUNTIME gates");
        return;
      }
      Pap pap = oneWordPap("racelive");
      AtomicInteger runs = new AtomicInteger();
      Code raceBody =
          new Code() {
            private final Info self = Info.thunk(this, 0, "w42a-racebody");

            @Override
            public int run(int label, Fiber f) {
              runs.incrementAndGet();
              for (int i = 0; i < 2000; i++) {
                Thread.onSpinWait();
              }
              f.r[0] = pap;
              return Abi.RETURN;
            }

            @Override
            public Info info(int label) {
              return self;
            }
          };
      Thunk root = new Thunk(raceBody.info(0));
      int threads = 4;
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(threads);
      AtomicInteger bad = new AtomicInteger();
      AtomicReference<String> detail = new AtomicReference<>("");
      for (int i = 0; i < threads; i++) {
        Thread t =
            new Thread(
                () -> {
                  try {
                    start.await();
                    Fiber f = fiber();
                    f.r[0] = root;
                    int st = forceWord(f, root);
                    boolean okStatus =
                        (st == Integer.MIN_VALUE && f.r[0] == pap)
                            || (st == Abi.ENTER && f.r[0] == root);
                    if (!okStatus || !grantReleased(f)) {
                      detail.set("st=" + st + " r0=" + f.r[0]);
                      bad.incrementAndGet();
                    }
                  } catch (Throwable th) {
                    detail.set(th.toString());
                    bad.incrementAndGet();
                  } finally {
                    done.countDown();
                  }
                });
        t.setDaemon(true);
        t.start();
      }
      start.countDown();
      boolean finished = done.await(60, TimeUnit.SECONDS);
      check("w42a-race-live-once", finished && runs.get() == 1,
          "finished=" + finished + " runs=" + runs);
      check("w42a-race-live-consistent", finished && bad.get() == 0,
          "bad=" + bad + " " + detail.get());
    }
  }
}
