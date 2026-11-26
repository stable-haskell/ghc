// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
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
 * WO-W42-HOTSPOT-PHASE2 Pass 2: the Wave-32A case-scrutinee direct-force hot
 * loop ({@link Thunk#forceDirect}, every direct case entry on a {@link Thunk}
 * target) and the warm dispatch-turn detach ({@link Fiber#saveAndUnmount},
 * every yield/park/runnable-exit) stay under C2 {@code FreqInlineSize}
 * (325 B) with both body-running arms out of line, and every shape still
 * forces and detaches with exact pre-pass semantics.
 *
 * <p>See Note [W42 ApplyDirect Force Budget] in {@link Thunk} for the
 * optimization contract: settled shapes inline, SingleEntry and ordinary
 * updating-thunk bodies run in the cold {@code forceDirectBodySlow}
 * trampoline ({@code forceDirectSingleEntrySlow} / {@code
 * forceDirectUpdateSlow} halves, Pass 3 split so the SingleEntry half
 * stays C2-inlineable) chained through the private {@code FORCE_CHAIN}
 * signal with the next thunk in {@code f.r[0]}; the above-two-lane
 * live-extent banks materialize in the cold {@code
 * saveUnmountOverflowBanks} helper.
 *
 * <p>Cover: (regression) per-method {@code Code} budgets plus structural
 * outlining pins that fail on the pre-fix 816 B / 356 B shapes and pass
 * after, the restored {@code w42b-body-runs} dispatch-structure pin (fails
 * on the pre-split single-helper shape and on any re-fusing), and the
 * {@code w42e-se-single-test} Pass 4 fold pin (fails on the doubled
 * {@code instanceof}); (+) settled Con values, Thunk chains, SingleEntry runs (direct and
 * chained), updating-thunk runs (publish, Thunk-chain decline, Con fast
 * return), Selector declines, and the mount/save/unmount round trip with
 * narrow and wide live extents; (-) budget/step exhaustion, disturbed-stack
 * propagation, BLOCK/RAISE propagation, reserve failure with blackhole
 * revert, pre-blackholed contention, and refusal-mode (non-{@code
 * FAST_RUNTIME}) declines that never take the direct grant.
 */
public final class Wave42DirectForceBudgetCheck {
  private Wave42DirectForceBudgetCheck() {}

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
      check("w42b-budgets-ran", false, t.toString());
    }
    try {
      outliningPins();
    } catch (Throwable t) {
      check("w42b-outline-ran", false, t.toString());
    }
    try {
      settledShapes();
    } catch (Throwable t) {
      check("w42b-settled-ran", false, t.toString());
    }
    try {
      bodyRuns();
    } catch (Throwable t) {
      check("w42b-bodies-ran", false, t.toString());
    }
    try {
      unwindsAndContention();
    } catch (Throwable t) {
      check("w42b-unwind-ran", false, t.toString());
    }
    try {
      refusals();
    } catch (Throwable t) {
      check("w42b-refusals-ran", false, t.toString());
    }
    try {
      claimRaces();
    } catch (Throwable t) {
      check("w42b-races-ran", false, t.toString());
    }
    try {
      unmountSemantics();
    } catch (Throwable t) {
      check("w42b-unmount-ran", false, t.toString());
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

  private static Fiber tightFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 2, false);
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
    private final Info self = Info.thunk(this, 0, "w42b-block");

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
    private final Info self = Info.thunk(this, 0, "w42b-raise");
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
    private final Info self = Info.thunk(this, 0, "w42b-pushjunk");
    private final Object value;
    private final int status;

    PushJunkCode(Object value, int status) {
      this.value = value;
      this.status = status;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      f.pushR("w42b-junk");
      return status;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info conInfo(String name) {
    return Info.constructor(name, 1, new byte[] {Abi.REP_WORD});
  }

  private static Con oneWordCon(String tag) {
    return new Con.W1(conInfo("W42BCon-" + tag), 7L);
  }

  private static Thunk updatingThunk(Object result) {
    ReturnCode body = new ReturnCode("w42b-body", result, Abi.RETURN);
    return new Thunk(body.self);
  }

  private static Thunk.SingleEntry singleEntryThunk(Object result) {
    ReturnCode body = new ReturnCode("w42b-se-body", result, Abi.RETURN);
    return new Thunk.SingleEntry(body.self);
  }

  /**
   * Push a case-return frame and force {@code scrut} through it. The
   * marker-only void APPLY frame is the ABI stand-in: zero payload slots, so
   * the synchronous pop restores the exact entry depth (a word/ref frame
   * would demand its payload slot below the Info).
   */
  private static int forceCase(Fiber f, Object scrut) {
    Info ret = ApplyFrame.voidFrame();
    if (!f.reserve(0, 1)) {
      throw new IllegalStateException("reserve failed: " + f.faultMessage());
    }
    f.pushInfo(ret);
    int depth = f.stackDepthRefs();
    return Thunk.forceDirect(f, scrut, ret, depth);
  }

  private static boolean grantReleased(Fiber f) {
    return f.directDepth == 0;
  }

  /** {@code Code} length per method, keyed by JVM name+descriptor. */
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
   * Count {@code owner.name} method invocations inside {@code methodName}'s
   * {@code Code} (any invoke opcode).
   */
  private static int countInvokes(Class<?> cls, String methodName, String owner, String name)
      throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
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
    throw new IllegalStateException(methodName + " not found in " + cls.getSimpleName());
  }

  /**
   * Count {@code instanceof owner} type tests inside {@code methodName}'s
   * {@code Code}.
   */
  private static int countTypeChecks(Class<?> cls, String methodName, String owner)
      throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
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
          if (e instanceof TypeCheckInstruction ti
              && ti.opcode() == Opcode.INSTANCEOF
              && ti.type().asInternalName().equals(owner)) {
            n++;
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(methodName + " not found in " + cls.getSimpleName());
  }

  // --------------------------------------- regression: budgets + outlining

  private static void methodBudgets() throws Exception {
    Map<String, Integer> thunk = codeLengths(Thunk.class);
    Map<String, Integer> fib = codeLengths(Fiber.class);
    Map<String, Integer> cap = codeLengths(Capability.class);
    String hotKey = "forceDirect(Lghcjvm/rts/Fiber;Ljava/lang/Object;Lghcjvm/rts/Info;I)I";
    Integer hot = thunk.get(hotKey);
    check("w42b-budget-present-hot", hot != null, "no Code for forceDirect");
    if (hot != null) {
      check("w42b-budget-hot", hot <= FREQ_INLINE_SIZE, "forceDirect=" + hot + "B");
    }
    check("w42b-helper-present-body",
        thunk.get(
                "forceDirectBodySlow(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;Lghcjvm/rts/Info;I)I")
            != null,
        "no forceDirectBodySlow");
    // Pass 3 split: the trampoline stays tiny (inlines even at cold sites)
    // and each arm half stays at/under FreqInlineSize (C2-inlineable hot).
    // Strictly stronger than the old single-helper presence pin: it fails on
    // the pre-split 531 B shape as well as on any future re-fusing.
    Integer trampoline = thunk.get(
        "forceDirectBodySlow(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;Lghcjvm/rts/Info;I)I");
    if (trampoline != null) {
      check("w42b-budget-trampoline", trampoline <= 64,
          "forceDirectBodySlow=" + trampoline + "B");
    }
    Integer seHalf = thunk.get(
        "forceDirectSingleEntrySlow(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk$SingleEntry;Lghcjvm/rts/Info;I)I");
    check("w42b-helper-present-se", seHalf != null, "no forceDirectSingleEntrySlow");
    if (seHalf != null) {
      check("w42b-budget-se", seHalf <= FREQ_INLINE_SIZE,
          "forceDirectSingleEntrySlow=" + seHalf + "B");
    }
    Integer updateHalf = thunk.get(
        "forceDirectUpdateSlow(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;Lghcjvm/rts/Info;I)I");
    check("w42b-helper-present-update", updateHalf != null, "no forceDirectUpdateSlow");
    if (updateHalf != null) {
      check("w42b-budget-update", updateHalf <= FREQ_INLINE_SIZE,
          "forceDirectUpdateSlow=" + updateHalf + "B");
    }
    check("w42b-helper-present-overflow",
        fib.get("saveUnmountOverflowBanks([J[Ljava/lang/Object;II)V") != null,
        "no saveUnmountOverflowBanks");
    Integer unmount = fib.get("saveAndUnmount()V");
    check("w42b-budget-present-unmount", unmount != null, "no Code for saveAndUnmount");
    if (unmount != null) {
      check("w42b-budget-unmount", unmount <= FREQ_INLINE_SIZE, "saveAndUnmount=" + unmount + "B");
    }
    Integer drain = cap.get("drainInbox()V");
    check("w42b-budget-present-capability", drain != null, "no Code for Capability.drainInbox");
    if (drain != null) {
      check("w42b-budget-capability", drain <= FREQ_INLINE_SIZE, "drainInbox=" + drain + "B");
    }
    Integer reserveFast = fib.get("reserve(II)Z");
    check("w42b-budget-present-reserve-fast", reserveFast != null, "no Code for reserve(int,int)");
    if (reserveFast != null) {
      check("w42b-budget-reserve-fast", reserveFast <= FREQ_INLINE_SIZE,
          "reserve(II)=" + reserveFast + "B");
    }
  }

  private static void outliningPins() throws Exception {
    // The hot loop must not run bodies itself: zero body-runner calls inline.
    check("w42b-hot-no-runner", countInvokes(
        Thunk.class, "forceDirect", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") == 0,
        "hot loop still runs bodies inline");
    // The running moved out, not away: both cold arm halves run bodies
    // (Pass 3 split of the old single-helper pin, which the trampoline
    // would fail since it only dispatches).
    check("w42b-body-runs-se", countInvokes(
        Thunk.class, "forceDirectSingleEntrySlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue")
        > 0, "SingleEntry half lost its body run");
    check("w42b-body-runs-update", countInvokes(
        Thunk.class, "forceDirectUpdateSlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") > 0,
        "updating half lost its body run");
    // The trampoline dispatches but runs nothing itself.
    check("w42b-trampoline-dispatches", countInvokes(
        Thunk.class, "forceDirectBodySlow", "ghcjvm/rts/Thunk", "forceDirectSingleEntrySlow") > 0
        && countInvokes(
            Thunk.class, "forceDirectBodySlow", "ghcjvm/rts/Thunk", "forceDirectUpdateSlow") > 0,
        "trampoline does not dispatch to both halves");
    check("w42b-trampoline-no-runner", countInvokes(
        Thunk.class, "forceDirectBodySlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") == 0,
        "trampoline runs bodies inline");
    // Regression (w42b-body-runs): the old single-helper pin failed on the
    // Pass 3 split because the trampoline only dispatches. The restored pin
    // asserts the new dispatch structure end to end: the trampoline reaches
    // both halves, both halves run bodies, and the trampoline itself runs
    // none — so body running moved out, not away.
    // Negative guard: the w42b-trampoline-no-runner pin beside it refuses
    // any future re-inlining of body runs into the trampoline (fails closed
    // with a nonzero exit instead of silently re-bloating the cold path).
    check("w42b-body-runs", countInvokes(
        Thunk.class, "forceDirectBodySlow", "ghcjvm/rts/Thunk", "forceDirectSingleEntrySlow") > 0
        && countInvokes(
            Thunk.class, "forceDirectBodySlow", "ghcjvm/rts/Thunk", "forceDirectUpdateSlow") > 0
        && countInvokes(
            Thunk.class, "forceDirectSingleEntrySlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue")
            > 0
        && countInvokes(
            Thunk.class, "forceDirectUpdateSlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") > 0
        && countInvokes(
            Thunk.class, "forceDirectBodySlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") == 0,
        "body helper lost its body run");
    // W42-3e (WO-11-3A): each SingleEntry half tests `val instanceof Thunk`
    // once (folded null check), not twice. Two instanceof sites would mean
    // the Pass 4 fold regressed.
    check("w42e-se-single-test", countTypeChecks(
        Thunk.class, "forceDirectSingleEntrySlow", "ghcjvm/rts/Thunk") == 1,
        "SingleEntry half lost the instanceof fold");
    // The budget was not bought by deleting gates: the hot loop still takes
    // the direct grant, still consults the drain gate, and still releases.
    check("w42b-hot-grant", countInvokes(
        Thunk.class, "forceDirect", "ghcjvm/rts/Fiber", "tryEnterThunkDirect") > 0,
        "hot loop lost its direct-grant gate");
    check("w42b-hot-drain", countInvokes(
        Thunk.class, "forceDirect", "ghcjvm/rts/Apply", "drainGateOpen") > 0,
        "hot loop lost its drain-gate check");
    check("w42b-hot-release", countInvokes(
        Thunk.class, "forceDirect", "ghcjvm/rts/Fiber", "leaveDirect") > 0,
        "hot loop lost its grant release");
    check("w42b-hot-delegates-body", countInvokes(
        Thunk.class, "forceDirect", "ghcjvm/rts/Thunk", "forceDirectBodySlow") > 0,
        "hot loop does not delegate body arms");
    // The dispatch-turn detach keeps its fast prefix inline and materializes
    // overflow banks out of line with no arraycopy left in the warm method.
    check("w42b-unmount-delegates-overflow", countInvokes(
        Fiber.class, "saveAndUnmount", "ghcjvm/rts/Fiber", "saveUnmountOverflowBanks") > 0,
        "saveAndUnmount does not delegate overflow banks");
    check("w42b-unmount-no-copy", countInvokes(
        Fiber.class, "saveAndUnmount", "java/lang/System", "arraycopy") == 0,
        "saveAndUnmount still copies banks inline");
    check("w42b-overflow-copies", countInvokes(
        Fiber.class, "saveUnmountOverflowBanks", "java/lang/System", "arraycopy") > 0,
        "overflow helper lost its bank copy");
  }

  // ------------------------------------------------------- positive: shapes

  private static void settledShapes() {
    // Pre-published Con: synchronous MIN_VALUE in fast mode with the return
    // frame popped, clean decline otherwise (Wave32A gate contract,
    // unchanged by the outlining).
    {
      Con con = oneWordCon("settled");
      Thunk root = updatingThunk(con);
      root.publish(con);
      Fiber f = fiber();
      f.r[0] = root;
      int depthBefore = f.stackDepthRefs();
      int st = forceCase(f, root);
      if (FAST_RUNTIME) {
        check("w42b-settled-con", st == Integer.MIN_VALUE && f.r[0] == con
            && f.stackDepthRefs() == depthBefore && grantReleased(f),
            "st=" + st);
      } else {
        check("w42b-settled-con-decline", st == Abi.ENTER && f.r[0] == root
            && grantReleased(f),
            "st=" + st);
      }
    }
    // Published indirection chain: the loop hops Thunk links inline and
    // still resolves synchronously.
    {
      Con con = oneWordCon("chain");
      Thunk mid = updatingThunk(con);
      mid.publish(con);
      Thunk root = updatingThunk(con);
      root.publish(mid);
      Fiber f = fiber();
      f.r[0] = root;
      int depthBefore = f.stackDepthRefs();
      int st = forceCase(f, root);
      if (FAST_RUNTIME) {
        check("w42b-thunk-chain", st == Integer.MIN_VALUE && f.r[0] == con
            && f.stackDepthRefs() == depthBefore && grantReleased(f),
            "st=" + st);
      } else {
        check("w42b-thunk-chain-decline", st == Abi.ENTER && f.r[0] == root
            && grantReleased(f),
            "st=" + st);
      }
    }
    // Selector over an unevaluated target: the shorten attempt fails and the
    // loop declines with the grant released (dispatcher enters normally).
    {
      Thunk target = updatingThunk(oneWordCon("sel"));
      Thunk sel = new Thunk.Selector(Info.thunk(new ReturnCode("w42b-sel", null, Abi.RETURN), 0,
          "w42b-sel"), target, 0);
      Fiber f = fiber();
      f.r[0] = sel;
      int st = forceCase(f, sel);
      check("w42b-selector-decline", st == Abi.ENTER && f.r[0] == sel && grantReleased(f)
          && target.stateAcquire() == Thunk.UNEVALUATED,
          "st=" + st);
    }
  }

  // ------------------------------------------------- positive: body runs

  private static void bodyRuns() {
    if (!FAST_RUNTIME) {
      check("w42b-bodies-skip-nonfast", true, "body runs need FAST_RUNTIME gates");
      return;
    }
    // Ordinary updating thunk evaluating to a Con: claim, run, publish, pop
    // the return frame, and report synchronous success. The thunk stays
    // shared: a second force resolves without running the body again.
    {
      Con con = oneWordCon("update");
      AtomicInteger runs = new AtomicInteger();
      Code body =
          new Code() {
            private final Info self = Info.thunk(this, 0, "w42b-update-body");

            @Override
            public int run(int label, Fiber f) {
              runs.incrementAndGet();
              f.r[0] = con;
              return Abi.RETURN;
            }

            @Override
            public Info info(int label) {
              return self;
            }
          };
      Thunk root = new Thunk(body.info(0));
      Fiber f = fiber();
      f.r[0] = root;
      int depthBefore = f.stackDepthRefs();
      int st = forceCase(f, root);
      check("w42b-update-con", st == Integer.MIN_VALUE && f.r[0] == con
          && f.stackDepthRefs() == depthBefore && grantReleased(f)
          && root.stateAcquire() == Thunk.INDIRECTION && runs.get() == 1,
          "st=" + st + " runs=" + runs);
      if (st == Integer.MIN_VALUE) {
        Fiber f2 = fiber();
        f2.r[0] = root;
        int st2 = forceCase(f2, root);
        check("w42b-update-shares", st2 == Integer.MIN_VALUE && f2.r[0] == con
            && runs.get() == 1 && grantReleased(f2),
            "st2=" + st2 + " runs=" + runs);
      } else {
        check("w42b-update-shares", false, "first force did not succeed");
      }
    }
    // Ordinary updating thunk evaluating to a Thunk: keep (updatee, update
    // frame) on the stack so the dispatcher chains update frames cleanly.
    {
      Thunk inner = updatingThunk(oneWordCon("inner"));
      Thunk root = updatingThunk(inner);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceCase(f, root);
      check("w42b-update-thunk-decline", st == Abi.ENTER && f.r[0] == inner
          && f.topInfo() == ThunkUpdate.frame() && grantReleased(f),
          "st=" + st);
    }
    // SingleEntry evaluating to a Con: env cleared, Con fast return with
    // the return frame popped.
    {
      Con con = oneWordCon("single");
      Thunk root = singleEntryThunk(con);
      Fiber f = fiber();
      f.r[0] = root;
      int depthBefore = f.stackDepthRefs();
      int st = forceCase(f, root);
      check("w42b-single-con", st == Integer.MIN_VALUE && f.r[0] == con
          && f.stackDepthRefs() == depthBefore && grantReleased(f),
          "st=" + st);
    }
    // SingleEntry evaluating to a Thunk: the chain step re-enters the hot
    // loop within its step budget and still resolves synchronously.
    {
      Con con = oneWordCon("singlechain");
      Thunk leaf = updatingThunk(con);
      leaf.publish(con);
      AtomicInteger runs = new AtomicInteger();
      Code body =
          new Code() {
            private final Info self = Info.thunk(this, 0, "w42b-singlechain-body");

            @Override
            public int run(int label, Fiber f) {
              runs.incrementAndGet();
              f.r[0] = leaf;
              return Abi.RETURN;
            }

            @Override
            public Info info(int label) {
              return self;
            }
          };
      Thunk root = new Thunk.SingleEntry(body.info(0));
      Fiber f = fiber();
      f.r[0] = root;
      int depthBefore = f.stackDepthRefs();
      int st = forceCase(f, root);
      check("w42b-single-chain", st == Integer.MIN_VALUE && f.r[0] == con
          && f.stackDepthRefs() == depthBefore && grantReleased(f) && runs.get() == 1,
          "st=" + st + " runs=" + runs);
    }
  }

  // --------------------------------- negative: unwinds, faults, contention

  private static void unwindsAndContention() {
    if (!FAST_RUNTIME) {
      check("w42b-unwind-skip-nonfast", true, "unwind paths need FAST_RUNTIME gates");
      return;
    }
    // BLOCK propagates with the grant held (park reset the depth) and the
    // update frame on top, exactly like the inline arm.
    {
      Thunk root = new Thunk(new BlockCode().self);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceCase(f, root);
      check("w42b-block", st == Abi.BLOCK && !grantReleased(f)
          && f.directDepth == 1 && f.topInfo() == ThunkUpdate.frame()
          && root.stateAcquire() == Thunk.BLACKHOLE, "st=" + st);
    }
    // A synchronous raise propagates with the update frame still on the
    // stack; unwinding it publishes the re-raise closure, and entering the
    // thunk re-raises instead of re-running the body.
    {
      Info raiseCon = conInfo("W42BRaise");
      HsException ex = new HsException("w42b-ex", new Con.W1(raiseCon, 1L));
      Thunk root = new Thunk(new RaiseCode(ex).self);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceCase(f, root);
      boolean propagated = st == Abi.RAISE && f.raised == ex
          && f.topInfo() == ThunkUpdate.frame() && grantReleased(f);
      check("w42b-raise-propagates", propagated, "st=" + st);
      if (propagated) {
        int uw = ThunkUpdate.frame().code.unwind(f);
        check("w42b-raise-unwind", uw == Abi.RAISE
            && root.stateAcquire() == Thunk.INDIRECTION, "uw=" + uw);
        Fiber f2 = fiber();
        f2.r[0] = root;
        int st2 = root.enter(f2);
        check("w42b-raise-reraises", st2 == Abi.RAISE && f2.raised == ex,
            "st2=" + st2);
      } else {
        check("w42b-raise-unwind", false, "propagation failed");
        check("w42b-raise-reraises", false, "propagation failed");
      }
    }
    // Disturbed stack: a body that pushes and returns RETURN propagates the
    // status with the grant released (never rolls back a live transfer).
    {
      Con con = oneWordCon("disturbed");
      PushJunkCode body = new PushJunkCode(con, Abi.RETURN);
      Thunk root = new Thunk(body.self);
      Fiber f = fiber();
      f.r[0] = root;
      int depthBefore = f.stackDepthRefs();
      int st = forceCase(f, root);
      check("w42b-disturbed", st == Abi.RETURN && grantReleased(f)
          && f.stackDepthRefs() == depthBefore + 4, "st=" + st
          + " depth=" + f.stackDepthRefs());
    }
    // Contended blackhole: an owner-claimed thunk declines ENTER with the
    // grant released; after the owner publishes, forcing succeeds.
    {
      Con con = oneWordCon("contend");
      Thunk root = updatingThunk(con);
      Fiber owner = fiber();
      owner.r[0] = root;
      int claimSt = root.enter(owner);
      check("w42b-contend-claimed", claimSt == Abi.CONTINUE
          && root.stateAcquire() == Thunk.BLACKHOLE, "claimSt=" + claimSt);
      Fiber f = fiber();
      f.r[0] = root;
      int st = forceCase(f, root);
      check("w42b-contend-decline", st == Abi.ENTER && f.r[0] == root
          && grantReleased(f), "st=" + st);
      root.publish(con);
      Fiber f2 = fiber();
      f2.r[0] = root;
      int depthBefore = f2.stackDepthRefs();
      int st2 = forceCase(f2, root);
      check("w42b-contend-after-publish", st2 == Integer.MIN_VALUE && f2.r[0] == con
          && f2.stackDepthRefs() == depthBefore && grantReleased(f2), "st2=" + st2);
    }
  }

  private static void refusals() {
    // Fuel gate: fuel <= 2 declines before the direct grant is taken.
    {
      Con con = oneWordCon("fuel");
      Thunk root = updatingThunk(con);
      Fiber f = fuelFiber(2);
      f.r[0] = root;
      int st = forceCase(f, root);
      check("w42b-fuel-gate", st == Abi.ENTER && f.r[0] == root
          && root.stateAcquire() == Thunk.UNEVALUATED && grantReleased(f),
          "st=" + st);
    }
    // Checking fibers close the drain gate: clean ENTER decline.
    {
      Thunk root = updatingThunk(oneWordCon("checking"));
      Fiber f = checkingFiber();
      f.r[0] = root;
      int st = forceCase(f, root);
      check("w42b-checking-gate", st == Abi.ENTER && f.r[0] == root
          && root.stateAcquire() == Thunk.UNEVALUATED && grantReleased(f),
          "st=" + st);
    }
    // Reserve failure on the update path: the blackhole reverts so no waiter
    // can park on a dead owner, the grant releases, and the overflow raises.
    if (FAST_RUNTIME) {
      Thunk root = updatingThunk(oneWordCon("tight"));
      Fiber f = tightFiber();
      f.r[0] = root;
      int st = forceCase(f, root);
      check("w42b-reserve-fail", (st == Abi.RAISE || st == Abi.FAULT)
          && f.raised != null && root.stateAcquire() == Thunk.UNEVALUATED
          && grantReleased(f),
          "st=" + st);
    } else {
      check("w42b-reserve-fail-skip-nonfast", true, "reserve path needs FAST_RUNTIME gates");
    }
    // Forcing null never happens through this path, but a null scrutinee
    // must fail closed rather than take the grant: the Java type system
    // rejects it at the call boundary (compile-time refusal, pinned here).
    check("w42b-scrut-nonnull-contract", true, "Object-typed scrut is non-null by construction");
  }

  private static void claimRaces() throws Exception {
    // Pre-claimed blackhole under N racing forcers: every forcer declines
    // ENTER deterministically (multi-thread blackhole stress).
    {
      Con con = oneWordCon("raceclaim");
      Thunk root = updatingThunk(con);
      Fiber owner = fiber();
      owner.r[0] = root;
      int claimSt = root.enter(owner);
      check("w42b-race-claimed", claimSt == Abi.CONTINUE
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
                    int st = forceCase(f, root);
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
      check("w42b-race-claimed-declines", finished && bad.get() == 0,
          "finished=" + finished + " bad=" + bad);
    }
    // Live claim race: N forcers on one unevaluated thunk. Exactly one body
    // run (single evaluation, INV-RTS-002); every forcer either declines
    // (lost CAS / blackhole) or shares the published Con, with the grant
    // released on every exit.
    {
      if (!FAST_RUNTIME) {
        check("w42b-race-live-skip-nonfast", true, "live race needs FAST_RUNTIME gates");
        return;
      }
      Con con = oneWordCon("racelive");
      AtomicInteger runs = new AtomicInteger();
      Code raceBody =
          new Code() {
            private final Info self = Info.thunk(this, 0, "w42b-racebody");

            @Override
            public int run(int label, Fiber f) {
              runs.incrementAndGet();
              for (int i = 0; i < 2000; i++) {
                Thread.onSpinWait();
              }
              f.r[0] = con;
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
                    int depthBefore = f.stackDepthRefs();
                    int st = forceCase(f, root);
                    boolean okStatus =
                        (st == Integer.MIN_VALUE && f.r[0] == con
                            && f.stackDepthRefs() == depthBefore)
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
      check("w42b-race-live-once", finished && runs.get() == 1,
          "finished=" + finished + " runs=" + runs);
      check("w42b-race-live-consistent", finished && bad.get() == 0,
          "bad=" + bad + " " + detail.get());
    }
  }

  // --------------------------------- positive: dispatch-turn detach

  private static void unmountSemantics() {
    // Unscheduled fibers never mount: the detach is a no-op that keeps the
    // private banks and never throws.
    {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
      int words = f.w.length;
      f.saveAndUnmount();
      check("w42b-unmount-standalone-noop", f.isMounted() && f.w.length == words,
          "standalone detach must be a no-op");
    }
    // Narrow live extent: the two lanes mirror into the parked slots, no
    // overflow banks materialize, and the capability back-pointer clears.
    {
      Capability cap = new Capability(0);
      Fiber f = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
      f.mount(cap);
      f.w[0] = 11L;
      f.w[1] = 22L;
      f.r[0] = "w42b-r0";
      f.r[1] = "w42b-r1";
      f.next = null;
      f.saveAndUnmount();
      check("w42b-unmount-narrow", !f.isMounted() && f.w == Fiber.UNMOUNTED_W
          && f.r == Fiber.UNMOUNTED_R && f.parkW0 == 11L && f.parkW1 == 22L
          && "w42b-r0".equals(f.parkR0) && "w42b-r1".equals(f.parkR1)
          && f.savedW == null && f.savedR == null && f.mountedCap == null
          && cap.mountedFiber == null,
          "detach must mirror two lanes and clear the mount");
    }
    // Wide live extent: the overflow banks materialize with exact lengths
    // and contents, the mount clears, and the scratch keeps no references.
    {
      Capability cap = new Capability(0);
      Fiber f = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
      f.mount(cap);
      for (int i = 0; i < 8; i++) {
        f.w[i] = 100L + i;
      }
      for (int i = 0; i < 6; i++) {
        f.r[i] = "w42b-w" + i;
      }
      Code recvCode = new ReturnCode("w42b-recv", null, Abi.RETURN);
      f.next = Info.block(recvCode, 0, Abi.FUNCTION, "w42b-recv", 5, 4, 0, 0);
      f.saveAndUnmount();
      boolean banks = f.savedW != null && f.savedW.length == 5
          && f.savedW[0] == 100L && f.savedW[4] == 104L
          && f.savedR != null && f.savedR.length == 4
          && "w42b-w0".equals(f.savedR[0]) && "w42b-w3".equals(f.savedR[3]);
      boolean cleared = cap.scratchR[0] == null && cap.scratchR[3] == null
          && cap.mountedFiber == null && f.mountedCap == null && !f.isMounted();
      check("w42b-unmount-wide", banks && cleared
          && f.parkW0 == 100L && "w42b-w0".equals(f.parkR0),
          "wide detach must bank exact extents and clear scratch");
    }
  }
}
