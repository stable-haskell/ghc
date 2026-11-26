// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * WO-10-3A: Temurin C2 hot-path budget check for the Wave-42 Pass 3 split.
 *
 * <p>Wave 42 kept every hot force/Pap/apply method at/under HotSpot C2
 * {@code FreqInlineSize} (325 B), but Pass 2 fused both {@code forceDirect}
 * body-running arms into one 531 B {@code forceDirectBodySlow} helper that
 * C2 can never inline at any heat, while GraalVM inlines it routinely —
 * the measured Graal-win/C2-flat asymmetry behind the Temurin warm
 * regression on tak/bytestring-builder/atomic-primops-cas (one extra
 * static call plus the {@code f.r[0]} chain spill per body-running step,
 * on C2 only). Pass 3 splits the helper into a tiny dispatch trampoline
 * plus the {@code forceDirectSingleEntrySlow} / {@code
 * forceDirectUpdateSlow} halves, mirroring the Pass 1 {@code forceApply*}
 * split. See Note [W42 ApplyDirect Force Budget] in {@link Thunk}.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad:
 *
 * <ul>
 *   <li>Regression: every method C2 must inline on the hot force/Pap/apply
 *   paths measures at/under {@code FreqInlineSize}; the trampoline stays
 *   tiny; both arm halves exist and stay under budget (failing-first: the
 *   pre-split 531 B helper fails the half-budget pins); the dispatch
 *   structure pins hold (hot loops run no bodies, halves run bodies, the
 *   trampoline dispatches to both halves and runs none, Pap arms read
 *   counts through the sealed tableswitch, the N-backed install delegates
 *   to {@code installCapturesSlow}).
 *   <li>Positive ({@code +}): settled, SingleEntry, updating, and
 *   SingleEntry-chain forces still resolve synchronously through the
 *   trampoline, and flat Pap saturation still installs lanes, with exact
 *   pre-split end states.
 *   <li>Negative ({@code -}): measurement of a missing method fails
 *   closed (absent, never a crash or bogus zero); null scrutinees and
 *   disturbed stacks decline deterministically with the grant released
 *   and no leak.
 * </ul>
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave42HotPathC2BudgetCheck} (also with
 * {@code -Dghcjvm.fastRuntime=true}).
 */
public final class Wave42HotPathC2BudgetCheck {
  private Wave42HotPathC2BudgetCheck() {}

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

  /** Trampoline ceiling: dispatches must inline even at cold call sites. */
  private static final int TRAMPOLINE_BUDGET = 64;

  public static int run() {
    FAILURES.clear();
    try {
      methodBudgets();
    } catch (Throwable t) {
      check("w42c-budgets-ran", false, t.toString());
    }
    try {
      dispatchPins();
    } catch (Throwable t) {
      check("w42c-dispatch-ran", false, t.toString());
    }
    try {
      semanticSmoke();
    } catch (Throwable t) {
      check("w42c-smoke-ran", false, t.toString());
    }
    try {
      refusals();
    } catch (Throwable t) {
      check("w42c-refusals-ran", false, t.toString());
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

  private static final class ReturnCode extends Code {
    private final Info self;
    private final Object value;

    ReturnCode(String name, Object value) {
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

  private static Info conInfo(String name) {
    return Info.constructor(name, 1, new byte[] {Abi.REP_WORD});
  }

  private static Con oneWordCon(String tag) {
    return new Con.W1(conInfo("W42CCon-" + tag), 7L);
  }

  private static Thunk updatingThunk(Object result) {
    ReturnCode body = new ReturnCode("w42c-body", result);
    return new Thunk(body.self);
  }

  private static Thunk singleEntryThunk(Object result) {
    ReturnCode body = new ReturnCode("w42c-se-body", result);
    return new Thunk.SingleEntry(body.self);
  }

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

  // ------------------------------------------------------- regression: size

  private static void budgetAtMost(Map<String, Integer> table, String key, String label) {
    Integer got = table.get(key);
    check("w42c-present-" + label, got != null, "no " + key);
    if (got != null) {
      check("w42c-budget-" + label, got <= FREQ_INLINE_SIZE, key + "=" + got + "B");
    }
  }

  private static void methodBudgets() throws Exception {
    Map<String, Integer> thunk = codeLengths(Thunk.class);
    Map<String, Integer> pap = codeLengths(Pap.class);
    Map<String, Integer> apply = codeLengths(Apply.class);
    Map<String, Integer> fib = codeLengths(Fiber.class);
    // Hot force loop and its apply sibling: inlineable into callers.
    budgetAtMost(thunk,
        "forceDirect(Lghcjvm/rts/Fiber;Ljava/lang/Object;Lghcjvm/rts/Info;I)I", "forceDirect");
    budgetAtMost(thunk,
        "forceForApplyDirect(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;Lghcjvm/rts/Info;I)I",
        "forceForApplyDirect");
    // Pass 3: trampoline tiny, both arm halves C2-inlineable (the pre-split
    // 531 B helper fails the half pins).
    Integer trampoline = thunk.get(
        "forceDirectBodySlow(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;Lghcjvm/rts/Info;I)I");
    check("w42c-present-trampoline", trampoline != null, "no forceDirectBodySlow");
    if (trampoline != null) {
      check("w42c-budget-trampoline", trampoline <= TRAMPOLINE_BUDGET,
          "forceDirectBodySlow=" + trampoline + "B");
    }
    budgetAtMost(thunk,
        "forceDirectSingleEntrySlow(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk$SingleEntry;Lghcjvm/rts/Info;I)I",
        "forceDirectSingleEntrySlow");
    budgetAtMost(thunk,
        "forceDirectUpdateSlow(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;Lghcjvm/rts/Info;I)I",
        "forceDirectUpdateSlow");
    budgetAtMost(thunk,
        "forceApplySingleEntrySlow(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk$SingleEntry;Lghcjvm/rts/Info;I)I",
        "forceApplySingleEntrySlow");
    check("w42c-present-forceApplyUpdateSlow",
        thunk.get(
                "forceApplyUpdateSlow(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;Lghcjvm/rts/Thunk;Lghcjvm/rts/Info;I)I")
            != null,
        "no forceApplyUpdateSlow");
    // Pap saturation arms and installer: every saturated apply inlines.
    budgetAtMost(pap, "apply1W(Lghcjvm/rts/Fiber;J)I", "apply1W");
    budgetAtMost(pap, "apply1R(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I", "apply1R");
    budgetAtMost(pap, "apply2WW(Lghcjvm/rts/Fiber;JJ)I", "apply2WW");
    budgetAtMost(pap, "apply2RR(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I",
        "apply2RR");
    budgetAtMost(pap, "apply2WR(Lghcjvm/rts/Fiber;JLjava/lang/Object;)I", "apply2WR");
    budgetAtMost(pap, "apply2RW(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I", "apply2RW");
    budgetAtMost(pap, "installCaptures(Lghcjvm/rts/Fiber;)V", "installCaptures");
    budgetAtMost(pap, "enter(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap$Saturated;)I", "pap-enter");
    budgetAtMost(pap, "enterWithWord(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;J)I", "enterWithWord");
    // Devirtualized lane counts: small enough to inline at every heat.
    budgetAtMost(apply, "wordCountOf(Lghcjvm/rts/Pap;)I", "wordCountOf");
    budgetAtMost(apply, "refCountOf(Lghcjvm/rts/Pap;)I", "refCountOf");
    // Apply force-then-saturate wrappers: thin enough to inline.
    budgetAtMost(apply,
        "enterThenApplyWord(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;J)I", "enterThenApplyWord");
    budgetAtMost(apply,
        "enterThenApplyRef(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;Ljava/lang/Object;)I",
        "enterThenApplyRef");
    budgetAtMost(apply,
        "enterThenApplyVoid(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;)I", "enterThenApplyVoid");
    // Dispatch-turn detach keeps its fast prefix inline.
    budgetAtMost(fib, "saveAndUnmount()V", "saveAndUnmount");
  }

  // ------------------------------------------------- regression: dispatch

  private static void dispatchPins() throws Exception {
    // Hot loops never run bodies themselves: all body steps dispatch out.
    check("w42c-hot-no-runner", countInvokes(
        Thunk.class, "forceDirect", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") == 0,
        "forceDirect runs bodies inline");
    check("w42c-apply-hot-no-runner", countInvokes(
        Thunk.class, "forceForApplyDirect", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") == 0,
        "forceForApplyDirect runs bodies inline");
    // The Pass 3 trampoline dispatches to both halves and runs nothing.
    check("w42c-trampoline-dispatches", countInvokes(
        Thunk.class, "forceDirectBodySlow", "ghcjvm/rts/Thunk", "forceDirectSingleEntrySlow") > 0
        && countInvokes(
            Thunk.class, "forceDirectBodySlow", "ghcjvm/rts/Thunk", "forceDirectUpdateSlow") > 0,
        "trampoline does not dispatch to both halves");
    check("w42c-trampoline-no-runner", countInvokes(
        Thunk.class, "forceDirectBodySlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") == 0,
        "trampoline runs bodies inline");
    // Both arm halves run bodies (the pre-split single-helper behavior,
    // preserved per arm).
    check("w42c-se-runs", countInvokes(
        Thunk.class, "forceDirectSingleEntrySlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue")
        > 0, "SingleEntry half lost its body run");
    check("w42c-update-runs", countInvokes(
        Thunk.class, "forceDirectUpdateSlow", "ghcjvm/rts/Thunk", "runBodyBoundedContinue") > 0,
        "updating half lost its body run");
    // Hot loops still delegate body arms through the trampoline entry point.
    check("w42c-hot-delegates-body", countInvokes(
        Thunk.class, "forceDirect", "ghcjvm/rts/Thunk", "forceDirectBodySlow") > 0,
        "forceDirect does not delegate body arms");
    // Pap arms read lane counts through the sealed tableswitch, never a
    // megamorphic virtual: the six saturating arms call the Apply readers.
    String[] arms = {"apply1W", "apply1R", "apply2WW", "apply2RR", "apply2WR", "apply2RW"};
    for (String arm : arms) {
      check("w42c-" + arm + "-devirtualized", countInvokes(
          Pap.class, arm, "ghcjvm/rts/Apply", "wordCountOf") > 0
          && countInvokes(Pap.class, arm, "ghcjvm/rts/Apply", "refCountOf") > 0,
          arm + " does not read counts through Apply");
      check("w42c-" + arm + "-no-virtual-counts", countInvokes(
          Pap.class, arm, "ghcjvm/rts/Pap", "wordCount") == 0
          && countInvokes(Pap.class, arm, "ghcjvm/rts/Pap", "refCount") == 0,
          arm + " still calls megamorphic virtual counts");
    }
    // The N-backed bulk install lives out of line so the jump table fits.
    check("w42c-install-delegates-slow", countInvokes(
        Pap.class, "installCaptures", "ghcjvm/rts/Pap", "installCapturesSlow") > 0,
        "installCaptures does not delegate the N-backed arm");
  }

  // ------------------------------------------------------- positive: smoke

  private static void semanticSmoke() {
    // Pre-published Con: synchronous MIN_VALUE in fast mode with the return
    // frame popped, clean decline otherwise (Wave32A gate contract).
    {
      Con con = oneWordCon("settled");
      Thunk root = updatingThunk(con);
      root.publish(con);
      Fiber f = fiber();
      f.r[0] = root;
      int depthBefore = f.stackDepthRefs();
      int st = forceCase(f, root);
      if (FAST_RUNTIME) {
        check("w42c-settled-con", st == Integer.MIN_VALUE && f.r[0] == con
            && f.stackDepthRefs() == depthBefore && grantReleased(f), "st=" + st);
      } else {
        check("w42c-settled-con-decline", st == Abi.ENTER && f.r[0] == root
            && grantReleased(f), "st=" + st);
      }
    }
    // Body runs need the direct-force gates: fast mode only (same gate as
    // the Wave42 budget checks).
    if (!FAST_RUNTIME) {
      check("w42c-bodies-skip-nonfast", true, "body runs need FAST_RUNTIME gates");
    } else {
      // SingleEntry through the trampoline: env cleared, Con fast return.
      {
        Con con = oneWordCon("single");
        Thunk root = singleEntryThunk(con);
        Fiber f = fiber();
        f.r[0] = root;
        int depthBefore = f.stackDepthRefs();
        int st = forceCase(f, root);
        check("w42c-single-con", st == Integer.MIN_VALUE && f.r[0] == con
            && f.stackDepthRefs() == depthBefore && grantReleased(f), "st=" + st);
      }
      // Ordinary updating thunk through the trampoline: claim, run,
      // publish, Con fast return.
      {
        Con con = oneWordCon("update");
        Thunk root = updatingThunk(con);
        Fiber f = fiber();
        f.r[0] = root;
        int depthBefore = f.stackDepthRefs();
        int st = forceCase(f, root);
        check("w42c-update-con", st == Integer.MIN_VALUE && f.r[0] == con
            && f.stackDepthRefs() == depthBefore && grantReleased(f)
            && root.stateAcquire() == Thunk.INDIRECTION, "st=" + st);
      }
      // SingleEntry chaining into an updating thunk: the chain step crosses
      // from the SingleEntry half back through the hot loop into the
      // updating half and still resolves synchronously.
      {
        Con con = oneWordCon("singlechain");
        Thunk leaf = updatingThunk(con);
        Thunk root = singleEntryThunk(leaf);
        Fiber f = fiber();
        f.r[0] = root;
        int depthBefore = f.stackDepthRefs();
        int st = forceCase(f, root);
        check("w42c-single-chain", st == Integer.MIN_VALUE && f.r[0] == con
            && f.stackDepthRefs() == depthBefore && grantReleased(f), "st=" + st);
      }
    }
    // Flat Pap saturation still installs lanes through the tableswitch
    // counts (both modes; only the fuel debit differs).
    {
      Info fun = Info.blockWithFormal(new DoneCode("w42c-f"), 0, Abi.FUNCTION,
          "w42c-f", 1, 0, 1, 0, 0);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply1W(f, 7L);
      boolean ok = (FAST_RUNTIME
          ? st == Abi.CONTINUE && f.fuel == fuelBefore - 1
          : st == Abi.CONTINUE && f.fuel == fuelBefore)
          && f.next == fun && f.w[0] == 7L;
      check("w42c-flat-saturation", ok, "status=" + st);
    }
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------------ negative: refuse

  private static void refusals() throws Exception {
    // Measurement of a missing method fails closed: absent, never a crash
    // or a bogus zero.
    Map<String, Integer> thunk = codeLengths(Thunk.class);
    check("w42c-measure-absent", thunk.get("noSuchMethod()V") == null
        && thunk.get("forceDirectBodySlow()V") == null, "phantom measurement");
    // A null scrutinee declines deterministically: no grant taken, no NPE.
    {
      Fiber f = fiber();
      int st = forceCase(f, null);
      // The pushed return frame stays for the dispatcher to pop (same as
      // every decline path); only the grant discipline is asserted here.
      check("w42c-null-decline", st == Abi.ENTER && f.r[0] == null
          && grantReleased(f), "st=" + st);
    }
    // A disturbed stack resolves deterministically with the grant released.
    {
      Con con = oneWordCon("disturbed");
      Thunk root = updatingThunk(con);
      root.publish(con);
      Fiber f = fiber();
      Info ret = ApplyFrame.voidFrame();
      if (!f.reserve(0, 2)) {
        throw new IllegalStateException("reserve failed");
      }
      f.pushInfo(ret);
      f.pushInfo(ApplyFrame.voidFrame());
      int st = Thunk.forceDirect(f, root, ret, f.stackDepthRefs() - 1);
      // Fast mode: settled values propagate through the disturbed stack
      // with RETURN (Wave32A contract, same as w42b-disturbed). Default
      // mode declines at the direct-force gate. Either way the outcome is
      // deterministic, the grant is released, and nothing leaks.
      if (FAST_RUNTIME) {
        check("w42c-disturbed-decline", st == Abi.RETURN && f.r[0] == con
            && grantReleased(f), "st=" + st);
      } else {
        check("w42c-disturbed-decline", st == Abi.ENTER && grantReleased(f),
            "st=" + st);
      }
    }
    // Unknown callees count zero invocations instead of throwing.
    check("w42c-unknown-invokes-zero", countInvokes(
        Thunk.class, "forceDirect", "ghcjvm/rts/Thunk", "noSuchHelper") == 0,
        "phantom invoke count");
  }
}
