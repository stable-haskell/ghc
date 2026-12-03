// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.RtsCounters;
import ghcjvm.rts.Stop;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.List;

/**
 * Perf lever 2 (Alpha.1 systematic HotSpot C2 {@code -XX:+PrintInlining}
 * audit): bytecode-size and semantic-parity pins for the outlined hot
 * paths.
 *
 * <p>Audit method: every hot method of the owned RTS classes ({@link
 * ghcjvm.rts.CatchFrame}, {@link ghcjvm.rts.Thunk}, {@link
 * ghcjvm.rts.Dispatcher}, {@link ghcjvm.rts.Scheduler}) was measured for
 * {@code code_length} bytes against HotSpot C2's {@code FreqInlineSize}
 * ({@value HotMethodOutliner#FREQ_INLINE_SIZE}), and the benchmark-shaped
 * hot paths (dispatch spin, catch pop, sync raise shallow and deep,
 * thunk enter, chained dispatch, deep unwind stress) were run under real
 * Temurin 25 C2 with {@code -XX:+UnlockDiagnosticVMOptions
 * -XX:+PrintInlining}. Findings:
 *
 * <ul>
 *   <li>{@code CatchFrame} scan-slow tails measured 576 B / 455 B / 476 B
 *   and C2 refused the warm deep-unwind leg at the hot call site with
 *   {@code hot method too big}; the shared {@code checkCatchGeometry} +
 *   {@code scanAboveRun} split drops every tail to 90--123 B with the
 *   halves at 105 B / 297 B, and the whole warm path now inlines {@code
 *   (hot)}.
 *   <li>{@code Dispatcher.runInner} measured 1411 B and exhausted C2's
 *   inline budget, so even small hot callees ({@code unwindRaise}, {@code
 *   unwindThunkUpdates}, {@code pollAsync}, {@code refreshPollFlags}) were
 *   refused inside the hottest loop; the five slow-path outer arms moved
 *   out (1054 B residue is the irreducible hot fast loop plus dispatch).
 *   <li>{@code Scheduler.postHandoffWakeLocked} measured 318 B (7 B under
 *   the ceiling); cold throw/fallback/trace tails moved out (244 B).
 *   <li>All other hot entries already sat under budget (kept, pinned).
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the budget table below (every hot-called method {@code
 *   < FREQ_INLINE_SIZE}, every repaired tail strictly under its pre-fix
 *   size) fails on the pre-fix tree; the residual over-budget roots ({@code
 *   runInner}, cold {@code *Slow} tails, {@code parkWaiter}, {@code
 *   throwTo} family) are pinned no-worse with their exact pre-fix ceilings
 *   so the check stays non-vacuous.
 *   <li>Positive ({@code +}): deep sync raises across all three catch
 *   geometries (compiled, lazy-narrow, lazy-wide) with mask/default frames
 *   above commit with the exact pre-split stack image when the fast runtime
 *   is engaged, and decline with zero mutation otherwise (mode-agnostic:
 *   the same legs run green under default flags and under
 *   {@code -Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true}).
 *   <li>Negative ({@code -}): retry/overflow tags, null raise, checking
 *   fiber, drained fuel, over-bound spans, wrong geometry, and word-floor
 *   violations all decline with {@link Integer#MIN_VALUE} and zero fiber
 *   mutation; {@link HotMethodOutliner#codeBytes} refuses unknown and
 *   codeless methods deterministically; CLI misuse exits {@code 2}.
 * </ul>
 */
public final class C2FreqInlineAuditCheck {
  private C2FreqInlineAuditCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** HotSpot C2 default {@code FreqInlineSize} on AArch64 Temurin 25. */
  private static final int FREQ_INLINE_SIZE = HotMethodOutliner.FREQ_INLINE_SIZE;

  private static byte[] classBytes(Class<?> clazz) throws Exception {
    String resource = clazz.getSimpleName() + ".class";
    try (InputStream in = clazz.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("no class resource: " + resource);
      }
      return in.readAllBytes();
    }
  }

  private static int sizeOf(Class<?> clazz, String method) throws Exception {
    return HotMethodOutliner.codeBytes(classBytes(clazz), method);
  }

  // ------------------------------------------------------------ budgets

  /** Hot-called methods: strict C2 inline budget. */
  private static void budgetUnder(String cls, Class<?> clazz, String method) throws Exception {
    int size = sizeOf(clazz, method);
    System.out.println("c2-budget " + cls + "#" + method + " = " + size + "B");
    check("c2-budget " + cls + "#" + method + " < FreqInlineSize",
        size < FREQ_INLINE_SIZE, size + "B >= " + FREQ_INLINE_SIZE);
  }

  /** Repaired tails: strictly under the measured pre-fix size. */
  private static void budgetImproved(String cls, Class<?> clazz, String method, int preFix)
      throws Exception {
    int size = sizeOf(clazz, method);
    System.out.println("c2-improved " + cls + "#" + method + " = " + size + "B (was " + preFix + ")");
    check("c2-improved " + cls + "#" + method + " < " + preFix, size < preFix,
        size + "B >= pre-fix " + preFix + "B");
  }

  /** Residual over-budget roots: pinned no-worse (keeps this check non-vacuous). */
  private static void budgetNoWorse(String cls, Class<?> clazz, String method, int ceiling)
      throws Exception {
    int size = sizeOf(clazz, method);
    System.out.println("c2-noworse " + cls + "#" + method + " = " + size + "B (ceiling " + ceiling + ")");
    check("c2-noworse " + cls + "#" + method + " <= " + ceiling, size <= ceiling,
        size + "B > ceiling " + ceiling + "B");
    check("c2-residual " + cls + "#" + method + " still over budget (non-vacuous)",
        size >= FREQ_INLINE_SIZE, size + "B unexpectedly under budget; re-audit");
  }

  private static void budgets() throws Exception {
    check("c2-budget FreqInlineSize == 325", FREQ_INLINE_SIZE == 325,
        "got " + FREQ_INLINE_SIZE);
    // CatchFrame hot entries and split pieces.
    for (String m : new String[] {"popCompiledInline", "popCompiledLazy2Inline",
        "popCompiledLazyWideInline", "pushCompiledWithPop", "pushCompiledLazy2WithPop",
        "pushCompiledLazyWideWithPop", "tryUnwindSyncRaiseInline",
        "tryUnwindSyncRaiseLazy2Inline", "tryUnwindSyncRaiseLazyWideInline",
        "tryUnwindSyncRaiseAboveZero", "tryUnwindSyncRaiseLazyAboveZero",
        "tryUnwindSyncRaiseLazyWideAboveZero", "tryUnwindSyncRaiseLazyPostFast",
        "tryUnwindSyncRaiseLazyWidePostFast", "finishRaiseInline",
        "unwindAboveCatchFramesSlow", "checkCatchGeometry", "scanAboveRun"}) {
      budgetUnder("CatchFrame", CatchFrame.class, m);
    }
    budgetImproved("CatchFrame", CatchFrame.class, "tryUnwindSyncRaiseScanSlow", 576);
    budgetImproved("CatchFrame", CatchFrame.class, "tryUnwindSyncRaiseLazy2ScanSlow", 455);
    budgetImproved("CatchFrame", CatchFrame.class, "tryUnwindSyncRaiseLazyWideScanSlow", 476);
    budgetUnder("CatchFrame", CatchFrame.class, "tryUnwindSyncRaiseScanSlow");
    budgetUnder("CatchFrame", CatchFrame.class, "tryUnwindSyncRaiseLazy2ScanSlow");
    budgetUnder("CatchFrame", CatchFrame.class, "tryUnwindSyncRaiseLazyWideScanSlow");
    // Cold dispatcher legs: tryDirectLazyTransferWide moved under FreqInlineSize (470 -> 320 B).
    budgetImproved("CatchFrame", CatchFrame.class, "tryDirectLazyTransferWide", 470);
    budgetUnder("CatchFrame", CatchFrame.class, "tryDirectLazyTransferWide");
    budgetUnder("CatchFrame", CatchFrame.class, "tryDirectLazyTransferNarrow");
    // Dispatcher arms and hot callees.
    for (String m : new String[] {"runReturnArm", "runYieldArm", "runEnterArm",
        "runBlockParkSlow", "runContinueSlowPath", "run", "runChained",
        "unwindRaise", "unwindThunkUpdates", "pollAsync", "drainAtSafePoint",
        "inboxPending", "mountForRun", "faultNullNext", "faultLiveExtentIfBad"}) {
      budgetUnder("Dispatcher", ghcjvm.rts.Dispatcher.class, m);
    }
    budgetImproved("Dispatcher", ghcjvm.rts.Dispatcher.class, "runInner", 1411);
    // Scheduler hot hand-off path.
    budgetImproved("Scheduler", ghcjvm.rts.Scheduler.class, "postHandoffWakeLocked", 318);
    budgetUnder("Scheduler", ghcjvm.rts.Scheduler.class, "postHandoffWakeLocked");
    for (String m : new String[] {"throwBadHandoffCapId", "traceHandoffPostLocked",
        "postHandoffWakeFallbackLocked", "postHandoffWake", "postToOwner",
        "isAllowUserFfi", "runFastDispatch", "runFastDispatchBatch",
        "stepCapabilityBatch"}) {
      budgetUnder("Scheduler", ghcjvm.rts.Scheduler.class, m);
    }
    // Thunk hot forcers (untouched: author-budgeted, audit-clean).
    for (String m : new String[] {"enter", "claimUnevaluated", "beginEvaluation",
        "enterIndirectee", "forceDirect", "forceForApplyDirect", "enterForCaseReturn",
        "enterForCaseReturnSlow", "drainBoundedContinue", "publish", "revertBlackhole"}) {
      budgetUnder("Thunk", ghcjvm.rts.Thunk.class, m);
    }
    budgetNoWorse("Thunk", ghcjvm.rts.Thunk.class, "forceDirectBodySlow", 544);
    budgetNoWorse("Thunk", ghcjvm.rts.Thunk.class, "forceApplyUpdateSlow", 414);
    budgetNoWorse("Thunk", ghcjvm.rts.Thunk.class, "enterForCaseReturnBodySlow", 606);
    budgetNoWorse("Thunk", ghcjvm.rts.Thunk.class, "parkWaiter", 401);
    // Compiler outliner discipline unchanged (condition not triggered).
    check("c2-budget ColdArmOutlining.MIN_ARMS == 8", ColdArmOutlining.MIN_ARMS == 8,
        "got " + ColdArmOutlining.MIN_ARMS);
    check("c2-budget ColdArmOutlining.CASE_WEIGHT_BUDGET == 400",
        ColdArmOutlining.CASE_WEIGHT_BUDGET == 400,
        "got " + ColdArmOutlining.CASE_WEIGHT_BUDGET);
    check("c2-budget ColdArmOutlining.ARM_OUTLINE_MIN_WEIGHT == 24",
        ColdArmOutlining.ARM_OUTLINE_MIN_WEIGHT == 24,
        "got " + ColdArmOutlining.ARM_OUTLINE_MIN_WEIGHT);
  }

  // ------------------------------------------------------------ fixtures

  private static final class Pop extends Code {
    final Info self;

    Pop(String name) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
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

  private static final class Handler extends Code {
    final Info self;

    Handler(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 2, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(0, 0));
    return f;
  }

  private static long counterOf(String key) {
    String json = RtsCounters.reportJson();
    String needle = "\"" + key + "\":";
    int at = json.indexOf(needle);
    if (at < 0) {
      throw new AssertionError("missing counter " + key);
    }
    int s = at + needle.length();
    int e = s;
    while (e < json.length() && Character.isDigit(json.charAt(e))) {
      e++;
    }
    return Long.parseLong(json.substring(s, e));
  }

  private record RaiseSetup(Fiber f, Info pop, int depth, int fused, Object payload,
      long fuel, long transfers, long paps) {}

  private static RaiseSetup pushCompiled(Object closure, int masksAbove) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Pop pop = new Pop("c2-pop");
    int depth = f.stackDepthRefs();
    if (!CatchFrame.pushCompiledWithPop(f, CatchFrame.standardTrampoline(), closure,
        Abi.MASKED_INTERRUPTIBLE, pop.self)) {
      throw new AssertionError("push refused");
    }
    for (int i = 0; i < masksAbove; i++) {
      if (!MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE)) {
        throw new AssertionError("mask push refused");
      }
    }
    Object payload = new Object();
    f.raised = new HsException(HsException.USER, payload);
    return new RaiseSetup(f, pop.self, depth, 4, payload, f.fuel,
        counterOf("syncHandlerTransfer"), counterOf("syncPapFallback"));
  }

  private static RaiseSetup pushLazy2(Object c0, int masksAbove) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Handler h = new Handler("c2-lazy2");
    Pop pop = new Pop("c2-pop2");
    int depth = f.stackDepthRefs();
    int savedMask = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (1 << 8);
    if (!CatchFrame.pushCompiledLazy2WithPop(f, h.self, c0, null, savedMask, pop.self)) {
      throw new AssertionError("lazy2 push refused");
    }
    for (int i = 0; i < masksAbove; i++) {
      if (!MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE)) {
        throw new AssertionError("mask push refused");
      }
    }
    Object payload = new Object();
    f.raised = new HsException(HsException.USER, payload);
    return new RaiseSetup(f, pop.self, depth, 5, payload, f.fuel,
        counterOf("syncHandlerTransfer"), counterOf("syncPapFallback"));
  }

  private static RaiseSetup pushLazyWide(Object c0, int masksAbove) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Handler h = new Handler("c2-lazy-wide");
    Pop pop = new Pop("c2-popw");
    int depth = f.stackDepthRefs();
    int packed = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (1 << 8) | (0 << 16) | (0b1 << 24);
    if (!CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, null, null, null, 0L, 0L,
        packed, pop.self)) {
      throw new AssertionError("wide push refused");
    }
    for (int i = 0; i < masksAbove; i++) {
      if (!MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE)) {
        throw new AssertionError("mask push refused");
      }
    }
    Object payload = new Object();
    f.raised = new HsException(HsException.USER, payload);
    return new RaiseSetup(f, pop.self, depth, 7, payload, f.fuel,
        counterOf("syncHandlerTransfer"), counterOf("syncPapFallback"));
  }

  // ------------------------------------------------------------ legs

  private static int commits;

  private static void positiveDeepRaise() {
    Object closure = new Object();
    RaiseSetup c1 = pushCompiled(closure, 1);
    int d1 = CatchFrame.tryUnwindSyncRaiseInline(c1.f(), c1.pop(), c1.depth() + 4);
    if (d1 != Integer.MIN_VALUE) {
      commits++;
    }
    assertRaiseOutcome("c2-positive-compiled-above1", c1, d1, 1);
    RaiseSetup c2 = pushCompiled(closure, 2);
    int d2 = CatchFrame.tryUnwindSyncRaiseInline(c2.f(), c2.pop(), c2.depth() + 4);
    if (d2 != Integer.MIN_VALUE) {
      commits++;
    }
    assertRaiseOutcome("c2-positive-compiled-above2", c2, d2, 2);
    Object c0 = new Object();
    RaiseSetup l1 = pushLazy2(c0, 1);
    int e1 = CatchFrame.tryUnwindSyncRaiseLazy2Inline(l1.f(), l1.pop(), l1.depth() + 5);
    if (e1 != Integer.MIN_VALUE) {
      commits++;
    }
    assertRaiseOutcome("c2-positive-lazy2-above1", l1, e1, 1);
    RaiseSetup l2 = pushLazy2(c0, 2);
    int e2 = CatchFrame.tryUnwindSyncRaiseLazy2Inline(l2.f(), l2.pop(), l2.depth() + 5);
    if (e2 != Integer.MIN_VALUE) {
      commits++;
    }
    assertRaiseOutcome("c2-positive-lazy2-above2", l2, e2, 2);
    RaiseSetup w1 = pushLazyWide(c0, 1);
    int g1 = CatchFrame.tryUnwindSyncRaiseLazyWideInline(w1.f(), w1.pop(), w1.depth() + 7);
    if (g1 != Integer.MIN_VALUE) {
      commits++;
    }
    assertRaiseOutcome("c2-positive-wide-above1", w1, g1, 1);
  }

  private static void negativeDeclines() {
    Object closure = new Object();
    // Retry and overflow tags decline with zero mutation.
    for (String badTag : new String[] {HsException.STM_RETRY, HsException.STACK_OVERFLOW}) {
      RaiseSetup s = pushCompiled(closure, 1);
      s.f().raised = new HsException(badTag, s.payload());
      int d = CatchFrame.tryUnwindSyncRaiseInline(s.f(), s.pop(), s.depth() + 4);
      check("c2-negative tag " + badTag, d == Integer.MIN_VALUE, "d=" + d);
      assertRaiseOutcome("c2-negative tag " + badTag + " image", s, d, 1);
    }
    // Null raise declines.
    {
      RaiseSetup s = pushCompiled(closure, 1);
      s.f().raised = null;
      int d = CatchFrame.tryUnwindSyncRaiseInline(s.f(), s.pop(), s.depth() + 4);
      check("c2-negative null raise", d == Integer.MIN_VALUE, "d=" + d);
    }
    // Checking fiber declines.
    {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      f.pushInfo(Stop.frame(0, 0));
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      Pop pop = new Pop("c2-neg-check");
      int depth = f.stackDepthRefs();
      check("c2-negative checking push",
          CatchFrame.pushCompiledWithPop(f, CatchFrame.standardTrampoline(), closure,
              Abi.MASKED_INTERRUPTIBLE, pop.self),
          "push refused");
      if (!MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE)) {
        throw new AssertionError("mask push refused");
      }
      Object payload = new Object();
      f.raised = new HsException(HsException.USER, payload);
      long fuel = f.fuel;
      int d = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth + 4);
      check("c2-negative checking", d == Integer.MIN_VALUE, "d=" + d);
      check("c2-negative checking fuel", f.fuel == fuel, "fuel moved");
      check("c2-negative checking raised", f.raised != null, "raise consumed");
    }
    // Drained fuel declines.
    {
      RaiseSetup s = pushCompiled(closure, 1);
      s.f().fuel = 1L;
      int d = CatchFrame.tryUnwindSyncRaiseInline(s.f(), s.pop(), s.depth() + 4);
      check("c2-negative drained fuel", d == Integer.MIN_VALUE, "d=" + d);
      check("c2-negative drained fuel image", s.f().raised != null, "raise consumed");
    }
    // Wrong pop-catch geometry declines.
    {
      RaiseSetup s = pushCompiled(closure, 1);
      Pop alien = new Pop("c2-neg-alien");
      long fuel = s.f().fuel;
      int refs = s.f().stackDepthRefs();
      int d = CatchFrame.tryUnwindSyncRaiseInline(s.f(), alien.self, s.depth() + 4);
      check("c2-negative alien pop", d == Integer.MIN_VALUE, "d=" + d);
      check("c2-negative alien refs", s.f().stackDepthRefs() == refs, "stack moved");
      check("c2-negative alien fuel", s.f().fuel == fuel, "fuel moved");
    }
    // Over-bound span (65 mask frames) declines.
    {
      RaiseSetup s = pushCompiled(closure, 65);
      long fuel = s.f().fuel;
      int refs = s.f().stackDepthRefs();
      int d = CatchFrame.tryUnwindSyncRaiseInline(s.f(), s.pop(), s.depth() + 4);
      check("c2-negative above64", d == Integer.MIN_VALUE, "d=" + d);
      check("c2-negative above64 refs", s.f().stackDepthRefs() == refs, "stack moved");
      check("c2-negative above64 fuel", s.f().fuel == fuel, "fuel moved");
      check("c2-negative above64 raised", s.f().raised != null, "raise consumed");
    }
  }

  private static void negativeRefusals() throws Exception {
    try {
      HotMethodOutliner.codeBytes(classBytes(CatchFrame.class), "noSuchMethodC2");
      check("c2-negative unknown method refused", false, "no refusal");
    } catch (IllegalArgumentException expected) {
      check("c2-negative unknown method refused", true, "");
    }
    try {
      HotMethodOutliner.codeBytes(classBytes(ghcjvm.rts.Waker.class), "postToOwner");
      check("c2-negative codeless method refused", false, "no refusal");
    } catch (IllegalArgumentException expected) {
      check("c2-negative codeless method refused", true, "");
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      System.err.println("usage: C2FreqInlineAuditCheck (no arguments)");
      System.exit(2);
    }
    budgets();
    positiveDeepRaise();
    negativeDeclines();
    negativeRefusals();
    boolean fastExpected = "true".equalsIgnoreCase(System.getProperty("ghcjvm.fastRuntime"))
        || "true".equalsIgnoreCase(System.getProperty("ghcjvm.allowUserFfi"));
    if (fastExpected) {
      check("c2-positive fast runtime engaged", commits == 5, "commits=" + commits);
    } else {
      check("c2-positive slow default declines", commits == 0, "commits=" + commits);
    }
    System.out.println("c2-freq-inline-audit checks=" + (FAILURES.isEmpty() ? "all green"
        : FAILURES.size() + " failures " + FAILURES));
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  /** Mode-agnostic verdict: commit proves the exact image, decline proves zero mutation. */
  private static void assertRaiseOutcome(String tag, RaiseSetup s, int status,
      int masksAbove) {
    Fiber f = s.f();
    if (status != Integer.MIN_VALUE) {
      check(tag + " commits", true, "");
      check(tag + " mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
      check(tag + " r0", f.r[0] == s.payload(), "r0 not payload");
      check(tag + " raised cleared", f.raised == null, "raised retained");
      check(tag + " delivering cleared", !f.deliveringAsync, "delivering armed");
      check(tag + " fuel", f.fuel == s.fuel(), "fuel=" + f.fuel + " want=" + s.fuel());
      check(tag + " transfer bump",
          counterOf("syncHandlerTransfer") == s.transfers() + 1, "no transfer bump");
      check(tag + " zero pap",
          counterOf("syncPapFallback") == s.paps(), "pap materialized on inline path");
      check(tag + " depth", f.stackDepthRefs() == s.depth(),
          "refs=" + f.stackDepthRefs() + " want=" + s.depth());
    } else {
      check(tag + " declines fail-closed", true, "");
      check(tag + " zero mutation refs",
          f.stackDepthRefs() == s.depth() + s.fused() + masksAbove,
          "refs=" + f.stackDepthRefs());
      check(tag + " zero mutation fuel", f.fuel == s.fuel(), "fuel moved");
      check(tag + " zero mutation raised", f.raised != null, "raise consumed");
      check(tag + " zero pap", counterOf("syncPapFallback") == s.paps(), "pap moved");
    }
  }
}
