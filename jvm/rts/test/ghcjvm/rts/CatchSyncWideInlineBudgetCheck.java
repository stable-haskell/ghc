// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * P0 check for the {@code perf/catch-unwind-sync-opt} slice (See Note
 * [Direct-leg gate and wide dispatch budget] in {@link CatchFrame}).
 *
 * <p>The wide direct-transfer entry ({@code tryDirectLazyTransferWide}, 470 B
 * pre-split) declined HotSpot C2 inlining on the 3-ref bracket shape that
 * dominates {@code exception-catch-unwind} {@code sync}, and {@code
 * unwindLazyWide} sat exactly at {@code FreqInlineSize} (325 B). The slice
 * shares the three cold-dispatcher direct-leg gates in {@code
 * canTakeDirectLeg} and moves the wide 7-way worker dispatch verbatim to
 * {@code invokeWideDirectWorker}, so every hot fast-path method fits the C2
 * inline budget with zero verdict change.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_catch_unwind_sync_opt_triad.py}):
 *
 * <ul>
 *   <li>regression: the repair-site pins (the shared {@code canTakeDirectLeg}
 *       predicate, the {@code invokeWideDirectWorker} move, the
 *       Note/See-Note pair), the C2 budget pins (every hot fast-path method
 *       {@code <= 325} B, measured from the compiled class bytes), the
 *       frozen-file freeze (CatchRetryFrame/CatchStmFrame/StmCatchOps plus
 *       Scheduler/Fiber/MVar/StmTxn/Thunk and Apply/Linker/Info untouched —
 *       enforced by the triad's diff scope), no new flags, and no
 *       benchmark/symbol special-casing.</li>
 *   <li>positive (+): valid behavior that must stay green — the covered wide
 *       shapes ({@code (1,1)}, {@code (0,1)}) and the narrow shape take the
 *       Pap-free direct leg (one worker hit, exact lanes, zero Pap, fuel -2);
 *       the shared gate agrees with the historical per-site order on a full
 *       flag/tag matrix; the armed-async (cancel-path) state takes the exact
 *       Pap-free install instead of the direct leg; ns/op reported live.</li>
 *   <li>negative (-): the shared gate refuses (checking, delivering, dirty
 *       poll, drained fuel, overflow tag, missing grant) with zero fiber
 *       mutation; the wide direct entry declines (null raise, retry/overflow
 *       tags, null or non-{@code FUNCTION} entry, out-of-envelope counts,
 *       uncovered scalar shape, closed drain, arity mismatch, missing worker)
 *       with zero fiber mutation; CLI misuse is refused.</li>
 * </ul>
 *
 * <p>CLI modes: no arguments run the full suite; a leg name runs one leg
 * ({@code sizes}, {@code direct}, {@code gate}, {@code cancel}, {@code neg},
 * {@code timing}, {@code tower}); any other argument list is refused with
 * exit code 2 and a usage message instead of running a degenerate
 * configuration. The single-install timing leg scales down under {@code -Xint};
 * every other leg runs in full there.
 */
public final class CatchSyncWideInlineBudgetCheck {
  private CatchSyncWideInlineBudgetCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String why, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  /** Compiled-style handler with scalar {@code $direct} workers. */
  public static final class DirectHandler extends Code {
    final Info self;
    int directHits;
    long seenW0;
    Object seenR0;
    Object seenR1;

    DirectHandler(String name, int label, int wordArgs, int refArgs) {
      self = Info.blockWithFormal(this, label, Abi.FUNCTION, name, wordArgs, refArgs,
          wordArgs + refArgs, 0, 0);
    }

    public int b41$direct(Fiber f, Object r0, Object r1) {
      directHits++;
      seenR0 = r0;
      seenR1 = r1;
      return Abi.CONTINUE;
    }

    public int b46$direct(Fiber f, long w0, Object r0) {
      directHits++;
      seenW0 = w0;
      seenR0 = r0;
      return Abi.CONTINUE;
    }

    public int b45$direct(Fiber f, long w0, Object r0, Object r1) {
      directHits++;
      seenW0 = w0;
      seenR0 = r0;
      seenR1 = r1;
      return Abi.CONTINUE;
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      if (label == 41) {
        return b41$direct(f, r0, r1);
      }
      return super.runDirectR2(label, f, r0, r1);
    }

    @Override
    public int runDirectW1R1(int label, Fiber f, long w0, Object r0) {
      if (label == 46) {
        return b46$direct(f, w0, r0);
      }
      return super.runDirectW1R1(label, f, w0, r0);
    }

    @Override
    public int runDirectW1R2(int label, Fiber f, long w0, Object r0, Object r1) {
      if (label == 45) {
        return b45$direct(f, w0, r0, r1);
      }
      return super.runDirectW1R2(label, f, w0, r0, r1);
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

  /** Synthetic handler: no {@code $direct} worker, always falls back. */
  static final class SynthHandler extends Code {
    final Info self;

    SynthHandler(String name, int wordArgs, int refArgs) {
      self = Info.blockWithFormal(this, 1, Abi.FUNCTION, name, wordArgs, refArgs,
          wordArgs + refArgs, 0, 0);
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

  private static Fiber fiber(boolean checking) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, checking);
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

  private static boolean isXint() {
    for (String arg : java.lang.management.ManagementFactory.getRuntimeMXBean()
        .getInputArguments()) {
      if (arg.equals("-Xint")) {
        return true;
      }
    }
    return false;
  }

  /**
   * Hot fast-path methods that must fit HotSpot C2 {@code FreqInlineSize}
   * (325 B), measured from the compiled class bytes (instruction sizes, not
   * source lines). Cold paths ({@code materializeLazyWidePap}, the retry
   * outlines, fault arms) are deliberately excluded: they run once per
   * cold trajectory and must never bloat the hot entries.
   */
  private static final String[][] HOT_METHODS = {
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseInline"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseLazy2Inline"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseLazyWideInline"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseScanSlow"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseLazy2ScanSlow"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseLazyWideScanSlow"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaisePostFast"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseLazyPostFast"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseLazyWidePostFast"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseAboveZero"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseLazyAboveZero"},
    {"ghcjvm.rts.CatchFrame", "tryUnwindSyncRaiseLazyWideAboveZero"},
    {"ghcjvm.rts.CatchFrame", "finishRaiseInline"},
    {"ghcjvm.rts.CatchFrame", "handlerArgument"},
    {"ghcjvm.rts.CatchFrame", "popCompiledInline"},
    {"ghcjvm.rts.CatchFrame", "popCompiledLazy2Inline"},
    {"ghcjvm.rts.CatchFrame", "popCompiledLazyWideInline"},
    {"ghcjvm.rts.CatchFrame", "pushCompiledWithPop"},
    {"ghcjvm.rts.CatchFrame", "pushCompiledLazy2WithPop"},
    {"ghcjvm.rts.CatchFrame", "pushCompiledLazyWideWithPop"},
    {"ghcjvm.rts.CatchFrame", "normalizedLazyWideWord"},
    {"ghcjvm.rts.CatchFrame", "tryDirectLazyTransferNarrow"},
    {"ghcjvm.rts.CatchFrame", "tryDirectLazyTransferWide"},
    {"ghcjvm.rts.CatchFrame", "canTakeDirectLeg"},
    {"ghcjvm.rts.CatchFrame", "invokeWideDirectWorker"},
    {"ghcjvm.rts.CatchFrame", "directHandlerTransfer"},
    {"ghcjvm.rts.CatchFrame", "installLazyNarrow"},
    {"ghcjvm.rts.CatchFrame", "tryInstallLazyWide"},
    {"ghcjvm.rts.CatchFrame", "pushMaskRestoreIfUnmasked"},
    {"ghcjvm.rts.CatchFrame", "checkCatchGeometry"},
    {"ghcjvm.rts.CatchFrame", "scanAboveRun"},
    {"ghcjvm.rts.CatchFrame", "unwindAboveCatchFramesSlow"},
    {"ghcjvm.rts.CatchFrame", "popFromReturnPoint"},
    {"ghcjvm.rts.CatchFrame", "unwindLazyArgument"},
    {"ghcjvm.rts.CatchFrame", "resolveRaiseArgument"},
    {"ghcjvm.rts.CatchFrame", "armBouncedHandlerPollSkip"},
    {"ghcjvm.rts.CatchFrame$Compiled", "unwind"},
    {"ghcjvm.rts.CatchFrame$Compiled", "unwindCompiledStandard"},
    {"ghcjvm.rts.CatchFrame$Compiled", "unwindLazy"},
    {"ghcjvm.rts.CatchFrame$Compiled", "unwindLazyWide"},
    {"ghcjvm.rts.CatchFrame$Compiled", "unwindLazyRetryCold"},
    {"ghcjvm.rts.CatchFrame$Compiled", "unwindLazyWideRetryCold"},
    {"ghcjvm.rts.CatchFrame$Compiled", "unwindLazyPopNarrow"},
    {"ghcjvm.rts.CatchFrame$Compiled", "unwindLazyPopWide"},
    {"ghcjvm.rts.CatchFrame$Compiled", "unwindLazyPopWideRefs"},
    {"ghcjvm.rts.CatchFrame", "unwindRetryCold"},
    {"ghcjvm.rts.CatchFrame", "installLegacyCold"},
    {"ghcjvm.rts.CatchFrame", "installWidePapCold"},
    {"ghcjvm.rts.CatchFrame", "isStandardCompiledTrampoline"},
    {"ghcjvm.rts.CatchFrame$Compiled", "resolveRtsExceptionCaf"},
    {"ghcjvm.rts.CatchFrame$Compiled", "refLane"},
  };

  /** Instruction bytes of a named method (max over overloads). */
  static int codeBytes(Class<?> cls, String name) throws Exception {
    String outer = cls.getName();
    String res;
    if (cls.getEnclosingClass() != null) {
      res = cls.getEnclosingClass().getSimpleName() + "$" + cls.getSimpleName() + ".class";
    } else {
      res = cls.getSimpleName() + ".class";
    }
    byte[] bytes;
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + outer);
      }
      bytes = in.readAllBytes();
    }
    java.lang.classfile.ClassModel cm = java.lang.classfile.ClassFile.of().parse(bytes);
    int best = -1;
    for (java.lang.classfile.MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      var code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      int len = code.get().elementList().stream()
          .mapToInt(e -> e instanceof java.lang.classfile.Instruction ins ? ins.sizeInBytes()
              : 0)
          .sum();
      best = Math.max(best, len);
    }
    if (best < 0) {
      throw new AssertionError("no code for " + outer + "#" + name);
    }
    return best;
  }

  private static void sizesLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String[] entry : HOT_METHODS) {
      Class<?> cls = Class.forName(entry[0]);
      int bytes = codeBytes(cls, entry[1]);
      check("size " + entry[0] + "#" + entry[1] + "=" + bytes, bytes <= 325);
      if (bytes > worst) {
        worst = bytes;
        worstName = entry[0] + "#" + entry[1];
      }
    }
    System.out.println("metric max-hot-bytes=" + worst + " (" + worstName + ")");
    check("sizes sane", worst > 0 && worst <= 325);
  }

  private static int packedWide(int refCount, int wordCount, int laneMask) {
    return (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (refCount << 8) | (wordCount << 16)
        | (laneMask << 24);
  }

  /**
   * Live FFI-packaging grant (startup snapshots agree with the live read
   * because this harness never toggles the properties itself). With the grant
   * the dispatcher takes the direct scalar transfer; without it (plain
   * default-flag launch) it takes the exact Pap-free install. Both install
   * the handler with zero Pap; only the worker-hit and fuel verdicts differ.
   */
  private static boolean liveGrant() {
    return Scheduler.isAllowUserFfi();
  }

  /** Positive (+): covered wide {@code (1,1)} installs Pap-free either way. */
  private static void positiveDirectWide11() {
    String tag = "positive-wide-11";
    boolean grant = liveGrant();
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    DirectHandler h = new DirectHandler("wib-11", 45, 1, 2);
    Pop pop = new Pop("wib-11pop");
    Object c0 = new Object();
    Object payload = new Object();
    long w0 = 0x1111111111111111L;
    int packed = packedWide(1, 1, 0b10);
    check(tag + " push", CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, null, null,
        null, w0, 0L, packed, pop.self));
    f.popR();
    long fuel0 = f.fuel;
    long p0 = counterOf("syncPapFallback");
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    check(tag + " status", st == Abi.CONTINUE);
    check(tag + " cleared", f.raised == null && !f.deliveringAsync);
    check(tag + " mask", f.mask == Abi.MASKED_INTERRUPTIBLE);
    check(tag + " zero pap", counterOf("syncPapFallback") == p0);
    if (grant) {
      check(tag + " engaged", h.directHits == 1);
      check(tag + " lanes", h.seenW0 == w0 && h.seenR0 == c0 && h.seenR1 == payload);
      check(tag + " registers", f.r[0] == null && f.r[1] == null);
      check(tag + " next", f.next == null);
      check(tag + " fuel", f.fuel == fuel0 - 2);
    } else {
      // Slow default: the exact Pap-free install (no direct worker, no fuel).
      check(tag + " installed", h.directHits == 0 && f.next == h.self);
      check(tag + " image", f.r[0] == c0 && f.r[1] == payload && f.w[0] == w0);
      check(tag + " fuel", f.fuel == fuel0);
    }
  }

  /** Positive (+): covered wide {@code (0,1)} installs Pap-free either way. */
  private static void positiveDirectWide01() {
    String tag = "positive-wide-01";
    boolean grant = liveGrant();
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    DirectHandler h = new DirectHandler("wib-01", 46, 1, 1);
    Pop pop = new Pop("wib-01pop");
    Object payload = new Object();
    long w0 = 0x2222222222222222L;
    int packed = packedWide(0, 1, 0b0);
    check(tag + " push", CatchFrame.pushCompiledLazyWideWithPop(f, h.self, null, null, null,
        null, w0, 0L, packed, pop.self));
    f.popR();
    long fuel0 = f.fuel;
    long p0 = counterOf("syncPapFallback");
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    check(tag + " status", st == Abi.CONTINUE);
    check(tag + " mask", f.mask == Abi.MASKED_INTERRUPTIBLE);
    check(tag + " zero pap", counterOf("syncPapFallback") == p0);
    if (grant) {
      check(tag + " engaged", h.directHits == 1);
      check(tag + " lanes", h.seenW0 == w0 && h.seenR0 == payload && h.seenR1 == null);
      check(tag + " fuel", f.fuel == fuel0 - 2);
    } else {
      check(tag + " installed", h.directHits == 0 && f.next == h.self);
      check(tag + " image", f.r[0] == payload && f.w[0] == w0);
      check(tag + " fuel", f.fuel == fuel0);
    }
  }

  /** Positive (+): narrow N1 agrees — same contract, zero Pap either way. */
  private static void positiveNarrowAgrees() {
    String tag = "positive-narrow-n1";
    boolean grant = liveGrant();
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    DirectHandler h = new DirectHandler("wib-n1", 41, 0, 2);
    Pop pop = new Pop("wib-n1pop");
    Object c0 = new Object();
    Object payload = new Object();
    int saved = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (1 << 8);
    check(tag + " push",
        CatchFrame.pushCompiledLazy2WithPop(f, h.self, c0, null, saved, pop.self));
    f.popR();
    long fuel0 = f.fuel;
    long p0 = counterOf("syncPapFallback");
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyFrame().code.unwind(f);
    check(tag + " status", st == Abi.CONTINUE);
    check(tag + " cleared", f.raised == null && !f.deliveringAsync);
    check(tag + " mask", f.mask == Abi.MASKED_INTERRUPTIBLE);
    check(tag + " zero pap", counterOf("syncPapFallback") == p0);
    if (grant) {
      check(tag + " engaged", h.directHits == 1);
      check(tag + " lanes", h.seenR0 == c0 && h.seenR1 == payload);
      check(tag + " fuel", f.fuel == fuel0 - 2);
    } else {
      check(tag + " installed", h.directHits == 0 && f.next == h.self);
      check(tag + " image", f.r[0] == c0 && f.r[1] == payload);
      check(tag + " fuel", f.fuel == fuel0);
    }
  }

  /**
   * Positive (+) gate matrix: the shared predicate agrees with the historical
   * per-site order on every flag/tag combination (the async-armed row is the
   * cancel-path guard: an armed {@code throwTo} must decline the direct leg).
   */
  private static void gateMatrix() {
    // Baseline open state.
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      Object payload = new Object();
      boolean open = CatchFrame.canTakeDirectLeg(f,
          new HsException(HsException.USER, payload), HsException.USER, true);
      check("gate open", open);
    }
    // One closed conjunct at a time; every refusal is pure (zero mutation).
    Object payload = new Object();
    HsException user = new HsException(HsException.USER, payload);
    // Missing grant.
    {
      Fiber f = fiber(false);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      boolean v = CatchFrame.canTakeDirectLeg(f, user, HsException.USER, false);
      check("gate grant", !v && f.fuel == fuel0 && f.stackDepthRefs() == refs0
          && f.stackDepthWords() == words0);
    }
    // Armed async delivery (the cancel-path decline).
    {
      Fiber f = fiber(false);
      f.deliveringAsync = true;
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      boolean v = CatchFrame.canTakeDirectLeg(f, user, HsException.USER, true);
      check("gate delivering", !v && f.fuel == fuel0 && f.stackDepthRefs() == refs0);
    }
    // Checking fiber.
    {
      Fiber f = fiber(true);
      long fuel0 = f.fuel;
      boolean v = CatchFrame.canTakeDirectLeg(f, user, HsException.USER, true);
      check("gate checking", !v && f.fuel == fuel0);
    }
    // Dirty poll word (queued throwTo observed at the boundary).
    {
      Fiber f = fiber(false);
      f.skipAsyncPoll = true;
      f.refreshPollFlags();
      long fuel0 = f.fuel;
      boolean v = CatchFrame.canTakeDirectLeg(f, user, HsException.USER, true);
      check("gate poll", !v && f.fuel == fuel0);
    }
    // Drained fuel.
    {
      Fiber f = fiber(false);
      f.fuel = 1L;
      boolean v = CatchFrame.canTakeDirectLeg(f, user, HsException.USER, true);
      check("gate fuel", !v && f.fuel == 1L);
    }
    // Control tags never take the direct leg.
    for (String bad : new String[] {HsException.STACK_OVERFLOW}) {
      Fiber f = fiber(false);
      HsException ex = new HsException(bad, payload);
      long fuel0 = f.fuel;
      boolean v = CatchFrame.canTakeDirectLeg(f, ex, bad, true);
      check("gate tag " + bad, !v && f.fuel == fuel0);
    }
    // Null raise with a null tag keeps the historical verdict (granted when
    // every other conjunct holds); the callers never pass it on the hot path.
    {
      Fiber f = fiber(false);
      boolean v = CatchFrame.canTakeDirectLeg(f, null, null, true);
      check("gate null raise", v);
    }
  }

  /**
   * Positive (+) cancel path: an armed async {@code throwTo} (pending queue
   * non-empty, poll word dirty) declines the direct scalar transfer and the
   * wide dispatcher leg falls through to the exact Pap-free install — the
   * handler still installs with zero Pap, only without the direct worker.
   */
  private static void cancelArmedInstall() {
    String tag = "cancel-armed";
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    DirectHandler h = new DirectHandler("wib-cancel", 45, 1, 2);
    Pop pop = new Pop("wib-cancelpop");
    Object c0 = new Object();
    Object payload = new Object();
    long w0 = 0x3333333333333333L;
    int packed = packedWide(1, 1, 0b10);
    check(tag + " push", CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, null, null,
        null, w0, 0L, packed, pop.self));
    f.popR();
    // Arm the cancel path: a queued throwTo the dispatcher must observe.
    f.enqueueAsync(new AsyncReq(1L, new HsException(HsException.USER, new Object()), "test"));
    f.refreshPollFlags();
    check(tag + " armed", f.pollFlags != 0);
    long p0 = counterOf("syncPapFallback");
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    check(tag + " status", st == Abi.CONTINUE);
    check(tag + " no direct", h.directHits == 0);
    check(tag + " installed", f.next == h.self);
    check(tag + " image", f.r[0] == c0 && f.r[1] == payload && f.w[0] == w0);
    check(tag + " zero pap", counterOf("syncPapFallback") == p0);
  }

  /** Negative (-): the wide direct entry declines with zero fiber mutation. */
  private static void negativeDeclines() {
    Object payload = new Object();
    // Retry and overflow tags decline without mutation.
    for (String badTag : new String[] {HsException.STM_RETRY, HsException.STACK_OVERFLOW}) {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("wib-neg-tag", 45, 1, 2);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, new Object(), null, null,
          null, 1L, 0L, 1, 1, 0b10, payload, new HsException(badTag, payload), badTag);
      check("negative tag " + badTag, s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    // Null raise, null entry, and non-FUNCTION entry decline.
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("wib-neg-null", 45, 1, 2);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, null, null, null, null, 0L,
          0L, 0, 0, 0, payload, null, null);
      check("negative null raise", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, null, null, null, null, null, 0L, 0L,
          0, 0, 0, payload, new HsException(HsException.USER, payload), HsException.USER);
      check("negative null entry", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      Pop pop = new Pop("wib-neg-kind");
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, pop.self, null, null, null, null, 0L,
          0L, 0, 0, 0, payload, new HsException(HsException.USER, payload),
          HsException.USER);
      check("negative bad kind", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    // Out-of-envelope counts decline before any mutation.
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("wib-neg-count", 45, 1, 2);
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, new Object(), null, null,
          null, 0L, 0L, 5, 0, 0b11111, payload,
          new HsException(HsException.USER, payload), HsException.USER);
      check("negative bad count", s == Integer.MIN_VALUE && f.fuel == fuel0
          && f.stackDepthRefs() == refs0 && f.stackDepthWords() == words0);
    }
    // Envelope-admissible but scalar-uncovered shape declines with zero
    // mutation (the grant is never taken).
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("wib-neg-uncovered", 45, 1, 2);
      long fuel0 = f.fuel;
      int depth0 = f.directDepth;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, new Object(), new Object(),
          null, null, 1L, 0L, 2, 1, 0b101, payload,
          new HsException(HsException.USER, payload), HsException.USER);
      check("negative uncovered",
          s == Integer.MIN_VALUE && f.fuel == fuel0 && f.directDepth == depth0);
    }
    // Checking, delivering, dirty poll, and drained fuel decline.
    {
      Fiber f = fiber(true);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("wib-neg-checking", 45, 1, 2);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, null, null, null, null, 0L,
          0L, 0, 0, 0, payload, new HsException(HsException.USER, payload),
          HsException.USER);
      check("negative checking", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.deliveringAsync = true;
      DirectHandler h = new DirectHandler("wib-neg-delivering", 45, 1, 2);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, null, null, null, null, 0L,
          0L, 0, 0, 0, payload, new HsException(HsException.USER, payload),
          HsException.USER);
      check("negative delivering", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.skipAsyncPoll = true;
      f.refreshPollFlags();
      DirectHandler h = new DirectHandler("wib-neg-poll", 45, 1, 2);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, null, null, null, null, 0L,
          0L, 0, 0, 0, payload, new HsException(HsException.USER, payload),
          HsException.USER);
      check("negative poll", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.fuel = 0L;
      DirectHandler h = new DirectHandler("wib-neg-drained", 45, 1, 2);
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, null, null, null, null, 0L,
          0L, 0, 0, 0, payload, new HsException(HsException.USER, payload),
          HsException.USER);
      check("negative drained", s == Integer.MIN_VALUE && f.fuel == 0L);
    }
    // Arity mismatch and missing worker decline (falls back, never misfires).
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("wib-neg-arity", 41, 0, 2);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, new Object(), null, null,
          null, 1L, 0L, 1, 1, 0b10, payload,
          new HsException(HsException.USER, payload), HsException.USER);
      check("negative arity", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      SynthHandler h = new SynthHandler("wib-neg-noworker", 1, 2);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, new Object(), null, null,
          null, 1L, 0L, 1, 1, 0b10, payload,
          new HsException(HsException.USER, payload), HsException.USER);
      check("negative no worker", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
  }

  /** Single wide-install cycle (the bracket 3-ref handler shape). */
  private static void singleCycle(Fiber f, DirectHandler h, Pop pop, Object c0, long w0,
      int packed, HsException ex) {
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    int refs0 = f.stackDepthRefs();
    int words0 = f.stackDepthWords();
    if (!CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, null, null, null, w0, 0L,
        packed, pop.self)) {
      throw new AssertionError("push failed: " + f.faultMessage());
    }
    f.popR();
    // One shared carrier, like a bracket rethrow of the same exception.
    f.raised = ex;
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    if (st != Abi.CONTINUE) {
      throw new AssertionError("unwind status " + st + ": " + f.faultMessage());
    }
    f.next = null;
    f.r[0] = null;
    f.r[1] = null;
    f.r[2] = null;
    f.skipAsyncPoll = false;
    f.refreshPollFlags();
    // The no-grant install pushes a mask restore (a same-mask no-op restore on
    // this path); the direct leg only pushes on a real UNMASKED transition.
    // Drain it here so the cycle is stack-neutral in both modes.
    if (f.stackDepthRefs() == refs0 + 1 && f.stackDepthWords() == words0 + 1
        && f.topInfo() == MaskFrame.frame()) {
      f.popR();
      f.mask = (int) f.popW();
    }
    if (f.stackDepthRefs() != refs0 || f.stackDepthWords() != words0) {
      throw new AssertionError("cycle leak: refs " + refs0 + "->" + f.stackDepthRefs()
          + " words " + words0 + "->" + f.stackDepthWords());
    }
  }

  /** Timing (+): wide single-install ns/op (sanity bounds only). */
  private static void timingSingle() {
    Fiber f = fiber(false);
    f.fuel = 1L << 40;
    DirectHandler h = new DirectHandler("wib-t", 45, 1, 2);
    Pop pop = new Pop("wib-tpop");
    Object c0 = new Object();
    Object payload = new Object();
    // One shared carrier, like a bracket rethrow of the same exception.
    HsException ex = new HsException(HsException.USER, payload);
    long w0 = 0x4444444444444444L;
    int packed = packedWide(1, 1, 0b10);
    int warm = isXint() ? 500 : 20000;
    int iters = isXint() ? 500 : 100000;
    for (int i = 0; i < warm; i++) {
      singleCycle(f, h, pop, c0, w0, packed, ex);
    }
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      singleCycle(f, h, pop, c0, w0, packed, ex);
    }
    long t1 = System.nanoTime();
    double ns = (t1 - t0) / (double) iters;
    System.out.println("metric wide-single-ns-per-op=" + ns);
    check("timing single sane", ns > 0.0 && ns < 100000.0);
  }

  /**
   * Positive (+): deep mask+wide tower balance — the {@code
   * exception-catch-unwind} {@code sync} shape (mask + catch per bracket
   * level, one raise, one install per level, re-raise between handlers).
   * Installs every level exactly once with zero Pap and returns the stack to
   * its base depths. Runs in full under {@code -Xint} too (a handful of
   * rounds, no timing); wall-clock latency lives in the triad's scratch
   * before/after bench instead, where C2 warmup budgets fit.
   */
  private static void towerBalance() {
    int depth = 16;
    Fiber f = fiber(false);
    f.fuel = 1L << 40;
    DirectHandler h = new DirectHandler("wib-tt", 45, 1, 2);
    Object c0 = new Object();
    Object payload = new Object();
    long w0 = 0x5555555555555555L;
    int packed = packedWide(1, 1, 0b10);
    Pop pop = new Pop("wib-ttpop");
    int baseRefs = f.stackDepthRefs();
    long p0 = counterOf("syncPapFallback");
    int rounds = 5;
    for (int i = 0; i < rounds; i++) {
      towerRound(f, h, pop, c0, w0, packed, payload, depth);
    }
    check("tower stable", f.stackDepthRefs() == baseRefs);
    check("tower zero pap", counterOf("syncPapFallback") == p0);
    System.out.println("metric wide-tower-levels-installed=" + (rounds * depth));
  }

  /** One deep-tower round: build, raise once, install per level, re-raise. */
  private static void towerRound(Fiber f, DirectHandler h, Pop pop, Object c0, long w0,
      int packed, Object payload, int depth) {
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    int baseRefs = f.stackDepthRefs();
    int baseWords = f.stackDepthWords();
    for (int i = 0; i < depth; i++) {
      if (!MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE)) {
        throw new AssertionError("mask push");
      }
      if (!CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, null, null, null, w0, 0L,
          packed, pop.self)) {
        throw new AssertionError("catch push: " + f.faultMessage());
      }
    }
    int st = f.raise(new HsException(HsException.USER, payload));
    if (st != Abi.RAISE) {
      throw new AssertionError("raise status " + st);
    }
    int installed = 0;
    for (int i = 0; i < depth; i++) {
      Info top = f.topInfo();
      int s = top.code.unwind(f);
      if (s == Abi.RAISE) {
        // A mask frame popped underneath (slow-mode restore or build mask):
        // the level's catch still waits below, so retry the same level.
        i--;
        continue;
      }
      if (s != Abi.CONTINUE) {
        throw new AssertionError("level " + i + " status " + s + " top " + top);
      }
      installed++;
      f.next = null;
      f.skipAsyncPoll = false;
      f.refreshPollFlags();
      if (installed < depth) {
        f.raised = new HsException(HsException.USER, payload);
        int r2 = f.raise(f.raised);
        if (r2 != Abi.RAISE) {
          throw new AssertionError("re-raise status " + r2);
        }
      }
    }
    if (installed != depth) {
      throw new AssertionError("installed " + installed + " of " + depth);
    }
    // Drain the outermost normal-return frames (mask/catch pop points): real
    // codegen pops them via finishInline/popFromReturnPoint on success.
    for (int i = 0; i < 4 && f.stackDepthRefs() > baseRefs; i++) {
      Info top = f.topInfo();
      if (top == Stop.frame(0, 0)) {
        break;
      }
      int s = top.code.unwind(f);
      if (s != Abi.RAISE && s != Abi.RETURN) {
        break;
      }
    }
    if (f.stackDepthRefs() != baseRefs || f.stackDepthWords() != baseWords) {
      throw new AssertionError("tower leak: refs " + baseRefs + "->" + f.stackDepthRefs()
          + " words " + baseWords + "->" + f.stackDepthWords());
    }
  }

  private static void usage() {
    System.out.println("usage: CatchSyncWideInlineBudgetCheck "
        + "[sizes|direct|gate|cancel|neg|timing|tower]");
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 0) {
      sizesLeg();
      positiveDirectWide11();
      positiveDirectWide01();
      positiveNarrowAgrees();
      gateMatrix();
      cancelArmedInstall();
      negativeDeclines();
      timingSingle();
      towerBalance();
    } else if (args.length == 1) {
      switch (args[0]) {
        case "sizes" -> sizesLeg();
        case "direct" -> {
          positiveDirectWide11();
          positiveDirectWide01();
          positiveNarrowAgrees();
        }
        case "gate" -> gateMatrix();
        case "cancel" -> cancelArmedInstall();
        case "neg" -> negativeDeclines();
        case "timing" -> timingSingle();
        case "tower" -> towerBalance();
        default -> {
          usage();
          System.exit(2);
        }
      }
    } else {
      usage();
      System.exit(2);
    }
    System.out.println("catch-sync-wide-inline-budget " + checks + " checks failures "
        + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
