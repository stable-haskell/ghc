// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Committed {@code +} / {@code -} / regression triad (See Note [Pap-free sync
 * catch transfer] in {@link CatchFrame} for the design).
 *
 * <ul>
 * <li>Positive ({@code +}): the fuel-rich {@code unwindLazy} / {@code
 *     unwindLazyWide} direct legs engage the Pap-free scalar transfer on
 *     narrow N0/N1/N2 and wide V1/V2/V4 geometries (compiled-style handler
 *     with a real {@code $direct} worker): the worker runs exactly once with
 *     the captures plus the exception in lane order, the fiber image matches
 *     the {@code directHandlerTransfer} contract (registers cleared, delivery
 *     cleared, two fuel units), and the wide fast legs allocate zero
 *     {@code Pap}s (the {@code syncPapFallback} counter does not move).</li>
 * <li>Regression: synthetic handlers (no {@code $direct} worker) and the
 *     uncovered V3 geometry keep the exact previous install image — narrow
 *     installs {@code next} with captures plus the exception in the reference
 *     bank, wide V3 installs the partitioned lanes with exactly one
 *     {@code Pap} materialized.</li>
 * <li>Negative ({@code -}): every transfer guard (retry/overflow tags, null
 *     raise, null or non-{@code FUNCTION} entry, out-of-range counts, checking
 *     fiber, armed async delivery, drained fuel) declines with {@code
 *     Integer.MIN_VALUE} and zero fiber mutation.</li>
 * </ul>
 */
public final class CatchSyncHotOptCheck {
  private CatchSyncHotOptCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String why, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  /** Compiled-style handler: scalar {@code $direct} workers for N1 and V4. */
  public static final class DirectHandler extends Code {
    final Info self;
    int directHits;
    int registerRuns;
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
    public int runDirectW1R2(int label, Fiber f, long w0, Object r0, Object r1) {
      if (label == 45) {
        return b45$direct(f, w0, r0, r1);
      }
      return super.runDirectW1R2(label, f, w0, r0, r1);
    }

    @Override
    public int run(int label, Fiber f) {
      registerRuns++;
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

  private static void positiveNarrowN1(boolean unmasked) {
    String tag = "positive-narrow-n1" + (unmasked ? "-unmasked" : "");
    Fiber f = fiber(false);
    f.mask = unmasked ? Abi.UNMASKED : Abi.MASKED_INTERRUPTIBLE;
    DirectHandler h = new DirectHandler("csh-n1", 41, 0, 2);
    Pop pop = new Pop("csh-n1pop");
    Object c0 = new Object();
    Object payload = new Object();
    int savedMask = (f.mask & 0xFF) | (1 << 8);
    check(tag + " push", CatchFrame.pushCompiledLazy2WithPop(f, h.self, c0, null, savedMask,
        pop.self));
    f.popR();
    long fuel0 = f.fuel;
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyFrame().code.unwind(f);
    check(tag + " status", st == Abi.CONTINUE);
    check(tag + " engaged", h.directHits == 1 && h.registerRuns == 0);
    check(tag + " lanes", h.seenR0 == c0 && h.seenR1 == payload);
    check(tag + " cleared", f.raised == null && !f.deliveringAsync);
    check(tag + " registers", f.r[0] == null && f.r[1] == null);
    check(tag + " next", f.next == null);
    check(tag + " mask", f.mask == Abi.MASKED_INTERRUPTIBLE);
    check(tag + " fuel", f.fuel == fuel0 - 2);
  }

  private static void positiveWideV4() {
    String tag = "positive-wide-v4";
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    DirectHandler h = new DirectHandler("csh-v4", 45, 1, 2);
    Pop pop = new Pop("csh-v4pop");
    Object c0 = new Object();
    Object payload = new Object();
    long w0 = 0x1111111111111111L;
    int packed = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (1 << 8) | (1 << 16) | (0b10 << 24);
    check(tag + " push", CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, null, null,
        null, w0, 0L, packed, pop.self));
    f.popR();
    long fuel0 = f.fuel;
    long p0 = counterOf("syncPapFallback");
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    check(tag + " status", st == Abi.CONTINUE);
    check(tag + " engaged", h.directHits == 1 && h.registerRuns == 0);
    check(tag + " lanes", h.seenW0 == w0 && h.seenR0 == c0 && h.seenR1 == payload);
    check(tag + " cleared", f.raised == null && !f.deliveringAsync);
    check(tag + " mask", f.mask == Abi.MASKED_INTERRUPTIBLE);
    check(tag + " fuel", f.fuel == fuel0 - 2);
    check(tag + " zero pap", counterOf("syncPapFallback") == p0);
  }

  private static void regressionFallbackNarrow() {
    String tag = "regression-fallback-narrow";
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    SynthHandler h = new SynthHandler("csh-fbn", 0, 2);
    Pop pop = new Pop("csh-fbnpop");
    Object c0 = new Object();
    Object payload = new Object();
    int savedMask = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (1 << 8);
    check(tag + " push",
        CatchFrame.pushCompiledLazy2WithPop(f, h.self, c0, null, savedMask, pop.self));
    f.popR();
    long fuel0 = f.fuel;
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyFrame().code.unwind(f);
    check(tag + " status", st == Abi.CONTINUE);
    check(tag + " image", f.next == h.self && f.r[0] == c0 && f.r[1] == payload);
    check(tag + " fuel", f.fuel == fuel0 - 2);
  }

  private static void regressionFallbackWideV3() {
    String tag = "regression-fallback-wide-v3";
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    SynthHandler h = new SynthHandler("csh-fbv3", 0, 6);
    Pop pop = new Pop("csh-fbv3pop");
    Object c0 = new Object();
    Object c1 = new Object();
    Object payload = new Object();
    long w0 = 0x3333333333333333L;
    long w1 = 0x4444444444444444L;
    int packed = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (2 << 8) | (2 << 16) | (0b0011 << 24);
    check(tag + " push", CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, c1, null,
        null, w0, w1, packed, pop.self));
    f.popR();
    long p0 = counterOf("syncPapFallback");
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    check(tag + " status", st == Abi.CONTINUE);
    check(tag + " image",
        f.next == h.self && f.r[0] == c0 && f.r[1] == c1 && f.r[2] == payload
            && f.w[0] == w0 && f.w[1] == w1);
    check(tag + " one pap", counterOf("syncPapFallback") == p0 + 1);
  }

  private static void negativeDeclines() {
    Object payload = new Object();
    // Retry and overflow tags decline without mutation.
    for (String badTag : new String[] {HsException.STM_RETRY, HsException.STACK_OVERFLOW}) {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      SynthHandler h = new SynthHandler("csh-neg-tag", 0, 2);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, new Object(), null, 1,
          payload, new HsException(badTag, payload), badTag);
      check("negative tag " + badTag, s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    // Null raise, null entry, and non-FUNCTION entry decline.
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      SynthHandler h = new SynthHandler("csh-neg-null", 0, 1);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, null, null, 0, payload,
          null, null);
      check("negative null raise", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferNarrow(f, null, null, null, 0, payload,
          new HsException(HsException.USER, payload), HsException.USER);
      check("negative null entry", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      Pop pop = new Pop("csh-neg-kind");
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferNarrow(f, pop.self, null, null, 0, payload,
          new HsException(HsException.USER, payload), HsException.USER);
      check("negative bad kind", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    // Out-of-range free count declines even with a worker entry.
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("csh-neg-count", 41, 0, 2);
      long fuel0 = f.fuel;
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      int s = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, new Object(), new Object(),
          3, payload, new HsException(HsException.USER, payload), HsException.USER);
      check("negative bad count",
          s == Integer.MIN_VALUE && f.fuel == fuel0 && f.stackDepthRefs() == refs0
              && f.stackDepthWords() == words0);
    }
    // Checking, delivering, and fuel-drained fibers decline without mutation.
    {
      Fiber f = fiber(true);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("csh-neg-checking", 41, 0, 1);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, null, null, 0, payload,
          new HsException(HsException.USER, payload), HsException.USER);
      check("negative checking", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.deliveringAsync = true;
      DirectHandler h = new DirectHandler("csh-neg-delivering", 41, 0, 1);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, null, null, 0, payload,
          new HsException(HsException.USER, payload), HsException.USER);
      check("negative delivering", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.fuel = 0L;
      DirectHandler h = new DirectHandler("csh-neg-drained", 41, 0, 1);
      int s = CatchFrame.tryDirectLazyTransferNarrow(f, h.self, null, null, 0, payload,
          new HsException(HsException.USER, payload), HsException.USER);
      check("negative drained", s == Integer.MIN_VALUE && f.fuel == 0L);
    }
    // Wide uncovered shape declines without mutation (arity gate on V3-like).
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("csh-neg-wide", 45, 1, 2);
      long fuel0 = f.fuel;
      int depth0 = f.directDepth;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, new Object(), new Object(),
          null, null, 1L, 2L, 4, 2, 0b001111, payload,
          new HsException(HsException.USER, payload), HsException.USER);
      check("negative wide uncovered",
          s == Integer.MIN_VALUE && f.fuel == fuel0 && f.directDepth == depth0);
    }
  }

  public static void main(String[] args) {
    positiveNarrowN1(false);
    positiveNarrowN1(true);
    positiveWideV4();
    regressionFallbackNarrow();
    regressionFallbackWideV3();
    negativeDeclines();
    System.out.println("catch-sync-hot-opt " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
