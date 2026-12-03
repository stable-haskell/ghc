// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * P0 check for the {@code exception-catch-unwind} sync tail (See Note
 * [Zero-scratch wide Pap materialization] in {@link CatchFrame}).
 *
 * <p>Covers the last per-occurrence allocation gap on the synchronous
 * {@code catch#} unwind paths: the cold wide-lazy handler materializer
 * ({@code Compiled.materializeLazyWidePap}) used to allocate two scratch
 * partition arrays ({@code Object[4]}/{@code long[2]}) on top of the Pap
 * itself on every wide build for shapes without a flat constructor (3-4
 * captured references, e.g. the {@code Base.bracket} 3-ref handler). After
 * the fix every admissible wide shape builds with zero scratch: the lanes
 * index the frame captures directly.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_catch_unwind_p0_triad.py}):
 *
 * <ul>
 *   <li>regression: the repair-site pins (no {@code new Object[]} / {@code
 *       new long[]} scratch inside the ofN partition loop, single payload
 *       fetch, null guards on both compiled pushers), the frozen-file freeze
 *       (Scheduler/Fiber/MVar/StmTxn/Thunk/BlackHole/Caf/Loader/RtsCounters
 *       plus the untouched siblings MaskFrame/RtsExceptions/ApplyFrame), no
 *       new flags, and no benchmark/symbol special-casing.</li>
 *   <li>positive (+): valid behavior that must stay green — every admissible
 *       ofN wide shape ({@code (0,3)}, {@code (0,4)}, {@code (1,3)}, {@code
 *       (1,4)}, {@code (2,3)}, {@code (2,4)}) materializes a Pap whose
 *       applied image agrees lane-for-lane with the Pap-free {@code
 *       tryInstallLazyWide} install of the same frame (xdiff); covered wide
 *       shapes take the Pap-free direct leg (0 Pap); the narrow inline
 *       trajectory stays Pap-free with the O(1) pre-pass verdict firing
 *       every raise, ns/op reported live.</li>
 *   <li>negative (-): corrupt lane masks, out-of-range counts, null or
 *       non-{@code FUNCTION} entries, retry/overflow tags, checking fibers,
 *       armed async delivery, and drained fuel decline (or fault closed)
 *       with zero fiber mutation; CLI misuse is refused.</li>
 * </ul>
 *
 * <p>CLI modes: no arguments run the full suite; a leg name runs one leg
 * ({@code wide-ofn}, {@code wide-direct}, {@code narrow-inline}, {@code
 * neg}); any other argument list is refused with exit code 2 and a usage
 * message instead of running a degenerate configuration.
 */
public final class CatchUnwindP0Check {
  private CatchUnwindP0Check() {}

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

    DirectHandler(String name, int label, int wordArgs, int refArgs) {
      self = Info.blockWithFormal(this, label, Abi.FUNCTION, name, wordArgs, refArgs,
          wordArgs + refArgs, 0, 0);
    }

    public int b41$direct(Fiber f, Object r0, Object r1) {
      directHits++;
      return Abi.CONTINUE;
    }

    public int b45$direct(Fiber f, long w0, Object r0, Object r1) {
      directHits++;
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

  /** Per-thread allocated bytes, or -1 when the JVM does not support it. */
  private static long allocatedBytes() {
    java.lang.management.ThreadMXBean t =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (t instanceof com.sun.management.ThreadMXBean sun
        && sun.isThreadAllocatedMemorySupported()) {
      if (!sun.isThreadAllocatedMemoryEnabled()) {
        sun.setThreadAllocatedMemoryEnabled(true);
      }
      return sun.getThreadAllocatedBytes(Thread.currentThread().threadId());
    }
    return -1L;
  }

  /** Admissible ofN wide shapes: (refCount, wordCount, laneMask). */
  private static final int[][] OFN_SHAPES = {
    {3, 0, 0b111}, {4, 0, 0b1111},
    {3, 1, 0b0111}, {4, 1, 0b01111},
    {3, 2, 0b01110}, {4, 2, 0b011110},
  };

  private static int packedWide(int refCount, int wordCount, int laneMask) {
    return (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (refCount << 8) | (wordCount << 16)
        | (laneMask << 24);
  }

  /**
   * Drives one ofN wide shape through the cold dispatcher leg
   * ({@code unwindLazyWide} with a synthetic handler, so the direct leg
   * declines and the Pap materializes), then through the Pap-free install
   * leg (checking fiber). Returns the applied-materialize image and the
   * install image for the xdiff.
   */
  private static void wideOfnShape(int refCount, int wordCount, int laneMask) {
    String tag = "wide-ofn-r" + refCount + "w" + wordCount;
    Object c0 = new Object();
    Object c1 = new Object();
    Object c2 = new Object();
    Object c3 = new Object();
    Object payload = new Object();
    int packed = packedWide(refCount, wordCount, laneMask);
    // Leg A: fuel-rich dispatcher path materializes the handler Pap once.
    Fiber f = fiber(false);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    SynthHandler h = new SynthHandler("p0-ofn", 0, 6);
    Pop pop = new Pop("p0-ofnpop");
    check(tag + " push",
        CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, c1, c2, c3, 0x1111L, 0x2222L,
            packed, pop.self));
    f.popR();
    long p0 = counterOf("syncPapFallback");
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    check(tag + " status", st == Abi.CONTINUE);
    check(tag + " one pap", counterOf("syncPapFallback") == p0 + 1);
    Object[] imageA = snapshot(f, refCount, wordCount);
    Object nextA = f.next;
    // Amortized allocation per cold build: warm up, then measure a batch on
    // the reused fiber (the shared payload reuses the cached USER wrapper,
    // isolating the Pap-plus-partition bytes from the raise carrier). Each
    // materialize+transfer arms the one-shot bounced-handler poll skip, so
    // the loop consumes it exactly like a dispatcher visit would; without
    // that, later builds would take the Pap-free install leg instead.
    for (int i = 0; i < 200; i++) {
      coldBuildOnce(f, h, pop, c0, c1, c2, c3, payload, packed);
      consumePollSkip(f);
    }
    check(tag + " reuse stable", f.stackDepthRefs() == 1);
    long b0 = allocatedBytes();
    long m0 = counterOf("syncPapFallback");
    int batch = 2000;
    for (int i = 0; i < batch; i++) {
      coldBuildOnce(f, h, pop, c0, c1, c2, c3, payload, packed);
      consumePollSkip(f);
    }
    long db = allocatedBytes() - b0;
    check(tag + " reuse stable2", f.stackDepthRefs() == 1);
    check(tag + " batch materialized", counterOf("syncPapFallback") - m0 == batch);
    if (db >= 0) {
      System.out.println("metric " + tag + "-bytes-per-op=" + (db / (double) batch));
    }
    // Leg B: checking fiber takes the Pap-free install (zero materialize).
    Fiber g = fiber(true);
    g.mask = Abi.MASKED_INTERRUPTIBLE;
    check(tag + " pushB",
        CatchFrame.pushCompiledLazyWideWithPop(g, h.self, c0, c1, c2, c3, 0x1111L, 0x2222L,
            packed, pop.self));
    g.popR();
    long q0 = counterOf("syncPapFallback");
    g.raised = new HsException(HsException.USER, payload);
    int stB = CatchFrame.compiledLazyWideFrame().code.unwind(g);
    check(tag + " statusB", stB == Abi.CONTINUE);
    check(tag + " zero pap install", counterOf("syncPapFallback") == q0);
    Object[] imageB = snapshot(g, refCount, wordCount);
    // xdiff: the materialize+apply image agrees with the Pap-free install.
    // Reference lanes compare by identity; word lanes box, so they compare
    // by value (distinct Long boxes would fail a reference compare).
    check(tag + " next agrees", nextA == h.self && g.next == h.self);
    boolean lanesAgree = imageA.length == imageB.length;
    for (int i = 0; lanesAgree && i <= refCount; i++) {
      lanesAgree = imageA[i] == imageB[i];
    }
    for (int i = 0; lanesAgree && i < wordCount; i++) {
      lanesAgree = ((Long) imageA[refCount + 1 + i]).longValue()
          == ((Long) imageB[refCount + 1 + i]).longValue();
    }
    check(tag + " lanes agree", lanesAgree);
    // The exception lands after the captures in both images; the words
    // ride the word bank identically.
    check(tag + " exn", imageA[refCount] == payload && imageB[refCount] == payload);
    if (wordCount >= 1) {
      check(tag + " w0", ((Long) imageA[refCount + 1]).longValue() == 0x1111L
          && ((Long) imageB[refCount + 1]).longValue() == 0x1111L);
    }
    if (wordCount >= 2) {
      check(tag + " w1", ((Long) imageA[refCount + 2]).longValue() == 0x2222L
          && ((Long) imageB[refCount + 2]).longValue() == 0x2222L);
    }
  }

  /**
   * Consumes the one-shot bounced-handler poll skip exactly like a
   * dispatcher visit would, so a repeated-build loop keeps taking the
   * materialize leg instead of falling into the Pap-free install leg.
   */
  private static void consumePollSkip(Fiber f) {
    f.skipAsyncPoll = false;
    f.refreshPollFlags();
  }

  /** One cold wide build plus dispatcher unwind (used for the bytes batch). */
  private static void coldBuildOnce(Fiber f, SynthHandler h, Pop pop, Object c0, Object c1,
      Object c2, Object c3, Object payload, int packed) {
    if (!CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, c1, c2, c3, 0x1111L, 0x2222L,
        packed, pop.self)) {
      throw new AssertionError("push failed: " + f.faultMessage());
    }
    f.popR();
    f.raised = new HsException(HsException.USER, payload);
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    if (st != Abi.CONTINUE) {
      throw new AssertionError("cold build status " + st + ": " + f.faultMessage());
    }
    if (f.faultMessage() != null) {
      throw new AssertionError("fault: " + f.faultMessage());
    }
  }

  /**
   * Installed image: reference lanes plus the exception slot, then the word
   * lanes. Both install paths (Pap-applying direct transfer and Pap-free
   * typed install) must produce it identically.
   */
  private static Object[] snapshot(Fiber f, int refCount, int wordCount) {
    Object[] out = new Object[refCount + 1 + wordCount];
    for (int i = 0; i < refCount; i++) {
      out[i] = f.r[i];
    }
    out[refCount] = f.r[refCount];
    for (int i = 0; i < wordCount; i++) {
      out[refCount + 1 + i] = f.w[i];
    }
    return out;
  }

  private static void wideDirectCovered() {
    // (0,1): invokeDirectR2 with the exception appended.
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("p0-wd01", 41, 0, 2);
      Pop pop = new Pop("p0-wd01pop");
      Object c0 = new Object();
      Object payload = new Object();
      int packed = packedWide(1, 0, 0b1);
      check("wide-direct-01 push",
          CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, null, null, null, 0L, 0L,
              packed, pop.self));
      f.popR();
      long p0 = counterOf("syncPapFallback");
      f.raised = new HsException(HsException.USER, payload);
      int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
      check("wide-direct-01 status", st == Abi.CONTINUE);
      check("wide-direct-01 engaged", h.directHits == 1);
      check("wide-direct-01 zero pap", counterOf("syncPapFallback") == p0);
    }
    // (1,1): invokeDirectW1R2 with the exception appended.
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("p0-wd11", 45, 1, 2);
      Pop pop = new Pop("p0-wd11pop");
      Object c0 = new Object();
      Object payload = new Object();
      long w0 = 0x1111111111111111L;
      int packed = packedWide(1, 1, 0b10);
      check("wide-direct-11 push",
          CatchFrame.pushCompiledLazyWideWithPop(f, h.self, c0, null, null, null, w0, 0L,
              packed, pop.self));
      f.popR();
      long p0 = counterOf("syncPapFallback");
      f.raised = new HsException(HsException.USER, payload);
      int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
      check("wide-direct-11 status", st == Abi.CONTINUE);
      check("wide-direct-11 engaged", h.directHits == 1);
      check("wide-direct-11 zero pap", counterOf("syncPapFallback") == p0);
    }
  }

  /** Narrow inline trajectory: Pap-free, O(1) verdict every raise, timed. */
  private static void narrowInline() {
    Fiber f = fiber(false);
    // A large fuel budget: the leg runs 120K inline cycles at ~2 fuel each
    // and must never hit the fuel-drained decline (that trajectory belongs
    // to the neg leg, which sets fuel explicitly).
    f.fuel = 1L << 40;
    f.pushInfo(Stop.frame(0, 0));
    int baseRefs = f.stackDepthRefs();
    DirectHandler h = new DirectHandler("p0-ni", 41, 0, 2);
    Pop pop = new Pop("p0-nipop");
    Object c0 = new Object();
    Object shared = new Object();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    int saved = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (1 << 8);
    for (int i = 0; i < 20000; i++) {
      cycleInline(f, h, pop, c0, saved, shared);
    }
    check("narrow-inline stable", f.stackDepthRefs() == baseRefs);
    long p0 = counterOf("syncPapFallback");
    long z0 = f.unwindZeroUpdateFast;
    long t0 = System.nanoTime();
    int iters = 100000;
    for (int i = 0; i < iters; i++) {
      cycleInline(f, h, pop, c0, saved, shared);
    }
    long t1 = System.nanoTime();
    check("narrow-inline stable2", f.stackDepthRefs() == baseRefs);
    check("narrow-inline zero pap", counterOf("syncPapFallback") == p0);
    check("narrow-inline fast verdicts", f.unwindZeroUpdateFast - z0 == iters);
    double ns = (t1 - t0) / (double) iters;
    System.out.println("metric narrow-inline-ns-per-op=" + ns);
    check("narrow-inline sane timing", ns > 0.0 && ns < 100000.0);
  }

  private static void cycleInline(
      Fiber f, DirectHandler h, Pop pop, Object c0, int saved, Object payload) {
    if (!CatchFrame.pushCompiledLazy2WithPop(f, h.self, c0, null, saved, pop.self)) {
      throw new AssertionError("push failed: " + f.faultMessage());
    }
    int depth = f.stackDepthRefs();
    f.raiseUser(payload);
    int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, pop.self, depth);
    if (sd == Integer.MIN_VALUE) {
      throw new AssertionError("inline raise declined; fault=" + f.faultMessage());
    }
    Object ex = f.r[0];
    f.r[0] = null;
    int wst = h.self.invokeDirectR2(f, c0, ex);
    if (wst != Abi.CONTINUE) {
      throw new AssertionError("worker status " + wst);
    }
    if (!MaskFrame.finishInline(f, sd, null)) {
      throw new AssertionError("mask finish declined");
    }
    if (f.faultMessage() != null) {
      throw new AssertionError("fault: " + f.faultMessage());
    }
  }

  private static void negativeDeclines() {
    Object payload = new Object();
    // Inconsistent lane mask (1 ref bit for a 2-ref count): the push keeps
    // the legacy range-tolerant shape, but the unwind faults closed loudly
    // instead of installing a corrupt handler image.
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      SynthHandler h = new SynthHandler("p0-neg-mask", 0, 1);
      Pop pop = new Pop("p0-neg-maskpop");
      check("negative corrupt mask push",
          CatchFrame.pushCompiledLazyWideWithPop(f, h.self, new Object(), null, null, null,
              0L, 0L, packedWide(2, 0, 0b1), pop.self));
      f.popR();
      f.raised = new HsException(HsException.USER, payload);
      int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
      check("negative corrupt mask faults", st != Abi.CONTINUE && f.faultMessage() != null);
    }
    // Out-of-range counts decline before any mutation.
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      SynthHandler h = new SynthHandler("p0-neg-count", 0, 1);
      Pop pop = new Pop("p0-neg-countpop");
      int refs0 = f.stackDepthRefs();
      int words0 = f.stackDepthWords();
      boolean ok = CatchFrame.pushCompiledLazyWideWithPop(f, h.self, new Object(), null,
          null, null, 0L, 0L, packedWide(5, 0, 0b11111), pop.self);
      check("negative bad refcount", !ok && f.stackDepthRefs() == refs0
          && f.stackDepthWords() == words0);
    }
    // Retry and overflow tags decline the direct legs without mutation.
    for (String badTag : new String[] {HsException.STM_RETRY, HsException.STACK_OVERFLOW}) {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      SynthHandler h = new SynthHandler("p0-neg-tag", 0, 6);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, new Object(), new Object(),
          null, null, 1L, 2L, 2, 2, 0b0011, payload,
          new HsException(badTag, payload), badTag);
      check("negative tag " + badTag, s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    // Null raise, null entry, and non-FUNCTION entry decline.
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      SynthHandler h = new SynthHandler("p0-neg-null", 0, 6);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, new Object(), null, null,
          null, 0L, 0L, 1, 0, 0b1, payload, null, null);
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
      Pop pop = new Pop("p0-neg-kind");
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, pop.self, null, null, null, null, 0L,
          0L, 0, 0, 0, payload, new HsException(HsException.USER, payload), HsException.USER);
      check("negative bad kind", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    // Checking, delivering, and drained fibers decline without mutation.
    {
      Fiber f = fiber(true);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      DirectHandler h = new DirectHandler("p0-neg-checking", 41, 0, 1);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, null, null, null, null, 0L,
          0L, 0, 0, 0, payload, new HsException(HsException.USER, payload), HsException.USER);
      check("negative checking", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.deliveringAsync = true;
      DirectHandler h = new DirectHandler("p0-neg-delivering", 41, 0, 1);
      long fuel0 = f.fuel;
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, null, null, null, null, 0L,
          0L, 0, 0, 0, payload, new HsException(HsException.USER, payload), HsException.USER);
      check("negative delivering", s == Integer.MIN_VALUE && f.fuel == fuel0);
    }
    {
      Fiber f = fiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.fuel = 0L;
      DirectHandler h = new DirectHandler("p0-neg-drained", 41, 0, 1);
      int s = CatchFrame.tryDirectLazyTransferWide(f, h.self, null, null, null, null, 0L,
          0L, 0, 0, 0, payload, new HsException(HsException.USER, payload), HsException.USER);
      check("negative drained", s == Integer.MIN_VALUE && f.fuel == 0L);
    }
  }

  public static void main(String[] args) {
    String leg = args.length == 0 ? "all" : (args.length == 1 ? args[0] : null);
    if (leg == null) {
      System.out.println("usage: CatchUnwindP0Check [wide-ofn|wide-direct|narrow-inline|neg]");
      System.exit(2);
      return;
    }
    switch (leg) {
      case "all" -> {
        for (int[] shape : OFN_SHAPES) {
          wideOfnShape(shape[0], shape[1], shape[2]);
        }
        wideDirectCovered();
        narrowInline();
        negativeDeclines();
      }
      case "wide-ofn" -> {
        for (int[] shape : OFN_SHAPES) {
          wideOfnShape(shape[0], shape[1], shape[2]);
        }
      }
      case "wide-direct" -> wideDirectCovered();
      case "narrow-inline" -> narrowInline();
      case "neg" -> negativeDeclines();
      default -> {
        System.out.println("usage: CatchUnwindP0Check [wide-ofn|wide-direct|narrow-inline|neg]");
        System.exit(2);
        return;
      }
    }
    System.out.println("catch-unwind-p0 " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
