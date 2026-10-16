// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * R5 continuation-adjacent control fixes: catch post-handler mask restoration
 * (T23513 raise-context protocol), link-inclusive spill cap in
 * {@link Fiber#reserve}, and transparent {@link MaskFrame} live extent.
 * Collects every failure before exiting so one run reports all three.
 */
public final class CatchMaskRestoreCheck {
  private CatchMaskRestoreCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String why, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  private record Box(long value) {}

  private static Fiber fiber(int limit) {
    return new Fiber(10_000, limit, true);
  }

  private static void push(Fiber f, Info info, long[] words, Object... refs) {
    if (!(info.wordSlots == words.length && info.refSlots == refs.length && f.reserve(words.length, refs.length + 1))) {
      throw new AssertionError("test setup reserve failed for " + info.name + ": " + f.faultMessage());
    }
    for (long word : words) {
      f.pushW(word);
    }
    for (Object ref : refs) {
      f.pushR(ref);
    }
    f.pushInfo(info);
  }

  /** Raiser records the action mask, then raises USER. */
  private static final class Raiser extends Code {
    final int[] seen = {-1};
    final Object payload;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "r5-raise", 0, 0, 0, 0);

    Raiser(Object payload) {
      this.payload = payload;
    }

    @Override public int run(int label, Fiber f) {
      seen[0] = f.mask;
      return f.raise(new HsException(HsException.USER, payload));
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  /** Handler records its entry mask and returns the payload. */
  private static final class Handler extends Code {
    final int[] seen = {-1};
    int calls;
    final Object payload;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "r5-handler", 0, 1, 0, 0);

    Handler(Object payload) {
      this.payload = payload;
    }

    @Override public int run(int label, Fiber f) {
      calls++;
      seen[0] = f.mask;
      if (f.r[0] != payload) {
        return f.fault("r5-handler got wrong payload");
      }
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  /** Caller frame below the catch records the after mask. */
  private static final class After extends Code {
    final int[] seen = {-1};
    final Object payload;
    final Info frame = Info.block(this, 0, Abi.RETURN_POINT, "r5-after", 0, 1, 0, 0);

    After(Object payload) {
      this.payload = payload;
    }

    @Override public int run(int label, Fiber f) {
      seen[0] = f.mask;
      if (f.r[0] != payload) {
        return f.fault("r5-after got wrong result");
      }
      f.popR();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return frame;
    }
  }

  private static void catchMasks() {
    int[] contexts = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int context : contexts) {
      int stale = context == Abi.UNMASKED ? Abi.MASKED_UNINTERRUPTIBLE : Abi.UNMASKED;
      for (int saved : new int[] {context, stale}) {
        Object payload = new Box(1000 + context * 10 + saved);
        Raiser raiser = new Raiser(payload);
        Handler handler = new Handler(payload);
        After after = new After(payload);
        Fiber f = fiber(128);
        f.pushInfo(Stop.frame(0, 1));
        push(f, after.frame, new long[0]);
        if (!CatchFrame.push(f, handler.entry, saved)) {
          throw new AssertionError("catch push failed: " + f.faultMessage());
        }
        f.mask = context;
        f.next = raiser.entry;
        int status = Dispatcher.run(f);
        int expectHandler =
            context == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : context;
        String tag = "context=" + context + " saved=" + saved;
        check(tag + " completes", status == Abi.DONE);
        check(tag + " action=" + context + " actual=" + raiser.seen[0],
            raiser.seen[0] == context);
        check(tag + " handler=" + expectHandler + " actual=" + handler.seen[0],
            handler.calls == 1 && handler.seen[0] == expectHandler);
        check(tag + " after=" + context + " actual=" + after.seen[0],
            after.seen[0] == context);
        check(tag + " stack empty",
            f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
      }
    }
  }

  private static void catchRetryPreserved() {
    Object payload = new Box(77);
    Handler inner = new Handler(payload);
    Handler outer = new Handler(payload);
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(0, 1));
    if (!CatchFrame.push(f, outer.entry, Abi.MASKED_UNINTERRUPTIBLE)
        || !CatchFrame.push(f, inner.entry, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("retry setup push failed: " + f.faultMessage());
    }
    f.mask = Abi.UNMASKED;
    f.next = new Code() {
      final Info entry = Info.block(this, 0, Abi.FUNCTION, "r5-retry", 0, 0, 0, 0);

      @Override public int run(int label, Fiber g) {
        return g.raise(new HsException(HsException.STM_RETRY, payload));
      }

      @Override public Info info(int label) {
        return entry;
      }
    }.entry;
    int status = Dispatcher.run(f);
    check("retry propagates past catch", status == Abi.FAULT);
    check("retry installs no handler", inner.calls == 0 && outer.calls == 0);
    check("retry keeps propagating tag",
        f.raised != null && HsException.STM_RETRY.equals(f.raised.tag()));
    check("retry restores outer saved mask",
        f.mask == Abi.MASKED_UNINTERRUPTIBLE);
    check("retry fault names uncaught",
        f.faultMessage() != null && f.faultMessage().contains("uncaught"));
  }

  private static final class WordFrame extends Code {
    static final WordFrame CODE = new WordFrame();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "r5-word", 0, 0, 1, 0);

    @Override public int run(int label, Fiber f) {
      f.popR();
      f.popW();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return FRAME;
    }
  }

  private static final class CanaryFrame extends Code {
    static final CanaryFrame CODE = new CanaryFrame();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "r5-canary", 0, 0, 0, 0);

    @Override public int run(int label, Fiber f) {
      f.popR();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return FRAME;
    }
  }

  private static Fiber filledToBoundary(int limit) {
    Fiber f = fiber(limit);
    if (!f.reserve(0, 1)) {
      throw new AssertionError("stop reserve failed: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 0));
    for (int i = 0; i < Abi.INITIAL_STACK - 1; i++) {
      push(f, WordFrame.FRAME, new long[] {i});
    }
    return f;
  }

  private static void reserveSpillCap() {
    // Refusal: depth 1024 refs, reserve(0,1), limit 1025. The spill link
    // pair would reach 1027, so reserve must refuse before mutating.
    Fiber capped = filledToBoundary(Abi.INITIAL_STACK + 1);
    int beforeW = capped.stackDepthWords();
    int beforeR = capped.stackDepthRefs();
    Info beforeTop = capped.topInfo();
    boolean refused = !capped.reserve(0, 1);
    check("spill-link reserve refuses at 1025 (refs would reach 1027)", refused);
    if (refused) {
      check("refusal raises stack overflow",
          capped.raised != null && HsException.STACK_OVERFLOW.equals(capped.raised.tag()));
      check("refusal reports reserveFailed RAISE", capped.reserveFailed() == Abi.RAISE);
      check("refusal changes no extent",
          capped.stackDepthWords() == beforeW && capped.stackDepthRefs() == beforeR);
      check("refusal keeps top frame", capped.topInfo() == beforeTop);
      check("refusal message accounts the link pair",
          capped.faultMessage() != null && capped.faultMessage().contains("1027"));
    }
    // Success counterpart: the same geometry fits under limit 1027.
    Fiber roomy = filledToBoundary(Abi.INITIAL_STACK + 3);
    boolean admitted = roomy.reserve(0, 1);
    check("spill-link reserve admits at 1027", admitted);
    if (admitted) {
      roomy.pushInfo(CanaryFrame.FRAME);
      check("admitted depth stays within cap",
          roomy.stackDepthRefs() == Abi.INITIAL_STACK + 3
              && roomy.stackDepthRefs() <= 1027);
      boolean linked = false;
      try {
        linked = StackClone.snapshot(roomy, 20_000).framesTopFirst().stream()
            .anyMatch(StackClone.Frame::isUnderflowLink);
      } catch (StackClone.CloneFailedException failed) {
        throw new AssertionError(failed);
      }
      check("admitted depth keeps the spill link", linked);
      check("admitted top is the new frame", roomy.topInfo() == CanaryFrame.FRAME);
    }
    // Word-lane refusal is unchanged and also mutates nothing.
    Fiber words = fiber(10);
    check("word fill admits", words.reserve(10, 0));
    for (int i = 0; i < 10; i++) {
      words.pushW(i);
    }
    boolean wordRefused = !words.reserve(1, 0);
    check("word overflow refuses", wordRefused);
    if (wordRefused) {
      check("word refusal changes no extent",
          words.stackDepthWords() == 10 && words.stackDepthRefs() == 0);
    }
    // Oversized requests grow instead of spilling, as before.
    Fiber grown = fiber(5000);
    check("oversized refs grow without spilling",
        grown.reserve(0, 2000) && grown.segmentCount() == 1);
  }

  private static final class Producer extends Code {
    final Object value;
    final long word;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "r5-produce", 0, 0, 0, 0);

    Producer(Object value, long word) {
      this.value = value;
      this.word = word;
    }

    @Override public int run(int label, Fiber f) {
      f.w[0] = word;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static void maskResultExtent() {
    Info mask = MaskFrame.frame();
    check("mask keeps one-word zero-ref storage",
        mask.wordSlots == 1 && mask.refSlots == 0 && mask.kind == Abi.RETURN_POINT);
    check("mask consumes no registers (exact transparent geometry)",
        mask.wordArgs == 0 && mask.refArgs == 0);
    // Lifted result through one mask frame in checking mode.
    Object one = new Box(1);
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(0, 1));
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("mask push failed: " + f.faultMessage());
    }
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    f.next = new Producer(one, 0).entry;
    int status = Dispatcher.run(f);
    check("lifted result crosses mask status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.r[0] == one);
    check("mask restores after lifted result", f.mask == Abi.UNMASKED);
    // Nested masks preserve the value and restore outside-in.
    Object two = new Box(2);
    Fiber nested = fiber(128);
    nested.pushInfo(Stop.frame(0, 1));
    if (!MaskFrame.push(nested, Abi.UNMASKED) || !MaskFrame.push(nested, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("nested mask push failed: " + nested.faultMessage());
    }
    nested.mask = Abi.MASKED_UNINTERRUPTIBLE;
    nested.next = new Producer(two, 0).entry;
    int nestedStatus = Dispatcher.run(nested);
    check("lifted result crosses nested masks status=" + nestedStatus, nestedStatus == Abi.DONE
        && nested.r[0] == two && nested.mask == Abi.UNMASKED);
    // VOID result through a mask frame (no incoming ref required).
    Fiber empty = fiber(128);
    empty.pushInfo(Stop.frame(0, 0));
    if (!MaskFrame.push(empty, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("void mask push failed: " + empty.faultMessage());
    }
    empty.mask = Abi.UNMASKED;
    empty.next = new Producer(null, 0).entry;
    int emptyStatus = Dispatcher.run(empty);
    check("void result crosses mask", emptyStatus == Abi.DONE && empty.r[0] == null
        && empty.mask == Abi.MASKED_INTERRUPTIBLE);
    // Word-lane result through a mask frame.
    Fiber worded = fiber(128);
    worded.pushInfo(Stop.frame(1, 0));
    if (!MaskFrame.push(worded, Abi.UNMASKED)) {
      throw new AssertionError("word mask push failed: " + worded.faultMessage());
    }
    worded.mask = Abi.MASKED_INTERRUPTIBLE;
    worded.next = new Producer(null, 7).entry;
    int wordStatus = Dispatcher.run(worded);
    check("word result crosses mask", wordStatus == Abi.DONE && worded.w[0] == 7
        && worded.r[0] == null && worded.mask == Abi.UNMASKED);
    // Mixed multi-lane result through a mask frame.
    Object m0 = new Box(3);
    Object m1 = new Box(4);
    Fiber mixed = fiber(128);
    mixed.pushInfo(Stop.frame(2, 2));
    if (!MaskFrame.push(mixed, Abi.UNMASKED)) {
      throw new AssertionError("mixed mask push failed: " + mixed.faultMessage());
    }
    mixed.mask = Abi.MASKED_INTERRUPTIBLE;
    mixed.next = new MixedProducer(m0, m1).entry;
    int mixedStatus = Dispatcher.run(mixed);
    check("mixed result crosses mask status=" + mixedStatus + " fault=" + mixed.faultMessage(),
        mixedStatus == Abi.DONE && mixed.r[0] == m0 && mixed.r[1] == m1
            && mixed.w[0] == 11 && mixed.w[1] == 12 && mixed.mask == Abi.UNMASKED);
    // Non-vacuous validation: stale registers above the exact extent still
    // fault through a transparent mask (the opaque Stop geometry governs).
    Fiber stale = fiber(128);
    stale.pushInfo(Stop.frame(0, 1));
    if (!MaskFrame.push(stale, Abi.UNMASKED)) {
      throw new AssertionError("stale mask push failed: " + stale.faultMessage());
    }
    stale.mask = Abi.MASKED_INTERRUPTIBLE;
    stale.next = new StaleProducer(new Box(5), 6).entry;
    int staleStatus = Dispatcher.run(stale);
    check("stale register above exact extent faults",
        staleStatus == Abi.FAULT && stale.faultMessage() != null
            && stale.faultMessage().contains("stale before <mask>"));
    // Same for a void geometry: any live ref through the mask is stale.
    Fiber voidStale = fiber(128);
    voidStale.pushInfo(Stop.frame(0, 0));
    if (!MaskFrame.push(voidStale, Abi.UNMASKED)) {
      throw new AssertionError("void stale mask push failed: " + voidStale.faultMessage());
    }
    voidStale.next = new Producer(new Box(6), 0).entry;
    int voidStaleStatus = Dispatcher.run(voidStale);
    check("live ref above void extent faults",
        voidStaleStatus == Abi.FAULT && voidStale.faultMessage() != null
            && voidStale.faultMessage().contains("stale before <mask>"));
  }

  private static final class MixedProducer extends Code {
    final Object first;
    final Object second;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "r5-mixed", 0, 0, 0, 0);

    MixedProducer(Object first, Object second) {
      this.first = first;
      this.second = second;
    }

    @Override public int run(int label, Fiber f) {
      f.w[0] = 11;
      f.w[1] = 12;
      f.r[0] = first;
      f.r[1] = second;
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static final class StaleProducer extends Code {
    final Object value;
    final int staleReg;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "r5-stale", 0, 0, 0, 0);

    StaleProducer(Object value, int staleReg) {
      this.value = value;
      this.staleReg = staleReg;
    }

    @Override public int run(int label, Fiber f) {
      f.r[0] = value;
      f.r[staleReg] = new Box(99);
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  public static void main(String[] args) {
    catchMasks();
    catchRetryPreserved();
    reserveSpillCap();
    maskResultExtent();
    System.out.println("catchmaskrestore-cases " + checks + " failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
