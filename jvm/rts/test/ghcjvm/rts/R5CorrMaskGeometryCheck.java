// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * R5 correction 1: {@link MaskFrame} declares the EXACT live result geometry
 * (zero consumed registers; transparency comes from the opaque-receiver rule
 * in {@link Fiber}, not from a blanket {@code refArgs=64}).
 *
 * <p>Discriminates the retained {@code refArgs=64} delta: under it the
 * stale-rejection cases below pass vacuously (no fault) and the snapshot
 * direct prefix claims the whole bank (64). Post-correction the checking
 * live extent rejects stale registers above the exact in-flight geometry
 * and the direct prefix claims nothing for a mask entry.
 *
 * <p>Retention note (pre-existing baseline, not this delta's): a mask entry
 * contributes an empty direct prefix, so the in-flight result is NOT a
 * direct root; it stays reachable through the baseline whole-bank copies
 * ({@code rRegs} clone plus {@code resumeSnap}, which already copies and
 * traces the whole register bank). The snapshot case pins that story.
 */
public final class R5CorrMaskGeometryCheck {
  private R5CorrMaskGeometryCheck() {}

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
    if (!(info.wordSlots == words.length
        && info.refSlots == refs.length
        && f.reserve(words.length, refs.length + 1))) {
      throw new AssertionError(
          "test setup reserve failed for " + info.name + ": " + f.faultMessage());
    }
    for (long word : words) {
      f.pushW(word);
    }
    for (Object ref : refs) {
      f.pushR(ref);
    }
    f.pushInfo(info);
  }

  private static final class Producer extends Code {
    final Object value;
    final long word;
    final Object stale;
    final int staleReg;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "r5corr-produce", 0, 0, 0, 0);

    Producer(Object value, long word) {
      this(value, word, null, -1);
    }

    Producer(Object value, long word, Object stale, int staleReg) {
      this.value = value;
      this.word = word;
      this.stale = stale;
      this.staleReg = staleReg;
    }

    @Override
    public int run(int label, Fiber f) {
      f.w[0] = word;
      f.r[0] = value;
      if (staleReg >= 0) {
        f.r[staleReg] = stale;
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static final class MixedProducer extends Code {
    final Object first;
    final Object second;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "r5corr-mixed", 0, 0, 0, 0);

    MixedProducer(Object first, Object second) {
      this.first = first;
      this.second = second;
    }

    @Override
    public int run(int label, Fiber f) {
      f.w[0] = 11;
      f.w[1] = 12;
      f.r[0] = first;
      f.r[1] = second;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Forwarder declaring a lifted result: fills segments without hiding geometry. */
  private static final class FwdFrame extends Code {
    static final FwdFrame CODE = new FwdFrame();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "r5corr-fwd", 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.popR();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  private static void metadata() {
    Info mask = MaskFrame.frame();
    check("mask keeps one-word zero-ref storage",
        mask.wordSlots == 1 && mask.refSlots == 0 && mask.kind == Abi.RETURN_POINT);
    check("mask consumes no registers (exact, not the full bank)",
        mask.wordArgs == 0 && mask.refArgs == 0);
  }

  private static void exactCrossing() {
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
    if (!MaskFrame.push(nested, Abi.UNMASKED)
        || !MaskFrame.push(nested, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("nested mask push failed: " + nested.faultMessage());
    }
    nested.mask = Abi.MASKED_UNINTERRUPTIBLE;
    nested.next = new Producer(two, 0).entry;
    int nestedStatus = Dispatcher.run(nested);
    check("lifted result crosses nested masks status=" + nestedStatus,
        nestedStatus == Abi.DONE && nested.r[0] == two && nested.mask == Abi.UNMASKED);
    // VOID result through a mask frame (no incoming ref required).
    Fiber empty = fiber(128);
    empty.pushInfo(Stop.frame(0, 0));
    if (!MaskFrame.push(empty, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("void mask push failed: " + empty.faultMessage());
    }
    empty.mask = Abi.UNMASKED;
    empty.next = new Producer(null, 0).entry;
    int emptyStatus = Dispatcher.run(empty);
    check("void result crosses mask",
        emptyStatus == Abi.DONE && empty.r[0] == null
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
    check("word result crosses mask",
        wordStatus == Abi.DONE && worded.w[0] == 7 && worded.r[0] == null
            && worded.mask == Abi.UNMASKED);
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
        mixedStatus == Abi.DONE && mixed.r[0] == m0 && mixed.r[1] == m1 && mixed.w[0] == 11
            && mixed.w[1] == 12 && mixed.mask == Abi.UNMASKED);
  }

  private static void staleRejected() {
    // A stale register above the exact lifted extent must fault, not pass
    // vacuously: the checking live extent sees through the transparent mask
    // to the Stop(0,1) geometry below it.
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(0, 1));
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("stale mask push failed: " + f.faultMessage());
    }
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    f.next = new Producer(new Box(9), 0, new Box(99), 5).entry;
    int status = Dispatcher.run(f);
    check("stale r[5] above lifted extent faults (non-vacuous)",
        status == Abi.FAULT && f.faultMessage() != null
            && f.faultMessage().contains("stale before <mask>"));
    // Same for a void geometry: any live ref through the mask is stale.
    Fiber empty = fiber(128);
    empty.pushInfo(Stop.frame(0, 0));
    if (!MaskFrame.push(empty, Abi.UNMASKED)) {
      throw new AssertionError("void stale mask push failed: " + empty.faultMessage());
    }
    empty.next = new Producer(new Box(10), 0).entry;
    int emptyStatus = Dispatcher.run(empty);
    check("live r[0] above void extent faults",
        emptyStatus == Abi.FAULT && empty.faultMessage() != null
            && empty.faultMessage().contains("stale before <mask>"));
  }

  private static void directPrefix() throws Exception {
    // A mask entry contributes an EMPTY direct register prefix: the snapshot
    // must not mislabel the whole bank as live roots. The in-flight result
    // stays reachable through the baseline whole-bank copies (rRegs clone
    // plus the resume snap), which predate this delta.
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(0, 1));
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("prefix mask push failed: " + f.faultMessage());
    }
    Object live = new Box(11);
    f.r[0] = live;
    f.next = MaskFrame.frame();
    RootSnapshot snap = new RootSnapshot.Builder().addFiber(f).build();
    check("snapshot captures the fiber", snap.fibers().size() == 1);
    RootSnapshot.FiberRoots roots = snap.fibers().get(0);
    check("mask direct prefix is empty (exact, not 64)", roots.liveRefArgs == 0);
    check("in-flight result retained in the bank copy", roots.rRegs[0] == live);
    check("baseline resume copy present", roots.resume != null);
  }

  private static void maskAboveUnderflow() {
    // A mask pushed at a spill boundary sits above an underflow link; the
    // exact extent resolves through the link to the saved segment's top.
    Fiber f = fiber(4096);
    if (!f.reserve(0, 1)) {
      throw new AssertionError("stop reserve failed: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < Abi.INITIAL_STACK - 1; i++) {
      push(f, FwdFrame.FRAME, new long[0]);
    }
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("spilled mask push failed: " + f.faultMessage());
    }
    boolean linked;
    try {
      linked = StackClone.snapshot(f, 20_000).framesTopFirst().stream()
          .anyMatch(StackClone.Frame::isUnderflowLink);
    } catch (StackClone.CloneFailedException failed) {
      throw new AssertionError(failed);
    }
    check("mask sits above a spill link", linked);
    Object one = new Box(12);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    f.next = new Producer(one, 0).entry;
    int status = Dispatcher.run(f);
    check("lifted result crosses mask above underflow status=" + status,
        status == Abi.DONE && f.r[0] == one && f.mask == Abi.UNMASKED);
    // Stale above the linked exact extent still faults.
    Fiber g = fiber(4096);
    if (!g.reserve(0, 1)) {
      throw new AssertionError("stop reserve failed: " + g.faultMessage());
    }
    g.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < Abi.INITIAL_STACK - 1; i++) {
      push(g, FwdFrame.FRAME, new long[0]);
    }
    if (!MaskFrame.push(g, Abi.UNMASKED)) {
      throw new AssertionError("spilled mask push failed: " + g.faultMessage());
    }
    g.mask = Abi.MASKED_INTERRUPTIBLE;
    g.next = new Producer(new Box(13), 0, new Box(98), 5).entry;
    int staleStatus = Dispatcher.run(g);
    check("stale above linked extent faults",
        staleStatus == Abi.FAULT && g.faultMessage() != null
            && g.faultMessage().contains("stale before <mask>"));
  }

  public static void main(String[] args) throws Exception {
    metadata();
    exactCrossing();
    staleRejected();
    directPrefix();
    maskAboveUnderflow();
    System.out.println("r5corr-mask-geometry " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
