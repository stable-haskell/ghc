// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Compiled frame-fusion parity check (INV-QUAL-007 triad): the generated
 * case-enter shape {@code reserve; pushR(captures)/pushW; pushR(last);
 * pushContinuation(info)} fused to {@code pushRefFrame(last, info)}, and
 * the entry shape {@code popR(discard info); popR(last)} fused to {@code
 * popRefFrame()}, must land on identical explicit-stack state.
 *
 * <p>Safety assessment (read against {@code Fiber}, {@code Stack} and the
 * generated disassembly, which contains zero fused sites today):
 *
 * <ul>
 * <li>Safepoints: neither fused body polls, locks, or calls out on the hot
 * path (INV-STACK-001/003); the pair they replace has no safepoint between
 * its halves either, so no live Haskell state exists only in a Java local
 * across a safe point in either shape. The one call either pop shape can
 * reach, {@code truncateCausalToRsp}, is a pure monotonic array trim and
 * the fused pop runs it once to the final depth where the pair runs it
 * twice; the intermediate depth is unobservable (no bounce inside).</li>
 * <li>Reserve/migration: {@code reserve(words, refs)} is emitted by the
 * caller before any push in both shapes and is the only spill/growth gate
 * (a spill installs the underflow link pair inside that same reserve).
 * Fusion changes no slot count: the fused push still occupies last-ref +
 * Info (2 refs), so the reserve total is unchanged and a refused reserve
 * must still write zero slots. This check pins that gate, including the
 * exact-fit boundary.</li>
 * <li>Checking state: {@code Fiber.pushRefFrame} hoists the special-frame
 * refusal before either store, so a refused fused push is atomic; the
 * unfused pair strands the already-pushed ref slot. The fused shape is
 * strictly safer here, not identical — pinned as the regression leg.</li>
 * <li>Word interleaving: the fused push/pop touch only the two top ref
 * slots, never the word lane, so captures pushed in either lane order
 * keep their per-lane order (pinned below).</li>
 * <li>Fusion invariants: identical slot order/count, exactly one {@code
 * framesPushed} increment (from the Info half) per fused push, both ref
 * slots nulled on pop (INV-HEAP-002), one monotonic causal truncate.</li>
 * </ul>
 *
 * <p>Positive legs prove push/pop parity on identical seeded states across
 * lane geometries; negative legs prove refused reserves, refused special
 * pushes, and short-stack pops fail closed with no mutation on the fused
 * shape.
 */
public final class CompiledFrameFusionParityCheck {
  private CompiledFrameFusionParityCheck() {}

  private static int failures;

  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) {
      failures++;
    }
  }

  private static void check(String leg, boolean ok, Object detail) {
    check(leg, ok);
    if (!ok) {
      System.out.println("  detail: " + detail);
    }
  }

  /** Ordinary return-point code: no unwind override, so UNWIND_NORMAL. */
  private static final class Leaf extends Code {
    final Info self;

    Leaf(String name, int wordSlots, int refSlots) {
      self =
          Info.block(this, 0, Abi.RETURN_POINT, name, 0, refSlots, wordSlots, refSlots);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber fiber(boolean checking) {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, checking);
  }

  /** Whole observable stack state reachable from the same package. */
  private static boolean snapEquals(Fiber a, Fiber b) {
    if (a.depthRefs() != b.depthRefs()
        || a.depthWords() != b.depthWords()
        || a.framesPushed != b.framesPushed
        || a.rsp != b.rsp) {
      return false;
    }
    for (int i = 0; i < a.rsp; i++) {
      if (a.rs[i] != b.rs[i]) {
        return false;
      }
    }
    return true;
  }

  private static boolean snapEquals(Fiber a, int refs, int words, long pushed) {
    return a.depthRefs() == refs
        && a.depthWords() == words
        && a.framesPushed == pushed
        && a.rsp == refs;
  }

  /**
   * Seed captures and words (no Info yet), codegen-style: one reserve for
   * the whole frame including the fused pair's two ref slots, then the
   * per-lane pushes in order.
   */
  private static boolean seed(Fiber f, Object[] caps, long[] words, Object last, Info info) {
    if (!f.reserve(words.length, caps.length + 2)) {
      return false;
    }
    for (Object c : caps) {
      f.pushR(c);
    }
    for (long w : words) {
      f.pushW(w);
    }
    f.pushR(last);
    f.pushContinuation(info);
    return true;
  }

  private static void pushParity(
      String tag, Object[] caps, long[] words, Object last, Info info) {
    Fiber u = fiber(false);
    Fiber x = fiber(false);
    boolean ru = u.reserve(words.length, caps.length + 2);
    boolean rx = x.reserve(words.length, caps.length + 2);
    for (Fiber f : new Fiber[] {u, x}) {
      for (Object c : caps) {
        f.pushR(c);
      }
      for (long w : words) {
        f.pushW(w);
      }
    }
    long beforeU = u.framesPushed;
    long beforeX = x.framesPushed;
    u.pushR(last);
    u.pushContinuation(info);
    x.pushRefFrame(last, info);
    check(
        tag + "-push-parity",
        ru && rx && snapEquals(u, x) && u.topInfo() == info && x.topInfo() == info,
        "u=" + u.depthRefs() + "w/" + u.depthWords() + " x=" + x.depthRefs() + "w/"
            + x.depthWords());
    check(
        tag + "-push-one-framespushed",
        u.framesPushed - beforeU == 1 && x.framesPushed - beforeX == 1,
        "u=" + (u.framesPushed - beforeU) + " x=" + (x.framesPushed - beforeX));
    check(
        tag + "-push-slot-order",
        x.rs[x.rsp - 2] == last
            && x.depthWords() == words.length
            && x.depthRefs() == caps.length + 2);
    for (int i = words.length - 1; i >= 0; i--) {
      check(tag + "-saved-word-" + i, u.popW() == words[i] && x.popW() == words[i]);
    }
  }

  private static void popParity(
      String tag, Object[] caps, long[] words, Object last, Info info) {
    Fiber u = fiber(false);
    Fiber x = fiber(false);
    boolean ru = seed(u, caps, words, last, info);
    boolean rx = seed(x, caps, words, last, info);
    long pushedU = u.framesPushed;
    Object discU = u.popR();
    Object gotU = u.popR();
    Object gotX = x.popRefFrame();
    check(
        tag + "-pop-parity",
        ru && rx && discU == info && gotU == last && gotX == last && snapEquals(u, x),
        "gotU=" + gotU + " gotX=" + gotX);
    // Both popped ref slots nulled on both shapes (INV-HEAP-002).
    check(tag + "-pop-nulls-both", u.rs[u.rsp] == null && u.rs[u.rsp + 1] == null
        && x.rs[x.rsp] == null && x.rs[x.rsp + 1] == null);
    check(
        tag + "-pop-framespushed-untouched",
        u.framesPushed == pushedU && x.framesPushed == pushedU);
    // Word lane and remaining captures drain in the same order.
    boolean drain = true;
    for (int i = words.length - 1; i >= 0; i--) {
      drain &= u.popW() == words[i] && x.popW() == words[i];
    }
    for (int i = caps.length - 1; i >= 0; i--) {
      drain &= u.popR() == caps[i] && x.popR() == caps[i];
    }
    check(tag + "-pop-drain-order", drain && snapEquals(u, x));
  }

  private static void reserveBoundaryLegs() {
    // Exact fit: 6 seeded refs + the pair's 2 slots == limit 8.
    Fiber fitU = new Fiber(Abi.DEFAULT_FUEL, 8, false);
    Fiber fitX = new Fiber(Abi.DEFAULT_FUEL, 8, false);
    for (int i = 0; i < 6; i++) {
      Object seed = new Object();
      fitU.pushR(seed);
      fitX.pushR(seed);
    }
    Info info = new Leaf("fusion-fit", 0, 8).self;
    boolean okU = fitU.reserve(0, 2);
    boolean okX = fitX.reserve(0, 2);
    fitU.pushR("last");
    fitU.pushContinuation(info);
    fitX.pushRefFrame("last", info);
    check("pos-reserve-exact-fit-parity", okU && okX && snapEquals(fitU, fitX),
        "depthU=" + fitU.depthRefs() + " depthX=" + fitX.depthRefs());

    // One slot over: the reserve refuses before either shape pushes.
    Fiber oU = new Fiber(Abi.DEFAULT_FUEL, 8, false);
    Fiber oX = new Fiber(Abi.DEFAULT_FUEL, 8, false);
    for (int i = 0; i < 7; i++) {
      Object seed = new Object();
      oU.pushR(seed);
      oX.pushR(seed);
    }
    long pushedU = oU.framesPushed;
    long pushedX = oX.framesPushed;
    boolean failU = oU.reserve(0, 2);
    boolean failX = oX.reserve(0, 2);
    check(
        "neg-reserve-refused-no-push-parity",
        !failU
            && !failX
            && oU.reserveFailed() == Abi.RAISE
            && oX.reserveFailed() == Abi.RAISE
            && snapEquals(oU, oX)
            && snapEquals(oU, 7, 0, pushedU)
            && snapEquals(oX, 7, 0, pushedX),
        "failU=" + failU + " failX=" + failX);
    // The guarded fused spelling agrees: false, zero slots written.
    check(
        "neg-trypush-refused-no-write",
        !oX.tryPushRefFrame("last", info) && snapEquals(oX, 7, 0, pushedX));
  }

  private static void checkingRefusalLegs() {
    Info special = CatchFrame.frame();
    check("pos-premise-special-unwindkind", special.unwindKind != Info.UNWIND_NORMAL);
    Info normal = new Leaf("fusion-normal", 0, 2).self;
    check("pos-premise-normal-unwindkind", normal.unwindKind == Info.UNWIND_NORMAL);

    // Regression: on a checking fiber the fused push refuses atomically;
    // the unfused pair strands its ref slot (the hazard fusion removes).
    Fiber u = fiber(true);
    Fiber x = fiber(true);
    u.pushR("cap");
    x.pushR("cap");
    u.pushW(41L);
    x.pushW(41L);
    long pushed = u.framesPushed;
    boolean threwU = false;
    try {
      u.pushR("last");
      u.pushContinuation(special);
    } catch (IllegalStateException e) {
      threwU = true;
    }
    boolean threwX = false;
    try {
      x.pushRefFrame("last", special);
    } catch (IllegalStateException e) {
      threwX = true;
    }
    check("reg-checking-special-unfused-throws", threwU);
    check(
        "reg-checking-special-unfused-strands-slot",
        u.depthRefs() == 2 && u.rs[u.rsp - 1] == "last" && u.framesPushed == pushed,
        "depthU=" + u.depthRefs());
    check(
        "reg-checking-special-fused-throws",
        threwX);
    check(
        "reg-checking-special-fused-atomic",
        snapEquals(x, 1, 1, pushed) && x.rs[0] == "cap",
        "depthX=" + x.depthRefs());

    // Non-checking fibers accept the special on both shapes, identically.
    Fiber nU = fiber(false);
    Fiber nX = fiber(false);
    nU.pushR("cap");
    nX.pushR("cap");
    nU.pushR("last");
    nU.pushContinuation(special);
    nX.pushRefFrame("last", special);
    check("pos-nonchecking-special-parity", snapEquals(nU, nX) && nX.topInfo() == special);
  }

  private static void popUnderflowLegs() {
    // Regression: a one-slot stack half-pops under the unfused pair but
    // the fused pop refuses with the stack exactly as found.
    Fiber u = fiber(false);
    Fiber x = fiber(false);
    u.pushR("only");
    x.pushR("only");
    long pushed = x.framesPushed;
    boolean threwU = false;
    try {
      u.popR();
      u.popR();
    } catch (RuntimeException e) {
      threwU = true;
    }
    boolean threwX = false;
    try {
      x.popRefFrame();
    } catch (RuntimeException e) {
      threwX = true;
    }
    check(
        "reg-pop-one-slot-unfused-half-pops",
        threwU && u.depthRefs() == 0,
        "depthU=" + u.depthRefs());
    check(
        "reg-pop-one-slot-fused-atomic",
        threwX && snapEquals(x, 1, 0, pushed) && x.rs[0] == "only",
        "depthX=" + x.depthRefs());

    // Empty stack: the fused pop refuses and writes nothing.
    Fiber e = fiber(false);
    boolean threwE = false;
    try {
      e.popRefFrame();
    } catch (RuntimeException e2) {
      threwE = true;
    }
    check("neg-pop-empty-fused-refuses", threwE && snapEquals(e, 0, 0, 0L));
  }

  private static void rejectsUnderflow(String name, Runnable pop) {
    try {
      pop.run();
      check(name, false);
    } catch (ArrayIndexOutOfBoundsException expected) {
      check(name, true);
    }
  }

  private static void wordAndReferenceBoundaries() {
    Fiber f = fiber(false);
    rejectsUnderflow("empty-refs", f::popR);
    rejectsUnderflow("empty-words", f::popW);
    check("empty-depths-unchanged", snapEquals(f, 0, 0, 0));
    if (f.depthRefs() != 0 || f.depthWords() != 0) {
      return;
    }
    Object value = new Object();
    f.pushR(value);
    f.pushW(Long.MIN_VALUE);
    check("both-last-values", f.popR() == value && f.popW() == Long.MIN_VALUE);
    check("last-ref-cleared", f.rs[0] == null && snapEquals(f, 0, 0, 0));
    Info info = new Leaf("fusion-word", 1, 1).self;
    f.pushWordFrame(Long.MAX_VALUE, info);
    check("word-frame", f.topInfo() == info && f.popWordFrame() == Long.MAX_VALUE);
    check("word-frame-cleared", f.rs[0] == null && snapEquals(f, 0, 0, 1));
  }

  private static void incompleteWordFrame() {
    Fiber f = fiber(false);
    Info info = new Leaf("fusion-missing", 1, 1).self;
    f.pushContinuation(info);
    rejectsUnderflow("missing-word", f::popWordFrame);
    check("missing-word-preserves-info", snapEquals(f, 1, 0, 1) && f.topInfo() == info);

    Fiber g = fiber(false);
    g.pushW(-1L);
    rejectsUnderflow("missing-info", g::popWordFrame);
    check("missing-info-preserves-word", snapEquals(g, 0, 1, 0) && g.popW() == -1L);
  }

  public static void main(String[] args) {
    Object c0 = new Object();
    Object c1 = new Object();
    Object last = new Object();
    // [R=1 capture + last, W=1] and [R=2 captures + last, W=0] geometries,
    // plus a word-heavy shape to pin lane independence.
    pushParity("r1w1", new Object[] {c0}, new long[] {11L}, last,
        new Leaf("fusion-r1w1", 1, 2).self);
    pushParity("r2w0", new Object[] {c0, c1}, new long[0], last,
        new Leaf("fusion-r2w0", 0, 3).self);
    pushParity("r0w2", new Object[0], new long[] {21L, 22L}, last,
        new Leaf("fusion-r0w2", 2, 1).self);
    popParity("r1w1", new Object[] {c0}, new long[] {11L}, last,
        new Leaf("fusion-pr1w1", 1, 2).self);
    popParity("r2w0", new Object[] {c0, c1}, new long[0], last,
        new Leaf("fusion-pr2w0", 0, 3).self);
    popParity("r0w2", new Object[0], new long[] {21L, 22L}, last,
        new Leaf("fusion-pr0w2", 2, 1).self);
    reserveBoundaryLegs();
    checkingRefusalLegs();
    popUnderflowLegs();
    wordAndReferenceBoundaries();
    incompleteWordFrame();
    if (failures != 0) {
      System.out.println("compiled-frame-fusion-parity FAIL " + failures);
      System.exit(1);
    }
    System.out.println("compiled-frame-fusion-parity PASS");
  }
}
