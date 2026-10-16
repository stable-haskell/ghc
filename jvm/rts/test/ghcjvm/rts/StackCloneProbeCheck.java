// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Probe4 fixture/source investigation probes (fresh names; frozen assertions
 * untouched).
 *
 * <p>StackCloneCheck probe4's async-delivery leg fails on one check: {@code
 * probe4 handler boundary coherent} expects the handler-boundary snapshot to
 * list exactly {@code [<stop>]} (StackCloneCheck.java, handler leg), but the
 * capture lists {@code [<stop>, <mask>]}. That failure is BOUND to the oracle
 * owner: this file never edits those assertions and never re-bisects; it pins
 * the observed boundary so the fix lands on the right side.
 *
 * <p>Finding (continuation-capture scope): the clone is faithful — the
 * handler-boundary snapshot exactly matches the live explicit stack at
 * handler entry (names, depths, totals) — and the capture satisfies the
 * materialized-safe-point discipline (the mask-restore frame is spilled on
 * the stack; nothing is read from Java locals). The {@code <mask>} frame is
 * the pinned catch-unwind install: {@link CatchFrame#unwind} pops the catch
 * and {@code installHandler} pushes a mask-restore frame carrying the
 * raise-context word (CatchFrame.java), so the handler runs masked and the
 * pre-catch mask is restored when the handler returns. The stale side is the
 * fixture's expected frame list, which predates (or ignores) that install.
 * Updating the frozen expectation belongs to the oracle owner or Main, not to
 * this slice.
 */
public final class StackCloneProbeCheck {
  private StackCloneProbeCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    handlerBoundaryShape();
    noMarkerVariant();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("p4b-probe-cases " + passed);
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void pushApplyR(Fiber f, Object payload) {
    if (!f.reserve(0, 2)) {
      throw new AssertionError("apply/r reserve");
    }
    f.pushR(payload);
    f.pushInfo(ApplyFrame.ref());
  }

  private static List<String> frameNames(List<StackClone.Frame> frames) {
    ArrayList<String> names = new ArrayList<>(frames.size());
    for (StackClone.Frame fr : frames) {
      names.add(fr.info().name);
    }
    return names;
  }

  /** Top-first frame names from a live stack summary. */
  private static List<String> summaryNames(String summary) {
    ArrayList<String> names = new ArrayList<>();
    for (String line : summary.split("\n")) {
      String trim = line.trim();
      if (trim.isEmpty()) {
        continue;
      }
      names.add(trim.split(" ")[0]);
    }
    return names;
  }

  private static void handlerBoundaryShape() {
    Fiber f = fiber();
    P4BHandler handler = new P4BHandler();
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
      check("p4b: catch push", false, "reserve failed");
      return;
    }
    Object markerPayload = new Object();
    pushApplyR(f, markerPayload);
    StackClone.Snapshot pre;
    try {
      pre = StackClone.snapshot(f);
    } catch (StackClone.CloneFailedException e) {
      check("p4b: pre-delivery snapshot", false, e.reason() + ": " + e.getMessage());
      return;
    }
    check("p4b: pre-delivery lists catch and marker",
        frameNames(pre.framesBottomFirst()).equals(List.of("<stop>", "<catch>", "<apply/r>")),
        frameNames(pre.framesBottomFirst()).toString());
    boolean preHasMarker = false;
    for (StackClone.Frame fr : pre.framesBottomFirst()) {
      for (Object r : fr.refs()) {
        preHasMarker |= r == markerPayload;
      }
    }
    check("p4b: pre-delivery snapshot holds the marker payload", preHasMarker, "marker missing");

    f.enqueueAsync(new AsyncReq(1L, new HsException(HsException.USER, "ping"), "p4b"));
    f.next = handler.self;
    handler.armed.set(true);
    int st = Dispatcher.run(f);
    check("p4b: async run completes through the handler",
        st == Abi.DONE && handler.ran.get(), "st=" + st + " ran=" + handler.ran.get());
    if (handler.captured == null) {
      check("p4b: handler captured", false, "no snapshot");
      return;
    }
    check("p4b: handler boundary lists stop and mask",
        frameNames(handler.captured.framesBottomFirst()).equals(List.of("<stop>", "<mask>")),
        frameNames(handler.captured.framesBottomFirst()).toString());

    // Fidelity: the snapshot matches the live explicit stack observed at
    // handler entry, so the clone path is exonerated; only the expected
    // frame list in the frozen check disagrees.
    List<String> liveTopFirst = summaryNames(handler.liveSummary);
    List<String> snapTopFirst = frameNames(handler.captured.framesTopFirst());
    check("p4b: snapshot names match the live stack at handler entry",
        snapTopFirst.equals(liveTopFirst), "snap=" + snapTopFirst + " live=" + liveTopFirst);
    check("p4b: snapshot totals match the live depths",
        handler.captured.totalWords() == handler.liveWords
            && handler.captured.totalRefs() == handler.liveRefs,
        "clone=" + handler.captured.totalWords() + "w/" + handler.captured.totalRefs()
            + "r live=" + handler.liveWords + "w/" + handler.liveRefs + "r");

    StackClone.Frame mask = handler.captured.framesTopFirst().get(0);
    check("p4b: mask frame carries the raise-context word",
        "<mask>".equals(mask.info().name) && mask.words().length == 1
            && mask.words()[0] == Abi.UNMASKED && mask.refs().length == 0,
        "words=" + java.util.Arrays.toString(mask.words()));
    check("p4b: handler runs masked with the delivered payload",
        handler.maskAtEntry == Abi.MASKED_INTERRUPTIBLE && "ping".equals(handler.r0AtEntry),
        "mask=" + handler.maskAtEntry + " r0=" + handler.r0AtEntry);

    boolean markerSurvived = false;
    for (StackClone.Frame fr : handler.captured.framesBottomFirst()) {
      for (Object r : fr.refs()) {
        markerSurvived |= r == markerPayload;
      }
    }
    check("p4b: marker above the catch is unwound, absent at the boundary",
        !markerSurvived, "marker leaked into handler snapshot");
    check("p4b: handler return restores the pre-catch mask",
        f.mask == Abi.UNMASKED, "mask=" + f.mask);
  }

  /**
   * Without any marker frame the handler boundary is still stop-plus-mask:
   * the mask comes from the catch install, not from the unwound marker.
   */
  private static void noMarkerVariant() {
    Fiber f = fiber();
    P4BHandler handler = new P4BHandler();
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
      check("p4b: plain catch push", false, "reserve failed");
      return;
    }
    f.enqueueAsync(new AsyncReq(2L, new HsException(HsException.USER, "pong"), "p4b-plain"));
    f.next = handler.self;
    handler.armed.set(true);
    int st = Dispatcher.run(f);
    check("p4b: plain async run completes",
        st == Abi.DONE && handler.ran.get(), "st=" + st);
    if (handler.captured == null) {
      check("p4b: plain handler captured", false, "no snapshot");
      return;
    }
    check("p4b: plain handler boundary is stop and mask",
        frameNames(handler.captured.framesBottomFirst()).equals(List.of("<stop>", "<mask>")),
        frameNames(handler.captured.framesBottomFirst()).toString());
    check("p4b: plain handler got its payload", "pong".equals(handler.r0AtEntry),
        "r0=" + handler.r0AtEntry);
  }

  /** Catch handler capturing the delivery boundary (fresh probe4-style fixture). */
  private static final class P4BHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "p4b-handler", 0, 1, 0, 0);
    private final AtomicBoolean armed = new AtomicBoolean();
    private final AtomicBoolean ran = new AtomicBoolean();
    private StackClone.Snapshot captured;
    private String liveSummary;
    private int liveWords;
    private int liveRefs;
    private int maskAtEntry;
    private Object r0AtEntry;

    @Override
    public int run(int label, Fiber f) {
      if (!armed.get()) {
        return f.fault("handler ran unarmed");
      }
      ran.set(true);
      liveSummary = f.stackSummary();
      liveWords = f.stackDepthWords();
      liveRefs = f.stackDepthRefs();
      maskAtEntry = f.mask;
      r0AtEntry = f.r[0];
      try {
        captured = StackClone.snapshot(f);
      } catch (StackClone.CloneFailedException e) {
        return f.fault("clone failed: " + e.reason());
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
