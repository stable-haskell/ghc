// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * W312 (INV-QUAL-007) triad for StackDecodeCursor/Facade chunk boundaries,
 * StackCapture prompt walks, ContinueResume labels, large-bitmap bank
 * publication, PromptTag uniqueness, RaiseOps null legs, and Bco drift.
 * Regression legs: ContinueResume.info(label) silently accepted any label,
 * and getLargeBitmap published r[0] before a short w bank threw a raw
 * ArrayIndexOutOfBoundsException (polluting the r bank). Invalid cursors
 * from StackDecodeCursor.at stay representable by design; the facade
 * resolve gate refusing them typed is pinned as a negative leg.
 */
public final class StackRaisePromptW312Check {
  private StackRaisePromptW312Check() {}

  private static int failures;
  private static int checks;

  private static void ck(String name, boolean ok) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name);
    if (!ok) {
      failures++;
    }
  }

  private static final class NopCode extends Code {
    @Override public int run(int label, Fiber f) { return Abi.RETURN; }
    @Override public Info info(int label) { throw new UnsupportedOperationException("nop"); }
  }

  private static Info retFrame(String name, int words, int refs) {
    return Info.block(new NopCode(), 0, Abi.RETURN_POINT, name, 0, 0, words, refs);
  }

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void push(Fiber f, Info info, long[] words, Object... refs) {
    if (!f.reserve(words.length, refs.length + 1)) {
      throw new AssertionError("reserve failed: " + info.name);
    }
    for (long w : words) { f.pushW(w); }
    for (Object r : refs) { f.pushR(r); }
    f.pushInfo(info);
  }

  private static StackClone.Snapshot snapshotOf(Fiber f) throws Exception {
    return StackClone.snapshot(f);
  }

  /** Virtual offset of the named frame in segment 0 (offsets run top-first). */
  private static long offsetOf(StackClone.Snapshot s, String name) throws Exception {
    long at = 0;
    java.util.List<StackClone.Frame> frames = s.framesBottomFirst();
    for (int i = frames.size() - 1; i >= 0; i--) {
      StackClone.Frame frame = frames.get(i);
      if (frame.segmentIndex() != 0) { continue; }
      if (frame.info().name.equals(name)) { return at; }
      at += StackDecodeLayout.frameWords(frame);
    }
    throw new AssertionError("frame missing: " + name);
  }

  public static void main(String[] args) throws Exception {
    // ---------- regression: ContinueResume.info(label) ----------
    Info contFrame = ContinueResume.frame();
    ck("pos-continue-info0", contFrame.code.info(0) == contFrame);
    boolean refusedPos = false;
    boolean refusedNeg = false;
    try { contFrame.code.info(1); } catch (IllegalArgumentException e) {
      refusedPos = e.getMessage() != null && e.getMessage().contains("1");
    }
    try { contFrame.code.info(-1); } catch (IllegalArgumentException e) {
      refusedNeg = e.getMessage() != null && e.getMessage().contains("-1");
    }
    ck("reg-continue-info-label1-refused", refusedPos);
    ck("reg-continue-info-label-neg-refused", refusedNeg);
    Fiber rf = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    ck("pos-continue-run0-returns", contFrame.code.run(0, rf) == Abi.RETURN);
    ck("neg-continue-run7-faults", contFrame.code.run(7, rf) == Abi.FAULT);

    // ---------- fixture stack: Stop / w64 / prompt+ret / (snapshot) ----------
    PromptTag tag = PromptTag.fresh();
    Fiber wf = fiber(1 << 16);
    push(wf, retFrame("w64", 64, 0), new long[64]);
    StackClone.Snapshot snap = snapshotOf(wf);
    long w64At = offsetOf(snap, "w64");

    // ---------- regression: StackDecodeCursor.at validation ----------
    ck("pos-cursor-at0", StackDecodeCursor.at(snap, 0).segmentIndex() == 0);
    ck("pos-cursor-top", StackDecodeCursor.top(snap).segmentIndex() == snap.segmentCount() - 1);
    // Invalid cursors stay representable tokens (StackDecodeFacadeCheck
    // relies on this); the facade/resolve gate must refuse them typed.
    boolean negCursor = false, overCursor = false, nullCursor = false;
    try { StackDecodeFacade.getStackFields(StackDecodeCursor.at(snap, -1)); }
      catch (StackClone.CloneFailedException e) { negCursor = true; }
    try { StackDecodeFacade.getStackFields(StackDecodeCursor.at(snap, snap.segmentCount())); }
      catch (StackClone.CloneFailedException e) { overCursor = true; }
    try { StackDecodeFacade.getStackFields(StackDecodeCursor.at(null, 0)); }
      catch (StackClone.CloneFailedException e) { nullCursor = true; }
    ck("neg-cursor-at-negative-refused", negCursor);
    ck("neg-cursor-at-overflow-refused", overCursor);
    ck("neg-cursor-at-null-refused", nullCursor);

    // ---------- positive: facade chunk walk + large bitmap 64 ----------
    ck("pos-facade-fields", StackDecodeFacade.getStackFields(snap) > 0);
    ck("pos-cursor-carrier-equal-fields",
        StackDecodeFacade.getStackFields(StackDecodeCursor.at(snap, 0))
            == StackDecodeFacade.getStackFields(snap));
    Fiber res = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    StackDecodeFacade.getLargeBitmap(res, snap, w64At);
    Addr img = (Addr) res.r[0];
    ck("pos-large64-size", res.w[0] == 64);
    ck("pos-large64-words",
        img != null && img.readInt64OffAt(0) == -1L && img.readInt64OffAt(8) == 0L);
    ck("pos-large64-span", ((NativeSegment) img.owner).byteSize() == 16);

    // ---------- regression: short w bank must not pollute r bank ----------
    Fiber shortW = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Object sentinel = new Object();
    shortW.r = new Object[] {sentinel};
    shortW.w = new long[0];
    boolean typedFault = false;
    boolean rawAioobe = false;
    try {
      StackDecodeFacade.getLargeBitmap(shortW, snap, w64At);
    } catch (StackClone.CloneFailedException e) {
      typedFault = true;
    } catch (ArrayIndexOutOfBoundsException e) {
      rawAioobe = true;
    }
    ck("reg-large-shortbank-typed-fault", typedFault && !rawAioobe);
    ck("reg-large-shortbank-r-unsullied", shortW.r[0] == sentinel);

    // ---------- negative: bad carriers / wrong offsets ----------
    boolean badCarrier = false;
    boolean nullCarrier = false;
    boolean midFrame = false;
    try { StackDecodeFacade.getStackFields("bogus"); }
      catch (StackClone.CloneFailedException e) { badCarrier = true; }
    try { StackDecodeFacade.getStackFields(null); }
      catch (StackClone.CloneFailedException e) { nullCarrier = true; }
    try { StackDecodeFacade.getStackFields(snap); StackDecodeFacade.getLargeBitmap(res, snap, w64At + 1); }
      catch (StackClone.CloneFailedException e) { midFrame = true; }
    ck("neg-facade-bad-carrier", badCarrier);
    ck("neg-facade-null-carrier", nullCarrier);
    ck("neg-facade-midframe-offset", midFrame);

    // ---------- positive/negative: PromptTag + StackCapture ----------
    PromptTag tag2 = PromptTag.fresh();
    PromptTag tag3 = PromptTag.fresh();
    ck("pos-prompttag-distinct", tag != tag2 && tag2 != tag3 && tag != tag3);
    Fiber pf = fiber(4096);
    push(pf, PromptFrame.frame(), new long[0], (Object) tag);
    push(pf, retFrame("above", 2, 1), new long[] {5, 6}, new Object());
    StackCapture.Segment seg = StackCapture.topSegmentAbove(pf, tag);
    ck("pos-capture-segment", seg.words() == 2 && seg.refs() == 2 && seg.frames() == 1);
    ck("pos-capture-format", StackCapture.formatSegment(pf, tag)
        .equals("Segment(words=2, refs=2, frames=1)"));
    boolean wrongTag = false;
    try { StackCapture.topSegmentAbove(pf, tag2); }
      catch (IllegalArgumentException e) { wrongTag = true; }
    ck("neg-capture-wrong-tag", wrongTag);
    boolean nullTag = false;
    try { StackCapture.topSegmentAbove(pf, null); }
      catch (NullPointerException e) { nullTag = true; }
    ck("neg-capture-null-tag", nullTag);

    // ---------- RaiseOps null legs ----------
    ck("pos-raise", RaiseOps.raise(rf, new Object()) == Abi.RAISE);
    ck("neg-raise-null-payload-faults", RaiseOps.raise(rf, null) == Abi.FAULT);
    boolean nullFiber = false;
    try { RaiseOps.raise(null, new Object()); }
      catch (NullPointerException e) { nullFiber = true; }
    ck("neg-raise-null-fiber-throws", nullFiber);

    // ---------- Bco dialect drift (alias shrink fails closed) ----------
    HsArray ptrs = HsArray.newFilled(1, new Object());
    long[] bmp = {0L};
    ByteArray instrs = new ByteArray(6);
    byte[] program = {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) { instrs.writeInt8(i, program[i]); }
    Bco bco = new Bco(instrs, new ByteArray(0), ptrs, 0, bmp);
    ck("pos-bco-recheck-clean", bco.recheck() == null);
    bmp[0] = 99L;
    ck("pos-bco-bitmap-copied", bco.bitmap()[0] == 0L && bco.recheck() == null);
    ptrs.shrink(0);
    ck("neg-bco-shrink-refused", bco.recheck() != null);

    System.out.println("StackRaisePromptW312Check: " + checks + " checks, "
        + failures + " failures");
    if (failures != 0) {
      throw new AssertionError(failures + " failures");
    }
    System.out.println("w312-stack-raise-prompt PASS");
  }
}
