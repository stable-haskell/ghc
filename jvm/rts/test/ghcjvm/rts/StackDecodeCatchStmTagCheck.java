// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Audit check for the catch-STM info-table tag (lane {@code rts-stack-decode-audit}).
 *
 * <p>Defect: {@link StackDecodeItbl#nativeTypeFor} had no arm for
 * {@link CatchStmFrame}, so a {@code <catchStm>} frame ({@code RETURN_POINT},
 * 0W/3R) fell through to the generic return rule and was mislabeled
 * {@code TAG_RET_SMALL} (30) with a fabricated small-bitmap layout. Native
 * ground truth ({@code rts/Exception.cmm} {@code CATCH_STM_FRAME}, cited by
 * {@link StmCatchOps}; {@code ClosureTypes.hs} declaration order
 * {@code ATOMICALLY_FRAME}, {@code CATCH_RETRY_FRAME},
 * {@code CATCH_STM_FRAME}) gives catch-STM its own frame type, and the
 * class contract of {@link StackDecodeItbl} states that STM frames map to
 * their native frame types. The repair maps {@code <catchStm>} to
 * {@code TAG_CATCH_STM_FRAME} (57).
 *
 * <p>Legs (tokens {@code cs:*}, pinned by the foundation triad):
 * regression ({@code cs:catchstm-tag-57}, {@code cs:catchstm-struct-tag},
 * {@code cs:catchstm-layout-zero}) fails on the pre-fix tree (tag 30) and
 * passes after; positive ({@code cs:+...}) pins the sibling STM tags, the
 * generic small/large boundary, and the end-to-end pair/registry shape;
 * negative ({@code cs:-...}) pins fail-closed mapping for unmapped kinds,
 * mid-frame offsets, wrong carriers, and unsullied banks.
 */
public final class StackDecodeCatchStmTagCheck {
  private StackDecodeCatchStmTagCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static final class NopCode extends Code {
    NopCode() {}

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("nop");
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /**
   * Pushes one frame with plain-Object payloads. The image lane keys on
   * exact {@link Info} identity plus extents only, never on payload
   * contents, so guest payloads are unnecessary here.
   */
  private static void pushFrame(Fiber f, Info info, long[] words, Object[] refs) {
    if (!f.reserve(words.length, refs.length + 1)) {
      throw new AssertionError("reserve failed for " + info.name);
    }
    for (long w : words) {
      f.pushW(w);
    }
    for (Object r : refs) {
      f.pushR(r);
    }
    f.pushInfo(info);
  }

  private static Object[] refs(int n) {
    Object[] out = new Object[n];
    for (int i = 0; i < n; i++) {
      out[i] = new Object();
    }
    return out;
  }

  public static void main(String[] args) {
    regressionCatchStmTag();
    positiveSiblingsAndBoundary();
    negativeFailClosed();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("StackDecodeCatchStmTagCheck: " + checks + " checks passed");
  }

  // ---------------------------------------------------------- regression

  private static void regressionCatchStmTag() {
    System.out.println("## regression: catch-stm maps to its native frame type");
    Fiber f = fiber();
    pushFrame(f, CatchStmFrame.frame(), new long[0], refs(3));
    StackClone.Snapshot s;
    try {
      s = StackClone.snapshot(f);
      check("cs:snapshot-succeeds", true);
    } catch (StackClone.CloneFailedException e) {
      check("cs:snapshot-succeeds (unexpected " + e.reason() + ")", false);
      return;
    }
    check("cs:single-segment", s.segmentCount() == 1);
    StackClone.Segment seg = s.segment(0);
    StackDecodeItbl.ResolvedFrame resolved;
    try {
      // Layout: catchStm@0 size 4 (1+0+3), stop@4 size 1.
      resolved = StackDecodeItbl.resolveFrame(seg, 0);
      check("cs:catchstm-resolves", true);
    } catch (StackClone.CloneFailedException e) {
      check("cs:catchstm-resolves (unexpected " + e.reason() + ")", false);
      return;
    }
    check("cs:catchstm-info-identity", resolved.info == CatchStmFrame.frame());
    check("cs:catchstm-extents", resolved.words == 0 && resolved.refs == 3);
    int tag;
    try {
      tag = StackDecodeItbl.nativeTypeFor(resolved.info, resolved.words, resolved.refs);
    } catch (StackClone.CloneFailedException e) {
      check("cs:catchstm-tag-57 (unexpected " + e.reason() + ")", false);
      return;
    }
    // Literal 57 (== StackDecodeItbl.TAG_CATCH_STM_FRAME after the repair):
    // the literal keeps this check compilable on the pre-fix tree, where it
    // must FAIL with the mistag 30 (TAG_RET_SMALL).
    check("cs:catchstm-tag-57", tag == 57);
    check("cs:catchstm-not-ret-small", tag != StackDecodeItbl.TAG_RET_SMALL);

    Fiber rf = fiber();
    rf.w[0] = 0xA11CE0L;
    rf.r[0] = "sentinel-r0";
    rf.r[1] = "sentinel-r1";
    String before = rf.fuel + "/" + rf.stackDepthWords() + "w/" + rf.stackDepthRefs();
    try {
      StackDecodeItbl.getInfoTableAddrs(rf, seg, 0);
      check("cs:catchstm-itable-succeeds", true);
    } catch (StackClone.CloneFailedException e) {
      check("cs:catchstm-itable-succeeds (unexpected " + e.reason() + ")", false);
      return;
    }
    Addr structAddr = (Addr) rf.r[0];
    Addr keyAddr = (Addr) rf.r[1];
    check("cs:catchstm-struct-tag", structAddr.readInt32OffAt(8) == 57);
    check("cs:catchstm-layout-zero",
        structAddr.readInt32OffAt(0) == 0 && structAddr.readInt32OffAt(4) == 0
            && structAddr.readInt32OffAt(12) == 0);
    check("cs:catchstm-pair-shape",
        structAddr.profile() == Addr.Profile.NATIVE && keyAddr.profile() == Addr.Profile.NATIVE
            && structAddr.token == 0
            && keyAddr.token == StackDecodeItbl.KEY_OFFSET_BYTES
            && structAddr.owner == keyAddr.owner);
    StackDecodeItbl.ImagePair hit = StackDecodeItbl.lookupImageByKey(keyAddr);
    check("cs:catchstm-registry-roundtrip",
        hit != null && hit.structAddr == structAddr && hit.nativeTag == 57);
    String after = rf.fuel + "/" + rf.stackDepthWords() + "w/" + rf.stackDepthRefs();
    // Only r[0]/r[1] are published (the itable pair); w[0] and the fiber
    // depths stay exactly as before the call.
    check("cs:catchstm-banks",
        rf.w[0] == 0xA11CE0L && rf.r[0] == structAddr && rf.r[1] == keyAddr
            && before.equals(after));
  }

  // ------------------------------------------------------------ positive

  private static void positiveSiblingsAndBoundary() {
    System.out.println("## positive: sibling STM tags and the small/large boundary");
    check("cs:+atomically-55",
        tagOf(AtomicallyFrame.frame(), 0, 2) == StackDecodeItbl.TAG_ATOMICALLY_FRAME);
    check("cs:+catch-retry-56",
        tagOf(CatchRetryFrame.frame(), 1, 3) == StackDecodeItbl.TAG_CATCH_RETRY_FRAME);
    check("cs:+catch-34",
        tagOf(CatchFrame.frame(), 1, 1) == StackDecodeItbl.TAG_CATCH_FRAME);
    check("cs:+update-33",
        tagOf(ThunkUpdate.frame(), 0, 1) == StackDecodeItbl.TAG_UPDATE_FRAME);
    check("cs:+underflow-35",
        tagOf(UnderflowFrame.frame(), 0, 1) == StackDecodeItbl.TAG_UNDERFLOW_FRAME);
    check("cs:+generic58-small",
        tagOf(generic("cs58", 58, 0), 58, 0) == StackDecodeItbl.TAG_RET_SMALL);
    check("cs:+generic59-big",
        tagOf(generic("cs59", 59, 0), 59, 0) == StackDecodeItbl.TAG_RET_BIG);
    // Stop.frame(w, r) takes result arity, not payload: the payload is 0W/0R.
    check("cs:+stop-36", tagOf(Stop.frame(0, 1), 0, 0) == StackDecodeItbl.TAG_STOP_FRAME);

    // End-to-end: three STM frames resolve in order with exact identities.
    Fiber f = fiber();
    pushFrame(f, AtomicallyFrame.frame(), new long[0], refs(2));
    pushFrame(f, CatchRetryFrame.frame(), new long[] {3L}, refs(3));
    pushFrame(f, CatchStmFrame.frame(), new long[0], refs(3));
    StackClone.Snapshot s;
    try {
      s = StackClone.snapshot(f);
    } catch (StackClone.CloneFailedException e) {
      check("cs:+stm-stack-snapshot (unexpected " + e.reason() + ")", false);
      return;
    }
    StackClone.Segment seg = s.segment(0);
    // Top-first: catchStm@0 size 4, catchRetry@4 size 5, atomically@9 size 3, stop@12.
    long[] starts = new long[] {0L, 4L, 9L, 12L};
    int[] expect = new int[] {57, 56, 55, 36};
    for (int i = 0; i < starts.length; i++) {
      Fiber rf = fiber();
      try {
        StackDecodeItbl.getInfoTableAddrs(rf, seg, starts[i]);
      } catch (StackClone.CloneFailedException e) {
        check("cs:+stm-order-" + i + " (unexpected " + e.reason() + ")", false);
        return;
      }
      check("cs:+stm-order-" + i,
          ((Addr) rf.r[0]).readInt32OffAt(8) == expect[i]);
    }
    Fiber again = fiber();
    try {
      StackDecodeItbl.getInfoTableAddrs(again, seg, 0);
    } catch (StackClone.CloneFailedException e) {
      check("cs:+stm-canonical-retry (unexpected)", false);
      return;
    }
    Fiber once = fiber();
    try {
      StackDecodeItbl.getInfoTableAddrs(once, seg, 0);
    } catch (StackClone.CloneFailedException e) {
      check("cs:+stm-canonical-first (unexpected)", false);
      return;
    }
    check("cs:+stm-canonical", again.r[0] == once.r[0] && again.r[1] == once.r[1]);
  }

  private static Info generic(String name, int words, int refs) {
    return Info.block(new NopCode(), 0, Abi.RETURN_POINT, name, 0, 0, words, refs);
  }

  private static int tagOf(Info info, int words, int refs) {
    try {
      return StackDecodeItbl.nativeTypeFor(info, words, refs);
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError("tagOf fault for " + info.name + ": " + e.reason(), e);
    }
  }

  // ------------------------------------------------------------ negative

  private static void negativeFailClosed() {
    System.out.println("## negative: unmapped kinds and bad inputs fault closed");
    Info thunky = Info.block(new NopCode(), 0, Abi.THUNK, "cs-thunky", 0, 0, 1, 1);
    Info funcy = Info.block(new NopCode(), 0, Abi.FUNCTION, "cs-funcy", 0, 0, 1, 0);
    for (Info bad : new Info[] {thunky, funcy}) {
      try {
        StackDecodeItbl.nativeTypeFor(bad, bad.wordSlots, bad.refSlots);
        check("cs:-unmapped-" + bad.name + "-faults", false);
      } catch (StackClone.CloneFailedException e) {
        check("cs:-unmapped-" + bad.name + "-faults", true);
      }
    }
    Fiber f = fiber();
    pushFrame(f, CatchStmFrame.frame(), new long[0], refs(3));
    StackClone.Snapshot s;
    try {
      s = StackClone.snapshot(f);
    } catch (StackClone.CloneFailedException e) {
      check("cs:-snapshot (unexpected " + e.reason() + ")", false);
      return;
    }
    StackClone.Segment seg = s.segment(0);
    for (long off : new long[] {-1L, 1L, 2L, 3L, 5L, Long.MAX_VALUE}) {
      try {
        StackDecodeItbl.resolveFrame(seg, off);
        check("cs:-offset-" + off + "-faults", false);
      } catch (StackClone.CloneFailedException e) {
        check("cs:-offset-" + off + "-faults", true);
      }
      Fiber rf = fiber();
      rf.w[0] = 0xA11CE0L;
      rf.r[0] = "sentinel-r0";
      rf.r[1] = "sentinel-r1";
      try {
        StackDecodeItbl.getInfoTableAddrs(rf, seg, off);
        check("cs:-entry-offset-" + off + "-faults", false);
      } catch (StackClone.CloneFailedException e) {
        check("cs:-entry-offset-" + off + "-faults",
            rf.w[0] == 0xA11CE0L && "sentinel-r0".equals(rf.r[0])
                && "sentinel-r1".equals(rf.r[1]));
      }
    }
    for (Object carrier : new Object[] {null, new Object(), "carrier", s}) {
      try {
        StackDecodeItbl.resolveFrame(carrier, 0);
        check("cs:-carrier-faults", false);
      } catch (StackClone.CloneFailedException e) {
        check("cs:-carrier-faults", true);
      }
    }
    try {
      StackDecodeItbl.getInfoTableAddrs(null, seg, 0);
      check("cs:-null-fiber-faults", false);
    } catch (StackClone.CloneFailedException e) {
      check("cs:-null-fiber-faults", true);
    }
  }
}
