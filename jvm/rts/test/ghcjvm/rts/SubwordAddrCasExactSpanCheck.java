// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * Exact-span positive-acceptance gate for 8/16-bit native {@code Addr#} CAS.
 *
 * <p>Correction context (W5SUBWORDFIX): byte offset 7 inside an 8-byte pinned
 * buffer is a 1-byte REMAINDER of a larger span, not an exact 1-byte native
 * owner. A valid in-range narrow CAS on an exact 1/2-byte logical native span,
 * or on a {@code size % 4} remainder tail that still holds the full narrow
 * lane, is POSITIVE acceptance (success/failure witness plus neighbor
 * preservation), never a malformed-input PASS/refusal.
 *
 * <p>Span classes (each with win, loss, and neighbor rows; 18 targets):
 * exact-1-byte owners, exact-2-byte owners, and odd-sized-ending spans
 * (sizes 5, 6, 7 remainder tails). Targets mirror the actual-Haskell corpus
 * {@code SubwordAddrCasExactSpanEntry} (16 cases x 2 observations; cases 0-14
 * are the positive targets, case 15 is the cover-fits control). One
 * cover-fits control (size 5, 16-bit token 1) asserts unconditionally and
 * passes pre-seam, proving the harness live.
 *
 * <p>Seam dependency (integrator-owned; this file probes it behaviorally and
 * never version-couples): {@code SubwordAddrCasOps.checkedCover} currently
 * refuses every lane whose 4-aligned 32-bit cover overhangs the span end
 * ({@code cover > size - 4}, {@code IllegalStateException} with
 * "no 32-bit atomic cover"). The integrator envelope replaces that refusal
 * with an atomic narrow-CAS path for exact/remainder spans, preserving
 * NATIVE-only admission, closed/read-only/lifted-cell/non-NATIVE refusals,
 * span and alignment checks, low-bit input truncation, and zero-extended
 * witnesses. Pre-seam each target observes that exact refusal signature and
 * reports {@code PENDING-SEAM}; post-seam the same binary observes
 * acceptance and asserts witness, store, and neighbor bytes. Any other
 * target behavior (wrong witness, wrong store, disturbed neighbor, or an
 * unexpected exception) fails loudly in both modes.
 *
 * <p>Integration flips owned by the integrator (NOT this lane): the
 * {@code checkedCover} cover refusal in {@code SubwordAddrCasOps}, and the
 * {@code tail-8}/{@code tail-16}/{@code tiny-8}/{@code tiny-8-high}
 * refusal rows in {@code SubwordAddrCasCheck#refusals}, which flip from
 * refusal-asserts to acceptance-asserts when the envelope lands.
 *
 * <p>Genuine malformed inputs assert refusal unconditionally, pre- and
 * post-seam: lanes outside {@code [0, size-lane]}, odd-token 16-bit lanes,
 * closed owners, read-only owners, lifted-cell intersections, and non-NATIVE
 * {@code Addr}. Out-of-span and alignment rows run on the exact-span sizes
 * (those checks precede the cover check); owner-kind rows run on
 * cover-fitting lanes so they refuse for the right reason pre-seam too.
 *
 * <p>Lifetime ownership: every target owns its {@code NativeSegment} under
 * try-with-resources; the {@code Addr} never escapes the attempt, never
 * aliases across targets, is never used concurrently, and never outlives its
 * segment. Sequential only. ByteArray-Pin and native concurrent interop
 * (ADR 0022 D5) are not exercised here and stay UNQUALIFIED, explicitly
 * never UB.
 *
 * <p>Modes: default runs pending-aware (exit 0 pre-seam with a
 * {@code PENDING-SEAM} summary, {@code PASS} post-seam);
 * {@code --require-seam} fails non-zero while any target pends, so the
 * integrator run proves the targets are real positive-acceptance tests.
 * Additive only: existing corpora, oracles, and checks are untouched and
 * their gates behave exactly as before.
 */
public final class SubwordAddrCasExactSpanCheck {
  private static int checks;
  private static int targets;
  private static int accepted;
  private static int pending;
  private static int controls;
  private static int malformedRefusals;

  private SubwordAddrCasExactSpanCheck() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError("FAIL " + name);
    }
    checks++;
  }

  private static void refuses(String name, Runnable action, Class<? extends Throwable> type) {
    try {
      action.run();
      throw new AssertionError("FAIL " + name + " admitted");
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        throw new AssertionError("FAIL " + name, failure);
      }
      checks++;
      malformedRefusals++;
    }
  }

  /** True only for the known integrator-seam refusal signature (cover overhang). */
  private static boolean isSeamRefusal(Throwable failure) {
    return failure instanceof IllegalStateException
        && failure.getMessage() != null
        && failure.getMessage().contains("no 32-bit atomic cover");
  }

  /**
   * One 8-bit exact/remainder target. Win vs loss derives from the inputs
   * ({@code exp == init} wins); the witness must equal the pre-CAS lane value
   * either way. A negative {@code nbrOff} skips the neighbor assertion.
   */
  private static void target8(String name, int size, int off,
      int init, int exp, int upd, int nbrOff, int nbrInit) {
    targets++;
    try (NativeSegment segment = new NativeSegment(size)) {
      segment.setByte(off, (byte) init);
      if (nbrOff >= 0) {
        segment.setByte(nbrOff, (byte) nbrInit);
      }
      Addr addr = segment.addr(off);
      long witness;
      try {
        witness = SubwordAddrCasOps.casWord8(addr, exp, upd);
      } catch (IllegalStateException seam) {
        if (isSeamRefusal(seam)) {
          pending++;
          System.out.println("PENDING-SEAM " + name + ": " + seam.getMessage());
          return;
        }
        throw seam;
      }
      check(name + "-witness", witness == (init & 0xFF));
      int want = exp == init ? upd & 0xFF : init & 0xFF;
      check(name + "-store", segment.getByte(off) == (byte) want);
      if (nbrOff >= 0) {
        check(name + "-neighbor", segment.getByte(nbrOff) == (byte) nbrInit);
      }
      accepted++;
    }
  }

  /** One 16-bit exact/remainder target ({@code tok} in 16-bit units). */
  private static void target16(String name, int size, int tok,
      int init, int exp, int upd) {
    targets++;
    try (NativeSegment segment = new NativeSegment(size)) {
      segment.setShort(tok * 2, (short) init);
      long witness;
      try {
        witness = SubwordAddrCasOps.casWord16(segment.addr(tok * 2), exp, upd);
      } catch (IllegalStateException seam) {
        if (isSeamRefusal(seam)) {
          pending++;
          System.out.println("PENDING-SEAM " + name + ": " + seam.getMessage());
          return;
        }
        throw seam;
      }
      check(name + "-witness", witness == (init & 0xFFFF));
      int want = exp == init ? upd & 0xFFFF : init & 0xFFFF;
      check(name + "-store", segment.getShort(tok * 2) == (short) want);
      accepted++;
    }
  }

  /** One 16-bit target with a same-width neighbor-lane preservation row. */
  private static void target16Nbr16(String name, int size, int tok,
      int init, int exp, int upd, int nbrTok, int nbrInit) {
    targets++;
    try (NativeSegment segment = new NativeSegment(size)) {
      segment.setShort(tok * 2, (short) init);
      segment.setShort(nbrTok * 2, (short) nbrInit);
      long witness;
      try {
        witness = SubwordAddrCasOps.casWord16(segment.addr(tok * 2), exp, upd);
      } catch (IllegalStateException seam) {
        if (isSeamRefusal(seam)) {
          pending++;
          System.out.println("PENDING-SEAM " + name + ": " + seam.getMessage());
          return;
        }
        throw seam;
      }
      check(name + "-witness", witness == (init & 0xFFFF));
      int want = exp == init ? upd & 0xFFFF : init & 0xFFFF;
      check(name + "-store", segment.getShort(tok * 2) == (short) want);
      check(name + "-neighbor", segment.getShort(nbrTok * 2) == (short) nbrInit);
      accepted++;
    }
  }

  /** One 16-bit target with a neighbor-byte preservation row. */
  private static void target16Nbr8(String name, int size, int tok,
      int init, int exp, int upd, int nbrOff, int nbrInit) {
    targets++;
    try (NativeSegment segment = new NativeSegment(size)) {
      segment.setShort(tok * 2, (short) init);
      segment.setByte(nbrOff, (byte) nbrInit);
      long witness;
      try {
        witness = SubwordAddrCasOps.casWord16(segment.addr(tok * 2), exp, upd);
      } catch (IllegalStateException seam) {
        if (isSeamRefusal(seam)) {
          pending++;
          System.out.println("PENDING-SEAM " + name + ": " + seam.getMessage());
          return;
        }
        throw seam;
      }
      check(name + "-witness", witness == (init & 0xFFFF));
      int want = exp == init ? upd & 0xFFFF : init & 0xFFFF;
      check(name + "-store", segment.getShort(tok * 2) == (short) want);
      check(name + "-neighbor", segment.getByte(nbrOff) == (byte) nbrInit);
      accepted++;
    }
  }

  private static void exactSpans() {
    // Exact 1-byte owners: win + loss (the loss no-store row doubles as
    // sole-byte preservation; a 1-byte owner has no neighbor byte).
    target8("s1-8-win", 1, 0, 0x12, 0x12, 0x34, -1, 0);
    target8("s1-8-loss", 1, 0, 0xFF, 0x00, 0x00, -1, 0);
    // Exact 2-byte owners: 16-bit win/loss plus 8-bit win/loss with
    // neighbor bytes.
    target16("s2-16-win", 2, 0, 0x1234, 0x1234, 0x5678);
    target16("s2-16-loss", 2, 0, 0xFFFF, 0x0000, 0x0000);
    target8("s2-8-win-nbr", 2, 1, 0x12, 0x12, 0x34, 0, 0x5A);
    target8("s2-8-loss-nbr", 2, 0, 0xFF, 0x00, 0x00, 1, 0x5A);
    // Odd-sized remainder tails: size 5 (8-bit offset 4).
    target8("s5-8-win", 5, 4, 0x12, 0x12, 0x34, -1, 0);
    target8("s5-8-loss", 5, 4, 0xFF, 0x00, 0x00, -1, 0);
    target8("s5-8-win-nbr", 5, 4, 0x12, 0x12, 0x34, 3, 0x5A);
    // Size 6 (exact 2-byte tail at token 2, plus 8-bit offset 5).
    target16("s6-16-win", 6, 2, 0x1234, 0x1234, 0x5678);
    target16("s6-16-loss", 6, 2, 0xFFFF, 0x0000, 0x0000);
    target16Nbr16("s6-16-win-nbr", 6, 2, 0x1234, 0x1234, 0x5678, 1, 0x5A5A);
    target8("s6-8-win", 6, 5, 0x12, 0x12, 0x34, -1, 0);
    target8("s6-8-loss", 6, 5, 0xFF, 0x00, 0x00, -1, 0);
    // Size 7 (last-byte remainder at offset 6, plus 16-bit token 2).
    target8("s7-8-win", 7, 6, 0x12, 0x12, 0x34, -1, 0);
    target8("s7-8-loss", 7, 6, 0xFF, 0x00, 0x00, -1, 0);
    target16("s7-16-loss", 7, 2, 0xFFFF, 0x0000, 0x0000);
    target16Nbr8("s7-16-win-nbr", 7, 2, 0x1234, 0x1234, 0x5678, 6, 0x5A);
  }

  private static void controls() {
    // Cover-fits control inside an odd-sized span: token 1 (bytes 2-3) sits
    // inside the 0-3 cover, so this row must PASS pre-seam.
    try (NativeSegment segment = new NativeSegment(5)) {
      segment.setShort(2, (short) 0x1234);
      long witness = SubwordAddrCasOps.casWord16(segment.addr(2), 0x1234L, 0x5678L);
      check("s5-16-control-witness", witness == 0x1234L);
      check("s5-16-control-store", segment.getShort(2) == (short) 0x5678);
      controls++;
    }
  }

  private static void malformed() {
    try (NativeSegment s1 = new NativeSegment(1)) {
      refuses("s1-8-oob", () -> SubwordAddrCasOps.casWord8(s1.addr(1), 0, 1),
          IndexOutOfBoundsException.class);
    }
    try (NativeSegment s2 = new NativeSegment(2)) {
      refuses("s2-16-oob", () -> SubwordAddrCasOps.casWord16(s2.addr(2), 0, 1),
          IndexOutOfBoundsException.class);
    }
    try (NativeSegment s5 = new NativeSegment(5)) {
      refuses("s5-8-oob", () -> SubwordAddrCasOps.casWord8(s5.addr(5), 0, 1),
          IndexOutOfBoundsException.class);
    }
    try (NativeSegment s6 = new NativeSegment(6)) {
      refuses("s6-16-oob", () -> SubwordAddrCasOps.casWord16(s6.addr(6), 0, 1),
          IndexOutOfBoundsException.class);
    }
    try (NativeSegment s7 = new NativeSegment(7)) {
      refuses("s7-16-oob", () -> SubwordAddrCasOps.casWord16(s7.addr(6), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("s7-16-odd", () -> SubwordAddrCasOps.casWord16(s7.addr(5), 0, 1),
          IndexOutOfBoundsException.class);
    }
    refuses("pure", () -> SubwordAddrCasOps.casWord8(Addr.pure(0), 0, 1),
        IllegalStateException.class);
    refuses("static", () -> SubwordAddrCasOps.casWord16(Addr.staticBytes(new byte[8]), 0, 1),
        IllegalStateException.class);
    NativeSegment closed = new NativeSegment(8);
    Addr oldAddress = closed.addr(0);
    closed.close();
    refuses("closed", () -> SubwordAddrCasOps.casWord8(oldAddress, 0, 1),
        IllegalStateException.class);
    NativeSegment readOnly = NativeSegment.readOnlyCString(new byte[] {1, 2, 3, 4, 5, 6, 7, 8});
    refuses("readonly", () -> SubwordAddrCasOps.casWord16(readOnly.addr(0), 0, 1),
        IllegalStateException.class);
    liftedCell();
  }

  private static void liftedCell() {
    try (NativeSegment segment = new NativeSegment(8)) {
      segment.setByte(0, (byte) 0x12);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(0L, new NativeSegment.StablePtrCell(carrier))));
        refuses("lifted", () -> SubwordAddrCasOps.casWord8(segment.addr(0), 0x12L, 0x34L),
            IllegalStateException.class);
        check("lifted-raw-bytes-unchanged", segment.getByte(0) == (byte) 0x12);
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  public static void main(String[] args) {
    boolean requireSeam = args.length == 1 && args[0].equals("--require-seam");
    if (args.length > 1 || (args.length == 1 && !requireSeam)) {
      System.err.println("usage: SubwordAddrCasExactSpanCheck [--require-seam]");
      System.exit(2);
      return;
    }
    exactSpans();
    controls();
    malformed();
    System.out.println("subwordaddrcas-exactspan checks=" + checks
        + " targets=" + targets + " accepted=" + accepted + " pending=" + pending
        + " controls=" + controls + " malformed-refusals=" + malformedRefusals);
    if (pending > 0) {
      System.out.println("subwordaddrcas-exactspan PENDING-SEAM targets=" + targets
          + " pending=" + pending);
      if (requireSeam) {
        throw new AssertionError("FAIL subwordaddrcas-exactspan requires the integrator"
            + " exact-span envelope: " + pending + " of " + targets + " targets refused");
      }
      return;
    }
    System.out.println("subwordaddrcas-exactspan PASS targets=" + targets);
  }
}
