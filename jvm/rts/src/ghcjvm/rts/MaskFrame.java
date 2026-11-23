// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * MASK_RESTORE frame. The word under the Info is the mask to restore on
 * return and on unwind.
 *
 * <p>The frame is transparent to the in-flight result: it consumes no
 * registers itself ({@code wordArgs}/{@code refArgs} are exactly zero),
 * and the checking live extent resolves through it to the opaque frame
 * below ({@link Fiber}'s opaque-receiver rule), which declares the exact
 * live result geometry. A blanket full-bank arity would make that
 * validation vacuous and mislabel stale registers as snapshot roots.
 *
 * <p>Retention note (pre-existing baseline, not this delta's): a mask
 * entry contributes an empty direct register prefix, so the in-flight
 * result is not a direct root; it stays reachable through the baseline
 * whole-bank copies (the snapshot's {@code rRegs} clone plus
 * {@code Fiber.resumeSnap}, which already copies and traces the whole
 * register bank).
 */
public final class MaskFrame extends Code {
  private MaskFrame() {}

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static final MaskFrame CODE = new MaskFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<mask>", 0, 0, 1, 0);

  public static Info frame() {
    return FRAME;
  }

  /** Returns false when reserve fails (raised is set). */
  public static boolean push(Fiber f, int previousMask) {
    if (!f.reserve(1, 1)) {
      return false;
    }
    f.pushW(previousMask);
    f.pushInfo(FRAME);
    return true;
  }

  /**
   * Cold pending-async probe of {@link #finishInline} (WO-W29AR): the unmask
   * boundary must bounce the dispatcher (zero {@code f.fuel}, return false)
   * whenever a delivery could be due, so a pending {@code throwTo} is
   * delivered at exactly this boundary (INV-RTS-002). Outlined so the hot
   * clean-fiber path stays straight-line for C2. The short-circuit order
   * (volatile {@code pollFlags} first, then the queued probe behind the
   * no-async-throw switchpoint) is exactly the replaced condition.
   */
  private static boolean hasPendingDelivery(Fiber f) {
    return f.pollFlags != 0 || (!RtsSwitchPoints.isNoAsyncThrow() && f.hasPendingAsync());
  }

  /**
   * Wave 30G: unified inline fast-path completion when the masked/unmasked
   * action returned {@link Abi#RETURN} directly across {@code applyVoid}.
   *
   * <ul>
   *   <li>When {@code signedDepth > 0}, a {@code MaskFrame} was pushed at
   *       exact ref-depth {@code signedDepth}; if the action returned to an
   *       inner frame above {@code FRAME} (e.g. {@code ApplyFrame} or
   *       {@code UnderflowFrame}), leaves {@code FRAME} on the stack for
   *       {@code Dispatcher.runInner} and returns false. Otherwise pops
   *       {@code FRAME} and restores {@code f.mask}.</li>
   *   <li>When {@code signedDepth <= 0}, {@code f.mask == newMask} skipped
   *       pushing a {@code MaskFrame}; if {@code expectedSkipTop != null}
   *       (non-tail continuation frame pushed at {@code -signedDepth}),
   *       verifies {@code expectedSkipTop} is still at the top of the stack
   *       before granting inline continuation resume.</li>
   * </ul>
   *
   * <p>Zeroes {@code f.fuel} whenever {@code pollFlags != 0} or
   * {@code hasPendingAsync()} is armed so even a {@code Tail} unmask inside
   * a {@code directCall} forces an immediate {@code Dispatcher} bounce and
   * delivers pending async {@code throwTo} at the exact unmask boundary
   * (INV-RTS-002).
   */
  public static boolean finishInline(Fiber f, int signedDepth, Info expectedSkipTop) {
    if (signedDepth > 0) {
      if (f.stackDepthRefs() != signedDepth || f.topInfo() != FRAME) {
        return false;
      }
      f.popR();
      f.mask = (int) f.popW();
      // W35G: zero side-stack entries means FRAME cannot be referenced above
      // the top, so the scan is a proven no-op (identical to the callee's
      // early-out, minus the call and the bank loads).
      if (f.specialTop != 0) {
        f.dropTopSpecialIf(FRAME);
      }
    } else if (expectedSkipTop != null) {
      int expectedDepth = -signedDepth;
      if (f.stackDepthRefs() != expectedDepth || f.topInfo() != expectedSkipTop) {
        return false;
      }
    }
    // W35G: every production async enqueue retires the no-async-throw
    // speculation first (Fiber.enqueueAsync), so a pending queue implies a
    // flipped switchpoint; skip the queue probe while it still holds (the
    // pollFlags word stays authoritative either way). INV-RTS-002 intact:
    // any live throwTo flips the switchpoint and re-arms this check.
    // Outlined cold (WO-W29AR); see hasPendingDelivery for the identical
    // condition.
    if (hasPendingDelivery(f)) {
      f.fuel = 0L;
      return false;
    }
    return FAST_RUNTIME
        && !f.checking
        && --f.fuel > 0;
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR();
    f.mask = (int) f.popW();
    return Abi.RETURN;
  }

  @Override
  public int unwind(Fiber f) {
    f.popR();
    f.mask = (int) f.popW();
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
