// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * One Haskell thread's machine state (ADR 0012 section 2).
 *
 * <p>Registers carry arguments and results; the explicit stack carries frames.
 * Both have a word lane ({@code long}) and a reference lane ({@code Object}).
 * {@code Float#} and {@code Double#} travel in the word lane as raw bits.
 *
 * <p>Live extent: at every safe point, reference slots above the stack pointer
 * and registers that hold no current argument or result are null. Popping and
 * {@link #takeR} clear the slot they read.
 */
public final class Fiber {
  /** Word-lane registers. */
  public final long[] w = new long[Abi.REGISTER_CAPACITY];
  /** Reference-lane registers. */
  public final Object[] r = new Object[Abi.REGISTER_CAPACITY];

  private long[] ws = new long[Abi.INITIAL_STACK];
  private Object[] rs = new Object[Abi.INITIAL_STACK];
  private int wsp;
  private int rsp;
  /**
   * Every reference slot at or above it is null: the last live-extent check that
   * passed saw the slots above the stack pointer null and lowered it there, and
   * every later push raises it past the slot it writes.
   */
  private int rhw;

  /** The Info to run next. */
  public Info next;

  /** Backedge polls left before the next yield. */
  public long fuel;
  private final long fuelReset;
  /** Yields so far; a test observable. */
  public long yields;
  /** Frames pushed so far; a test observable. */
  public long framesPushed;

  /**
   * When non-null, this fiber is parked on a black-hole wait (Goal 0006
   * deterministic harness). Cleared when woken.
   */
  public Object blockedOn;

  private final int stackLimit;
  /** When set, the dispatcher checks the live extent before every block. */
  public final boolean checking;

  /** 0 unmasked, 1 masked. Restored by mask and catch frames, not by a Java local. */
  public int mask;

  /** The exception being unwound, or null. Not a {@link Throwable}. */
  public HsException raised;

  private String fault;

  public Fiber(long fuel, int stackLimit, boolean checking) {
    if (fuel <= 0 || stackLimit <= 0) {
      throw new IllegalArgumentException("fuel and stack limit must be positive");
    }
    this.fuel = fuel;
    this.fuelReset = fuel;
    this.stackLimit = stackLimit;
    this.checking = checking;
  }

  // ---------------------------------------------------------------- stack

  /**
   * Make room for {@code words} word slots and {@code refs} reference slots.
   * Returns false, and records the stack-limit fault, when the limit would be
   * passed. A block that gets false returns {@link Abi#FAULT}.
   */
  public boolean reserve(int words, int refs) {
    int needW = wsp + words;
    int needR = rsp + refs;
    if (needW > stackLimit || needR > stackLimit) {
      fault =
          "stack limit exceeded: "
              + stackLimit
              + " slots per lane (word "
              + needW
              + ", reference "
              + needR
              + ")";
      return false;
    }
    if (needW > ws.length) {
      ws = Arrays.copyOf(ws, grow(ws.length, needW));
    }
    if (needR > rs.length) {
      rs = Arrays.copyOf(rs, grow(rs.length, needR));
    }
    return true;
  }

  private int grow(int current, int needed) {
    long n = Math.max((long) current * 2, needed);
    return (int) Math.min(n, stackLimit);
  }

  public void pushW(long v) {
    ws[wsp++] = v;
  }

  public void pushR(Object o) {
    rs[rsp++] = o;
    if (rsp > rhw) {
      rhw = rsp;
    }
  }

  /** Push a frame's return Info, which is always on top of its slots. */
  public void pushInfo(Info i) {
    rs[rsp++] = i;
    if (rsp > rhw) {
      rhw = rsp;
    }
    framesPushed++;
  }

  public long popW() {
    return ws[--wsp];
  }

  public Object popR() {
    Object o = rs[--rsp];
    rs[rsp] = null;
    return o;
  }

  /** The return Info on top of the stack. */
  public Info topInfo() {
    return (Info) rs[rsp - 1];
  }

  public int stackDepthWords() {
    return wsp;
  }

  public int stackDepthRefs() {
    return rsp;
  }

  // ------------------------------------------------------------ registers

  /** Read a reference register and clear it. */
  public Object takeR(int i) {
    Object o = r[i];
    r[i] = null;
    return o;
  }

  // -------------------------------------------------------------- faults

  /** Record a fault that is not a stack-limit fault and return FAULT. */
  public int fault(String message) {
    fault = message;
    return Abi.FAULT;
  }

  /** Start a synchronous unwind. Does not throw. */
  public int raise(HsException ex) {
    raised = ex;
    return Abi.RAISE;
  }

  /**
   * End an unwind that found no handler. Keeps a stack-limit message if
   * {@link #reserve} already recorded one.
   */
  public int uncaught() {
    String tag = raised == null ? "none" : raised.tag();
    if (fault == null) {
      fault = "uncaught " + tag;
    } else if (!fault.contains("uncaught")) {
      fault = fault + "; uncaught " + tag;
    }
    return Abi.FAULT;
  }

  public String faultMessage() {
    return fault;
  }

  void resetFuel() {
    fuel = fuelReset;
  }

  /**
   * The live-extent rule at a safe point, for the Info about to run: no
   * reference register at or above its reference arguments, and no reference
   * slot above the stack pointer, holds a value. Returns null when it holds.
   *
   * <p>The stack scan stops at {@code rhw}, above which every slot is null, and
   * a passing check lowers {@code rhw} to the stack pointer. A check so costs
   * the slots pushed since the previous one, not the stack's capacity, which
   * made a checked run at recursion depth n cost about n squared slot reads
   * (Goal 0005, finding F7).
   */
  String liveExtentViolation(Info i) {
    for (int k = i.refArgs; k < r.length; k++) {
      if (r[k] != null) {
        return "reference register " + k + " is stale before " + i.name;
      }
    }
    for (int k = rsp; k < rhw; k++) {
      if (rs[k] != null) {
        return "reference stack slot " + k + " above " + rsp + " is stale before " + i.name;
      }
    }
    rhw = rsp;
    return null;
  }

  /**
   * Deterministic frame trace (Goal 0007). One line per explicit frame,
   * top first: {@code name wordSlots w refSlots r}. No identity hashes.
   */
  public String stackSummary() {
    StringBuilder sb = new StringBuilder();
    int r = rsp;
    int w = wsp;
    while (r > 0) {
      Object top = rs[r - 1];
      if (!(top instanceof Info info) || info.code == null) {
        break;
      }
      r--;
      if (r < info.refSlots || w < info.wordSlots) {
        break;
      }
      sb.append(info.name)
          .append(' ')
          .append(info.wordSlots)
          .append('w')
          .append(info.refSlots)
          .append('r')
          .append('\n');
      r -= info.refSlots;
      w -= info.wordSlots;
    }
    return sb.toString();
  }
}
