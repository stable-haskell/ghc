// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Every constant of the execution ABI (ADR 0012), in one place.
 *
 * <p>The compiler and the runtime both use this class; nothing is copied
 * (ADR 0011 item 2).
 */
public final class Abi {
  private Abi() {}

  public static final String JSTG_ABI = "jstg-2.2-draft";
  public static final String RTS_ABI = "ghc-jvm-rts-0.4-draft";

  // Block statuses: the set of the architecture plan section 6.1. This ABI
  // version uses CONTINUE, RETURN, YIELD, ENTER, DONE and FAULT; the
  // dispatcher treats every other status as a fault. ENTER enters the
  // closure in Fiber.r[0] (Goal 0006).
  public static final int CONTINUE = 0;
  public static final int ENTER = 1;
  public static final int RETURN = 2;
  public static final int BLOCK = 3;
  public static final int YIELD = 4;
  public static final int RAISE = 5;
  public static final int FOREIGN = 6;
  public static final int TRACE = 7;
  public static final int DONE = 8;
  public static final int FAULT = 9;
  /**
   * Non-catchable terminal outcome: a block requested process exit (or
   * signal death) via {@link RuntimeExitControl}. Passed directly by
   * the dispatcher and {@code runOne} to the driver; never delivered to
   * Haskell catch/finally, never rewritten to DONE/FAULT/RAISE.
   */
  public static final int EXIT_REQUEST = 10;

  // Info kinds. THUNK/PAP/BLACKHOLE/INDIRECTION are Goal 0006.
  public static final int FUNCTION = 1;
  public static final int RETURN_POINT = 2;
  public static final int JOIN = 3;
  public static final int CONSTRUCTOR = 4;
  public static final int STOP = 5;
  public static final int THUNK = 6;
  public static final int PAP = 7;
  public static final int BLACKHOLE = 8;
  public static final int INDIRECTION = 9;

  // Representations of values in the fiber's lanes.
  public static final byte REP_REF = 0;
  public static final byte REP_INT = 1;
  public static final byte REP_WORD = 2;
  public static final byte REP_INT8 = 3;
  public static final byte REP_INT16 = 4;
  public static final byte REP_INT32 = 5;
  public static final byte REP_WORD8 = 6;
  public static final byte REP_WORD16 = 7;
  public static final byte REP_WORD32 = 8;
  public static final byte REP_FLOAT = 9;
  public static final byte REP_DOUBLE = 10;

  /** True for a representation carried in the word lane. */
  public static boolean isWord(byte rep) {
    return rep != REP_REF;
  }

  // Launcher exit statuses (USAGE.md).
  public static final int EXIT_OK = 0;
  /**
   * Uncaught Haskell exception, matching {@code TopHandler.real_handler}'s
   * {@code exit 1}. Not a usage, link, or RTS fault.
   */
  public static final int EXIT_UNCAUGHT = 1;
  public static final int EXIT_USAGE = 2;
  public static final int EXIT_LINK = 3;
  public static final int EXIT_FAULT = 4;
  public static final int EXIT_LOAD = 5;
  /**
   * Heap overflow (out of memory), matching the pinned RTS
   * {@code EXIT_HEAPOVERFLOW} ({@code rts/include/Rts.h:310}): the report
   * ({@code "<prog>: Out of memory\n\n"}) is emitted first, then the
   * process exits 251. See Note [Heap-overflow exit] in {@code Main}.
   */
  public static final int EXIT_HEAP_OVERFLOW = 251;

  /**
   * Registers per lane. A call that needs more is refused by the compiler.
   * 256-bank target profile (tier-1 sizing: unblocks the remaining
   * register-pressure refusals with zero calling-convention change; every
   * physical use is symbolic off this constant).
   */
  public static final int REGISTER_CAPACITY = 256;

  /**
   * Note [Frozen admitted-lane capacity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The physical register file is {@link #REGISTER_CAPACITY} (256, tier-1),
   * but the admitted JSTG lane ABI stays frozen at 64 registers per lane. The
   * October 2026 intake checks pin the 64 bound byte-for-byte
   * ({@code DeadEndTailCallCheck} 64+64 admits / 65 refuses for both
   * arguments and results, {@code FmaRegMaterializeCheck} 65-combined
   * RETURN routing and 65-result refusal, {@code VecStructAbiProbeCheck}
   * 65-param/65-result entry refusal): widening {@link #REGISTER_CAPACITY}
   * silently widened every symbolic compiler gate with it, so 65-wide
   * result banks linked instead of refusing and 65-combined continuations
   * took the JOIN path instead of the explicit RETURN prologue (which also
   * made the small-stack {@code stack limit exceeded} fault unreachable).
   * The gates below therefore use this frozen constant, never the physical
   * one: {@code Admission} top-level argument and result gates, and the
   * {@code Codegen} continuation capacity gate plus the materialize
   * result-alone / result+capture combined threshold. Gates without a
   * frozen-64 oracle (the control0#/annotate families, local-function and
   * function-value mirrors, optimizer mirrors, multi-join shaping, and the
   * physical register write bounds) stay symbolic off
   * {@link #REGISTER_CAPACITY} deliberately.
   */
  public static final int ADMITTED_LANE_CAPACITY = 64;

  /** Backedge polls between two yields. */
  public static final long DEFAULT_FUEL = 1L << 16;

  /**
   * Default explicit-stack limit, in slots per lane. The Goal 0022 corpus's
   * deepest program (S04Deep, depth 1,000,000) uses two slots per frame; the
   * default must not refuse a program native GHC runs by default (ADR 0012
   * section 6).
   */
  public static final int DEFAULT_STACK_LIMIT = 64_000_000;

  /**
   * Explicit-stack segment quantum, in slots per lane: spill banks and the
   * per-segment growth ceiling are sized in these units. Initial banks
   * start smaller (see {@code Fiber}); the quantum itself is unchanged.
   */
  public static final int INITIAL_STACK = 1024;

  // Masking (Goal 0008 freeze). Values match GHC rts/Exception.cmm getMaskingState#:
  // 0 unmasked, 1 masked non-interruptible, 2 masked interruptible.
  // Restored by MaskFrame / CatchFrame.
  public static final int UNMASKED = 0;
  public static final int MASKED_UNINTERRUPTIBLE = 1;
  public static final int MASKED_INTERRUPTIBLE = 2;
}
