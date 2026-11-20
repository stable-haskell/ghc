// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * ADR 0015 allowlist version 3: the per-Haskell-thread device errno cell.
 *
 * <p>{@code __hscore_get_errno} (HsBase.h: {@code return errno}) reads this
 * cell. The device shims ({@link DeviceWrite}, {@link DeviceTty},
 * {@link DevicePoll}) set it the way C sets {@code errno}: a failing call
 * records a platform errno, a successful call preserves the cell.
 *
 * <p>The cell is per Haskell thread: it lives in the running {@link Fiber}
 * (GHC {@code rts/Schedule.c} saves/restores errno across thread switches;
 * here the value is never copied out, so no save/restore is needed). The
 * dispatcher binds the running fiber on entry ({@link Dispatcher#run}) and
 * restores the previous binding on return. With no fiber bound (harness
 * probes, unbound carriers) the calling host thread's cell is used, matching
 * C {@code errno}. {@code __hscore_set_errno} is not a version-3 row.
 *
 * <p>W29N: the per-thread cell ({@code bound} fiber plus host-thread
 * fallback errno) sits behind a 64-stripe direct-mapped {@code Thread ->
 * CarrierErrno} cache (same pattern as {@code MallocOps.FFI_STRIPES}),
 * backed by one {@code ThreadLocal<CarrierErrno>} on stripe miss. Hits skip
 * {@code ThreadLocalMap} hash probing on every {@code get}/{@code set} and
 * on the per-downcall errno publish/capture in {@link MallocOps}. Stripe
 * entries are immutable {@code (thread, cell)} pairs matched by reference;
 * a stale slot only costs one {@code ThreadLocal} hit.
 */
public final class DeviceErrno {
  private DeviceErrno() {}

  /** Bad file descriptor (9 on Linux and Darwin). */
  public static final int EBADF = 9;

  /** Not a terminal (25 on Linux and Darwin). */
  public static final int ENOTTY = 25;

  /** Interrupted call (4 on Linux and Darwin). */
  public static final int EINTR = 4;

  /** Broken pipe (32 on Linux and Darwin). */
  public static final int EPIPE = 32;

  /** No space left on device (28 on Linux and Darwin). */
  public static final int ENOSPC = 28;

  /** Input/output error (5 on Linux and Darwin). A pty hangup reports this natively. */
  public static final int EIO = 5;

  /** Invalid argument (22 on Linux and Darwin). */
  public static final int EINVAL = 22;

  /** No such device or address (6 on Linux and Darwin). */
  public static final int ENXIO = 6;

  /** File too large (27 on Linux and Darwin). */
  public static final int EFBIG = 27;

  /** Try again: 11 on Linux, 35 on Darwin (selected from {@code os.name}). */
  public static final int EAGAIN = eagain();

  private static int eagain() {
    return System.getProperty("os.name", "").startsWith("Mac") ? 35 : 11;
  }

  /** Disk quota exceeded: 122 on Linux, 69 on Darwin (selected from {@code os.name}). */
  public static final int EDQUOT = edquot();

  private static int edquot() {
    return System.getProperty("os.name", "").startsWith("Mac") ? 69 : 122;
  }

  /**
   * W29N: the calling thread's errno cell. The bound fiber doubles as the
   * "is a Haskell thread bound" flag: a non-null bound selects the fiber's
   * {@code deviceErrno}, a null bound selects the host-thread fallback
   * (matching C {@code errno} for unbound carriers and harness probes).
   */
  private static final class CarrierErrno {
    Fiber bound;
    int hostErrno;
  }

  /** W29N: per-thread cell backing the stripe cache below. */
  private static final ThreadLocal<CarrierErrno> CELLS =
      ThreadLocal.withInitial(CarrierErrno::new);

  /** W29N: direct-mapped stripe entries (immutable, reference-matched). */
  private static final class ErrnoStripe {
    final Thread thread;
    final CarrierErrno cell;

    ErrnoStripe(Thread thread, CarrierErrno cell) {
      this.thread = thread;
      this.cell = cell;
    }
  }

  /** W29N: at most 64 entries retained; carriers are process-lifetime platform threads. */
  private static final ErrnoStripe[] STRIPES = new ErrnoStripe[64];

  /** W29N: stripe-cached calling-thread cell (one array load + ref compare on hit). */
  private static CarrierErrno carrierCell() {
    Thread t = Thread.currentThread();
    int idx = (System.identityHashCode(t) >>> 4) & 63;
    ErrnoStripe s = STRIPES[idx];
    if (s != null && s.thread == t) {
      return s.cell;
    }
    CarrierErrno c = CELLS.get();
    STRIPES[idx] = new ErrnoStripe(t, c);
    return c;
  }

  /**
   * The fiber running on the calling carrier, or null when unbound. Legacy
   * view kept for harness/test compatibility: it delegates to the stripe
   * cell, so reads never probe {@code ThreadLocalMap}. Production code
   * calls {@link #getBound}/{@link #setBound} directly.
   */
  static final ThreadLocal<Fiber> BOUND =
      new ThreadLocal<>() {
        @Override
        public Fiber get() {
          return getBound();
        }

        @Override
        public void set(Fiber f) {
          setBound(f);
        }

        @Override
        public void remove() {
          setBound(null);
        }
      };

  /**
   * Bind {@code f} as the calling carrier's running fiber. Returns the
   * previous binding for {@link #unbindFiber}. Production scheduler entry
   * ({@link Dispatcher#run}) only.
   */
  static Fiber bindFiber(Fiber f) {
    CarrierErrno c = carrierCell();
    Fiber prev = c.bound;
    c.bound = f;
    return prev;
  }

  /** Restore the binding saved by {@link #bindFiber}. Touches no Fiber field. */
  static void unbindFiber(Fiber prev) {
    carrierCell().bound = prev;
  }

  /** W29N: the fiber bound on the calling carrier, or null when unbound. */
  static Fiber getBound() {
    return carrierCell().bound;
  }

  /** W29N: set the fiber bound on the calling carrier (null to unbind). */
  static void setBound(Fiber f) {
    carrierCell().bound = f;
  }

  /**
   * The calling Haskell thread's device errno (the bound fiber's cell), or
   * the calling host thread's cell when no fiber is bound. 0 until a shim
   * sets it. Sets nothing.
   */
  public static int get() {
    CarrierErrno c = carrierCell();
    Fiber f = c.bound;
    return f != null ? f.deviceErrno : c.hostErrno;
  }

  /**
   * Record a device errno for the calling Haskell thread (the bound fiber's
   * cell), or the calling host thread's cell when no fiber is bound.
   * Production shims only.
   */
  public static void set(int errno) {
    CarrierErrno c = carrierCell();
    Fiber f = c.bound;
    if (f != null) {
      f.deviceErrno = errno;
    } else {
      c.hostErrno = errno;
    }
  }
}
