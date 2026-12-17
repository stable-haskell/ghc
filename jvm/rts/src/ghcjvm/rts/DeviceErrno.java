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

  /**
   * Would block: identical to {@link #EAGAIN} on both pinned profiles
   * (35 on Darwin, 11 on Linux; POSIX permits the alias and both
   * kernels use it), so one pin covers either spelling a captured
   * kernel errno arrives under (w288-p03).
   */
  public static final int EWOULDBLOCK = EAGAIN;

  /** No child processes (10 on Linux and Darwin): waitpid with nothing to reap. */
  public static final int ECHILD = 10;

  /** No such process (3 on Linux and Darwin): kill to a dead pid. */
  public static final int ESRCH = 3;

  /**
   * True when {@code errno} is the try-again condition under either
   * spelling ({@link #EAGAIN} / {@link #EWOULDBLOCK}, the same pin).
   * Total: every other value, including 0, is false.
   */
  public static boolean isEagainOrWouldBlock(int errno) {
    return errno == EAGAIN;
  }

  private static int eagain() {
    String os = System.getProperty("os.name", "");
    return os.startsWith("Mac") || os.equals("Darwin") ? 35 : 11;
  }

  /** Disk quota exceeded: 122 on Linux, 69 on Darwin (selected from {@code os.name}). */
  public static final int EDQUOT = edquot();

  private static int edquot() {
    String os = System.getProperty("os.name", "");
    return os.startsWith("Mac") || os.equals("Darwin") ? 69 : 122;
  }

  // Filesystem errno pins (w303): mkdir/symlink/readlink/stat/cwd/directory
  // legs publish the captured kernel errno here; Haskell callers map it
  // through strerror for the IOError text (mkdirExists golden:
  // "already exists (File exists)" needs EEXIST=17 -> "File exists").
  /** Operation not permitted (1 on Linux and Darwin). */
  public static final int EPERM = 1;

  /** No such file or directory (2 on Linux and Darwin). */
  public static final int ENOENT = 2;

  /** Permission denied (13 on Linux and Darwin). */
  public static final int EACCES = 13;

  /** File exists (17 on Linux and Darwin): second mkdir/symlink. */
  public static final int EEXIST = 17;

  /** Not a directory (20 on Linux and Darwin). */
  public static final int ENOTDIR = 20;

  /** Is a directory (21 on Linux and Darwin). */
  public static final int EISDIR = 21;

  /** Result too large (34 on Linux and Darwin): short getcwd buffer. */
  public static final int ERANGE = 34;

  /** Directory not empty: 39 on Linux, 66 on Darwin (selected from {@code os.name}). */
  public static final int ENOTEMPTY = enotempty();

  private static int enotempty() {
    String os = System.getProperty("os.name", "");
    return os.startsWith("Mac") || os.equals("Darwin") ? 66 : 39;
  }

  /** Too many symbolic links: 40 on Linux, 62 on Darwin (selected from {@code os.name}). */
  public static final int ELOOP = eloop();

  private static int eloop() {
    String os = System.getProperty("os.name", "");
    return os.startsWith("Mac") || os.equals("Darwin") ? 62 : 40;
  }

  /** File name too long: 36 on Linux, 63 on Darwin (selected from {@code os.name}). */
  public static final int ENAMETOOLONG = enametoolong();

  private static int enametoolong() {
    String os = System.getProperty("os.name", "");
    return os.startsWith("Mac") || os.equals("Darwin") ? 63 : 36;
  }

  /**
   * W29N: the calling thread's errno cell. The bound fiber doubles as the
   * "is a Haskell thread bound" flag: a non-null bound selects the fiber's
   * {@code deviceErrno}, a null bound selects the host-thread fallback
   * (matching C {@code errno} for unbound carriers and harness probes).
   */
  private static final class CarrierErrno {
    /**
     * w188-04: the carrier that owns this cell, captured at creation
     * (construction runs on the owning thread via {@code withInitial}).
     * Pinned accessors refuse foreign-carrier use against this owner.
     */
    final Thread owner = Thread.currentThread();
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

  /**
   * W29N: stripe-cached calling-thread cell (one array load + ref compare on hit).
   * B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link PosixFdOps}):
   * this entry is the anchor: no allocation, no concatenation, no failure text.
   */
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

  /**
   * Note [Single-probe carrier session]
   *
   * <p>The FFI downcall/upcall hot paths used to bracket every native
   * transition with two or three full stripe-cell probes (one {@code
   * Thread.currentThread} + identity-hash + stripe-table load per {@link
   * #get}, {@link #set}, {@link #getBound}, {@link #setBound}, and {@link
   * #unbindFiber} call). The probes all resolve to the same stripe cell for
   * the calling thread, so a synchronous downcall or upcall can pin the cell
   * once and reuse it: one probe per session instead of two or three.
   *
   * <p>The pin is an opaque {@code Object} (the stripe cell, never exposed
   * by type so no caller can fabricate or retain one across threads). Every
   * pinned accessor re-reads the live {@code bound} fiber from the pinned
   * cell on each call, exactly as the re-probing originals do, so a {@code
   * null} pin fails fast with {@code NullPointerException} and a pin used
   * on its owning thread observes identical state. Pins must not cross
   * threads or asynchronous suspensions: every session below spans only
   * synchronous native transitions on the pinning carrier, where the bound
   * fiber cannot change (no Java runs on the carrier mid-session and no
   * other carrier touches this cell).
   *
   * <p>Pin the calling carrier's errno cell for one synchronous FFI
   * session. Zero allocation: returns the live stripe cell opaquely.
   *
   * <p>Carrier-confined (w188-04): every pinned accessor re-checks that
   * the pin is used on its owning carrier and refuses loudly otherwise.
   * A pin silently used on a foreign carrier would read or overwrite the
   * wrong Haskell thread's errno (the wrong bound fiber), corrupting the
   * safe-FFI errno contract below; the refusal keeps that corruption
   * impossible. Sessions span only synchronous native transitions on the
   * pinning carrier, so production pins never cross carriers.
   */
  static Object pinCarrierCell() {
    return carrierCell();
  }

  /**
   * Resolve a session pin to its cell, refusing foreign-carrier use
   * loudly (w188-04). A {@code null} pin still fails fast with {@code
   * NullPointerException}, exactly as before; a pin from another carrier
   * fails with {@code IllegalStateException}.
   */
  private static CarrierErrno checkedPin(Object pin) {
    CarrierErrno c = (CarrierErrno) pin;
    if (c.owner != Thread.currentThread()) {
      throw refuseForeignPin();
    }
    return c;
  }

  /** B3 errno-path cold outlining: cold foreign-pin refusal constructor. */
  private static IllegalStateException refuseForeignPin() {
    return new IllegalStateException(
        "REFUSED: device errno pin used on a foreign carrier");
  }

  /**
   * Pinned {@link #get}: the calling Haskell thread's device errno without a
   * second probe. Refuses with {@code NullPointerException} on a {@code
   * null} pin.
   */
  static int pinnedGet(Object pin) {
    CarrierErrno c = checkedPin(pin);
    Fiber f = c.bound;
    return f != null ? f.deviceErrno : c.hostErrno;
  }

  /**
   * Pinned {@link #set}: records the device errno without a second probe.
   * Refuses with {@code NullPointerException} on a {@code null} pin.
   */
  static void pinnedSet(Object pin, int errno) {
    CarrierErrno c = checkedPin(pin);
    Fiber f = c.bound;
    if (f != null) {
      f.deviceErrno = errno;
    } else {
      c.hostErrno = errno;
    }
  }

  /** Pinned {@link #getBound} without a second probe. See the Note above. */
  static Fiber pinnedGetBound(Object pin) {
    return checkedPin(pin).bound;
  }

  /** Pinned {@link #setBound}/{@link #unbindFiber} without a second probe. */
  static void pinnedSetBound(Object pin, Fiber f) {
    checkedPin(pin).bound = f;
  }

  /**
   * Single-probe {@link #getBound} + {@link #setBound}: installs {@code f}
   * as the calling carrier's bound fiber and returns the previous binding
   * (the {@link #unbindFiber} restore point) with one stripe probe instead
   * of two.
   */
  static Fiber swapBound(Fiber f) {
    CarrierErrno c = carrierCell();
    Fiber prev = c.bound;
    c.bound = f;
    return prev;
  }
}
