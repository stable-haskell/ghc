// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Goal 0024 no-libdw checks: the exact disabled ABI rows of
 * {@link LibdwDisabled} (pool take NULL, clear no-op, getBacktrace NULL,
 * lookupLocation C int 1 with the buffer untouched, two stable non-NULL
 * one-pointer void finalizer no-ops, unknown-address refusal, errno
 * preservation on both channels).
 *
 * <p>Failing-first: on the parent base this class cannot compile
 * ({@code LibdwDisabled} does not exist there), so the suite is red until
 * the helper lands; every assertion below then pins the disabled
 * contract. Errno is seeded to two nonzero values around each call,
 * including finalizer invocation.
 */
public final class LibdwDisabledCheck {
  private LibdwDisabledCheck() {}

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

  private static byte pattern(int i) {
    return (byte) (i * 31 + 11);
  }

  public static void main(String[] args) throws Exception {
    takeNullRepeated();
    ignoredArgClasses();
    lookupCanaryUntouched();
    errnoSeededEachCall();
    finalizerIdentity();
    finalizerInvokeNoEffect();
    unknownAddressRefused();
    malformedValuesRefused();
    multiFiber();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("libdw-disabled-cases " + passed);
  }

  /** Take returns NULL one hundred times; clear completes as often. */
  private static void takeNullRepeated() {
    boolean allNull = true;
    for (int i = 0; i < 100; i++) {
      Addr got = LibdwDisabled.poolTake();
      allNull &= got != null && got.eq(Addr.nullAddr());
      allNull &= got.profile() == Addr.Profile.PURE && got.token == 0L;
    }
    check("take.repeated-null", allNull, "poolTake strayed from NULL");
    boolean clearOk = true;
    try {
      for (int i = 0; i < 100; i++) {
        LibdwDisabled.poolClear();
      }
    } catch (RuntimeException e) {
      clearOk = false;
    }
    check("clear.repeated-noop", clearOk, "poolClear threw");
  }

  /**
   * Ignored-pointer calls accept NULL and every opaque Addr class without
   * dereference or ownership: live native, closed native, static bytes,
   * and nonzero pure tokens. A closed owner is accepted because the
   * disabled bodies never touch it.
   */
  private static void ignoredArgClasses() {
    NativeSegment live = new NativeSegment(32);
    NativeSegment doomed = new NativeSegment(32);
    Addr closedAddr = doomed.addr(0);
    doomed.close();
    try {
      Addr[] addrs = {
        Addr.nullAddr(),
        Addr.pure(0x1234L),
        live.addr(8),
        closedAddr,
        Addr.staticBytes(new byte[] {'x'}),
      };
      boolean getOk = true;
      for (Addr s : addrs) {
        Addr got = LibdwDisabled.getBacktrace(s);
        getOk &= got != null && got.eq(Addr.nullAddr());
      }
      check("args.getbacktrace-null", getOk, "getBacktrace strayed from NULL");
      boolean lookupOk = true;
      for (Addr s : addrs) {
        for (Addr l : addrs) {
          for (Addr p : addrs) {
            lookupOk &= LibdwDisabled.lookupLocation(s, l, p) == 1;
          }
        }
      }
      check("args.lookup-one", lookupOk, "lookupLocation strayed from 1");
    } finally {
      live.close();
    }
  }

  /** Lookup leaves every canary byte bit-identical (location and co-args). */
  private static void lookupCanaryUntouched() {
    NativeSegment seg = new NativeSegment(128);
    try {
      for (int i = 0; i < 128; i++) {
        seg.setByte(i, pattern(i));
      }
      int r1 = LibdwDisabled.lookupLocation(seg.addr(0), seg.addr(40), seg.addr(96));
      int r2 = LibdwDisabled.lookupLocation(Addr.nullAddr(), seg.addr(40), Addr.nullAddr());
      int r3 = LibdwDisabled.lookupLocation(
          Addr.pure(0x77L), Addr.staticBytes(new byte[] {'y'}), seg.addr(120));
      boolean kept = true;
      for (int i = 0; i < 128; i++) {
        kept &= seg.getByte(i) == pattern(i);
      }
      check("lookup.canary", r1 == 1 && r2 == 1 && r3 == 1 && kept,
          "r=" + r1 + "," + r2 + "," + r3 + " kept=" + kept);
    } finally {
      seg.close();
    }
  }

  /**
   * Both errno channels preserved around each call: {@link DeviceErrno}
   * seeded to two nonzero values per call, {@link FdWrite#errno()}
   * bit-identical before/after.
   */
  private static void errnoSeededEachCall() {
    NativeSegment seg = new NativeSegment(16);
    try {
      Addr opaque = seg.addr(0);
      Addr release = LibdwDisabled.poolReleaseAddress();
      Addr free = LibdwDisabled.backtraceFreeAddress();
      Throwing[] calls = {
        LibdwDisabled::poolTake,
        LibdwDisabled::poolClear,
        () -> LibdwDisabled.getBacktrace(Addr.nullAddr()),
        () -> LibdwDisabled.getBacktrace(opaque),
        () -> LibdwDisabled.lookupLocation(Addr.nullAddr(), Addr.nullAddr(), Addr.nullAddr()),
        () -> LibdwDisabled.lookupLocation(opaque, opaque, opaque),
        () -> LibdwDisabled.callPoolRelease(release, Addr.nullAddr()),
        () -> LibdwDisabled.callPoolRelease(release, opaque),
        () -> LibdwDisabled.callBacktraceFree(free, Addr.nullAddr()),
        () -> LibdwDisabled.callBacktraceFree(free, opaque),
      };
      String[] names = {
        "take", "clear", "get-null", "get-opaque", "lookup-null", "lookup-opaque",
        "release-null", "release-opaque", "free-null", "free-opaque",
      };
      int[] seeds = {DeviceErrno.EIO, DeviceErrno.EBADF};
      for (int c = 0; c < calls.length; c++) {
        boolean ok = true;
        for (int seed : seeds) {
          DeviceErrno.set(seed);
          int fdBefore = FdWrite.errno();
          calls[c].run();
          ok &= DeviceErrno.get() == seed && FdWrite.errno() == fdBefore;
        }
        check("errno." + names[c], ok, "an errno channel moved");
      }
      DeviceErrno.set(0);
    } finally {
      seg.close();
    }
  }

  /**
   * Both finalizer addresses are non-NULL PURE tokens (never NULL, never
   * data bytes, never dereferenceable), repeat-stable to instance
   * identity, and distinct from each other.
   */
  private static void finalizerIdentity() {
    Addr release = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    check("funptr.release-nonnull",
        release != null && !release.eq(Addr.nullAddr())
            && release.profile() == Addr.Profile.PURE && release.asPureToken() != 0L,
        String.valueOf(release == null ? null : release.profile()));
    check("funptr.free-nonnull",
        free != null && !free.eq(Addr.nullAddr())
            && free.profile() == Addr.Profile.PURE && free.asPureToken() != 0L,
        String.valueOf(free == null ? null : free.profile()));
    boolean notData = release.profile() != Addr.Profile.STATIC
        && release.profile() != Addr.Profile.NATIVE
        && free.profile() != Addr.Profile.STATIC
        && free.profile() != Addr.Profile.NATIVE;
    check("funptr.not-data", notData, "a finalizer poses as data bytes");
    check("funptr.release-not-deref",
        refuses(() -> release.readInt8Off(0)), "release dereferenced as data");
    check("funptr.free-not-deref",
        refuses(() -> free.readInt8Off(0)), "free dereferenced as data");
    check("funptr.release-stable",
        LibdwDisabled.poolReleaseAddress() == release
            && LibdwDisabled.poolReleaseAddress().eq(release),
        "release identity drifted");
    check("funptr.free-stable",
        LibdwDisabled.backtraceFreeAddress() == free
            && LibdwDisabled.backtraceFreeAddress().eq(free),
        "free identity drifted");
    check("funptr.distinct", !release.eq(free), "finalizers share an address");
  }

  /** Correct-type invocation with NULL and opaque args: no memory/errno effect. */
  private static void finalizerInvokeNoEffect() {
    NativeSegment seg = new NativeSegment(64);
    try {
      for (int i = 0; i < 64; i++) {
        seg.setByte(i, pattern(i));
      }
      Addr release = LibdwDisabled.poolReleaseAddress();
      Addr free = LibdwDisabled.backtraceFreeAddress();
      DeviceErrno.set(DeviceErrno.EIO);
      int fdBefore = FdWrite.errno();
      LibdwDisabled.callPoolRelease(release, Addr.nullAddr());
      LibdwDisabled.callPoolRelease(release, seg.addr(0));
      LibdwDisabled.callBacktraceFree(free, Addr.nullAddr());
      LibdwDisabled.callBacktraceFree(free, seg.addr(32));
      boolean kept = true;
      for (int i = 0; i < 64; i++) {
        kept &= seg.getByte(i) == pattern(i);
      }
      check("invoke.no-effect",
          kept && DeviceErrno.get() == DeviceErrno.EIO && FdWrite.errno() == fdBefore,
          "invocation moved memory or errno");
      DeviceErrno.set(0);
    } finally {
      seg.close();
    }
  }

  /**
   * Unknown function addresses are refused by both dispatchers: NULL, a
   * forged pure token, data addresses, the sibling finalizer (cross
   * dispatch), Java null, and non-Addr values.
   */
  private static void unknownAddressRefused() {
    NativeSegment seg = new NativeSegment(16);
    try {
      Addr release = LibdwDisabled.poolReleaseAddress();
      Addr free = LibdwDisabled.backtraceFreeAddress();
      Object[] unknowns = {
        Addr.nullAddr(),
        Addr.pure(0xDEADL),
        seg.addr(0),
        Addr.staticBytes(new byte[] {'z'}),
        null,
        "libdwPoolRelease",
      };
      boolean releaseOk = refuses(() -> LibdwDisabled.callPoolRelease(free, Addr.nullAddr()));
      boolean freeOk = refuses(() -> LibdwDisabled.callBacktraceFree(release, Addr.nullAddr()));
      for (Object u : unknowns) {
        releaseOk &= refuses(() -> LibdwDisabled.callPoolRelease(u, Addr.nullAddr()));
        freeOk &= refuses(() -> LibdwDisabled.callBacktraceFree(u, Addr.nullAddr()));
      }
      check("refuse.release-unknown", releaseOk, "an unknown address invoked release");
      check("refuse.free-unknown", freeOk, "an unknown address invoked free");
    } finally {
      seg.close();
    }
  }

  /** Malformed Addr#-lane values refuse: Java null and non-Addr objects. */
  private static void malformedValuesRefused() {
    Object[] bad = {null, "opaque", Long.valueOf(7)};
    boolean getOk = true;
    for (Object b : bad) {
      getOk &= refuses(() -> LibdwDisabled.getBacktrace(b));
    }
    check("refuse.get-malformed", getOk, "getBacktrace accepted a malformed value");
    boolean lookupOk = true;
    for (Object b : bad) {
      lookupOk &= refuses(() -> LibdwDisabled.lookupLocation(b, Addr.nullAddr(), Addr.nullAddr()));
      lookupOk &= refuses(() -> LibdwDisabled.lookupLocation(Addr.nullAddr(), b, Addr.nullAddr()));
      lookupOk &= refuses(() -> LibdwDisabled.lookupLocation(Addr.nullAddr(), Addr.nullAddr(), b));
    }
    check("refuse.lookup-malformed", lookupOk, "lookupLocation accepted a malformed value");
    Addr release = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    boolean argOk = true;
    for (Object b : bad) {
      argOk &= refuses(() -> LibdwDisabled.callPoolRelease(release, b));
      argOk &= refuses(() -> LibdwDisabled.callBacktraceFree(free, b));
    }
    check("refuse.invoke-arg-malformed", argOk, "a finalizer accepted a malformed argument");
  }

  /**
   * Repeated and multi-fiber calls expose accidental global state: two
   * bound fibers plus two carrier threads each keep their own seeded
   * errno while every result stays on-contract; the host cell is
   * untouched throughout.
   */
  private static void multiFiber() throws Exception {
    DeviceErrno.set(DeviceErrno.EINVAL);
    Fiber a = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Fiber b = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    boolean fibersOk = fiberSweep(a, DeviceErrno.EIO) && fiberSweep(b, DeviceErrno.EBADF);
    fibersOk &= DeviceErrno.get() == DeviceErrno.EINVAL;
    check("fiber.cells", fibersOk, "a fiber take/invoke strayed or errno moved");
    DeviceErrno.set(0);
    AtomicReference<String> failure = new AtomicReference<>();
    Thread[] threads = new Thread[2];
    int[] seeds = {DeviceErrno.EIO, DeviceErrno.ENOTTY};
    for (int i = 0; i < 2; i++) {
      final int seed = seeds[i];
      threads[i] = new Thread(() -> {
        try {
          Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
          if (!fiberSweep(f, seed) || DeviceErrno.get() != 0) {
            failure.compareAndSet(null, "thread seed " + seed + " strayed");
          }
        } catch (Throwable e) {
          failure.compareAndSet(null,
              "thread seed " + seed + " threw " + e.getClass().getName() + ": " + e.getMessage());
        }
      });
      threads[i].start();
    }
    for (Thread t : threads) {
      t.join(5000);
    }
    boolean threadsOk = failure.get() == null && !threads[0].isAlive() && !threads[1].isAlive();
    check("fiber.threads", threadsOk, String.valueOf(failure.get()));
  }

  /** Fifty takes plus the full call mix on one bound fiber; errno must hold. */
  private static boolean fiberSweep(Fiber f, int seed) {
    Fiber prev = DeviceErrno.bindFiber(f);
    try {
      DeviceErrno.set(seed);
      Addr release = LibdwDisabled.poolReleaseAddress();
      Addr free = LibdwDisabled.backtraceFreeAddress();
      for (int i = 0; i < 50; i++) {
        if (!LibdwDisabled.poolTake().eq(Addr.nullAddr())) {
          return false;
        }
      }
      LibdwDisabled.poolClear();
      if (!LibdwDisabled.getBacktrace(Addr.nullAddr()).eq(Addr.nullAddr())) {
        return false;
      }
      if (LibdwDisabled.lookupLocation(Addr.nullAddr(), Addr.nullAddr(), Addr.nullAddr()) != 1) {
        return false;
      }
      LibdwDisabled.callPoolRelease(release, Addr.nullAddr());
      LibdwDisabled.callBacktraceFree(free, Addr.nullAddr());
      return DeviceErrno.get() == seed;
    } finally {
      DeviceErrno.unbindFiber(prev);
    }
  }

  private interface Throwing {
    void run();
  }

  private static boolean refuses(Throwing t) {
    try {
      t.run();
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    }
    return false;
  }
}
