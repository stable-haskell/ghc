// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Direct checks for the {@link PosixStatFieldsOps} stat readers
 * ({@code st_dev} signed-32 sign-extended, {@code st_ino} raw word64).
 * Memory legs pin the header-derived offsets (Darwin SDK 15.4, see
 * {@link PosixStatFieldsOps} for header hashes; Linux rows are test
 * branches, not qualification proof), the sign-extension and full-u64
 * value contracts, errno preservation, read-only acceptance, and the
 * refusal legs (null/pure/closed/overrun/lifted). Every expected value
 * is a hardcoded bit pattern or a pinned header constant; this probe
 * consults no oracle file and invents no tolerance. No libc binding, no
 * profile selection, no native transition: run narrow with plain
 * {@code java} ({@code javac --release 25 -Xlint:all -Werror},
 * {@code java -Xmx1g -Xverify:all}). Exits nonzero on any failure.
 */
public final class PosixStatFieldsCheck {
  private PosixStatFieldsCheck() {}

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

  private interface Throwing {
    void run();
  }

  /**
   * Strict refusal oracle: a valid refusal starts with {@code REFUSED}
   * AND carries the expected discriminant.
   */
  private static void checkRefused(String name, Throwing body, String discriminant) {
    String msg = null;
    try {
      body.run();
    } catch (IllegalStateException | IndexOutOfBoundsException e) {
      msg = String.valueOf(e.getMessage());
    }
    boolean ok = msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant);
    check(name, ok, String.valueOf(msg));
  }

  private static byte pattern(int i) {
    return (byte) (i * 31 + 11);
  }

  public static void main(String[] args) {
    System.out.println("info os.name=" + System.getProperty("os.name"));
    System.out.println("info os.arch=" + System.getProperty("os.arch"));
    System.out.println("info layout=" + PosixStatFieldsOps.layoutName());
    layoutPins();
    visibility();
    statDeviceLegs();
    statInodeLegs();
    nonzeroBaseLegs();
    neighbourLegs();
    errnoLegs();
    readOnlyLegs();
    refusalLegs();
    liftedLegs();
    modeTestLegs();
    check("profile.no-selection", !PosixTermOps.isNativeProfile(),
        "a libc binding was selected during a pure-memory run");
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-stat-fields-cases " + passed);
  }

  /** Pinned offsets/widths/span against the header derivation. */
  private static void layoutPins() {
    String layout = PosixStatFieldsOps.layoutName();
    int size = PosixTermOps.statStructSize();
    System.out.println("info statSize=" + size
        + " devOff=" + PosixStatFieldsOps.stDevOff()
        + " devWidth=" + PosixStatFieldsOps.stDevWidth()
        + " inoOff=" + PosixStatFieldsOps.stInoOff()
        + " inoWidth=" + PosixStatFieldsOps.stInoWidth());
    boolean pins;
    if (layout.startsWith("darwin")) {
      pins = size == 144
          && PosixStatFieldsOps.stDevOff() == 0
          && PosixStatFieldsOps.stDevWidth() == 4
          && PosixStatFieldsOps.stInoOff() == 8
          && PosixStatFieldsOps.stInoWidth() == 8;
    } else if (layout.equals("linux-x86_64")) {
      pins = size == 144
          && PosixStatFieldsOps.stDevOff() == 0
          && PosixStatFieldsOps.stDevWidth() == 4
          && PosixStatFieldsOps.stInoOff() == 8
          && PosixStatFieldsOps.stInoWidth() == 8;
    } else {
      pins = layout.equals("linux-aarch64")
          && size == 128
          && PosixStatFieldsOps.stDevOff() == 0
          && PosixStatFieldsOps.stDevWidth() == 4
          && PosixStatFieldsOps.stInoOff() == 8
          && PosixStatFieldsOps.stInoWidth() == 8;
    }
    check("layout.pins", pins, "layout=" + layout + " size=" + size);
  }

  /** The frozen facade methods are public. */
  private static void visibility() {
    boolean facade = true;
    for (String name : new String[] {"statDevice", "statInode", "sIsDir", "sIsReg", "sIsChr",
        "sIsBlk", "sIsFifo", "sIsSock"}) {
      boolean found = false;
      for (var m : PosixStatFieldsOps.class.getMethods()) {
        if (m.getName().equals(name) && m.getDeclaringClass() == PosixStatFieldsOps.class) {
          found = true;
        }
      }
      facade &= found;
    }
    check("visibility.facade-public", facade, "a facade method is not public");
    String leaked = publicLookup("layout")
        + publicLookup("layoutName")
        + publicLookup("stDevOff")
        + publicLookup("stDevWidth")
        + publicLookup("stInoOff")
        + publicLookup("stInoWidth");
    check("visibility.selectors-confined", leaked.isEmpty(), leaked);
  }

  private static String publicLookup(String name) {
    try {
      PosixStatFieldsOps.class.getMethod(name);
    } catch (NoSuchMethodException e) {
      return "";
    }
    return name + " is public (must be package-private)";
  }

  private static void statDeviceLegs() {
    int devOff = PosixStatFieldsOps.stDevOff();
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr base = seg.addr(0);
      boolean roundTrip = true;
      for (int v : new int[] {0, 1, -1, -5, Integer.MIN_VALUE, Integer.MAX_VALUE, 0x80000001}) {
        seg.setInt(devOff, v);
        roundTrip &= PosixStatFieldsOps.statDevice(base) == (long) v;
      }
      check("statDevice.roundtrip", roundTrip, "st_dev mismatch");
    }
    // Sign-extension is explicit: negative int32 words stay negative longs.
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr base = seg.addr(0);
      seg.setInt(devOff, -5);
      boolean neg = PosixStatFieldsOps.statDevice(base) == -5L;
      seg.setInt(devOff, 0x80000000);
      neg &= PosixStatFieldsOps.statDevice(base) == 0xFFFFFFFF80000000L;
      seg.setInt(devOff, 0x7FFFFFFF);
      neg &= PosixStatFieldsOps.statDevice(base) == 0x7FFFFFFFL;
      check("statDevice.sign-extension", neg, "int32 was not sign-extended");
    }
  }

  private static void statInodeLegs() {
    int inoOff = PosixStatFieldsOps.stInoOff();
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr base = seg.addr(0);
      boolean roundTrip = true;
      for (long v : new long[] {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE,
          0x123456789ABCDEF0L, 0xFFFFFFFFFFFFFFFFL}) {
        seg.setLong(inoOff, v);
        roundTrip &= PosixStatFieldsOps.statInode(base) == v;
      }
      check("statInode.roundtrip", roundTrip, "st_ino mismatch");
    }
  }

  /** Token-relative reads at a nonzero base. */
  private static void nonzeroBaseLegs() {
    int devOff = PosixStatFieldsOps.stDevOff();
    int inoOff = PosixStatFieldsOps.stInoOff();
    try (NativeSegment seg = new NativeSegment(16 + PosixTermOps.statStructSize())) {
      Addr base = seg.addr(16);
      seg.setInt(16 + devOff, -1234567);
      seg.setLong(16 + inoOff, 0xFEDCBA9876543210L);
      boolean ok = PosixStatFieldsOps.statDevice(base) == -1234567L
          && PosixStatFieldsOps.statInode(base) == 0xFEDCBA9876543210L;
      check("statFields.base16", ok, "nonzero-base read wrong");
    }
  }

  /** Fields read exactly amid nonzero neighbours; reads change no bytes. */
  private static void neighbourLegs() {
    int size = PosixTermOps.statStructSize();
    int devOff = PosixStatFieldsOps.stDevOff();
    int inoOff = PosixStatFieldsOps.stInoOff();
    try (NativeSegment seg = new NativeSegment(size)) {
      for (int i = 0; i < size; i++) {
        seg.setByte(i, pattern(i));
      }
      seg.setInt(devOff, 0xA5A5A5A5);
      seg.setLong(inoOff, 0x1122334455667788L);
      Addr base = seg.addr(0);
      boolean values = PosixStatFieldsOps.statDevice(base) == 0xFFFFFFFFA5A5A5A5L
          && PosixStatFieldsOps.statInode(base) == 0x1122334455667788L;
      boolean preserved = true;
      for (int i = 0; i < size; i++) {
        boolean inDev = i >= devOff && i < devOff + 4;
        boolean inIno = i >= inoOff && i < inoOff + 8;
        if (!inDev && !inIno) {
          preserved &= seg.getByte(i) == pattern(i);
        }
      }
      check("statFields.neighbours", values && preserved,
          "values=" + values + " preserved=" + preserved);
    }
  }

  /** Pure memory ops: errno preserved. */
  private static void errnoLegs() {
    try (NativeSegment seg = new NativeSegment(PosixTermOps.statStructSize())) {
      Addr base = seg.addr(0);
      DeviceErrno.set(DeviceErrno.EINTR);
      PosixStatFieldsOps.statDevice(base);
      PosixStatFieldsOps.statInode(base);
      check("statFields.errno-preserved", DeviceErrno.get() == DeviceErrno.EINTR,
          "errno=" + DeviceErrno.get());
    }
  }

  /** Read-only storage is legal for pure reads. */
  private static void readOnlyLegs() {
    int size = PosixTermOps.statStructSize();
    int devOff = PosixStatFieldsOps.stDevOff();
    int inoOff = PosixStatFieldsOps.stInoOff();
    byte[] bytes = new byte[size];
    for (int i = 0; i < size; i++) {
      bytes[i] = pattern(i);
    }
    int dev = -31415926;
    long ino = 0xCAFEBABEDEADBEEFL;
    bytes[devOff] = (byte) dev;
    bytes[devOff + 1] = (byte) (dev >>> 8);
    bytes[devOff + 2] = (byte) (dev >>> 16);
    bytes[devOff + 3] = (byte) (dev >>> 24);
    for (int b = 0; b < 8; b++) {
      bytes[inoOff + b] = (byte) (ino >>> (8 * b));
    }
    NativeSegment ro = NativeSegment.readOnlyCString(bytes);
    Addr base = Addr.nativeAddr(ro, 0);
    boolean ok = PosixStatFieldsOps.statDevice(base) == (long) dev
        && PosixStatFieldsOps.statInode(base) == ino;
    check("statFields.good-readonly-ok", ok, "read-only read wrong");
  }

  /** Bad Addr classes and short spans refuse loudly. */
  private static void refusalLegs() {
    // A closed owner cannot be re-wrapped through the checked factory, so
    // build the stale Addr through an open segment first, then close it.
    NativeSegment doomed = new NativeSegment(256);
    Addr stale = doomed.addr(0);
    doomed.close();
    int size = PosixTermOps.statStructSize();
    try (NativeSegment seg = new NativeSegment(size);
        NativeSegment tiny = new NativeSegment(8)) {
      Addr shortAddr = tiny.addr(0);
      Addr pure = Addr.pure(7L);
      Addr nullAddr = Addr.nullAddr();
      Addr stat = Addr.staticBytes(new byte[] {1, 2, 3});
      Addr overrun = seg.addr(size - 4);
      Addr negative = seg.addr(-8);
      checkRefused("memory.statDevice-null",
          () -> PosixStatFieldsOps.statDevice(null), "null Addr");
      checkRefused("memory.statDevice-pure",
          () -> PosixStatFieldsOps.statDevice(pure), "native Addr");
      checkRefused("memory.statDevice-nulladdr",
          () -> PosixStatFieldsOps.statDevice(nullAddr), "native Addr");
      checkRefused("memory.statDevice-static",
          () -> PosixStatFieldsOps.statDevice(stat), "native Addr");
      checkRefused("memory.statDevice-closed",
          () -> PosixStatFieldsOps.statDevice(stale), "closed");
      checkRefused("memory.statDevice-short",
          () -> PosixStatFieldsOps.statDevice(shortAddr), "span over");
      checkRefused("memory.statDevice-overrun",
          () -> PosixStatFieldsOps.statDevice(overrun), "span over");
      checkRefused("memory.statDevice-negative",
          () -> PosixStatFieldsOps.statDevice(negative), "span over");
      checkRefused("memory.statInode-null",
          () -> PosixStatFieldsOps.statInode(null), "null Addr");
      checkRefused("memory.statInode-pure",
          () -> PosixStatFieldsOps.statInode(pure), "native Addr");
      checkRefused("memory.statInode-nulladdr",
          () -> PosixStatFieldsOps.statInode(nullAddr), "native Addr");
      checkRefused("memory.statInode-static",
          () -> PosixStatFieldsOps.statInode(stat), "native Addr");
      checkRefused("memory.statInode-closed",
          () -> PosixStatFieldsOps.statInode(stale), "closed");
      checkRefused("memory.statInode-short",
          () -> PosixStatFieldsOps.statInode(shortAddr), "span over");
      checkRefused("memory.statInode-overrun",
          () -> PosixStatFieldsOps.statInode(overrun), "span over");
      checkRefused("memory.statInode-negative",
          () -> PosixStatFieldsOps.statInode(negative), "span over");
    }
  }

  /**
   * A struct span intersecting a registered lifted cell refuses (cell
   * bytes are non-authoritative), whether the cell sits on a read field
   * or elsewhere in the validated span.
   */
  private static void liftedLegs() {
    int size = PosixTermOps.statStructSize();
    int devOff = PosixStatFieldsOps.stDevOff();
    NativeSegment seg = new NativeSegment(size);
    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr("lifted-stat");
    try {
      StablePtrCells.installStablePtrCells(seg, Map.of((long) devOff, (Object) carrier));
      Addr base = seg.addr(0);
      checkRefused("memory.statDevice-lifted-field",
          () -> PosixStatFieldsOps.statDevice(base), "lifted");
      checkRefused("memory.statInode-lifted-field",
          () -> PosixStatFieldsOps.statInode(base), "lifted");
    } finally {
      StableTable.RUNTIME.free(carrier.id);
      seg.close();
    }
    NativeSegment seg2 = new NativeSegment(size);
    StableTable.StablePtr carrier2 = StableTable.RUNTIME.mkPtr("lifted-stat-far");
    try {
      // Last in-span 8-byte cell: disjoint from both read fields, still
      // inside the validated full-struct span, still refuses.
      StablePtrCells.installStablePtrCells(seg2, Map.of((long) (size - 8), (Object) carrier2));
      Addr base = seg2.addr(0);
      checkRefused("memory.statDevice-lifted-far",
          () -> PosixStatFieldsOps.statDevice(base), "lifted");
      checkRefused("memory.statInode-lifted-far",
          () -> PosixStatFieldsOps.statInode(base), "lifted");
    } finally {
      StableTable.RUNTIME.free(carrier2.id);
      seg2.close();
    }
  }

  /**
   * The six S_ISxxx mode tests: each answers 1 for its own type bits (with and without
   * permission bits, which must not affect the test) and 0 for every other type. Pure bit
   * tests; errno untouched.
   */
  private static void modeTestLegs() {
    long[] types = {0040000L, 0100000L, 0020000L, 0060000L, 0010000L, 0140000L};
    String[] names = {"sIsDir", "sIsReg", "sIsChr", "sIsBlk", "sIsFifo", "sIsSock"};
    java.util.List<java.util.function.LongFunction<Integer>> legs = java.util.List.of(
        PosixStatFieldsOps::sIsDir, PosixStatFieldsOps::sIsReg, PosixStatFieldsOps::sIsChr,
        PosixStatFieldsOps::sIsBlk, PosixStatFieldsOps::sIsFifo, PosixStatFieldsOps::sIsSock);
    for (int i = 0; i < types.length; i++) {
      for (long perm : new long[] {0L, 0644L, 0777L}) {
        long mode = types[i] | perm;
        for (int j = 0; j < legs.size(); j++) {
          int want = i == j ? 1 : 0;
          int got = legs.get(j).apply(mode);
          check("modetest." + names[j] + "-0" + Long.toOctalString(mode),
              got == want, "got=" + got + " want=" + want);
        }
      }
    }
    DeviceErrno.set(DeviceErrno.EPIPE);
    PosixStatFieldsOps.sIsDir(0040755L);
    PosixStatFieldsOps.sIsReg(0100644L);
    PosixStatFieldsOps.sIsChr(0020600L);
    PosixStatFieldsOps.sIsBlk(0060600L);
    PosixStatFieldsOps.sIsFifo(0010644L);
    PosixStatFieldsOps.sIsSock(0140755L);
    check("modetest.errno-untouched", DeviceErrno.get() == DeviceErrno.EPIPE,
        "errno=" + DeviceErrno.get());
  }
}
