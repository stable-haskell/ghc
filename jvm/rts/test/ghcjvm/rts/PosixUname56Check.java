// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Triad for PosixUnameOps.uname (pinned unix-2.8.8.0
 * System.Posix.Unistd.getSystemID: ccall unsafe "uname" Ptr CUtsname
 * -> IO CInt into allocaBytes sizeof(struct utsname)).
 * Regression: no real uname leg existed (production lowering refused
 * the pinned node). Positive: rc 0, sysname field NUL-terminated
 * non-empty at offset 0, no overrun before a nonzero base, errno
 * preserved on success. Negative: bad spans/profiles fail closed
 * REFUSED before downcall (bytes+errno untouched).
 * Pins: Darwin64 utsname 1280 (5x256), Linux64 390 (6x65). Not run here. */
public final class PosixUname56Check {
  private PosixUname56Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) { passed++; } else { FAILURES.add(name); }
  }
  private interface Throwing { void run(); }
  private static void checkRefused(String name, Throwing body, String discriminant) {
    String msg = null;
    try { body.run(); } catch (IllegalStateException | IndexOutOfBoundsException e) {
      msg = String.valueOf(e.getMessage());
    }
    check(name, msg != null && msg.startsWith("REFUSED") && msg.contains(discriminant),
        String.valueOf(msg));
  }
  public static void main(String[] args) {
    PosixFdOps.selectNativeProfile();
    System.out.println("info os.name=" + System.getProperty("os.name")
        + " os.arch=" + System.getProperty("os.arch"));
    layoutPins();
    visibility();
    unameLegs();
    refusalLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-uname56-cases " + passed);
  }
  private static void layoutPins() {
    var d = PosixUnameOps.layoutFor("Darwin", "aarch64");
    var l = PosixUnameOps.layoutFor("Linux", "x86_64");
    check("layout.darwin-pins", d.utsnameSize == 1280, d.name + "=" + d.utsnameSize);
    check("layout.linux-pins", l.utsnameSize == 390, l.name + "=" + l.utsnameSize);
    checkRefused("layout.refuse-windows",
        () -> PosixUnameOps.layoutFor("Windows 11", "amd64"), "no pinned");
    checkRefused("layout.refuse-arch",
        () -> PosixUnameOps.layoutFor("Linux", "riscv64"), "no pinned");
    checkRefused("layout.refuse-null-os",
        () -> PosixUnameOps.layoutFor(null, "aarch64"), "no pinned");
  }
  private static void visibility() {
    boolean facade = false;
    for (var m : PosixUnameOps.class.getMethods()) {
      if (m.getName().equals("uname") && m.getReturnType() == int.class
          && m.getParameterCount() == 1
          && m.getParameterTypes()[0] == Addr.class
          && m.getDeclaringClass() == PosixUnameOps.class) {
        facade = true;
      }
    }
    check("visibility.facade-public", facade, "uname(Addr)int must be public");
    check("visibility.selectors-confined",
        !isPublic("layout") && !isPublic("layoutFor"), "selectors must stay package-private");
  }
  private static boolean isPublic(String name) {
    try { PosixUnameOps.class.getMethod(name); return true; }
    catch (NoSuchMethodException e) { return false; }
  }
  private static boolean sysnameOk(NativeSegment seg, long base) {
    // Field 0 (sysname) is a NUL-terminated printable string; the
    // byte right after the terminating NUL is left unspecified, so
    // only the terminator-within-field and non-empty shape pin.
    int len = 0;
    while (base + len < seg.byteSize() && seg.getByte(base + len) != 0) {
      byte b = seg.getByte(base + len);
      if (b < 0x20 || b > 0x7e) { return false; }
      len++;
    }
    long fieldLen = PosixUnameOps.layout().fieldSize;
    return len > 0 && len < fieldLen;
  }
  private static void unameLegs() {
    long size = PosixUnameOps.layout().utsnameSize;
    try (NativeSegment seg = new NativeSegment(size)) {
      DeviceErrno.set(4242);
      int rc = PosixUnameOps.uname(seg.addr(0));
      check("regression.uname-fills-sysname", rc == 0 && sysnameOk(seg, 0),
          "rc=" + rc);
      check("uname.errno-preserved-on-success", DeviceErrno.get() == 4242,
          "errno=" + DeviceErrno.get());
    }
    try (NativeSegment seg = new NativeSegment(16 + size)) {
      for (int i = 0; i < 16; i++) { seg.setByte(i, (byte) 0x5a); }
      int rc = PosixUnameOps.uname(seg.addr(16));
      boolean head = true;
      for (int i = 0; i < 16; i++) { head &= seg.getByte(i) == (byte) 0x5a; }
      check("uname.nonzero-base-no-overrun", rc == 0 && head && sysnameOk(seg, 16),
          "rc=" + rc + " headIntact=" + head);
    }
  }
  private static void refusalLegs() {
    long size = PosixUnameOps.layout().utsnameSize;
    try (NativeSegment seg = new NativeSegment(size)) {
      seg.setByte(0, (byte) 0x33);
      DeviceErrno.set(7);
      checkRefused("negative.uname-nulladdr", () -> PosixUnameOps.uname(Addr.nullAddr()), "native Addr");
      checkRefused("negative.uname-null", () -> PosixUnameOps.uname(null), "null Addr");
      checkRefused("negative.uname-pure-nonzero", () -> PosixUnameOps.uname(Addr.pure(8L)), "native Addr");
      check("negative.refusal-errno-untouched", DeviceErrno.get() == 7
          && seg.getByte(0) == (byte) 0x33, "errno=" + DeviceErrno.get());
    }
    try (NativeSegment tiny = new NativeSegment(size - 1)) {
      checkRefused("negative.uname-short-span", () -> PosixUnameOps.uname(tiny.addr(0)), "utsname span");
    }
    int roLen = (int) size;
    NativeSegment ro = NativeSegment.readOnlyBytes(new byte[roLen]);
    checkRefused("negative.uname-read-only",
        () -> PosixUnameOps.uname(Addr.nativeAddr(ro, 0)), "read-only");
    NativeSegment doomed = new NativeSegment(size);
    Addr dead = doomed.addr(0);
    doomed.close();
    checkRefused("negative.closed-owner", () -> PosixUnameOps.uname(dead), "closed");
  }
}
