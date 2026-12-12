// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused triad for {@link TermiosSpeedOps} (slot speed54, Goal 0037).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.TermiosSpeedOps54Check}. Exits nonzero on
 * any failure (integrator-run; no builds this wave). Regression: the
 * four pinned termios speed labels had no owning RTS leg. Positive:
 * set/get round-trips bit-exact, rates independent, read-only const
 * buffer legal for getters, errno preserved on success. Negative:
 * unknown/non-LP64/null profiles, null/pure/short/closed buffers and
 * read-only setter targets refuse before any downcall.
 */
public final class TermiosSpeedOps54Check {
  private TermiosSpeedOps54Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) { passed++; } else { FAILURES.add(name); }
  }

  private interface Throwing { void run() throws Exception; }

  private static String refusedMessage(Throwing r) {
    try { r.run(); } catch (IllegalStateException e) {
      String m = e.getMessage();
      return m != null && m.startsWith("REFUSED") ? m : "WRONG REFUSAL: " + m;
    } catch (Throwable t) { return "RETHREW: " + t; }
    return null;
  }

  public static void main(String[] args) {
    profileRows();
    nativeRows();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("termios-speed54-cases " + passed);
  }

  private static void profileRows() {
    TermiosSpeedOps.Layout d = TermiosSpeedOps.layoutFor("Mac OS X", "x86_64");
    check("profile.darwin64", d.termiosSize == 72L && d.speedWidth == 8L, d.name);
    TermiosSpeedOps.Layout l = TermiosSpeedOps.layoutFor("Linux", "aarch64");
    check("profile.linux64", l.termiosSize == 60L && l.speedWidth == 4L, l.name);
    check("profile.darwin-arm64",
        TermiosSpeedOps.layoutFor("Darwin", "arm64").name.equals("darwin64"), "");
    String win = refusedMessage(() -> TermiosSpeedOps.layoutFor("Windows 11", "amd64"));
    check("profile.windows-refused",
        win != null && win.contains("no pinned termios layout"), String.valueOf(win));
    String i386 = refusedMessage(() -> TermiosSpeedOps.layoutFor("Linux", "x86"));
    check("profile.32bit-refused",
        i386 != null && i386.contains("no pinned termios layout"), String.valueOf(i386));
    String nul = refusedMessage(() -> TermiosSpeedOps.layoutFor(null, "amd64"));
    check("profile.null-refused", nul != null && nul.contains("null os/arch"),
        String.valueOf(nul));
  }

  private static void nativeRows() {
    try {
      System.out.println("termios-speed54 profile: " + TermiosSpeedOps.layout().name);
      PosixFdOps.requireNativeAccess();
    } catch (IllegalStateException e) {
      check("native.profile-access", e.getMessage() != null
          && e.getMessage().startsWith("REFUSED"), String.valueOf(e.getMessage()));
      return;
    }
    check("native.all-bound", TermiosSpeedOps.allBound(), "a family symbol is unbound");
    int size = TermiosSpeedOps.termiosSize();
    try (NativeSegment seg = new NativeSegment(size)) {
      Addr buf = seg.addr(0);
      check("positive.zeroed-reads-b0", TermiosSpeedOps.cfgetispeed(buf) == 0L
          && TermiosSpeedOps.cfgetospeed(buf) == 0L, "");
      DeviceErrno.set(DeviceErrno.EBADF);
      int rcIn = TermiosSpeedOps.cfsetispeed(buf, 13L);
      int rcOut = TermiosSpeedOps.cfsetospeed(buf, 9L);
      check("positive.set-rc0", rcIn == 0 && rcOut == 0, rcIn + "," + rcOut);
      check("positive.round-trip", TermiosSpeedOps.cfgetispeed(buf) == 13L
          && TermiosSpeedOps.cfgetospeed(buf) == 9L, "");
      check("positive.success-errno-preserved",
          DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
      DeviceErrno.set(DeviceErrno.EBADF);
      // A libc buffer setter can store a nonstandard rate. The test
      // does not install these attributes on any terminal.
      int raw = TermiosSpeedOps.cfsetispeed(buf, 999999999L);
      check("positive.raw-rate", raw == 0 && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + raw + " errno=" + DeviceErrno.get());
      check("positive.raw-rate-roundtrip", TermiosSpeedOps.cfgetispeed(buf) == 999999999L
          && TermiosSpeedOps.cfgetospeed(buf) == 9L, "");
    } catch (RuntimeException e) {
      check("positive.round-trip-block", false, String.valueOf(e));
    }
    try (NativeSegment seg = new NativeSegment(size + 16)) {
      check("positive.offset-round-trip", TermiosSpeedOps.cfsetispeed(seg.addr(16), 9L) == 0
          && TermiosSpeedOps.cfgetispeed(seg.addr(16)) == 9L
          && TermiosSpeedOps.cfgetospeed(seg.addr(16)) == 0L, "");
    }
    NativeSegment ro = NativeSegment.readOnlyCString(new byte[size]);
    check("positive.readonly-getter", TermiosSpeedOps.cfgetispeed(ro.addr(0)) == 0L, "");
    DeviceErrno.set(DeviceErrno.EBADF);
    String roRefused = refusedMessage(() -> TermiosSpeedOps.cfsetospeed(ro.addr(0), 13L));
    boolean roPreserved = true;
    for (int i = 0; i < size; i++) { roPreserved &= ro.getByte(i) == 0; }
    check("negative.readonly-setter-refused", roRefused != null
        && roRefused.contains("read-only") && roPreserved
        && DeviceErrno.get() == DeviceErrno.EBADF, String.valueOf(roRefused));
    negativeSliceRows(size);
  }

  private static void negativeSliceRows(int size) {
    String nul = refusedMessage(() -> TermiosSpeedOps.cfgetispeed(null));
    check("negative.null-refused", nul != null && nul.contains("null Addr"),
        String.valueOf(nul));
    String pure = refusedMessage(() -> TermiosSpeedOps.cfgetispeed(Addr.nullAddr()));
    check("negative.pure-refused", pure != null && pure.contains("native Addr"),
        String.valueOf(pure));
    String pureSet = refusedMessage(() -> TermiosSpeedOps.cfsetispeed(Addr.nullAddr(), 13L));
    check("negative.pure-setter-refused", pureSet != null
        && pureSet.contains("native Addr"), String.valueOf(pureSet));
    try (NativeSegment seg = new NativeSegment(size - 1)) {
      String m = refusedMessage(() -> TermiosSpeedOps.cfgetispeed(seg.addr(0)));
      check("negative.short-span-refused", m != null && m.contains("termios span"),
          String.valueOf(m));
    }
    try (NativeSegment seg = new NativeSegment(size + 16)) {
      String m = refusedMessage(() -> TermiosSpeedOps.cfsetospeed(seg.addr(17), 13L));
      check("negative.past-end-refused", m != null && m.contains("termios span"),
          String.valueOf(m));
    }
    NativeSegment doomed = new NativeSegment(size);
    Addr stale = doomed.addr(0);
    doomed.close();
    String closed = refusedMessage(() -> TermiosSpeedOps.cfgetospeed(stale));
    check("negative.closed-refused", closed != null && closed.contains("closed"),
        String.valueOf(closed));
  }
}
