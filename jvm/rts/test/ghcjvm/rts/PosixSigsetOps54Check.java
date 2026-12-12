// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused triad for {@link PosixSigsetOps} (slot sigset54, Goal 0037).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.PosixSigsetOps54Check} (integrator-run).
 * Regression: the three labels had no owning RTS leg. Positive:
 * fill/member/delete membership, errno preserved, const read-only
 * membership. Negative: unknown-OS, null/short/closed/read-only
 * refusals with bytes preserved, host-specific signal zero behavior.
 */
public final class PosixSigsetOps54Check {
  private PosixSigsetOps54Check() {}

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

  private static String refusedMessage(Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      return msg != null && msg.startsWith("REFUSED") ? msg : "WRONG REFUSAL: " + msg;
    } catch (Throwable t) {
      return "WRONG THROWABLE: " + t;
    }
    return null;
  }

  public static void main(String[] args) {
    gateRows();
    structuralRows();
    nativeRows();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-sigset54-cases " + passed);
  }

  private static void gateRows() {
    check("gate.sigset-bytes-eq-termops",
        PosixSigsetOps.sigsetBytes() == PosixTermOps.sigsetBytes() && PosixSigsetOps.sigsetBytes() > 0,
        "sigsetBytes=" + PosixSigsetOps.sigsetBytes());
    check("gate.table", PosixSigsetOps.symbolTable().equals(List.of("sigfillset", "sigdelset", "sigismember")),
        String.valueOf(PosixSigsetOps.symbolTable()));
    String win = refusedMessage(() -> PosixSigsetOps.layoutNameFor("Windows 11", "amd64"));
    check("gate.windows-refused", win != null && win.contains("no pinned layout"), String.valueOf(win));
    String tiny = refusedMessage(() -> PosixSigsetOps.layoutNameFor("Linux", "x86"));
    check("gate.32bit-refused", tiny != null && tiny.contains("no pinned layout"), String.valueOf(tiny));
  }

  private static void structuralRows() {
    int bytes = PosixSigsetOps.sigsetBytes();
    check("neg.fill-null", refusedMessage(() -> PosixSigsetOps.sigfillset(null)) != null, "");
    check("neg.fill-nulladdr",
        refusedMessage(() -> PosixSigsetOps.sigfillset(Addr.nullAddr())) != null, "");
    check("neg.member-nulladdr",
        refusedMessage(() -> PosixSigsetOps.sigismember(Addr.nullAddr(), 2)) != null, "");
    try (NativeSegment tiny = new NativeSegment(bytes - 1L)) {
      tiny.setByte(0, (byte) 0x5A);
      Addr a = Addr.nativeAddr(tiny, 0);
      String msg = refusedMessage(() -> PosixSigsetOps.sigfillset(a));
      check("neg.fill-short-refused", msg != null && msg.contains("span"), String.valueOf(msg));
      check("neg.fill-short-bytes-preserved", tiny.getByte(0) == (byte) 0x5A, "");
    }
    NativeSegment doomed = new NativeSegment(bytes);
    Addr closed = Addr.nativeAddr(doomed, 0);
    doomed.close();
    check("neg.fill-closed-refused", refusedMessage(() -> PosixSigsetOps.sigfillset(closed)) != null, "");
    NativeSegment ro = NativeSegment.readOnlyCString(new byte[bytes]);
    Addr roAddr = Addr.nativeAddr(ro, 0);
    check("neg.fill-readonly-refused", refusedMessage(() -> PosixSigsetOps.sigfillset(roAddr)) != null, "");
    check("neg.del-readonly-refused", refusedMessage(() -> PosixSigsetOps.sigdelset(roAddr, 2)) != null, "");
  }

  private static void nativeRows() {
    try {
      PosixSigsetOps.requireNativeAccess();
    } catch (IllegalStateException e) {
      check("native.access-granted", false, String.valueOf(e.getMessage()));
      return;
    }
    try {
      PosixSigsetOps.selectNativeProfile();
    } catch (IllegalStateException e) {
      check("native.select", false, String.valueOf(e.getMessage()));
      return;
    }
    check("native.all-bound", PosixSigsetOps.symbolAddress("sigfillset") > 0
        && PosixSigsetOps.symbolAddress("sigdelset") > 0 && PosixSigsetOps.symbolAddress("sigismember") > 0,
        PosixSigsetOps.boundLibrary());
    int bytes = PosixSigsetOps.sigsetBytes();
    // Regression/positive: fill -> member -> delete -> non-member.
    try (NativeSegment seg = new NativeSegment(bytes)) {
      Addr set = Addr.nativeAddr(seg, 0);
      check("pos.empty-nonmember", PosixSigsetOps.sigismember(set, 2) == 0, "");
      check("pos.fill-rc", PosixSigsetOps.sigfillset(set) == 0, "");
      boolean any = false;
      for (int i = 0; i < bytes; i++) {
        any |= seg.getByte(i) != 0;
      }
      check("pos.fill-nonempty", any, "");
      check("pos.member-after-fill", PosixSigsetOps.sigismember(set, 2) == 1, "");
      check("pos.del-rc", PosixSigsetOps.sigdelset(set, 2) == 0, "");
      check("pos.nonmember-after-del", PosixSigsetOps.sigismember(set, 2) == 0, "");
      check("pos.other-signo-stays", PosixSigsetOps.sigismember(set, 9) == 1, "");
    }
    // Positive: success preserves the errno cell.
    try (NativeSegment seg = new NativeSegment(bytes)) {
      Addr set = Addr.nativeAddr(seg, 0);
      DeviceErrno.set(DeviceErrno.EBADF);
      PosixSigsetOps.sigfillset(set);
      PosixSigsetOps.sigismember(set, 2);
      PosixSigsetOps.sigdelset(set, 2);
      check("pos.success-errno-preserved", DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
    }
    // Positive: sigismember is const — read-only storage is legal.
    NativeSegment ro = NativeSegment.readOnlyCString(new byte[bytes]);
    check("pos.member-readonly-const", PosixSigsetOps.sigismember(Addr.nativeAddr(ro, 0), 2) == 0, "");
    // The Darwin libc treats signal zero as absent. Linux rejects it.
    // Check both the libc result and the fiber's errno on this boundary.
    int expectedZero = bytes == 4 ? 0 : -1;
    int expectedErrno = bytes == 4 ? DeviceErrno.EBADF : DeviceErrno.EINVAL;
    try (NativeSegment seg = new NativeSegment(bytes)) {
      Addr set = Addr.nativeAddr(seg, 0);
      PosixSigsetOps.sigfillset(set);
      DeviceErrno.set(DeviceErrno.EBADF);
      int member0 = PosixSigsetOps.sigismember(set, 0);
      check("neg.member-signo0", member0 == expectedZero && DeviceErrno.get() == expectedErrno,
          "rc=" + member0 + " errno=" + DeviceErrno.get());
      DeviceErrno.set(DeviceErrno.EBADF);
      int del0 = PosixSigsetOps.sigdelset(set, 0);
      check("neg.del-signo0", del0 == expectedZero && DeviceErrno.get() == expectedErrno,
          "rc=" + del0 + " errno=" + DeviceErrno.get());
      check("neg.failed-del-preserves-member", PosixSigsetOps.sigismember(set, 2) == 1, "");
    }
  }
}
