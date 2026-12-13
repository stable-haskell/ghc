// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused triad for {@link PosixPendingOps} (slot sigpend60, Goal 0037).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.PosixPendingOps60Check} (integrator-run).
 * Regression: {@code sigpending}/{@code alarm}/{@code getlogin} had no
 * owning RTS leg. Positive: sigpending rc 0 with errno preserved,
 * alarm(0) cancel answering 0 (never schedules delivery), getlogin
 * bounded copy or C NULL with errno published. Negative: pure-profile
 * refusals, null/short/closed/read-only spans with bytes preserved,
 * and out-of-lane alarm seconds refused before any host effect.
 */
public final class PosixPendingOps60Check {
  private PosixPendingOps60Check() {}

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
    pureRows();
    nativeRows();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-pending60-cases " + passed);
  }

  private static void gateRows() {
    check("gate.sigset-bytes-eq-termops",
        PosixPendingOps.sigsetBytes() == PosixTermOps.sigsetBytes() && PosixPendingOps.sigsetBytes() > 0,
        "sigsetBytes=" + PosixPendingOps.sigsetBytes());
    check("gate.table", PosixPendingOps.symbolTable().equals(List.of("sigpending", "alarm", "getlogin")),
        String.valueOf(PosixPendingOps.symbolTable()));
    String win = refusedMessage(() -> PosixPendingOps.layoutNameFor("Windows 11", "amd64"));
    check("gate.windows-refused", win != null && win.contains("no pinned layout"), String.valueOf(win));
  }

  private static void pureRows() {
    check("neg.pure-alarm-refused",
        refusedMessage(() -> PosixPendingOps.alarm(0L)) != null, "");
    check("neg.pure-getlogin-refused",
        refusedMessage(() -> PosixPendingOps.getlogin()) != null, "");
    check("neg.pure-sigpending-refused", refusedMessage(() -> {
      try (NativeSegment seg = new NativeSegment(PosixPendingOps.sigsetBytes())) {
        PosixPendingOps.sigpending(Addr.nativeAddr(seg, 0));
      }
    }) != null, "");
    check("neg.alarm-negative-refused",
        refusedMessage(() -> PosixPendingOps.alarm(-1L)) != null, "");
    check("neg.alarm-overlane-refused",
        refusedMessage(() -> PosixPendingOps.alarm(4294967296L)) != null, "");
    check("neg.sigpending-null",
        refusedMessage(() -> PosixPendingOps.sigpending(null)) != null, "");
    check("neg.sigpending-nulladdr",
        refusedMessage(() -> PosixPendingOps.sigpending(Addr.nullAddr())) != null, "");
    int bytes = PosixPendingOps.sigsetBytes();
    try (NativeSegment tiny = new NativeSegment(bytes - 1L)) {
      tiny.setByte(0, (byte) 0x5A);
      Addr a = Addr.nativeAddr(tiny, 0);
      String msg = refusedMessage(() -> PosixPendingOps.sigpending(a));
      check("neg.sigpending-short-refused", msg != null && msg.contains("span"), String.valueOf(msg));
      check("neg.sigpending-short-bytes-preserved", tiny.getByte(0) == (byte) 0x5A, "");
    }
    NativeSegment doomed = new NativeSegment(bytes);
    Addr closed = Addr.nativeAddr(doomed, 0);
    doomed.close();
    check("neg.sigpending-closed-refused",
        refusedMessage(() -> PosixPendingOps.sigpending(closed)) != null, "");
    NativeSegment ro = NativeSegment.readOnlyCString(new byte[bytes]);
    check("neg.sigpending-readonly-refused",
        refusedMessage(() -> PosixPendingOps.sigpending(Addr.nativeAddr(ro, 0))) != null, "");
  }

  private static void nativeRows() {
    try {
      PosixPendingOps.requireNativeAccess();
      PosixPendingOps.selectNativeProfile();
    } catch (IllegalStateException e) {
      check("native.select", false, String.valueOf(e.getMessage()));
      return;
    }
    check("native.all-bound", PosixPendingOps.symbolAddress("sigpending") > 0
        && PosixPendingOps.symbolAddress("alarm") > 0 && PosixPendingOps.symbolAddress("getlogin") > 0,
        PosixPendingOps.boundLibrary());
    int bytes = PosixPendingOps.sigsetBytes();
    try (NativeSegment seg = new NativeSegment(bytes)) {
      Addr set = Addr.nativeAddr(seg, 0);
      DeviceErrno.set(DeviceErrno.EBADF);
      int rc = PosixPendingOps.sigpending(set);
      check("pos.sigpending-rc0", rc == 0, "rc=" + rc);
      check("pos.sigpending-errno-preserved", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
    }
    // alarm(0) only cancels a pending alarm (none exists in this fresh
    // JVM): no SIGALRM is ever scheduled, so no delivery can occur.
    check("pos.alarm0-cancel", PosixPendingOps.alarm(0L) == 0L, "");
    check("pos.alarm0-idempotent", PosixPendingOps.alarm(0L) == 0L, "");
    check("neg.alarm-overlane-native-refused",
        refusedMessage(() -> PosixPendingOps.alarm(4294967296L)) != null, "");
    // getlogin: host-dependent NULL is legal C; a non-NULL answer must
    // be a bounded readable owned copy, NULL must publish errno.
    DeviceErrno.set(0);
    Addr login = PosixPendingOps.getlogin();
    if (login == Addr.nullAddr()) {
      check("pos.getlogin-null-errno", DeviceErrno.get() != 0, "errno=0");
    } else {
      String name = CStringOps.decodeCString(login);
      check("pos.getlogin-copy-readable",
          login.profile() == Addr.Profile.NATIVE, "name=" + name);
      check("pos.getlogin-stale-not-shared", PosixPendingOps.getlogin() != login, "");
    }
  }
}
