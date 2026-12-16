// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;
import java.util.Set;

/**
 * INV-QUAL-007 triad check (w307 slot 07): Signals, DevicePoll/Worker,
 * Delay bounds, FdRouteWait closed/invalid refusal.
 *
 * <p>Regression: {@link FdRouteWait#route} consulted the dup table for
 * fd 0 and negative fds, so a corrupt admission table keyed by 0 or a
 * negative descriptor admitted a write the contract rejects (EBADF);
 * {@link DevicePoll#pollDeadlineNanos} wrapped on millisecond overflow
 * instead of saturating.
 *
 * <p>Positive: std/dup routing lanes, closed-dup isolation, clamped poll
 * deadlines (exact, negative-origin, saturating), write-poll readiness,
 * siginfo sizes, shared-CAF winner, worker slice write.
 *
 * <p>Negative: fd 0 / negative fd refusal with EBADF (route and poll),
 * loud bad-dup-target, dup-map validation, signal-install 32-bit
 * narrowing refusal, non-Addr mask refusal, unbound drain refusal,
 * worker null/out-of-range refusal, sharedCAF null refusal.
 */
public final class SignalDeviceW307Check {
  private SignalDeviceW307Check() {}

  private static int failures;

  private static void ck(String name, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + name);
    if (!ok) {
      failures++;
    }
  }

  private static boolean throwsType(Runnable r, Class<? extends Throwable> type) {
    try {
      r.run();
      return false;
    } catch (Throwable t) {
      return type.isInstance(t);
    }
  }

  public static void main(String[] args) throws Exception {
    Map<Long, Long> dups = Map.of(3L, 1L, 4L, 2L);

    // Regression: corrupt dup keys 0 / negative must never admit.
    ck("reg-fd0-corrupt-dup", !FdRouteWait.route(0L, Map.of(0L, 1L), null).admitted());
    ck("reg-negfd-corrupt-dup", !FdRouteWait.route(-3L, Map.of(-3L, 2L), null).admitted());
    // 5 * 2^56 ms * 1e6 wraps to a positive 2^62 ns pre-fix; must saturate.
    ck("reg-deadline-overflow-saturates",
        DevicePoll.pollDeadlineNanos(360287970189639680L, 0L) == Long.MAX_VALUE);

    // Positive routing.
    ck("pos-std-out", FdRouteWait.route(1L, null, null).admitted()
        && FdRouteWait.route(1L, null, null).lane() == FdRouteWait.FdLane.OUT);
    ck("pos-std-err", FdRouteWait.route(2L, null, null).admitted()
        && FdRouteWait.route(2L, null, null).lane() == FdRouteWait.FdLane.ERR);
    ck("pos-dup-out", FdRouteWait.route(3L, dups, null).admitted()
        && FdRouteWait.route(3L, dups, null).lane() == FdRouteWait.FdLane.OUT);
    ck("pos-dup-err", FdRouteWait.route(4L, dups, null).admitted()
        && FdRouteWait.route(4L, dups, null).lane() == FdRouteWait.FdLane.ERR);
    ck("pos-closed-dup-isolated", !FdRouteWait.route(3L, dups, Set.of(3L)).admitted()
        && FdRouteWait.route(1L, dups, Set.of(3L)).admitted()
        && !FdRouteWait.route(1L, null, Set.of(1L)).admitted());
    DeviceErrno.set(DeviceErrno.EIO);
    ck("pos-route-errno-preserved", FdRouteWait.routeOrSetErrno(1L, null, null).admitted()
        && DeviceErrno.get() == DeviceErrno.EIO);
    ck("pos-clamp-poll-millis", DevicePoll.clampPollMillis(-42L) == -1L
        && DevicePoll.clampPollMillis(0L) == 0L
        && DevicePoll.clampPollMillis(250L) == 250L
        && DevicePoll.clampPollMillis(Long.MAX_VALUE) == Integer.MAX_VALUE);
    ck("pos-deadline-exact", DevicePoll.pollDeadlineNanos(100L, 1000L) == 100_001_000L);
    ck("pos-deadline-neg-origin", DevicePoll.pollDeadlineNanos(DevicePoll.MAX_POLL_MILLIS, -5000L)
        == -5000L + (long) Integer.MAX_VALUE * 1_000_000L);
    ck("pos-deadline-add-saturates",
        DevicePoll.pollDeadlineNanos(DevicePoll.MAX_POLL_MILLIS, Long.MAX_VALUE - 1L)
            == Long.MAX_VALUE);
    DeviceErrno.set(DeviceErrno.ENOTTY);
    long w = DevicePoll.ready(1L, 1L, 0L, 0L);
    ck("pos-write-poll-ready", w == 1L && DeviceErrno.get() == DeviceErrno.ENOTTY);
    ck("pos-siginfo-sizes", SignalInstallOps.sizeofSiginfoTFor("Mac OS X", "aarch64") == 104L
        && SignalInstallOps.sizeofSiginfoTFor("Linux", "x86_64") == 128L);
    ck("pos-revents-fail-closed", !DevicePoll.pollReadReady(-1)
        && !DevicePoll.pollIsReady(-1, true)
        && DevicePoll.pollReadReady(DevicePoll.POLLIN | DevicePoll.POLLHUP)
        && !DevicePoll.pollReadReady(DevicePoll.POLLNVAL));
    Object payload = new Object();
    StableTable.StablePtr winner = SignalSharedCaf.shared(payload);
    ck("pos-sharedcaf-winner", winner != null && SignalSharedCaf.current() == winner
        && SignalSharedCaf.shared(new Object()) == winner);
    Path tmp = Files.createTempFile("w307", ".bin");
    try (var ch = java.nio.channels.FileChannel.open(tmp, java.nio.file.StandardOpenOption.WRITE)) {
      var out = DeviceWorker.write(DeviceWorker.Lane.OUT, ch, new byte[] {9, 8, 7, 6, 5}, 1, 3);
      ck("pos-worker-slice-write", out.written() == 3 && out.failure() == null
          && Files.size(tmp) == 3L);
    }
    boolean darwin = SignalTerminal.platform().equals("darwin64");
    ck("pos-terminal-exclusions", darwin
        ? (SignalTerminal.isTerminalExclusion(17) && SignalTerminal.isTerminalExclusion(19)
            && !SignalTerminal.isTerminalExclusion(0) && !SignalTerminal.isTerminalExclusion(32))
        : (SignalTerminal.isTerminalExclusion(19) && SignalTerminal.isTerminalExclusion(18)
            && !SignalTerminal.isTerminalExclusion(0) && !SignalTerminal.isTerminalExclusion(65)));

    // Negative: closed/invalid refusal, loud misconfiguration, narrowing.
    DeviceErrno.set(0);
    var r0 = FdRouteWait.routeOrSetErrno(0L, Map.of(0L, 1L), null);
    ck("neg-fd0-ebadf", !r0.admitted() && DeviceErrno.get() == DeviceErrno.EBADF);
    DeviceErrno.set(0);
    var rn = FdRouteWait.routeOrSetErrno(-3L, Map.of(-3L, 2L), null);
    ck("neg-negfd-ebadf", !rn.admitted() && DeviceErrno.get() == DeviceErrno.EBADF);
    DeviceErrno.set(0);
    ck("neg-poll-negfd", DevicePoll.ready(-9L, 0L, 0L, 0L) == -1L
        && DeviceErrno.get() == DeviceErrno.EBADF);
    DeviceErrno.set(0);
    ck("neg-poll-negfd-write", DevicePoll.ready(-9L, 1L, -1L, 0L) == -1L
        && DeviceErrno.get() == DeviceErrno.EBADF);
    ck("neg-bad-dup-target-loud", throwsType(
        () -> FdRouteWait.route(5L, Map.of(5L, 9L), null), IllegalArgumentException.class));
    ck("neg-dupmap-validation", throwsType(
        () -> FdRouteWait.validateDupMap(Map.of(1L, 1L)), IllegalArgumentException.class)
        && throwsType(() -> FdRouteWait.validateDupMap(Map.of(-2L, 1L)),
            IllegalArgumentException.class)
        && throwsType(() -> FdRouteWait.validateDupMap(Map.of(3L, 3L)),
            IllegalArgumentException.class));
    FdRouteWait.validateDupMap(dups);
    ck("neg-install-narrowing", throwsType(
        () -> SignalInstallOps.installNullMask(2147483648L, -5L, Addr.nullAddr()),
        IllegalStateException.class)
        && throwsType(() -> SignalInstallOps.installNullMask(2L, 2147483648L, Addr.nullAddr()),
            IllegalStateException.class)
        && throwsType(() -> SignalInstallOps.installNullMask(2L, -5L, "mask"),
            IllegalStateException.class));
    ck("neg-install-java-null-mask", throwsType(
        () -> SignalInstallOps.installNullMask(2L, -5L, null), IllegalStateException.class));
    ck("neg-drain-unbound", throwsType(() -> SignalIngressDrain.drain(1),
        IllegalStateException.class));
    var wch = java.nio.channels.FileChannel.open(tmp, java.nio.file.StandardOpenOption.WRITE);
    ck("neg-worker-refusals", throwsType(
        () -> DeviceWorker.write(null, null, new byte[1]), IllegalArgumentException.class)
        && throwsType(() -> DeviceWorker.write(DeviceWorker.Lane.OUT, null, new byte[1]),
            IllegalStateException.class)
        && throwsType(() -> DeviceWorker.write(DeviceWorker.Lane.OUT, wch,
            new byte[2], 1, 5), IllegalStateException.class));
    wch.close();
    ck("neg-sharedcaf-null", throwsType(() -> SignalSharedCaf.shared(null),
        IllegalStateException.class));
    ck("neg-siginfo-platform", throwsType(
        () -> SignalInstallOps.sizeofSiginfoTFor("Windows 11", "amd64"),
        IllegalStateException.class));

    System.out.println("failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("w307-signal-device PASS");
  }
}
