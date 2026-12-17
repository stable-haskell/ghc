// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;

/**
 * W308 triad check: sigset signo narrowing, shm portable names, and
 * neighboring killpg/getgroups guards.
 *
 * <p>Regression legs: a signo lane outside signed int32 was narrowed
 * with a bare {@code (int)} cast in {@code sigdelset}/{@code
 * sigismember}, so {@code 2^32+2} silently operated on SIGINT; and
 * {@code PosixShmOps.isPortableName} compared signed Java bytes
 * against {@code 0x20}, misclassifying every byte {@code >= 0x80}
 * (e.g. UTF-8 lead bytes) as a control byte.
 */
public final class PosixSigShmW308Check {
  private PosixSigShmW308Check() {}

  private static int failures;

  private static void ck(String name, boolean ok) {
    System.out.println((ok ? "PASS " : "FAIL ") + name);
    if (!ok) {
      failures++;
    }
  }

  private static boolean refuses(Runnable r) {
    try {
      r.run();
      return false;
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().contains("REFUSED:");
    }
  }

  private static Addr cstr(String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(b.length + 1L);
    MemorySegment m = seg.segment();
    for (int i = 0; i < b.length; i++) {
      m.set(ValueLayout.JAVA_BYTE, (long) i, b[i]);
    }
    m.set(ValueLayout.JAVA_BYTE, (long) b.length, (byte) 0);
    return seg.addr(0L);
  }

  public static void main(String[] args) {
    NativeBootstrap.selectNativeCritical();
    NativeBootstrap.selectNativeAuxiliary();
    PosixSigsetOps.selectNativeProfile();

    // Positive: fill/del/member round-trip through libc.
    try (NativeSegment set = new NativeSegment(PosixSigsetOps.sigsetBytes())) {
      Addr a = set.addr(0L);
      ck("pos-sigfillset", PosixSigsetOps.sigfillset(a) == 0);
      ck("pos-sigismember-filled", PosixSigsetOps.sigismember(a, 2L) == 1);
      ck("pos-sigdelset", PosixSigsetOps.sigdelset(a, 2L) == 0
          && PosixSigsetOps.sigismember(a, 2L) == 0);

      // Regression: 2^32+2 must refuse before any downcall, leaving
      // the set (SIGINT still present after a refill) and errno intact.
      PosixSigsetOps.sigfillset(a);
      DeviceErrno.set(37);
      long trunc = (1L << 32) + 2L;
      ck("reg-sigdelset-trunc-refused", refuses(() -> PosixSigsetOps.sigdelset(a, trunc)));
      ck("reg-sigdelset-trunc-errno-kept", DeviceErrno.get() == 37);
      ck("reg-sigdelset-trunc-set-kept", PosixSigsetOps.sigismember(a, 2L) == 1);
      ck("reg-sigismember-trunc-refused", refuses(() -> PosixSigsetOps.sigismember(a, trunc)));
      ck("neg-sigdelset-neg-overflow", refuses(() -> PosixSigsetOps.sigdelset(a, -(1L << 32) + 2L)));
      ck("neg-sigismember-huge", refuses(() -> PosixSigsetOps.sigismember(a, Long.MAX_VALUE)));
      // Invalid signo (0 or the nsig bound): refused before any
      // downcall on every profile (Darwin libc silently reads bit 0
      // for signo 0 and alias bit 31 for signo 32, so libc cannot be
      // the gate here).
      ck("neg-sigismember-zero", refuses(() -> PosixSigsetOps.sigismember(a, 0L)));
      ck("neg-sigdelset-bound",
          refuses(() -> PosixSigsetOps.sigdelset(a, (long) SignalHandlerStore.nsig())));
    }

    // Shm portable-name predicate (+ regression for high bytes).
    byte[] high = {'/', (byte) 0xC3, (byte) 0xA9};
    MemorySegment highSeg = MemorySegment.ofBuffer(ByteBuffer.wrap(high));
    ck("reg-portable-highbyte", PosixShmOps.isPortableName(highSeg, 0L, 3L));
    ck("pos-portable-plain", PosixShmOps.isPortableName(
        MemorySegment.ofBuffer(ByteBuffer.wrap("/abc".getBytes(StandardCharsets.UTF_8))), 0L, 4L));
    ck("neg-portable-slash", !PosixShmOps.isPortableName(
        MemorySegment.ofBuffer(ByteBuffer.wrap("/a/b".getBytes(StandardCharsets.UTF_8))), 0L, 4L));
    ck("neg-portable-control", !PosixShmOps.isPortableName(
        MemorySegment.ofBuffer(ByteBuffer.wrap("/a\tb".getBytes(StandardCharsets.UTF_8))), 0L, 4L));
    ck("neg-portable-dotdot", !PosixShmOps.isPortableName(
        MemorySegment.ofBuffer(ByteBuffer.wrap("/..".getBytes(StandardCharsets.UTF_8))), 0L, 3L));
    ck("neg-portable-noslash", !PosixShmOps.isPortableName(
        MemorySegment.ofBuffer(ByteBuffer.wrap("abc".getBytes(StandardCharsets.UTF_8))), 0L, 3L));

    // Shm end-to-end: malformed name refuses EINVAL pre-downcall; a
    // high-byte portable name opens, closes, and unlinks cleanly.
    DeviceErrno.set(0);
    ck("pos-shm-unlink-malformed", PosixShmOps.shm_unlink(cstr("noSlashW308")) == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL);
    String hiName = "/" + new String(high, 1, 2, StandardCharsets.UTF_8) + "w308";
    int fd = PosixShmOps.shm_open(cstr(hiName), PosixFdOps.oCreat(), 0600L);
    ck("pos-shm-open-highbyte", fd >= 0);
    if (fd >= 0) {
      PosixFdOps.close(fd);
      ck("pos-shm-unlink-highbyte", PosixShmOps.shm_unlink(cstr(hiName)) == 0);
    }
    ck("neg-shm-mode-range", refuses(() -> PosixShmOps.shm_open(cstr("/w308x"), 0, 65536L)));

    // Neighboring guards: killpg narrowing, getgroups spans, ticker.
    ck("pos-killpg-self-probe", PosixSignalSendOps.killpg(0L, 0L) == 0);
    ck("neg-killpg-pgid-overflow", refuses(() -> PosixSignalSendOps.killpg(1L << 40, 0L)));
    ck("neg-raise-sig-overflow", refuses(() -> PosixSignalSendOps.raise(1L << 32)));
    ck("pos-getgroups-sizing", PosixGroupsOps.getgroups(0, Addr.nullAddr()) >= 0);
    ck("neg-getgroups-negative", refuses(() -> PosixGroupsOps.getgroups(-1, Addr.nullAddr())));
    try (NativeSegment tiny = new NativeSegment(4)) {
      ck("neg-getgroups-short-span",
          refuses(() -> PosixGroupsOps.getgroups(4, tiny.addr(0L))));
    }
    DeviceErrno.set(41);
    long before = PosixTickerOps.timerDisabledCountForTest();
    ck("pos-ticker-signal", PosixTickerOps.rtsTimerSignal() == 14 && DeviceErrno.get() == 41);
    PosixTickerOps.stopTimer();
    ck("pos-ticker-stop", PosixTickerOps.timerDisabledCountForTest() == before + 1
        && DeviceErrno.get() == 41);

    System.out.println(failures == 0 ? "W308-OK" : "W308-FAILURES=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
