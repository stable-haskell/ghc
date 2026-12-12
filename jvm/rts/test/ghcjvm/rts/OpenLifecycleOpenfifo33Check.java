// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.lang.foreign.MemorySegment;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
/**
 * Behavioral triad for the {@link PosixFdOps#open}/{@link PosixFdOps#close} lifecycle split
 * (slot openfifo33): the blocking {@code open(2)} downcall runs WITHOUT the lifecycle lock,
 * while the mirror commit and the whole of {@code close} keep it. Public lane APIs plus the
 * package's established table probes only; no process creation, no network. Regression: a
 * FIFO reader blocks in {@code open(2)} with no writer while a probe thread's ordinary
 * open+close (both lifecycle commits) must still complete. Positive: regular open records a
 * live incarnation/description and preserves errno; close records closed with a bumped
 * incarnation; a recycled number reopens strictly newer. Negative: missing path is
 * {@code -1}/{@code ENOENT}, malformed lanes refuse pre-syscall, failed close records nothing.
 * Run: {@code timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes>
 * ghcjvm.rts.OpenLifecycleOpenfifo33Check}; nonzero on failure.
 */
public final class OpenLifecycleOpenfifo33Check {
  private OpenLifecycleOpenfifo33Check() {}
  private static final int ENOENT = 2; // Linux and Darwin
  private static final List<String> FAILURES = new ArrayList<>();
  private static final List<NativeSegment> SEGS = new CopyOnWriteArrayList<>();
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) FAILURES.add(name); }
  private static Addr addrOf(String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(b.length);
    seg.segment().copyFrom(MemorySegment.ofArray(b)); SEGS.add(seg);
    return Addr.nativeAddr(seg, 0L); }
  private static void expectRefused(String name, Runnable r) {
    try { r.run(); check(name, false, "expected REFUSED, returned normally"); }
    catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().startsWith("REFUSED"), "wrong refusal: " + e.getMessage()); }
    catch (Throwable t) { check(name, false, "wrong throwable: " + t); } }
  private static Thread daemon(String name, Runnable r) {
    Thread t = new Thread(r, name); t.setDaemon(true); t.start(); return t; }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    Path dir = Files.createTempDirectory(Path.of("").toAbsolutePath(), "openfifo33-");
    int fifoFd = -1;
    try {
      Path real = dir.resolve("real.txt"); Files.writeString(real, "x");
      String realStr = real.toString();
      String fifoStr = dir.resolve("fifo").toString();
      check("setup.mkfifo", PosixFdOps.mkfifo(addrOf(fifoStr + "\0"), 0644L) == 0, "errno=" + DeviceErrno.get());
      // (+) regular open: live incarnation + description, errno preserved.
      DeviceErrno.set(DeviceErrno.EBADF);
      int fd = PosixFdOps.open(addrOf(realStr + "\0"), 0L /* O_RDONLY */, 0L);
      check("pos.open-fd", fd >= 0, "fd=" + fd + " errno=" + DeviceErrno.get());
      check("pos.open-preserves-errno", DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
      long incOpen = PosixFdTable.incarnationOf(fd);
      check("pos.open-recorded", incOpen >= 0 && PosixFdTable.describeForTest(fd) >= 0 && !PosixFdTable.isKnownClosed(fd),
          "inc=" + incOpen + " desc=" + PosixFdTable.describeForTest(fd));
      // (+) close: recorded closed, incarnation strictly bumps; recycle reopens newer.
      check("pos.close", PosixFdOps.close(fd) == 0, "close failed");
      long incClosed = PosixFdTable.incarnationOf(fd);
      check("pos.close-recorded", PosixFdTable.isKnownClosed(fd) && incClosed > incOpen,
          "incClosed=" + incClosed + " incOpen=" + incOpen);
      int fd2 = PosixFdOps.open(addrOf(realStr + "\0"), 0L, 0L);
      check("pos.reopen-recorded", fd2 >= 0 && !PosixFdTable.isKnownClosed(fd2)
          && (fd2 != fd || PosixFdTable.incarnationOf(fd2) > incClosed),
          "fd2=" + fd2 + " inc=" + PosixFdTable.incarnationOf(fd2));
      if (fd2 >= 0) PosixFdOps.close(fd2);
      // (-) missing path: -1/ENOENT. Malformed lanes refuse before any syscall.
      int miss = PosixFdOps.open(addrOf(dir.resolve("missing.txt") + "\0"), 0L, 0L);
      check("neg.missing", miss == -1 && DeviceErrno.get() == ENOENT, "rc=" + miss + " errno=" + DeviceErrno.get());
      Addr good = addrOf(realStr + "\0");
      expectRefused("neg.null-path", () -> PosixFdOps.open(null, 0L, 0L));
      expectRefused("neg.pure-path", () -> PosixFdOps.open(Addr.pure(0L), 0L, 0L));
      expectRefused("neg.flags-lane", () -> PosixFdOps.open(good, 1L << 32, 0L));
      NativeSegment shut = new NativeSegment(4);
      Addr shutAddr = Addr.nativeAddr(shut, 0L); shut.close();
      expectRefused("neg.closed-owner", () -> PosixFdOps.open(shutAddr, 0L, 0L));
      // (-) failed close records nothing: incarnation stays unknown.
      int badClose = PosixFdOps.close(424242L);
      check("neg.close-unknown", badClose == -1 && DeviceErrno.get() == DeviceErrno.EBADF
          && PosixFdTable.incarnationOf(424242) == -1L,
          "rc=" + badClose + " errno=" + DeviceErrno.get() + " inc=" + PosixFdTable.incarnationOf(424242));
      // Regression: FIFO reader blocks in open(2) with no writer; the probe thread's
      // lifecycle commits must not stall behind it (old code: lock held over the syscall).
      CountDownLatch entered = new CountDownLatch(1);
      AtomicInteger readerRc = new AtomicInteger(-777);
      AtomicReference<Throwable> readerErr = new AtomicReference<>();
      Thread reader = daemon("openfifo33-reader", () -> {
        try { entered.countDown(); readerRc.set(PosixFdOps.open(addrOf(fifoStr + "\0"), 0L, 0L)); }
        catch (Throwable t) { readerErr.set(t); } });
      entered.await(); Thread.sleep(300L); // reader now blocked inside the syscall
      AtomicInteger probeRc = new AtomicInteger(-777);
      Thread probe = daemon("openfifo33-probe", () -> {
        try { int p = PosixFdOps.open(addrOf(realStr + "\0"), 0L, 0L); probeRc.set(p);
          if (p >= 0) PosixFdOps.close(p); }
        catch (Throwable t) { probeRc.set(-888); } });
      probe.join(4000L);
      check("reg.lifecycle-progress-during-blocked-open", !probe.isAlive() && probeRc.get() >= 0 && reader.isAlive(),
          "probeAlive=" + probe.isAlive() + " probeRc=" + probeRc.get() + " readerAlive=" + reader.isAlive());
      // Rendezvous: the writer arrival releases the reader; both fds commit and close clean.
      AtomicInteger writerRc = new AtomicInteger(-777);
      Thread writer = daemon("openfifo33-writer", () -> {
        try { int w = PosixFdOps.open(addrOf(fifoStr + "\0"), 1L /* O_WRONLY */, 0L); writerRc.set(w);
          if (w >= 0) PosixFdOps.close(w); }
        catch (Throwable t) { writerRc.set(-888); } });
      reader.join(4000L); writer.join(4000L);
      fifoFd = readerRc.get();
      check("reg.fifo-open-delivers", !reader.isAlive() && readerErr.get() == null && fifoFd >= 0
          && writerRc.get() >= 0 && !writer.isAlive(),
          "readerAlive=" + reader.isAlive() + " err=" + readerErr.get() + " fifoFd=" + fifoFd + " writerRc=" + writerRc.get());
      if (fifoFd >= 0) {
        check("reg.fifo-commit-recorded", !PosixFdTable.isKnownClosed(fifoFd)
            && PosixFdTable.describeForTest(fifoFd) >= 0 && PosixFdTable.incarnationOf(fifoFd) >= 0, "fd=" + fifoFd);
        check("reg.fifo-close", PosixFdOps.close(fifoFd) == 0, "close failed");
        fifoFd = -1;
        check("reg.fifo-close-recorded", PosixFdTable.isKnownClosed(readerRc.get()), "table missed fifo close"); }
    } finally {
      if (fifoFd >= 0) PosixFdOps.close(fifoFd);
      for (NativeSegment s : SEGS) { try { s.close(); } catch (Throwable ignored) { /* cleanup only */ } }
      try (var stream = Files.list(dir)) {
        stream.forEach(p -> { try { Files.deleteIfExists(p); } catch (Exception e) { /* cleanup only */ } }); }
      Files.deleteIfExists(dir);
    }
    System.out.println("OpenLifecycleOpenfifo33Check: " + (FAILURES.isEmpty() ? "PASS" : "FAIL " + FAILURES));
    System.exit(FAILURES.isEmpty() ? 0 : 1);
  }
}
