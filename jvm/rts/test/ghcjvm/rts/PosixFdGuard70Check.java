// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
/**
 * Native-profile guard for the PosixFdOps lazy families (pipe, path ops,
 * dlopen), PosixIdentityOps, and PosixSpawnOps pipe creation (issues 2-4,
 * profile69): a VM native-access grant alone must not bind or execute
 * them in a pure run. Fresh VM required. Writes only inside a temp dir.
 * Run: timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.PosixFdGuard70Check
 */
public final class PosixFdGuard70Check {
  private PosixFdGuard70Check() {}
  private static final List<NativeSegment> SEGS = new ArrayList<>();
  private static NativeSegment seg(long bytes) {
    NativeSegment s = new NativeSegment(bytes);
    SEGS.add(s);
    return s;
  }
  private static Addr cstr(String text) {
    byte[] b = text.getBytes(StandardCharsets.UTF_8);
    NativeSegment s = seg(b.length + 1L);
    for (int i = 0; i < b.length; i++) {
      s.setByte(i, b[i]);
    }
    return Addr.nativeAddr(s, 0L);
  }
  private static Addr cArray(String... items) {
    NativeSegment arr = seg((items.length + 1L) * 8L);
    Addr base = Addr.nativeAddr(arr, 0L);
    for (int i = 0; i < items.length; i++) {
      NativePointerStoreOps.writeAddrOff(base, i, cstr(items[i]));
    }
    return base;
  }
  private static void refuse(String what, Runnable op) {
    DeviceErrno.set(12345);
    try {
      op.run();
    } catch (IllegalStateException e) {
      if (e.getMessage() != null && e.getMessage().contains("native profile")
          && DeviceErrno.get() == 12345) {
        return;
      }
      throw new AssertionError(what + ": wrong refusal: " + e.getMessage()
          + " errno=" + DeviceErrno.get());
    }
    throw new AssertionError(what + ": native operation available in pure profile");
  }
  private static void check(String what, boolean ok) {
    if (!ok) {
      throw new AssertionError(what);
    }
  }

  public static void main(String[] args) throws Exception {
    if (PosixFdOps.isNativeProfile()) {
      throw new AssertionError("requires fresh VM");
    }
    Path root = Files.createTempDirectory("fdguard70-");
    try {
      Path file = Files.writeString(root.resolve("f"), "x");
      String path = file.toString();
      NativeSegment pipeSeg = seg(8L);
      Addr pipeAddr = Addr.nativeAddr(pipeSeg, 0L);
      NativeSegment statSeg = seg(4096L);
      Addr statAddr = Addr.nativeAddr(statSeg, 0L);
      NativeSegment slot = seg(4L);
      slot.setInt(0L, -999);
      NativeSegment failed = seg(8L);
      // Regression: every family refused in pure, errno untouched.
      refuse("pipe2", () -> PosixFdOps.pipe2(pipeAddr, 0L));
      refuse("lstat", () -> PosixFdOps.lstat(cstr(path), statAddr));
      refuse("umask", () -> PosixFdOps.umask(0022L));
      refuse("dlopen", () -> PosixFdOps.dlopen(cstr(path), 0L));
      refuse("getuid", () -> PosixIdentityOps.getuid());
      refuse("getpgrp", () -> PosixIdentityOps.getpgrp());
      refuse("spawn-pipe", () -> PosixSpawnOps.runInteractiveProcess(
          cArray("/bin/sh", "-c", "exit 0"), Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L,
          Addr.nativeAddr(slot, 0L), Addr.nativeAddr(slot, 0L), Addr.nativeAddr(slot, 0L),
          Addr.nullAddr(), Addr.nullAddr(), 0L, Addr.nativeAddr(failed, 0L)));
      check("spawn-pipe slot untouched", slot.getInt(0L) == -999);
      if (PosixFdOps.isNativeProfile()) {
        throw new AssertionError("guest selected profile");
      }
      // Negative contract preserved in pure: bad pipe flags answer -1/EINVAL.
      DeviceErrno.set(0);
      check("pipe2 bad flags", PosixFdOps.pipe2(pipeAddr, 1L << 20) == -1
          && DeviceErrno.get() == DeviceErrno.EINVAL);
      check("checkedId sentinel", PosixIdentityOps.checkedId(-1) == 4294967295L);

      PosixFdOps.selectNativeProfile();
      PosixTermOps.selectNativeProfile();
      SignalTerminal.selectNativeProfile();
      // Positive: same legs now bind and execute; errno preserved on success.
      DeviceErrno.set(77);
      check("pipe2 ok", PosixFdOps.pipe2(pipeAddr, PosixFdOps.oCloexec()) == 0);
      check("pipe2 errno preserved", DeviceErrno.get() == 77);
      int rfd = pipeSeg.getInt(0L);
      int wfd = pipeSeg.getInt(4L);
      check("pipe2 fds", rfd >= 0 && wfd >= 0 && rfd != wfd);
      check("close read", PosixFdOps.close(rfd) == 0);
      check("close write", PosixFdOps.close(wfd) == 0);
      DeviceErrno.set(77);
      check("lstat ok", PosixFdOps.lstat(cstr(path), statAddr) == 0
          && DeviceErrno.get() == 77);
      int old = PosixFdOps.umask(0022L);
      check("umask restore", PosixFdOps.umask(old) == 0022);
      DeviceErrno.set(77);
      check("getuid ok", PosixIdentityOps.getuid() >= 0 && DeviceErrno.get() == 77);
      check("getpgrp ok", PosixIdentityOps.getpgrp() > 0);
      check("identity allBound", PosixIdentityOps.allBound());
      // Positive native spawn through pipes (the issue-2 shape).
      NativeSegment inS = seg(4L);
      NativeSegment outS = seg(4L);
      NativeSegment errS = seg(4L);
      NativeSegment fdS = seg(8L);
      int handle = PosixSpawnOps.runInteractiveProcess(
          cArray("/bin/sh", "-c", "exit 0"), Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L,
          Addr.nativeAddr(inS, 0L), Addr.nativeAddr(outS, 0L), Addr.nativeAddr(errS, 0L),
          Addr.nullAddr(), Addr.nullAddr(), 0L, Addr.nativeAddr(fdS, 0L));
      check("spawn handle errno=" + DeviceErrno.get(), handle > 0);
      check("spawn parent ends", PosixFdOps.close(inS.getInt(0L)) == 0
          && PosixFdOps.close(outS.getInt(0L)) == 0
          && PosixFdOps.close(errS.getInt(0L)) == 0);
      check("spawn exit 0", DirectoryAndProcessOps.waitForProcess(handle) == 0);
      check("dlopen missing is -1-style 0", PosixFdOps.dlopen(cstr(path), 0L) == 0L);
    } finally {
      for (NativeSegment s : SEGS) {
        s.close();
      }
      try (var walk = Files.walk(root)) {
        walk.sorted((a, b) -> b.compareTo(a)).forEach(p -> {
          try {
            Files.deleteIfExists(p);
          } catch (Exception ignored) {
            // Best-effort cleanup of own temp tree only.
          }
        });
      }
    }
    System.out.println("PosixFdGuard70Check: ok");
  }
}
