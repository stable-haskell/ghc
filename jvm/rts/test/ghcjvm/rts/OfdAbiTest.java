// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/**
 * Behavioral checks for {@link PosixFdOps#fcntlOfdLock} across guest
 * vocabularies: Darwin OFD (90/91/92, 24-byte flock, RD=1/UN=2/WR=3),
 * Darwin POSIX ZC15 (7/8/9), Linux OFD/POSIX (36/37/38, 5/6, explicit
 * 7; 32-byte flock, RD=0/WR=1/UN=2). Regression: the pinned Darwin
 * frontend bakes Darwin offsets/constants, so a 24-byte Darwin buffer
 * was refused/misread under the former Linux-only assumption.
 * Run: {@code timeout 120 java --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.OfdAbiTest}; exits nonzero on failure.
 */
public final class OfdAbiTest {
  private OfdAbiTest() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) FAILURES.add(name);
  }

  private static void expectRefused(String name, Runnable r) {
    try {
      r.run();
      check(name, false, "expected REFUSED, returned normally");
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().startsWith("REFUSED"),
          "wrong refusal: " + e.getMessage());
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
    }
  }

  private static NativeSegment darwinBuf(int type) { // pid@16, type@20, whence@22
    NativeSegment s = new NativeSegment(24L);
    s.setShort(20L, (short) type);
    return s;
  }

  private static NativeSegment linuxBuf(int type) { // type@0, whence@2
    NativeSegment s = new NativeSegment(32L);
    s.setShort(0L, (short) type);
    return s;
  }

  private static int lock(long fd, long cmd, NativeSegment seg) {
    return PosixFdOps.fcntlOfdLock(fd, cmd, Addr.nativeAddr(seg, 0));
  }

  private static boolean einval() {
    return DeviceErrno.get() == DeviceErrno.EINVAL;
  }

  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    Path tmp = Files.createTempFile("ofdabi", ".bin");
    List<NativeSegment> segs = new ArrayList<>();
    int fd1 = -1;
    int fd2 = -1;
    try {
      byte[] path = tmp.toString().getBytes(StandardCharsets.UTF_8);
      NativeSegment pathSeg = new NativeSegment(path.length + 1L);
      segs.add(pathSeg);
      for (int i = 0; i < path.length; i++) pathSeg.setByte(i, path[i]);
      fd1 = PosixFdOps.open(Addr.nativeAddr(pathSeg, 0), PosixFdOps.oRdwr(), 0L);
      fd2 = PosixFdOps.open(Addr.nativeAddr(pathSeg, 0), PosixFdOps.oRdwr(), 0L);
      check("open.two-fds", fd1 >= 0 && fd2 >= 0 && fd1 != fd2, fd1 + "/" + fd2);

      // Regression (+): pinned Darwin guest — 24-byte buffer, cmd 90, WR=3@20; GETLK(92).
      NativeSegment dWr = darwinBuf(3); segs.add(dWr);
      NativeSegment dQuery = darwinBuf(3); segs.add(dQuery);
      NativeSegment dRd = darwinBuf(1); segs.add(dRd);
      NativeSegment dUn = darwinBuf(2); segs.add(dUn);
      check("darwin.ofd-setlk-wr", lock(fd1, 90L, dWr) == 0, "errno=" + DeviceErrno.get());
      int rc = lock(fd2, 92L, dQuery);
      check("darwin.ofd-getlk-wr", rc == 0 && dQuery.getShort(20L) == 3 && dQuery.getInt(16L) == 0,
          "rc=" + rc + " type=" + dQuery.getShort(20L) + " pid=" + dQuery.getInt(16L));
      rc = lock(fd2, 90L, dRd);
      check("darwin.setlk-conflict-eagain", rc == -1 && DeviceErrno.get() == DeviceErrno.EAGAIN,
          "rc=" + rc + " errno=" + DeviceErrno.get());

      // (+): ZC15 Darwin POSIX — unlock, SETLK(8) RD, GETLK(7) sees RD=1@20 pid0@16.
      NativeSegment dPosixQ = darwinBuf(3); segs.add(dPosixQ);
      NativeSegment dFree = darwinBuf(3); segs.add(dFree);
      check("darwin.unlock", lock(fd1, 90L, dUn) == 0, "errno=" + DeviceErrno.get());
      check("zc15.darwin-setlk-rd", lock(fd2, 8L, dRd) == 0, "errno=" + DeviceErrno.get());
      rc = lock(fd1, 7L, dPosixQ);
      check("zc15.darwin-getlk-rd", rc == 0 && dPosixQ.getShort(20L) == 1 && dPosixQ.getInt(16L) == 0,
          "rc=" + rc + " type=" + dPosixQ.getShort(20L));
      check("zc15.darwin-unlock", lock(fd2, 8L, dUn) == 0, "errno=" + DeviceErrno.get());
      rc = PosixFdOps.fcntlOfdLock(fd1, 7L, Addr.nativeAddr(dFree, 0), true);
      check("darwin.explicit-getlk-free", rc == 0 && dFree.getShort(20L) == 2,
          "rc=" + rc + " type=" + dFree.getShort(20L));

      // (+): Linux preserved — 32-byte buffer, cmd 37 WR=1@0, GETLK(36) pid@24=0.
      NativeSegment lWr = linuxBuf(1); segs.add(lWr);
      NativeSegment lQuery = linuxBuf(1); segs.add(lQuery);
      NativeSegment lUn = linuxBuf(2); segs.add(lUn);
      check("linux.ofd-setlk-wr", lock(fd1, 37L, lWr) == 0, "errno=" + DeviceErrno.get());
      rc = lock(fd2, 36L, lQuery);
      check("linux.ofd-getlk-wr", rc == 0 && lQuery.getShort(0L) == 1 && lQuery.getInt(24L) == 0,
          "rc=" + rc + " type=" + lQuery.getShort(0L) + " pid=" + lQuery.getInt(24L));
      check("linux.unlock", lock(fd1, 37L, lUn) == 0, "errno=" + DeviceErrno.get());
      rc = PosixFdOps.fcntlOfdLock(fd1, 7L, Addr.nativeAddr(lWr, 0), false);
      check("linux.explicit-setlkw7", rc == 0, "rc=" + rc + " errno=" + DeviceErrno.get());
      check("linux.explicit-unlock", lock(fd1, 37L, lUn) == 0, "errno=" + DeviceErrno.get());

      // (-): unknown cmd, wrong-vocabulary type, bad whence — EINVAL, no hold taken.
      NativeSegment dBad = darwinBuf(3); segs.add(dBad);
      NativeSegment dLinuxType = darwinBuf(0); segs.add(dLinuxType); // Linux RD=0 invalid on Darwin
      NativeSegment dWhence = darwinBuf(3); segs.add(dWhence);
      dWhence.setShort(22L, (short) 1);
      rc = lock(fd1, 999L, dBad);
      check("neg.unknown-cmd", rc == -1 && einval(), "rc=" + rc + " errno=" + DeviceErrno.get());
      rc = lock(fd1, 90L, dLinuxType);
      check("neg.darwin-type0", rc == -1 && einval(), "rc=" + rc + " errno=" + DeviceErrno.get());
      rc = lock(fd1, 90L, dWhence);
      check("neg.darwin-whence", rc == -1 && einval(), "rc=" + rc + " errno=" + DeviceErrno.get());

      // (-): undersized / misaligned / read-only-output buffers refuse loudly.
      NativeSegment tiny = new NativeSegment(23L); segs.add(tiny);
      tiny.setShort(20L, (short) 3);
      final var liveFd = fd1;
      expectRefused("neg.darwin-undersized", () -> lock(liveFd, 90L, tiny));
      NativeSegment wide = new NativeSegment(32L); segs.add(wide);
      expectRefused("neg.misaligned-base",
          () -> PosixFdOps.fcntlOfdLock(liveFd, 90L, Addr.nativeAddr(wide, 1L)));
      NativeSegment ro = NativeSegment.readOnlyBytes(new byte[24]);
      expectRefused("neg.readonly-getlk-output", () -> lock(liveFd, 92L, ro));
    } finally {
      if (fd1 >= 0) PosixFdOps.close(fd1);
      if (fd2 >= 0) PosixFdOps.close(fd2);
      for (NativeSegment s : segs) s.close();
      Files.deleteIfExists(tmp);
    }
    System.out.println("OfdAbiTest: " + (FAILURES.isEmpty() ? "PASS" : "FAIL " + FAILURES));
    if (!FAILURES.isEmpty()) System.exit(1);
  }
}
