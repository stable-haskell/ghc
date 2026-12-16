// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/** W303 triad: mkdirExists errno/strerror parity + POSIX fs legs. */
public final class PosixFsW303Check {
  private PosixFsW303Check() {}

  private static int failures;

  private static void ck(String name, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + " " + detail);
    if (!ok) {
      failures++;
    }
  }

  private static Addr cstr(String value) {
    byte[] bytes = (value + "\0").getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
    return seg.addr(0);
  }

  private static Addr seg(long size) {
    return new NativeSegment(size).addr(0);
  }

  private static String text(Addr addr, long max) {
    NativeSegment seg = (NativeSegment) addr.owner;
    StringBuilder out = new StringBuilder();
    for (long i = 0; i < max; i++) {
      byte b = seg.getByte(addr.token + i);
      if (b == 0) {
        break;
      }
      out.append((char) b);
    }
    return out.toString();
  }

  private static boolean refused(Runnable row) {
    try {
      row.run();
      return false;
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    }
  }

  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile();
    Path root = Files.createTempDirectory("w303");
    String dir = root.resolve("foo").toString();
    String link = root.resolve("ln").toString();
    String file = root.resolve("foo/file.txt").toString();

    // Regression (mkdirExists): second mkdir -> -1/errno 17, strerror text.
    ck("reg-mkdir-first", PosixPathOps.mkdir(cstr(dir), 0755) == 0, "rc!=0");
    int rc = PosixPathOps.mkdir(cstr(dir), 0755);
    ck("reg-mkdir-exists-errno", rc == -1 && DeviceErrno.get() == DeviceErrno.EEXIST
        && DeviceErrno.EEXIST == 17, "rc=" + rc + " errno=" + DeviceErrno.get());
    Addr buf = seg(512);
    int src = StrerrorOps.strerror(DeviceErrno.get(), buf, 512);
    String rendered = "foo: createDirectory: already exists (" + text(buf, 512) + ")";
    ck("reg-mkdir-exists-stderr", src == 0
        && rendered.equals("foo: createDirectory: already exists (File exists)"), rendered);

    // Positive (+): symlink/readlink/cwd/stat/open-flags parity.
    ck("pos-symlink", PosixPathOps.symlink(cstr("foo"), cstr(link)) == 0, "rc!=0");
    int sl = PosixPathOps.symlink(cstr("foo"), cstr(link));
    ck("pos-symlink-exists", sl == -1 && DeviceErrno.get() == DeviceErrno.EEXIST,
        "errno=" + DeviceErrno.get());
    Addr rb = seg(1024);
    int rn = PosixReadlinkOps.readlink(cstr(link), rb, 1024);
    ck("pos-readlink", rn == 3 && text(rb, rn).equals("foo"), "n=" + rn);
    Files.writeString(Path.of(file), "hi");
    int nofollow = PosixLibcLookup.atSymlinkNofollowFor(System.getProperty("os.name", ""));
    ck("pos-fstatat-nofollow", PosixAtOps.fstatat(-100L, cstr(link), seg(144), nofollow) == 0,
        "errno=" + DeviceErrno.get());
    ck("pos-openflags-host",
        PosixOpenFlags.O_CREAT == PosixOpenFlags.constantFor(System.getProperty("os.name", ""),
            "O_CREAT")
            && PosixOpenFlags.s_isdir(0040755) && PosixOpenFlags.s_islnk(0120777),
        "O_CREAT=" + PosixOpenFlags.O_CREAT);
    ck("pos-stat-linux-devwidth", devWidth("Linux", "x86_64") == 8
        && devWidth("Linux", "aarch64") == 8 && devWidth("Mac OS X", "aarch64") == 4,
        "linux dev_t is unsigned64");
    boolean darwin = PosixOpenFlags.isDarwin(System.getProperty("os.name", ""));
    ck("pos-errno-platform", DeviceErrno.ENOTEMPTY == (darwin ? 66 : 39)
        && DeviceErrno.ELOOP == (darwin ? 62 : 40)
        && DeviceErrno.ENAMETOOLONG == (darwin ? 63 : 36)
        && DeviceErrno.ERANGE == 34 && DeviceErrno.ENOENT == 2
        && DeviceErrno.ENOTDIR == 20, "host errno table");
    Addr cwdBuf = seg(4096);
    ck("pos-cwd", PosixCwdOps.chdir(cstr(dir)) == 0
        && PosixCwdOps.getcwd(cwdBuf, 4096) != Addr.nullAddr()
        && text(cwdBuf, 4096).endsWith("/foo"), text(cwdBuf, 4096));

    // Negative (-): kernel refusals publish the pinned errno, bad spans refuse.
    int rd = PosixReadlinkOps.readlink(cstr(dir), rb, 1024);
    ck("neg-readlink-dir", rd == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
        "errno=" + DeviceErrno.get());
    int rm = PosixPathOps.rename(cstr(root.resolve("nope").toString()), cstr(dir));
    ck("neg-rename-missing", rm == -1 && DeviceErrno.get() == DeviceErrno.ENOENT,
        "errno=" + DeviceErrno.get());
    int rmd = PosixPathOps.rmdir(cstr(dir));
    ck("neg-rmdir-nonempty", rmd == -1 && DeviceErrno.get() == DeviceErrno.ENOTEMPTY,
        "errno=" + DeviceErrno.get());
    int fs = PosixAtOps.fstatat(-100L, cstr(link), seg(144), 0x7777L);
    ck("neg-fstatat-badflag", fs == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
        "errno=" + DeviceErrno.get());
    int tr = PosixFileChangeOps.truncate(cstr(file), -1L);
    ck("neg-truncate-negative", tr == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
        "errno=" + DeviceErrno.get());
    Addr od = PosixDirOps.opendir(cstr(root.resolve("nope").toString()));
    ck("neg-opendir-missing", od == Addr.nullAddr() && DeviceErrno.get() == DeviceErrno.ENOENT,
        "errno=" + DeviceErrno.get());
    ck("neg-mkdir-null-refused", refused(() -> PosixPathOps.mkdir(null, 0755)), "accepted null");
    ck("neg-readlink-ptr-refused",
        refused(() -> PosixReadlinkOps.readlink(Addr.pure(0), rb, 1024)), "accepted pure");

    PosixCwdOps.chdir(cstr(System.getProperty("user.dir")));
    System.out.println("failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("w303-posixfs PASS");
  }

  private static int devWidth(String os, String arch) {
    try {
      Object layout = PosixStatFieldsOps.layoutFor(os, arch);
      var field = layout.getClass().getDeclaredField("devWidth");
      field.setAccessible(true);
      return field.getInt(layout);
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }
}
