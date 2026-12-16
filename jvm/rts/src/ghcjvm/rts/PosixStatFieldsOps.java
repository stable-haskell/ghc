// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@code struct stat} device/inode readers for the Goal 0024 stat lane:
 * {@code __hscore_st_dev} / {@code __hscore_st_ino} (HsBase.h:325-326).
 *
 * <p>Pinned layouts (64-bit LP64 only; offsets/widths read from the
 * system headers):
 *
 * <pre>
 *   Darwin (aarch64+x86_64, Apple SDK 15.4 sys/stat.h
 *   SHA-256 31c8f252b05785343ca577c007657c0fbab45a182b60fc5b73994c621dc318d4,
 *   sys/_types.h: dev_t=__int32_t, ino_t=__darwin_ino64_t under
 *   __DARWIN_64_BIT_INO_T=1): stat 144 bytes, st_dev@0 (signed
 *   int32), st_ino@8 (raw word64). Offsetof probe: sizeof=144
 *   dev=0/4 ino=8/8 mode=4/2 size=96.
 *   Linux x86_64 (glibc bits/struct_stat.h __x86_64__ branch,
 *   glibc-2.42-47-dev x86 header SHA-256
 *   c2fc9fb4ff5a18c254ab08219b019aff42190b0136e2ea626b4b3c6af8275c77):
 *   stat 144 bytes, st_dev@0 (__dev_t u64), st_ino@8 (raw word64).
 *   Linux aarch64 (glibc generic bits/struct_stat.h,
 *   glibc-2.42-47-dev generic header SHA-256
 *   912cbda8fff29617d7b8e559747f7fa2fd6fd70d35d80962529f1de4a578a9e1):
 *   stat 128 bytes, st_dev@0 (__dev_t u64), st_ino@8
 *   (raw word64).
 * </pre>
 *
 * <p>Linux rows are test branches selecting pinned layouts for the
 * direct-check suite; they are not a native-qualification claim (which
 * requires a Linux run, not supplied here). No cross-profile ABI
 * parity is claimed.
 *
 * <p>Haskell-side contract (HsBase.h:324-325 in the pinned store:
 * {@code __hscore_st_dev} returns {@code dev_t}, {@code
 * __hscore_st_ino} returns {@code ino_t}): {@code st_dev} is observed
 * as a SIGNED 32-bit word, sign-extended to a long — exact on Darwin
 * where {@code dev_t} is {@code __int32_t} — and {@code st_ino} is
 * observed as the raw 64-bit word. Linux {@code dev_t} is unsigned64,
 * so the signed-32 contract does NOT extend there: {@link #statDevice}
 * refuses loudly off Darwin until a per-profile wrapper width is
 * bound. {@link #statInode} is raw word64 on all pinned profiles.
 * Layout selection follows {@code os.name}/{@code os.arch} per call;
 * unknown platforms refuse loudly.
 *
 * <p>Both helpers are plain owner/span-checked loads through the
 * existing {@link Addr}/{@link NativeSegment} APIs. They need no libc
 * binding, no profile selection, and no native transition; they never
 * touch the {@link DeviceErrno} cell. The full-struct span is reused
 * from {@link PosixTermOps#statStructSize} (same package); the whole
 * span must lie in-span, must not intersect a registered lifted cell
 * (whose bytes are non-authoritative), and read-only storage stays
 * legal (pure reads). A Java {@code null} or any non-native {@link
 * Addr} (including {@code Addr.nullAddr()}) is refused: there is no
 * C-NULL punning on this seam.
 *
 * <p>Only the two facade methods are public, for the emitter's {@code
 * invokestatic} call sites; layouts and provenance stay
 * package-private (guest bytecode must not reach them).
 */
public final class PosixStatFieldsOps {
  private PosixStatFieldsOps() {}

  /** One platform's pinned stat field layout (all offsets in bytes). */
  private static final class Layout {
    final String name;
    final int devOff;
    final int devWidth;
    final int inoOff;
    final int inoWidth;

    Layout(String name, int devOff, int devWidth, int inoOff, int inoWidth) {
      this.name = name;
      this.devOff = devOff;
      this.devWidth = devWidth;
      this.inoOff = inoOff;
      this.inoWidth = inoWidth;
    }
  }

  private static final Layout DARWIN = new Layout("darwin64", 0, 4, 8, 8);

  // Linux dev_t is unsigned64 (class doc above): width 8, unlike Darwin's
  // signed-32 dev_t (width 4). The signed-32 statDevice contract still
  // refuses off Darwin; this width is the pinned layout metadata.
  private static final Layout LINUX_X86_64 = new Layout("linux-x86_64", 0, 8, 8, 8);

  private static final Layout LINUX_AARCH64 = new Layout("linux-aarch64", 0, 8, 8, 8);

  /**
   * The pinned layout for this JVM. Refuses loudly on anything but a
   * known 64-bit Darwin/Linux platform. Package-private: the same-package
   * check reads the pinned values; production callers go through the
   * public facade.
   */
  static Layout layout() {
    return layoutFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * The pinned layout for an explicit {@code os.name}/{@code os.arch}
   * probe (hermetic seam for unit checks). OS detection mirrors {@link
   * PosixOpenFlags#isDarwin}/{@link PosixOpenFlags#isLinux} (case-insensitive
   * contains, covering {@code Darwin}/{@code macOS} spellings some JVMs
   * report), and Linux accepts both {@code aarch64} and {@code arm64}
   * arch spellings like the Darwin branch.
   */
  static Layout layoutFor(String os, String arch) {
    String lower = os.toLowerCase(java.util.Locale.ROOT);
    if (lower.contains("mac") || lower.contains("darwin")) {
      if (arch.equals("aarch64")
          || arch.equals("arm64")
          || arch.equals("x86_64")
          || arch.equals("amd64")) {
        return DARWIN;
      }
      throw new IllegalStateException(
          "REFUSED: PosixStatFieldsOps has no pinned Darwin layout for os.arch="
              + arch
              + " (supported LP64: aarch64/arm64, x86_64/amd64)");
    }
    if (lower.contains("linux") && (arch.equals("amd64") || arch.equals("x86_64"))) {
      return LINUX_X86_64;
    }
    if (lower.contains("linux") && (arch.equals("aarch64") || arch.equals("arm64"))) {
      return LINUX_AARCH64;
    }
    throw new IllegalStateException(
        "REFUSED: PosixStatFieldsOps has no pinned layout for os.name="
            + os
            + " os.arch="
            + arch);
  }

  static String layoutName() {
    return layout().name;
  }

  /** Hermetic layout-name seam for {@link #layoutFor} probes. */
  static String layoutNameFor(String os, String arch) {
    return layoutFor(os, arch).name;
  }

  static int stDevOff() {
    return layout().devOff;
  }

  static int stDevWidth() {
    return layout().devWidth;
  }

  static int stInoOff() {
    return layout().inoOff;
  }

  static int stInoWidth() {
    return layout().inoWidth;
  }

  /**
   * {@code __hscore_st_dev}: the {@code st_dev} field of the struct stat
   * at {@code stat} as a signed 32-bit word, sign-extended to a long.
   * Darwin64-only (there {@code dev_t} is {@code __int32_t}); refuses
   * loudly elsewhere because Linux {@code dev_t} is unsigned64 and no
   * per-profile wrapper width is bound. Reads memory only; errno is
   * never touched.
   */
  public static long statDevice(Addr stat) {
    Layout layout = layout();
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
    // PosixFdOps}): identity against the pinned Darwin instance instead
    // of a per-call name scan. Equivalent: DARWIN is the only layout
    // whose name starts with "darwin", and layout() returns the canonical
    // instances above.
    if (layout != DARWIN) {
      throw new IllegalStateException(
          "REFUSED: statDevice signed-32 contract is Darwin64-only, have layout "
              + layout.name
              + " (Linux dev_t is unsigned64; no wrapper width bound)");
    }
    NativeSegment seg = segOf(stat, "statDevice");
    long base = stat.token;
    long size = PosixTermOps.statStructSize();
    requireSpan(seg, base, size, "statDevice stat");
    stat.refuseIfLiftedIntersect("statDevice stat", base, size);
    return seg.getInt(add(base, layout.devOff));
  }

  /**
   * {@code __hscore_st_ino}: the {@code st_ino} field of the struct stat
   * at {@code stat} as the raw 64-bit word (HsBase.h:324-325 wrapper
   * type, {@code ino_t}). Reads memory only; errno is never touched.
   */
  public static long statInode(Addr stat) {
    Layout layout = layout();
    NativeSegment seg = segOf(stat, "statInode");
    long base = stat.token;
    long size = PosixTermOps.statStructSize();
    requireSpan(seg, base, size, "statInode stat");
    stat.refuseIfLiftedIntersect("statInode stat", base, size);
    return seg.getLong(add(base, layout.inoOff));
  }

  /**
   * POSIX file-type bits shared by Darwin ({@code sys/stat.h}) and Linux ({@code
   * stat.h}): {@code S_IFMT=0170000} masks the type; {@code S_IFSOCK=0140000}, {@code
   * S_IFREG=0100000}, {@code S_IFBLK=0060000}, {@code S_IFDIR=0040000}, {@code
   * S_IFCHR=0020000}, {@code S_IFIFO=0010000} select it. Permission bits never affect the
   * tests. Pure bit tests; errno is never touched.
   */
  private static final long S_IFMT = 0170000L;

  /** {@code S_ISDIR}: 1 when {@code (mode & S_IFMT) == S_IFDIR}, else 0. */
  public static int sIsDir(long mode) {
    return (mode & S_IFMT) == 0040000L ? 1 : 0;
  }

  /** {@code S_ISREG}: 1 when {@code (mode & S_IFMT) == S_IFREG}, else 0. */
  public static int sIsReg(long mode) {
    return (mode & S_IFMT) == 0100000L ? 1 : 0;
  }

  /** {@code S_ISCHR}: 1 when {@code (mode & S_IFMT) == S_IFCHR}, else 0. */
  public static int sIsChr(long mode) {
    return (mode & S_IFMT) == 0020000L ? 1 : 0;
  }

  /** {@code S_ISBLK}: 1 when {@code (mode & S_IFMT) == S_IFBLK}, else 0. */
  public static int sIsBlk(long mode) {
    return (mode & S_IFMT) == 0060000L ? 1 : 0;
  }

  /** {@code S_ISFIFO}: 1 when {@code (mode & S_IFMT) == S_IFIFO}, else 0. */
  public static int sIsFifo(long mode) {
    return (mode & S_IFMT) == 0010000L ? 1 : 0;
  }

  /** {@code S_ISSOCK}: 1 when {@code (mode & S_IFMT) == S_IFSOCK}, else 0. */
  public static int sIsSock(long mode) {
    return (mode & S_IFMT) == 0140000L ? 1 : 0;
  }

  /** {@code S_ISLNK}: 1 when {@code (mode & S_IFMT) == S_IFLNK}, else 0. */
  public static int sIsLnk(long mode) {
    return (mode & S_IFMT) == 0120000L ? 1 : 0;
  }

  /**
   * The exact native symbol for a path-stat row ({@code stat}/{@code
   * lstat}) on this JVM: the {@code $INODE64} suffixed name on Darwin
   * x86_64 (the {@code PosixTermOps.fstat} discipline), the bare name
   * elsewhere. Pure metadata; never touches errno.
   */
  static String resolvedStatSymbol(String logical) {
    if (("stat".equals(logical) || "lstat".equals(logical))
        && PosixTermOps.isDarwinX86_64()) {
      return logical + "$INODE64";
    }
    return logical;
  }

  // ---- Addr bridging (PosixTermOps discipline) ----

  private static NativeSegment segOf(Addr a, String op) {
    if (a == null) {
      throw new IllegalStateException("REFUSED: " + op + " with null Addr");
    }
    if (a.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: " + op + " needs a native Addr, have " + a.profile());
    }
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: " + op + " owner closed or missing");
    }
    return seg;
  }

  /**
   * Target-defined bounds: the complete declared span {@code [base,
   * base+len)} must lie inside the live segment, else REFUSE before any
   * effect. Overflow-free: no address addition is performed here.
   */
  private static void requireSpan(NativeSegment seg, long base, long len, String what) {
    long size = seg.byteSize();
    if (base < 0 || len < 0 || base > size || len > size - base) {
      throw new IllegalStateException(
          "REFUSED: " + what + " span over [" + base + ",+" + len + ") outside 0.." + size);
    }
  }

  /** Checked address arithmetic; overflow faults like an out-of-span access. */
  private static long add(long base, long off) {
    try {
      return Math.addExact(base, off);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("PosixStatFieldsOps span arithmetic overflow");
    }
  }
}
