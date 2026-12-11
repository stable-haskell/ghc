// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Tiny signal-install facade for the pinned {@code stg_sig_install} row (Goal 0028).
 *
 * <p>Pinned row: {@code ccall unsafe static is_function
 * stg_sig_install(int32,int32,addr,void)->int32}, actual call {@code (2,-5,NULL)}
 * (SIGINT, STG_SIG_RST, NULL mask). The single entry point {@link #installNullMask}
 * validates the row arguments on the Java side and delegates to {@link
 * PosixSignalOps#install(int,int)} only. Admission/Codegen/Loader/NativeBootstrap
 * wiring is integrator-owned and is not stubbed here.
 *
 * <p>Contract, in order:
 *
 * <ol>
 *   <li>Both {@code sig} and {@code spi} are validated to lie within the signed
 *   32-bit C-int range BEFORE narrowing. Out-of-range values refuse loudly
 *   ({@code IllegalStateException} with a {@code REFUSED} prefix naming the
 *   offending argument, mirroring the sibling Ops foreign-row faults); values
 *   are never truncated to fit.</li>
 *   <li>The mask must be the Haskell NULL address: an actual {@link Addr} in
 *   the PURE domain with token 0. Java null, non-{@code Addr} objects,
 *   native-domain, static-domain, nonzero, or other-token {@code Addr}s all
 *   refuse loudly (naming {@code mask}).</li>
 *   <li>Delegation is {@link PosixSignalOps#install(int,int)} ONLY. This class
 *   exposes no close/fd/pipe APIs and no Java signal substitute (no {@code
 *   sun.misc.Signal}, no {@code Signal.handle}).</li>
 *   <li>The pure profile refuses BEFORE native contact: an unbound delegate
 *   throws its own {@code REFUSED}, and this class performs no lazy profile
 *   selection or auto-binding.</li>
 *   <li>The {@code int} result is sign-extended to {@code long}, so a negative
 *   {@code STG_SIG_ERR} stays negative.</li>
 *   <li>{@link #sizeofSiginfoT} additionally serves the pinned
 *   {@code __hscore_sizeof_siginfo_t} const row from a bounded host
 *   table; unsupported platforms refuse, never guess.</li>
 * </ol>
 */
public final class SignalInstallOps {
  private SignalInstallOps() {}

  /** Host {@code sizeof(siginfo_t)} on pinned Darwin (104 B, arm64/x86_64). */
  public static final int DARWIN_SIZEOF_SIGINFO_T = 104;

  /** Host {@code sizeof(siginfo_t)} on glibc/musl Linux (128 B, 64-bit). */
  public static final int LINUX_SIZEOF_SIGINFO_T = 128;

  /**
   * Serves the pinned {@code __hscore_sizeof_siginfo_t} const row
   * ({@code GHC.Internal.Event.Control.readControlMessage}: the guest
   * allocates exactly this many bytes for a native {@code siginfo_t}
   * before reading a control message). The size is a compile-time
   * property of the host C type with no FFM query, so it resolves from
   * the bounded host table in {@link #sizeofSiginfoTFor} — never guessed.
   *
   * @return {@code sizeof(siginfo_t)} on the long lane, in
   *     {@code (0, 256]}
   * @throws IllegalStateException with a {@code REFUSED} prefix on an
   *     unsupported host platform
   */
  public static long sizeofSiginfoT() {
    return sizeofSiginfoTFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * Deterministic host-table lookup for {@link #sizeofSiginfoT} (the
   * {@code PosixOpenFlags.constantFor} pattern): Darwin answers
   * {@link #DARWIN_SIZEOF_SIGINFO_T}, Linux answers
   * {@link #LINUX_SIZEOF_SIGINFO_T} for every pinned 64-bit arch, and
   * anything else refuses loudly instead of answering a wrong size
   * (a wrong size corrupts the guest's siginfo buffer).
   *
   * @param osName host OS name probe (e.g. {@code "Mac OS X"}, {@code "Linux"})
   * @param arch host arch probe (e.g. {@code "aarch64"}, {@code "x86_64"})
   */
  public static long sizeofSiginfoTFor(String osName, String arch) {
    if (osName == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: SignalInstallOps sizeofSiginfoTFor with null osName/arch");
    }
    String os = osName.toLowerCase(java.util.Locale.ROOT);
    long size;
    if (os.contains("mac os") || os.contains("darwin")) {
      size = DARWIN_SIZEOF_SIGINFO_T;
    } else if (os.contains("linux")) {
      size = LINUX_SIZEOF_SIGINFO_T;
    } else {
      throw new IllegalStateException(
          "REFUSED: SignalInstallOps sizeofSiginfoTFor unsupported platform os.name="
              + osName + " os.arch=" + arch);
    }
    if (size <= 0 || size > 256) {
      throw new IllegalStateException(
          "REFUSED: SignalInstallOps sizeofSiginfoTFor insane size " + size);
    }
    return size;
  }

  /**
   * Validates the pinned {@code stg_sig_install(int32,int32,addr,void)->int32}
   * row with a NULL mask and delegates to {@link PosixSignalOps#install(int,int)}.
   *
   * @param sig the signo as a 64-bit lane value; must fit signed 32-bit
   * @param spi the logical SPI as a 64-bit lane value; must fit signed 32-bit
   * @param mask must be the PURE-domain {@link Addr} null (token 0)
   * @return the prior logical SPI, sign-extended to {@code long}
   * @throws IllegalStateException with a {@code REFUSED} prefix when any
   *     argument is out of shape, or when the delegate refuses (pure profile)
   *     or reports a bad SPI
   */
  public static long installNullMask(long sig, long spi, Object mask) {
    if (sig < Integer.MIN_VALUE || sig > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: SignalInstallOps installNullMask sig "
              + sig
              + " outside signed 32-bit C-int range; refusing to narrow");
    }
    if (spi < Integer.MIN_VALUE || spi > Integer.MAX_VALUE) {
      throw new IllegalStateException(
          "REFUSED: SignalInstallOps installNullMask spi "
              + spi
              + " outside signed 32-bit C-int range; refusing to narrow");
    }
    if (!(mask instanceof Addr addr)) {
      throw new IllegalStateException(
          "REFUSED: SignalInstallOps installNullMask mask must be the PURE null Addr, got "
              + (mask == null ? "Java null" : mask.getClass().getName()));
    }
    if (addr.profile() != Addr.Profile.PURE || addr.token != 0L) {
      throw new IllegalStateException(
          "REFUSED: SignalInstallOps installNullMask mask must be the PURE null Addr"
              + " (token 0), got "
              + addr.profile()
              + " token "
              + addr.token);
    }
    int prior = PosixSignalOps.install((int) sig, (int) spi);
    return (long) prior;
  }
}
