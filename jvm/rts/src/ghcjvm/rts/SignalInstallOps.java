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
 * </ol>
 */
public final class SignalInstallOps {
  private SignalInstallOps() {}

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
