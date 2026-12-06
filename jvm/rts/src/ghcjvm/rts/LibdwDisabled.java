// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * No-libdw profile shims (Goal 0024): the exact {@code !USE_LIBDW} disabled
 * behavior of the pinned GHC RTS as narrow Java methods.
 *
 * <p>Pinned source: {@code rts/LibdwPool.c:57-65} (take returns NULL, release
 * and clear do nothing) and {@code rts/Libdw.c:428-443} (backtraceFree is a
 * no-op, getBacktrace returns NULL, lookupLocation returns C int 1). Those
 * bodies never read their pointer arguments, never write the Location buffer,
 * never allocate or retain a session or backtrace, never inspect any stack,
 * and never set errno. This class mirrors exactly that: argument-ignoring
 * constants and no-ops. It invents no Session/Backtrace objects, no frames,
 * and no Java-stack peeking.
 *
 * <p>Covered symbols (the six disabled RTS exports; only these shapes):
 * {@code libdwPoolTake}, {@code libdwPoolClear}, {@code libdwGetBacktrace},
 * {@code libdwLookupLocation}, {@code &libdwPoolRelease},
 * {@code &backtraceFree}. There is deliberately no direct-call entry for
 * release/free (the captured closure only takes their addresses) and no
 * binding for libdwInit/libdwFree/libdwPrintBacktrace. A libdw-enabled
 * profile is a different contract and stays refused elsewhere.
 *
 * <p>Ignored-pointer arguments accept any {@link Addr} instance of any
 * profile (NULL as {@link Addr#nullAddr()}, opaque pure tokens, live or
 * closed native addresses, static bytes): the C bodies never access them,
 * so no dereference, bounds check, or live-owner requirement applies. A
 * Java {@code null} reference or a non-{@code Addr} object is malformed in
 * the Addr# lane (codegen always materializes an {@code Addr} object, never
 * Java null) and is refused loudly, matching {@link FingerprintMd5}
 * precedent. Errno (both {@link DeviceErrno} and {@link FdWrite#errno()}
 * channels) is never touched: NULL and lookup-failure results preserve it.
 *
 * <p>Function addresses: each finalizer literal materializes as a PURE
 * {@link Addr} carrying a private reserved nonzero token. That is opaque
 * by construction (no bytes, no buffer lifetime, no dereference), which is
 * why it is honest here: the address denotes an RTS/library-lifetime
 * symbol, never a borrowed buffer, never NULL, and never data bytes. The
 * two tokens are distinct (no cross-symbol identity is inferred from
 * identical no-op behavior), and repeated resolution returns the identical
 * instance. Narrow dispatch ({@link #callPoolRelease},
 * {@link #callBacktraceFree}) recognizes exactly its own token through the
 * correct one-pointer void shape and refuses every other address,
 * including the sibling finalizer's; there is no generic dynamic foreign
 * call anywhere in this class. A forged pure token can at most yield the
 * same no-op; it can never cause memory access.
 */
public final class LibdwDisabled {
  private LibdwDisabled() {}

  /**
   * Reserved PURE token for {@code &libdwPoolRelease}. Nonzero, distinct
   * from {@link #BACKTRACE_FREE_TOKEN}, never minted for data.
   */
  private static final long POOL_RELEASE_TOKEN = 0x1BD90115EA5E0001L;

  /**
   * Reserved PURE token for {@code &backtraceFree}. Nonzero, distinct from
   * {@link #POOL_RELEASE_TOKEN}, never minted for data.
   */
  private static final long BACKTRACE_FREE_TOKEN = 0x1BD90115EA5E0002L;

  private static final Addr POOL_RELEASE_ADDR = Addr.pure(POOL_RELEASE_TOKEN);
  private static final Addr BACKTRACE_FREE_ADDR = Addr.pure(BACKTRACE_FREE_TOKEN);

  /**
   * {@code libdwPoolTake}: NULL (the withSession action is never entered).
   */
  public static Addr poolTake() {
    return Addr.nullAddr();
  }

  /**
   * {@code libdwPoolClear}: complete without effect.
   */
  public static void poolClear() {
    // No-op: the disabled C body is empty.
  }

  /**
   * {@code libdwGetBacktrace}: NULL; {@code session} is ignored, never
   * dereferenced. Any {@link Addr} is accepted; Java null or a non-Addr
   * is refused.
   */
  public static Addr getBacktrace(Object session) {
    requireAddr(session, "libdwGetBacktrace session");
    return Addr.nullAddr();
  }

  /**
   * {@code libdwLookupLocation}: C int 1; all three pointers are ignored
   * and the Location buffer is left untouched. Any {@link Addr} actuals
   * are accepted; Java null or a non-Addr is refused.
   */
  public static int lookupLocation(Object session, Object location, Object pc) {
    requireAddr(session, "libdwLookupLocation session");
    requireAddr(location, "libdwLookupLocation location");
    requireAddr(pc, "libdwLookupLocation pc");
    return 1;
  }

  /**
   * {@code &libdwPoolRelease}: the stable non-NULL one-pointer void
   * no-op address. Invoke only via {@link #callPoolRelease}.
   */
  public static Addr poolReleaseAddress() {
    return POOL_RELEASE_ADDR;
  }

  /**
   * {@code &backtraceFree}: the stable non-NULL one-pointer void no-op
   * address. Invoke only via {@link #callBacktraceFree}.
   */
  public static Addr backtraceFreeAddress() {
    return BACKTRACE_FREE_ADDR;
  }

  /**
   * Invoke the {@code libdwPoolRelease} no-op through its correct
   * one-pointer void shape. {@code fn} must be exactly
   * {@link #poolReleaseAddress()}; every unknown address (including the
   * sibling finalizer, NULL, data addresses, Java null, and non-Addr
   * values) is refused. The session argument is ignored like any other
   * disabled pointer argument.
   */
  public static void callPoolRelease(Object fn, Object session) {
    requireFunction(fn, POOL_RELEASE_TOKEN, "libdwPoolRelease");
    requireAddr(session, "libdwPoolRelease session");
    // No-op: the disabled C body is empty.
  }

  /**
   * Invoke the {@code backtraceFree} no-op through its correct one-pointer
   * void shape. {@code fn} must be exactly
   * {@link #backtraceFreeAddress()}; every unknown address is refused.
   * The backtrace argument is ignored like any other disabled pointer
   * argument.
   */
  public static void callBacktraceFree(Object fn, Object backtrace) {
    requireFunction(fn, BACKTRACE_FREE_TOKEN, "backtraceFree");
    requireAddr(backtrace, "backtraceFree backtrace");
    // No-op: the disabled C body is empty.
  }

  /*
   * Note [B3 Libdw-Refusal Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The disabled-profile guards run on every libdw FFI touch, so the valid
   * legs stay allocation-free: both refusals ride the cold builders below
   * (messages byte-identical), and the valid legs carry zero
   * `invokedynamic` string concatenation.
   */
  /** Cold non-Addr refusal (See Note [B3 Libdw-Refusal Outlining]). */
  private static IllegalStateException refuseNotAddr(String what) {
    return new IllegalStateException(
        "REFUSED: LibdwDisabled " + what + " is not an Addr");
  }

  /** Cold unknown-function refusal (See Note [B3 Libdw-Refusal Outlining]). */
  private static IllegalStateException refuseUnknownFunction(String what) {
    return new IllegalStateException(
        "REFUSED: LibdwDisabled " + what + " invoked through an unknown function address");
  }

  private static void requireAddr(Object value, String what) {
    if (!(value instanceof Addr)) {
      throw refuseNotAddr(what);
    }
  }

  private static void requireFunction(Object fn, long token, String what) {
    if (!(fn instanceof Addr a)
        || a.profile() != Addr.Profile.PURE
        || a.token != token) {
      throw refuseUnknownFunction(what);
    }
  }
}
