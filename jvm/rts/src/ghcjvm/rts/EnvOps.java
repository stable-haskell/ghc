// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;

/**
 * Process-environment bridge for the pinned environment foreign rows
 * ({@code GHC.Internal.System.Environment}):
 * {@code getenv(Addr# name, State#) -> Addr#} (observed in pinned boot
 * JSTG {@code getEnv14}), {@code setenv(Addr# name, Addr# value, CInt
 * overwrite, State#) -> CInt}, and {@code
 * __hsbase_unsetenv(Addr# name, State#) -> CInt} (the POSIX
 * {@code unsetenv} twin pinned by the Pixel sweep; the plain {@code
 * unsetenv} label and {@code putenv} stay refused at admission).
 *
 * <p>{@code getenv} mirrors C exactly: the NUL-terminated name decodes
 * as strict UTF-8 (via {@link CStringOps}, so STATIC payloads carry
 * their virtual terminator and NATIVE spans require an in-span NUL);
 * an unset variable answers {@code nullAddr#} (the PURE zero token,
 * which the Haskell caller tests with {@code eqAddr#} exactly like C
 * {@code NULL}); a set variable answers a fresh owned NUL-terminated
 * read-only C string holding the value bytes. An empty name answers
 * {@code nullAddr#}, matching C without reaching the host lookup with a
 * malformed query.
 *
 * <p>The write rows ({@code setenv} / {@code __hsbase_unsetenv}, T5930)
 * maintain a guest-visible overlay on top of the host environment:
 * the JVM offers no portable way to mutate the process environment
 * ({@link System#getenv} is a read-only snapshot), so writes are
 * recorded in {@link #OVERLAY} (value present) / {@link #TOMBSTONES}
 * (guest-removed) and {@code getenv} consults the overlay first.
 * Haskell-visible semantics match C: {@code setenv} with a zero
 * {@code overwrite} lane leaves an existing variable unchanged and
 * still answers {@code 0}; a nonzero lane replaces it. An empty name
 * or a name containing {@code '='} answers {@code -1} (the C
 * {@code EINVAL} failure the Haskell caller turns into an {@code
 * IOException}); {@code unsetenv} answers {@code 0} whenever the name
 * is well-formed, whether or not the variable existed. The overlay is
 * process state for Haskell reads only: native children spawned later
 * do not inherit guest writes (a documented target-defined boundary,
 * never a silent host mutation).
 *
 * <p>Values travel as STATIC {@link Addr}s (an immutable copy of the
 * UTF-8 bytes with the documented virtual NUL terminator): GC-managed,
 * so no explicit free exists and none is needed, and read-only, so the
 * guest cannot mutate process state through the returned pointer.
 *
 * <p>Pure JDK only ({@link System#getenv(String)}): no FFM, no JNI, no
 * {@code Unsafe}, no native library, no errno. The legs therefore run
 * in both the pure and the native profile and need no {@code
 * NativeBootstrap} selection. Over-cap values fail closed ({@code
 * getenv} refuses; {@code setenv} answers {@code -1}) instead of
 * allocating unboundedly.
 */
public final class EnvOps {
  private EnvOps() {}

  /** Hard cap on one returned/stored value (fail closed above it). */
  static final int MAX_ENV_VALUE_BYTES = 1 << 20;

  /** Guest overlay lock: makes setenv's exists-check-and-store atomic. */
  private static final Object OVERLAY_LOCK = new Object();

  /** Guest-set values, consulted before the host snapshot. Guarded by lock. */
  private static final Map<String, String> OVERLAY = new HashMap<>();

  /** Guest-removed names shadowing the host snapshot. Guarded by lock. */
  private static final Set<String> TOMBSTONES = new HashSet<>();

  /**
   * Reads an environment variable, mirroring C {@code getenv}.
   *
   * @param name NUL-terminated UTF-8 variable name
   * @return {@code nullAddr#} when unset (or when the name is empty), else
   *     a fresh owned NUL-terminated read-only C string with the value
   */
  public static Addr getenv(Addr name) {
    if (name == null) {
      throw new IllegalStateException("REFUSED: getenv with null Addr");
    }
    String key = CStringOps.decodeCString(name);
    if (key.isEmpty()) {
      return Addr.nullAddr();
    }
    String value;
    synchronized (OVERLAY_LOCK) {
      if (TOMBSTONES.contains(key)) {
        return Addr.nullAddr();
      }
      value = OVERLAY.get(key);
    }
    if (value == null) {
      value = System.getenv(key);
    }
    if (value == null) {
      return Addr.nullAddr();
    }
    byte[] bytes = value.getBytes(StandardCharsets.UTF_8);
    if (bytes.length > MAX_ENV_VALUE_BYTES) {
      throw new IllegalStateException(
          "REFUSED: getenv value for '" + key + "' exceeds cap");
    }
    return Addr.staticBytes(bytes);
  }

  /**
   * Sets an environment variable, mirroring POSIX {@code setenv} over
   * the guest overlay.
   *
   * @param name NUL-terminated UTF-8 variable name
   * @param value NUL-terminated UTF-8 variable value
   * @param overwrite the CInt overwrite lane (rides the long lane;
   *     narrowed here with an out-of-lane refusal backstop): nonzero
   *     replaces an existing variable, zero leaves it unchanged
   * @return {@code 0} on success (including the zero-overwrite
   *     no-change case), {@code -1} for an empty or {@code '='}-bearing
   *     name or an over-cap value
   */
  public static int setenv(Addr name, Addr value, long overwrite) {
    if (name == null) {
      throw new IllegalStateException("REFUSED: setenv with null name Addr");
    }
    if (value == null) {
      throw new IllegalStateException("REFUSED: setenv with null value Addr");
    }
    if (overwrite != (int) overwrite) {
      throw new IllegalStateException(
          "REFUSED: setenv overwrite " + overwrite + " outside the int32 lane");
    }
    String key = CStringOps.decodeCString(name);
    String val = CStringOps.decodeCString(value);
    if (key.isEmpty() || key.indexOf('=') >= 0) {
      return -1;
    }
    if (val.getBytes(StandardCharsets.UTF_8).length > MAX_ENV_VALUE_BYTES) {
      return -1;
    }
    synchronized (OVERLAY_LOCK) {
      boolean exists = OVERLAY.containsKey(key)
          || (!TOMBSTONES.contains(key) && System.getenv(key) != null);
      if (exists && overwrite == 0) {
        return 0;
      }
      OVERLAY.put(key, val);
      TOMBSTONES.remove(key);
      return 0;
    }
  }

  /**
   * Removes an environment variable, mirroring POSIX {@code unsetenv}
   * over the guest overlay (the {@code __hsbase_unsetenv} row).
   *
   * @param name NUL-terminated UTF-8 variable name
   * @return {@code 0} when the name is well-formed (whether or not the
   *     variable existed), {@code -1} for an empty or {@code '='}-bearing
   *     name
   */
  public static int unsetenv(Addr name) {
    if (name == null) {
      throw new IllegalStateException("REFUSED: unsetenv with null Addr");
    }
    String key = CStringOps.decodeCString(name);
    if (key.isEmpty() || key.indexOf('=') >= 0) {
      return -1;
    }
    synchronized (OVERLAY_LOCK) {
      OVERLAY.remove(key);
      TOMBSTONES.add(key);
      return 0;
    }
  }
}
