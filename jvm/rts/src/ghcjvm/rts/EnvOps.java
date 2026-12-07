// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;

/**
 * Read-only process-environment bridge for the pinned {@code getenv} foreign
 * row ({@code GHC.Internal.System.Environment.getEnv14}: {@code foreign
 * ccall unsafe static} {@code getenv(Addr# name, State#) -> Addr#}).
 *
 * <p>Semantics mirror C {@code getenv} exactly: the NUL-terminated name at
 * {@code name} decodes as strict UTF-8 (via {@link CStringOps}, so STATIC
 * payloads carry their virtual terminator and NATIVE spans require an
 * in-span NUL); an unset variable answers {@code nullAddr#} (the PURE zero
 * token, which the Haskell caller tests with {@code eqAddr#} exactly like
 * C {@code NULL}); a set variable answers a fresh owned NUL-terminated
 * read-only C string holding the value bytes. An empty name, or a name
 * that can never match (including one containing {@code '='}), answers
 * {@code nullAddr#}, matching C without reaching the host lookup with a
 * malformed query.
 *
 * <p>Values travel as STATIC {@link Addr}s (an immutable copy of the UTF-8
 * bytes with the documented virtual NUL terminator): GC-managed, so no
 * explicit free exists and none is needed, and read-only, so the guest
 * cannot mutate process state through the returned pointer. There is no
 * write path here: {@code setenv}, {@code putenv}, {@code unsetenv}, and
 * {@code system} stay refused at admission and have no entry in this
 * class.
 *
 * <p>Pure JDK only ({@link System#getenv(String)}): no FFM, no JNI, no
 * {@code Unsafe}, no native library, no errno. The leg therefore runs in
 * both the pure and the native profile and needs no
 * {@code NativeBootstrap} selection. Over-cap values refuse fail-closed
 * instead of allocating unboundedly.
 */
public final class EnvOps {
  private EnvOps() {}

  /** Hard cap on one returned value (fail closed above it). */
  static final int MAX_ENV_VALUE_BYTES = 1 << 20;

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
    String value = System.getenv(key);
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
}
