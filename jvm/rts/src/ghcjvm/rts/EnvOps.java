// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/**
 * Process-environment bridge for the pinned environment foreign rows
 * ({@code GHC.Internal.System.Environment}):
 * {@code getenv(Addr# name, State#) -> Addr#} (observed in pinned boot
 * JSTG {@code getEnv14}), {@code setenv(Addr# name, Addr# value, CInt
 * overwrite, State#) -> CInt}, and {@code
 * __hsbase_unsetenv(Addr# name, State#) -> CInt} (the POSIX
 * {@code unsetenv} twin pinned by the Pixel sweep; the plain {@code
 * unsetenv} label stays refused at admission). Two further rows ride
 * the same overlay: {@code putenv(Addr# "name=value") -> CInt}
 * ({@code setEnv1}) and the {@code __hscore_environ} {@code char**}
 * variable import ({@code getEnvironment1}), served by {@link #environ()}.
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

  /** Hard cap on merged {@code environ} entries (fail closed above it). */
  static final int MAX_ENV_ENTRIES = 4096;

  /** Hard cap on total bytes of one {@code environ} snapshot. */
  static final int MAX_ENV_SNAPSHOT_BYTES = 8 << 20;

  /** Retained {@code environ} tables kept live for guest pointers. */
  static final int MAX_RETAINED_ENVIRONS = 16;

  /** Live {@code environ} tables (segment groups), oldest first. Guarded by lock. */
  private static final List<List<NativeSegment>> RETAINED_ENVIRONS = new ArrayList<>();

  /** Retained {@code _NSGetEnviron} indirection slots, oldest first. Guarded by lock. */
  private static final List<NativeSegment> RETAINED_NS_SLOTS = new ArrayList<>();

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
    if (key.isEmpty() || key.indexOf('=') >= 0) {
      // C getenv never matches a name containing '=' (POSIX environ parity).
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
      // Fail closed on unbounded guest growth: a brand-new name may not push
      // the overlay past the merged-environ entry cap (W305). Replacing an
      // existing host/overlay/tombstoned name never grows the merged set.
      boolean brandNew = !exists && !TOMBSTONES.contains(key);
      if (brandNew && OVERLAY.size() >= MAX_ENV_ENTRIES) {
        return -1;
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
      // A tombstone is only needed to shadow a host name (the host snapshot
      // is immutable), so distinct guest-only names cannot grow the
      // tombstone set without bound (W305).
      if (System.getenv(key) != null) {
        TOMBSTONES.add(key);
      } else {
        TOMBSTONES.remove(key);
      }
      return 0;
    }
  }

  /**
   * Sets an environment variable, mirroring POSIX {@code putenv} over
   * the guest overlay: the argument is one {@code "name=value"} string.
   * Unlike C, which retains the caller's pointer, the value is copied
   * into the overlay, so later guest mutation of the source string
   * cannot corrupt process state.
   *
   * @param assignment NUL-terminated UTF-8 {@code "name=value"} string;
   *     the value may be empty and may contain further {@code '='}
   * @return {@code 0} on success, {@code -1} when the string has no
   *     {@code '='}, an empty name, or an over-cap entry (the C
   *     {@code EINVAL}/{@code ENOMEM} failures read as {@code -1})
   */
  public static int putenv(Addr assignment) {
    if (assignment == null) {
      throw new IllegalStateException("REFUSED: putenv with null Addr");
    }
    String raw = CStringOps.decodeCString(assignment);
    int eq = raw.indexOf('=');
    if (eq <= 0) {
      return -1;
    }
    String key = raw.substring(0, eq);
    String val = raw.substring(eq + 1);
    if (key.getBytes(StandardCharsets.UTF_8).length > MAX_ENV_VALUE_BYTES
        || val.getBytes(StandardCharsets.UTF_8).length > MAX_ENV_VALUE_BYTES) {
      return -1;
    }
    synchronized (OVERLAY_LOCK) {
      boolean brandNew = !OVERLAY.containsKey(key) && !TOMBSTONES.contains(key)
          && System.getenv(key) == null;
      if (brandNew && OVERLAY.size() >= MAX_ENV_ENTRIES) {
        return -1;
      }
      OVERLAY.put(key, val);
      TOMBSTONES.remove(key);
      return 0;
    }
  }

  // Snapshot the same guest-visible environment for environ and child
  // processes. The caller owns the copy and never holds the overlay
  // lock while encoding strings or launching the child.
  static Map<String, String> snapshotForChild() {
    Map<String, String> merged = new TreeMap<>(System.getenv());
    synchronized (OVERLAY_LOCK) {
      for (String dead : TOMBSTONES) {
        merged.remove(dead);
      }
      merged.putAll(OVERLAY);
    }
    if (merged.size() > MAX_ENV_ENTRIES) {
      throw new IllegalStateException(
          "REFUSED: environ with " + merged.size() + " entries over cap");
    }
    return merged;
  }

  /**
   * Answers the {@code __hscore_environ} {@code char**} table: a fresh
   * FFM table of NUL-terminated {@code "name=value"} strings (host
   * snapshot merged with the guest overlay, tombstones removed),
   * sorted by name for deterministic emission and NULL-terminated in
   * the {@code (n+1)*8}-byte table slot. The guest walks it exactly
   * like C {@code environ} (peek each entry until NULL). Each call
   * builds a fresh retained snapshot; at most
   * {@link #MAX_RETAINED_ENVIRONS} tables stay live, the oldest is
   * released beyond the cap.
   *
   * @return the NATIVE {@code char**} table address
   * @throws IllegalStateException when the merged environment exceeds
   *     the entry or byte cap (fail closed, never truncated)
   */
  public static Addr environ() {
    Map<String, String> merged = snapshotForChild();
    List<byte[]> entries = new ArrayList<>(merged.size());
    long total = 0;
    for (Map.Entry<String, String> e : merged.entrySet()) {
      byte[] body = (e.getKey() + "=" + e.getValue()).getBytes(StandardCharsets.UTF_8);
      total += body.length + 1L;
      if (total > MAX_ENV_SNAPSHOT_BYTES) {
        throw new IllegalStateException("REFUSED: environ snapshot over byte cap");
      }
      byte[] entry = new byte[body.length + 1];
      System.arraycopy(body, 0, entry, 0, body.length);
      entries.add(entry);
    }
    List<NativeSegment> segs = new ArrayList<>(entries.size() + 1);
    boolean done = false;
    try {
      for (byte[] entry : entries) {
        NativeSegment seg = new NativeSegment(entry.length);
        seg.segment().asSlice(0, entry.length).copyFrom(MemorySegment.ofArray(entry));
        segs.add(seg);
      }
      NativeSegment table = new NativeSegment((entries.size() + 1L) * 8L);
      segs.add(table);
      table.fill(0, table.byteSize(), (byte) 0);
      Addr tableAddr = table.addr(0);
      for (int i = 0; i < entries.size(); i++) {
        NativePointerStoreOps.writeAddrOffAt(tableAddr, i * 8L, segs.get(i).addr(0));
      }
      synchronized (OVERLAY_LOCK) {
        RETAINED_ENVIRONS.add(segs);
        while (RETAINED_ENVIRONS.size() > MAX_RETAINED_ENVIRONS) {
          for (NativeSegment seg : RETAINED_ENVIRONS.remove(0)) {
            seg.close();
          }
        }
      }
      done = true;
      return tableAddr;
    } finally {
      if (!done) {
        for (NativeSegment seg : segs) {
          try {
            seg.close();
          } catch (RuntimeException | Error ignored) {
            // Best-effort release on the failure path.
          }
        }
      }
    }
  }

  /**
   * Darwin {@code _NSGetEnviron()}: answers a {@code char***} — the
   * address of one retained eight-byte slot holding the fresh
   * {@link #environ()} {@code char**} table. The pinned guest
   * ({@code System.Posix.Env.Internal.getCEnviron}) peeks the slot
   * once to reach the table and then walks it until NULL, exactly
   * like C; the {@code clearEnv} fallback pokes NULL through the
   * peeked table pointer, which the retained mutable table accepts.
   * This is one pointer level deeper than {@link #environ()} (the
   * {@code __hscore_environ} spelling) and than
   * {@code DirectoryAndProcessOps.nsGetEnviron()} (the Linux
   * {@code environ} variable spelling, which answers the table
   * itself): the two shapes must never be substituted.
   *
   * @return the NATIVE {@code char***} indirection-slot address
   */
  public static Addr nsGetEnviron() {
    Addr table = environ();
    NativeSegment slot = new NativeSegment(8);
    boolean done = false;
    try {
      Addr slotAddr = slot.addr(0);
      NativePointerStoreOps.writeAddrOffAt(slotAddr, 0, table);
      synchronized (OVERLAY_LOCK) {
        RETAINED_NS_SLOTS.add(slot);
        while (RETAINED_NS_SLOTS.size() > MAX_RETAINED_ENVIRONS) {
          RETAINED_NS_SLOTS.remove(0).close();
        }
      }
      done = true;
      return slotAddr;
    } finally {
      if (!done) {
        try {
          slot.close();
        } catch (RuntimeException | Error ignored) {
          // Best-effort release on the failure path.
        }
      }
    }
  }
}
