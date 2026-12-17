// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.ConcurrentHashMap;

/**
 * Goal 0031 S0 managed byte-span snapshot table and bounded lease protocol.
 *
 * <p>Holds at most ONE outstanding live snapshot per realm (bounded
 * exhaustion at one outstanding snapshot per realm). Realm and incarnation
 * (token) serials are positive 63-bit values ({@code 1..Long.MAX_VALUE}):
 * never 0, never negative, never wrapping; on exhaustion the issuing call
 * fails closed (capture returns {@code 0}).
 *
 * <p>Lock ordering (Goal 0031): the source {@code ByteArray} pin is taken and
 * released inside {@link ByteArray#s0CapturePlainSpan} BEFORE any realm table
 * monitor is acquired; writeback atomically looks up the live entry and
 * increments {@code activeOps} under the realm monitor, then drops the monitor
 * BEFORE acquiring DestPin, and decrements under the monitor in a
 * {@code finally}. Release and realm-close are table-state only and never take
 * DestPin. At most one realm monitor is ever held at a time, and the global
 * serial lock is never held while acquiring a realm monitor in the reverse
 * order (serial lock {@code ->} realm monitor only during lazy default-realm
 * creation), so there is no table-monitor to Pin inversion and no dual-pin
 * lock.
 *
 * <p>Error domains match {@code s0-prep/managed-span/ManagedSpan.hs}:
 * writeback {@code -1} length mismatch, {@code -2} offset/bounds/narrowing,
 * {@code -3} frozen destination, {@code -4} lifted cells in the destination
 * span, {@code -5} stale/revoked token, {@code -6} realm mismatch or closed
 * realm, {@code -7} busy; release {@code -1} stale/repeated/unknown token,
 * {@code -2} realm mismatch or closed realm, {@code -7} busy while a borrow
 * is active.
 */
public final class S0ManagedSnapshotOps {
  private S0ManagedSnapshotOps() {}

  /** Maximum snapshot bytes one capture copies. */
  public static final int S0_MAX_SNAPSHOT = 4096;

  /** Writeback/revoke success. */
  public static final int S0_OK = 0;
  /** Writeback: {@code byteLength} differs from the captured length. */
  public static final int S0_WRITEBACK_BAD_LENGTH = -1;
  /** Writeback: negative offset or {@code off + len} outside the destination. */
  public static final int S0_WRITEBACK_BAD_BOUNDS = -2;
  /** Writeback: frozen destination or mutability violation. */
  public static final int S0_WRITEBACK_FROZEN_DEST = -3;
  /** Writeback: registered lifted cells in the destination span. */
  public static final int S0_WRITEBACK_LIFTED_SPAN = -4;
  /** Writeback: stale or revoked token. */
  public static final int S0_WRITEBACK_STALE_TOKEN = -5;
  /** Writeback: realm mismatch or closed realm. */
  public static final int S0_WRITEBACK_BAD_REALM = -6;
  /** Release: stale, repeated, or unknown token. */
  public static final int S0_RELEASE_STALE_TOKEN = -1;
  /** Release: realm mismatch or closed realm. */
  public static final int S0_RELEASE_BAD_REALM = -2;
  /** A concurrent entry use holds the entry, or the realm is closing. */
  public static final int S0_BUSY = -7;

  /** One outstanding live entry per realm. Guarded by the owning Realm. */
  private static final class Entry {
    long token;
    byte[] bytes;
    boolean live;
    int activeOps;
  }

  /**
   * Per-realm state. The Realm instance itself is the realm monitor; it is
   * never held together with any other realm monitor or pin.
   */
  private static final class Realm {
    boolean closing;
    long nextToken = 1L;
    Entry entry;
  }

  private static final ConcurrentHashMap<Long, Realm> REALMS = new ConcurrentHashMap<>();

  /** Serial allocation only: realm serials and the current-realm binding. */
  private static final Object SERIAL_LOCK = new Object();

  private static long nextRealmSerial = 1L;

  private static volatile long currentRealm;

  /**
   * Deterministic-concurrency test hook, run inside {@link #writebackV1}
   * while {@code activeOps == 1} and OUTSIDE the realm monitor (the exact
   * window where a concurrent {@code releaseV1}/{@code closeRealm} observes
   * the in-flight borrow). Package-private; tests must clear it afterwards.
   */
  static volatile Runnable s0WritebackInFlightHook;

  /**
   * Opens a fresh realm with a JVM-lifetime unique positive 63-bit serial.
   * Returns {@code 0} when the serial space is exhausted (fail closed).
   */
  public static long openRealm() {
    synchronized (SERIAL_LOCK) {
      if (nextRealmSerial <= 0L) {
        return 0L;
      }
      long id = nextRealmSerial;
      nextRealmSerial = (nextRealmSerial == Long.MAX_VALUE) ? -1L : nextRealmSerial + 1;
      REALMS.put(id, new Realm());
      return id;
    }
  }

  /**
   * Binds the current realm used by {@link #realmV1} and {@link #captureV1}.
   * Binding {@code 0} (or a closed realm) makes those calls refuse.
   */
  public static void bindCurrentRealm(long realm) {
    currentRealm = realm;
  }

  /**
   * Returns the current open realm serial ({@code > 0}), lazily creating and
   * binding the default active realm on first use. Returns {@code 0} when
   * uninitialized-and-exhausted or when the bound realm is closed.
   */
  public static long realmV1() {
    long bound = currentRealm;
    if (bound != 0L) {
      Realm known = REALMS.get(bound);
      if (known != null) {
        synchronized (known) {
          if (!known.closing) {
            return bound;
          }
        }
      }
      return 0L;
    }
    synchronized (SERIAL_LOCK) {
      bound = currentRealm;
      if (bound != 0L) {
        Realm known = REALMS.get(bound);
        if (known != null) {
          synchronized (known) {
            if (!known.closing) {
              return bound;
            }
          }
        }
        return 0L;
      }
      if (nextRealmSerial <= 0L) {
        return 0L;
      }
      long id = nextRealmSerial;
      nextRealmSerial = (nextRealmSerial == Long.MAX_VALUE) ? -1L : nextRealmSerial + 1;
      REALMS.put(id, new Realm());
      currentRealm = id;
      return id;
    }
  }

  /**
   * Captures {@code [byteOffset, byteOffset + byteLength)} of {@code src}
   * into the current realm. Returns the incarnation token ({@code > 0}) or
   * {@code 0} on any refusal.
   */
  public static long captureV1(Object src, long byteOffset, long byteLength) {
    return captureInRealmV1(realmV1(), src, byteOffset, byteLength);
  }

  /**
   * Captures {@code [byteOffset, byteOffset + byteLength)} of {@code src}
   * into {@code realm}. The source pin is taken and released BEFORE the
   * realm monitor; returns the incarnation token ({@code > 0}) or {@code 0}
   * on any refusal (bad source, closed/unknown realm, one-outstanding
   * exhaustion, serial exhaustion).
   */
  public static long captureInRealmV1(long realm, Object src, long byteOffset, long byteLength) {
    if (!(src instanceof ByteArray ba)) {
      return 0L;
    }
    if (realm <= 0L) {
      return 0L;
    }
    byte[] snap = ba.s0CapturePlainSpan(byteOffset, byteLength, S0_MAX_SNAPSHOT);
    if (snap == null) {
      return 0L;
    }
    Realm state = REALMS.get(realm);
    if (state == null) {
      return 0L;
    }
    synchronized (state) {
      if (state.closing) {
        return 0L;
      }
      if (state.entry != null && state.entry.live) {
        return 0L;
      }
      if (state.nextToken <= 0L) {
        return 0L;
      }
      long tok = state.nextToken;
      state.nextToken = (state.nextToken == Long.MAX_VALUE) ? -1L : state.nextToken + 1;
      Entry fresh = new Entry();
      fresh.token = tok;
      fresh.bytes = snap;
      fresh.live = true;
      fresh.activeOps = 0;
      state.entry = fresh;
      return tok;
    }
  }

  /**
   * Writes the snapshot held by {@code (realm, token)} into {@code dst} at
   * {@code [byteOffset, byteOffset + byteLength)}. Returns {@link #S0_OK} or
   * the fixed writeback failure code; the destination is untouched unless
   * {@code 0} is returned. The realm monitor is dropped before DestPin and
   * re-acquired in a {@code finally} to retire the borrow.
   */
  public static int writebackV1(long realm, long token, Object dst, long byteOffset, long byteLength) {
    if (realm <= 0L) {
      return S0_WRITEBACK_BAD_REALM;
    }
    Realm state = REALMS.get(realm);
    if (state == null) {
      return S0_WRITEBACK_BAD_REALM;
    }
    final Entry borrowed;
    final byte[] snap;
    synchronized (state) {
      if (state.closing) {
        return S0_WRITEBACK_BAD_REALM;
      }
      Entry live = state.entry;
      if (live == null || !live.live || token <= 0L || live.token != token) {
        return S0_WRITEBACK_STALE_TOKEN;
      }
      // W313: saturate busy at the int ceiling instead of wrapping negative,
      // which would defeat the release/close activeOps>0 guards.
      if (live.activeOps == Integer.MAX_VALUE) {
        return S0_BUSY;
      }
      live.activeOps++;
      borrowed = live;
      snap = live.bytes;
    }
    try {
      return writebackToDst(dst, byteOffset, byteLength, snap);
    } finally {
      retireBorrow(state, borrowed);
    }
  }

  /**
   * B3 outlined writeback body (See Note [B3 Vec Spec Inline Budget] in
   * {@link SpeculationProfiler}): in-flight hook, destination check, and
   * span write. Same codes, same order; keeps {@link #writebackV1} a small
   * borrow/retire shell.
   */
  private static int writebackToDst(Object dst, long byteOffset, long byteLength, byte[] snap) {
    Runnable hook = s0WritebackInFlightHook;
    if (hook != null) {
      hook.run();
    }
    if (!(dst instanceof ByteArray dstBa)) {
      return S0_WRITEBACK_BAD_BOUNDS;
    }
    return dstBa.s0WritebackPlainSpan(byteOffset, byteLength, snap);
  }

  /**
   * B3 outlined borrow retire (See Note [B3 Vec Spec Inline Budget] in
   * {@link SpeculationProfiler}): drops {@code activeOps} under the realm
   * monitor and detaches the entry when the realm is closing.
   */
  private static void retireBorrow(Realm state, Entry borrowed) {
    synchronized (state) {
      // W313: never drive the borrow count negative on a corrupt retire.
      borrowed.activeOps = borrowed.activeOps > 0 ? borrowed.activeOps - 1 : 0;
      if (state.closing && borrowed.activeOps == 0) {
        borrowed.live = false;
        borrowed.bytes = null;
      }
    }
  }

  /**
   * Revokes the snapshot held by {@code (realm, token)}. Returns
   * {@link #S0_OK} on success, {@link #S0_BUSY} while a writeback borrow is
   * in flight (entry liveness unchanged), {@link #S0_RELEASE_STALE_TOKEN}
   * for a stale/repeated/unknown token, and {@link #S0_RELEASE_BAD_REALM}
   * for a realm mismatch or closed realm.
   */
  public static int releaseV1(long realm, long token) {
    if (realm <= 0L) {
      return S0_RELEASE_BAD_REALM;
    }
    Realm state = REALMS.get(realm);
    if (state == null) {
      return S0_RELEASE_BAD_REALM;
    }
    synchronized (state) {
      if (state.closing) {
        return S0_RELEASE_BAD_REALM;
      }
      Entry live = state.entry;
      if (live == null || !live.live || token <= 0L || live.token != token) {
        return S0_RELEASE_STALE_TOKEN;
      }
      if (live.activeOps > 0) {
        return S0_BUSY;
      }
      live.live = false;
      live.bytes = null;
      return S0_OK;
    }
  }

  /**
   * Transitions {@code realm} to closing so new captures, writebacks, and
   * releases refuse immediately. With an in-flight borrow
   * ({@code activeOps > 0}) reports {@link #S0_BUSY} without force-clearing
   * the snapshot bytes; the final active writeback's {@code finally} retires
   * the detached entry. With no in-flight borrow the entry is revoked and
   * {@link #S0_OK} is returned. Unknown or non-positive realms return
   * {@link #S0_RELEASE_BAD_REALM}.
   */
  public static int closeRealm(long realm) {
    if (realm <= 0L) {
      return S0_RELEASE_BAD_REALM;
    }
    Realm state = REALMS.get(realm);
    if (state == null) {
      return S0_RELEASE_BAD_REALM;
    }
    synchronized (state) {
      state.closing = true;
      Entry live = state.entry;
      if (live != null && live.live && live.activeOps > 0) {
        return S0_BUSY;
      }
      if (live != null) {
        live.live = false;
        live.bytes = null;
      }
      return S0_OK;
    }
  }
}
