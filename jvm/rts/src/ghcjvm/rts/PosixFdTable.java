// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;

/**
 * FFI-A fd-state table (Goal 0024): dup/close/closed-bit mirror state for the
 * file descriptors this RTS observes.
 *
 * <p>Discipline: the kernel is authoritative; this table is an exact mirror,
 * never a second source of truth. Every fd-creating call in this profile
 * ({@code dup}, {@code dup2} via {@link PosixFdOps}) records its alias, and
 * every fd-destroying call (successful {@code close(2)} via
 * {@link PosixFdOps#close}) records the close. There is no out-of-band fd
 * creation (no {@code pipe}/{@code open}/{@code socket} rows), so a
 * recorded-closed fd cannot become valid again behind the table's back: the
 * only allocator is {@code dup}/{@code dup2}, which overwrite the target
 * entry. A fd the table never saw (including stdio 0/1/2 before first use)
 * is unknown, not open: the syscall decides, which stays honest when a
 * descriptor was closed before exec (the DV4-1 target-defined case).
 *
 * <p>Failed calls record nothing: a failed {@code close} leaves the entry
 * (C leaves the fd open, except the EINTR-unspecified case, where
 * not-known-closed conservatively routes the next operation to the kernel,
 * which answers honestly either way).
 *
 * <p>Entries map an open fd to its open-description id. {@code dup} and
 * {@code dup2} alias the target to the source's description (fresh when the
 * source was unknown-but-open, e.g. stdio before first use, and then
 * materialized on the source as well so repeated dups of the same
 * unknown source share one id); {@code close} drops the entry.
 *
 * <p>Lifecycle serialization (FFI-A4): {@link PosixFdOps#close},
 * {@link PosixFdOps#dup}, and {@link PosixFdOps#dup2} hold
 * {@link #lifecycleLock} across the kernel syscall plus the mirror commit,
 * and every read below observes under the same lock. That single owned
 * protocol closes the A-close-pauses / B-dup-reuses / A-resumes window in
 * which a stale {@code noteClosed(n)} could mark B's freshly reused
 * descriptor known-closed.
 *
 * <p>Description ids are test-only mirror labels observed via
 * {@link #describeForTest}; they are not authoritative resource-routing
 * identities and must not drive fd write/read/poll/tty routing.
 */
public final class PosixFdTable {
  private PosixFdTable() {}

  /** Open fd to open-description id. Absent means closed-or-unknown. */
  private static final ConcurrentHashMap<Integer, Long> OPEN = new ConcurrentHashMap<>();

  /** Next fresh open-description id. */
  private static final AtomicLong NEXT_DESC = new AtomicLong(1L);

  /** Fds ever recorded (to distinguish closed from unknown). */
  private static final ConcurrentHashMap<Integer, Boolean> SEEN = new ConcurrentHashMap<>();

  /**
   * Per-fd mutation epoch (Goal 0024 fd-wait row): bumped on every
   * recorded close and every meaning-changing alias of that fd
   * NUMBER (never on unknown-source materialization, never on a
   * same-description no-op). Absent means no observed mutation.
   * Observed/committed under {@link #LIFECYCLE} only.
   */
  private static final ConcurrentHashMap<Integer, Long> EPOCH = new ConcurrentHashMap<>();

  /** Next fresh epoch stamp. Epochs order mutations; gaps are fine. */
  private static final AtomicLong NEXT_EPOCH = new AtomicLong(0L);

  /**
   * W311: a negative fd names no kernel descriptor (every syscall that
   * could legitimately commit a mirror row answers EBADF for one), so a
   * mirror commit under a negative key would only pollute the table --
   * e.g. {@code noteClosed(-3)} reading back as known-closed, or a lock
   * held by fd -1. Trusted in-package callers refuse loudly instead.
   */
  private static void refuseNegativeFd(int fd, String what) {
    if (fd < 0) {
      throw new IllegalArgumentException(what + ": negative fd " + fd);
    }
  }

  /** Bumps {@code fd}'s epoch; caller holds {@link #LIFECYCLE}. */
  private static void bumpEpochLocked(int fd) {
    EPOCH.put(Integer.valueOf(fd), Long.valueOf(NEXT_EPOCH.getAndIncrement()));
  }

  /**
   * Owned lifecycle serialization monitor. {@link PosixFdOps} holds it
   * across each close/dup/dup2 syscall plus its mirror commit; every
   * method below observes or commits under it, so the closed bit never
   * straddles a kernel+mirror transaction.
   */
  private static final Object LIFECYCLE = new Object();

  /** The owned lifecycle monitor. Same-package lifecycle owners only. */
  static Object lifecycleLock() {
    return LIFECYCLE;
  }

  /**
   * Record that {@code fd} is closed (after a successful {@code close(2)}).
   * Bumps the per-fd mutation epoch (even for unknown fds: a close is
   * always a lifecycle event). Trusted in-package callers only
   * ({@link PosixFdOps}, under {@link #lifecycleLock}).
   */
  static void noteClosed(int fd) {
    refuseNegativeFd(fd, "PosixFdTable.noteClosed");
    synchronized (LIFECYCLE) {
      // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
      // PosixFdOps}): one shared box for the four same-key probes below
      // (was four per close). Same keys, same removals, same epoch bump.
      Integer key = Integer.valueOf(fd);
      OPEN.remove(key);
      SEEN.put(key, Boolean.TRUE);
      // D-143: closing an fd releases its lock (POSIX close semantics), so
      // the lock registry must not retain a stale hold for a reused number.
      FD_TO_LOCK.remove(key);
      bumpEpochLocked(fd);
    }
  }

  /**
   * Record that {@code fd} is open aliasing {@code fromFd}'s open
   * description (after a successful {@code dup}/{@code dup2}). A
   * previously recorded entry for {@code fd} is replaced, matching the
   * kernel, which closes the {@code dup2} target first. An unknown source
   * is materialized with the same fresh id: the syscall succeeded, so the
   * source was open. The TARGET epoch always bumps (its meaning was
   * replaced, even when the source was unknown); the SOURCE never bumps
   * on materialization (its open file never changed). {@code dup2(x, x)}
   * is a kernel no-op and bumps nothing. Trusted in-package callers
   * only ({@link PosixFdOps}, under {@link #lifecycleLock}).
   */
  static void noteAlias(int fd, int fromFd) {
    refuseNegativeFd(fd, "PosixFdTable.noteAlias target");
    refuseNegativeFd(fromFd, "PosixFdTable.noteAlias source");
    synchronized (LIFECYCLE) {
      // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
      // PosixFdOps}): one shared box per fd number for the probes below
      // (was three per number on the materializing path). Same keys, same
      // materialization, same conditional epoch bump.
      Integer key = Integer.valueOf(fd);
      Integer fromKey = Integer.valueOf(fromFd);
      Long desc = OPEN.get(fromKey);
      if (desc == null) {
        desc = Long.valueOf(NEXT_DESC.getAndIncrement());
        OPEN.put(fromKey, desc);
        SEEN.put(fromKey, Boolean.TRUE);
      }
      Long prev = OPEN.get(key);
      OPEN.put(key, desc);
      SEEN.put(key, Boolean.TRUE);
      // Epoch bumps only when the target's recorded description
      // actually changes. Same-description re-alias (including the
      // dup2(x, x) kernel no-op) is a semantic no-op: waiters
      // survive. Unknown-source materialization never bumps the
      // source (its open file never changed).
      // W311: a self-alias (dup2(x,x)) is a kernel no-op by definition --
      // never bump its epoch or release its lock, even when the source was
      // unknown and materialized above (prev then reads back equal, but
      // the identity check keeps the no-op robust to reordering).
      if (fd != fromFd && !desc.equals(prev)) {
        // D-143: dup2 closes the target first (releasing its lock), so a
        // meaning-changed target must not retain the old file's hold.
        FD_TO_LOCK.remove(key);
        bumpEpochLocked(fd);
      }
    }
  }

  /**
   * Record that {@code fd} is a freshly opened file description (after a
   * successful {@code open(2)} via {@link PosixFdOps}). An open creates a
   * new open file description, never an alias, so the entry takes a fresh
   * description id. A recycled number replaces any prior entry (matching
   * the kernel, which hands out the lowest free number), drops any stale
   * lock hold for the old file (D-143: close releases locks), and bumps
   * the epoch (the number's meaning changed). Trusted in-package callers
   * only ({@link PosixFdOps}, under {@link #lifecycleLock}). See Note
   * [W250 Fcntl Open] in PosixFdOps.
   */
  static void noteOpened(int fd) {
    refuseNegativeFd(fd, "PosixFdTable.noteOpened");
    synchronized (LIFECYCLE) {
      Integer key = Integer.valueOf(fd);
      OPEN.put(key, Long.valueOf(NEXT_DESC.getAndIncrement()));
      SEEN.put(key, Boolean.TRUE);
      FD_TO_LOCK.remove(key);
      bumpEpochLocked(fd);
    }
  }

  /**
   * Snapshot of the recorded-open fd numbers {@code >= 3}, observed
   * under {@link #lifecycleLock} so no close/dup/open commit can split
   * the read. Host-only descriptors the RTS never opened (JDK jar,
   * selector, and socket machinery, {@code kqueue()} in
   * {@code FdWaitOps}) are absent by construction: spawn inheritance
   * treats absence as ineligible, the safe direction.
   * Same-package spawn owners only.
   */
  static java.util.Set<Integer> openRecordedFdsAtLeast3() {
    synchronized (LIFECYCLE) {
      java.util.Set<Integer> out = new java.util.HashSet<>();
      for (Integer fd : OPEN.keySet()) {
        if (fd.intValue() >= 3) {
          out.add(fd);
        }
      }
      return out;
    }
  }

  /**
   * True only when {@code fd} was explicitly recorded closed and not
   * re-aliased since. Unknown fds (never recorded) answer false: the
   * caller must consult the kernel. This is the closed-bit read the
   * coordinator wires into the existing fd helpers. Observed under
   * {@link #lifecycleLock} so it never splits an in-flight
   * kernel+mirror commit.
   */
  static boolean isKnownClosed(int fd) {
    synchronized (LIFECYCLE) {
      // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
      // PosixFdOps}): one shared box and one fused open-then-seen read
      // (was a box plus a second box inside the helper). Absent from the
      // open map means closed-or-unknown; the seen map tells them apart.
      Integer key = Integer.valueOf(fd);
      return OPEN.get(key) == null && SEEN.containsKey(key);
    }
  }

  /**
   * Test-only reset of one fd entry. Same-package checks only. W185-06:
   * also drops the fd's lock hold, so a forgotten fd never retains a
   * stale lock that a later close/dup2 would have released.
   */
  static void forgetForTest(int fd) {
    synchronized (LIFECYCLE) {
      OPEN.remove(Integer.valueOf(fd));
      SEEN.remove(Integer.valueOf(fd));
      EPOCH.remove(Integer.valueOf(fd));
      FD_TO_LOCK.remove(Integer.valueOf(fd));
    }
  }

  /**
   * The per-fd mutation epoch, or -1 when no mutation was ever
   * recorded for that fd number (Goal 0024 fd-wait row):
   * same-package lifecycle owners only. This is a GENERATION
   * counter for close/dup2/reuse detection, never a
   * resource-routing identity (validity always consults the
   * kernel via poll). Any change invalidates an in-flight wait;
   * there is no unknown-to-recorded adoption (materialization
   * never bumps, so -1 is simply the starting generation).
   * Observed under {@link #lifecycleLock}.
   */
  static long incarnationOf(int fd) {
    synchronized (LIFECYCLE) {
      Long epoch = EPOCH.get(Integer.valueOf(fd));
      return epoch == null ? -1L : epoch.longValue();
    }
  }

  /**
   * The recorded open-description id, or -1 when closed-or-unknown.
   * Same-package checks only. Test-only mirror label: not an authoritative
   * resource-routing identity.
   */
  static long describeForTest(int fd) {
    synchronized (LIFECYCLE) {
      Long desc = OPEN.get(Integer.valueOf(fd));
      return desc == null ? -1L : desc.longValue();
    }
  }

  /** One recorded lock: (dev, ino) identity plus writer/shared mode. */
  private record FileLock(long dev, long ino, boolean forWriting) {}

  /** Active (dev, ino) -> lock holders count is derived from FD_TO_LOCK. */
  private static final ConcurrentHashMap<Integer, FileLock> FD_TO_LOCK =
      new ConcurrentHashMap<>();

  /**
   * D-129: the GHC RTS {@code lockFile}/{@code unlockFile} rows
   * ({@code rts/FileLock.c}): in-process reader/writer tracking matching
   * {@code lockFile}/{@code unlockFile} semantics. Locks are keyed by
   * {@code (dev, ino)}: exclusive when {@code forWriting != 0}, shared when
   * {@code forWriting == 0}. {@code fd -> (dev, ino, forWriting)} lets
   * {@link #unlockFile} find the lock recorded by {@link #lockFile}.
   *
   * <p>{@code lockFile} returns 0 on success (records the lock), -1 on a
   * conflicting lock on {@code (dev, ino)} held by a different entry
   * (exclusive conflicts with anything, shared conflicts only with
   * exclusive). Relocking an already-locked {@code fd} onto a different
   * {@code (dev, ino)} is refused (-1, D-143) and keeps the original hold;
   * closing or re-aliasing the {@code fd} releases its lock. {@code
   * unlockFile} removes the {@code fd} lock and returns 0, or 1 when {@code
   * fd} was not locked. Neither touches errno.
   */
  public static int lockFile(int fd, long dev, long ino, int forWriting) {
    // W311: a negative fd names no open file; fail closed (-1) instead of
    // recording a lock no close/recycle can ever release by number reuse.
    if (fd < 0) {
      return -1;
    }
    boolean wantWrite = forWriting != 0;
    synchronized (LIFECYCLE) {
      FileLock existing = FD_TO_LOCK.get(Integer.valueOf(fd));
      if (existing != null) {
        if (existing.dev() == dev && existing.ino() == ino) {
          // D-141: GHC rts/FileLock.c refuses an exclusive request whenever
          // (dev, ino) is already present — even for the same fd — while a
          // shared request succeeds only when nothing exclusive is held.
          if (existing.forWriting() || wantWrite) {
            return -1;
          }
          return 0;
        }
        // D-143: one fd names one open file. Relocking an already-locked fd
        // onto a different (dev, ino) is incoherent (fd reuse without an
        // intervening close/unlock, or mismatched caller identity): refuse
        // and keep the original hold so the first file stays locked.
        return -1;
      }
      for (java.util.Map.Entry<Integer, FileLock> e : FD_TO_LOCK.entrySet()) {
        if (e.getKey().intValue() == fd) {
          continue;
        }
        FileLock other = e.getValue();
        if (other.dev() == dev && other.ino() == ino) {
          if (wantWrite || other.forWriting()) {
            return -1;
          }
        }
      }
      FD_TO_LOCK.put(Integer.valueOf(fd), new FileLock(dev, ino, wantWrite));
      return 0;
    }
  }

  /**
   * D-129: legacy single-arg spelling (fd only). Uses the fd as its own
   * {@code (dev, ino)} so single-arg locks never falsely conflict across
   * fds, while still gating through the same registry as the 4-arg form.
   *
   * <p>W185-06: an id outside the int32 fd lane cannot name a registry
   * key (every key is an {@code int} fd), so it fails closed with -1
   * instead of recording under a truncated alias of a live fd.
   */
  public static int lockFile(long id) {
    if (id != (long) (int) id) {
      return -1;
    }
    int fd = (int) id;
    return lockFile(fd, (long) fd, (long) fd, 0);
  }

  /**
   * W185-06: an id outside the int32 fd lane can match no registry key,
   * so it reports not-locked (1) instead of truncating and releasing a
   * live fd's hold.
   */
  public static int unlockFile(long id) {
    if (id != (long) (int) id || id < 0) {
      return 1;
    }
    synchronized (LIFECYCLE) {
      FileLock removed = FD_TO_LOCK.remove(Integer.valueOf((int) id));
      return removed != null ? 0 : 1;
    }
  }

  /** Test-only reset of the lock registry. Same-package checks only. */
  static void resetLocksForTest() {
    synchronized (LIFECYCLE) {
      FD_TO_LOCK.clear();
    }
  }
}
