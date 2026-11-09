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
    synchronized (LIFECYCLE) {
      OPEN.remove(Integer.valueOf(fd));
      SEEN.put(Integer.valueOf(fd), Boolean.TRUE);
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
    synchronized (LIFECYCLE) {
      Long desc = OPEN.get(Integer.valueOf(fromFd));
      if (desc == null) {
        desc = Long.valueOf(NEXT_DESC.getAndIncrement());
        OPEN.put(Integer.valueOf(fromFd), desc);
        SEEN.put(Integer.valueOf(fromFd), Boolean.TRUE);
      }
      Long prev = OPEN.get(Integer.valueOf(fd));
      OPEN.put(Integer.valueOf(fd), desc);
      SEEN.put(Integer.valueOf(fd), Boolean.TRUE);
      // Epoch bumps only when the target's recorded description
      // actually changes. Same-description re-alias (including the
      // dup2(x, x) kernel no-op) is a semantic no-op: waiters
      // survive. Unknown-source materialization never bumps the
      // source (its open file never changed).
      if (!desc.equals(prev)) {
        bumpEpochLocked(fd);
      }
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
      return !OPEN.containsKey(Integer.valueOf(fd)) && touched(fd);
    }
  }

  private static boolean touched(int fd) {
    return SEEN.containsKey(Integer.valueOf(fd));
  }

  /** Test-only reset of one fd entry. Same-package checks only. */
  static void forgetForTest(int fd) {
    synchronized (LIFECYCLE) {
      OPEN.remove(Integer.valueOf(fd));
      SEEN.remove(Integer.valueOf(fd));
      EPOCH.remove(Integer.valueOf(fd));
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

  /**
   * The GHC RTS {@code unlockFile} row ({@code rts/FileLock.c:116-145},
   * {@code ccall unsafe (Word64,void#)->int32}): the proven-disabled body
   * for this profile, in the {@link LibdwDisabled} style.
   *
   * <p>Pinned C: {@code unlockFile(id)} looks {@code id} up in the RTS
   * {@code key_hash}; absent returns 1 ("normal: we didn't know whether
   * this FD referred to a locked file"), present unlinks and returns 0.
   * The body never sets errno. The Haskell caller ({@code release},
   * FD.hs:411) discards the result.
   *
   * <p>Proof that the absent branch always applies here:
   * <ol>
   *   <li>{@code initFileLocking} allocates empty tables; our equivalent
   *   starts empty (there is no lock table at all).</li>
   *   <li>The only {@code key_hash} inserters in the pinned tree are the
   *   two sites inside {@code lockFile} ({@code rts/FileLock.c:97,108});
   *   {@code key_hash} appears nowhere else as an insert target.</li>
   *   <li>{@code lockFile} has no admission row in this profile, so no
   *   executed path can insert: a statically reachable {@code lockFile}
   *   site (the {@code mkFD} regular-file branch, FD.hs:328) refuses
   *   loudly before any state change instead of inserting silently.</li>
   * </ol>
   * Hence every executed {@code unlockFile} takes the absent branch:
   * return 1, errno preserved. Stdio strengthens this for Hello: stdio
   * FDs are constants ({@code stdFD 0/1/2}, FD.hs:384-387), never passed
   * through {@code mkFD} locking.
   *
   * <p>CONDITIONAL: if a later goal admits {@code lockFile}, this method
   * must be replaced by a real registry honouring the
   * single-writer/multi-reader counts; the constant would then diverge
   * observably (locked fds must return 0 and gate later locks).
   *
   * @param id the lock key (the fd number in every Haskell call site);
   *     ignored, like the disabled libdw pointer arguments
   * @return 1, errno preserved
   */
  public static int unlockFile(long id) {
    // `id` is deliberately ignored (see the proof above): any Word64 id
    // takes the absent branch. No errno touch: the C body never sets it.
    return 1;
  }

  /**
   * The GHC RTS {@code lockFile} row ({@code rts/FileLock.c}): D-129.
   * {@code lockFile} has no admission row in this profile, so no executed
   * path can insert into the (absent) lock table: a reachable call
   * refuses loudly before any state change instead of reporting locked
   * success. Consistent with {@link #unlockFile}, which always takes the
   * absent branch (returns 1) because no lock was ever recorded.
   *
   * @param id the lock key (the fd number in every Haskell call site)
   * @return never returns normally
   * @throws IllegalStateException always: the loud refusal
   */
  public static int lockFile(long id) {
    throw new IllegalStateException(
        "REFUSED: lockFile has no admission row in this profile (id " + id + ")");
  }
}
