// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;

/**
 * Safe (capability-releasing) libc {@code *_r} user/group database legs for
 * pinned unix-2.8.8.0 {@code System.Posix.User} / {@code .ByteString}:
 * {@code getpwnam_r}, {@code getpwuid_r}, {@code getgrnam_r} and
 * {@code getgrgid_r} (pinned capi safe rows, result rep int32; the Haskell
 * enumeration legs {@code getpwent}/{@code setpwent}/{@code endpwent} and
 * {@code getgrent}/{@code setgrent}/{@code endgrent} ride the same lane
 * behind owned snapshots, see Note [Enumeration snapshot legs]). The Haskell
 * allocation discipline is {@code allocaBytes sizeof(struct)} for the entry
 * plus {@code doubleAllocWhileERANGE} over a caller buffer, and
 * {@code unpackUserEntry}/{@code unpackGroupEntry} then peek the entry).
 *
 * <p>Every facade queues on the safe-io lane via
 * {@link SafeIoOps#submitNative(Fiber, SafeIoOps.NativeJob)} — never inline
 * on the capability. The facade preflights in memory only and acquires a
 * {@link NativeOpLease} span over every pointer argument before submit
 * (entry struct bytes, exactly {@code buflen} buffer bytes, the 8-byte
 * result cell, and the remaining name span; a STATIC name needs no lease,
 * its immutable bytes riding the strong Addr edge). A preflight refusal
 * releases every lease acquired so far and faults the fiber; a submitted
 * job owns its leases and {@link UserDbJob#release()} drops them at settle
 * (SafeIoOps takes ownership of the job even on its own refusal).
 *
 * <p>The worker runs the genuine libc downcall off-capability (JDK 25 FFM,
 * explicit {@code libraryLookup} over {@link PosixLibcLookup#candidates()}
 * only). The {@code *_r} functions return 0 on success — with {@code *result}
 * set to the caller entry, or to NULL when no entry exists — and return the
 * error number directly on failure (ERANGE for a short buffer). The pinned
 * doubleAllocWhileERANGE tests rc directly and retries on ERANGE.
 * Preserve that number. A -1 here would skip the retry. No user or group information is ever
 * printed or read back here: the entry bytes stay in the caller's spans.
 *
 * <p>Pointer following: on a found entry the libc-written words are raw
 * native pointers into the leased buffer span (passwd string fields; group
 * name/password, the {@code gr_mem} array pointer, and each {@code gr_mem}
 * element). Raw words alone are naked pointers {@link Addr#readAddrOff}
 * refuses, so after a successful call the job resolves every such word
 * against the leased spans and re-publishes it through
 * {@link NativePointerStoreOps#writeAddrOffAt}, which stores the identical
 * bits and registers the span pointer cell. The {@code *result} cell is
 * registered the same way. A word resolving outside every leased span, a
 * {@code *result} naming anything but the caller entry, or an unterminated
 * {@code gr_mem} array is a structural refusal (unchecked exception from
 * {@code run()}), never a naked-pointer handoff.
 *
 * <p>Note [Native passwd layout]. Darwin adds pw_change, pw_class and
 * pw_expire. Passing a glibc-sized span to Darwin would permit a 24-byte
 * overwrite and treating pw_change as a pointer. Both place the 32-bit
 * uid and gid at offsets 16 and 20.
 * {@code struct group} is 32 bytes with {@code gr_name} at 0,
 * {@code gr_passwd} at 8, {@code gr_gid} int32 at 16 and {@code gr_mem} at
 * 24. Raw pointer words are read with the RTS little-endian load, matching
 * the pinned LE profiles.
 */
public final class PosixUserDbOps {
  private PosixUserDbOps() {}

  private static final boolean DARWIN = PosixLibcLookup.isDarwinOs(System.getProperty("os.name", ""));
  static final long PASSWD_SIZE = DARWIN ? 72L : 48L;
  /** {@code sizeof(struct group)} on both pinned LP64 profiles. */
  static final long GROUP_SIZE = 32L;

  // struct passwd field offsets (pinned LP64).
  private static final long PW_NAME = 0L;
  private static final long PW_PASSWD = 8L;
  private static final long PW_GECOS = DARWIN ? 40L : 24L;
  private static final long PW_DIR = DARWIN ? 48L : 32L;
  private static final long PW_SHELL = DARWIN ? 56L : 40L;

  // struct group field offsets (pinned LP64).
  private static final long GR_NAME = 0L;
  private static final long GR_PASSWD = 8L;
  private static final long GR_MEM = 24L;

  /** Which pinned {@code *_r} call a {@link UserDbJob} runs. */
  enum Kind {
    PWNAM("getpwnam_r"),
    PWUID("getpwuid_r"),
    GRNAM("getgrnam_r"),
    GRGID("getgrgid_r");

    final String symbol;

    Kind(String symbol) {
      this.symbol = symbol;
    }

    boolean byName() {
      return this == PWNAM || this == GRNAM;
    }

    boolean isPasswd() {
      return this == PWNAM || this == PWUID;
    }

    long structSize() {
      return isPasswd() ? PASSWD_SIZE : GROUP_SIZE;
    }
  }

  /**
   * Safe {@code getpwnam_r(name, pwd, buf, buflen, result)} leg: queue only.
   * Returns {@link Abi#BLOCK} (parked; the int32 status lands in {@code w[0]}
   * at owner apply, with the found entry or NULL in the caller's
   * result cell), or
   * {@link Abi#FAULT} (loud structural refusal before any park).
   */
  public static int getpwnam_rSafe(Fiber f, Addr name, Addr pwd, Addr buf, long buflen, Addr result) {
    return submit(f, Kind.PWNAM, 0L, name, pwd, buf, buflen, result, "getpwnam_rSafe");
  }

  /** Safe {@code getpwuid_r(uid, pwd, buf, buflen, result)} leg; same contract as {@link #getpwnam_rSafe}. */
  public static int getpwuid_rSafe(Fiber f, long uid, Addr pwd, Addr buf, long buflen, Addr result) {
    return submit(f, Kind.PWUID, uid, null, pwd, buf, buflen, result, "getpwuid_rSafe");
  }

  /** Safe {@code getgrnam_r(name, grp, buf, buflen, result)} leg; same contract as {@link #getpwnam_rSafe}. */
  public static int getgrnam_rSafe(Fiber f, Addr name, Addr grp, Addr buf, long buflen, Addr result) {
    return submit(f, Kind.GRNAM, 0L, name, grp, buf, buflen, result, "getgrnam_rSafe");
  }

  /** Safe {@code getgrgid_r(gid, grp, buf, buflen, result)} leg; same contract as {@link #getpwnam_rSafe}. */
  public static int getgrgid_rSafe(Fiber f, long gid, Addr grp, Addr buf, long buflen, Addr result) {
    return submit(f, Kind.GRGID, gid, null, grp, buf, buflen, result, "getgrgid_rSafe");
  }

  // Note [Enumeration snapshot legs]
  // Pinned unix-2.8.8.0 ccall safe rows (ff48.tsv): getpwent/getgrent
  // result rep [addr], setpwent/endpwent/setgrent/endgrent result rep [].
  // The C functions return pointers into libc static storage that the
  // next enumeration call (or set/end) overwrites, so handing the raw
  // pointer to the guest would be a naked pointer into storage this
  // process does not own. Each get*ent job therefore copies the whole
  // entry -- struct words verbatim (uid/gid int32 bits included), every
  // char* string bounded, and for groups the gr_mem array with every
  // member string -- into one fresh owned NativeSegment, registers
  // each pointer cell through NativePointerStoreOps, and stages only
  // the snapshot Addr. Snapshots are retained per family (owned
  // lifetimes, capped; set/end invalidate, exactly like the C
  // storage-reuse contract), and one lock per family serializes the
  // downcall plus copy across the four safe-io workers. No user or
  // group record is ever printed or read back here.

  /** Safe {@code getpwent()} leg: queue only; snapshot or nullAddr at EOF. */
  public static int getpwentSafe(Fiber f) {
    return SafeIoOps.submitNative(f, new IterJob(true, "getpwentSafe"));
  }

  /** Safe {@code setpwent()} leg: queue only; rewinds and invalidates snapshots. */
  public static int setpwentSafe(Fiber f) {
    return SafeIoOps.submitNative(f, new VoidIterJob(true, true, "setpwentSafe"));
  }

  /** Safe {@code endpwent()} leg: queue only; invalidates snapshots. */
  public static int endpwentSafe(Fiber f) {
    return SafeIoOps.submitNative(f, new VoidIterJob(true, false, "endpwentSafe"));
  }

  /** Safe {@code getgrent()} leg: queue only; snapshot or nullAddr at EOF. */
  public static int getgrentSafe(Fiber f) {
    return SafeIoOps.submitNative(f, new IterJob(false, "getgrentSafe"));
  }

  /** Safe {@code setgrent()} leg: queue only; rewinds and invalidates snapshots. */
  public static int setgrentSafe(Fiber f) {
    return SafeIoOps.submitNative(f, new VoidIterJob(false, true, "setgrentSafe"));
  }

  /** Safe {@code endgrent()} leg: queue only; invalidates snapshots. */
  public static int endgrentSafe(Fiber f) {
    return SafeIoOps.submitNative(f, new VoidIterJob(false, false, "endgrentSafe"));
  }

  private static int submit(
      Fiber f, Kind kind, long id, Addr name, Addr entry, Addr buf, long buflen,
      Addr result, String facade) {
    if (f == null) {
      throw new NullPointerException("PosixUserDbOps fiber");
    }
    List<NativeOpLease> leases = new ArrayList<>(4);
    try {
      if (!kind.byName() && id != (id & 0xFFFF_FFFFL)) {
        throw refuse(facade, "id " + id + " outside the uint32 lane");
      }
      if (buflen < 0L) {
        throw refuse(facade, "buflen " + buflen + " is negative");
      }
      if (kind.byName()) {
        leaseName(name, leases, facade);
      }
      leaseWritable(entry, kind.structSize(), "entry", leases, facade);
      leaseWritable(buf, buflen, "buffer", leases, facade);
      leaseWritable(result, Long.BYTES, "result", leases, facade);
    } catch (IllegalStateException e) {
      for (NativeOpLease lease : leases) {
        lease.release();
      }
      return f.fault(e.getMessage());
    }
    UserDbJob job = new UserDbJob(kind, id, name, entry, buf, buflen, result, leases, facade);
    return SafeIoOps.submitNative(f, job);
  }

  /** Cold structural refusal with the stable {@code REFUSED:} prefix. */
  private static IllegalStateException refuse(String facade, String detail) {
    return new IllegalStateException("REFUSED: PosixUserDbOps " + facade + " " + detail);
  }

  /** Lease the remaining span of a by-name C string, or take a STATIC name unleased. */
  private static void leaseName(Addr name, List<NativeOpLease> leases, String facade) {
    if (name == null) {
      throw refuse(facade, "with null name Addr");
    }
    if (name.profile() == Addr.Profile.NATIVE) {
      leases.add(NativeOpLease.acquireSpan(name, remainingSpan(name, "name", facade)));
    } else if (name.profile() != Addr.Profile.STATIC) {
      throw refuse(facade, "name address has unsupported profile " + name.profile());
    }
  }

  /** Require a writable NATIVE span of {@code count} bytes and lease exactly it. */
  private static void leaseWritable(
      Addr a, long count, String what, List<NativeOpLease> leases, String facade) {
    NativeSegment seg = writableSeg(a, what, facade);
    long size = seg.byteSize();
    if (a.token < 0L
        || Long.compareUnsigned(a.token, size) > 0
        || Long.compareUnsigned(count, size - a.token) > 0) {
      throw refuse(facade, what + " span " + Long.toUnsignedString(a.token) + "+"
          + Long.toUnsignedString(count) + " over segment of " + size);
    }
    leases.add(NativeOpLease.acquireSpan(a, count));
  }

  private static NativeSegment writableSeg(Addr a, String what, String facade) {
    if (a == null) {
      throw refuse(facade, "with null " + what + " Addr");
    }
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuse(facade, what + " owner closed or missing");
    }
    if (seg.segment().isReadOnly()) {
      throw refuse(facade, what + " target is read-only");
    }
    return seg;
  }

  /** Remaining span {@code [offset, segment size)} of a NATIVE Addr. */
  private static long remainingSpan(Addr a, String what, String facade) {
    if (a == null) {
      throw refuse(facade, "with null " + what + " Addr");
    }
    if (!(a.owner instanceof NativeSegment seg)) {
      throw refuse(facade, what + " address is not a NATIVE Addr");
    }
    long offset = a.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw refuse(facade, what + " offset " + Long.toUnsignedString(offset)
          + " over segment of " + size);
    }
    return size - offset;
  }

  // Note [UserDbJob pointer registration]
  // The *_r entry points leave raw native pointer words in the struct (and,
  // for groups, in the gr_mem array inside the caller buffer). Those words
  // must become registered span pointers before any guest readAddrOff can
  // legally follow them, so run() resolves each word against the leased
  // spans (buffer first, then entry, then name) and republishes it through
  // NativePointerStoreOps, which stores the identical bits and registers
  // the cell atomically. A word outside every leased span refuses
  // structurally: handing it out would be a naked pointer.

  /**
   * One queued {@code *_r} call. Holds no {@link Fiber} and no guest objects:
   * only the leased {@link Addr} spans, the id/buflen lanes, and the leases
   * themselves, dropped by {@link #release()} at settle. Package-private so
   * checks can drive {@link #run()} directly without a scheduler.
   */
  static final class UserDbJob implements SafeIoOps.NativeJob {
    private final Kind kind;
    private final long id;
    private final Addr name;
    private final Addr entry;
    private final Addr buf;
    private final long buflen;
    private final Addr result;
    private final List<NativeOpLease> leases;
    private final String facade;
    private boolean released;

    UserDbJob(
        Kind kind, long id, Addr name, Addr entry, Addr buf, long buflen,
        Addr result, List<NativeOpLease> leases, String facade) {
      this.kind = kind;
      this.id = id;
      this.name = name;
      this.entry = entry;
      this.buf = buf;
      this.buflen = buflen;
      this.result = result;
      this.leases = leases;
      this.facade = facade;
    }


    /** Drop every lease acquired for this job (idempotent). */
    @Override
    public void release() {
      if (released) {
        return;
      }
      released = true;
      for (NativeOpLease lease : leases) {
        lease.release();
      }
    }

    /**
     * Run the genuine libc downcall on the worker. Returns 0 on success
     * (found or not-found according to the result cell), or the libc
     * error number. Unchecked IllegalStateException is the structural
     * refusal channel (unbound symbol, bad name bytes, naked pointer).
     */
    @Override
    @SuppressWarnings("restricted")
    public long run() {
      MethodHandle handle = handleFor(kind, facade);
      NativeSegment bufSeg = (NativeSegment) buf.owner;
      NativeSegment entrySeg = (NativeSegment) entry.owner;
      NativeSegment resultSeg = (NativeSegment) result.owner;
      try (Arena arena = Arena.ofConfined()) {
        MemorySegment nameSlice = kind.byName() ? nameSlice(arena) : MemorySegment.NULL;
        MemorySegment entrySlice = entrySeg.segment().asSlice(entry.token, kind.structSize());
        MemorySegment bufSlice = bufSeg.segment().asSlice(buf.token, buflen);
        MemorySegment resultSlice = resultSeg.segment().asSlice(result.token, Long.BYTES);
        int rc;
        try {
          rc = switch (kind) {
            case PWNAM -> (int) handle.invokeExact(nameSlice, entrySlice, bufSlice, buflen, resultSlice);
            case PWUID -> (int) handle.invokeExact((int) id, entrySlice, bufSlice, buflen, resultSlice);
            case GRNAM -> (int) handle.invokeExact(nameSlice, entrySlice, bufSlice, buflen, resultSlice);
            case GRGID -> (int) handle.invokeExact((int) id, entrySlice, bufSlice, buflen, resultSlice);
          };
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return DeviceErrno.EINTR;
        } catch (IllegalStateException e) {
          throw e;
        } catch (Throwable e) {
          throw new IllegalStateException(
              "REFUSED: PosixUserDbOps " + facade + " downcall failed: " + e, e);
        }
        if (rc != 0) {
          // *_r returns the error number itself (ERANGE on a short buffer).
          return rc;
        }
        long resultBits = resultSeg.getLong(result.token);
        if (resultBits == 0L) {
          NativePointerStoreOps.writeAddrOff(result, 0L, Addr.nullAddr());
          return 0L;
        }
        Addr found = resolve(resultBits, entrySeg, entry.token, kind.structSize(), "result");
        if (found.owner != entry.owner || found.token != entry.token) {
          throw refuse(facade, "result pointer does not name the caller entry");
        }
        NativePointerStoreOps.writeAddrOffAt(result, 0L, found);
        if (kind.isPasswd()) {
          registerPasswd(found);
        } else {
          registerGroup(found);
        }
        return 0L;
      }
    }

    /** Bounded NUL-terminated name slice for the downcall; refuses a missing NUL. */
    @SuppressWarnings("restricted")
    private MemorySegment nameSlice(Arena arena) {
      if (name.profile() == Addr.Profile.STATIC) {
        byte[] payload = name.staticPayload();
        int len = nulWithin(payload, 0, payload.length);
        if (len < 0) {
          throw refuse(facade, "name has no NUL in its static bytes");
        }
        MemorySegment copy = arena.allocate((long) len + 1L, 1);
        for (int i = 0; i <= len; i++) {
          copy.set(ValueLayout.JAVA_BYTE, i, payload[i]);
        }
        return copy;
      }
      NativeSegment nameSeg = (NativeSegment) name.owner;
      if (nameSeg.isClosed()) {
        throw refuse(facade, "name owner closed or missing");
      }
      MemorySegment mem = nameSeg.segment();
      long remaining = nameSeg.byteSize() - name.token;
      long len = -1L;
      for (long i = 0L; i < remaining; i++) {
        if (mem.get(ValueLayout.JAVA_BYTE, name.token + i) == 0) {
          len = i;
          break;
        }
      }
      if (len < 0L) {
        throw refuse(facade, "name has no NUL in " + remaining + " bytes");
      }
      name.refuseIfLiftedIntersect("PosixUserDbOps " + facade, name.token, len + 1L);
      return mem.asSlice(name.token, len + 1L);
    }

    private static int nulWithin(byte[] bytes, int from, int to) {
      for (int i = from; i < to; i++) {
        if (bytes[i] == 0) {
          return i;
        }
      }
      return -1;
    }

    private void registerPasswd(Addr found) {
      registerField(found, PW_NAME);
      registerField(found, PW_PASSWD);
      if (DARWIN) {
        registerField(found, 32L); // pw_class
      }
      registerField(found, PW_GECOS);
      registerField(found, PW_DIR);
      registerField(found, PW_SHELL);
    }

    private void registerGroup(Addr found) {
      registerField(found, GR_NAME);
      registerField(found, GR_PASSWD);
      Addr mem = registerField(found, GR_MEM);
      if (mem.profile() != Addr.Profile.NATIVE) {
        return;
      }
      if (mem.owner != buf.owner || mem.token < buf.token || mem.token >= buf.token + buflen) {
        throw refuse(facade, "gr_mem pointer is outside the buffer span");
      }
      // The gr_mem array lives inside the leased buffer span, NULL-terminated.
      NativeSegment bufSeg = (NativeSegment) buf.owner;
      long memOff = mem.token - buf.token;
      long maxElems = (buflen - memOff) / Long.BYTES;
      for (long i = 0L; i < maxElems; i++) {
        long bits = bufSeg.getLong(buf.token + memOff + i * Long.BYTES);
        if (bits == 0L) {
          NativePointerStoreOps.writeAddrOffAt(mem, i * Long.BYTES, Addr.nullAddr());
          return;
        }
        Addr target = resolve(bits, bufSeg, buf.token, buflen, "gr_mem element");
        NativePointerStoreOps.writeAddrOffAt(mem, i * Long.BYTES, target);
      }
      throw refuse(facade, "gr_mem has no NULL terminator within the buffer span");
    }

    /**
     * Resolve one raw pointer word at {@code fieldOff} of {@code found} and
     * register it; returns the target Addr, or nullAddr for a NULL word
     * (registered as an explicit zero cell).
     */
    private Addr registerField(Addr found, long fieldOff) {
      NativeSegment entrySeg = (NativeSegment) found.owner;
      long bits = entrySeg.getLong(found.token + fieldOff);
      if (bits == 0L) {
        NativePointerStoreOps.writeAddrOffAt(found, fieldOff, Addr.nullAddr());
        return Addr.nullAddr();
      }
      Addr target = resolveAny(bits, "entry field at +" + fieldOff);
      NativePointerStoreOps.writeAddrOffAt(found, fieldOff, target);
      return target;
    }

    /** Resolve raw bits inside one leased span, or refuse as a naked pointer. */
    private Addr resolve(long bits, NativeSegment seg, long spanToken, long spanLen, String what) {
      long off = bits - seg.baseAddress();
      if (off >= spanToken && off - spanToken < spanLen) {
        return seg.addr(off);
      }
      throw refuse(facade, what + " pointer resolves outside its leased span");
    }

    /** Resolve raw bits against buffer, then entry, then name leased spans. */
    private Addr resolveAny(long bits, String what) {
      NativeSegment bufSeg = (NativeSegment) buf.owner;
      long bufOff = bits - bufSeg.baseAddress();
      if (bufOff >= buf.token && bufOff - buf.token < buflen) {
        return bufSeg.addr(bufOff);
      }
      NativeSegment entrySeg = (NativeSegment) entry.owner;
      long entryOff = bits - entrySeg.baseAddress();
      if (entryOff >= entry.token && entryOff - entry.token < kind.structSize()) {
        return entrySeg.addr(entryOff);
      }
      if (kind.byName() && name != null && name.profile() == Addr.Profile.NATIVE
          && name.owner instanceof NativeSegment nameSeg) {
        long nameOff = bits - nameSeg.baseAddress();
        long nameLen = nameSeg.byteSize() - name.token;
        if (nameOff >= name.token && nameOff - name.token < nameLen) {
          return nameSeg.addr(nameOff);
        }
      }
      throw refuse(facade, what + " pointer is a naked pointer outside every leased span");
    }
  }

  // ---- Enumeration snapshot legs (See Note [Enumeration snapshot legs]) ----

  private static final Object PW_ITER_LOCK = new Object();
  private static final Object GR_ITER_LOCK = new Object();
  private static final ArrayDeque<NativeSegment> PW_RETAINED = new ArrayDeque<>();
  private static final ArrayDeque<NativeSegment> GR_RETAINED = new ArrayDeque<>();
  private static final int MAX_RETAINED_SNAPSHOTS = 16;
  private static final long MAX_FIELD_BYTES = 4096L;
  private static final long MAX_MEMBERS = 4096L;
  private static final long MAX_SNAPSHOT_BYTES = 1L << 20;

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();

  private static Object iterLock(boolean passwd) {
    return passwd ? PW_ITER_LOCK : GR_ITER_LOCK;
  }

  private static ArrayDeque<NativeSegment> retained(boolean passwd) {
    return passwd ? PW_RETAINED : GR_RETAINED;
  }

  /** Retained snapshot count (balance probe for checks); caller holds the family lock. */
  static int retainedSnapshotCountForTest(boolean passwd) {
    synchronized (iterLock(passwd)) {
      return retained(passwd).size();
    }
  }

  private static void retainLocked(boolean passwd, NativeSegment seg) {
    ArrayDeque<NativeSegment> held = retained(passwd);
    held.addLast(seg);
    while (held.size() > MAX_RETAINED_SNAPSHOTS) {
      closeQuietly(held.removeFirst());
    }
  }

  private static void invalidateLocked(boolean passwd) {
    ArrayDeque<NativeSegment> held = retained(passwd);
    while (!held.isEmpty()) {
      closeQuietly(held.removeFirst());
    }
  }

  private static void closeQuietly(NativeSegment seg) {
    try {
      seg.close();
    } catch (RuntimeException ignored) {
      // Already closed; the retained deque is authoritative.
    }
  }

  /**
   * One queued {@code getpwent}/{@code getgrent} call. Holds no Fiber, no
   * leases and no guest objects: the snapshot segment passes to the
   * per-family retained deque at success ({@link #release()} is therefore
   * a no-op and never closes a handed-out snapshot). Returns 0 with the
   * snapshot (or nullAddr at EOF, errno cell preserved so the caller's
   * resetErrno reads EOF), -1 with the captured errno on native error.
   */
  static final class IterJob implements SafeIoOps.NativeJob {
    private final boolean passwd;
    private final String facade;
    private volatile Addr joinedResult = Addr.nullAddr();

    IterJob(boolean passwd, String facade) {
      this.passwd = passwd;
      this.facade = facade;
    }

    @Override
    public Addr resultAddr() {
      return joinedResult;
    }

    @Override
    public void release() {
      // No leases; snapshot ownership already passed to the retained deque.
    }

    @Override
    @SuppressWarnings("restricted")
    public long run() {
      synchronized (iterLock(passwd)) {
        try (Arena arena = Arena.ofConfined()) {
          MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
          clearWorkerErrno(facade);
          MemorySegment ptr =
              (MemorySegment) iterHandle(passwd, 0, facade).invokeExact(state);
          if (ptr == null || ptr.address() == 0L) {
            int captured = state.get(ValueLayout.JAVA_INT, 0L);
            if (captured != 0) {
              DeviceErrno.set(captured);
              joinedResult = Addr.nullAddr();
              return -1L;
            }
            joinedResult = Addr.nullAddr();
            return 0L;
          }
          joinedResult = passwd ? snapshotPasswd(ptr, facade) : snapshotGroup(ptr, facade);
          return 0L;
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          DeviceErrno.set(DeviceErrno.EINTR);
          joinedResult = Addr.nullAddr();
          return -1L;
        } catch (IllegalStateException e) {
          throw e;
        } catch (Throwable e) {
          throw new IllegalStateException(
              "REFUSED: PosixUserDbOps " + facade + " downcall failed: " + e, e);
        }
      }
    }
  }

  /**
   * One queued {@code setpwent}/{@code endpwent}/{@code setgrent}/
   * {@code endgrent} call (C void): runs the downcall under the family
   * lock, invalidates retained snapshots of that family, returns 0.
   */
  static final class VoidIterJob implements SafeIoOps.NativeJob {
    private final boolean passwd;
    private final boolean starter;
    private final String facade;

    VoidIterJob(boolean passwd, boolean starter, String facade) {
      this.passwd = passwd;
      this.starter = starter;
      this.facade = facade;
    }

    @Override
    @SuppressWarnings("restricted")
    public long run() {
      synchronized (iterLock(passwd)) {
        try {
          iterHandle(passwd, starter ? 1 : 2, facade).invokeExact();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          DeviceErrno.set(DeviceErrno.EINTR);
          return -1L;
        } catch (IllegalStateException e) {
          throw e;
        } catch (Throwable e) {
          throw new IllegalStateException(
              "REFUSED: PosixUserDbOps " + facade + " downcall failed: " + e, e);
        }
        invalidateLocked(passwd);
        return 0L;
      }
    }
  }

  /** Bounded copy of one libc char* (null for C NULL); refuses without a NUL in bound. */
  @SuppressWarnings("restricted")
  private static byte[] copyCString(MemorySegment fieldSeg, String facade, String what) {
    if (fieldSeg == null || fieldSeg.address() == 0L) {
      return null;
    }
    MemorySegment s = fieldSeg.reinterpret(MAX_FIELD_BYTES);
    for (long i = 0L; i < MAX_FIELD_BYTES; i++) {
      if (s.get(ValueLayout.JAVA_BYTE, i) == 0) {
        byte[] bytes = new byte[(int) i];
        for (long j = 0L; j < i; j++) {
          bytes[(int) j] = s.get(ValueLayout.JAVA_BYTE, j);
        }
        return bytes;
      }
    }
    throw refuse(facade, what + " has no NUL within " + MAX_FIELD_BYTES + " bytes");
  }

  private static void putBytes(NativeSegment seg, long off, byte[] bytes) {
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(off + i, bytes[i]);
    }
    seg.setByte(off + bytes.length, (byte) 0);
  }

  // libc owns this fixed-size struct until the next iteration under the database lock.
  @SuppressWarnings("restricted")
  private static Addr snapshotPasswd(MemorySegment ptr, String facade) {
    MemorySegment entry = ptr.reinterpret(PASSWD_SIZE);
    long[] fields = DARWIN
        ? new long[] {PW_NAME, PW_PASSWD, 32L, PW_GECOS, PW_DIR, PW_SHELL}
        : new long[] {PW_NAME, PW_PASSWD, PW_GECOS, PW_DIR, PW_SHELL};
    List<byte[]> strs = new ArrayList<>(fields.length);
    long total = PASSWD_SIZE;
    for (long field : fields) {
      byte[] b = copyCString(entry.get(ValueLayout.ADDRESS, field), facade, "passwd field +" + field);
      strs.add(b);
      if (b != null) {
        total += (long) b.length + 1L;
      }
    }
    if (total > MAX_SNAPSHOT_BYTES) {
      throw refuse(facade, "passwd snapshot over byte cap");
    }
    NativeSegment seg = new NativeSegment(total);
    boolean done = false;
    try {
      seg.setInt(16L, entry.get(ValueLayout.JAVA_INT, 16L));
      seg.setInt(20L, entry.get(ValueLayout.JAVA_INT, 20L));
      Addr base = seg.addr(0L);
      long off = PASSWD_SIZE;
      for (int i = 0; i < fields.length; i++) {
        byte[] b = strs.get(i);
        if (b == null) {
          NativePointerStoreOps.writeAddrOffAt(base, fields[i], Addr.nullAddr());
        } else {
          putBytes(seg, off, b);
          NativePointerStoreOps.writeAddrOffAt(base, fields[i], seg.addr(off));
          off += (long) b.length + 1L;
        }
      }
      retainLocked(true, seg);
      done = true;
      return base;
    } finally {
      if (!done) {
        closeQuietly(seg);
      }
    }
  }

  // libc owns the group and its null-terminated member vector under the same lock.
  @SuppressWarnings("restricted")
  private static Addr snapshotGroup(MemorySegment ptr, String facade) {
    MemorySegment entry = ptr.reinterpret(GROUP_SIZE);
    byte[] name = copyCString(entry.get(ValueLayout.ADDRESS, GR_NAME), facade, "group name");
    byte[] passwd = copyCString(entry.get(ValueLayout.ADDRESS, GR_PASSWD), facade, "group password");
    int gid = entry.get(ValueLayout.JAVA_INT, 16L);
    MemorySegment memSeg = entry.get(ValueLayout.ADDRESS, GR_MEM);
    List<byte[]> members = new ArrayList<>();
    boolean hasMem = memSeg != null && memSeg.address() != 0L;
    if (hasMem) {
      MemorySegment arr = memSeg.reinterpret((MAX_MEMBERS + 1L) * Long.BYTES);
      boolean terminated = false;
      for (long i = 0L; i < MAX_MEMBERS; i++) {
        MemorySegment elem = arr.get(ValueLayout.ADDRESS_UNALIGNED, i * Long.BYTES);
        if (elem.address() == 0L) {
          terminated = true;
          break;
        }
        members.add(copyCString(elem, facade, "group member"));
      }
      if (!terminated) {
        throw refuse(facade, "gr_mem has no NULL terminator within " + MAX_MEMBERS + " elements");
      }
    }
    long arrayOff = GROUP_SIZE;
    long arrayBytes = hasMem ? ((long) members.size() + 1L) * Long.BYTES : 0L;
    long total = GROUP_SIZE + arrayBytes;
    if (name != null) {
      total += (long) name.length + 1L;
    }
    if (passwd != null) {
      total += (long) passwd.length + 1L;
    }
    for (byte[] m : members) {
      total += (long) m.length + 1L;
    }
    if (total > MAX_SNAPSHOT_BYTES) {
      throw refuse(facade, "group snapshot over byte cap");
    }
    NativeSegment seg = new NativeSegment(total);
    boolean done = false;
    try {
      seg.setInt(16L, gid);
      Addr base = seg.addr(0L);
      long off = GROUP_SIZE + arrayBytes;
      if (name == null) {
        NativePointerStoreOps.writeAddrOffAt(base, GR_NAME, Addr.nullAddr());
      } else {
        putBytes(seg, off, name);
        NativePointerStoreOps.writeAddrOffAt(base, GR_NAME, seg.addr(off));
        off += (long) name.length + 1L;
      }
      if (passwd == null) {
        NativePointerStoreOps.writeAddrOffAt(base, GR_PASSWD, Addr.nullAddr());
      } else {
        putBytes(seg, off, passwd);
        NativePointerStoreOps.writeAddrOffAt(base, GR_PASSWD, seg.addr(off));
        off += (long) passwd.length + 1L;
      }
      if (!hasMem) {
        NativePointerStoreOps.writeAddrOffAt(base, GR_MEM, Addr.nullAddr());
      } else {
        NativePointerStoreOps.writeAddrOffAt(base, GR_MEM, seg.addr(arrayOff));
        for (int i = 0; i < members.size(); i++) {
          byte[] m = members.get(i);
          putBytes(seg, off, m);
          NativePointerStoreOps.writeAddrOffAt(base, arrayOff + (long) i * Long.BYTES, seg.addr(off));
          off += (long) m.length + 1L;
        }
        NativePointerStoreOps.writeAddrOffAt(
            base, arrayOff + (long) members.size() * Long.BYTES, Addr.nullAddr());
      }
      retainLocked(false, seg);
      done = true;
      return base;
    } finally {
      if (!done) {
        closeQuietly(seg);
      }
    }
  }

  // Note [Worker errno is zeroed before get*ent]
  // POSIX requires the caller to zero errno before getpwent/getgrent
  // so a NULL result separates EOF (errno still 0) from error. The
  // worker thread is the caller here, so zero its OS errno through
  // the pinned profile accessor (__error on Darwin,
  // __errno_location on Linux/glibc) immediately before the downcall;
  // the captureCallState readback is then the call's own errno, never
  // stale state from an earlier job on the same pooled worker.

  private static volatile MethodHandle errnoLocHandle;

  // The platform errno accessor returns one thread-local C int.
  @SuppressWarnings("restricted")
  private static void clearWorkerErrno(String facade) throws Throwable {
    MethodHandle h = errnoLocHandle;
    if (h == null) {
      synchronized (PosixUserDbOps.class) {
        h = errnoLocHandle;
        if (h == null) {
          String os = System.getProperty("os.name", "");
          String symbol;
          if (PosixLibcLookup.isDarwinOs(os)) {
            symbol = "__error";
          } else if (PosixLibcLookup.isLinuxOs(os)) {
            symbol = "__errno_location";
          } else {
            throw refuse(facade, "has no pinned errno accessor for os.name=" + os);
          }
          h = bindSymbol(symbol, FunctionDescriptor.of(ValueLayout.ADDRESS), false);
          if (h != null) {
            errnoLocHandle = h;
          }
        }
      }
    }
    if (h == null) {
      throw refuse(facade, "has no libc errno accessor binding on this JVM");
    }
    MemorySegment cell = (MemorySegment) h.invokeExact();
    cell.reinterpret(Integer.BYTES).set(ValueLayout.JAVA_INT, 0L, 0);
  }

  // Six slots: op 0 = get*ent, 1 = set*ent, 2 = end*ent, per family.
  private static volatile MethodHandle pwGetHandle;
  private static volatile MethodHandle pwSetHandle;
  private static volatile MethodHandle pwEndHandle;
  private static volatile MethodHandle grGetHandle;
  private static volatile MethodHandle grSetHandle;
  private static volatile MethodHandle grEndHandle;

  @SuppressWarnings("restricted")
  private static MethodHandle iterHandle(boolean passwd, int op, String facade) {
    MethodHandle h =
        passwd
            ? (op == 0 ? pwGetHandle : op == 1 ? pwSetHandle : pwEndHandle)
            : (op == 0 ? grGetHandle : op == 1 ? grSetHandle : grEndHandle);
    if (h == null) {
      synchronized (PosixUserDbOps.class) {
        h =
            passwd
                ? (op == 0 ? pwGetHandle : op == 1 ? pwSetHandle : pwEndHandle)
                : (op == 0 ? grGetHandle : op == 1 ? grSetHandle : grEndHandle);
        if (h == null) {
          String symbol =
              passwd
                  ? (op == 0 ? "getpwent" : op == 1 ? "setpwent" : "endpwent")
                  : (op == 0 ? "getgrent" : op == 1 ? "setgrent" : "endgrent");
          h =
              bindSymbol(
                  symbol,
                  op == 0
                      ? FunctionDescriptor.of(ValueLayout.ADDRESS)
                      : FunctionDescriptor.ofVoid(),
                  op == 0);
          if (h != null) {
            if (passwd) {
              if (op == 0) pwGetHandle = h;
              else if (op == 1) pwSetHandle = h;
              else pwEndHandle = h;
            } else {
              if (op == 0) grGetHandle = h;
              else if (op == 1) grSetHandle = h;
              else grEndHandle = h;
            }
          }
        }
      }
    }
    if (h == null) {
      throw refuse(
          facade,
          "has no libc "
              + (passwd
                  ? (op == 0 ? "getpwent" : op == 1 ? "setpwent" : "endpwent")
                  : (op == 0 ? "getgrent" : op == 1 ? "setgrent" : "endgrent"))
              + " binding on this JVM");
    }
    return h;
  }

  /** First allowlisted candidate providing {@code symbol} wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static MethodHandle bindSymbol(
      String symbol, FunctionDescriptor desc, boolean captureErrno) {
    PosixFdOps.requireNativeProfile();
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find(symbol);
      if (found.isPresent()) {
        try {
          return captureErrno
              ? Linker.nativeLinker()
                  .downcallHandle(
                      found.get(), desc, Linker.Option.captureCallState("errno"))
              : Linker.nativeLinker().downcallHandle(found.get(), desc);
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }

  private static volatile MethodHandle pwnamHandle;
  private static volatile MethodHandle pwuidHandle;
  private static volatile MethodHandle grnamHandle;
  private static volatile MethodHandle grgidHandle;

  private static MethodHandle handleFor(Kind kind, String facade) {
    MethodHandle h =
        switch (kind) {
          case PWNAM -> pwnamHandle;
          case PWUID -> pwuidHandle;
          case GRNAM -> grnamHandle;
          case GRGID -> grgidHandle;
        };
    if (h == null) {
      synchronized (PosixUserDbOps.class) {
        h =
            switch (kind) {
              case PWNAM -> pwnamHandle;
              case PWUID -> pwuidHandle;
              case GRNAM -> grnamHandle;
              case GRGID -> grgidHandle;
            };
        if (h == null) {
          h = bind(kind);
          switch (kind) {
            case PWNAM -> pwnamHandle = h;
            case PWUID -> pwuidHandle = h;
            case GRNAM -> grnamHandle = h;
            case GRGID -> grgidHandle = h;
          }
        }
      }
    }
    if (h == null) {
      throw refuse(facade, "has no libc " + kind.symbol + " binding on this JVM");
    }
    return h;
  }

  /** First allowlisted candidate providing the symbol wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static MethodHandle bind(Kind kind) {
    PosixFdOps.requireNativeProfile();
    FunctionDescriptor desc =
        kind.byName()
            ? FunctionDescriptor.of(
                ValueLayout.JAVA_INT,
                ValueLayout.ADDRESS,
                ValueLayout.ADDRESS,
                ValueLayout.ADDRESS,
                ValueLayout.JAVA_LONG,
                ValueLayout.ADDRESS)
            : FunctionDescriptor.of(
                ValueLayout.JAVA_INT,
                ValueLayout.JAVA_INT,
                ValueLayout.ADDRESS,
                ValueLayout.ADDRESS,
                ValueLayout.JAVA_LONG,
                ValueLayout.ADDRESS);
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find(kind.symbol);
      if (found.isPresent()) {
        try {
          return Linker.nativeLinker().downcallHandle(found.get(), desc);
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }
}
