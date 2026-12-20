// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * C {@code malloc/free} pairing over host-managed native segments (INV-HEAP-001).
 *
 * <p>{@code malloc(bytes)} answers {@code ccall unsafe (word64,void#)->addr} with a fresh
 * zero-offset {@link Addr} over {@code new NativeSegment(bytes)} (shared arena, owner-rooted:
 * the segment stays alive exactly while the {@code Addr} is reachable). This is
 * deliberately NOT libc malloc: unfreed memory is reclaimed by the host instead of leaking,
 * which is unobservable except through RSS. A negative {@code bytes} (a huge C {@code
 * size_t} that cannot be represented) is refused loudly, never wrapped. {@code malloc(0)}
 * yields a legal empty segment (target-defined; C leaves it implementation-defined).
 *
 * <p>{@code free(ptr)} answers {@code ccall unsafe (addr,void#)->[]} by closing the owner
 * segment, so use-after-free throws instead of corrupting memory. Faithful C edges: {@code
 * free(NULL)} (Java {@code null} or {@link Addr#nullAddr()}) is a silent no-op. Target-defined
 * leniency: double-free is a silent no-op through the idempotent close (C calls it
 * undefined behavior; this target never makes it memory-unsafe). Freeing an interior pointer
 * ({@code token != 0}) is refused loudly with the segment left open (C calls it undefined
 * behavior; silently closing the whole owner would destroy the base allocation). Freeing a
 * borrowed or non-native {@code Addr} keeps the owner's loud refusal (fail closed on
 * non-malloc pointers). In-flight safe-io leases keep the existing {@link NativeSegment#close}
 * refusal.
 *
 * <p>No errno: neither leg touches {@link DeviceErrno}. No FFM table rows: allocation rides
 * the existing {@link NativeSegment} constructor.
 */
@SuppressWarnings("restricted")
public final class MallocOps {
  private MallocOps() {}

  /**
   * {@code malloc}: a fresh owner-rooted native {@link Addr} over {@code bytes} bytes. See
   * the class note for the negative-size refusal and the {@code malloc(0)} rule.
   */
  public static Addr malloc(long bytes) {
    if (bytes < 0) {
      throw coldNegativeMalloc(bytes);
    }
    // w277-s3d: deterministic cap refusal (see MemoryOps.MAX_MALLOC_BYTES)
    // before any allocation attempt; at/below the cap host OOM still signals.
    MemoryOps.requireMallocable(bytes, "malloc");
    return newSegment("malloc", bytes).addr(0);
  }

  /**
   * Allocation cap reported by {@link MemoryOps#MAX_MALLOC_BYTES}: the largest
   * request whose native envelope can be named. {@link #malloc}/{@link
   * #calloc}/{@link #realloc} refuse larger requests deterministically.
   */
  public static long maxMallocBytes() {
    return MemoryOps.MAX_MALLOC_BYTES;
  }

  /**
   * Cold negative-size refusal builder (B3 inline-budget outlining): the
   * carrier string concatenation lives here, never on the hot
   * {@link #malloc} entry, so the entry carries zero
   * {@code invokedynamic} string concats. The message is byte-identical
   * to the pre-B3 inline string.
   */
  private static IllegalStateException coldNegativeMalloc(long bytes) {
    return new IllegalStateException("REFUSED: malloc of negative size " + bytes);
  }

  /**
   * Segment construction for the alloc legs, with the host OOM refusal
   * named deterministically (w281-s1d): a request at/below the cap whose
   * envelope the host cannot back (e.g. a calloc product just under
   * {@link MemoryOps#MAX_MALLOC_BYTES}) surfaces the raw FFM "Unable to
   * allocate" text otherwise. The refusal stays {@link OutOfMemoryError}
   * (the resource-failure signal {@code testmblockalloc} loops on), now
   * naming op, size, and cap; the original OOM is the cause.
   */
  private static NativeSegment newSegment(String op, long bytes) {
    try {
      return new NativeSegment(bytes);
    } catch (OutOfMemoryError oom) {
      throw coldSegmentOom(op, bytes, oom);
    }
  }

  private static OutOfMemoryError coldSegmentOom(String op, long bytes, OutOfMemoryError cause) {
    OutOfMemoryError refused =
        new OutOfMemoryError(
            "REFUSED: "
                + op
                + " of "
                + bytes
                + " bytes exceeds available host memory (max malloc cap "
                + MemoryOps.MAX_MALLOC_BYTES
                + ")");
    refused.initCause(cause);
    return refused;
  }

  /**
   * Inert-word refusal (Goal0037 auth253): an inert Addr# word (sentinel
   * owner, PURE profile, arbitrary token bits reinterpreted from a pure
   * ByteArray) names no storage, so no FFI ingress in this class may
   * promote it to a native address -- not even when its bits coincide
   * with a live handle or a registered wrapper stub. Pure null
   * ({@code owner == null}, token 0) and every legitimate pure/native
   * carrier keep their established conversions; the sentinel owner is
   * what separates inert words from them, never the token value.
   */
  private static IllegalStateException coldInertAddr(String op) {
    return new IllegalStateException("REFUSED: inert Addr# word has no native address in " + op);
  }

  private static void refuseInertAddr(Addr a, String op) {
    if (a != null && a.isInertWord()) {
      throw coldInertAddr(op);
    }
  }

  /**
   * {@code free}: closes the owner segment of {@code ptr}; {@code null}/{@code nullAddr()}
   * is a silent no-op. See the class note for double-free and non-malloc behavior.
   */
  public static void free(Addr ptr) {
    refuseInertAddr(ptr, "free");
    if (ptr == null || (ptr.profile() == Addr.Profile.PURE && ptr.token == 0L)) {
      return;
    }
    if (!(ptr.owner instanceof NativeSegment seg)) {
      throw new IllegalStateException("REFUSED: free of non-native Addr");
    }
    if (ptr.token != 0L) {
      throw coldInteriorFree(ptr.token);
    }
    // D-069/D-083: libc-heap borrows (calloc/malloc/realloc/...) free via the
    // cached libc free handle; ordinary external borrows (symbols, stubs)
    // fall through to seg.close() which refuses borrowed closes.
    // W34AD: pure field read first so non-borrowed frees (every plain
    // malloc/close path) skip the synchronized system-property lookup.
    if (seg.isLibcHeapBorrow() && Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      // D-124: the lease consult and the close claim are atomic inside
      // claimCloseForLibcFree: an active lease refuses before any free, an
      // already-closed segment is an idempotent double-free no-op (libc
      // free is never invoked twice).
      if (!seg.claimCloseForLibcFree()) {
        return;
      }
      if (MH_LIBC_FREE != null) {
        try {
          MH_LIBC_FREE.invokeExact(seg.rawSegment());
        } catch (Throwable t) {
          throw coldLibcFreeFailed(t);
        }
      }
      return;
    }
    seg.close();
  }

  /**
   * Cold libc-free failure builder (B3 inline-budget outlining): the
   * carrier string concatenation lives here, never on the hot
   * {@link #free} entry. The message is byte-identical to the pre-B3
   * inline string.
   */
  private static IllegalStateException coldInteriorFree(long token) {
    return new IllegalStateException("REFUSED: free of interior pointer at offset " + token);
  }

  private static IllegalStateException coldLibcFreeFailed(Throwable t) {
    return new IllegalStateException("FFI libc free failed: " + t, t);
  }

  /**
   * Note [W252-09 Pinned alloc family]
   *
   * <p>Pinned (no {@code ghcjvm.allowUserFfi} needed) C {@code calloc} /
   * {@code realloc} / {@code &free} / {@code freeHaskellFunctionPtr} legs for
   * {@code GHC.Internal.Foreign.Marshal.Alloc} and {@code
   * GHC.Internal.Foreign.Ptr} (Pixel {@code performGC001} needs all four to
   * link in the default profile). Host-managed owner-rooted {@link
   * NativeSegment} storage throughout (INV-HEAP-001): unfreed memory is
   * reclaimed by the host, never leaked observably; use-after-free throws
   * instead of corrupting memory. No errno on any leg (matching {@link
   * #malloc}/{@link #free}).
   *
   * <ul>
   *   <li>{@code calloc(count, each)}: the overflow-checked product, filled
   *   with zero bytes. A negative {@code count} or {@code each} (a huge C
   *   {@code size_t} that cannot be represented) or an overflowing product
   *   is refused loudly, never wrapped. A zero total yields a legal empty
   *   segment (target-defined; C leaves it implementation-defined).
   *   <li>{@code realloc(ptr, size)}: C {@code realloc} semantics. A
   *   negative {@code size} is refused loudly (the old segment stays open
   *   and usable). A null {@code ptr} with a positive size allocates fresh
   *   (like {@link #malloc}); size zero is uniform for every pointer shape:
   *   it frees a non-null {@code ptr} and answers {@code nullAddr} —
   *   including for a null {@code ptr}, so {@code realloc(NULL, 0)} never
   *   mints a distinct empty allocation that {@code realloc(p, 0)}'s NULL
   *   answer would disagree with (target-defined; C allows either NULL or
   *   a freeable minimum). Any
   *   other resize copies {@code min(old, new)} bytes into a fresh segment
   *   and frees the old owner. Interior pointers ({@code token != 0}),
   *   closed (use-after-free) segments, and non-native carriers are
   *   refused loudly. A libc-heap borrow (only reachable through opt-in
   *   user FFI) takes a real libc {@code realloc} downcall so an unknown
   *   (unbounded) borrow size can never over-read host memory; the old
   *   borrow is marked closed-for-realloc exactly once (C already consumed
   *   it) and the result is a fresh sized libc-heap borrow.
   *   <li>{@code finalizerFreeAddress()}: the address of libc {@code free}
   *   for the {@code &free} literal ({@code finalizerFree}). The existing
   *   {@code cfinalizerLibcFree} leg recognizes this address and routes it
   *   to {@link #free} instead of a raw downcall, so {@code
   *   mallocForeignPtr} finalization frees host and libc owners alike.
   *   <li>{@code freeHaskellFunPtr(fp)}: releases a wrapper-allocated
   *   {@code FunPtr} (stable-pointer release plus arena close). Null is a
   *   silent no-op. Any other unknown handle — never registered, already
   *   released, or a non-address carrier — is refused loudly (fail closed
   *   on invalid handles), never silently dropped and never freed twice.
   * </ul>
   */
  public static Addr calloc(long count, long each) {
    if (count < 0) {
      throw coldNegativeCalloc("count", count);
    }
    if (each < 0) {
      throw coldNegativeCalloc("each", each);
    }
    final long total;
    try {
      total = Math.multiplyExact(count, each);
    } catch (ArithmeticException overflow) {
      throw new IllegalStateException(
          "REFUSED: calloc size overflow " + count + " * " + each);
    }
    MemoryOps.requireMallocable(total, "calloc");
    NativeSegment seg = newSegment("calloc", total);
    if (total > 0) {
      seg.fill(0, total, (byte) 0);
    }
    return seg.addr(0);
  }

  private static IllegalStateException coldNegativeCalloc(String which, long value) {
    return new IllegalStateException("REFUSED: calloc of negative " + which + " " + value);
  }

  public static Addr realloc(Addr ptr, long newSize) {
    if (newSize < 0) {
      throw coldNegativeRealloc(newSize);
    }
    // w281-s1d: pointer validation precedes the cap refusal, so an
    // interior/closed/non-native pointer reports its own refusal even
    // when the size is also over-cap; validation mutates nothing, and
    // the w277-s3d over-cap refusal still lands before the old segment
    // is touched (copied from, freed, or handed to libc).
    refuseInertAddr(ptr, "realloc");
    boolean nullPtr = ptr == null || (ptr.profile() == Addr.Profile.PURE && ptr.token == 0L);
    NativeSegment seg = null;
    if (!nullPtr) {
      if (!(ptr.owner instanceof NativeSegment owned)) {
        throw new IllegalStateException("REFUSED: realloc of non-native Addr");
      }
      seg = owned;
      if (ptr.token != 0L) {
        throw new IllegalStateException(
            "REFUSED: realloc of interior pointer at offset " + ptr.token);
      }
      if (seg.isClosed()) {
        throw new IllegalStateException("REFUSED: realloc of closed segment (use-after-free)");
      }
    }
    MemoryOps.requireMallocable(newSize, "realloc");
    if (newSize == 0L) {
      if (!nullPtr) {
        free(ptr);
      }
      return Addr.nullAddr();
    }
    if (nullPtr) {
      return malloc(newSize);
    }
    if (seg.isLibcHeapBorrow()) {
      return libcReallocBorrow(seg, newSize);
    }
    long oldSize = seg.byteSize();
    NativeSegment next = newSegment("realloc", newSize);
    long n = Math.min(oldSize, newSize);
    if (n > 0) {
      next.segment().asSlice(0, n).copyFrom(seg.segment().asSlice(0, n));
    }
    free(ptr);
    return next.addr(0);
  }

  private static IllegalStateException coldNegativeRealloc(long newSize) {
    return new IllegalStateException("REFUSED: realloc of negative size " + newSize);
  }

  /**
   * Real-libc {@code realloc} for a libc-heap borrow (See Note [W252-09
   * Pinned alloc family]): host-copying an unbounded borrow would over-read,
   * so the C heap does the resize. A NULL result leaves the old borrow open
   * (C guarantees it stays valid) and surfaces as {@link OutOfMemoryError}.
   */
  private static Addr libcReallocBorrow(NativeSegment seg, long newSize) {
    if (MH_LIBC_REALLOC == null) {
      throw new IllegalStateException(
          "REFUSED: realloc of libc-heap Addr without native realloc");
    }
    final java.lang.foreign.MemorySegment oldSeg;
    try {
      oldSeg = seg.segment();
    } catch (RuntimeException closed) {
      throw new IllegalStateException(
          "REFUSED: realloc of closed libc-heap segment (use-after-free)");
    }
    final java.lang.foreign.MemorySegment grown;
    try {
      grown =
          (java.lang.foreign.MemorySegment) MH_LIBC_REALLOC.invokeExact(oldSeg, newSize);
    } catch (Throwable t) {
      throw new IllegalStateException("FFI libc realloc failed: " + t, t);
    }
    if (grown == null || grown.equals(java.lang.foreign.MemorySegment.NULL)) {
      throw new OutOfMemoryError("realloc of " + newSize + " bytes failed");
    }
    try {
      seg.markClosedForRealloc();
    } catch (RuntimeException ignored) {
      // Already closed concurrently: C already consumed the old buffer, so
      // the mark is bookkeeping only; the fresh borrow below still owns.
    }
    java.lang.foreign.MemorySegment wide = grown.reinterpret(newSize);
    return borrowStampedLibcHeap(wide);
  }

  /**
   * The {@code &free} literal address ({@code finalizerFree}).
   * See Note [W252-09 Pinned alloc family].
   */
  public static Addr finalizerFreeAddress() {
    return resolveLabel("free");
  }

  /**
   * Whether {@code a} is the pinned libc {@code free} address (the {@code &free}
   * finalizer label, materialized with no {@code ghcjvm.allowUserFfi} grant; see
   * {@link #finalizerFreeAddress}). Address-based, not instance-based: any
   * carrier resolving to the libc {@code free} entry counts. False when libc
   * {@code free} is absent ({@link #LIBC_FREE_ADDR} is 0), so admission stays
   * fail-closed on a platform without it. Used by {@code Weak} C-finalizer
   * admission so {@code newForeignPtr free p} (fptr02 shape) works without the
   * user-FFI grant.
   */
  static boolean isPinnedFreeAddress(Addr a) {
    if (a == null || a.isInertWord() || LIBC_FREE_ADDR == 0L) {
      return false;
    }
    try {
      return toNativeAddress(a).address() == LIBC_FREE_ADDR;
    } catch (RuntimeException refused) {
      return false;
    }
  }

  /**
   * Release a wrapper-allocated {@code FunPtr}.
   * See Note [W252-09 Pinned alloc family].
   */
  public static void freeHaskellFunPtr(Addr fp) {
    refuseInertAddr(fp, "freeHaskellFunPtr");
    if (fp == null || (fp.profile() == Addr.Profile.PURE && fp.token == 0L)) {
      return;
    }
    final long rawAddr;
    try {
      rawAddr = toNativeAddress(fp).address();
    } catch (RuntimeException badCarrier) {
      throw new IllegalStateException(
          "REFUSED: freeHaskellFunPtr of non-address FunPtr carrier", badCarrier);
    }
    if (rawAddr == 0L) {
      return;
    }
    // Weak237 identity-checked removal: a stale handle (stamped with a
    // different registration id, or an unstamped owner that is not the
    // registered stub owner) whose raw address was reused by a new
    // registration must refuse here, never remove/free the new entry.
    // The conditional remove then claims exactly the entry validated
    // above, so a racing free/re-register between lookup and removal
    // cannot be stolen either; the winning remover owns the frees below.
    WrapperProvenance stamped = wrapperProvenanceOf(fp);
    AdjustorEntry entry = ADJUSTOR_MAP.get(rawAddr);
    if (entry == null) {
      throw new IllegalStateException("REFUSED: freeHaskellFunPtr of unknown FunPtr");
    }
    if ((stamped != null && stamped.registrationId() != entry.registrationId())
        || (stamped == null && fp.owner != entry.stubAddr().owner)) {
      throw new IllegalStateException(
          "REFUSED: freeHaskellFunPtr of stale FunPtr (registration identity mismatch)");
    }
    if (!ADJUSTOR_MAP.remove(rawAddr, entry)) {
      throw new IllegalStateException(
          "REFUSED: freeHaskellFunPtr of stale FunPtr (registration identity mismatch)");
    }
    try {
      StablePtrOps.free(entry.hptr());
    } catch (RuntimeException ignored) {
      // The stable entry is already gone: the arena close below still runs.
    }
    try {
      entry.arena().close();
    } catch (RuntimeException ignored) {
      // Arena already closed: the release above is the observable effect.
    }
  }

  /**
   * Note [C finalizer Haskell wrapper prohibition]
   *
   * <p>GHC forbids a C finalizer from calling back into Haskell
   * ({@code rts_lock} in the native RTS: {@code errorBelch} plus
   * {@code stg_exit(EXIT_FAILURE)} when a task running finalizers
   * re-enters). A registered Haskell {@code wrapper} adjustor used as a
   * {@code Foreign.newForeignPtr} C finalizer (ffi020) would re-enter by
   * construction, so {@link Weak} classifies it at attach time through
   * {@link #wrapperCFinalizer}: a live registered adjustor whose descriptor
   * is exactly the canonical C-finalizer form {@code vp} (flag 0) or
   * {@code vpp} (env form) -- void return included -- is admitted for
   * registration: registration is not the offence, and the prohibition
   * fires only when the weak is
   * actually finalized, through {@link #fatalCFinalizerCalledBack}, the
   * same fatal path the upcall entry guard already used. The wrapper is
   * never invoked: no native stub is called and no Haskell closure is
   * entered on either path. Unknown, stale (released), and
   * signature-incompatible wrapper addresses keep their existing
   * fail-closed refusals.
   *
   * <p>The classification snapshot holds only the lightweight
   * {@link WrapperProvenance} (registration id plus descriptor), never
   * the {@link AdjustorEntry}: the registration entry itself stays held
   * by {@link #ADJUSTOR_MAP} until release, and the snapshot neither
   * pins the stable pointer nor retains the callback graph after it.
   * Liveness is rechecked by registration-id identity against the map
   * at attach (under the weak monitor), at pre-claim validation, and at
   * the fatal arm, so a {@code freeHaskellFunPtr} racing registration or
   * finalization linearizes either before the refusal or after a fatal
   * arm that touches no native stub and derefs no stable pointer.
   *
   * <p>Weak234/237 owner-local provenance: {@link #createAdjustorStubDesc}
   * stamps a lightweight {@link WrapperProvenance} token -- registration
   * id plus type descriptor only, never the {@link AdjustorEntry}, its
   * {@code hptr} or arena -- on the stub_addr's own {@link NativeSegment}
   * owner before the {@code Addr} escapes. Release removes only the map
   * entry (and closes the arena); the stamp stays with the owner, so
   * {@link #wrapperCFinalizer} still recognises a released handle as a
   * wrapper -- live or stale -- by registration id, without retaining the
   * released callback graph. Native borrows of a live registered address
   * (see {@code Addr.readAddrOffAddr#} and the borrow ingresses here) are
   * stamped with that same lightweight identity, so aliases keep the
   * signature and stale status of the original registration; and a known
   * registered raw address classifies as a wrapper even when its owner is
   * unstamped, never falling through to a generic native leg. A stale
   * handle reused at the same raw address for a new registration (new
   * owner, new id, new entry) never revives, and identity-checked removal
   * in {@code freeHaskellFunPtr}/{@code freeAdjustorRawAddr} refuses to
   * release the new registration. The stamp is retained only as long as
   * some {@code Addr} retains the owner: no tombstone table, no
   * additional root, no global growth.
   */
  static void fatalCFinalizerCalledBack(String prog) {
    // P2-5: C may have run immediately before; mark then drain.
    markCStdioDirty();
    flushCStdioIfNeeded();
    System.out.flush();
    System.err.println(
        prog
            + ": error: a C finalizer called back into Haskell.\n"
            + "   This was previously allowed, but is disallowed in GHC 6.10.2 and later.\n"
            + "   To create finalizers that may call back into Haskell, use\n"
            + "   Foreign.Concurrent.newForeignPtr instead of Foreign.newForeignPtr.");
    System.err.flush();
    System.exit(1);
  }

  /** Monotonic registration generations: same raw address, new id (weak237). */
  private static final java.util.concurrent.atomic.AtomicLong NEXT_REGISTRATION_ID =
      new java.util.concurrent.atomic.AtomicLong(1L);

  /**
   * Owner-local provenance token (weak234/237): stamped on the stub_addr's
   * {@link NativeSegment} owner at registration and retained there after
   * release, so a stale handle still resolves to its exact registration
   * identity. Lightweight by construction -- a primitive generation id
   * and the immutable descriptor string only, never the entry, its
   * stable-pointer carrier, arena, or stub Addr -- so retaining a fence
   * cannot retain the released callback graph. Held opaquely by the
   * owner; only {@code MallocOps} reads it.
   */
  private record WrapperProvenance(long registrationId, String typeDesc) {}

  /**
   * Snapshot of a registered adjustor seen as a C finalizer (see Note
   * above). Only the lightweight {@link WrapperProvenance} stays
   * encapsulated in this package-private snapshot: {@link Weak} retains
   * the snapshot and asks it the signature/liveness questions, never an
   * untyped entry handle and never the callback payload.
   */
  static final class WrapperCFinalizer {
    private final WrapperProvenance provenance;
    private final boolean signatureOk;

    WrapperCFinalizer(WrapperProvenance provenance, boolean signatureOk) {
      this.provenance = provenance;
      this.signatureOk = signatureOk;
    }

    boolean signatureOk() {
      return signatureOk;
    }

    /** Registration-id liveness recheck against {@link #ADJUSTOR_MAP}. */
    boolean isLiveFor(Addr fp) {
      return isWrapperLiveFor(fp, provenance);
    }
  }

  /**
   * Classify {@code fp} as a Haskell wrapper C finalizer: a live registered
   * adjustor, or a stamped-but-released one (weak234/237 owner-local
   * provenance, whose snapshot {@code Weak} refuses as stale at attach).
   * A known registered raw address classifies from its live entry even
   * when the owner's stamp is absent, and the borrow is then stamped with
   * that entry's lightweight identity -- a known wrapper address never
   * answers null, so it can never fall through to the caller's generic
   * native leg. Only ordinary unstamped unknown addresses answer null
   * (they keep the caller's existing legs). Registration-id identity
   * checks mirror {@link #parseAdjustorRequest} so a stale handle reused
   * at the same raw address for a different stub never classifies as live.
   * {@code signatureOk} holds only for the canonical
   * C-finalizer descriptors, return lane included: exactly {@code vp}
   * (flag 0: {@code void (void*)}) or {@code vpp} (env form:
   * {@code void (void*, void*)}). A non-void return ({@code pp},
   * {@code lp}) or any other lane/arity shape is incompatible.
   */
  static WrapperCFinalizer wrapperCFinalizer(Addr fp, long flag) {
    if (fp == null || fp.profile() != Addr.Profile.NATIVE) {
      return null;
    }
    // Weak234/237: consult the owner-local stamp first (no native deref,
    // so a released handle whose arena is already closed still
    // classifies). A stamped owner was a wrapper registration; the
    // snapshot below carries its lightweight identity whether or not
    // release has since removed it from ADJUSTOR_MAP, and Weak's attach
    // recheck refuses it as stale before any generic allowUserFfi native
    // admission. An unstamped owner at a known registered raw address
    // derives the live entry's identity (and is stamped with it), while
    // ordinary unstamped unknown addresses keep their existing legs.
    WrapperProvenance stamped = wrapperProvenanceOf(fp);
    final long rawAddr;
    try {
      rawAddr = toNativeAddress(fp).address();
    } catch (RuntimeException badCarrier) {
      return stamped == null
          ? null
          : new WrapperCFinalizer(stamped, wrapperSignatureOk(stamped.typeDesc(), flag));
    }
    if (rawAddr == 0L) {
      return stamped == null
          ? null
          : new WrapperCFinalizer(stamped, wrapperSignatureOk(stamped.typeDesc(), flag));
    }
    AdjustorEntry entry = ADJUSTOR_MAP.get(rawAddr);
    if (entry == null) {
      // Released (entry gone): only the stamped registration counts.
      return stamped == null
          ? null
          : new WrapperCFinalizer(stamped, wrapperSignatureOk(stamped.typeDesc(), flag));
    }
    if (stamped != null) {
      // Stamped handle at a live raw address: its own registration id
      // decides -- a mismatch is the ABA old generation, refused stale.
      return new WrapperCFinalizer(stamped, wrapperSignatureOk(stamped.typeDesc(), flag));
    }
    WrapperProvenance live = provenanceOf(entry);
    stampKnownWrapper(fp.owner, rawAddr);
    return new WrapperCFinalizer(live, wrapperSignatureOk(live.typeDesc(), flag));
  }

  /** Canonical C-finalizer descriptor check, return lane included (see Note above). */
  private static boolean wrapperSignatureOk(String desc, long flag) {
    return desc != null && desc.equals(flag == 0L ? "vp" : "vpp");
  }

  /** Lightweight provenance of a registered entry (id + descriptor only). */
  private static WrapperProvenance provenanceOf(AdjustorEntry entry) {
    return new WrapperProvenance(entry.registrationId(), entry.typeDesc());
  }

  /** Registration identity stamped on {@code fp}'s owner, or null for ordinary owners. */
  private static WrapperProvenance wrapperProvenanceOf(Addr fp) {
    if (fp == null || !(fp.owner instanceof NativeSegment seg)) {
      return null;
    }
    Object prov = seg.wrapperProvenance();
    return prov instanceof WrapperProvenance wp ? wp : null;
  }

  /**
   * Stamp a fresh native borrow of a live registered wrapper address
   * with that registration's lightweight identity (weak237), so the
   * alias keeps the original signature and stale status. No-op for
   * ordinary owners, already-stamped owners, and unknown addresses.
   * Package-private for the {@code Addr.readAddrOffAddr#} ingress.
   */
  static void stampKnownWrapper(Object owner, long rawAddr) {
    if (rawAddr == 0L || !(owner instanceof NativeSegment seg) || seg.wrapperProvenance() != null) {
      return;
    }
    AdjustorEntry entry = ADJUSTOR_MAP.get(rawAddr);
    if (entry != null) {
      seg.stampWrapperProvenance(provenanceOf(entry));
    }
  }

  /** Borrow an external segment as an Addr, stamped when it names a live wrapper. */
  private static Addr borrowStampedExternal(java.lang.foreign.MemorySegment seg) {
    NativeSegment ns = NativeSegment.borrowExternal(seg);
    stampKnownWrapper(ns, seg.address());
    return ns.addr(0);
  }

  /** Borrow a libc-heap segment as an Addr, stamped when it names a live wrapper. */
  private static Addr borrowStampedLibcHeap(java.lang.foreign.MemorySegment seg) {
    NativeSegment ns = NativeSegment.borrowLibcHeap(seg);
    stampKnownWrapper(ns, seg.address());
    return ns.addr(0);
  }

  /** Registration-id liveness recheck for a {@link WrapperCFinalizer} snapshot. */
  private static boolean isWrapperLiveFor(Addr fp, WrapperProvenance provenance) {
    if (fp == null || provenance == null) {
      return false;
    }
    // Owner stamp identity first: the handle must be the very registration
    // it claims, so a released or address-reused twin never reads live.
    WrapperProvenance stamped = wrapperProvenanceOf(fp);
    if (stamped == null || stamped.registrationId() != provenance.registrationId()) {
      return false;
    }
    final long rawAddr;
    try {
      rawAddr = toNativeAddress(fp).address();
    } catch (RuntimeException badCarrier) {
      return false;
    }
    if (rawAddr == 0L) {
      return false;
    }
    AdjustorEntry entry = ADJUSTOR_MAP.get(rawAddr);
    return entry != null && entry.registrationId() == provenance.registrationId();
  }

  // Note [Safe adjustor request]
  // Only a live Haskell adjustor with signed 64-bit Int arguments and
  // result may use this path. Its address is a lookup key. No native
  // instructions or pointer payloads are invoked by the callback leg.
  //
  // Validate the segment owner as well as the raw address to reject a
  // stale handle after address reuse. Pin the closure as a semantic RTS
  // root before the final identity check. If free wins before that check
  // the request fails. Once the final identity check passes the request
  // is accepted: the settle record carries its own independent root and
  // never re-resolves the address, so the callback may finish even if
  // the caller releases (and the address is later reused for) the
  // original FunPtr while the child is queued or running. The settle
  // record owns the independent root through settlement or refusal,
  // released exactly once there; its release guard makes a second
  // release a no-op.
  //
  // The callback leg executes zero native instructions, so it must not
  // consume a safe-io worker at all: it runs as a child fiber on the
  // caller's own scheduler (Scheduler#prepareAdjustorChild), the caller
  // parks BLOCK on the adjustor lane, and nesting recurses in heap
  // scheduler space with constant Java depth instead of exhausting the
  // four native workers. True unsafe/native calls from inside the
  // callback still ride the real safe-io lane.
  //
  // Settlement happens inside Scheduler#publishDoneLocked under
  // RtsLock (the only point before done-storage release on every
  // dispatch path): capture reads the parked handoff slot
  // (readHandoffRef0 — saveAndUnmount has already moved r[0] to
  // parkR0), then a W1/fault outcome posts the existing
  // MessageSafeIoComplete to the caller's inbox in the same lock
  // section via postToOwnerLocked (a pure inbox append; guest code
  // and exits never run under the lock, and every driver drains the
  // inbox before its empty-queue verdict, so no path can strand a
  // captured completion). Value lands in w[0] at apply; the
  // pre-request errno restored exactly when the result is negative,
  // success preserves the cell.
  //
  // A raised Haskell payload NEVER faults or raises into the caller
  // and NEVER exits synchronously: pinned GHC runs the generated
  // wrapper under runIO/runNonIO, so an uncaught callback exception
  // reaches only the top handler. Capture forks a scheduler-owned
  // terminal fiber (Scheduler#forkAdjustorTerminalLocked) whose
  // stack roots the payload (a semantic GC root from capture
  // onward); that fiber settles the payload to WHNF as ordinary
  // scheduled Haskell work — nested dynamic calls during forcing
  // settle through the same lock-held post, with no recursive
  // drive — under a retained terminal handler (its frame unwind
  // catches second throws across forcing/reporting and re-handles
  // them under normal scheduler fuel). It forces a lazy ExitFailure field as
  // scheduled work before reading its code. It then publishes the
  // ordered RuntimeExitControl request
  // (ExitCode silent with its code, other USER reported + 1,
  // STACK_OVERFLOW reported + 2) and returns EXIT_REQUEST for
  // Main's ordered shutdown. A host fault or a result outside the
  // lane's exact shape (adj256: W1 for int, exact True/False for a Bool
  // result on the erased int lane, exact I64#/W64# for the wide lanes,
  // actual unit for void; forged shapes only — genuine compiled
  // callbacks cannot produce them) faults the caller deterministically.

  private static IllegalStateException coldAdjustorRefused(String detail) {
    return new IllegalStateException("REFUSED: requestAdjustor " + detail);
  }

  /**
   * Safe {@code ccall "dynamic"} to a live registered adjustor (See Note
   * [Safe adjustor request]). Exactly four signature shapes are admitted:
   * {@code int,int,...->int}, {@code ->void}, {@code int64->int64} and
   * {@code word64->word64}, each pinned to its exact registered-adjustor
   * descriptor (result char first, pinned {@code primTyDescChar} chars:
   * signed {@code 'L'}, unsigned {@code 'l'}, unit {@code 'v'}). Returns
   * {@link Abi#BLOCK} (parked; the answer lands in {@code w[0]} at apply)
   * or {@link Abi#FAULT} (refusal before park).
   */
  public static int requestAdjustor(Fiber f, Addr ptr, String sig, Object[] args) {
    if (f == null) {
      throw new NullPointerException("MallocOps fiber");
    }
    final ParsedAdjustor parsed;
    try {
      parsed = parseAdjustorRequest(ptr, sig, args, f.deviceErrno);
    } catch (IllegalStateException refused) {
      return f.fault(refused.getMessage());
    }
    Object closure = StablePtrOps.deRef(parsed.root);
    Object[] boxed = new Object[parsed.values.length];
    for (int i = 0; i < boxed.length; i++) {
      boxed[i] = new Con.W1(parsed.argInfos[i], parsed.values[i]);
    }
    return parkSchedulerChild(f, parsed, closure, boxed);
  }

  private static IllegalStateException coldLocalExportRefused(String detail) {
    return new IllegalStateException("REFUSED: requestLocalExport " + detail);
  }

  /**
   * Pure-JVM checked same-module {@code foreign export ccall} call: typed
   * {@code Ptr a -> Ptr b -> IO ()} from the exact checked binder (ffi016).
   * The lowering emits this only for that shape, with the binder closure
   * and two validated {@code Addr#} payloads; there is no native lookup,
   * no FFM upcall, and no safe-io worker. The caller parks on the shared
   * adjustor lane while the export runs as a child fiber on the caller's
   * own Scheduler (See Note [Safe adjustor request] via
   * {@link #parkSchedulerChild}); settlement requires the real unit
   * constructor exactly as the adjustor void lane does, and a raised
   * payload takes the same scheduler-owned terminal path. Returns
   * {@link Abi#BLOCK} (parked) or {@link Abi#FAULT} (refusal before park).
   * The closure must be the exact top-level function carrier the
   * production lowering emits via {@link Pap#ofFunction}: a Pap over a
   * FUNCTION entry of formal arity exactly 2 with no supplied arguments
   * (the two Ptr formals). Any other carrier — a constructor (including
   * the unit {@code C0} itself, which would false-complete without
   * running the binder), a thunk, an {@code ApStack}, a partially
   * applied Pap, or a Pap of any other arity — refuses before park.
   *
   * <p>Validation fails closed before any park: a null caller throws
   * {@link NullPointerException} (the adjustor contract); a null or
   * non-launchable closure (a StablePtr/Addr handle, a word, a
   * constructor/thunk/ApStack carrier, or a Pap that is not the exact
   * {@link Pap#ofFunction} arity-2 carrier — handles never escalate to
   * the checked binder), a null, inert (including a reboxed inert zero,
   * which keeps its inert sentinel owner at token zero — {@code Addr.box}
   * never collapses it to the pure null word), pure, managed-identity,
   * closed-native, or out-of-span static pointer payload all fault
   * deterministically with
   * no root leak. The exact {@code Addr} instances are boxed via
   * {@link Con.R1} under {@link #BOXED_PTR_INFO} — never copied and
   * never resolved through a native address — and retained by the
   * parsed record plus the child stack until settlement releases the
   * closure root exactly once.
   */
  public static int requestLocalExport(Fiber caller, Object closure, Addr env, Addr arg) {
    if (caller == null) {
      throw new NullPointerException("MallocOps fiber");
    }
    final ParsedAdjustor parsed;
    try {
      parsed = parseLocalExportRequest(closure, env, arg, caller.deviceErrno);
    } catch (IllegalStateException refused) {
      return caller.fault(refused.getMessage());
    }
    Object[] boxed = new Object[] {
      new Con.R1(BOXED_PTR_INFO, env),
      new Con.R1(BOXED_PTR_INFO, arg),
    };
    return parkSchedulerChild(caller, parsed, closure, boxed);
  }

  /**
   * The one admissible local-export binder carrier: exactly what
   * production lowering emits for a top-level function value — a
   * {@link Pap#ofFunction} over a FUNCTION entry whose formal arity is
   * exactly 2 (the two {@code Ptr} formals), with {@code arityLeft == 2}
   * and no supplied arguments in any lane (word, ref, or void, so
   * {@code argReps} is empty). {@link Pap#resolvedFun} mirrors
   * {@code ofFunction}'s own lazy-import unwrapping, so a function
   * value materialized over a proxy entry is judged by its real entry.
   * Constructors (the unit {@code C0} above all), thunks, ApStacks,
   * partially applied Paps, and wrong-arity Paps are not this carrier
   * and can never false-complete without running the binder.
   */
  private static boolean isLocalExportFunctionCarrier(Object closure) {
    if (!(closure instanceof Pap pap)) {
      return false;
    }
    Info fun = pap.resolvedFun();
    return fun != null
        && fun.kind == Abi.FUNCTION
        && fun.formalArity == 2
        && pap.arityLeft == 2
        && pap.wordCount() == 0
        && pap.refCount() == 0
        && pap.argReps().length == 0;
  }

  private static ParsedAdjustor parseLocalExportRequest(
      Object closure, Addr env, Addr arg, int savedErrno) {
    if (closure == null) {
      throw coldLocalExportRefused("of null closure");
    }
    if (!isLocalExportFunctionCarrier(closure)) {
      throw coldLocalExportRefused(
          "closure is not a launchable top-level function carrier"
              + " (Pap.ofFunction, formal arity 2, no supplied arguments): "
              + closure.getClass().getName());
    }
    validateLocalExportPtr(env, "env");
    validateLocalExportPtr(arg, "arg");
    final Object root;
    try {
      root = StablePtrOps.make(closure);
    } catch (RuntimeException stale) {
      throw coldLocalExportRefused("closure is not a live Haskell closure");
    }
    return new ParsedAdjustor(
        root, new long[0], savedErrno, "void", new Info[0], "requestLocalExport", env, arg);
  }

  private static void validateLocalExportPtr(Addr ptr, String which) {
    if (ptr == null) {
      throw coldLocalExportRefused(which + " pointer is null");
    }
    if (ptr.isInertWord()) {
      throw coldLocalExportRefused(which + " pointer is an inert Addr# word");
    }
    final Addr.Profile profile;
    try {
      profile = ptr.profile();
    } catch (RuntimeException badOwner) {
      throw coldLocalExportRefused(which + " pointer has an unknown Addr owner");
    }
    switch (profile) {
      case PURE -> throw coldLocalExportRefused(
          which + " pointer is a pure/null Addr# word with no storage");
      case MANAGED -> throw coldLocalExportRefused(
          which + " pointer is a managed identity Addr# with no machine word");
      case NATIVE -> {
        if (ptr.owner instanceof NativeSegment seg && seg.isClosed()) {
          throw coldLocalExportRefused(which + " pointer owner is closed");
        }
      }
      case STATIC -> {
        long len = ((byte[]) ptr.owner).length;
        if (ptr.token < 0L || ptr.token > len) {
          throw coldLocalExportRefused(which + " pointer is outside its static payload");
        }
      }
    }
  }

  /**
   * Shared scheduler-child park behind {@link #requestAdjustor} and
   * {@link #requestLocalExport} (See Note [Safe adjustor request]): the
   * caller parks BLOCK on the adjustor lane, the closure runs as a READY
   * child on the caller's own Scheduler, settlement posts through the
   * one {@link AdjustorSettle} path (terminal-fork for raised payloads),
   * and the parsed root is released exactly once on every refusal and
   * settlement path. Refusal strings carry {@code parsed.opLabel}, so
   * the adjustor lane's messages are unchanged.
   */
  private static int parkSchedulerChild(
      Fiber f, ParsedAdjustor parsed, Object closure, Object[] boxed) {
    Scheduler sched = f.scheduler;
    if (sched == null) {
      parsed.release();
      return f.fault(
          "REFUSED: " + parsed.opLabel + " requires a scheduler for completion post");
    }
    // Bracket every post-pin preparation failure with root release
    // (Note [Safe adjustor request]): a stack-reserve refusal returns
    // null, and any throwing push faults deterministically here —
    // neither leaks the accepted root.
    Fiber child = null;
    try {
      child = sched.prepareAdjustorChild(f, closure, boxed);
    } catch (RuntimeException | Error preparationFailed) {
      // A bound child attached+registered before a late bind
      // failure is rolled back (detach/unregister/DONE) here.
      if (child != null) {
        sched.rollbackAdjustorChild(child);
      }
      parsed.release();
      return f.fault(
          "REFUSED: " + parsed.opLabel + " could not spawn callback fiber: "
              + preparationFailed.getMessage());
    }
    if (child == null) {
      parsed.release();
      return f.fault("REFUSED: " + parsed.opLabel + " could not spawn callback fiber");
    }
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.SAFE_ADJUSTOR,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            ADJUSTOR_LANE,
            f,
            0L);
    AdjustorSettle settle = new AdjustorSettle(f, edge, parsed);
    // Park and publish atomically under RtsLock (Note [Safe adjustor
    // request]): no carrier can dequeue the child before the caller is
    // BLOCKED on the settle edge, and a park refusal here has published
    // nothing (the prepared child is dropped unpublished).
    synchronized (RtsLock.LOCK) {
      ADJUSTOR_LANE.linking = settle;
      try {
        Fiber.park(f, ADJUSTOR_LANE, edge);
      } catch (RuntimeException parkFailed) {
        ADJUSTOR_LANE.linking = null;
        ADJUSTOR_LANE.pending.remove(settle);
        sched.rollbackAdjustorChildLocked(child);
        settle.releaseRootQuietly();
        String msg = parkFailed.getMessage();
        return f.fault(
            msg != null ? msg : "REFUSED: " + parsed.opLabel + " could not park the fiber");
      }
      ADJUSTOR_LANE.linking = null;
      if (f.state != FiberState.BLOCKED) {
        ADJUSTOR_LANE.pending.remove(settle);
        sched.rollbackAdjustorChildLocked(child);
        settle.releaseRootQuietly();
        return f.fault(
            "REFUSED: " + parsed.opLabel + " park must BLOCK without wakeCredits");
      }
      try {
        sched.publishAdjustorChild(child, settle);
      } catch (RuntimeException publishFailed) {
        // The caller is parked and linked with no child behind it: wake
        // it with a failure completion (owner apply faults it and its
        // afterWake unlinks the settle) and release the root once here.
        // Rollback detaches/unregisters the child's bound task and
        // abandons its settle-map entry without posting ours.
        sched.rollbackAdjustorChildLocked(child);
        settle.releaseRootQuietly();
        sched.postToOwner(
            f,
            new MessageSafeIoComplete(
                f,
                edge,
                0L,
                0,
                "REFUSED: " + parsed.opLabel + " could not publish callback fiber: "
                    + publishFailed.getMessage()));
        return Abi.BLOCK;
      }
      return Abi.BLOCK;
    }
  }

  private static ParsedAdjustor parseAdjustorRequest(
      Addr ptr, String sig, Object[] args, int savedErrno) {
    if (ptr == null) {
      throw coldAdjustorRefused("of null FunPtr");
    }
    refuseInertAddr(ptr, "requestAdjustor");
    if (sig == null) {
      throw coldAdjustorRefused("with null signature");
    }
    int arrow = sig.indexOf("->");
    if (arrow < 0 || sig.indexOf("->", arrow + 2) >= 0) {
      throw coldAdjustorRefused("malformed signature \"" + sig + "\"");
    }
    String resultRep = sig.substring(arrow + 2).trim();
    if (!"int".equals(resultRep)
        && !"int64".equals(resultRep)
        && !"word64".equals(resultRep)
        && !"void".equals(resultRep)) {
      throw coldAdjustorRefused(
          "unsupported result rep in \"" + sig + "\" (only int, int64, word64, void results)");
    }
    String argPart = sig.substring(0, arrow).trim();
    String[] argReps = argPart.isEmpty() ? new String[0] : argPart.split(",", -1);
    for (int i = 0; i < argReps.length; i++) {
      argReps[i] = argReps[i].trim();
      if (!"int".equals(argReps[i])
          && !"int64".equals(argReps[i])
          && !"word64".equals(argReps[i])) {
        throw coldAdjustorRefused(
            "unsupported argument rep in \"" + sig + "\" (only int, int64, word64)");
      }
    }
    // Exactly four admitted combinations (adj256): the long-standing
    // int lane at any arity, the nullary void lane, and the single-arg
    // int64/word64 lanes. Every cross combination (word64->int,
    // int64->word64, int->void, multi-arg int64, ...) refuses here as an
    // unsupported combination, before arity or descriptor checks.
    boolean allIntArgs = true;
    for (String rep : argReps) {
      allIntArgs &= "int".equals(rep);
    }
    boolean intLane = "int".equals(resultRep) && allIntArgs;
    boolean voidLane = "void".equals(resultRep) && argReps.length == 0;
    boolean int64Lane =
        "int64".equals(resultRep) && argReps.length == 1 && "int64".equals(argReps[0]);
    boolean word64Lane =
        "word64".equals(resultRep) && argReps.length == 1 && "word64".equals(argReps[0]);
    if (!intLane && !voidLane && !int64Lane && !word64Lane) {
      throw coldAdjustorRefused(
          "unsupported signature combination in \"" + sig
              + "\" (only int,...->int, ->void, int64->int64, word64->word64)");
    }
    // Pinned descriptor (GHC primTyDescChar on the 64-bit profile,
    // result char first as createAdjustor stores it): signed int/int64
    // is 'L', unsigned word64 is 'l', unit result is 'v'.
    final String expectedDesc;
    final Info[] argInfos = new Info[argReps.length];
    if (intLane) {
      expectedDesc = "L".repeat(argReps.length + 1);
      java.util.Arrays.fill(argInfos, BOXED_WORD_INFO);
    } else if (voidLane) {
      expectedDesc = "v";
    } else if (int64Lane) {
      expectedDesc = "LL";
      argInfos[0] = BOXED_INT64_INFO;
    } else {
      expectedDesc = "ll";
      argInfos[0] = BOXED_WORD64_INFO;
    }
    Object[] callArgs = args == null ? new Object[0] : args;
    if (callArgs.length != argReps.length) {
      throw coldAdjustorRefused(
          "signature \"" + sig + "\" takes " + argReps.length
              + " argument(s) but " + callArgs.length + " were passed (FunPtr excluded)");
    }
    long[] values = new long[callArgs.length];
    for (int i = 0; i < callArgs.length; i++) {
      if (!(callArgs[i] instanceof Long word)) {
        throw coldAdjustorRefused("argument " + i + " in \"" + sig + "\" is not a Long");
      }
      values[i] = word;
    }
    final long rawAddr;
    try {
      rawAddr = toNativeAddress(ptr).address();
    } catch (RuntimeException badCarrier) {
      throw coldAdjustorRefused("FunPtr is not a native address");
    }
    if (rawAddr == 0L) {
      throw coldAdjustorRefused("of null FunPtr");
    }
    AdjustorEntry entry = ADJUSTOR_MAP.get(rawAddr);
    if (entry == null || ptr.owner != entry.stubAddr().owner) {
      throw coldAdjustorRefused("target is not a live registered adjustor");
    }
    String desc = entry.typeDesc();
    if (!expectedDesc.equals(desc)) {
      throw coldAdjustorRefused(
          "signature \"" + sig + "\" is incompatible with the registered adjustor descriptor"
              + " (pinned \"" + expectedDesc + "\")");
    }
    final ParsedAdjustor parsed;
    try {
      parsed =
          new ParsedAdjustor(
              StablePtrOps.make(StablePtrOps.deRef(entry.hptr())),
              values,
              savedErrno,
              resultRep,
              argInfos);
    } catch (IllegalStateException stale) {
      // freeHaskellFunPtr freed the entry stable pointer after the
      // lookup above but before the root pin: still pre-acceptance.
      throw coldAdjustorRefused("target is not a live registered adjustor");
    }
    if (ADJUSTOR_MAP.get(rawAddr) != entry) {
      parsed.release();
      throw coldAdjustorRefused("target is not a live registered adjustor");
    }
    return parsed;
  }

  /**
   * An accepted adjustor request (See Note [Safe adjustor request]): the
   * copied signed-64 arguments, the errno cell at request time, and the
   * independent stable root pinning the closure until settlement. The
   * release guard makes a second release a no-op, so every refusal and
   * settlement path releases exactly once.
   */
  private static final class ParsedAdjustor {
    final Object root;
    final long[] values;
    final int savedErrno;
    final String resultRep;
    final Info[] argInfos;
    /** Refusal-label prefix: {@code requestAdjustor} or {@code requestLocalExport}. */
    final String opLabel;
    /**
     * Physical-lifetime retention for the local-export pointer payloads
     * (null on the adjustor lane, whose arguments ride as copied longs):
     * the semantic root is the child-fiber stack's boxed {@code Ptr}
     * cells; these references only keep the exact {@code Addr} instances
     * (and their owners) alive alongside the settle until release.
     */
    final Object retained0;
    final Object retained1;
    private final java.util.concurrent.atomic.AtomicBoolean released =
        new java.util.concurrent.atomic.AtomicBoolean();

    ParsedAdjustor(Object root, long[] values, int savedErrno, String resultRep, Info[] argInfos) {
      this(root, values, savedErrno, resultRep, argInfos, "requestAdjustor", null, null);
    }

    ParsedAdjustor(
        Object root,
        long[] values,
        int savedErrno,
        String resultRep,
        Info[] argInfos,
        String opLabel,
        Object retained0,
        Object retained1) {
      this.root = root;
      this.values = values;
      this.savedErrno = savedErrno;
      this.resultRep = resultRep;
      this.argInfos = argInfos;
      this.opLabel = opLabel;
      this.retained0 = retained0;
      this.retained1 = retained1;
    }

    void release() {
      if (released.compareAndSet(false, true)) {
        StablePtrOps.free(root);
      }
    }
  }

  /**
   * Exact-constructor identity for adjustor settlement (adj256): the
   * descriptor must be a CONSTRUCTOR with the pinned tag whose name is
   * exactly {@code moduleDotName} under either verified spelling — bare
   * {@code GHC.Internal.<Module>.<Con>} or unit-qualified
   * {@code ghc-internal:GHC.Internal.<Module>.<Con>} with the optional
   * {@code (d)} namespace suffix the production boxing seam uses — and
   * whose field shape is exactly {@code expectedReps}: same field count
   * (the constructor's arity; a forged {@code I64#}-named descriptor
   * declaring 0 or 2 fields refuses even on a physically able carrier),
   * same lane representation per field, and — on descriptors carrying
   * the additive semantic tags real Linker/codegen descriptors always
   * carry — the same semantic rep per field. Legacy descriptors with
   * no semantic tags are judged on lane reps alone, never refined by
   * guessing. Any other name, tag, kind, arity, or representation is a
   * forged shape and refuses; no generic constructor identity is
   * guessed.
   */
  private static boolean isExactConInfo(
      Info info, String moduleDotName, int tag, byte[] expectedReps, String[] expectedSemantics) {
    if (info == null || info.kind != Abi.CONSTRUCTOR || info.tag != tag || info.name == null) {
      return false;
    }
    String name = info.name;
    if (name.startsWith("ghc-internal:")) {
      name = name.substring("ghc-internal:".length());
    }
    if (name.endsWith("(d)")) {
      name = name.substring(0, name.length() - 3);
    }
    if (!name.equals(moduleDotName) || info.fieldCount() != expectedReps.length) {
      return false;
    }
    for (int i = 0; i < expectedReps.length; i++) {
      if (info.fieldRep(i) != expectedReps[i]) {
        return false;
      }
      if (expectedSemantics != null
          && info.hasSemanticFieldReps()
          && !expectedSemantics[i].equals(info.fieldSemanticRep(i))) {
        return false;
      }
    }
    return true;
  }

  /** Exact {@code ()} settlement for the void lane: actual unit only. */
  private static boolean isUnitResult(Object result) {
    return result instanceof Con.C0 c0
        && isExactConInfo(
            c0.info, "GHC.Internal.Tuple.()", 1, new byte[0], new String[0]);
  }

  /**
   * Exact {@code Bool} settlement for the int lane (ffi011): the result
   * rides the erased {@code Int#} lane, so only the known {@code True}
   * (tag 2, value 1) and {@code False} (tag 1, value 0) constructors
   * settle — never an arbitrary {@code C0}. Null when neither. Both
   * constructors are nullary (empty field reps), so the int64/word64
   * lane-rep pin does not reach this mixed lane; it is unchanged.
   */
  private static Long boolResultValue(Object result) {
    if (!(result instanceof Con.C0 c0)) {
      return null;
    }
    if (isExactConInfo(
        c0.info, "GHC.Internal.Types.True", 2, new byte[0], new String[0])) {
      return 1L;
    }
    if (isExactConInfo(
        c0.info, "GHC.Internal.Types.False", 1, new byte[0], new String[0])) {
      return 0L;
    }
    return null;
  }

  /**
   * Settle-once record for one parked adjustor caller (See Note [Safe
   * adjustor request]). {@link #settleLocked} runs inside
   * {@code Scheduler#publishDoneLocked} under {@link RtsLock#LOCK}:
   * it captures the DONE child's outcome from the parked handoff
   * slot, then either posts the safe-io completion to the caller's
   * inbox in the same lock section (a pure append — no guest code,
   * no exit, no recursive drive under the lock) or, for a raised
   * payload, forks the scheduler-owned terminal fiber that roots
   * the payload and publishes the ordered exit request as scheduled
   * Haskell work. The stable root is released exactly once in that
   * same section on every path; the settle-map removal at capture
   * is the exactly-once lifecycle claim, racing shutdown's detach
   * under the same lock.
   */
  static final class AdjustorSettle {
    final Fiber caller;
    final WaitEdge edge;
    private final ParsedAdjustor parsed;
    private final java.util.concurrent.atomic.AtomicBoolean settled =
        new java.util.concurrent.atomic.AtomicBoolean();
    volatile Fiber child;
    // Captured fields: written and read only inside settleLocked's
    // single RtsLock section.
    private Object result;
    private HsException raised;
    private String fault;

    AdjustorSettle(Fiber caller, WaitEdge edge, ParsedAdjustor parsed) {
      this.caller = caller;
      this.edge = edge;
      this.parsed = parsed;
    }

    void releaseRootQuietly() {
      parsed.release();
    }

    boolean isSettled() {
      return settled.get();
    }

    Object raisedPayload() {
      return raised == null ? null : raised.payload();
    }

    String raisedTag() {
      return raised == null ? null : raised.tag();
    }

    /**
     * Capture and settle a DONE child. Caller holds
     * {@link RtsLock#LOCK} (from {@code publishDoneLocked}, before
     * any done-storage release on every dispatch path — slow, fast,
     * fused batch, and bound finishes alike). The result is read
     * through {@link Fiber#readHandoffRef0}: by publication the
     * dispatcher has {@code saveAndUnmount()}ed the child, so the
     * result lives in {@code parkR0} and {@code r[0]} is the empty
     * unmounted lane.
     */
    void settleLocked(Scheduler sched) {
      if (!settled.compareAndSet(false, true)) {
        return;
      }
      Fiber done = child;
      if (done != null) {
        result = done.readHandoffRef0();
        raised = done.raised;
        fault = done.faultMessage();
      }
      try {
        if (raised != null) {
          // Forks the terminal fiber and transfers payload rooting
          // to its stack in this same lock section; the caller is
          // never woken (the process is exiting via Main).
          sched.forkAdjustorTerminalLocked(this, done.mask);
        } else if (fault != null) {
          postCompleteLocked(
              sched,
              0L,
              0,
              "REFUSED: " + parsed.opLabel + " callback faulted: " + fault);
        } else if ("void".equals(parsed.resultRep)) {
          if (isUnitResult(result)) {
            postCompleteLocked(sched, 0L, 0, null);
          } else {
            postCompleteLocked(
                sched,
                0L,
                0,
                "REFUSED: " + parsed.opLabel + " callback result is not the unit constructor");
          }
        } else if ("int64".equals(parsed.resultRep) || "word64".equals(parsed.resultRep)) {
          String conName =
              "int64".equals(parsed.resultRep)
                  ? "GHC.Internal.Int.I64#"
                  : "GHC.Internal.Word.W64#";
          String conSemantics =
              "int64".equals(parsed.resultRep) ? "int64" : "word64";
          // Pinned production lane reps (Linker.repCode): signed
          // int64 -> REP_INT, unsigned word64 -> REP_WORD. No widening:
          // the wrong-signedness rep refuses even with correct semantics.
          byte expectedRep =
              "int64".equals(parsed.resultRep) ? Abi.REP_INT : Abi.REP_WORD;
          if (result instanceof Con.W1 w
              && isExactConInfo(
                  w.info,
                  conName,
                  1,
                  new byte[] {expectedRep},
                  new String[] {conSemantics})) {
            long value = w.w0;
            postCompleteLocked(sched, value, value < 0L ? parsed.savedErrno : 0, null);
          } else {
            postCompleteLocked(
                sched,
                0L,
                0,
                "REFUSED: " + parsed.opLabel + " callback result is not a boxed " + conName);
          }
        } else if (result instanceof Con.W1 w) {
          long value = w.w0;
          postCompleteLocked(sched, value, value < 0L ? parsed.savedErrno : 0, null);
        } else if (boolResultValue(result) != null) {
          postCompleteLocked(sched, boolResultValue(result), 0, null);
        } else {
          postCompleteLocked(
              sched,
              0L,
              0,
              "REFUSED: " + parsed.opLabel + " callback result is not a boxed signed 64-bit int");
        }
      } finally {
        releaseRootQuietly();
        // Payload ownership moved to the terminal fiber's stack (or
        // the outcome was posted as a bare long/fault string): drop
        // the settle's Java references so no non-semantic root lingers.
        result = null;
        fault = null;
      }
    }

    /**
     * Abandon this settle at scheduler shutdown (caller holds
     * {@link RtsLock#LOCK}): no completion is posted and no terminal
     * fiber is forked; the root is released exactly once here.
     */
    void abandonLocked() {
      if (settled.compareAndSet(false, true)) {
        releaseRootQuietly();
      }
      result = null;
      raised = null;
      fault = null;
    }

    private void postCompleteLocked(Scheduler sched, long value, int errno, String failure) {
      sched.postToOwnerLocked(
          caller, new MessageSafeIoComplete(caller, edge, value, errno, failure));
    }
  }

  /**
   * Row-specific adjustor lane and {@link Blocker} (See Note [Safe
   * adjustor request]). Safe adjustor calls are uninterruptible: cancel
   * of a live settle reports {@code NOT_INTERRUPTIBLE} (the async stays
   * queued for post-completion delivery) and settled or absent reports
   * {@code LOST}; {@link #afterWake} unlinks exactly at owner
   * wake-apply. The settle record (which roots the callback through its
   * stable pin) rides the lane until that unlink.
   */
  static final class AdjustorLane implements Blocker {
    final java.util.ArrayDeque<AdjustorSettle> pending = new java.util.ArrayDeque<>();
    /** Submit handoff; guarded by {@link RtsLock#LOCK}. */
    AdjustorSettle linking;

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.UNINTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      AdjustorSettle s = linking;
      if (s == null || s.caller != fiber || s.edge != edge) {
        throw new IllegalStateException("AdjustorLane.link without a submitted request");
      }
      pending.addLast(s);
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      synchronized (RtsLock.LOCK) {
        for (AdjustorSettle s : pending) {
          if (s.caller == fiber && s.edge == token) {
            return s.isSettled() ? CancelResult.LOST : CancelResult.NOT_INTERRUPTIBLE;
          }
        }
        return CancelResult.LOST;
      }
    }

    @Override
    public void afterWake(Fiber fiber, Object token) {
      for (java.util.Iterator<AdjustorSettle> it = pending.iterator(); it.hasNext(); ) {
        AdjustorSettle s = it.next();
        if (s.caller == fiber && s.edge == token) {
          it.remove();
        }
      }
    }
  }

  static final AdjustorLane ADJUSTOR_LANE = new AdjustorLane();

  /**
   * True while exactly this lane links exactly this settle (caller
   * holds {@link RtsLock#LOCK}). The lane must be the admitted
   * singleton: a forged sibling lane never consults this registry.
   * Typed active-request check for the snapshot park classifier.
   */
  static boolean hasAdjustorWait(AdjustorLane lane, Fiber f, WaitEdge e) {
    if (lane != ADJUSTOR_LANE) {
      return false;
    }
    for (AdjustorSettle s : ADJUSTOR_LANE.pending) {
      if (s.caller == f && s.edge == e) {
        return true;
      }
    }
    return false;
  }

  /**
   * Heap-entry frame for an adjustor child with at least one argument:
   * pops itself and the first boxed argument, then applies the closure
   * in {@code r[0]} exactly as the synchronous upcall application does
   * (bare FUNCTION infos become PAPs; thunks are forced by the apply
   * path). Surplus arguments ride {@link ApplyFrame#ref()} frames below
   * it and the adjustor finish frame below those.
   */
  private static final class AdjustorEnterCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      Object val = f.r[0];
      f.popR();
      Object arg0 = f.popR();
      if (val instanceof Info info && info.kind == Abi.FUNCTION) {
        val = Pap.ofFunction(info);
      }
      return Apply.applyRef(f, val, arg0);
    }

    @Override
    public Info info(int label) {
      return AdjustorEnterFrame.FRAME;
    }
  }

  private static final class AdjustorEnterFrame {
    // refSlots 1: the first-argument slot pushed below this Info.
    static final Info FRAME =
        Info.block(
            new AdjustorEnterCode(), 0, Abi.RETURN_POINT, "<adjustor-enter>", 0, 1, 0, 1);
  }

  static Info adjustorEnterFrame() {
    return AdjustorEnterFrame.FRAME;
  }

  /**
   * Result tail for an adjustor child, mirroring
   * {@code finishUpcallValue}: force a thunk result (re-entering this
   * frame after the force), wrap a bare function, and apply the
   * trailing void formal when the result is still unsaturated. A
   * constructor result returns straight to the Stop frame below.
   */
  private static final class AdjustorFinishCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      Object val = f.r[0];
      f.popR();
      if (val instanceof Con) {
        return Abi.RETURN;
      }
      if (val instanceof Thunk || val instanceof ApStack) {
        f.pushInfo(AdjustorFinishFrame.FRAME);
        f.r[0] = val;
        return Abi.ENTER;
      }
      if (val instanceof Info info && info.kind == Abi.FUNCTION) {
        val = Pap.ofFunction(info);
      }
      if (val instanceof Pap pap) {
        f.pushInfo(AdjustorFinishFrame.FRAME);
        return Apply.applyVoid(f, pap);
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return AdjustorFinishFrame.FRAME;
    }
  }

  private static final class AdjustorFinishFrame {
    static final Info FRAME =
        Info.block(
            new AdjustorFinishCode(), 0, Abi.RETURN_POINT, "<adjustor-finish>", 0, 1, 0, 0);
  }

  static Info adjustorFinishFrame() {
    return AdjustorFinishFrame.FRAME;
  }

  /**
   * Scheduler-owned terminal fiber for a raised adjustor callback
   * (See Note [Safe adjustor request]): the payload rides r[0] above
   * this frame (refArgs 1, so census live-extent roots it from
   * capture until the exit request publishes). Each run settles one
   * layer as ordinary scheduled Haskell work — an unevaluated thunk
   * is ENTERed under this frame (a nested dynamic during forcing
   * parks this fiber and settles through the same lock-held post;
   * no recursive drive, no suppress flag, no spin), indirections
   * are chased locally, and SomeException layers are unwrapped
   * purely. The settled value then publishes the ordered
   * {@link RuntimeExitControl.Request} on the owning scheduler and
   * returns {@link Abi#EXIT_REQUEST}; Main performs the flush and
   * ordered shutdown exactly as for a requesting fiber. Runs
   * unlocked (fiber code), never under RtsLock.
   *
   * <p>Terminal exception handler (pinned {@code TopHandler}:
   * exceptions from {@code real_handler} are handled again): this
   * frame's {@link #unwind} is retained across every ENTER below
   * it — payload forcing, the lazy {@code ExitFailure} field
   * forcing, and reporting — so a second throw (e.g.
   * {@code throwIO (throw (ExitFailure 9))}) is caught here,
   * becomes the new settled payload/tag, and is handled again
   * instead of unwinding to {@code Stop.uncaught()} and stranding
   * the caller BLOCKED with no exit request. Re-handling is not
   * count-bounded: every finite rethrow chain settles its final
   * payload here, however many catches it takes (a fixed cap
   * would replace that payload's meaning with fallback exit 1).
   * Each re-handling step is scheduled work again — an ENTER of
   * the next thunk, or a raise re-delivery returning through the
   * Dispatcher loop — so fuel/yield accounting bounds every
   * dispatch quantum without bounding the chain. Reporting
   * failures never suppress publication. One Code instance
   * serves exactly one terminal fiber, so the pending-field
   * state below is per-fiber state.
   *
   * <p>Lazy exit code: pinned {@code ExitFailure Int} has a lazy
   * field, so reaching the constructor at WHNF does not evaluate
   * the code. When the settled value is {@code ExitFailure} with
   * an unevaluated field, that field is ENTERed as scheduled
   * Haskell work under this same handler (nested dynamic calls
   * during its evaluation settle through the lock-held post, as
   * for the payload), and the forced boxed word is the exit code.
   * A field (or SomeException payload) thunk already updated with
   * a cached raise is ENTERed, never chased past, so entry
   * re-delivers the RaiseClosure here; a blackholed payload thunk
   * is likewise ENTERed and waits for its evaluator to publish.
   *
   * <p>Note [Scheduled Haskell rendering of the outer SomeException]
   * Settling looks through {@code SomeException} layers to classify
   * {@code ExitCode} and find the payload, but the first (outermost)
   * {@code SomeException} constructor is the value pinned
   * {@code displayExceptionWithInfo} renders — type, message, and any
   * exception context (e.g. {@code HasCallStack}) live on it, not on the
   * unwrapped payload. So the settling loop captures that outer
   * constructor into {@link #retainedOuter} before unwrapping, and every
   * ENTER or cached-raise re-delivery after the capture roots it in a
   * stack ref slot below the retained {@code messageReturn} frame.
   * The frame carries five explicit ref slots (see
   * {@link #pushMessageRootsAndFrame}): retained outer
   * {@code SomeException}, settled {@code pendingRenderFallback}
   * payload, {@code pendingMessageCon}, {@code pendingHeadCons}, and
   * the lazy {@code ExitFailure} con {@code pendingFailure} — the last
   * rooted even when no outer was captured, so no guest value is ever
   * reachable solely from a Java field across an ENTER, yield, or
   * raise window. Java fields remain mirrors for control flow only;
   * a superseding throw ({@link #unwind}) or publication clears every
   * mirror. {@code ExitCode}
   * keeps precedence: a settled {@code ExitSuccess}/{@code ExitFailure}
   * publishes its silent code and the renderer is never entered. For
   * any other uncaught user exception with a retained outer and a
   * linked renderer (see {@link #beginRenderedReport}), the outer is
   * applied through a saturated {@link Pap.Saturated} enter under the
   * {@code messageReturn} frame — ordinary scheduled Haskell work on
   * this fiber, never a sub-scheduler or nested drive — and the
   * returned {@code String} is forced cell-by-cell by the existing
   * pending-message machinery and published verbatim (once) through
   * {@link TopHandler#reportRendered}. Absent linker/renderer,
   * wrong-shaped renderer, a non-{@code SomeException} payload, a
   * raising renderer, or a malformed/cyclic/over-cap rendered string
   * fails closed to the pre-existing {@code TopHandler.report}
   * publication at the original exit status; a renderer that raises
   * disables rendering for the rest of this terminal handling, so the
   * attempt is bounded to one saturated enter.
   */
  static final class AdjustorTerminalCode extends Code {
    private String tag;
    private final Info self;
    // Note [ErrorCall message continuation]
    // Keep every pending guest root in a declared reference slot
    // while ENTER or a cached-raise re-delivery runs, pushed by
    // pushMessageRootsAndFrame in this fixed order:
    //   [0] retainedOuter          (original outer SomeException)
    //   [1] pendingRenderFallback  (settled inner payload)
    //   [2] pendingMessageCon      (reporting/rendering con)
    //   [3] pendingHeadCons        (cons whose head is being forced)
    //   [4] pendingFailure         (ExitFailure con, lazy field forced)
    // Both normal return and unwind pop this entire frame once. The
    // ordinary terminal frame has no such slots, so never reuse it as
    // a message frame. Slot nulls are skipped by tracing; Java fields
    // are mirrors only, never sole roots, and every mirror is cleared
    // on supersession (unwind) and on publication.
    private final Info messageReturn =
        Info.block(this, 1, Abi.RETURN_POINT, "<adjustor-message>", 0, 1, 0, 5);
    /** STM_RETRY settled: publish fallback without forcing (see class doc). */
    private boolean fallback;
    /** ExitFailure con whose lazy field is being forced, or null. */
    private Object pendingFailure;

    // Note [Scheduled Haskell rendering of the outer SomeException]
    // retainedOuter is captured by the settling loop before the first
    // SomeException layer is unwrapped, and is a semantic root while
    // any post-capture ENTER or cached-raise re-delivery runs:
    // enterSettling / raiseCached push it in messageReturn slot [0]
    // below the retained frame for exactly that window — never solely
    // in this Java field. pendingRenderFallback (slot [1]) is the
    // settled inner payload the pre-existing report publishes if
    // rendering fails; it is slotted explicitly rather than relying
    // on reachability through the outer constructor's fields.
    // pendingFailure (slot [4]) likewise roots the lazy ExitFailure
    // con even when no outer was captured. pendingRenderMode covers both the saturated
    // renderer enter and the rendered-string forcing that follows it;
    // pendingSettlingRooted marks a rooted settling ENTER whose
    // result resumes the settling loop at label 1 instead of the
    // message segment walk. renderDisabled latches when the renderer
    // itself raises, bounding this terminal handling to one attempt.
    private Object retainedOuter;
    private Object pendingRenderFallback;
    private boolean pendingRenderMode;
    private boolean pendingSettlingRooted;
    private boolean renderDisabled;
    // See Note [Secondary IOException during exception reporting].
    private boolean failedWhileReporting;

    // Note [Terminal exception masks]
    // Reporting is a Haskell catch handler. As in CatchFrame, prevent
    // delivery during the handler except at interruptible operations,
    // retaining any stronger mask. A terminal handler never returns to
    // the raiser, so it has no mask restoration continuation.
    static int handlerMask(int mask) {
      return mask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : mask;
    }

    AdjustorTerminalCode(String tag) {
      this.tag = tag;
      this.self =
          Info.block(
              this, 0, Abi.RETURN_POINT, "<adjustor-terminal>", 0, 1, 0, 0);
    }

    Info frame() {
      return self;
    }

    /**
     * Terminal handler install (see class doc): a raise unwinding
     * into this frame is caught, never propagated to Stop. Pops
     * this frame, adopts the raised payload/tag as the new
     * payload to settle, clears the raise state (handler-install
     * discipline), reinstalls this frame for the reporting phase,
     * and continues into {@link #run} with the payload in r[0].
     * No catch count limits this: a finite chain of throws during
     * forcing is re-handled until its final payload settles. Each
     * re-handling charges one unit of scheduler fuel (below), so a
     * cached-raise chain — whose ENTER/re-deliver steps through
     * thunk entry charge none — yields at quantum exhaustion
     * instead of monopolizing the capability; an unbounded
     * self-rethrow cycle yields forever without publishing, and
     * every finite chain still settles. Only an STM_RETRY signal
     * arms {@link #fallback}, whose run publishes without forcing
     * again.
     */
    @Override
    public int unwind(Fiber f) {
      HsException raised = f.raised;
      if (raised == null) {
        return super.unwind(f);
      }
      f.popFrame(f.topInfo() == messageReturn ? messageReturn : self);
      // A throw while forcing the message enters the handler anew.
      f.mask = handlerMask(f.mask);
      tag = raised.tag();
      pendingFailure = null;
      // Only the report itself is inside disasterHandler's catch.
      // Remember this across ENTERs needed to settle the new exception.
      // An exception raised by that settling work starts a fresh phase.
      failedWhileReporting = pendingMessage != null;
      // A throw out of the scheduled renderer (or out of forcing its
      // rendered string) latches rendering off for this terminal
      // handling: the fresh payload below publishes through the
      // pre-existing report instead of re-entering the renderer that
      // just failed, so renderer attempts stay bounded to one.
      if (pendingRenderMode) {
        renderDisabled = true;
      }
      // A fresh throw supersedes the retained outer SomeException too:
      // the new payload's own outer (if any) is captured afresh by the
      // settling loop, never the stale one from the raising phase.
      retainedOuter = null;
      pendingRenderFallback = null;
      // A fresh throw while forcing an ErrorCall supersedes its message.
      clearPendingMessage();
      if (HsException.STM_RETRY.equals(tag)) {
        fallback = true;
      }
      f.raised = null;
      f.deliveringAsync = false;
      f.skipAsyncPoll = true;
      f.refreshPollFlags();
      f.clearStackOverflowFault();
      f.r[0] = raised.payload();
      f.pushInfo(self);
      f.next = self;
      // Charge this re-handling one fuel unit with the resume state
      // complete (payload in r[0], retained frame pushed, f.next set):
      // unwindRaise returns the result directly, bypassing the normal
      // Code.run fuel check. Yield explicitly at the quantum boundary.
      return --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
    }

    @Override
    public int run(int label, Fiber f) {
      Object cur = f.r[0];
      if (label == 1) {
        f.popFrame(messageReturn);
        int result = continuePendingMessage(f, cur);
        return result < 0 ? publishRetainedOrFallback(f, cur) : result;
      }
      f.popR();
      if (fallback) {
        return publishFallback(f, cur);
      }
      if (pendingFailure != null) {
        // Return from forcing the lazy ExitFailure field: cur is
        // the field's WHNF (a boxed word in genuine shapes).
        pendingFailure = null;
        return publishRequest(f, boxedWordCode(cur), false, cur);
      }
      return settleAndPublish(f, cur);
    }

    /**
     * Settle one payload value to its inner WHNF (thunks ENTERed as
     * scheduled work, {@code SomeException} layers looked through,
     * the outermost layer retained for rendering), force a lazy
     * {@code ExitFailure} field if present, and publish. Shared by
     * the label-0 entry and by label-1 resumes of rooted settling
     * ENTERs ({@link #enterSettling}); the caller has already handled
     * the STM_RETRY fallback and a completed lazy-field forcing.
     */
    private int settleAndPublish(Fiber f, Object cur) {
      for (int layer = 0; layer < 4; layer++) {
        if (cur instanceof Thunk.RaiseClosure rc) {
          // Cached raise held directly (no thunk left to enter):
          // re-deliver it as scheduled raising into this retained
          // handler, exactly as thunk entry delivers it, with any
          // post-capture roots slotted across the raise window.
          return raiseCached(f, rc.exception());
        }
        if (cur instanceof Thunk t) {
          int state = t.stateAcquire();
          if (state == Thunk.INDIRECTION) {
            Object next = t.payload();
            if (next == null) {
              break;
            }
            if (next instanceof Thunk.RaiseClosure) {
              // Already-raised thunk: ENTER the thunk itself so entry
              // re-delivers the cached RaiseClosure under this handler.
              // Chasing past it would expose the closure object and
              // bypass delivery, silently publishing exit 1.
              return enterSettling(f, cur);
            }
            cur = next;
            continue;
          }
          // UNEVALUATED or BLACKHOLE: ENTER as scheduled work. A
          // blackhole (this payload thunk included when it arrived
          // through a SomeException layer) waits for its evaluator to
          // publish; a self-owned hole raises <<loop>> in thunk
          // entry rather than hanging.
          return enterSettling(f, cur);
        }
        if (cur instanceof ApStack) {
          return enterSettling(f, cur);
        }
        // Capture the outermost SomeException as the rendering root
        // before unwrapping discards it (see the class note). Only
        // the first layer is retained: displayExceptionWithInfo
        // renders the value that was actually thrown.
        if (retainedOuter == null && isSomeExceptionCon(cur)) {
          retainedOuter = cur;
        }
        Object unwrapped = unwrapSomeException(cur);
        if (unwrapped == cur) {
          break;
        }
        cur = unwrapped;
      }
      // Lazy ExitFailure field: evaluate it through normal ENTER
      // semantics under this handler before reading the code (see
      // class doc). An already-evaluated field (possibly behind
      // indirection thunks) publishes from the CHASED value below —
      // pre-fix the chased result was discarded and publishExit
      // reread the raw thunk field, silently publishing 1. A field
      // still unevaluated, blackholed by a concurrent evaluator, or
      // behind a longer indirection chain is ENTERed as scheduled
      // work (blackhole waits park here until the owner publishes);
      // a torn null-payload indirection fails closed via publishExit.
      if (HsException.USER.equals(tag) && isExitFailure(cur)) {
        Object rawField = exitFailureField((Con) cur);
        Object field = chaseIndirection(rawField);
        if (field instanceof Thunk.RaiseClosure rc) {
          // The lazy field thunk already raised (e.g. the same shared
          // thunk forced earlier): ENTER the raw thunk so scheduled
          // entry re-delivers the cached RaiseClosure under this
          // handler (throw ExitFailure 9 publishes silent 9). Chasing
          // stripped the thunk and fell through to exitFailureCode,
          // silently publishing 1 pre-fix. A directly held closure
          // has no thunk to enter and is re-delivered by raising.
          if (rawField instanceof Thunk) {
            pendingFailure = cur;
            return enterSettling(f, rawField);
          }
          pendingFailure = cur;
          return raiseCached(f, rc.exception());
        }
        boolean tornIndirection = field instanceof Thunk t
            && t.stateAcquire() == Thunk.INDIRECTION && t.payload() == null;
        if (!tornIndirection && (field instanceof Thunk || field instanceof ApStack)) {
          pendingFailure = cur;
          return enterSettling(f, field);
        }
        if (field instanceof Con.W1 || field instanceof Number) {
          return publishRequest(f, boxedWordCode(field), false, cur);
        }
      }
      return publishExit(f, cur);
    }

    /** Pure indirection chase (bounded); anything else passes through. */
    private static Object chaseIndirection(Object value) {
      Object cur = value;
      for (int layer = 0; layer < 4 && cur instanceof Thunk t
          && t.stateAcquire() == Thunk.INDIRECTION; layer++) {
        Object next = t.payload();
        if (next == null) {
          break;
        }
        cur = next;
      }
      return cur;
    }

    /** ExitFailure match on a settled WHNF value. */
    private static boolean isExitFailure(Object value) {
      return value instanceof Con con && con.info != null && con.info.name != null
          && ("GHC.Internal.IO.Exception.ExitFailure".equals(con.info.name)
              || con.info.name.endsWith(":GHC.Internal.IO.Exception.ExitFailure"));
    }

    /** The first reference field of an ExitFailure con (its Int field). */
    private static Object exitFailureField(Con con) {
      return switch (con) {
        case Con.R1 r1 -> r1.r0;
        case Con.R2 r2 -> r2.r0;
        case Con.W1R1 w1r1 -> w1r1.r0;
        default -> null;
      };
    }

    /** Code from an already-forced boxed Int field; unreadable shapes fail closed to 1. */
    private static int boxedWordCode(Object field) {
      Object chased = chaseIndirection(field);
      if (chased instanceof Con.W1 w1) {
        return (int) w1.w0;
      }
      if (chased instanceof Number n) {
        return n.intValue();
      }
      return 1;
    }

    /**
     * STM_RETRY fallback: publish the tag-derived request with no
     * further forcing, so a retry signal cannot spin this fiber by
     * re-forcing its own payload. Reporting is best-effort (see
     * {@link #publishRequest}).
     */
    private int publishFallback(Fiber f, Object settled) {
      int code = HsException.STACK_OVERFLOW.equals(tag) ? 2 : 1;
      return publishRequest(f, code, true, settled);
    }

    /** Publish the ordered request; a reporting failure never suppresses it. */
    private int publishRequest(Fiber f, int code, boolean report, Object settled) {
      // Terminal publication ends every pending phase: the retained
      // outer, the render fallback, and any rooted ENTER state are
      // dropped before reporting, so no stale root can be consumed by
      // a later settling of this (single-use) terminal code.
      retainedOuter = null;
      pendingRenderFallback = null;
      pendingFailure = null;
      clearPendingMessage();
      if (report) {
        try {
          Scheduler sched = f.scheduler;
          String prog = sched != null ? sched.programName : null;
          if (prog == null || prog.isEmpty()) {
            prog = Main.activeProgramName != null ? Main.activeProgramName : "ghc-jvm";
          }
          System.err.print(failedWhileReporting && HsException.USER.equals(tag)
                  && TopHandler.isIOException(settled)
              ? TopHandler.reportingFailure(prog)
              : TopHandler.report(prog, settled));
          System.err.flush();
        } catch (Throwable reportingFailed) {
          // A reporting failure must never strand the ordered
          // publication below.
        }
      }
      Scheduler sched = f.scheduler;
      if (sched != null) {
        sched.exitRequest =
            new RuntimeExitControl.Request(code, false, RuntimeExitControl.Kind.EXIT);
      }
      return Abi.EXIT_REQUEST;
    }

    private int publishExit(Fiber f, Object settled) {
      int code;
      boolean report;
      if (HsException.USER.equals(tag)) {
        Integer exitCode = pureExitCode(settled);
        if (exitCode != null) {
          code = exitCode;
          report = false;
        } else {
          if (failedWhileReporting && TopHandler.isIOException(settled)) {
            return publishRequest(f, 1, true, settled);
          }
          // Haskell rendering first (see the class note): with the
          // outer SomeException retained and a linked renderer, the
          // saturated enter below supersedes the Java-side ErrorCall
          // forcing; without one, beginRenderedReport answers -1 and
          // the pre-existing forcing/report path runs unchanged.
          int rendered = beginRenderedReport(f, settled);
          if (rendered >= 0) {
            return rendered;
          }
          Object unwrapped =
              chaseIndirection(TopHandler.chaseEvaluatedThunk(unwrapSomeException(settled)));
          if (unwrapped instanceof Con con && TopHandler.isErrorCallName(con.info.name)) {
            Object field = TopHandler.errorCallField(con);
            if (field != null && TopHandler.materializedHsString(field) == null) {
              // Real lazy payload: force the spine as scheduled ENTER work
              // under this retained frame (never a nested drive from the
              // rendering helper). A raise during forcing unwinds into
              // this handler above and is published normally.
              pendingMessageCon = con;
              pendingMessage = new StringBuilder();
              pendingMessageSeen =
                  java.util.Collections.newSetFromMap(new java.util.IdentityHashMap<>());
              int begun = processMessageSegment(f, field);
              if (begun >= 0) {
                return begun;
              }
              clearPendingMessage();
            }
          }
          code = 1;
          report = true;
        }
      } else if (HsException.STACK_OVERFLOW.equals(tag)) {
        code = 2;
        report = true;
      } else {
        code = 1;
        report = true;
      }
      return publishRequest(f, code, report, settled);
    }

    // See Note [ErrorCall message continuation]. The seen set prevents
    // cycles. A stream of fresh cells also needs a finite reporting limit.
    private static final int MAX_MESSAGE_CHARS = 65536;
    private Object pendingMessageCon;
    private StringBuilder pendingMessage;
    // Administrative cycle index only: an identity set of cons cells
    // already walked, used solely to fail closed on a cyclic spine.
    // Live cells are reached through ordinary guest edges, including
    // the current ENTER argument and slotted payloads. A consumed
    // prefix may have no such edges. This set gives those cells no
    // semantic liveness and is discarded on unwind or publication.
    private java.util.Set<Object> pendingMessageSeen;
    /** Cons cell whose head char is being forced, or null when a spine segment is expected. */
    private Con pendingHeadCons;
    private void clearPendingMessage() {
      pendingMessageCon = null;
      pendingMessage = null;
      pendingMessageSeen = null;
      pendingHeadCons = null;
      // The render and rooted-settling phases ride the same slots:
      // clearing the message state always ends both phases. Callers
      // that need the mode capture it before clearing.
      pendingRenderMode = false;
      pendingSettlingRooted = false;
    }

    /**
     * Fail closed: publish the retained ErrorCall, or the fallback,
     * exit 1. In render mode the retained payload is the settled
     * inner exception (the pre-existing report input), never the
     * outer SomeException kept only as the rendering root.
     */
    private int publishRetainedOrFallback(Fiber f, Object fallback) {
      Object retained = pendingRenderMode ? pendingRenderFallback : pendingMessageCon;
      clearPendingMessage();
      return publishRequest(f, 1, true, retained != null ? retained : fallback);
    }

    /**
     * Re-deliver a cached RaiseClosure under the retained frame: ENTER
     * the owning thunk when one exists (scheduled thunk entry
     * re-delivers it there); a directly held closure has no thunk to
     * enter, so push frame+roots first and only then raise into it.
     * Never raise directly from run()/publishExit, whose frame this
     * code may already have popped.
     */
    private int redeliverRaise(Fiber f, Object owningThunk, Thunk.RaiseClosure rc) {
      if (owningThunk instanceof Thunk || owningThunk instanceof ApStack) {
        return enterPending(f, owningThunk);
      }
      if (!pushMessageRootsAndFrame(f)) return f.reserveFailed();
      return f.raise(rc.exception());
    }

    /** Consume one ENTER result; -1 means malformed: publishExit fails closed to the retained ErrorCall. */
    private int continuePendingMessage(Fiber f, Object settled) {
      if (pendingFailure != null) {
        // Rooted lazy-ExitFailure-field ENTER completed (the plain
        // self-frame ENTER returns at label 0 instead): ExitCode
        // precedence is absolute, so publish the forced code silently
        // and never reach the renderer.
        pendingFailure = null;
        retainedOuter = null;
        pendingRenderFallback = null;
        clearPendingMessage();
        return publishRequest(f, boxedWordCode(settled), false, settled);
      }
      if (pendingSettlingRooted) {
        // Rooted settling ENTER completed: resume settling the fresh
        // WHNF. The message mirrors held only the outer root during
        // the ENTER and are dropped here (clearPendingMessage also
        // ends the rooted phase); retainedOuter / pendingRender-
        // Fallback stay captured until publication or a superseding
        // throw, and pendingFailure is null on this branch (handled
        // above when set).
        clearPendingMessage();
        return settleAndPublish(f, settled);
      }
      if (pendingMessage == null || pendingMessageSeen == null) {
        return -1;
      }
      if (pendingHeadCons != null) {
        Con cons = pendingHeadCons;
        Object head = TopHandler.chaseEvaluatedThunk(settled);
        if (head instanceof Thunk.RaiseClosure rc) {
          // Owning thunk: the cons head field, else the settled thunk.
          Object rawHead = ListOps.consHead(cons);
          Object owning =
              rawHead instanceof Thunk || rawHead instanceof ApStack ? rawHead : settled;
          return redeliverRaise(f, owning, rc);
        }
        if (!TopHandler.appendHsChar(pendingMessage, head)) {
          return -1;
        }
        pendingHeadCons = null;
        return processMessageSegment(f, ListOps.consTail(cons));
      }
      return processMessageSegment(f, settled);
    }

    /**
     * Walk materialized cells purely until the next unevaluated cell/head,
     * which is ENTERed as scheduled work under this frame. Malformed
     * segments and cap breaches fail closed to the retained ErrorCall;
     * -1 is returned only for an unreadable head char (caller decides).
     */
    private int processMessageSegment(Fiber f, Object segment) {
      Object cur = segment;
      while (true) {
        if (pendingMessage == null
            || pendingMessageSeen == null
            || pendingMessage.length() > MAX_MESSAGE_CHARS
            || pendingMessageSeen.size() > MAX_MESSAGE_CHARS) {
          // Malformed stash, or an infinite lazy spine (fresh cells
          // forever, no cycle to detect): fail closed bounded.
          return publishRetainedOrFallback(f, cur);
        }
        Object chased = TopHandler.chaseEvaluatedThunk(cur);
        if (chased instanceof Thunk.RaiseClosure rc) {
          Object owning = cur instanceof Thunk || cur instanceof ApStack ? cur : null;
          return redeliverRaise(f, owning, rc);
        }
        if (chased instanceof Thunk || chased instanceof ApStack) {
          return enterPending(f, cur instanceof Thunk || cur instanceof ApStack ? cur : chased);
        }
        if (chased instanceof String s) {
          if (pendingMessage.length() + s.length() > MAX_MESSAGE_CHARS) {
            return publishRetainedOrFallback(f, cur);
          }
          pendingMessage.append(s);
          return publishForcedMessage(f);
        }
        if (!(chased instanceof Con con)) {
          return publishRetainedOrFallback(f, cur);
        }
        if (TopHandler.isNilCell(con)) {
          return publishForcedMessage(f);
        }
        if (!TopHandler.isConsCell(con)) {
          return publishRetainedOrFallback(f, cur);
        }
        if (!pendingMessageSeen.add(con)) {
          // Cyclic spine: fail closed to the report for the retained
          // ErrorCall instead of chasing forever.
          return publishRetainedOrFallback(f, con);
        }
        Object head = ListOps.consHead(con);
        Object headChased = TopHandler.chaseEvaluatedThunk(head);
        if (headChased instanceof Thunk.RaiseClosure rc) {
          Object owning = head instanceof Thunk || head instanceof ApStack ? head : null;
          return redeliverRaise(f, owning, rc);
        }
        if (headChased instanceof Thunk || headChased instanceof ApStack) {
          pendingHeadCons = con;
          return enterPending(f, head instanceof Thunk || head instanceof ApStack ? head : headChased);
        }
        if (!TopHandler.appendHsChar(pendingMessage, headChased)) {
          return -1;
        }
        cur = ListOps.consTail(con);
      }
    }

    /**
     * ENTER one settling thunk as scheduled work. With no pending
     * guest root this is the plain self-frame enter. Once any root
     * is pending — the captured outer {@code SomeException} after
     * unwrapping, or a lazy {@code ExitFailure} con even without an
     * outer — all five roots are slotted below the retained
     * {@code messageReturn} frame (see the class note) and the
     * result resumes {@link #settleAndPublish} at label 1; a lazy
     * {@code ExitFailure} field forced this way completes through the
     * {@code pendingFailure} branch of {@link #continuePendingMessage}
     * instead. No nested drive either way: the dispatcher owns the
     * evaluated work.
     */
    private int enterSettling(Fiber f, Object thunk) {
      if (!hasRootedPending()) {
        f.pushInfo(self);
        f.r[0] = thunk;
        return Abi.ENTER;
      }
      // Rooted window: slot [0] carries retainedOuter (possibly null
      // when only pendingFailure is pending), slot [4] carries the
      // lazy ExitFailure con even without an outer. pendingMessageCon
      // mirrors retainedOuter for the legacy message readers; the
      // slot, not the mirror, is the root. A pendingFailure ENTER
      // completes through the pendingFailure branch of
      // continuePendingMessage, ahead of the settlingRooted resume.
      pendingMessageCon = retainedOuter;
      pendingMessage = null;
      pendingMessageSeen = null;
      pendingHeadCons = null;
      pendingSettlingRooted = true;
      if (!pushMessageRootsAndFrame(f)) return f.reserveFailed();
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    /**
     * The linked {@code displayExceptionWithInfo} entry for this
     * fiber's program, resolved and shape-checked (arity 1:
     * lifted in, lifted out), or null when there is none. A missing
     * scheduler, missing program linker, absent renderer, or a
     * wrong-shaped entry all answer null: rendering is an
     * enhancement of the terminal report, never a link or startup
     * requirement, and every null here fails closed to the
     * pre-existing Java-side report in {@link #publishExit}.
     */
    private static Info exceptionRendererInfo(Fiber f) {
      Scheduler sched = f == null ? null : f.scheduler;
      Linker linker = sched == null ? null : sched.programLinker();
      if (linker == null) {
        return null;
      }
      final Info renderer;
      try {
        renderer = linker.exceptionRenderer();
      } catch (RuntimeException refused) {
        return null;
      }
      if (renderer == null) {
        return null;
      }
      Info eff = Linker.resolvedImportTarget(renderer);
      boolean shaped =
          eff != null
              && eff.kind == Abi.FUNCTION
              && eff.formalArity == 1
              && eff.wordArgs == 0
              && eff.refArgs == 1;
      return shaped ? eff : null;
    }

    /**
     * Begin scheduled Haskell rendering of the retained outer
     * {@code SomeException}: root it below the {@code messageReturn}
     * frame and saturated-enter the linked renderer on this fiber.
     * The renderer returns at label 1 into
     * {@link #continuePendingMessage}, which then forces the returned
     * {@code String} with the same bounded segment walk as an
     * {@code ErrorCall} message; {@link #publishForcedMessage}
     * publishes it verbatim in render mode. Returns -1 when rendering
     * is unavailable (disabled, no retained outer, no linked or
     * wrong-shaped renderer) so the caller falls through to the
     * pre-existing report unchanged.
     */
    private int beginRenderedReport(Fiber f, Object settled) {
      if (renderDisabled || retainedOuter == null) {
        return -1;
      }
      Info renderer = exceptionRendererInfo(f);
      if (renderer == null) {
        return -1;
      }
      Object outer = retainedOuter;
      pendingRenderFallback = settled;
      pendingMessageCon = outer;
      pendingMessage = new StringBuilder();
      pendingMessageSeen =
          java.util.Collections.newSetFromMap(new java.util.IdentityHashMap<>());
      pendingHeadCons = null;
      pendingRenderMode = true;
      pendingSettlingRooted = false;
      if (!pushMessageRootsAndFrame(f)) return f.reserveFailed();
      Pap.Saturated sat = new Pap.Saturated(renderer, new long[0], new Object[] {outer});
      return Pap.enter(f, sat);
    }

    private int enterPending(Fiber f, Object thunk) {
      if (!pushMessageRootsAndFrame(f)) return f.reserveFailed();
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    /**
     * Push every pending guest root as a semantic-root stack ref slot
     * below the retained frame, for the duration of one ENTER or
     * cached-raise re-delivery (see the pending-state notes above).
     * Exactly five slots, always, in fixed order: retainedOuter,
     * pendingRenderFallback, pendingMessageCon, pendingHeadCons,
     * pendingFailure. Null slots are skipped by tracing. The Java
     * fields are mirrors read back after the window; they are never
     * the sole root across the window.
     */
    private boolean pushMessageRootsAndFrame(Fiber f) {
      if (!f.reserve(0, 6)) return false;
      f.pushR(retainedOuter);
      f.pushR(pendingRenderFallback);
      f.pushR(pendingMessageCon);
      f.pushR(pendingHeadCons);
      f.pushR(pendingFailure);
      f.pushInfo(messageReturn);
      return true;
    }

    /** True when any guest mirror needs a rooted window. */
    private boolean hasRootedPending() {
      return retainedOuter != null
          || pendingRenderFallback != null
          || pendingMessageCon != null
          || pendingHeadCons != null
          || pendingFailure != null;
    }

    /**
     * Re-deliver a directly held cached raise (no thunk to ENTER)
     * into this retained handler with every pending guest root
     * slotted below the frame, exactly as a rooted ENTER keeps them
     * rooted across a yield inside the window. With nothing pending
     * the plain self frame (zero slots) suffices. The raise unwinds
     * into {@link #unwind}, which supersedes and clears all mirrors.
     */
    private int raiseCached(Fiber f, HsException ex) {
      if (!hasRootedPending()) {
        f.pushInfo(self);
        return f.raise(ex);
      }
      if (!pushMessageRootsAndFrame(f)) return f.reserveFailed();
      return f.raise(ex);
    }

    /**
     * Publish exit 1 with the fully forced message; reporting mirrors
     * publishRequest and never suppresses it. In render mode the
     * forced text is the Haskell renderer's own output and publishes
     * verbatim through {@link TopHandler#reportRendered} — the
     * {@code ErrorCall} overload would prepend a second type line
     * over text that already contains one.
     */
    private int publishForcedMessage(Fiber f) {
      Object con = pendingMessageCon;
      boolean rendered = pendingRenderMode;
      String message = pendingMessage.toString();
      clearPendingMessage();
      try {
        Scheduler sched = f.scheduler;
        String prog = sched != null ? sched.programName : null;
        if (prog == null || prog.isEmpty()) {
          prog = Main.activeProgramName != null ? Main.activeProgramName : "ghc-jvm";
        }
        System.err.print(
            rendered ? TopHandler.reportRendered(prog, message) : TopHandler.report(prog, con, message));
        System.err.flush();
      } catch (Throwable reportingFailed) {
        // As in publishRequest: a reporting throw must never strand publication.
      }
      return publishRequest(f, 1, false, con);
    }

    /** ExitCode match on an already-settled WHNF value (no forcing). */
    private static Integer pureExitCode(Object value) {
      if (!(value instanceof Con con) || con.info == null || con.info.name == null) {
        return null;
      }
      String name = con.info.name;
      if ("GHC.Internal.IO.Exception.ExitSuccess".equals(name)
          || name.endsWith(":GHC.Internal.IO.Exception.ExitSuccess")) {
        return 0;
      }
      if ("GHC.Internal.IO.Exception.ExitFailure".equals(name)
          || name.endsWith(":GHC.Internal.IO.Exception.ExitFailure")) {
        return exitFailureCode(con);
      }
      return null;
    }

    @Override
    public Info info(int label) {
      return label == 1 ? messageReturn : self;
    }
  }

  /** Per-terminal code+frame pair (the tag rides the Code instance). */
  static AdjustorTerminalCode newAdjustorTerminalCode(String tag) {
    return new AdjustorTerminalCode(tag);
  }

  private static final java.util.List<java.lang.foreign.SymbolLookup> EMBEDDED_LOOKUPS =
      new java.util.concurrent.CopyOnWriteArrayList<>();
  private static volatile java.util.List<java.lang.foreign.SymbolLookup> cachedUserLookups;

  static void registerEmbeddedLibrary(String entryName, byte[] bytes) {
    if (bytes == null || bytes.length == 0) {
      return;
    }
    String suffix = ".dylib";
    int dot = entryName.lastIndexOf('.');
    if (dot >= 0) {
      suffix = entryName.substring(dot);
    }
    try {
      // W21-2: reuse the verified AMFI-cached inode for user dylibs when
      // possible (same content-addressed cache as NativeAssets); any anomaly
      // falls back to the legacy fresh temp write below.
      java.nio.file.Path tmp = tryLinkCachedUserLib(entryName, bytes, suffix);
      if (tmp == null) {
        tmp = java.nio.file.Files.createTempFile("ghcjvm-user-cbits-", suffix);
        java.nio.file.Files.write(tmp, bytes);
      }
      try {
        java.lang.foreign.SymbolLookup sl =
            java.lang.foreign.SymbolLookup.libraryLookup(
                tmp, java.lang.foreign.Arena.global());
        EMBEDDED_LOOKUPS.add(sl);
        // W16-1: retain the image for binary leaf verification (the temp
        // file is deleted below). Bounded by the embedded library count.
        EMBEDDED_IMAGES.put(sl, bytes);
        cachedUserLookups = null;
        cachedUserEntries = null;
        // Library set changed: drop cached downcall plans (D-072) and the
        // derived verified-leaf handle cache (B3: a shadowing library must
        // never keep serving the shadowed binary's handle).
        DOWNCALL_PLANS.clear();
        UnsafeFfiFastPath.clearVerifiedLeafCache();
        exportStubsDirty = true;
      } finally {
        java.nio.file.Files.deleteIfExists(tmp);
      }
    } catch (Throwable t) {
      throw new IllegalStateException(
          "failed to load embedded native library " + entryName + ": " + t, t);
    }
  }

  /**
   * W21-2: hard-links the verified content-addressed cache inode for a user
   * FFI dylib into a fresh temp path for immediate {@code libraryLookup} (the
   * caller unlinks it right after, as before; the cache inode persists).
   * Returns null on ANY anomaly (bad name, disabled seam, unsafe cache,
   * missing hardlink support); the caller then uses the legacy fresh write.
   */
  private static java.nio.file.Path tryLinkCachedUserLib(
      String entryName, byte[] bytes, String suffix) {
    try {
      if (entryName == null || bytes == null || bytes.length == 0) {
        return null;
      }
      if (suffix == null || !suffix.matches("[A-Za-z0-9._-]+")) {
        return null;
      }
      String base = entryName.substring(entryName.lastIndexOf('/') + 1);
      java.nio.file.Path cached = NativeAssets.cachedFileForBytes(base, bytes);
      if (cached == null) {
        return null;
      }
      byte[] nonce = new byte[4];
      new java.security.SecureRandom().nextBytes(nonce);
      StringBuilder hex = new StringBuilder(8);
      for (byte b : nonce) {
        hex.append(Character.forDigit((b >> 4) & 0xF, 16));
        hex.append(Character.forDigit(b & 0xF, 16));
      }
      java.nio.file.Path tmp =
          java.nio.file.Path.of(System.getProperty("java.io.tmpdir", ""))
              .resolve(
                  "ghcjvm-user-cbits-"
                      + ProcessHandle.current().pid()
                      + "-"
                      + hex
                      + suffix);
      java.nio.file.Files.createLink(tmp, cached);
      try {
        java.nio.file.Files.setPosixFilePermissions(
            tmp, java.nio.file.attribute.PosixFilePermissions.fromString("rw-------"));
      } catch (Exception ignored) {
        // Best effort on non-POSIX filesystems; the temp is unlinked below.
      }
      return tmp;
    } catch (Exception e) {
      return null;
    }
  }

  /** Package-private test seam: prepend a temporary SymbolLookup and flush plan caches. */
  static void addTestLookupForCheck(java.lang.foreign.SymbolLookup lookup) {
    EMBEDDED_LOOKUPS.add(0, lookup);
    cachedUserLookups = null;
    cachedUserEntries = null;
    DOWNCALL_PLANS.clear();
    // B3: the library set changed; the derived verified-leaf cache flushes too.
    UnsafeFfiFastPath.clearVerifiedLeafCache();
  }

  /** Package-private test seam: remove a temporary SymbolLookup and flush plan caches. */
  static void removeTestLookupForCheck(java.lang.foreign.SymbolLookup lookup) {
    EMBEDDED_LOOKUPS.remove(lookup);
    EMBEDDED_IMAGES.remove(lookup);
    cachedUserLookups = null;
    cachedUserEntries = null;
    DOWNCALL_PLANS.clear();
    // B3: the library set changed; the derived verified-leaf cache flushes too.
    UnsafeFfiFastPath.clearVerifiedLeafCache();
  }
  private static final java.lang.invoke.MethodHandle MH_FFLUSH = initFflush();
  private static final long LIBC_FREE_ADDR = initLibcFreeAddr();
  /** D-083: cached libc free handle, resolved once at class init. */
  private static final java.lang.invoke.MethodHandle MH_LIBC_FREE = initLibcFree();
  /**
   * W252-09: cached libc realloc handle for the pinned {@link #realloc}
   * libc-heap-borrow leg (See Note [W252-09 Pinned alloc family]).
   * {@code (ADDRESS size_t)->ADDRESS}; null when libc exposes no realloc.
   */
  private static final java.lang.invoke.MethodHandle MH_LIBC_REALLOC = initLibcRealloc();

  private static java.lang.invoke.MethodHandle initFflush() {
    try {
      java.lang.foreign.Linker linker = java.lang.foreign.Linker.nativeLinker();
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          linker.defaultLookup().find("fflush");
      if (sym.isPresent()) {
        return linker.downcallHandle(
            sym.get(),
            java.lang.foreign.FunctionDescriptor.of(
                java.lang.foreign.ValueLayout.JAVA_INT,
                java.lang.foreign.ValueLayout.ADDRESS));
      }
    } catch (Throwable ignored) {
    }
    return null;
  }

  private static long initLibcFreeAddr() {
    try {
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find("free");
      if (sym.isPresent()) {
        return sym.get().address();
      }
    } catch (Throwable ignored) {
    }
    return 0L;
  }

  private static java.lang.invoke.MethodHandle initLibcFree() {
    try {
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find("free");
      if (sym.isPresent()) {
        return java.lang.foreign.Linker.nativeLinker()
            .downcallHandle(
                sym.get(),
                java.lang.foreign.FunctionDescriptor.ofVoid(
                    java.lang.foreign.ValueLayout.ADDRESS));
      }
    } catch (Throwable ignored) {
    }
    return null;
  }

  private static java.lang.invoke.MethodHandle initLibcRealloc() {
    try {
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find("realloc");
      if (sym.isPresent()) {
        return java.lang.foreign.Linker.nativeLinker()
            .downcallHandle(
                sym.get(),
                java.lang.foreign.FunctionDescriptor.of(
                    java.lang.foreign.ValueLayout.ADDRESS,
                    java.lang.foreign.ValueLayout.ADDRESS,
                    java.lang.foreign.ValueLayout.JAVA_LONG));
      }
    } catch (Throwable ignored) {
    }
    return null;
  }

  /** D-069/D-083: libc heap allocators whose pointer results are libc-owned. */
  private static boolean isLibcHeapAllocator(String cleanSym) {
    return switch (cleanSym) {
      case "calloc", "realloc", "malloc", "strdup", "strndup", "aligned_alloc", "valloc",
          "realpath" ->
        true;
      default -> false;
    };
  }

  /**
   * W11-3: strict, sound allowlist of guaranteed {@code O(1)} bounded
   * scalar/byte-order/math leaf C functions for the JDK 25 {@code
   * Linker.Option.critical(false)} fast downcall (no safepoint {@code
   * _thread_in_Java -> _thread_in_native} transition). A {@code critical}
   * target MUST be a pure non-blocking leaf: never block, never take
   * unbounded time, never invoke an upcall back into Java (calling back
   * into Java from a {@code critical} downcall crashes/aborts HotSpot).
   *
   * <p>The allowlist is exact: guaranteed {@code O(1)} libc/libm scalar,
   * byte-order, and math leaves only. Length-dependent routines ({@code
   * strlen}, {@code memcmp}, {@code memcpy}, {@code memmove}, {@code
   * memset}, {@code memchr}, {@code strcmp}, {@code strncmp}) take
   * unbounded time on large buffers/strings, delay JVM safepoints and GC,
   * and are never critical. Benchmark helper names ({@code
   * bench_transform}, {@code bench_noop}) are never hardcoded in the
   * production RTS. {@code bench_call_cb} is deliberately absent: it
   * invokes a callback into Java.
   *
   * <p>W11-8 (P1-1/P1-2): {@code critical(false)} additionally requires
   * verified unshadowed {@code defaultLookup()} provenance (see {@link
   * #isFromUnshadowedDefaultLookup}): a shadowed or dynamic/upcall target
   * is never critical even when its name is allowlisted.
   *
   * <p>Deny-first: any symbol containing a blocking/callback/allocating
   * substring, any fd-ordering symbol, any libc-heap allocator, or any
   * CAPI-printf symbol is never critical (fail closed).
   */
  private static final java.util.Set<String> CRITICAL_LEAF_SYMBOLS =
      java.util.Set.of(
          "abs", "labs", "llabs", "imaxabs",
          "htonl", "htons", "ntohl", "ntohs",
          "fabs",
          "sin", "cos", "tan", "asin", "acos", "atan", "atan2",
          "sinh", "cosh", "tanh", "asinh", "acosh", "atanh",
          "exp", "exp2", "expm1", "log", "log2", "log10", "log1p",
          "pow", "sqrt", "cbrt", "hypot",
          "ceil", "floor", "trunc", "round", "rint", "nearbyint",
          "fmod", "remainder", "copysign", "fmax", "fmin", "fdim", "fma",
          "ldexp", "scalbn", "ilogb", "logb",
          "erf", "erfc", "lgamma", "tgamma",
          "j0", "j1", "y0", "y1");

  /** W11-3: substrings that disqualify a symbol from {@code critical}. */
  private static final String[] CRITICAL_DENY_SUBSTRINGS = {
    "callback", "upcall", "reenter", "sleep", "wait", "read", "write", "open",
    "close", "flush", "printf", "malloc", "free", "realloc", "calloc", "mmap",
    "munmap", "fork", "exec", "kill", "raise", "abort", "exit"
  };

  /**
   * W11-3: whether {@code cleanSym} may use {@code
   * Linker.Option.critical(false)}. Exact allowlist match plus deny-first
   * guards (blocking/callback/allocating substrings, fd-ordering,
   * heap-allocator, CAPI-printf shapes). Package-visible for the W11-3
   * check.
   */
  static boolean isCriticalLeafSymbol(String cleanSym) {
    if (cleanSym == null || cleanSym.isEmpty()) {
      return false;
    }
    if (!CRITICAL_LEAF_SYMBOLS.contains(cleanSym)) {
      return false;
    }
    String lower = cleanSym.toLowerCase(java.util.Locale.ROOT);
    for (String deny : CRITICAL_DENY_SUBSTRINGS) {
      if (lower.contains(deny)) {
        return false;
      }
    }
    if (isFdOrderingSymbol(cleanSym) || isLibcHeapAllocator(cleanSym)) {
      return false;
    }
    return true;
  }

  /**
   * W11-8 (P1-2): whether {@code targetSeg} is the unshadowed system
   * {@code defaultLookup()} resolution of {@code resolvedName}: none of the
   * non-default lookups in {@link #userLookups()} (embedded libraries and
   * {@code ghcjvm.user.libs}, i.e. indices {@code 0 .. size - 2}) may
   * contain the name, and {@code Linker.nativeLinker().defaultLookup()}
   * must resolve to the same address. An embedded or user library that
   * shadows {@code abs}/{@code sin} (which may block or re-enter Haskell)
   * must never take the {@code critical(false)} fast path. No nested class
   * is introduced: the check compares lookup membership and addresses
   * directly.
   */
  private static boolean isFromUnshadowedDefaultLookup(
      String resolvedName, java.lang.foreign.MemorySegment targetSeg) {
    if (resolvedName == null || resolvedName.isEmpty() || targetSeg == null) {
      return false;
    }
    try {
      java.util.List<java.lang.foreign.SymbolLookup> lookups = userLookups();
      for (int i = 0; i + 1 < lookups.size(); i++) {
        try {
          if (lookups.get(i).find(resolvedName).isPresent()) {
            return false;
          }
        } catch (Throwable ignored) {
          // A refusing lookup is not a shadow: keep checking.
        }
      }
      java.util.Optional<java.lang.foreign.MemorySegment> def =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find(resolvedName);
      return def.isPresent() && def.get().address() == targetSeg.address();
    } catch (Throwable ignored) {
      return false;
    }
  }

  /**
   * W11-3: downcall handle with the JDK 25 {@code critical(false)} fast
   * path for allowlisted leaf symbols. Always keeps {@link #CAPTURE_ERRNO};
   * variadic (CAPI-printf) shapes never go critical. Any {@code
   * IllegalArgumentException} (or linkage error) on an exotic descriptor
   * falls back to the plain handle, so semantics never change.
   *
   * <p>W11-8 (P1-2): {@code critical(false)} is used only when {@code
   * allowCritical} holds (verified unshadowed {@code defaultLookup()}
   * provenance via {@link #isFromUnshadowedDefaultLookup}) in addition to
   * the allowlist. Dynamic function-pointer plans ({@code <dynamic>},
   * upcall stubs, raw addresses) always pass {@code allowCritical == false}.
   *
   * @return a two-element array {@code [handle, criticalUsed]}
   */
  private static Object[] downcallHandleWithCritical(
      java.lang.foreign.Linker linker,
      java.lang.foreign.MemorySegment targetSeg,
      java.lang.foreign.FunctionDescriptor desc,
      String cleanSym,
      boolean isCapiPrintf,
      int varargStart,
      boolean allowCritical) {
    if (!isCapiPrintf && allowCritical && isCriticalLeafSymbol(cleanSym)) {
      try {
        java.lang.invoke.MethodHandle mh =
            linker.downcallHandle(
                targetSeg, desc, CAPTURE_ERRNO, java.lang.foreign.Linker.Option.critical(false));
        return new Object[] {mh, Boolean.TRUE};
      } catch (IllegalArgumentException | UnsupportedOperationException e) {
        // Exotic descriptor: fall through to the plain handle below.
      } catch (Throwable t) {
        // Any other linkage problem: same plain-handle fallback.
      }
    }
    java.lang.invoke.MethodHandle plain;
    if (isCapiPrintf) {
      plain =
          linker.downcallHandle(
              targetSeg,
              desc,
              java.lang.foreign.Linker.Option.firstVariadicArg(varargStart),
              CAPTURE_ERRNO);
    } else {
      plain = linker.downcallHandle(targetSeg, desc, CAPTURE_ERRNO);
    }
    return new Object[] {plain, Boolean.FALSE};
  }

  /**
   * W12-2: GC pin/safepoint latency bound for {@code Linker.Option.critical(true)}
   * heap-{@link ByteArray} buffer calls. A {@code critical(true)} downcall runs
   * without a JVM safepoint transition, so the byte count is strictly bounded to
   * sub-microsecond leaf memory operations (at most 4 KiB per call).
   */
  static final int MAX_CRITICAL_HEAP_BYTES = 4096;

  /**
   * W12-2: per-symbol shape of the bounded heap-buffer {@code critical(true)}
   * fast path. {@code arg0Mutable} selects the destination mutability gate for
   * argument 0 ({@code false} allows frozen sources, {@code true} requires a
   * mutable destination). {@code arg1IsPointer} selects argument 1's kind
   * (pointer argument versus the integer {@code c} of {@code memset}/{@code
   * memchr}); {@code arg1Mutable} is the destination mutability gate for
   * argument 1 when it is a pointer. Argument 2 is always the explicit byte
   * bound {@code n}. The map is exact: only unshadowed {@code defaultLookup()}
   * standard C bounded memory routines whose explicit byte bound is known.
   */
  private record CriticalHeapBufferSpec(
      boolean arg0Mutable, boolean arg1IsPointer, boolean arg1Mutable) {}

  private static final java.util.Map<String, CriticalHeapBufferSpec> CRITICAL_HEAP_BUFFER_SPECS =
      java.util.Map.of(
          "memcmp", new CriticalHeapBufferSpec(false, true, false),
          "bcmp", new CriticalHeapBufferSpec(false, true, false),
          "memchr", new CriticalHeapBufferSpec(false, false, false),
          "memcpy", new CriticalHeapBufferSpec(true, true, false),
          "memmove", new CriticalHeapBufferSpec(true, true, false),
          "memset", new CriticalHeapBufferSpec(true, false, false));

  /**
   * W12-2: lazily linked {@code critical(true)} spreader slot owned by one
   * {@link DowncallPlan}. Linking resolves the symbol, re-verifies unshadowed
   * {@code defaultLookup()} provenance, and builds the {@code critical(true)}
   * handle with the plan's descriptor exactly once; {@code probed} latches a
   * permanent refusal so a refused symbol costs one volatile read per call.
   * {@code capturesErrno} records whether the JDK accepts {@code
   * critical(true)} combined with {@code captureCallState("errno")} (verified
   * live on JDK 25: the combination links); when a JDK refuses the combination
   * the handle is linked without capture and the errno publish/capture steps
   * are skipped (the audited specs never read or report errno).
   */
  private static final class CriticalHeapLink {
    volatile java.lang.invoke.MethodHandle spreader;
    volatile boolean capturesErrno;
    volatile boolean probed;
  }

  /** W12-2: sentinel for "heap-critical path refused, use the legacy plan path". */
  private static final Object HEAP_CRITICAL_MISS = new Object();

  /** W12-2: completed {@code critical(true)} heap-buffer calls (test observability). */
  private static final java.util.concurrent.atomic.LongAdder HEAP_CRITICAL_HITS =
      new java.util.concurrent.atomic.LongAdder();

  /** W12-2: completed {@code critical(true)} heap-buffer calls. */
  static long heapCriticalHits() {
    return HEAP_CRITICAL_HITS.sum();
  }

  /** W12-2: whether the plan may attempt the heap-buffer {@code critical(true)} path. */
  static boolean planIsHeapCritical(Object planObj) {
    return planObj instanceof DowncallPlan p && p.heapCriticalArmed();
  }

  /** W12-2: whether {@code rep} is a pointer lane eligible for heap-buffer passing. */
  private static boolean isHeapCriticalAddrRep(String rep) {
    return "addr".equals(rep) || "unlifted".equals(rep);
  }

  /**
   * W12-2: whether {@code arg} is passable on the heap-critical path without a
   * {@link ByteArray} heap view: Java null (C NULL) or a native {@link Addr}
   * carrier. Anything else (including a raw {@link java.lang.foreign.MemorySegment},
   * which the legacy path also refuses) misses so the legacy path refuses loudly
   * with identical semantics.
   */
  private static boolean isHeapCriticalNullOrAddr(Object arg) {
    return arg == null || arg instanceof Addr;
  }

  /**
   * W12-2: native segment for a non-{@link ByteArray} pointer argument on the
   * heap-critical path, or {@code null} to miss back to the legacy path (which
   * then converts or refuses exactly as today). A Java null or PURE zero token
   * is C NULL (only valid with {@code n == 0}); a live open {@link NativeSegment}
   * owner contributes an interior {@code asSlice} view at the token offset after
   * an in-bounds check of {@code n} against the remaining owner span, with the
   * D-109/D-137 native-touched mark applied exactly as {@link #toNativeAddress}
   * does. The slice (never {@code MemorySegment.ofAddress}) keeps {@code base}'s
   * scope attached, so the backing storage stays alive across the call even for
   * interior tokens. STATIC string carriers need an Arena copy and closed owners
   * throw in the legacy converter, so both miss here and keep legacy behavior
   * bit-for-bit. Package-visible for the W12 interior-scope check.
   */
  static java.lang.foreign.MemorySegment criticalNativeArg(Object arg, long n) {
    if (arg == null) {
      return n == 0L ? java.lang.foreign.MemorySegment.NULL : null;
    }
    if (arg instanceof Addr a) {
      if (a.profile() == Addr.Profile.PURE) {
        if (a.isInertWord()) {
          return null;
        }
        if (a.token == 0L) {
          return n == 0L ? java.lang.foreign.MemorySegment.NULL : null;
        }
        return java.lang.foreign.MemorySegment.ofAddress(a.token);
      }
      if (a.profile() == Addr.Profile.NATIVE && a.owner instanceof NativeSegment ns) {
        try {
          if (ns.isClosed()) {
            return null;
          }
          try {
            ns.markNativeTouched();
          } catch (RuntimeException ignored) {
          }
          java.lang.foreign.MemorySegment base = ns.segment();
          // Bound the token against the live base extent first: a zero-length
          // base admits only tok == 0, so asSlice below never runs past the
          // end (overflow-safe: no addition, only comparisons).
          long size = base.byteSize();
          long tok = a.token;
          if (tok < 0L || tok > size) {
            return null;
          }
          if (n > size - tok) {
            return null;
          }
          if (tok == 0L) {
            return base;
          }
          // Interior slice keeps base's scope (and arena) attached: the
          // storage stays alive exactly while the slice is reachable. An
          // ofAddress view would silently drop that edge.
          java.lang.foreign.MemorySegment slice = base.asSlice(tok);
          java.lang.ref.Reference.reachabilityFence(ns);
          return slice;
        } catch (RuntimeException e) {
          return null;
        }
      }
      return null;
    }
    return null;
  }

  /**
   * W12-2: link (once per plan) the {@code critical(true)} exact-spreader for a
   * heap-buffer plan, or return {@code null} for a permanent miss. Re-resolves
   * the symbol and re-verifies unshadowed {@code defaultLookup()} provenance so
   * a library set that changed without flushing the plan cache can never smuggle
   * a shadowed symbol onto the {@code critical(true)} path. The descriptor is
   * rebuilt from the plan's own reps (never variadic on this path), so the
   * critical handle carries exactly the legacy transition's footprint.
   */
  private static java.lang.invoke.MethodHandle linkCriticalHeapSpreader(
      DowncallPlan plan, String cleanSym, CriticalHeapLink link) {
    java.lang.invoke.MethodHandle hit = link.spreader;
    if (hit != null) {
      return hit;
    }
    synchronized (link) {
      hit = link.spreader;
      if (hit != null) {
        return hit;
      }
      if (link.probed) {
        return null;
      }
      java.util.Optional<java.lang.foreign.MemorySegment> opt = findSymbolOpt(cleanSym);
      if (opt.isEmpty()) {
        return null;
      }
      java.lang.foreign.MemorySegment targetSeg = opt.get();
      if (!isFromUnshadowedDefaultLookup(cleanSym, targetSeg)) {
        link.probed = true;
        return null;
      }
      String[] reps = plan.rawArgReps();
      int[] gp = plan.gpIndices();
      java.lang.foreign.MemoryLayout[] paramLayouts =
          new java.lang.foreign.MemoryLayout[reps.length];
      try {
        for (int i = 0; i < reps.length; i++) {
          paramLayouts[i] = layoutForRep(reps[i], gp[i]);
        }
      } catch (RuntimeException e) {
        link.probed = true;
        return null;
      }
      String resRep = plan.resRep();
      java.lang.foreign.FunctionDescriptor desc;
      try {
        desc =
            "void".equals(resRep)
                ? java.lang.foreign.FunctionDescriptor.ofVoid(paramLayouts)
                : java.lang.foreign.FunctionDescriptor.of(
                    layoutForRep(resRep, -1), paramLayouts);
      } catch (RuntimeException e) {
        link.probed = true;
        return null;
      }
      java.lang.foreign.Linker linker = java.lang.foreign.Linker.nativeLinker();
      boolean capturesErrno = true;
      java.lang.invoke.MethodHandle mh;
      try {
        mh =
            linker.downcallHandle(
                targetSeg,
                desc,
                CAPTURE_ERRNO,
                java.lang.foreign.Linker.Option.critical(true));
      } catch (IllegalArgumentException | UnsupportedOperationException comboRefused) {
        try {
          mh =
              linker.downcallHandle(
                  targetSeg, desc, java.lang.foreign.Linker.Option.critical(true));
        } catch (Throwable t) {
          link.probed = true;
          return null;
        }
        capturesErrno = false;
      } catch (Throwable t) {
        link.probed = true;
        return null;
      }
      java.lang.invoke.MethodHandle spreader =
          mh.asType(mh.type().generic())
              .asSpreader(Object[].class, capturesErrno ? reps.length + 1 : reps.length);
      // Publication order: capturesErrno before spreader, so any thread that
      // observes a non-null spreader also observes the matching errno shape
      // (both volatile; the reader takes spreader first for the same reason).
      link.capturesErrno = capturesErrno;
      link.spreader = spreader;
      link.probed = true;
      return spreader;
    }
  }

  /**
   * W12-2: zero-pin/zero-copy bounded heap-{@link ByteArray} buffer downcall via
   * {@code Linker.Option.critical(true)}, or {@link #HEAP_CRITICAL_MISS} for a
   * clean fallback to the legacy {@code DowncallPlan} path. The hit path
   * allocates no {@code ArrayList}, {@code ByteBuffer}, or {@code Arena}: heap
   * {@link ByteArray} arguments pass their locked {@link
   * ByteArray#criticalHeapViewLocked} slice directly, native {@link Addr}
   * arguments pass their owner segment, and the only per-call array is the
   * spreader argument vector shared with the legacy path.
   *
   * <p>Shape gate: the plan must be armed at build time (spec-listed symbol,
   * unshadowed {@code defaultLookup()} provenance, non-variadic arity 3, void or
   * scalar-integer/word return — never a pointer/{@code Addr} return, since a
   * heap address handed out as an {@code Addr} would dangle once {@code
   * critical(true)} returns and the heap moves) and the call site must name the
   * plan's own bound symbol. Per-call gates: exactly three arguments, pointer
   * lanes for pointer positions, an integer/word byte bound {@code n} with
   * {@code 0 <= n <= MAX_CRITICAL_HEAP_BYTES}, at least one heap-{@link
   * ByteArray} argument, every heap view non-null with {@code n} inside its
   * slice, and every native argument in-bounds. Any gate failure misses without
   * side effects.
   *
   * <p>Locking and JMM (ADR 0022 D2): heap views are acquired and the downcall
   * runs under the {@link ByteArray} Pin monitors in {@link ByteArray}'s exact
   * deadlock-free order (shared monitor once; otherwise identity-hash order
   * with the {@code pinOrderTie} breaker), so concurrent opposite-direction
   * calls, {@code pin()}, and {@code shrink()} cannot deadlock or race. The
   * C-visible write window stays inside the monitor exactly as for every other
   * guest access.
   */
  private static Object tryCriticalHeapBuffer(
      DowncallPlan plan, String symbol, String cleanSym, Object[] args) {
    CriticalHeapBufferSpec spec = CRITICAL_HEAP_BUFFER_SPECS.get(cleanSym);
    if (spec == null || !plan.heapCriticalArmed() || !cleanSym.equals(plan.cleanSymbol())) {
      return HEAP_CRITICAL_MISS;
    }
    if (plan.startIdx() != 0 || plan.arity() != 3 || plan.isCapiPrintf()) {
      return HEAP_CRITICAL_MISS;
    }
    String[] reps = plan.rawArgReps();
    if (reps.length != 3) {
      return HEAP_CRITICAL_MISS;
    }
    if (!isHeapCriticalAddrRep(reps[0])) {
      return HEAP_CRITICAL_MISS;
    }
    boolean arg1Ptr = spec.arg1IsPointer();
    if (arg1Ptr ? !isHeapCriticalAddrRep(reps[1]) : !isPureIntWordRep(reps[1])) {
      return HEAP_CRITICAL_MISS;
    }
    if (!isPureIntWordRep(reps[2])) {
      return HEAP_CRITICAL_MISS;
    }
    if (args == null || args.length < 3) {
      return HEAP_CRITICAL_MISS;
    }
    Object a0 = args[0];
    Object a1 = args[1];
    Object nObj = args[2];
    if (!(nObj instanceof Number)) {
      return HEAP_CRITICAL_MISS;
    }
    long n = ((Number) nObj).longValue();
    if (n < 0L || n > MAX_CRITICAL_HEAP_BYTES) {
      return HEAP_CRITICAL_MISS;
    }
    ByteArray ba0 = a0 instanceof ByteArray b ? b : null;
    ByteArray ba1 = arg1Ptr && a1 instanceof ByteArray b ? b : null;
    if (ba0 == null && !isHeapCriticalNullOrAddr(a0)) {
      return HEAP_CRITICAL_MISS;
    }
    if (arg1Ptr) {
      if (ba1 == null && !isHeapCriticalNullOrAddr(a1)) {
        return HEAP_CRITICAL_MISS;
      }
    } else if (!(a1 instanceof Number)) {
      return HEAP_CRITICAL_MISS;
    }
    if (ba0 == null && ba1 == null) {
      return HEAP_CRITICAL_MISS;
    }
    CriticalHeapLink link = plan.heapCritical();
    if (link == null) {
      return HEAP_CRITICAL_MISS;
    }
    java.lang.invoke.MethodHandle spreader = link.spreader;
    if (spreader == null) {
      spreader = linkCriticalHeapSpreader(plan, cleanSym, link);
      if (spreader == null) {
        return HEAP_CRITICAL_MISS;
      }
    }
    boolean capturesErrno = link.capturesErrno;
    int[] gp = plan.gpIndices();
    java.lang.foreign.MemorySegment s0nat = null;
    java.lang.foreign.MemorySegment s1nat = null;
    Object cConv = null;
    if (ba0 == null) {
      s0nat = criticalNativeArg(a0, n);
      if (s0nat == null) {
        return HEAP_CRITICAL_MISS;
      }
    }
    if (arg1Ptr) {
      if (ba1 == null) {
        s1nat = criticalNativeArg(a1, n);
        if (s1nat == null) {
          return HEAP_CRITICAL_MISS;
        }
      }
    } else {
      try {
        cConv = convertArgForRep(reps[1], gp[1], a1, null, null, null);
      } catch (RuntimeException e) {
        return HEAP_CRITICAL_MISS;
      }
    }
    Object nConv;
    try {
      nConv = convertArgForRep(reps[2], gp[2], nObj, null, null, null);
    } catch (RuntimeException e) {
      return HEAP_CRITICAL_MISS;
    }
    if (ba0 != null && ba1 != null) {
      Object m0 = ba0.pinMonitor();
      Object m1 = ba1.pinMonitor();
      if (m0 == m1) {
        synchronized (m0) {
          return heapCallLocked(
              plan, symbol, spec, spreader, capturesErrno, ba0, null,
              ba1, null, cConv, nConv, n, args);
        }
      }
      int h0 = System.identityHashCode(m0);
      int h1 = System.identityHashCode(m1);
      if (h0 != h1) {
        Object first = h0 < h1 ? m0 : m1;
        Object second = h0 < h1 ? m1 : m0;
        synchronized (first) {
          synchronized (second) {
            return heapCallLocked(
                plan, symbol, spec, spreader, capturesErrno, ba0, s0nat,
                ba1, s1nat, cConv, nConv, n, args);
          }
        }
      }
      synchronized (ByteArray.pinOrderTie()) {
        synchronized (m0) {
          synchronized (m1) {
            return heapCallLocked(
                plan, symbol, spec, spreader, capturesErrno, ba0, s0nat,
                ba1, s1nat, cConv, nConv, n, args);
          }
        }
      }
    }
    if (ba0 != null) {
      Object m0 = ba0.pinMonitor();
      synchronized (m0) {
        return heapCallLocked(
            plan, symbol, spec, spreader, capturesErrno, ba0, null,
            null, s1nat, cConv, nConv, n, args);
      }
    }
    Object m1 = ba1.pinMonitor();
    synchronized (m1) {
      return heapCallLocked(
          plan, symbol, spec, spreader, capturesErrno, null, s0nat,
          ba1, s1nat, cConv, nConv, n, args);
    }
  }

  /**
   * W12-2: locked body of {@link #tryCriticalHeapBuffer}. Requires the caller
   * to hold every involved {@link ByteArray} Pin monitor (shared monitor once,
   * or both in {@link ByteArray}'s deadlock-free order). Acquires the
   * zero-copy heap views (a null view — pinned, frozen-when-mutable, beyond
   * the bound, or not yet materialized — misses cleanly), runs the {@code
   * critical(true)} downcall with the exact legacy errno/C-stdio protocol
   * inside the monitor, converts a void or scalar result, and counts the hit.
   */
  private static Object heapCallLocked(
      DowncallPlan plan,
      String symbol,
      CriticalHeapBufferSpec spec,
      java.lang.invoke.MethodHandle spreader,
      boolean capturesErrno,
      ByteArray ba0,
      java.lang.foreign.MemorySegment s0nat,
      ByteArray ba1,
      java.lang.foreign.MemorySegment s1nat,
      Object cConv,
      Object nConv,
      long n,
      Object[] args) {
    java.lang.foreign.MemorySegment p0;
    if (ba0 != null) {
      java.lang.foreign.MemorySegment view;
      try {
        view = ba0.criticalHeapViewLocked(MAX_CRITICAL_HEAP_BYTES, !spec.arg0Mutable());
      } catch (NullPointerException e) {
        // Heap view not yet materialized on a shrunk array: clean fallback.
        return HEAP_CRITICAL_MISS;
      }
      if (view == null || n > view.byteSize()) {
        return HEAP_CRITICAL_MISS;
      }
      p0 = view;
    } else {
      p0 = s0nat;
    }
    Object p1;
    java.lang.foreign.MemorySegment p1seg = null;
    if (spec.arg1IsPointer()) {
      if (ba1 != null) {
        java.lang.foreign.MemorySegment view;
        try {
          view = ba1.criticalHeapViewLocked(MAX_CRITICAL_HEAP_BYTES, !spec.arg1Mutable());
        } catch (NullPointerException e) {
          return HEAP_CRITICAL_MISS;
        }
        if (view == null || n > view.byteSize()) {
          return HEAP_CRITICAL_MISS;
        }
        p1seg = view;
      } else {
        p1seg = s1nat;
      }
      p1 = p1seg;
    } else {
      p1 = cConv;
    }
    // P2-5: mark BEFORE the downcall so C code that prints and then re-enters
    // Haskell via an upcall is already dirty at upcall entry.
    markCStdioDirty();
    java.lang.foreign.MemorySegment errnoState = null;
    int preErrno = 0;
    java.lang.foreign.MemorySegment errnoCell = null;
    // Slot 5 single-probe session: one stripe probe for publish+restore.
    // See Note [Single-probe carrier session] in DeviceErrno.
    Object errnoPin = null;
    if (capturesErrno) {
      // Wave 10-5: single per-carrier FFI context; the pre-adapted spreader
      // is already allocation-free, so the only per-call array left is the
      // spreader argument vector itself.
      Thread carrier = Thread.currentThread();
      CarrierFfiState ffi = fastCarrierState(carrier);
      errnoState = ffi.captureState;
      // See Note [Downcall errno session].
      errnoPin = errnoPinFor(carrier, ffi);
      preErrno = DeviceErrno.pinnedGet(errnoPin);
      errnoCell = carrier.isVirtual() ? null : carrierErrnoCell(ffi);
      if (errnoCell != null) {
        errnoCell.set(
            java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, preErrno);
      } else {
        setNativeErrno(preErrno);
      }
    }
    Object[] callArgs = capturesErrno ? new Object[4] : new Object[3];
    int o = 0;
    if (capturesErrno) {
      callArgs[o++] = errnoState;
    }
    callArgs[o++] = p0;
    callArgs[o++] = p1;
    callArgs[o] = nConv;
    Object res;
    try {
      res = spreader.invokeExact(callArgs);
    } catch (Throwable t) {
      throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
    } finally {
      // INV-FFI-002: the heap slices stay reachable through call completion.
      // The spreader argument vector (and the native segments derived from
      // it) is fenced too: an interior native Addr must keep its backing
      // storage alive across the critical call even after the guest drops
      // every other reference.
      java.lang.ref.Reference.reachabilityFence(p0);
      if (p1seg != null) {
        java.lang.ref.Reference.reachabilityFence(p1seg);
      }
      if (ba0 != null) {
        java.lang.ref.Reference.reachabilityFence(ba0);
      }
      if (ba1 != null && ba1 != ba0) {
        java.lang.ref.Reference.reachabilityFence(ba1);
      }
      java.lang.ref.Reference.reachabilityFence(args);
      java.lang.ref.Reference.reachabilityFence(s0nat);
      java.lang.ref.Reference.reachabilityFence(s1nat);
    }
    if (capturesErrno) {
      // F4: read the captured cell before any helper that might touch errno.
      int postErrno = (int) CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
      DeviceErrno.pinnedSet(errnoPin, postErrno);
      markCStdioDirty();
      if (errnoCell != null) {
        errnoCell.set(
            java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, postErrno);
      } else {
        setNativeErrno(postErrno);
      }
    } else {
      markCStdioDirty();
    }
    HEAP_CRITICAL_HITS.increment();
    return convertResultForRep(res, plan, args);
  }

  /**
   * W12-2: result conversion shared with the heap-critical path. The armed
   * gate admits only {@code void} or pure integer/word results (never a
   * pointer/{@code Addr}: a heap address handed out as an {@code Addr} would
   * dangle once {@code critical(true)} returns), so conversion is total here.
   */
  private static Object convertResultForRep(Object res, DowncallPlan plan, Object[] args) {
    return convertResultForRep(plan.resRep(), res, args, plan.startIdx(), plan.arity());
  }

  /**
   * D-127: whether a Haskell-level {@code addr} argument denotes C NULL:
   * Java null, {@code nullAddr#} (the PURE zero token), or a zero word.
   * Anything else materializes to a non-null pointer in {@link
   * #toNativeAddress}, so it names caller-owned storage.
   */
  private static boolean isNullAddrArg(Object arg) {
    if (arg == null) {
      return true;
    }
    if (arg instanceof Addr a) {
      return !a.isInertWord() && a.profile() == Addr.Profile.PURE && a.token == 0L;
    }
    if (arg instanceof Number n) {
      return n.longValue() == 0L;
    }
    return false;
  }

  private static Object wrapLibcHeapResult(
      String cleanSym, String resRep, Object res, Object[] args, int startIdx) {
    if (!isLibcHeapAllocator(cleanSym) || !"addr".equals(resRep)) {
      return null;
    }
    if (!(res instanceof java.lang.foreign.MemorySegment seg)
        || seg.equals(java.lang.foreign.MemorySegment.NULL)) {
      return null;
    }
    // D-127: realpath(path, resolved) returns the caller-supplied buffer
    // when resolved is non-NULL — only a NULL resolved argument yields
    // fresh libc heap. A caller buffer must never be wrapped as libc-owned
    // (that would route a later free at caller storage).
    if ("realpath".equals(cleanSym)) {
      Object resolvedArg =
          (args != null && args.length > startIdx + 1) ? args[startIdx + 1] : null;
      if (!isNullAddrArg(resolvedArg)) {
        if (resolvedArg instanceof Addr callerAddr
            && callerAddr.owner instanceof NativeSegment callerSeg
            && !callerSeg.isClosed()) {
          // C returns the caller buffer itself: share its existing owner.
          return callerAddr;
        }
        // Any other non-null carrier (e.g. a pinned ByteArray temp): still
        // not libc-owned — fall through to the ordinary result conversion.
        return null;
      }
    }
    // Interior-pointer provenance (reverse-complement/realloc): size the
    // borrow from the allocator's size argument whenever it is known, so a
    // later foreign interior pointer (memchr/strchr/...) resolves back to
    // this owner instead of a fresh borrow. An unbounded (MAX_VALUE) owner
    // never matches an interior address, which is exactly the stale failure
    // this sizing removes. Unknown sizes (strdup/strndup/realpath, negative
    // or overflowing inputs) stay unbounded: only an exact-base hit shares
    // the owner there, and genuinely unrelated owners still refuse.
    long known = knownLibcHeapSize(cleanSym, args, startIdx);
    java.lang.foreign.MemorySegment wide =
        seg.reinterpret(known < 0L ? Long.MAX_VALUE : known);
    Addr out = borrowStampedLibcHeap(wide);
    if ("realloc".equals(cleanSym) && args != null && startIdx < args.length) {
      Object oldArg = args[startIdx];
      if (oldArg instanceof Addr oldAddr && oldAddr.owner instanceof NativeSegment oldSeg) {
        try {
          oldSeg.markClosedForRealloc();
        } catch (RuntimeException ignored) {
        }
      }
    }
    return out;
  }

  /**
   * Known libc-heap allocation size for {@code cleanSym}, or {@code -1} when
   * unknown. Sourced from the allocator's own size argument (C size_t carried
   * as a long): {@code malloc(n)} / {@code valloc(n)} take it from argument
   * 0, {@code realloc(p, n)} and {@code aligned_alloc(a, n)} from argument
   * 1, {@code calloc(n, s)} from the overflow-checked product. A negative
   * long is a huge C size_t (not representable) and an overflowing product
   * is not a size, so both stay unknown rather than wrapping. Unknown also
   * covers argless shapes, {@code strdup}/{@code strndup}/{@code realpath}
   * (length only known after measuring the result), and non-allocator
   * symbols (never queried — callers gate on {@link #isLibcHeapAllocator}).
   */
  private static long knownLibcHeapSize(String cleanSym, Object[] args, int startIdx) {
    try {
      switch (cleanSym) {
        case "malloc", "valloc" -> {
          return wordArg(args, startIdx);
        }
        case "realloc", "aligned_alloc" -> {
          return wordArg(args, startIdx + 1);
        }
        case "calloc" -> {
          long count = wordArg(args, startIdx);
          long each = wordArg(args, startIdx + 1);
          if (count < 0L || each < 0L) {
            return -1L;
          }
          try {
            return Math.multiplyExact(count, each);
          } catch (ArithmeticException overflow) {
            return -1L;
          }
        }
        default -> {
          return -1L;
        }
      }
    } catch (RuntimeException ignored) {
      return -1L;
    }
  }

  /** Non-negative size_t argument as a long, or {@code -1} when unknown. */
  private static long wordArg(Object[] args, int idx) {
    if (args == null || idx < 0 || idx >= args.length || !(args[idx] instanceof Number n)) {
      return -1L;
    }
    long v = n.longValue();
    return v < 0L ? -1L : v;
  }

  /**
   * WT-W6: lazy C-stdio dirty tracking. Native downcalls call {@link
   * #markCStdioDirty} (before AND after the native invocation) instead of
   * calling {@code fflush(NULL)} per call; the next Haskell-side output
   * ({@link DeviceWrite}, {@link FdWrite}, {@link PosixFdOps}, upcalls,
   * belch, launcher flush, fd-ordering foreign calls) drains via {@link
   * #flushCStdioIfNeeded}. A blacklist by symbol/signature would be UNSAFE:
   * a user {@code int foo(int)} can {@code printf} without newline, so every
   * downcall is conservatively dirty — including {@code fflush(stream)}: a
   * downcall to {@code fflush(stderr)} leaves {@code stdout} buffered, so it
   * must NOT clear the dirty state. Only {@code fflush(NULL)} (via {@link
   * #flushCStdioIfNeeded}) advances the flushed sequence.
   *
   * <p>P2-1: the old boolean flag cleared the mark BEFORE {@code fflush}
   * finished, so a concurrent writer could observe clean state and emit
   * while C bytes were still buffered ({@code BA} instead of {@code AB}).
   * The sequence counter + lock serializes concurrent flushers: a second
   * {@code flushCStdioIfNeeded} waits until the in-progress {@code
   * fflush(NULL)} finishes, then re-checks for newer dirt.
   */
  private static final Object CSTDIO_FLUSH_LOCK = new Object();

  private static final java.util.concurrent.atomic.AtomicLong CSTDIO_DIRTY_SEQ =
      new java.util.concurrent.atomic.AtomicLong();

  private static volatile long cStdioFlushedSeq;

  /** Test-observable count of real {@code fflush(NULL)} executions. */
  private static volatile long cStdioFlushCalls;

  static {
    try {
      Runtime.getRuntime()
          .addShutdownHook(new Thread(MallocOps::flushCStdioIfNeeded, "ghcjvm-cstdio-flush"));
    } catch (Throwable ignored) {
    }
  }

  /**
   * Flush C stdio only when a native downcall since the last flush may have
   * dirtied it. Idempotent: a second call without an intervening downcall is
   * a no-op. Serialized on {@link #CSTDIO_FLUSH_LOCK}: concurrent callers
   * wait for an in-progress {@code fflush(NULL)} and re-check for newer
   * dirt before returning.
   */
  public static void flushCStdioIfNeeded() {
    long target = CSTDIO_DIRTY_SEQ.get();
    if (cStdioFlushedSeq - target >= 0L) {
      return;
    }
    synchronized (CSTDIO_FLUSH_LOCK) {
      while (true) {
        long now = CSTDIO_DIRTY_SEQ.get();
        if (cStdioFlushedSeq - now >= 0L) {
          return;
        }
        flushCStdio();
        cStdioFlushedSeq = now;
      }
    }
  }

  /**
   * Mark C stdio maybe-dirty: call BEFORE and AFTER every native downcall.
   * The pre-call mark covers C code that prints and then re-enters Haskell
   * via an upcall before the downcall returns (the post-call mark has not
   * run yet when the upcall entry flushes).
   *
   * <p>Both marks are unconditional epoch bumps, even when the cell already
   * reads dirty. A conditional pre-call mark admits a reordering hole: a
   * flusher that snapshotted the old sequence and finished {@code
   * fflush(NULL)} before this call buffered would publish its flushed
   * sequence over this call's bytes, and a later fd-ordering writer would
   * then observe a clean cell and emit out of order. The FFI fast path
   * comes from the single per-carrier context and zero-downcall errno
   * sync, not from skipping this bump.
   */
  public static void markCStdioDirty() {
    CSTDIO_DIRTY_SEQ.incrementAndGet();
  }

  /** Whether C stdio may hold unflushed bytes from a prior downcall. */
  public static boolean isCStdioDirty() {
    return cStdioFlushedSeq - CSTDIO_DIRTY_SEQ.get() < 0L;
  }

  private static void flushCStdio() {
    synchronized (CSTDIO_FLUSH_LOCK) {
      if (MH_FFLUSH != null) {
        try {
          int unused = (int) MH_FFLUSH.invokeExact(java.lang.foreign.MemorySegment.NULL);
          cStdioFlushCalls++;
        } catch (Throwable ignored) {
        }
      }
    }
  }

  /**
   * P2-3: whether a foreign symbol is a direct file-descriptor operation
   * that must drain pending C stdio output BEFORE executing: {@code write},
   * {@code read}, {@code close}, {@code lseek}, {@code dup}, {@code dup2},
   * {@code ftruncate}, {@code fsync}, {@code _exit}/{@code exit}. The input
   * is normalized first: surrounding whitespace and a leading {@code &} are
   * stripped (see {@link #cleanSymbolName}), then leading {@code _}s (Darwin
   * prefix, {@code _exit}), then any CAPI mangling prefix (see {@link
   * PosixFdOps#stripCapiPrefix}), then a {@code __hscore_} wrapper prefix.
   */
  static boolean isFdOrderingSymbol(String rawSymbol) {
    String s = cleanSymbolName(rawSymbol == null ? "" : rawSymbol);
    if ("<dynamic>".equals(s)) {
      // P2-3 edge: indirect function-pointer calls pass "<dynamic>" as the
      // symbol with the target address in args[0]. The target may be a raw
      // fd operation (e.g. write), so conservatively pre-drain before
      // dynamic calls.
      return true;
    }
    if (s.isEmpty()) {
      return false;
    }
    // Batch 34 Slot 6B: allocation-free fast lane for the common shape. A
    // cleaned name with no leading '_' (Darwin prefix, incl. any
    // '__hscore_' wrapper) and no "ZC" (CAPI/ZC markers) normalizes to
    // exactly itself, so the candidate set below would be the singleton
    // {s}: test it directly with zero HashSet/ArrayList/substring garbage.
    // Anything that could gain a candidate through normalization takes the
    // exact cold classifier (unchanged verdicts, see below).
    if (!s.startsWith("_") && !s.contains("ZC")) {
      return isFdBaseName(s);
    }
    return isFdOrderingSymbolCold(s);
  }

  /**
   * Batch 34 Slot 6B: the final fd-ordering base-name test, shared by the
   * fast lane above and the cold classifier below so the two can never
   * drift. "_exit" only survives unstripped when the raw symbol is exactly
   * that (leading-_ stripping turns it into "exit", which also matches);
   * both spellings order here.
   */
  private static boolean isFdBaseName(String cand) {
    return switch (cand) {
      case "write", "read", "close", "lseek", "dup", "dup2", "ftruncate", "fsync", "_exit",
          "openat", "mkfifo", "exit" -> true;
      default -> false;
    };
  }

  /**
   * Batch 34 Slot 6B: cold leg of {@link #isFdOrderingSymbol} for names that
   * may normalize (leading '_'s, CAPI/ZC markers, '__hscore_' wrappers).
   * Verbatim the pre-split algorithm over the already-cleaned name: expand
   * the candidate set through each normalization, then test every candidate
   * with {@link #isFdBaseName}. Outlined so the hot entry stays small enough
   * to inline at its per-downcall call sites.
   */
  private static boolean isFdOrderingSymbolCold(String s) {
    java.util.HashSet<String> names = new java.util.HashSet<>();
    names.add(s);
    String noUnders = s;
    while (noUnders.startsWith("_") && noUnders.length() > 1) {
      noUnders = noUnders.substring(1);
      names.add(noUnders);
    }
    try {
      for (String cand : new java.util.ArrayList<>(names)) {
        names.add(PosixFdOps.stripCapiPrefix(cand));
      }
    } catch (Throwable ignored) {
      // Fall through to the local ZC-suffix strip below.
    }
    for (String cand : new java.util.ArrayList<>(names)) {
      int zc = cand.lastIndexOf("ZC");
      if (zc >= 0 && zc + 2 < cand.length()) {
        names.add(cand.substring(zc + 2));
      }
      if (cand.startsWith("__hscore_")) {
        names.add(cand.substring("__hscore_".length()));
      }
    }
    for (String cand : names) {
      if (isFdBaseName(cand)) {
        return true;
      }
    }
    return false;
  }

  /**
   * W16-1: one library lookup plus the file it was loaded from ({@code null}
   * for embedded lookups whose temp files are already unlinked and for the
   * system default lookup). The file backs {@link StaticCLeafVerifier}
   * resolution of the exact bytes the loaded symbol runs from.
   */
  private record LibEntry(java.lang.foreign.SymbolLookup lookup, java.nio.file.Path file) {}

  private static volatile java.util.List<LibEntry> cachedUserEntries;

  /**
   * W16-1: raw image bytes for embedded libraries (keyed by the lookup
   * created in {@link #registerEmbeddedLibrary}). The temp file backing an
   * embedded {@code libraryLookup} is deleted after loading, so the bytes
   * are retained here for binary verification. Test-only lookups installed
   * via {@link #addTestLookupForCheck} have no entry and never verify.
   */
  private static final java.util.concurrent.ConcurrentHashMap<
          java.lang.foreign.SymbolLookup, byte[]>
      EMBEDDED_IMAGES = new java.util.concurrent.ConcurrentHashMap<>();

  /**
   * W16-1: library lookups with their source files, in resolution order
   * (embedded, {@code ghcjvm.user.libs}, system default). Single source of
   * truth behind {@link #userLookups()}; flushed wherever the lookup cache
   * is flushed.
   */
  private static java.util.List<LibEntry> userLibEntries() {
    java.util.List<LibEntry> cur = cachedUserEntries;
    if (cur != null) {
      return cur;
    }
    synchronized (MallocOps.class) {
      if (cachedUserEntries != null) {
        return cachedUserEntries;
      }
      java.util.List<LibEntry> entries = new java.util.ArrayList<>(EMBEDDED_LOOKUPS.size() + 4);
      for (java.lang.foreign.SymbolLookup l : EMBEDDED_LOOKUPS) {
        entries.add(new LibEntry(l, null));
      }
      String prop = System.getProperty("ghcjvm.user.libs", "");
      if (!prop.isEmpty()) {
        for (String part : prop.split(java.io.File.pathSeparator)) {
          String trimmed = part.trim();
          if (!trimmed.isEmpty()) {
            java.nio.file.Path p = java.nio.file.Path.of(trimmed);
            entries.add(
                new LibEntry(
                    java.lang.foreign.SymbolLookup.libraryLookup(
                        p, java.lang.foreign.Arena.global()),
                    p));
          }
        }
      }
      entries.add(
          new LibEntry(java.lang.foreign.Linker.nativeLinker().defaultLookup(), null));
      cachedUserEntries = java.util.List.copyOf(entries);
      java.util.List<java.lang.foreign.SymbolLookup> lookups =
          new java.util.ArrayList<>(entries.size());
      for (LibEntry e : entries) {
        lookups.add(e.lookup());
      }
      cachedUserLookups = java.util.List.copyOf(lookups);
      return cachedUserEntries;
    }
  }

  private static java.util.List<java.lang.foreign.SymbolLookup> userLookups() {
    java.util.List<java.lang.foreign.SymbolLookup> cur = cachedUserLookups;
    if (cur != null) {
      return cur;
    }
    userLibEntries();
    return cachedUserLookups;
  }

  /**
   * W16-1: a resolved symbol plus the source it resolved from: the library
   * file when the winning lookup is a {@code ghcjvm.user.libs} entry, the
   * embedded image bytes when it is an embedded lookup, or neither (system
   * default or foreign wrapper fallback, which never verifies).
   */
  private static final class TargetRes {
    final java.lang.foreign.MemorySegment seg;
    final java.nio.file.Path file;
    final byte[] image;
    final String resolvedName;

    TargetRes(
        java.lang.foreign.MemorySegment seg,
        java.nio.file.Path file,
        byte[] image,
        String resolvedName) {
      this.seg = seg;
      this.file = file;
      this.image = image;
      this.resolvedName = resolvedName;
    }
  }

  /**
   * W16-1: resolve {@code name} across the library entries in order,
   * carrying the winning source. A refusing lookup is skipped (mirrors
   * {@link #isFromUnshadowedDefaultLookup}); absence returns {@code null}.
   */
  private static TargetRes resolveTarget(String name) {
    if (name == null || name.isEmpty()) {
      return null;
    }
    for (LibEntry e : userLibEntries()) {
      java.util.Optional<java.lang.foreign.MemorySegment> found;
      try {
        found = e.lookup().find(name);
      } catch (Throwable ignored) {
        continue;
      }
      if (found.isPresent()) {
        byte[] img = e.file() == null ? EMBEDDED_IMAGES.get(e.lookup()) : null;
        return new TargetRes(found.get(), e.file(), img, name);
      }
    }
    return null;
  }

  /**
   * W16-1: whether the resolved target is a mechanically verified bounded
   * straight-line errno-free leaf in its own library binary. System-default
   * and wrapper-fallback resolutions (no file, no image) never verify.
   */
  private static boolean isVerifiedUserLeaf(TargetRes target) {
    if (target == null || target.seg == null || target.resolvedName == null) {
      return false;
    }
    try {
      if (target.file != null) {
        return StaticCLeafVerifier.isVerifiedErrnoFreeLeaf(target.file, target.resolvedName);
      }
      if (target.image != null) {
        return StaticCLeafVerifier.isVerifiedErrnoFreeLeafImage(target.image, target.resolvedName);
      }
    } catch (Throwable ignored) {
      // Fail closed: unverifiable means standard errno-capturing downcall.
    }
    return false;
  }

  private static String cleanSymbolName(String symbol) {
    String clean = symbol == null ? "" : symbol.trim();
    int sp = clean.lastIndexOf(' ');
    if (sp >= 0) {
      clean = clean.substring(sp + 1).trim();
    }
    if (clean.startsWith("&")) {
      clean = clean.substring(1).trim();
    }
    return clean;
  }

  private static boolean hasDirectSymbol(String symbol) {
    String clean = cleanSymbolName(symbol);
    for (java.lang.foreign.SymbolLookup lookup : userLookups()) {
      if (lookup.find(clean).isPresent()) {
        return true;
      }
    }
    return false;
  }

  static java.util.Optional<java.lang.foreign.MemorySegment> findSymbolOpt(String symbol) {
    String clean = cleanSymbolName(symbol);
    for (java.lang.foreign.SymbolLookup lookup : userLookups()) {
      java.util.Optional<java.lang.foreign.MemorySegment> found = lookup.find(clean);
      if (found.isPresent()) {
        return found;
      }
    }
    if (clean.startsWith("ghczuwrapperZC")) {
      int lastZc = clean.lastIndexOf("ZC");
      if (lastZc >= 0 && lastZc + 2 < clean.length()) {
        // D-071: full z-decode (zz -> z, zu -> _) so C identifiers with a
        // literal z resolve instead of missing on the partial replace.
        String unwrapped = zDecode(clean.substring(lastZc + 2));
        for (java.lang.foreign.SymbolLookup lookup : userLookups()) {
          java.util.Optional<java.lang.foreign.MemorySegment> found = lookup.find(unwrapped);
          if (found.isPresent()) {
            return found;
          }
        }
      }
    }
    return java.util.Optional.empty();
  }

  private static java.lang.foreign.MemorySegment findSymbol(String symbol) {
    String clean = cleanSymbolName(symbol);
    return findSymbolOpt(clean)
        .orElseThrow(() -> new IllegalStateException("REFUSED: unresolved C symbol " + clean));
  }

  private static final java.util.concurrent.ConcurrentHashMap<String, Addr> RESOLVED_LABELS =
      new java.util.concurrent.ConcurrentHashMap<>();

  /**
   * D-072: composite downcall cache key so the plan lookup probes BEFORE the
   * signature split products, symbol resolution, and descriptor build on the
   * hot path. The key is (symbol, signature): the variadic shape, parsed
   * reps, and GP indices are pure functions of the key while the native
   * library set is stable, so a hit skips splitting and array allocations on
   * every call. The map is cleared whenever the library set can change.
   */
  private record DowncallKey(String symbol, String sig) {}

  /**
   * D-072: cached per-(symbol, signature) downcall plan. A hit skips the
   * {@code sig} split, the per-arg rep/GP-index derivation, symbol
   * resolution, and descriptor/handle construction.
   *
   * <p>WT-1B: the plan also carries the pre-computed exact-spreader
   * ({@link #spreaderFor} combined with the generic handle shape), so the
   * hot path never builds a {@code MethodType} or an {@code asSpreader}
   * combinator per call, plus whether any argument is a pointer (only
   * pointer arguments need the per-call {@code pinnedTemp} / {@code
   * keepAlive} / {@code aliases} / {@code callArgs} allocations).
   *
   * <p>WT-8-5: the plan also carries the pre-computed static-symbol
   * classification: {@code boundSymbol} (the post-rename static symbol the
   * plan was resolved for), {@code cleanSymbol} ({@code cleanSymbolName}
   * plus the {@code __hscore_open} to {@code open} and {@code fstat}/
   * {@code stat}/{@code lstat}/{@code ftruncate} renames, computed once),
   * and {@code fdOrdering} ({@code isFdOrderingSymbol} over the bound
   * symbol, computed once). The {@code invokeForeignPlan}/{@code 1L}/
   * {@code 2L} fast paths reuse these with zero per-call normalization or
   * allocation when the call-site symbol matches the bound symbol (reference
   * comparison first for interned {@code ldc} constants, {@code equals}
   * second); any other symbol falls back to the exact per-call computation.
   */
  private record DowncallPlan(
      java.lang.invoke.MethodHandle mh,
      java.lang.invoke.MethodHandle spreaderMh,
      String resRep,
      String[] rawArgReps,
      int startIdx,
      int arity,
      boolean isCapiPrintf,
      boolean hasPointerArgs,
      int varargStart,
      int[] gpIndices,
      java.lang.invoke.MethodHandle mh0L,
      java.lang.invoke.MethodHandle mh1L,
      java.lang.invoke.MethodHandle mh2L,
      java.lang.invoke.MethodHandle mh3L,
      java.lang.invoke.MethodHandle mh4L,
      java.lang.invoke.MethodHandle mh5L,
      java.lang.invoke.MethodHandle mh6L,
      long wordResMask,
      String boundSymbol,
      String cleanSymbol,
      boolean fdOrdering,
      boolean critical,
      boolean heapCriticalArmed,
      CriticalHeapLink heapCritical,
      boolean verifiedErrnoFreeLeaf,
      boolean touchesStdio,
      boolean smallMemDirect,
      boolean libcHeapAllocator,
      java.lang.invoke.MethodHandle rawAddrPrimMh,
      int addrArgMask) {}

  /**
   * WT-1B: exact-spreader for a downcall handle of the given arity. The
   * handle's leading parameter is always the F4 errno-capture segment,
   * so the spreader takes exactly {@code arity + 1} boxed words. W16-1
   * verified leaves carry no capture segment ({@code noCapture}), so the
   * spreader takes exactly {@code arity} words.
   */
  private static java.lang.invoke.MethodHandle spreaderFor(
      java.lang.invoke.MethodHandle mh, int arity, boolean noCapture) {
    return mh.asType(mh.type().generic()).asSpreader(Object[].class, arity + (noCapture ? 0 : 1));
  }

  /** WT-1B shape kept for the legacy capture-segment handles. */
  private static java.lang.invoke.MethodHandle spreaderFor(
      java.lang.invoke.MethodHandle mh, int arity) {
    return spreaderFor(mh, arity, false);
  }

  /**
   * Whether a rep is a pure integer/word lane eligible for the unboxed
   * {@code mh0L}..{@code mh6L} fast path: all fixed-width and machine-word
   * integer reps, signed and unsigned. Pointer ({@code addr}, {@code
   * unlifted}) and floating ({@code float}, {@code double}) reps are never
   * eligible.
   */
  private static boolean isPureIntWordRep(String rep) {
    return switch (rep) {
      case "int8", "word8", "int16", "word16", "int32", "word32", "int64", "word64",
          "int", "word", "long", "ulong", "size", "ssize" ->
        true;
      default -> false;
    };
  }

  /**
   * Mask applied to the {@code long} return of the {@code 0L}..{@code 6L}
   * fast path: unsigned narrow results zero-extend ({@code word8} {@code &
   * 0xffL}, {@code word16} {@code & 0xffffL}, {@code word32} {@code &
   * 0xffffffffL}); all other reps (signed, 64-bit, {@code void} as {@code
   * 0L}) keep every bit ({@code -1L}).
   */
  private static long wordResMaskFor(String resRep) {
    return switch (resRep) {
      case "word8" -> 0xffL;
      case "word16" -> 0xffffL;
      case "word32" -> 0xffffffffL;
      default -> -1L;
    };
  }

  /**
   * Pre-adapted unboxed handle for the {@code 0L}..{@code 6L} fast paths, or
   * {@code null} when the plan is not eligible. Eligibility mirrors the
   * task contract: no variadic prefix, no pointer args, a static plan
   * ({@code startIdx == 0}), pure integer/word params, and a {@code void}
   * or pure integer/word result on a non-heap-allocator symbol. {@link
   * java.lang.invoke.MethodHandles#explicitCastArguments} narrows {@code
   * long} params by low-bit truncation (matching {@link #convertArgForRep}
   * for in-range integer/word params: {@code int16}/{@code word16} keep
   * the low 16 bits, {@code int32}/{@code word32} the low 32 bits, {@code
   * int8} and stack {@code word8} the low 8 bits; GP-register {@code word8}
   * params take the {@code char}-carrier pre-filter below so bits 8..15
   * never leak through) and sign-extends narrow signed returns (matching
   * {@code int8}/{@code int16}/{@code int32}). Unsigned narrow returns
   * ({@code word8}/{@code word16}/{@code word32}) are zero-extended inside
   * this handle via {@link java.lang.invoke.MethodHandles#filterReturnValue},
   * so every consumer — including the verified-leaf {@code ConstantCallSite}
   * direct binding, which bypasses the {@code invokeForeignPlan<N>L} mask —
   * observes canonical values. The per-call {@code & wordResMask} in {@code
   * invokeForeignPlan<N>L} stays as a (now idempotent) second layer.
   * Catalog #18: arities {@code 0..6} share one adapter.
   */
  private static char maskWord8GpToChar(long v) {
    return (char) (v & 0xffL);
  }

  // W20-HF1: zero-extension filters for unsigned narrow returns. Applied
  // inside the cached unboxed handle (see {@link #unboxedMhFor}) so the
  // verified-leaf direct binding observes canonical values. Kept as named
  // static methods (not lambdas) so HotSpot C2 folds the
  // filterReturnValue combinator into a single zero-extending register
  // move (uxtb/uxth/uxtw) through the ConstantCallSite constant.
  private static long maskWord8Long(long v) {
    return v & 0xffL;
  }

  private static long maskWord16Long(long v) {
    return v & 0xffffL;
  }

  private static long maskWord32Long(long v) {
    return v & 0xffffffffL;
  }

  private static final java.lang.invoke.MethodHandle MH_MASK_WORD8_GP_TO_CHAR;
  private static final java.lang.invoke.MethodHandle MH_MASK_WORD8_LONG;
  private static final java.lang.invoke.MethodHandle MH_MASK_WORD16_LONG;
  private static final java.lang.invoke.MethodHandle MH_MASK_WORD32_LONG;
  /** W29N: {@code long -> ADDRESS} lane adapter for the raw-addr fast path. */
  private static final java.lang.invoke.MethodHandle MH_ADDR_WORD_TO_SEG;
  static {
    try {
      java.lang.invoke.MethodHandles.Lookup lk = java.lang.invoke.MethodHandles.lookup();
      MH_MASK_WORD8_GP_TO_CHAR =
          lk.findStatic(
              MallocOps.class,
              "maskWord8GpToChar",
              java.lang.invoke.MethodType.methodType(char.class, long.class));
      java.lang.invoke.MethodType longToLong =
          java.lang.invoke.MethodType.methodType(long.class, long.class);
      MH_MASK_WORD8_LONG = lk.findStatic(MallocOps.class, "maskWord8Long", longToLong);
      MH_MASK_WORD16_LONG = lk.findStatic(MallocOps.class, "maskWord16Long", longToLong);
      MH_MASK_WORD32_LONG = lk.findStatic(MallocOps.class, "maskWord32Long", longToLong);
      MH_ADDR_WORD_TO_SEG =
          lk.findStatic(
              MallocOps.class,
              "addrWordToSegment",
              java.lang.invoke.MethodType.methodType(
                  java.lang.foreign.MemorySegment.class, long.class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /**
   * W29N: an unowned raw {@code Addr} token as the FFM {@code ADDRESS}
   * carrier, mirroring {@link #toNativeAddress} for {@code PURE} addresses
   * ({@code 0 -> NULL}, otherwise {@code ofAddress(token)}). Used as the
   * per-address-lane {@code filterArguments} adapter in {@link
   * #rawAddrPrimMhFor}, so the raw-addr+primitive fast path passes
   * bit-identical segment values to the same downcall handle. Kept as a named
   * static method (not a lambda) so HotSpot C2 folds the combinator.
   */
  private static java.lang.foreign.MemorySegment addrWordToSegment(long addr) {
    return addr == 0L
        ? java.lang.foreign.MemorySegment.NULL
        : java.lang.foreign.MemorySegment.ofAddress(addr);
  }

  /**
   * W29N: pre-adapted zero-alloc handle for the raw-addr+primitive downcall
   * fast path (arities 1..4), or {@code null} when the plan is not eligible.
   * Every argument is a pure integer/word lane (adapted exactly like {@link
   * #unboxedMhFor}, including the GP-register {@code word8} char-carrier
   * pre-filter) or an unowned raw {@code Addr} (adapted from {@code long} to
   * the FFM {@code ADDRESS} carrier via {@link #addrWordToSegment}), and the
   * result is {@code void} (constant {@code 0L}) or a pure integer/word lane
   * (sign-extended by the explicit cast, unsigned narrow lanes zero-extended
   * by the same return filters {@link #unboxedMhFor} uses, so every consumer
   * observes canonical values). Final exact signature is {@code
   * (MemorySegment, long x arity) -> long}, or {@code (long x arity) -> long}
   * for verified leaves (no capture segment).
   */
  private static java.lang.invoke.MethodHandle rawAddrPrimMhFor(
      java.lang.invoke.MethodHandle mh,
      String resRep,
      String[] rawArgReps,
      int[] gp,
      int arity,
      boolean noCapture) {
    try {
      java.lang.invoke.MethodHandle h = mh;
      int segSlots = noCapture ? 0 : 1;
      for (int i = 0; i < arity; i++) {
        if ("addr".equals(rawArgReps[i])) {
          h =
              java.lang.invoke.MethodHandles.filterArguments(
                  h, segSlots + i, MH_ADDR_WORD_TO_SEG);
        } else if ("word8".equals(rawArgReps[i]) && gp[i] >= 0 && gp[i] < 8) {
          h =
              java.lang.invoke.MethodHandles.filterArguments(
                  h, segSlots + i, MH_MASK_WORD8_GP_TO_CHAR);
        }
      }
      if ("void".equals(resRep)) {
        h =
            java.lang.invoke.MethodHandles.filterReturnValue(
                h, java.lang.invoke.MethodHandles.constant(long.class, 0L));
      }
      if (arity < 1 || arity > 4) {
        return null;
      }
      Class<?>[] params = new Class<?>[arity + segSlots];
      if (!noCapture) {
        params[0] = java.lang.foreign.MemorySegment.class;
      }
      for (int i = 0; i < arity; i++) {
        params[segSlots + i] = long.class;
      }
      java.lang.invoke.MethodHandle adapted =
          java.lang.invoke.MethodHandles.explicitCastArguments(
              h, java.lang.invoke.MethodType.methodType(long.class, params));
      java.lang.invoke.MethodHandle resFilter =
          switch (resRep) {
            case "word8" -> MH_MASK_WORD8_LONG;
            case "word16" -> MH_MASK_WORD16_LONG;
            case "word32" -> MH_MASK_WORD32_LONG;
            default -> null;
          };
      if (resFilter != null) {
        adapted = java.lang.invoke.MethodHandles.filterReturnValue(adapted, resFilter);
      }
      return adapted;
    } catch (Throwable ignored) {
      return null;
    }
  }

  /**
   * W29N: allocation-free raw-addr+primitive downcall miss sentinel. A miss
   * (owned/freed/non-Addr pointer lane, non-{@code Number} scalar, short
   * argument vector) runs the generic pointer path below with zero state
   * change — identical borrow/lease/errno semantics.
   */
  private static final Object RAW_PRIM_MISS = new Object();

  private static java.lang.invoke.MethodHandle unboxedMhFor(
      java.lang.invoke.MethodHandle mh,
      String resRep,
      String[] rawArgReps,
      int[] gp,
      int arity,
      boolean noCapture) {
    try {
      java.lang.invoke.MethodHandle h = mh;
      // Match convertArgForRep on GP-register word8 params (carrier JAVA_CHAR
      // on aarch64/darwin): mask bits 8..15 before passing to native code.
      // W16-1 verified leaves carry no leading capture segment, so the
      // filter position shifts by one.
      int segSlots = noCapture ? 0 : 1;
      for (int i = 0; i < arity; i++) {
        if ("word8".equals(rawArgReps[i]) && gp[i] >= 0 && gp[i] < 8) {
          h =
              java.lang.invoke.MethodHandles.filterArguments(
                  h, segSlots + i, MH_MASK_WORD8_GP_TO_CHAR);
        }
      }
      if ("void".equals(resRep)) {
        h =
            java.lang.invoke.MethodHandles.filterReturnValue(
                h, java.lang.invoke.MethodHandles.constant(long.class, 0L));
      }
      if (arity < 0 || arity > 6) {
        return null;
      }
      Class<?>[] params = new Class<?>[arity + segSlots];
      if (!noCapture) {
        params[0] = java.lang.foreign.MemorySegment.class;
      }
      for (int i = 0; i < arity; i++) {
        params[segSlots + i] = long.class;
      }
      java.lang.invoke.MethodHandle adapted =
          java.lang.invoke.MethodHandles.explicitCastArguments(
              h, java.lang.invoke.MethodType.methodType(long.class, params));
      // W20-HF1: zero-extend unsigned narrow returns inside the cached
      // handle. explicitCastArguments sign-extends the signed narrow
      // carriers (byte -> long, short -> long, int -> long), which is
      // correct for signed int8/int16/int32 but wrong for unsigned
      // word8 (JAVA_BYTE carrier at gpIndex -1) and word32 (JAVA_INT
      // carrier) with the sign bit set. word16 rides the JAVA_CHAR
      // carrier, which already zero-extends; its mask below is a
      // canonicalizing no-op kept for uniformity. The mask lives here —
      // not only in the invokeForeignPlan<N>L callers — so the
      // verified-leaf ConstantCallSite direct binding (which bypasses
      // those callers) observes canonical zero-extended values too.
      // Audited rep closure: word8/word16/word32 are the only unsigned
      // narrow reps (no "uint" spelling exists in MallocOps or
      // Codegen.isIndyWordRep); 64-bit word/int/long/ulong/size/ssize
      // reps need no mask.
      java.lang.invoke.MethodHandle resFilter =
          switch (resRep) {
            case "word8" -> MH_MASK_WORD8_LONG;
            case "word16" -> MH_MASK_WORD16_LONG;
            case "word32" -> MH_MASK_WORD32_LONG;
            default -> null;
          };
      if (resFilter != null) {
        adapted = java.lang.invoke.MethodHandles.filterReturnValue(adapted, resFilter);
      }
      return adapted;
    } catch (Throwable ignored) {
      return null;
    }
  }

  static boolean hasUnboxed0L(Object planObj) {
    return planObj instanceof DowncallPlan p && p.mh0L() != null;
  }

  static boolean hasUnboxed1L(Object planObj) {
    return planObj instanceof DowncallPlan p && p.mh1L() != null;
  }

  static boolean hasUnboxed2L(Object planObj) {
    return planObj instanceof DowncallPlan p && p.mh2L() != null;
  }

  static boolean hasUnboxed3L(Object planObj) {
    return planObj instanceof DowncallPlan p && p.mh3L() != null;
  }

  static boolean hasUnboxed4L(Object planObj) {
    return planObj instanceof DowncallPlan p && p.mh4L() != null;
  }

  static boolean hasUnboxed5L(Object planObj) {
    return planObj instanceof DowncallPlan p && p.mh5L() != null;
  }

  static boolean hasUnboxed6L(Object planObj) {
    return planObj instanceof DowncallPlan p && p.mh6L() != null;
  }

  /** W29N: whether the plan carries the raw-addr+primitive zero-alloc handle. */
  static boolean hasRawAddrPrim(Object planObj) {
    return planObj instanceof DowncallPlan p && p.rawAddrPrimMh() != null;
  }

  /** W11-3: whether the plan's handle was built with {@code critical(false)}. */
  static boolean planIsCritical(Object planObj) {
    return planObj instanceof DowncallPlan p && p.critical();
  }

  /**
   * W16-1: whether the plan's C symbol is a statically verified bounded
   * straight-line errno-free leaf ({@link StaticCLeafVerifier}). Such plans
   * carry a {@code critical(false)} handle built <em>without</em> {@code
   * CAPTURE_ERRNO}: the unboxed {@code invokeForeignPlan0L..6L} and {@link
   * #executePlan} fast paths invoke it directly with no {@link
   * CarrierFfiState} lookup and no errno publish/capture.
   */
  public static boolean planIsVerifiedLeaf(Object planObj) {
    return planObj instanceof DowncallPlan p && p.verifiedErrnoFreeLeaf();
  }

  /**
   * W29AL: link-time verified-leaf verdict for one {@code (symbol, sig)}
   * pair, shared by {@link FfiDowncallBootstrap#bootstrapIsVerifiedLeaf}.
   * Resolves through {@link #resolveDowncallPlan} (the exact library state,
   * renames, and binary verification the per-call path and {@code
   * bootstrapPlanN} use) and reads the plan's verified-leaf bit, so the
   * pre-call guard site links the identical verdict {@code bootstrapPlanN}
   * binds one instruction later. Unresolvable or malformed pairs answer
   * {@code false} (fully gated sequence); never throws.
   */
  public static boolean isVerifiedLeafPlan(String symbol, String sig) {
    Object plan;
    try {
      plan = resolveDowncallPlan(symbol, sig);
    } catch (RuntimeException ignored) {
      return false;
    }
    return plan != null && planIsVerifiedLeaf(plan);
  }

  /**
   * W20-2: whether the plan may touch C stdio. Statically verified leaves
   * are proven call/syscall/global-free (they cannot touch {@code FILE*}
   * buffers), so they skip both {@link #markCStdioDirty} bumps; every other
   * plan stays conservatively dirty.
   */
  public static boolean planTouchesStdio(Object planObj) {
    return !(planObj instanceof DowncallPlan p) || p.touchesStdio();
  }

  /**
   * W20-2: whether the plan's {@code memcmp}/{@code memcpy}/{@code
   * memmove}/{@code memset} symbol resolves to genuine system libc and
   * takes the pure-Java intrinsic (test observability).
   */
  public static boolean planSmallMemDirect(Object planObj) {
    return planObj instanceof DowncallPlan p && p.smallMemDirect();
  }

  /** W20-2: test-observable count of {@link #markCStdioDirty} bumps. */
  public static long stdioDirtyCount() {
    return CSTDIO_DIRTY_SEQ.get();
  }

  /**
   * W16-1: the verified leaf's capture-free unboxed handle for {@code arity}
   * ({@code (long x arity) -> long}), or {@code null} when the plan is not
   * a verified leaf, has no unboxed handle, or the arity is out of range.
   * Consumed by {@link FfiDowncallBootstrap} for direct {@code
   * ConstantCallSite} binding.
   */
  static java.lang.invoke.MethodHandle planLeafHandle(Object planObj, int arity) {
    if (!(planObj instanceof DowncallPlan p) || !p.verifiedErrnoFreeLeaf()) {
      return null;
    }
    return directUnboxedHandle(p, arity);
  }

  /**
   * W34V: the verified leaf's pristine exact-type FFM downcall handle for
   * {@code type}, or {@code null} when the plan is not a verified leaf or
   * the pristine handle's type differs from {@code type}.
   *
   * <p>A verified leaf's {@link DowncallPlan#mh} is already the capture-free
   * {@code critical(false)} downcall built from the plan's own descriptor,
   * so when its type matches the call-site type exactly (e.g. a {@code
   * word32 -> word32} leaf against an {@code (int)int} site) the bootstrap
   * binds it directly with zero {@code MethodHandle} adapters: no {@code
   * explicitCastArguments} widening/narrowing layer, no per-call carrier
   * work, and the exact signed/unsigned narrowing semantics the {@code
   * (long)long} adaptation was verified against ({@code Wave11FfiCriticalCheck},
   * {@code Wave16FfiLeafVerifierAndIndyCheck}). Any type mismatch (pointer
   * lanes, {@code void} returns against long-return sites, narrow carriers
   * such as the GP-{@code word8} {@code char} lane) refuses with {@code
   * null} so the caller keeps the existing adapted binding bit-for-bit.
   */
  public static java.lang.invoke.MethodHandle planExactLeafHandle(
      Object planObj, java.lang.invoke.MethodType type) {
    if (!(planObj instanceof DowncallPlan p) || !p.verifiedErrnoFreeLeaf() || type == null) {
      return null;
    }
    java.lang.invoke.MethodHandle exact = p.mh();
    if (exact != null && exact.type().equals(type)) {
      return exact;
    }
    return null;
  }

  /**
   * W20-2: the plan's pre-adapted unboxed handle for {@code arity} ({@code
   * (MemorySegment, long x arity) -> long} on the capture-segment path,
   * {@code (long x arity) -> long} on the verified-leaf capture-free path),
   * or {@code null} when the plan carries no unboxed handle for the arity.
   * Consumed by {@link FfiDowncallBootstrap} linkage and introspection.
   */
  public static java.lang.invoke.MethodHandle directUnboxedHandle(Object planObj, int arity) {
    if (!(planObj instanceof DowncallPlan p)) {
      return null;
    }
    return switch (arity) {
      case 0 -> p.mh0L();
      case 1 -> p.mh1L();
      case 2 -> p.mh2L();
      case 3 -> p.mh3L();
      case 4 -> p.mh4L();
      case 5 -> p.mh5L();
      case 6 -> p.mh6L();
      default -> null;
    };
  }

  // ---------------------------------------------------------- W20-2 small mem intrinsics

  /**
   * W20-2: maximum byte count handled by the word-at-a-time small path.
   * {@code Data.ByteString} invokes {@code memcmp}/{@code memcpy} 100,000+
   * times on 1..18 byte k-mer keys; crossing FFM into libc for 8 bytes
   * wastes ~95% of the call in transition overhead.
   */
  static final int SMALL_MEM_MAX = 64;

  /** W20-2: libc symbols answered in pure Java, never via a downcall. */
  private static final java.util.Set<String> SMALL_MEM_SYMBOLS =
      java.util.Set.of("memcmp", "bcmp", "memcpy", "memmove", "memset");

  /** W20-2: whether {@code cleanSym} names a pure-Java small-mem intrinsic. */
  static boolean isSmallMemIntrinsic(String cleanSym) {
    return cleanSym != null && SMALL_MEM_SYMBOLS.contains(cleanSym);
  }

  /**
   * W20-2: whether {@code targetSeg} is the genuine system-libc resolution
   * of {@code name}: {@code defaultLookup()} resolves the name to the same
   * address. A user library that merely re-exports libc (the native linker's
   * dependency scope makes every user library "contain" libc symbols) does
   * not disqualify the genuine address; a user library that defines its own
   * divergent symbol does (its address differs, so the legacy path calls
   * the user's code, exactly like the Wave12 shadow stub).
   */
  private static boolean resolvesToDefaultLibc(
      String name, java.lang.foreign.MemorySegment targetSeg) {
    if (name == null || name.isEmpty() || targetSeg == null) {
      return false;
    }
    try {
      java.util.Optional<java.lang.foreign.MemorySegment> def =
          java.lang.foreign.Linker.nativeLinker().defaultLookup().find(name);
      return def.isPresent() && def.get().address() == targetSeg.address();
    } catch (Throwable ignored) {
      return false;
    }
  }

  /**
   * W20-2: pure-Java {@code memcmp}/{@code bcmp}/{@code memcpy}/{@code
   * memmove}/{@code memset} for genuine (unshadowed {@code defaultLookup()})
   * libc symbols, or {@link #HEAP_CRITICAL_MISS} for a clean fallback to the
   * heap-critical/legacy downcall path with bit-identical behavior.
   *
   * <p>The intrinsic runs only for fully validated in-bounds spans over
   * {@link NativeSegment}, {@link ByteArray}, or {@code STATIC} {@link Addr}
   * carriers ({@code [off, off + n)} validated identically on the small and
   * bulk paths): any doubt — shadowed/user-library symbol, dynamic target,
   * fd-ordering plan, unsupported carrier (raw absolute addresses, lifted
   * cells, non-pointer objects), closed owner, frozen destination, static
   * destination, overrun span, or negative length — misses so the exact
   * legacy path below runs. Native/STATIC overruns and NULL dereferences
   * fail closed ({@link IndexOutOfBoundsException}) instead of running an
   * unsafe libc over-read; {@link ByteArray} overruns miss (the legacy
   * path's historical over-read behavior is preserved).
   *
   * <p>{@code n == 0} answers without dereferencing (0 for compare, the
   * destination for copy/fill), matching C. Small spans ({@code n <= 64})
   * run word-at-a-time ({@code JAVA_LONG_UNALIGNED} with {@code
   * Long.reverseBytes} on little-endian for lexicographic unsigned {@code
   * memcmp}, load-first {@code memmove} for overlap safety, word {@code
   * memset}); larger spans delegate to the bulk {@code
   * MemorySegment.mismatch}/{@code copy}/{@code fill} path when both spans
   * are segment-backed, else a word loop over the same validated lanes.
   * The intrinsic never touches errno (libc {@code mem*} never does) and
   * never marks C stdio: the values and refusals are identical with zero
   * FFM transitions.
   */
  private static Object trySmallMemIntrinsic(
      DowncallPlan plan, String symbol, String cleanSym, Object[] args) {
    if (!plan.smallMemDirect() || plan.fdOrdering() || plan.isCapiPrintf()) {
      return HEAP_CRITICAL_MISS;
    }
    if (plan.arity() != 3) {
      return HEAP_CRITICAL_MISS;
    }
    int si = plan.startIdx();
    if (args == null || args.length < si + 3 || !(args[si + 2] instanceof Number nn)) {
      return HEAP_CRITICAL_MISS;
    }
    long n = nn.longValue();
    if (n < 0L) {
      return HEAP_CRITICAL_MISS;
    }
    String[] reps = plan.rawArgReps();
    if (reps == null || reps.length < si + 3) {
      return HEAP_CRITICAL_MISS;
    }
    if (!isHeapCriticalAddrRep(reps[si]) || !isPureIntWordRep(reps[si + 2])) {
      return HEAP_CRITICAL_MISS;
    }
    String resRep = plan.resRep();
    switch (cleanSym) {
      case "memcmp", "bcmp" -> {
        if (!isHeapCriticalAddrRep(reps[si + 1]) || !isPureIntWordRep(resRep)) {
          return HEAP_CRITICAL_MISS;
        }
        if (n == 0L) {
          return 0L;
        }
        SmallSpan s0 = smallReadSpan(args[si], n);
        SmallSpan s1 = smallReadSpan(args[si + 1], n);
        if (s0 == null || s1 == null) {
          return HEAP_CRITICAL_MISS;
        }
        int cmp = smallMemcmp(s0, s1, n);
        smallFence(s0);
        smallFence(s1);
        return (long) cmp & plan.wordResMask();
      }
      case "memcpy", "memmove" -> {
        if (!isHeapCriticalAddrRep(reps[si + 1])) {
          return HEAP_CRITICAL_MISS;
        }
        boolean wantAddr = "addr".equals(resRep);
        if (!wantAddr && !"void".equals(resRep)) {
          return HEAP_CRITICAL_MISS;
        }
        Object dst = args[si];
        if (n == 0L) {
          if (wantAddr) {
            return dst instanceof Addr a ? a : HEAP_CRITICAL_MISS;
          }
          return null;
        }
        if (wantAddr && !(dst instanceof Addr)) {
          return HEAP_CRITICAL_MISS;
        }
        SmallSpan d = smallWriteSpan(dst, n);
        SmallSpan s = smallReadSpan(args[si + 1], n);
        if (d == null || s == null) {
          return HEAP_CRITICAL_MISS;
        }
        smallMemmove(d, s, n);
        smallFence(d);
        smallFence(s);
        if (wantAddr) {
          return dst;
        }
        return null;
      }
      case "memset" -> {
        if (!isPureIntWordRep(reps[si + 1])) {
          return HEAP_CRITICAL_MISS;
        }
        if (!(args[si + 1] instanceof Number cn)) {
          return HEAP_CRITICAL_MISS;
        }
        // C unsigned-char conversion of the fill value.
        byte c = (byte) (cn.longValue() & 0xFFL);
        boolean wantAddr = "addr".equals(resRep);
        if (!wantAddr && !"void".equals(resRep)) {
          return HEAP_CRITICAL_MISS;
        }
        Object dst = args[si];
        if (n == 0L) {
          if (wantAddr) {
            return dst instanceof Addr a ? a : HEAP_CRITICAL_MISS;
          }
          return null;
        }
        if (wantAddr && !(dst instanceof Addr)) {
          return HEAP_CRITICAL_MISS;
        }
        SmallSpan d = smallWriteSpan(dst, n);
        if (d == null) {
          return HEAP_CRITICAL_MISS;
        }
        smallMemset(d, c, n);
        smallFence(d);
        if (wantAddr) {
          return dst;
        }
        return null;
      }
      default -> {
        return HEAP_CRITICAL_MISS;
      }
    }
  }

  /**
   * Cold mem* span refusal builders (B3 inline-budget outlining): every
   * carrier string concatenation in the small-mem validators and the
   * {@code memcmpCrossSpace} entries lives here, never on the hot span
   * checks, so the hot entries carry zero {@code invokedynamic} string
   * concats. Every message is byte-identical to the pre-B3 inline string.
   */
  private static IndexOutOfBoundsException coldMemNull(long n) {
    return new IndexOutOfBoundsException("REFUSED: mem* over NULL with n=" + n);
  }

  private static IndexOutOfBoundsException coldMemRange(long tok, long n, long size) {
    return new IndexOutOfBoundsException(
        "REFUSED: mem* range [" + tok + ", " + (tok + n) + ") over span " + size);
  }

  private static IndexOutOfBoundsException coldMemStaticRange(int payload) {
    return new IndexOutOfBoundsException("REFUSED: mem* range over STATIC span " + payload);
  }

  private static IndexOutOfBoundsException coldMemcmpNull(long n) {
    return new IndexOutOfBoundsException("REFUSED: memcmp over NULL with n=" + n);
  }

  private static IndexOutOfBoundsException coldMemcmpRange(long tok, long n, long size) {
    return new IndexOutOfBoundsException(
        "REFUSED: memcmp range [" + tok + ", " + (tok + n) + ") over span " + size);
  }

  private static IndexOutOfBoundsException coldMemcmpStaticRange(int payload) {
    return new IndexOutOfBoundsException("REFUSED: memcmp range over STATIC span " + payload);
  }

  private static IndexOutOfBoundsException coldMemcmpByteArrayRange(long n, long size) {
    return new IndexOutOfBoundsException(
        "REFUSED: memcmp range [0, " + n + ") over ByteArray span " + size);
  }

  private static IllegalStateException coldMemcmpCarrier(String carrier) {
    return new IllegalStateException("REFUSED: memcmp over unsupported carrier " + carrier);
  }

  private static IllegalStateException coldMemcmpNegative(long n) {
    return new IllegalStateException("REFUSED: memcmp with negative length " + n);
  }

  private static IndexOutOfBoundsException coldSpanPast(long len, long i, boolean word) {
    return word
        ? new IndexOutOfBoundsException("mem* span word read past " + len + ": " + i)
        : new IndexOutOfBoundsException("mem* span read past " + len + ": " + i);
  }

  private static IndexOutOfBoundsException coldSpanWritePast(long len, long i, boolean word) {
    return word
        ? new IndexOutOfBoundsException("mem* span word write past " + len + ": " + i)
        : new IndexOutOfBoundsException("mem* span write past " + len + ": " + i);
  }

  /**
   * B3 split of the NATIVE arm shared by {@link #smallReadSpan} and {@link
   * #smallWriteSpan}: validated native slice of at least {@code n} bytes,
   * or null to miss back to the legacy path (closed owner). The bound
   * checks are the exact pre-B3 sequence ({@code tok} in span, then {@code
   * n} against the remainder, so {@code size - tok} cannot underflow);
   * messages byte-identical. Extracting the arm keeps both validators
   * under the 325 B inline budget.
   */
  private static SmallSpan smallNativeSpan(Addr a, long n) {
    if (!(a.owner instanceof NativeSegment ns)) {
      throw new IllegalStateException("REFUSED: mem* NATIVE Addr without a segment");
    }
    if (ns.isClosed()) {
      return null;
    }
    long size = ns.byteSize();
    long tok = a.token;
    if (tok < 0L || tok > size) {
      throw new IndexOutOfBoundsException("REFUSED: mem* base outside its segment");
    }
    if (n > size - tok) {
      throw coldMemRange(tok, n, size);
    }
    try {
      ns.markNativeTouched();
    } catch (RuntimeException ignored) {
    }
    return new SmallSpan(ns, ns.segment().asSlice(tok, n), 0L, null, null, n);
  }

  /**
   * W20-2: validated readable span of at least {@code n} bytes, or {@code
   * null} to miss back to the legacy path. Native/STATIC spans overrun or
   * NULL with {@code n > 0} fail closed; every other doubt (closed owner,
   * frozen is fine for reads, unsupported carrier, raw absolute address,
   * overrun heap array) misses so legacy behavior runs bit-identically.
   */
  private static SmallSpan smallReadSpan(Object arg, long n) {
    if (arg == null) {
      throw coldMemNull(n);
    }
    if (arg instanceof Addr a) {
      return switch (a.profile()) {
        case NATIVE -> smallNativeSpan(a, n);
        case STATIC -> {
          if (!(a.owner instanceof byte[] bytes)) {
            throw new IllegalStateException("REFUSED: mem* STATIC Addr without bytes");
          }
          long tok = a.token;
          if (tok < 0L || tok > bytes.length) {
            throw new IndexOutOfBoundsException("REFUSED: mem* base outside its literal");
          }
          // The NUL terminator one past the payload reads as 0 (C string
          // semantics); anything past it fails closed.
          long avail = (long) bytes.length - tok + 1L;
          if (n > avail) {
            throw coldMemStaticRange(bytes.length);
          }
          yield SmallSpan.ofBytes(bytes, tok, n);
        }
        case PURE -> {
          if (a.token == 0L) {
            throw coldMemNull(n);
          }
          // Raw absolute address: unbounded span, legacy FFI shape. Miss so
          // the legacy path performs the identical raw access.
          yield null;
        }
        default -> {
          // MANAGED (no machine bytes): miss; the legacy converter refuses
          // loudly with the identical diagnostic.
          yield null;
        }
      };
    }
    if (arg instanceof ByteArray ba) {
      long len = ba.length();
      if (n > len) {
        return null;
      }
      return SmallSpan.ofByteArray(ba, n);
    }
    // HsArray/StablePtr/raw segments: miss; legacy converts or refuses.
    return null;
  }

  /**
   * W20-2: validated writable span of at least {@code n} bytes, or {@code
   * null} to miss back to the legacy path. Frozen destinations, {@code
   * STATIC} literals, and NULL with {@code n > 0} miss (legacy preserves
   * its exact historical behavior there); native overruns fail closed.
   */
  private static SmallSpan smallWriteSpan(Object arg, long n) {
    if (arg == null) {
      throw coldMemNull(n);
    }
    if (arg instanceof Addr a) {
      return switch (a.profile()) {
        case NATIVE -> smallNativeSpan(a, n);
        case STATIC -> {
          // Immutable literal: miss; legacy keeps its exact shape (an
          // arena-copy write that callers discard).
          yield null;
        }
        case PURE -> {
          if (a.token == 0L) {
            throw coldMemNull(n);
          }
          // Raw absolute address: unbounded span, legacy FFI shape. Miss so
          // the legacy path performs the identical raw access.
          yield null;
        }
        default -> {
          // MANAGED: miss; legacy refuses loudly.
          yield null;
        }
      };
    }
    if (arg instanceof ByteArray ba) {
      if (ba.isFrozen()) {
        return null;
      }
      long len = ba.length();
      if (n > len) {
        return null;
      }
      return SmallSpan.ofByteArray(ba, n);
    }
    return null;
  }

  /**
   * W20-2: one validated span for the small-mem intrinsics. Exactly one of
   * the carriers is set: a native slice ({@code ns} + {@code seg}), a
   * static literal ({@code bytes} + {@code base}, NUL-terminated reads), or
   * a heap array ({@code ba}). The span covers at least {@code len} bytes
   * from its base; every accessor fails closed past it.
   */
  private static final class SmallSpan {
    final NativeSegment ns;
    final java.lang.foreign.MemorySegment seg;
    final long base;
    final byte[] bytes;
    final ByteArray ba;
    final long len;

    SmallSpan(
        NativeSegment ns,
        java.lang.foreign.MemorySegment seg,
        long base,
        byte[] bytes,
        ByteArray ba,
        long len) {
      this.ns = ns;
      this.seg = seg;
      this.base = base;
      this.bytes = bytes;
      this.ba = ba;
      this.len = len;
    }

    static SmallSpan ofBytes(byte[] bytes, long base, long n) {
      return new SmallSpan(
          null, java.lang.foreign.MemorySegment.ofArray(bytes), base, bytes, null, n);
    }

    static SmallSpan ofByteArray(ByteArray ba, long n) {
      return new SmallSpan(null, null, 0L, null, ba, n);
    }

    byte get(long i) {
      if (i < 0L || i >= len) {
        throw coldSpanPast(len, i, false);
      }
      if (ba != null) {
        return ba.readInt8((int) i);
      }
      if (bytes != null) {
        long at = base + i;
        if (at == bytes.length) {
          return 0;
        }
        return bytes[(int) at];
      }
      return seg.get(java.lang.foreign.ValueLayout.JAVA_BYTE, base + i);
    }

    void set(long i, byte v) {
      if (i < 0L || i >= len) {
        throw coldSpanWritePast(len, i, false);
      }
      if (ba != null) {
        ba.writeInt8((int) i, v);
        return;
      }
      if (bytes != null) {
        throw new IllegalStateException("REFUSED: mem* write to a STATIC span");
      }
      seg.set(java.lang.foreign.ValueLayout.JAVA_BYTE, base + i, v);
    }

    long getWord(long i) {
      if (i < 0L || i + 8L > len) {
        throw coldSpanPast(len, i, true);
      }
      if (ba != null) {
        return ba.readInt64((int) i);
      }
      if (bytes != null) {
        long at = base + i;
        long w = 0L;
        for (int k = 0; k < 8; k++) {
          long b;
          if (at + k == bytes.length) {
            b = 0L;
          } else {
            b = bytes[(int) (at + k)] & 0xFFL;
          }
          w |= b << (k * 8);
        }
        return w;
      }
      return seg.get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, base + i);
    }

    void setWord(long i, long w) {
      if (i < 0L || i + 8L > len) {
        throw coldSpanWritePast(len, i, true);
      }
      if (ba != null) {
        ba.writeInt64((int) i, w);
        return;
      }
      if (bytes != null) {
        // Byte-array carriers are read-only in this intrinsic (writes only
        // ever target native or ByteArray spans); fail closed loudly.
        throw new IllegalStateException("REFUSED: mem* write to a STATIC span");
      }
      seg.set(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, base + i, w);
    }

    /**
     * Bulk segment view of {@code [0, n)}, or {@code null} when this span
     * has no backing segment for the whole range (heap array, or a static
     * read covering the NUL terminator).
     */
    java.lang.foreign.MemorySegment bulkView(long n) {
      if (ba != null || seg == null || n > len) {
        return null;
      }
      if (bytes != null && base + n > bytes.length) {
        return null;
      }
      try {
        return seg.asSlice(base, n);
      } catch (RuntimeException e) {
        return null;
      }
    }
  }

  /** Keep a native owner reachable across the pure-Java span operation. */
  private static void smallFence(SmallSpan s) {
    if (s != null && s.ns != null) {
      java.lang.ref.Reference.reachabilityFence(s.ns);
    }
    if (s != null && s.bytes != null) {
      java.lang.ref.Reference.reachabilityFence(s.bytes);
    }
    if (s != null && s.ba != null) {
      java.lang.ref.Reference.reachabilityFence(s.ba);
    }
  }

  /**
   * W20-2: lexicographic unsigned {@code memcmp} over two validated spans:
   * negative when {@code s0 < s1}, zero when equal, positive when greater
   * (the first differing unsigned byte's difference, exactly like C).
   */
  private static int smallMemcmp(SmallSpan s0, SmallSpan s1, long n) {
    java.lang.foreign.MemorySegment v0 = s0.bulkView(n);
    java.lang.foreign.MemorySegment v1 = s1.bulkView(n);
    if (v0 != null && v1 != null && n > SMALL_MEM_MAX) {
      long mm = java.lang.foreign.MemorySegment.mismatch(v0, 0L, n, v1, 0L, n);
      if (mm < 0L) {
        return 0;
      }
      return (v0.get(java.lang.foreign.ValueLayout.JAVA_BYTE, mm) & 0xFF)
          - (v1.get(java.lang.foreign.ValueLayout.JAVA_BYTE, mm) & 0xFF);
    }
    boolean le = java.nio.ByteOrder.nativeOrder() == java.nio.ByteOrder.LITTLE_ENDIAN;
    long off = 0L;
    long end = n & ~7L;
    while (off < end) {
      long w0 = s0.getWord(off);
      long w1 = s1.getWord(off);
      if (w0 != w1) {
        if (le) {
          w0 = Long.reverseBytes(w0);
          w1 = Long.reverseBytes(w1);
        }
        int idx = Long.numberOfLeadingZeros(w0 ^ w1) >>> 3;
        int shift = (7 - idx) * 8;
        return (int) (((w0 >>> shift) & 0xFFL) - ((w1 >>> shift) & 0xFFL));
      }
      off += 8L;
    }
    while (off < n) {
      int b0 = s0.get(off) & 0xFF;
      int b1 = s1.get(off) & 0xFF;
      if (b0 != b1) {
        return b0 - b1;
      }
      off++;
    }
    return 0;
  }

  /**
   * W20-2: overlap-safe {@code memmove} over validated spans (load-first for
   * {@code n <= 64}, so {@code [off, off+n) -> [off+1, off+1+n)} copies
   * exactly; bulk {@code MemorySegment.copy} past that, which already has
   * {@code memmove} semantics).
   */
  private static void smallMemmove(SmallSpan d, SmallSpan s, long n) {
    java.lang.foreign.MemorySegment vd = d.bulkView(n);
    java.lang.foreign.MemorySegment vs = s.bulkView(n);
    if (vd != null && vs != null && n > SMALL_MEM_MAX) {
      java.lang.foreign.MemorySegment.copy(vs, 0L, vd, 0L, n);
      return;
    }
    if (n <= SMALL_MEM_MAX) {
      int m = (int) n;
      long[] words = new long[(m + 7) >>> 3];
      int wi = 0;
      long off = 0L;
      long end = n & ~7L;
      while (off < end) {
        words[wi++] = s.getWord(off);
        off += 8L;
      }
      int tailStart = (int) off;
      // Load the tail before any store: fully overlap-safe.
      byte[] tail = new byte[m - tailStart];
      for (int i = 0; i < tail.length; i++) {
        tail[i] = s.get(tailStart + i);
      }
      off = 0L;
      wi = 0;
      while (off < end) {
        d.setWord(off, words[wi++]);
        off += 8L;
      }
      for (int i = 0; i < tail.length; i++) {
        d.set(tailStart + i, tail[i]);
      }
      return;
    }
    long off = 0L;
    long end = n & ~7L;
    while (off < end) {
      d.setWord(off, s.getWord(off));
      off += 8L;
    }
    while (off < n) {
      d.set(off, s.get(off));
      off++;
    }
  }

  /** W20-2: word {@code memset} over a validated span. */
  private static void smallMemset(SmallSpan d, byte c, long n) {
    java.lang.foreign.MemorySegment vd = d.bulkView(n);
    if (vd != null && n > SMALL_MEM_MAX) {
      vd.fill(c);
      return;
    }
    long repeated = (c & 0xFFL) * 0x0101010101010101L;
    long off = 0L;
    long end = n & ~7L;
    while (off < end) {
      d.setWord(off, repeated);
      off += 8L;
    }
    while (off < n) {
      d.set(off, c);
      off++;
    }
  }

  // ---------------------------------------------------------- W29AH cross-space memcmp

  /**
   * B3 split: one validated {@code memcmpCrossSpace} carrier (kind {@code
   * 0} = native segment, {@code 1} = static bytes with the NUL-terminator
   * rule, {@code 2} = {@link ByteArray} at base zero, as in {@link #mxByte}
   * / {@link #mxWord}). Two short-lived carriers per call; the side checks
   * run in the exact pre-B3 order (side 0 fully before side 1, including
   * the native-touched marks) with byte-identical messages. Splitting the
   * dual 5-way carrier switch out of the entry keeps every piece under the
   * 325 B inline budget so C2 can inline the whole chain.
   */
  private static final class MemcmpSide {
    final int kind;
    final java.lang.foreign.MemorySegment sg;
    final long sb;
    final byte[] by;
    final long bb;
    final ByteArray ba;

    MemcmpSide(
        int kind,
        java.lang.foreign.MemorySegment sg,
        long sb,
        byte[] by,
        long bb,
        ByteArray ba) {
      this.kind = kind;
      this.sg = sg;
      this.sb = sb;
      this.by = by;
      this.bb = bb;
      this.ba = ba;
    }
  }

  /** B3 split: the NATIVE arm of {@link #memcmpSide} (checks, touched mark, bind). */
  private static MemcmpSide memcmpNativeSide(Addr a, long n) {
    if (!(a.owner instanceof NativeSegment ns)) {
      throw new IllegalStateException("REFUSED: memcmp NATIVE Addr without a segment");
    }
    if (ns.isClosed()) {
      throw new IllegalStateException("REFUSED: memcmp over a closed segment");
    }
    long size = ns.byteSize();
    long tok = a.token;
    if (tok < 0L || tok > size) {
      throw new IndexOutOfBoundsException("REFUSED: memcmp base outside its segment");
    }
    if (n > size - tok) {
      throw coldMemcmpRange(tok, n, size);
    }
    ns.markNativeTouched();
    return new MemcmpSide(0, ns.segment(), tok, null, 0L, null);
  }

  /** B3 split: the STATIC arm of {@link #memcmpSide} (checks, NUL-aware bind). */
  private static MemcmpSide memcmpStaticSide(Addr a, long n) {
    if (!(a.owner instanceof byte[] bytes)) {
      throw new IllegalStateException("REFUSED: memcmp STATIC Addr without bytes");
    }
    long tok = a.token;
    if (tok < 0L || tok > bytes.length) {
      throw new IndexOutOfBoundsException("REFUSED: memcmp base outside its literal");
    }
    long avail = (long) bytes.length - tok + 1L;
    if (n > avail) {
      throw coldMemcmpStaticRange(bytes.length);
    }
    return new MemcmpSide(1, null, 0L, bytes, tok, null);
  }

  /**
   * B3 split: one validated side of {@link #memcmpCrossSpace}. The
   * NATIVE/STATIC arms delegate to {@link #memcmpNativeSide} /
   * {@link #memcmpStaticSide}; the remaining arms are small enough to stay
   * inline with the exact pre-B3 checks and messages.
   */
  private static MemcmpSide memcmpSide(Object p, long n) {
    if (p instanceof Addr a) {
      switch (a.profile()) {
        case NATIVE -> {
          return memcmpNativeSide(a, n);
        }
        case STATIC -> {
          return memcmpStaticSide(a, n);
        }
        case PURE -> {
          if (a.token == 0L) {
            throw coldMemcmpNull(n);
          }
          throw new IllegalStateException("REFUSED: memcmp over a raw absolute address");
        }
        default -> {
          throw new IllegalStateException("REFUSED: memcmp over a MANAGED Addr (no machine bytes)");
        }
      }
    }
    if (p instanceof ByteArray ba) {
      long len = ba.length();
      if (n > len) {
        throw coldMemcmpByteArrayRange(n, len);
      }
      return new MemcmpSide(2, null, 0L, null, 0L, ba);
    }
    throw coldMemcmpCarrier(p.getClass().getName());
  }

  /**
   * W29AH: zero-copy pure-Java {@code memcmp} across the guest address spaces
   * behind NoFib {@code shootout/k-nucleotide} {@code entryMatches}: one
   * {@code Addr} points into a pinned {@link ByteArray} (its canonical
   * {@link NativeSegment} view) and the other into off-heap {@code
   * mallocBytes} storage, compared for lengths {@code k = 1, 2, 3, 4, 6, 12,
   * 18}.
   *
   * <p>Each side is an {@link Addr} (any profile), a {@link ByteArray} (base
   * offset zero), or Java {@code null} (C {@code NULL}). {@code n == 0}
   * answers {@code 0} without dereferencing, exactly like C. Otherwise both
   * spans {@code [tok, tok + n)} are bounds-checked and closed-segment
   * checked identically to the {@code smallReadSpan} safety rules: native
   * overruns and bases outside the segment fail closed with {@link
   * IndexOutOfBoundsException}, closed segments with {@link
   * IllegalStateException}, {@code NULL} with {@code n > 0} with {@link
   * IndexOutOfBoundsException}, raw absolute ({@code PURE} nonzero) and
   * {@code MANAGED} addresses and unknown carriers with {@link
   * IllegalStateException} (never a raw over-read). {@code STATIC} sides
   * keep the C-string NUL-terminator rule (one past the payload reads as 0).
   *
   * <p>The comparison is unsigned ({@code Byte.toUnsignedInt(a) -
   * Byte.toUnsignedInt(b)}, the first differing byte's difference, exactly
   * like C), word-at-a-time for {@code n >= 8} ({@code
   * JAVA_LONG_UNALIGNED} with {@code Long.reverseBytes} on little-endian for
   * lexicographic order, the same SWAR as {@link #smallMemcmp}) plus a short
   * tail loop. B3: two short-lived side carriers (non-escaping,
   * scalar-replaceable), zero FFM transition, zero errno traffic: the hot
   * {@code k <= 18} loop stays in Java registers.
   *
   * @return the C {@code int} result sign-extended to {@code long}
   *     (negative, zero, or positive)
   */
  public static long memcmpCrossSpace(Object p0, Object p1, long n) {
    if (n == 0L) {
      return 0L;
    }
    if (n < 0L) {
      throw coldMemcmpNegative(n);
    }
    if (p0 == null || p1 == null) {
      throw coldMemcmpNull(n);
    }
    // Side 0 validates (and marks) fully before side 1, exactly as the
    // pre-B3 sequential switches did.
    MemcmpSide s0 = memcmpSide(p0, n);
    MemcmpSide s1 = memcmpSide(p1, n);
    return memcmpCore(s0, s1, p0, p1, n);
  }

  /**
   * B3 split: the word-at-a-time + tail comparison core of {@link
   * #memcmpCrossSpace} over two validated sides. Unsigned first-difference
   * semantics and the reachability fences are unchanged.
   */
  private static long memcmpCore(MemcmpSide s0, MemcmpSide s1, Object p0, Object p1, long n) {
    boolean le = java.nio.ByteOrder.nativeOrder() == java.nio.ByteOrder.LITTLE_ENDIAN;
    long off = 0L;
    long end = n & ~7L;
    while (off < end) {
      long w0 = mxWord(s0.kind, s0.sg, s0.sb, s0.by, s0.bb, s0.ba, off);
      long w1 = mxWord(s1.kind, s1.sg, s1.sb, s1.by, s1.bb, s1.ba, off);
      if (w0 != w1) {
        if (le) {
          w0 = Long.reverseBytes(w0);
          w1 = Long.reverseBytes(w1);
        }
        int idx = Long.numberOfLeadingZeros(w0 ^ w1) >>> 3;
        int shift = (7 - idx) * 8;
        long diff = ((w0 >>> shift) & 0xFFL) - ((w1 >>> shift) & 0xFFL);
        java.lang.ref.Reference.reachabilityFence(p0);
        java.lang.ref.Reference.reachabilityFence(p1);
        return diff;
      }
      off += 8L;
    }
    while (off < n) {
      int b0 = mxByte(s0.kind, s0.sg, s0.sb, s0.by, s0.bb, s0.ba, off) & 0xFF;
      int b1 = mxByte(s1.kind, s1.sg, s1.sb, s1.by, s1.bb, s1.ba, off) & 0xFF;
      if (b0 != b1) {
        java.lang.ref.Reference.reachabilityFence(p0);
        java.lang.ref.Reference.reachabilityFence(p1);
        return (long) (b0 - b1);
      }
      off++;
    }
    java.lang.ref.Reference.reachabilityFence(p0);
    java.lang.ref.Reference.reachabilityFence(p1);
    return 0L;
  }

  /**
   * W29AH: one validated byte for {@link #memcmpCrossSpace} (kind {@code 0} =
   * native segment, {@code 1} = static bytes with the NUL-terminator rule,
   * {@code 2} = {@link ByteArray} at base zero).
   */
  private static byte mxByte(
      int kind,
      java.lang.foreign.MemorySegment sg,
      long sb,
      byte[] by,
      long bb,
      ByteArray ba,
      long i) {
    if (kind == 0) {
      return sg.get(java.lang.foreign.ValueLayout.JAVA_BYTE, sb + i);
    }
    if (kind == 1) {
      long at = bb + i;
      if (at == by.length) {
        return 0;
      }
      return by[(int) at];
    }
    return ba.readInt8((int) i);
  }

  /**
   * W29AH: one validated little-endian word for {@link #memcmpCrossSpace},
   * over the same carrier kinds ({@code i + 8} is always in span: the caller
   * only issues word reads below {@code n & ~7}).
   */
  private static long mxWord(
      int kind,
      java.lang.foreign.MemorySegment sg,
      long sb,
      byte[] by,
      long bb,
      ByteArray ba,
      long i) {
    if (kind == 0) {
      return sg.get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, sb + i);
    }
    if (kind == 2) {
      return ba.readInt64((int) i);
    }
    long at = bb + i;
    long w = 0L;
    for (int k = 0; k < 8; k++) {
      long b = (at + k == by.length) ? 0L : (by[(int) (at + k)] & 0xFFL);
      w |= b << (k * 8);
    }
    return w;
  }

  /**
   * W16-1: owner-relative {@code memchr} for {@code ByteString.elemIndex}
   * (TODO line 71). Pure-Java word-SWAR byte scan with zero pinning and
   * zero FFI: no {@code pin()}, no downcall, no errno traffic.
   *
   * <p>Supported owners: {@link ByteArray} (unpinned {@code words[]} and
   * pinned native views alike, read through the validated scalar lanes),
   * {@link NativeSegment}, {@link Addr} ({@code NATIVE} and {@code STATIC};
   * {@code PURE} reads its raw token address, {@code MANAGED} refuses), and
   * a raw {@code byte[]} (a {@code STATIC} literal).
   *
   * <p>The scan covers {@code [baseOffset, baseOffset + len)} of the
   * owner's bytes and returns the matching offset relative to {@code
   * baseOffset} ({@code 0..len-1}), or {@code -1L} when absent ({@code
   * len == 0} answers {@code -1L} without dereferencing). Out-of-span
   * ranges, negative offsets/lengths, null owners, and unsupported owners
   * refuse loudly (never wrap, never read past the owner).
   */
  /*
   * See Note [B3 Gc Memory Inline Budget]: cold memchr refusal builders.
   * The owner-dispatch entry and the shared span guard delegate here, so
   * the hot scan entry carries zero invokedynamic string concatenation
   * and stays under the C2 325-byte inline budget. Messages are
   * byte-identical to the pre-B3 inline throws.
   */
  private static IllegalStateException coldMemchrNegative(long baseOffset, long len) {
    return new IllegalStateException(
        "REFUSED: memchrOffset with negative base " + baseOffset + " or length " + len);
  }

  private static IllegalStateException coldMemchrOwner(Object owner) {
    return new IllegalStateException(
        "REFUSED: memchrOffset over unsupported owner " + owner.getClass().getName());
  }

  private static IllegalStateException coldMemchrRange(long baseOffset, long len, long span) {
    return new IllegalStateException(
        "REFUSED: memchrOffset range [" + baseOffset + ", " + (baseOffset + len) + ") over span "
            + span);
  }

  public static long memchrOffset(Object owner, long baseOffset, int needleByte, long len) {
    if (baseOffset < 0L || len < 0L) {
      throw coldMemchrNegative(baseOffset, len);
    }
    // W306: the documented null-owner refusal precedes the len==0
    // shortcut, so an empty scan over no owner fails closed instead of
    // answering -1 as if a valid empty span had been scanned.
    if (owner == null) {
      throw new IllegalStateException("REFUSED: memchrOffset with null owner");
    }
    if (len == 0L) {
      return -1L;
    }
    int needle = needleByte & 0xFF;
    if (owner instanceof ByteArray ba) {
      long span = ba.length();
      rangeCheck(baseOffset, len, span);
      return memchrByteArray(ba, baseOffset, needle, len);
    }
    if (owner instanceof NativeSegment ns) {
      if (ns.isClosed()) {
        throw new IllegalStateException("REFUSED: memchrOffset over a closed segment");
      }
      long span = ns.byteSize();
      rangeCheck(baseOffset, len, span);
      try {
        return memchrSegment(ns.segment(), baseOffset, needle, len);
      } finally {
        java.lang.ref.Reference.reachabilityFence(ns);
      }
    }
    if (owner instanceof Addr a) {
      return memchrAddr(a, baseOffset, needle, len);
    }
    if (owner instanceof byte[] bytes) {
      rangeCheck(baseOffset, len, bytes.length);
      java.lang.foreign.MemorySegment view = java.lang.foreign.MemorySegment.ofArray(bytes);
      try {
        return memchrSegment(view, baseOffset, needle, len);
      } finally {
        java.lang.ref.Reference.reachabilityFence(bytes);
      }
    }
    throw coldMemchrOwner(owner);
  }

  private static void rangeCheck(long baseOffset, long len, long span) {
    if (baseOffset > span || len > span - baseOffset) {
      throw coldMemchrRange(baseOffset, len, span);
    }
  }

  /*
   * See Note [B3 Gc Memory Inline Budget]: cold literal/raw-address arms of
   * the Addr-dispatch scan, outlined so the hot NATIVE arm (the only one on
   * the native-copy path) stays under the C2 325-byte inline budget.
   * Refusal order, span checks, and diagnostics are unchanged.
   */
  private static long memchrStatic(Addr a, long baseOffset, int needle, long len) {
    if (!(a.owner instanceof byte[] bytes)) {
      throw new IllegalStateException("REFUSED: memchrOffset STATIC Addr without bytes");
    }
    if (a.token < 0L || a.token > bytes.length) {
      throw new IllegalStateException("REFUSED: memchrOffset token outside its literal");
    }
    long span = bytes.length - a.token;
    rangeCheck(baseOffset, len, span);
    java.lang.foreign.MemorySegment view = java.lang.foreign.MemorySegment.ofArray(bytes);
    try {
      return memchrSegment(view, a.token + baseOffset, needle, len);
    } finally {
      java.lang.ref.Reference.reachabilityFence(bytes);
    }
  }

  private static long memchrPure(Addr a, long baseOffset, int needle, long len) {
    refuseInertAddr(a, "memchrOffset");
    if (a.token < 0L) {
      throw new IllegalStateException("REFUSED: memchrOffset over a negative raw address");
    }
    // Raw-address span is unbounded: only overflow fails closed.
    if (len > Long.MAX_VALUE - a.token - baseOffset) {
      throw new IllegalStateException("REFUSED: memchrOffset range overflows the address");
    }
    java.lang.foreign.MemorySegment view =
        java.lang.foreign.MemorySegment.ofAddress(a.token + baseOffset).reinterpret(len);
    return memchrSegment(view, 0L, needle, len);
  }

  /** W16-1: {@code memchr} over an {@link Addr}'s owner span. */
  private static long memchrAddr(Addr a, long baseOffset, int needle, long len) {
    return switch (a.profile()) {
      case NATIVE -> {
        if (!(a.owner instanceof NativeSegment ns)) {
          throw new IllegalStateException("REFUSED: memchrOffset NATIVE Addr without a segment");
        }
        if (ns.isClosed()) {
          throw new IllegalStateException("REFUSED: memchrOffset over a closed segment");
        }
        if (a.token < 0L || a.token > ns.byteSize()) {
          throw new IllegalStateException("REFUSED: memchrOffset token outside its segment");
        }
        long span = ns.byteSize() - a.token;
        rangeCheck(baseOffset, len, span);
        try {
          yield memchrSegment(ns.segment(), a.token + baseOffset, needle, len);
        } finally {
          java.lang.ref.Reference.reachabilityFence(ns);
        }
      }
      case STATIC -> memchrStatic(a, baseOffset, needle, len);
      case PURE -> memchrPure(a, baseOffset, needle, len);
      default ->
        throw new IllegalStateException(
            "REFUSED: memchrOffset over a MANAGED Addr (no machine bytes)");
    };
  }

  /** W16-1: {@code memchr} over a {@link ByteArray}'s logical bytes. */
  private static long memchrByteArray(ByteArray ba, long base, int needle, long len) {
    long repeated = (needle & 0xFFL) * 0x0101010101010101L;
    long end = base + len;
    long off = base;
    while (off + 8L <= end) {
      long w = ba.readInt64((int) off);
      long hit = swarHit(w, repeated);
      if (hit != 0L) {
        return (off - base) + (Long.numberOfTrailingZeros(hit) >>> 3);
      }
      off += 8L;
    }
    while (off < end) {
      if ((ba.readInt8((int) off) & 0xFF) == needle) {
        return off - base;
      }
      off++;
    }
    return -1L;
  }

  /** W16-1: {@code memchr} over a memory segment at absolute {@code start}. */
  private static long memchrSegment(
      java.lang.foreign.MemorySegment view, long start, int needle, long len) {
    long repeated = (needle & 0xFFL) * 0x0101010101010101L;
    long end = start + len;
    long off = start;
    while (off + 8L <= end) {
      long w = view.get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, off);
      long hit = swarHit(w, repeated);
      if (hit != 0L) {
        return (off - start) + (Long.numberOfTrailingZeros(hit) >>> 3);
      }
      off += 8L;
    }
    while (off < end) {
      if ((view.get(java.lang.foreign.ValueLayout.JAVA_BYTE, off) & 0xFF) == needle) {
        return off - start;
      }
      off++;
    }
    return -1L;
  }

  /**
   * W16-1: word-SWAR zero-byte detection on {@code w ^ repeated}: the
   * classic {@code (x - 0x01..01) & ~x & 0x80..80} mask with one bit per
   * matching lane, or zero when the needle is absent from the word.
   */
  private static long swarHit(long w, long repeated) {
    long x = w ^ repeated;
    return (x - 0x0101010101010101L) & ~x & 0x8080808080808080L;
  }

  /**
   * WT-8-5: whether {@code symbol} names the static symbol {@code plan} was
   * resolved for. The reference comparison hits for interned {@code ldc}
   * string constants from generated bytecode; the {@code equals} leg covers
   * dynamically built but content-equal strings. Any other symbol (including
   * {@code null} against a non-null bound symbol) takes the conservative
   * per-call fallback in the invoke paths.
   */
  private static boolean isPlanBoundSymbol(DowncallPlan plan, String symbol) {
    String bound = plan.boundSymbol();
    return symbol == bound || (symbol != null && symbol.equals(bound));
  }

  /** WT-8-5: the static symbol a plan was resolved for, or {@code null}. */
  static String planBoundSymbol(Object planObj) {
    return planObj instanceof DowncallPlan p ? p.boundSymbol() : null;
  }

  /** WT-8-5: the plan-time normalized symbol, or {@code null}. */
  static String planCleanSymbol(Object planObj) {
    return planObj instanceof DowncallPlan p ? p.cleanSymbol() : null;
  }

  /** WT-8-5: the plan-time fd-ordering bit ({@code false} for a non-plan). */
  static boolean planFdOrdering(Object planObj) {
    return planObj instanceof DowncallPlan p && p.fdOrdering();
  }

  private static final java.util.concurrent.ConcurrentHashMap<DowncallKey, DowncallPlan> DOWNCALL_PLANS =
      new java.util.concurrent.ConcurrentHashMap<>();

  /**
   * F4: the OS thread's {@code errno} captured in native code immediately
   * after the target C function returns, before the return trip to the
   * JVM. Reading {@code errno} through a second downcall after {@code
   * invokeWithArguments} returns crosses the JVM boundary again, so JVM
   * activity between the two transitions could clobber the cell before
   * it is read. Every downcall handle below is created with {@code
   * CAPTURE_ERRNO}, which prepends the capture-state segment to the
   * handle's parameter list (bound handles: segment first; the dynamic
   * path below binds its target address at creation, so it is a bound
   * handle too). The segment is thread-confined and used only for the
   * synchronous duration of one downcall.
   */
  private static final java.lang.foreign.Linker.Option CAPTURE_ERRNO =
      java.lang.foreign.Linker.Option.captureCallState("errno");
  private static final java.lang.foreign.StructLayout CAPTURE_STATE_LAYOUT =
      java.lang.foreign.Linker.Option.captureStateLayout();
  private static final java.lang.invoke.VarHandle CAPTURED_ERRNO_HANDLE =
      CAPTURE_STATE_LAYOUT.varHandle(
          java.lang.foreign.MemoryLayout.PathElement.groupElement("errno"));
  private static final ThreadLocal<java.lang.foreign.MemorySegment> CAPTURE_STATE_SEGMENT =
      ThreadLocal.withInitial(
          () -> java.lang.foreign.Arena.ofAuto().allocate(CAPTURE_STATE_LAYOUT));

  /**
   * Wave 10-5: single per-carrier FFI context for platform threads (RTS
   * capability carriers run on platform threads, never virtual ones). On
   * POSIX the OS thread's {@code errno} address is fixed for the thread
   * lifetime, so one {@link ThreadLocal#get} per downcall yields both the
   * {@code captureCallState} segment and the memoized native {@code errno}
   * cell. Publishing/restoring native {@code errno} is then one memory
   * store each with zero FFM downcalls; the target call is the only native
   * transition left.
   *
   * <p>Virtual threads never cache the cell here: a virtual thread can
   * unmount/remount across different OS carriers, so a cached cell would
   * alias a carrier the thread no longer runs on. Virtual threads still
   * reuse the cached capture segment (thread-confined plain memory) but
   * resolve/publish native {@code errno} through {@link #setNativeErrno}.
   */
  private static final class CarrierFfiState {
    /** Thread-confined capture segment (the F4 errno-capture parameter). */
    final java.lang.foreign.MemorySegment captureState;
    /**
     * W29N: the carrier's pooled-upcall slot, unified here from the retired
     * {@code UPCALL_POOL} ThreadLocal. The state is already thread-confined
     * per carrier thread and reached through the 64-stripe {@code
     * FFI_STRIPES} cache, so upcall entry skips one {@code ThreadLocalMap}
     * probe per callback.
     */
    final PooledUpcall upcallPool = new PooledUpcall();
    /**
     * The OS thread's native {@code errno} cell reinterpreted to 4 bytes,
     * or {@code null} when resolution failed (falls back to {@link
     * #setNativeErrno}). Written once per platform thread; only the owning
     * thread touches it, so no synchronization is needed.
     */
    java.lang.foreign.MemorySegment nativeErrnoCell;
    /** Whether {@link #nativeErrnoCell} resolution was attempted. */
    boolean errnoCellResolved;
    /**
     * Memoized {@link DeviceErrno} pin for this carrier (see the downcall
     * errno session note on {@link MallocOps#errnoPinFor}). Written once on
     * the first non-leaf downcall from a platform thread; virtual threads
     * never populate it. Thread-confined: only the owning carrier reads or
     * writes it.
     */
    Object errnoPin;

    CarrierFfiState(java.lang.foreign.MemorySegment captureState) {
      this.captureState = captureState;
    }
  }

  private static final ThreadLocal<CarrierFfiState> CARRIER_FFI_STATE =
      ThreadLocal.withInitial(
          () ->
              new CarrierFfiState(
                  java.lang.foreign.Arena.ofAuto().allocate(CAPTURE_STATE_LAYOUT)));

  /**
   * W16-1: small direct-mapped thread stripe cache in front of {@link
   * #CARRIER_FFI_STATE}. The stripe entry is an immutable {@code (thread,
   * state)} pair matched by reference ({@code entry.thread == current}),
   * so a hit skips {@code ThreadLocal} hash probing (single-digit
   * nanoseconds). Entries are replaced wholesale on miss, which keeps the
   * publication safe under races (a stale slot only costs one {@code
   * ThreadLocal} hit). At most 64 entries are retained; a dead thread held
   * by a slot is bounded by the table size and carriers are process-lifetime
   * platform threads.
   */
  private static final int FFI_STRIPE_MASK = 63;

  private static final class CarrierStripe {
    final Thread thread;
    final CarrierFfiState state;

    CarrierStripe(Thread thread, CarrierFfiState state) {
      this.thread = thread;
      this.state = state;
    }
  }

  private static final CarrierStripe[] FFI_STRIPES = new CarrierStripe[64];

  /** W16-1: carrier FFI state with the stripe cache in front. */
  static CarrierFfiState fastCarrierState() {
    return fastCarrierState(Thread.currentThread());
  }

  /**
   * {@link #fastCarrierState()} for an already-fetched carrier thread.
   * Call only with {@code Thread.currentThread()}: the {@code
   * CARRIER_FFI_STATE} fallback resolves the calling thread's state, so a
   * foreign thread argument would publish a mismatched stripe entry.
   */
  static CarrierFfiState fastCarrierState(Thread carrier) {
    int idx = (System.identityHashCode(carrier) >>> 4) & FFI_STRIPE_MASK;
    CarrierStripe s = FFI_STRIPES[idx];
    if (s != null && s.thread == carrier) {
      return s.state;
    }
    CarrierFfiState st = CARRIER_FFI_STATE.get();
    FFI_STRIPES[idx] = new CarrierStripe(carrier, st);
    return st;
  }

  /**
   * Open the calling carrier's {@link DeviceErrno} pin for one synchronous
   * downcall session (see Note [Downcall errno session] below): the
   * memoized pin on platform carriers, a fresh probe on virtual threads
   * (or until the first memoization). Never returns null.
   *
   * <p>Note [Downcall errno session]
   *
   * <p>Every non-leaf downcall leg below opens the same errno session: the
   * thread-confined capture segment, the calling carrier's {@link
   * DeviceErrno} pin, the pre-call published errno, and the memoized
   * native errno cell. The legacy shape fetched the current thread three
   * times per call (one per stripe probe plus the virtual-thread guard)
   * and re-probed the {@link DeviceErrno} stripe table on every call even
   * though the cell object is per-carrier stable. The fused open fetches
   * the thread once: the {@link #fastCarrierState} probe and the
   * virtual-thread guard reuse that same reference, and the {@link
   * DeviceErrno} pin is memoized in the thread-confined {@link
   * CarrierFfiState} on platform carriers.
   *
   * <p>Memoization is sound because the {@link DeviceErrno} cell object is
   * per-carrier stable (a {@code ThreadLocal} that is never removed or
   * replaced; the stripe table only caches it), while the bound fiber is
   * re-read from the pinned cell on every access ({@link
   * DeviceErrno#pinnedGet}, {@link DeviceErrno#pinnedSet}, {@link
   * DeviceErrno#pinnedGetBound}), exactly as a fresh probe would observe.
   * Virtual threads never memoize: a virtual thread can unmount and
   * remount on a different OS carrier, so a cached pin would alias a
   * carrier the thread no longer runs on (the same reason the native
   * errno cell stays unmemoized there); they probe fresh every call,
   * exactly as before. The session spans one synchronous native
   * transition on the pinning carrier, where the bound fiber cannot change
   * (see Note [Single-probe carrier session] in {@link DeviceErrno}).
   */
  private static Object errnoPinFor(Thread carrier, CarrierFfiState ffi) {
    if (carrier.isVirtual()) {
      return DeviceErrno.pinCarrierCell();
    }
    Object pin = ffi.errnoPin;
    if (pin == null) {
      pin = DeviceErrno.pinCarrierCell();
      ffi.errnoPin = pin;
    }
    return pin;
  }

  /**
   * Test seam: whether the calling carrier has memoized its {@link
   * DeviceErrno} pin (see the downcall errno session note on {@link
   * #errnoPinFor}). Answers false on virtual threads (which never
   * memoize) and before the first non-leaf downcall on a fresh platform
   * carrier.
   */
  static boolean hasMemoizedErrnoPinForTest() {
    Thread carrier = Thread.currentThread();
    if (carrier.isVirtual()) {
      return false;
    }
    return fastCarrierState(carrier).errnoPin != null;
  }

  /**
   * This platform thread's native {@code errno} cell, resolved once via
   * {@code __error()}/{@code __errno_location()} and memoized in {@code
   * st}; {@code null} when unavailable (the caller falls back to {@link
   * #setNativeErrno}). Never call on a virtual thread.
   */
  private static java.lang.foreign.MemorySegment carrierErrnoCell(CarrierFfiState st) {
    java.lang.foreign.MemorySegment cell = st.nativeErrnoCell;
    if (cell != null) {
      return cell;
    }
    if (st.errnoCellResolved) {
      return null;
    }
    st.errnoCellResolved = true;
    try {
      java.lang.invoke.MethodHandle mh = ERRNO_LOCATION_HANDLE;
      if (mh == null) {
        return null;
      }
      java.lang.foreign.MemorySegment raw =
          (java.lang.foreign.MemorySegment) mh.invokeExact();
      if (raw == null || raw.address() == 0L) {
        return null;
      }
      cell = raw.reinterpret(java.lang.foreign.ValueLayout.JAVA_INT.byteSize());
      st.nativeErrnoCell = cell;
      return cell;
    } catch (Throwable ignored) {
      return null;
    }
  }

  private static final java.util.concurrent.ConcurrentHashMap<String, Object> FOREIGN_EXPORTS =
      new java.util.concurrent.ConcurrentHashMap<>();

  private record AdjustorEntry(
      Object hptr,
      String typeDesc,
      java.lang.foreign.Arena arena,
      Addr stubAddr,
      long registrationId) {}

  private static final java.util.concurrent.ConcurrentHashMap<Long, AdjustorEntry> ADJUSTOR_MAP =
      new java.util.concurrent.ConcurrentHashMap<>();

  /**
   * Static-pointer table ({@code hs_spt_lookup} / {@code hs_spt_key_count} /
   * {@code hs_spt_keys}). Keyed by the 16-byte fingerprint ({@code w0}, {@code
   * w1}) carried in the first two word fields of a {@code
   * GHC.Internal.StaticPtr.StaticPtr} closure. Populated from {@link
   * Con#noteConstructed} via {@link #registerStaticPtr}; first registration
   * wins. Lookups return a {@link HeapAddrOps#fromValue} identity address so
   * {@code addrToAny#} inverts back to the registered closure.
   */
  private record SptKey(long w0, long w1) {}

  private static final java.util.concurrent.ConcurrentHashMap<SptKey, Con> STATIC_PTR_TABLE =
      new java.util.concurrent.ConcurrentHashMap<>();

  /** Shared arena for {@code hs_spt_keys} 16-byte key buffers (process lifetime). */
  private static final java.lang.foreign.Arena SPT_ARENA =
      java.lang.foreign.Arena.ofShared();

  /*
   * Note [SPT key images]
   * ~~~~~~~~~~~~~~~~~~~~~
   * Upstream (rts/StaticPtrTable.c) hands out pointers to the table's own
   * per-key storage from hs_spt_keys: no allocation per call, and the same
   * key keeps the same address across calls for the table's lifetime. The
   * per-call allocate-16-bytes shape this replaced leaked 16 bytes per key
   * per enumeration into the process-lifetime arena and moved every key's
   * address on every call. SPT_KEY_IMAGES instead mints each fingerprint's
   * 16-byte native-order (w0, w1) image once (8-aligned, arena lifetime)
   * and hs_spt_keys publishes those stable addresses; concurrent
   * registrations stay linearizable through the two maps' atomics, and a
   * lost computeIfAbsent race wastes at most one 16-byte orphan, never a
   * visible address.
   */

  /** Stable per-key native image for {@code hs_spt_keys} (See Note [SPT key images]). */
  private static final java.util.concurrent.ConcurrentHashMap<
          SptKey, java.lang.foreign.MemorySegment>
      SPT_KEY_IMAGES = new java.util.concurrent.ConcurrentHashMap<>();

  /** Stable 16-byte native image of a fingerprint (See Note [SPT key images]). */
  private static java.lang.foreign.MemorySegment sptKeyImage(SptKey key) {
    return SPT_KEY_IMAGES.computeIfAbsent(
        key,
        k -> {
          java.lang.foreign.MemorySegment seg = SPT_ARENA.allocate(16, 8);
          seg.set(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 0, k.w0());
          seg.set(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 8, k.w1());
          return seg;
        });
  }

  /**
   * Register a static-pointer closure under its fingerprint. Idempotent:
   * the first registration wins, matching RTS link order.
   */
  public static void registerStaticPtr(long w0, long w1, Con con) {
    if (con == null) {
      return;
    }
    STATIC_PTR_TABLE.putIfAbsent(new SptKey(w0, w1), con);
  }

  /** Registered StaticPtr closure for a fingerprint, or null (See {@link StaticPtrOps}). */
  static Con lookupRegisteredStaticPtr(long w0, long w1) {
    return STATIC_PTR_TABLE.get(new SptKey(w0, w1));
  }

  /** Snapshot of the live Con table's fingerprints (See {@link StaticPtrOps}). */
  static java.util.List<long[]> registeredStaticPtrKeys() {
    java.util.List<long[]> keys = new java.util.ArrayList<>(STATIC_PTR_TABLE.size());
    for (SptKey key : STATIC_PTR_TABLE.keySet()) {
      keys.add(new long[] {key.w0(), key.w1()});
    }
    return keys;
  }

  /** Stable 16-byte native image of a fingerprint (See {@link StaticPtrOps}, Note [SPT key images]). */
  static java.lang.foreign.MemorySegment staticPtrKeyImage(long w0, long w1) {
    return sptKeyImage(new SptKey(w0, w1));
  }

  private static long toLong(Object raw) {
    return ((Number) raw).longValue();
  }

  private static final Info BOXED_WORD_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Types.I#(d)",
          1,
          new byte[] {Abi.REP_WORD},
          new String[] {"int"});

  // Exact prim-constructor boxes for the adj256 int64/word64 lanes
  // (pinned identities: GHC.Internal.Int.I64# and GHC.Internal.Word.W64#
  // in unit ghc-internal, namespace d — the same spelling BOXED_WORD_INFO
  // uses for I#). Lane reps follow the pinned production mapping in
  // Linker.repCode (int64 -> REP_INT, word64 -> REP_WORD): a real
  // compiled callback's I64# descriptor carries REP_INT, so the ingress
  // box and the settlement discriminant below must pin REP_INT for the
  // signed lane — never widened to accept REP_WORD. The legacy erased
  // int lane (BOXED_WORD_INFO, REP_WORD) is unchanged.
  private static final Info BOXED_INT64_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Int.I64#(d)",
          1,
          new byte[] {Abi.REP_INT},
          new String[] {"int64"});

  private static final Info BOXED_WORD64_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Word.W64#(d)",
          1,
          new byte[] {Abi.REP_WORD},
          new String[] {"word64"});

  private static final Info BOXED_PTR_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Ptr.Ptr(d)",
          1,
          new byte[] {Abi.REP_REF},
          new String[] {"addr"});

  private static final ThreadLocal<Scheduler> UPCALL_SCHEDULER =
      ThreadLocal.withInitial(
          () -> {
            Scheduler s = new Scheduler(2);
            try {
              StartupEvents.attach(s);
            } catch (java.io.IOException ignored) {
            }
            return s;
          });

  private static final ThreadLocal<Boolean> IN_C_FINALIZER =
      ThreadLocal.withInitial(() -> Boolean.FALSE);

  /**
   * W29M: fast static guard for the {@link #IN_C_FINALIZER} ThreadLocal
   * probe on the upcall hot path. Nonzero only while a C finalizer is in
   * flight on some carrier (incremented around the single set/clear site
   * below); steady-state callbacks observe zero with one volatile read and
   * skip the ThreadLocal lookup entirely.
   */
  private static final java.util.concurrent.atomic.AtomicInteger C_FINALIZER_DEPTH =
      new java.util.concurrent.atomic.AtomicInteger();

  private static final java.lang.invoke.MethodHandle MH_HANDLE_UPCALL = initHandleUpcall();

  private static java.lang.invoke.MethodHandle initHandleUpcall() {
    try {
      return java.lang.invoke.MethodHandles.lookup()
          .findStatic(
              MallocOps.class,
              "handleUpcall",
              java.lang.invoke.MethodType.methodType(
                  Object.class, Object.class, boolean.class, String.class, Object[].class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** W29K: specialized unboxed 1-arg {@code int -> int} FFM upcall target. */
  private static final java.lang.invoke.MethodHandle MH_HANDLE_UPCALL_INT1 =
      initHandleUpcallInt1();

  private static java.lang.invoke.MethodHandle initHandleUpcallInt1() {
    try {
      return java.lang.invoke.MethodHandles.lookup()
          .findStatic(
              MallocOps.class,
              "handleUpcallInt1",
              java.lang.invoke.MethodType.methodType(
                  int.class, Object.class, boolean.class, boolean.class, int.class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** W29K: specialized unboxed 1-arg {@code long -> long} FFM upcall target. */
  private static final java.lang.invoke.MethodHandle MH_HANDLE_UPCALL_LONG1 =
      initHandleUpcallLong1();

  private static java.lang.invoke.MethodHandle initHandleUpcallLong1() {
    try {
      return java.lang.invoke.MethodHandles.lookup()
          .findStatic(
              MallocOps.class,
              "handleUpcallLong1",
              java.lang.invoke.MethodType.methodType(
                  long.class, Object.class, boolean.class, long.class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** W29K: specialized unboxed 2-arg {@code (int, int) -> int} FFM upcall target. */
  private static final java.lang.invoke.MethodHandle MH_HANDLE_UPCALL_INT2 =
      initHandleUpcallInt2();

  private static java.lang.invoke.MethodHandle initHandleUpcallInt2() {
    try {
      return java.lang.invoke.MethodHandles.lookup()
          .findStatic(
              MallocOps.class,
              "handleUpcallInt2",
              java.lang.invoke.MethodType.methodType(
                  int.class,
                  Object.class,
                  boolean.class,
                  boolean.class,
                  boolean.class,
                  int.class,
                  int.class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** W29K: specialized unboxed 2-arg {@code (long, long) -> long} FFM upcall target. */
  private static final java.lang.invoke.MethodHandle MH_HANDLE_UPCALL_LONG2 =
      initHandleUpcallLong2();

  private static java.lang.invoke.MethodHandle initHandleUpcallLong2() {
    try {
      return java.lang.invoke.MethodHandles.lookup()
          .findStatic(
              MallocOps.class,
              "handleUpcallLong2",
              java.lang.invoke.MethodType.methodType(
                  long.class, Object.class, boolean.class, long.class, long.class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** W29K: specialized unboxed 1-arg {@code int -> void} FFM upcall target. */
  private static final java.lang.invoke.MethodHandle MH_HANDLE_UPCALL_VOID_INT1 =
      initHandleUpcallVoidInt1();

  private static java.lang.invoke.MethodHandle initHandleUpcallVoidInt1() {
    try {
      return java.lang.invoke.MethodHandles.lookup()
          .findStatic(
              MallocOps.class,
              "handleUpcallVoidInt1",
              java.lang.invoke.MethodType.methodType(
                  void.class, Object.class, boolean.class, boolean.class, int.class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** W29K: specialized unboxed 1-arg {@code long -> void} FFM upcall target. */
  private static final java.lang.invoke.MethodHandle MH_HANDLE_UPCALL_VOID_LONG1 =
      initHandleUpcallVoidLong1();

  private static java.lang.invoke.MethodHandle initHandleUpcallVoidLong1() {
    try {
      return java.lang.invoke.MethodHandles.lookup()
          .findStatic(
              MallocOps.class,
              "handleUpcallVoidLong1",
              java.lang.invoke.MethodType.methodType(
                  void.class, Object.class, boolean.class, long.class));
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /**
   * P2: thread-safe demand-materialization hook registered by {@code Linker}
   * when lazy shards defer cold auxiliaries (including {@code foreign
   * export}s). A {@code foreign export} lookup that misses while deferred
   * shards exist invokes the hook and retries once, so an export-only cold
   * module demand-materializes without an explicit
   * {@code materializeAuxiliary()} call. Held weakly by callers (see
   * {@code Linker}); clearing is idempotent.
   */
  private static volatile java.util.concurrent.Callable<Boolean> demandMaterializer;

  public static void setDemandMaterializer(java.util.concurrent.Callable<Boolean> hook) {
    demandMaterializer = hook;
  }

  public static void clearDemandMaterializer() {
    demandMaterializer = null;
  }

  /**
   * W15-FIX2 P1/P2: reentrancy guard for the demand-materialization hook. The
   * hook runs {@code Linker} materialization on the calling thread, which
   * publishes via {@link #registerForeignExport} back into this class; a
   * nested hook invocation on the same thread must not re-enter
   * materialization (the outer wave already holds the CAF link stage).
   */
  private static final ThreadLocal<Boolean> IN_DEMAND_HOOK =
      ThreadLocal.withInitial(() -> Boolean.FALSE);

  /**
   * W15-FIX2 P1: run the foreign-export demand hook fail-closed. Any hook
   * failure (including a {@code Linker.Refused} wrapped as {@code
   * IllegalStateException("REFUSED: ...")}) propagates loudly to the caller;
   * nothing is swallowed, nothing executes on a failed batch. Reentrant calls
   * on the same thread (publish path) are a no-op. Absent hook is a no-op.
   */
  private static void runDemandMaterializer() {
    if (Boolean.TRUE.equals(IN_DEMAND_HOOK.get())) {
      return;
    }
    java.util.concurrent.Callable<Boolean> hook = demandMaterializer;
    if (hook == null) {
      return;
    }
    IN_DEMAND_HOOK.set(Boolean.TRUE);
    try {
      hook.call();
    } catch (RuntimeException e) {
      throw e;
    } catch (Error e) {
      throw e;
    } catch (Exception e) {
      throw new IllegalStateException("REFUSED: " + e.getMessage(), e);
    } finally {
      IN_DEMAND_HOOK.set(Boolean.FALSE);
    }
  }

  /** W15-FIX2 P1: remove staged export aliases published by a failed batch. */
  static void removeForeignExports(java.util.Collection<String> rawNames) {
    if (rawNames == null || rawNames.isEmpty()) {
      return;
    }
    for (String rawName : rawNames) {
      if (rawName == null) {
        continue;
      }
      FOREIGN_EXPORTS.remove(rawName);
      int lastZc = rawName.lastIndexOf("ZC");
      if (lastZc >= 0 && lastZc + 2 < rawName.length()) {
        String zSuffix = rawName.substring(lastZc + 2);
        FOREIGN_EXPORTS.remove(zSuffix);
        String decoded = zDecode(zSuffix);
        FOREIGN_EXPORTS.remove(decoded);
        if (decoded.indexOf('\'') >= 0) {
          FOREIGN_EXPORTS.remove(decoded.replace('\'', '_'));
        }
      }
      PUBLISHED_EXPORT_STUBS.remove(rawName);
    }
    exportStubsDirty = true;
  }

  static void clearForeignExports() {
    FOREIGN_EXPORTS.clear();
    PUBLISHED_EXPORT_STUBS.clear();
    RESOLVED_LABELS.clear();
    DOWNCALL_PLANS.clear();
    exportStubsDirty = true;
  }

  static void registerForeignExport(String rawName, Object closure) {
    if (rawName == null || closure == null) {
      return;
    }
    exportStubsDirty = true;
    FOREIGN_EXPORTS.put(rawName, closure);
    int lastZc = rawName.lastIndexOf("ZC");
    if (lastZc >= 0 && lastZc + 2 < rawName.length()) {
      String zSuffix = rawName.substring(lastZc + 2);
      FOREIGN_EXPORTS.put(zSuffix, closure);
      String decoded = zDecode(zSuffix);
      FOREIGN_EXPORTS.put(decoded, closure);
      if (decoded.indexOf('\'') >= 0) {
        FOREIGN_EXPORTS.put(decoded.replace('\'', '_'), closure);
      }
    }
    // W15-FIX3: publish-only. Link-time registration must not re-enter the
    // demand materializer (the registering linker may hold the CAF link
    // stage); cold-export demand still runs on ensureUserStubsPublished,
    // invokeForeign, and upcall lookup.
    publishUserStubs();
  }

  private static String zDecode(String s) {
    StringBuilder out = new StringBuilder(s.length());
    int n = s.length();
    int i = 0;
    while (i < n) {
      char c = s.charAt(i);
      if (c == 'z' && i + 1 < n) {
        char next = s.charAt(i + 1);
        char rep =
            switch (next) {
              case 'z' -> 'z';
              case 'a' -> '&';
              case 'b' -> '|';
              case 'c' -> '^';
              case 'd' -> '$';
              case 'e' -> '=';
              case 'g' -> '>';
              case 'h' -> '#';
              case 'i' -> '.';
              case 'l' -> '<';
              case 'm' -> '-';
              case 'n' -> '!';
              case 'p' -> '+';
              case 'q' -> '\'';
              case 'r' -> '\\';
              case 's' -> '/';
              case 't' -> '*';
              case 'u' -> '_';
              case 'v' -> '%';
              default -> 0;
            };
        if (rep != 0) {
          out.append(rep);
          i += 2;
          continue;
        }
      } else if (c == 'Z' && i + 1 < n) {
        char next = s.charAt(i + 1);
        char rep =
            switch (next) {
              case 'Z' -> 'Z';
              case 'L' -> '(';
              case 'R' -> ')';
              case 'M' -> '[';
              case 'N' -> ']';
              case 'C' -> ':';
              default -> 0;
            };
        if (rep != 0) {
          out.append(rep);
          i += 2;
          continue;
        }
      }
      out.append(c);
      i++;
    }
    return out.toString();
  }

  private static Object lookupForeignExport(String cleanSym) {
    Object hit = FOREIGN_EXPORTS.get(cleanSym);
    if (hit != null) {
      return hit;
    }
    // W15-FIX2 P1/P2: demand-materialize deferred cold shards (including
    // foreign-export owners) and retry once. Fail-closed: any hook failure
    // propagates loudly (a bad cold-shard manifest refuses instead of
    // executing a stale export or missing cleanly). Idempotent and
    // thread-safe: the hook calls Linker.materializeDeferredForeignExports
    // (synchronized, no-op when nothing export-related is deferred).
    runDemandMaterializer();
    return FOREIGN_EXPORTS.get(cleanSym);
  }

  public static int checkPostCall(Fiber f) {
    if (f != null) {
      if (f.raised != null) {
        return Abi.RAISE;
      }
      if (f.scheduler != null && f.scheduler.exitRequest != null) {
        return Abi.EXIT_REQUEST;
      }
    }
    return 0;
  }

  /**
   * Resolve a C function/data label ({@code foreign import ccall "&sym"}) to a
   * native {@link Addr}.
   */
  public static Addr resolveLabel(String symbol) {
    return RESOLVED_LABELS.computeIfAbsent(
        symbol,
        s -> {
          String clean = cleanSymbolName(s);
          java.util.Optional<java.lang.foreign.MemorySegment> opt = findSymbolOpt(clean);
          if (opt.isPresent()) {
            java.lang.foreign.MemorySegment seg = opt.get().reinterpret(Long.MAX_VALUE);
            return NativeSegment.borrowExternal(seg).addr(0);
          }
          if ("freeHaskellFunctionPtr".equals(clean)) {
            return freeHaskellFunctionPtrStub();
          }
          if (lookupForeignExport(clean) != null) {
            throw new IllegalStateException(
                "REFUSED: foreign label &"
                    + clean
                    + " names a Haskell foreign export without a compiled C stub ABI");
          }
          // D-131: no null shortcut for unresolved "zd" labels: a missing
          // label refuses like every other missing label.
          java.lang.foreign.MemorySegment seg = findSymbol(s).reinterpret(Long.MAX_VALUE);
          return NativeSegment.borrowExternal(seg).addr(0);
        });
  }

  private static volatile Addr cachedFreeHaskellFunctionPtrStub;

  private static Addr freeHaskellFunctionPtrStub() {
    Addr stub = cachedFreeHaskellFunctionPtrStub;
    if (stub != null) {
      return stub;
    }
    synchronized (MallocOps.class) {
      stub = cachedFreeHaskellFunctionPtrStub;
      if (stub != null) {
        return stub;
      }
      try {
        java.lang.invoke.MethodHandle mh =
            java.lang.invoke.MethodHandles.lookup()
                .findStatic(
                    MallocOps.class,
                    "freeAdjustorRawAddr",
                    java.lang.invoke.MethodType.methodType(void.class, long.class));
        java.lang.foreign.FunctionDescriptor desc =
            java.lang.foreign.FunctionDescriptor.ofVoid(
                java.lang.foreign.ValueLayout.JAVA_LONG);
        java.lang.foreign.MemorySegment seg =
            java.lang.foreign.Linker.nativeLinker()
                .upcallStub(mh, desc, java.lang.foreign.Arena.global());
        stub = NativeSegment.borrowExternal(seg.reinterpret(Long.MAX_VALUE)).addr(0);
        cachedFreeHaskellFunctionPtrStub = stub;
        return stub;
      } catch (ReflectiveOperationException e) {
        throw new IllegalStateException(e);
      }
    }
  }

  /**
   * W34AV: single-address conversion without per-call bookkeeping garbage.
   * The shared 3-arg converter allocates a fresh {@code ArrayList} plus an
   * {@code IdentityHashMap} on every call; for a lone address (the
   * C-finalizer invocation path and the single-pointer downcall legs below)
   * both are provably dead — the map can only ever hold the one entry and
   * the list is discarded on return. PURE and NATIVE carriers convert inline
   * with byte-identical results (same NULL rule, same touched mark, same
   * open-owner check via {@code segment()}, same interior
   * {@code ofAddress} view); every other carrier keeps the exact legacy
   * converter with its pin/copy/refusal behavior bit for bit.
   */
  static java.lang.foreign.MemorySegment toNativeAddress(Object arg) {
    if (arg == null) {
      return java.lang.foreign.MemorySegment.NULL;
    }
    if (arg instanceof Addr a) {
      if (a.profile() == Addr.Profile.PURE) {
        refuseInertAddr(a, "toNativeAddress");
        return a.token == 0L
            ? java.lang.foreign.MemorySegment.NULL
            : java.lang.foreign.MemorySegment.ofAddress(a.token);
      }
      if (a.owner instanceof NativeSegment ns) {
        try {
          ns.markNativeTouched();
        } catch (RuntimeException ignored) {
        }
        java.lang.foreign.MemorySegment base = ns.segment();
        return a.token == 0L
            ? base
            : java.lang.foreign.MemorySegment.ofAddress(base.address() + a.token);
      }
    }
    return toNativeAddress(
        arg, new java.util.ArrayList<>(), new java.util.IdentityHashMap<>());
  }

  /**
   * W12-2: downcall argument address with exact pin bookkeeping for the
   * {@code convertArgForRep} pointer path. The repeated-reference alias
   * lookup runs first exactly as in {@link #toNativeAddress}. A mutable
   * heap {@link ByteArray} takes its was-pinned check and its {@code pin()}
   * under its own monitor: an array already pinned (e.g. by a concurrent
   * {@code pin()} racing conversion) borrows the live view without taking
   * ownership, while an unpinned array is pinned and owned (released by the
   * {@code executePlan} finally). Closing the check-act gap this way means
   * a concurrent pin/unpin/shrink can neither leak a fresh pin (pinned at
   * check, released before our pin, never unpinned) nor steal another
   * owner's pin on release. Frozen arrays and every other carrier keep the
   * exact legacy converter below, bit for bit.
   */
  private static java.lang.foreign.MemorySegment toNativeAddressForCall(
      Object raw,
      java.util.List<Object> keepAlive,
      java.util.IdentityHashMap<Object, java.lang.foreign.MemorySegment> aliases,
      java.util.List<ByteArray> pinnedTemp) {
    java.lang.foreign.MemorySegment aliased = aliases.get(raw);
    if (aliased != null) {
      return aliased;
    }
    if (raw instanceof ByteArray ba && !ba.isFrozen()) {
      Object monitor = ba.pinMonitor();
      synchronized (monitor) {
        boolean wasPinned = ba.isPinned();
        if (wasPinned) {
          ba.markNativeTouched();
        }
        java.nio.ByteBuffer buf = ba.pin();
        java.lang.foreign.MemorySegment seg = java.lang.foreign.MemorySegment.ofBuffer(buf);
        keepAlive.add(raw);
        keepAlive.add(buf);
        keepAlive.add(seg);
        aliases.put(raw, seg);
        if (!wasPinned) {
          pinnedTemp.add(ba);
        }
        return seg;
      }
    }
    return toNativeAddress(raw, keepAlive, aliases);
  }

  /**
   * Address of a downcall argument, retaining every temporary owner in
   * {@code keepAlive} through call completion (INV-FFI-002) and
   * preserving pointer identity for repeated references in {@code
   * aliases}: the same {@code ByteArray} / {@code HsArray} / {@code
   * Addr} object passed twice (or at two {@code HsArray} indices)
   * materializes once, so C-side pointer equality observes guest
   * identity.
   *
   * <p>Retained per carrier: the auto {@code Arena} behind a copied
   * {@code STATIC} string (a {@code NativeSegment.readOnlyCString}
   * internal arena would be unreachable mid-call) or an {@code HsArray}
   * pointer table (an anonymous {@code Arena.ofAuto()} would be
   * unreachable mid-call), and the temporary {@code ByteBuffer} behind
   * a non-pinned {@code ByteArray} view. The caller holds {@code
   * keepAlive} and fences it after the downcall returns.
   */
  private static java.lang.foreign.MemorySegment toNativeAddress(
      Object arg,
      java.util.List<Object> keepAlive,
      java.util.IdentityHashMap<Object, java.lang.foreign.MemorySegment> aliases) {
    if (arg == null) {
      return java.lang.foreign.MemorySegment.NULL;
    }
    java.lang.foreign.MemorySegment aliased = aliases.get(arg);
    if (aliased != null) {
      return aliased;
    }
    if (arg instanceof Addr a) {
      if (a.profile() == Addr.Profile.PURE) {
        refuseInertAddr(a, "toNativeAddress");
        java.lang.foreign.MemorySegment seg =
            a.token == 0L
                ? java.lang.foreign.MemorySegment.NULL
                : java.lang.foreign.MemorySegment.ofAddress(a.token);
        aliases.put(arg, seg);
        return seg;
      }
      if (a.profile() == Addr.Profile.STATIC && a.owner instanceof byte[] bytes) {
        // Copy through a downcall-scoped auto arena retained in
        // keepAlive (same bytes as NativeSegment.readOnlyCString, whose
        // internal auto arena would be unreachable during the call).
        java.lang.foreign.Arena arena = java.lang.foreign.Arena.ofAuto();
        java.lang.foreign.MemorySegment mem = arena.allocate((long) bytes.length, 1L);
        if (bytes.length > 0) {
          mem.asSlice(0, bytes.length)
              .copyFrom(java.lang.foreign.MemorySegment.ofArray(bytes));
        }
        java.lang.foreign.MemorySegment seg = mem.asReadOnly().asSlice(a.token);
        keepAlive.add(arg);
        keepAlive.add(arena);
        keepAlive.add(mem);
        keepAlive.add(seg);
        aliases.put(arg, seg);
        return seg;
      }
      if (a.owner instanceof NativeSegment ns) {
        // D-109/D-137: C may write through this owner during the downcall.
        try {
          ns.markNativeTouched();
        } catch (RuntimeException ignored) {
        }
        java.lang.foreign.MemorySegment base = ns.segment();
        java.lang.foreign.MemorySegment seg =
            a.token == 0L
                ? base
                : java.lang.foreign.MemorySegment.ofAddress(base.address() + a.token);
        keepAlive.add(arg);
        aliases.put(arg, seg);
        return seg;
      }
      throw new IllegalStateException("REFUSED: unsupported Addr carrier for FFI");
    }
    if (arg instanceof ByteArray ba) {
      // D-125: C may write through the pinned view's canonical owner during
      // the downcall (D-109/D-137), exactly as for an Addr argument above.
      // The owner is created lazily by the contents path, so a fresh pinned
      // array has none yet: the sticky mark propagates when the contents
      // path lazily creates it.
      if (ba.isPinned()) {
        ba.markNativeTouched();
      }
      java.nio.ByteBuffer buf = ba.pin();
      java.lang.foreign.MemorySegment seg = java.lang.foreign.MemorySegment.ofBuffer(buf);
      keepAlive.add(arg);
      keepAlive.add(buf);
      keepAlive.add(seg);
      aliases.put(arg, seg);
      return seg;
    }
    // D-053: an Array# has no single pinned address, so its slots are
    // materialized only when every element denotes real native memory:
    // ByteArray payloads (stable pin: the same array pins to the same
    // address, so C-side pointer equality observes object identity, and
    // payload reads/writes propagate), nested arrays (recurse), Addr
    // (recurse). Lifted closures (functions, PAPs, constructors) have no
    // machine word -- HeapAddrOps MANAGED identity is deliberately
    // wordless -- so those still refuse instead of fabricating words from
    // identityHashCode (unsound: not the elements, collides, writes lost).
    if (arg instanceof HsArray arr) {
      return arrayAddressTable(arr, keepAlive, aliases);
    }
    // A StablePtr# downcall argument (e.g. hs_try_putmvar's HsStablePtr)
    // crosses as its stable id word: the C side treats it as an opaque
    // pointer value, and the RTS resolves it back through StableTable.
    if (arg instanceof StableTable.StablePtr sp) {
      java.lang.foreign.MemorySegment seg = java.lang.foreign.MemorySegment.ofAddress(sp.id);
      aliases.put(arg, seg);
      return seg;
    }
    throw new IllegalStateException("REFUSED: unsupported pointer argument for FFI: " + arg);
  }

  /**
   * Materialize an {@code HsArray} as a native word array for an
   * {@code unsafe} FFI downcall (UnliftedFFITypes array arguments).
   *
   * <p>Every slot must denote real native memory; a lifted element
   * refuses loudly. The table lives in the given auto arena (retained in
   * {@code keepAlive} for the synchronous call; an anonymous arena would
   * be unreachable mid-call); payload addresses come from stable pins.
   * Repeated elements share one materialization through {@code aliases}.
   */
  private static java.lang.foreign.MemorySegment arrayAddressTable(HsArray arr) {
    return arrayAddressTable(
        arr, new java.util.ArrayList<>(), new java.util.IdentityHashMap<>());
  }

  private static java.lang.foreign.MemorySegment arrayAddressTable(
      HsArray arr,
      java.util.List<Object> keepAlive,
      java.util.IdentityHashMap<Object, java.lang.foreign.MemorySegment> aliases) {
    int n = arr.length();
    java.lang.foreign.Arena arena = java.lang.foreign.Arena.ofAuto();
    java.lang.foreign.MemorySegment seg =
        arena.allocate(Math.max(8L, (long) n * 8L), 8L);
    keepAlive.add(arr);
    keepAlive.add(arena);
    keepAlive.add(seg);
    aliases.put(arr, seg);
    for (int i = 0; i < n; i++) {
      Object elem = arr.read(i);
      long word;
      if (elem == null) {
        word = 0L;
      } else if (elem instanceof ByteArray || elem instanceof HsArray || elem instanceof Addr) {
        word = toNativeAddress(elem, keepAlive, aliases).address();
      } else {
        throw new IllegalStateException(
            "REFUSED: Array# element has no pinned FFI address: " + elem);
      }
      seg.set(java.lang.foreign.ValueLayout.JAVA_LONG, (long) i * 8L, word);
    }
    return seg;
  }

  private static String readCStringArg(Object arg) {
    // Fail closed (w271-s3c): an out-of-span STATIC/NATIVE token or a
    // non-Addr carrier used to surface as a raw StringIndexOutOfBounds /
    // silent "" (which createAdjustorStub then defaulted to a void stub).
    // Every legit caller (debugBelch2, adjustor type strings) passes a
    // span-valid Addr; anything else is REFUSED loudly.
    if (!(arg instanceof Addr a)) {
      throw new IllegalStateException(
          "REFUSED: CString arg is not an Addr: "
              + (arg == null ? "null" : arg.getClass().getName()));
    }
    refuseInertAddr(a, "readCStringArg");
    if (a.profile() == Addr.Profile.STATIC && a.owner instanceof byte[] bytes) {
      long token = a.token;
      if (token < 0L || token > bytes.length) {
        throw new IllegalStateException(
            "REFUSED: CString STATIC offset out of span: " + token);
      }
      int start = (int) token;
      int end = start;
      while (end < bytes.length && bytes[end] != 0) {
        end++;
      }
      return new String(bytes, start, end - start, java.nio.charset.StandardCharsets.UTF_8);
    }
    if (a.profile() == Addr.Profile.NATIVE && a.owner instanceof NativeSegment ns) {
      long off = a.token;
      long max = ns.byteSize();
      if (off < 0L || off > max) {
        throw new IllegalStateException("REFUSED: CString NATIVE offset out of span: " + off);
      }
      java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();
      boolean terminated = false;
      while (off < max) {
        byte b = ns.getByte(off++);
        if (b == 0) {
          terminated = true;
          break;
        }
        out.write(b);
      }
      // W306: a NATIVE span has no virtual terminator (only STATIC
      // payloads do, above): reaching the segment end without an in-span
      // NUL is an unterminated C string, refused exactly like
      // CStringOps native scans instead of silently returning the whole
      // remaining span as the string.
      if (!terminated) {
        throw new IllegalStateException("REFUSED: CString NATIVE span has no in-span NUL");
      }
      return out.toString(java.nio.charset.StandardCharsets.UTF_8);
    }
    throw new IllegalStateException(
        "REFUSED: CString arg requires STATIC or NATIVE Addr, got " + a.profile());
  }

  /**
   * Wave 29AS: cached native linker for the C-finalizer fast path below.
   * {@link java.lang.foreign.Linker#nativeLinker} is provider machinery, not
   * per-call state; resolving it once at class init removes one provider
   * lookup per C-finalizer invocation with identical linkage semantics.
   */
  private static final java.lang.foreign.Linker NATIVE_LINKER =
      java.lang.foreign.Linker.nativeLinker();

  /**
   * WT-W6: cached native C-finalizer downcall handles by raw function-pointer
   * address. Linking via {@code Linker.nativeLinker().downcallHandle} on every
   * finalizer invocation is the old cost; a hit here reuses the linked handle
   * (one {@code ConcurrentHashMap} get per finalizer per distinct function
   * pointer, zero map traffic on the {@code malloc}/{@code free} round trip
   * itself). One-address ({@code VOID (ADDRESS)}) and two-address ({@code VOID
   * (ADDRESS, ADDRESS)}) shapes have distinct descriptors, so they cache in
   * separate maps keyed by the same raw address.
   */
  private static final java.util.concurrent.ConcurrentHashMap<Long, java.lang.invoke.MethodHandle>
      CFINALIZER_MH_1 = new java.util.concurrent.ConcurrentHashMap<>();

  private static final java.util.concurrent.ConcurrentHashMap<Long, java.lang.invoke.MethodHandle>
      CFINALIZER_MH_2 = new java.util.concurrent.ConcurrentHashMap<>();

  /**
   * W34AV: one-address C-finalizer downcall handle for {@link
   * #invokeCFinalizer}, extracted so the hot invoker stays under the
   * C2-inlineable bytecode budget. Linkage and caching are exactly the WT-W6
   * behavior: one map get per distinct function pointer, link-once on miss
   * with {@code putIfAbsent} publication.
   */
  private static java.lang.invoke.MethodHandle cfinalizerHandle1(
      java.lang.foreign.MemorySegment fnSeg, long fnAddr) {
    java.lang.invoke.MethodHandle mh = CFINALIZER_MH_1.get(fnAddr);
    if (mh == null) {
      java.lang.invoke.MethodHandle fresh =
          NATIVE_LINKER.downcallHandle(
              fnSeg,
              java.lang.foreign.FunctionDescriptor.ofVoid(
                  java.lang.foreign.ValueLayout.ADDRESS),
              CAPTURE_ERRNO);
      java.lang.invoke.MethodHandle raced = CFINALIZER_MH_1.putIfAbsent(fnAddr, fresh);
      mh = raced != null ? raced : fresh;
    }
    return mh;
  }

  /**
   * W34AV: two-address C-finalizer downcall handle for {@link
   * #invokeCFinalizer}; same extraction contract as {@link
   * #cfinalizerHandle1}.
   */
  private static java.lang.invoke.MethodHandle cfinalizerHandle2(
      java.lang.foreign.MemorySegment fnSeg, long fnAddr) {
    java.lang.invoke.MethodHandle mh = CFINALIZER_MH_2.get(fnAddr);
    if (mh == null) {
      java.lang.invoke.MethodHandle fresh =
          NATIVE_LINKER.downcallHandle(
              fnSeg,
              java.lang.foreign.FunctionDescriptor.ofVoid(
                  java.lang.foreign.ValueLayout.ADDRESS,
                  java.lang.foreign.ValueLayout.ADDRESS),
              CAPTURE_ERRNO);
      java.lang.invoke.MethodHandle raced = CFINALIZER_MH_2.putIfAbsent(fnAddr, fresh);
      mh = raced != null ? raced : fresh;
    }
    return mh;
  }

  /**
   * W34AV: libc-{@code free} C-finalizer leg for {@link #invokeCFinalizer},
   * extracted so the hot invoker stays under the C2-inlineable bytecode
   * budget. Answers whether the function address was libc {@code free} (in
   * which case the caller returns without any further downcall): null and
   * zero pointers are silent no-ops, a null-address target never reaches
   * libc, and a refusal from {@code free()} (leased, borrowed, or already
   * claimed storage) never falls through to a raw libc free downcall (D-179).
   */
  private static boolean cfinalizerLibcFree(
      java.lang.foreign.MemorySegment fnSeg, Addr ptr) {
    if (LIBC_FREE_ADDR == 0L || fnSeg.address() != LIBC_FREE_ADDR) {
      return false;
    }
    if (ptr == null || (ptr.profile() == Addr.Profile.PURE && ptr.token == 0L)) {
      return true;
    }
    if (ptr.owner instanceof NativeSegment seg && seg.segment().address() + ptr.token == 0L) {
      return true;
    }
    try {
      free(ptr);
    } catch (RuntimeException ignored) {
      // D-179: free() already handles libc-heap borrows (claim + native
      // free) and refuses leased/borrowed/already-claimed segments loudly.
      // A refusal must NOT fall through to a raw libc free downcall on the
      // same pointer: return without freeing.
    }
    return true;
  }

  /**
   * Invoke a C finalizer registered via {@code addCFinalizerToWeak#} when user
   * FFI is enabled (`-Dghcjvm.allowUserFfi=true`).
   *
   * <p>D-056: with a native function pointer this is a real C call (an
   * INV-FFI-002 foreign call with registered roots): flag 0 downcalls a
   * one-address function, nonzero a two-address function. A null or zero
   * {@code fp} is a no-op. The device errno is captured and preserved
   * across the downcall — a finalizer must not clobber the Haskell
   * thread's errno.
   */
  static void invokeCFinalizer(Addr fp, Addr ptr, long flag, Addr env) {
    refuseInertAddr(fp, "invokeCFinalizer");
    refuseInertAddr(ptr, "invokeCFinalizer");
    refuseInertAddr(env, "invokeCFinalizer");
    if (fp == null || (fp.profile() == Addr.Profile.PURE && fp.token == 0L)) {
      return;
    }
    java.lang.foreign.MemorySegment fnSeg = toNativeAddress(fp);
    if (fnSeg.equals(java.lang.foreign.MemorySegment.NULL)) {
      return;
    }
    // Flag-aware libc-free leg: a flag-0 finalizer frees its data pointer,
    // a nonzero-flag (env) finalizer frees its env pointer — the argument
    // native code passes first to {@code fp(env, ptr)} (fptr01 test_env shape
    // generalized to the pinned &free label).
    if (cfinalizerLibcFree(fnSeg, flag == 0L ? ptr : env)) {
      return;
    }
    // Wave 29AS: NATIVE_LINKER (cached at class init) instead of a per-call
    // Linker.nativeLinker() provider lookup; linkage semantics identical.
    Boolean prevInCFinalizer = IN_C_FINALIZER.get();
    IN_C_FINALIZER.set(Boolean.TRUE);
    int savedErrno = DeviceErrno.get();
    java.lang.foreign.MemorySegment errnoState = CAPTURE_STATE_SEGMENT.get();
    // P2-5: mark BEFORE the finalizer downcall (it may re-enter Haskell).
    markCStdioDirty();
    C_FINALIZER_DEPTH.incrementAndGet();
    try {
      // Publish the pre-finalizer errno so C code reading errno observes
      // it, then capture (and discard) the finalizer's own errno: a
      // finalizer must not clobber the Haskell thread's cell.
      setNativeErrno(savedErrno);
      long fnAddr = fnSeg.address();
      if (flag == 0L) {
        cfinalizerHandle1(fnSeg, fnAddr).invokeExact(errnoState, toNativeAddress(ptr));
      } else {
        cfinalizerHandle2(fnSeg, fnAddr)
            .invokeExact(errnoState, toNativeAddress(env), toNativeAddress(ptr));
      }
      CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
      markCStdioDirty();
    } catch (Throwable t) {
      throw new IllegalStateException("FFI C finalizer failed: " + t, t);
    } finally {
      C_FINALIZER_DEPTH.decrementAndGet();
      IN_C_FINALIZER.set(prevInCFinalizer);
      DeviceErrno.set(savedErrno);
      setNativeErrno(savedErrno);
    }
  }

  private static java.lang.foreign.MemoryLayout layoutForRep(String rep, int gpIndex) {
    return switch (rep) {
      case "int", "word", "int64", "word64" -> java.lang.foreign.ValueLayout.JAVA_LONG;
      case "int32", "word32" -> java.lang.foreign.ValueLayout.JAVA_INT;
      case "int16" -> java.lang.foreign.ValueLayout.JAVA_SHORT;
      case "word16" -> java.lang.foreign.ValueLayout.JAVA_CHAR;
      case "int8" -> java.lang.foreign.ValueLayout.JAVA_BYTE;
      case "word8" ->
          gpIndex >= 0 && gpIndex < 8
              ? java.lang.foreign.ValueLayout.JAVA_CHAR
              : java.lang.foreign.ValueLayout.JAVA_BYTE;
      case "float" -> java.lang.foreign.ValueLayout.JAVA_FLOAT;
      case "double" -> java.lang.foreign.ValueLayout.JAVA_DOUBLE;
      case "addr", "unlifted" -> java.lang.foreign.ValueLayout.ADDRESS;
      default -> throw new IllegalStateException("REFUSED: unsupported FFI rep " + rep);
    };
  }

  private static Object convertArgForRep(
      String rep,
      int gpIndex,
      Object raw,
      java.util.List<ByteArray> pinnedTemp,
      java.util.List<Object> keepAlive,
      java.util.IdentityHashMap<Object, java.lang.foreign.MemorySegment> aliases) {
    return switch (rep) {
      case "int", "word", "int64", "word64" -> ((Number) raw).longValue();
      case "int32", "word32" -> (int) ((Number) raw).longValue();
      case "int16" -> (short) ((Number) raw).longValue();
      case "word16" -> (char) (((Number) raw).longValue() & 0xffffL);
      case "int8" -> (byte) ((Number) raw).longValue();
      case "word8" -> {
        if (gpIndex >= 0 && gpIndex < 8) {
          yield Character.valueOf((char) (((Number) raw).longValue() & 0xffL));
        } else {
          yield Byte.valueOf((byte) ((Number) raw).longValue());
        }
      }
      case "float" -> Float.intBitsToFloat((int) ((Number) raw).longValue());
      case "double" -> Double.longBitsToDouble(((Number) raw).longValue());
      case "addr", "unlifted" -> {
        yield toNativeAddressForCall(raw, keepAlive, aliases, pinnedTemp);
      }
      default -> throw new IllegalStateException("REFUSED: unsupported FFI arg rep " + rep);
    };
  }

  private static Object convertResultForRep(String rep, Object res, Object[] args, int startIdx, int arity) {
    return switch (rep) {
      case "void" -> null;
      case "int", "word", "int64", "word64" -> ((Number) res).longValue();
      case "int32" -> (long) ((Number) res).intValue();
      case "word32" -> Integer.toUnsignedLong(((Number) res).intValue());
      case "int16" -> (long) ((Number) res).shortValue();
      case "word16" ->
          res instanceof Character ch
              ? (long) ch.charValue()
              : (long) (((Number) res).shortValue() & 0xffff);
      case "int8" -> (long) ((Number) res).byteValue();
      case "word8" ->
          res instanceof Character ch
              ? (long) (ch.charValue() & 0xff)
              : (long) (((Number) res).byteValue() & 0xff);
      case "float" -> (long) Float.floatToRawIntBits(((Number) res).floatValue()) & 0xffffffffL;
      case "double" -> Double.doubleToRawLongBits(((Number) res).doubleValue());
      case "addr" -> {
        java.lang.foreign.MemorySegment seg = (java.lang.foreign.MemorySegment) res;
        if (seg == null || seg.equals(java.lang.foreign.MemorySegment.NULL)) {
          yield Addr.nullAddr();
        }
        long retAddr = seg.address();
        if (retAddr == 0L) {
          yield Addr.nullAddr();
        }
        // Interior-pointer provenance (reverse-complement/memchr): a foreign
        // downcall returning an interior pointer into caller storage (e.g.
        // memchr/strchr/memmove returning base+offset) must share the
        // originating NativeSegment owner so minusAddr# stays same-owner.
        // A fresh borrowExternal at retAddr would orphan the offset and make
        // every subsequent minusAddr# refuse across distinct owners.
        Addr provenance = resolveAddrProvenance(retAddr, args, startIdx, arity);
        if (provenance != null) {
          yield provenance;
        }
        yield borrowStampedExternal(seg.reinterpret(Long.MAX_VALUE));
      }
      default -> throw new IllegalStateException("REFUSED: unsupported FFI result rep " + rep);
    };
  }

  /**
   * Resolve a foreign {@code ADDRESS} result back to the originating live
   * {@code NATIVE} input owner when {@code retAddr} points into it.
   *
   * <p>Checks every {@code Addr} ({@code Profile.NATIVE}) argument — and every
   * pinned {@code ByteArray} argument via its canonical native owner — for
   * containment: {@code base <= retAddr <= base + size} on bounded segments
   * (unsigned comparison, so interior pointers and the one-past-end address
   * match while addresses below the base wrap around and miss). Unbounded
   * foreign borrows ({@code size == Long.MAX_VALUE}) never bound a span, so
   * they match only on an exact base hit; anything else falls through to a
   * fresh external borrow (fail closed, INV-TEST-003: genuinely unrelated
   * owners still get distinct owners and minusAddr# still refuses).
   *
   * <p>There is no {@code ALLOCATIONS} base-address map in this file: owner
   * identity comes from the live call arguments, which is exactly the set of
   * segments the callee could have derived its result from.
   */
  private static Addr resolveAddrProvenance(
      long retAddr, Object[] args, int startIdx, int arity) {
    if (retAddr == 0L || args == null || arity <= 0) {
      return null;
    }
    for (int i = 0; i < arity; i++) {
      int idx = startIdx + i;
      if (idx < 0 || idx >= args.length) {
        continue;
      }
      Object raw = args[idx];
      NativeSegment seg = null;
      if (raw instanceof Addr addr) {
        if (addr.profile() != Addr.Profile.NATIVE || !(addr.owner instanceof NativeSegment ns)) {
          continue;
        }
        seg = ns;
      } else if (raw instanceof ByteArray ba) {
        try {
          if (!ba.isPinned()) {
            continue;
          }
          seg = ba.nativeSegment();
        } catch (RuntimeException ignored) {
          continue;
        }
        if (seg == null) {
          continue;
        }
      } else {
        continue;
      }
      try {
        if (seg.isClosed()) {
          continue;
        }
        long base = seg.baseAddress();
        long size = seg.byteSize();
        if (size == Long.MAX_VALUE) {
          if (retAddr == base) {
            return seg.addr(0);
          }
          continue;
        }
        if (Long.compareUnsigned(retAddr - base, size) <= 0) {
          return seg.addr(retAddr - base);
        }
      } catch (RuntimeException ignored) {
        // Closed/raced owner: not a provenance candidate.
      }
    }
    return null;
  }

  /**
   * D-072: the cached {@code __error} / {@code __errno_location} downcall
   * handle, resolved once at class init instead of on every foreign call
   * (the old path ran two symbol lookups plus a fresh {@code
   * downcallHandle} per call). Null when neither symbol resolves:
   * {@link DeviceErrno} stays the only cell.
   */
  private static final java.lang.invoke.MethodHandle ERRNO_LOCATION_HANDLE =
      initErrnoLocationHandle();

  private static java.lang.invoke.MethodHandle initErrnoLocationHandle() {
    for (String sym : new String[] {"__error", "__errno_location"}) {
      try {
        java.util.Optional<java.lang.foreign.MemorySegment> fn = findSymbolOpt(sym);
        if (fn.isEmpty()) {
          continue;
        }
        return java.lang.foreign.Linker.nativeLinker()
            .downcallHandle(
                fn.get(),
                java.lang.foreign.FunctionDescriptor.of(
                    java.lang.foreign.ValueLayout.ADDRESS.withTargetLayout(
                        java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED)));
      } catch (Throwable ignored) {
        // Try the next spelling; absence is reported by the null handle.
      }
    }
    return null;
  }

  /**
   * WT-W6: platform-thread errno-cell cache. On a platform thread the OS
   * thread's {@code errno} address is constant for the thread lifetime, so the
   * {@code __error()}/{@code __errno_location()} FFM call runs once per
   * thread and later accesses are one memory load/store. Virtual threads may
   * hop carriers, so they never cache.
   */
  private static final ThreadLocal<java.lang.foreign.MemorySegment> PLATFORM_ERRNO_CELL =
      new ThreadLocal<>();

  /**
   * The calling thread's native {@code errno} cell, reinterpreted to 4 bytes.
   * Platform threads cache; virtual threads resolve fresh on every call.
   */
  private static java.lang.foreign.MemorySegment errnoCell() throws Throwable {
    java.lang.invoke.MethodHandle mh = ERRNO_LOCATION_HANDLE;
    if (mh == null) {
      throw new IllegalStateException("no errno location handle");
    }
    if (!Thread.currentThread().isVirtual()) {
      java.lang.foreign.MemorySegment cached = PLATFORM_ERRNO_CELL.get();
      if (cached != null) {
        return cached;
      }
      java.lang.foreign.MemorySegment raw =
          (java.lang.foreign.MemorySegment) mh.invokeExact();
      if (raw == null || raw.address() == 0L) {
        throw new IllegalStateException("null errno cell");
      }
      java.lang.foreign.MemorySegment cell =
          raw.reinterpret(java.lang.foreign.ValueLayout.JAVA_INT.byteSize());
      PLATFORM_ERRNO_CELL.set(cell);
      return cell;
    }
    java.lang.foreign.MemorySegment raw = (java.lang.foreign.MemorySegment) mh.invokeExact();
    if (raw == null || raw.address() == 0L) {
      throw new IllegalStateException("null errno cell");
    }
    return raw.reinterpret(java.lang.foreign.ValueLayout.JAVA_INT.byteSize());
  }

  /** D-052: read the native {@code errno} cell, or 0 when it is unavailable. */
  private static int getNativeErrno() {
    try {
      java.lang.foreign.MemorySegment cell = errnoCell();
      if (cell == null || cell.address() == 0L) {
        return 0;
      }
      return cell.get(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L);
    } catch (Throwable ignored) {
      return 0;
    }
  }

  /**
   * D-052: publish {@code val} to the native {@code errno} cell, if any —
   * unconditionally, including zero, so the native cell always mirrors the
   * Haskell cell after a set.
   */
  private static void setNativeErrno(int val) {
    try {
      java.lang.foreign.MemorySegment cell = errnoCell();
      if (cell != null && cell.address() != 0L) {
        cell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, val);
      }
    } catch (Throwable ignored) {
    }
  }

  /**
   * Whether {@code cleanSym} is answered by {@link #invokeForeign}'s pre-plan
   * switch (rts/device constants, errno cells, adjustor management, static-pointer
   * table, ...) instead of a native downcall plan. Mirrors the returning cases of
   * that switch exactly: the fallthrough renames ({@code __hscore_open} and
   * friends) proceed to a plan and are NOT intercepted. Keep the two in sync.
   */
  private static boolean isPrePlanIntercepted(String cleanSym) {
    return switch (cleanSym) {
      case "rts_getThreadId", "cmp_thread", "eq_thread",
          "rts_enableThreadAllocationLimit", "rts_disableThreadAllocationLimit",
          "getNumberOfProcessors", "setNumCapabilities",
          "pipe", "sleep", "runInteractiveProcess", "performGC_",
          "lockFile", "unlockFile",
          "__hscore_bufsiz", "__hscore_f_getfl", "__hscore_f_setfl",
          "__hscore_f_setfd", "__hscore_fd_cloexec", "__hscore_sizeof_stat",
          "__hscore_st_dev", "__hscore_st_mode", "__hscore_st_ino",
          "__hscore_st_mtime", "__hscore_st_size",
          "__hscore_get_errno", "__hscore_set_errno",
          "__hscore_o_nonblock", "__hscore_o_rdonly", "__hscore_o_wronly",
          "__hscore_o_rdwr", "__hscore_o_append", "__hscore_o_creat",
          "__hscore_o_trunc", "__hscore_o_excl", "__hscore_o_noctty",
          "__hscore_o_binary", "__hscore_o_nofollow", "__hscore_o_directory",
          "__hscore_o_cloexec", "__hscore_o_sync", "__hscore_o_dsync",
          "__hscore_o_rsync", "__hscore_o_async", "__hscore_o_direct",
          "__hscore_o_noatime", "__hscore_o_largefile", "__hscore_o_path",
          "__hscore_o_tmpfile", "__hscore_o_accmode",
          "rts_isThreaded", "rintDouble", "rintFloat", "debugBelch2",
          "createAdjustor", "freeHaskellFunctionPtr", "<wrapper>", "wrapper",
          "hs_spt_lookup", "hs_spt_key_count", "hs_spt_keys", "hs_spt_insert",
          "hs_try_putmvar", "openat", "mkfifo", "_NSGetExecutablePath", "__hscore_open" ->
        true;
      default -> false;
    };
  }

  /**
   * Parsed static resolution: the cached {@link DowncallPlan} when the symbol names
   * an ordinary static C function, or a {@code null} plan carrying the parsed
   * signature parts when the symbol needs the foreign-export path or is unresolved
   * (the caller exports or refuses exactly like {@link #invokeForeign}).
   */
  private record StaticPlan(DowncallPlan plan, String resRep, String[] rawArgReps) {}

  /**
   * Resolve, build, and cache the downcall plan for a static C symbol, shared by
   * {@link #invokeForeign} (miss path) and {@link #resolveDowncallPlan}. The
   * inputs are post-rename (see the renames below): the cache key, the variadic
   * classification, and the handle are byte-identical whichever entry point
   * resolves first. A {@code null} plan means foreign-export or unresolved; the
   * caller falls back to {@link #invokeForeign}, which exports or refuses loudly.
   */
  private static StaticPlan staticPlanFor(String symbol, String cleanSym, String sig) {
    int arrow = sig.indexOf("->");
    if (arrow < 0) {
      throw new IllegalStateException("REFUSED: malformed FFI signature " + sig);
    }
    String argPart = sig.substring(0, arrow).trim();
    String resRep = sig.substring(arrow + 2).trim();
    String[] rawArgReps = argPart.isEmpty() ? new String[0] : argPart.split(",");
    int arity = rawArgReps.length;
    boolean isCapiPrintf =
        (symbol.startsWith("ghczuwrapperZC")
                && !hasDirectSymbol(symbol)
                && (symbol.endsWith("ZCprintf")
                    || symbol.endsWith("ZCwprintf")
                    || symbol.endsWith("ZCfprintf")
                    || symbol.endsWith("ZCsprintf")
                    || symbol.endsWith("ZCsnprintf")
                    || symbol.endsWith("ZCfcntl"))
                && arity >= 1)
            || (("open".equals(symbol) || "fcntl".equals(symbol)) && arity >= 3);
    int varargStart =
        (symbol.endsWith("ZCfprintf")
                    || symbol.endsWith("ZCsprintf")
                    || symbol.endsWith("ZCfcntl")
                    || "open".equals(symbol)
                    || "fcntl".equals(symbol))
                && arity >= 2
            ? 2
            : (symbol.endsWith("ZCsnprintf") && arity >= 3 ? 3 : 1);
    String[] effReps = new String[arity];
    int[] gp = new int[arity];
    {
      int gpCount = 0;
      for (int i = 0; i < arity; i++) {
        String rep = rawArgReps[i];
        if (isCapiPrintf && i >= varargStart) {
          rep =
              switch (rep) {
                case "int8", "word8", "int16", "word16" -> "int32";
                case "float" -> "double";
                default -> rep;
              };
        }
        effReps[i] = rep;
        boolean isFp = "float".equals(rep) || "double".equals(rep);
        gp[i] = isFp ? -1 : gpCount++;
      }
    }
    boolean ptrArgs = false;
    for (int i = 0; i < arity; i++) {
      String rep = rawArgReps[i];
      if ("addr".equals(rep) || "unlifted".equals(rep)) {
        ptrArgs = true;
        break;
      }
    }
    // W16-1: resolve with the winning source attached (D-071 z-decode
    // fallback preserved: wrapper-spelled names unwrap exactly as before).
    TargetRes target = resolveTarget(cleanSym);
    if (target == null && cleanSym.startsWith("ghczuwrapperZC")) {
      int lastZc = cleanSym.lastIndexOf("ZC");
      if (lastZc >= 0 && lastZc + 2 < cleanSym.length()) {
        target = resolveTarget(zDecode(cleanSym.substring(lastZc + 2)));
      }
    }
    if (target == null) {
      return new StaticPlan(null, resRep, rawArgReps);
    }
    java.lang.foreign.MemorySegment targetSeg = target.seg;
    java.lang.foreign.MemoryLayout[] paramLayouts = new java.lang.foreign.MemoryLayout[arity];
    for (int i = 0; i < arity; i++) {
      paramLayouts[i] = layoutForRep(effReps[i], gp[i]);
    }
    java.lang.foreign.FunctionDescriptor desc =
        "void".equals(resRep)
            ? java.lang.foreign.FunctionDescriptor.ofVoid(paramLayouts)
            : java.lang.foreign.FunctionDescriptor.of(layoutForRep(resRep, -1), paramLayouts);
    java.lang.foreign.Linker linker = java.lang.foreign.Linker.nativeLinker();
    boolean planFdOrdering = isFdOrderingSymbol(symbol) || isFdOrderingSymbol(cleanSym);
    // W29N: computed once per plan (not per invocation): libc-heap
    // allocators take the wrapping result path and never any unboxed or
    // raw-addr fast path. Per-invocation code reads plan.libcHeapAllocator().
    boolean libcHeapAllocator = isLibcHeapAllocator(cleanSym);
    // W16-1: static binary-verified errno-free leaf (ADR 0005 amendment).
    // Grants critical(false) with NO CAPTURE_ERRNO only to user-library
    // symbols mechanically proven to be bounded straight-line leaves;
    // everything else (libc, wrappers, unverifiable) keeps the exact
    // legacy classification below.
    boolean verifiedLeaf =
        !isCapiPrintf
            && !planFdOrdering
            && !libcHeapAllocator
            && isVerifiedUserLeaf(target);
    // W11-3: JDK 25 critical(false) leaf fast path (keeps CAPTURE_ERRNO).
    // W11-8 (P1-2): critical only on verified unshadowed defaultLookup()
    // provenance; a shadowed embedded/user symbol with an allowlisted name
    // stays on the plain transition.
    boolean allowCritical = isFromUnshadowedDefaultLookup(cleanSym, targetSeg);
    java.lang.invoke.MethodHandle fresh;
    boolean freshCritical;
    if (verifiedLeaf) {
      java.lang.invoke.MethodHandle leaf = null;
      try {
        leaf =
            linker.downcallHandle(
                targetSeg, desc, java.lang.foreign.Linker.Option.critical(false));
      } catch (Throwable ignored) {
        // Exotic descriptors fall back to the standard handle below.
      }
      if (leaf != null) {
        fresh = leaf;
        freshCritical = true;
      } else {
        verifiedLeaf = false;
        Object[] handleAndCritical =
            downcallHandleWithCritical(
                linker, targetSeg, desc, cleanSym, isCapiPrintf, varargStart, allowCritical);
        fresh = (java.lang.invoke.MethodHandle) handleAndCritical[0];
        freshCritical = (Boolean) handleAndCritical[1];
      }
    } else {
      Object[] handleAndCritical =
          downcallHandleWithCritical(
              linker, targetSeg, desc, cleanSym, isCapiPrintf, varargStart, allowCritical);
      fresh = (java.lang.invoke.MethodHandle) handleAndCritical[0];
      freshCritical = (Boolean) handleAndCritical[1];
    }
    java.lang.invoke.MethodHandle freshSpreader = spreaderFor(fresh, arity, verifiedLeaf);
    long freshMask = wordResMaskFor(resRep);
    boolean unboxedEligible =
        !isCapiPrintf
            && !ptrArgs
            && !libcHeapAllocator
            && ("void".equals(resRep) || isPureIntWordRep(resRep));
    if (unboxedEligible) {
      for (int i = 0; i < arity; i++) {
        if (!isPureIntWordRep(rawArgReps[i])) {
          unboxedEligible = false;
          break;
        }
      }
    }
    // W11-3 Catalog #18: pre-adapted zero-alloc handles for arities 0..6.
    java.lang.invoke.MethodHandle fresh0L = null;
    java.lang.invoke.MethodHandle fresh1L = null;
    java.lang.invoke.MethodHandle fresh2L = null;
    java.lang.invoke.MethodHandle fresh3L = null;
    java.lang.invoke.MethodHandle fresh4L = null;
    java.lang.invoke.MethodHandle fresh5L = null;
    java.lang.invoke.MethodHandle fresh6L = null;
    if (unboxedEligible && arity >= 0 && arity <= 6) {
      switch (arity) {
        case 0 -> fresh0L = unboxedMhFor(fresh, resRep, rawArgReps, gp, 0, verifiedLeaf);
        case 1 -> fresh1L = unboxedMhFor(fresh, resRep, rawArgReps, gp, 1, verifiedLeaf);
        case 2 -> fresh2L = unboxedMhFor(fresh, resRep, rawArgReps, gp, 2, verifiedLeaf);
        case 3 -> fresh3L = unboxedMhFor(fresh, resRep, rawArgReps, gp, 3, verifiedLeaf);
        case 4 -> fresh4L = unboxedMhFor(fresh, resRep, rawArgReps, gp, 4, verifiedLeaf);
        case 5 -> fresh5L = unboxedMhFor(fresh, resRep, rawArgReps, gp, 5, verifiedLeaf);
        case 6 -> fresh6L = unboxedMhFor(fresh, resRep, rawArgReps, gp, 6, verifiedLeaf);
        default -> {}
      }
    }
    // W12-2: arm the heap-buffer critical(true) path only for spec-listed
    // unshadowed defaultLookup() leaves with void/scalar returns (never a
    // pointer/Addr return: a heap address handed out as an Addr would dangle
    // once critical(true) returns). Fundamental C safety properties
    // (bounded, non-blocking, no upcalls) hold by audit of the spec map.
    CriticalHeapBufferSpec heapSpec = CRITICAL_HEAP_BUFFER_SPECS.get(cleanSym);
    boolean heapArmed =
        heapSpec != null
            && !isCapiPrintf
            && !libcHeapAllocator
            && !planFdOrdering
            && rawArgReps.length == 3
            && ("void".equals(resRep) || isPureIntWordRep(resRep))
            && isFromUnshadowedDefaultLookup(cleanSym, targetSeg);
    // W29N: zero-alloc raw-addr+primitive fast path (arities 1..4): every
    // argument is a pure integer/word lane or an unowned raw Addr (at
    // least one Addr, hence hasPointerArgs), the result is void or a pure
    // integer/word lane, and the symbol is non-variadic and not a libc-heap
    // allocator. The handle is pre-adapted once here; per-invocation
    // dispatch only verifies the lanes (PURE Addr tokens, Number scalars).
    boolean rawAddrEligible =
        !isCapiPrintf
            && !libcHeapAllocator
            && ptrArgs
            && arity >= 1
            && arity <= 4
            && ("void".equals(resRep) || isPureIntWordRep(resRep));
    int addrArgMask = 0;
    if (rawAddrEligible) {
      for (int i = 0; i < arity; i++) {
        if ("addr".equals(rawArgReps[i])) {
          addrArgMask |= (1 << i);
        } else if (!isPureIntWordRep(rawArgReps[i])) {
          rawAddrEligible = false;
          break;
        }
      }
      if (addrArgMask == 0) {
        rawAddrEligible = false;
      }
    }
    java.lang.invoke.MethodHandle freshRawPrimMh = null;
    if (rawAddrEligible) {
      freshRawPrimMh = rawAddrPrimMhFor(fresh, resRep, rawArgReps, gp, arity, verifiedLeaf);
      if (freshRawPrimMh == null) {
        rawAddrEligible = false;
      }
    }
    if (!rawAddrEligible) {
      addrArgMask = 0;
    }
    DowncallKey planKey = new DowncallKey(cleanSym, sig);
    DowncallPlan freshPlan =
        new DowncallPlan(
            fresh,
            freshSpreader,
            resRep,
            rawArgReps,
            0,
            arity,
            isCapiPrintf,
            ptrArgs,
            varargStart,
            gp,
            fresh0L,
            fresh1L,
            fresh2L,
            fresh3L,
            fresh4L,
            fresh5L,
            fresh6L,
            freshMask,
            symbol,
            cleanSym,
            planFdOrdering,
            freshCritical,
            heapArmed,
            new CriticalHeapLink(),
            verifiedLeaf,
            !verifiedLeaf,
            isSmallMemIntrinsic(cleanSym) && resolvesToDefaultLibc(cleanSym, targetSeg),
            libcHeapAllocator,
            freshRawPrimMh,
            addrArgMask);
    DowncallPlan raced = DOWNCALL_PLANS.putIfAbsent(planKey, freshPlan);
    return new StaticPlan(raced != null ? raced : freshPlan, resRep, rawArgReps);
  }

  /**
   * Pre-resolve the cached downcall plan for an ordinary static C symbol, so hot
   * call sites can hold it (e.g. in a module field) and call {@link
   * #invokeForeignPlan} without per-call {@code symbol + ":" + sig} key building
   * or {@code DOWNCALL_PLANS} lookup. Returns the plan as an {@code Object} (the
   * {@link DowncallPlan} record stays private; callers store and pass it back
   * opaquely), or {@code null} when no plan applies: {@code <dynamic>}, {@code
   * <wrapper>}/{@code wrapper}, pre-plan intercepted symbols (see {@link
   * #isPrePlanIntercepted}), foreign-export closures, and unresolved symbols. A
   * {@code null} plan must be passed to {@link #invokeForeignPlan}, which falls
   * back to {@link #invokeForeign} with identical semantics. Never throws for an
   * unplannable symbol (malformed signatures refuse loudly at call time through
   * the fallback, exactly as today); a resolvable symbol returns the same cached
   * plan {@link #invokeForeign} would use.
   */
  public static Object resolveDowncallPlan(String symbol, String sig) {
    if (symbol == null || sig == null) {
      return null;
    }
    if ("<dynamic>".equals(symbol) || "<wrapper>".equals(symbol) || "wrapper".equals(symbol)) {
      return null;
    }
    ensureUserStubsPublished();
    String cleanSym = cleanSymbolName(symbol);
    if (cleanSym.isEmpty()
        || "<dynamic>".equals(cleanSym)
        || "<wrapper>".equals(cleanSym)
        || "wrapper".equals(cleanSym)) {
      return null;
    }
    if (isPrePlanIntercepted(cleanSym)) {
      return null;
    }
    // Mirror invokeForeign's fallthrough renames so the key, the variadic
    // classification, and the handle match the per-call path exactly.
    String effSymbol = symbol;
    switch (cleanSym) {
      case "__hscore_open" -> {
        effSymbol = "open";
        cleanSym = "open";
      }
      case "__hscore_fstat" -> {
        effSymbol = "fstat";
        cleanSym = "fstat";
      }
      case "__hscore_stat" -> {
        effSymbol = "stat";
        cleanSym = "stat";
      }
      case "__hscore_lstat" -> {
        effSymbol = "lstat";
        cleanSym = "lstat";
      }
      case "__hscore_ftruncate" -> {
        effSymbol = "ftruncate";
        cleanSym = "ftruncate";
      }
      default -> {}
    }
    StaticPlan sp;
    try {
      sp = staticPlanFor(effSymbol, cleanSym, sig);
    } catch (RuntimeException e) {
      // Malformed signatures and unsupported reps refuse loudly at call time
      // through the invokeForeign fallback, exactly as today.
      return null;
    }
    return sp.plan();
  }

  /**
   * Invoke through a pre-resolved plan from {@link #resolveDowncallPlan}, skipping
   * the per-call key building and {@code DOWNCALL_PLANS} lookup. When {@code
   * planObj} is not a plan (e.g. {@code null} for a special symbol), falls back
   * to {@link #invokeForeign} with identical borrow/lease/errno semantics.
   */
  public static Object invokeForeignPlan(Object planObj, String symbol, String sig, Object[] args) {
    if (planObj instanceof DowncallPlan plan) {
      // WT-8-5: the bound-symbol fast path reuses the plan-time clean
      // symbol and fd-ordering bit with zero per-call normalization or
      // allocation; any other symbol keeps the exact per-call computation.
      if (isPlanBoundSymbol(plan, symbol)) {
        return executePlan(plan, symbol, plan.cleanSymbol(), args, plan.fdOrdering());
      }
      String cleanSym = cleanSymbolName(symbol);
      switch (cleanSym) {
        case "__hscore_open" -> cleanSym = "open";
        case "__hscore_fstat" -> cleanSym = "fstat";
        case "__hscore_stat" -> cleanSym = "stat";
        case "__hscore_lstat" -> cleanSym = "lstat";
        case "__hscore_ftruncate" -> cleanSym = "ftruncate";
        default -> {}
      }
      return executePlan(plan, symbol, cleanSym, args);
    }
    return invokeForeign(symbol, sig, args);
  }

  /**
   * True zero-allocation one-argument plan call for pure integer/word lanes:
   * no caller-side {@code Object[]}, no boxing, no per-call spreader arrays.
   * The pre-adapted {@code mh1L} handle ({@code (MemorySegment,long)long})
   * is invoked directly with the F4 errno-capture segment, under the exact
   * same publish/capture/flush protocol as {@link #executePlan}. The result
   * is masked with {@code wordResMask} (zero-extension for {@code word8}/
   * {@code word16}/{@code word32}); {@code void} answers {@code 0L}.
   * Ineligible plans (or a non-plan) fall back to the boxed path.
   */
  public static long invokeForeignPlan1L(Object planObj, String symbol, String sig, long a0) {
    if (planObj instanceof DowncallPlan plan && plan.mh1L() != null) {
      // W16-1: verified leaf (capture-free critical handle): invoke
      // directly with no carrier lookup and no errno publish/capture.
      // W20-2: verified leaves are proven call/syscall/global-free, so
      // both markCStdioDirty bumps are elided (plan.touchesStdio == false).
      if (plan.verifiedErrnoFreeLeaf()) {
        try {
          long raw = (long) plan.mh1L().invokeExact(a0);
          return raw & plan.wordResMask();
        } catch (Throwable t) {
          throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
        }
      }
      // WT-8-5: the bound-symbol fast path uses the plan-time fd-ordering
      // bit; any other symbol keeps the exact per-call classification.
      // P2-3: fd-ordering downcalls drain pending C stdio BEFORE executing.
      boolean fdOrdering;
      if (isPlanBoundSymbol(plan, symbol)) {
        fdOrdering = plan.fdOrdering();
      } else {
        fdOrdering = isFdOrderingSymbol(symbol);
      }
      if (fdOrdering) {
        flushCStdioIfNeeded();
      }
      // P2-5: mark BEFORE the downcall so C code that prints and then
      // re-enters Haskell via an upcall is already dirty at upcall entry.
      markCStdioDirty();
      // Wave 10-5: one ThreadLocal get yields the capture segment and the
      // memoized native errno cell; publish/restore are plain memory
      // stores (zero FFM downcalls). Virtual threads never use the cached
      // cell (carrier migration) and fall back to setNativeErrno.
      Thread carrier = Thread.currentThread();
      CarrierFfiState ffi = fastCarrierState(carrier);
      java.lang.foreign.MemorySegment errnoState = ffi.captureState;
      // See Note [Downcall errno session].
      Object errnoPin = errnoPinFor(carrier, ffi);
      int preErrno = DeviceErrno.pinnedGet(errnoPin);
      java.lang.foreign.MemorySegment errnoCell =
          carrier.isVirtual() ? null : carrierErrnoCell(ffi);
      if (errnoCell != null) {
        errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, preErrno);
      } else {
        setNativeErrno(preErrno);
      }
      try {
        long raw = (long) plan.mh1L().invokeExact(errnoState, a0);
        int postErrno = (int) CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
        DeviceErrno.pinnedSet(errnoPin, postErrno);
        markCStdioDirty();
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, postErrno);
        } else {
          setNativeErrno(postErrno);
        }
        return raw & plan.wordResMask();
      } catch (Throwable t) {
        throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
      }
    }
    Object res = invokeForeignPlan(planObj, symbol, sig, new Object[] {a0});
    return unboxPlanWordResult(res, symbol);
  }

  /** True zero-allocation two-argument plan call; see {@link #invokeForeignPlan1L}. */
  public static long invokeForeignPlan2L(
      Object planObj, String symbol, String sig, long a0, long a1) {
    if (planObj instanceof DowncallPlan plan && plan.mh2L() != null) {
      // W16-1: verified leaf (capture-free critical handle): invoke
      // directly with no carrier lookup and no errno publish/capture.
      // W20-2: verified leaves are proven call/syscall/global-free, so
      // both markCStdioDirty bumps are elided (plan.touchesStdio == false).
      if (plan.verifiedErrnoFreeLeaf()) {
        try {
          long raw = (long) plan.mh2L().invokeExact(a0, a1);
          return raw & plan.wordResMask();
        } catch (Throwable t) {
          throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
        }
      }
      // WT-8-5: the bound-symbol fast path uses the plan-time fd-ordering
      // bit; any other symbol keeps the exact per-call classification.
      // P2-3: fd-ordering downcalls drain pending C stdio BEFORE executing.
      boolean fdOrdering;
      if (isPlanBoundSymbol(plan, symbol)) {
        fdOrdering = plan.fdOrdering();
      } else {
        fdOrdering = isFdOrderingSymbol(symbol);
      }
      if (fdOrdering) {
        flushCStdioIfNeeded();
      }
      // P2-5: mark BEFORE the downcall (upcall may re-enter first).
      markCStdioDirty();
      // Wave 10-5: single per-carrier FFI context; see invokeForeignPlan1L.
      Thread carrier = Thread.currentThread();
      CarrierFfiState ffi = fastCarrierState(carrier);
      java.lang.foreign.MemorySegment errnoState = ffi.captureState;
      // See Note [Downcall errno session].
      Object errnoPin = errnoPinFor(carrier, ffi);
      int preErrno = DeviceErrno.pinnedGet(errnoPin);
      java.lang.foreign.MemorySegment errnoCell =
          carrier.isVirtual() ? null : carrierErrnoCell(ffi);
      if (errnoCell != null) {
        errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, preErrno);
      } else {
        setNativeErrno(preErrno);
      }
      try {
        long raw = (long) plan.mh2L().invokeExact(errnoState, a0, a1);
        int postErrno = (int) CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
        DeviceErrno.pinnedSet(errnoPin, postErrno);
        markCStdioDirty();
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, postErrno);
        } else {
          setNativeErrno(postErrno);
        }
        return raw & plan.wordResMask();
      } catch (Throwable t) {
        throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
      }
    }
    Object res = invokeForeignPlan(planObj, symbol, sig, new Object[] {a0, a1});
    return unboxPlanWordResult(res, symbol);
  }

  /**
   * W11-0 seam: shared empty argument vector for the zero-arity plan call
   * below. Zero-length, so sharing is safe even if a callee retains the
   * array: no element can ever be written through it.
   */
  private static final Object[] EMPTY_FOREIGN_ARGS = new Object[0];

  /**
   * W11-3 Catalog #18: true zero-allocation zero-arity plan call for pure
   * integer/word lanes: no caller-side {@code Object[]}, no boxing. The
   * pre-adapted {@code mh0L} handle ({@code (MemorySegment)long}) is
   * invoked directly with the F4 errno-capture segment, under the exact
   * same publish/capture/flush protocol as {@link #invokeForeignPlan1L}.
   * Ineligible plans (or a non-plan) fall back to the boxed path.
   */
  public static long invokeForeignPlan0L(Object planObj, String symbol, String sig) {
    if (planObj instanceof DowncallPlan plan && plan.mh0L() != null) {
      // W16-1: verified leaf (capture-free critical handle): invoke
      // directly with no carrier lookup and no errno publish/capture.
      // W20-2: verified leaves are proven call/syscall/global-free, so
      // both markCStdioDirty bumps are elided (plan.touchesStdio == false).
      if (plan.verifiedErrnoFreeLeaf()) {
        try {
          long raw = (long) plan.mh0L().invokeExact();
          return raw & plan.wordResMask();
        } catch (Throwable t) {
          throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
        }
      }
      boolean fdOrdering;
      if (isPlanBoundSymbol(plan, symbol)) {
        fdOrdering = plan.fdOrdering();
      } else {
        fdOrdering = isFdOrderingSymbol(symbol);
      }
      if (fdOrdering) {
        flushCStdioIfNeeded();
      }
      markCStdioDirty();
      Thread carrier = Thread.currentThread();
      CarrierFfiState ffi = fastCarrierState(carrier);
      java.lang.foreign.MemorySegment errnoState = ffi.captureState;
      // See Note [Downcall errno session].
      Object errnoPin = errnoPinFor(carrier, ffi);
      int preErrno = DeviceErrno.pinnedGet(errnoPin);
      java.lang.foreign.MemorySegment errnoCell =
          carrier.isVirtual() ? null : carrierErrnoCell(ffi);
      if (errnoCell != null) {
        errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, preErrno);
      } else {
        setNativeErrno(preErrno);
      }
      try {
        long raw = (long) plan.mh0L().invokeExact(errnoState);
        int postErrno = (int) CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
        DeviceErrno.pinnedSet(errnoPin, postErrno);
        markCStdioDirty();
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, postErrno);
        } else {
          setNativeErrno(postErrno);
        }
        return raw & plan.wordResMask();
      } catch (Throwable t) {
        throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
      }
    }
    Object res = invokeForeignPlan(planObj, symbol, sig, EMPTY_FOREIGN_ARGS);
    return unboxPlanWordResult(res, symbol);
  }

  /**
   * W11-3 Catalog #18: true zero-allocation three-argument plan call; see
   * {@link #invokeForeignPlan1L} for the protocol.
   */
  public static long invokeForeignPlan3L(
      Object planObj, String symbol, String sig, long a0, long a1, long a2) {
    if (planObj instanceof DowncallPlan plan && plan.mh3L() != null) {
      // W16-1: verified leaf (capture-free critical handle): invoke
      // directly with no carrier lookup and no errno publish/capture.
      // W20-2: verified leaves are proven call/syscall/global-free, so
      // both markCStdioDirty bumps are elided (plan.touchesStdio == false).
      if (plan.verifiedErrnoFreeLeaf()) {
        try {
          long raw = (long) plan.mh3L().invokeExact(a0, a1, a2);
          return raw & plan.wordResMask();
        } catch (Throwable t) {
          throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
        }
      }
      boolean fdOrdering;
      if (isPlanBoundSymbol(plan, symbol)) {
        fdOrdering = plan.fdOrdering();
      } else {
        fdOrdering = isFdOrderingSymbol(symbol);
      }
      if (fdOrdering) {
        flushCStdioIfNeeded();
      }
      markCStdioDirty();
      Thread carrier = Thread.currentThread();
      CarrierFfiState ffi = fastCarrierState(carrier);
      java.lang.foreign.MemorySegment errnoState = ffi.captureState;
      // See Note [Downcall errno session].
      Object errnoPin = errnoPinFor(carrier, ffi);
      int preErrno = DeviceErrno.pinnedGet(errnoPin);
      java.lang.foreign.MemorySegment errnoCell =
          carrier.isVirtual() ? null : carrierErrnoCell(ffi);
      if (errnoCell != null) {
        errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, preErrno);
      } else {
        setNativeErrno(preErrno);
      }
      try {
        long raw = (long) plan.mh3L().invokeExact(errnoState, a0, a1, a2);
        int postErrno = (int) CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
        DeviceErrno.pinnedSet(errnoPin, postErrno);
        markCStdioDirty();
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, postErrno);
        } else {
          setNativeErrno(postErrno);
        }
        return raw & plan.wordResMask();
      } catch (Throwable t) {
        throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
      }
    }
    Object res = invokeForeignPlan(planObj, symbol, sig, new Object[] {a0, a1, a2});
    return unboxPlanWordResult(res, symbol);
  }

  /**
   * W11-3 Catalog #18: true zero-allocation four-argument plan call; see
   * {@link #invokeForeignPlan1L} for the protocol.
   */
  public static long invokeForeignPlan4L(
      Object planObj, String symbol, String sig, long a0, long a1, long a2, long a3) {
    if (planObj instanceof DowncallPlan plan && plan.mh4L() != null) {
      // W16-1: verified leaf (capture-free critical handle): invoke
      // directly with no carrier lookup and no errno publish/capture.
      // W20-2: verified leaves are proven call/syscall/global-free, so
      // both markCStdioDirty bumps are elided (plan.touchesStdio == false).
      if (plan.verifiedErrnoFreeLeaf()) {
        try {
          long raw = (long) plan.mh4L().invokeExact(a0, a1, a2, a3);
          return raw & plan.wordResMask();
        } catch (Throwable t) {
          throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
        }
      }
      boolean fdOrdering;
      if (isPlanBoundSymbol(plan, symbol)) {
        fdOrdering = plan.fdOrdering();
      } else {
        fdOrdering = isFdOrderingSymbol(symbol);
      }
      if (fdOrdering) {
        flushCStdioIfNeeded();
      }
      markCStdioDirty();
      Thread carrier = Thread.currentThread();
      CarrierFfiState ffi = fastCarrierState(carrier);
      java.lang.foreign.MemorySegment errnoState = ffi.captureState;
      // See Note [Downcall errno session].
      Object errnoPin = errnoPinFor(carrier, ffi);
      int preErrno = DeviceErrno.pinnedGet(errnoPin);
      java.lang.foreign.MemorySegment errnoCell =
          carrier.isVirtual() ? null : carrierErrnoCell(ffi);
      if (errnoCell != null) {
        errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, preErrno);
      } else {
        setNativeErrno(preErrno);
      }
      try {
        long raw = (long) plan.mh4L().invokeExact(errnoState, a0, a1, a2, a3);
        int postErrno = (int) CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
        DeviceErrno.pinnedSet(errnoPin, postErrno);
        markCStdioDirty();
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, postErrno);
        } else {
          setNativeErrno(postErrno);
        }
        return raw & plan.wordResMask();
      } catch (Throwable t) {
        throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
      }
    }
    Object res = invokeForeignPlan(planObj, symbol, sig, new Object[] {a0, a1, a2, a3});
    return unboxPlanWordResult(res, symbol);
  }

  /**
   * W11-3 Catalog #18: true zero-allocation five-argument plan call; see
   * {@link #invokeForeignPlan1L} for the protocol.
   */
  public static long invokeForeignPlan5L(
      Object planObj, String symbol, String sig, long a0, long a1, long a2, long a3, long a4) {
    if (planObj instanceof DowncallPlan plan && plan.mh5L() != null) {
      // W16-1: verified leaf (capture-free critical handle): invoke
      // directly with no carrier lookup and no errno publish/capture.
      // W20-2: verified leaves are proven call/syscall/global-free, so
      // both markCStdioDirty bumps are elided (plan.touchesStdio == false).
      if (plan.verifiedErrnoFreeLeaf()) {
        try {
          long raw = (long) plan.mh5L().invokeExact(a0, a1, a2, a3, a4);
          return raw & plan.wordResMask();
        } catch (Throwable t) {
          throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
        }
      }
      boolean fdOrdering;
      if (isPlanBoundSymbol(plan, symbol)) {
        fdOrdering = plan.fdOrdering();
      } else {
        fdOrdering = isFdOrderingSymbol(symbol);
      }
      if (fdOrdering) {
        flushCStdioIfNeeded();
      }
      markCStdioDirty();
      Thread carrier = Thread.currentThread();
      CarrierFfiState ffi = fastCarrierState(carrier);
      java.lang.foreign.MemorySegment errnoState = ffi.captureState;
      // See Note [Downcall errno session].
      Object errnoPin = errnoPinFor(carrier, ffi);
      int preErrno = DeviceErrno.pinnedGet(errnoPin);
      java.lang.foreign.MemorySegment errnoCell =
          carrier.isVirtual() ? null : carrierErrnoCell(ffi);
      if (errnoCell != null) {
        errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, preErrno);
      } else {
        setNativeErrno(preErrno);
      }
      try {
        long raw = (long) plan.mh5L().invokeExact(errnoState, a0, a1, a2, a3, a4);
        int postErrno = (int) CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
        DeviceErrno.pinnedSet(errnoPin, postErrno);
        markCStdioDirty();
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, postErrno);
        } else {
          setNativeErrno(postErrno);
        }
        return raw & plan.wordResMask();
      } catch (Throwable t) {
        throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
      }
    }
    Object res = invokeForeignPlan(planObj, symbol, sig, new Object[] {a0, a1, a2, a3, a4});
    return unboxPlanWordResult(res, symbol);
  }

  /**
   * W11-3 Catalog #18: true zero-allocation six-argument plan call; see
   * {@link #invokeForeignPlan1L} for the protocol.
   */
  public static long invokeForeignPlan6L(
      Object planObj,
      String symbol,
      String sig,
      long a0,
      long a1,
      long a2,
      long a3,
      long a4,
      long a5) {
    if (planObj instanceof DowncallPlan plan && plan.mh6L() != null) {
      // W16-1: verified leaf (capture-free critical handle): invoke
      // directly with no carrier lookup and no errno publish/capture.
      // W20-2: verified leaves are proven call/syscall/global-free, so
      // both markCStdioDirty bumps are elided (plan.touchesStdio == false).
      if (plan.verifiedErrnoFreeLeaf()) {
        try {
          long raw = (long) plan.mh6L().invokeExact(a0, a1, a2, a3, a4, a5);
          return raw & plan.wordResMask();
        } catch (Throwable t) {
          throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
        }
      }
      boolean fdOrdering;
      if (isPlanBoundSymbol(plan, symbol)) {
        fdOrdering = plan.fdOrdering();
      } else {
        fdOrdering = isFdOrderingSymbol(symbol);
      }
      if (fdOrdering) {
        flushCStdioIfNeeded();
      }
      markCStdioDirty();
      Thread carrier = Thread.currentThread();
      CarrierFfiState ffi = fastCarrierState(carrier);
      java.lang.foreign.MemorySegment errnoState = ffi.captureState;
      // See Note [Downcall errno session].
      Object errnoPin = errnoPinFor(carrier, ffi);
      int preErrno = DeviceErrno.pinnedGet(errnoPin);
      java.lang.foreign.MemorySegment errnoCell =
          carrier.isVirtual() ? null : carrierErrnoCell(ffi);
      if (errnoCell != null) {
        errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, preErrno);
      } else {
        setNativeErrno(preErrno);
      }
      try {
        long raw = (long) plan.mh6L().invokeExact(errnoState, a0, a1, a2, a3, a4, a5);
        int postErrno = (int) CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
        DeviceErrno.pinnedSet(errnoPin, postErrno);
        markCStdioDirty();
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, postErrno);
        } else {
          setNativeErrno(postErrno);
        }
        return raw & plan.wordResMask();
      } catch (Throwable t) {
        throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
      }
    }
    Object res =
        invokeForeignPlan(planObj, symbol, sig, new Object[] {a0, a1, a2, a3, a4, a5});
    return unboxPlanWordResult(res, symbol);
  }

  /**
   * P2 remediation (general FFI fast path): true zero-allocation
   * {@code (addr, long)} downcall for pure integer/word results (and
   * {@code void}, answering {@code 0L}). The caller passes the already
   * materialized pointer carrier and the unboxed scalar directly: no
   * caller-side {@code Object[]}, no per-argument boxing. The callee runs
   * the exact {@link #tryRawAddrPrim} lane validation and the shared
   * {@link #rawPrimInvoke} protocol (sticky marks, errno publish/capture,
   * stdio marks, unsigned-narrow mask, INV-FFI-002 fences), so results,
   * errno, and borrow/lease semantics are bit-identical to the boxed plan
   * path.
   *
   * <p>Hit shape (checked on the cached plan, never on the symbol name, so
   * no benchmark, symbol, or constant is special-cased): a static plan
   * with the pre-adapted raw-addr handle, arity 2, lane 0 an {@code addr}
   * lane, lane 1 a pure integer/word lane, and a {@code void} or pure
   * integer/word result. Any other shape — a {@code null} or non-plan
   * argument, a dynamic/upcall target, a closed owner, a non-{@code Addr}
   * lane-0 value, a float/pointer lane or result, an fd-ordering call, or
   * an armed heap-critical plan — misses to the boxed {@link
   * #invokeForeignPlan} fallback with byte-identical errors.
   */
  public static long invokeForeignPlanP1L(
      Object planObj, String symbol, String sig, Object p0, long a1) {
    if (planObj instanceof DowncallPlan plan
        && plan.rawAddrPrimMh() != null
        && plan.arity() == 2
        && plan.startIdx() == 0
        && plan.addrArgMask() == 0x1
        && plan.rawArgReps().length > 1
        && isPureIntWordRep(plan.rawArgReps()[1])
        && ("void".equals(plan.resRep()) || isPureIntWordRep(plan.resRep()))) {
      // WT-8-5: the bound-symbol fast path reuses the plan-time fd-ordering
      // bit; any other symbol recomputes it. Fd-ordering and armed
      // heap-critical plans miss to the boxed path, which drains first and
      // runs the heap-buffer path with identical semantics.
      boolean fdOrdering =
          isPlanBoundSymbol(plan, symbol) ? plan.fdOrdering() : isFdOrderingSymbol(symbol);
      if (!fdOrdering && !plan.heapCriticalArmed()) {
        // Phase 1 lane-0 validation, verbatim from tryRawAddrPrim: C NULL,
        // unowned raw tokens, and live NativeSegment owners resolve with
        // zero allocation; anything else (closed owners, static carriers,
        // non-Addr values) misses to the boxed path, which refuses loudly
        // with the exact legacy error.
        long w0;
        Object keepNs0 = null;
        Object keepBase0 = null;
        if (p0 == null) {
          w0 = 0L;
        } else if (p0 instanceof Addr a) {
          Object owner = a.owner;
          if (owner == null) {
            w0 = a.token;
          } else if (owner instanceof NativeSegment ns) {
            if (ns.isClosed()) {
              return invokeForeignPlanP1LMiss(planObj, symbol, sig, p0, a1);
            }
            java.lang.foreign.MemorySegment base;
            try {
              base = ns.segment();
            } catch (RuntimeException e) {
              return invokeForeignPlanP1LMiss(planObj, symbol, sig, p0, a1);
            }
            long tok = a.token;
            long size = base.byteSize();
            if (tok < 0L || tok > size) {
              return invokeForeignPlanP1LMiss(planObj, symbol, sig, p0, a1);
            }
            w0 = base.address() + tok;
            keepNs0 = ns;
            keepBase0 = base;
          } else {
            return invokeForeignPlanP1LMiss(planObj, symbol, sig, p0, a1);
          }
        } else {
          return invokeForeignPlanP1LMiss(planObj, symbol, sig, p0, a1);
        }
        // P2-5: mark BEFORE the downcall, exactly like executePlan, so C
        // code that prints and then re-enters Haskell is already dirty at
        // upcall entry. Verified leaves never touch stdio (their bit is
        // false), so they skip both bumps, exactly like invokeForeignPlan1L.
        if (plan.touchesStdio()) {
          markCStdioDirty();
        }
        return rawPrimInvoke(
            plan,
            plan.rawAddrPrimMh(),
            2,
            w0,
            a1,
            0L,
            0L,
            keepNs0,
            keepBase0,
            null,
            null,
            null,
            null,
            null,
            null,
            p0,
            symbol);
      }
    }
    return invokeForeignPlanP1LMiss(planObj, symbol, sig, p0, a1);
  }

  /**
   * Boxed-plan fallback behind {@link #invokeForeignPlanP1L}: builds the
   * caller-side vector the plan path would have built and delegates, so
   * every miss observes identical borrow/lease/errno/refusal semantics.
   */
  private static long invokeForeignPlanP1LMiss(
      Object planObj, String symbol, String sig, Object p0, long a1) {
    Object res = invokeForeignPlan(planObj, symbol, sig, new Object[] {p0, Long.valueOf(a1)});
    return unboxPlanWordResult(res, symbol);
  }

  /**
   * P2 remediation (general FFI fast path): true zero-allocation
   * {@code (addr, long, long)} downcall, the three-lane sibling of {@link
   * #invokeForeignPlanP1L} with the identical hit contract (static plan,
   * pre-adapted raw-addr handle, arity 3, lane 0 an {@code addr} lane,
   * lanes 1-2 pure integer/word lanes, {@code void} or pure integer/word
   * result) and the identical boxed fallback on any miss.
   */
  public static long invokeForeignPlanP2L(
      Object planObj, String symbol, String sig, Object p0, long a1, long a2) {
    if (planObj instanceof DowncallPlan plan
        && plan.rawAddrPrimMh() != null
        && plan.arity() == 3
        && plan.startIdx() == 0
        && plan.addrArgMask() == 0x1
        && plan.rawArgReps().length > 2
        && isPureIntWordRep(plan.rawArgReps()[1])
        && isPureIntWordRep(plan.rawArgReps()[2])
        && ("void".equals(plan.resRep()) || isPureIntWordRep(plan.resRep()))) {
      boolean fdOrdering =
          isPlanBoundSymbol(plan, symbol) ? plan.fdOrdering() : isFdOrderingSymbol(symbol);
      if (!fdOrdering && !plan.heapCriticalArmed()) {
        // Phase 1 lane-0 validation, verbatim from tryRawAddrPrim (see
        // invokeForeignPlanP1L): zero allocation on the hit path, the
        // boxed fallback on any miss with the exact legacy error.
        long w0;
        Object keepNs0 = null;
        Object keepBase0 = null;
        if (p0 == null) {
          w0 = 0L;
        } else if (p0 instanceof Addr a) {
          Object owner = a.owner;
          if (owner == null) {
            w0 = a.token;
          } else if (owner instanceof NativeSegment ns) {
            if (ns.isClosed()) {
              return invokeForeignPlanP2LMiss(planObj, symbol, sig, p0, a1, a2);
            }
            java.lang.foreign.MemorySegment base;
            try {
              base = ns.segment();
            } catch (RuntimeException e) {
              return invokeForeignPlanP2LMiss(planObj, symbol, sig, p0, a1, a2);
            }
            long tok = a.token;
            long size = base.byteSize();
            if (tok < 0L || tok > size) {
              return invokeForeignPlanP2LMiss(planObj, symbol, sig, p0, a1, a2);
            }
            w0 = base.address() + tok;
            keepNs0 = ns;
            keepBase0 = base;
          } else {
            return invokeForeignPlanP2LMiss(planObj, symbol, sig, p0, a1, a2);
          }
        } else {
          return invokeForeignPlanP2LMiss(planObj, symbol, sig, p0, a1, a2);
        }
        // P2-5 pre-mark, exactly like executePlan (see invokeForeignPlanP1L).
        if (plan.touchesStdio()) {
          markCStdioDirty();
        }
        return rawPrimInvoke(
            plan,
            plan.rawAddrPrimMh(),
            3,
            w0,
            a1,
            a2,
            0L,
            keepNs0,
            keepBase0,
            null,
            null,
            null,
            null,
            null,
            null,
            p0,
            symbol);
      }
    }
    return invokeForeignPlanP2LMiss(planObj, symbol, sig, p0, a1, a2);
  }

  /**
   * Boxed-plan fallback behind {@link #invokeForeignPlanP2L}: builds the
   * caller-side vector the plan path would have built and delegates, so
   * every miss observes identical borrow/lease/errno/refusal semantics.
   */
  private static long invokeForeignPlanP2LMiss(
      Object planObj, String symbol, String sig, Object p0, long a1, long a2) {
    Object res =
        invokeForeignPlan(
            planObj, symbol, sig, new Object[] {p0, Long.valueOf(a1), Long.valueOf(a2)});
    return unboxPlanWordResult(res, symbol);
  }

  private static long unboxPlanWordResult(Object res, String symbol) {
    if (res == null) {
      return 0L;
    }
    if (res instanceof Number n) {
      return n.longValue();
    }
    throw new IllegalStateException(
        "REFUSED: invokeForeignPlan1L/2L needs a word result for " + symbol);
  }

  /** Direct unboxed RTS ThreadId# id lookup matching {@link #invokeForeign} {@code rts_getThreadId}. */
  public static long rtsGetThreadIdFast(Object a) {
    if (a instanceof ThreadId tid) {
      return tid.id;
    }
    if (a instanceof Fiber f) {
      return (long) f.id;
    }
    return 0L;
  }

  /** Direct unboxed RTS ThreadId# comparison matching {@link #invokeForeign} {@code cmp_thread}. */
  public static long cmpThreadFast(Object a, Object b) {
    long ia = a instanceof ThreadId ta ? ta.id : (a instanceof Fiber fa ? (long) fa.id : 0L);
    long ib = b instanceof ThreadId tb ? tb.id : (b instanceof Fiber fb ? (long) fb.id : 0L);
    return (long) Long.compare(ia, ib);
  }

  /** Direct unboxed RTS ThreadId# equality matching {@link #invokeForeign} {@code eq_thread}. */
  public static long eqThreadFast(Object a, Object b) {
    long ia = a instanceof ThreadId ta ? ta.id : (a instanceof Fiber fa ? (long) fa.id : 0L);
    long ib = b instanceof ThreadId tb ? tb.id : (b instanceof Fiber fb ? (long) fb.id : 0L);
    return ia == ib ? 1L : 0L;
  }

  /**
   * Locked allocation-limit toggle leg (See Note [ThreadId Holder Check/Use
   * Atomicity] in {@link ThreadLabelOps}): the retired verdict and the flag
   * store (plus its poll-word refresh, plain field reads and writes) are
   * one short {@link RtsLock#LOCK} section, so the toggle can never land
   * on a recycled replacement generation. A retired holder (authentic or
   * forged) applies nothing and reports {@code false}, preserving the
   * caller's fail-closed refusal arm.
   */
  private static boolean setThreadAllocLimit(ThreadId tid, boolean enabled) {
    synchronized (RtsLock.LOCK) {
      if (tid.retired) {
        return false;
      }
      tid.fiber.allocLimitEnabled = enabled;
      tid.fiber.refreshPollFlags();
      return true;
    }
  }

  /**
   * Note [Limit-carrier fail-closed arming]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The {@code rts_enableThreadAllocationLimit} / {@code
   * rts_disableThreadAllocationLimit} intercepts arm the running fiber only
   * through a resolved carrier ({@link ThreadId} holder or the {@link Fiber}
   * itself, the two shapes generated code produces for a {@code ThreadId#}
   * argument). An unresolvable carrier (missing argument, {@code null}, or
   * a non-carrier value) refuses loudly with {@code REFUSED} instead of
   * returning silently: a silent no-op would leave the program running
   * without its requested allocation limit, so a limit test would hang (or
   * mis-report success) rather than fail closed at the arming site. The
   * refusal carries the entry name plus the carrier description (never a
   * value read), matching the allocation-counter {@code REFUSED} style, and
   * touches no counter, flag, or poll word. Outlined cold so the two arming
   * entries keep zero string assembly on the hot path.
   */
  private static IllegalStateException refuseLimitCarrier(String entry, Object[] args) {
    Object carrier = args.length >= 1 ? args[0] : null;
    String desc = carrier == null ? "null" : carrier.getClass().getName();
    return new IllegalStateException(
        "REFUSED: ".concat(entry).concat(" of unresolvable ThreadId# carrier ").concat(desc));
  }

  /**
   * Generic FFM downcall entrypoint for opt-in user C FFI (`-Dghcjvm.allowUserFfi=true`).
   * {@code sig} has the form {@code "arg1,arg2->res"} (e.g. {@code "double->double"} or
   * {@code "addr,int32->void"}).
   */
  // W297 failedDoing messages (native segments; the C helper writes a
  // char* the caller peeks immediately, so a static image suffices).
  private static final java.lang.foreign.MemorySegment RIP_FAIL_SPAWN =
      ripFailMessage("runInteractiveProcess: spawn failed");
  // Bare failed-step name for the shared-spawn failure only: the Haskell
  // caller composes its IOException location as "<fun>: <failed_doing>",
  // so a missing program must read "exec" here (composed location
  // "rawSystem: exec: ..."), never the prefixed RIP_FAIL_SPAWN sentence
  // above. That sentence stays exact for the non-exec failures that
  // share RIP_FAIL_SPAWN (empty argv, pipe creation, /dev/null open):
  // none of them reached an exec attempt. Limitation: the shared spawn
  // legs answer only handle+errno, so an invalid cwd (validateSpawn
  // ENOENT/ENOTDIR, or a child addchdir failure reported as the
  // posix_spawnp rc) is indistinguishable here from a missing program
  // and also publishes "exec"; the pinned C contract labels those
  // "chdir" (fork leg) / "posix_spawnp" (posix_spawn leg). errno is
  // preserved exactly either way; separating the label needs a step
  // discriminator from DirectoryAndProcessOps, outside this cell split.
  private static final java.lang.foreign.MemorySegment RIP_FAIL_EXEC =
      ripFailMessage("exec");
  private static final java.lang.foreign.MemorySegment RIP_FAIL_GROUP =
      ripFailMessage("runInteractiveProcess: child group/user unsupported");
  private static final java.lang.foreign.MemorySegment RIP_FAIL_ENV =
      ripFailMessage("runInteractiveProcess: env with redirected stdio unsupported");
  private static final java.lang.foreign.MemorySegment RIP_FAIL_FD =
      ripFailMessage("runInteractiveProcess: bad fd");
  private static final java.lang.foreign.MemorySegment RIP_FAIL_FLAGS =
      ripFailMessage("runInteractiveProcess: unsupported flags");

  private static java.lang.foreign.MemorySegment ripFailMessage(String text) {
    byte[] bytes = (text + "\0").getBytes(java.nio.charset.StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(bytes.length);
    java.lang.foreign.MemorySegment mem = seg.segment().reinterpret(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      mem.set(java.lang.foreign.ValueLayout.JAVA_BYTE, i, bytes[i]);
    }
    return mem;
  }

  /** W297: sleep(3) semantics — unslept whole seconds (ceil), 0 on completion. */
  private static long sleepSeconds(long secs) {
    if (secs <= 0L) {
      return 0L;
    }
    long deadline = System.nanoTime() + secs * 1_000_000_000L;
    if (deadline < 0L) {
      deadline = Long.MAX_VALUE;
    }
    while (true) {
      long remainingNs = deadline - System.nanoTime();
      if (remainingNs <= 0L) {
        return 0L;
      }
      try {
        Thread.sleep(remainingNs / 1_000_000L, (int) (remainingNs % 1_000_000L));
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        long left = deadline - System.nanoTime();
        return left <= 0L ? 0L : Math.min(secs, (left + 999_999_999L) / 1_000_000_000L);
      }
    }
  }

  /** W297: bounded C-string read at a native address (fail closed). */
  private static String ripCStringAt(long address) {
    java.lang.foreign.MemorySegment mem =
        java.lang.foreign.MemorySegment.ofAddress(address).reinterpret(Long.MAX_VALUE);
    java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();
    for (long i = 0L; i < 16384L; i++) {
      byte b = mem.get(java.lang.foreign.ValueLayout.JAVA_BYTE, i);
      if (b == 0) {
        return out.toString(java.nio.charset.StandardCharsets.UTF_8);
      }
      out.write(b);
    }
    throw new IllegalStateException("REFUSED: runInteractiveProcess C string over 16384 bytes");
  }

  /** W297: CString-array read; null pointer -> null; unbounded arrays refuse. */
  private static java.util.List<String> ripStringArray(Object arg) {
    if (arg == null) {
      return null;
    }
    long base = toNativeAddress(arg).address();
    if (base == 0L) {
      return null;
    }
    java.lang.foreign.MemorySegment arr =
        java.lang.foreign.MemorySegment.ofAddress(base).reinterpret(Long.MAX_VALUE);
    java.util.List<String> out = new java.util.ArrayList<>();
    for (int i = 0; i < 4096; i++) {
      long ptr = arr.get(java.lang.foreign.ValueLayout.JAVA_LONG, (long) i * 8L);
      if (ptr == 0L) {
        return out;
      }
      out.add(ripCStringAt(ptr));
    }
    throw new IllegalStateException("REFUSED: runInteractiveProcess array over 4096 entries");
  }

  private static String ripCStringArg(Object arg) {
    if (arg == null || toNativeAddress(arg).address() == 0L) {
      return null;
    }
    if (arg instanceof Addr a
        && (a.profile() == Addr.Profile.STATIC || a.profile() == Addr.Profile.NATIVE)) {
      return readCStringArg(arg);
    }
    return ripCStringAt(toNativeAddress(arg).address());
  }

  private static void ripWriteInt32(Object arg, int value) {
    toNativeAddress(arg).reinterpret(4)
        .set(java.lang.foreign.ValueLayout.JAVA_INT, 0L, value);
  }

  private static long ripFail(Object failedDoingArg, java.lang.foreign.MemorySegment msg) {
    if (failedDoingArg != null) {
      toNativeAddress(failedDoingArg).reinterpret(8)
          .set(java.lang.foreign.ValueLayout.JAVA_LONG, 0L, msg.address());
    }
    return DirectoryAndProcessOps.INVALID_HANDLE;
  }

  private static int ripDevNullFd() {
    byte[] bytes = "/dev/null\0".getBytes(java.nio.charset.StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(bytes.length);
    java.lang.foreign.MemorySegment mem = seg.segment().reinterpret(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      mem.set(java.lang.foreign.ValueLayout.JAVA_BYTE, i, bytes[i]);
    }
    return PosixFdOps.open(Addr.box(seg, 0L), 2L, 0L); // O_RDWR
  }

  /**
   * W297: the {@code runInteractiveProcess} C helper
   * ({@code process-1.6.26.1} {@code System.Process.Posix}): argv and
   * env are null-terminated C-string arrays (null envp = inherit), cwd
   * a nullable C string, stream fds {@code -1} = create pipe (parent
   * end written through the out-pointer), {@code -2} = /dev/null,
   * {@code >=0} = dup onto the child's standard stream. Returns the
   * process handle (PHANDLE) or -1 with {@code *pFailedDoing} set.
   * Child group/user pointers and env-with-redirected-stdio fail
   * closed (no spawn leg combines them); flag bits outside the
   * pinned six (0x3f, as in {@code PosixSpawnOps}) refuse fail-closed
   * before any pipe is created. Within that word only the pinned
   * close-fds bit 0x1 is consumed (threaded to the spawn legs
   * below); the remaining in-range bits stay advisory on this
   * legacy leg (posix_spawn resets caught signals regardless).
   */
  private static long runInteractiveProcess(Object[] args) {
    if (args == null || args.length < 13) {
      throw new IllegalStateException("REFUSED: runInteractiveProcess needs 13 args");
    }
    Object failedDoing = args[12];
    java.util.List<String> argvList = ripStringArray(args[0]);
    if (argvList == null || argvList.isEmpty()) {
      return ripFail(failedDoing, RIP_FAIL_SPAWN);
    }
    String[] argv = argvList.toArray(new String[0]);
    String cwd = ripCStringArg(args[1]);
    java.util.Map<String, String> env = null;
    java.util.List<String> envList = ripStringArray(args[2]);
    if (envList != null) {
      env = new java.util.LinkedHashMap<>();
      for (String e : envList) {
        int eq = e.indexOf('=');
        if (eq < 0) {
          return ripFail(failedDoing, RIP_FAIL_ENV);
        }
        env.put(e.substring(0, eq), e.substring(eq + 1));
      }
    }
    if (toNativeAddress(args[9]).address() != 0L
        || toNativeAddress(args[10]).address() != 0L) {
      return ripFail(failedDoing, RIP_FAIL_GROUP);
    }
    int inFd = (int) toLong(args[3]);
    int outFd = (int) toLong(args[4]);
    int errFd = (int) toLong(args[5]);
    if (inFd < -2 || outFd < -2 || errFd < -2) {
      return ripFail(failedDoing, RIP_FAIL_FD);
    }
    boolean inheritAll = inFd == 0 && outFd == 1 && errFd == 2;
    boolean devNullAll = inFd == -2 && outFd == -2 && errFd == -2;
    if (env != null && !inheritAll && !devNullAll) {
      return ripFail(failedDoing, RIP_FAIL_ENV);
    }
    // Operand 11 is the pinned flags word: bits outside the pinned
    // six (0x3f) refuse fail-closed BEFORE any pipe is created,
    // mirroring PosixSpawnOps; the 0x1 close-fds bit is threaded
    // to the spawn legs below, the remaining in-range bits stay
    // advisory on this legacy leg.
    long flagsWord = toLong(args[11]);
    if ((flagsWord & ~0x3fL) != 0L) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return ripFail(failedDoing, RIP_FAIL_FLAGS);
    }
    boolean closeFds = (flagsWord & 0x01L) != 0L;
    // Resolve child fds: pipes we create close in the parent after spawn.
    int[] child = {inFd, outFd, errFd};
    int[] parentEnds = {-1, -1, -1};
    java.util.List<Integer> closeAfter = new java.util.ArrayList<>();
    // Internal spawn mechanics: BOTH ends of every pipe created
    // below plus the private /dev/null fd. PosixFdOps.pipe() here is
    // pipe2 with flags 0 (no O_CLOEXEC), so PosixFdTable mirrors
    // both ends as recorded-open guest fds; without this set the
    // close_fds=False spawn leg would inherit the parent ends --
    // the child would hold its own stdin write end open and hang
    // on itself waiting for EOF -- and would skip the child ends
    // as stdio sources, leaking the raw pipe aliases >= 3.
    // Incarnation-captured at creation (see PosixSpawnOps): the
    // spawn leg revalidates under the lifecycle lock.
    java.util.Map<Integer, Long> internalFds = new java.util.HashMap<>();
    // Parent pipe ends are published to the caller only on spawn
    // success below; on every failure return they stay ours and
    // the finally closes them (previously they leaked recorded).
    boolean published = false;
    try {
      for (int s = 0; s < 3; s++) {
        if (child[s] == -1) {
          Addr pair = Addr.box(new NativeSegment(8), 0L);
          if (PosixFdOps.pipe(pair) != 0) {
            return ripFail(failedDoing, RIP_FAIL_SPAWN);
          }
          java.lang.foreign.MemorySegment mem = toNativeAddress(pair).reinterpret(8);
          int r = mem.get(java.lang.foreign.ValueLayout.JAVA_INT, 0L);
          int w = mem.get(java.lang.foreign.ValueLayout.JAVA_INT, 4L);
          // stdin: child reads r, parent writes w. stdout/stderr: swap.
          child[s] = s == 0 ? r : w;
          parentEnds[s] = s == 0 ? w : r;
          closeAfter.add(child[s]);
          internalFds.put(Integer.valueOf(r),
              Long.valueOf(PosixFdTable.incarnationOf(r)));
          internalFds.put(Integer.valueOf(w),
              Long.valueOf(PosixFdTable.incarnationOf(w)));
        } else if (child[s] == -2) {
          int dn = ripDevNullFd();
          if (dn < 0) {
            return ripFail(failedDoing, RIP_FAIL_SPAWN);
          }
          child[s] = dn;
          closeAfter.add(dn);
          internalFds.put(Integer.valueOf(dn),
              Long.valueOf(PosixFdTable.incarnationOf(dn)));
        }
      }
      long handle;
      if (env != null && devNullAll) {
        // Route through the internal-aware leg with the /dev/null
        // fds as explicit stdio sources: their dup2 copies land
        // and the raw numbers are internal (default-closed on
        // Darwin, addclosed on the fallback). The previous
        // spawnProcess leg took a fresh Set.of() internal set, so
        // these recorded non-CLOEXEC fds leaked into the child at
        // their raw numbers under close_fds=false.
        handle = DirectoryAndProcessOps.spawnProcessFdFlags(
            argv, cwd, child[0], child[1], child[2], env, false, false,
            closeFds, internalFds);
      } else if (env != null) {
        handle = DirectoryAndProcessOps.spawnProcessInherit(argv, cwd, env, closeFds);
      } else if (closeFds) {
        handle = DirectoryAndProcessOps.spawnProcessFd(argv, cwd, child[0], child[1], child[2]);
      } else {
        handle = DirectoryAndProcessOps.spawnProcessFdFlags(
            argv, cwd, child[0], child[1], child[2], env, false, false, false,
            internalFds);
      }
      if (handle == DirectoryAndProcessOps.INVALID_HANDLE) {
        return ripFail(failedDoing, RIP_FAIL_EXEC);
      }
      for (int s = 0; s < 3; s++) {
        ripWriteInt32(args[6 + s], parentEnds[s]);
      }
      published = true;
      return handle;
    } finally {
      if (!published) {
        for (int fd : parentEnds) {
          if (fd >= 0) {
            try {
              PosixFdOps.close(fd);
            } catch (RuntimeException ignored) {
              // Parent-copy close is best-effort on the failure path.
            }
          }
        }
      }
      for (int fd : closeAfter) {
        try {
          PosixFdOps.close(fd);
        } catch (RuntimeException ignored) {
          // Parent-copy close is best-effort (child already dup2'd it).
        }
      }
    }
  }

  public static Object invokeForeign(String symbol, String sig, Object[] args) {
    ensureUserStubsPublished();
    String cleanSym = cleanSymbolName(symbol);
    // P2-3: fd-ordering foreign calls (including intercepted ones) drain
    // pending C stdio BEFORE executing.
    if (isFdOrderingSymbol(symbol) || isFdOrderingSymbol(cleanSym)) {
      flushCStdioIfNeeded();
    }
    switch (cleanSym) {
      case "rts_getThreadId" -> {
        return rtsGetThreadIdFast(args.length >= 1 ? args[0] : null);
      }
      case "cmp_thread" -> {
        return cmpThreadFast(
            args.length >= 1 ? args[0] : null, args.length >= 2 ? args[1] : null);
      }
      case "eq_thread" -> {
        return eqThreadFast(
            args.length >= 1 ? args[0] : null, args.length >= 2 ? args[1] : null);
      }
      case "rts_enableThreadAllocationLimit" -> {
        // Wave 19 Track 4: arming the allocation limit ends unbounded
        // speculation BEFORE the flag lands, so the limit trip is observed
        // promptly even by loops that skipped fuel checks while valid.
        RtsSwitchPoints.invalidateSingleFiberUnbounded();
        if (args.length >= 1 && args[0] instanceof ThreadId tid
            && setThreadAllocLimit(tid, true)) {
          // Applied under RtsLock (See Note [ThreadId Holder Check/Use
          // Atomicity] in ThreadLabelOps).
        } else if (args.length >= 1 && args[0] instanceof Fiber f) {
          f.allocLimitEnabled = true;
          f.refreshPollFlags();
        } else {
          // See Note [Limit-carrier fail-closed arming].
          throw refuseLimitCarrier("rts_enableThreadAllocationLimit", args);
        }
        return null;
      }
      case "rts_disableThreadAllocationLimit" -> {
        if (args.length >= 1 && args[0] instanceof ThreadId tid
            && setThreadAllocLimit(tid, false)) {
          // Applied under RtsLock (See Note [ThreadId Holder Check/Use
          // Atomicity] in ThreadLabelOps).
        } else if (args.length >= 1 && args[0] instanceof Fiber f) {
          f.allocLimitEnabled = false;
          f.refreshPollFlags();
        } else {
          // See Note [Limit-carrier fail-closed arming].
          throw refuseLimitCarrier("rts_disableThreadAllocationLimit", args);
        }
        return null;
      }
      case "getNumberOfProcessors" -> {
        return 1L;
      }
      case "setNumCapabilities" -> {
        return null;
      }
      case "sleep" -> {
        // W297: unix sleep(3) (CUInt seconds in, unslept seconds out).
        long secs = args.length >= 1 ? toLong(args[0]) : 0L;
        return sleepSeconds(secs);
      }
      case "pipe" -> {
        // W297: bare pipe(2) (PosixFdOps.pipe leg; pair at the Addr).
        if (!(args.length >= 1 && args[0] instanceof Addr pipeAddr)) {
          throw new IllegalStateException("REFUSED: pipe needs an Addr fd pair");
        }
        return (long) PosixFdOps.pipe(pipeAddr);
      }
      case "openat" -> {
        // W298: openat(2) through the frozen-candidate PosixFdOps binding
        // (never the generic defaultLookup plan): (dirfd, path, flags, mode).
        if (!(args.length >= 3 && args[0] instanceof Number odir
            && args[1] instanceof Addr opath && args[2] instanceof Number oflags)) {
          throw new IllegalStateException("REFUSED: openat needs (dirfd, path Addr, flags)");
        }
        long omode = args.length >= 4 && args[3] instanceof Number om ? om.longValue() : 0L;
        return (long) PosixFdOps.openat(odir.longValue(), opath, oflags.longValue(), omode);
      }
      case "mkfifo" -> {
        // W298: mkfifo(2) through PosixFdOps (path Addr, mode).
        if (!(args.length >= 2 && args[0] instanceof Addr mpath
            && args[1] instanceof Number mmode)) {
          throw new IllegalStateException("REFUSED: mkfifo needs (path Addr, mode)");
        }
        return (long) PosixFdOps.mkfifo(mpath, mmode.longValue());
      }
      case "write" -> {
        // W298: write(2) on a NATIVE buffer rides the PosixFdOps binding
        // (buffered-stdout/ordering discipline included); any other
        // carrier shape falls through to the generic plan below, exactly
        // as before (never a silent drop).
        if (args.length >= 3 && args[0] instanceof Number wfd && args[1] instanceof Addr wbuf
            && args[2] instanceof Number wcount
            && wbuf.profile() == Addr.Profile.NATIVE) {
          return PosixFdOps.write(wfd.longValue(), wbuf, wcount.longValue());
        }
      }
      case "_NSGetExecutablePath" -> {
        // W298: Darwin executable-path row through PosixFdOps (frozen
        // PosixLibcLookup candidates only, never defaultLookup).
        if (!(args.length >= 2 && args[0] instanceof Addr ebuf
            && args[1] instanceof Addr esz)) {
          throw new IllegalStateException(
              "REFUSED: _NSGetExecutablePath needs (buf Addr, bufsize Addr)");
        }
        return (long) PosixFdOps.executablePath(ebuf, esz);
      }
      case "performGC_" -> {
        // W297 alias row: advisory GC record (Weak.performGc is the
        // suspending Codegen leg; this boxed path only records).
        RtsErrorAndMonadOps.performGC();
        return null;
      }
      case "runInteractiveProcess" -> {
        // W297: createProcess C helper (see runInteractiveProcess below).
        return runInteractiveProcess(args);
      }
      case "lockFile" -> {
        // D-129: real in-process lock tracking (mkFD regular-file branch).
        int fd = args.length >= 1 && args[0] instanceof Number n ? n.intValue() : 0;
        long dev =
            args.length >= 2 && args[1] instanceof Number n
                ? n.longValue()
                : (long) fd;
        long ino =
            args.length >= 3 && args[2] instanceof Number n
                ? n.longValue()
                : (long) fd;
        int forWriting =
            args.length >= 4 && args[3] instanceof Number n ? n.intValue() : 0;
        return (long) PosixFdTable.lockFile(fd, dev, ino, forWriting);
      }
      case "unlockFile" -> {
        long id =
            args.length >= 1 && args[0] instanceof Number n ? n.longValue() : 0L;
        return (long) PosixFdTable.unlockFile(id);
      }
      case "__hscore_bufsiz" -> {
        // D-151: the pinned per-platform BUFSIZ, not the Darwin literal.
        return PosixTermOps.bufsiz();
      }
      case "__hscore_f_getfl" -> {
        return 3L;
      }
      case "__hscore_f_setfl" -> {
        return 4L;
      }
      case "__hscore_f_setfd" -> {
        return 2L;
      }
      case "__hscore_fd_cloexec" -> {
        return 1L;
      }
      case "__hscore_sizeof_stat" -> {
        return PosixTermOps.sizeofStat();
      }
      case "__hscore_st_dev" -> {
        return (long)
            toNativeAddress(args[0])
                .reinterpret(144)
                .get(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0);
      }
      case "__hscore_st_mode" -> {
        // D-151: the pinned per-platform st_mode (u16 @ 4 on Darwin, u32 @
        // 24/16 on Linux), with the same owner/span refusals as st_mtime.
        if (!(args.length >= 1 && args[0] instanceof Addr statModeAddr)) {
          throw new IllegalStateException("REFUSED: __hscore_st_mode needs a native Addr");
        }
        return (long) PosixTermOps.statMode(statModeAddr);
      }
      case "__hscore_st_ino" -> {
        return toNativeAddress(args[0])
            .reinterpret(144)
            .get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 8);
      }
      case "__hscore_st_mtime" -> {
        // D-130: same owner/span refusals as statSize/statMode: a pure
        // token, static string, or short buffer refuses instead of reading
        // past the owner.
        if (!(args.length >= 1 && args[0] instanceof Addr statAddr)) {
          throw new IllegalStateException("REFUSED: __hscore_st_mtime needs a native Addr");
        }
        return PosixTermOps.statMtime(statAddr);
      }
      case "__hscore_st_size" -> {
        // D-151: the pinned per-platform st_size (i64 @ 96 on Darwin, @ 48
        // on Linux), with the same owner/span refusals as st_mtime.
        if (!(args.length >= 1 && args[0] instanceof Addr statSizeAddr)) {
          throw new IllegalStateException("REFUSED: __hscore_st_size needs a native Addr");
        }
        return PosixTermOps.statSize(statSizeAddr);
      }
      case "__hscore_get_errno" -> {
        // D-052: one cell — the admitted row reads DeviceErrno, so the
        // user-FFI row must too; the native cell is synced on set/capture.
        return (long) DeviceErrno.get();
      }
      case "__hscore_set_errno" -> {
        // D-052: publish to both cells so the admitted get_errno row and
        // C code reading errno observe the same value.
        int val = (int) ((Number) args[0]).longValue();
        DeviceErrno.set(val);
        setNativeErrno(val);
        return null;
      }
      case "__hscore_open" -> {
        // W298: the __hscore_open wrapper row (HsBase.h: open(2)) rides the
        // frozen-candidate PosixFdOps.open binding on the native-path
        // shape; any other carrier shape keeps the legacy generic "open"
        // plan below (never a silent drop, never a defaultLookup bypass
        // on the pinned shape).
        if (args.length >= 3 && args[0] instanceof Addr hpath
            && args[1] instanceof Number hflags && args[2] instanceof Number hmode
            && hpath.profile() == Addr.Profile.NATIVE) {
          return (long) PosixFdOps.open(hpath, hflags.longValue(), hmode.longValue());
        }
        symbol = cleanSym = "open";
      }
      case "__hscore_fstat" -> symbol = cleanSym = "fstat";
      case "__hscore_stat" -> symbol = cleanSym = "stat";
      case "__hscore_lstat" -> symbol = cleanSym = "lstat";
      case "__hscore_ftruncate" -> symbol = cleanSym = "ftruncate";
      case "__hscore_o_nonblock" -> {
        return (long) PosixSignalOps.oNonblock();
      }
      case "__hscore_o_rdonly" -> {
        return 0L;
      }
      case "__hscore_o_wronly" -> {
        return 1L;
      }
      case "__hscore_o_rdwr" -> {
        return 2L;
      }
      case "__hscore_o_append" -> {
        return (long) PosixSignalOps.oAppend();
      }
      case "__hscore_o_creat" -> {
        return (long) PosixSignalOps.oCreat();
      }
      case "__hscore_o_trunc" -> {
        return (long) PosixSignalOps.oTrunc();
      }
      case "__hscore_o_excl" -> {
        return (long) PosixSignalOps.oExcl();
      }
      case "__hscore_o_noctty" -> {
        return (long) PosixSignalOps.oNoctty();
      }
      case "__hscore_o_binary" -> {
        return 0L;
      }
      // w275: remaining __hscore_o_* consts resolve through the pinned
      // PosixOpenFlags table (platform-absent flags refuse closed there).
      case "__hscore_o_nofollow", "__hscore_o_directory", "__hscore_o_cloexec",
          "__hscore_o_sync", "__hscore_o_dsync", "__hscore_o_rsync",
          "__hscore_o_async", "__hscore_o_direct", "__hscore_o_noatime",
          "__hscore_o_largefile", "__hscore_o_path", "__hscore_o_tmpfile",
          "__hscore_o_accmode" -> {
        return (long) PosixOpenFlags.lookupConstant(cleanSym);
      }
      case "rts_isThreaded" -> {
        return 1L;
      }
      case "rintDouble" -> {
        double v = Double.longBitsToDouble(((Number) args[0]).longValue());
        return Double.doubleToRawLongBits(Math.rint(v));
      }
      case "rintFloat" -> {
        float v = Float.intBitsToFloat((int) ((Number) args[0]).longValue());
        return (long) Float.floatToRawIntBits((float) Math.rint(v)) & 0xffffffffL;
      }
      case "debugBelch2" -> {
        // Delegate to the byte-exact ErrorBelchOps leg (rtsDebugMsgFn:
        // verbatim bytes, no prefix/LF; it also drains buffered C stdio
        // first). The former naive "%s" string replace diverged on
        // width/precision/%%/literal/numeric formats and non-UTF-8 bytes.
        if (args.length < 2) {
          throw new IllegalStateException(
              "REFUSED: debugBelch2 needs (format Addr, message Addr)");
        }
        ErrorBelchOps.debugBelch2(null, args[0], args[1]);
        return null;
      }
      case "createAdjustor" -> {
        Object hptr = args.length >= 4 ? args[1] : args[0];
        Object typeStrArg = args.length >= 4 ? args[3] : args[2];
        return createAdjustorStub(hptr, typeStrArg);
      }
      case "<wrapper>", "wrapper" -> {
        return createWrapperStub(sig, args);
      }
      case "freeHaskellFunctionPtr" -> {
        if (args.length >= 1 && args[0] instanceof Addr fp) {
          freeAdjustorStub(fp);
        }
        return null;
      }
      case "hs_spt_insert" -> {
        // W298: hs_spt_insert(key, data) — key points at the 16-byte
        // fingerprint (w0, w1); data is the StaticPtr closure identity
        // (a MANAGED anchor inverting via HeapAddrOps.toValue, or the
        // carrier itself). Registration rides the clean StablePtrOps
        // helper (first wins; Con referents bridge into STATIC_PTR_TABLE
        // below, see StableTable.registerStaticPtr).
        if (!(args.length >= 2 && args[0] instanceof Addr ikey)) {
          throw new IllegalStateException("REFUSED: hs_spt_insert needs (key Addr, data)");
        }
        java.lang.foreign.MemorySegment ikeyMem = toNativeAddress(ikey).reinterpret(16);
        long iw0 = ikeyMem.get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 0);
        long iw1 = ikeyMem.get(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 8);
        Object idata = args[1];
        Object iref = idata instanceof Addr iaddr
            ? HeapAddrOps.toValue(iaddr)
            : idata;
        if (iref == null) {
          throw new IllegalStateException("REFUSED: hs_spt_insert on null data");
        }
        StablePtrOps.hsSptInsert(iw0, iw1, iref);
        return null;
      }
      case "hs_spt_lookup" -> {
        // GHC.Internal.StaticPtr.unsafeLookupStaticPtr: one addr arg, a
        // Ptr Word64 over two words (w0, w1); delegated to the direct
        // StaticPtrOps leg (see StaticPtrOps for the exact ABI: hit ->
        // HeapAddrOps identity addr, miss/null -> null addr).
        if (args.length < 1) {
          return Addr.nullAddr();
        }
        if (!(args[0] instanceof Addr keyAddr)) {
          throw new IllegalStateException("REFUSED: hs_spt_lookup needs an Addr key");
        }
        return StaticPtrOps.hsSptLookup(keyAddr);
      }
      case "hs_spt_key_count" -> {
        // Union of the live Con table and the deterministic StableTable
        // backing (StaticPtrOps.hsSptKeyCount; bridged Con keys once).
        return (long) StaticPtrOps.hsSptKeyCount();
      }
      case "hs_spt_keys" -> {
        // (Ptr a, CInt maxCount): write up to max stable per-key addresses
        // (See Note [SPT key images], StaticPtrOps.hsSptKeys); return count.
        if (args.length < 2) {
          return 0L;
        }
        if (!(args[0] instanceof Addr outAddr)) {
          throw new IllegalStateException("REFUSED: hs_spt_keys needs an Addr out array");
        }
        return (long) StaticPtrOps.hsSptKeys(outAddr, (int) toLong(args[1]));
      }
      case "hs_try_putmvar" -> {
        // Downcall shape (int cap, HsStablePtr sp); RTS takes ownership of
        // the StablePtr and frees it after the non-blocking tryPut of ().
        long cap = args.length >= 1 && args[0] instanceof Number n ? n.longValue() : 0L;
        long spId = 0L;
        if (args.length >= 2) {
          Object spArg = args[1];
          if (spArg instanceof StableTable.StablePtr sp) {
            spId = sp.id;
          } else if (spArg instanceof Number n) {
            spId = n.longValue();
          } else if (spArg != null) {
            spId = toNativeAddress(spArg).address();
          }
        }
        hsTryPutMvarUpcall((int) cap, spId);
        return null;
      }
      default -> {}
    }
    // D-072: plan probe BEFORE the signature split products, so a cached
    // downcall skips splitting, array allocations, symbol resolution, and
    // descriptor/handle construction on every call.
    boolean isDynamic = "<dynamic>".equals(symbol);
    DowncallKey planKey = isDynamic ? null : new DowncallKey(cleanSym, sig);
    DowncallPlan cachedPlan = planKey == null ? null : DOWNCALL_PLANS.get(planKey);
    final DowncallPlan selectedPlan;
    if (cachedPlan != null) {
      selectedPlan = cachedPlan;
    } else if (!isDynamic) {
      StaticPlan sp = staticPlanFor(symbol, cleanSym, sig);
      if (sp.plan() == null) {
        Object exportClosure = lookupForeignExport(cleanSym);
        if (exportClosure != null) {
          return invokeForeignExport(exportClosure, sp.rawArgReps(), 0, sp.resRep(), args);
        }
        throw new IllegalStateException("REFUSED: unresolved C symbol " + cleanSym);
      }
      selectedPlan = sp.plan();
    } else {
      // This branch serves <dynamic> only (static misses resolve through
      // staticPlanFor above): the target address comes from args[0], the handle
      // is never cached, and the constants below equal the old dynamic values
      // (isCapiPrintf is false and varargStart is 1 for "<dynamic>").
      // See Note [Dynamic FFI signature shapes] in FfiNative: both the
      // compiled lane-0 spelling and the bootstrap C-lanes-only spelling
      // normalize to a FunPtr lane 0 here; arity mismatches refuse.
      FfiNative.DynamicSig dynSig =
          FfiNative.parseDynamicSig(sig, args == null ? 0 : args.length);
      String[] rawArgReps = dynSig.rawArgReps();
      String resRep = dynSig.resRep();
      int startIdx = 1;
      int arity = rawArgReps.length - startIdx;
      boolean isCapiPrintf = false;
      int varargStart = 1;
      String[] effReps = new String[arity];
      int[] gp = new int[arity];
      {
        int gpCount = 0;
        for (int i = 0; i < arity; i++) {
          String rep = rawArgReps[startIdx + i];
          effReps[i] = rep;
          boolean isFp = "float".equals(rep) || "double".equals(rep);
          gp[i] = isFp ? -1 : gpCount++;
        }
      }
      boolean ptrArgs = false;
      for (int i = 0; i < arity; i++) {
        String rep = rawArgReps[startIdx + i];
        if ("addr".equals(rep) || "unlifted".equals(rep)) {
          ptrArgs = true;
          break;
        }
      }
      java.lang.foreign.Linker linker = java.lang.foreign.Linker.nativeLinker();
      if (args[0] instanceof Addr dynTarget) {
        refuseInertAddr(dynTarget, "<dynamic>");
      }
      java.lang.foreign.MemorySegment targetSeg = FfiNative.targetSegment(args[0]);
      if (targetSeg.address() == 0L) {
        // Fail closed with the RTS refusal dialect, never the FFM
        // downcallHandle IllegalArgumentException for a NULL segment.
        throw new IllegalStateException("REFUSED: <dynamic> call through a null function pointer");
      }
      AdjustorEntry adj = ADJUSTOR_MAP.get(targetSeg.address());
      if (adj != null) {
        // Weak237: a stamped handle of an older generation at this reused
        // raw address must not invoke the new registration's closure.
        WrapperProvenance stamped =
            args[0] instanceof Addr target ? wrapperProvenanceOf(target) : null;
        if (stamped != null && stamped.registrationId() != adj.registrationId()) {
          throw new IllegalStateException(
              "REFUSED: <dynamic> call through a stale wrapper FunPtr"
                  + " (registration identity mismatch)");
        }
        return invokeForeignExport(
            StablePtrOps.deRef(adj.hptr()), rawArgReps, startIdx, resRep, args);
      }
      if (args[0] instanceof Addr target && wrapperProvenanceOf(target) != null) {
        // Stamped-but-released wrapper: never a generic downcall fallback.
        throw new IllegalStateException(
            "REFUSED: <dynamic> call through a stale wrapper FunPtr"
                + " (released before call)");
      }
      java.lang.foreign.MemoryLayout[] paramLayouts = new java.lang.foreign.MemoryLayout[arity];
      for (int i = 0; i < arity; i++) {
        paramLayouts[i] = layoutForRep(effReps[i], gp[i]);
      }
      java.lang.foreign.FunctionDescriptor desc =
          "void".equals(resRep)
              ? java.lang.foreign.FunctionDescriptor.ofVoid(paramLayouts)
              : java.lang.foreign.FunctionDescriptor.of(layoutForRep(resRep, -1), paramLayouts);
      // W11-8 (P1-2): dynamic function-pointer targets (raw addresses,
      // upcall stubs) always use the plain transition: allowCritical is
      // identically false here, so critical(false) is never attempted.
      java.lang.invoke.MethodHandle fresh =
          linker.downcallHandle(targetSeg, desc, CAPTURE_ERRNO);
      selectedPlan =
          new DowncallPlan(
              fresh,
              spreaderFor(fresh, arity),
              resRep,
              rawArgReps,
              startIdx,
              arity,
              isCapiPrintf,
              ptrArgs,
              varargStart,
              gp,
              null,
              null,
              null,
              null,
              null,
              null,
              null,
              wordResMaskFor(resRep),
              symbol,
              cleanSym,
              isFdOrderingSymbol(symbol) || isFdOrderingSymbol(cleanSym),
              false,
              false,
              new CriticalHeapLink(),
              false,
              true,
              false,
              false,
              null,
              0);
    }
    return executePlan(selectedPlan, symbol, cleanSym, args);
  }

  /**
   * Execute a resolved downcall plan: argument conversion (with INV-FFI-002
   * lifetime roots for pointer arguments), errno publish/capture (D-052/F4),
   * the pre-computed exact-spreader call (WT-1B), libc-heap result wrapping,
   * and result conversion. Shared by {@link #invokeForeign} and {@link
   * #invokeForeignPlan}, so both entry points have identical borrow/lease/errno
   * semantics.
   */
  private static Object executePlan(
      DowncallPlan plan, String symbol, String cleanSym, Object[] args) {
    return executePlan(
        plan, symbol, cleanSym, args,
        isFdOrderingSymbol(symbol) || isFdOrderingSymbol(cleanSym));
  }

  /**
   * WT-8-5: execute a resolved downcall plan with a precomputed fd-ordering
   * bit. The bound-symbol {@link #invokeForeignPlan} path passes {@code
   * plan.fdOrdering()} (zero per-call classification); every other entry
   * point delegates through the 4-argument overload above, which recomputes
   * the exact per-call check. All errno, C-stdout, borrow/lease, and result
   * semantics below are unchanged.
   */
  private static Object executePlan(
      DowncallPlan plan, String symbol, String cleanSym, Object[] args, boolean fdOrdering) {
    // W12-2: zero-pin/zero-copy bounded heap-ByteArray buffer fast path. Runs
    // before any fd drain or conversion; every gate failure misses without
    // side effects and the legacy path below runs bit-for-bit as before.
    if (!fdOrdering && plan.heapCriticalArmed()) {
      Object fast = tryCriticalHeapBuffer(plan, symbol, cleanSym, args);
      if (fast != HEAP_CRITICAL_MISS) {
        return fast;
      }
    }
    // W20-2: pure-Java memcmp/bcmp/memcpy/memmove/memset for genuine libc
    // symbols (strictly after the heap-critical path, so every Wave12
    // hit/fallback assertion still observes the critical transition first).
    // Any doubt misses to the legacy path bit-identically.
    if (!fdOrdering) {
      Object small = trySmallMemIntrinsic(plan, symbol, cleanSym, args);
      if (small != HEAP_CRITICAL_MISS) {
        return small;
      }
    }
    // P2-3: fd-ordering downcalls drain pending C stdio BEFORE executing.
    if (fdOrdering) {
      flushCStdioIfNeeded();
    }
    // P2-5: mark BEFORE the downcall so C code that prints and then
    // re-enters Haskell via an upcall is already dirty at upcall entry.
    // W20-2: verified leaves cannot touch FILE* stdio (proven
    // call/syscall/global-free), so both bumps are elided.
    if (plan.touchesStdio()) {
      markCStdioDirty();
    }
    // W29N: zero-alloc raw-addr+primitive fast path. Runs after the
    // heap-critical/small-mem early returns and the stdio pre-mark above, so
    // a miss falls through to the generic pointer path bit-for-bit as
    // before. The P2-5 pre-mark above already ran; the errno publish/capture
    // and post-mark below mirror the generic path exactly.
    if (!fdOrdering && !plan.heapCriticalArmed()) {
      Object rawPrim = tryRawAddrPrim(plan, symbol, args);
      if (rawPrim != RAW_PRIM_MISS) {
        return rawPrim;
      }
    }
    java.lang.invoke.MethodHandle spreaderMh = plan.spreaderMh();
    String resRep = plan.resRep();
    String[] rawArgReps = plan.rawArgReps();
    int startIdx = plan.startIdx();
    int arity = plan.arity();
    boolean isCapiPrintf = plan.isCapiPrintf();
    boolean hasPointerArgs = plan.hasPointerArgs();
    int varargStart = plan.varargStart();
    int[] gpIndices = plan.gpIndices();
    // WT-1B: the per-call conversion roots start null (the allocation-free
    // path assigns nothing) so the finally below keeps the exact master
    // behavior for the pointer path and skips it otherwise. W16-1: a
    // verified leaf handle takes no leading capture segment (segSlots 0),
    // so converted arguments pack from index 0 and no errno state exists.
    boolean leaf = plan.verifiedErrnoFreeLeaf();
    int segSlots = leaf ? 0 : 1;
    java.util.List<ByteArray> pinnedTemp = null;
    java.util.List<Object> keepAlive = null;
    final Object[] capturedArgs;
    try {
      if (!hasPointerArgs) {
        // WT-1B: allocation-free primitive path — no argument can
        // materialize a temporary owner (addr/unlifted reps are absent by
        // construction), so convertArgForRep never touches the conversion
        // lists and they stay null. Variadic promotions still apply per
        // argument, mirroring the pointer path below. Only the spreader
        // argument array itself is allocated per call.
        pinnedTemp = null;
        keepAlive = null;
        capturedArgs = new Object[arity + segSlots];
        for (int i = 0; i < arity; i++) {
          String rep = rawArgReps[startIdx + i];
          if (isCapiPrintf && i >= varargStart) {
            capturedArgs[i + segSlots] =
                switch (rep) {
                  case "int8" -> Integer.valueOf((byte) ((Number) args[startIdx + i]).longValue());
                  case "word8" ->
                      Integer.valueOf((int) (((Number) args[startIdx + i]).longValue() & 0xffL));
                  case "int16" ->
                      Integer.valueOf((short) ((Number) args[startIdx + i]).longValue());
                  case "word16" ->
                      Integer.valueOf((int) (((Number) args[startIdx + i]).longValue() & 0xffffL));
                  case "float" ->
                      Double.valueOf(
                          Float.intBitsToFloat((int) ((Number) args[startIdx + i]).longValue()));
                  default ->
                      convertArgForRep(
                          rep, gpIndices[i], args[startIdx + i], null, null, null);
                };
          } else {
            capturedArgs[i + segSlots] =
                convertArgForRep(
                    rawArgReps[startIdx + i], gpIndices[i], args[startIdx + i], null, null, null);
          }
        }
      } else {
        // W29N: lazy conversion roots — no eager ArrayList/IdentityHashMap.
        // Pure integer/word lanes never touch the lists, so a pointer-shaped
        // plan whose pointer lanes all miss to scalars (or whose conversion
        // throws first) allocates nothing here. The lists materialize on the
        // first addr/unlifted lane, before any pin, so the D-171 finally
        // below still unpins every ByteArray pinned before a later
        // argument's conversion throws. Converted lanes land directly in
        // the spreader argument vector (one array, no copy).
        java.util.List<ByteArray> pinned = null;
        // INV-FFI-002: every temporary owner materialized while converting
        // arguments (auto arenas, ephemeral buffers, pointer tables) stays
        // reachable through call completion; repeated references share one
        // materialization through aliases.
        java.util.List<Object> alive = null;
        java.util.IdentityHashMap<Object, java.lang.foreign.MemorySegment> aliases = null;
        capturedArgs = new Object[arity + segSlots];
        for (int i = 0; i < arity; i++) {
          String rep = rawArgReps[startIdx + i];
          if (("addr".equals(rep) || "unlifted".equals(rep)) && aliases == null) {
            pinned = new java.util.ArrayList<>();
            alive = new java.util.ArrayList<>();
            aliases = new java.util.IdentityHashMap<>();
            // D-171: publish BEFORE any pin so the finally below unpins
            // every ByteArray pinned before a later conversion throws.
            pinnedTemp = pinned;
            keepAlive = alive;
          }
          if (isCapiPrintf && i >= varargStart) {
            capturedArgs[i + segSlots] =
                switch (rep) {
                  case "int8" -> Integer.valueOf((byte) ((Number) args[startIdx + i]).longValue());
                  case "word8" ->
                      Integer.valueOf((int) (((Number) args[startIdx + i]).longValue() & 0xffL));
                  case "int16" ->
                      Integer.valueOf((short) ((Number) args[startIdx + i]).longValue());
                  case "word16" ->
                      Integer.valueOf((int) (((Number) args[startIdx + i]).longValue() & 0xffffL));
                  case "float" ->
                      Double.valueOf(
                          Float.intBitsToFloat((int) ((Number) args[startIdx + i]).longValue()));
                  default ->
                      convertArgForRep(
                          rep, gpIndices[i], args[startIdx + i], pinned, alive, aliases);
                };
          } else {
            capturedArgs[i + segSlots] =
                convertArgForRep(rep, gpIndices[i], args[startIdx + i], pinned, alive, aliases);
          }
        }
      }
      // D-052/F4: publish the Haskell errno to the native cell after
      // argument conversion — conversion can allocate native memory or touch
      // native errno — and immediately before the downcall, unconditionally
      // including zero, so C code reading errno observes the last
      // __hscore_set_errno. The capture segment leads the handle's parameter
      // list (F4), and native code fills it with the thread's errno
      // immediately after the target returns, so the read below observes the
      // call's errno without crossing the JVM boundary a second time.
      // Wave 10-5: single per-carrier FFI context; the pre-adapted
      // spreader handle is already per-call allocation-free (WT-1B), so the
      // only per-call array left is the spreader argument vector itself.
      // W16-1: a verified leaf skips the carrier lookup and the whole
      // errno publish/capture protocol (its handle has no capture segment
      // and its code provably never reads or writes errno).
      java.lang.foreign.MemorySegment errnoState = null;
      java.lang.foreign.MemorySegment errnoCell = null;
      // Slot 5 single-probe session: one stripe probe for publish+restore.
      // See Note [Single-probe carrier session] in DeviceErrno.
      Object errnoPin = null;
      if (!leaf) {
        Thread carrier = Thread.currentThread();
        CarrierFfiState ffi = fastCarrierState(carrier);
        errnoState = ffi.captureState;
        // See Note [Downcall errno session].
        errnoPin = errnoPinFor(carrier, ffi);
        int preErrno = DeviceErrno.pinnedGet(errnoPin);
        errnoCell = carrier.isVirtual() ? null : carrierErrnoCell(ffi);
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, preErrno);
        } else {
          setNativeErrno(preErrno);
        }
        capturedArgs[0] = errnoState;
      }
      // WT-1B: the pre-computed exact spreader replaces
      // mh.invokeWithArguments: no per-call MethodType or asSpreader build.
      Object res = spreaderMh.invokeExact(capturedArgs);
      // F4: read the captured cell — before any helper that might touch
      // errno, and regardless of return type or value (void, LONG_MAX, 0,
      // -1, null): void functions setting errno and strtol overflow would
      // otherwise be missed. WT-W6: mark C stdio dirty instead of
      // fflush(NULL) per call; the next Haskell output drains it.
      // P2-2: every downcall marks dirty — including fflush(stream),
      // which leaves the other stream buffered.
      if (!leaf) {
        int postErrno = (int) CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
        DeviceErrno.pinnedSet(errnoPin, postErrno);
        markCStdioDirty();
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, postErrno);
        } else {
          setNativeErrno(postErrno);
        }
      } // W20-2: verified leaves elide the post-call mark (touchesStdio
      // == false: proven call/syscall/global-free, cannot touch FILE*).
      // W29N: the libc-heap check is plan-time (no per-call
      // isLibcHeapAllocator/String.hashCode); non-allocator plans skip the
      // wrapper entirely.
      Object libcHeap =
          plan.libcHeapAllocator()
              ? wrapLibcHeapResult(cleanSym, resRep, res, args, startIdx)
              : null;
      Object conv =
          libcHeap != null ? libcHeap : convertResultForRep(resRep, res, args, startIdx, arity);
      // Slot 5: reuse the downcall session pin when the errno protocol ran
      // (verified leaves never pinned); identical cell, zero extra probe.
      Fiber curFiber = errnoPin != null ? DeviceErrno.pinnedGetBound(errnoPin) : DeviceErrno.getBound();
      if (curFiber != null
          && (curFiber.raised != null
              || (curFiber.scheduler != null && curFiber.scheduler.exitRequest != null))) {
        return conv;
      }
      return conv;
    } catch (Throwable t) {
      throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
    } finally {
      // WT-1B: null on the allocation-free path (nothing was pinned or
      // retained); the pointer path keeps the exact master behavior.
      if (pinnedTemp != null) {
        for (ByteArray ba : pinnedTemp) {
          try {
            ba.unpin();
          } catch (RuntimeException ignored) {
          }
        }
      }
      // No backing buffer or auto arena is collected before the native
      // call finishes.
      if (keepAlive != null) {
        java.lang.ref.Reference.reachabilityFence(keepAlive);
      }
    }
  }

  /**
   * P2 remediation (general FFI fast path): shared Phase 2/3 behind every
   * zero-alloc raw-addr+primitive downcall entry ({@link #tryRawAddrPrim},
   * {@link #invokeForeignPlanP1L}, {@link #invokeForeignPlanP2L}). Sticky
   * D-109/D-137 marks, the errno publish/capture protocol, the post-call
   * stdio mark, the unsigned-narrow mask, and the INV-FFI-002
   * reachability fences run exactly as the generic pointer path applies
   * them. Returns the masked call result ({@code 0L} for {@code void});
   * callers box it for the legacy {@code Object} contract or return it
   * directly on the unboxed entries.
   */
  private static long rawPrimInvoke(
      DowncallPlan plan,
      java.lang.invoke.MethodHandle mh,
      int arity,
      long a0,
      long a1,
      long a2,
      long a3,
      Object keepNs0,
      Object keepBase0,
      Object keepNs1,
      Object keepBase1,
      Object keepNs2,
      Object keepBase2,
      Object keepNs3,
      Object keepBase3,
      Object fenceExtra,
      String symbol) {
    // Phase 2: the hit path owns the call — sticky D-109/D-137 marks, exactly
    // as the generic path's toNativeAddress would apply them.
    if (keepNs0 != null) {
      try {
        ((NativeSegment) keepNs0).markNativeTouched();
      } catch (RuntimeException ignored) {
      }
    }
    if (keepNs1 != null) {
      try {
        ((NativeSegment) keepNs1).markNativeTouched();
      } catch (RuntimeException ignored) {
      }
    }
    if (keepNs2 != null) {
      try {
        ((NativeSegment) keepNs2).markNativeTouched();
      } catch (RuntimeException ignored) {
      }
    }
    if (keepNs3 != null) {
      try {
        ((NativeSegment) keepNs3).markNativeTouched();
      } catch (RuntimeException ignored) {
      }
    }
    try {
      boolean leaf = plan.verifiedErrnoFreeLeaf();
      java.lang.foreign.MemorySegment errnoState = null;
      java.lang.foreign.MemorySegment errnoCell = null;
      // Slot 5 single-probe session: one stripe probe for publish+restore.
      // See Note [Single-probe carrier session] in DeviceErrno.
      Object errnoPin = null;
      if (!leaf) {
        Thread carrier = Thread.currentThread();
        CarrierFfiState ffi = fastCarrierState(carrier);
        errnoState = ffi.captureState;
        // See Note [Downcall errno session].
        errnoPin = errnoPinFor(carrier, ffi);
        int preErrno = DeviceErrno.pinnedGet(errnoPin);
        errnoCell = carrier.isVirtual() ? null : carrierErrnoCell(ffi);
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, preErrno);
        } else {
          setNativeErrno(preErrno);
        }
      }
      long raw;
      if (leaf) {
        if (arity == 1) {
          raw = (long) mh.invokeExact(a0);
        } else if (arity == 2) {
          raw = (long) mh.invokeExact(a0, a1);
        } else if (arity == 3) {
          raw = (long) mh.invokeExact(a0, a1, a2);
        } else {
          raw = (long) mh.invokeExact(a0, a1, a2, a3);
        }
      } else {
        if (arity == 1) {
          raw = (long) mh.invokeExact(errnoState, a0);
        } else if (arity == 2) {
          raw = (long) mh.invokeExact(errnoState, a0, a1);
        } else if (arity == 3) {
          raw = (long) mh.invokeExact(errnoState, a0, a1, a2);
        } else {
          raw = (long) mh.invokeExact(errnoState, a0, a1, a2, a3);
        }
      }
      if (!leaf) {
        int postErrno = (int) CAPTURED_ERRNO_HANDLE.get(errnoState, 0L);
        DeviceErrno.pinnedSet(errnoPin, postErrno);
        markCStdioDirty();
        if (errnoCell != null) {
          errnoCell.set(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L, postErrno);
        } else {
          setNativeErrno(postErrno);
        }
      }
      long result = "void".equals(plan.resRep()) ? 0L : (raw & plan.wordResMask());
      // INV-FFI-002: every owner and scope stays strongly reachable through
      // native call completion (reachabilityFence is a zero-cost JIT intrinsic).
      java.lang.ref.Reference.reachabilityFence(keepNs0);
      java.lang.ref.Reference.reachabilityFence(keepNs1);
      java.lang.ref.Reference.reachabilityFence(keepNs2);
      java.lang.ref.Reference.reachabilityFence(keepNs3);
      java.lang.ref.Reference.reachabilityFence(keepBase0);
      java.lang.ref.Reference.reachabilityFence(keepBase1);
      java.lang.ref.Reference.reachabilityFence(keepBase2);
      java.lang.ref.Reference.reachabilityFence(keepBase3);
      java.lang.ref.Reference.reachabilityFence(fenceExtra);
      return result;
    } catch (Throwable t) {
      throw new IllegalStateException("FFI call to " + symbol + " failed: " + t, t);
    }
  }

  /**
   * Box a shared-core result for the legacy {@code Object} contract:
   * {@code null} for {@code void}, {@link Long} otherwise (the core already
   * applied the unsigned-narrow mask, so the box is canonical).
   */
  private static Object rawPrimBoxed(DowncallPlan plan, long result) {
    if ("void".equals(plan.resRep())) {
      return null;
    }
    return Long.valueOf(result);
  }

  /**
   * W29N: zero-alloc raw-addr+primitive downcall fast path. Engages only when
   * the plan carries a pre-adapted {@code rawAddrPrimMh} (arities 1..4, every
   * lane a pure integer/word or an unowned raw {@code Addr}, void/int/word
   * result, non-variadic, non-heap-allocator) and every per-call lane verifies
   * with zero side effects: {@code addr} lanes must be unowned raw native
   * addresses ({@code Addr} with {@code owner == null}, i.e. the {@code PURE}
   * profile — the token is the native address word, mapped to the FFM {@code
   * ADDRESS} carrier exactly as {@link #toNativeAddress} maps it: {@code 0 ->
   * NULL}, otherwise {@code ofAddress(token)}); scalar lanes must be {@code
   * Number}. Anything else (owned {@code Addr}, {@code null}, {@code
   * ByteArray}, foreign pointers, stable pointers, non-{@code Number}
   * scalars, short vectors) misses to {@link #RAW_PRIM_MISS} with zero state
   * change, and the generic pointer path runs bit-for-bit as before.
   *
   * <p>On hit the errno publish/capture and C-stdio post-mark mirror {@link
   * #executePlan} exactly (the P2-5 pre-mark already ran at the dispatch
   * site); the verified-leaf shape skips the carrier lookup and the whole
   * errno protocol exactly like the generic path. The result conversion
   * matches {@code convertResultForRep} for the eligible reps: the adapted
   * handle already sign-extends signed narrow returns and zero-extends
   * unsigned narrow returns, so the plan {@code wordResMask} is the exact
   * (idempotent) second layer — the same expression the {@code
   * invokeForeignPlan<N>L} paths use. No {@code ArrayList}, no {@code
   * IdentityHashMap}, no {@code Object[]} argument vectors, no boxing, no
   * {@code isLibcHeapAllocator} on hit.
   */
  private static Object tryRawAddrPrim(DowncallPlan plan, String symbol, Object[] args) {
    java.lang.invoke.MethodHandle mh = plan.rawAddrPrimMh();
    if (mh == null) {
      return RAW_PRIM_MISS;
    }
    int arity = plan.arity();
    int startIdx = plan.startIdx();
    if (arity < 1 || arity > 4) {
      return RAW_PRIM_MISS;
    }
    if (args == null || args.length < startIdx + arity) {
      return RAW_PRIM_MISS;
    }
    String[] reps = plan.rawArgReps();
    if (reps == null || reps.length < startIdx + arity) {
      return RAW_PRIM_MISS;
    }
    int mask = plan.addrArgMask();
    long a0 = 0L;
    long a1 = 0L;
    long a2 = 0L;
    long a3 = 0L;
    // W29O: live NativeSegment owners (malloc/calloc/ForeignPtr storage and
    // FunPtr adjustor stubs, which are borrowExternal segments) resolve to raw
    // longs here instead of missing to the allocating generic pointer path.
    // The base segments and their owners stay in locals (zero array/list
    // allocation) and are fenced through call completion (INV-FFI-002); the
    // FFM scope rides the base segment object itself.
    Object keepNs0 = null;
    Object keepNs1 = null;
    Object keepNs2 = null;
    Object keepNs3 = null;
    Object keepBase0 = null;
    Object keepBase1 = null;
    Object keepBase2 = null;
    Object keepBase3 = null;
    // Phase 1: validate every lane with zero side effects, so a later miss
    // falls back to the generic path (which throws the exact legacy errors)
    // without having touched anything.
    for (int i = 0; i < arity; i++) {
      Object arg = args[startIdx + i];
      long w;
      if ((mask & (1 << i)) != 0) {
        if (arg == null) {
          // Matches toNativeAddress(null) == MemorySegment.NULL.
          w = 0L;
        } else if (arg instanceof Addr a) {
          refuseInertAddr(a, "invokeForeignPlan");
          Object owner = a.owner;
          if (owner == null) {
            w = a.token;
          } else if (owner instanceof NativeSegment ns) {
            if (ns.isClosed()) {
              return RAW_PRIM_MISS;
            }
            java.lang.foreign.MemorySegment base;
            try {
              base = ns.segment();
            } catch (RuntimeException e) {
              return RAW_PRIM_MISS;
            }
            long tok = a.token;
            long size = base.byteSize();
            if (tok < 0L || tok > size) {
              return RAW_PRIM_MISS;
            }
            w = base.address() + tok;
            if (i == 0) {
              keepNs0 = ns;
              keepBase0 = base;
            } else if (i == 1) {
              keepNs1 = ns;
              keepBase1 = base;
            } else if (i == 2) {
              keepNs2 = ns;
              keepBase2 = base;
            } else {
              keepNs3 = ns;
              keepBase3 = base;
            }
          } else {
            return RAW_PRIM_MISS;
          }
        } else {
          return RAW_PRIM_MISS;
        }
      } else {
        if (!(arg instanceof Number n)) {
          return RAW_PRIM_MISS;
        }
        w = n.longValue();
      }
      if (i == 0) {
        a0 = w;
      } else if (i == 1) {
        a1 = w;
      } else if (i == 2) {
        a2 = w;
      } else {
        a3 = w;
      }
    }
    // Phase 2/3 runs in the shared core (identical marks, errno protocol,
    // mask, and fences); the legacy contract boxes the masked result.
    return rawPrimBoxed(
        plan,
        rawPrimInvoke(
            plan,
            mh,
            arity,
            a0,
            a1,
            a2,
            a3,
            keepNs0,
            keepBase0,
            keepNs1,
            keepBase1,
            keepNs2,
            keepBase2,
            keepNs3,
            keepBase3,
            args,
            symbol));
  }

  /**
   * W261 pinned {@code createAdjustor} leg for the compiled path: the exact
   * GHC 9.14 {@code foreign import ccall unsafe static createAdjustor} shape
   * {@code (addr, addr, addr, void#) -> addr} observed in pinned JSTG
   * ({@code GHC.Internal.Ptr.$wmkFunPtr...}: stable-pointer carrier, wrapper
   * function label, type-string {@code Addr#}, state token), lowered by
   * {@code Codegen.emitCreateAdjustor}. There is no integer cconv argument
   * in the 9.14 shape (the cconv-prefixed spelling is only the generic
   * {@code invokeForeign} adapter's {@code args.length >= 4} arm above).
   *
   * <p>{@code hptr} rides as an opaque {@code Object}: the compiled
   * {@code makeStablePtr#} result is a {@code StableTable.StablePtr} carrier
   * in the {@code addr} lane, never an {@link Addr}, so this leg must not
   * checkcast it. {@code wptr} is the native wrapper-function pointer the
   * C adjustor would enter; on this target the FFM upcall stub binds the
   * Haskell closure directly, so {@code wptr} is accepted and ignored
   * (null tolerated — the compiled lowering passes {@code nullAddr} for the
   * wrapper label literal it deliberately never materializes).
   * {@code typeStr} is the type-string {@link Addr} the stub reads its
   * descriptor from. A null {@code hptr} or {@code typeStr} refuses loudly
   * (fail closed) instead of building a stub over nothing.
   */
  public static Addr createAdjustor(Object hptr, Addr wptr, Addr typeStr) {
    if (hptr == null) {
      throw new IllegalStateException("REFUSED: createAdjustor of null stable pointer");
    }
    if (typeStr == null) {
      throw new IllegalStateException("REFUSED: createAdjustor of null type string");
    }
    return createAdjustorStub(hptr, typeStr);
  }

  private static Addr createAdjustorStub(Object hptr, Object typeStrArg) {
    // Fail closed (w271-s3c): an empty/junk type string used to default
    // to a void stub ("v"); allocateUpcallStubInArena now validates the
    // descriptor char-class and refuses instead.
    return createAdjustorStubDesc(hptr, readCStringArg(typeStrArg));
  }

  private static Addr createAdjustorStubDesc(Object hptr, String typeDesc) {
    validateAdjustorTypeDesc(typeDesc);
    java.lang.foreign.Arena arena = java.lang.foreign.Arena.ofShared();
    Addr stubAddr = allocateUpcallStubInArena(hptr, true, typeDesc, arena);
    long rawAddr = toNativeAddress(stubAddr).address();
    if (rawAddr != 0L) {
      AdjustorEntry entry =
          new AdjustorEntry(
              hptr, typeDesc, arena, stubAddr, NEXT_REGISTRATION_ID.getAndIncrement());
      // Weak234/237: stamp lightweight owner-local provenance (generation
      // id + descriptor, never the entry) before the Addr escapes, so
      // release (map removal in freeHaskellFunPtr) cannot erase the
      // registration identity from the handle itself, and retaining the
      // stamp cannot retain the callback graph.
      if (stubAddr.owner instanceof NativeSegment seg) {
        seg.stampWrapperProvenance(provenanceOf(entry));
      }
      ADJUSTOR_MAP.put(rawAddr, entry);
    }
    return stubAddr;
  }

  /**
   * Generic {@code foreign import ccall "wrapper"} leg for the compiled
   * path (ffi007 {@code wrap_f_io}): the label rides as {@code <wrapper>}
   * (or {@code wrapper}) and {@code args[0]} is the Haskell closure to
   * wrap (any further argument slots are the zero-width state token,
   * which carries no value and is ignored). The signature spells the
   * <em>wrapped</em> function: arg rep 0 is the closure lane
   * ({@code lifted}/{@code unlifted}/{@code addr}), the remaining arg
   * reps are the C argument lanes, and the result rep is the C result
   * lane ({@code "addr"} results are pointer lanes, {@code 'p'}). The
   * adjustor descriptor is derived lane-by-lane from those reps, so a
   * malformed signature refuses instead of guessing a layout. A closure
   * already riding as a StablePtr carrier is used verbatim; any other
   * heap closure is registered first (the carrier {@code freeHaskellFunPtr}
   * releases). The result is the same adjustor stub the pinned
   * {@code createAdjustor} leg builds, invokable through {@code <dynamic>}.
   */
  private static Addr createWrapperStub(String sig, Object[] args) {
    if (args == null || args.length < 1 || args[0] == null) {
      throw new IllegalStateException("REFUSED: <wrapper> needs a closure argument");
    }
    int arrow = sig == null ? -1 : sig.indexOf("->");
    if (arrow < 0) {
      throw new IllegalStateException("REFUSED: malformed <wrapper> FFI signature " + sig);
    }
    String argPart = sig.substring(0, arrow).trim();
    String resRep = sig.substring(arrow + 2).trim();
    String[] reps = argPart.isEmpty() ? new String[0] : argPart.split(",");
    if (reps.length == 0) {
      throw new IllegalStateException("REFUSED: <wrapper> signature has no closure lane: " + sig);
    }
    String closureRep = reps[0].trim();
    if (!"lifted".equals(closureRep) && !"unlifted".equals(closureRep) && !"addr".equals(closureRep)) {
      throw new IllegalStateException("REFUSED: <wrapper> closure lane must be lifted/unlifted/addr: " + sig);
    }
    StringBuilder desc = new StringBuilder();
    desc.append(wrapperTypeChar(resRep, true, sig));
    for (int i = 1; i < reps.length; i++) {
      desc.append(wrapperTypeChar(reps[i].trim(), false, sig));
    }
    Object closure = args[0];
    Object carrier;
    if (closure instanceof StableTable.StablePtr) {
      carrier = closure;
    } else if (closure instanceof Thunk || closure instanceof Pap
        || closure instanceof Con || closure instanceof ApStack) {
      carrier = StablePtrOps.make(closure);
    } else {
      throw new IllegalStateException(
          "REFUSED: <wrapper> argument is not a Haskell closure: " + closure.getClass().getName());
    }
    return createAdjustorStubDesc(carrier, desc.toString());
  }

  /** One sig rep to its adjustor descriptor char; {@code void} is result-only. */
  private static char wrapperTypeChar(String rep, boolean result, String sig) {
    switch (rep) {
      case "void" -> {
        if (result) return 'v';
      }
      case "int64", "word64", "word", "long", "ulong", "size", "ssize" -> { return 'l'; }
      case "int32", "int" -> { return 'W'; }
      case "word32" -> { return 'w'; }
      case "int16" -> { return 'S'; }
      case "word16" -> { return 's'; }
      case "int8" -> { return 'B'; }
      case "word8" -> { return 'b'; }
      case "float" -> { return 'f'; }
      case "double" -> { return 'd'; }
      case "addr", "unlifted" -> { return 'p'; }
      default -> {}
    }
    throw new IllegalStateException("REFUSED: unsupported <wrapper> FFI rep \"" + rep + "\" in " + sig);
  }

  private static void freeAdjustorStub(Addr fp) {
    refuseInertAddr(fp, "freeHaskellFunPtr");
    freeAdjustorRawAddr(toNativeAddress(fp).address(), wrapperProvenanceOf(fp));
  }

  /**
   * The {@code ()} value put by {@code hs_try_putmvar} (GHC {@code
   * TAG_CLOSURE(1, Unit_closure)}). Stored opaquely in the MVar; takers in
   * the testsuite probe ignore the payload. Package-visible single shared
   * instance: {@link StablePtrOps#hsTryPutMVar} and the owner-capability
   * drain ({@link Capability#drainTryPutMVars}) put this identical object,
   * so unit identity is never forked across lanes.
   */
  private static final Info HS_UNIT_INFO =
      Info.constructor("ghc-internal:GHC.Internal.Tuple.()", 1, new byte[0], new String[0]);

  static final Con HS_UNIT = new Con.C0(HS_UNIT_INFO);

  /**
   * Unwrap a StablePtr referent to its {@code MVar}: the direct case is
   * the {@code MVar} itself; a compiler-boxed payload may wrap it in one
   * constructor's reference fields. Anything else (including a null or a
   * non-constructor payload after bounded unwrapping) is not an MVar.
   */
  private static MVar asMVarReferent(Object referent) {
    Object cur = referent;
    for (int depth = 0; depth < 8 && cur != null; depth++) {
      if (cur instanceof MVar mvar) {
        return mvar;
      }
      if (cur instanceof Con.R1 r1) {
        cur = r1.r0;
      } else if (cur instanceof Con.R2 r2) {
        cur = r2.r0 != null ? r2.r0 : r2.r1;
      } else if (cur instanceof Con.W1R1 w1r1) {
        cur = w1r1.r0;
      } else {
        return null;
      }
    }
    return null;
  }

  /**
   * Native upcall target behind {@code hs_try_putmvar(int cap, HsStablePtr
   * sp)} (rts/RtsAPI.c): non-blocking {@code tryPutMVar mvar ()} of the
   * StablePtr referent, then free the StablePtr (the call transfers
   * ownership to the RTS). The capability argument selects no scheduler
   * action on this single-capability target. Never blocks, never throws to
   * the C caller: stale ids and non-MVar referents are silent no-ops.
   * W298: the put rides {@link MVar#tryPut}, whose slow path wakes queued
   * takers/readers, so a Concurrent {@code takeMVar} waiter (and any STM
   * transaction retrying on the MVar) observes the value — no lost wakeup.
   * Legacy foreign-lane behavior is preserved (consume-before-unwrap,
   * upcall-fiber put, silent no-op towards C on stale/non-MVar), with one
   * correction: consumption is the atomic consume-or-noop under {@link
   * RtsLock#LOCK} ({@link StableTable#consumeUnclaimed}). A carrier a
   * compiled submission already claimed, or that a concurrent {@code
   * free} already removed, is neither consumed nor put here — the queued
   * owner drain remains the sole performer/freer, and the lost race is a
   * harmless silent no-op exactly like a stale id. The capability-queued
   * owner-deferred lane is {@link StablePtrOps#hsTryPutMVar}.
   */
  public static void hsTryPutMvarUpcall(int cap, long spId) {
    // P2-5: C ran immediately before this upcall entry; mark then drain.
    markCStdioDirty();
    flushCStdioIfNeeded();
    if (spId == 0L) {
      return;
    }
    // Atomic under RtsLock with the compiled claim: wins and removes the
    // carrier only when still registered and unclaimed (null covers
    // stale, already-freed, claimed, and lost-race — all silent no-ops).
    Object referent = StableTable.RUNTIME.consumeUnclaimed(spId);
    if (referent == null) {
      return;
    }
    MVar mvar = asMVarReferent(referent);
    if (mvar == null) {
      return;
    }
    Scheduler sched = UPCALL_SCHEDULER.get();
    Fiber f = sched.newUpcallFiber();
    f.r[1] = HS_UNIT;
    try {
      mvar.tryPut(f);
    } catch (RuntimeException ignored) {
      // tryPut never parks; a closed runtime refuses loudly here instead.
    } finally {
      sched.finishUpcallFiber(f);
    }
  }

  /**
   * Publish native upcall stubs into a loaded user dylib (testsuite C
   * stubs): {@code __ghc_jvm_hs_try_putmvar_fp} always, plus one {@code
   * __ghc_jvm_export_<name>} cell per registered foreign export whose
   * global exists in the dylib. The per-export descriptor comes from the
   * {@code __ghc_jvm_export_sig_<name>} string global the Haskell driver
   * emits beside each forwarder (first char: return; rest: args; {@code v}
   * void, {@code l} 64-bit, {@code W}/{@code w} 32-bit, {@code S}/{@code s}
   * 16-bit, {@code B}/{@code b} 8-bit, {@code f} float, {@code d} double,
   * {@code p} pointer). Runs at link/load events only (dirty flag), so the
   * per-call {@link #invokeForeign} fast path is one volatile read.
   */
  private static final java.util.concurrent.ConcurrentHashMap<String, Addr>
      PUBLISHED_EXPORT_STUBS = new java.util.concurrent.ConcurrentHashMap<>();

  private static volatile Addr cachedTryPutMVarStub;

  private static volatile boolean exportStubsDirty = true;

  static void ensureUserStubsPublished() {
    // W15-FIX2 P2: demand-materialize deferred cold foreign exports BEFORE
    // binding native C __ghcjvm_export_* stub pointers, so a resolved C
    // function calling back into a cold Haskell export resolves instead of
    // observing a NULL stub. Fail-closed: a bad cold-shard manifest refuses
    // loudly here (e.g. at invokeForeign entry) instead of binding stale
    // stubs. Pure-Haskell deferred shards without foreignExports are skipped
    // by the hook gate, staying deferred.
    runDemandMaterializer();
    publishUserStubs();
  }

  /**
   * W15-FIX3: publish pending native export stubs into already-loaded
   * libraries without re-entering the demand materializer. Link-time
   * {@link #registerForeignExport} calls this directly: the registering
   * linker already owns its CAF stage (or just committed it), so running
   * another linker's hook here would begin a nested link stage and fail.
   * Demand stays active on {@link #ensureUserStubsPublished} (native
   * library load / pre-call paths), {@link #invokeForeign}, and upcall
   * lookup, so cold-export C callback binding is unchanged.
   */
  private static void publishUserStubs() {
    if (!exportStubsDirty) {
      return;
    }
    synchronized (MallocOps.class) {
      if (!exportStubsDirty) {
        return;
      }
      publishTryPutMVarCell();
      for (java.util.Map.Entry<String, Object> e : FOREIGN_EXPORTS.entrySet()) {
        String alias = e.getKey();
        Object closure = e.getValue();
        if (alias == null || alias.isEmpty() || closure == null) {
          continue;
        }
        if (PUBLISHED_EXPORT_STUBS.containsKey(alias)) {
          continue;
        }
        try {
          String cell = "__ghc_jvm_export_" + alias;
          if (findSymbolOpt(cell).isEmpty()) {
            continue;
          }
          String typeDesc = readSigGlobal("__ghc_jvm_export_sig_" + alias);
          if (typeDesc == null
              || !typeDesc.matches("[vLlpWwSsBbfd][LlpWwSsBbfd]{0,15}")) {
            continue;
          }
          Addr stub = allocateUpcallStub(closure, false, typeDesc);
          writePointerCell(cell, toNativeAddress(stub).address());
          PUBLISHED_EXPORT_STUBS.put(alias, stub);
        } catch (Throwable ignored) {
          // A missing global or refused stub leaves the C forwarder's
          // null-pointer guard to answer; never fail the link for it.
        }
      }
      exportStubsDirty = false;
    }
  }

  private static void publishTryPutMVarCell() {
    try {
      Addr stub = cachedTryPutMVarStub;
      if (stub == null) {
        java.lang.invoke.MethodHandle mh =
            java.lang.invoke.MethodHandles.lookup()
                .findStatic(
                    MallocOps.class,
                    "hsTryPutMvarUpcall",
                    java.lang.invoke.MethodType.methodType(
                        void.class, int.class, long.class));
        java.lang.foreign.FunctionDescriptor desc =
            java.lang.foreign.FunctionDescriptor.ofVoid(
                java.lang.foreign.ValueLayout.JAVA_INT,
                java.lang.foreign.ValueLayout.JAVA_LONG);
        java.lang.foreign.MemorySegment seg =
            java.lang.foreign.Linker.nativeLinker()
                .upcallStub(mh, desc, java.lang.foreign.Arena.global());
        stub = NativeSegment.borrowExternal(seg.reinterpret(Long.MAX_VALUE)).addr(0);
        cachedTryPutMVarStub = stub;
      }
      writePointerCell(
          "__ghc_jvm_hs_try_putmvar_fp", toNativeAddress(stub).address());
    } catch (Throwable ignored) {
      // Without native access the C hs_try_putmvar wrapper stays a no-op.
    }
  }

  private static String readSigGlobal(String symbol) {
    java.util.Optional<java.lang.foreign.MemorySegment> opt = findSymbolOpt(symbol);
    if (opt.isEmpty()) {
      return null;
    }
    try {
      java.lang.foreign.MemorySegment mem = opt.get().reinterpret(Long.MAX_VALUE);
      java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();
      for (long off = 0; off < 64; off++) {
        byte b = mem.get(java.lang.foreign.ValueLayout.JAVA_BYTE, off);
        if (b == 0) {
          break;
        }
        out.write(b);
      }
      String s = out.toString(java.nio.charset.StandardCharsets.US_ASCII);
      return s.isEmpty() ? null : s;
    } catch (RuntimeException e) {
      return null;
    }
  }

  private static void writePointerCell(String symbol, long address) {
    java.util.Optional<java.lang.foreign.MemorySegment> opt = findSymbolOpt(symbol);
    if (opt.isEmpty()) {
      return;
    }
    try {
      opt.get()
          .reinterpret(8)
          .set(java.lang.foreign.ValueLayout.JAVA_LONG_UNALIGNED, 0, address);
    } catch (RuntimeException ignored) {
      // Read-only mapping: the forwarder's null guard answers instead.
    }
  }

  @SuppressWarnings("unused")
  private static void freeAdjustorRawAddr(long rawAddr) {
    freeAdjustorRawAddr(rawAddr, null);
  }

  /**
   * Identity-checked raw release (weak237): when {@code expected} is known
   * (the {@code Addr}-carrying leg), only the entry with that registration
   * id may be removed -- a stale generation at a reused raw address stays
   * registered. The raw C-stub leg knows no generation, so it claims
   * exactly the entry it looked up via conditional remove; a racing
   * free/re-register between lookup and removal then loses here instead
   * of releasing the new registration, and the winning remover owns the
   * frees. Unknown addresses keep the exact prior silent no-op.
   */
  private static void freeAdjustorRawAddr(long rawAddr, WrapperProvenance expected) {
    if (rawAddr == 0L) {
      return;
    }
    AdjustorEntry entry = ADJUSTOR_MAP.get(rawAddr);
    if (entry == null
        || (expected != null && expected.registrationId() != entry.registrationId())
        || !ADJUSTOR_MAP.remove(rawAddr, entry)) {
      return;
    }
    if (entry != null) {
      try {
        StablePtrOps.free(entry.hptr());
      } catch (RuntimeException ignored) {
      }
      try {
        entry.arena().close();
      } catch (RuntimeException ignored) {
      }
    }
  }

  private static Addr allocateUpcallStub(
      Object closureOrHptr, boolean isStablePtr, String typeDesc) {
    return allocateUpcallStubInArena(
        closureOrHptr, isStablePtr, typeDesc, java.lang.foreign.Arena.global());
  }

  private static java.lang.foreign.MemoryLayout layoutForTypeChar(char c) {
    return switch (c) {
      case 'L', 'l', 'p' -> java.lang.foreign.ValueLayout.JAVA_LONG;
      case 'W', 'w' -> java.lang.foreign.ValueLayout.JAVA_INT;
      case 'S' -> java.lang.foreign.ValueLayout.JAVA_SHORT;
      case 's' -> java.lang.foreign.ValueLayout.JAVA_CHAR;
      case 'B', 'b' -> java.lang.foreign.ValueLayout.JAVA_BYTE;
      case 'f' -> java.lang.foreign.ValueLayout.JAVA_FLOAT;
      case 'd' -> java.lang.foreign.ValueLayout.JAVA_DOUBLE;
      // Fail closed (w271-s3c): unknown chars (and 'v' in arg position)
      // used to silently become JAVA_LONG, building a bogus upcall
      // descriptor (e.g. sig-style "addr,addr->int32" type strings).
      default -> throw new IllegalStateException(
          "REFUSED: unsupported adjustor type char '" + c + "'");
    };
  }

  /**
   * Validate an adjustor type descriptor (w271-s3c): first char is the
   * return class ({@code v} or a primTyDescChar), the rest are argument
   * classes; {@code v} is return-only. Mirrors the {@code publishUserStubs}
   * regex char-class so every upcall-stub entry point refuses malformed
   * descriptors identically instead of guessing layouts.
   */
  private static void validateAdjustorTypeDesc(String typeDesc) {
    if (typeDesc == null || typeDesc.isEmpty()) {
      throw new IllegalStateException("REFUSED: empty adjustor type descriptor");
    }
    for (int i = 0; i < typeDesc.length(); i++) {
      char c = typeDesc.charAt(i);
      boolean ok =
          switch (c) {
            case 'L', 'l', 'p', 'W', 'w', 'S', 's', 'B', 'b', 'f', 'd' -> true;
            case 'v' -> i == 0;
            default -> false;
          };
      if (!ok) {
        throw new IllegalStateException(
            "REFUSED: unsupported adjustor type descriptor \"" + typeDesc + "\"");
      }
    }
  }

  private static Addr allocateUpcallStubInArena(
      Object closureOrHptr,
      boolean isStablePtr,
      String typeDesc,
      java.lang.foreign.Arena arena) {
    validateAdjustorTypeDesc(typeDesc);
    char retChar = typeDesc.charAt(0);
    String argChars = typeDesc.length() > 1 ? typeDesc.substring(1) : "";
    int arity = argChars.length();
    java.lang.foreign.MemoryLayout[] paramLayouts = new java.lang.foreign.MemoryLayout[arity];
    for (int i = 0; i < arity; i++) {
      paramLayouts[i] = layoutForTypeChar(argChars.charAt(i));
    }
    java.lang.foreign.FunctionDescriptor desc =
        retChar == 'v'
            ? java.lang.foreign.FunctionDescriptor.ofVoid(paramLayouts)
            : java.lang.foreign.FunctionDescriptor.of(layoutForTypeChar(retChar), paramLayouts);
    // W29K: unboxed 1-2 arg int/long upcalls bind a specialized primitive
    // target (zero Object[] boxing, zero substring) when the typeDesc matches.
    java.lang.invoke.MethodHandle fast =
        fastUpcallTarget(closureOrHptr, isStablePtr, typeDesc);
    if (fast != null) {
      java.lang.foreign.MemorySegment fastStub =
          java.lang.foreign.Linker.nativeLinker()
              .upcallStub(fast.asType(desc.toMethodType()), desc, arena);
      return NativeSegment.borrowExternal(fastStub.reinterpret(Long.MAX_VALUE)).addr(0);
    }
    java.lang.invoke.MethodHandle bound =
        java.lang.invoke.MethodHandles.insertArguments(
            MH_HANDLE_UPCALL, 0, closureOrHptr, isStablePtr, typeDesc);
    java.lang.invoke.MethodHandle target =
        bound.asCollector(Object[].class, arity).asType(desc.toMethodType());
    java.lang.foreign.MemorySegment stub =
        java.lang.foreign.Linker.nativeLinker().upcallStub(target, desc, arena);
    return NativeSegment.borrowExternal(stub.reinterpret(Long.MAX_VALUE)).addr(0);
  }

  @SuppressWarnings("unused")
  private static Object handleUpcall(
      Object closureOrHptr, boolean isStablePtr, String typeDesc, Object[] rawArgs) {
    // W13-4: an off-carrier FFM callback entering while another thread holds
    // the single-carrier Tier-0 lane ends single-capability speculation, so
    // the carrier's zero-epoch ByteArray ops degrade to the epoch path from
    // here on. A re-entrant upcall on the carrier thread itself keeps the
    // lane (same-thread sequentiality still holds).
    Thread single = RtsSwitchPoints.singleCarrierThread();
    if (single != null && single != Thread.currentThread()) {
      RtsSwitchPoints.invalidateSingleCapability();
    }
    // P2-5/W29J follow-up: C ran immediately before this upcall entry.
    // Entry marking, the entry-sequence snapshot, and the conditional exit
    // drain all live in evalUpcallClosure: a pure callback adds no native
    // fflush, while a C downcall inside still drains before returning to C.
    Object closure = isStablePtr ? StablePtrOps.deRef(closureOrHptr) : closureOrHptr;
    char retChar = typeDesc.isEmpty() ? 'v' : typeDesc.charAt(0);
    String argChars = typeDesc.length() > 1 ? typeDesc.substring(1) : "";
    int arity = Math.min(argChars.length(), rawArgs == null ? 0 : rawArgs.length);
    Object[] boxedArgs = new Object[arity];
    for (int i = 0; i < arity; i++) {
      char c = argChars.charAt(i);
      Object raw = rawArgs[i];
      if (c == 'p') {
        long addrBits = ((Number) raw).longValue();
        Addr ptrAddr =
            addrBits == 0L
                ? Addr.nullAddr()
                : borrowStampedExternal(
                    java.lang.foreign.MemorySegment.ofAddress(addrBits)
                        .reinterpret(Long.MAX_VALUE));
        boxedArgs[i] = new Con.R1(BOXED_PTR_INFO, ptrAddr);
      } else {
        long wordBits =
            switch (c) {
              case 'L', 'l' -> ((Number) raw).longValue();
              case 'W' -> (long) ((Number) raw).intValue();
              case 'w' -> Integer.toUnsignedLong(((Number) raw).intValue());
              case 'S' -> (long) ((Number) raw).shortValue();
              case 's' ->
                  raw instanceof Character ch
                      ? (long) ch.charValue()
                      : (long) (((Number) raw).shortValue() & 0xffff);
              case 'B' -> (long) ((Number) raw).byteValue();
              case 'b' -> (long) (((Number) raw).byteValue() & 0xff);
              case 'f' ->
                  (long) Float.floatToRawIntBits(((Number) raw).floatValue()) & 0xffff_ffffL;
              case 'd' -> Double.doubleToRawLongBits(((Number) raw).doubleValue());
              default -> ((Number) raw).longValue();
            };
        boxedArgs[i] = new Con.W1(BOXED_WORD_INFO, wordBits);
      }
    }
    // The conditional exit drain lives in evalUpcallClosure's finally (it
    // marks at entry and flushes only when the callback dirtied C stdio);
    // unboxUpcallWord below is pure Java inspection of Con, so no second
    // drain is needed here.
    Object resClosure = evalUpcallClosure(closure, boxedArgs);
    long outBits = unboxUpcallWord(resClosure);
    return switch (retChar) {
      case 'v' -> null;
      case 'L', 'l', 'p' -> Long.valueOf(outBits);
      case 'W', 'w' -> Integer.valueOf((int) outBits);
      case 'S' -> Short.valueOf((short) outBits);
      case 's' -> Character.valueOf((char) outBits);
      case 'B', 'b' -> Byte.valueOf((byte) outBits);
      case 'f' -> Float.valueOf(Float.intBitsToFloat((int) outBits));
      case 'd' -> Double.valueOf(Double.longBitsToDouble(outBits));
      default -> Long.valueOf(outBits);
    };
  }

  /**
   * W29K: bind a specialized unboxed upcall target when {@code typeDesc} is a
   * 1-2 arg int/long shape, else {@code null} (the caller keeps the exact
   * legacy boxed {@code MH_HANDLE_UPCALL} path). Unsigned flags ride as bound
   * leading args, so the stub sees only primitive lanes: zero
   * {@code Object[]} allocation, zero {@code substring}, zero box/unbox.
   */
  private static java.lang.invoke.MethodHandle fastUpcallTarget(
      Object closureOrHptr, boolean isStablePtr, String typeDesc) {
    return switch (typeDesc) {
      case "ww", "WW", "wW", "Ww" ->
          java.lang.invoke.MethodHandles.insertArguments(
              MH_HANDLE_UPCALL_INT1, 0, closureOrHptr, isStablePtr, typeDesc.charAt(1) == 'w');
      case "LL", "ll", "Ll", "lL" ->
          java.lang.invoke.MethodHandles.insertArguments(
              MH_HANDLE_UPCALL_LONG1, 0, closureOrHptr, isStablePtr);
      case "www", "WWW" ->
          java.lang.invoke.MethodHandles.insertArguments(
              MH_HANDLE_UPCALL_INT2,
              0,
              closureOrHptr,
              isStablePtr,
              typeDesc.charAt(1) == 'w',
              typeDesc.charAt(2) == 'w');
      case "LLL", "lll" ->
          java.lang.invoke.MethodHandles.insertArguments(
              MH_HANDLE_UPCALL_LONG2, 0, closureOrHptr, isStablePtr);
      case "vw", "vW" ->
          java.lang.invoke.MethodHandles.insertArguments(
              MH_HANDLE_UPCALL_VOID_INT1, 0, closureOrHptr, isStablePtr, typeDesc.charAt(1) == 'w');
      case "vl", "vL" ->
          java.lang.invoke.MethodHandles.insertArguments(
              MH_HANDLE_UPCALL_VOID_LONG1, 0, closureOrHptr, isStablePtr);
      default -> null;
    };
  }

  /**
   * W29K: unboxed 1-arg {@code int -> int} upcall ({@code "ww"}, {@code "WW"},
   * {@code "wW"}, {@code "Ww"}). Entry-marking, single-capability invalidation,
   * stable-pointer dereference, and conditional exit-flush parity with {@link
   * #handleUpcall} is preserved by routing through {@link
   * #evalUpcallClosure1}; only the boxing layers are gone.
   */
  static int handleUpcallInt1(
      Object closureOrHptr, boolean isStablePtr, boolean unsignedArg, int raw0) {
    Thread single = RtsSwitchPoints.singleCarrierThread();
    if (single != null && single != Thread.currentThread()) {
      RtsSwitchPoints.invalidateSingleCapability();
    }
    Object closure = isStablePtr ? StablePtrOps.deRef(closureOrHptr) : closureOrHptr;
    long wordBits = unsignedArg ? Integer.toUnsignedLong(raw0) : (long) raw0;
    Object resClosure = evalUpcallClosure1(closure, new Con.W1(BOXED_WORD_INFO, wordBits));
    return (int) unboxUpcallWord(resClosure);
  }

  /** W29K: unboxed 1-arg {@code long -> long} upcall ({@code "LL"}, ...). */
  static long handleUpcallLong1(Object closureOrHptr, boolean isStablePtr, long raw0) {
    Thread single = RtsSwitchPoints.singleCarrierThread();
    if (single != null && single != Thread.currentThread()) {
      RtsSwitchPoints.invalidateSingleCapability();
    }
    Object closure = isStablePtr ? StablePtrOps.deRef(closureOrHptr) : closureOrHptr;
    Object resClosure = evalUpcallClosure1(closure, new Con.W1(BOXED_WORD_INFO, raw0));
    return unboxUpcallWord(resClosure);
  }

  /** W29K: unboxed 2-arg {@code (int, int) -> int} upcall ({@code "www"}, {@code "WWW"}). */
  static int handleUpcallInt2(
      Object closureOrHptr,
      boolean isStablePtr,
      boolean unsignedArg0,
      boolean unsignedArg1,
      int raw0,
      int raw1) {
    Thread single = RtsSwitchPoints.singleCarrierThread();
    if (single != null && single != Thread.currentThread()) {
      RtsSwitchPoints.invalidateSingleCapability();
    }
    Object closure = isStablePtr ? StablePtrOps.deRef(closureOrHptr) : closureOrHptr;
    long wordBits0 = unsignedArg0 ? Integer.toUnsignedLong(raw0) : (long) raw0;
    long wordBits1 = unsignedArg1 ? Integer.toUnsignedLong(raw1) : (long) raw1;
    Object resClosure =
        evalUpcallClosure2(
            closure,
            new Con.W1(BOXED_WORD_INFO, wordBits0),
            new Con.W1(BOXED_WORD_INFO, wordBits1));
    return (int) unboxUpcallWord(resClosure);
  }

  /** W29K: unboxed 2-arg {@code (long, long) -> long} upcall ({@code "LLL"}, {@code "lll"}). */
  static long handleUpcallLong2(
      Object closureOrHptr, boolean isStablePtr, long raw0, long raw1) {
    Thread single = RtsSwitchPoints.singleCarrierThread();
    if (single != null && single != Thread.currentThread()) {
      RtsSwitchPoints.invalidateSingleCapability();
    }
    Object closure = isStablePtr ? StablePtrOps.deRef(closureOrHptr) : closureOrHptr;
    Object resClosure =
        evalUpcallClosure2(
            closure, new Con.W1(BOXED_WORD_INFO, raw0), new Con.W1(BOXED_WORD_INFO, raw1));
    return unboxUpcallWord(resClosure);
  }

  /** W29K: unboxed 1-arg {@code int -> void} upcall ({@code "vW"}, {@code "vw"}). */
  static void handleUpcallVoidInt1(
      Object closureOrHptr, boolean isStablePtr, boolean unsignedArg, int raw0) {
    Thread single = RtsSwitchPoints.singleCarrierThread();
    if (single != null && single != Thread.currentThread()) {
      RtsSwitchPoints.invalidateSingleCapability();
    }
    Object closure = isStablePtr ? StablePtrOps.deRef(closureOrHptr) : closureOrHptr;
    long wordBits = unsignedArg ? Integer.toUnsignedLong(raw0) : (long) raw0;
    evalUpcallClosure1(closure, new Con.W1(BOXED_WORD_INFO, wordBits));
  }

  /** W29K: unboxed 1-arg {@code long -> void} upcall ({@code "vL"}, {@code "vl"}). */
  static void handleUpcallVoidLong1(Object closureOrHptr, boolean isStablePtr, long raw0) {
    Thread single = RtsSwitchPoints.singleCarrierThread();
    if (single != null && single != Thread.currentThread()) {
      RtsSwitchPoints.invalidateSingleCapability();
    }
    Object closure = isStablePtr ? StablePtrOps.deRef(closureOrHptr) : closureOrHptr;
    evalUpcallClosure1(closure, new Con.W1(BOXED_WORD_INFO, raw0));
  }

  private static Object invokeForeignExport(
      Object exportClosure, String[] rawArgReps, int startIdx, String resRep, Object[] args) {
    // P2-5/W29J follow-up: C ran immediately before this upcall entry.
    // Entry marking, the entry-sequence snapshot, and the conditional exit
    // drain all live in evalUpcallClosure below.
    int arity = rawArgReps.length - startIdx;
    Object[] boxedArgs = new Object[arity];
    for (int i = 0; i < arity; i++) {
      String rep = rawArgReps[startIdx + i].trim();
      Object raw = args[startIdx + i];
      if ("addr".equals(rep) || "unlifted".equals(rep)) {
        Object ptrPayload;
        if (raw instanceof Addr a) {
          ptrPayload = a;
        } else if ("unlifted".equals(rep) && raw instanceof Number n) {
          // A StablePtr# callback argument (e.g. foreign export ccall
          // callbackPutMVar :: StablePtr (MVar ()) -> IO ()) crosses as
          // its stable id word: resolve it back to the registered
          // carrier so deRefStablePtr# sees a StablePtr, not an Addr.
          StableTable.StablePtr found = StableTable.RUNTIME.findPtr(n.longValue());
          if (found != null) {
            ptrPayload = found;
          } else if (n.longValue() == 0L) {
            ptrPayload = Addr.nullAddr();
          } else {
            ptrPayload =
                borrowStampedExternal(
                    java.lang.foreign.MemorySegment.ofAddress(n.longValue())
                        .reinterpret(Long.MAX_VALUE));
          }
        } else {
          ptrPayload = Addr.nullAddr();
        }
        boxedArgs[i] = new Con.R1(BOXED_PTR_INFO, ptrPayload);
      } else {
        long wordBits = raw instanceof Number num ? num.longValue() : 0L;
        boxedArgs[i] = new Con.W1(BOXED_WORD_INFO, wordBits);
      }
    }
    // The conditional exit drain lives in evalUpcallClosure's finally (it
    // marks at entry and flushes only when the callback dirtied C stdio).
    Object resClosure = evalUpcallClosure(exportClosure, boxedArgs);
    if ("void".equals(resRep)) {
      return null;
    }
    if ("addr".equals(resRep)) {
      if (resClosure instanceof Con.R1 r1) {
        if (r1.r0 instanceof Addr a) {
          return a;
        }
        if (r1.r0 instanceof StableTable.StablePtr sp) {
          return Addr.pure(sp.id);
        }
      }
      long bits = unboxUpcallWord(resClosure);
      return bits == 0L
          ? Addr.nullAddr()
          : borrowStampedExternal(
              java.lang.foreign.MemorySegment.ofAddress(bits).reinterpret(Long.MAX_VALUE));
    }
    return Long.valueOf(unboxUpcallWord(resClosure));
  }

  private static long unboxUpcallWord(Object resClosure) {
    if (resClosure instanceof Con.W1 w1) {
      return w1.w0;
    }
    if (resClosure instanceof Con.R1 r1) {
      if (r1.r0 instanceof Addr a) {
        return toNativeAddress(a).address();
      }
      if (r1.r0 instanceof StableTable.StablePtr sp) {
        return sp.id;
      }
    }
    if (resClosure instanceof Con.C0 c0 && c0.info != null && c0.info.tag >= 1) {
      return (long) (c0.info.tag - 1);
    }
    return 0L;
  }

  /**
   * Evaluate a foreign callback ({@code foreign import "wrapper"} adjustor or
   * {@code foreign export ccall}) under the {@code INV-FFI-002} contract:
   * <ul>
   *   <li><b>Root &amp; lifetime registration:</b> {@code wrapper} adjustors hold a
   *       registered {@code StablePtr} in {@link #ADJUSTOR_MAP} backed by an
   *       explicit {@link java.lang.foreign.Arena} until {@code freeHaskellFunPtr};
   *       {@code foreign export} closures are registered in {@link #FOREIGN_EXPORTS}
   *       from link-time CAF roots.</li>
   *   <li><b>Bound-thread &amp; masking contract:</b> the callback fiber starts
   *       {@link Abi#UNMASKED} (matching GHC {@code rts_evalIO} /
   *       {@code createIOThread}), is bound to the calling OS carrier thread via
   *       {@link DeviceErrno#bindFiber(Fiber)} for the duration of the upcall,
   *       and restores the enclosing bound fiber and removes the completed
   *       upcall fiber from the scheduler registry in {@code finally}.</li>
   * </ul>
   *
   * <p>W21-4: the per-call {@code newUpcallFiber} allocation is pooled per OS
   * carrier thread. The pool slot holds at most one idle fiber plus an
   * in-use flag: the outermost callback on a carrier checks the fiber out
   * (or installs a fresh one on first use) while a nested re-entrant
   * C-&gt;HS-&gt;C-&gt;HS callback on the same carrier observes
   * {@code inUse == true} and falls back to the exact legacy
   * {@code newUpcallFiber}/{@code finishUpcallFiber} path, so nesting depth
   * is unbounded and state can never be clobbered. Checkout resets
   * stack/registers/exception/masking to {@code newUpcallFiber} parity
   * ({@code UNMASKED} per INV-FFI-002); checkin mirrors
   * {@code finishUpcallFiber} (DONE + throwTo unlink + dead-ack) minus the
   * registry removal and then clears every closure reference, so zero roots
   * are retained after return (INV-HEAP-002). The pooled fiber stays
   * registered on the dedicated per-carrier upcall scheduler only: program
   * {@code listThreads#} census reads enumerate the program scheduler and
   * never observe it.
   *
   * <p>Note [Quiet-carry upcall poll probe]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The pooled-upcall checkout re-probes the fiber's async-poll ground state
   * on every callback ({@link #upcallPollRefreshNeeded}: six fiber-private
   * legs plus one capability-inbox leg, including an
   * {@code IdentityHashMap} waiter probe). On the steady quiet path that
   * re-probe always re-derives the state the previous checkin established,
   * so the checkout carries it instead of re-proving it:
   *
   * <ul>
   *   <li>The checkin records the carry ({@code quietPollCarry}) whenever
   *       the published poll summary is clean ({@code pollFlags == 0}).
   *       Both exit paths converge to the same post-state (DONE published,
   *       waiters unlinked and acked, queues drained, references cleared),
   *       so the carry keys off that post-state rather than which path
   *       published it — this matters because the upcall scheduler's
   *       capabilities end single-capability speculation, hence the
   *       synchronous-fast publication path rarely engages in
   *       callback-using programs while the post-state equivalence holds
   *       regardless. A dirty summary clears the carry, so the next
   *       checkout takes the full legacy probe.</li>
   *   <li>The carry engages only for the same fiber object still installed
   *       in the slot with the same capability binding ({@code quietFiber}
   *       identity plus {@code quietCapId} equality). Any fiber replacement,
   *       scheduler/limit mismatch, or fresh install clears it (see {@link
   *       #clearUpcallQuietCarry}).</li>
   *   <li>While idle in the slot the fiber is unreachable for new
   *       fiber-private async state: the checkin drained every queue and
   *       unlinked every waiter, DONE is published, and a post-DONE
   *       {@code throwTo} takes the D-177 dead-target path without linking
   *       an edge or queueing async. Foreign poll-bit posts (debugger
   *       stepping, inbox marks) write {@code pollFlags} directly and are
   *       never cleared by the carry, so they stay observable.</li>
   *   <li>The capability-inbox leg is NEVER carried: another fiber's async
   *       traffic on the same capability can pend while this fiber idles. A
   *       pending inbox still triggers the full {@code refreshPollFlags}
   *       recompute, which is idempotent.</li>
   * </ul>
   *
   * <p>Net effect: on quiet sequential callbacks the checkout skips the
   * fiber-private re-probe (the waiter-map lookup and queue checks) while
   * every state-changing step — all field re-inits, the capability-leg
   * re-examination, the conditional refresh, and the checkin probes — runs
   * exactly as before. Skipped reads, identical state.
   */
  private static final class PooledUpcall {
    Fiber fiber;
    boolean inUse;
    /**
     * See Note [Quiet-carry upcall poll probe]: true when the installed
     * fiber checked in with a clean poll summary, so the next checkout
     * may skip the fiber-private legs of the poll probe. Cleared on any
     * fiber replacement or dirty-summary checkin.
     */
    boolean quietPollCarry;
    /** The fiber the carry was recorded for (identity-compared). */
    Fiber quietFiber;
    /** The fiber's capability binding at the recording checkin. */
    int quietCapId;
    /** W29K: true when the idle fiber retains its small stack banks (no regrow). */
    boolean hasStorage;
    /** W29K: cached carrier scheduler (saves one ThreadLocal.get per callback). */
    Scheduler sched;
    /**
     * W29M: the outermost session, allocated once per carrier thread and
     * rewritten on every outermost entry. Steady-state callbacks reuse it
     * (zero allocation); only nested re-entrant callbacks (inUse) allocate
     * a fresh {@link UpcallEnter}. All fiber references are nulled at exit
     * so the idle slot retains no closures (INV-HEAP-002).
     */
    UpcallEnter session;
  }

  /**
   * W29M: canonical {@code (0, 1)} Stop frame for the pooled-upcall push
   * sites below. Every fresh {@code Stop.frame(0, 1)} is field-identical, so
   * sharing one instance saves two allocations per callback (the
   * {@code Info} plus its empty lane-rep array). Safe by the established
   * singleton-frame precedent ({@code CatchFrame}/{@code MaskFrame}/
   * {@code ApplyFrame} singletons are pushed the same way): no RTS path
   * compares Stop frames by identity, and no path mutates a STOP-kind
   * {@code Info} (the {@code cachedFunctionPap}/{@code directEntry}/
   * heap-info attach sites are all FUNCTION/constructor/program gated).
   */
  private static final Info UPCALL_STOP_0_1 = Stop.frame(0, 1);

  /** W21-4 observability: pooled-fiber checkouts reusing the carrier fiber. */
  private static long upcallPoolHits;

  /** P0 observability: quiet-carry poll-probe engagements (test only). */
  private static long upcallPollCarryHits;

  /** W21-4 observability: whole-callback {@code $direct} fast-path engagements. */
  private static long upcallDirectHits;

  /** W29M observability: {@code $direct} hits that popped Stop inline. */
  private static long upcallInlinePops;

  /**
   * Check out the carrier pool fiber, resetting all user-visible state to
   * {@code newUpcallFiber} parity. Returns {@code null} when the slot is
   * empty (the caller allocates and installs a fresh fiber) or when the
   * pooled fiber no longer matches the carrier scheduler/limit (the stale
   * fiber is finished with exact legacy semantics and the slot cleared).
   */
  private static Fiber checkoutUpcallFiber(Scheduler subSched, PooledUpcall slot) {
    Fiber pooled = slot.fiber;
    if (pooled == null) {
      slot.hasStorage = false;
      return null;
    }
    if (pooled.scheduler != subSched || pooled.stackLimit() != subSched.configuredStackLimit()) {
      slot.fiber = null;
      slot.hasStorage = false;
      clearUpcallQuietCarry(slot);
      try {
        subSched.finishUpcallFiber(pooled);
      } catch (RuntimeException | Error ignored) {
        // Best effort: the stale fiber is dropped either way.
      }
      return null;
    }
    pooled.capId = 0;
    pooled.yieldToScheduler = false;
    pooled.mask = Abi.UNMASKED;
    pooled.osBound = true;
    pooled.asyncHarness = subSched.caps.get(0).async;
    pooled.scheduler = subSched;
    pooled.state = FiberState.RUNNING;
    pooled.resetFuel();
    pooled.clearFault();
    pooled.raised = null;
    pooled.next = null;
    pooled.deliveringAsync = false;
    pooled.skipAsyncPoll = false;
    pooled.blockedOn = null;
    pooled.waitToken = null;
    pooled.deferredAsync = null;
    pooled.lastThrowToWaitIndex = null;
    pooled.directDepth = 0;
    pooled.inAccelerator = false;
    pooled.capabilityLocked = false;
    pooled.runQueueCap = -1;
    pooled.deviceErrno = 0;
    // W29M: the pooled fiber is drained at every checkin, so both legs are
    // already clear on the steady path; skip the volatile store and the
    // (allocating) queue drain unless there is work to do.
    if (pooled.allocCounter.get() != 0L) {
      pooled.allocCounter.set(0L);
    }
    pooled.allocLimitEnabled = false;
    pooled.yields = 0L;
    pooled.framesPushed = 0L;
    pooled.stmTxnCache = null;
    if (pooled.hasPendingAsync()) {
      pooled.drainPendingAsync();
    }
    // Explicit-stack banks were retained by {@code resetForUpcallPoolReuse}
    // at checkin when small and idle (W29K: no regrow); otherwise they were
    // returned by {@code releaseDoneStorage} and the fresh-fiber initial
    // window is restored here. Fail-closed: a fiber that no longer fits is
    // retired and the caller allocates fresh.
    // All poll ground state above is cleared (delivering/skip/deferred/
    // queue/limit), so republish the summary word when it may be stale: a
    // stale SKIP/QUEUED bit would otherwise survive into the next callback's
    // first poll check (INV-RTS-002). Skipped only when the summary is
    // already zero and every leg recomputes zero (no observable change).
    // P0: quiet-carry skips the fiber-private legs of that probe; the
    // capability-inbox leg is always re-examined, and any doubt takes the
    // full probe. See Note [Quiet-carry upcall poll probe].
    boolean quietCarry =
        slot.quietPollCarry && slot.quietFiber == pooled && pooled.capId == slot.quietCapId;
    boolean needRefresh;
    if (quietCarry) {
      int capId = pooled.capId;
      needRefresh =
          capId >= 0 && capId < subSched.caps.size() && subSched.caps.get(capId).inboxPending;
      upcallPollCarryHits++;
    } else {
      needRefresh = upcallPollRefreshNeeded(pooled, subSched);
    }
    if (needRefresh) {
      pooled.refreshPollFlags();
    }
    if (!slot.hasStorage) {
      if (!pooled.reserve(64, 64)) {
        slot.fiber = null;
        slot.hasStorage = false;
        clearUpcallQuietCarry(slot);
        try {
          subSched.finishUpcallFiber(pooled);
        } catch (RuntimeException | Error ignored) {
          // Best effort: the stale fiber is dropped either way.
        }
        return null;
      }
    }
    return pooled;
  }

  /**
   * See Note [Quiet-carry upcall poll probe]: drop the carry when the slot
   * fiber is replaced or retired, so no later checkout can mistake a new
   * fiber for the certified one (the identity check would already fail, but
   * clearing also releases the old fiber instead of pinning it idle).
   */
  private static void clearUpcallQuietCarry(PooledUpcall slot) {
    slot.quietPollCarry = false;
    slot.quietFiber = null;
    slot.quietCapId = 0;
  }

  /**
   * W29K: true when {@link Fiber#refreshPollFlags} may change the summary
   * word. The pooled fiber is carrier-confined while idle, so every leg is
   * owner-local except the capability inbox (standalone fibers never mount,
   * hence the scheduler-caps leg). Skipping a recompute that yields the
   * current zero is observably identical.
   */
  private static boolean upcallPollRefreshNeeded(Fiber f, Scheduler s) {
    if (f.pollFlags != 0
        || f.deliveringAsync
        || f.skipAsyncPoll
        || f.allocLimitEnabled
        || f.yieldToScheduler
        || f.deferredAsync != null
        || f.hasPendingAsync()) {
      return true;
    }
    int id = f.capId;
    return id >= 0 && id < s.caps.size() && s.caps.get(id).inboxPending;
  }

  /**
   * Check a pooled fiber back in. Mirrors {@code finishUpcallFiber} (DONE +
   * throwTo unlink + dead-ack, so parked senders observe the same
   * {@code "dead"} outcome) minus the registry removal, then clears every
   * closure reference (INV-HEAP-002). A parked-then-aborted fiber has its
   * wait cancelled first so no live waiter can corrupt the next checkout.
   */
  private static void checkinUpcallFiber(Scheduler subSched, Fiber sub, PooledUpcall slot) {
    // W29K: a callback that completed synchronously on the pooled fiber with
    // no waiters and no async residue publishes DONE + dead-ack exactly as
    // the locked path (the unlink is a proven no-op here: blockedOn null and
    // no stale wait-index edge), skipping both RtsLock acquisitions. Any
    // block, waiter, or async residue takes the exact legacy locked path.
    // W29M: evaluated once: the residue/waiter probe costs an index lookup
    // and both the DONE fast path below and the ack skip need it. One read
    // is also more self-consistent than two (a waiter linking between two
    // reads would be unlinked by neither path but acked by one).
    // P0: the global emptiness probe short-circuits the per-target map probe
    // on the steady path: an empty index proves no waiter for any fiber, so
    // {@code hasWaiters} would answer false. A non-empty index falls through
    // to the exact per-target probe, so waiter delivery is never skipped.
    // See Note [Quiet-carry upcall poll probe].
    boolean needsAckThrowers =
        sub.deferredAsync != null
            || sub.hasPendingAsync()
            || (!subSched.throwToWaitIndex.isEmpty()
                && subSched.throwToWaitIndex.hasWaiters(sub));
    boolean syncFast =
        RtsSwitchPoints.isSingleCapability()
            && sub.state == FiberState.RUNNING
            && sub.blockedOn == null
            && sub.waitToken == null
            && sub.lastThrowToWaitIndex == null
            && !needsAckThrowers;
    if (syncFast) {
      sub.state = FiberState.DONE;
    } else {
      try {
        if (sub.state == FiberState.BLOCKED || sub.blockedOn != null || sub.waitToken != null) {
          sub.clearBlockForAsync();
        }
      } catch (RuntimeException | Error ignored) {
        // Best effort: the clears below still detach every reference.
      }
      synchronized (RtsLock.LOCK) {
        sub.state = FiberState.DONE;
        subSched.unlinkThrowToWaiter(sub.blockedOn, sub);
      }
    }
    // W29M: the steady-state callback leaves no async residue and no
    // waiter (syncFast already proved the index empty above, and the locked
    // path unlinked under RtsLock). Skipping ackThrowers then is observably
    // identical: with empty deferred/pending queues and no waiters it only
    // clears deferredLostToken, records a trace line, and takes the
    // uncontended lock. Any residue or waiter takes the exact legacy path.
    if (needsAckThrowers) {
      try {
        subSched.ackThrowers(sub, "dead");
      } catch (RuntimeException | Error ignored) {
        // Best effort: waiter acknowledgement never blocks pool return.
      }
    } else {
      sub.deferredLostToken = null;
    }
    // W29K: retain small idle banks (skips the per-callback free + regrow);
    // grown/spilled/non-empty fibers keep the exact legacy release.
    slot.hasStorage = sub.resetForUpcallPoolReuse();
    if (sub.hasPendingAsync()) {
      try {
        sub.drainPendingAsync();
      } catch (RuntimeException | Error ignored) {
        // Best effort: the queue is already detached above.
      }
    }
    sub.raised = null;
    sub.next = null;
    sub.blockedOn = null;
    sub.waitToken = null;
    sub.deferredAsync = null;
    sub.lastThrowToWaitIndex = null;
    sub.mask = Abi.UNMASKED;
    sub.deliveringAsync = false;
    sub.skipAsyncPoll = false;
    sub.directDepth = 0;
    sub.inAccelerator = false;
    sub.capabilityLocked = false;
    sub.deviceErrno = 0;
    // Publish the cleared poll summary now (see the checkout note): the
    // slot may sit idle across callbacks, and no reader should observe a
    // stale SKIP/QUEUED bit from the finished callback. Skipped only when
    // the summary is already zero and every leg recomputes zero.
    if (upcallPollRefreshNeeded(sub, subSched)) {
      sub.refreshPollFlags();
    }
    // P0: record the quiet-carry for the next checkout. Both exit paths
    // converge here with the same post-state (DONE published, waiters
    // unlinked and acked, queues drained, references cleared, summary
    // published), so the carry keys off that post-state — a clean summary —
    // rather than which path published it. The idle fiber is unreachable
    // for new fiber-private async state; a dirty summary clears the carry
    // so the next checkout takes the full legacy probe.
    // See Note [Quiet-carry upcall poll probe].
    slot.quietPollCarry = sub.pollFlags == 0;
    slot.quietFiber = sub;
    slot.quietCapId = sub.capId;
    slot.inUse = false;
  }

  /**
   * W21-4 whole-callback {@code $direct} fast path: when the forced head is
   * a fresh first-order function (an {@code Info FUNCTION} or a captur-less
   * {@code Pap}) and every boxed argument forms one saturated application
   * whose callee exposes a compiled scalar {@code $direct} entry, push the
   * single return frame and invoke it with the full lanes at once instead
   * of one {@code Stop.frame} + generic {@code Apply} per argument. Boxes
   * travel whole in the reference lanes exactly as the saturated
   * {@code Apply.tryDirectRef} path passes them (the callee unwraps); both
   * the pure reference shapes {@code (0,1..3)} and the {@code IO} shapes
   * {@code (0,1..3)} plus one trailing erased {@code void#} formal engage.
   * Gates ({@link
   * Apply#drainGateOpen}, arity, lane shape, entry, grant) and the grant
   * protocol mirror {@code Apply.tryDirectVoid} exactly; any
   * non-{@code RETURN} status flows through the shared
   * {@code runApplyStatus} drive, so parking/enter behavior is identical and
   * only the immediate-{@code RETURN} path skips the dispatcher. Anything
   * else (captured lanes, non-box args, arity/lane mismatch) misses to the
   * generic loop with zero state change.
   *
   * @return the direct status, or {@link Integer#MIN_VALUE} on miss
   */
  private static int tryDirectUpcall(Fiber sub, Object head, Object[] boxedArgs) {
    int n = boxedArgs.length;
    if (n < 1 || n > 3) {
      return Integer.MIN_VALUE;
    }
    return tryDirectUpcallCore(
        sub,
        head,
        boxedArgs[0],
        n > 1 ? boxedArgs[1] : null,
        n > 2 ? boxedArgs[2] : null,
        n);
  }

  /**
   * W29K: allocation-free {@code $direct} probe for the 1-2 arg specialized
   * FFM entries (no {@code Object[]} assembly). Shares the exact gate with
   * {@link #tryDirectUpcall} via {@link #tryDirectUpcallCore}.
   *
   * @return the direct status, or {@link Integer#MIN_VALUE} on miss
   */
  private static int tryDirectUpcallN(Fiber sub, Object head, Object a0, Object a1, int n) {
    if (n < 1 || n > 2) {
      return Integer.MIN_VALUE;
    }
    return tryDirectUpcallCore(sub, head, a0, a1, null, n);
  }

  /**
   * W29M: {@link #tryDirectUpcallCore} hit whose Stop frame was already
   * popped inline (the caller must NOT run it through {@link #runApplyStatus}).
   */
  private static final int DIRECT_INLINE_DONE = Integer.MIN_VALUE + 1;

  /**
   * W29K: shared {@code $direct} gate for the array and allocation-free
   * probes. Both the pure reference shapes {@code (0,1..3)} and the {@code
   * IO} shapes {@code (0,1..3)} plus one trailing erased {@code void#} formal
   * engage: an {@code IO} callback's {@code pap.arityLeft == n + 1} with
   * {@code fun.formalArity == n + 1} saturates the same {@code $direct} entry
   * (the void actual is erased at the {@code $direct} level, exactly as
   * {@code Apply.tryDirectVoid} saturates it). {@code Info} carries no
   * per-formal representation (void formals occupy no lane), so the {@code
   * IO} shape is proven by the lane/formal counts: zero captured lanes plus
   * exactly one zero-width trailing formal.
   */
  private static int tryDirectUpcallCore(
      Fiber sub, Object head, Object a0, Object a1, Object a2, int n) {
    Object target = head;
    if (target instanceof Info info && info.kind == Abi.FUNCTION) {
      target = Pap.ofFunction(info);
    }
    if (!(target instanceof Pap pap)) {
      return Integer.MIN_VALUE;
    }
    if (pap.wordCount() != 0 || pap.refCount() != 0) {
      return Integer.MIN_VALUE;
    }
    boolean ioArity;
    if (pap.arityLeft == n) {
      ioArity = false;
    } else if (pap.arityLeft == n + 1) {
      ioArity = true;
    } else {
      return Integer.MIN_VALUE;
    }
    Info fun = pap.fun;
    if (fun == null || fun.wordArgs != 0 || fun.refArgs != n || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (ioArity && fun.formalArity != n + 1) {
      return Integer.MIN_VALUE;
    }
    if (!(a0 instanceof Con)) {
      return Integer.MIN_VALUE;
    }
    if (n > 1 && !(a1 instanceof Con)) {
      return Integer.MIN_VALUE;
    }
    if (n > 2 && !(a2 instanceof Con)) {
      return Integer.MIN_VALUE;
    }
    if (!Apply.drainGateOpen(sub)) {
      return Integer.MIN_VALUE;
    }
    if (!sub.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    // W29M: the canonical frame (zero allocation); identity-compared
    // against this same instance at the inline-pop check below.
    Info stop = UPCALL_STOP_0_1;
    sub.pushInfo(stop);
    int st;
    try {
      if (n == 1) {
        st = fun.invokeDirectR1(sub, a0);
      } else if (n == 2) {
        st = fun.invokeDirectR2(sub, a0, a1);
      } else {
        st = fun.invokeDirectR3(sub, a0, a1, a2);
      }
    } catch (RuntimeException | Error t) {
      sub.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      // BLOCK leaves the depth zeroed via the park path, exactly as in
      // Apply.tryDirectVoid: every other status releases the grant here and
      // the shared runApplyStatus drive observes identical state.
      sub.leaveDirect();
    }
    if (st == Abi.RETURN && sub.rsp == 1 && sub.rs[0] == stop) {
      // W29M: the direct callee consumed its args and returned with only
      // the Stop frame we just pushed left: pop it inline (exactly the
      // runApplyStatus(RETURN) step: popR with causal truncation) and skip
      // the runApplyStatus + Dispatcher round trip. Any deeper stack takes
      // the legacy path below, unchanged.
      sub.popR();
      upcallInlinePops++;
      return DIRECT_INLINE_DONE;
    }
    return st;
  }

  /**
   * Test seam: evaluate an upcall closure exactly as a C callback would
   * (pool checkout, fast path, reset, checkin). Package-visible for the
   * W21-4 check; production entries are the native upcall paths above.
   */
  static Object evalUpcallForTest(Object closure, Object[] boxedArgs) {
    return evalUpcallClosure(closure, boxedArgs);
  }

  /** Test seam: the carrier pool fiber currently installed, or null. */
  static Fiber pooledUpcallFiberForTest() {
    return fastCarrierState().upcallPool.fiber;
  }

  /** Test seam: whether the carrier pool fiber is currently checked out. */
  static boolean pooledUpcallInUseForTest() {
    return fastCarrierState().upcallPool.inUse;
  }

  /** Test seam: pooled checkouts since the last reset. */
  static long upcallPoolHitsForTest() {
    return upcallPoolHits;
  }

  /** Test seam: quiet-carry poll-probe engagements since the last reset. */
  static long upcallPollCarryHitsForTest() {
    return upcallPollCarryHits;
  }

  /** Test seam: whole-callback {@code $direct} engagements since the last reset. */
  static long upcallDirectHitsForTest() {
    return upcallDirectHits;
  }

  /** Test seam: W29M inline Stop pops since the last reset. */
  static long upcallInlinePopsForTest() {
    return upcallInlinePops;
  }

  /** Test seam: reset the W21-4 pool counters. */
  static void resetUpcallPoolStatsForTest() {
    upcallPoolHits = 0L;
    upcallDirectHits = 0L;
    upcallInlinePops = 0L;
    upcallPollCarryHits = 0L;
  }

  /**
   * Test seam: retire the installed pool fiber with exact finish semantics
   * (used to isolate test sections). No-op while checked out.
   */
  static void retireUpcallPoolForTest() {
    PooledUpcall slot = fastCarrierState().upcallPool;
    if (slot.inUse || slot.fiber == null) {
      return;
    }
    Fiber stale = slot.fiber;
    slot.fiber = null;
    clearUpcallQuietCarry(slot);
    try {
      UPCALL_SCHEDULER.get().finishUpcallFiber(stale);
    } catch (RuntimeException | Error ignored) {
      // Best effort: the slot is cleared either way.
    }
  }

  /**
   * W29K: shared upcall session for the array and allocation-free bodies. The
   * carrier slot, scheduler, fibers, and entry stdio sequence travel here so
   * entry and exit stay identical for every specialized FFM shape.
   */
  private static final class UpcallEnter {
    Scheduler subSched;
    PooledUpcall slot;
    Fiber sub;
    boolean pooled;
    Fiber callingFiber;
    Fiber prevBound;
    long entrySeq;
    /**
     * Slot 5 single-probe carrier session: pinned on entry, used for the
     * bound swap and the exit restore, nulled at exit (INV-HEAP-002: no
     * caller state survives the return into C).
     * See Note [Single-probe carrier session] in DeviceErrno.
     */
    Object errnoPin;
  }

  /**
   * W29K: shared upcall entry (moved verbatim from {@link #evalUpcallClosure}).
   * Marks C stdio dirty, resolves the carrier scheduler (cached in the pool
   * slot after the first callback on this carrier), refuses C-finalizer
   * re-entry, checks out the pool fiber, and binds it.
   */
  private static UpcallEnter enterUpcall() {
    // P2-5/W29J follow-up: C ran immediately before this upcall entry, so
    // the cell is already dirty on the steady path: only transition
    // false -> true (a volatile load when dirty, zero atomic RMW) and
    // record the sequence. A pure callback then adds zero native fflush
    // calls (the exit drain below skips an unchanged sequence), while
    // isCStdioDirty() stays true for any later Haskell fd write or
    // shutdown flush. Fd output inside the callback already drains
    // directly, and a C downcall inside marks again (unconditional bumps),
    // so the exit edge observes it and ordering is unchanged.
    if (!isCStdioDirty()) {
      markCStdioDirty();
    }
    // W29N: the carrier slot lives in the stripe-cached CarrierFfiState
    // (one fewer ThreadLocalMap probe per callback than UPCALL_POOL).
    PooledUpcall slot = fastCarrierState().upcallPool;
    // W29M: outermost entries reuse the carrier slot's session (allocated
    // once per carrier thread); only nested re-entrant callbacks allocate.
    UpcallEnter e;
    if (slot.inUse) {
      e = new UpcallEnter();
      e.slot = slot;
    } else {
      e = slot.session;
      if (e == null) {
        e = new UpcallEnter();
        e.slot = slot;
        slot.session = e;
      }
    }
    e.entrySeq = CSTDIO_DIRTY_SEQ.get();
    Scheduler subSched = slot.sched;
    if (subSched == null) {
      subSched = UPCALL_SCHEDULER.get();
      slot.sched = subSched;
    }
    e.subSched = subSched;
    // W29M: single ThreadLocal read for the whole entry: the previous
    // binding doubles as the calling fiber (scheduler propagation below)
    // and the restore point (exit unbind), so the set below needs no
    // second get. W29N: the stripe-cached getBound skips ThreadLocalMap.
    // Slot 5: pin the carrier cell once and read the bound fiber from the
    // pin (one probe for get+set, not two; the exit restores through the
    // same pin with zero probes).
    // See Note [Single-probe carrier session] in DeviceErrno.
    Object errnoPin = DeviceErrno.pinCarrierCell();
    e.errnoPin = errnoPin;
    Fiber callingFiber = DeviceErrno.pinnedGetBound(errnoPin);
    e.callingFiber = callingFiber;
    if (callingFiber != null && callingFiber.scheduler != null) {
      subSched.programName = callingFiber.scheduler.programName;
      // D-075/D-076: propagate the calling scheduler's stack limit so upcall
      // fibers keep the program's --stack-limit shape.
      subSched.setConfiguredStackLimit(callingFiber.scheduler.configuredStackLimit());
    } else if (subSched.programName == null) {
      subSched.programName = Main.activeProgramName != null ? Main.activeProgramName : "ghc-jvm";
    }
    if (subSched.configuredStackLimit() == Abi.DEFAULT_STACK_LIMIT
        && Scheduler.lastRootStackLimit() != Abi.DEFAULT_STACK_LIMIT) {
      subSched.setConfiguredStackLimit(Scheduler.lastRootStackLimit());
    }
    // W29M: the static depth probe skips the ThreadLocal lookup on the
    // steady path (zero while no C finalizer is in flight anywhere).
    if (C_FINALIZER_DEPTH.get() != 0 && Boolean.TRUE.equals(IN_C_FINALIZER.get())) {
      fatalCFinalizerCalledBack(subSched.programName != null ? subSched.programName : "ghc-jvm");
    }
    // W21-4: outermost callback reuses the carrier pool fiber; a nested
    // re-entrant callback observes inUse and takes the exact legacy path.
    Fiber sub;
    boolean pooled;
    if (!slot.inUse) {
      Fiber reuse = checkoutUpcallFiber(subSched, slot);
      if (reuse != null) {
        sub = reuse;
        upcallPoolHits++;
      } else {
        sub = subSched.newUpcallFiber();
        slot.fiber = sub;
        slot.hasStorage = false;
        // A fresh fiber has no certified state: the next checkout takes the
        // full legacy probe (see Note [Quiet-carry upcall poll probe]).
        clearUpcallQuietCarry(slot);
      }
      slot.inUse = true;
      pooled = true;
    } else {
      sub = subSched.newUpcallFiber();
      pooled = false;
    }
    e.sub = sub;
    e.pooled = pooled;
    DeviceErrno.pinnedSetBound(errnoPin, sub);
    e.prevBound = callingFiber;
    return e;
  }

  /**
   * W29K: shared upcall exit (moved verbatim from {@link #evalUpcallClosure}).
   * Unbinds, checks the pool fiber back in (or finishes the nested one), and
   * drains C stdio only when the callback dirtied it past the entry sequence.
   */
  private static void exitUpcall(UpcallEnter e) {
    // Slot 5: restore through the entry pin (zero probes); the pin itself
    // is nulled below with the other session refs.
    DeviceErrno.pinnedSetBound(e.errnoPin, e.prevBound);
    if (e.pooled) {
      checkinUpcallFiber(e.subSched, e.sub, e.slot);
    } else {
      e.subSched.finishUpcallFiber(e.sub);
    }
    // W29M: the carrier slot's session is reused across callbacks, so drop
    // its fiber references at exit (the pool slot already retains the idle
    // fiber itself); a one-shot nested session simply becomes garbage.
    // INV-HEAP-002: no caller closure survives the return into C.
    e.sub = null;
    e.callingFiber = null;
    e.prevBound = null;
    e.errnoPin = null;
    // P2-5 edge: the Haskell callback may have dirtied C stdio (e.g. a
    // putchar FFI); drain before returning to native C. W29J: skip the
    // drain when the sequence is unchanged since upcall entry: fd writers
    // inside the callback drained directly, and only a C downcall inside
    // the callback can dirty the cell again.
    if (CSTDIO_DIRTY_SEQ.get() != e.entrySeq) {
      flushCStdioIfNeeded();
    }
  }

  private static Object evalUpcallClosure(Object closure, Object[] boxedArgs) {
    UpcallEnter e = enterUpcall();
    try {
      return runUpcallArray(e, closure, boxedArgs);
    } finally {
      exitUpcall(e);
    }
  }

  /**
   * W29K: 1-arg allocation-free upcall body (no {@code Object[1]} assembly).
   * The specialized {@code handleUpcallInt1}/{@code handleUpcallLong1} (and
   * void) entries route here; abort, nesting, masking, and exit-flush
   * semantics are identical to {@link #evalUpcallClosure} via the shared
   * session and tail.
   */
  private static Object evalUpcallClosure1(Object closure, Object arg0) {
    return evalUpcallClosureN(closure, arg0, null, 1);
  }

  /**
   * W29K: 2-arg allocation-free upcall body. The specialized {@code
   * handleUpcallInt2}/{@code handleUpcallLong2} entries route here.
   */
  private static Object evalUpcallClosure2(Object closure, Object a0, Object a1) {
    return evalUpcallClosureN(closure, a0, a1, 2);
  }

  /** W29K: shared 1-2 arg body behind {@link #evalUpcallClosure1/2}. */
  private static Object evalUpcallClosureN(Object closure, Object a0, Object a1, int n) {
    UpcallEnter e = enterUpcall();
    try {
      return runUpcallN(e, closure, a0, a1, n);
    } finally {
      exitUpcall(e);
    }
  }

  /**
   * W29K package seam: allocate a real FFM upcall stub (global arena) for the
   * Gate-1 round-trip. Production wrapper/export paths bind their own arenas.
   */
  static Addr allocateUpcallStubForTest(
      Object closureOrHptr, boolean isStablePtr, String typeDesc) {
    return allocateUpcallStub(closureOrHptr, isStablePtr, typeDesc);
  }

  /**
   * W29K: array-args upcall body (moved verbatim from {@link
   * #evalUpcallClosure}, with the shared tail factored into {@link
   * #finishUpcallValue}).
   */
  private static Object runUpcallArray(UpcallEnter e, Object closure, Object[] boxedArgs) {
    Fiber sub = e.sub;
    Scheduler subSched = e.subSched;
    Object val = closure;
      if (val instanceof Info info && info.kind == Abi.FUNCTION) {
        val = Pap.ofFunction(info);
      }
    if (val instanceof Thunk || val instanceof ApStack) {
      int rc = forceThunk(sub, subSched, val);
      if (rc != Abi.DONE) {
        propagateSubAbort(sub, subSched, e.callingFiber);
        return null;
      }
      val = sub.r[0];
    }
    int directStatus = tryDirectUpcall(sub, val, boxedArgs);
    if (directStatus != Integer.MIN_VALUE) {
      upcallDirectHits++;
      int rc =
          directStatus == DIRECT_INLINE_DONE
              ? Abi.DONE
              : runApplyStatus(sub, subSched, directStatus);
      if (rc != Abi.DONE) {
        propagateSubAbort(sub, subSched, e.callingFiber);
        return null;
      }
      val = sub.r[0];
    } else {
      for (Object arg : boxedArgs) {
        if (val instanceof Info info && info.kind == Abi.FUNCTION) {
          val = Pap.ofFunction(info);
        }
        sub.pushInfo(UPCALL_STOP_0_1);
        int st = Apply.applyRef(sub, val, arg);
        int rc = runApplyStatus(sub, subSched, st);
        if (rc != Abi.DONE) {
          propagateSubAbort(sub, subSched, e.callingFiber);
          return null;
        }
        val = sub.r[0];
      }
    }
    return finishUpcallValue(e, val);
  }

  /**
   * W29K: 1-2 arg upcall body without any {@code Object[]} assembly. The
   * {@code $direct} probe, the 1-2 {@code applyRef} fallback, and the abort
   * protocol mirror {@link #runUpcallArray} exactly; the value tail is the
   * shared {@link #finishUpcallValue}.
   */
  private static Object runUpcallN(UpcallEnter e, Object closure, Object a0, Object a1, int n) {
    Fiber sub = e.sub;
    Scheduler subSched = e.subSched;
    Object val = closure;
    if (val instanceof Info info && info.kind == Abi.FUNCTION) {
      val = Pap.ofFunction(info);
    }
    if (val instanceof Thunk || val instanceof ApStack) {
      int rc = forceThunk(sub, subSched, val);
      if (rc != Abi.DONE) {
        propagateSubAbort(sub, subSched, e.callingFiber);
        return null;
      }
      val = sub.r[0];
    }
    int directStatus = tryDirectUpcallN(sub, val, a0, a1, n);
    if (directStatus != Integer.MIN_VALUE) {
      upcallDirectHits++;
      int rc =
          directStatus == DIRECT_INLINE_DONE
              ? Abi.DONE
              : runApplyStatus(sub, subSched, directStatus);
      if (rc != Abi.DONE) {
        propagateSubAbort(sub, subSched, e.callingFiber);
        return null;
      }
      val = sub.r[0];
    } else if (n == 1) {
      if (val instanceof Info info && info.kind == Abi.FUNCTION) {
        val = Pap.ofFunction(info);
      }
      sub.pushInfo(UPCALL_STOP_0_1);
      int st = Apply.applyRef(sub, val, a0);
      int rc = runApplyStatus(sub, subSched, st);
      if (rc != Abi.DONE) {
        propagateSubAbort(sub, subSched, e.callingFiber);
        return null;
      }
      val = sub.r[0];
    } else {
      if (val instanceof Info info && info.kind == Abi.FUNCTION) {
        val = Pap.ofFunction(info);
      }
      sub.pushInfo(UPCALL_STOP_0_1);
      int st = Apply.applyRef(sub, val, a0);
      int rc = runApplyStatus(sub, subSched, st);
      if (rc != Abi.DONE) {
        propagateSubAbort(sub, subSched, e.callingFiber);
        return null;
      }
      val = sub.r[0];
      if (val instanceof Info info2 && info2.kind == Abi.FUNCTION) {
        val = Pap.ofFunction(info2);
      }
      sub.pushInfo(UPCALL_STOP_0_1);
      int st2 = Apply.applyRef(sub, val, a1);
      int rc2 = runApplyStatus(sub, subSched, st2);
      if (rc2 != Abi.DONE) {
        propagateSubAbort(sub, subSched, e.callingFiber);
        return null;
      }
      val = sub.r[0];
    }
    return finishUpcallValue(e, val);
  }

  /**
   * W29K: shared value tail (moved verbatim from {@link #evalUpcallClosure}):
   * force a returned thunk, wrap a bare function, and apply the trailing
   * {@code void#} formal when the callback result is still unsaturated.
   */
  private static Object finishUpcallValue(UpcallEnter e, Object val) {
    Fiber sub = e.sub;
    Scheduler subSched = e.subSched;
    // W29M: constructor results are already WHNF (never Thunk, ApStack,
    // Info, or Pap): return immediately without the three failed probes.
    if (val instanceof Con) {
      return val;
    }
    if (val instanceof Thunk || val instanceof ApStack) {
      int rc = forceThunk(sub, subSched, val);
      if (rc != Abi.DONE) {
        propagateSubAbort(sub, subSched, e.callingFiber);
        return null;
      }
      val = sub.r[0];
    }
    if (val instanceof Info info && info.kind == Abi.FUNCTION) {
      val = Pap.ofFunction(info);
    }
    if (val instanceof Pap) {
      sub.pushInfo(UPCALL_STOP_0_1);
      int st = Apply.applyVoid(sub, val);
      int rc = runApplyStatus(sub, subSched, st);
      if (rc != Abi.DONE) {
        propagateSubAbort(sub, subSched, e.callingFiber);
        return null;
      }
      val = sub.r[0];
      if (val instanceof Thunk || val instanceof ApStack) {
        int rc2 = forceThunk(sub, subSched, val);
        if (rc2 != Abi.DONE) {
          propagateSubAbort(sub, subSched, e.callingFiber);
          return null;
        }
        val = sub.r[0];
      }
    }
    return val;
  }

  /** Linked {@code GHC.Internal.TopHandler.flushStdHandles} entry, when the
   * program exports it (registered once per linked program, like the
   * foreign-export table). Null when absent: the exit path then keeps its
   * previous Java/C stdio flushing only. */
  private static volatile Info shutdownFlushInfo = null;

  /**
   * Register the linked shutdown-flush entry for C-driven callback exits.
   * Called once per linked program by the launcher after a successful
   * link; a null entry keeps the previous flush behavior.
   */
  public static void registerShutdownFlush(Info flush) {
    shutdownFlushInfo = flush;
  }

  /**
   * Native {@code shutdownHaskellAndExit} for a C-driven callback: an
   * uncaught {@code ExitSuccess} / {@code ExitFailure n} escaping a
   * {@code foreign export ccall} top-level {@code IO} callback (e.g. C
   * {@code main} calling {@code hsmain}) terminates the process with
   * that exit code instead of returning into C. Never returns when it
   * fires: buffered Java and C stdio are flushed first.
   */

  private static void exitIfUncaughtExitCode(Fiber sub, Scheduler subSched) {
    if (sub == null || sub.raised == null || !HsException.USER.equals(sub.raised.tag())) {
      return;
    }
    // The thrown value is usually an unevaluated thunk (throwIO does not
    // force its argument), and throwIO wraps it in a SomeException
    // existential: settle each layer to WHNF and look through the wrapper
    // exactly as the top handler's pattern match would before deciding
    // whether the value is an ExitCode.
    Integer codeObj = TopHandler.exitCode(sub.raised.payload(), subSched);
    if (codeObj == null) {
      return;
    }
    int code = codeObj;
    // Pinned shutdown order: run the compiled flushStdHandles IO first so
    // buffered Haskell stdout/stderr reach the descriptors, then flush
    // Java and C stdio exactly as the main-path shutdown does.
    runShutdownFlush(subSched);
    // P2-5: C may run between nested callbacks right up to the exit;
    // re-mark before the terminal drain.
    markCStdioDirty();
    flushCStdioIfNeeded();
    System.out.flush();
    System.err.flush();
    System.exit(code);
  }

  /**
   * Best-effort run of the registered {@code flushStdHandles} IO action
   * on the callback scheduler before a foreign-export exit. Mirrors the
   * main-path shutdown flush (same entry, same fuel/stack shape, same
   * scheduler); any abort or host error is ignored and the Java/C stdio
   * flushes below still run.
   */
  private static void runShutdownFlush(Scheduler subSched) {
    Info flush = shutdownFlushInfo;
    if (flush == null || subSched == null) {
      return;
    }
    // D-075/D-076: propagate the calling/main scheduler's limit before the
    // flush root inherits it.
    Fiber callingFiber = DeviceErrno.getBound();
    if (callingFiber != null && callingFiber.scheduler != null) {
      subSched.setConfiguredStackLimit(callingFiber.scheduler.configuredStackLimit());
    } else if (subSched.configuredStackLimit() == Abi.DEFAULT_STACK_LIMIT
        && Scheduler.lastRootStackLimit() != Abi.DEFAULT_STACK_LIMIT) {
      subSched.setConfiguredStackLimit(Scheduler.lastRootStackLimit());
    }
    Fiber f = null;
    try {
      // D-076: run at the scheduler's configured limit instead of a second
      // literal, so newRoot does not overwrite it and the flush keeps the
      // run's stack shape.
      f = subSched.newRoot(0, Abi.DEFAULT_FUEL, subSched.configuredStackLimit(), false, flush, false);
      driveSubFiber(f, subSched);
    } catch (RuntimeException | Error e) {
      // Best effort only.
    } finally {
      if (f != null) {
        try {
          subSched.finishUpcallFiber(f);
        } catch (RuntimeException | Error e) {
          // Best effort only.
        }
      }
    }
  }

  /**
   * Settle a thrown payload to WHNF for {@code ExitCode} matching:
   * chase published indirections, and force an unevaluated thunk on a
   * fresh upcall fiber. Anything that cannot be settled safely
   * (blackholes, evaluation aborts, host errors) keeps the original
   * payload, which then simply does not match and the abort propagates
   * as before.
   */
  static Object settleExitPayload(Object payload, Scheduler subSched) {
    Object cur = payload;
    for (int depth = 0; depth < 8; depth++) {
      if (!(cur instanceof Thunk t)) {
        return cur;
      }
      int state = t.stateAcquire();
      if (state == Thunk.INDIRECTION) {
        Object next = t.payload();
        if (next == null) {
          return cur;
        }
        cur = next;
      } else if (state == Thunk.UNEVALUATED && subSched != null) {
        Fiber f = subSched.newUpcallFiber();
        try {
          f.pushInfo(Stop.frame(0, 1));
          f.r[0] = cur;
          f.next = ReEnter.frame();
          if (driveSubFiber(f, subSched) != Abi.DONE) {
            return cur;
          }
          cur = f.r[0];
        } catch (RuntimeException | Error e) {
          return cur;
        } finally {
          subSched.finishUpcallFiber(f);
        }
      } else {
        return cur;
      }
    }
    return cur;
  }

  /**
   * True exactly for a {@code SomeException} constructor value (the
   * plain or unit-prefixed name {@link #unwrapSomeException} looks
   * through). The terminal handler uses it to recognise the outermost
   * layer worth retaining as the rendering root before unwrapping.
   */
  static boolean isSomeExceptionCon(Object payload) {
    if (!(payload instanceof Con con) || con.info == null || con.info.name == null) {
      return false;
    }
    String name = con.info.name;
    return "GHC.Internal.Exception.Type.SomeException".equals(name)
        || name.endsWith(":GHC.Internal.Exception.Type.SomeException");
  }

  /**
   * Look through one {@code SomeException} existential layer to the
   * wrapped exception value. The constructor carries its evidence
   * (instance dictionary, callstack) ahead of the payload, so the value
   * is the LAST reference field — exactly the field a compiled
   * {@code case ... of SomeException _ _ e} binds. Anything else
   * (including a {@code SomeException} with no readable reference field)
   * passes through unchanged and simply does not match {@code ExitCode}
   * below.
   */
  static Object unwrapSomeException(Object payload) {
    if (!(payload instanceof Con con) || con.info == null || con.info.name == null) {
      return payload;
    }
    String name = con.info.name;
    boolean some =
        "GHC.Internal.Exception.Type.SomeException".equals(name)
            || name.endsWith(":GHC.Internal.Exception.Type.SomeException");
    if (!some) {
      return payload;
    }
    java.util.List<Object> refs = new java.util.ArrayList<>();
    if (con instanceof Con.R1 r1) {
      refs.add(r1.r0);
    } else if (con instanceof Con.R2 r2) {
      refs.add(r2.r0);
      refs.add(r2.r1);
    } else if (con instanceof Con.W1R1 w1r1) {
      refs.add(w1r1.r0);
    } else if (con instanceof Con.R3 r3) {
      refs.add(r3.r0);
      refs.add(r3.r1);
      refs.add(r3.r2);
    } else if (con instanceof Con.R4 r4) {
      refs.add(r4.r0);
      refs.add(r4.r1);
      refs.add(r4.r2);
      refs.add(r4.r3);
    } else if (con instanceof Con.W1R2 w1r2) {
      refs.add(w1r2.r0);
      refs.add(w1r2.r1);
    } else if (con instanceof Con.W1R3 w1r3) {
      refs.add(w1r3.r0);
      refs.add(w1r3.r1);
      refs.add(w1r3.r2);
    } else if (con instanceof Con.W1R4 w1r4) {
      refs.add(w1r4.r0);
      refs.add(w1r4.r1);
      refs.add(w1r4.r2);
      refs.add(w1r4.r3);
    } else if (con instanceof Con.W2R1 w2r1) {
      refs.add(w2r1.r0);
    } else if (con instanceof Con.W2R2 w2r2) {
      refs.add(w2r2.r0);
      refs.add(w2r2.r1);
    } else if (con instanceof Con.W2R3 w2r3) {
      refs.add(w2r3.r0);
      refs.add(w2r3.r1);
      refs.add(w2r3.r2);
    } else if (con instanceof Con.W3R1 w3r1) {
      refs.add(w3r1.r0);
    } else if (con instanceof Con.R5 r5) {
      refs.add(r5.r0);
      refs.add(r5.r1);
      refs.add(r5.r2);
      refs.add(r5.r3);
      refs.add(r5.r4);
    } else if (con instanceof Con.R6 r6) {
      refs.add(r6.r0);
      refs.add(r6.r1);
      refs.add(r6.r2);
      refs.add(r6.r3);
      refs.add(r6.r4);
      refs.add(r6.r5);
    } else if (con instanceof Con.R7 r7) {
      refs.add(r7.r0);
      refs.add(r7.r1);
      refs.add(r7.r2);
      refs.add(r7.r3);
      refs.add(r7.r4);
      refs.add(r7.r5);
      refs.add(r7.r6);
    } else if (con instanceof Con.R8 r8) {
      refs.add(r8.r0);
      refs.add(r8.r1);
      refs.add(r8.r2);
      refs.add(r8.r3);
      refs.add(r8.r4);
      refs.add(r8.r5);
      refs.add(r8.r6);
      refs.add(r8.r7);
    } else if (con instanceof Con.ConN cn) {
      for (int i = 0; ; i++) {
        try {
          refs.add(cn.r(i));
        } catch (RuntimeException e) {
          break;
        }
      }
    }
    for (int i = refs.size() - 1; i >= 0; i--) {
      if (refs.get(i) != null) {
        return refs.get(i);
      }
    }
    return payload;
  }

  /**
   * The {@code Int} inside an {@code ExitFailure} constructor (one lifted
   * field holding a boxed {@code I#}). Unrecognized shapes fail closed
   * to 1: an exit code was demanded, but no code could be read.
   */
  static int exitFailureCode(Con con) {
    Object field = AdjustorTerminalCode.exitFailureField(con);
    if (field instanceof Con.W1 w1) {
      return (int) w1.w0;
    }
    if (field instanceof Number n) {
      return n.intValue();
    }
    return 1;
  }

  private static void propagateSubAbort(Fiber sub, Scheduler subSched, Fiber callingFiber) {
    exitIfUncaughtExitCode(sub, subSched);
    if (callingFiber != null) {
      if (sub.raised != null) {
        callingFiber.raised = sub.raised;
      }
      if (subSched.exitRequest != null && callingFiber.scheduler != null) {
        callingFiber.scheduler.exitRequest = subSched.exitRequest;
        subSched.exitRequest = null;
      }
      return;
    }
    // D-172: a top-level upcall (callingFiber == null) whose Haskell
    // evaluation aborted with anything but an exit code must fail loudly.
    // exitIfUncaughtExitCode above already exited on ExitSuccess/ExitFailure;
    // anything still aborted here is a non-exit failure, and returning null
    // would make every handleUpcall return variant silently answer 0/0.0/void.
    String detail = sub.raised != null ? "raised " + sub.raised : "aborted without a result";
    throw new IllegalStateException("REFUSED: top-level upcall " + detail);
  }

  private static int forceThunk(Fiber sub, Scheduler subSched, Object val) {
    if (!(val instanceof Thunk) && !(val instanceof ApStack)) {
      sub.r[0] = val;
      return Abi.DONE;
    }
    sub.pushInfo(Stop.frame(0, 1));
    sub.r[0] = val;
    sub.next = ReEnter.frame();
    return driveSubFiber(sub, subSched);
  }

  private static int runApplyStatus(Fiber sub, Scheduler subSched, int applyStatus) {
    if (applyStatus == Abi.RETURN) {
      sub.popR();
      return Abi.DONE;
    }
    if (applyStatus == Abi.ENTER) {
      sub.next = ReEnter.frame();
    }
    return driveSubFiber(sub, subSched);
  }

  private static int driveSubFiber(Fiber sub, Scheduler subSched) {
    for (;;) {
      int rc = Dispatcher.run(sub);
      if (rc != Abi.BLOCK) {
        return rc;
      }
      Capability cap0 = subSched.caps.get(0);
      while (sub.state == FiberState.BLOCKED) {
        boolean stepped = subSched.step();
        if (sub.state != FiberState.BLOCKED) {
          break;
        }
        subSched.bindCarrier(0);
        try {
          subSched.drainOwnerInbox(cap0);
        } finally {
          subSched.unbindCarrier(0);
        }
        if (sub.state != FiberState.BLOCKED) {
          break;
        }
        if (!stepped) {
          Thread.onSpinWait();
          java.util.concurrent.locks.LockSupport.parkNanos(100_000L);
        }
      }
      synchronized (RtsLock.LOCK) {
        cap0.runq.remove(sub);
        if (sub.runQueueCap == 0) {
          sub.runQueueCap = -1;
        }
        if (sub.state == FiberState.READY) {
          sub.state = FiberState.RUNNING;
        }
      }
      if (sub.state == FiberState.DONE) {
        return sub.raised != null ? Abi.RAISE : Abi.DONE;
      }
    }
  }

  /**
   * Checked C companion entry: validate the pinned manifest/image and
   * invoke the single allowlisted signed-integral export. Always-void
   * result. Delegates to {@link CheckedCompanion}; no library is loaded
   * unless this method is called. See {@link CheckedCompanion} for the
   * full contract and refusal rules.
   */
  public static void invokeCheckedC(String sha256, String symbol, String signature, long[] args) {
    CheckedCompanion.invoke(sha256, symbol, signature, args);
  }

  // Note [Checked C value safe scheduling]
  // The value-returning checked-C door (distinct grammar below; the void
  // door above is unchanged): the compiler emits this entry only for a
  // `ccall safe` checked call, and it never runs C inline on the
  // capability. Boundary validation is in-memory only (sha256/symbol
  // shape, the exact signature grammar, argument count and per-lane
  // ranges); every refusal is a deterministic `FAULT` (`f.fault`, message
  // `REFUSED:...`) before any park, lease, or worker leg. A valid call
  // snapshots the argument array and the caller's device-errno cell,
  // then queues a `SafeIoOps` native job on the safe-io lane via
  // `submitNative` (ownership and exactly-once release are the lane's:
  // `release()` wipes the snapshot, and every non-enqueue exit releases
  // without running). A `safeio-*` worker calls
  // `CheckedCompanion.invokeValue` (which re-validates provenance against
  // the pinned manifest and publishes the C errno on its own thread);
  // the returned long -- sign-extended for signed lanes, zero-extended
  // for unsigned lanes by the companion -- rides the existing
  // `MessageSafeIoComplete` word lane into `w[0]` at owner apply. A
  // negative answer is legitimate data, not an errno failure: the job
  // is a bare value result (See NativeJob#preserveErrnoOnNegativeResult
  // in SafeIoOps), so the completion errno is the caller's snapshot and
  // the cell is preserved exactly. Cancellation, pool death, capacity,
  // and park failure inherit the lane rules unchanged
  // (UNINTERRUPTIBLE while queued/in flight, loud FAILED-shaped
  // completion for not-started jobs, FAULT at submit for a dead/full
  // lane). Structural worker failure (the companion refusing) completes
  // with failure text and faults the owner, ignoring result/errno.

  /** One queued checked-value call: snapshot lanes only, no Fiber, no Addr. */
  private record CheckedValueJob(
      String sha256, String symbol, String signature, long[] args, int preservedErrno)
      implements SafeIoOps.NativeJob {
    @Override
    public long run() {
      // Worker leg (never the capability): the companion re-validates
      // sha256/symbol/signature/args against the pinned manifest, so the
      // boundary checks here are a fail-fast subset, never the authority.
      // The lane-owned snapshot is cloned so the companion can never
      // retain or mutate the array `release()` later wipes.
      return CheckedCompanion.invokeValue(sha256, symbol, signature, args.clone());
    }

    @Override
    public boolean preserveErrnoOnNegativeResult() {
      return true;
    }

    // The record accessor for `preservedErrno` satisfies this override.

    @Override
    public void release() {
      java.util.Arrays.fill(args, 0L);
    }
  }

  /**
   * Checked C companion value entry (safe scheduling only): queue one
   * allowlisted integer-returning companion call on the safe-io lane and
   * park {@code f}. Returns {@link Abi#BLOCK} (parked; the answer lands
   * in {@code w[0]} at owner apply), or {@link Abi#FAULT} (loud
   * deterministic refusal: bad sha256/symbol/signature shape, argument
   * count/range mismatch, or a lane refusal from {@code submitNative}).
   *
   * <p>Signature grammar (the whole contract, distinct from {@link
   * #invokeCheckedC}): 1..10 parameters drawn from {@code int8}, {@code
   * int16}, {@code int32}, {@code int64}, {@code uint8}, {@code uint16},
   * {@code uint32}, one result drawn from the same seven, exact
   * canonical text {@code p1,...,pn->r} with commas and no spaces --
   * or exactly {@code void->int64}, the one pinned nullary value shape,
   * carried by an empty argument array with an {@code int64} result.
   * {@code uintN} lanes map to GHC {@code wordN}. Nothing else is
   * admitted: no {@code void} result, no {@code uint64}, and no other
   * nullary shape.
   * Each {@code args[i]}
   * is carried in a {@code long} and must lie in its lane's range
   * (signed range for {@code intN}, {@code 0..2^N-1} for {@code uintN}).
   *
   * <p>Provenance is enforced where it belongs: {@code
   * CheckedCompanion.invokeValue} on the worker validates the pinned Nix
   * manifest/image for exactly ({@code sha256}, {@code symbol}, {@code
   * signature}); this boundary only narrows shapes fail-fast. A signed
   * {@code -1} answer is returned as data with the caller's errno cell
   * preserved (See Note [Checked C value safe scheduling]).
   */
  public static int invokeCheckedCValueSafe(
      Fiber f, String sha256, String symbol, String signature, long[] args) {
    if (f == null) {
      throw new NullPointerException("MallocOps fiber");
    }
    // Bound the copy even for a malformed caller, then validate the exact
    // snapshot the worker will see. The worker also checks image provenance.
    if (args == null || args.length > 10) {
      return f.fault("REFUSED: checked companion: missing or oversized argument array");
    }
    long[] snapshot = args.clone();
    try {
      CheckedCompanion.checkValueRequest(sha256, symbol, signature, snapshot);
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    return SafeIoOps.submitNative(
        f, new CheckedValueJob(sha256, symbol, signature, snapshot, f.deviceErrno));
  }

  // Note [Checked C uint8* ByteArray unsafe scheduling]
  // The pointer-parameter door is synchronous `ccall unsafe` only and
  // has no safe scheduling at all, deliberately. The carrier is the
  // guest ByteArray itself; CheckedCompanion pins it under its pin
  // monitor, exposes a bounded segment at logical offset 0 for the one
  // downcall, and unpins in a finally. A pin lifetime cannot span a
  // fiber park or a SafeIoOps queue (the carrier could be shrunk,
  // unpinned or written while queued, and a queued job would retain a
  // native view beyond the call that owns it), so `ccall safe` for
  // this shape refuses at the boundary (see
  // CheckedCompanion.checkValueRequest) and no NativeJob carrying a
  // ByteArray exists. The word result (0..255, zero-extended) is
  // returned directly to the calling capability thread for the
  // caller's Word8 lane; no errno cell is touched beyond the
  // companion's own capture session, exactly as on the synchronous
  // void door. Every refusal is a REFUSED IllegalStateException
  // thrown synchronously before any downcall and before any pin when
  // provenance fails; see CheckedCompanion.invokeByteArrayValue for
  // the full caller contract.

  /**
   * Invoke a pinned pointer companion at offset zero under unsafe
   * scheduling and return its unsigned byte result as a {@code long}.
   * Keep the carrier quiescent for the entire synchronous call.
   * {@code uint8*->uint8} takes a nonempty guest {@link ByteArray}.
   * A frozen ByteArray must already be pinned. {@code void**->uint8}
   * takes an {@link HsArray} with at least two slots. C compares private
   * tokens for the first two identities and receives no guest pointers.
   */
  public static long invokeCheckedCUint8ByteArray(
      String sha256, String symbol, String signature, Object carrier, long offset) {
    return CheckedCompanion.invokeByteArrayValue(sha256, symbol, signature, carrier, offset);
  }

  // Note [Checked C nullary void safe scheduling]
  // The default-safe door for exactly one shape: the canonical nullary
  // `void->void` checked call (zero parameters, void result) under
  // `ccall safe` -- the Haskell default safety, e.g. T7040 `printx` and
  // t25150 `hello`. It rides the identical safe machinery as the value
  // door above (boundary validation in memory only, snapshot, one
  // `SafeIoOps` native job, park, owner apply through
  // `MessageSafeIoComplete`) and never runs C inline. It is NOT the
  // synchronous `invokeCheckedC` door: that door stays `ccall unsafe`
  // only, unchanged, and this door never accepts its wider 1..8
  // parameter void grammar or any value shape.
  //
  // Return/errno protocol (fixed, tested): `run()` returns `0` on
  // success and never returns `-1`; a companion refusal throws and the
  // lane completes with failure text, faulting the owner (result and
  // errno ignored). Because the job never returns `-1`, the completion
  // errno is the lane's untouched `0` and owner apply never writes the
  // fiber's device-errno cell: the caller's cell is preserved exactly
  // on success, exactly like every other successful safe-io call. The
  // downcall's captured post-call errno is published on the worker
  // thread's own cell by the companion and deliberately not delivered
  // (a void result carries no error channel; the Haskell errno cell is
  // only ever written by the explicit errno FFI legs, which this door
  // does not touch). `w[0]` receives `0` at owner apply and the resumed
  // continuation ignores it: no value lane exists for a void call.
  // Cancellation, pool death, capacity, and park failure inherit the
  // lane rules unchanged. Every refusal is a deterministic `FAULT`
  // before any park, lease, or worker leg, and no input is mutated:
  // the caller's array is cloned before validation and the snapshot is
  // the only array the job can ever see or wipe.

  /** One queued nullary-void checked call: coordinates only, no operands. */
  private record CheckedNullaryVoidJob(String sha256, String symbol, String signature, long[] args)
      implements SafeIoOps.NativeJob {
    @Override
    public long run() {
      // Worker leg (never the capability): re-validate the exact
      // nullary shape and provenance against the pinned manifest.
      CheckedCompanion.invokeNullaryVoid(sha256, symbol, signature, args.clone());
      return 0L;
    }

    @Override
    public void release() {
      java.util.Arrays.fill(args, 0L);
    }
  }

  /**
   * Checked C companion nullary-void entry (safe scheduling only): queue
   * the single allowlisted {@code void->void} companion call on the
   * safe-io lane and park {@code f}. Returns {@link Abi#BLOCK} (parked;
   * {@code w[0]} receives {@code 0} at owner apply and the caller's
   * device-errno cell is preserved exactly), or {@link Abi#FAULT}
   * (loud deterministic refusal before any park: null or non-empty
   * argument array, or any signature other than the exact canonical
   * {@code void->void}, including the wider void grammar and every
   * value shape). See Note [Checked C nullary void safe scheduling]
   * for the full return/errno protocol.
   */
  public static int invokeCheckedCNullaryVoidSafe(
      Fiber f, String sha256, String symbol, String signature, long[] args) {
    if (f == null) {
      throw new NullPointerException("MallocOps fiber");
    }
    if (args == null || args.length != 0) {
      return f.fault("REFUSED: checked companion: nullary void safe call requires an empty argument array");
    }
    long[] snapshot = args.clone();
    try {
      CheckedCompanion.checkNullaryVoidRequest(sha256, symbol, signature, snapshot);
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    return SafeIoOps.submitNative(
        f, new CheckedNullaryVoidJob(sha256, symbol, signature, snapshot));
  }

  // Note [Checked C signed void safe scheduling]
  // The safe door for the nonempty half of the signed void grammar:
  // 1..8 signed scalar parameters (`int8`/`int16`/`int32`/`int64`)
  // and/or pointer-sized integer parameters (`intptr`/`uintptr`,
  // full-width integer values only) with a `void` result under
  // `ccall safe`. It rides the identical safe
  // machinery as the nullary door above (boundary validation in memory
  // only, argument snapshot, one `SafeIoOps` native job, park, owner
  // apply through `MessageSafeIoComplete`) and never runs C inline. It
  // is NOT the synchronous `invokeCheckedC` door (that door stays
  // `ccall unsafe` only, unchanged, admitting this grammar plus the
  // nullary shape) and NOT the nullary safe door (that door stays
  // exactly `void->void` only): this door refuses the nullary shape,
  // every value result, every unsigned scalar or native-pointer lane, and any arity
  // outside 1..8.
  //
  // Return/errno protocol (fixed, tested): identical to the nullary
  // door. `run()` returns `0` on success and never returns `-1`; a
  // companion refusal throws and the lane completes with failure text,
  // faulting the owner (result and errno ignored). Because the job
  // never returns `-1`, the completion errno is the lane's untouched
  // `0` and owner apply never writes the fiber's device-errno cell:
  // the caller's cell is preserved exactly on success. `w[0]` receives
  // `0` at owner apply and the resumed continuation ignores it: no
  // value lane exists for a void call. Cancellation, pool death,
  // capacity, and park failure inherit the lane rules unchanged. Every
  // refusal is a deterministic `FAULT` before any park, lease, or
  // worker leg, and no input is mutated: the argument count is bounded
  // (1..8) before the caller's array is cloned, the clone is validated
  // in full (sha256/symbol shape, exact signature grammar, argument
  // count and per-lane ranges) before submit, and the snapshot is the
  // only array the job can ever see or wipe (`release()` zeroes it,
  // exactly once, on every settle/refusal path the lane owns).

  /** One queued signed-void checked call: coordinates and scalar snapshot only. */
  private record CheckedSignedVoidJob(String sha256, String symbol, String signature, long[] args)
      implements SafeIoOps.NativeJob {
    @Override
    public long run() {
      // Worker leg (never the capability): re-validate the exact
      // nonempty signed-void shape, ranges and provenance against the
      // pinned manifest. The lane-owned snapshot is cloned so the
      // companion can never retain or mutate the array `release()`
      // later wipes.
      CheckedCompanion.invokeSignedVoid(sha256, symbol, signature, args.clone());
      return 0L;
    }

    @Override
    public void release() {
      java.util.Arrays.fill(args, 0L);
    }
  }

  /**
   * Checked C companion signed-void entry (safe scheduling only): queue
   * one allowlisted nonempty signed-void companion call on the safe-io
   * lane and park {@code f}. Returns {@link Abi#BLOCK} (parked; {@code
   * w[0]} receives {@code 0} at owner apply and the caller's
   * device-errno cell is preserved exactly), or {@link Abi#FAULT}
   * (loud deterministic refusal before any park: a null argument
   * array, an argument count outside 1..8, or any signature other
   * than 1..8 signed scalar ({@code int8}, {@code int16},
   * {@code int32}, {@code int64}) and/or pointer-sized integer
   * ({@code intptr}/{@code uintptr}) parameters with a {@code void}
   * result -- including the nullary {@code void->void} shape, every
   * value shape, and every unsigned or native-pointer lane). See Note [Checked C
   * signed void safe scheduling] for the full return/errno protocol.
   */
  public static int invokeCheckedCVoidSafe(
      Fiber f, String sha256, String symbol, String signature, long[] args) {
    if (f == null) {
      throw new NullPointerException("MallocOps fiber");
    }
    if (args == null || args.length < 1 || args.length > 8) {
      return f.fault(
          "REFUSED: checked companion: signed void safe call requires 1..8 arguments");
    }
    long[] snapshot = args.clone();
    try {
      CheckedCompanion.checkSignedVoidRequest(sha256, symbol, signature, snapshot);
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    return SafeIoOps.submitNative(
        f, new CheckedSignedVoidJob(sha256, symbol, signature, snapshot));
  }
}
