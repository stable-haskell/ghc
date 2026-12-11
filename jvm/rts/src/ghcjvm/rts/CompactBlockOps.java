// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;
import java.util.HashMap;
import java.util.Map;
import java.util.WeakHashMap;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ThreadLocalRandom;

/**
 * Generated-code entry points for the eight remaining compact primops (Goal 0028
 * compact-remaining slice): {@code compactContains#}, {@code compactContainsAny#},
 * {@code compactGetFirstBlock#}, {@code compactGetNextBlock#}, {@code
 * compactAllocateBlock#}, {@code compactFixupPointers#}, {@code compactAdd#}, and
 * {@code compactAddWithSharing#}.
 *
 * <p>Every entry takes the running {@link Fiber} first and returns a status: {@link
 * Abi#RETURN} with the documented results in the fiber registers, or {@link Abi#FAULT}
 * with a {@code REFUSED} diagnostic (the {@link HeapClosureOps} codegen-owned precedent:
 * generated code dispatches the status, so domain refusals never throw). Only a null
 * fiber throws ({@link NullPointerException}, a caller bug, matching {@link
 * CompactGraphOps#copyInto}), and only the pinned heap-overflow bound throws {@link
 * OutOfMemoryError} (the resource-failure signal; see {@link #allocateBlock}).
 *
 * <p>Pinned shapes ({@code compiler/GHC/Builtin/primops.txt.pp}): {@code compactContains#
 * :: Compact# -> a -> State# RealWorld -> (# State# RealWorld, Int# #)} (:3529-3533),
 * {@code compactContainsAny# :: a -> State# RealWorld -> (# State# RealWorld, Int# #)}
 * (:3535-3539), {@code compactGetFirstBlock# :: Compact# -> State# RealWorld -> (# State#
 * RealWorld, Addr#, Word# #)} (:3541-3545), {@code compactGetNextBlock# :: Compact# ->
 * Addr# -> State# RealWorld -> (# State# RealWorld, Addr#, Word# #)} (:3548-3554),
 * {@code compactAllocateBlock# :: Word# -> Addr# -> State# RealWorld -> (# State#
 * RealWorld, Addr# #)} (:3556-3568), {@code compactFixupPointers# :: Addr# -> Addr# ->
 * State# RealWorld -> (# State# RealWorld, Compact#, Addr# #)} (:3571-3578), {@code
 * compactAdd# :: Compact# -> a -> State# RealWorld -> (# State# RealWorld, a #)}
 * (:3584-3594), {@code compactAddWithSharing# :: Compact# -> a -> State# RealWorld -> (#
 * State# RealWorld, a #)} (:3597-3602).
 *
 * <p>Membership ({@code contains}, {@code containsAny}) ports {@code compactContains}
 * ({@code rts/sm/CNF.c:545-559}): the copy-written {@link Con#compactOwner} edge is the
 * {@code BF_COMPACT} plus {@code objectGetCompact} analog ({@code CNF.c:555-558}), read
 * through the retained {@link CompactGraphOps#regionOf}. A value answers 1 only when its
 * owner edge names the queried region (or any region for {@code containsAny}); originals,
 * elided static scalars (never members, no edge), unrelated values, non-constructors, and
 * null answer 0 (the {@code HEAP_ALLOCED} gate analog, {@code CNF.c:549-550}), never a
 * refusal. Only a null or non-carrier region refuses (the {@code StablePtrOps} choke
 * point).
 *
 * <p>Block walk ({@code firstBlock}, {@code nextBlock}) ports {@code
 * stg_compactGetFirstBlockzh} ({@code rts/Compact.cmm:379-399}) and {@code
 * stg_compactGetNextBlockzh} ({@code rts/Compact.cmm:401-433}): handles expose the REAL
 * region group reservations (resolved live from the retained {@link CompactRegion} at
 * every step, never cached bytes), and utilized sizes are the serialize cursor framing:
 * the attached storage's per-group free-word cursor times 8 (13 words = 104 bytes for
 * an empty first group, 3 words = 24 bytes for an empty later group, exactly the
 * pinned headers {@code CNF.c:386-389,416-419}), advancing past every placed node and
 * rollback hole alike. Regions with no storage attached report the bare headers. The
 * walk therefore stays valid after copies, after {@code compactResize#} appends new
 * groups (handles resolve live, so a walk minted before a resize continues into the
 * appended group), and across GC (the caller-held {@code Compact#} keeps its weak
 * handle resolution exact). A last block answers ({@code nullAddr#}, 0) exactly like
 * native ({@code Compact.cmm:409-411}).
 *
 * <p>Handles are pure-profile {@link Addr} tokens from a dedicated registry (opaque by
 * the {@code Addr} contract, never machine addresses): each token resolves to exactly one
 * live (region, group-index) pair, and each pair owns exactly one token, so repeated
 * queries for an unchanged block return {@code eqAddr#}-equal handles (the pinned {@code
 * Compact.cmm:386-398} same block address). The registries hold at most one entry per
 * queried reservation, never one per query. The registry pins nothing: entries hold the
 * region weakly and purge opportunistically, so a dropped region lets its handles expire
 * to a loud "collected" refusal (the native hazard documented at {@code
 * Compact.cmm:402-412}, where {@code str} must be kept reachable). Unknown tokens
 * (including {@code plusAddr#} arithmetic past a handle), null or foreign-profile block
 * arguments, import-block handles, and handles of another region all refuse loudly; no
 * numeric pointer is ever invented (the {@code int2Addr#} refusal precedent).
 *
 * <p>{@code allocateBlock} ports {@code compactAllocateBlock} ({@code rts/sm/CNF.c:562-605})
 * exactly: {@code BLOCK_ROUND_UP(size)} with NO overhead add and NO 252-block clamp
 * ({@code CNF.c:571}; the clamp belongs to the new/resize path only), computed with Java
 * {@code long} wrap so the normalization is bit-identical to the pinned {@code StgWord}
 * path including high-bit {@code Word#} values. The zero-block sub-case (normalized
 * size 0, native fatal barf at {@code rts/sm/BlockAlloc.c:526}) is exactly signed {@code
 * [-4095, 0]} and faults loudly. Backing is a REAL writable {@link NativeSegment} of the
 * normalized size (never a bare counter), so bytes staged through the handle are genuine
 * import memory; the segment is never closed (native import blocks are never freed
 * pre-fixup, and post-fixup publication is unimplemented here, so closing would corrupt
 * the staging the handle promises). The {@code previous} argument must be {@code
 * nullAddr#} or the base of a live import block, else the call faults before allocating;
 * a live {@code previous} gets its next-link word at byte 16 overwritten with the new
 * block's absolute base address (pinned {@code previous->next}, {@code
 * CNF.c:598-599}).
 *
 * <p>Pinned-quirk divergence (target-defined, fail-closed): native truncates the block
 * quotient to {@code uint32_t} ({@code CNF.c:169-170}) before the {@code HS_INT32_MAX}
 * gate ({@code CNF.c:174-188}), so quotients at or past 2^31 blocks wrap small and then
 * set {@code bd->free = start + size} ({@code CNF.c:602-603}) past the truncated
 * allocation. That state is unrepresentable here, so quotients {@code >= HS_INT32_MAX}
 * (computed on the full 64-bit unsigned quotient, {@link
 * CompactBlockAccounting#HEAP_OVERFLOW_BLOCKS}) throw {@link OutOfMemoryError} with the
 * pinned bound named. Every quotient below the bound is bit-exact (truncation is the
 * identity there).
 *
 * <p>{@code fixupPointers} always faults: serialized-CNF import (pointer fixup across a
 * remapped block chain, {@code CNF.c:1118-1164}) has no JVM counterpart — references here
 * are symbolic, not remappable machine words — so publishing an import chain as a {@code
 * Compact#} would fabricate a region. The fault names the unimplemented import; a {@code
 * first} argument that is not a live import-block base faults more precisely before the
 * import fault is reached.
 *
 * <p>{@code add} and {@code addWithSharing} delegate to the retained {@link
 * CompactGraphOps#copyInto} (flags 0 and {@link CompactGraphOps#FLAG_SHARING}), so
 * sharing, cycles, static elision, capacity admission, rollback, and thunk/legacy
 * refusals are exactly the retained behavior. Re-adding a value the target region
 * already owns returns it unchanged with no copy and no charge (pinned {@code
 * Compact.cmm:229-230} plus {@code CNF.c:624-625}), through both variants. Lifecycle:
 * the region's {@link
 * CompactGraphStorage} is attached lazily on the first add (attach-once; a lost attach
 * race re-resolves instead of failing), because no generated-code path attaches one and
 * without it every add would fault. Per-call sessions match native, which allocates and
 * frees the sharing hash around each {@code compactAddWithSharing#} ({@code
 * rts/Compact.cmm:295-315}). Native auto-growth ({@code allocateForCompact},
 * {@code CNF.c:464-528}) is retained in the placement seam, and unevaluated
 * components evaluate in place (pinned {@code Compact.cmm:82-96} eval loop;
 * see {@link CompactCopySession}): a value too large for the current groups
 * grows the region on add instead of refusing, and lazy graphs copy without
 * a caller-side deepseq. Function closures raise the pinned
 * cannot-compact-functions refusal.
 *
 * <p>Threading: {@code compactAdd#} is not thread-safe by pinned contract ({@code
 * primops.txt.pp:3588-3593}; the caller arranges exclusion), and neither is {@code
 * addWithSharing}; the registries below are still thread-safe so a caller bug fails
 * loudly rather than corrupting them. Handle registries are routing only, never semantic
 * roots (INV-HEAP-002): weak keys/values plus opportunistic purges; nothing here keeps a
 * region, reservation, or import segment alive.
 */
public final class CompactBlockOps {
  private CompactBlockOps() {}

  // Note [B3 Compact-Comb-Continuation Hot-Path Budget]
  //
  // Every per-operation entry in this file (contains, containsAny,
  // firstBlock, nextBlock, allocateBlock, fixupPointers, add,
  // addWithSharing) plus the add-path guards (ensureStorage,
  // utilizedBytes, requireFiber, stableGroupHandle) stays at most 325
  // bytes of bytecode (-XX:FreqInlineSize=325), verified from real
  // compiled .class bytes by PerfRtsCompactCombB3Check. All refusal
  // message construction, diagnostic rendering (describeBlock,
  // describeNativeOwner), the heap-overflow OutOfMemoryError detail, and
  // the group-handle purge live out of line in private fault*/charged*
  // helpers, so hot entries pay zero invokedynamic string concatenation
  // on any path: growth in a hot method is fixed by outlining its
  // slow/exception arms, never by growing the hot method. All 100%
  // general-purpose: no benchmark, module, symbol, or constant
  // special-casing, no new flags; exact compact-region refusals intact.

  /** Utilized bytes of a first group with no copied graph: 24-byte block header + 80-byte
   * Compact# ({@code rts/sm/CNF.c:386-389}). */
  static final long FIRST_GROUP_UTILIZED_BYTES = 104L;

  /** Utilized bytes of a later group with no copied graph: 24-byte block header alone
   * ({@code rts/sm/CNF.c:416-419}). */
  static final long LATER_GROUP_UTILIZED_BYTES = 24L;

  /**
   * High tag OR-ed into minted block tokens (bits 52..63): debug-recognizable, never 0
   * (so no handle aliases {@code nullAddr#}), with 52 random bits below it.
   */
  private static final long BLOCK_TOKEN_TAG = 0xC0BL << 52;

  /** Live region-group handles by token: weak region, never a semantic root. */
  private static final ConcurrentHashMap<Long, GroupHandle> GROUPS = new ConcurrentHashMap<>();

  /**
   * Stable handle tokens by live region and group index (guarded by this map's
   * monitor). Groups are append-only and reservations never move, so one token
   * per (region, index) is the intrinsic stable block address (the pinned
   * {@code rts/Compact.cmm:386-398} same-address rule); repeated queries reuse
   * it instead of minting, so both registries hold at most one entry per
   * queried reservation. Weak keys pin no region: a dropped region's row
   * expires on next access, and its {@link #GROUPS} entries purge
   * opportunistically.
   */
  private static final WeakHashMap<CompactRegion, Map<Integer, Long>> STABLE =
      new WeakHashMap<>();

  /**
   * Byte offset of the next-block link word inside one import block. Written
   * by {@link #allocateBlock} when {@code previous} names a live import base
   * (pinned {@code previous->next}, {@code rts/sm/CNF.c:598-599}).
   */
  private static final long IMPORT_NEXT_LINK_OFFSET = 16L;

  /**
   * Byte offset of the self word inside one import block. Every fresh import
   * block points it at its own absolute base address.
   */
  private static final long IMPORT_SELF_OFFSET = 0L;

  /** Live import blocks by owning segment (weak keys): presence is the whole record. */
  private static final WeakHashMap<NativeSegment, Boolean> IMPORTS = new WeakHashMap<>();

  /** Purge dead group handles once the map grows past this many entries. */
  private static final int GROUP_PURGE_THRESHOLD = 1024;

  /** Test seam: live entries in the group-handle registry (bounded-growth probe). */
  static int groupRegistrySize() {
    return GROUPS.size();
  }

  /** One live (region, group-index) binding. The reservation is always resolved live. */
  private record GroupHandle(WeakReference<CompactRegion> region, int index) {}

  /**
   * {@code compactContains#}: 1 in {@code w[0]} when {@code value} is owned by {@code
   * region}, else 0. Only a bad region carrier faults.
   */
  public static int contains(Fiber f, Object region, Object value) {
    requireFiber(f, "compactContains#");
    CompactRegion target = carrierOrNull(region);
    if (target == null) {
      return faultContainsCarrier(f, region);
    }
    f.w[0] = CompactGraphOps.regionOf(value) == region ? 1L : 0L;
    clearStaleRefs(f);
    return Abi.RETURN;
  }

  /**
   * {@code compactContainsAny#}: 1 in {@code w[0]} when {@code value} is owned by any
   * region, else 0. Never faults.
   */
  public static int containsAny(Fiber f, Object value) {
    requireFiber(f, "compactContainsAny#");
    f.w[0] = CompactGraphOps.regionOf(value) != null ? 1L : 0L;
    clearStaleRefs(f);
    return Abi.RETURN;
  }

  /**
   * {@code compactGetFirstBlock#}: the group-0 handle in {@code r[0]} and its utilized
   * bytes in {@code w[0]} (serialize cursor framing; see the class note). Faults only
   * on a bad carrier.
   */
  public static int firstBlock(Fiber f, Object region) {
    requireFiber(f, "compactGetFirstBlock#");
    CompactRegion target = carrierOrNull(region);
    if (target == null) {
      return faultFirstBlockCarrier(f, region);
    }
    f.r[0] = stableGroupHandle(target, 0);
    f.w[0] = utilizedBytes(target, 0);
    clearRefsAbove(f, 1);
    return Abi.RETURN;
  }

  /**
   * {@code compactGetNextBlock#}: the following group handle in {@code r[0]} and its
   * utilized bytes in {@code w[0]}, or ({@code nullAddr#}, 0) past the last group. Faults
   * on a bad carrier, an unknown/foreign/collected block handle, or a handle of another
   * region. Group count and cursors resolve live, so the walk continues across a
   * {@code compactResize#} append and across GC while the carrier stays reachable.
   */
  public static int nextBlock(Fiber f, Object region, Object block) {
    requireFiber(f, "compactGetNextBlock#");
    CompactRegion target = carrierOrNull(region);
    if (target == null) {
      return faultNextBlockCarrier(f, region);
    }
    GroupHandle handle = groupHandleOrNull(block);
    if (handle == null) {
      return faultNextBlockHandle(f, block);
    }
    CompactRegion owner = handle.region().get();
    if (owner == null) {
      return faultNextBlockCollected(f);
    }
    if (owner != target) {
      return faultNextBlockForeign(f);
    }
    int next = handle.index() + 1;
    int groups = target.groupCount();
    if (handle.index() < 0 || handle.index() >= groups) {
      return faultNextBlockStale(f, handle.index(), groups);
    }
    if (next >= groups) {
      f.r[0] = Addr.nullAddr();
      f.w[0] = 0L;
      clearRefsAbove(f, 1);
      return Abi.RETURN;
    }
    f.r[0] = stableGroupHandle(target, next);
    f.w[0] = utilizedBytes(target, next);
    clearRefsAbove(f, 1);
    return Abi.RETURN;
  }

  /**
   * {@code compactAllocateBlock#}: a real writable import segment of {@code
   * BLOCK_ROUND_UP(size)} bytes in {@code r[0]}, or a fault (zero-block sizes, a bad
   * {@code previous} argument). Quotients at or past {@code HS_INT32_MAX} blocks throw
   * {@link OutOfMemoryError} (pinned heap-overflow bound); host exhaustion likewise
   * propagates as {@link OutOfMemoryError} with nothing published.
   */
  public static int allocateBlock(Fiber f, long size, Object previous) {
    requireFiber(f, "compactAllocateBlock#");
    long aligned = (size + CompactBlockAccounting.BLOCK_MASK) & ~CompactBlockAccounting.BLOCK_MASK;
    if (aligned == 0) {
      return faultAllocateZero(f, size);
    }
    long blocks = Long.divideUnsigned(aligned, CompactBlockAccounting.BLOCK_SIZE);
    if (Long.compareUnsigned(blocks, CompactBlockAccounting.HEAP_OVERFLOW_BLOCKS) >= 0) {
      throw heapOverflowBlocks(blocks);
    }
    NativeSegment prev = previousSegmentOrNull(previous);
    if (!isNullAddr(previous) && prev == null) {
      return faultAllocatePrevious(f, previous);
    }
    NativeSegment segment = new NativeSegment(aligned);
    segment.setLong(IMPORT_SELF_OFFSET, segment.baseAddress());
    if (prev != null && !linkPrevious(prev, segment)) {
      // Pinned previous->next (rts/sm/CNF.c:598-599): the link word is the new
      // block's absolute base address (the native StgCompactNFDataBlock*
      // analog). Import memory is never relocated or closed, so the word stays
      // valid for the segment's lifetime. Every import block spans at least
      // one 4096-byte group, so the 8-byte word at offset 16 is always in span.
      // linkPrevious revalidates the previous segment before linking; on a
      // stale close it closes the fresh segment (no leases exist yet) so the
      // fault path leaks no native memory.
      return faultAllocateStale(f, previous);
    }
    synchronized (IMPORTS) {
      IMPORTS.put(segment, Boolean.TRUE);
    }
    f.r[0] = Addr.nativeAddr(segment, 0L);
    clearRefsAbove(f, 1);
    return Abi.RETURN;
  }

  /**
   * {@code compactFixupPointers#}: always faults. Serialized-CNF import has no JVM
   * counterpart; see the class note.
   */
  public static int fixupPointers(Fiber f, Object firstBlock, Object root) {
    requireFiber(f, "compactFixupPointers#");
    if (!isLiveImportBase(firstBlock)) {
      f.r[0] = null;
      f.r[1] = null;
      return faultFixupFirst(f, firstBlock);
    }
    f.r[0] = null;
    f.r[1] = null;
    return faultFixupImport(f, root);
  }

  /**
   * {@code compactAdd#}: the retained copy without sharing; the copy (or the elided
   * original) lands in {@code r[0]}. The region's graph storage attaches lazily on first
   * use; retained refusals (thunks, legacy descriptors, over-capacity) propagate.
   */
  public static int add(Fiber f, Object region, Object root) {
    requireFiber(f, "compactAdd#");
    if (carrierOrNull(region) == null) {
      return faultAddCarrier(f, region, "compactAdd#");
    }
    String attachFault = ensureStorage(region, "compactAdd#");
    if (attachFault != null) {
      return fault(f, attachFault);
    }
    Con owned = ownedMemberOrNull(region, root);
    if (owned != null) {
      f.r[0] = owned;
      clearRefsAbove(f, 1);
      return Abi.RETURN;
    }
    int status = CompactGraphOps.copyInto(f, region, root, 0);
    if (status == Abi.RETURN) {
      clearRefsAbove(f, 1);
    }
    return status;
  }

  /**
   * {@code compactAddWithSharing#}: the retained copy with sharing and holder-mediated
   * cycles; otherwise exactly {@link #add}.
   */
  public static int addWithSharing(Fiber f, Object region, Object root) {
    requireFiber(f, "compactAddWithSharing#");
    if (carrierOrNull(region) == null) {
      return faultAddCarrier(f, region, "compactAddWithSharing#");
    }
    String attachFault = ensureStorage(region, "compactAddWithSharing#");
    if (attachFault != null) {
      return fault(f, attachFault);
    }
    Con owned = ownedMemberOrNull(region, root);
    if (owned != null) {
      f.r[0] = owned;
      clearRefsAbove(f, 1);
      return Abi.RETURN;
    }
    int status = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    if (status == Abi.RETURN) {
      clearRefsAbove(f, 1);
    }
    return status;
  }

  /** Lazily attach the region's graph storage (attach-once; a lost race re-resolves). */
  private static String ensureStorage(Object region, String op) {
    if (CompactGraphStorage.forRegion(region) != null) {
      return null;
    }
    // W13-0: this file never constructs a CompactRegion (only
    // CompactRegionOps.newRegion does, which invalidates there); the lazy
    // first graph-storage attach on add is this file's region-lifecycle
    // event, so it carries the same guard as a backstop (idempotent).
    RtsSwitchPoints.invalidateNoCompactRegions();
    try {
      new CompactGraphStorage(region);
      return null;
    } catch (IllegalStateException alreadyAttached) {
      if (CompactGraphStorage.forRegion(region) != null) {
        return null;
      }
      return attachFailedMessage(op, alreadyAttached);
    }
  }

  /**
   * The root itself when it is already a member of the target region, else
   * null. Re-adding an owned member returns it unchanged with no copy and no
   * charge (pinned {@code rts/Compact.cmm:229-230} plus {@code
   * rts/sm/CNF.c:624-625}), through both the plain and the sharing variant. A
   * member of another region is not owned here and still copies. The predicate
   * is the same copy-written owner edge {@link #contains} reads, so the two
   * entries agree on membership.
   */
  private static Con ownedMemberOrNull(Object region, Object root) {
    if (root instanceof Con con && CompactGraphOps.regionOf(con) == region) {
      return con;
    }
    return null;
  }

  /**
   * Serialize cursor framing for one group: the attached storage's free-word cursor
   * in bytes (empty groups read exactly the pinned 104/24-byte headers), resolved
   * live so resizes and placements since the handle was minted are reflected. A
   * group the storage has not reconciled yet (a resize notification in flight) is
   * by construction still empty, so the bare header is exact there too.
   */
  private static long utilizedBytes(CompactRegion target, int index) {
    CompactGraphStorage storage = CompactGraphStorage.forRegion(target);
    if (storage != null && index < storage.groupCount()) {
      return storage.groupFreeOffset(index) * CompactBlockAccounting.WORD_SIZE;
    }
    return index == 0 ? FIRST_GROUP_UTILIZED_BYTES : LATER_GROUP_UTILIZED_BYTES;
  }

  /** The live previous import segment, or null for nullAddr#/stale/foreign input. */
  private static NativeSegment previousSegmentOrNull(Object previous) {
    if (isNullAddr(previous) || !isLiveImportBase(previous)) {
      return null;
    }
    return ((Addr) previous).owner instanceof NativeSegment owned && !owned.isClosed()
        ? owned : null;
  }

  /**
   * Link {@code prev} to the fresh block (pinned {@code previous->next}); on a stale
   * close, close the fresh segment so no native memory leaks, and return false.
   */
  private static boolean linkPrevious(NativeSegment prev, NativeSegment segment) {
    if (prev.isClosed()) {
      segment.close();
      return false;
    }
    prev.setLong(IMPORT_NEXT_LINK_OFFSET, segment.baseAddress());
    return true;
  }

  /**
   * The stable group-handle token for one live (region, index) pair, minting
   * once per reservation and reusing it on every later query (the pinned same
   * block address). The lookup, mint, and both registry publishes run under
   * the {@link #STABLE} monitor, so concurrent queries for one reservation
   * agree on one token and neither registry grows per query.
   */
  private static Addr stableGroupHandle(CompactRegion target, int index) {
    synchronized (STABLE) {
      Map<Integer, Long> perRegion = STABLE.get(target);
      if (perRegion != null) {
        Long token = perRegion.get(index);
        if (token != null) {
          GroupHandle handle = GROUPS.get(token);
          if (handle != null && handle.region().get() == target
              && handle.index() == index) {
            return Addr.pure(token);
          }
          // Reverse entry lost while the region stayed live (only a purge of
          // a dead-region entry can remove one, so this is defensive):
          // re-publish under the same token to preserve stability.
          GROUPS.put(token, new GroupHandle(new WeakReference<>(target), index));
          return Addr.pure(token);
        }
      } else {
        perRegion = new HashMap<>();
        STABLE.put(target, perRegion);
      }
      if (GROUPS.size() > GROUP_PURGE_THRESHOLD) {
        GROUPS.entrySet().removeIf(entry -> entry.getValue().region().get() == null);
      }
      for (;;) {
        long token =
            BLOCK_TOKEN_TAG | (ThreadLocalRandom.current().nextLong() & 0x000FFFFFFFFFFFFFL);
        GroupHandle handle = new GroupHandle(new WeakReference<>(target), index);
        if (GROUPS.putIfAbsent(token, handle) == null) {
          perRegion.put(index, token);
          return Addr.pure(token);
        }
      }
    }
  }

  /** Resolve a group handle, or null for anything else (never throws for domain input). */
  private static GroupHandle groupHandleOrNull(Object block) {
    if (!(block instanceof Addr addr) || addr.profile() != Addr.Profile.PURE) {
      return null;
    }
    return GROUPS.get(addr.token);
  }

  /** Whether {@code block} is the base of a live import segment. */
  private static boolean isLiveImportBase(Object block) {
    if (!(block instanceof Addr addr) || addr.profile() != Addr.Profile.NATIVE || addr.token != 0L) {
      return false;
    }
    if (!(addr.owner instanceof NativeSegment segment) || segment.isClosed()) {
      return false;
    }
    synchronized (IMPORTS) {
      return IMPORTS.containsKey(segment);
    }
  }

  private static boolean isNullAddr(Object block) {
    return block instanceof Addr addr
        && addr.profile() == Addr.Profile.PURE
        && addr.token == 0L;
  }

  /** The region carrier, or null for null/foreign input (the choke point never throws). */
  private static CompactRegion carrierOrNull(Object region) {
    return region instanceof CompactRegion target ? target : null;
  }

  private static String describeCarrier(Object region) {
    return region == null ? "null" : region.getClass().getName();
  }

  /** One-line block-argument diagnosis for refusal messages (never touches memory). */
  private static String describeBlock(Object block) {
    if (block == null) {
      return "null";
    }
    if (!(block instanceof Addr addr)) {
      return "non-Addr " + block.getClass().getName();
    }
    return switch (addr.profile()) {
      case PURE -> addr.token == 0L ? "nullAddr#"
          : "pure token 0x" + Long.toHexString(addr.token) + " (unknown compact-block token)";
      case NATIVE -> addr.token != 0L
          ? "native offset " + addr.token + " (not a block base; want offset 0)"
          : "native base over " + describeNativeOwner(addr.owner);
      case STATIC -> "static literal address (never a block handle)";
      case MANAGED -> "managed identity address (never a block handle)";
    };
  }

  private static String describeRoot(Object root) {
    return root == null ? "null" : root.getClass().getName();
  }

  /** Owner diagnosis for a native block argument (import liveness included). */
  private static String describeNativeOwner(Object owner) {
    if (owner == null) {
      return "null owner";
    }
    if (!(owner instanceof NativeSegment segment)) {
      return owner.getClass().getSimpleName() + " (not a native segment)";
    }
    if (segment.isClosed()) {
      return "NativeSegment (closed)";
    }
    synchronized (IMPORTS) {
      if (IMPORTS.containsKey(segment)) {
        return "a live import block (never a region-group handle)";
      }
    }
    return "NativeSegment (not an import block)";
  }

  private static void requireFiber(Fiber f, String op) {
    if (f == null) {
      throw nullFiber(op);
    }
  }

  private static int fault(Fiber f, String message) {
    f.r[0] = null;
    return f.fault(message);
  }

  /**
   * Cold refusal/message builders for the hot entries above (See Note [B3
   * Compact-Comb-Continuation Hot-Path Budget]): every string concatenation
   * and exception-detail site lives here, so the entries stay branch-lean
   * with zero invokedynamic string concatenation. Diagnostics match the
   * historical entries exactly.
   */
  private static int faultContainsCarrier(Fiber f, Object region) {
    return fault(f, "REFUSED: compactContains# of non-CompactRegion carrier "
        + describeCarrier(region));
  }

  private static int faultFirstBlockCarrier(Fiber f, Object region) {
    return fault(f, "REFUSED: compactGetFirstBlock# of non-CompactRegion carrier "
        + describeCarrier(region));
  }

  private static int faultNextBlockCarrier(Fiber f, Object region) {
    return fault(f, "REFUSED: compactGetNextBlock# of non-CompactRegion carrier "
        + describeCarrier(region));
  }

  private static int faultNextBlockHandle(Fiber f, Object block) {
    return fault(f, "REFUSED: compactGetNextBlock# of " + describeBlock(block)
        + " (not a live compact block handle of this region)");
  }

  private static int faultNextBlockCollected(Fiber f) {
    return fault(f, "REFUSED: compactGetNextBlock# of a collected region's block handle"
        + " (keep the Compact# reachable; pinned hazard rts/Compact.cmm:402-412)");
  }

  private static int faultNextBlockForeign(Fiber f) {
    return fault(f, "REFUSED: compactGetNextBlock# of a block handle owned by another"
        + " region (native pins owner == str; rts/Compact.cmm:418-419)");
  }

  private static int faultNextBlockStale(Fiber f, int index, int groups) {
    return fault(f, "REFUSED: compactGetNextBlock# of block index " + index
        + " outside [0," + groups + ") (groups are append-only; this names drift)");
  }

  private static int faultAllocateZero(Fiber f, long size) {
    return fault(f, "REFUSED: compactAllocateBlock# of Word# "
        + Long.toUnsignedString(size) + " (signed long " + size + ") normalizes to a"
        + " zero-block group (native allocGroup barf; rts/sm/BlockAlloc.c:526)");
  }

  private static OutOfMemoryError heapOverflowBlocks(long blocks) {
    return new OutOfMemoryError("compactAllocateBlock# heap overflow: "
        + Long.toUnsignedString(blocks) + " blocks >= HS_INT32_MAX "
        + CompactBlockAccounting.HEAP_OVERFLOW_BLOCKS + " (pinned rts/sm/CNF.c:174-188)");
  }

  private static int faultAllocatePrevious(Fiber f, Object previous) {
    return fault(f, "REFUSED: compactAllocateBlock# with previous "
        + describeBlock(previous) + " (want nullAddr# or a live import-block base)");
  }

  private static int faultAllocateStale(Fiber f, Object previous) {
    return fault(f, "REFUSED: compactAllocateBlock# with previous "
        + describeBlock(previous) + " (import base went stale before linking)");
  }

  private static int faultFixupFirst(Fiber f, Object firstBlock) {
    return f.fault("REFUSED: compactFixupPointers# of first block "
        + describeBlock(firstBlock) + " (want a live import-block base from"
        + " compactAllocateBlock#; region-group handles never fix up)");
  }

  private static int faultFixupImport(Fiber f, Object root) {
    return f.fault("REFUSED: compactFixupPointers# of a live import chain (root "
        + describeRoot(root) + "): serialized-CNF import is unimplemented on jvm-ghc"
        + " (references are symbolic, not remappable machine words; rts/sm/CNF.c:1118-1164"
        + " has no JVM counterpart, so no Compact# is published)");
  }

  private static int faultAddCarrier(Fiber f, Object region, String op) {
    return fault(f, "REFUSED: " + op + " of non-CompactRegion carrier "
        + describeCarrier(region));
  }

  private static String attachFailedMessage(String op, IllegalStateException alreadyAttached) {
    return "REFUSED: " + op + " storage attach failed: " + alreadyAttached.getMessage();
  }

  private static NullPointerException nullFiber(String op) {
    return new NullPointerException("CompactBlockOps " + op + " fiber");
  }

  /** Word-only results carry no refs: stale reference registers are cleared. */
  private static void clearStaleRefs(Fiber f) {
    for (int i = 0; i < f.r.length; i++) {
      f.r[i] = null;
    }
  }

  /**
   * Ref-carrying results carry exactly {@code keep} refs: registers at and above {@code
   * keep} are cleared, establishing the checking live-extent invariant (no stale register
   * above the receiver's reference arguments; {@code Fiber#liveExtentViolation}). Word
   * registers are untouched (the invariant does not cover them).
   */
  private static void clearRefsAbove(Fiber f, int keep) {
    for (int i = keep; i < f.r.length; i++) {
      f.r[i] = null;
    }
  }
}
