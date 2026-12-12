// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.TreeSet;

/**
 * Direct generated-code entry points for the pinned {@code
 * GHC.Internal.StaticPtr} foreign imports ({@code hs_spt_lookup} / {@code
 * hs_spt_key_count} / {@code hs_spt_keys}, native {@code
 * rts/StaticPtrTable.c}), over the existing production tables: the live
 * {@link MallocOps} Con table (populated by {@code Con.noteConstructed} /
 * {@code MallocOps.registerStaticPtr}) and the deterministic {@link
 * StableTable#RUNTIME} backing {@link StablePtrOps#hsSptInsert} writes
 * (Con referents bridge into both, non-Con closure carriers stay in the
 * deterministic backing). Registration itself is unchanged and lives in
 * those two owners; this class owns only the three pinned read legs.
 *
 * <p>Exact ABI for the unified-compiler wiring (all {@code ccall unsafe
 * static}, state token is a void# argument handled by the caller):
 *
 * <ul>
 *   <li>{@code hs_spt_lookup}: {@code (addr) -> addr}, i.e. {@code
 *       public static Addr hsSptLookup(Addr keyPtr)}. {@code keyPtr}
 *       points at the 16-byte fingerprint {@code (w0, w1)} (native order,
 *       two {@code Word64}). A hit answers the referent's {@link
 *       HeapAddrOps#fromValue} managed identity address, so Haskell
 *       {@code addrToAny#} inverts it to the exact registered closure
 *       (native: the {@code StgStablePtr}-dereferenced spe closure); the
 *       raw Java referent never crosses this boundary. A miss, a null
 *       key pointer, and a null Java carrier answer {@link Addr#nullAddr()}
 *       (native {@code NULL}; Haskell {@code unsafeLookupStaticPtr}
 *       checks {@code ptr == nullPtr}).
 *   <li>{@code hs_spt_key_count}: {@code (void#) -> int32}, i.e. {@code
 *       public static int hsSptKeyCount()}; the union size of both
 *       backing tables (bridged Con keys counted once).
 *   <li>{@code hs_spt_keys}: {@code (addr, int32) -> int32}, i.e. {@code
 *       public static int hsSptKeys(Addr outPtr, int maxKeys)}. Writes
 *       up to {@code maxKeys} stable per-key 16-byte image addresses into
 *       the pointer array at {@code outPtr} (native {@code keysHashTable}
 *       writes the table's own per-key pointers; see Note [SPT key
 *       images] in {@link MallocOps}) and returns the number written,
 *       {@code min(maxKeys, keyCount)} — truncation included, exactly as
 *       native. A null out pointer or {@code maxKeys <= 0} writes nothing
 *       and returns {@code 0}.
 * </ul>
 *
 * <p>Note [StaticPtrOps union enumeration]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Native has one table; the JVM has two backing tables (above), so every
 * read here is over their union. Enumeration is sorted by signed {@code
 * (w0, w1)}: native bucket order is unspecified and {@code staticPtrKeys}
 * observes only the set, so sorted order is a conforming, deterministic
 * choice (repeated snapshots byte-identical). Before this class, {@code
 * hs_spt_key_count} already counted the union while {@code hs_spt_keys}
 * enumerated only the Con table, so a key-count-sized buffer could come
 * back short for non-Con insertions; all three legs now share
 * {@code unionKeysSorted()}.
 *
 * <p>Fail-closed edges: a managed (non-native) key or out carrier is
 * refused loudly by the {@link MallocOps#toNativeAddress} converter
 * ({@code REFUSED}), never misread; a key buffer shorter than 16 bytes
 * refuses from the foreign-memory bounds check; a registered referent
 * that is not a closure carrier (not admitted by {@link
 * HeapAddrOps#fromValue}) refuses loudly instead of answering a silent
 * null, since no identity address can name it.
 */
public final class StaticPtrOps {
  private StaticPtrOps() {}

  /** {@code hs_spt_lookup(keyPtr)} — identity addr on a hit, null addr on a miss. */
  public static Addr hsSptLookup(Addr keyPtr) {
    if (keyPtr == null) {
      return Addr.nullAddr();
    }
    if (keyPtr.profile() == Addr.Profile.PURE && keyPtr.token == 0) {
      return Addr.nullAddr();
    }
    // Read via the owner, preserving lifetime and span checks even
    // for interior addresses. A raw address proves neither property.
    if (!(keyPtr.owner instanceof NativeSegment owner) || owner.isClosed()
        || keyPtr.token < 0 || keyPtr.token > owner.byteSize() - 16) {
      throw new IllegalStateException("REFUSED: static pointer key needs 16 native bytes");
    }
    keyPtr.refuseIfLiftedIntersect("hs_spt_lookup", keyPtr.token, 16);
    long w0 = keyPtr.readInt64Off(0);
    long w1 = keyPtr.readInt64Off(1);
    Object referent = MallocOps.lookupRegisteredStaticPtr(w0, w1);
    if (referent == null) {
      referent = StableTable.hsSptLookup(w0, w1);
    }
    if (referent == null) {
      return Addr.nullAddr();
    }
    return HeapAddrOps.fromValue(referent);
  }

  /** {@code hs_spt_key_count()} — union size of both backing tables. */
  public static int hsSptKeyCount() {
    return unionKeysSorted().size();
  }

  /** {@code hs_spt_keys(outPtr, maxKeys)} — keys written into {@code outPtr}. */
  public static int hsSptKeys(Addr outPtr, int maxKeys) {
    if (outPtr == null || maxKeys <= 0) {
      return 0;
    }
    if (outPtr.profile() == Addr.Profile.PURE && outPtr.token == 0) {
      return 0;
    }
    List<long[]> keys = unionKeysSorted();
    int written = Math.min(maxKeys, keys.size());
    long bytes = 8L * written;
    if (!(outPtr.owner instanceof NativeSegment seg) || seg.isClosed()
        || outPtr.token < 0 || outPtr.token > seg.byteSize() - bytes
        || seg.segment().isReadOnly()) {
      throw new IllegalStateException("REFUSED: invalid static pointer key destination");
    }
    outPtr.refuseIfLiftedIntersect("hs_spt_keys", outPtr.token, bytes);
    for (int i = 0; i < written; i++) {
      long[] key = keys.get(i);
      // Publish the key image and its owner together, so readAddrOff#
      // sees a typed pointer without enabling arbitrary FFI borrowing.
      MemorySegment image = MallocOps.staticPtrKeyImage(key[0], key[1]);
      Addr target = NativeSegment.borrowExternal(image.asReadOnly()).addr(0);
      NativePointerStoreOps.writeAddrOff(outPtr, i, target);
    }
    return written;
  }

  /** Union of both backing tables' fingerprints, sorted signed (w0, w1), deduped. */
  private static List<long[]> unionKeysSorted() {
    TreeSet<long[]> union =
        new TreeSet<>(
            Comparator.comparingLong((long[] k) -> k[0]).thenComparingLong(k -> k[1]));
    union.addAll(MallocOps.registeredStaticPtrKeys());
    union.addAll(StableTable.RUNTIME.sptKeysSorted());
    return new ArrayList<>(union);
  }
}
