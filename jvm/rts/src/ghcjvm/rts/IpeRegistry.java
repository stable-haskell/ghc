// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;

/**
 * IPE (info-table provenance) publication registry (Goal 0024, IPE-META-001).
 *
 * <p>Frozen native contract (pinned GHC rev {@code 2c2ebfa8}): {@code bool
 * lookupIPE(StgInfoTable*, InfoProvEnt*)} fills {@code ent = {info@0, prov@8}}
 * (72 bytes); {@code prov} carries 7 CStrings plus a u32 closure descriptor at
 * {@code 0/8/16/24/32/40/48/56} (64 bytes, 64-bit profile).
 *
 * <p>Entries are keyed by IPE-key owner identity: a key is valid only when
 * {@link StackDecodeItbl#lookupImageByKey} resolves it (token-16 NATIVE over a
 * registered image owner). Unknown, foreign-profile, wrong-token, and closed
 * keys are refused loudly at publish time; they are never stored. Values are
 * immutable storage-only entries (7 NUL-terminated UTF-8 field images plus the
 * descriptor int) with zero guest edges: no closures, snapshots, ByteArrays,
 * Pins, or guest Addr identities are retained. The key owner retained as the
 * map key is itself storage-only borrowed native memory (see {@link
 * StackDecodeItbl}), never a guest object.
 *
 * <p>Publication happens at link time before Main; entries are immutable after.
 * Publishing an entry equal to the stored one is idempotent; publishing a
 * conflicting entry over the same key refuses loudly. No Java-stack state is
 * load-bearing: all registry state lives in the explicit map below.
 */
public final class IpeRegistry {
  private IpeRegistry() {}

  /**
   * One immutable storage-only IPE entry: the 7 encoded field byte arrays in
   * prov order (table_name, ty_desc, label, unit_id, module, src_file,
   * src_span) plus the u32 closure descriptor. Field arrays are the exact
   * {@link StackDecodeItbl#encodeCString} images (UTF-8 plus NUL).
   */
  static final class Entry {
    final byte[] tableName;
    final byte[] tyDesc;
    final byte[] label;
    final byte[] unitId;
    final byte[] module;
    final byte[] srcFile;
    final byte[] srcSpan;
    final int closureDesc;

    Entry(
        byte[] tableName,
        byte[] tyDesc,
        byte[] label,
        byte[] unitId,
        byte[] module,
        byte[] srcFile,
        byte[] srcSpan,
        int closureDesc) {
      this.tableName = tableName;
      this.tyDesc = tyDesc;
      this.label = label;
      this.unitId = unitId;
      this.module = module;
      this.srcFile = srcFile;
      this.srcSpan = srcSpan;
      this.closureDesc = closureDesc;
    }

    /** Value equality over the 7 field images plus the descriptor. */
    boolean equalTo(Entry other) {
      return other != null
          && closureDesc == other.closureDesc
          && Arrays.equals(tableName, other.tableName)
          && Arrays.equals(tyDesc, other.tyDesc)
          && Arrays.equals(label, other.label)
          && Arrays.equals(unitId, other.unitId)
          && Arrays.equals(module, other.module)
          && Arrays.equals(srcFile, other.srcFile)
          && Arrays.equals(srcSpan, other.srcSpan);
    }
  }

  /** Published entries by IPE-key image owner. Values are storage-only. */
  private static final ConcurrentHashMap<NativeSegment, Entry> BY_OWNER = new ConcurrentHashMap<>();

  /**
   * Publishes the IPE entry for one IPE key.
   *
   * <p>The key is resolved and validated only via {@link
   * StackDecodeItbl#lookupImageByKey}: unknown, foreign-profile, wrong-token,
   * and closed keys refuse loudly with {@link IllegalStateException} and store
   * nothing. Field strings are encoded with {@link StackDecodeItbl#encodeCString}
   * (null and unpaired surrogates refused). A repeated publish of an equal
   * entry is idempotent; a conflicting entry over the same key refuses loudly
   * and the stored entry is unchanged.
   */
  public static void publish(
      Addr keyAddr,
      String tableName,
      String tyDesc,
      String label,
      String unitId,
      String module,
      String srcFile,
      String srcSpan,
      int closureDescU32) {
    Objects.requireNonNull(keyAddr, "null IPE key");
    if (StackDecodeItbl.lookupImageByKey(keyAddr) == null) {
      throw new IllegalStateException(
          "REFUSED: publishIPE over an unknown, foreign, closed, or wrong-token key");
    }
    Entry fresh =
        new Entry(
            StackDecodeItbl.encodeCString(tableName),
            StackDecodeItbl.encodeCString(tyDesc),
            StackDecodeItbl.encodeCString(label),
            StackDecodeItbl.encodeCString(unitId),
            StackDecodeItbl.encodeCString(module),
            StackDecodeItbl.encodeCString(srcFile),
            StackDecodeItbl.encodeCString(srcSpan),
            closureDescU32);
    NativeSegment owner = (NativeSegment) keyAddr.owner;
    Entry raced = BY_OWNER.putIfAbsent(owner, fresh);
    if (raced == null || raced.equalTo(fresh)) {
      return;
    }
    throw new IllegalStateException("REFUSED: conflicting IPE entry for a published key");
  }

  /** Returns the published entry for one validated image owner, or null. */
  static Entry lookup(NativeSegment owner) {
    return BY_OWNER.get(owner);
  }
}
