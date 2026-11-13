// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.Map;

/**
 * Focused IPE registry + materialization + lookup checks (Goal 0024,
 * IPE-META-001): miss legs leave the out buffer byte-identical, hit legs
 * verify the exact 72-byte native-layout image (field offsets, desc u32 LE,
 * NUL termination), pointer cells load to the exact strings, the cell install
 * lands after the word writes, duplicate publish is idempotent while
 * conflicting publish refuses loudly, and entries are storage-only.
 *
 * <p>All provenance-shaped field values below are explicit synthetic
 * test vectors; nothing here claims real binder/module provenance.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.IpeCheck}.
 */
public final class IpeCheck {
  private IpeCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  // Synthetic entry vectors: each row is {tableName, tyDesc, label, unitId,
  // module, srcFile, srcSpan} in prov order. K1 covers multibyte/non-BMP and
  // an empty field; K2 covers embedded-NUL truncation plus empty fields.
  private static final String[] K1_FIELDS = {
    "syn-ipe-table-1", "SynTyDesc闭包🌍", "", "syn-unit-7", "Syn.Mod.Ipe",
    "synthetic/File1.hs", "1:1-3:4"
  };
  private static final int K1_DESC = 0xDEADBEEF;
  private static final String[] K2_FIELDS = {
    "", "with\0embedded", "second-label", "u2", "M2", "", "9:9-9:9"
  };
  private static final int K2_DESC = 0;

  private static final int[] STRING_CELLS = {
    IpeOps.OFF_TABLE_NAME,
    IpeOps.OFF_TY_DESC,
    IpeOps.OFF_LABEL,
    IpeOps.OFF_UNIT_ID,
    IpeOps.OFF_MODULE,
    IpeOps.OFF_SRC_FILE,
    IpeOps.OFF_SRC_SPAN
  };

  /**
   * Builds one single-frame fiber, snapshots it, and returns {struct, key}.
   * Payload pushes match the frame's declared extents exactly.
   */
  private static Addr[] keyPair(Info frameInfo) throws Throwable {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    if (!f.reserve(frameInfo.wordSlots, frameInfo.refSlots + 1)) {
      throw new AssertionError("reserve failed for " + frameInfo.name);
    }
    for (int i = 0; i < frameInfo.wordSlots; i++) {
      f.pushW(0x1000L + i);
    }
    for (int i = 0; i < frameInfo.refSlots; i++) {
      f.pushR(new Object());
    }
    f.pushInfo(frameInfo);
    StackClone.Snapshot snap = StackClone.snapshot(f);
    StackClone.Segment seg = snap.segment(0);
    Fiber rf = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    rf.pushInfo(Stop.frame(0, 1));
    StackDecodeItbl.getInfoTableAddrs(rf, seg, 0);
    return new Addr[] {(Addr) rf.r[0], (Addr) rf.r[1]};
  }

  private static byte[] snapBytes(NativeSegment seg) {
    byte[] out = new byte[(int) seg.byteSize()];
    for (int i = 0; i < out.length; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  /** Reads exactly {@code len} bytes from a NATIVE addr base. */
  private static byte[] rawBytes(Addr addr, int len) {
    byte[] out = new byte[len];
    for (int i = 0; i < len; i++) {
      out[i] = addr.readInt8Off(i);
    }
    return out;
  }

  /** Reads a CString suffix through a native Addr (truncates at NUL). */
  private static byte[] cBytes(Addr addr, int max) {
    ByteArrayOutputStream out = new ByteArrayOutputStream();
    for (int i = 0; i < max; i++) {
      byte b = addr.readInt8Off(i);
      if (b == 0) {
        break;
      }
      out.write(b);
    }
    return out.toByteArray();
  }

  private static void descriptorShape() throws Exception {
    var publish =
        IpeRegistry.class.getMethod(
            "publish",
            Addr.class,
            String.class,
            String.class,
            String.class,
            String.class,
            String.class,
            String.class,
            String.class,
            int.class);
    check(
        "descriptor-publish-public-void-9",
        java.lang.reflect.Modifier.isPublic(publish.getModifiers())
            && publish.getReturnType() == void.class);
    var lookup = IpeOps.class.getMethod("lookup", Addr.class, Addr.class);
    check(
        "descriptor-lookup-public-boolean-2",
        java.lang.reflect.Modifier.isPublic(lookup.getModifiers())
            && lookup.getReturnType() == boolean.class);
    check("layout-ent-72-prov-64", IpeOps.ENT_BYTES == 72 && IpeOps.PROV_BYTES == 64);
    check(
        "layout-cell-offsets",
        IpeOps.OFF_INFO == 0
            && IpeOps.OFF_TABLE_NAME == 8
            && IpeOps.OFF_CLOSURE_DESC == 16
            && IpeOps.OFF_TY_DESC == 24
            && IpeOps.OFF_LABEL == 32
            && IpeOps.OFF_UNIT_ID == 40
            && IpeOps.OFF_MODULE == 48
            && IpeOps.OFF_SRC_FILE == 56
            && IpeOps.OFF_SRC_SPAN == 64);
  }

  /** Entry value storage is byte arrays plus one int: no guest edges. */
  private static void storageOnlyShape() {
    for (var field : IpeRegistry.Entry.class.getDeclaredFields()) {
      check(
          "entry-field-storage-only-" + field.getName(),
          field.getType() == byte[].class || field.getType() == int.class);
    }
    check("entry-field-count-8", IpeRegistry.Entry.class.getDeclaredFields().length == 8);
  }

  private static Addr k1;
  private static Addr k1struct;
  private static Addr k2;
  private static Addr k3;

  private static void acquireKeys() throws Throwable {
    // Each Stop.frame call is a fresh Info identity, hence a distinct
    // canonical image; reusing one Info across fibers shares the owner.
    Info stopA = Stop.frame(0, 1);
    Addr[] p1 = keyPair(stopA);
    k1struct = p1[0];
    k1 = p1[1];
    check("k1-native-token-16", k1.profile() == Addr.Profile.NATIVE && k1.token == 16);
    check("k1-resolves", StackDecodeItbl.lookupImageByKey(k1) != null);
    Addr[] p1b = keyPair(stopA);
    check("k1-canonical-same-owner", p1b[1].owner == k1.owner);
    Addr[] p2 = keyPair(Stop.frame(1, 1));
    k2 = p2[1];
    Addr[] p3 = keyPair(Stop.frame(2, 0));
    k3 = p3[1];
    check("k2-resolves", StackDecodeItbl.lookupImageByKey(k2) != null);
    check("k3-resolves", StackDecodeItbl.lookupImageByKey(k3) != null);
    check(
        "keys-distinct-owners", k1.owner != k2.owner && k1.owner != k3.owner && k2.owner != k3.owner);
    check("k1struct-token-0", k1struct.profile() == Addr.Profile.NATIVE && k1struct.token == 0);
    check("struct-token-misses-registry", StackDecodeItbl.lookupImageByKey(k1struct) == null);
  }

  private static void publish(Addr key, String[] fields, int desc) {
    IpeRegistry.publish(
        key,
        fields[0],
        fields[1],
        fields[2],
        fields[3],
        fields[4],
        fields[5],
        fields[6],
        desc);
  }

  private static void missLegs() {
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      Addr outBuf = out.addr(0);
      byte[] before = snapBytes(out);
      // Unknown owner: open NATIVE token-16 over unregistered storage.
      try (NativeSegment foreign = new NativeSegment(32)) {
        check("miss-unknown-owner", !IpeOps.lookup(foreign.addr(16), outBuf));
      }
      check("miss-unknown-untouched", Arrays.equals(before, snapBytes(out)));
      // Struct token over a registered image owner.
      check("miss-struct-token", !IpeOps.lookup(k1struct, outBuf));
      check("miss-struct-untouched", Arrays.equals(before, snapBytes(out)));
      // Closed owner.
      NativeSegment tmp = new NativeSegment(32);
      Addr closedKey = tmp.addr(16);
      tmp.close();
      check("miss-closed-owner", !IpeOps.lookup(closedKey, outBuf));
      check("miss-closed-untouched", Arrays.equals(before, snapBytes(out)));
      // Foreign profiles.
      check("miss-pure-profile", !IpeOps.lookup(Addr.pure(16), outBuf));
      check("miss-pure-untouched", Arrays.equals(before, snapBytes(out)));
      check(
          "miss-static-profile",
          !IpeOps.lookup(Addr.staticBytes(new byte[] {'x', 0}).plus(16), outBuf));
      check("miss-static-untouched", Arrays.equals(before, snapBytes(out)));
      // Registered image with no published entry (k3 stays unpublished).
      check("miss-unpublished-registered", !IpeOps.lookup(k3, outBuf));
      check("miss-unpublished-untouched", Arrays.equals(before, snapBytes(out)));
    }
  }

  private static void publishLegs() {
    publish(k1, K1_FIELDS, K1_DESC);
    check("publish-k1", true);
    // Idempotent: equal entry through distinct String objects.
    String[] copy = new String[K1_FIELDS.length];
    for (int i = 0; i < copy.length; i++) {
      copy[i] = new String(K1_FIELDS[i]);
    }
    publish(k1, copy, K1_DESC);
    check("publish-k1-idempotent", true);
    // Conflicting entry refuses loudly.
    String[] conflict = copy.clone();
    conflict[2] = "conflicting-label";
    try {
      publish(k1, conflict, K1_DESC);
      check("publish-k1-conflict-refuses", false);
    } catch (IllegalStateException refused) {
      check("publish-k1-conflict-refuses", true);
    }
    String[] conflictDesc = copy.clone();
    try {
      publish(k1, conflictDesc, K1_DESC + 1);
      check("publish-k1-conflict-desc-refuses", false);
    } catch (IllegalStateException refused) {
      check("publish-k1-conflict-desc-refuses", true);
    }
    // Original entry intact after the refused conflicts.
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      check("post-conflict-still-hits", IpeOps.lookup(k1, outBuf));
      Addr label = outBuf.readAddrOff(IpeOps.OFF_LABEL / 8);
      check(
          "post-conflict-original-bytes",
          Arrays.equals(
              rawBytes(label, StackDecodeItbl.encodeCString(K1_FIELDS[2]).length),
              StackDecodeItbl.encodeCString(K1_FIELDS[2])));
    }
    // Key validation refusals store nothing.
    try (NativeSegment foreign = new NativeSegment(32)) {
      final Addr unknown = foreign.addr(16);
      expect(
          "publish-unknown-refuses",
          IllegalStateException.class,
          () -> publish(unknown, K1_FIELDS, K1_DESC));
    }
    expect(
        "publish-struct-token-refuses",
        IllegalStateException.class,
        () -> publish(k1struct, K1_FIELDS, K1_DESC));
    NativeSegment tmp = new NativeSegment(32);
    Addr closedKey = tmp.addr(16);
    tmp.close();
    expect(
        "publish-closed-refuses",
        IllegalStateException.class,
        () -> publish(closedKey, K1_FIELDS, K1_DESC));
    expect(
        "publish-pure-refuses",
        IllegalStateException.class,
        () -> publish(Addr.pure(16), K1_FIELDS, K1_DESC));
    // A refused publish leaves no entry behind: fresh shape still misses.
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      check("refused-publish-no-entry", !IpeOps.lookup(k3, out.addr(0)));
    }
    publish(k2, K2_FIELDS, K2_DESC);
    check("publish-k2-coexists", true);
  }

  /** Verifies one hit image: exact words, desc, cells, and string bytes. */
  private static void verifyHit(Addr key, Addr outBuf, String[] fields, int desc, String tag) {
    check(tag + "-hit", IpeOps.lookup(key, outBuf));
    long expectInfo = ((NativeSegment) key.owner).baseAddress() + key.token;
    check(tag + "-info-echoes-key", outBuf.readInt64OffAt(IpeOps.OFF_INFO) == expectInfo);
    // Raw words are visible (install-after-write): nonzero, pairwise distinct.
    long[] words = new long[STRING_CELLS.length];
    for (int i = 0; i < words.length; i++) {
      words[i] = outBuf.readInt64OffAt(STRING_CELLS[i]);
    }
    boolean distinct = true;
    for (int i = 0; i < words.length; i++) {
      if (words[i] == 0) {
        distinct = false;
      }
      for (int j = i + 1; j < words.length; j++) {
        if (words[i] == words[j]) {
          distinct = false;
        }
      }
    }
    check(tag + "-words-visible-distinct", distinct);
    // Desc u32 LE plus zero padding.
    check(
        tag + "-desc-u32le",
        ((int) outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC)) == desc
            && outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC + 4) == 0);
    // Each cell loads to the exact encoded bytes with NUL termination.
    for (int i = 0; i < STRING_CELLS.length; i++) {
      Addr loaded = outBuf.readAddrOff(STRING_CELLS[i] / 8);
      byte[] expect = StackDecodeItbl.encodeCString(fields[i]);
      check(tag + "-cell" + i + "-native-token0",
          loaded.profile() == Addr.Profile.NATIVE && loaded.token == 0);
      check(tag + "-cell" + i + "-exact-bytes",
          Arrays.equals(rawBytes(loaded, expect.length), expect));
      check(tag + "-cell" + i + "-nul-terminated",
          loaded.readInt8Off(expect.length - 1) == 0);
    }
    // CString truncation at the first NUL for the embedded-NUL vector.
    if (tag.equals("k2")) {
      Addr ty = outBuf.readAddrOff(IpeOps.OFF_TY_DESC / 8);
      check("k2-embedded-nul-truncates",
          new String(cBytes(ty, 64), StandardCharsets.UTF_8).equals("with"));
    }
    // Info cell at offset 0 is never registered: loading faults closed.
    try {
      outBuf.readAddrOff(IpeOps.OFF_INFO / 8);
      check(tag + "-info-unregistered", false);
    } catch (IllegalStateException refused) {
      check(tag + "-info-unregistered", true);
    }
  }

  private static void hitLegs() {
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      verifyHit(k1, out.addr(0), K1_FIELDS, K1_DESC, "k1");
    }
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      verifyHit(k2, out.addr(0), K2_FIELDS, K2_DESC, "k2");
    }
    // Snapshots are private per lookup: equal bytes, distinct owners.
    try (NativeSegment o1 = new NativeSegment(IpeOps.ENT_BYTES);
        NativeSegment o2 = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr b1 = o1.addr(0);
      Addr b2 = o2.addr(0);
      check("privacy-both-hit", IpeOps.lookup(k1, b1) && IpeOps.lookup(k1, b2));
      Addr t1 = b1.readAddrOff(IpeOps.OFF_TABLE_NAME / 8);
      Addr t2 = b2.readAddrOff(IpeOps.OFF_TABLE_NAME / 8);
      byte[] expect = StackDecodeItbl.encodeCString(K1_FIELDS[0]);
      check("privacy-equal-bytes",
          Arrays.equals(rawBytes(t1, expect.length), expect)
              && Arrays.equals(rawBytes(t2, expect.length), expect));
      check("privacy-distinct-owners", t1.owner != t2.owner);
    }
    // Re-lookup into the same out buffer replaces the table; loads keep working.
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      check("retarget-k1-first", IpeOps.lookup(k1, outBuf));
      check("retarget-k2-second", IpeOps.lookup(k2, outBuf));
      Addr label = outBuf.readAddrOff(IpeOps.OFF_LABEL / 8);
      byte[] expect = StackDecodeItbl.encodeCString(K2_FIELDS[2]);
      check("retarget-loads-k2", Arrays.equals(rawBytes(label, expect.length), expect));
      check("retarget-info-echoes-k2",
          outBuf.readInt64OffAt(IpeOps.OFF_INFO)
              == ((NativeSegment) k2.owner).baseAddress() + k2.token);
    }
    // Nonzero-token out buffer: image lands at the token, neighbors untouched.
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES + 16)) {
      out.fill(0, IpeOps.ENT_BYTES + 16, (byte) 0x33);
      Addr outBuf = out.addr(8);
      check("token8-hit", IpeOps.lookup(k1, outBuf));
      check(
          "token8-info",
          outBuf.readInt64OffAt(IpeOps.OFF_INFO)
              == ((NativeSegment) k1.owner).baseAddress() + k1.token);
      Addr span = outBuf.readAddrOff(IpeOps.OFF_SRC_SPAN / 8);
      byte[] expect = StackDecodeItbl.encodeCString(K1_FIELDS[6]);
      check("token8-span-loads", Arrays.equals(rawBytes(span, expect.length), expect));
      boolean neighborsClean = true;
      for (int i = 0; i < 8; i++) {
        if (out.getByte(i) != (byte) 0x33) {
          neighborsClean = false;
        }
      }
      for (int i = 80; i < 88; i++) {
        if (out.getByte(i) != (byte) 0x33) {
          neighborsClean = false;
        }
      }
      check("token8-neighbors-untouched", neighborsClean);
    }
  }

  private static void hitNegatives() {
    try (NativeSegment shortOut = new NativeSegment(IpeOps.ENT_BYTES - 1)) {
      final Addr shortBuf = shortOut.addr(0);
      expect(
          "neg-short-outbuf",
          IndexOutOfBoundsException.class,
          () -> IpeOps.lookup(k1, shortBuf));
    }
    expect(
        "neg-pure-outbuf", IllegalStateException.class, () -> IpeOps.lookup(k1, Addr.pure(0)));
    NativeSegment tmp = new NativeSegment(IpeOps.ENT_BYTES);
    Addr closedBuf = tmp.addr(0);
    tmp.close();
    expect(
        "neg-closed-outbuf", IllegalStateException.class, () -> IpeOps.lookup(k1, closedBuf));
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      final Addr overrun = out.addr(1);
      expect(
          "neg-token-overrun",
          IndexOutOfBoundsException.class,
          () -> IpeOps.lookup(k1, overrun));
    }
    expect("neg-null-outbuf", NullPointerException.class, () -> IpeOps.lookup(k1, null));
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      final Addr outBuf = out.addr(0);
      expect("neg-null-key", NullPointerException.class, () -> IpeOps.lookup(null, outBuf));
    }
  }

  /**
   * IPE-D1: a hit must not invalidate unrelated pointer cells on the
   * owner. Two lookups into disjoint records on one owner keep both
   * records loadable; same-record retarget still replaces; an
   * unrelated manually installed cell outside both records survives.
   */
  private static void twoRecordIsolation() {
    try (NativeSegment out = new NativeSegment(2 * IpeOps.ENT_BYTES)) {
      Addr r0 = out.addr(0);
      Addr r1 = out.addr(IpeOps.ENT_BYTES);
      check("d1-first-hits", IpeOps.lookup(k1, r0));
      byte[] before = snapBytes(out);
      check("d1-second-hits", IpeOps.lookup(k2, r1));
      byte[] after = snapBytes(out);
      boolean intact = true;
      for (int i = 0; i < IpeOps.ENT_BYTES; i++) {
        intact &= before[i] == after[i];
      }
      check("d1-first-bytes-intact", intact);
      String firstTable;
      try {
        Addr t1 = r0.readAddrOff(IpeOps.OFF_TABLE_NAME / 8);
        firstTable = new String(cBytes(t1, 64), StandardCharsets.UTF_8);
      } catch (Throwable t) {
        firstTable = "THREW:" + t;
      }
      check("d1-first-cells-survive", K1_FIELDS[0].equals(firstTable));
      Addr t2 = r1.readAddrOff(IpeOps.OFF_TABLE_NAME / 8);
      check(
          "d1-second-loads",
          K2_FIELDS[0].equals(new String(cBytes(t2, 64), StandardCharsets.UTF_8)));
    }
    try (NativeSegment out = new NativeSegment(3 * IpeOps.ENT_BYTES)) {
      NativeSegment keep = NativeSegment.readOnlyCString(new byte[] {'z', 0});
      long keepOff = 2L * IpeOps.ENT_BYTES;
      out.setLong(keepOff, keep.baseAddress());
      Map<Long, Addr.PointerTarget> extra = new LinkedHashMap<>();
      extra.put(keepOff, new Addr.PointerTarget(keep, 0));
      Addr.installPointerCells(out, extra);
      check("d1-unrelated-hits", IpeOps.lookup(k1, out.addr(0)));
      String keptStr;
      try {
        Addr kept = out.addr(0).readAddrOff(keepOff / 8);
        keptStr = new String(cBytes(kept, 8), StandardCharsets.UTF_8);
      } catch (Throwable t) {
        keptStr = "THREW:" + t;
      }
      check("d1-unrelated-survives", "z".equals(keptStr));
    }
  }

  private static void run() throws Throwable {
    descriptorShape();
    storageOnlyShape();
    acquireKeys();
    missLegs();
    publishLegs();
    hitLegs();
    twoRecordIsolation();
    hitNegatives();
    System.out.println("ipe-checks " + checks);
  }

  public static void main(String[] args) throws Throwable {
    run();
  }
}
