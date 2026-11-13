// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * Focused {@code whereFrom#} checks (Goal 0028 wherefrom slice,
 * constructor domain): descriptor shape, hit legs (status, flag, 72-byte
 * image, cleared lanes), miss legs (status, flag, byte-identical buffer —
 * including misses with unvalidatable buffers, proving the retained
 * miss-before-output-validation order), and loud-refusal legs
 * (unsupported carriers, missing heap info, bad hit-path buffers).
 *
 * <p>Test-only wiring: constructor {@link Info} descriptors carry
 * synthetic {@link Info.HeapInfo} bindings whose keys are acquired through
 * the {@link IpeCheck} frame-snapshot recipe and published with explicit
 * synthetic provenance vectors. Production heap-info wiring is
 * Linker-owned; nothing here claims real binder/module provenance.
 *
 * <p>Run: {@code timeout 120 java --enable-native-access=ALL-UNNAMED -Xmx1g
 * -cp <rts>:<rts-test> ghcjvm.rts.WhereFromCheck}.
 */
public final class WhereFromCheck {
  private WhereFromCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  // Synthetic entry vector in prov order (table_name, ty_desc, label,
  // unit_id, module, src_file, src_span). Explicit test fiction: no
  // binder/module provenance is claimed.
  private static final String[] HIT_FIELDS = {
    "syn-wherefrom-table", "SynWhereFrom", "syn-probe", "syn-unit-wf",
    "Syn.Mod.WhereFrom", "synthetic/WhereFrom.hs", "7:7-8:8"
  };
  private static final int HIT_DESC = 0x12345678;

  private static Addr kHit;
  private static Addr kHitStruct;
  private static Addr kMiss;
  private static Addr kOut;

  /**
   * Builds one single-frame fiber, snapshots it, and returns {struct, key}.
   * Payload pushes match the frame's declared extents exactly. (Recipe
   * copied from {@code IpeCheck}; that file is seed read-only.)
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

  private static void acquireKeys() throws Throwable {
    Addr[] hit = keyPair(Stop.frame(10, 1));
    kHitStruct = hit[0];
    kHit = hit[1];
    Addr[] miss = keyPair(Stop.frame(11, 1));
    kMiss = miss[1];
    Addr[] out = keyPair(Stop.frame(12, 1));
    kOut = out[1];
    check("kHit-resolves", StackDecodeItbl.lookupImageByKey(kHit) != null);
    check("kMiss-resolves", StackDecodeItbl.lookupImageByKey(kMiss) != null);
    check("kOut-resolves", StackDecodeItbl.lookupImageByKey(kOut) != null);
    check("keys-distinct-owners",
        kHit.owner != kMiss.owner && kHit.owner != kOut.owner && kMiss.owner != kOut.owner);
    check("kHitStruct-token-0",
        kHitStruct.profile() == Addr.Profile.NATIVE && kHitStruct.token == 0);
  }

  /**
   * One constructor carrier over a synthetic heap-info binding. The image
   * layout values are Linker-owned in production and opaque to {@link
   * WhereFromOps} (it reads only the key); the pinned {@code
   * constrNativeType} call keeps the native-type word honest for the
   * pointer-free single-word shape.
   */
  private static Con conFor(Addr structAddr, Addr keyAddr) {
    Info info = Info.constructor("Probe", 1, new byte[] {Abi.REP_INT});
    info.attachHeapInfo(new Info.HeapInfo(
        structAddr, keyAddr, Info.constrNativeType(0, 1), 0, 0, 1, new int[] {8}));
    return Con.make(info, new long[] {7L}, new Object[0]);
  }

  private static void publishHitEntries() {
    IpeRegistry.publish(kHit, HIT_FIELDS[0], HIT_FIELDS[1], HIT_FIELDS[2], HIT_FIELDS[3],
        HIT_FIELDS[4], HIT_FIELDS[5], HIT_FIELDS[6], HIT_DESC);
    check("publish-hit", true);
    IpeRegistry.publish(kOut, HIT_FIELDS[0], HIT_FIELDS[1], HIT_FIELDS[2], HIT_FIELDS[3],
        HIT_FIELDS[4], HIT_FIELDS[5], HIT_FIELDS[6], HIT_DESC);
    check("publish-out", true);
  }

  private static void descriptorShape() throws Exception {
    var whereFrom =
        WhereFromOps.class.getMethod("whereFrom", Fiber.class, Object.class, Addr.class);
    check("descriptor-public-static-int-3",
        java.lang.reflect.Modifier.isPublic(whereFrom.getModifiers())
            && java.lang.reflect.Modifier.isStatic(whereFrom.getModifiers())
            && whereFrom.getReturnType() == int.class);
  }

  private static void poisonLanes(Fiber f) {
    f.w[0] = 0xDEADBEEFL;
    for (int i = 0; i < f.r.length; i++) {
      f.r[i] = "stale-lane-" + i;
    }
  }

  private static boolean lanesClear(Fiber f) {
    for (Object lane : f.r) {
      if (lane != null) {
        return false;
      }
    }
    return true;
  }

  private static void hitLeg() {
    Con probe = conFor(kHitStruct, kHit);
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      Addr outBuf = out.addr(0);
      byte[] before = snapBytes(out);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      poisonLanes(f);
      int status = WhereFromOps.whereFrom(f, probe, outBuf);
      check("hit-status-return", status == Abi.RETURN);
      check("hit-flag-1", f.w[0] == 1);
      check("hit-buffer-filled", !Arrays.equals(before, snapBytes(out)));
      check("hit-ref-lanes-clear", lanesClear(f));
      long expectInfo = ((NativeSegment) kHit.owner).baseAddress() + kHit.token;
      check("hit-info-echoes-key", outBuf.readInt64OffAt(IpeOps.OFF_INFO) == expectInfo);
      check("hit-desc-u32le", outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == HIT_DESC);
      Addr label = outBuf.readAddrOff(IpeOps.OFF_LABEL / 8);
      byte[] expectLabel = StackDecodeItbl.encodeCString(HIT_FIELDS[2]);
      check("hit-label-cell-loads", Arrays.equals(rawBytes(label, expectLabel.length), expectLabel));
    }
  }

  private static void missLegs() {
    Con probe = conFor(kHitStruct, kMiss);
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      Addr outBuf = out.addr(0);
      byte[] before = snapBytes(out);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      poisonLanes(f);
      int status = WhereFromOps.whereFrom(f, probe, outBuf);
      check("miss-status-return", status == Abi.RETURN);
      check("miss-flag-0", f.w[0] == 0);
      check("miss-buffer-untouched", Arrays.equals(before, snapBytes(out)));
      check("miss-ref-lanes-clear", lanesClear(f));
    }
    // Miss-before-output-validation order: a miss never validates the
    // buffer, so even an unvalidatable buffer is a clean miss, not a fault.
    Fiber nullOut = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    check("miss-null-out-returns", WhereFromOps.whereFrom(nullOut, probe, null) == Abi.RETURN);
    check("miss-null-out-flag-0", nullOut.w[0] == 0);
    Fiber pureOut = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    check("miss-pure-out-returns",
        WhereFromOps.whereFrom(pureOut, probe, Addr.pure(0)) == Abi.RETURN);
    check("miss-pure-out-flag-0", pureOut.w[0] == 0);
    NativeSegment tmp = new NativeSegment(IpeOps.ENT_BYTES);
    Addr closedOut = tmp.addr(0);
    tmp.close();
    Fiber closedFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    check("miss-closed-out-returns",
        WhereFromOps.whereFrom(closedFiber, probe, closedOut) == Abi.RETURN);
    check("miss-closed-out-flag-0", closedFiber.w[0] == 0);
  }

  private static void checkRefused(String tag, Fiber f, int status) {
    check(tag + "-status-fault", status == Abi.FAULT);
    check(tag + "-named-refused",
        f.faultMessage() != null && f.faultMessage().contains("REFUSED"));
  }

  /** Whole reference-bank identity: every lane still the same object. */
  private static boolean refsIdentical(Object[] a, Object[] b) {
    if (a.length != b.length) {
      return false;
    }
    for (int i = 0; i < a.length; i++) {
      if (a[i] != b[i]) {
        return false;
      }
    }
    return true;
  }

  /**
   * Minimal table-backed test Code stub with an {@code info()} call
   * counter. Loud failure on enter (never entered); canonical
   * descriptors by label for trust self-lookup.
   */
  private static final class TableCode extends Code {
    private final Info[] table;
    int infoCalls;

    TableCode(int size) {
      table = new Info[size];
    }

    void bind(int label, Info info) {
      table[label] = info;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("WhereFromCheck: entered");
    }

    @Override
    public Info info(int label) {
      infoCalls++;
      return table[label];
    }
  }

  /**
   * Trust-before-lookup order (RO-MED canary): an unmarked Code whose
   * self-lookup WOULD succeed is refused WITHOUT invoking its virtual
   * {@code info()} — untrusted code must never execute as a side effect
   * of observation. Refusal alone does not discriminate (both orders
   * refuse); the zero call count does.
   */
  private static void trustOrderLeg() {
    TableCode unmarked = new TableCode(1);
    Info info = Info.thunkBlock(unmarked, 0, "wf-trust-order", 0, 0, 0, 0, false);
    unmarked.bind(0, info);
    // Deliberately never marked.
    Thunk probe = new Thunk(info, new long[0], new Object[0]);
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      byte[] before = snapBytes(out);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      poisonLanes(f);
      long[] wordsBefore = f.w.clone();
      Object[] refsBefore = f.r.clone();
      int status = WhereFromOps.whereFrom(f, probe, out.addr(0));
      check("trust-order-status-fault", status == Abi.FAULT);
      check("trust-order-unmarked",
          f.faultMessage() != null && f.faultMessage().contains("unmarked"));
      check("trust-order-zero-info-calls", unmarked.infoCalls == 0);
      check("trust-order-word-bank-preserved", Arrays.equals(wordsBefore, f.w));
      check("trust-order-ref-bank-preserved", refsIdentical(refsBefore, f.r));
      check("trust-order-buffer-untouched", Arrays.equals(before, snapBytes(out)));
    }
    check("trust-order-no-heap", info.heapInfo() == null);
    check("trust-order-no-forward", !StackDecodeItbl.forwardRetains(info));
  }

  /**
   * Deterministic IPE-publication-failure regression (adapted per review:
   * owner-local images materialize fresh keys per attach, so a
   * conflicting pre-publish cannot target the attach key without a seam;
   * a hostile descriptor name exercises the metadata-rejection path with
   * no new production hook and no shared-state poisoning). The unpaired
   * surrogate is rejected by prevalidation BEFORE any image registers,
   * so this leg proves malformed-metadata/zero-image rejection with the
   * record still null and output/banks byte-identical — not an
   * independent publish-before-attach proof (that order is covered by
   * source review of the attach sequence plus the first-observer race
   * legs). The old attach-before-publish order fails the null assertion.
   */
  private static void publishFailureLeg() {
    TableCode trusted = new TableCode(1);
    // Lone high surrogate built explicitly in Java (a literal would risk
    // JSON/tool Unicode normalization into a valid paired surrogate).
    String hostile = "wf-surrogate-" + (char) 0xD800 + "-tail";
    Info info = Info.thunkBlock(trusted, 0, hostile, 0, 0, 0, 0, false);
    trusted.bind(0, info);
    trusted.markTrusted();
    Thunk probe = new Thunk(info, new long[0], new Object[0]);
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      byte[] before = snapBytes(out);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      poisonLanes(f);
      long[] wordsBefore = f.w.clone();
      Object[] refsBefore = f.r.clone();
      int status = WhereFromOps.whereFrom(f, probe, out.addr(0));
      check("publish-failure-status-fault", status == Abi.FAULT);
      check("publish-failure-named",
          f.faultMessage() != null
              && f.faultMessage().contains("REFUSED")
              && f.faultMessage().contains("attach failed"));
      check("publish-failure-word-bank-preserved", Arrays.equals(wordsBefore, f.w));
      check("publish-failure-ref-bank-preserved", refsIdentical(refsBefore, f.r));
      check("publish-failure-buffer-untouched", Arrays.equals(before, snapBytes(out)));
    }
    check("publish-failure-no-heap", info.heapInfo() == null);
    check("publish-failure-no-forward", !StackDecodeItbl.forwardRetains(info));
  }

  private static void refusalLegs() {
    Con hitProbe = conFor(kHitStruct, kOut);
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      Addr outBuf = out.addr(0);
      // Unsupported carriers: thunks, JDK values, null. Never entered,
      // never a faked miss.
      Fiber thunkFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("refuse-thunk", thunkFiber,
          WhereFromOps.whereFrom(thunkFiber, Thunk.linkHolder(), outBuf));
      Fiber jdkFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("refuse-jdk-value", jdkFiber,
          WhereFromOps.whereFrom(jdkFiber, "not-a-closure", outBuf));
      Fiber nullFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused(
          "refuse-null-closure", nullFiber, WhereFromOps.whereFrom(nullFiber, null, outBuf));
      // Constructor-shaped carriers outside the accepted domain.
      Fiber noHeapFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      Con noHeap = Con.make(
          Info.constructor("Probe", 1, new byte[] {Abi.REP_INT}), new long[] {7L}, new Object[0]);
      checkRefused("refuse-no-heapinfo", noHeapFiber,
          WhereFromOps.whereFrom(noHeapFiber, noHeap, outBuf));
      Fiber kindFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      Con wrongKind =
          new Con.C0(Info.block(null, 0, Abi.FUNCTION, "not-a-con", 0, 0, 0, 0));
      checkRefused("refuse-non-constructor-kind", kindFiber,
          WhereFromOps.whereFrom(kindFiber, wrongKind, outBuf));
      // Bad hit-path buffers: loud faults, never uncaught throws.
      Fiber hitNull = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused(
          "refuse-hit-null-out", hitNull, WhereFromOps.whereFrom(hitNull, hitProbe, null));
      Fiber hitPure = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("refuse-hit-pure-out", hitPure,
          WhereFromOps.whereFrom(hitPure, hitProbe, Addr.pure(0)));
      NativeSegment tmp = new NativeSegment(IpeOps.ENT_BYTES);
      Addr closedOut = tmp.addr(0);
      tmp.close();
      Fiber hitClosed = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("refuse-hit-closed-out", hitClosed,
          WhereFromOps.whereFrom(hitClosed, hitProbe, closedOut));
    }
    // Short hit-path buffer: refused before any write.
    Con shortProbe = conFor(kHitStruct, kOut);
    try (NativeSegment narrow = new NativeSegment(8)) {
      narrow.fill(0, 8, (byte) 0x5A);
      byte[] before = snapBytes(narrow);
      Fiber hitShort = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("refuse-hit-short-out", hitShort,
          WhereFromOps.whereFrom(hitShort, shortProbe, narrow.addr(0)));
      check("refuse-hit-short-untouched", Arrays.equals(before, snapBytes(narrow)));
    }
    // Null fiber is a programming error, not a fiber fault.
    try {
      WhereFromOps.whereFrom(null, shortProbe, Addr.pure(0));
      check("null-fiber-throws", false);
    } catch (NullPointerException expected) {
      check("null-fiber-throws", true);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: WhereFromCheck");
    }
    descriptorShape();
    acquireKeys();
    publishHitEntries();
    hitLeg();
    missLegs();
    refusalLegs();
    trustOrderLeg();
    publishFailureLeg();
    System.out.println("WhereFromCheck: " + checks + " checks passed");
  }
}
