// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;
import java.util.List;
import java.util.concurrent.CountDownLatch;

/**
 * Focused {@code whereFrom#} checks for the no-force THUNK/PAP carrier seam
 * (Goal 0024 adopted contract plus all verified corrections through the
 * FINAL data-layout/trust-gate delta). Mirrors {@link WhereFromCheck}
 * structure: pure layout legs, trust-table audit, lazy-attach THUNK hit
 * legs (status, flag, 72-byte image, cleared lanes, attached record +
 * struct + roundtrip pins), shape-table, repeat-stability, drift,
 * malformed-first-value, plain-ctor, bad-buffer, PAP race + shared-image
 * + bare-FUN legs, and loud-refusal legs (slot geometry, unproven width,
 * CAF/static, BLACKHOLE, INDIRECTION, trust, unsupported carriers).
 *
 * <p>Failing-first map (legs run in order; the run stops at the first
 * RED — every RED below is INTENDED until the integrator's wiring
 * batch lands; no assertion is weakened to pass on the unwired tree):
 *
 * <ul>
 *   <li>{@code layout-*}: PURE {@link ThunkPapLayout} legs (pointer
 *       classifier, counts, width gate, native-type table, offsets,
 *       tag facts, header words, data sizes, numeric bases).
 *       Gate-independent: green once the file compiles (see below).
 *   <li>{@code audit-*}: trust-table self-consistency (fixture
 *       wiring). GREEN once the file compiles.
 *   <li>{@code thunk-hit-*}, {@code thunk-empty-admit-*}, {@code
 *       shape-*}, {@code plain-*}: RUNTIME-RED until lazy attach +
 *       entry publish admit conforming (UNEVALUATED, non-caf) THUNK.
 *       The plain-ctor leg proves {@code new Thunk} stays dynamic.
 *   <li>{@code thunk-repeat-*}: RUNTIME-RED until repeat observations
 *       resolve to the same image (no map growth).
 *   <li>{@code drift-*}: RUNTIME-RED until every observation validates
 *       captured lengths against authoritative Info counts (drift
 *       refuses, record unmoved, re-admit hits).
 *   <li>{@code malformed-first-*}: RUNTIME-RED until count validation
 *       runs BEFORE first allocation (first-sight drift refuses with
 *       zero allocation; first valid sight attaches + hits).
 *   <li>{@code hit-badbuf-*}: RUNTIME-RED on the {@code out buffer}
 *       needle until the THUNK hit path shares hit-validation.
 *   <li>{@code pap-race-*}, {@code pap-hit-*}, {@code pap-barefun-*}:
 *       RUNTIME-RED until the lazy canonical shared PAP image + fixed
 *       generic {@code PAP/PAP} entry lands (race-safe, descriptor-
 *       independent, bare-FUN-identical and target-defined).
 *   <li>{@code geo-*}: RUNTIME-RED until dirty env slots refuse the
 *       whole observation named with slot index + class (before
 *       attach: no record lands).
 *   <li>{@code unproven-*}: RUNTIME-RED until nonzero-word carriers
 *       without the per-site full-width proof refuse named.
 *   <li>{@code caf-*}: COMPILE-RED until {@code Thunk.cafThunk} exists,
 *       then RUNTIME-RED until the CAF gate (before any heap metadata)
 *       lands.
 *   <li>{@code bh-*}, {@code ind-*}: RUNTIME-RED until the named state
 *       gates land (no-entry canaries: state, payload, owner all
 *       unchanged; payloads verifiably would-hit, so REFUSED proves no
 *       chase and no enter).
 *   <li>{@code trust-mismatch}, {@code trust-unregistered}, {@code
 *       trust-unmarked}: RUNTIME-RED until the trust gate lands
 *       (canonical self-lookup + Linker-marked Code, else named
 *       refusal with zero allocation).
 *   <li>{@code refuse-null-closure}, {@code refuse-jdk-value}, {@code
 *       refuse-non-constructor-kind}, {@code refuse-no-heapinfo},
 *       {@code null-fiber-throws}: GREEN, preserved constructor-path
 *       behavior (the constructor path is unchanged: no lazy attach,
 *       no trust checks, gap refuses).
 * </ul>
 *
 * <p>THUNK miss legs are INTENTIONALLY ABSENT: lazy attach + publish on
 * first observation makes every valid THUNK observation a hit.
 * Miss-before-output order stays pinned for constructors by {@link
 * WhereFromCheck}. Unpublished link holders pin NOTHING here (pre-link
 * behavior is unspecified; post-link they refuse by the state rule).
 * Narrow captures are OWED future work (no legs; full-width proof or
 * zero words only). Native bare-FUN equivalence is explicitly
 * UNCLAIMED (no Haskell PAP observation exists in this slice; the
 * bare-FUN-identical legs pin target-defined behavior only).
 *
 * <p>WIRING REQUIREMENTS (integrator-owned, this file designs against
 * them): (1) FROZEN {@code public static Thunk.cafThunk(Info)} and
 * {@code cafThunk(Info,long[],Object[])} (CAF factory; plain {@code new
 * Thunk} stays dynamic); (2) FROZEN {@code Info.thunkBlock(Code,int,
 * String,int wordArgs,int refArgs,int wordSlots,int refSlots,boolean
 * captureWordsFullWidth)} (proven test Infos; compiler counts
 * authoritative); (3) FROZEN package-private {@code Code.markTrusted()}
 * called by the Linker post-construction (assumed instance method —
 * see below); (4) lazy per-Info THUNK attach under lock on first
 * observation + entry publish from descriptor identity ({@code
 * closureDescU32 = nativeType}); (5) the ONE shared PAP image + fixed
 * generic entry published lazily under lock (idempotent-equal,
 * race-safe); (6) gate widening: THUNK observations require (a)
 * snapshot lengths equal Info counts, (b) canonical self-lookup {@code
 * info.code.info(info.label) == info}, (c) Linker-marked trusted Code,
 * plus (UNEVALUATED, non-caf), clean envs, and the width gate — else
 * named refusal with ZERO allocation. PAP observations are
 * trust-exempt (shared path over per-value descriptors); constructor
 * observations keep their unchanged path (no trust checks).
 *
 * <p>Check discipline: STATIC canonical THUNK {@link Info}s only (no
 * per-value Info allocation — models {@code Code.info(label)}
 * canonical descriptors): (0,0)-shaped Infos via {@link Info#thunk},
 * all others via {@link Info#thunkBlock} with exact counts and the
 * width-rule proof bit. The check NEVER attaches THUNK metadata and
 * NEVER publishes THUNK entries (all attach/publish is gate-side and
 * asserted post-observation). Every fixture violates AT MOST ONE gate
 * (fully conforming otherwise), so every leg is gate-order-robust;
 * only specified orders are pinned (validation before allocation;
 * CAF/geometry before metadata). Assumed (flagged for integrator
 * confirmation): {@code markTrusted()} is an instance method called
 * once per Code; thunkBlock wordSlots/refSlots mirror the capture
 * counts in fixtures (gate-irrelevant for these primops, which
 * validate against wordArgs/refArgs only — mirrored values stay
 * coherent under any slots reading).
 *
 * <p>No-force discipline: table-backed {@link Code} stubs throw from
 * {@code run} (never entered) and serve canonical {@link #info} for
 * self-lookup (the trust gate legitimately calls it). The primop never
 * reads {@code payload()}; the TEST reads payload/owner ONLY as
 * no-entry canaries around BH/IND refusals.
 *
 * <p>Run: {@code timeout 120 java --enable-native-access=ALL-UNNAMED -Xmx1g
 * -cp <rts>:<rts-test> ghcjvm.rts.WhereFromThunkPapCheck}.
 */
public final class WhereFromThunkPapCheck {
  private WhereFromThunkPapCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void expectThrow(String name, Class<? extends Throwable> expect, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, expect.isInstance(t));
      return;
    }
    check(name, false);
  }

  /**
   * Minimal table-backed test Code stub: canonical descriptors by
   * label for trust self-lookup, loud failure on enter. No production
   * test seam is needed (same package).
   */
  private static final class CanonicalCode extends Code {
    private final Info[] table;

    CanonicalCode(int size) {
      table = new Info[size];
    }

    void bind(int label, Info info) {
      table[label] = info;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("WhereFromThunkPapCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      return table[label];
    }
  }

  /** Exact CAF diagnostic (correction 3): asserted verbatim, never weakened. */
  private static final String CAF_NEEDLE = "CAF/static thunk: THUNK_STATIC semantics outstanding";

  /** Fixed generic shared PAP entry names (correction 2). */
  private static final String PAP_TABLE = "PAP";
  private static final String PAP_LABEL = "PAP";

  private static final long INT_BITS = 0xEDCBA9876543210FL;
  private static final long DBL_BITS = 0x7FF8000000000001L;

  // Canonical labels on TRUSTED (single source: construction + bind).
  private static final int L_HIT = 0;
  private static final int L_EMPTY = 1;
  private static final int L_REPEAT = 2;
  private static final int L_DRIFT = 3;
  private static final int L_DRIFTFIRST = 4;
  private static final int L_BADBUF = 5;
  private static final int L_GEO_STR = 6;
  private static final int L_GEO_ADDR = 7;
  private static final int L_GEO_NULL = 8;
  private static final int L_BH = 9;
  private static final int L_IND = 10;
  private static final int L_CAF_E = 11;
  private static final int L_CAF_F = 12;
  private static final int L_CAF_BIG = 13;
  private static final int L_SHP_01 = 14;
  private static final int L_SHP_20 = 15;
  private static final int L_SHP_02 = 16;
  private static final int L_PLAIN = 17;
  private static final int L_UNPROVEN = 18;
  private static final int L_ELEM_T = 19;
  private static final int L_M = 60;
  private static final int L_UX = 63;
  private static final int L_U = 0;

  private static final CanonicalCode TRUSTED = new CanonicalCode(64);
  private static final CanonicalCode UNMARKED = new CanonicalCode(64);

  // Static canonical THUNK Infos, one per (leg-group, shape), with exact
  // compiler counts and the width-rule proof bit. All start heap-less;
  // the gate lazily attaches on first valid observation.
  private static final Info WF_HIT =
      Info.thunkBlock(TRUSTED, L_HIT, "wf-thunk-hit", 2, 2, 2, 2, true);
  private static final Info WF_EMPTY = Info.thunk(TRUSTED, L_EMPTY, "wf-thunk-empty");
  private static final Info WF_REPEAT =
      Info.thunkBlock(TRUSTED, L_REPEAT, "wf-thunk-repeat", 1, 1, 1, 1, true);
  private static final Info WF_DRIFT =
      Info.thunkBlock(TRUSTED, L_DRIFT, "wf-thunk-drift", 1, 1, 1, 1, true);
  private static final Info WF_DRIFTFIRST =
      Info.thunkBlock(TRUSTED, L_DRIFTFIRST, "wf-thunk-driftfirst", 1, 1, 1, 1, true);
  private static final Info WF_BADBUF =
      Info.thunkBlock(TRUSTED, L_BADBUF, "wf-thunk-badbuf", 1, 0, 1, 0, true);
  private static final Info WF_GEO_STR =
      Info.thunkBlock(TRUSTED, L_GEO_STR, "wf-thunk-geo-str", 0, 2, 0, 2, false);
  private static final Info WF_GEO_ADDR =
      Info.thunkBlock(TRUSTED, L_GEO_ADDR, "wf-thunk-geo-addr", 0, 1, 0, 1, false);
  private static final Info WF_GEO_NULL =
      Info.thunkBlock(TRUSTED, L_GEO_NULL, "wf-thunk-geo-null", 1, 2, 1, 2, true);
  private static final Info WF_BH = Info.thunkBlock(TRUSTED, L_BH, "wf-thunk-bh", 1, 1, 1, 1, true);
  private static final Info WF_IND =
      Info.thunkBlock(TRUSTED, L_IND, "wf-thunk-ind", 0, 1, 0, 1, false);
  private static final Info WF_CAF_E = Info.thunk(TRUSTED, L_CAF_E, "wf-caf-empty");
  private static final Info WF_CAF_F =
      Info.thunkBlock(TRUSTED, L_CAF_F, "wf-caf-full", 1, 1, 1, 1, true);
  private static final Info WF_CAF_BIG =
      Info.thunkBlock(TRUSTED, L_CAF_BIG, "wf-caf-big", 3, 2, 3, 2, true);
  private static final Info WF_SHP_01 =
      Info.thunkBlock(TRUSTED, L_SHP_01, "wf-thunk-shp-01", 1, 0, 1, 0, true);
  private static final Info WF_SHP_20 =
      Info.thunkBlock(TRUSTED, L_SHP_20, "wf-thunk-shp-20", 0, 2, 0, 2, false);
  private static final Info WF_SHP_02 =
      Info.thunkBlock(TRUSTED, L_SHP_02, "wf-thunk-shp-02", 2, 0, 2, 0, true);
  private static final Info WF_PLAIN =
      Info.thunkBlock(TRUSTED, L_PLAIN, "wf-thunk-plain", 1, 1, 1, 1, true);
  private static final Info WF_UNPROVEN =
      Info.thunkBlock(TRUSTED, L_UNPROVEN, "wf-thunk-unproven", 2, 1, 2, 1, false);
  private static final Info WF_ELEM_T = Info.thunk(TRUSTED, L_ELEM_T, "wf-elem-thunk");
  private static final Info WF_M1 = Info.thunkBlock(TRUSTED, L_M, "wf-m1", 1, 1, 1, 1, true);
  private static final Info WF_M2 = Info.thunkBlock(TRUSTED, L_M, "wf-m2", 1, 1, 1, 1, true);
  private static final Info WF_UX = Info.thunkBlock(TRUSTED, L_UX, "wf-ux", 1, 1, 1, 1, true);
  private static final Info WF_U = Info.thunkBlock(UNMARKED, L_U, "wf-u", 1, 1, 1, 1, true);
  // Element descriptors (elements are classified + copied, never observed).
  private static final Info WF_ELEM_C = Info.constructor("WF.ElemC", 1, new byte[] {Abi.REP_INT});
  private static final Info WF_ELEM_FUN =
      Info.blockWithFormal(null, 0, Abi.FUNCTION, "wf-elem-fun", 0, 0, 1, 0, 0);
  private static final Info WF_BAREFUN =
      Info.blockWithFormal(null, 0, Abi.FUNCTION, "wf-bare-fun", 0, 0, 1, 0, 0);
  // Constructor probe (check-attached via the REAL seam: no lazy attach,
  // no trust checks on the constructor path).
  private static final Info CON_PROBE = Info.constructor(
      "WF.Probe", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});

  private static final Con ELEM_CON = Con.make(WF_ELEM_C, new long[] {7L}, new Object[0]);
  private static final Pap ELEM_PAP = Pap.ofFunction(WF_ELEM_FUN);
  private static final HsArray ELEM_ARR = new HsArray(0);
  private static final ByteArray ELEM_BYTES = new ByteArray(8);

  static {
    TRUSTED.bind(L_HIT, WF_HIT);
    TRUSTED.bind(L_EMPTY, WF_EMPTY);
    TRUSTED.bind(L_REPEAT, WF_REPEAT);
    TRUSTED.bind(L_DRIFT, WF_DRIFT);
    TRUSTED.bind(L_DRIFTFIRST, WF_DRIFTFIRST);
    TRUSTED.bind(L_BADBUF, WF_BADBUF);
    TRUSTED.bind(L_GEO_STR, WF_GEO_STR);
    TRUSTED.bind(L_GEO_ADDR, WF_GEO_ADDR);
    TRUSTED.bind(L_GEO_NULL, WF_GEO_NULL);
    TRUSTED.bind(L_BH, WF_BH);
    TRUSTED.bind(L_IND, WF_IND);
    TRUSTED.bind(L_CAF_E, WF_CAF_E);
    TRUSTED.bind(L_CAF_F, WF_CAF_F);
    TRUSTED.bind(L_CAF_BIG, WF_CAF_BIG);
    TRUSTED.bind(L_SHP_01, WF_SHP_01);
    TRUSTED.bind(L_SHP_20, WF_SHP_20);
    TRUSTED.bind(L_SHP_02, WF_SHP_02);
    TRUSTED.bind(L_PLAIN, WF_PLAIN);
    TRUSTED.bind(L_UNPROVEN, WF_UNPROVEN);
    TRUSTED.bind(L_ELEM_T, WF_ELEM_T);
    TRUSTED.bind(L_M, WF_M2);
    UNMARKED.bind(L_U, WF_U);
    TRUSTED.markTrusted();
    // UNMARKED is deliberately never marked; L_UX is deliberately never bound.
  }

  /** First-lookup race echo: every later PAP observation must match it. */
  private static long sRaceEcho;

  private static Thunk elemThunk() {
    return new Thunk(WF_ELEM_T, new long[0], new Object[0]);
  }

  private static long u32(Addr structAddr, long offset) {
    return structAddr.readInt32OffAt(offset) & 0xFFFF_FFFFL;
  }

  /**
   * Attaches the heap record to the constructor probe EXACTLY as the
   * {@link Linker} does (body after {@code UnpackClosureCheck.linkExact};
   * that file is read-only), then publishes its entry (simulating the
   * Linker's constructor IPE publish with synthetic provenance).
   */
  private static void attachConProbe() {
    int ptrs = 0;
    int fields = CON_PROBE.fieldCount();
    for (int i = 0; i < fields; i++) {
      if (CON_PROBE.fieldIsClosure(i)) {
        ptrs++;
      }
    }
    int payloadWords =
        HeapClosureOps.constructorSizeWords(CON_PROBE) - HeapClosureOps.HEADER_WORDS;
    int nonptrWords = payloadWords - ptrs;
    int[] offsets = HeapClosureOps.fieldOffsets(CON_PROBE);
    int nativeType = Info.constrNativeType(ptrs, nonptrWords);
    int zeroTag = CON_PROBE.tag - 1;
    StackDecodeItbl.ImagePair image;
    try {
      image = StackDecodeItbl.imageForConstructor(
          CON_PROBE, ptrs, nonptrWords, zeroTag, nativeType);
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError("WhereFromThunkPapCheck: con image refused: " + e.getMessage());
    }
    CON_PROBE.attachHeapInfo(new Info.HeapInfo(
        image.structAddr, image.keyAddr, nativeType, zeroTag, ptrs, nonptrWords, offsets));
    IpeRegistry.publish(image.keyAddr, "syn-thunkpap-con-table", "SynThunkPapCon", "syn-con-probe",
        "syn-unit-tp", "Syn.Mod.ThunkPap", "synthetic/ThunkPap.hs", "1:1-1:1", nativeType);
    check("con-probe-attached", CON_PROBE.heapInfo() != null);
  }

  /** A Con carrying would-hit wiring, so a chasing gate WOULD hit. */
  private static Con wouldHitCon() {
    return Con.make(CON_PROBE, new long[] {7L}, new Object[0]);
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

  /** Reads one ent CString cell and compares it to the expected image. */
  private static boolean cellMatches(Addr outBuf, int offset, String expect) {
    Addr cell = outBuf.readAddrOff(offset / 8);
    byte[] image = StackDecodeItbl.encodeCString(expect);
    return Arrays.equals(rawBytes(cell, image.length), image);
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

  /** PURE legs: the full {@link ThunkPapLayout} surface, gate-independent. */
  private static void layoutLegs() {
    check("layout-tag-thunk", ThunkPapLayout.TAG_THUNK == 15);
    check("layout-tag-thunk-1-0", ThunkPapLayout.TAG_THUNK_1_0 == 16);
    check("layout-tag-thunk-0-1", ThunkPapLayout.TAG_THUNK_0_1 == 17);
    check("layout-tag-thunk-2-0", ThunkPapLayout.TAG_THUNK_2_0 == 18);
    check("layout-tag-thunk-1-1", ThunkPapLayout.TAG_THUNK_1_1 == 19);
    check("layout-tag-thunk-0-2", ThunkPapLayout.TAG_THUNK_0_2 == 20);
    check("layout-tag-pap", ThunkPapLayout.TAG_PAP == 25);
    check("layout-non-constructor-tag", ThunkPapLayout.NON_CONSTRUCTOR_TAG == -1);
    check("layout-image-tag-slot", ThunkPapLayout.IMAGE_TAG_SLOT == 0);
    check("layout-word-bytes", ThunkPapLayout.WORD_BYTES == 8);
    check("layout-reserved-zero", ThunkPapLayout.THUNK_HEADER_RESERVED == 0L);
    check("layout-pointer-con", ThunkPapLayout.isGuestPointer(ELEM_CON));
    check("layout-pointer-pap", ThunkPapLayout.isGuestPointer(ELEM_PAP));
    check("layout-pointer-thunk", ThunkPapLayout.isGuestPointer(elemThunk()));
    check("layout-pointer-mutvar", ThunkPapLayout.isGuestPointer(new MutVar("v")));
    check("layout-pointer-mvar", ThunkPapLayout.isGuestPointer(new MVar()));
    check("layout-pointer-tvar", ThunkPapLayout.isGuestPointer(new TVar("v", List.of())));
    check("layout-pointer-hsarray", ThunkPapLayout.isGuestPointer(ELEM_ARR));
    check("layout-pointer-bytearray", ThunkPapLayout.isGuestPointer(ELEM_BYTES));
    check("layout-nonpointer-null", !ThunkPapLayout.isGuestPointer(null));
    check("layout-nonpointer-string", !ThunkPapLayout.isGuestPointer("s"));
    check("layout-nonpointer-object", !ThunkPapLayout.isGuestPointer(new Object()));
    check("layout-nonpointer-addr", !ThunkPapLayout.isGuestPointer(Addr.pure(0)));
    check("layout-nonpointer-nulladdr", !ThunkPapLayout.isGuestPointer(Addr.nullAddr()));
    check("layout-nonpointer-descriptor",
        !ThunkPapLayout.isGuestPointer(Info.block(null, 0, Abi.FUNCTION, "d", 0, 0, 0, 0)));
    check("layout-nonpointer-vector", !ThunkPapLayout.isGuestPointer(new long[] {1L}));
    check("layout-nonpointer-exception",
        !ThunkPapLayout.isGuestPointer(new HsException("t", "p")));
    check("layout-nonpointer-apstack", !ThunkPapLayout.isGuestPointer(new ApStack(List.of())));
    check("layout-nonpointer-raise",
        !ThunkPapLayout.isGuestPointer(new Thunk.RaiseClosure(new HsException("t", "p"))));
    check("layout-ptrcount-clean",
        ThunkPapLayout.ptrCount(new Object[] {ELEM_CON, elemThunk()}) == 2);
    check("layout-ptrcount-mixed",
        ThunkPapLayout.ptrCount(new Object[] {ELEM_CON, "dirty", null}) == 1);
    check("layout-ptrcount-empty", ThunkPapLayout.ptrCount(new Object[0]) == 0);
    check("layout-ptrcount-dirty",
        ThunkPapLayout.ptrCount(new Object[] {"a", Addr.pure(0)}) == 0);
    expectThrow("layout-ptrcount-null", NullPointerException.class,
        () -> ThunkPapLayout.ptrCount(null));
    check("layout-nonptrs", ThunkPapLayout.nonptrCount(5) == 5
        && ThunkPapLayout.nonptrCount(0) == 0);
    expectThrow("layout-nonptrs-negative", IllegalArgumentException.class,
        () -> ThunkPapLayout.nonptrCount(-1));
    check("layout-width-zero-noproof", ThunkPapLayout.widthGateSatisfied(0, false));
    check("layout-width-zero-proof", ThunkPapLayout.widthGateSatisfied(0, true));
    check("layout-width-nonzero-noproof", !ThunkPapLayout.widthGateSatisfied(1, false));
    check("layout-width-nonzero-proof", ThunkPapLayout.widthGateSatisfied(1, true));
    check("layout-width-wide-noproof", !ThunkPapLayout.widthGateSatisfied(9, false));
    expectThrow("layout-width-negative", IllegalArgumentException.class,
        () -> ThunkPapLayout.widthGateSatisfied(-1, true));
    int[][] rows = {{1, 0, 16}, {0, 1, 17}, {2, 0, 18}, {1, 1, 19}, {0, 2, 20},
        {0, 0, 15}, {0, 3, 15}, {3, 0, 15}, {1, 2, 15}, {2, 1, 15}, {5, 5, 15}};
    for (int[] row : rows) {
      String tag = "layout-thunk-" + row[0] + "-" + row[1];
      check(tag, ThunkPapLayout.thunkNativeType(row[0], row[1]) == row[2]);
      check(tag + "-dispatched",
          ThunkPapLayout.nativeTypeFor(Abi.THUNK, row[0], row[1]) == row[2]);
    }
    check("layout-pap-always-25", ThunkPapLayout.papNativeType() == 25);
    check("layout-pap-dispatched-empty", ThunkPapLayout.nativeTypeFor(Abi.PAP, 0, 0) == 25);
    check("layout-pap-dispatched-mixed", ThunkPapLayout.nativeTypeFor(Abi.PAP, 2, 3) == 25);
    expectThrow("layout-native-refuses-constructor", IllegalArgumentException.class,
        () -> ThunkPapLayout.nativeTypeFor(Abi.CONSTRUCTOR, 0, 1));
    expectThrow("layout-native-refuses-function", IllegalArgumentException.class,
        () -> ThunkPapLayout.nativeTypeFor(Abi.FUNCTION, 0, 1));
    expectThrow("layout-native-refuses-blackhole", IllegalArgumentException.class,
        () -> ThunkPapLayout.nativeTypeFor(Abi.BLACKHOLE, 0, 0));
    expectThrow("layout-native-refuses-indirection", IllegalArgumentException.class,
        () -> ThunkPapLayout.nativeTypeFor(Abi.INDIRECTION, 0, 0));
    expectThrow("layout-native-refuses-unknown", IllegalArgumentException.class,
        () -> ThunkPapLayout.nativeTypeFor(99, 0, 0));
    expectThrow("layout-thunk-negative-ptrs", IllegalArgumentException.class,
        () -> ThunkPapLayout.thunkNativeType(-1, 0));
    expectThrow("layout-thunk-negative-nonptrs", IllegalArgumentException.class,
        () -> ThunkPapLayout.thunkNativeType(0, -1));
    expectThrow("layout-native-pap-negative", IllegalArgumentException.class,
        () -> ThunkPapLayout.nativeTypeFor(Abi.PAP, -1, 0));
    check("layout-offsetsfor-empty",
        Arrays.equals(ThunkPapLayout.offsetsFor(0, 0), new int[0]));
    check("layout-offsetsfor-words-only",
        Arrays.equals(ThunkPapLayout.offsetsFor(0, 1), new int[] {0}));
    check("layout-offsetsfor-refs-only",
        Arrays.equals(ThunkPapLayout.offsetsFor(1, 0), new int[] {0}));
    check("layout-offsetsfor-mixed",
        Arrays.equals(ThunkPapLayout.offsetsFor(1, 1), new int[] {0, 8}));
    check("layout-offsetsfor-2-3", Arrays.equals(ThunkPapLayout.offsetsFor(2, 3),
        new int[] {0, 8, 16, 24, 32}));
    expectThrow("layout-offsetsfor-negative", IllegalArgumentException.class,
        () -> ThunkPapLayout.offsetsFor(-1, 0));
    expectThrow("layout-offsetsfor-overflow", IllegalArgumentException.class,
        () -> ThunkPapLayout.offsetsFor(Integer.MAX_VALUE, Integer.MAX_VALUE));
    check("layout-offsets-thunk",
        Arrays.equals(ThunkPapLayout.fieldOffsets(Abi.THUNK, 1, 1), new int[] {0, 8}));
    check("layout-offsets-thunk-empty",
        Arrays.equals(ThunkPapLayout.fieldOffsets(Abi.THUNK, 0, 0), new int[0]));
    expectThrow("layout-offsets-refuses-pap", IllegalArgumentException.class,
        () -> ThunkPapLayout.fieldOffsets(Abi.PAP, 0, 0));
    expectThrow("layout-offsets-refuses-function", IllegalArgumentException.class,
        () -> ThunkPapLayout.fieldOffsets(Abi.FUNCTION, 1, 0));
    check("layout-constr-tag-thunk", ThunkPapLayout.constrTag(Abi.THUNK) == -1);
    check("layout-constr-tag-pap", ThunkPapLayout.constrTag(Abi.PAP) == -1);
    expectThrow("layout-constr-tag-refuses-constructor", IllegalArgumentException.class,
        () -> ThunkPapLayout.constrTag(Abi.CONSTRUCTOR));
    check("layout-image-slot-thunk", ThunkPapLayout.imageTagSlot(Abi.THUNK) == 0);
    check("layout-image-slot-pap", ThunkPapLayout.imageTagSlot(Abi.PAP) == 0);
    expectThrow("layout-image-slot-refuses-constructor", IllegalArgumentException.class,
        () -> ThunkPapLayout.imageTagSlot(Abi.CONSTRUCTOR));
    check("layout-header-constructor", ThunkPapLayout.headerWords(Abi.CONSTRUCTOR) == 1);
    check("layout-header-thunk", ThunkPapLayout.headerWords(Abi.THUNK) == 2);
    expectThrow("layout-header-refuses-pap", IllegalArgumentException.class,
        () -> ThunkPapLayout.headerWords(Abi.PAP));
    expectThrow("layout-header-refuses-function", IllegalArgumentException.class,
        () -> ThunkPapLayout.headerWords(Abi.FUNCTION));
    check("layout-datasize-0-0", ThunkPapLayout.dataSizeBytes(0, 0) == 16);
    check("layout-datasize-0-1", ThunkPapLayout.dataSizeBytes(0, 1) == 24);
    check("layout-datasize-1-0", ThunkPapLayout.dataSizeBytes(1, 0) == 24);
    check("layout-datasize-1-1", ThunkPapLayout.dataSizeBytes(1, 1) == 32);
    check("layout-datasize-2-3", ThunkPapLayout.dataSizeBytes(2, 3) == 56);
    expectThrow("layout-datasize-negative", IllegalArgumentException.class,
        () -> ThunkPapLayout.dataSizeBytes(-1, 0));
    expectThrow("layout-datasize-overflow", IllegalArgumentException.class,
        () -> ThunkPapLayout.dataSizeBytes(Integer.MAX_VALUE, Integer.MAX_VALUE));
    check("layout-numericbase-0", ThunkPapLayout.numericBase(0) == 16);
    check("layout-numericbase-1", ThunkPapLayout.numericBase(1) == 24);
    check("layout-numericbase-2", ThunkPapLayout.numericBase(2) == 32);
    expectThrow("layout-numericbase-negative", IllegalArgumentException.class,
        () -> ThunkPapLayout.numericBase(-1));
    expectThrow("layout-numericbase-overflow", IllegalArgumentException.class,
        () -> ThunkPapLayout.numericBase(Integer.MAX_VALUE));
  }

  /**
   * Trust-table audit: every bound static Info resolves to itself, the
   * mismatch occupant wins its shared label, the unregistered label
   * reads null, and the unmarked stub resolves (mark is separate from
   * binding). Fixture wiring, not gate behavior.
   */
  private static void trustAuditLeg() {
    Info[] bound = {WF_HIT, WF_EMPTY, WF_REPEAT, WF_DRIFT, WF_DRIFTFIRST, WF_BADBUF, WF_GEO_STR,
        WF_GEO_ADDR, WF_GEO_NULL, WF_BH, WF_IND, WF_CAF_E, WF_CAF_F, WF_CAF_BIG, WF_SHP_01,
        WF_SHP_20, WF_SHP_02, WF_PLAIN, WF_UNPROVEN, WF_ELEM_T, WF_M2};
    for (Info info : bound) {
      check("audit-self-" + info.name, info.code.info(info.label) == info);
    }
    check("audit-unmarked-bound", WF_U.code.info(WF_U.label) == WF_U);
    check("audit-mismatch-designed", WF_M1.code.info(WF_M1.label) == WF_M2);
    check("audit-unregistered-designed", WF_UX.code.info(WF_UX.label) == null);
  }

  /**
   * The lazily-attached record golden for one THUNK descriptor: record
   * members, REAL struct bytes, the key relationship, and the registry
   * roundtrip. Read AFTER a lazy observation; fails if the gate never
   * attached.
   */
  private static void expectAttachedRecord(
      String name, Info info, int ptrs, int nonptrs, int type, int[] offsets) {
    Info.HeapInfo heap = info.heapInfo();
    check(name + " heap present", heap != null);
    check(name + " heap ptrs", heap.ptrCount() == ptrs);
    check(name + " heap nonptrs", heap.nonptrCount() == nonptrs);
    check(name + " heap type", heap.nativeType() == type);
    check(name + " heap tag", heap.constrTag() == ThunkPapLayout.NON_CONSTRUCTOR_TAG);
    int[] got = heap.fieldOffsets();
    check(name + " heap offsets length", got.length == offsets.length);
    for (int i = 0; i < offsets.length; i++) {
      check(name + " heap offset " + i, got[i] == offsets[i]);
    }
    check(name + " struct ptrs", u32(heap.structAddr(), 0) == ptrs);
    check(name + " struct nptrs", u32(heap.structAddr(), 4) == nonptrs);
    check(name + " struct type", u32(heap.structAddr(), 8) == type);
    check(name + " struct tag", u32(heap.structAddr(), 12) == ThunkPapLayout.IMAGE_TAG_SLOT);
    check(name + " struct token", heap.structAddr().token == 0);
    check(name + " key token", heap.keyAddr().token == 16);
    check(name + " key owner", heap.keyAddr().owner == heap.structAddr().owner);
    check(name + " key minus", heap.keyAddr().minus(heap.structAddr()) == 16);
    StackDecodeItbl.ImagePair pair = StackDecodeItbl.lookupImageByKey(heap.keyAddr());
    check(name + " roundtrip hits", pair != null);
    check(name + " roundtrip struct", pair.structAddr == heap.structAddr());
    check(name + " roundtrip tag", pair.nativeTag == type);
    check(name + " struct-token misses",
        StackDecodeItbl.lookupImageByKey(heap.structAddr()) == null);
  }

  /** First observation of a heap-less THUNK: lazy attach + publish + hit. */
  private static void thunkHitLeg() {
    check("thunk-hit-starts-heapless", WF_HIT.heapInfo() == null);
    Thunk elem = elemThunk();
    Thunk probe = new Thunk(
        WF_HIT, new long[] {INT_BITS, DBL_BITS}, new Object[] {elem, ELEM_CON});
    check("thunk-hit-starts-unevaluated", probe.stateAcquire() == Thunk.UNEVALUATED);
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      Addr outBuf = out.addr(0);
      byte[] before = snapBytes(out);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      poisonLanes(f);
      int status = WhereFromOps.whereFrom(f, probe, outBuf);
      check("thunk-hit-status-return", status == Abi.RETURN);
      check("thunk-hit-flag-1", f.w[0] == 1);
      check("thunk-hit-buffer-filled", !Arrays.equals(before, snapBytes(out)));
      check("thunk-hit-ref-lanes-clear", lanesClear(f));
      Addr key = WF_HIT.heapInfo().keyAddr();
      long expectInfo = ((NativeSegment) key.owner).baseAddress() + key.token;
      check("thunk-hit-info-echoes-key",
          outBuf.readInt64OffAt(IpeOps.OFF_INFO) == expectInfo);
      check("thunk-hit-desc-native-type",
          outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == ThunkPapLayout.thunkNativeType(2, 2));
      check("thunk-hit-label-is-descriptor",
          cellMatches(outBuf, IpeOps.OFF_LABEL, WF_HIT.name));
      check("thunk-hit-table-is-descriptor",
          cellMatches(outBuf, IpeOps.OFF_TABLE_NAME, WF_HIT.name));
      check("thunk-hit-tydesc-empty", cellMatches(outBuf, IpeOps.OFF_TY_DESC, ""));
      check("thunk-hit-unit-empty", cellMatches(outBuf, IpeOps.OFF_UNIT_ID, ""));
      check("thunk-hit-module-empty", cellMatches(outBuf, IpeOps.OFF_MODULE, ""));
      check("thunk-hit-srcfile-empty", cellMatches(outBuf, IpeOps.OFF_SRC_FILE, ""));
      check("thunk-hit-srcspan-empty", cellMatches(outBuf, IpeOps.OFF_SRC_SPAN, ""));
      check("thunk-hit-still-unevaluated", probe.stateAcquire() == Thunk.UNEVALUATED);
      check("thunk-hit-elem-never-entered", elem.stateAcquire() == Thunk.UNEVALUATED);
    }
    expectAttachedRecord("thunk-hit", WF_HIT, 2, 2, 15, new int[] {0, 8, 16, 24});
  }

  /**
   * Empty env is NOT the static discriminator: a dynamic UNEVALUATED
   * thunk with an empty env is admitted (correction 3). Zero-word, so
   * no proof needed; counts (0,0) match the plain descriptor.
   */
  private static void thunkEmptyAdmitLeg() {
    Thunk probe = new Thunk(WF_EMPTY, new long[0], new Object[0]);
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      int status = WhereFromOps.whereFrom(f, probe, outBuf);
      check("thunk-empty-admit-status-return", status == Abi.RETURN);
      check("thunk-empty-admit-flag-1", f.w[0] == 1);
      check("thunk-empty-admit-desc-15",
          outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == ThunkPapLayout.TAG_THUNK);
      check("thunk-empty-admit-still-unevaluated",
          probe.stateAcquire() == Thunk.UNEVALUATED);
    }
    expectAttachedRecord("thunk-empty", WF_EMPTY, 0, 0, 15, new int[0]);
  }

  /** Specialized native types observed through the entry descriptor. */
  private static void shapeTableLeg() {
    Info[] infos = {WF_SHP_01, WF_SHP_20, WF_SHP_02};
    long[][] words = {{9L}, {}, {1L, 2L}};
    Object[][] refs = {{}, {new MutVar("mv"), new MVar()}, {}};
    int[] types = {17, 18, 20};
    for (int i = 0; i < infos.length; i++) {
      Thunk probe = new Thunk(infos[i], words[i], refs[i]);
      try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
        Addr outBuf = out.addr(0);
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
        String tag = "shape-" + i;
        check(tag + "-hit", WhereFromOps.whereFrom(f, probe, outBuf) == Abi.RETURN
            && f.w[0] == 1);
        check(tag + "-desc",
            outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == types[i]);
      }
      int ptrs = refs[i].length;
      int nonptrs = words[i].length;
      expectAttachedRecord("shape-" + i, infos[i], ptrs, nonptrs, types[i],
          ThunkPapLayout.offsetsFor(ptrs, nonptrs));
    }
  }

  /**
   * Repeat observations resolve to the same image: same key echo, same
   * descriptor, same label bytes (entry snapshots are per-call, so raw
   * buffer bytes are NOT compared — only the stable content).
   */
  private static void thunkRepeatLeg() {
    Thunk first = new Thunk(WF_REPEAT, new long[] {1L}, new Object[] {ELEM_ARR});
    long echo0;
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      check("thunk-repeat-first-hit",
          WhereFromOps.whereFrom(f, first, outBuf) == Abi.RETURN && f.w[0] == 1);
      echo0 = outBuf.readInt64OffAt(IpeOps.OFF_INFO);
    }
    Thunk second = new Thunk(WF_REPEAT, new long[] {2L}, new Object[] {ELEM_BYTES});
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      check("thunk-repeat-second-hit",
          WhereFromOps.whereFrom(f, second, outBuf) == Abi.RETURN && f.w[0] == 1);
      check("thunk-repeat-same-echo", outBuf.readInt64OffAt(IpeOps.OFF_INFO) == echo0);
      check("thunk-repeat-same-desc",
          outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC)
              == ThunkPapLayout.thunkNativeType(1, 1));
      check("thunk-repeat-same-label",
          cellMatches(outBuf, IpeOps.OFF_LABEL, WF_REPEAT.name));
    }
  }

  /**
   * EVERY observation validates captured lengths against authoritative
   * Info counts: drift refuses with the record unmoved, and a
   * conforming re-observation hits again on the same key (drift is a
   * stateless refusal).
   */
  private static void driftLegs() {
    Thunk first = new Thunk(WF_DRIFT, new long[] {1L}, new Object[] {ELEM_CON});
    long echo0;
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      check("drift-first-hit",
          WhereFromOps.whereFrom(f, first, outBuf) == Abi.RETURN && f.w[0] == 1);
      echo0 = outBuf.readInt64OffAt(IpeOps.OFF_INFO);
    }
    expectAttachedRecord("drift", WF_DRIFT, 1, 1, 19, new int[] {0, 8});
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Thunk moreWords = new Thunk(WF_DRIFT, new long[] {1L, 2L}, new Object[] {ELEM_CON});
      Fiber f1 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("drift-more-words", f1,
          WhereFromOps.whereFrom(f1, moreWords, outBuf), "whereFrom#", "drift");
      check("drift-more-words-unevaluated",
          moreWords.stateAcquire() == Thunk.UNEVALUATED);
      Thunk fewerRefs = new Thunk(WF_DRIFT, new long[] {1L}, new Object[0]);
      Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("drift-fewer-refs", f2,
          WhereFromOps.whereFrom(f2, fewerRefs, outBuf), "whereFrom#", "drift");
      check("drift-fewer-refs-unevaluated",
          fewerRefs.stateAcquire() == Thunk.UNEVALUATED);
    }
    Info.HeapInfo heap = WF_DRIFT.heapInfo();
    check("drift-record-unmoved", heap.ptrCount() == 1 && heap.nonptrCount() == 1
        && heap.nativeType() == 19);
    Thunk readmit = new Thunk(WF_DRIFT, new long[] {3L}, new Object[] {ELEM_ARR});
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      check("drift-readmit-hit",
          WhereFromOps.whereFrom(f, readmit, outBuf) == Abi.RETURN && f.w[0] == 1);
      check("drift-readmit-same-echo",
          outBuf.readInt64OffAt(IpeOps.OFF_INFO) == echo0);
    }
  }

  /**
   * Count validation runs BEFORE first allocation: a malformed FIRST
   * value refuses with zero allocation (heap record AND canonical key
   * both stay null — first-observed does NOT win), and the first
   * VALID sight attaches + hits.
   */
  private static void malformedFirstLeg() {
    Thunk bad = new Thunk(WF_DRIFTFIRST, new long[] {1L, 2L}, new Object[] {ELEM_CON});
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("malformed-first-drift", f,
          WhereFromOps.whereFrom(f, bad, outBuf), "whereFrom#", "drift");
      check("malformed-first-unevaluated", bad.stateAcquire() == Thunk.UNEVALUATED);
    }
    check("malformed-first-no-heap", WF_DRIFTFIRST.heapInfo() == null);
    check("malformed-first-key-null",
        UnpackClosureOps.canonicalKey(WF_DRIFTFIRST) == null);
    Thunk good = new Thunk(WF_DRIFTFIRST, new long[] {4L}, new Object[] {ELEM_BYTES});
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      check("malformed-first-valid-hit",
          WhereFromOps.whereFrom(f, good, outBuf) == Abi.RETURN && f.w[0] == 1);
    }
    expectAttachedRecord("malformed-first", WF_DRIFTFIRST, 1, 1, 19, new int[] {0, 8});
  }

  /** Plain {@code new Thunk} stays dynamic: it admits (never CAF-refuses). */
  private static void plainCtorLeg() {
    Thunk probe = new Thunk(WF_PLAIN, new long[] {5L}, new Object[] {ELEM_ARR});
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      check("plain-hit",
          WhereFromOps.whereFrom(f, probe, outBuf) == Abi.RETURN && f.w[0] == 1);
      check("plain-desc-19",
          outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == 19);
    }
    expectAttachedRecord("plain", WF_PLAIN, 1, 1, 19, new int[] {0, 8});
  }

  private static void checkRefused(String tag, Fiber f, int status, String... needles) {
    check(tag + "-status-fault", status == Abi.FAULT);
    boolean named = f.faultMessage() != null && f.faultMessage().contains("REFUSED");
    for (String needle : needles) {
      named = named && f.faultMessage() != null && f.faultMessage().contains(needle);
    }
    check(tag + "-named-refused", named);
  }

  /** Hit-path buffer faults (shared hit-validation block). */
  private static void hitBadBufferLegs() {
    Thunk probe = new Thunk(WF_BADBUF, new long[] {9L}, new Object[0]);
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Fiber hitNull = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("hit-badbuf-null", hitNull,
          WhereFromOps.whereFrom(hitNull, probe, null), "out buffer");
      Fiber hitPure = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("hit-badbuf-pure", hitPure,
          WhereFromOps.whereFrom(hitPure, probe, Addr.pure(0)), "out buffer");
      NativeSegment tmp = new NativeSegment(IpeOps.ENT_BYTES);
      Addr closedOut = tmp.addr(0);
      tmp.close();
      Fiber hitClosed = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("hit-badbuf-closed", hitClosed,
          WhereFromOps.whereFrom(hitClosed, probe, closedOut), "out buffer");
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0);
    }
    try (NativeSegment narrow = new NativeSegment(8)) {
      narrow.fill(0, 8, (byte) 0x5A);
      byte[] before = snapBytes(narrow);
      Fiber hitShort = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("hit-badbuf-short", hitShort,
          WhereFromOps.whereFrom(hitShort, probe, narrow.addr(0)), "out buffer");
      check("hit-badbuf-short-untouched", Arrays.equals(before, snapBytes(narrow)));
    }
  }

  private static Info papFun(String name) {
    return Info.blockWithFormal(null, 0, Abi.FUNCTION, name, 0, 0, 2, 0, 0);
  }

  /**
   * FIRST PAP observations in this JVM: two threads race the lazy
   * shared-image + entry publish through distinct PAP descriptors.
   * Single-shot race (a join, not a stress litmus): both must hit the
   * ONE generic entry with the same key echo and no conflict.
   */
  private static void papRaceLeg() throws InterruptedException {
    Pap gamma = Pap.ofN(Pap.descriptor("pap-gamma"), papFun("gamma-fun"),
        new long[] {1L}, new Object[0], new byte[] {Abi.REP_INT}, 1);
    Pap delta = Pap.ofN(Pap.descriptor("pap-delta"), papFun("delta-fun"),
        new long[0], new Object[] {ELEM_CON}, new byte[] {Abi.REP_REF}, 1);
    CountDownLatch start = new CountDownLatch(1);
    Pap[] paps = {gamma, delta};
    final int[] status = new int[2];
    final long[] flag = new long[2];
    final long[] echo = new long[2];
    final int[] desc = new int[2];
    final Throwable[] err = new Throwable[2];
    Thread[] threads = new Thread[2];
    for (int i = 0; i < 2; i++) {
      final int at = i;
      threads[at] = new Thread(() -> {
        try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
          Addr outBuf = out.addr(0);
          Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
          start.await();
          status[at] = WhereFromOps.whereFrom(f, paps[at], outBuf);
          flag[at] = f.w[0];
          echo[at] = outBuf.readInt64OffAt(IpeOps.OFF_INFO);
          desc[at] = (int) outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC);
          if (status[at] == Abi.RETURN && !cellMatches(outBuf, IpeOps.OFF_LABEL, PAP_LABEL)) {
            throw new AssertionError("race label not generic");
          }
        } catch (Throwable t) {
          err[at] = t;
        }
      });
      threads[at].start();
    }
    start.countDown();
    threads[0].join(60_000);
    threads[1].join(60_000);
    if (err[0] != null) {
      throw new AssertionError("pap-race thread 0", err[0]);
    }
    if (err[1] != null) {
      throw new AssertionError("pap-race thread 1", err[1]);
    }
    check("pap-race-no-throw", true);
    check("pap-race-joined", !threads[0].isAlive() && !threads[1].isAlive());
    check("pap-race-status", status[0] == Abi.RETURN && status[1] == Abi.RETURN);
    check("pap-race-flags", flag[0] == 1 && flag[1] == 1);
    check("pap-race-same-echo", echo[0] == echo[1]);
    check("pap-race-desc-25", desc[0] == ThunkPapLayout.TAG_PAP
        && desc[1] == ThunkPapLayout.TAG_PAP);
    sRaceEcho = echo[0];
  }

  /**
   * PAP whereFrom via the canonical shared image (correction 2): the
   * lazy path publishes the ONE fixed generic entry. Distinct PAP
   * identities, names, and envs share one key echo and one generic
   * entry; per-PAP provenance is NOT claimed.
   */
  private static void papHitLegs() {
    Pap alpha = Pap.ofN(Pap.descriptor("pap-alpha"), papFun("alpha-fun"),
        new long[] {1L}, new Object[] {ELEM_ARR}, new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    Pap beta = Pap.ofN(Pap.descriptor("pap-beta"), papFun("beta-fun"),
        new long[] {1L, 2L}, new Object[0], new byte[] {Abi.REP_WORD, Abi.REP_WORD}, 2);
    check("pap-names-not-generic",
        !alpha.info().name.equals(PAP_LABEL) && !beta.info().name.equals(PAP_LABEL));
    Pap[] paps = {alpha, beta};
    for (int i = 0; i < paps.length; i++) {
      try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
        out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
        Addr outBuf = out.addr(0);
        byte[] before = snapBytes(out);
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
        poisonLanes(f);
        int status = WhereFromOps.whereFrom(f, paps[i], outBuf);
        String tag = "pap-hit-" + i;
        check(tag + "-status-return", status == Abi.RETURN);
        check(tag + "-flag-1", f.w[0] == 1);
        check(tag + "-buffer-filled", !Arrays.equals(before, snapBytes(out)));
        check(tag + "-ref-lanes-clear", lanesClear(f));
        check(tag + "-shared-echo",
            outBuf.readInt64OffAt(IpeOps.OFF_INFO) == sRaceEcho);
        check(tag + "-desc-25",
            outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == ThunkPapLayout.TAG_PAP);
        check(tag + "-label-generic", cellMatches(outBuf, IpeOps.OFF_LABEL, PAP_LABEL));
        check(tag + "-table-generic", cellMatches(outBuf, IpeOps.OFF_TABLE_NAME, PAP_TABLE));
        check(tag + "-tydesc-empty", cellMatches(outBuf, IpeOps.OFF_TY_DESC, ""));
        check(tag + "-unit-empty", cellMatches(outBuf, IpeOps.OFF_UNIT_ID, ""));
        check(tag + "-module-empty", cellMatches(outBuf, IpeOps.OFF_MODULE, ""));
        check(tag + "-srcfile-empty", cellMatches(outBuf, IpeOps.OFF_SRC_FILE, ""));
        check(tag + "-srcspan-empty", cellMatches(outBuf, IpeOps.OFF_SRC_SPAN, ""));
      }
    }
  }

  /**
   * Bare FUN values observe IDENTICALLY to packed PAPs (target-defined;
   * no wiring consumes the distinction; VOID-aware lane semantics
   * later; native equivalence UNCLAIMED).
   */
  private static void papBareFunLeg() {
    Pap bare = Pap.ofFunction(WF_BAREFUN);
    Pap packed = Pap.ofN(Pap.descriptor("pap-packed"), papFun("packed-fun"),
        new long[] {5L}, new Object[] {ELEM_BYTES},
        new byte[] {Abi.REP_WORD, Abi.REP_REF}, 1);
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      check("pap-barefun-hit",
          WhereFromOps.whereFrom(f, bare, outBuf) == Abi.RETURN && f.w[0] == 1);
      check("pap-barefun-shared-echo",
          outBuf.readInt64OffAt(IpeOps.OFF_INFO) == sRaceEcho);
      check("pap-barefun-desc-25",
          outBuf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == ThunkPapLayout.TAG_PAP);
      check("pap-barefun-label-generic",
          cellMatches(outBuf, IpeOps.OFF_LABEL, PAP_LABEL));
    }
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      check("pap-packed-hit",
          WhereFromOps.whereFrom(f, packed, outBuf) == Abi.RETURN && f.w[0] == 1);
      check("pap-packed-shared-echo",
          outBuf.readInt64OffAt(IpeOps.OFF_INFO) == sRaceEcho);
    }
  }

  /**
   * Slot-geometry refusals (final delta): a dirty env slot refuses the
   * WHOLE observation named with slot index + class, BEFORE attach (no
   * record lands). Non-closures are never placed in the Array#.
   */
  private static void geometryLegs() {
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Thunk str = new Thunk(WF_GEO_STR, new long[0], new Object[] {ELEM_CON, "bad-string"});
      Fiber f0 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("geo-string", f0,
          WhereFromOps.whereFrom(f0, str, outBuf), "whereFrom#", "slot 1", "String");
      check("geo-string-no-attach", WF_GEO_STR.heapInfo() == null);
      check("geo-string-unevaluated", str.stateAcquire() == Thunk.UNEVALUATED);
      Thunk addr = new Thunk(WF_GEO_ADDR, new long[0], new Object[] {Addr.pure(0)});
      Fiber f1 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("geo-addr", f1,
          WhereFromOps.whereFrom(f1, addr, outBuf), "whereFrom#", "slot 0", "Addr");
      check("geo-addr-no-attach", WF_GEO_ADDR.heapInfo() == null);
      Thunk nul = new Thunk(WF_GEO_NULL, new long[] {1L}, new Object[] {elemThunk(), null});
      Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("geo-null", f2,
          WhereFromOps.whereFrom(f2, nul, outBuf), "whereFrom#", "slot 1", "null");
      check("geo-null-no-attach", WF_GEO_NULL.heapInfo() == null);
    }
  }

  /**
   * Width-gate refusal: a nonzero-word carrier without the per-site
   * full-width proof refuses named (counts match, env clean — the
   * proof bit alone is missing).
   */
  private static void unprovenLeg() {
    Thunk probe = new Thunk(WF_UNPROVEN, new long[] {1L, 2L}, new Object[] {ELEM_CON});
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("unproven-width", f,
          WhereFromOps.whereFrom(f, probe, outBuf), "whereFrom#", "unproven");
      check("unproven-unevaluated", probe.stateAcquire() == Thunk.UNEVALUATED);
    }
    check("unproven-no-attach", WF_UNPROVEN.heapInfo() == null);
    check("unproven-key-null", UnpackClosureOps.canonicalKey(WF_UNPROVEN) == null);
  }

  /**
   * Static-origin refusals (correction 3 + CAF factory): the CAF gate
   * fires before any heap metadata is consulted (no record lands, even
   * on repeat), for empty, small, and large clean envs alike.
   */
  private static void cafLegs() {
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Thunk cafEmpty = Thunk.cafThunk(WF_CAF_E);
      Fiber f0 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("caf-empty-noheap", f0,
          WhereFromOps.whereFrom(f0, cafEmpty, outBuf), "whereFrom#", CAF_NEEDLE);
      Fiber f0b = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("caf-empty-repeat", f0b,
          WhereFromOps.whereFrom(f0b, cafEmpty, outBuf), "whereFrom#", CAF_NEEDLE);
      check("caf-empty-no-attach", WF_CAF_E.heapInfo() == null);
      check("caf-empty-still-unevaluated", cafEmpty.stateAcquire() == Thunk.UNEVALUATED);
      Thunk cafFull = Thunk.cafThunk(WF_CAF_F, new long[] {1L}, new Object[] {ELEM_CON});
      Fiber f1 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("caf-full-noheap", f1,
          WhereFromOps.whereFrom(f1, cafFull, outBuf), "whereFrom#", CAF_NEEDLE);
      check("caf-full-no-attach", WF_CAF_F.heapInfo() == null);
      check("caf-full-still-unevaluated", cafFull.stateAcquire() == Thunk.UNEVALUATED);
      Thunk cafBig = Thunk.cafThunk(WF_CAF_BIG, new long[] {1L, 2L, 3L},
          new Object[] {ELEM_ARR, ELEM_BYTES});
      Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("caf-big-noheap", f2,
          WhereFromOps.whereFrom(f2, cafBig, outBuf), "whereFrom#", CAF_NEEDLE);
      check("caf-big-no-attach", WF_CAF_BIG.heapInfo() == null);
      check("caf-big-still-unevaluated", cafBig.stateAcquire() == Thunk.UNEVALUATED);
    }
  }

  /**
   * State refusals with no-entry canaries (final delta): BLACKHOLE and
   * INDIRECTION refuse named with state, payload, and owner ALL
   * unchanged (payload/owner reads are test-observed only — the
   * primop never reads payload, never enters, never chases). The
   * INDIRECTION payloads verifiably would-hit.
   */
  private static void stateRefusalLegs() {
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber sanityFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      check("ind-payload-would-hit",
          WhereFromOps.whereFrom(sanityFiber, wouldHitCon(), outBuf) == Abi.RETURN
              && sanityFiber.w[0] == 1);
      Thunk bh = new Thunk(WF_BH, new long[] {1L}, new Object[] {ELEM_ARR});
      check("bh-claim-wins", bh.tryClaimForTest());
      check("bh-pre-canary", bh.payload() == null && bh.blackholeOwner() == null);
      Fiber bhFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("bh-wherefrom", bhFiber,
          WhereFromOps.whereFrom(bhFiber, bh, outBuf), "whereFrom#", "BLACKHOLE");
      check("bh-still-blackhole", bh.stateAcquire() == Thunk.BLACKHOLE);
      check("bh-post-canary", bh.payload() == null && bh.blackholeOwner() == null);
      Thunk ind = new Thunk(WF_IND, new long[0], new Object[] {ELEM_BYTES});
      Con payload = wouldHitCon();
      ind.publish(payload);
      check("ind-pre-canary", ind.payload() == payload && ind.blackholeOwner() == null);
      Fiber indFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("ind-wherefrom", indFiber,
          WhereFromOps.whereFrom(indFiber, ind, outBuf), "whereFrom#", "INDIRECTION");
      check("ind-still-indirection", ind.stateAcquire() == Thunk.INDIRECTION);
      check("ind-post-canary", ind.payload() == payload && ind.blackholeOwner() == null);
      Thunk holder = Thunk.linkHolder();
      Con holderPayload = wouldHitCon();
      holder.publish(holderPayload);
      Fiber holderFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("holder-postlink-indirection", holderFiber,
          WhereFromOps.whereFrom(holderFiber, holder, outBuf), "whereFrom#", "INDIRECTION");
      check("holder-post-canary", holder.payload() == holderPayload
          && holder.stateAcquire() == Thunk.INDIRECTION);
    }
  }

  /**
   * Trust-gate refusals: self-lookup mismatch, unregistered label, and
   * unmarked Code each refuse named with ZERO allocation (heap record
   * AND canonical key both stay null).
   */
  private static void trustRefusalLegs() {
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Thunk m1 = new Thunk(WF_M1, new long[] {7L}, new Object[] {ELEM_CON});
      Fiber f0 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("trust-mismatch", f0,
          WhereFromOps.whereFrom(f0, m1, outBuf), "whereFrom#", "mismatch");
      check("trust-mismatch-no-heap", WF_M1.heapInfo() == null);
      check("trust-mismatch-key-null", UnpackClosureOps.canonicalKey(WF_M1) == null);
      check("trust-mismatch-unevaluated", m1.stateAcquire() == Thunk.UNEVALUATED);
      Thunk ux = new Thunk(WF_UX, new long[] {7L}, new Object[] {ELEM_CON});
      Fiber f1 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("trust-unregistered", f1,
          WhereFromOps.whereFrom(f1, ux, outBuf), "whereFrom#", "unregistered");
      check("trust-unregistered-no-heap", WF_UX.heapInfo() == null);
      check("trust-unregistered-key-null", UnpackClosureOps.canonicalKey(WF_UX) == null);
      Thunk u = new Thunk(WF_U, new long[] {7L}, new Object[] {ELEM_CON});
      Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("trust-unmarked", f2,
          WhereFromOps.whereFrom(f2, u, outBuf), "whereFrom#", "unmarked");
      check("trust-unmarked-no-heap", WF_U.heapInfo() == null);
      check("trust-unmarked-key-null", UnpackClosureOps.canonicalKey(WF_U) == null);
    }
  }

  /** Preserved constructor-path refusals (GREEN on the unwired tree). */
  private static void preservedRefusalLegs() {
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber jdkFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("refuse-jdk-value", jdkFiber,
          WhereFromOps.whereFrom(jdkFiber, "not-a-closure", outBuf),
          "non-constructor value");
      Fiber nullFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      checkRefused("refuse-null-closure", nullFiber,
          WhereFromOps.whereFrom(nullFiber, null, outBuf), "non-constructor value");
      Fiber kindFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      Con wrongKind =
          new Con.C0(Info.block(null, 0, Abi.FUNCTION, "not-a-con", 0, 0, 0, 0));
      checkRefused("refuse-non-constructor-kind", kindFiber,
          WhereFromOps.whereFrom(kindFiber, wrongKind, outBuf), "CONSTRUCTOR");
      Fiber noHeapFiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      Con noHeap = Con.make(
          Info.constructor("Probe", 1, new byte[] {Abi.REP_INT}), new long[] {7L}, new Object[0]);
      checkRefused("refuse-no-heapinfo", noHeapFiber,
          WhereFromOps.whereFrom(noHeapFiber, noHeap, outBuf), "heap info");
    }
    try {
      WhereFromOps.whereFrom(null, new Object(), Addr.pure(0));
      check("null-fiber-throws", false);
    } catch (NullPointerException expected) {
      check("null-fiber-throws", true);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: WhereFromThunkPapCheck");
    }
    layoutLegs();
    trustAuditLeg();
    attachConProbe();
    thunkHitLeg();
    thunkEmptyAdmitLeg();
    shapeTableLeg();
    thunkRepeatLeg();
    driftLegs();
    malformedFirstLeg();
    plainCtorLeg();
    hitBadBufferLegs();
    papRaceLeg();
    papHitLegs();
    papBareFunLeg();
    geometryLegs();
    unprovenLeg();
    cafLegs();
    stateRefusalLegs();
    trustRefusalLegs();
    preservedRefusalLegs();
    System.out.println("WhereFromThunkPapCheck: " + checks + " checks passed");
  }
}

