// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * Focused {@code unpackClosure#} checks for the no-force THUNK/PAP carrier
 * seam (Goal 0024 adopted contract plus all verified corrections through
 * the FINAL data-layout/trust-gate delta). Mirrors {@link
 * UnpackClosureCheck} structure: lazy-attach THUNK positives (gapped data
 * image with non-address zero slots, exact words at the numeric base,
 * ptrs identity incl. a never-entered thunk element, two-word header,
 * attached record + struct + roundtrip pins, total-extent identity, a
 * run-wide ordinal contiguity chain, fresh frozen results), shape-table,
 * repeat-no-growth, drift, malformed-first-value, snapshot ownership,
 * the PAP named refusal, slot-geometry, unproven-width, state/CAF/trust
 * refusals, preserved constructor-path refusals, frozenness, and
 * null-fiber NPE.
 *
 * <p>Failing-first map (legs run in order; the run stops at the first
 * RED — every RED below is INTENDED until the integrator's wiring
 * batch lands; no assertion is weakened to pass on the unwired tree):
 *
 * <ul>
 *   <li>{@code p-*}, {@code s1-*}, {@code r1-*}, {@code empty-*}, {@code
 *       p-clone-*}: RUNTIME-RED until lazy attach admits conforming
 *       (UNEVALUATED, non-caf) THUNK (first ordinal starts at 1).
 *   <li>{@code plain-*}: RUNTIME-RED plain-ctor admit (proves {@code new
 *       Thunk} stays dynamic).
 *   <li>{@code shp20-*}, {@code shp02-*}: RUNTIME-RED shape-table legs
 *       (18/20) continuing the ordinal chain.
 *   <li>{@code rep-*}: RUNTIME-RED repeat-no-growth (same struct +
 *       ordinal across repeats; next Info continues the chain).
 *   <li>{@code drift-*}: RUNTIME-RED until every observation validates
 *       captured lengths against authoritative Info counts (drift
 *       refuses, record unmoved, re-admit shares struct + ordinal).
 *   <li>{@code malformed-first-*}: RUNTIME-RED until count validation
 *       runs BEFORE first allocation (first-sight drift refuses with
 *       zero allocation; first valid sight attaches + chains).
 *   <li>{@code own-*}: RUNTIME-RED snapshot ownership (mutating result
 *       arrays affects neither thunk env nor vice versa).
 *   <li>{@code pap-unpack}, {@code pap-unpack-empty}, {@code
 *       pap-unpack-barefun}: RUNTIME-RED until the PAP named refusal
 *       ({@code fun} is a descriptor, not a closure) lands (bare FUN
 *       refuses identically and target-defined).
 *   <li>{@code geo-*}: RUNTIME-RED until dirty env slots refuse the
 *       whole observation named with slot index + class (before
 *       attach: no record lands; never in the Array#).
 *   <li>{@code unproven-*}: RUNTIME-RED until nonzero-word carriers
 *       without the per-site full-width proof refuse named.
 *   <li>{@code caf-*}: COMPILE-RED until {@code Thunk.cafThunk} exists,
 *       then RUNTIME-RED until the CAF gate (before any heap metadata)
 *       lands.
 *   <li>{@code bh-*}, {@code ind-*}: RUNTIME-RED until the named state
 *       gates land (no-entry canaries: state, payload, owner all
 *       unchanged; payloads verifiably would-unpack, so REFUSED proves
 *       no chase and no enter).
 *   <li>{@code trust-mismatch}, {@code trust-unregistered}, {@code
 *       trust-unmarked}: RUNTIME-RED until the trust gate lands
 *       (canonical self-lookup + Linker-marked Code, else named
 *       refusal with zero allocation).
 *   <li>{@code legacy-*}, {@code null}, {@code plain-object}, {@code
 *       string}, {@code non-constructor-con}, {@code noheap-con},
 *       {@code null-fiber}: GREEN, preserved constructor-path behavior
 *       (the constructor path is unchanged: no lazy attach, no trust
 *       checks, gap refuses; the rest of the constructor battery stays
 *       pinned by {@link UnpackClosureCheck}).
 *   <li>{@code frozen-*}, {@code tail-*}: RUNTIME-RED until the THUNK
 *       admit path lands (tail closes the ordinal chain as the run's
 *       last observation).
 * </ul>
 *
 * <p>The ordinal chain pins no-growth run-wide: every NEW Info's first
 * ordinal is exactly previous + 1 (starting at 1), so any repeat,
 * refusal, drift, or race that leaked a map entry breaks the chain.
 * Unpublished link holders pin NOTHING here (pre-link behavior is
 * unspecified; post-link they refuse by the state rule). Narrow
 * captures are OWED future work (no legs; full-width proof or zero
 * words only).
 *
 * <p>WIRING REQUIREMENTS (integrator-owned, this file designs against
 * them): (1) FROZEN {@code public static Thunk.cafThunk(Info)} and
 * {@code cafThunk(Info,long[],Object[])} (CAF factory; plain {@code new
 * Thunk} stays dynamic); (2) FROZEN {@code Info.thunkBlock(Code,int,
 * String,int wordArgs,int refArgs,int wordSlots,int refSlots,boolean
 * captureWordsFullWidth)} (proven test Infos; compiler counts
 * authoritative); (3) FROZEN package-private {@code Code.markTrusted()}
 * called by the Linker post-construction (assumed instance method);
 * (4) lazy per-Info THUNK attach under lock on first observation; (5)
 * gate widening: THUNK observations require (a) snapshot lengths equal
 * Info counts, (b) canonical self-lookup {@code
 * info.code.info(info.label) == info}, (c) Linker-marked trusted Code,
 * plus (UNEVALUATED, non-caf), clean envs, and the width gate — else
 * named refusal with ZERO allocation; admission materializes the
 * gapped data image ({@code [ordinal, 0-reserved, ptrs x 8 zero bytes,
 * ...words]}, total {@code 8*(2+ptrs+nptrs)}, numeric base {@code
 * 16+8*ptrs}) plus ptrs copied as-is via {@code HsArray(n)} + {@code
 * write} + {@code unsafeFreeze}, never forced. Constructor
 * observations keep their unchanged path (no trust checks).
 *
 * <p>Check discipline: STATIC canonical THUNK {@link Info}s only (no
 * per-value Info allocation — models {@code Code.info(label)}
 * canonical descriptors): (0,0)-shaped Infos via {@link Info#thunk},
 * all others via {@link Info#thunkBlock} with exact counts and the
 * width-rule proof bit (wordSlots/refSlots mirror the capture counts —
 * gate-irrelevant for these primops, flagged for confirmation). The
 * check NEVER attaches THUNK metadata (all attach is gate-side and
 * asserted post-observation). Every fixture violates AT MOST ONE gate
 * (fully conforming otherwise), so every leg is gate-order-robust;
 * only specified orders are pinned (validation before allocation;
 * CAF/geometry before metadata).
 *
 * <p>No-force discipline: table-backed {@link Code} stubs throw from
 * {@code run} (never entered) and serve canonical {@link #info} for
 * self-lookup (the trust gate legitimately calls it). The primop never
 * reads {@code payload()}; the TEST reads payload/owner ONLY as
 * no-entry canaries around BH/IND refusals.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.UnpackThunkPapCheck}. Prints one deterministic summary line.
 */
public final class UnpackThunkPapCheck {
  private UnpackThunkPapCheck() {}

  private static int checks;
  private static final long SENTINEL_W = 0x123456789abcdef0L;

  /** Negative Int# bits (high bit set). */
  private static final long INT_BITS = 0xEDCBA9876543210FL;
  private static final long WORD_BITS = 0x0123456789ABCDEFL;
  /** Quiet NaN with a nonzero payload bit: exactness must preserve it. */
  private static final long DBL_BITS = 0x7FF8000000000001L;

  /** Exact CAF diagnostic (correction 3): asserted verbatim, never weakened. */
  private static final String CAF_NEEDLE = "CAF/static thunk: THUNK_STATIC semantics outstanding";

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("UnpackThunkPapCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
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
      throw new AssertionError("UnpackThunkPapCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      return table[label];
    }
  }

  // Canonical labels on TRUSTED (single source: construction + bind).
  private static final int L_P = 0;
  private static final int L_S1 = 1;
  private static final int L_R1 = 2;
  private static final int L_E = 3;
  private static final int L_P2 = 4;
  private static final int L_SHP20 = 5;
  private static final int L_SHP02 = 6;
  private static final int L_REPA = 7;
  private static final int L_REPB = 8;
  private static final int L_DRIFT = 9;
  private static final int L_DRIFTFIRST = 10;
  private static final int L_OWN = 11;
  private static final int L_FROZEN = 12;
  private static final int L_TAIL = 13;
  private static final int L_GEO_STR = 14;
  private static final int L_GEO_ADDR = 15;
  private static final int L_GEO_DESC = 16;
  private static final int L_GEO_NULL = 17;
  private static final int L_BH = 18;
  private static final int L_IND = 19;
  private static final int L_CAF_E = 20;
  private static final int L_CAF_F = 21;
  private static final int L_CAF_BIG = 22;
  private static final int L_PLAIN = 23;
  private static final int L_UNPROVEN = 24;
  private static final int L_ELEM_T = 25;
  private static final int L_M = 60;
  private static final int L_UX = 63;
  private static final int L_U = 0;

  private static final CanonicalCode TRUSTED = new CanonicalCode(64);
  private static final CanonicalCode UNMARKED = new CanonicalCode(64);

  // Static canonical THUNK Infos, one per (leg-group, shape), with exact
  // compiler counts and the width-rule proof bit. All start heap-less;
  // the gate lazily attaches on first valid observation.
  private static final Info UT_P = Info.thunkBlock(TRUSTED, L_P, "UT.P", 3, 2, 3, 2, true);
  private static final Info UT_S1 = Info.thunkBlock(TRUSTED, L_S1, "UT.S1", 1, 0, 1, 0, true);
  private static final Info UT_R1 = Info.thunkBlock(TRUSTED, L_R1, "UT.R1", 0, 1, 0, 1, false);
  private static final Info UT_E = Info.thunk(TRUSTED, L_E, "UT.Empty");
  private static final Info UT_P2 = Info.thunkBlock(TRUSTED, L_P2, "UT.P", 3, 2, 3, 2, true);
  private static final Info UT_SHP_20 =
      Info.thunkBlock(TRUSTED, L_SHP20, "UT.Shp20", 0, 2, 0, 2, false);
  private static final Info UT_SHP_02 =
      Info.thunkBlock(TRUSTED, L_SHP02, "UT.Shp02", 2, 0, 2, 0, true);
  private static final Info UT_REP_A =
      Info.thunkBlock(TRUSTED, L_REPA, "UT.RepA", 1, 1, 1, 1, true);
  private static final Info UT_REP_B =
      Info.thunkBlock(TRUSTED, L_REPB, "UT.RepB", 1, 1, 1, 1, true);
  private static final Info UT_DRIFT =
      Info.thunkBlock(TRUSTED, L_DRIFT, "UT.Drift", 1, 1, 1, 1, true);
  private static final Info UT_DRIFTFIRST =
      Info.thunkBlock(TRUSTED, L_DRIFTFIRST, "UT.DriftFirst", 1, 1, 1, 1, true);
  private static final Info UT_OWN = Info.thunkBlock(TRUSTED, L_OWN, "UT.Own", 2, 2, 2, 2, true);
  private static final Info UT_FROZEN =
      Info.thunkBlock(TRUSTED, L_FROZEN, "UT.Frozen", 3, 1, 3, 1, true);
  private static final Info UT_TAIL = Info.thunkBlock(TRUSTED, L_TAIL, "UT.Tail", 1, 0, 1, 0, true);
  private static final Info UT_GEO_STR =
      Info.thunkBlock(TRUSTED, L_GEO_STR, "UT.GeoStr", 0, 2, 0, 2, false);
  private static final Info UT_GEO_ADDR =
      Info.thunkBlock(TRUSTED, L_GEO_ADDR, "UT.GeoAddr", 0, 1, 0, 1, false);
  private static final Info UT_GEO_DESC =
      Info.thunkBlock(TRUSTED, L_GEO_DESC, "UT.GeoDesc", 0, 1, 0, 1, false);
  private static final Info UT_GEO_NULL =
      Info.thunkBlock(TRUSTED, L_GEO_NULL, "UT.GeoNull", 1, 2, 1, 2, true);
  private static final Info UT_BH = Info.thunkBlock(TRUSTED, L_BH, "UT.Bh", 1, 1, 1, 1, true);
  private static final Info UT_IND = Info.thunkBlock(TRUSTED, L_IND, "UT.Ind", 0, 1, 0, 1, false);
  private static final Info UT_CAF_E = Info.thunk(TRUSTED, L_CAF_E, "UT.CafE");
  private static final Info UT_CAF_F =
      Info.thunkBlock(TRUSTED, L_CAF_F, "UT.CafF", 1, 1, 1, 1, true);
  private static final Info UT_CAF_BIG =
      Info.thunkBlock(TRUSTED, L_CAF_BIG, "UT.CafBig", 3, 2, 3, 2, true);
  private static final Info UT_PLAIN =
      Info.thunkBlock(TRUSTED, L_PLAIN, "UT.Plain", 1, 1, 1, 1, true);
  private static final Info UT_UNPROVEN =
      Info.thunkBlock(TRUSTED, L_UNPROVEN, "UT.Unproven", 1, 0, 1, 0, false);
  private static final Info UT_ELEM_T = Info.thunk(TRUSTED, L_ELEM_T, "UT.ElemThunk");
  private static final Info UT_M1 = Info.thunkBlock(TRUSTED, L_M, "UT.M1", 1, 1, 1, 1, true);
  private static final Info UT_M2 = Info.thunkBlock(TRUSTED, L_M, "UT.M2", 1, 1, 1, 1, true);
  private static final Info UT_UX = Info.thunkBlock(TRUSTED, L_UX, "UT.Ux", 1, 1, 1, 1, true);
  private static final Info UT_U = Info.thunkBlock(UNMARKED, L_U, "UT.U", 1, 1, 1, 1, true);
  // Element descriptors (elements are classified + copied, never observed).
  private static final Info UT_ELEM_C = Info.constructor("UT.ElemC", 1, new byte[] {Abi.REP_INT});
  private static final Info UT_ELEM_FUN =
      Info.blockWithFormal(null, 0, Abi.FUNCTION, "ut-elem-fun", 0, 0, 1, 0, 0);
  private static final Info UT_BAREFUN =
      Info.blockWithFormal(null, 0, Abi.FUNCTION, "ut-bare-fun", 0, 0, 1, 0, 0);
  // Constructor probe (check-attached via the REAL seam: no lazy attach,
  // no trust checks on the constructor path).
  private static final Info UCON_PROBE = Info.constructor(
      "UT.Probe", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});

  private static final Con ELEM_CON = Con.make(UT_ELEM_C, new long[] {7L}, new Object[0]);
  private static final Pap ELEM_PAP = Pap.ofFunction(UT_ELEM_FUN);
  private static final HsArray ELEM_ARR = new HsArray(0);
  private static final ByteArray ELEM_BYTES = new ByteArray(8);

  static {
    TRUSTED.bind(L_P, UT_P);
    TRUSTED.bind(L_S1, UT_S1);
    TRUSTED.bind(L_R1, UT_R1);
    TRUSTED.bind(L_E, UT_E);
    TRUSTED.bind(L_P2, UT_P2);
    TRUSTED.bind(L_SHP20, UT_SHP_20);
    TRUSTED.bind(L_SHP02, UT_SHP_02);
    TRUSTED.bind(L_REPA, UT_REP_A);
    TRUSTED.bind(L_REPB, UT_REP_B);
    TRUSTED.bind(L_DRIFT, UT_DRIFT);
    TRUSTED.bind(L_DRIFTFIRST, UT_DRIFTFIRST);
    TRUSTED.bind(L_OWN, UT_OWN);
    TRUSTED.bind(L_FROZEN, UT_FROZEN);
    TRUSTED.bind(L_TAIL, UT_TAIL);
    TRUSTED.bind(L_GEO_STR, UT_GEO_STR);
    TRUSTED.bind(L_GEO_ADDR, UT_GEO_ADDR);
    TRUSTED.bind(L_GEO_DESC, UT_GEO_DESC);
    TRUSTED.bind(L_GEO_NULL, UT_GEO_NULL);
    TRUSTED.bind(L_BH, UT_BH);
    TRUSTED.bind(L_IND, UT_IND);
    TRUSTED.bind(L_CAF_E, UT_CAF_E);
    TRUSTED.bind(L_CAF_F, UT_CAF_F);
    TRUSTED.bind(L_CAF_BIG, UT_CAF_BIG);
    TRUSTED.bind(L_PLAIN, UT_PLAIN);
    TRUSTED.bind(L_UNPROVEN, UT_UNPROVEN);
    TRUSTED.bind(L_ELEM_T, UT_ELEM_T);
    TRUSTED.bind(L_M, UT_M2);
    UNMARKED.bind(L_U, UT_U);
    TRUSTED.markTrusted();
    // UNMARKED is deliberately never marked; L_UX is deliberately never bound.
  }

  // Run-wide ordinal chain links (first-observation order, starting at 1).
  private static long sOrdP;
  private static long sOrdS1;
  private static long sOrdR1;
  private static long sOrdE;
  private static long sOrdP2;
  private static long sOrdPlain;
  private static long sOrdShp20;
  private static long sOrdShp02;
  private static long sOrdRepA;
  private static long sOrdRepB;
  private static long sOrdDrift;
  private static long sOrdDriftFirst;
  private static long sOrdOwn;
  private static long sOrdSanity;
  private static long sOrdFrozen;
  private static long sOrdTail;

  private static Thunk elemThunk() {
    return new Thunk(UT_ELEM_T, new long[0], new Object[0]);
  }

  private static long u32(Addr structAddr, long offset) {
    return structAddr.readInt32OffAt(offset) & 0xFFFF_FFFFL;
  }

  /** One admitted unpack result, unpacked for assertions. */
  private static final class Unpacked {
    final Addr structAddr;
    final long ordinal;
    final ByteArray bytes;
    final HsArray array;

    Unpacked(Addr structAddr, long ordinal, ByteArray bytes, HsArray array) {
      this.structAddr = structAddr;
      this.ordinal = ordinal;
      this.bytes = bytes;
      this.array = array;
    }
  }

  /**
   * Attaches the heap record to the constructor probe EXACTLY as the
   * {@link Linker} does (body after {@code UnpackClosureCheck.linkExact};
   * that file is read-only).
   */
  private static void attachConProbe() {
    int ptrs = 0;
    int fields = UCON_PROBE.fieldCount();
    for (int i = 0; i < fields; i++) {
      if (UCON_PROBE.fieldIsClosure(i)) {
        ptrs++;
      }
    }
    int payloadWords =
        HeapClosureOps.constructorSizeWords(UCON_PROBE) - HeapClosureOps.HEADER_WORDS;
    int nonptrWords = payloadWords - ptrs;
    int[] offsets = HeapClosureOps.fieldOffsets(UCON_PROBE);
    int nativeType = Info.constrNativeType(ptrs, nonptrWords);
    int zeroTag = UCON_PROBE.tag - 1;
    StackDecodeItbl.ImagePair image;
    try {
      image = StackDecodeItbl.imageForConstructor(
          UCON_PROBE, ptrs, nonptrWords, zeroTag, nativeType);
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError("UnpackThunkPapCheck: con image refused: " + e.getMessage());
    }
    UCON_PROBE.attachHeapInfo(new Info.HeapInfo(
        image.structAddr, image.keyAddr, nativeType, zeroTag, ptrs, nonptrWords, offsets));
    check("con-probe-attached", UCON_PROBE.heapInfo() != null);
  }

  /** A Con carrying would-unpack wiring, so a chasing gate WOULD return. */
  private static Con wouldUnpackCon() {
    return Con.make(UCON_PROBE, new long[] {42L}, new Object[0]);
  }

  /**
   * Trust-table audit: every bound static Info resolves to itself, the
   * mismatch occupant wins its shared label, the unregistered label
   * reads null, and the unmarked stub resolves (mark is separate from
   * binding). Fixture wiring, not gate behavior.
   */
  private static void trustAuditLeg() {
    Info[] bound = {UT_P, UT_S1, UT_R1, UT_E, UT_P2, UT_SHP_20, UT_SHP_02, UT_REP_A, UT_REP_B,
        UT_DRIFT, UT_DRIFTFIRST, UT_OWN, UT_FROZEN, UT_TAIL, UT_GEO_STR, UT_GEO_ADDR, UT_GEO_DESC,
        UT_GEO_NULL, UT_BH, UT_IND, UT_CAF_E, UT_CAF_F, UT_CAF_BIG, UT_PLAIN, UT_UNPROVEN,
        UT_ELEM_T, UT_M2};
    for (Info info : bound) {
      check("audit-self-" + info.name, info.code.info(info.label) == info);
    }
    check("audit-unmarked-bound", UT_U.code.info(UT_U.label) == UT_U);
    check("audit-mismatch-designed", UT_M1.code.info(UT_M1.label) == UT_M2);
    check("audit-unregistered-designed", UT_UX.code.info(UT_UX.label) == null);
  }

  /** Pins one ordinal-chain link: this first observation continues the run. */
  private static long noteChain(String name, long ordinal, long prev) {
    check(name + " chain", ordinal == prev + 1);
    return ordinal;
  }

  /**
   * Full admission assertions for one THUNK unpack: the pinned triple,
   * the lazily-attached record (counts, exact offsets, tag, type),
   * REAL struct bytes, key relationship, registry roundtrip, total
   * extent identity ({@code 2 + ptrs + nptrs} words), gapped data image
   * (two-word header, non-address zero slots, words at the numeric
   * base), ptrs identity, frozenness, cleared stale refs, untouched
   * word bank and explicit stack, and no-enter.
   */
  private static Unpacked expectThunkUnpack(
      String name, Thunk thunk, int ptrs, int nonptrs, int type, long[] words, Object[] refs) {
    Fiber f = fiber();
    f.w[0] = SENTINEL_W;
    Object sentinel = new Object();
    f.r[3] = sentinel;
    int status = UnpackClosureOps.unpack(f, thunk);
    check(name + " status", status == Abi.RETURN);
    check(name + " r0 is Addr", f.r[0] instanceof Addr);
    check(name + " r1 is ByteArray", f.r[1] instanceof ByteArray);
    check(name + " r2 is HsArray", f.r[2] instanceof HsArray);
    Addr structAddr = (Addr) f.r[0];
    ByteArray bytes = (ByteArray) f.r[1];
    HsArray array = (HsArray) f.r[2];
    Info.HeapInfo heap = thunk.info.heapInfo();
    check(name + " heap present", heap != null);
    check(name + " heap ptrs", heap.ptrCount() == ptrs);
    check(name + " heap nonptrs", heap.nonptrCount() == nonptrs);
    check(name + " heap type", heap.nativeType() == type);
    check(name + " heap tag", heap.constrTag() == ThunkPapLayout.NON_CONSTRUCTOR_TAG);
    int[] wantOffsets = ThunkPapLayout.offsetsFor(ptrs, nonptrs);
    int[] gotOffsets = heap.fieldOffsets();
    check(name + " heap offsets length", gotOffsets.length == wantOffsets.length);
    for (int i = 0; i < wantOffsets.length; i++) {
      check(name + " heap offset " + i, gotOffsets[i] == wantOffsets[i]);
    }
    check(name + " struct native", structAddr.profile() == Addr.Profile.NATIVE);
    check(name + " struct token", structAddr.token == 0);
    check(name + " struct is heap struct", structAddr == heap.structAddr());
    check(name + " struct ptrs", u32(structAddr, 0) == ptrs);
    check(name + " struct nptrs", u32(structAddr, 4) == nonptrs);
    check(name + " struct type", u32(structAddr, 8) == type);
    check(name + " struct tag", u32(structAddr, 12) == ThunkPapLayout.IMAGE_TAG_SLOT);
    check(name + " struct owner open",
        structAddr.owner instanceof NativeSegment seg && !seg.isClosed()
            && seg.byteSize() == 16);
    check(name + " key token", heap.keyAddr().token == 16);
    check(name + " key owner", heap.keyAddr().owner == heap.structAddr().owner);
    check(name + " key minus", heap.keyAddr().minus(heap.structAddr()) == 16);
    StackDecodeItbl.ImagePair pair = StackDecodeItbl.lookupImageByKey(heap.keyAddr());
    check(name + " roundtrip hits", pair != null);
    check(name + " roundtrip struct", pair.structAddr == heap.structAddr());
    check(name + " roundtrip tag", pair.nativeTag == type);
    check(name + " struct-token misses",
        StackDecodeItbl.lookupImageByKey(heap.structAddr()) == null);
    check(name + " bytes length",
        bytes.length() == ThunkPapLayout.dataSizeBytes(ptrs, nonptrs));
    check(name + " bytes frozen", bytes.isFrozen());
    long ordinal = bytes.readInt64(0);
    check(name + " header ordinal nonzero", ordinal != 0);
    check(name + " header reserved zero",
        bytes.readInt64(8) == ThunkPapLayout.THUNK_HEADER_RESERVED);
    for (int k = 0; k < ptrs; k++) {
      check(name + " ptr slot " + k + " zero (non-address)", bytes.readInt64(16 + 8 * k) == 0);
    }
    int base = ThunkPapLayout.numericBase(ptrs);
    for (int i = 0; i < words.length; i++) {
      check(name + " word " + i, bytes.readInt64(base + 8 * i) == words[i]);
    }
    check(name + " array length", array.length() == refs.length);
    check(name + " array frozen", array.isFrozen());
    for (int i = 0; i < refs.length; i++) {
      check(name + " ref identity " + i, array.read(i) == refs[i]);
    }
    check(name + " total identity",
        2 + heap.ptrCount() + heap.nonptrCount() == bytes.length() / 8
            && array.length() == heap.ptrCount());
    check(name + " clears stale refs", f.r[3] == null && f.r[63] == null);
    check(name + " word bank untouched", f.w[0] == SENTINEL_W);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    check(name + " still unevaluated", thunk.stateAcquire() == Thunk.UNEVALUATED);
    return new Unpacked(structAddr, ordinal, bytes, array);
  }

  private static void expectRefused(String name, Object value, String... needles) {
    Fiber f = fiber();
    f.w[0] = SENTINEL_W;
    Object sentinel = new Object();
    f.r[0] = sentinel;
    int status = UnpackClosureOps.unpack(f, value);
    check(name + " status", status == Abi.FAULT);
    boolean named = f.faultMessage() != null && f.faultMessage().contains("REFUSED")
        && f.faultMessage().contains("unpackClosure#");
    for (String needle : needles) {
      named = named && f.faultMessage() != null && f.faultMessage().contains(needle);
    }
    check(name + " needle", named);
    check(name + " banks preserved", f.w[0] == SENTINEL_W && f.r[0] == sentinel);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  private static void positives() {
    // Mixed shape: negative Int#, exact Word#, NaN payload, one live
    // never-entered thunk ref plus one Con ref. Type 15 baseline.
    // The run's FIRST unpack: the ordinal chain starts at 1.
    check("p starts heapless", UT_P.heapInfo() == null);
    long[] pWords = new long[] {INT_BITS, WORD_BITS, DBL_BITS};
    Thunk neverRef = elemThunk();
    Object[] pRefs = new Object[] {neverRef, ELEM_CON};
    check("p ref starts unevaluated", neverRef.stateAcquire() == Thunk.UNEVALUATED);
    Thunk pThunk = new Thunk(UT_P, pWords, pRefs);
    Unpacked first = expectThunkUnpack("p", pThunk, 2, 3, 15, pWords, pRefs);
    check("p ordinal starts at 1", first.ordinal == 1);
    sOrdP = first.ordinal;
    check("p gapped length", first.bytes.length() == 56);
    check("p words at numeric base", first.bytes.readInt64(32) == INT_BITS);
    check("p ref element never entered", neverRef.stateAcquire() == Thunk.UNEVALUATED);
    // Second unpack: canonical struct identity, stable ordinal, fresh
    // frozen bytes and array, byte-stable first result (no buffer reuse).
    Unpacked second = expectThunkUnpack("p-again", pThunk, 2, 3, 15, pWords, pRefs);
    check("p canonical struct", second.structAddr == first.structAddr);
    check("p stable ordinal", second.ordinal == first.ordinal);
    check("p fresh bytes", second.bytes != first.bytes);
    check("p fresh array", second.array != first.array);
    check("p first bytes stable", first.bytes.readInt64(32) == INT_BITS
        && first.bytes.readInt64(40) == WORD_BITS
        && first.bytes.readInt64(48) == DBL_BITS);
    // A second value over the SAME Info shares struct + ordinal
    // (canonicalization is by Info identity; values don't matter).
    long[] sibWords = new long[] {1L, 2L, 3L};
    Object[] sibRefs = new Object[] {ELEM_ARR, ELEM_BYTES};
    Thunk pSibling = new Thunk(UT_P, sibWords, sibRefs);
    Unpacked sib = expectThunkUnpack("p-sibling", pSibling, 2, 3, 15, sibWords, sibRefs);
    check("p sibling canonical struct", sib.structAddr == first.structAddr);
    check("p sibling stable ordinal", sib.ordinal == first.ordinal);
    // Words-only shape: THUNK_0_1.
    long[] s1Words = new long[] {INT_BITS};
    Unpacked s1u = expectThunkUnpack(
        "s1", new Thunk(UT_S1, s1Words, new Object[0]), 0, 1, 17, s1Words, new Object[0]);
    sOrdS1 = noteChain("s1", s1u.ordinal, sOrdP);
    check("s1 distinct struct", s1u.structAddr != first.structAddr);
    check("s1 distinct ordinal", s1u.ordinal != first.ordinal);
    // Refs-only shape: THUNK_1_0 (header + one zero slot, no words).
    Object[] r1Refs = new Object[] {ELEM_PAP};
    Unpacked r1u = expectThunkUnpack(
        "r1", new Thunk(UT_R1, new long[0], r1Refs), 1, 0, 16, new long[0], r1Refs);
    sOrdR1 = noteChain("r1", r1u.ordinal, sOrdS1);
    check("r1 header-plus-slot bytes", r1u.bytes.length() == 24);
    check("r1 distinct struct",
        r1u.structAddr != first.structAddr && r1u.structAddr != s1u.structAddr);
    check("r1 distinct ordinal",
        r1u.ordinal != first.ordinal && r1u.ordinal != s1u.ordinal);
    // Empty env is NOT the static discriminator: a dynamic
    // UNEVALUATED thunk with an empty env unpacks (correction 3).
    Unpacked eu = expectThunkUnpack(
        "empty", new Thunk(UT_E, new long[0], new Object[0]), 0, 0, 15,
        new long[0], new Object[0]);
    sOrdE = noteChain("empty", eu.ordinal, sOrdR1);
    check("empty header-only bytes", eu.bytes.length() == 16);
    check("empty array empty", eu.array.length() == 0);
    // Same name and shape, distinct Info identity: distinct image +
    // ordinal (canonicalization is by identity, never by content).
    Unpacked p2u =
        expectThunkUnpack("p-clone", new Thunk(UT_P2, pWords, pRefs), 2, 3, 15, pWords, pRefs);
    sOrdP2 = noteChain("p-clone", p2u.ordinal, sOrdE);
    check("p-clone distinct struct", p2u.structAddr != first.structAddr);
    check("p-clone distinct ordinal", p2u.ordinal != first.ordinal);
  }

  /** Plain {@code new Thunk} stays dynamic: it admits (never CAF-refuses). */
  private static void plainCtorLeg() {
    long[] plainWords = new long[] {5L};
    Object[] plainRefs = new Object[] {ELEM_ARR};
    Unpacked u = expectThunkUnpack("plain",
        new Thunk(UT_PLAIN, plainWords, plainRefs), 1, 1, 19, plainWords, plainRefs);
    sOrdPlain = noteChain("plain", u.ordinal, sOrdP2);
  }

  /** Remaining specialized native types (18/20) with MutVar/MVar breadth. */
  private static void shapeTableLeg() {
    Object[] refs20 = new Object[] {new MutVar("mv"), new MVar()};
    Unpacked u20 = expectThunkUnpack(
        "shp20", new Thunk(UT_SHP_20, new long[0], refs20), 2, 0, 18, new long[0], refs20);
    sOrdShp20 = noteChain("shp20", u20.ordinal, sOrdPlain);
    long[] words02 = new long[] {11L, 22L};
    Unpacked u02 = expectThunkUnpack("shp02",
        new Thunk(UT_SHP_02, words02, new Object[0]), 0, 2, 20, words02, new Object[0]);
    sOrdShp02 = noteChain("shp02", u02.ordinal, sOrdShp20);
  }

  /**
   * Repeat observations resolve to the same image with no map growth:
   * three fresh same-shape carriers share one struct + ordinal, and
   * the next NEW Info continues the chain exactly (repeats leak
   * nothing).
   */
  private static void repeatNoGrowthLeg() {
    Unpacked a0 = expectThunkUnpack("rep-a0",
        new Thunk(UT_REP_A, new long[] {1L}, new Object[] {ELEM_ARR}), 1, 1, 19,
        new long[] {1L}, new Object[] {ELEM_ARR});
    sOrdRepA = noteChain("rep-a0", a0.ordinal, sOrdShp02);
    Unpacked a1 = expectThunkUnpack("rep-a1",
        new Thunk(UT_REP_A, new long[] {2L}, new Object[] {ELEM_BYTES}), 1, 1, 19,
        new long[] {2L}, new Object[] {ELEM_BYTES});
    check("rep same struct", a1.structAddr == a0.structAddr);
    check("rep same ordinal", a1.ordinal == a0.ordinal);
    Unpacked a2 = expectThunkUnpack("rep-a2",
        new Thunk(UT_REP_A, new long[] {3L}, new Object[] {ELEM_CON}), 1, 1, 19,
        new long[] {3L}, new Object[] {ELEM_CON});
    check("rep same struct 2", a2.structAddr == a0.structAddr);
    check("rep same ordinal 2", a2.ordinal == a0.ordinal);
    Unpacked b = expectThunkUnpack("rep-b",
        new Thunk(UT_REP_B, new long[] {9L}, new Object[] {ELEM_PAP}), 1, 1, 19,
        new long[] {9L}, new Object[] {ELEM_PAP});
    sOrdRepB = noteChain("rep-b", b.ordinal, sOrdRepA);
    check("rep-b distinct struct", b.structAddr != a0.structAddr);
  }

  /**
   * EVERY observation validates captured lengths against authoritative
   * Info counts: drift refuses with the record unmoved, and a
   * conforming re-observation shares the original struct + ordinal
   * (drift is a stateless refusal).
   */
  private static void driftLegs() {
    Unpacked first = expectThunkUnpack("drift-first",
        new Thunk(UT_DRIFT, new long[] {1L}, new Object[] {ELEM_CON}), 1, 1, 19,
        new long[] {1L}, new Object[] {ELEM_CON});
    sOrdDrift = noteChain("drift-first", first.ordinal, sOrdRepB);
    Thunk moreWords =
        new Thunk(UT_DRIFT, new long[] {1L, 2L}, new Object[] {ELEM_CON});
    expectRefused("drift-more-words", moreWords, "drift");
    check("drift-more-words-unevaluated", moreWords.stateAcquire() == Thunk.UNEVALUATED);
    Thunk fewerRefs = new Thunk(UT_DRIFT, new long[] {1L}, new Object[0]);
    expectRefused("drift-fewer-refs", fewerRefs, "drift");
    check("drift-fewer-refs-unevaluated", fewerRefs.stateAcquire() == Thunk.UNEVALUATED);
    Info.HeapInfo heap = UT_DRIFT.heapInfo();
    check("drift-record-unmoved", heap.ptrCount() == 1 && heap.nonptrCount() == 1
        && heap.nativeType() == 19);
    Unpacked readmit = expectThunkUnpack("drift-readmit",
        new Thunk(UT_DRIFT, new long[] {3L}, new Object[] {ELEM_ARR}), 1, 1, 19,
        new long[] {3L}, new Object[] {ELEM_ARR});
    check("drift-readmit-same-struct", readmit.structAddr == first.structAddr);
    check("drift-readmit-same-ordinal", readmit.ordinal == first.ordinal);
  }

  /**
   * Count validation runs BEFORE first allocation: a malformed FIRST
   * value refuses with zero allocation (heap record AND canonical key
   * both stay null — first-observed does NOT win), and the first
   * VALID sight attaches + chains.
   */
  private static void malformedFirstLeg() {
    Thunk bad = new Thunk(UT_DRIFTFIRST, new long[] {1L, 2L}, new Object[] {ELEM_CON});
    expectRefused("malformed-first-drift", bad, "drift");
    check("malformed-first-unevaluated", bad.stateAcquire() == Thunk.UNEVALUATED);
    check("malformed-first-no-heap", UT_DRIFTFIRST.heapInfo() == null);
    check("malformed-first-key-null",
        UnpackClosureOps.canonicalKey(UT_DRIFTFIRST) == null);
    long[] goodWords = new long[] {4L};
    Object[] goodRefs = new Object[] {ELEM_BYTES};
    Unpacked good = expectThunkUnpack("malformed-first-valid",
        new Thunk(UT_DRIFTFIRST, goodWords, goodRefs), 1, 1, 19, goodWords, goodRefs);
    sOrdDriftFirst = noteChain("malformed-first-valid", good.ordinal, sOrdDrift);
  }

  /**
   * Independent snapshot ownership: mutating a result array affects
   * neither the thunk env nor later snapshots, and post-snapshot env
   * writes (same lengths, so no drift) leave the earlier snapshot
   * byte-identical.
   */
  private static void ownershipLeg() {
    TVar tvar = new TVar("tv", List.of());
    Thunk carrier =
        new Thunk(UT_OWN, new long[] {10L, 20L}, new Object[] {tvar, ELEM_BYTES});
    Unpacked s1 = expectThunkUnpack("own-first", carrier, 2, 2, 15,
        new long[] {10L, 20L}, new Object[] {tvar, ELEM_BYTES});
    sOrdOwn = noteChain("own-first", s1.ordinal, sOrdDriftFirst);
    s1.array.write(0, "MUT");
    check("own-mutation-lands", s1.array.read(0).equals("MUT"));
    check("own-env-unaffected", carrier.refs()[0] == tvar
        && carrier.refs()[1] == ELEM_BYTES);
    check("own-env-words-unaffected",
        carrier.words()[0] == 10L && carrier.words()[1] == 20L);
    carrier.setEnv(new long[] {30L, 40L}, new Object[] {ELEM_CON, ELEM_ARR});
    Unpacked s2 = expectThunkUnpack("own-second", carrier, 2, 2, 15,
        new long[] {30L, 40L}, new Object[] {ELEM_CON, ELEM_ARR});
    check("own-same-struct", s2.structAddr == s1.structAddr);
    check("own-same-ordinal", s2.ordinal == s1.ordinal);
    check("own-s1-bytes-stable",
        s1.bytes.readInt64(32) == 10L && s1.bytes.readInt64(40) == 20L);
    check("own-s1-array-stable", s1.array.read(0).equals("MUT"));
    check("own-s2-bytes-new",
        s2.bytes.readInt64(32) == 30L && s2.bytes.readInt64(40) == 40L);
  }

  private static Info papFun(String name) {
    return Info.blockWithFormal(null, 0, Abi.FUNCTION, name, 0, 0, 2, 0, 0);
  }

  /**
   * PAP unpack stays REFUSED with the specific named diagnostic: the
   * PAP {@code fun} is a descriptor, not a closure, so no honest
   * mapping exists (native includes the fun pointer). Bare FUN values
   * refuse identically (target-defined; no wiring consumes the
   * distinction).
   */
  private static void papRefusals() {
    Pap pap = new Pap(Pap.descriptor("ut-pap"), papFun("ut-pap-fun"),
        new long[] {1L}, new Object[] {ELEM_CON}, new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    expectRefused("pap-unpack", pap, "PAP", "descriptor, not a closure");
    Pap bare = new Pap(Pap.descriptor("ut-pap-bare"), papFun("ut-pap-bare-fun"),
        new long[0], new Object[0], new byte[0], 2);
    expectRefused("pap-unpack-empty", bare, "PAP", "descriptor, not a closure");
    expectRefused("pap-unpack-barefun", Pap.ofFunction(UT_BAREFUN),
        "PAP", "descriptor, not a closure");
  }

  /**
   * Slot-geometry refusals (final delta): a dirty env slot refuses the
   * WHOLE observation named with slot index + class, BEFORE attach (no
   * record lands). Non-closures are never placed in the Array#.
   */
  private static void geometryLegs() {
    Thunk str =
        new Thunk(UT_GEO_STR, new long[0], new Object[] {ELEM_CON, "bad-string"});
    expectRefused("geo-string", str, "slot 1", "String");
    check("geo-string-no-attach", UT_GEO_STR.heapInfo() == null);
    check("geo-string-unevaluated", str.stateAcquire() == Thunk.UNEVALUATED);
    Thunk addr = new Thunk(UT_GEO_ADDR, new long[0], new Object[] {Addr.pure(0)});
    expectRefused("geo-addr", addr, "slot 0", "Addr");
    check("geo-addr-no-attach", UT_GEO_ADDR.heapInfo() == null);
    Info desc = Info.block(null, 0, Abi.FUNCTION, "geo-desc", 0, 0, 0, 0);
    Thunk descriptor = new Thunk(UT_GEO_DESC, new long[0], new Object[] {desc});
    expectRefused("geo-descriptor", descriptor, "slot 0", "Info");
    check("geo-descriptor-no-attach", UT_GEO_DESC.heapInfo() == null);
    Thunk nul = new Thunk(UT_GEO_NULL, new long[] {1L}, new Object[] {elemThunk(), null});
    expectRefused("geo-null", nul, "slot 1", "null");
    check("geo-null-no-attach", UT_GEO_NULL.heapInfo() == null);
  }

  /**
   * Width-gate refusal: a nonzero-word carrier without the per-site
   * full-width proof refuses named (counts match, env clean — the
   * proof bit alone is missing).
   */
  private static void unprovenLeg() {
    Thunk probe = new Thunk(UT_UNPROVEN, new long[] {5L}, new Object[0]);
    expectRefused("unproven-width", probe, "unproven");
    check("unproven-unevaluated", probe.stateAcquire() == Thunk.UNEVALUATED);
    check("unproven-no-attach", UT_UNPROVEN.heapInfo() == null);
    check("unproven-key-null", UnpackClosureOps.canonicalKey(UT_UNPROVEN) == null);
  }

  /**
   * State and origin refusals with no-entry canaries (final delta):
   * BLACKHOLE and INDIRECTION refuse named with state, payload, and
   * owner ALL unchanged (payload/owner reads are test-observed only —
   * the primop never reads payload, never enters, never chases). The
   * INDIRECTION payload verifiably would-unpack. The CAF gate fires
   * before any heap metadata is consulted (no record lands).
   */
  private static void indBlackholeCafLegs() {
    Con payload = wouldUnpackCon();
    Fiber sanity = fiber();
    int sanityStatus = UnpackClosureOps.unpack(sanity, payload);
    check("ind-payload-would-unpack", sanityStatus == Abi.RETURN);
    sOrdSanity = noteChain("ind-payload", ((ByteArray) sanity.r[1]).readInt64(0), sOrdOwn);
    Thunk bh = new Thunk(UT_BH, new long[] {1L}, new Object[] {ELEM_ARR});
    check("bh-claim-wins", bh.tryClaimForTest());
    check("bh-pre-canary", bh.payload() == null && bh.blackholeOwner() == null);
    expectRefused("bh-unpack", bh, "BLACKHOLE");
    check("bh-still-blackhole", bh.stateAcquire() == Thunk.BLACKHOLE);
    check("bh-post-canary", bh.payload() == null && bh.blackholeOwner() == null);
    Thunk ind = new Thunk(UT_IND, new long[0], new Object[] {ELEM_BYTES});
    ind.publish(payload);
    check("ind-pre-canary", ind.payload() == payload && ind.blackholeOwner() == null);
    expectRefused("ind-unpack", ind, "INDIRECTION");
    check("ind-still-indirection", ind.stateAcquire() == Thunk.INDIRECTION);
    check("ind-post-canary", ind.payload() == payload && ind.blackholeOwner() == null);
    Thunk holder = Thunk.linkHolder();
    holder.publish(payload);
    expectRefused("holder-postlink-indirection", holder, "INDIRECTION");
    check("holder-post-canary", holder.payload() == payload
        && holder.stateAcquire() == Thunk.INDIRECTION);
    Thunk cafEmpty = Thunk.cafThunk(UT_CAF_E);
    expectRefused("caf-empty-noheap", cafEmpty, CAF_NEEDLE);
    check("caf-empty-no-attach", UT_CAF_E.heapInfo() == null);
    check("caf-empty-still-unevaluated", cafEmpty.stateAcquire() == Thunk.UNEVALUATED);
    Thunk cafFull = Thunk.cafThunk(UT_CAF_F, new long[] {1L}, new Object[] {ELEM_CON});
    expectRefused("caf-full-noheap", cafFull, CAF_NEEDLE);
    check("caf-full-no-attach", UT_CAF_F.heapInfo() == null);
    check("caf-full-still-unevaluated", cafFull.stateAcquire() == Thunk.UNEVALUATED);
    Thunk cafBig = Thunk.cafThunk(UT_CAF_BIG, new long[] {1L, 2L, 3L},
        new Object[] {ELEM_ARR, ELEM_BYTES});
    expectRefused("caf-big-noheap", cafBig, CAF_NEEDLE);
    check("caf-big-no-attach", UT_CAF_BIG.heapInfo() == null);
    check("caf-big-still-unevaluated", cafBig.stateAcquire() == Thunk.UNEVALUATED);
  }

  /**
   * Trust-gate refusals: self-lookup mismatch, unregistered label, and
   * unmarked Code each refuse named with ZERO allocation (heap record
   * AND canonical key both stay null).
   */
  private static void trustRefusalLegs() {
    Thunk m1 = new Thunk(UT_M1, new long[] {7L}, new Object[] {ELEM_CON});
    expectRefused("trust-mismatch", m1, "mismatch");
    check("trust-mismatch-no-heap", UT_M1.heapInfo() == null);
    check("trust-mismatch-key-null", UnpackClosureOps.canonicalKey(UT_M1) == null);
    check("trust-mismatch-unevaluated", m1.stateAcquire() == Thunk.UNEVALUATED);
    Thunk ux = new Thunk(UT_UX, new long[] {7L}, new Object[] {ELEM_CON});
    expectRefused("trust-unregistered", ux, "unregistered");
    check("trust-unregistered-no-heap", UT_UX.heapInfo() == null);
    check("trust-unregistered-key-null", UnpackClosureOps.canonicalKey(UT_UX) == null);
    Thunk u = new Thunk(UT_U, new long[] {7L}, new Object[] {ELEM_CON});
    expectRefused("trust-unmarked", u, "unmarked");
    check("trust-unmarked-no-heap", UT_U.heapInfo() == null);
    check("trust-unmarked-key-null", UnpackClosureOps.canonicalKey(UT_U) == null);
  }

  /**
   * Preserved constructor-path refusals (GREEN on the unwired tree).
   * The rest of the constructor battery stays pinned by {@link
   * UnpackClosureCheck}.
   */
  private static void preservedRefusals() {
    expectRefused("legacy-empty",
        Con.make(Info.constructor("UT.Old", 1, new byte[0]), new long[0], new Object[0]),
        "legacy");
    expectRefused("legacy-nonempty",
        Con.make(Info.constructor("UT.Old", 1, new byte[] {Abi.REP_INT}),
            new long[] {1}, new Object[0]),
        "legacy");
    expectRefused("null", null, "non-constructor");
    expectRefused("plain-object", new Object(), "non-constructor");
    expectRefused("string", "UT", "non-constructor");
    Info fun = Info.block(null, 0, Abi.FUNCTION, "ut-fun", 0, 0, 0, 0);
    expectRefused("non-constructor-con", new Con.C0(fun), "non-CONSTRUCTOR");
    Info bareCon = Info.constructor(
        "UT.BareCon", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    expectRefused("noheap-con",
        Con.make(bareCon, new long[] {1L}, new Object[0]), "without heap metadata");
  }

  private static void frozenness() {
    long[] frozenWords = new long[] {INT_BITS, WORD_BITS, DBL_BITS};
    Object[] frozenRefs = new Object[] {ELEM_PAP};
    Thunk probe = new Thunk(UT_FROZEN, frozenWords, frozenRefs);
    Unpacked u = expectThunkUnpack(
        "frozen", probe, 1, 3, 15, frozenWords, frozenRefs);
    sOrdFrozen = noteChain("frozen", u.ordinal, sOrdSanity);
    try {
      u.bytes.writeInt64(0, 0);
      throw new AssertionError("UnpackThunkPapCheck: frozen bytes writable");
    } catch (IllegalStateException expected) {
      checks++;
    }
    check("frozen bytes intact", u.bytes.readInt64(24) == INT_BITS);
    check("frozen array identity", u.array.read(0) == ELEM_PAP);
  }

  /** The run's LAST observation: closes the ordinal chain. */
  private static void tailLeg() {
    long[] tailWords = new long[] {77L};
    Unpacked u = expectThunkUnpack("tail",
        new Thunk(UT_TAIL, tailWords, new Object[0]), 0, 1, 17, tailWords, new Object[0]);
    sOrdTail = noteChain("tail", u.ordinal, sOrdFrozen);
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: UnpackThunkPapCheck");
    }
    attachConProbe();
    trustAuditLeg();
    positives();
    plainCtorLeg();
    shapeTableLeg();
    repeatNoGrowthLeg();
    driftLegs();
    malformedFirstLeg();
    ownershipLeg();
    papRefusals();
    geometryLegs();
    unprovenLeg();
    indBlackholeCafLegs();
    trustRefusalLegs();
    preservedRefusals();
    frozenness();
    tailLeg();
    try {
      UnpackClosureOps.unpack(null, new Thunk(UT_TAIL, new long[] {1L}, new Object[0]));
      throw new AssertionError("UnpackThunkPapCheck: null fiber admitted");
    } catch (NullPointerException expected) {
      checks++;
    }
    System.out.println("unpackthunkpap-cases " + checks);
  }
}

