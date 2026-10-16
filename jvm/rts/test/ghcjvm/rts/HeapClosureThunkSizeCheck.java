// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * Focused pins for dynamic-THUNK {@code closureSize#} ({@link
 * ThunkClosureSizeOps}): the adopted {@code 2 + ptrs + nonptrs} shape
 * over the gate-classified observation (Goal 0024
 * THUNK-CLOSURE-SIZE-ADOPTED narrow extension).
 *
 * <p>Positives (direct-Java only, each measured twice for stability
 * with state and env pinned unchanged): {@code (2,0)=>4}, {@code
 * (0,2)=>4}, {@code (1,0)=>3} with a real {@link ByteArray} guest
 * pointer, {@code (1,1)=>4}, and zero-env {@code (0,0)=>2}. Trusted
 * stub code via the existing {@code markTrusted}; zero-word legs
 * carry proof {@code false} (the refs-only path is first-class) and
 * word legs carry the per-site full-width proof.
 *
 * <p>Negatives (each pins {@code REFUSED} + {@code closureSize#} + its
 * exact named needle, and throws {@link IllegalStateException} — never
 * any other type): CAF/static, BLACKHOLE, INDIRECTION, env drift,
 * unproven width, a non-pointer ({@link Addr}) env slot, the full
 * trust battery (unmarked, self-lookup failure, mismatch,
 * unregistered), and the null-thunk refusal (exact full-message pin,
 * never {@link NullPointerException}). The unmarked leg carries an
 * {@code info()} counter/throw canary pinned at ZERO calls
 * (trust-before-lookup: the gate never invokes untrusted code). Every
 * fixture violates at most one gate, so every leg is gate-order-robust.
 * No leg forces or enters anything: every stub {@code run} fails loud,
 * and BH/IND payload/owner reads are test-observed no-entry canaries
 * only.
 *
 * <p>Bank scope (honest): the op is pure {@code (Thunk)->int} with no
 * {@link Fiber} parameter and no bank channel. Every leg therefore
 * snapshots a poisoned witness fiber's WHOLE {@code w} and {@code r}
 * banks plus both stack depths around the call and pins them
 * bit-identical after (identity for refs); {@code w0}/{@code r0} are
 * additionally pinned individually. No-attach scope: every leg pins
 * its descriptor's heap record still null (the op never attaches,
 * images, or publishes; {@code canonicalKey} would be the same null
 * signal, so it is not re-probed).
 *
 * <p>NOT covered (unbuildable through the public constructors, so no
 * leg exists): the seam's {@code without a THUNK info}, {@code null
 * code}, and {@code unknown state} refusals ({@link Thunk} requires a
 * THUNK {@link Info} with a {@code Code}, and exposes no foreign-state
 * setter). There is no nullary/unknown-lane THUNK analogue: those are
 * constructor-seam concepts.
 *
 * <p>STATUS: RED/unverified — source-only against the adopted contract
 * and the existing gate signatures; runs only in the coordinator's
 * assembled checks batch.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.HeapClosureThunkSizeCheck}. Prints one deterministic summary line.
 */
public final class HeapClosureThunkSizeCheck {
  private HeapClosureThunkSizeCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("HeapClosureThunkSizeCheck: " + name);
    }
    checks++;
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
      throw new AssertionError("HeapClosureThunkSizeCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      return table[label];
    }
  }

  /**
   * Unmarked trust canary: counts {@code info()} calls and fails loud
   * on ANY call (an {@link Error}, so the gate's {@code
   * RuntimeException}-only lookup-failure mapping cannot hide it).
   * Trust-before-lookup means the count stays ZERO.
   */
  private static final class CountingUnmarked extends Code {
    int infoCalls;

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("HeapClosureThunkSizeCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      infoCalls++;
      throw new AssertionError("HeapClosureThunkSizeCheck: unmarked info() called");
    }
  }

  /** Marked stub whose self-lookup fails loud with a {@code RuntimeException}. */
  private static final class ThrowingMarked extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("HeapClosureThunkSizeCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new IllegalStateException("hcts-boom");
    }
  }

  /** Exact CAF diagnostic (mirrors the sibling THUNK/PAP checks verbatim). */
  private static final String CAF_NEEDLE = "CAF/static thunk: THUNK_STATIC semantics outstanding";

  /** Exact null-subject diagnostic (owned by {@link ThunkClosureSizeOps}). */
  private static final String NULL_NEEDLE = "REFUSED: closureSize# on a null THUNK carrier";

  private static final long WORD_BITS = 0xEDCBA9876543210FL;
  private static final long WORD_BITS_2 = 0x0123456789ABCDEFL;

  private static final int L_20 = 0;
  private static final int L_10 = 1;
  private static final int L_11 = 2;
  private static final int L_00 = 3;
  private static final int L_CAF = 4;
  private static final int L_BH = 5;
  private static final int L_IND = 6;
  private static final int L_DRIFT = 7;
  private static final int L_UNPROVEN = 8;
  private static final int L_GEO = 9;
  private static final int L_MM = 10;
  private static final int L_UX = 11;
  private static final int L_02 = 12;

  private static final CanonicalCode TRUSTED = new CanonicalCode(16);
  private static final CountingUnmarked COUNTING = new CountingUnmarked();
  private static final ThrowingMarked THROWING = new ThrowingMarked();

  private static final Info SZ_20 =
      Info.thunkBlock(TRUSTED, L_20, "hcts-2-0", 0, 2, 0, 2, false);
  private static final Info SZ_02 =
      Info.thunkBlock(TRUSTED, L_02, "hcts-0-2", 2, 0, 2, 0, true);
  private static final Info SZ_10 =
      Info.thunkBlock(TRUSTED, L_10, "hcts-1-0", 0, 1, 0, 1, false);
  private static final Info SZ_11 =
      Info.thunkBlock(TRUSTED, L_11, "hcts-1-1", 1, 1, 1, 1, true);
  private static final Info SZ_00 = Info.thunk(TRUSTED, L_00, "hcts-0-0");
  private static final Info SZ_CAF =
      Info.thunkBlock(TRUSTED, L_CAF, "hcts-caf", 1, 1, 1, 1, true);
  private static final Info SZ_BH =
      Info.thunkBlock(TRUSTED, L_BH, "hcts-bh", 1, 1, 1, 1, true);
  private static final Info SZ_IND =
      Info.thunkBlock(TRUSTED, L_IND, "hcts-ind", 0, 1, 0, 1, false);
  private static final Info SZ_DRIFT =
      Info.thunkBlock(TRUSTED, L_DRIFT, "hcts-drift", 1, 1, 1, 1, true);
  private static final Info SZ_UNPROVEN =
      Info.thunkBlock(TRUSTED, L_UNPROVEN, "hcts-unproven", 2, 1, 2, 1, false);
  private static final Info SZ_GEO =
      Info.thunkBlock(TRUSTED, L_GEO, "hcts-geo", 0, 1, 0, 1, false);
  private static final Info SZ_M1 =
      Info.thunkBlock(TRUSTED, L_MM, "hcts-mm-1", 1, 1, 1, 1, true);
  private static final Info SZ_M2 =
      Info.thunkBlock(TRUSTED, L_MM, "hcts-mm-2", 1, 1, 1, 1, true);
  private static final Info SZ_UX =
      Info.thunkBlock(TRUSTED, L_UX, "hcts-ux", 1, 1, 1, 1, true);
  private static final Info SZ_U =
      Info.thunkBlock(COUNTING, 0, "hcts-unmarked", 1, 1, 1, 1, true);
  private static final Info SZ_FAIL =
      Info.thunkBlock(THROWING, 0, "hcts-fail", 1, 1, 1, 1, true);
  private static final Info ELEM_C = Info.constructor("HCTS.Elem", 1, new byte[] {Abi.REP_INT});

  private static final Con ELEM_CON = Con.make(ELEM_C, new long[] {7L}, new Object[0]);
  private static final HsArray ELEM_ARR = new HsArray(0);
  private static final ByteArray ELEM_BYTES = new ByteArray(8);
  private static final MutVar ELEM_MV = new MutVar("hcts");

  static {
    TRUSTED.bind(L_20, SZ_20);
    TRUSTED.bind(L_10, SZ_10);
    TRUSTED.bind(L_11, SZ_11);
    TRUSTED.bind(L_00, SZ_00);
    TRUSTED.bind(L_CAF, SZ_CAF);
    TRUSTED.bind(L_BH, SZ_BH);
    TRUSTED.bind(L_IND, SZ_IND);
    TRUSTED.bind(L_DRIFT, SZ_DRIFT);
    TRUSTED.bind(L_UNPROVEN, SZ_UNPROVEN);
    TRUSTED.bind(L_GEO, SZ_GEO);
    TRUSTED.bind(L_MM, SZ_M2);
    TRUSTED.bind(L_02, SZ_02);
    TRUSTED.markTrusted();
    // COUNTING is deliberately never marked; L_UX is deliberately never bound.
    THROWING.markTrusted();
  }

  private static Fiber witness() {
    Fiber f = new Fiber(1000, 1000, false);
    for (int i = 0; i < f.w.length; i++) {
      f.w[i] = 0x9E3779B97F4A7C15L ^ i;
    }
    for (int i = 0; i < f.r.length; i++) {
      f.r[i] = "witness-" + i;
    }
    return f;
  }

  private static boolean sameRefs(Object[] a, Object[] b) {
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

  /** Whole-bank witness preservation plus stack silence around one op call. */
  private static void expectBanksPreserved(String name, Fiber f, long[] wBefore, Object[] rBefore) {
    check(name + " w0 preserved", f.w[0] == wBefore[0]);
    check(name + " r0 preserved", f.r[0] == rBefore[0]);
    check(name + " whole w bank preserved", Arrays.equals(f.w, wBefore));
    check(name + " whole r bank preserved", sameRefs(f.r, rBefore));
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  private static void expectSize(String name, Info info, Thunk t, int expect) {
    check(name + " starts unevaluated", t.stateAcquire() == Thunk.UNEVALUATED);
    long[] wordsBefore = t.words().clone();
    Object[] refsBefore = t.refs().clone();
    Fiber f = witness();
    long[] wBefore = f.w.clone();
    Object[] rBefore = f.r.clone();
    int first = ThunkClosureSizeOps.thunkSizeWords(t);
    check(name + " size " + expect, first == expect);
    int second = ThunkClosureSizeOps.thunkSizeWords(t);
    check(name + " stable", second == expect);
    check(name + " still unevaluated", t.stateAcquire() == Thunk.UNEVALUATED);
    check(name + " words unchanged", Arrays.equals(t.words(), wordsBefore));
    check(name + " refs unchanged", sameRefs(t.refs(), refsBefore));
    check(name + " no attach", info.heapInfo() == null);
    expectBanksPreserved(name, f, wBefore, rBefore);
  }

  private static void expectRefused(String name, Info info, Thunk t, String... needles) {
    Fiber f = witness();
    long[] wBefore = f.w.clone();
    Object[] rBefore = f.r.clone();
    String message = null;
    boolean ise = false;
    String wrong = null;
    try {
      int size = ThunkClosureSizeOps.thunkSizeWords(t);
      wrong = "returned " + size;
    } catch (IllegalStateException refused) {
      ise = true;
      message = refused.getMessage();
    } catch (Throwable other) {
      wrong = other.getClass().getName() + ": " + other.getMessage();
    }
    check(name + " throws ISE" + (wrong == null ? "" : " (got " + wrong + ")"), ise);
    check(name + " named REFUSED", message != null && message.contains("REFUSED"));
    check(name + " named closureSize#",
        message != null && message.contains("closureSize#"));
    for (String needle : needles) {
      check(name + " needle <" + needle + ">",
          message != null && message.contains(needle));
    }
    check(name + " no attach", info.heapInfo() == null);
    expectBanksPreserved(name, f, wBefore, rBefore);
  }

  /** Fixture wiring audit (not gate behavior): bindings resolve as designed. */
  private static void trustAuditLeg() {
    Info[] bound = {SZ_20, SZ_02, SZ_10, SZ_11, SZ_00, SZ_CAF, SZ_BH, SZ_IND,
        SZ_DRIFT, SZ_UNPROVEN, SZ_GEO, SZ_M2};
    for (Info info : bound) {
      check("audit-self-" + info.name, info.code.info(info.label) == info);
    }
    check("audit-mismatch-designed", SZ_M1.code.info(SZ_M1.label) == SZ_M2);
    check("audit-unregistered-designed", SZ_UX.code.info(SZ_UX.label) == null);
    // No bound-probe on COUNTING: its info() is the zero-call canary and
    // fails loud on ANY invocation, so the audit must never invoke it.
    check("audit-canary-zero", COUNTING.infoCalls == 0);
  }

  private static void positiveLegs() {
    expectSize("size-2-0", SZ_20,
        new Thunk(SZ_20, new long[0], new Object[] {ELEM_CON, ELEM_BYTES}), 4);
    expectSize("size-0-2", SZ_02,
        new Thunk(SZ_02, new long[] {WORD_BITS, WORD_BITS_2}, new Object[0]), 4);
    expectSize("size-1-0", SZ_10,
        new Thunk(SZ_10, new long[0], new Object[] {new ByteArray(8)}), 3);
    expectSize("size-1-1", SZ_11,
        new Thunk(SZ_11, new long[] {WORD_BITS}, new Object[] {ELEM_MV}), 4);
    expectSize("size-0-0", SZ_00, new Thunk(SZ_00), 2);
  }

  private static void cafLeg() {
    Thunk caf = Thunk.cafThunk(SZ_CAF, new long[] {1L}, new Object[] {ELEM_CON});
    check("caf-flag-set", caf.caf);
    expectRefused("caf", SZ_CAF, caf, CAF_NEEDLE);
    check("caf-still-unevaluated", caf.stateAcquire() == Thunk.UNEVALUATED);
  }

  private static void stateLegs() {
    Thunk bh = new Thunk(SZ_BH, new long[] {1L}, new Object[] {ELEM_ARR});
    check("bh-claim-wins", bh.tryClaimForTest());
    check("bh-pre-canary", bh.payload() == null && bh.blackholeOwner() == null);
    expectRefused("bh", SZ_BH, bh, "BLACKHOLE");
    check("bh-still-blackhole", bh.stateAcquire() == Thunk.BLACKHOLE);
    check("bh-post-canary", bh.payload() == null && bh.blackholeOwner() == null);
    Thunk ind = new Thunk(SZ_IND, new long[0], new Object[] {ELEM_BYTES});
    ind.publish(ELEM_CON);
    check("ind-pre-canary", ind.payload() == ELEM_CON && ind.blackholeOwner() == null);
    expectRefused("ind", SZ_IND, ind, "INDIRECTION");
    check("ind-still-indirection", ind.stateAcquire() == Thunk.INDIRECTION);
    check("ind-post-canary", ind.payload() == ELEM_CON && ind.blackholeOwner() == null);
  }

  private static void driftLeg() {
    Thunk drifted = new Thunk(SZ_DRIFT, new long[] {1L, 2L}, new Object[] {ELEM_CON});
    expectRefused("drift", SZ_DRIFT, drifted, "env drift", "captured 2w/1r", "declares 1w/1r");
    check("drift-still-unevaluated", drifted.stateAcquire() == Thunk.UNEVALUATED);
  }

  private static void unprovenLeg() {
    Thunk probe = new Thunk(SZ_UNPROVEN, new long[] {1L, 2L}, new Object[] {ELEM_CON});
    expectRefused("unproven", SZ_UNPROVEN, probe, "unproven width", "word lane(s)");
    check("unproven-still-unevaluated", probe.stateAcquire() == Thunk.UNEVALUATED);
  }

  private static void geometryLeg() {
    Thunk addr = new Thunk(SZ_GEO, new long[0], new Object[] {Addr.pure(0)});
    expectRefused("geo-addr", SZ_GEO, addr,
        "non-pointer env slot", "slot 0", "ghcjvm.rts.Addr");
    check("geo-addr-still-unevaluated", addr.stateAcquire() == Thunk.UNEVALUATED);
  }

  private static void trustLegs() {
    check("trust-canary-starts-zero", COUNTING.infoCalls == 0);
    Thunk u = new Thunk(SZ_U, new long[] {7L}, new Object[] {ELEM_CON});
    expectRefused("trust-unmarked", SZ_U, u, "unmarked", "Linker never trusted");
    check("trust-canary-zero-calls", COUNTING.infoCalls == 0);
    check("trust-unmarked-still-unevaluated", u.stateAcquire() == Thunk.UNEVALUATED);
    Thunk failed = new Thunk(SZ_FAIL, new long[] {7L}, new Object[] {ELEM_CON});
    expectRefused("trust-failed", SZ_FAIL, failed, "self-lookup failed");
    Thunk m1 = new Thunk(SZ_M1, new long[] {7L}, new Object[] {ELEM_CON});
    expectRefused("trust-mismatch", SZ_M1, m1, "mismatch");
    Thunk ux = new Thunk(SZ_UX, new long[] {7L}, new Object[] {ELEM_CON});
    expectRefused("trust-unregistered", SZ_UX, ux, "unregistered");
  }

  private static void nullLeg() {
    Fiber f = witness();
    long[] wBefore = f.w.clone();
    Object[] rBefore = f.r.clone();
    String message = null;
    boolean ise = false;
    String wrong = null;
    try {
      int size = ThunkClosureSizeOps.thunkSizeWords(null);
      wrong = "returned " + size;
    } catch (IllegalStateException refused) {
      ise = true;
      message = refused.getMessage();
    } catch (Throwable other) {
      wrong = other.getClass().getName() + ": " + other.getMessage();
    }
    check("null-thunk throws ISE" + (wrong == null ? "" : " (got " + wrong + ")"), ise);
    check("null-thunk exact", NULL_NEEDLE.equals(message));
    expectBanksPreserved("null-thunk", f, wBefore, rBefore);
  }

  /**
   * Integrator branch legs: the {@link HeapClosureOps#closureSize} entry
   * dispatch for THUNK carriers (status channel, w0-only write, stale-ref
   * clear, exact fault mapping, generic PAP fault). The pure op legs above
   * never touch a {@link Fiber}; these pin the branch plumbing.
   */
  private static void branchLegs() {
    Thunk ok = new Thunk(SZ_11, new long[] {WORD_BITS}, new Object[] {ELEM_MV});
    Fiber f = witness();
    f.r[0] = ok;
    int status = HeapClosureOps.closureSize(f, ok);
    check("branch status", status == Abi.RETURN);
    check("branch words", f.w[0] == 4);
    check("branch clears stale refs", f.r[0] == null);
    check("branch stack untouched", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    check("branch still unevaluated", ok.stateAcquire() == Thunk.UNEVALUATED);
    Thunk caf = Thunk.cafThunk(SZ_CAF, new long[] {1L}, new Object[] {ELEM_CON});
    Fiber g = witness();
    long[] wBefore = g.w.clone();
    Object[] rBefore = g.r.clone();
    int rs = HeapClosureOps.closureSize(g, caf);
    check("branch-caf status", rs == Abi.FAULT);
    check("branch-caf needle",
        g.faultMessage() != null && g.faultMessage().contains("REFUSED")
            && g.faultMessage().contains("closureSize#") && g.faultMessage().contains(CAF_NEEDLE));
    expectBanksPreserved("branch-caf", g, wBefore, rBefore);
    Info papFun =
        Info.blockWithFormal(SZ_02.code, 0, Abi.FUNCTION, "size-pap-fun", 0, 1, 2, 0, 0);
    Pap pap = Pap.ofFunction(papFun);
    Fiber h = witness();
    long[] hwBefore = h.w.clone();
    Object[] hrBefore = h.r.clone();
    int ps = HeapClosureOps.closureSize(h, pap);
    check("branch-pap status", ps == Abi.FAULT);
    check("branch-pap needle", h.faultMessage() != null
        && h.faultMessage().contains("non-constructor non-THUNK value"));
    expectBanksPreserved("branch-pap", h, hwBefore, hrBefore);
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: HeapClosureThunkSizeCheck");
    }
    trustAuditLeg();
    positiveLegs();
    cafLeg();
    stateLegs();
    driftLeg();
    unprovenLeg();
    geometryLeg();
    trustLegs();
    nullLeg();
    branchLegs();
    System.out.println("HeapClosureThunkSizeCheck: " + checks + " checks passed");
  }
}
