// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.StreamFoldFusionPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AotWarmupMain;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.UnboxedRet;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 34AT gate: {@code integer-divmod} fast path, multi-tier
 * {@code $jvmDirect} FFI tiles, lazy counted-loop registers, and
 * {@code bignum-arith-show:show} parity.
 *
 * <ul>
 *   <li>Tier constants: {@code FOREIGN_TILE_STRIDE == 32},
 *   {@code FOREIGN_MID_STRIDE == 64}, {@code FOREIGN_TOP_STRIDE == 1024},
 *   each with its {@code Long.MAX_VALUE - stride} overflow guard.</li>
 *   <li>{@code integerQuotRem#}/{@code integerDivMod#} parity across
 *   small, {@code |a| < |b|}, equal-magnitude, and 1..5-limb wide pairs
 *   against {@link BigInteger} (reconstruction plus quotRem/divMod sign
 *   and bound laws), direct-vs-eager bit identity, the probe-first reuse
 *   derivation with exact allocation-charge parity, and divisor-zero
 *   refusal on every entry.</li>
 *   <li>Counted-loop lazy registers: an arithKernel-shaped loop over the
 *   64-limb modulus matches {@link BigInteger} with the invariant on the
 *   borrow lane, a big accumulator exercises copy-on-write detach with
 *   its source con bit-identical afterwards, and repeated runs agree.</li>
 *   <li>Show: five 65-limb renders match {@link BigInteger#toString}
 *   exactly (exercising the factored per-limb divide slice), and
 *   {@link BigNatOps#foldByteArrayLinear} matches a naive byte fold on
 *   both legs plus the empty/non-box identity.</li>
 *   <li>Tier emission on a synthetic foreign counted loop: {@code
 *   sff_jloop}/{@code sff_jtile}/{@code sff_jmid}/{@code sff_jtop} all
 *   fire, chained loop-&gt;top-&gt;mid-&gt;tile with zero {@code ConE} and
 *   zero lifted binders, and the untiled oracle stays clean.</li>
 * </ul>
 *
 * <p>Standalone: {@code main} prints one deterministic summary line; any
 * failure throws. No timings, no network, no native toolchain.
 */
public final class Wave34ATDivModAndFfiDncCheck {
  private Wave34ATDivModAndFfiDncCheck() {}

  private static int passed = 0;
  private static int failed = 0;
  private static final List<String> failures = new ArrayList<>();

  private static void check(boolean cond, String name) {
    if (cond) {
      passed++;
    } else {
      failed++;
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  // Semantic-tagged Integer infos (the Wave21_5 pattern) so the
  // $jvmDirect allocation charges are observable (nonzero) and the
  // hit-vs-miss charge parity below is a real equality, not 0 == 0.
  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

  public static void main(String[] args) throws Exception {
    BigNatOps.cacheIntegerInfos(INFO_IS, INFO_IP, INFO_IN);
    tierConstants();
    divmodParity();
    countedBorrowParity();
    showParity();
    tierEmission();
    check(AotWarmupMain.trainBigNatOps(256) == 1, "warmup:train256-green");
    System.out.println("wave34at-divmod-and-ffi-dnc " + passed + " passed, " + failed + " failed");
    if (failed != 0) {
      throw new AssertionError("wave34at failures: " + failures);
    }
  }

  // ---------------------------------------------------------- tier constants

  private static long tileField(String name) throws Exception {
    java.lang.reflect.Field f = StreamFoldFusionPass.class.getDeclaredField(name);
    f.setAccessible(true);
    return f.getLong(null);
  }

  private static void tierConstants() throws Exception {
    long stride = tileField("FOREIGN_TILE_STRIDE");
    long maxSafe = tileField("FOREIGN_TILE_MAX_SAFE");
    check(stride == 32L, "tier:stride-32");
    check(maxSafe == Long.MAX_VALUE - 32L, "tier:guard-32");
    long mid = tileField("FOREIGN_MID_STRIDE");
    long midSafe = tileField("FOREIGN_MID_MAX_SAFE");
    check(mid == 64L, "tier:stride-64");
    check(midSafe == Long.MAX_VALUE - 64L, "tier:guard-64");
    long top = tileField("FOREIGN_TOP_STRIDE");
    long topSafe = tileField("FOREIGN_TOP_MAX_SAFE");
    check(top == 1024L, "tier:stride-1024");
    check(topSafe == Long.MAX_VALUE - 1024L, "tier:guard-1024");
    // Warmup-count math the strides are sized for: 5 rounds of a 10,000-call
    // foreign loop must clear Tier4MinInvocationThreshold (600) on the tile
    // and mid tiers.
    check(5L * (10000L / 32L) >= 600L, "tier:tile-counts");
    check(5L * (10000L / 64L) >= 600L, "tier:mid-counts");
    // Single-capability fast slots demanded by the slices exist.
    for (String n : new String[] {"SINGLE_CAP_LAST_QUOTREM", "SINGLE_CAP_QUOTREM_REUSE",
        "SINGLE_CAP_COUNTED_SCRATCH"}) {
      boolean ok;
      try {
        BigNatOps.class.getDeclaredField(n);
        ok = true;
      } catch (NoSuchFieldException e) {
        ok = false;
      }
      check(ok, "tier:slot-" + n);
    }
  }

  // ------------------------------------------------------------ divmod parity

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger conToBig(Object o) {
    if (o instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    if (o instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger m = BigNatOps.toBigInteger(ba);
      return r.info != null && r.info.tag == 3 ? m.negate() : m;
    }
    throw new AssertionError("not an Integer con: " + o);
  }

  private static boolean conValueEquals(Object a, Object b) {
    return conToBig(a).equals(conToBig(b));
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static final BigInteger TWO_POW_100 = BigInteger.ONE.shiftLeft(100);
  private static final BigInteger TWO_POW_200 = BigInteger.ONE.shiftLeft(200);
  private static final BigInteger TWO_POW_300 = BigInteger.ONE.shiftLeft(300);
  private static final BigInteger MOD_4096 = TWO_POW_200.shiftLeft(3896).subtract(BigInteger.valueOf(159));
  private static final BigInteger VAL_4096 = TWO_POW_200.shiftLeft(3896).add(BigInteger.valueOf(123456789L));

  private static List<BigInteger[]> divmodPairs() {
    List<BigInteger[]> out = new ArrayList<>();
    out.add(new BigInteger[] {BigInteger.valueOf(7), BigInteger.valueOf(3)});
    out.add(new BigInteger[] {BigInteger.valueOf(-7), BigInteger.valueOf(3)});
    out.add(new BigInteger[] {BigInteger.valueOf(7), BigInteger.valueOf(-3)});
    out.add(new BigInteger[] {BigInteger.valueOf(-7), BigInteger.valueOf(-3)});
    out.add(new BigInteger[] {BigInteger.ZERO, BigInteger.valueOf(5)});
    out.add(new BigInteger[] {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(-1)});
    out.add(new BigInteger[] {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.ONE});
    out.add(new BigInteger[] {BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(-1)});
    out.add(new BigInteger[] {BigInteger.valueOf(42), TWO_POW_100.add(BigInteger.valueOf(7))});
    out.add(new BigInteger[] {BigInteger.ZERO, TWO_POW_100.add(BigInteger.valueOf(7))});
    out.add(new BigInteger[] {new BigInteger("170141183460469231731687303715884105729"),
        TWO_POW_100.add(BigInteger.valueOf(987654321L))});
    BigInteger eq = TWO_POW_100.add(BigInteger.valueOf(987654321L));
    out.add(new BigInteger[] {eq, eq});
    out.add(new BigInteger[] {eq.negate(), eq});
    out.add(new BigInteger[] {
        new BigInteger("123456789012345678901234567890123456789012345678901234567890"),
        new BigInteger("170141183460469231731687303715884105729")});
    out.add(new BigInteger[] {TWO_POW_300.add(BigInteger.valueOf(987654321L)),
        BigInteger.valueOf(1000000000000000003L)});
    out.add(new BigInteger[] {VAL_4096, MOD_4096});
    out.add(new BigInteger[] {TWO_POW_200.add(BigInteger.valueOf(5)).negate(),
        TWO_POW_100.add(BigInteger.valueOf(7))});
    out.add(new BigInteger[] {TWO_POW_200.add(BigInteger.valueOf(5)),
        TWO_POW_100.add(BigInteger.valueOf(7)).negate()});
    return out;
  }

  private static BigInteger[] divModFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && (qr[1].signum() < 0) != (b.signum() < 0)) {
      qr[0] = qr[0].subtract(BigInteger.ONE);
      qr[1] = qr[1].add(b);
    }
    return qr;
  }

  private static void divmodParity() {
    int i = 0;
    for (BigInteger[] p : divmodPairs()) {
      i++;
      BigInteger av = p[0];
      BigInteger bv = p[1];
      Object ca = conInteger(av);
      Object cb = conInteger(bv);
      Fiber f = freshFiber();
      boolean okQ = BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN);
      boolean okD = BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN);
      check(okQ && okD, "divmod:eager-answers-" + i);
      if (!okQ || !okD) {
        continue;
      }
      BigInteger[] wantQ = av.divideAndRemainder(bv);
      BigInteger[] wantD = divModFloor(av, bv);
      check(conToBig(f.r[0]).equals(wantD[0]) && conToBig(f.r[1]).equals(wantD[1]),
          "divmod:eager-divmod-" + i);
      // Re-run quotRem alone for its pair (integerDivMod above overwrote
      // f.r); laws checked on the fresh pair.
      Fiber f2 = freshFiber();
      check(BigNatOps.integerQuotRem(f2, ca, cb, INFO_IS, INFO_IP, INFO_IN),
          "divmod:eager-quotrem-" + i);
      BigInteger q = conToBig(f2.r[0]);
      BigInteger r = conToBig(f2.r[1]);
      check(q.equals(wantQ[0]) && r.equals(wantQ[1]), "divmod:eager-quotrem-values-" + i);
      check(q.multiply(bv).add(r).equals(av)
          && r.abs().compareTo(bv.abs()) < 0
          && (r.signum() == 0 || r.signum() == av.signum()),
          "divmod:quotrem-laws-" + i);
      // Direct path: bit identity with the eager legs.
      Fiber f3 = freshFiber();
      Object qrD = BigNatOps.integerQuotRemDirect(f3, ca, cb);
      check(qrD != null, "divmod:direct-quotrem-" + i);
      if (qrD == null) {
        continue;
      }
      check(conValueEquals(((UnboxedRet.RetRR) qrD).r0, f2.r[0])
          && conValueEquals(((UnboxedRet.RetRR) qrD).r1, f2.r[1]),
          "divmod:direct-quotrem-parity-" + i);
      // Reuse derivation: divMod immediately after quotRem on the same pair.
      long beforeHit = f3.jvmDirectCharge;
      Object dmHit = BigNatOps.integerDivModDirect(f3, ca, cb);
      long hitCharge = f3.jvmDirectCharge - beforeHit;
      check(dmHit != null, "divmod:direct-divmod-hit-" + i);
      if (dmHit == null) {
        continue;
      }
      check(conToBig(((UnboxedRet.RetRR) dmHit).r0).equals(wantD[0])
          && conToBig(((UnboxedRet.RetRR) dmHit).r1).equals(wantD[1]),
          "divmod:derived-divmod-values-" + i);
      // Miss path: evict the slot with a different pair, then derive fresh.
      Object otherA = conInteger(BigInteger.valueOf(101 + i));
      Object otherB = conInteger(BigInteger.valueOf(7));
      BigNatOps.integerQuotRemDirect(freshFiber(), otherA, otherB);
      BigNatOps.integerQuotRemDirect(f3, otherA, otherB);
      long beforeMiss = f3.jvmDirectCharge;
      Object dmMiss = BigNatOps.integerDivModDirect(f3, ca, cb);
      long missCharge = f3.jvmDirectCharge - beforeMiss;
      check(dmMiss != null
          && conToBig(((UnboxedRet.RetRR) dmMiss).r0).equals(wantD[0])
          && conToBig(((UnboxedRet.RetRR) dmMiss).r1).equals(wantD[1]),
          "divmod:direct-divmod-miss-" + i);
      check(hitCharge == missCharge, "divmod:charge-parity-" + i);
      if (i == 1) {
        // Non-vacuity: the first pair must actually charge, so the parity
        // above compares real allocation charges on both paths.
        check(hitCharge > 0, "divmod:charge-nonzero");
      }
    }
    // Divisor-zero refusal on every entry.
    Object[] zeros = {conInteger(BigInteger.valueOf(5)),
        conInteger(TWO_POW_200.add(BigInteger.valueOf(5))),
        conInteger(BigInteger.ZERO)};
    Object zero = conInteger(BigInteger.ZERO);
    int z = 0;
    for (Object a : zeros) {
      z++;
      Fiber fz = freshFiber();
      check(!BigNatOps.integerQuotRem(fz, a, zero, INFO_IS, INFO_IP, INFO_IN),
          "divmod:zero-quotrem-" + z);
      check(!BigNatOps.integerDivMod(fz, a, zero, INFO_IS, INFO_IP, INFO_IN),
          "divmod:zero-divmod-" + z);
      check(BigNatOps.integerQuotRemDirect(fz, a, zero) == null,
          "divmod:zero-direct-quotrem-" + z);
      fz.jvmDirectAbort = false;
      fz.jvmDirectCooldown = 0;
      check(BigNatOps.integerDivModDirect(fz, a, zero) == null,
          "divmod:zero-direct-divmod-" + z);
      fz.jvmDirectAbort = false;
      fz.jvmDirectCooldown = 0;
    }
  }

  // ------------------------------------------------- counted borrow parity

  private static String countedBody() {
    return BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 3, 0, 0,
        BigNatOps.COUNTED_OP_INT_MUL, 3, 3, 3,
        BigNatOps.COUNTED_OP_INT_ADD, 3, 3, 2,
        BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 3,
        BigNatOps.COUNTED_OP_INT_MOD, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 4);
  }

  private static void countedBorrowParity() {
    // acc = sum_{r=0}^{N-1} ((r*r + c) mod m): the invariant modulus rides
    // the lazy borrow lane (64 unpinned-canonical limbs, zero copies per
    // entry) while the accumulator stays owned.
    BigInteger mod = MOD_4096;
    BigInteger cval = BigInteger.valueOf(123456789L);
    Object modCon = conInteger(mod);
    Object cCon = conInteger(cval);
    int rounds = 32;
    String body = countedBody();
    Fiber f = freshFiber();
    Con got = BigNatOps.runCountedIntegerLoop(f, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.ZERO),
        new Object[] {modCon, cCon}, new long[] {0L, rounds, 0L, 0L, 1L}, "", body);
    BigInteger want = BigInteger.ZERO;
    for (int r = 0; r < rounds; r++) {
      BigInteger rr = BigInteger.valueOf(r);
      want = want.add(rr.multiply(rr).add(cval)).mod(mod);
    }
    check(got != null && conToBig(got).equals(want) && !f.jvmDirectAbort,
        "counted:borrow-64limb-parity");
    // Repeat run agrees (no cross-call contamination through borrowed views).
    Fiber f2 = freshFiber();
    Con got2 = BigNatOps.runCountedIntegerLoop(f2, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.ZERO),
        new Object[] {modCon, cCon}, new long[] {0L, rounds, 0L, 0L, 1L}, "", body);
    check(got2 != null && conToBig(got2).equals(want), "counted:borrow-repeat");
    // Big accumulator: the initial value borrows, then every round writes
    // (copy-on-write detach); the source con must be bit-identical after.
    BigInteger bigAcc = TWO_POW_300.add(BigInteger.valueOf(987654321L));
    Object bigAccCon = conInteger(bigAcc);
    BigInteger beforeAcc = conToBig(bigAccCon);
    Fiber f3 = freshFiber();
    Con got3 = BigNatOps.runCountedIntegerLoop(f3, BigNatOps.COUNTED_CMP_GE,
        bigAccCon, new Object[] {modCon, cCon},
        new long[] {0L, rounds, 0L, 0L, 1L}, "", body);
    BigInteger want3 = bigAcc;
    for (int r = 0; r < rounds; r++) {
      BigInteger rr = BigInteger.valueOf(r);
      want3 = want3.add(rr.multiply(rr).add(cval)).mod(mod);
    }
    check(got3 != null && conToBig(got3).equals(want3) && !f3.jvmDirectAbort,
        "counted:detach-parity");
    check(conToBig(bigAccCon).equals(beforeAcc), "counted:detach-source-intact");
    // Zero-trip and fault legs unchanged.
    Fiber f4 = freshFiber();
    Con zeroTrip = BigNatOps.runCountedIntegerLoop(f4, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.valueOf(9)),
        new Object[] {modCon, cCon}, new long[] {5L, 5L, 0L, 0L, 1L}, "", body);
    check(zeroTrip instanceof Con.W1 wz && wz.w0 == 9L, "counted:zero-trip");
    Fiber f5 = freshFiber();
    Con fault = BigNatOps.runCountedIntegerLoop(f5, BigNatOps.COUNTED_CMP_GE,
        conInteger(BigInteger.ZERO),
        new Object[] {conInteger(BigInteger.ZERO), cCon},
        new long[] {0L, 4L, 0L, 0L, 1L}, "", body);
    check(fault == null && f5.jvmDirectAbort, "counted:fault");
  }

  // ------------------------------------------------------------- show parity

  private static void showParity() {
    BigInteger bigV = VAL_4096;
    String ref = bigV.toString();
    Object con = conInteger(bigV);
    // Five 65-limb renders (the factored per-limb divide slice trains
    // past the top-tier threshold on these alone).
    for (int k = 0; k < 5; k++) {
      ByteArray box = BigNatOps.integerToStringBytesBoxed(con);
      check(box != null && box.length() == ref.length(), "show:boxed-length-" + k);
      if (box == null) {
        continue;
      }
      byte[] payload = box.payload();
      String got = new String(payload, 0, box.length(), StandardCharsets.US_ASCII);
      check(got.equals(ref), "show:boxed-digits-" + k);
      byte[] flat = BigNatOps.integerToStringBytes(con);
      check(flat != null && new String(flat, StandardCharsets.US_ASCII).equals(ref),
          "show:flat-digits-" + k);
    }
    // foldByteArrayLinear against a naive byte fold on both legs.
    ByteArray box = BigNatOps.integerToStringBytesBoxed(con);
    check(box != null, "show:fold-box");
    if (box == null) {
      return;
    }
    byte[] payload = box.payload();
    int len = box.length();
    long naiveSum = 0L;
    for (int i = 0; i < len; i++) {
      naiveSum += (payload[i] & 0xFFL) - 48L;
    }
    check(BigNatOps.foldByteArrayLinear(box, 0L, 1L, 1L, -48L) == naiveSum,
        "show:fold-sum");
    check(BigNatOps.foldByteArrayLinear(box, 7L, 1L, 0L, 0L) == 7L,
        "show:fold-identity");
    long naiveHorner = 0L;
    for (int i = 0; i < len; i++) {
      naiveHorner = naiveHorner * 10L + ((payload[i] & 0xFFL) - 48L);
    }
    check(BigNatOps.foldByteArrayLinear(box, 0L, 10L, 1L, -48L) == naiveHorner,
        "show:fold-horner");
    check(BigNatOps.foldByteArrayLinear(box, 0L, 1L, 0L, 1L) == (long) len,
        "show:fold-length");
    ByteArray empty = new ByteArray(0);
    check(BigNatOps.foldByteArrayLinear(empty, 41L, 1L, 1L, -48L) == 41L
        && BigNatOps.foldByteArrayLinear(empty, 41L, 10L, 1L, -48L) == 41L
        && BigNatOps.foldByteArrayLinear(null, 41L, 1L, 1L, -48L) == 41L
        && BigNatOps.foldByteArrayLinear("not-bytes", 41L, 1L, 1L, -48L) == 41L,
        "show:fold-empty-nonbox");
  }

  // ------------------------------------------------------------ tier emission

  private static void collectAppKeys(Expr e, java.util.Set<String> out) {
    Expr cur = e;
    while (cur instanceof TickE t) {
      cur = t.body();
    }
    if (cur instanceof App a) {
      if (a.fun() != null) {
        out.add(a.fun().name());
      }
      return;
    }
    if (cur instanceof OpE || cur instanceof ConE || cur instanceof LitE) {
      return;
    }
    if (cur instanceof CaseE c) {
      collectAppKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectAppKeys(a.rhs(), out);
      }
      return;
    }
    if (cur instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          collectAppKeys(cl.body(), out);
        }
      }
      collectAppKeys(l.body(), out);
    }
  }

  private static int countConE(Expr e) {
    Expr cur = e;
    while (cur instanceof TickE t) {
      cur = t.body();
    }
    if (cur instanceof ConE) {
      return 1;
    }
    if (cur instanceof App || cur instanceof OpE || cur instanceof LitE) {
      return 0;
    }
    if (cur instanceof CaseE c) {
      int n = countConE(c.scrut());
      for (Alt a : c.alts()) {
        n += countConE(a.rhs());
      }
      return n;
    }
    if (cur instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          n += countConE(cl.body());
        }
      }
      return n + countConE(l.body());
    }
    return 0;
  }

  private static boolean hasLiftedBinder(Expr e) {
    Expr cur = e;
    while (cur instanceof TickE t) {
      cur = t.body();
    }
    if (cur instanceof App || cur instanceof OpE || cur instanceof ConE || cur instanceof LitE) {
      return false;
    }
    if (cur instanceof CaseE c) {
      if (c.binder() != null && c.binder().reps() != null
          && c.binder().reps().contains(Rep.LIFTED)) {
        return true;
      }
      if (hasLiftedBinder(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (a.binders() != null) {
          for (Binder b : a.binders()) {
            if (b.reps() != null && b.reps().contains(Rep.LIFTED)) {
              return true;
            }
          }
        }
        if (hasLiftedBinder(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (cur instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().reps() != null && b.binder().reps().contains(Rep.LIFTED)) {
          return true;
        }
        if (b.rhs() instanceof Closure cl) {
          if (cl.args() != null) {
            for (Binder a : cl.args()) {
              if (a.reps() != null && a.reps().contains(Rep.LIFTED)) {
                return true;
              }
            }
          }
          if (cl.body() != null && hasLiftedBinder(cl.body())) {
            return true;
          }
        }
      }
      return hasLiftedBinder(l.body());
    }
    return false;
  }

  private static boolean isSingleIntFormal(Binder b) {
    return b.reps() != null && b.reps().size() == 1
        && b.reps().get(0).kind() == Rep.Kind.INT;
  }

  private static void tierEmission() throws Exception {
    Doc doc = buildTierLoopDoc("runTierSpan");
    JstgVerify.verify(doc);
    OptCtx ctx = new OptCtx(true, 4);
    Doc opt = JstgOpt.run(doc, "default", ctx);
    JstgVerify.verify(opt);
    check(ctx.statsFor(StreamFoldFusionPass.NAME).counters()
        .getOrDefault("rewrote/outline-join-foreign-tile", 0L) >= 1L,
        "tier:fired");
    String text = Writer.write(opt);
    for (String n : new String[] {"sff_jloop", "sff_jtile", "sff_jmid", "sff_jtop"}) {
      check(text.contains(n), "tier:emitted-" + n);
    }
    for (String lit : new String[] {"\"32\"", "\"64\"", "\"1024\"",
        "\"" + (Long.MAX_VALUE - 32L) + "\"",
        "\"" + (Long.MAX_VALUE - 64L) + "\"",
        "\"" + (Long.MAX_VALUE - 1024L) + "\""}) {
      check(text.contains(lit), "tier:literal-" + lit);
    }
    Map<String, Closure> tiers = new LinkedHashMap<>();
    for (Item item : opt.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String n = b.binder().id().name();
          String tier = null;
          for (String t : new String[] {"sff_jloop", "sff_jtile", "sff_jmid", "sff_jtop"}) {
            if (n.equals(t) || n.startsWith(t + "_")) {
              tier = t;
            }
          }
          if (tier != null && b.rhs() instanceof Closure c && c.body() != null) {
            tiers.putIfAbsent(tier, c);
          }
        }
      }
    }
    for (String t : new String[] {"sff_jloop", "sff_jtile", "sff_jmid", "sff_jtop"}) {
      check(tiers.containsKey(t), "tier:closure-" + t);
    }
    if (tiers.size() != 4) {
      return;
    }
    for (Map.Entry<String, Closure> e : tiers.entrySet()) {
      String t = e.getKey();
      Closure c = e.getValue();
      boolean allInt = true;
      for (Binder f : c.args()) {
        allInt &= isSingleIntFormal(f);
      }
      check(allInt, "tier:all-int-formals-" + t);
      check(countConE(c.body()) == 0, "tier:no-cone-" + t);
      check(!hasLiftedBinder(c.body()), "tier:no-lifted-" + t);
    }
    java.util.Set<String> loopApps = new java.util.HashSet<>();
    java.util.Set<String> topApps = new java.util.HashSet<>();
    java.util.Set<String> midApps = new java.util.HashSet<>();
    java.util.Set<String> tileApps = new java.util.HashSet<>();
    collectAppKeys(tiers.get("sff_jloop").body(), loopApps);
    collectAppKeys(tiers.get("sff_jtop").body(), topApps);
    collectAppKeys(tiers.get("sff_jmid").body(), midApps);
    collectAppKeys(tiers.get("sff_jtile").body(), tileApps);
    check(loopApps.contains("sff_jtop") && !loopApps.contains("sff_jtile")
        && !loopApps.contains("sff_jmid"), "tier:chain-loop-top");
    check(topApps.contains("sff_jmid") && topApps.contains("sff_jtop")
        && !topApps.contains("sff_jtile"), "tier:chain-top-mid");
    check(midApps.contains("sff_jtile") && midApps.contains("sff_jmid")
        && !midApps.contains("sff_jtop"), "tier:chain-mid-tile");
    check(tileApps.contains("sff_jtile") && !tileApps.contains("sff_jmid")
        && !tileApps.contains("sff_jtop"), "tier:chain-tile-self");
    OptCtx noneCtx = new OptCtx(true, 4);
    Doc none = JstgOpt.run(doc, "none", noneCtx);
    JstgVerify.verify(none);
    String noneText = Writer.write(none);
    check(!noneText.contains("sff_jtile") && !noneText.contains("sff_jmid")
        && !noneText.contains("sff_jtop"), "tier:untiled-oracle-clean");
  }

  // --------------------------------------------- synthetic foreign loop doc

  private static int ordSeq;

  private static Ident locId(String name) {
    int o = ordSeq++;
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", o);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, o);
  }

  private static Ident sloId(String mod, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", mod);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "w34at");
    return new Ident(Json.render(m), "binding", "w34at", mod, "v", name, null, -1);
  }

  private static Ident wCon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", name, null, -1);
  }

  private static Ident wTy(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "t");
    m.put("ty", "tycon");
    return new Ident(Json.render(m), "tycon", "ghc-internal",
        "GHC.Internal.Types", "t", name, null, -1);
  }

  private static Lit intL(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt(Rep rep) {
    return new AltType("prim", 0, null, rep);
  }

  private static Ident mksoloId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", "MkSolo#");
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", "MkSolo#", null, -1);
  }

  private static Ident voidTokId() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "void#");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Prim",
        "v", "void#", null, -1);
  }

  /**
   * Synthetic counted loop in the exact frontend join shape (mirrors the
   * Wave 34L span kernel): a {@code let-no-escape} join exit plus a
   * self-recursive counter worker whose step sequences one
   * {@code getNumberOfProcessors} foreign call through a {@code multi} case
   * over {@code MkSolo#}.
   */
  private static Doc buildTierLoopDoc(String entry) {
    ordSeq = 0;
    String sm = "W34AT";
    String su = "w34at";
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(mksoloId().key(),
        new Constructor(mksoloId(), wTy("Solo#"), 1, 1, null, "tuple"));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(wTy("Solo#").key(),
        new TyConEntry(wTy("Solo#"), List.of(mksoloId()), List.of(1)));
    Map<String, External> exts = new LinkedHashMap<>();
    Ident voidTok = voidTokId();
    exts.put(voidTok.key(),
        new External(voidTok, 0, "absent", "other", List.of(), false));
    Ident jId = locId("j");
    Ident goId = locId("go");
    Ident pId = locId("r");
    Ident idxId = locId("idx");
    Ident accId = locId("acc");
    Ident bndId = locId("bound");
    Ident loId = locId("lo");
    Ident hiId = locId("hi");
    Ident wH = locId("wh");
    Ident wF = locId("wf");
    Ident w32 = locId("w32");
    Ident wW = locId("w1");
    Ident vV = locId("v");
    Ident accP = locId("accp");
    Ident idxP = locId("idxp");
    Expr stepTail = new App(goId,
        List.of(new VarArg(idxP), new VarArg(accP), new VarArg(bndId)));
    Expr bumpIdx = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(idxId), new LitArg(intL("1"))),
            List.of(Rep.INT), null),
        new Binder(idxP, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), stepTail)));
    Expr bumpAcc = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(accId), new VarArg(vV)),
            List.of(Rep.INT), null),
        new Binder(accP, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), bumpIdx)));
    Expr getV = new CaseE(
        new OpE(primop("word2Int#"), List.of(new VarArg(wW)),
            List.of(Rep.INT), null),
        new Binder(vV, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), bumpAcc)));
    Expr getW = new CaseE(
        new OpE(primop("word32ToWord#"), List.of(new VarArg(w32)),
            List.of(Rep.WORD), null),
        new Binder(wW, List.of(Rep.WORD), false), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), getV)));
    Op gnp = new Op("foreign", "getNumberOfProcessors", null,
        "ccall", "unsafe", "static", true);
    Expr stepInner = new CaseE(
        new OpE(gnp, List.of(new VarArg(voidTok)), List.of(Rep.WORD32), null),
        new Binder(wF, List.of(Rep.WORD32), false),
        new AltType("multi", 1, null, null),
        List.of(new Alt("data", mksoloId(), null,
            List.of(new Binder(w32, List.of(Rep.WORD32), false)), getW)));
    Expr header = new CaseE(
        new OpE(primop(">=#"),
            List.of(new VarArg(idxId), new VarArg(bndId)),
            List.of(Rep.INT), null),
        new Binder(wH, List.of(Rep.INT), false), primAlt(Rep.INT),
        List.of(
            new Alt("default", null, null, List.of(), stepInner),
            new Alt("lit", null, intL("1"), List.of(),
                new App(jId, List.of(new VarArg(accId))))));
    Closure jCl = new Closure("jumped-to", "none", List.of(),
        List.of(new Binder(pId, List.of(Rep.INT), false)),
        new App(pId, List.of()), List.of(Rep.INT), false);
    Closure goCl = new Closure("jumped-to", "none", List.of(goId, jId),
        List.of(new Binder(idxId, List.of(Rep.INT), false),
            new Binder(accId, List.of(Rep.INT), false),
            new Binder(bndId, List.of(Rep.INT), false)),
        header, List.of(Rep.INT), false);
    Expr callGo = new App(goId, List.of(new VarArg(loId),
        new LitArg(intL("0")), new VarArg(hiId)));
    Expr runBody = new LetE(true, false,
        List.of(new Bind(new Binder(jId, List.of(Rep.LIFTED), false), jCl)),
        new LetE(true, true,
            List.of(new Bind(new Binder(goId, List.of(Rep.LIFTED), false), goCl)),
            callGo));
    Bind runBind = new Bind(
        new Binder(sloId(sm, entry), List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(loId, List.of(Rep.INT), false),
                new Binder(hiId, List.of(Rep.INT), false)),
            runBody, List.of(Rep.INT), false));
    return new Doc(su, sm, List.of(), List.of(new BindGroup(false, List.of(runBind))),
        ctors, tycons, exts,
        new Interface("34a70000000000000000000000000034", Map.of()));
  }
}
