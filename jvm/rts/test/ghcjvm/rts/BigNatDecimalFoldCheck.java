// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
/**
 * Behavioral triad (INV-QUAL-007) for {@link BigNatOps#tryDecimalFoldBytes},
 * {@link BigNatOps#commitDecimalFold(Fiber,int,int,Info,Info,Info)} and
 * {@link BigNatOps#commitUnboxedDecimalFold(Fiber,int,int,Info,Info)}.
 * Regression: pre-fix base lacks the methods (link failure); its boxed
 * commit charged synthetic fixed rows regardless of the linked descriptors,
 * and a split commit would debit/charge partially on refusal. The unboxed
 * fold returns {@code Int#} directly, so no {@code I#} box is charged.
 * Positive (+): BigInteger oracle bytes at prec 0/6/7 and long edges,
 * 127-limb cap, narrow one-limb {@code IP}/{@code IN}, indirection, fresh
 * buffers, exact fuel {@code length*stepFuel+1} and boxed/unboxed charges
 * {@code length*(cons+character[+intBox] chargeBytes)} from the supplied
 * linked descriptors. Negative (-): gated/low-fuel fibers, unevaluated/
 * invalid/mismatched/non-canonical/128-limb inputs, spoofed or aliased
 * descriptors, nonsemantic/malformed/missing/swapped/aliased commit
 * descriptors (including a null boxed {@code intBox}), wide backings over
 * {@code ghcjvm.bignat.showMaxBytes}, and bad length/stepFuel/fuel all
 * refuse pristine.
 * Run (both JVMs):
 * {@code java -Dghcjvm.fastRuntime=true -cp <rts>:<rts-test> ghcjvm.rts.BigNatDecimalFoldCheck},
 * the same without the property for the slow-mode decline, and the same
 * with {@code -Dghcjvm.bignat.showMaxBytes=8} (wide previews over one
 * limb refuse; narrow {@code IS} and one-limb {@code IP}/{@code IN}
 * still admit).
 */
public final class BigNatDecimalFoldCheck {
  private BigNatDecimalFoldCheck() {}
  private static int failures;
  private static final Object SENT0 = new Object();
  private static final Object SENT1 = new Object();
  private static final Info IS = Info.constructor("IS", 1, new byte[]{Abi.REP_INT}, new String[]{"int"});
  private static final Info IP = Info.constructor("IP", 2, new byte[]{Abi.REP_REF}, new String[]{"unlifted"});
  private static final Info IN = Info.constructor("IN", 3, new byte[]{Abi.REP_REF}, new String[]{"unlifted"});
  private static final Info CHAR = Info.constructor("C#", 1, new byte[]{Abi.REP_WORD}, new String[]{"word"});
  private static final Info CONS = Info.constructor(":", 2, new byte[]{Abi.REP_REF, Abi.REP_REF}, new String[]{"lifted", "lifted"});
  private static final Info INTY = Info.constructor("I#", 1, new byte[]{Abi.REP_INT}, new String[]{"int"});
  private static void check(String name, boolean ok) {
    if (!ok) { failures++; System.out.println("FAIL " + name); }
  }
  private static Fiber fiber(long fuel) { return fiber(fuel, false); }
  private static Fiber fiber(long fuel, boolean checking) {
    // Ctor requires positive fuel; stage the exact (possibly zero) value.
    Fiber f = new Fiber(Math.max(1L, fuel), 1000, checking);
    f.fuel = fuel;
    f.r[0] = SENT0; f.r[1] = SENT1; f.w[0] = 12345L;
    return f;
  }
  private static void pristine(String name, Fiber f, long fuel, long counter) {
    check(name + " r0", f.r[0] == SENT0);
    check(name + " r1", f.r[1] == SENT1);
    check(name + " w0", f.w[0] == 12345L);
    check(name + " fuel", f.fuel == fuel);
    check(name + " counter", AllocationCounterOps.readCurrent(f) == counter);
  }
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "fold-neverrun");
    Info entry() { return self; }
    @Override public int run(int label, Fiber f) { throw new AssertionError("thunk entered"); }
    @Override public Info info(int label) { throw new AssertionError("thunk info read"); }
  }
  private static Thunk unevaluated() { return new Thunk(new NeverRun().entry()); }
  private static Thunk indirection(Object v) { Thunk t = unevaluated(); t.publish(v); return t; }
  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) return new Con.W1(IS, v.longValue());
    return v.signum() >= 0 ? new Con.R1(IP, BigNatOps.fromBigInteger(v))
        : new Con.R1(IN, BigNatOps.fromBigInteger(v.negate()));
  }
  private static Object wide(long[] limbs, Info info) {
    return new Con.R1(info, ByteArray.wrapWords(limbs, limbs.length << 3));
  }
  private static long[] patterned(int n, long seed) {
    long[] la = new long[n];
    for (int i = 0; i < n; i++) {
      long x = seed * 0x9E3779B97F4A7C15L + (long) i * 0xBF58476D1CE4E5B9L;
      x ^= x >>> 29; x *= 0xBF58476D1CE4E5B9L; la[i] = x | 1L;
    }
    return la;
  }
  private static String wantShow(BigInteger v, long p) {
    String s = v.toString();
    return v.signum() < 0 && p > 6 ? "(" + s + ")" : s;
  }
  private static String ascii(byte[] b) { return new String(b, StandardCharsets.ISO_8859_1); }
  private static void previewOk(String label, long p, Object n, String want) {
    Fiber f = fiber(100000);
    byte[] b = BigNatOps.tryDecimalFoldBytes(f, p, n, IS, IP, IN);
    check(label + " bytes", b != null && ascii(b).equals(want));
    pristine(label, f, 100000L, 0L);
    if (b != null && b.length > 0) {
      b[0] = (byte) '?';
      byte[] again = BigNatOps.tryDecimalFoldBytes(fiber(100000), p, n, IS, IP, IN);
      check(label + " fresh", again != null && again != b && ascii(again).equals(want));
    }
  }
  private static void previewRefuse(String label, Fiber f, long p, Object n, Info is, Info ip, Info in) {
    long fuel = f.fuel; long counter = AllocationCounterOps.readCurrent(f);
    check(label + " refuses", BigNatOps.tryDecimalFoldBytes(f, p, n, is, ip, in) == null);
    pristine(label, f, fuel, counter);
  }
  private static void previewRefuse(String label, long p, Object n) {
    previewRefuse(label, fiber(100000), p, n, IS, IP, IN);
  }
  private static void commitRefuse(String label, Fiber f, int length, int stepFuel) {
    commitRefuse(label, f, length, stepFuel, CONS, CHAR, INTY);
  }
  private static void commitRefuse(String label, Fiber f, int length, int stepFuel,
      Info cons, Info character, Info intBox) {
    long fuel = f.fuel; long counter = AllocationCounterOps.readCurrent(f);
    check(label + " refuses", !BigNatOps.commitDecimalFold(f, length, stepFuel, cons, character, intBox));
    pristine(label, f, fuel, counter);
  }
  private static void commitOk(String label, int length, int stepFuel, long fuel) {
    commitOk(label, length, stepFuel, fuel, CONS, CHAR, INTY);
  }
  private static void commitOk(String label, int length, int stepFuel, long fuel,
      Info cons, Info character, Info intBox) {
    Fiber f = fiber(fuel);
    long cost = (long) length * (long) stepFuel + 1L;
    long perStep = cons.chargeBytes + character.chargeBytes + intBox.chargeBytes;
    check(label + " commits", BigNatOps.commitDecimalFold(f, length, stepFuel, cons, character, intBox));
    check(label + " fuel", f.fuel == fuel - cost);
    check(label + " counter", AllocationCounterOps.readCurrent(f) == -(long) length * perStep);
    check(label + " regs", f.r[0] == SENT0 && f.r[1] == SENT1 && f.w[0] == 12345L);
  }
  private static void unboxedCommitOk(String label, int length, int stepFuel, long fuel) {
    unboxedCommitOk(label, length, stepFuel, fuel, CONS, CHAR);
  }
  private static void unboxedCommitOk(String label, int length, int stepFuel, long fuel,
      Info cons, Info character) {
    Fiber f = fiber(fuel);
    long cost = (long) length * (long) stepFuel + 1L;
    long perStep = cons.chargeBytes + character.chargeBytes;
    check(label + " commits", BigNatOps.commitUnboxedDecimalFold(f, length, stepFuel, cons, character));
    check(label + " fuel", f.fuel == fuel - cost);
    check(label + " counter", AllocationCounterOps.readCurrent(f) == -(long) length * perStep);
    check(label + " regs", f.r[0] == SENT0 && f.r[1] == SENT1 && f.w[0] == 12345L);
  }
  private static void unboxedCommitRefuse(String label, Fiber f, int length, int stepFuel) {
    unboxedCommitRefuse(label, f, length, stepFuel, CONS, CHAR);
  }
  private static void unboxedCommitRefuse(String label, Fiber f, int length, int stepFuel,
      Info cons, Info character) {
    long fuel = f.fuel; long counter = AllocationCounterOps.readCurrent(f);
    check(label + " refuses", !BigNatOps.commitUnboxedDecimalFold(f, length, stepFuel, cons, character));
    pristine(label, f, fuel, counter);
  }
  // Configured producer byte cap, read the same way BigNatOps reads it.
  private static final int SHOW_MAX = Integer.getInteger("ghcjvm.bignat.showMaxBytes", 2048);
  // Wide preview admits iff its logical backing bytes fit the configured cap.
  private static boolean wideAdmits(int limbs) { return (limbs << 3) <= SHOW_MAX; }
  private static void previewWide(String label, long p, Object n, String want, int limbs) {
    if (wideAdmits(limbs)) {
      previewOk(label, p, n, want);
    } else {
      previewRefuse(label, p, n);
    }
  }
  private static void gatedRefusals(Object ok) {
    Fiber limit = fiber(100000); limit.allocLimitEnabled = true;
    previewRefuse("preview alloc-limit", limit, 0L, ok, IS, IP, IN);
    commitRefuse("commit alloc-limit", limit, 3, 2);
    unboxedCommitRefuse("unboxed alloc-limit", limit, 3, 2);
    check("alloc-limit remains", limit.allocLimitEnabled);
    Fiber stepping = fiber(100000); stepping.debugStepping = true;
    previewRefuse("preview stepping", stepping, 0L, ok, IS, IP, IN);
    commitRefuse("commit stepping", stepping, 3, 2);
    unboxedCommitRefuse("unboxed stepping", stepping, 3, 2);
    Fiber poll = fiber(100000); poll.pollFlags = 1;
    previewRefuse("preview poll", poll, 0L, ok, IS, IP, IN);
    check("preview poll remains", poll.pollFlags == 1);
    commitRefuse("commit poll", poll, 3, 2);
    unboxedCommitRefuse("unboxed poll", poll, 3, 2);
    check("commit poll remains", poll.pollFlags == 1);
    Fiber raised = fiber(100000); raised.raised = new HsException(HsException.USER, new Object());
    previewRefuse("preview raised", raised, 0L, ok, IS, IP, IN);
    commitRefuse("commit raised", raised, 3, 2);
    unboxedCommitRefuse("unboxed raised", raised, 3, 2);
    previewRefuse("preview checking", fiber(100000, true), 0L, ok, IS, IP, IN);
    commitRefuse("commit checking", fiber(100000, true), 3, 2);
    unboxedCommitRefuse("unboxed checking", fiber(100000, true), 3, 2);
    Fiber sched = Fiber.newScheduledFiber(100000, 1000, false);
    check("preview unmounted refuses", BigNatOps.tryDecimalFoldBytes(sched, 0L, ok, IS, IP, IN) == null);
    check("commit unmounted refuses", !BigNatOps.commitDecimalFold(sched, 3, 2, CONS, CHAR, INTY));
    check("unboxed unmounted refuses", !BigNatOps.commitUnboxedDecimalFold(sched, 3, 2, CONS, CHAR));
    check("null fiber preview", BigNatOps.tryDecimalFoldBytes(null, 0L, ok, IS, IP, IN) == null);
    check("null fiber commit", !BigNatOps.commitDecimalFold(null, 3, 2, CONS, CHAR, INTY));
    check("null fiber unboxed", !BigNatOps.commitUnboxedDecimalFold(null, 3, 2, CONS, CHAR));
  }
  public static void main(String[] args) {
    Object okSmall = new Con.W1(IS, 12345L);
    if (!Boolean.getBoolean("ghcjvm.fastRuntime") && !Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      previewRefuse("slow preview", 0L, okSmall);
      commitRefuse("slow commit", fiber(100000), 5, 3);
      unboxedCommitRefuse("slow unboxed", fiber(100000), 5, 3);
      gatedRefusals(okSmall);
      if (failures != 0) throw new AssertionError("BigNatDecimalFoldCheck: " + failures);
      System.out.println("BigNatDecimalFoldCheck: all probes passed (fastRuntime-false mode)");
      return;
    }
    // (+) oracle bytes across shapes/precedences; preview pristine and fresh.
    BigInteger[] vals = {BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
      BigInteger.valueOf(42), BigInteger.valueOf(-42), BigInteger.valueOf(Long.MAX_VALUE),
      BigInteger.valueOf(Long.MIN_VALUE), BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(12345)),
      BigInteger.ONE.shiftLeft(70).add(BigInteger.valueOf(12345)).negate(),
      BigInteger.TEN.pow(40).add(BigInteger.valueOf(12345)),
      BigInteger.TEN.pow(40).add(BigInteger.valueOf(12345)).negate()};
    for (BigInteger v : vals) {
      int limbs = v.signum() == 0 ? 0 : (v.bitLength() + 63) / 64;
      for (long p : new long[]{0L, 6L, 7L}) {
        if (v.bitLength() <= 63) {
          previewOk("val-" + v + "-p" + p, p, conInteger(v), wantShow(v, p));
        } else {
          previewWide("val-" + v + "-p" + p, p, conInteger(v), wantShow(v, p), limbs);
        }
      }
    }
    for (long p : new long[]{7L, (1L << 32) + 6, 1L << 32, Long.MAX_VALUE}) {
      previewOk("prec-paren-" + p, p, new Con.W1(IS, -42L), "(-42)");
    }
    for (long p : new long[]{-1L, Long.MIN_VALUE, -(1L << 32)}) {
      previewOk("prec-plain-" + p, p, new Con.W1(IS, -42L), "-42");
    }
    ByteArray ba16 = ByteArray.wrapWords(patterned(16, 9001L), 16 << 3);
    BigInteger v16 = BigNatOps.toBigInteger(ba16);
    previewWide("limbs16-ip", 0L, new Con.R1(IP, ba16), wantShow(v16, 0L), 16);
    previewWide("limbs16-in", 7L, new Con.R1(IN, ba16), wantShow(v16.negate(), 7L), 16);
    // (+) narrow one-limb IP/IN admit (8 bytes fits even showMaxBytes=8),
    // negative narrow IN parenthesizes at prec>6 like the producer.
    {
      long limb = 0x8000000000000001L;
      BigInteger narrow = BigNatOps.toBigInteger(ByteArray.wrapWords(new long[]{limb}, 8));
      previewWide("narrow-ip", 0L, wide(new long[]{limb}, IP), wantShow(narrow, 0L), 1);
      previewWide("narrow-in", 7L, wide(new long[]{limb}, IN), wantShow(narrow.negate(), 7L), 1);
      previewWide("narrow-in-p6", 6L, wide(new long[]{limb}, IN), wantShow(narrow.negate(), 6L), 1);
    }
    previewOk("indirection", 0L, indirection(new Con.W1(IS, 5L)), "5");
    // (+) returned buffer is private: later input mutation cannot move it.
    {
      ByteArray ba = ByteArray.wrapWords(new long[]{12345L, 678L}, 16);
      byte[] b = BigNatOps.tryDecimalFoldBytes(fiber(100000), 0L, new Con.R1(IP, ba), IS, IP, IN);
      if (wideAdmits(2)) {
        String before = b == null ? null : ascii(b);
        ba.writeInt64(0, 999L);
        check("buffer independent", before != null && ascii(b).equals(before));
      } else {
        check("buffer capped refuses", b == null);
      }
    }
    for (int n : new int[]{17, 31, 32, 63, 64, 65, 95, 126, 127}) {
      BigInteger value = BigInteger.ONE.shiftLeft(n * 64).subtract(BigInteger.ONE);
      for (BigInteger v : new BigInteger[]{value, value.negate()}) {
        previewWide("serial-boundary-" + n, 7L, conInteger(v), wantShow(v, 7L), n);
      }
    }
    commitOk("commit-max-serial-length", 2450, 1, 2451L);
    // (+) commit boundaries: exact fuel, max length/stepFuel in long, once only.
    commitOk("commit-1x1", 1, 1, 2L);
    commitOk("commit-5x3", 5, 3, 1000L);
    commitOk("commit-5x3-exact", 5, 3, 16L);
    commitOk("commit-312x1", 312, 1, 313L);
    commitOk("commit-312x2-exact", 312, 2, 625L);
    commitOk("commit-max-step", 2450, Integer.MAX_VALUE, 2450L * Integer.MAX_VALUE + 1L);
    // (+) charge is read from the supplied linked descriptors themselves:
    // fresh exact-shape rows (not the statics above) commit and bill
    // exactly length * (their chargeBytes sum).
    {
      Info liCons = Info.constructor(":", 2, new byte[]{Abi.REP_REF, Abi.REP_REF},
          new String[]{"lifted", "lifted"});
      Info liChar = Info.constructor("C#", 1, new byte[]{Abi.REP_WORD}, new String[]{"word"});
      Info liInt = Info.constructor("I#", 1, new byte[]{Abi.REP_INT}, new String[]{"int"});
      commitOk("commit-linked-fresh", 7, 2, 1000L, liCons, liChar, liInt);
    }
    {
      Fiber f = fiber(16);
      check("commit-once first", BigNatOps.commitDecimalFold(f, 5, 3, CONS, CHAR, INTY));
      long counter = AllocationCounterOps.readCurrent(f);
      check("commit-once second refuses", !BigNatOps.commitDecimalFold(f, 5, 3, CONS, CHAR, INTY));
      check("commit-once pristine", f.fuel == 0L && AllocationCounterOps.readCurrent(f) == counter);
    }
    // (+) unboxed: same gate/fuel, charge excludes any Int box.
    unboxedCommitOk("unboxed-max-serial-length", 2450, 1, 2451L);
    unboxedCommitOk("unboxed-1x1", 1, 1, 2L);
    unboxedCommitOk("unboxed-5x3-exact", 5, 3, 16L);
    unboxedCommitOk("unboxed-max-step", 2450, Integer.MAX_VALUE, 2450L * Integer.MAX_VALUE + 1L);
    {
      Info liCons = Info.constructor(":", 2, new byte[]{Abi.REP_REF, Abi.REP_REF},
          new String[]{"lifted", "lifted"});
      Info liChar = Info.constructor("C#", 1, new byte[]{Abi.REP_WORD}, new String[]{"word"});
      unboxedCommitOk("unboxed-linked-fresh", 7, 2, 1000L, liCons, liChar);
      Fiber f = fiber(16);
      check("unboxed-once first", BigNatOps.commitUnboxedDecimalFold(f, 5, 3, CONS, CHAR));
      long counter = AllocationCounterOps.readCurrent(f);
      check("unboxed-once counter-no-intbox",
          counter == -5L * (CONS.chargeBytes + CHAR.chargeBytes));
      check("unboxed-once second refuses", !BigNatOps.commitUnboxedDecimalFold(f, 5, 3, CONS, CHAR));
      check("unboxed-once pristine", f.fuel == 0L && AllocationCounterOps.readCurrent(f) == counter);
    }
    // (-) preview refusals: fuel minimum is length+1, then shape/info/gate.
    previewRefuse("preview fuel0", fiber(0), 0L, okSmall, IS, IP, IN);
    previewRefuse("preview fuel1", fiber(1), 0L, okSmall, IS, IP, IN);
    previewRefuse("preview fuel-len", fiber(5), 0L, okSmall, IS, IP, IN);
    {
      Fiber f = fiber(6);
      check("preview fuel-len+1 admits", BigNatOps.tryDecimalFoldBytes(f, 0L, okSmall, IS, IP, IN) != null);
      pristine("preview fuel-len+1", f, 6L, 0L);
    }
    Thunk held = unevaluated();
    previewRefuse("preview unevaluated", 0L, held);
    check("preview thunk lazy", held.stateAcquire() == Thunk.UNEVALUATED);
    previewRefuse("preview null-n", 0L, null);
    previewRefuse("preview object-n", 0L, new Object());
    previewRefuse("preview null-info-w1", 0L, new Con.W1(null, 7L));
    previewRefuse("preview w1-ip-info", 0L, new Con.W1(IP, 7L));
    previewRefuse("preview r1-is-info", 0L, wide(new long[]{7L}, IS));
    previewRefuse("preview spoof-is", fiber(100000), 0L, new Con.W1(IP, 7L), IP, IP, IN);
    previewRefuse("preview spoof-ip", fiber(100000), 0L, wide(new long[]{7L}, IS), IS, IS, IN);
    previewRefuse("preview spoof-in", fiber(100000), 0L, wide(new long[]{7L}, IP), IS, IP, IP);
    previewRefuse("preview null-is-param", fiber(100000), 0L, okSmall, null, IP, IN);
    previewRefuse("preview null-ip-in", fiber(100000), 0L, wide(new long[]{7L}, IP), IS, null, null);
    // (-) alias negatives: one descriptor in two slots, swapped wide pair,
    // and non-canonical shapes must refuse even when identity matches.
    previewRefuse("preview alias-is-ip", fiber(100000), 0L, okSmall, IS, IS, IN);
    previewRefuse("preview alias-is-in", fiber(100000), 0L, okSmall, IS, IP, IS);
    previewRefuse("preview alias-ip-in", fiber(100000), 0L, wide(new long[]{7L}, IN), IS, IP, IP);
    previewRefuse("preview alias-all", fiber(100000), 0L, okSmall, IS, IS, IS);
    previewRefuse("preview swapped-ip-in", fiber(100000), 0L, wide(new long[]{7L}, IN), IS, IN, IP);
    Info bogusIs = Info.constructor("IS", 1, new byte[]{Abi.REP_REF}, new String[]{"unlifted"});
    previewRefuse("preview bogus-is-shape", fiber(100000), 0L, new Con.W1(bogusIs, 7L), bogusIs, IP, IN);
    Info bogusIp = Info.constructor("IP", 7, new byte[]{Abi.REP_REF}, new String[]{"unlifted"});
    previewRefuse("preview bogus-ip-tag", fiber(100000), 0L, wide(new long[]{7L}, bogusIp), IS, bogusIp, IN);
    previewRefuse("preview limbs128", 0L, wide(patterned(128, 4242L), IP));
    previewRefuse("preview limbs128-in", 0L, wide(patterned(128, 4242L), IN));
    previewRefuse("preview padded", 0L, wide(new long[]{5L, 0L}, IP));
    previewRefuse("preview zero-wide", 0L, new Con.R1(IP, new ByteArray(0)));
    previewRefuse("preview ragged", 0L, new Con.R1(IP, new ByteArray(12)));
    Info foreign = Info.constructor("Other", 2, new byte[]{Abi.REP_REF}, new String[]{"unlifted"});
    previewRefuse("preview foreign", 0L, wide(new long[]{1L, 1L}, foreign));
    gatedRefusals(okSmall);
    // (-) commit refusals: bad length/stepFuel, fuel cost-1 (incl. long edge).
    commitRefuse("commit len0", fiber(100000), 0, 1);
    commitRefuse("commit len-neg", fiber(100000), -1, 1);
    commitRefuse("commit len2451", fiber(100000), 2451, 1);
    commitRefuse("commit step0", fiber(100000), 5, 0);
    commitRefuse("commit step-neg", fiber(100000), 5, -3);
    commitRefuse("commit fuel-cost-1", fiber(15), 5, 3);
    commitRefuse("commit max-step-cost-1", fiber(2450L * Integer.MAX_VALUE), 2450, Integer.MAX_VALUE);
    commitRefuse("commit len2451-max-step", fiber(Long.MAX_VALUE), 2451, Integer.MAX_VALUE);
    unboxedCommitRefuse("unboxed len0", fiber(100000), 0, 1);
    unboxedCommitRefuse("unboxed len-neg", fiber(100000), -1, 1);
    unboxedCommitRefuse("unboxed len2451", fiber(100000), 2451, 1);
    unboxedCommitRefuse("unboxed step0", fiber(100000), 5, 0);
    unboxedCommitRefuse("unboxed step-neg", fiber(100000), 5, -3);
    unboxedCommitRefuse("unboxed fuel-cost-1", fiber(15), 5, 3);
    unboxedCommitRefuse("unboxed max-step-cost-1", fiber(2450L * Integer.MAX_VALUE), 2450, Integer.MAX_VALUE);
    unboxedCommitRefuse("unboxed len2451-max-step", fiber(Long.MAX_VALUE), 2451, Integer.MAX_VALUE);
    // (-) linked-descriptor negatives: a nonsemantic row charges 0/char
    // eagerly, so every malformed/missing/swapped/aliased row refuses
    // pristine instead of committing at any synthetic charge.
    Info noSemCons = Info.constructor(":", 2, new byte[]{Abi.REP_REF, Abi.REP_REF});
    Info noSemChar = Info.constructor("C#", 1, new byte[]{Abi.REP_WORD});
    Info noSemInt = Info.constructor("I#", 1, new byte[]{Abi.REP_INT});
    commitRefuse("commit nonsem-cons", fiber(100000), 5, 3, noSemCons, CHAR, INTY);
    commitRefuse("commit nonsem-char", fiber(100000), 5, 3, CONS, noSemChar, INTY);
    commitRefuse("commit nonsem-int", fiber(100000), 5, 3, CONS, CHAR, noSemInt);
    commitRefuse("commit nonsem-all", fiber(100000), 5, 3, noSemCons, noSemChar, noSemInt);
    commitRefuse("commit null-cons", fiber(100000), 5, 3, null, CHAR, INTY);
    commitRefuse("commit null-char", fiber(100000), 5, 3, CONS, null, INTY);
    commitRefuse("commit null-int", fiber(100000), 5, 3, CONS, CHAR, null);
    commitRefuse("commit alias-cons-char", fiber(100000), 5, 3, CONS, CONS, INTY);
    commitRefuse("commit alias-char-int", fiber(100000), 5, 3, CONS, CHAR, CHAR);
    commitRefuse("commit alias-cons-int", fiber(100000), 5, 3, CONS, CHAR, CONS);
    commitRefuse("commit swapped-char-int", fiber(100000), 5, 3, CONS, INTY, CHAR);
    commitRefuse("commit swapped-cons-char", fiber(100000), 5, 3, CHAR, CONS, INTY);
    Info badConsTag = Info.constructor(":", 1, new byte[]{Abi.REP_REF, Abi.REP_REF},
        new String[]{"lifted", "lifted"});
    commitRefuse("commit bad-cons-tag", fiber(100000), 5, 3, badConsTag, CHAR, INTY);
    Info badConsLane = Info.constructor(":", 2, new byte[]{Abi.REP_REF, Abi.REP_WORD},
        new String[]{"lifted", "word"});
    commitRefuse("commit bad-cons-lane", fiber(100000), 5, 3, badConsLane, CHAR, INTY);
    Info badConsSem = Info.constructor(":", 2, new byte[]{Abi.REP_REF, Abi.REP_REF},
        new String[]{"lifted", "unlifted"});
    commitRefuse("commit bad-cons-sem", fiber(100000), 5, 3, badConsSem, CHAR, INTY);
    Info badCharLane = Info.constructor("C#", 1, new byte[]{Abi.REP_INT}, new String[]{"word"});
    commitRefuse("commit bad-char-lane", fiber(100000), 5, 3, CONS, badCharLane, INTY);
    Info badCharSem = Info.constructor("C#", 1, new byte[]{Abi.REP_WORD}, new String[]{"int"});
    commitRefuse("commit bad-char-sem", fiber(100000), 5, 3, CONS, badCharSem, INTY);
    Info badIntLane = Info.constructor("I#", 1, new byte[]{Abi.REP_WORD}, new String[]{"int"});
    commitRefuse("commit bad-int-lane", fiber(100000), 5, 3, CONS, CHAR, badIntLane);
    Info badIntSem = Info.constructor("I#", 1, new byte[]{Abi.REP_INT}, new String[]{"word"});
    commitRefuse("commit bad-int-sem", fiber(100000), 5, 3, CONS, CHAR, badIntSem);
    Info badIntTag = Info.constructor("I#", 2, new byte[]{Abi.REP_INT}, new String[]{"int"});
    commitRefuse("commit bad-int-tag", fiber(100000), 5, 3, CONS, CHAR, badIntTag);
    unboxedCommitRefuse("unboxed nonsem-cons", fiber(100000), 5, 3, noSemCons, CHAR);
    unboxedCommitRefuse("unboxed nonsem-char", fiber(100000), 5, 3, CONS, noSemChar);
    unboxedCommitRefuse("unboxed null-cons", fiber(100000), 5, 3, null, CHAR);
    unboxedCommitRefuse("unboxed null-char", fiber(100000), 5, 3, CONS, null);
    unboxedCommitRefuse("unboxed alias-cons-char", fiber(100000), 5, 3, CONS, CONS);
    unboxedCommitRefuse("unboxed swapped", fiber(100000), 5, 3, CHAR, CONS);
    unboxedCommitRefuse("unboxed bad-cons-tag", fiber(100000), 5, 3, badConsTag, CHAR);
    unboxedCommitRefuse("unboxed bad-cons-lane", fiber(100000), 5, 3, badConsLane, CHAR);
    unboxedCommitRefuse("unboxed bad-cons-sem", fiber(100000), 5, 3, badConsSem, CHAR);
    unboxedCommitRefuse("unboxed bad-char-lane", fiber(100000), 5, 3, CONS, badCharLane);
    unboxedCommitRefuse("unboxed bad-char-sem", fiber(100000), 5, 3, CONS, badCharSem);
    // (-) lowered-cap wide previews refuse pristine (active with
    // -Dghcjvm.bignat.showMaxBytes=8; at the default cap these shapes are
    // the admitted positives above).
    if (!wideAdmits(2)) {
      previewRefuse("preview wide-over-showmax", 0L, wide(patterned(2, 777L), IP));
      previewRefuse("preview wide-over-showmax-in", 7L, wide(patterned(2, 778L), IN));
    }
    if (failures != 0) throw new AssertionError("BigNatDecimalFoldCheck: " + failures);
    System.out.println("BigNatDecimalFoldCheck: all probes passed");
  }
}
