// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 34Q checks: bytestring {@code pack} / {@code index} fast paths follow
 * evaluated values behind thunk indirections instead of declining.
 *
 * <p>Covers {@link ByteStringPackOps#tryPackShort} (both the counted and the
 * {@code unsafePackLenBytes} length-box shapes, boxed and unpacked
 * {@code BS}) and {@link ByteStringOps#tryIndexByte} behind the allowlisted
 * {@link ThreadObserveOps#byteStringIndexEvaluated} entry: evaluated spines
 * and operands hit, published-indirection spines/operands (as left behind
 * by an outer forcing pass such as {@code length}) still hit, and genuinely
 * unevaluated thunks, length mismatches, over-cap packs, and out-of-range
 * indexes decline fail-closed with registers untouched.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.Wave34QBytePackCheck}.
 */
public final class Wave34QBytePackCheck {
  private Wave34QBytePackCheck() {}

  private static final java.util.List<String> FAILURES = new java.util.ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ---------------------------------------------------------- fixtures

  private static Info consInfo() {
    return Info.constructor(
        "GHC.Internal.Types.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info nilInfo() {
    return Info.constructor("GHC.Internal.Types.[]", 1, new byte[0]);
  }

  private static Info w8Info() {
    return Info.constructor("GHC.Word.W8#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info intInfo() {
    return Info.constructor("GHC.Types.I#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info bsInfo() {
    return Info.constructor(
        "Data.ByteString.Internal.Type.BS",
        1,
        new byte[] {Abi.REP_REF, Abi.REP_WORD});
  }

  private static Info fptrInfo() {
    return Info.constructor(
        "GHC.ForeignPtr.ForeignPtr", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info plainInfo() {
    return Info.constructor("GHC.ForeignPtr.PlainPtr", 1, new byte[] {Abi.REP_REF});
  }

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w34q-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk freshThunk() {
    return new Thunk(new ConstBody("w34q-thunk").self);
  }

  private static Thunk publishedThunk(Object value) {
    Thunk t = freshThunk();
    t.publish(value);
    return t;
  }

  private static Scheduler scheduler() {
    return new Scheduler(1);
  }

  private static Fiber fiber(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.fuel = 1000;
    return f;
  }

  /** Evaluated {@code [Word8]} spine over {@code nil}, right-to-left. */
  private static Object byteSpine(Info cons, Info w8, Object nil, long... bytes) {
    Object acc = nil;
    for (int i = bytes.length - 1; i >= 0; i--) {
      acc = new Con.R2(cons, new Con.W1(w8, bytes[i]), acc);
    }
    return acc;
  }

  private static Object boxedBs(Info bs, Info fp, Info pl, byte[] bytes) {
    ByteArray arr = ByteArrayOps.newPinnedByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      arr.writeInt8(i, bytes[i]);
    }
    Addr contents = ByteArrayOps.mutableByteArrayContents(arr);
    Con plain = Con.make(pl, null, new Object[] {arr});
    Con fptr = Con.make(fp, null, new Object[] {contents, plain});
    return Con.make(bs, new long[] {bytes.length}, new Object[] {fptr});
  }

  private static Object unpackedBs(Info bs, Info pl, byte[] bytes) {
    ByteArray arr = ByteArrayOps.newPinnedByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      arr.writeInt8(i, bytes[i]);
    }
    Addr contents = ByteArrayOps.mutableByteArrayContents(arr);
    Con plain = Con.make(pl, null, new Object[] {arr});
    return Con.make(bs, new long[] {bytes.length}, new Object[] {contents, plain});
  }

  /** Read back the payload bytes of a packed result through its address. */
  private static byte[] packedBytes(Object bsVal, Info bsI, Info fpI, boolean unpacked) {
    if (!(bsVal instanceof Con c) || c.info != bsI) {
      return null;
    }
    int n = (int) c.word(0);
    Addr contents;
    if (unpacked) {
      if (!(c.ref(0) instanceof Addr a)) {
        return null;
      }
      contents = a;
    } else {
      if (!(c.ref(0) instanceof Con fp) || fp.info != fpI) {
        return null;
      }
      if (!(fp.ref(0) instanceof Addr a)) {
        return null;
      }
      contents = a;
    }
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = contents.readInt8Off(i);
    }
    return out;
  }

  // ---------------------------------------------------------- pack hits

  static void packEvaluated() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    Fiber f = fiber(s);
    Object spine = byteSpine(cons, w8, nil, 1, 2, 3);
    Object lenBox = new Con.W1(intInfo(), 3);
    int st = ByteStringPackOps.tryPackShort(
        f, spine, lenBox, cons, nilI, nil, w8, bs, fp, pl, false);
    byte[] got = st == ByteStringPackOps.DONE ? packedBytes(f.r[0], bs, fp, false) : null;
    check("pack-evaluated-boxed",
        st == ByteStringPackOps.DONE && java.util.Arrays.equals(got, new byte[] {1, 2, 3}),
        "st=" + st);
  }

  static void packIndirections() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    Fiber f = fiber(s);
    // Every layer behind (doubly) published indirections: cells, elements,
    // length box, and the tail, as left behind by an outer forcing pass.
    Object tail = publishedThunk(publishedThunk(nil));
    Object spine = publishedThunk(new Con.R2(cons,
        publishedThunk(new Con.W1(w8, 7)),
        publishedThunk(new Con.R2(cons,
            publishedThunk(publishedThunk(new Con.W1(w8, 8))),
            tail))));
    Object lenBox = publishedThunk(publishedThunk(new Con.W1(intInfo(), 2)));
    int st = ByteStringPackOps.tryPackShort(
        f, spine, lenBox, cons, nilI, nil, w8, bs, fp, pl, false);
    byte[] got = st == ByteStringPackOps.DONE ? packedBytes(f.r[0], bs, fp, false) : null;
    check("pack-indirections",
        st == ByteStringPackOps.DONE && java.util.Arrays.equals(got, new byte[] {7, 8}),
        "st=" + st);
  }

  static void packCountSpine() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    // One-argument shape derives the length by counting walk.
    Fiber f = fiber(s);
    int st = ByteStringPackOps.tryPackShort(
        f, byteSpine(cons, w8, nil, 9, 10), null, cons, nilI, nil, w8, bs, fp, pl, false);
    byte[] got = st == ByteStringPackOps.DONE ? packedBytes(f.r[0], bs, fp, false) : null;
    check("pack-count-spine",
        st == ByteStringPackOps.DONE && java.util.Arrays.equals(got, new byte[] {9, 10}),
        "st=" + st);
    // Same, but the whole spine behind indirections.
    Fiber g = fiber(s);
    Object indSpine = publishedThunk(byteSpine(cons, w8, publishedThunk(nil), 11, 12));
    int st2 = ByteStringPackOps.tryPackShort(
        g, indSpine, null, cons, nilI, nil, w8, bs, fp, pl, false);
    byte[] got2 = st2 == ByteStringPackOps.DONE ? packedBytes(g.r[0], bs, fp, false) : null;
    check("pack-count-spine-indirections",
        st2 == ByteStringPackOps.DONE && java.util.Arrays.equals(got2, new byte[] {11, 12}),
        "st=" + st2);
  }

  static void packUnpacked() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    Fiber f = fiber(s);
    int st = ByteStringPackOps.tryPackShort(
        f, byteSpine(cons, w8, nil, 5), new Con.W1(intInfo(), 1),
        cons, nilI, nil, w8, bs, fp, pl, true);
    byte[] got = st == ByteStringPackOps.DONE ? packedBytes(f.r[0], bs, fp, true) : null;
    check("pack-unpacked",
        st == ByteStringPackOps.DONE && java.util.Arrays.equals(got, new byte[] {5}),
        "st=" + st);
  }

  // ---------------------------------------------------------- pack refusals

  static void packRefusals() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();

    // Unevaluated element thunk: STG must evaluate it; registers untouched.
    Fiber f = fiber(s);
    Object badElem = new Con.R2(cons, freshThunk(), nil);
    Object before = f.r[0];
    int st = ByteStringPackOps.tryPackShort(
        f, badElem, new Con.W1(intInfo(), 1), cons, nilI, nil, w8, bs, fp, pl, false);
    check("pack-unevaluated-element-declines",
        st == ByteStringPackOps.NO_PROGRESS && f.r[0] == before, "st=" + st);

    // Unevaluated spine thunk declines as well.
    Fiber g = fiber(s);
    Object beforeG = g.r[0];
    int st2 = ByteStringPackOps.tryPackShort(
        g, freshThunk(), new Con.W1(intInfo(), 0), cons, nilI, nil, w8, bs, fp, pl, false);
    check("pack-unevaluated-spine-declines",
        st2 == ByteStringPackOps.NO_PROGRESS && g.r[0] == beforeG, "st=" + st2);

    // Length mismatch (short spine) declines.
    Fiber h = fiber(s);
    int st3 = ByteStringPackOps.tryPackShort(
        h, byteSpine(cons, w8, nil, 1), new Con.W1(intInfo(), 2),
        cons, nilI, nil, w8, bs, fp, pl, false);
    check("pack-length-mismatch-declines", st3 == ByteStringPackOps.NO_PROGRESS, "st=" + st3);

    // Over-cap packs always take the reference body.
    Fiber k = fiber(s);
    int st4 = ByteStringPackOps.tryPackShort(
        k, nil, new Con.W1(intInfo(), ByteStringPackOps.MAX_PACK + 1),
        cons, nilI, nil, w8, bs, fp, pl, false);
    check("pack-over-cap-declines", st4 == ByteStringPackOps.NO_PROGRESS, "st=" + st4);
  }

  // ---------------------------------------------------------- index hits

  static void indexEvaluated() {
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Info w8 = w8Info();
    Scheduler s = scheduler();
    byte[] payload = new byte[] {10, 20, 30, 40};
    Fiber f = fiber(s);
    int st = ThreadObserveOps.byteStringIndexEvaluated(
        f, boxedBs(bs, fp, pl, payload), new Con.W1(intInfo(), 2), bs, fp, w8, false);
    Object r = f.r[0];
    check("index-evaluated",
        st == ByteStringOps.DONE
            && r instanceof Con.W1 got
            && got.info == w8
            && got.w0 == 30,
        "st=" + st + " r=" + r);
  }

  static void indexIndirections() {
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Info w8 = w8Info();
    Scheduler s = scheduler();
    byte[] payload = new byte[] {1, 2, 3};
    // Both operands behind published indirections still hit.
    Fiber f = fiber(s);
    int st = ThreadObserveOps.byteStringIndexEvaluated(
        f,
        publishedThunk(publishedThunk(boxedBs(bs, fp, pl, payload))),
        publishedThunk(new Con.W1(intInfo(), 0)),
        bs, fp, w8, false);
    Object r = f.r[0];
    check("index-indirections",
        st == ByteStringOps.DONE
            && r instanceof Con.W1 got
            && got.info == w8
            && got.w0 == 1,
        "st=" + st + " r=" + r);
    // Unpacked shape behind an indirection.
    Fiber g = fiber(s);
    int st2 = ThreadObserveOps.byteStringIndexEvaluated(
        g, publishedThunk(unpackedBs(bs, pl, payload)), new Con.W1(intInfo(), 2),
        bs, fp, w8, true);
    Object r2 = g.r[0];
    check("index-unpacked-indirection",
        st2 == ByteStringOps.DONE
            && r2 instanceof Con.W1 got2
            && got2.info == w8
            && got2.w0 == 3,
        "st=" + st2 + " r=" + r2);
  }

  // ---------------------------------------------------------- index refusals

  static void indexRefusals() {
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Info w8 = w8Info();
    Scheduler s = scheduler();
    byte[] payload = new byte[] {1, 2, 3};

    // Unevaluated index thunk: the STG body evaluates it.
    Fiber f = fiber(s);
    Object before = f.r[0];
    int st = ThreadObserveOps.byteStringIndexEvaluated(
        f, boxedBs(bs, fp, pl, payload), freshThunk(), bs, fp, w8, false);
    check("index-unevaluated-declines",
        st == ByteStringOps.NO_PROGRESS && f.r[0] == before, "st=" + st);

    // Out-of-range and negative indexes decline (STG raises the bounds error).
    Fiber g = fiber(s);
    int st2 = ThreadObserveOps.byteStringIndexEvaluated(
        g, boxedBs(bs, fp, pl, payload), new Con.W1(intInfo(), 3), bs, fp, w8, false);
    check("index-out-of-range-declines", st2 == ByteStringOps.NO_PROGRESS, "st=" + st2);
    Fiber h = fiber(s);
    int st3 = ThreadObserveOps.byteStringIndexEvaluated(
        h, boxedBs(bs, fp, pl, payload), new Con.W1(intInfo(), -1), bs, fp, w8, false);
    check("index-negative-declines", st3 == ByteStringOps.NO_PROGRESS, "st=" + st3);
  }

  static int run() {
    packEvaluated();
    packIndirections();
    packCountSpine();
    packUnpacked();
    packRefusals();
    indexEvaluated();
    indexIndirections();
    indexRefusals();
    System.out.println("wave34q-bytepack checks=" + checks + " failures=" + FAILURES.size());
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int failures;
    try {
      failures = run();
    } catch (Exception e) {
      System.out.println("FAIL wave34q-harness: " + e);
      e.printStackTrace(System.out);
      System.exit(1);
      return;
    }
    if (failures != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
