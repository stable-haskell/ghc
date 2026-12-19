// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused pins for the INERT BCO lane ({@link Bco#inert},
 * {@link BcoOps#newBCO} over an empty instruction stream): native
 * {@code stg_newBCOzh} storage with no code — inspectable through the
 * ghc-heap carriers, refused at every entry. The executable two-op
 * dialect ({@code PUSH_G 0; ENTER}) is unchanged and still refuses
 * every non-dialect non-empty stream at construction.
 *
 * <p>Legs: (regression) the upstream {@code heap_all} shape — one empty
 * {@code ByteArray#} as instrs/literals/bitmap, an empty ptr table,
 * arity 0 — constructs, wraps in {@code mkApUpd0#}, and decodes through
 * {@code unpackClosure#}/{@code closureSize#} as BCO (tipe 23, arity 0,
 * bitmap []) and AP (tipe 24, arity 0, n_args 0); before the inert lane
 * this faulted with {@code instrs length 0}. (+) the same exactly-empty
 * shape through distinct empty aliases and the direct factory, with
 * aliases preserved. (-) every other empty-instrs shape — any literal,
 * pointer (including a null entry), bitmap, or arity payload, and null
 * carriers — refuses at {@code newBCO#} with the original
 * {@code instrs length 0} naming (the restored {@code BcoCheck} leg);
 * post-admission mutation of the aliased arrays refuses at wrap; and
 * every entry ({@code select0}, AP_UPD entry, before and after
 * mutation) refuses by name without delivering a value.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.BcoInertCheck}. Prints one deterministic summary line.
 */
public final class BcoInertCheck {
  private BcoInertCheck() {}

  private static int checks;
  private static final long SENTINEL = 0x123456789abcdef0L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("BcoInertCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static ByteArray dialectInstrs() {
    ByteArray a = new ByteArray(6);
    byte[] program = new byte[] {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) {
      a.writeInt8(i, program[i]);
    }
    return a;
  }

  private static Con boxed42() {
    Info info = Info.constructor("ghc-bco-inert-probe-I", 1, new byte[] {Abi.REP_INT});
    return Con.make(info, new long[] {42L}, new Object[0]);
  }

  /** Admit one inert BCO through {@code newBCO#}, asserting the positive contract. */
  private static Bco admitInert(String name, ByteArray instrs, ByteArray lits, HsArray ptrs,
      long arity, ByteArray bitmap) {
    Fiber f = fiber();
    f.w[0] = SENTINEL;
    f.r[1] = new Object();
    int status = BcoOps.newBCO(f, instrs, lits, ptrs, arity, bitmap);
    check(name + " status", status == Abi.RETURN);
    check(name + " payload is inert Bco", f.r[0] instanceof Bco b && b.isInert());
    Bco bco = (Bco) f.r[0];
    check(name + " instrs aliased", bco.instrs() == instrs);
    check(name + " literals aliased", bco.literals() == lits);
    check(name + " ptrs aliased", bco.ptrs() == ptrs);
    check(name + " arity", bco.arity() == arity);
    check(name + " stale cleared", f.r[1] == null);
    check(name + " w0 untouched", f.w[0] == SENTINEL);
    check(name + " stack untouched", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    return bco;
  }

  private static void expectNewBcoRefused(String name, Object instr, Object lits, Object ptrs,
      long arity, Object bitmap, String needle) {
    Fiber f = fiber();
    f.w[0] = SENTINEL;
    Object sentinel = new Object();
    f.r[0] = sentinel;
    int status = BcoOps.newBCO(f, instr, lits, ptrs, arity, bitmap);
    check(name + " status", status == Abi.FAULT);
    check(name + " needle",
        f.faultMessage() != null && f.faultMessage().contains("REFUSED")
            && f.faultMessage().contains("newBCO#") && f.faultMessage().contains(needle));
    check(name + " r0 preserved", f.r[0] == sentinel);
    check(name + " w0 preserved", f.w[0] == SENTINEL);
  }

  private static void expectFactoryRefused(String name, Runnable attempt, String needle) {
    try {
      attempt.run();
      throw new AssertionError("BcoInertCheck: " + name + " admitted");
    } catch (IllegalArgumentException expected) {
      check(name + " refused", expected.getMessage() != null
          && expected.getMessage().contains(needle));
    }
  }

  private static long u32(Addr a, long off) {
    return a.readInt32OffAt(off) & 0xFFFF_FFFFL;
  }

  /** Regression: the exact upstream heap_all construction/inspection shape. */
  private static void heapAllShape() {
    ByteArray empty = new ByteArray(0);
    HsArray noPtrs = new HsArray(0);
    Bco bco = admitInert("heap-all", empty, empty, noPtrs, 0L, empty);
    check("heap-all bitmap empty", bco.bitmap().length == 0);
    check("heap-all recheck refuses entry", bco.recheck() != null
        && bco.recheck().contains("inert") && bco.recheck().contains("not executable"));
    // Inspection: unpackClosure# decodes BCO (tipe 23, arity 0, bitmap []).
    Fiber uf = fiber();
    check("heap-all unpack status", UnpackClosureOps.unpack(uf, bco) == Abi.RETURN);
    Addr struct = (Addr) uf.r[0];
    ByteArray image = (ByteArray) uf.r[1];
    HsArray tables = (HsArray) uf.r[2];
    check("heap-all tipe BCO", u32(struct, 8) == 23);
    check("heap-all image split", image.length() == 40 && image.readInt64(32) == (5L << 32));
    check("heap-all tables", tables.length() == 3 && tables.read(0) == empty
        && tables.read(1) == empty && tables.read(2) == noPtrs);
    Fiber sf = fiber();
    check("heap-all closureSize 5", HeapClosureOps.closureSize(sf, bco) == Abi.RETURN
        && sf.w[0] == 5);
    // mkApUpd0# wraps (native zero-arity rule); the AP decodes as
    // tipe AP with arity 0 / n_args 0 in its split word, never entered.
    Fiber wf = fiber();
    check("heap-all mkApUpd0 wraps", BcoOps.mkApUpd0(wf, bco) == Abi.RETURN
        && wf.r[0] instanceof Thunk);
    Thunk ap = (Thunk) wf.r[0];
    check("heap-all ap env", ap.info == BcoOps.ap0Info() && ap.refs().length == 1
        && ap.refs()[0] == bco);
    Fiber af = fiber();
    check("heap-all ap unpack", UnpackClosureOps.unpack(af, ap) == Abi.RETURN
        && u32((Addr) af.r[0], 8) == 24 && ((ByteArray) af.r[1]).readInt64(16) == 0L
        && ((HsArray) af.r[2]).length() == 1 && ((HsArray) af.r[2]).read(0) == bco);
  }

  /** Positive: the exactly-empty shape via distinct aliases and the factory. */
  private static void exactEmptyShapes() {
    // Distinct-but-empty aliases (not one shared empty array).
    Bco bco = admitInert("distinct-empty", new ByteArray(0), new ByteArray(0),
        new HsArray(0), 0L, new ByteArray(0));
    check("distinct-empty bitmap empty", bco.bitmap().length == 0);
    check("distinct-empty bitmap copies distinct", bco.bitmap() != bco.bitmap());
    // Direct factory lane with an explicitly empty copied bitmap.
    Bco direct = Bco.inert(new ByteArray(0), new ByteArray(0), new HsArray(0), 0L, new long[0]);
    check("factory inert", direct.isInert() && direct.bitmap().length == 0);
    // Logically empty aliases shrunk to zero admit; entry still refuses.
    ByteArray shrunkInstrs = new ByteArray(2);
    shrunkInstrs.shrink(0);
    ByteArray shrunkLits = new ByteArray(1);
    shrunkLits.shrink(0);
    HsArray shrunkPtrs = new HsArray(1);
    shrunkPtrs.shrink(0);
    Bco shrunk = admitInert("shrunk-empty", shrunkInstrs, shrunkLits, shrunkPtrs, 0L,
        new ByteArray(0));
    check("shrunk-empty recheck refuses", shrunk.recheck() != null
        && shrunk.recheck().contains("not executable"));
  }

  /** Negative: every non-exact empty shape, and every entry path, refuse by name. */
  private static void refusals() {
    // Null carriers name themselves (carrier-type gates, unchanged).
    expectNewBcoRefused("inert null instrs", null, new ByteArray(0),
        new HsArray(0), 0L, new ByteArray(0), "instrs");
    expectNewBcoRefused("inert null literals", new ByteArray(0), null,
        new HsArray(0), 0L, new ByteArray(0), "literals");
    expectNewBcoRefused("inert null ptrs", new ByteArray(0), new ByteArray(0),
        null, 0L, new ByteArray(0), "ptrs");
    expectNewBcoRefused("inert null bitmap", new ByteArray(0), new ByteArray(0),
        new HsArray(0), 0L, null, "bitmap");
    expectNewBcoRefused("inert negative arity", new ByteArray(0), new ByteArray(0),
        new HsArray(0), -1L, new ByteArray(0), "negative arity");
    // Any payload with empty instrs refuses with the original naming.
    HsArray onePtr = new HsArray(1);
    onePtr.write(0, boxed42());
    expectNewBcoRefused("inert one ptr", new ByteArray(0), new ByteArray(0),
        onePtr, 0L, new ByteArray(8), "instrs length 0");
    HsArray twoPtrs = new HsArray(2);
    twoPtrs.write(0, boxed42());
    twoPtrs.write(1, boxed42());
    expectNewBcoRefused("inert two ptrs", new ByteArray(0), new ByteArray(0),
        twoPtrs, 0L, new ByteArray(0), "instrs length 0");
    expectNewBcoRefused("inert null ptr entry", new ByteArray(0), new ByteArray(0),
        new HsArray(1), 0L, new ByteArray(0), "instrs length 0");
    expectNewBcoRefused("inert nonempty literals", new ByteArray(0), new ByteArray(1),
        new HsArray(0), 0L, new ByteArray(0), "instrs length 0");
    expectNewBcoRefused("inert arity 1", new ByteArray(0), new ByteArray(0),
        new HsArray(0), 1L, new ByteArray(0), "instrs length 0");
    expectNewBcoRefused("inert huge arity", new ByteArray(0), new ByteArray(0),
        new HsArray(0), 65536L, new ByteArray(0), "instrs length 0");
    expectNewBcoRefused("inert zero-word bitmap", new ByteArray(0), new ByteArray(0),
        new HsArray(0), 0L, new ByteArray(8), "instrs length 0");
    expectNewBcoRefused("inert short bitmap", new ByteArray(0), new ByteArray(0),
        new HsArray(0), 0L, new ByteArray(7), "instrs length 0");
    ByteArray dirtyBitmap = new ByteArray(16);
    dirtyBitmap.writeInt8(0, (byte) 0x22);
    expectNewBcoRefused("inert dirty bitmap", new ByteArray(0), new ByteArray(0),
        new HsArray(0), 0L, dirtyBitmap, "instrs length 0");
    // Non-empty non-dialect streams still refuse at construction.
    expectNewBcoRefused("short stream", new ByteArray(4), new ByteArray(0),
        new HsArray(0), 0L, new ByteArray(0), "length 4");
    // The executable constructor stays strict over empty instrs.
    try {
      new Bco(new ByteArray(0), new ByteArray(0), new HsArray(0), 0L, new long[0]);
      throw new AssertionError("BcoInertCheck: executable ctor admitted empty instrs");
    } catch (IllegalArgumentException expected) {
      check("ctor refuses empty instrs", expected.getMessage().contains("length 0"));
    }
    // The inert factory refuses every non-exact shape by name.
    expectFactoryRefused("factory refuses stream",
        () -> Bco.inert(dialectInstrs(), new ByteArray(0), new HsArray(0), 0L, new long[0]),
        "instrs length 6");
    expectFactoryRefused("factory refuses literals",
        () -> Bco.inert(new ByteArray(0), new ByteArray(3), new HsArray(0), 0L, new long[0]),
        "literals length 3");
    expectFactoryRefused("factory refuses ptrs",
        () -> Bco.inert(new ByteArray(0), new ByteArray(0), new HsArray(1), 0L, new long[0]),
        "ptrs length 1");
    expectFactoryRefused("factory refuses arity",
        () -> Bco.inert(new ByteArray(0), new ByteArray(0), new HsArray(0), 2L, new long[0]),
        "arity 2");
    expectFactoryRefused("factory refuses bitmap word",
        () -> Bco.inert(new ByteArray(0), new ByteArray(0), new HsArray(0), 0L, new long[] {0L}),
        "bitmap has 1");
    expectFactoryRefused("factory refuses oversized bitmap",
        () -> Bco.inert(new ByteArray(0), new ByteArray(0), new HsArray(0), 0L, new long[65531]),
        "bitmap has 65531");
    expectFactoryRefused("factory refuses null instrs",
        () -> Bco.inert(null, new ByteArray(0), new HsArray(0), 0L, new long[0]),
        "instrs is null");
    // Entry paths never deliver a value for an inert BCO, before or
    // after post-admission mutation of the aliased arrays. The aliases
    // start shrunk-to-zero within capacity so they can regrow in place.
    ByteArray mInstrs = new ByteArray(2);
    mInstrs.shrink(0);
    ByteArray mLits = new ByteArray(1);
    mLits.shrink(0);
    HsArray mPtrs = new HsArray(1);
    mPtrs.shrink(0);
    Bco inert = admitInert("entry-inert", mInstrs, mLits, mPtrs, 0L, new ByteArray(0));
    try {
      inert.select0();
      throw new AssertionError("BcoInertCheck: select0 delivered an inert ptr");
    } catch (IllegalStateException expected) {
      check("select0 refuses inert", expected.getMessage().contains("inert"));
    }
    Fiber wf = fiber();
    check("entry wrap ok", BcoOps.mkApUpd0(wf, inert) == Abi.RETURN);
    Thunk ap = (Thunk) wf.r[0];
    // Mutate the literals alias after admission and after wrapping.
    check("mutated literals alias", mLits.resize(1) == mLits
        && inert.literals() == mLits && inert.literals().length() == 1);
    Fiber mf = fiber();
    Object sentinel = new Object();
    mf.r[0] = sentinel;
    check("mutated wrap refuses", BcoOps.mkApUpd0(mf, inert) == Abi.FAULT
        && mf.faultMessage() != null && mf.faultMessage().contains("mkApUpd0#")
        && mf.faultMessage().contains("literals length 1"));
    check("mutated wrap r0 preserved", mf.r[0] == sentinel);
    try {
      inert.select0();
      throw new AssertionError("BcoInertCheck: select0 delivered a mutated inert ptr");
    } catch (IllegalStateException expected) {
      check("mutated select0 refuses inert", expected.getMessage().contains("inert")
          && expected.getMessage().contains("not executable"));
    }
    // The AP wrapped before the mutation still refuses at entry.
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = ap;
    check("entry claim", ap.enter(f) == Abi.CONTINUE);
    int entered = f.next.code.run(f.next.label, f);
    check("entry refuses inert", entered == Abi.FAULT && f.faultMessage() != null
        && f.faultMessage().contains("inert") && f.faultMessage().contains("not executable"));
    // Corrupting the instrs alias length keeps recheck and wrap refused.
    check("mutated instrs alias", mInstrs.resize(1) == mInstrs
        && inert.instrs().length() == 1);
    check("mutated recheck refuses", inert.recheck() != null
        && inert.recheck().contains("not executable"));
    Fiber xf = fiber();
    check("mutated instrs wrap refuses", BcoOps.mkApUpd0(xf, inert) == Abi.FAULT
        && xf.faultMessage() != null && xf.faultMessage().contains("instrs length 1"));
    // An executable BCO drifting to empty instrs is NOT inert: wrap refuses.
    Fiber ef = fiber();
    HsArray ptrs = new HsArray(1);
    ptrs.write(0, boxed42());
    check("drift admit", BcoOps.newBCO(ef, dialectInstrs(), new ByteArray(0), ptrs, 0L,
        new ByteArray(8)) == Abi.RETURN && !((Bco) ef.r[0]).isInert());
    Bco drifted = (Bco) ef.r[0];
    // stg_newBCOzh stores the whole closure size, including the copied
    // bitmap. The payload above the split word is a separate bitmap word.
    Fiber uf = fiber();
    check("executable unpack", UnpackClosureOps.unpack(uf, drifted) == Abi.RETURN);
    ByteArray image = (ByteArray) uf.r[1];
    check("executable size and bitmap", image.length() == 48
        && image.readInt64(32) == (6L << 32) && image.readInt64(40) == 0L);
    Fiber sf = fiber();
    check("executable closureSize agrees", HeapClosureOps.closureSize(sf, drifted) == Abi.RETURN
        && sf.w[0] == 6);
    drifted.instrs().shrink(0);
    // Corrupting an aliased table must not change the captured size,
    // even though execution of the damaged BCO must still fail.
    Fiber changed = fiber();
    check("damaged stream preserves size", UnpackClosureOps.unpack(changed, drifted) == Abi.RETURN
        && ((ByteArray) changed.r[1]).readInt64(32) == (6L << 32));
    Fiber df = fiber();
    check("drift wrap refuses", BcoOps.mkApUpd0(df, drifted) == Abi.FAULT
        && df.faultMessage() != null && df.faultMessage().contains("instrs length 0"));
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: BcoInertCheck");
    }
    heapAllShape();
    exactEmptyShapes();
    refusals();
    System.out.println("bco-inert-cases " + checks);
  }
}
