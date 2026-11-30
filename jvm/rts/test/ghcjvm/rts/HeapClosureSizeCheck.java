// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused pins for the partial {@code closureSize#} ({@link HeapClosureOps}):
 * the lease discriminators (packed {@code Word8#/Addr#/Word8#} at 4
 * words with {@code Addr#} as non-pointer payload, explicit nullary at 2,
 * and the name-is-not-provenance pair: a legacy {@code stg_NO_FINALIZER}
 * refuses while the same name as an explicit ordinary nullary measures 2),
 * positive layout controls
 * (pointers-first, alignment, final word rounding, minimum payload, the
 * W25 flat R5/W3R1 shapes plus a genuine beyond-flat 9-ref ConN at 10),
 * and the
 * explicit-refusal battery (legacy descriptors, non-constructor carriers,
 * unknown lanes — all without entering, with {@code w[0]} and the explicit
 * stack untouched).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.HeapClosureSizeCheck}. Prints one deterministic summary line.
 */
public final class HeapClosureSizeCheck {
  private HeapClosureSizeCheck() {}

  private static int checks;
  private static final long SENTINEL = 0x123456789abcdef0L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("HeapClosureSizeCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** Thunk code that fails loud if the size probe ever enters it. */
  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("HeapClosureSizeCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("HeapClosureSizeCheck: thunk info read");
    }
  }

  private static Info tagged(String name, int tag, byte[] lanes, String[] tags) {
    return Info.constructor(name, tag, lanes, tags);
  }

  private static void expectSize(String name, Con value, long words) {
    Fiber f = fiber();
    f.w[0] = SENTINEL;
    f.r[0] = value;
    int status = HeapClosureOps.closureSize(f, value);
    check(name + " status", status == Abi.RETURN);
    check(name + " words", f.w[0] == words);
    check(name + " clears stale refs", f.r[0] == null);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  private static void expectRefused(String name, Object value) {
    Fiber f = fiber();
    f.w[0] = SENTINEL;
    int status = HeapClosureOps.closureSize(f, value);
    check(name + " status", status == Abi.FAULT);
    check(name + " needle",
        f.faultMessage() != null && f.faultMessage().contains("REFUSED")
            && f.faultMessage().contains("closureSize#"));
    check(name + " w0 preserved", f.w[0] == SENTINEL);
    check(name + " stack untouched",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  private static void discriminators() {
    // Word8#/Addr#/Word8#: Addr# is NON-pointer payload. Pointers-first
    // leaves three payload fields in the non-pointer section: 1 byte,
    // then Addr# aligned to 8 (offset 8..16), then 1 byte (offset 16..17):
    // 17 bytes round to 3 words, plus the header = 4.
    Info triple = tagged("HC.Triple", 1,
        new byte[] {Abi.REP_WORD8, Abi.REP_REF, Abi.REP_WORD8},
        new String[] {"word8", "addr", "word8"});
    Con tripleCon = Con.make(triple, new long[] {7, 9},
        new Object[] {Addr.staticBytes(new byte[] {0x41})});
    check("triple is W2R1", tripleCon instanceof Con.W2R1);
    expectSize("packed-triple", tripleCon, 4);
    // The misreading this discriminator guards: Addr# as a GC pointer
    // would report 1 pointer word + 1 packed word + header = 3.
    Info misread = tagged("HC.Triple", 1,
        new byte[] {Abi.REP_WORD8, Abi.REP_REF, Abi.REP_WORD8},
        new String[] {"word8", "lifted", "word8"});
    expectSize("pointer-reading-control",
        Con.make(misread, new long[] {7, 9}, new Object[] {new Object()}), 3);
    // Explicit Nothing-style nullary with (empty) manifest tags: header +
    // minimum 1-word payload = 2.
    Info nothing = tagged("HC.Nothing", 1, new byte[0], new String[0]);
    check("nullary carries empty tags", nothing.hasSemanticFieldReps());
    expectSize("nullary-nothing", Con.make(nothing, new long[0], new Object[0]), 2);
    // Name match is not provenance: a legacy descriptor (no manifest
    // semantic tags) named stg_NO_FINALIZER refuses, while the same name
    // as an EXPLICIT ordinary nullary (empty semantic array) measures 2
    // words via the ordinary path.
    Info legacyNoFinalizer = Info.constructor("stg_NO_FINALIZER", 1, new byte[0]);
    check("legacy name carries no tags", !legacyNoFinalizer.hasSemanticFieldReps());
    expectRefused("legacy-no-finalizer",
        Con.make(legacyNoFinalizer, new long[0], new Object[0]));
    Info explicitNoFinalizer =
        tagged("stg_NO_FINALIZER", 1, new byte[0], new String[0]);
    expectSize("explicit-no-finalizer",
        Con.make(explicitNoFinalizer, new long[0], new Object[0]), 2);
  }

  private static void layoutControls() {
    // One lifted pointer: header + 1 pointer word = 2.
    expectSize("just-lifted",
        Con.make(tagged("HC.Just", 2, new byte[] {Abi.REP_REF}, new String[] {"lifted"}),
            new long[0], new Object[] {new Object()}),
        2);
    // Boxed and unlifted are closures too: header + 2 pointer words = 3.
    expectSize("two-closures",
        Con.make(tagged("HC.Pair", 1, new byte[] {Abi.REP_REF, Abi.REP_REF},
            new String[] {"boxed", "unlifted"}),
            new long[0], new Object[] {new Object(), new Object()}),
        3);
    // Two Int# words: header + 2 payload words = 3.
    expectSize("two-int",
        Con.make(tagged("HC.I2", 1, new byte[] {Abi.REP_INT, Abi.REP_INT},
            new String[] {"int", "int64"}),
            new long[] {1, 2}, new Object[0]),
        3);
    // One Word8# byte: header + minimum 1 payload word = 2.
    expectSize("single-word8",
        Con.make(tagged("HC.W8", 1, new byte[] {Abi.REP_WORD8}, new String[] {"word8"}),
            new long[] {5}, new Object[0]),
        2);
    // Two Double# words: header + 2 payload words = 3.
    expectSize("double-double",
        Con.make(tagged("HC.D2", 1, new byte[] {Abi.REP_DOUBLE, Abi.REP_DOUBLE},
            new String[] {"double", "double"}),
            new long[] {0, 0}, new Object[0]),
        3);
    // Alignment: Word8# then Int# pads the Int# to offset 8 (16 bytes,
    // 2 words) = 3; Int# then Word8# packs the byte at offset 8 (9 bytes,
    // 2 words) = 3.
    expectSize("align-word8-int",
        Con.make(tagged("HC.WI", 1, new byte[] {Abi.REP_WORD8, Abi.REP_INT},
            new String[] {"word8", "int"}),
            new long[] {1, 2}, new Object[0]),
        3);
    expectSize("int-word8",
        Con.make(tagged("HC.IW", 1, new byte[] {Abi.REP_INT, Abi.REP_WORD8},
            new String[] {"int", "word8"}),
            new long[] {1, 2}, new Object[0]),
        3);
    // Sub-word packing in one final word: Float# + Int16# = 6 bytes in
    // 1 word = 2.
    expectSize("float-int16",
        Con.make(tagged("HC.FS", 1, new byte[] {Abi.REP_FLOAT, Abi.REP_INT16},
            new String[] {"float", "int16"}),
            new long[] {0, 0}, new Object[0]),
        2);
    // Pointers-first across lanes: 1 pointer + 2 payload bytes in 1 word = 3.
    Info mixed = tagged("HC.Mixed", 1,
        new byte[] {Abi.REP_REF, Abi.REP_WORD8, Abi.REP_WORD8},
        new String[] {"lifted", "word8", "word8"});
    Con mixedCon = Con.make(mixed, new long[] {1, 2}, new Object[] {new Object()});
    check("mixed is W2R1", mixedCon instanceof Con.W2R1);
    expectSize("ptr-plus-payload", mixedCon, 3);
    // W25 wide-flat evolution: five lifted pointers now allocate flat R5
    // (header + 5 pointer words = 6); three Int# words plus one lifted
    // pointer ride W3R1 (header + 1 pointer + 3 payload words = 5). Genuine
    // beyond-flat ConN (nine refs: R5..R8 cover 5..8) stays header + 9 = 10.
    Con fiveRefs = Con.make(tagged("HC.R5", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF},
        new String[] {"lifted", "lifted", "lifted", "lifted", "lifted"}),
        new long[0], new Object[] {new Object(), new Object(), new Object(), new Object(), new Object()});
    check("r5 shape", fiveRefs instanceof Con.R5);
    expectSize("five-refs", fiveRefs, 6);
    Con threeWordsOneRef = Con.make(tagged("HC.W3R1", 1,
        new byte[] {Abi.REP_REF, Abi.REP_INT, Abi.REP_INT, Abi.REP_INT},
        new String[] {"lifted", "int", "int", "int"}),
        new long[] {1, 2, 3}, new Object[] {new Object()});
    check("w3r1 shape", threeWordsOneRef instanceof Con.W3R1);
    expectSize("three-words-one-ref", threeWordsOneRef, 5);
    // Genuine beyond-flat ConN: nine lifted pointers are header + 9 = 10.
    Con nineRefs = Con.make(tagged("HC.Nona", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF,
            Abi.REP_REF, Abi.REP_REF, Abi.REP_REF, Abi.REP_REF},
        new String[] {"lifted", "lifted", "lifted", "lifted", "lifted",
            "lifted", "lifted", "lifted", "lifted"}),
        new long[0], new Object[] {new Object(), new Object(), new Object(),
            new Object(), new Object(), new Object(), new Object(), new Object(),
            new Object()});
    check("nona shape", nineRefs instanceof Con.ConN);
    expectSize("nine-refs", nineRefs, 10);
    // W1R1 shape leg: 1 pointer + 1 payload byte in 1 word = 3.
    Con w1r1 = Con.make(tagged("HC.WR", 1, new byte[] {Abi.REP_REF, Abi.REP_WORD8},
        new String[] {"boxed", "word8"}), new long[] {3}, new Object[] {new Object()});
    check("w1r1 shape", w1r1 instanceof Con.W1R1);
    expectSize("w1r1", w1r1, 3);
    // Lone Addr# field: 8 payload bytes in 1 word = 2.
    expectSize("addr-alone",
        Con.make(tagged("HC.Addr", 1, new byte[] {Abi.REP_REF}, new String[] {"addr"}),
            new long[0], new Object[] {Addr.nullAddr()}),
        2);
  }

  private static void refusals() {
    // Legacy descriptors (tags unavailable, even when empty) never admit.
    expectRefused("legacy-nonempty",
        Con.make(Info.constructor("HC.Old", 2, new byte[] {Abi.REP_REF}),
            new long[0], new Object[] {new Object()}));
    expectRefused("legacy-empty",
        Con.make(Info.constructor("HC.Nil", 1, new byte[0]), new long[0], new Object[0]));
    // Non-constructor carriers refuse without entering.
    expectRefused("null", null);
    expectRefused("plain-object", new Object());
    expectRefused("string", "HC");
    Info thunkInfo = Info.thunk(new NeverEntered(), 0, "heapclosure-probe");
    Thunk thunk = new Thunk(thunkInfo);
    check("thunk starts unevaluated", thunk.stateAcquire() == Thunk.UNEVALUATED);
    expectRefused("thunk", thunk);
    check("thunk still unevaluated", thunk.stateAcquire() == Thunk.UNEVALUATED);
    // A Con carrying a non-CONSTRUCTOR descriptor refuses.
    Info fun = Info.block(null, 0, Abi.FUNCTION, "heapclosure-fun", 0, 0, 0, 0);
    expectRefused("non-constructor-con", new Con.C0(fun));
    // An unknown lane byte refuses instead of guessing a width.
    Info badLane = tagged("HC.Bad", 1, new byte[] {(byte) 99}, new String[] {"word8"});
    expectRefused("unknown-lane", Con.make(badLane, new long[] {0}, new Object[0]));
    // Null fiber fails fast.
    try {
      HeapClosureOps.closureSize(null, new Object());
      throw new AssertionError("HeapClosureSizeCheck: null fiber admitted");
    } catch (NullPointerException expected) {
      checks++;
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: HeapClosureSizeCheck");
    }
    discriminators();
    layoutControls();
    refusals();
    System.out.println("heapclosure-cases " + checks);
  }
}
