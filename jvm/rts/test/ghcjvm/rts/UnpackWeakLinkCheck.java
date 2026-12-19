// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused {@code unpackClosure#} / heap-inspection checks for the live
 * WEAK link slot (T21622): native {@code StgWeak_link} is the previous
 * head of the creating capability's weak list (in a real program the
 * {@code mkWeakThreadId} weak {@code runMainIO} registers before user
 * main), and ghc-heap publishes the link word only when non-null.
 *
 * <p>Regression: with a predecessor actually registered, the successor
 * must publish five pointers with the predecessor wrapper in slot 4
 * (chain lengths [4, 5] as in T21622's expected output); the oldest
 * weak publishes the trimmed four-pointer shape. Negative legs pin
 * that a dead predecessor is spliced out (never published), a stale
 * pre-reset shell publishes no link, and the sentinel head is never
 * exposed as a guest link. No node is ever synthesized.
 */
public final class UnpackWeakLinkCheck {
  private static int passed;

  private UnpackWeakLinkCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("UnpackWeakLinkCheck: " + name);
    }
    passed++;
  }

  private static Fiber fiber() {
    return new Fiber(100000, 1000, false);
  }

  private static final class FunCode extends Code {
    Info self;

    @Override
    public int run(int label, Fiber f) {
      return f.fault("REFUSED: weak-link fun code entered by inspection");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info funInfo(String name, int formal) {
    FunCode code = new FunCode();
    Info info = Info.blockWithFormal(code, 0, Abi.FUNCTION, name, 0, formal, formal, 0, 0);
    code.self = info;
    return info;
  }

  private static long u32(Addr a, long off) {
    return a.readInt32OffAt(off) & 0xFFFF_FFFFL;
  }

  private static Con elemCon(String name) {
    Info info = Info.constructor(name, 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    return Con.make(info, new long[] {42L}, new Object[0]);
  }

  private static Weak mkWeak(Object key, Object value, Object action) {
    Fiber wf = fiber();
    int st = Weak.mk(wf, key, value, action);
    check("mk " + st, st == Abi.RETURN && wf.r[0] instanceof Weak);
    return (Weak) wf.r[0];
  }

  private static Weak mkWeakNoFinalizer(Object key, Object value) {
    Fiber wf = fiber();
    int st = Weak.mkNoFinalizer(wf, key, value);
    check("mkNoFinalizer " + st, st == Abi.RETURN && wf.r[0] instanceof Weak);
    return (Weak) wf.r[0];
  }

  /** One unpack result, unfolded for assertions. */
  private static final class Unpacked {
    Addr struct;
    ByteArray bytes;
    HsArray array;
    long ordinal;
  }

  private static Unpacked unpack(String name, Weak weak) {
    Fiber f = fiber();
    int st = UnpackClosureOps.unpack(f, weak);
    check(name + " status", st == Abi.RETURN);
    check(name + " lanes", f.r[0] instanceof Addr && f.r[1] instanceof ByteArray
        && f.r[2] instanceof HsArray);
    check(name + " stack untouched", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    Unpacked u = new Unpacked();
    u.struct = (Addr) f.r[0];
    u.bytes = (ByteArray) f.r[1];
    u.array = (HsArray) f.r[2];
    u.ordinal = u.bytes.readInt64(0);
    return u;
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: UnpackWeakLinkCheck");
    }
    Weak.resetForTest();
    try {
      Con pKey = elemCon("WL.PredKey");
      Con pVal = elemCon("WL.PredVal");
      Pap pAction = Pap.ofFunction(funInfo("wl-pred-action", 1));
      Weak pred = mkWeak(pKey, pVal, pAction);
      Con sKey = elemCon("WL.SuccKey");
      Con sVal = elemCon("WL.SuccVal");
      Weak succ = mkWeakNoFinalizer(sKey, sVal);

      // (+) Oldest registered weak: trimmed native shape, no link word.
      Unpacked predU = unpack("pred", pred);
      check("pred tipe WEAK", u32(predU.struct, 8) == 49 && u32(predU.struct, 0) == 5
          && u32(predU.struct, 4) == 0);
      check("pred image five words", predU.bytes.length() == 40);
      check("pred ptrs no link", predU.array.length() == 4 && predU.array.read(0) == null
          && predU.array.read(1) == pKey && predU.array.read(2) == pVal
          && predU.array.read(3) == pAction);

      // Regression (T21622): successor publishes its actual predecessor.
      Unpacked succU = unpack("succ", succ);
      check("succ tipe WEAK", u32(succU.struct, 8) == 49 && u32(succU.struct, 0) == 5
          && u32(succU.struct, 4) == 0);
      check("succ image six words", succU.bytes.length() == 48);
      check("succ ptrs link pred", succU.array.length() == 5 && succU.array.read(0) == null
          && succU.array.read(1) == sKey && succU.array.read(2) == sVal
          && succU.array.read(3) == null && succU.array.read(4) == pred);
      check("chain lengths [4,5]", predU.array.length() == 4 && succU.array.length() == 5
          && succU.array.read(4) == pred);

      // (+) heapPtrArgs seam agrees: prev live weak, never the sentinel.
      check("heapPtrArgs pred link null", Weak.heapPtrArgs(pred)[4] == null);
      check("heapPtrArgs succ link pred", Weak.heapPtrArgs(succ)[4] == pred);

      // (+) Re-unpack is stable: same canonical struct and ordinal.
      Unpacked succAgain = unpack("succ-again", succ);
      check("succ canonical struct", succAgain.struct == succU.struct);
      check("succ stable ordinal", succAgain.ordinal == succU.ordinal);
      check("succ link still pred", succAgain.array.length() == 5
          && succAgain.array.read(4) == pred);

      // (-) Dead predecessor is spliced out, never published as a link.
      Fiber fin = fiber();
      check("pred finalize wins",
          Weak.finalizeExplicit(fin, pred) == Abi.RETURN && fin.w[0] == 1);
      Unpacked succAfter = unpack("succ-after-pred-death", succ);
      check("succ ptrs after pred death", succAfter.array.length() == 4
          && succAfter.array.read(1) == sKey);
      check("heapLink succ after pred death", Weak.heapLink(succ) == null);

      // (-) The dead predecessor itself decodes as DEAD_WEAK, no refs.
      Unpacked deadU = unpack("pred-dead", pred);
      check("pred dead shape", u32(deadU.struct, 8) == 1 && deadU.array.length() == 0);

      // (-) Null inspection refuses with NullPointerException.
      boolean npeLink = false;
      try {
        Weak.heapLink(null);
      } catch (NullPointerException e) {
        npeLink = true;
      }
      check("heapLink null refused", npeLink);
      boolean npeArgs = false;
      try {
        Weak.heapPtrArgs(null);
      } catch (NullPointerException e) {
        npeArgs = true;
      }
      check("heapPtrArgs null refused", npeArgs);

      // (-) Stale pre-reset shell: epoch mismatch publishes no link.
      Weak.resetForTest();
      check("heapLink stale shell null", Weak.heapLink(succ) == null);
      Unpacked staleU = unpack("succ-stale", succ);
      check("succ stale ptrs no link", staleU.array.length() == 4
          && staleU.array.read(1) == sKey && staleU.array.read(2) == sVal);
    } finally {
      Weak.resetForTest();
    }

    System.out.println("UnpackWeakLinkCheck: " + passed + " checks passed");
  }
}
