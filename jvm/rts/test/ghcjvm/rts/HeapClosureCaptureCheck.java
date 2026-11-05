// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Bounds, exact-prefix, and fresh-array checks for lexical closure captures. */
public final class HeapClosureCaptureCheck {
  private HeapClosureCaptureCheck() {}

  private static int checks;

  private static void check(String label, boolean ok) {
    if (!ok) throw new AssertionError("HeapClosureCaptureCheck: " + label);
    checks++;
  }

  private static void rejects(String label, Runnable action, Class<? extends Throwable> type) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(label, type.isInstance(failure));
      return;
    }
    check(label, false);
  }

  public static void main(String[] args) {
    long[] words = new long[Abi.REGISTER_CAPACITY];
    Object[] refs = new Object[Abi.REGISTER_CAPACITY];
    for (int i = 0; i < words.length; i++) {
      words[i] = 0x1020304050607080L + i;
      refs[i] = new Object();
    }

    long[] zeroWords = HeapClosureOps.captureWords(words, 0);
    Object[] zeroRefs = HeapClosureOps.captureRefs(refs, 0);
    check("empty word copy is fresh", zeroWords != words && zeroWords.length == 0);
    check("empty ref copy is fresh", zeroRefs != refs && zeroRefs.length == 0);

    long[] maxWords = HeapClosureOps.captureWords(words, Abi.REGISTER_CAPACITY);
    Object[] maxRefs = HeapClosureOps.captureRefs(refs, Abi.REGISTER_CAPACITY);
    check("max word prefix exact", maxWords.length == words.length && maxWords[63] == words[63]);
    check("max ref prefix exact", maxRefs.length == refs.length && maxRefs[63] == refs[63]);
    check("max copies are independent arrays", maxWords != words && maxRefs != refs);
    words[0]++;
    refs[0] = new Object();
    check("word prefix snapshot", maxWords[0] != words[0]);
    check("ref prefix snapshot", maxRefs[0] != refs[0]);

    long[] shortWords = HeapClosureOps.captureWords(words, 3);
    Object[] shortRefs = HeapClosureOps.captureRefs(refs, 3);
    check("short word prefix", shortWords.length == 3 && shortWords[2] == words[2]);
    check("short ref prefix", shortRefs.length == 3 && shortRefs[2] == refs[2]);

    rejects("negative word count", () -> HeapClosureOps.captureWords(words, -1),
        IllegalArgumentException.class);
    rejects("negative ref count", () -> HeapClosureOps.captureRefs(refs, -1),
        IllegalArgumentException.class);
    rejects("over-capacity word count",
        () -> HeapClosureOps.captureWords(
            new long[Abi.REGISTER_CAPACITY + 1], Abi.REGISTER_CAPACITY + 1),
        IllegalArgumentException.class);
    rejects("over-capacity ref count",
        () -> HeapClosureOps.captureRefs(
            new Object[Abi.REGISTER_CAPACITY + 1], Abi.REGISTER_CAPACITY + 1),
        IllegalArgumentException.class);
    rejects("past-length word count", () -> HeapClosureOps.captureWords(new long[2], 3),
        IllegalArgumentException.class);
    rejects("past-length ref count", () -> HeapClosureOps.captureRefs(new Object[2], 3),
        IllegalArgumentException.class);
    rejects("null word bank", () -> HeapClosureOps.captureWords(null, 0),
        NullPointerException.class);
    rejects("null ref bank", () -> HeapClosureOps.captureRefs(null, 0),
        NullPointerException.class);

    Info info = Info.constructor("Capture.ConN", 1,
        new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_REF, Abi.REP_REF},
        new String[] {"int", "int", "lifted", "lifted"});
    Con.ConN captured = new Con.ConN(info,
        HeapClosureOps.captureWords(words, 2), HeapClosureOps.captureRefs(refs, 2));
    check("canonical nested ConN class", captured.getClass() == Con.ConN.class);
    check("constructed copied word fields", captured.w(0) == words[0] && captured.w(1) == words[1]);
    check("constructed copied ref fields", captured.r(0) == refs[0] && captured.r(1) == refs[1]);

    System.out.println("HeapClosureCaptureCheck: " + checks + " checks passed");
  }
}
