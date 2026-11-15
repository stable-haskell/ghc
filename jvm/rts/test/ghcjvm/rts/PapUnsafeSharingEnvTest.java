// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * I2-7: {@link Pap#unsafeSharingEnv} skips the defensive clone; post-construct
 * mutation of the shared arrays is a documented, tested behaviour of that path
 * (codegen must seal before escape — see {@link Pap#seal}).
 */
public final class PapUnsafeSharingEnvTest {
  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "done", 0, 0, 0, 0);
    }
  }

  public static void main(String[] args) {
    Info fun = Info.block(new Done(), 0, Abi.FUNCTION, "f", 1, 0, 0, 0);
    long[] words = new long[1];
    Object[] refs = new Object[0];
    byte[] reps = new byte[] {Abi.REP_INT};
    Pap p = Pap.unsafeSharingEnv(Pap.descriptor("t/pap"), fun, words, refs, reps, 1);
    if (p.arrayWordsOrNull()[0] != 0L) {
      throw new AssertionError("expected zero before fill");
    }
    words[0] = 42L;
    if (p.arrayWordsOrNull()[0] != 42L) {
      throw new AssertionError("unsafeSharingEnv must share the array (no clone)");
    }
    Pap cloned = Pap.ofN(Pap.descriptor("t2/pap"), fun, words, refs, reps, 1);
    words[0] = 99L;
    if (cloned.arrayWordsOrNull()[0] != 42L) {
      throw new AssertionError("cloning constructor must snapshot");
    }
    Pap.seal(); // smoke: must not throw
    System.out.println("ok PapUnsafeSharingEnvTest");
  }
}
