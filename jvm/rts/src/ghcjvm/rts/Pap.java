// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * A partial application (Goal 0006; ADR 0013).
 *
 * <p>Payload is immutable after construction (final fields, safe publication).
 * {@link #fun} is the function value being applied; {@link #words} and
 * {@link #refs} hold already-captured arguments in declaration order with
 * representations in {@link #argReps}. {@link #arityLeft} is how many further
 * arguments are required before the function can enter.
 *
 * <p>Generic apply: when more arguments arrive, either build a larger PAP or,
 * when saturated, enter {@link #fun}. Oversaturation leaves surplus args for a
 * later APPLY frame (installed by the caller / codegen).
 */
public final class Pap {
  /** Descriptor; kind {@link Abi#PAP}. */
  public final Info info;
  /** The function (or PAP) being applied. */
  public final Object fun;
  /** Captured word-lane arguments. */
  public final long[] words;
  /** Captured reference-lane arguments. */
  public final Object[] refs;
  /** Representation of each captured argument, in order. */
  public final byte[] argReps;
  /** Arguments still required before {@link #fun} can enter. */
  public final int arityLeft;

  public Pap(Info info, Object fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    if (info == null || info.kind != Abi.PAP) {
      throw new IllegalArgumentException("PAP requires a PAP Info");
    }
    if (fun == null || arityLeft < 0) {
      throw new IllegalArgumentException("PAP fun and arityLeft");
    }
    if (argReps.length != words.length + refs.length) {
      throw new IllegalArgumentException("argReps length must equal words+refs");
    }
    this.info = info;
    this.fun = fun;
    this.words = words.clone();
    this.refs = refs.clone();
    this.argReps = argReps.clone();
    this.arityLeft = arityLeft;
  }

  /** A PAP Info with no code (heap object only; apply is runtime). */
  public static Info descriptor(String name) {
    return new Info(null, 0, Abi.PAP, name, 0, 0, 0, 0, 0, new byte[0]);
  }

  /**
   * Capture one more word argument. When {@link #arityLeft} becomes 0, returns
   * {@link #fun} for entry; otherwise returns a new PAP.
   */
  public Object applyWord(long w) {
    if (arityLeft <= 0) {
      throw new IllegalStateException("PAP is already saturated");
    }
    long[] nw = new long[words.length + 1];
    System.arraycopy(words, 0, nw, 0, words.length);
    nw[words.length] = w;
    byte[] nr = new byte[argReps.length + 1];
    System.arraycopy(argReps, 0, nr, 0, argReps.length);
    nr[argReps.length] = Abi.REP_INT;
    int left = arityLeft - 1;
    if (left == 0) {
      return fun;
    }
    return new Pap(info, fun, nw, refs, nr, left);
  }

  /**
   * Capture one more reference argument. Same saturation rule as
   * {@link #applyWord}.
   */
  public Object applyRef(Object r) {
    if (arityLeft <= 0) {
      throw new IllegalStateException("PAP is already saturated");
    }
    Object[] nrefs = new Object[refs.length + 1];
    System.arraycopy(refs, 0, nrefs, 0, refs.length);
    nrefs[refs.length] = r;
    byte[] nr = new byte[argReps.length + 1];
    System.arraycopy(argReps, 0, nr, 0, argReps.length);
    nr[argReps.length] = Abi.REP_REF;
    int left = arityLeft - 1;
    if (left == 0) {
      return fun;
    }
    return new Pap(info, fun, words, nrefs, nr, left);
  }
}
