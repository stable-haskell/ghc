// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * A partial application (Goal 0006; ADR 0013).
 *
 * <p>Payload is immutable after construction (final fields, safe publication).
 * {@link #fun} is the {@link Info} of the function being applied; {@link #words}
 * and {@link #refs} hold already-captured arguments in lane order with
 * representations in {@link #argReps}. {@link #arityLeft} is how many further
 * arguments are required before the function can enter.
 *
 * <p>Generic apply: when more arguments arrive, either build a larger PAP or,
 * when saturated, install captured arguments onto a {@link Fiber} and enter
 * {@link #fun}. Oversaturation leaves surplus args for a later APPLY frame
 * (installed by the caller / codegen).
 */
public final class Pap {
  /** Descriptor; kind {@link Abi#PAP}. */
  public final Info info;
  /** The function entry ({@link Info} of kind {@link Abi#FUNCTION}). */
  public final Info fun;
  /** Captured word-lane arguments. */
  public final long[] words;
  /** Captured reference-lane arguments. */
  public final Object[] refs;
  /** Representation of each captured argument, in order. */
  public final byte[] argReps;
  /** Arguments still required before {@link #fun} can enter. */
  public final int arityLeft;

  public Pap(Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    this(info, fun, words, refs, argReps, arityLeft, true);
  }

  /**
   * Construct a PAP over caller-owned env arrays whose <em>elements</em> may
   * still be filled before the PAP escapes (recursive escaping local fun
   * values). The array <em>references</em> are final (ADR 0013 §3); only
   * slots are written, and codegen must complete every {@code aastore}/{@code
   * lastore}/{@code bastore} before the PAP is published beyond the
   * constructing carrier.
   */
  public static Pap sharingEnv(
      Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    return new Pap(info, fun, words, refs, argReps, arityLeft, false);
  }

  private Pap(
      Info info,
      Info fun,
      long[] words,
      Object[] refs,
      byte[] argReps,
      int arityLeft,
      boolean cloneArrays) {
    if (info == null || info.kind != Abi.PAP) {
      throw new IllegalArgumentException("PAP requires a PAP Info");
    }
    if (fun == null || fun.kind != Abi.FUNCTION || arityLeft < 0) {
      throw new IllegalArgumentException("PAP fun must be a FUNCTION Info with non-negative arityLeft");
    }
    if (argReps == null || words == null || refs == null) {
      throw new IllegalArgumentException("PAP requires non-null env arrays");
    }
    if (argReps.length != words.length + refs.length) {
      throw new IllegalArgumentException("argReps length must equal words+refs");
    }
    this.info = info;
    this.fun = fun;
    this.words = cloneArrays ? words.clone() : words;
    this.refs = cloneArrays ? refs.clone() : refs;
    this.argReps = cloneArrays ? argReps.clone() : argReps;
    this.arityLeft = arityLeft;
  }

  /** A PAP Info with no code (heap object only; apply is runtime). */
  public static Info descriptor(String name) {
    return new Info(null, 0, Abi.PAP, name, 0, 0, 0, 0, 0, new byte[0]);
  }

  /**
   * A function value: a PAP with no captured arguments and {@code arityLeft}
   * equal to the function's formal arity (word + reference argument counts).
   */
  public static Pap ofFunction(Info fun) {
    if (fun == null || fun.kind != Abi.FUNCTION) {
      throw new IllegalArgumentException("ofFunction requires a FUNCTION Info");
    }
    int arity = fun.wordArgs + fun.refArgs;
    return new Pap(descriptor(fun.name + "/pap"), fun, new long[0], new Object[0], new byte[0], arity);
  }

  /**
   * Result of a saturating apply: the entry to run and the full argument
   * vectors to install on the fiber before continuing.
   */
  public record Saturated(Info fun, long[] words, Object[] refs) {}

  /**
   * Capture one more word argument. When {@link #arityLeft} becomes 0, returns
   * a {@link Saturated} package; otherwise returns a new PAP.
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
      return new Saturated(fun, nw, refs.clone());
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
      return new Saturated(fun, words.clone(), nrefs);
    }
    return new Pap(info, fun, words, nrefs, nr, left);
  }

  /** Install saturated arguments onto {@code f} and set {@code f.next}. */
  public static int enter(Fiber f, Saturated sat) {
    long[] w = sat.words();
    Object[] r = sat.refs();
    if (w.length > Abi.REGISTER_CAPACITY || r.length > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    System.arraycopy(w, 0, f.w, 0, w.length);
    System.arraycopy(r, 0, f.r, 0, r.length);
    for (int i = w.length; i < Abi.REGISTER_CAPACITY; i++) {
      f.w[i] = 0L;
    }
    for (int i = r.length; i < Abi.REGISTER_CAPACITY; i++) {
      f.r[i] = null;
    }
    f.next = sat.fun();
    return Abi.CONTINUE;
  }
}
