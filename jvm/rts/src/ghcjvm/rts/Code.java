// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * The code of one module, or of one shard of it (ADR 0012 section 1).
 *
 * <p>A generated subclass selects a block method by label. Block methods are
 * instance methods of that subclass; code outside it reaches them only through
 * an {@link Info}. A block never calls another block's method.
 *
 * <p>A generated constructor builds its Info table with {@code this} as the
 * Code. That reference escapes before construction finishes, but only into
 * Info objects the constructor itself holds; the linker publishes them to a
 * fiber only after the constructor returns, on the linking thread.
 */
public abstract class Code {
  /**
   * Linker trust mark (Goal 0024 THUNK/PAP seam). False until the {@code
   * Linker} calls {@link #markTrusted} once, immediately after reflective
   * construction; hand-built Codes stay unmarked and their thunks refuse
   * observation fail-closed. Volatile: the mark is written on the linking
   * thread before publication and read by observing fibers. No global
   * registry, no class-name trust.
   */
  private volatile boolean trusted;

  /**
   * Wave 30C: cached {@link Dispatcher#usesDefaultUnwind} classification for
   * this instance's class, computed once per module (one {@code Code}
   * instance per module) instead of once per unwound frame via {@code
   * ClassValue.get}. The value is fixed for the class: generated {@code
   * RETURN_POINT} blocks that never override {@link #unwind} read true,
   * handler/frame codes that override it read false.
   */
  final boolean defaultUnwind = Dispatcher.usesDefaultUnwind(getClass());

  protected Code() {}

  /**
   * Mark this Code as linker-constructed. Called once by the {@code
   * Linker} immediately after reflective construction; never called for
   * hand-built Codes.
   */
  void markTrusted() {
    trusted = true;
  }

  /** Whether this Code carries the {@link #markTrusted} trust mark. */
  boolean isTrusted() {
    return trusted;
  }

  /** Run block {@code label} on {@code f} and return its status. */
  public abstract int run(int label, Fiber f);

  /**
   * W12-0/W12-4 cross-module direct-entry hooks: generated subclasses override
   * these with {@code tableswitch} dispatch into scalar {@code b<N>$direct}
   * methods, bypassing {@link Fiber#w}/{@link Fiber#r} array traffic while
   * allowing C2 receiver-type-profiled inlining across dynamically linked
   * modules. Hand-written {@link Code} subclasses fall back to {@link #run}.
   */
  public int runDirect0(int label, Fiber f) {
    return run(label, f);
  }

  public int runDirectW1(int label, Fiber f, long w0) {
    f.w[0] = w0;
    return run(label, f);
  }

  public int runDirectW2(int label, Fiber f, long w0, long w1) {
    f.w[0] = w0;
    f.w[1] = w1;
    return run(label, f);
  }

  public int runDirectW3(int label, Fiber f, long w0, long w1, long w2) {
    f.w[0] = w0;
    f.w[1] = w1;
    f.w[2] = w2;
    return run(label, f);
  }

  public int runDirectR1(int label, Fiber f, Object r0) {
    f.r[0] = r0;
    return run(label, f);
  }

  public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
    f.r[0] = r0;
    f.r[1] = r1;
    return run(label, f);
  }

  public int runDirectR3(int label, Fiber f, Object r0, Object r1, Object r2) {
    f.r[0] = r0;
    f.r[1] = r1;
    f.r[2] = r2;
    return run(label, f);
  }

  public int runDirectW1R1(int label, Fiber f, long w0, Object r0) {
    f.w[0] = w0;
    f.r[0] = r0;
    return run(label, f);
  }

  public int runDirectW2R1(int label, Fiber f, long w0, long w1, Object r0) {
    f.w[0] = w0;
    f.w[1] = w1;
    f.r[0] = r0;
    return run(label, f);
  }

  public int runDirectW1R2(int label, Fiber f, long w0, Object r0, Object r1) {
    f.w[0] = w0;
    f.r[0] = r0;
    f.r[1] = r1;
    return run(label, f);
  }

  /**
   * W13-3 2-lane {@code Addr#} direct-entry trampolines: unboxed
   * {@code (Object owner, long offset)} workers bypass {@code new Addr}
   * allocation across calls and returns. The default legs box each lane pair
   * with {@link Addr#box} into the canonical registers ({@code f.r[0]} (and
   * {@code f.r[1]} for {@code Addr2}) hold the boxed {@code Addr}, {@code
   * f.w[0]} holds the first word argument) and bounce through {@link #run};
   * this matches the boxed {@code b<N>} prologue exactly, so handwritten
   * {@code Code} subclasses observe the same register image as the generated
   * {@code b<N>$addr2} adapters (which box the same lanes before tail-calling
   * {@code b<N>$direct}). Generated subclasses override with {@code
   * tableswitch} dispatch into scalar {@code b<N>$addr2} methods for
   * C2-profiled inlining. The single-{@code Addr#} shapes cover scan/copy
   * workers {@code (Addr#, Int#) -> ...}; the double-{@code Addr#} shapes
   * cover {@code (Addr#, Addr#, Int#) -> ...}.
   */
  public int runDirectAddrW1(int label, Fiber f, Object addrOwner, long addrOffset, long w0) {
    f.r[0] = Addr.box(addrOwner, addrOffset);
    f.w[0] = w0;
    return run(label, f);
  }

  public int runDirectAddr2W1(
      int label, Fiber f, Object aOwner, long aOff, Object bOwner, long bOff, long w0) {
    f.r[0] = Addr.box(aOwner, aOff);
    f.r[1] = Addr.box(bOwner, bOff);
    f.w[0] = w0;
    return run(label, f);
  }

  public int runDirectAddr(int label, Fiber f, Object addrOwner, long addrOffset) {
    f.r[0] = Addr.box(addrOwner, addrOffset);
    return run(label, f);
  }

  public int runDirectAddr2(
      int label, Fiber f, Object aOwner, long aOff, Object bOwner, long bOff) {
    f.r[0] = Addr.box(aOwner, aOff);
    f.r[1] = Addr.box(bOwner, bOff);
    return run(label, f);
  }

  /** The descriptor of block {@code label}. */
  public abstract Info info(int label);

  /**
   * Pop this frame during {@link Abi#RAISE}. The default pops the Info and
   * its declared slots and keeps unwinding. A handler returns
   * {@link Abi#CONTINUE} with {@code f.next} set.
   */
  public int unwind(Fiber f) {
    if (f.stackDepthRefs() == 0) {
      throw unwindEmpty();
    }
    Info i = f.topInfo();
    f.popFrame(i);
    return Abi.RAISE;
  }

  /*
   * Note [B3 Caf Closure Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The default unwind tail above stays a depth check plus a frame pop
   * with no refusal text inline (see Note [B3 Caf Closure Inline Budget]
   * in {@link Pap}). The empty-stack refusal lives in the cold builder
   * below; the message is byte-identical to the inline throw it replaces.
   */

  /** Cold empty-stack unwind refusal (See Note [B3 Caf Closure Inline Budget]). */
  private static IllegalStateException unwindEmpty() {
    return new IllegalStateException("unwind of empty stack");
  }
}
