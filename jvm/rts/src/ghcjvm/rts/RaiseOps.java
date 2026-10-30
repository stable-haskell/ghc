// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Tiny typed bridge for terminal {@code raise#} / {@code raiseIO#}.
 *
 * <p>Pinned semantics ({@code rts/Exception.cmm}, terminal raise): the
 * payload is wrapped in the same carrier the {@code stg_raisezh} path
 * builds — an {@link HsException} tagged {@link HsException#USER} — and
 * recorded on the fiber via {@link Fiber#raise}. The existing dispatcher and unwind path consume that state; this
 * internal bridge adds no new exception carrier or instruction.
 *
 * <p>Returns the {@code f.raise} int status ({@link Abi#RAISE}, never
 * throws); does not force the payload, throw Java exceptions, clear
 * registers, or touch mask/fiber ownership/stack/CAF/shutdown/JMM; the
 * payload stays rooted via the existing {@link Fiber#raised} slot; the
 * original {@code f.raise} behavior is unchanged (including
 * {@code deliveringAsync=false} and overwrite-on-reraise); reuses the
 * existing {@link HsException#USER} constant and invents no new string
 * spelling of the tag.
 */
public final class RaiseOps {
  private RaiseOps() {}

  public static int raise(Fiber f, Object payload) {
    return f.raise(new HsException(HsException.USER, payload));
  }
}
