// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Tiny typed bridge for terminal {@code raise#} / {@code raiseIO#}.
 *
 * <p>Pinned semantics ({@code rts/Exception.cmm}, terminal raise): the
 * payload is wrapped in the same carrier the {@code stg_raisezh} path
 * builds — an {@link HsException} tagged {@link HsException#USER} — and
 * recorded on the fiber via {@link Fiber#raise}. Delegates to {@link
 * Fiber#raiseUser} so re-raising the identical payload object (the {@code
 * bracket_} rethrow path) reuses the fiber-private wrapper instead of
 * allocating a fresh {@code HsException} per frame; the wrapper identity is
 * unobservable (handlers receive {@link HsException#payload()}, never the
 * wrapper) and the cell is scrubbed when the fiber terminates
 * (INV-HEAP-002). The existing dispatcher and unwind path consume that
 * state; this internal bridge adds no new exception carrier or instruction.
 *
 * <p>Returns the {@code f.raise} int status ({@link Abi#RAISE} on a
 * valid raise, {@link Abi#FAULT} on a null payload; throws {@link
 * NullPointerException} on a null fiber); does not force the payload, clear
 * registers, or touch mask/fiber ownership/stack/CAF/shutdown/JMM; the
 * payload stays rooted via the existing {@link Fiber#raised} slot; the
 * original {@code f.raise} behavior is unchanged (including
 * {@code deliveringAsync=false} and overwrite-on-reraise); reuses the
 * existing {@link HsException#USER} constant and invents no new string
 * spelling of the tag.
 */
public final class RaiseOps {
  private RaiseOps() {}

  /**
   * Wave 290-e15: the one shared null-fiber misuse exception. The old
   * cold leg allocated a fresh trace-capturing {@code
   * NullPointerException} (carrier plus captured stack array) on every
   * misuse throw; this instance is built once at class load and simply
   * rethrown. The class and message are unchanged (plain {@code
   * NullPointerException}, no subclass), so misuse attribution and
   * {@code catch (NullPointerException)} sites observe identical
   * behavior; instance identity across throws is the only difference,
   * and no consumer can observe it (the throw site is a programming
   * error, not a Haskell value). The null-payload leg below keeps its
   * allocation-free {@link Fiber#fault} refusal untouched.
   */
  private static final NullPointerException NULL_FIBER_NPE =
      new NullPointerException("raise without a fiber");

  public static int raise(Fiber f, Object payload) {
    // Wave 289-e15: both misuse legs outlined into raiseCold (B3 hot/cold
    // split) so the hot raise body stays a peek + identity branch + raise,
    // comfortably under C2 inline budgets at raise# call sites.
    if (f == null || payload == null) {
      return raiseCold(f, payload);
    }
    // Wave 286-e12: identical-payload re-raise fast path (the bracket_
    // rethrow tower re-raises the same closure through every frame). When
    // the fiber-private cached USER wrapper already wraps this exact
    // payload object, raise it directly, skipping the raiseUser ->
    // wrapUserException hop (virtual call + payload() re-read) on the hot
    // rethrow leg. Verdict-identical: raiseUser would return this same
    // cached wrapper (Fiber.wrapUserException's identity check) and call
    // the same raise(); a different payload falls through unchanged.
    HsException cached = f.peekCachedUserExceptionForTest();
    if (cached != null && cached.payload() == payload) {
      return f.raise(cached);
    }
    return f.raiseUser(payload);
  }

  /** Cold misuse legs of {@link #raise}: null fiber throws, null payload faults. */
  private static int raiseCold(Fiber f, Object payload) {
    if (f == null) {
      throw NULL_FIBER_NPE;
    }
    // Fail closed: a null payload is not a Haskell value. Fault with
    // zero mutation (no wrapper allocated, no cache/raised/mask/delivery
    // touched) instead of arming a meaningless USER carrier.
    return f.fault("raise without an exception payload");
  }
}
