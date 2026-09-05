// SPDX-License-Identifier: Apache-2.0
package jvmghc.spike.ffi;

/**
 * Negative-control switches.
 *
 * Each flag reintroduces one defect that an assertion in this spike claims to
 * guard against. The harness turns a flag on, re-runs the guarded assertion,
 * requires it to FAIL, and turns the flag back off. An assertion that has never
 * been observed failing is not a test, so every flag here is exercised.
 */
final class Defects {
    private Defects() {}

    /** FFI-001: link the struct with a well-formed but wrong field layout. */
    static boolean wrongStructLayout = false;
    /** FFI-002: drop the registered root before entering the native call. */
    static boolean dropRootBeforeDowncall = false;
    /** FFI-003: enter "Haskell" from the foreign thread without attaching. */
    static boolean skipAttach = false;
    /** FFI-004: re-enter the capability with a non-reentrant acquire. */
    static boolean nonReentrantCapability = false;
    /** FFI-004: pop the caller's roots on upcall entry. */
    static boolean upcallClobbersRoots = false;
    /** FFI-005: keep the capability across a call declared safe. */
    static boolean safeCallKeepsCapability = false;
    /** FFI-006: release the capability across a call declared unsafe. */
    static boolean unsafeCallReleasesCapability = false;
    /**
     * FFI-006: let fiber B run to completion before A enters the unsafe
     * call. That is the start-order race the retention observation used
     * to be; the graded path pins a rendezvous instead.
     */
    static boolean bCompletesBeforeAEntersCall = false;
    /**
     * FFI-006: sample cap.holder() after A has already left the call window
     * (the torn exit the old observer could see). Retention may still hold.
     */
    static boolean sampleHolderAfterTeardown = false;
    /** FFI-007: do not honour the cancel request on an interruptible frame. */
    static boolean interruptibleIgnoresCancel = false;
    /** FFI-007: do not actually send the Java interrupt, making the
     *  "interrupt did not shorten the call" observation vacuous. */
    static boolean skipJavaInterrupt = false;
    /**
     * FFI-007: let fiber B throwTo before A pushes the foreign frame.
     * That is the miss-the-push race the deque spin used to be; the
     * graded path pins a rendezvous instead. Observable as
     * {@code throwTo=not-in-foreign-call}.
     */
    static boolean bThrowToBeforeAPushes = false;
    /** FFI-008: never close the arena, so "use after close" is not tested. */
    static boolean dontCloseArena = false;
    /** FFI-008: hand a live segment to the call that must have been rejected. */
    static boolean useLiveSegmentInRejectedCall = false;
    /** FFI-009: publish the owner-scoped stub itself instead of a token. */
    static boolean publishRawStub = false;
    /** FFI-009: forget to revoke the token when the owner closes. */
    static boolean skipRevokeOnClose = false;
    /** FFI-010: back the bound fiber with a virtual thread. */
    static boolean boundFiberOnVirtualThread = false;
}
