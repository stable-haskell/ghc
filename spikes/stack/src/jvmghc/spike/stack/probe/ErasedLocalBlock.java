// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack.probe;

import jvmghc.spike.stack.Rt;

/**
 * DELIBERATE DEFECT for STACK-004, R15: the same hidden local as
 * {@link HiddenLocalBlock}, laundered through a helper that returns
 * {@code Object}.
 *
 * <p>The verifier classified return values by DECLARED descriptor, so
 * {@code identity(Object)} returned OTHER however closure-shaped its argument
 * was, and the erased local -- live across the bounce exactly as in
 * {@code HiddenLocalBlock} -- was accepted. The compiled probe produced 0
 * findings and 0 unresolved; replacing the first line with a directly typed
 * {@code Rt.Closure} local produced 1 finding. Same defect, one cast apart.
 *
 * <p>The class contract says an unmodelled flow makes the method UNRESOLVED
 * (fail closed) rather than accepted. This path did neither.
 */
public final class ErasedLocalBlock {
    private ErasedLocalBlock() {}

    /** Launder the closure through a helper whose return type erases it. */
    public static Object identity(Object x) { return x; }

    public static void run(SafePointApi.Slot frame) {
        Object hidden = identity(SafePointApi.mkClosure());
        frame.c = (Rt.Closure) hidden;
        SafePointApi.bounce(frame);
        SafePointApi.use((Rt.Closure) hidden);   // erased local read across the safe point
    }
}
