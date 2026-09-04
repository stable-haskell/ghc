// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack.probe;

import jvmghc.spike.stack.Rt;

/**
 * COMPLIANT but adversarial: a closure local exists, is spilled, and is never
 * read after the safe point. A liveness-blind "any closure-typed slot" rule
 * would reject this wrongly; the verifier must accept it.
 */
public final class DeadLocalBlock {
    private DeadLocalBlock() {}

    public static void run(SafePointApi.Slot frame) {
        Rt.Closure c = SafePointApi.mkClosure();
        frame.c = c;
        SafePointApi.use(c);
        SafePointApi.bounce(frame);        // c is dead here
        SafePointApi.use(frame.c);
    }
}
