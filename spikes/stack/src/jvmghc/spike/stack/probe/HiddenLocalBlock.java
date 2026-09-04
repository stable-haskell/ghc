// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack.probe;

import jvmghc.spike.stack.Rt;

/**
 * DELIBERATE DEFECT for STACK-004: the closure is spilled into the frame, but a
 * copy is also kept in a Java local and read again after the safe point. That
 * local is liveness the runtime cannot see. The verifier must reject this.
 */
public final class HiddenLocalBlock {
    private HiddenLocalBlock() {}

    public static void run(SafePointApi.Slot frame) {
        Rt.Closure hidden = SafePointApi.mkClosure();
        frame.c = hidden;
        SafePointApi.bounce(frame);
        SafePointApi.use(hidden);          // hidden Java local read across the safe point
    }

    /** The same defect across a loop back-edge safe point. */
    public static void loop(SafePointApi.Slot frame, int n) {
        Rt.Closure hidden = SafePointApi.mkClosure();
        frame.c = hidden;
        for (int i = 0; i < n; i++) {
            SafePointApi.bounce(frame);
            SafePointApi.use(hidden);
        }
    }
}
