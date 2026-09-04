// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack.probe;

import jvmghc.spike.stack.Rt;

/**
 * COMPLIANT generated block: the closure is spilled into an explicit frame slot
 * before the safe point and reloaded from the frame afterwards. No closure
 * reference is live in a Java local or on the Java operand stack across the
 * safe point.
 */
public final class GoodBlock {
    private GoodBlock() {}

    public static void run(SafePointApi.Slot frame) {
        frame.c = SafePointApi.mkClosure();
        SafePointApi.bounce(frame);
        SafePointApi.use(frame.c);
    }

    /** A loop with a back-edge safe point; still spills each iteration. */
    public static void loop(SafePointApi.Slot frame, int n) {
        frame.c = SafePointApi.mkClosure();
        for (int i = 0; i < n; i++) {
            SafePointApi.bounce(frame);
            SafePointApi.use(frame.c);
        }
    }
}
