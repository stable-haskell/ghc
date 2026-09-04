// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack.probe;

import jvmghc.spike.stack.Rt;

/**
 * DELIBERATE DEFECT for STACK-004, harder to see: the closure reaches the safe
 * point in a Java local only on ONE branch, and the two branches merge before
 * the safe point. A per-path analysis that does not merge tag states misses it.
 */
public final class MergeBlock {
    private MergeBlock() {}

    public static void run(SafePointApi.Slot frame, boolean b) {
        Rt.Closure x;
        if (b) {
            x = SafePointApi.mkClosure();
        } else {
            x = null;
        }
        frame.c = x;
        SafePointApi.bounce(frame);
        SafePointApi.use(x);               // hidden local, live only on one path
    }
}
