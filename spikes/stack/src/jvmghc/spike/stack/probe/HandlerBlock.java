// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack.probe;

import jvmghc.spike.stack.Rt;

/**
 * FAIL-CLOSED probe: a method with a Java exception handler. The verifier does
 * not model handler edges, so it must report this method UNRESOLVED rather than
 * accept it. Silently accepting unmodelled code would be the real defect.
 */
public final class HandlerBlock {
    private HandlerBlock() {}

    public static void run(SafePointApi.Slot frame) {
        Rt.Closure hidden = SafePointApi.mkClosure();
        try {
            frame.c = hidden;
            SafePointApi.bounce(frame);
        } catch (RuntimeException e) {
            SafePointApi.use(hidden);
        }
    }
}
