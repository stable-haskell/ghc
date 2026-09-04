// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack.probe;

/**
 * DELIBERATE DEFECT for STACK-004: the closure never touches a named local; it
 * sits on the Java OPERAND STACK across the safe point call. Verifiers that
 * only look at local variables miss this.
 */
public final class HiddenStackBlock {
    private HiddenStackBlock() {}

    public static void run(SafePointApi.Slot frame) {
        SafePointApi.use2(SafePointApi.mkClosure(), SafePointApi.bounce(frame, 1));
    }
}
