// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack.probe;

import jvmghc.spike.stack.Rt;

/**
 * The generated-code surface the STACK-004 verifier reasons about. These are
 * ordinary Java methods compiled by javac; the probe blocks below them are
 * exactly what a code generator would emit, not a mock.
 */
public final class SafePointApi {
    private SafePointApi() {}

    /** One reference slot of an explicit frame. */
    public static final class Slot {
        public Rt.Closure c;
    }

    /** A semantic safe point. Any call to a method named "bounce" here. */
    public static void bounce(Slot frame) { }

    /** Safe point with a value result, so it can appear mid-expression. */
    public static int bounce(Slot frame, int x) { return x; }

    public static Rt.Closure mkClosure() { return null; }

    public static void use(Rt.Closure c) { }

    public static void use2(Rt.Closure c, int x) { }
}
