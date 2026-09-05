// SPDX-License-Identifier: Apache-2.0
package jvmghc.spike.ffi;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Assertion, observation and negative-control ledger. */
final class Chk {
    private Chk() {}

    /** Graded, deterministic lines. Compared byte-for-byte across runs. */
    static final List<String> lines = new ArrayList<>();
    /** Timing-dependent or environment-dependent lines. Never graded. */
    static final List<String> measurements = new ArrayList<>();
    static final Map<String, Integer> failed = new LinkedHashMap<>();
    static final Map<String, String> outcome = new LinkedHashMap<>();
    static final Map<String, String> basis = new LinkedHashMap<>();
    static int controls = 0;
    static int controlsFired = 0;
    static int controlsVacuous = 0;
    static int controlsWrongFalsifier = 0;

    static void note(String c, String k, Object v) {
        lines.add(c + " " + k + "=" + v);
    }

    static void measure(String c, String k, Object v) {
        measurements.add(c + " " + k + "=" + v);
    }

    static boolean ok(String c, String k, boolean cond) {
        lines.add(c + " " + k + "=" + (cond ? "ok" : "FAILED"));
        if (!cond) failed.merge(c, 1, Integer::sum);
        return cond;
    }

    static boolean eq(String c, String k, Object expected, Object actual) {
        boolean same = String.valueOf(expected).equals(String.valueOf(actual));
        lines.add(c + " " + k + "=" + (same ? "ok" : "FAILED expected=" + expected + " actual=" + actual));
        if (!same) failed.merge(c, 1, Integer::sum);
        return same;
    }

    /**
     * Records one negative control.
     *
     * <p>2026-09-05 REPAIR. This used to record "fired" whenever the guarded
     * assertion merely STOPPED HOLDING, and never checked WHY. A review
     * replaced the defect branch of {@code startInterruptiblePair} with "never
     * start fiber B at all" -- no throwTo, no race, nothing induced -- and
     * still got {@code control[bThrowToBeforeAPushes]=fired},
     * {@code controls_vacuous = 0}, {@code joint_ffi = PASS-WITH-BOUND} and
     * exit 0. That is the WRONG-FALSIFIER hole c85a4aa closed in
     * spikes/classfile, left open here, on a helper EVERY control in this spike
     * goes through.
     *
     * @param stillHeld the guarded assertion with the defect switched ON. Must
     *     be false: the assertion has to be seen failing.
     * @param observed what the defect run actually produced
     * @param expectedFalsifier the substring {@code observed} must contain for
     *     this to count as a firing. Positive: it names the outcome the defect
     *     is supposed to induce, not merely the absence of the assertion.
     */
    static void control(String c, String label, boolean stillHeld, String observed,
                        String expectedFalsifier) {
        controls++;
        String verdict;
        if (stillHeld) {
            controlsVacuous++;
            verdict = "VACUOUS-assertion-still-held";
        } else if (!observed.contains(expectedFalsifier)) {
            controlsWrongFalsifier++;
            verdict = "WRONG-FALSIFIER expected=" + expectedFalsifier;
        } else {
            controlsFired++;
            verdict = "fired";
        }
        lines.add(c + " control[" + label + "]=" + verdict + " observed=" + observed);
        if (!"fired".equals(verdict)) failed.merge(c, 1, Integer::sum);
    }

    /** Sets a case outcome. A case with failed assertions may not be PASS. */
    static void verdict(String c, String o, String why) {
        int f = failed.getOrDefault(c, 0);
        if (f > 0 && o.startsWith("PASS")) {
            o = "FAIL-IMPLEMENTATION";
            why = "harness override: " + f + " failed assertion(s) in a case reported as PASS. " + why;
        }
        outcome.put(c, o);
        basis.put(c, why);
    }
}
