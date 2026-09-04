// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack;

import java.util.ArrayList;
import java.util.List;

/**
 * Per-case bookkeeping. Deliberately blunt:
 * <ul>
 *   <li>A null result is UNRESOLVED and never rounded to PASS or FAIL.</li>
 *   <li>A negative control that was NOT observed failing makes the assertion it
 *       guards UNRESOLVED, because an assertion never seen to fail is not a
 *       test.</li>
 *   <li>An assertion registered with {@link #arch} maps a failure to
 *       FAIL-ARCHITECTURE, not FAIL-IMPLEMENTATION.</li>
 * </ul>
 */
public final class Chk {
    public final String id;
    public final List<String> assertions = new ArrayList<>();
    public final List<String> negativeControls = new ArrayList<>();
    public final List<String> notes = new ArrayList<>();

    private boolean failed;
    private boolean archFailed;
    private boolean unresolved;
    private boolean bounded;

    public Chk(String id) { this.id = id; }

    public boolean ok(String name, boolean cond) {
        assertions.add((cond ? "PASS  " : "FAIL  ") + name);
        if (!cond) failed = true;
        return cond;
    }

    /** An assertion whose failure means the baseline cannot satisfy the semantics. */
    public boolean arch(String name, boolean cond) {
        assertions.add((cond ? "PASS  " : "FAIL-ARCHITECTURE  ") + name);
        if (!cond) archFailed = true;
        return cond;
    }

    public void unresolved(String why) {
        assertions.add("UNRESOLVED  " + why);
        unresolved = true;
    }

    public void bound(String what) {
        notes.add("BOUND  " + what);
        bounded = true;
    }

    public void note(String what) { notes.add(what); }

    /**
     * Record a negative control. {@code observedFailing} must be true: the
     * guarded assertion has to be seen failing once the defect is reintroduced.
     */
    public void negControl(String name, boolean observedFailing, String detail) {
        negativeControls.add((observedFailing ? "OBSERVED-FAILING  " : "NOT-OBSERVED-FAILING  ")
                + name + " :: " + detail);
        if (!observedFailing) {
            unresolved = true;
            assertions.add("UNRESOLVED  negative control never fired for: " + name);
        }
    }

    public String verdict() {
        if (archFailed) return "FAIL-ARCHITECTURE";
        if (failed) return "FAIL-IMPLEMENTATION";
        if (unresolved) return "UNRESOLVED";
        if (bounded) return "PASS-WITH-BOUND";
        return "PASS";
    }

    public String render() {
        StringBuilder sb = new StringBuilder();
        sb.append(id).append("  ").append(verdict()).append('\n');
        for (String a : assertions) sb.append("    ").append(a).append('\n');
        for (String n : negativeControls) sb.append("    NEG  ").append(n).append('\n');
        for (String n : notes) sb.append("    ").append(n).append('\n');
        return sb.toString();
    }
}
