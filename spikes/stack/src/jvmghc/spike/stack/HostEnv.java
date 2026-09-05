// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack;

import java.lang.management.CompilationMXBean;
import java.lang.management.ManagementFactory;
import java.lang.management.RuntimeMXBean;
import java.util.List;
import java.util.Locale;

/**
 * Effective host JVM environment the stack joint was shown to depend on.
 *
 * <p>2026-09-05 REPAIR. The previous version READ
 * {@code RuntimeMXBean.getInputArguments()}, parsed {@code -Xss} out of it and
 * called the answer a measurement. It was not one, and an adversarial review
 * defeated it in BOTH directions with the plain product flag
 * {@code -XX:VMOptionsFile}: the file's contents DO reach
 * {@code getInputArguments()}, but the launcher parses them AFTER it has
 * created the main thread, so the reported {@code -Xss} and the stack the
 * grading thread actually had disagreed. {@code -Xss256k
 * -XX:VMOptionsFile=(-Xss1m)} printed {@code support=inside} on a 256k stack
 * and STACK-001/002 then threw {@code StackOverflowError} into
 * {@code Main.run}'s UNRESOLVED catch; {@code -Xss1m
 * -XX:VMOptionsFile=(-Xss512k)} printed {@code support=outside} on a 1m stack
 * and refused to grade a perfectly good host.
 *
 * <p>Two things changed. {@link Main} now SETS the grading stack itself, by
 * running every case on a thread constructed with an explicit
 * {@link #DECLARED_XSS_BYTES} stack size, so the launcher's {@code -Xss} no
 * longer decides anything. And this class MEASURES that thread instead of
 * reading a flag: it runs, on the grading thread, the deepest UNCAUGHT
 * Java-frame recursion the graded suite performs and observes whether it
 * completes. A {@code Thread} stack size is documented as a hint, so the
 * measurement is what decides; the hint alone would be another declaration.
 *
 * <p>The flag readout is kept, renamed {@code HOST-ENV declared-flags},
 * purely as corroboration. It is never an input to
 * {@link #insideDeclaredSupport()} for the stack dimension.
 */
final class HostEnv {
    /** Makefile {@code -Xss1m}, and the size {@link Main} gives the grading thread. */
    static final long DECLARED_XSS_BYTES = 1024L * 1024L;
    static final String DECLARED_XSS_TOKEN = "-Xss1m";

    /** Name of the thread every graded case runs on. */
    static final String GRADING_THREAD = "stack-spike-grading";

    // ------------------------------------------------------------- flag readout
    final List<String> inputArgs;
    final String xssToken;
    final long xssBytes;
    final boolean interpreted;
    final String tierFlag;
    final String vmName;
    final String vmVersion;
    final String vmInfo;
    final String compilerName;

    // ------------------------------------------------------------- measurement
    /** Thread the measurement was taken on. */
    final String threadName;
    /** Stack size {@link Main} asked for when it created that thread. */
    final long requestedStackBytes;
    /** Source depth of the deepest uncaught Java-frame recursion in the suite. */
    final int requiredDepth;
    /** True iff that recursion completed here without a host StackOverflowError. */
    final boolean headroomOk;
    /** Nested accelerator (Java) frames actually reached by that recursion. */
    final int measuredAccelFrames;
    /**
     * Nested frames of the smallest possible shape this thread sustained before
     * StackOverflowError. Depends on the compilation tier reached during the
     * probe, so it is a MEASUREMENT and is never written to the graded artifact.
     */
    final int usableProbeFrames;

    private HostEnv(List<String> inputArgs, String xssToken, long xssBytes,
                    boolean interpreted, String tierFlag, String vmName, String vmVersion,
                    String vmInfo, String compilerName, String threadName,
                    long requestedStackBytes, int requiredDepth, boolean headroomOk,
                    int measuredAccelFrames, int usableProbeFrames) {
        this.inputArgs = List.copyOf(inputArgs);
        this.xssToken = xssToken;
        this.xssBytes = xssBytes;
        this.interpreted = interpreted;
        this.tierFlag = tierFlag;
        this.vmName = vmName;
        this.vmVersion = vmVersion;
        this.vmInfo = vmInfo;
        this.compilerName = compilerName;
        this.threadName = threadName;
        this.requestedStackBytes = requestedStackBytes;
        this.requiredDepth = requiredDepth;
        this.headroomOk = headroomOk;
        this.measuredAccelFrames = measuredAccelFrames;
        this.usableProbeFrames = usableProbeFrames;
    }

    /**
     * Measure THIS thread. Must be called on the grading thread, before any
     * case runs.
     *
     * @param requestedStackBytes what {@link Main} asked the JVM for when it
     *     created this thread; recorded, never trusted.
     */
    static HostEnv measure(long requestedStackBytes) {
        RuntimeMXBean rt = ManagementFactory.getRuntimeMXBean();
        List<String> args = rt.getInputArguments();
        String xssToken = "unspecified";
        long xssBytes = -1L;
        boolean sawXint = false;
        String tierFlag = null;
        for (String a : args) {
            if (a.equals("-Xint") || a.startsWith("-Xint")) {
                sawXint = true;
            }
            // Compilation-tier flags. Unlike a thread stack size these ARE in
            // force for the whole run, so reading them is sound; they can only
            // NARROW the declared envelope, never widen it.
            if (a.equals("-Xcomp") || a.equals("-XX:-TieredCompilation")
                    || a.startsWith("-XX:TieredStopAtLevel=")) {
                tierFlag = a;
            }
            if (a.startsWith("-Xss") && a.length() > 4) {
                long n = parseSize(a.substring(4));
                if (n > 0) {
                    xssToken = a;
                    xssBytes = n;
                }
            } else if (a.startsWith("-XX:ThreadStackSize=")) {
                long kb = parseLong(a.substring("-XX:ThreadStackSize=".length()));
                if (kb > 0) {
                    xssToken = a;
                    xssBytes = kb * 1024L;
                }
            }
        }
        String vmInfo = String.valueOf(System.getProperty("java.vm.info"));
        String info = vmInfo.toLowerCase(Locale.ROOT);
        boolean interpreted = sawXint || info.contains("interpreted mode");
        if (tierFlag == null && info.contains("compiled mode")) {
            tierFlag = "java.vm.info=compiled mode";
        }
        CompilationMXBean comp = ManagementFactory.getCompilationMXBean();
        String compilerName = comp == null ? "none" : String.valueOf(comp.getName());

        int required = requiredDepth();
        int frames = -1;
        boolean ok;
        try {
            Machine.Config cfg = new Machine.Config();
            cfg.unboundedAccel = true;
            Machine m = new Machine(cfg);
            Rt.Fiber f = m.newFiber(Progs.deep(m, required));
            m.run(f);
            frames = f.maxAccelDepth;
            ok = true;
        } catch (StackOverflowError e) {
            ok = false;
        }

        return new HostEnv(
                args, xssToken, xssBytes, interpreted, tierFlag,
                String.valueOf(System.getProperty("java.vm.name")),
                String.valueOf(System.getProperty("java.vm.version")),
                vmInfo, compilerName,
                Thread.currentThread().getName(), requestedStackBytes,
                required, ok, frames, usableFrames());
    }

    /**
     * The deepest source recursion the graded suite drives through the
     * accelerator with the fuel bounce removed and the outcome NOT caught:
     * {@code Cases.stack001}'s {@code unboundedAccel} negative control, whose
     * {@code m.run(f)} sits outside any try. Read from the case's own depth
     * table, so raising the case raises the preflight with it. This is the
     * suite's real demand on the host Java stack, not a calibrated number.
     */
    static int requiredDepth() {
        int max = 0;
        for (int d : Cases.DEEP_DEPTHS) max = Math.max(max, d);
        return max;
    }

    /** Bounded recursion of the smallest possible shape. Returns frames reached. */
    private static int usableFrames() {
        try {
            return descend(0);
        } catch (StackOverflowError e) {
            return -1;
        }
    }

    private static int descend(int n) {
        try {
            return descend(n + 1);
        } catch (StackOverflowError e) {
            return n;
        }
    }

    /**
     * Is the joint's declared envelope actually in force HERE?
     *
     * <p>Stack: decided by {@link #headroomOk}, a measurement taken on the
     * grading thread. Compilation: decided by {@code java.vm.info} plus a
     * tier-flag scan that can only narrow.
     */
    boolean insideDeclaredSupport() {
        return headroomOk && !interpreted && tierFlag == null;
    }

    String measuredVsRequired() {
        return "measured on thread " + threadName
                + ": the suite's deepest uncaught accelerator recursion (source depth "
                + requiredDepth + ", fuel bounce removed) "
                + (headroomOk
                        ? "completed at " + measuredAccelFrames + " nested Java frames"
                        : "raised a host java.lang.StackOverflowError")
                + "; requested stack " + formatBytes(requestedStackBytes)
                + "; jit=" + jitLabel()
                + " vs required jit=on (not -Xint, no compilation-tier flag)";
    }

    String jitLabel() {
        if (interpreted) return "off (-Xint/interpreted)";
        if (tierFlag != null) return "restricted (" + tierFlag + ")";
        return "on";
    }

    /**
     * Ungraded companion to {@link #appendTo}. The usable-frame count depends on
     * which compilation tier the probe reached, so it varies run to run and must
     * NOT enter the byte-compared artifact. It is printed, not written.
     */
    String measurementLine() {
        return "HOST-ENV measurement (ungraded) usable-frames-smallest-shape="
                + (usableProbeFrames < 0 ? "unmeasured" : String.valueOf(usableProbeFrames))
                + " on thread " + threadName;
    }

    /** Lines to emit immediately before {@code JOINT stack:}. Deterministic. */
    void appendTo(StringBuilder out) {
        out.append("HOST-ENV measured thread=").append(threadName)
                .append(" requested-stack=").append(formatBytes(requestedStackBytes))
                .append(" deepest-uncaught-accel-source-depth=").append(requiredDepth)
                .append(" sustained=").append(headroomOk ? "yes" : "no")
                .append(" nested-java-frames=")
                .append(measuredAccelFrames < 0 ? "overflowed" : String.valueOf(measuredAccelFrames))
                .append('\n');
        out.append("HOST-ENV declared-flags xss=").append(formatBytes(xssBytes))
                .append(" (").append(xssToken).append(")")
                .append(" jit=").append(jitLabel())
                .append(" vm=").append(vmName).append(" ").append(vmVersion)
                .append(" info=").append(vmInfo)
                .append(" compiler=").append(compilerName)
                .append(" -- READ from the launcher, corroboration only:")
                .append(" -XX:VMOptionsFile contents reach this list but are applied")
                .append(" after the main thread exists, so it is not a stack measurement")
                .append('\n');
        out.append("HOST-ENV declared xss=").append(formatBytes(DECLARED_XSS_BYTES))
                .append(" (").append(DECLARED_XSS_TOKEN).append(")")
                .append(" jit=on (not -Xint)").append('\n');
        out.append("HOST-ENV support=")
                .append(insideDeclaredSupport() ? "inside" : "outside")
                .append('\n');
    }

    static String formatBytes(long n) {
        if (n < 0) return "unspecified";
        if (n % (1024L * 1024L) == 0) return (n / (1024L * 1024L)) + "m/" + n + " bytes";
        if (n % 1024L == 0) return (n / 1024L) + "k/" + n + " bytes";
        return n + " bytes";
    }

    /** JVM -Xss suffix: bytes, or k/m/g (binary). */
    static long parseSize(String spec) {
        if (spec == null || spec.isEmpty()) return -1L;
        char last = spec.charAt(spec.length() - 1);
        long mul = 1L;
        String num = spec;
        if (last == 'k' || last == 'K') {
            mul = 1024L;
            num = spec.substring(0, spec.length() - 1);
        } else if (last == 'm' || last == 'M') {
            mul = 1024L * 1024L;
            num = spec.substring(0, spec.length() - 1);
        } else if (last == 'g' || last == 'G') {
            mul = 1024L * 1024L * 1024L;
            num = spec.substring(0, spec.length() - 1);
        }
        long v = parseLong(num);
        if (v < 0) return -1L;
        return v * mul;
    }

    private static long parseLong(String s) {
        try {
            return Long.parseLong(s);
        } catch (NumberFormatException e) {
            return -1L;
        }
    }
}
