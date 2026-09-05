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
 * <p>Declared support is the envelope in which the joint was established:
 * Makefile {@code -Xss1m} and JIT on (not {@code -Xint}). That is a
 * narrowing of the claim, not a widening. Values are read from public
 * {@code java.lang.management} beans and system properties, not from the
 * Makefile and not via host stack introspection.
 */
final class HostEnv {
    /** Makefile {@code -Xss1m}. Do not widen. */
    static final long DECLARED_XSS_BYTES = 1024L * 1024L;
    static final String DECLARED_XSS_TOKEN = "-Xss1m";

    final List<String> inputArgs;
    final String xssToken;
    final long xssBytes;
    final boolean interpreted;
    final String vmName;
    final String vmVersion;
    final String vmInfo;
    final String compilerName;

    private HostEnv(List<String> inputArgs, String xssToken, long xssBytes,
                    boolean interpreted, String vmName, String vmVersion,
                    String vmInfo, String compilerName) {
        this.inputArgs = List.copyOf(inputArgs);
        this.xssToken = xssToken;
        this.xssBytes = xssBytes;
        this.interpreted = interpreted;
        this.vmName = vmName;
        this.vmVersion = vmVersion;
        this.vmInfo = vmInfo;
        this.compilerName = compilerName;
    }

    static HostEnv measure() {
        RuntimeMXBean rt = ManagementFactory.getRuntimeMXBean();
        List<String> args = rt.getInputArguments();
        String xssToken = "unspecified";
        long xssBytes = -1L;
        boolean sawXint = false;
        for (String a : args) {
            if (a.equals("-Xint") || a.startsWith("-Xint")) {
                sawXint = true;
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
        boolean interpreted = sawXint
                || vmInfo.toLowerCase(Locale.ROOT).contains("interpreted mode");
        CompilationMXBean comp = ManagementFactory.getCompilationMXBean();
        String compilerName = comp == null ? "none" : String.valueOf(comp.getName());
        return new HostEnv(
                args,
                xssToken,
                xssBytes,
                interpreted,
                String.valueOf(System.getProperty("java.vm.name")),
                String.valueOf(System.getProperty("java.vm.version")),
                vmInfo,
                compilerName);
    }

    boolean insideDeclaredSupport() {
        return xssBytes == DECLARED_XSS_BYTES && !interpreted;
    }

    String measuredVsRequired() {
        return "measured xss=" + formatBytes(xssBytes) + " (" + xssToken + ")"
                + " jit=" + jitLabel()
                + " vs required xss=" + formatBytes(DECLARED_XSS_BYTES)
                + " (" + DECLARED_XSS_TOKEN + ") jit=on (not -Xint)";
    }

    String jitLabel() {
        return interpreted ? "off (-Xint/interpreted)" : "on";
    }

    /** Lines to emit immediately before {@code JOINT stack:}. */
    void appendTo(StringBuilder out) {
        out.append("HOST-ENV measured xss=").append(formatBytes(xssBytes))
                .append(" (").append(xssToken).append(")")
                .append(" jit=").append(jitLabel())
                .append(" vm=").append(vmName).append(" ").append(vmVersion)
                .append(" info=").append(vmInfo)
                .append(" compiler=").append(compilerName).append('\n');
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
