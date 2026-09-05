// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.Callable;

/** Runs STACK-001 .. STACK-012 and reports one verdict for the `stack` joint. */
public final class Main {

    /** Root-gate redirect. Unset keeps the tracked {@code results/} path. */
    static Path artifactDir(Path fallback) {
        String env = System.getenv("SPIKE_ARTIFACT_DIR");
        if (env != null && !env.isBlank()) {
            return Path.of(env);
        }
        return fallback;
    }

    /**
     * 2026-09-05 REPAIR. Every case now runs on a thread this spike CREATES
     * with an explicit stack size, so the size the grading code gets is SET
     * here rather than inferred from the launcher's {@code -Xss}. An
     * adversarial review defeated the old flag-reading guard in both
     * directions with {@code -XX:VMOptionsFile}, whose contents reach
     * {@code RuntimeMXBean.getInputArguments()} but are applied only after the
     * launcher has created the main thread. {@link HostEnv} then MEASURES this
     * thread, because a {@code Thread} stack size is documented as a hint.
     */
    public static void main(String[] args) throws Exception {
        long stackBytes = HostEnv.DECLARED_XSS_BYTES;
        for (String a : args) {
            // R7 for the environment guard itself: shrink the grading stack so
            // the measurement genuinely cannot sustain the suite. `make
            // negative` requires the guard to refuse to grade. Never passed on
            // the shipped path.
            if (a.startsWith("--r7-grading-stack-bytes=")) {
                stackBytes = Long.parseLong(a.substring("--r7-grading-stack-bytes=".length()));
            }
        }

        final long requested = stackBytes;
        final int[] code = { 1 };
        final Throwable[] err = { null };
        Runnable body = () -> {
            try {
                code[0] = grade(args, requested);
            } catch (Throwable t) {
                err[0] = t;
            }
        };
        Thread grading = new Thread(null, body, HostEnv.GRADING_THREAD, stackBytes);
        grading.start();
        grading.join();
        if (err[0] != null) throw new IllegalStateException("grading thread died", err[0]);
        System.exit(code[0]);
    }

    /** Runs on the sized grading thread. @return the process exit code. */
    private static int grade(String[] args, long requestedStackBytes) throws Exception {
        Path buildDir = Path.of(args.length > 0 && !args[0].startsWith("--") ? args[0] : "build");
        StringBuilder out = new StringBuilder();
        // The frozen contract is checked BEFORE the environment measurement,
        // because that measurement runs the Machine and the Machine's defaults
        // are the pinned thresholds. A drifted contract must abort first.
        String thresholds = Thresholds.verifyAgainstContract();
        HostEnv env = HostEnv.measure(requestedStackBytes);

        out.append("Goal 0001 / explicit stack spike (STACK-001..012)\n");
        out.append("frozen thresholds: ").append(thresholds).append('\n');
        out.append("jdk: ").append(System.getProperty("java.vm.version")).append('\n');
        out.append("forbidden mechanisms not used: sun.misc.Unsafe, JNI, private JVM APIs, "
                 + "Thread.stop/suspend/resume, Java interruption as Haskell async delivery, "
                 + "host stack introspection\n\n");

        List<Chk> all = new ArrayList<>();
        if (!env.insideDeclaredSupport()) {
            // Named UNRESOLVED before any case body. STACK-001's unboundedAccel
            // control overflows the Java stack on a host that cannot sustain the
            // suite; swallowing that SOE in Main.run is not an environment
            // assertion. The reason is now a measurement, not a parsed flag.
            Chk c = new Chk("HOST-ENV");
            c.unresolved("environment outside declared support: " + env.measuredVsRequired());
            all.add(c);
        } else {
            all.add(run("STACK-001", Cases::stack001));
            all.add(run("STACK-002", Cases::stack002));
            all.add(run("STACK-003", Cases::stack003));
            all.add(run("STACK-004", () -> Cases.stack004(buildDir)));
            all.add(run("STACK-005", Cases::stack005));
            all.add(run("STACK-006", Cases::stack006a));
            all.add(run("STACK-006/concurrent", Cases::stack006b));
            all.add(run("STACK-007", Cases2::stack007));
            all.add(run("STACK-008", Cases2::stack008));
            all.add(run("STACK-009", Cases2::stack009));
            all.add(run("STACK-010", Cases2::stack010));
            all.add(run("STACK-011", Cases2::stack011));
            all.add(run("STACK-012", Cases2::stack012));
        }

        // R7 control for the exit wiring itself, injected as DATA. `make negative`
        // requires this run to exit non-zero; if the verdict ever stops reaching
        // the exit code again, that target goes red. The shipped path never
        // passes this flag, and the forced run writes a SEPARATE artifact so it
        // cannot overwrite the real one.
        boolean forceRed = false;
        boolean smallStack = false;
        for (String a : args) {
            if (a.equals("--r7-force-red")) forceRed = true;
            if (a.startsWith("--r7-grading-stack-bytes=")) smallStack = true;
        }
        if (forceRed) {
            Chk c = new Chk("R7-FORCED-RED");
            c.arch("deliberate FAIL-ARCHITECTURE: exit-code wiring control", false);
            all.add(c);
        }

        for (Chk c : all) out.append(c.render()).append('\n');

        Map<String, Integer> tally = new LinkedHashMap<>();
        for (Chk c : all) tally.merge(c.verdict(), 1, Integer::sum);
        out.append("per-case verdicts: ").append(tally).append('\n');

        // Joint verdict. Order matters: architecture beats implementation beats
        // unresolved beats bound. A performance result can never lift a semantic
        // failure, and nothing here is a performance result.
        String joint;
        if (tally.containsKey("FAIL-ARCHITECTURE")) joint = "FAIL-ARCHITECTURE";
        else if (tally.containsKey("FAIL-IMPLEMENTATION")) joint = "FAIL-IMPLEMENTATION";
        else if (tally.containsKey("UNRESOLVED")) joint = "UNRESOLVED";
        else if (tally.containsKey("PASS-WITH-BOUND")) joint = "PASS-WITH-BOUND";
        else joint = "PASS";
        env.appendTo(out);
        out.append("JOINT stack: ").append(joint).append('\n');

        String text = out.toString();
        System.out.print(text);
        // Ungraded: varies with the compilation tier the probe reaches, so it is
        // printed for the record and kept OUT of the byte-compared artifact.
        System.out.println(env.measurementLine());
        Path results = artifactDir(Path.of("results"));
        Files.createDirectories(results);
        String artifact = "stack-cases.txt";
        if (forceRed) artifact = "r7-forced-red.txt";
        else if (smallStack) artifact = "r7-small-stack.txt";
        Files.writeString(results.resolve(artifact), text);

        // 2026-09-05. THE VERDICT MUST REACH THE EXIT CODE. Until now this spike
        // had no System.exit at all: `make check` returned 0 for every semantic
        // outcome, including `JOINT stack: FAIL-ARCHITECTURE`, so every recorded
        // "verified, exit 0" claim about this spike was empty. `run` below also
        // converts a thrown case into UNRESOLVED, so not even a crash escaped.
        // This is the same defect that was found in spikes/ffi.
        //
        // Exit non-zero on the three verdicts that are not a green result.
        // UNRESOLVED is one of them: a null is a result, and a result that
        // cannot be stated must not be reported to a gate as success.
        // The artifact is written FIRST, so a red run still leaves its evidence.
        boolean green = joint.equals("PASS") || joint.equals("PASS-WITH-BOUND");
        return green ? 0 : 1;
    }

    private static Chk run(String id, Callable<Chk> body) {
        try {
            return body.call();
        } catch (Throwable t) {
            // A blow-up is evidence, not a pass and not a semantic failure.
            Chk c = new Chk(id);
            c.unresolved("case threw " + t.getClass().getName() + ": " + t.getMessage());
            return c;
        }
    }
}
