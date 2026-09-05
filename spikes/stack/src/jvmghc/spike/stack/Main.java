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

    public static void main(String[] args) throws Exception {
        Path buildDir = Path.of(args.length > 0 ? args[0] : "build");
        StringBuilder out = new StringBuilder();
        HostEnv env = HostEnv.measure();

        out.append("Goal 0001 / explicit stack spike (STACK-001..012)\n");
        out.append("frozen thresholds: ").append(Thresholds.verifyAgainstContract()).append('\n');
        out.append("jdk: ").append(System.getProperty("java.vm.version")).append('\n');
        out.append("forbidden mechanisms not used: sun.misc.Unsafe, JNI, private JVM APIs, "
                 + "Thread.stop/suspend/resume, Java interruption as Haskell async delivery, "
                 + "host stack introspection\n\n");

        List<Chk> all = new ArrayList<>();
        if (!env.insideDeclaredSupport()) {
            // Named UNRESOLVED before any case body. STACK-001's unboundedAccel
            // control overflows the Java stack under -Xss512k / -Xint; swallowing
            // that SOE in Main.run is not an environment assertion.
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
        for (String a : args) if (a.equals("--r7-force-red")) forceRed = true;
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
        Path results = Path.of("results");
        Files.createDirectories(results);
        Files.writeString(
            results.resolve(forceRed ? "r7-forced-red.txt" : "stack-cases.txt"), text);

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
        System.exit(green ? 0 : 1);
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
