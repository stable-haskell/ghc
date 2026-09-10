// SPDX-License-Identifier: Apache-2.0
package jvmghc.spike.ffi;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * Goal 0001 FFM falsification spike, cases FFI-001 .. FFI-010.
 *
 * Usage: Main &lt;libspike&gt; &lt;c-oracle-output&gt; &lt;results-dir&gt; &lt;toolchain-file&gt;
 */
public final class Main {

    /** True if any argument equals {@code flag}; position-independent. */
    static boolean hasFlag(String[] args, String flag) {
        for (String a : args) {
            if (flag.equals(a)) {
                return true;
            }
        }
        return false;
    }

    public static void main(String[] args) throws Throwable {
        if (args.length >= 1 && "--ffi006-repeats".equals(args[0])) {
            Path lib = Path.of(args[1]);
            int n = Integer.parseInt(args[2]);
            boolean rendezvous = !hasFlag(args, "--no-rendezvous");
            // The release variant is what actually flaked the tracked
            // artifact: its `samples` field flipped between nonzero and zero,
            // and on zero the emitter still printed holderAlwaysA=true -- a
            // verdict over no observations. `repeats` only ever exercised the
            // primary call, so the flaky measurement had no instrument.
            boolean release = hasFlag(args, "--release");
            Native.init(lib);
            int flips = 0;
            int vacuous = 0;
            for (int i = 0; i < n; i++) {
                Defects.unsafeCallReleasesCapability = release;
                String o;
                try {
                    o = Cases2.unsafeLongCall(400_000L, rendezvous);
                } finally {
                    Defects.unsafeCallReleasesCapability = false;
                }
                boolean retain = Cases2.retentionHolds(o);
                boolean noSamples = o.contains("samples=zero");
                if (noSamples) {
                    vacuous++;
                }
                System.out.println("run=" + i + " retain=" + retain
                        + " samples=" + (noSamples ? "zero" : "nonzero")
                        + " rendezvous=" + rendezvous + " release=" + release
                        + " " + o);
                if (release ? noSamples : !retain) {
                    flips++;
                }
            }
            System.out.println("N=" + n + " flips=" + flips
                    + " vacuous_zero_sample_runs=" + vacuous
                    + " rule-of-three-bound~=" + (3.0 / n)
                    + " rendezvous=" + rendezvous + " release=" + release);
            System.exit(flips == 0 ? 0 : 1);
            return;
        }
        Path lib = Path.of(args[0]);
        Path oracleOut = Path.of(args[1]);
        Path results = Path.of(args[2]);
        Path toolchain = Path.of(args[3]);
        Files.createDirectories(results);

        Native.init(lib);

        // FFI-009's unsupported-path probe runs out of process because its
        // outcome may be a fatal VM error.
        String staleStub = classifyChild(lib, "stale-stub", "FFI-009",
                "after-close-returned=" + Upcalls.REJECTED, "after-close-returned=",
                "UAF stale-stub arena-closed=true");
        String wrongLayout = classifyChild(lib, "wrong-layout", "FFI-001", null, "returned=",
                "UAF wrong-layout linked=true");
        String reinterpret = classifyChild(lib, "reinterpret", "FFI-008", null,
                "read-after-free=", "UAF reinterpret arena-closed=true");

        Cases.ffi001(oracleOut, wrongLayout);
        Cases.ffi002();
        control("FFI-002", "dropRootBeforeDowncall",
                () -> Defects.dropRootBeforeDowncall = true,
                Cases::ffi002Holds,
                () -> Defects.dropRootBeforeDowncall = false,
                "result=42,rootDeRefd=true,noCtlFailures=true",
                "rootDeRefd=false");
        Cases.ffi003();
        Cases.ffiAttachNest();
        control("FFI-003", "skipAttach",
                () -> Defects.skipAttach = true,
                Cases::ffi003Holds,
                () -> Defects.skipAttach = false,
                "r=42,attached=true,err=none",
                "attached=false");
        Cases.ffi004(200);
        Cases.ffi005();
        Cases2.ffi006();
        Cases2.ffi006Safepoint(3);
        Cases2.ffi007();
        Cases2.ffi008(reinterpret);
        control("FFI-008", "dontCloseArena",
                () -> Defects.dontCloseArena = true,
                Cases2::ffi008Holds,
                () -> Defects.dontCloseArena = false,
                "readRejected=IllegalStateException",
                "readValue=7");
        control("FFI-008", "useLiveSegmentInRejectedCall",
                () -> Defects.useLiveSegmentInRejectedCall = true,
                Cases2::ffi008CallRejectionHolds,
                () -> Defects.useLiveSegmentInRejectedCall = false,
                "rejected=IllegalStateException,touchDelta=0",
                "touchDelta=1");
        Cases2.ffi009(64, staleStub);
        Cases2.ffi010(256);

        if (Boolean.getBoolean("ffi.forceFail")) {
            Chk.ok("GATE", "forced_failure", false);
        }
        int code = write(results, oracleOut, toolchain, lib);
        System.exit(code);
    }

    /** A control probe reports WHAT it saw, not just whether it still held. */
    interface Probe { String run(); }

    /**
     * 2026-09-05 REPAIR. This wrapper used to hand Chk.control the string
     * "assertion-failed-as-required", which says nothing about the mechanism.
     * Every probe now returns a self-describing observation, and the control
     * must find {@code expectedFalsifier} in it before it counts as fired.
     *
     * @param heldMarker the observation that means the assertion STILL HOLDS
     * @param expectedFalsifier the outcome the injected defect must induce
     */
    private static void control(String caseId, String label, Runnable on, Probe probe,
                                Runnable off, String heldMarker, String expectedFalsifier) {
        on.run();
        String observed;
        try {
            observed = probe.run();
        } catch (Throwable t) {
            observed = "threw=" + t.getClass().getSimpleName();
        } finally {
            off.run();
        }
        Chk.control(caseId, label, observed.contains(heldMarker), observed, expectedFalsifier);
    }

    /**
     * Runs one UNSUPPORTED-path defect in a child JVM and classifies it.
     * {@code rejectMarker} is the output that would mean the platform refused
     * safely; {@code anyResultMarker} means it produced a value instead.
     */
    private static String classifyChild(Path lib, String mode, String caseId,
                                        String rejectMarker, String anyResultMarker,
                                        String reachedMarker) {
        try {
            String java = ProcessHandle.current().info().command().orElse("java");
            List<String> cmd = new ArrayList<>(List.of(java,
                    "--enable-native-access=ALL-UNNAMED",
                    "-XX:ErrorFile=build/hs_err_child_%p.log",
                    "-cp", System.getProperty("java.class.path"),
                    "jvmghc.spike.ffi.Uaf", lib.toString(), mode));
            ProcessBuilder pb = new ProcessBuilder(cmd).redirectErrorStream(true);
            Process p = pb.start();
            String out = new String(p.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
            boolean done = p.waitFor(60, TimeUnit.SECONDS);
            int code = done ? p.exitValue() : -1;
            if (!done) p.destroyForcibly();
            Chk.measure(caseId, mode + "_child_exit", code);
            for (String l : out.split("\n")) {
                String t = l.trim();
                if (!t.isBlank() && (t.startsWith("UAF") || t.startsWith("#")
                        || t.contains("SIG") || t.contains("Exception"))) {
                    Chk.measure(caseId, mode + "_child_out", t);
                }
            }
            if (rejectMarker != null && out.contains(rejectMarker)) return "REJECTED";
            if (out.contains(anyResultMarker)) return "DID-NOT-REJECT:returned-a-value";
            // 2026-09-05 review-696 finding 8. A non-zero exit was reported as
            // DID-NOT-REJECT unconditionally, so a child that never reached the
            // tested operation -- one that failed to load libspike, say --
            // satisfied a control whose expected falsifier is that prefix. The
            // control then fired for a reason unrelated to the platform's
            // refusal behaviour.
            //
            // A death only counts as "the platform did not refuse" if the child
            // got far enough to be refused. reachedMarker is printed by the
            // child immediately before the operation under test.
            if (code != 0) {
                if (out.contains(reachedMarker)) {
                    return "DID-NOT-REJECT:child-died-exit-" + code;
                }
                return "PROBE-NO-RESULT:died-before-reaching-operation-exit-" + code;
            }
            // 2026-09-05. The last two outcomes used to be labelled
            // DID-NOT-REJECT too. They are not evidence that the platform failed
            // to refuse -- they are evidence that the PROBE produced nothing --
            // and the controls that consume this string now require a genuine
            // DID-NOT-REJECT. Neither is treated as a rejection either, so this
            // stays fail-closed: both still make the control's assertion not
            // hold, and now make it a WRONG-FALSIFIER rather than a firing.
            return "PROBE-NO-RESULT";
        } catch (Exception e) {
            return "PROBE-ERROR";
        }
    }

    private static final List<String> IDS = List.of(
            "FFI-001", "FFI-002", "FFI-003", "FFI-004", "FFI-005",
            "FFI-006", "FFI-007", "FFI-008", "FFI-009", "FFI-010");

    /** @return 0 iff joint is a PASS variant and no graded assertion failed */
    private static int write(Path results, Path oracleOut, Path toolchain, Path lib)
            throws IOException {
        List<String> out = new ArrayList<>();
        out.add("# Goal 0001 FFM falsification spike (FFI-001 .. FFI-010)");
        out.add("# Graded, deterministic observations only. Timing- and");
        out.add("# environment-dependent numbers are in ffi-measurements.txt.");
        out.add("");
        out.addAll(Files.readAllLines(toolchain));
        out.add("");
        out.add("## observations");
        out.addAll(Chk.lines);
        out.add("");
        out.add("## per-case outcome");
        Map<String, Integer> tally = new LinkedHashMap<>();
        for (String id : IDS) {
            String o = Chk.outcome.getOrDefault(id, "UNRESOLVED");
            tally.merge(o, 1, Integer::sum);
            out.add(id + " = " + o);
            out.add(id + " basis: " + Chk.basis.getOrDefault(id, "not recorded"));
        }
        out.add("");
        out.add("## negative controls");
        out.add("controls = " + Chk.controls);
        out.add("controls_observed_failing = " + Chk.controlsFired);
        out.add("controls_vacuous = " + Chk.controlsVacuous);
        // A control that fired on something OTHER than the outcome its defect
        // induces is not a control either. Counted separately so it cannot hide
        // inside controls_vacuous.
        out.add("controls_wrong_falsifier = " + Chk.controlsWrongFalsifier);
        out.add("");
        out.add("## tally");
        out.add(tally.toString());
        out.add("failed_assertions_by_case = " + Chk.failed);

        String joint;
        if (Chk.failed.values().stream().anyMatch(v -> v > 0)) {
            joint = "FAIL-IMPLEMENTATION";
        } else if (tally.containsKey("FAIL-ARCHITECTURE")) {
            joint = "FAIL-ARCHITECTURE";
        } else if (tally.containsKey("UNRESOLVED")) {
            joint = "UNRESOLVED";
        } else if (tally.containsKey("PASS-WITH-BOUND")) {
            joint = "PASS-WITH-BOUND";
        } else {
            joint = "PASS";
        }
        out.add("joint_ffi = " + joint);

        Files.write(results.resolve("ffi-cases.txt"), out);
        List<String> meas = new ArrayList<>();
        meas.add("# Ungraded measurements. Not compared across runs.");
        meas.add("library = " + lib.getFileName());
        meas.add("c_oracle_output = " + oracleOut.getFileName());
        meas.addAll(Chk.measurements);
        Files.write(results.resolve("ffi-measurements.txt"), meas);

        System.out.println(String.join("\n", out));
        boolean passVariant = "PASS".equals(joint) || "PASS-WITH-BOUND".equals(joint);
        boolean anyFailed = Chk.failed.values().stream().anyMatch(v -> v > 0);
        return (passVariant && !anyFailed) ? 0 : 1;
    }
}
