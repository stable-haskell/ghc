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

    public static void main(String[] args) throws Throwable {
        if (args.length >= 1 && "--ffi006-repeats".equals(args[0])) {
            Path lib = Path.of(args[1]);
            int n = Integer.parseInt(args[2]);
            boolean rendezvous = args.length < 4 || !"--no-rendezvous".equals(args[3]);
            Native.init(lib);
            int flips = 0;
            for (int i = 0; i < n; i++) {
                String o = Cases2.unsafeLongCall(400_000L, rendezvous);
                boolean retain = Cases2.retentionHolds(o);
                System.out.println("run=" + i + " retain=" + retain + " rendezvous=" + rendezvous + " " + o);
                if (!retain) {
                    flips++;
                }
            }
            System.out.println("N=" + n + " flips=" + flips
                    + " rule-of-three-bound~=" + (3.0 / n)
                    + " rendezvous=" + rendezvous);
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
                "after-close-returned=" + Upcalls.REJECTED, "after-close-returned=");
        String wrongLayout = classifyChild(lib, "wrong-layout", "FFI-001", null, "returned=");
        String reinterpret = classifyChild(lib, "reinterpret", "FFI-008", null,
                "read-after-free=");

        Cases.ffi001(oracleOut, wrongLayout);
        Cases.ffi002();
        control("FFI-002", "dropRootBeforeDowncall",
                () -> Defects.dropRootBeforeDowncall = true,
                Cases::ffi002Holds,
                () -> Defects.dropRootBeforeDowncall = false);
        Cases.ffi003();
        control("FFI-003", "skipAttach",
                () -> Defects.skipAttach = true,
                Cases::ffi003Holds,
                () -> Defects.skipAttach = false);
        Cases.ffi004(200);
        Cases.ffi005();
        Cases2.ffi006();
        Cases2.ffi006Safepoint(3);
        Cases2.ffi007();
        Cases2.ffi008(reinterpret);
        control("FFI-008", "dontCloseArena",
                () -> Defects.dontCloseArena = true,
                Cases2::ffi008Holds,
                () -> Defects.dontCloseArena = false);
        control("FFI-008", "useLiveSegmentInRejectedCall",
                () -> Defects.useLiveSegmentInRejectedCall = true,
                Cases2::ffi008CallRejectionHolds,
                () -> Defects.useLiveSegmentInRejectedCall = false);
        Cases2.ffi009(64, staleStub);
        Cases2.ffi010(256);

        if (Boolean.getBoolean("ffi.forceFail")) {
            Chk.ok("GATE", "forced_failure", false);
        }
        int code = write(results, oracleOut, toolchain, lib);
        System.exit(code);
    }

    interface BoolProbe { boolean run(); }

    private static void control(String caseId, String label, Runnable on, BoolProbe probe, Runnable off) {
        on.run();
        boolean held;
        String observed;
        try {
            held = probe.run();
            observed = held ? "assertion-still-held" : "assertion-failed-as-required";
        } catch (Throwable t) {
            held = false;
            observed = t.getClass().getSimpleName();
        } finally {
            off.run();
        }
        Chk.control(caseId, label, held, observed);
    }

    /**
     * Runs one UNSUPPORTED-path defect in a child JVM and classifies it.
     * {@code rejectMarker} is the output that would mean the platform refused
     * safely; {@code anyResultMarker} means it produced a value instead.
     */
    private static String classifyChild(Path lib, String mode, String caseId,
                                        String rejectMarker, String anyResultMarker) {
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
            if (code != 0) return "DID-NOT-REJECT:child-died-exit-" + code;
            return "DID-NOT-REJECT:no-result";
        } catch (Exception e) {
            return "DID-NOT-REJECT:probe-error";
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
        out.add("controls_vacuous = " + (Chk.controls - Chk.controlsFired));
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
