#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Exercise the bounded timing driver with a tiny real Java executable JAR."""
from __future__ import annotations

import hashlib
import json
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
import measure_jar_startup

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "scripts" / "measure_jar_startup.py"
JAVA_HOME_VALUE = os.environ.get("JAVA_HOME")
JAVA_HOME = (Path(JAVA_HOME_VALUE).resolve() if JAVA_HOME_VALUE
             else (Path(shutil.which("java")).resolve().parent.parent
                   if shutil.which("java") else Path("/missing-jdk")))
JAVA = JAVA_HOME / "bin" / "java"
JAVAC = JAVA_HOME / "bin" / "javac"
JAR = JAVA_HOME / "bin" / "jar"

FIXTURE = r'''import java.nio.file.*;
import java.util.*;
public final class Fixture {
  public static void main(String[] args) throws Exception {
    if (args.length > 0 && args[0].equals("timeout")) Thread.sleep(5000);
    String trace = null;
    for (String arg : ManagementFactoryArgs.input()) {
      if (arg.startsWith("-Dghcjvm.startup.trace=")) trace = arg.substring(arg.indexOf('=') + 1);
    }
    if (args.length == 0 || !args[0].equals("missing")) {
      String pid = Long.toString(ProcessHandle.current().pid());
      String phases = "[{\"name\":\"jar_read\",\"count\":1,\"inclusive_ns\":10,\"exclusive_ns\":10},"
        + "{\"name\":\"metadata_parse\",\"count\":1,\"inclusive_ns\":10,\"exclusive_ns\":10},"
        + "{\"name\":\"reachability_linking\",\"count\":1,\"inclusive_ns\":10,\"exclusive_ns\":10},"
        + "{\"name\":\"generated_class_load_init\",\"count\":1,\"inclusive_ns\":10,\"exclusive_ns\":10},"
        + "{\"name\":\"rts_init\",\"count\":1,\"inclusive_ns\":10,\"exclusive_ns\":10},"
        + "{\"name\":\"haskell_run_main_io\",\"count\":1,\"inclusive_ns\":10,\"exclusive_ns\":10},"
        + "{\"name\":\"shutdown\",\"count\":1,\"inclusive_ns\":10,\"exclusive_ns\":10}]";
      String flags = "[\"-Xmx128m\",\"-XX:ActiveProcessorCount=1\","
        + "\"-XX:ReservedCodeCacheSize=64m\",\"-XX:-UsePerfData\",\"-Xrs\","
        + "\"-Dghcjvm.reexec.xrs=true\"]";
      String first = "{\"image_id\":\"one\",\"pid\":" + pid
        + ",\"boundary\":\"before_exec\",\"clock\":\"local_System.nanoTime\","
        + "\"exit_status\":null,\"phases\":[],\"safe_vm_flags\":[],\"trace_configured\":true,"
        + "\"unattributed\":\"JVM startup/exec overhead and other untimed launcher/runtime work; compare only outer wall time\"}";
      String second = "{\"image_id\":\"two\",\"pid\":" + pid
        + ",\"boundary\":\"image_exit\",\"clock\":\"local_System.nanoTime\","
        + "\"exit_status\":0,\"phases\":" + phases + ",\"safe_vm_flags\":" + flags
        + ",\"trace_configured\":true,"
        + "\"unattributed\":\"JVM startup/exec overhead and other untimed launcher/runtime work; compare only outer wall time\"}";
      Files.writeString(Path.of(trace), first + "\n" + second + "\n");
    }
    String output = args.length > 0 && args[0].equals("missing-lf") ? "Hello JVM!" : "Hello JVM!\n";
    System.out.write(output.getBytes(java.nio.charset.StandardCharsets.UTF_8));
  }
  static final class ManagementFactoryArgs {
    static List<String> input() {
      return java.lang.management.ManagementFactory.getRuntimeMXBean().getInputArguments();
    }
  }
}
'''


class DriverLifecycleTimingCheck(unittest.TestCase):
    def test_cpu_limit_respects_inherited_hard_ceiling_below_timeout(self) -> None:
        # The admitted controller gives this driver a 60-second hard cap.
        # A 120-second wall timeout must not make preexec_fn raise that cap.
        self.assertEqual(measure_jar_startup.effective_cpu_limits(121, (60, 60)),
                         (60, 60))

    def test_cpu_limit_preserves_lower_inherited_soft_cap(self) -> None:
        self.assertEqual(measure_jar_startup.effective_cpu_limits(121, (20, 60)),
                         (20, 60))

    def test_optional_driver_lifecycle_intervals_use_parent_clock_order(self) -> None:
        stages = measure_jar_startup.driver_lifecycle_stages(100, {
            "spawn_return": 110,
            "streams_drained": 160,
            "sampler_joined": 163,
            "cleanup_done": 168,
            "orphan_check_done": 170,
        })
        self.assertEqual(stages["clock"], "parent_time.perf_counter_ns")
        self.assertEqual(stages["stages_ns"], {
            "spawn_call": 10,
            "child_and_stream_drain": 50,
            "sampler_stop_and_join": 3,
            "owned_process_cleanup": 5,
            "orphan_check": 2,
        })
        self.assertEqual(stages["elapsed_ns"], 70)
        self.assertIn("not Java-only time", stages["meaning"])

    def test_driver_lifecycle_refuses_nonmonotone_checkpoints(self) -> None:
        with self.assertRaisesRegex(ValueError, "clock moved backwards"):
            measure_jar_startup.driver_lifecycle_stages(100, {
                "spawn_return": 110,
                "streams_drained": 160,
                "sampler_joined": 163,
                "cleanup_done": 162,
                "orphan_check_done": 170,
            })


@unittest.skipUnless(JAVA.is_file() and JAVAC.is_file() and JAR.is_file(), "pinned JDK 25 required")
class JarStartupTimingCheck(unittest.TestCase):

    def test_unavailable_rss_sample_stops_live_owned_process(self) -> None:
        proc = mock.Mock()
        proc.pid = 48123
        proc.poll.return_value = None
        stop = threading.Event()
        result: dict[str, object] = {}
        unavailable = subprocess.CompletedProcess([], 1, stdout="", stderr="operation not permitted")
        with mock.patch.object(measure_jar_startup.subprocess, "run", return_value=unavailable), \
             mock.patch.object(measure_jar_startup.os, "killpg") as killpg:
            measure_jar_startup.sample_rss(proc, 1024, stop, result)
        self.assertIn("rss_sampling_error", result)
        self.assertTrue(result["rss_sampling_unknown"])
        self.assertEqual(result["rss_sample_count"], 0)
        killpg.assert_called_once_with(proc.pid, signal.SIGKILL)

    def setUp(self) -> None:
        self.temp = tempfile.TemporaryDirectory(prefix="ghcjvm-startup-driver-")
        self.root = Path(self.temp.name)
        source = self.root / "Fixture.java"
        source.write_text(FIXTURE, encoding="utf-8")
        subprocess.run([str(JAVAC), "--release", "25", "-d", str(self.root), str(source)],
                       check=True, timeout=30, capture_output=True)
        manifest = self.root / "MANIFEST.MF"
        manifest.write_text("Manifest-Version: 1.0\nMain-Class: Fixture\n\n", encoding="ascii")
        self.jar = self.root / "fixture.jar"
        subprocess.run([str(JAR), "--create", "--file", str(self.jar), "--manifest", str(manifest),
                        "-C", str(self.root), "Fixture.class", "-C", str(self.root), "Fixture$ManagementFactoryArgs.class"],
                       check=True, timeout=30, capture_output=True)

    def tearDown(self) -> None:
        self.temp.cleanup()

    def invoke(self, output: Path, *args: str, timeout: str = "5") -> subprocess.CompletedProcess[bytes]:
        env = {"PATH": "/usr/bin:/bin", "JAVA_HOME": str(JAVA_HOME), "LC_ALL": "C"}
        return subprocess.run(
            [sys.executable, "-B", str(DRIVER), "--java", str(JAVA), "--jar", str(self.jar),
             "--output", str(output), "--runs", "1", "--timeout", timeout,
             "--heap-cap", "128m", "--cpu-cap", "1", "--", *args],
            cwd=ROOT, env=env, capture_output=True, timeout=20, check=False,
        )

    def test_retains_raw_streams_and_accepts_complete_two_image_trace(self) -> None:
        output = self.root / "evidence"
        proc = self.invoke(output)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode("utf-8", "replace"))
        summary = json.loads((output / "summary.json").read_text(encoding="utf-8"))
        self.assertEqual(summary["jar_sha256"], hashlib.sha256(self.jar.read_bytes()).hexdigest())
        self.assertIn("no cache flush", summary["cache_policy"])
        run = summary["runs"][0]
        run_dir = output / "launch-01"
        self.assertEqual(run["launch_class"], "first_launch")
        self.assertTrue(run["accepted_trace"])
        self.assertEqual((run_dir / "stdout.bin").read_bytes(), b"Hello JVM!\n")
        self.assertEqual((run_dir / "stderr.bin").read_bytes(), b"")
        self.assertEqual(len(run["trace_records"]), 2)
        self.assertEqual(run["orphan_verdict"], "clean")
        self.assertIsNone(run["observed_peak_heap_bytes"])
        self.assertIsNotNone(run["observed_peak_rss_bytes"])
        self.assertTrue(any(arg.startswith("-Djava.io.tmpdir=") for arg in run["vm_flags"]))

    def test_relative_output_path_is_resolved_before_sandbox_launch(self) -> None:
        relative_output = Path("out") / f"startup-relative-{os.getpid()}-{threading.get_ident()}"
        output = ROOT / relative_output
        try:
            proc = self.invoke(relative_output)
            self.assertEqual(proc.returncode, 0, proc.stderr.decode("utf-8", "replace"))
            summary = json.loads((output / "summary.json").read_text(encoding="utf-8"))
            run = summary["runs"][0]
            self.assertTrue(run["accepted_trace"])
            self.assertEqual((output / "launch-01" / "stdout.bin").read_bytes(), b"Hello JVM!\n")
        finally:
            shutil.rmtree(output, ignore_errors=True)

    def test_missing_trace_is_rejected_but_raw_success_evidence_remains(self) -> None:
        output = self.root / "missing-trace"
        proc = self.invoke(output, "missing")
        self.assertEqual(proc.returncode, 1)
        run = json.loads((output / "launch-01" / "run.json").read_text(encoding="utf-8"))
        self.assertFalse(run["accepted"])
        self.assertFalse(run["trace_present"])
        self.assertEqual(run["status"], 0)
        self.assertEqual((output / "launch-01" / "stdout.bin").read_bytes(), b"Hello JVM!\n")

    def test_missing_stdout_newline_is_rejected_and_raw_output_is_retained(self) -> None:
        output = self.root / "missing-lf"
        proc = self.invoke(output, "missing-lf")
        self.assertEqual(proc.returncode, 1)
        run = json.loads((output / "launch-01" / "run.json").read_text(encoding="utf-8"))
        self.assertFalse(run["accepted"])
        self.assertEqual(run["stdout_bytes"], 10)
        self.assertEqual((output / "launch-01" / "stdout.bin").read_bytes(), b"Hello JVM!")

    def test_timeout_is_rejected_and_output_is_retained(self) -> None:
        output = self.root / "timeout"
        proc = self.invoke(output, "timeout", timeout="0.5")
        self.assertEqual(proc.returncode, 1)
        run = json.loads((output / "launch-01" / "run.json").read_text(encoding="utf-8"))
        self.assertTrue(run["timed_out"])
        self.assertFalse(run["accepted"])

    def test_measurement_stops_after_first_rejected_launch(self) -> None:
        output = self.root / "stop-after-rejection"
        with mock.patch.object(measure_jar_startup, "source_binding", return_value=("test", False)), \
             mock.patch.object(measure_jar_startup, "java_version", return_value="test JDK"), \
             mock.patch.object(measure_jar_startup, "run_one",
                               return_value={"launch_index": 1, "accepted": False}) as run_one:
            result = measure_jar_startup.main([
                "--java", str(JAVA), "--jar", str(self.jar), "--output", str(output),
                "--runs", "5",
            ])
        self.assertEqual(result, 1)
        run_one.assert_called_once()
        summary = json.loads((output / "summary.json").read_text(encoding="utf-8"))
        self.assertEqual(summary["requested_launch_count"], 5)
        self.assertTrue(summary["stopped_after_rejection"])
        self.assertEqual(len(summary["runs"]), 1)


if __name__ == "__main__":
    unittest.main()
