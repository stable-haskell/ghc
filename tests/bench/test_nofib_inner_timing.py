# SPDX-License-Identifier: Apache-2.0
"""nofib harness tests: in-sandbox inner-timing ruler (WO-NOFIB-A-RULER).

Covers the ``scripts/run_nofib.py`` inner ruler without touching the
external wall-clock fields: RTS ``-s`` elapsed parsing (native), the
``NOFIB_INNER_NS`` javaagent marker (JVM), stdout byte-identity
preservation, zero-overhead fallback when markers are absent, and the
GraalVM 25 Leyden wiring (``leyden_aot_supported`` probe, never a vendor
gate). Pure-python only: no ``java``/``ghc`` is ever executed.
"""
from __future__ import annotations

import hashlib
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

import run_nofib as nofib  # noqa: E402


RTS_STDERR = (
    b"program output line\n"
    b"      12,582,320 bytes allocated in the heap\n"
    b"       1,048,576 bytes copied during GC\n"
    b"  Total   time    0.009s  (  0.013s elapsed)\n"
    b"  Alloc   rate    1,234,567,890 bytes per MUT second\n"
    b"  Productivity  99.1% of total user, 99.2% of total elapsed\n"
)


def _agent_stderr(ns: int) -> bytes:
    return (
        b"OpenJDK 64-Bit Server VM warning: some log line\n"
        + f"NOFIB_INNER_NS={ns}\n".encode("ascii")
    )


class ParseTests(unittest.TestCase):
    def test_rts_elapsed_seconds_to_ms(self) -> None:
        self.assertAlmostEqual(nofib.parse_rts_inner_ms(RTS_STDERR), 13.0)

    def test_rts_elapsed_missing_is_none(self) -> None:
        self.assertIsNone(nofib.parse_rts_inner_ms(b"plain stderr\n"))
        self.assertIsNone(nofib.parse_rts_inner_ms(b""))
        self.assertIsNone(nofib.parse_rts_inner_ms(None))

    def test_rts_elapsed_unparenthesised_ignored(self) -> None:
        # A program echoing "0.999s elapsed" without parens must not fake
        # a marker; the genuine RTS trailer is parenthesised.
        self.assertIsNone(nofib.parse_rts_inner_ms(b"took 0.999s elapsed\n"))

    def test_rts_elapsed_last_match_wins(self) -> None:
        doubled = RTS_STDERR + b"  Total   time    0.001s  (  0.002s elapsed)\n"
        self.assertAlmostEqual(nofib.parse_rts_inner_ms(doubled), 2.0)

    def test_agent_marker_ns_to_ms(self) -> None:
        self.assertAlmostEqual(
            nofib.parse_agent_inner_ms(_agent_stderr(12_500_000)), 12.5)

    def test_agent_marker_missing_is_none(self) -> None:
        self.assertIsNone(nofib.parse_agent_inner_ms(b"no marker\n"))
        self.assertIsNone(nofib.parse_agent_inner_ms(b""))
        self.assertIsNone(nofib.parse_agent_inner_ms(None))

    def test_agent_marker_last_match_wins(self) -> None:
        doubled = _agent_stderr(9_000_000) + _agent_stderr(4_000_000)
        self.assertAlmostEqual(nofib.parse_agent_inner_ms(doubled), 4.0)

    def test_extract_unknown_kind_refuses(self) -> None:
        with self.assertRaises(ValueError):
            nofib.extract_inner_ms(b"x", "wall")


class ArgvTests(unittest.TestCase):
    def test_native_merges_into_existing_rts_block(self) -> None:
        argv = nofib.native_argv_with_inner(
            ["/bin/prog", "7", "+RTS", "-K1m", "-RTS"])
        self.assertEqual(
            argv, ["/bin/prog", "7", "+RTS", "-K1m", "-s", "-RTS"])

    def test_native_appends_fresh_block_without_rts(self) -> None:
        argv = nofib.native_argv_with_inner(["/bin/prog", "7"])
        self.assertEqual(argv, ["/bin/prog", "7", "+RTS", "-s", "-RTS"])

    def test_native_preserves_program_args(self) -> None:
        argv = nofib.native_argv_with_inner(["/bin/prog", "a", "b"])
        self.assertEqual(argv[1:3], ["a", "b"])

    def test_javaagent_spliced_behind_launcher(self) -> None:
        argv = nofib.with_inner_timer_argv(
            ["java", "-Xmx1g", "-jar", "p.jar", "7"], "/t/timer.jar")
        self.assertEqual(
            argv,
            ["java", "-javaagent:/t/timer.jar",
             "-Xmx1g", "-jar", "p.jar", "7"])

    def test_javaagent_none_is_identity(self) -> None:
        argv = ["java", "-jar", "p.jar"]
        self.assertEqual(nofib.with_inner_timer_argv(argv, None), argv)


class MiniBenchMixin:
    @staticmethod
    def _mini_bench(tmpdir: Path) -> nofib.NofibBenchmark:
        src = tmpdir / "src"
        src.mkdir(exist_ok=True)
        (src / "Main.hs").write_text(
            "module Main where\nmain = print 1\n", encoding="utf-8")
        make = {"fast_opts": ["1"], "norm_opts": None,
                "slow_opts": None, "prog_args": [],
                "srcs": None, "excluded_srcs": [],
                "hc_opts": [], "stdin_file": None, "text": ""}
        return nofib.NofibBenchmark(
            category="imaginary", name="mini", directory=src, make=make)

    @staticmethod
    def _rec(body: bytes, stderr: bytes = b"") -> object:
        class FakeRec:
            pass
        rec = FakeRec()
        rec.status = 0
        rec.ended = None
        rec.stdout = body
        rec.stderr = stderr
        return rec


class RunBenchmarkInnerTests(MiniBenchMixin, unittest.TestCase):
    def _run(self, tmpdir: Path, launches: list, **kwargs) -> tuple:
        bench = self._mini_bench(tmpdir)

        def fake_native(ghc, plan, extra, hc_opts, out_bin, obj_dir,
                        timeout, **kwargs):
            out_bin.write_bytes(b"bin")
            return {"status": "ok"}

        def fake_jvm(driver, bench_id, plan, extra, build_dir, out_jar,
                     timeout, hc_opts=None, **kwargs):
            out_jar.write_bytes(b"jar")
            return {"status": "ok"}

        queue = list(launches)
        seen_argv: list[list[str]] = []

        def fake_launch(argv, **kwargs):
            seen_argv.append(list(argv))
            return queue.pop(0)

        params = {"speed": "fast", "forks": 2, "ghc": "ghc", "java": "java",
                  "jdk": None, "driver": mock.Mock(),
                  "work_root": tmpdir / "work", "home": tmpdir / "home",
                  "run_timeout": 30.0, "compile_timeout": 60.0}
        params.update(kwargs)
        with (
            mock.patch.object(nofib, "compile_native",
                              side_effect=fake_native),
            mock.patch.object(nofib, "compile_jvm",
                              side_effect=fake_jvm),
            mock.patch.object(nofib, "native_readable",
                              return_value=[]),
            mock.patch.object(nofib, "launch_program",
                              side_effect=fake_launch),
        ):
            record = nofib.run_benchmark(bench, **params)
        return record, seen_argv

    def test_inner_markers_land_on_rows_and_medians(self) -> None:
        native_stderr = RTS_STDERR
        with tempfile.TemporaryDirectory() as tmp:
            record, seen = self._run(
                Path(tmp),
                [(self._rec(b"ok\n", native_stderr), 340.0),
                 (self._rec(b"ok\n", _agent_stderr(250_000_000)), 410.0),
                 (self._rec(b"ok\n", _agent_stderr(260_000_000)), 420.0),
                 (self._rec(b"ok\n", native_stderr), 342.0)],
                inner_timer_jar="/t/nofib-inner-timer.jar",
            )
        # Fork-interleaved ABBA: native-0, jvm-0, jvm-1, native-1.
        self.assertTrue(record["ok"])
        self.assertEqual(
            [row["inner_ms"] for row in record["native_runs"]], [13.0, 13.0])
        self.assertEqual(
            [row["inner_ms"] for row in record["jvm_runs"]], [250.0, 260.0])
        # External wall fields are untouched (longitudinal history).
        self.assertEqual(record["native_ms_median"], 341.0)
        self.assertEqual(record["jvm_ms_median"], 415.0)
        self.assertAlmostEqual(record["native_inner_ms"], 13.0)
        self.assertAlmostEqual(record["jvm_inner_ms"], 255.0)
        self.assertAlmostEqual(
            record["inner_ratio"], 255.0 / 13.0)
        # stdout byte-identity is exact on every fork.
        for row in record["native_runs"] + record["jvm_runs"]:
            self.assertEqual(row["stdout_bytes"], 3)
            self.assertEqual(
                row["stdout_sha256"],
                hashlib.sha256(b"ok\n").hexdigest())
        # Native timed argv carries +RTS -s; JVM argv carries -javaagent.
        native_argvs = [a for a in seen if a[0] != "java"]
        jvm_argvs = [a for a in seen if a[0] == "java"]
        self.assertTrue(
            all("-s" in a for a in native_argvs), seen)
        self.assertTrue(
            all(any(part.startswith("-javaagent:") for part in a)
                for a in jvm_argvs), seen)

    def test_missing_markers_fall_back_to_wall_only(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            record, _ = self._run(
                Path(tmp),
                [(self._rec(b"ok\n"), 340.0),
                 (self._rec(b"ok\n"), 410.0),
                 (self._rec(b"ok\n"), 420.0),
                 (self._rec(b"ok\n"), 342.0)],
            )
        self.assertTrue(record["ok"])
        self.assertTrue(
            all(row["inner_ms"] is None
                for row in record["native_runs"] + record["jvm_runs"]))
        self.assertIsNone(record["native_inner_ms"])
        self.assertIsNone(record["jvm_inner_ms"])
        self.assertIsNone(record["inner_ratio"])
        # Wall medians and the external ratio are intact (zero overhead).
        self.assertEqual(record["native_ms_median"], 341.0)
        self.assertEqual(record["jvm_ms_median"], 415.0)
        self.assertIsNotNone(record["ratio_jvm_native"])

    def test_native_inner_without_agent_jar(self) -> None:
        # The native RTS ruler never depends on the javaagent build.
        with tempfile.TemporaryDirectory() as tmp:
            record, seen = self._run(
                Path(tmp),
                [(self._rec(b"ok\n", RTS_STDERR), 340.0),
                 (self._rec(b"ok\n"), 410.0),
                 (self._rec(b"ok\n"), 420.0),
                 (self._rec(b"ok\n", RTS_STDERR), 342.0)],
            )
        self.assertTrue(record["ok"])
        self.assertAlmostEqual(record["native_inner_ms"], 13.0)
        self.assertIsNone(record["jvm_inner_ms"])
        self.assertIsNone(record["inner_ratio"])
        jvm_argvs = [a for a in seen if a[0] == "java"]
        self.assertTrue(
            all(not any(part.startswith("-javaagent:") for part in a)
                for a in jvm_argvs))

    def test_partial_markers_never_averaged_into_inner(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            record, _ = self._run(
                Path(tmp),
                [(self._rec(b"ok\n", RTS_STDERR), 340.0),
                 (self._rec(b"ok\n", _agent_stderr(250_000_000)), 410.0),
                 (self._rec(b"ok\n", _agent_stderr(260_000_000)), 420.0),
                 # Native fork 1 lost its marker (truncated stderr): the
                 # wall median still covers both forks, the inner median
                 # degrades to None instead of averaging fork 0 alone.
                 (self._rec(b"ok\n"), 342.0)],
                inner_timer_jar="/t/timer.jar",
            )
        self.assertTrue(record["ok"])
        self.assertEqual(record["native_ms_median"], 341.0)
        self.assertIsNone(record["native_inner_ms"])
        self.assertIsNone(record["inner_ratio"])


class SummarizeInnerTests(unittest.TestCase):
    def test_geomean_p50_p90(self) -> None:
        records = [
            {"ok": True, "inner_ratio": 2.0},
            {"ok": True, "inner_ratio": 8.0},
            {"ok": False, "inner_ratio": 100.0},
            {"ok": True, "inner_ratio": None},
        ]
        summary = nofib.summarize_inner(records)
        self.assertEqual(summary["benchmarks"], 2)
        self.assertAlmostEqual(summary["inner_geomean_ratio"], 4.0)
        self.assertAlmostEqual(summary["inner_p50"], 2.0)
        self.assertAlmostEqual(summary["inner_p90"], 8.0)

    def test_empty_is_stable_shape(self) -> None:
        summary = nofib.summarize_inner([{"ok": True, "inner_ratio": None}])
        self.assertEqual(summary["benchmarks"], 0)
        self.assertIsNone(summary["inner_geomean_ratio"])
        self.assertIsNone(summary["inner_p50"])
        self.assertIsNone(summary["inner_p90"])


class LeydenWiringTests(unittest.TestCase):
    def test_variant_mapping(self) -> None:
        self.assertEqual(nofib.aot_variant_for_jvm("temurin"), "temurin")
        self.assertEqual(nofib.aot_variant_for_jvm("graal"), "graalvm")
        with self.assertRaises(ValueError):
            nofib.aot_variant_for_jvm("hotspot")

    def test_resolve_suite_aot_maps_graal_to_probe_variant(self) -> None:
        with mock.patch.object(
                nofib, "suite_aot_state",
                return_value=(None, None, None)) as state:
            nofib.resolve_suite_aot(
                java="/bin/java", variant="graal",
                extra_jvm_flags=[], disabled=False)
        state.assert_called_once_with(
            java="/bin/java", variant="graalvm",
            extra_jvm_flags=[], disabled=False)

    def test_resolve_suite_aot_honours_no_aot_cache(self) -> None:
        with mock.patch.object(
                nofib, "suite_aot_state",
                return_value=(None, None, None)) as state:
            nofib.resolve_suite_aot(
                java="/bin/java", variant="temurin",
                extra_jvm_flags=[], disabled=True)
        state.assert_called_once_with(
            java="/bin/java", variant="temurin",
            extra_jvm_flags=[], disabled=True)

    def test_no_aot_cache_help_no_longer_excludes_graal(self) -> None:
        text = nofib.build_parser().format_help()
        self.assertIn("--no-aot-cache", text)
        self.assertNotIn("--jvm graal", text)

    def test_timer_build_degrades_without_toolchain(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.object(nofib.shutil, "which", return_value=None):
                self.assertIsNone(nofib.build_inner_timer_jar(
                    java="java", jdk=None, dest_dir=Path(tmp) / "timer"))

    def test_timer_build_rejects_tampered_source(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.object(
                    nofib, "HARNESS_DIR", Path(tmp)), \
                 mock.patch.object(nofib.shutil, "which",
                                   return_value="/bin/javac"):
                (Path(tmp) / "NofibInnerTimer.java").write_text(
                    "public class NofibInnerTimer {}\n", encoding="utf-8")
                self.assertIsNone(nofib.build_inner_timer_jar(
                    java="java", jdk=None, dest_dir=Path(tmp) / "timer"))


class ReportInnerTests(MiniBenchMixin, unittest.TestCase):
    def _record(self) -> dict:
        return {
            "benchmark": "mini", "category": "imaginary",
            "mode": "fast_opts", "speed": "fast", "args": ["1"],
            "prog_args": [], "rts_args": [],
            "native_compile": {"wall_ns": 1_000_000_000},
            "jvm_compile": {"wall_ns": 2_000_000_000},
            "native_ms_median": 340.0, "jvm_ms_median": 415.0,
            "ratio_jvm_native": 415.0 / 340.0,
            "native_inner_ms": 13.0, "jvm_inner_ms": 255.0,
            "inner_ratio": 255.0 / 13.0,
            "stdout_bytes": 3, "ok": True,
            "status": nofib.OK_STATUS,
        }

    def test_report_carries_inner_columns(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "report.md"
            record = self._record()
            campaign = {
                "started_utc": "2026-01-01T00:00:00Z",
                "speed": "fast", "forks": 2,
                "run_timeout": 30.0, "compile_timeout": 60.0,
                "jvm_variant": "temurin", "jvm_extra_flags": [],
                "inner_summary": nofib.summarize_inner([record]),
            }
            nofib.write_report(
                out, {}, nofib.summarize([record]), [record], campaign)
            text = out.read_text(encoding="utf-8")
        # Legacy columns intact for perf_dashboard longitudinal history.
        self.assertIn("Native runtime (ms)", text)
        self.assertIn("JVM/Native", text)
        self.assertIn("Native inner (ms)", text)
        self.assertIn("JVM inner (ms)", text)
        self.assertIn("Inner J/N", text)
        self.assertIn("19.62x", text)
        self.assertIn("Inner (in-sandbox", text)

    def test_report_without_inner_stays_valid(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "report.md"
            record = self._record()
            record.update({"native_inner_ms": None,
                           "jvm_inner_ms": None, "inner_ratio": None})
            campaign = {
                "started_utc": "2026-01-01T00:00:00Z",
                "speed": "fast", "forks": 2,
                "run_timeout": 30.0, "compile_timeout": 60.0,
                "jvm_variant": "temurin", "jvm_extra_flags": [],
                "inner_summary": nofib.summarize_inner([record]),
            }
            nofib.write_report(
                out, {}, nofib.summarize([record]), [record], campaign)
            text = out.read_text(encoding="utf-8")
        self.assertNotIn("Inner (in-sandbox", text)
        self.assertIn("Native runtime (ms)", text)


if __name__ == "__main__":
    unittest.main()
