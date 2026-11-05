# SPDX-License-Identifier: Apache-2.0
"""Compile-matrix routing: composite steps, module graph, frozen JSTG."""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HARNESS = ROOT / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

from compile_adapters import (  # noqa: E402
    COMPILERS,
    CompileRefused,
    build_command,
    build_composite_steps,
    jvm_profile_defines,
)

import run_native_vs_jvm_bench as runner  # noqa: E402


class CompositeStepsTests(unittest.TestCase):
    def test_composite_is_two_real_steps_never_composite_token(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "program.jar"
            step1, jstg, step2 = build_composite_steps(
                stage1_tool="ghc-jvm-frontend",
                stage2_jar=Path("/stage2.jar"),
                source=Path("Hello.hs"),
                output=out,
            )
        self.assertNotIn("COMPOSITE", step1 + step2)
        self.assertNotIn("COMPOSITE", [str(jstg)])
        # Step 1 is the pinned native frontend emitting JSTG ...
        self.assertEqual(step1[0], "ghc-jvm-frontend")
        self.assertIn("--jstg-out", step1)
        self.assertTrue(str(step1[-1]).endswith(".hs"))
        # ... step 2 runs the Stage 2 jar on that JSTG document.
        self.assertEqual(step2[0], "java")
        self.assertIn("-jar", step2)
        self.assertIn("-Dghcjvm.profile=native", step2)
        self.assertIn(str(jstg), step2)
        self.assertTrue(str(jstg).endswith(".jstg.json"))

    def test_composite_rejects_non_hs_input(self) -> None:
        with self.assertRaises(CompileRefused):
            build_composite_steps(
                stage1_tool="ghc-jvm-frontend",
                stage2_jar=Path("/stage2.jar"),
                source=Path("Hello.jstg.json"),
                output=Path("/tmp/program.jar"),
            )

    def test_build_command_never_emits_composite_pseudo_argv(self) -> None:
        with self.assertRaises(CompileRefused):
            build_command(
                "jvm-stage2", tool="stage2",
                source=Path("Hello.hs"),
                output=Path("/tmp/program.jar"),
                scope="source_composite",
                stage2_jar=Path("/stage2.jar"),
            )


class ModuleGraphTests(unittest.TestCase):
    def test_generate_modules_never_reaches_ghc(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            build_dir = Path(tmp)
            cell = {
                "id": "compile-module-graph",
                "variant": "default",
                "parameters": {"modules": 16, "functions_per_module": 32},
            }
            main_hs = runner.materialize_module_graph(cell, build_dir)
            self.assertTrue(main_hs.is_file())
            self.assertEqual(main_hs.name, "Main.hs")
            self.assertNotEqual(main_hs.name, "generate_modules.py")
            mods = sorted((build_dir / "srcgen").glob("Mod*.hs"))
            self.assertEqual(len(mods), 16)
            resolved = runner.resolve_cell_source(cell, build_dir)
            self.assertTrue(str(resolved).endswith("Main.hs"))


class FrozenJstgTests(unittest.TestCase):
    def test_stage2_backend_without_jar_is_missing_prerequisite(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cell = {"id": "self-compile-hello", "variant": "backend",
                    "path": "tier4/self-compile-hello"}
            rec = runner.compile_cell(
                cell, compiler="jvm-stage2", opt="O1",
                out_dir=Path(tmp), repo_root=ROOT, native_ghc="ghc",
                stage1=None, stage2_jar=None, java="java",
                artifact="pruned", profile="native", timeout_s=60.0,
            )
        self.assertEqual(rec["status"], "missing-prerequisite")

    def test_frozen_hello_jstg_fixture_exists(self) -> None:
        fixture = (
            ROOT / "benchmarks" / "suite" / "tier4" / "self-compile-hello"
            / "Hello.jstg.json"
        )
        self.assertTrue(fixture.is_file(), "frozen Hello.jstg.json present")
        import json

        doc = json.loads(fixture.read_text(encoding="utf-8"))
        self.assertEqual(doc.get("format"), "jstg")
        self.assertEqual(doc.get("module", {}).get("name"), "Main")
        mains = [
            b for b in doc.get("bindings", [])
            if b.get("binds", [{}])[0].get("binder", {}).get("id", {}).get(
                "name") == "main"
        ] if doc.get("bindings") else []
        self.assertTrue(mains, "fixture exports a Main.main binding")


class JvmJavaBatchTests(unittest.TestCase):
    def test_build_command_returns_valid_argv(self) -> None:
        argv = build_command(
            "jvm-java-batch", tool="jvm-unknown-java25-ghc",
            source=Path("Hello.hs"), output=Path("/tmp/program.jar"),
        )
        self.assertIsInstance(argv, list)
        self.assertGreater(len(argv), 0)
        self.assertEqual(argv[0], "jvm-unknown-java25-ghc")
        self.assertIn("--admission-trace", argv)
        self.assertIn("-O1", argv)
        self.assertIn(str(Path("/tmp/program.jar")), argv)

    def test_build_command_java_batch_profile_pure(self) -> None:
        argv = build_command(
            "jvm-java-batch", tool="t",
            source=Path("Hello.hs"), output=Path("/tmp/program.jar"),
            profile="pure",
        )
        self.assertIn("--profile", argv)
        self.assertIn("pure", argv)

    def test_compile_cell_java_batch_missing_toolchain(self) -> None:
        cell = {"id": "tail-sum", "variant": "int64",
                "path": "tier1/tail-sum"}
        with tempfile.TemporaryDirectory() as tmp:
            rec = runner.compile_cell(
                cell, compiler="jvm-java-batch", opt="O1",
                out_dir=Path(tmp), repo_root=ROOT, native_ghc="ghc",
                stage1="/nonexistent-stage1-tool", stage2_jar=None,
                java="java", artifact="pruned", profile="native",
                timeout_s=60.0,
            )
        # A missing toolchain is a missing-prerequisite, never a crash:
        # build_command must return a list, not None.
        self.assertEqual(rec["status"], "missing-prerequisite")

    def test_compile_all_matrix_never_crashes_without_toolchains(
        self,
    ) -> None:
        cell = {"id": "tail-sum", "variant": "int64",
                "path": "tier1/tail-sum"}
        with tempfile.TemporaryDirectory() as tmp:
            for compiler in COMPILERS:
                rec = runner.compile_cell(
                    cell, compiler=compiler, opt="O1",
                    out_dir=Path(tmp), repo_root=ROOT,
                    native_ghc="/nonexistent-ghc",
                    stage1="/nonexistent-stage1-tool", stage2_jar=None,
                    java="java", artifact="pruned", profile="native",
                    timeout_s=60.0,
                )
                self.assertIn("status", rec, compiler)
                self.assertNotEqual(rec["status"], "unknown", compiler)


class ProfileBranchTests(unittest.TestCase):
    def test_jvm_profile_defines_native_vs_pure(self) -> None:
        native = jvm_profile_defines("native")
        pure = jvm_profile_defines("pure")
        self.assertIn("-Dghcjvm.profile=native", native)
        self.assertIn("-Dghcjvm.allowUserFfi=true", native)
        self.assertIn("-Dghcjvm.profile=pure", pure)
        self.assertIn("-Dghcjvm.allowUserFfi=false", pure)

    def test_jvm_profile_defines_rejects_unknown(self) -> None:
        with self.assertRaises(CompileRefused):
            jvm_profile_defines("privileged")

    def test_build_command_rejects_unknown_profile(self) -> None:
        with self.assertRaises(CompileRefused):
            build_command(
                "jvm-stage1-cli", tool="t",
                source=Path("H.hs"), output=Path("/tmp/o.jar"),
                profile="privileged",
            )

    def test_build_command_stage2_profile_flags(self) -> None:
        for profile, ffi in (("native", "true"), ("pure", "false")):
            argv = build_command(
                "jvm-stage2", tool="stage2",
                source=Path("Hello.json"), output=Path("/tmp/o.jar"),
                stage2_jar=Path("/stage2.jar"), profile=profile,
            )
            self.assertIn(f"-Dghcjvm.profile={profile}", argv)
            self.assertIn(f"-Dghcjvm.allowUserFfi={ffi}", argv)

    def test_composite_steps_carry_profile_to_java_launch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            _, _, step2 = build_composite_steps(
                stage1_tool="ghc-jvm-frontend",
                stage2_jar=Path("/stage2.jar"),
                source=Path("Hello.hs"),
                output=Path(tmp) / "program.jar",
                profile="pure",
            )
        self.assertIn("-Dghcjvm.profile=pure", step2)
        self.assertIn("-Dghcjvm.allowUserFfi=false", step2)

    def test_jvm_runtime_argv_carries_profile(self) -> None:
        native = runner.jvm_runtime_argv(
            "java", Path("/tmp/program.jar"), "native"
        )
        pure = runner.jvm_runtime_argv(
            "java", Path("/tmp/program.jar"), "pure"
        )
        self.assertEqual(native[0], "java")
        self.assertIn("-Dghcjvm.allowUserFfi=true", native)
        self.assertIn("-Dghcjvm.allowUserFfi=false", pure)
        self.assertIn("-jar", pure)
        self.assertIn(str(Path("/tmp/program.jar")), pure)


class CalibrateTests(unittest.TestCase):
    def test_select_linear_param_skips_seed(self) -> None:
        self.assertEqual(
            runner.select_linear_param({"seed": 7, "n": 1000}), "n"
        )
        self.assertIsNone(runner.select_linear_param({"seed": 7}))
        self.assertIsNone(runner.select_linear_param({}))

    def test_scale_linear_param_toward_target(self) -> None:
        # 10x too slow at n=1000 -> scale up ~10x toward the target.
        self.assertEqual(
            runner.scale_linear_param(
                1000, runner.CALIBRATE_TARGET_NS // 10,
                target_ns=runner.CALIBRATE_TARGET_NS,
            ),
            10000,
        )
        # In-window values still scale proportionally; the pilot loop,
        # not the scaler, decides when to stop.
        self.assertIsNone(runner.scale_linear_param(100, None))
        self.assertIsNone(runner.scale_linear_param(100, 0))

    def test_pilot_calibrate_converges_within_budget(self) -> None:
        # Fake kernel: wall time grows linearly with the parameter.
        calls = []

        def measure(value):
            calls.append(value)
            return int(value * 1000)

        final, log = runner.pilot_calibrate(10, measure)
        self.assertTrue(
            runner.CALIBRATE_MIN_NS <= calls[-1] * 1000
            <= runner.CALIBRATE_MAX_NS
        )
        adjustments = [e for e in log if e["action"] == "adjust"]
        self.assertLessEqual(len(adjustments), 8)
        self.assertLessEqual(len(calls), 9)
        self.assertEqual(final, calls[-1])

    def test_pilot_calibrate_budget_is_bounded(self) -> None:
        calls = []

        def measure(value):
            calls.append(value)
            return 10**12  # never reaches the window

        final, log = runner.pilot_calibrate(10**9, measure)
        adjustments = [e for e in log if e["action"] == "adjust"]
        self.assertEqual(len(adjustments), 8)
        self.assertLessEqual(len(calls), 9)
        self.assertEqual(log[-1]["action"], "budget-exhausted")
        self.assertEqual(final, calls[-1])

    def test_write_calibration_json(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = runner.write_calibration(
                Path(tmp), {"tail-sum:default": {"status": "calibrated"}}
            )
            self.assertEqual(path, Path(tmp) / "calibration.json")
            import json

            payload = json.loads(path.read_text(encoding="utf-8"))
            self.assertEqual(
                payload["cells"]["tail-sum:default"]["status"], "calibrated"
            )


class PerfProbeTests(unittest.TestCase):
    def test_maybe_perf_rerun_writes_structured_summary(self) -> None:
        import json
        import sys

        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            program = Path(sys.executable)
            summary_cell: dict = {
                "benchmark": "tail-sum", "variant": "int64",
                "runtime": "native",
            }
            runner.maybe_perf_rerun(
                cell_summary=summary_cell,
                base_argv=[sys.executable],
                program=program,
                benchmark_argv=["-c", "pass"],
                out_dir=out, timeout_s=60.0,
            )
            payload_path = out / "perf" / "tail-sum-int64-native" \
                / "perf-summary.json"
            self.assertTrue(payload_path.is_file())
            payload = json.loads(payload_path.read_text(encoding="utf-8"))
            self.assertEqual(payload["benchmark"], "tail-sum")
            self.assertIn("status", payload)
            self.assertIn("probe", payload)
            self.assertIn("perf_note", summary_cell)

    def test_run_perf_diagnostics_prefers_native_program(self) -> None:
        import json
        import sys

        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell = {
                "benchmark": "tail-sum", "variant": "int64",
                "runtime": "temurin", "jfr_triggered": True,
                "cell_key": "tail-sum:int64:temurin:cold-e2e:O1",
            }
            summary = {"cells": [cell]}
            programs = {
                # Native reference binary stands in for the built program.
                "tail-sum:int64:native:cold-e2e:O1": Path(sys.executable),
            }
            runner.run_perf_diagnostics(
                summary, programs, java="java", profile="pure",
                mode="cold-e2e", opt="O1", out_dir=out, timeout_s=60.0,
            )
            payload_path = out / "perf" / "tail-sum-int64-temurin" \
                / "perf-summary.json"
            self.assertTrue(payload_path.is_file())
            payload = json.loads(payload_path.read_text(encoding="utf-8"))
            self.assertEqual(payload["program"], sys.executable)
            self.assertIn("perf_note", cell)

    def test_run_perf_diagnostics_skips_untriggered_cells(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            summary = {"cells": [{
                "benchmark": "tail-sum", "variant": "int64",
                "runtime": "temurin", "jfr_triggered": False,
                "cell_key": "tail-sum:int64:temurin:cold-e2e:O1",
            }]}
            runner.run_perf_diagnostics(
                summary, {}, java="java", profile="native",
                mode="cold-e2e", opt="O1", out_dir=out, timeout_s=60.0,
            )
            self.assertFalse((out / "perf").exists())

    def test_maybe_perf_rerun_skipped_without_program(self) -> None:
        import json

        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            summary_cell: dict = {
                "benchmark": "tail-sum", "variant": "int64",
                "runtime": "temurin",
            }
            runner.maybe_perf_rerun(
                cell_summary=summary_cell, base_argv=None, program=None,
                benchmark_argv=["--variant=int64"], out_dir=out,
                timeout_s=60.0,
            )
            payload_path = out / "perf" / "tail-sum-int64-temurin" \
                / "perf-summary.json"
            self.assertTrue(payload_path.is_file())
            payload = json.loads(payload_path.read_text(encoding="utf-8"))
            self.assertEqual(payload["status"], "skipped-no-program")


if __name__ == "__main__":
    unittest.main()
