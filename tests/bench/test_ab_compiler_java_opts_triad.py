# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: ``-Dghcjvm.{codegen,opt,loader}.*`` A/B compiler-flag forwarding.

Defect: ``--jvm-extra-flags="-Dghcjvm.codegen.*"`` reached only the
runtime benchmark fork (``JarMain``) and never ``FullBackendDriver``
(``ghcjvm.compiler.UpstreamTestsuiteBatchDriver``), so A/B campaigns
silently compiled baseline bytecode and measured baseline-vs-baseline.

regression leg: :func:`extract_compiler_java_opts` feeds the gate token
into ``FullBackendDriver`` (the batch-driver argv carries the exact
``-D`` token next to ``UpstreamTestsuiteBatchDriver``), and
``get_full_backend_driver`` restarts the cached driver when
``compiler_java_opts`` changes.

positive (+) leg: a mixed runtime flag list forwards only the
``codegen`` token to the compiler driver while all three ride the
runtime ``JarMain`` argv and land in ``environment.compiler_java_opts``;
``run_ab_reeval`` accepts a valid treatment JSON carrying matching
``environment.compiler_java_opts`` (including ``GHC_JVM_COMPILER_JAVA_OPTS``
provenance merges).

negative (-) leg: ``FullBackendDriver`` still refuses unsafe flags, and
``run_ab_reeval`` refuses (``ReevalRefused`` / exit ``2``) a
``-Dghcjvm.codegen.*`` or ``-Dghcjvm.opt.*`` experiment whose
``environment.compiler_java_opts`` is missing, empty, or mismatched.
"""
from __future__ import annotations

import json
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
HARNESS = ROOT / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import compile_adapters  # noqa: E402
from compile_adapters import (  # noqa: E402
    CompileRefused,
    FullBackendDriver,
)

import run_ab_reeval as reeval  # noqa: E402
import run_native_vs_jvm_bench as bench  # noqa: E402
import run_nofib as nofib  # noqa: E402

STINGY = "-Dghcjvm.codegen.stingySelectorPeek=true"
OPTIMISTIC = "-Dghcjvm.codegen.optimisticEvalV2=true"
MIXED_FLAGS = [
    OPTIMISTIC,
    "-Dghcjvm.lazySpillWindow=true",
    "-Dghcjvm.innerTimer=true",
]


def _start_driver_with_mocks(
    driver: FullBackendDriver, build_root: Path
) -> list[str]:
    """Start *driver* with a faked JVM; return the captured driver argv."""
    (build_root / "jvm" / "compiler").mkdir(parents=True, exist_ok=True)
    captured: dict = {}
    fake_proc = mock.MagicMock()

    def _fake_popen(argv, **kwargs):
        captured["argv"] = list(argv)
        return fake_proc

    with (
        mock.patch.object(
            compile_adapters.shutil, "which", return_value="/usr/bin/java"
        ),
        mock.patch("subprocess.Popen", side_effect=_fake_popen),
        mock.patch.object(
            FullBackendDriver, "_readline", return_value='{"event":"ready"}'
        ),
        mock.patch.dict(os.environ, {"GHC_JVM_COMPILER_JAVA_OPTS": ""}),
    ):
        driver.start()
    assert isinstance(captured.get("argv"), list)
    return captured["argv"]


class RegressionForwardingTests(unittest.TestCase):
    """regression leg: the gate token reaches the batch compiler JVM."""

    def test_extract_feeds_batch_driver_argv(self) -> None:
        opts = bench.extract_compiler_java_opts([STINGY])
        self.assertEqual(opts, [STINGY])
        self.assertEqual(nofib.extract_compiler_java_opts([STINGY]), [STINGY])
        with tempfile.TemporaryDirectory() as tmp:
            build_root = Path(tmp)
            driver = FullBackendDriver(
                compiler_java_opts=opts, build_root=build_root,
                source_repo=build_root,
            )
            self.assertEqual(driver.compiler_java_opts, [STINGY])
            argv = _start_driver_with_mocks(driver, build_root)
        self.assertIn(STINGY, argv)
        self.assertIn(
            "ghcjvm.compiler.UpstreamTestsuiteBatchDriver", argv
        )
        self.assertEqual(driver.info["compiler_java_opts"], [STINGY])
        self.assertEqual(driver.compiler_java_opts, [STINGY])

    def test_driver_cache_restarts_on_opts_change(self) -> None:
        created: list = []

        class FakeDriver:
            def __init__(self, *, java, compiler_java_opts=()) -> None:
                self.java = java
                self.compiler_java_opts = list(compiler_java_opts)
                self.started = False
                self.stopped = False
                created.append(self)

            def start(self) -> None:
                self.started = True

            def stop(self) -> None:
                self.stopped = True

        old = (
            bench._FULL_BACKEND_DRIVER,
            bench._FULL_BACKEND_DRIVER_JAVA,
            bench._FULL_BACKEND_DRIVER_OPTS,
        )
        try:
            with mock.patch.object(bench, "FullBackendDriver", FakeDriver):
                bench._FULL_BACKEND_DRIVER = None
                bench._FULL_BACKEND_DRIVER_JAVA = None
                bench._FULL_BACKEND_DRIVER_OPTS = ()
                first = bench.get_full_backend_driver("java", [])
                same = bench.get_full_backend_driver(
                    "java", compiler_java_opts=[]
                )
                self.assertIs(same, first)
                self.assertFalse(first.stopped)
                second = bench.get_full_backend_driver(
                    "java", compiler_java_opts=[STINGY]
                )
                self.assertIsNot(second, first)
                self.assertTrue(first.stopped)
                self.assertEqual(second.compiler_java_opts, [STINGY])
                third = bench.get_full_backend_driver(
                    "other-java", compiler_java_opts=[STINGY]
                )
                self.assertIsNot(third, second)
                self.assertTrue(second.stopped)
        finally:
            (
                bench._FULL_BACKEND_DRIVER,
                bench._FULL_BACKEND_DRIVER_JAVA,
                bench._FULL_BACKEND_DRIVER_OPTS,
            ) = old
        self.assertEqual(len(created), 3)


class PositiveSplitTests(unittest.TestCase):
    """positive (+) leg: compiler vs runtime flag split + valid ingest."""

    def test_mixed_flags_split_runtime_vs_compiler(self) -> None:
        compiler_opts = bench.extract_compiler_java_opts(MIXED_FLAGS)
        self.assertEqual(compiler_opts, [OPTIMISTIC])
        self.assertEqual(
            nofib.extract_compiler_java_opts(MIXED_FLAGS), [OPTIMISTIC]
        )
        # All three ride the timed runtime fork (JarMain argv).
        validated = bench.validate_jvm_extra_flags(list(MIXED_FLAGS))
        self.assertEqual(validated, MIXED_FLAGS)
        argv = bench.jvm_runtime_argv(
            "java", Path("program.jar"), "native",
            jvm_extra_flags=list(MIXED_FLAGS),
        )
        jar_at = argv.index("-jar")
        for flag in MIXED_FLAGS:
            self.assertIn(flag, argv[:jar_at])
        # ... while only the codegen token reaches the batch driver.
        driver = FullBackendDriver(compiler_java_opts=compiler_opts)
        self.assertEqual(driver.compiler_java_opts, [OPTIMISTIC])
        env_stamp = {"compiler_java_opts": list(compiler_opts)}
        self.assertEqual(
            env_stamp["compiler_java_opts"], [OPTIMISTIC]
        )

    def test_valid_treatment_json_accepted(self) -> None:
        env = {
            "compiler_java_opts": [OPTIMISTIC],
            "jvm_extra_flags": [
                OPTIMISTIC,
                "-Dghcjvm.innerTimer=true",
            ],
        }
        reeval.validate_flag_against_toggle(
            "iso-w41-07",
            "-Dghcjvm.codegen.optimisticEvalV2=true "
            "(-foptimistic-eval-v2)",
            experiment_environment=env,
        )
        # GHC_JVM_COMPILER_JAVA_OPTS provenance merges into the evidence.
        reeval.validate_experiment_compiler_opts(
            "-Dghcjvm.opt.demandWorker=true",
            {"GHC_JVM_COMPILER_JAVA_OPTS":
             "-Dghcjvm.opt.demandWorker=true"},
        )
        self.assertEqual(
            reeval.experiment_compiler_java_opts(
                {"compiler_java_opts": [OPTIMISTIC],
                 "GHC_JVM_COMPILER_JAVA_OPTS": OPTIMISTIC}
            ),
            [OPTIMISTIC],
        )


class NegativeRefusalTests(unittest.TestCase):
    """negative (-) leg: unsafe flags and baseline-vs-baseline refuse."""

    def test_driver_refuses_unsafe_flags(self) -> None:
        with self.assertRaises(CompileRefused):
            FullBackendDriver(compiler_java_opts=["-Dfoo=bar"])
        # Runtime-only properties are never valid compiler flags.
        with self.assertRaises(CompileRefused):
            FullBackendDriver(
                compiler_java_opts=["-Dghcjvm.lazySpillWindow=true"]
            )
        with self.assertRaises(CompileRefused):
            compile_adapters.validate_compiler_java_opts(
                ["-javaagent:evil.jar"]
            )
        # Refusal also fires through the environment merge path at start.
        driver = FullBackendDriver(compiler_java_opts=[STINGY])
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "jvm" / "compiler").mkdir(
                parents=True, exist_ok=True
            )
            fake_proc = mock.MagicMock()
            with (
                mock.patch.object(
                    compile_adapters.shutil, "which",
                    return_value="/usr/bin/java",
                ),
                mock.patch("subprocess.Popen", return_value=fake_proc),
                mock.patch.object(
                    FullBackendDriver, "_readline",
                    return_value='{"event":"ready"}',
                ),
                mock.patch.dict(
                    os.environ,
                    {"GHC_JVM_COMPILER_JAVA_OPTS": "-Dfoo=bar"},
                ),
            ):
                with self.assertRaises(CompileRefused):
                    driver.start()

    def test_reeval_refuses_missing_evidence(self) -> None:
        flag = (
            "-Dghcjvm.codegen.optimisticEvalV2=true "
            "(-foptimistic-eval-v2)"
        )
        with self.assertRaises(reeval.ReevalRefused):
            reeval.validate_experiment_compiler_opts(flag, {})
        with self.assertRaises(reeval.ReevalRefused):
            reeval.validate_experiment_compiler_opts(
                flag, {"compiler_java_opts": []}
            )
        with self.assertRaises(reeval.ReevalRefused):
            reeval.validate_experiment_compiler_opts(
                flag, {"compiler_java_opts": [STINGY]}
            )
        with self.assertRaises(reeval.ReevalRefused):
            reeval.validate_experiment_compiler_opts(
                "-Dghcjvm.opt.demandWorker=true",
                {"compiler_java_opts": []},
            )
        with self.assertRaises(reeval.ReevalRefused):
            reeval.validate_experiment_compiler_opts(flag, None)

    def test_reeval_main_refuses_baseline_experiment(self) -> None:
        # A treatment claim over an experiment campaign without
        # compiler_java_opts evidence exits 2 with the ledger untouched.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            history_path = root / "perf-history.json"
            history_path.write_text(
                json.dumps(
                    {
                        "schema_version": 1,
                        "scale": "log10",
                        "snapshots": [],
                        "ab_experiments": [
                            {"id": "iso-w41-07", "verdict": "pending"}
                        ],
                    },
                    indent=2,
                )
                + "\n",
                encoding="utf-8",
            )
            before = history_path.read_bytes()
            exp = root / "exp.json"
            exp.write_text(
                json.dumps({"cells": [], "environment": {}}) + "\n",
                encoding="utf-8",
            )
            base = root / "base.json"
            base.write_text(
                json.dumps({"cells": [], "environment": {}}) + "\n",
                encoding="utf-8",
            )
            args = [
                "--history", str(history_path),
                "--md-out", str(root / "dash.md"),
                "--html-out", str(root / "dash.html"),
                "--reeval-ab", "iso-w41-07",
                "--dry-run",
                "--flag",
                "-Dghcjvm.codegen.optimisticEvalV2=true "
                "(-foptimistic-eval-v2)",
                "--base-temurin-warm", str(base),
                "--exp-temurin-warm", str(exp),
            ]
            self.assertEqual(reeval.main(args), 2)
            self.assertEqual(history_path.read_bytes(), before)


if __name__ == "__main__":
    unittest.main()
