# SPDX-License-Identifier: Apache-2.0
"""Failing-first tests for the W0.6 conformance harness."""
from __future__ import annotations

import contextlib
import importlib.util
import io
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"


def load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


class RtsFlavourTests(unittest.TestCase):
    """W1.RO-RTS: threaded-only oracle flavour (OPERATOR-DECISION 2026-09-23)."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.lib = load_module("conformance_lib", SCRIPTS / "conformance_lib.py")
        cls.runner = load_module("run_conformance", SCRIPTS / "run_conformance.py")

    def _write_case(self, root: Path, name: str, toml_extra: str = "") -> Path:
        case_dir = root / "conformance" / "harness" / name
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["value"]\n'
            + toml_extra,
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text(
            "module Main where\nmain = print (1 :: Int)\n",
            encoding="utf-8",
        )
        return case_dir

    def test_default_rts_is_threaded(self) -> None:
        case_dir = ROOT / "conformance" / "harness" / "ValuePrint"
        case = self.lib.parse_test_toml(case_dir, "harness")
        self.assertEqual(case.rts, "threaded")
        self.assertEqual(case.runtime_flags, ())

    def test_non_threaded_rts_refused_at_validate(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-refuse-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(Path(tmp.name), "VanillaRts", 'rts = "vanilla"\n')
        case = self.lib.parse_test_toml(case_dir, "harness")
        self.assertEqual(case.rts, "vanilla")
        errors = self.lib.validate_cases([case])
        self.assertTrue(errors)
        self.assertTrue(any("rts=" in e and "vanilla" in e for e in errors))
        self.assertTrue(any("threaded" in e for e in errors))

    def test_non_threaded_rts_refused_at_capture(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-cap-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(Path(tmp.name), "NonThreadedCap", 'rts = "nonthreaded"\n')
        case = self.lib.parse_test_toml(case_dir, "harness")
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.runner.native_capture(case, "-O0")
        self.assertIn("nonthreaded", str(ctx.exception))

    def test_runtime_flags_parsed_for_later_bound_thread_cases(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-flags-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "WithN",
            'rts = "threaded"\nruntime_flags = ["+RTS", "-N2", "-RTS"]\n',
        )
        case = self.lib.parse_test_toml(case_dir, "harness")
        self.assertEqual(case.rts, "threaded")
        self.assertEqual(case.runtime_flags, ("+RTS", "-N2", "-RTS"))
        errors = self.lib.validate_cases([case])
        self.assertEqual(errors, [])

    def test_runtime_flags_string_value_refused(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-str-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "FlagsStr",
            'runtime_flags = "+RTS -N2 -RTS"\n',
        )
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.parse_test_toml(case_dir, "harness")
        self.assertIn("array of strings", str(ctx.exception))

    def test_runtime_flags_empty_entry_refused(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-empty-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "FlagsEmpty",
            'runtime_flags = ["+RTS", "", "-RTS"]\n',
        )
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.parse_test_toml(case_dir, "harness")
        self.assertIn("invalid runtime_flags entry", str(ctx.exception))

    def test_runtime_flags_non_string_entry_refused(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-int-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "FlagsInt",
            'runtime_flags = ["+RTS", 2, "-RTS"]\n',
        )
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.parse_test_toml(case_dir, "harness")
        self.assertIn("must be a string", str(ctx.exception))

    def test_runtime_flags_bare_n_refused(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-baren-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "BareN",
            'runtime_flags = ["+RTS", "-N", "-RTS"]\n',
        )
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.parse_test_toml(case_dir, "harness")
        self.assertIn("bare -N", str(ctx.exception))

    def test_runtime_flags_plain_k_refused(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-plaink-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "PlainK",
            'runtime_flags = ["+RTS", "-K", "-RTS"]\n',
        )
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.parse_test_toml(case_dir, "harness")
        self.assertIn("plain -K", str(ctx.exception))

    def test_runtime_flags_stack_limit_is_slots(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-k-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "StackK",
            'runtime_flags = ["+RTS", "-K8m", "-RTS"]\n',
        )
        case = self.lib.parse_test_toml(case_dir, "harness")
        self.assertEqual(case.runtime_flags, ("+RTS", "-K8m", "-RTS"))
        self.assertEqual(self.lib.k_flag_slots("-K8m"), 8 * 1024 * 1024 // 8)
        self.assertEqual(self.lib.stack_slots_from_runtime_flags(case.runtime_flags), 1048576)
        self.assertEqual(self.lib.jvm_unsupported_runtime_flags(case.runtime_flags), [])
        self.assertEqual(self.lib.validate_cases([case]), [])

    def test_runtime_flags_outside_allowlist_refused(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-allo-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "BadFlag",
            'runtime_flags = ["+RTS", "-A64m", "-RTS"]\n',
        )
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.parse_test_toml(case_dir, "harness")
        self.assertIn("outside allowlist", str(ctx.exception))

    def test_runtime_flags_trailing_program_args_refused(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-trail-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "TrailArgs",
            'runtime_flags = ["+RTS", "-N2", "-RTS", "999"]\n',
        )
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.parse_test_toml(case_dir, "harness")
        self.assertIn("+RTS", str(ctx.exception))

    def test_rts_flags_alias_refused(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-alias-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "Alias",
            'rts_flags = ["+RTS", "-N2", "-RTS"]\n',
        )
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.parse_test_toml(case_dir, "harness")
        self.assertIn("rts_flags", str(ctx.exception))

    def test_runtime_flags_appended_to_run_argv(self) -> None:
        """G1/RT-3: declared flags must reach the oracle run argv."""
        import dataclasses

        case_dir = ROOT / "conformance" / "harness" / "ValuePrint"
        case = dataclasses.replace(
            self.lib.parse_test_toml(case_dir, "harness"),
            runtime_flags=("+RTS", "-N2", "-RTS"),
        )
        seen: list[list[str]] = []

        class FakeBuild:
            returncode = 0
            stderr = ""

        class FakeRecord:
            ended = None
            status = 0
            stdout = b"42\n"
            stderr = b""

        def fake_run(argv, **kwargs):
            seen.append(list(argv))
            return FakeBuild()

        with mock.patch.object(self.runner.procgroup, "run", fake_run):
            with mock.patch.object(
                self.runner.jvm_sandbox, "launch", return_value=FakeRecord()
            ) as launch:
                with mock.patch.object(
                    self.runner.lib,
                    "oracle_ghc",
                    return_value=Path("/nix/store/fake/bin/ghc"),
                ):
                    with mock.patch.object(self.runner.shutil, "copy"):
                        with mock.patch.object(
                            self.runner.lib,
                            "outside_tempdir",
                            return_value=Path(
                                tempfile.mkdtemp(prefix="conf-rf-", dir="/tmp")
                            ),
                        ) as work_mock:
                            work = work_mock.return_value
                            (work / "prog").write_bytes(b"")
                            try:
                                cap = self.runner.native_capture(case, "-O0")
                            finally:
                                import shutil as _sh

                                _sh.rmtree(work, ignore_errors=True)
        self.assertEqual(cap.run_argv[-3:], ["+RTS", "-N2", "-RTS"])
        launch_argv = launch.call_args[0][0]
        self.assertEqual(launch_argv[-3:], ["+RTS", "-N2", "-RTS"])

    def test_transcript_records_rts_and_runtime_flags(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-rts-tx-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(
            Path(tmp.name),
            "TxRts",
            'rts = "threaded"\nruntime_flags = ["+RTS", "-N1", "-RTS"]\n',
        )
        case = self.lib.parse_test_toml(case_dir, "harness")
        payload = b"1\n"
        real_argv = [
            "/nix/store/fake/bin/ghc",
            "--make",
            "-O0",
            "-threaded",
            "-outputdir",
            "out",
            "-o",
            "prog",
            "Main.hs",
        ]

        def fake_prov(c, level):
            cap = self.runner.NativeCapture(
                build_argv=real_argv,
                build_rc=0,
                run_argv=["./prog", "1", "+RTS", "-N1", "-RTS"],
                run_rc=0,
                stdout=payload,
                stderr=b"",
            )
            return payload, cap

        with mock.patch.object(self.runner, "capture_with_provenance", fake_prov):
            with mock.patch.object(self.runner.subprocess, "run") as run_mock:
                run_mock.return_value = mock.Mock(stdout="9.14.1\n", returncode=0)
                rc = self.runner.cmd_capture([case], jobs=1)
        self.assertEqual(rc, 0)
        import json

        record = json.loads((case_dir / "transcripts" / "TxRts-O0.json").read_text(encoding="utf-8"))
        self.assertEqual(record["rts"], "threaded")
        self.assertEqual(record["runtime_flags"], ["+RTS", "-N1", "-RTS"])
        self.assertIn("-threaded", record["command"])

    def test_build_argv_includes_threaded(self) -> None:
        """Capture tool always inserts -threaded for admitted cases."""
        case_dir = ROOT / "conformance" / "harness" / "ValuePrint"
        case = self.lib.parse_test_toml(case_dir, "harness")
        seen: list[list[str]] = []

        class FakeBuild:
            returncode = 0
            stderr = ""

        class FakeRecord:
            ended = None
            status = 0
            stdout = b"42\n"
            stderr = b""

        def fake_run(argv, **kwargs):
            seen.append(list(argv))
            return FakeBuild()

        with mock.patch.object(self.runner.procgroup, "run", fake_run):
            with mock.patch.object(self.runner.jvm_sandbox, "launch", return_value=FakeRecord()):
                with mock.patch.object(self.runner.lib, "oracle_ghc", return_value=Path("/nix/store/fake/bin/ghc")):
                    with mock.patch.object(self.runner.shutil, "copy"):
                        with mock.patch.object(
                            self.runner.lib,
                            "outside_tempdir",
                            return_value=Path(tempfile.mkdtemp(prefix="conf-thr-", dir="/tmp")),
                        ) as work_mock:
                            work = work_mock.return_value
                            (work / "prog").write_bytes(b"")
                            try:
                                cap = self.runner.native_capture(case, "-O0")
                            finally:
                                import shutil as _sh

                                _sh.rmtree(work, ignore_errors=True)
        self.assertTrue(seen)
        self.assertIn("-threaded", seen[0])
        self.assertIn("-threaded", cap.build_argv)


class OracleThreadedLinkGuardTests(unittest.TestCase):
    """RT-4: every native-oracle ``ghc --make`` path must link ``-threaded``."""

    PATHS = (
        "scripts/goal0005_expected.py",
        "scripts/goal0006_expected.py",
        "scripts/goal0007_expected.py",
        "scripts/goal0022_expected.py",
        "tests/goal0005/test_polymorphic_result.py",
        "tests/goal0005/test_static_chain.py",
        "tests/goal0005/test_sandbox.py",
        "tests/goal0005/test_build_env.py",
        "scripts/run_conformance.py",
    )

    def test_oracle_make_argv_includes_threaded(self) -> None:
        import re

        make_re = re.compile(r"""["']--make["']""")
        threaded_re = re.compile(r"""["']-threaded["']""")
        missing: list[str] = []
        for rel in self.PATHS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            if not make_re.search(text):
                missing.append(f"{rel}: no --make")
                continue
            if not threaded_re.search(text):
                missing.append(f"{rel}: --make without -threaded")
        self.assertEqual(missing, [], "native oracle builds must link -threaded:\n" + "\n".join(missing))


class ObservesRefusalTests(unittest.TestCase):
    """A case that declares sharing without evidence must be refused."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.lib = load_module("conformance_lib", SCRIPTS / "conformance_lib.py")

    def test_sharing_without_evidence_is_refused(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-obs-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "harness" / "ShareClaimNoEvidence"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["sharing"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text("module Main where\nmain = print (1 :: Int)\n", encoding="utf-8")
        (case_dir / "ShareClaimNoEvidence.hs").write_text(
            "module ShareClaimNoEvidence where\nentry n = n + 1\n",
            encoding="utf-8",
        )
        case = self.lib.parse_test_toml(case_dir, "harness")
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.refuse_unobservable(case)
        self.assertIn("sharing", str(ctx.exception))

    def test_sharing_source_markers_but_integer_expected_refused(self) -> None:
        """TI-8 / wave plan: when expected exists, observation must appear in output."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-obs-out-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "harness" / "ShareClaimSourceOnly"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["sharing"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text(
            "module Main where\n"
            "import System.IO.Unsafe (unsafePerformIO)\n"
            "main = print (unsafePerformIO (pure (1 :: Int)))\n",
            encoding="utf-8",
        )
        expected = case_dir / "expected"
        expected.mkdir()
        (expected / "ShareClaimSourceOnly-O0.out").write_text("42\n", encoding="utf-8")
        case = self.lib.parse_test_toml(case_dir, "harness")
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.refuse_unobservable(case)
        msg = str(ctx.exception)
        self.assertIn("sharing", msg)
        self.assertIn("expected output", msg)

    def test_sharing_source_markers_without_expected_still_admitted(self) -> None:
        """Pre-capture: source evidence admits the case until expected exists."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-obs-pre-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "harness" / "ShareClaimPreCapture"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["sharing"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text(
            "module Main where\n"
            "import System.IO.Unsafe (unsafePerformIO)\n"
            "main = print (unsafePerformIO (pure (1 :: Int)))\n",
            encoding="utf-8",
        )
        case = self.lib.parse_test_toml(case_dir, "harness")
        self.lib.refuse_unobservable(case)  # must not raise before capture

    def test_sharing_output_marker_accepted_when_expected_exists(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-obs-ok-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "harness" / "ShareClaimHonest"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["sharing"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text(
            "module Main where\n"
            "import System.IO.Unsafe (unsafePerformIO)\n"
            "main = putStrLn \"share = 1\"\n",
            encoding="utf-8",
        )
        expected = case_dir / "expected"
        expected.mkdir()
        (expected / "ShareClaimHonest-O0.out").write_text("share = 1\n", encoding="utf-8")
        case = self.lib.parse_test_toml(case_dir, "harness")
        self.lib.refuse_unobservable(case)

    def test_value_observation_is_accepted(self) -> None:
        case_dir = ROOT / "conformance" / "harness" / "ValuePrint"
        case = self.lib.parse_test_toml(case_dir, "harness")
        self.lib.refuse_unobservable(case)  # must not raise

    def test_comment_only_ioref_with_integer_expected_refused(self) -> None:
        """C6-2: source greps must not admit from comments; output must carry sharing."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-obs-cmt-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "harness" / "ShareCommentOnly"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["sharing"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text(
            "module Main where\n"
            "-- we could have used an IORef here but did not\n"
            "main = print (42 :: Int)\n",
            encoding="utf-8",
        )
        expected = case_dir / "expected"
        expected.mkdir()
        (expected / "ShareCommentOnly-O0.out").write_text("42\n", encoding="utf-8")
        case = self.lib.parse_test_toml(case_dir, "harness")
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.refuse_unobservable(case)
        self.assertIn("expected output", str(ctx.exception))

    def test_stack_observation_with_integer_output_refused(self) -> None:
        """C6-2: stack/bottom/partial/lazy need defined output evidence or are refused."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-obs-stk-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "harness" / "Deep"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["stack"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text(
            "module Main where\nmain = print (sumTo 10)\nsumTo n = n\n",
            encoding="utf-8",
        )
        expected = case_dir / "expected"
        expected.mkdir()
        (expected / "Deep-O0.out").write_text("10\n", encoding="utf-8")
        case = self.lib.parse_test_toml(case_dir, "harness")
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.refuse_unobservable(case)
        msg = str(ctx.exception)
        self.assertIn("stack", msg)

    def test_undefined_output_kinds_refused_even_pre_capture(self) -> None:
        """C6-2: bottom/stack/partial/lazy refused until output patterns are defined."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-obs-undef-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "harness" / "LazyClaim"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["lazy"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text(
            "module Main where\n-- thunk caf lazy NOINLINE\nmain = print (1 :: Int)\n",
            encoding="utf-8",
        )
        case = self.lib.parse_test_toml(case_dir, "harness")
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.lib.refuse_unobservable(case)
        self.assertIn("lazy", str(ctx.exception))


class AdapterDiscoveryTests(unittest.TestCase):
    """Goal 0005..0007 corpora are runnable through the adapter unchanged."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.lib = load_module("conformance_lib", SCRIPTS / "conformance_lib.py")

    def test_adapters_expose_expected_counts(self) -> None:
        cases = self.lib.discover_all_cases(root=ROOT)
        by_feature: dict[str, int] = {}
        for case in cases:
            by_feature[case.feature] = by_feature.get(case.feature, 0) + 1
        self.assertGreaterEqual(by_feature.get("strict", 0), 69)
        self.assertGreaterEqual(by_feature.get("laziness", 0), 102)
        self.assertGreaterEqual(by_feature.get("stack", 0), 80)

    def test_adapter_expected_roots_point_at_oracle_without_copy(self) -> None:
        cases = [c for c in self.lib.discover_all_cases(root=ROOT) if c.feature == "strict"]
        self.assertTrue(cases)
        sample = cases[0]
        self.assertEqual(sample.expected_root.resolve(), (ROOT / "oracle" / "0005" / "expected").resolve())
        self.assertTrue(str(sample.source_dir).endswith(sample.name))
        self.assertTrue((sample.source_dir / "Main.hs").is_file())

    def test_adapter_validate_passes_with_honest_value_observes(self) -> None:
        cases = [
            c
            for c in self.lib.discover_all_cases(root=ROOT)
            if c.feature in ("strict", "laziness", "stack")
        ]
        errors = self.lib.validate_cases(cases)
        self.assertEqual(errors, [])


class ShardAndJobsTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.lib = load_module("conformance_lib", SCRIPTS / "conformance_lib.py")

    def test_shard_partitions_disjoint_cover(self) -> None:
        cases = self.lib.discover_all_cases(root=ROOT, include_adapters=True)
        cases = self.lib.filter_features(cases, ["strict"])
        a = self.lib.shard_cases(cases, "1/3")
        b = self.lib.shard_cases(cases, "2/3")
        c = self.lib.shard_cases(cases, "3/3")
        ids_a, ids_b, ids_c = {x.case_id for x in a}, {x.case_id for x in b}, {x.case_id for x in c}
        self.assertEqual(ids_a & ids_b, set())
        self.assertEqual(ids_a & ids_c, set())
        self.assertEqual(ids_b & ids_c, set())
        self.assertEqual(ids_a | ids_b | ids_c, {x.case_id for x in cases})

    def test_map_jobs_preserves_results(self) -> None:
        cases = self.lib.filter_features(self.lib.discover_all_cases(root=ROOT), ["harness"])
        self.assertTrue(cases)

        def fn(case):
            return case.name

        rows = self.lib.map_jobs(cases, fn, jobs=2)
        self.assertEqual(sorted(r[1] for r in rows), sorted(c.name for c in cases))
        self.assertTrue(all(exc is None for _, _, exc in rows))


class CensusTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.lib = load_module("conformance_lib", SCRIPTS / "conformance_lib.py")

    def test_census_reports_shapes_not_just_file_counts(self) -> None:
        cases = self.lib.filter_features(
            self.lib.discover_all_cases(root=ROOT),
            ["laziness"],
        )
        summary = self.lib.census(cases)
        info = summary["features"]["laziness"]
        self.assertEqual(info["cases"], len(cases))
        # TI-4: far fewer shapes than programs.
        self.assertLess(info["shapes"], info["cases"])
        self.assertGreaterEqual(info["shapes"], 1)


class CaptureRefuseTests(unittest.TestCase):
    """Capture must refuse before overwriting, matching Goal 0005 protocol."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.runner = load_module("run_conformance", SCRIPTS / "run_conformance.py")
        cls.lib = load_module("conformance_lib", SCRIPTS / "conformance_lib.py")

    def test_capture_refuses_protected_oracle_expected(self) -> None:
        cases = [
            c
            for c in self.lib.discover_all_cases(root=ROOT)
            if c.feature == "strict"
        ][:1]
        self.assertTrue(cases)
        buf = io.StringIO()
        with contextlib.redirect_stderr(buf):
            rc = self.runner.cmd_capture(cases, jobs=1)
        self.assertEqual(rc, 1)
        self.assertIn("protected", buf.getvalue())

    def test_capture_refuses_existing_expected_file(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-cap-")
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        case_dir = root / "conformance" / "harness" / "Fresh"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["value"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text("module Main where\nmain = pure ()\n", encoding="utf-8")
        expected = case_dir / "expected"
        expected.mkdir()
        frozen = expected / "Fresh-O0.out"
        frozen.write_bytes(b"frozen\n")
        case = self.lib.parse_test_toml(case_dir, "harness")
        with mock.patch.object(self.runner, "capture_bytes", lambda c, level: b"42\n"):
            buf = io.StringIO()
            with contextlib.redirect_stderr(buf):
                rc = self.runner.cmd_capture([case], jobs=1)
        self.assertEqual(rc, 1)
        self.assertEqual(frozen.read_bytes(), b"frozen\n")
        self.assertIn("refusing to replace", buf.getvalue())

    def test_capture_writes_transcript_json(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-cap-tx-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "conformance" / "harness" / "FreshTx"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["value"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text("module Main where\nmain = pure ()\n", encoding="utf-8")
        case = self.lib.parse_test_toml(case_dir, "harness")
        payload = b"7\n"
        real_argv = ["/nix/store/fake/bin/ghc", "--make", "-O0", "-outputdir", "out", "-o", "prog", "Main.hs"]

        def fake_prov(c, level):
            cap = self.runner.NativeCapture(
                build_argv=real_argv,
                build_rc=0,
                run_argv=["./prog", "1"],
                run_rc=0,
                stdout=payload,
                stderr=b"",
            )
            return payload, cap

        # write_transcript shells out to ghc --numeric-version; stub it.
        with mock.patch.object(self.runner, "capture_with_provenance", fake_prov):
            with mock.patch.object(self.runner.subprocess, "run") as run_mock:
                run_mock.return_value = mock.Mock(stdout="9.14.1\n", returncode=0)
                buf = io.StringIO()
                with contextlib.redirect_stdout(buf):
                    rc = self.runner.cmd_capture([case], jobs=1)
        self.assertEqual(rc, 0)
        out_path = case.expected_path("-O0")
        self.assertTrue(out_path.is_file())
        self.assertEqual(out_path.read_bytes(), payload)
        tx = case_dir / "transcripts" / "FreshTx-O0.json"
        self.assertTrue(tx.is_file(), f"missing transcript {tx}")
        import json

        record = json.loads(tx.read_text(encoding="utf-8"))
        self.assertEqual(record["case"], "harness/FreshTx")
        self.assertEqual(record["level"], "-O0")
        self.assertEqual(record["mode"], "capture")
        self.assertIn("sha256", record)
        self.assertEqual(record["command"], real_argv)
        self.assertEqual(record["exit_code"], 0)
        self.assertNotEqual(
            record["command"],
            ["native-ghc", "--make", "-O0", "Main.hs"],
            "C6D-2: transcript must not carry the fabricated literal command",
        )

    def test_capture_refuses_fabricated_transcript_command(self) -> None:
        """C6D-2: write_transcript refuses the old literal native-ghc argv."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-c6d2-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "conformance" / "harness" / "C6d2"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["value"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text("module Main where\nmain = pure ()\n", encoding="utf-8")
        case = self.lib.parse_test_toml(case_dir, "harness")
        with self.assertRaises(self.runner.lib.ConformanceError) as ctx:
            self.runner.write_transcript(
                case,
                "-O0",
                case.expected_path("-O0"),
                b"1\n",
                mode="capture",
                command=["native-ghc", "--make", "-O0", "Main.hs"],
                exit_code=0,
            )
        self.assertIn("C6D-2", str(ctx.exception))

    def test_check_native_zero_cases_returns_one(self) -> None:
        """C6D-1: --check-native must refuse an empty selection."""
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf), contextlib.redirect_stderr(buf):
            rc = self.runner.main(
                ["--check-native", "--features", "nosuchfeature", "--root", str(ROOT)]
            )
        self.assertEqual(rc, 1)
        self.assertIn("no cases", buf.getvalue().lower())

    def test_check_jvm_requires_jvm_entry(self) -> None:
        """--check-jvm refuses cases that lack jvm_entry."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-jvm-entry-")
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        case_dir = root / "conformance" / "harness" / "NoEntry"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "0"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["value"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text("module Main where\nmain = print (1 :: Int)\n", encoding="utf-8")
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf), contextlib.redirect_stderr(buf):
            rc = self.runner.main(
                ["--check-jvm", "--features", "harness", "--no-adapters", "--root", str(root)]
            )
        self.assertEqual(rc, 1)
        self.assertIn("jvm_entry", buf.getvalue())

    def test_capture_refuses_unobservable_and_writes_nothing(self) -> None:
        """C6-1: a case --validate refuses must not be captured or frozen."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-cap-refuse-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "conformance" / "harness" / "BadShare"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "not-an-int"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["sharing"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text(
            "module Main where\nmain = print (1 :: Int)\n",
            encoding="utf-8",
        )
        case = self.lib.parse_test_toml(case_dir, "harness")
        errors = self.lib.validate_cases([case])
        self.assertTrue(errors, "fixture must be refused by --validate")
        cap = mock.Mock(return_value=b"1\n")
        buf = io.StringIO()
        with mock.patch.object(self.runner, "capture_bytes", cap):
            with contextlib.redirect_stderr(buf):
                rc = self.runner.cmd_capture([case], jobs=1)
        self.assertEqual(rc, 1)
        self.assertFalse(cap.called)
        self.assertFalse((case_dir / "expected").exists())
        self.assertFalse(case.expected_path("-O0").exists())

    def test_capture_writes_transcript_before_expected(self) -> None:
        """Follow-up: transcript is durable before the expected file appears."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-cap-order-")
        self.addCleanup(tmp.cleanup)
        case_dir = Path(tmp.name) / "conformance" / "harness" / "OrderTx"
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            'timeout_s = 60\noracle_mode = "stdout"\nobserves = ["value"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text("module Main where\nmain = pure ()\n", encoding="utf-8")
        case = self.lib.parse_test_toml(case_dir, "harness")
        order: list[str] = []
        orig_tx = self.runner.write_transcript
        orig_atomic = self.runner._atomic_write_bytes

        def track_tx(*args, **kwargs):
            order.append("transcript")
            return orig_tx(*args, **kwargs)

        def track_atomic(path: Path, payload: bytes) -> None:
            order.append("expected")
            return orig_atomic(path, payload)

        with mock.patch.object(
            self.runner,
            "capture_with_provenance",
            lambda c, level: (
                b"9\n",
                self.runner.NativeCapture(
                    build_argv=["/nix/store/fake/bin/ghc", "--make", "-O0", "-outputdir", "out", "-o", "prog", "Main.hs"],
                    build_rc=0,
                    run_argv=["./prog", "1"],
                    run_rc=0,
                    stdout=b"9\n",
                    stderr=b"",
                ),
            ),
        ):
            with mock.patch.object(self.runner.subprocess, "run") as run_mock:
                run_mock.return_value = mock.Mock(stdout="9.14.1\n", returncode=0)
                with mock.patch.object(self.runner, "write_transcript", track_tx):
                    with mock.patch.object(self.runner, "_atomic_write_bytes", track_atomic):
                        rc = self.runner.cmd_capture([case], jobs=1)
        self.assertEqual(rc, 0)
        self.assertEqual(order, ["transcript", "expected"])


class AdapterCheckSmokeTests(unittest.TestCase):
    """Prove adapter --check resolves existing oracle .out without editing them."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.runner = load_module("run_conformance", SCRIPTS / "run_conformance.py")
        cls.lib = load_module("conformance_lib", SCRIPTS / "conformance_lib.py")

    def test_adapter_check_matches_existing_oracle_out(self) -> None:
        cases = [
            c
            for c in self.lib.discover_all_cases(root=ROOT)
            if c.feature == "strict" and c.name == "P01Char"
        ]
        self.assertEqual(len(cases), 1)
        case = cases[0]
        self.assertTrue(case.adapter)
        expected_paths = [case.expected_path(level) for level in case.opt_levels]
        self.assertTrue(all(p.is_file() for p in expected_paths))
        before = {p: p.read_bytes() for p in expected_paths}

        def fake_capture(c, level):
            return before[c.expected_path(level)]

        buf = io.StringIO()
        with mock.patch.object(self.runner, "capture_bytes", fake_capture):
            with contextlib.redirect_stdout(buf):
                rc = self.runner.cmd_check([case], jobs=1)
        self.assertEqual(rc, 0, buf.getvalue())
        self.assertIn("same", buf.getvalue())
        for p, payload in before.items():
            self.assertEqual(p.read_bytes(), payload)

    def test_adapter_check_reports_different_without_mutating(self) -> None:
        cases = [
            c
            for c in self.lib.discover_all_cases(root=ROOT)
            if c.feature == "strict" and c.name == "P01Char"
        ]
        self.assertEqual(len(cases), 1)
        case = cases[0]
        expected_paths = [case.expected_path(level) for level in case.opt_levels]
        before = {p: p.read_bytes() for p in expected_paths}
        buf = io.StringIO()
        with mock.patch.object(self.runner, "capture_bytes", lambda c, level: b"not-the-oracle\n"):
            with contextlib.redirect_stdout(buf):
                rc = self.runner.cmd_check([case], jobs=1)
        self.assertEqual(rc, 1)
        self.assertIn("DIFFERENT", buf.getvalue())
        for p, payload in before.items():
            self.assertEqual(p.read_bytes(), payload)


class OutsideTmpdirTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.lib = load_module("conformance_lib", SCRIPTS / "conformance_lib.py")

    def test_outside_tempdir_is_not_under_repo(self) -> None:
        # Stale TMPDIR from gate sandboxes must not break discovery of /tmp.
        with mock.patch.dict(os.environ, {"TMPDIR": "/nonexistent/jvm-ghc-missing-tmp"}, clear=False):
            path = self.lib.outside_tempdir(prefix="conf-tmp-")
        self.addCleanup(lambda: __import__("shutil").rmtree(path, ignore_errors=True))
        resolved = path.resolve()
        root = ROOT.resolve()
        self.assertFalse(str(resolved).startswith(str(root) + os.sep))
        self.assertTrue(resolved.is_dir())


class ImporterTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.imp = load_module(
            "conformance_import_ghc_testsuite",
            SCRIPTS / "conformance_import_ghc_testsuite.py",
        )

    def _write_suite(self, suite_dir: Path, all_t: str, hs_files: dict[str, str]) -> None:
        suite_dir.mkdir(parents=True)
        (suite_dir / "all.T").write_text(all_t, encoding="utf-8")
        for name, body in hs_files.items():
            (suite_dir / name).write_text(body, encoding="utf-8")

    def test_dry_run_reports_zero_admitted_until_pipeline(self) -> None:
        """C6-3: admitted fraction is zero until compile+differential pipeline exists."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-imp-")
        self.addCleanup(tmp.cleanup)
        ghc = Path(tmp.name)
        prim = ghc / "testsuite/tests/primops/should_run"
        codegen = ghc / "testsuite/tests/codeGen/should_run"
        self._write_suite(
            prim,
            'test("Good", normal, compile_and_run, [""])\n'
            'test("BadTH", normal, compile_and_run, [""])\n',
            {
                "Good.hs": (
                    "{-# LANGUAGE MagicHash #-}\nmodule Main where\n"
                    "import GHC.Exts\nmain = print (1 :: Int)\n"
                ),
                "BadTH.hs": (
                    "{-# LANGUAGE TemplateHaskell #-}\nmodule Main where\nmain = print 1\n"
                ),
                "Helper.hs": "module Helper where\nx = 1\n",
            },
        )
        self._write_suite(
            codegen,
            'test("Plain", normal, compile_and_run, [""])\n',
            {"Plain.hs": "module Main where\nmain = print (1 :: Int)\n"},
        )
        cases = self.imp.scan(ghc)
        summary = self.imp.report(cases)
        # Denominator is all.T entries (3), not *.hs (4 including Helper).
        self.assertEqual(summary["total"], 3)
        self.assertEqual(summary["admitted"], 0)
        self.assertEqual(summary["admitted_fraction"], 0.0)
        self.assertEqual(summary["pass"], 0)
        self.assertEqual(summary["compile_fail"], 0)
        self.assertEqual(summary["run_diff"], 0)
        self.assertGreater(summary["refused"], 0)
        self.assertIn("pipeline", str(summary.get("admitted_reason", "")).lower())

    def test_emit_refuses_stubs_without_hs(self) -> None:
        """C6-3: do not emit stubs that --validate would refuse for missing .hs."""
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-imp-emit-")
        self.addCleanup(tmp.cleanup)
        ghc = Path(tmp.name)
        prim = ghc / "testsuite/tests/primops/should_run"
        codegen = ghc / "testsuite/tests/codeGen/should_run"
        self._write_suite(
            prim,
            'test("Good", normal, compile_and_run, [""])\n',
            {
                "Good.hs": (
                    "{-# LANGUAGE MagicHash #-}\nmodule Main where\n"
                    "import GHC.Exts\nmain = print (1 :: Int)\n"
                ),
            },
        )
        self._write_suite(codegen, "", {})
        out = Path(tmp.name) / "out"
        cases = self.imp.scan(ghc)
        written = self.imp.emit_stubs(cases, out, "deadbeef")
        self.assertEqual(written, 0)
        self.assertFalse(out.exists() and any(out.rglob("TEST.toml")))

    def test_live_pinned_tree_when_available(self) -> None:
        src = os.environ.get("GHC_JVM_SRC")
        if not src or not Path(src).is_dir():
            self.skipTest("GHC_JVM_SRC unset")
        cases = self.imp.scan(Path(src))
        summary = self.imp.report(cases)
        self.assertGreater(summary["total"], 0)
        self.assertEqual(summary["admitted"], 0)
        self.assertEqual(summary["admitted_fraction"], 0.0)


class RunnerCliTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.runner = load_module("run_conformance", SCRIPTS / "run_conformance.py")

    def test_validate_adapters_and_harness(self) -> None:
        rc = self.runner.main(
            ["--validate", "--features", "strict,laziness,stack,harness,exception", "--root", str(ROOT)]
        )
        self.assertEqual(rc, 0)

    def test_validate_zero_cases_returns_one(self) -> None:
        """C6-5: empty discovery must fail like goal0005_expected.py."""
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf), contextlib.redirect_stderr(buf):
            rc = self.runner.main(
                ["--validate", "--features", "nosuchfeature", "--root", str(ROOT)]
            )
        self.assertEqual(rc, 1)
        self.assertIn("no cases", buf.getvalue().lower())

    def test_census_cli(self) -> None:
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf):
            rc = self.runner.main(["--census", "--features", "laziness", "--root", str(ROOT)])
        self.assertEqual(rc, 0)
        self.assertIn("laziness:", buf.getvalue())

    def test_list_shard(self) -> None:
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf), contextlib.redirect_stderr(io.StringIO()):
            rc = self.runner.main(
                ["--list", "--features", "harness", "--shard", "1/1", "--root", str(ROOT)]
            )
        self.assertEqual(rc, 0)
        self.assertIn("harness/ValuePrint", buf.getvalue())


if __name__ == "__main__":
    unittest.main()
