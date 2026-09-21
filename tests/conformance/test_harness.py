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

    def test_value_observation_is_accepted(self) -> None:
        case_dir = ROOT / "conformance" / "harness" / "ValuePrint"
        case = self.lib.parse_test_toml(case_dir, "harness")
        self.lib.refuse_unobservable(case)  # must not raise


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


class OutsideTmpdirTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.lib = load_module("conformance_lib", SCRIPTS / "conformance_lib.py")

    def test_outside_tempdir_is_not_under_repo(self) -> None:
        path = self.lib.outside_tempdir(prefix="conf-tmp-")
        self.addCleanup(lambda: __import__("shutil").rmtree(path, ignore_errors=True))
        resolved = path.resolve()
        root = ROOT.resolve()
        self.assertFalse(str(resolved).startswith(str(root) + os.sep))


class ImporterTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.imp = load_module(
            "conformance_import_ghc_testsuite",
            SCRIPTS / "conformance_import_ghc_testsuite.py",
        )

    def test_dry_run_reports_admitted_fraction_against_fixture(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-imp-")
        self.addCleanup(tmp.cleanup)
        ghc = Path(tmp.name)
        prim = ghc / "testsuite/tests/primops/should_run"
        codegen = ghc / "testsuite/tests/codeGen/should_run"
        prim.mkdir(parents=True)
        codegen.mkdir(parents=True)
        (prim / "Good.hs").write_text(
            "{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nmain = print (1 :: Int)\n",
            encoding="utf-8",
        )
        (prim / "BadTH.hs").write_text(
            "{-# LANGUAGE TemplateHaskell #-}\nmodule Main where\nmain = print 1\n",
            encoding="utf-8",
        )
        (codegen / "Plain.hs").write_text("module Main where\nmain = print (1 :: Int)\n", encoding="utf-8")
        cases = self.imp.scan(ghc)
        summary = self.imp.report(cases)
        self.assertEqual(summary["total"], 3)
        self.assertEqual(summary["admitted"], 2)
        self.assertAlmostEqual(summary["admitted_fraction"], 2 / 3)

    def test_live_pinned_tree_when_available(self) -> None:
        src = os.environ.get("GHC_JVM_SRC")
        if not src or not Path(src).is_dir():
            self.skipTest("GHC_JVM_SRC unset")
        cases = self.imp.scan(Path(src))
        summary = self.imp.report(cases)
        self.assertGreater(summary["total"], 0)
        self.assertIn("admitted_fraction", summary)
        # Headline metric exists and is in [0, 1].
        self.assertGreaterEqual(summary["admitted_fraction"], 0.0)
        self.assertLessEqual(summary["admitted_fraction"], 1.0)


class RunnerCliTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.runner = load_module("run_conformance", SCRIPTS / "run_conformance.py")

    def test_validate_adapters_and_harness(self) -> None:
        rc = self.runner.main(
            ["--validate", "--features", "strict,laziness,stack,harness", "--root", str(ROOT)]
        )
        self.assertEqual(rc, 0)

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
