# SPDX-License-Identifier: Apache-2.0
"""Unit tests for the Tier 5 suite runner (gate, smoke argv, manifests).

Hermetic: no GHC invocation, no network, no writes to the repository.
Fixtures live in temporary directories; the real manifests and
perf-history are read read-only.
"""
from __future__ import annotations

import contextlib
import copy
import importlib.util
import io
import json
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "scripts" / "run_tier5_suite.py"
TIER5_MANIFEST = ROOT / "benchmarks" / "suite" / "tier5" / "manifest.json"
TOP_MANIFEST = ROOT / "benchmarks" / "suite" / "manifest.json"


def load_runner():
    spec = importlib.util.spec_from_file_location("run_tier5_suite", RUNNER)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


R = load_runner()


def fixture_history(cells: dict) -> dict:
    return {
        "schema_version": 1,
        "snapshots": [
            {
                "id": "fixture-snap",
                "cells": cells,
            }
        ],
    }


def write_json(tmp: Path, name: str, payload: dict) -> Path:
    path = tmp / name
    path.write_text(json.dumps(payload), encoding="utf-8")
    return path


class MeasureGateTests(unittest.TestCase):
    def test_refuses_when_any_warm_cell_at_or_above_gate(self) -> None:
        history = fixture_history(
            {
                "a:default": {"warm_ratio": 1.5, "cold_ratio": 1.2},
                "b:default": {"warm_ratio": 2.5, "cold_ratio": 1.1},
            }
        )
        _, violations = R.check_measure_gate(history)
        self.assertTrue(any(v.startswith("b:default warm") for v in violations))

    def test_refuses_when_any_cold_cell_at_or_above_gate(self) -> None:
        history = fixture_history(
            {
                "a:default": {"warm_ratio": 1.1, "cold_ratio": 3.7},
            }
        )
        _, violations = R.check_measure_gate(history)
        self.assertTrue(any(v.startswith("a:default cold") for v in violations))

    def test_boundary_exactly_2x_refuses(self) -> None:
        history = fixture_history(
            {
                "a:default": {"warm_ratio": 1.9999, "cold_ratio": 2.0},
            }
        )
        _, violations = R.check_measure_gate(history)
        self.assertEqual(len(violations), 1)
        self.assertIn("cold", violations[0])

    def test_missing_ratio_refuses_fail_closed(self) -> None:
        history = fixture_history(
            {
                "a:default": {"warm_ratio": None, "cold_ratio": 1.1},
            }
        )
        _, violations = R.check_measure_gate(history)
        self.assertTrue(any("missing data" in v for v in violations))

    def test_admits_when_all_cells_below_gate(self) -> None:
        history = fixture_history(
            {
                "a:default": {"warm_ratio": 1.99, "cold_ratio": 1.5},
                "b:opt": {"warm_ratio": 0.5, "cold_ratio": 1.999},
            }
        )
        _, violations = R.check_measure_gate(history)
        self.assertEqual(violations, [])

    def test_empty_snapshots_is_usage_error(self) -> None:
        with self.assertRaises(R.UsageError):
            R.check_measure_gate({"snapshots": []})

    def test_main_measure_refuses_fixture(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-test-") as tmp:
            hist = write_json(
                Path(tmp),
                "perf.json",
                fixture_history({"x:default": {"warm_ratio": 2.1, "cold_ratio": 1.0}}),
            )
            code = R.main(["--mode", "measure", "--perf-history", str(hist)])
            self.assertEqual(code, 2)

    def test_main_measure_admits_fixture(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-test-") as tmp:
            hist = write_json(
                Path(tmp),
                "perf.json",
                fixture_history({"x:default": {"warm_ratio": 1.2, "cold_ratio": 1.3}}),
            )
            code = R.main(["--mode", "measure", "--perf-history", str(hist)])
            self.assertEqual(code, 0)

    def test_live_perf_history_parses_and_gate_is_self_consistent(self) -> None:
        history = R.load_perf_history(Path(R.DEFAULT_PERF_HISTORY))
        snapshot_id, violations = R.check_measure_gate(history)
        self.assertTrue(snapshot_id)
        self.assertIsInstance(violations, list)
        cells = history["snapshots"][-1]["cells"]
        recomputed = sum(
            1
            for cell in cells.values()
            for key in ("warm_ratio", "cold_ratio")
            if cell.get(key) is None or cell.get(key) >= 2.0
        )
        self.assertEqual(len(violations), recomputed)


class SmokeArgvTests(unittest.TestCase):
    def test_compile_argv_has_strict_flags(self) -> None:
        argv = R.compile_argv(Path("/ghc"), {"id": "x", "path": "layer1/x"}, Path("/o"), Path("/b"))
        for flag in ("-O1", "-Wall", "-Werror", "-threaded", "-rtsopts"):
            self.assertIn(flag, argv)
        self.assertTrue(any(a.startswith("-i") and a.endswith("harness") for a in argv))

    def test_smoke_argv_small_scale_and_variant(self) -> None:
        bench = {"smoke_parameters": {"records": 1000}, "variants": ["default"]}
        argv = R.smoke_argv(Path("/b"), bench, "default", 11)
        self.assertIn("--smoke", argv)
        self.assertIn("--warmup", argv)
        self.assertIn("--iterations", argv)
        self.assertIn("--records", argv)
        argv2 = R.smoke_argv(Path("/b"), bench, "parsec", 11)
        self.assertIn("--variant", argv2)
        self.assertIn("parsec", argv2)

    def test_validate_smoke_output_extracts_checksum(self) -> None:
        out = "11 42\n12 43\nchecksum 99\n"
        self.assertEqual(R.validate_smoke_output(out), 99)

    def test_validate_smoke_output_rejects_missing_checksum(self) -> None:
        with self.assertRaises(ValueError):
            R.validate_smoke_output("11 42\nno checksum here\n")


class ManifestTests(unittest.TestCase):
    def test_tier5_manifest_loads_with_nineteen_families(self) -> None:
        manifest = R.load_tier5_manifest()
        self.assertEqual(len(manifest.get("families", [])), 19)

    def test_blocked_family_maps_to_skip(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = dict((f["id"], b) for f, b in R.runnable_families(manifest))
        self.assertIsNone(fams["aeson-megaparsec"])

    def test_runnable_families_have_schema_and_small_smoke(self) -> None:
        manifest = R.load_tier5_manifest()
        runnable = [(f, b) for f, b in R.runnable_families(manifest) if b is not None]
        self.assertEqual(len(runnable), 18)
        for family, bench in runnable:
            for key in ("id", "tier", "variants", "parameters", "smoke_parameters", "dependencies"):
                self.assertIn(key, bench, f"{family['id']} missing {key}")
            self.assertEqual(bench["tier"], 5)
            for key, smoke_val in bench["smoke_parameters"].items():
                full_val = bench["parameters"][key]
                self.assertLess(smoke_val, full_val, f"{family['id']}.{key} smoke not smaller")

    def test_frontend_variants(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = {f["id"]: b for f, b in R.runnable_families(manifest) if b is not None}
        self.assertEqual(fams["alex-happy-parsec-frontends"]["variants"], ["table-driven", "parsec"])

    def test_aeson_bench_marks_blocked(self) -> None:
        payload = json.loads((ROOT / "benchmarks/suite/tier5/layer2/aeson-megaparsec/bench.json").read_text(encoding="utf-8"))
        self.assertEqual(payload.get("status"), "blocked-pending-pin-approval")

    def test_tier5_disjoint_from_top_manifest(self) -> None:
        top = json.loads(TOP_MANIFEST.read_text(encoding="utf-8"))
        top_ids = {f["id"] for f in top["families"]}
        manifest = R.load_tier5_manifest()
        tier5_ids = {f["id"] for f in manifest["families"]}
        self.assertTrue(tier5_ids.isdisjoint(top_ids))
        for family in top["families"]:
            self.assertLessEqual(family["tier"], 4)
            self.assertFalse(family["path"].startswith("tier5"))

    def test_unknown_family_is_usage_error(self) -> None:
        manifest = R.load_tier5_manifest()
        with self.assertRaises(R.UsageError):
            R.runnable_families(manifest, ["no-such-family"])


class OutDirTests(unittest.TestCase):
    def test_out_inside_repo_refused(self) -> None:
        with self.assertRaises(R.UsageError):
            R.resolve_out(str(ROOT / "some-scratch"))

    def test_out_outside_repo_created(self) -> None:
        with tempfile.TemporaryDirectory(prefix="tier5-test-") as tmp:
            target = Path(tmp) / "nested" / "out"
            resolved = R.resolve_out(str(target))
            self.assertTrue(resolved.is_dir())

    def test_main_smoke_requires_out(self) -> None:
        code = R.main(["--mode", "oracle-smoke"])
        self.assertEqual(code, 2)


class LayerSelectionTests(unittest.TestCase):
    def test_layer_1_selects_ten_families(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = R.select_families(manifest, "1")
        self.assertEqual(len(fams), 10)
        for family, _ in fams:
            self.assertEqual(family["layer"], 1)

    def test_layer_2_selects_eight_runnable_families(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = R.select_families(manifest, "2")
        self.assertEqual(
            sorted(f["id"] for f, _ in fams),
            ["bytestring-json-parsec", "cabal-solver-dryrun", "ghc-api-core-lint", "hindley-milner-typeinfer", "lz77-sliding-codec", "mini-sql-planner", "pandoc-doc-convert", "sat-cdcl-solver"],
        )

    def test_layer_all_hides_blocked_by_default(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = R.select_families(manifest, "all")
        ids = [f["id"] for f, _ in fams]
        self.assertEqual(len(fams), 18)
        self.assertNotIn("aeson-megaparsec", ids)

    def test_include_blocked_reports_skip_never_build(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = R.select_families(manifest, "all", include_blocked=True)
        blocked = {f["id"]: b for f, b in fams if b is None}
        self.assertEqual(set(blocked), {"aeson-megaparsec"})
        self.assertEqual(len(fams), 19)

    def test_single_family_selection(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = R.select_families(manifest, "all", ["pandoc-doc-convert"])
        self.assertEqual(len(fams), 1)
        self.assertEqual(fams[0][0]["id"], "pandoc-doc-convert")
        self.assertIsNotNone(fams[0][1])

    def test_unknown_family_and_bad_layer_are_usage_errors(self) -> None:
        manifest = R.load_tier5_manifest()
        with self.assertRaises(R.UsageError):
            R.select_families(manifest, "all", ["no-such-family"])
        with self.assertRaises(R.UsageError):
            R.select_families(manifest, "3")
        with self.assertRaises(R.UsageError):
            R.normalize_layer("9")


class ListModeTests(unittest.TestCase):
    def run_main_capturing(self, argv: list[str]) -> tuple[int, str]:
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf):
            code = R.main(argv)
        return code, buf.getvalue()

    def test_list_all_reports_eighteen_runnable(self) -> None:
        code, out = self.run_main_capturing(["--mode", "list"])
        self.assertEqual(code, 0)
        lines = [line for line in out.splitlines() if line.startswith("FAMILY ")]
        self.assertEqual(len(lines), 18)
        self.assertNotIn("aeson-megaparsec", out)

    def test_list_layer_1_reports_ten(self) -> None:
        code, out = self.run_main_capturing(["--mode", "list", "--layer", "1"])
        self.assertEqual(code, 0)
        lines = [line for line in out.splitlines() if line.startswith("FAMILY ")]
        self.assertEqual(len(lines), 10)
        self.assertTrue(all("layer=1" in line for line in lines))

    def test_list_layer_2_reports_eight(self) -> None:
        code, out = self.run_main_capturing(["--mode", "list", "--layer", "2"])
        self.assertEqual(code, 0)
        lines = [line for line in out.splitlines() if line.startswith("FAMILY ")]
        self.assertEqual(len(lines), 8)
        self.assertIn("bytestring-json-parsec", out)
        self.assertIn("ghc-api-core-lint", out)

    def test_list_family_filter_and_include_blocked(self) -> None:
        code, out = self.run_main_capturing(["--mode", "list", "--family", "pandoc-doc-convert"])
        self.assertEqual(code, 0)
        lines = [line for line in out.splitlines() if line.startswith("FAMILY ")]
        self.assertEqual(len(lines), 1)
        code, out = self.run_main_capturing(["--mode", "list", "--include-blocked"])
        self.assertEqual(code, 0)
        self.assertIn("aeson-megaparsec", out)
        self.assertIn("blocked-pending-pin-approval", out)

    def test_list_unknown_family_is_usage_error(self) -> None:
        code = R.main(["--mode", "list", "--family", "no-such-family"])
        self.assertEqual(code, 2)


class ValidateManifestTests(unittest.TestCase):
    def test_live_manifest_validates_clean(self) -> None:
        manifest = R.load_tier5_manifest()
        self.assertEqual(R.validate_tier5_manifest(manifest), [])
        code = R.main(["--mode", "validate-manifest"])
        self.assertEqual(code, 0)

    def test_duplicate_id_is_invalid(self) -> None:
        manifest = copy.deepcopy(R.load_tier5_manifest())
        manifest["families"].append(copy.deepcopy(manifest["families"][0]))
        errors = R.validate_tier5_manifest(manifest)
        self.assertTrue(any("duplicate family id" in e for e in errors))

    def test_bad_layer_and_path_mismatch_are_invalid(self) -> None:
        manifest = copy.deepcopy(R.load_tier5_manifest())
        manifest["families"][0]["layer"] = 3
        errors = R.validate_tier5_manifest(manifest)
        self.assertTrue(any("layer must be 1 or 2" in e for e in errors))
        self.assertTrue(any("does not match layer" in e for e in errors))

    def test_smoke_not_smaller_than_full_is_invalid(self) -> None:
        manifest = copy.deepcopy(R.load_tier5_manifest())
        target = next(f for f in manifest["families"] if f["id"] == "text-utf8-pipeline")
        bench_path = R.TIER5_DIR / target["path"] / "bench.json"
        payload = json.loads(bench_path.read_text(encoding="utf-8"))
        payload["smoke_parameters"] = dict(payload["parameters"])
        real_load = json.load

        def fake_load(fh, *args, **kwargs):
            data = real_load(fh, *args, **kwargs)
            if isinstance(data, dict) and data.get("id") == "text-utf8-pipeline":
                return payload
            return data

        json.load = fake_load  # type: ignore[method-assign]
        try:
            errors = R.validate_tier5_manifest(manifest)
        finally:
            json.load = real_load  # type: ignore[method-assign]
        self.assertTrue(any("is not smaller than full" in e for e in errors))

    def test_missing_directory_is_invalid(self) -> None:
        manifest = copy.deepcopy(R.load_tier5_manifest())
        manifest["families"][0]["path"] = "layer1/no-such-dir"
        errors = R.validate_tier5_manifest(manifest)
        self.assertTrue(any("missing directory" in e for e in errors))

    def test_blocked_family_with_variants_is_invalid(self) -> None:
        manifest = copy.deepcopy(R.load_tier5_manifest())
        blocked = next(f for f in manifest["families"] if f["id"] == "aeson-megaparsec")
        blocked["variants"] = ["default"]
        errors = R.validate_tier5_manifest(manifest)
        self.assertTrue(any("blocked family must have empty variants" in e for e in errors))


class GhcFlagsTests(unittest.TestCase):
    def test_absent_flags_compile_without_extra_argv(self) -> None:
        argv = R.compile_argv(Path("/ghc"), {"id": "x", "path": "layer1/x"}, Path("/o"), Path("/b"))
        self.assertNotIn("-package", argv)

    def test_package_ghc_inserted_before_make_with_outputdir_adjacent(self) -> None:
        bench = {"ghc_flags": ["-package", "ghc"]}
        argv = R.compile_argv(
            Path("/ghc"), {"id": "ghc-api-core-lint", "path": "layer2/ghc-api-core-lint"},
            Path("/o"), Path("/b"), bench,
        )
        self.assertIn("-package", argv)
        self.assertIn("ghc", argv)
        self.assertLess(argv.index("-package"), argv.index("--make"))
        outdir = argv.index("-outputdir")
        self.assertEqual(argv[outdir + 1], "/o")

    def test_forbidden_flags_rejected(self) -> None:
        with self.assertRaises(R.UsageError):
            R.check_ghc_flags(["-O0"], "x")
        with self.assertRaises(R.UsageError):
            R.check_ghc_flags(["-package"], "x")
        with self.assertRaises(R.UsageError):
            R.check_ghc_flags("-package ghc", "x")
        with self.assertRaises(R.UsageError):
            R.check_ghc_flags(["-package", "ghc;rm"], "x")
        self.assertEqual(R.check_ghc_flags(None, "x"), [])


class MeasureGateExplicitTests(unittest.TestCase):
    def test_live_perf_history_measure_matches_recomputed_gate(self) -> None:
        history = R.load_perf_history(Path(R.DEFAULT_PERF_HISTORY))
        _, violations = R.check_measure_gate(history)
        expected = 2 if violations else 0
        code = R.main(["--mode", "measure"])
        self.assertEqual(code, expected)
        if violations:
            self.assertGreater(len(violations), 0)


class DeterminismContractTests(unittest.TestCase):
    def test_every_runnable_bench_claims_deterministic_oracle(self) -> None:
        manifest = R.load_tier5_manifest()
        for family, bench in R.runnable_families(manifest):
            if bench is None:
                continue
            oracle = bench.get("oracle", "")
            self.assertIn("deterministic", oracle, f"{family['id']} oracle must promise determinism")

    def test_every_main_uses_shared_harness_checksum(self) -> None:
        manifest = R.load_tier5_manifest()
        for family, bench in R.runnable_families(manifest):
            if bench is None:
                continue
            main_src = (R.TIER5_DIR / family["path"] / "Main.hs").read_text(encoding="utf-8")
            for token in ("runBenchmark", "maskResult", "mix"):
                self.assertIn(token, main_src, f"{family['id']}/Main.hs must use {token}")
            self.assertIn(f'"{family["id"]}"', main_src)

    def test_multi_module_benches_list_files_present_on_disk(self) -> None:
        manifest = R.load_tier5_manifest()
        multi = 0
        for family, bench in R.runnable_families(manifest):
            if bench is None or "modules" not in bench:
                continue
            multi += 1
            for mod in bench["modules"]:
                self.assertTrue(
                    (R.TIER5_DIR / family["path"] / mod).is_file(),
                    f"{family['id']}: listed {mod} missing on disk",
                )
        self.assertGreaterEqual(multi, 3)


class NewFamiliesTests(unittest.TestCase):
    def test_bytestring_json_parsec_variants_and_scale(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = {f["id"]: b for f, b in R.runnable_families(manifest) if b is not None}
        bench = fams["bytestring-json-parsec"]
        self.assertEqual(bench["variants"], ["stream-scan", "parsec-schema"])
        self.assertEqual(bench["parameters"], {"kilobytes": 2048})
        self.assertEqual(bench["smoke_parameters"], {"kilobytes": 64})
        self.assertEqual(
            sorted(bench["dependencies"]),
            ["base", "bytestring", "containers", "deepseq", "parsec", "text"],
        )

    def test_ghc_api_core_lint_scale_and_package_flag(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = {f["id"]: b for f, b in R.runnable_families(manifest) if b is not None}
        bench = fams["ghc-api-core-lint"]
        self.assertEqual(bench["parameters"], {"modules": 40})
        self.assertEqual(bench["smoke_parameters"], {"modules": 4})
        self.assertEqual(bench["ghc_flags"], ["-package", "ghc"])
        self.assertIn("ghc", bench["dependencies"])

    def test_layer2_family_set(self) -> None:
        manifest = R.load_tier5_manifest()
        layer2 = sorted(f["id"] for f in manifest["families"] if f.get("layer") == 2)
        self.assertEqual(
            layer2,
            ["aeson-megaparsec", "bytestring-json-parsec", "cabal-solver-dryrun", "ghc-api-core-lint", "hindley-milner-typeinfer", "lz77-sliding-codec", "mini-sql-planner", "pandoc-doc-convert", "sat-cdcl-solver"],
        )

    def test_sat_cdcl_solver_scale_and_deps(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = {f["id"]: b for f, b in R.runnable_families(manifest) if b is not None}
        bench = fams["sat-cdcl-solver"]
        self.assertEqual(bench["variants"], ["default"])
        self.assertEqual(bench["parameters"], {"vars": 150, "clauses": 400})
        self.assertEqual(bench["smoke_parameters"], {"vars": 24, "clauses": 64})
        self.assertEqual(sorted(bench["dependencies"]), ["base", "containers"])

    def test_mini_sql_planner_variants_and_scale(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = {f["id"]: b for f, b in R.runnable_families(manifest) if b is not None}
        bench = fams["mini-sql-planner"]
        self.assertEqual(bench["variants"], ["nested-loop", "hash-join"])
        self.assertEqual(bench["parameters"], {"tables": 3, "rows": 1500})
        self.assertEqual(bench["smoke_parameters"], {"tables": 2, "rows": 150})
        self.assertEqual(sorted(bench["dependencies"]), ["base", "containers"])

    def test_hindley_milner_typeinfer_scale_and_deps(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = {f["id"]: b for f, b in R.runnable_families(manifest) if b is not None}
        bench = fams["hindley-milner-typeinfer"]
        self.assertEqual(bench["variants"], ["default"])
        self.assertEqual(bench["parameters"], {"exprs": 400, "depth": 8})
        self.assertEqual(bench["smoke_parameters"], {"exprs": 40, "depth": 5})
        self.assertEqual(sorted(bench["dependencies"]), ["base", "containers"])

    def test_lz77_sliding_codec_scale_and_deps(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = {f["id"]: b for f, b in R.runnable_families(manifest) if b is not None}
        bench = fams["lz77-sliding-codec"]
        self.assertEqual(bench["variants"], ["default"])
        self.assertEqual(bench["parameters"], {"kilobytes": 512})
        self.assertEqual(bench["smoke_parameters"], {"kilobytes": 32})
        self.assertEqual(sorted(bench["dependencies"]), ["base", "bytestring", "containers"])

    def test_cabal_solver_lists_five_modules(self) -> None:
        manifest = R.load_tier5_manifest()
        fams = {f["id"]: b for f, b in R.runnable_families(manifest) if b is not None}
        bench = fams["cabal-solver-dryrun"]
        self.assertEqual(
            bench["modules"],
            ["CabalCorpusGen.hs", "VersionConstraintSet.hs", "ConflictBackjumpSolver.hs", "InstallPlanRender.hs", "Main.hs"],
        )
        self.assertEqual(bench["variants"], ["default"])

    def test_all_manifest_families_have_bench_or_blocked_status(self) -> None:
        manifest = R.load_tier5_manifest()
        for family in manifest["families"]:
            fid = family["id"]
            bench_path = R.TIER5_DIR / family["path"] / "bench.json"
            if family.get("status") == "blocked-pending-pin-approval":
                payload = json.loads(bench_path.read_text(encoding="utf-8"))
                self.assertEqual(payload.get("status"), "blocked-pending-pin-approval")
                self.assertEqual(payload.get("variants"), [])
            else:
                self.assertTrue(bench_path.is_file(), f"{fid} runnable but bench.json missing")


if __name__ == "__main__":
    unittest.main()
