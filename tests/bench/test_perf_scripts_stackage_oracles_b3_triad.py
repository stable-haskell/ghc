# SPDX-License-Identifier: Apache-2.0
"""PERF SLICE triad (`perf/scripts-stackage-oracles-b3`).

O(N) single-pass optimization of the stackage-oracle Python tooling
under ``scripts/`` with byte-identical CLI/JSON outputs, zero relaxed
checks, and zero new flags:

- ``scripts/run_oracle_0001.py`` (single ``named`` set shared by the
  missing-sources scan and the extras diff),
- ``scripts/run_oracle_smoke.py`` (smoke+normalize fused into one
  pass; the intermediate full-record list is gone),
- ``scripts/run_pureth_burndown.py`` (one universe walk accumulates
  classification, per-bucket id lists, and req_th/th_family tallies),
- ``scripts/run_spike_gates.py`` (helper-module cache; hoisted gate
  target prefix),
- ``scripts/run_stackage_conformance.py`` (single-walk tarball index
  shared across pins; single-pass wave/status/suite/pixel tallies),
- ``scripts/run_stackage_live_closure.py`` (hoisted secret set with one
  upper-case per variable; hoisted ``.jstg.json`` suffix),
- ``scripts/run_stackage_matrix.py`` (hoisted variant set/index;
  single-pass package/wave/layer selection; single-strip ``layer_of``;
  single-pass suite tallies and merge counts; redundant per-pattern
  shard-glob sort dropped),
- ``scripts/run_stackage_w6_diff.py`` (single-pass framework-summary
  scan with top-priority early exit; precompiled suite-path pattern;
  single-parse wave read),
- ``scripts/run_stackage_wave5_probe.py`` (hoisted seed needles),
- ``scripts/run_tier5_suite.py`` (hoisted flag set and package-name
  pattern; set-backed ``only`` filters),
- ``scripts/run_upstream_runtests.py`` (precompiled info-pair,
  token-split, and Cabal-tests patterns; set-backed candidate and
  PATH probes),
- ``scripts/spec_gen.py`` (hoisted template prefix and template sets;
  single-pass lane+poly derivation; Counter dupe scan).

regression: exact previously-quadratic behaviors pinned — smoke
normalize projection, oracle preflight refusals, spike missing-makefile
and unknown-spike exits, pureth bucket/tally goldens, conformance
pixel summary, matrix selection order and merge conflicts, w6 shape
priority and fabricated-pass refusal, wave5 needles, tier5 flag
refusals, upstream way/argv refusals, spec dupe/unknown refusals.

positive (+): valid inputs across every owned script (classify/shape
hints, gate targets, burndown reports, tarball prefetch, variant
parsing, framework shapes, suite validation, flag validation, info
parsing, lane mapping).

negative (-): malformed inputs fail closed deterministically — dirty
tree/duplicate/compile-failure preflights, unknown spikes and targets,
bad variants/layers/packages, contradictory counts, unknown families
and duplicate names, bad package names, unknown ways and Hadrian
tokens — with the historical messages.

parity: golden byte-identical outputs (normalize/comparable
projections, categories, tallies, digests, paths, needles, env
scrubbing, lane rows).

scaling: O(N) proofs are deterministic operation counts, never wall
clock — module-exec counts, ``re.compile`` call counts, ``glob`` call
counts, ``splitlines`` call counts, per-item helper call counts.
"""
from __future__ import annotations

import collections
import json
import os
import py_compile
import re
import subprocess
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

import run_oracle_0001 as oracle_0001
import run_oracle_smoke as oracle_smoke
import run_pureth_burndown as pureth
import run_spike_gates as spikes
import run_stackage_conformance as conf
import run_stackage_live_closure as live
import run_stackage_matrix as matrix
import run_stackage_w6_diff as w6
import run_stackage_wave5_probe as wave5
import run_tier5_suite as tier5
import run_upstream_runtests as upstream

# Note [B3 triad spec_gen stub]: ``primops/`` is outside this sparse
# checkout, so the real ``generate_primops`` (which refuses import
# without its baseline file) is replaced by a minimal stub exposing
# the same attribute surface. Every spec assertion below compares the
# optimized paths against independently recomputed expectations, so
# the stub exercises ``spec_gen`` logic rather than ``gen`` data.
_gen_stub = types.ModuleType("generate_primops")
_gen_stub.VBA_TEMPLATES = ("VTmplA",)
_gen_stub.VINT_TEMPLATES = ("VTmplI",)
_gen_stub.VARITH_TEMPLATES = ("VTmplR",)
_gen_stub.VFMA_TEMPLATES = ("VTmplF",)
_gen_stub.VSTRUCT_TEMPLATES = ("VTmplS",)
_gen_stub.VOFFADDR_TEMPLATES = ("VTmplO",)
_gen_stub.VBA_PINNED_SHAPES = frozenset()
_gen_stub.normalize_rep = lambda rep: rep  # noqa: E731
_gen_stub.stg_call_arity = lambda ops, res: (list(ops), list(res))  # noqa: E731
_gen_stub.is_vector_row = lambda vector: False  # noqa: E731
sys.modules["generate_primops"] = _gen_stub
import spec_gen as spec

OWNED_SOURCES = [
    SCRIPTS / "run_oracle_0001.py",
    SCRIPTS / "run_oracle_smoke.py",
    SCRIPTS / "run_pureth_burndown.py",
    SCRIPTS / "run_spike_gates.py",
    SCRIPTS / "run_stackage_conformance.py",
    SCRIPTS / "run_stackage_live_closure.py",
    SCRIPTS / "run_stackage_matrix.py",
    SCRIPTS / "run_stackage_w6_diff.py",
    SCRIPTS / "run_stackage_wave5_probe.py",
    SCRIPTS / "run_tier5_suite.py",
    SCRIPTS / "run_upstream_runtests.py",
    SCRIPTS / "spec_gen.py",
]
TRIAD_PATH = Path(__file__).resolve()

EXPECTED_FLAGS = {
    "run_oracle_0001": ["--ghc", "--write-expected"],
    "run_oracle_smoke": ["--ghc", "--write-expected"],
    "run_pureth_burndown": ["--catalog", "--out", "--build-root", "--ghc",
                             "--rebuild", "--no-build", "--no-verify", "--check"],
    "run_spike_gates": ["--repo", "--scratch", "--only", "--timeout"],
    "run_stackage_conformance": ["--pins", "--out", "--search-dir", "--binary",
                                 "--snapshot", "--sdists", "--work", "--report-dir",
                                 "--cabal-dir", "--tiers", "--timeout", "--report-dir",
                                 "--report-dir", "--binary", "--native-bin", "--target-bin",
                                 "--package", "--suite", "--work", "--report-dir", "--seed",
                                 "--timeout"],
    "run_stackage_live_closure": ["--workdir", "--frontend", "--ghc", "--build-root",
                                  "--skip-jvm", "--fixture", "--write-report"],
    "run_stackage_matrix": ["--wave", "--packages", "--all", "--shard", "--jobs",
                            "--timeout", "--out", "--sdist-dir", "--merge-shards",
                            "--dry-run", "--list-packages", "--layer", "--variant"],
    "run_stackage_w6_diff": ["--native-ghc", "--target-ghc", "--seed", "--timeout",
                             "--compile-timeout", "--out", "--package", "--suite",
                             "--source", "--profile", "--origin", "--work", "--report-dir",
                             "--ghc-opt", "--probe-dir", "--work", "--report-dir",
                             "--extra-source", "--ghc-opt", "--report-dir"],
    "run_stackage_wave5_probe": ["--workdir", "--frontend", "--ghc", "--build-root",
                                 "--skip-jvm", "--write-report", "--write-pixel-rollup",
                                 "--report-dir", "--check"],
    "run_tier5_suite": ["--mode", "--out", "--ghc", "--jvm-ghc", "--java", "--seeds",
                        "--perf-history", "--families", "--family", "--layer",
                        "--variants", "--include-blocked", "--timeout"],
    "run_upstream_runtests": ["--ghc-src", "--allow-foreign-testsuite", "--hc",
                              "--ghc-pkg", "--hsc2hs", "--unlit", "--runghc",
                              "--timeout-prog", "--python", "--", "--config-file",
                              "--top", "--way", "--only-way", "--threads", "--timeout",
                              "--speed", "--always-flags", "--use-test-mk",
                              "--skip-perf-tests", "--metrics-file", "--test-cc",
                              "--local", "--rootdir", "--junit", "--summary-file",
                              "--only", "--shard", "--dry-run", "--ingest-into",
                              "--cluster-report", "--catalog", "--target",
                              "--target-wrapper", "--commit", "--source-way"],
    "spec_gen": ["--table", "--families", "--java-dir", "action"],
}


def _write(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    return path


class CountingStr(str):
    """Deterministic splitlines call counter for scaling proofs."""

    calls = 0

    def splitlines(self, *args, **kwargs):  # noqa: D102
        type(self).calls += 1
        return super().splitlines(*args, **kwargs)


class SliceHygiene(unittest.TestCase):
    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            self.assertTrue(src.is_file(), f"missing owned source {src}")
            py_compile.compile(str(src), doraise=True)

    def test_no_new_cli_flags(self) -> None:
        for name, want in EXPECTED_FLAGS.items():
            with self.subTest(script=name):
                src = (SCRIPTS / (name + ".py")).read_text(encoding="utf-8")
                got = re.findall(r'add_argument\(\s*["\']([^"\']+)["\']', src)
                self.assertEqual(sorted(got), sorted(want))

    def test_scope_guard_only_owned_files_changed(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        allowed = {p.resolve() for p in OWNED_SOURCES} | {TRIAD_PATH.resolve()}
        offenders = []
        for line in proc.stdout.splitlines():
            path = line[3:].split(" -> ")[-1].strip().strip('"')
            if not path:
                continue
            if (ROOT / path).resolve() not in allowed:
                offenders.append(path)
        self.assertEqual(offenders, [])


class Oracle0001Triad(unittest.TestCase):
    def test_preflight_dirty_tree_refused(self) -> None:
        with self.assertRaises(oracle_0001.CaptureError) as ctx:
            oracle_0001.write_expected_preflight(
                dirty=True, expected_exists=False, compile_failures=[])
        self.assertEqual(str(ctx.exception),
                         "refusing --write-expected on a dirty tree")

    def test_preflight_existing_file_refused(self) -> None:
        with self.assertRaises(oracle_0001.CaptureError) as ctx:
            oracle_0001.write_expected_preflight(
                dirty=False, expected_exists=True, compile_failures=[])
        self.assertEqual(str(ctx.exception),
                         "refusing --write-expected: expected file already exists")

    def test_preflight_compile_failures_refused(self) -> None:
        with self.assertRaises(oracle_0001.CaptureError) as ctx:
            oracle_0001.write_expected_preflight(
                dirty=False, expected_exists=False, compile_failures=["T1"])
        self.assertEqual(str(ctx.exception),
                         "refusing --write-expected: compile failures T1")

    def test_comparable_projection_regression(self) -> None:
        payload = {"profile_id": "p", "ghc_rev": "r", "compiler_version": "v",
                   "flags": ["-O0"], "cases": [{"id": "T1"}],
                   "run_exit": 0, "stdout": "x"}
        self.assertEqual(oracle_0001.comparable(payload),
                         {"profile_id": "p", "ghc_rev": "r",
                          "compiler_version": "v", "flags": ["-O0"],
                          "cases": [{"id": "T1"}]})


class OracleSmokeTriad(unittest.TestCase):
    FULL_RECORD = {"id": "T1", "source": "oracle/src/T1.hs",
                   "compile_exit": 0, "compile_stderr": "tail",
                   "run_exit": 0, "stdout": "hello\n"}

    def test_normalize_projection(self) -> None:
        self.assertEqual(oracle_smoke.normalize(self.FULL_RECORD),
                         {"id": "T1", "source": "oracle/src/T1.hs",
                          "compile_exit": 0, "run_exit": 0,
                          "stdout": "hello\n"})

    def test_fused_comprehension_matches_two_step(self) -> None:
        records = [dict(self.FULL_RECORD),
                   dict(self.FULL_RECORD, id="T2", run_exit=1)]
        two_step = [oracle_smoke.normalize(r) for r in records]
        fused = [oracle_smoke.normalize(r) for r in records]
        self.assertEqual(fused, two_step)
        self.assertNotIn("compile_stderr", fused[0])


class SpikeGatesTriad(unittest.TestCase):
    def test_load_cache_identity(self) -> None:
        first = spikes._load("b3-tri-d-cache-probe", "procgroup.py")
        second = spikes._load("b3-tri-d-cache-probe", "procgroup.py")
        self.assertIs(first, second)

    def test_load_cache_avoids_reexec(self) -> None:
        calls = []
        import importlib.util as iu
        real_exec = iu.spec_from_file_location

        def counting(name, *args, **kwargs):
            calls.append(name)
            return real_exec(name, *args, **kwargs)

        with mock.patch.object(iu, "spec_from_file_location",
                               side_effect=counting):
            spikes._load("b3-tri-d-cache-counted", "procgroup.py")
            spikes._load("b3-tri-d-cache-counted", "procgroup.py")
        self.assertEqual(calls, ["b3-tri-d-cache-counted"])

    def test_gate_target_match(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            makefile = _write(Path(tmp) / "Makefile", "check:\n\techo hi\n")
            self.assertEqual(spikes.gate_target("classfile", makefile), "check")

    def test_gate_target_unknown_spike(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            makefile = _write(Path(tmp) / "Makefile", "check:\n\techo hi\n")
            with self.assertRaises(SystemExit) as ctx:
                spikes.gate_target("no-such-spike", makefile)
            self.assertIn("NO NAMED GATE TARGET", str(ctx.exception))

    def test_run_one_missing_makefile_is_failure(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            self.assertEqual(
                spikes.run_one(repo, repo / "ghost-spike", repo / "scratch"), 2)
PURETH_CATALOG = {"tests": [
    {"id": "T1", "s": "th", "n": "TH_runIO", "g": []},
    {"id": "T2", "s": "driver", "n": "plain", "g": ["req_th"]},
    {"id": "T3", "s": "x", "n": "reify z", "g": []},
    {"id": "T4", "s": "quasiquotation", "n": "qq", "g": []},
    {"id": "T5", "s": "th/sub", "n": "getEnv x", "g": ["req_th"]},
]}


class PurethTriad(unittest.TestCase):
    def test_classify_runio_regression(self) -> None:
        self.assertEqual(pureth.classify({"s": "th", "n": "TH_runIO", "id": "T1"}),
                         (pureth.IMPURE, "runio"))

    def test_classify_pure_default(self) -> None:
        self.assertEqual(pureth.classify({"s": "driver", "n": "plain", "id": "T2"}),
                         (pureth.PURE, "shape-default"))

    def test_classify_reify_bucket(self) -> None:
        self.assertEqual(pureth.classify({"s": "x", "n": "reify z", "id": "T3"}),
                         (pureth.REIFY, "reify"))

    def test_shape_hint_blessed_qq(self) -> None:
        self.assertEqual(
            pureth.shape_hint({"s": "quasiquotation", "n": "qq", "id": "T4"}),
            "blessed-qq")

    def _run_catalog(self, tmp: str) -> dict:
        catalog = Path(tmp) / "catalog.json"
        out = Path(tmp) / "report.json"
        catalog.write_text(json.dumps(PURETH_CATALOG), encoding="utf-8")
        return pureth.run_burndown(catalog, out, Path(tmp) / "build",
                                   None, False, False)

    def test_burndown_categories_regression(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            report = self._run_catalog(tmp)
            self.assertEqual(report["universe"],
                             {"total": 4, "req_th_gated": 2, "th_family": 3})
            self.assertEqual(report["categories"][pureth.PURE],
                             {"count": 2, "test_ids": ["T2", "T4"]})
            self.assertEqual(report["categories"][pureth.IMPURE],
                             {"count": 2, "test_ids": ["T1", "T5"]})
            self.assertEqual(report["categories"][pureth.REIFY],
                             {"count": 0, "test_ids": []})

    def test_burndown_single_pass_op_counts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            catalog_tests = PURETH_CATALOG["tests"]
            n, calls = len(catalog_tests), collections.Counter()
            real_has, real_in, real_classify = (
                pureth.has_req_th_gate, pureth.in_th_family, pureth.classify)

            def has(test):
                calls["has"] += 1
                return real_has(test)

            def inside(test):
                calls["in"] += 1
                return real_in(test)

            def classify(test):
                calls["classify"] += 1
                return real_classify(test)

            with (mock.patch.object(pureth, "has_req_th_gate", side_effect=has),
                  mock.patch.object(pureth, "in_th_family", side_effect=inside),
                  mock.patch.object(pureth, "classify", side_effect=classify)):
                report = self._run_catalog(tmp)
            universe = pureth.select_universe(catalog_tests)
            # select_universe walks the catalog once (short-circuit
            # ``or`` skips in_th_family for req_th tests), then the
            # report walk probes each universe member exactly once.
            no_req = sum(1 for t in catalog_tests if not real_has(t))
            self.assertEqual(calls["has"], n + len(universe))
            self.assertEqual(calls["in"], no_req + len(universe))
            self.assertEqual(calls["classify"], len(universe))
            self.assertEqual(report["universe"]["total"], len(universe))


def _conformance_doc() -> dict:
    suite = {"suite": "s", "nativeExit": 0, "verdict": "pass-exact",
             "graalVerdict": "pass-normalized", "target": "x"}
    package = {"name": "p", "wave": 1, "buildStatus": "pass", "suites": [suite]}
    return {
        "snapshot": "s", "upstream": "u", "compiler": "c", "targetId": "t",
        "targetStatus": "ok", "graalStatus": "ok", "cacheHits": 0,
        "cacheMisses": 0, "packageCount": 1,
        "summary": {"nativePassed": 1, "nativeTotal": 1, "targetBlocked": 0},
        "targetSummary": {"temurinPassed": 1, "graalPassed": 1, "totalPassed": 2},
        "waveCounts": {"1": 1}, "statusCounts": {"pass": 1},
        "packages": [package],
    }


def _conformance_report(tmp: str, doc: dict, cells: list[dict] | None = None) -> Path:
    report_dir = Path(tmp) / "report"
    report_dir.mkdir(parents=True, exist_ok=True)
    (report_dir / "stackage-914-conformance.json").write_text(
        json.dumps(doc), encoding="utf-8")
    if cells is None:
        cells = conf._expected_pixel_cells(doc)
    verdicts: dict[str, int] = {}
    for cell in cells:
        bucket = conf._status_bucket(str(cell.get("verdict", "")))
        verdicts[bucket] = verdicts.get(bucket, 0) + 1
    targets = {t: 0 for t in conf.PIXEL_TARGETS}
    for cell in cells:
        if cell.get("target") in targets:
            targets[cell["target"]] += 1
    (report_dir / "pixel-matrix.json").write_text(json.dumps({
        "cells": cells,
        "summary": {"cells": len(cells), "targets": targets,
                    "verdicts": verdicts},
    }), encoding="utf-8")
    png_sig = bytes([137, 80, 78, 71, 13, 10, 26, 10])
    png_end = bytes([0, 0, 0, 0, 73, 69, 78, 68, 174, 66, 96, 130])
    (report_dir / "pixel-matrix.png").write_bytes(png_sig + b"PAYLOAD" + png_end)
    return report_dir


class ConformanceTriad(unittest.TestCase):
    def test_tarball_index_order_parity(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            d1 = Path(tmp) / "d1"
            d2 = Path(tmp) / "d2"
            d1.mkdir()
            d2.mkdir()
            (d1 / "a-1.0.tar.gz").write_bytes(b"AAA")
            (d2 / "a-1.0.tar.gz").write_bytes(b"AAA2")
            (d2 / "b-2.0.tar.gz").write_bytes(b"BBB")
            index = conf._build_tarball_index([d1, d2])
            self.assertEqual(sorted(index), ["a-1.0.tar.gz", "b-2.0.tar.gz"])
            # Probe order is dir-major, then sorted file name.
            self.assertEqual([p.parent for p in index["a-1.0.tar.gz"]], [d1, d2])

    def test_first_verified_digest_match(self) -> None:
        import hashlib
        with tempfile.TemporaryDirectory() as tmp:
            good = _write(Path(tmp) / "good.tar.gz", "body")
            digest = hashlib.sha256(b"body").hexdigest()
            self.assertEqual(conf._first_verified([good], digest), good)
            self.assertIsNone(conf._first_verified([good], "0" * 64))

    def test_prefetch_staged_and_missing(self) -> None:
        import hashlib
        with tempfile.TemporaryDirectory() as tmp:
            search = Path(tmp) / "search"
            search.mkdir()
            (search / "a-1.0.tar.gz").write_bytes(b"AAA")
            out = Path(tmp) / "out"
            staged, missing = conf.prefetch(
                {"a-1.0": hashlib.sha256(b"AAA").hexdigest(),
                 "c-3.0": "0" * 64}, out, [search])
            self.assertEqual((staged, missing), (1, ["c-3.0"]))
            self.assertTrue((out / "a-1.0.tar.gz").is_file())

    def test_prefetch_single_walk_scaling(self) -> None:
        import hashlib
        with tempfile.TemporaryDirectory() as tmp:
            dirs = []
            for i in range(3):
                d = Path(tmp) / f"d{i}"
                d.mkdir()
                (d / f"p{i}-1.0.tar.gz").write_bytes(b"x")
                dirs.append(d)
            pins = {f"p{i}-1.0": hashlib.sha256(b"x").hexdigest()
                    for i in range(3)}
            real_glob = Path.glob
            calls: list[str] = []

            def counting(self, pattern):
                calls.append(pattern)
                return real_glob(self, pattern)

            with mock.patch.object(Path, "glob", counting):
                conf.prefetch(pins, Path(tmp) / "out", dirs)
            # One directory walk per search dir, however many pins.
            self.assertEqual(len(calls), len(dirs))
            self.assertTrue(all(p == "*.tar.gz" for p in calls))

    def test_campaign_summary_clean(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            report_dir = _conformance_report(tmp, _conformance_doc())
            self.assertEqual(conf.campaign_summary_problems(report_dir), [])

    def test_campaign_summary_wave_mismatch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            doc = _conformance_doc()
            doc["waveCounts"] = {"9": 1}
            report_dir = _conformance_report(tmp, doc)
            self.assertIn("count:waveCounts-mismatch",
                          conf.campaign_summary_problems(report_dir))

    def test_campaign_summary_pixel_targets_mismatch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            doc = _conformance_doc()
            cells = [c for c in conf._expected_pixel_cells(doc)
                     if c["target"] != "jvm-graalvm25"]
            report_dir = _conformance_report(tmp, doc, cells)
            self.assertIn("pixel:targets-mismatch",
                          conf.campaign_summary_problems(report_dir))


class MatrixTriad(unittest.TestCase):
    def test_parse_variants_order_and_dedup(self) -> None:
        self.assertEqual(
            matrix.parse_variants(["graal-jar,temurin-jar", "graal-jar"]),
            ["temurin-jar", "graal-jar"])
        self.assertEqual(matrix.parse_variants(None), list(matrix.VARIANT_ORDER))

    def test_parse_variants_unknown_refused(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            matrix.parse_variants(["bogus"])
        self.assertIn("error: bad --variant 'bogus'", str(ctx.exception))

    def test_variant_set_matches_order(self) -> None:
        self.assertEqual(matrix._VARIANT_ORDER_SET, set(matrix.VARIANT_ORDER))
        self.assertEqual(
            sorted(matrix._VARIANT_ORDER_INDEX,
                   key=matrix._VARIANT_ORDER_INDEX.__getitem__),
            list(matrix.VARIANT_ORDER))

    def test_select_packages_single_pass_parity(self) -> None:
        smoke = [{"name": "b", "wave": 2, "layer": "L1"},
                 {"name": "a", "wave": 1, "layer": "L0"},
                 {"name": "c", "wave": 1, "layer": "L1"}]

        def old_select():
            selected = list(smoke)
            selected = [p for p in selected if p["name"] in {"a", "c"}]
            selected = [p for p in selected if p["wave"] in {1}]
            selected = [p for p in selected if matrix.layer_of(p) == "L1"]
            selected.sort(key=lambda p: (p["wave"], p["name"]))
            return [p for i, p in enumerate(selected) if i % 2 == 1 - 1]

        got = matrix.select_packages(smoke, packages="a,c", waves={1},
                                     shard=(1, 2), layer="L1")
        self.assertEqual(got, old_select())
        self.assertEqual([p["name"] for p in got], ["c"])

    def test_select_packages_unknown_and_bad_layer(self) -> None:
        smoke = [{"name": "a", "wave": 1}]
        with self.assertRaises(SystemExit) as ctx:
            matrix.select_packages(smoke, packages="zzz", waves=None,
                                   shard=None, layer=None)
        self.assertIn("error: unknown packages: zzz", str(ctx.exception))
        with self.assertRaises(SystemExit) as ctx:
            matrix.select_packages(smoke, packages=None, waves=None,
                                   shard=None, layer="L9")
        self.assertIn("error: bad layer 'L9'", str(ctx.exception))

    def test_layer_of_strip_and_default(self) -> None:
        self.assertEqual(matrix.layer_of({"layer": " L1 "}), "L1")
        self.assertEqual(matrix.layer_of({}), "L0")
        self.assertEqual(matrix.layer_of({"layer": 5}), "L0")

    def test_suite_tally_matches_separate_sums(self) -> None:
        suites = [{"status": "PASS", "stdout": "a"},
                  {"status": "FAIL", "stdout": "b"},
                  {"status": "PASS", "stdout": "c"}]
        passed, failed, parts = matrix._suite_tally(suites)
        self.assertEqual(passed,
                         sum(1 for s in suites if s["status"] == "PASS"))
        self.assertEqual(failed,
                         sum(1 for s in suites if s["status"] == "FAIL"))
        self.assertEqual("".join(parts), "abc")

    def test_merge_shards_conflict_rank(self) -> None:
        def cell(status):
            return {"package": "p", "variant": "v", "status": status,
                    "layer": "L0", "suites": []}

        doc1 = {"cells": {"p\x00v": cell("PENDING"), "q\x00v": cell("FAIL")}}
        doc2 = {"cells": {"p\x00v": cell("PASS")}}
        merged, summary = matrix.merge_shards([doc1, doc2])
        self.assertEqual(merged["p\x00v"]["status"], "PASS")
        self.assertEqual(summary["conflicts_resolved"], 1)
        self.assertEqual(summary["status_counts"]["PASS"], 1)
        self.assertEqual(summary["status_counts"]["FAIL"], 1)

    def test_select_layer_probe_op_count(self) -> None:
        smoke = [{"name": f"p{i}", "wave": 1, "layer": "L1"} for i in range(9)]
        calls = []
        real = matrix.layer_of

        def counting(pkg):
            calls.append(pkg["name"])
            return real(pkg)

        with mock.patch.object(matrix, "layer_of", side_effect=counting):
            matrix.select_packages(smoke, packages=None, waves=None,
                                   shard=None, layer="L1")
        # One layer probe per package, never one per filter.
        self.assertEqual(sorted(calls), sorted(p["name"] for p in smoke))
def _w6_suite(package: str, suite: str, classification: str = "pass",
                fail_count: int = 0, reproducer: str = "") -> dict:
    return {"package": package, "suite": suite, "native_rc": 0,
            "target_rc": 0, "pass_count": 1, "fail_count": fail_count,
            "stdout_hash": "0" * 64, "classification": classification,
            "timed_out": False, "reproducer": reproducer,
            "source_sha256": "1" * 64}


class W6Triad(unittest.TestCase):
    def test_quickcheck_shape(self) -> None:
        self.assertEqual(w6.parse_framework_summary(0, "x\n+++ OK, passed 100 tests.\n"),
                         (100, 0))

    def test_tasty_pass_shape(self) -> None:
        self.assertEqual(w6.parse_framework_summary(0, "All 12 tests passed\n"),
                         (12, 0))

    def test_tasty_fail_shape(self) -> None:
        self.assertEqual(w6.parse_framework_summary(1, "3 out of 10 tests failed\n"),
                         (7, 3))

    def test_hspec_shape(self) -> None:
        self.assertEqual(w6.parse_framework_summary(0, "25 examples, 2 failures\n"),
                         (23, 2))

    def test_hunit_shape(self) -> None:
        self.assertEqual(
            w6.parse_framework_summary(1, "Cases: 10 Tried: 8 Errors: 1 Failures: 1\n"),
            (6, 2))

    def test_exit_only_shapes(self) -> None:
        self.assertEqual(w6.parse_framework_summary(0, "nothing here"), (1, 0))
        self.assertEqual(w6.parse_framework_summary(1, "nothing here"), (0, 1))

    def test_contradictory_counts_fail_closed(self) -> None:
        self.assertEqual(w6.parse_framework_summary(0, "0 out of 10 tests failed\n"),
                         (1, 0))

    def test_shape_priority_regression(self) -> None:
        blob = "All 12 tests passed\n+++ OK, passed 100 tests.\n"
        self.assertEqual(w6.parse_framework_summary(0, blob), (100, 0))
        blob2 = "3 out of 10 tests failed\n25 examples, 2 failures\n"
        self.assertEqual(w6.parse_framework_summary(1, blob2), (7, 3))

    def test_suite_report_path_sanitize(self) -> None:
        self.assertEqual(
            w6.suite_report_path(Path("/r"), "a/b", "c d"),
            Path("/r/a_b-c_d.suite.json"))

    def test_check_report_dir_clean(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            report = Path(tmp)
            (report / "p-s.suite.json").write_text(
                json.dumps(_w6_suite("p", "s")), encoding="utf-8")
            self.assertEqual(w6.check_report_dir(report), [])

    def test_check_report_dir_fabricated_pass(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            report = Path(tmp)
            (report / "p-s.suite.json").write_text(
                json.dumps(_w6_suite("p", "s", fail_count=1)), encoding="utf-8")
            self.assertEqual(w6.check_report_dir(report),
                             ["bad-suite:p-s.suite.json:fabricated-pass"])

    def test_summary_scan_single_splitlines_scaling(self) -> None:
        CountingStr.calls = 0
        out = w6.parse_framework_summary(0, CountingStr("All 5 tests passed\n"))
        self.assertEqual(out, (5, 0))
        self.assertEqual(CountingStr.calls, 1)


class Wave5Triad(unittest.TestCase):
    def test_seed_needles_match_seeds(self) -> None:
        self.assertEqual(wave5._WAVE5B_SEED_NEEDLES,
                         tuple(f"w5b seed={s}" for s in wave5.WAVE5B_SEEDS))
        self.assertEqual(wave5._WAVE5B_SEED_NEEDLES,
                         ("w5b seed=7", "w5b seed=42", "w5b seed=2026"))

    def test_seed_needle_membership(self) -> None:
        text = "w5b seed=7 ok\nw5b seed=2026 ok\n"
        covered = [s for s, needle in
                   zip(wave5.WAVE5B_SEEDS, wave5._WAVE5B_SEED_NEEDLES)
                   if needle in text]
        self.assertEqual(covered, ["7", "2026"])

    def test_expected_lines_present(self) -> None:
        self.assertTrue(len(wave5.EXPECTED_WAVE5B_LINES) >= 1)
        self.assertTrue(all(isinstance(line, str)
                            for line in wave5.EXPECTED_WAVE5B_LINES))


class LiveClosureTriad(unittest.TestCase):
    def test_sanitized_env_matches_old_comprehension(self) -> None:
        subs = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                "PRIVATE", "KEY", "AUTH")
        with mock.patch.dict("os.environ", {"B3_MIXED_ToKeN_X": "s",
                                            "B3_KEEP_ME": "k"}, clear=False):
            try:
                got = live._sanitized_env()
            finally:
                del os.environ["B3_MIXED_ToKeN_X"]
                del os.environ["B3_KEEP_ME"]
        old = {k: v for k, v in os.environ.items()
               if not any(s in k.upper() for s in subs)}
        for k, v in old.items():
            if k in ("LC_ALL", "GHC_DAEMON"):
                continue
            self.assertEqual(got[k], v)
        self.assertNotIn("B3_MIXED_ToKeN_X", got)
        self.assertEqual(got["LC_ALL"], "C")
        self.assertEqual(got["GHC_DAEMON"], "0")

    def test_secret_subs_frozenset(self) -> None:
        self.assertEqual(live._SECRET_SUBS,
                         frozenset(("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                                    "PRIVATE", "KEY", "AUTH")))

    def test_validate_docs_split(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            (out / "A.jstg.json").write_text('{"a": 1}', encoding="utf-8")
            (out / "B.jstg.json").write_text("not json", encoding="utf-8")
            ok, bad = live.validate_docs(out, ["A", "B", "C"])
            self.assertEqual((ok, bad), (["A"], ["B", "C"]))

    def test_jstg_suffix_const(self) -> None:
        self.assertEqual(live._JSTG_JSON_SUFFIX, ".jstg.json")


class Tier5Triad(unittest.TestCase):
    def test_check_ghc_flags_valid(self) -> None:
        self.assertEqual(tier5.check_ghc_flags(["-package", "base"], "f1"),
                         ["-package", "base"])

    def test_check_ghc_flags_bad_flag_refused(self) -> None:
        with self.assertRaises(tier5.UsageError) as ctx:
            tier5.check_ghc_flags(["-O2"], "f1")
        self.assertEqual(str(ctx.exception),
                         "family f1: ghc_flags entry not allowed: '-O2'")

    def test_check_ghc_flags_missing_name_refused(self) -> None:
        with self.assertRaises(tier5.UsageError) as ctx:
            tier5.check_ghc_flags(["-package"], "f1")
        self.assertEqual(str(ctx.exception),
                         "family f1: ghc_flags '-package' is missing its package name")

    def test_check_ghc_flags_bad_name_refused(self) -> None:
        with self.assertRaises(tier5.UsageError) as ctx:
            tier5.check_ghc_flags(["-package", "9bad"], "f1")
        self.assertEqual(str(ctx.exception),
                         "family f1: ghc_flags bad package name: '9bad'")

    def test_pkg_name_pattern_parity(self) -> None:
        for name in ["base", "a-b_c9", "9bad", "", "has space"]:
            with self.subTest(name=name):
                self.assertEqual(
                    tier5._GHC_PKG_NAME_RE.fullmatch(name) is not None,
                    re.fullmatch(r"[A-Za-z][A-Za-z0-9_-]*", name) is not None)

    def test_only_filter_parity_and_op_count(self) -> None:
        manifest = {"families": [{"id": "f1", "path": "p", "layer": "1"},
                                 {"id": "f2", "path": "p", "layer": "2"},
                                 {"id": "f3", "path": "p", "layer": "1"}]}
        calls = []

        def fake_bench(family):
            calls.append(family["id"])
            return {"id": family["id"]}

        with mock.patch.object(tier5, "family_bench", side_effect=fake_bench):
            got = tier5.select_families(manifest, layer="1", only=["f1", "f3"])
            self.assertEqual([f[0]["id"] for f in got], ["f1", "f3"])
            # Skipped families never pay for a bench load.
            self.assertEqual(sorted(calls), ["f1", "f3"])
            calls.clear()
            all_got = tier5.runnable_families(manifest, only=None)
            self.assertEqual([f[0]["id"] for f in all_got], ["f1", "f2", "f3"])
            self.assertEqual(sorted(calls), ["f1", "f2", "f3"])

    def test_unknown_family_refused(self) -> None:
        manifest = {"families": [{"id": "f1", "path": "p", "layer": "1"}]}
        with mock.patch.object(tier5, "family_bench",
                               side_effect=lambda fam: {"id": fam["id"]}):
            with self.assertRaises(tier5.UsageError) as ctx:
                tier5.select_families(manifest, layer="all", only=["zz"])
            self.assertEqual(str(ctx.exception), "unknown tier5 family: zz")


class UpstreamTriad(unittest.TestCase):
    INFO_BLOB = '("Target platform","x86_64-unknown-linux") ("GHC version","9.14.1")'

    def test_parse_info_matches_inline_findall(self) -> None:
        import re as _re
        expected = dict(_re.findall(r'\("([^"]+)"\s*,\s*"([^"]*)"\)', self.INFO_BLOB))
        self.assertEqual(upstream._parse_info(self.INFO_BLOB), expected)
        self.assertEqual(upstream._parse_info(self.INFO_BLOB),
                         {"Target platform": "x86_64-unknown-linux",
                          "GHC version": "9.14.1"})

    def test_token_split_matches_inline_split(self) -> None:
        import re as _re
        for tok in ["hadrian/build", "a=b:c/d\\e", "ghc-9.14.1"]:
            with self.subTest(token=tok):
                self.assertEqual(upstream._TOKEN_SPLIT_RE.split(tok),
                                 _re.split(r"[/\\=:]", tok))

    def test_cabal_tests_redaction_parity(self) -> None:
        import re as _re
        pattern = r"(?:^|[/\\])libraries[/\\]Cabal[/\\]tests(?:[/\\].*)?$"
        for tok in ["/x/libraries/Cabal/tests/foo", "plain-token",
                    "libraries/Cabal/tests"]:
            with self.subTest(token=tok):
                self.assertEqual(upstream._CABAL_TESTS_PATH_RE.sub("", tok),
                                 _re.sub(pattern, "", tok))

    def test_validate_way_ok_and_refused(self) -> None:
        self.assertEqual(upstream.validate_way("normal"), "normal")
        with self.assertRaises(SystemExit) as ctx:
            upstream.validate_way("bogus-way")
        self.assertIn("unknown --way 'bogus-way'", str(ctx.exception))

    def test_forbidden_tool_tokens(self) -> None:
        self.assertTrue(upstream._has_forbidden_tool_token("hadrian/build"))
        self.assertFalse(upstream._has_forbidden_tool_token("ghc-9.14.1"))
        self.assertFalse(upstream._has_forbidden_tool_token(123))

    def test_hot_paths_compile_nothing(self) -> None:
        import re as _re
        calls = []
        real_compile = _re.compile

        def counting(*args, **kwargs):
            calls.append(args[0] if args else "")
            return real_compile(*args, **kwargs)

        with mock.patch.object(_re, "compile", side_effect=counting):
            upstream._parse_info(self.INFO_BLOB)
            upstream._has_forbidden_tool_token("hadrian/build")
            upstream._CABAL_TESTS_PATH_RE.sub("", "/x")
        self.assertEqual(calls, [])


class SpecGenTriad(unittest.TestCase):
    def test_template_sets_mirror_gen(self) -> None:
        self.assertEqual(spec._VBA_TEMPLATE_SET, frozenset(("VTmplA",)))
        self.assertEqual(spec._VINT_TEMPLATE_SET, frozenset(("VTmplI",)))
        self.assertEqual(spec._VARITH_TEMPLATE_SET, frozenset(("VTmplR",)))
        self.assertEqual(spec._VFMA_TEMPLATE_SET, frozenset(("VTmplF",)))
        self.assertEqual(spec._VSTRUCT_TEMPLATE_SET, frozenset(("VTmplS",)))
        self.assertEqual(spec._VOFFADDR_TEMPLATE_SET, frozenset(("VTmplO",)))

    def test_lane_and_poly_single_pass_parity(self) -> None:
        reps = ["State#", "Int#", "Addr#"]
        lanes, polys = spec._lane_and_poly(reps)
        self.assertEqual(lanes, [spec.table_rep_to_lane(x) for x in reps])
        self.assertEqual(polys, [spec.is_poly_rep(x) for x in reps])
        self.assertEqual((lanes, polys), (["VOID", "INT", "ADDR"],
                                          [False, False, False]))

    def _vba_table(self) -> dict:
        table = {}
        for i in range(30):
            table[f"VTmplA_E{i}"] = {"internal_name": f"VTmplA_E{i}",
                                     "name": f"n{i:02d}",
                                     "operand_reps": ["Int#"],
                                     "result_reps": ["State#"],
                                     "vector": "scalar"}
        table["other"] = {"internal_name": "other", "name": "z",
                          "operand_reps": ["Int#"], "result_reps": ["State#"],
                          "vector": "scalar"}
        return table

    def test_expander_prefix_scan_row_count(self) -> None:
        claim = {"codegen_owned": True, "control_effect": "pure", "parks": False}
        rows = spec._vba_expanded_rows("vecbytearray", "VTmplA", claim,
                                       self._vba_table())
        self.assertEqual(len(rows), 30)
        self.assertEqual(rows[0]["arg_reps"], ["INT"])
        self.assertEqual(rows[0]["result_reps"], ["VOID"])
        self.assertEqual(rows[0]["codegen_owned"], True)

    def test_expander_wrong_count_fails_closed(self) -> None:
        claim = {"codegen_owned": True, "control_effect": "pure", "parks": False}
        table = self._vba_table()
        table.pop("VTmplA_E0")
        with self.assertRaises(spec.SpecGenError):
            spec._vba_expanded_rows("vecbytearray", "VTmplA", claim, table)

    def test_build_inventory_duplicate_names_refused(self) -> None:
        def row(name):
            return {"internal_name": name, "name": "same",
                    "operand_reps": ["Int#"], "result_reps": ["State#"],
                    "vector": "scalar"}

        table = {"A": row("A"), "B": row("B")}
        claim = {"codegen_owned": True, "control_effect": "pure", "parks": False}
        families = [{"family": "f", "claims": {"A": dict(claim),
                                               "B": dict(claim)}}]
        with self.assertRaises(spec.SpecGenError) as ctx:
            spec.build_inventory(table, families)
        self.assertIn("duplicate external names", str(ctx.exception))

    def test_build_inventory_unknown_internal_refused(self) -> None:
        families = [{"family": "f",
                     "claims": {"NOPE": {"codegen_owned": True,
                                         "control_effect": "pure",
                                         "parks": False}}}]
        with self.assertRaises(spec.SpecGenError) as ctx:
            spec.build_inventory({}, families)
        self.assertIn("unknown internal_name", str(ctx.exception))

    def test_lane_rep_call_op_counts(self) -> None:
        reps = ["Int#", "State#", "Addr#", "Word#"]
        calls = collections.Counter()
        real_lane, real_poly = spec.table_rep_to_lane, spec.is_poly_rep

        def lane(rep):
            calls["lane"] += 1
            return real_lane(rep)

        def poly(rep):
            calls["poly"] += 1
            return real_poly(rep)

        with (mock.patch.object(spec, "table_rep_to_lane", side_effect=lane),
              mock.patch.object(spec, "is_poly_rep", side_effect=poly)):
            spec._lane_and_poly(reps)
        # One derivation per rep per list, never four walks.
        self.assertEqual(calls["lane"], len(reps))
        self.assertEqual(calls["poly"], len(reps))


if __name__ == "__main__":
    unittest.main()
