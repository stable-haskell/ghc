# SPDX-License-Identifier: Apache-2.0
"""BATCH 134 performance slice triad (`perf/testsuite-scripts-b3`).

Linearizes O(N^2) loops and repeated scans in the core perf/benchmark
runners — ``scripts/perf_dashboard.py``,
``scripts/run_native_vs_jvm_bench.py``, ``scripts/run_nofib.py`` and
``scripts/run_canonical_multibackend_suite35.py`` — via indexed
dict/set lookups, single file reads/parses, hoisted loop-invariant
scans, and module-level precompiled regexes
(``See Note [B3 Perf Runner Tooling]``), while strictly preserving
``INV-TEST-001`` .. ``INV-TEST-004`` (``SURVIVOR_BIAS_CELL_LOSS``,
SHA-256 same-source verification, the seeded canary, ratio/geomean
formulas, CLI flags, and JSON schemas are byte-for-byte unchanged).

regression: the previously-quadratic behaviors are pinned — the
summary-key backend index resolves every known key (plus unknown and
non-string inputs) exactly like the naive scan, the single-read bench
loader returns cells/raw identical to the old double read (including
the exact ``ValueError`` messages), ``spider_category_geomeans``
matches a naive backend x category x cell reference implementation
exactly, ``cell_support_needs`` keeps identical verdicts while reading
each source once, ``stage_benchmark`` stages the identical parent plus
``nofib-common`` donor set, ``summarize_cells`` issues one native-side
fork scan per cell (not one per runtime), and the suite35 CLI flag set
plus the slice hygiene (no indented ``re.compile``/``import re`` or
inline ``re.search`` patterns) are frozen.

positive (+): valid summary computation stays bit-identical (seeded
deterministic ``summarize_cells`` golden values plus byte-identical
JSON across repeated runs, deterministic spider output), and O(N)
scaling guards (4x input must stay far below a 16x quadratic blowup)
cover spider geomeans, ``summarize_cells``, the single-read loader,
and the support-needs cache.

negative (-): survivor-bias cell loss still refuses fail-closed via
``SURVIVOR_BIAS_CELL_LOSS``, mismatched SHA-256 provenance still
refuses pairing, unilaterally unpairable (single-fork) cells still
summarize as ``unresolved`` with ``ratio=None`` (never a fabricated
ratio), and malformed bench payloads still fail closed with the exact
historical errors.
"""
from __future__ import annotations

import json
import re
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as dash
# The harness ships its own ``statistics`` module (block-bootstrap CI
# helpers) that shadows the stdlib under the same top-level name; each
# production entry point runs in its own process with one consistent
# view. Import the harness-shadowing runners first, then restore the
# stdlib ``statistics`` before importing the canonical drivers (which
# use ``statistics.mean``), so this single test process sees both
# exactly as production does.
import run_native_vs_jvm_bench as bench
import run_nofib as nofib
del sys.modules["statistics"]
import importlib as _importlib
_importlib.import_module("statistics")
import run_canonical_multibackend_suite35 as s35

OWNED_SOURCES = [
    SCRIPTS / "perf_dashboard.py",
    SCRIPTS / "run_native_vs_jvm_bench.py",
    SCRIPTS / "run_nofib.py",
    SCRIPTS / "run_canonical_multibackend_suite35.py",
]

S35_EXPECTED_FLAGS = {
    "--suite", "--harness-dir", "--compiler", "--ghc", "--wasmtime",
    "--node", "--clang", "--dotnet", "--out", "--benchmarks",
    "--targets", "--iterations", "--warmup", "--seed", "--timeout",
    "--keep-work", "--libdir",
}


def _add_argument_flags(source: str) -> set[str]:
    """Long flags declared via ``add_argument`` in a slice source."""
    return set(re.findall(r'add_argument\(\s*"([^"]+)"', source))


def _assert_subquadratic(
    case: unittest.TestCase,
    t_small: float, t_large: float, factor: int, label: str,
) -> None:
    """4x input must stay far below a quadratic 16x blowup (bound 8x)."""
    case.assertGreater(t_small, 0.0, label)
    if t_small < 0.02:
        return  # Noise floor: clean completion alone proves no hang.
    case.assertLess(
        t_large / t_small, float(factor * 2), "%s took %.3fs -> %.3fs"
        % (label, t_small, t_large))


def _naive_summary_key_backend(summary_key: object) -> str | None:
    """Pre-B3 linear scan for ``_summary_key_backend`` (oracle)."""
    for backend in dash.NON_JVM_PROVENANCE_BACKENDS:
        if summary_key in (f"{backend}_warm", f"{backend}_cold"):
            return backend
    for backend, slots in dash.NON_JVM_NOFIB_SLOTS.items():
        if summary_key in slots:
            return backend
    return None


def _naive_spider_series(
    cells: dict,
) -> tuple[list[str], dict[str, dict[str, dict]], list[str]]:
    """Pre-B3 backend x category x cell reference (oracle)."""
    categories = [name for name, _ in dash.SPIDER_CATEGORIES]
    kinds = {name: kind for name, kind in dash.SPIDER_CATEGORIES}
    series: dict[str, dict[str, dict]] = {}
    for backend in dash.SPIDER_BACKENDS:
        for name in categories:
            kind = kinds[name]
            if kind == "nofib":
                continue
            rkey = dash._spider_ratio_key(backend, kind)
            cat_cells = [cid for cid in cells
                         if dash._spider_category(cid) == name]
            ratios = [
                dash._positive_finite_number(cells[cid].get(rkey))
                for cid in cat_cells
                if isinstance(cells.get(cid), dict)
            ]
            ratios = [r for r in ratios if r is not None]
            value = dash.safe_geomean(ratios) if ratios else None
            if value is None:
                continue
            series.setdefault(backend, {})[name] = {
                "geomean": value,
                "resolved": len(ratios),
                "total": len(cat_cells),
                "kind": kind,
                "source": "cells",
            }
    uncategorized = sorted(
        cid for cid in dash.warm_eligible_cell_ids(cells)
        if dash._spider_category(cid) is None)
    present = [name for name in categories
               if any(name in cats for cats in series.values())]
    return (present, series, uncategorized)


def _bench_cells(n: int) -> list[dict]:
    """Synthetic bench campaign cells (``tak``-family, warm-paired)."""
    fams = ("tak", "fib", "nqueens", "mvar-pingpong",
            "exception-catch-unwind", "json-parse-render")
    return [
        {"benchmark": fams[i % len(fams)], "variant": "default",
         "mode": "warm-jit", "runtime": "temurin",
         "cell_key": f"{fams[i % len(fams)]}:default:warm-jit:-O2",
         "classification": "ok", "ratio": 1.0 + (i % 7) * 0.1,
         "native_mean_ns": 1000.0 + i, "jvm_mean_ns": 1100.0 + i}
        for i in range(n)
    ]


def _spider_cells(n: int) -> dict:
    """Synthetic render cells spanning every spider category."""
    fams = ("tak", "fib", "addr-scan-copy", "nqueens", "mvar-pingpong",
            "exception-catch-unwind", "json-parse-render", "thunk-sieve")
    cells: dict = {}
    for i in range(n):
        cells[f"{fams[i % len(fams)]}:v{i}"] = {
            "warm_ratio": 1.0 + (i % 9) * 0.05,
            "cold_ratio": 2.0 + (i % 5) * 0.1,
        }
    cells["mystery-future-cell:v0"] = {"warm_ratio": 2.5}
    cells["not-a-dict"] = "oops"
    return cells


def _bench_samples(nkeys: int, forks: int = 2) -> tuple[dict, dict]:
    """Synthetic fork samples plus cell meta for ``summarize_cells``."""
    samples: dict = {}
    meta: dict = {}
    for k in range(nkeys):
        key = f"tak:v{k}:warm-jit:-O2"
        native = [{"fork": f, "value": 100.0 + f + k, "eligible": True}
                  for f in range(forks)]
        temurin = [{"fork": f, "value": 200.0 + f + k, "eligible": True}
                   for f in range(forks)]
        samples[key] = {"native": native, "temurin": temurin}
        meta[key] = {}
    return samples, meta


class RegressionB3Linearization(unittest.TestCase):
    """Pre-B3 quadratic behaviors pinned to identical outcomes."""

    def test_summary_key_backend_matches_naive(self) -> None:
        keys = [f"{b}_{s}" for b in dash.NON_JVM_PROVENANCE_BACKENDS
                for s in ("warm", "cold")]
        for slots in dash.NON_JVM_NOFIB_SLOTS.values():
            keys.extend(slots)
        keys += ["suite_warm", "suite_cold", "bogus", "", "nofib_summary"]
        for key in keys:
            with self.subTest(key=key):
                self.assertEqual(
                    dash._summary_key_backend(key),
                    _naive_summary_key_backend(key))
        # Non-string inputs follow the legacy scan path identically.
        for odd in (None, ["suite_warm"], 42):
            with self.subTest(odd=odd):
                self.assertEqual(
                    dash._summary_key_backend(odd),  # type: ignore[arg-type]
                    _naive_summary_key_backend(odd))

    def test_single_read_loader_matches_double_read(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "summary.json"
            payload = {"cells": _bench_cells(25), "provenance_mode": "x",
                       "tier": "all"}
            path.write_text(json.dumps(payload), encoding="utf-8")
            legacy_cells = dash.load_bench_cells(path)
            new_cells, raw = dash.load_bench_cells_and_raw(path)
            self.assertEqual(new_cells, legacy_cells)
            self.assertEqual(raw, payload)
            # Exact historical refusal messages are preserved.
            bad = Path(tmp) / "bad.json"
            bad.write_text(json.dumps({"cells": {}}), encoding="utf-8")
            with self.assertRaises(ValueError) as ctx_old:
                dash.load_bench_cells(bad)
            with self.assertRaises(ValueError) as ctx_new:
                dash.load_bench_cells_and_raw(bad)
            self.assertEqual(str(ctx_old.exception), str(ctx_new.exception))
            nonobj = Path(tmp) / "nonobj.json"
            nonobj.write_text(
                json.dumps({"cells": ["not-a-dict"]}),
                encoding="utf-8")
            with self.assertRaises(ValueError) as ctx_old2:
                dash.load_bench_cells(nonobj)
            with self.assertRaises(ValueError) as ctx_new2:
                dash.load_bench_cells_and_raw(nonobj)
            self.assertEqual(
                str(ctx_old2.exception), str(ctx_new2.exception))

    def test_single_read_loader_touches_disk_once(self) -> None:
        import pathlib
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "summary.json"
            path.write_text(
                json.dumps({"cells": _bench_cells(10)}), encoding="utf-8")
            reads = 0
            real_read_text = pathlib.Path.read_text

            def counting(self, *args, **kwargs):  # type: ignore[no-untyped-def]
                nonlocal reads
                reads += 1
                return real_read_text(self, *args, **kwargs)

            pathlib.Path.read_text = counting  # type: ignore[method-assign]
            try:
                dash.load_bench_cells_and_raw(path)
            finally:
                pathlib.Path.read_text = real_read_text  # type: ignore[method-assign]
            self.assertEqual(reads, 1)

    def test_spider_geomeans_match_naive_reference(self) -> None:
        cells = _spider_cells(120)
        got = dash.spider_category_geomeans(cells)
        self.assertEqual(got, _naive_spider_series(cells))

    def test_spider_category_index_is_linear(self) -> None:
        cells = _spider_cells(200)
        calls = 0
        real = dash._spider_category

        def counting(cell_id):  # type: ignore[no-untyped-def]
            nonlocal calls
            calls += 1
            return real(cell_id)

        dash._spider_category = counting  # type: ignore[method-assign]
        try:
            dash.spider_category_geomeans(cells)
        finally:
            dash._spider_category = real  # type: ignore[method-assign]
        # One pass over cells plus the warm-eligible tail (was: one full
        # scan per backend x category).
        self.assertLessEqual(calls, 2 * len(cells))

    def test_cell_support_needs_cached_single_read(self) -> None:
        s35._SUPPORT_NEEDS_CACHE.clear()
        try:
            with tempfile.TemporaryDirectory() as tmp:
                util = Path(tmp) / "U.hs"
                util.write_text(
                    "module U where\nimport Tier5Util\n", encoding="utf-8")
                jstg = Path(tmp) / "J.hs"
                jstg.write_text(
                    "module J where\nimport Jstg.Core\n", encoding="utf-8")
                plain = Path(tmp) / "P.hs"
                plain.write_text("module P where\nx = 1\n",
                                 encoding="utf-8")
                self.assertEqual(
                    s35.cell_support_needs({"source": str(util)}),
                    (True, False))
                self.assertEqual(
                    s35.cell_support_needs({"source": str(jstg)}),
                    (False, True))
                self.assertEqual(
                    s35.cell_support_needs({"source": str(plain)}),
                    (False, False))
                # Precompiled module-level patterns (no per-cell compile).
                self.assertIsInstance(
                    s35._TIER5_UTIL_IMPORT_RE, re.Pattern)
                self.assertIsInstance(s35._JSTG_IMPORT_RE, re.Pattern)
                # Second round reads nothing: delete the files and the
                # cached verdicts still answer.
                util.unlink()
                jstg.unlink()
                plain.unlink()
                self.assertEqual(
                    s35.cell_support_needs({"source": str(util)}),
                    (True, False))
                self.assertEqual(
                    s35.cell_support_needs({"source": str(jstg)}),
                    (False, True))
                # Missing sources stay fail-closed without caching poison.
                self.assertEqual(
                    s35.cell_support_needs({"source": str(util)}),
                    (True, False))
                self.assertEqual(
                    s35.cell_support_needs(
                        {"source": str(Path(tmp) / "absent.hs")}),
                    (False, False))
                self.assertNotIn(
                    str(Path(tmp) / "absent.hs"), s35._SUPPORT_NEEDS_CACHE)
        finally:
            s35._SUPPORT_NEEDS_CACHE.clear()

    def test_stage_benchmark_donor_resolution(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            top = Path(tmp)
            (top / "nofib-common").mkdir()
            (top / "nofib-common" / "CommonMod.hs").write_text(
                "module CommonMod where\nf = 1\n", encoding="utf-8")
            grp = top / "grp"
            grp.mkdir()
            bdir = grp / "tiny"
            bdir.mkdir()
            (bdir / "Main.hs").write_text(
                "import HelperMod\nimport CommonMod\n"
                "main = print (1 :: Int)\n",
                encoding="utf-8")
            (bdir / "data.txt").write_text("hello\n", encoding="utf-8")
            (grp / "HelperMod.hs").write_text(
                "module HelperMod where\ng = 2\n", encoding="utf-8")
            bench = nofib.NofibBenchmark(
                category="imaginary", name="tiny", directory=bdir, make={})
            plan = nofib.stage_benchmark(bench, top / "dest")
            self.assertEqual(
                sorted(p.name for p in plan["hs_files"]),
                ["CommonMod.hs", "HelperMod.hs", "Main.hs"])
            self.assertEqual(plan["main"].name, "Main.hs")
            self.assertEqual(plan["c_files"], [])
            self.assertIn("data.txt", plan["data"])

    def test_summarize_native_side_scanned_once_per_cell(self) -> None:
        samples, meta = _bench_samples(6)
        calls = 0
        real = bench._eligible_fork_map

        def counting(entries):  # type: ignore[no-untyped-def]
            nonlocal calls
            calls += 1
            return real(entries)

        bench._eligible_fork_map = counting  # type: ignore[method-assign]
        try:
            first = bench.summarize_cells(
                samples, meta, threshold=0.05, jfr_threshold=10.0,
                runtimes=("temurin", "graalvm"))
        finally:
            bench._eligible_fork_map = real  # type: ignore[method-assign]
        # One native scan + one per runtime per cell (was: 2 x runtimes).
        self.assertEqual(calls, 6 * (1 + 2))
        second = bench.summarize_cells(
            samples, meta, threshold=0.05, jfr_threshold=10.0,
            runtimes=("temurin", "graalvm"))
        self.assertEqual(
            json.dumps(first, sort_keys=True),
            json.dumps(second, sort_keys=True))

    def test_s35_parser_flags_frozen(self) -> None:
        flags = _add_argument_flags(
            (SCRIPTS / "run_canonical_multibackend_suite35.py")
            .read_text(encoding="utf-8"))
        self.assertEqual(flags, S35_EXPECTED_FLAGS)

    def test_slice_hygiene_no_per_cell_regex_compile(self) -> None:
        import inspect
        # File-level: no indented (function-body) ``import re`` or
        # ``re.compile`` in any owned script; the B3 precompiled
        # patterns live at module level.
        for script in OWNED_SOURCES:
            text = script.read_text(encoding="utf-8")
            with self.subTest(script=script.name):
                self.assertNotIn("\n    import re\n", text)
                self.assertNotIn("\n    re.compile(", text)
        # Function-level: the B3 hot paths compile nothing per call.
        hot = (
            s35.cell_support_needs,
            dash.spider_category_geomeans,
            dash.load_bench_cells_and_raw,
            bench.summarize_cells,
            nofib.stage_benchmark,
        )
        for func in hot:
            with self.subTest(func=func.__name__):
                body = inspect.getsource(func)
                self.assertNotIn("re.compile(", body)
                self.assertNotIn("re.search(r", body)
                self.assertNotIn("re.search(rf", body)
        # The suite35 import matchers are module-level compiled patterns.
        self.assertIsInstance(s35._TIER5_UTIL_IMPORT_RE, re.Pattern)
        self.assertIsInstance(s35._JSTG_IMPORT_RE, re.Pattern)


class PositiveB3ScalingAndIdentity(unittest.TestCase):
    """Valid inputs: bit-identical summaries and O(N) scaling."""

    def test_scaling_spider_subquadratic(self) -> None:
        small = _spider_cells(150)
        large = _spider_cells(600)
        t0 = time.perf_counter()
        dash.spider_category_geomeans(small)
        t_small = time.perf_counter() - t0
        t0 = time.perf_counter()
        dash.spider_category_geomeans(large)
        t_large = time.perf_counter() - t0
        _assert_subquadratic(self, t_small, t_large, 4, "spider")

    def test_scaling_summarize_subquadratic(self) -> None:
        small, meta_small = _bench_samples(12)
        large, meta_large = _bench_samples(48)
        kwargs = {"threshold": 0.05, "jfr_threshold": 10.0,
                  "runtimes": ("temurin", "graalvm")}
        t0 = time.perf_counter()
        bench.summarize_cells(small, meta_small, **kwargs)
        t_small = time.perf_counter() - t0
        t0 = time.perf_counter()
        bench.summarize_cells(large, meta_large, **kwargs)
        t_large = time.perf_counter() - t0
        _assert_subquadratic(self, t_small, t_large, 4, "summarize")

    def test_scaling_loader_subquadratic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            small_p = Path(tmp) / "small.json"
            small_p.write_text(
                json.dumps({"cells": _bench_cells(300)}), encoding="utf-8")
            large_p = Path(tmp) / "large.json"
            large_p.write_text(
                json.dumps({"cells": _bench_cells(1200)}), encoding="utf-8")
            t0 = time.perf_counter()
            dash.load_bench_cells_and_raw(small_p)
            t_small = time.perf_counter() - t0
            t0 = time.perf_counter()
            dash.load_bench_cells_and_raw(large_p)
            t_large = time.perf_counter() - t0
        _assert_subquadratic(self, t_small, t_large, 4, "loader")

    def test_scaling_support_needs_subquadratic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            small = [Path(tmp) / f"s{i:04d}.hs" for i in range(40)]
            large = [Path(tmp) / f"l{i:04d}.hs" for i in range(160)]
            for path in small + large:
                path.write_text("module M where\nimport Tier5Util\n",
                                encoding="utf-8")
            s35._SUPPORT_NEEDS_CACHE.clear()
            t0 = time.perf_counter()
            for path in small:
                s35.cell_support_needs({"source": str(path)})
            t_small = time.perf_counter() - t0
            s35._SUPPORT_NEEDS_CACHE.clear()
            t0 = time.perf_counter()
            for path in large:
                s35.cell_support_needs({"source": str(path)})
            t_large = time.perf_counter() - t0
            s35._SUPPORT_NEEDS_CACHE.clear()
        _assert_subquadratic(self, t_small, t_large, 4, "support-needs")

    def test_summarize_bit_identical_golden(self) -> None:
        samples = {
            "tak:default:warm-jit:-O2": {
                "native": [{"fork": 0, "value": 100.0, "eligible": True},
                           {"fork": 1, "value": 200.0, "eligible": True}],
                "temurin": [{"fork": 0, "value": 200.0, "eligible": True},
                            {"fork": 1, "value": 400.0, "eligible": True}],
            }
        }
        meta = {"tak:default:warm-jit:-O2": {}}
        first = bench.summarize_cells(
            samples, meta, threshold=0.05, jfr_threshold=10.0,
            runtimes=("temurin",))
        second = bench.summarize_cells(
            samples, meta, threshold=0.05, jfr_threshold=10.0,
            runtimes=("temurin",))
        # Byte-identical across repeated runs (seeded CI, stable order).
        self.assertEqual(
            json.dumps(first, sort_keys=True),
            json.dumps(second, sort_keys=True))
        self.assertEqual(len(first), 1)
        cell = first[0]
        self.assertEqual(cell["cell_key"], "tak:default:temurin:warm-jit:-O2")
        self.assertEqual(cell["blocks"], 2)
        self.assertEqual(cell["ratio"], 2.0)
        self.assertEqual(cell["native_mean_ns"], 150.0)
        self.assertEqual(cell["jvm_mean_ns"], 300.0)
        self.assertEqual(cell["native_fork_ns"], [100.0, 200.0])
        self.assertAlmostEqual(
            cell["native_geomean_ns"], 141.42135623730945, places=9)

    def test_spider_deterministic(self) -> None:
        cells = _spider_cells(120)
        first = dash.spider_category_geomeans(cells)
        second = dash.spider_category_geomeans(cells)
        self.assertEqual(
            json.dumps(first, sort_keys=True, default=str),
            json.dumps(second, sort_keys=True, default=str))


class NegativeB3FailClosed(unittest.TestCase):
    """Corrupt, mismatched, or survivor-biased inputs refuse loudly."""

    def _claim_snapshots(self) -> tuple[dict, dict]:
        ref_cells = {
            f"tak:v{i}:default": {"warm_ratio": 2.0} for i in range(35)
        }
        snap_cells = {
            f"tak:v{i}:default": {"warm_ratio": 1.0} for i in range(30)
        }
        ref = {"id": "2026-01-01-post-wave99", "cells": ref_cells}
        snap = {"id": "2026-01-02-post-wave100", "cells": snap_cells}
        return snap, ref

    def test_survivor_bias_cell_loss_refuses(self) -> None:
        snap, ref = self._claim_snapshots()
        with self.assertRaises(ValueError) as ctx:
            dash.verify_wave_claims(
                snap, ref, min_geomean_drop_pct=10.0)
        self.assertIn("SURVIVOR_BIAS_CELL_LOSS", str(ctx.exception))
        # No-claims snapshots with full coverage keep verifying.
        full = {"id": "x", "cells": {
            f"tak:v{i}:default": {"warm_ratio": 1.0} for i in range(35)}}
        out = dash.verify_wave_claims(
            full, {"id": "y", "cells": {
                f"tak:v{i}:default": {"warm_ratio": 2.0}
                for i in range(35)}},
            min_geomean_drop_pct=10.0)
        self.assertIn("verified_claims", out.get("method", {}))

    def test_mismatched_sha256_proof_refused(self) -> None:
        digest = "a" * 64
        other = "b" * 64
        good = {
            "benchmark": "tak", "variant": "default",
            "same_argv": True, "stdout_byte_identical": True,
            "seeded_canary_passed": True,
            "canonical_source_sha256": digest,
            "native_source_sha256": digest,
            "target_source_sha256": digest,
            "seeded_canary_seeds": [1, 2],
        }
        ok, _ = dash._canonical_paired_proof_ok(
            dict(good), {"tak:default": digest})
        self.assertTrue(ok)
        tampered = dict(good, target_source_sha256=other)
        ok, reason = dash._canonical_paired_proof_ok(
            tampered, {"tak:default": digest})
        self.assertFalse(ok)
        self.assertIn("INV-TEST-004", reason)
        missing_flag = dict(good)
        del missing_flag["seeded_canary_passed"]
        ok, reason = dash._canonical_paired_proof_ok(
            missing_flag, {"tak:default": digest})
        self.assertFalse(ok)
        self.assertIn("INV-TEST-004", reason)

    def test_unpaired_single_fork_never_pairs(self) -> None:
        samples = {
            "tak:default:warm-jit:-O2": {
                "native": [{"fork": 0, "value": 100.0, "eligible": True}],
                "temurin": [{"fork": 0, "value": 200.0, "eligible": True}],
            }
        }
        cells = bench.summarize_cells(
            samples, {"tak:default:warm-jit:-O2": {}}, threshold=0.05,
            jfr_threshold=10.0, runtimes=("temurin",))
        self.assertEqual(len(cells), 1)
        self.assertEqual(cells[0]["classification"], "unresolved")
        self.assertIsNone(cells[0]["ratio"])

    def test_malformed_bench_payload_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "missing.json"
            missing.write_text(json.dumps({"nope": []}), encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                dash.load_bench_cells_and_raw(missing)
            self.assertIn("missing required field 'cells'",
                          str(ctx.exception))
            broken = Path(tmp) / "broken.json"
            broken.write_text("{not json", encoding="utf-8")
            with self.assertRaises(json.JSONDecodeError):
                dash.load_bench_cells_and_raw(broken)

    def test_no_untouched_file_diffs(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = {str(p.relative_to(ROOT)) for p in OWNED_SOURCES}
        allowed.add(str(Path(__file__).resolve().relative_to(ROOT)))
        for line in proc.stdout.splitlines():
            with self.subTest(line=line):
                _status, _sep, name = line[:2], line[2:3], line[3:].strip()
                name = name.strip('"')
                self.assertIn(name, allowed, "unexpected dirty file: %s" % line)


if __name__ == "__main__":
    unittest.main()
