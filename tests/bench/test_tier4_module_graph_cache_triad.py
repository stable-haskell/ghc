# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: Tier-4 module-graph materialization cache.

Defect class: the `--compile` matrix fans one (modules, functions,
seed) triple out over compilers x scopes x prunes x opts, and every
Tier-4 runtime build re-derives the same tree, so
``materialize_module_graph`` re-ran the ``generate_modules.py``
subprocess once per build directory for byte-identical output (~0.2 s
of interpreter startup per run, ~12-14x per matrix campaign).

Regression: repeated materialization across distinct build dirs runs
the generator exactly once and shares byte-identical trees.
Positive (+): distinct parameters regenerate, the cache key tracks
generator bytes, and unexpected layouts fall back to uncached
generation with identical output.
Negative (-): generator failure fails closed with CompileRefused and
writes no cache entry; a partial cache (no Main.hs) regenerates
instead of serving a corrupt tree.
"""
from __future__ import annotations

import filecmp
import subprocess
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

import run_native_vs_jvm_bench as runner  # noqa: E402


def _cell(modules=2, functions=2) -> dict:
    return {
        "id": "compile-module-graph",
        "variant": "default",
        "parameters": {
            "modules": modules,
            "functions_per_module": functions,
        },
    }


def _build_dir(out: Path, compiler: str) -> Path:
    return (
        out / "build" / "compile-module-graph" / "default"
        / compiler / "O1"
    )


def _tree_files(root: Path) -> dict[str, bytes]:
    return {
        p.name: p.read_bytes()
        for p in sorted(root.glob("*.hs"))
    }


def _materialize_counting(cell: dict, build_dir: Path) -> tuple[Path, int]:
    """Materialize while counting real generator subprocess spawns."""
    real_run = subprocess.run
    spawns: list[list[str]] = []

    def counting(*args, **kwargs):
        argv = list(args[0]) if args else []
        if any(str(a).endswith("generate_modules.py") for a in argv):
            spawns.append([str(a) for a in argv])
        return real_run(*args, **kwargs)

    with mock.patch.object(runner.subprocess, "run", side_effect=counting):
        main_hs = runner.materialize_module_graph(cell, build_dir)
    return main_hs, len(spawns)


class ModuleGraphCacheRegressionTests(unittest.TestCase):
    def test_repeated_materialization_generates_once(self) -> None:
        # Regression: three matrix cells (distinct build dirs, same
        # triple) spawn the generator exactly once; every tree is
        # byte-identical to the first.
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell = _cell()
            mains = []
            total_spawns = 0
            for compiler in (
                "native-ghc", "jvm-stage1-cli", "jvm-full-backend",
            ):
                build_dir = _build_dir(out, compiler)
                main_hs, spawns = _materialize_counting(cell, build_dir)
                mains.append(main_hs)
                total_spawns += spawns
            self.assertEqual(total_spawns, 1)
            first = _tree_files(mains[0].parent)
            self.assertIn("Main.hs", first)
            for main_hs in mains[1:]:
                self.assertEqual(_tree_files(main_hs.parent), first)

    def test_second_campaign_reuses_cache_without_regenerating(self) -> None:
        # The cache persists under <out>/build/_module-graph-cache so a
        # fresh build dir (matrix prune/opt arm) copies instead of
        # spawning.
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell = _cell()
            first, spawns = _materialize_counting(
                cell, _build_dir(out, "native-ghc")
            )
            self.assertEqual(spawns, 1)
            second, spawns = _materialize_counting(
                cell,
                out / "build" / "compile-module-graph" / "default"
                / "jvm-stage2" / "O2",
            )
            self.assertEqual(spawns, 0)
            self.assertEqual(
                _tree_files(second.parent), _tree_files(first.parent)
            )


class ModuleGraphCachePositiveTests(unittest.TestCase):
    def test_distinct_parameters_regenerate(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            _, first_spawns = _materialize_counting(
                _cell(modules=2), _build_dir(out, "native-ghc")
            )
            _, second_spawns = _materialize_counting(
                _cell(modules=3), _build_dir(out, "jvm-stage1-cli")
            )
            self.assertEqual(first_spawns, 1)
            self.assertEqual(second_spawns, 1)

    def test_cache_key_tracks_generator_bytes(self) -> None:
        gen = (
            ROOT / "benchmarks" / "suite" / "tier4"
            / "compile-module-graph" / "generate_modules.py"
        )
        key = runner._module_graph_cache_key(
            modules=2, functions=2, seed="0", generator=gen,
        )
        with tempfile.TemporaryDirectory() as tmp:
            edited = Path(tmp) / "generate_modules.py"
            edited.write_bytes(gen.read_bytes() + b"\n# edited\n")
            other = runner._module_graph_cache_key(
                modules=2, functions=2, seed="0", generator=edited,
            )
        self.assertNotEqual(key, other)

    def test_unexpected_layout_falls_back_uncached(self) -> None:
        # A build dir outside <out>/build/... still materializes the
        # identical tree; it just cannot share the campaign cache.
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            expected, _ = _materialize_counting(
                _cell(), _build_dir(out, "native-ghc")
            )
            shallow = Path(tmp) / "shallow" / "O1"
            main_hs, spawns = _materialize_counting(_cell(), shallow)
            self.assertEqual(spawns, 1)
            self.assertEqual(
                _tree_files(main_hs.parent),
                _tree_files(expected.parent),
            )

    def test_existing_tree_short_circuits(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            build_dir = _build_dir(out, "native-ghc")
            first, spawns = _materialize_counting(_cell(), build_dir)
            self.assertEqual(spawns, 1)
            with mock.patch.object(
                runner.subprocess, "run",
                side_effect=AssertionError("must not spawn"),
            ):
                second = runner.materialize_module_graph(_cell(), build_dir)
            self.assertEqual(second, first)


class ModuleGraphCacheNegativeTests(unittest.TestCase):
    def test_generator_failure_fails_closed_without_cache(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            build_dir = _build_dir(out, "native-ghc")
            with mock.patch.object(
                runner.subprocess, "run",
                return_value=mock.Mock(returncode=1, stderr=b"boom"),
            ):
                with self.assertRaises(runner.CompileRefused):
                    runner.materialize_module_graph(_cell(), build_dir)
            cache_root = out / "build" / "_module-graph-cache"
            cached_mains = (
                list(cache_root.rglob("Main.hs"))
                if cache_root.is_dir() else []
            )
            self.assertEqual(cached_mains, [])

    def test_partial_cache_regenerates(self) -> None:
        # A cache entry without Main.hs (interrupted populate) is never
        # served: the generator runs again and heals the cache.
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            cell = _cell()
            key = runner._module_graph_cache_key(
                modules=2, functions=2, seed="0",
                generator=(
                    ROOT / "benchmarks" / "suite" / "tier4"
                    / "compile-module-graph" / "generate_modules.py"
                ),
            )
            cache_dir = runner._module_graph_cache_dir(
                _build_dir(out, "native-ghc"), key,
            )
            assert cache_dir is not None
            (cache_dir / "srcgen").mkdir(parents=True, exist_ok=True)
            main_hs, spawns = _materialize_counting(
                cell, _build_dir(out, "jvm-stage1-cli")
            )
            self.assertEqual(spawns, 1)
            self.assertTrue(main_hs.is_file())
            self.assertTrue((cache_dir / "srcgen" / "Main.hs").is_file())
            self.assertTrue(
                filecmp.cmp(
                    main_hs, cache_dir / "srcgen" / "Main.hs",
                    shallow=False,
                )
            )


if __name__ == "__main__":
    unittest.main()
