# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native differential and copied-JAR acceptance for checked arrays.

This is a thin case wrapper over the maintained async-STM source-to-JAR
pipeline. It compiles the original Haskell fixture with native GHC at -O0 and
-O1, then compares a fresh installed compile and two copied-JAR launches with
those independent native outputs. The fixture uses GHC.Internal.Arr's checked
listArray/(!) interface and catches the pinned ErrorCall for invalid indices.
It makes no claim about unchecked array primops.

Selector (requires the normal admitted controller, installed CLI, and caller
compiler profile; missing admission is a failure, never acceptance):
  python3 -B -m unittest \
    test_native_checked_array_bounds_pipeline.NativeCheckedArrayBoundsPipeline.test_checked_array_bounds -v

Actual GHC, native executable, installed compile, and JVM execution remain
UNRUN until Root grants the normal resource admission.
"""
from __future__ import annotations

import importlib.util
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


base = _load("async_stm_thunk_pipeline_case_base",
             ROOT / "tests/e2e/test_native_async_stm_thunk_pipeline.py")


class _D035Case(base._Case):
    definition_file = Path(__file__)
    label = "checked-array-bounds"
    fixture = ROOT / "tests/e2e/fixtures/checked_array_bounds/Main.hs"
    fixture_sha256 = "4ad65e4d54b58f9325f53e250b2bc92048443feac3470880000ab41270be37db"
    expected_exact = (
        b"ok lower bound read returns first element\n"
        b"ok upper bound read returns last element\n"
        b"ok below lower bound raises ErrorCall\n"
        b"ok above upper bound raises ErrorCall\n"
        b"ok valid read continues after caught bounds errors\n"
    )
    required_markers = (
        "GHC.Internal.Arr",
        "listArray (3, 5)",
        "values ! 3 == 10",
        "values ! 5 == 30",
        "try (evaluate (values ! index)) :: IO (Either ErrorCall Int)",
        "raisesErrorCall 2",
        "raisesErrorCall 6",
    )
    jar_stem = "CheckedArrayBounds"
    expected_lines = 5
    lines_noun = "five"


class NativeCheckedArrayBoundsPipeline(unittest.TestCase):
    """Single discoverable method delegates to the existing shared body."""

    CASE = _D035Case

    def test_checked_array_bounds(self) -> None:
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
