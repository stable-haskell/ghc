# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native/JAR functional coverage for cancel then disjoint STM retry.

The unchanged shared body runs independent native O0/O1 and ordinary installed
source compilation, then launches only the copied JAR twice. This does not
establish the private claim/cleanup interleaving, parent RED, or two-capability
qualification. Missing admission is failure, never accepted skip. Execution is
UNRUN until the normal controller admits it.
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


class _FreshReadSetCase(base._Case):
    definition_file = Path(__file__)
    label = "stm-cancel-fresh-readset"
    fixture = ROOT / "tests/e2e/fixtures/stm_cancel_fresh_readset/Main.hs"
    fixture_sha256 = "e25ddc7bfc62e08b95baec9de1cefe81156fd69e40c7ab04caa68f42d49a5647"
    expected_exact = (
        b"ok worker parked on old two-TVar read set\n"
        b"ok same worker caught synchronous ThreadKilled\n"
        b"ok worker parked on disjoint fresh two-TVar read set\n"
        b"ok old writer finished without completing fresh retry\n"
        b"ok fresh noncanonical TVar write returned 42\n"
    )
    required_markers = (
        "ThreadBlocked BlockedOnSTM",
        "throwTo tid ThreadKilled",
        "putMVar caught ()",
        'awaitPark "disjoint fresh two-TVar read set" tid',
        'childResult "old writer finished" writerDone',
        "atomically (writeTVar freshB 42)",
        "result == 42 && oldAValue == 0 && freshAValue == 0",
    )
    jar_stem = "StmCancelFreshReadset"
    expected_lines = 5
    lines_noun = "five"


class NativeStmCancelFreshReadsetPipeline(unittest.TestCase):
    CASE = _FreshReadSetCase

    def test_cancel_fresh_readset(self) -> None:
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
