# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Functional native/JVM acceptance for settled compact roots and children.

The unchanged shared body compiles fresh source with pinned native GHC at
-O0/-O1, requires exact independent byte agreement, then uses the ordinary
installed compiler and launches only its copied JAR twice in unrelated cwd.
Its profiles, admission refusals, bounds, bindings and cleanup stay intact.

These four cases cover root/child copying with/without sharing functionally.
NOINLINE and IORef dataflow do not prove that a particular compiled graph
retains an ordinary IND. Separate fresh producer/JSTG inspection is required
before claiming coverage of the new settled-indirection branch. This wrapper
does not qualify general ENTER, unevaluated copying or serialization.

Selector (normal admitted controller/profile required; no accepted skip):
  python3 -B -m unittest \
    test_native_compact_settled_indirection_pipeline.NativeCompactSettledIndirectionPipeline.test_settled_indirection -v

All compilation, native execution and JVM execution remain UNRUN under hold.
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


class _SettledIndirectionCase(base._Case):
    definition_file = Path(__file__)
    label = "compact-settled-indirection"
    fixture = ROOT / "tests/e2e/fixtures/compact_settled_indirection/Main.hs"
    fixture_sha256 = "97d8d7b0841131e63d7702c86593029332293c0caa6c1fa3c795f035b5644025"
    expected_exact = (
        b"ok settled root copies without sharing\n"
        b"ok settled root copies with sharing\n"
        b"ok settled children copy without sharing\n"
        b"ok settled children copy with sharing and preserve identity\n"
    )
    required_markers = (
        "newStored n = newIORef (mkLeaf n)",
        "settled <- evaluate first",
        "root <- reread cell",
        "case mkPair left right of",
        "compactAdd# region graph",
        "compactAddWithSharing# region graph",
        "Copied region copied",
        "original leaf payload unchanged",
        "rootMember && leftMember && rightMember",
        "eqStableName nameA nameB",
    )
    jar_stem = "CompactSettledIndirection"
    expected_lines = 4
    lines_noun = "four"


class NativeCompactSettledIndirectionPipeline(unittest.TestCase):
    CASE = _SettledIndirectionCase

    def test_settled_indirection(self) -> None:
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
