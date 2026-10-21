# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native differential and copied-JAR acceptance for STM orElse parent writes.

This is a thin maintained wrapper over the shared pipeline in
test_native_async_stm_thunk_pipeline: it supplies ONLY the frozen D029
fixture, hash, static ok lines, source markers, jar stem, and label. Every
command, profile, sandbox, refusal, cleanup, and limit decision is inherited
unchanged from the shared body, which also pins differential agreement
(native O0 == O1 == JAR).

The fixture prints six static "ok " lines (two require() guards per
function: parentWriteVisible, nearestNestedWrite, retryDiscardsChildWrite);
only those are asserted exactly. Differential agreement covers the rest.

Selector (requires the normal admitted controller, installed CLI, and caller
compiler profile; missing admission is a failure, never acceptance):
  python3 -B -m unittest \
    test_native_stm_or_else_parent_write_pipeline.NativeStmOrElseParentWritePipeline.test_parent_write -v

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


class _D029Case(base._Case):
    label = "stm-or-else-parent-write"
    fixture = ROOT / "tests/e2e/fixtures/stm_or_else_parent_write/Main.hs"
    fixture_sha256 = "f417a3bc4ba952a61907d3ba60b8d1094e4fec4f929d871d06d8a63a52512d1a"
    expected_exact = None
    expected_ok_lines = (
        b"ok orElse reads enclosing and grandparent writes",
        b"ok enclosing and grandparent writes commit",
        b"ok nested orElse reads nearest pending write",
        b"ok nearest nested write commits",
        b"ok retry discards branch write and keeps enclosing write",
        b"ok enclosing write commits after retry",
    )
    required_markers = (
        "parentWriteVisible",
        "nearestNestedWrite",
        "retryDiscardsChildWrite",
        "orElse (readTVar value)",
        "observed == (1, 1, 1)",
    )
    jar_stem = "StmOrElseParentWrite"
    expected_lines = 6
    lines_noun = "six"


class NativeStmOrElseParentWritePipeline(base.NativeAsyncStmThunkPipeline):
    CASE = _D029Case

    def test_parent_write(self) -> None:
        self.test_async_stm_atomically_thunk()


if __name__ == "__main__":
    unittest.main()
